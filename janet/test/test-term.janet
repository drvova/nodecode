# test-term.janet -- the terminal core: the key decoder, display widths,
# the styled-row parser, the painter's diff, the program's wheel coalescing
# and its hand-over of the terminal.
# Cases ported from upstream test/term/input-test.lisp and screen-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/term/input)
(import /nodecode/term/message :as msg)
(import /nodecode/term/screen)
(import /nodecode/term/width)
(import /nodecode/term/program)
(import /nodecode/term/terminal)

(defn key-from [& bytes] (input/read-key (input/string-source (string/from-bytes ;bytes)) true))
(defn key-from-string [s] (input/read-key (input/string-source s) true))
(defn csi [s] (string "\e[" s))

(defn key-is [m code &named mod text]
  (and (msg/is? m :key) (= code (m :code)) (= (or mod 0) (m :mod))
       (or (nil? text) (= text (m :text)))))

(deftest "decoder reads plain and control keys"
  (check (key-is (key-from 97) "a" :text "a") "a graphic byte is its key with its text")
  (check (key-is (key-from 127) :backspace) "DEL is Backspace")
  (check (key-is (key-from 1) "a" :mod msg/mod-ctrl) "a C0 byte is its letter with ctrl")
  (check (key-is (key-from 10) "j" :mod msg/mod-ctrl) "LF is Ctrl+J, never Enter")
  (check (key-is (key-from 8) :backspace :mod msg/mod-ctrl))
  (check (key-is (key-from 13) :enter))
  (check (key-is (key-from 9) :tab))
  (check (nil? (key-from-string "")) "no bytes, no message"))

(deftest "decoder reads alt chords"
  (check (key-is (key-from 27 13) :enter :mod msg/mod-alt))
  (check (key-is (key-from 27 9) :tab :mod msg/mod-alt))
  (check (key-is (key-from 27 27) :escape :mod msg/mod-alt))
  (check (key-is (key-from 27 1) "a" :mod (bor msg/mod-ctrl msg/mod-alt)))
  (check (key-is (key-from 27 120) "x" :mod msg/mod-alt) "ESC x is Alt+x")
  (check (key-is (key-from 27 127) :backspace :mod msg/mod-alt) "ESC DEL is Alt+Backspace")
  (check (key-is (key-from 27) :escape) "a lone ESC is the Escape key"))

(deftest "decoder reads csi keys"
  (each [s k] [["A" :up] ["B" :down] ["C" :right] ["D" :left] ["H" :home] ["F" :end]
               ["2~" :insert] ["3~" :delete] ["5~" :page-up] ["6~" :page-down]]
    (check (key-is (key-from-string (csi s)) k) (string "CSI " s)))
  (check (key-is (key-from-string (csi "Z")) :tab :mod msg/mod-shift) "CSI Z is backtab")
  (check (key-is (key-from-string (csi "1;2A")) :up :mod msg/mod-shift) "CSI 1;2A is Shift+Up")
  (check (key-is (key-from-string (csi "1;5C")) :right :mod msg/mod-ctrl) "CSI 1;5C is Ctrl+Right")
  (check (key-is (key-from-string (csi "1;3D")) :left :mod msg/mod-alt) "CSI 1;3D is Alt+Left")
  (check (key-is (key-from-string (csi "3;5~")) :delete :mod msg/mod-ctrl) "CSI 3;5~ is Ctrl+Delete")
  (check (key-is (key-from-string (csi "99~")) :unknown) "an unnamed ~ key is :unknown"))

(deftest "decoder reads function keys"
  (check (key-is (key-from-string "\eOP") :f1) "SS3 P is F1")
  (check (key-is (key-from-string (csi "15~")) :f5) "CSI 15~ is F5")
  (check (key-is (key-from-string (csi "1;2Q")) :f2 :mod msg/mod-shift) "CSI 1;2Q is Shift+F2")
  (check (key-is (key-from-string (csi "12;5~")) :f2 :mod msg/mod-ctrl) "CSI 12;5~ is Ctrl+F2")
  (check (not (key-is (key-from-string (csi "1;1R")) :f3)) "a cursor report is never F3"))

(deftest "decoder reads kitty keys"
  (check (key-is (key-from-string (csi "97u")) "a" :text "a") "CSI 97u is a")
  (check (key-is (key-from-string (csi "97;5u")) "a" :mod msg/mod-ctrl) "CSI 97;5u is Ctrl+a")
  (check (nil? (key-from-string (csi "97;5:3u"))) "a release is nothing")
  (check (key-is (key-from-string (csi "97;5:2u")) "a" :mod msg/mod-ctrl) "a repeat is a press")
  (check (key-is (key-from-string (csi "13;2u")) :enter :mod msg/mod-shift))
  (check (key-is (key-from-string (csi "106;5u")) "j" :mod msg/mod-ctrl) "CSI 106;5u is Ctrl+J")
  (check (key-is (key-from-string (csi "27u")) :escape) "CSI 27u is Escape")
  (check (key-is (key-from-string (csi "57352u")) :up) "CSI 57352u is Up")
  (check (key-is (key-from-string (csi "97;1;233u")) "a" :text "é") "the text field is the text"))

(deftest "decoder consumes the replies the shell never asks for"
  (def src (input/string-source (string (csi "I") (csi "O") (csi "?1u") "\e]11;rgb:0000/0000/0000\e\\"
                                        "\eP>|xterm(370)\e\\" "z")))
  (def in (input/read-key src true))
  (check (and (msg/is? in :focus) (= true (in :in))) "a focus-in report is the focus")
  (def out (input/read-key src true))
  (check (and (msg/is? out :focus) (= false (out :in))) "a focus-out report is its loss")
  (check (nil? (input/read-key src true)) "a kitty keyboard query answer is nothing")
  (def bgm (input/read-key src true))
  (check (and (msg/is? bgm :background) (deep= [0 0 0] (tuple ;(bgm :rgb)))) "a background report is its colour")
  (def v (input/read-key src true))
  (check (and (msg/is? v :terminal-version) (= "xterm(370)" (v :name))) "a DCS version report is its name")
  (check (key-is (input/read-key src true) "z" :text "z") "and the key after them still decodes"))

(deftest "decoder reads one bracketed paste"
  (def m (key-from-string (string (csi "200~") "hello\nworld" (csi "201~"))))
  (check (and (msg/is? m :paste) (= "hello\nworld" (m :text))) "the paste arrives as one message"))

(deftest "decoder reads sgr mouse at one-based cells"
  (defn mouse-from [s] (key-from-string (csi (string "<" s))))
  (def m (mouse-from "0;1;1M"))
  (check (and (msg/is? m :mouse) (= :click (m :kind)) (= :left (m :button)) (= 1 (m :x)) (= 1 (m :y))))
  (def w (mouse-from "65;3;4M"))
  (check (and (= :wheel (w :kind)) (= :down (w :direction))) "cb 65 is wheel down")
  (check (= :left ((mouse-from "66;1;1M") :direction)) "cb 66 is wheel left")
  (check (= :right ((mouse-from "67;1;1M") :direction)) "cb 67 is wheel right")
  (def r (mouse-from "2;1;1m"))
  (check (and (= :release (r :kind)) (= :right (r :button))) "a lowercase m is a release")
  (def mo (mouse-from "35;10;20M"))
  (check (and (= :motion (mo :kind)) (nil? (mo :button)) (= 10 (mo :x)) (= 20 (mo :y))) "a bare motion")
  (def dr (mouse-from "32;1;1M"))
  (check (and (= :motion (dr :kind)) (= :left (dr :button))) "a drag carries its button")
  (check (= :button-8 ((mouse-from "128;1;1M") :button)) "cb 128 is button 8"))

(deftest "widths"
  (check (= 2 (width/codepoint-width 0x65E5)) "an ideograph is two columns")
  (check (= 0 (width/codepoint-width 0x200B)) "a zero-width space is none")
  (check (= 1 (width/codepoint-width (chr "a"))))
  (check (= 3 (width/char-count "aé日")) "codepoints, not bytes")
  (check (= 3 (width/next-boundary "aé" 1)) "é is two bytes")
  (check (= 1 (width/prev-boundary "aé" 3))))

(defn painted-row [buf y] (screen/row-text buf y))

(deftest "parser carries osc8 links and stores sgr as parameter strings"
  (def open "\e]8;;https://example.com\e\\")
  (def close "\e]8;;\e\\")
  (def b (screen/parse-styled-string [(string open "ab" close "cd")] 10 1))
  (check (= "https://example.com" ((screen/cell b 0 0) :link)))
  (check (= "https://example.com" ((screen/cell b 1 0) :link)))
  (check (nil? ((screen/cell b 2 0) :link)))
  (def c (screen/parse-styled-string ["\e[31ma\e[38;2;1;2;3mb\e[48;5;7mc\e[1;4md\e[0me"] 10 1))
  (check (= "31" ((screen/cell c 0 0) :fg)) "a basic colour is its number")
  (check (= "38;2;1;2;3" ((screen/cell c 1 0) :fg)) "truecolor is the whole run")
  (check (= "48;5;7" ((screen/cell c 2 0) :bg)) "a 256-colour bg too")
  (check (= (bor screen/attr-bold screen/attr-underline) ((screen/cell c 3 0) :attrs)))
  (check (let [r (screen/cell c 4 0)] (and (nil? (r :fg)) (nil? (r :bg)) (zero? (r :attrs))))))

(deftest "parser lays glyphs out by their width and wraps an overwide row"
  (def b (screen/parse-styled-string [(string "a\t日b" (string/from-bytes 0xE2 0x80 0x8B) "c")] 10 1))
  (check (= "a 日bc" (string/trimr (painted-row b 0))))
  (check (= 2 ((screen/cell b 2 0) :width)) "the ideograph takes two columns")
  (check (= 0 ((screen/cell b 3 0) :width)) "its trailing cell is width 0")
  (def w (screen/parse-styled-string ["abcdef" "xy"] 4 3))
  (check (= "abcd" (painted-row w 0)))
  (check (= "ef  " (painted-row w 1)) "the overflow wraps to the next screen row")
  (check (= "xy  " (painted-row w 2))))

(deftest "paint-rows lays rows at a position, cuts and wraps when asked"
  (def b (screen/parse-styled-string ["abcdef" "ghijkl"] 6 3))
  (screen/paint-rows b ["XY" "Z"] :x 2 :y 1)
  (check (= "abcdef" (painted-row b 0)))
  (check (= "ghXYkl" (painted-row b 1)))
  (check (= "  Z   " (painted-row b 2)))
  (def c (screen/parse-styled-string ["abcdef" "ghijkl"] 6 2))
  (screen/paint-rows c ["XYZW"] :x 1 :width 2)
  (check (= "aXYdef" (painted-row c 0)) "cut at two columns")
  (check (= "ghijkl" (painted-row c 1)))
  (def d (screen/parse-styled-string ["abcdef" "ghijkl"] 6 2))
  (screen/paint-rows d ["XYZW"] :x 1 :width 2 :wrap true)
  (check (= "gZWjkl" (painted-row d 1)) "with WRAP the rest goes on below")
  (def e (screen/parse-styled-string ["\e[44mabcd"] 4 1))
  (screen/paint-rows e ["\e[31m▄\e[42m▀"] :x 1)
  (check (= "44" ((screen/cell e 1 0) :bg)) "no background of its own: the one under it shows")
  (check (= "42" ((screen/cell e 2 0) :bg)))
  (def f (screen/parse-styled-string ["a日b"] 4 1))
  (screen/paint-rows f ["X"] :x 2)
  (check (= "a Xb" (painted-row f 0)) "painting a wide glyph's right half blanks its left half"))

(defn painted-diff [before after w]
  (def out @"")
  (screen/render-diff (screen/parse-styled-string before w (length before))
                      (screen/parse-styled-string after w (length before)) out)
  (string out))

(deftest "painter writes only the changed cells, stepping between rows it is sure of"
  (def written (painted-diff ["abcd"] ["abXd"] 4))
  (check (string/find "\e[2C" written) "the cursor moves two columns right")
  (check (string/find "X" written))
  (check (not (string/find "a" written)) "the unchanged cells are not written")
  (check (= "\e[CX\e[B\bY" (painted-diff ["abc" "abc"] ["aXc" "aYc"] 3)) "down a row and back a column")
  (check (= "E\e[Bc" (painted-diff ["abc" "abc"] ["Ebc" "acc"] 3)) "past ASCII the column is certain")
  (check (= "é\e[2;2Hc" (painted-diff ["abc" "abc"] ["ébc" "acc"] 3)) "past a wider-risk glyph, absolutely")
  (check (= "\e[CX\e[2;2HY" (painted-diff ["ab" "ab"] ["aX" "aY"] 2)) "after a write into the last column"))

(deftest "program coalesces wheel turns"
  (def ms [(msg/mouse :wheel 1 1 :direction :up) (msg/mouse :wheel 1 1 :direction :up)
           (msg/mouse :wheel 1 1 :direction :down) (msg/key "a")])
  (def r (program/coalesce-wheel ms))
  (check (= 3 (length r)))
  (check (= 2 ((r 0) :count)) "two notches up fold into one message"))

(deftest "terminal pushes its own window title before the first and pops it at the end"
  (defn moves [was current] (def out @"") (terminal/apply-terminal-transitions was current out) (string out))
  (check (= "\e[22;0t\e]2;a · nodecode\e\\" (moves nil {:title "a · nodecode"}))
         "the first frame pushes the terminal's title, then writes OSC 2")
  (check (= "" (moves {:title "a"} {:title "a"})) "an unchanged title writes nothing")
  (check (= "\e]2;b\e\\" (moves {:title "a"} {:title "b"})) "a moved title is written, never pushed again")
  (check (= "\e]2;\e\\\e[23;0t" (moves {:title "a"} {})) "a title that goes resets and pops")
  (def out @"")
  (terminal/restore-window-title out)
  (check (= "\e]2;\e\\\e[23;0t" (string out)) "the exit restore: an empty OSC 2, then the pop"))

(deftest "program lends the terminal out and takes it back whole"
  # The terminal is one end of a loopback connection: the frames written
  # to it are read at the other end, and the keys written there are what
  # the input fiber reads.
  (def server (net/server "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (def tty (net/connect "127.0.0.1" port))
  (def far (net/accept server))
  (def raw @[])
  (def errors @[])
  (def p (program/make-program @{} :update (fn [model m] [model nil true]) :view (fn [_] nil)
                               :errors (fn [where err fiber] (array/push errors [where err]))))
  (put p :tty tty)
  (put p :running true)
  (put p :raw-mode [(fn [] (array/push raw :enter)) (fn [] (array/push raw :exit))])
  (put-in p [:renderer :last-view] @{:alt-screen true :mouse-mode :cell-motion :keyboard-enhancements true})
  (put-in p [:renderer :last-buffer] @{:width 80 :height 24})
  (put p :input-fiber (ev/go (fn [] (program/input-loop p))))
  (ev/sleep 0.05)
  (var depth-while-lent nil)
  (def answer
    (program/hand-over
      p (fn []
          (array/push raw :borrowed)
          # A key typed while the terminal is lent is the borrower's.
          (ev/write far "a")
          (ev/sleep 0.1)
          (set depth-while-lent (length ((p :mailbox) :items)))
          {:type :lent})))
  (check (= :lent (answer :type)) "the borrower's answer comes back")
  (check (deep= @[:exit :borrowed :enter] raw) "raw mode left for the borrower and entered after")
  (check (= 0 depth-while-lent) "the input fiber reads nothing while the terminal is lent")
  (check (nil? (get-in p [:renderer :last-buffer])) "the next frame paints whole")
  (check (nil? (p :input-hold)) "the input is let go")
  (def written @"")
  (while (not (string/find "\e[?1004h" written))
    (ev/read far 4096 written 2))
  (def left (string/find "\e[?1049l" written))
  (check (and left (string/find "\e[?1002l" written) (string/find "\e[<u" written))
         "the alternate screen, mouse and kitty keyboard are undone")
  (check (and left (< left (string/find "\e[?1004l" written)) (< (string/find "\e[?1004l" written) (string/find "\e[?1004h" written)))
         "focus reports off before the borrower, back after")
  (check (wait-until (fn [] (find |(and (msg/is? $ :key) (= "a" ($ :code))) ((p :mailbox) :items))) 2)
         "the input fiber reads again once the terminal is back")
  (check (empty? errors) "nothing was reported")
  (put p :running false)
  (:close far) (:close tty) (:close server))

(finish)
