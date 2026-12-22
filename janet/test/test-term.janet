# test-term.janet -- the terminal core: the key decoder, display widths,
# the styled-row parser, the painter's diff, the program's wheel coalescing,
# its hand-over of the terminal, and the force-quit watchdog (its pure
# parts, its thread, and a process wedged under it).
# Cases ported from upstream test/term/input-test.lisp and screen-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/term/input)
(import /nodecode/term/message :as msg)
(import /nodecode/term/screen)
(import /nodecode/term/width)
(import /nodecode/term/program)
(import /nodecode/term/render)
(import /nodecode/term/terminal)
(import /nodecode/term/watchdog)
(import /nodecode/util)
(import /nodecode/sys)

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
  (check (key-is (key-from-string "\e\e[B") :down :mod msg/mod-alt) "ESC ESC [ B is Alt+Down, nothing typed")
  (check (key-is (key-from-string "\e\eOA") :up :mod msg/mod-alt) "ESC ESC O A is Alt+Up")
  (check (key-is (key-from 27 1) "a" :mod (bor msg/mod-ctrl msg/mod-alt)))
  (check (key-is (key-from 27 120) "x" :mod msg/mod-alt) "ESC x is Alt+x")
  (check (key-is (key-from 27 127) :backspace :mod msg/mod-alt) "ESC DEL is Alt+Backspace")
  (check (key-is (key-from 27) :escape) "a lone ESC is the Escape key"))

(deftest "decoder reads csi keys"
  (each [s k] [["A" :up] ["B" :down] ["C" :right] ["D" :left] ["H" :home] ["F" :end]
               ["2~" :insert] ["3~" :delete] ["5~" :page-up] ["6~" :page-down]
               ["1~" :home] ["4~" :end] ["7~" :home] ["8~" :end]]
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
  (check (key-is (key-from-string (csi "27;2;13~")) :enter :mod msg/mod-shift) "modifyOtherKeys' Shift+Enter (tmux)")
  (check (key-is (key-from-string (csi "27;5;97~")) "a" :mod msg/mod-ctrl) "and its Ctrl+a")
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

(deftest "decoder reads a bracketed paste that comes in several reads whole"
  (def body (string/repeat "line of text\n" 800))
  (def chunks @[(string/slice body 4096) (csi "201~")])
  (var src nil)
  (set src (input/source (string (csi "200~") (string/slice body 0 4096))
                         (fn [gap] (if-let [c (first chunks)]
                                     (do (array/remove chunks 0) (buffer/push (src :buf) c) true)
                                     false))))
  (def m (input/read-key src true))
  (check (and (msg/is? m :paste) (= body (m :text))) "one paste, every byte")
  (check (empty? chunks) "the end marker read"))

(deftest "program: an immediate command runs at once, not behind a busy worker"
  (def p (program/make-program @{} :update (fn [model m] [model nil true]) :view (fn [_] nil)))
  (put p :running true)
  # No worker takes the queue: a queued command would wait there forever.
  (program/run-command p (fn [] (ev/sleep 30) nil))
  (program/run-command p (msg/immediate (fn [] {:type :copied})))
  (ev/sleep 0.05)
  (check (find |(= :copied ($ :type)) ((p :mailbox) :items)) "its message reached the loop")
  (check (= 1 (length ((p :commands) :items))) "the queued one still waits"))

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
  (check (= 1 (width/prev-boundary "aé" 3)))
  # A flag is two regional indicators (4 bytes each), one character.
  (def fr "a🇫🇷b")
  (check (= 9 (width/next-boundary fr 1)) "Right steps over the whole flag")
  (check (= 1 (width/prev-boundary fr 9)) "Left and Backspace too")
  (def two "🇫🇷🇪🇬")
  (check (= 8 (width/next-boundary two 0)))
  (check (= 16 (width/next-boundary two 8)) "the second flag pairs from the run's start")
  (check (= 8 (width/prev-boundary two 16)))
  (check (= 0 (width/prev-boundary two 8))))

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

(deftest "a flag (two regional indicators) is one glyph two columns wide"
  (def flag "\xF0\x9F\x87\xAA\xF0\x9F\x87\xAC")
  (def b (screen/parse-styled-string [(string "a" flag "b")] 6 1))
  (check (= flag ((screen/cell b 1 0) :char)) (string/format "both letters in its first cell: %q" ((screen/cell b 1 0) :char)))
  (check (= 2 ((screen/cell b 1 0) :width)) "two columns")
  (check (= 0 ((screen/cell b 2 0) :width)) "its trailing cell is width 0")
  (check (= "b" ((screen/cell b 3 0) :char)) "what follows stands after it"))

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
  (check (= "é\e[Bc" (painted-diff ["abc" "abc"] ["ébc" "acc"] 3)) "past a letter every terminal agrees on, stepping")
  (check (= "😀\e[2;2Hc" (painted-diff ["abc" "abc"] ["😀c" "acc"] 3)) "past an emoji, absolutely")
  (check (= "😀\e[1;4HX" (painted-diff ["abcd"] ["😀cX"] 4)) "along its own row too: a width that differs stays the emoji's")
  (check (= "\e[CX\e[2;2HY" (painted-diff ["ab" "ab"] ["aX" "aY"] 2)) "after a write into the last column"))

(defn terminal-row
  "What a terminal shows of the row BEFORE once WRITTEN reached it, one that
  gives a mark of WIDTHLESS no column and draws it on the letter before."
  [before written widthless]
  (def cells (array ;(width/glyphs before)))
  (var at 0)
  (var i 0)
  (while (< i (length written))
    (if-let [[to past] (peg/match ~(* (+ (/ "\r" ,(fn [&] 0))
                                         (* "\e[1;" (/ (number :d+) ,dec) "H")
                                         (* "\e[" (/ (+ (number :d+) (constant 1)) ,|(+ at $)) "C"))
                                      ($)) written i)]
      (do (set at to) (set i past))
      (let [[cp n] (width/decode written i)
            ch (string/slice written i (+ i n))]
        (cond (or (index-of cp widthless) (zero? (width/codepoint-width cp))) (put cells (dec at) (string (cells (dec at)) ch))
              (do (put cells at ch) (++ at)))
        (+= i n))))
  (string/join cells))

(deftest "painter leaves no old cell beside a Hindi vowel sign, whatever width the terminal gives it"
  (def before "stop the activity")
  (def after "दुनिया is here    ")
  (def written (painted-diff [before] [after] 17))
  (check (string/find "\e[1;4H" written) (string/format "past the sign, absolutely: %q" written))
  (check (= after (terminal-row before written [])) "a terminal with the app's table")
  # Each sign on its letter, the column it would have a blank.
  (check (= "दुनि या  is here    " (terminal-row before written [0x93F 0x93E])) "a terminal that gives it none")
  (check (= after (terminal-row "दुनिया was there  " (painted-diff ["दुनिया was there  "] [after] 17) []))
         "a row that held one is written whole")
  (check (= "\e[2Cc" (painted-diff ["ab "] ["abc"] 3)) "a row without one is not"))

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

(deftest "the exit path's bytes are one pure sequence"
  (def all (string "\e[?1002l\e[?1003l\e[?1006l" (if util/windows? "\e[<u\e[>4m\e[?9001l" "\e[<u\e[>4m")
                   "\e]2;\e\\\e[23;0t\e[?1049l\e[?7h"
                   "\e[?1004l\e[?2031l\e[?2004l\e[0 q\e[?25h"))
  (check (= all (terminal/exit-sequence)) "no frame known: every mode undone, then the session's")
  (check (= "\e[?1049l\e[?7h\e[?1004l\e[?2031l\e[?2004l\e[0 q\e[?25h" (terminal/exit-sequence {:alt-screen true}))
         "a frame's modes only, then the session's")
  (check (string/find "\e_Ga=d\e\\" (terminal/exit-sequence {} true)) "kitty images are deleted when there were some")
  (def out @"")
  (terminal/exit-modes out)
  (check (string/has-suffix? (string out) (terminal/exit-sequence)) "the session's modes are exit-modes' own bytes"))

(deftest "watchdog counts Ctrl+C as the tty sends it"
  (check (= [2 ""] (watchdog/scan-ctrl-c "" "\x03ab\x03")) "the C0 byte, twice")
  (check (= [2 "\e[99;5"] (watchdog/scan-ctrl-c "" "\e[99;5u\e[99;5:3u\e[99;69u\e[99u\e[99;7u\e[99;5"))
         "kitty's press and ctrl+caps lock count; a release, a plain c and ctrl+alt do not; a cut escape is carried")
  (check (= [1 ""] (watchdog/scan-ctrl-c "\e[99;5" "u\e[A")) "the carried escape completes in the next chunk")
  (check (= [0 ""] (watchdog/scan-ctrl-c "" "c\e[A\e[<0;1;2M")) "other keys and mouse reports are none"))

(deftest "watchdog counts win32-input-mode's Ctrl+C reports"
  (check (= [1 ""] (watchdog/scan-ctrl-c "" "\e[67;46;3;1;8;1_")) "the C key with Left Ctrl, its character 0x03")
  (check (= [1 ""] (watchdog/scan-ctrl-c "" "\e[67;46;0;1;4;1_")) "Right Ctrl, no character: still the C key")
  (check (= [0 ""] (watchdog/scan-ctrl-c "" "\e[67;46;3;0;8;1_")) "a release is no press")
  (check (= [0 ""] (watchdog/scan-ctrl-c "" "\e[67;46;0;1;10;1_")) "Ctrl+Alt+C is not Ctrl+C")
  (check (= [0 ""] (watchdog/scan-ctrl-c "" "\e[65;30;97;1;0;1_\e[67;46;99;1;0;1_")) "other keys, a bare c")
  (check (= [0 "\e[67;46;3;1;8"] (watchdog/scan-ctrl-c "" "\e[67;46;3;1;8")) "a report cut short is carried")
  (check (= [1 ""] (watchdog/scan-ctrl-c "\e[67;46;3;1;8" ";1_")) "and counted once it completes")
  (check (= [1 ""] (watchdog/scan-ctrl-c "" "\x03\e[67;46;3;1;8;1_" true))
         "escapes only (the console's text): the report counts, the C0 byte is its record's")
  (check (watchdog/win32-ctrl-c? 0x43 0 true 0x08) "Left Ctrl+C")
  (check (watchdog/win32-ctrl-c? 0 3 true 0) "a character 0x03 however typed")
  (check (not (watchdog/win32-ctrl-c? 0x43 3 false 0x08)) "a key-up")
  (check (not (watchdog/win32-ctrl-c? 0x43 0 true 0x09)) "AltGr (Right Alt with Left Ctrl)")
  (check (not (watchdog/win32-ctrl-c? 0x43 99 true 0x10)) "Shift+C"))

(deftest "watchdog's restore plan: termios on POSIX, the console's modes on Windows"
  (def o {:device "/dev/tty" :stty "/dev/tty" :attributes "saved"})
  (check (= [[:write "/dev/tty" "BYTES"] [:tty-attributes "/dev/tty" "saved"]] (watchdog/restore-plan o @{:restore "BYTES"}))
         "the exit bytes, then the attributes raw mode saved")
  (check (= [:tty-attributes "/dev/tty" :sane] (last (watchdog/restore-plan {:device "/dev/tty" :stty "/dev/tty"} @{:restore ""})))
         "stty sane's attributes when none were saved")
  (check (= [] (watchdog/restore-plan o @{:restore "BYTES" :restored true})) "a restored terminal is left alone")
  (def c {:console @{} :attributes [0x1F7 0x7 437 850]})
  (check (= [[:console-write "BYTES"] [:console-mode :in 0x1F7] [:console-mode :out 0x7] [:code-pages 437 850]]
            (watchdog/restore-plan c @{:restore "BYTES"}))
         "the console: the bytes to CONOUT$, then both modes and both code pages raw mode saved")
  (check (= [[:console-write "BYTES"] [:console-mode :in 0x1F7] [:console-mode :out 0x7]]
            (watchdog/restore-plan {:console @{} :attributes [0x1F7 0x7 65001 65001]} @{:restore "BYTES"}))
         "code pages that were UTF-8 already are left as raw mode left them")
  (check (= [:code-pages 65001 437] (last (watchdog/restore-plan {:console @{} :attributes [1 2 65001 437]} @{:restore ""})))
         "one changed: both put back")
  (check (= [[:console-write "BYTES"]] (watchdog/restore-plan {:console @{}} @{:restore "BYTES"}))
         "nothing saved: the bytes alone")
  (check (= [] (watchdog/restore-plan c @{:restore "BYTES" :restored true})) "restored: nothing"))

(deftest "watchdog pairs presses and fires only on a stale heartbeat"
  (check (not (watchdog/pair? nil 1)) "a first press is no pair")
  (check (watchdog/pair? 1 2.5 1.5) "a second within the window is")
  (check (not (watchdog/pair? 1 2.6 1.5)) "one after the window is not")
  (def g @{:acked 0 :force-after 1.5 :pair-window 1.5})
  (watchdog/observe g "\x03" 1 10)
  (check (nil? (g :pair-deadline)) "one press arms nothing")
  (watchdog/observe g "\x03" 2 11)
  (check (= 12.5 (g :pair-deadline)) "the second arms the deadline from its own time")
  (check (not (watchdog/force-due? g 12.4)) "not before the deadline")
  (check (watchdog/force-due? g 12.5) "at the deadline, unacknowledged: due")
  (watchdog/acknowledge g 1)
  (check (watchdog/force-due? g 13) "an acknowledgement short of the press's chunk leaves it due")
  (watchdog/acknowledge g 2)
  (check (and (nil? (g :pair-deadline)) (not (watchdog/force-due? g 13))) "the loop folded it: disarmed")
  (check (watchdog/force-due? @{:quit-deadline 5} 5) "a quit deadline is due regardless of the heartbeat")
  (check (not (watchdog/force-due? @{:quit-deadline 5} 4.9)) "and not before"))

(defn- ctrl-c-record
  "One INPUT_RECORD: a key-down of Left Ctrl+C, as the console reads it."
  []
  (def b (buffer/new-filled terminal/console-record-bytes 0))
  (each [at v] [[0 1] [4 1] [8 1] [10 0x43] [14 3] [16 0x08]] (put b at v))
  b)

(defn- key-record
  "One INPUT_RECORD: a key-down whose character is the byte B."
  [b]
  (def r (buffer/new-filled terminal/console-record-bytes 0))
  (each [at v] [[0 1] [4 1] [8 1] [14 b]] (put r at v))
  r)

(defn- guard-on-input
  "A watchdog over input the test sends, its exit a channel: on POSIX a
  pipe; on Windows, where a pipe's stream belongs to the thread that made
  it, a console of the test's (native-console's shape) whose records come
  from a thread channel.  Answers [guard send exited], SEND taking bytes:
  each a key-down record on the console, 0x03 as Left Ctrl+C.  VIA, :pipe
  or :console, picks one off Windows."
  [device &named force-after via]
  (def exited (ev/thread-chan 4))
  (def common [:restore "RESTORE" :force-after (or force-after 0.3) :window 1
               :exit (fn [code] (ev/give exited code))])
  (if (or util/windows? (= via :console))
    (let [feed (ev/thread-chan 64)
          console @{:records (fn [seconds]
                               (if (pos? (ev/count feed)) (ev/take feed) (do (ev/sleep seconds) @"")))
                    :write (fn [_] nil) :set-mode (fn [&] nil) :set-code-pages (fn [&] nil)}]
      [(watchdog/start :console console ;common)
       (fn [bytes] (ev/give feed (buffer ;(map |(if (= $ 3) (ctrl-c-record) (key-record $)) bytes))))
       exited])
    (let [[r w] (os/pipe)]
      [(watchdog/start :input r :device device :stty false ;common)
       (fn [bytes] (ev/write w bytes))
       exited])))

(defn- guard-on-pipe
  "A watchdog reading a pipe, its exit a channel, its restore bytes in a file."
  [device &named force-after]
  (def [r w] (os/pipe))
  (def exited (ev/thread-chan 4))
  (def g (watchdog/start :input r :device device :stty false :restore "RESTORE"
                         :force-after (or force-after 0.3) :window 1
                         :exit (fn [code] (ev/give exited code))))
  [g w exited])

(defn- taken-within [ch seconds]
  (try (ev/with-deadline seconds (ev/take ch)) ([_] nil)))

(deftest "watchdog thread forwards keys and forces a wedged exit"
  # On Windows a pipe's stream belongs to the thread that made it; the
  # console's reader is test-windows.janet's to drive.
  (unless (not-on-windows "the watchdog over a pipe" "a pipe cannot be read from another thread; see test-windows.janet")
    (def home (scratch-home "watchdog"))
    (def device (util/path-join home "tty"))
    (let [[g w exited] (guard-on-pipe device)]
      (check g "the guard starts")
      (ev/write w "hello")
      (check (= [1 "hello"] (watchdog/take-chunk g)) "a chunk is forwarded whole, numbered")
      (ev/write w "\x03") (watchdog/take-chunk g)
      (ev/write w "\x03") (def [serial] (watchdog/take-chunk g))
      (watchdog/ack g serial)
      (check (nil? (taken-within exited 0.6)) "a loop that acknowledges the pair is left to its ladder")
      (ev/write w "\x03\x03")
      (def t0 (os/clock :monotonic))
      (watchdog/take-chunk g)
      (check (= watchdog/forced-exit-code (taken-within exited 2)) "an unacknowledged pair forces the exit")
      (check (< (- (os/clock :monotonic) t0) 0.6) "within the window")
      (check (= "RESTORE" (string (slurp device))) "the terminal is handed back first")
      (check (= :ended (watchdog/take-chunk g)) "the input ends with it"))
    (os/rm device)
    (let [[g w exited] (guard-on-pipe device)]
      (watchdog/arm-quit g "BYTES")
      (check (= watchdog/forced-exit-code (taken-within exited 2)) "a quit that never finishes is forced")
      (check (= "BYTES" (string (slurp device))) "with the exit bytes the program gave"))
    (os/rm device)
    (let [[g w exited] (guard-on-pipe device)]
      (watchdog/arm-quit g)
      (watchdog/restored g)
      (watchdog/stop g)
      (check (= watchdog/forced-exit-code (taken-within exited 2)) "a stopped reader keeps the quit deadline")
      (check (not (os/stat device)) "the restored terminal is not written again"))
    (let [[g w exited] (guard-on-pipe device)]
      (watchdog/stop g)
      (ev/write w "\x03\x03")
      (check (nil? (taken-within exited 0.6)) "stopped with no quit armed, the thread ends quietly"))
    (let [[g w exited] (guard-on-pipe device)]
      (watchdog/arm-quit g)
      (watchdog/settle g)
      (check (nil? (taken-within exited 0.6)) "a settled guard never fires"))
    (let [[g w exited] (guard-on-pipe device)]
      (ev/write w "ab")
      (watchdog/take-chunk g)
      (watchdog/pause g)
      (ev/write w "cd")
      (ev/sleep 0.1)
      (check (zero? (ev/count (g :data))) "paused, it reads nothing")
      (watchdog/resume g)
      (check (= [2 "cd"] (watchdog/take-chunk g)) "resumed, the keys come")
      (watchdog/settle g))))

(deftest "watchdog program: keys reach the model, a live loop keeps the pair"
  # The console reader runs off Windows too, over a console of the test's.
  (each via (if util/windows? [:console] [:pipe :console])
    (def home (scratch-home "watchdog"))
    (def device (util/path-join home (string "tty-2-" via)))
    (def [g send exited] (guard-on-input device :force-after 0.3 :via via))
    (def seen @[])
    (def p (program/make-program @{} :update (fn [model m] (array/push seen m) [model nil true]) :view (fn [_] nil)))
    (put p :running true)
    (put p :guard g)
    (put p :input-chan (ev/chan 16))
    # The relay is left waiting on the thread: cancelled, it would say so.
    (ev/go (fn [] (program/relay p)))
    (def fibers @[(ev/go (fn [] (program/input-loop p)))
                  (ev/go (fn [] (program/event-loop p)))])
    (send "a\x03")
    (ev/sleep 0.05)
    (send "\x03")
    (check (wait-until (fn [] (= 3 (length (filter |(msg/is? $ :key) seen)))) 2) (string via ": the keys are folded"))
    (check (nil? (taken-within exited 0.7)) (string via ": the loop acknowledged the pair: no forced exit"))
    (check (= 2 (p :acked-serial)) (string via ": the heartbeat carries the last chunk"))
    (program/send p (msg/quit))
    (check (= watchdog/forced-exit-code (taken-within exited 2)) (string via ": the quit arms the deadline"))
    (each f fibers (try (ev/cancel f "done") ([_] nil)))))

(deftest "watchdog ends a process wedged after its quit"
  # On Windows the wedge reads the console it shares with this process:
  # the Ctrl+C presses are records put on its input, and its raw mode must
  # be undone.  Under wine there is a console when wine runs on a terminal
  # (test/run-wine.janet under script(1)).
  (def console? util/windows?)
  (defn console-state [] [(sys/console-mode :in) (sys/console-mode :out) ;(sys/console-code-pages)])
  (def console-modes (when console? (try (sys/console-mode :in) ([_] nil))))
  (def before (when console-modes (console-state)))
  (if (and console? (nil? console-modes))
    (eprint "  (not checked: no console; under wine, run test/run-wine.janet on a terminal) " current)
    (do
      (def home (scratch-home "watchdog"))
      (each mode ["quit" "pair"]
        (def device (util/path-join home (string "wedge-" mode)))
        (def proc (os/spawn ["janet" "test/watchdog-wedge.janet" mode device] :p {:in :pipe :out :pipe :err :pipe}))
        (def ready (ev/read (proc :out) 64))
        (check (and ready (string/has-prefix? "ready" ready)) (string mode ": the wedge starts"))
        (def t0 (os/clock :monotonic))
        (when (= mode "pair")
          (if console?
            (sys/console-inject (buffer (ctrl-c-record) (ctrl-c-record)))
            (ev/write (proc :in) "\x03\x03")))
        (def code (try (ev/with-deadline 5 (os/proc-wait proc)) ([_] (os/proc-kill proc true) :hung)))
        (def took (- (os/clock :monotonic) t0))
        (check (= watchdog/forced-exit-code code) (string mode ": the watchdog exits it, status 1"))
        (check (< took 1.5) (string mode ": within the window (0.4s here), took " took))
        (check (string/find "forced exit" (string (ev/read (proc :err) :all))) (string mode ": and says so"))
        (if console?
          (check (deep= before (console-state))
                 (string mode ": the console's modes and code pages are put back, " (string/format "%j" (console-state))))
          (check (= "restored" (string (slurp device))) (string mode ": the terminal bytes are written")))
        (os/proc-close proc)))))

(deftest "a repaint paints the next frame whole over a cleared screen"
  (def r (render/make-renderer :width 4 :height 1))
  (def v (msg/make-view ["abcd"]))
  (render/render r v @"")
  (def again @"")
  (render/render r v again)
  (check (not (string/find "abcd" again)) "an unchanged frame writes no cells")
  (render/repaint r)
  (def whole @"")
  (render/render r v whole)
  (check (string/find "\e[2J" whole) "the screen cleared")
  (check (string/find "abcd" whole) "every cell written")
  (check (msg/is? ((msg/repaint-cmd)) :repaint) "the command's message"))

(deftest "an emoji with a skin tone, or emoji joined into one, is one glyph two columns wide"
  # Each part was its own 2-column cell and the joiners were dropped: a
  # thumb and a colour swatch, three people for a family.
  (def thumb "\xF0\x9F\x91\x8D\xF0\x9F\x8F\xBD")
  (def family "\xF0\x9F\x91\xA8\xE2\x80\x8D\xF0\x9F\x91\xA9\xE2\x80\x8D\xF0\x9F\x91\xA7")
  (def b (screen/parse-styled-string [(string "a" thumb "b" family "c")] 10 1))
  (check (= thumb ((screen/cell b 1 0) :char)) (string/format "the thumb and its tone in one cell: %q" ((screen/cell b 1 0) :char)))
  (check (= 2 ((screen/cell b 1 0) :width)) "two columns")
  (check (= "b" ((screen/cell b 3 0) :char)) (string/format "what follows stands after it: %q" (screen/row-text b 0)))
  (check (= family ((screen/cell b 4 0) :char)) "the family whole, its joiners kept")
  (check (= "c" ((screen/cell b 6 0) :char)) (string/format "after the family: %q" (screen/row-text b 0)))
  (check (= [2 (length family)] (width/glyph-at family 0)) "measured as it paints")
  (def s (string "a" family "b"))
  (check (= (+ 1 (length family)) (width/next-boundary s 1)) "the caret steps over the family whole")
  (check (= 1 (width/prev-boundary s (+ 1 (length family)))) "and back")
  (check (= [2 4] (width/glyph-at (string "\xF0\x9F\x91\xA8\xE2\x80\x8D") 0)) "a joiner with nothing after it is not part of the glyph"))

(deftest "a letter keeps the marks on it: one glyph of the letter's columns"
  # Each mark was a glyph of no width, and the painter dropped it: Thai and
  # Hindi lost their vowels, a decomposed é its accent.
  (each [s columns glyphs]
    [["สวัสดีครับ" 7 7] ["नमस्ते" 4 4] ["e\u0301te\u0301" 3 3]
     ["می\u200Cخواهم" 7 7] ["क\u094D\u200Dष" 2 2]
     ["\u1112\u1161\u11AB" 2 1] ["か\u3099" 2 1]]
    (def b (screen/parse-styled-string [(string s "|")] 20 1))
    (check (= (string s "|") (string/trimr (screen/row-text b 0))) (string/format "%s painted byte for byte: %q" s (screen/row-text b 0)))
    (check (= "|" ((screen/cell b columns 0) :char)) (string s ": what follows stands after its columns"))
    (check (= columns (sum (map |(get (width/glyph-at $ 0) 0) (width/glyphs s)))) (string s " measured as it paints"))
    (def out @"")
    (screen/render-diff nil b out)
    (check (string/find s out) (string s " sent in one go"))
    # The caret's steps are the glyphs', the same both ways.
    (var at 0)
    (def there @[0])
    (while (< at (length s)) (set at (width/next-boundary s at)) (array/push there at))
    (def back @[at])
    (while (pos? at) (set at (width/prev-boundary s at)) (array/insert back 0 at))
    (check (= glyphs (dec (length there))) (string/format "%s: %j" s there))
    (check (deep= there back) (string/format "%s: %j, back %j" s there back))))

(deftest "what shows nothing is still dropped, and marks heaped on a letter are cut"
  (defn painted [s] (string/trimr (screen/row-text (screen/parse-styled-string [s] 20 1) 0)))
  (check (= "ab" (painted "a\u200Eb\uFEFF\u202E")) "direction controls and a byte order mark")
  (check (= "x" (painted "\u0301x")) "a mark on nothing")
  (check (= "1 \u2764" (painted "1\uFE0F\u20E3 \u2764\uFE0F")) "a selector or a keycap where the letter's width stands")
  (def heap (string "a" (string/repeat "\u0301" 200)))
  (def cell (painted (string heap "b")))
  (check (string/has-suffix? "\u0301b" cell) "the next letter follows")
  (check (< (length cell) 70) (string (length cell) " bytes"))
  (check (= (length heap) (width/next-boundary (string heap "b") 0)) "one step for the caret all the same"))

(deftest "program: what still runs after it has quit prints no error of its stopped fibers"
  # On a terminal of its own: util-linux's `script' gives it one.
  (def script (and (= :linux (os/which)) (util/which "script")))
  (if-not script (eprint "  (not checked: no `script' to make a terminal)")
    (let [dir (scratch-home "term-quit")
          main (util/path-join dir "quit.janet")
          said (util/path-join dir "said")]
      (spit main ``
(import /nodecode/term/program)
(import /nodecode/term/message :as msg)
(def prog (program/make-program @{} :init (fn [_] nil) :update (fn [m _] [m nil]) :view (fn [_] @{:content ""})))
(ev/go (fn [] (ev/sleep 0.3) (put prog :running false)))
(program/run prog)
(ev/sleep 0.5)
(eprint "done")
(eflush)
(os/exit 0)
``)
      (util/run [script "-qec" (string "janet " main " 2>" said) "/dev/null"])
      (def text (string (try (slurp said) ([_] ""))))
      (check (string/find "done" text) text)
      (check (not (string/find "stopped" text)) text))))

(deftest "a window made smaller and back between two looks at its size is painted whole again"
  # Both sizes folded in one batch, the loop having been busy.
  (def p (program/make-program @{} :update (fn [model m] [model nil]) :view (fn [_] {:rows ["hi"]})))
  (def out @"")
  (render/render (p :renderer) {:rows ["hi"]} out)
  (render/render (p :renderer) {:rows ["hi"]} (buffer/clear out))
  (check (not (string/find "\e[2J" out)) "a frame like the last clears nothing")
  (program/handle-messages p [(msg/window-size 60 16) (msg/window-size 80 24)])
  (render/render (p :renderer) {:rows ["hi"]} (buffer/clear out))
  (check (and (string/find "\e[2J" out) (string/find "hi" out)) (string/format "cleared and painted whole: %j" out))
  # The same size twice as the poll sees it: only SIGWINCH tells.
  (if util/windows?
    (check (= 0 (terminal/terminal-resizes)) "a console tells of none")
    (do
      (def size (terminal/terminal-size))
      (render/resize (p :renderer) ;size)
      (put p :running true)
      (def looking (ev/go (fn [] (program/size-loop p))))
      (defn repaints [] (length (filter |(msg/is? $ :repaint) ((p :mailbox) :items))))
      (ev/sleep (* 1.5 program/size-poll-seconds))
      (check (= 0 (repaints)) "nothing happened: nothing painted")
      (sys/pid-signal (os/getpid) 28)
      (check (wait-until (fn [] (= 1 (repaints))) 2) "a size given again: painted whole")
      (put p :running false)
      (wait-until (fn [] (= :dead (fiber/status looking))) 2))))

(finish)
