# test-ui.janet -- the UI library (nodecode/ui/): text measure, cuts and
# wrap with wide glyphs and emoji, styles and their escapes, the canvas
# and its borders, the canvas through rows into a screen buffer and back,
# the screen passes, layout arithmetic (fixed, fit, grow, gaps, pads,
# borders, alignment, clipping, overflow, bounds, priorities, the kept
# end), layouts as row strings through pens, bars, panels, rails, scrolled
# viewports and overlays, the list's selection and
# window, the fuzzy query, the input field's caret editing, key hints, hit
# regions, toasts, progress and tables, and the gallery's dumped frame.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/tui/dialog)
(import /nodecode/util)
(import /nodecode/term/screen)
(import /nodecode/ui/text)
(import /nodecode/ui/style)
(import /nodecode/ui/canvas)
(import /nodecode/ui/layout)
(import /nodecode/ui/list)
(import /nodecode/ui/field)
(import /nodecode/ui/hints)
(import /nodecode/ui/hit)
(import /nodecode/ui/toast)
(import /nodecode/ui/progress)
(import /nodecode/ui/table)
(import /nodecode/ui/bar)
(import /nodecode/ui/panel)

(defn plain-rows "CANVAS's rows with no styling." [c] (canvas/rows c :paint (fn [t _] t)))

# ------------------------------------------------------------ text

(deftest "text measures as the cell painter paints"
  (check (= 5 (text/display-width "hello")))
  (check (= 4 (text/display-width "日本")) "a CJK glyph is two columns")
  (check (= 2 (text/display-width "🙂")) "an emoji is two columns")
  (check (= 1 (text/display-width "e\xCC\x81")) "a combining mark is none")
  (check (= 1 (text/display-width "\x07")) "a control is one column: its picture")
  (check (= "␇" (text/display-text "\x07")) "a control is pictured")
  (check (= "a␡b" (text/display-text "a\x7fb")) "DEL is pictured")
  (check (= [2 4] (text/char-width-at "🙂" 0)) "an emoji's columns and bytes")
  (check (= 0 (text/display-width "")))
  (check (= 6 (text/segs-width [{:text "ab"} {:text "日本"}])))
  (check (= "ab日本" (text/segs-text [{:text "ab"} {:text "日本"}]))))

(deftest "text cuts at a column, never inside a glyph"
  (check (= "日" (text/take-prefix "日本" 3)) "a wide glyph that would straddle the budget stays out")
  (check (= "日本" (text/take-prefix "日本" 4)))
  (check (= "hello" (text/clip "hello" 5)) "text that fits is untouched")
  (check (= "hel…" (text/clip "hello" 4)))
  (check (= "日…" (text/clip "日本語" 4)) "the ellipsis takes the column the glyph could not")
  (check (= "" (text/clip "hello" 1)) "no room for more than the mark paints nothing")
  (check (= "…lo" (text/clip-tail "hello" 3)) "the tail kept, the head marked")
  (check (= "…🙂" (text/clip-tail "ab🙂" 3)))
  (check (= "~/…/c/d" (text/clip-path "~/aaa/bbb/c/d" 8)) "a path keeps its head and whole trailing folders")
  (check (= "ab   " (text/pad "ab" 5)))
  (check (= "   ab" (text/pad "ab" 5 :right)))
  (check (= " ab  " (text/pad "ab" 5 :center)))
  (check (= "日… " (text/pad "日本語" 4 :left)) "a cut glyph leaves its column padded")
  (check (= 4 (text/display-width (text/pad "日本語" 4))))
  (check (= "abc" (text/strip-escapes "\e[1;38;2;1;2;3mabc\e[0m")) "SGR stripped")
  (check (= "link" (text/strip-escapes "\e]8;;http://x\e\\link\e]8;;\e\\")) "OSC 8 stripped"))

(deftest "text wraps at words, a word wider than the row broken"
  (check (deep= @["the quick" "brown fox"] (text/wrap "the quick brown fox" 10)))
  (check (deep= @["abcd" "efgh" "ij"] (text/wrap "abcdefghij" 4)) "a word wider than the row is the one hard break")
  (check (deep= @["日本" "語"] (text/wrap "日本語" 5)) "wide glyphs wrap by their columns")
  (check (deep= @["🙂🙂" "🙂"] (text/wrap "🙂🙂🙂" 4)))
  (check (deep= @[""] (text/wrap "" 5)) "empty text is one empty line")
  (check (deep= @[[0 4] [4 8]] (text/break-fragments "abcdefgh" 4 4)))
  (check (deep= @[[0 2] [2 6]] (text/break-fragments "abcdef" 2 4)) "the first row may be narrower")
  (check (deep= @["one" "tw…"] (text/cap-lines @["one" "two" "three"] 2 3)) "capped lines mark the cut"))

(deftest "a word wider than any row starts on the row it reaches, not under a lone bullet"
  (def url (string "https://example.com/" (string/repeat "abcdefghij/" 9)))
  (def t (string "• " url))
  (def rows (map (fn [[s e]] (string/slice t s e)) (text/break-fragments t 60 58 :soft true)))
  (check (string/has-prefix? "• https://example.com/" (first rows)) (string/format "%q" rows))
  (check (all |(string/has-suffix? "/" $) rows) (string "soft breaks after a slash: " (string/format "%q" rows)))
  (check (deep= @["see" "abcdefghij"] (text/wrap "see abcdefghij" 10)) "a word that fits a row of its own still moves down"))

(deftest "segments clip and wrap keeping their style"
  (def segs [{:text "red " :tone :r} {:text "green words" :tone :g}])
  (def clipped (text/clip-segs segs 8 :mark "…"))
  (check (= "red gre…" (text/segs-text clipped)))
  (check (= :g ((last clipped) :tone)) "the mark wears the style it cut")
  (check (= "Start a fresh…" (text/segs-text (text/clip-segs [{:text "Start a fresh session"}] 18 :mark "…")))
         "a cut through a word goes back to its start")
  (check (= "Unbreakable…" (text/segs-text (text/clip-segs [{:text "Unbreakablewords here"}] 12 :mark "…")))
         "but not past most of the room")
  (check (= "Name this session…" (text/segs-text (text/clip-segs [{:text "Name this session, or show its name"}] 18 :mark "…")))
         "a whole word before its comma stays")
  (check (= "A very long…" (text/segs-text (text/clip-segs [{:text "A very long…"} {:text "  the details"}] 16 :mark " … ")))
         "a part already cut wears one mark, not a second after it")
  (check (= segs (text/clip-segs segs 40)) "segments that fit are the same segments")
  (def rows (text/wrap-segs segs 10))
  (check (= 2 (length rows)))
  (check (= "red green" (text/segs-text (rows 0))) "the break falls between words")
  (check (= "words" (text/segs-text (rows 1))))
  (check (= :r (get-in rows [0 0 :tone])) "the first row keeps both styles")
  (check (= :g (get-in rows [0 1 :tone])))
  (check (deep= @["ab" "cd"] (map text/segs-text (text/wrap-segs [{:text "ab\ncd"}] 10))) "a newline starts a row")
  (def wide (text/wrap-segs [{:text "日本語 abc" :tone :w}] 6))
  (check (deep= @["日本語" "abc"] (map text/segs-text wide)))
  (check (all |(<= (text/segs-width $) 6) wide) "no wrapped row is wider than asked"))

# ------------------------------------------------------------ style

(deftest "colours resolve from rgb, hex, index and name"
  (check (= [1 2 3] (style/color [1 2 3])))
  (check (= [255 0 128] (style/color "#ff0080")))
  (check (= [205 0 0] (style/color :red)))
  (check (= [0 0 0] (style/color 16)) "index 16 is the cube's black")
  (check (= [238 238 238] (style/color 255)) "the grey ramp's top")
  (check (= 196 (style/rgb-to-ansi256 255 0 0)))
  (check (= [0 0 0] (style/sgr-rgb "38;2;0;0;0")))
  (check (= [255 0 0] (style/sgr-rgb "48;5;196")))
  (check (nil? (style/sgr-rgb "31")) "a basic colour names no rgb")
  (check (nil? (style/sgr-rgb nil)))
  (check (= [128 128 128] (style/blend-rgb [255 255 255] [0 0 0] 50))))

(deftest "styles become SGR under each profile"
  (def s (style/vstyle :fg [255 0 0] :bg :blue :bold true))
  (check (= "\e[1;38;2;255;0;0;48;2;0;0;205m" (style/sgr-prefix s :truecolor)))
  (check (= "\e[1;38;5;196;48;5;20m" (style/sgr-prefix s :ansi256)))
  (check (= "\e[1;91;44m" (style/sgr-prefix s :ansi)) "the nearest of the sixteen")
  (check (= "\e[1m" (style/sgr-prefix s :none)) "no colour under :none, the attributes kept")
  (check (= "\e[2;7m" (style/sgr-prefix (style/vstyle :fg [1 2 3] :dim true :reverse true) :none))
         "a dim ghost and a reversed selection stay told apart under NO_COLOR")
  (check (= "" (style/sgr-prefix (style/vstyle :fg [1 2 3] :bg [4 5 6]) :none)) "colours alone, nothing")
  (check (= "\e[1;38;2;255;0;0;48;2;0;0;205mhi\e[0m" (style/styled "hi" s)))
  (check (= "\e[1mhi\e[0m" (style/styled "hi" s :none)))
  (check (= "hi" (style/styled "hi" nil)) "no style, plain text")
  (check (= "" (style/styled "" s)) "nothing to paint, no escapes")
  (check (= "\e[7mx\e[0m" (style/styled "x" (style/vstyle :reverse true))))
  (check (= "\e[38;2;1;2;3m  \e[0m" (style/styled "  " {:fg [1 2 3] :dim true})) "faint on blanks only darkens a ground: none")
  (check (= "\e[2;38;2;1;2;3mab\e[0m" (style/styled "ab" {:fg [1 2 3] :dim true})) "a glyph keeps it")
  (check (= {:fg [1 1 1] :bold true} (style/style-with {:fg [1 1 1] :dim true} :bold true :dim false)))
  (check (= {:fg [9 9 9] :bg [2 2 2]} (style/inherit {:fg [1 1 1] :bg [2 2 2]} {:fg [9 9 9]})) "the inner style wins where it says")
  (check (= :none (style/color-profile :is-tty false)))
  (check (= :none (style/color-profile :getenv {"TERM" "xterm-256color" "COLORTERM" "truecolor" "NO_COLOR" "1"}))
         "NO_COLOR set: no colour at all, not 16 of them")
  (check (= :ansi256 (style/color-profile :getenv {"TERM" "xterm-256color" "NO_COLOR" ""})) "NO_COLOR set empty is unset")
  (check (= :truecolor (style/color-profile :getenv {"COLORTERM" "truecolor"})))
  (check (= :ansi256 (style/color-profile :getenv {"TERM" "xterm-256color"}))))

# ------------------------------------------------------------ canvas

(deftest "the canvas writes clipped text and keeps wide glyphs whole"
  (def c (canvas/make 6 2))
  (check (= 4 (canvas/write c 0 0 "日本" nil)) "the column after the text")
  (check (= "日本  " ((plain-rows c) 0)))
  (canvas/write c 1 0 "x" nil)
  (check (= " x本  " ((plain-rows c) 0)) "a glyph over the trailing half of a wide one blanks its leading half")
  (check (= 6 (text/display-width ((plain-rows c) 0))) "a row is always its width")
  (def d (canvas/make 5 1))
  (check (= 4 (canvas/write d 0 0 "ab日本" nil)) "a glyph that would pass the edge stops the text")
  (check (= "ab日 " ((plain-rows d) 0)))
  (def e (canvas/make 6 1))
  (canvas/write e 0 0 "abcdef" nil 3)
  (check (= "abc   " ((plain-rows e) 0)) "END stops the text early")
  (canvas/write e -2 0 "xyzw" nil)
  (check (= "zwc   " ((plain-rows e) 0)) "what falls left of the canvas is dropped")
  (canvas/write e 0 5 "q" nil)
  (check (= "zwc   " ((plain-rows e) 0)) "a row past the bottom is nothing"))

(deftest "the canvas draws borders of each kind"
  (def c (canvas/make 8 3))
  (canvas/box c 0 0 8 3 :title "Hi")
  (check (deep= @["╭─ Hi ─╮" "│      │" "╰──────╯"] (plain-rows c)))
  (canvas/box c 0 0 8 3 :kind :heavy)
  (check (= "┏━━━━━━┓" ((plain-rows c) 0)))
  (canvas/box c 0 0 4 3 :kind :double)
  (check (= "╔══╗━━━┓" ((plain-rows c) 0)) "a box drawn over another")
  (def s (canvas/make 8 3))
  (canvas/box s 0 0 8 3 :kind :square :title "a very long title")
  (check (= "┌─ a…──┐" ((plain-rows s) 0)) "a title too long for the edge is cut")
  (def a (canvas/make 3 2))
  (canvas/box a 0 0 3 2 :kind :ascii)
  (check (deep= @["+-+" "+-+"] (plain-rows a)))
  (def tiny (canvas/make 1 1))
  (canvas/box tiny 0 0 1 1)
  (check (= " " ((plain-rows tiny) 0)) "no border under 2 x 2"))

(deftest "a clip keeps draws inside it"
  (def c (canvas/make 6 3))
  (canvas/with-clip c [1 1 3 1]
    (fn []
      (canvas/fill c 0 0 6 3 nil)
      (canvas/write c 0 1 "abcdef" nil)
      (canvas/write c 0 0 "top" nil)
      (canvas/with-clip c [2 0 10 10] (fn [] (canvas/write c 0 1 "XXXXXX" nil)))))
  (check (deep= @["      " " bXX  " "      "] (plain-rows c)) "nested clips intersect")
  (check (nil? (c :clip)) "the clip is lifted after"))

(deftest "rows paint each run of one ink once"
  (def red (style/vstyle :fg [255 0 0]))
  (def c (canvas/make 4 1))
  (canvas/write c 0 0 "ab" red)
  (canvas/write c 2 0 "cd" nil)
  (check (= "\e[38;2;255;0;0mab\e[0mcd" ((canvas/rows c) 0)))
  (check (= "abcd" ((canvas/rows c :profile :none) 0)))
  (check (= "\e[91mab\e[0mcd" ((canvas/rows c :profile :ansi) 0)) "the nearest of the sixteen"))

(deftest "a canvas goes through rows into a screen buffer and back"
  (def red (style/vstyle :fg [255 0 0] :bg [0 0 255] :bold true))
  (def c (canvas/make 6 2))
  (canvas/box c 0 0 6 2 :ink red)
  (canvas/write c 1 0 "日🙂" red)
  (def buf (screen/make-buffer 10 4))
  (canvas/blit c buf 2 1)
  (check (= "  ╭日🙂╮  " (screen/row-text buf 1)) "the rows land at their place")
  (check (= "  ╰────╯  " (screen/row-text buf 2)))
  (def cell (screen/cell buf 3 1))
  (check (= "日" (cell :char)))
  (check (= 2 (cell :width)) "a wide glyph's leading half")
  (check (= 0 ((screen/cell buf 4 1) :width)) "its trailing half")
  (check (= "38;2;255;0;0" (cell :fg)) "the ink's foreground as the buffer keeps it")
  (check (= "48;2;0;0;255" (cell :bg)))
  (check (= screen/attr-bold (cell :attrs)))
  (check (= [255 0 0] (style/sgr-rgb (cell :fg))) "and back to the rgb it was")
  (check (nil? ((screen/cell buf 0 0) :fg)) "nothing painted outside the canvas")
  (def out @"")
  (screen/render-diff nil buf out)
  (check (string/find "╭日🙂" out) "the buffer paints the glyphs")
  # Past the emoji, whose width terminals disagree on, the next cell is placed absolutely.
  (check (peg/find ~(* "🙂" "\e[" :d+ ";" :d+ "H╮") out) "and the border after it where it belongs"))

(deftest "a wash recolours a screen buffer's cells"
  (def buf (screen/make-buffer 4 3))
  (screen/paint-rows buf ["\e[38;2;200;200;200mabcd" "\e[38;2;200;200;200mefgh" "\e[0mijkl"])
  (def spans (canvas/spans-outside 4 3 [1 1 2 1]))
  (check (deep= @[[0 0 3] [1 0 0] [1 3 3] [2 0 3]] spans) "every cell but the rectangle's")
  (def calls @[0])
  (canvas/wash buf spans :fg (fn [fg bg] (++ (calls 0)) (if fg "38;2;100;100;100" "38;2;1;1;1")))
  (check (= "38;2;100;100;100" ((screen/cell buf 0 0) :fg)))
  (check (= "38;2;200;200;200" ((screen/cell buf 1 1) :fg)) "the rectangle is left as it was")
  (check (= "38;2;1;1;1" ((screen/cell buf 0 2) :fg)))
  (check (= 2 (calls 0)) "each distinct colour pair computed once")
  (canvas/wash buf [[2 0 1]] :attrs |(bor $ screen/attr-reverse) :bg (fn [bg] "48;5;1"))
  (check (= screen/attr-reverse ((screen/cell buf 1 2) :attrs)))
  (check (= "48;5;1" ((screen/cell buf 0 2) :bg)))
  (check (nil? ((screen/cell buf 2 2) :bg)) "a span's last cell is its last"))

# ------------------------------------------------------------ layout

(defn fixed [w h &opt id] (layout/leaf @{:width w :height h :id id :size [w h]}))

(deftest "a row lays fixed and fitted children side by side, gaps between"
  (def el (layout/row {:gap 1} (fixed 3 1 :a) (layout/line "hello" :ink nil) (fixed 2 2 :b)))
  (check (= [12 2] (layout/measure el)) "its fit: their widths and gaps, the tallest")
  (layout/arrange el [0 0 20 2])
  (check (= [0 0 3 1] ((layout/find el :a) :rect)) "a fixed height kept")
  (check (= [4 0 5 1] (((el :children) 1) :rect)))
  (check (= [10 0 2 2] ((layout/find el :b) :rect))))

(deftest "grow children share what is left, by weight"
  (def el (layout/row {} (fixed 4 1) (layout/leaf @{:width :grow :id :g1}) (layout/leaf @{:width [:grow 2] :id :g2})))
  (layout/arrange el [0 0 14 1])
  (check (= 4 (get-in (layout/find el :g1) [:rect 2])) "one share of ten columns, and the odd column")
  (check (= 6 (get-in (layout/find el :g2) [:rect 2])) "two shares")
  (check (= 8 (get-in (layout/find el :g2) [:rect 0])))
  (def col (layout/column {:gap 1} (fixed 1 2) (layout/leaf @{:height :grow :id :g})))
  (layout/arrange col [0 0 5 10])
  (check (= [0 3 5 7] ((layout/find col :g) :rect)) "a column grows down"))

(deftest "padding and borders take from the inside"
  (def el (layout/column {:border :rounded :pad [1 2] :id :p} (layout/leaf @{:height :grow :id :in})))
  (layout/arrange el [2 1 20 10])
  (check (= [5 3 14 6] ((layout/find el :in) :rect)) "a border cell and the pad on each side")
  (check (= [5 3 14 6] (el :inner)))
  (check (= [6 4] (layout/measure (layout/column {:border :square :pad [1 2]} (fixed 0 0)))) "an empty box's fit is its frame")
  (check (= [10 7] (layout/measure (layout/row {:pad [1 2 3 4]} (fixed 4 3))))) "T R B L pads")

(deftest "alignment and justification place what does not fill"
  (def el (layout/row {:justify :center :align :center} (fixed 4 2 :a)))
  (layout/arrange el [0 0 10 6])
  (check (= [3 2 4 2] ((layout/find el :a) :rect)) "centred both ways")
  (def end (layout/row {:justify :end :align :end} (fixed 4 2 :a)))
  (layout/arrange end [0 0 10 6])
  (check (= [6 4 4 2] ((layout/find end :a) :rect)))
  (def between (layout/row {:justify :between} (fixed 2 1 :a) (fixed 2 1 :b) (fixed 2 1 :c)))
  (layout/arrange between [0 0 11 1])
  (check (deep= @[0 5 9] (map |(get-in (layout/find between $) [:rect 0]) [:a :b :c])) "the spare split between them")
  (def own (layout/row {} (layout/leaf @{:width 2 :height 1 :align :end :id :x})))
  (layout/arrange own [0 0 5 3])
  (check (= [0 2 2 1] ((layout/find own :x) :rect)) "a child's own :align"))

(deftest "what overflows is cut, the last first"
  (def el (layout/row {:gap 1} (fixed 6 1 :a) (fixed 6 1 :b) (fixed 6 1 :c)))
  (layout/arrange el [0 0 10 1])
  (check (= 6 (get-in (layout/find el :a) [:rect 2])))
  (check (= 2 (get-in (layout/find el :b) [:rect 2])) "the second cut to the room left")
  (check (= 0 (get-in (layout/find el :c) [:rect 2])) "the third has none")
  (def tall (layout/column {} (fixed 3 5 :a)))
  (layout/arrange tall [0 0 3 2])
  (check (= 2 (get-in (layout/find tall :a) [:rect 3])))
  (def c (layout/render (layout/row {} (layout/line "abcdefgh") (layout/line "xyz")) 5 1))
  (check (= "abcd…" ((plain-rows c) 0)) "a line cut with its mark, its neighbour pushed off")
  (def stack (layout/stack {:align :center} (fixed 2 1 :a) (layout/leaf @{:id :b :width :grow :height :grow})
                          (layout/leaf @{:id :c})))
  (layout/arrange stack [0 0 6 3])
  (check (= [2 1 2 1] ((layout/find stack :a) :rect)) "a stack centres a sized child")
  (check (= [0 0 6 3] ((layout/find stack :b) :rect)) "and fills with one that grows")
  (def plain (layout/stack {} (layout/leaf @{:id :c})))
  (layout/arrange plain [0 0 6 3])
  (check (= [0 0 6 3] ((layout/find plain :c) :rect)) "stretched by default"))

(deftest "a layout paints borders, fills and clipped leaves"
  (def el (layout/column {:border :rounded :title "T" :pad [0 1]}
                         (layout/line "hello world")
                         (layout/leaf @{:height 1 :paint (fn [c [x y w h] _] (canvas/write c (- x 3) y "0123456789" nil))})))
  (def c (layout/render el 9 4))
  (check (deep= @["╭─ T ───╮" "│ hell… │" "│ 34567 │" "╰───────╯"] (plain-rows c))
         "a leaf drawing past its rectangle is clipped to it"))

(deftest "bounds hold sizes, priorities shed whole children, :keep :end cuts the start"
  (def el (layout/row {} (layout/leaf @{:width :grow :max-width 3 :id :a}) (layout/leaf @{:width :grow :id :b})))
  (layout/arrange el [0 0 10 1])
  (check (= 3 (get-in (layout/find el :a) [:rect 2])) "a grow held at its max")
  (check (= [5 2] (layout/measure (layout/leaf @{:size [9 1] :max-width 5 :min-height 2}))) "fit bounded both ways")
  (def keys (layout/row {} (layout/leaf @{:width :grow :min-width 6 :id :text}) (fixed 4 1 :keys)))
  ((fn [k] (put k :priority 0)) (layout/find keys :keys))
  (layout/arrange keys [0 0 10 1])
  (check (= [6 4] [(get-in (layout/find keys :text) [:rect 2]) (get-in (layout/find keys :keys) [:rect 2])]) "both fit")
  (layout/arrange keys [0 0 9 1])
  (check (= 9 (get-in (layout/find keys :text) [:rect 2])) "too narrow: the keys go whole")
  (check ((layout/find keys :keys) :dropped))
  (layout/arrange keys [0 0 12 1])
  (check (not ((layout/find keys :keys) :dropped)) "and come back with the room")
  (def col (layout/column {:keep :end} (fixed 1 2 :head) (fixed 1 3 :body) (fixed 1 1 :foot)))
  (layout/arrange col [0 0 1 4])
  (check (= [0 -2 1 2] ((layout/find col :head) :rect)) "the start is cut off the top")
  (check (= [0 3 1 1] ((layout/find col :foot) :rect)) "the end stays in view")
  (layout/arrange col [0 0 1 8])
  (check (= [0 0 1 2] ((layout/find col :head) :rect)) "with room, as any column"))

(def dots @{:seg (fn [s] (string "<" (s :text) ">")) :blank |(string/repeat "." $)
            :pad |(string/repeat "_" $) :empty |(string/repeat "~" $)})

(deftest "a layout as row strings: leaves' rows side by side, gaps blank"
  (def el (layout/column {:keep :end}
            (layout/space :height 1)
            (layout/row {:pad [0 0 0 1] :gap 1} (layout/block ["ab" "cd"] :width 2) (layout/block ["x"] :width 1))
            (layout/space :height 1 :id :gap)))
  (check (deep= @["~~~~~~" ".ab.x." ".cd..." "~~~~~~" "~~~~~~"] (layout/strings el 6 5 :pen dots))
         "pads and gaps blank, a short leaf's rows blank, an empty row the pen's :empty")
  (check (deep= @[".ab.x." ".cd..." "~~~~~~"] (layout/strings el 6 3 :pen dots)) "a kept end drops the first rows")
  (check (= 2 (get-in (layout/find el :gap) [:rect 1])))
  (def plain (layout/strings (layout/row {:pad [0 0 0 2]} (layout/block ["hi"] :width 2)) 6 1 :pen layout/plain-pen))
  (check (deep= @["  hi  "] plain) "the plain pen's blanks are spaces")
  (def styled (layout/strings (layout/row {:pad [0 1]} (layout/block ["ok"] :width 2)) 4 2
                              :pen (layout/pen :profile :truecolor :ground [1 2 3])))
  (check (deep= @["\e[48;2;1;2;3m \e[0mok\e[48;2;1;2;3m \e[0m" "\e[48;2;1;2;3m    \e[0m"] styled)
         "ui/style's pen paints its ground"))

(deftest "a bar: the left lane cut, the first right lane that fits, the pad"
  (def left [{:text "title"}])
  (def rights [[{:text "long right lane"}] [{:text "short"}]])
  (def b (bar/fit left rights 20 :lead 1 :trail 1 :min-gap 2))
  (check (= "short" (((b :right) 0) :text)) "the first alternative that fits")
  (check (= "<title><        ><short>" (string/join (map |(string "<" ($ :text) ">") (b :segs)))) "flush right")
  (check (= ".<title><        ><short>_" (bar/render b 20 dots)) "lead blank, spacer a segment, trail the pad")
  (check (nil? ((bar/fit left rights 12 :lead 1 :trail 1 :min-gap 2) :right)) "none fits: the left alone")
  (check (= "<a very><…>__" (bar/render (bar/fit [{:text "a very long title"}] nil 9) 9 dots)) "cut with its mark, at the word")
  (def follow (bar/fit [{:text "go"}] [[{:text " esc" :link :stop}]] 10 :flush false))
  (check (= "<go>< esc>____" (bar/render follow 10 dots)) "a following lane: no spacer")
  (check (deep= @[[2 6 :stop]] (bar/spans follow :link)) "the spans of linked segments")
  (check (= "<  ><mid>__" (bar/render (bar/fit [{:text "mid"}] nil 7 :align :center) 7 dots)) "centred")
  (def filled (bar/fit left rights 20 :lead 1 :trail 1 :min-gap 2
                       :fill (fn [n] [{:text (string/repeat "=" n) :link :gauge}])))
  (check (= ".<title><========><short>_" (bar/render filled 20 dots)) "FILL takes the spacer's columns")
  (check (deep= @[[6 14 :gauge]] (bar/spans filled :link)) "and its segments' spans")
  (check (= "<  ><ab>______" (bar/render (bar/fit [{:text "ab"}] nil 10 :align :center :span 6) 10 dots))
         "centred as though SPAN wide")
  (def n (bar/node {:left [{:text "L"}] :right [[{:text "R"}]] :id :b}))
  (check (deep= @["<L><  ><R>"] (layout/strings n 4 1 :pen dots)) "a bar node lays itself at its width")
  (check (((layout/find n :b) :bar) :right) "and keeps what it laid")
  (def c (layout/render (layout/row {} (bar/node {:left [{:text "ab"}] :right [[{:text "z"}]]})) 6 1))
  (check (= "ab   z" ((plain-rows c) 0)) "a bar paints onto a canvas too"))

(deftest "panels, rails, scrolled viewports and overlays"
  (def pen (merge dots @{:on (fn [g] (merge dots @{:seg (fn [s] (string g (s :text)))}))}))
  (def el (panel/panel {:ground "#" :pad [0 1] :heading (bar/node {:left [{:text "T"}]})}
                       (bar/node {:left [{:text "body"}]})))
  (check (deep= @[".#T_____." ".#body__."] (layout/strings el 8 2 :pen pen)) "a panel's rows paint with the pen on its ground")
  (def r (panel/rail {:total 10 :offset 5 :thumb {:text "#"}}))
  (check (deep= @["." "." "<#>" "."] (layout/strings r 1 4 :pen dots)) "the thumb where the offset puts it")
  (check (deep= @["." "."] (layout/strings (panel/rail {:total 2 :offset 0 :thumb {:text "#"}}) 1 2 :pen dots))
         "no thumb while all rows show")
  (check (deep= @["<#>" "." "."] (layout/strings (panel/rail {:total 3 :visible 2 :offset 0 :thumb {:text "#"}}) 1 3 :pen dots))
         "the track as long as the rows in view")
  (def s (panel/scroll {:count 5 :offset 3 :row (fn [i w _] (string/repeat (string i) w)) :thumb {:text "#"}}))
  (check (deep= @["33333.." "44444.." "......<#>"] (layout/strings s 7 3 :pen dots)) "a viewport and its rail")
  (def o (panel/overlay (layout/block ["aaaa" "bbbb" "cccc"]) (layout/block ["XX"] :width 2)))
  (check (deep= @["aaaa" ".XX." "cccc"] (layout/strings o 4 3 :pen dots)) "a layer takes the rows it paints")
  (def c (layout/render (panel/overlay (layout/line "....") (layout/line "X")) 4 1))
  (check (= ".X.." ((plain-rows c) 0)) "laid over the cells on a canvas"))

# ------------------------------------------------------------ list

(deftest "the selection wraps and steps past headings"
  (check (= 0 (list/wrap-selection 4 5 1)) "past the end, the start")
  (check (= 4 (list/wrap-selection 0 5 -1)) "before the start, the end")
  (check (= 0 (list/wrap-selection 3 0 1)) "an empty list holds 0")
  (check (= 2 (list/wrap-selection 9 3 0)) "clamped first")
  (def rows [@{:heading true} @{:label "a"} @{:heading true} @{:label "b"}])
  (check (= 1 (list/past-headings rows 0 1)))
  (check (= 3 (list/past-headings rows 2 1)))
  (check (= 1 (list/past-headings rows 2 -1)))
  (check (= "b" ((list/selected-of rows 9) :label)) "a selection past the end is the last row")
  (check (nil? (list/selected-of [] 0))))

(deftest "the window moves just far enough to keep the selection"
  (check (= 0 (list/scroll-offset 20 3 0 5)) "in view: the window stays")
  (check (= 3 (list/scroll-offset 20 7 0 5)) "below: the selection becomes the last row")
  (check (= 2 (list/scroll-offset 20 2 6 5)) "above: it becomes the first")
  (check (= 15 (list/scroll-offset 20 19 18 5)) "never past the last full window")
  (check (deep= [4 0 5] (list/viewport 5 9 3 10)) "a list shorter than the window: all of it")
  (check (deep= [0 0 0] (list/viewport 0 0 0 5)))
  (check (= [0 2] (list/scrollbar-thumb 10 5 20 0)) "half the content, half the track")
  (check (= [8 2] (list/scrollbar-thumb 10 5 20 15)) "scrolled to the end, at the bottom")
  (check (= [nil nil] (list/scrollbar-thumb 10 5 5 0 :fits-nil true)) "no bar while it fits")
  # One row past the view: the thumb, rounded up, would fill the track and never move.
  (check (= [0 5] (list/scrollbar-thumb 6 6 7 0 :round-fn math/ceil :fits-nil true)) "a row short of the track at the top")
  (check (= [1 5] (list/scrollbar-thumb 6 6 7 1 :round-fn math/ceil :fits-nil true)) "and moved down at the end")
  (check (= :thumb (list/scrollbar-cell 2 3 4)))
  (check (= :track (list/scrollbar-cell 2 3 5))))

(deftest "a query ranks what answers it"
  (check (list/match-score "fo" ["foo"]))
  (check (nil? (list/match-score "zz" ["foo" "bar"])) "a token nothing answers rejects")
  (check (> (list/match-score "foo" ["foo"]) (list/match-score "foo" ["xfoo"])) "whole at the start ranks first")
  (check (list/match-score "gc" ["git-commit"]) "letters at word starts")
  (check (list/match-score "gc" ["GitCommit"]) "camelCase humps are word starts")
  (check (nil? (list/match-score "sessions" ["/models" "Show or change the main, auxiliary and decider models"]))
         "letters in order across a description answer nothing")
  (check (list/match-score "auxiliary" ["/models" "Show or change the main, auxiliary and decider models"])
         "a word the description holds still does")
  (def items [@{:l "barfoo"} @{:l "foo"} @{:heading true :l "foo"} @{:l "fxoxo"} @{:l "nope"}])
  (check (deep= @["foo" "barfoo" "fxoxo"]
                (map |($ :l) (list/rank items "foo" |(unless ($ :heading) [($ :l)]))))
         "best first, headings and misses out"))

(deftest "a list paints its window with marks and hits"
  (def c (canvas/make 6 3))
  (def hits (hit/regions))
  (def clicked @[])
  (def items ["a" "b" "c" "d" "e" "f"])
  (def offset (list/paint c 0 0 6 3 (length items) 4 0
                          (fn [i r sel] (canvas/write c 0 r (string (if sel ">" " ") (items i)) nil))
                          :marks-ink :m :hits hits :on-click |(array/push clicked $)))
  (check (= 2 offset) "the window brought down to the selection")
  (check (deep= @[" c   ▴" " d    " ">e   ▾"] (plain-rows c)) "marks say there is more each way")
  ((hit/at hits 3 1))
  (check (deep= @[3] clicked) "a click on a row runs its index"))

# ------------------------------------------------------------ field

(deftest "the append-only field takes a search box's keys"
  (check (= "ab" (field/edit "a" "b")))
  (check (= "a" (field/edit "ab" :backspace)))
  (check (= "日" (field/edit "日本" :backspace)) "Backspace takes a whole codepoint")
  (check (= "foo " (field/edit "foo bar  " "w" :ctrl true)) "Ctrl+W the trailing word and its blanks")
  (check (= "" (field/edit "foo" "u" :ctrl true)))
  (check (= "ab" (field/edit "ab" "c" :max 2)) "full, it takes no more")
  (check (nil? (field/edit "ab" :up)) "a key it does not know")
  (check (nil? (field/edit "ab" "x" :alt true))))

(deftest "the caret field edits where the caret stands"
  (def f (field/make "helo"))
  (check (= 4 (f :caret)))
  (field/key f :left)
  (field/key f "l")
  (check (= "hello" (f :text)))
  (check (= 4 (f :caret)))
  (field/key f :home)
  (field/key f :delete)
  (check (= "ello" (f :text)))
  (field/key f :end)
  (field/insert f " 日本")
  (field/key f :backspace)
  (check (= "ello 日" (f :text)) "Backspace a codepoint before the caret")
  (field/key f :left :ctrl true)
  (check (= 5 (f :caret)) "Ctrl+Left to the word's start")
  (field/key f "k" :ctrl true)
  (check (= "ello " (f :text)) "Ctrl+K to the end")
  (field/key f "w" :ctrl true)
  (check (= "" (f :text)) "Ctrl+W the word before")
  (check (field/key f :backspace) "Backspace at the start is still the field's")
  (check (not (field/key f :up)) "a key that is none of the field's")
  (field/insert f "abc")
  (field/key f "u" :ctrl true)
  (check (= "" (f :text)))
  (def g (field/make "abcdefghij"))
  (check (deep= ["efghij" 6] (field/view g 7)) "the caret at the end keeps a cell of its own")
  (put g :caret 2)
  (check (deep= ["abcdefg" 2] (field/view g 7)) "a caret in view scrolls nothing")
  (def w (field/make "日本語日本語"))
  (def [shown col] (field/view w 5))
  (check (= "本語" shown) "wide glyphs scroll whole")
  (check (= 4 col))
  (def c (canvas/make 8 1))
  (check (deep= [1 0] (field/paint c 1 0 6 (field/make) nil :placeholder "Search here")) "the caret at the start of an empty field")
  (check (= " Searc… " ((plain-rows c) 0)) "the placeholder cut to the field")
  (check (deep= [4 0] (field/paint c 1 0 6 (field/make "abc") nil)))
  (check (= " abc    " ((plain-rows c) 0))))

# ------------------------------------------------------------ hints, hits, toasts

(deftest "key hints fit what the row holds"
  (check (deep= @[["esc" "close"] "plain words" ["↑↓" "navigate"]]
                (hints/units "esc close  plain words  ↑↓ navigate" |(index-of $ ["esc" "↑↓"]))))
  (def units [[{:text "aaaa"}] [{:text "bbbb"}] [{:text "cccc"}]])
  (check (= "aaaa  bbbb" (text/segs-text (hints/fit units 12 {:text "  "}))) "whole units, two columns apart")
  (check (= "aaaa" (text/segs-text (hints/fit units 2 {:text "  "}))) "the first always")
  (def c (canvas/make 34 1))
  (def drawn @[])
  (hints/paint c 0 0 34 [["esc" "close"] ["enter" "open"] ["tab" "switch"]]
               :flash ["Saved" :ok] :on-key (fn [k s e] (array/push drawn [k s e])))
  (check (= " esc  close   enter  open    Saved" ((plain-rows c) 0)) "hints shed whole before the flash")
  (check (deep= @[["esc" 0 11] ["enter" 13 25]] drawn) "where each was drawn")
  (def c2 (canvas/make 40 1))
  (hints/paint c2 0 0 40 [["space" "on/off"] ["enter" "install"] ["tab" "hub"] ["esc" "close"]])
  (check (= " space  on/off   esc  close" (string/trimr ((plain-rows c2) 0)))
         "the way out kept at the end, the ones before it shed"))

(deftest "hit regions answer what lies under a cell"
  (def hits (hit/regions))
  (hit/add hits 1 2 5 :a :ha)
  (hit/add hits 1 4 8 :b)
  (hit/add-rect hits [0 3 3 2] :r)
  (check (= :a (hit/at hits 4 1)) "the first region holding the cell")
  (check (= :b (hit/at hits 5 1)) "TO is past the region")
  (check (= :ha (hit/at hits 2 1 :hover)))
  (check (nil? (hit/at hits 6 1 :hover)) "a region without a hover answers none")
  (check (= :r (hit/at hits 2 4)))
  (check (nil? (hit/at hits 3 4)))
  (check (hit/inside? [2 2 3 3] 4 4))
  (check (not (hit/inside? [2 2 3 3] 5 4)))
  (check (= :y (hit/seg-at [{:text "ab" :target :x} {:text "日本" :target :y} {:text "c"}] 10 14)) "a wide segment's columns")
  (check (nil? (hit/seg-at [{:text "ab" :target :x} {:text "c"}] 10 12))))

(deftest "toasts stack, expire and are found under the pointer"
  (def q @[])
  (toast/raise q @{:text "one" :born 0} 2)
  (toast/raise q @{:text "two" :born 5 :sticky true} 2)
  (toast/raise q @{:text "three" :born 9} 2)
  (check (deep= @["three" "two"] (map |($ :text) q)) "newest first, the oldest dropped")
  (def [kept went] (toast/expire q 10 2000))
  (check (deep= @["three" "two"] (map |($ :text) kept)))
  (check (not went))
  (def [kept2 went2] (toast/expire q 20 2000))
  (check (deep= @["two"] (map |($ :text) kept2)) "news past its time goes; the sticky stays")
  (check went2)
  (def placed (toast/stack q 60 20 (fn [t] [1 2 3]) :item-width 20))
  (check (deep= @[[37 3] [37 7]] (map |[($ 1) ($ 2)] placed)) "top right, a row apart")
  (check (empty? (toast/stack q 23 20 (fn [t] [1]) :item-width 20)) "too narrow a screen shows none")
  (check (= 1 (length (toast/stack q 60 8 (fn [t] [1 2 3]) :item-width 20))) "none passes the floor")
  (check (= "three" ((toast/at placed 40 4 20) :text)))
  (check (nil? (toast/at placed 40 6 20)) "the row between them is no toast")
  (def c (canvas/make 12 4))
  (check (= 4 (toast/paint c 0 0 12 @{:text "saved the file"})) "two lines and the border")
  (check (deep= @["╭──────────╮" "│ saved    │" "│ the file │" "╰──────────╯"] (plain-rows c))))

(deftest "progress fills by eighths and spinners turn"
  (check (deep= ["█████" "     "] (progress/bar 0.5 10)))
  (check (deep= ["██▌" "       "] (progress/bar 0.25 10)) "an eighth-cell remainder")
  (check (deep= ["" "    "] (progress/bar 0 4)))
  (check (deep= ["████" ""] (progress/bar 7 4)) "clamped full")
  (check (= 10 (sum (map text/display-width (progress/bar 0.33 10)))) "always its width")
  (defn gauge-text [& args] (string/join (map first (progress/gauge ;args))))
  (check (= "━━━━━─────" (gauge-text 0.5 10)) "used then rest")
  (check (= "━━━┃─────" (gauge-text 0.3 9 :tick 0.4)) "the tick past the fill")
  (check (= "━━━━━━┃━─" (gauge-text 0.9 9 :tick 0.7)) "the fill runs past the tick")
  (check (deep= @[:used :tick :used :rest] (map last (progress/gauge 0.9 9 :tick 0.7))) "each run's part")
  (check (= "─────────┃" (gauge-text 0 10 :tick 1)) "a tick at the end stays inside")
  (check (= 10 (sum (map |(text/display-width (first $)) (progress/gauge 0.33 10 :tick 0.85)))) "always its width")
  (def frames ["a" "b" "c"])
  (check (= "a" (progress/spinner frames 0 100)))
  (check (= "c" (progress/spinner frames 250 100)))
  (check (= "a" (progress/spinner frames 300 100)) "round again")
  (def c (canvas/make 12 1))
  (progress/paint c 0 0 12 0.5 :note "50%")
  (check (= "████     50%" ((plain-rows c) 0)) "the note after the bar, a column apart"))

(deftest "tables size columns and cut cells"
  (def cols [{:title "Name"} {:title "Size" :align :right} {:title "Note" :width :grow}])
  (def rows [["a" "1" "x"] ["日本" "200" "wide"]])
  (check (deep= @[4 4 6] (table/widths cols rows 18)) "fitted, then the rest grown")
  (check (deep= @[3 0 0] (table/widths cols rows 3 :gap 0)) "fitted columns give way from the last")
  (def c (canvas/make 18 4))
  (check (deep= [0 2] (table/paint c 0 0 18 4 cols rows :rule-ink :r :selected 1)))
  (check (deep= @["Name  Size  Note  " "──────────────────" "a        1  x     " "日本   200  wide  "] (plain-rows c)))
  (def d (canvas/make 10 2))
  (check (deep= [1 1] (table/paint d 0 0 10 2 [{:title "N" :width 3}] rows :offset 1)) "from the offset, as many as fit")
  (check (= "日… " (string/slice ((plain-rows d) 1) 0 (length "日… "))) "a cell cut with its mark"))

(deftest "a table row as segments, and a table as a layout element"
  (check (deep= [3 0] (table/place 2 5 :right)) "right: the room before")
  (check (deep= [1 2] (table/place 2 5 :center)) "centred: the odd column after")
  (check (deep= [0 0] (table/place 7 5 :left)) "a cell wider than its column has no room")
  (def cols [{:align :left} {:align :right} {:align :center}])
  (def sep {:text " | " :tone :rule})
  (def row (table/row-segs [[{:text "a"}] [{:text "22" :bold true}] [{:text "x"}]] [3 4 5] cols :sep sep))
  (check (= "a   |   22 |   x  " (text/segs-text row)) "placed in their columns, the separator between")
  (check (find |(and ($ :bold) (= "22" ($ :text))) row) "a cell's segments keep their keys")
  (check (= "a   |   22 |   x" (text/segs-text (table/row-segs [[{:text "a"}] [{:text "22"}] [{:text "x"}]] [3 4 5] cols :sep sep :open true)))
         "open: the last cell's trailing blanks left to the pad")
  (def el (table/node {:columns [{:title "Name"} {:title "N" :align :right}] :header {:bold true}
                       :rows [["alpha" "1"] [[{:text "日本" :fg [1 2 3]}] "22"]] :id :t}))
  (check (deep= [9 3] (layout/measure el)) "as wide as its fitted columns and gap, a row each and the header")
  (check (deep= @["Name    N" "alpha   1" "日本   22"] (layout/strings el 12 3 :pen layout/plain-pen))
         "the plain pen: the last cell open, nothing after it")
  (def painted (map text/strip-escapes (layout/strings el 12 3 :pen (layout/pen :profile :none))))
  (check (deep= @["Name    N   " "alpha   1   " "日本   22   "] painted) "a pen's pad closes each row")
  (check (deep= @["N…  " "a…  " "…   "] (map text/strip-escapes (layout/strings el 4 3 :pen (layout/pen :profile :none)))) "cells cut with an … to their columns when narrow")
  (def c (layout/render el 12 3))
  (check (deep= @["Name    N   " "alpha   1   " "日本   22   "] (plain-rows c)) "and onto a canvas"))

# ------------------------------------------------------------ the gallery

(deftest "the gallery dumps one frame"
  (def r (util/run ["janet" "examples/ui-gallery.janet" "--dump" "100x30"]))
  (check (zero? (r :code)) (string "the gallery ran: " (r :err)))
  (def rows (string/split "\n" (string/trimr (text/strip-escapes (r :out)) "\n")))
  (check (= 30 (length rows)) (string "a row a line: " (length rows)))
  (check (all |(= 100 (text/display-width $)) rows) "every row the frame's width")
  (def all-text (string/join rows "\n"))
  (each word ["UI gallery" "Files" "Search" "Progress" "Table" "quit"]
    (check (string/find word all-text) (string "the frame shows " word)))
  (check (string/find "\e[" (r :out)) "styled")
  (def bad (util/run ["janet" "examples/ui-gallery.janet" "--dump" "nonsense"]))
  (check (not (zero? (bad :code))) "a size it cannot read is refused"))

(deftest "text: a cut of trailing blanks only wears no ellipsis"
  (check (= "Spend" (text/clip "Spend      " 6)) "clip trims")
  (check (= "Spend…" (text/clip "Spending money" 6)) "a real cut keeps its mark")
  (check (deep= @["Spend  "] (map |($ :text) (text/clip-segs [{:text "Spend     "} {:text "  "}] 7 :mark "…")))
         "clip-segs cuts the blanks without a mark")
  (check (deep= @["continue" "… "] (map |($ :text) (text/clip-segs [{:text "continue  from a turn"}] 13 :mark " … ")))
         "the mark goes against the last word kept, no blank before it"))

(deftest "a picker row's badge stays whole when its title is cut"
  (def r (dialog/picker-row :label "Run ls -la and format output" :badge ["current" :success] :value 1 :detail "2m ago"))
  (def t (text/segs-text (dialog/dialog-entry-segs r false :columns [0 26 0] :room 60)))
  (check (string/find "current" t) t)
  (check (string/find "Run ls -la and…" t) t)
  (each w [12 14 16]
    (def n (text/segs-text (dialog/dialog-entry-segs r false :columns [0 w 0] :room 40)))
    (check (string/find "current" n) (string "a narrow column of " w " keeps it too: " n))))

(deftest "a path cut keeps its own separator and its width"
  (check (= `~\…\another-long-one\work` (text/clip-path `~\a-rather-long-folder-name\another-long-one\work` 28)))
  (each w [10 14 16 20]
    (check (<= (text/display-width (text/clip-path "/aa/bbbbbb/cccc/dd/work" w)) w) (string "fits " w))))

(deftest "a headline's qualifier gives way before the headline is cut"
  (def r (dialog/picker-row :key "7 days" :label "This week, $0.25 across 18 sessions and 240 calls"
                            :detail "since Dec 8 · API-equivalent prices" :mark "■" :detail-yields true))
  (defn line [room] (string ;(map |($ :text) (dialog/dialog-entry-segs r false :room room :columns [6 34 1]))))
  (check (= "■ 7 days  This week, $0.25 across 18 sessions and 240 calls" (line 76)) "narrow: the qualifier is dropped, the headline whole")
  (check (= "■ 7 days  This week, $0.25 across 18 sessions and 240 calls  since Dec 8 · API-equivalent prices" (line 116))
         "wide: it follows the headline"))

(deftest "the caret field: Alt+B and Alt+F by word, Ctrl+B and Ctrl+F by letter, Alt+D a word"
  (def f (field/make "alpha beta gamma"))
  (field/key f "b" :alt true)
  (check (= 11 (f :caret)) "Alt+B to the word's start")
  (field/key f "b" :alt true)
  (check (= 6 (f :caret)) "and the one before")
  (field/key f "f" :alt true)
  (check (= 10 (f :caret)) "Alt+F to the word's end")
  (field/key f "b" :ctrl true)
  (check (= 9 (f :caret)) "Ctrl+B a letter back")
  (field/key f "f" :ctrl true)
  (check (= 10 (f :caret)) "Ctrl+F a letter on")
  (field/key f "d" :alt true)
  (check (= "alpha beta" (f :text)) "Alt+D the word after")
  (check (= "alpha beta" (f :text)) "no b or f typed"))

(deftest "a long URL or word wraps with no one-letter row and no one-letter head"
  (def url "• https://example.com/another/very/long/path/to/some/page.html?query=parameter&other=value&third=thing&fourth=item")
  (for w 20 121
    (def rows (map (fn [[s e]] (string/slice url s e)) (text/break-fragments url w (- w 2) :soft true)))
    (check (all |(>= (text/display-width $) 4) (array/slice rows 1)) (string/format "%d: %q" w rows)))
  (check (deep= @["…&third=" "thing"] (map |(string/slice "…&third=thing" ;$) (text/break-fragments "…&third=thing" 12 12 :soft true)))
         "a query breaks after its =")
  (check (deep= @["other=value; the word" "Supercalifragilisticexp" "ialidocious and more"]
                (text/wrap "other=value; the word Supercalifragilisticexpialidocious and more" 23))
         "an overlong word starts a fresh row rather than one letter at a row's end")
  (check (deep= @["abcd" "efgh" "ij"] (text/wrap "abcdefghij" 4)) "a row of four still breaks where it runs out"))

(deftest "text/wrap: a hang indents the rows past the first, soft breaks a path after a folder"
  (check (deep= @["  [x] would" "      import" "      it"] (text/wrap "  [x] would import it" 12 :hang 6)))
  (check (deep= @["copy /aa/bb/" "     cc/dd"] (text/wrap "copy /aa/bb/cc/dd" 12 :hang 5 :soft true))
         (string/format "%j" (text/wrap "copy /aa/bb/cc/dd" 12 :hang 5 :soft true)))
  (check (deep= @["the quick" "brown fox"] (text/wrap "the quick brown fox" 10)) "no hang: as before"))

(deftest "a wrapped row never starts with the space a full row left behind"
  (def lines (text/wrap "Common weaknesses and trade-offs" 10))
  (check (deep= @["Common" "weaknesses" "and" "trade-offs"] lines) (string/format "%j" lines)))

(deftest "text/clip-path: a lone name under the head gets no '…/' for folders it does not have"
  (check (= "~/.no…ode" (text/clip-path "~/.nodecode" 9)) (text/clip-path "~/.nodecode" 9))
  (check (= "/.no…ode" (text/clip-path "/.nodecode" 8)) (text/clip-path "/.nodecode" 8))
  (check (= "~/…/.no…ode" (text/clip-path "~/a/.nodecode" 11)) "a folder dropped still says so"))

(deftest "a broken row never starts on a hyphen, a slash, a colon or closing CJK punctuation"
  (defn rows [t w soft] (map (fn [[s e]] (string/slice t s e)) (text/break-fragments t w w :soft soft)))
  (def banned (peg/compile ~(* (+ (set "-/:.,_=") "。" "，" "、" "）" "」" "！" "？"))))
  (def url "◦ 订阅 Feed: https://blog.example.net/feeds/all/atom/latest/entries/index.xml?format=atom&limit=50")
  (for w 14 41
    (def rs (rows url w true))
    (check (not (some |(string/has-suffix? "https:/" $) rs)) (string/format "%d: `://' whole: %j" w rs))
    (check (not (some |(peg/match banned $) (array/slice rs 1))) (string/format "%d: %j" w rs)))
  (def word "Pneumonoultramicroscopicsilicovolcanoconiosis-supercalifragilisticexpialidocious-antidisestablishmentarianism repeated")
  (for w 30 91
    (each soft [true false]
      (def rs (rows word w soft))
      (check (not (some |(string/has-prefix? "-" $) rs)) (string/format "%d soft %v: %j" w soft rs))))
  (check (deep= @["Pneumonoultramicroscopicsilicovolcanoconiosis-" "supercalifragilisticexpialidocious-antidisestablishmentarianism repeated"]
                (rows word 80 true))
         "a hyphen anywhere in the row is the break when the row runs out on the next one")
  (def zh "要坚持每天进步一点点吧。朋友之间真诚相待才能长久，这是我们大家都知道的道理。")
  (for w 8 41
    (def rs (rows zh w true))
    (check (not (some |(peg/match banned $) (array/slice rs 1))) (string/format "%d: %j" w rs))
    (check (= zh (string/join rs)) "nothing lost")))

(deftest "a wrap keeps a bracketed choice, a verb with its placeholder and a short parenthesis on one row"
  # A row breaks after a choice's `|', never inside `three quarters' or
  # between `switch' and `NAME', and before `(ZDR:', not after it.
  (defn rows-of [s w] (text/wrap s w))
  (defn split? [rows a b] (some |(and (string/has-suffix? a (rows $)) (string/has-prefix? b (get rows (inc $) "")))
                                (range (length rows))))
  (def evict "Usage: /evict [all|half|quarter|three quarters|PERCENT|through TURN] · Drop older turns")
  (def snaps "No action named “bogus”: /snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them")
  (def chans "Usage: /channels [status|setup CHANNEL|pair CODE|unpair USER|paired]")
  (def create "Use /profile create NAME [--blank | --clone-all] [--from NAME]")
  (def privacy "✗ Kept 30 days, linked to your account (ZDR: enterprise only)")
  (for w 40 71
    (def e (rows-of evict w))
    (each [a b] [["three" "quarters"] ["through" "TURN"]]
      (check (not (split? e a b)) (string/format "%d: %j" w e)))
    (check (all |(or (not (string/find "[" $)) (string/has-suffix? "|" $) (string/find "]" $)) e)
           (string/format "%d: a choice row ends after a `|': %j" w e))
    (def s (rows-of snaps w))
    (each [a b] [["switch" "NAME"] ["restore" "NAME,"] ["delete" "NAME"] ["rename" "NAME"] ["NAME" "NEW;"]]
      (check (not (split? s a b)) (string/format "%d: %j" w s)))
    (def c (rows-of chans w))
    (each [a b] [["setup" "CHANNEL"] ["pair" "CODE"] ["unpair" "USER"]]
      (check (not (split? c a b)) (string/format "%d: %j" w c)))
    (def p (rows-of create w))
    (each [a b] [["create" "NAME"] ["--blank" "|"] ["--from" "NAME]"]]
      (check (not (split? p a b)) (string/format "%d: %j" w p)))
    (def v (rows-of privacy w))
    (each [a b] [["(ZDR:" "enterprise"] ["enterprise" "only)"]]
      (check (not (split? v a b)) (string/format "%d: %j" w v))))
  (check (deep= @["Usage: /evict [all|half|quarter|three quarters|" "PERCENT|through TURN] · Drop older turns"] (rows-of evict 50))
         (string/format "%j" (rows-of evict 50)))
  # Held only while short: a long parenthesis wraps as words do.
  (def long "see (this is a rather long aside that cannot stay on one row of the text)")
  (check (= 4 (length (rows-of long 24))) (string/format "%j" (rows-of long 24))))

(deftest "text: a soft wrap breaks a token after its / or : where the rest then fits the next row"
  (check (deep= @["acmecorp/" "large-model-name-5-5"] (text/wrap "acmecorp/large-model-name-5-5" 22 :soft true))
         (string/format "%j" (text/wrap "acmecorp/large-model-name-5-5" 22 :soft true)))
  (check (deep= @["http://127.0.0.1:" "44485 now"] (text/wrap "http://127.0.0.1:44485 now" 20 :soft true))
         (string/format "%j" (text/wrap "http://127.0.0.1:44485 now" 20 :soft true)))
  (check (deep= @["/tmp/claude-0/s/" "277907002467/scratchpad/" "notes.txt"]
                (text/wrap "/tmp/claude-0/s/277907002467/scratchpad/notes.txt" 24 :soft true))
         (string/format "a long path breaks at its folders: %j"
                        (text/wrap "/tmp/claude-0/s/277907002467/scratchpad/notes.txt" 24 :soft true))))

(deftest "wrap: a row a break starts at a ` · ' is measured from the word after it, never the `·' alone"
  (def cert "Certificate CN=*.anthropic.com · valid\u00a02026-12-20 to\u00a02027-01-19 · SHA-256\u00a03ef56b8fb6dfbf6d…")
  (for w 14 30
    (def lines (text/wrap cert w :soft true))
    (check (not (find |(= "·" (string/trim $)) lines)) (string/format "%d: %j" w lines))
    (check (not (find |(string/has-prefix? "·" $) lines)) (string/format "%d: no row starts on the separator: %j" w lines)))
  (check (deep= @["Certificate CN=" "*.anthropic.com" "valid\u00a02026-12-20" "to\u00a02027-01-19"]
                (array/slice (text/wrap cert 17 :soft true) 0 4))
         (string/format "%j" (text/wrap cert 17 :soft true)))
  # At 9 columns `· Anthropic' would not fit a row, `Anthropic' does.
  (check (deep= @["model-a" "Anthropic"] (text/wrap "model-a · Anthropic" 9 :soft true))
         (string/format "%j" (text/wrap "model-a · Anthropic" 9 :soft true))))

(deftest "text/clip-path: a relative path keeps its leading ../ steps, which say where it starts"
  (check (= "../../…/home/fakeagent" (text/clip-path "../../agents/r38b/home/fakeagent" 25))
         (text/clip-path "../../agents/r38b/home/fakeagent" 25))
  (check (= "./…/e/f" (text/clip-path "./a/b/c/d/e/f" 7)) (text/clip-path "./a/b/c/d/e/f" 7))
  (check (= "…/d/eeeeee" (text/clip-path "a/b/c/d/eeeeee" 10)) "a path with no such steps is cut at its head as before"))

(deftest "text: a word that ends on the row's last column stays on that row"
  (defn rows [t w &opt literal] (map (fn [[s e]] (string/slice t s e)) (text/break-fragments t w w :literal literal)))
  (check (deep= @["aaaa bbbb" "cc"] (rows "aaaa bbbb cc" 9)) "`bbbb' fills the 9 columns: the row ends on it")
  (check (deep= @["ingestion pipeline for" "all"] (rows "ingestion pipeline for all" 22)) "a 22-column row holds a 22-column phrase")
  (check (deep= @["aaaa bbbb " "cc"] (rows "aaaa bbbb cc" 10)) "a row with room for the blank keeps it")
  (check (deep= @["aaaa bbbb"] (rows "aaaa bbbb " 9)) "a blank past the end of the text makes no empty row")
  (check (deep= @["aaaa " "bbbb cc"] (rows "aaaa bbbb cc" 9 true)) "typed text keeps the blank on the row the caret stands on"))

(deftest "text/clip-path: ../ steps so many they would leave a folder little room give way to their first"
  (check (= "../…/exp-test-dir/" (text/clip-path "../../../agents/r39b/home/exp-test-dir/" 22))
         (text/clip-path "../../../agents/r39b/home/exp-test-dir/" 22))
  (def deep "../../../../../../../../../../tmp/x/r39b/home/nothing-here/deeper/and/still/folders/here")
  (check (= "../…/deeper/and/still/folders/here" (text/clip-path deep 36)) (text/clip-path deep 36))
  (check (= "../../…/home/fakeagent" (text/clip-path "../../agents/r38b/home/fakeagent" 25)) "a few steps are still kept"))

(deftest "text: an emoji sequence measures and cuts as the one glyph it paints"
  # A skin-toned thumb measured 4 columns and a family 6, where the
  # screen and terminals draw 2: rows wrapped and clipped short.
  (def thumb "\xF0\x9F\x91\x8D\xF0\x9F\x8F\xBD")
  (def family "\xF0\x9F\x91\xA8\xE2\x80\x8D\xF0\x9F\x91\xA9\xE2\x80\x8D\xF0\x9F\x91\xA7")
  (check (= 2 (text/display-width thumb)) (string/format "the thumb: %d" (text/display-width thumb)))
  (check (= 2 (text/display-width family)) (string/format "the family: %d" (text/display-width family)))
  (check (= (string "ab" thumb) (text/take-prefix (string "ab" thumb "cd") 4)) "a cut never splits the tone from its thumb")
  (check (= "ab" (text/take-prefix (string "ab" family "cd") 3)) "nor a family"))

(deftest "text/wrap: Japanese after a space breaks between its characters, filling the row"
  # A run of wide characters was one word: one that fit a row went down
  # whole, leaving `項目一:' alone on a row with most of it blank.
  (def rows (text/wrap "項目一: 説明文がとても長くて折り返しが必要になる箇所です" 54 :soft true))
  (check (string/has-prefix? "項目一: 説明文が" (first rows)) (string/format "the first row filled: %q" rows))
  (check (= 54 (text/display-width (first rows))) (string/format "to its last column: %q" rows))
  (def kin (text/wrap "これは「テスト」です。とても長い文章。" 12))
  (check (not (some |(string/has-prefix? "。" $) kin)) (string/format "no row starts on a full stop: %q" kin))
  (check (not (some |(string/has-suffix? "「" $) kin)) (string/format "no row ends on an opening bracket: %q" kin)))

(deftest "text/wrap: a URL begun on a row keeps its host with its scheme, never 'https://' alone"
  # The break after `://' was the last soft one in the row, so the
  # scheme was left at the row's end and the host started the next.
  (def rows (text/wrap "Nested: see https://docs.example.org/guides/advanced/configuration/networking/proxies#section-two-point-five" 32 :soft true))
  (check (= "Nested: see" (first rows)) (string/format "the URL starts the next row: %q" rows))
  (check (= "https://docs.example.org/guides/" (get rows 1)) (string/format "scheme and host together, the row filled: %q" rows))
  (def short (text/wrap "see https://a.io/guides/advanced/configuration/networking/proxies" 32 :soft true))
  (check (= "see https://a.io/guides/" (first short)) (string/format "a host that fits stays on the row: %q" short)))

(deftest "text: put-at-column replaces a painted row's character at a column, its escapes kept"
  (check (= "\e[1mab…\e[0m d" (text/put-at-column "\e[1mabc\e[0m d" 2 "…")) "inside a styled run")
  (check (= "abc…d" (text/put-at-column "abc d" 3 "…")) "a blank")
  (check (= "a… b" (text/put-at-column "a日b" 1 "…")) "a wide character gives way to the glyph and a blank")
  (check (= "abc  …" (text/put-at-column "abc" 5 "…")) "past the last column, the glyph after blanks"))

(deftest "text/wrap: a bullet's URL whose host is wider than any row starts beside the bullet"
  # Moving the scheme and host down a row did not make them fit there
  # either: the bullet was left alone, then `https://' alone under it.
  (for w 14 23
    (def rows (text/wrap "• https://example.com/a/very/long/path/one/two" w :hang 2 :soft true))
    (check (string/has-prefix? "• https://" (first rows)) (string/format "%d: the URL starts on the bullet's row: %q" w rows))
    (check (all |(<= (text/display-width $) w) rows) (string/format "%d: no row past the width: %q" w rows))))

(deftest "a key-row flash wider than the row takes it alone, cut"
  (def c (canvas/make 26 1))
  (hints/paint c 0 0 26 [["→" "details"] ["esc" "close"]] :flash ["Default model: Claude Opus 5" :ok])
  (check (= "Default model: Claude Opu…" ((plain-rows c) 0)) ((plain-rows c) 0))
  (def c2 (canvas/make 30 1))
  (hints/paint c2 0 0 30 [["esc" "close"]] :flash ["Saved" :ok])
  (check (= " esc  close              Saved" ((plain-rows c2) 0)) "one that fits stands beside the keys"))

(deftest "a fair table widens a row's wrapped cells together: the header on one row"
  # Seven columns of long cells in 135 columns: every data row takes two
  # rows whatever is given, and the header fits one row only when all its
  # cells widen at once -- no one column's widening saves a row.
  (def names ["one" "two" "three" "four" "five" "six" "seven"])
  (def caps ["One" "Two" "Three" "Four" "Five" "Six" "Seven"])
  (def grid @[(map |(string "Column " $ " Header") caps)
              (map |(string "A fairly long cell of text " $) names)
              (map |(string "Second row long cell text " $) names)
              (map |(string "Third row long cell text " $) names)
              (map |(string "Fourth row long cell text " $) names)])
  (def columns (seq [_ :range [0 7]] {:min 12}))
  (defn rows-of [cell w] (if (<= (text/display-width cell) w) 1 (length (text/break-fragments cell w w :soft true))))
  (each room [135 177]
    (def ws (table/widths columns grid room :gap 0 :fair true))
    (check (<= (sum ws) room) (string/format "%q" ws))
    (each [r want] [[0 1] [1 2] [2 2] [3 2] [4 2]]
      (check (= want (max ;(map |(rows-of ((grid r) $) (ws $)) (range 7))))
             (string/format "row %d at %q" r ws)))))

(deftest "a fair table whose spare room saves no row shares it among its long columns, not one made whole"
  # Seven columns of long cells in 115 columns: every data row takes three
  # rows whatever is given, and the 24 columns left went whole to one
  # column (37 wide beside six of 13), which held no row shorter.
  (def names ["one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven" "twelve" "thirteen" "fourteen"
              "fifteen" "sixteen" "seventeen" "eighteen" "nineteen" "twenty" "twenty-one" "twenty-two" "twenty-three"
              "twenty-four" "twenty-five" "twenty-six" "twenty-seven" "twenty-eight"])
  (def caps ["One" "Two" "Three" "Four" "Five" "Six" "Seven"])
  (def grid @[(map |(string "Column " $ " Header") caps)
              ;(seq [r :range [0 4]] (seq [c :range [0 7]] (string "A fairly long cell of text " (names (+ (* r 7) c)))))])
  (defn rows-of [cell w] (if (<= (text/display-width cell) w) 1 (length (text/break-fragments cell w w :soft true))))
  (def ws (table/widths (seq [_ :range [0 7]] {:min 12}) grid 115 :gap 0 :fair true))
  (check (= 115 (sum ws)) (string/format "%q" ws))
  (check (<= (- (max ;ws) (min ;ws)) 3) (string/format "the room shared: %q" ws))
  (check (deep= @[2 3 3 3 3] (seq [r :in grid] (max ;(map |(rows-of (r $) (ws $)) (range 7)))))
         (string/format "no row taller: %q" ws)))

(deftest "text/wrap: a soft break may fall at the row's last column, never one fragment early"
  (check (deep= @["https://example.com/" "a/very/long/path/" "segment"]
                (text/wrap "https://example.com/a/very/long/path/segment" 20 :soft true))
         (string/format "the host whole: %j" (text/wrap "https://example.com/a/very/long/path/segment" 20 :soft true)))
  (check (deep= @["and/going/index.html" "?query=3&other=4"]
                (text/wrap "and/going/index.html?query=3&other=4" 20 :soft true))
         (string/format "before the query: %j" (text/wrap "and/going/index.html?query=3&other=4" 20 :soft true)))
  # A soft break never leaves under four columns for the next row, and a
  # key's value goes down whole when it fits there.
  (check (deep= @["valid\u00a02026-" "12-20"] (text/wrap "valid\u00a02026-12-20" 14 :soft true))
         (string/format "%j" (text/wrap "valid\u00a02026-12-20" 14 :soft true)))
  (check (deep= @["Certificate CN=" "*.example.co.uk"] (text/wrap "Certificate CN=*.example.co.uk" 17 :soft true))
         (string/format "%j" (text/wrap "Certificate CN=*.example.co.uk" 17 :soft true))))

(deftest "a path's leading slash never ends a row alone: the path starts the next one"
  (check (deep= @["- Visit" "/tmp/" "nodecode-" "demo/" "notes.txt"]
                (text/wrap "- Visit /tmp/nodecode-demo/notes.txt" 12 :soft true))
         (string/format "%j" (text/wrap "- Visit /tmp/nodecode-demo/notes.txt" 12 :soft true)))
  (each line ["- Visit /tmp/nodecode-demo/notes.txt" "Look into ~/projects/nodecode-demo/notes.txt" "Pass it --a-very-long-option-name-to-wrap"]
    (for w 8 40
      (each row (text/wrap line w :soft true)
        (check (not (peg/match ~(* (thru " ") (any (* (some (if-not " " 1)) " ")) (some (set "~-/.")) -1) row))
               (string/format "%q at %d ends a row on a word's opening punctuation: %q" line w row))))))

(deftest "a search finds no word made of one word's end and the next one's start, past an item's name"
  (defn found [query & fields] (truthy? (list/match-score query fields)))
  (check (not (found "theme" "/index" "What you keep: the meter, the picker")) "the me|ter holds no theme")
  (check (not (found "theme" "Tab" "Accept the highlighted suggestion in the menu")) "nor does the me|nu")
  (check (not (found "thecell" "/backup" "memory, skills and the cells")) "nor the cell|s a thecell")
  (check (found "theme" "/settings" "the theme, the transcript view") "the word itself is found")
  (check (found "websearch" "/find" "runs a web search") "whole words typed as one are")
  (check (found "web-sea" "/find" "runs a web search") "and a break typed as one")
  (check (found "opus48" "Claude" "claude-opus-4-8") "an id's hyphens are passed over")
  (check (found "udeop" "Claude" "claude-opus-4-8") "wherever in it the letters fall")
  (check (found "newse" "New session" "") "an item's name is searched as before"))

(deftest "a word of 100000 characters wraps in a moment, and MOST stops at the rows asked for"
  (def word (string/repeat "a1B2c3D4e5" 10000))
  (def started (os/clock :cputime))
  (def rows (text/break-fragments word 96 94 :soft true))
  (def took (- (os/clock :cputime) started))
  (check (< took 1.5) (string/format "wrapped in %.2fs of processor time" took))
  (check (deep= [[0 96] [96 190]] (tuple ;(array/slice rows 0 2))) (string/format "%j" (array/slice rows 0 2)))
  (check (= 100000 ((last rows) 1)) "to its end")
  # The soft break reads the same from the row's end back as from each place on.
  (each t ["vendor/model-name-5-5,and.more=things?x=1&y=2" "see https://example.com/a/b-c_d.e/f and/or some-long-name.txt"]
    (each w [9 14 20 33]
      (def whole (text/break-fragments t w w :soft true))
      (check (deep= (array/slice whole 0 (min 2 (length whole))) (text/break-fragments t w w :soft true :most 2))
             (string/format "%d: the first two rows are the whole wrap's" w)))))

(deftest "no cut, break or Backspace parts a letter from its marks"
  (def e "e\u0301")
  (def word (string/repeat e 10))
  (check (= (string (string/repeat e 3) "…") (text/clip word 4)) (text/clip word 4))
  (check (= (string "…" (string/repeat e 3)) (text/clip-tail word 4)) (text/clip-tail word 4))
  (check (deep= @[(string/repeat e 4) (string/repeat e 4) (string/repeat e 2)] (text/wrap word 4)) (string/format "%q" (text/wrap word 4)))
  (each s [word (string "ab " (string/repeat "สวัสดี" 6)) (string/repeat "ที่" 9) (string/repeat (string e ",") 8)]
    (loop [w :range [2 14] row :in (text/wrap s w)]
      (check (<= (text/display-width row) w))
      (check (not (or (string/has-prefix? "\u0301" row) (string/has-prefix? "\u0E31" row) (string/has-prefix? "\u0E35" row)
                      (string/has-prefix? "\u0E48" row)))
             (string/format "%d columns: %q opens on a bare mark" w row))))
  (check (= e (field/edit (string e e) :backspace)) "Backspace takes the letter and its accent")
  (def f (field/make (string "a" e)))
  (field/key f :left)
  (check (= 1 (f :caret)) "Left steps over both")
  (def c (canvas/make 6 1))
  (canvas/write c 0 0 (string e "x") :text)
  (check (= [e "x"] [(((c :chars) 0) 0) (((c :chars) 0) 1)]) "a canvas cell holds both"))

(finish)
