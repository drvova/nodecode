# test-ui.janet -- the UI library (nodecode/ui/): text measure, cuts and
# wrap with wide glyphs and emoji, styles and their escapes, the canvas
# and its borders, the canvas through rows into a screen buffer and back,
# the screen passes, layout arithmetic (fixed, fit, grow, gaps, pads,
# borders, alignment, clipping, overflow), the list's selection and
# window, the fuzzy query, the input field's caret editing, key hints, hit
# regions, toasts, progress and tables, and the gallery's dumped frame.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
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

(deftest "segments clip and wrap keeping their style"
  (def segs [{:text "red " :tone :r} {:text "green words" :tone :g}])
  (def clipped (text/clip-segs segs 8 :mark "…"))
  (check (= "red gre…" (text/segs-text clipped)))
  (check (= :g ((last clipped) :tone)) "the mark wears the style it cut")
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
  (check (= "" (style/sgr-prefix s :none)) "nothing at all under :none")
  (check (= "\e[1;38;2;255;0;0;48;2;0;0;205mhi\e[0m" (style/styled "hi" s)))
  (check (= "hi" (style/styled "hi" s :none)))
  (check (= "hi" (style/styled "hi" nil)) "no style, plain text")
  (check (= "" (style/styled "" s)) "nothing to paint, no escapes")
  (check (= "\e[7mx\e[0m" (style/styled "x" (style/vstyle :reverse true))))
  (check (= {:fg [1 1 1] :bold true} (style/style-with {:fg [1 1 1] :dim true} :bold true :dim false)))
  (check (= {:fg [9 9 9] :bg [2 2 2]} (style/inherit {:fg [1 1 1] :bg [2 2 2]} {:fg [9 9 9]})) "the inner style wins where it says")
  (check (= :none (style/color-profile :is-tty false)))
  (check (= :ansi (style/color-profile :getenv {"TERM" "xterm" "NO_COLOR" "1"})))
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
  (check (= "┌─ a …─┐" ((plain-rows s) 0)) "a title too long for the edge is cut")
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
  (check (string/find "╭日🙂╮" out) "the buffer paints the glyphs"))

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
  (check (= :thumb (list/scrollbar-cell 2 3 4)))
  (check (= :track (list/scrollbar-cell 2 3 5))))

(deftest "a query ranks what answers it"
  (check (list/match-score "fo" ["foo"]))
  (check (nil? (list/match-score "zz" ["foo" "bar"])) "a token nothing answers rejects")
  (check (> (list/match-score "foo" ["foo"]) (list/match-score "foo" ["xfoo"])) "whole at the start ranks first")
  (check (list/match-score "gc" ["git-commit"]) "letters at word starts")
  (check (list/match-score "gc" ["GitCommit"]) "camelCase humps are word starts")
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
  (check (deep= @[["esc" 0 11] ["enter" 13 25]] drawn) "where each was drawn"))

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

(finish)
