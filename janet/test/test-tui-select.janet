# test-tui-select.janet -- the transcript's hit-testing: the pinned prompt
# band (spans, header, pieces, the omission marker, the row index), the
# pointer's mark on transcript points (word spans, the copy's text, a
# wrapped line put back together), the drag's edge scroll and the keyboard
# selection's motions.  Ports upstream test/tui/band-test.lisp,
# select-mode-test.lisp and the selection cases of scroll-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/tui/theme)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/select)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/tui/transcript/ingest :as ig)
(import /nodecode/tui/timestamps :as ts)
(import /nodecode/tui/format)
(import /nodecode/tui/frame)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/editor)
(import /nodecode/tui/composer)
(import /nodecode/tui/mouse)
(import /nodecode/tui/history)
(import /nodecode/term/screen)
(import /nodecode/tui/transcript/markdown :as md)

(theme/set-color-profile! :none)

(deftest "a copy holds no control character but tab and newline: what a paste would run is the picture the screen shows"
  (def cmd (frame/copy-command "echo safe\e[201~\r\ntouch x\rls\0 -la\x7f\xC2\x9B\tend é\n"))
  (def want "echo safe␛[201~\ntouch x\nls␀ -la␡␦\tend é\n")
  (def m (cmd))
  (def out @"")
  ((m :thunk) out)
  (check (string/find (util/base64-encode want) out) (string/format "%q" out)))

(defn prompt-ref [] @{:kind :text :role "user"})

(defn band-of
  "A band window of HEIGHT over ROWS, each a string (an answer's row) or
  [text ref]."
  [height rows]
  (def w (m/make-band-window :height height))
  (def lines (map |(if (indexed? $) ($ 0) $) rows))
  (def refs (map |(if (indexed? $) ($ 1) @{:kind :text :role "assistant"}) rows))
  (m/band-window-set-lines w (array ;lines) (array ;lines) (array ;refs))
  w)

(defn model-of [w] @{:band w :term-width 84})

(deftest "band: a short band ends on its last text, not on trailing blank rows"
  (def rows ["one" "two" "three" "Worked for 1s" "" ""])
  (def short (band-of 3 rows))
  (m/band-window-goto-bottom short)
  (check (= 1 (m/band-window-offset short)) "three rows down to Worked for")
  (def mid (band-of 8 ["a" "b" "c" "d" "e" "f" "g" "h" "i" "" ""]))
  (m/band-window-goto-bottom mid)
  (check (= 1 (m/band-window-offset mid)) "a short window's band too: its blanks would hide the reply")
  (def tall (band-of 12 (seq [i :range [0 14]] (if (< i 12) (string "r" i) ""))))
  (m/band-window-goto-bottom tall)
  (check (= 2 (m/band-window-offset tall)) "a taller band keeps its trailing room"))

(deftest "band: a short band ends on a code block's last code row, not on its bare closing edge"
  (def w (band-of 1 ["intro" "  ▌ x = 1" "  ▌" ""]))
  (m/band-window-goto-bottom w)
  (check (= 1 (m/band-window-offset w)) "the one row shows the code, not a lone ▌")
  (def two (band-of 2 ["intro" "  ▌ x = 1" "  ▌" ""]))
  (m/band-window-goto-bottom two)
  (check (= 0 (m/band-window-offset two)) "two rows: the text above the code and its last row"))

(deftest "band: a projection's prompt blocks are spans of the lines they own"
  (def p1 (prompt-ref)) (def p2 (prompt-ref))
  (def spans (m/refs-prompt-spans [p1 p1 @{:role "assistant" :kind :text} p2 @{:role "user" :kind :text :recorded true}]))
  (check (deep= @[[0 2] [3 4]] spans) "a recorded pair's input stands for no prompt")
  (check (not (m/transcript-user-prompt-row? @{:group true :kind :text :role "user"})) "a group is no prompt"))

(deftest "band: a short prompt pins whole over the answer scrolled under it"
  (def p (prompt-ref))
  (def w (band-of 6 [["ask" p] "" ;(seq [i :range [0 20]] (string "answer " i))]))
  (m/set-band-window-offset w 8)
  (def pinned (m/band-window-pinned w))
  (check pinned "the prompt pins once scrolled past")
  (check (= 0 (pinned 0)) "from the prompt's first row")
  (def vis (m/band-window-visible w))
  (check (= 6 (length vis)) "the window keeps its height")
  (check (= "ask" ((vis 0) 1)) "the prompt is the first row")
  (check (= "↑ 7 lines above" (string/trim ((vis 1) 1))) "under it, how much of the answer the pin covers")
  (check (= 0 (m/band-window-row-index w 0)) "row 0 answers the prompt's line")
  (check (nil? (m/band-window-row-index w 1)) "the marker answers no line")
  (check (nil? (m/band-window-row-index w 1 true)) "nor an owner")
  (check (= "answer 7" ((m/band-window-row w (m/band-window-row-index w 2)) 1)) "the content resumes at the offset past the pin")
  (m/band-window-goto-top w)
  (check (deep= @["ask" "" "answer 0" "answer 1" "answer 2" "answer 3"] (map |($ 1) (m/band-window-visible w)))
         "at the top the pin reads as the inline rows"))

(deftest "band: a long prompt pins truncated, an omission marker between"
  (def p (prompt-ref))
  (def body [["" p] ;(seq [i :range [0 10]] [(string "line " i) p]) ["" p]])
  (def w (band-of 16 [;body "" ;(seq [i :range [0 30]] (string "a" i))]))
  (m/set-band-window-offset w 20)
  (def pieces (m/band-window-pieces w))
  (def om (find |(and (indexed? $) (= :omitted (first $))) pieces))
  (check om "an omission marker stands for the rows left out")
  (check (pos? (om 1)) "it counts them")
  (def vis (m/band-window-visible w))
  (check (string/find "lines omitted" ((find |(string/find "omitted" ($ 1)) vis) 1)) "the marker's words")
  (def row (find-index |(string/find "omitted" ($ 1)) vis))
  (check (nil? (m/band-window-row-index w row)) "the marker answers no line")
  (check (= 0 (m/band-window-row-index w row true)) "with OWNER it answers its prompt's first row")
  (check (= "line 0" ((vis (dec row)) 1)) "the first body line stands above the marker")
  (check (= "line 9" ((vis (inc row)) 1)) "the final body line follows the marker"))

(deftest "band: a pin that would hide one line shows it, no marker"
  (def p (prompt-ref))
  (each lines [2 3 4]
    (def body [["" p] ;(seq [i :range [0 lines]] [(string "line " i) p]) ["" p]])
    (each h [8 10 12 14 16]
      (def w (band-of h [;body "" ;(seq [i :range [0 40]] (string "a" i))]))
      (m/set-band-window-offset w 30)
      (def om (find |(and (indexed? $) (= :omitted (first $))) (m/band-window-pieces w)))
      (when om (check (>= (om 1) 2) (string/format "a marker hides two lines or more: %d lines at %d rows" lines h)))
      (def vis (map |($ 1) (m/band-window-visible w)))
      (def shown (filter |(string/has-prefix? "line" $) vis))
      (check (= (length shown) (length (distinct shown))) (string/format "no line shown twice: %q" vis))))
  (def w (band-of 8 [["" p] ["line 0" p] ["line 1" p] ["" p] "" ;(seq [i :range [0 40]] (string "a" i))]))
  (m/set-band-window-offset w 30)
  (def vis (map |($ 1) (m/band-window-visible w)))
  (check (and (index-of "line 0" vis) (index-of "line 1" vis)) (string/format "both lines, not a marker for one: %q" vis))
  # A band this short keeps its rows for the answer: no pin at all.
  (def w (band-of 6 [["" p] ["line 0" p] ["line 1" p] ["" p] "" ;(seq [i :range [0 40]] (string "a" i))]))
  (m/set-band-window-offset w 30)
  (check (not (index-of "line 0" (map |($ 1) (m/band-window-visible w)))) "six rows: the answer's, the header names the prompt"))

(deftest "band: PgDn and PgUp under a pinned prompt skip no answer row, and keep the last one seen"
  (each [height prompt-rows] [[6 1] [10 3] [16 12] [22 2]]
    (def p (prompt-ref))
    (def body (seq [i :range [0 prompt-rows]] [(string "ask " i) p]))
    (def w (band-of height [;body "" ;(seq [i :range [0 60]] (string "a" i))]))
    (defn shown [] (map |($ 1) (filter |(peg/match ~(* "a" :d) ($ 1)) (m/band-window-visible w))))
    (def seen @{})
    (m/band-window-goto-top w)
    (var before (shown))
    (each r before (put seen r true))
    (var guard 0)
    (while (and (not (m/band-window-at-bottom? w)) (< (++ guard) 100))
      (m/band-window-page w 1)
      (def now (shown))
      (check (index-of (last before) now) (string height ": the last row seen stays, " (last before) " in " (string/format "%q" now)))
      (each r now (put seen r true))
      (set before now))
    (check (= 60 (length seen)) (string height ": paging down showed every answer row, " (length seen)))
    (table/clear seen)
    (each r before (put seen r true))
    (set guard 0)
    (while (and (pos? (m/band-window-offset w)) (< (++ guard) 100))
      (m/band-window-page w -1)
      (def now (shown))
      (check (index-of (first before) now) (string height ": up keeps " (first before) " in " (string/format "%q" now)))
      (each r now (put seen r true))
      (set before now))
    (check (= 60 (length seen)) (string height ": paging up showed every answer row, " (length seen)))))

(deftest "band: a short band cuts the pin to leave the answer rows"
  (def p (prompt-ref))
  (def body [["" p] ;(seq [i :range [0 10]] [(string "line " i) p]) ["" p]])
  (def w (band-of 8 [;body "" ;(seq [i :range [0 30]] (string "a" i))]))
  (m/set-band-window-offset w 20)
  (def vis (m/band-window-visible w))
  (check (>= (length (filter |(string/has-prefix? "a" ($ 1)) vis)) 4) "half the band is answer")
  (def tiny (band-of 4 [;body "" ;(seq [i :range [0 30]] (string "a" i))]))
  (m/set-band-window-offset tiny 20)
  (check (all |(not (string/has-prefix? "line" ($ 1))) (m/band-window-visible tiny)) "no room: no pin"))

(deftest "band: the max offset budgets the pinned separator"
  (def p (prompt-ref))
  (def w (band-of 5 [["q" p] "" "a1" "a2" "a3" "a4" "a5" "a6"]))
  (m/band-window-goto-bottom w)
  (check (m/band-window-at-bottom? w))
  (def vis (m/band-window-visible w))
  (check (= "a6" ((last vis) 1)) "the last row shows at the bottom")
  (check (= 5 (length vis))))

(deftest "select: word spans and plain columns"
  (check (deep= [4 9] (select/word-span-at "the quick fox" 6)))
  (check (nil? (select/word-span-at "the quick fox" 3)) "a blank marks no word")
  (check (deep= [0 5] (select/word-span-at "foo_1." 1)) "underscore and digits belong to a word")
  (check (= 3 (select/plain-column-index "日本x" 2)) "a wide glyph claims two columns")
  (check (= 2 (select/plain-column-index "ab" 9)) "past the end lands on the end")
  (check (select/word-byte? ("é" 0)) "non-ASCII bytes belong to a word"))

(deftest "select: rows read off the screen lose the margin they share"
  (def model (model-of (band-of 4 ["  alpha" "" "    beta"])))
  (put model :mark @{:anchor [0 0] :point [2 9]})
  (check (= "alpha\n\n  beta" (select/mark-text model)) "marked from the edge")
  (put model :mark @{:anchor [0 2] :point [2 9]})
  (check (= "alpha\n\n  beta" (select/mark-text model)) "and from the first letter")
  (check (= "x" (select/cut-marked-row "  x  y" 2 3)) "a cut keeps its columns, right-trimmed"))

(deftest "select: a mark on transcript points copies across rows"
  (def w (band-of 6 ["first line of words" "second line" "third"]))
  (def model (model-of w))
  (check (deep= [0 0] (select/transcript-position model 3 4)) "frame cell 3,4 is the lane's first cell")
  (check (nil? (select/transcript-position model 1 4)) "the inset is outside the lane")
  (check (deep= [0 0] (select/transcript-position model 1 4 true)) "clamped, it lands on the nearest column")
  (put model :mark @{:anchor [1 10] :point [0 6]})
  (check (= "line of words\nsecond line" (select/mark-text model)) "points in either order read in reading order")
  (put model :mark @{:anchor [0 0] :point [0 4]})
  (check (= "first" (select/mark-text model)))
  (check (deep= [3 2 6] (first (select/mark-cells model))) "the marked run: its frame row and columns"))

(deftest "select: what is copied is the source's own characters, at any width, by mouse and by keys"
  (def prose "To undo the deploy, run git revert --no-edit HEAD and then push it with git push origin main --force-with-lease so nobody else's work is lost.")
  (def blocks
    [[prose prose]
     ["Run `git push origin main` and **do not** stop before `kubectl rollout undo deploy/payments-api -n prod` ends."
      "Run git push origin main and do not stop before kubectl rollout undo deploy/payments-api -n prod ends."]
     ["- a first item long enough to be wrapped at most of the widths this test lays it out in\n  * a nested one, long enough to be wrapped at some of them as well\n- [x] a task done\n12. a numbered one" nil]
     ["> quoted words that go on for a while, and wrap at the narrow widths\n> a second line" "quoted words that go on for a while, and wrap at the narrow widths\na second line"]
     ["```\ndef total(items):\n    for item in items:  # a comment that goes on, so that the line wraps   with   blanks in it\n        yield item\n\n    return 1\n```" :code]
     ["```\n    steps:\n      - run\n```" :code]
     ["```make\nbuild:\n\tgo build ./... && go test ./... && go vet ./...\t&& echo\t\t'done with all of it, and more'\n\ntest: build\n\tgo test ./...\n```" :code]
     ["```diff\n@@ -1,2 +1,2 @@\n-\told := 1\n+\tnew := 1\n \tsame := 2\n```" :code]
     ["> ```\n> all:\n> \tcc -o all all.c\n> ```" "all:\n\tcc -o all all.c"]
     ["words, then a tab:\tcolumns\tof it" nil]
     ["日本語の長い文章はここで折り返されますので、コピーしても元の文字のままでなければなりません。 And 🎉 emoji 👩‍👩‍👧 family, cafe\u0301." nil]
     ["| Name | Says |\n|---|---|\n| `a` | one two |\n| b日本 | x |" "Name  │ Says\na     │ one two\nb日本 │ x"]])
  (each w [100 60 40 30]
    (each [src want] blocks
      (def code (= want :code))
      (def want (cond code (string/slice src (inc (string/find "\n" src)) -5) (or want src)))
      (def model (m/make-model :session-id "s-copy"))
      (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text src :hydrated true}))
      (frame/update model (msg/window-size w 40))
      (frame/render-state model)
      (def band (model :band))
      (defn words [l] (string/trim (select/line-text model l)))
      (def lines (filter |(and (not (empty? (words $))) (not (index-of (words $) ["make" "diff"]))) (range (band :count))))
      (def top (m/band-top model))
      (defn copy [x1 l1 x2 l2]
        (frame/update model (msg/mouse :click x1 (+ 1 top l1) :button :left))
        (frame/update model (msg/mouse :motion x2 (+ 1 top l2) :button :left))
        (frame/update model (msg/mouse :release x2 (+ 1 top l2) :button :left))
        (model :selection-text))
      (def l1 (first lines))
      (def l2 (last lines))
      (check (= want (copy 3 l1 (- w 2) l2)) (string/format "%d columns, by mouse: %q" w (model :selection-text)))
      (put model :selection-text nil)
      (put model :mark nil)
      (frame/update model (msg/key "y" :mod msg/mod-ctrl))
      (put-in model [:select :cursor] [l1 0])
      (each k ["V" "G" "y"] (frame/update model (msg/key k :text k)))
      (check (= want (model :selection-text)) (string/format "%d columns, by keys: %q" w (model :selection-text)))
      # Cut in two at any cell, the halves hold every character once.
      (def bare |(peg/replace-all '(set " \t\n") "" $))
      (loop [l :in lines x :range [3 (- w 3) 7]]
        # The right half of a wide character is that character's.
        (def next (if (= (- x 2) (theme/text-display-width (theme/take-display-prefix (select/line-text model l) (- x 2)))) (inc x) (+ x 2)))
        (def halves (string (copy 3 l1 x l) (copy (if (< x (+ 3 (theme/text-display-width (select/line-text model l)))) next (inc x)) l (- w 2) l2)))
        (check (= (string (bare want)) (string (bare halves)))
               (string/format "%d columns, cut at %d %d: %q" w x l halves)))))
  (def model (m/make-model :session-id "s-copy"))
  (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text prose :hydrated true}))
  (frame/update model (msg/window-size 60 40))
  (frame/render-state model)
  (def l (find-index |(string/find "To undo" (select/line-text model $)) (range ((model :band) :count))))
  (def [from to] (select/select-logical-line model (inc l)))
  (check (and (= l from) (string/find "lost." (select/line-text model to))) "the wrap is one logical line"))

(deftest "select: either half of a wide character is that character, for the pointer and for the keys"
  (def text "支払い設定 a🎉b cafe\u0301 x。")
  (def glyphs ["支" "払" "い" "設" "定" " " "a" "🎉" "b" " " "c" "a" "f" "e\u0301" " " "x" "。"])
  (each w [100 34]
    (def model (m/make-model :session-id "s-wide"))
    (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text text :hydrated true}))
    (frame/update model (msg/window-size w 30))
    (frame/render-state model)
    (def line (find-index |(string/find "支" (select/line-text model $)) (range ((model :band) :count))))
    (def y (+ 1 (m/band-top model) line))
    (defn press [x] (put model :last-press nil) (frame/update model (msg/mouse :click x y :button :left)))
    (defn drag [from to]
      (press from)
      (frame/update model (msg/mouse :motion to y :button :left))
      (frame/update model (msg/mouse :release to y :button :left))
      (model :selection-text))
    (def from (+ 3 (theme/text-display-width (string/slice (select/line-text model line) 0 (string/find "支" (select/line-text model line))))))
    (def cells (mapcat (fn [i] (map (fn [_] i) (range (theme/text-display-width (glyphs i))))) (range (length glyphs))))
    (eachp [a i] cells
      (def want (string/triml (string/join (array/slice glyphs i))))
      (check (= want (string/triml (drag (+ from a) (+ from (length cells) -1)))) (string/format "%d columns, from cell %d: %s" w a (model :selection-text)))
      (def back (string/join (array/slice glyphs 0 (inc i))))
      (check (= (string/trimr back) (drag (+ from a) from)) (string/format "%d columns, back from cell %d: %s" w a (model :selection-text))))
    (defn key [& codes] (each c codes (frame/update model (msg/key c :text (if (bytes? c) c "")))))
    (each [i glyph] (pairs glyphs)
      (put model :mark nil)
      (frame/update model (msg/key "y" :mod msg/mod-ctrl))
      (put model :selection-text nil)
      (key "0" ;(seq [_ :range [0 i]] "l") "v" "y")
      (check (= (string/trim glyph) (string/trim (or (model :selection-text) ""))) (string/format "%d columns, l %d times is on %s, not %s" w i glyph (model :selection-text)))
      (frame/update model (msg/key "y" :mod msg/mod-ctrl))
      (put model :selection-text nil)
      (key :escape "$" ;(seq [_ :range [i (dec (length glyphs))]] "h") "v" "y")
      (check (= (string/trim glyph) (string/trim (or (model :selection-text) ""))) (string/format "%d columns, h back to %s, not %s" w glyph (model :selection-text)))
      (key :escape))
    # A word marked by two presses and taken up by the keys stays that word.
    (press (inc from))
    (put model :last-press [[(inc from) y] (select/now-ms)])
    (frame/update model (msg/mouse :click (inc from) y :button :left))
    (check (= "支払い設定" (select/mark-text model)) (string/format "%q" (select/mark-text model)))
    (frame/update model (msg/mouse :release (inc from) y :button :left))
    (frame/update model (msg/key "y" :mod msg/mod-ctrl))
    (key "y")
    (check (= "支払い設定" (model :selection-text)) (string/format "%q" (model :selection-text)))))

(deftest "select: code marked from its first letter keeps the indentation of the lines under it"
  (defn copy [src from to]
    (def model (m/make-model :session-id "s-code"))
    (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text (string "```\n" src "\n```") :hydrated true}))
    (frame/update model (msg/window-size 60 30))
    (frame/render-state model)
    (defn at [word past]
      (def l (find-index |(string/find word (select/line-text model $)) (range ((model :band) :count))))
      [(+ 3 (string/find word (select/line-text model l)) (if past (dec (length word)) 0)) (+ 1 (m/band-top model) l)])
    (frame/update model (msg/mouse :click ;(at from false) :button :left))
    (frame/update model (msg/mouse :motion ;(at to true) :button :left))
    (frame/update model (msg/mouse :release ;(at to true) :button :left))
    (model :selection-text))
  (def py "def f(xs):\n    for x in xs:\n        if x:\n            print(x)\n    return 1")
  (check (= py (copy py "def" "return 1")) "the whole of it")
  (check (= "for x in xs:\n    if x:\n        print(x)" (copy py "for" "print(x)")) "an inner block loses the indent its first line was marked past")
  (check (= "x in xs:\n        if x:" (copy py "x in" "if x:")) "a mark begun inside a line takes the next ones as they stand")
  (check (= "if x:\n        print(x)\nreturn 1" (copy py "if x" "return 1")) "no more than a line under it has")
  (def make "all:\n\tcc a.c\n\t\t-o a")
  (check (= make (copy make "all:" "-o a")) "tabs stay tabs")
  (check (= "cc a.c\n\t-o a" (copy make "cc" "-o a")) "and are taken off as the tabs they are"))

(deftest "a prompt's and a call's output's tabs are copied as tabs"
  (def model (m/make-model :session-id "s-tabs"))
  (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "user" :text "all:\n\tcc a.c" :at-ms 1700000000000}))
  (frame/update model (msg/window-size 60 30))
  (frame/render-state model)
  (put model :mark @{:anchor [0 0] :point [(dec ((model :band) :count)) 99]})
  (check (= "all:\n\tcc a.c" (select/mark-text model)) (string/format "the prompt: %q" (select/mark-text model)))
  (def text "name\tsize\nalpha\t12")
  (def [lines plains facts] (lay/llines-rows (lay/tool-output-llines @{:kind :tool-call :text text} 60) 60))
  (def w (m/make-band-window :height 6))
  (m/band-window-set-lines w lines plains (map (fn [_] @{:kind :tool-call}) lines) [] [] [] facts [])
  (def model (model-of w))
  (put model :mark @{:anchor [0 0] :point [1 99]})
  (check (= text (select/mark-text model)) (string/format "the output: %q" (select/mark-text model))))

(deftest "select: a reply still being written does not scroll under a held button, and is followed again once it is let go"
  (each h [40 30 24]
    (def model (m/make-model :session-id "s-held"))
    (put model :turn-in-flight true)
    (def lines (fn [n] (string "```\n" (string/join (seq [i :range [0 n]] (string "line " i)) "\n"))))
    (def row (ig/make-row {:kind :text :role "assistant" :text (lines 60)}))
    (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "user" :text "count" :at-ms 1700000000000}))
    (array/push (get-in model [:state :tail-rows]) row)
    (frame/update model (msg/window-size 80 h))
    (frame/render-state model)
    (var n 60)
    (defn grow [] (put row :text (lines (+= n 5))) (put row :text-rev (inc (or (row :text-rev) 0))) (frame/render-state model))
    (defn shown [y] (string/trim (get-in (m/band-window-visible (model :band)) [(- y 1 (m/band-top model)) 1] "") " ▌"))
    # Four rows of the code from the top, the pinned prompt and its count above them.
    (def y (find |(all (fn [k] (string/has-prefix? "line " (shown (+ $ k)))) [0 1 2 3]) (range (+ 1 (m/band-top model)) h)))
    (def want (map shown [y (+ y 1) (+ y 2) (+ y 3)]))
    (check (model :follow-bottom))
    (frame/update model (msg/mouse :click 3 y :button :left))
    (for i 1 4 (grow) (frame/update model (msg/mouse :motion 20 (+ y i) :button :left)))
    (grow)
    (check (deep= want (map shown [y (+ y 1) (+ y 2) (+ y 3)])) (string/format "%d rows: they stay under it: %q" h (map shown [y (+ y 1) (+ y 2) (+ y 3)])))
    (frame/update model (msg/mouse :release 20 (+ y 3) :button :left))
    (check (= (string/join want "\n") (model :selection-text)) (string/format "%d rows: what was crossed is copied: %q" h (model :selection-text)))
    (check (and (model :follow-bottom) (m/band-window-at-bottom? (model :band))) "the end is followed again")
    # A click alone, and a release the terminal never told of.
    (frame/update model (msg/mouse :click 3 y :button :left))
    (check (not (model :follow-bottom)))
    (frame/update model (msg/mouse :motion 9 y))
    (check (model :follow-bottom) "the button is up")
    # Scrolled up while the button is down: the reader's place is kept.
    (frame/update model (msg/mouse :click 3 y :button :left))
    (frame/update model (msg/mouse :wheel 3 y :direction :up))
    (frame/update model (msg/mouse :release 3 y :button :left))
    (check (not (model :follow-bottom)) "a scroll meanwhile is the reader's own")))

(deftest "select: a press beside the transcript's words marks its rows, not the screen's bars"
  (def model (m/make-model :session-id "s-side"))
  (def code (string/join (seq [i :range [0 60]] (string "  line " i " " (string/repeat "word " (if (= 0 (% i 7)) 25 2)) "end")) "\n"))
  (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text (string "```\n" code "\n```") :hydrated true}))
  (frame/update model (msg/window-size 100 30))
  (frame/render-state model)
  (frame/scroll-transcript model :page-up)
  (def y (+ 5 (m/band-top model)))
  (defn copy [x to]
    (frame/update model (msg/mouse :click x y :button :left))
    (frame/update model (msg/mouse :motion to (+ y 9) :button :left))
    (frame/update model (msg/mouse :release to (+ y 9) :button :left))
    (model :selection-text))
  (def want (copy 3 97))
  (check (and (string/find want code) (string/find "\n" want)) (string/format "the code's own rows: %q" want))
  (each x [1 2] (check (= want (copy x 100)) (string/format "from column %d: %q" x (model :selection-text))))
  (check (nil? (model :selection)) "no mark on the frame's cells"))

(deftest "select: a drag past the band's edge scrolls and carries the point"
  (def w (band-of 4 (seq [i :range [0 20]] (string "row " i))))
  (m/band-window-goto-bottom w)
  (def model (model-of w))
  (put model :mark @{:anchor [19 0] :point [19 0]})
  (put model :mark-dragging true)
  (set select/scroll-hook (fn [model action n] (m/band-window-scroll (model :band) (if (= action :line-up) (- n) n))))
  (def before (m/band-window-offset w))
  (select/note-drag-edge model 5 2)
  (put-in model [:drag-edge 2] 0)
  (check (select/drag-scroll-step model) "a held edge scrolls")
  (check (< (m/band-window-offset w) before) "upward, above the band")
  (check (< ((get-in model [:mark :point]) 0) 19) "the point follows the scroll")
  (put model :mark-dragging false)
  (check (not (select/drag-scroll-step model)) "no drag, no scroll"))

(deftest "select: a drag up to the count of the lines above, the pinned prompt or past the band copies only the rows it crossed"
  (def reply (string "Lines:\n```\n" (string/join (seq [i :range [1 400]] (string "line " i)) "\n") "\n```"))
  (each [w h] [[100 30] [60 24] [40 40]]
    (defn shell []
      (def model (m/make-model :session-id "s-far"))
      (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "user" :text "show code99\nand say no more" :at-ms 1700000000000}))
      (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text reply :hydrated true}))
      (frame/update model (msg/window-size w h))
      (frame/render-state model)
      (while (model :rewrap) (frame/update model (msg/tick)))
      (frame/compose-frame model)
      model)
    (defn shown [model]
      (map |(string/trim ($ 1) " ▌") (m/band-window-visible (model :band))))
    (defn at [model text] (+ 1 (m/band-top model) (find-index |(string/find text $) (shown model))))
    (defn move [model kind y] (frame/update model (msg/mouse kind (if (= kind :click) (- w 3) 3) y :button :left)))
    (defn copied [model] (string/split "\n" (model :selection-text)))
    (defn code-row? [l] (string/has-prefix? "line " l))
    (def model (shell))
    (def count-row (at model "lines above"))
    (def pin-row (at model "show code99"))
    (def top (+ 1 (m/band-top model)))
    (check (< top (inc pin-row) count-row) (string/format "the prompt is pinned over the count: %q" (array/slice (shown model) 0 6)))
    (each to [count-row (dec count-row) pin-row top 1]
      (def model (shell))
      (def from (+ count-row 5))
      (def pressed ((shown model) (- from top)))
      (move model :click from)
      (move model :motion (- from 2))
      (move model :motion to)
      (def first-shown (find code-row? (shown model)))
      (move model :release to)
      (def got (copied model))
      (check (and (= first-shown (first got)) (= pressed (last got)) (all code-row? got) (< (length got) 14))
             (string/format "%dx%d, from row %d (%s) to %d (%s): %q" w h from pressed to first-shown (model :selection-text))))
    # Held above the band, it takes what scrolls by, and no more.
    (each to [count-row 1]
      (def model (shell))
      (def from (+ count-row 5))
      (def pressed ((shown model) (- from top)))
      (move model :click from)
      (move model :motion to)
      (for i 0 60 (put-in model [:drag-edge 2] 0) (select/drag-scroll-step model))
      (def first-shown (find code-row? (shown model)))
      (move model :release to)
      (def got (copied model))
      (check (and (= first-shown (first got)) (= pressed (last got)) (< 60 (length got) 220))
             (string/format "%dx%d, held at %d till %s: %d lines from %s" w h to first-shown (length got) (first got)))
      (check (deep= got (array/slice (string/split "\n" (string/slice reply 11 -5)) (dec (scan-number (string/slice (first got) 5))) (scan-number (string/slice (last got) 5)))) "every line between"))
    # On to the very top, the prompt is no longer apart from its answer.
    (def model (shell))
    (move model :click (+ count-row 5))
    (move model :motion 1)
    (for i 0 300 (when (model :drag-edge) (put-in model [:drag-edge 2] 0)) (select/drag-scroll-step model))
    (move model :release 1)
    (check (and (string/has-prefix? "show code99\nand say no more\n" (model :selection-text)) (string/find "\nline 1\nline 2\n" (model :selection-text)))
           (string/format "%dx%d, held to the top: %q" w h (string/slice (model :selection-text) 0 60)))
    # Begun on the pinned prompt, it stays in it.
    (each to [(+ count-row 5) (inc h)]
      (def model (shell))
      (def offset (m/band-window-offset (model :band)))
      (frame/update model (msg/mouse :click 3 pin-row :button :left))
      (frame/update model (msg/mouse :motion (- w 3) to :button :left))
      (for i 0 5 (select/drag-scroll-step model))
      (frame/update model (msg/mouse :release (- w 3) to :button :left))
      (check (string/has-prefix? "show code99" (model :selection-text)) (string/format "%q" (model :selection-text)))
      (check (not (string/find "ine" (model :selection-text))) (string/format "%dx%d, from the prompt to %d: %q" w h to (model :selection-text)))
      (check (= offset (m/band-window-offset (model :band))) "nothing scrolled"))))

(deftest "select: a table's cell that wraps is copied whole, and a wrapped row as one line, at any width, by mouse and by keys"
  (def cmd "kubectl rollout undo deployment/payments-api --namespace production --to-revision=42")
  (def mail "someone.with.a.long.address@example-company.org")
  (def url "https://github.com/example-company/payments/blob/main/docs/runbooks/rollback.md#steps")
  (def cjk "日本語の長い文章はここで折り返されますので、コピーしても元の文字のままです 🎉 end")
  (def rows [["payments" mail cmd] ["認証" cjk url] ["x" "" "y"]])
  (def src (string "| Service | Contact | Fix |\n|---|---|---|\n"
                   (string/join (map |(string "| " ($ 0) " | " ($ 1) " | `" ($ 2) "` |") rows) "\n")))
  (defn bare [t] (peg/replace-all '(some (set " \n")) " " (string/trim t)))
  (each [w lead] [[100 ""] [60 ""] [40 ""] [26 ""] [100 "> "] [44 "> "]]
    (def model (m/make-model :session-id "s-cells"))
    (array/push (get-in model [:state :tail-rows])
                (ig/make-row {:kind :text :role "assistant" :hydrated true
                              :text (string/join (map |(string lead $) (string/split "\n" src)) "\n")}))
    (frame/update model (msg/window-size w 90))
    (frame/render-state model)
    (def lines (range ((model :band) :count)))
    (def text (map |(string/slice (select/line-text model $)) lines))
    (defn cell-at [line column] [(+ 3 column) (+ 1 (m/band-top model) line)])
    (defn column [line word] (when-let [at (string/find word (text line))] (theme/text-display-width (string/slice (text line) 0 at))))
    (defn copy [from to]
      (frame/update model (msg/mouse :click ;from :button :left))
      (frame/update model (msg/mouse :motion ;to :button :left))
      (frame/update model (msg/mouse :release ;to :button :left))
      (model :selection-text))
    # Each value from its first letter to its last, both ways round.
    (each [value first-word last-word] [[cmd "kubectl" "42"] [mail "someone" "org"] [url "https" "steps"] [cjk "日本" "end"]]
      (def l1 (find-index |(string/find first-word $) text))
      (def l2 (find |(and (>= $ l1) (string/find last-word (text $))) lines))
      (def from (cell-at l1 (column l1 first-word)))
      (def to (cell-at l2 (+ (column l2 last-word) (dec (length last-word)))))
      (check (= value (copy from to)) (string/format "%d columns%s: %s" w lead (model :selection-text)))
      (check (= value (copy to from)) (string/format "%d columns%s, upwards: %s" w lead (model :selection-text)))
      (check (= (string/slice value 0 -2) (copy from [(dec (to 0)) (to 1)])) (string/format "%d columns%s, a letter short: %s" w lead (model :selection-text)))
      # The wash is on that cell alone.
      (def left (+ 2 (column l1 first-word)))
      (check (all |(>= ($ 1) left) (select/mark-cells model)) (string/format "%d columns%s: %j" w lead (select/mark-cells model)))
      # By keys: the cursor on the first letter, down to the last row, to its end.
      (put model :mark nil)
      (frame/update model (msg/key "y" :mod msg/mod-ctrl))
      (put-in model [:select :cursor] [l1 (column l1 first-word)])
      (frame/update model (msg/key "v" :text "v"))
      (repeat (- l2 l1) (frame/update model (msg/key "j" :text "j")))
      (def end (+ (column l2 last-word) (dec (length last-word))))
      (while (< (get-in model [:select :cursor 1]) end) (frame/update model (msg/key "l" :text "l")))
      (while (> (get-in model [:select :cursor 1]) end) (frame/update model (msg/key "h" :text "h")))
      (frame/update model (msg/key "y" :text "y"))
      (check (= value (model :selection-text)) (string/format "%d columns%s, by keys: %s" w lead (model :selection-text)))
      # V on any row a value takes: that row of the table, its cells whole.
      (each l [l1 l2]
        (put model :mark nil)
        (frame/update model (msg/key "y" :mod msg/mod-ctrl))
        (put-in model [:select :cursor] [l 9])
        (each k ["V" "y"] (frame/update model (msg/key k :text k)))
        (check (and (string/find value (model :selection-text)) (not (string/find "\n" (model :selection-text))))
               (string/format "%d columns%s, V: %s" w lead (model :selection-text)))))
    # The whole of it: each value whole on its line, nothing twice.
    (def whole (copy (cell-at (find-index |(string/find "Service" $) text) 0) (cell-at (last lines) (- w 6))))
    (each value [cmd mail url cjk]
      (check (= 1 (length (string/find-all value whole))) (string/format "%d columns%s: %s" w lead whole)))
    (when (>= w 60)
      (check (deep= (map |(string/join $ " │ ") [["Service" "Contact" "Fix"] ;(map |(filter (fn [c] c) $) rows)])
                    (map |(string/join (map string/trim (string/split "│" $)) " │ ")
                         (filter |(not (string/has-prefix? "─" $)) (string/split "\n" whole))))
             (string/format "%d columns%s, a line for each row: %s" w lead whole)))))

(deftest "select: the keyboard selection moves, marks and copies"
  (def w (band-of 6 ["alpha beta" "gamma delta" "epsilon"]))
  (def model (model-of w))
  (var status nil)
  (check (select/begin-transcript-select model (fn [_ s] (set status s))) "it opens on words")
  (def state (model :select))
  (check (deep= [2 0] (state :cursor)) "the cursor stands on the last shown line's first word")
  (select/select-move model state [:rows -2])
  (check (= 0 ((state :cursor) 0)) "k-rows move up")
  (select/select-move model state :word-forward)
  (check (deep= [0 6] (state :cursor)) "w goes to the next word's start")
  (select/select-toggle-mark model state :char)
  (select/select-move model state :line-end)
  (check (= "beta" (select/mark-text model)) "v then $ marks to the line's end")
  (select/select-swap-ends model state)
  (check (deep= [0 6] (state :cursor)) "o swaps the cursor to the other end")
  (select/select-toggle-mark model state :line)
  (check (= "alpha beta" (select/mark-text model)) "V marks the whole line")
  (select/select-move model state :end)
  (check (= 2 ((state :cursor) 0)) "G goes to the last words")
  (check (select/select-cursor-cell model) "the cursor's cell shows")
  (def [took copied] (select/transcript-select-key model (fn [_] false) "y" false false false))
  (check took)
  (check (= "alpha beta\ngamma delta\nepsilon" copied) "y copies the mark")
  (select/end-transcript-select model)
  (check (and (nil? (model :select)) (nil? (model :mark))) "leaving takes the mark away")
  (def empty (model-of (band-of 4 [])))
  (check (not (select/begin-transcript-select empty (fn [_ s] (set status s)))))
  (check (= "Nothing to select yet" status)))

(deftest "select: the keys' caps follow the mark"
  (check (= " v " ((first (select/select-key-segs @{})) :text)))
  (check (= " o " ((first (select/select-key-segs @{:anchor [0 0]})) :text)))
  (check (some |(= " move" ($ :text)) (select/select-key-segs @{})) "the moving keys are named")
  (check (= "Copied 1 line" (select/copied-text "alpha\n")))
  (check (= "Nothing copied: the mark holds only blank rows" (select/copied-text "\n  \n")))
  (check (= "Copied 3 lines" (select/copied-text "alpha beta\ngamma delta\nepsilon"))))

(deftest "select: ctrl+y's row of keys is shed to a narrow window, the way out kept, and a prompt typed there is told of"
  (each w [100 70 56 50 48 40 34 30]
    (def model (m/make-model :session-id "s-keys"))
    (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "assistant" :text "some words" :hydrated true}))
    (frame/update model (msg/window-size w 20))
    (defn shown [] (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n"))
    (defn key [c &opt mod] (frame/update model (msg/key c :mod (or mod 0) :text (if mod "" c))))
    (key "y" msg/mod-ctrl)
    (check (string/find " esc  leave" (shown)) (string/format "%d columns:\n%s" w (shown)))
    (when (>= w 56) (each k [" v  mark" " V  lines" " ↑↓  move"] (check (string/find k (shown)) (string/format "%d columns, %s" w k))))
    (key "v")
    (each k [" y  copy" " esc  unmark"] (check (string/find k (shown)) (string/format "%d columns, %s:\n%s" w k (shown))))
    (when (>= w 70) (each k [" o  swap ends" " ↑↓  extend"] (check (string/find k (shown)) (string/format "%d columns, %s" w k))))
    (key "p")
    (check (string/find "Selecting text: esc, then type" (peg/replace-all '(some (set " \n")) " " (shown))) (string/format "%d columns:\n%s" w (shown)))
    (check (string/find " esc  unmark" (shown)) "the keys still show")))

(deftest "timestamps: elapsed reads in whole seconds"
  (check (= "<1s" (ts/format-message-elapsed 250)))
  (check (= "0s" (ts/format-message-elapsed 0)))
  (check (= "4s" (ts/format-message-elapsed 4999)))
  (check (= "1d 2h 3m 4s" (ts/format-message-elapsed (+ 86400000 (* 2 3600000) (* 3 60000) 4000))))
  (check (= "1h 0s" (ts/format-message-elapsed 3600000)) "an empty unit between is left out"))

(defn tev [type payload at &opt turn]
  {"type" type "payload" payload
   "metadata" {"turn_id" (or turn "t1") "occurred_at" at}})

(deftest "timestamps: a message's clock raises its turn's details"
  (def model (m/make-model :session-id "s-ts"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (def st (model :state))
  (ig/apply-event st (tev "turn.input_committed" {"content" [{"type" "text" "text" "hello there"}] "disposition" "started" "role" "user"} "2026-01-01T10:00:00.000Z"))
  (ig/apply-event st (tev "turn.started" {"model" "m1" "provider" "mock"} "2026-01-01T10:00:00.000Z"))
  (ig/apply-event st (tev "turn.usage" {"input-tokens" 1200 "output-tokens" 42 "model" "m1" "provider" "mock" "reasoning-effort" "high"} "2026-01-01T10:00:01.000Z"))
  (ig/apply-event st (tev "turn.assistant_message_completed" {"message" {"content" "The answer."}} "2026-01-01T10:01:05.000Z"))
  (ig/apply-event st (tev "turn.completed" {"rounds" 1} "2026-01-01T10:01:05.000Z"))
  (frame/update model (msg/window-size 80 24))
  (frame/render-state model)
  (def w (model :band))
  (def user (find |(= "user" ($ :role)) (ig/transcript-rows st)))
  (def line (find-index |(and (= user (get (m/band-window-row w $) 2)) (ts/message-timestamp-span model $)) (range (w :count))))
  (check line "the prompt's first row ends on its clock")
  (def [row left right] (ts/message-timestamp-span model line))
  (check (= row user))
  (check (= (lay/transcript-clock user) (string/slice (select/line-text-with-clock model line) (select/plain-column-index (select/line-text-with-clock model line) left)
                                                      (select/plain-column-index (select/line-text-with-clock model line) (inc right))))
         "the span is the clock's columns")
  (check (not (string/find (lay/transcript-clock user) (select/line-text model line))) "a copy leaves the clock behind")
  (def details (ts/message-timestamp-details st user))
  (check (= "Elapsed: 1m 5s" (details 0)))
  (check (string/find "m1" (details 1)) "the model the turn ran on")
  (check (= "Effort: high" (details 2)))
  (check (string/has-prefix? "Usage: ↑" (details 3)) "a user's message shows the turn's usage")
  (def brow (select/line-band-row model line))
  (def x (+ 3 left)) (def y (+ 4 brow))
  (check (= user (ts/message-timestamp-at-position model x y)) "the pointer on the clock finds the message")
  (check (nil? (ts/message-timestamp-at-position model 3 y)) "the message's words raise nothing")
  (check (ts/note-message-timestamp-hover model {:x x :y y}) "resting on the clock notes the hover")
  (check (not (ts/note-message-timestamp-hover model {:x x :y y})) "resting still changes nothing")
  (check (ts/message-timestamp-overlay model) "the tooltip paints")
  (def [rows width] (ts/message-timestamp-tooltip-rows model user))
  (check (= 7 (length rows)) "blank, four details, the session line, blank")
  (check (<= width 78))
  (check (ts/note-message-timestamp-hover model {:x x :y y :button :left}) "a held button takes it down")
  (check (nil? (ts/message-timestamp-overlay model)))
  (def running (ig/make-row {:kind :text :role "assistant" :turn-id "t2"}))
  (put (st :turn-times) "t2" @{:started 1})
  (check (= "Elapsed: turn still running" ((ts/message-timestamp-details st running) 0)))
  (check (= 3 (length (ts/message-timestamp-details st running))) "an answer shows no usage")
  (check (= "Elapsed: unavailable" ((ts/message-timestamp-details st (ig/make-row {:kind :text :role "user" :turn-id "zz"})) 0))))

(deftest "select: the pointer marks the draft, the press places the caret, the release copies"
  (history/set-composer-history-path! nil)
  (def model (m/make-model :session-id "s-draft"))
  (frame/update model (msg/window-size 80 24))
  (each c "hello brave new world" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (def [orow ocol] (model :composer-origin))
  (check (= "hello brave new world" (string/trimr (string/slice (rows orow) ocol))) "the origin is the draft's first text cell")
  (defn mouse [kind col &opt row] (frame/update model (msg/mouse kind (+ 1 ocol col) (+ 1 orow (or row 0)) :button :left)))
  (mouse :click 6)
  (mouse :release 6)
  (def e (model :editor))
  (check (deep= [0 6] [(e :row) (e :col)]) "a press on the draft puts the caret there")
  (check (nil? (editor/mark e)) "and marks nothing")
  (mouse :click 6)
  (mouse :motion 10)
  (check (= "brave" (editor/selected-text e)) "a drag marks from the press to the pointer, both ends inclusive")
  (def [_ cmd] (frame/update model (msg/mouse :release (+ 1 ocol 10) (+ 1 orow) :button :left)))
  (check (= "brave" (model :selection-text)) "the release copies what is marked")
  (check (= "brave" (editor/selected-text e)) "and the mark stays")
  (def wash (mouse/composer-mark-cells model))
  (check (deep= @[[orow (+ ocol 6) (+ ocol 10)]] wash) "the mark washes its frame cells")
  (check (mouse/selection-overlay model) "on the frame's overlay")
  (mouse :click 14) (mouse :motion 12)
  (check (= "new" (editor/selected-text e)) "a drag back marks from the pointer through the press")
  (mouse :release 12)
  (mouse :click 17) (mouse :release 17)
  (check (nil? (editor/mark e)) "a press lets the mark go")
  (mouse :click 17) (mouse :release 17)
  (check (= "world" (editor/selected-text e)) "a double click marks the word")
  (frame/update model (msg/key "x" :text "x"))
  (check (= "hello brave new x" (editor/value e)) "typing replaces the mark")
  (mouse :click 40) (mouse :release 40)
  (check (deep= [0 17] [(e :row) (e :col)]) "past the text the press clamps to its end")
  (mouse :click 2 3)
  (check (nil? (model :composer-drag)) "a press below the draft's rows is not the draft's")
  (mouse :release 2 3))

(deftest "under :none the selection wash is reverse video, nothing else"
  (def buf (screen/make-buffer 6 2))
  ((select/wash-cells [[0 1 3]]) buf)
  (def attrs (buf :attrs))
  (check (deep= @[0 16 16 16 0 0] (map |(get attrs $) (range 6))) "row 0, columns 1-3 reversed")
  (check (zero? (band (get attrs 1) screen/attr-blink)) "never blink"))

(deftest "band: a pin covering one answer row shows that row, not a count of it"
  (def p (prompt-ref))
  (def w (band-of 6 [["ask" p] "" ;(seq [i :range [0 20]] (string "answer " i))]))
  (var seen nil)
  (for off 1 9
    (m/set-band-window-offset w off)
    (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
    (check (not (find |(= "↑ 1 line above" $) vis)) (string "no one-line count at offset " off))
    (when (and (= "ask" (first vis)) (= "answer 0" (get vis 1))) (set seen true)))
  (check seen "the covered row itself stands under the pin"))

(deftest "band: at the bottom of a short band the pin gives way when only the turn's summary would show under it"
  (def p (prompt-ref))
  (def done @{:kind :finish-divider})
  (def w (band-of 6 [["Run ls then say done" p] "" "Ran 1 command" "  eval ls" "" "The output" "listed two files." "" "Done." ""
                     ["Worked for 1.5s · 1 tool call" done] ["  cached" done] ""]))
  (m/band-window-goto-bottom w)
  (def shown (map |(get $ 1) (m/band-window-visible w)))
  (check (index-of "Done." shown) (string/format "%j" shown)))

(deftest "band: a pin of two or three rows keeps the prompt's first line, its pad and last line giving way"
  (def p (prompt-ref))
  (def body [["" p] ;(seq [i :range [0 8]] [(string "line " i) p]) ["" p]])
  (var seen @{})
  (each h [8 9 10 11 12]
    (def w (band-of h [;body "" ;(seq [i :range [0 40]] (string "a" i))]))
    (m/set-band-window-offset w 30)
    (when-let [[_ rows] (m/band-window-pinned w)]
      (when (<= rows 3)
        (put seen rows true)
        (def vis (map |($ 1) (array/slice (m/band-window-visible w) 0 rows)))
        (check (= "line 0" (first vis)) (string/format "%d rows: the first line leads: %q" rows vis))
        (check (find |(string/find "omitted" $) vis) (string/format "%d rows: the marker says what went: %q" rows vis))
        (check (= (= rows 3) (truthy? (index-of "line 7" vis))) (string/format "%d rows: the last line only with a third row: %q" rows vis)))))
  (check (and (seen 2) (seen 3)) (string/format "both short pins seen: %q" (keys seen))))

(deftest "band: a band of a row or two ends on the reply, not on the turn's summary under it"
  (def done @{:kind :finish-divider})
  (def rows ["ask" "" "done" "" ["Worked for 3.1s · 1 tool call" done] "" ""])
  (each h [1 2]
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def shown (map |(get $ 1) (m/band-window-visible w)))
    (check (index-of "done" shown) (string/format "%d rows: %j" h shown)))
  (def w (band-of 3 rows))
  (m/band-window-goto-bottom w)
  (def shown (map |(get $ 1) (m/band-window-visible w)))
  (check (deep= @["done" "" "Worked for 3.1s · 1 tool call"] shown) (string/format "three rows keep the summary under the reply: %j" shown)))

(deftest "timestamps: a turn from an earlier day is stamped with its date, today's with the time alone"
  (def model (m/make-model :session-id "s-day"))
  (def st (model :state))
  (def at "2026-01-01T10:00:00.000Z")
  (def ms (format/iso-8601-ms at))
  (ig/apply-event st {"type" "turn.input_committed"
                      "payload" {"content" [{"type" "text" "text" "hello there"}] "disposition" "started" "role" "user"}
                      "metadata" {"turn_id" "t1" "occurred_at" at "log_position" 1}})
  (frame/update model (msg/window-size 100 24))
  (frame/render-state model)
  (def w (model :band))
  (def user (find |(= "user" ($ :role)) (ig/transcript-rows st)))
  (def stamp (string ((format/local-date (math/floor (/ ms 1000))) 1) ", " (format/format-clock-minute ms)))
  (def line (find-index |(and (= user (get (m/band-window-row w $) 2)) (string/find "hello" (select/line-text-with-clock model $)))
                         (range (w :count))))
  (check (and line (string/has-suffix? stamp (string/trimr (select/line-text-with-clock model line))))
         (string "the prompt's row ends on its date and time: " (and line (select/line-text-with-clock model line))))
  (check (= (format/format-clock-minute ms) (format/format-clock-stamp ms (+ ms 60000))) "the same day: the time alone")
  (check (= stamp (format/format-clock-stamp ms (+ ms (* 5 86400000)))) "five days on: the date first"))

(deftest "band: the answer cut under a pin never opens on a code block's bare edge: that row is counted above"
  (def p (prompt-ref))
  (def answer ["intro" "  ▌ let x = 1;" "  ▌" "" "| a | b |" "| 1 | 2 |" ;(seq [i :range [0 10]] (string "row " i))])
  (def w (band-of 8 [["ask" p] "" ;answer]))
  # Scrolled so the content under the pin would start on the bar-only row.
  (m/set-band-window-offset w 3)
  (def vis (map |($ 1) (m/band-window-visible w)))
  (check (= "↑ 4 lines above" (string/trim (vis 1))) (string/format "the bare edge and the blank under it counted: %q" vis))
  (check (= "| a | b |" (vis 2)) (string/format "the view starts past them: %q" vis))
  (check (= 6 (m/band-window-row-index w 2)) "the row index agrees")
  (check (not (find |(= "  ▌" $) vis)) (string/format "no bare edge shown: %q" vis)))

(deftest "band: a short band over a reply ending in a code block ends on its last code row, past the turn's summary"
  (def done @{:kind :finish-divider})
  (def rows ["ask" "" "Here is the function:" "" "  ▌ def f():" "  ▌     return 1" "  ▌" ""
             ["Worked for 4.5s · 5.7k tokens" done] ""])
  (each h [1 2 3]
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def shown (map |(get $ 1) (m/band-window-visible w)))
    (check (= "  ▌     return 1" (last shown)) (string/format "%d rows end on the code: %j" h shown))))

(deftest "band: a taller window never shows fewer rows of the newest answer under its pinned prompt"
  (def p (prompt-ref))
  (def rows [["" p] ["Run sleep 3 then say done" p] ["" p] "  eval (sh sleep 3)" "    ok" ""
             "xxxxxxxxxxxxxxxx" "xxxx" "" "Done." "" "Worked for 7.0s" ""])
  (defn answer-rows [height]
    (def w (band-of height rows))
    (m/band-window-goto-bottom w)
    (count |(index-of (string/trim ($ 1)) ["xxxxxxxxxxxxxxxx" "xxxx" "Done."]) (m/band-window-visible w)))
  (def counts (seq [h :range [4 14]] (answer-rows h)))
  (check (deep= counts (sorted counts)) (string/format "answer rows by band height 4-13: %j" counts))
  # The pin still comes, its line first, then the marker over what it hides.
  (def w (band-of 8 rows))
  (m/band-window-goto-bottom w)
  (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
  (check (= "Run sleep 3 then say done" (first vis)) (string/format "an 8-row band pins the prompt: %q" vis))
  (check (string/has-prefix? "↑" (get vis 1 "")) (string/format "the marker under it: %q" vis)))

(deftest "mouse: a link clicked with no opener here is copied and the composer says so"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 80 24))
  (def url "https://docs.example.com/guide")
  (def was mouse/openable?)
  (set mouse/openable? (fn [] nil))
  (put model :pressed-link url)
  (def [_ cmd] (frame/update model (msg/mouse :release 5 5 :button :left)))
  (set mouse/openable? was)
  (def status (or (get-in model [:composer-status :text]) ""))
  (check (string/has-prefix? "Copied (no display here to open it): " status) status)
  (check (string/find url status) "the link itself is said")
  (check cmd "a command copies it")
  (set mouse/openable? (fn [] true))
  (put model :composer-status nil)
  (put model :pressed-link url)
  (def [_ opener] (frame/update model (msg/mouse :release 5 5 :button :left)))
  (set mouse/openable? was)
  (check opener "with an opener the click opens it")
  (check (nil? (model :composer-status)) "and says nothing"))

(deftest "band: at the bottom of a finished transcript no blank rows stand past its end when the earlier prompt draws no pin"
  (def p1 (prompt-ref)) (def p2 (prompt-ref))
  (def done @{:kind :finish-divider})
  (def rows [["Run sleep 4 then say done" p1] ["line 2" p1] ["line 3" p1] ["line 4" p1] ["line 5" p1] ["line 6" p1]
             "" "✓ Waited 4s" "" "Done." "" ["Worked for 6.3s" done] "" ["say hi" p2] "" "Hi!" "" ["Worked for 1.3s" done] ""])
  (each h (range 11 19)
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def vis (map |(get $ 1) (m/band-window-visible w)))
    (check (= h (length vis)) (string/format "%d rows: the window is filled, not scrolled past the end: %j" h vis))
    (check (= "" (last vis)) (string/format "%d rows: it ends on the one trailing row: %j" h vis))
    (check (= "Worked for 1.3s" (get vis (- h 2))) (string/format "%d rows: %j" h vis))))

(deftest "band: a short band shows a reply's last paragraph whole rather than its summary under half of it"
  (def done @{:kind :finish-divider})
  (def rows ["ask" "" "Hi! I'm Nodecode, up and running." "What next?" "" ["Worked for 2.1s" done] ""])
  (def w (band-of 3 rows))
  (m/band-window-goto-bottom w)
  (def shown (map |(get $ 1) (m/band-window-visible w)))
  (check (deep= @["" "Hi! I'm Nodecode, up and running." "What next?"] shown) (string/format "three rows: the reply whole: %j" shown))
  (check (not (m/band-fragment? w 3)) "a reply shown whole is no fragment")
  (def w (band-of 4 rows))
  (m/band-window-goto-bottom w)
  (def shown (map |(get $ 1) (m/band-window-visible w)))
  (check (deep= @["Hi! I'm Nodecode, up and running." "What next?" "" "Worked for 2.1s"] shown) (string/format "four rows: the summary too: %j" shown))
  (def one (band-of 4 ["ask" "" "" "Hi!" "" ["Worked for 2.1s" done] ""]))
  (check (m/band-whole? one 3) "a one-line reply over its summary is whole in three rows")
  (check (not (m/band-fragment? one 3)) "and no fragment"))

(deftest "band: a short band one row or two short of the whole turn keeps the prompt's line over the answer, the blank under it giving way"
  (def p (prompt-ref))
  (def done @{:kind :finish-divider})
  (def rows [["" p] ["say hi in one line" p] ["" p] "" "Hi! I'm Nodecode." "" ["Worked for 0.7s" done] ""])
  (each [h want] [[4 @["say hi in one line" "Hi! I'm Nodecode." "" "Worked for 0.7s"]]
                  [5 @["say hi in one line" "" "Hi! I'm Nodecode." "" "Worked for 0.7s"]]
                  [6 @["say hi in one line" "" "" "Hi! I'm Nodecode." "" "Worked for 0.7s"]]]
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def shown (map |(get $ 1) (m/band-window-visible w)))
    (check (deep= want shown) (string/format "%d rows: %j" h shown))))

(deftest "band: a turn that fits the band is drawn as written, never pinned with its gap squeezed and blank rows under it"
  (def p (prompt-ref))
  (def done @{:kind :finish-divider})
  (def rows [["" p] ["say hi in one line" p] ["" p] "" "Hi! I'm Nodecode." "" ["Worked for 0.7s" done] ""])
  (each h (range 7 13)
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (check (nil? (m/band-window-pinned w)) (string h " rows: no pin"))
    (def shown (map |(get $ 1) (m/band-window-visible w)))
    (def at (find-index |(= "say hi in one line" $) shown))
    (check (and at (deep= @["" "" "Hi! I'm Nodecode." "" "Worked for 0.7s"] (array/slice shown (inc at) (+ at 6))))
           (string/format "%d rows: the two gap rows under the prompt: %j" h shown))))

(deftest "band: at the bottom of a finished transcript the window ends on one trailing row at every height, a pin or none"
  (def p0 (prompt-ref)) (def p1 (prompt-ref)) (def p2 (prompt-ref))
  (def done @{:kind :finish-divider})
  (def rows [["" p0] ["show a table" p0] ["" p0] "" ;(seq [i :range [0 12]] (string "| t" i " |")) "" ["Worked for 11.8s" done] ""
             ["" p1] ["Run sleep 4 then say done" p1] ["line 2" p1] ["line 3" p1] ["line 4" p1] ["line 5" p1] ["line 6" p1] ["" p1]
             "" "✓ Waited 4s" "" ["" p2] ["say hi" p2] ["" p2] "" "hi" "" ["Worked for 6.5s" done] ""])
  (each h (range 4 30)
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def vis (map |(get $ 1) (m/band-window-visible w)))
    (def empty (+ (- h (length vis)) (length (take-while |(= "" $) (reverse vis)))))
    (check (= (if (<= h 10) 0 1) empty) (string/format "%d rows: %d blank rows past Worked for: %j" h empty vis))
    (check (= "Worked for 6.5s" (find |(not= "" $) (reverse vis))) (string/format "%d rows: %j" h vis))))

(deftest "band: where the whole answer shows under a long prompt's pin, the pin keeps the prompt's first line over its marker at every height"
  (def p (prompt-ref))
  (def body [["" p] ;(seq [i :range [0 10]] [(string "line " i) p]) ["" p]])
  (def rows [;body "" ;(seq [i :range [0 30]] (string "a" i)) ""])
  (each h (range 28 40)
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
    (when-let [[_ pinned] (m/band-window-pinned w)]
      (when (pos? pinned)
        (check (index-of "line 0" (array/slice vis 0 pinned))
               (string/format "%d rows: the pin shows the prompt's first line: %q" h (array/slice vis 0 (inc pinned))))))))

(deftest "band: while a turn runs on a short band, a two-row prompt shows whole over its running call and status, not its last word alone"
  (def p (prompt-ref))
  (def a @{:kind :text :role "assistant"})
  (def lines @[" " "Run sleep 6 then say ok in one" "word" " " "" "  • Waiting 6s · running"])
  (def refs @[p p p p a a])
  (each h [4 5]
    (def w (m/make-band-window :height h))
    (m/band-window-set-lines w lines lines refs @["waiting 6s · 3.4s"] @["waiting 6s · 3.4s"] @[@{:kind :status}])
    (m/band-window-goto-bottom w)
    (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
    (check (= "Run sleep 6 then say ok in one" (first vis)) (string/format "%d rows: the prompt's first row leads: %q" h vis))
    (check (index-of "word" vis) (string/format "%d rows: and its second: %q" h vis))
    (check (index-of "• Waiting 6s · running" vis) (string/format "%d rows: the running call shows: %q" h vis))
    (check (= "waiting 6s · 3.4s" (last vis)) (string/format "%d rows: the status lane ends the band: %q" h vis))))

(deftest "band: over a long answer scrolled under a long prompt's pin, a pin of any height shows the prompt's first line, never a bare marker"
  (def p (prompt-ref))
  (def body [["" p] ;(seq [i :range [0 25]] [(string "line " i) p]) ["" p]])
  (def rows [;body "" ;(seq [i :range [0 80]] (string "a" i)) ""])
  (var pins 0)
  (each h (range 4 40)
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
    (when-let [[_ pinned] (m/band-window-pinned w)]
      (when (pos? pinned)
        (++ pins)
        (check (index-of "line 0" (array/slice vis 0 pinned))
               (string/format "%d rows: the pin shows the prompt's first line: %q" h (array/slice vis 0 (inc pinned)))))))
  (check (pos? pins) "some heights pin the prompt"))

(deftest "band: a short band under a one-row call keeps what of its summary fits, not the call alone"
  (def p (prompt-ref))
  (def done @{:kind :finish-divider})
  (def rows [["" p] ["Run sleep 5 then say done" p] ["" p] "" "✗ Waiting 5s · stopped · 3.2s" ""
             ["Stopped after 4.1s · 1 tool call" done] ""])
  (each h [3 4]
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def shown (map |(get $ 1) (m/band-window-visible w)))
    (check (and (index-of "✗ Waiting 5s · stopped · 3.2s" shown) (index-of "Stopped after 4.1s · 1 tool call" shown))
           (string/format "%d rows: the call and its summary: %j" h shown))
    (check (not= "" (last shown)) (string/format "%d rows: ends on text: %j" h shown)))
  # A call wrapped to two rows in a three-row band still shows whole, its summary giving way.
  (def w (band-of 3 [["" p] ["Run sleep 5" p] ["" p] "" "✗ Waiting 5s ·" "stopped" "" ["Stopped after 4.1s" done] ""]))
  (m/band-window-goto-bottom w)
  (def shown (map |(get $ 1) (m/band-window-visible w)))
  (check (deep= @["✗ Waiting 5s ·" "stopped"] (array/slice shown 1)) (string/format "%j" shown)))

(deftest "band: a pin cut to one row over a cut answer counts the rows it covers, never a lone prompt line"
  # At 8 rows a four-line prompt's pin had its line only, straight over
  # the reply's last paragraph: no `[+3 lines omitted]', no `↑ N lines
  # above'.
  (def p @{:kind :text :role "user"})
  (def done @{:kind :finish-divider})
  (def rows [["" p] ["x/y draft one" p] ["draft two" p] ["draft three" p] ["draft four" p] ["" p]
             "" "Thought for 1s" "" "I don't recognise x/y as a command." "" "     ▌" "     ▌ draft one" "     ▌ draft two" "     ▌" ""
             "What would you like me to do with it? I could save it" "as a note, turn it into a cell or /command"
             "different command, send it again." "" ["Worked for 2.5s" done] ""])
  (each h (range 4 24)
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
    (when (index-of "x/y draft one" vis)
      (check (or (index-of "Thought for 1s" vis) (find |(string/find "lines above" $) vis))
             (string/format "%d rows: the pin says the answer is cut: %q" h vis)))))

(deftest "band: a window cut at its top, scrolled or short, never opens on a code block's bare edge row"
  (def p @{:kind :text :role "user"})
  (def done @{:kind :finish-divider})
  (def rows [["" p] ["show it" p] ["" p] "" "Here it is:" "" "     ▌" "     ▌ draft one" "     ▌ draft two" "     ▌" ""
             "What would you like me to do with it? I could save it" "as a note, turn it into a cell or /command"
             "different command, send it again." "" ["Worked for 2.5s" done] ""])
  (each h (range 4 18)
    (def w (band-of h rows))
    (for off 0 (inc (m/band-window-max-offset w))
      (m/set-band-window-offset w off)
      (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
      (check (not= "▌" (first vis)) (string/format "%d rows at %d: %q" h off vis)))))

(deftest "band: a fork's and an eviction's lines after the turn's summary end a short band at its bottom"
  # They share the summary's look but are no summary: a short band cut
  # them as one, and End never reached them.
  (def p (prompt-ref))
  (def done @{:kind :finish-divider :turn-id "t3"})
  (def fork @{:kind :finish-divider :fork-point true})
  (def evict @{:kind :finish-divider :eviction-summary true})
  (def answer [["" p] ["also say the word blue" p] ["" p] "" "Done. Blue." "" ["Worked for 5.1s" done] ""])
  (each [mark tail] [["◆ Forked from “say hi” after turn 3 · send a prompt to keep it"
                      [["◆ Forked from “say hi” after turn 3 · send a prompt to keep it" fork] ""]]
                     ["◆ Context evicted · 1 turn · ~450 tokens · /evict"
                      [["◆ Context evicted · 1 turn · ~483 tokens · /evict" evict] ""
                       ["◆ Context evicted · 1 turn · ~450 tokens · /evict" evict] ""]]]
    (each h (range 3 21)
      (def w (band-of h [;answer ;tail]))
      (m/band-window-goto-bottom w)
      (def vis (map |(get $ 1) (m/band-window-visible w)))
      (check (= mark (find |(not= "" $) (reverse vis))) (string/format "%d rows: ends on %q: %j" h mark vis)))))

(deftest "band: the eviction and fork lines ingest writes end a short band at its bottom"
  (def st (ig/make-state))
  (def ev (fn [type payload] {"type" type "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"} "payload" payload}))
  (ig/apply-event st (ev "turn.input_committed" {"content" "also say the word blue" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.completed" {}))
  (ig/apply-event st {"type" "context.evicted" "metadata" {"occurred_at" "2026-01-01T10:00:01.000Z"}
                      "payload" {"turns" ["t1"] "evicted-tokens" 450 "reason" "operator_requested"}})
  (defn bottom-line [h]
    (def [lines plains refs] (lay/transcript-line-table (lay/project-state st :width 60)))
    (def w (m/make-band-window :height h))
    (m/band-window-set-lines w lines plains refs)
    (m/band-window-goto-bottom w)
    (string/trim (find |(not= "" (string/trim $)) (reverse (map |(get $ 1) (m/band-window-visible w))))))
  (each h (range 3 11)
    (check (string/has-prefix? "◆ Context evicted · 1 turn" (bottom-line h)) (string/format "%d rows: %q" h (bottom-line h))))
  (ig/ingest-fork-point st :title "Greeting main" :turns 1 :unsent true)
  (each h (range 3 11)
    (check (string/has-prefix? "◆ Forked" (bottom-line h)) (string/format "%d rows: %q" h (bottom-line h)))))

(deftest "band: at the bottom a finished turn's prompt is never pinned over its own answer, its summary or an eviction's line under it"
  (def p0 @{:kind :text :role "user"}) (def p1 @{:kind :text :role "user"}) (def p2 @{:kind :text :role "user"})
  (def done @{:kind :finish-divider})
  (def evicted @{:kind :finish-divider :eviction-summary true})
  (each closing [[] [["◆ Context evicted · 1 turn" evicted] ""]]
    (def rows [["" p0] ["earlier" p0] ["" p0] "" "a" "" ["Worked for 1s" done] ""
               ["" p1] ["Run sleep 5 then say ok" p1] ["" p1] "" "✓ Waited 5s" "" "ok" "" ["Worked for 6.3s" done] ""
               ;closing
               ["" p2] ["say red" p2] ["" p2] "" "Red." "" ["Worked for 1.0s" done] ""])
    (defn answer-rows [height]
      (def w (m/band-window-goto-bottom (band-of height rows)))
      (count |(index-of (string/trim ($ 1)) ["✓ Waited 5s" "ok" "Worked for 6.3s"]) (m/band-window-visible w)))
    (def counts (seq [h :range [6 24]] (answer-rows h)))
    (check (deep= counts (sorted counts))
           (string/format "%d closing rows: the older turn's answer and summary rows by band height 6-23: %j" (length closing) counts))))

(deftest "band: at the bottom a finished turn's prompt is never pinned over its answer above the 'Context retained' seam"
  (def p0 @{:kind :text :role "user"}) (def p1 @{:kind :text :role "user"}) (def p2 @{:kind :text :role "user"})
  (def done @{:kind :finish-divider})
  (def seam @{:kind :eviction-divider})
  (def evicted @{:kind :finish-divider :eviction-summary true})
  (each closing [[["◆ Context retained from here · dimmed messages above were evicted" seam]]
                 [["◆ Context retained from here · dimmed messages above were evicted" seam] ""
                  ["◆ Context evicted · 1 turn" evicted] ""]]
    (def rows [["" p0] ["earlier" p0] ["" p0] "" "a" "" ["Worked for 1s" done] ""
               ["" p1] ["also say the word green" p1] ["" p1] "" "done" "" "green" "" ["Worked for 5.3s" done]
               ;closing
               ["" p2] ["say red" p2] ["" p2] "" "Red." "" ["Worked for 1.0s" done] ""])
    (defn answer-rows [height]
      (def w (m/band-window-goto-bottom (band-of height rows)))
      (count |(index-of (string/trim ($ 1)) ["done" "green" "Worked for 5.3s"]) (m/band-window-visible w)))
    (def counts (seq [h :range [6 24]] (answer-rows h)))
    (check (deep= counts (sorted counts))
           (string/format "%d closing rows: the older turn's answer and summary rows by band height 6-23: %j" (length closing) counts))))

(deftest "mouse: rows with the same text each open their own link"
  # Equal rows were one key of a table of links by row text, so the last
  # laid out won: Alpha's `Docs' opened Beta's, and a wrapped URL's tail
  # row opened the other URL that wrapped to the same tail.
  (defn links-of [content width needle]
    (def model (m/make-model :session-id "s-links"))
    (def st (model :state))
    (ig/apply-event st (tev "turn.input_committed" {"content" [{"type" "text" "text" "links"}] "disposition" "started" "role" "user"} "2026-01-01T10:00:00.000Z"))
    (ig/apply-event st (tev "turn.assistant_message_completed" {"message" {"content" content}} "2026-01-01T10:00:01.000Z"))
    (ig/apply-event st (tev "turn.completed" {"rounds" 1} "2026-01-01T10:00:01.000Z"))
    (frame/update model (msg/window-size width 40))
    (frame/render-state model)
    (def w (model :band))
    (m/band-window-goto-bottom w)
    (seq [line :range [0 (w :count)]
          :let [plain (get (m/band-window-row w line) 1 "")
                at (string/find needle plain)
                brow (select/line-band-row model line)]
          :when (and at brow)]
      (mouse/link-at model (+ 3 (theme/text-display-width (string/slice plain 0 at))) (+ (m/band-top model) brow 1))))
  (check (deep= @["https://example.com/alpha/docs" "https://example.com/beta/docs"]
                (links-of "Alpha project:\n\n- [Docs](https://example.com/alpha/docs)\n\nBeta project:\n\n- [Docs](https://example.com/beta/docs)" 100 "Docs"))
         "each Docs opens its own page")
  (def tail "documentation/page?with=query&and=more")
  (def a (string "https://example.com/aaaa/" tail))
  (def b (string "https://example.com/bbbb/" tail))
  (def got (links-of (string "- " a "\n- " b) 40 "page?with"))
  (check (deep= @[a b] got) (string/format "each wrapped tail opens its own URL: %j" got)))

(deftest "mouse: the note a copied link leaves shows the link, and a cut one reads whole from a click"
  # The note led with 52 columns of why, so at 80 columns the URL was cut
  # off entirely, and a click on the note opened nothing.
  (def url "https://example.com/a/very/long/path/to/some/further/documentation/page?with=query&and=more")
  (defn copied [w h]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size w h))
    (def was mouse/openable?)
    (set mouse/openable? (fn [] nil))
    (put model :pressed-link url)
    (frame/update model (msg/mouse :release 5 5 :button :left))
    (set mouse/openable? was)
    [model (map mouse/plain-frame-row (frame/compose-frame model))])
  (def [_ rows] (copied 80 24))
  (def y (find-index |(string/find "Copied" $) rows))
  (check (and y (string/find "https://example.com/a/" (rows y))) (string "the link's start is shown at 80 columns:\n" (string/join rows "\n")))
  (check (string/find "and=more" (string/join rows "\n")) (string "and its end, wrapped under it:\n" (string/join rows "\n")))
  (def [model rows] (copied 40 10))
  (def y (find-index |(string/find "Copied" $) rows))
  (check (and y (string/find "read" (rows y))) (string "cut to one row, it says a click reads it:\n" (string/join rows "\n")))
  (frame/update model (msg/mouse :click 10 (inc y) :button :left))
  (def sheet (model :dialog))
  (check sheet "a click on it opens it whole")
  (check (string/find "and=more" (string/join (map |(string ($ :label)) (or (get sheet :rows) [])) " "))
         (string/format "the whole link in the sheet: %q" (get sheet :rows))))

(deftest "band: a long prompt's pin shows its last line's first row under the marker, never the wrapped tail alone"
  (def p (prompt-ref))
  # The last line wraps in three rows: its tail is a lone `|'.
  (def body [["" p] ;(seq [i :range [0 10]] [(string "line " i) p])
             ["| H | theta-" p] ["eight" p] ["|" p] ["" p]])
  (def rows [;body "" ;(seq [i :range [0 30]] (string "a" i))])
  (def lines (array ;(map |(if (indexed? $) ($ 0) $) rows)))
  (def refs (array ;(map |(if (indexed? $) ($ 1) @{:kind :text :role "assistant"}) rows)))
  (def facts (array ;(seq [i :range [0 (length rows)]] (when (index-of i [12 13]) {:continues " "}))))
  (def w (m/make-band-window :height 16))
  (m/band-window-set-lines w lines lines refs nil nil nil facts)
  (m/set-band-window-offset w 24)
  (def vis (map |($ 1) (m/band-window-visible w)))
  (def row (find-index |(string/find "omitted" $) vis))
  (check row (string/format "a marker: %q" vis))
  (check (= "line 0" (vis (dec row))) "the first line over the marker")
  (check (= "| H | theta-" (vis (inc row))) (string/format "the last line's first row under it: %q" vis))
  (check (not (index-of "|" vis)) "no lone fragment"))

(deftest "band: a window cut at its top never opens on a table's rule or a grid row's wrapped tail"
  (def src (string "| Key | Name | City | Notes |\n|---|---|---|---|\n"
                   "| A | alpha-one | Lisbon | a fairly long note about the first row that wraps in its column |\n"
                   "| B | beta-two | Porto | short |\n"
                   "| C | gamma-three | Faro | another fairly long note that wraps in its column too |"))
  (def [painted plains facts] (lay/llines-rows (md/markdown-llines src :width 60) 60))
  (def n (length plains))
  (def refs (array/new-filled n @{:kind :text :role "assistant"}))
  (check (some |(get $ :follows) facts) (string/format "the grid wraps, its tails marked: %q" plains))
  (for top 1 n
    (def w (m/make-band-window :height 3))
    (m/band-window-set-lines w painted plains refs nil nil nil facts)
    (m/set-band-window-offset w top)
    (def first-row (m/band-window-row-index w 0))
    (when first-row
      (def plain (string/trim (plains first-row)))
      (check (not (get (facts first-row) :follows)) (string/format "offset %d opens on %q: %q" top plain plains))
      (check (not (and (string/has-prefix? "─" plain) (empty? (string/replace-all "─" "" plain))))
             (string/format "offset %d opens on a lone rule: %q" top plains)))))

(deftest "band: a window cut at its top never opens mid-record in a record-form table, nor on a code line's wrapped tail"
  (def src (string "| # | Service | Region | Owner | Status | Latency ms | Notes |\n|---|---|---|---|---|---|---|\n"
                   "| 1 | auth | eu-west-1 | team-identity | ok | 12 | none |\n"
                   "| 2 | billing | us-east-1 | team-money | ok | 8 | none |\n\n"
                   "```python\ndef f(x):\n    # a trailing comment that goes past the edge of a narrow terminal window for sure\n    return x * 2\n```\n\nDone."))
  (def [painted plains facts] (lay/llines-rows (md/markdown-llines src :width 36) 36))
  (def n (length plains))
  (def refs (array/new-filled n @{:kind :text :role "assistant"}))
  (check (find |(string/find "↦" $) plains) (string/format "the code line wraps: %q" plains))
  (each h (range 9 14)
    (for top 1 n
      (def w (m/make-band-window :height h))
      (m/band-window-set-lines w painted plains refs nil nil nil facts)
      (m/set-band-window-offset w top)
      (when-let [first-row (m/band-window-row-index w 0)]
        (def plain (string/trim (plains first-row)))
        (check (not (find |(string/has-prefix? $ plain) ["Service" "Region" "Owner" "Status" "Latency" "Notes" "─"]))
               (string/format "%d rows at %d open mid-record on %q" h top plain))
        (check (not (string/find "↦" plain))
               (string/format "%d rows at %d open on a wrapped tail %q" h top plain)))))
  # A record taller than the window is still shown row by row, its middle
  # never skipped.
  (def w (m/make-band-window :height 4))
  (m/band-window-set-lines w painted plains refs nil nil nil facts)
  (m/set-band-window-offset w 3)
  (check (= 3 (m/band-window-row-index w 0)) "a 4-row window shows a 7-row record's middle"))

(deftest "band: the answer cut under a pin never opens on a blank row under the count"
  (def p (prompt-ref))
  (def w (band-of 6 [["ask" p] "" "intro" "more intro" "" "  ▌ python" "  ▌ x = 1" "" "after" "end"]))
  # The content under the pin would start on the blank before the code.
  (var seen false)
  (for off 0 (inc (m/band-window-max-offset w))
    (m/set-band-window-offset w off)
    (def vis (map |($ 1) (m/band-window-visible w)))
    (def at (find-index |(string/find "lines above" $) vis))
    (when at
      (set seen true)
      (check (not= "" (string/trim (get vis (inc at) "x"))) (string/format "at %d a blank under the count: %q" off vis))))
  (check seen "a count shows"))

(deftest "band: a pinned prompt cut after a wrapped line's first row ends that row with an …"
  (defn pinned-rows [prompt h]
    (def st (ig/make-state))
    (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                        "payload" {"content" prompt "disposition" "started" "role" "user"}})
    (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (string "Line " i " of the reply.")) "\n\n") :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width 66)))
    (def w (m/make-band-window :height h))
    (put w :width 66)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    (def vis (m/band-window-visible w))
    (def at (find-index |(string/find "lines above" ($ 1)) vis))
    (map |(string/trimr (lay/plain-frame-row ($ 0))) (array/slice vis 0 (or at 0))))
  # A one-line prompt wrapped in two rows, pinned in one.
  (def one (pinned-rows "Run sleep 3 then say done in a short paragraph of about forty words" 8))
  (check (= 1 (length one)) (string/format "a one-row pin: %q" one))
  (check (string/has-prefix? "Run sleep 3 then say done in a short paragraph of…" (string/trim (get one 0 "")))
         (string/format "its row says the line goes on: %q" one))
  # The clock is the time of day, AM or PM by when the test runs.
  (check (or (string/has-suffix? "AM" (get one 0 "")) (string/has-suffix? "PM" (get one 0 ""))) (string/format "the clock kept: %q" one))
  # Pinned whole, nothing is cut.
  (def whole (pinned-rows "Run sleep 3 then say done in a short paragraph of about forty words" 9))
  (check (not (find |(string/find "…" $) whole)) (string/format "a whole pin has no …: %q" whole))
  # A long prompt's last line, wrapped, shows its first row under the marker.
  (def long (pinned-rows (string/join [;(seq [i :range [0 8]] (string "line " i))
                                       "- see https://example.com/a/really/long/url/that/should/wrap/sensible.html for more"] "\n") 14))
  (def last-row (find |(string/find "see https" $) long))
  (check (and (find |(string/find "omitted" $) long) last-row) (string/format "the marker and the last line: %q" long))
  (check (and last-row (string/has-suffix? "…" last-row)) (string/format "the last line's cut row ends on an …: %q" long)))

(deftest "band: a window too short for more than a wrapped line's tail shows the count of the rows above instead"
  (defn screen [w h]
    (def model (m/make-model :session-id "s-frag"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Reproduce the problem"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed"
                                    "payload" {"message" {"content" (string (string/join (seq [i :range [0 12]] (string "Para " i " text.")) "\n\n")
                                                                            "\n\n- see https://example.com/a/b/sensible.html for more")}}
                                    "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (each [w h] [[20 6] [20 5] [40 6]]
    (def rows (screen w h))
    (check (not (find |(index-of $ ["more" "sensible.html for more"]) rows)) (string/format "%dx%d: no lone tail: %q" w h rows))
    (check (find |(string/find "↑" $) rows) (string/format "%dx%d: the rows above counted: %q" w h rows)))
  # Two rows of the line still show as they are.
  (def rows (screen 20 7))
  (check (index-of "more" rows) (string/format "20x7 keeps its two rows: %q" rows)))

(deftest "band: a taller window never shows less of the newest reply's wrapped last paragraph"
  (defn screen [w h &opt draft]
    (def model (m/make-model :session-id "s-tall"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Write a report"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed"
                                    "payload" {"message" {"content" (string (string/join (seq [i :range [0 12]] (string "Para " i " text.")) "\n\n")
                                                                            "\n\nSome critics treat the whole debate with floccinaucinihilipilificationfloccinaucinihilipilification, dismissing it as worthless.")}}
                                    "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (put model :transcript-dirty true)
    (when draft (editor/insert (model :editor) draft))
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (each h [9 10 11 12 13]
    (def rows (screen 40 h))
    (check (index-of "worthless." rows) (string/format "40x%d shows the reply's end: %q" h rows)))
  (def draft "This is a draft that should wrap over four rows of the composer at fifty columns wide so that the band gets shorter by a few rows here")
  (each h [15 16 17]
    (def rows (screen 50 h draft))
    (def at (index-of "worthless." rows))
    (check (and at (> at 0) (not= "" (get rows (dec at) "")) (not (string/find "↑" (get rows (dec at) ""))))
           (string/format "50x%d with a 4-row draft shows two rows of the paragraph: %q" h rows))))

(deftest "band: a window too short for a one-line reply's summary shows the reply, not the count of the rows above"
  (defn screen [w h]
    (def model (m/make-model :session-id "s-done"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Write a report"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed"
                                    "payload" {"message" {"content" (string/join (seq [i :range [0 12]] (string "Para " i " of the report, long enough to wrap at narrow widths.")) "\n\n")}}
                                    "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Run sleep 3 then say done"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t2" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "Done."}}
                                    "metadata" {"turn_id" "t2" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t2" "occurred_at" at}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (each [w h] [[30 8] [30 7] [40 8] [60 8] [24 7] [20 6]]
    (def rows (screen w h))
    (check (find |(string/has-prefix? "Done." $) rows) (string/format "%dx%d shows the reply: %q" w h rows))
    (check (not (find |(string/find "↑" $) rows)) (string/format "%dx%d counts no rows above: %q" w h rows)))
  # With a row more, the summary shows under it.
  (def rows (screen 30 9))
  (check (and (find |(string/has-prefix? "Done." $) rows) (find |(string/has-prefix? "Worked" $) rows))
         (string/format "30x9 shows the reply over its summary: %q" rows)))

(deftest "band: at its bottom under a pin, a band cut mid-table spends its rows on the table, not on blank rows under the summary"
  (def prompt (string "Reply in markdown only, no tools: a heading \"Report\", a 7-column table (#, Service, Region, Owner, Status, Latency ms, Notes) "
                      "with 3 rows, then a 4-column table with 2 rows, then a python code block of a function double(x) whose return line has a very "
                      "long trailing comment of about 90 characters, then a bullet list where one bullet is \"see https://example.com/a/really/long/url/"
                      "inside/a/bullet/point/that/should/wrap/somewhere/sensible.html for more\", then a sentence containing the word "
                      "floccinaucinihilipilificationfloccinaucinihilipilification."))
  (def reply (string "## Report\n\n| # | Service | Region | Owner | Status | Latency ms | Notes |\n|---|---|---|---|---|---|---|\n"
                     "| 1 | auth-api | us-east-1 | Platform Team | Healthy | 42 | Primary login endpoint |\n"
                     "| 2 | billing | eu-west-1 | Payments Team | Degraded | 318 | Investigating slow queries |\n"
                     "| 3 | search | ap-south-1 | Discovery Team | Healthy | 87 | Index rebuild scheduled |\n\n"
                     "| Metric | Current | Target | Trend |\n|---|---|---|---|\n| Uptime % | 99.92 | 99.95 | Improving |\n| Error rate % | 0.8 | 0.5 | Stable |\n\n"
                     "```python\ndef double(x):\n    return x * 2  # This function simply multiplies the input value by two and returns the doubled result to the caller\n```\n\n"
                     "- First item in the list\n- see https://example.com/a/really/long/url/inside/a/bullet/point/that/should/wrap/somewhere/sensible.html for more\n"
                     "- Last item in the list\n\nSome critics treat the whole debate with floccinaucinihilipilificationfloccinaucinihilipilification, dismissing it as worthless."))
  (def model (m/make-model :session-id "s-table"))
  (frame/update model (msg/window-size 100 40))
  (def at "2026-12-20T04:38:00Z")
  (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" prompt}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" reply}} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (put model :transcript-dirty true)
  (frame/update model (msg/window-size 100 40))
  (frame/compose-frame model)
  (def band (model :band))
  (def vis (map |(string/trim ($ 1)) (m/band-window-visible band)))
  (def worked (find-index |(string/has-prefix? "Worked" $) vis))
  (def under (+ (- (band :height) (length vis)) (if worked (- (length vis) worked 1) 0)))
  (check (and worked (<= under 1)) (string/format "at most one blank row under the summary (%q): %q" under vis))
  (def count-at (find-index |(string/has-prefix? "↑" $) vis))
  (check (and count-at (string/find "│" (get vis (inc count-at) "")) (not (string/has-prefix? "│" (get vis (inc count-at) ""))))
         (string/format "a table row opens under the count: %q" vis)))

(deftest "band: scrolled past a prompt, an unpinned window never opens on the prompt's empty fill row or a blank"
  (def prompt (string "Reply in markdown only, no tools: a heading \"Report\", a 7-column table (#, Service, Region, Owner, Status, Latency ms, Notes) "
                      "with 3 rows, then a 4-column table with 2 rows, then a python code block of a function double(x) whose return line has a very "
                      "long trailing comment of about 90 characters, then a sentence containing a long word."))
  (def reply (string "## Report\n\n| # | Service | Region | Owner | Status | Latency ms | Notes |\n|---|---|---|---|---|---|---|\n"
                     "| 1 | auth-api | us-east-1 | Platform Team | Healthy | 42 | Primary login endpoint |\n"
                     "| 2 | billing | eu-west-1 | Payments Team | Degraded | 318 | Investigating slow queries |\n\n"
                     "First paragraph of the closing notes.\n\nSecond paragraph of the closing notes.\n\n"
                     "Some critics treat the whole debate with scorn, dismissing it as worthless."))
  (each [w h] [[70 18] [70 14]]
    (def model (m/make-model :session-id "s-fill"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" prompt}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" reply}} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (def band (model :band))
    (var seen 0)
    (for off 1 (m/band-window-max-offset band)
      (m/set-band-window-offset band off)
      (unless (m/band-window-pinned band)
        (++ seen)
        (def vis (m/band-window-visible band))
        (check (not= "" (string/trim (get-in vis [0 1] "")))
               (string/format "%dx%d at %d: the band opens on a row to read: %q" w h off (map |(string/trim ($ 1)) vis)))))
    (check (pos? seen) (string/format "%dx%d: some window is unpinned" w h))))

(deftest "band: a pinned one-line prompt's last row, the line's wrapped tail, starts with an … so a cut word reads as an end piece"
  (def prompt (string "Reply in markdown only, no tools: a heading, two tables, a code block and a bullet list, then a sentence "
                      "containing the word floccinaucinihilipilificationfloccinaucinihilipilification."))
  (def st (ig/make-state))
  (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                      "payload" {"content" prompt "disposition" "started" "role" "user"}})
  (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (string "Line " i " of the reply.")) "\n\n") :turn-id "t1")
  (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width 36)))
  (def w (m/make-band-window :height 20))
  (put w :width 36)
  (m/band-window-set-lines w lines plains refs nil nil nil facts)
  (m/band-window-goto-bottom w)
  (def vis (m/band-window-visible w))
  (def marker (find-index |(string/find "omitted" ($ 1)) vis))
  (def tail (and marker (string/trim (lay/plain-frame-row ((get vis (inc marker)) 0)))))
  (check marker (string/format "the pin counts the rows it hides: %q" (map |($ 1) vis)))
  (check (and tail (string/has-prefix? "…" tail) (string/has-suffix? "ilification." tail))
         (string/format "its last row reads as the line's end: %q" tail)))

(deftest "band: at its bottom under a pin, the rows a cut steps past go to the reply or the prompt, never to blank rows under the summary"
  (def prompt (string "Reply in markdown only, no tools: a heading \"Report\", a 7-column table (#, Service, Region, Owner, Status, Latency ms, Notes) "
                      "with 3 rows, then a 4-column table with 2 rows, then a python code block of a function double(x) whose return line has a very "
                      "long trailing comment of about 90 characters, then a bullet list where one bullet is \"see https://example.com/a/really/long/url/"
                      "inside/a/bullet/point/that/should/wrap/somewhere/sensible.html for more\", then a sentence containing the word "
                      "floccinaucinihilipilificationfloccinaucinihilipilification."))
  (def reply (string "## Report\n\n| # | Service | Region | Owner | Status | Latency ms | Notes |\n|---|---|---|---|---|---|---|\n"
                     "| 1 | auth-api | us-east-1 | Platform Team | Healthy | 42 | Primary login endpoint |\n"
                     "| 2 | billing | eu-west-1 | Payments Team | Degraded | 318 | Investigating slow queries |\n"
                     "| 3 | search | ap-south-1 | Discovery Team | Healthy | 87 | Index rebuild scheduled |\n\n"
                     "| Metric | Current | Target | Trend |\n|---|---|---|---|\n| Uptime % | 99.92 | 99.95 | Improving |\n| Error rate % | 0.8 | 0.5 | Stable |\n\n"
                     "```python\ndef double(x):\n    return x * 2  # This function simply multiplies the input value by two and returns the doubled result to the caller\n```\n\n"
                     "- First item in the list\n- see https://example.com/a/really/long/url/inside/a/bullet/point/that/should/wrap/somewhere/sensible.html for more\n"
                     "- Last item in the list\n\nSome critics treat the whole debate with floccinaucinihilipilificationfloccinaucinihilipilification, dismissing it as worthless."))
  (each done [false true]
    (def model (m/make-model :session-id "s-table-bottom"))
    (def at "2026-12-20T04:38:00Z")
    (defn turn [id p r]
      (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" p}] "disposition" "started" "role" "user"} "metadata" {"turn_id" id "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" r}} "metadata" {"turn_id" id "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" id "occurred_at" at}}))
    (turn "t1" prompt reply)
    (when done (turn "t2" "Now say done" "Done."))
    (each [w h] [[80 38] [80 41] [100 30] [100 40] [120 36] [120 40]]
      (frame/update model (msg/window-size w h))
      (put model :transcript-dirty true)
      (frame/update model (msg/window-size w h))
      (frame/compose-frame model)
      (def band (model :band))
      (def vis (map |(string/trim ($ 1)) (m/band-window-visible band)))
      (def worked (ig/find-last-index |(string/has-prefix? "Worked" $) vis))
      (def under (+ (- (band :height) (length vis)) (if worked (- (length vis) worked 1) 0)))
      (check (and worked (<= under 1))
             (string/format "%dx%d%s: %q blank rows under the summary: %q" w h (if done ", Done. newest" "") under vis)))))

(deftest "band: at its bottom on a 16-24 row window, a cut reply ends on its summary and the one blank under it, the rows it steps past counted above"
  (def prompt (string "Reply in markdown only, no tools: a heading \"Report\", a 7-column table (#, Service, Region, Owner, Status, Latency ms, Notes) "
                      "with 3 rows, then a 4-column table with 2 rows, then a python code block of a function double(x) whose return line has a very "
                      "long trailing comment of about 90 characters, then a bullet list where one bullet is \"see https://example.com/a/really/long/url/"
                      "inside/a/bullet/point/that/should/wrap/somewhere/sensible.html for more\", then a sentence containing the word "
                      "floccinaucinihilipilificationfloccinaucinihilipilification."))
  (def reply (string "## Report\n\n| # | Service | Region | Owner | Status | Latency ms | Notes |\n|---|---|---|---|---|---|---|\n"
                     "| 1 | auth-api | us-east-1 | Platform Team | Healthy | 42 | Primary login endpoint |\n"
                     "| 2 | billing | eu-west-1 | Payments Team | Degraded | 318 | Investigating slow queries |\n"
                     "| 3 | search | ap-south-1 | Discovery Team | Healthy | 87 | Index rebuild scheduled |\n\n"
                     "| Metric | Current | Target | Trend |\n|---|---|---|---|\n| Uptime % | 99.92 | 99.95 | Improving |\n| Error rate % | 0.8 | 0.5 | Stable |\n\n"
                     "```python\ndef double(x):\n    return x * 2  # This function simply multiplies the input value by two and returns the doubled result to the caller\n```\n\n"
                     "- First item in the list\n- see https://example.com/a/really/long/url/inside/a/bullet/point/that/should/wrap/somewhere/sensible.html for more\n\n"
                     "Some critics treat the whole debate with floccinaucinihilipilificationfloccinaucinihilipilification."))
  (each [newest sizes] [[nil [[40 17] [40 18] [50 17] [50 18] [60 16] [60 17] [60 18] [70 16] [70 18] [80 18] [90 18]]]
                        ["Done." [[40 22] [40 23] [40 24] [50 22] [50 23] [60 22] [90 22]]]]
    (def model (m/make-model :session-id "s-cut-bottom"))
    (def at "2026-12-20T04:38:00Z")
    (defn turn [id p r]
      (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" p}] "disposition" "started" "role" "user"} "metadata" {"turn_id" id "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" r}} "metadata" {"turn_id" id "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" id "occurred_at" at}}))
    (turn "t1" prompt reply)
    (when newest (turn "t2" "Now say done" newest))
    (each [w h] sizes
      (frame/update model (msg/window-size w h))
      (put model :transcript-dirty true)
      (frame/update model (msg/window-size w h))
      (frame/compose-frame model)
      (def band (model :band))
      (def vis (map |(string/trim ($ 1)) (m/band-window-visible band)))
      (def text-end (inc (or (ig/find-last-index |(not= "" $) vis) -1)))
      (def under (- (band :height) text-end))
      (check (and (string/has-prefix? "Worked" (get vis (dec text-end) "")) (<= under 1))
             (string/format "%dx%d%s: %d blank rows under the summary: %q" w h (if newest ", Done. newest" "") under vis)))))

(deftest "band: an 8-9 row window spends the header's blank rows on the newest reply rather than open on a blank or a word's wrapped tail"
  (def word "Some critics treat the whole debate with floccinaucinihilipilificationfloccinaucinihilipilification.")
  (defn screen [w h newest]
    (def model (m/make-model :session-id "s-short-band"))
    (def at "2026-12-20T04:38:00Z")
    (defn ev [id type payload] (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" id "occurred_at" at}}))
    (ev "t1" "turn.input_committed" {"content" [{"type" "text" "text" "Write a report"}] "disposition" "started" "role" "user"})
    (ev "t1" "turn.assistant_message_completed" {"message" {"content" (string (string/join (seq [i :range [0 12]] (string "Para " i " text.")) "\n\n") "\n\n" word)}})
    (ev "t1" "turn.completed" {"rounds" 1})
    (when (= newest :sleep)
      (ev "t2" "turn.input_committed" {"content" [{"type" "text" "text" "Run sleep 3 then say done"}] "disposition" "started" "role" "user"})
      (ev "t2" "turn.started" {"model" "m1" "provider" "mock"})
      (ev "t2" "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(ev/sleep 3)\"}"})
      (ev "t2" "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "content" "nil" "is-error" false})
      (ev "t2" "turn.assistant_message_completed" {"message" {"content" "Done."}})
      (ev "t2" "turn.completed" {"rounds" 1}))
    (frame/update model (msg/window-size w h))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (defn leading-blanks [rows]
    # The blank rows between the header (the first row of text) and the band's first text.
    (def head (find-index |(not= "" $) rows))
    (length (take-while |(= "" $) (array/slice rows (inc head)))))
  (each w [60 40 20]
    (def rows (screen w 8 :sleep))
    (check (find |(string/has-prefix? "Done." $) rows) (string/format "%dx8 shows the reply: %q" w rows))
    (check (<= (leading-blanks rows) 1) (string/format "%dx8: at most one blank row over the band's text: %q" w rows)))
  (each h [8 9]
    (def rows (screen 30 h :word))
    (check (or (index-of "floccinaucinihilipilif" rows) (find |(string/has-prefix? "↑" $) rows))
           (string/format "30x%d opens the word on its first row, or counts the rows above its tail: %q" h rows))))

(deftest "band: at its bottom a short band opens on the reply's rows or counts the rows above, never a blank over hidden text"
  (def word "Some critics treat the whole debate with floccinaucinihilipilificationfloccinaucinihilipilification.")
  (def items (string (string/join (seq [i :range [1 25]] (string i ". Line number " i " about terminals and their long history.")) "\n")
                     "\n25. Despite its age, the terminal is still one of the most powerful tools a developer has."))
  (defn screen [w h newest]
    (def model (m/make-model :session-id "s-short-band-top"))
    (def at "2026-12-20T04:38:00Z")
    (defn ev [id type payload] (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" id "occurred_at" at}}))
    (ev "t1" "turn.input_committed" {"content" [{"type" "text" "text" "Write a report"}] "disposition" "started" "role" "user"})
    (ev "t1" "turn.assistant_message_completed"
        {"message" {"content" (string "- **Postmortem**: a bullet with some words in it\n- another bullet\n\n"
                                      (string/join (seq [i :range [0 12]] (string "Para " i " text.")) "\n\n") "\n\n" word)}})
    (ev "t1" "turn.completed" {"rounds" 1})
    (case newest
      :sleep (do (ev "t2" "turn.input_committed" {"content" [{"type" "text" "text" "Run sleep 5 then say done"}] "disposition" "started" "role" "user"})
               (ev "t2" "turn.started" {"model" "m1" "provider" "mock"})
               (ev "t2" "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(ev/sleep 5)\"}"})
               (ev "t2" "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "content" "nil" "is-error" false})
               (ev "t2" "turn.assistant_message_completed" {"message" {"content" "done"}})
               (ev "t2" "turn.completed" {"rounds" 1}))
      :items (do (ev "t3" "turn.input_committed" {"content" [{"type" "text" "text" "Write about 25 short numbered lines"}] "disposition" "started" "role" "user"})
               (ev "t3" "turn.assistant_message_completed" {"message" {"content" items}})
               (ev "t3" "turn.completed" {"rounds" 1})))
    (frame/update model (msg/window-size w h))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (defn band-top [rows]
    # The first row under the header and its blank pad.
    (def head (find-index |(not= "" $) rows))
    (find |(not= "" $) (array/slice rows (inc head))))
  # An 8-row window: the header's blanks go to a band of three that shows
  # more of the cut reply, not a blank over two of its rows.
  (def rows (screen 30 8 :items))
  (check (index-of "still one of the" rows) (string/format "30x8 shows the item's earlier row: %q" rows))
  (check (= "still one of the" (rows 1)) (string/format "30x8: straight under the header: %q" rows))
  (def rows (screen 20 8 :word))
  (check (and (string/has-suffix? "ion." (rows 3)) (all |(not= "" $) (array/slice rows 1 4)))
         (string/format "20x8: three rows of the word under the header: %q" rows))
  # A taller window never shows fewer of its rows.
  (each h [9 10]
    (def rows (screen 30 h :items))
    (check (and (index-of "still one of the" rows) (index-of "the terminal is" rows))
           (string/format "30x%d shows no less than 30x8: %q" h rows)))
  # A band opening on a blank with text above counts the rows above instead.
  (each [w h newest] [[60 14 :sleep] [60 15 nil] [80 15 nil]]
    (def rows (screen w h newest))
    (def top (band-top rows))
    (check (or (string/has-prefix? "↑ " top) (string/has-prefix? "✓ " top))
           (string/format "%dx%d: the band opens on the count or the call, not a blank over them: %q" w h rows))))

(deftest "band: at the bottom under a pinned prompt, a reply ending in a table shown as records shows its end and its summary, no blank rows under it"
  (def names ["One" "Two" "Three" "Four" "Five" "Six" "Seven" "Eight" "Nine"])
  (def letters ["A" "B" "C" "D" "E" "F" "G" "H" "I"])
  # Labels too long to stand beside their values at 40: each record is
  # three rows a field, taller than the rows under the pin.
  (def header (seq [[i n] :pairs names] (string "Column Number " n " " (letters i) (letters i))))
  (def table (string "| " (string/join header " | ") " |\n|" (string/repeat "---|" 9) "\n"
                     (string/join (seq [ch :in ["a" "b" "c"]] (string "| " (string/join (seq [_ :in letters] (string/repeat ch 12)) " | ") " |")) "\n")))
  (def reply (string "# Heading\n\nSome intro paragraph with a few words in it.\n\n- one\n- two\n- three\n\n" table "\n\nThat is all, thank you."))
  (defn screen [w h lines]
    (def model (m/make-model :session-id "s-records"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (def prompt (string/join (seq [i :range [0 lines]] (string "Prompt line " i " asks for one more thing here.")) "\n"))
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" prompt}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" reply}} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:04Z"}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (each [w h lines] [[40 28 22] [40 30 22] [40 32 22] [120 33 3] [120 36 3] [80 24 3]]
    (def rows (screen w h lines))
    (def said (string/format "%dx%d, a %d-line prompt:\n%s" w h lines (string/join rows "\n")))
    (def worked (find-index |(string/has-prefix? "Worked" $) rows))
    (check (index-of "That is all, thank you." rows) (string "the reply's end shows at " said))
    (check worked (string "the summary shows at " said))
    (def composer (find-index |(string/has-prefix? ">" $) rows))
    # The band's own blank under the summary, and the two over the composer.
    (check (and worked composer (<= (- composer worked 1) 3)) (string "no blank rows under the summary at " said))))

(deftest "band: every wheel notch over a table shown as records moves the text, up from the bottom and down from the top"
  (def letters ["A" "B" "C" "D" "E" "F" "G" "H" "I"])
  (def header (seq [l :in letters] (string "Col " l)))
  (def table (string "| " (string/join header " | ") " |\n|" (string/repeat "---|" 9) "\n"
                     (string/join (seq [ch :in ["a" "b" "c" "d" "e" "f"]] (string "| " (string/join (seq [_ :in letters] (string/repeat ch 12)) " | ") " |")) "\n")))
  (def model (m/make-model :session-id "s-wheel"))
  (frame/update model (msg/window-size 40 30))
  (def at "2026-12-20T04:38:00Z")
  (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Show a table"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" (string "Intro words.\n\n" table "\n\nThat is all.")}} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:04Z"}})
  (put model :transcript-dirty true)
  (frame/update model (msg/window-size 40 30))
  (defn text [] (string/join (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)) "\n"))
  (each dir [:line-up :line-down]
    (var notch 0)
    (var was (text))
    (def edge (if (= dir :line-up) |(= 0 ((model :band) :top)) |(m/band-window-at-bottom? (model :band))))
    (while (and (not (edge)) (< notch 40))
      (frame/scroll-transcript model dir mouse/wheel-rows)
      (++ notch)
      (def now (text))
      (check (not= was now) (string/format "%s notch %d moved the text:\n%s" dir notch now))
      (set was now))))

(deftest "band: a pinned prompt's [+N lines omitted] counts the lines it hides, a wrapped line once, at every width"
  (defn pinned-rows [width h]
    (def st (ig/make-state))
    (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                        "payload" {"content" "line one of the draft\nline two\nline three\nline four is longer than the width of the window here\nfive"
                                   "disposition" "started" "role" "user"}})
    (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (string "Line " i " of the reply.")) "\n\n") :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width width)))
    (def w (m/make-band-window :height h))
    (put w :width width)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    (map |(string/trim (lay/plain-frame-row ($ 0))) (m/band-window-visible w)))
  (each [width h] [[30 22] [40 22] [60 18] [81 18]]
    (def rows (pinned-rows width h))
    (check (find |(= "[+3 lines omitted]" $) rows)
           (string/format "%dx%d: lines two to four hidden, line four wrapped or not: %q" width h rows))))

(deftest "band: a multi-line prompt pinned in one row ends its row with an …, not reading as a one-line prompt"
  (def st (ig/make-state))
  (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                      "payload" {"content" "line one of the draft\nline two\nline three\nfive" "disposition" "started" "role" "user"}})
  (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (string "Line " i " of the reply.")) "\n\n") :turn-id "t1")
  (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width 81)))
  (each h [9 10]
    (def w (m/make-band-window :height h))
    (put w :width 81)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    (def vis (map |(string/trim (lay/plain-frame-row ($ 0))) (m/band-window-visible w)))
    (check (not (find |(string/find "omitted" $) vis)) (string/format "%d rows: a pin of one row: %q" h vis))
    (check (string/has-prefix? "line one of the draft…" (get vis 0 ""))
           (string/format "%d rows: the pinned line says more of the prompt follows: %q" h vis))))

(deftest "band: at its bottom, a window cut at its top never opens on a table's body row with no header and no count over it"
  (def st (ig/make-state))
  (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                      "payload" {"content" "make a table" "disposition" "started" "role" "user"}})
  (ig/ingest-message-fact st "assistant" (string (string/join (seq [i :range [0 10]] (string "Para " i " text.")) "\n\n")
                                                 "\n\n| Alpha | Bravo | Charlie | Delta | Echo | Foxtrot |\n|---|---|---|---|---|---|\n"
                                                 "| absolutely | wonderland | x | y | z | w |\n| neighborhood | masterpieces | breakthrough | a | b | c |\n")
                          :turn-id "t1")
  (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t2" "occurred_at" "2026-01-01T10:01:00.000Z"}
                      "payload" {"content" "say hi" "disposition" "started" "role" "user"}})
  (ig/ingest-message-fact st "assistant" "hi" :turn-id "t2")
  (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width 100)))
  (each h (range 6 14)
    (def w (m/make-band-window :height h))
    (put w :width 100)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    (def top (string/trim (get-in (m/band-window-visible w) [0 1] "")))
    (check (not (or (string/has-prefix? "absolutely" top) (string/has-prefix? "neighborhood" top)))
           (string/format "%d rows: the band opens on %q" h top))))

(deftest "band: a multi-line prompt pinned in one row on a window with no clock puts its … after the line's last letter"
  (def st (ig/make-state))
  (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                      "payload" {"content" "line one of the draft\nline two\nline three\nfive" "disposition" "started" "role" "user"}})
  (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (string "Line " i " of the reply.")) "\n\n") :turn-id "t1")
  (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width 30)))
  (each h [9 10]
    (def w (m/make-band-window :height h))
    (put w :width 30)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    (def top (string/trim (lay/plain-frame-row (get-in (m/band-window-visible w) [0 0] ""))))
    (check (= "line one of the draft…" top)
           (string/format "30x%d: the … follows the line, the row has room: %q" h top))))

(deftest "band: a one-line prompt pinned with middle rows of its line hidden counts those rows, not a line"
  (def prompt "Reply with exactly this markdown and nothing else: a bullet list of three items, each one a sentence of about twenty words on why ponds matter, then a code block holding one line (a print of a long string) and a short line")
  (each [width h] [[40 18] [60 18] [80 22]]
    (def st (ig/make-state))
    (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                        "payload" {"content" prompt "disposition" "started" "role" "user"}})
    (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (string "Line " i " of the reply.")) "\n\n") :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width width)))
    (def w (m/make-band-window :height h))
    (put w :width width)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    (def rows (map |(string/trim (lay/plain-frame-row ($ 0))) (m/band-window-visible w)))
    (check (not (find |(string/find "line omitted" $) rows))
           (string/format "%dx%d: no line of the one-line prompt is hidden whole: %q" width h rows))
    (check (find |(peg/match ~(* "[+" :d+ " rows omitted]" -1) $) rows)
           (string/format "%dx%d: the marker counts the rows hidden: %q" width h rows))))

(deftest "band: a short band at its bottom keeps a stopped turn's Stopped after line under its reply"
  (def st (ig/make-state))
  (def at "2026-12-20T04:38:00Z")
  (ig/apply-event st {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Tell me about ponds"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-event st {"type" "turn.started" "payload" {"model" "m1" "provider" "mock"} "metadata" {"turn_id" "t1" "occurred_at" at}})
  (ig/apply-delta st {"type" "text" "text" "Ponds are small bodies of still water that host many kinds of life.\n\nHere are two reasons they matter:\n\n- They hold rain water and slow down floods in the spring.\n- They feed frogs, birds and many insects all year."} "t1")
  (ig/apply-event st {"type" "turn.cancelled" "payload" {} "metadata" {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:01.800Z"}})
  (each width [30 40 60]
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width width)))
    (each h (range 3 11)
      (def w (m/make-band-window :height h))
      (put w :width width)
      (m/band-window-set-lines w lines plains refs nil nil nil facts)
      (m/band-window-goto-bottom w)
      (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
      (check (= "Stopped after 1.8s" (last (filter |(not (empty? $)) vis)))
             (string/format "%dx%d: the band says the reply was cut short: %q" width h vis)))))

(deftest "band: PgDn and PgUp through stacked table records and a wrapped code line move the page on every press"
  (def code-line (string "    result = compute_something(argument_number_one, argument_number_two, argument_number_three, "
                         (string/repeat "x" 50) ")"))
  (def record "| Header cell with words %s | records from upstream systems of this stage | more text here | yet more words | stage text | final words here |\n")
  (def src (string "Intro paragraph.\n\n```python\ndef f():\n" code-line "\n    return result\n```\n\n"
                   "| Column One | Another fairly long header | Third | Fourth col | Fifth | Sixth |\n|---|---|---|---|---|---|\n"
                   (string/format record "A") (string/format record "B") (string/format record "C") "\nDone."))
  (each width [38 40 48 50]
    (def st (ig/make-state))
    (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                        "payload" {"content" "Reply with a python code block and a table" "disposition" "started" "role" "user"}})
    (ig/ingest-message-fact st "assistant" src :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width width)))
    (each h (range 10 28)
      (def w (m/make-band-window :height h))
      (put w :width width)
      (m/band-window-set-lines w lines plains refs nil nil nil facts)
      # The first content row drawn: the pinned prompt's rows aside.
      (defn drawn [] (let [p (last (m/band-window-pieces w))] (if (indexed? p) (p 0) -1)))
      (m/band-window-goto-top w)
      (var guard 0)
      (while (and (not (m/band-window-at-bottom? w)) (< (++ guard) 40))
        (def before [(m/band-window-offset w) (drawn)])
        (m/band-window-page w 1)
        (check (> (drawn) (before 1))
               (string/format "%dx%d: PgDn from offset %d drew from row %d again (offset %d)" width h (before 0) (before 1) (m/band-window-offset w))))
      (set guard 0)
      (while (and (pos? (m/band-window-offset w)) (< (++ guard) 40))
        (def before [(m/band-window-offset w) (drawn)])
        (m/band-window-page w -1)
        (check (or (zero? (m/band-window-offset w)) (< (drawn) (before 1)))
               (string/format "%dx%d: PgUp from offset %d drew from row %d again (offset %d)" width h (before 0) (before 1) (m/band-window-offset w)))))))

(deftest "band: the count of the lines above counts wrapped lines once, at any width, pinned or not"
  (def para |(string "Para " $ " runs on long enough to wrap at a narrow width and once more at the narrowest one."))
  # [count paragraph] over each window whose count stands over a
  # paragraph's first row.
  (defn counts [width h asked]
    (def st (ig/make-state))
    (when asked
      (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                          "payload" {"content" "Write thirty paragraphs" "disposition" "started" "role" "user"}}))
    (ig/ingest-message-fact st "assistant" (string/join (seq [i :range [0 30]] (para i)) "\n\n") :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width width)))
    (def w (m/make-band-window :height h))
    (put w :width width)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (def found @[])
    (for off 0 (inc (m/band-window-max-offset w))
      (m/set-band-window-offset w off)
      (def vis (map |(string/trim ($ 1)) (m/band-window-visible w)))
      (def k (find-index |(string/has-prefix? "↑" $) vis))
      (when-let [_ k n (scan-number (get (peg/match ~(* "↑ " (<- :d+)) (vis k)) 0 ""))
                 para (scan-number (get (peg/match ~(* "Para " (<- :d+) " ") (get vis (inc k) "")) 0 ""))]
        (array/push found [n para])))
    # With no pin the count is of the band's lines above: the rows over
    # the first paragraph too.
    [found (if asked 0 (find-index |(string/find "Para 0 " $) plains))])
  (each [asked h] [[true 8] [true 12] [false 8]]
    (each width [40 60 100]
      (def [here lead] (counts width h asked))
      (when (or asked (not= width 60))
        (check (not (empty? here)) (string/format "%dx%d: a count over a paragraph" width h)))
      # Each paragraph above is a line and the blank under it another.
      (def wrong (find (fn [[n k]] (not= n (+ lead (* 2 k)))) here))
      (check (nil? wrong) (string/format "%dx%d prompt %q: [count paragraph] %q, %d lines over the first paragraph" width h asked wrong lead)))))

(deftest "band: PgDn through a table's tall records moves a page's worth on every press, not a row or two"
  (def cell |(string "Row " $ " cell with a good number of words in it"))
  (def src (string "Here is the markdown.\n\n```python\ndef stage(argument_number_one, argument_number_two, "
                   (string/repeat "argument_number_three, " 4) "):\n    return 1\n```\n\n"
                   "| Column One | Column Two | Column Three | Column Four | Column Five | Column Six |\n|---|---|---|---|---|---|\n"
                   (string/join (seq [r :range [1 4]] (string "| " (string/join (seq [c :range [1 7]] (cell (+ (* 10 r) c))) " | ") " |")) "\n")
                   "\n\nThe closing paragraph runs on long enough to wrap at a narrow width."))
  (each [width h] [[36 24] [36 18] [46 20] [36 30]]
    (def st (ig/make-state))
    (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                        "payload" {"content" "Reply with a code block and a table" "disposition" "started" "role" "user"}})
    (ig/ingest-message-fact st "assistant" src :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width width)))
    (def w (m/make-band-window :height (- h 10)))
    (put w :width width)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (defn run [] (let [p (last (m/band-window-pieces w))] (if (indexed? p) p [-1 0])))
    (m/band-window-goto-top w)
    (var guard 0)
    (while (and (not (m/band-window-at-bottom? w)) (< (++ guard) 40))
      (def [from rows] (run))
      (m/band-window-page w 1)
      (unless (m/band-window-at-bottom? w)
        (check (>= ((run) 0) (+ from (div rows 2)))
               (string/format "%dx%d: PgDn from row %d (%d rows shown) drew from row %d" width h from rows ((run) 0)))))))

(deftest "band: a scroll down at a short band's end shows the turn's summary it left out under a paragraph taller than it"
  (def done @{:kind :finish-divider})
  (def p (prompt-ref))
  (def rows [["" p] ["Write ten lines about owls" p] ["" p] ""
             ;(seq [i :range [1 15]] (string i ". Owls fact number " i))
             "" ["Worked for 4.8s · 7.4k tokens" done] ""])
  (defn shown [w] (map |(string/trim ($ 1)) (m/band-window-visible w)))
  (each [h move] [[8 |(do (m/band-window-scroll $ 1) (m/band-window-scroll $ 1))] [8 |(m/band-window-scroll $ 3)] [10 |(m/band-window-page $ 1)]]
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (check (= "14. Owls fact number 14" (last (shown w))) (string/format "%d rows end on the reply: %j" h (shown w)))
    (move w)
    (check (= "Worked for 4.8s · 7.4k tokens" (last (shown w)))
           (string/format "%d rows: a move down at the end shows the summary: %j" h (shown w)))
    (check (m/band-window-at-bottom? w) "the window is at its bottom there")
    (check (find |(= "14. Owls fact number 14" $) (shown w)) (string/format "the reply's last row still over it: %j" (shown w)))
    # Back up, the band ends on the reply again, as it does on its own.
    (m/band-window-scroll w -2)
    (check (= "14. Owls fact number 14" (last (shown w))) (string/format "%d rows: up again ends on the reply: %j" h (shown w)))
    (m/band-window-goto-bottom w)
    (check (= "14. Owls fact number 14" (last (shown w))) "the follow ends on the reply")))

(deftest "band: at the bottom, a window opening on an earlier reply with its prompt out of sight and no pin counts the lines above"
  (def p1 (prompt-ref)) (def p2 (prompt-ref)) (def p3 (prompt-ref))
  (def done @{:kind :finish-divider})
  (def rows [["" p1] ["Count from 1 to 40" p1] ["" p1] "" "1,2,...,30," "31,...,40" "" ["Worked for 1.1s" done] ""
             ["" p2] ["Run sleep 4 then say done" p2] ["" p2] "" "Waited 4s" "" ["" p3] ["also add the word banana" p3] ["" p3] ""
             "done banana" "" ["Worked for 5.3s" done] "" ""])
  (each h [11 19 20]
    (def w (band-of h rows))
    (m/band-window-goto-bottom w)
    (def vis (map |(get $ 1) (m/band-window-visible w)))
    (check (or (string/find "lines above" (first vis)) (find |(= $ (first vis)) ["Count from 1 to 40" "Run sleep 4 then say done"]))
           (string/format "%d rows: the reply opens under its prompt or a count of the lines above: %j" h vis))
    (check (= "Worked for 5.3s" (find |(string/has-prefix? "Worked" $) (reverse vis)))
           (string/format "%d rows: still ends on the turn's summary: %j" h vis))))

(deftest "band: a cut reply takes the header's blanks, so a window a row taller never hides its first line"
  (def reply (string "/rename is a client command, and I can't run it from here, so nothing was renamed. To rename the session, "
                     "send the command again on its own line, in UTF-8, so the title arrives intact. If you meant something else, "
                     "tell me what you'd like me to do with the text."))
  (defn screen [w h]
    (def model (m/make-model :session-id "s-pads"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (defn turn [tid prompt answer]
      (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" prompt}] "disposition" "started" "role" "user"} "metadata" {"turn_id" tid "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" answer}} "metadata" {"turn_id" tid "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" tid "occurred_at" at}}))
    (turn "t1" "Write a report" (string/join (seq [i :range [0 6]] (string "Para " i " of the report, long enough to wrap at narrow widths.")) "\n\n"))
    (turn "t2" "/rename the session" reply)
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  # A window a row taller than one that shows the reply whole never cuts its first line.
  (each [w h] [[60 11] [60 12] [60 13] [70 11] [70 12]]
    (def rows (screen w h))
    (check (find |(string/has-prefix? "/rename is a client command" $) rows) (string/format "%dx%d shows the reply's first line: %q" w h rows))
    (check (find |(string/has-suffix? "the text." $) rows) (string/format "%dx%d shows the reply's last line: %q" w h rows))))

(deftest "band: a draft and a note that squeeze the band leave the newest reply its first line, or a count of the lines above it"
  (defn screen [w h upto]
    (def model (m/make-model :session-id "s-squeezed"))
    (frame/update model (msg/window-size w h))
    (def meta {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:00Z"})
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "Count, comma separated, no other text"}] "disposition" "started" "role" "user"} "metadata" meta})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" (string/join (map string (range 1 (inc upto))) ",")}} "metadata" meta})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" meta})
    (put model :session-title "A very long session name that keeps going well past the sixty")
    # After /undo: the prompt back in the composer, the note under it.
    (editor/insert (model :editor) "Run sleep 4 then say done\nalso say the word banana")
    (composer/show-status model "Rewound · /redo brings the turn back" :held true :wrap true)
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  # A reply the header's blank rows make room for shows whole.
  (each [w h] [[40 15] [40 16] [40 17] [60 14] [60 15] [60 16]]
    (def rows (screen w h 40))
    (check (find |(string/has-prefix? "1,2,3," $) rows) (string/format "%dx%d shows the reply's first line: %q" w h rows))
    (check (find |(string/find "39,40" $) rows) (string/format "%dx%d shows the reply's last line: %q" w h rows))
    (check (find |(string/has-prefix? "A very long session" $) rows) (string/format "%dx%d keeps the header: %q" w h rows)))
  # A longer one says it goes on above, and a taller window shows no less of it.
  (each [w h] [[40 16] [40 17] [40 18] [60 15] [60 16]]
    (def rows (screen w h 140))
    (def at (find-index |(or (string/find "lines above" $) (string/find "line above" $)) rows))
    (def end (find-index |(string/has-suffix? "139,140" $) rows))
    (check at (string/format "%dx%d counts the lines above the reply's end: %q" w h rows))
    (check (and at end (>= (- end at) 4)) (string/format "%dx%d shows four rows of it or more under the count: %q" w h rows))))

(deftest "a reply's slash commands and units are no file links; its paths still are"
  (defn links [text]
    (map |(tuple (string/slice text ($ :start) ($ :end)) ($ :link))
         (filter |($ :link) (md/inline-spans text 0))))
  (each text ["see /help for commands" "/rename is a client command" "Input $/M" "run `/help` first" "(/clear)" "/think: how hard"]
    (check (deep= @[] (links text)) (string/format "%q links nothing: %q" text (links text))))
  (check (deep= @[["/tmp/nodecode-demo/notes.txt" "file:///tmp/nodecode-demo/notes.txt"]]
                (links "Visit /tmp/nodecode-demo/notes.txt and see /help for commands."))
         (string/format "%q" (links "Visit /tmp/nodecode-demo/notes.txt and see /help for commands.")))
  (each path ["/notes.txt" "/tmp/" "/tmp/x" "~/x" "./x"]
    (check (= 1 (length (links (string "see " path " now")))) (string path " in prose"))
    (check (= path (string/join (map first (links (string "see `" path "` now"))))) (string path " in code"))))

(deftest "band: a footed window lends its header's blanks to a cut reply, so it never shows less of it than a 13-row one"
  (def six (string "/rename is a client command, and I can't run it from here, so nothing was renamed. To rename the session, "
                   "send the command again on its own line, in UTF-8, so the title arrives intact. If you meant something else, "
                   "tell me what you'd like me to do with the text."))
  (def long (string/join (seq [i :range [0 40]] (string "word" i " and more")) " "))
  (defn shown [w h reply]
    (def model (m/make-model :session-id "s-pads-footed"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (defn turn [tid prompt answer]
      (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" prompt}] "disposition" "started" "role" "user"} "metadata" {"turn_id" tid "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" answer}} "metadata" {"turn_id" tid "occurred_at" at}})
      (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" tid "occurred_at" at}}))
    (turn "t1" "Write a report" (string/join (seq [i :range [0 6]] (string "Para " i " of the report, long enough to wrap at narrow widths.")) "\n\n"))
    (turn "t2" "The ask" reply)
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (def rows (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
    [rows (model :band-lent)])
  (each h (range 13 21)
    (def [rows] (shown 60 h six))
    (check (find |(string/has-prefix? "/rename is a client command" $) rows) (string/format "60x%d shows the reply's first line: %q" h rows))
    (check (find |(string/has-suffix? "with the text." $) rows) (string/format "60x%d shows the reply's last line: %q" h rows)))
  # A reply no blank would show whole: as many of its rows as at 13, one of
  # them the count of the lines above where the band has no pin to head it.
  (each h (range 13 18)
    (def [rows] (shown 70 h long))
    (check (<= 6 (count |(or (string/find " and more" $) (string/find "↑ " $)) rows)) (string/format "70x%d: the long reply's rows: %q" h rows)))
  # Tall, the header keeps its blanks over a reply they would not show whole, and over one that shows.
  (each [w h reply] [[70 20 long] [60 24 six] [60 40 "Fine, done."]]
    (check (nil? ((shown w h reply) 1)) (string/format "%dx%d: the header stands on its own row" w h))))

(deftest "band: from 7 to 13 rows, a window a row taller never shows fewer rows of a cut reply, the header's blanks going to it"
  (def paras (string/join (seq [i :range [0 8]] (string "Point " i " of it.")) "\n\n"))
  (defn shown [w h reply]
    (def model (m/make-model :session-id "s-monotone"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (defn ev [type payload] (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" at}}))
    (ev "turn.input_committed" {"content" [{"type" "text" "text" "The ask"}] "disposition" "started" "role" "user"})
    (ev "turn.assistant_message_completed" {"message" {"content" reply}})
    (ev "turn.completed" {"rounds" 1})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (def question (string paras "\n\nI'm still waiting on your answer: do you prefer red or blue?"))
  (each h [8 9 10 11 12 13]
    (def rows (shown 40 h question))
    (check (index-of "I'm still waiting on your" rows) (string/format "40x%d shows the question from its first line: %q" h rows)))
  (each reply [question
               (string paras "\n\nIt has bold text, struck text, a named link and an end.\n\n[seq 734]")
               (string paras "\n\nIt has bold text, struck text, a named link and an end.\n[seq 734]")]
    (def words (string/replace-all "\n" " " reply))
    (each w [30 40 60]
      (var was 0)
      (each h (range 7 14)
        (def rows (shown w h reply))
        (def now (count |(and (not (empty? $)) (string/find $ words)) rows))
        (check (>= now was) (string/format "%dx%d shows %d rows of the reply, a row shorter %d: %q" w h now was rows))
        (set was now)))))

(deftest "a reply's autolink hides its angle brackets, like its other marks; other <...> text stays"
  (defn shown [text]
    (def spans (md/inline-spans text 0))
    (var out "") (var at 0)
    (each s spans
      (set out (string out (string/slice text at (s :start)) (if (s :hidden) "" (string/slice text (s :start) (s :end)))))
      (set at (s :end)))
    [(string out (string/slice text at)) (filter truthy? (map |($ :link) spans))])
  (check (deep= ["see https://example.com/a_b_c." @["https://example.com/a_b_c"]] (shown "see <https://example.com/a_b_c>."))
         (string/format "%q" (shown "see <https://example.com/a_b_c>.")))
  (check (= "write to me@example.com or mailto:me@example.com" ((shown "write to <me@example.com> or <mailto:me@example.com>") 0)) "mail addresses too")
  (each text ["<b>html</b>" "a < b > c" "<https://two words>" "<div>" "<@U123>"]
    (check (= text ((shown text) 0)) (string/format "%q stays as written: %q" text (shown text))))
  (def [_ plains] (lay/llines-rows (md/markdown-llines "see <https://example.com/auto>." 60) 60))
  (check (find |(string/find "see https://example.com/auto." $) plains) (string/format "%q" plains)))

(deftest "band: with no prompt on screen, the count of the lines above is of the whole transcript's at every height"
  (def events @[])
  (defn shown [w h]
    (def model (m/make-model :session-id "s-count"))
    (frame/update model (msg/window-size w h))
    (each [id type payload] events
      (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" id "occurred_at" "2026-12-20T04:38:00Z"}}))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (defn ask [id text how] [id "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" how "role" "user"}])
  (defn say [id text] [id "turn.assistant_message_completed" {"message" {"content" text}}])
  (defn done [id] [id "turn.completed" {"rounds" 1}])
  (array/concat events [(ask "t1" "Write a report" "started") (say "t1" "Para one.\n\nPara two.\n\nPara three.") (done "t1")
                        (ask "t2" "The ask" "started") (say "t2" (string/join (seq [i :range [0 60]] (string "words" i " here")) " ")) (done "t2")])
  (each w [60 70 90]
    (each h (range 12 18)
      (def rows (shown w h))
      (def said (scan-number (get (peg/match ~(* "↑ " (<- :d+)) (or (find |(string/has-prefix? "↑ " $) rows) "")) 0 "-1")))
      (check (or (index-of "Para three." rows) (find |(string/has-prefix? "The ask" $) rows) (> said 10))
             (string/format "%dx%d counts the older turn's lines too: %q" w h rows)))))

(deftest "band: a window opening on a prompt added while its turn ran counts the lines above it, that turn's own prompt among them"
  (def events @[])
  (defn shown [w h]
    (def model (m/make-model :session-id "s-count"))
    (frame/update model (msg/window-size w h))
    (each [id type payload] events
      (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" id "occurred_at" "2026-12-20T04:38:00Z"}}))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (defn ask [id text how] [id "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" how "role" "user"}])
  (defn say [id text] [id "turn.assistant_message_completed" {"message" {"content" text}}])
  (defn done [id] [id "turn.completed" {"rounds" 1}])
  (array/concat events [(ask "t1" "Write a report" "started") (say "t1" "Para one.\n\nPara two.") (done "t1")
                        (ask "t2" "Run sleep 6 then say done" "started") (say "t2" "Sleeping first.") (ask "t2" "also say banana" "steered")
                        (say "t2" "done\n\nbanana") (done "t2")
                        (ask "t3" "say hi" "started") (say "t3" "hi") (done "t3")])
  (var seen 0)
  (each h (range 22 34)
    (def rows (shown 80 h))
    (def at (find-index |(string/has-prefix? "also say banana" $) rows))
    (when (and at (not (find |(string/has-prefix? "Run sleep 6" $) rows)))
      (++ seen)
      (check (string/has-prefix? "↑ " (or (find |(not= "" $) (reverse (array/slice rows 0 at))) ""))
             (string/format "80x%d: the added prompt stands under the count: %q" h rows))
      (check (find |(string/has-prefix? "Worked" $) (array/slice rows at)) (string/format "80x%d still ends on the summary: %q" h rows))
      (check (find |(string/has-prefix? "say hi" $) (array/slice rows at)) (string/format "80x%d keeps the turn after: %q" h rows))))
  (check (>= seen 4) (string seen " heights open on the added prompt")))

(deftest "band: queued prompts never push the live bar off a short window: one row each, or the newest with `+N more'"
  (defn screen [w h queued]
    (def model (m/make-model :session-id "s-queued"))
    (frame/update model (msg/window-size w h))
    (defn ev [type payload] (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:00Z"}}))
    (ev "turn.input_committed" {"content" [{"type" "text" "text" "Write a report"}] "disposition" "started" "role" "user"})
    (ev "turn.assistant_message_completed" {"message" {"content" (string/join (seq [i :range [0 9]] (string "Para " i " of it.")) "\n\n")}})
    (each text queued (array/push ((model :state) :tail-rows) (ig/make-row {:kind :pending-input :text text})))
    (put model :turn-in-flight "t1")
    (put model :turn-started-at (os/clock :monotonic))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (def long "and mention that this is a long queued prompt with many words in it")
  (each queued [[long] [long "a second one that is also quite long to read" "third"]]
    (each [w h] [[20 6] [30 7] [30 8] [30 9] [30 10] [30 14] [40 8] [40 12] [60 10] [80 24]]
      (def rows (screen w h queued))
      (check (find |(string/find "waiting on" $) rows) (string/format "%dx%d with %d queued shows the live bar: %q" w h (length queued) rows))
      (when (> h 6)
        (check (find |(string/find "⌎ queued: " $) rows) (string/format "%dx%d with %d queued shows one: %q" w h (length queued) rows)))))
  (each h [7 10]
    (def rows (screen 30 h [long]))
    (check (index-of "⌎ queued: and mention…" rows) (string/format "30x%d: one row, cut with an …: %q" h rows)))
  (def rows (screen 40 8 [long "a second one" "third"]))
  (check (index-of "⌎ queued: third +2 more" rows) (string/format "40x8: the newest, the others counted: %q" rows))
  # Where they fit, they show whole.
  (def rows (screen 80 24 [long]))
  (check (index-of "in it" rows) (string/format "80x24 wraps it: %q" rows)))

(deftest "band: a first prompt and its reply whole on screen have no count of the lines above, blank rows alone hidden"
  (def words "Please write a short greeting for the people who will come to the meeting next week and keep it to one friendly line")
  (defn screen [w h prompt]
    (def model (m/make-model :session-id "s-whole"))
    (frame/update model (msg/window-size w h))
    (def meta {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:00Z"})
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" prompt}] "disposition" "started" "role" "user"} "metadata" meta})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "Hi there."}} "metadata" meta})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" meta})
    (put model :session-title "Zed")
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (each [w h prompt opens] [[30 22 words "Please write a short"] [30 23 words "Please write a short"]
                            [30 24 words "Please write a short"] [30 25 words "Please write a short"]
                            [30 28 (string/repeat "some words here " 14) "some words here some"]
                            [30 33 (string/repeat "some words here " 14) "some words here some"]]
    (def rows (screen w h prompt))
    (check (index-of opens rows) (string/format "%dx%d shows the prompt's first line: %q" w h rows))
    (check (index-of "Hi there." rows) (string/format "%dx%d shows the reply: %q" w h rows))
    (check (not (find |(string/find "↑ " $) rows)) (string/format "%dx%d counts no lines above: %q" w h rows)))
  # At 14 rows, where the footer comes, the header's blanks keep the prompt.
  (each w [30 40 60 80 100]
    (each h [12 13 14 15 16]
      (def rows (screen w h words))
      (check (find |(string/has-prefix? "Please write a short" $) rows) (string/format "%dx%d shows the prompt's first words: %q" w h rows))
      (check (find |(string/has-prefix? "Hi there." $) rows) (string/format "%dx%d shows the reply under it: %q" w h rows))
      (check (find |(string/has-prefix? "Worked" $) rows) (string/format "%dx%d ends on the summary: %q" w h rows))
      (check (index-of "Zed" rows) (string/format "%dx%d keeps the header: %q" w h rows))
      (check (not (find |(string/find "↑ " $) rows)) (string/format "%dx%d counts no lines above: %q" w h rows)))))

(deftest "band: PgUp through a long table or one long line costs no more than a moment, however many rows are above"
  (defn band [reply]
    (def st (ig/make-state))
    (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                        "payload" {"content" "show it" "disposition" "started" "role" "user"}})
    (ig/ingest-message-fact st "assistant" reply :turn-id "t1")
    (def [lines plains refs _ facts] (lay/transcript-line-table (lay/project-state st :width 86)))
    (def w (m/make-band-window :height 26))
    (put w :width 86)
    (m/band-window-set-lines w lines plains refs nil nil nil facts)
    (m/band-window-goto-bottom w)
    w)
  (each [name reply] [["a 400-row table" (string "| Key | Value |\n|---|---|\n" (string/join (seq [i :range [0 400]] (string "| key" i " | value " i " |")) "\n"))]
                      ["an 18 KB line" (string "```json\n{" (string/join (seq [i :range [0 600]] (string "\"key" i "\":{\"a\":" i ",\"b\":\"text\"}")) ",") "}\n```")]]
    (def w (band reply))
    (def from (m/band-window-offset w))
    (def started (os/clock :cputime))
    (repeat 6 (m/band-window-page w -1))
    (def took (- (os/clock :cputime) started))
    (check (< took 1) (string/format "%s: six pages in %.2fs of processor time" name took))
    (check (<= 120 (- from (m/band-window-offset w)) 160) (string/format "%s: each moved a page: %d rows" name (- from (m/band-window-offset w))))))

(deftest "band: its last offset follows a change of height and of content"
  (def w (band-of 5 (seq [i :range [0 30]] (string "a" i))))
  (check (= 25 (m/band-window-max-offset w)))
  (put w :height 12)
  (check (= 18 (m/band-window-max-offset w)) "a taller band's")
  (def more (seq [i :range [0 40]] (string "a" i)))
  (m/band-window-set-lines w more more (map (fn [_] @{:kind :text :role "assistant"}) more))
  (check (= 28 (m/band-window-max-offset w)) "more rows'"))

(deftest "band: a 7 or 8 row window shows a running reply's newest row, and a stopped one's rows, not the count of the lines above"
  (defn screen [w h text running]
    (def model (m/make-model :session-id "s-short"))
    (frame/update model (msg/window-size w h))
    (defn event [type payload at]
      (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" at}}))
    (event "turn.input_committed" {"content" "Say what changed in the tests" "disposition" "started" "role" "user"} "2026-12-20T04:38:00Z")
    (event "turn.started" {"model" "m1" "provider" "mock"} "2026-12-20T04:38:00Z")
    (ig/apply-delta (model :state) {"type" "text" "text" text} "t1")
    (if running
      (merge-into model {:turn-in-flight "t1" :turn-started-at (os/clock :monotonic) :turn-activity ["streaming" :text (os/clock :monotonic)]})
      (event "turn.cancelled" {} "2026-12-20T04:38:04Z"))
    (put model :transcript-dirty true)
    (frame/render-state model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (def words (string/split " " "I added a test for it and ran the whole suite again. Nothing else in the repository changed, so that is all of it."))
  (each [w h] [[30 7] [30 8] [40 8]]
    (for n 1 (inc (length words))
      (def text (string/join (array/slice words 0 n) " "))
      (def rows (screen w h text true))
      # The row over the live bar is the reply's last.
      (def bar (find-index |(string/find "streaming" $) rows))
      (def newest (get rows (dec (or bar 0)) ""))
      (check (and bar (not (empty? newest)) (string/has-suffix? newest text)) (string/format "%dx%d after %d words: %q" w h n rows))))
  # A code block's last line, not its bare edge under it.
  (check (index-of "▌ y = 2" (screen 30 7 "So:\n\n```py\nx = 1\ny = 2\n```" true)) "a code block's newest line")
  (each [w h] [[30 7] [30 8] [40 8]]
    (def rows (screen w h "I added a test for it and ran it again." false))
    (def at (find-index |(string/has-prefix? "I added a test" $) rows))
    (check (and at (string/has-suffix? "again." (get rows (inc at) ""))) (string/format "stopped at %dx%d: both rows: %q" w h rows))
    (check (not (find |(string/find "↑" $) rows)) (string/format "stopped at %dx%d: nothing counted: %q" w h rows)))
  # A row more than the reply needs is the Stopped line's.
  (def rows (screen 30 8 "I added a test for it and ran it again." false))
  (check (find |(string/has-prefix? "Stopped after" $) rows) (string/format "the Stopped line where it fits: %q" rows)))

(deftest "band: what a provider said of a retry never pushes the live bar off a short window"
  (defn screen [w h reason]
    (def model (m/make-model :session-id "s-retry"))
    (frame/update model (msg/window-size w h))
    (defn ev [type payload] (ig/apply-event (model :state) {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-12-20T04:38:00Z"}}))
    (ev "turn.input_committed" {"content" [{"type" "text" "text" "Write a report"}] "disposition" "started" "role" "user"})
    (ig/ingest-stream-reset (model :state) :turn-id "t1"
                            :retry (ig/retry-status {"attempt" 2 "limit" 4 "delay_seconds" 9 "provider" "mock" "status" 502 "reason" reason}))
    (put model :turn-in-flight "t1")
    (put model :turn-started-at (os/clock :monotonic))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/compose-frame model)
    (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame model)))
  (def long (string "upstream " (string/repeat "overloaded and still busy " 12)))
  (each reason [long "the connection closed before the reply was finished"]
    (each w [20 24 30 40 60 100]
      (each h [6 7 8 30]
        (def rows (screen w h reason))
        (def bar (find-index |(string/find "retry 2" $) rows))
        (check bar (string/format "%dx%d shows the retry's row: %q" w h rows))
        (when (= h 30)
          (check (string/has-prefix? (string/slice reason 0 3) (get rows (inc (or bar 0)) "")) (string/format "%dx%d says why under it: %q" w h rows))))))
  (def rows (screen 60 30 long))
  (def at (find-index |(string/has-prefix? "upstream" $) rows))
  (check (string/has-suffix? "…" (rows (+ 2 at))) (string/format "three rows, the last cut with an …: %q" rows))
  (check (empty? (rows (+ 3 at))) (string/format "and no fourth: %q" rows)))

(deftest "list items and quotes nested deep keep half a narrow window for their words, and are copied as written"
  (defn nested [n step mark tail] (string/join (seq [i :range [0 n]] (string (string/repeat step i) mark (string/from-bytes (+ 97 i)) " has words" tail)) "\n"))
  (def bullets (nested 7 "  " "- " ""))
  (def under "\n\n              more words on")
  (defn view [w h src &opt thought]
    (def model (m/make-model :session-id "s-nested"))
    (def row (ig/make-row {:kind (if thought :reasoning :text) :role "assistant" :text src :hydrated true}))
    (array/push (get-in model [:state :tail-rows]) row)
    (when thought (lay/toggle-fold (model :folds) row))
    (frame/update model (msg/window-size w h))
    (frame/render-state model)
    model)
  (each [name items src]
    [["bullets" 7 bullets]
     ["numbers" 5 (nested 5 "   " "1. " "")]
     ["tasks" 7 (nested 7 "  " "- [ ] " "")]
     ["a paragraph of the seventh" 8 (string bullets under)]
     ["a quoted list" 8 (string "> " (string/replace-all "\n" "\n> " (string bullets under)))]
     ["quotes" 7 (string/join (seq [i :range [1 8]] (string (string/repeat "> " i) "q" i " has words\n" (string/repeat "> " i))) "\n")]]
    (each w [20 24 30 40 60 100]
      (each h [6 7 8 30]
        (def rows (map |(string/trim (string/replace-all "▐" "" (lay/plain-frame-row $))) (frame/compose-frame (view w h src))))
        (check (not (index-of "…" rows)) (string/format "%s, %dx%d: no row of a lone …: %q" name w h rows)))
      (def model (view w 80 src))
      (def lines (seq [l :range [0 (get-in model [:band :count])]] (string/trimr (select/line-text model l))))
      (check (= items (length (filter |(string/find "words" $) lines)))
             (string/format "%s, %d columns: every `words' whole: %q" name w lines))
      (check (all |(<= (theme/text-display-width $) w) lines) (string/format "%s, %d columns: no row past the window" name w))
      # A quote's bars are left behind by a copy, one level or more.
      (unless (string/has-prefix? ">" src)
        (def shown (filter |(not (empty? (string/trim (lines $)))) (range (length lines))))
        (put model :mark nil)
        (frame/update model (msg/key "y" :mod msg/mod-ctrl))
        (put-in model [:select :cursor] [(first shown) 0])
        (each k ["V" "G" "y"] (frame/update model (msg/key k :text k)))
        (check (= src (model :selection-text)) (string/format "%s, %d columns, copied: %q" name w (model :selection-text))))))
  (def thought (view 20 80 bullets true))
  (def lines (seq [l :range [0 (get-in thought [:band :count])]] (select/line-text thought l)))
  (check (= 7 (length (filter |(string/find "words" $) lines))) (string/format "a thought's list too: %q" lines)))

(finish)
