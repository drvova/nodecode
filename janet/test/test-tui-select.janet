# test-tui-select.janet -- the transcript's hit-testing: the pinned prompt
# band (spans, header, pieces, the omission marker, the row index), the
# pointer's mark on transcript points (word spans, the copy's text, a
# wrapped line put back together), the drag's edge scroll and the keyboard
# selection's motions.  Ports upstream test/tui/band-test.lisp,
# select-mode-test.lisp and the selection cases of scroll-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/tui/theme)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/select)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/tui/transcript/ingest :as ig)
(import /nodecode/tui/timestamps :as ts)
(import /nodecode/tui/frame)
(import /nodecode/term/message :as msg)

(theme/set-color-profile! :none)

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
  (check (= "" ((vis 1) 1)) "a spacer under it")
  (check (= 0 (m/band-window-row-index w 0)) "row 0 answers the prompt's line")
  (check (nil? (m/band-window-row-index w 1)) "the spacer answers no line")
  (check (= "answer 7" ((m/band-window-row w (m/band-window-row-index w 2)) 1)) "the content resumes at the offset past the pin")
  (m/band-window-goto-top w)
  (check (deep= @["ask" "" "answer 0" "answer 1" "answer 2" "answer 3"] (map |($ 1) (m/band-window-visible w)))
         "at the top the pin reads as the inline rows"))

(deftest "band: a long prompt pins truncated, an omission marker between"
  (def p (prompt-ref))
  (def body [["" p] ;(seq [i :range [0 10]] [(string "line " i) p]) ["" p]])
  (def w (band-of 8 [;body "" ;(seq [i :range [0 30]] (string "a" i))]))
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

(deftest "select: the copy's text trims the shared indent and rejoins a wrap"
  (check (= "alpha\n  beta" (select/selection-rows-text [["  alpha" true nil] ["    beta" true nil]])) "the shared indent goes")
  (check (= "one two three" (select/selection-rows-text [["one two" true nil] ["three" true " "]])) "a wrapped line comes back whole")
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

(deftest "select: a wrapped row's continuation joins in the copy"
  (def a "alpha beta") (def b "gamma")
  (put lay/plain-row-continues b " ")
  (def model (model-of (band-of 4 [a b])))
  (put model :mark @{:anchor [0 0] :point [1 4]})
  (check (= "alpha beta gamma" (select/mark-text model)))
  (check (deep= [0 1] (select/select-logical-line model 1)) "the wrap is one logical line")
  (put lay/plain-row-continues b nil))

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
  (check (= " o " ((first (select/select-key-segs @{:anchor [0 0]})) :text))))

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

(finish)
