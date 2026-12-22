# test-tui-tree.janet -- /tree, the checkpoints picker: the metro (the turns
# in the order they ran on one rail per line, the fork joining a branch to
# the turn it left, the head's mark, a failed turn's), the turn fold (Right
# opens a turn's calls, Left folds them, a call's Left folds its turn), the
# files chrome fetched staged for the highlighted row, and the confirm stage
# over a prompt row, the highlighted move drawn as a sentence -- over a
# stubbed gateway.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream src/tui/commands/tree.lisp (no upstream test file
# carries the picker; test/session/checkpoint-test.lisp covers the listing,
# which test-checkpoint.janet ports).

(use /test/harness)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/commands)
(import /nodecode/tui/tree)
(import /nodecode/tui/slash)
(import /nodecode/tui/mouse)
(import /nodecode/ui/text :as uitext)
(import /nodecode/tui/format)
(import /nodecode/tui/editor)
(import /nodecode/tui/paint)
(import /nodecode/tui/transcript/ingest :as ig)

(def home (scratch-home "tui-tree"))
(os/setenv "HOME" home)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)
(set dialog/picker-highlight-rest 0)

# A session past its landing: /tree on a session with no prompt answers in
# a line, with no dialog.
(defn frame-model [&opt w h]
  (def model (m/make-model :session-id "s-tree"))
  (frame/update model (msg/window-size (or w 120) (or h 40)))
  (ig/ingest-system-notice (model :state) "earlier turns" :retention :live-only)
  model)
# A head move's words at MODEL's window (navigated-text gives a function of it).
(defn navigated-said [model & args] ((commands/navigated-text model ;args) model))
(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn labels [d] (map |($ :label) (dialog/picker-visible-rows d)))
(defn texts [cells] (map first cells))
# The listing's turns ran on another day than the test's: a day's heading
# stands over them, which the cursor passes.
(defn turn-rows [d] (filter |(not ($ :heading)) (dialog/picker-visible-rows d)))

# The listing as tree order hands it: turn 1, its call, the branch off it
# (a later child, its own line right under its parent), then turn 2, the head.
(def listing
  @[@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" false
      "turn_number" 1 "prompt" "first ask\nsecond line" "parent_turn_id" :null "depth" 0 "lanes" @[true] "fork" false
      "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.000Z" "ending" "completed"
      "checkpoint_id" "cp1"}
    @{"kind" "tool_result" "turn_id" "t1" "log_position" 2 "on_head_chain" true "tool_name" "bash"
      "tool_command" "ls -la" "tool_call_id" "c1" "depth" 0 "lanes" @[] "fork" false
      "started_at" "2026-08-03T12:00:01.000Z" "ended_at" "2026-08-03T12:00:02.500Z"}
    @{"kind" "user_message" "turn_id" "t3" "log_position" 4 "on_head_chain" false "is_head" false
      "turn_number" 2 "prompt" "branch ask" "parent_turn_id" "t1" "depth" 1 "lanes" @[false] "fork" true
      "started_at" "2026-08-03T12:01:00.000Z" "ended_at" "2026-08-03T12:01:01.000Z" "ending" "failed"}
    @{"kind" "user_message" "turn_id" "t2" "log_position" 3 "on_head_chain" true "is_head" true
      "turn_number" 2 "prompt" "second ask" "parent_turn_id" "t1" "depth" 0 "lanes" @[] "fork" false
      "started_at" "2026-08-03T12:00:30.000Z" "ended_at" "2026-08-03T12:00:40.000Z" "ending" "completed"
      "checkpoint_id" "cp2"}])

(defn stub-gateway
  "Answer the tree's GETs from ROUTES (path -> [status body]); every path
  asked kept, and every navigate command sent."
  [routes]
  (def asked @{:paths @[] :navigates @[]})
  (set tree/http-get (fn [model path then]
                       (array/push (asked :paths) path)
                       (then model (or (routes path) [404 @{"error" @{"message" "no route"}}]))))
  (set tree/navigate (fn [model cmd] (array/push (asked :navigates) cmd)))
  asked)

(def base "/api/gateway/sessions/s-tree/checkpoints")

# ------------------------------------------------------------ the pieces

(deftest "tree: the files chrome's words"
  (check (= "1 file change" (tree/checkpoint-file-change-label 1)))
  (check (= "3 file changes" (tree/checkpoint-file-change-label 3)))
  (check (= "a, b, c, +2 more" (tree/checkpoint-file-list-label @["a" "b" "c" "d" "e"])))
  (check (= "a, b" (tree/checkpoint-file-list-label @["a" "b"])))
  (check (= "  ·  2 file changes" (tree/checkpoint-files-suffix 2)) "bare until the paths land")
  (check (= "  ·  2 file changes: a, b" (tree/checkpoint-files-suffix 2 @["a" "b"])))
  (check (= "  ·  2 file changes" (tree/checkpoint-files-suffix 2 @[])) "empty paths keep the bare count"))

(deftest "tree: the lane glyphs and the excerpt"
  (check (= "├ " (tree/tree-lane-prefix true [true])) "a fork with more below")
  (check (= "╰ " (tree/tree-lane-prefix true [false])) "the last fork")
  (check (= "│ " (tree/tree-lane-prefix false [true])) "down an open lane")
  (check (= "│   ├ " (tree/tree-lane-prefix true [true false true])) "outer lanes, then the fork")
  (check (= "first ask" (tree/checkpoint-row-excerpt "first ask\nmore")) "the first line")
  (check (= (string (string/repeat "x" 48) "…") (tree/checkpoint-row-excerpt (string/repeat "x" 60))) "cut at 48, the cut marked")
  (check (= (string (string/repeat "é" 48) "…") (tree/checkpoint-row-excerpt (string/repeat "é" 60))) "48 characters, not bytes")
  (check (= (string/repeat "x" 48) (tree/checkpoint-row-excerpt (string/repeat "x" 48))) "a line that fits is not marked")
  (check (= "" (tree/checkpoint-row-excerpt :null)) "nothing for a non-string"))

(deftest "tree: a row's slots -- the label, the descriptor, the value"
  (def r (tree/checkpoint-picker-row (listing 2)))
  (check (= "╰ ◇ branch ask" (r :label)) "the lanes, the off-chain glyph, the ask")
  (check (= "turn 2 · branch" (r :detail)))
  (check (= "t3" (get-in r [:value :turn-id])))
  (check (nil? (get-in r [:value :file-change-count])) "no count carried: unknown")
  (def head (tree/checkpoint-picker-row (listing 3) :children 2 :open false))
  (check (= "▸ ● second ask" (head :label)) "the fold's caret, the head's glyph")
  (check (= "turn 2 · head · 2 calls" (head :detail)) "the calls the fold holds back")
  (check (= "turn 2 · head" (get-in head [:value :detail])) "the descriptor stays clean")
  (def call (tree/checkpoint-picker-row (listing 1) :child true))
  (check (= "    · ls -la" (call :label)) "a call reads by its command")
  (def recap (tree/checkpoint-picker-row @{"kind" "user_message" "turn_id" "r" "origin" "reflection" "on_head_chain" true}))
  (check (= "recap" (recap :detail)) "a turn no one asked says what it is")
  (def files (tree/checkpoint-picker-row @{"kind" "user_message" "turn_id" "f" "file_change_count" 3}))
  (check (= "  ·  3 file changes" (files :suffix)) "a carried count renders at once"))

# ------------------------------------------------------------ the metro

(deftest "tree: the metro lays the turns out by run order on one rail per line"
  (def state (tree/tree-fold-index listing))
  (check (deep= @["t1" "t2" "t3"] (map |($ :id) (state :nodes))) "the order they ran")
  (def layout (state :layout))
  (check (= 2 (layout :lanes)) "the head's line and the branch")
  (def [main branch] (layout :lines))
  (check (deep= @["t1" "t2"] (main :nodes)))
  (check (= 0 (main :lane)))
  (check (deep= @["t3"] (branch :nodes)))
  (check (= 1 (branch :lane)))
  (check (= 1 (main :end)) "the head's line ends on its last turn")
  (check (= 0 (branch :top)) "the branch's lane is drawn from the turn it left")
  (def [n1 n2 n3] (state :nodes))
  (check (deep= @["●" "─" "╮" " "] (texts (tree/metro-cells layout 0 n1 :head "t2"))) "the branch turns off the turn it left")
  (check (deep= @["◉" " " "│" " "] (texts (tree/metro-cells layout 1 n2 :head "t2"))) "the head's mark, the branch's lane beside it")
  (check (deep= @[" " " " "✕" " "] (texts (tree/metro-cells layout 2 n3 :head "t2"))) "the lane reaches a failed branch turn")
  (check (deep= @["│" " " "│" " "] (texts (tree/metro-cells layout 0 n1 :sub true))) "under a turn the rails run on")
  (check (= 1 (length (n1 :calls))) "the call filed under its turn")
  (check (= 5000 (n1 :span)))
  (def ctx (tree/tree-fold-context state))
  (check (string/has-prefix? " 3 turns · 2 up to HEAD · 1 branch · " ctx) (string "the graph's measure: the main line is no branch: " ctx))
  (check (string/find (tree/metro-clock (format/iso-8601-ms "2026-08-03T12:00:00.000Z")) ctx) "from the first turn's clock")
  (def at (format/iso-8601-ms "2026-08-03T18:10:00.000Z"))
  (check (= (format/format-clock-minute at) (tree/metro-clock at)) "the clock the transcript shows for the same turn"))


(deftest "tree: the context counts branches off the main line, and names the day of a span not today's"
  (def linear (tree/tree-fold-index (filter |(not= "t3" ($ "turn_id")) listing)))
  (def first-ms (format/iso-8601-ms "2026-08-03T12:00:00.000Z"))
  (def ctx (tree/tree-fold-context linear first-ms))
  (check (not (string/find "branch" ctx)) (string "a session on one line has no branch: " ctx))
  (check (not (string/find "Aug" ctx)) (string "a span today's alone gives clock times: " ctx))
  (def later (tree/tree-fold-context linear (+ first-ms (* 5 86400000))))
  (def [_ words] (format/local-date (math/floor (/ first-ms 1000))))
  (check (string/find (string " · " words ", " (tree/metro-clock first-ms)) later)
         (string "a span from another day names it as the transcript stamps it: " later)))
(deftest "tree: a span whose ends read the same clock time says it once"
  (def ms (format/iso-8601-ms "2026-08-03T12:00:00.000Z"))
  (def node @{:id "a" :start ms :span 2000})
  (def state @{:nodes @[node] :layout @{:lines @[@{:nodes @["a"]}]}})
  (def ctx (tree/tree-fold-context state ms))
  (check (= (string " 1 turn · " (tree/metro-clock ms)) ctx) (string "one clock time: " ctx))
  (def later (tree/tree-fold-context state (+ ms (* 5 86400000))))
  (def [_ words] (format/local-date (math/floor (/ ms 1000))))
  (check (= (string " 1 turn · " words ", " (tree/metro-clock ms)) later) (string "and its day, on another day: " later)))

(deftest "tree: a span over two days stamps each end as the transcript does"
  (def ms (format/iso-8601-ms "2026-08-03T12:00:00.000Z"))
  (def end (+ ms 86400000))
  (def state @{:nodes @[@{:id "a" :start ms :span 1000} @{:id "b" :start end :span 0}]
               :layout @{:lines @[@{:nodes @["a" "b"]}]}})
  (def ctx (tree/tree-fold-context state end))
  (def [_ from-words] (format/local-date (math/floor (/ ms 1000))))
  (def [_ to-words] (format/local-date (math/floor (/ end 1000))))
  (check (= (string " 2 turns · " from-words ", " (tree/metro-clock ms) " → " to-words ", " (tree/metro-clock end)) ctx)
         (string "both days named, today's end too: " ctx)))

(deftest "tree: in a fork the header and the row say where it left its parent"
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "prompt" "say hi" "turn_number" 1
        "parent_turn_id" :null "inherited" true}
      @{"kind" "user_message" "turn_id" "b" "log_position" 2 "on_head_chain" true "prompt" "say banana" "turn_number" 2
        "parent_turn_id" "a" "inherited" true}
      @{"kind" "user_message" "turn_id" "c" "log_position" 3 "on_head_chain" true "prompt" "say kiwi" "turn_number" 3
        "parent_turn_id" "b" "is_head" true}])
  (def state (tree/tree-fold-index entries))
  (def ctx (tree/tree-fold-context state))
  (check (string/has-prefix? " 3 turns · forked after turn 2" ctx) (string "the header names the fork point: " ctx))
  (def rows (tree/tree-fold-rows state))
  (def text (fn [r] (string/join (map |($ :text) (first ((r :paint) false 120))))))
  (check (string/find "fork point" (text (rows 1))) (string "the last copied turn is tagged: " (text (rows 1))))
  (check (not (string/find "fork point" (text (rows 0)))) "an earlier copied turn is not")
  (check (not (string/find "fork point" (text (rows 2)))) "nor the fork's own")
  (check (not (string/find "forked" (tree/tree-fold-context (tree/tree-fold-index (map |(put (merge $) "inherited" nil) entries)))))
         "a session that is no fork says nothing of it"))

(deftest "tree: a recap is a note on its turn, and a recap at the head puts the head there"
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "prompt" "ask" "parent_turn_id" :null}
      @{"kind" "user_message" "turn_id" "r" "log_position" 2 "on_head_chain" true "is_head" true "origin" "reflection"
        "prompt" "recap" "parent_turn_id" "a"}])
  (def state (tree/tree-fold-index entries))
  (check (deep= @["a"] (map |($ :id) (state :nodes))) "no row of its own")
  (check (((state :nodes) 0) :head-p) "the head on the turn it is read under")
  (def rows (tree/tree-fold-rows state))
  (check (get-in rows [0 :value :head-p]) "the turn's row offers what the head's does"))

(deftest "tree: a backgrounded call's exit row is the same call, not another"
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "prompt" "ask" "parent_turn_id" :null}
      @{"kind" "tool_result" "turn_id" "a" "log_position" 2 "tool_call_id" "c1" "tool_name" "eval"
        "started_at" "2026-01-01T00:00:00.000Z" "ended_at" "2026-01-01T00:00:01.000Z"}
      @{"kind" "tool_result" "turn_id" "a" "log_position" 3 "tool_call_id" "c2" "tool_name" "eval"}
      @{"kind" "tool_result" "turn_id" "a" "log_position" 4 "tool_call_id" "c1" "tool_name" "eval"
        "started_at" "2026-01-01T00:00:04.000Z" "ended_at" "2026-01-01T00:00:05.000Z"}])
  (def state (tree/tree-fold-index entries))
  (def calls ((state :children) "a"))
  (check (= 2 (length calls)) "two calls, as the transcript counts them")
  (check (= "2026-01-01T00:00:00.000Z" ((first calls) "started_at")) "it started when it started")
  (check (= "2026-01-01T00:00:05.000Z" ((first calls) "ended_at")) "and ended at its exit"))

(deftest "tree: the move in a sentence"
  (def state (tree/tree-fold-index listing))
  (def by-id (state :by-id))
  (def head-value @{:turn-id "t2" :file-change-count 2})
  (check (= "Rewind to before turn 2, files kept: its ask returns to the composer; 1 turn leaves the head line (/redo brings it back)."
            (tree/tree-move-sentence (by-id "t2") {:move :rewind :restore-files false} head-value
                                     [(by-id "t2")] [])))
  (check (string/has-prefix? "Rewind to before turn 2, 2 files restored: " (tree/tree-move-sentence (by-id "t2") {:move :rewind :restore-files true} head-value [] [])))
  (check (string/has-prefix? "Rewind to before turn 2, its files restored: " (tree/tree-move-sentence (by-id "t2") {:move :rewind :restore-files true} @{:turn-id "t2"} [] [])))
  (check (= "Continue from turn 2: the head moves here; 1 turn (10.0s) stays as a branch."
            (tree/tree-move-sentence (by-id "t3") {:move :continue} @{:turn-id "t3"} [(by-id "t2")] [(by-id "t3")]))
         "no calls: the count is left out, not `0 calls'")
  (check (= "Continue from turn 2: the head moves here; 2 turns (1 call, 15.0s) stay as a branch."
            (tree/tree-move-sentence (by-id "t3") {:move :continue} @{:turn-id "t3"} [(by-id "t1") (by-id "t2")] [(by-id "t3")])))
  (check (= "Continue from turn 2: the head moves here; 1 turn stays as a branch."
            (tree/tree-move-sentence (by-id "t3") {:move :continue} @{:turn-id "t3"} [@{:calls @[] :span 0}] [(by-id "t3")]))
         "nothing to measure: no brackets")
  # The picked turn's parent is where the head stands: no turn leaves, nothing for /redo.
  (check (= "Rewind to before turn 2, files kept: its ask returns to the composer."
            (tree/tree-move-sentence (by-id "t3") {:move :rewind} @{:turn-id "t3"} [] [])))
  (def rows (tree/tree-move-rows state @{:turn-id "t3"} {:move :continue} 200))
  (check (= 2 (length rows)) "two rows, so every option draws as many")
  (check (string/find "1 turn (10.0s) stays as a branch" (string/join (map |($ :text) (rows 0)))) "read off the graph")
  (check (nil? (tree/tree-move-rows state @{:turn-id "nope"} {:move :continue} 80)) "a turn the graph does not hold"))

# ------------------------------------------------------------ the picker

(deftest "tree: /tree opens on the head, folded, painted as the metro"
  (def asked (stub-gateway @{base [200 @{"checkpoints" listing}]
                             (string base "/cp2/files") [200 @{"files" @["a.txt" "b.txt" "c.txt" "d.txt"]}]}))
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (check (= "Session tree" (d :title)))
  (check (deep= @["t1" "t2" "t3"] (map |(get-in $ [:value :turn-id]) (turn-rows d))) "a row per turn, folded")
  (check (= "t2" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])) "the selection opens on the head")
  (check (string/has-prefix? " 3 turns · 2 up to HEAD · 1 branch" (d :context)) "the graph's measure is the context")
  (def frame (string/join (frame/compose-frame model) "\n"))
  (check (string/find " HEAD " frame) "the head's tag")
  (check (string/find "◉" frame) "its mark")
  (check (string/find "1 call" frame) "a turn's calls, flush right")
  (check (string/find "failed" frame) "how a turn ended")
  # The files land staged, on the frame clock.
  (check (not (index-of (string base "/cp2/files") (asked :paths))) "never paid between the keystroke and the rows")
  (frame/update model (msg/tick))
  (check (index-of (string base "/cp2/files") (asked :paths)) "the tick delivers the highlight")
  (check (= "  ·  4 file changes: a.txt, b.txt, c.txt, +1 more" ((dialog/picker-highlighted-row d) :suffix)))
  (check (string/find "4 file changes: a.txt" (string/join (frame/compose-frame model) "\n")) "the selected row carries it")
  (def n (length (asked :paths)))
  (press model :up)
  (frame/update model (msg/tick))
  (check (= (inc n) (length (asked :paths))) "the row above has its own")
  (press model :down)
  (frame/update model (msg/tick))
  (check (= (inc n) (length (asked :paths))) "a loaded row never fetches again"))

(deftest "tree: a failed files read leaves the row bare and the next highlight retries"
  (def asked (stub-gateway @{base [200 @{"checkpoints" listing}]}))
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (frame/update model (msg/tick))
  (check (= "" ((dialog/picker-highlighted-row d) :suffix)) "bare")
  (press model :down) (press model :up)
  (frame/update model (msg/tick))
  (check (= 2 (count |(= $ (string base "/cp2/files")) (asked :paths))) "asked again"))

(deftest "tree: Right opens a turn's calls, Left folds them, a call's Left folds its turn"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (press model :up)
  (check (= "t1" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])))
  (check (= 3 (length (turn-rows d))))
  (press model :right)
  (check (= 4 (length (turn-rows d))) "the call hangs under its turn")
  (check (= "t1" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])) "the cursor stays on the turn")
  (check (string/find "▾ ○" (get-in (turn-rows d) [0 :label])) "drawn open")
  (check (string/find "ls -la" (string/join (frame/compose-frame model) "\n")) "the call painted under it")
  (press model :right)
  (check (= 4 (length (turn-rows d))) "Right on an open turn declines")
  (press model :down)
  (check (= "tool_result" (get-in (dialog/picker-highlighted-row d) [:value :kind])))
  (press model :left)
  (check (= 3 (length (turn-rows d))) "a call's Left folds its turn")
  (check (= "user_message" (get-in (dialog/picker-highlighted-row d) [:value :kind])) "parked on the turn")
  (check (= "t1" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])))
  (press model :left)
  (check (= 3 (length (turn-rows d))) "nothing to fold declines")
  (press model "a")
  (press model :right)
  (check (= 3 (count |(not ($ :heading)) (d :rows))) "the rows stand")
  (check (not (get-in d [:tree-fold :open "t1"])) "a box holding a query: the rows are the search's"))

(deftest "tree: Enter on a turn opens its moves, the highlighted one drawn; a move navigates"
  (def asked (stub-gateway @{base [200 @{"checkpoints" listing}]
                             (string base "/cp2/files") [200 @{"files" @["a.txt" "b.txt"]}]}))
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (frame/update model (msg/tick))
  (press model :enter)
  (def c (dialog/current model))
  (check (= "Checkpoint" (c :title)) "the confirm stage")
  (check (deep= @["Rewind to before this message" "Rewind + code changes"] (labels c))
         "the head offers no continue; a label as short as its sibling's")
  (check (= "2 files go back; the prompt returns" ((last (c :rows)) :detail)) "the count the files read, in its detail")
  (check (= " turn 2 · head" (c :context)))
  (check (c :option-marker))
  (def drawn (string/join (map |($ :text) (first (c :summary-rows)))))
  (check (string/find "Rewind to before turn 2" drawn) "the highlighted move in a sentence")
  (def note-row (find |(string/find "Rewind to before turn 2," $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (def title-row (find |(string/find "Checkpoint  turn 2" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (check (= (string/find "Rewind" note-row) (string/find "Checkpoint" title-row)) "the note sits flush with the title")
  (check (string/find "files kept" (string/join (map |($ :text) (array/concat @[] ;(c :summary-rows))))) "the rewind keeps the files")
  (press model :down)
  (check (string/find "2 files restored" (string/join (map |($ :text) (array/concat @[] ;(c :summary-rows))))) "drawn again as the highlight moves")
  (check (= "the files go back; the prompt returns"
            (do (tree/open-checkpoint-dialog model @{:turn-id "t2" :head-p true :checkpoint-id "cp2"} (fn [&] nil))
              ((last ((dialog/current model) :rows)) :detail)))
         "a detail with no count while it is unknown")
  (commands/execute-slash-command model "/tree")
  (frame/update model (msg/tick))
  (press model :enter)
  (press model :down)
  (press model :enter)
  (check (deep= @[{"type" "navigate_checkpoint" "target_turn_id" "t2" "boundary" "user_message" "restore_files" true}]
                (asked :navigates)) "rewind with the code changes")
  (commands/execute-slash-command model "/tree")
  (press model :down)
  (press model :enter)
  (def c2 (dialog/current model))
  (check (= "Continue from this turn" (first (labels c2))) "off the head, continue leads")
  (check (= "branch ask" (c2 :subtitle)) "the turn's ask is its summary")
  (press model :enter)
  (check (deep= {"type" "navigate_checkpoint" "target_turn_id" "t3" "boundary" "turn" "restore_files" false}
                (last (asked :navigates))) "continue: the head on the turn, conversation only")
  (commands/execute-slash-command model "/tree")
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc closes without moving"))

(deftest "tree: Esc in a turn's moves comes back to the tree; no code rewind with nothing changed"
  (stub-gateway @{base [200 @{"checkpoints" listing}]
                  (string base "/cp2/files") [200 @{"files" @[]}]})
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (frame/update model (msg/tick))
  (def t (dialog/current model))
  (def at (t :selection))
  (press model :enter)
  (check (= "Checkpoint" ((dialog/current model) :title)))
  (check (deep= @["Rewind to before this message"] (labels (dialog/current model))) "0 files changed: the plain rewind alone")
  (press model :escape)
  (check (= t (dialog/current model)) "Esc: the tree again")
  (check (= at (t :selection)) "on the row it opened from")
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc there closes"))

(deftest "tree: Enter on a call asks first, then navigates; Esc goes back"
  (def asked (stub-gateway @{base [200 @{"checkpoints" listing}]}))
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (def tree (dialog/current model))
  (press model :up)
  (press model :right)
  (press model :down)
  (def before (length (or (asked :navigates) [])))
  (press model :enter)
  (check (= before (length (or (asked :navigates) []))) "nothing moves on the first Enter")
  (check (= "Checkpoint" ((dialog/current model) :title)) "a confirm step")
  (press model :escape)
  (check (= tree (dialog/current model)) "Esc goes back to the tree")
  (press model :enter)
  (press model :enter)
  (check (deep= {"type" "navigate_checkpoint" "target_turn_id" "t1" "boundary" "turn" "restore_files" true}
                (last (asked :navigates))))
  (check (nil? (dialog/current model))))

(deftest "tree: a refused listing says why in its place"
  (stub-gateway @{base [500 @{"error" @{"message" "store busy"}}]})
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (check (deep= @["Could not read the tree: store busy"] (labels (dialog/current model))))
  (stub-gateway @{base [200 @{"checkpoints" @[]}]})
  (commands/execute-slash-command model "/tree")
  (check (= "Nothing in the tree yet: the session has no prompt" ((dialog/current model) :empty-label)))
  (put model :standby-fork {"id" "s-tree" "parent_id" "s-up"})
  (commands/execute-slash-command model "/tree")
  (check (string/has-prefix? "This fork keeps its turns once you send a prompt"
                             ((dialog/current model) :empty-label))
         "an unsent fork says when its tree fills"))

(deftest "a redo or undo taken goes to the end of the transcript, where the turn moved; /rewind is the tree"
  (def was commands/lane-call)
  (set commands/lane-call (fn [model cmd then & _] (then model @{"status" "accepted" "response" @{}})))
  (def model (frame-model))
  (put model :follow-bottom false)
  (put model :transcript-pin 3)
  (commands/execute-slash-command model "/redo")
  (check (model :follow-bottom) "following the end again")
  (check (string/find "Redone" (string/format "%q" (model :composer-status))) "and says so")
  (set commands/lane-call was)
  (check (= "tree" ((slash/find-builtin "rewind") :name)) "/rewind finds the tree"))

(deftest "a rewind says what it did and gives its prompt back to an empty composer"
  (def model (frame-model))
  (def undo {"type" "navigate_checkpoint" "direction" "undo"})
  (def r @{"status" "accepted" "response" @{"undone_prompt" "fix the parser" "conflicts" 0 "redo_available" true}})
  (check (= "Rewound: your prompt is back in the composer · /redo brings the turn back" (navigated-said model undo r)))
  (check (= "fix the parser" (editor/value (model :editor))) "the words to edit and send again")
  (check (= "Rewound to before that prompt · /redo brings the turn back" (navigated-said model undo r))
         "a draft already there is never overwritten")
  (check (= "fix the parser" (editor/value (model :editor))))
  (editor/reset (model :editor))
  (check (= "Rewound: your prompt is back in the composer · 2 files left alone: changed outside this session · /redo brings the turn back"
            (navigated-said model undo @{"response" @{"undone_prompt" @[@{"type" "text" "text" "x"}] "conflicts" 2 "redo_available" true}}))
         "a structured prompt's text; files the restore left alone")
  (check (= "Redone: the turn is back" (navigated-said model {"direction" "redo"} @{"response" @{}})))
  (editor/reset (model :editor))
  (check (= "Rewound: the woken turn is gone · /redo brings the turn back"
            (navigated-said model undo @{"response" @{"undone_wake" true "conflicts" 0 "redo_available" true}}))
         "a woken turn says what it was")
  (check (= "" (editor/value (model :editor))) "and gives nothing back to the composer")
  (check (= "Moved to that turn" (navigated-said model {"target_turn_id" "t1"} @{"response" @{}})))
  (editor/reset (model :editor))
  (check (= "Rewound: your prompt is back in the composer · /redo returns to where you were"
            (navigated-said model {"target_turn_id" "t1"} @{"response" @{"undone_prompt" "three" "redo_available" true}}))
         "a rewind picked in /tree: /redo goes back to the branch it left")
  (check (= "Redone: back on the branch you left" (navigated-said model {"direction" "redo"} @{"response" @{}}))
         "and /redo says it is back there")
  (check (= "Redone: the turn is back" (navigated-said model {"direction" "redo"} @{"response" @{}}))
         "a later /redo is a plain one again")
  (editor/reset (model :editor))
  (check (= "Rewound: the woken turn is gone · 2 files put back, 1 removed · /redo brings the turn back"
            (navigated-said model undo @{"response" @{"undone_wake" true "restored" 2 "removed" 1 "redo_available" true}}))
         "a rewind says what it did to files")
  (check (= "Redone: the turn is back · 1 file removed"
            (navigated-said model {"direction" "redo"} @{"response" @{"restored" 0 "removed" 1}}))
         "one file reads singular")
  (check (= "Moved to that turn · files left as they are"
            (navigated-said model {"target_turn_id" "t1" "restore_files" false} @{"response" @{}}))
         "a move that leaves the files says so"))

(deftest "a Continue picked in /tree says /redo returns, and /redo says how many turns came back"
  (def model (frame-model))
  (check (= "Moved to that turn · files left as they are · /redo returns to where you were"
            (navigated-said model {"target_turn_id" "t2" "boundary" "turn" "restore_files" false}
                                     @{"response" @{"redo_available" true}}))
         "the Continue's word names the way back")
  (check (= "Redone: back on the branch you left (4 turns)"
            (navigated-said model {"direction" "redo"} @{"response" @{"redone_turns" 4}}))
         "the /redo after it is the branch coming back, four turns of it")
  (check (= "Moved to that turn" (navigated-said model {"target_turn_id" "t5"} @{"response" @{}}))
         "a move onto another branch has no /redo to offer")
  (check (= "Redone: the turn is back" (navigated-said model {"direction" "redo"} @{"response" @{"redone_turns" 1}}))
         "so a later /redo is a plain one"))

(deftest "after a rewind, / over the prompt left as it came back starts a command"
  (def model (frame-model))
  (def undo {"type" "navigate_checkpoint" "direction" "undo"})
  (navigated-said model undo @{"status" "accepted" "response" @{"undone_prompt" "fix the parser" "conflicts" 0}})
  (press model "/")
  (check (= "/" (editor/value (model :editor))) (editor/value (model :editor)))
  (editor/reset (model :editor))
  (navigated-said model undo @{"status" "accepted" "response" @{"undone_prompt" "fix it" "conflicts" 0}})
  (press model "!")
  (press model "/")
  (check (= "fix it!/" (editor/value (model :editor))) "an edited prompt takes the / as text"))

(deftest "tree: a woken turn is named as the transcript names it"
  (check (= "woke: exec 2 finished" (tree/prompt-words "[eval 2 exited: exited]\nok")))
  (check (= "fix the parser" (tree/prompt-words "fix the parser")) "a prompt is itself"))

(deftest "tree: a narrow header drops the context's last parts whole, never a lone arrow"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def model (frame-model 50 24))
  (commands/execute-slash-command model "/tree")
  (frame/update model (msg/tick))
  (loop [w :range [44 70]]
    (frame/update model (msg/window-size w 24))
    (def head (find |(string/find "Session tree" $) (frame/compose-frame model)))
    # The clock span shows whole -- both ends -- or not at all.
    (def clock (peg/match ~{:t (* (between 1 2 :d) ":" :d :d " " (set "AP") "M")
                            :main (any (+ (/ (<- (* :t (? (* " → " :t)))) ,identity) 1))} head))
    (check (and head (string/find "turns" head)) (string w ": " head))
    (check (every? (map |(string/find "→" $) clock)) (string w ": " head))))

(deftest "tree: a call of the head's turn offers no Enter, for there is nowhere to go"
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "is_head" true
        "turn_number" 1 "prompt" "ask" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false "checkpoint_id" "cpa"}
      @{"kind" "tool_result" "turn_id" "a" "log_position" 2 "on_head_chain" true "tool_name" "bash"
        "tool_command" "ls" "tool_call_id" "c1" "depth" 0 "lanes" @[] "fork" false}])
  (stub-gateway @{base [200 @{"checkpoints" entries}]})
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (defn keys-row [] (find |(string/find "esc  close" $) (frame/compose-frame model)))
  (check (string/find "enter  go here" (keys-row)) (keys-row))
  (press model :right)
  (press model :down)
  (check (not= "user_message" (get-in (dialog/picker-highlighted-row d) [:value :kind])) "on the call")
  (check (not (string/find "enter" (keys-row))) (keys-row))
  (press model :enter)
  (check (= d (dialog/current model)) "Enter there leaves the tree open")
  (check (= "The session is already on this turn" (get-in model [:composer-status :text])) "and says why"))

(deftest "tree: a turn with no calls offers no fold, and neither does a search"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (defn keys-row [] (find |(string/find "esc  close" $) (frame/compose-frame model)))
  (check (= "t2" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])) "on the head, a turn with no calls")
  (check (not (string/find "fold" (keys-row))) (keys-row))
  (press model :up)
  (check (= "t1" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])))
  (check (string/find "←→  fold" (keys-row)) (keys-row))
  (press model "f")
  (def row (find |(string/find "esc  clear search" $) (frame/compose-frame model)))
  (check (and row (not (string/find "fold" row))) (string row)))

(deftest "tree: a long prompt shows as far as the row has room, and a cut says so"
  (def ask "Run sleep 2 then echo hello > a.txt, then say done and list the folder")
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "is_head" true
        "turn_number" 1 "prompt" ask "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false}])
  (stub-gateway @{base [200 @{"checkpoints" entries}]})
  (def model (frame-model 200 40))
  (commands/execute-slash-command model "/tree")
  (check (find |(string/find ask $) (frame/compose-frame model)) "wide: whole")
  (frame/update model (msg/window-size 70 30))
  (def row (find |(string/find "Run sleep 2" $) (frame/compose-frame model)))
  (check (and row (string/find "…" row)) (string row)))

(deftest "tree: a narrow window gives the prompt the calls column's room"
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "is_head" true
        "turn_number" 1 "prompt" "Run sleep 3 then say done please" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false "checkpoint_id" "cpa"}
      @{"kind" "tool_result" "turn_id" "a" "log_position" 2 "on_head_chain" true "tool_name" "bash"
        "tool_command" "sleep 3" "tool_call_id" "c1" "depth" 0 "lanes" @[] "fork" false}])
  (stub-gateway @{base [200 @{"checkpoints" entries}]})
  (def model (frame-model 60 24))
  (commands/execute-slash-command model "/tree")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Run sleep 3 then say done please" $) rows) (string (string/format "%j" (map |($ :suffix) ((dialog/current model) :rows))) (string/join rows "\n")))
  (press model :escape))

(deftest "tree: the ending word stands in one column whether its turn made calls or not"
  (def ended (map table/clone listing))
  (put (ended 0) "ending" "failed")
  (stub-gateway @{base [200 @{"checkpoints" ended}]})
  (def model (frame-model 120 30))
  (commands/execute-slash-command model "/tree")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def with-call (find |(and (string/find "first ask" $) (string/find "failed" $)) rows))
  (def without (find |(and (string/find "branch ask" $) (string/find "failed" $)) rows))
  (check (and with-call without) (string/format "%q" rows))
  (defn col [row] (uitext/display-width (string/slice row 0 (string/find "failed" row))))
  (check (= (col with-call) (col without))
         (string "one column:\n" with-call "\n" without))
  (press model :escape))

(deftest "tree at 56 columns: the footer keeps ←→ fold, dropping ↑↓ navigate first"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def model (frame-model 56 18))
  (commands/execute-slash-command model "/tree")
  # On the first turn, which has a call to fold.
  (press model :up)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def keys (find |(string/find "go here" $) rows))
  (check (and keys (string/find "fold" keys)) (string/format "%q" keys))
  (press model :escape))

(deftest "tree: a turn's files give way before its ask on a narrow row"
  (def long (map table/clone listing))
  (put (long 3) "prompt" "Create a file hello.txt containing the word hello and nothing else")
  (stub-gateway @{base [200 @{"checkpoints" long}]
                  (string base "/cp2/files") [200 @{"files" @["hello.txt"]}]})
  (def model (frame-model 80 24))
  (commands/execute-slash-command model "/tree")
  (frame/update model (msg/tick))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def head (find |(string/find "Create a" $) rows))
  (check (and head (string/find "Create a file hello.txt" head)) (string "the ask reads: " head))
  (press model :escape))

(deftest "tree: a call the stop cut off says so under its turn"
  (def cut (map table/clone listing))
  (put (cut 1) "ending" "cancelled")
  (stub-gateway @{base [200 @{"checkpoints" cut}]})
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (press model :up)
  (press model :right)
  (check (string/find "ls -la · stopped" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "the call says stopped")
  (press model :escape))

(deftest "tree: the head's prompt starts in the column every other row's does"
  (defn turn [id n ask parent head]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T12:0%d:00.000Z" n) "ended_at" (string/format "2026-08-03T12:0%d:04.000Z" n)
      "ending" "completed"})
  (def entries @[(turn "a" 1 "Reply with just the word hi." nil false)
                 (turn "b" 2 "Say just: two" "a" false)
                 (turn "c" 3 "Say just: three" "b" true)])
  (each w [100 60 40]
    (stub-gateway @{base [200 @{"checkpoints" entries}]})
    (def model (frame-model w 24))
    (commands/execute-slash-command model "/tree")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (defn col [needle]
      (when-let [row (find |(string/find needle $) rows)]
        (uitext/display-width (string/slice row 0 (string/find needle row)))))
    (def at [(col "Reply with") (col "Say just: two") (col "Say just: three")])
    (check (and (all identity at) (= ;at)) (string/format "%d columns, one prompt column %q:\n%s" w at (string/join rows "\n")))
    (check (find |(string/find "Say just: three" $) rows) (string w " columns: the head's prompt whole"))
    (when (= w 100) (check (find |(and (string/find "Say just: three" $) (string/find "HEAD" $)) rows) "the head keeps its tag"))
    (press model :escape)))

(deftest "tree: a long head ask is cut shorter for the HEAD chip, never the chip dropped"
  (defn turn [id n ask parent head]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T12:0%d:00.000Z" n) "ended_at" (string/format "2026-08-03T12:0%d:04.000Z" n)
      "ending" "completed"})
  (def long "No tools. Write 30 numbered lines, each about 12 words, on rivers and the towns along them")
  (stub-gateway @{base [200 @{"checkpoints" @[(turn "a" 1 "Reply with just the word hi." nil false)
                                             (turn "b" 2 long "a" true)]}]})
  (def model (frame-model 100 24))
  (commands/execute-slash-command model "/tree")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def row (find |(string/find "No tools." $) rows))
  (check (and row (string/find " HEAD " row) (string/find "…" row)) (string "the chip stays, the ask cut: " row))
  (press model :escape))

(deftest "undo of a steered turn gives back its prompt and what was added as it ran"
  (def model (frame-model))
  (def undo {"type" "navigate_checkpoint" "direction" "undo"})
  (check (= "Rewound: your prompt and what you added as it ran are back in the composer · /redo brings the turn back"
            (navigated-said model undo @{"status" "accepted"
                                                  "response" @{"undone_prompt" "Run sleep 3 then say done"
                                                               "undone_steers" @["then also say grape"] "conflicts" 0 "redo_available" true}})))
  (check (= "Run sleep 3 then say done\nthen also say grape" (editor/value (model :editor))) (editor/value (model :editor))))

(deftest "tree: sibling turns with one first line read apart, a steer is shown and searched"
  (def siblings
    @[@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" false
        "turn_number" 1 "prompt" "say hi" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t2" "log_position" 2 "on_head_chain" false "is_head" false
        "turn_number" 2 "prompt" "Run sleep 3 then say done" "steers" @["then also say grape"] "parent_turn_id" "t1"
        "depth" 1 "lanes" @[false] "fork" true
        "started_at" "2026-08-03T12:01:00.000Z" "ended_at" "2026-08-03T12:01:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t3" "log_position" 3 "on_head_chain" true "is_head" true
        "turn_number" 2 "prompt" "Run sleep 3 then say done" "prompt_rest" "/redo" "parent_turn_id" "t1"
        "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:02:00.000Z" "ended_at" "2026-08-03T12:02:05.000Z" "ending" "completed"}])
  (stub-gateway @{base [200 @{"checkpoints" siblings}]})
  (def model (frame-model))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (defn row-of [id] (find |(= id (get-in $ [:value :turn-id])) (d :rows)))
  (check (string/find "Run sleep 3 then say done + then also say grape" ((row-of "t2") :label)) ((row-of "t2") :label))
  (check (string/find "Run sleep 3 then say done ⏎ /redo" ((row-of "t3") :label)) ((row-of "t3") :label))
  (check (= "say hi" (tree/turn-ask (siblings 0) true)) "a turn with nothing more reads as it is")
  (check (string/find "1 steer" ((row-of "t2") :detail)) ((row-of "t2") :detail))
  (def frame (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (not (string/find "+1 steer" frame)) (string "the tell is the steer: no word beside it says it again: " frame))
  (check (string/find "then also say grape" frame) "the steer tells the sibling apart on screen")
  (dialog/picker-search-mutate d "grape")
  (check (deep= @["t2"] (map |(get-in $ [:value :turn-id]) (dialog/picker-visible-rows d))) "the search finds the steer")
  (dialog/picker-search-mutate d "redo")
  (check (= "t3" (get-in (first (dialog/picker-visible-rows d)) [:value :turn-id]))
         (string/format "and the prompt's other lines, first: %j" (map |(get-in $ [:value :turn-id]) (dialog/picker-visible-rows d)))))

(deftest "tree: on a narrow window sibling asks keep what tells them apart, their shared first line cut for it"
  (def siblings
    @[@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" false
        "turn_number" 1 "prompt" "say hi in three words" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t2" "log_position" 2 "on_head_chain" false "is_head" false
        "turn_number" 2 "prompt" "Run sleep 3 then say done" "steers" @["then also say grape"] "parent_turn_id" "t1"
        "depth" 1 "lanes" @[false] "fork" true
        "started_at" "2026-08-03T12:01:00.000Z" "ended_at" "2026-08-03T12:01:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t3" "log_position" 3 "on_head_chain" true "is_head" true
        "turn_number" 2 "prompt" "Run sleep 3 then say done" "prompt_rest" "and say kiwi" "parent_turn_id" "t1"
        "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:02:00.000Z" "ended_at" "2026-08-03T12:02:05.000Z" "ending" "completed"}])
  # At 60 columns the clock column gives its room to the asks, and the
  # steer reads whole after eleven columns of the first line; at 40 the
  # first line keeps eight columns and the steer its start.
  # A short time's padding is the ask's: at 80 the steer's row reads whole.
  (each [w h steer next] [[80 24 "Run sleep 3 then say done + then also say grape" "⏎ and say kiwi"]
                          [60 20 "Run sleep 3… + then also say grape" "⏎ and say kiwi"] [40 16 "Run sle… + then also…" "Run slee… ⏎ and say kiwi"]]
    (stub-gateway @{base [200 @{"checkpoints" siblings}]})
    (def model (frame-model w h))
    (commands/execute-slash-command model "/tree")
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def grape (find |(string/find " + then" $) frame))
    (def kiwi (find |(string/find "⏎" $) frame))
    (check (and grape (string/find steer grape)) (string/format "%dx%d: the steer kept: %q" w h grape))
    (check (and kiwi (string/find next kiwi)) (string/format "%dx%d: the next line kept: %q" w h kiwi))))

(deftest "tree: a branch is drawn from the turn it left, not from the row above it"
  (defn turn [id pos parent chain & more]
    (merge @{"kind" "user_message" "turn_id" id "log_position" pos "on_head_chain" chain "is_head" false
             "turn_number" pos "prompt" (string "ask " id) "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
             "started_at" (string/format "2026-08-03T12:%02d:00.000Z" pos) "ended_at" (string/format "2026-08-03T12:%02d:05.000Z" pos)
             "ending" "completed"}
           (table ;more)))
  # Turn 1; grape, its child, on the head's line; kiwi, a later child of
  # turn 1 /undo left; then more turns after grape, the last the head.
  (def entries @[(turn "t1" 1 nil true) (turn "grape" 2 "t1" true) (turn "kiwi" 3 "t1" false)
                 (turn "t4" 4 "grape" true) (turn "t5" 5 "t4" true "is_head" true)])
  (def state (tree/tree-fold-index entries))
  (def layout (state :layout))
  (def cells (seq [[i n] :pairs (state :nodes)] (string/join (texts (tree/metro-cells layout i n :head "t5")))))
  (check (deep= @["●─╮ " "● │ " "│ ○ " "●   " "◉   "] cells) (string/format "%q" cells))
  # Two lines off one turn: the second joins the first's turn.
  (def two (tree/tree-fold-index @[(turn "t1" 1 nil true) (turn "a" 2 "t1" true "is_head" true)
                                   (turn "b" 3 "t1" false) (turn "c" 4 "t1" false)]))
  (def first-row (string/join (texts (tree/metro-cells (two :layout) 0 ((two :nodes) 0) :head "a"))))
  (check (= "●─┬─╮ " first-row) first-row))

(deftest "tree: a call's checkpoint promises /redo only on the head's line"
  (stub-gateway @{})
  (def model (frame-model))
  (def state (tree/tree-fold-index listing))
  (tree/tree-select model state @{:kind "tool_result" :turn-id "t1" :on-chain true})
  (check (= "Move the session to this call's turn; /redo comes back" ((dialog/current model) :subtitle))
         "behind the head, /redo comes back")
  (tree/tree-select model state @{:kind "tool_result" :turn-id "t3" :on-chain false})
  (def said ((dialog/current model) :subtitle))
  (check (not (string/find "/redo" said)) (string "on another branch no /redo is promised: " said))
  (check (string/find "stays as a branch" said) said))

(deftest "tree: a move's sentence never loses its end unmarked, and a resize wraps it again"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def model (frame-model 40 30))
  (commands/execute-slash-command model "/tree")
  (press model :down)
  (check (= "t3" (get-in (dialog/picker-highlighted-row (dialog/current model)) [:value :turn-id])) "on the branch's turn")
  (press model :enter)
  (frame/compose-frame model)
  (def c (dialog/current model))
  (defn said [] (map |(string/join (map (fn [x] (x :text)) $)) (c :summary-rows)))
  (def narrow (said))
  (check (or (string/find "stays as a branch." (string/join narrow " "))
             (string/has-suffix? "…" (string/trimr (last narrow))))
         (string "the whole sentence, or its cut marked: " (string/format "%j" narrow)))
  (frame/update model (msg/window-size 100 30))
  (frame/compose-frame model)
  (def wide (said))
  (check (string/find "stays as a branch." (string/join wide " ")) (string/format "wide, the whole sentence: %j" wide))
  (check (< (length (filter |(not (empty? $)) wide)) (length (filter |(not (empty? $)) narrow)))
         (string/format "wrapped again to the wider panel: %j -> %j" narrow wide)))

(deftest "tree: turns from other days sit under a heading naming the day, as the sessions list's do"
  (def now-ms (format/iso-8601-ms "2026-12-20T12:00:00.000Z"))
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "prompt" "run sleep" "parent_turn_id" :null
        "started_at" "2026-12-14T11:18:00.000Z" "ended_at" "2026-12-14T11:18:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "b" "log_position" 2 "on_head_chain" true "prompt" "say A" "parent_turn_id" "a"
        "started_at" "2026-12-14T11:20:00.000Z" "ended_at" "2026-12-14T11:20:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "c" "log_position" 3 "on_head_chain" true "is_head" true "prompt" "say hi"
        "parent_turn_id" "b" "started_at" "2026-12-20T11:20:00.000Z" "ended_at" "2026-12-20T11:20:05.000Z" "ending" "completed"}])
  (def state (tree/tree-fold-index entries))
  (def rows (tree/tree-fold-rows state now-ms))
  (def text (fn [r] (string/join (map |($ :text) (first ((r :paint) false 80))))))
  (check (deep= @[(format/day-heading (format/iso-8601-ms "2026-12-14T11:18:00.000Z") now-ms) "a" "b" "Today" "c"]
                (map |(if ($ :heading) ($ :label) (get-in $ [:value :turn-id])) rows))
         (string/format "a heading over each day's first turn: %j" (map |($ :label) rows)))
  (check (string/find "Today" (text (rows 3))) (text (rows 3)))
  (check (string/find "│" (text (rows 3))) (string "the rail runs on through a heading: " (text (rows 3))))
  (check (not (some |($ :heading) (tree/tree-fold-rows (tree/tree-fold-index (array/slice entries 0 2)) (format/iso-8601-ms "2026-12-14T12:00:00.000Z"))))
         "a tree whose turns all ran today has none"))

(deftest "tree: while a turn runs, Enter on a turn offers no move and says to stop it first"
  (def asked (stub-gateway @{base [200 @{"checkpoints" listing}]}))
  (def model (frame-model))
  (put model :turn-in-flight "t-run")
  (commands/execute-slash-command model "/tree")
  (frame/update model (msg/tick))
  (press model :enter)
  (check (= "Session tree" ((dialog/current model) :title)) "the tree stays open: no moves offered")
  (check (= "A turn is running: Esc stops it, then /tree" (get-in model [:composer-status :text])))
  (check (empty? (asked :navigates)) "nothing moves"))

(deftest "tree: a search lists its rows apart from the graph and counts them; an unsent fork's empty tree offers no search"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def model (frame-model 120 40))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (defn head-row [] (find |(and (string/find "second ask" $) (string/find "HEAD" $)) (map mouse/plain-frame-row (frame/compose-frame model))))
  (check (string/find "│" (head-row)) (string "the whole tree runs the branch's rail past the head: " (head-row)))
  (each c "second ask" (press model (string/from-bytes c)))
  (check (deep= @["t2"] (map |(get-in $ [:value :turn-id]) (turn-rows d))) "the search keeps the head's turn")
  (check (not (string/find "│" (head-row))) (string "no rail of a line the search hid: " (head-row)))
  (check (string/find "◉" (head-row)) (string "the turn's own mark stays: " (head-row)))
  (check (string/has-prefix? " 1 matching · " (d :context)) (d :context))
  (for _ 0 10 (press model :backspace))
  (check (string/find "│" (head-row)) "cleared, the graph comes back")
  (check (string/has-prefix? " 3 turns" (d :context)) (d :context))
  # A fork not yet sent: the note alone, with no count and no search.
  (stub-gateway @{base [200 @{"checkpoints" @[]}]})
  (def fork (frame-model 120 40))
  (put fork :standby-fork @{"id" "s-tree" "parent_id" "s-p" "unsent" true})
  (commands/execute-slash-command fork "/tree")
  (def fd (dialog/current fork))
  (def text (string/join (map mouse/plain-frame-row (frame/compose-frame fork)) "\n"))
  (check (not (fd :searchable)) "no search over nothing")
  (check (not (string/find "Type to search" text)) text)
  (check (not (string/find "0 turns" text)) "no count of none")
  (check (string/find "This fork keeps its turns once you send a prompt" text) "the note says why"))

(deftest "a /redo that brings back a branch /tree left says so after an /undo-/redo pair too"
  (def model (frame-model))
  (def undo {"type" "navigate_checkpoint" "direction" "undo"})
  (def redo {"type" "navigate_checkpoint" "direction" "redo"})
  (navigated-said model {"target_turn_id" "t2" "boundary" "turn" "restore_files" false}
                           @{"response" @{"redo_available" true}})
  (navigated-said model undo @{"response" @{"undone_prompt" "two" "redo_available" true}})
  (editor/reset (model :editor))
  (check (= "Redone: the turn is back" (navigated-said model redo @{"response" @{"redone_turns" 1 "redo_available" true}}))
         "the /redo of the /undo: one turn")
  (check (= "Redone: back on the branch you left (4 turns)"
            (navigated-said model redo @{"response" @{"redone_turns" 4}}))
         "the next /redo: the branch the move left, four turns of it"))

(deftest "tree: a search matches the words as typed, not letters scattered through a row"
  (def turns
    @[@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" false
        "turn_number" 1 "prompt" "Run sleep 4 then say done" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t2" "log_position" 2 "on_head_chain" true "is_head" true
        "turn_number" 2 "prompt" "Run sleep 4 then say done" "steers" @["also say yo"] "parent_turn_id" "t1"
        "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:01:00.000Z" "ended_at" "2026-08-03T12:01:05.000Z" "ending" "completed"}])
  (stub-gateway @{base [200 @{"checkpoints" turns}]})
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (each c "yo" (press model (string/from-bytes c)))
  (check (deep= @["t2"] (map |(get-in $ [:value :turn-id]) (turn-rows d)))
         (string/format "only the steer that says yo: %j" (map |(get-in $ [:value :turn-id]) (turn-rows d))))
  (check (string/has-prefix? " 1 matching · " (d :context)) (d :context))
  (press model :backspace) (press model :backspace)
  (each c "SAY DONE" (press model (string/from-bytes c)))
  (check (= 2 (length (turn-rows d))) "words in any case find every row that holds them")
  (press model :escape))

(deftest "tree: on a very narrow window a steered turn keeps words of its ask, its clock and then its tell giving way"
  (def siblings
    @[@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" false
        "turn_number" 1 "prompt" "say hi" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t2" "log_position" 2 "on_head_chain" false "is_head" false
        "turn_number" 2 "prompt" "Run sleep 4 then say done" "steers" @["also say yo"] "parent_turn_id" "t1"
        "depth" 1 "lanes" @[false] "fork" true
        "started_at" "2026-08-03T12:01:00.000Z" "ended_at" "2026-08-03T12:01:05.000Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t3" "log_position" 3 "on_head_chain" true "is_head" true
        "turn_number" 2 "prompt" "Run sleep 4 then say done" "prompt_rest" "/redo" "parent_turn_id" "t1"
        "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:02:00.000Z" "ended_at" "2026-08-03T12:02:05.000Z" "ending" "completed"}])
  (each [w h steered] [[40 16 "Run sleep… + also say yo"] [30 16 "Run sleep 4…"]]
    (stub-gateway @{base [200 @{"checkpoints" siblings}]})
    (def model (frame-model w h))
    (commands/execute-slash-command model "/tree")
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def row (find |(string/find "○" $) frame))
    (check (and row (string/find steered row)) (string/format "%dx%d: the steered turn's words: %q" w h row))
    (check (not (find |(string/find "12:0" $) (filter |(string/find "◉" $) frame)))
           (string/format "%dx%d: no clock column: %q" w h row))
    (press model :escape)))

(deftest "after a rewind of a steered turn, Ctrl+U clears the draft that came back whole, so / then starts a command"
  (def model (frame-model))
  (def undo {"type" "navigate_checkpoint" "direction" "undo"})
  (navigated-said model undo @{"status" "accepted"
                                        "response" @{"undone_prompt" "Run sleep 4 then say done"
                                                     "undone_steers" @["also say yo"] "conflicts" 0 "redo_available" true}})
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (check (= "" (editor/value (model :editor))) (string/format "the whole draft goes: %q" (editor/value (model :editor))))
  (press model "/")
  (check (= "/" (editor/value (model :editor))) "the next / is a command's")
  (editor/reset (model :editor))
  # An edited draft is the user's own: Ctrl+U kills to the line's start as ever.
  (navigated-said model undo @{"status" "accepted"
                                        "response" @{"undone_prompt" "fix it" "undone_steers" @["and test"] "conflicts" 0}})
  (press model "!")
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (check (= "fix it\n" (editor/value (model :editor))) (string/format "%q" (editor/value (model :editor)))))

(deftest "tree: beside a sibling tell the time column has no gaps: every row keeps its time, or none does"
  (def siblings
    @[@{"kind" "user_message" "turn_id" "t1" "log_position" 1 "on_head_chain" true "is_head" false
        "turn_number" 1 "prompt" "say hi" "parent_turn_id" :null "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:05.300Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t2" "log_position" 2 "on_head_chain" false "is_head" false
        "turn_number" 2 "prompt" "Run sleep 4 then say done" "steers" @["also say yo"] "parent_turn_id" "t1"
        "depth" 1 "lanes" @[false] "fork" true
        "started_at" "2026-08-03T12:01:00.000Z" "ended_at" "2026-08-03T12:01:05.100Z" "ending" "completed"}
      @{"kind" "user_message" "turn_id" "t3" "log_position" 3 "on_head_chain" true "is_head" true
        "turn_number" 2 "prompt" "Run sleep 4 then say done" "prompt_rest" "skip the sleep, say ok" "parent_turn_id" "t1"
        "depth" 0 "lanes" @[] "fork" false
        "started_at" "2026-08-03T12:02:00.000Z" "ended_at" "2026-08-03T12:02:00.400Z" "ending" "completed"}])
  (each [w h] [[100 30] [56 20] [40 16] [34 16]]
    (stub-gateway @{base [200 @{"checkpoints" siblings}]})
    (def model (frame-model w h))
    (commands/execute-slash-command model "/tree")
    (def turns (filter (fn [r] (some |(string/find $ r) ["○" "◉" "●"])) (map mouse/plain-frame-row (frame/compose-frame model))))
    (def timed (filter |(peg/find ~(* :d "." :d "s") $) turns))
    (check (= 3 (length turns)) (string/format "%dx%d: three turn rows: %q" w h turns))
    (check (or (= 3 (length timed)) (empty? timed)) (string/format "%dx%d: all times or none: %q" w h turns))
    (check (find |(peg/find ~(+ " + also" " ⏎ skip") $) turns) (string/format "%dx%d: the tells still show: %q" w h turns))
    (when (= w 56) (check (= 3 (length timed)) (string/format "56 columns keep the times, the tells cut for them: %q" turns)))
    (press model :escape)))

(deftest "tree: in the parent the header counts its forks and the turn each left from names it"
  (def entries
    @[@{"kind" "user_message" "turn_id" "a" "log_position" 1 "on_head_chain" true "prompt" "say hi" "turn_number" 1
        "parent_turn_id" :null}
      @{"kind" "user_message" "turn_id" "b" "log_position" 2 "on_head_chain" true "prompt" "say banana" "turn_number" 2
        "parent_turn_id" "a" "forks" @[@{"session_id" "s-SIDE" "title" "Side quest"}]}
      @{"kind" "user_message" "turn_id" "c" "log_position" 3 "on_head_chain" true "prompt" "say kiwi" "turn_number" 3
        "parent_turn_id" "b" "is_head" true
        "forks" @[@{"session_id" "s-F1" "title" "one"} @{"session_id" "s-F2" "title" "two"}]}])
  (def state (tree/tree-fold-index entries))
  (def ctx (tree/tree-fold-context state))
  (check (string/has-prefix? " 3 turns · 3 forks" ctx) (string "the header counts the forks: " ctx))
  (def rows (tree/tree-fold-rows state))
  (def text (fn [r] (string/join (map |($ :text) (first ((r :paint) false 120))))))
  (check (not (string/find "fork" (text (rows 0)))) (string "a turn no fork left from says nothing: " (text (rows 0))))
  (check (string/find "forked → Side quest" (text (rows 1))) (string "one fork, by name: " (text (rows 1))))
  (check (string/find "2 forks" (text (rows 2))) (string "two, by count: " (text (rows 2))))
  (check (not (string/find "fork" (tree/tree-fold-context (tree/tree-fold-index (map |(put (merge $) "forks" nil) entries)))))
         "a session no fork was taken off says nothing of forks"))

(deftest "tree: a fork's note gives way to the HEAD chip and the ask, its title cut, then its count alone"
  (defn turn [id n ask parent head &opt forks]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T12:0%d:00.000Z" n) "ended_at" (string/format "2026-08-03T12:0%d:00.400Z" n)
      "ending" "completed" "forks" forks})
  (def rows (tree/tree-fold-rows (tree/tree-fold-index
                                   @[(turn "a" 1 "say hi in one word" nil false)
                                     (turn "b" 2 "say ok in one word" "a" true @[@{"session_id" "s-F" "title" "say fig in one word"}])])))
  (def head (find |(and ($ :paint) (get-in $ [:value :turn-id]) (= "b" (get-in $ [:value :turn-id]))) rows))
  (each w [130 100 90 80 72]
    (def text (string/join (map |($ :text) (first ((head :paint) false w)))))
    (check (string/find "say ok in one word" text) (string w ": the ask whole: " text))
    (check (string/find " HEAD " text) (string w ": the chip kept: " text))
    (check (string/find "fork" text) (string w ": the fork still marked: " text)))
  (def wide (string/join (map |($ :text) (first ((head :paint) false 130)))))
  (check (string/find "forked → say fig in one word" wide) (string "with room, the fork by name: " wide)))

(deftest "tree at 40 and 46 columns: a short time's padding is the prompt's, so sibling asks read apart"
  (defn turn [id n ask parent head]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" head "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T12:0%d:00.000Z" n) "ended_at" (string/format "2026-08-03T12:0%d:05.100Z" n)
      "ending" "completed"})
  (def entries @[(turn "a" 1 "say hi in one word" nil true)
                 (turn "b" 2 "Run sleep 4 then say done" "a" false)
                 (turn "c" 3 "Run sleep 6 then say done" "a" false)
                 (turn "d" 4 "Run sleep 5 then say done" "a" true)])
  (put (entries 3) "is_head" true)
  (each w [46 40]
    (stub-gateway @{base [200 @{"checkpoints" entries}]})
    (def model (frame-model w 16))
    (commands/execute-slash-command model "/tree")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (each n [4 6]
      (def row (find |(string/find (string "Run sleep " n) $) rows))
      # The time column goes before the ask is cut under twenty columns.
      (check (and row (string/find (string "Run sleep " n " then") row))
             (string/format "%d: the ask reads past its first words: %q" w row)))
    (press model :escape)))

(deftest "tree: off the head, a fork's note is cut before the ask, so a wider window never shows less of the ask"
  (defn turn [id n ask parent head ending &opt forks]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T12:0%d:00.000Z" n) "ended_at" (string/format "2026-08-03T12:0%d:03.100Z" n)
      "ending" ending "forks" forks "calls" @[]})
  (def rows (tree/tree-fold-rows (tree/tree-fold-index
                                   @[(turn "a" 1 "say hi in one word" nil false "completed")
                                     (turn "b" 2 "say ok in one word" "a" true "completed")
                                     (turn "c" 3 "Run sleep 6 then say done" "b" false "cancelled"
                                           @[@{"session_id" "s-F" "title" "say fig in one word"}])])))
  (def row (find |(and ($ :paint) (= "c" (get-in $ [:value :turn-id]))) rows))
  # Between the count alone (88) and the whole title (100) the note is cut
  # before the ask is, so every width shows the whole ask.
  (each w [88 92 96 100 104 110 130]
    (def text (string/join (map |($ :text) (first ((row :paint) false w)))))
    (check (string/find "Run sleep 6 then say done" text) (string w ": the ask whole: " text))
    (check (string/find "fork" text) (string w ": the fork still marked: " text)))
  (check (string/find "forked → say fig in one word" (string/join (map |($ :text) (first ((row :paint) false 130)))))
         "with room, the fork by name"))

(deftest "tree: from 40 to 110 columns a wider window never cuts a prompt shorter than it showed, nor under twenty columns"
  (defn turn [id n ask parent head ending &named forks steers calls]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:04.100Z" n)
      "ending" ending "forks" forks "steers" steers})
  (defn call [id n]
    @{"kind" "tool_result" "turn_id" id "log_position" (inc (* 10 n)) "on_head_chain" true "tool_name" "bash"
      "tool_command" "sleep 6" "tool_call_id" (string "c" id) "depth" 0 "lanes" @[] "fork" false})
  (def entries @[(turn "a" 1 "say hi in one word" nil false "completed")
                 (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :steers @["also say kiwi"])
                 (turn "c" 3 "Run sleep 6 then say done" "b" false "cancelled"
                       :forks @[@{"session_id" "s-F" "title" "say fig in one word"}])
                 (call "c" 3)
                 (turn "d" 4 "Run sleep 7 then say done" "c" false "cancelled")
                 (turn "e" 5 "Run sleep 5 then say done" "d" true "cancelled" :steers @["also say plum"])])
  (def rows (filter |(and ($ :paint) (= "user_message" (get-in $ [:value :kind])))
                    (tree/tree-fold-rows (tree/tree-fold-index entries))))
  (defn shown [text ask]
    (def at (string/find (string/slice ask 0 9) text))
    (if (nil? at) 0
      (do (var i 0)
        (while (and (< i (length ask)) (< (+ at i) (length text)) (= (ask i) (text (+ at i)))) (++ i))
        (if (= i (length ask)) i (length (string/trimr (string/slice ask 0 i)))))))
  (check (= 5 (length rows)) "a row a turn")
  (each r rows
    (def ask ((find |(= (get-in r [:value :turn-id]) ($ "turn_id")) entries) "prompt"))
    (var before nil)
    (for w 40 111
      (def text (string/join (map |($ :text) (first ((r :paint) false w)))))
      (def n (shown text ask))
      (when before
        (check (>= n (min before 20)) (string/format "%d columns: %q shows %d, at %d it showed %d: %s" w ask n (dec w) before text)))
      (set before n))))

(deftest "tree: an unsent fork the gateway has stored (a /btw, a /context) still lists nothing till its first prompt"
  (stub-gateway @{base [200 @{"checkpoints" listing}]})
  (def fork (frame-model 120 40))
  (put fork :standby-fork @{"id" "s-tree" "parent_id" "s-p" "unsent" true})
  (commands/execute-slash-command fork "/tree")
  (def fd (dialog/current fork))
  (def text (string/join (map mouse/plain-frame-row (frame/compose-frame fork)) "\n"))
  (check (empty? (fd :rows)) "no turns listed")
  (check (not (string/find "HEAD" text)) text)
  (check (not (string/find "turns ·" text)) (string "no count: " text))
  (check (string/find "This fork keeps its turns once you send a prompt" text) text))

(deftest "tree: from 18 to 60 columns the time never joins at the cost of an ask, and a cut ask takes the room it has"
  (defn turn [id n ask parent head ending]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:0%d.100Z" n n)
      "ending" ending})
  (def entries @[(turn "a" 1 "say hi in three words" nil false "completed")
                 (turn "b" 2 "Run sleep 6 then say done" "a" false "cancelled")
                 (turn "c" 3 "say the word kiwi" "b" false "completed")
                 (turn "d" 4 "Run sleep 7 then say done" "c" true "completed")])
  (def rows (filter |(and ($ :paint) (= "user_message" (get-in $ [:value :kind])))
                    (tree/tree-fold-rows (tree/tree-fold-index entries))))
  (defn text [r w] (string/join (map |($ :text) (first ((r :paint) false w)))))
  (defn shown [t ask]
    (var i 0)
    (def at (or (string/find (string/slice ask 0 6) t) 0))
    (while (and (< i (length ask)) (< (+ at i) (length t)) (= (ask i) (t (+ at i)))) (++ i))
    i)
  (each r rows
    (def ask ((find |(= (get-in r [:value :turn-id]) ($ "turn_id")) entries) "prompt"))
    (var before nil)
    (for w 18 61
      (def n (shown (text r w) ask))
      (when before
        (check (>= n (min before 20)) (string/format "%d columns: %q shows %d, at %d it showed %d: %s" w ask n (dec w) before (text r w))))
      (set before n)))
  # Every row has its time, or none does.
  (for w 18 61
    (def timed (map |(truthy? (peg/match ~(* (thru "s") (any " ") -1) (string/trimr (text $ w)))) rows))
    (check (or (all truthy? timed) (all not timed)) (string/format "%d columns: %q" w (map |(text $ w) rows))))
  # The cut's … stands against the ask: no blank column of the mark's own.
  (check (string/find "say hi in three…" (text (first rows) 23)) (text (first rows) 23)))

(deftest "tree: a fork's note stands two columns from the ask at every width, never glued to it"
  (defn turn [id n ask parent head &opt forks]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T12:0%d:00.000Z" n) "ended_at" (string/format "2026-08-03T12:0%d:00.800Z" n)
      "ending" "completed" "forks" forks})
  (def rows (tree/tree-fold-rows (tree/tree-fold-index
                                   @[(turn "a" 1 "say the word blue, nothing else" nil true
                                           @[@{"session_id" "s-Y" "title" "Yellow fork"}])])))
  (def head (find |(and ($ :paint) (= "a" (get-in $ [:value :turn-id]))) rows))
  (for w 72 131
    (def text (string/join (map |($ :text) (first ((head :paint) true w)))))
    (check (peg/find ~(* (+ "else" "…") "  " (any " ") (+ "forked" "1 fork")) text)
           (string w ": two columns between the ask and the note: " text))))

(deftest "tree: the HEAD row of a turn with no call never shows less of its ask in a wider window"
  (defn turn [id n ask parent head]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:00.400Z" n)
      "ending" "completed"})
  (def ask "say the word blue, nothing else")
  (def rows (filter |(and ($ :paint) (= "user_message" (get-in $ [:value :kind])))
                    (tree/tree-fold-rows (tree/tree-fold-index
                                           @[(turn "a" 1 "say hi in one word" nil false)
                                             (turn "b" 2 "Run sleep 6 then say done" "a" false)
                                             (turn "c" 3 ask "b" true)]))))
  (def head (last rows))
  # Where the ask is whole one column narrower, the blank calls column
  # gives way before the HEAD chip cuts it.
  (var whole nil)
  (for w 60 101
    (def text (string/join (map |($ :text) (first ((head :paint) false w)))))
    (when (string/find "HEAD" text)
      (if (string/find ask text) (set whole w)
        (check (nil? whole) (string/format "%d columns cut the ask it showed whole at %d: %s" w whole text))))))

(deftest "tree: on the landing /tree answers in a line, as /fork does, with no empty dialog"
  (each line ["/tree" "/rewind" "/checkpoints"]
    (def model (m/make-model :session-id "s-tree-landing"))
    (frame/update model (msg/window-size 100 30))
    (commands/execute-slash-command model line)
    (check (nil? (dialog/current model)) (string line ": no dialog"))
    (check (= "Nothing in the tree yet: the session has no prompt" (get-in model [:composer-status :text]))
           (string line ": " (get-in model [:composer-status :text])))))

(deftest "tree: Enter before the row's files read lands offers the code rewind by what the turn changed"
  # The files read answers when the test says: Enter beats it.
  (defn moves-with [files]
    (def held @[])
    (set tree/http-get (fn [model path then]
                         (if (string/has-suffix? "/files" path)
                           (array/push held (fn [] (then model [200 @{"files" files}])))
                           (then model [200 @{"checkpoints" listing}]))))
    (set tree/navigate (fn [model cmd] nil))
    (def model (frame-model))
    (commands/execute-slash-command model "/tree")
    (press model :enter)
    (def c (dialog/current model))
    (def before (labels c))
    (each f held (f))
    [before (labels c) (length held) ((last (c :rows)) :detail)])
  (def [before after asked detail] (moves-with @[]))
  (check (= 1 asked) "Enter starts the row's files read")
  (check (deep= @["Rewind to before this message"] before) "no code rewind while the count is out")
  (check (deep= @["Rewind to before this message"] after) "none changed: none offered once it lands")
  (def [before after asked detail] (moves-with @["a.txt" "b.txt"]))
  (check (deep= @["Rewind to before this message" "Rewind + code changes"] after) "added once the count lands")
  (check (= "2 files go back; the prompt returns" detail) "with the count it read"))

(deftest "an undo in a fork takes back the name its undone prompt gave it, as the gateway names it"
  (def was commands/lane-call)
  (def asked @[])
  (set commands/lane-call
       (fn [model cmd then & _]
         (if (= "admin" (cmd "type"))
           (do (array/push asked ((cmd "args") 1))
             (then model @{"status" "accepted" "response" @{"value" "{\"session_id\":\"s-tree\",\"title\":\"Fork of Say the word blue\"}"}}))
           (then model @{"status" "accepted" "response" @{"turn_id" "t1"}}))))
  (def model (frame-model))
  (put model :replay-fork @{:turns 3})
  (put model :session-label "Say the word teal")
  (commands/execute-slash-command model "/undo")
  (set commands/lane-call was)
  (check (find |(= "/api/gateway/sessions/s-tree" $) asked) (string/format "the name asked of the gateway: %j" asked))
  (check (= "Fork of Say the word blue" (model :session-label)) (string (model :session-label))))

(deftest "tree at 60 and 40 columns: an unsent fork's note wraps whole, never cut before what to do"
  (stub-gateway @{base [200 @{"checkpoints" @[]}]})
  (each [w h] [[60 20] [40 16]]
    (def fork (frame-model w h))
    (put fork :standby-fork @{"id" "s-tree" "parent_id" "s-p" "unsent" true})
    (commands/execute-slash-command fork "/tree")
    (def text (string/join (map |(string/trim (mouse/plain-frame-row $) " │") (frame/compose-frame fork)) " "))
    (def flat (string/join (filter |(not (empty? $)) (string/split " " text)) " "))
    (check (string/find "send a prompt; /tree lists them then" flat) (string w ": the note reads to its end: " flat))))

(deftest "tree: a turn's fork note outlasts its steer note and the calls column, so a wider window never drops it"
  (defn turn [id n ask parent head ending &named forks steers]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:06.500Z" n)
      "ending" ending "forks" forks "steers" steers})
  (def entries @[(turn "a" 1 "say hi" nil false "completed")
                 (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :steers @["also say kiwi"]
                       :forks @[@{"session_id" "s-F" "title" "Fork of Greeting experiments with a rather long session name that runs"}])
                 @{"kind" "tool_result" "turn_id" "b" "log_position" 21 "on_head_chain" true "tool_name" "bash"
                   "tool_command" "sleep 5" "tool_call_id" "cb" "depth" 0 "lanes" @[] "fork" false}
                 (turn "c" 3 "Run sleep 8 then say done" "b" true "cancelled")])
  (def row (find |(and ($ :paint) (= "b" (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind])))
                 (tree/tree-fold-rows (tree/tree-fold-index entries))))
  (for w 58 111
    (def text (string/join (map |($ :text) (first ((row :paint) false w)))))
    (check (string/find "fork" text) (string w ": the fork still marked: " text))))

(deftest "a // escaped prompt comes back with its escape, after /undo and in the history"
  (def model (frame-model))
  (def undo {"type" "navigate_checkpoint" "direction" "undo"})
  (navigated-said model undo @{"status" "accepted" "response" @{"undone_prompt" "/hello" "conflicts" 0}})
  (check (= "//hello" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (= "/hello" (slash/prompt-text (editor/value (model :editor)))) "Enter sends the prompt it was")
  (editor/reset (model :editor))
  (navigated-said model undo @{"status" "accepted" "response" @{"undone_prompt" "//x" "conflicts" 0}})
  (check (= "///x" (editor/value (model :editor))) "a prompt that itself starts // keeps it")
  (editor/reset (model :editor))
  (navigated-said model undo @{"status" "accepted" "response" @{"undone_prompt" "/etc/hosts explain" "conflicts" 0}})
  (check (= "/etc/hosts explain" (editor/value (model :editor))) "a path is a prompt as it is")
  (editor/reset (model :editor))
  (each c "//hello" (press model (string/from-bytes c)))
  (press model :enter)
  (check (= "//hello" (first (model :prompt-history))) (string/format "%q" (model :prompt-history))))

(deftest "tree at 50-111 columns: a stopped turn and a fork's note outlast the clock, which goes on every row first"
  (defn turn [id n ask parent head ending &named forks steers]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:06.300Z" n)
      "ending" ending "forks" forks "steers" steers})
  (defn call [id n]
    @{"kind" "tool_result" "turn_id" id "log_position" (inc (* 10 n)) "on_head_chain" true "tool_name" "bash"
      "tool_command" "sleep 5" "tool_call_id" (string "c" id) "depth" 0 "lanes" @[] "fork" false})
  (def entries @[(turn "a" 1 "say hi" nil false "completed")
                 (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :steers @["also say kiwi"]
                       :forks @[@{"session_id" "s-F" "title" "Forked try"}])
                 (call "b" 2)
                 (turn "c" 3 "Run sleep 8 then say done" "b" false "cancelled")
                 (call "c" 3)
                 (turn "d" 4 "Run sleep 3 then say done" "c" false "completed")
                 (turn "e" 5 "say ok" "d" true "completed")])
  (def rows (tree/tree-fold-rows (tree/tree-fold-index entries)))
  (defn row [id] (find |(and ($ :paint) (= id (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind]))) rows))
  (defn text [id w] (string/join (map |($ :text) (first (((row id) :paint) false w)))))
  (for w 40 112
    (def forked (text "b" w))
    (def stopped (text "c" w))
    (when (or (>= w 50) (string/find " AM" forked) (string/find " AM" stopped))
      (check (string/find "fork" forked) (string w ": the fork's note kept: " forked))
      (check (string/find "stopped" stopped) (string w ": the stopped word kept: " stopped)))))

(deftest "tree: from 60 to 111 columns a HEAD row that showed its chip keeps it, the calls column giving way first"
  (defn turn [id n ask parent head ending]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:04.100Z" n)
      "ending" ending})
  (def entries @[(turn "a" 1 "say hi" nil false "completed")
                 (turn "c" 3 "Run sleep 8 then say done" "a" true "cancelled")
                 @{"kind" "tool_result" "turn_id" "c" "log_position" 31 "on_head_chain" true "tool_name" "bash"
                   "tool_command" "sleep 8" "tool_call_id" "cc" "depth" 0 "lanes" @[] "fork" false}
                 (turn "d" 4 "Run sleep 3 then say done" "c" false "completed")])
  (def head (find |(and ($ :paint) (= "c" (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind])))
                  (tree/tree-fold-rows (tree/tree-fold-index entries))))
  (var shown nil)
  (for w 60 112
    (def text (string/join (map |($ :text) (first ((head :paint) false w)))))
    (if (string/find " HEAD " text) (unless shown (set shown w))
      (check (nil? shown) (string/format "%d columns lost the chip shown at %d: %s" w shown text)))))

(deftest "tree: a fork with no name of its own is counted, never named by the `Fork of' its parent's name gives it"
  (defn turn [id n ask parent head forks]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" (string/format "2026-08-03T11:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T11:5%d:06.300Z" n)
      "ending" "completed" "forks" forks})
  (defn note [title]
    (def rows (tree/tree-fold-rows (tree/tree-fold-index
                                     @[(turn "a" 1 "say hi" nil false nil)
                                       (turn "b" 2 "Run sleep 5 then say done" "a" true @[@{"session_id" "s-F" "title" title}])])))
    (def r (find |(and ($ :paint) (= "b" (get-in $ [:value :turn-id]))) rows))
    (seq [w :range [60 131]] (string/join (map |($ :text) (first ((r :paint) false w))))))
  (each text (note "Fork of Greeting experiments with a rather long session name that runs")
    (check (not (string/find "Fork of" text)) (string "no `Fork of' note: " text))
    (check (string/find "1 fork" text) (string "counted: " text)))
  (check (string/find "forked → Forked try" (last (note "Forked try"))) "a named fork still by name"))

(deftest "tree at 50-111 columns: a turn's words go only where its ask cut to twenty columns leaves them no room, the time's blank head counted"
  (defn turn [id n ask parent head ending &named forks steers]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T05:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T05:5%d:06.500Z" n)
      "ending" ending "forks" forks "steers" steers})
  (defn call [id n]
    @{"kind" "tool_result" "turn_id" id "log_position" (inc (* 10 n)) "on_head_chain" true "tool_name" "bash"
      "tool_command" "sleep 5" "tool_call_id" (string "c" id) "depth" 0 "lanes" @[] "fork" false})
  # The HEAD on a stopped turn that is a fork point too: two words.
  (def entries @[(turn "a" 1 "say hi" nil false "completed")
                 (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :steers @["also say ok after"]
                       :forks @[@{"session_id" "s-F" "title" "Fork of x"}])
                 (call "b" 2)
                 (turn "c" 3 "Run sleep 8 then say done" "b" true "cancelled" :forks @[@{"session_id" "s-G" "title" "Fork of x"}])
                 (call "c" 3)
                 (turn "d" 4 "say ok" "c" false "completed")])
  (def rows (tree/tree-fold-rows (tree/tree-fold-index entries)))
  (defn text [id w]
    (def r (find |(and ($ :paint) (= id (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind]))) rows))
    (string/join (map |($ :text) (first ((r :paint) (= id "c") w)))))
  (for w 50 112
    (def steered (text "b" w))
    (def stopped (text "c" w))
    (check (string/find "1 fork" steered) (string w ": the fork's note kept: " steered))
    (check (string/find "stopped" stopped) (string w ": the stopped word kept: " stopped))
    # Cut to twenty columns, the ask leaves the stopped row both its words
    # from 53 columns, the steered row its steer from 54.
    (when (>= w 53)
      (check (string/find "1 fork" stopped) (string w ": the stopped row's fork note kept: " stopped)))
    (when (>= w 54)
      (check (string/find "+1 steer" steered) (string w ": the steer note kept: " steered)))))

(deftest "tree: where the clock joins every row, no row loses a word or an ask it showed whole one column narrower"
  (defn turn [id n ask parent head ending &named forks steers]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T05:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T05:5%d:06.500Z" n)
      "ending" ending "forks" forks "steers" steers})
  (defn call [id n]
    @{"kind" "tool_result" "turn_id" id "log_position" (inc (* 10 n)) "on_head_chain" true "tool_name" "bash"
      "tool_command" "sleep 5" "tool_call_id" (string "c" id) "depth" 0 "lanes" @[] "fork" false})
  (each head ["c" "d"]
    (def rows (tree/tree-fold-rows (tree/tree-fold-index
                @[(turn "a" 1 "say hi" nil false "completed")
                  (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :steers @["also say ok after"]
                        :forks @[@{"session_id" "s-F" "title" "Fork of x"}])
                  (call "b" 2)
                  (turn "c" 3 "Run sleep 8 then say done" "b" (= head "c") "cancelled" :forks @[@{"session_id" "s-G" "title" "Fork of x"}])
                  (call "c" 3)
                  (turn "d" 4 "say ok" "c" (= head "d") "completed")])))
    (defn text [id w]
      (def r (find |(and ($ :paint) (= id (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind]))) rows))
      (string/join (map |($ :text) (first ((r :paint) (= id head) w)))))
    (var joined nil)
    (for w 50 112
      (when (and (string/find " AM" (text "b" w)) (not (string/find " AM" (text "b" (dec w)))))
        (set joined w)
        (each id ["b" "c"]
          (def before (text id (dec w)))
          (def after (text id w))
          (each word ["+1 steer" "stopped" "1 fork" "HEAD"]
            (when (string/find word before)
              (check (string/find word after) (string/format "HEAD on %s, %d: %q kept from %q" head w after before))))
          (when (string/find "then say done" before)
            (check (string/find "then say done" after) (string/format "HEAD on %s, %d: the ask still whole: %q" head w after))))))
    (check joined (string "HEAD on " head ": the clock joins"))))

(deftest "tree: a turn's moves on a narrow window never show less of a move's name one column wider"
  (def model (m/make-model :session-id "s-moves"))
  (frame/update model (msg/window-size 80 16))
  (tree/open-checkpoint-dialog model @{:turn-id "t2" :checkpoint-id "cp2" :file-change-count 2} (fn [&] nil))
  (def names ["Continue from this turn" "Rewind to before this message" "Rewind + code changes"])
  # (The first is the highlighted move: its `›' tells it from the summary.)
  (def leads ["› Continue" "Rewind to" "Rewind +"])
  # The columns of each name a row shows: its words up to the cut or the gap.
  (defn shown [w]
    (frame/update model (msg/window-size w 16))
    (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
    (seq [[name lead] :in (map tuple names leads)]
      (def row (find |(string/has-prefix? lead $) rows))
      (def label (string/triml (or row "") "› "))
      (def label (string/slice label 0 (or (string/find "  " label) (length label))))
      (def label (if (string/has-suffix? "…" label) (string/slice label 0 -4) label))
      (check (string/has-prefix? label name) (string/format "%d: %q is the start of %q" w label name))
      (length label)))
  (var was nil)
  (for w 30 61
    (def now (shown w))
    (when was
      (each i (range (length names))
        (check (>= (now i) (was i))
               (string/format "%d: %q shows %d columns, %d one column narrower" w (names i) (now i) (was i)))))
    (set was now))
  (check (= (length "Continue from this turn") ((shown 40) 0)) "40: the first move's name whole"))

(deftest "tree at 50-60 columns: a stopped turn keeps its word where the time's blank head leaves room for it"
  (defn turn [id n ask parent head ending &named forks steers]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" true "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T05:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T05:5%d:04.000Z" n)
      "ending" ending "forks" forks "steers" steers})
  (defn call [id n]
    @{"kind" "tool_result" "turn_id" id "log_position" (inc (* 10 n)) "on_head_chain" true "tool_name" "bash"
      "tool_command" "sleep 5" "tool_call_id" (string "c" id) "depth" 0 "lanes" @[] "fork" false})
  (def entries @[(turn "a" 1 "say hi" nil false "completed")
                 (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :steers @["also say ok after"]
                       :forks @[@{"session_id" "s-F" "title" "Fork of x"}])
                 (call "b" 2)
                 (turn "c" 3 "Run sleep 8 then say done" "b" false "cancelled")
                 (call "c" 3)
                 (turn "d" 4 "say ok" "c" true "completed")])
  (stub-gateway @{base [200 @{"checkpoints" entries}]})
  (for w 50 61
    (def model (frame-model w 20))
    (commands/execute-slash-command model "/tree")
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def forked (or (find |(string/find "Run sleep 5" $) rows) ""))
    (def stopped (or (find |(string/find "Run sleep 8" $) rows) ""))
    (check (string/find "1 fork" forked) (string/format "%d: the fork's note kept: %q" w forked))
    (when (>= w 51)
      (check (string/find "stopped" stopped) (string/format "%d: the stopped word kept: %q" w stopped)))))

(deftest "tree: where every row has given up its time, a turn keeps its words in the room the time leaves"
  (defn turn [id n ask parent head ending &named forks depth secs]
    @{"kind" "user_message" "turn_id" id "log_position" (* 10 n) "on_head_chain" (not depth) "is_head" head
      "turn_number" n "prompt" ask "parent_turn_id" (or parent :null) "depth" (or depth 0) "lanes" @[] "fork" (truthy? depth)
      "checkpoint_id" (string "cp" id)
      "started_at" (string/format "2026-08-03T05:5%d:00.000Z" n) "ended_at" (string/format "2026-08-03T05:5%d:0%s" n (or secs "4.100Z"))
      "ending" ending "forks" forks})
  (defn call [id n]
    @{"kind" "tool_result" "turn_id" id "log_position" (inc (* 10 n)) "on_head_chain" true "tool_name" "bash"
      "tool_command" "sleep 5" "tool_call_id" (string "c" id) "depth" 0 "lanes" @[] "fork" false})
  (def rows (tree/tree-fold-rows (tree/tree-fold-index
              @[(turn "a" 1 "say hi" nil false "completed" :secs "1.000Z")
                (turn "b" 2 "Run sleep 5 then say done" "a" false "completed" :secs "6.300Z")
                (call "b" 2)
                (turn "c" 3 "Run sleep 8 then say done" "b" true "cancelled")
                (call "c" 3)
                (turn "d" 4 "say ok" "b" false "completed" :depth 1 :secs "0.400Z")
                (turn "e" 5 "Run sleep six now" "d" false "cancelled" :depth 1 :secs "5.800Z")
                (call "e" 5)])))
  (defn text [id w]
    (def r (find |(and ($ :paint) (= id (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind]))) rows))
    (string/join (map |($ :text) (first ((r :paint) false w)))))
  (for w 36 41
    (def short (text "e" w))
    (check (not (string/find "5.8s" short)) (string w ": every row's time gone: " short))
    (check (string/find "Run sleep six now" short) (string w ": the ask whole: " short))
    (check (string/find "stopped " short) (string/format "%d: the stopped word kept, one blank after it: %q" w short)))
  # The long ask cut to twenty columns leaves its word room once the time has gone.
  (check (string/find "Run sleep 8 then say…  stopped" (text "c" 40)) (text "c" 40)))

(deftest "tree: the header says how many turns lead up to HEAD, the count the sessions list gives, where the tree holds more"
  (defn turn [id n parent head chain]
    @{"kind" "user_message" "turn_id" id "log_position" n "on_head_chain" chain "is_head" head
      "turn_number" n "prompt" (string "ask " id) "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
      "started_at" "2026-08-03T12:00:00.000Z" "ended_at" "2026-08-03T12:00:01.000Z" "ending" "completed"})
  # Five turns: two on a branch left behind, three up to the head.
  (def branched (tree/tree-fold-index @[(turn "a" 1 nil false true) (turn "b" 2 "a" false true)
                                        (turn "c" 3 "b" false false) (turn "d" 4 "c" false false)
                                        (turn "e" 5 "b" true true)]))
  (def ctx (tree/tree-fold-context branched))
  (check (string/has-prefix? " 5 turns · 3 up to HEAD · " ctx) (string "the turns up to HEAD said: " ctx))
  # A tree on one line up to its head says no more than its turns.
  (def linear (tree/tree-fold-index @[(turn "a" 1 nil false true) (turn "b" 2 "a" true true)]))
  (check (not (string/find "HEAD" (tree/tree-fold-context linear))) (tree/tree-fold-context linear)))

(deftest "a long rewind status on a narrow window gives way to /redo, the way back, which stays in view"
  (def was commands/lane-call)
  (def model (frame-model 40 16))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  # A steered turn rewound, a file the restore left alone: the long sentence.
  (set commands/lane-call (fn [model cmd then & _]
                            (then model @{"status" "accepted"
                                          "response" @{"undone_prompt" "Run sleep 4 then say done." "undone_steers" @["Also say green after."]
                                                       "conflicts" 1 "redo_available" true "turn_id" "t1"}})))
  (commands/execute-slash-command model "/undo")
  (set commands/lane-call was)
  (def shown (screen))
  (check (string/find "/redo brings the turn back" shown) shown)
  (check (not (string/find "more line" shown)) shown)
  (check (= "Run sleep 4 then say done.\nAlso say green after." (editor/value (model :editor))) "the draft is back")
  # Wider, the whole sentence shows again.
  (frame/update model (msg/window-size 120 40))
  (def wide ((get-in model [:composer-status :fit]) model))
  (check (= "Rewound: your prompt and what you added as it ran are back in the composer · 1 file left alone: changed outside this session · /redo brings the turn back" wide) wide))

(deftest "tree: /tree opened while a turn runs reads the tree again when the turn ends, the highlight kept"
  (def running (array ;(map |(table/clone $) listing)))
  (put (running 3) "ended_at" :null)
  (put (running 3) "ending" :null)
  (def routes @{base [200 @{"checkpoints" running}]})
  (def asked (stub-gateway routes))
  (def model (frame-model))
  (put model :turn-in-flight true)
  (commands/execute-slash-command model "/tree")
  (def d (dialog/current model))
  (def row-of |(uitext/strip-escapes (find (fn [l] (string/find "second ask" l)) (frame/compose-frame model))))
  (check (string/find " running " (row-of)) (string "the running turn reads running: " (row-of)))
  (press model :up)
  (check (= "t1" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])))
  (put routes base [200 @{"checkpoints" listing}])
  (frame/fold-event model @{"type" "turn.completed" "payload" @{} "metadata" @{"turn_id" "t2" "occurred_at" "2026-08-03T12:00:40Z"}})
  (check (= d (dialog/current model)) "still open")
  (check (= 2 (count |(= base $) (asked :paths))) "the tree read again")
  (check (not (string/find " running " (row-of))) (string "the ended turn no longer reads running: " (row-of)))
  (check (= "t1" (get-in (dialog/picker-highlighted-row d) [:value :turn-id])) "the highlight stays on its turn"))

(deftest "tree: the turn in flight reads running, as the transcript says; one that never ended and runs no more reads unfinished"
  (def running (array ;(map |(table/clone $) listing)))
  (put (running 3) "ended_at" :null)
  (put (running 3) "ending" :null)
  (stub-gateway @{base [200 @{"checkpoints" running}]})
  (defn row-in [model] (uitext/strip-escapes (find (fn [l] (string/find "second ask" l)) (frame/compose-frame model))))
  (def live (frame-model))
  (put live :turn-in-flight "t2")
  (commands/execute-slash-command live "/tree")
  (check (string/find " running " (row-in live)) (string "the turn the frame runs: " (row-in live)))
  (check (not (string/find " open " (row-in live))) (row-in live))
  (def idle (frame-model))
  (commands/execute-slash-command idle "/tree")
  (check (string/find " unfinished " (row-in idle)) (string "no turn runs: " (row-in idle)))
  (check (not (string/find " running " (row-in idle))) (row-in idle)))

(deftest "a kept fork moved back to its fork point is named again by the next prompt sent, as the sessions list names it"
  (def was commands/lane-call)
  (set commands/lane-call
       (fn [model cmd then & _]
         (if (= "admin" (cmd "type"))
           (then model @{"status" "accepted" "response" @{"value" "{\"session_id\":\"s-tree\",\"title\":\"Fork of Count from 1 to 40\"}"}})
           (then model @{"status" "accepted" "response" @{"turn_id" "t1"}}))))
  (def model (frame-model))
  (put model :replay-fork @{:turns 1})
  (put model :session-label "say hi")
  (commands/execute-slash-command model "/undo")
  (set commands/lane-call was)
  (check (= "Fork of Count from 1 to 40" (paint/session-display-title model nil)) (paint/session-display-title model nil))
  (history/replace-composer-text model "say ok")
  (frame/submit model)
  (check (= "say ok" (paint/session-display-title model nil))
         (string "the header names the fork by its new first prompt: " (paint/session-display-title model nil))))

(deftest "tree: a rewind onto another branch promises no /redo, and names the turns that join the head's line"
  (defn turn [id at parent on-chain & kvs]
    (merge @{"kind" "user_message" "turn_id" id "log_position" at "turn_number" at "on_head_chain" on-chain
             "prompt" (string "ask " id) "parent_turn_id" (or parent :null)} (table ;kvs)))
  (def state (tree/tree-fold-index
               @[(turn "t1" 1 nil true) (turn "a" 2 "t1" true) (turn "a2" 3 "a" true "is_head" true)
                 (turn "b" 4 "t1" false) (turn "c" 5 "b" false) (turn "d" 6 "c" false)]))
  (defn said [id]
    (string/join (map |(string/join (map (fn [x] (x :text)) $)) (tree/tree-move-rows state @{:turn-id id} {:move :rewind} 400)) ""))
  (check (= "Rewind to before turn 5, files kept: its ask returns to the composer; 2 turns stay as a branch in /tree; 1 turn joins the head line."
            (said "c")) (said "c"))
  (check (string/find "; 2 turns stay as a branch in /tree; 2 turns join the head line." (said "d")) (said "d"))
  # Its parent on the head's own line: /redo returns from there.
  (check (= "Rewind to before turn 4, files kept: its ask returns to the composer; 2 turns leave the head line (/redo brings them back)."
            (said "b")) (said "b"))
  (check (string/find "; 1 turn leaves the head line (/redo brings it back)." (said "a2")) (said "a2")))

(deftest "tree: a turn begun from the session's start never stands right under another line's last turn"
  (defn turn [id pos parent chain & more]
    (merge @{"kind" "user_message" "turn_id" id "log_position" pos "on_head_chain" chain "is_head" false
             "turn_number" pos "prompt" (string "ask " id) "parent_turn_id" (or parent :null) "depth" 0 "lanes" @[] "fork" false
             "started_at" (string/format "2026-08-03T12:%02d:00.000Z" pos) "ended_at" (string/format "2026-08-03T12:%02d:05.000Z" pos)
             "ending" "completed"}
           (table ;more)))
  (defn drawn [entries]
    (def state (tree/tree-fold-index entries))
    (seq [[i n] :pairs (state :nodes)] (string/join (texts (tree/metro-cells (state :layout) i n :head "head")))))
  # Two turns, then /undo to the start and a new prompt, twice, then the head.
  (def cells (drawn @[(turn "a" 1 nil false) (turn "b" 2 "a" false) (turn "c" 3 nil false) (turn "d" 4 nil false)
                      (turn "head" 5 nil true "is_head" true)]))
  (check (deep= @["  ○   " "  ○   " "    ○ " "  ○   " "◉     "] cells) (string/format "%q" cells))
  # A branch with a turn-off of its own still takes the lane just freed.
  (def forked (drawn @[(turn "a" 1 nil false) (turn "b" 2 nil true) (turn "c" 3 "b" false) (turn "head" 4 "b" true "is_head" true)]))
  (check (deep= @["  ○ " "●─╮ " "│ ○ " "◉   "] forked) (string/format "%q" forked)))

(deftest "a move forward in /tree says /redo goes further, one onto another branch that /tree goes back"
  (def model (frame-model))
  (check (= "Moved to that turn · files left as they are · /redo goes further forward"
            (navigated-said model {"target_turn_id" "t1" "boundary" "turn" "restore_files" false}
                            @{"response" @{"redone_turns" 1 "redo_available" true}}))
         "forward from a rewound start: /redo has an older rewind's turns")
  (check (= "Redone: the turn is back" (navigated-said model {"direction" "redo"} @{"response" @{"redone_turns" 1}}))
         "and the /redo after it leads back to no branch")
  (check (= "Moved to that turn · files left as they are"
            (navigated-said model {"target_turn_id" "t2" "boundary" "turn" "restore_files" false}
                            @{"response" @{"redone_turns" 1}}))
         "forward to the last turn: nothing further, nothing left")
  (check (= "Rewound: your prompt is back in the composer · files left as they are · /tree goes back to the branch you left"
            (navigated-said model {"target_turn_id" "t3" "boundary" "user_message" "restore_files" false}
                            @{"response" @{"undone_prompt" "say red" "undone_turns" 2}}))
         "onto another branch: no /redo, so /tree is the way back"))

(deftest "tree: a call further along the head's own line says the move goes forward, not that a branch is left"
  (stub-gateway @{})
  (def model (frame-model))
  (defn turn [id parent on-chain head]
    @{"kind" "user_message" "turn_id" id "parent_turn_id" (or parent :null) "on_head_chain" on-chain "is_head" head
      "prompt" (string "say " id) "log_position" 1 "started_at" "2026-12-14T11:18:00.000Z" "ending" "completed"})
  (defn said [listing id]
    (tree/tree-select model (tree/tree-fold-index listing) @{:kind "tool_result" :turn-id id :on-chain false})
    ((dialog/current model) :subtitle))
  (def forward @[(turn "f1" nil true true) (turn "f2" "f1" false false) (turn "f3" "f2" false false)])
  (check (= "Move the session forward to this call's turn; 2 turns join the head line" (said forward "f3")) (said forward "f3"))
  # At the session's start no turn is left either.
  (def start @[(turn "f1" nil false false) (turn "f2" "f1" false false)])
  (check (= "Move the session forward to this call's turn; 1 turn joins the head line" (said start "f1")) (said start "f1"))
  # A turn on another line still leaves one.
  (def aside @[(turn "f1" nil true false) (turn "f2" "f1" true true) (turn "f3" "f1" false false)])
  (check (string/find "stays as a branch" (said aside "f3")) (said aside "f3")))

(deftest "a stray Space in a list leaves the highlight on the row it opened on"
  (def model (m/make-model :session-id "s-space"))
  (frame/update model (msg/window-size 100 30))
  (def d (dialog/open-picker-dialog model "Session tree"
                                    (map |(dialog/picker-row :label $ :value $) ["say one" "say two" "say three"])
                                    (fn [&] nil) :searchable true))
  (dialog/picker-reseat-selection d "say three")
  (defn on [] (dialog/picker-highlighted-value d))
  (defn key [code &opt mod] (frame/update model (msg/key code :text (if (string? code) code "") :mod (or mod 0))))
  (key " ")
  (check (= "say three" (on)) (string "Space: " (on)))
  (key "u" msg/mod-ctrl)
  (check (= "say three" (on)) (string "ctrl+u after it: " (on)))
  (each c ["t" "w" "o"] (key c))
  (check (= "say two" (on)) "a search still seats its best match")
  (key " ")
  (check (= "say two" (on)) (string "a Space after a word: " (on)))
  (key "u" msg/mod-ctrl)
  (check (= "say two" (on)) "a cleared search stays on what it found"))

(deftest "tree: opened while disconnected it says why it could not be read, tries again on Enter, and fills"
  (def was tree/http-get)
  (var reply [0 @{}])
  (var asked 0)
  (set tree/http-get (fn [model path then] (++ asked) (then model reply)))
  (defer (set tree/http-get was)
    (def model (frame-model 100 30))
    (commands/execute-slash-command model "/tree")
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find "Could not read the tree: not connected: try again once reconnected" (screen)) (screen))
    (check (string/find "enter  try again" (screen)) (screen))
    (frame/update model @{:type :tick})
    (press model :right)
    (press model :enter)
    (check (= 2 asked) (string "Enter asks again: " asked))
    (set reply [500 @{}])
    (press model :enter)
    (check (string/find "Could not read the tree: the gateway answered 500" (screen)) (screen))
    (set reply [200 @{"checkpoints" listing}])
    (frame/update model @{:type :gateway-reattached})
    (def d (dialog/current model))
    (check (= 3 (length (turn-rows d))) (string/format "%j" (labels d)))
    # Read once, what it shows outlasts a later outage.
    (set reply [0 @{}])
    ((d :refresh) model)
    (check (= 3 (length (turn-rows d))) (string/format "%j" (labels d)))
    (press model :escape)))

(finish)
