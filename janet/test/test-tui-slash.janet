# test-tui-slash.janet -- the full-screen TUI's slash commands, dialogs and
# sheets: the catalog's parse, aliases, suggestions and argument gate, the
# dropdown under the composer, Enter's dispatch, the help dialog and its
# search, the Answer picker, and the /cells, /generations and /settings
# sheets over a stubbed control surface; the footer's nodecode.ai badge,
# /account's slabs and /usage's tabs over a stubbed account read.  Cases follow upstream
# test/tui/slash-test.lisp, bare-sheets-test.lisp, cells-sheet-test.lisp,
# generations-test.lisp and settings-sheet-test.lisp where the Janet port
# carries the same claim.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/paths)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/generations)
(import /nodecode/term/message :as msg)
(import /nodecode/term/program)
(import /nodecode/tui/theme)
(import /nodecode/tui/themes)
(import /nodecode/tui/history)
(import /nodecode/tui/editor)
(import /nodecode/tui/composer)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/sheet)
(import /nodecode/tui/slash)
(import /nodecode/tui/keys)
(import /nodecode/tui/commands)
(import /nodecode/tui/home-commands :as home)
(import /nodecode/tui/connection)
(import /nodecode/tui/cells-sheet)
(import /nodecode/tui/settings-sheet)
(import /nodecode/tui/models)
(import /nodecode/tui/account-meter)
(import /nodecode/usage)
(import /nodecode/tui/usage-dialog)
(import /nodecode/tui/mouse)
(import /nodecode/ui/text)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/tui/transcript/ingest :as ig)
(import /nodecode/tui/paint)
(import /nodecode/tui/gateway :as gw)

(def home (scratch-home "tui-slash"))
(os/setenv "HOME" home)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(defn frame-model [&opt w h]
  (def model (m/make-model :session-id "s-slash"))
  (frame/update model (msg/window-size (or w 80) (or h 24)))
  model)
(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn type-string [model text] (each c text (press model (string/from-bytes c))))
(defn composer-value [model] (editor/value (model :editor)))
(defn status-said [model] (get-in model [:composer-status :text] ""))
(defn rows-carry? [rows text] (some |(string/find text (text/strip-escapes $)) rows))
(defn names [entries] (map |($ :name) entries))
(defn sheet-rows [model]
  (frame/compose-frame model)
  (def d (dialog/current model))
  # The words only: under :none the rows keep their bold and dim.
  (if (and d (d :layout)) (map text/strip-escapes ((d :layout) 0)) @[]))

# ------------------------------------------------------------ the catalog

(deftest "slash: parse splits the name from its arguments"
  (check (deep= ["themes" "Dracula" "themes"] (slash/parse-slash-input "/themes Dracula")) "args keep their case")
  (check (deep= ["help" "" "HELP"] (slash/parse-slash-input "  /HELP  ")) "the name lowercases, as typed kept, padding goes")
  (check (nil? (slash/parse-slash-input "hello /world")) "prose is no command")
  (check (not (slash/slash-input? "hello")))
  (check (slash/slash-input? "  /evict") "padded input is a command"))

(deftest "slash: an alias resolves to its entry"
  (check (= "exit" ((slash/find-command "quit") :name)))
  (check (= "evict" ((slash/find-command "compact") :name)))
  (check (= "sessions" ((slash/find-command "agents") :name)))
  (check (nil? (slash/find-command "nonesuch")) "unknown names miss"))

(deftest "slash: suggestions filter by prefix"
  (check (= (length slash/slash-catalog) (length (slash/suggestions "/"))) "a bare slash lists every command")
  (check (deep= @["themes" "think"] (names (slash/suggestions "/th"))) "/th matches themes and think")
  (check (deep= @["themes"] (names (slash/suggestions "/the"))))
  (check (deep= @["exit"] (names (slash/suggestions "/qu"))) "/qu matches the exit alias")
  (check (nil? (slash/suggestions "/themes ")) "a blank closes the dropdown")
  (check (empty? (slash/suggestions "/zz")) "no match, no rows")
  (check (nil? (slash/suggestions "hello")) "prose never suggests")
  (check (= "setup" ((first (slash/suggestions "/setup")) :name)) "a whole name leads"))

(deftest "slash: the no-arguments gate"
  (check (nil? (slash/no-args-guard "think" "")))
  (def setup-usage (string "Usage: /setup · " ((slash/find-command "setup") :description)))
  (check (string/has-prefix? "Usage: /think [EFFORT] · " (slash/no-args-guard "think" "help")) "the usage says what it takes and does")
  (check (= (slash/no-args-guard "think" "help") (slash/no-args-guard "think" "HELP")) "help is case-insensitive")
  (check (= setup-usage (slash/no-args-guard "setup" "--help")))
  (check (= "/setup takes no argument; /setup alone opens it" (slash/no-args-guard "setup" "now")))
  (check (= "/fork takes no argument; /fork alone forks here" (slash/no-args-guard "fork" "now")) "an action says what it does")
  (check (= "/undo takes no argument; /undo alone rewinds the last turn" (slash/no-args-guard "undo" "2")))
  (check (= "/new takes no argument; /new alone starts a fresh session" (slash/no-args-guard "new" "x")) "an alias, its command's verb")
  (def model (frame-model))
  (frame/run-slash model "/setup help")
  (check (= setup-usage (status-said model)) "the dispatch applies the gate")
  (check (nil? (dialog/current model)) "and opens nothing"))

(deftest "slash: a gateway's cell commands join the catalog"
  (slash/set-gateway-commands [{"name" "web" "description" "Search the web"}])
  (check (= "web" ((slash/find-command "web") :name)))
  (check (index-of "web" (names (slash/suggestions "/we"))))
  (slash/set-gateway-commands []))

# ------------------------------------------------------------ the dropdown

(deftest "slash: the dropdown docks under the composer and completes"
  (def model (frame-model 80 24))
  (type-string model "/the")
  (def rows (frame/compose-frame model))
  (check (= 24 (length rows)) "exactly the window's rows")
  (check (rows-carry? rows "/themes") "the match is listed")
  (check (not (rows-carry? rows "/help")) "a miss is not")
  (editor/reset (model :editor))
  (check (not (rows-carry? (frame/compose-frame model) "/themes")) "an empty composer drops it")
  (type-string model "/")
  (press model :down)
  (check (= 1 (model :suggestion-selection)) "Down moves the highlight")
  (press model :up) (press model :up)
  (check (= (dec (length slash/slash-catalog)) (model :suggestion-selection)) "Up wraps")
  (press model :home)
  (check (= 0 (model :suggestion-selection)) "Home: the first row")
  (check (= "/" (composer-value model)) "the caret stays after the slash")
  (press model :page-down)
  (check (= composer/dropdown-max-rows (model :suggestion-selection)) "PgDn: a page down")
  (press model :page-up) (press model :page-up)
  (check (= 0 (model :suggestion-selection)) "PgUp stops at the top")
  (press model :end)
  (check (= (dec (length slash/slash-catalog)) (model :suggestion-selection)) "End: the last row")
  (press model :down) (press model :down)
  (press model :tab)
  (def second-name (string "/" ((slash/slash-catalog 1) :name)))
  (check (= second-name (composer-value model)) "Tab writes the name alone")
  (check (= second-name (string "/" (((composer/selected-suggestion model) :entry) :name))) "the dropdown stays on it"))

(deftest "slash: Enter runs the dropdown's row, an unknown name keeps the text"
  (def model (frame-model))
  (type-string model "/he")
  (press model :enter)
  (check (string/has-prefix? "Shortcuts" ((dialog/current model) :title)) "/he runs the highlighted /help")
  (check (= "" (composer-value model)) "the composer empties")
  (def model (frame-model))
  (type-string model "/frobnicate now")
  (press model :enter)
  (check (string/find "Unknown command /frobnicate" (status-said model)))
  (check (= "/frobnicate now" (composer-value model)) "the text stays to fix"))

# ------------------------------------------------------------ dialogs

(deftest "dialog: the caret parks in a docked panel the frame it opens or moves"
  (def model (frame-model 100 30))
  (frame/compose-frame model)
  (commands/open-help-dialog model)
  (frame/compose-frame model)
  (def opened (model :parked-cursor))
  (check opened "the first frame of the panel parks the caret in its search line")
  (def below-top (and opened (- (opened 1) (model :panel-top))))
  (frame/compose-frame model)
  (check (deep= opened (model :parked-cursor)) "where the next frame has it")
  (frame/update model (msg/window-size 100 34))
  (frame/compose-frame model)
  (check (= below-top (- ((model :parked-cursor) 1) (model :panel-top))) "a taller window moves it with the panel, at once"))

(deftest "dialog: a tall docked panel in a short window takes the transcript's rows, not the header"
  (def model (frame-model 60 20))
  (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1"}})
  (def st (model :state))
  (ig/apply-event st (ev "turn.input_committed" {"content" "Reply with only ok" "disposition" "started" "role" "user"}))
  (ig/apply-event st (ev "turn.started" {}))
  (ig/apply-event st (ev "turn.completed" {"text" "ok"}))
  (put model :session-title "Header title")
  (frame/render-state model)
  (commands/open-help-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (= 20 (length rows)))
  (check (rows-carry? rows "Header title") "the header stays")
  (check (not (rows-carry? rows "Worked for")) "the transcript gave its rows")
  (check (rows-carry? rows "Shortcuts") "the panel shows"))

(deftest "dialog: Enter on a command in /help runs it"
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  (def d (dialog/current model))
  (put d :selection (find-index |(= "/details" ($ :label)) (dialog/picker-visible-rows d)))
  (press model :enter)
  (check (= "Transcript view" ((dialog/current model) :title)) "/details opened its picker")
  (press model :escape)
  (commands/open-help-dialog model)
  (def d2 (dialog/current model))
  (put d2 :selection (find-index |(= "Ctrl+C" ($ :label)) (dialog/picker-visible-rows d2)))
  (check (string/has-prefix? "enter/→ read" ((d2 :hint-for) d2)) ((d2 :hint-for) d2))
  (press model :enter)
  # A key's row reads how to press it on its own page, wrapped, not in a
  # one-row status cut short; Esc goes back to Help.
  (def page (dialog/current model))
  (check (and page (= "Ctrl+C" (page :title))) (string/format "a key's row opens its page: %j" (and page (page :title))))
  (check (find |(string/has-prefix? "Press Ctrl+C: " (or ($ :label) "")) (page :rows)) "which says which key to press")
  (press model :escape)
  (check (= d2 (dialog/current model)) "Esc goes back to Help"))

(deftest "dialog: Ctrl+R history lists a prompt sent twice once"
  (def model (frame-model 100 30))
  (put model :history-loaded true)
  (put model :prompt-history @["/models" "/models" "fix it" "/models"])
  (commands/open-prompt-history-dialog model)
  (def d (dialog/current model))
  (check (deep= @["/models" "fix it"] (map |($ :label) (dialog/picker-visible-rows d))) "newest place kept")
  (check (= "History (2)" (d :title)))
  (press model :escape)
  (put model :prompt-history @["/history" "fix it"])
  (commands/open-prompt-history-dialog model)
  (check (deep= @["fix it"] (map |($ :label) (dialog/picker-visible-rows (dialog/current model)))) "the /history that opened it is not listed")
  (press model :escape))

(deftest "dialog: a Ctrl+R pick over a draft keeps the draft, first in the list"
  (def model (frame-model 100 30))
  (put model :history-loaded true)
  (put model :prompt-history @["fix it"])
  (type-string model "half a thought")
  (commands/open-prompt-history-dialog model)
  (press model :enter)
  (check (= "fix it" (editor/value (model :editor))) "the pick is in the composer")
  (check (= "half a thought" (first (model :prompt-history))) "the draft is kept")
  (check (= "Your draft is kept: ctrl+r lists it first" ((composer/active-status model) :text)) "and the status says so over the pick")
  (commands/open-prompt-history-dialog model)
  (press model :enter)
  (check (= "half a thought" (editor/value (model :editor))) "the next ctrl+r brings it back"))

(deftest "slash: a command that takes no arguments, given some, keeps the line to fix"
  (def model (frame-model 100 30))
  (type-string model "/redo now")
  (press model :enter)
  (check (= "/redo now" (editor/value (model :editor))) "the line stays")
  (check (string/find "takes no argument" ((composer/active-status model) :text)) "and the refusal shows"))

(deftest "dialog: /help finds a command by its alias"
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  (type-string model "effort")
  (def visible (map |($ :value) (dialog/picker-visible-rows (dialog/current model))))
  (check (index-of "/think" visible) "effort finds /think")
  (press model :escape))

(deftest "dialog: a short window keeps a docked list in view, and a taller one never shows fewer rows"
  (var last-count 0)
  (each h [12 13 14 16 19 20 21 24]
    (def model (frame-model 80 h))
    (dialog/open-picker-dialog model "Things" (seq [i :range [0 20]] (dialog/picker-row :label (string "item" i) :value i))
                               (fn [&] nil) :searchable true :search-placeholder "Type to search…"
                               :footer-hints [["enter" "open"] ["esc" "close"]])
    (def rows (frame/compose-frame model))
    (def n (length (filter |(string/find "item" (mouse/plain-frame-row $)) rows)))
    (check (= h (length rows)) (string h " rows: the frame fits"))
    (check (>= n 4) (string h " rows: four list rows at least"))
    (check (>= n last-count) (string h " rows: no fewer than a shorter window"))
    (check (rows-carry? rows "esc") (string h " rows: the keys stay"))
    (set last-count n)
    (press model :escape)))

(deftest "dialog: a panel over the home screen leaves the mark whole or none of it"
  (each h [20 24 28 30 32 36 40]
    (def model (frame-model 120 h))
    (commands/open-help-dialog model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def top (take-while |(not (string/find "Shortcuts" $)) rows))
    (def marked (length (filter |(peg/find ~(set "▄▀█") $) top)))
    (check (index-of marked [0 3]) (string h " rows: " marked " mark rows above the panel"))
    (press model :escape)))

(deftest "dialog: over the landing screen, rows the mark cannot use go to the list"
  (each [w h] [[80 24] [60 16] [120 30]]
    (def model (frame-model w h))
    (commands/open-help-dialog model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def top (take-while |(not (string/find "Shortcuts" $)) rows))
    (check (<= (length top) 2) (string w "x" h ": " (length top) " rows above the panel"))
    (press model :escape)))

(deftest "dialog: /help's names column fits most names, a long chord runs on"
  (def model (frame-model 80 24))
  (commands/open-help-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "Browse the session tree: continue from a turn") "a description gets the room at 80 columns")
  (def d (dialog/current model))
  (def chord (find |(string/find "Ctrl+Shift+C" (or ($ :label) "")) (d :rows)))
  (when chord
    (def t (string ;(map |($ :text) (dialog/dialog-entry-segs chord false :room 70 :columns @[0 10 0 true]))))
    (check (string/find "Ctrl+Shift+C  Copy" t) t))
  # A name over the column keeps whole; its description is what gets cut.
  (def long (dialog/picker-row :label "/generations" :detail (string/repeat "the history of this organism " 4)))
  (def t (string ;(map |($ :text) (dialog/dialog-entry-segs long false :room 70 :columns @[0 10 0 true]))))
  (check (string/find "/generations  the history" t) t)
  (press model :escape))

(deftest "dialog: a tab switched back to seats on the row the picker names"
  (def model (frame-model 100 30))
  (def d (dialog/open-picker-dialog model "Models" (seq [i :range [0 6]] (dialog/picker-row :label (string "m" i) :value i))
                                    (fn [&] nil) :tabs [@{:label "Main" :value nil} @{:label "Other" :value nil}]))
  (put d :seat-value (fn [d] (when (= 0 (d :tab)) 4)))
  (press model :tab)
  (check (= 0 (d :selection)) "another tab: the top")
  (press model :tab)
  (check (= 4 ((dialog/picker-highlighted-row d) :value)) "back: the named row")
  (press model :escape))

(deftest "dialog: with 16 colours the cursor row carries a caret, in pickers and sheets"
  (theme/set-color-profile! :ansi)
  (def model (frame-model 100 30))
  (dialog/open-picker-dialog model "Things" (seq [i :range [0 4]] (dialog/picker-row :label (string "item" i) :value i)) (fn [&] nil))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (some |(string/find "› item0" $) rows) "the picker's row")
  (press model :escape)
  (sheet/open-list-sheet model "Sheet" @[@{:label "alpha"} @{:label "beta"}] (fn [item] @[]) [])
  (check (some |(string/find "›alpha" (text/strip-escapes $)) (sheet-rows model)) "the sheet's row")
  (press model :escape)
  (theme/set-color-profile! :none))

(deftest "dialog: Enter over a search that matches nothing keeps the list and the search"
  (def model (frame-model 100 30))
  (def picked @[])
  (dialog/open-picker-dialog model "Things" @[@{:label "alpha" :value "a"}] (fn [model v] (array/push picked v) nil)
                             :searchable true)
  (type-string model "zzz")
  (press model :enter)
  (check (dialog/current model) "still open")
  (check (= "zzz" ((dialog/current model) :search)) "the search kept")
  (check (empty? picked) "nothing taken")
  (press model :escape) (press model :escape))

(deftest "dialog: an empty list's footer leaves out the keys that act on a row"
  (def model (frame-model 100 30))
  (dialog/open-picker-dialog model "Changes (0)" @[] (fn [model v] nil)
                             :empty-label "No call has changed a file yet."
                             :footer-hints [["enter" "open"] ["→" "calls"] ["esc" "close"] ["n" "new"]])
  (def rows (frame/compose-frame model))
  (check (rows-carry? rows "esc") "esc still closes")
  (check (rows-carry? rows "new") "a key that needs no row stays")
  (check (not (rows-carry? rows "calls")) "→ calls is left out")
  (check (not (rows-carry? rows " open")) "enter open too")
  (press model :escape))

(deftest "dialog: /help covers the catalog and searches"
  (def model (frame-model 100 30))
  (def labels (map |($ :label) (commands/help-dialog-rows model)))
  (each e slash/slash-catalog
    (check (index-of (slash/command-label e) labels) (string "help lists /" (e :name))))
  (check (index-of "Ctrl+C" labels) "help names ctrl+c")
  (commands/open-help-dialog model)
  (check (rows-carry? (frame/compose-frame model) "Shortcuts") "the dialog is titled")
  (type-string model "gener")
  (def visible (map |($ :label) (dialog/picker-visible-rows (dialog/current model))))
  (check (= "/generations" (first visible)) "a query narrows the list")
  (check (rows-carry? (frame/compose-frame model) (string "Shortcuts (" (length visible) " of " (length labels) ")"))
         "the title counts what the query keeps")
  (press model :escape)
  (check (dialog/current model) "Esc first clears the query")
  (press model :escape)
  (check (nil? (dialog/current model)) "then closes"))

(deftest "slash menu: a setting's command leads with its value now"
  (def model (frame-model 100 30))
  (put model :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "medium"})
  (type-string model "/mod")
  (def row (find |(= "models" (get-in $ [:entry :name])) (composer/composer-suggestions model)))
  (check (string/has-prefix? "claude-sonnet-5-5 · " (row :detail)) (row :detail))
  (editor/reset (model :editor))
  (type-string model "/thi")
  (def row (find |(= "think" (get-in $ [:entry :name])) (composer/composer-suggestions model)))
  (check (string/has-prefix? "medium · " (row :detail)) (row :detail))
  (editor/reset (model :editor)))

(deftest "dialog: /help finds Esc and says which keys want an empty prompt"
  (def model (frame-model 100 30))
  (def rows (commands/help-dialog-rows model))
  (check (find |(= "Esc" ($ :label)) rows) "Esc has a row")
  (check (string/find "(empty prompt)" ((find |(string/find "Ctrl+P" ($ :label)) rows) :detail))
         "ctrl+p says it wants an empty prompt")
  (type-string model "draft")
  (frame/update model (msg/key "p" :mod msg/mod-ctrl))
  (check (= "draft" (editor/value (model :editor))) "the draft is kept")
  (check (rows-carry? (frame/compose-frame model) "Clear the draft to open commands") "ctrl+p over a draft says why"))

(deftest "dialog: /changes lists the files the calls changed, Right their calls, Esc back"
  (def was-openable commands/files-openable?)
  (set commands/files-openable? (fn [] true))
  (def model (frame-model 100 30))
  (defn ev [type payload turn] {"type" type "payload" payload "metadata" (if turn {"turn_id" turn} {})})
  (defn call [turn id files &opt truncated]
    (ig/apply-event (model :state) (ev "turn.tool_call_started" {"call-id" id "tool-name" "eval" "arguments" "{}"} turn))
    (ig/apply-event (model :state) (ev "turn.tool_result" {"call-id" id "tool-name" "eval" "result" "ok"
                                                           "metadata" {"workspace_diff" (merge {"files" (seq [[p a r] :in files] {"path" p "added" a "removed" r})}
                                                                                               (if truncated {"truncated" truncated} {}))}}
                                   turn)))
  (call "t1" "c1" [["src/a.janet" 3 1] ["README.md" 2 0]])
  (call "t2" "c2" [["src/a.janet" 1 1]])
  (type-string model "/changes")
  (press model :enter)
  (def d (dialog/current model))
  (check (and d (= "Changes (2)" (d :title))) "the ledger opens, titled with its count")
  (check (deep= @["src/a.janet" "README.md"] (map |($ :label) (d :rows))) "newest first")
  (check (= "+4 -2  2 turns" ((first (d :rows)) :detail)) ((first (d :rows)) :detail))
  (check (rows-carry? (map lay/plain-frame-row (frame/compose-frame model)) "+2 -0  1 turn") "the rows paint")
  (def segs (dialog/dialog-entry-segs (first (d :rows)) false))
  (check (deep= @[[:success "+4"] [:danger "-2"]] (map |[($ :tone) ($ :text)] (filter |(index-of ($ :tone) [:success :danger]) segs)))
         "the added in the success tone, the removed in the danger tone")
  # The picker stays live: a call that lands while it is open shows, the
  # highlight and the query kept.
  (type-string model "a")
  (press model :down)
  (check (= "README.md" (dialog/picker-highlighted-value d)) "the highlight moves to README.md")
  (call nil "c3" [["src/new.janet" 7 0]] 4)
  (put model :transcript-dirty true)
  (frame/update model (msg/tick))
  (check (= d (dialog/current model)) "the same picker")
  (check (= "Changes (3)" (d :title)) "the new file counts")
  (check (= "a" (d :search)) "the query kept")
  (check (= "README.md" (dialog/picker-highlighted-value d)) "the highlight kept on its file")
  (check (= "+4 more files not listed" ((last (d :rows)) :label)) "the bounded diff's unlisted files, a row")
  (check ((last (d :rows)) :heading) "that cannot be picked")
  # Right lists the highlighted file's calls; Esc comes back as it was.
  (press model :right)
  (def h (dialog/current model))
  (check (and h (= "README.md" (h :title))) "Right lists the file's calls")
  (press model :escape)
  (def back (dialog/current model))
  (check (and back (= "a" (back :search)) (= "README.md" (dialog/picker-highlighted-value back)))
         "Esc goes back to the ledger, its query and highlight kept")
  (press model :backspace)
  (check (= "README.md" (dialog/picker-highlighted-value back)) "the search cleared, the highlight stays on its file")
  (press model :up)
  (check (= "src/a.janet" (dialog/picker-highlighted-value back)) (string (dialog/picker-highlighted-value back)))
  (press model :right)
  (def h (dialog/current model))
  (check (and h (= "src/a.janet" (h :title))) "src/a.janet's calls")
  (check (deep= @["+1 -1" "+3 -1"] (map |($ :label) (h :rows))) "newest call first")
  (check (string/has-prefix? "turn 2 · eval" ((first (h :rows)) :detail)) ((first (h :rows)) :detail))
  (check (deep= @[:success :danger] (map |($ :tone) (filter |(index-of ($ :tone) [:success :danger]) ((first (h :rows)) :label-segs))))
         "a call's counts tinted too")
  (press model :escape)
  (press model :up)
  (press model :right)
  (check (= "src/new.janet" ((dialog/current model) :title)) "the call outside a turn")
  (check (= "eval" ((first ((dialog/current model) :rows)) :detail)) "names no empty turn")
  # Enter opens the file, resolved against the session's folder.
  (def opened @[])
  (def was commands/changed-file-opener)
  (set commands/changed-file-opener (fn [uri] (fn [] (array/push opened uri) true)))
  (put model :session-cwd "/work/tree")
  (press model :enter)
  (check (deep= @["file:///work/tree/src/new.janet"] opened) (string/format "%j" opened))
  (check (nil? (dialog/current model)) "and closes")
  (press model :escape)
  (type-string model "/changes")
  (press model :enter)
  (press model :enter)
  (check (= "file:///work/tree/src/new.janet" (last opened)) "Enter on a ledger row opens it too")
  (set commands/files-openable? (fn [] false))
  (type-string model "/changes")
  (press model :enter)
  (check (not (rows-carry? (map lay/plain-frame-row (frame/compose-frame model)) "enter  open")) "with no opener, Enter is not offered as open")
  (press model :enter)
  (check (= "src/new.janet" ((dialog/current model) :title)) "it lists the file's calls instead")
  (check (not (rows-carry? (map lay/plain-frame-row (frame/compose-frame model)) "enter  open")) "and there too, no open")
  (check (rows-carry? (map lay/plain-frame-row (frame/compose-frame model)) "enter  diff") "Enter shows the call's diff instead")
  # A call's patch: Enter shows it, Esc comes back to that call.
  (ig/apply-event (model :state) (ev "turn.tool_call_started" {"call-id" "c4" "tool-name" "eval" "arguments" "{}"} "t3"))
  (ig/apply-event (model :state) (ev "turn.tool_result" {"call-id" "c4" "tool-name" "eval" "result" "ok"
                                                         "metadata" {"workspace_diff" {"files" [{"path" "src/new.janet" "added" 1 "removed" 0
                                                                                                 "patch" "--- a/src/new.janet\n+++ b/src/new.janet\n@@ -1 +1,2 @@\n x\n+y"}]}}}
                                 "t3"))
  (put model :transcript-dirty true)
  (frame/update model (msg/tick))
  (press model :up)
  (press model :enter)
  (def p (dialog/current model))
  (check (and p (= "src/new.janet" (p :title)) (= :call-patch (p :kind))) "Enter shows the newest call's patch")
  (check (deep= @["@@ -1 +1,2 @@" " x" "+y"] (map |($ :label) (p :rows))) "its hunks, the file header left out")
  (check (= :diff-added (get-in (last (p :rows)) [:label-segs 0 :tone])) "an added line in the added tone")
  (press model :escape)
  (def calls (dialog/current model))
  (check (and calls (= :file-changes (calls :kind))) "Esc goes back to the calls")
  (press model :down)
  (press model :enter)
  (check (= "No patch was kept for this change." ((dialog/current model) :empty-label)) "a call with no patch says so")
  (press model :escape)
  (check (= 1 ((dialog/current model) :selection)) "back on the call it came from")
  (press model :up)
  (press model :right)
  (check (= :call-patch ((dialog/current model) :kind)) "Right shows the patch too")
  (press model :escape)
  (press model :escape) (press model :escape)
  (set commands/files-openable? was-openable)
  (set commands/changed-file-opener was))

(deftest "dialog: a tall answer opens the Answer picker, Enter on a row closes it"
  (def model (frame-model 80 24))
  (composer/show-status model (string/join (seq [i :range [0 40]] (string "line " i)) "\n") :title "/usage")
  (def d (dialog/current model))
  (check d "a picker opened")
  (check (= "/usage" (d :title)) "titled by the command")
  (check (rows-carry? (frame/compose-frame model) "line 0"))
  (press model :escape)
  (check (nil? (dialog/current model))))

(deftest "dialog: a picker selects with the arrows and Enter calls its handler"
  (def model (frame-model))
  (var picked nil)
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "One" :value 1)
                                          (dialog/picker-row :label "Two" :value 2)]
                             (fn [model v] (set picked v) "picked"))
  (press model :down)
  (press model :enter)
  (check (= 2 picked) "the highlighted row's value")
  (check (nil? (dialog/current model)) "the dialog closed")
  (check (= "picked" (status-said model)) "its answer stands in the status"))

(deftest "dialog: the default key hint offers Enter only when a pick does something"
  (defn footer [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (def model (frame-model 120 24))
  (dialog/open-picker-dialog model "Reasoning effort" [(dialog/picker-row :label "low" :value "low")
                                                      (dialog/picker-row :label "high" :value "high")] (fn [&] nil))
  (check (string/find "enter  select" (footer model)) "a picker that selects says Enter does")
  (check (string/find "↑↓  navigate" (footer model)) "and the arrows the way the other pickers do")
  (def bare (frame-model 120 24))
  (dialog/open-picker-dialog bare "Look" [(dialog/picker-row :label "x")] nil)
  (check (not (string/find "enter" (footer bare))) "one with nothing to select does not"))

(deftest "dialog: a row with no detail runs across the detail column, not cut at the label's"
  (def model (frame-model 120 30))
  (def long "5 model calls. Reusing the prompt from cache saved about $0.02 across every session today")
  (dialog/open-picker-dialog model "Status" [(dialog/picker-row :label "Default model" :detail "anthropic/claude")
                                            (dialog/picker-row :label long)] nil)
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find long screen) "the line whole")
  (check (string/find "anthropic/claude" screen) "the detail still in its column"))

# ------------------------------------------------------------ /cells

(def cells-answer
  @{"cells" @[@{"name" "web" "description" "Search and fetch the web" "source" "shipped" "on" true "started" true
                "commands" @["web"] "folder" (string home "/cells/web")}
              @{"name" "broken" "description" "A cell that failed" "source" "own" "on" true
                "failures" @[@{"text" "boom: no such file"}]}
              @{"name" "voice" "description" "Voice in and out" "source" "shipped" "on" false}]})

(deftest "sheet: Esc clearing the search keeps the selection on its item"
  (def model (frame-model 120 34))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"} @{:label "gamma"}]
                                (fn [item] @[]) []))
  (type-string model "gam")
  (check (= "gamma" ((sheet/list-sheet-chosen s) :label)) "the search finds it")
  (press model :escape)
  (check (= "" (s :query)) "Esc clears the search")
  (check (= "gamma" ((sheet/list-sheet-chosen s) :label)) "and the selection stays on it")
  (type-string model "gam")
  (press model :backspace) (press model :backspace) (press model :backspace)
  (check (= "gamma" ((sheet/list-sheet-chosen s) :label)) "Backspace to empty keeps it too")
  (put s :keys [["enter" "pick"] ["esc" "close"]])
  (type-string model "zzq")
  (check (deep= @[["esc" "clear search"]] (sheet/sheet-keys s)) "no row matches: no row keys")
  (press model :escape)
  (press model :escape))

(deftest "sheet: a narrowing search seats its best match unless the operator picked the row"
  (def model (frame-model 120 34))
  (def s (sheet/open-list-sheet model "Cells" @[@{:label "nodecode-0bull"} @{:label "nodecode-account-pool"} @{:label "nodecode-acp"}]
                                (fn [item] @[]) [["esc" "close"]]))
  (type-string model "ac")
  (check (= "nodecode-account-pool" ((sheet/list-sheet-chosen s) :label)) "the first match seated")
  (type-string model "p")
  (check (= "nodecode-acp" ((sheet/list-sheet-chosen s) :label)) "the narrower search seats its own best match")
  (press model :backspace) (press model :backspace) (press model :backspace)
  (check (= "nodecode-acp" ((sheet/list-sheet-chosen s) :label)) "cleared, it stays on its row")
  (press model :up)
  (check (= "nodecode-account-pool" ((sheet/list-sheet-chosen s) :label)) "picked with ↑")
  (type-string model "acc")
  (check (= "nodecode-account-pool" ((sheet/list-sheet-chosen s) :label)) "a row picked stays while the search shows it")
  (press model :escape) (press model :escape))

(deftest "sheet: stacked, Esc in the detail goes back to the list and says so"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (check (s :stacked) "70 columns stack the detail over the list")
  (type-string model "al")
  (press model :right)
  (check (s :open) "→ opens the detail")
  (check (deep= ["esc/←" "back"] (last (sheet/sheet-keys s))) "its footer says Esc goes back")
  (press model :escape)
  (check (and (not (s :open)) (= "al" (s :query))) "Esc goes back to the list, the search kept")
  (press model :escape) (press model :escape))

(deftest "sheet: stacked, while a search is typed the footer says Esc clears it, beside → details"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (check (s :stacked) "70 columns stack the detail over the list")
  (type-string model "al")
  (check (deep= [["→" "details"] ["enter" "pick"] ["esc" "clear search"]] (tuple ;(sheet/sheet-keys s)))
         (string/format "%q" (sheet/sheet-keys s)))
  (press model :escape)
  (check (and (dialog/current model) (= "" (s :query))) "Esc cleared the search, the sheet still open")
  (press model :escape))

(deftest "sheet: a detail opened narrow does not eat Esc once the window is wide"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (press model :right)
  (check (s :open) "narrow: → opens the detail")
  (frame/update model (msg/window-size 120 36))
  (frame/compose-frame model)
  (press model :escape)
  (check (nil? (dialog/current model)) "wide: one Esc closes"))

(deftest "sheet: a click on a heading chooses nothing"
  (def model (frame-model 100 30))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "General" :heading true} @{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (def [rows left top] (s :layout))
  (def plain (map text/strip-escapes rows))
  (def y (find-index |(string/find "General" $) plain))
  (def x (theme/text-display-width (string/slice (plain y) 0 (string/find "General" (plain y)))))
  (def before ((sheet/list-sheet-chosen s) :label))
  (each kind [:click :release] (frame/update model (msg/mouse kind (+ left x 1) (+ top y 1) :button :left)))
  (check (= before ((sheet/list-sheet-chosen s) :label)) (string "the chosen row stays: " ((sheet/list-sheet-chosen s) :label)))
  (press model :escape))

(deftest "sheet: stacked, the list names → and the search; a click on the chosen row acts"
  (def model (frame-model 70 20))
  (def picked @[])
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]
                                :on-enter (fn [model sheet item] (array/push picked (item :label)) nil)))
  (frame/compose-frame model)
  (def [rows left top] (s :layout))
  (def plain (map text/strip-escapes rows))
  (check (deep= [["→" "details"] ["enter" "pick"] ["esc" "close"]] (tuple ;(sheet/sheet-keys s))) "→ says it lays the row open")
  (check (rows-carry? plain "type to search") "the header names the search")
  (def y (find-index |(string/find "beta" $) plain))
  (def x (theme/text-display-width (string/slice (plain y) 0 (string/find "beta" (plain y)))))
  (def click |(each kind [:click :release] (frame/update model (msg/mouse kind (+ left x 1) (+ top y 1) :button :left))))
  (click)
  (check (and (= "beta" ((sheet/list-sheet-chosen s) :label)) (empty? picked)) "a first click chooses")
  (frame/compose-frame model)
  (click)
  (check (deep= @["beta"] picked) "a second click on it acts as Enter")
  (put s :keys [["esc" "close"]])
  (frame/compose-frame model)
  (click)
  (check (s :open) "with no Enter, the click lays the row open")
  (press model :escape) (press model :escape))

(deftest "dialog: a text field edits at a caret that moves, holds its limit, and takes a pasted block as one line"
  (def model (frame-model 100 30))
  (def got @[])
  (def d (dialog/picker-dialog :title "Rename session" :input-label "Name" :input "parser work" :input-max 16))
  (put d :on-input (fn [model text] (array/push got text) (dialog/set-dialog model nil)))
  (dialog/set-dialog model d)
  (press model :home)
  (type-string model "the ")
  (check (= "the parser work" (d :input)) "Home, then typing goes in at the start")
  (press model :end) (press model :left) (press model :left) (press model :left) (press model :left)
  (press model :backspace)
  (check (= "the parserwork" (d :input)) "← moves the caret; Backspace takes the character before it")
  (type-string model " new long")
  (check (= 16 (length (d :input))) "typing stops at the limit")
  (frame/update model (msg/key "u" :mod msg/mod-ctrl))
  (check (= "work" (d :input)) "Ctrl+U clears to the start")
  (frame/update model (msg/paste "one\ntwo\n"))
  (check (= "one twowork" (d :input)) "a pasted block: its lines joined with spaces, at the caret")
  (press model :enter)
  (check (deep= @["one twowork"] got) "Enter hands over the text"))

(deftest "sheet: on a short window it takes the composer's rows too, up to the footer"
  (def [x y w h edges] (sheet/sheet-box 50 14 110 32 :composer-rows 1))
  (check (and (= 0 y) (not edges)) "from the top, edgeless")
  (check (= 11 h) (string "every row above the footer: " h))
  (def [_ _ _ tall-h tall-edges] (sheet/sheet-box 120 40 110 32 :composer-rows 1))
  (check (and tall-edges (< tall-h 34)) "a tall window keeps it clear of the composer's box"))

(deftest "sheet: the wheel over the list moves the selection, over the detail scrolls it"
  (def model (frame-model 120 34))
  (def s (sheet/open-list-sheet model "Things" (seq [i :range [0 12]] @{:label (string "thing " i)})
                                (fn [item] (seq [i :range [0 60]] [(string "detail line " i) :foreground])) []))
  (frame/compose-frame model)
  (def [_ left top] (s :layout))
  (def [lx ly lw lh] (s :list-rect))
  (defn wheel [x y] (frame/update model (msg/mouse :wheel (+ 1 left x) (+ 1 top y) :direction :down)))
  (wheel (+ lx 1) (+ ly 1))
  (check (= 1 (s :sel)) "over the list: the next item")
  (check (= 0 (s :detail-offset)) "the detail holds")
  (wheel (+ lx lw 10) (+ ly 1))
  (check (= 1 (s :sel)) "over the detail: the selection holds")
  (check (pos? (s :detail-offset)) "and the detail scrolls")
  (press model :escape))

(deftest "sheet: an empty list sheet leaves out the keys that act on a row"
  (def model (frame-model 120 34))
  (sheet/open-list-sheet model "Jobs" @[] (fn [item] @[])
                         [["space" "pause/resume"] ["enter" "run now"] ["x" "remove"] ["esc" "close"]])
  (def rows (sheet-rows model))
  (check (rows-carry? rows "close") "esc still closes")
  (check (not (rows-carry? rows "run now")) "enter run now is left out")
  (check (not (rows-carry? rows "remove")) "x remove too")
  (press model :escape))

(deftest "sheet: Home and End reach a list sheet's ends, past its headings"
  (def model (frame-model 120 34))
  (def s (sheet/open-list-sheet model "Things"
                                @[@{:label "Group" :heading true} @{:label "one"} @{:label "two"} @{:label "three"}]
                                (fn [item] @[]) []))
  (press model :end)
  (check (= 3 (s :sel)) "End: the last")
  (press model :home)
  (check (= 1 (s :sel)) "Home: the first that is no heading")
  (press model :escape))

(deftest "sheet: /cells groups the cells and lays the chosen one open"
  (def calls @[])
  (set cells-sheet/api-call (fn [model method path body then]
                              (array/push calls [method path body])
                              (then model (if (= "GET" method) cells-answer
                                            (merge cells-answer {"text" (string (body "name") " is on")})))))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (check (dialog/sheet? s) "a sheet opened")
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Needs a look") "the failed cell leads")
  (check (rows-carry? rows "boom: no such file") "its failure laid open")
  (check (rows-carry? rows "Shipped with nodecode") "the shipped cells not on")
  (check (rows-carry? rows " restart") "an on cell's keys offer r")
  (press model :down)
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Commands: /web") "the next cell's commands")
  (press model :down)
  (check (not (rows-carry? (sheet-rows model) " restart")) "an off cell's keys do not")
  (check (not (rows-carry? (sheet-rows model) " install")) "nor Enter, Space says it")
  (press model " ")
  (check (deep= ["POST" "/api/gateway/cells" {"name" "voice" "on" true}] (last calls)) "Space switches it on")
  (check (rows-carry? (sheet-rows model) "voice is on") "the answer flashes on the key row")
  (frame/update model (msg/key "r" :mod msg/mod-ctrl))
  (check (deep= ["POST" "/api/gateway/cells" {"name" "voice"}] (last calls)) "ctrl+r restarts")
  (def before (length calls))
  (press model "r")
  (check (= before (length calls)) "a bare r restarts nothing: a search may start with it")
  (check (rows-carry? (sheet-rows model) "esc  clear search") "and Esc says it clears the search first")
  (press model :escape)
  (type-string model "web")
  (check (= "web" ((sheet/list-sheet-chosen s) :label)) "a query narrows")
  (press model :escape) (press model :escape)
  (check (nil? (dialog/current model)) "Esc clears, then closes"))

(deftest "sheet: a cell switched on moves to the On group and the selection goes with it"
  (def on @{})
  (defn answer [] @{"cells" (seq [n :in ["alpha" "beta" "gamma"]]
                               @{"name" n "description" n "source" "shipped" "on" (truthy? (on n))})})
  (set cells-sheet/api-call (fn [model method path body then]
                              (when (= "POST" method) (put on (body "name") (body "on")))
                              (then model (answer))))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (while (not= "gamma" ((sheet/list-sheet-chosen s) :label)) (press model :down))
  (press model " ")
  (check (= "gamma" ((sheet/list-sheet-chosen s) :label)) "still on gamma, now in the On group")
  (press model " ")
  (check (not (on "gamma")) "a second Space turns that same cell back off")
  (check (not (on "alpha")) "no other cell was touched")
  (check (= "gamma" ((sheet/list-sheet-chosen s) :label)))
  (press model :enter)
  (check (on "gamma") "Enter turns it on, as Space does")
  (press model :enter)
  (check (not (on "gamma")) "and off again"))

(deftest "sheet: an on cell's note leaves the Hub tab's key; restart is the one that gives way"
  (set cells-sheet/api-call (fn [model method path body then]
                              (then model @{"cells" @[@{"name" "websearch" "description" "web search" "source" "shipped"
                                                         "on" true "started" true}]})))
  # (Stacked, as at 80, with room for Esc's "clear search" the query asks for.)
  (def model (frame-model 84 24))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (put s :query "web")
  (put s :flash ["websearch is on" :success])
  (def keyrow (find |(string/find "enter  off" $) (map text/strip-escapes (sheet-rows model))))
  (check (and keyrow (string/find "tab  hub" keyrow)) (string/format "Tab still offered: %j" keyrow))
  (press model :escape) (press model :escape))

(deftest "sheet: a space typed in /cells' search is a word of it; on a row picked with the arrows it is the switch"
  (def posts @[])
  (def answer @{"cells" @[@{"name" "cron" "description" "scheduled jobs" "source" "shipped" "on" true "started" true}
                          @{"name" "cronies" "description" "friends" "source" "own" "on" true "started" true}]})
  (set cells-sheet/api-call (fn [model method path body then]
                              (when (= "POST" method) (array/push posts body))
                              (then model answer)))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (check (rows-carry? (sheet-rows model) "space  off") "with no search typed Space is the switch")
  (type-string model "cron")
  (check (rows-carry? (sheet-rows model) "enter  off") "a search names Enter for it")
  (check (not (rows-carry? (sheet-rows model) "space  off")) "and not Space")
  (type-string model " x")
  (check (= "cron x" (s :query)) (string/format "the search reads %j" (s :query)))
  (check (empty? posts) (string/format "nothing switched: %j" posts))
  (press model :backspace) (press model :backspace)
  (press model :down)
  (check (rows-carry? (sheet-rows model) "space  off") "a row picked under the search offers it again")
  (press model " ")
  (check (= 1 (length posts)) "and Space switches it")
  (check (= "cron" (s :query)) "the search as it was")
  (type-string model "i ")
  (check (= "croni " (s :query)) "typing on makes a space text again")
  (check (= 1 (length posts)) "and switches nothing")
  (press model :escape) (press model :escape))

(deftest "sheet: a cell others need offers no Space, and Space says why"
  (def calls @[])
  (set cells-sheet/api-call (fn [model method path body then]
                              (array/push calls method)
                              (then model @{"cells" @[@{"name" "kit" "description" "kit" "source" "shipped" "on" true
                                                         "started" true "kept" "chat needs it: turn that off first"}]})))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (check (= "kit" ((sheet/list-sheet-chosen (dialog/current model)) :value)) "the kept cell is chosen")
  (check (not (rows-carry? (sheet-rows model) "space  off")) "no space off offered")
  (check (rows-carry? (sheet-rows model) "ctrl+r  restart") "restart still is")
  (press model " ")
  (check (not (index-of "POST" calls)) "Space asks nothing of the gateway")
  (check (rows-carry? (sheet-rows model) "kit stays on: chat needs it") "and says why it stays on")
  (press model :escape))

(deftest "sheet: /cells' + New cell row leaves the sentence a cell starts from"
  (set cells-sheet/api-call (fn [model method path body then] (then model cells-answer)))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (check ((sheet/list-sheet-chosen s) :row) "the sheet opens on a cell, not the new row")
  (check (rows-carry? (sheet-rows model) "+ New cell") "Home's new row shows")
  (press model :home)
  (while (not ((sheet/list-sheet-chosen s) :new)) (press model :up))
  (check (rows-carry? (sheet-rows model) "Say what it should do") "the pane says how a cell is made")
  (press model :enter)
  (check (nil? (dialog/current model)) "the sheet closes")
  (check (= "Make a cell that " (composer-value model)) (composer-value model))
  (history/replace-composer-text model "")
  (press model "/") (type-string model "cells new tokyo-time") (press model :enter)
  (check (= "Make a cell named tokyo-time that " (composer-value model)) (composer-value model))
  (history/replace-composer-text model "")
  (press model "/") (type-string model "cells new tells the hour in Tokyo") (press model :enter)
  (check (= "Make a cell that tells the hour in Tokyo" (composer-value model)) (composer-value model)))

(def hub-answer
  @{"url" "https://nodecode.ai/dl/cells/index.json"
    "cells" @[@{"name" "notes" "description" "Notes kept for you" "source" "hub" "on" false "index" "hub"
                "git" "https://github.com/x/cells" "commit" (string/repeat "a" 40) "path" "notes"}
              @{"name" "theirs" "description" "Someone's cell" "source" "hub" "on" false "index" "community"
                "git" "https://github.com/y/z" "commit" (string/repeat "b" 40)}]})

(deftest "/privacy: a check under way fills the box in when its verdict lands"
  (def model (frame-model 100 30))
  (put model :target @{"provider" "p-priv" "model" "m-priv"})
  (def key ["p-priv" "m-priv"])
  (put connection/connection-checks key :checking)
  (commands/open-privacy-dialog model)
  (def d (dialog/current model))
  (check (= "Checking…" (d :empty-label)) (d :empty-label))
  (check (empty? (d :rows)) "nothing to show yet")
  (put connection/connection-checks key @{:level :private :name "direct" :label "private" :rows [[:ok "TLS to the provider"]]})
  (check ((d :on-tick) model d) "the tick that sees the verdict repaints")
  (check (= 2 (length (d :rows))) (string/format "%q" (d :rows)))
  (check (not ((d :on-tick) model d)) "and the next one has nothing new")
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "sheet: /cells' Tab and back lands on the row left; Space on + New cell only says Enter"
  (set cells-sheet/api-call (fn [model method path body then]
                              (if (string/find "hub" path) (then model hub-answer) (then model cells-answer))))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (press model :down)
  (def left ((sheet/list-sheet-chosen s) :value))
  (press model :tab)
  (press model :tab)
  (check (= left ((sheet/list-sheet-chosen s) :value)) (string "back on " left ", not " ((sheet/list-sheet-chosen s) :value)))
  (press model :home)
  (while (not ((sheet/list-sheet-chosen s) :new)) (press model :up))
  (press model " ")
  (check (= s (dialog/current model)) "space leaves the sheet open")
  (check (rows-carry? (sheet-rows model) "Enter starts a new cell") "and says Enter makes one")
  (check (= "" (composer-value model)) "the composer stays empty")
  (press model :escape)
  # A Home tab scrolled far down leaves a long Hub's heading in sight.
  (def many (seq [i :range [0 40]] @{"name" (string "c" i) "description" "d" "source" "own" "on" false}))
  (def long-hub (seq [i :range [0 40]] @{"name" (string "h" i) "description" "d" "source" "hub" "on" false "index" (if (< i 20) "hub" "community")
                                        "git" "https://github.com/x/cells" "commit" (string/repeat "a" 40)}))
  (set cells-sheet/api-call (fn [model method path body then]
                              (then model (if (string/find "hub" path) @{"cells" long-hub} @{"cells" many}))))
  (def model (frame-model 100 20))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (press model :tab) (press model :tab)
  (press model :page-down) (press model :page-down) (press model :page-down)
  (sheet-rows model)
  (press model :tab)
  (check (rows-carry? (sheet-rows model) "Nodecode's hub") "the hub's heading shows past a scrolled Home")
  (press model :escape))

(deftest "sheet: /cells has a Hub tab, and a hub cell asks before it installs"
  (def calls @[])
  (set cells-sheet/api-call (fn [model method path body then]
                              (array/push calls [method path body])
                              (then model (cond (= path "/api/gateway/cells/hub") hub-answer
                                                (= "GET" method) cells-answer
                                                (merge cells-answer {"text" (string (body "name") " is on")})))))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (press model :tab)
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Cells · Hub") "the tab is named")
  (check (rows-carry? rows "Nodecode's hub") "entries stand under the index that lists them")
  (check (rows-carry? rows "The community's hub"))
  (check (rows-carry? rows "Source: https://github.com/x/cells (notes)") "the chosen entry says where it comes from")
  (press model " ")
  (check (= "GET" ((last calls) 0)) "the first Space only asks")
  (check (rows-carry? (sheet-rows model) "Enter or Space installs notes"))
  (check (rows-carry? (sheet-rows model) "runs with your authority") "the question is laid open")
  (press model " ")
  (check (deep= ["POST" "/api/gateway/cells" {"name" "notes" "on" true "commit" (string/repeat "a" 40)}]
                (find |(= "POST" ($ 0)) calls))
         "the second installs it at the commit read")
  (press model :tab)
  (check (rows-carry? (sheet-rows model) "Cells · Home") "Tab goes back home")
  (press model :escape))

# ------------------------------------------------------------ /generations

(deftest "sheet: /generations lists newest first and rolls back after a confirm"
  (util/mkdirp (util/path-join home "cells"))
  (spit (util/path-join home "generations.jsonl")
        (string `{"n":1,"at":"2026-01-01T00:00:00Z","version":"0.9.0","heads":{"web":"abcdef1234567890"},"reason":"first"}` "\n"
                `{"n":2,"at":"2026-01-02T00:00:00Z","version":"0.9.0","heads":{"web":"1234567890abcdef"},"reason":"second"}` "\n"))
  (def ops @[])
  (set cells-sheet/admin-call (fn [model op args then] (array/push ops [op args]) (then model "rolled back to 1" false)))
  (def model (frame-model 120 34))
  (frame/run-slash model "/generations")
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Generations (2)") "the count")
  (check (= "2. second" ((sheet/list-sheet-chosen (dialog/current model)) :label)) "the newest leads")
  (check (rows-carry? rows "now") "the one stood on is marked")
  (press model :enter)
  (check (dialog/sheet? (dialog/current model)) "Enter on the current one does nothing")
  (press model :down)
  (press model :enter)
  (check (= "Go back to generation 1?" ((dialog/current model) :title)) "an older one asks first")
  (press model :down) (press model :enter)
  (check (deep= @[["rollback" ["1"]]] ops) "then rolls back")
  (check (= "rolled back to 1" (status-said model))))

# ------------------------------------------------------------ /settings

(deftest "sheet: a generation with no cell folders of its own says so"
  (def bare (cells-sheet/generation-detail @{:gen @{"n" 1 "at" "2026-12-14T02:28:33Z" "version" "0.9.1" "heads" @{}}}))
  (check (deep= ["No cell folders of your own at this generation" :muted] (last bare)) "a line, not a heading over nothing")
  (check (not (find |(= "Cell folders at" ($ 0)) bare)) "no heading")
  (def some (cells-sheet/generation-detail @{:gen @{"n" 2 "at" "x" "version" "y" "heads" @{"web" "0123456789abcdef"}}}))
  (check (find |(= "Cell folders at" ($ 0)) some) "with heads, the heading")
  (check (= "  web  0123456789ab" ((last some) 0)) "and each head under it")
  (def sealed ((first bare) 0))
  (check (and (string/has-prefix? "Sealed " sealed) (string/find " ago)" sealed) (not (string/find "T02:28" sealed)))
         (string "when, on the clock and how long ago, not the raw stamp: " sealed))
  (check (= "Sealed x" ((first some) 0)) "a stamp that reads as no time stays as it is")
  (def items (cells-sheet/generation-items @[@{"n" 1 "at" "2026-01-01T00:00:00Z" "reason" "boot"}
                                            @{"n" 2 "at" "2026-01-02T00:00:00Z" "reason" "boot"}]))
  (check (= "now" (get-in items [0 :badge 0])) "the one stood on is now")
  (check (string/has-suffix? "d ago" (get-in items [1 :badge 0])) "an older one says how long ago")
  (def many (cells-sheet/generation-items (seq [n :range [1 11]] @{"n" n "at" "x" "reason" "boot"})))
  (check (= "10. boot" ((first many) :label)) "two digits")
  (check (= " 9. boot" ((get many 1) :label)) "one digit right-aligned under them")
  (def two (cells-sheet/generation-detail @{:gen @{"n" 3 "at" "x" "version" "y" "heads" @{"web" "0123456789abcdef" "channel-kit" "fedcba9876543210"}}}))
  (check (= (string/find "0123" ((last two) 0)) (string/find "fedc" ((get two (- (length two) 2)) 0))) "the hashes in one column"))

(deftest "sheet: /settings lists what the port reads, Enter opens its dialog"
  (def model (frame-model 120 34))
  (frame/run-slash model "/settings")
  (def rows (sheet-rows model))
  (each what ["Theme" "Transcript view" "Default model" "Reasoning effort" "Providers" "Telegram" "Sign in"]
    (check (rows-carry? rows what) (string "settings lists " what)))
  (press model :down)
  (press model :enter)
  (check (= "Transcript view" ((dialog/current model) :title)) "Transcript view opens /details picker")
  (press model :escape)
  (def back (dialog/current model))
  (check (and back (dialog/sheet? back) (= "Settings" (back :title))) "Esc there comes back to Settings")
  (check (= "Transcript view" ((sheet/list-sheet-chosen back) :label)) "on the row it opened from")
  (press model :escape)
  (check (nil? (dialog/current model)) "and Esc in Settings closes it"))

(deftest "sheet: /settings offers the account action that applies, with the state beside it"
  (defn labels [model] (map |($ :label) (settings-sheet/settings-items model)))
  (def model (frame-model 120 34))
  (check (and (index-of "Sign in" (labels model)) (index-of "Sign out" (labels model))) "both while the state is unknown")
  (put model :account-meter @{:signed-in false})
  (check (index-of "Sign in" (labels model)) "signed out: Sign in")
  (check (not (index-of "Sign out" (labels model))) "and no Sign out")
  (put model :account-meter @{:signed-in true})
  (def items (settings-sheet/settings-items model))
  (check (not (index-of "Sign in" (labels model))) "signed in: no Sign in")
  (check (= "Signed in" (get-in (find |(= "Sign out" ($ :label)) items) [:badge 0])) "Sign out says it is signed in")
  (def saved (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "mock" "model" "m1"})
  (config/invalidate)
  (def dm (find |(= "Default model" ($ :label)) (settings-sheet/settings-items model)))
  (config/set-in! ["general" "default_model"] saved)
  (config/invalidate)
  (check (= "m1" (get-in dm [:badge 0])) "the rail shows the model alone")
  (check (= "mock · m1" (dm :now)) "the pane names its provider too")
  (defn badged [word] (count |(and (not ($ :heading)) (string/has-prefix? word (or (get-in $ [:badge 0]) "")))
                             (models/provider-rows)))
  (def [on local] [(badged "connected") (badged "local")])
  (def pv (find |(= "Providers" ($ :label)) (settings-sheet/settings-items model)))
  (check (= (string/join (filter truthy? [(when (pos? on) (string on " connected")) (when (pos? local) (string local " local"))]) " · ")
            (if (= 0 on local) "" (get-in pv [:badge 0])))
         (string "Providers counts what Connect marks connected: " (get-in pv [:badge 0]))))

(deftest "settings: Providers names a local provider apart from the connected ones"
  (def model (frame-model))
  (defn badge [] (get-in (find |(= "Providers" ($ :label)) (settings-sheet/settings-items model)) [:badge 0]))
  (defn counts [b] (seq [w :in ["connected" "local"]]
                     (or (scan-number (or (get (peg/match ~(* (any (if-not (* :d+ " " ,w) 1)) (<- :d+) " " ,w) b) 0) "0")) 0)))
  (def before (counts (badge)))
  (def saved (config/get-in ["providers"]))
  (config/set-in! ["providers" "llocal"] @{"sdk" "openai-completions" "base_url" "http://127.0.0.1:1/v1" "models" ["x"]})
  (config/invalidate)
  (def after (badge))
  (config/set-in! ["providers"] saved)
  (config/invalidate)
  (check (deep= @[(before 0) (inc (before 1))] (counts after)) (string/format "%j then %j" before after)))

(deftest "settings: Channels lists Discord, and a channel missing a secret reads Incomplete"
  (def model (frame-model))
  (def labels (map |($ :label) (settings-sheet/settings-items model)))
  (check (index-of "Discord" labels) (string/format "%j" labels))
  (def saved (config/get-in ["channels" "slack"]))
  (config/set-in! ["channels" "slack"] @{"bot_token_file" "/x/bot"})
  (config/invalidate)
  (def half (settings-sheet/channel-badge "slack"))
  (def bot (util/path-join home "slack.bot"))
  (spit bot "xoxb-1")
  (os/setenv "NC_TEST_SLACK_APP" "xapp-1")
  (config/set-in! ["channels" "slack"] @{"bot_token_file" bot "app_token_env" "NC_TEST_SLACK_APP"})
  (config/invalidate)
  (def whole (settings-sheet/channel-badge "slack"))
  (config/set-in! ["channels" "slack"] @{"bot_token_file" bot "app_token_env" "NC_TEST_SLACK_UNSET"})
  (config/invalidate)
  (def unset (settings-sheet/channel-badge "slack"))
  (config/set-in! ["channels" "slack"] @{"bot_token_file" "/x/nowhere" "app_token_env" "NC_TEST_SLACK_APP"})
  (config/invalidate)
  (def missing (settings-sheet/channel-badge "slack"))
  (config/set-in! ["channels" "slack"] (or saved :remove))
  (config/invalidate)
  (check (= "Incomplete" (half 0)) (string/format "the app token unnamed: %j" half))
  (check (= "Set" (whole 0)) "both named, and both there")
  (check (= "Incomplete" (unset 0)) (string/format "the app token's variable unset is no Set: %j" unset))
  (check (= "Incomplete" (missing 0)) (string/format "a token file not there is no Set: %j" missing)))

(deftest "sheet: a long value gives way to its label, not the label to it"
  (def saved (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "a-provider-with-a-long-name" "model" "a-model-whose-name-runs-on-and-on-v12"})
  (defer (config/set-in! ["general" "default_model"] (or saved :remove))
    (def model (frame-model 100 34))
    (frame/run-slash model "/settings")
    (def rows (sheet-rows model))
    (check (rows-carry? rows "Default model") (string/format "the label whole: %j" (find |(string/find "a-provider" $) rows)))
    (check (rows-carry? rows "…") "the value cut")
    (def row (text/strip-escapes (find |(string/find "Default model" (text/strip-escapes $)) rows)))
    (check (string/find "Default model  " row) (string/format "two columns before the value: %j" row))))

(deftest "sheet: a value that fits whole keeps two columns from its label"
  (def saved (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "claude-sonnet-5-5"})
  (defer (config/set-in! ["general" "default_model"] (or saved :remove))
    (def model (frame-model 100 34))
    (frame/run-slash model "/settings")
    (def row (text/strip-escapes (find |(string/find "Default model" (text/strip-escapes $)) (sheet-rows model))))
    (check (string/find "Default model  " row) (string/format "not one phrase: %j" row))))

(deftest "sheet: a search that makes the list fit leaves the values in their column"
  (def model (frame-model 100 20))
  (frame/run-slash model "/settings")
  (defn value-col []
    (def row (find |(and (string/find "Telegram" $) (string/find "Not set" $)) (map text/strip-escapes (sheet-rows model))))
    (and row (text/display-width (string/slice row 0 (string/find "Not set" row)))))
  (def before (value-col))
  (type-string model "te")
  (def after (value-col))
  (check (and before (= before after)) (string/format "Telegram's value at column %q, then %q" before after))
  (press model :escape))

# ------------------------------------------------- the account: badge, slabs, /usage

(def plan-usage
  @{"object" "usage" "pays" "plan"
    "plan" @{"name" "base" "label" "Base" "left" 41188 "requests" 50000 "ends_at" "2026-12-20T00:00:00Z"
             "threads" 4 "running" 1}
    "balance" @[@{"currency" "usd" "micros" 12400000}]})

(def account-answer
  @{"signed_in" true "meter" @{"label" "Base" "value" "41.2k" "tone" "success"}
    "free" @{"label" "Free key" "value" "Cyber v1" "tone" "success"}
    "usage" plan-usage "lines" @[] "error" :null "login" :null})

(defn usage-answer [range]
  @{"range" range "from" "2026-12-01T00:00:00Z"
    "totals" @{"cost_usd" 1.25 "unpriced" 0 "calls" 12 "sessions" 2 "turns" 5 "cached_share" 0.5 "failed_turns" 1}
    "models" @[@{"model" "cyber-v1" "calls" 12 "cached_share" 0.5 "cost_usd" 1.25}]
    "sessions" @[@{"id" "s-costly" "title" (string "Costly " range) "folder" "/home/x/src/app" "ms" 65000 "cost_usd" 1.0 "calls" 9}
                 @{"id" "s-cheap" "title" "" "folder" "/home/x/src/lib" "ms" 900 "cost_usd" 0.25 "calls" 3}]
    "folders" @[@{"folder" "/home/x/src/app" "sessions" 2 "ms" 65900 "cost_usd" 1.25}]
    "wait_p50_ms" 820 "wait_p90_ms" 2400})

(defn stub-account
  "Answer the control surface's account and usage reads; the paths asked."
  [&opt answers]
  (def asked @[])
  (set account-meter/api-call
       (fn [model method path body then]
         (array/push asked path)
         (then model (or (get answers path)
                         (cond (string/has-prefix? "/api/gateway/account" path) account-answer
                               (string/has-prefix? "/api/gateway/usage?range=" path)
                               (usage-answer (string/slice path (length "/api/gateway/usage?range=")))
                               @{:error "no such route"})))))
  asked)

(defn footer-text [model]
  (def rows (frame/compose-frame model))
  (get rows (model :footer-y) ""))

(deftest "account: the footer's badge for a session on nodecode.ai, none on another provider"
  (stub-account)
  (def model (frame-model 220 24))
  (put model :client @{})
  (put model :target @{"provider" "nodecode" "model" "cyber-v1" "effort" "medium"})
  (check (not (string/find "41.2k" (footer-text model))) "unread, no badge")
  (account-meter/refresh model)
  (check (string/find "Base 41.2k" (footer-text model)) "read, the plan and what is left")
  (check (find |(deep= [:command "account"] ($ 2)) (model :footer-links)) "a link to /account")
  (put model :target @{"provider" "nodecode-free" "model" "cyber-v1"})
  (check (string/find "Free key Cyber v1" (footer-text model)) "the free key's on its provider")
  (put model :target @{"provider" "openai" "model" "gpt-5"})
  (check (not (string/find "41.2k" (footer-text model))) "another provider pays its own turns")
  (put model :target @{"provider" "nodecode" "model" "cyber-v1" "effort" "medium"})
  # The badge leads while it fits beside the folder and the gauge's room
  # (the sessions hint goes before it), so where it goes hangs on the
  # folder's name: at 40 columns it goes whatever the folder.
  (def narrow (frame-model 40 24))
  (put narrow :target (model :target))
  (put narrow :account-meter (model :account-meter))
  (check (not (string/find "41.2k" (footer-text narrow))) "shed on a narrow window")
  # Under grounds the badge is two chips.
  (theme/set-color-profile! :truecolor)
  (def segs (account-meter/meter-segs model "nodecode"))
  (theme/set-color-profile! :none)
  (check (= 2 (length segs)) "two chips under grounds")
  (check (= " 41.2k " ((segs 1) :text)) "the value chip")
  (check (dictionary? ((segs 1) :tone)) "on the meter's colour"))

(deftest "the footer names a long folder by its end rather than dropping it"
  (def was-cwd (os/cwd))
  (def deep (util/path-join home "a-rather-long-folder-name" "another-long-one" "work"))
  (util/mkdirp deep)
  (os/cd deep)
  (def model (frame-model 64 24))
  (def row (lay/plain-frame-row (footer-text model)))
  # Its own separator: / here, \ on Windows.
  (check (peg/find ~(* "…" (set "/\\") "another-long-one" (set "/\\") "work") row) row)
  (os/cd was-cwd))

(deftest "the footer's context gauge: the window between its lanes, a click opens /context"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "100000")
  # The footer names the folder: a short one, so the checkout's own path
  # never decides whether the gauge has room.
  (def was-cwd (os/cwd))
  (os/cd "/")
  (def model (frame-model 120 24))
  (def state (model :state))
  (check (not (string/find "━" (footer-text model))) "no round yet, no gauge")
  (put state :session-usage @{:input 1 :output 1})
  (put state :context-usage @{:input 50000 :cached 0 :cache-write 0 :provider "mock" :model "m-gauge"})
  (def row (lay/plain-frame-row (footer-text model)))
  (check (string/find "━━━" row) row)
  (check (string/find "┃" row) "the eviction line's tick")
  (def spans (filter |(deep= [:command "context"] ($ 2)) (model :footer-links)))
  (check (pos? (length spans)) "the gauge links to /context")
  (def gauge-at (theme/text-display-width (string/slice row 0 (string/find "━" row))))
  (check (some |(and (<= ($ 0) gauge-at) (< gauge-at ($ 1))) spans) "where it is drawn")
  (check (deep= [:command "context"] (mouse/footer-link-at model (+ 2 gauge-at) (+ 1 (model :footer-y))))
         "a click on it is /context")
  (put state :context-usage @{:input 100 :cached 0 :cache-write 0 :provider "mock" :model "m-gauge"})
  (check (string/find "━" (lay/plain-frame-row (footer-text model))) "a sliver of use still fills a cell")
  (put state :context-usage @{:input 50000 :cached 0 :cache-write 0 :provider "mock" :model "m-gauge"})
  (def narrow (frame-model 40 24))
  (put (narrow :state) :session-usage (state :session-usage))
  (put (narrow :state) :context-usage (state :context-usage))
  (check (not (string/find "━" (footer-text narrow))) "too narrow: the lanes keep their room")
  # A long folder is named shorter before the gauge goes.
  (def deep (util/path-join home "a-rather-long-folder-name" "another-long-one" "and-deeper-still" "work"))
  (util/mkdirp deep)
  (os/cd deep)
  (each w [80 100 120 140]
    (def wide (frame-model w 24))
    (put (wide :state) :session-usage (state :session-usage))
    (put (wide :state) :context-usage (state :context-usage))
    (def row (lay/plain-frame-row (footer-text wide)))
    (check (string/find "━" row) (string w " columns, a long folder: the gauge stays: " row))
    (check (string/find "work" row) (string w " columns: the folder stays beside it: " row))
    (check (string/find "50.0%" row) (string w " columns: the gauge says its share: " row)))
  # Wide enough, the folder shows, and the gauge beside it once it has its room.
  (loop [w :range [44 100 2]]
    (def m (frame-model w 24))
    (put m :target @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "medium"})
    (put (m :state) :session-usage (state :session-usage))
    (put (m :state) :context-usage (state :context-usage))
    (def row (lay/plain-frame-row (footer-text m)))
    (check (or (string/find "━" row) (string/find "work" row) (< w 70)) (string w ": " row)))
  (os/cd was-cwd)
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "the landing screen under a dialog: laid out again for the rows left, the mark whole"
  (def model (frame-model 120 36))
  (frame/compose-frame model)
  # A short list: a long one (/help) takes the mark's rows instead.
  (dialog/open-picker-dialog model "Things" (seq [i :range [0 3]] (dialog/picker-row :label (string "item" i) :value i)) (fn [&] nil))
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (dialog/current model) "a dialog stands over it")
  (check (some |(string/find "▄  ▄" $) rows) (string/join rows "\n"))
  (check (= (model :home-height) ((model :band) :height)) "laid out for the band it has")
  (press model :escape)
  # Taller windows never list fewer rows of /help.
  (var last-count 0)
  (each [w h] [[100 30] [120 36] [140 40] [200 50]]
    (def model (frame-model w h))
    (commands/open-help-dialog model)
    (def n (length (filter |(peg/find ~(* "/" :a) $) (map lay/plain-frame-row (frame/compose-frame model)))))
    (check (>= n last-count) (string w "x" h ": " n " rows, no fewer than " last-count))
    (set last-count n)
    (press model :escape)))

(deftest "the landing screen at 14 and 15 rows shows its whole mark over the version and the tip"
  (each [w h] [[50 14] [60 15]]
    (def model (frame-model w h))
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "Tip ") (string w "x" h ": the tip shows"))
    (check (some |(peg/find ~(* "v" :d) $) rows) (string w "x" h ": the version shows"))
    (def above (take-while |(not (string/has-prefix? ">" (string/triml $))) rows))
    (check (= 3 (count |(peg/find ~(set "▄▀█") $) above)) (string w "x" h ": the mark's three rows, none cut"))))

(deftest "a cell switched on is its /NAME at once: commands_changed reads the slash commands again"
  (check (= commands/refresh-gateway-commands frame/on-commands-changed) "the shell's commands are what it reads")
  (def model (frame-model 100 30))
  (def heard @[])
  (def wired frame/on-commands-changed)
  (set frame/on-commands-changed (fn [m] (array/push heard m)))
  (defer (set frame/on-commands-changed wired)
    (frame/fold-frame model @{"payload" @{"type" "commands_changed"}}))
  (check (= 1 (length heard)) "the frame asks for them"))

(deftest "a sheet's search ranks a name's match over a description's scattered letters"
  (def s @{:query "cron"
           :items @[@{:heading true :label "Hub"}
                    @{:label "aave" :search "transactions through Aave's server"}
                    @{:label "abstract" :search "contracts on the chain"}
                    @{:label "cron-jobs" :search "prompts on a schedule"}
                    @{:label "web" :search "pages"}]})
  (def names (map |($ :label) (sheet/list-sheet-visible s)))
  (check (= "cron-jobs" (first names)) (string/join names " "))
  (check (not (index-of "web" names)) "a row that answers nothing is gone")
  (check (not (index-of "Hub" names)) "no heading while a query is typed"))

(deftest "the landing screen: a click on /profile, /cells or /generations runs it, and on the tip's command"
  (def model (frame-model 100 30))
  (def rows (frame/compose-frame model))
  (check (model :home) "the landing screen shows")
  (defn row-of [text] (find-index |(string/find text (lay/plain-frame-row $)) rows))
  (each [label cmd] [["/profile" "profile"] ["/cells" "cells"] ["/generations" "generations"]]
    (def y (row-of (string label "  ")))
    (check y (string label " is on the screen"))
    (when y
      (check (deep= [:command cmd] (mouse/footer-link-at model 30 (inc y))) (string "a click on " label " is /" cmd))))
  (defn tip-link [tip]
    (def model (m/make-model :session-id "s-slash"))
    (put model :home-tip tip)
    (frame/update model (msg/window-size 100 30))
    (def rows (frame/compose-frame model))
    (def y (find-index |(string/find "Tip " (lay/plain-frame-row $)) rows))
    (mouse/footer-link-at model 40 (inc y)))
  (check (deep= [:command "tree"] (tip-link ["" "/tree" " rewinds to any turn, or continues from it."])) "the tip's command")
  (check (nil? (tip-link ["Try \"" "a prompt" "\""])) "a tip naming no command is no link")
  (check (nil? (mouse/footer-link-at model 40 2)) "nor is a row of the mark"))

(deftest "the landing screen under a docked panel: its links are where they are drawn, and one closes the panel as Esc does"
  (def model (m/make-model :session-id "s-slash"))
  (frame/update model (msg/window-size 120 36))
  (defn row-of [rows text] (find-index |(string/find text (lay/plain-frame-row $)) rows))
  (def bare (row-of (frame/compose-frame model) "/profile  "))
  (def cancelled @[])
  (dialog/set-dialog model (dialog/picker-dialog :title "Docked" :rows (seq [i :range [0 12]] (dialog/picker-row :label (string "row " i) :value i))
                                                 :on-cancel (fn [model] (array/push cancelled true))))
  (frame/render-state model)
  (frame/compose-frame model)
  (def rows (frame/compose-frame model))
  (def drawn (row-of rows "/profile  "))
  (check (and bare drawn (< drawn bare)) "the panel moves the landing block up")
  (check (deep= [:command "profile"] (mouse/footer-link-at model 40 (inc drawn))) "a click on the drawn /profile is /profile")
  (check (nil? (mouse/footer-link-at model 40 (inc bare))) "the row it stood on with no panel is no link")
  (frame/update model (msg/mouse :click 40 (inc bare) :button :left))
  (check (= "Docked" (get (model :dialog) :title)) "a click on that blank row leaves the panel open")
  (frame/update model (msg/mouse :click 40 (inc drawn) :button :left))
  (check (= 1 (length cancelled)) "the panel goes through its on-cancel, as Esc takes it")
  (check (not= "Docked" (get (model :dialog) :title)) "the panel is gone")
  (check (nil? (model :return-to)) "Esc later does not come back to it"))

(deftest "a picker's search: a query led by / names a command, so a row's detail does not answer it"
  (def picked @[])
  (def d (dialog/picker-dialog :title "Models"
                               :rows @[(dialog/picker-row :label "Model One" :detail "1M context" :value "one")
                                       (dialog/picker-row :label "Model Two" :detail "200K context" :value "two")]
                               :on-select (fn [model v] (array/push picked v) nil)))
  (put d :search "context")
  (check (= 2 (length (dialog/picker-visible-rows d))) "a bare word still finds the detail")
  (put d :search "/context")
  (check (empty? (dialog/picker-visible-rows d)) "a command typed in finds no model")
  (def model (m/make-model :session-id "s-slash"))
  (frame/update model (msg/window-size 80 24))
  (dialog/set-dialog model d)
  (dialog/picker-dialog-key model (msg/key :enter))
  (check (empty? picked) "Enter picks nothing")
  (def cmds (dialog/picker-dialog :title "Help"
                                  :rows @[(dialog/picker-row :label "/context" :detail "what the context holds" :value "context")
                                          (dialog/picker-row :label "/models" :detail "pick a model" :value "models")]))
  (put cmds :search "/cont")
  (check (deep= @["/context"] (map |($ :label) (dialog/picker-visible-rows cmds))) "a list of commands still answers it"))

(deftest "a docked panel's narrow footer keeps esc, then enter, then the panel's own keys"
  (defn footer [w h cmd]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size w h))
    (frame/run-slash model cmd)
    (frame/render-state model)
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (find |(string/find "esc " $) rows))
  (check (footer 40 16 "/help") "/help at 40 columns keeps esc")
  (check (footer 30 10 "/themes") "/themes at 30 columns keeps esc")
  (check (footer 30 10 "/gateway") "/gateway at 30 columns keeps esc")
  (def models (footer 40 16 "/models"))
  (check (and models (string/find "enter  select" models)) "/models at 40 columns keeps enter, the row's action, beside esc")
  (def models (footer 60 16 "/models"))
  (check (and models (string/find "tab " models)) "/models at 60 columns keeps tab, its own key, too"))

(deftest "the landing screen at 16-21 rows: /help lists as many at 18 as at 21, never fewer on a taller window, and the tip keeps two rows"
  (defn shown [h]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size 56 h))
    (frame/run-slash model "/help")
    (frame/render-state model)
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    [(length (filter |(peg/match '(* "    " (+ "› " "  ") "/") $) rows))
     (truthy? (find |(string/find "Tip " $) rows))])
  (def counts (seq [h :range [16 22]] ((shown h) 0)))
  (check (deep= counts (sorted counts)) (string/format "a taller window never lists fewer: %j" counts))
  (check (= ((shown 18) 0) ((shown 21) 0)) (string/format "18 rows list what 21 do: %j" counts))
  (check ((shown 19) 1) "at 19 rows the version and the tip still show"))

(deftest "slash menu at 12-20 rows: short of rows it borrows the header's and the band's, so a taller window never lists fewer, in a session too"
  (defn listed [h turn]
    (def model (frame-model 80 h))
    (when turn
      (frame/update model @{:type :gateway-frame
                            :frame {"payload" {"type" "session_stream_event"
                                               "frame" {"event" {"type" "turn.input_committed"
                                                                 "payload" {"content" "hi" "disposition" "started" "role" "user"}
                                                                 "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}}}}}}))
    (frame/compose-frame model)
    (type-string model "/")
    (frame/compose-frame model)
    (def rows (frame/compose-frame model))
    (check (= h (length rows)) (string h " rows: the frame keeps its height"))
    ((model :dropdown-window) 1))
  (each turn [false true]
    (def counts (seq [h :range [12 21]] (listed h turn)))
    (def where (if turn "a session" "the landing"))
    (check (deep= counts (sorted counts)) (string/format "%s: a taller window never lists fewer: %j" where counts))
    (check (>= (counts 2) 7) (string/format "%s at 14 rows lists seven at least: %j" where counts))
    (check (= composer/dropdown-max-rows (last counts)) (string/format "%s at 20 rows lists them all: %j" where counts))))

(deftest "the header's usage lane: a click on it opens /context"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "100000")
  (def model (frame-model 120 24))
  (def state (model :state))
  (ig/ingest-submitted-prompt state "hi")
  (put state :session-usage @{:input 1 :output 1})
  (put state :context-usage @{:input 50000 :cached 0 :cache-write 0 :provider "mock" :model "m-gauge"})
  (def rows (frame/compose-frame model))
  (def row (lay/plain-frame-row (get rows (model :header-y))))
  (def at (string/find "50.0%" row))
  (check at row)
  (check (deep= [:command "context"] (mouse/footer-link-at model (+ 2 at) (+ 1 (model :header-y))))
         "a click on the occupancy is /context")
  (check (nil? (mouse/footer-link-at model 4 (+ 1 (model :header-y)))) "the title is no link")
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "the header centres the title while the usage lane fits beside it"
  (def model (frame-model 100 24))
  (put model :session-title "A title")
  (ig/ingest-submitted-prompt (model :state) "hi")
  (def row (lay/plain-frame-row (get (frame/compose-frame model) 1)))
  (def at (string/find "A title" row))
  (check (and at (> at 40)) row)
  (def narrow (frame-model 30 24))
  (put narrow :session-title "A rather long title for thirty")
  (ig/ingest-submitted-prompt (narrow :state) "hi")
  (check (= 3 (string/find "A rather" (lay/plain-frame-row (get (frame/compose-frame narrow) 1)))) "too long: from the left")
  # Centred against the usage lane with two columns between, the title read
  # as the lane's first part: it goes left unless clear of it.
  (def busy (frame-model 100 24))
  (put busy :session-title "Run sleep, list files, say done")
  (ig/ingest-submitted-prompt (busy :state) "hi")
  (put (busy :state) :session-usage @{:input 400 :cached 260000 :cost-known true :cost 0.0123})
  (put (busy :state) :context-usage @{:input 3000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (def r (lay/plain-frame-row (get (frame/compose-frame busy) 1)))
  (def end (+ (string/find "say done" r) 8))
  (def lane (or (find-index |(not= 32 $) (string/slice r end)) 0))
  (check (or (= 3 (string/find "Run sleep" r)) (>= lane 8)) (string "the title stands clear of the lane: " r)))

(deftest "the status line counts the running evals, questions and queued prompts"
  (def model (frame-model 120 24))
  (defn status-text [] (def rows (frame/compose-frame model)) (lay/plain-frame-row (get rows (model :status-line-y) "")))
  (check (string/find "▸ 0 execs  ·  ? 0 questions  ·  ⧗ 0 queued prompts" (status-text)) (status-text))
  (check (= (inc (model :footer-y)) (model :status-line-y)) "under the footer")
  (put (model :state) :background-rows @[@{:status :running} @{:status :running} @{:status :exited}])
  (put model :questions @[@{"id" "q1"}])
  (def row (status-text))
  (check (string/find "▸ 2 execs" row) row)
  (check (string/find "? 1 question " row) row)
  (def [from] (find |(deep= [:command "execs"] ($ 2)) (model :status-line-links)))
  (check (deep= [:command "execs"] (mouse/footer-link-at model (+ 2 from) (+ 1 (model :status-line-y))))
         "a click on the evals is /execs"))

(deftest "account: a click on the badge opens /account, its slabs read again"
  (def asked (stub-account))
  (def model (frame-model 220 40))
  (put model :client @{})
  (put model :target @{"provider" "nodecode" "model" "cyber-v1" "effort" "medium"})
  (account-meter/refresh model)
  (footer-text model)
  (def [from] (find |(deep= [:command "account"] ($ 2)) (model :footer-links)))
  (frame/update model (msg/mouse :click (+ 2 from) (+ 1 (model :footer-y)) :button :left))
  (def d (dialog/current model))
  (check (and d (= :account (d :kind))) "the badge opens /account")
  (check (= "/api/gateway/account?fresh=1" (last asked)) "read again from nodecode.ai")
  (def rows (frame/compose-frame model))
  (each what ["nodecode.ai account" "Base plan" "● PAYING" "41,188 requests left" "of 50,000" "82%"
              "API credit" "standby" "$12.40" "pays when the plan runs out" "top up at nodecode.ai/account/top-up"
              "threads ●○○○ 1 of 4"]
    (check (rows-carry? rows what) (string "the slabs say " what)))
  (check (some |(and (string/find "Base plan" $) (string/find "API credit" $)) rows) "side by side")
  # Signed out: the dialog says how to sign in.
  (stub-account @{"/api/gateway/account?fresh=1" @{"signed_in" false "meter" :null "free" :null "usage" :null}})
  (dialog/set-dialog model nil)
  (put model :account-meter nil)
  (commands/open-account-dialog model)
  (check (rows-carry? (frame/compose-frame model) "Not signed in to nodecode.ai: /login signs in") "not signed in")
  (check (= "Account" ((dialog/current model) :title)) "titled for the command that opened it"))

(deftest "account: the slabs as plan, credit and an unlimited account draw them"
  (def model (frame-model 140 40))
  (account-meter/note-answer model account-answer)
  (def rows (usage-dialog/account-slab-rows model "" 0))
  (check (= "nodecode.ai account" ((rows 0) :label)) "headed")
  (check (all |($ :heading) (array/slice rows 1)) "the slab lines the arrows pass")
  (check (string/find "Base plan" ((rows 2) :label)) "the plan's name on the first line")
  (def credit-only (merge plan-usage {"pays" "balance" "plan" :null}))
  (put model :account-meter (account-meter/meter-of (merge account-answer {"usage" credit-only})))
  (def credit-rows (usage-dialog/account-slab-rows model ""))
  (check (not (some |(string/find "No plan" ($ :label)) credit-rows)) "no plan is sold: the credit's slab alone")
  (check (some |(string/find "pays for each request" ($ :label)) credit-rows) "credit pays")
  (put model :account-meter (account-meter/meter-of (merge account-answer {"usage" @{"pays" "house" "house" @{"threads" 3 "running" 2}}})))
  (def house (usage-dialog/account-slab-rows model ""))
  (check (some |(string/find "Unlimited" ($ :label)) house) "unlimited")
  (check (some |(string/find "●●○ 2 of 3" ($ :label)) house) "its threads")
  (check (= 3 (account-meter/days-left "2026-12-20T00:00:00Z" (os/mktime {:year 2026 :month 11 :month-day 16 :hours 12}))) "days left")
  # Under grounds each run carries its slab's ground.
  (theme/set-color-profile! :truecolor)
  (def line (account-meter/slab-line [[(lay/seg :text "API credit" :tone :foreground)] nil] 30 :toast-hover))
  (theme/set-color-profile! :none)
  (check (= 30 (lay/segs-display-width line)) "laid its width")
  (check (all |(= ((theme/style-for-tone :toast-hover) :bg) (($ :tone) :bg)) line) "on its ground"))

(deftest "usage: a tab per range, each its own read; Enter on a session opens it"
  (def asked (stub-account @{"/api/gateway/usage?range=all" @{:error "the store is busy"}}))
  (def switched @[])
  (set account-meter/switch-to (fn [model sid &opt title] (array/push switched sid)))
  (def model (frame-model 140 44))
  (put model :client @{})
  (frame/run-slash model "/usage today")
  (def d (dialog/current model))
  (check (= :usage (d :kind)) "the usage dialog")
  (check (= 0 (d :tab)) "on the range asked for")
  (check (deep= @["/api/gateway/usage?range=today" "/api/gateway/usage?range=7d" "/api/gateway/usage?range=30d"
                  "/api/gateway/usage?range=all" "/api/gateway/account?fresh=1"] asked) "that range read first, then the rest")
  (def rows [;(frame/compose-frame model)
             ;(map |(string ($ :label) "  " ($ :detail)) (dialog/picker-visible-rows d))])
  (each what ["Today, $1.25 across 2 sessions." "since Dec 1 · API-equivalent prices" "Spend" "$1.25  at API prices"
              "Model calls" "12  requests to a model" "5 turns" "50.0%  of the prompt reads" "820ms  slow ones 2.4s"
              "Models" "cyber-v1" "Costliest sessions" "Costly today" "src/app" "Folders" "nodecode.ai account" "Base plan"]
    (check (rows-carry? rows what) (string "today says " what)))
  (check (rows-carry? (frame/compose-frame model) "spend · calls · cache hit") "a table's column header still shows")
  (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
  (def starts (seq [words :in ["at API prices" "requests to a model" "of the prompt read" "slow ones" "ended in an error"]
                    :let [line (find |(string/find words $) frame)]]
                (when line (text/display-width (string/slice line 0 (string/find words line))))))
  (check (and (all identity starts) (= 1 (length (distinct starts)))) (string "the stats' words start at one column: " (string/format "%j" starts)))
  (frame/update model (msg/window-size 80 30))
  (def narrow (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? narrow "of the prompt reads") (string "at 80 a stat's words are whole: " (string/join narrow "\n")))
  (frame/update model (msg/window-size 140 44))
  (check (all |(or ($ :heading) (not (string/has-prefix? "Models" (string/trim ($ :label)))))
              (dialog/picker-visible-rows d)) "a table's title is a heading the arrows pass")
  (press model :tab)
  (check (rows-carry? (map |($ :label) (dialog/picker-visible-rows d)) "Costly 7d") "Tab moves to 7 days")
  (press model :tab) (press model :tab)
  (check (rows-carry? (frame/compose-frame model) "Could not read usage") "a refused read says so")
  (press model :tab)
  (def visible (dialog/picker-visible-rows d))
  (put d :selection (find-index |(= "s-costly" (get ($ :value) 1)) visible))
  (press model :enter)
  (check (deep= @["s-costly"] switched) "Enter opens the session")
  (check (nil? (dialog/current model)) "and closes the dialog")
  (frame/run-slash model "/usage fortnight")
  (check (nil? (dialog/current model)) "a range by no name opens nothing")
  (check (string/find "No range named “fortnight”" (status-said model)) "and says so")
  (frame/run-slash model "/usage")
  (check (= 1 ((dialog/current model) :tab)) "alone, seven days"))

(deftest "usage: Today's stat words sit by their values, at the same column as on a tab whose words run longer"
  (stub-account @{"/api/gateway/usage?range=7d"
                  (let [u (usage-answer "7d")] (put u "side_calls" @{"calls" 3}) u)})
  (def model (frame-model 120 36))
  (put model :client @{})
  (frame/run-slash model "/usage today")
  (defn words-at [words]
    (def line (find |(string/find words $) (map mouse/plain-frame-row (frame/compose-frame model))))
    [(text/display-width (string/slice line 0 (string/find "$1.25" line)))
     (text/display-width (string/slice line 0 (string/find words line)))])
  (def [value-at today-at] (words-at "at API prices"))
  (check (= today-at (+ value-at (length "$1.25  "))) (string/format "Today: the words two columns past the value, at %d not %d" (+ value-at 7) today-at))
  (press model :tab)
  (check (rows-carry? (frame/compose-frame model) "of prompt reads, side work included") "7 days counts the side work")
  (def [_ week-at] (words-at "at API prices"))
  (check (= today-at week-at) (string/format "the words start at one column on both tabs: %d and %d" today-at week-at)))

(deftest "usage: a long session title is cut at the stats' column, not widening it"
  (def long-title "A session title long enough to push every stat value far to the right of its name")
  (stub-account @{"/api/gateway/usage?range=7d"
                  (let [u (usage-answer "7d")] (put-in u ["sessions" 0 "title"] long-title) u)})
  # (At 140 too: the other tabs' headlines, whose details yield, widen
  # nothing either.)
  (each w [80 140]
    (def model (frame-model w 30))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def spend (find |(string/find "at API prices" $) frame))
    (def name-at (string/find "Spend" spend))
    (def value-at (string/find "$1.25" spend))
    (check (< (- value-at name-at) 28) (string w ": the value sits by the stats' names: " spend))
    (when (= w 80) (check (rows-carry? frame "…") "the long title cut with a mark"))))

(deftest "usage at 40 and 60: a stat's value stands clean, its words dropped whole, never cut to a bare …"
  (stub-account)
  (each w [40 60]
    (def model (frame-model w 40))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def shown (string w ":\n" (string/join frame "\n")))
    (def spend (find |(string/find "Spend" $) frame))
    (check (and spend (string/has-suffix? "$1.25" (string/trimr (string/replace "█" "" spend)))) shown)
    (each name ["Spend" "Model calls" "Sessions" "Cache hit" "Failed turns"]
      (def line (find |(string/find name $) frame))
      (check (and line (not (string/find "…" line))) (string name ": " shown)))))

(deftest "snapshots-like footer: del is a row key, gone when nothing matches"
  (def model (frame-model 100 30))
  (def d (dialog/open-picker-dialog model "Snapshots" @[(dialog/picker-row :label "alpha" :value 1 :detail "x")] (fn [&] nil)
                                    :searchable true
                                    :footer-hints (fn [d] [["del" "delete"] ["esc" "close"]])))
  (check (rows-carry? (frame/compose-frame model) "delete") "with a row, del offered")
  (type-string model "zq")
  (check (not (rows-carry? (frame/compose-frame model) "delete")) "no row matches: del not offered"))

(deftest "from 11 rows up a turn's answer keeps rows past its status and blank (12 and 13 rows included)"
  (def model (frame-model 40 30))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (each h [11 12 13 14 15 16 18 20]
    (frame/update model (msg/window-size 40 h))
    (frame/compose-frame model)
    (def band ((model :band) :height))
    (check (>= band 4) (string h " rows: the band " band))))

(deftest "a picker's search edits at its caret; an empty search leaves Left/Right to the tabs"
  (def model (frame-model 100 30))
  (def d (dialog/open-picker-dialog model "Things" @[(dialog/picker-row :label "say just" :value 1 :key "a")
                                                     (dialog/picker-row :label "other" :value 2 :key "b")]
                                    (fn [&] nil) :searchable true
                                    :tabs @[@{:label "A" :value "a"} @{:label "B" :value "b"}]))
  (press model :right)
  (check (= 1 (d :tab)) "empty search: Right moves to the next tab")
  (press model :left)
  (check (= 0 (d :tab)) "and Left back")
  (type-string model "say jsut")
  (frame/update model (msg/key "b" :mod msg/mod-alt))
  (check (= 4 (dialog/picker-search-caret d)) "Alt+B: back a word")
  (press model :right) (press model :right)
  (check (= 0 (d :tab)) "Right with a query moves the caret, not the tab")
  (press model :backspace)
  (check (= "say jut" (d :search)) (string "Backspace at the caret: " (d :search)))
  (press model :right)
  (type-string model "s")
  (check (= "say just" (d :search)) (string "typed at the caret: " (d :search)))
  (check (= 1 ((dialog/picker-highlighted-row d) :value)) "the fixed query finds the row")
  (frame/update model (msg/key "a" :mod msg/mod-ctrl))
  (check (= 0 (dialog/picker-search-caret d)) "Ctrl+A: to the start")
  (frame/compose-frame model)
  (def [x _] (dialog/dialog-cursor model))
  (frame/update model (msg/key "e" :mod msg/mod-ctrl))
  (frame/compose-frame model)
  (def [x2 _] (dialog/dialog-cursor model))
  (check (= 8 (- x2 x)) (string "the caret drawn where it stands: " x " → " x2))
  (press model :escape) (press model :escape))

(deftest "organism.note: a notice row once a chat has begun, once per text, never on the landing screen"
  (defn note [model text] (frame/fold-frame model @{"payload" @{"type" "organism.note" "text" text}}))
  (defn notes [model] (filter |(= :system-notice ($ :kind)) (ig/transcript-rows (model :state))))
  (def landing (frame-model 100 24))
  (check (paint/home-screen? landing) "a fresh shell lands on home")
  (note landing "I'm back -- spent on the landing screen")
  (check (empty? (notes landing)) "the landing screen shows no note")
  (check (paint/home-screen? landing) "and stays the landing screen")
  (def model (frame-model 100 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (note model "I'm back -- spent on the landing screen")
  (check (empty? (notes model)) "a note that came to home is spent there")
  (note model "I'm back: the gateway restarted and your turn goes on")
  (def rows (notes model))
  (check (= 1 (length rows)) "a begun chat shows it")
  (check (= "I'm back: the gateway restarted and your turn goes on" ((first rows) :text)) "in the organism's words")
  (check (not (lay/row-notice-bare? (first rows))) "as a notice, not a bare line that reads as a reply")
  (frame/compose-frame model)
  (note model "I'm back: the gateway restarted and your turn goes on")
  (check (= 1 (length (notes model))) "the same text again, as a later attach brings it, shows nothing new"))

(deftest "the footer follows a model or effort that lands, from any shell"
  (def before (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "claude-opus-5-5" "effort" "low"})
  (def model (frame-model 120 24))
  (check (= "low" (get (paint/footer-identity model) 2)) "the footer reads the target once")
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "claude-opus-5-5" "effort" "high"})
  (check (= "low" (get (paint/footer-identity model) 2)) "and holds it")
  (frame/fold-frame model @{"payload" @{"type" "model_changed" "session_id" "s-1"}})
  (check (= "high" (get (paint/footer-identity model) 2)) "a model_changed reads it again")
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "claude-fable-5-2" "effort" "high"})
  (frame/fold-frame model @{"payload" @{"type" "model_changed"}})
  (check (= "claude-fable-5-2" (get (paint/footer-identity model) 1)) "a model too")
  (config/set-in! ["general" "default_model"] before))

(deftest "account: the meter moves with the sign-in and after a turn"
  (def asked (stub-account))
  (def lanes @[])
  (def switched @[])
  (set account-meter/lane-call (fn [model cmd then] (array/push lanes cmd) (then model @{"response" @{"session_id" "s-fresh"}})))
  (set account-meter/switch-to (fn [model sid] (array/push switched sid)))
  (def model (frame-model 120 24))
  (put model :client @{})
  (frame/fold-frame model @{"payload" @{"type" "model_changed" "account" "signed_in"}})
  (check (= "/api/gateway/account" (last asked)) "signed in: read again")
  (check ((account-meter/meter model) :signed-in) "the meter lands")
  (frame/fold-frame model @{"payload" @{"type" "model_changed" "account" "signed_out" "text" "Signed out of nodecode.ai on this machine"}})
  (check (nil? (account-meter/meter model)) "signed out: the meter goes")
  (check (= "create_session" ((first lanes) "type")) "onto a fresh session")
  (check (deep= @["s-fresh"] switched) "switched there")
  (check (= "Signed out of nodecode.ai on this machine" (status-said model)) "the organism's words")
  (array/clear asked)
  (put model :turn-in-flight "t1")
  (frame/fold-event model @{"type" "turn.completed" "payload" @{} "metadata" @{"turn_id" "t1" "occurred_at" "2026-12-11T00:00:00Z"}})
  (check (deep= @["/api/gateway/account"] asked) "a finished turn reads the meter again")
  (put model :replaying true)
  (put model :turn-in-flight "t2")
  (frame/fold-event model @{"type" "turn.failed" "payload" @{} "metadata" @{"turn_id" "t2" "occurred_at" "2026-12-11T00:00:00Z"}})
  (put model :replaying false)
  (check (= 1 (length asked)) "a replayed one does not"))


(deftest "the header's window is the round's model's, its line the organism's 85%"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "100000")
  (def model (frame-model))
  (def state (model :state))
  (put state :session-usage @{:input 1 :output 1})
  (put state :context-usage @{:input 80000 :cached 0 :cache-write 0 :provider "mock" :model "m-header"})
  (def parts (map first (paint/header-status-parts model)))
  (check (find |(= "80.0%/100k" $) parts) (string/format "%j" parts))
  (check (find |(= "evicts at 85k" $) parts) "the line it nears, at the organism's ratio")
  (put state :context-usage @{:input 86000 :cached 0 :cache-write 0 :provider "mock" :model "m-header2"})
  (check (find |(= "evicts next request" $) (map first (paint/header-status-parts model))))
  (put state :context-usage @{:input 86000 :cached 0 :cache-write 0})
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (check (find |(= "ctx 86k" $) (map first (paint/header-status-parts model))) "no model named: no window, the count alone")
  (put state :session-usage @{:input 1 :output 1 :cost-known true :cost 0.4213})
  (check (find |(= "$0.42" $) (map first (paint/header-status-parts model))) "the session's cost, once billed"))

(deftest "the header keeps the session's spend over the cache share beside a long title"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 100 30))
  (def state (model :state))
  (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1"}})
  (ig/apply-event state (ev "turn.input_committed" {"content" "hello" "disposition" "started" "role" "user"}))
  (ig/apply-event state (ev "turn.started" {}))
  (ig/apply-event state (ev "turn.completed" {"text" "ok"}))
  (put model :session-title "Seventy char title ABCDEFGHIJ abcdefghij 0123456789 KLMNOPQRST k")
  (put state :session-usage @{:input 1000 :output 10 :cached 620000 :cost-known true :cost 0.0612})
  (put state :context-usage @{:input 3000 :cached 0 :cache-write 0 :provider "mock" :model "m-wide"})
  (frame/render-state model)
  (defn header-row [] (find |(string/find "Seventy" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (def header (header-row))
  (check (string/find "$0.06" header) (string "the spend shows: " header))
  (frame/update model (msg/window-size 140 30))
  (def wide (header-row))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (check (and (string/find "$0.06" wide) (string/find "cache" wide)) (string "wide, both: " wide)))

(deftest "the landing draws no usage lane, even once the session spent before an /undo"
  (def model (frame-model 100 30))
  (def state (model :state))
  (put state :session-usage @{:input 1000 :output 10 :cached 620000 :cost-known true :cost 0.0112})
  (put state :context-usage @{:input 3000 :cached 0 :cache-write 0})
  (frame/render-state model)
  (def top (string/join (take 3 (map mouse/plain-frame-row (frame/compose-frame model))) "\n"))
  (check (not (string/find "$0.01" top)) (string "no spend on the landing: " top))
  (check (not (string/find "cache" top)) (string "no cache share on the landing: " top)))

(deftest "/help at 30 columns: a description with no room is left out, never a bare … after the name"
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  (frame/update model (msg/window-size 30 10))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def help (find |(string/find "/help" $) rows))
  (check (and help (not (string/find "…" help))) (string "the name alone: " help))
  (frame/update model (msg/window-size 40 12))
  (def wide (find |(string/find "/help" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (check (string/find "Show" wide) (string "at 40 the description shows: " wide)))

(deftest "/themes previews the highlighted theme and Esc restores the engaged one"
  # upstream dispatch.lisp: every highlight move engages the row's theme
  # (picker-row-value row) without persisting; cancel puts the palette back.
  (themes/engage-theme :name "Tungstene" :user-document false)
  (def model (frame-model))
  (commands/open-themes-dialog model)
  (def d (dialog/current model))
  (check (= "Tungstene" ((dialog/picker-highlighted-row d) :value)) "the engaged theme is selected")
  (press model :down) (press model :down)
  (dialog/picker-flush-highlight model)
  (os/sleep 0.3)
  (dialog/picker-flush-highlight model)
  (check (= "Komorebi" themes/engaged-name) "two rows down previews Komorebi")
  (press model :escape)
  (check (= "Tungstene" themes/engaged-name) "Esc engages the theme the dialog opened on")
  (check (nil? (themes/saved-theme-selection)) "a preview persists nothing")
  (themes/engage-theme :name "Tungstene" :user-document false))

(deftest "/themes opens on the engaged theme and paints it, not the first row's"
  (themes/engage-theme :name "Komorebi" :user-document false)
  (def model (frame-model))
  (commands/open-themes-dialog model)
  (dialog/picker-flush-highlight model)
  (os/sleep 0.3)
  (dialog/picker-flush-highlight model)
  (check (= "Komorebi" themes/engaged-name) "the screen stays in the engaged theme")
  (press model :escape)
  (themes/engage-theme :name "Tungstene" :user-document false))

(deftest "a run's title is in the present while a call still runs"
  (defn call [status &opt tool] @{:kind :tool-call :tool-name (or tool "eval") :tool-status status})
  (check (= "Running 1 command…" (lay/group-title @{:members @[(call "running")]})))
  (check (= "Ran 1 command" (lay/group-title @{:members @[(call "success")]})))
  (check (= "Running 1 command, making 1 tool call…" (lay/group-title @{:members @[(call "success") (call "running" "web_search")]})))
  (check (= "Ran 2 commands · 1 failed" (lay/group-title @{:members @[(call "success") (call "error")]})) "a failed call counted")
  (check (= "Ran 1 command · failed" (lay/group-title @{:members @[(call "error")]})) "all failed: never a plain success")
  # The failed call's own row agrees with its run: what it set out to do.
  (defn ls [status] @{:kind :tool-call :tool-name "eval" :tool-status status :error-p (= status "error")
                      :tool-args @{"code" "(sh \"ls /no/such\")"}})
  (check (= "Listed /no/such" (lay/tool-summary-words (ls "success"))))
  (check (= "Listing /no/such" (lay/tool-summary-words (ls "error"))) "a failed list never reads Listed"))

(deftest "an answer that opens on a heading wears its clock on the heading's row"
  (def lines (lay/stamp-transcript-llines [(lay/lline :text "Demo" :role :heading)] "4:23 AM" 100))
  (check (= 1 (length lines)) "no row of its own for the clock")
  (check (= "4:23 AM" (get-in lines [0 :aside :text])))
  (def grid (lay/stamp-transcript-llines [(lay/lline :text "a │ b" :grid true :role :prose)] "4:23 AM" 100))
  (check (= 2 (length grid)) "a table still gets one above it"))

(deftest "a long `label  value' answer line hangs its rows under the value"
  (def ls (composer/status-text-lines "gateway            off — nothing keeps this organism running once its last shell closes" 50))
  (check (= 3 (length ls)) (string/format "%j" ls))
  (check (all |(string/has-prefix? (string/repeat " " 19) $) (array/slice ls 1)) "under the value's column")
  (check (deep= @["plain words that run" "on and on"] (composer/status-text-lines "plain words that run on and on" 20))
         "prose wraps flush"))

(deftest "a status saying work is under way stands until its answer"
  (def model (frame-model 100 30))
  (composer/show-status model "Reading Claude Code…")
  (put-in model [:composer-status :born] (- (os/clock :monotonic) 60))
  (check (composer/active-status model) "still up a minute on")
  (composer/show-status model "done")
  (put-in model [:composer-status :born] (- (os/clock :monotonic) 60))
  (check (nil? (composer/active-status model)) "news goes after its seconds"))

(deftest "sheet: a search matching nothing says so, not that the list is empty"
  (def model (frame-model 120 34))
  (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}] (fn [item] @[]) []
                         :empty-label "Nothing here")
  (type-string model "zzz")
  (def rows (map text/strip-escapes (sheet-rows model)))
  (check (rows-carry? rows "Nothing matches “zzz”") "the search is named")
  (check (not (rows-carry? rows "Nothing here")) "the empty label is not shown")
  (press model :escape)
  (press model :escape))

(deftest "picker: Enter on rows that only inform keeps the dialog"
  (def model (frame-model))
  (dialog/open-picker-dialog model "Facts" [(dialog/picker-row :label "one" :value 1)] nil)
  (press model :enter)
  (check (dialog/current model) "no handler: Enter keeps it open")
  (press model :escape)
  (var took nil)
  (dialog/open-picker-dialog model "Some" [(dialog/picker-row :label "sum" :value [:summary])
                                           (dialog/picker-row :label "pick" :value [:session "s"])]
                             (fn [model v] (when (= :session (first v)) (set took v) (dialog/set-dialog model nil)) nil)
                             :enter-keeps true)
  (press model :enter)
  (check (and (dialog/current model) (nil? took)) "an :enter-keeps dialog stays on a row its handler passes over")
  (press model :down)
  (press model :enter)
  (check (and (nil? (dialog/current model)) (deep= [:session "s"] took)) "and closes on the one it takes"))

(deftest "/changes: with no opener here, Enter says so rather than Opened"
  (def model (frame-model))
  (def was commands/changed-file-opener)
  (set commands/changed-file-opener (fn [uri] (fn [] nil)))
  (check (= "Nothing here opens files: notes.txt" (commands/open-changed-file model "notes.txt")))
  (set commands/changed-file-opener (fn [uri] (fn [] true)))
  (check (= "Opened notes.txt" (commands/open-changed-file model "notes.txt")))
  (set commands/changed-file-opener was))

(deftest "/export never overwrites a file named outright; a chosen name steps past one"
  (def d (string home "/export-target"))
  (util/mkdirp d)
  (spit (string d "/calc.py") "print(1)")
  (spit (string d "/s.md") "old")
  (def [p why] (commands/export-target (string d "/calc.py") "s.md"))
  (check (and (nil? p) (string/find "is already there" why)) "a named file that exists is refused")
  (check (= (string d "/calc.py") ((commands/export-target (string d "/calc.py!") "s.md") 0)) "! replaces it")
  (check (= (string d "/s-2.md") ((commands/export-target d "s.md") 0)) "a folder's chosen name steps past the old export")
  (check (= (string d "/new.md") ((commands/export-target (string d "/new.md") "s.md") 0)) "a new name is written as is")
  (spit (string d "/plain.md") "x")
  (check (nil? ((commands/export-target (string d "/plain") "s.md") 0)) "a bare name's .md file is not replaced unasked"))

(deftest "/themes NAME matches the name ignoring case and hyphens, and says it as the list does"
  (def was (themes/saved-theme-selection))
  (def model (frame-model))
  (type-string model "/themes komorebi")
  (press model :enter)
  (check (= "Theme: Komorebi" (status-said model)) (status-said model))
  (check (= "Komorebi" (themes/saved-theme-selection)) "saved under its own name")
  (type-string model "/themes hello kitty lo fi")
  (press model :enter)
  (check (= "Theme: Hello Kitty Lo-Fi" (status-said model)) (status-said model))
  (themes/save-theme-selection was)
  (themes/engage-theme))

(deftest "/themes with a name nobody knows keeps the line and says how to list them"
  (def model (frame-model))
  (type-string model "/themes nosuch")
  (press model :enter)
  (check (= "/themes nosuch" (string/trim (composer-value model))) (composer-value model))
  (check (string/has-prefix? "No theme named “nosuch”" (status-said model)) (status-said model)))

(deftest "/themes and /details take a name typed short when it names one"
  (def was (themes/saved-theme-selection))
  (def model (frame-model))
  (type-string model "/themes komo")
  (press model :enter)
  (check (= "Theme: Komorebi" (status-said model)) (status-said model))
  (type-string model "/themes hello")
  (press model :enter)
  (check (= "Theme: Hello Kitty Lo-Fi" (status-said model)) (status-said model))
  (type-string model "/details dev")
  (press model :enter)
  (check (= :developer (model :tool-detail)) (string/format "dev is developer: %q" (model :tool-detail)))
  (type-string model "/details std")
  (press model :enter)
  (check (= "/details std" (string/trim (composer-value model))) "std begins neither, and keeps the line")
  (history/replace-composer-text model "")
  (type-string model "/details stand")
  (press model :enter)
  (check (= :standard (model :tool-detail)) (string/format "stand is standard: %q" (model :tool-detail)))
  (themes/save-theme-selection was)
  (themes/engage-theme))

(deftest "the slash menu takes its rows from the band, never the header"
  (def model (frame-model 80 24))
  # A session's header, not the landing's (which heads nothing and lends its rows).
  (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "hi" "disposition" "started" "role" "user"})}}}})
  (frame/compose-frame model)
  (def was ((model :band) :height))
  (type-string model "/")
  (def after (frame/compose-frame model))
  (frame/compose-frame model)
  (check (= 24 (length after)) "the frame keeps its height")
  (check (pos? (model :tray-height)) "the dropdown's rows are counted")
  (check (= (- was (model :tray-height)) ((model :band) :height)) "and come off the band"))

(deftest "picker: Backspace widening a search keeps the row it found"
  (def model (frame-model))
  (def d (dialog/open-picker-dialog model "Words" [(dialog/picker-row :label "beta" :value "beta")
                                                   (dialog/picker-row :label "alpha" :value "alpha")
                                                   (dialog/picker-row :label "alpine" :value "alpine")]
                                    (fn [m v] nil) :searchable true))
  (type-string model "alpi")
  (check (= "alpine" (dialog/picker-highlighted-value d)) "the search finds it")
  (press model :backspace)
  (check (= "alpine" (dialog/picker-highlighted-value d)) "widened, the highlight stays")
  (press model :escape)
  (check (= "alpine" (dialog/picker-highlighted-value d)) "cleared, too")
  (press model :escape))

(deftest "a sheet stops above the composer's box"
  (def [x y w h] (sheet/sheet-box 120 36 84 40 :composer-rows 1))
  (check (<= (+ y h) 30) (string "the sheet ends at row " (+ y h) ", the composer box from 30")))

(deftest "slash menu: a cut description keeps two columns before its key"
  (def model (frame-model 60 16))
  (type-string model "/s")
  (def rows (map text/strip-escapes (frame/compose-frame model)))
  (def row (find |(string/find "ctrl+s" $) rows))
  (check row "the sessions row shows its key")
  (check (string/find "  ctrl+s" row) row))

(deftest "slash menu on a short window: a menu that fits keeps two blanks after its key, as one that scrolls does"
  # Narrow enough that the description fills the row up to the key.
  (each [w h] [[50 12] [56 12] [56 13] [80 12] [50 14]]
    (defn blanks-after-key [typed]
      (def model (frame-model w h))
      (type-string model typed)
      (def row (find |(string/find "ctrl+s" $) (map mouse/plain-frame-row (frame/compose-frame model))))
      # The columns after the key, to the window's edge.
      (and row (length (string/slice row (+ (string/find "ctrl+s" row) (length "ctrl+s"))))))
    (def after (blanks-after-key "/se"))
    (check after (string w "x" h ": /se shows ctrl+s"))
    (check (and after (>= after 2)) (string w "x" h ": " after " blanks after ctrl+s, not two"))))

(deftest "Tab completes a command's fixed words, as it does command names"
  (each [typed want] [["/details d" "/details developer"] ["/usage t" "/usage today"]
                      ["/gc r" "/gc reset"] ["/compact thr" "/compact three quarters"]
                      ["/snapshots sw" "/snapshots switch "] ["/themes ko" "/themes Komorebi"]]
    (def model (frame-model 100 30))
    (type-string model typed)
    (check (rows-carry? (frame/compose-frame model) (string/trimr want)) (string typed ": the menu offers " want))
    (press model :tab)
    (check (= want (composer-value model)) (string typed " + Tab: " (composer-value model))))
  # Two words begun: both offered, the menu's first taken.
  (def model (frame-model 100 30))
  (type-string model "/evict th")
  (def rows (frame/compose-frame model))
  (check (and (rows-carry? rows "/evict three quarters") (rows-carry? rows "/evict through")) "both offered")
  # A word typed whole, or none begun, opens no menu.
  (each typed ["/details developer" "/details x" "/import fo"]
    (def model (frame-model 100 30))
    (type-string model typed)
    (check (nil? (composer/composer-suggestions model)) (string typed ": no menu"))))

(deftest "a panel offers its scroll keys only while rows overflow"
  (defn keys-row [n]
    (def model (frame-model 100 30))
    (dialog/open-picker-dialog model "Out" (seq [i :range [0 n]] (dialog/picker-row :label (string "line" i) :value i)) nil
                               :footer-hints [["esc" "close"] ["↑↓" "scroll"]])
    (find |(string/find "esc  close" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (def few (keys-row 3))
  (check (and few (not (string/find "scroll" few))) few)
  (def many (keys-row 60))
  (check (and many (string/find "↑↓  scroll" many)) many))

(deftest "Esc Esc in one read (Alt+Esc) closes a nested step whole, as two presses would"
  (def model (frame-model 100 30))
  (def outer (dialog/open-picker-dialog model "Outer" [(dialog/picker-row :label "one" :value 1)] nil))
  (dialog/open-picker-dialog model "Inner" [(dialog/picker-row :label "two" :value 2)] nil
                             :on-cancel (fn [model] (dialog/set-dialog model outer)))
  (check (= "Inner" ((dialog/current model) :title)))
  (frame/update model (msg/key :escape :mod msg/mod-alt))
  (check (nil? (dialog/current model)) (string/format "%j" (get (dialog/current model) :title))))

(deftest "a typo that matches nothing and its Backspace leave the picked row where it was"
  (def model (frame-model 120 34))
  (def s (sheet/open-list-sheet model "Cells" @[@{:label "nodecode-acp"} @{:label "nodecode-gemini-acp"} @{:label "nodecode-kiro-acp"}]
                                (fn [item] @[]) [["esc" "close"]]))
  (type-string model "acp")
  (press model :down) (press model :down)
  (check (= "nodecode-kiro-acp" ((sheet/list-sheet-chosen s) :label)))
  (type-string model "x")
  (press model :backspace)
  (check (= "nodecode-kiro-acp" ((sheet/list-sheet-chosen s) :label)) "the sheet keeps the pick")
  (press model :escape) (press model :escape)
  (def d (dialog/open-picker-dialog model "Things" (seq [l :in ["say one" "say two" "say three"]] (dialog/picker-row :label l :value l))
                                    (fn [&] nil) :searchable true))
  (type-string model "say")
  (press model :down) (press model :down)
  (check (= "say three" (dialog/picker-highlighted-value d)))
  (type-string model "q")
  (press model :backspace)
  (check (= "say three" (dialog/picker-highlighted-value d)) "the picker keeps it too")
  (press model :escape) (press model :escape))

(deftest "a line of prose with no detail does not widen the label column"
  (def model (frame-model 80 24))
  (dialog/open-picker-dialog model "Usage"
                             [(dialog/picker-row :label "13 calls were side work, a session's title or a note, $0.01.")
                              (dialog/picker-row :label "Spend" :detail "$1.20 today")
                              (dialog/picker-row :label "First word, typical" :detail "509 ms typical · slow ones 1.2 s")]
                             nil)
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (def spend (find |(string/find "Spend" $) rows))
  (check (and spend (< (- (string/find "$1.20" spend) (string/find "Spend" spend)) 25)) spend)
  (check (find |(string/find "509 ms typical · slow ones 1.2 s" $) rows) "the details whole")
  (press model :escape))

(deftest "ctrl+f at full height on a narrow window says so whole in the key row, and the next key gives the keys back"
  (def model (frame-model 30 8))
  (frame/run-slash model "/help")
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (def said (get-in model [:composer-status :text]))
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find said $) rows) (string/format "the key row says %q whole: %q" said rows))
  (check (not (find |(string/find "at fu" $) rows)) (string/format "never cut: %q" rows))
  (type-string model "model")
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (not (find |(string/find said $) rows)) (string/format "typing gives the key row back: %q" rows))
  # Esc's room is held first: with a search typed it clears it.
  (check (find |(string/find "esc  clear search" $) rows) (string/format "its keys again: %q" rows))
  (press model :escape)
  (press model :escape))

(deftest "ctrl+f over a panel that already shows every row says so, and stays docked"
  (def model (frame-model 100 30))
  (dialog/open-picker-dialog model "Few" (seq [i :range [0 3]] (dialog/picker-row :label (string "r" i) :value i)) nil)
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (not (model :dialog-fullscreen)) "not flipped")
  (check (= "Every row already shows" (get-in model [:composer-status :text])) (string/format "%j" (model :composer-status)))
  (press model :escape)
  # On the landing screen a long list already takes the window's height:
  # its rows scroll, and Ctrl+F says so rather than "every row".
  (dialog/open-picker-dialog model "Many" (seq [i :range [0 80]] (dialog/picker-row :label (string "r" i) :value i)) nil)
  (frame/compose-frame model)
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (= "The panel is at full height: ↑↓ scrolls" (get-in model [:composer-status :text])) (string/format "%j" (model :composer-status)))
  (press model :escape)
  # Over a transcript a long list is capped: full screen shows more.
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (frame/update model (msg/window-size 100 40))
  (dialog/open-picker-dialog model "Many" (seq [i :range [0 80]] (dialog/picker-row :label (string "r" i) :value i)) nil)
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (model :dialog-fullscreen) "more to show: full screen")
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (not (model :dialog-fullscreen)) "and back")
  (press model :escape))

(deftest "ctrl+f on a short window gives the panel every row between header and footer"
  (def model (frame-model 70 22))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (press model "/") (type-string model "help") (press model :enter)
  (defn listed [] (length (filter |(peg/match '(* (any " ") (opt (+ "›" ">")) (any " ") "/" (range "az")) $)
                                  (map mouse/plain-frame-row (frame/compose-frame model)))))
  (def docked (listed))
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (model :dialog-fullscreen) (string "full screen engages: " (status-said model)))
  (check (> (listed) docked) (string "and lists more: " docked " → " (listed)))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def title-at (find-index |(string/find "Shortcuts" $) rows))
  (check (= 2 title-at) (string "one blank row between the header and the panel: " title-at))
  (press model :escape))

(deftest "the landing screen under a panel that shrinks: laid out again, the mark back"
  (def model (frame-model 80 24))
  (frame/compose-frame model)
  # One panel whose rows change in place (a tab switched), as /models' do.
  (def d (dialog/open-picker-dialog model "Tabs" (seq [i :range [0 60]] (dialog/picker-row :label (string "r" i) :value i)) nil))
  (each n [60 13 3]
    (put d :rows (seq [i :range [0 n]] (dialog/picker-row :label (string "r" i) :value i)))
    (dialog/forget-visible-memo d)
    (frame/compose-frame model))
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (some |(string/find "▄  ▄" $) rows) (string/join rows "\n"))
  (press model :escape))

(deftest "dialog: a narrow panel shows its field's value around the caret"
  (def model (frame-model 60 20))
  (def value (string (string/repeat "abcdefghij" 6) "WXYZ"))
  (def d (dialog/picker-dialog :title "Rename session" :input-label "Name" :input value :input-max 64))
  (dialog/set-dialog model d)
  (def row (find |(string/find "Name" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (check (and row (string/find "WXYZ" row) (string/find "…" row)) (string row))
  (def [cx] (dialog/dialog-cursor model))
  (def want (theme/text-display-width (string/slice row 0 (+ 4 (string/find "WXYZ" row)))))
  (check (= cx want) (string "the caret just past the value: " cx " " want))
  (press model :home)
  (def row (find |(string/find "Name" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (check (and row (string/find "Name  abcdefghij" row)) (string "the start again at Home: " row))
  (press model :escape))

(deftest "sheet: stacked, the arrows scroll the open detail rather than change items"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] (seq [i :range [0 60]] [(string (item :label) " line " i) :foreground])) []))
  (frame/compose-frame model)
  (check (s :stacked))
  (press model :right)
  (press model :down) (press model :down)
  (check (= "alpha" ((sheet/list-sheet-chosen s) :label)) "the item stays")
  (frame/compose-frame model)
  (check (= 2 (s :detail-offset)) (string (s :detail-offset)))
  (press model :home)
  (check (= 0 (s :detail-offset)))
  (press model :left) (press model :down)
  (check (= "beta" ((sheet/list-sheet-chosen s) :label)) "back on the list ↓ moves")
  (press model :escape) (press model :escape))

(deftest "sheet: one that fills the width leaves no letter of the transcript beside it"
  (each w [70 80 100 120]
    (def [x _ sw] (sheet/sheet-box w 30 110 32))
    (check (<= x 2) (string w ": the sheet starts at " x ", past the gutter's text"))
    (check (>= (+ x sw) (- w 2)) (string w ": and reaches the right edge")))
  (def [x] (sheet/sheet-box 160 40 110 32))
  (check (> x 6) "a wide window still floats it")
  (each w [80 100 125 129]
    (def model (frame-model w 34))
    (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}] (fn [item] @[["detail" :foreground]]) [])
    (check (= 34 (length (frame/compose-frame model))) (string w ": the sheet paints"))
    (press model :escape)))

(deftest "the header's lane gives way part by part, its occupancy kept longest"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def model (frame-model 62 20))
  (def state (model :state))
  (array/push (state :tail-rows) (ig/make-row {:kind :text :role "user" :text "Run sleep then write hello file" :hydrated true}))
  (put model :session-title "Run sleep then write hello file")
  (put model :transcript-dirty true)
  (put state :session-usage @{:input 5000 :output 10 :cached 4996 :cost-known true :cost 0.01})
  (put state :context-usage @{:input 5000 :cached 4000 :cache-write 0 :provider "mock" :model "m-lane"})
  (each w [56 58 60 62 64 66]
    (frame/update model (msg/window-size w 20))
    (def header (lay/plain-frame-row ((frame/compose-frame model) 1)))
    (check (string/find "%/1M" header) (string w ": " header)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "over a short transcript a long list takes the rows its text leaves blank"
  (def model (frame-model 200 50))
  (array/push (get-in model [:state :tail-rows]) (ig/make-row {:kind :text :role "user" :text "hi" :hydrated true}))
  (put model :transcript-dirty true)
  (frame/compose-frame model)
  (dialog/open-picker-dialog model "Many" (seq [i :range [0 70]] (dialog/picker-row :label (string "r" i) :value i)) nil)
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "hi" $) rows) "the conversation still shows")
  (check (> (count |(peg/match ~(* (any " ") "r" :d) $) rows) 25) (string (count |(peg/match ~(* (any " ") "r" :d) $) rows) " list rows"))
  (press model :escape))

(deftest "dialog: /help's names a few columns past most still line up"
  (def model (frame-model 200 50))
  (commands/open-help-dialog model)
  (var cols @{})
  (for i 0 60
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (each r rows
      (when-let [[name col] (peg/match '(* (any " ") (<- (* "/" (some (range "az")))) (some " ") ($)) r)]
        (when (> (length r) col) (put cols name col))))
    (press model :down))
  (check (cols "/generations") "/generations is listed")
  (def distinct (distinct (values cols)))
  (check (= 1 (length distinct)) (string "every description starts in one column: " (string/format "%q" cols))))

(deftest "slash menu: narrow, aliases then descriptions go rather than cut to a letter"
  (each w [40 44 50 60 80]
    (def model (frame-model w 24))
    (press model "/")
    (def all (map mouse/plain-frame-row (frame/compose-frame model)))
    # The menu's rows, under the composer: the landing's above it are no menu.
    (def rows (array/slice all (inc (find-index |(string/has-prefix? "   > /" $) all))))
    (def menu (filter |(peg/match '(* (any " ") (opt (+ "›" ">")) (any " ") "/" (range "az")) $) rows))
    (check (>= (length menu) 4) (string w ": the menu shows"))
    (each r menu
      (when-let [cut (string/find "…" r)]
        (def start (last (string/find-all "  " (string/slice r 0 cut))))
        (check (>= (- cut start 2) 8) (string w ": no description cut to a word or two: " r))))))

(deftest "slash menu at 70: an alias does not cut the descriptions to a fragment"
  (def model (frame-model 70 40))
  (press model "/")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def r (find |(string/find "/sessions" $) rows))
  (check (and r (string/find "Pick a session and switch to it" r)) (string "a description whole: " r))
  (press model :escape))

(deftest "history: while a search is typed the footer says Esc clears it"
  (def model (frame-model 100 24))
  (put model :history-loaded true)
  (put model :prompt-history @["fix it" "write tests"])
  (commands/open-prompt-history-dialog model)
  (defn keys-row [] (find |(string/find " esc" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (check (string/find "esc/ctrl+r  close" (or (keys-row) "")) (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (type-string model "fix")
  (check (string/find "esc  clear search" (keys-row)) (keys-row))
  (check (not (string/find "close" (keys-row))) (keys-row)))

(deftest "sheet: /cells names a long folder by its end, never broken mid-name"
  (def long (string home "/a-rather-long-folder/that-goes-on/and-on-and-on/cells/channel-kit"))
  (set cells-sheet/api-call (fn [model method path body then]
                              (then model @{"cells" @[@{"name" "kit" "description" "kit" "source" "made" "on" true
                                                        "started" true "folder" long}]})))
  (def model (frame-model 100 30))
  (press model "/") (type-string model "cells") (press model :enter)
  (def rows (sheet-rows model))
  (def line (find |(string/find "Folder: " $) rows))
  (check line "the folder line shows")
  (check (and line (string/find "/cells/channel-kit" line)) (string "named by its end: " line))
  (check (= 1 (count |(string/find "kit" (string/slice $ (min (length $) 40))) rows)) "no piece of it on a line of its own")
  (press model :escape))

(deftest "dialog: short details leave their room to the labels"
  (def model (frame-model 50 24))
  (dialog/open-picker-dialog model "Pick"
                             (seq [i :range [0 12]] (dialog/picker-row :label (string "A fairly long title number " i) :detail "1h ago" :value i))
                             (fn [&] nil))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "A fairly long title number 1  ") (string/join rows "\n"))
  (press model :escape))

(deftest "slash menu: Backspace keeps the row picked, as a picker's search does"
  (def model (frame-model 100 30))
  (type-string model "/se")
  (press model :down)
  (def picked (get (composer/selected-suggestion model) :text))
  (check (not= 0 (model :suggestion-selection)) "a row below the top picked")
  (press model :backspace)
  (check (= picked (get (composer/selected-suggestion model) :text)) (string "still " picked ", not the top"))
  (type-string model "t")
  (check (= 0 (model :suggestion-selection)) "a narrowing seats the best match on top"))

(deftest "slash menu: Ctrl+C then Ctrl+P opens it on its top row, not the row left"
  (def model (frame-model 100 30))
  (type-string model "/")
  (each _ (range 5) (press model :down))
  (check (= 5 (model :suggestion-selection)) "moved down")
  (frame/update model (msg/key "c" :mod msg/mod-ctrl))
  (check (= "" (composer-value model)) "the draft cleared")
  (frame/update model (msg/key "p" :mod msg/mod-ctrl))
  (check (= "/" (composer-value model)))
  (check (= 0 (model :suggestion-selection)) "the menu opens on its top row"))

(deftest "dialog: a field's context wraps at its words instead of being cut"
  (def model (frame-model 60 20))
  (commands/rename-session model "s-slash" "old")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "first prompt's line names it") (string/join rows "\n"))
  (check (rows-carry? rows "One line, cut at a word") "its start too")
  (press model :escape))

(deftest "slash menu: a row with no key takes the key lane for its words"
  (def model (frame-model 60 20))
  (type-string model "/")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "Start a fresh session") (string/join rows "\n"))
  (check (rows-carry? rows "ctrl+s") "a row's key still shows"))

(deftest "composer: Up over a draft no earlier prompt starts says so"
  (def model (frame-model 100 30))
  (put model :prompt-history @["hello there"])
  (type-string model "next idea")
  (press model :up)
  (check (= "next idea" (composer-value model)) "the draft stays")
  (check (string/find "No earlier prompt starts with “next idea”" (status-said model)) (status-said model))
  )

(deftest "dialog: under a docked panel the band's scroll bar steps aside for the panel's"
  (def model (frame-model 100 30))
  (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "long" "disposition" "started" "role" "user"})}}))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
  (frame/update model (frame-of {"type" "item_delta" "turn_id" "t1"
                                 "delta" {"type" "text" "text" (string/join (seq [i :range [0 80]] (string "line " i)) "\n\n")}}))
  (frame/update model (msg/tick))
  (check (rows-carry? (map mouse/plain-frame-row (frame/compose-frame model)) "▐") "a long transcript has its bar")
  (commands/open-help-dialog model)
  (frame/compose-frame model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (not (rows-carry? rows "▐")) (string/join rows "\n"))
  (press model :escape))

(deftest "header: another session's rename does not name this one"
  (def model (frame-model 100 30))
  (put model :session-title "mine")
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "session_titled" "session_id" "s-other" "title" "theirs"}}})
  (check (= "mine" (model :session-title)) "another session's name stays off this header")
  (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "session_titled" "session_id" "s-slash" "title" "renamed"}}})
  (check (= "renamed" (model :session-title)) "this session's rename shows"))

(deftest "dialog: End and PgDn over a list that ends on a spacer land on its last row"
  (def model (frame-model 100 30))
  (dialog/open-picker-dialog model "Things"
                             [(dialog/picker-row :label "first" :value 1) (dialog/picker-row :label "second" :value 2)
                              (dialog/picker-row :label "last" :value 3) (dialog/picker-row :label "" :heading true)]
                             (fn [&] nil))
  (press model :end)
  (check (= 3 ((dialog/picker-highlighted-row (dialog/current model)) :value)) "End: the last row, not the top")
  (press model :home)
  (press model :page-down)
  (check (= 3 ((dialog/picker-highlighted-row (dialog/current model)) :value)) "PgDn: the last row")
  (press model :escape))

(deftest "slash menu: on a short window PgDn and PgUp move by the rows the menu shows, skipping none"
  (def model (frame-model 100 14))
  (type-string model "/")
  (frame/compose-frame model)
  (def visible ((model :dropdown-window) 1))
  (check (< visible composer/dropdown-max-rows) (string "a short window shows fewer rows: " visible))
  (var last-shown (dec visible))
  (repeat 3
    (press model :page-down)
    (frame/compose-frame model)
    (def [top _] (model :dropdown-window))
    (check (<= top (inc last-shown)) (string "no row skipped: shown up to " last-shown ", now from " top))
    (set last-shown (+ top visible -1)))
  (check (= (* 3 visible) (model :suggestion-selection)) (string (model :suggestion-selection)))
  (press model :page-up)
  (check (= (* 2 visible) (model :suggestion-selection)) (string (model :suggestion-selection)))
  (press model :escape))

(deftest "slash menu: once scrolled, Up moves the highlight inside the window and PgUp seats it on the top row"
  (def model (frame-model 80 24))
  (type-string model "/")
  (frame/compose-frame model)
  (def visible ((model :dropdown-window) 1))
  (repeat (+ visible 2) (press model :down) (frame/compose-frame model))
  (def [top _] (model :dropdown-window))
  (check (= (+ visible 2) (model :suggestion-selection)) (string (model :suggestion-selection)))
  (check (= 3 top) (string "scrolled to hold the highlight on the last row: " top))
  (press model :up)
  (frame/compose-frame model)
  (check (= top ((model :dropdown-window) 0)) (string "Up moves the highlight, the list holds still: " ((model :dropdown-window) 0)))
  (press model :page-up)
  (frame/compose-frame model)
  (check (= (model :suggestion-selection) ((model :dropdown-window) 0))
         (string "PgUp: the highlight on the window's top row, at " (model :suggestion-selection) " from " ((model :dropdown-window) 0)))
  (press model :escape))

(deftest "slash menu: Esc over a lone / takes the / with the menu"
  (def model (frame-model 100 30))
  (frame/update model (msg/key "p" :mod msg/mod-ctrl))
  (check (= "/" (composer-value model)))
  (press model :escape)
  (check (= "" (composer-value model)) "the palette's / goes with it")
  (frame/update model (msg/key "p" :mod msg/mod-ctrl))
  (check (= "/" (composer-value model)) "and Ctrl+P opens it again")
  (type-string model "he")
  (press model :escape)
  (check (= "/he" (composer-value model)) "a typed command stays to fix"))

(deftest "/help: a key with several chords shows one in the key column, the rest after its words"
  (def model (frame-model 120 36))
  (def rows (commands/help-dialog-rows model))
  (def many (find |(and ($ :detail) (string/find " · also " ($ :detail))) rows))
  (check many "some binding has more than one chord")
  (check (not (string/find " / " (many :label))) (string "one chord in the column: " (many :label)))
  (check (string/find (many :label) (many :search)) "a search finds every chord"))

(deftest "dialog: full screen is the dialog's it was pressed in, not every later one's"
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  # As Ctrl+F leaves it where there is more to show.
  (put model :dialog-fullscreen true)
  (press model :escape)
  (dialog/open-picker-dialog model "Things" [(dialog/picker-row :label "one" :value 1)] (fn [&] nil))
  (check (not (model :dialog-fullscreen)) "the next dialog opens docked")
  (press model :escape))

(deftest "/help: Ctrl+D's quit says it is an empty prompt's; a developer view's empty string shows no output row"
  (def model (frame-model 120 36))
  (def quit (find |(= "Ctrl+Q" ($ :label)) (commands/help-dialog-rows model)))
  (check (and quit (string/find "Ctrl+D (empty prompt)" (quit :detail))) (string/format "%q" (and quit (quit :detail))))
  (check (empty? (lay/tool-output-llines @{:text "\"\""} 80)) "a call that returned \"\" shows no ⎿ row")
  (check (= 1 (length (lay/tool-output-llines @{:text "\"x\""} 80))) "one that returned text does"))

(deftest "a tall dialog on a short window sits under the header, no blank rows over it"
  (def model (frame-model 50 16))
  (ig/ingest-submitted-prompt (model :state) "Reply with the word hi")
  (dialog/open-picker-dialog model "Things" (seq [i :range [0 30]] (dialog/picker-row :label (string "item" i) :value i))
                             (fn [&] nil) :footer-hints [["enter" "open"] ["esc" "close"]])
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (not (empty? (string/trim (rows 0)))) (string "the header holds the top row: " (string/format "%q" rows)))
  (check (string/find "Reply with" (rows 0)) (string "the session's title in it: " (rows 0)))
  # Docked, the panel already reaches as far as full screen would: one
  # blank row (its own top) under the header, then its title.
  (check (string/find "Things" (rows 2)) (string/format "the panel's title on the third row: %q" rows))
  (check (not (dialog/dialog-fullscreen-hint model (dialog/current model))) "full screen would show no more"))

(deftest "the landing tip: the first run's first, later ones vary from launch to launch"
  (def hist (paths/home "composer-history"))
  (def kept (try (slurp hist) ([_] nil)))
  (try (os/rm hist) ([_] nil))
  (check (= (first paint/home-tips) (paint/home-tip (frame-model 100 30))) "the first run's tip says what to try")
  (util/mkdirp (paths/home))
  (spit hist "\"hello\"\n")
  (def seen @{})
  (for _ 0 40 (put seen (paint/home-tip (frame-model 100 30)) true))
  (check (> (length seen) 2) (string "once a prompt was sent, launches vary: " (length seen) " tips seen"))
  (if kept (spit hist kept) (os/rm hist)))

(deftest "slash: Esc in what /gateway opened comes back to /gateway, on that row"
  (def model (frame-model))
  (def real commands/open-settings)
  (varfn commands/open-settings [model &opt at]
    (dialog/open-picker-dialog model "Settings" [{:label "x" :value 1}] (fn [&] nil)))
  (defer (varfn commands/open-settings [model &opt at] (real model at))
    (commands/open-gateway-dialog model)
    (press model :down) (press model :down) (press model :down)
    (press model :enter)
    (check (= "Settings" ((dialog/current model) :title)) "the channels open")
    (press model :escape)
    (def d (dialog/current model))
    (check (and d (= "Gateway" (d :title))) "Esc is back in Gateway")
    (check (= 3 (d :selection)) "on the row that opened it")
    (press model :escape)
    (check (nil? (dialog/current model)) "a second Esc closes it")))

(deftest "sheet: a sheet /gateway opened says esc back, as Esc goes back"
  (def model (frame-model))
  (def real commands/open-settings)
  (varfn commands/open-settings [model &opt at]
    (sheet/open-list-sheet model "Settings" @[@{:label "Theme"}] (fn [item] @[]) [["enter" "change"] ["esc" "close"]]))
  (defer (varfn commands/open-settings [model &opt at] (real model at))
    (commands/open-gateway-dialog model)
    (press model :down) (press model :down) (press model :down)
    (press model :enter)
    (def frame (string/join (map text/strip-escapes (sheet-rows model)) "\n"))
    (check (string/find "esc  back" frame) "the key row names the way back")
    (check (not (string/find "esc  close" frame)) "not a close"))
  (def model (frame-model))
  (sheet/open-list-sheet model "Settings" @[@{:label "Theme"}] (fn [item] @[]) [["enter" "change"] ["esc" "close"]])
  (check (string/find "esc  close" (string/join (map text/strip-escapes (sheet-rows model)) "\n"))
         "opened on its own, Esc closes it"))

(deftest "sheet: Up and Down wrap at a list sheet's ends, the heading over the first row shown"
  (def model (frame-model 100 14))
  (def s (sheet/open-list-sheet model "Things"
                                @[@{:label "General" :heading true}
                                  ;(seq [i :range [0 20]] @{:label (string "row " i)})]
                                (fn [item] @[]) []))
  (press model :up)
  (check (= 20 (s :sel)) "Up on the first comes round to the last")
  (press model :down)
  (check (= 1 (s :sel)) "Down on the last comes round to the first")
  (frame/compose-frame model)
  (press model :page-down) (press model :page-down)
  (frame/compose-frame model)
  (check (pos? (s :offset)) "scrolled")
  (press model :home)
  (def rows (sheet-rows model))
  (check (= 0 (s :offset)) "back at the top")
  (check (rows-carry? rows "General") "its heading shows again")
  (press model :escape))

(deftest "a long answer's search finds words in a fact, its wrapped rows kept with it"
  (def model (frame-model 60 24))
  (def long-fact (string "Store: " (string/repeat "the history file holds every session and turn " 3)))
  (dialog/show-answer-list model (string/join ["Gateway: running on 127.0.0.1" long-fact "Model: none chosen" "Keys: two saved"] "\n") "Doctor")
  (frame/compose-frame model)
  (def d (dialog/current model))
  (def all (length (dialog/picker-visible-rows d)))
  (check (> all 4) "the long fact wraps to rows of its own")
  (type-string model "session")
  (def shown (map |($ :label) (dialog/picker-visible-rows d)))
  (check (= (- all 3) (length shown)) (string/format "every row of the fact and only those: %q" shown))
  (check (string/has-prefix? "Store:" (first shown)) "in order, its first row first")
  (press model :escape)
  (type-string model "gtwy")
  (check (empty? (dialog/picker-visible-rows d)) "letters in order are no match")
  (press model :escape) (press model :escape))

(deftest "a long answer's wrapped fact is one row to the arrows, lifted whole"
  (def model (frame-model 60 24))
  (def long-fact (string "Store: " (string/repeat "the history file holds every session and turn " 3)))
  (dialog/show-answer-list model (string/join ["Gateway: running" long-fact "Model: none chosen"] "\n") "Doctor")
  (def d (dialog/current model))
  (defn at [] ((dialog/picker-highlighted-row d) :label))
  (check (string/has-prefix? "Gateway" (at)) (at))
  (press model :down)
  (check (string/has-prefix? "Store:" (at)) (at))
  (press model :down)
  (check (string/has-prefix? "Model:" (at)) (string "one press passes the whole fact: " (at)))
  (press model :up)
  (check (string/has-prefix? "Store:" (at)) (string "and Up comes back to its first row: " (at)))
  (press model :escape))

(deftest "sheet: a narrow stacked sheet keeps → details over its other keys"
  (def model (frame-model 60 24))
  (def s (sheet/open-list-sheet model "Cells" @[@{:label "one"} @{:label "two"}] (fn [item] @[["words" nil]])
                                [["space" "on/off"] ["enter" "install"] ["ctrl+r" "restart"] ["tab" "hub"] ["esc" "close"]]))
  (put s :stacked true)
  (def ks (sheet/sheet-keys s))
  (check (deep= ["→" "details"] (tuple ;(ks 0))) (string/format "%q" ks))
  (press model :escape))

(deftest "a turn ending under an open dialog leaves its keys; Completed waits in the composer"
  (def model (frame-model 100 30))
  (press model "/") (type-string model "help") (press model :enter)
  (check (dialog/current model) "/help is open")
  (press model :down)
  (put model :turn-in-flight "t1")
  (frame/fold-event model @{"type" "turn.completed" "payload" @{} "metadata" @{"turn_id" "t1" "occurred_at" "2026-12-11T00:00:00Z"}})
  (def rows (frame/compose-frame model))
  (check (rows-carry? rows "navigate") "the dialog's keys stay")
  (check (= "Completed" (status-said model)) "said all the same")
  (press model :escape))

(deftest "a tall dialog opened mid-turn on a short window keeps the turn's live bar"
  (each [w h] [[80 24] [60 20] [60 16] [60 14] [50 12] [80 30]]
    (def model (frame-model w h))
    (ig/ingest-submitted-prompt (model :state) "write a story")
    (put model :turn-in-flight "t1")
    (press model "/") (type-string model "help") (press model :enter)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find "waiting on the model" $) rows) (string w "x" h " the live bar shows: " (string/join rows "\n")))
    (put model :turn-in-flight nil)
    (press model :escape)))

(deftest "a docked list scrolled by a squeeze comes back to its top when the window grows"
  (def model (frame-model 120 36))
  (press model "/") (type-string model "help") (press model :enter)
  (def d (dialog/current model))
  (repeat 7 (press model :down))
  (frame/compose-frame model)
  (check (zero? (d :view-offset)) "tall: the list starts at its top")
  (frame/update model (msg/window-size 30 10))
  (frame/compose-frame model)
  (check (pos? (d :view-offset)) "squeezed, it scrolls to the selection")
  (frame/update model (msg/window-size 200 60))
  (frame/compose-frame model)
  (check (zero? (d :view-offset)) "grown again, the top shows")
  (press model :escape))

(deftest "Ctrl+L asks the loop for a whole repaint, a dialog open or not"
  (def model (frame-model))
  (def [_ cmd] (frame/update model (msg/key "l" :mod msg/mod-ctrl)))
  (check (and cmd (msg/is? (cmd) :repaint)) "with no dialog")
  (press model "/") (type-string model "help") (press model :enter)
  (def [_ cmd2] (frame/update model (msg/key "l" :mod msg/mod-ctrl)))
  (check (and cmd2 (msg/is? (cmd2) :repaint)) "over /help")
  (check (dialog/current model) "the dialog stays")
  (press model :escape))

(deftest "a search placeholder too wide for a narrow panel ends with …"
  (def model (frame-model 30 12))
  (dialog/open-picker-dialog model "Things" [(dialog/picker-row :label "one" :value 1)] nil
                             :searchable true :search-placeholder "Type to search every one of the many things…")
  (def row (find |(string/find "Type to" $) (frame/compose-frame model)))
  (check (and row (string/find "…" row)) (string/format "%q" row))
  (press model :escape))

(deftest "Enter over a list with no rows keeps the dialog; /cells with an unknown word says what it takes"
  (def model (frame-model))
  (def picked @[])
  (dialog/open-picker-dialog model "Models" @[] (fn [model v] (array/push picked v) nil) :empty-label "No models found")
  (press model :enter)
  (check (dialog/current model) "the dialog stays: there was no row to take")
  (check (empty? picked) "nothing taken")
  (press model :escape)
  (press model "/") (type-string model "cells foo bar") (press model :enter)
  (check (string/find "/cells takes a cell's NAME" (status-said model)) (status-said model)))

(deftest "the session a folder's shell was left on is kept for -c, per folder"
  (gw/note-left-session! "/work/a" "s-one")
  (gw/note-left-session! "/work/b" "s-two")
  (gw/note-left-session! "/work/a" "s-three")
  (check (= "s-three" (gw/left-session "/work/a")) "the last one left in that folder")
  (check (= "s-two" (gw/left-session "/work/b")) "each folder its own")
  (check (nil? (gw/left-session "/work/c")) "none for a folder never left"))

(deftest "Shift+Tab over the slash menu steps up it, the effort left be"
  (def model (frame-model))
  (def effort-calls @[])
  (press model "/")
  (press model :down) (press model :down)
  (def before ((composer/selected-suggestion model) :text))
  (frame/update model (msg/key :tab :mod msg/mod-shift))
  (check (composer/composer-suggestions model) "the menu stays")
  (check (not= before ((composer/selected-suggestion model) :text)) "the highlight moved up")
  (press model :escape))

(deftest "sheet: the search edits at a caret that moves, and the field paints it there"
  (def model (frame-model 120 34))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"} @{:label "gamma"}]
                                (fn [item] @[]) []))
  (type-string model "gmma")
  (frame/compose-frame model)
  (def end-x ((s :caret) 0))
  (press model :left) (press model :left) (press model :left)
  (check (= 1 (sheet/query-caret s)) "Left walks the caret back")
  (frame/compose-frame model)
  (check (= (- end-x 3) ((s :caret) 0)) "the field paints the caret where it stands")
  (type-string model "a")
  (check (= "gamma" (s :query)) "a typo mended mid-word, not backspaced through")
  (check (= "gamma" ((sheet/list-sheet-chosen s) :label)) "and the search finds it")
  (frame/update model (msg/key "a" :mod msg/mod-ctrl))
  (press model :delete)
  (check (= "amma" (s :query)) "Ctrl+A then Delete edits at the start")
  (press model :escape)
  (check (= "" (s :query)) "Esc still clears it")
  (press model :left)
  (check (= "" (s :query)) "with no query the arrows leave it alone")
  (press model :escape))

(deftest "slash: /exit with words keeps the session; an alias refused keeps its own word; /help WORDS searches; /think RUNG sets it"
  (def model (frame-model 100 30))
  (def [_ cmd] (commands/execute-slash-command model "/exit now"))
  (check (nil? cmd) "no quit")
  (check (= "/exit now" (editor/value (model :editor))) "the line stays")
  (check (= "/exit takes no argument; /exit alone quits" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/new x")
  (check (= "/new x" (editor/value (model :editor))) "the alias typed comes back, not /clear")
  (check (string/has-prefix? "/new takes no argument" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/help models")
  (check (= "models" ((dialog/current model) :search)) "the shortcuts, searched")
  (dialog/set-dialog model nil)
  (def was commands/api-call)
  (def posted @[])
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["low" "medium" "high"]})
                             (do (array/push posted body) (then model @{})))))
  (commands/execute-slash-command model "/effort high")
  (check (deep= @[{"effort" "high"}] posted) (string/format "%q" posted))
  (check (= "Reasoning effort: high" ((composer/active-status model) :text)))
  (commands/execute-slash-command model "/think lots")
  (check (= 1 (length posted)) "an unoffered rung is not set")
  (check (= "/think lots" (editor/value (model :editor))) "the line comes back")
  (set commands/api-call was))

(deftest "dialog: in /help one click picks a row, a second on it runs it"
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  (def d (dialog/current model))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "/themes" $) rows))
  (def x (string/find "/themes" (rows y)))
  (def click |(each kind [:click :release] (frame/update model (msg/mouse kind (+ x 2) (+ y 1) :button :left))))
  (click)
  (check (= d (dialog/current model)) "one click leaves the list open")
  (check (string/find "/themes" ((dialog/picker-highlighted-row d) :label)) "on the row clicked")
  (click)
  (check (not= d (dialog/current model)) "a second click on it runs it"))

(deftest "dialog: any picker's row runs on a second click, never a stray first one"
  (def model (frame-model 100 30))
  (def picked @[])
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "Alpha" :value :a) (dialog/picker-row :label "Beta" :value :b)]
                             (fn [model v] (array/push picked v) nil))
  (def d (dialog/current model))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "Beta" $) rows))
  (def x (string/find "Beta" (rows y)))
  (def click |(each kind [:click :release] (frame/update model (msg/mouse kind (+ x 2) (+ y 1) :button :left))))
  (click)
  (check (and (= d (dialog/current model)) (empty? picked)) "one click (a window's focus, say) runs nothing")
  (check (= :b ((dialog/picker-highlighted-row d) :value)) "it picks the row")
  (click)
  (check (deep= @[:b] picked) "a second on it runs it"))

(deftest "dialog: while a search is typed, Esc's hint says it clears it, whatever Esc does after"
  (def model (frame-model 100 30))
  (dialog/open-picker-dialog model "Connect" [(dialog/picker-row :label "Google" :value :g)] (fn [&] nil)
                             :searchable true :footer-hints [["enter" "select"] ["esc" "skip"] ["↑↓" "navigate"]])
  (def footer |(string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "esc  skip" (footer)) (footer))
  (each c ["g" "o" "o"] (frame/update model (msg/key c :text c)))
  (check (and (string/find "esc  clear search" (footer)) (not (string/find "esc  skip" (footer)))) (footer)))

(deftest "dialog: a field's limit counts characters, not bytes"
  (def model (frame-model 100 30))
  (def d (dialog/picker-dialog :title "Rename session" :input-label "Name" :input "" :input-max 4))
  (dialog/set-dialog model d)
  (each c ["日" "本" "語" "名" "前"] (frame/update model (msg/key c :text c)))
  (check (= "日本語名" (d :input)) (d :input))
  (dialog/dialog-input-insert d "xyz")
  (check (= "日本語名" (d :input)) "a paste past the limit adds nothing")
  (frame/update model (msg/key :backspace))
  (dialog/dialog-input-insert d "éèê")
  (check (= "日本語é" (d :input)) "a paste fills what room is left, cut on a character"))

(deftest "slash: every refused argument keeps the line to fix"
  (def model (frame-model 100 30))
  (each line ["/usage bogus" "/details bogus" "/cells board" "/evict lots"]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (= line (editor/value (model :editor))) line)
    (check (get-in model [:composer-status :error-p]) (string line " is refused"))))

(deftest "a turn running keeps its live bar under a panel of any height at 80x24"
  (each n [6 8 9 10 11 12 13 14]
    (def model (frame-model 80 24))
    (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
    (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
    (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "long" "disposition" "started" "role" "user"})}}))
    (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
    (frame/update model (frame-of {"type" "item_delta" "turn_id" "t1"
                                   "delta" {"type" "text" "text" (string/join (seq [i :range [0 80]] (string "line " i)) "\n\n")}}))
    (frame/update model (msg/tick))
    (dialog/open-picker-dialog model "Context" (seq [i :range [0 n]] (dialog/picker-row :label (string "row " i))) nil)
    (frame/compose-frame model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find "streaming" $) rows) (string n " rows: the live bar shows: " (string/join rows "\n")))))

(deftest "a resize while scrolled up in a long answer keeps the place in its text"
  (def model (frame-model 100 30))
  (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
  (defn frame-of [payload] @{:type :gateway-frame :frame {"payload" payload}})
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.input_committed" {"content" "long" "disposition" "started" "role" "user"})}}))
  (frame/update model (frame-of {"type" "session_stream_event" "frame" {"event" (ev "turn.started" {"model" "m1" "provider" "mock"})}}))
  (def text (string/join (seq [i :range [0 120]] (string "item" i " " (string/repeat "word " 14))) "\n\n"))
  (frame/update model (frame-of {"type" "item_delta" "turn_id" "t1" "delta" {"type" "text" "text" text}}))
  (frame/update model (msg/tick))
  (frame/compose-frame model)
  (repeat 3 (press model :page-up))
  (defn top-item []
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (some |(when-let [m (peg/match ~(* (any (if-not "item" 1)) "item" (<- :d+)) $)] (scan-number (m 0))) rows))
  (def before (top-item))
  (frame/update model (msg/window-size 60 20))
  (def narrow (top-item))
  (check (and before narrow (<= (math/abs (- before narrow)) 3)) (string "item " before " at 100, item " narrow " at 60"))
  (frame/update model (msg/window-size 100 30))
  (check (<= (math/abs (- before (top-item))) 3) "and back"))

(deftest "/help: Right on a command reads its longer help, Esc back on its row with the search kept"
  (def model (frame-model 80 24))
  (commands/open-help-dialog model)
  (type-string model "export")
  (check (string/find "→  more" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "the hint offers more")
  (press model :right)
  (def page (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (= "/export" ((dialog/current model) :title)) ((dialog/current model) :title))
  (check (string/find "named after the session" page) page)
  (press model :escape)
  (check (string/has-prefix? "Shortcuts" ((dialog/current model) :title)) "back on the list")
  (check (= "export" ((dialog/current model) :search)) "its search kept")
  (check (= "/export" ((dialog/picker-highlighted-row (dialog/current model)) :label)) "on its row")
  (press model :escape))

(deftest "a name of any length (a session's title) reads whole where its own detail leaves room"
  (def model (frame-model 100 24))
  (dialog/open-picker-dialog model "Usage"
                             [(dialog/picker-row :label "Spend" :detail "$1.25  at API prices")
                              (dialog/picker-row :label "First word, typical" :detail "820ms  slow ones 2.4s")
                              (dialog/picker-row :label "Costliest sessions" :detail "enter opens one" :heading true)
                              (dialog/picker-row :label "  Create notes.txt containing alpha" :detail "a/work · 2.4s · $0.01" :no-size true :value 1)
                              (dialog/picker-row :label "  Tokyo" :detail "a/work · 1.0s · $0.00" :no-size true :value 2)]
                             nil)
  (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? frame "Create notes.txt containing alpha") (string/join frame "\n"))
  (def at (seq [w :in ["a/work · 2.4s" "a/work · 1.0s"] :let [l (find |(string/find w $) frame)]]
            (text/display-width (string/slice l 0 (string/find w l)))))
  (check (= 1 (length (distinct at))) (string/format "the titles' details in one column: %j" at))
  (def stat (find |(string/find "at API prices" $) frame))
  (check (< (string/find "$1.25" stat) 40) "the stats keep their own narrow column")
  (press model :escape))

(deftest "slash: help, --help or -h after a command that takes words is its usage, never a value"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def called @[])
  (set commands/api-call (fn [model method path & _] (array/push called path) nil))
  (each [line usage] [["/rename help" "Usage: /rename [NAME] · "] ["/rename --help" "Usage: /rename [NAME] · "]
                      ["/export -h" "Usage: /export [PATH] · "] ["/btw help" "Usage: /btw QUESTION · "]
                      ["/compact HELP" "Usage: /compact [all|half|quarter|three quarters|PERCENT|through TURN] · "]
                      ["/themes help" "Usage: /themes [THEME] · "] ["/quit help" "Usage: /quit · "]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (commands/execute-slash-command model line)
    (check (= (string (first (string/split " " line)) " ") (editor/value (model :editor))) (string line ": the command comes back to type on"))
    (check (string/has-prefix? usage (status-said model)) (string line ": " (status-said model)))
    (check (nil? (dialog/current model)) (string line ": nothing opens")))
  (check (empty? called) (string/format "nothing named, exported or asked: %q" called))
  (check (not (os/stat (string (os/cwd) "/-h.md"))) "no -h.md written")
  (set commands/api-call was))

(deftest "slash: words after -h or --help still ask for the usage, never a file named `-h extra'"
  (def model (frame-model 100 30))
  (each line ["/export -h extra" "/export --help me" "/EXPORT -H  two words"]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (= (string (first (string/split " " line)) " ") (editor/value (model :editor))) (string line ": the command comes back to type on"))
    (check (string/has-prefix? "Usage: /export [PATH] · " (status-said model)) (string line ": " (status-said model))))
  (check (not (os/stat (string (os/cwd) "/-h extra.md"))) "no `-h extra.md' written")
  (check (slash/help-word? "help") "help alone is a help word")
  (check (not (slash/help-word? "help me with this")) "help then words stays words, a question or a name"))

(deftest "slash: `/ words', a blank after the slash, is said and kept, not lost"
  (def model (frame-model 100 30))
  (type-string model "/ help me")
  (press model :enter)
  (check (= "/ help me" (composer-value model)) (composer-value model))
  (check (= "No command after /: /help lists them; start with // to send it as text" (status-said model)) (status-said model))
  (check (get-in model [:composer-status :error-p]) "said as a refusal"))

(deftest "slash: /resume ID opens that session and says so; the line shell's admin words are unknown here"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (case (first (string/split "?" path))
                                         "/api/gateway/sessions/s-other" @{"session_id" "s-other" "cwd" "/tmp" "title" "Calc session"}
                                         "/api/gateway/sessions" @[]
                                         @{:error "session does not exist"}))))
  (commands/execute-slash-command model "/resume s-other")
  (check (= "s-other" (model :session-id)) "switched")
  (check (= "Opened “Calc session”" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/resume s-nope")
  (check (= "s-other" (model :session-id)) "an unknown id moves nothing")
  (check (= "/resume s-nope" (editor/value (model :editor))) "the line stays to fix")
  (check (= "No session named “s-nope”: /resume alone lists them" (status-said model)) (status-said model))
  (set commands/api-call was)
  (each line ["/add" "/remove x" "/rollback 99" "/state"]
    (def model (frame-model 100 30))
    (type-string model line)
    (press model :enter)
    (check (string/has-prefix? "Unknown command /" (status-said model)) (string line ": " (status-said model)))
    (check (= line (composer-value model)) (string line ": kept"))))

(deftest "slash: a refusal after an alias names the alias typed"
  (def model (frame-model 100 30))
  (each id ["t1" "t2"]
    (array/push ((model :state) :tail-rows) @{:kind :text :role "user" :turn-id id :text "q"}
                @{:kind :text :role "assistant" :turn-id id :text "a"}))
  (commands/execute-slash-command model "/compact nope")
  (check (= "No amount named “nope”: /compact takes all, half, a quarter, three quarters, a percent or through TURN (t1)" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _] (then model @{"efforts" ["low" "high"]})))
  (commands/execute-slash-command model "/effort foo")
  (check (= "No effort named “foo”: /effort takes default, low or high; /effort alone opens the list" (status-said model)) (status-said model))
  (check (= "/effort foo" (editor/value (model :editor))) "the alias comes back")
  (set commands/api-call was))

(deftest "slash: a verb word matches in any case, and a known part with words over says so"
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi")
  (defn run [line]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line))
  (run "/gateway Setup slack")
  (check (and (dialog/current model) (not (get-in model [:composer-status :error-p]))) (string "Setup sets up: " (status-said model)))
  (run "/gateway telegram extra")
  (check (= "/gateway: telegram does not take “extra”: /gateway telegram sets it up" (status-said model)) (status-said model))
  (def names commands/snapshot-names)
  (set commands/snapshot-names (fn [] @["kept"]))
  (run "/snapshots Delete foo")
  (check (= "No snapshot named “foo”: /snapshots lists them" (status-said model)) (status-said model))
  (set commands/snapshot-names names)
  (run "/cells New foo")
  (check (not (get-in model [:composer-status :error-p])) (status-said model))
  (check (string/find "foo" (editor/value (model :editor))) (string "the sentence that makes it: " (editor/value (model :editor))))
  (def was home/api-call)
  (def posted @[])
  (set home/api-call (fn [model method path body then & _] (array/push posted body) (then model @{"evicted_turn_count" 1})))
  (run "/evict Through t1")
  (check (deep= {"through" "t1"} (first posted)) (string/format "%q" posted))
  (array/clear posted)
  (run "/evict through")
  (check (= "/evict through takes a turn: /evict through t1" (status-said model)) (status-said model))
  (run "/evict 150%")
  (check (= "No amount named “150%”: a percent is a whole number from 1 to 100" (status-said model)) (status-said model))
  (check (= "/evict 150%" (editor/value (model :editor))) "the line stays")
  (check (empty? posted) "nothing refused is sent")
  (set home/api-call was))

(deftest "/privacy and /usage at 56 columns: a fact or a sentence wider than the panel wraps, not cut"
  (def model (frame-model 56 18))
  (put model :target @{"provider" "p-wrap" "model" "m-wrap"})
  (def key ["p-wrap" "m-wrap"])
  (put connection/connection-checks key
       @{:level :not-private :name "Proxy" :label "Not private"
         :rows [[:no "Kept 30 days, linked to your account (ZDR: no, the provider keeps it)"]]})
  (commands/open-privacy-dialog model)
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (and (string/find "the provider keeps it)" screen) (not (string/find "(ZDR…" screen))) screen)
  (put connection/connection-checks key nil)
  (press model :escape)
  (stub-account @{"/api/gateway/usage?range=7d"
                  (merge (usage-answer "7d") @{"side_calls" @{"calls" 13 "cost_usd" 0.002}})})
  (put model :client @{})
  (frame/run-slash model "/usage 7d")
  (def d (dialog/current model))
  (frame/compose-frame model)
  (def shown (map |($ :label) (dialog/picker-visible-rows d)))
  (def at (find-index |(string/has-prefix? "13 calls were" $) shown))
  (check (and at (not (string/has-suffix? "." (shown at)))
              (string/find "13 calls were side work (a /btw answer, a session's title, a note or a cache refresh), $0.002."
                           (string/join (array/slice shown at (min (length shown) (+ at 3))) " ")))
         (string/format "the sentence goes on on the next row: %j" shown))
  (press model :escape))

(deftest "/usage on a narrow window: the headline wraps whole, its numbers never cut"
  (each [w h] [[48 16] [40 16] [30 10]]
    (def model (frame-model w h))
    (stub-account @{"/api/gateway/usage?range=7d" (usage-answer "7d")})
    (put model :client @{})
    (frame/run-slash model "/usage 7d")
    (def d (dialog/current model))
    (frame/compose-frame model)
    (frame/compose-frame model)
    (def rows (dialog/picker-visible-rows d))
    (def at (find-index |(string/has-prefix? "These 7" ($ :label)) rows))
    (def own (and at [(rows at) ;(take-while |($ :continuation) (array/slice rows (inc at)))]))
    (check (and own (= "These 7 days, $1.25 across 2 sessions." (string/join (map |($ :label) own) " "))
                (all |(<= (+ 2 (text/display-width ($ :label))) (d :wrap-room)) own))
           (string/format "%d: the headline wrapped to the panel over its rows: %j" w (map |($ :label) (or own []))))
    (press model :escape)))

(deftest "slash: names that start with the prefix rank above alias matches, and Tab writes what the ghost shows"
  (def order (names (slash/suggestions "/re")))
  (check (deep= @["rename" "redo"] (array/slice order 0 2)) (string "/re: rename and redo lead: " (string/format "%j" order)))
  (check (deep= @["sessions" "tree"] (array/slice order 2)) "the /resume and /rewind alias rows come after them")
  (def model (frame-model))
  (type-string model "/re")
  (check (= "name" (composer/composer-ghost-remainder model)) "the ghost completes the first row")
  (press model :tab)
  (check (= "/rename " (composer-value model)) "its name, and a space for the name it takes")
  (editor/reset (model :editor))
  (type-string model "/COMP")
  (check (= "act" (composer/composer-ghost-remainder model)) "an alias row's ghost")
  (press model :tab)
  (check (= "/compact " (composer-value model)) "Tab writes the alias the ghost promised, not /evict")
  (press model :escape))

(deftest "slash: /snapshots' usage names each verb's words, fresh and rename's NEW among them"
  (check (= "Usage: /snapshots [switch NAME|fresh|restore NAME|delete NAME|rename NAME NEW] · Your snapshots: switch between them, rename, delete"
            (slash/usage-text "snapshots"))
         (slash/usage-text "snapshots")))

(deftest "slash: under NO_COLOR the ghost stays dim and the menu's mark is not the prompt's"
  (def model (frame-model 80 24))
  (type-string model "/mo")
  (def rows (frame/compose-frame model))
  (def typed (find |(string/find "/mo" (text/strip-escapes $)) rows))
  (check (string/find "\e[2mdels" typed) (string/format "the untyped rest is dim: %j" typed))
  (def menu (find |(and (string/find "/models" (text/strip-escapes $)) (string/find "Show or change" (text/strip-escapes $))) rows))
  (check (string/find "› /models" (text/strip-escapes menu)) (string "the highlighted row is marked ›: " menu))
  (check (not (string/find "> /models" (text/strip-escapes menu))) "never the prompt's >"))

(deftest "a badged row whose detail has no room keeps its whole name: the detail goes first, not the name"
  (each [w h] [[34 12] [30 10]]
    (each profile [:none :truecolor]
      (theme/set-color-profile! profile)
      (def model (frame-model w h))
      (commands/open-details-dialog model)
      (def row (find |(string/find "current" $) (map lay/plain-frame-row (frame/compose-frame model))))
      (check (and row (string/find "Standard" row)) (string/format "%d %s: %s" w profile row))))
  (theme/set-color-profile! :none))

(deftest "slash: a prompt that starts with a path goes as a prompt, and // escapes a line meant as text"
  (def sent @[])
  (defn lane-model [text]
    (def model (m/make-model :session-id "s-1" :client @{:session-id "s-1" :conn @{:send (fn [f] (array/push sent f))}}))
    (frame/update model (msg/window-size 100 30))
    (editor/insert (model :editor) text)
    model)
  (each [typed want] [["/etc/hosts explain this file" "/etc/hosts explain this file"]
                        [" /etc/hosts explain" " /etc/hosts explain"]
                        ["/nope/x" "/nope/x"]
                        ["//help me read this" "/help me read this"]]
    (def model (lane-model typed))
    (def [_ cmd] (frame/submit model))
    (check (function? cmd) (string typed ": sent: " (status-said model)))
    (when cmd (cmd))
    (def c (get-in (last sent) ["command"]))
    (check (and c (= "start_turn" (c "type")) (= want (get-in c ["request" "prompt"])))
           (string typed ": " (string/format "%j" c)))
    (check (= "" (editor/value (model :editor))) (string typed ": the composer is spent")))
  (check (not (slash/slash-input? "/etc/hosts")) "a path is no command line")
  (check (slash/slash-input? " /help") "a padded command still is")
  (def model (frame-model 100 30))
  (type-string model "/frobnicate now")
  (press model :enter)
  (check (= "Unknown command /frobnicate: /help lists them; start with // to send it as text" (status-said model))
         (status-said model)))

(deftest "slash: a refused line goes back with the command word as typed, and /usage names the ranges it takes"
  (def model (frame-model 100 30))
  (each [line said] [["/THEMES Nope" "No theme"] ["/EVICT 50%" ""] ["/Usage 7dayz" "No range named “7dayz”: /usage takes today, 7 days (week), 30 days (month) or all"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (when (nil? (dialog/current model))
      (check (= line (editor/value (model :editor))) (string line ": put back as typed: " (editor/value (model :editor))))
      (check (string/has-prefix? said (status-said model)) (string line ": " (status-said model)))))
  (each w ["7days" "7 Days" "week" "30days" "month"] (check (usage/range-word w) w)))

(deftest "composer: Up on a short window's one-row composer moves up a longer draft"
  (def model (frame-model 40 8))
  (type-string model "line one")
  (frame/update model (msg/key :enter :mod msg/mod-alt))
  (type-string model "line two")
  (frame/compose-frame model)
  (press model :up)
  (type-string model "X")
  (check (= "line oneX\nline two" (composer-value model)) (composer-value model))
  (check (not (string/find "No earlier prompt" (status-said model))) (status-said model)))

(deftest "dialog: under 14 rows a docked list starts right under the header, no blank rows above it"
  (each h [8 10 12]
    (def model (frame-model 50 h))
    (ig/ingest-submitted-prompt (model :state) "write a story")
    (commands/open-help-dialog model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (string/find "Shortcuts" (rows 1)) (string h " rows: the panel's title on the row under the header: " (string/join rows "\n")))
    (check (= (- h 6) (length (filter |(and (string/has-prefix? "    " $) (string/find " /" $)) rows))) (string h " rows: the list takes the rest: " (string/join rows "\n")))
    (press model :escape))
  (def model (frame-model 30 8))
  (commands/open-help-dialog model)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (string/find "Shortcuts" (rows 0)) (string "the landing's panel starts at the top: " (string/join rows "\n"))))

(deftest "slash menu: a short window's one-row composer shows the selected command's ghost too"
  (each h [12 13 14]
    (def model (frame-model 100 h))
    (type-string model "/ren")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "> /rename") (string h " rows: " (string/join rows "\n")))))

(deftest "header: the spend joins the lane only beside fifteen columns of the title, never cutting it shorter than 30 columns show it"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (defn header-row [w]
    (def model (frame-model w 12))
    (ig/ingest-submitted-prompt (model :state) "hello")
    (put model :session-title "Generate table, URL list, and more things")
    (put (model :state) :session-usage @{:input 1 :output 1 :cost-known true :cost 0.02})
    (put (model :state) :context-usage @{:input 6000 :cached 0 :cache-write 0 :provider "mock" :model "m-h"})
    (string/trim (lay/plain-frame-row ((frame/compose-frame model) 1))))
  (defn title-bytes [row] (or (string/find "…" row) (string/find "  " row) (length row)))
  (def least (title-bytes (header-row 30)))
  (each w [32 34 36 38 40 44]
    (def row (header-row w))
    (check (string/has-prefix? "Generate" row) (string w " columns: " row))
    (check (>= (title-bytes row) least) (string w " columns: no less of the title than at 30: " row)))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "slash: /help -h and --HELP open the plain list, as /help help does, never a search for them"
  (def model (frame-model 100 30))
  (each line ["/help -h" "/help --HELP" "/help help"]
    (commands/execute-slash-command model line)
    (check (= "" ((dialog/current model) :search)) (string line ": searched for " ((dialog/current model) :search)))
    (dialog/set-dialog model nil)))

(deftest "header: a fresh session's first prompt, nothing counted yet, paints with no usage lane"
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "say hi")
  (put (model :state) :session-usage @{:input 0 :output 0})
  (check (nil? (paint/header-status-parts model)) "no parts: no lane")
  (def [ok rows] (protect (map lay/plain-frame-row (frame/compose-frame model))))
  (check ok (string "the frame paints: " rows))
  (check (and ok (string/find "say hi" (rows 1))) (string "the header names the prompt: " (and ok (rows 1)))))

(deftest "header: a wider window never shows less of the title, as the spend and Developer's id join"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (defn header-row [w title detail]
    (def model (frame-model w 12))
    (put model :tool-detail detail)
    (ig/ingest-submitted-prompt (model :state) "hello")
    (put model :session-title title)
    (put (model :state) :session-usage @{:input 1 :output 1 :cost-known true :cost 0.007})
    (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-h"})
    (string/trim (lay/plain-frame-row ((frame/compose-frame model) 1))))
  (defn title-cols [row title]
    (def cut (string/find "…" row))
    (text/display-width (if cut (string/slice row 0 cut) title)))
  (each [title detail] [["Reply verbatim with provided markdown" :standard]
                        ["Write a markdown explainer about tables" :standard]
                        ["日本語のセッション名を表示するテスト" :standard]
                        ["Write a markdown explainer about tables" :developer]]
    (var best 0)
    (var spend-seen false)
    (for w 30 121
      (def row (header-row w title detail))
      (def cols (title-cols row title))
      (check (>= cols best) (string/format "%s %s, %d columns: %q shows less of the title than a narrower window (%d)" title detail w row best))
      (set best (max best cols))
      (when (string/find "$0.007" row) (set spend-seen true)))
    (check spend-seen (string title ": the spend shows on some width")))
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "dialog: under NO_COLOR the search placeholder is faint and a heading bold, so neither reads as typed text or a row"
  (theme/set-color-profile! :none)
  (def model (frame-model 100 30))
  (dialog/open-picker-dialog model "Sessions"
                             @[(dialog/picker-row :label "Mon 14 Dec" :heading true)
                               (dialog/picker-row :label "Run ls then say done" :value "s-1")
                               (dialog/picker-row :label "Draft first line" :value "s-2")]
                             (fn [&] nil) :searchable true :search-placeholder "Type to search sessions…")
  (def rows (frame/compose-frame model))
  (def placeholder (find |(string/find "search sessions" (text/strip-escapes $)) rows))
  (check (and placeholder (peg/find ~(* "\e[" (any (* (some :d) ";")) "2" (+ "m" ";") (+ "Type" "ype")) placeholder))
         (string/format "the placeholder is faint: %j" placeholder))
  (def heading (find |(string/find "Mon 14 Dec" (text/strip-escapes $)) rows))
  (check (and heading (peg/find ~(* "\e[" (any (* (some :d) ";")) "1" (+ "m" ";") "Mon 14 Dec") heading))
         (string/format "the heading is bold: %j" heading))
  (def row (find |(string/find "Draft first line" (text/strip-escapes $)) rows))
  (check (not (peg/find ~(* "\e[" (any (* (some :d) ";")) "1" (+ "m" ";") "Draft") row)) (string/format "a row is not: %j" row)))

(deftest "sheet: stacked, typing on an open detail goes back to the list, the search in view"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "providers"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (check (s :stacked) "70 columns stack the detail over the list")
  (press model :right)
  (check (s :open) "→ opens alpha's detail")
  (type-string model "prov")
  (check (not (s :open)) "the list is back")
  (check (= "prov" (s :query)) "with the search typed")
  (check (= "providers" ((sheet/list-sheet-chosen s) :label)) "on what it found")
  (check (rows-carry? (sheet-rows model) "prov") (string "the search shows: " (string/format "%q" (sheet-rows model))))
  (press model :escape) (press model :escape))

(deftest "usage at 40: a model's, a session's and a folder's row keep their spend, the fields after it going whole"
  (stub-account)
  (def model (frame-model 40 40))
  (put model :client @{})
  (frame/run-slash model "/usage")
  (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
  (def shown (string/join frame "\n"))
  (each [name spend] [["cyber-v1" "$1.25"] ["Costly 7d" "$1.00"] ["s-cheap" "$0.25"] ["src/app" "$1.25"]]
    (def line (find |(string/find (string "  " name " ") $) frame))
    (check (and line (string/find spend line) (not (string/find "…" line))) (string name ": " shown))))

(deftest "/help at 60 columns: Right on any command reads its usage line whole, wrapped, before its longer help"
  (def model (frame-model 60 16))
  (commands/open-help-dialog model)
  (type-string model "tree")
  (dialog/picker-reseat-selection (dialog/current model) "/tree")
  (check (string/find "→  more" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "a command with no longer help offers more")
  (press model :right)
  (check (= "/tree" ((dialog/current model) :title)) ((dialog/current model) :title))
  (def page (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (and (string/find "Usage: /tree" page) (string/find "or rewind" page)) page)
  (press model :escape)
  (press model :escape)
  (commands/open-help-dialog model)
  (type-string model "execs")
  (dialog/picker-reseat-selection (dialog/current model) "/execs")
  (press model :right)
  (def page (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "or interrupt it" page) (string "the description reads whole: " page))
  (press model :escape)
  (press model :escape))

(deftest "slash: an unknown command that is a slip of a known one says which it meant"
  (each [typed meant] [["/stauts" "/status"] ["/hlep" "/help"] ["/sesions" "/sessions"]]
    (def model (frame-model 100 30))
    (type-string model typed)
    (press model :enter)
    (check (= (string "Unknown command " typed ": did you mean " meant "? /help lists them; start with // to send it as text")
              (status-said model))
           (status-said model))
    (check (= typed (composer-value model)) (string typed ": the line stays to fix")))
  (check (= "Unknown command /frobnicate: /help lists them" (slash/unknown-text "frobnicate")) "nothing close, no guess"))

(deftest "slash: a command word and a blank ghost the words it takes until the first is typed"
  (each [typed args] [["/think " "[EFFORT]"] ["/usage " "[today|7 days|30 days|all]"] ["/effort " "[EFFORT]"]]
    (def model (frame-model 100 30))
    (type-string model typed)
    (check (= args (composer/composer-ghost-remainder model)) (string typed ": " (string/format "%j" (composer/composer-ghost-remainder model))))
    (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (check (string/find (string typed args) screen) (string typed ": shown after the caret"))
    (check (= typed (composer-value model)) (string typed ": nothing is typed for you")))
  (def model (frame-model 100 30))
  (type-string model "/think hi")
  (check (nil? (composer/composer-ghost-remainder model)) "a word typed puts the hint away")
  (def model (frame-model 100 30))
  (type-string model "/clear ")
  (check (nil? (composer/composer-ghost-remainder model)) "a command that takes nothing ghosts nothing"))

(deftest "slash: /cells and /gateway usage lines name what their refusals do"
  (check (string/has-prefix? "Usage: /cells [on NAME|off NAME|new NAME|new WHAT IT DOES] · " (slash/usage-text "cells")) (slash/usage-text "cells"))
  (check (string/has-prefix? "Usage: /gateway [setup [CHANNEL]] · " (slash/usage-text "gateway")) (slash/usage-text "gateway"))
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/gateway zz")
  (check (string/find "/gateway setup [CHANNEL]" (status-said model)) (status-said model)))

(deftest "header: where the usage lane cannot stand, the title takes the whole row rather than a dozen columns"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (defn header-row [w title]
    (def model (frame-model w 12))
    (ig/ingest-submitted-prompt (model :state) "hello")
    (put model :session-title title)
    (put (model :state) :session-usage @{:input 1 :output 1 :cost-known true :cost 0.007})
    (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-h"})
    (string/trim (lay/plain-frame-row ((frame/compose-frame model) 1))))
  (each [title shown] [["Reply verbatim with provided markdown" "Reply verbatim…"]
                       ["Run sleep 2 then say done" "Run sleep 2 then…"]]
    (def row (header-row 24 title))
    (check (= shown row) (string/format "24 columns: %q" row)))
  (check (string/find "0.5%/1M" (header-row 26 "Run sleep 2 then say done")) "the lane still shows where it fits")
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "footer: widening never drops the folder or the context gauge once shown; the sessions hint joins after them"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def was-cwd (os/cwd))
  (each [folder target] [[["work"] @{"provider" "anthropic" "model" "claude-sonnet-5-5" "effort" "medium"}]
                         [["a-rather-long-folder" "home" "work"] @{"provider" "mock" "model" "mock-large" "effort" "medium"}]]
    (def deep (util/path-join home ;folder))
    (util/mkdirp deep)
    (os/cd deep)
    (var folder-at nil)
    (var gauge-at nil)
    (loop [w :range [50 98 2]]
      (def model (frame-model w 12))
      (put model :target target)
      (put (model :state) :session-usage @{:input 1 :output 1})
      (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-h"})
      (def row (lay/plain-frame-row (footer-text model)))
      (def has-folder (truthy? (string/find "work" row)))
      (def has-gauge (truthy? (string/find "━" row)))
      (when has-folder (set folder-at (or folder-at w)))
      (when has-gauge (set gauge-at (or gauge-at w)))
      (check (or (nil? folder-at) has-folder) (string w " columns: the folder shown at " folder-at " is gone: " row))
      (check (or (nil? gauge-at) has-gauge) (string w " columns: the gauge shown at " gauge-at " is gone: " row))
      (when (string/find "sessions" row)
        (check (and has-folder has-gauge) (string w " columns: the hint joins only beside the folder and the gauge: " row))))
    (check (= 50 folder-at) (string "the folder shows from 50 columns, not " folder-at)))
  (os/cd was-cwd)
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "/help's more page wraps again on a resize, and Left goes back to its row as Esc does"
  (def model (frame-model 30 10))
  (commands/open-help-dialog model)
  (type-string model "rename")
  (dialog/picker-reseat-selection (dialog/current model) "/rename")
  (press model :right)
  (check (= "/rename" ((dialog/current model) :title)) ((dialog/current model) :title))
  (frame/compose-frame model)
  (frame/update model (msg/window-size 80 24))
  (def wide (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "[NAME] · Name this session, or show its name" $) wide)
         (string "the usage line wraps at 80 columns: " (string/join wide "\n")))
  (frame/update model (msg/window-size 30 10))
  (def narrow (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Name this" narrow) (string "and back at 30 its words wrap again, none lost: " narrow))
  (press model :left)
  (check (string/has-prefix? "Shortcuts" ((dialog/current model) :title)) "Left: back on the list")
  (check (= "/rename" ((dialog/picker-highlighted-row (dialog/current model)) :label)) "on its row")
  (press model :escape))

(deftest "slash menu at 16 rows on the landing: the header's rows are the menu's, eight rows listed"
  (def model (frame-model 80 16))
  (type-string model "/")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (= 16 (length rows)) "the frame keeps its height")
  (check (= 8 ((model :dropdown-window) 1)) (string "rows listed: " (string/join rows "\n")))
  (check (string/find "run /setup" (rows 14)) "the footer stays")
  (press model :escape))

(deftest "usage on a 6-row window: its summary wraps at the row's width, and the view's last row says where it cuts it"
  (stub-account @{"/api/gateway/account?fresh=1" @{"signed_in" false "meter" :null "free" :null "usage" :null}})
  (def model (frame-model 30 6))
  (put model :client @{})
  (frame/run-slash model "/usage")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  # The body's last row, over the keys: the sentence it cuts says so.
  (def last-body (rows (dec (find-index |(string/find "esc  close" $) rows))))
  (check (string/find "…" last-body) (string "the cut summary says so: " (string/format "%q" rows)))
  # A tab's key takes no column: the sentence wraps at the row's width.
  (check (string/find "These 7 days," (rows 1)) (string "the first row is no two-word fragment: " (string/format "%q" rows)))
  (press model :escape))

(deftest "/help at 60 columns: Right on a key's row reads its words whole, a cut Ctrl+C included"
  (def model (frame-model 60 16))
  (commands/open-help-dialog model)
  (type-string model "ctrl")
  (def d (dialog/current model))
  (put d :selection (find-index |(= "Ctrl+C" ($ :label)) (dialog/picker-visible-rows d)))
  (check (string/find "enter/→  read" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "a key's row offers reading it")
  (press model :right)
  (check (= "Ctrl+C" ((dialog/current model) :title)) ((dialog/current model) :title))
  (def page (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "twice quits" page) (string "the words read whole: " page))
  (check (not (string/find "Usage:" page)) "a key has no usage line")
  (press model :escape)
  (check (= "Ctrl+C" ((dialog/picker-highlighted-row (dialog/current model)) :label)) "back on its row")
  (press model :escape))

(deftest "an indented answer line, an option under its section, hangs its rows past its own indent"
  (def ls (composer/status-text-lines "  allowed_chats (list of strings): chat ids; a group's is negative, a private chat's is the user's id" 50))
  (check (string/has-prefix? "  allowed_chats " (ls 0)) (string/format "%j" ls))
  (check (and (> (length ls) 1) (all |(and (string/has-prefix? "    " $) (not= 32 ($ 4))) (array/slice ls 1)))
         (string "its rows start two past the option's name: " (string/format "%j" ls))))

# Its own model: a window read is held for 5 s, the one a test before read too.
(deftest "the footer's gauge, once it shows, stays at every wider width: a longer folder name joins only beside it"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def was-cwd (os/cwd))
  (def deep (util/path-join home "scratchpad" "agents" "r23d" "home" "work"))
  (util/mkdirp deep)
  (os/cd deep)
  (var seen nil)
  (var last-row nil)
  (loop [w :range [44 92 2]]
    (def m (frame-model w 20))
    (put m :target @{"provider" "mock" "model" "mock-large" "effort" "medium"})
    (put (m :state) :session-usage @{:input 1 :output 1})
    (put (m :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-deep"})
    (def row (lay/plain-frame-row (footer-text m)))
    (set last-row row)
    (def gauge (string/find "━" row))
    (when seen (check gauge (string/format "%d: the gauge shown from %d stays: %s" w seen row)))
    (check (string/find "work" row) (string w ": the folder stays: " row))
    (when (and gauge (not seen)) (set seen w)))
  (check seen (string "the gauge shows at some width, not in the last row: " last-row))
  (os/cd was-cwd)
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "sheet: /settings at 30x10 still says → opens a row's details"
  (def model (frame-model 30 10))
  (frame/run-slash model "/settings")
  (def rows (sheet-rows model))
  (check (string/find "details" (last (filter |(string/find "esc" $) rows))) (string/format "%j" rows))
  (press model :escape))

(deftest "sheet: /settings at 30x10 lays a row's details down to the key row before it scrolls"
  (def model (frame-model 30 10))
  (frame/run-slash model "/settings")
  (sheet-rows model)
  (def d (dialog/current model))
  (put d :sel (find-index |(= "Slack" ($ :label)) (sheet/list-sheet-visible d)))
  (press model :right)
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Now:") (string/format "%j" rows))
  (check (not (rows-carry? rows "▾")) "no scroll mark while the text fits")
  (press model :escape) (press model :escape))

(deftest "a typed search drops 'type search' from a picker's own footer, as /themes gives it"
  (def model (frame-model 56 18))
  (frame/run-slash model "/themes")
  (check (rows-carry? (frame/compose-frame model) "type  search") "offered before a search")
  (type-string model "zzzq")
  (def rows (frame/compose-frame model))
  (check (rows-carry? rows "clear search") "Esc clears it")
  (check (not (rows-carry? rows "type  search")) (string/format "%j" (find |(string/find "clear search" $) rows)))
  (press model :escape) (press model :escape))

(deftest "slash menu at 12 rows on the landing: the header's rows are the menu's, six rows listed"
  (def model (frame-model 80 12))
  (type-string model "/")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (= 12 (length rows)) "the frame keeps its height")
  (check (= 6 ((model :dropdown-window) 1)) (string "rows listed: " (string/join rows "\n")))
  (check (string/find "run /setup" (rows 10)) "the footer stays")
  (press model :escape))

(deftest "slash: an unknown command that begins a few known ones names them, as the menu offers them"
  (def model (frame-model 60 16))
  (type-string model "/ex")
  (press model :escape)
  (press model :enter)
  (def said (status-said model))
  (check (string/has-prefix? "/ex could be /" said) said)
  (each n ["/export" "/execs" "/exit"] (check (string/find n said) (string n ": " said)))
  (check (= "/ex" (composer-value model)) "the line stays to fix")
  (check (string/has-prefix? "/e begins " (slash/unknown-text "e")) (string "too many to name: " (slash/unknown-text "e"))))

(deftest "/help: Ctrl+Q's longer help says Ctrl+D quits on an empty prompt only, as its row does"
  (def model (frame-model 100 30))
  (def r (find |(= "Ctrl+Q" ($ :label)) (commands/help-dialog-rows model)))
  (check (string/find "(empty prompt)" (r :detail)) (r :detail))
  (check (string/has-prefix? "Press Ctrl+Q: Quit." (r :help)) (r :help))
  (check (string/find "Ctrl+D also quits on an empty prompt" (r :help)) (r :help))
  (check (not (string/find "Ctrl+Q / Ctrl+D" (r :help))) (string "Ctrl+D is not said to quit always: " (r :help))))

(deftest "a tall answer's rows are wrapped again at the new width after a resize, the option's rows still hanging"
  (def text (string/join ["channels.telegram: still needed: token (an environment variable's name or a file)"
                          "  token_env (name of an environment variable): environment variable holding the bot token"
                          "  allowed_chats (list of strings): chat ids; a group's is negative, a private chat's is the user's id"] "\n"))
  (defn shown [model] (map mouse/plain-frame-row (frame/compose-frame model)))
  (defn cut? [rows] (not (and (rows-carry? rows "a file)") (rows-carry? rows "the bot token") (rows-carry? rows "user's id"))))
  (defn col [rows words] (some |(string/find words $) rows))
  (def model (frame-model 100 30))
  (dialog/show-answer-list model text "/channels")
  (shown model)
  (frame/update model (msg/window-size 60 16))
  (def narrow (shown model))
  (check (not (cut? narrow)) (string "at 60 every line reads to its end: " (string/join narrow "\n")))
  (check (> (or (col narrow "user's id") 0) (col narrow "allowed_chats"))
         (string "the option's last words hang under it: " (string/join narrow "\n")))
  (press model :escape)
  (def wide-model (frame-model 60 30))
  (dialog/show-answer-list wide-model text "/channels")
  (shown wide-model)
  (frame/update wide-model (msg/window-size 100 30))
  (def wide (shown wide-model))
  (check (rows-carry? wide "environment variable holding the bot token")
         (string "at 100 the option reads on one row: " (string/join wide "\n")))
  (press wide-model :escape))

(deftest "/export's 'already there' refusal names the file once and leads with the fix"
  (def d (string home "/export-there"))
  (util/mkdirp d)
  (spit (string d "/a.md") "old")
  (def [p why] (commands/export-target (string d "/a.md") "s.md"))
  (check (nil? p))
  (check (= "a.md is already there; end the path with ! to replace it" why) why)
  (spit (string d "/plain.md") "x")
  (check (= "plain.md is already there; end the path with ! to replace it"
            ((commands/export-target (string d "/plain") "s.md") 1))
         "a bare name is named as the file it means"))

(deftest "slash: a command's name with a slash after it is refused as a slip, not sent"
  (def model (frame-model 100 30))
  (type-string model "/help/")
  (press model :enter)
  (check (= "Unknown command /help/: did you mean /help? /help lists them; start with // to send it as text"
            (status-said model))
         (status-said model))
  (check (= "/help/" (composer-value model)) "the line stays to fix")
  # /etc is a real top folder on Unix only; elsewhere `/etc/' is no folder and reads as a slip.
  (when (os/stat "/etc")
    (check (nil? (slash/parse-slash-input "/etc/ what is in here")) "a folder that is no command is a path, a prompt")
    (check (nil? (slash/parse-slash-input "/etc/hosts explain this")) "a path past a real folder stays a path")))

(deftest "slash: /status/x, /sts/ and /HELP/ are refused as slips, named as typed, nothing sent"
  (def model (frame-model 100 30))
  (each [line said] [["/status/x" "Unknown command /status/x: did you mean /status? /help lists them; start with // to send it as text"]
                     ["/sts/" "Unknown command /sts/: /help lists them; start with // to send it as text"]
                     ["/HELP/" "Unknown command /HELP/: did you mean /help? /help lists them; start with // to send it as text"]]
    (history/replace-composer-text model "")
    (type-string model line)
    (press model :enter)
    (check (= said (status-said model)) (status-said model))
    (check (= line (composer-value model)) (string line ": the line stays to fix")))
  (history/replace-composer-text model "")
  (check (nil? (slash/parse-slash-input "/tmp/notes/ what is in here")) "a real top folder stays a path")
  (check (nil? (slash/parse-slash-input "/nowhere/deep/file.txt make this")) "a deeper path under no command stays a prompt"))

(deftest "sheet: a list the box beside the composer would cut takes the composer's rows, edgeless, and shows every item"
  (def [_ y _ h edges] (sheet/sheet-box 80 24 110 32 :composer-rows 1 :need 29))
  (check (and (= 0 y) (not edges) (= 21 h)) (string/format "80x24, 20 items: from the top, every row above the footer: %j" [y h edges]))
  (def [_ _ _ _ few-edges] (sheet/sheet-box 80 24 110 32 :composer-rows 1 :need 12))
  (check few-edges "a short list keeps its box clear of the composer")
  (def model (frame-model 80 24))
  (def s (sheet/open-list-sheet model "Things" (seq [i :range [0 18]] @{:label (string "thing " i)})
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (def rows (sheet-rows model))
  (check (rows-carry? rows "thing 17") (string/join rows "\n"))
  (press model :escape))

(deftest "a session at 15-21 rows: /help lists as many at 17 as at 21, never fewer on a taller window, over a short transcript or a long one"
  (defn shown [w h lines]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size w h))
    (each i (range lines)
      (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text (string "say " i) :text-rev 0}))
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/run-slash model "/help")
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (length (filter |(peg/match '(* "    " (+ "› " "  ") "/") $) rows)))
  (each [w lines] [[40 1] [80 1] [80 30]]
    (def counts (seq [h :range [15 23]] (shown w h lines)))
    (check (deep= counts (sorted counts)) (string/format "%d columns, %d lines: a taller window never lists fewer: %j" w lines counts))
    (check (= (counts 2) (counts 6)) (string/format "%d columns, %d lines: 17 rows list what 21 do: %j" w lines counts))))

(deftest "the landing at 18 rows under /help: the one row the panel leaves above it shows the tip, not a blank"
  (def model (m/make-model :session-id "s-slash"))
  (frame/update model (msg/window-size 56 18))
  (frame/run-slash model "/help")
  (frame/render-state model)
  (frame/compose-frame model)
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (def title (find-index |(string/find "Shortcuts" $) rows))
  (def tip (find-index |(string/find "Tip " $) rows))
  (check (and tip (< tip title)) (string/join rows "\n")))

(deftest "dialog: under NO_COLOR a wrapped row's `›' marks its first line only"
  (theme/set-color-profile! :none)
  (def model (frame-model 34 16))
  (dialog/open-picker-dialog model "Usage"
                             @[(dialog/picker-row :label "These 7 days, $0.29 across 20 sessions." :value "a" :wrap true)
                               (dialog/picker-row :label "68 model calls." :value "b")]
                             (fn [&] nil))
  (def rows (map text/strip-escapes (frame/compose-frame model)))
  (def marked (filter |(string/find "› " $) rows))
  (check (= 1 (length marked)) (string/format "one row marked: %j" marked))
  (check (and (first marked) (string/find "These 7" (first marked))) (string/format "the first line: %j" marked))
  (check (find |(string/find "across" $) rows) (string/format "the sentence wraps: %j" rows)))

(deftest "dialog: a docked row's second click runs it however long after the first, as a sheet's does; leaving the window forgets the first"
  (def model (frame-model 100 30))
  (def picked @[])
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "Alpha" :value :a) (dialog/picker-row :label "Beta" :value :b)]
                             (fn [model v] (array/push picked v) nil))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "Beta" $) rows))
  (def x (string/find "Beta" (rows y)))
  (def click |(each kind [:click :release] (frame/update model (msg/mouse kind (+ x 2) (+ y 1) :button :left))))
  (click)
  (check (empty? picked) "one click only picks")
  (os/sleep 0.7)
  (click)
  (check (deep= @[:b] picked) (string/format "a second click a while later runs it: %j" picked))
  # Opened again by a key (a click that ran a row keeps it picked only
  # till then).
  (press model "x")
  (dialog/open-picker-dialog model "Pick" [(dialog/picker-row :label "Alpha" :value :a) (dialog/picker-row :label "Beta" :value :b)]
                             (fn [model v] (array/push picked v) nil))
  (frame/compose-frame model)
  (click)
  (frame/update model (msg/focus false))
  (frame/update model (msg/focus true))
  (click)
  (check (deep= @[:b] picked) "the click that brings the window back only picks"))

(deftest "dialog: /help's page for a command names its other names and key, and Enter there runs it"
  (def model (frame-model 100 30))
  (defn help-of [label]
    (commands/open-help-dialog model)
    (def d (dialog/current model))
    (put d :selection (find-index |(= label ($ :label)) (dialog/picker-visible-rows d)))
    (press model :right)
    (dialog/current model))
  (def page (help-of "/sessions"))
  (def text (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "Also /agents, /resume · press ctrl+s" text) text)
  (check (string/find "enter  run" text) text)
  (dialog/set-dialog model nil)
  (def page (help-of "/themes"))
  (press model :enter)
  (def now (dialog/current model))
  (check (and now (not= page now)) "Enter opens what /themes opens")
  (check (string/find "Theme" (string (now :title))) (string/format "%j" (now :title))))

(deftest "a docked panel over a short reply: no lone tail of a wrapped line stands between blanks above it"
  (defn screen [w h open]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "say hi"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "Hi! I'm Nodecode, ready to help. What would you like to work on?"}} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (open model)
    (frame/compose-frame model)
    (map lay/plain-frame-row (frame/compose-frame model)))
  (each [w h open] [[80 20 |(frame/run-slash $ "/help")]
                    [80 24 |(dialog/open-picker-dialog $ "Things" (seq [i :range [0 10]] (dialog/picker-row :label (string "item" i) :value i))
                                                       (fn [&] nil) :footer-hints [["enter" "open"] ["esc" "close"]])]]
    (def rows (screen w h open))
    (def tail (find-index |(= "on?" (string/trim $)) rows))
    (check (or (nil? tail) (and (pos? tail) (string/find "work" (rows (dec tail)))))
           (string/format "%dx%d: no lone \"on?\", only under the row it wraps from: %q" w h rows))
    (def title (find-index |(string/find "say hi" $) rows))
    (check (= 0 title) (string/format "%dx%d: the header on the top row, the blanks under it: %q" w h rows))))

(deftest "the one-row stub of a window too short for a panel names the row Enter takes after a search"
  (def model (m/make-model :session-id "s-slash"))
  (frame/update model (msg/window-size 80 5))
  (ig/ingest-submitted-prompt (model :state) "say hi")
  (frame/run-slash model "/help")
  (each c "eff" (frame/update model (msg/key (string/from-bytes c) :text (string/from-bytes c))))
  (defn stub [] (find |(string/find "Shortcuts" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (def target ((dialog/picker-highlighted-row (dialog/current model)) :label))
  (check (string/find (string "eff → " target) (or (stub) "")) (string/format "the search, then the row Enter takes: %q" (stub)))
  (frame/update model (msg/key :down))
  (def next ((dialog/picker-highlighted-row (dialog/current model)) :label))
  (check (not= target next) "Down moved the highlight")
  (check (string/find (string "eff → " next) (or (stub) "")) (string/format "the stub follows it: %q" (stub))))

(deftest "dialog: under NO_COLOR a wrapped fact with no mark of its own keeps every word"
  (theme/set-color-profile! :none)
  (def model (frame-model 60 16))
  (dialog/open-picker-dialog model "Usage"
                             @[(dialog/picker-row :label "These 7 days, $0.29 across 20 sessions." :value "a" :wrap true
                                                  :mark "■")
                               (dialog/picker-row :label "12 calls were side work, a session's title or a note, $0.01." :value "c" :wrap true)
                               (dialog/picker-row :label "Reusing the prompt from cache saved about $0.26." :value "e" :wrap true)]
                             (fn [&] nil))
  (each w [60 34]
    (frame/update model (msg/window-size w 16))
    (def rows (map text/strip-escapes (frame/compose-frame model)))
    (def body (string/join rows "\n"))
    (check (not (string/find "title…" body)) (string w ": no fact cut short: " body))
    (each word ["title" "note," "$0.01." "about" "$0.26."]
      (check (string/find word body) (string w ": " word " shown: " body)))))

(deftest "dialog: a resize that wraps a fact anew keeps the same fact selected"
  (theme/set-color-profile! :none)
  (def model (frame-model 34 16))
  (dialog/open-picker-dialog model "Usage"
                             @[(dialog/picker-row :label "These 7 days, $0.29 across 20 sessions and more words." :value "a" :wrap true)
                               (dialog/picker-row :label "68 model calls." :value "b")
                               (dialog/picker-row :label "12 calls were side work, a session's title or a note, $0.01." :value "c" :wrap true)
                               (dialog/picker-row :label "1 of 40 turns failed." :value "d")]
                             (fn [&] nil))
  (frame/compose-frame model)
  (press model :down)
  (frame/compose-frame model)
  (check (= "b" (dialog/picker-highlighted-value (dialog/current model))) "68 model calls picked at 34")
  (frame/update model (msg/window-size 100 30))
  (def wide (map text/strip-escapes (frame/compose-frame model)))
  (check (= "b" (dialog/picker-highlighted-value (dialog/current model))) "still 68 model calls at 100")
  (check (find |(and (string/find "› " $) (string/find "68 model calls" $)) wide) (string/join wide "\n"))
  (press model :down)
  (frame/compose-frame model)
  (frame/update model (msg/window-size 34 16))
  (def narrow (map text/strip-escapes (frame/compose-frame model)))
  (check (= "c" (dialog/picker-highlighted-value (dialog/current model))) "the side-work fact kept at 34")
  (check (find |(and (string/find "› " $) (string/find "12 calls" $)) narrow) (string/join narrow "\n")))

(deftest "/help: Enter on /btw puts it in the composer for the question, with no refusal"
  (each more [false true]
    (def model (frame-model 100 30))
    (commands/open-help-dialog model)
    (type-string model "btw")
    (dialog/picker-reseat-selection (dialog/current model) "/btw")
    (when more (press model :right))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find "enter  type it" $) rows) (string more ": the footer says Enter types it: " (string/join rows "\n")))
    (press model :enter)
    (check (nil? (dialog/current model)) "help closes")
    (check (= "/btw " (composer-value model)) (string/format "%q: the command waits for its question: %q" more (composer-value model)))
    (check (not (get-in model [:composer-status :error-p])) (string/format "no refusal: %q" (status-said model))))
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  (type-string model "rename")
  (dialog/picker-reseat-selection (dialog/current model) "/rename")
  (check (find |(string/find "enter  run" $) (map mouse/plain-frame-row (frame/compose-frame model))) "a command that runs bare says run"))

(deftest "/help: each Tab row says when Tab does it, in the words the footer uses"
  (def model (frame-model 100 30))
  (def tabs (filter |(= "Tab" ($ :label)) (commands/help-dialog-rows model)))
  (check (= 2 (length tabs)) (string/format "%j" (map |($ :detail) tabs)))
  (check (find |(string/find "While a turn runs, queue the prompt" ($ :detail)) tabs) (string/format "%j" (map |($ :detail) tabs)))
  (check (find |(string/find "suggestion in the menu" ($ :detail)) tabs) (string/format "%j" (map |($ :detail) tabs)))
  (check (not (find |(string/find "turn-queue" ($ :detail)) tabs)) "no internal word"))

(deftest "/help's /web and /evict pages say it in this window's words, and /evict names every amount it takes"
  (def by-label (fn [l] (find |(= l ($ :label)) (commands/help-dialog-rows (frame-model 100 30)))))
  (def web (by-label "/web"))
  (check (not (string/find "nodecode web" (web :help))) (string "no shell command: " (web :help)))
  (check (string/find "opens it in your browser" (web :help)) (web :help))
  (check (string/find "link" (web :detail)) (string "the summary says it shows the link: " (web :detail)))
  (check (not (string/find "`" (web :help))) "no shell quotes")
  (def evict (by-label "/evict"))
  (check (not (string/find "Gateway" (evict :help))) (evict :help))
  (check (string/find "model's context" (evict :detail)) (string "the summary says the context the page does: " (evict :detail)))
  (check (string/find "three quarters" (evict :usage)) (evict :usage))
  (def model (frame-model 80 24))
  (each id ["t1" "t2"]
    (array/push ((model :state) :tail-rows) @{:kind :text :role "user" :turn-id id :text "q"}
                @{:kind :text :role "assistant" :turn-id id :text "a"}))
  (type-string model "/evict nope")
  (press model :enter)
  (check (string/find "three quarters" (status-said model)) (status-said model)))

(deftest "slash: /gateway setup with words past the channel names the channel typed in its example"
  (def model (frame-model 100 30))
  (type-string model "/gateway setup telegram extra")
  (press model :enter)
  (check (= "/gateway setup telegram takes nothing after it (not “extra”)" (status-said model)) (status-said model))
  (check (= "/gateway setup telegram extra" (string/trim (editor/value (model :editor)))) "the line is kept"))

(deftest "slash menu: Tab on a command that takes words leaves a space after it, its usage ghosted; one that takes none, its name alone"
  (def model (frame-model 80 24))
  (type-string model "/the")
  (press model :tab)
  (check (= "/themes " (composer-value model)) (composer-value model))
  (check (= "[THEME]" (composer/composer-ghost-remainder model)) (string/format "%j" (composer/composer-ghost-remainder model)))
  (type-string model " ")
  (check (= "/themes " (composer-value model)) "a space typed next is not doubled")
  (type-string model "k")
  (check (= "/themes k" (composer-value model)) (composer-value model))
  (editor/reset (model :editor))
  (type-string model "/und")
  (press model :tab)
  (check (= "/undo" (composer-value model)) (composer-value model))
  (editor/reset (model :editor)))

(deftest "slash menu: letters typed in capitals read in the case Tab writes, under the ghost"
  (each h [30 13]
    (def model (frame-model 100 h))
    (type-string model "/SE")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "> /sessions") (string h " rows: " (string/join rows "\n")))
    (check (not (rows-carry? rows "/SEssions")) "never the typed case glued to the ghost")
    (check (= "/SE" (composer-value model)) "the draft itself is left as typed")
    (press model :tab)
    (check (= "/sessions " (composer-value model)) "Tab writes what the row read")))

(deftest "a docked panel over a short reply shows the reply in the header's blanks rather than a column of blank rows"
  (defn screen [w h cmd]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size w h))
    (def at "2026-12-20T04:38:00Z")
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "say hi"}] "disposition" "started" "role" "user"} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "Hi! I am Nodecode.\nReady to help.\nWhat is next?"}} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" {"turn_id" "t1" "occurred_at" at}})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/run-slash model cmd)
    (frame/compose-frame model)
    (map lay/plain-frame-row (frame/compose-frame model)))
  (each [w h cmd] [[80 22 "/themes"] [80 18 "/themes"] [56 18 "/themes"] [120 18 "/themes"] [80 16 "/snapshots"]]
    (def rows (screen w h cmd))
    (check (find |(string/find "What is next?" $) rows) (string/format "%dx%d %s: the reply's last line shows: %q" w h cmd rows))
    (check (find |(string/find "Ready to help." $) rows) (string/format "%dx%d %s: and the line over it: %q" w h cmd rows))))

(deftest "ctrl+f at 80x24 gives the list the panel's blank rows too, and a row or two more is not offered"
  (defn listed [model] (length (filter |(peg/match '(* (any " ") (opt (+ "›" ">")) (any " ") "/" (range "az")) $)
                                       (map mouse/plain-frame-row (frame/compose-frame model)))))
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (frame/run-slash model "/help")
  (def docked (listed model))
  (check (rows-carry? (frame/compose-frame model) "full screen") "offered at 80x24")
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (model :dialog-fullscreen) "full screen engages")
  (check (>= (listed model) (+ docked 4)) (string "and lists rows more: " docked " → " (listed model)))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def title-at (find-index |(string/find "Shortcuts" $) rows))
  (check (string/find "Type to search" (rows (inc title-at))) (string/format "no blank row under the title: %q" rows))
  (press model :escape)
  # A short window's panel is tight already: full screen would add a row.
  (def model (frame-model 56 18))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (dialog/open-picker-dialog model "Many" (seq [i :range [0 80]] (dialog/picker-row :label (string "r" i) :value i)) nil)
  (check (not (rows-carry? (frame/compose-frame model) "full screen"))
         (string/format "a row more is not offered at 56x18: %q" (map mouse/plain-frame-row (frame/compose-frame model))))
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (not (model :dialog-fullscreen)) "and ctrl+f keeps it docked")
  (press model :escape))

(deftest "a compact panel names a tabbed list's tab beside its title, in the stub too"
  (defn shot [model] (map mouse/plain-frame-row (frame/compose-frame model)))
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (frame/run-slash model "/models")
  (frame/update model (msg/window-size 80 6))
  (check (rows-carry? (shot model) "Models · Main") (string/format "the tab beside the title: %q" (shot model)))
  (press model :tab) (press model :tab)
  (check (rows-carry? (shot model) "Models · Decider") (string/format "the tab Tab moved to: %q" (shot model)))
  (frame/update model (msg/window-size 40 5))
  (check (rows-carry? (shot model) "Models · Decider") (string/format "the stub names it too: %q" (shot model)))
  (press model :escape))

(deftest "a compact panel's typed search keeps its room: the title's count gives way first, and in the stub before the row Enter takes"
  (defn shot [model] (map mouse/plain-frame-row (frame/compose-frame model)))
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (frame/run-slash model "/help")
  (type-string model "session")
  (frame/update model (msg/window-size 30 6))
  (def rows (shot model))
  (check (find |(peg/find '(* "Shortcuts…" (some " ") "session") $) rows) (string/format "30x6: the title, then the search: %q" rows))
  (check (not (find |(string/find "(17" $) rows)) (string/format "30x6: no count cut to a number: %q" rows))
  (frame/update model (msg/window-size 80 6))
  (check (rows-carry? (shot model) "Shortcuts (17 of") (string/format "80x6: the count whole where it fits: %q" (shot model)))
  (press model :escape) (press model :escape)
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (frame/run-slash model "/help")
  (frame/update model (msg/window-size 40 5))
  (type-string model "exp")
  (def target ((dialog/picker-highlighted-row (dialog/current model)) :label))
  (def rows (shot model))
  (check (rows-carry? rows (string "exp → " target)) (string/format "40x5: the row Enter takes whole (%s): %q" target rows))
  (press model :escape) (press model :escape))

(deftest "dialog: on a later tab, a resize that wraps facts anew keeps the fourth fact selected"
  (theme/set-color-profile! :none)
  (def model (frame-model 40 16))
  (def facts ["These 7 days, $0.29 across 20 sessions and more words besides." "63 model calls."
              "12 calls were side work, a session's title or a note, $0.01."
              "Reusing the prompt from cache saved about $0.27." "1 of 39 turns failed."])
  (def rows (array/concat
              @[]
              (seq [[i f] :pairs facts] (dialog/picker-row :label (string "Today " f) :value [:today i] :key "today" :wrap true))
              (seq [[i f] :pairs facts] (dialog/picker-row :label f :value [:week i] :key "7d" :wrap true))))
  (def d (dialog/open-picker-dialog model "Usage" rows (fn [&] nil)))
  (dialog/register-picker-tabs d [{:label "Today" :value "today"} {:label "7 days" :value "7d"}] 1)
  (dialog/picker-seat-top d)
  (frame/compose-frame model)
  (repeat 3 (press model :down) (frame/compose-frame model))
  (check (= [:week 3] (dialog/picker-highlighted-value d)) (string/format "the cache fact picked at 40: %q" (dialog/picker-highlighted-value d)))
  (each [w h] [[44 16] [52 16] [60 16] [80 30] [100 30] [34 16] [60 16]]
    (frame/update model (msg/window-size w h))
    (def shown (map text/strip-escapes (frame/compose-frame model)))
    (check (= [:week 3] (dialog/picker-highlighted-value d))
           (string/format "%dx%d: still the cache fact: %q" w h (dialog/picker-highlighted-value d)))
    (check (find |(and (string/find "› " $) (string/find "Reusing" $)) shown)
           (string/format "%dx%d: its row is marked:\n%s" w h (string/join shown "\n")))))

(deftest "/effort and /settings mark Default current while no rung is pinned, as /models does"
  (def was models/api-call)
  (var set? false)
  (def posts @[])
  (set models/api-call (fn [model method path body then]
                         (cond (string/has-prefix? "/api/gateway/target" path)
                               (then model @{"provider" "acme" "model" "m2" "effort" "medium" "effort_set" set?
                                             "efforts" @["low" "medium" "high"]})
                               (string/has-suffix? "/effort" path)
                               (do (array/push posts (body "effort")) (then model @{}))
                               (then model @{}))))
  (def model (frame-model 80 24))
  (commands/execute-slash-command model "/effort")
  (def d (dialog/current model))
  (def row (dialog/picker-highlighted-row d))
  (check (= :default (row :value)) (string/format "selected: %q" (row :label)))
  (check (= "current" (get-in row [:badge 0])) "Default carries the badge")
  (check (nil? (get-in (find |(= "medium" ($ :value)) (d :rows)) [:badge])) "not the rung it resolves to")
  (check (not (rows-carry? (frame/compose-frame model) "select")) "no Enter on Default current, as on every current row")
  (press model :enter)
  (check (deep= @[] posts) (string/format "Enter on Default pins nothing: %q" posts))
  (check (= d (dialog/current model)) "and the ladder stays")
  (press model :escape)
  (set set? true)
  (commands/execute-slash-command model "/effort")
  (check (= "medium" ((dialog/picker-highlighted-row (dialog/current model)) :value)) "a pinned rung is current")
  (press model :escape)
  (set models/api-call was)
  (defn effort-badge [] (get-in (find |(= "Reasoning effort" ($ :label)) (settings-sheet/settings-items model)) [:badge 0]))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "m2"})
  (check (= "Default (medium)" (effort-badge)) (string/format "no rung pinned: %q" (effort-badge)))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "m2" "effort" "high"})
  (check (= "high" (effort-badge)) (string/format "a pinned rung: %q" (effort-badge))))

(deftest "/help: a search for an alias puts its command first and names the alias on its row"
  (each [typed name alias] [["new" "/clear" "/new"] ["compact" "/evict" "/compact"] ["/quit" "/exit" "/quit"]]
    (def model (frame-model 100 30))
    (commands/open-help-dialog model)
    (type-string model typed)
    (def d (dialog/current model))
    (def top (first (dialog/picker-visible-rows d)))
    (check (= name (top :value)) (string/format "%s: %s leads, not %q" typed name (top :value)))
    (check (= (string name " (" alias ")") (top :label)) (string/format "%s: the alias shown: %q" typed (top :label)))
    (check (rows-carry? (frame/compose-frame model) (string name " (" alias ")")) (string typed ": painted with it")))
  (def model (frame-model 100 30))
  (commands/open-help-dialog model)
  (type-string model "clear")
  (check (= "/clear" ((first (dialog/picker-visible-rows (dialog/current model))) :label)) "found by its own name, no alias added"))

(deftest "slash: a refusal names the command in lower case, the line put back as typed"
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/Rewind zz")
  (check (= "/rewind takes no argument; /rewind alone opens it" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (check (= "/Rewind zz" (editor/value (model :editor))) "the line stays as typed")
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/EXIT now")
  (check (= "/exit takes no argument; /exit alone quits" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (editor/reset (model :editor)))

(deftest "a docked panel over a short reply never cuts the reply's first line where the header's rows would show it whole, nor hides a reply that fits"
  (defn screen [w h cmd]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size w h))
    (defn at [s] {"turn_id" "t1" "occurred_at" (string "2026-12-20T04:38:0" s "Z")})
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "say hi"}] "disposition" "started" "role" "user"} "metadata" (at "0.0")})
    (ig/apply-event (model :state) {"type" "turn.started" "payload" {"model" "m1" "provider" "mock"} "metadata" (at "0.0")})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "Hi! I'm Nodecode, up and running. What would you like to work on?"}} "metadata" (at "2.1")})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" (at "2.1")})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/run-slash model cmd)
    (frame/compose-frame model)
    (map lay/plain-frame-row (frame/compose-frame model)))
  # Three rows over /themes at 15 rows hold a two-line reply whole, not
  # its summary too: the reply shows, the summary gives way.
  (each [w h cmd summary] [[40 16 "/gateway" true] [80 17 "/themes" true] [120 15 "/themes" true]
                           [80 15 "/themes" false] [56 15 "/themes" false]]
    (def rows (screen w h cmd))
    (check (find |(string/find "Hi! I'm Nodecode" $) rows) (string/format "%dx%d %s: the reply's first line shows: %q" w h cmd rows))
    (check (find |(string/find "on?" $) rows) (string/format "%dx%d %s: and its last: %q" w h cmd rows))
    (check (= summary (truthy? (find |(string/find "Worked for" $) rows)))
           (string/format "%dx%d %s: the turn's summary under it %s: %q" w h cmd (if summary "too" "gives way") rows))))

(deftest "a short turn over a tall docked list shows its prompt, the gap under it and its reply as written at 29-34 rows"
  (each h (range 29 35)
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size 100 h))
    (defn at [s] {"turn_id" "t1" "occurred_at" (string "2026-12-20T04:38:0" s "Z")})
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "say hi in one line"}] "disposition" "started" "role" "user"} "metadata" (at "0.0")})
    (ig/apply-event (model :state) {"type" "turn.started" "payload" {"model" "m1" "provider" "mock"} "metadata" (at "0.0")})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" "Hi! I'm Nodecode, up and ready to help."}} "metadata" (at "0.7")})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" (at "0.7")})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size 100 h))
    (dialog/open-picker-dialog model "Models" (seq [i :range [0 60]] (dialog/picker-row :label (string "model " i) :value i)) nil :searchable true)
    (frame/compose-frame model)
    (def rows (map |(string/trim $) (map lay/plain-frame-row (frame/compose-frame model))))
    (def p (find-index |(string/has-prefix? "say hi in one line" $) (array/slice rows 1)))
    (def p (and p (inc p)))
    (check (and p (deep= @["" ""] (array/slice rows (inc p) (+ p 3))) (string/has-prefix? "Hi! I'm Nodecode" (rows (+ p 3))))
           (string/format "100x%d: the prompt, two gap rows, the reply: %q" h rows))
    (check (and p (string/has-prefix? "Worked for" (rows (+ p 5)))) (string/format "100x%d: the summary under it: %q" h rows))))

(deftest "a cramped footer drops navigate before full screen, and keeps restore while full screen is on"
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (dialog/open-picker-dialog model "Many" (seq [i :range [0 80]] (dialog/picker-row :label (string "r" i) :value i)) (fn [&] nil)
                             :hint "enter select  esc close  ↑↓ navigate  tab next tab")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "ctrl+f  full screen") (string/format "full screen still offered at 80 columns: %q" rows))
  (check (not (rows-carry? rows "navigate")) "navigate went first")
  (check (rows-carry? rows "tab  next tab") "the panel's own key kept")
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (model :dialog-fullscreen) "full screen engages")
  (frame/update model (msg/window-size 40 16))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "ctrl+f  restore") (string/format "at 40x16 the footer still says full screen is on: %q" rows))
  (press model :escape))

(deftest "a cramped footer keeps navigate when dropping full screen alone makes room for it"
  (each w [80 82 84]
    (def model (frame-model w 24))
    (ig/ingest-submitted-prompt (model :state) "hello")
    (dialog/open-picker-dialog model "Many" (seq [i :range [0 80]] (dialog/picker-row :label (string "r" i) :value i)) (fn [&] nil)
                               :hint "enter select  esc close  ↑↓ navigate  tab next tab  f2 rename")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "↑↓  navigate") (string/format "%dx24: navigate fits once full screen goes: %q" w rows))
    (check (not (rows-carry? rows "full screen")) (string/format "%dx24: full screen gave way: %q" w rows))
    (check (rows-carry? rows "f2  rename") (string/format "%dx24: the panel's own keys kept: %q" w rows))
    (press model :escape)))

(deftest "the one-row stub keeps the row Enter takes before Esc's word"
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (frame/run-slash model "/help")
  (frame/update model (msg/window-size 40 5))
  (type-string model "exp")
  (each w [44 50 54 56 58 60]
    (frame/update model (msg/window-size w 5))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "exp → /export") (string/format "%dx5: Enter's row shows whole: %q" w rows)))
  (press model :escape)
  (press model :escape))

(deftest "the compact title row drops a title it cannot keep a word of, the typed search shown whole"
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (frame/run-slash model "/help")
  (type-string model "session")
  (each w [20 22 24 26 30]
    (frame/update model (msg/window-size w 6))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows " session") (string/format "%dx6: the search whole: %q" w rows))
    (check (not (rows-carry? rows "Shortc…")) (string/format "%dx6: no title cut inside its word: %q" w rows)))
  (press model :escape)
  (press model :escape))

(deftest "slash menu on a 12-13 row window spans the one-row composer's width, as it spans the box's at 14+"
  (defn rail-gap [h]
    (def model (frame-model 80 h))
    (ig/ingest-submitted-prompt (model :state) "hello")
    (type-string model "/")
    (def row (find |(string/find "› /help" $) (map mouse/plain-frame-row (frame/compose-frame model))))
    (press model :escape)
    # Columns right of the rail's thumb: the box's right edge plus the rail's pad.
    (- (text/display-width row) (text/display-width (string/slice row 0 (+ 3 (string/find "▐" row))))))
  (check (= 2 (rail-gap 13)) (string "13 rows: the menu reaches the window's edge, as the one-row composer does: " (rail-gap 13)))
  (check (= 2 (rail-gap 12)) (string "12 rows: " (rail-gap 12)))
  (check (= 4 (rail-gap 16)) (string "16 rows: the box's edge, two columns in: " (rail-gap 16))))

(deftest "dialog: a /help row found by its alias lines its description up with the rest"
  (each [w h query aliased] [[80 24 "new" "/clear (/new)"] [100 30 "quit" "/exit (/quit)"] [100 30 "rewind" "/tree (/rewind)"]]
    (def model (frame-model w h))
    (commands/open-help-dialog model)
    (type-string model query)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    # Where each row's description starts, in columns: past its label and the gap.
    (defn detail-col [row]
      (when-let [m (peg/match ~(* (any (+ " " "›")) (some (if-not "  " 1)) (some " ") ($)) row)]
        (text/display-width (string/slice row 0 (m 0)))))
    (def found (find |(string/find aliased $) rows))
    (check found (string aliased " is listed"))
    (def cols (distinct (seq [r :in rows
                              :when (or (string/find "/changes" r) (string/find "/fork" r) (string/find "Ctrl+Q" r)
                                        (string/find "/undo " r) (= r found))
                              :let [c (detail-col r)] :when c] c)))
    (check (= 1 (length cols)) (string query ": descriptions start at " (string/format "%j" cols)))
    (press model :escape)))

(deftest "usage: sessions in two folders that share a tail name each folder as the Folders table does, under the table's column header"
  (def answer (usage-answer "7d"))
  (put answer "sessions" @[@{"id" "s1" "title" "Run sleep and ls in the shell" "folder" "/k/tui/home/work" "ms" 6400 "cost_usd" 0.03 "calls" 2}
                           @{"id" "s2" "title" "Tokyo" "folder" "/k/r29a/home/work" "ms" 17000 "cost_usd" 0.02 "calls" 1}])
  (put answer "folders" @[@{"folder" "/k/tui/home/work" "sessions" 1 "ms" 6400 "cost_usd" 0.03}
                          @{"folder" "/k/r29a/home/work" "sessions" 1 "ms" 17000 "cost_usd" 0.02}])
  (stub-account @{"/api/gateway/usage?range=7d" answer})
  (each [w h] [[120 36] [56 18]]
    (def model (frame-model w h))
    (put model :client @{})
    (frame/run-slash model "/usage")
    # Full height: a short window's docked panel shows few rows.
    (frame/update model (msg/key "f" :mod msg/mod-ctrl))
    (def frames @[])
    (repeat 12
      (array/push frames (map mouse/plain-frame-row (frame/compose-frame model)))
      (press model :page-down))
    (def seen (array/concat @[] ;frames))
    # Wide, each row names its folder; at 56 the titles keep their room
    # and the parts after the spend go whole, the header with them.
    (def both (find (fn [f] (and (find |(string/find "Costliest" $) f) (find |(string/find "Run sle" $) f))) frames))
    (def sleep (find |(string/find "Run sle" $) (or both seen)))
    (def tokyo (find |(string/find "Tokyo" $) seen))
    (if (= w 120)
      (do (check (and sleep (string/find "tui/home/work" sleep) (string/find "6.4s" sleep)) (string w "x" h ": " sleep))
        (check (and tokyo (string/find "r29a/home/work" tokyo) (string/find "17s" tokyo)) (string w "x" h ": " tokyo)))
      (check (and sleep (string/find "Run sleep and ls" sleep)) (string w "x" h ": the title keeps its room: " sleep)))
    # The header stands over the parts it names.
    (def header (find |(and (string/find "Costliest" $) (string/find "spend" $)) (or both seen)))
    (defn col [line at] (text/display-width (string/slice line 0 at)))
    (check (and header (= (col header (string/find "spend" header)) (col sleep (string/find "$0.03" sleep))))
           (string w "x" h ": the sessions' column header names their parts, over them: " header " / " sleep))
    (check (= (length (string/split " · " (string/slice header (string/find "spend" header))))
              (length (string/split " · " (string/trimr (string/slice sleep (string/find "$0.03" sleep)) " █"))))
           (string w "x" h ": the header names as many parts as the rows show: " header " / " sleep))
    (press model :escape)))

(deftest "slash: a near spelling of a command with a slash after it (/sett/STAT, /stauts/x) is refused, not sent"
  (def model (frame-model 100 30))
  (each [line said] [["/sett/STAT" "Unknown command /sett/STAT: did you mean /settings? /help lists them; start with // to send it as text"]
                     ["/stauts/x" "Unknown command /stauts/x: did you mean /status? /help lists them; start with // to send it as text"]]
    (history/replace-composer-text model "")
    (check (deep= [(string/ascii-lower (string/slice line 1)) "" (string/slice line 1)] (slash/parse-slash-input line))
           (string line ": a slip, not a path"))
    (type-string model line)
    (press model :enter)
    (check (= said (status-said model)) (status-said model))
    (check (= line (composer-value model)) (string line ": the line stays to fix")))
  (history/replace-composer-text model "")
  (check (nil? (slash/parse-slash-input "/nowhere/deep/file.txt make this")) "a path under no command's spelling stays a prompt"))

(deftest "usage at 56 columns: a table's header stands over its rows' values and names as many parts as they show"
  (def answer (usage-answer "7d"))
  (put answer "models" @[@{"model" "claude-sonnet-x-y" "calls" 63 "cached_share" 0.64 "cost_usd" 0.28}])
  (put answer "sessions" @[@{"id" "s1" "title" "Reply with just the word" "folder" "/k/tui/home/work" "ms" 6400 "cost_usd" 0.03 "calls" 2}])
  (stub-account @{"/api/gateway/usage?range=7d" answer})
  (each w [56 120]
    (def model (frame-model w 40))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (frame/update model (msg/key "f" :mod msg/mod-ctrl))
    (def lines (map mouse/plain-frame-row (frame/compose-frame model)))
    (defn parts [line from] (length (string/split " · " (string/trim (string/slice line from)))))
    (def head (find |(string/find "spend · folder" $) lines))
    (def row (find |(string/find "Reply" $) lines))
    (defn col [line at] (text/display-width (string/slice line 0 at)))
    (check (and head row (= (col head (string/find "spend" head)) (col row (string/find "$0.03" row))))
           (string/format "%d: the sessions' header over their values:\n%s\n%s" w head row))
    (def mhead (find |(string/find "Models" $) lines))
    (def mrow (find |(string/find "claude-sonnet" $) lines))
    (check (and mhead mrow (= (parts mhead (string/find "spend" mhead)) (parts mrow (string/find "$0.28" mrow))))
           (string/format "%d: the models' header names each part its row shows:\n%s\n%s" w mhead mrow))
    (press model :escape)))

(deftest "settings: the sheet's list never ends on a bare heading, its row left blank till the heading's first item shows"
  (each [w h] [[56 16] [56 17] [56 18] [56 19] [56 20] [40 16]]
    (def model (frame-model w h))
    (frame/run-slash model "/settings")
    (def headings (seq [it :in (settings-sheet/settings-items model) :when (it :heading)] (it :label)))
    (def rows (sheet-rows model))
    (def footer (find-index |(string/find "esc  close" $) rows))
    (def listed (filter |(not (empty? (string/trim (string/replace-all "▾" "" (string/replace-all "▴" "" $)))))
                        (array/slice rows 2 footer)))
    (def last-row (string/trim (string/replace-all "▾" "" (last listed))))
    (check (not (index-of last-row headings)) (string/format "%dx%d: the list ends on %q" w h last-row))
    (press model :escape)))

(deftest "settings: a narrow sheet drops a value's last parts whole: 'Providers  1 connected', not '1 connected ·…'"
  (def saved (config/get-in ["providers"]))
  (config/set-in! ["providers" "llocal"] @{"sdk" "openai-completions" "base_url" "http://127.0.0.1:1/v1" "models" ["x"]})
  (config/set-in! ["providers" "anthropic"] @{"api_key" "x"})
  (config/invalidate)
  (defer (do (config/set-in! ["providers"] (or saved :remove)) (config/invalidate))
    (def model (frame-model 30 10))
    (frame/run-slash model "/settings")
    (def row (find |(string/find "Providers" $) (sheet-rows model)))
    (check (and row (string/find "connected" row) (not (string/find "·" row)) (not (string/find "…" row)))
           (string/format "whole parts: %q" row))
    (press model :escape)))

(deftest "over /themes at 18 rows a two-paragraph reply keeps its last paragraph and 'Worked for', as 17 rows do"
  (def reply (string "Hello! I'm Nodecode, a Janet process that can run shell commands, edit files and extend itself. "
                     "What would you like to work on?\n\nSlack and Telegram aren't set up yet. If you want either one, I can walk you through it."))
  (each [w h] [[80 17] [80 18] [56 18] [80 19] [80 20]]
    (def model (m/make-model :session-id "s-slash"))
    (frame/update model (msg/window-size w h))
    (defn at [s] {"turn_id" "t1" "occurred_at" (string "2026-12-20T04:38:0" s "Z")})
    (ig/apply-event (model :state) {"type" "turn.input_committed" "payload" {"content" [{"type" "text" "text" "hello there"}] "disposition" "started" "role" "user"} "metadata" (at "0.0")})
    (ig/apply-event (model :state) {"type" "turn.started" "payload" {"model" "m1" "provider" "mock"} "metadata" (at "0.0")})
    (ig/apply-event (model :state) {"type" "turn.assistant_message_completed" "payload" {"message" {"content" reply}} "metadata" (at "1.2")})
    (ig/apply-event (model :state) {"type" "turn.completed" "payload" {"rounds" 1} "metadata" (at "1.2")})
    (put model :transcript-dirty true)
    (frame/update model (msg/window-size w h))
    (frame/run-slash model "/themes")
    (frame/compose-frame model)
    (def rows (map |(string/trim (lay/plain-frame-row $)) (frame/compose-frame model)))
    (def said (string/format "%dx%d: %q" w h rows))
    (check (find |(string/has-prefix? "Slack and Telegram" $) rows) said)
    (check (find |(string/has-suffix? "you through it." $) rows) said)
    (check (find |(string/has-prefix? "Worked for" $) rows) said)))


(deftest "slash: a bare command refused with its line kept opens no menu under the refusal until the line is edited"
  (def model (frame-model 100 30))
  (def was (m/slash-commands "redo"))
  (put m/slash-commands "redo" (fn [model args] (composer/refuse-line model "/redo" "redo: works in a chat room") nil))
  (type-string model "/redo")
  (check (composer/composer-suggestions model) "typed, the menu offers it")
  (press model :enter)
  (put m/slash-commands "redo" was)
  (check (= "/redo" (composer-value model)) "the line is kept to fix")
  (check (string/find "chat room" (status-said model)) (status-said model))
  (check (nil? (composer/composer-suggestions model))
         (string/format "no menu under the refusal: %q" (map |($ :text) (or (composer/composer-suggestions model) []))))
  (press model :backspace)
  (check (composer/composer-suggestions model) "edited, the menu is back"))

(deftest "/privacy at 40 columns: the verdict leads the headline, wrapped at its parts, and a source line leaves no dangling ·"
  (def model (frame-model 40 16))
  (put model :target @{"provider" "p-narrow" "model" "claude-sonnet-long-name"})
  (def key ["p-narrow" "claude-sonnet-long-name"])
  (put connection/connection-checks key
       @{:level :not-private :name "Anthropic" :label "Not private"
         :rows [[:no "Readable by Anthropic · US"] [nil "privacy.anthropic.com · checked 2026-11"]]})
  (commands/open-privacy-dialog model)
  (def screen (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "        Not private  " screen) screen)
  (check (string/find "claude-sonnet-long-name" screen) "the model's name is wrapped under it, not cut")
  (check (string/find "privacy.anthropic.com" screen) screen)
  (check (not (string/find "·…" screen)) screen)
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "/privacy at 40x16: a fact the view's last row cuts keeps its ` · ' parts apart, dropping the ones that do not fit whole"
  (def model (frame-model 40 16))
  (put model :target @{"provider" "p-cut" "model" "m-cut"})
  (def key ["p-cut" "m-cut"])
  (put connection/connection-checks key
       @{:level :not-private :name "Anthropic" :label "Not private"
         :rows [[nil "Certificate CN=api.anthropic.com · valid\u00a02026-12-20 to\u00a02027-01-19 · SHA-256\u00a09a1cff44a2cc5e74…"]]})
  (commands/open-privacy-dialog model)
  (frame/compose-frame model)
  (def rows (dialog/picker-visible-rows (dialog/current model)))
  (def to (find |(string/has-prefix? "to\u00a02027" ($ :label)) rows))
  (check (and to (= "to\u00a02027-01-19 · SHA-256\u00a09a1cff44a2cc5e74…" (to :wrap-rest)))
         (string/format "the rest from that row keeps the separator: %j" (map |($ :wrap-rest) rows)))
  # Painted on the view's last row, the rest keeps its whole first part.
  (def segs (dialog/dialog-entry-segs (merge to {:label (to :wrap-rest)}) false :room 28 :columns [0 28 0]))
  (check (= "to\u00a02027-01-19" (string/trimr (string/join (map |($ :text) segs)))) (string/format "%j" segs))
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "a dialog row's label of ` · ' parts too wide drops its last parts whole, not cut inside one"
  (defn shown [r room] (string/trimr (string/join (map |($ :text) (dialog/dialog-entry-segs r false :room room :columns [0 room 0])))))
  (def backup (dialog/picker-row :label "No backups yet · a failing model ends the turn" :heading true))
  (check (= "No backups yet" (shown backup 22)) (shown backup 22))
  (def head (dialog/picker-row :label "1 round · peak 5.1k · now 5.1k · 0 evictions"))
  (check (= "1 round · peak 5.1k · now 5.1k" (shown head 32)) (shown head 32))
  (check (= "1 round · peak 5.1k" (shown head 24)) (shown head 24))
  # A label of one part is cut as before, its mark kept.
  (def one (dialog/picker-row :label "Readable by the provider and its partners"))
  (check (string/has-suffix? "…" (shown one 20)) (shown one 20)))

(deftest "sheet: /settings at 56x13, moving up onto a section's first row brings the section's name into view over it"
  (def model (frame-model 56 13))
  (frame/run-slash model "/settings")
  (def s (dialog/current model))
  # Down to the last row, so the list scrolls.
  (def n (length (sheet/list-sheet-visible s)))
  (while (< (s :sel) (dec n)) (press model :down) (sheet-rows model))
  (def at (find-index |(= "Default model" ($ :label)) (sheet/list-sheet-visible s)))
  (while (> (s :sel) at) (press model :up) (sheet-rows model))
  (def rows (sheet-rows model))
  (def i (find-index |(string/find "Default model" $) rows))
  (check (and i (pos? i) (string/find "Models" (rows (dec i))))
         (string/join rows "\n"))
  (press model :escape))

(deftest "slash: /think's usage names the efforts its refusal names, and a rung with words after it is refused for those words"
  (check (string/has-prefix? "Usage: /think [EFFORT] · " (slash/usage-text "think")) (slash/usage-text "think"))
  (check (string/find "quarter" (slash/usage-text "evict")) (string "/evict takes a quarter, and says so: " (slash/usage-text "evict")))
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def posted @[])
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["low" "high"]})
                             (do (array/push posted body) (then model @{})))))
  (commands/execute-slash-command model "/think HIGH extra")
  (check (= "/think HIGH extra" (editor/value (model :editor))) (editor/value (model :editor)))
  (check (= "/think high takes nothing after it (not “extra”)" ((composer/active-status model) :text))
         ((composer/active-status model) :text))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/think HIGH")
  (check (deep= @[{"effort" "high"}] posted) (string/format "a rung typed in capitals is still set: %q" posted))
  (set commands/api-call was))

(deftest "slash: /usage, /think and /evict with a right choice, then words, refuse those words"
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi")
  (def was commands/api-call)
  (def home-was home/api-call)
  (def posted @[])
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["low" "high"]})
                             (do (array/push posted body) (then model @{})))))
  (set home/api-call (fn [model method path body then & _] (array/push posted body) (then model @{})))
  (each [line said] [["/usage 7 days x" "/usage 7 days takes nothing after it (not “x”)"]
                     ["/usage Month extra" "/usage month takes nothing after it (not “extra”)"]
                     ["/think HIGH extra" "/think high takes nothing after it (not “extra”)"]
                     ["/think Default x" "/think default takes nothing after it (not “x”)"]
                     ["/evict HALF extra" "/evict half takes nothing after it (not “extra”)"]
                     ["/evict a quarter x" "/evict a quarter takes nothing after it (not “x”)"]
                     ["/evict 40% more" "/evict 40% takes nothing after it (not “more”)"]
                     ["/usage fortnight x" "No range named “fortnight x”: /usage takes today, 7 days (week), 30 days (month) or all"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  (check (empty? posted) (string/format "nothing refused is sent: %q" posted))
  (set commands/api-call was)
  (set home/api-call home-was))

(deftest "slash: /rename drops one pair of quotes round the name, and /rename \"\" clears it"
  (check (= "" (util/unquoted "\"\"")) "two quotes are empty")
  (check (= "it's" (util/unquoted "it's")) "a lone quote stays")
  (check (= "a \"b\"" (util/unquoted "a \"b\"")) "quotes inside stay")
  (def model (frame-model 100 24))
  (ig/ingest-submitted-prompt (model :state) "say hi")
  (def was commands/api-call)
  (def posted @[])
  (set commands/api-call (fn [model method path body then & _]
                           (array/push posted (body "title"))
                           (then model @{"title" (if (empty? (body "title")) "say hi" (body "title"))})))
  (each [line title] [["/rename \"Quoted name\"" "Quoted name"] ["/rename 'single'" "single"]
                      ["/rename “curly”" "curly"] ["/rename \"\"" ""]]
    (array/clear posted)
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (deep= @[title] posted) (string/format "%s named %j" line posted)))
  (check (string/has-prefix? "Name cleared" (status-said model)) (status-said model))
  (set commands/api-call was))

(deftest "a dialog heading too wide for its row is cut back to a whole word"
  (defn shown [r room] (string/trimr (string/join (map |($ :text) (dialog/dialog-entry-segs r false :room room :columns [0 room 0])))))
  (def decider (dialog/picker-row :label "Judgments as probabilities" :heading true))
  (check (= "Judgments as…" (shown decider 22)) (shown decider 22))
  (check (= "Judgments as probabilities" (shown decider 30)) "whole where it fits")
  # One word longer than the row still shows what fits, its mark kept.
  (def word (dialog/picker-row :label "Supercalifragilistic" :heading true))
  (check (= "Supercalif…" (shown word 11)) (shown word 11))
  # A row that is not a heading keeps the room as before.
  (def one (dialog/picker-row :label "Judgments as probabilities"))
  (check (= "Judgments as probabil…" (shown one 22)) (shown one 22)))

(deftest "sheet: /settings, walking up from part way down or from the last row, shows each section's name over its first row"
  (each [w h] [[56 18] [56 19] [56 13] [80 20]]
    (def model (frame-model w h))
    (frame/run-slash model "/settings")
    (def s (dialog/current model))
    (def v (sheet/list-sheet-visible s))
    # Part way down, and all the way: the view's top row differs.
    (for _ 0 (if (= h 18) 10 (length v)) (press model :down) (sheet-rows model))
    (while (> (s :sel) 1)
      (press model :up)
      (def rows (sheet-rows model))
      (def at (s :sel))
      (when (get (get v (dec at)) :heading)
        (def i (find-index |(string/find (string "› " ((v at) :label)) $) rows))
        (check (and i (pos? i) (string/find ((v (dec at)) :label) (rows (dec i))))
               (string/format "%dx%d on %s:\n%s" w h ((v at) :label) (string/join rows "\n")))))
    (press model :escape)))

(deftest "/privacy on a 7- or 8-row window opens on its verdict, and the arrows show every row in turn"
  (def facts [[:no "Through proxy http://127.0.0.1:43007"] [nil "Certificate CN=api.anthropic.com"]
              [:no "Readable by Anthropic"] [:no "Kept 30 days"] [nil "privacy.anthropic.com"]])
  (def words ["Not private · m-7 · Anthropic" ;(map |($ 1) facts)])
  (each [h session] [[7 false] [8 false] [7 true] [8 true]]
    (def model (frame-model 60 h))
    (when session
      (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
      (put model :transcript-dirty true)
      (frame/update model (msg/window-size 60 h)))
    (put model :target @{"provider" "p-7" "model" "m-7"})
    (def key ["p-7" "m-7"])
    (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
    (commands/open-privacy-dialog model)
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (def where (string/format "60x%d%s" h (if session ", a session" "")))
    (check (string/find (words 0) (screen)) (string/format "%s opens on the verdict:\n%s" where (screen)))
    # Down a row at a time: each fact comes into view, none passed by.
    (var seen (screen))
    (for _ 0 (length words) (press model :down) (set seen (string seen "\n" (screen))))
    (each w words (check (string/find w seen) (string/format "%s: down shows %s" where w)))
    (for _ 0 (length words) (press model :up))
    (check (string/find (words 0) (screen)) (string/format "%s: up comes back to the verdict:\n%s" where (screen)))
    (put connection/connection-checks key nil)
    (press model :escape)))

(deftest "slash: /effort default says Default, as the ladder's row and /settings' do"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  # A rung set before: Default is a change.
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["low" "medium" "high"] "effort" "low" "effort_set" true})
                             (then model @{}))))
  (commands/execute-slash-command model "/effort default")
  (def said ((composer/active-status model) :text))
  (check (= said "Reasoning effort: Default") said)
  (commands/execute-slash-command model "/think high")
  (check (= "Reasoning effort: high" ((composer/active-status model) :text)) "a rung is said as it is")
  (set commands/api-call was))

(deftest "slash: /models, /themes, /sessions and /import with a right choice, then words, refuse those words"
  (def model (frame-model 100 30))
  (def mwas models/api-call)
  (def cwas commands/api-call)
  (set models/api-call (fn [model method path body then]
                         (then model @{"models" @[@{"provider" "acme" "model" "rocket-5-5" "name" "Rocket 5.5"}
                                                  @{"provider" "acme" "model" "rocket-4" "name" "Rocket 4"}]})))
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions?" path) @[] @{:error "not found"}))))
  (each [line said] [["/models acme rocket-5-5 extra" "/models acme rocket-5-5 takes nothing after it (not “extra”)"]
                     ["/models Rocket-5-5 more words" "/models rocket-5-5 takes nothing after it (not “more” “words”)"]
                     ["/models nosuchprov model" "No provider named “nosuchprov”: /models alone lists them"]
                     ["/models rocket 9" "No model named “rocket 9”: /models alone lists them"]
                     ["/themes komorebi extra" "/themes komorebi takes nothing after it (not “extra”)"]
                     ["/themes nosuch extra" "No theme named “nosuch extra”: /themes alone lists them"]
                     [(string "/sessions " (m/session-id model) " extra")
                      (string "/sessions " (m/session-id model) " takes nothing after it (not “extra”)")]
                     ["/sessions zzzz extra" "No session named “zzzz extra”: /sessions alone lists them"]
                     ["/import Claude extra" "/import claude takes nothing after it (not “extra”)"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  (set models/api-call mwas)
  (set commands/api-call cwas))

(deftest "dialog: a report scrolled down never starts on a wrapped sentence's tail, and Up shows the sentence whole"
  (def sentence "1 call was side work, a session's title or a / note, which cost a little on its own, $0.001.")
  (var checked 0)
  (each h (range 14 34)
    (def model (frame-model 60 h))
    (dialog/open-picker-dialog model "Status"
                               [(dialog/picker-row :label "Today" :heading true)
                                (dialog/picker-row :label sentence :wrap true)
                                ;(seq [i :range [0 14]] (dialog/picker-row :label (string "Row " i) :detail "a figure"))]
                               (fn [model v] nil) :kind :status)
    (def d (dialog/current model))
    (defn top [] (frame/compose-frame model) (get (dialog/picker-visible-rows d) (d :view-offset)))
    (top)
    # Down, a row at a time, to the end and past it.
    (loop [_ :range [0 30]]
      (press model :down)
      (def r (top))
      (check (not (get r :continuation)) (string/format "%d rows: the view starts on a whole row, not %j" h (get r :label))))
    (def rows (dialog/picker-visible-rows d))
    # Up, back to the top: the sentence comes into view at its first row.
    (loop [_ :range [0 30]]
      (press model :up)
      (def r (top))
      (check (not (get r :continuation)) (string/format "%d rows: going up the view starts on a whole row, not %j" h (get r :label))))
    (when (get (get rows 2) :continuation) (++ checked))
    (dialog/set-dialog model nil))
  (check (pos? checked) "the sentence wrapped at 60 columns"))

(deftest "slash menu a few rows short on a footed window keeps the header: its blanks and the gap are lent first"
  (each [w h] [[80 14] [100 14] [60 14] [80 15] [80 16]]
    (def model (frame-model w h))
    (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1"}})
    (def st (model :state))
    (ig/apply-event st (ev "turn.input_committed" {"content" "say ok" "disposition" "started" "role" "user"}))
    (ig/apply-event st (ev "turn.started" {}))
    (ig/apply-event st (ev "turn.completed" {"text" "Ok."}))
    (put model :session-title "Again")
    (frame/render-state model)
    (frame/compose-frame model)
    (type-string model "/ex")
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (check (= h (length rows)) (string w "x" h ": the frame keeps its height"))
    (check (find |(string/find "Again" $) rows) (string/format "%dx%d: the header stays over the menu:\n%s" w h (string/join rows "\n")))
    (check (find |(string/find "/exit" $) rows) (string/format "%dx%d: and the menu lists /exit" w h))
    (press model :escape)))

(deftest "/help's description of /settings names every section of the sheet past General"
  (def detail (string/ascii-lower ((slash/find-builtin "settings") :help-detail)))
  (each item (settings-sheet/settings-items (frame-model 120 34))
    (when (and (item :heading) (not= "General" (item :label)))
      (def stem (string/ascii-lower (string/trimr (item :label) "s")))
      (check (string/find stem detail) (string "/help names " (item :label) ": " detail)))))

(deftest "usage: Enter on a fork's row opens it named in the header by the title its row showed"
  # The shell's own switch, not a stub: it says which session opened.
  (commands/put-handlers)
  (stub-account)
  (def model (frame-model 140 44))
  (put model :client @{})
  (frame/run-slash model "/usage")
  (def d (dialog/current model))
  (put d :selection (find-index |(= "s-costly" (get ($ :value) 1)) (dialog/picker-visible-rows d)))
  (press model :enter)
  (check (= "s-costly" (model :session-id)) "the session opens")
  (check (= "Opening “Costly 7d”…" (status-said model)) (status-said model))
  # A fork's replay brings its parent's turns first.
  (frame/fold-frame model {"payload" {"type" "session_stream_resumed" "accumulated_frames" []}})
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "the parent's prompt" :text-rev 0})
  (frame/render-state model)
  (check (= "Costly 7d" (paint/session-display-title model nil)) (string "the header: " (paint/session-display-title model nil)))
  (check (= "Opened “Costly 7d”" (status-said model)) (status-said model)))

(deftest "/privacy on a 7- or 8-row window reads a fact wrapped taller than the view a row at a time"
  (def facts [[:no "Through proxy http://127.0.0.1:43007 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19 · SHA-256 3ef56b8fb6dfbf6d0a1b2c3d4e5f60718293a4b5"]
              [:no "Readable by Anthropic · US"] [nil "privacy.anthropic.com · 2026-10"]])
  (def pieces ["to it" "2026-12-20 to 2027-01-19" "3ef56b8fb6dfbf6d0a1b" "Readable by Anthropic" "privacy.anthropic.com"])
  (each [h session] [[7 false] [8 false] [7 true] [8 true]]
    (def model (frame-model 60 h))
    (when session
      (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
      (put model :transcript-dirty true)
      (frame/update model (msg/window-size 60 h)))
    (put model :target @{"provider" "p-7" "model" "m-7"})
    (def key ["p-7" "m-7"])
    (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
    (commands/open-privacy-dialog model)
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (var seen (screen))
    (for _ 0 12 (press model :down) (set seen (string seen "\n" (screen))))
    (each w pieces (check (string/find w seen) (string/format "60x%d%s: down shows %s" h (if session ", a session" "") w)))
    (var up (screen))
    (for _ 0 12 (press model :up) (set up (string up "\n" (screen))))
    (each w pieces (check (string/find w up) (string/format "60x%d%s: up shows %s" h (if session ", a session" "") w)))
    (check (string/find "Not private · m-7" (screen)) (string/format "60x%d: up comes back to the verdict" h))
    (put connection/connection-checks key nil)
    (press model :escape)))

(deftest "the full slash menu on a footed window short of rows keeps the session's header: the blank over the footer is lent first"
  (each [w h] [[80 14] [80 15] [80 16] [100 14] [60 15]]
    (def model (frame-model w h))
    (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1"}})
    (def st (model :state))
    (ig/apply-event st (ev "turn.input_committed" {"content" "say ok" "disposition" "started" "role" "user"}))
    (ig/apply-event st (ev "turn.started" {}))
    (ig/apply-event st (ev "turn.completed" {"text" "Ok."}))
    (put model :session-title "Again")
    (frame/render-state model)
    (frame/compose-frame model)
    (type-string model "/")
    (frame/compose-frame model)
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (def listed ((model :dropdown-window) 1))
    (check (= h (length rows)) (string w "x" h ": the frame keeps its height"))
    (check (string/find "Again" (rows 0)) (string/format "%dx%d: the header on the top row:\n%s" w h (string/join rows "\n")))
    (check (>= listed (if (= h 14) 7 8)) (string/format "%dx%d: the menu lists as many rows as before: %d" w h listed))
    (check (not (empty? (string/trim (rows (- h 2))))) (string/format "%dx%d: the footer stays:\n%s" w h (string/join rows "\n")))
    (press model :escape)))

(deftest "ctrl+f's answer about a panel goes with it: Esc leaves no note in the composer"
  (def model (frame-model 60 30))
  (dialog/open-picker-dialog model "Few" (seq [i :range [0 3]] (dialog/picker-row :label (string "r" i) :value i)) nil)
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (rows-carry? rows "Every row already shows") (string/format "said in the panel: %q" rows))
  (press model :escape)
  (check (nil? (model :dialog)) "the panel is closed")
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (not (rows-carry? rows "Every row already shows")) (string/format "no note about a panel that is gone: %q" rows))
  (check (nil? (composer/active-status model)) "no status stands"))

(deftest "dialog: /help at 40 columns keeps → more in its footer, the only way to a cut description"
  (def model (frame-model 40 16))
  (commands/open-help-dialog model)
  (def rows (map |(text/strip-escapes (mouse/plain-frame-row $)) (frame/compose-frame model)))
  (check (rows-carry? rows "→  more") (string/join rows "\n"))
  (check (rows-carry? rows "esc  close") "Esc stays too")
  (press model :escape))

(deftest "/privacy on an 8-row window: a fact the view's last row cuts at a ` · ' part says it reads on with …"
  (def facts [[:no "Through proxy http://127.0.0.1:43007 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19"]
              [:no "Readable by Anthropic · US"]])
  (def model (frame-model 60 8))
  (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
  (put model :transcript-dirty true)
  (frame/update model (msg/window-size 60 8))
  (put model :target @{"provider" "p-8" "model" "m-8"})
  (def key ["p-8" "m-8"])
  (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
  (commands/open-privacy-dialog model)
  (def rows (map |(string/trim (string/trimr (mouse/plain-frame-row $) " █")) (frame/compose-frame model)))
  (def proxy (find |(string/find "Through proxy" $) rows))
  (check (and proxy (string/has-suffix? "…" (string/trimr proxy " █"))) (string/format "%j\n%s" proxy (string/join rows "\n")))
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "/themes WORD finds a word inside a name, as the picker's search does"
  (def was (themes/saved-theme-selection))
  (def model (frame-model))
  (type-string model "/themes kitty")
  (press model :enter)
  (check (= "Theme: Hello Kitty Lo-Fi" (status-said model)) (status-said model))
  (type-string model "/themes Daylight")
  (press model :enter)
  (check (= "Theme: Blueprint Daylight" (status-said model)) (status-said model))
  (type-string model "/themes o")
  (press model :enter)
  (check (string/has-prefix? "No theme named “o”: did you mean " (status-said model)) (status-said model))
  (check (= "/themes o" (string/trim (composer-value model))) "a letter inside names is no word of one: the line is kept")
  (history/replace-composer-text model "")
  (themes/save-theme-selection was)
  (themes/engage-theme))

(deftest "slash menu: on a narrow window a row found by its alias still names that alias"
  (each [typed row alias others] [["/ch" "/tree" "(/checkpoints)" "/rewind"] ["/res" "/sessions" "(/resume)" "/agents"]]
    (def model (frame-model 60 24))
    (type-string model typed)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def found (find |(and (string/find row $) (string/find alias $)) rows))
    (check found (string/format "60 columns, %s: %s %s shows: %s" typed row alias (string/join rows "\n")))
    (check (and found (not (string/find others found))) (string typed ": only the alias matched, the others give way"))
    (check (not (find |(string/find "(/" $) (filter |(and (string/find "/changes" $) (not (string/find "/tree" $))) rows)))
           (string typed ": a row matched by its own name names no alias"))
    (history/replace-composer-text model "")))

(deftest "/export reads a quoted path whole and refuses words that are no part of the path"
  (def d (string home "/export-quoted"))
  (util/mkdirp d)
  (check (= (string d "/quoted path.md") ((commands/export-target (string "\"" d "/quoted path.md\"") "s.md") 0)) "a quoted path with spaces, without its quotes")
  (check (= (string d "/q x.md") ((commands/export-target (string "“" d "/q x\u201d") "s.md") 0)) "curly quotes too, the name made Markdown")
  (check (= (string d "/q.md") ((commands/export-target (string "'" d "/q.md'!") "s.md") 0)) "a ! after the quote still replaces")
  (def [p why] (commands/export-target (string "\"" d "/quoted path.md\" extra") "s.md"))
  (check (and (nil? p) (= "/export: “extra” is not part of the path: the path ends at its closing quote" why)) why)
  (def [p why] (commands/export-target (string d " more words") "s.md"))
  (check (and (nil? p) (= "/export: “more words” is not part of the path: quote a path with spaces" why)) why)
  (check (= (string d "/new notes.md") ((commands/export-target (string d "/new notes.md") "s.md") 0)) "a new name with a space is still a name")
  (check (not (os/stat (string d "/\"quoted path.md\" extra"))) "nothing written under the quotes")
  # Typed, the line is refused before the session is asked for, and kept.
  (def model (frame-model))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (type-string model "/export \"quoted path.md\" extra")
  (press model :enter)
  (check (= "/export: “extra” is not part of the path: the path ends at its closing quote" (status-said model)) (status-said model))
  (check (= "/export \"quoted path.md\" extra" (editor/value (model :editor))) "the line stays to fix"))

(deftest "dialog: the Rename note fits one row at 100 columns, no lone word on a row of its own"
  (def model (frame-model 100 30))
  (commands/rename-session model "s-slash" "old")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def shown (string/join rows "\n"))
  (check (find |(string/find "One line, cut at a word past 64 characters; left empty, the first prompt's line names it" $) rows) shown)
  (check (not (find |(index-of (string/trim $ " │") ["it" "names it"]) rows)) shown)
  (press model :escape))

(deftest "dialog: every row of a list starts its detail in one column, a long detail cut there rather than moved up beside a short label"
  (defn detail-starts [rows]
    # A list row: the `› ' or two-space marker, a label, two spaces or more, the detail.
    (seq [r :in rows
          :let [m (peg/match ~(* "    " (+ "> " "  ") (some (if-not "  " 1)) (some " ") (column) (if-not -1 1)) (string/replace "›" ">" r))]
          :when m]
      (last m)))
  (each [w h cmd least] [[80 24 "/help" 10] [56 18 "/gateway" 3] [56 18 "/help" 8]]
    (def model (frame-model w h))
    (frame/run-slash model cmd)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def list (filter |(peg/match ~(* "    " (+ "› " "  ") (+ "/" "Set up" "The ")) $) rows))
    (def starts (detail-starts list))
    (check (and (>= (length starts) least) (= 1 (length (distinct starts))))
           (string/format "%dx%d %s: %j\n%s" w h cmd starts (string/join rows "\n")))
    (press model :escape)))

(deftest "/export \"unclosed path: a quote opened and never closed is refused, no file written"
  (def [p why] (commands/export-target "\"unclosed path" "s.md"))
  (check (nil? p) "no path")
  (check (= "/export: the quote before “unclosed path” is never closed: close it after the path" why) why)
  (check (nil? ((commands/export-target "“curly" "s.md") 0)) "a curly quote too"))

(deftest "/evict through t1 extra refuses the extra word, and /evict t1 offers through t1"
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi")
  (def was home/api-call)
  (def posted @[])
  (set home/api-call (fn [model method path body then & _] (array/push posted body) (then model @{"evicted_turn_count" 1})))
  (defn run [line]
    (editor/reset (model :editor))
    (put model :composer-status nil)
    (commands/execute-slash-command model line))
  (run "/evict through t1 extra")
  (check (= "/evict through t1 takes nothing after it (not “extra”)" (status-said model)) (status-said model))
  (run "/evict T1")
  (check (= "No amount named “T1”: did you mean /evict through t1?" (status-said model)) (status-said model))
  (check (empty? posted) "nothing refused is sent")
  (run "/evict through t1")
  (check (deep= {"through" "t1"} (first posted)) (string/format "%q" posted))
  (set home/api-call was))

(deftest "dialog: the Rename note reads to its end at 30 and 34 columns on a window with rows to spare"
  (each [w h] [[30 40] [34 24] [30 24]]
    (def model (frame-model w h))
    (commands/rename-session model "s-slash" "old")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def shown (string/join rows "\n"))
    (check (rows-carry? rows "One line, cut at a") (string w "x" h ": its start\n" shown))
    (check (rows-carry? rows "names it") (string w "x" h ": its end\n" shown))
    (check (rows-carry? rows "left") (string w "x" h ": what an empty name does\n" shown))
    (press model :escape)))

(deftest "/privacy on a narrow window: each PgDn moves the view on, and PgDn and End reach the last fact"
  (def facts [[:no "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19 · SHA-256 3ef56b8fb6dfbf6d0a1b2c3d4e5f60718293a4b5"]
              [:no "Readable by Anthropic · US"] [:no "Kept 30 days, linked to your account (ZDR: enterprise)"]
              [nil "privacy.anthropic.com · 2026-10"]])
  (each [w h] [[40 16] [30 10]]
    (def model (frame-model w h))
    (put model :target @{"provider" "p-pg" "model" "m-pg"})
    (def key ["p-pg" "m-pg"])
    (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
    (commands/open-privacy-dialog model)
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (screen)
    (var last-off ((dialog/current model) :view-offset))
    (var paged (screen))
    (var at-end false)
    (for _ 0 8
      (press model :page-down)
      (def s (screen))
      (def off ((dialog/current model) :view-offset))
      (unless at-end
        (if (= off last-off)
          (set at-end true)
          (check (> off last-off) (string/format "%dx%d: PgDn moves down, %d after %d\n%s" w h off last-off s))))
      (set last-off off)
      (set paged (string paged "\n" s)))
    (check (string/find "2026-10" paged) (string/format "%dx%d: paging reaches the last fact\n%s" w h paged))
    (check (string/find "Readable by" paged) (string/format "%dx%d: paging shows every fact" w h))
    (press model :home)
    (press model :end)
    (check (string/find "2026-10" (screen)) (string/format "%dx%d: End shows the last fact\n%s" w h (screen)))
    (put connection/connection-checks key nil)
    (press model :escape)))

(deftest "sheet: Esc back from what /settings opened keeps the search typed there, on the row it opened"
  (def model (frame-model 80 24))
  (frame/run-slash model "/settings")
  (type-string model "trans")
  (press model :enter)
  (check (= "Transcript view" ((dialog/current model) :title)) "the search's row opens")
  (press model :escape)
  (def back (dialog/current model))
  (check (and back (dialog/sheet? back) (= "Settings" (back :title))) "Esc comes back to Settings")
  (check (= "trans" (back :query)) (string/format "the search is still typed: %j" (back :query)))
  (check (= "Transcript view" ((sheet/list-sheet-chosen back) :label)) "on the row it opened from")
  (press model :escape)
  (check (= "" ((dialog/current model) :query)) "Esc clears the search first")
  (press model :escape)
  (check (nil? (dialog/current model)) "then closes Settings"))

(deftest "usage at 56 columns: Costliest sessions keeps more of each title than at 40, and sessions in one folder do not each name it"
  (def answer (usage-answer "7d"))
  (put answer "sessions" @[@{"id" "s1" "title" "Reply with just the word ok" "folder" "/k/home/work" "ms" 6400 "cost_usd" 0.03 "calls" 2}
                           @{"id" "s2" "title" "Write a markdown table of fruits" "folder" "/k/home/work" "ms" 18000 "cost_usd" 0.03 "calls" 2}
                           @{"id" "s3" "title" "Run sleep 6 then say done" "folder" "/k/home/work" "ms" 17000 "cost_usd" 0.02 "calls" 2}])
  (put answer "folders" @[@{"folder" "/k/home/work" "sessions" 3 "ms" 41400 "cost_usd" 0.08}])
  (stub-account (tabseq [r :in ["today" "7d" "30d" "all"]] (string "/api/gateway/usage?range=" r) answer))
  (defn shown-title [w h]
    (def model (frame-model w h))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (def seen @[])
    (repeat 8
      (array/concat seen (map mouse/plain-frame-row (frame/compose-frame model)))
      (press model :page-down))
    (press model :escape)
    (def row (find |(string/find "Run sleep" $) seen))
    (def header (find |(string/find "Costliest" $) seen))
    (check (and header (not (string/find "folder" header))) (string/format "%dx%d: one folder, no folder column: %j" w h header))
    (check (not (find |(and (string/find "Run sleep" $) (string/find "home/work" $)) seen)) (string/format "%dx%d: %j" w h row))
    (string/trim (first (string/split "  " (string/trim (or row ""))))))
  (def at-40 (shown-title 40 16))
  (def at-56 (shown-title 56 18))
  (check (>= (length (string/trimr at-56 "…")) (length (string/trimr at-40 "…")))
         (string/format "56 shows %j, 40 shows %j" at-56 at-40))
  (check (= "Run sleep 6 then say done" at-56) (string/format "the whole title at 56: %j" at-56))
  (check (= "Run sleep 6 then say done" (shown-title 120 36)) "and wide"))

(deftest "/cells new with a name of two capitalised or quoted words names the cell, the sentence still reading"
  (def model (frame-model 100 24))
  (each [typed want] [["cells new My Cell" "Make a cell named “My Cell” that "]
                      ["cells new \"Price Watch\" tracks the price of tea" "Make a cell named “Price Watch” that tracks the price of tea"]
                      ["cells new weather" "Make a cell named weather that "]
                      ["cells new tracks spend" "Make a cell that tracks spend"]]
    (press model "/") (type-string model typed) (press model :enter)
    (check (= want (composer-value model)) (string typed ": " (composer-value model)))
    (history/replace-composer-text model "")))

(deftest "/evict's example names a turn the session holds, not a fixed t3"
  (def model (frame-model 100 30))
  (defn turn [id] (array/push ((model :state) :tail-rows) @{:kind :text :role "user" :turn-id id :text "q"}
                              @{:kind :text :role "assistant" :turn-id id :text "a"}))
  (turn "t1") (turn "t2")
  (commands/execute-slash-command model "/evict bogus")
  (check (string/has-suffix? "a percent or through TURN (t1)" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (turn "t3")
  (commands/execute-slash-command model "/evict bogus")
  (check (string/has-suffix? "a percent or through TURN (t2)" (status-said model)) (string "the one before the newest: " (status-said model)))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/evict through")
  (check (= "/evict through takes a turn: /evict through t2" (status-said model)) (status-said model)))

(deftest "/privacy on a narrow window: the wheel moves the view on to the last fact, never back up"
  (def facts [[:no "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19 · SHA-256 3ef56b8fb6dfbf6d0a1b2c3d4e5f60718293a4b5"]
              [:no "Readable by Anthropic · US"] [:no "Kept 30 days, linked to your account (ZDR: enterprise only)"]
              [nil "privacy.anthropic.com · 2026-10"]])
  (each [w h] [[40 16] [30 10]]
    (def model (frame-model w h))
    (put model :target @{"provider" "p-wh" "model" "m-wh"})
    (def key ["p-wh" "m-wh"])
    (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
    (commands/open-privacy-dialog model)
    (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
    (screen)
    (def [top band] (dialog/dialog-body-band model (dialog/current model)))
    (var last-off ((dialog/current model) :view-offset))
    (var seen (screen))
    (for _ 0 10
      (frame/update model (put (msg/mouse :wheel 10 (+ 2 top) :direction :down) :count 3))
      (def s (screen))
      (def off ((dialog/current model) :view-offset))
      (check (>= off last-off) (string/format "%dx%d: the wheel down never moves up, %d after %d\n%s" w h off last-off s))
      (set last-off off)
      (set seen (string seen "\n" s)))
    (check (string/find "2026-10" seen) (string/format "%dx%d: the wheel reaches the last fact's last line\n%s" w h seen))
    (put connection/connection-checks key nil)
    (press model :escape)))

(deftest "/privacy at 30x10, scrolled to the end: the scrollbar runs the whole band, its thumb on the last row"
  (def facts [[:no "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19 · SHA-256 3ef56b8fb6dfbf6d0a1b2c3d4e5f60718293a4b5"]
              [:no "Readable by Anthropic · US"] [:no "Kept 30 days, linked to your account (ZDR: enterprise only)"]
              [nil "privacy.anthropic.com · 2026-10"]])
  (def model (frame-model 30 10))
  (put model :target @{"provider" "p-th" "model" "m-th"})
  (def key ["p-th" "m-th"])
  (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
  (commands/open-privacy-dialog model)
  (frame/compose-frame model)
  (press model :end)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def [top band] (dialog/dialog-body-band model (dialog/current model)))
  (def body (array/slice rows top (+ top band)))
  (check (string/find "2026-10" (string/join body "\n")) (string/join rows "\n"))
  (check (string/find "█" (last body)) (string/format "the thumb on the band's last row\n%s" (string/join rows "\n")))
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "/privacy at 30x10: no row holds a ` · ' alone, and PgDn shows the words a fact taller than the view cut"
  (def facts [[:no "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid\u00a02026-12-20 to\u00a02027-01-19 · SHA-256\u00a03ef56b8fb6dfbf6d…"]
              [:no "Readable by Anthropic · US"] [:no "Kept 30 days, linked to your account (ZDR: enterprise only)"]
              [nil "privacy.anthropic.com · 2026-10"]])
  (def model (frame-model 30 10))
  (put model :target @{"provider" "p-cut" "model" "m-cut"})
  (def key ["p-cut" "m-cut"])
  (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
  (commands/open-privacy-dialog model)
  (defn screen [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (screen)
  (def rows (dialog/picker-visible-rows (dialog/current model)))
  (check (not (find |(= "·" (string/trim ($ :label))) rows)) (string/format "%j" (map |($ :label) rows)))
  (def paged @[;(screen)])
  (for _ 0 8 (press model :page-down) (array/concat paged (screen)))
  (check (find |(string/find "CN=*.anthropic" $) paged) (string/join paged "\n"))
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "/help: /models names its Backup tab, says Tab moves between its tabs, and a search for backup finds it"
  (def model (frame-model 80 24))
  (commands/open-help-dialog model)
  (type-string model "backup")
  (def found (map |($ :label) (filter |($ :label) (dialog/picker-visible-rows (dialog/current model)))))
  (check (find |(string/has-prefix? "/models" $) found) (string/format "%j" found))
  (press model :escape)
  (def models (slash/find-builtin "models"))
  (check (string/find "backup" (models :description)) (models :description))
  (def detail (models :help-detail))
  (each w ["Opens on Main" "Tab" "Auxiliary" "Decider" "Backup"]
    (check (string/find w detail) (string/format "%j in %j" w detail)))
  (check (not (string/find "Opens on providers" detail)) detail)
  (press model :escape))

(deftest "a no-break space after a command's name ends the name, as a space does"
  (check (deep= ["status" "" "status"] (slash/parse-slash-input "/status\u00a0")) "a trailing no-break space is padding")
  (check (deep= ["status" "extra" "STATUS"] (slash/parse-slash-input "/STATUS\u00a0extra")) "the words after it are the arguments")
  (check (deep= ["think" "high" "think"] (slash/parse-slash-input "/think\u202fhigh")) "a narrow no-break space too")
  (check (nil? (slash/suggestions "/status\u00a0")) "the menu closes as it does at a space")
  (check (not (nil? (slash/suggestions "/stat"))) "a name being typed still opens the menu"))

(deftest "/evict tN offers through tN only for a turn the context holds and can drop"
  (def model (frame-model 100 30))
  (defn turn [id &opt evicted]
    (array/push ((model :state) :tail-rows) @{:kind :text :role "user" :turn-id id :text "q" :evicted-p evicted}
                @{:kind :text :role "assistant" :turn-id id :text "a" :evicted-p evicted}))
  (defn said [line] (editor/reset (model :editor)) (commands/execute-slash-command model line) (status-said model))
  (turn "a") (turn "b")
  (check (= "“t2” is the newest turn, which is never evicted; /evict through t1 drops every one before it" (said "/evict t2"))
         (string "the newest: " (said "/evict t2")))
  (check (= "No turn “t9” here: the context holds t1 to t2" (said "/evict T9")) (said "/evict T9"))
  (check (= "No amount named “t1”: did you mean /evict through t1?" (said "/evict t1")) (said "/evict t1"))
  (turn "c") (turn "d")
  (each row ((model :state) :tail-rows) (when (index-of (row :turn-id) ["a" "b"]) (put row :evicted-p true)))
  (check (= "Turn t1 is already evicted: the context holds t3 to t4" (said "/evict t1")) (said "/evict t1"))
  (check (= "No amount named “t3”: did you mean /evict through t3?" (said "/evict t3")) (said "/evict t3"))
  (check (string/has-suffix? "a percent or through TURN (t3)" (said "/evict bogus")) (string "the example is a held turn: " (said "/evict bogus"))))

(deftest "the header title moves a column at a time as its room shrinks, never across the row to the left"
  (def model (frame-model 130 30))
  (put model :session-title "say the word blue, nothing else")
  (ig/ingest-submitted-prompt (model :state) "hi")
  (put (model :state) :session-usage @{:input 400 :cached 260000 :cost-known true :cost 0.004})
  (put (model :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m"})
  (var was nil)
  (loop [w :down-to [130 100]]
    (frame/update model (msg/window-size w 30))
    (def r (lay/plain-frame-row (get (frame/compose-frame model) (model :header-y))))
    (def at (string/find "say the word blue, nothing else" r))
    (check at (string w ": the title whole: " r))
    (when at
      (def lane (or (find-index |(not= 32 $) (string/slice r (+ at 31))) 0))
      (check (>= lane 8) (string w ": clear of the lane: " r))
      (when was (check (<= (- was at) 1) (string w ": from column " was " to " at ": " r)))
      (set was at))))

(deftest "/privacy at 30x10: a 3-tick wheel gesture never jumps past the unseen rest of a cut fact"
  (def facts [[:no "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19 · SHA-256 3ef56b8fb6dfbf6d0a1b2c3d4e5f60718293a4b5"]
              [:no "Readable by Anthropic · US"] [:no "Kept 30 days, linked to your account (ZDR: enterprise only)"]
              [nil "privacy.anthropic.com · 2026-10"]])
  (def model (frame-model 30 10))
  (put model :target @{"provider" "p-w3" "model" "m-w3"})
  (def key ["p-w3" "m-w3"])
  (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
  (commands/open-privacy-dialog model)
  (defn screen [] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (var seen (screen))
  (def [top band] (dialog/dialog-body-band model (dialog/current model)))
  (def total (length (dialog/picker-visible-rows (dialog/current model))))
  (def shown @{})
  (defn mark [] (def off ((dialog/current model) :view-offset))
    (for i off (min total (+ off band)) (put shown i true)))
  (mark)
  (for _ 0 8
    (frame/update model (put (msg/mouse :wheel 10 (+ 2 top) :direction :down) :count 3))
    (set seen (string seen "\n" (screen)))
    (mark))
  (check (string/find "enterprise only)" seen) (string/format "the cut fact's last row shows on the way down\n%s" seen))
  (check (all |(shown $) (range total)) (string/format "every row shows on the way down: %j of %d" (sort (keys shown)) total))
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "dialog: a field's value cut on the right says so with a trailing …, the caret left of it"
  (defn field-row [model] (find |(string/find "Name" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (each value ["Quarterly cloud cost review notes and follow ups" "数据管道迁移计划与成本审查会议记录以及后续行动项目清单"]
    (def model (frame-model 31 8))
    (def d (dialog/picker-dialog :title "Rename session" :input-label "Name" :input value :input-max 128))
    (dialog/set-dialog model d)
    (press model :home)
    (def row (string/trimr (field-row model)))
    (check (string/has-suffix? "…" (string/trimr row "│ ")) (string/format "%s at Home: the rest is marked %j" value row))
    (check (not (string/find "Name  …" row)) (string/format "nothing cut on the left at Home: %j" row))
    (each _ (range 20) (press model :right))
    (def row (string/trimr (field-row model)))
    (def core (string/trimr row "│ "))
    (check (and (string/find "Name  …" core) (string/has-suffix? "…" core))
           (string/format "%s mid-value: cut on both sides, both marked %j" value row))
    (def [cx] (dialog/dialog-cursor model))
    (check (< cx (theme/text-display-width (string/slice core 0 (- (length core) (length "…")))))
           (string/format "%s: the caret %d left of the trailing … in %j" value cx row))
    (press model :end)
    (def row (string/trimr (field-row model) "│ "))
    (check (not (string/has-suffix? "…" row)) (string/format "at the end nothing is cut on the right: %j" row))
    (press model :escape)))

(deftest "/help's /export detail says the file goes in the session's folder, as /export writes it"
  (def detail ((slash/find-builtin "export") :help-detail))
  (check (string/find "this session's folder" detail) detail)
  (check (not (string/find "shell's folder" detail)) detail))

(deftest "slash menu: Enter on a command that runs only with words puts it in the composer for them, as Tab does"
  (def model (frame-model 100 30))
  (type-string model "/bt")
  (press model :enter)
  (check (= "/btw " (composer-value model)) (string/format "the command waits for its question: %q" (composer-value model)))
  (check (not (get-in model [:composer-status :error-p])) (string/format "no refusal: %q" (status-said model)))
  # A command that runs bare still runs from the menu.
  (def model (frame-model 100 30))
  (type-string model "/hel")
  (press model :enter)
  (check (= "" (composer-value model)) (string/format "/help runs: %q" (composer-value model))))

(deftest "slash: a lone ? after a command is its usage: no file named ?.md, no session named ?"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def called @[])
  (set commands/api-call (fn [model method path & _] (array/push called path) nil))
  (each [line usage] [["/rename ?" "Usage: /rename [NAME] · "] ["/export ?" "Usage: /export [PATH] · "]
                      ["/export  ? " "Usage: /export [PATH] · "]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (commands/execute-slash-command model line)
    (check (string/has-prefix? usage (status-said model)) (string line ": " (status-said model)))
    (check (nil? (dialog/current model)) (string line ": nothing opens")))
  (check (empty? called) (string/format "nothing named or exported: %q" called))
  (check (not (os/stat (string (os/cwd) "/?.md"))) "no ?.md written")
  (check (not (slash/help-word? "what ?" (slash/find-command "btw"))) "a ? after a question's words stays words")
  (set commands/api-call was))

(deftest "/privacy at 30x10: 3-tick wheel gestures up from the end show every row, a fact taller than the view too"
  (def facts [[:no "Through proxy http://127.0.0.1:44485 · TLS 1.3 to it"]
              [nil "Certificate CN=*.anthropic.com · valid 2026-12-20 to 2027-01-19 · SHA-256 3ef56b8fb6dfbf6d"]
              [:no "Readable by Anthropic · US"] [:no "Kept 30 days, linked to your account (ZDR: enterprise only)"]
              [nil "privacy.anthropic.com · 2026-10"]])
  (def model (frame-model 30 10))
  (put model :target @{"provider" "p-w3u" "model" "m-w3u"})
  (def key ["p-w3u" "m-w3u"])
  (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private" :rows facts})
  (commands/open-privacy-dialog model)
  (frame/compose-frame model)
  (def [top band] (dialog/dialog-body-band model (dialog/current model)))
  (def total (length (dialog/picker-visible-rows (dialog/current model))))
  (defn wheel [direction]
    (frame/update model (put (msg/mouse :wheel 10 (+ 2 top) :direction direction) :count 3))
    (frame/compose-frame model))
  (for _ 0 12 (wheel :down))
  (def shown @{})
  (defn mark [] (def off ((dialog/current model) :view-offset))
    (for i off (min total (+ off band)) (put shown i true)))
  (mark)
  (def offsets @[((dialog/current model) :view-offset)])
  (for _ 0 12 (wheel :up) (mark) (array/push offsets ((dialog/current model) :view-offset)))
  (check (zero? (last offsets)) (string/format "the wheel reaches the top: %j" offsets))
  (check (all |(shown $) (range total)) (string/format "every row shows on the way up: %j of %d, offsets %j" (sort (keys shown)) total offsets))
  (put connection/connection-checks key nil)
  (press model :escape))

(deftest "sheet: /settings' search keeps the space between two words"
  (def model (frame-model 100 34))
  (frame/run-slash model "/settings")
  (type-string model "not set")
  (def d (dialog/current model))
  (check (= "not set" (d :query)) (string/format "the query as typed: %j" (d :query)))
  (def labels (map |($ :label) (sheet/list-sheet-visible d)))
  (each ch ["Telegram" "Slack" "Discord"]
    (check (find |(= ch $) labels) (string/format "%s, Not set, shows: %j" ch labels)))
  (press model :escape)
  (frame/run-slash model "/settings")
  (type-string model "turn end")
  (check (= "Turn end" ((sheet/list-sheet-chosen (dialog/current model)) :label)) "two words of a label find it")
  (press model :escape))

(deftest "sheet: a pick in a picker /settings opened comes back to Settings, on the new value"
  (def model (frame-model 120 34))
  (frame/run-slash model "/settings")
  (type-string model "transcript")
  (press model :enter)
  (check (= "Transcript view" ((dialog/current model) :title)) "Enter opens the /details picker")
  (def d (dialog/current model))
  (put d :selection (find-index |(= :developer ($ :value)) (dialog/picker-visible-rows d)))
  (press model :enter)
  (def back (dialog/current model))
  (check (and back (dialog/sheet? back) (= "Settings" (back :title))) "the pick comes back to Settings")
  (check (= "transcript" (back :query)) "its search still typed")
  (def row (sheet/list-sheet-chosen back))
  (check (= "Transcript view" (row :label)) "on the row it opened from")
  (check (= "Developer" (get-in row [:badge 0])) (string/format "saying the new value: %j" (row :badge)))
  (put model :tool-detail :standard)
  (press model :escape) (press model :escape)
  (check (nil? (dialog/current model)) "Esc still closes Settings"))

(deftest "sheet: /settings reads its rows again once the target moves under it"
  (def saved (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "before-model"})
  (defer (config/set-in! ["general" "default_model"] (or saved :remove))
    (def model (frame-model 120 34))
    (frame/run-slash model "/settings")
    (check (rows-carry? (sheet-rows model) "before-model") "the model as it was")
    (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "after-model"})
    (put model :target @{"provider" "anthropic" "model" "after-model"})
    (check (rows-carry? (sheet-rows model) "after-model") "the landed model, once the target moved")
    (press model :escape)))

(deftest "slash: /think and /themes naming the value already set say it is already set"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["low" "medium" "high"] "effort" "medium" "effort_set" true})
                             (then model @{}))))
  (commands/execute-slash-command model "/think medium")
  (check (= "Reasoning effort is already medium" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (commands/execute-slash-command model "/think high")
  (check (= "Reasoning effort: high" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  # The list's current rung, picked again.
  (def was-models models/api-call)
  (set models/api-call commands/api-call)
  (commands/execute-slash-command model "/think")
  (def d (dialog/current model))
  (put d :selection (find-index |(= "medium" ($ :value)) (dialog/picker-visible-rows d)))
  (press model :enter)
  (check (= "Reasoning effort is already medium" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (set models/api-call was-models)
  (set commands/api-call was)
  (def saved (themes/saved-theme-selection))
  (commands/execute-slash-command model "/themes komorebi")
  (check (= "Theme: Komorebi" (status-said model)) (status-said model))
  (commands/execute-slash-command model "/themes komorebi")
  (check (= "Komorebi is already the theme" (status-said model)) (status-said model))
  (themes/save-theme-selection saved)
  (themes/engage-theme))

(deftest "sheet: Esc back to /settings from a step it opened keeps the way back to /gateway"
  (def model (frame-model 80 24))
  (def real commands/open-settings)
  (varfn commands/open-settings [model &opt at]
    (settings-sheet/open-settings-sheet
      model (fn [act] (fn [model &opt _] (dialog/open-picker-dialog model "Step" [(dialog/picker-row :label "y" :value 1)] (fn [&] nil))))))
  (defer (varfn commands/open-settings [model &opt at] (real model at))
    (commands/open-gateway-dialog model)
    (press model :down) (press model :down) (press model :down)
    (press model :enter)
    (check (= "Settings" ((dialog/current model) :title)) "the channels open Settings")
    (press model :enter)
    (check (= "Step" ((dialog/current model) :title)) "a row of Settings opens its step")
    (press model :escape)
    (check (= "Settings" ((dialog/current model) :title)) "Esc comes back to Settings")
    (def frame (string/join (map text/strip-escapes (sheet-rows model)) "\n"))
    (check (string/find "esc  back" frame) "Settings still says esc back")
    (press model :escape)
    (def d (dialog/current model))
    (check (and d (= "Gateway" (d :title))) "and Esc there goes back to Gateway")))

(deftest "/help: a command run from its more page closes Help as from the list, its dialog saying esc close"
  (each [cmd title] [["settings" "Settings"] ["details" "Transcript view"]]
    (each via-more [false true]
      (def way (string "/" cmd (if via-more " from the more page" " from the list")))
      (def model (frame-model 80 24))
      (commands/open-help-dialog model)
      (type-string model cmd)
      (dialog/picker-reseat-selection (dialog/current model) (string "/" cmd))
      (when via-more (press model :right))
      (press model :enter)
      (def d (dialog/current model))
      (check (and d (= title (d :title))) (string way ": it opens: " (get d :title)))
      (def screen (string/join [;(map mouse/plain-frame-row (frame/compose-frame model)) ;(sheet-rows model)] "\n"))
      (check (and (string/find "esc  close" screen) (not (string/find "esc  back" screen)))
             (string way ": the footer says esc close: " screen))
      (press model :escape)
      (check (nil? (dialog/current model)) (string way ": Esc closes, not back to Help")))))

(deftest "slash menu at 12-17 rows: a band that would show a lone tail of the reply shows none, the header kept at the top"
  (each h [12 13 14 15 16 17]
    (def model (frame-model 80 h))
    (put model :target @{"provider" "mock" "model" "m1" "effort" "off"})
    (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1" "occurred_at" "2026-01-01T10:00:00.000Z"}})
    (each e [(ev "turn.started" {"model" "m1" "provider" "mock"})
             (ev "turn.input_committed" {"content" "say hi" "disposition" "started" "role" "user"})
             (ev "turn.assistant_message_completed"
                 {"message" {"content" "Hi! I am Nodecode, up and running. What would you like to work on?"}})
             (ev "turn.completed" {"rounds" 1})]
      (frame/update model @{:type :gateway-frame :frame {"payload" {"type" "session_stream_event" "frame" {"event" e}}}}))
    (frame/update model (msg/tick))
    (frame/compose-frame model)
    (type-string model "/")
    (frame/compose-frame model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "80x%d:\n%s" h (string/join rows "\n")))
    (check (= h (length rows)) (string "the frame keeps its height at " said))
    (check (not (find |(= "on?" (string/trim (string/replace "▐" "" $))) rows)) (string "no lone tail at " said))
    (check (string/find "say hi" (first rows)) (string "the header heads the window at " said))
    (check (string/find "mock m1" (rows (- h 2))) (string "the footer stays at the bottom at " said))))

(deftest "usage under NO_COLOR: a wrapped sentence reads whole behind the › column, no word cut to a …"
  (theme/set-color-profile! :none)
  (stub-account @{"/api/gateway/usage?range=7d"
                  (let [u (usage-answer "7d")] (put u "side_calls" @{"calls" 13 "cost_usd" 0.01}) u)})
  (each w [56 58 60 62]
    (def model (frame-model w 24))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def at (find-index |(string/find "13 calls were side work" $) frame))
    (def shown (string w ":\n" (string/join frame "\n")))
    (check at shown)
    (def words (string/join (map |(string/trim (string/replace "█" "" $)) (array/slice frame at (min (length frame) (+ at 3)))) " "))
    (check (and (not (string/find "…" words))
                (string/find "13 calls were side work (a /btw answer, a session's title, a note or a cache refresh), $0.01." words))
           shown)))

(deftest "dialog: a first click on a row after a tab switch only picks it, though the tab left had the same row clicked"
  (def model (frame-model 100 30))
  (def picked @[])
  (dialog/open-picker-dialog model "Models" [(dialog/picker-row :label "Same as main" :value :same) (dialog/picker-row :label "None" :value :none)]
                             (fn [model v] (array/push picked v) nil)
                             :tabs [@{:label "Auxiliary" :value nil} @{:label "Decider" :value nil}])
  (def d (dialog/current model))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "None" $) rows))
  (def x (string/find "None" (rows y)))
  (def click |(each kind [:click :release] (frame/update model (msg/mouse kind (+ x 2) (+ y 1) :button :left))))
  (click)
  (check (empty? picked) "one click on Auxiliary's row only picks it")
  (press model :tab)
  (frame/compose-frame model)
  (click)
  (check (and (empty? picked) (= d (dialog/current model))) (string/format "one click on Decider's row runs nothing: %j" picked))
  (click)
  (check (deep= @[:none] picked) (string/format "a second click on it runs it: %j" picked)))

(deftest "dialog: a docked list's scrollbar scrolls it: clicks and a drag there run no row"
  (def model (frame-model 100 30))
  (def picked @[])
  (dialog/open-picker-dialog model "Pick" (seq [i :range [0 60]] (dialog/picker-row :label (string "item" i) :value i))
                             (fn [model v] (array/push picked v) nil))
  (def d (dialog/current model))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def [top band] (dialog/dialog-body-band model d))
  (def bar (string/find "█" (rows top)))
  (check bar (string/format "the thumb stands at the band's top\n%s" (string/join rows "\n")))
  (def x (theme/text-display-width (string/slice (rows top) 0 bar)))
  (defn at [kind col row] (frame/update model (msg/mouse kind (inc col) (inc row) :button :left)))
  (def click |(each kind [:click :release] (at kind x $)))
  (click top) (click top)
  (check (and (empty? picked) (= d (dialog/current model))) (string/format "two clicks on the thumb run nothing: %j" picked))
  (click (+ top band -1))
  (check (= (- 60 band) (d :view-offset)) (string/format "a click at the bar's foot shows the end: %d" (d :view-offset)))
  (check (<= (d :view-offset) (d :selection)) "the selection kept in view")
  # A drag on the thumb moves it, and the release runs nothing.
  (at :click x (+ top band -1))
  (at :motion x top)
  (check (zero? (d :view-offset)) (string/format "dragged to the top: %d" (d :view-offset)))
  (at :release x top)
  (at :click x top) (at :motion x (+ top 5)) (at :release x (+ top 5))
  (check (and (empty? picked) (= d (dialog/current model))) (string/format "the drags run nothing: %j" picked))
  # A press on one row let go on another is no click on either.
  (frame/compose-frame model)
  (def lx (+ 2 (string/find "item" ((map mouse/plain-frame-row (frame/compose-frame model)) top))))
  (def sel (d :selection))
  (at :click lx (+ top 2)) (at :release lx (+ top 3))
  (at :click lx (+ top 2)) (at :release lx (+ top 3))
  (check (empty? picked) (string/format "press and release on different rows run nothing: %j" picked)))

(deftest "dialog: a picker whose highlight repaints the app moves no selection under a passing pointer; a click picks"
  (def model (frame-model 100 30))
  (def seen @[])
  (dialog/open-picker-dialog model "Themes" (seq [i :range [0 4]] (dialog/picker-row :label (string "theme" i) :value i))
                             (fn [&] nil) :hover-keeps-selection true
                             :on-highlight (fn [model row] (array/push seen (row :value))))
  (def d (dialog/current model))
  (array/clear seen)
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def y (find-index |(string/find "theme2" $) rows))
  (def x (string/find "theme2" (rows y)))
  (frame/update model (msg/mouse :motion (+ x 2) (+ y 1)))
  (check (and (zero? (d :selection)) (empty? seen)) (string/format "a passing pointer previews nothing: %j" seen))
  (each kind [:click :release] (frame/update model (msg/mouse kind (+ x 2) (+ y 1) :button :left)))
  (check (and (= 2 (d :selection)) (deep= @[2] seen)) (string/format "a click picks and previews it: %j" seen))
  (press model :escape)
  # /themes is such a picker.
  (commands/open-themes-dialog model)
  (check (get (dialog/current model) :hover-keeps-selection) "/themes keeps its selection under the pointer")
  (press model :escape))

(deftest "slash: Enter on first letters several commands share completes the name; letters one command begins run it, a blank or words after them or not"
  (def model (frame-model 100 30))
  (type-string model "/snap")
  (check (= 2 (length (composer/composer-suggestions model))) "the menu offers /snapshot and /snapshots")
  (press model :enter)
  (check (= "/snapshot" (composer-value model)) (string "completed, not run: " (composer-value model)))
  (check (= "" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  # Moved onto a row, Enter runs that row.
  (type-string model "/snap") (press model :down) (press model :enter)
  (check (= "" (composer-value model)) (composer-value model))
  (check (= "Snapshots" (get (dialog/current model) :title)) (string/format "%j" (get (dialog/current model) :title)))
  (press model :escape)
  # One command begun: it runs, with a blank after it or words.
  (each line ["/stat" "/stat "]
    (type-string model line) (press model :enter)
    (check (= "" (composer-value model)) (string line ": " (composer-value model)))
    (check (= "Status" (get (dialog/current model) :title)) (string line ": " (string/format "%j" (get (dialog/current model) :title))))
    (press model :escape))
  (type-string model "/stat x") (press model :enter)
  (check (string/has-prefix? "/status takes no argument" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (type-string model "/snap x") (press model :enter)
  (check (string/has-prefix? "/snap could be /snapshot or /snapshots: type more of it" (status-said model)) (status-said model)))

(deftest "slash: /usage 3 days is no range, not 3 then words past it; a begun range still refuses the words after it"
  (def model (frame-model 100 30))
  (each [line said] [["/usage 3 days" "No range named “3 days”: did you mean “7 days” or “30 days”? /usage takes today, 7 days (week), 30 days (month) or all"]
                     ["/usage 3 weeks" "No range named “3 weeks”: /usage takes today, 7 days (week), 30 days (month) or all"]
                     ["/usage tod x" "/usage tod takes nothing after it (not “x”)"]
                     ["/usage 30 x" "/usage 30 takes nothing after it (not “x”)"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (nil? (dialog/current model)) (string line ": opens nothing"))))

(deftest "footer: the context gauge, once shown, stays as the window widens, and never shows without its percent"
  (os/setenv "NODECODE_CONTEXT_TOKENS" "1000000")
  (def was-cwd (os/cwd))
  (each folder [["agents" "r44c" "home" "work"] ["tui" "home" "work"] ["work"]]
    (def deep (util/path-join home ;folder))
    (util/mkdirp deep)
    (os/cd deep)
    (var seen nil)
    (loop [w :range [44 100]]
      (def m (frame-model w 20))
      # A long name on the left, as a provider's word and its model's take.
      (put m :target @{"provider" "mock" "model" "mock-large-with-a-long-name" "effort" "medium"})
      (put (m :state) :session-usage @{:input 1 :output 1})
      (put (m :state) :context-usage @{:input 5000 :cached 0 :cache-write 0 :provider "mock" :model "m-gauge-order"})
      (def row (lay/plain-frame-row (footer-text m)))
      (def gauge (string/find "━" row))
      (when gauge (check (string/find "0.5%" row) (string/format "%d: the gauge says its percent: %s" w row)))
      (when seen (check gauge (string/format "%d: the gauge shown from %d stays: %s" w seen row)))
      (when (and gauge (not seen)) (set seen w)))
    (check seen (string/format "%j: the gauge shows at some width" folder)))
  (os/cd was-cwd)
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil))

(deftest "sheet: at 20 columns a long value with no room beside its label keeps the caret and its first letter"
  # Under 4 columns left beside the label, the value was written whole
  # from the right edge, over the caret and past the left one.
  (def saved (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "mock" "model" "zeta-model-with-a-long-name"})
  (defer (config/set-in! ["general" "default_model"] (or saved :remove))
    (each w [20 22]
      (def model (frame-model w 10))
      (frame/run-slash model "/settings")
      (for _ 0 2 (press model :down))
      (def rows (sheet-rows model))
      (def row (find |(string/find "zeta" $) rows))
      (check (and row (string/find "›zeta-model" row)) (string/format "%d columns: the caret, then the value from its first letter: %q" w rows))
      (check (and row (string/find "…" row)) (string/format "%d columns: the value cut: %q" w row)))))

(deftest "slash: /think and /effort say they set how hard the model reasons, in plain words"
  (def e (slash/find-builtin "effort"))
  (check (= "think" (e :name)) "effort is think's alias")
  (check (= "Set how hard the model reasons" (e :description)) (e :description))
  (check (not (string/find "provider-native" (slash/usage-text "think"))) (slash/usage-text "think")))

(deftest "usage: scrolled to the end at any height, a one-row section's heading never covers its row"
  (def week (usage-answer "7d"))
  (put week "sessions" (seq [i :range [0 9]]
                         @{"id" (string "s-" i) "title" (string "Session " i) "folder" "/home/x/src/app"
                           "ms" 900 "cost_usd" 0.1 "calls" 1}))
  (put week "folders" @[@{"folder" "/home/x/src/app" "sessions" 9 "ms" 8100 "cost_usd" 0.9}
                        @{"folder" "/home/x/src/lib" "sessions" 1 "ms" 900 "cost_usd" 0.1}])
  (stub-account @{"/api/gateway/usage?range=7d" week})
  (var reached false)
  (each h (range 14 41)
    (def model (frame-model 80 h))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (press model :end)
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (def heading (find-index |(string/has-prefix? "Models" (string/trim $)) frame))
    (when heading
      (unless (rows-carry? frame "Spend") (set reached true))
      (check (string/find "cyber-v1" (get frame (inc heading) ""))
             (string/format "at %d rows the Models heading heads its row:\n%s" h (string/join frame "\n"))))
    (press model :escape))
  (check reached "some height scrolled with the Models heading in view"))

(deftest "while a turn runs, a command line its refusal stands under offers no enter run"
  (def model (frame-model 100 30))
  (ig/ingest-submitted-prompt (model :state) "Run sleep 20 then say done")
  (put model :turn-in-flight "t1")
  (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
  (type-string model "/undo")
  (check (find |(string/find "enter  run" $) (rows)) "before Enter it offers run")
  (press model :enter)
  (check (= "A turn is running: Esc stops it, then /undo" (status-said model)) (status-said model))
  (check (= "/undo" (string/trim (editor/value (model :editor)))) (string/format "the line is kept: %q" (editor/value (model :editor))))
  (check (not (find |(string/find "enter  run" $) (rows))) (string/join (rows) "\n"))
  (press model "x")
  (check (find |(string/find "enter  run" $) (rows)) "an edit takes the refusal down: run again")
  (put model :turn-in-flight nil))

(deftest "slash menu on a 5-7 row window keeps a row in view, the row Down moves to and Enter takes"
  (each h [5 6 7]
    (each landing [true false]
      (def model (frame-model 60 h))
      (put model :landing landing)
      (type-string model "/")
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (check (rows-carry? rows "› /help") (string h " rows, landing " landing ": the menu shows\n" (string/join rows "\n")))
      (press model :down)
      (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
      (def picked (get-in (composer/selected-suggestion model) [:entry :name]))
      (check (rows-carry? rows (string "› /" picked)) (string h " rows: Down's row is the one in view\n" (string/join rows "\n")))
      (press model :escape))))

(deftest "/usage with one session in range still offers the arrows that walk its overflowing rows"
  (def one (usage-answer "7d"))
  (put one "sessions" @[((one "sessions") 0)])
  (put-in one ["totals" "sessions"] 1)
  (stub-account @{"/api/gateway/usage?range=7d" one "/api/gateway/account?fresh=1" @{:error "not signed in"}})
  (each [w h] [[80 24] [56 18]]
    (def model (frame-model w h))
    (put model :client @{})
    (frame/run-slash model "/usage 7d")
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? frame "navigate") (string w "x" h ": the key row names the arrows:\n" (string/join frame "\n")))
    (press model :escape)))

(deftest "/usage on the session already open: no Enter offered, and Enter says so and keeps the dialog"
  (stub-account)
  (def switched @[])
  (set account-meter/switch-to (fn [model sid &opt title] (array/push switched sid)))
  (def model (frame-model 100 30))
  (put model :client @{})
  (put model :session-id "s-costly")
  (frame/run-slash model "/usage 7d")
  (def d (dialog/current model))
  (def visible (dialog/picker-visible-rows d))
  (put d :selection (find-index |(= "s-costly" (get ($ :value) 1)) visible))
  (check (not (rows-carry? (frame/compose-frame model) "enter  open")) "no Enter on the session already open")
  (press model :enter)
  (check (empty? switched) "nothing opened again")
  (check (= d (dialog/current model)) "the dialog stays")
  (check (= "Already in this session" (status-said model)) (status-said model))
  # (Down, a press: the key row's notice gives the keys back.)
  (press model :down)
  (check (= "s-cheap" (get (dialog/picker-highlighted-value d) 1)) "Down to the next session")
  (check (rows-carry? (frame/compose-frame model) "enter  open") "another session's row offers Enter")
  (press model :enter)
  (check (deep= @["s-cheap"] switched) "and Enter opens it"))

(deftest "/usage on a range nothing ran in says so in one line, no table of zeros"
  (def empty-range @{"range" "7d" "from" "2026-12-15T00:00:00Z"
                     "totals" @{"calls" 0 "sessions" 0 "turns" 0 "failed_turns" 0}
                     "models" @[] "sessions" @[] "folders" @[]})
  (stub-account @{"/api/gateway/usage?range=7d" empty-range "/api/gateway/account?fresh=1" @{:error "not signed in"}})
  (def model (frame-model 80 24))
  (put model :client @{})
  (frame/run-slash model "/usage 7d")
  (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
  (def shown (string/join frame "\n"))
  (check (rows-carry? frame "Nothing ran in these 7 days.") shown)
  (check (rows-carry? frame "since Dec 15") shown)
  (each gone ["0 model calls" "Model calls" "Spend" "Failed turns"]
    (check (not (rows-carry? frame gone)) (string "no " gone ":\n" shown)))
  (check (= "Nothing has run yet." (usage/headline (merge empty-range @{"range" "all"}))) "All says it plainly too"))

(deftest "/themes and /details: the row in use offers no Enter, and Enter there says so and keeps the list"
  (themes/engage-theme :name "Tungstene" :user-document false)
  (def model (frame-model 80 24))
  (commands/open-themes-dialog model)
  (def d (dialog/current model))
  (check (= "Tungstene" (dialog/picker-highlighted-value d)) "on the theme in use")
  (check (not (rows-carry? (frame/compose-frame model) "select")) "no Enter on the theme in use")
  (press model :enter)
  (check (= d (dialog/current model)) "the list stays")
  (check (= "Tungstene is already the theme" (status-said model)) (status-said model))
  (press model :down)
  (check (rows-carry? (frame/compose-frame model) "enter  select") "another theme offers Enter")
  (press model :escape)
  (themes/engage-theme :name "Tungstene" :user-document false)
  (put model :tool-detail :standard)
  (commands/open-details-dialog model)
  (def v (dialog/current model))
  (check (not (rows-carry? (frame/compose-frame model) "select")) "no Enter on the view in use")
  (press model :enter)
  (check (= v (dialog/current model)) "the list stays")
  (check (= "Already in Standard view" (status-said model)) (status-said model))
  (check (= :standard (model :tool-detail)) "nothing changed")
  (press model :down)
  (check (rows-carry? (frame/compose-frame model) "enter  select") "Developer offers Enter")
  (press model :enter)
  (check (nil? (dialog/current model)) "a change closes it")
  (check (= :developer (model :tool-detail)) "and lands")
  (put model :tool-detail :standard))

(deftest "slash menu: at 20 to 28 columns the keys give way, so /help and /sessions show whole"
  # At 20 columns the scroll rail's blanks give way too: /sessions whole.
  (def model (frame-model 20 14))
  (type-string model "/")
  (press model :down)
  (press model :down)
  (def narrow (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (and (rows-carry? narrow "› /sessions") (rows-carry? narrow "/help") (not (rows-carry? narrow "ctrl+s"))
              (not (find |(string/find "…" $) (array/slice narrow 3 9))))
         (string "20: the names whole, before the keys:\n" (string/join narrow "\n")))
  (check (rows-carry? narrow "▐") (string "20: the rail still shows:\n" (string/join narrow "\n")))
  (each w [22 24 26 28]
    (def model (frame-model w 14))
    (type-string model "/")
    (press model :down)
    (press model :down)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def shown (string/join rows "\n"))
    (check (not (find |(string/find "…" $) rows)) (string w ": no name cut:\n" shown))
    (check (rows-carry? rows "› /sessions") (string w ": the selected row whole:\n" shown))
    (check (rows-carry? rows "/help") (string w ": /help whole:\n" shown))))

(deftest "slash: /resume and /agents with an id, then words, refuse in the alias typed though the answer comes later"
  (def model (frame-model 100 30))
  (def cwas commands/api-call)
  # The gateway answers after the command has returned, as it does off the loop.
  (def later @[])
  (set commands/api-call (fn [model method path body then & _]
                           (array/push later |(then model (if (string/has-prefix? "/api/gateway/sessions?" path) @[] @{:error "not found"})))))
  (def sid (m/session-id model))
  (each [line said] [[(string "/resume " sid " extra")
                      (string "/resume " sid " takes nothing after it (not “extra”)")]
                     [(string "/agents " sid " x")
                      (string "/agents " sid " takes nothing after it (not “x”)")]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (while (not (empty? later)) ((array/pop later)))
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  (set commands/api-call cwas))

(deftest "slash: /cells with a word that is no choice names that word, and a slip on new is told so"
  (def model (frame-model 100 30))
  (each [line said] [["/cells nope x" "No choice named “nope”: /cells takes a cell's NAME, on NAME, off NAME, new NAME, or new and what it should do; /cells alone opens the sheet"]
                     ["/cells nwe foo" "No choice named “nwe”: did you mean “new”? /cells takes a cell's NAME, on NAME, off NAME, new NAME, or new and what it should do; /cells alone opens the sheet"]]
    (editor/reset (model :editor))
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  # new in any case, or begun, starts the cell by talking.
  (each line ["/cells NEW Tidy" "/cells ne Tidy"]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (string/find "Tidy" (editor/value (model :editor))) (string line ": " (editor/value (model :editor))))))

(deftest "slash: /rename -help and /export -HELP show the usage, never a session or a file named -help"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def called @[])
  (set commands/api-call (fn [model & args] (array/push called args) [model nil]))
  (each [line usage] [["/rename -help" "Usage: /rename [NAME] · "] ["/export -HELP" "Usage: /export [PATH] · "]]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (= (string (first (string/split " " line)) " ") (editor/value (model :editor))) (string line ": the command comes back to type on"))
    (check (string/has-prefix? usage (status-said model)) (string line ": " (status-said model))))
  (check (empty? called) (string/format "nothing named or exported: %q" called))
  (check (not (os/stat (string (os/cwd) "/-help.md"))) "no -help.md written")
  (set commands/api-call was))

(deftest "slash: /sessions' usage names both ways to open one, its id or its name"
  (def model (frame-model 100 30))
  (each line ["/sessions -h" "/resume -h"]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (string/has-prefix? (string "Usage: " (first (string/split " " line)) " [ID|NAME] · ") (status-said model))
           (string line ": " (status-said model))))
  (check (string/find "its name" (or ((slash/find-command "sessions") :help-detail) "")) "the help says a name opens it too"))

(deftest "slash: /model with a slip on a provider's or a model's name asks after the nearest, as other commands do"
  (def model (frame-model 100 30))
  (def mwas models/api-call)
  (set models/api-call (fn [model method path body then]
                         (then model @{"models" @[@{"provider" "acme" "model" "rocket-5-5" "name" "Rocket 5.5"}
                                                  @{"provider" "acme" "model" "rocket-4" "name" "Rocket 4"}
                                                  @{"provider" "zeta" "model" "comet-2" "name" "Comet 2"}]})))
  (each [line said] [["/model rokcet" "No model named “rokcet”: did you mean “rocket-5-5”? /model alone lists them"]
                     ["/model rokcet-4" "No model named “rokcet-4”: did you mean “rocket-4”? /model alone lists them"]
                     ["/model acmee" "No model named “acmee”: did you mean “acme”? /model alone lists them"]
                     ["/model acmee rocket-4" "No provider named “acmee”: did you mean “acme”? /model alone lists them"]
                     ["/model rocket 9" "No model named “rocket 9”: /model alone lists them"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  (set models/api-call mwas))

(deftest "/evict on a context of one turn says only that turn is there, whatever is typed, and opens no menu"
  (def model (frame-model 100 30))
  (array/push ((model :state) :tail-rows) @{:kind :text :role "user" :turn-id "t1" :text "q"}
              @{:kind :text :role "assistant" :turn-id "t1" :text "a"})
  (def was home/api-call)
  (def posted @[])
  (set home/api-call (fn [model method path body then & _] (array/push posted body) (then model @{"evicted_turn_count" 1})))
  (def why "Only t1 is in the context, and the newest turn is never evicted")
  (each line ["/evict through" "/evict through 99" "/evict halff" "/evict through t1" "/evict half" "/evict t1"]
    (editor/reset (model :editor))
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= why (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/evict")
  (check (= why (status-said model)) (string "bare: " (status-said model)))
  (check (nil? (dialog/current model)) "no menu opens with nothing to evict")
  (check (empty? posted) (string/format "nothing is sent: %q" posted))
  (set home/api-call was))

(deftest "/changes on a session with no prompt says so in a line, as /tree does, and opens no empty dialog"
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/changes")
  (check (= "Nothing changed yet: the session has no prompt" (status-said model)) (status-said model))
  (check (nil? (dialog/current model)) "no dialog opens")
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (commands/execute-slash-command model "/changes")
  (check (= :changes (get (dialog/current model) :kind)) "with a prompt, the live dialog opens")
  (dialog/set-dialog model nil))

(deftest "usage on a 6- or 7-row window: Down never opens the panel on a wrapped sentence's tail"
  (stub-account @{"/api/gateway/account?fresh=1" @{"signed_in" false "meter" :null "free" :null "usage" :null}})
  (each h [6 7]
    (def model (frame-model 40 h))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (for _ 0 6
      (press model :down)
      (frame/compose-frame model)
      (def d (dialog/current model))
      (def rows (dialog/picker-visible-rows d))
      (def at (or (d :view-offset) 0))
      (check (not (get-in rows [at :continuation]))
             (string/format "40x%d: the panel opens on %q, the tail of %q" h (get-in rows [at :label]) (get-in rows [(dec at) :label]))))
    (press model :escape)))

(deftest "usage on a short window: Down shows every row of a wrapped sentence in turn, each press moving"
  (def answer @{"range" "7d" "from" "2026-12-01T00:00:00Z"
                "totals" @{"cost_usd" 0.02 "unpriced" 0 "calls" 4 "sessions" 1 "turns" 2 "cached_share" 0.5 "failed_turns" 0 "saved_usd" 0.03}
                "side_calls" @{"calls" 1 "cost_usd" 0.0005}
                "models" @[@{"model" "cyber-v1" "calls" 4 "cached_share" 0.5 "cost_usd" 0.02}]
                "sessions" @[@{"id" "s-x" "title" "Some session" "folder" "/home/work" "ms" 6500 "cost_usd" 0.02 "calls" 4}]
                "folders" @[@{"folder" "/home/work" "sessions" 1 "ms" 6500 "cost_usd" 0.02}]
                "wait_p50_ms" 820 "wait_p90_ms" 2400})
  (stub-account @{"/api/gateway/usage?range=7d" answer
                  "/api/gateway/account?fresh=1" @{"signed_in" false "meter" :null "free" :null "usage" :null}})
  (defn screen [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (each h [6 7 8]
    (def model (frame-model 40 h))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (var seen (screen model))
    (var before seen)
    (for _ 0 8
      (press model :down)
      (def now (screen model))
      (check (not= now before) (string/format "40x%d: a Down press left the panel as it was:\n%s" h now))
      (set seen (string seen now))
      (set before now))
    (each words ["title, a note or a cache" "refresh), <$0.001." "Reusing the prompt from" "Spend"]
      (check (string/find words seen) (string/format "40x%d: going down never showed %q" h words)))
    (press model :escape)))

(deftest "usage: the arrows stop at the panel's edges, as /status's do, rather than wrap"
  (stub-account @{"/api/gateway/usage?range=7d" (usage-answer "7d")
                  "/api/gateway/account?fresh=1" @{"signed_in" false "meter" :null "free" :null "usage" :null}})
  (defn screen [model] (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (each h [7 14]
    (def model (frame-model 40 h))
    (put model :client @{})
    (frame/run-slash model "/usage")
    (def top (screen model))
    (press model :up)
    (check (= top (screen model)) (string/format "40x%d: Up on the first row moved the panel:\n%s" h (screen model)))
    (for _ 0 40 (press model :down))
    (def end (screen model))
    (check (string/find "Folders" end) (string/format "40x%d: Down reaches the end" h))
    (press model :down)
    (check (= end (screen model)) (string/format "40x%d: Down at the end moved the panel:\n%s" h (screen model)))
    (press model :escape)))

(deftest "/privacy on a 6-row window takes the compact panel: its title, the verdict and the keys, no blank rows above"
  (each [w session] [[30 true] [40 true] [60 true]]
    (def model (frame-model w 6))
    (when session
      (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "hi" :text-rev 0})
      (put model :transcript-dirty true)
      (frame/update model (msg/window-size w 6)))
    (put model :target @{"provider" "p-6" "model" "m-6"})
    (def key ["p-6" "m-6"])
    (put connection/connection-checks key @{:level :not-private :name "Anthropic" :label "Not private"
                                            :rows [[:no "Readable by Anthropic"]]})
    (commands/open-privacy-dialog model)
    (def rows (map |(string/trim (mouse/plain-frame-row $)) (frame/compose-frame model)))
    (def where (string/format "%dx6%s" w (if session ", a session" "")))
    (def at (find-index |(string/has-prefix? "Privacy" $) rows))
    (check (and at (= "Privacy" (rows at))) (string/format "%s: the title has a row of its own:\n%s" where (string/join rows "\n")))
    (when at
      (check (string/has-prefix? "Not private" (get rows (inc at) "")) (string/format "%s: the verdict under it:\n%s" where (string/join rows "\n")))
      (check (string/find "esc" (get rows (+ at 2) "")) (string/format "%s: the keys under that:\n%s" where (string/join rows "\n"))))
    (put connection/connection-checks key nil)
    (press model :escape)))

(deftest "slash: a prefix several commands share names each by the name or alias it begins, and asks for more"
  (def model (frame-model 80 24))
  (type-string model "/re")
  (press model :escape)
  (press model :enter)
  (check (= "/re could be /rename, /redo, /resume or /rewind: type more of it; start with // to send it as text"
            (status-said model))
         (status-said model))
  (check (= "/re" (composer-value model)) "the line stays to fix"))

(deftest "slash: /answer and /execs with words say what each does alone, not that it opens something"
  (check (= "/answer takes no argument; /answer alone opens the oldest open question" (slash/no-args-guard "answer" "zzqx")))
  (check (= "/execs takes no argument; /execs alone lists this window's execs" (slash/no-args-guard "execs" "zzqx"))))

(deftest "/themes with a slip of an installed theme's name says which it likely meant"
  (def model (frame-model 100 30))
  (type-string model "/themes komorebii")
  (press model :enter)
  (check (= "No theme named “komorebii”: did you mean “Komorebi”? /themes alone lists them" (status-said model)) (status-said model))
  (check (= "/themes komorebii" (string/trim (composer-value model))) "the line stays to fix"))

(deftest "/export '': quotes round nothing are refused, no file written in this folder"
  (each args ["''" "\"\"" "'' !"]
    (def [p why] (commands/export-target args "s.md"))
    (check (nil? p) (string args ": no path: " (string/format "%j" p)))
    (check (= "/export: the quotes hold no path: type the path between them" why) (string args ": " why))))

(deftest "the footer names the model a session's pin runs it on, not a default /settings moved"
  (def before (config/get-in ["general" "default_model"]))
  (def was paint/api-call)
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "new-default" "effort" "medium"})
  # The gateway binds s-pinned to the model /models pinned; s-free has no pin.
  (def asked @[])
  (set paint/api-call
       (fn [model method path body then]
         (array/push asked path)
         (then model (if (string/has-suffix? "=s-pinned" path)
                       @{"provider" "anthropic" "model" "pinned-model" "effort" "high" "effort_set" true}
                       @{"provider" "anthropic" "model" "new-default" "effort" "medium" "effort_set" true}))))
  (def model (frame-model 120 24))
  (put model :client @{:session-id "s-pinned"})
  (frame/fold-frame model @{"payload" @{"type" "model_changed"}})
  (check (= "/api/gateway/target?session_id=s-pinned" (last asked)) "the session's own target is asked")
  (check (deep= @["anthropic" "pinned-model" "high"] (array/slice (paint/footer-identity model) 0 3))
         "the footer names the pinned model, not the new default")
  (frame/switch-session model "s-free")
  (check (= "new-default" (get (paint/footer-identity model) 1)) "a session with no pin names the default")
  # A gateway that cannot answer leaves the default's.
  (set paint/api-call (fn [model method path body then] (then model @{:error "no lane"})))
  (frame/switch-session model "s-pinned")
  (check (= "new-default" (get (paint/footer-identity model) 1)) "a failed read falls back to the default")
  (set paint/api-call was)
  (config/set-in! ["general" "default_model"] before))

(deftest "/settings Reasoning effort: Default's flash says Default and leaves the keys on the key row at 80 columns"
  (def before (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "some-model" "effort" "low"})
  (def was models/api-call)
  (set models/api-call (fn [model method path body then]
                         (if (= method "GET")
                           (then model @{"provider" "anthropic" "model" "some-model" "effort" "low" "effort_set" true
                                         "efforts" @["low" "medium" "high"]})
                           (do (config/set-in! ["general" "default_model" "effort"] nil) (then model @{})))))
  (def model (frame-model 80 24))
  (commands/open-settings model "Reasoning effort")
  (press model :enter)
  (def ladder (dialog/current model))
  (while (not= :default ((dialog/picker-highlighted-row ladder) :value)) (press model :up))
  (press model :enter)
  (def s (dialog/current model))
  (frame/compose-frame model)
  (def shown (string/join (map text/strip-escapes (((dialog/current model) :layout) 0)) "\n"))
  (check (= "Reasoning effort: Default" (get-in s [:flash 0])) (string/format "%j" (s :flash)))
  (check (peg/find '(* "enter" :s+ "change") shown) (string "Enter stays on the key row under the flash:\n" shown))
  (dialog/set-dialog model nil)
  (put model :return-to nil) (put model :return-on-pick nil)
  (set models/api-call was)
  (config/set-in! ["general" "default_model"] before))

(deftest "slash: letters that begin many commands are never unknown, and never guessed as another's slip"
  (each [typed sees] [["c" "/c begins "] ["s" "/s begins "] ["e" "/e begins "]]
    (def said (slash/unknown-text typed))
    (check (string/has-prefix? sees said) said)
    (check (string/find "commands: type more of it, or /help lists them" said) said)
    (check (not (string/find "Unknown" said)) said)
    (check (not (string/find "/gc" said)) (string "no near name that does not begin it: " said)))
  (def n (length (distinct (map |($ :name) (slash/suggestions "/s")))))
  (check (= (string "/s begins " n " commands: type more of it, or /help lists them") (slash/unknown-text "s"))
         (slash/unknown-text "s"))
  (check (= "Unknown command /stauts: did you mean /status? /help lists them" (slash/unknown-text "stauts"))
         "a slip that begins nothing still finds its near name"))

(deftest "slash: /logout and /doctor given words say what they do alone"
  (check (= "/logout takes no argument; /logout alone signs you out of nodecode.ai on this machine"
            (slash/no-args-guard "logout" "x")) (slash/no-args-guard "logout" "x"))
  (check (= "/doctor takes no argument; /doctor alone lists what this organism is missing" (slash/no-args-guard "doctor" "x"))
         (slash/no-args-guard "doctor" "x")))

(deftest "slash: /think's answer wraps on a narrow window, the effort it reports never cut"
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["low" "medium" "high"] "effort" "low" "effort_set" true})
                             (then model @{}))))
  (each [w h] [[60 24] [40 16]]
    (def model (frame-model w h))
    (put model :target @{"provider" "acme" "model" "rocket" "effort" "medium"})
    (commands/execute-slash-command model "/think default")
    (def width (+ (length composer/status-lead) (composer/status-width model)))
    (def shown (string/join (map string/trim (or (first (composer/composer-status-lines model width)) @[])) " "))
    (def own ((paint/footer-identity model) 2))
    (check own "the model's own rung is known")
    # Said as the ladder's row and /settings' flash say it (Default), whole, never cut.
    (check (and (= "Reasoning effort: Default" shown) (not (string/find "…" shown))) (string w ": " shown)))
  (set commands/api-call was))

(deftest "slash: /think -h and /effort ? name the rungs this model offers; /help's page for /think names the ladder"
  (def was commands/api-call)
  (def posted @[])
  (set commands/api-call (fn [model method path body then & _]
                           (if (= method "GET") (then model @{"efforts" ["off" "low" "high" "max"]})
                             (do (array/push posted body) (then model @{})))))
  (each [line word] [["/think -h" "/think"] ["/effort ?" "/effort"] ["/think help" "/think"]]
    (def model (frame-model 100 30))
    (commands/execute-slash-command model line)
    (def said ((composer/active-status model) :text))
    (check (string/has-prefix? (string "Usage: " word " [EFFORT] · ") said) (string line ": the usage line: " said))
    (check (string/find (string word " takes default, off, low, high or max") said) (string line ": the rungs: " said))
    (check (= (string (first (string/split " " line)) " ") (editor/value (model :editor))) (string line ": the command comes back to type on")))
  (check (empty? posted) "a help word sets nothing")
  (def detail ((slash/find-builtin "think") :help-detail))
  (check (string/find "off, minimal, low, medium, high, xhigh and max" detail) detail)
  (set commands/api-call was))

(deftest "slash menu on a 6-row window keeps the session's header on the top row, not a blank"
  (each w [20 30 60]
    (def model (frame-model w 6))
    (put model :session-id "s")
    (put model :session-title "say hi")
    (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "say hi" :text-rev 0})
    (array/push (get-in model [:state :tail-rows])
                @{:kind :text :role "assistant" :text-rev 0 :text "Hi! I'm Nodecode, a coding assistant working in your terminal."})
    (put model :transcript-dirty true)
    (frame/compose-frame model)
    (type-string model "/")
    (frame/compose-frame model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "%dx6:\n%s" w (string/join rows "\n")))
    (check (= 6 (length rows)) (string "the frame keeps its height at " said))
    (check (string/find "say hi" (first rows)) (string "the header heads the window at " said))
    (check (find |(string/find "› /help" $) rows) (string "the menu's row shows at " said))))

(deftest "/settings Reasoning effort opens the default model's ladder and lands the rung on the default alone"
  (def before (config/get-in ["general" "default_model"]))
  (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" "the-default"})
  (def was models/api-call)
  (def calls @[])
  (set models/api-call (fn [model method path body then]
                         (array/push calls [method path body])
                         (if (= method "GET")
                           (then model @{"provider" "anthropic" "model" "the-default" "effort" "medium" "effort_set" false
                                         "efforts" @["low" "medium" "high"]})
                           (then model @{}))))
  (def model (frame-model 80 24))
  # This session runs on another model than the default.
  (put model :target @{"provider" "anthropic" "model" "the-session" "effort" "medium"})
  (commands/open-settings model "Reasoning effort")
  (press model :enter)
  (def ladder (dialog/current model))
  (check (deep= ["GET" "/api/gateway/target" nil] (first calls)) (string/format "the default's ladder is read: %j" calls))
  (check (string/has-suffix? ", the default model" (or (ladder :subtitle) "")) (string/format "%j" (ladder :subtitle)))
  (while (not= "high" ((dialog/picker-highlighted-row ladder) :value)) (press model :down))
  (press model :enter)
  (def post (find |(= "POST" ($ 0)) calls))
  (check (deep= ["POST" "/api/gateway/model" {"effort" "high"}] post) (string/format "the default's rung alone: %j" post))
  (dialog/set-dialog model nil)
  (put model :return-to nil) (put model :return-on-pick nil)
  (set models/api-call was)
  (config/set-in! ["general" "default_model"] before))

(deftest "slash menu on a 6-row window keeps the header on the top row when the reply fits one row, not a blank"
  (each w [60 120]
    (def model (frame-model w 6))
    (put model :session-id "s")
    (put model :session-title "say hi")
    (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "user" :text "say hi" :text-rev 0})
    (array/push (get-in model [:state :tail-rows]) @{:kind :text :role "assistant" :text-rev 0 :text "Hi! How can I help?"})
    (put model :transcript-dirty true)
    (frame/compose-frame model)
    (type-string model "/")
    (frame/compose-frame model)
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def said (string/format "%dx6:\n%s" w (string/join rows "\n")))
    (check (= 6 (length rows)) (string "the frame keeps its height at " said))
    (check (string/find "say hi" (first rows)) (string "the header heads the window at " said))
    (check (find |(string/find "› /help" $) rows) (string "the menu's row shows at " said))))

(deftest "slash: letters an alias begins run as that alias, the name the menu matched, not the command's own name"
  (def model (frame-model 100 30))
  (type-string model "/qui x") (press model :enter)
  (check (= "/quit takes no argument; /quit alone quits" (status-said model)) (status-said model))
  (check (= "/quit x" (composer-value model)) (string "the line kept as the alias: " (composer-value model))))

(deftest "sheet: /settings on a short window spends no row on a blank under its title or a lone ▾"
  (each [w h] [[60 7] [30 7] [60 8]]
    (def model (frame-model w h))
    (frame/run-slash model "/settings")
    (def rows (map string/trimr (sheet-rows model)))
    (def said (string/format "%dx%d:\n%s" w h (string/join rows "\n")))
    (check (string/find "Settings" (first rows)) (string "the title first at " said))
    (check (not= "" (string/trim (get rows 1 ""))) (string "no blank under the title at " said))
    (check (not (some |(= "▾" (string/trim $)) rows)) (string "the ▾ beside a setting at " said))
    (check (rows-carry? rows "Default model") (string "the list reaches the Models settings at " said))))

(deftest "sheet: stacked, the detail's key row names ← beside Esc for back, and its cap still clicks as Esc"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (press model :right)
  (check (s :open) "→ opens the detail")
  (frame/compose-frame model)
  (def [painted left top] (s :layout))
  (def rows (map text/strip-escapes painted))
  (def row (find |(string/find "back" $) rows))
  (check (and row (peg/find '(* "esc/←" :s+ "back") row)) (string/join rows "\n"))
  (def y (+ top (find-index |(= row $) rows)))
  (def x (+ left (text/display-width (string/slice row 0 (string/find "esc/←" row)))))
  (check (= :escape (get (sheet/sheet-click model s x y) :code)) "a click on the cap is an Esc")
  (press model :left)
  (check (not (s :open)) "← goes back too")
  (press model :escape))

(import /nodecode/verbs)

(deftest "a choice, a theme, a session or a profile verb typed in quotes is that word, never refused as a near spelling of itself"
  (def model (frame-model 100 30))
  (check (deep= ["high" nil] (verbs/resolve-choice "\"high\"" ["low" "high"])) "straight quotes")
  (check (deep= ["today" nil] (verbs/resolve-choice "“today”" ["today" "all"])) "curly quotes")
  (check (deep= ["high" nil] (verbs/resolve-choice "'hig'" ["low" "high"])) "begun, in quotes")
  (commands/execute-slash-command model "/details \"developer\"")
  (check (= :developer (model :tool-detail)) (status-said model))
  (commands/execute-slash-command model "/details “standard”")
  (check (= :standard (model :tool-detail)) (status-said model))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/gc \"show\"")
  (check (not (string/has-prefix? "No choice" (status-said model))) (status-said model))
  (when (dialog/current model) (press model :escape))
  (def saved (themes/saved-theme-selection))
  (commands/execute-slash-command model "/themes \"komorebi\"")
  (check (string/find "Komorebi" (status-said model)) (status-said model))
  (check (not (string/has-prefix? "No theme" (status-said model))) (status-said model))
  (themes/save-theme-selection saved)
  (themes/engage-theme)
  # A session's id in quotes opens it.
  (def was commands/api-call)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (= path "/api/gateway/sessions/s-other")
                                         @{"session_id" "s-other" "cwd" "/tmp" "title" "Calc session"}
                                         @{:error "session does not exist"}))))
  (commands/execute-slash-command model "/sessions \"s-other\"")
  (check (= "s-other" (model :session-id)) (status-said model))
  (set commands/api-call was)
  # /profile's verb in quotes runs it: the roster opens.
  (commands/execute-slash-command model "/profile \"list\"")
  (check (= "Profiles" (get (dialog/current model) :title)) (status-said model))
  (when (dialog/current model) (press model :escape))
  # A refused word with a quote or a letter past ASCII inside is named as typed.
  (check (= "No verb named “li\"st”: did you mean “list”? /profile help lists them"
            (home/profile-line-refusal (string "no profile verb " (string/format "%j" "li\"st") ". Run \"/profile help\" to see the verbs."))))
  (check (= "No verb named “списк”: /profile help lists them"
            (home/profile-line-refusal (string "no profile verb " (string/format "%j" "списк") ". Run \"/profile help\" to see the verbs.")))))

(deftest "slash: a help flag after a verb's word is the command's usage, never a channel, a snapshot or a word too many"
  (check (slash/help-word? "setup -h") "after one word")
  (check (slash/help-word? "jobs --help") "the long flag too")
  (check (not (slash/help-word? "what does ls -h")) "past a verb's one word it stays words")
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def called @[])
  (set commands/api-call (fn [model method path body then & _] (array/push called path) (then model @{:error "unexpected"})))
  (each [line usage] [["/gateway setup -h" "Usage: /gateway [setup [CHANNEL]]"]
                      ["/snapshots switch -h" "Usage: /snapshots ["]
                      ["/import claude -h" "Usage: /import [AGENT|FOLDER|OWNER/REPO]"]
                      ["/context history --help" "Usage: /context [prompt|tools|history|time]"]]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    (check (string/has-prefix? usage (status-said model)) (string line ": " (status-said model))))
  (check (empty? called) (string/format "nothing read or run: %q" called))
  (set commands/api-call was))

(deftest "sheet: /settings on a 20x6 window, one row down, fills every list row: the heading at the top gives way to the next with its first item"
  (def model (frame-model 20 6))
  (frame/run-slash model "/settings")
  (sheet-rows model)
  (press model :down)
  (def rows (map string/trimr (sheet-rows model)))
  (def said (string/join rows "\n"))
  (check (= 6 (length rows)) said)
  (check (all |(not= "" (string/trim $)) (array/slice rows 1 -2)) (string "no blank list row:\n" said))
  (check (rows-carry? rows "› Tran") (string "the chosen setting in view:\n" said))
  (check (rows-carry? rows "Models") (string "the next heading with its first item:\n" said))
  (press model :up)
  (def back (map string/trimr (sheet-rows model)))
  (def at (find-index |(string/find "› Theme" $) back))
  (check (and at (string/find "General" (get back (dec at) ""))) (string "back on the section's first row, its name over it:\n" (string/join back "\n"))))

(deftest "sheet: stacked, → on a search that found nothing opens no blank detail"
  (def model (frame-model 70 20))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "alpha"} @{:label "beta"}]
                                (fn [item] @[]) [["enter" "pick"] ["esc" "close"]]))
  (frame/compose-frame model)
  (check (s :stacked) "70 columns stack the detail over the list")
  (type-string model "zzz")
  (check (nil? (sheet/list-sheet-chosen s)) "nothing matches")
  (press model :right)
  (check (not (s :open)) "→ lays no empty detail open")
  (check (= "zzz" (s :query)) "the search stays")
  (press model :escape) (press model :escape))

(deftest "/help's more page hints ← beside Esc for back, as /settings' details page does"
  (def model (frame-model 80 24))
  (commands/open-help-dialog model)
  (type-string model "rename")
  (dialog/picker-reseat-selection (dialog/current model) "/rename")
  (press model :right)
  (check (= "/rename" ((dialog/current model) :title)) ((dialog/current model) :title))
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "esc/←  back" $) rows) (string "the footer names ←: " (string/join rows "\n")))
  (press model :left)
  (check (string/has-prefix? "Shortcuts" ((dialog/current model) :title)) "← goes back to the list")
  (press model :escape))

(deftest "dialog: a keyed row's wrapped detail keeps the label's muted colour on every row"
  # (Wide enough that the keys keep their column: narrower, each stands
  # on a row of its own over its words.)
  (def model (frame-model 50 20))
  (def d (dialog/open-picker-dialog model "Doctor"
                                    @[(dialog/picker-row :key "✗ channels.slack" :tone :warning :wrap true
                                                         :label "still needed: bot token · app token · allowed_channels or allowed_users — /settings sets it")
                                      (dialog/picker-row :key "✓ gateway" :wrap true
                                                         :label "off — nothing keeps this organism running once its last shell closes")]
                                    (fn [&] nil)))
  (frame/compose-frame model)
  (def rows (dialog/picker-visible-rows d))
  (check (find |($ :continuation) rows) (string/format "the facts wrap: %j" (map |($ :label) rows)))
  (each r rows
    (def label (string/trim (r :label)))
    (def segs (dialog/dialog-entry-segs r false :room 34 :columns @[18 16 0]))
    (def tones (distinct (map |($ :tone) (filter |(and (pos? (length (string/trim ($ :text))))
                                                       (string/find (string/trim ($ :text)) label)) segs))))
    (check (deep= @[:muted] tones) (string/format "%j painted %j" label tones))))

(deftest "a misspelt choice typed in quotes is named without them in its refusal"
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/details \"devloper\"")
  (check (string/has-prefix? "No view named “devloper”: did you mean “developer”?" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/usage “tday”")
  (check (string/has-prefix? "No range named “tday”" (status-said model)) (status-said model))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/gc 'shw'")
  (check (string/has-prefix? "No choice named “shw”" (status-said model)) (status-said model))
  (check (= "/wake has no choice named “sttus”: did you mean “status”? It takes on, off or status."
            (verbs/no-choice-text "wake" "\"sttus\"" ["on" "off" "status"]))))

(deftest "slash: a ? after a choice is its usage, as a trailing -h is; after /btw's question it stays words"
  (def model (frame-model 100 30))
  (each line ["/details developer ?" "/usage today ?" "/gc show ?"]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (commands/execute-slash-command model line)
    (check (string/has-prefix? "Usage: /" (status-said model)) (string line ": " (status-said model))))
  (check (slash/help-word? "high ?") "the choice /think reads")
  (check (slash/help-word? "HIGH -h") "a trailing flag still")
  (check (not (slash/help-word? "why is it ?")) "a ? past one word stays words")
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/btw why ?")
  (check (not (string/has-prefix? "Usage: /btw" (or (status-said model) ""))) (string "/btw why ?: " (status-said model))))

(deftest "/themes with a misspelt name engages nothing and asks: did you mean"
  (def was (themes/saved-theme-selection))
  (def model (frame-model))
  (type-string model "/themes tungstene")
  (press model :enter)
  (check (string/find "Tungstene" (status-said model)) (status-said model))
  (type-string model "/themes kmorebi")
  (press model :enter)
  (check (string/has-prefix? "No theme named “kmorebi”: did you mean “Komorebi”?" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (type-string model "/themes blprnt")
  (press model :enter)
  (check (string/has-prefix? "No theme named “blprnt”: did you mean “Blueprint" (status-said model)) (status-said model))
  (history/replace-composer-text model "")
  (check (= "Tungstene" themes/engaged-name) (string "the theme stays: " themes/engaged-name))
  (themes/save-theme-selection was)
  (themes/engage-theme))

(deftest "sheet: an opened detail page on a window under ten rows spends no row on blanks it has no room for"
  (each [w h] [[30 8]]
    (def model (frame-model w h))
    (frame/run-slash model "/settings")
    # Painted first: the stacked sheet takes → once it knows it is stacked.
    (sheet-rows model)
    (press model :right)
    (def rows (map string/trimr (sheet-rows model)))
    (def said (string/format "%dx%d:\n%s" w h (string/join rows "\n")))
    (check (string/find "Theme" (first rows)) (string "the item's name first at " said))
    (check (not= "" (string/trim (get rows 1 ""))) (string "no blank under the name at " said))
    (def now (find-index |(string/find "Now:" $) rows))
    (check (and now (not= "" (string/trim (get rows (dec now) "")))) (string "no blank above what it is now at " said)))
  # Every line fits with its blanks at 60x7: they stay.
  (def model (frame-model 60 7))
  (frame/run-slash model "/settings")
  (sheet-rows model)
  (press model :right)
  (check (rows-carry? (sheet-rows model) "Now:") "60x7 shows the page whole")
  (def model (frame-model 60 12))
  (frame/run-slash model "/settings")
  (sheet-rows model)
  (press model :right)
  (check (= "" (string/trim (get (sheet-rows model) 1 "x"))) "a taller window keeps the air under the name"))

(deftest "sheet: an opened detail page shows at 10 rows every fact 9 rows show; its blanks stay only while every line fits"
  (defn facts-at [h]
    (def model (frame-model 60 h))
    (sheet/open-list-sheet model "Cells" @[{:label "channel-kit"}]
                           (fn [_] [["The shared channel framework: rooms, lanes, admission, delivery, pairing, /channels" nil]
                                    ["" nil] ["On and running" nil] ["Source: shipped" nil] ["Kind: peripheral" nil]
                                    ["Commands: /agent /channels" nil] ["Stays on: channel-slack" nil]])
                           [["esc" "close"]])
    (sheet-rows model)
    (press model :right)
    (def rows (map string/trimr (sheet-rows model)))
    [rows (count |(some (fn [fact] (string/find fact $)) ["On and" "Source:" "Kind:" "Commands:" "Stays on:"]) rows)])
  (def [nine n9] (facts-at 9))
  (def [ten n10] (facts-at 10))
  (check (>= n10 n9) (string/format "10 rows show %d facts, 9 show %d:\n%s\n--\n%s" n10 n9
                                    (string/join ten "\n") (string/join nine "\n")))
  (check (not= "" (string/trim (get ten 1 ""))) (string "no blank under the name while the lines do not fit:\n" (string/join ten "\n")))
  (def [tall _] (facts-at 14))
  (check (= "" (string/trim (get tall 1 "x"))) (string "the air under the name once every line fits:\n" (string/join tall "\n"))))

(deftest "slash: a name, an id or a path ending in ? stays words; a choice's trailing ? or help is its usage"
  (each name ["rename" "sessions" "export" "import" "btw"]
    (def e (slash/find-command name))
    (check (slash/takes-text? e) (string "/" name " takes any text"))
    (check (not (slash/help-word? "Why ?" e)) (string "/" name " Why ? stays words"))
    (check (not (slash/help-word? "my help" e)) (string "/" name " my help stays words"))
    (check (slash/help-word? "notes -h" e) (string "/" name " notes -h is still help")))
  (each name ["think" "usage" "details" "snapshots" "cells" "models" "gateway" "themes"]
    (check (not (slash/takes-text? (slash/find-command name))) (string "/" name " takes a choice")))
  (check (slash/help-word? "high help") "help after a choice is its usage, as ? is")
  (def model (frame-model 100 30))
  (each line ["/usage today help" "/details developer help"]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (commands/execute-slash-command model line)
    (check (string/has-prefix? "Usage: /" (status-said model)) (string line ": " (status-said model))))
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/rename Why ?")
  (check (not (string/has-prefix? "Usage: /rename" (status-said model))) (string "/rename Why ?: " (status-said model))))

(deftest "smart single quotes (‘…’) are quotes too: a choice, a name and a path in them are the word inside"
  (def model (frame-model 100 30))
  (check (deep= ["high" nil] (verbs/resolve-choice "‘high’" ["low" "high"])) "a choice in smart single quotes")
  (check (= "Smart Single" (util/unquoted "‘Smart Single’")) "a name keeps no quotes")
  (check (deep= ["my notes.md" nil true] (verbs/typed-path "‘my notes.md’")) "a path in them, spaces and all")
  (commands/execute-slash-command model "/details ‘developer’")
  (check (= :developer (model :tool-detail)) (status-said model))
  (commands/execute-slash-command model "/details ‘standard’")
  (check (= :standard (model :tool-detail)) (status-said model)))

(deftest "slash: /model naming a known provider with no key says it is not connected; a slip under a listed provider asks after the nearest model"
  (def model (frame-model 100 30))
  (def mwas models/api-call)
  (set models/api-call (fn [model method path body then]
                         (then model @{"models" @[@{"provider" "acme" "model" "rocket-5-5" "name" "Rocket 5.5"}
                                                  @{"provider" "acme" "model" "rocket-4" "name" "Rocket 4"}]})))
  (each [line said] [["/model openai some-model" "“openai” is not connected: /models > Connect a provider… saves its key"]
                     ["/model openai" "“openai” is not connected: /models > Connect a provider… saves its key"]
                     ["/model acme rokcet-5-5" "No model named “rokcet-5-5” under acme: did you mean “rocket-5-5”? /model alone lists them"]
                     ["/model acme nosuch" "No model named “nosuch” under acme: /model alone lists them"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (check (= said (status-said model)) (string line ": " (status-said model)))
    (check (= line (editor/value (model :editor))) (string line ": the line stays")))
  (set models/api-call mwas))

(deftest "sheet: a command typed into /settings' search, where nothing answers it, runs on Enter, and the key row says so"
  (def model (frame-model 80 24))
  (frame/run-slash model "/settings")
  (type-string model "/help")
  (def s (dialog/current model))
  (check (= "/help" (s :query)) "typed into the search first")
  (check (deep= ["enter" "run /help"] (first (sheet/sheet-keys s))) (string/format "the key row's first key: %j" (sheet/sheet-keys s)))
  (check (rows-carry? (sheet-rows model) "enter  run /help") (string/join (sheet-rows model) "\n"))
  (press model :enter)
  (def d (dialog/current model))
  (check (and d (not (dialog/sheet? d)) (string/has-prefix? "Shortcuts" (d :title)))
         (string/format "Enter ran /help: %j" (and d (d :title))))
  (dialog/set-dialog model nil)
  # No command by that name: the search stays, and Enter offers nothing.
  (frame/run-slash model "/settings")
  (type-string model "/zzz")
  (check (not (find |(and (indexed? $) (string/has-prefix? "enter" ($ 0))) (sheet/sheet-keys (dialog/current model)))) "no Enter offered")
  (press model :enter)
  (check (= "/zzz" (get (dialog/current model) :query)) "the search stays")
  (dialog/set-dialog model nil))

(deftest "/details and /help say Standard groups a turn's calls and Developer shows each one"
  (def model (frame-model 100 30))
  (commands/open-details-dialog model)
  (def rows (dialog/picker-visible-rows (dialog/current model)))
  (def std (find |(= "Standard" ($ :label)) rows))
  (def dev (find |(= "Developer" ($ :label)) rows))
  (check (string/find "grouped" (std :detail)) (string "Standard: " (std :detail)))
  (check (not (string/find "grouped" (dev :detail))) (string "Developer: " (dev :detail)))
  (def help ((slash/find-command "details") :help-detail))
  (check (string/find "Standard (default) groups" help) help)
  (check (string/find "Developer shows every call on its own" help) help))

(deftest "sheet: under NO_COLOR the chosen /settings row reads `› label' in plain weight, unlike a bold heading"
  (theme/set-color-profile! :none)
  (def model (frame-model 100 34))
  (frame/run-slash model "/settings")
  (sheet-rows model)
  (press model :down)
  (sheet-rows model)
  (def raw ((dialog/current model) :layout))
  (def rows (map text/strip-escapes (raw 0)))
  (def i (find-index |(and (string/find "Transcript view" $) (string/find "Standard" $)) rows))
  (def h (find-index |(string/find "General" $) rows))
  (check (and i (string/find "› Transcript view" (rows i))) (string/join rows "\n"))
  (check (not= (string/find "General" (rows h)) (string/find "Transcript view" (rows i)))
         (string "the chosen label stands one column past the headings:\n" (string/join rows "\n")))
  (check (string/find "\e[1m" ((raw 0) h)) (string/format "the heading is bold: %j" ((raw 0) h)))
  (check (not (string/find "\e[1m" ((raw 0) i))) (string/format "the chosen row is not: %j" ((raw 0) i))))

(deftest "sheet: a command typed into /settings' search keeps Enter's key on a narrow window, said short"
  (def model (frame-model 40 16))
  (frame/run-slash model "/settings")
  (type-string model "/help")
  (check (rows-carry? (sheet-rows model) "enter  run") (string/join (sheet-rows model) "\n"))
  (check (rows-carry? (sheet-rows model) "esc  clear search") (string/join (sheet-rows model) "\n"))
  (dialog/set-dialog model nil))

(deftest "/help: full screen stays after → more and ← back, and ends when the list closes"
  (def model (frame-model 80 24))
  (ig/ingest-submitted-prompt (model :state) "hello")
  (press model "/") (type-string model "help") (press model :enter)
  (frame/compose-frame model)
  (frame/update model (msg/key "f" :mod msg/mod-ctrl))
  (check (model :dialog-fullscreen) (string "full screen engages: " (status-said model)))
  (def help (dialog/current model))
  (put help :selection (find-index |(get $ :help) (dialog/picker-visible-rows help)))
  (press model :right)
  (check (not= help (dialog/current model)) "→ opens the command's page")
  (check (model :dialog-fullscreen) "the page keeps full screen")
  (press model :left)
  (check (= help (dialog/current model)) "← comes back to the list")
  (check (model :dialog-fullscreen) "the list is still full screen")
  (press model :right)
  (press model :escape)
  (check (= help (dialog/current model)) "esc comes back to the list")
  (check (model :dialog-fullscreen) "still full screen after esc back")
  (press model :escape)
  (check (nil? (dialog/current model)) "esc closes the list")
  (check (not (model :dialog-fullscreen)) "closing ends full screen"))

(deftest "Tab completes a channel after setup, and lists every word after a blank"
  (def model (frame-model 100 30))
  (type-string model "/gateway setup t")
  (check (rows-carry? (frame/compose-frame model) "/gateway setup telegram") "the menu offers telegram")
  (press model :tab)
  (check (= "/gateway setup telegram" (composer-value model)) (composer-value model))
  # A blank after the name: Tab lists the words, a second Tab takes the first.
  (def model (frame-model 100 30))
  (type-string model "/details ")
  (check (nil? (composer/composer-suggestions model)) "no menu before Tab")
  (press model :tab)
  (def rows (frame/compose-frame model))
  (check (and (rows-carry? rows "/details developer") (rows-carry? rows "/details standard")) "Tab lists both")
  (press model :tab)
  (check (= "/details developer" (composer-value model)) (composer-value model))
  # After setup and a blank, the channels.
  (def model (frame-model 100 30))
  (type-string model "/gateway setup ")
  (press model :tab)
  (def rows (frame/compose-frame model))
  (check (and (rows-carry? rows "/gateway setup slack") (rows-carry? rows "/gateway setup discord")) "Tab lists the channels")
  # A letter typed moves off the blank: the menu is the letter's.
  (type-string model "s")
  (check (= 1 (length (composer/composer-suggestions model))) "only slack begins with s"))

(deftest "the ghost of a command's word reads in the case Tab writes it"
  (def model (frame-model 100 30))
  (type-string model "/THEMES KO")
  (def row (find |(string/find "KO" $) (map text/strip-escapes (frame/compose-frame model))))
  (check (nil? row) (string "the typed letters repaint as Tab writes them: " row))
  (check (rows-carry? (frame/compose-frame model) "/themes Komorebi") "the line reads /themes Komorebi"))

(deftest "/cells new takes a capitalised description into its sentence lowercase, an acronym kept"
  (each [typed want] [["cells new Watch disk space" "Make a cell that watch disk space"]
                      ["cells new Tracks the price of tea" "Make a cell that tracks the price of tea"]
                      ["cells new PR reviews for me" "Make a cell that PR reviews for me"]
                      ["cells new GitHub issues digest" "Make a cell that GitHub issues digest"]]
    (def model (frame-model 100 24))
    (press model "/") (type-string model typed) (press model :enter)
    (check (= want (composer-value model)) (string typed ": " (composer-value model)))))

(deftest "settings: a channel reads Set only when the organism says it needs nothing more, and Now names what is missing"
  (def saved (config/get-in ["channels" "telegram"]))
  (def file (util/path-join home "tg.token"))
  (spit file "123:abc")
  (config/set-in! ["channels" "telegram"] @{"token_file" file})
  (config/invalidate)
  (def real settings-sheet/read-config)
  (set settings-sheet/read-config
       (fn [model] @{"sections" @[@{"key" "channels.telegram" "present" true "needs" "still needed: allowed_chats or allowed_users"}
                                  @{"key" "channels.slack" "present" true "needs" "still needed: app token"}
                                  @{"key" "channels.discord" "present" false "needs" "still needed: bot token"}
                                  @{"key" "welcome" "present" false "needs" "complete"}]}))
  (defer (do (set settings-sheet/read-config real)
           (config/set-in! ["channels" "telegram"] (or saved :remove))
           (config/invalidate))
    (def model (frame-model 120 34))
    (check (= "Set" ((settings-sheet/channel-badge "telegram") 0)) "this home's config alone names the token")
    (settings-sheet/open-settings-sheet model @{} "Telegram")
    (def s (dialog/current model))
    (defn item [label] (find |(= label ($ :label)) (s :items)))
    (check (= "Incomplete" ((get (item "Telegram") :badge) 0)) (string/format "%j" (item "Telegram")))
    (check (= "Incomplete: still needed: allowed_chats or allowed_users" (get (item "Telegram") :now)))
    (check (= "Incomplete: still needed: app token" (get (item "Slack") :now)))
    (check (= "Not set" ((get (item "Discord") :badge) 0)))
    (def screen (string/join (sheet-rows model) "\n"))
    (check (string/find "Now: Incomplete: still needed: allowed_chats" screen) screen)))

(deftest "/cells new lowercases an opening article A, and keeps the pronoun I"
  (each [typed want] [["cells new A daily summary" "Make a cell that a daily summary"]
                      ["cells new I want disk alerts" "Make a cell that I want disk alerts"]
                      ["cells new AI news digest" "Make a cell that AI news digest"]]
    (def model (frame-model 100 24))
    (press model "/") (type-string model typed) (press model :enter)
    (check (= want (composer-value model)) (string typed ": " (composer-value model)))))

(deftest "Tab offers an agent to /import, a profile or its verb to /profile, a snapshot to /snapshots switch"
  (defn offered [typed &opt tab]
    (def model (frame-model 100 30))
    (type-string model typed)
    (when tab (press model :tab))
    (map |($ :completion) (or (composer/composer-suggestions model) [])))
  (def agents (offered "/import cl"))
  (check (and (find |(= "/import claude" $) agents) (find |(= "/import cline" $) agents)) (string/format "%j" agents))
  (check (find |(= "/profile switch" $) (offered "/profile sw")) "a profile verb")
  (def bare (offered "/profile " true))
  (check (and (find |(= "/profile default" $) bare) (find |(= "/profile list" $) bare)) (string/format "%j" bare))
  (def snap (util/path-join (paths/home "snapshots") "2026-12-21-1622"))
  (os/mkdir (paths/home "snapshots"))
  (os/mkdir snap)
  (spit (util/path-join snap "organism.jimage") "")
  (def snaps (offered "/snapshots switch " true))
  (check (find |(= "/snapshots switch 2026-12-21-1622" $) snaps) (string/format "%j" snaps))
  (os/rm (util/path-join snap "organism.jimage"))
  (os/rmdir snap))

(deftest "slash: a command typed onto a line a usage answer or refusal kept runs alone, never as its words"
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def called @[])
  (set commands/api-call (fn [model method path & _] (array/push called [method path]) nil))
  (each [first-line said] [["/export -h" "Usage: /export"] ["/rename help" "Usage: /rename"] ["/themes zzz" "No theme named"]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (type-string model first-line)
    (press model :enter)
    (check (= (if (string/has-prefix? "Usage" said) (string (first (string/split " " first-line)) " ") first-line) (composer-value model))
           (string first-line ": the line is kept"))
    (check (string/has-prefix? said (status-said model)) (string first-line ": " (status-said model)))
    (type-string model "/status")
    (press model :enter)
    (check (not (string/find "/status" (status-said model))) (string first-line " then /status: " (status-said model)))
    (check (= "Status" (get (dialog/current model) :title)) (string first-line " then /status opens Status: "
                                                                  (string/format "%j" (get (dialog/current model) :title)))))
  (check (empty? (filter |(not= "GET" (first $)) called)) (string/format "nothing renamed: %q" called))
  (check (not (os/stat (string (os/cwd) "/-h"))) "no -h folder written")
  (dialog/set-dialog model nil)
  (set commands/api-call was))

(deftest "Tab after a /profile verb that takes a NAME offers the profiles that verb can take"
  (defn offered [typed]
    (def model (frame-model 100 30))
    (type-string model typed)
    # A blank asks Tab for the words; first letters open the menu as typed.
    (when (string/has-suffix? " " typed) (press model :tab))
    (map |($ :completion) (or (composer/composer-suggestions model) [])))
  (def home (paths/profile-home "work"))
  (util/mkdirp home)
  (def running (paths/profile-name))
  (each verb ["use" "switch" "delete" "export" "update"]
    (def rows (offered (string "/profile " verb " ")))
    (check (find |(= (string "/profile " verb " work") $) rows) (string verb ": " (string/format "%j" rows))))
  (def switch (offered "/profile switch "))
  (check (not (find |(= (string "/profile switch " running) $) switch)) (string "the running profile is left out: " (string/format "%j" switch)))
  (check (find |(= (string "/profile use " running) $) (offered "/profile use ")) "use takes the running one")
  (check (not (find |(= "/profile delete default" $) (offered "/profile delete "))) "delete never offers default")
  (check (empty? (offered "/profile create ")) "a new name is not offered an old one")
  (check (find |(= "/profile switch work" $) (offered "/profile switch w")) "first letters of a name complete")
  (os/rmdir home))

(deftest "a command typed by its first letters gets its words completed, as the command Enter runs"
  (defn offered [typed]
    (def model (frame-model 100 30))
    (type-string model typed)
    (when (string/has-suffix? " " typed) (press model :tab))
    (map |($ :completion) (or (composer/composer-suggestions model) [])))
  (def theme-rows (offered "/theme k"))
  (check (and (not (empty? theme-rows)) (all |(string/has-prefix? "/themes K" $) theme-rows)) (string/format "/theme k: %j" theme-rows))
  (check (deep= (offered "/themes k") theme-rows) "the same rows as /themes k")
  (def bare (offered "/theme "))
  (check (and (not (empty? bare)) (all |(string/has-prefix? "/themes " $) bare)) (string/format "/theme : %j" bare)))

(deftest "slash menu at 100: the aliases give way before they cut a description that fits at 90"
  (each w [90 100]
    (def model (frame-model w 30))
    (press model "/")
    (def seen @{})
    (for _ 0 40
      (each r (map mouse/plain-frame-row (frame/compose-frame model))
        (each name ["/btw " "/privacy "]
          (when (string/find name r) (put seen name r))))
      (press model :down))
    (check (string/find "outside its turns" (or (seen "/btw ") "")) (string w ": /btw's description whole: " (seen "/btw ")))
    (check (string/find "and how it gets there" (or (seen "/privacy ") "")) (string w ": /privacy's description whole: " (seen "/privacy ")))
    (press model :escape)))

(deftest "slash: a usage answer puts back the command and a blank, so the word typed next is its argument"
  (def model (frame-model 100 30))
  (each [line kept] [["/rename ?" "/rename "] ["/rename help" "/rename "] ["/export -h" "/export "]
                     ["/export -h extra" "/export "] ["/compact half ?" "/compact half "]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (type-string model line)
    (press model :enter)
    (check (string/has-prefix? "Usage: /" (status-said model)) (string line ": " (status-said model)))
    (check (= kept (composer-value model)) (string/format "%s: %q kept" line (composer-value model)))))

(deftest "slash: the first letters of a command typed onto a refused line run alone"
  (def model (frame-model 100 30))
  (type-string model "/themes zzz")
  (press model :enter)
  (check (= "/themes zzz" (composer-value model)) "the line is kept")
  (type-string model "/sta")
  (press model :enter)
  (check (not (string/find "zzz/sta" (status-said model))) (status-said model))
  (check (= "Status" (get (dialog/current model) :title)) (string/format "/sta opens Status: %j" (get (dialog/current model) :title)))
  (dialog/set-dialog model nil))

(deftest "slash: a command's name typed onto a refused path with no blank is the path's next folder, not that command"
  (def model (frame-model 100 30))
  (def dir (string (os/cwd) "/nowhere-r63"))
  (each line [(string "/import " dir) "/themes a/b"]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :kept-line nil)
    (type-string model line)
    (press model :enter)
    (check (= line (composer-value model)) (string line ": the line is kept: " (status-said model)))
    (type-string model "/agents")
    (press model :enter)
    (check (not= "Sessions" (get (dialog/current model) :title)) (string line "/agents opens no Sessions"))
    (check (string/find "/agents" (status-said model)) (string line "/agents is read as the path: " (status-said model))))
  # With a blank before it, it is the next command.
  (editor/reset (model :editor))
  (dialog/set-dialog model nil)
  (type-string model (string "/import " dir))
  (press model :enter)
  (type-string model " /agents")
  (press model :enter)
  (check (= "Sessions" (get (dialog/current model) :title)) "a blank before it runs /agents")
  (dialog/set-dialog model nil))

(deftest "slash: help-lead keeps the words before the help word"
  (check (= "high" (slash/help-lead "high ?")) "a verb before the help word stays")
  (check (= "" (slash/help-lead "--help me")) "words after a leading help flag go"))

(deftest "dialog: the Rename note takes the blank row over it on a short window, and cut there ends its last row with an …"
  (each [w h end] [[40 8 "first prompt's line names it"] [30 8 "…"] [30 7 "…"]]
    (def model (frame-model w h))
    (commands/rename-session model "s-slash" "old")
    (def rows (map |(string/trimr (text/strip-escapes (mouse/plain-frame-row $))) (frame/compose-frame model)))
    (def shown (string/join rows "\n"))
    (def at (find-index |(string/find "One line, cut at a" $) rows))
    (check at (string w "x" h ": its start\n" shown))
    (when at
      (def note (take-while |(and (pos? (length (string/trim $))) (not (string/find "esc" $)) (not (string/find "enter" $)))
                            (drop at rows)))
      (check (string/has-suffix? end (string/trimr (string/trimr (last note) " │▌█"))) (string w "x" h ": whole, or the cut marked\n" shown)))
    (press model :escape)))

(deftest "slash: a command's first letters with a slash and words after it (/se/import zzz) are refused, not sent"
  (def model (frame-model 100 30))
  (each line ["/se/import zzz" "/se/x"]
    (history/replace-composer-text model "")
    (check (slash/parse-slash-input line) (string line ": a slip, not a path"))
    (type-string model line)
    (press model :enter)
    (check (string/has-prefix? (string "Unknown command " (first (string/split " " line)) ": did you mean /sessions, /settings or /setup?")
                               (status-said model))
           (status-said model))
    (check (= line (composer-value model)) (string line ": the line stays to fix")))
  (history/replace-composer-text model "")
  (check (nil? (slash/parse-slash-input "/nowhere/deep/file.txt make this")) "a path under no command's letters stays a prompt")
  (when (os/stat "/etc")
    (check (nil? (slash/parse-slash-input "/etc/hosts explain this")) "a path past a real folder stays a path")))

(deftest "slash menu at 200 columns: a key sits by its row's words though a row with no key far down the list says much more"
  (def voice "How this room's answers come back: words only (off), a voice message for voice notes (on) or for every answer (tts); replies says which is set")
  (slash/set-gateway-commands [{"name" "voice" "description" voice}])
  (def model (frame-model 200 30))
  (type-string model "/")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (def row (find |(string/find "Show commands and key bindings" $) rows))
  (def said-end (and row (+ (string/find "Show commands and key bindings" row) (length "Show commands and key bindings"))))
  (def gap (and row (string/find "?" row said-end)))
  (check (and gap (< (- gap said-end) 40)) (string "the ? sits near its words, not far out:\n" row))
  (history/replace-composer-text model "")
  (type-string model "/vo")
  (def shown (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find voice shown) (string "/voice's words stay whole:\n" shown))
  (slash/set-gateway-commands []))

(deftest "slash: a path under any one-letter top folder (/c/, /d/, /f/, /a/) is a prompt; a two-letter top that begins commands is refused"
  (each line ["/c/Users/me/notes.txt summarize" "/d/Users/me/notes.txt summarize" "/f/x/y.txt hi" "/a/b" "/s/x"]
    (unless (os/stat (string "/" (string/slice line 1 2)))
      (check (nil? (slash/parse-slash-input line)) (string line ": a drive path stays a prompt"))))
  (unless (os/stat "/se")
    (def model (frame-model 100 30))
    (type-string model "/se/import zzz")
    (press model :enter)
    (check (string/find "did you mean /" (status-said model)) (string "/se/import names the commands it begins: " (status-said model)))
    (check (= "/se/import zzz" (composer-value model)) "the line stays to fix"))
  (unless (os/stat "/ex")
    (check (slash/parse-slash-input "/ex/x") "/ex/x is a slip, refused")))

(deftest "/evict and /compact on a one-turn context at 60 columns say why nothing goes whole, on two rows, not cut"
  (each command ["/evict" "/compact"]
    (def model (frame-model 60 24))
    (array/push ((model :state) :tail-rows) @{:kind :text :role "user" :turn-id "t1" :text "q"}
                @{:kind :text :role "assistant" :turn-id "t1" :text "a"})
    (commands/execute-slash-command model command)
    (def shown (string/join (map |(string/trimr (mouse/plain-frame-row $)) (frame/compose-frame model)) "\n"))
    (check (string/find "Only t1 is in the context, and the newest" shown) (string command ": its start\n" shown))
    (check (string/find "never evicted" shown) (string command ": its point, not cut\n" shown))
    (check (nil? (dialog/current model)) (string command ": no menu opens"))))

(deftest "slash: /snapshot and /backup given words say what they do alone, naming what they make"
  (check (= "/snapshot takes no argument; /snapshot alone takes a snapshot of this organism" (slash/no-args-guard "snapshot" "zzz"))
         (slash/no-args-guard "snapshot" "zzz"))
  (check (= "/backup takes no argument; /backup alone backs this home up" (slash/no-args-guard "backup" "zzz"))
         (slash/no-args-guard "backup" "zzz")))

(deftest "/login with words says that /login alone starts a sign-in, not that it opens something"
  (check (= "/login takes no argument; /login alone starts a sign-in to nodecode.ai" (slash/no-args-guard "login" "x"))
         (slash/no-args-guard "login" "x")))

(deftest "slash: a command typed after a blank opens the menu Enter runs it by"
  (def model (frame-model 100 24))
  (type-string model " /sta")
  (check (= " /sta" (composer-value model)) (composer-value model))
  (check (rows-carry? (frame/compose-frame model) "/status") "the menu offers /status")
  (check (= "status" (get-in (composer/selected-suggestion model) [:entry :name])) "its row is the highlighted one")
  (check (= "tus" (composer/composer-ghost-remainder model)) "the ghost finishes the name")
  (press model :tab)
  (check (= "/status" (composer-value model)) (string "Tab writes the name: " (composer-value model)))
  (def model (frame-model 100 24))
  (type-string model " /status")
  (press model :enter)
  (check (string/has-prefix? "Status" (or (get (dialog/current model) :title) "")) "Enter runs it"))

(deftest "/help names ctrl+f as a dialog's footer does: full screen, then restore"
  (def model (m/make-model :session-id "s-help-full"))
  (def r (find |(= "Ctrl+F" ($ :label)) (commands/help-dialog-rows model)))
  (def said (string/ascii-lower (get r :detail "")))
  (each word ["full screen" "restore"]
    (check (string/find word said) (string word ": " said))))

(deftest "slash: a help flag at the end is the usage after any number of words, the words before it put back"
  (slash/set-gateway-commands [@{"name" "cron" "description" "Scheduled jobs" "args" "[jobs|show ID|run ID]"}
                               @{"name" "goal" "description" "Keep working"}])
  (def model (frame-model 100 30))
  (def was commands/api-call)
  (def called @[])
  (set commands/api-call (fn [model method path body then & _] (array/push called path) (then model @{"efforts" ["low" "high"]})))
  (each [line usage kept] [["/usage 7 days -h" "Usage: /usage [" "/usage 7 days "]
                           ["/usage 7 days ?" "Usage: /usage [" "/usage 7 days "]
                           ["/evict three quarters help" "Usage: /evict [" "/evict three quarters "]
                           ["/gateway setup telegram -h" "Usage: /gateway [setup [CHANNEL]]" "/gateway setup telegram "]
                           ["/Gateway SETUP Telegram -H" "Usage: /gateway [setup [CHANNEL]]" "/Gateway SETUP Telegram "]
                           ["/cron show x -h" "Usage: /cron [jobs|show ID|run ID]" "/cron show x "]
                           ["/snapshots delete foo --help" "Usage: /snapshots [" "/snapshots delete foo "]
                           ["/snapshots rename help new -h" "Usage: /snapshots [" "/snapshots rename help new "]
                           ["/think high now -h" "Usage: /think [EFFORT]" "/think high now "]]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (commands/execute-slash-command model line)
    (check (string/has-prefix? usage (status-said model)) (string line ": " (status-said model)))
    (check (= (string/ascii-lower kept) (string/ascii-lower (editor/value (model :editor)))) (string line " puts back: " (editor/value (model :editor))))
    (check (nil? (dialog/current model)) (string line ": nothing opens")))
  (check (all |(string/has-prefix? "/api/gateway/target" $) called) (string/format "nothing run: %q" called))
  (each line ["rename my -h name" "rename my name -h" "btw what is -h" "btw what does ls -h" "goal list what ls takes with -h" "snapshots rename foo help"]
    (def [name args] (slash/parse-slash-input (string "/" line)))
    (check (not (slash/help-word? args (slash/find-command name))) (string "/" line " keeps its words")))
  (slash/set-gateway-commands [])
  (set commands/api-call was))

(deftest "a word that takes more ghosts what it takes, until the first of it is typed"
  (def model (frame-model 100 36))
  (each [line ghost] [["/snapshots restore " "NAME"] ["/snapshots switch " "NAME"] ["/snapshots rename " "NAME NEW"]
                      ["/SNAPSHOTS Rename " "NAME NEW"] ["/snapshots fresh " nil] ["/snapshots restore x " nil] ["/snapshots restore" nil]
                      ["/evict through " "TURN"] ["/gateway setup " "[CHANNEL]"] ["/cells new " "NAME|WHAT IT DOES"]
                      ["/profile use " "NAME"] ["/btw through " nil] ["/snapshots " "[switch NAME|fresh|restore NAME|delete NAME|rename NAME NEW]"]]
    (editor/reset (model :editor))
    (type-string model line)
    (check (= ghost (composer/composer-ghost-remainder model))
           (string/format "%j ghosts %j, not %j" line ghost (composer/composer-ghost-remainder model))))
  (editor/reset (model :editor))
  (type-string model "/snapshots r")
  (press model :tab)
  (check (= "/snapshots restore " (composer-value model)))
  (check (some |(string/find "/snapshots restore NAME" (text/strip-escapes $)) (frame/compose-frame model)) "Tab's word is followed by its NAME")
  # A cell's command, by the words its gateway lists.
  (slash/set-gateway-commands [{"name" "cron" "description" "Jobs" "args" "[jobs|show ID]"}])
  (editor/reset (model :editor))
  (type-string model "/cron show ")
  (check (= "ID" (composer/composer-ghost-remainder model)) "/cron show ID")
  (slash/set-gateway-commands []))

(deftest "/help with its words in quotes searches the words"
  (def model (frame-model 100 36))
  (each [line search] [["/help \"undo\"" "undo"] ["/help undo" "undo"] ["/help \"\"" ""] ["/help" ""] ["/help -h" ""]]
    (commands/execute-slash-command model line)
    (check (= search ((dialog/current model) :search)) (string/format "%s searches %j" line search))
    (check (not (empty? (dialog/picker-visible-rows (dialog/current model)))) (string line " finds"))
    (dialog/set-dialog model nil)))

(deftest "/themes takes a word a theme's name holds, never letters inside one"
  (def was themes/engaged-name)
  (def model (frame-model 100 24))
  (defn said [line]
    (editor/reset (model :editor))
    (commands/execute-slash-command model line)
    ((composer/active-status model) :text))
  (check (string/has-prefix? "Theme: Komorebi" (said "/themes komorebi")))
  (each word ["a" "i a" "aylight"]
    (def answer (said (string "/themes " word)))
    (check (string/has-prefix? (string "No theme named “" word "”") answer) answer)
    (check (= (string "/themes " word) (composer-value model)) "the line stays to fix")
    (check (= "Komorebi" themes/engaged-name) "the theme stays"))
  (check (string/find "Blueprint Daylight" (said "/themes daylight")) "a whole word of one")
  (check (string/find "Blueprint Daylight" (said "/themes blue day")) "the starts of its words")
  (themes/engage-theme :name was :user-document false))

(deftest "dialog: a click on a docked footer's two-key hint, its cap or its word, is its first key"
  (def model (frame-model 80 24))
  (defn click [text]
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def y (last (seq [[i r] :pairs rows :when (string/find text r)] i)))
    (check y (string/format "%s shows:\n%s" text (string/join rows "\n")))
    (def x (text/display-width (string/slice (rows y) 0 (string/find text (rows y)))))
    (each kind [:click :release] (frame/update model (msg/mouse kind (inc x) (inc y) :button :left))))
  (each at ["esc/←" "back"]
    (commands/open-help-dialog model)
    (def help (dialog/current model))
    (type-string model "/help")
    (press model :right)
    (check (not= help (dialog/current model)) "→ opens the command's page")
    (click at)
    (check (= help (dialog/current model)) (string "a click on " at " goes back to the list"))
    (dialog/set-dialog model nil))
  (each at ["enter/→" "read"]
    (commands/open-help-dialog model)
    (def help (dialog/current model))
    (type-string model "ctrl+")
    (click at)
    (check (not= help (dialog/current model)) (string "a click on " at " opens the key's page"))
    (dialog/set-dialog model nil)))

(deftest "/settings search finds a section's settings by its heading, after the rows its words name, and by the words people type"
  (def model (frame-model 80 24))
  (frame/run-slash model "/settings")
  (def s (dialog/current model))
  (defn found [q] (put s :query q) (map |($ :label) (sheet/list-sheet-visible s)))
  (check (deep= @["Telegram" "Slack" "Discord"] (found "channel")) (string/format "%j" (found "channel")))
  (check (deep= @["Theme" "Transcript view"] (found "general")) (string/format "%j" (found "general")))
  (check (index-of "Sign in" (found "account")) (string/format "%j" (found "account")))
  (check (deep= @["Default model" "Reasoning effort" "Providers"] (found "model")) (string/format "%j" (found "model")))
  (check (deep= @["Slack"] (found "channels slack")) "a heading's word beside the row's own")
  (each [q label] [["login" "Sign in"] ["think" "Reasoning effort"] ["api key" "Providers"] ["bot" "Telegram"]]
    (check (= label (first (found q))) (string/format "%s: %j" q (found q))))
  (check (empty? (found "zzz")) "what nothing names still finds nothing")
  (dialog/set-dialog model nil))

(deftest "sheet: a search ranks a row found by its own words over one found only by its heading"
  (def model (frame-model 80 24))
  (def s (sheet/open-list-sheet model "Things" @[@{:label "Tools" :heading true} @{:label "alpha"}
                                                 @{:label "Other" :heading true} @{:label "beta" :search "sharp tools"}]
                                (fn [_] @[]) [["esc" "close"]]))
  (put s :query "tools")
  (check (deep= @["beta" "alpha"] (map |($ :label) (sheet/list-sheet-visible s)))
         (string/format "%j" (map |($ :label) (sheet/list-sheet-visible s))))
  (dialog/set-dialog model nil))

(deftest "an effort set while the session runs another model than the default's is said to be this session's alone"
  (def commands-was commands/api-call)
  (def models-was models/api-call)
  (var runs "own")
  (def fake (fn [model method path body then & _]
              (then model @{"provider" "acme" "model" runs "default" @{"provider" "acme" "model" "shared"}
                            "efforts" @["low" "medium" "high"] "effort" "low" "effort_set" true})))
  (set commands/api-call fake)
  (set models/api-call fake)
  (defer (do (set commands/api-call commands-was) (set models/api-call models-was))
    (def model (frame-model 100 30))
    (defn said [] ((composer/active-status model) :text))
    (each [m scope] [["own" ", for this session"] ["shared" ""]]
      (set runs m)
      (commands/execute-slash-command model "/think high")
      (check (= (string "Reasoning effort: high" scope) (said)) (string "/think on " m ": " (said)))
      (commands/open-effort-dialog model)
      (def d (dialog/current model))
      (put d :selection (find-index |(= "medium" ($ :value)) (dialog/picker-visible-rows d)))
      (press model :enter)
      (check (= (string "Reasoning effort: medium" scope) (said)) (string "the ladder on " m ": " (said)))
      (models/cycle-effort model)
      (check (= (string "Reasoning effort: medium" scope " · shift+tab for the next") (said)) (string "Shift+Tab on " m ": " (said))))
    (def help ((slash/find-builtin "think") :help-detail))
    (check (string/find "in new sessions too while this one runs the default model" help) help)))

(deftest "slash: a quote never closed is refused by every command that takes a word, the line kept; a question keeps its quotes"
  (each [line what] [["/help \"undo" "word"] ["/themes \"Blueprint Day" "word"] ["/sessions \"fin" "name"]
                     ["/usage \"7" "word"] ["/context \"zz" "word"] ["/details \"dev" "word"] ["/think \"low" "word"]
                     ["/effort \"low" "word"] ["/evict \"half" "word"] ["/gateway \"x" "word"] ["/gc \"sh" "word"]
                     ["/export \"a b" "path"] ["/rename “my name" "name"]]
    (def model (frame-model 100 30))
    (commands/execute-slash-command model line)
    (def [name quoted] (string/split " " line 0 2))
    (def word (string/slice quoted (if (string/has-prefix? "“" quoted) 3 1)))
    (check (= (string name ": the quote before “" word "” is never closed: close it after the " what) (get-in model [:composer-status :text]))
           (string/format "%s: %q" line (get-in model [:composer-status :text])))
    (check (= line (editor/value (model :editor))) (string line " stays on the line"))
    (check (nil? (dialog/current model)) (string line " opens nothing")))
  (check (nil? (slash/quote-refusal (slash/find-builtin "btw") "btw" "\"why\" is it")) "a closed one is fine")
  (check (nil? (slash/quote-refusal (slash/find-builtin "btw") "btw" "\"why is it")) "a question is any text")
  (check (nil? (slash/quote-refusal (slash/find-builtin "cells") "cells" "new say \"hi")) "so is what a new cell does")
  (check (nil? (slash/quote-refusal (slash/find-builtin "help") "help" "it's")) "a quote inside a word is part of it"))

(deftest "slash: /models reads a quoted name as the name, and refuses a quote never closed"
  (def model (frame-model 100 30))
  (def mwas models/api-call)
  (set models/api-call (fn [model method path body then]
                         (then model @{"models" @[@{"provider" "acme" "model" "rocket-5-5" "name" "Rocket 5.5"}
                                                  @{"provider" "acme" "model" "rocket-4" "name" "Rocket 4"}
                                                  @{"provider" "zeta" "model" "comet-2" "name" "Comet 2"}]})))
  (defn said [line]
    (editor/reset (model :editor))
    (dialog/set-dialog model nil)
    (put model :composer-status nil)
    (commands/execute-slash-command model line)
    (status-said model))
  (def plain (said "/models rocket-4"))
  (check (not (string/has-prefix? "No " plain)) plain)
  (each line ["/models \"rocket-4\"" "/models \"acme/rocket-4\"" "/models 'acme' “rocket-4”" "/models \"Rocket 4\""]
    (check (= plain (said line)) (string line ": " (status-said model))))
  (check (= "No model named “comet 9”: /models alone lists them" (said "/models \"comet 9\"")) (status-said model))
  (check (= "/models \"comet 9\"" (editor/value (model :editor))) "the line stays as typed")
  (check (= "/models: the quote before “rocket-4” is never closed: close it after the word" (said "/models \"rocket-4"))
         (status-said model))
  (editor/reset (model :editor))
  (set models/api-call mwas))

(deftest "/changes with nothing changed offers no search, and offers it once a call changes a file"
  (def model (frame-model 120 36))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (commands/execute-slash-command model "/changes")
  (def d (dialog/current model))
  (defn screen [] (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n"))
  (check (string/find "No call has changed a file yet." (screen)) (screen))
  (check (string/find "esc  close" (screen)) (screen))
  (check (not (string/find "search" (screen))) (string "no search field or key: " (screen)))
  (type-string model "abc")
  (check (= "Changes (0)" (dialog/shown-title d)) (dialog/shown-title d))
  # A call that changes a file while it is open: the search is there.
  (defn ev [type payload] {"type" type "payload" payload "metadata" {"turn_id" "t1"}})
  (ig/apply-event (model :state) (ev "turn.tool_call_started" {"call-id" "c1" "tool-name" "eval" "arguments" "{}"}))
  (ig/apply-event (model :state) (ev "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "ok"
                                                         "metadata" {"workspace_diff" {"files" [{"path" "a.txt" "added" 1 "removed" 0}]}}}))
  (put model :transcript-dirty true)
  (frame/update model (msg/tick))
  (check (= d (dialog/current model)) "the same picker")
  (check (string/find "Type to search files…" (screen)) (screen))
  (type-string model "a")
  (check (= "a" (d :search)) "and takes what is typed")
  (press model :escape)
  (press model :escape)
  # With nothing changed, one Esc closes it.
  (def model (frame-model 120 36))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (commands/execute-slash-command model "/changes")
  (type-string model "abc")
  (press model :escape)
  (check (nil? (dialog/current model)) "one Esc closes"))

(deftest "ctrl+s over an open dialog does what a click on the footer's ctrl+s sessions does: the dialog goes as Esc takes it, and the sessions picker opens"
  (def was commands/api-call)
  (def was-handler (frame/chord-handlers :sessions-dialog))
  (put frame/chord-handlers :sessions-dialog commands/open-sessions-dialog)
  (set commands/api-call (fn [model method path body then & _]
                           (then model (if (string/has-prefix? "/api/gateway/sessions" path)
                                         @[@{"id" "s-1" "title" "one" "message_count" 2}] @{}))))
  (defer (do (set commands/api-call was) (put frame/chord-handlers :sessions-dialog was-handler))
    (each line ["/status" "/models" "/help" "/themes"]
      (defn leave-by [act]
        (def model (frame-model 120 36))
        (frame/run-slash model line)
        (def open (dialog/current model))
        (check open (string line " opens"))
        (var left 0)
        (def on-cancel (open :on-cancel))
        (put open :on-cancel (fn [model] (++ left) (when on-cancel (on-cancel model))))
        # A step's parent would seat again on Esc: neither way goes there.
        (dialog/come-back-to model (dialog/picker-dialog :title "Parent"))
        (footer-text model)
        (check (rows-carry? (frame/compose-frame model) "ctrl+s sessions") (string line ": the footer offers it"))
        (act model)
        (check (= 1 left) (string line ": left as Esc leaves it, once: " left))
        (check (nil? (model :return-to)) (string line ": nothing to come back to"))
        (check (= :sessions (get (dialog/current model) :kind)) (string/format "%s: %q" line (get (dialog/current model) :title)))
        (map mouse/plain-frame-row (frame/compose-frame model)))
      (def keyed (leave-by (fn [model] (frame/update model (msg/key "s" :mod msg/mod-ctrl)))))
      (def clicked (leave-by (fn [model]
                               (def [from] (find |(deep= [:command "sessions"] ($ 2)) (model :footer-links)))
                               (frame/update model (msg/mouse :click (+ 2 from) (+ 1 (model :footer-y)) :button :left)))))
      (check (deep= keyed clicked) (string line ": the same screen\n" (string/join keyed "\n") "\n" (string/join clicked "\n"))))
    # The chord that opened the picker still takes it away.
    (def model (frame-model 120 36))
    (frame/update model (msg/key "s" :mod msg/mod-ctrl))
    (frame/update model (msg/key "s" :mod msg/mod-ctrl))
    (check (nil? (dialog/current model)) "a second ctrl+s closes the picker")))

(deftest "a command whose cell is off names the cell and where to turn it on, the line kept"
  (def model (frame-model 100 30))
  (slash/set-gateway-commands [])
  (defn said [line]
    (editor/reset (model :editor))
    (type-string model line)
    (press model :enter)
    (check (= line (composer-value model)) (string line " stays on the line: " (composer-value model)))
    (status-said model))
  (each [line cell] [["/cron" "cron"] ["/wake on" "cron"] ["/goal finish it" "goal"] ["/mcp" "mcp"] ["/security" "cyber-security"]]
    (def name (first (string/split " " line)))
    (check (= (string name " belongs to the " cell " cell, which is off: turn it on in /cells") (said line)) (status-said model)))
  (check (= "Unknown command /cronn: /help lists them; start with // to send it as text" (said "/cronn")) (status-said model))
  # A cell of this home: one held off by the config, then one that is on
  # and answers nothing (it failed to start).
  (def dir (util/path-join (paths/cells-dir) "weather"))
  (util/mkdirp dir)
  (spit (util/path-join dir "cell.jdn") `{:name "weather"}`)
  (spit (util/path-join dir "cell.janet") `(define-cell weather :command ["forecast" (fn [args sid] "sun") "Tomorrow"])`)
  (config/set-in! ["cells" "weather" "enabled"] false)
  (check (= "/forecast belongs to the weather cell, which is off: turn it on in /cells" (said "/forecast")) (status-said model))
  (config/set-in! ["cells" "weather" "enabled"] true)
  (check (= "/forecast belongs to the weather cell, which is not running: /cells says why" (said "/forecast")) (status-said model))
  (util/rm-rf dir)
  (editor/reset (model :editor)))

(deftest "slash: quotes round nothing are refused as holding no word, the line kept, never named as a word nobody has"
  (each line ["/think \"\"" "/effort ''" "/context \"\"" "/usage \"  \"" "/details \"\"" "/gc \"\"" "/gateway \"\"" "/evict \"\"" "/themes \"\""
              "/themes ' '" "/cells \"\"" "/snapshots \"\"" "/snapshots switch \"\"" "/snapshots rename a “”" "/profile \"\"" "/models \"\""]
    (def model (frame-model 100 30))
    (commands/execute-slash-command model line)
    (check (= (string (first (string/split " " line)) ": the quotes hold no word: type the word between them") (status-said model))
           (string line ": " (status-said model)))
    (check (= line (string/trim (composer-value model))) (string line " stays on the line: " (composer-value model)))
    (check (nil? (dialog/current model)) (string line " opens nothing")))
  # Quotes round nothing are a search for nothing and no name to keep.
  (each line ["/help \"\"" "/cells new \"\""]
    (def model (frame-model 100 30))
    (commands/execute-slash-command model line)
    (check (empty? (status-said model)) (string line ": " (status-said model)))
    (if (= line "/help \"\"") (check (dialog/current model) "the whole list")
      (check (= "Make a cell that " (composer-value model)) (composer-value model)))))

(deftest "slash: /themes \"\" leaves the theme chosen before saved"
  (def saved (themes/saved-theme-selection))
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/themes komorebi")
  (commands/execute-slash-command model "/themes \"\"")
  (check (= "Komorebi" (themes/saved-theme-selection)) (string/format "%q" (themes/saved-theme-selection)))
  (themes/save-theme-selection saved)
  (themes/engage-theme))

(deftest "/help NAME of a command whose cell is off says whose it is and where to turn it on"
  (def was slash/gateway-commands)
  (slash/set-gateway-commands [])
  (each args ["goal" "/goal" "GOAL"]
    (def model (frame-model 100 30))
    (commands/execute-slash-command model (string "/help " args))
    (def d (dialog/current model))
    (def r (first (dialog/picker-visible-rows d)))
    (check (= ["/goal" "belongs to the goal cell, which is off: turn it on in /cells"] [(get r :label) (get r :detail)]) (string/format "%s: %q" args r))
    (defn rows [] (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? (rows) "belongs to the goal cell, which is off: turn it on in /cells") (string/join (rows) "\n"))
    (check (not (rows-carry? (rows) "Nothing matches")) (string/join (rows) "\n"))
    # Enter reads it whole, and Esc goes back to the list.
    (press model :enter)
    (check (rows-carry? (rows) "/goal belongs to the goal cell") (string/join (rows) "\n"))
    (press model :escape)
    (check (= d (dialog/current model)) "back on the list"))
  # Rows the word finds beside it stay under it.
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/help cron")
  (def shown (map |($ :label) (dialog/picker-visible-rows (dialog/current model))))
  (check (and (= "/cron" (first shown)) (index-of "/import" shown)) (string/format "%q" shown))
  # One that runs is a command of the list, once.
  (slash/set-gateway-commands [@{"name" "goal" "description" "Keep working"}])
  (def model (frame-model 100 30))
  (commands/execute-slash-command model "/help goal")
  (def shown (filter |(= "/goal" ($ :label)) (dialog/picker-visible-rows (dialog/current model))))
  (check (deep= @["Keep working"] (map |($ :detail) shown)) (string/format "%q" shown))
  (commands/execute-slash-command model "/help zzz")
  (check (empty? (dialog/picker-visible-rows (dialog/current model))) "a word nobody has finds nothing")
  (set slash/gateway-commands was))

(deftest "/usage: PgDn starts the next page at the sentence the page cut, so every row of it is read"
  (def answer (merge (usage-answer "30d")
                     @{"side_calls" @{"calls" 12 "cost_usd" 0.01} "totals" (merge ((usage-answer "30d") "totals") {"cached_saved_usd" 0.26})}))
  (each [w h] [[56 18] [40 16] [40 10] [36 12] [34 14] [30 10]]
    (stub-account @{"/api/gateway/usage?range=30d" answer})
    (def model (frame-model w h))
    (put model :client @{})
    (frame/run-slash model "/usage 30d")
    (def d (dialog/current model))
    (defn frame-rows [] (map |(string/trim (mouse/plain-frame-row $) " █›") (frame/compose-frame model)))
    (def seen @[])
    (var last-off -1)
    (var steps 0)
    (forever
      (array/push seen (frame-rows))
      (when (or (= last-off (d :view-offset)) (> (++ steps) 40)) (break))
      (set last-off (d :view-offset))
      (press model :page-down))
    (check (= last-off (d :view-offset)) (string w "x" h ": PgDn comes to the list's end"))
    (def rows (dialog/picker-visible-rows d))
    (check (= (dialog/picker-highlighted-row d) (last (filter |(not (or ($ :heading) ($ :continuation))) rows)))
           (string w "x" h ": and seats the highlight on its last row"))
    (def at (find-index |(string/has-prefix? "12 calls" ($ :label)) rows))
    (def sentence (map |($ :label) [(rows at) ;(take-while |($ :continuation) (array/slice rows (inc at)))]))
    (check (string/has-suffix? "$0.01." (last sentence)) (string/format "%j" sentence))
    (each words sentence
      (check (find |(index-of words $) seen)
             (string/format "%dx%d: %j is on a page:\n%s" w h words (string/join (map |(string/join $ "\n") seen) "\n====\n"))))
    (when (<= (length sentence) (d :view-height))
      (check (find |(string/find (string/join sentence " ") (string/join $ " ")) seen)
             (string w "x" h ": the sentence is whole on one page")))
    (press model :escape)))

(deftest "a cell reads its command's words by one rule: a choice in any case, in quotes or begun, and words after one that takes none refused"
  (def choices ["status" "on" "show ID" "mode fast" "mode slow"])
  (defn read [args &keys o] (get (protect (verbs/read-choice "x" args choices ;(kvs o))) 1))
  (each [args want] [["" [nil []]] [nil [nil []]] ["ST" ["status" []]] ["“show” 7" ["show" ["7"]]] ["show" ["show" []]]
                     ["mode fast" ["mode" ["fast"]]] [["show" "a b"] ["show" ["a b"]]]]
    (check (deep= want (read args)) (string/format "%j: %j" args (read args))))
  (check (deep= ["list" []] (read "list" :also ["list"])) "a choice answered and not listed")
  (each [args why] [["zz" "/x has no choice named “zz”: it takes status, on, show ID, mode fast or mode slow."]
                    ["s" "/x has no choice named “s”: did you mean “status” or “show”? It takes status, on, show ID, mode fast or mode slow."]
                    ["on now" "/x on takes nothing after it (not “now”)"]
                    ["\"on" "the quote before “on” is never closed: close it after the word"]
                    ["\"\"" "the quotes hold no word: type the word between them"]]
    (check (= why (read args)) (string/format "%j: %j" args (read args))))
  (def e {:args (verbs/choices-usage choices)})
  (check (= "[status|on|show ID|mode fast|mode slow]" (e :args)))
  (check (deep= @["status" "on" "show" "mode fast" "mode slow"] (map first (slash/arg-choices e))) "and the menu reads its usage")
  (check (deep= @["show" "check" "refresh"] (map first (slash/arg-choices {:args "[show ID|check [FOLDER] [HOST]|refresh]"})))))

(deftest "/usage on a narrow window names Enter on a session's row, the one row it opens"
  (stub-account)
  (each [w h] [[40 16] [44 16] [56 18] [100 30]]
    (def model (frame-model w h))
    (put model :client @{})
    (frame/run-slash model "/usage 7d")
    (def d (dialog/current model))
    # Drawn once: a sentence over the rows wraps at this width, moving them.
    (frame/compose-frame model)
    (put d :selection (find-index |(= "s-costly" (get ($ :value) 1)) (dialog/picker-visible-rows d)))
    (def frame (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? frame "enter  open") (string w "x" h ":\n" (string/join frame "\n")))
    (check (rows-carry? frame "esc  close") (string w "x" h ": and the way out"))
    (press model :escape)))

(deftest "slash: /cells on NAME and off NAME turn a cell from the line, and /cells NAME opens the sheet on it"
  (def was commands/api-call)
  (def was-sheet cells-sheet/api-call)
  (def posts @[])
  (def rows @[@{"name" "board" "on" true "started" true "source" "shipped" "description" "Boards"}
              @{"name" "cron" "on" false "source" "shipped" "description" "Jobs"}
              @{"name" "kit" "on" true "started" true "kept" "cron needs it" "source" "shipped" "description" "Kit"}])
  (defn answer [model method path body then]
    (then model (cond (= path "/api/gateway/cells/hub") @{"cells" @[]}
                      (= method "GET") @{"cells" rows}
                      (= "kit" (body "name")) @{:error "kit stays on: cron needs it"}
                      (do (array/push posts body) @{"cells" rows "text" (string (body "name") " is " (if (body "on") "on" "off"))}))))
  (set commands/api-call answer)
  (set cells-sheet/api-call answer)
  (defer (do (set commands/api-call was) (set cells-sheet/api-call was-sheet))
    (def model (frame-model 100 30))
    (defn run [line]
      (editor/reset (model :editor)) (dialog/set-dialog model nil) (put model :composer-status nil) (array/clear posts)
      (commands/execute-slash-command model line))
    (each [line body said] [["/cells on cron" {"name" "cron" "on" true} "cron is on"]
                            ["/cells OFF Board" {"name" "board" "on" false} "board is off"]
                            # On as last read: the organism says so, not this shell.
                            ["/cells on board" {"name" "board" "on" true} "board is on"]]
      (run line)
      (check (deep= @[body] posts) (string line ": " (string/format "%q" posts)))
      (check (= said (status-said model)) (string line ": " (status-said model)))
      (check (= "" (editor/value (model :editor))) (string line ": the line is done with")))
    (each [line why] [["/cells on nope" "No cell named “nope”: /cells alone lists them, and /cells new NAME makes one"]
                      ["/cells on" "/cells: on takes a cell's NAME: /cells on NAME"]
                      ["/cells off cron board" "/cells: off does not take “board”: /cells off NAME takes one cell"]
                      ["/cells off kit" "Kit stays on: cron needs it"]
                      ["/cells nope" "No cell named “nope”: /cells alone lists them, and /cells new NAME makes one"]
                      ["/cells nwe" "No cell named “nwe”: did you mean “new”? /cells alone lists them, and /cells new NAME makes one"]]
      (run line)
      (check (empty? posts) (string line ": nothing is turned"))
      (check (= why (status-said model)) (string line ": " (status-said model)))
      (check (nil? (dialog/current model)) (string line ": no sheet stays open"))
      (check (= line (editor/value (model :editor))) (string line ": the line stays to fix")))
    (each name ["cron" "kit"]
      (run (string "/cells " name))
      (check (dialog/current model) "the sheet opens")
      (check (= name (get (sheet/list-sheet-chosen (dialog/current model)) :value)) (string "on " name)))))

(deftest "dialog: a long paste into a field is cut with a word, and every key after it is quick"
  (each [label secret] [["API key" true] ["Archive" false] ["New empty profile" false]]
    (each piece ["a" "word " "日"]
      (def model (frame-model 80 24))
      (def d (dialog/picker-dialog :title "Profiles" :input-label label :input "" :input-secret secret))
      (dialog/set-dialog model d)
      (def slowest @[0])
      (defn timed [f]
        (def t (os/clock :cputime))
        (f)
        (frame/compose-frame model)
        (put slowest 0 (max (slowest 0) (- (os/clock :cputime) t))))
      (timed |(frame/update model (msg/paste (string/repeat piece 20000))))
      (check (= 4096 (util/char-count (d :input))) "the field takes what it holds")
      (check (string/find "Pasted text cut: this field holds at most 4,096 characters" (status-said model)) (status-said model))
      (timed |(press model :backspace))
      (timed |(press model "q"))
      (timed |(press model :left))
      (timed |(press model "Z"))
      (check (= 4096 (util/char-count (d :input))) "one out, one in, and no more than it holds")
      # Measured a row at a time this is some milliseconds; it was minutes.
      (check (< (slowest 0) 1) (string label " " piece ": " (slowest 0) " s")))))

(deftest "a search pasted from a page finds what its words name, in a list and in a sheet"
  (def labels ["Claude Sonnet 5.6" "Claude Haiku 5.5" "Colour fork"])
  (defn list-of []
    (def model (frame-model 80 24))
    (def d (dialog/open-picker-dialog model "Models" (map |(dialog/picker-row :label $ :value $) labels)
                                      (fn [&] nil) :searchable true))
    [model d :search (fn [] (map |($ :label) (dialog/picker-visible-rows d)))])
  (defn sheet-of []
    (def model (frame-model 80 24))
    (def s (sheet/open-list-sheet model "Things" (map |@{:label $ :value $} labels) (fn [i] [["x"]]) [["esc" "close"]]))
    [model s :query (fn [] (map |($ :label) (sheet/list-sheet-visible s)))])
  (each make [list-of sheet-of]
    (each [pasted held found]
      [["Sonnet\u00a05.6" "Sonnet 5.6" "Claude Sonnet 5.6"]
       ["\ufeffSonnet\u3000\u200b5.6\u200b" "Sonnet 5.6" "Claude Sonnet 5.6"]
       ["Colour\tfork" "Colour fork" "Colour fork"]
       ["\e[31mColour\e[0m\r\nfork\n" "Colour fork" "Colour fork"]
       ["Hai\xC2\x85ku\x07" "Haiku" "Claude Haiku 5.5"]]
      (def [model d field shown] (make))
      (frame/update model (msg/paste pasted))
      (check (= held (d field)) (string/format "%q is held as %q" pasted (d field)))
      (check (deep= [found] (tuple ;(shown))) (string/format "%q finds %q" pasted (shown))))
    # What shows nothing is no search.
    (def [model d field shown] (make))
    (frame/update model (msg/paste "\u200b\ufeff"))
    (check (= "" (d field)) "a paste of nothing seen leaves the search empty")
    (check (= 3 (length (shown))))
    # Typed blanks, two or a wide one, are one.
    (each typed ["Colour  fork" "Colour\u3000fork"]
      (def [model d field shown] (make))
      (each c (peg/match ~(any (<- (+ "\u3000" 1))) typed) (press model c))
      (check (deep= ["Colour fork"] (tuple ;(shown))) (string/format "%q typed finds %q" typed (shown))))
    # A paste goes in at the caret, and is cut on a character's start.
    (def [model d field shown] (make))
    (type-string model "fork")
    (frame/update model (msg/key "a" :mod msg/mod-ctrl))
    (frame/update model (msg/paste "Colour "))
    (check (= "Colourfork" (d field)) (d field))
    (press model " ")
    (check (= "Colour fork" (d field)) "the caret stands after what was pasted")
    (def [model d field] (make))
    (frame/update model (msg/paste (string "a" (string/repeat "日" 200))))
    (check (= (string "a" (string/repeat "日" 127)) (d field)) "whole characters only")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (rows-carry? rows "Pasted text cut: this field holds at most 128") (string "and the cut is said:\n" (string/join rows "\n")))))

(deftest "a name field takes a paste as one clean line; a path's own spaces stay"
  (def model (frame-model 100 30))
  (each [path pasted held]
    [[nil "two\nlines\there \e[31mred" "two lines here red"]
     [nil "Sonnet\u00a05.6 " "Sonnet 5.6"]
     [true "/tmp/Shot 3.04\u202fPM.tar.gz\n" "/tmp/Shot 3.04\u202fPM.tar.gz"]]
    (def d (dialog/picker-dialog :title "T" :input-label "Name" :input "" :input-path path))
    (dialog/set-dialog model d)
    (frame/update model (msg/paste pasted))
    (check (= held (d :input)) (string/format "%q" (d :input)))))

(deftest "/themes says a theme that could not be saved is set for now, and leaves no half-made file"
  (def was themes/theme-selection-path)
  (def before themes/engaged-name)
  (def dir (string home "/unsaved"))
  (def file (string dir "/theme-selection"))
  # A folder stands where the file goes, so no write can land there.
  (util/mkdirp file)
  (set themes/theme-selection-path (fn [] file))
  (defer (do (set themes/theme-selection-path was) (themes/engage-theme :name before))
    (def model (frame-model 140 24))
    (def said (string "Theme: Komorebi for now · could not save it in " (util/home-abbreviated file)))
    (type-string model "/themes komorebi")
    (press model :enter)
    (check (string/has-prefix? said (status-said model)) (status-said model))
    (composer/show-status model nil)
    (type-string model "/themes")
    (press model :enter)
    (type-string model "kitty lo")
    (press model :enter)
    (check (string/has-prefix? "Theme: Hello Kitty Lo-Fi for now · could not save it in " (status-said model)) (status-said model))
    (check (deep= @["theme-selection"] (os/dir dir)) (string/format "nothing half-made is left: %j" (os/dir dir)))
    # Where it can be written again, it is saved, and nothing more is said.
    (util/rm-rf file)
    (type-string model "/themes komorebi")
    (press model :enter)
    (check (= "Theme: Komorebi" (status-said model)) (status-said model))
    (check (= "Komorebi" (string (slurp file))) "saved")))

(deftest "slash: a sentence or a paste after a command's name is refused at once, a slip and a choice with words after it still named"
  (def text (string/repeat "the older turns about the parser and the tests " 20))
  (def took (os/clock :monotonic))
  (check (deep= [nil nil] (verbs/resolve-choice text ["all" "half" "a quarter" "three quarters"])) "no choice is near it")
  (check (nil? (verbs/leading-choice (util/words text) |(first (verbs/resolve-choice $ usage/range-words)))) "none opens it")
  (check (= "status" (first (verbs/nearest-words "stauts" ["stats-of-the-week" "status"]))) "a slip is named")
  (check (deep= ["7 days" (util/words text)]
                (verbs/leading-choice ["7" "Days" ;(util/words text)] usage/range-lead)) "a range, then the words after it")
  (def model (frame-model 100 30))
  (each line ["/usage " "/themes "]
    (editor/reset (model :editor))
    (commands/execute-slash-command model (string line text))
    (check (string/find "named “the older turns" (status-said model)) (status-said model)))
  (def seconds (- (os/clock :monotonic) took))
  (check (< seconds 2) (string "940 characters, each command: " seconds " s")))

(deftest "a command's line typed or pasted into a list's or a sheet's search is held whole, and a search with no room says so"
  (def ran @[])
  (def was (m/slash-commands "zz-long"))
  (put m/slash-commands "zz-long" (fn [model args] (array/push ran args) nil))
  (def question (string/trim (string/repeat "what is the last word " 12)))
  (each make [(fn [model] (dialog/open-picker-dialog model "Models" [(dialog/picker-row :label "One" :value 1)] (fn [&] nil) :searchable true))
              (fn [model] (sheet/open-list-sheet model "Things" @[@{:label "One" :value 1}] (fn [i] [["x"]]) [["esc" "close"]]))]
    (each put-in [type-string (fn [model text] (frame/update model (msg/paste text)))]
      (def model (frame-model 100 30))
      (make model)
      (put-in model (string "/zz-long " question))
      (check (not (string/find "holds at most" (status-said model))) (status-said model))
      (press model :enter)
      (check (= question (last ran)) (string/format "ran with %j" (last ran)))
      (def model (frame-model 100 30))
      (make model)
      (type-string model (string/repeat "q" 128))
      (check (= "" (status-said model)) (status-said model))
      (type-string model "q")
      (check (= "This field holds at most 128 characters" (status-said model)) (status-said model))
      (check (rows-carry? (frame/compose-frame model) "This field holds at most 128 characters") "on screen")))
  (check (= 4 (length ran)))
  (put m/slash-commands "zz-long" was))

(deftest "slash: a command typed onto a name nobody answers to runs alone, never as a prompt with both"
  (def was commands/api-call)
  (set commands/api-call (fn [& _] nil))
  (each unknown ["/foo" "/zzzz"]
    (def model (frame-model 100 30))
    (type-string model unknown)
    (press model :enter)
    (check (string/find (string "Unknown command " unknown) (status-said model)) (status-said model))
    (check (= unknown (composer-value model)) "the line is kept to fix")
    (type-string model "/status")
    (press model :enter)
    (check (= "Status" (get (dialog/current model) :title)) (string/format "/status opens Status: %j" (get (dialog/current model) :title)))
    (check (empty? (get-in model [:state :tail-rows] [])) "no prompt was sent")
    (check (= "" (composer-value model)) (composer-value model)))
  # Fixed in place, it is the line typed.
  (def model (frame-model 100 30))
  (type-string model "/statuss")
  (press model :enter)
  (press model :backspace)
  (press model :enter)
  (check (= "Status" (get (dialog/current model) :title)) "a slip corrected runs")
  (set commands/api-call was))

(deftest "sheet: a /settings switch that cannot be saved says why whole, in the sheet; one that works takes that down"
  (def path (paths/config-path))
  (def before (when (os/stat path) (string (slurp path))))
  (defer (do (if before (spit path before) (os/rm path)) (config/invalidate))
    (each [width height] [[100 30] [56 18] [40 16]]
      (each [row on] [["popups" "On"] ["turn end" "Notification"]]
        (spit path "{\"general\": {}}")
        (config/invalidate)
        (def model (frame-model width height))
        (defn painted [] (string/join (sheet-rows model) "\n"))
        (defn words [] (string/join (util/words (string/replace-all "│" " " (painted))) " "))
        (frame/run-slash model "/settings")
        (type-string model row)
        (sheet/sheet-flash (dialog/current model) "said of another row" :success)
        (painted)
        (spit path "{\"general\" {}}")
        (press model :enter)
        (def at (string/format "%s at %dx%d: " row width height))
        (def said (words))
        (check (and (string/find "That did not work:" said) (string/find "mend it first" said)) (string at (painted)))
        (check (string/find "change" said) (string at "the keys stay: " (painted)))
        (check (= "" (status-said model)) (string at (status-said model)))
        (spit path "{\"general\": {} }")
        (config/invalidate)
        (press model :enter)
        (check (= on (get-in (sheet/list-sheet-chosen (dialog/current model)) [:badge 0])) (string at "the switch works"))
        (check (not (string/find "did not work" (words))) (string at (painted)))
        (check (not (string/find "said of another row" (words))) (string at (painted)))))))

(deftest "rename: a name nothing of which shows is refused and the old one kept; only an empty one clears it"
  (def model (frame-model 100 24))
  (ig/ingest-submitted-prompt (model :state) "say hi")
  (put model :session-title "Good name")
  (def was commands/api-call)
  (def posted @[])
  (set commands/api-call (fn [model method path body then & _] (array/push posted (body "title")) (then model @{"title" (body "title")})))
  (each unseen ["\u200b\u200d" "\u2060" "\u200e" "\ufe0f" "\u00ad" "\u2800" "\a\a" "\e[31m\e[0m"]
    (editor/reset (model :editor))
    (put model :pastes @[])
    (put model :composer-status nil)
    (type-string model "/rename ")
    (frame/update model (msg/paste unseen))
    (frame/update model (msg/key :enter))
    (check (= "That name has nothing to show: type one" (status-said model)) (string/format "%q: %s" unseen (status-said model)))
    # The rename dialog keeps its field open on the same words.
    (editor/reset (model :editor))
    (commands/rename-session model "s-slash" "Good name")
    (frame/update model (msg/key "u" :mod msg/mod-ctrl))
    (def d (dialog/current model))
    (put d :input unseen)
    ((d :on-input) model unseen)
    (check (= d (dialog/current model)) (string/format "%q: the field stays" unseen))
    (dialog/set-dialog model nil))
  (check (= "Good name" (model :session-title)) "the name is kept")
  (check (empty? posted) (string/format "nothing is sent: %j" posted))
  # What shows is a name, its joiners kept.
  (editor/reset (model :editor))
  (commands/execute-slash-command model "/rename 👩\u200d💻 desk")
  (check (deep= @["👩\u200d💻 desk"] posted) (string/format "%j" posted))
  (set commands/api-call was))

(deftest "/themes: a theme that could not be saved is saved when it is picked again, and its failure is read whole"
  (def was themes/theme-selection-path)
  (def before themes/engaged-name)
  (def file (string home "/unsaved-again/theme-selection"))
  # A folder stands where the file goes, so no write can land there.
  (util/mkdirp file)
  (set themes/theme-selection-path (fn [] file))
  (defer (do (set themes/theme-selection-path was) (themes/engage-theme :name before))
    (def model (frame-model 60 24))
    (defn pick [query] (type-string model "/themes") (press model :enter) (type-string model query) (press model :enter))
    (pick "komorebi")
    (check (string/has-prefix? "Theme: Komorebi for now" (status-said model)) (status-said model))
    (check (string/find "theme-selection" (string/join (map mouse/plain-frame-row (frame/compose-frame model)) "\n")) "where it could not go shows")
    (util/rm-rf file)
    (pick "komorebi")
    (check (= "Theme: Komorebi, saved" (status-said model)) (status-said model))
    (check (= "Komorebi" (string/trim (util/slurp-or file ""))) "the next launch paints in it")
    (composer/show-status model nil)
    (pick "komorebi")
    (check (= "Komorebi is already the theme" (status-said model)) (status-said model))
    (dialog/set-dialog model nil)))

(deftest "dialogs: text pasted into a panel with no field or search is refused in words, as typed text is"
  (each line ["/details" "/privacy"]
    (def model (frame-model 100 30))
    (commands/execute-slash-command model line)
    (def d (dialog/current model))
    (def on (d :selection))
    (frame/update model (msg/paste "hello world"))
    (check (string/has-suffix? "takes no typing: esc closes it, then type in the composer" (status-said model)) (string line ": " (status-said model)))
    (check (rows-carry? (frame/compose-frame model) "takes no typing") (string line ": it shows"))
    # The Enter that ends the paste picks nothing.
    (press model :enter)
    (check (and (= d (dialog/current model)) (= on (d :selection))) (string line " stands"))
    (press model :escape)
    (check (= "" (editor/value (model :editor))) "the composer is as it was")))

(deftest "after a model switch the header and footer measure by the new model's window, as /context does"
  (def was (config/get-in ["providers" "mock" "models"]))
  (config/set-in! ["providers" "mock" "models"] [{"id" "w-wide" "context_window" 1000000} {"id" "w-short" "context_window" 200000}])
  (defer (config/set-in! ["providers" "mock" "models"] was)
    (def model (frame-model 100 30))
    (def state (model :state))
    (put state :session-usage @{:input 1 :output 1})
    (each [ran next share] [["w-wide" "w-wide" "0.5%/1M"] ["w-wide" "w-short" "2.6%/200k"] ["w-short" "w-wide" "0.5%/1M"]]
      (put state :context-usage @{:input 5200 :cached 0 :cache-write 0 :provider "mock" :model ran})
      (put model :target {"provider" "mock" "model" next})
      (def parts (map first (paint/header-status-parts model)))
      (check (= share (first parts)) (string/format "%s then %s: %j" ran next parts))
      (def meter (string/join (map |($ :text) (paint/context-gauge-segs model 24))))
      (check (string/find (first (string/split "/" share)) meter) meter))
    # A model whose window nobody knows has the count alone, no other's window.
    (put model :target {"provider" "mock" "model" "w-unlisted"})
    (check (= "ctx 5.2k" (first (first (paint/header-status-parts model)))) (string/format "%j" (paint/header-status-parts model)))))

(deftest "sheet: Enter installs a hub cell as the pane says, and the offer goes with the row it was made on"
  (def calls @[])
  (set cells-sheet/api-call (fn [model method path body then]
                              (array/push calls [method path body])
                              (then model (cond (= path "/api/gateway/cells/hub") hub-answer
                                                (= "GET" method) cells-answer
                                                (merge cells-answer {"text" (string (body "name") " is on")})))))
  (def model (frame-model 120 34))
  (press model "/") (type-string model "cells") (press model :enter)
  (def s (dialog/current model))
  (press model :tab)
  (defn posts [] (filter |(= "POST" ($ 0)) calls))
  (defn offered [] (def rows (sheet-rows model)) (or (rows-carry? rows "Enter or Space installs") (rows-carry? rows "Install notes?")))
  (each [name leave] [["Down" |(press model :down)]
                      ["a letter" |(press model "t")]
                      ["a paste" |(dialog/picker-dialog-paste model "zzz")]
                      ["a paste the row still answers" |(dialog/picker-dialog-paste model "notes")]
                      ["a click on another row" |(let [at (find-index |(string/find "theirs" $) (sheet-rows model))
                                                       [_ left top] (s :layout)]
                                                   (sheet/sheet-click model s (+ left 4) (+ top at)))]]
    (press model " ")
    (check (offered) (string "asked before " name))
    (leave)
    (check (not (offered)) (string name " takes the offer away: " (string/join (sheet-rows model) "\n")))
    (check (nil? (s :flash)) name)
    (unless (empty? (s :query)) (press model :escape))
    (press model :home))
  (check (empty? (posts)) "nothing was installed on the way")
  # Found by a search, asked by the first Enter and installed by the second, once.
  (type-string model "notes")
  (press model :enter)
  (check (offered) "the first Enter asks")
  (check (empty? (posts)) "and installs nothing")
  (press model :enter)
  (check (deep= @[["POST" "/api/gateway/cells" {"name" "notes" "on" true "commit" (string/repeat "a" 40)}]] (posts))
         (string/format "%q" (posts)))
  (check (not (offered)) "the offer is taken")
  (press model :escape) (press model :escape))

(deftest "characters typed faster than they are read fold as one key, and end as they do one at a time"
  (set cells-sheet/api-call (fn [model method path body then]
                              (then model (if (= path "/api/gateway/cells/hub") hub-answer cells-answer))))
  (def [api-was trigger-was] [commands/api-call frame/trigger-hook])
  (set commands/api-call (fn [model method path body then & _] (then model @{:error "not now"})))
  (set frame/trigger-hook
       (fn [model k] (when (and (= "$" (k :text)) (= "$" (composer-value model)))
                       (dialog/open-picker-dialog model "Index" (seq [w :in ["alpha" "beta x" "gamma"]] (dialog/picker-row :label w :value w)) nil
                                                  :searchable true))))
  (def chars (peg/compile ~{:tail (range "\x80\xBF") :main (any (<- (+ (* (range "\xC0\xFF") (some :tail)) 1)))}))
  (defn keys-of [text] (map |(msg/key (if (= "\r" $) :enter $) :text (if (= "\r" $) "" $)) (peg/match chars text)))
  (defn picker [&keys opts]
    (fn [model] (dialog/open-picker-dialog model "Pick" (seq [w :in ["aab" "ab c" "zed" "abba"]] (dialog/picker-row :label w :value w))
                                           (fn [model v] (string "took " v)) ;(kvs opts))))
  (defn state [model]
    (def ed (model :editor))
    (def d (dialog/current model))
    [(editor/value ed) (ed :row) (ed :col) (status-said model) (model :history-index) (model :suggestion-selection)
     (map |($ :text) (or (composer/composer-suggestions model) []))
     (when d [(d :title) (d :search) (d :query) (d :selection) (d :sel) (d :marks) (d :by-number) (d :unpicked)])
     (string/join (map text/strip-escapes (frame/compose-frame model)) "\n")])
  (def long (string/repeat "words that go on, " 40))
  (defer (do (set commands/api-call api-was) (set frame/trigger-hook trigger-was))
    (each [name text setup]
      [["a draft" long]
       ["a draft in Japanese, with emoji" "日本語の文章 👩‍💻 と é を続けて打つ"]
       ["a command and its menu" "/set"]
       ["a command run by its Enter, then a draft" "/cells\rnotes x"]
       ["a file after @" "read @nod and go"]
       ["? on an empty composer, then more" "?key"]
       ["? in a draft" "why? because"]
       ["a trigger's character, then its dialog's search" "$be x"]
       ["a trigger's character later in a draft" "a $be x"]
       ["Enter within the run" "one two\rthree four"]
       ["a search" "ab b" (picker :searchable true)]
       ["a search past what it holds" (string/repeat "ab c" 60) (picker :searchable true)]
       ["a search past what it holds, where a space acts" (string/repeat "ab c" 60)
        (picker :searchable true :on-space (fn [model d] (put d :marks [(length (or (d :marks) []))]) true))]
       ["a command typed in a search" (string "/cells " long) (picker :searchable true)]
       ["a list with no search" "delete it" (picker)]
       ["a question's number" "12" (picker :numbered true)]
       ["a question's other typing" "no 2" (picker :numbered true)]
       ["/cells' own search" "notes for x" (fn [model] (cells-sheet/open-cells-sheet model))]
       ["a letter bound to a command" "a jab jo" (fn [model] (put (model :keymap) :toggle-dialog-fullscreen @[])
                                                 (put (model :keymap) :open-command-palette @[(keys/parse-key-chord "j")]))]
       ["/ over a rewound prompt" "/redo" (fn [model] (editor/insert (model :editor) "old one") (put model :rewound-draft "old one"))]
       ["over a marked word" "new words" (fn [model] (editor/insert (model :editor) "old one") (put (model :editor) :mark [0 4]))]
       ["inside a line" "new words " (fn [model] (editor/insert (model :editor) "old one") (put (model :editor) :col 4))]]
      (defn run [join]
        (def model (frame-model 90 30))
        (when setup (setup model))
        (frame/compose-frame model)
        (var folds 0)
        (def p (program/make-program model :update (fn [model m] (++ folds) (frame/update model m)) :view (fn [_] nil) :join join))
        (put p :running true)
        (program/handle-messages p (keys-of text))
        [(state model) folds])
      (def [one-by-one n] (run nil))
      (def [joined folds] (run frame/join-typing))
      (check (deep= one-by-one joined) (string/format "%s: %q\n%q" name (array/slice joined 0 8) (array/slice one-by-one 0 8)))
      (check (= n (length (keys-of text))) name)
      (when (= name "a draft") (check (= 2 folds) (string folds " folds for " n " keys")))
      (when (= name "a search past what it holds") (check (< folds 140) (string folds " folds: a full search takes none in")))))
  # The keys that are not typing fold each in its place.
  (def model (frame-model))
  (def p (program/make-program model :update frame/update :view (fn [_] nil) :join frame/join-typing))
  (program/handle-messages p [;(keys-of "abcd") (msg/key :left) (msg/key :backspace) ;(keys-of "xyz") (msg/key "a" :mod msg/mod-ctrl) ;(keys-of "12")])
  (check (= "12abxyzd" (composer-value model)) (composer-value model)))

(deftest "/privacy names every model a prompt can reach, and says a machine keeps it only when each one does"
  (def before (map |(config/get-in $) [["general"] ["failover"] ["providers"]]))
  (config/set-in! ["providers" "here"] @{"sdk" "openai-completions" "base_url" "http://127.0.0.1:9/v1"})
  (config/set-in! ["providers" "there"] @{"sdk" "anthropic" "base_url" "https://api.anthropic.com/v1" "api_key" "k-told-no-one"})
  (config/set-in! ["general" "default_model"] @{"provider" "here" "model" "mine"})
  (put connection/connection-checks ["here" "mine"] nil)
  (put connection/connection-checks ["there" "far"] :checking) # nothing is dialled here
  (connection/check-connection (provider/target))
  (wait-until |(dictionary? (connection/connection-checks ["here" "mine"])) 5)
  (defn said []
    (def model (frame-model 100 30))
    (paint/refresh-target model)
    (commands/open-privacy-dialog model)
    (def rows (map |[($ :mark) ($ :label)] ((dialog/current model) :rows)))
    [rows (connection/connection-identity-tone (model :target) (model :other-readers))])
  (def [alone green] (said))
  (check (deep= ["✓" "Stays on your machine or network"] (last alone)) (string/format "%q" alone))
  (check (= :success green) "all of it here: green")
  # A side model elsewhere is told what the session is about.
  (config/set-in! ["general" "auxiliary_model"] @{"provider" "there" "model" "far"})
  (def [aux tone] (said))
  (check (deep= ["✓" "The main model stays on your machine or network"] (aux 1)) (string/format "%q" aux))
  (check (deep= ["✗" "Titles and side calls go to far · Anthropic"] (aux 2)) (string/format "%q" aux))
  (check (nil? tone) "no green for a prompt others may read")
  (config/set-in! ["general" "auxiliary_model"] nil)
  # So is a backup, all of it, on an outage.
  (config/set-in! ["failover" "chain"] [{"provider" "here" "model" "spare"} {"provider" "there" "model" "far"}])
  (def [backed _] (said))
  (check (deep= @[["✓" "The main model stays on your machine or network"]
                  ["✓" "When the model fails, the whole session goes to spare · 127.0.0.1"]
                  ["✗" "When the model fails, the whole session goes to far · Anthropic"]]
                (array/slice backed 1))
         (string/format "%q" backed))
  # Not measured yet, or never, the main model hides none of them.
  (put connection/connection-checks ["here" "mine"] :checking)
  (def [unread _] (said))
  (check (= "Checking…" (get-in unread [0 1])) (string/format "%q" unread))
  (check (= "When the model fails, the whole session goes to far · Anthropic" (get-in unread [2 1])) (string/format "%q" unread))
  (each k [["here" "mine"] ["there" "far"]] (put connection/connection-checks k nil))
  (eachp [i path] [["general"] ["failover"] ["providers"]] (config/set-in! path (before i))))

(deftest "a provider's own proxy, or one the environment names, takes a prompt off this machine; a proxy's password is never said"
  (def was (os/getenv "HTTPS_PROXY"))
  (def facts (connection/endpoint-facts "http://127.0.0.1:9/v1" "http://me:s3cret@proxy.example:3128"))
  (def v (connection/connection-verdict "here" facts))
  (check (not= :local (v :level)) (string/format "%q" v))
  (check (find |(string/find "proxy.example:3128" ($ 1)) (v :rows)) (string/format "%q" (v :rows)))
  (check (not (string/find "s3cret" (string/format "%q" v))) "nor its password")
  (check (= :local ((connection/connection-verdict "here" (connection/endpoint-facts "http://127.0.0.1:9/v1")) :level)))
  (os/setenv "HTTPS_PROXY" "me:s3cret@proxy.example:3128")
  (check (= "proxy.example:3128" ((connection/endpoint-facts "https://llm.example/v1") :proxy)))
  (os/setenv "HTTPS_PROXY" was)
  (check (not= :local ((connection/connection-verdict "x" (connection/endpoint-facts "http://10.example.com/v1")) :level))
         "a name that only starts as a private address does is no machine of ours"))

(deftest "a provider moved to another address under a running shell is measured again, never read as where it was"
  (def key ["p-moved" "m"])
  (defn at [url] {"provider" "p-moved" "model" "m" "spec" {"base_url" url}})
  (connection/check-connection (at "http://127.0.0.1:9/v1"))
  (check (wait-until |(= :local (get (connection/connection-checks key) :level)) 5))
  (connection/check-connection (at "http://plain.example/v1"))
  (check (wait-until |(= :plain (get (connection/connection-checks key) :level)) 5) (string/format "%q" (connection/connection-checks key)))
  (put connection/connection-checks key nil))

(deftest "config.jsonc edited by hand: from the next turn on the footer and /privacy name the model that answers"
  (def before (config/get-in ["general" "default_model"]))
  (def paint-api paint/api-call)
  (def asked @[])
  (defn default! [m] (config/set-in! ["general" "default_model"] @{"provider" "anthropic" "model" m}))
  # The gateway's answer: the config as it reads it now.
  (set paint/api-call (fn [model method path body then & _]
                        (array/push asked path)
                        (def t (provider/target))
                        (then model @{"provider" (t "provider") "model" (t "model")})))
  (default! "m-old")
  (def model (frame-model 100 30))
  (put model :client @{:session-id (model :session-id)})
  (paint/refresh-target model)
  (defn event [kind payload]
    (frame/fold-frame model @{"payload" {"type" "session_stream_event" "session_id" (model :session-id)
                                         "frame" {"event" {"type" kind "payload" payload "metadata" {"turn_id" "t-1"}}}}}))
  (default! "m-new")
  (check (= "m-old" (get (paint/footer-identity model) 1)) "nothing told the shell yet")
  (event "turn.started" @{"provider" "anthropic" "model" "m-new"})
  (check (= "m-new" (get (paint/footer-identity model) 1)) (string/format "%q" (paint/footer-identity model)))
  (default! "m-newer")
  (event "turn.failed" @{"error" "no"})
  (check (= "m-newer" (get (paint/footer-identity model) 1)) "a turn that failed too")
  (default! "m-newest")
  (commands/open-privacy-dialog model)
  (check (= "m-newest" (get-in model [:target "model"])) "/privacy reads it before any turn")
  (press model :escape)
  # A session's past is no turn of now.
  (array/clear asked)
  (put model :replaying true)
  (event "turn.started" @{"provider" "anthropic" "model" "m-old"})
  (check (empty? asked) "a replay asks nothing")
  (set paint/api-call paint-api)
  (config/set-in! ["general" "default_model"] before))

(deftest "a run of keys typed into a dialog is one edit, or one refusal, and ends as it does a key at a time"
  (def chars (peg/compile ~{:tail (range "\x80\xBF") :main (any (<- (+ (* (range "\xC0\xFF") (some :tail)) 1)))}))
  # \r is Enter, \x1b Esc, \x7f Backspace.
  (defn keys-of [text]
    (map |(if-let [named ({"\r" :enter "\x1b" :escape "\x7f" :backspace} $)] (msg/key named) (msg/key $ :text $)) (peg/match chars text)))
  (defn picker [&keys opts]
    (fn [model] (dialog/open-picker-dialog model "Pick" (seq [w :in ["aab" "ab c" "zed" "abba"]] (dialog/picker-row :label w :value w))
                                           (fn [model v] (put model :took v) (string "took " v)) ;(kvs opts))))
  (defn field [&keys opts]
    (fn [model] (dialog/open-picker-dialog model "Rename" [] nil :input-label "Name" ;(kvs opts)
                                           :on-input (fn [model text] (put model :took text) (dialog/set-dialog model nil)))))
  (defn sheet [&keys opts]
    (fn [model] (sheet/open-list-sheet model "Jobs" (seq [w :in ["aab" "ab c" "xed"]] @{:label w}) (fn [item] [["about it" :muted]]) [["esc" "close"]]
                                       ;(kvs opts))))
  (defn state [model]
    (def d (dialog/current model))
    [(composer-value model) (status-said model) (model :took)
     (when d [(d :title) (d :input) (d :input-caret) (d :search) (d :search-caret) (d :query) (d :query-caret)
              (d :selection) (d :sel) (d :marks) (d :by-number) (d :unpicked) (d :typed-aside)])
     (string/join (map text/strip-escapes (frame/compose-frame model)) "\n")])
  (def long (string/repeat "words that go on, " 60))
  (each [name text most setup]
    [["a field" long 2 (field)]
     ["a field in Japanese, with emoji" (string/repeat "日本語 👩‍💻 é" 20) 2 (field)]
     ["a field with less room" long 2 (field :input-max 64)]
     ["a secret field" long 2 (field :input-secret true)]
     ["a field over rows a space would mark" long 2 (field :on-toggle (fn [&]))]
     ["Backspace, then Enter within the run, the rest to the draft" (string long "\x7f\x7fend\rthree four") 9 (field)]
     ["Esc within the run, the rest to the draft" (string long "\x1bthree four") 5 (field)]
     ["a list with no search" long 2 (picker)]
     ["a list with no search: Enter takes nothing, Esc closes" (string long "\rmore\x1bdraft words") 8 (picker)]
     ["a list whose i opens a detail" "this is it" 10 (picker :on-detail (fn [model v] (put model :took [:detail v]) nil))]
     ["a list whose space marks" "ab cd ef" 8 (picker :on-toggle (fn [&] nil))]
     ["a search" long 2 (picker :searchable true)]
     ["a command typed in a search" (string "/cells " long) 2 (picker :searchable true)]
     ["a question" (string "say no 2 " long) 2 (picker :numbered true)]
     ["a question's number, then more" (string "12 of " long) 4 (picker :numbered true)]
     ["a sheet's search" long 2 (sheet)]
     ["a sheet whose x acts" "xx xab" 6 (sheet :on-key (fn [model s k] (when (and (= "x" (k :code)) (empty? (s :query)))
                                                                    (put model :took (inc (or (model :took) 0))))))]]
    (defn run [join]
      (def model (frame-model 90 30))
      (setup model)
      (frame/compose-frame model)
      (var folds 0)
      (def p (program/make-program model :update (fn [model m] (++ folds) (frame/update model m)) :view (fn [_] nil) :join join))
      (put p :running true)
      (program/handle-messages p (keys-of text))
      [(state model) folds])
    (def [one-by-one _] (run nil))
    (def [joined folds] (run frame/join-typing))
    (check (deep= one-by-one joined) (string/format "%s: %q\n%q" name joined one-by-one))
    (check (<= folds most) (string/format "%s: %d folds for %d keys" name folds (length (keys-of text))))))

(finish)
