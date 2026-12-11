# test-tui-slash.janet -- the full-screen TUI's slash commands, dialogs and
# sheets: the catalog's parse, aliases, suggestions and argument gate, the
# dropdown under the composer, Enter's dispatch, the help dialog and its
# search, the Answer picker, and the /cells, /generations and /settings
# sheets over a stubbed control surface.  Cases follow upstream
# test/tui/slash-test.lisp, bare-sheets-test.lisp, cells-sheet-test.lisp,
# generations-test.lisp and settings-sheet-test.lisp where the Janet port
# carries the same claim.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/generations)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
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
(import /nodecode/tui/cells-sheet)
(import /nodecode/tui/settings-sheet)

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
(defn rows-carry? [rows text] (some |(string/find text $) rows))
(defn names [entries] (map |($ :name) entries))
(defn sheet-rows [model]
  (frame/compose-frame model)
  (def d (dialog/current model))
  (if (and d (d :layout)) ((d :layout) 0) @[]))

# ------------------------------------------------------------ the catalog

(deftest "slash: parse splits the name from its arguments"
  (check (deep= ["themes" "Dracula"] (slash/parse-slash-input "/themes Dracula")) "args keep their case")
  (check (deep= ["help" ""] (slash/parse-slash-input "  /HELP  ")) "the name lowercases, padding goes")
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
  (check (= "Usage: /think" (slash/no-args-guard "think" "help")))
  (check (= "Usage: /think" (slash/no-args-guard "think" "HELP")) "help is case-insensitive")
  (check (= "Usage: /setup" (slash/no-args-guard "setup" "--help")))
  (check (= "`/setup` does not take arguments." (slash/no-args-guard "setup" "now")))
  (def model (frame-model))
  (frame/run-slash model "/setup help")
  (check (= "Usage: /setup" (status-said model)) "the dispatch applies the gate")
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
  (check (string/find "unknown command /frobnicate" (status-said model)))
  (check (= "/frobnicate now" (composer-value model)) "the text stays to fix"))

# ------------------------------------------------------------ dialogs

(deftest "dialog: /help covers the catalog and searches"
  (def model (frame-model 100 30))
  (def labels (map |($ :label) (commands/help-dialog-rows model)))
  (each e slash/slash-catalog
    (check (index-of (slash/command-label e) labels) (string "help lists /" (e :name))))
  (commands/open-help-dialog model)
  (check (rows-carry? (frame/compose-frame model) "Shortcuts") "the dialog is titled")
  (type-string model "gener")
  (def visible (map |($ :label) (dialog/picker-visible-rows (dialog/current model))))
  (check (= "/generations" (first visible)) "a query narrows the list")
  (press model :escape)
  (check (dialog/current model) "Esc first clears the query")
  (press model :escape)
  (check (nil? (dialog/current model)) "then closes"))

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

# ------------------------------------------------------------ /cells

(def cells-answer
  @{"cells" @[@{"name" "web" "description" "Search and fetch the web" "source" "shipped" "on" true "started" true
                "commands" @["web"] "folder" (string home "/cells/web")}
              @{"name" "broken" "description" "A cell that failed" "source" "own" "on" true
                "failures" @[@{"text" "boom: no such file"}]}
              @{"name" "voice" "description" "Voice in and out" "source" "shipped" "on" false}]})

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
  (press model :down)
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Commands: /web") "the next cell's commands")
  (press model :down)
  (press model " ")
  (check (deep= ["POST" "/api/gateway/cells" {"name" "voice" "on" true}] (last calls)) "Space switches it on")
  (check (rows-carry? (sheet-rows model) "voice is on") "the answer flashes on the key row")
  (press model "r")
  (check (deep= ["POST" "/api/gateway/cells" {"name" "voice"}] (last calls)) "r restarts")
  (type-string model "web")
  (check (= "web" ((sheet/list-sheet-chosen s) :label)) "a query narrows")
  (press model :escape) (press model :escape)
  (check (nil? (dialog/current model)) "Esc clears, then closes"))

(def hub-answer
  @{"url" "https://nodecode.ai/dl/cells/index.json"
    "cells" @[@{"name" "notes" "description" "Notes kept for you" "source" "hub" "on" false "index" "hub"
                "git" "https://github.com/x/cells" "commit" (string/repeat "a" 40) "path" "notes"}
              @{"name" "theirs" "description" "Someone's cell" "source" "hub" "on" false "index" "community"
                "git" "https://github.com/y/z" "commit" (string/repeat "b" 40)}]})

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
  (check (rows-carry? rows "The community's"))
  (check (rows-carry? rows "Source: https://github.com/x/cells (notes)") "the chosen entry says where it comes from")
  (press model " ")
  (check (= "GET" ((last calls) 0)) "the first Space only asks")
  (check (rows-carry? (sheet-rows model) "Space again installs notes"))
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

(deftest "sheet: /settings lists what the port reads, Enter opens its dialog"
  (def model (frame-model 120 34))
  (frame/run-slash model "/settings")
  (def rows (sheet-rows model))
  (each what ["Theme" "Transcript view" "Default model" "Reasoning effort" "Providers" "Telegram" "Sign in"]
    (check (rows-carry? rows what) (string "settings lists " what)))
  (press model :down)
  (press model :enter)
  (check (= "Viewport" ((dialog/current model) :title)) "Transcript view opens /details picker"))

(finish)
