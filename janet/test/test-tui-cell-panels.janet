# test-tui-cell-panels.janet -- the /mcp and /cron sheets of the full-screen
# TUI over a stubbed control surface: bare /mcp and /cron open them when the
# gateway serves the command, the chosen server or job is laid open, and
# each key moves the registry through the cells' routes.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/ui/text)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/sheet)
(import /nodecode/tui/slash)
(import /nodecode/tui/commands)
(import /nodecode/tui/cell-panels)
(import /nodecode/tui/editor)
(import /nodecode/tui/composer)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/boot)
(import /nodecode/cells)
(import /nodecode/organism)

(def home (scratch-home "tui-cell-panels"))
(os/setenv "HOME" home)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(defn frame-model [&opt w h]
  (def model (m/make-model :session-id "s-panels"))
  (frame/update model (msg/window-size (or w 120) (or h 34)))
  model)
(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn type-string [model text] (each c text (press model (string/from-bytes c))))
(defn rows-carry? [rows text] (some |(string/find text $) rows))
(defn sheet-rows [model]
  (frame/compose-frame model)
  (def d (dialog/current model))
  # The words only: under :none the rows keep their bold and dim.
  (if (and d (d :layout)) (map text/strip-escapes ((d :layout) 0)) @[]))
(defn slash-line [model line] (type-string model line) (press model :enter))

(def mcp-answer
  @{"enabled" true
    "servers" @[@{"name" "docs" "state" "ready" "tools" 2 "transport" "http" "connect_ms" 40
                  "tool_names" @["search" "fetch"]
                  "tool_list" @[@{"name" "search" "about" "Search the docs"} @{"name" "fetch" "about" "Fetch a page"}]}
                @{"name" "pg" "state" "error" "tools" 0 "transport" "stdio" "error" "exit 1: no such database"
                  "tool_names" @[] "tool_list" @[] "log" (string home "/mcp/pg.log")}]})

(deftest "/mcp: a sheet of the servers, the chosen one laid open, its keys"
  (slash/set-gateway-commands [{"name" "mcp" "description" "MCP servers"}])
  (def calls @[])
  (set cell-panels/api-call
       (fn [model method path body then]
         (array/push calls [method path body])
         (then model (if (= "GET" method) mcp-answer
                       (case (body "op")
                         "test" @{"test" @{"name" (body "name") "ok" true "tools" @[{} {}] "connect_ms" 12}}
                         @{"text" (string (body "name") ": " (body "op") " done")})))))
  (def model (frame-model))
  (slash-line model "/mcp")
  (def s (dialog/current model))
  (check (dialog/sheet? s) "bare /mcp opens a sheet")
  (check (deep= ["GET" "/api/mcp" nil] (first calls)) "read from /api/mcp")
  (def rows (sheet-rows model))
  (check (rows-carry? rows "MCP (2)"))
  (check (rows-carry? rows "docs ready 2 tools") "the chosen server's line")
  (check (rows-carry? rows "search -- Search the docs") "its tools")
  (press model :down)
  (def rows (sheet-rows model))
  (check (rows-carry? rows "exit 1: no such database") "a failed server's error laid open")
  (press model :enter)
  (check (deep= ["POST" "/api/mcp" {"op" "restart" "name" "pg"}] (find |(= "POST" ($ 0)) calls)) "Enter restarts")
  (check (rows-carry? (sheet-rows model) "pg: restart done") "the answer flashes")
  (press model "t")
  (check (rows-carry? (sheet-rows model) "pg: answers, 2 tools in 12 ms") "t tests it")
  (press model "l")
  (check (deep= ["POST" "/api/mcp" {"op" "login" "name" "pg"}] (last (filter |(= "POST" ($ 0)) calls))) "l signs in")
  (press model "o")
  (check (deep= ["POST" "/api/mcp" {"op" "logout" "name" "pg"}] (last (filter |(= "POST" ($ 0)) calls))) "o signs out")
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc closes"))

(deftest "/mcp: a refusal and a command with words"
  (set cell-panels/api-call (fn [model method path body then] (then model @{:error "no route /api/mcp"})))
  (def model (frame-model))
  (slash-line model "/mcp")
  (check (rows-carry? (sheet-rows model) "MCP: no route /api/mcp") "a refusal is the empty label")
  (press model :escape)
  (slash/set-gateway-commands [])
  (slash-line model "/mcp")
  (check (not (dialog/sheet? (dialog/current model))) "no sheet when the gateway serves no /mcp"))

(def NOW 1788508800)
(def cron-answer
  @{"jobs" @[@{"id" "inbox" "name" "inbox" "prompt" "Sum up my inbox" "session" "cron-inbox" "state" "active" "fires" 3
               "next_at" (+ NOW 3600) "schedule" @{"kind" "cron" "display" "weekdays at 9am"}
               "last" @{"at" (- NOW 3600) "status" "ok"} "cwd" (string home "/work") "origin" "s-origin"}
             @{"id" "flaky" "name" "flaky" "prompt" "Check the build" "session" "cron-flaky" "state" "paused" "fires" 5
               "schedule" @{"kind" "interval" "display" "every 30m"}
               "last" @{"at" (- NOW 60) "status" "failed" "line" "the provider refused"}}]})

(deftest "/cron: a sheet of the jobs, the chosen one's record, its keys"
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (def calls @[])
  (set cell-panels/api-call
       (fn [model method path body then]
         (array/push calls [method path])
         (then model (if (= "GET" method) cron-answer (merge cron-answer {"text" (string "did " path)})))))
  (def model (frame-model))
  (slash-line model "/cron")
  (def s (dialog/current model))
  (check (dialog/sheet? s) "bare /cron opens a sheet")
  (def rows (sheet-rows model))
  (check (rows-carry? rows "Cron · 1 active · 1 paused"))
  (check (rows-carry? rows "weekdays at 9am") "the active job leads, its record laid open")
  (check (rows-carry? rows "Sum up my inbox") "its prompt")
  (check (rows-carry? rows "fired 3 times"))
  (press model " ")
  (check (deep= ["POST" "/api/cron/jobs?op=pause&id=inbox"] (last calls)) "Space pauses an active job")
  (press model :down)
  (check (rows-carry? (sheet-rows model) "the provider refused") "the paused job's last outcome")
  (press model " ")
  (check (deep= ["POST" "/api/cron/jobs?op=resume&id=flaky"] (last calls)) "Space resumes a paused one")
  (press model :enter)
  (check (deep= ["POST" "/api/cron/jobs?op=run&id=flaky"] (last calls)) "Enter runs it now")
  (check (rows-carry? (sheet-rows model) "did /api/cron/jobs?op=run&id=flaky") "the answer flashes")
  (def before (length calls))
  (press model "x")
  (check (not (dialog/sheet? (dialog/current model))) "x asks first")
  (press model :escape)
  (check (= s (dialog/current model)) "Esc on the question goes back to the sheet")
  (check (= before (length calls)) "and removes nothing")
  (press model "x")
  (press model :down)
  (press model :enter)
  (check (deep= ["POST" "/api/cron/jobs?op=remove&id=flaky"] (last calls)) "the confirm removes it")
  (check (= s (dialog/current model)) "back on the sheet"))

(deftest "/cron: a search of two words pauses no job, and names no key it would type"
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (def posts @[])
  (set cell-panels/api-call
       (fn [model method path body then]
         (when (= "POST" method) (array/push posts path))
         (then model cron-answer)))
  (def model (frame-model))
  (slash-line model "/cron")
  (def s (dialog/current model))
  (type-string model "every 30")
  (check (= "every 30" (s :query)) (string/format "the search reads %j" (s :query)))
  (check (empty? posts) (string/format "no job touched: %j" posts))
  (check (= "flaky" ((sheet/list-sheet-chosen s) :label)) "the job its schedule names is found")
  (check (deep= [["enter" "run now"] ["esc" "clear search"]] (tuple ;(sheet/sheet-keys s)))
         (string/format "%q" (sheet/sheet-keys s)))
  (press model :down)
  (press model " ")
  (check (deep= @["/api/cron/jobs?op=resume&id=flaky"] posts) "Space acts on the row picked with the arrows")
  (press model :escape) (press model :escape))

(deftest "/cron: the title counts whole at 100 columns, and one longer than the rail is cut at a word, never run into the pane"
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model cron-answer)))
  # 100 columns: a rail a third of the sheet is widened for the title.
  (def model (frame-model 100 30))
  (slash-line model "/cron")
  (def s (dialog/current model))
  (defn title-row [] (find |(string/find "Cron ·" $) (sheet-rows model)))
  (check (string/find "  Cron · 1 active · 1 paused " (title-row)) (title-row))
  (put s :title "Cron · 12 active · 12 paused · 12 done · more")
  (check (string/find "  Cron · 12 active · 12 paused" (title-row)) (title-row))
  (put s :title (string "Cron · " (string/repeat "active " 12)))
  (def row (title-row))
  (check (peg/find '(* "Cron ·" (some " active") "…" (some " ") "inbox") row) (string "cut at a word, clear of the pane's own title: " row))
  (press model :escape))

(deftest "/cron: an empty list names it in the list and explains in the pane"
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"jobs" @[]})))
  (def model (frame-model 120 34))
  (slash-line model "/cron")
  (def rows (sheet-rows model))
  (def at (find-index |(string/find "No jobs yet" $) rows))
  (check at "the list says it")
  (check (find |(string/find "Ask the agent for one in words" $) rows) "the pane says how to get one")
  (check (not (find |(string/find "Ask the agent" $) (array/slice rows 0 at))) "never above the list's word")
  (press model :escape)
  (def narrow (frame-model 60 30))
  (slash-line narrow "/cron")
  (check (find |(string/find "Ask the agent" $) (sheet-rows narrow)) "a narrow sheet's one pane says it too")
  (press narrow :escape))

(deftest "sheet: a badge wider than its row is cut at the row's edge"
  (def model (frame-model 8 20))
  (frame/run-slash model "/settings")
  (def rows (sheet-rows model))
  (check (all |(or (= "" $) (= 32 (in $ 0))) (array/slice rows 3 -3)) "nothing paints left of the list")
  (press model :escape))

(deftest "/cron: the order and marks"
  (def items (cell-panels/job-items cron-answer NOW))
  (check (deep= @["inbox" "flaky"] (map |($ :label) items)))
  (check (deep= ["‖" :muted] ((items 1) :badge)) "paused")
  (check (deep= ["●" :success] ((items 0) :badge)))
  (check (deep= ["!" :danger] (cell-panels/job-mark {"state" "active" "last" {"status" "failed"}}))))


# ------------------------------------------------------------ status rows

(deftest "status rows: a cell's row over the footer, Tab takes its draft or runs its line"
  (write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
  (def store-path (util/path-join home "history.jsonl"))
  (store/try-own store-path)
  (boot/start store-path)
  (def src (util/path-join home "src" "ticker"))
  (util/mkdirp src)
  (spit (util/path-join src "cell.jdn") (string/format "%j" {:name "ticker"}))
  (spit (util/path-join src "cell.janet") ```
(define-cell ticker
  :start (fn [cfg]
           (organism/status-row "BTC 91k" :key "btc" :run "/btc open" :verb "open")
           (organism/status-row "next: run the tests" :key "guess" :session-id "s-panels" :draft "run the tests")
           (organism/status-row "elsewhere" :key "other" :session-id "s-other" :draft "not here")
           (fn [] (organism/status-row nil :key "btc"))))
```)
  (check (= :loaded ((cells/install src) :status)) "the cell loads")
  (def model (frame-model 100 30))
  (frame/update model @{:type :gateway-frame :frame {"payload" (organism/notices-payload)}})
  (def text (string/join (frame/compose-frame model) "\n"))
  (check (string/find "BTC 91k · next: run the tests" text) "the rows on the line over the footer, joined")
  (check (not (string/find "elsewhere" text)) "another session's row is not drawn")
  (check (string/find " tab  open" text) "the hint: the key and the first action row's verb")
  # Tab on an empty composer runs the first row's slash line.
  (def ran @[])
  (put m/slash-commands "btc" (fn [model args] (array/push ran args) [model nil]))
  (press model :tab)
  (check (deep= @["open"] ran) "its /btc open runs as typed")
  (put m/slash-commands "btc" nil)
  # The cell stopped: its run row goes, the draft row's first now.
  (cells/unload-cell "ticker")
  (organism/end-cell-rows "ticker")
  (frame/update model @{:type :gateway-frame :frame {"payload" (organism/notices-payload)}})
  (def after (string/join (frame/compose-frame model) "\n"))
  (check (not (string/find "BTC 91k" after)) "a stopped cell's row goes")
  (check (string/find " tab  accept" after) "the draft row's hint")
  (press model :tab)
  (check (= "run the tests" (editor/value (model :editor))) "Tab puts the draft in the composer")
  (check (not (string/find " tab  accept" (string/join (frame/compose-frame model) "\n"))) "no hint once the composer holds text"))

(deftest "/cron: a hard-wrapped prompt is laid open as its paragraphs, no ␊ glyph in a row"
  (def job @{"id" "wake" "name" "wake" "session" "cron-wake" "state" "active" "fires" 0
             "schedule" @{"kind" "interval" "display" "every 15m"}
             "prompt" "What did you\npromise and not yet do?\n\nThis wake may only read."})
  (def lines (cell-panels/job-detail @{:row job :at 1788508800}))
  (def at (find-index |(= "Prompt" (first $)) lines))
  (check (deep= [["What did you promise and not yet do?" :muted] ["" nil] ["This wake may only read." :muted]]
                (tuple/slice lines (inc at)))
         (string/format "%j" (tuple/slice lines (inc at))))
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"jobs" @[job]})))
  (def model (frame-model 100 30))
  (slash-line model "/cron")
  (def rows (sheet-rows model))
  (check (rows-carry? rows "What did you promise and not yet do?") "the sentence reads whole")
  (check (not (find |(string/find "␊" $) rows)) "no newline glyph")
  (press model :escape))

(deftest "/cron at 100 columns: a long folder is cut by its end on one row, and x remove shows in the keys"
  (def job @{"id" "wake" "name" "wake" "session" "cron-wake" "state" "paused" "fires" 0
             "schedule" @{"kind" "interval" "display" "wake, 15m-4h"} "prompt" "Look around."
             "cwd" "/tmp/claude-0/s/277907002467/scratchpad/agents/r26b/home/work"})
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"jobs" @[job]})))
  (def model (frame-model 100 30))
  (slash-line model "/cron")
  (def rows (sheet-rows model))
  (def at (find-index |(string/find "folder   " $) rows))
  (check at "the folder row")
  (check (string/find "home/work" (rows at)) (string "the folder keeps its end on its row: " (rows at)))
  (check (string/find "…" (rows at)) "cut in the middle, marked")
  (check (string/find "session" (rows (inc at))) (string "no continuation row under the label: " (rows (inc at))))
  (check (rows-carry? rows " x  remove") (string/format "x remove is offered: %j" rows))
  (check (rows-carry? rows " space  resume") "Space names what it does to a paused job")
  (press model :escape))

(deftest "/cron at 60x20: x remove stays in the keys, the list's and the opened record's, before enter run now"
  (def job @{"id" "wake" "name" "wake" "session" "cron-wake" "state" "paused" "fires" 0
             "schedule" @{"kind" "interval" "display" "wake, 15m-4h"} "prompt" "Look around."
             "cwd" "/tmp/claude-0/s/277907002467/scratchpad/agents/r26b/home/work"})
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"jobs" @[job]})))
  (def model (frame-model 60 20))
  (slash-line model "/cron")
  (def rows (sheet-rows model))
  (check (rows-carry? rows " x  remove") (string/format "the list offers x remove: %j" rows))
  (press model :right)
  (def opened (sheet-rows model))
  (check (rows-carry? opened " x  remove") (string/format "the opened record offers x remove: %j" opened))
  (press model :escape)
  (press model :escape))

(deftest "/cron's search field names what it searches, as every picker's does"
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model cron-answer)))
  (def model (frame-model 100 30))
  (slash-line model "/cron")
  (check (rows-carry? (sheet-rows model) "Type to search jobs…") (string/join (sheet-rows model) "\n"))
  (press model :escape)
  # A list sheet that names nothing says the words every picker's field opens with.
  (def s (sheet/open-list-sheet model "Things" @[] (fn [_] []) [["esc" "close"]]))
  (check (rows-carry? (sheet-rows model) "Type to search…") (string/join (sheet-rows model) "\n"))
  (press model :escape))

(deftest "/cron: the wake job, off, offers resume and no run now; on, both"
  (def job @{"id" "wake" "name" "wake" "session" "cron-wake" "state" "paused" "fires" 0 "wake" @{"min" 900}
             "schedule" @{"kind" "interval" "display" "wake, 15m-4h"} "prompt" "Look around."})
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"jobs" @[job]})))
  (def model (frame-model 100 30))
  (slash-line model "/cron")
  (def s (dialog/current model))
  (check (deep= @["resume" "remove" "close"] (map |($ 1) (sheet/sheet-keys s))) (string/format "%q" (sheet/sheet-keys s)))
  (put job "state" "active")
  (check (deep= @["pause" "remove" "run now" "close"] (map |($ 1) (sheet/sheet-keys s))) (string/format "%q" (sheet/sheet-keys s)))
  (press model :escape))

(deftest "/mcp with no servers offers no key that acts on one"
  (slash/set-gateway-commands [{"name" "mcp" "description" "MCP servers"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"enabled" true "servers" @[]})))
  (def model (frame-model))
  (slash-line model "/mcp")
  (def rows (sheet-rows model))
  (check (rows-carry? rows "No servers configured") (string/join rows "\n"))
  (check (deep= @["esc"] (map first (sheet/sheet-keys (dialog/current model)))) (string/format "%q" (sheet/sheet-keys (dialog/current model)))))

(deftest "/cron: with no jobs, a short window explains in whole sentences, or cuts the first with an …"
  (slash/set-gateway-commands [{"name" "cron" "description" "Scheduled jobs"}])
  (set cell-panels/api-call (fn [model method path body then] (then model @{"jobs" @[]})))
  (defn words [w h]
    (def model (frame-model w h))
    (slash-line model "/cron")
    (def rows (map |(string/trim (string/replace-all "▌" "" $)) (sheet-rows model)))
    (def from (find-index |(= "No jobs yet" $) rows))
    (def till (find-index |(string/find "close" $) rows))
    (filter |(not (empty? $)) (array/slice rows (inc from) till)))
  (each [w h] [[40 7] [40 8] [30 9]]
    (def said (words w h))
    (check (string/has-suffix? "inbox”." (last said)) (string/format "%dx%d ends on its first sentence: %q" w h said)))
  (check (string/has-suffix? "remove it." (last (words 40 14))) "both, where they fit")
  (each [w h] [[20 6] [40 14] [40 10] [40 9] [30 8] [30 7] [24 12]]
    (def said (words w h))
    (check (or (empty? said) (string/has-suffix? "." (last said)) (string/has-suffix? "…" (last said)))
           (string/format "%dx%d stops at a sentence's end or an …: %q" w h said)))
  (check (string/has-suffix? "…" (last (words 20 6))) (string/format "20x6 marks the cut: %q" (words 20 6)))
  # The wide sheet's pane, beside the list: 100x7 has the rows of the first alone.
  (each [h second] [[7 false] [8 false] [9 true]]
    (def model (frame-model 100 h))
    (slash-line model "/cron")
    (def rows (sheet-rows model))
    (check (rows-carry? rows "sum up my inbox”.") (string/format "100x%d: the first sentence whole: %q" h rows))
    (check (= second (truthy? (rows-carry? rows "Each job runs")) (truthy? (rows-carry? rows "remove it.")))
           (string/format "100x%d: the second whole or not at all: %q" h rows))))

(finish)
