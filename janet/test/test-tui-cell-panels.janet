# test-tui-cell-panels.janet -- the /mcp and /cron sheets of the full-screen
# TUI over a stubbed control surface: bare /mcp and /cron open them when the
# gateway serves the command, the chosen server or job is laid open, and
# each key moves the registry through the cells' routes.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/sheet)
(import /nodecode/tui/slash)
(import /nodecode/tui/commands)
(import /nodecode/tui/cell-panels)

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
  (if (and d (d :layout)) ((d :layout) 0) @[]))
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
  (check (rows-carry? rows "Cron (2) · 1 active · 1 paused"))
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

(deftest "/cron: the order and marks"
  (def items (cell-panels/job-items cron-answer NOW))
  (check (deep= @["inbox" "flaky"] (map |($ :label) items)))
  (check (deep= ["‖" :muted] ((items 1) :badge)) "paused")
  (check (deep= ["●" :success] ((items 0) :badge)))
  (check (deep= ["!" :danger] (cell-panels/job-mark {"state" "active" "last" {"status" "failed"}}))))

(finish)
