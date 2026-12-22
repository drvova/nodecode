# mcp.janet -- `nodecode mcp`: the organism as a Model Context Protocol
# server on stdio (JSON-RPC 2.0, protocol 2024-11-05).  One tool is
# advertised, `evaluate-in-nodecode`, whose argument is a prompt; a call is a
# start_turn on a session this server owns for the life of the pipe, and the
# turn's final assistant message answers it.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./client)
(import ./tui/format)

(def protocol-version "2024-11-05")

(def tool
  {"name" "evaluate-in-nodecode"
   "description" "Ask the running Nodecode organism to do a task with its own model, tools, cells and kept definitions. Returns its final answer."
   "inputSchema" {"type" "object" "properties" {"prompt" {"type" "string" "description" "What to do."}}
                  "required" ["prompt"]}})

(defn- write [obj] (print (json/encode obj)) (flush))
(defn- respond [id result] (write {"jsonrpc" "2.0" "id" id "result" result}))
(defn- respond-error [id code message] (write {"jsonrpc" "2.0" "id" id "error" {"code" code "message" message}}))

(defn- run-prompt [conn sid text]
  (def r (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" text}}))
  (if (= "rejected" (r "status"))
    [(r "message") true]
    (let [tid (get-in r ["response" "turn_id"])]
      (var answer "")
      (var done nil)
      (while (nil? done)
        (def f ((conn :recv)))
        (when (nil? f) (set done [(string "the gateway closed: " answer) true]))
        (when-let [ev (get-in f ["payload" "frame" "event"])]
          (when (= tid (get-in f ["payload" "frame" "turn_id"]))
            (case (ev "type")
              "turn.assistant_message_completed"
              (let [c (get-in ev ["payload" "message" "content"])
                    t (if (string? c) c "")]
                (unless (util/blank? t) (set answer t)))
              # a reply cut short says so to the model that asked for it
              "turn.completed" (let [cut (format/reply-cut-text (get-in ev ["payload" "stop-reason"]))]
                                 (set done [(if cut (string answer "\n\n[" cut "]") answer) false]))
              "turn.failed" (set done [(string "the turn failed: " (get-in ev ["payload" "error"])) true])
              "turn.cancelled" (set done ["the turn was cancelled" true])
              nil))))
      done)))

(defn main [store-path]
  (def [port proc] (client/find-or-start store-path))
  (def conn (client/connect port :client-id "nodecode-mcp"))
  (def sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" (os/cwd) "kind" "mcp"}}) ["response" "session_id"]))
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid "live_only" true}]}})
  (var going true)
  (while going
    (def line (file/read stdin :line))
    (if (nil? line) (set going false)
      (let [[ok msg] (try [true (json/decode (string line))] ([e] [false e]))]
        (cond
          (not ok) (respond-error nil -32700 (string "parse error: " msg))
          (not (dictionary? msg)) (respond-error nil -32600 "invalid request")
          (let [id (msg "id") method (msg "method") params (or (msg "params") {})]
            (case method
              "initialize" (respond id {"protocolVersion" protocol-version
                                        "capabilities" {"tools" {}}
                                        "serverInfo" {"name" "nodecode" "version" "janet"}})
              "notifications/initialized" nil
              "ping" (respond id {})
              "tools/list" (respond id {"tools" [tool]})
              "tools/call"
              (if (not= "evaluate-in-nodecode" (params "name"))
                (respond-error id -32602 (string "no tool " (params "name")))
                (let [ask (get-in params ["arguments" "prompt"])]
                  (if (util/blank? ask)
                    (respond-error id -32602 "arguments.prompt is required")
                    (let [[ok2 r] (try [true (run-prompt conn sid ask)] ([e] [false (string e)]))]
                      (if ok2
                        (respond id {"content" [{"type" "text" "text" (r 0)}] "isError" (r 1)})
                        (respond-error id -32603 r))))))
              "shutdown" (do (respond id {}) (set going false))
              (when id (respond-error id -32601 (string "method not found: " method)))))))))
  (when proc (try (client/command conn {"type" "shutdown"}) ([_] nil)) (client/wait-ended proc))
  ((conn :close))
  0)
