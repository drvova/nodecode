# rpc.janet -- `nodecode rpc`: drive the organism from a program, one
# command a line on stdin, one frame a line on stdout.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./client)
(import ./stdin)

(defn main
  "Attach (or start), subscribe to SESSION (or a fresh one), then pump."
  [store-path session cursor]
  (def [port proc] (client/find-or-start store-path))
  (def conn (client/connect port :client-id "nodecode-rpc"))
  (def sid
    (or session
        (get-in (client/command conn {"type" "create_session" "request" {"cwd" (os/cwd)}}) ["response" "session_id"])))
  ((conn :send) {"type" "client_command"
                 "command" {"type" "set_session_subscriptions"
                            "subscriptions" [(if cursor {"session_id" sid "cursor" cursor} {"session_id" sid})]}})
  (def out-done (ev/chan 1))
  (ev/go (fn []
           (forever
             (def f (try ((conn :recv)) ([e] (eprint "nodecode rpc: reading the gateway: " e) nil)))
             (when (nil? f) (break))
             (print (json/encode f))
             (flush))
           (ev/give out-done :gateway-closed)))
  (def lines (stdin/lines))
  (var code 0)
  (var going true)
  (while going
    (def [_ which v] (ev/select lines out-done))
    (cond
      (= v :gateway-closed) (do (eprint "nodecode rpc: the gateway ended") (set code 1) (set going false))
      (= v :eof) (set going false)
      (not (util/blank? v))
      (let [[ok cmd] (try [true (json/decode v)] ([e] [false (string "invalid JSON: " e)]))]
        (cond
          (not ok) (do (print (json/encode {"sequence" 0 "payload" {"type" "sync_protocol_error" "message" cmd}})) (flush))
          (not (dictionary? cmd)) (do (print (json/encode {"sequence" 0 "payload" {"type" "sync_protocol_error" "message" "a line must be a JSON object"}})) (flush))
          (let [id (or (cmd "command_id") (util/random-id "c-" 10))
                full (merge cmd {"command_id" id "correlation_id" (or (cmd "correlation_id") id)
                                 "session_id" (or (cmd "session_id") sid)})]
            ((conn :send) {"type" "client_command" "command" full}))))))
  # Stop the organism this rpc started; one that was serving keeps running.
  (when proc
    (try (client/command conn {"type" "shutdown"}) ([_] nil))
    (client/wait-ended proc))
  ((conn :close))
  code)
