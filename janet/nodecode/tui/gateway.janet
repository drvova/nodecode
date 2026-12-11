# gateway.janet -- the TUI's gateway lane: one authenticated connection to
# the organism, a reader fiber turning its frames into program messages,
# and the client commands the shell sends.
#
# SPDX-License-Identifier: MIT
#
# The Janet counterpart of upstream's src/client/ gateway lane, reduced to
# what the core TUI drives: attach (create, continue or resume a session),
# subscribe, start_turn, steer_turn, cancel_turn, and an awaited command for
# the slash handlers.  The wire is client.janet's NDJSON protocol.
#
# Frames reach the program as {:type :gateway-frame :frame F}; the end of
# the connection as {:type :gateway-closed}.

(import ../util)
(import ../client)

(defn make-lane
  "A lane over CONN (client/connect's answer) for SESSION-ID on PORT."
  [conn session-id port]
  @{:conn conn :session-id session-id :port port :awaiting @{} :closed false})

(defn send-command
  "Send CMD (a table with \"type\") for the lane's session; returns its id."
  [lane cmd]
  (def id (or (get cmd "command_id") (util/random-id "c-" 10)))
  (def full (merge {"session_id" (lane :session-id)} cmd {"command_id" id "correlation_id" id}))
  (unless (lane :closed)
    (try ((get-in lane [:conn :send]) {"type" "client_command" "command" full})
      ([_] (put lane :closed true))))
  id)

(defn await-command
  "Send CMD and wait for its result (the gateway_turn_command_result's
  `result' object), at most SECONDS (default 30).  Call from a fiber the
  reader is not: the reader hands the result over."
  [lane cmd &opt seconds]
  (def id (util/random-id "c-" 10))
  (def ch (ev/chan 1))
  (put (lane :awaiting) id ch)
  (send-command lane (merge cmd {"command_id" id}))
  (defer (put (lane :awaiting) id nil)
    (try (ev/with-deadline (or seconds 30) (ev/take ch))
      ([_] @{"status" "rejected" "message" "the gateway did not answer"}))))

(defn subscribe "Subscribe the connection to the lane's session." [lane]
  (unless (lane :closed)
    (try ((get-in lane [:conn :send])
           {"type" "client_command"
            # The TUI shows the organism's questions and takes their answers.
            "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" (lane :session-id)}]
                       "answers" true}})
      ([_] (put lane :closed true)))))

(defn start-turn "Start a turn on TEXT; the command id." [lane text]
  (send-command lane {"type" "start_turn" "request" {"prompt" text}}))

(defn steer-turn "Steer TURN-ID with TEXT; the command id." [lane text turn-id]
  (send-command lane {"type" "steer_turn" "request" {"prompt" text "expected_turn_id" turn-id}}))

(defn cancel-turn "Cancel TURN-ID." [lane turn-id]
  (send-command lane {"type" "cancel_turn" "turn_id" turn-id}))

(defn read-loop
  "Read frames until the connection ends, handing awaited results to their
  waiters and every frame to POST (fn [message])."
  [lane post]
  (def recv (get-in lane [:conn :recv]))
  (forever
    (def f (try (recv) ([_] nil)))
    (when (nil? f)
      (put lane :closed true)
      (post @{:type :gateway-closed})
      (break))
    (when (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
      (def r (get-in f ["payload" "result"]))
      (when-let [ch (get (lane :awaiting) (get r "command_id"))]
        (put (lane :awaiting) (get r "command_id") nil)
        (ev/give ch r)))
    (post @{:type :gateway-frame :frame f})))

(defn attach
  "Find or start the organism serving STORE-PATH, connect, and settle the
  session: SESSION when given, else this folder's newest shell session when
  CONTINUE, else a fresh one.  Returns [lane proc notice]."
  [store-path &named session continue]
  (def [port proc] (client/find-or-start store-path :extra-env {"NODECODE_AUTO_EXIT" "1"}))
  (def conn (client/connect port :client-id "nodecode-tui"))
  (var sid session)
  (var notice nil)
  (when (and (nil? sid) continue)
    (def r (client/command conn {"type" "list_sessions"}))
    (def mine (find |(and (= (os/cwd) ($ "cwd")) (index-of ($ "kind") ["client" "shell"]))
                    (get-in r ["response" "sessions"] [])))
    (if mine (set sid (mine "session_id"))
      (set notice "no session was begun in this folder; a fresh one")))
  (unless sid
    (set sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" (os/cwd) "kind" "shell"}})
                     ["response" "session_id"])))
  [(make-lane conn sid port) proc notice])
