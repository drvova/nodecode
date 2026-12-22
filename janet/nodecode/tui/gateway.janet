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
# Frames reach the program as {:type :gateway-frame :frame F}.  A lane that
# knows its store walks the reconnect ladder (client.janet) when its stream
# ends -- an update's restart handing the home to the next release, a crash:
# {:type :gateway-lost}, a {:type :status} per rung, then
# {:type :gateway-reattached} on the new connection.  A lane that does not
# ends with {:type :gateway-closed}.

(import ../util)
(import ../paths)
(import ../json)
(import ../client)
(import ../launch-args)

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

(def away "The refusal of what is asked with no connection." "not connected: try again once reconnected")
(def no-answer-yet "What is said of a request not answered in its time." "no answer from the gateway yet: it may still happen")
(def- unheard
  "The words of what got no answer: nothing was looked at, or nobody can say."
  [away "the connection was lost before it answered" no-answer-yet])

(defn unheard?
  "Whether WHY, a refusal's words, is that the gateway did not answer rather
  than its no."
  [why]
  (truthy? (index-of why unheard)))

(defn back-now
  "TEXT, refused while there was no connection, as it reads once there is one
  again: `once reconnected' has come.  Nil for any other text."
  [text]
  (when-let [at (and (bytes? text) (string/find (string/slice away 1) text))
             start (dec at)]
    (string (string/slice text 0 start) (if (= (chr "N") (text start)) "The" "the")
            " gateway was away, and is back: try again" (string/slice text (+ start (length away))))))

(var answer-seconds "How long a command waits for its answer unless its caller says." 30)

(defn await-command
  "Send CMD and wait for its result (the gateway_turn_command_result's
  `result' object), at most SECONDS (default answer-seconds).  With no connection it is
  refused at once, never sent.  Not answered in time it may still be done:
  the refusal carries :late, the channel its result comes on when it does.
  Call from a fiber the reader is not: the reader hands the result over."
  [lane cmd &opt seconds]
  (def id (util/random-id "c-" 10))
  (def ch (ev/chan 1))
  (put (lane :awaiting) id ch)
  (send-command lane (merge cmd {"command_id" id}))
  (if (lane :closed)
    (do (put (lane :awaiting) id nil)
      @{"status" "rejected" "code" "not_connected" "message" away})
    (try (ev/with-deadline (or seconds answer-seconds) (ev/take ch))
      ([_] @{"status" "rejected" "code" "unanswered" :late ch "message" (unheard 2)}))))

(defn api
  "METHOD PATH BODY on LANE's control surface, waited for at most SECONDS
  (60): the decoded answer, or raises the refusal's words.  Blocks its
  fiber, so only ever run off the loop."
  [lane method path body &opt seconds]
  (def r (if lane (await-command lane {"type" "admin" "op" "api" "args" [method path body]} (or seconds 60))
           @{"status" "rejected" "message" "not connected"}))
  (client/admin-value r))

(defn fetch
  "GET PATH from the gateway on PORT, as client/http-raw answers: raises
  `away' when it is refused, or cut before its whole answer came."
  [port path]
  (def [status headers body] (try (client/http-raw port "GET" path) ([_] [0 {} ""])))
  (when (or (= 0 status) (< (length body) (scan-number (get headers "content-length" "0")))) (error away))
  [status headers body])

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

(defn cancel-turn "Cancel TURN-ID of session SID, the lane's unless said." [lane turn-id &opt sid]
  (send-command lane {"type" "cancel_turn" "session_id" (or sid (lane :session-id)) "turn_id" turn-id}))

(def failed-after-seconds
  "How long an outage lasts before the status says the organism cannot be
  reached (the ladder keeps trying)."
  30)

(defn- reattach!
  "Walk the ladder for LANE until an organism serves its store again, its
  rungs said through POST; the lane rides the new connection."
  [lane post]
  (def conn (client/reattach (lane :store-path) :client-id "nodecode-tui"
                             :extra-env {"NODECODE_AUTO_EXIT" "1"}
                             :on-attempt (fn [n elapsed &opt stalled why]
                                           (when (or why (>= n 3))
                                             (post @{:type :status :error-p (or (truthy? why) (>= elapsed failed-after-seconds))
                                                     :text (cond
                                                             why
                                                             (string "the organism does not start: " why " · "
                                                                     (if stalled "restart nodecode once it is mended" "still trying"))
                                                             # No more are started: say how to bring one back.
                                                             stalled
                                                             (string "the organism cannot be reached (" (math/floor elapsed)
                                                                     " s); run `nodecode serve` or restart nodecode")
                                                             (>= elapsed failed-after-seconds)
                                                             (string "the organism cannot be reached (" (math/floor elapsed) " s); still trying")
                                                             (string "reconnecting to the organism (attempt " n ")"))})))))
  (put lane :conn conn)
  (put lane :closed false)
  (post @{:type :gateway-reattached}))

(defn read-loop
  "Read frames until the connection ends, handing awaited results to their
  waiters and every frame to POST (fn [message]); a lane with a store
  reconnects and reads on."
  [lane post]
  (forever
    (def f (try ((get-in lane [:conn :recv])) ([_] nil)))
    (when (nil? f)
      (put lane :closed true)
      # What was asked on it is never answered now: said at once, not after
      # the wait a slow command is given.
      (each id (keys (lane :awaiting))
        (ev/give (get-in lane [:awaiting id])
                 @{"status" "rejected" "code" "connection_lost" "message" (unheard 1)})
        (put (lane :awaiting) id nil))
      (unless (lane :store-path)
        (post @{:type :gateway-closed})
        (break))
      (post @{:type :gateway-lost})
      (reattach! lane post))
    (when (and f (= "gateway_turn_command_result" (get-in f ["payload" "type"])))
      (def r (get-in f ["payload" "result"]))
      (when-let [ch (get (lane :awaiting) (get r "command_id"))]
        (put (lane :awaiting) (get r "command_id") nil)
        (ev/give ch r)))
    (when f (post @{:type :gateway-frame :frame f}))))


(defn- left-path [] (paths/home "left-sessions.json"))

(defn left-sessions
  "Folder -> the session its shell was last left on (what -c opens)."
  []
  (def text (try (slurp (left-path)) ([_] nil)))
  (def m (and text (try (json/decode text) ([_] nil))))
  (if (dictionary? m) m @{}))

(defn left-session "The session the shell in folder CWD was last left on, or nil." [cwd]
  (def sid (get (left-sessions) cwd))
  (when (and (string? sid) (pos? (length sid))) sid))

(defn note-left-session!
  "Record SID as the session the shell in folder CWD was left on."
  [cwd sid]
  (when (and (string? sid) (string? cwd))
    (def m (merge @{} (left-sessions)))
    (put m cwd sid)
    (try (do (util/mkdirp (paths/home)) (spit (left-path) (json/encode m))) ([_] nil))))

(defn attach
  "Find or start the organism serving STORE-PATH, connect, and settle the
  session: SESSION when given, else this folder's newest shell session when
  CONTINUE, else a fresh one -- minted pinned to TARGET when the launch named
  one (launch-args/open-session); a SESSION it holds no session under is
  the lane's :missing, the lane standing on a fresh one.  Returns [lane proc notice refusal],
  REFUSAL why the organism would not run on TARGET."
  [store-path &named session continue target]
  (def [port proc] (client/find-or-start store-path :extra-env {"NODECODE_AUTO_EXIT" "1"}))
  (def conn (client/connect port :client-id "nodecode-tui"))
  (var sid session)
  (var notice nil)
  (var refusal nil)
  # A SESSION-ID the organism holds no session under is no reason to make
  # one under a mistyped word: a fresh session, and the picker says so
  # (upstream's resolve-launch-session).
  (var missing nil)
  (when (and sid (client/unknown-session? port sid))
    (set missing sid)
    (set sid nil))
  (when (and (nil? sid) continue)
    (def r (client/command conn {"type" "list_sessions"}))
    (def all (get-in r ["response" "sessions"] []))
    # The session this folder's shell was last left on, while it stands and
    # a prompt was sent in it; else the newest this folder's shell worked
    # in, never the empty one the last plain launch left.
    (def left (when-let [id (left-session (os/cwd))] (find |(and (= id ($ "session_id")) ($ "prompted")) all)))
    (def ours (filter |(and (= (os/cwd) ($ "cwd")) (index-of ($ "kind") ["client" "shell"])) all))
    (def mine (or left (find |($ "prompted") ours) (first ours)))
    (if mine (set sid (mine "session_id"))
      (set notice "no session was begun in this folder; a fresh one")))
  (when (and (nil? sid) target)
    (def [minted why] (launch-args/open-session port target))
    (set sid minted)
    (set refusal why))
  (unless sid
    (set sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" (os/cwd) "kind" "shell"}})
                     ["response" "session_id"])))
  [(merge-into (make-lane conn sid port) @{:store-path store-path :missing missing}) proc notice refusal])
