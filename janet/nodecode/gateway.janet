# gateway.janet -- the local server every client attaches to.
#
# SPDX-License-Identifier: MIT
#
# One TCP listener on 127.0.0.1 (an ephemeral port, advertised in the
# store's .owner file) speaks two framings of one protocol:
#   - JSON lines: one JSON object per line each way (rpc, mcp, the shell);
#   - WebSocket (RFC 6455 text frames) when a connection opens with an HTTP
#     upgrade -- the framing the upstream gateway speaks, for browsers.
# The protocol (src/gateway/protocol.schema.json upstream): the server sends
# gateway_connect_challenge; the client answers gateway_connect with the
# nonce and its operator token; the server acks with the accepted scopes.
# Then the client sends client_command frames and receives frames
#   {"sequence" n "session_id" ... "cursor" ... "durable" bool "payload" {...}}.
# Scopes are the permission boundary: sync.read may only subscribe;
# sync.write may run turns.  A guest token (config gateway.guest_tokens)
# connects as untrusted: its sessions evaluate in isolated workers.

(import ./util)
(import ./json)
(import ./store)
(import ./paths)
(import ./config)
(import ./organism)
(import ./turn)
(import ./tasks)
(import ./exec)
(import ./cells)
(import ./provider)
(import ./mailbox)
(import ./websocket)
(import ./checkpoint)
(import ./questions)

(def protocol-version 1)
(def state @{:clients @{} :next-client 0 :server nil :port nil :token nil :stop nil})

(defn operator-token
  "This home's operator token, made on first use (mode 0600)."
  []
  (or (state :token)
      (let [p (paths/token-path)
            t (or (let [x (util/slurp-or p)] (unless (util/blank? x) (util/trim x)))
                  (let [t (util/token 32)]
                    (util/write-atomic p (string t "\n"))
                    (os/chmod p 8r600)
                    t))]
        (put state :token t)
        t)))

# ------------------------------------------------------------- framing

(defn- ws-frame [text] (websocket/encode-frame :text text))

(defn- ws-reader
  "A function returning the next text message from a WebSocket stream, or
  nil. WRITE sends its pongs and its close."
  [stream buf write]
  (def next-message
    (websocket/message-reader (fn [b] (net/read stream 65536 b)) write buf))
  (fn [] (when-let [m (try (next-message) ([_] nil))] (string (m 1)))))

(defn- line-reader [stream buf]
  (fn []
    (var line nil)
    (var eof false)
    (while (and (nil? line) (not eof))
      (if-let [i (string/find "\n" buf)]
        (do (set line (string (buffer/slice buf 0 i)))
          (def rest (buffer/slice buf (inc i)))
          (buffer/clear buf) (buffer/push buf rest))
        (unless (net/read stream 65536 buf) (set eof true))))
    line))

# ------------------------------------------------------------- clients

(defn- enqueue!
  "Queue TEXT for CLIENT's writer. A client that stops reading is dropped
  once gateway.outbox_frames frames wait for it, so it cannot hold the
  organism's memory hostage."
  [client text]
  (def ob (client :outbox))
  (unless (ob :closed)
    (mailbox/post! ob text)
    (when (> (mailbox/depth ob) (config/get-in ["gateway" "outbox_frames"] 10000))
      (tasks/log "gateway: client " (client :id) " fell " (mailbox/depth ob) " frames behind; dropping it")
      (mailbox/close! ob)
      (array/clear (ob :items))
      (try (net/close (client :stream)) ([_] nil)))))

(defn- send! [client payload &opt session-id extra]
  (def frame @{"sequence" (if session-id (let [n (inc (get-in client [:seqs session-id] 0))]
                                           (put-in client [:seqs session-id] n) n) 0)
               "payload" payload})
  (when session-id (put frame "session_id" session-id))
  (when extra (merge-into frame extra))
  (enqueue! client (json/encode frame)))

(defn- send-raw! [client obj] (enqueue! client (json/encode obj)))

(defn- result! [client cmd status &named code message response turn-id]
  (send! client @{"type" "gateway_turn_command_result"
                  "result" @{"command_id" (or (cmd "command_id") "") "correlation_id" (or (cmd "correlation_id") (cmd "command_id") "")
                             "session_id" (or (cmd "session_id") "") "command" (cmd "type")
                             "status" status "code" code "message" (or message status)
                             "response" (or response (when turn-id @{"turn_id" turn-id}))}}))

(defn- replay! [client sid &opt cursor]
  (def st (organism/store))
  (def s (store/session st sid))
  (def head-cursor (store/session-cursor st sid))
  # A resume stands only while the head never moved since the cursor: a move
  # takes turns off the chain, and then the whole replay comes instead.
  (def resume (and cursor (<= cursor head-cursor) (> cursor 0)
                   (<= (checkpoint/head-stamp st sid) cursor)))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def events (filter |(and (not (checkpoint/replay-suppressed ($ "type")))
                            (checkpoint/turn-visible? ($ "turn_id") visible))
                      (store/session-events st sid (if resume cursor 0))))
  (def payload @{"type" "session_stream_resumed" "session_id" sid
                 "accumulated_frames" (map store/accumulated-frame events)
                 "admission_state" (if (turn/running-turn sid) "active" "ready")
                 "replay_chunk_index" 0 "replay_chunk_final" true})
  (when (and s (s "title")) (put payload "title" (s "title")))
  (when resume (put payload "resumed_after" cursor))
  (send! client payload sid @{"cursor" head-cursor}))

(defn- may-touch?
  "Whether CLIENT may read or drive session SID. A guest reaches only the
  sessions its own token created; the operator reaches every session."
  [client sid]
  (def s (and sid (store/session (organism/store) sid)))
  (and s (or (not (client :untrusted)) (= (client :owner) (s "owner")))))

(defn- subscribe! [client subs &opt answers]
  (put client :subs @{})
  # A client that says it answers questions is sent the open ones at once, so
  # one that reattached mid-question still shows it (questions.janet).
  (put client :answers (truthy? answers))
  (when answers (send! client (questions/questions-payload)))
  (each s subs
    (def sid (if (string? s) s (s "session_id")))
    (def st (organism/store))
    (if (may-touch? client sid)
      (do
        (put-in client [:subs sid] true)
        (unless (and (dictionary? s) (s "live_only"))
          (replay! client sid (when (dictionary? s) (s "cursor")))))
      (send! client @{"type" "sync_protocol_error" "message" (string "no session " sid)}))))

(defn- can-write? [client] (index-of "sync.write" (client :scopes)))

(defn- create-session [client cwd &opt kind]
  (if (client :untrusted)
    # A guest works in a folder of its own, never one it names.
    (let [d (paths/home "guests" (string/slice (client :owner) 6 18))]
      (util/mkdirp d)
      (turn/new-session :cwd d :kind "guest" :owner (client :owner)))
    (turn/new-session :cwd cwd :kind (or kind "client"))))

(defn- ensure-session [client cmd]
  (def sid (cmd "session_id"))
  (cond
    (and sid (may-touch? client sid)) sid
    sid nil
    (create-session client (get-in cmd ["request" "cwd"]))))

(defn- handle-command [client cmd]
  (def kind (cmd "type"))
  (cond
    (or (not (string? kind)) (empty? kind))
    (send! client @{"type" "sync_protocol_error" "message" "type must be a non-empty string"})
    (= kind "set_session_subscriptions")
    (if (indexed? (cmd "subscriptions")) (subscribe! client (cmd "subscriptions") (cmd "answers"))
      (send! client @{"type" "sync_protocol_error" "message" "subscriptions must be an array"}))
    (= kind "get_state")
    (let [sid (cmd "session_id")]
      (if (may-touch? client sid)
        (result! client cmd "accepted" :response (turn/state-of sid))
        (result! client cmd "rejected" :code "no_session" :message (string "no session " sid))))
    (and (client :untrusted) (index-of kind ["admin" "shutdown" "run_command" "interrupt_exec" "organism_report"]))
    (result! client cmd "rejected" :code "scope" :message "a guest connection may not administer the organism")
    (and (not (can-write? client)) (index-of kind ["answer_question" "start_turn" "steer_turn" "cancel_turn" "withdraw_prompt" "interrupt_exec" "navigate_checkpoint" "create_session" "run_command" "admin" "shutdown"]))
    (result! client cmd "rejected" :code "scope" :message "this connection may read, not write")
    (and (client :untrusted) (index-of kind ["steer_turn" "cancel_turn" "withdraw_prompt" "navigate_checkpoint"])
         (not (may-touch? client (cmd "session_id"))))
    (result! client cmd "rejected" :code "no_session" :message (string "no session " (cmd "session_id")))
    (= kind "answer_question")
    # The question card's gesture: one of the choices ask-operator offered,
    # for the question its session's turn waits on.  The first answer wins.
    (let [sid (cmd "session_id") qid (cmd "question_id") answer (cmd "answer")]
      (cond
        (not (and sid qid answer))
        (result! client cmd "rejected" :code "invalid_request" :message "session_id, question_id and answer are required")
        (and (client :untrusted) (not (may-touch? client sid)))
        (result! client cmd "rejected" :code "no_session" :message (string "no session " sid))
        (let [outcome (questions/answer sid qid answer)]
          (if (= outcome :ok)
            (result! client cmd "accepted" :code "ok" :message "answered")
            (result! client cmd "rejected" :code (questions/refusal-code outcome)
                     :message (questions/refusal-messages outcome))))))
    (= kind "create_session")
    (let [sid (create-session client (get-in cmd ["request" "cwd"]) (get-in cmd ["request" "kind"]))]
      (result! client (merge cmd {"session_id" sid}) "accepted" :response @{"session_id" sid}))
    (= kind "start_turn")
    (let [req (cmd "request")]
      (cond
        (not (dictionary? req)) (result! client cmd "rejected" :code "bad_request" :message "request must be an object")
        (and (util/blank? (req "prompt")) (empty? (or (req "content") [])))
        (result! client cmd "rejected" :code "bad_request" :message "request needs a prompt or content")
        (let [sid (ensure-session client cmd)]
          (if (nil? sid)
            (result! client cmd "rejected" :code "no_session" :message (string "no session " (cmd "session_id")))
            (let [target (tabseq [k :in ["provider" "model" "effort"] :when (req k)] k (req k))
                  r (turn/submit sid (turn/content-of req) :command-id (cmd "command_id")
                                 :target (unless (empty? target) target)
                                 :no-keep (client :untrusted))]
              (result! client (merge cmd {"session_id" sid}) (r :status) :message (if (= "queued" (r :status)) "turn queued" "turn admitted")
                       :response @{"turn_id" (r :turn_id) "queue_depth" (r :queue_depth)}))))))
    (= kind "steer_turn")
    (let [req (or (cmd "request") {})
          sid (cmd "session_id")]
      (if (or (nil? sid) (nil? (req "expected_turn_id")) (util/blank? (req "prompt")))
        (result! client cmd "rejected" :code "bad_request" :message "session_id, expected_turn_id, and non-empty prompt are required")
        (let [r (turn/steer sid (req "expected_turn_id") (turn/content-of req) :command-id (cmd "command_id"))]
          (result! client cmd (r :status) :code (r :code) :message (or (r :message) "steer accepted") :turn-id (r :turn_id)))))
    (= kind "cancel_turn")
    (let [r (turn/cancel (cmd "session_id") (cmd "turn_id") :retract (cmd "retract"))]
      (result! client cmd (r :status) :code (r :code) :message (or (r :message) "cancel requested") :turn-id (r :turn_id)))
    (= kind "withdraw_prompt")
    (let [r (turn/withdraw (cmd "session_id") (cmd "prompt_id"))]
      (result! client cmd (r :status) :code (r :code) :message (or (r :message) "withdrawn")))
    (= kind "interrupt_exec")
    (if (exec/interrupt (cmd "exec_id"))
      (result! client cmd "accepted" :message "interrupted")
      (result! client cmd "rejected" :code "no_exec" :message (string "no running eval " (cmd "exec_id"))))
    (= kind "navigate_checkpoint")
    (let [sid (cmd "session_id")]
      (cond
        (nil? sid) (result! client cmd "rejected" :code "invalid_request" :message "session_id is required")
        (not (get-in client [:subs sid]))
        (result! client cmd "rejected" :code "not_subscribed" :message "subscribe to the session before navigating")
        (let [r (turn/navigate sid cmd)]
          (result! client cmd (r :status) :code (if (= "ok" (r :code)) nil (r :code))
                   :message (r :message) :response (r :response)))))
    (= kind "list_sessions")
    (result! client cmd "accepted"
             :response @{"sessions" (seq [s :in (take 200 (filter |(may-touch? client ($ :id)) (store/sessions (organism/store))))]
                                      @{"session_id" (s :id) "title" (s "title") "cwd" (s "cwd")
                                        "kind" (s "kind") "created_at" (s :created-at)
                                        "cursor" (last (s :seqs))})})
    (= kind "list_models")
    (result! client cmd "accepted"
             :response @{"models" (seq [[p spec] :in (sort (pairs (provider/providers)))
                                        m :in (or (get spec "models") [])
                                        :let [id (if (dictionary? m) (m "id") m)]
                                        :when (string? id)]
                                    @{"provider" p "model" id "name" (or (when (dictionary? m) (m "name")) id)})})
    (= kind "list_commands")
    (result! client cmd "accepted"
             :response @{"commands" (seq [[n c] :in (sort (pairs (cells/state :commands)))]
                                      @{"name" (string "/" n) "description" (or (c :description) "")})})
    (= kind "run_command")
    (let [[ok v] (try [true (cells/run-command (cmd "name") (cmd "args") (cmd "session_id"))] ([e] [false (string e)]))]
      (result! client cmd (if ok "accepted" "rejected") :message (string v)))
    (= kind "admin")
    (if-let [f (state :admin)]
      (let [[ok v] (try [true (f (cmd "op") (or (cmd "args") []))] ([e] [false (string e)]))]
        (if ok (result! client cmd "accepted" :message (if (string? v) v (string/format "%m" v))
                        :response @{"value" (if (string? v) v (string/format "%m" v))})
          (result! client cmd "rejected" :code "admin" :message v)))
      (result! client cmd "rejected" :code "admin" :message "no admin handler"))
    (= kind "organism_report")
    (result! client cmd "accepted"
             :response @{"version" organism/version "cells" (cells/report) "pid" (os/getpid)
                         "tasks" (length (tasks/running)) "cursor" (store/cursor (organism/store))
                         "boot" (organism/state :boot)})
    (= kind "shutdown")
    (do (result! client cmd "accepted" :message "stopping")
      (when-let [f (state :stop)] (ev/go (fn [] (ev/sleep 0.05) (f)))))
    (send! client @{"type" "sync_protocol_error" "message" (string "unknown command type " kind)})))

(defn- handle-message [client text]
  (def [ok msg] (try [true (json/decode text)] ([e] [false (string "invalid JSON: " e)])))
  (cond
    (not ok) (send! client @{"type" "sync_protocol_error" "message" msg})
    (not (dictionary? msg)) (send! client @{"type" "sync_protocol_error" "message" "a frame must be an object"})
    (not (client :authed))
    (if (and (= "gateway_connect" (msg "type")) (= (msg "challenge_nonce") (client :nonce)))
      (let [token (get-in msg ["auth" "operator_token"])
            guests (or (config/get-in ["gateway" "guest_tokens"]) [])]
        (cond
          (= token (operator-token))
          (do (put client :authed true)
            (put client :scopes (or (msg "requested_scopes") ["sync.read" "sync.write"]))
            (put client :info (msg "client"))
            (send-raw! client {"type" "gateway_connect_ack" "protocol_version" protocol-version
                               "accepted_scopes" (client :scopes) "version" organism/version}))
          (and token (index-of token guests))
          (do (put client :authed true) (put client :untrusted true)
            (put client :owner (string "guest:" (util/sha256-hex token)))
            (put client :scopes (filter |(index-of $ ["sync.read" "sync.write"]) (or (msg "requested_scopes") ["sync.read"])))
            (send-raw! client {"type" "gateway_connect_ack" "protocol_version" protocol-version
                               "accepted_scopes" (client :scopes) "version" organism/version "untrusted" true}))
          (do (send-raw! client {"type" "gateway_connect_rejected" "reason" "bad operator token"})
            (put client :closing true))))
      (do (send-raw! client {"type" "gateway_connect_rejected" "reason" "expected gateway_connect with the challenge nonce"})
        (put client :closing true)))
    (= "client_command" (msg "type"))
    (if (dictionary? (msg "command")) (handle-command client (msg "command"))
      (send! client @{"type" "sync_protocol_error" "message" "command must be an object"}))
    (handle-command client msg)))

# ------------------------------------------------------------ http routes

(defn- http-error [status code message] [status @{"error" @{"code" code "message" message}}])

(defn- http-route
  "Answer one plain HTTP GET, HEAD its request head: [status body]. The
  session routes take the operator's Bearer token: GET
  /api/gateway/sessions/<id>/checkpoints[?limit=N], the tree picker's
  listing, and .../checkpoints/<checkpoint-id>/files, the paths restoring
  that checkpoint would touch. Any other path answers who serves here."
  [head]
  (def lines (string/split "\r\n" head))
  (def target (get (string/split " " (first lines)) 1 "/"))
  (def q (string/find "?" target))
  (def path (if q (string/slice target 0 q) target))
  (def query (if q (filter |(not (empty? $)) (string/split "&" (string/slice target (inc q)))) []))
  (def headers (tabseq [l :in (slice lines 1) :let [i (string/find ":" l)] :when i]
                 (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i)))))
  (def parts (filter |(not (empty? $)) (string/split "/" path)))
  (cond
    (not (and (>= (length parts) 4) (= ["api" "gateway" "sessions"] (tuple ;(slice parts 0 3)))))
    [200 @{"organism" "nodecode" "version" organism/version "pid" (os/getpid)}]
    (not= (headers "authorization") (string "Bearer " (operator-token)))
    (http-error 401 "operator_auth_failed" "valid Bearer token required")
    (let [st (organism/store)
          sid (parts 3)
          sub (slice parts 4)]
      (cond
        (nil? (store/session st sid)) (http-error 404 "unknown_session" "session does not exist")
        (= sub ["checkpoints"])
        (let [pairs (map |(let [i (string/find "=" $)] (if i [(string/slice $ 0 i) (string/slice $ (inc i))] [$ nil])) query)
              limit-text (get (find |(= "limit" ($ 0)) pairs) 1)
              limit (when limit-text (scan-number limit-text))]
          (if (or (some |(not= "limit" ($ 0)) pairs)
                  (and limit-text (not (and (int? limit) (pos? limit)))))
            (http-error 400 "invalid_request" "limit must be a single positive integer")
            [200 (checkpoint/listing-json st sid limit)]))
        (and (= 3 (length sub)) (= "checkpoints" (sub 0)) (= "files" (sub 2)))
        (let [[files known] (checkpoint/checkpoint-changed-files st sid (sub 1))]
          (if known
            [200 @{"session_id" sid "checkpoint_id" (sub 1) "files" files}]
            (http-error 404 "unknown_checkpoint" "checkpoint does not exist")))
        (http-error 404 "not_found" "no such route")))))

(defn- serve-client [stream]
  (def id (++ (state :next-client)))
  (def buf @"")
  # Sniff the first bytes: a browser opens with an HTTP upgrade at once; a
  # JSON-lines client says nothing until it is challenged.
  (try (net/read stream 65536 buf 0.25) ([_] nil))
  (def ws (string/has-prefix? "GET " buf))
  (var http-only false)    # a plain GET: answered and closed, no session
  (when ws
    (while (not (string/find "\r\n\r\n" buf)) (unless (net/read stream 65536 buf) (break)))
    (def head (string (buffer/slice buf 0 (or (string/find "\r\n\r\n" buf) 0))))
    (var key nil)
    (each l (string/split "\r\n" head)
      (when-let [i (string/find ":" l)]
        (when (= "sec-websocket-key" (string/ascii-lower (string/trim (string/slice l 0 i))))
          (set key (string/trim (string/slice l (inc i)))))))
    (if (nil? key)
      (let [[status body] (http-route head)]
        (net/write stream (string "HTTP/1.1 " status (if (= status 200) " OK" " Error")
                                  "\r\ncontent-type: application/json\r\nconnection: close\r\n\r\n"
                                  (json/encode body)))
        (net/close stream)
        (set http-only true))
      (do
        (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                                  "Sec-WebSocket-Accept: " (websocket/accept-key key) "\r\n\r\n"))
        (def rest (buffer/slice buf (+ 4 (string/find "\r\n\r\n" buf))))
        (buffer/clear buf) (buffer/push buf rest))))
  (unless http-only
    (def client @{:id id :stream stream :ws ws :nonce (util/token 12) :authed false
                  :scopes [] :subs @{} :seqs @{} :outbox (mailbox/new)})
    (put-in state [:clients id] client)
    # The writer and the WebSocket reader (its pongs, its close) take turns:
    # two fibers writing one stream at once lose a write.
    (def write-token (ev/chan 1))
    (ev/give write-token true)
    (defn write [bytes]
      (ev/take write-token)
      (defer (ev/give write-token true)
        (net/write stream bytes)
        # Frames are small: send each now, not after a delayed ACK.
        (net/flush stream)))
    (def writer
      (ev/go (fn []
               (var going true)
               (while going
                 (def text (mailbox/take! (client :outbox)))
                 (if (nil? text)
                   (set going false)
                   (unless (try (do (write (if ws (ws-frame text) (string text "\n"))) true)
                             ([_] false))
                     (set going false)))))))
    (send-raw! client {"type" "gateway_connect_challenge" "challenge_nonce" (client :nonce)
                       "protocol" {"min" 1 "max" 1}})
    (def next-message (if ws (ws-reader stream buf write) (line-reader stream buf)))
    (defer (do (put-in state [:clients id] nil)
             (mailbox/close! (client :outbox))
             (try (net/close stream) ([_] nil)))
      (var going true)
      (while going
        (def text (next-message))
        (cond
          (nil? text) (set going false)
          (util/blank? text) nil
          (do (handle-message client text)
            (when (client :closing) (ev/sleep 0.05) (set going false))))))))

# ------------------------------------------------------------- fan-out

(defn- on-fact [ev]
  (def sid (ev "session_id"))
  (cond
    (checkpoint/replay-suppressed (ev "type")) nil
    (nil? sid)
    (eachp [_ c] (state :clients)
      (when (c :authed) (send! c @{"type" "organism.activity" "event" (store/accumulated-frame ev)})))
    (eachp [_ c] (state :clients)
      (when (get-in c [:subs sid])
        (send! c @{"type" "session_stream_event" "frame" (store/accumulated-frame ev)} sid
               @{"cursor" (ev "seq") "durable" true})))))

(defn- on-live [payload sid]
  (eachp [_ c] (state :clients)
    (cond
      (nil? sid) (when (c :authed) (send! c payload))
      (get-in c [:subs sid]) (send! c payload sid))))

(defn answering-count
  "How many authenticated clients said they answer questions."
  []
  (count |(and ($ :authed) ($ :answers) (not (get-in $ [:outbox :closed]))) (values (state :clients))))

(defn- publish-board
  "PAYLOAD, the organism.questions board, to every answering client."
  [payload]
  (eachp [_ c] (state :clients)
    (when (and (c :authed) (c :answers)) (send! c payload))))

(defn start
  "Listen on 127.0.0.1 and serve clients. Returns the port."
  [&named port on-stop]
  (operator-token)
  (def server (net/listen (or (config/get-in ["gateway" "host"]) "127.0.0.1") (or port 0)))
  (def [_ p] (net/localname server))
  (put state :server server)
  (put state :port p)
  (put state :stop on-stop)
  (store/listen (organism/store) on-fact)
  (put questions/state :answering answering-count)
  (put questions/state :publish publish-board)
  (organism/on-live on-live)
  (tasks/spawn "gateway accept" (fn [] (net/accept-loop server (fn [s] (try (serve-client s) ([e] (tasks/log "client: " e)))))))
  p)

(defn stop []
  (when-let [s (state :server)] (net/close s) (put state :server nil))
  (eachp [_ c] (state :clients) (try (net/close (c :stream)) ([_] nil))))

(defn attached-count [] (length (filter |($ :authed) (values (state :clients)))))
