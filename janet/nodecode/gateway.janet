# gateway.janet -- the local server every client attaches to.
#
# SPDX-License-Identifier: MIT
#
# One TCP listener on 127.0.0.1 (an ephemeral port, advertised in the
# store's .owner file) speaks two framings of one protocol, and HTTP:
#   - JSON lines: one JSON object per line each way (rpc, mcp, the shell);
#   - WebSocket (RFC 6455 text frames) when a connection opens with an HTTP
#     upgrade -- the framing the upstream gateway speaks, for browsers;
#   - HTTP/1.1 requests (keep-alive, bodies by content-length): the
#     gateway's routes (`route`, upstream's define-gateway-route; api.janet
#     declares them, put here the first time the gateway is asked:
#     `ensure-routes!`), /healthz, and the routes cells declare (:route).
# Every request must name 127.0.0.1 or localhost as its Host (a page on
# another name that resolves here -- DNS rebinding -- is refused), and an
# upgrade a page opens must come from the page's own origin.  Every route
# but /healthz and a cell's public ones takes the operator's Bearer token;
# an upgrade that carries it is the operator at the door, and its
# gateway_connect needs no token of its own (the link cell's bridge).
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
(import ./client)
(import ./notify)
(import ./organism)
(import ./turn)
(import ./tasks)
(import ./exec)
(import ./execs)
(import ./cells)
(import ./provider)
(import ./mailbox)
(import ./websocket)
(import ./checkpoint)
(import ./context)
(import ./rows)
(import ./questions)
(import ./fork)
(import ./slot)

(def protocol-version 1)
(def state @{:clients @{} :next-client 0 :server nil :port nil :token nil :stop nil
             :routes @{}       # path or session op -> (fn [request & args]), api.janet's
             :running @{}      # session id -> the ISO stamp its running turn started at
             :standby @{}})    # session id -> what a minted, not yet spoken-in session names

# api.janet's routes (with control.janet's and backup.janet's) and its
# headless slash commands.  The built executable carries that module packed
# (slot.janet) and puts it on the gateway the first time the gateway is
# asked -- an HTTP request, an in-process `api` call, an rpc client listing
# or running a command -- so a launch that never asks (every client
# command, the organism before anything reads it) never unpacks it.
(def- api-slot (slot/declare "./api" ['install! 'index-slash]))

(defn ensure-routes!
  "Put api.janet's routes and headless commands on the gateway, once."
  []
  (unless (state :routes-installed)
    ((slot/resolve api-slot 'install!))
    (put state :routes-installed true)))

# The index's command, ahead of every cell's: the composer's `$' opens the
# first command that names it (upstream registers it as the gateway
# serves).  It stands from the start -- a channel's room lists and runs the
# commands without asking the gateway -- and reaches api.janet's when run.
(put-in cells/state [:commands "index"]
        (cells/command-entry "index" (fn index-slash [args sid] ((slot/resolve api-slot 'index-slash) args sid))
                             "What you keep: the meter, the picker, a search through it, a fresh pin"
                             [:trigger "$" :args "[TEXT|reload]"]))

(defn operator-token
  "The operator token, resolved once as upstream's boot does: the
  environment's, the operator-token file's, the shared config's
  gateway.operator_token (client/operator-token), else one minted into this
  home's operator-token (mode 0600) for every local surface to share."
  []
  (or (state :token)
      (let [t (or (client/operator-token)
                  (let [p (paths/token-path)
                        t (util/token 32)]
                    (util/write-atomic p (string t "\n"))
                    (util/owner-only! p 8r600)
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
                             "response" (or response (when turn-id @{"turn_id" turn-id}))}}
         # Outside the session's sequence (0), the session named beside it as
         # upstream's encode-command-result does.
         nil (when (and (string? (cmd "session_id")) (not (empty? (cmd "session_id"))))
               @{"session_id" (cmd "session_id")})))

(def unstreamed
  "Facts kept as evidence only: neither streamed nor replayed (upstream's
  turn.provider_request, and its session.title, which this port names
  session.titled -- a rename reaches clients as the live session_titled)."
  {"turn.provider_request" true "session.titled" true})

(defn streamed? [kind] (not (or (checkpoint/replay-suppressed kind) (unstreamed kind))))

(def replay-chunk-bytes
  "The most frame bytes one replay chunk carries: upstream's
  +max-sync-frame-bytes+ (16 MiB) less room for the envelope."
  (- 16777216 65536))

(defn shown-events
  "SID's facts of the kinds KEEP? takes, as a transcript from the start
  shows them: those its head's chain carries, a fork's inherited turns
  ahead of its own. A fork still standing by (no prompt yet) shows its
  parent's up to the turn it forks at and the evictions it carries, as it
  will once its first prompt makes it durable."
  [sid keep?]
  (def st (organism/store))
  (def sb (and (nil? (store/session st sid)) (get-in state [:standby sid])))
  (if (and sb (sb :parent) (sb :anchor))
    (let [cut (checkpoint/turn-end-log-position st (sb :parent) (sb :anchor))]
      # And the evictions its parent made since, as it will carry them.
      [;(filter |(<= ($ "seq") cut) (shown-events (sb :parent) keep?))
       ;(filter |(keep? ($ "type")) (context/carried-evictions st (sb :parent) (sb :anchor) cut (sb :seen)))])
    (let [[visible _] (checkpoint/visible-turn-set st sid)]
      (filter |(and (keep? ($ "type")) (checkpoint/turn-visible? ($ "turn_id") visible))
              (checkpoint/composed-events st sid)))))

(defn naming-events
  "SID's own prompts, which its name and the sessions list's search are read from: a
  fork's only those its head's chain holds, so a fork whose own prompts were
  all undone goes back to `Fork of' its parent and is not found by them.  A
  session begun on its own keeps the name its first prompt gave it, as its
  header does after a rewind to the start."
  [sid]
  (def st (organism/store))
  (def events (store/session-events-of-type st sid "turn.input_committed"))
  (if (get (store/session st sid) "anchor-turn-id")
    (let [[visible _] (checkpoint/visible-turn-set st sid)]
      (filter |(checkpoint/turn-visible? ($ "turn_id") visible) events))
    events))

(defn shown-name
  "The name SID goes by: its title, else its first prompt's first line
  (at most 64 characters, a fork's first its head's chain holds); standing
  by, the name kept for its first prompt; else a fork's `Fork of' its
  parent's name, whole, as its header says (the 64 characters bound a
  name typed or asked, not one made from the parent's); else \"\"."
  [sid]
  (def st (organism/store))
  (def s (store/session st sid))
  (def sb (get-in state [:standby sid]))
  (or (get s "title")
      (when-let [p (store/first-prompt-line (naming-events sid))] (first (util/clip-words p 64)))
      (when sb (sb :title))
      (when-let [parent (cond sb (sb :parent) (get s "anchor-turn-id") (s "parent"))]
        (def p (shown-name parent))
        (unless (empty? p) (string "Fork of " p)))
      ""))

(defn- forked-from
  "The session SID's history is inherited from, as a replay names it --
  {\"session_id\" \"title\" \"turn_id\" \"turns\"}, the last two the turn it
  was forked after and that turn's number in /tree -- or nil for a session
  that began on its own."
  [sid]
  (def st (organism/store))
  (def s (store/session st sid))
  (def sb (get-in state [:standby sid]))
  (def [parent anchor] (cond (and s (s "anchor-turn-id")) [(s "parent") (s "anchor-turn-id")]
                             (and (nil? s) sb (sb :anchor)) [(sb :parent) (sb :anchor)]
                             [nil nil]))
  (when parent
    @{"session_id" parent "title" (shown-name parent)
      "turn_id" anchor "turns" (checkpoint/turn-number st parent anchor)}))

(defn- replay! [client sid &opt cursor]
  (def st (organism/store))
  (def s (store/session st sid))
  (def sb (get-in state [:standby sid]))
  (def head-cursor (store/session-cursor st sid))
  # A resume stands only while the head never moved since the cursor: a move
  # takes turns off the chain, and then the whole replay comes instead.
  (def resume (and cursor (<= cursor head-cursor) (> cursor 0)
                   (<= (checkpoint/head-stamp st sid) cursor)))
  # From the start, a fork's inherited turns come ahead of its own (the
  # fork's own log holds none of them); a resume is its own log's since.
  (def events (if resume
                (let [[visible _] (checkpoint/visible-turn-set st sid)]
                  (filter |(and (streamed? ($ "type")) (checkpoint/turn-visible? ($ "turn_id") visible))
                          (store/session-events st sid cursor)))
                (shown-events sid streamed?)))
  # Chunked as upstream bounds a sync frame (16 MiB): every chunk carries
  # the one sequence, the last alone the cursor.
  (def frames (map store/accumulated-frame events))
  (def chunks @[@[]])
  (var size 0)
  (each f frames
    (def n (+ 1 (length (json/encode f))))
    (when (and (not (empty? (last chunks))) (> (+ size n) replay-chunk-bytes))
      (array/push chunks @[])
      (set size 0))
    (array/push (last chunks) f)
    (+= size n))
  (def sequence (let [n (inc (get-in client [:seqs sid] 0))] (put-in client [:seqs sid] n) n))
  (eachp [i chunk] chunks
    (def final (= i (dec (length chunks))))
    (def payload @{"type" "session_stream_resumed" "session_id" sid
                   "accumulated_frames" chunk
                   "admission_state" (if (turn/running-turn sid) "active" "ready")
                   "replay_chunk_index" i "replay_chunk_final" final})
    (when-let [title (if s (s "title") (get sb :title))] (put payload "title" title))
    (when (and s (string? (s "cwd"))) (put payload "cwd" (s "cwd")))
    # A fork's inherited frames carry its parent's session id: the shell
    # marks where they end and names what they came from.
    (unless resume (when-let [from (forked-from sid)] (put payload "forked_from" from)))
    (when resume (put payload "resumed_after" cursor))
    # What the session spent is its own rounds', not the replay's: those
    # on turns off its chain count, a fork's parent's do not.
    (when final (put payload "session_usage" (store/session-spend st sid)))
    # A head rewound to the start replays no turn, as a new session does:
    # said, with the name it goes by, so the shell tells the two apart.
    (when (and final (checkpoint/rewound-to-start? st sid)) (put payload "rewound_to_start" @{"name" (shown-name sid)}))
    # What was typed and still waits is in no fact a replay carries.
    (when final (put payload "pending_prompts" (turn/pending-prompts sid)))
    (def frame @{"sequence" sequence "payload" payload "session_id" sid})
    (when final (put frame "cursor" head-cursor))
    (enqueue! client (json/encode frame))))

(defn- may-touch?
  "Whether CLIENT may read or drive session SID. A guest reaches only the
  sessions its own token created; the operator reaches every session, and
  those minted and standing by."
  [client sid]
  (def s (and sid (store/session (organism/store) sid)))
  (if s
    (or (not (client :untrusted)) (= (client :owner) (s "owner")))
    (and sid (not (client :untrusted)) (truthy? (get-in state [:standby sid])))))

# ---------------------------------------------------------------- rows

(defn- send-rows!
  "Send CLIENT what changed in its rows of SID, at most 30 frames a second:
  a stream coalesces behind a client that reads slower than it arrives."
  [client sid]
  (def view (get-in client [:rows sid]))
  (when (and view (not (view :pending)))
    (put view :pending true)
    (ev/spawn
      (ev/sleep (/ 1 30))
      (put view :pending false)
      (when (= view (get-in client [:rows sid]))
        (when-let [p (rows/payload view)]
          (put p "type" "session_rows")
          (enqueue! client (json/encode @{"sequence" 0 "session_id" sid "payload" p})))))))

(defn visible-events
  "SID's facts a transcript shows: those its head's chain carries, a fork's
  parent turns ahead of its own, the evidence kinds left out."
  [sid]
  (shown-events sid |(not (checkpoint/replay-suppressed $))))

(defn- open-rows!
  "Fold SID's log, and what its running round has streamed, into CLIENT's rows
  of it and send them whole (reset)."
  [client sid]
  (def running (turn/running-turn sid))
  (def view (rows/fold-all sid (visible-events sid) running))
  (each payload (turn/streamed-so-far sid) (rows/fold-delta! view payload))
  (unless (client :rows) (put client :rows @{}))
  (put-in client [:rows sid] view)
  (send-rows! client sid))

# ------------------------------------------------------------ activity

(defn activity-payload []
  @{"type" "organism.activity"
    "sessions" (seq [[id at] :in (sort (pairs (state :running)))] @{"id" id "started_at" at})})

(defn- note-activity!
  "Keep the running-session map from a turn lifecycle fact EV, and publish
  it whole to every attached client when it moved (upstream activity.lisp)."
  [ev]
  (def sid (ev "session_id"))
  (def moved
    (case (ev "type")
      "turn.started" (do (put-in state [:running sid] (ev "occurred_at")) true)
      "turn.resume_claimed" (do (put-in state [:running sid] (ev "occurred_at")) true)
      "turn.completed" (when (get-in state [:running sid]) (put-in state [:running sid] nil) true)
      "turn.failed" (when (get-in state [:running sid]) (put-in state [:running sid] nil) true)
      "turn.cancelled" (when (get-in state [:running sid]) (put-in state [:running sid] nil) true)
      false))
  (when moved
    (def p (activity-payload))
    (eachp [_ c] (state :clients) (when (c :authed) (send! c p)))))

(defn- subscribe! [client subs &opt answers]
  (put client :subs @{})
  (put client :rows @{})
  # A client that says it answers questions is sent the open ones at once, so
  # one that reattached mid-question still shows it (questions.janet).
  (put client :answers (truthy? answers))
  (when answers (send! client (questions/questions-payload)))
  (each s subs
    (def sid (if (string? s) s (s "session_id")))
    (if (may-touch? client sid)
      (cond
        # The fold done here: session_rows frames in place of the stream.
        (and (dictionary? s) (s "rows")) (open-rows! client sid)
        (do
          (put-in client [:subs sid] true)
          (unless (and (dictionary? s) (s "live_only"))
            (replay! client sid (when (dictionary? s) (s "cursor")))
            # The running round's stream so far is in no fact yet: sent from
            # its start in the step that attached the client, so the deltas
            # after go on from it.
            (each payload (turn/streamed-so-far sid) (send! client payload sid))
            # The band is live-only: replay never seeds it, so the evals
            # still running come as one snapshot frame each.
            (each payload (execs/session-snapshots sid) (send! client payload sid))
            # A call's forks still running, as their last frame said.
            (each payload (try (fork/progress-snapshots sid) ([_] [])) (send! client payload sid)))))
      (send! client @{"type" "sync_protocol_error" "code" "no_session" "session_id" sid "message" (string "no session " sid)})))
  # What was already running before this client attached.
  (send! client (activity-payload))
  # The standing board once to each client: whole (quiet entries too), then
  # each entry it may say as a notice of its own (upstream's board-sent).
  (unless (client :board-sent)
    (put client :board-sent true)
    (send! client (organism/notices-payload))
    (each [k n] (sort (pairs (organism/state :notices)))
      (unless (= :quiet (n :level))
        (send! client (organism/notice-payload (n :text) (n :level) k)))))
  # And the note the organism last said while it is fresh (a boot's, in
  # the model's words), once to each client.
  (when-let [words (and (not (client :note-sent)) (organism/note))]
    (put client :note-sent true)
    (send! client @{"type" "organism.note" "text" words})))

(defn- standby-path [] (paths/home "standby.json"))
(def standby-kept-seconds "How long a session minted and never spoken in is kept over restarts." (* 7 24 60 60))

(defn keep-standby!
  "Write down the sessions minted standing by, as they are now: no fact holds
  one, and a gateway that starts again knows them from here alone."
  []
  # A process that does not serve this home leaves its file to the one that does.
  (when (state :server)
    (try (util/write-atomic (standby-path) (json/encode (state :standby)))
      ([e] (tasks/log "gateway: the sessions standing by were not written down: " e)))))

(defn load-standby!
  "Take back what the gateway before this one had minted and not made:
  neither what was made since, nor what nobody spoke in for days."
  []
  (def kept (try (json/decode (slurp (standby-path))) ([_] nil)))
  (def st (organism/store))
  (eachp [sid sb] (if (dictionary? kept) kept @{})
    (when (and (dictionary? sb) (nil? (store/session st sid))
               (> (or (sb "at") 0) (- (os/time) standby-kept-seconds))
               (or (nil? (sb "parent")) (store/session st (sb "parent"))))
      (put-in state [:standby sid] (tabseq [[k v] :pairs sb] (keyword k) v)))))

(defn materialize-standby
  "Make the session SID minted standing by durable, as its first prompt
  does: its folder, its fork edge and its pin. Returns SID, or nil when no
  session stands by under it."
  [sid]
  (when-let [sb (get-in state [:standby sid])]
    (def st (organism/store))
    (turn/new-session :id sid :cwd (sb :cwd) :parent (sb :parent) :kind (or (sb :kind) "client")
                      :anchor-turn-id (sb :anchor)
                      :fork-cursor (when (and (sb :parent) (sb :anchor))
                                     (checkpoint/turn-end-log-position st (sb :parent) (sb :anchor))))
    # Made only now that the log holds it: refused, it stands by for the next
    # prompt.  What follows is its own whether or not the log takes it yet.
    (put-in state [:standby sid] nil)
    # The evictions its parent's head saw when it was forked stay made.
    (context/carry-evictions st sid (sb :seen))
    (when-let [pin (sb :pin)]
      (store/append st sid "session.model_selected" pin :regardless true))
    (when-let [title (sb :title)]
      (store/append st sid store/title-kind @{"title" title} :regardless true))
    (keep-standby!)
    sid))

(defn- can-write? [client] (index-of "sync.write" (client :scopes)))

(defn- create-session [client cwd &opt kind]
  (if (client :untrusted)
    # A guest works in a folder of its own, never one it names.
    (let [d (paths/home "guests" (string/slice (client :owner) 6 18))]
      (util/mkdirp d)
      (turn/new-session :cwd d :kind "guest" :owner (client :owner)))
    (turn/new-session :cwd cwd :kind (or kind "client"))))

(defn sigils-from-wire
  "A start_turn's sigils -- the sending shell's table of lane name to the
  one character that opened it -- as a struct; nil when it sent none, an
  entry that is no one-character string dropped.  The turn keeps it
  (:sigils) for a cell's hook to read which character opened which lane."
  [object]
  (when (dictionary? object)
    (table/to-struct (tabseq [[k v] :pairs object :when (and (string? v) (= 1 (length v)))] k v))))

(defn- ensure-session [client cmd]
  (def sid (cmd "session_id"))
  (cond
    (and sid (not (client :untrusted)) (get-in state [:standby sid])) (materialize-standby sid)
    (and sid (may-touch? client sid)) sid
    sid nil
    (create-session client (get-in cmd ["request" "cwd"]))))

(defn- refusal-text
  "A raised E as the words a rejected command carries: a control-surface
  refusal's message (its JSON body's), else the error as text."
  [e]
  (if (and (dictionary? e) (e :refusal))
    (get-in e [:refusal :body "error" "message"] (string/format "%j" e))
    (string e)))

(defn- handle-command [client cmd]
  (def kind (cmd "type"))
  # A turn's command may name its session inside the request, as the web
  # page's start_turn and steer_turn do.
  (when (and (nil? (cmd "session_id")) (dictionary? (cmd "request")) (string? (get-in cmd ["request" "session_id"])))
    (put cmd "session_id" (get-in cmd ["request" "session_id"])))
  (when (index-of kind ["list_commands" "run_command"]) (ensure-routes!))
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
                                 :no-keep (client :untrusted)
                                 :sigils (sigils-from-wire (req "sigils")))]
              (result! client (merge cmd {"session_id" sid}) (r :status) :message (if (= "queued" (r :status)) "turn queued" "turn admitted")
                       :response @{"turn_id" (r :turn_id) "queue_depth" (r :queue_depth)}))))))
    (= kind "steer_turn")
    (let [req (or (cmd "request") {})
          sid (cmd "session_id")]
      (if (or (nil? sid) (nil? (req "expected_turn_id"))
              (and (util/blank? (req "prompt")) (empty? (or (req "content") []))))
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
    # The pending-exec view's gesture: the operator stops a background eval
    # from the surface they watch; the exit fact and the wake follow the
    # ordinary path.
    (let [sid (cmd "session_id") id (cmd "exec_id")
          ev (when (int? id) (get-in exec/state [:evals id]))]
      (cond
        (not (and sid (int? id))) (result! client cmd "rejected" :code "invalid_request" :message "session_id and exec_id are required")
        (nil? ev) (result! client cmd "rejected" :code "unknown_exec" :message "no background exec with that id")
        (not= sid (ev :session)) (result! client cmd "rejected" :code "exec_session_mismatch" :message "that exec belongs to another session")
        (not= :running (ev :status)) (result! client cmd "rejected" :code "exec_exited" :message "that exec already exited")
        (do (exec/interrupt id :by :operator)
          (result! client cmd "accepted" :message "interrupt requested"))))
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
                                        "prompted" (truthy? (s :prompted))
                                        "cursor" (last (s :seqs))})})
    (= kind "list_models")
    (result! client cmd "accepted"
             :response @{"models" (seq [[p spec] :in (sort (pairs (provider/providers)))
                                        m :in (or (get spec "models") [])
                                        :let [id (if (dictionary? m) (m "id") m)]
                                        :when (string? id)]
                                    @{"provider" p "model" id "name" (or (when (dictionary? m) (m "name")) id)})})
    (= kind "list_commands")
    # The headless catalog (api.janet's slash-catalog): the builtins a
    # caller with no shell runs, then each cell's command.
    (result! client cmd "accepted"
             :response @{"commands" (seq [c :in (if-let [f (state :slash-catalog)] (f)
                                                  (seq [[n c] :in (sort (pairs (cells/state :commands)))]
                                                    @{"name" n "description" (or (c :description) "")}))]
                                      (merge c @{"name" (string "/" (c "name"))}))})
    (= kind "run_command")
    (let [line (string "/" (string/triml (string (cmd "name")) "/")
                       (if (util/blank? (cmd "args")) "" (string " " (cmd "args"))))
          [ok v] (try [true (if-let [f (state :slash)]
                              (f line (cmd "session_id"))
                              @{"text" (cells/run-command (cmd "name") (cmd "args") (cmd "session_id"))})]
                   ([e] [false (refusal-text e)]))]
      (if ok
        (result! client cmd "accepted" :message (v "text")
                 :response (tabseq [[k x] :pairs v :when (not= k "text")] k x))
        (result! client cmd "rejected" :message v)))
    (= kind "admin")
    (if-let [f (state :admin)]
      (let [[ok v] (try [true (f (cmd "op") (or (cmd "args") []))] ([e] [false (refusal-text e)]))]
        (if ok (result! client cmd "accepted" :message (if (string? v) v (string/format "%m" v))
                        :response @{"value" (if (string? v) v (string/format "%m" v))})
          (result! client cmd "rejected" :code "admin" :message v)))
      (result! client cmd "rejected" :code "admin" :message "no admin handler"))
    (= kind "organism_report")
    (result! client cmd "accepted"
             :response @{"version" organism/version "cells" (cells/report) "pid" (os/getpid)
                         "profile" (paths/profile-name) "started_at" (or (state :started-at) :null)
                         "turns" (length (state :running))
                         "tasks" (length (tasks/running)) "cursor" (store/cursor (organism/store))
                         "boot" (organism/state :boot)})
    (= kind "shutdown")
    (do (result! client cmd "accepted" :message "stopping")
      (when-let [f (state :stop)] (ev/go (fn [] (ev/sleep 0.05) (f)))))
    (send! client @{"type" "sync_protocol_error" "message" (string "unknown command type " kind)})))

(defn- changed-thing
  "What the admin op CMD changes: a route's session, else its path; any
  other op by its name.  Nil for a read, for a question to a model (/btw)
  and for a slash command, which nothing waits behind."
  [cmd]
  (def [method path] (if (indexed? (cmd "args")) (cmd "args") []))
  (cond
    (not= "admin" (cmd "type")) nil
    (not= "api" (cmd "op")) (cmd "op")
    (or (not (string? path)) (= "GET" method)
        (index-of path ["/api/gateway/slash" "/api/gateway/btw"])) nil
    (string/has-prefix? "/api/gateway/sessions/" path) (get (string/split "/" path) 4)
    path))

(defn- answer-command
  "Do CMD for CLIENT.  One that raises (the session log cannot be written)
  is answered with why, and the connection stands.

  A client's commands are done in the order it sent them: its prompts,
  steers, cancels and moves of the head here, one by one.  An op or a slash
  command may wait on the network, a program or a lock, so it runs on a
  fiber of its own, begun at once: one that waits for nothing (a rename, a
  model picked) is done before the next command is read, and one that waits
  holds no command behind it but a change of the same thing."
  [client cmd]
  (defn answer []
    (try (handle-command client cmd)
      ([e]
        (def why (refusal-text e))
        (tasks/log "gateway: " (cmd "type") ": " why)
        (result! client cmd "rejected" :code "failed" :message why))))
  (if (index-of (cmd "type") ["admin" "run_command"])
    (let [thing (changed-thing cmd) changes (client :changes)]
      (when (and thing (nil? (changes thing))) (put changes thing (util/write-lock)))
      (ev/spawn (if thing ((changes thing) answer) (answer)))
      # The fiber runs as far as its first wait before this one goes on.
      (ev/sleep 0))
    (answer)))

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
          # The operator's token, or none behind a door its Bearer opened.
          (or (= token (operator-token)) (and (nil? token) (client :door)))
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
    (if (dictionary? (msg "command")) (answer-command client (msg "command"))
      (send! client @{"type" "sync_protocol_error" "message" "command must be an object"}))
    (answer-command client msg)))

# ------------------------------------------------------------------ http

(def- reasons
  {101 "Switching Protocols" 200 "OK" 204 "No Content" 302 "Found" 304 "Not Modified"
   400 "Bad Request" 401 "Unauthorized" 403 "Forbidden" 404 "Not Found" 405 "Method Not Allowed"
   409 "Conflict" 413 "Payload Too Large" 415 "Unsupported Media Type" 429 "Too Many Requests"
   500 "Internal Server Error" 502 "Bad Gateway" 503 "Service Unavailable" 504 "Gateway Timeout"})

(def get-routes
  "Further operator GET routes, PATH to (fn [query] [status body]); QUERY
  maps each name to its value. Each takes the operator's Bearer token."
  @{})

(def- http-methods ["GET" "HEAD" "POST" "PUT" "DELETE" "PATCH" "OPTIONS"])

(def max-body-bytes
  "The largest request body the gateway reads (a session file an import
  sends is the largest thing a route takes)."
  (* 128 1024 1024))

(defn response
  "An HTTP answer a route returns: STATUS, BODY (bytes, or a JSON value when
  no content-type is given) and HEADERS (name -> value)."
  [status body &opt headers]
  @{:response true :status status :body body :headers (or headers @{})})

(defn error-response
  "The gateway's refusal shape: {error: {code, message[, field]}}."
  [status code message &opt field]
  (def e @{"code" code "message" message})
  (when field (put e "field" field))
  (response status @{"error" e}))

(defn refuse
  "Refuse the request being answered: raise what the dispatcher answers as
  STATUS {error: {code, message}}."
  [status code message &opt field]
  (error @{:refusal (error-response status code message field)}))

(defn url-decode
  "S percent-decoded, `+` read as a space (a query's form encoding)."
  [s]
  (util/percent-decode s true))

(defn- parse-request
  "An HTTP request HEAD as {:method :target :path :raw-query :query :headers}."
  [head]
  (def lines (string/split "\r\n" head))
  (def [method target version] (string/split " " (first lines)))
  (def target (or target "/"))
  (def q (string/find "?" target))
  @{:method (string/ascii-upper (or method "GET"))
    :target target
    :version (or version "HTTP/1.0")
    :path (if q (string/slice target 0 q) target)
    :raw-query (if q (string/slice target (inc q)) "")
    :query (util/query-table (if q (string/slice target (inc q)) ""))
    :headers (tabseq [l :in (slice lines 1) :let [i (string/find ":" l)] :when i]
               (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))})

(defn request-json
  "The request's body as a JSON object; a refusal when it is not one."
  [req]
  (def body (req :body))
  (def v (if (or (nil? body) (empty? body)) @{}
           (try (json/decode body) ([_] (refuse 400 "invalid_request" "the body is not JSON")))))
  (unless (dictionary? v) (refuse 400 "invalid_request" "the body is not a JSON object"))
  v)

(defn authorized?
  "Whether REQ carries the operator's Bearer token."
  [req]
  (= (get-in req [:headers "authorization"]) (string "Bearer " (operator-token))))

(defn route
  "Answer PATH on the gateway's port with F, a function of the request (and,
  for a session's route, its id and the starred segment) returning a
  `response` or a JSON value (a 200's body). PATH is an absolute path, or a
  session's op: \"sessions/*\" (the session itself), \"title\",
  \"checkpoints/*/files\". Every route takes the operator's Bearer token.
  F nil takes PATH back."
  [path f]
  (put-in state [:routes path] f)
  path)

(defn- loopback-host? [host]
  (when (string? host)
    (def name (if (string/has-prefix? "[" host)
                (string/slice host 0 (inc (or (string/find "]" host) -1)))
                (first (string/split ":" host))))
    (index-of (string/ascii-lower name) ["127.0.0.1" "localhost"])))

(defn- call-route [f req & args]
  (def [ok v] (try [true (f req ;args)] ([e] [false e])))
  (cond
    (and ok (dictionary? v) (v :response)) v
    ok (response 200 v)
    (and (dictionary? v) (v :refusal)) (v :refusal)
    (error-response 500 "route_failed" (string v))))

(defn dispatch
  "The answer to REQ from the routes: the gateway's own, then the cells'.
  TRUSTED (an in-process call, `api`) skips the host and Bearer checks."
  [req &opt trusted]
  (ensure-routes!)
  (def path (req :path))
  (def parts (filter |(not (empty? $)) (string/split "/" path)))
  (def session-route (and (>= (length parts) 4) (deep= @["api" "gateway" "sessions"] (array/slice parts 0 3))))
  (def sid (when session-route (url-decode (parts 3))))
  (def op (when (and session-route (> (length parts) 4))
            (string/join [(parts 4) ;(if (> (length parts) 5) ["*"] []) ;(if (> (length parts) 6) (slice parts 6) [])] "/")))
  (def routes (state :routes))
  (def authorized? (if trusted (fn [_] true) authorized?))
  (def cell-route (cells/find-route (req :method) path))
  (cond
    (and (not trusted) (not (loopback-host? (get-in req [:headers "host"]))))
    (error-response 403 "host_refused" "this gateway answers only at 127.0.0.1 or localhost")
    (= path "/healthz") (response 200 @{"ok" true "component" "gateway"})
    (get-routes path)
    (if (authorized? req)
      (let [[status body] ((get-routes path) (req :query))] (response status body))
      (error-response 401 "operator_auth_failed" "valid Bearer token required"))
    (routes path)
    (if (authorized? req) (call-route (routes path) req)
      (error-response 401 "operator_auth_failed" "valid Bearer token required"))
    (and sid (nil? op) (routes "sessions/*"))
    (if (authorized? req) (call-route (routes "sessions/*") req sid)
      (error-response 401 "operator_auth_failed" "valid Bearer token required"))
    (and op (routes op))
    (cond
      (not (authorized? req)) (error-response 401 "operator_auth_failed" "valid Bearer token required")
      (not (or (store/session (organism/store) sid) (get-in state [:standby sid])))
      (error-response 404 "unknown_session" "session does not exist")
      (call-route (routes op) req sid ;(if (> (length parts) 5) [(url-decode (parts 5))] [])))
    cell-route
    (if (or (cell-route :public) (authorized? req))
      (call-route (cell-route :fn) (merge req {:data (cells/request-data req)}))
      (error-response 401 "operator_auth_failed" "valid Bearer token required"))
    # Unknown routes 404 uniformly, authenticated or not.
    (error-response 404 "not_found" "unknown route")))

(defn answer-http
  "The answer to REQ, a plain HTTP request (not an upgrade)."
  [req]
  (dispatch req))

(defn api
  "Call the control surface in process, as the operator (cells/api): METHOD
  on TARGET, a path with an optional ?query, BODY a JSON value or nil.
  Answers the JSON value a 2xx carries; any other answer raises its
  message."
  [method target &opt body]
  (def target (string target))
  (def q (string/find "?" target))
  (def req @{:method (string/ascii-upper (string method)) :target target
             :path (if q (string/slice target 0 q) target)
             :raw-query (if q (string/slice target (inc q)) "")
             :query (util/query-table (if q (string/slice target (inc q)) ""))
             :headers @{} :body (if (nil? body) "" (json/encode body))})
  (def r (dispatch req true))
  (def v (r :body))
  (if (< (r :status) 300) v
    (error (or (and (dictionary? v) (get-in v ["error" "message"])) (string "HTTP " (r :status))))))

(put cells/state :api api)

(defn- response-bytes
  "RESP as the bytes on the wire: its head, and its body unless HEAD."
  [resp head-only keep-alive]
  (def headers (table ;(kvs (or (resp :headers) {}))))
  (def raw (resp :body))
  (def body (cond
              (resp :file) ""
              (or (string? raw) (buffer? raw)) raw
              (nil? raw) ""
              (do (unless (headers "content-type") (put headers "content-type" "application/json"))
                (json/encode raw))))
  (unless (headers "content-type") (put headers "content-type" "text/plain; charset=utf-8"))
  (put headers "content-length" (string (if (resp :file) (or (os/stat (resp :file) :size) 0) (length body))))
  (put headers "connection" (if keep-alive "keep-alive" "close"))
  (def out @"")
  (buffer/push out "HTTP/1.1 " (string (resp :status)) " " (get reasons (resp :status) "Status") "\r\n")
  (eachp [k v] headers (buffer/push out (string k) ": " (string v) "\r\n"))
  (buffer/push out "\r\n")
  (unless head-only (buffer/push out body))
  out)

(defn file-response
  "An answer whose body is the file at PATH, sent from the file a piece at a
  time (`send-file`): an archive of a gigabyte is never read into the image."
  [status path &opt headers]
  @{:response true :status status :file path :headers (or headers @{})})

(defn stream-response
  "An answer written as it is made: F is called with a function that writes
  text to the client, and the connection closes when F returns (server-sent
  events, HEADERS saying so)."
  [status f &opt headers]
  @{:response true :status status :stream f :headers (or headers @{})})

(defn- stream-head
  "A streamed answer's head: no length, the connection closing after it."
  [resp]
  (def out @"")
  (buffer/push out "HTTP/1.1 " (string (resp :status)) " " (get reasons (resp :status) "Status") "\r\n")
  (eachp [k v] (resp :headers) (buffer/push out (string k) ": " (string v) "\r\n"))
  (buffer/push out "connection: close\r\n\r\n")
  out)

(defn- send-file
  "Write the file at PATH to STREAM in 1 MiB pieces."
  [stream path]
  (with [f (file/open path :rb)]
    (def chunk @"")
    (while (do (buffer/clear chunk) (file/read f (* 1024 1024) chunk) (pos? (length chunk)))
      (net/write stream chunk))))

# ---------------------------------------------------------- connections

(defn- serve-protocol
  "Speak the sync protocol on STREAM: WebSocket frames when WS, else JSON
  lines. BUF holds what was already read. DOOR: the upgrade carried the
  operator's Bearer."
  [stream buf ws &opt door]
  (def id (++ (state :next-client)))
  (def client @{:id id :stream stream :ws ws :nonce (util/token 12) :authed false :door door
                :scopes [] :subs @{} :rows @{} :seqs @{} :changes @{} :outbox (mailbox/new)})
  (put-in state [:clients id] client)
  # The writer and the WebSocket reader (its pongs, its close) take turns:
  # two fibers writing one stream at once lose a write.
  (def locked (util/write-lock))
  (defn write [bytes]
    (locked (fn []
              (net/write stream bytes)
              # Frames are small: send each now, not after a delayed ACK.
              (net/flush stream))))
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
  (def next-message (if ws (ws-reader stream buf write) (util/line-reader stream buf)))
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
          (when (client :closing) (ev/sleep 0.05) (set going false)))))))

(defn- read-head
  "The next request head off STREAM (BUF holds what was read), consumed
  from BUF; nil at EOF or past 64 KiB."
  [stream buf]
  (while (and (not (string/find "\r\n\r\n" buf)) (< (length buf) 65536))
    (unless (net/read stream 65536 buf) (break)))
  (when-let [i (string/find "\r\n\r\n" buf)]
    (def head (string (buffer/slice buf 0 i)))
    (def rest (buffer/slice buf (+ i 4)))
    (buffer/clear buf) (buffer/push buf rest)
    head))

(defn- serve-http
  "Answer HTTP requests on STREAM, one after another while the client keeps
  the connection, until one upgrades it to the protocol."
  [stream buf]
  (var going true)
  (while going
    (def head (read-head stream buf))
    (if (nil? head)
      (set going false)
      (let [req (parse-request head)
            h (req :headers)
            key (h "sec-websocket-key")
            body-length (or (scan-number (or (h "content-length") "0")) 0)
            keep (and (= (req :version) "HTTP/1.1") (not= "close" (string/ascii-lower (or (h "connection") ""))))]
        (cond
          key
          (let [host (h "host") origin (h "origin")]
            (def refusal
              (cond
                (not (loopback-host? host))
                (error-response 403 "host_refused" "this gateway answers only at 127.0.0.1 or localhost")
                # A browser opens a socket to any origin it likes, and only says
                # whose page asked: it must be the page this gateway served.
                (and origin (not= (string/ascii-lower origin) (string/ascii-lower (string "http://" host))))
                (error-response 403 "origin_refused" "a socket from a page this gateway did not serve")))
            (if refusal
              (do (net/write stream (response-bytes refusal false false)) (set going false))
              (do
                (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                                          "Sec-WebSocket-Accept: " (websocket/accept-key key) "\r\n\r\n"))
                (set going false)
                (serve-protocol stream buf true (authorized? req))
                (break))))
          (> body-length max-body-bytes)
          (do (net/write stream (response-bytes (error-response 413 "request_too_large" "the body is over the gateway's ceiling") false false))
            (set going false))
          (do
            (while (< (length buf) body-length) (unless (net/read stream 65536 buf) (break)))
            (put req :body (string (buffer/slice buf 0 (min body-length (length buf)))))
            (def rest (buffer/slice buf (min body-length (length buf))))
            (buffer/clear buf) (buffer/push buf rest)
            (def resp (try (answer-http req) ([e] (error-response 500 "route_failed" (string e)))))
            (if (resp :stream)
              # A streamed answer: its head, then whatever its function writes,
              # the connection closing when it returns.
              (do (net/write stream (stream-head resp))
                (try ((resp :stream) (fn [text] (net/write stream text))) ([e] nil))
                (set going false))
              (do (net/write stream (response-bytes resp (= "HEAD" (req :method)) keep))
                (when (and (resp :file) (not= "HEAD" (req :method))) (send-file stream (resp :file)))
                (unless keep (set going false)))))))))
  (try (net/close stream) ([_] nil)))

(defn- serve-client [stream]
  (def buf @"")
  # Sniff the first bytes: a browser opens with an HTTP request at once; a
  # JSON-lines client says nothing until it is challenged.
  (try (net/read stream 65536 buf 0.25) ([_] nil))
  (if (some |(string/has-prefix? (string $ " ") buf) http-methods)
    (serve-http stream buf)
    (serve-protocol stream buf false)))

# ------------------------------------------------------------- fan-out

(defn- on-fact [ev]
  (def sid (ev "session_id"))
  (var delivered false)
  # An eviction a fork carries was shown while the fork stood by
  # (shown-events): written to its log, it is no news.
  (unless (or (nil? sid) (checkpoint/replay-suppressed (ev "type")) (get-in ev ["payload" "carried"]))
    (eachp [_ c] (state :clients)
      (when (and (get-in c [:subs sid]) (not (unstreamed (ev "type"))))
        (set delivered true)
        (send! c @{"type" "session_stream_event" "frame" (store/accumulated-frame ev)} sid
               @{"cursor" (ev "seq") "durable" true}))
      (when-let [view (get-in c [:rows sid])]
        (rows/fold-event! view ev)
        (send-rows! c sid))))
  # A turn's end pops the desktop notice the notify section asks for.
  (when sid (notify/turn-end ev delivered))
  # A turn a boot resumed runs again: its claim, evidence, is no frame.
  (when sid (note-activity! ev)))

(defn- on-live [payload sid]
  (eachp [_ c] (state :clients)
    (cond
      (nil? sid) (when (c :authed) (send! c payload))
      (get-in c [:subs sid]) (send! c payload sid))
    (when-let [view (and sid (get-in c [:rows sid]))]
      (case (payload "type")
        "item_delta" (do (rows/fold-delta! view payload) (send-rows! c sid))
        # An undo or a rewind moved the head: the log folds again.
        "session_resync_required" (open-rows! c sid)
        nil))))

(defn publish
  "Send PAYLOAD, a live frame's payload, to every attached client."
  [payload]
  (organism/publish payload nil))

(defn answering-count
  "How many authenticated clients said they answer questions."
  []
  (count |(and ($ :authed) ($ :answers) (not (get-in $ [:outbox :closed]))) (values (state :clients))))

(defn- publish-board
  "PAYLOAD, the organism.questions board, to every answering client."
  [payload]
  (eachp [_ c] (state :clients)
    (when (and (c :authed) (c :answers)) (send! c payload))))

(defn- listen
  "A listener on HOST at PORT when that port is free -- nothing answers
  there, and it binds -- else on a port the kernel picks."
  [host port]
  (or (when (and (int? port) (< 0 port 65536)
                 (not (try (do (net/close (net/connect host port)) true) ([_] false))))
        (try (net/listen host port) ([_] nil)))
      (net/listen host 0)))

(defn port-from-environment
  "The port NODECODE_GATEWAY_PORT names, 1 to 65535, or nil: how a sandboxed
  shell tells the jailed gateway which loopback port its bridge serves."
  []
  (def p (scan-number (or (os/getenv "NODECODE_GATEWAY_PORT") "")))
  (when (and (int? p) (< 0 p 65536)) p))

(def image-help-summary
  "The line the help section carries for (help :image) while the gateway
  serves."
  "this process, its store and home, the operator's shells")

(defn image-help-text
  "(help :image): what this process owns and serves, that the operator's
  shells attach to it, each a process of its own, and the rule that follows
  (upstream's image-help-text, as this port's shells are). Nothing that
  moves stands in it: the line rides every request's help section."
  []
  (def st (organism/state :store))
  (string "This organism "
          (if st (string "owns the store " (st :path) " and serves its gateway") "serves the gateway")
          ". Its home is " (string/trimr (paths/home) "/") " (profile " (paths/profile-name) "): config.jsonc, secrets/, and under cells/ the layer and the knowledge cell of memories and skills live there; another profile is another home and another organism, run with `nodecode -p NAME'. The operator's shells attach to this gateway, each in a process of its own that holds no organism, and (os/getpid) is this process. A definition evaluated here changes this process, and every attached shell reads what it changed through the gateway; a change to shipped source reaches this process through a release rebuild and a relaunch."))

(defn start
  "Listen on 127.0.0.1 and serve clients: on the port NODECODE_GATEWAY_PORT
  names, else on PORT when it is free (the port this store's gateway had
  last, so a client finds a restarted organism where it was), else on one
  the kernel picks. Returns the port."
  [&named port on-stop]
  (operator-token)
  (def host (or (config/get-in ["gateway" "host"]) "127.0.0.1"))
  (def server (if-let [p (port-from-environment)] (net/listen host p) (listen host port)))
  (def [_ p] (net/localname server))
  (put state :server server)
  (load-standby!)
  (put state :port p)
  # What this process is, on the manual while this gateway serves.
  (organism/set-help-topic :image image-help-summary image-help-text)
  (put state :stop on-stop)
  (put state :started-at (os/time))
  (store/listen (organism/store) on-fact)
  (put questions/state :answering answering-count)
  (put questions/state :publish publish-board)
  (organism/on-live on-live)
  (execs/start-watcher)
  # A connection's fiber is born without the root's dynamic bindings, the
  # default PEG grammar among them: without it every pattern compiled while
  # serving that names :d or :s fails (`unknown rule'), as /status and
  # /usage did. util/with-default-grammar gives it back.
  (tasks/spawn "gateway accept" (fn [] (net/accept-loop server (fn [s] (util/with-default-grammar (try (serve-client s) ([e] (tasks/log "client: " e))))))))
  p)

(defn stop []
  (organism/set-help-topic :image nil)
  (when-let [s (state :server)] (net/close s) (put state :server nil))
  (eachp [_ c] (state :clients) (try (net/close (c :stream)) ([_] nil))))

(defn attached-count [] (length (filter |($ :authed) (values (state :clients)))))

# ------------------------------------------------------------ checkpoints

(route "checkpoints"
       (fn [req sid]
         # GET .../checkpoints[?limit=N]: the tree picker's listing.
         (def q (req :query))
         (def limit-text (q "limit"))
         (def limit (when limit-text (scan-number limit-text)))
         (if (or (some |(not= "limit" $) (keys q))
                 (and limit-text (not (and (int? limit) (pos? limit)))))
           (error-response 400 "invalid_request" "limit must be a single positive integer")
           (checkpoint/listing-json (organism/store) sid shown-name limit))))

(route "checkpoints/*/files"
       (fn [req sid cp]
         # The paths restoring checkpoint CP would touch.
         (def [files known] (checkpoint/checkpoint-changed-files (organism/store) sid cp))
         (if known
           @{"session_id" sid "checkpoint_id" cp "files" files}
           (error-response 404 "unknown_checkpoint" "checkpoint does not exist"))))

# A cell answers on this port with this module's helpers (gateway/response,
# gateway/refuse, gateway/request-json, gateway/operator-token ...).
(cells/provide "gateway" (curenv))
