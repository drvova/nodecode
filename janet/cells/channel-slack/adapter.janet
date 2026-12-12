# channel-slack/adapter.janet -- the Slack adapter: the platform, the
# Socket Mode lap, catching up, the door.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (adapter.lisp). The lane host --
# rooms, lanes, the gate, the digest, the status line, the answer, the
# write-back -- is the kit's. This file is what Slack contributes: how a
# message, an edit, a delete and a status beat are spelled (rest.janet,
# bound into a platform), how a mention is written, where the channel is,
# and the Socket Mode lap that turns envelopes into candidates.
#
# Fibers: the socket's reader pushes each decoded frame onto the lap's
# channel; the lap (supervised) opens the socket, drains the channel,
# acknowledges each envelope, admits messages through the host, and pings
# to find a dead link. A person's display name is read there, once per
# person, after the envelope is acknowledged.

(use-organ "util")
(use-organ "json")
(use-organ "paths")
(use-organ "tasks")
(use-organ "websocket")

(var ping-interval-ms "How often the lap pings Slack." 15000)
(var dead-link-ms
  "How long a socket may go without a frame or a pong before the lap takes
  it for dead and opens another."
  45000)

(var slack-adapter "The live Slack adapter, or nil when the lane is stopped." nil)

(defn- unix-ms [] (util/now-ms))

# ------------------------------------------------------------ the platform

(def slack-api-primer
  "What the lane contract says about reaching Slack itself."
  (string
    "Slack's Web API is open to you as the bot through the slack_request tool: {\"method\": METHOD, \"path\": PATH, \"body\": {...}} answers {status, body}. "
    "PATH is any Web API method: a read is a GET with its arguments in the query, {\"method\": \"GET\", \"path\": \"/conversations.history?channel=<channel>&limit=20\"}; a write is a POST with a JSON body, {\"method\": \"POST\", \"path\": \"/reactions.add\", \"body\": {\"channel\": \"<channel>\", \"timestamp\": \"<ts>\", \"name\": \"thumbsup\"}}. "
    "Slack answers a refusal with status 200 too: then error says what Slack refused and why (missing_scope names the scope the app lacks). A message is named by its channel and its ts -- the m... handle on each line is that ts -- and a person is mentioned as <@U...>. The adapter posts your final answer in the ask's thread: do not post it again yourself."))

(defn slack-where-text
  "Where the channel is and who the bot is, for the lane contract: the
  conversation, its kind, the bot's own mention -- whichever are known."
  [candidate bot-user-id]
  (def target (channel-target candidate))
  (def workspace (source-field candidate "workspace_id"))
  (string "Slack " (or (source-field candidate "chat_kind") "") " " (or (target :channel-id) "unknown")
          (if workspace (string " in workspace " workspace) "") "."
          (if bot-user-id (string " The bot is <@" bot-user-id ">.") "")
          (if (dm-channel? (target :channel-id)) "" " Answers go in the thread under the ask.")))

(defn slack-platform
  "The Slack platform: Web API plans, 12,000-character markdown blocks, the
  <@U...> mention, per-channel message ts (so an address carries the
  channel), replies threaded under their ask, a status beat Slack shows
  for two minutes, reactions by name, and a slash command answered through
  its response_url. THREADS is the book the plans and the lap share."
  [&named bot-user-id threads]
  (make-platform
    :id "slack" :name "Slack" :noun "channel" :owner-label "Slack user id"
    :session-prefix "slack" :contract-section "slack-channel"
    :text-limit slack-text-limit :typing-refresh-ms 20000
    :plan-message (fn [target chunk &named reply-to ping mentions controls files card]
                    (message-plan threads target chunk :reply-to reply-to :ping ping :mentions mentions
                                  :controls controls :files files :card card))
    :plan-edit (fn [target id text &named controls card] (edit-plan target id text :retry true :controls controls :card card))
    :choices true
    # Its markdown block draws a table as a table block up to 100 rows, the
    # header among them, and 20 columns, and refuses a message whose tables
    # pass 10,000 characters: within them an answer's table posts as
    # Slack's own.
    :tables {:rows 100 :columns 20 :characters 10000}
    :plan-control-ack (fn [press &named text alert] (ack-plan press :text text))
    :plan-file (fn [target file &named caption reply-to voice]
                 (file-plan threads target file :content caption :reply-to reply-to :voice voice))
    :plan-delete (fn [target id] (delete-plan target id))
    :plan-typing (fn [target] (typing-plan threads target))
    :plan-reaction (fn [target id emoji previous] (reaction-plans target id emoji previous))
    :plan-respond (fn [candidate text &named private controls] (respond-plan candidate text :private private :controls controls))
    # A row that asks for its text asks in a modal, opened by the press.
    :plan-ask ask-modal-plan
    :message-id-of slack-message-id
    :address-of slack-address
    :strip-mention (fn [text] (slack-strip-mention text bot-user-id))
    :where-text (fn [candidate] (slack-where-text candidate bot-user-id))
    :api-primer slack-api-primer
    :seams-primer "  slack-handle-event (adapter event &opt team-id) in channel-slack's adapter.janet: every Events API event the app subscribes to, on the socket's lap, after Slack has its acknowledgement: return fast. event is the table Slack sent (\"type\" names it)."))

# ------------------------------------------------------------ ingress

(defn slack-user-name
  "USER-ID's display name, asked of Slack once per person (users.info), or
  nil when Slack would not say."
  [adapter user-id]
  (when user-id
    (def names (adapter :names))
    (if (has-key? names user-id)
      (names user-id)
      (let [r (execute-plan (get-in adapter [:host :executor])
                            (rest-plan "GET" (string "/users.info?user=" user-id) "user_info" false 10))
            user (and (r :ok) (dictionary? (r :body)) (get-in r [:body "user"]))
            pick (fn [& path] (let [v (and user (get-in user path))] (when (and (string? v) (not (util/blank? v))) v)))
            name (or (pick "profile" "display_name") (pick "profile" "real_name") (pick "name"))]
        (put names user-id name)
        name))))

(set board-user-name slack-user-name)

(defn slack-file-fetcher
  "A thunk that returns the bytes at URL, fetched with the bot TOKEN, or
  raises with the whole truth in its message -- never the token. Called
  when the ask's turn is prepared, on the kit's delivery pool."
  [token url]
  (fn []
    (def resp (try (http-request {:method "GET" :url url :timeout 30
                                  :headers {"authorization" (string "Bearer " token)}})
                ([_] (error "the download from Slack failed"))))
    (unless (= 200 (resp :status))
      (error (string "the download from Slack failed with status " (resp :status))))
    (resp :body)))

(defn attach-slack-file-fetchers
  "CANDIDATE's attachment entries each gain the thunk that fetches the file
  with the bot token."
  [adapter candidate]
  (each a (or (candidate "attachments") [])
    (when-let [url (a "download")]
      (put a "fetch" (slack-file-fetcher (adapter :bot-token) url))))
  candidate)

(defn name-speaker
  "Give CANDIDATE its speaker's display name: asked for only for a line a
  person wrote."
  [adapter candidate]
  (def user (source-field candidate "user_id"))
  (unless (or (candidate-bot? candidate) (= user (adapter :bot-user-id)))
    (put (candidate-source candidate) "user_name" (slack-user-name adapter user))))

(defn add-thread-context
  "Give CANDIDATE -- a message in a thread the bot does not speak in, TEXT
  its words as Slack wrote them, that says something to the bot -- the
  thread's first message as the message it answers: an ask in someone
  else's thread reads what the thread is about."
  [adapter candidate text]
  (def root (source-field candidate "reply_to_message_id"))
  (def channel (source-field candidate "channel_id"))
  (when (and root channel (not (candidate-addressed? candidate))
             (mention-involves? (get-in adapter [:host :policy]) text))
    (def r (execute-plan (get-in adapter [:host :executor])
                         (rest-plan "GET" (string "/conversations.replies?channel=" channel "&ts=" root "&limit=1")
                                    "thread_root" false 10)))
    (def messages (and (r :ok) (dictionary? (r :body)) (get-in r [:body "messages"])))
    (def first-message (and (indexed? messages) (not (empty? messages)) (messages 0)))
    (when (and (dictionary? first-message) (= root (first-message "ts")))
      (def reply (slack-reply-context first-message))
      (put reply "user_name" (or (slack-user-name adapter (reply "user_id")) (reply "user_name")))
      (attach-slack-file-fetchers adapter reply)
      (put candidate "reply" reply))))

(defn slack-handle-event
  "One Events API EVENT, as Slack sent it, on the socket lap: a message --
  or an edit whose new words say something to the bot -- maps to the
  shared candidate and goes through the host; every other event falls
  through. Every message in a thread is noted in the thread book first,
  so a reply to it lands in its thread. Returns the candidate admitted, or
  nil."
  [adapter event &opt team-id]
  (def threads (adapter :threads))
  (def host (adapter :host))
  (when (index-of (event "type") ["reaction_added" "reaction_removed"])
    (when-let [candidate (slack-reaction-candidate event :team-id team-id :bot-user-id (adapter :bot-user-id)
                                                   :root-of (fn [channel ts] (thread-root threads channel ts)))]
      (put (candidate-source candidate) "user_name" (slack-user-name adapter (source-field candidate "user_id")))
      (reaction-noticed host candidate))
    (break nil))
  (def edited (slack-edited-message event))
  (def message (or edited event))
  (def text (message "text"))
  # What it says of the bot's threads reaches the thread board first.
  (try (note-slack-message adapter event)
    ([e] (tasks/log "slack: the board could not note a message: " e)))
  (note-thread-message threads (message "channel") (message "ts") (message "thread_ts"))
  (when-let [candidate (and (or (nil? edited) (mention-involves? (host :policy) text))
                            (slack-message-candidate
                              message :team-id team-id :bot-user-id (adapter :bot-user-id)
                              :bot-thread? (fn [channel root] (bot-thread? threads channel root))))]
    (name-speaker adapter candidate)
    (add-thread-context adapter candidate text)
    (handle-candidate host (attach-slack-file-fetchers adapter candidate))
    candidate))

# ------------------------------------------------------------ catching up
# Slack keeps no events for an app with no socket open: what was said while
# the bot was away -- a restart, a machine that was off, a dead link -- is
# read back from the conversations once a socket says hello again, and
# each message the bot missed is handed on, marked late.
# channels.slack.catch_up_minutes bounds how far back: 60 unless set, 0
# never.

(def catch-up-messages "The messages one read of a conversation or a thread takes." 50)
(def catch-up-replays "The most messages one catch-up hands on." 100)
(def catch-up-gap-ms
  "A socket away for less than this missed nothing worth a read: Slack
  opens the next before it closes the last."
  10000)

(defn heard-file
  "Where the last-heard mark is kept across restarts."
  []
  (paths/home "channels" "slack.heard"))

(defn note-heard
  "Slack was heard now, the socket open: written down once a minute -- or
  now, FORCE -- so a crash loses at most that much of the mark."
  [adapter &opt force]
  (def now (unix-ms))
  (put adapter :heard-until-ms now)
  (when (or force (> (- now (adapter :heard-saved-ms)) 60000))
    (put adapter :heard-saved-ms now)
    (try (util/write-atomic (heard-file) (string now)) ([_] nil))))

(defn last-heard-ms
  "When Slack was last heard with the socket open -- this lane's word, else
  the mark kept on disk -- or nil when it never was."
  [adapter]
  (or (adapter :heard-until-ms)
      (let [text (try (slurp (heard-file)) ([_] nil))
            n (and text (scan-number (string/trim text)))]
        (when (number? n) n))))

(defn catch-up-bound
  "The moment a catch-up reads from -- never further back than
  catch_up_minutes -- or nil when the bot was not away long enough to miss
  anything. Two seconds before the mark: a message minted as the link died
  is the one most likely missed, and one already taken is skipped anyway."
  [adapter]
  (def heard (last-heard-ms adapter))
  (def now (unix-ms))
  (when (and heard (pos? (adapter :catch-up-minutes)) (> (- now heard) catch-up-gap-ms))
    (max (- heard 2000) (- now (* 60000 (adapter :catch-up-minutes))))))

(defn catch-up-conversations
  "The conversations a catch-up reads: the allowed channels the section
  lists, else every one the bot is in."
  [adapter]
  (if (not (empty? (adapter :channels)))
    (adapter :channels)
    (let [r (execute-plan (get-in adapter [:host :executor])
                          (rest-plan "GET" "/users.conversations?types=public_channel,private_channel,mpim,im&exclude_archived=true&limit=200"
                                     "catch_up_conversations" true 30))]
      (if (r :ok)
        (seq [c :in (let [cs (get-in r [:body "channels"])] (if (indexed? cs) cs []))
              :let [id (and (dictionary? c) (c "id"))] :when (string? id)] id)
        (do (tasks/log "slack: no conversations to catch up on: " (r :error)) @[])))))

(defn- candidate-taken?
  "Whether CANDIDATE's message already opened a lane."
  [host candidate]
  (def id (source-field candidate "message_id"))
  (truthy? (and id (lane-for-address host (slack-address (channel-target candidate) id)))))

(defn catch-up-message
  "Hand the kit MESSAGE, one said in CHANNEL while the bot was away, unless
  it is a bot's, is no message a person said, or already opened a lane.
  Returns true when it was handed on."
  [adapter channel message]
  (put message "channel" channel)
  (unless (message "type") (put message "type" "message"))
  (unless (or (= (message "user") (adapter :bot-user-id)) (message "bot_id"))
    (def threads (adapter :threads))
    (note-thread-message threads channel (message "ts") (message "thread_ts"))
    (when-let [candidate (slack-message-candidate
                           message :team-id (adapter :team-id) :bot-user-id (adapter :bot-user-id)
                           :bot-thread? (fn [c root] (bot-thread? threads c root)))]
      (unless (candidate-taken? (adapter :host) candidate)
        (put (candidate-source candidate) "late_minutes"
             (max 1 (math/round (/ (- (unix-ms) (or (ts-ms (message "ts")) (unix-ms))) 60000))))
        (name-speaker adapter candidate)
        (handle-candidate (adapter :host) (attach-slack-file-fetchers adapter candidate))
        true))))

(defn catch-up
  "Read back what the bot's conversations said since SINCE-MS -- each one's
  newest messages, and the replies of each thread among them that moved
  since -- and hand the kit each message it missed, oldest first. Returns
  how many were handed on."
  [adapter since-ms]
  (var handed 0)
  (def oldest (ms-ts since-ms))
  (def executor (get-in adapter [:host :executor]))
  (defn read-back [path]
    (def r (execute-plan executor (rest-plan "GET" path "catch_up" true 30)))
    (if (r :ok)
      (let [ms (get-in r [:body "messages"])] (filter dictionary? (if (indexed? ms) ms [])))
      (do (tasks/log "slack: could not read back " path ": " (r :error)) @[])))
  (defn since? [ts] (let [ms (ts-ms ts)] (and ms (> ms since-ms))))
  (defn hand [channel message]
    (when (and (< handed catch-up-replays) (catch-up-message adapter channel message))
      (++ handed)))
  (each channel (catch-up-conversations adapter)
    # newest first, as Slack answers: handed on oldest first
    (each message (reverse (read-back (string "/conversations.history?channel=" channel "&limit=" catch-up-messages)))
      (def ts (message "ts"))
      (when (since? ts) (hand channel message))
      (when (since? (message "latest_reply"))
        (each reply (read-back (string "/conversations.replies?channel=" channel "&ts=" ts
                                       "&oldest=" oldest "&limit=" catch-up-messages))
          (def reply-ts (reply "ts"))
          (when (and (since? reply-ts) (not= reply-ts ts))
            (hand channel reply))))))
  (when (pos? handed)
    (tasks/log "slack: " handed " message" (if (= 1 handed) "" "s") " said while the bot was away handed on"))
  handed)

(defn start-catch-up
  "Catch up on a fiber of its own, so the lap goes on acknowledging."
  [adapter since-ms]
  (go-quiet "channel-slack-catch-up"
            (fn [] (try (catch-up adapter since-ms)
                     ([e] (tasks/log "slack: catching up stopped: " (refusal-text e)))))))

# ------------------------------------------------------------ envelopes

(defn slack-handle-envelope
  "One acknowledged Socket Mode envelope: an Events API callback goes to
  slack-handle-event, a slash command runs as the command line it spells."
  [adapter type payload]
  (cond
    (= type "events_api")
    (when-let [event (and (dictionary? (payload "event")) (payload "event"))]
      (slack-handle-event adapter event (payload "team_id")))
    (= type "slash_commands")
    (when-let [candidate (slack-command-candidate payload)]
      (handle-candidate (adapter :host) candidate)
      candidate)
    (and (= type "interactive") (slack-ask-candidate payload))
    # The modal a row that asks opened, submitted: the row's line.
    (let [candidate (slack-ask-candidate payload)]
      (put (candidate-source candidate) "user_name"
           (or (slack-user-name adapter (source-field candidate "user_id")) (source-field candidate "user_name")))
      (handle-candidate (adapter :host) candidate)
      candidate)
    (= type "interactive")
    (when-let [press (slack-control-press payload)]
      # The thread board's own buttons are the board's (board.janet).
      (when (slack-board-pressed adapter press) (break press))
      (def host (adapter :host))
      (def line (said-line (press :data)))
      (def candidate (and line (slack-press-candidate payload line)))
      # The message pressed lives in its thread: what answers the press goes there.
      (note-thread-message (adapter :threads) (press :channel-id) (press :message-id) (press :thread-id))
      (if candidate
        (do (put (candidate-source candidate) "user_name"
                 (or (slack-user-name adapter (press :user-id)) (press :user-name)))
          (handle-candidate host candidate)
          candidate)
        (do (control-pressed host press) press)))))

# ------------------------------------------------------------ the socket lap

(def- fatal-auth-codes ["invalid_auth" "not_authed" "not_allowed_token_type" "token_revoked" "account_inactive"])

(defn open-socket-url
  "[URL FATAL DETAIL]: a one-use wss URL from apps.connections.open, or why
  not -- FATAL when the token itself is refused, since no wait mends that."
  [adapter]
  (def r (execute-plan (adapter :app-executor) (api-plan "apps.connections.open" nil "connections_open" :timeout-seconds 15)))
  (def url (and (r :ok) (dictionary? (r :body)) (get-in r [:body "url"])))
  (if (string? url)
    [(if (adapter :debug-reconnects) (string url "&debug_reconnects=true") url) false nil]
    [nil (truthy? (some |(string/find $ (or (r :error) "")) fatal-auth-codes)) (probe-failure r)]))

(defn- socket-error-text [e]
  (cond (and (dictionary? e) (e :websocket-refused)) (e :websocket-refused)
        (and (dictionary? e) (e :websocket-error)) (e :websocket-error)
        (string e)))

(defn slack-socket-lap
  "One supervised Socket Mode connection: open, read until Slack moves the
  socket or the link dies, and come back for another. Returns :stop,
  :fatal, or the seconds to wait."
  [adapter stop?]
  (if (stop?) :stop
    (let [[url fatal detail] (open-socket-url adapter)]
      (if (nil? url)
        (do (set-channel-status "slack" :state (if fatal :degraded :running) :connected false :detail detail)
          (tasks/log "slack: no socket: " detail)
          (if fatal :fatal 5.0))
        (let [inbound (ev/chan 1024)
              ws (try (websocket/connect url :on-pong (fn [_] (put adapter :heard-ms (util/now-ms))))
                   ([e] (error (string "the Socket Mode socket did not open: " (socket-error-text e)))))
              _ (put adapter :heard-ms (util/now-ms))
              reader (go-quiet "channel-slack-reader"
                               (fn []
                                 (forever
                                   (def m (websocket/receive ws))
                                   (when (nil? m)
                                     (ev/give inbound [:closed (or (ws :close-code) 1000)])
                                     (break))
                                   (put adapter :heard-ms (util/now-ms))
                                   (def frame (try (json/decode (string (m 1))) ([_] nil)))
                                   (when (dictionary? frame) (ev/give inbound [:frame frame])))))]
          (var pings 0)
          (var pinged-ms (util/now-ms))
          (var connected false)
          (defer (do (when connected (try (note-heard adapter true) ([_] nil)))
                   (websocket/sever ws))
            (prompt :lap
              (forever
                (when (stop?) (return :lap :stop))
                (when connected (note-heard adapter))
                # A socket that answers neither frames nor pings is gone,
                # even when no close ever arrives to say so.
                (when (> (- (util/now-ms) (adapter :heard-ms)) dead-link-ms)
                  (set-channel-status "slack" :connected false :detail "the socket went quiet")
                  (return :lap 1.0))
                (when (>= (- (util/now-ms) pinged-ms) ping-interval-ms)
                  (set pinged-ms (util/now-ms))
                  (try (websocket/ping ws (string (++ pings))) ([_] nil)))
                (def item (try (ev/with-deadline 0.5 (ev/take inbound)) ([_] nil)))
                (when item
                  (case (item 0)
                    :closed (do (set-channel-status "slack" :connected false) (return :lap 1.0))
                    :frame
                    (each action (read-socket-frame (item 1))
                      (case (action 0)
                        :hello
                        (do (set-channel-status "slack" :state :running :connected true :detail nil)
                          # what was said while no socket was open, read back
                          (def since (catch-up-bound adapter))
                          (set connected true)
                          (note-heard adapter true)
                          (when since (start-catch-up adapter since)))
                        :ack (try (websocket/send ws (json/encode (ack-frame (action 1)))) ([_] nil))
                        # One boundary per envelope: a handler that raises
                        # costs that envelope and not the socket.
                        :envelope (try (slack-handle-envelope adapter (action 1) (action 2))
                                    ([e] (tasks/log "slack envelope handling raised: " (refusal-text e))))
                        :reconnect (return :lap 0.1)
                        :fatal (do (set-channel-status "slack" :state :degraded :connected false :detail (action 1))
                                 (return :lap :fatal))))))))))))))

# ------------------------------------------------------------ the door

(defn slack-request
  "The slack_request tool: one Slack Web API call as the bot, answered as
  {status, body[, error, state]}. The token stays on the executor and never
  appears in the answer."
  [input ctx]
  (unless slack-adapter (error "the slack channel is not running"))
  (def answer (call (get-in slack-adapter [:host :executor]) (or (input "method") "POST") (input "path")
                    :body (input "body") :read (input "read") :timeout (input "timeout")))
  (json/encode @{"status" (answer :status) "body" (answer :body) "error" (answer :error) "state" (answer :state)}))

# ------------------------------------------------------------ start

(var executor-override
  "An executor tests hand the adapter in place of both live ones (it is
  wrapped in Slack's envelope like them); nil in use."
  nil)

(defn start-channel
  "Start the Slack lane from its channels.slack config SECTION: returns the
  stop thunk. Fail-closed: refuses unless at least one of allowed_channels
  / allowed_users is populated. An owner may always talk: the ids join
  allowed_users when that list is the gate."
  [section]
  (def bot-token (resolve-channel-secret section "bot_token"))
  (def app-token (resolve-channel-secret section "app_token"))
  (def configured-users (config-string-list section "allowed_users"))
  (def owners (resolve-owners "slack" (config-string-list section "owner") configured-users "allowed_channels"))
  (def allowed-users (if (empty? configured-users) @[] (distinct [;configured-users ;owners])))
  (def allowed-channels (config-string-list section "allowed_channels"))
  (def api-base (config-string section "api_base" slack-api-base))
  (def threads (make-thread-book))
  (def bot (if executor-override (wrap-slack-executor executor-override)
             (make-slack-executor :api-base api-base :token bot-token)))
  (def app (if executor-override bot (make-slack-executor :api-base api-base :token app-token)))
  (require-non-empty-allowlist "slack" "allowed_channels" allowed-channels "allowed_users" allowed-users)
  # The bot's own user id is the mention, the self filter and the thread the
  # bot starts. A failed auth.test is loud: every mention-gated channel
  # would reject its asks until the lane restarts.
  (var bot-user-id nil)
  (var team-id nil)
  (def me (execute-plan bot (api-plan "auth.test" nil "auth_test" :retry true :timeout-seconds 15)))
  (if (me :ok)
    (do (set bot-user-id (get-in me [:body "user_id"]))
      (set team-id (get-in me [:body "team_id"])))
    (eprint "slack: auth.test failed (" (me :error) "); mention-gated channels reject every ask until the lane restarts"))
  (def host (make-host (slack-platform :bot-user-id bot-user-id :threads threads) section
                       # Every write the host makes is told to the thread
                       # board: the threads it answers in and what it says there.
                       :executor (board-noting-executor bot) :owners owners
                       :policy (slack-inbound-policy
                                 :allowed-workspaces (config-string-list section "allowed_workspaces")
                                 :allowed-channels allowed-channels
                                 :allowed-users allowed-users
                                 :require-mention (config-boolean section "require_mention" true)
                                 :free-response-channels (config-string-list section "free_response_channels")
                                 :require-mention-channels (config-string-list section "require_mention_channels")
                                 :ignored-channels (config-string-list section "ignored_channels")
                                 :mention-patterns (config-string-list section "mention_patterns")
                                 :mention-groups (config-string-list section "mention_groups")
                                 :allow-bots (config-enum section "allow_bots" "none" ["none" "mentions" "all"])
                                 :dm-policy (config-enum section "dm_policy" "allow" ["allow" "disabled"])
                                 :group-policy (config-enum section "group_policy" "allow" ["allow" "disabled"])
                                 :bot-user-id bot-user-id)))
  (def adapter @{:host host :app-executor app :bot-token bot-token :bot-user-id bot-user-id
                 :threads threads :names @{} :heard-ms 0 :team-id team-id
                 :channels allowed-channels
                 :catch-up-minutes (config-integer section "catch_up_minutes" 60 :min 0)
                 :heard-until-ms nil :heard-saved-ms 0
                 :debug-reconnects (config-boolean section "debug_reconnects" false)})
  (var stop-board nil)
  (run-host host "socket" (fn [stop?] (slack-socket-lap adapter stop?))
            :on-start (fn [] (set slack-adapter adapter) (set stop-board (start-slack-board adapter section)))
            :on-stop (fn []
                       (when stop-board (try (stop-board) ([_] nil)) (set stop-board nil))
                       (when (= slack-adapter adapter) (set slack-adapter nil)))))
