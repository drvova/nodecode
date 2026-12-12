# channel-discord/gateway.janet -- the Discord Gateway session reducer, what
# the gateway teaches the adapter, and its dispatches as the kit's
# candidates. Pure but for the knowledge tables it keeps.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (gateway.lisp). The protocol
# state machine -- hello, identify, resume, heartbeat, close -- is kept
# pure: a session and a payload in, the next session and the actions to
# take out. All I/O is adapter.janet's. Actions are tuples:
#   [:send PAYLOAD] [:start-heartbeat INTERVAL-MS] [:reconnect RESUME? REASON]
#   [:fatal REASON] [:ready SESSION-ID APPLICATION-ID] [:resumed]
#   [:dispatch PAYLOAD]
# The connection asks for JSON frames, uncompressed (encoding=json, no
# compress parameter), and identifies as one shard, as upstream does.

(use-cell "channel-kit")

(def discord-gateway-url "wss://gateway.discord.gg/?v=10&encoding=json")

(def op-dispatch 0)
(def op-heartbeat 1)
(def op-identify 2)
(def op-resume 6)
(def op-reconnect 7)
(def op-invalid-session 9)
(def op-hello 10)
(def op-heartbeat-ack 11)

(def heartbeat-ack-grace-ms
  "How long a heartbeat may go unacknowledged before the connection is taken
  for dead: Discord acknowledges within milliseconds."
  15000)

(def fatal-close-codes
  "Closes no reconnect mends: a bad token (4004), a bad shard (4010, 4011),
  a bad API version (4012), bad or disallowed intents (4013, 4014)."
  [4004 4010 4011 4012 4013 4014])

(def resumable-close-codes [1000 1001 1006 1011 4000 4001])

# ------------------------------------------------------------ json reads

(defn json-string
  "The non-empty string at PATH in D, or nil."
  [d & path]
  (def v (and (dictionary? d) (get-in d path)))
  (when (and (string? v) (not (empty? v))) v))

(defn json-integer
  "The whole number at PATH in D, or nil."
  [d & path]
  (def v (and (dictionary? d) (get-in d path)))
  (when (and (number? v) (= v (math/floor v))) v))

(defn json-array
  "The array at PATH in D, or an empty one."
  [d & path]
  (def v (and (dictionary? d) (get-in d path)))
  (if (indexed? v) v []))

# ------------------------------------------------------------ the session

(defn initial-gateway-session
  "A session that has never connected."
  []
  {:connection "disconnected" :sequence nil :session-id nil :resume-gateway-url nil
   :application-id nil :last-heartbeat-ack true})

(defn- with
  "SESSION with KVS (key value ...) set; a nil value clears its key."
  [session & kvs]
  (def t (merge @{} session))
  (each [key value] (partition 2 kvs) (put t key value))
  (table/to-struct t))

(defn- reset-session [session]
  (with session :sequence nil :session-id nil :resume-gateway-url nil))

(defn can-resume?
  "Whether SESSION carries what a resume needs."
  [session]
  (truthy? (and (session :session-id) (session :sequence))))

(defn gateway-url-with-params
  "URL with v=10 and encoding=json guaranteed in its query, the parameters
  already there kept in order."
  [url]
  (def q (string/find "?" url))
  (def base (if q (string/slice url 0 q) url))
  (def params (if q (filter |(not (empty? $)) (string/split "&" (string/slice url (inc q)))) @[]))
  (def names (map |(first (string/split "=" $)) params))
  (def out (array ;params))
  (each [k v] [["v" "10"] ["encoding" "json"]]
    (unless (index-of k names) (array/push out (string k "=" v))))
  (string base (if (string/find "/" base (+ 3 (or (string/find "://" base) -3))) "" "/") "?" (string/join out "&")))

(defn identify-payload
  "Opcode 2: who the bot is and which INTENTS it asks for."
  [token intents]
  @{"op" op-identify
    "d" @{"token" token "intents" intents "large_threshold" 50
          "properties" @{"os" "nodecode" "browser" "nodecode" "device" "nodecode"}}})

(defn resume-payload
  "Opcode 6: the session SESSION names, picked up where its sequence left it."
  [token session]
  @{"op" op-resume "d" @{"token" token "session_id" (or (session :session-id) "") "seq" (or (session :sequence) 0)}})

(defn heartbeat-payload
  "Opcode 1 carrying the last sequence, or an explicit null for none."
  [session]
  @{"op" op-heartbeat "d" (or (session :sequence) :null)})

(defn heartbeat-tick
  "[SESSION ACTION] for the beat ELAPSED-MS after the last one was sent: a
  beat once INTERVAL-MS has passed since an acknowledged one, a reconnect
  once the last one went unacknowledged past the grace -- else nil. The
  grace catches a socket that died without closing."
  [session elapsed-ms interval-ms]
  (cond
    (not (session :last-heartbeat-ack))
    (when (>= elapsed-ms (min interval-ms heartbeat-ack-grace-ms))
      (def next (with session :connection "reconnecting"))
      [next [:reconnect (can-resume? next) "heartbeat_ack_timeout"]])
    (>= elapsed-ms interval-ms)
    (let [next (with session :last-heartbeat-ack false)]
      [next [:send (heartbeat-payload next)]])))

(defn payload-op [payload] (json-integer payload "op"))

(defn dispatch-data
  "PAYLOAD's d object when PAYLOAD is a dispatch of EVENT, else nil."
  [payload event]
  (and (= op-dispatch (payload-op payload)) (= event (get payload "t"))
       (dictionary? (payload "d")) (payload "d")))

(defn reduce-gateway-payload
  "[SESSION ACTIONS] for one inbound gateway PAYLOAD. RESUME-REQUESTED: the
  lap reconnected to pick its session up again."
  [session payload token intents &opt resume-requested]
  (var next (with session :sequence (or (json-integer payload "s") (session :sequence))))
  (def op (payload-op payload))
  (def actions @[])
  (cond
    (= op op-hello)
    (let [interval (or (json-integer payload "d" "heartbeat_interval") 45000)
          resume (and resume-requested (can-resume? next))]
      (set next (with next :connection (if resume "resuming" "identifying") :last-heartbeat-ack true))
      (array/push actions [:start-heartbeat interval])
      (array/push actions [:send (if resume (resume-payload token next) (identify-payload token intents))]))
    (= op op-heartbeat-ack)
    (set next (with next :last-heartbeat-ack true))
    # Discord may ask for a beat at once.
    (= op op-heartbeat)
    (array/push actions [:send (heartbeat-payload next)])
    (= op op-reconnect)
    (do (set next (with next :connection "reconnecting"))
      (array/push actions [:reconnect (can-resume? next) "discord_gateway_reconnect"]))
    (= op op-invalid-session)
    (let [resume (and (= true (payload "d")) (can-resume? next))]
      (unless resume (set next (reset-session next)))
      (set next (with next :connection "reconnecting"))
      (array/push actions [:reconnect resume "discord_gateway_invalid_session"]))
    (= op op-dispatch)
    (let [event (payload "t")]
      (when (= event "READY")
        (when-let [sid (json-string payload "d" "session_id")]
          (set next (with next :connection "ready" :session-id sid
                          :resume-gateway-url (json-string payload "d" "resume_gateway_url")
                          :application-id (or (json-string payload "d" "application" "id") (next :application-id))))
          (array/push actions [:ready sid (next :application-id)])))
      (when (= event "RESUMED")
        (set next (with next :connection "ready"))
        (array/push actions [:resumed]))
      (array/push actions [:dispatch payload])))
  [next actions])

(defn reduce-gateway-close
  "[SESSION ACTION] for a socket closed with CODE: a fatal code stops the
  lane, never spinning a reconnect loop; a resumable one with a session to
  resume picks it up; anything else identifies afresh."
  [session code]
  (if (index-of code fatal-close-codes)
    [(with (reset-session session) :connection "fatal") [:fatal (string "discord_gateway_fatal_close_" code)]]
    (let [resume (and (can-resume? session) (truthy? (index-of code resumable-close-codes)))
          next (with (if resume session (reset-session session)) :connection "reconnecting")]
      [next [:reconnect resume (string "discord_gateway_close_" code)]])))

# ------------------------------------------------------------ thread knowledge
# A MESSAGE_CREATE inside a thread names the thread channel and nothing
# above it, so the adapter learns the thread set from the events that do
# carry it: GUILD_CREATE's active threads, THREAD_CREATE / THREAD_UPDATE /
# THREAD_DELETE as they come, and a starter message's own thread field.

(def known-threads "Thread channel id -> its parent channel id." @{})
(def thread-owners "Thread channel id -> the id of the user who opened it." @{})
(def channel-topics "Channel id -> the topic its admins set." @{})

(defn note-thread-channel
  "THREAD, a thread channel object, into known-threads with its parent and
  into thread-owners with its opener. Answers its id, or nil."
  [thread]
  (when-let [id (json-string thread "id")]
    (put known-threads id (or (json-string thread "parent_id") (known-threads id)))
    (when-let [owner (json-string thread "owner_id")] (put thread-owners id owner))
    id))

(defn thread-channel-parent
  "The parent channel of thread ID, or nil when the adapter has not heard of it."
  [id]
  (and id (known-threads id)))

(defn note-channel-topic
  "CHANNEL's topic into channel-topics, or its absence."
  [channel]
  (when-let [id (json-string channel "id")]
    (def topic (json-string channel "topic"))
    (put channel-topics id (when (and topic (not (util/blank? topic))) topic))))

(defn channel-topic [id] (and id (channel-topics id)))

(defn note-channel-dispatches
  "Keep the thread set and the topics in step with PAYLOAD, any dispatch.
  Answers true for an event it kept."
  [payload]
  (when (= op-dispatch (payload-op payload))
    (def name (payload "t"))
    (def data (payload "d"))
    (case name
      "GUILD_CREATE" (do (each t (json-array data "threads") (note-thread-channel t))
                       (each c (json-array data "channels") (note-channel-topic c))
                       true)
      "THREAD_CREATE" (do (note-thread-channel data) true)
      "THREAD_UPDATE" (do (note-thread-channel data) true)
      "CHANNEL_CREATE" (do (note-channel-topic data) true)
      "CHANNEL_UPDATE" (do (note-channel-topic data) true)
      "THREAD_DELETE" (when-let [id (json-string data "id")]
                        (put known-threads id nil) (put thread-owners id nil) true)
      "CHANNEL_DELETE" (when-let [id (json-string data "id")] (put channel-topics id nil) true)
      nil)))

# ------------------------------------------------------------ self knowledge
# A Discord mention is an entity reference, and the bot is two entities: its
# user, and the managed role Discord made for it, offered beside the user in
# every picker. A room that picks the role has addressed the bot, so the
# roles it holds are kept here -- read at start (rest.janet) and kept in
# step with the gateway: GUILD_CREATE's member list, the bot's own
# GUILD_MEMBER_UPDATE (sent whatever the intents), its own messages.

(def self-role-ids "Role id -> the guild it belongs to, or true where that is not known." @{})

(defn discord-self-role-ids
  "The roles the bot itself holds: what makes <@&id> a mention."
  []
  (sort (keys self-role-ids)))

(defn note-self-roles
  "Remember ROLE-IDS as roles that address the bot; with GUILD, as the whole
  set it holds there now. Answers the whole set."
  [role-ids &opt guild]
  (when guild
    (eachp [id in] (table/clone self-role-ids) (when (= in guild) (put self-role-ids id nil))))
  (each id (or role-ids [])
    (when (and (string? id) (not (empty? id))) (put self-role-ids id (or guild true))))
  (discord-self-role-ids))

# Which bots a role reaches. A ping of a role that several bots hold names
# them all, as a line that @mentions each would: the kit makes them the
# thread's peers (discord-mentioned-bots). Discord's message names the role,
# never its holders, so the connection keeps, per guild, the bots it has
# seen and the roles each carries -- from the member list (read-guild-roster,
# rest.janet, read again before a role ping routes), member updates, and the
# member object on every message a bot posts.

(def guild-bots
  "Guild id -> @{bot user id [USERNAME ROLE-IDS]}: the bots the guild holds
  and the roles each carries, as this connection last saw them."
  @{})

(defn note-guild-member
  "Learn what USER -- a user object -- holds in GUILD: ROLES, the role ids of
  its member object there. The bot's own are what addresses it there
  (note-self-roles); a bot's are the roles a ping reaches it by. USER's id."
  [guild user roles bot-user-id]
  (def id (and (dictionary? user) (json-string user "id")))
  (def roles (filter string? (or roles [])))
  (when (and guild id)
    (when (= id bot-user-id) (note-self-roles roles guild))
    (when (or (= id bot-user-id) (= true (user "bot")))
      (unless (guild-bots guild) (put guild-bots guild @{}))
      (put (guild-bots guild) id [(or (json-string user "username") id) roles]))
    id))

(defn forget-role
  "ROLE, deleted from GUILD, no longer addresses the bot or reaches any bot."
  [guild role]
  (when role
    (put self-role-ids role nil)
    (when-let [bots (and guild (guild-bots guild))]
      (eachp [id [name held]] (table/clone bots)
        (put bots id [name (filter |(not= role $) held)])))))

(defn note-self-dispatches
  "Keep what addresses the bot, and which roles reach which bots, in step
  with PAYLOAD: GUILD_CREATE's members, a GUILD_MEMBER_UPDATE, the author of
  a guild MESSAGE_CREATE, a role deleted. Answers true for an event it read."
  [payload bot-user-id]
  (when (and bot-user-id (= op-dispatch (payload-op payload)) (dictionary? (payload "d")))
    (def data (payload "d"))
    (defn member [guild user roles]
      (note-guild-member guild user roles bot-user-id))
    (case (payload "t")
      "GUILD_CREATE" (do (each m (json-array data "members")
                           (member (json-string data "id") (get m "user") (json-array m "roles")))
                       true)
      "GUILD_MEMBER_UPDATE" (do (member (json-string data "guild_id") (data "user") (json-array data "roles")) true)
      "MESSAGE_CREATE" (when (dictionary? (data "member"))
                         (member (json-string data "guild_id") (data "author") (json-array data "member" "roles"))
                         true)
      "GUILD_ROLE_DELETE" (do (forget-role (json-string data "guild_id") (json-string data "role_id")) true)
      nil)))

# ------------------------------------------------------------ snowflakes

(def discord-epoch-ms "The instant a snowflake counts its milliseconds from." 1420070400000)

(defn- digits? [s] (and (string? s) (not (empty? s)) (all |(<= 48 $ 57) s)))

(defn snowflake-ms
  "The Unix milliseconds the snowflake ID was minted at, or nil. A snowflake
  outgrows a double's integers, so its upper bits are read off its digits."
  [id]
  (when (digits? id)
    (def n (int/u64 id))
    (+ discord-epoch-ms (scan-number (string (div n (int/u64 4194304)))))))

(defn snowflake-seconds
  "The Unix seconds the snowflake ID was minted at, or nil."
  [id]
  (when-let [ms (snowflake-ms id)] (math/floor (/ ms 1000))))

(defn ms-snowflake
  "The smallest snowflake minted at Unix milliseconds MS, as its digits."
  [ms]
  (string (* (int/u64 (- (math/floor ms) discord-epoch-ms)) (int/u64 4194304))))

(defn snowflake<
  "Whether snowflake A was made before snowflake B."
  [a b]
  (if (= (length a) (length b)) (< a b) (< (length a) (length b))))

# ------------------------------------------------------------ what a message carries

(def discord-file-hosts
  "The hosts Discord serves a message's files from."
  ["cdn.discordapp.com" "media.discordapp.net"])

(var file-hosts
  "The hosts an attachment is fetched from: Discord's own, and the configured
  api_base's, set at each start."
  discord-file-hosts)

(defn url-host
  "The host URL names, lowercased, or nil."
  [url]
  (try (string/ascii-lower ((http/parse-url url) :host)) ([_] nil)))

(defn file-host?
  "Whether URL names one of file-hosts: the bot's own fetch never reaches an
  address a payload named, this machine's own included."
  [url]
  (truthy? (when-let [h (url-host url)] (index-of h file-hosts))))

(defn discord-attachments
  "MESSAGE's attachments as the candidate's: the url to fetch, the declared
  type, filename and size, the attachment's own id, and the seconds a voice
  message declares (a video is a file to open, never a recording). A url on
  a host that is not Discord's is not fetched. Nil when it carries none."
  [message]
  (def entries
    (seq [a :in (json-array message "attachments")
          :let [url (json-string a "url") type (json-string a "content_type")]
          :when url
          :when (or (file-host? url)
                    (do (tasks/log "discord: an attachment at " (url-host url) " is not fetched: not a Discord host") false))]
      (def e @{"id" (json-string a "id") "url" url "media_type" type
               "filename" (or (json-string a "filename") "") "size" (or (json-integer a "size") 0)})
      (when (and (number? (get a "duration_secs")) (not (and type (string/has-prefix? "video/" (string/ascii-lower type)))))
        (put e "seconds" (a "duration_secs")))
      e))
  (unless (empty? entries) entries))

(defn- trimmed [v] (when (and (string? v) (not (util/blank? v))) (string/trim v)))

(defn discord-one-embed-text
  "One rich embed as \"[embed] ...\", or nil for a link or media preview and
  an embed that carries no text. CONTENT, the message's words, keeps a url
  it already shows from being said twice."
  [embed &opt content]
  (when (dictionary? embed)
    (def kind (json-string embed "type"))
    (when (or (nil? kind) (= kind "rich"))
      (def description (trimmed (get embed "description")))
      (def fields (seq [f :in (json-array embed "fields")
                        :let [n (trimmed (get f "name")) v (trimmed (get f "value"))]
                        :when (or n v)]
                    (cond (and n v) (string n ": " v) n n v)))
      (def url (trimmed (get embed "url")))
      (def extra-url (and url (not (and (string? content) (string/find url content)))
                          (not (and description (string/find url description))) url))
      (def parts (filter truthy? [(trimmed (get-in embed ["author" "name"])) (trimmed (get embed "title"))
                                  description ;fields (trimmed (get-in embed ["footer" "text"])) extra-url]))
      (unless (empty? parts) (string "[embed] " (string/join parts " | "))))))

(defn discord-embeds-text
  "MESSAGE's rich embeds, each one \"[embed] ...\" line, or nil."
  [message]
  (def lines (filter truthy? (map |(discord-one-embed-text $ (message "content")) (json-array message "embeds"))))
  (unless (empty? lines) (string/join lines "\n")))

(def discord-said-types
  "The message types a member's words arrive as: DEFAULT and REPLY. Every
  other type is the platform's notice of a deed."
  [0 19])

(def discord-user-names "Discord user id -> the username a mention of that user reads as." @{})

(defn note-discord-users
  "Learn the usernames of DATA's author and of everyone it mentions."
  [data]
  (when (> (length discord-user-names) 10000) (table/clear discord-user-names))
  (each user [(get data "author") ;(json-array data "mentions")]
    (when-let [id (json-string user "id") name (json-string user "username")]
      (put discord-user-names id name))))

(defn discord-role-mentions
  "The role ids DATA's message pings, <@&id>, in the order it pings them."
  [data]
  (def text (or (json-string data "content") ""))
  (def ids @[])
  (var at 0)
  (var hit nil)
  (while (set hit (string/find "<@&" text at))
    (def end (string/find ">" text hit))
    (if (nil? end) (break))
    (def id (string/slice text (+ hit 3) end))
    (when (and (not (empty? id)) (all |(<= 48 $ 57) id) (not (index-of id ids))) (array/push ids id))
    (set at (inc hit)))
  ids)

(defn discord-role-bots
  "The bots other than BOT-USER-ID that hold a role DATA's message pings, in
  its guild: @[[ID NAME] ...], oldest account first -- the order every bot
  reading the same message agrees on."
  [data bot-user-id]
  (def guild (json-string data "guild_id"))
  (def roles (and guild (discord-role-mentions data)))
  (def bots (and roles (not (empty? roles)) (guild-bots guild)))
  (if bots
    (sort (seq [[id [name held]] :pairs bots
                :when (and (not= id bot-user-id) (some |(index-of $ roles) held))]
            [id name])
          (fn [a b] (snowflake< (a 0) (b 0))))
    @[]))

(defn discord-mentioned-bots
  "The bots DATA mentions other than BOT-USER-ID, as source.mentioned_bots
  carries them -- [{id, name}] -- or nil when it names none: each bot it
  @mentions, in the order mentioned, then each other bot holding a role it
  pings (discord-role-bots)."
  [data bot-user-id]
  (def named (seq [user :in (json-array data "mentions")
                   :let [id (and (dictionary? user) (json-string user "id"))]
                   :when (and id (not= id bot-user-id) (= true (user "bot")))]
               [id (or (json-string user "username") id)]))
  (def bots [;named ;(filter (fn [[id]] (not (find |(= id ($ 0)) named))) (discord-role-bots data bot-user-id))])
  (unless (empty? bots) (seq [[id name] :in bots] @{"id" id "name" name})))

(defn discord-bot-presence
  "What PAYLOAD shows of a bot at work that no route reads, or nil:
  [:post USER NAME THREAD MESSAGE] for a message a bot -- this one too --
  posted in a thread; [:seen USER KEY] for an eye another bot left, KEY the
  thread or else the message it sits on, or a message another bot edited in
  a thread."
  # The routes drop all of these: a bot's reaction and a bot's edit are no
  # line to answer. They are how an ask's owner shows the others it works,
  # and who posted in a thread last is who owns its next unnamed line.
  [payload bot-user-id]
  (when (and (= op-dispatch (payload-op payload)) (dictionary? (payload "d")))
    (def data (payload "d"))
    (defn thread-of [channel]
      (and channel (or (json-string data "parent_id") (thread-channel-parent channel)) channel))
    (case (payload "t")
      "MESSAGE_CREATE"
      (let [user (json-string data "author" "id")
            thread (thread-of (json-string data "channel_id"))
            message (json-string data "id")]
        (when (and user thread message (or (= user bot-user-id) (= true (get-in data ["author" "bot"]))))
          [:post user (json-string data "author" "username") thread message]))
      "MESSAGE_UPDATE"
      (let [user (json-string data "author" "id")
            thread (thread-of (json-string data "channel_id"))]
        (when (and user thread (not= user bot-user-id) (= true (get-in data ["author" "bot"])))
          [:seen user thread]))
      "MESSAGE_REACTION_ADD"
      (let [user (json-string data "user_id")
            channel (json-string data "channel_id")
            message (json-string data "message_id")]
        (when (and user channel message (not= user bot-user-id) (= true (get-in data ["member" "user" "bot"])))
          [:seen user (or (thread-of channel) message)]))
      nil)))

(defn discord-message-candidate
  "DATA, the d of a MESSAGE_CREATE or MESSAGE_UPDATE, as the candidate the
  kit admits: the words, the attachments, the reply gesture, and where it
  was said. Nil for an object with no channel, and for Discord's notice of
  a deed."
  [data bot-user-id]
  (when (dictionary? data)
    (def channel-id (json-string data "channel_id"))
    (def parent (or (json-string data "parent_id") (json-string data "channel" "parent_id")
                    (thread-channel-parent channel-id)))
    (def thread (or (json-string data "thread_id") (and parent channel-id)))
    (def guild (json-string data "guild_id"))
    (def ref (let [r (data "referenced_message")] (when (dictionary? r) r)))
    # A forward carries its original whole as a snapshot: what was forwarded
    # is what the person said, and the pointer is no reply gesture.
    (def forwarded (and (= 1 (json-integer data "message_reference" "type"))
                        (let [snaps (json-array data "message_snapshots")]
                          (and (not (empty? snaps)) (dictionary? (get-in snaps [0 "message"])) (get-in snaps [0 "message"])))))
    (def own (or (json-string data "content") ""))
    (def own-embeds (discord-embeds-text data))
    (def forwarded-embeds (and forwarded (discord-embeds-text forwarded)))
    (def embeds (if (and own-embeds forwarded-embeds) (string own-embeds "\n" forwarded-embeds) (or own-embeds forwarded-embeds)))
    (def type (json-integer data "type"))
    (when-let [t (data "thread")] (note-thread-channel t))
    (note-discord-users data)
    (when (and channel-id (or (nil? type) (index-of type discord-said-types)))
      (def chat-kind (cond thread "thread" guild "channel" "direct_message"))
      (def candidate
        @{"text" (if forwarded
                   (let [said (or (json-string forwarded "content") "")]
                     (string (if (empty? own) "" (string own "\n")) "[forwarded message]"
                             (if (empty? said) "" (string " " said))))
                   own)
          "attachments" (let [mine (discord-attachments data) theirs (and forwarded (discord-attachments forwarded))]
                          (if theirs (array/concat @[] (or mine []) theirs) mine))
          "reply" (and ref @{"id" (or (json-string ref "id") "") "user_id" (json-string ref "author" "id")
                             "user_name" (json-string ref "author" "username")
                             "text" (or (json-string ref "content") "")
                             "embed_text" (discord-embeds-text ref)
                             "attachments" (discord-attachments ref)})
          "source" @{"platform" "discord" "chat_kind" chat-kind "workspace_id" guild
                     "channel_id" channel-id "parent_channel_id" (when thread (or parent channel-id))
                     "thread_id" (and thread channel-id)
                     "user_id" (json-string data "author" "id") "user_name" (json-string data "author" "username")
                     "message_id" (json-string data "id")
                     "sent_at" (snowflake-seconds (json-string data "id"))
                     # The reply gesture: Discord's own pointer to another
                     # message, the branch structure of a flat channel.
                     "reply_to_message_id" (and (not forwarded) (json-string data "message_reference" "message_id"))
                     "addressed" (truthy? (and bot-user-id (= bot-user-id (json-string data "referenced_message" "author" "id"))))
                     "is_bot" (= true (get-in data ["author" "bot"]))
                     # The other bots the message names beside this one: a
                     # person's ask makes them the thread's peers.
                     "mentioned_bots" (discord-mentioned-bots data bot-user-id)
                     "role_ids" (let [r (get-in data ["member" "roles"])] (when (indexed? r) r))}})
      (when embeds (put candidate "embed_text" embeds))
      candidate)))

(defn route-discord-message
  "The candidate for a MESSAGE_CREATE dispatch, or nil for every other payload."
  [payload &named bot-user-id]
  (discord-message-candidate (dispatch-data payload "MESSAGE_CREATE") bot-user-id))

(defn route-discord-message-update
  "The candidate for a MESSAGE_UPDATE whose typed edit (edited_timestamp)
  makes a person's message something said to the bot -- INVOLVES?, the
  room's own mention rule, over its new words -- or nil."
  [payload &named bot-user-id involves?]
  (def data (dispatch-data payload "MESSAGE_UPDATE"))
  (def content (and data (json-string data "content")))
  (when (and content (json-string data "edited_timestamp") (dictionary? (data "author"))
             (not= true (get-in data ["author" "bot"])) (not (util/blank? content))
             involves? (involves? content))
    (discord-message-candidate data bot-user-id)))

(def discord-has-thread "HAS_THREAD: a thread hangs off the message." 32)

(defn route-discord-thread-restatement
  "{:channel-id C :message-id M} when PAYLOAD, a MESSAGE_UPDATE, restates
  message M of channel C without the thread the bot opened on it -- Discord
  writes a link preview's update from the copy it took before the thread
  opened, and clients then drop the thread's link -- else nil."
  [payload &named bot-user-id]
  (def data (dispatch-data payload "MESSAGE_UPDATE"))
  (def id (and data (json-string data "id")))
  (def channel (and data (json-string data "channel_id")))
  (def flags (and data (json-integer data "flags")))
  (when (and id channel flags bot-user-id (zero? (band flags discord-has-thread))
             (= channel (thread-channel-parent id)) (= bot-user-id (thread-owners id)))
    {:channel-id channel :message-id id}))

(defn interaction-thread-parent
  "The parent of the thread an interaction's DATA comes from, or nil."
  [data]
  (def channel-id (json-string data "channel_id"))
  (or (thread-channel-parent channel-id)
      (and (index-of (json-integer data "channel" "type") [10 11 12]) (json-string data "channel" "parent_id"))))

(defn press-data
  "What a component press in the INTERACTION_CREATE object DATA carries
  back: the picked option's value for a select, the custom_id for a button."
  [data]
  (if (= 3 (json-integer data "data" "component_type"))
    (let [values (json-array data "data" "values")]
      (and values (not (empty? values)) (string? (first values)) (first values)))
    (json-string data "data" "custom_id")))

(def native-select-types "USER, ROLE, MENTIONABLE and CHANNEL selects: Discord's own pickers." [5 6 7 8])

(defn picked-line
  "The line a press in DATA says (said-line), or nil for no choice's: after
  it, a native picker's picked ids, a word each."
  [data]
  (when-let [line (said-line (press-data data))]
    (if (index-of (json-integer data "data" "component_type") native-select-types)
      (string/join [line ;(filter |(and (string? $) (all |(<= 48 $ 57) $)) (or (json-array data "data" "values") []))] " ")
      line)))

(defn modal-text
  "The text the person typed in the modal whose submit is the
  INTERACTION_CREATE object DATA: the value of its one text input, in an
  action row or a label."
  [data]
  (label found
    (each row (or (json-array data "data" "components") [])
      (def inputs (or (and (dictionary? row) (indexed? (row "components")) (row "components"))
                      (and (dictionary? row) (dictionary? (row "component")) [(row "component")])
                      []))
      (each input inputs
        (when (and (dictionary? input) (= "text" (input "custom_id")))
          (return found (input "value")))))
    nil))

(defn route-discord-interaction
  "The candidate for an INTERACTION_CREATE that is an application command
  -- its text the slash line the command's name spells -- or a press on a
  choice a message carries -- its text the line the choice says, pressed,
  its answer an edit of the message pressed: placed as a message typed
  where it was run is, addressed by construction, carrying the
  interaction's id, token and application -- the return path its answer
  goes through. Nil for every other payload."
  [payload]
  (def data (dispatch-data payload "INTERACTION_CREATE"))
  (def kind (and data (json-integer data "type")))
  # The submit of the modal a press on a row that asks opened
  # (interaction-modal-plan): the row's line with what was typed after it.
  (def asked (and (= kind 5) (asked-line (json-string data "data" "custom_id") (modal-text data))))
  (def pressed (or asked (and (= kind 3) (picked-line data))))
  (def name (and (= kind 2) (json-string data "data" "name")))
  (def channel-id (and data (json-string data "channel_id")))
  (when (and (or name pressed) channel-id)
    (def parent (interaction-thread-parent data))
    (def guild (json-string data "guild_id"))
    (def user (or (get-in data ["member" "user"]) (data "user")))
    (def source @{"platform" "discord" "chat_kind" (cond parent "thread" guild "channel" "direct_message")
                  "workspace_id" guild "channel_id" channel-id "parent_channel_id" parent
                  "thread_id" (and parent channel-id)
                  "user_id" (json-string user "id") "user_name" (json-string user "username")
                  "interaction_id" (json-string data "id") "interaction_token" (json-string data "token")
                  "application_id" (json-string data "application_id")
                  "addressed" true "is_bot" (= true (get user "bot"))
                  "role_ids" (let [r (get-in data ["member" "roles"])] (when (indexed? r) r))})
    # The modal's submit is the answer to its ask, never a second ask.
    (when asked (put source "asked" true))
    (when pressed
      (put source "pressed" true)
      (put source "press_data" (press-data data))
      (put source "reply_to_message_id" (json-string data "message" "id"))
      (put source "card_text" (json-string data "message" "content"))
      (put source "card_flags" (json-integer data "message" "flags")))
    @{"text" (or pressed (string "/" name)) "source" source}))

(defn route-discord-control
  "The kit's normal control press for an INTERACTION_CREATE that is a press
  on a message's component, or nil for every other payload. A press on a
  choice routes as the line it says (route-discord-interaction), tried
  first."
  [payload]
  (def data (dispatch-data payload "INTERACTION_CREATE"))
  (def pressed (and data (press-data data)))
  (def user (and data (or (get-in data ["member" "user"]) (data "user"))))
  (when (and (= 3 (json-integer data "type")) pressed)
    @{:id (json-string data "id") :token (json-string data "token")
      :application-id (json-string data "application_id") :data pressed
      :user-id (json-string user "id")
      :user-name (or (json-string user "global_name") (json-string user "username"))
      :message-id (json-string data "message" "id")
      :channel-id (json-string data "channel_id")}))

(defn reaction-emoji-text
  "The emoji a reaction dispatch carries as the room reads it: the
  character for a unicode reaction, :name: for a guild's own."
  [data]
  (def name (json-string data "emoji" "name"))
  (def id (json-string data "emoji" "id"))
  (if id (string ":" (or name id) ":") name))

(defn route-discord-reaction
  "The candidate for a MESSAGE_REACTION_ADD or MESSAGE_REACTION_REMOVE
  dispatch -- the emoji its text, the message it was left on its reply
  gesture -- or nil: the bot's own, another bot's, any other payload."
  [payload &named bot-user-id]
  (def added (dispatch-data payload "MESSAGE_REACTION_ADD"))
  (def data (or added (dispatch-data payload "MESSAGE_REACTION_REMOVE")))
  (def user-id (and data (json-string data "user_id")))
  (def message-id (and data (json-string data "message_id")))
  (def channel-id (and data (json-string data "channel_id")))
  (def emoji (and data (reaction-emoji-text data)))
  (def bot? (and data (= true (get-in data ["member" "user" "bot"]))))
  (when (and user-id message-id channel-id emoji (not= user-id bot-user-id) (not bot?))
    (def parent (thread-channel-parent channel-id))
    (def thread (and parent channel-id))
    (def guild (json-string data "guild_id"))
    @{"text" emoji
      "source" @{"platform" "discord" "chat_kind" (cond thread "thread" guild "channel" "direct_message")
                 "workspace_id" guild "channel_id" channel-id "parent_channel_id" (and thread parent)
                 "thread_id" thread "user_id" user-id
                 "user_name" (json-string data "member" "user" "username")
                 "reply_to_message_id" message-id "reaction" (if added "add" "remove")
                 "addressed" (truthy? (and bot-user-id (= bot-user-id (json-string data "message_author_id"))))
                 "is_bot" bot?
                 "role_ids" (let [r (get-in data ["member" "roles"])] (when (indexed? r) r))}}))

# ------------------------------------------------------------ the policy

(defn discord-inbound-policy
  "The kit policy over Discord's rooms: guilds and channels by id (a thread
  matches its own, its parent's), a mention as <@id>, <@!id>, a role the bot
  holds as <@&role>, or a wake word -- each outside code."
  [&named allowed-guilds allowed-channels allowed-users allowed-roles dm-policy group-policy
   require-mention free-response-channels require-mention-channels ignored-channels
   mention-patterns allow-bots thread-behavior bot-user-id]
  (make-inbound-policy
    :allowed-scopes allowed-guilds :allowed-channels allowed-channels
    :allowed-users allowed-users :allowed-roles allowed-roles
    :dm-policy (if (= dm-policy "disabled") :disabled :enabled)
    :group-policy (if (= group-policy "disabled") :disabled :enabled)
    :thread-policy (if (= thread-behavior :disabled) :disabled :enabled)
    :require-mention require-mention
    :free-response-channels free-response-channels
    :require-mention-channels require-mention-channels
    :ignored-channels ignored-channels
    :mention-target bot-user-id
    :mention-test (fn [text target]
                    (def prose (string/ascii-lower (text-outside-code (or text ""))))
                    (or (discord-mention? text target (discord-self-role-ids))
                        (truthy? (some |(and (string? $) (not (empty? $)) (string/find (string/ascii-lower $) prose))
                                       (or mention-patterns [])))))
    :allow-bots (case allow-bots "all" :all "mentions" :mentions :none)
    :self-id bot-user-id
    :channel-match :discord
    :reasons {:scope-not-allowed "guild_not_allowed"
              :thread-not-supported "threads_disabled"
              :mention-required-without-user "mention_required_without_bot_user"}))
