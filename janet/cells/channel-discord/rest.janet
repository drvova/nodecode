# channel-discord/rest.janet -- Discord REST v10 request plans, the roles
# the bot holds, and the executor that carries the Bot authorization.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (rest.lisp). Pure plan builders
# (tested against the kit's recording executor) plus the live executor.
# 2000-character chunks; allowed_mentions {parse: []} on every message so
# nothing a model writes can ping a role, a bystander or @everyone; a
# quote-reply on the first chunk only, which alone pings its asker; every
# message flagged SUPPRESS_EMBEDS so a link stays a link; a typing POST the
# kit re-asserts. Rate limits: a 429 carries {"retry_after": seconds} in
# its body, which the kit's retry loop waits out (discord-retry-after-ms);
# a 429 code 30046 is an old message's spent edits, held off, not retried.

(def discord-rest-api-base "https://discord.com/api/v10")
(def discord-message-content-limit 2000)
(def discord-public-thread-type "Discord's PUBLIC_THREAD." 11)
(def discord-suppress-embeds "SUPPRESS_EMBEDS." 4)
(def discord-ephemeral "EPHEMERAL: an interaction's answer its asker alone sees." 64)

(def discord-message-content-intent "MESSAGE_CONTENT, the privileged intent the Developer Portal grants." 32768)

(def discord-default-intents
  "GUILDS | GUILD_VOICE_STATES | GUILD_MESSAGES | GUILD_MESSAGE_REACTIONS |
  DIRECT_MESSAGES | DIRECT_MESSAGE_REACTIONS | MESSAGE_CONTENT, upstream's
  set."
  (bor 1 128 512 1024 4096 8192 discord-message-content-intent))

(def discord-without-content-detail
  "What the channel status says while the lane runs without MESSAGE_CONTENT."
  "message content intent not granted in the Developer Portal: answering mentions, replies and DMs only")

(defn intents-without-refused
  "The intents to identify with again after the gateway closed with CODE,
  or nil when the close leaves nothing to retry with. 4014 is a privileged
  intent the portal has not granted: without MESSAGE_CONTENT Discord still
  sends a mention's words, a reply's and a DM's -- the whole of a room that
  requires a mention -- so the lane carries on with that. A 4014 with the
  intent already dropped stays fatal."
  [code intents]
  (when (and (= code 4014) (not (zero? (band intents discord-message-content-intent))))
    (band intents (bnot discord-message-content-intent))))

(defn target-rest-channel
  "Where a REST call about TARGET lands: its thread when it has one."
  [target]
  (or (target :thread-id) (target :channel-id)))

(defn percent-encode
  "TEXT percent-encoded as UTF-8, the unreserved characters kept."
  [text]
  (def out @"")
  (each c (string text)
    (if (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (index-of c [45 46 95 126]))
      (buffer/push-byte out c)
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

# ------------------------------------------------------------ messages

(defn message-body
  "One message's JSON body: CONTENT, flagged SUPPRESS_EMBEDS, pinging only
  MENTIONS and -- with PING -- the author of REPLY-TO, quote-replying
  REPLY-TO in the channel the POST lands in (Discord refuses a reference to
  another channel)."
  [target content &named reply-to ping mentions]
  (def allowed @{"parse" @[]})
  (when (and mentions (not (empty? mentions))) (put allowed "users" (array ;mentions)))
  (when (and reply-to ping) (put allowed "replied_user" true))
  (def body @{"content" content "flags" discord-suppress-embeds "allowed_mentions" allowed})
  (when reply-to
    (put body "message_reference" @{"message_id" reply-to "channel_id" (target-rest-channel target)
                                    "fail_if_not_exists" false}))
  body)

(defn discord-message-plan
  "One chunk posted: REPLY-TO quote-replies the ask on chunk 1 only -- later
  chunks read as its continuation -- and PING notifies its asker there;
  MENTIONS ride the first chunk, where the kit spelled them. Retried: a post
  that fails is an answer lost."
  [target chunk &named reply-to ping mentions timeout-seconds]
  (def first? (= 1 (chunk :index)))
  (rest-plan "POST" (string "/channels/" (target-rest-channel target) "/messages")
             (if (> (chunk :total) 1)
               (string "send_message_chunk_" (chunk :index) "_of_" (chunk :total))
               "send_message")
             true timeout-seconds
             (message-body target (chunk :text) :reply-to (and first? reply-to) :ping ping
                           :mentions (and first? mentions))))

(defn edit-message-plan
  "PATCH one message's words: a status line settling in place. RETRY opts
  into 5xx/429 retries: a running update leaves it off (the next beat
  supersedes it), the settle turns it on."
  [target message-id text &named retry timeout-seconds]
  (rest-plan "PATCH" (string "/channels/" (target-rest-channel target) "/messages/" message-id)
             "edit_message" retry timeout-seconds
             @{"content" text "allowed_mentions" @{"parse" @[]}}))

(defn delete-message-plan
  "DELETE one message: a status line retired once its answer landed.
  Retried: a status line outliving its answer is a duplicate."
  [target message-id &named timeout-seconds]
  (rest-plan "DELETE" (string "/channels/" (target-rest-channel target) "/messages/" message-id)
             "delete_message" true timeout-seconds))

(defn typing-plan
  "Discord shows `is typing...' for about ten seconds per POST; the kit's
  beat re-asserts it while a turn runs. Not retried."
  [target &named timeout-seconds]
  (rest-plan "POST" (string "/channels/" (target-rest-channel target) "/typing")
             "typing_indicator" false timeout-seconds))

(defn thread-create-plan
  "POST /channels/<parent>/messages/<message>/threads: a public thread hung
  off the ask's own message, named NAME -- or, with no MESSAGE-ID, a public
  thread of the channel's own. A TARGET naming a thread renames it. A
  create is not retried: a retry after an answer lost in transit would
  open a second thread on the same message."
  [target name &named message-id timeout-seconds]
  (if-let [thread (target :thread-id)]
    (rest-plan "PATCH" (string "/channels/" thread) "rename_thread" true timeout-seconds @{"name" name})
    (rest-plan "POST" (string "/channels/" (target :channel-id) (if message-id (string "/messages/" message-id) "") "/threads")
               "create_thread" false timeout-seconds
               (if message-id @{"name" name} @{"name" name "type" discord-public-thread-type}))))

(def discord-thread-exists "Discord's code for a thread asked of a message that already has one." 160004)

(defn discord-thread-of-refusal
  "The thread already hanging off MESSAGE-ID when RESULT is Discord refusing
  to open a second one there, else nil: a thread started from a message
  carries that message's id."
  [result message-id]
  (and (= 400 (result :status)) (dictionary? (result :body))
       (= discord-thread-exists (get (result :body) "code"))
       message-id))

(defn message-read-plan
  "GET one message as the platform holds it now. Retried: a read changes nothing."
  [channel-id message-id &named timeout-seconds]
  (rest-plan "GET" (string "/channels/" channel-id "/messages/" message-id) "read_message" true timeout-seconds))

(defn message-restate-plan
  "PATCH a message's flags as they stand -- SUPPRESS_EMBEDS, the one flag a
  bot may set on another's message -- which Discord answers by restating
  the whole message to every client, its thread included. Retried."
  [channel-id message-id flags &named timeout-seconds]
  (rest-plan "PATCH" (string "/channels/" channel-id "/messages/" message-id) "restate_message" true timeout-seconds
             @{"flags" (band flags discord-suppress-embeds)}))

(defn reaction-plans
  "The bot's one reaction on MESSAGE-ID: PREVIOUS removed first -- Discord
  stacks reactions -- then EMOJI added, or nothing added for nil. Retried:
  the mark holds for the whole turn. The emoji rides the path
  percent-encoded."
  [target message-id emoji &opt previous timeout-seconds]
  (defn plan [method glyph label]
    (rest-plan method (string "/channels/" (target-rest-channel target) "/messages/" message-id
                              "/reactions/" (percent-encode glyph) "/@me")
               label true timeout-seconds))
  (unless (= previous emoji)
    (array/concat @[] (if previous [(plan "DELETE" previous "remove_reaction")] [])
                  (if emoji [(plan "PUT" emoji "add_reaction")] []))))

# ------------------------------------------------------------ commands and interactions

(defn discord-command-name?
  "Discord's rule for a command name: 1-32 of lowercase letters, digits,
  `-' and `_'."
  [name]
  (truthy? (and (string? name) (<= 1 (length name) 32)
                (all |(or (<= 97 $ 122) (<= 48 $ 57) (= $ 45) (= $ 95)) name))))

(defn- clip-bytes [text limit]
  (if (<= (length text) limit) text
    (string/slice text 0 (do (var i limit) (while (and (> i 0) (= 0x80 (band (text i) 0xC0))) (-- i)) i))))

(defn commands-plan
  "PUT /applications/<id>/commands: the bulk overwrite that makes ENTRIES
  ({:name :description}) the application's global command menu. A name
  Discord would refuse is left out -- one bad name fails the whole sync --
  and a description is cut to Discord's 100, never empty. A command takes
  no option: picked from the menu it answers what it offers. Retried."
  [application-id entries &named timeout-seconds]
  (rest-plan "PUT" (string "/applications/" application-id "/commands") "set_commands" true timeout-seconds
             (seq [e :in entries :when (discord-command-name? (e :name))]
               @{"name" (e :name) "type" 1
                 "description" (clip-bytes (if (util/blank? (e :description)) (e :name) (e :description)) 100)})))

(defn interaction-callback-plan
  "POST /interactions/<id>/<token>/callback carrying BODY: the one answer an
  interaction takes. Not retried: a late one is refused as unknown."
  [interaction-id token body label &opt timeout-seconds]
  (rest-plan "POST" (string "/interactions/" interaction-id "/" token "/callback") label false timeout-seconds body))

(defn interaction-response-plan
  "An interaction's answer, in two steps: with TEXT nil, the deferred
  callback (type 5) -- the person sees the bot thinking and the
  interaction stays open fifteen minutes -- PRIVATE flagging it ephemeral,
  their answer alone; with TEXT, PATCH of the held response's @original
  into the answer. Nil for a CANDIDATE that is no interaction."
  [candidate text &named private timeout-seconds]
  (def id (source-field candidate "interaction_id"))
  (def token (source-field candidate "interaction_token"))
  (def application (source-field candidate "application_id"))
  (cond
    (not (and id token)) nil
    (nil? text) (interaction-callback-plan id token
                                           (if private @{"type" 5 "data" @{"flags" discord-ephemeral}} @{"type" 5})
                                           "interaction_defer" timeout-seconds)
    application (rest-plan "PATCH" (string "/webhooks/" application "/" token "/messages/@original")
                           "interaction_response" true timeout-seconds
                           @{"content" text "embeds" @[] "allowed_mentions" @{"parse" @[]}})))

# ------------------------------------------------------------ the roles the bot holds

(defn probe-array
  "A top-level JSON array from an execution's body, or nil."
  [body]
  (when (and (indexed? body) (not (string? body))) body))

(defn hydrate-self-roles
  "Ask Discord which roles the bot holds in every guild it is in -- its own
  member object there -- and note them as what addresses it. Answers the
  role ids, or :failed when the guild list could not be read. Blocks: the
  start's fiber, never the gateway's."
  [executor bot-user-id &named timeout-seconds]
  (def guilds (execute-plan executor (rest-plan "GET" "/users/@me/guilds" "hydrate_guilds" false timeout-seconds)))
  (if (not (guilds :ok))
    (do (tasks/log "discord: could not read the bot's guilds (" (guilds :error)
                   "); a <@&role> mention of the bot will read as mention_required")
      :failed)
    (do
      (each g (or (probe-array (guilds :body)) [])
        (when-let [gid (json-string g "id")]
          (def member (execute-plan executor (rest-plan "GET" (string "/guilds/" gid "/members/" bot-user-id)
                                                        "hydrate_self_roles" false timeout-seconds)))
          (when (member :ok) (note-self-roles (filter string? (json-array (member :body) "roles")) gid))))
      (discord-self-role-ids))))

# ------------------------------------------------------------ what a write names

(defn read-back-path
  "The GET whose answer shows what a write to PATH changed, or nil when it
  changed nothing a read can show: a reaction reads back its message, a pin
  the channel's pins, an overwrite its channel, a role its member, a ban
  itself. A snowflake is digits, so a named sub-route is no id."
  [path]
  (def segments (filter |(not (empty? $)) (string/split "/" (first (string/split "?" path)))))
  (defn id? [s] (and (not (empty? s)) (all |(<= 48 $ 57) s)))
  (var found nil)
  (each [keep & shape] [[4 "channels" :id "messages" :id]
                        [4 "channels" :id "messages" :id "reactions" :rest]
                        [3 "channels" :id "pins" :id]
                        [2 "channels" :id "permissions" :id]
                        [4 "guilds" :id "members" :id "roles" :id]
                        [4 "guilds" :id "bans" :id]]
    (def rest? (= :rest (last shape)))
    (def fixed (if rest? (slice shape 0 -2) shape))
    (when (and (nil? found)
               (if rest? (>= (length segments) (length fixed)) (= (length segments) (length shape)))
               (all (fn [[want seg]] (case want :id (id? seg) (= want seg)))
                    (map tuple fixed (slice segments 0 (length fixed)))))
      (set found (string "/" (string/join (slice segments 0 keep) "/")))))
  found)

# ------------------------------------------------------------ the executor

(defn discord-failure-message
  "One failed call in words, naming its audit label, never its URL."
  [plan status detail]
  (string "Discord REST " (plan :method) " " (plan :audit-label) " "
          (case status
            403 (string "forbidden; verify the bot's guild membership, channel permissions, and privileged intents (status 403: " detail ")")
            429 (string "rate limited; retry later (status 429: " detail ")")
            (string "failed with status " status ": " detail))))

(defn discord-retry-after-ms
  "Discord's 429 pacing rides the body as {\"retry_after\": seconds}, a
  float; the header carries it rounded, so the body wins when present."
  [status body headers]
  (def seconds (and (dictionary? body) (get body "retry_after")))
  (when (number? seconds) (math/round (* 1000 (max 0 seconds)))))

(defn discord-edit-spent?
  "Whether Discord refused an edit because the message's edit budget is
  spent: 429 code 30046, an edit to a message over an hour old. The kit
  holds the card rather than following its pacing."
  [result]
  (truthy? (and (= 429 (result :status)) (dictionary? (result :body)) (= 30046 (get (result :body) "code")))))

(defn make-discord-executor
  "The live executor: REST v10 under API-BASE with TOKEN as the Bot
  authorization, which never reaches a failure text."
  [&named api-base token]
  (make-http-executor :base-url (string/trimr (or api-base discord-rest-api-base) "/")
                      :headers {"authorization" (string "Bot " token)
                                "user-agent" "Nodecode Discord Channel Lane"}
                      :redact [token]
                      :failure-message-fn discord-failure-message
                      :retry-after-fn discord-retry-after-ms))
