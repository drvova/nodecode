# channel-discord/probe.janet -- what the token can see, and the
# channels.discord section a setup reads.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (probe.lisp). The read-only
# half of onboarding -- save the one write below: probe-channel resolves the
# secret the way start-channel does, asks Discord who the bot is, who made
# it and where it may speak, and answers a text -- never the token -- so
# channel, user and role ids are picked by name. The one write: when the
# bot's Message Content intent is off, the probe switches the limited flag
# on (PATCH /applications/@me), the switch an operator would otherwise hunt
# for on the Bot page.

(def probed-channel-types "GUILD_TEXT and GUILD_ANNOUNCEMENT: where a text message can land." [0 5])
(def probed-guilds-cap "The most guilds one probe reads." 10)
(def probe-shown "How many channels one guild line names before it counts the rest." 30)

(def message-content-flags
  "GATEWAY_MESSAGE_CONTENT, or its _LIMITED twin (granted under 100 servers)."
  (bor (blshift 1 18) (blshift 1 19)))

(def message-content-limited
  "GATEWAY_MESSAGE_CONTENT_LIMITED: the Message Content Intent of an app in
  fewer than 100 servers, the switch on its Bot page."
  (blshift 1 19))

(def limited-intent-flags
  "GATEWAY_PRESENCE_LIMITED, GATEWAY_GUILD_MEMBERS_LIMITED and
  GATEWAY_MESSAGE_CONTENT_LIMITED: the only flags Discord lets an app write
  on itself (PATCH /applications/@me)."
  (bor (blshift 1 13) (blshift 1 15) (blshift 1 19)))

(def invite-permissions
  "What the invite link asks for, as the hub's invite asks it:
  326420778048 -- view, send, history, react, attach, embed links, manage
  threads, create public threads, send in threads, and voice's connect and
  speak."
  326420778048)

(def administrator-permission "ADMINISTRATOR (1 << 3): every permission, closing threads among them." (int/u64 8))
(def manage-threads-permission "MANAGE_THREADS (1 << 34): what closing a done thread takes, the board's included." (int/u64 "17179869184"))

(def people-channels-cap "The most text channels whose recent messages name the people offered." 30)
(def people-channels-per-guild "The most of one server's text channels read for its people." 8)

(defn invite-url
  "The link that adds APPLICATION-ID's bot to a server the operator picks,
  with invite-permissions and its slash commands."
  [application-id]
  (string "https://discord.com/oauth2/authorize?client_id=" application-id
          "&scope=bot%20applications.commands&permissions=" (string/format "%d" invite-permissions)))

(defn probe-text-channels
  "The text channels a guild's channel read EXECUTION answered: none when
  it failed."
  [execution]
  (filter |(index-of (json-integer $ "type") probed-channel-types)
          (or (and execution (execution :ok) (probe-array (execution :body))) [])))

(defn probe-guilds
  "@{:problem :guilds :me :fetch :lonely} with SECTION's token: the line
  saying why nothing further was read, else nil; the first
  probed-guilds-cap guilds as [id name channels-execution]; the /users/@me
  execution; the probe's request, (fetch path &opt method body); lonely
  when the token is good and the bot is in no server yet."
  [section &opt executor timeout]
  (def executor (or executor executor-override
                    (make-discord-executor :api-base (config-string section "api_base" discord-rest-api-base)
                                           :token (resolve-channel-secret section "bot_token"))))
  (defn fetch [path &opt method body]
    (execute-plan executor (rest-plan (or method "GET") path "probe" false (or timeout 15) body)))
  (def me (fetch "/users/@me"))
  (def guilds (and (me :ok) (fetch "/users/@me/guilds")))
  (def listed (and guilds (guilds :ok) (probe-array (guilds :body))))
  (def lonely (truthy? (and listed (empty? listed))))
  @{:problem (cond (not (me :ok))
                   (string "bot token: " (if (= 401 (me :status))
                                       "unauthorized (401): the token is wrong or revoked; reset it on the Bot page of the developer portal and save the new one"
                                       (probe-failure me)))
                   (not (guilds :ok)) (string "guilds: " (probe-failure guilds))
                   (or (nil? listed) lonely) "guilds: none yet - open the invite link and pick a server")
    :guilds (seq [g :in (slice (or listed []) 0 (min probed-guilds-cap (length (or listed []))))
                  :let [id (json-string g "id")]]
              [id (json-string g "name") (fetch (string "/guilds/" id "/channels"))])
    :me me :fetch fetch :lonely lonely})

(defn probe-application
  "The bot's app as GET /applications/@me answers it through FETCH, or nil."
  [fetch]
  (def application (fetch "/applications/@me"))
  (when (and (application :ok) (dictionary? (application :body))) (application :body)))

(defn application-makers
  "Who made APPLICATION (an /applications/@me body): its team's members,
  else its owner, as [[id name] ...]."
  [application]
  (if-let [team (and (dictionary? (application "team")) (application "team"))]
    (seq [m :in (json-array team "members") :let [user (and (dictionary? m) (m "user"))] :when (dictionary? user)]
      [(json-string user "id") (json-string user "username")])
    (if-let [owner (and (dictionary? (application "owner")) (application "owner"))]
      @[[(json-string owner "id") (json-string owner "username")]]
      @[])))

(defn message-content-line
  "[LINE WORDS]: whether APPLICATION's bot reads message content, as a line
  and the few words the check's summary carries. When its intent is off,
  FETCH switches it on first (the limited flag only), and the line says
  which way that went. An app in 100 servers or more needs Discord's review
  instead, and Discord's refusal says so."
  [application fetch]
  (def flags (or (json-integer application "flags") 0))
  (if (not (zero? (band flags message-content-flags)))
    ["intents: message content granted" "message content on"]
    (let [patch (fetch "/applications/@me" "PATCH"
                       @{"flags" (bor (band flags limited-intent-flags) message-content-limited)})
          now (and (patch :ok) (json-integer (patch :body) "flags"))]
      (if (and now (not (zero? (band now message-content-flags))))
        ["intents: message content switched on (it was off)" "message content switched on"]
        [(string "intents: message content not granted, and Discord would not switch it on ("
                 (if (patch :ok) "it answered without it" (probe-failure patch))
                 ") - enable Message Content Intent on the Bot page, or keep require_mention true")
         "message content off"]))))

(defn guild-threads-line
  "Whether the bot may close threads in GUILD-ID, as [LINE CAN], or nil
  when its roles could not be read: its server-wide permissions
  (@everyone's and its roles') holding Manage Threads or Administrator."
  [guild-id guild-name bot-id fetch]
  (def member (fetch (string "/guilds/" guild-id "/members/" bot-id)))
  (def roles (fetch (string "/guilds/" guild-id "/roles")))
  (when (and (member :ok) (roles :ok))
    (def held [guild-id ;(or (and (dictionary? (member :body)) (json-array (member :body) "roles")) [])])
    (var bits (int/u64 0))
    (each role (or (probe-array (roles :body)) [])
      (when (index-of (json-string role "id") held)
        (def p (json-string role "permissions"))
        (set bits (bor bits (int/u64 (if (and p (not (empty? p)) (all |(<= 48 $ 57) p)) p "0"))))))
    (def quoted (string/format "%j" (or guild-name "?")))
    (if (= (int/u64 0) (band bits (bor administrator-permission manage-threads-permission)))
      [(string "threads: cannot close them in " quoted " - give its role Manage Threads, or invite it again with the link above") false]
      [(string "threads: can close them in " quoted) true])))

(defn probe-channel
  "What the token in SECTION can see, as lines: the bot's identity and who
  made it, whether it reads message content (switched on when it was off),
  its invite link, and each guild with its text channels and whether it
  may close threads there. The second value
  is all that on one line, what a setup walk folds the step into; nil for a
  token that does not answer. The answer never carries the token."
  [section &opt executor]
  (def {:problem problem :guilds guilds :me me :fetch fetch :lonely lonely} (probe-guilds section executor))
  (def lines @[])
  (def application (and (me :ok) (probe-application fetch)))
  (def body (me :body))
  (def bot-id (and (me :ok) (json-string body "id")))
  (def makers (if application (map |($ 1) (application-makers application)) []))
  (var who nil)
  (var content nil)
  (def closes @[])
  (def stuck @[])
  (when (me :ok)
    # A bot still on the old discriminators reads nodecode#4821.
    (def discriminator (json-string body "discriminator"))
    (array/push lines (string "bot token: ok — bot " (json-string body "username")
                              (if (and discriminator (not= discriminator "0")) (string "#" discriminator) "")
                              " (id " bot-id ")"
                              (if (empty? makers) "" (string ", made by " (string/join makers ", ")))))
    (set who (string (json-string body "username") (if (empty? makers) "" (string ", made by " (string/join makers ", "))))))
  (when application
    (def [line words] (message-content-line application fetch))
    (array/push lines line)
    (set content words)
    (array/push lines (string "invite: " (invite-url (or (json-string application "id") bot-id)))))
  (when problem (array/push lines problem))
  (each [id name channels] guilds
    (def text (probe-text-channels channels))
    (def shown (slice text 0 (min probe-shown (length text))))
    (array/push lines
                (string "guild " (string/format "%j" (or name "?")) " (id " id "): "
                        (cond (not (channels :ok)) (string "channels: " (probe-failure channels))
                              (empty? text) "no text channels"
                              (string (string/join (map |(string "#" (json-string $ "name") " " (json-string $ "id")) shown) ", ")
                                      (if (> (length text) probe-shown) (string ", +" (- (length text) probe-shown) " more") "")))))
    (when-let [[line can] (and bot-id (guild-threads-line id name bot-id fetch))]
      (array/push lines line)
      (array/push (if can closes stuck) name)))
  (def names (map |($ 1) guilds))
  [(string/join lines "\n")
   (when who
     (string who (if content (string " · " content) "")
             (if lonely " · in no server yet"
               (string " · in " (string/join (slice names 0 (min 3 (length names))) ", ")
                       (if (> (length names) 3) (string " +" (- (length names) 3) " more") "")))
             (cond (not (empty? stuck)) (string " · cannot close threads in " (string/join stuck ", "))
                   (not (empty? closes)) " · can close threads"
                   "")))])

(defn probe-lonely-wait
  "What the operator does while the bot of ME (its /users/@me execution) is
  in no server: open its invite link."
  [me fetch]
  (def bot (me :body))
  (def application (probe-application fetch))
  (string (json-string bot "username") " is in no server yet. Add it to one: open\n  "
          (invite-url (or (and application (json-string application "id")) (json-string bot "id")))))

(defn probe-channel-choices
  "The text channels the token in SECTION can post to, as [[id label] ...]
  with the server named in the label -- what a setup offers for
  allowed_channels. A bot in no server yet offers none, and says to wait
  for it there (:wait, the invite link). Refuses in the probe's own words
  when the token is wrong."
  [section &opt executor]
  (def {:problem problem :guilds guilds :me me :fetch fetch :lonely lonely} (probe-guilds section executor))
  (cond lonely [@[] {:wait (probe-lonely-wait me fetch)}]
        problem (config-error problem)
        [(seq [[_ name channels] :in guilds c :in (probe-text-channels channels)]
           [(json-string c "id") (string "#" (json-string c "name") "  " name)])
         {:found (string (json-string (me :body) "username") " is in " (string/join (map |($ 1) guilds) ", "))}]))

(defn probe-people
  "The people to offer by name, as [[id label] ...]: whoever made
  APPLICATION first, then the people (never bots) who wrote lately in the
  text channels of GUILDS -- the first people-channels-per-guild of each,
  at most people-channels-cap in all. Who is in a server needs the
  privileged members intent; who wrote in it needs only Read Message
  History, which the invite asks for."
  [guilds fetch application]
  (def people (seq [[id name] :in (if application (application-makers application) [])]
                [id (string name "  made the app")]))
  (var read 0)
  (each [_ name channels] guilds
    (def text (probe-text-channels channels))
    (each c (slice text 0 (min people-channels-per-guild (length text)))
      (when (< read people-channels-cap)
        (++ read)
        (def messages (fetch (string "/channels/" (json-string c "id") "/messages?limit=50")))
        (when (messages :ok)
          (each m (or (probe-array (messages :body)) [])
            (def author (and (dictionary? m) (dictionary? (m "author")) (m "author")))
            (def id (and author (json-string author "id")))
            (when (and id (not= true (author "bot")) (not (find |(= id ($ 0)) people)))
              (array/push people [id (string (json-string author "username") "  " name)])))))))
  people)

(defn- probe-people-choices [section default executor]
  (def {:problem problem :guilds guilds :fetch fetch :lonely lonely} (probe-guilds section executor))
  (when (and problem (not lonely)) (config-error problem))
  (def application (probe-application fetch))
  (def people (probe-people guilds fetch application))
  (if (and default application)
    [people {:default (map |($ 0) (application-makers application))}]
    people))

(defn probe-owner-choices
  "Who may own the bot, by name (probe-people), whoever made the app the
  default an unset owner takes."
  [section &opt executor]
  (probe-people-choices section true executor))

(defn probe-user-choices
  "Who may drive the bot, by name (probe-people)."
  [section &opt executor]
  (probe-people-choices section false executor))

(defn probe-role-choices
  "The roles of the bot's servers a member may drive it by, as [[id label]
  ...]: every role but @everyone and the ones an integration manages."
  [section &opt executor]
  (def {:problem problem :guilds guilds :fetch fetch :lonely lonely} (probe-guilds section executor))
  (when (and problem (not lonely)) (config-error problem))
  (def out @[])
  (each [id name] guilds
    (def roles (fetch (string "/guilds/" id "/roles")))
    (when (roles :ok)
      (each role (or (probe-array (roles :body)) [])
        (def role-id (json-string role "id"))
        (unless (or (= role-id id) (= true (role "managed")))
          (array/push out [role-id (string "@" (json-string role "name") "  " name)])))))
  out)

(define-section ["channels" "discord"]
  {:guide "discord.com/developers/applications: New Application, and give it a name; on its Bot page: Reset Token, then Copy — nothing else on Discord's side: the check below switches on Message Content and makes the invite link"
   :check probe-channel
   :one-of [["bot_token_env" "bot_token_file"]]
   :any-of [["allowed_channels" "allowed_users" "allowed_roles"]]
   :fields
   [["bot_token_env" :env :doc "environment variable holding the bot token"]
    ["bot_token_file" :path :doc "file holding the bot token"]
    ["allowed_channels" :list :doc "channel ids the bot answers in" :choices probe-channel-choices]
    ["owner" :list :doc "the operator's user id, whose word is standing policy in the room" :choices probe-owner-choices]
    ["allowed_users" :list :doc "user ids allowed to drive the bot" :choices probe-user-choices]
    ["allowed_roles" :list :doc "role ids: a server member holding any one may drive the bot as a listed user does (in the server; a direct message carries no roles)" :choices probe-role-choices]
    ["allow_bots" :choice :options ["none" "mentions" "all"] :default "none" :doc "other bots' messages: none ignores them, mentions answers one that @mentions this bot, all treats them as people's; the bot's own are always ignored"]
    ["pairing" :boolean :default true :doc "a direct message from someone not allowed is answered with a pairing code, and the operator is told; /channels lets them in with it, and takes it back"]
    ["allowed_guilds" :list :doc "server ids; empty admits every server the bot is in"]
    ["require_mention" :boolean :default true :doc "default for channels not listed below: answer when @mentioned, replied to, or in a DM; false answers every unlisted channel and needs the Message Content intent"]
    ["free_response_channels" :list :choices probe-channel-choices :doc "channel ids where every allowed human message may open a turn"]
    ["require_mention_channels" :list :choices probe-channel-choices :doc "channel ids where a message must mention or reply to the bot"]
    ["ignored_channels" :list :choices probe-channel-choices :doc "channel ids the bot reads neither as prompts nor room context"]
    ["mention_patterns" :list :doc "case-insensitive wake words that address the bot in mention-gated channels"]
    ["other_addressees" :list :doc "names other than the bot's that a message may open by addressing (\"ada, ...\"); such a message is observed, never answered"]
    ["dm_policy" :choice :options ["allow" "disabled"] :default "allow" :doc "direct messages"]
    ["group_policy" :choice :options ["allow" "disabled"] :default "allow" :doc "group direct messages"]
    ["thread_behavior" :choice :options ["create_per_message" "reply_in_place" "disabled"] :default "create_per_message" :doc "create_per_message, the default: an ask typed in a plain channel opens a thread for itself, off its own message and named after it, and the answer lives there (needs Create Public Threads); reply_in_place: the flat surface, one lane per message; disabled: the flat surface, and an ask typed inside a thread is refused"]
    ["flat_channels" :list :choices probe-channel-choices :doc "channel ids that keep the flat surface even with threads on; a thread's parent matches"]
    ["reactions" :boolean :default false :doc "mark each ask on the message itself: 👀 from admission through the working turn, then ✅ when its answer lands or ❌ when it fails; needs Add Reactions"]
    ["stream" :boolean :default true :doc "the model's words reach the room as it writes them, a message edited as it grows; the answer still posts fresh, pinging its asker, and its draft goes; false, each round's words arrive whole"]
    ["voice_replies" :choice :options ["off" "on" "tts"] :default "off" :doc "an answer comes as a voice message too, below its words: on, to an ask said in a voice message; tts, to every ask; off, never; /voice sets it for one room"]
    ["turn_budget_minutes" :integer :default 0 :doc "minutes an ask's turn may run: past them its tool calls are refused and it answers with what it has; 0, the default, caps nothing"]
    ["answer_words" :integer :default 0 :doc "the most words one answer posts, code blocks aside: the lane is told so, and a longer answer is cut down by its own model before it posts, the whole one attached as a file; 0, the default, caps nothing"]
    ["room_tokens" :integer :default 40000 :doc "the most history the room keeps, in estimated tokens (the provider counts about a quarter more); past it the older half is evicted, so every ask opens on at most this much; 0 keeps everything"]
    ["catch_up_minutes" :integer :default 60 :doc "after the bot was away — a restart, a machine that was off — read what the channels said in the last this-many minutes of it and answer the asks it missed, each marked as late; 0 never"]
    ["soul_file" :path :doc "a SOUL.md whose text is the room's standing persona"]
    ["board_channel" :string :choices probe-channel-choices :doc "a channel the bot keeps one message in, edited in place: every open thread it started, by who moves next (needs you, no answer, running, done); a done thread closes after 48 hours quiet, any other after 7 days"]
    # Voice needs none of these: /voice join sits beside whoever typed it.
    # Discord requires its end-to-end encryption (DAVE) for voice now; it is
    # mls.janet and dave.janet here, nothing fetched.
    ["voice_channel_id" :string :doc "a voice channel of the bot's own: voice_autojoin sits in it, and a join from /voice by someone in no voice channel; absent, the bot sits only beside whoever asks or whom it follows"]
    ["voice_text_channel_id" :string :choices probe-channel-choices :doc "the channel the voice lane talks through — its transcript, status and answers; defaults to the voice channel's own chat"]
    ["voice_speakers" :list :doc "user ids whose speech opens a turn; empty falls back to allowed_users, then owner, then whoever joined it from /voice"]
    ["voice_autojoin" :boolean :default false :doc "sit in the voice channel whenever somebody is in it: join when the first person comes in, leave when the last one goes; false waits for /voice join"]
    ["voice_follow" :list :doc "user ids the bot follows into voice: it joins the channel the first of them sits in, moves when they move, and leaves when they leave"]
    ["voice_idle_minutes" :integer :default 5 :doc "a seat a join from /voice took is given up after this many minutes with nobody speaking to the bot; 0 stays"]]})
