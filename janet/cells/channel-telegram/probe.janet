# channel-telegram/probe.janet -- what a token can see, and the
# channels.telegram section a setup reads.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-telegram (probe.lisp). The probe reads
# getMe and, without consuming anything, getUpdates: the bot's identity and
# the chats that have written to it -- never the token.

(defn- chats-problem
  "Why the probe lists no chat, or nil."
  [me updates chats &opt report]
  (cond
    (not (me :ok))
    (string "token: " (case (me :status)
                        401 "unauthorized (401): the token is wrong or revoked; ask @BotFather for a new one (/token) and save it"
                        # The Bot API answers a token of the wrong shape (no
                        # bot id, a cut copy) as a path it does not know.
                        404 "not found (404): Telegram knows no bot by this token; copy the whole token @BotFather gave (digits, a colon, then the rest) and paste it again"
                        (probe-failure me)))
    (and (not (updates :ok)) (= 409 (updates :status)))
    (string "chats: the telegram lane is running and holds the update stream; its chats are in /channels"
            (if report " and every user line carries the [m.. u.. r..] handles" ""))
    (not (updates :ok)) (string "chats: " (probe-failure updates))
    (empty? chats)
    (string "chats: none have written to the bot yet — "
            (if report "have the operator send it a message, then probe again" "send it a message, then try again"))))

(defn probe-reads
  "[ME UPDATES CHATS] with SECTION's token."
  [section &opt executor timeout]
  (def token (resolve-channel-secret section "token"))
  (def executor (or executor executor-override
                    (make-telegram-executor :api-base (config-string section "api_base" telegram-api-base) :token token)))
  (defn post [path body] (execute-plan executor (bot-plan path body (or timeout 15) false "probe")))
  (def me (post "/getMe" @{}))
  (def updates (if (me :ok) (post "/getUpdates" @{"timeout" 0 "limit" 100}) @{:ok false :status 0 :error "not read"}))
  (def chats @[])
  (each u (or (and (updates :ok) (get-in updates [:body "result"])) [])
    (def message (or (u "message") (u "edited_message") (u "channel_post")))
    (def chat (and (dictionary? message) (message "chat")))
    (def id (and chat (chat "id")))
    (when (and id (not (find |(= id ($ :id)) chats)))
      (array/push chats @{:id id :kind (chat "type")
                          :name (or (chat "title") (chat "username") (chat "first_name"))
                          :from-id (get-in message ["from" "id"])
                          :from-name (or (get-in message ["from" "username"]) (get-in message ["from" "first_name"]))})))
  [me updates chats])

(defn probe-channel
  "What the token in SECTION can see, as lines: the bot's identity and the
  chats that have written to it."
  [section &opt executor]
  (def [me updates chats] (probe-reads section executor))
  (def lines @[])
  (when (me :ok)
    (array/push lines (string "token: ok — bot @" (get-in me [:body "result" "username"])
                              " (id " (number-string (get-in me [:body "result" "id"])) ")")))
  (if-let [problem (chats-problem me updates chats true)]
    (array/push lines problem)
    (each c chats
      (array/push lines (string "chat " (string/format "%j" (or (c :name) "?")) " (" (c :kind) ", chat id " (number-string (c :id))
                                (if (c :from-name) (string ", from " (c :from-name)) "")
                                (if (c :from-id) (string " user id " (number-string (c :from-id))) "") ")"))))
  (string/join lines "\n"))

(defn- update-chats [section]
  (def [me updates chats] (probe-reads section))
  (when-let [problem (chats-problem me updates chats)] (config-error problem))
  chats)

(defn probe-chat-choices
  "The chats that wrote to the bot as [[chat-id label] ...]."
  [section]
  (seq [c :in (update-chats section)]
    [(number-string (c :id)) (string (or (c :name) "?") "  " (c :kind))]))

(defn probe-user-choices
  "The users who wrote to the bot as [[user-id label] ...], each once."
  [section]
  (def out @[])
  (each c (update-chats section)
    (def id (number-string (c :from-id)))
    (when (and id (not (find |(= id ($ 0)) out))) (array/push out [id (or (c :from-name) "?")])))
  out)

(define-section ["channels" "telegram"]
  {:guide "message @BotFather: /newbot, then copy the token it answers with — it is kept in a file or an environment variable, never in the config; for a group, /setprivacy Disable lets the bot read every group message (else keep require_mention true and mention it), then add the bot to the group; send the bot a message first: a chat is picked by name only once it has written to the bot, and not while a running lane is reading it."
   :check probe-channel
   :one-of [["token_env" "token_file"]]
   :any-of [["allowed_chats" "allowed_users"]]
   :fields
   [["token_env" :env :doc "environment variable holding the bot token"]
    ["token_file" :path :doc "file holding the bot token"]
    ["allowed_chats" :list :doc "chat ids; a group's is negative, a private chat's is the user's id" :choices probe-chat-choices]
    ["allowed_users" :list :doc "user ids allowed to drive the bot" :choices probe-user-choices]
    ["board_chat" :string :choices probe-chat-choices :doc "a chat the bot keeps one message in, edited in place: every open forum topic it opened, by who moves next (needs you, no answer, running, done); a done topic closes after 48 hours quiet, any other after 7 days"]
    ["owner" :list :doc "the operator's user id, whose word is standing policy in the chat" :choices probe-user-choices]
    ["pairing" :boolean :default true :doc "a private chat from someone not allowed is answered with a pairing code, and the operator is told; /channels lets them in with it"]
    ["allowed_roles" :list :doc "a group member's standing that lets them drive the bot as a listed user does: administrator (every admin, the creator too) or creator; read off the group's admin list every five minutes, and nothing in a private chat"]
    ["allowed_threads" :list :doc "forum topic ids; empty admits every topic"]
    ["require_mention" :boolean :default true :doc "in groups, answer when @mentioned or replied to"]
    ["free_response_chats" :list :choices probe-chat-choices :doc "chat ids where every allowed message may open a turn, mention or not (the bot must read every group message: /setprivacy Disable)"]
    ["require_mention_chats" :list :choices probe-chat-choices :doc "chat ids where a message must mention or reply to the bot even when require_mention is false"]
    ["ignored_chats" :list :choices probe-chat-choices :doc "chat ids the bot reads neither as asks nor as context"]
    ["mention_patterns" :list :doc "case-insensitive wake words that address the bot as its @handle does, anywhere in a line"]
    ["other_addressees" :list :doc "names other than the bot's that a line may open by addressing (\"ada, ...\"); such a line is observed, never answered"]
    ["thread_behavior" :choice :options ["create_per_message" "reply_in_place" "disabled"] :default "create_per_message" :doc "in a forum group where the bot may manage topics, an ask opens a topic of its own named from its first words (create_per_message); reply_in_place and disabled answer where it was typed; groups that are no forum and private chats always answer in place"]
    ["flat_channels" :list :choices probe-chat-choices :doc "forum chat ids where asks are answered in place even with create_per_message"]
    ["catch_up_minutes" :integer :default 60 :doc "after the bot was away — a restart, a machine that was off — answer the asks Telegram kept from the last this-many minutes, each marked as late, and skip older ones; 0 answers none of them"]
    ["max_concurrent_turns" :integer :default 4 :doc "turns that may run at once across every chat; more wait their turn"]
    ["status_update_ms" :integer :default 2000 :doc "how often a running turn's card is edited, in ms"]
    ["text_chunk_limit" :integer :default 16384 :doc "the most characters one message carries; a longer answer comes in parts"]
    ["delivery_workers" :integer :default 4 :doc "fibers that post to Telegram at once"]
    ["bot_username" :string :doc "hydrated from getMe when unset"]
    ["reactions" :boolean :default false :doc "mark each ask on the message itself: 👀 from admission through the working turn, then 👍 when its answer lands, 👎 when it fails"]
    ["stream" :boolean :default true :doc "the model's words show on the turn's card as it writes them; the answer still posts fresh, notifying its asker"]
    ["voice_replies" :choice :options ["off" "on" "tts"] :default "off" :doc "an answer comes as a voice message too, below its words: on, to an ask said in a voice message; tts, to every ask; off, never"]
    ["turn_budget_minutes" :integer :default 0 :doc "minutes an ask's turn may run: past them it is stopped and says so; 0, the default, caps nothing"]
    ["room_tokens" :integer :default 40000 :doc "the most history the chat keeps, in estimated tokens; past it the older half is evicted, so every ask opens on at most this much; 0 keeps everything"]
    ["soul_file" :path :doc "a SOUL.md whose text is the chat's standing persona"]]})
