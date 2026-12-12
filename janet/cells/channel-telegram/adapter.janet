# channel-telegram/adapter.janet -- Bot API updates as candidates, the
# platform the kit posts through, the poll lap, and the start.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-telegram (poll.lisp, adapter.lisp). One
# getUpdates long poll per lap; every message maps to the kit's candidate
# and goes through the host; an edit that newly addresses the bot is the
# ask it became; a message Telegram kept while the bot was away is answered
# within catch_up_minutes, marked late.

(use-organ "organism")
(use-organ "config")

(def late-ms "How old a message may be when the poll reads it and still count as said just now." 60000)

(var telegram-adapter "The live Telegram adapter, or nil when the lane is stopped." nil)
(def telegram-names "user id -> the name they go by, as the chats last showed it." @{})
(def topic-chats "forum topic id -> the chat the chats last showed it in." @{})
(def telegram-forums "chat id -> true for a forum group the live adapter has heard from." @{})

(defn- unix-ms [] (math/floor (* 1000 (os/time))))

(defn reply-to-bot?
  "Whether MESSAGE replies to one of the bot's own messages."
  [message bot-user-id bot-username]
  (def from (get-in message ["reply_to_message" "from"]))
  (truthy? (and (dictionary? from)
                (or (and bot-user-id (= bot-user-id (number-string (from "id"))))
                    (and bot-username (= (string/ascii-lower (string/triml bot-username "@"))
                                         (string/ascii-lower (or (from "username") ""))))))))

(defn telegram-attachment-entry
  "One Bot API file object as a candidate attachment entry, or nil."
  [file media-type filename &opt seconds]
  (when-let [file-id (and (dictionary? file) (file "file_id"))]
    (def e @{"id" (file "file_unique_id") "file_id" file-id
             "media_type" (or (file "mime_type") media-type)
             "filename" (or (file "file_name") filename)
             "size" (or (file "file_size") 0)})
    (when seconds (put e "seconds" (file "duration")))
    e))

(defn telegram-message-attachments
  "MESSAGE's attachments: the largest photo; a voice note, an audio file, a
  round video note (recordings); a video; a document."
  [message]
  (def entries @[])
  (var photo nil)
  (var best -1)
  (each size (or (message "photo") [])
    (when (dictionary? size)
      (def score (or (size "file_size") (* (or (size "width") 0) (or (size "height") 0))))
      (when (>= score best) (set photo size) (set best score))))
  (defn take [e] (when e (array/push entries e)))
  (take (telegram-attachment-entry photo "image/jpeg" "photo.jpg"))
  (each [key media-type filename] [["voice" "audio/ogg" "voice.ogg"] ["audio" "audio/mpeg" "audio.mp3"]
                                   ["video_note" "video/mp4" "video-note.mp4"]]
    (take (telegram-attachment-entry (message key) media-type filename true)))
  (take (telegram-attachment-entry (message "video") "video/mp4" "video.mp4"))
  (take (telegram-attachment-entry (message "document") nil ""))
  (unless (empty? entries) entries))

(defn topic-root
  "The service message that opened the forum topic MESSAGE was typed in, when
  MESSAGE answers nothing else; nil otherwise."
  [message]
  (def ref (message "reply_to_message"))
  (and (dictionary? ref) (message "message_thread_id") (dictionary? (ref "forum_topic_created")) ref))

(defn map-telegram-message
  "One Bot API message object as the shared candidate, or nil without a chat id."
  [message &named bot-user-id bot-username]
  (when-let [chat-id (number-string (get-in message ["chat" "id"]))]
    (def from (or (message "from") @{}))
    (def root (topic-root message))
    (def ref (and (not root) (dictionary? (message "reply_to_message")) (message "reply_to_message")))
    (def chat-type (or (get-in message ["chat" "type"]) "private"))
    (def thread-id (number-string (message "message_thread_id")))
    (def chat-kind (cond thread-id "thread" (= chat-type "private") "direct_message"
                         (index-of chat-type ["group" "supergroup"]) "group" "channel"))
    (def source @{"platform" "telegram" "chat_kind" chat-kind "channel_id" chat-id "thread_id" thread-id
                  "user_id" (number-string (from "id")) "user_name" (or (from "username") (from "first_name"))
                  "message_id" (number-string (message "message_id"))
                  "reply_to_message_id" (and ref (number-string (ref "message_id")))
                  "addressed" (truthy? (and ref (reply-to-bot? message bot-user-id bot-username)))
                  "joined" (truthy? (and root (not (from "is_bot")) (reply-to-bot? message bot-user-id bot-username)))
                  "chat_is_forum" (truthy? (get-in message ["chat" "is_forum"]))
                  "chat_title" (get-in message ["chat" "title"])
                  "is_bot" (truthy? (from "is_bot"))})
    (when (int? (message "date")) (put source "sent_at" (message "date")))
    (when-let [s (or (message "edit_date") (message "date"))] (when (int? s) (put source "sent_ms" (* 1000 s))))
    @{"text" (or (message "text") (message "caption") "")
      "attachments" (telegram-message-attachments message)
      "reply" (when ref @{"id" (number-string (ref "message_id"))
                          "user_id" (number-string (get-in ref ["from" "id"]))
                          "user_name" (or (get-in ref ["from" "username"]) (get-in ref ["from" "first_name"]))
                          "text" (or (ref "text") (ref "caption") "")
                          "attachments" (telegram-message-attachments ref)})
      "source" source}))

(defn telegram-strip-mention
  "TEXT with our own @handle removed, whatever case it was typed in."
  [text username]
  (var t (string text))
  (when (and (string? username) (not (empty? username)))
    (def handle (string/ascii-lower (if (string/has-prefix? "@" username) username (string "@" username))))
    (var at (string/find handle (string/ascii-lower t)))
    (while at
      (set t (string (string/slice t 0 at) (string/slice t (+ at (length handle)))))
      (set at (string/find handle (string/ascii-lower t)))))
  (string/trim t))

(def telegram-api-primer
  "What the lane contract says about reaching Telegram itself."
  (string
    "Telegram's Bot API is open to you as the bot through the telegram_request tool: {\"method\": \"POST\", \"path\": PATH, \"body\": {...}} answers {status, body}. PATH is any Bot API method, e.g. \"/setMessageReaction\", with a JSON body such as {\"chat_id\": <chat>, \"message_id\": 12, \"reaction\": [{\"type\": \"emoji\", \"emoji\": \"👍\"}]}. "
    "A write that only acknowledges — Telegram’s {\"ok\":true,\"result\":true} — comes back with an empty body, since a boolean says the request was accepted and nothing about what is there; pass \"read\": \"/getChat?chat_id=…\" to have the object read fresh afterwards, as state. No read here confirms a MESSAGE: a reaction, an edit and a deletion cannot be checked from this door, so say what you sent and never that it is there. "
    "Bots cannot read chat history — the ids in the user lines are the handles you have. To ping someone, write [their name](tg://user?id=<their user id>) in your answer: Telegram tags and notifies them by that link; a bare name notifies no one. The adapter posts your final answer as a reply to the ask: do not send it again yourself."))

(defn telegram-where-text
  "Where the chat is and who the bot is: the chat, the topic, the kind, the
  bot's handle and id -- whichever are known."
  [candidate bot-username bot-user-id]
  (def target (channel-target candidate))
  (string "Telegram chat " (or (target :channel-id) "unknown")
          (if (target :thread-id) (string ", topic " (target :thread-id)) "")
          (if-let [k (source-field candidate "chat_kind")] (string " (" k ")") "") "."
          (cond bot-username (string " The bot is @" bot-username (if bot-user-id (string ", user id " bot-user-id) "") ".")
                bot-user-id (string " The bot's user id is " bot-user-id ".")
                "")))

(defn telegram-topic-chat
  "The chat the forum topic THREAD-ID is in: the one a lane working there
  names, else the one the chats last showed it in; nil when none, or when
  two lanes in two groups share the id."
  [thread-id]
  (def chats @[])
  (when-let [adapter telegram-adapter]
    (eachp [_ lane] (get-in adapter [:host :lanes])
      (when (= thread-id (get-in lane [:target :thread-id]))
        (unless (index-of (get-in lane [:target :channel-id]) chats)
          (array/push chats (get-in lane [:target :channel-id]))))))
  (cond (> (length chats) 1) nil
        (= 1 (length chats)) (first chats)
        (topic-chats thread-id)))

(defn telegram-forum? [chat-id] (truthy? (and chat-id (telegram-forums chat-id))))

(defn telegram-platform
  "The Telegram platform: Bot API plans, rich messages in 16384-character
  chunks, the @handle mention, per-chat message ids, a typing beat that
  lives about five seconds, reactions set in one call, the command menu as
  setMyCommands, inline buttons answered with answerCallbackQuery, a forum
  topic per ask where FORUM? says the chat is a forum, a topic closed as
  Telegram closes one, and a mention as a link to the person."
  [&named bot-username bot-user-id forum?]
  (def forum? (or forum? telegram-forum?))
  (make-platform
    :id "telegram" :name "Telegram" :noun "chat" :owner-label "Telegram user id"
    :session-prefix "telegram" :contract-section "telegram-chat"
    :text-limit telegram-message-text-limit :typing-refresh-ms 4000
    :plan-message (fn [target chunk &named reply-to ping mentions controls files card]
                    (send-message-plan target chunk :reply-to reply-to :ping ping :mentions mentions
                                       :controls controls :files files :card card))
    :plan-edit (fn [target id text &named controls card] (edit-message-plan target id text :retry true :controls controls :card card))
    :plan-commands (fn [entries] [(set-my-commands-plan entries)])
    :plan-ask (fn [candidate ask &named prompt] [(ask-reply-plan candidate ask :prompt prompt) false])
    :choices true
    :plan-respond press-response-plan
    :plan-control-ack answer-callback-plans
    # A forum group's topic is the thread an ask opens; a group that is no
    # forum, and a private chat, keep the ask where it was typed.
    :plan-thread (fn [target name &named message-id]
                   (when (or (target :thread-id) (forum? (target :channel-id)))
                     (topic-plan target name)))
    :thread-id-of topic-id-of
    :plan-close-thread (fn [thread-id] (when-let [chat (telegram-topic-chat thread-id)] (topic-close-plan chat thread-id)))
    :closed-note "Closed: the topic is locked. An admin can reopen it from its menu."
    :plan-delete-thread (fn [thread-id] (when-let [chat (telegram-topic-chat thread-id)] (topic-delete-plan chat thread-id)))
    :mention (fn [user-id] (mention-markdown user-id (telegram-names user-id)))
    :voice true
    :plan-file (fn [target file &named caption reply-to voice]
                 (telegram-file-plan target file :content caption :reply-to reply-to :voice voice))
    :plan-delete (fn [target id] (delete-message-plan target id))
    :plan-typing (fn [target] (typing-plan target))
    :plan-reaction (fn [target id emoji previous] (reaction-plans target id emoji previous))
    :message-id-of telegram-message-id
    :address-of telegram-address
    :strip-mention (fn [text] (telegram-strip-mention text bot-username))
    :where-text (fn [candidate] (telegram-where-text candidate bot-username bot-user-id))
    :api-primer telegram-api-primer
    :seams-primer "  telegram-handle-update (adapter update) in channel-telegram's adapter.janet: every raw getUpdates entry within channels.telegram.allowed_updates (default: message, edited_message, callback_query and message_reaction), on the poll fiber: return fast."))

(defn telegram-inbound-policy
  "The kit policy carrying the Telegram reason vocabulary."
  [&named allowed-chats allowed-threads allowed-users allowed-roles require-mention
   free-response-chats require-mention-chats ignored-chats mention-patterns
   allow-private-chats allow-group-chats allow-forum-topics bot-username bot-user-id]
  (make-inbound-policy
    :allowed-channels allowed-chats :allowed-thread-ids allowed-threads
    :allowed-users allowed-users :allowed-roles allowed-roles
    :dm-policy (if allow-private-chats :enabled :disabled)
    :group-policy (if allow-group-chats :enabled :disabled)
    :thread-policy (if allow-forum-topics :enabled :disabled)
    :require-mention require-mention
    :free-response-channels free-response-chats :require-mention-channels require-mention-chats
    :ignored-channels ignored-chats :mention-target bot-username
    :mention-test (fn [text target]
                    (or (telegram-mention? text target)
                        (some |(and (string? $) (not (empty? $)) (string/find (string/ascii-lower $) (string/ascii-lower (or text ""))))
                              (or mention-patterns []))))
    :self-id bot-user-id :channel-match :exact
    :reasons {:channel-not-allowed "chat_not_allowed" :thread-not-supported "forum_topics_disabled"
              :dm-disabled "private_chats_disabled" :group-disabled "group_chats_disabled"
              :mention-required-without-user "mention_required_without_bot_username"}))

# ------------------------------------------------------------ updates

(defn- telegram-file-fetcher
  "A thunk that returns the bytes behind FILE-ID, or raises with the whole
  truth in its message -- never the token, never the URL."
  [adapter file-id]
  (fn []
    (def r (execute-plan (get-in adapter [:host :executor]) (get-file-plan file-id)))
    (def path (and (r :ok) (get-in r [:body "result" "file_path"])))
    (unless path (error "Telegram did not return a download path for this file"))
    (def resp (try (http-request {:method "GET" :url (string (adapter :file-root) "/" path) :timeout 30})
                ([e] (error "the download from Telegram failed"))))
    (unless (<= 200 (resp :status) 299) (error "the download from Telegram failed"))
    (resp :body)))

(defn- attach-file-fetchers [adapter candidate]
  (each holder [candidate (candidate "reply")]
    (when (dictionary? holder)
      (each a (or (holder "attachments") [])
        (when (and (a "file_id") (nil? (a "fetch")))
          (put a "fetch" (telegram-file-fetcher adapter (a "file_id")))))))
  candidate)

(defn telegram-author-roles
  "USER-ID's standing in the group CHAT-ID as role names, off the group's
  admin list, read at most every five minutes."
  [adapter chat-id user-id]
  (def now (unix-ms))
  (var entry ((adapter :admins) chat-id))
  (unless (and entry (> (entry 0) now))
    (def r (execute-plan (get-in adapter [:host :executor]) (chat-admins-plan chat-id 5)))
    (def members (and (r :ok) (get-in r [:body "result"])))
    (set entry [(+ now (if (indexed? members) 300000 60000))
                (tabseq [m :in (if (indexed? members) members [])]
                  (number-string (get-in m ["user" "id"]))
                  (if (= "creator" (m "status")) @["creator" "administrator"] @[(m "status")]))])
    (put (adapter :admins) chat-id entry))
  (or ((entry 1) user-id) @[]))

(defn telegram-catch-up
  "CANDIDATE, or nil when it is a message Telegram kept while the bot was
  away that is not to be answered: older than catch_up_minutes (0: every
  one). One answered says how late it is."
  [adapter candidate]
  (def sent (get (candidate-source candidate) "sent_ms"))
  (def age (when (number? sent) (- (unix-ms) sent)))
  (cond (or (nil? age) (< age late-ms)) candidate
        (or (zero? (adapter :catch-up-minutes)) (> age (* 60000 (adapter :catch-up-minutes))))
        (do (eprint "telegram: message " (source-field candidate "message_id") " in " (source-field candidate "channel_id")
                    " was sent " (math/round (/ age 60000)) " minutes ago, past catch_up_minutes; not answered")
          nil)
        (do (put (candidate-source candidate) "late_minutes" (max 1 (math/round (/ age 60000))))
          candidate)))

(defn telegram-arrival
  "MESSAGE as the candidate the host is handed, or nil."
  [adapter message]
  (when-let [candidate (map-telegram-message message :bot-user-id (adapter :bot-user-id) :bot-username (adapter :bot-username))]
    (def user (source-field candidate "user_id"))
    (def name (source-field candidate "user_name"))
    (def chat (source-field candidate "channel_id"))
    (def thread (source-field candidate "thread_id"))
    (when (and user name) (put telegram-names user name))
    (when (and chat (get (candidate-source candidate) "chat_is_forum")) (put telegram-forums chat true))
    (when (and chat thread) (put topic-chats thread chat))
    (when (and (adapter :roles) (not= "direct_message" (source-field candidate "chat_kind")))
      (put (candidate-source candidate) "role_ids"
           (telegram-author-roles adapter (source-field candidate "channel_id") user)))
    (when-let [c (telegram-catch-up adapter candidate)]
      (attach-file-fetchers adapter c))))

(defn telegram-handle-edit
  "An edited MESSAGE: the ask it became when its new words address the bot
  and it opened no lane before; nil for every other edit."
  [adapter message]
  (when-let [candidate (telegram-arrival adapter message)]
    (def host (adapter :host))
    (def target (channel-target candidate))
    (when (and (not (candidate-bot? candidate))
               (not (util/blank? (candidate "text")))
               (mention-involves? (host :policy) (candidate "text"))
               (not (lane-for-address host (telegram-address target (source-field candidate "message_id")))))
      (handle-candidate host candidate)
      candidate)))

(defn- reaction-emojis [reactions]
  (seq [r :in (if (indexed? reactions) reactions []) :when (and (dictionary? r) (= "emoji" (r "type")))] (r "emoji")))

(defn map-telegram-reaction
  "The candidates one message_reaction UPDATE is -- one per emoji added or
  taken back, the emoji its text and the message it sits on its reply
  gesture -- or nil: an anonymous admin's, a bot's, the bot's own."
  [update &named bot-user-id]
  (def user (update "user"))
  (def chat-id (number-string (get-in update ["chat" "id"])))
  (def user-id (and (dictionary? user) (number-string (user "id"))))
  (def message-id (number-string (update "message_id")))
  (def before (reaction-emojis (update "old_reaction")))
  (def after (reaction-emojis (update "new_reaction")))
  (def chat-type (or (get-in update ["chat" "type"]) "private"))
  (when (and chat-id user-id message-id (not (user "is_bot")) (not= user-id bot-user-id))
    (defn one [emoji kind]
      @{"text" emoji
        "source" @{"platform" "telegram" "chat_kind" (if (= chat-type "private") "direct_message" "group")
                   "channel_id" chat-id "user_id" user-id
                   "user_name" (or (user "username") (user "first_name"))
                   "reply_to_message_id" message-id "reaction" kind "addressed" true}})
    @[;(seq [e :in after :unless (index-of e before)] (one e "add"))
      ;(seq [e :in before :unless (index-of e after)] (one e "remove"))]))

(defn telegram-handle-reaction
  "A message_reaction UPDATE: each emoji added or taken back on one of the
  bot's messages becomes a line of context for that conversation's next ask."
  [adapter update]
  (def host (adapter :host))
  (def candidates (or (map-telegram-reaction update :bot-user-id (adapter :bot-user-id)) @[]))
  (each candidate candidates
    # Telegram's message_reaction never names the topic: the lane that
    # posted the message knows where it sits.
    (def source (candidate-source candidate))
    (def lane (lane-for-address host (telegram-address @{:channel-id (source "channel_id")} (source "reply_to_message_id"))))
    (when-let [thread (and lane (get-in lane [:target :thread-id]))] (put source "thread_id" thread))
    (when (and (adapter :roles) (not= "direct_message" (source "chat_kind")))
      (put source "role_ids" (telegram-author-roles adapter (source "channel_id") (source "user_id"))))
    (reaction-noticed host candidate))
  candidates)

(defn map-telegram-press
  "The candidate a press on a choice is -- CALLBACK the callback_query,
  LINE what the choice says: the presser saying LINE where the card pressed
  is, a reply to it -- or nil without a chat or someone who pressed."
  [callback line]
  (def message (or (callback "message") @{}))
  (def from (callback "from"))
  (when-let [chat-id (and (dictionary? from) (number-string (get-in message ["chat" "id"])))]
    (def chat-type (or (get-in message ["chat" "type"]) "private"))
    (def thread-id (number-string (message "message_thread_id")))
    @{"text" line
      "source" @{"platform" "telegram"
                 "chat_kind" (cond thread-id "thread" (= chat-type "private") "direct_message"
                                   (index-of chat-type ["group" "supergroup"]) "group" "channel")
                 "channel_id" chat-id "thread_id" thread-id
                 "user_id" (number-string (from "id")) "user_name" (or (from "username") (from "first_name"))
                 "pressed" true "press_data" (callback "data")
                 "callback_query_id" (number-string (callback "id"))
                 "reply_to_message_id" (number-string (message "message_id"))
                 "card_text" (message "text") "addressed" true "is_bot" (truthy? (from "is_bot"))}}))

(defn telegram-handle-callback
  "One callback_query: a press on an inline control a lane posted. A press
  on a choice is the presser saying its line; any other is the kit's."
  [adapter callback]
  (def data (callback "data"))
  (def line (said-line data))
  (def candidate (and line (map-telegram-press callback line)))
  (cond
    # The thread board's own buttons are the board's (board.janet).
    (telegram-board-pressed adapter callback) true
    candidate (do (handle-candidate (adapter :host) candidate) candidate)
    (and (dictionary? (callback "from")) (dictionary? (get-in callback ["message" "chat"])) (string? data))
    (let [chat (number-string (get-in callback ["message" "chat" "id"]))
          thread (number-string (get-in callback ["message" "message_thread_id"]))
          press @{:id (number-string (callback "id")) :data data
                  :user-id (number-string (get-in callback ["from" "id"]))
                  :user-name (or (get-in callback ["from" "username"]) (get-in callback ["from" "first_name"]))
                  :message-id (number-string (get-in callback ["message" "message_id"]))
                  :channel-id chat :thread-id thread}]
      (when thread (put topic-chats thread chat))
      (control-pressed (adapter :host) press)
      press)))

(defn telegram-handle-update
  "One raw getUpdates entry: a message goes through the host; an edit that
  now addresses the bot is the ask it became; a reaction is a line of
  context for the conversation it sits in; a callback query -- a press on a
  control a lane posted -- is relayed to the kit; every other kind falls
  through."
  [adapter update]
  (def message (update "message"))
  (def edited (update "edited_message"))
  (def reaction (update "message_reaction"))
  (def callback (update "callback_query"))
  # What it says of the bot's topics reaches the thread board first.
  (try (note-telegram-update adapter update)
    ([e] (tasks/log "telegram: the board could not note an update: " e)))
  (cond
    (dictionary? message) (when-let [c (telegram-arrival adapter message)] (handle-candidate (adapter :host) c) c)
    (dictionary? edited) (telegram-handle-edit adapter edited)
    (dictionary? reaction) (telegram-handle-reaction adapter reaction)
    (dictionary? callback) (telegram-handle-callback adapter callback)))

(defn telegram-poll-lap
  "One getUpdates long poll."
  [adapter stop?]
  (if (stop?) :stop
    (let [r (execute-plan (get-in adapter [:host :executor])
                          (get-updates-plan (adapter :offset) :poll-timeout-seconds (adapter :poll-timeout)
                                            :allowed-updates (adapter :allowed-updates)))
          interval (max 0.025 (min 30 (/ (adapter :poll-interval-ms) 1000)))]
      (cond
        (stop?) :stop
        (not (r :ok))
        (do (set-channel-status "telegram" :connected false :detail (r :error))
          (def conflict (= 409 (r :status)))
          (eprint (if conflict (r :error) (string "telegram getUpdates failed: " (r :error))))
          (if conflict 5.0 (max interval 1.0)))
        (do (set-channel-status "telegram" :state :running :connected true :detail nil)
          (def updates (get-in r [:body "result"]))
          (when (indexed? updates)
            (put adapter :offset (next-update-offset updates (adapter :offset)))
            (each u updates
              (when (dictionary? u)
                (try (telegram-handle-update adapter u)
                  ([e] (eprint "telegram update handling raised: " e))))))
          interval)))))

# ------------------------------------------------------------ start

(var executor-override
  "An executor tests hand the adapter in place of the live one; nil in use."
  nil)

(defn start-channel
  "Start the Telegram lane from its channels.telegram config SECTION:
  returns the stop thunk."
  [section]
  (def token (resolve-channel-secret section "token"))
  (def configured-users (config-string-list section "allowed_users"))
  (def owners (resolve-owners "telegram" (config-string-list section "owner") configured-users "allowed_chats"))
  (def allowed-users (if (empty? configured-users) @[] (distinct [;configured-users ;owners])))
  (def allowed-chats (config-string-list section "allowed_chats"))
  (def allowed-roles (config-string-list section "allowed_roles"))
  (var bot-username (config-string section "bot_username"))
  (var bot-user-id nil)
  (def api-base (config-string section "api_base" telegram-api-base))
  (def request-timeout (config-integer section "request_timeout_seconds" 60 :min 1))
  (def require-mention (config-boolean section "require_mention" true))
  (require-non-empty-allowlist "telegram" "allowed_chats" allowed-chats "allowed_users" allowed-users
                               "allowed_roles" allowed-roles)
  (set-other-addressees "telegram" (config-string-list section "other_addressees"))
  (def executor (or executor-override (make-telegram-executor :api-base api-base :token token)))
  (when (and require-mention (nil? bot-username))
    (def r (execute-plan executor (bot-plan "/getMe" @{} request-timeout true "get_me")))
    (if (r :ok)
      (do (set bot-username (get-in r [:body "result" "username"]))
        (set bot-user-id (number-string (get-in r [:body "result" "id"]))))
      (eprint "telegram: could not hydrate bot username (" (r :error) "); with require_mention every group message will be rejected until channels.telegram.bot_username is set")))
  (def host (make-host (telegram-platform :bot-username bot-username :bot-user-id bot-user-id) section
                       # Every write the host makes is told to the thread board:
                       # the topics it opens and what it says in them.
                       :executor (board-noting-executor executor) :owners owners
                       :policy (telegram-inbound-policy
                                 :allowed-chats allowed-chats
                                 :allowed-threads (config-string-list section "allowed_threads")
                                 :allowed-users allowed-users :allowed-roles allowed-roles
                                 :require-mention require-mention
                                 :free-response-chats (config-string-list section "free_response_chats")
                                 :require-mention-chats (config-string-list section "require_mention_chats")
                                 :ignored-chats (config-string-list section "ignored_chats")
                                 :mention-patterns (config-string-list section "mention_patterns")
                                 :allow-private-chats (config-boolean section "allow_private_chats" true)
                                 :allow-group-chats (config-boolean section "allow_group_chats" true)
                                 :allow-forum-topics (config-boolean section "allow_forum_topics" true)
                                 :bot-username bot-username :bot-user-id bot-user-id)))
  (def adapter @{:host host
                 :poll-timeout (config-integer section "get_updates_timeout_seconds" 2 :min 0)
                 :poll-interval-ms (config-integer section "poll_interval_ms" 1000 :min 25)
                 :allowed-updates (let [l (config-string-list section "allowed_updates")] (if (empty? l) default-allowed-updates l))
                 :catch-up-minutes (config-integer section "catch_up_minutes" 60 :min 0)
                 :roles (not (empty? allowed-roles))
                 :bot-username bot-username :bot-user-id bot-user-id :offset nil :admins @{}
                 :file-root (string (string/trimr api-base "/") "/file/bot" token)})
  (var stop-board nil)
  (run-host host "poll" (fn [stop?] (telegram-poll-lap adapter stop?))
            :on-start (fn [] (set telegram-adapter adapter) (set stop-board (start-telegram-board adapter section)))
            :on-stop (fn []
                       (when stop-board (try (stop-board) ([_] nil)) (set stop-board nil))
                       (when (= telegram-adapter adapter) (set telegram-adapter nil)))))

(defn telegram-request
  "The telegram_request tool: one Bot API call as the bot."
  [input ctx]
  (unless telegram-adapter (error "the telegram channel is not running"))
  (def answer (call (get-in telegram-adapter [:host :executor]) (or (input "method") "POST") (input "path")
                    :body (input "body") :read (input "read") :timeout (input "timeout")))
  (json/encode @{"status" (answer :status) "body" (answer :body) "error" (answer :error) "state" (answer :state)}))
