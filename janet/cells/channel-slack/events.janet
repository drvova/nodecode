# channel-slack/events.janet -- Slack events as the kit's candidates. Pure.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (events.lisp). A message event
# becomes the shared candidate shape (the kit names the room and the lane
# from it), a slash command the command line it spells. Nothing here
# touches the network: a person's display name and whether the bot already
# speaks in a thread are the adapter's to know, passed in.
#
# Rooms and threads. A Slack thread is the replies hung off one message,
# named by that message's ts. The kit's lane is the same shape -- one ask
# and what follows from it -- so a message in a thread is normalized as a
# reply to the thread's first message, in the channel's room.

# ------------------------------------------------------------ text

(defn- reference
  "One <...> reference: MATCH whole, INNER between the brackets."
  [match inner]
  (def bar (string/find "|" inner))
  (def label (and bar (string/slice inner (inc bar))))
  (def head (if bar (string/slice inner 0 bar) inner))
  (cond (string/has-prefix? "@" inner) match
        (string/has-prefix? "#" inner) (if label (string "#" label) match)
        (string/has-prefix? "!subteam^" inner) match
        (string/has-prefix? "!date^" inner) (or label match)
        (string/has-prefix? "!" inner) (string "@" (string/slice head 1))
        (string/has-prefix? "mailto:" head) (or label (string/slice head 7))
        (or (nil? label) (= label head)) head
        (string label " (" head ")")))

(def- reference-peg
  (peg/compile ~(% (any (+ (/ (* "<" (<- (any (if-not (set "<>") 1))) ">")
                              ,(fn [inner] (reference (string "<" inner ">") inner)))
                           (<- 1))))))

(defn slack-plain-text
  "Slack's message TEXT as a person reads it: a channel link as its #name, a
  link as its label and address, @here as typed, the three escaped
  characters as themselves. A user mention stays <@U...> and a group's
  <!subteam^S...>: the handle the model writes to mention them back."
  [text]
  (def plain (first (peg/match reference-peg (or text ""))))
  (->> plain (string/replace-all "&lt;" "<") (string/replace-all "&gt;" ">") (string/replace-all "&amp;" "&")))

(defn slack-mention?
  "Whether TEXT mentions BOT-USER-ID: Slack writes a mention as <@U...>."
  [text bot-user-id]
  (truthy? (and (string? text) (string? bot-user-id) (not (empty? bot-user-id))
                (or (string/find (string "<@" bot-user-id ">") text)
                    (string/find (string "<@" bot-user-id "|") text)))))

(defn slack-strip-mention
  "TEXT with our own mention removed: the model reads the ask, not the
  handle that routed it."
  [text bot-user-id]
  (var t (string (or text "")))
  (when (and (string? bot-user-id) (not (empty? bot-user-id)))
    (def open (string "<@" bot-user-id))
    (var at (string/find open t))
    (while at
      (def after (+ at (length open)))
      (def close (string/find ">" t after))
      (if (and close (or (= after close) (= 124 (t after))))
        (set t (string (string/slice t 0 at) (string/slice t (inc close))))
        (break))
      (set at (string/find open t))))
  (string/trim t))

# ------------------------------------------------------------ messages

(def message-subtypes
  "The message subtypes that are something said; every other subtype -- an
  edit, a deletion, a join, a topic change -- is the channel's bookkeeping."
  ["file_share" "thread_broadcast" "bot_message" "me_message"])

(defn ts-ms
  "Slack's TS -- seconds and microseconds, 1700000000.000100 -- as Unix
  milliseconds, or nil for no ts."
  [ts]
  (when (string? ts)
    (def dot (string/find "." ts))
    (def secs (scan-number (if dot (string/slice ts 0 dot) ts)))
    (def frac (if dot (scan-number (string/slice (string (string/slice ts (inc dot)) "000000") 0 6)) 0))
    (when (and (number? secs) (number? frac))
      (+ (* 1000 secs) (math/floor (/ frac 1000))))))

(defn ms-ts
  "Unix milliseconds MS as a Slack ts."
  [ms]
  (string/format "%d.%06d" (math/floor (/ ms 1000)) (* 1000 (mod ms 1000))))

(defn slack-chat-kind
  "The kit's chat kind for a Slack channel: a DM, a group DM, or a channel."
  [channel-type channel-id]
  (cond (= channel-type "im") "direct_message"
        (= channel-type "mpim") "group"
        channel-type "channel"
        (string/has-prefix? "D" (or channel-id "")) "direct_message"
        "channel"))

(defn slack-attachments
  "EVENT's files as the candidate's attachments array: the file's id, its
  declared type, name and size, and the address its bytes are fetched from
  with the bot token. Nil when it carries none."
  [event]
  (def entries
    (seq [file :in (let [f (event "files")] (if (indexed? f) f []))
          :when (dictionary? file)
          :let [url (or (file "url_private_download") (file "url_private"))]
          :when (string? url)]
      @{"id" (file "id") "download" url "media_type" (file "mimetype")
        "filename" (or (file "name") "") "size" (or (file "size") 0)}))
  (unless (empty? entries) entries))

(defn- string-field [d key] (let [v (and (dictionary? d) (d key))] (when (and (string? v) (not (empty? v))) v)))

(defn slack-message-candidate
  "One message EVENT as the shared candidate, or nil for an event that is
  not something said. BOT-THREAD? answers whether the bot already speaks
  in the thread a (CHANNEL ROOT) names: a message there is addressed, the
  way a reply to the bot is."
  [event &named team-id bot-user-id bot-thread? user-name]
  (def subtype (string-field event "subtype"))
  (def channel (string-field event "channel"))
  (def ts (string-field event "ts"))
  (def thread (string-field event "thread_ts"))
  (def root (and thread (not= thread ts) thread))
  (when (and (= "message" (event "type")) channel ts
             (or (nil? subtype) (index-of subtype message-subtypes)))
    (def kind (slack-chat-kind (string-field event "channel_type") channel))
    (def sent (ts-ms ts))
    (def source
      @{"platform" "slack"
        "chat_kind" (if (and root (not= kind "direct_message")) "thread" kind)
        "workspace_id" (or (string-field event "user_team") (string-field event "team") team-id)
        "channel_id" channel
        "user_id" (string-field event "user")
        "user_name" user-name
        "message_id" ts
        "reply_to_message_id" root
        "addressed" (truthy? (and root
                                  (or (and bot-user-id (= bot-user-id (string-field event "parent_user_id")))
                                      (and bot-thread? (bot-thread? channel root)))))
        "is_bot" (truthy? (or (string-field event "bot_id") (= subtype "bot_message")))})
    (when sent
      (put source "sent_at" (math/floor (/ sent 1000)))
      (put source "sent_ms" sent))
    @{"text" (slack-plain-text (string-field event "text"))
      "attachments" (slack-attachments event)
      "source" source}))

(defn slack-edited-message
  "The message a message_changed EVENT says a person's message became, in
  the shape a new one arrives in -- its channel and kind carried over -- or
  nil for any other event, and for an edit of a bot's message."
  [event]
  (def message (and (= "message_changed" (event "subtype")) (dictionary? (event "message")) (event "message")))
  (when (and message (nil? (message "subtype")) (nil? (message "bot_id")) (string-field message "user"))
    (def edited (merge @{} message))
    (put edited "type" "message")
    (put edited "channel" (event "channel"))
    (when-let [kind (string-field event "channel_type")] (put edited "channel_type" kind))
    (unless (edited "team") (when-let [team (string-field event "team")] (put edited "team" team)))
    edited))

(defn slack-reply-context
  "MESSAGE, a thread's first message as conversations.replies answers it,
  as the reply a candidate carries: the message an ask in someone else's
  thread answers."
  [message]
  @{"id" (or (string-field message "ts") "")
    "user_id" (or (string-field message "user") (string-field message "bot_id"))
    "user_name" (get-in message ["user_profile" "display_name"])
    "text" (slack-plain-text (string-field message "text"))
    "attachments" (slack-attachments message)})

# ------------------------------------------------------------ the slash command

(defn slack-command-candidate
  "A slash command PAYLOAD -- the app's one command, /nodecode, and what was
  typed after it -- as the candidate for the command it names: `/nodecode
  stop' is `/stop', and a bare `/nodecode' is `/help'. Addressed by
  construction; the source carries the response_url, the return path the
  answer goes through."
  [payload]
  (def typed (string/trim (or (string-field payload "text") "")))
  (when-let [channel (string-field payload "channel_id")]
    @{"text" (cond (empty? typed) "/help"
                   (string/has-prefix? "/" typed) typed
                   (string "/" typed))
      "source" @{"platform" "slack"
                 "chat_kind" (slack-chat-kind nil channel)
                 "workspace_id" (string-field payload "team_id")
                 "channel_id" channel
                 "user_id" (string-field payload "user_id")
                 "user_name" (string-field payload "user_name")
                 "response_url" (string-field payload "response_url")
                 "addressed" true
                 "is_bot" false}}))

# ------------------------------------------------------------ the policy

(defn slack-group-mention?
  "Whether TEXT mentions one of GROUPS, user group ids: Slack writes a group
  mention as <!subteam^S...>."
  [text groups]
  (truthy? (and (string? text)
                (some |(and (string? $) (not (empty? $))
                            (or (string/find (string "<!subteam^" $ ">") text)
                                (string/find (string "<!subteam^" $ "|") text)))
                      (or groups [])))))

(defn slack-wake-word?
  "Whether TEXT says one of PATTERNS, wake words matched without case."
  [text patterns]
  (truthy? (and (string? text)
                (some |(and (string? $) (not (empty? $))
                            (string/find (string/ascii-lower $) (string/ascii-lower text)))
                      (or patterns [])))))

(defn slack-inbound-policy
  "The kit policy over Slack's rooms: workspaces and channels by id, the
  mention as <@U...> -- or a group in MENTION-GROUPS, or a wake word in
  MENTION-PATTERNS."
  [&named allowed-workspaces allowed-channels allowed-users require-mention
   free-response-channels require-mention-channels ignored-channels mention-patterns
   mention-groups allow-bots dm-policy group-policy bot-user-id]
  (make-inbound-policy
    :allowed-scopes allowed-workspaces
    :allowed-channels allowed-channels
    :allowed-users allowed-users
    :dm-policy (if (= dm-policy "disabled") :disabled :enabled)
    :group-policy (if (= group-policy "disabled") :disabled :enabled)
    :require-mention require-mention
    :free-response-channels free-response-channels
    :require-mention-channels require-mention-channels
    :ignored-channels ignored-channels
    :mention-target bot-user-id
    :mention-test (fn [text target]
                    (or (slack-mention? text target)
                        (slack-group-mention? text mention-groups)
                        (slack-wake-word? text mention-patterns)))
    :allow-bots (case allow-bots "all" :all "mentions" :mentions :none)
    :self-id bot-user-id
    :channel-match :exact
    :reasons {:scope-not-allowed "workspace_not_allowed"
              :mention-required-without-user "mention_required_without_bot_user"}))
