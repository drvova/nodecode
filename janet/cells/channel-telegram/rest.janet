# channel-telegram/rest.janet -- the Bot API as request plans, rich
# Markdown, the executor that speaks Telegram's envelope.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-telegram (rest.lisp). Every call is a
# plan the kit's executor runs against <api_base>/bot<token>; the token is
# redacted, as bot<token> and bare, from every failure, and failure copy
# names the audit label, never the URL.

(use-cell "channel-kit")
(use-organ "util")
(use-organ "json")

(def telegram-api-base "https://api.telegram.org")
(def telegram-message-text-limit
  "Characters per message when an answer is split: half of a rich message's 32768."
  16384)
(def telegram-caption-limit 1024)

(defn number-string
  "Telegram ids arrive as JSON numbers; the wire shape wants strings."
  [v]
  (cond (and (string? v) (not (empty? v))) v
        (and (number? v) (= v (math/floor v))) (string/format "%d" v)))

(defn- int-or [s] (or (and (string? s) (scan-number s)) s))

(defn target-body [target]
  (def body @{"chat_id" (target :channel-id)})
  (when-let [thread (target :thread-id)] (put body "message_thread_id" (int-or thread)))
  body)

(defn reply-parameters
  "REPLY-TO as reply_parameters: allow_sending_without_reply, so an ask
  deleted meanwhile still gets its answer."
  [reply-to]
  @{"message_id" (int-or reply-to) "allow_sending_without_reply" true})

(defn message-body [target message-id]
  @{"chat_id" (target :channel-id) "message_id" (int-or message-id)})

(defn bot-plan
  "The POST of BODY to the Bot API method PATH: 5xx and 429 retried when
  RETRY, LABEL naming it in audits and failure copy."
  [path body timeout-seconds retry label]
  (rest-plan "POST" path label retry timeout-seconds body))

# ------------------------------------------------------------ rich Markdown

(defn- blank-line? [line] (all |(or (= $ 32) (= $ 9)) line))

(defn- fence-run
  "[CHAR LENGTH BARE] of the run of three or more ` or ~ that starts LINE, or nil."
  [line]
  (def start (find-index |(not (or (= $ 32) (= $ 9))) line))
  (when (and start (or (= 96 (line start)) (= 126 (line start))))
    (def c (line start))
    (var end start)
    (while (and (< end (length line)) (= c (line end))) (++ end))
    (when (and (>= (- end start) 3)
               (not (and (= c 96) (string/find "`" line end))))
      [c (- end start) (blank-line? (string/slice line end))])))

(defn- table-rule? [line]
  (truthy? (and (string/find "|" line)
                (peg/match ~(* (any (set " \t")) (? "|") (any (set " \t")) (? ":") (some "-") (? ":") (any (set " \t"))
                               (any (* "|" (any (set " \t")) (? ":") (some "-") (? ":") (any (set " \t"))))
                               (? "|") (any (set " \t")) -1)
                           line))))

(defn- code-span-end [line start len]
  (var at (string/find "`" line start))
  (var found nil)
  (while (and at (nil? found))
    (var end at)
    (while (and (< end (length line)) (= 96 (line end))) (++ end))
    (if (= (- end at) len) (set found end) (set at (string/find "`" line end))))
  found)

(defn markdown-line
  "LINE outside its code spans: < spelled as an entity, and the ! of ![ and
  a leading # that opens no heading escaped."
  [line]
  (def size (length line))
  (def lead (find-index |(not (or (= $ 32) (= $ 9))) line))
  (def out @"")
  (var at 0)
  (while (< at size)
    (def c (line at))
    (def after (when (< (inc at) size) (line (inc at))))
    (if (= c 96)
      (let [run (do (var r at) (while (and (< r size) (= 96 (line r))) (++ r)) r)
            end (or (code-span-end line run (- run at)) run)]
        (buffer/push out (string/slice line at end))
        (set at end))
      (do
        (cond (= c 60) (buffer/push out "&lt;")
              (do (when (or (and (= c 33) (= after 91))
                            (and (= c 35) (= at lead) after (not (index-of after [35 32 9]))))
                    (buffer/push out "\\"))
                (buffer/push-byte out c)))
        (++ at))))
  (string out))

(defn rich-markdown
  "TEXT, markdown as a chat platform draws it, as Telegram's rich Markdown."
  [text]
  (def lines (string/split "\n" text))
  (def out @"")
  (var fence nil)
  (eachp [i line] lines
    (def next (get lines (inc i)))
    (unless (zero? i) (buffer/push out "\n"))
    (def run (fence-run line))
    (cond
      fence (do (buffer/push out line)
              (when (and run (= (run 0) (fence 0)) (>= (run 1) (fence 1)) (run 2)) (set fence nil)))
      run (do (buffer/push out line) (set fence [(run 0) (run 1)]))
      (do
        (when (and next (string/find "|" line) (table-rule? next) (pos? i) (not (blank-line? (lines (dec i)))))
          (buffer/push out "\n"))
        (buffer/push out (markdown-line line))
        (when (and next (not (blank-line? line)) (not (blank-line? next)))
          (buffer/push out "  ")))))
  (string out))

# ------------------------------------------------------------ plans

(defn message-plan
  "One sendRichMessage of CHUNK's words; chunk 1 replies to REPLY-TO; a post
  that pings nobody is sent without notification."
  [target chunk &named reply-to ping mentions label timeout-seconds]
  (def body (target-body target))
  (put body "rich_message" @{"markdown" (rich-markdown (chunk :text))})
  (when (and reply-to (= 1 (chunk :index))) (put body "reply_parameters" (reply-parameters reply-to)))
  (unless (or ping (and mentions (not (empty? mentions)))) (put body "disable_notification" true))
  (def label (or label "send_rich_message"))
  (bot-plan "/sendRichMessage" body (or timeout-seconds 60) true
            (if (> (chunk :total) 1) (string label "_chunk_" (chunk :index) "_of_" (chunk :total)) label)))

(defn edit-message-plan
  "editMessageText restates a rich message in place; it carries no
  message_thread_id -- the message id already names the message."
  [target message-id text &named retry timeout-seconds]
  (def body (message-body target message-id))
  (put body "rich_message" @{"markdown" (rich-markdown text)})
  (bot-plan "/editMessageText" body (or timeout-seconds 60) (truthy? retry) "edit_message_text"))

(defn delete-message-plan [target message-id &named timeout-seconds]
  (bot-plan "/deleteMessage" (message-body target message-id) (or timeout-seconds 60) true "delete_message"))

(defn typing-plan
  "sendChatAction typing: Telegram shows it for about five seconds."
  [target &named timeout-seconds]
  (def body (target-body target))
  (put body "action" "typing")
  (bot-plan "/sendChatAction" body (or timeout-seconds 60) false "typing_indicator"))

(def reaction-glyphs
  "The kit's marks Telegram's fixed reaction set lacks, each as its own that says the same."
  {"✅" "👍" "❌" "👎"})

(defn reaction-plans
  "setMessageReaction: the bot's one reaction on MESSAGE-ID, EMOJI, or none."
  [target message-id emoji &opt previous]
  (def body (message-body target message-id))
  (def glyph (and emoji (or (reaction-glyphs emoji) emoji)))
  (put body "reaction" (if glyph @[@{"type" "emoji" "emoji" glyph}] @[]))
  [(bot-plan "/setMessageReaction" body 60 true "set_message_reaction")])

(defn get-file-plan [file-id] (bot-plan "/getFile" @{"file_id" file-id} 60 true "get_file"))

(defn chat-admins-plan [chat-id &opt timeout-seconds]
  (bot-plan "/getChatAdministrators" @{"chat_id" chat-id} (or timeout-seconds 10) true "get_chat_administrators"))

(defn telegram-message-id
  "The id of the message a send created, as a string."
  [body]
  (number-string (get-in body ["result" "message_id"])))

(defn telegram-address [target message-id] (string (target :channel-id) ":" message-id))

(defn telegram-retry-after-ms
  "Telegram's 429 pacing rides the body: {\"parameters\": {\"retry_after\": s}}."
  [status body headers]
  (def s (and (dictionary? body) (get-in body ["parameters" "retry_after"])))
  (when (int? s) (* 1000 (max 0 s))))

(defn telegram-failure-message [plan status detail]
  (def lower (string/ascii-lower detail))
  (def label (plan :audit-label))
  (defn says [& needles] (some |(string/find $ lower) needles))
  (def sends (string/has-prefix? "send_rich_message" label))
  (defn copy [text] (string text " (status " status ": " detail ")"))
  (cond
    (and sends (says "thread not found"))
    (copy "telegram sendRichMessage forum topic was not found or is not accessible; verify channels.telegram.allowed_threads/message_thread_id and that the topic still exists; not retried without message_thread_id because that could deliver to the wrong topic")
    (and sends (says "chat not found" "bot was blocked" "forbidden" "not enough rights"))
    (copy "telegram sendRichMessage target chat is unavailable or the bot lacks access; verify channels.telegram.allowed_chats, bot membership, and bot permissions for the delivery chat")
    (and sends (= status 429))
    (copy "telegram sendRichMessage rate limited; retry later or reduce channel output volume")
    (and (= label "get_updates") (says "conflict"))
    (copy "telegram getUpdates conflict: duplicate Telegram poller detected; stop the other nodecode Telegram lane or switch it to a different bot token")
    (string "telegram Bot API " (plan :method) " " label " failed with status " status ": " detail)))

(defn- not-modified? [blob]
  (def s (cond (or (string? blob) (buffer? blob)) (string blob)
               (dictionary? blob) (try (json/encode blob) ([_] nil))))
  (truthy? (and s (or (string/find "message is not modified" (string/ascii-lower s))
                      (string/find "topic_not_modified" (string/ascii-lower s))))))

(defn wrap-telegram-executor
  "An executor speaking Telegram's envelope in the kit's terms: 'message is
  not modified' is success, a bare acknowledgement is no answer at all."
  [inner]
  @{:run (fn [plan]
           (def r (execute-plan inner plan))
           (when (and (not (r :ok)) (= 400 (r :status)) (or (not-modified? (r :error)) (not-modified? (r :body))))
             (put r :ok true) (put r :error nil))
           (when (and (r :ok) (dictionary? (r :body)) (= true (get (r :body) "ok")) (= true (get (r :body) "result")))
             (put r :body nil))
           r)
    :inner inner})

(defn make-telegram-executor
  "The live executor against API-BASE/bot<TOKEN>, the token redacted."
  [&named api-base token]
  (wrap-telegram-executor
    (make-http-executor :base-url (string (string/trimr (or api-base telegram-api-base) "/") "/bot" token)
                        :redact [(string "bot" token) token]
                        :failure-message-fn telegram-failure-message
                        :retry-after-fn telegram-retry-after-ms)))

(def default-allowed-updates ["message" "edited_message" "callback_query" "message_reaction"])

(defn get-updates-plan
  "The long-poll plan."
  [offset &named poll-timeout-seconds allowed-updates]
  (def t (or poll-timeout-seconds 2))
  (def body @{"timeout" t "allowed_updates" (or allowed-updates default-allowed-updates)})
  (when (int? offset) (put body "offset" offset))
  (bot-plan "/getUpdates" body (+ t 10) false "get_updates"))

(defn next-update-offset
  "The getUpdates offset after UPDATES: 1 + the highest update_id seen."
  [updates last-offset]
  (var next last-offset)
  (each u (if (indexed? updates) updates [])
    (def id (and (dictionary? u) (u "update_id")))
    (when (int? id) (set next (max (or next 0) (inc id)))))
  next)
