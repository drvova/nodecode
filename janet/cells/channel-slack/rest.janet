# channel-slack/rest.janet -- Slack Web API request plans, the thread
# book, the executor that reads Slack's envelope.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (rest.lisp). Every Web API
# method is a POST (or, for a read, a GET) under https://slack.com/api/
# carrying the bot token as a bearer. Slack answers nearly every refusal as
# HTTP 200 with {"ok": false, "error": "..."}, so the executor reads the
# envelope: a 200 that says ok false is a failure naming Slack's error. A
# 429 carries Retry-After, which the kit's retry loop already reads.
#
# A message is posted as one markdown block, which renders the standard
# Markdown a model writes; `text' rides beside the blocks as the
# notification's words.

(use-cell "channel-kit")
(use-organ "util")
(use-organ "json")

(def slack-api-base "https://slack.com/api")

(def slack-text-limit
  "The markdown block's own ceiling: 12,000 characters across a message's markdown blocks."
  12000)

# ------------------------------------------------------------ the thread book
# Which thread a message lives in, and which threads the bot speaks in. A
# reply goes in the thread its ask lives in, and a thread the bot answers
# in is one a person may go on in without mentioning it. Live-only, and
# bounded.

(def thread-book-cap "Entries either table holds before it starts over." 20000)

(defn make-thread-book
  "A thread book: :roots \"<channel>:<ts>\" -> the thread's first ts;
  :spoken \"<channel>:<root>\" -> true once the bot posted there."
  []
  @{:roots @{} :spoken @{}})

(defn book-key [channel ts] (string channel ":" ts))

(defn book-note
  "Set KEY to VALUE in TABLE, starting it over once it holds the cap."
  [table key value]
  (when (>= (length table) thread-book-cap) (table/clear table))
  (put table key value))

(defn note-thread-message
  "Remember that message TS in CHANNEL lives in the thread ROOT starts."
  [book channel ts root]
  (when (and channel ts root (not= ts root))
    (book-note (book :roots) (book-key channel ts) root)))

(defn thread-root
  "The first message of the thread TS in CHANNEL lives in, or nil."
  [book channel ts]
  (get (book :roots) (book-key channel ts)))

(defn bot-thread?
  "Whether the bot has posted in the thread ROOT starts in CHANNEL."
  [book channel root]
  (truthy? (get (book :spoken) (book-key channel root))))

(defn dm-channel?
  "Whether CHANNEL is a direct message: Slack's DM ids begin with D."
  [channel]
  (string/has-prefix? "D" (or channel "")))

(defn reply-thread
  "The thread a reply to REPLY-TO goes in: the thread REPLY-TO already lives
  in, else -- outside a DM -- the thread REPLY-TO starts; nil posts in the
  channel itself."
  [book target reply-to]
  (def channel (target :channel-id))
  (when reply-to
    (or (get (book :roots) (book-key channel reply-to))
        (unless (dm-channel? channel) reply-to))))

# ------------------------------------------------------------ plans

(defn api-plan
  "The POST of BODY to the Web API METHOD: 5xx and 429 retried when RETRY,
  LABEL naming it in audits and failure copy."
  [method body label &named retry timeout-seconds]
  (rest-plan "POST" (string "/" method) label retry (or timeout-seconds 30) body))

(defn- one-line [text]
  (string/join (filter |(not (empty? $)) (map string/trim (string/split "\n" (or text "")))) " "))

(defn- clip [text limit]
  (if (<= (length text) limit) text
    (let [cut (do (var i (- limit 3)) (while (and (> i 0) (= 0x80 (band (text i) 0xC0))) (-- i)) i)]
      (string (string/slice text 0 cut) "…"))))

(defn notification-text
  "TEXT as the notification's words: one line, at most 1000 characters."
  [text]
  (clip (one-line text) 1000))

(defn message-blocks
  "TEXT as one markdown block, none for blank text."
  [text]
  (if (util/blank? text) @[] @[@{"type" "markdown" "text" text}]))

(defn message-body
  "The members every post and edit carry: the channel, the blocks, and the
  notification's words."
  [target text &named thread]
  (def body @{"channel" (target :channel-id) "text" (notification-text text) "blocks" (message-blocks text)})
  (when thread (put body "thread_ts" thread))
  body)

(defn message-plan
  "One chat.postMessage of CHUNK, in the thread REPLY-TO lives in or starts
  (reply-thread); every chunk of one post goes in the same thread. Slack
  has no silent message, so PING changes nothing. Posting in a thread notes
  that the bot speaks there. Retried: a post that fails is an answer lost."
  [book target chunk &named reply-to ping mentions timeout-seconds]
  (def thread (reply-thread book target reply-to))
  (def channel (target :channel-id))
  (when thread (book-note (book :spoken) (book-key channel thread) true))
  (api-plan "chat.postMessage" (message-body target (chunk :text) :thread thread)
            (if (> (chunk :total) 1)
              (string "send_message_chunk_" (chunk :index) "_of_" (chunk :total))
              "send_message")
            :retry true :timeout-seconds timeout-seconds))

(defn edit-plan
  "chat.update: the status line settled in place. RETRY opts into 5xx/429
  retries."
  [target message-id text &named retry timeout-seconds]
  (def body (message-body target text))
  (put body "ts" message-id)
  (api-plan "chat.update" body "edit_message" :retry (truthy? retry) :timeout-seconds timeout-seconds))

(defn delete-plan
  "chat.delete -- retiring a status line once the answer it stood in for has
  landed. Retried: a status line outliving its answer is a duplicate."
  [target message-id &named timeout-seconds]
  (api-plan "chat.delete" @{"channel" (target :channel-id) "ts" message-id}
            "delete_message" :retry true :timeout-seconds timeout-seconds))

(defn typing-plan
  "assistant.threads.setStatus: `is working...' under the thread the answer
  will land in, or nil where the answer lands in the channel itself -- a DM
  -- since Slack shows the status only in a thread. Not retried."
  [book target &named timeout-seconds]
  (when-let [thread (reply-thread book target (target :message-id))]
    (api-plan "assistant.threads.setStatus"
              @{"channel_id" (target :channel-id) "thread_ts" thread "status" "is working..."}
              "typing_indicator" :timeout-seconds timeout-seconds)))

(def reaction-names
  "Slack names a reaction by its emoji name: the kit's glyphs -- seen, done,
  failed -- spelled that way."
  {"👀" "eyes" "✅" "white_check_mark" "❌" "x"})

(defn reaction-name
  "EMOJI as Slack names it: the kit's glyph through the table, a name as is."
  [emoji]
  (or (reaction-names emoji) (string/trim emoji ":")))

(defn reaction-plans
  "The bot's one reaction on MESSAGE-ID: PREVIOUS removed first -- Slack
  stacks reactions -- then EMOJI added, or nothing added for nil. Retried:
  the mark holds for the whole turn."
  [target message-id emoji &opt previous timeout-seconds]
  (defn plan [method glyph label]
    (api-plan method @{"channel" (target :channel-id) "timestamp" message-id "name" (reaction-name glyph)}
              label :retry true :timeout-seconds timeout-seconds))
  (unless (= previous emoji)
    (array/concat @[]
                  (if previous [(plan "reactions.remove" previous "remove_reaction")] [])
                  (if emoji [(plan "reactions.add" emoji "add_reaction")] []))))

(def socket-hold
  "The hold on a slash command's answer, which the socket's acknowledgement
  already is: Slack keeps a response_url open half an hour. Executing it is
  done (wrap-slack-executor)."
  (rest-plan "POST" "/" "respond_hold" false 30))

(defn respond-plan
  "The answer to a slash command through the response_url it arrived with:
  in the channel for everyone to read, or, PRIVATE, to the person who asked
  alone (ephemeral). With TEXT nil, the hold the kit asks for first, which
  the socket's acknowledgement already is. Nil for anything else, which is
  answered as a reply."
  [candidate text &named private timeout-seconds]
  (def url (source-field candidate "response_url"))
  (cond (nil? url) nil
        (nil? text) socket-hold
        (rest-plan "POST" url "respond" true (or timeout-seconds 30)
                   @{"response_type" (if private "ephemeral" "in_channel")
                     "text" (notification-text text)
                     "blocks" (message-blocks text)})))

(defn slack-message-id
  "The ts of the message a chat.postMessage execution created."
  [body]
  (and (dictionary? body) (body "ts")))

(defn slack-address
  "The address-book key for one Slack message: its ts is unique within its
  channel, so the channel rides in the key."
  [target message-id]
  (book-key (target :channel-id) message-id))

# ------------------------------------------------------------ the executor

(def settled-errors
  "Slack errors that mean the state asked for is the state there: a reaction
  already on or already off, a status line already gone."
  ["already_reacted" "no_reaction" "message_not_found"])

(defn slack-failure-message
  "One failed call in words: Slack's error code when the envelope names one."
  [plan status detail]
  (string "slack " (plan :audit-label) " failed with status " status ": " detail))

(defn wrap-slack-executor
  "An executor speaking Slack's envelope in the kit's terms: a 200 that says
  ok false fails with Slack's error, the errors that mean `already so'
  succeed, and a plan that is nil -- a typing beat Slack cannot show -- or
  the socket's hold on a command's answer is done."
  [inner]
  @{:inner inner
    :run (fn [plan]
           (if (or (nil? plan) (= plan socket-hold))
             @{:ok true :status 200 :attempts 0 :retry-delays @[]}
             (let [result (execute-plan inner plan)
                   body (result :body)
                   code (and (dictionary? body) (= false (get body "ok"))
                             (let [e (body "error")] (if (string? e) e "error")))]
               (when (and (result :ok) code)
                 (if (index-of code settled-errors)
                   (put result :body nil)
                   (do (put result :ok false)
                     (put result :error (slack-failure-message plan (result :status) code)))))
               result)))})

(defn make-slack-executor
  "The live executor: the Web API under API-BASE with TOKEN as the bearer,
  which never reaches a failure text."
  [&named api-base token]
  (wrap-slack-executor
    (make-http-executor :base-url (string/trimr (or api-base slack-api-base) "/")
                        :headers {"authorization" (string "Bearer " token)}
                        :redact [token]
                        :failure-message-fn slack-failure-message)))
