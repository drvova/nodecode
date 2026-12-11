# channel-telegram/board.janet -- the thread board on Telegram: the forum
# topics the bot opened, by who moves next, in one message it keeps.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-telegram (board.lisp).
#
# channels.telegram.board_chat names a chat the bot keeps ONE message in,
# edited in place: every open forum topic the bot opened, by who moves next
# -- the sections, a topic's state and when it closes are the kit's
# (board-row); this file knows the topics and draws the message.
#
# A bot can list neither a group's topics nor a topic's messages, so the
# board knows a topic by what passes the bot: the topics it opens, renames,
# closes and deletes (its own writes, which the host's executor shows it,
# note-telegram-write) and what is said in them (the updates,
# note-telegram-update): who spoke last, when, and the bot's message that
# was. The record is kept in the store, one key a topic and an index of
# them, so a restart reads the same topics; it is kept only while a board
# runs. Running and waiting are the kit's lanes, and an answer's waiting
# mark the kit's (answer-waiting).
#
# The board closes what is finished (closeForumTopic: the topic stays,
# read-only to all but the group's admins). Show all sends the presser
# every open topic in their own chat with the bot -- Telegram shows a group
# line to no one alone; Close all done, a room operator's, closes every
# Done topic.

(def board-closes-per-pass "The most topics one pass closes: a backlog closes over several passes." 20)

(def board-state-session
  "The state namespace the board keeps its message's id in, one key a board
  chat."
  "channel-telegram-board")

(def topics-state-session
  "The state namespace the topics the bot opened are kept in: one key a
  topic, CHAT:TOPIC, and \"index\", the keys."
  "channel-telegram-topics")

(var telegram-board
  "The live thread board, or nil when no board_chat is set: the topic notes
  are kept only while it runs."
  nil)

(defn- board-store [] (try (organism/store) ([_] nil)))

# ------------------------------------------------------------ the topics, as the bot saw them

(defn topic-key
  "The key one forum TOPIC is kept under: a topic id is unique only inside
  its CHAT."
  [chat topic]
  (string chat ":" topic))

(defn topic-record-json
  "RECORD as the JSON the store keeps of its topic."
  [r]
  (json/encode @{"chat" (r :chat) "topic" (r :topic) "name" (or (r :name) "")
                 "opened" (or (r :opened) 0) "said" (or (r :said) 0) "bot" (if (r :bot) 1 0)
                 "said_id" (or (r :said-id) "") "question" (or (r :question) "") "closed" (if (r :closed) 1 0)}))

(defn topic-record-of
  "The stored JSON of one topic as its record."
  [text]
  (def object (json/decode text))
  (defn text-of [key] (let [v (object key)] (when (and (string? v) (not (empty? v))) v)))
  (defn number [key] (let [v (object key)] (if (number? v) (math/floor v) 0)))
  @{:chat (text-of "chat") :topic (text-of "topic") :name (text-of "name") :opened (number "opened")
    :said (number "said") :bot (= 1 (number "bot")) :said-id (text-of "said_id")
    :question (text-of "question") :closed (= 1 (number "closed"))})

(defn load-topics
  "Read the topics the store keeps into BOARD."
  [board]
  (when-let [st (board-store)]
    (try
      (let [index (store/state-get st topics-state-session "index")]
        (each key (or (and index (json/decode index)) [])
          (when-let [text (store/state-get st topics-state-session key)]
            (put (board :topics) key (topic-record-of text)))))
      ([e] (tasks/log "telegram: the board could not read its topics: " e)))))

(defn keep-topic
  "RECORD becomes what is known of topic KEY, nil forgets it, and the store
  is told -- the index only when the keys changed."
  [board key record]
  (def topics (board :topics))
  (def known (truthy? (topics key)))
  (put topics key record)
  (when-let [st (board-store)]
    (try
      (do
        (store/state-put st topics-state-session key (and record (topic-record-json record)))
        (unless (= known (truthy? record))
          (store/state-put st topics-state-session "index" (json/encode (sort (keys topics))))))
      ([e] (tasks/log "telegram: the board could not keep topic " key ": " e)))))

(defn note-topic
  "What the bot saw of TOPIC in CHAT: CHANGES over what it knew -- only of a
  topic it opened (CREATE: one it opens now); :gone forgets it. nil when no
  board runs."
  [chat topic changes &named create]
  (def board telegram-board)
  (when (and board chat topic)
    (def key (topic-key chat topic))
    (def record ((board :topics) key))
    (when (or record create)
      (def record (table/clone (or record @{:chat chat :topic topic :opened (util/now-ms)})))
      (eachp [k v] changes (put record k v))
      (each k (keys changes) (when (nil? (changes k)) (put record k nil)))
      (keep-topic board key (unless (changes :gone) record))
      ((board :runner-poke))
      true)))

(defn body-field
  "Field NAME of a plan's BODY: a JSON object, or multipart parts."
  [body name]
  (cond (dictionary? body) (if-let [parts (body :multipart)] (body-field parts name) (body name))
        (indexed? body) (get (find |(and (indexed? $) (= name ($ 0))) body) 1)))

(defn said-question
  "The line a post's BODY ends on, as the board shows it, or nil: a card's
  HTML is no words of the conversation's."
  [body]
  (def rich (body-field body "rich_message"))
  (def text (if (dictionary? rich) (rich "markdown") (body-field body "caption")))
  (and (string? text) (board-question text)))

(defn telegram-method-name
  "The Bot API method a plan's PATH names: its last segment."
  [path]
  (last (string/split "/" (or path ""))))

(defn note-telegram-write
  "What a write the bot made says of its topics: one it opened, renamed,
  closed, reopened or deleted, or a post in one -- the bot spoke last there."
  [plan result]
  # A card (a rich message's HTML) is the turn's chrome, not words said: the
  # answer that follows it is.
  (when (and telegram-board (dictionary? plan) (result :ok))
    (def body (plan :body))
    (def method (telegram-method-name (plan :path)))
    (def chat (number-string (body-field body "chat_id")))
    (def topic (let [t (body-field body "message_thread_id")] (number-string (if (string? t) (or (scan-number t) t) t))))
    (def answer (result :body))
    (def now (util/now-ms))
    (cond
      (= method "createForumTopic")
      (note-topic chat (topic-id-of answer) @{:name (get-in answer ["result" "name"]) :said now} :create true)
      (= method "editForumTopic") (note-topic chat topic @{:name (body-field body "name")})
      (= method "closeForumTopic") (note-topic chat topic @{:closed true})
      (= method "reopenForumTopic") (note-topic chat topic @{:closed false :said now})
      (= method "deleteForumTopic") (note-topic chat topic @{:gone true})
      (and topic (index-of method ["sendRichMessage" "sendMessage" "sendPhoto" "sendDocument" "sendVoice" "sendMediaGroup"])
           (not (let [rich (body-field body "rich_message")] (and (dictionary? rich) (rich "html")))))
      (let [r (and (dictionary? answer) (answer "result"))]
        (note-topic chat topic @{:said now :bot true
                                 :said-id (number-string (get (if (indexed? r) (get r 0) r) "message_id"))
                                 :question (said-question body)})))))

(defn note-telegram-update
  "What an update says of the bot's topics: a person spoke in one, or it was
  closed, reopened or renamed."
  [adapter update]
  (def message (update "message"))
  (when (and telegram-board (dictionary? message) (message "message_thread_id"))
    (def chat (number-string (get-in message ["chat" "id"])))
    (def topic (number-string (message "message_thread_id")))
    (def said (* 1000 (or (message "date") 0)))
    (cond (message "forum_topic_closed") (note-topic chat topic @{:closed true})
          (message "forum_topic_reopened") (note-topic chat topic @{:closed false :said said})
          (message "forum_topic_edited")
          (when-let [name (get-in message ["forum_topic_edited" "name"])] (note-topic chat topic @{:name name}))
          (= (number-string (get-in message ["from" "id"])) (adapter :bot-user-id)) nil
          (note-topic chat topic @{:said said :bot false :said-id nil :question nil}))))

(defn board-noting-executor
  "INNER, every write it carries out told to the board (note-telegram-write)."
  [inner]
  @{:inner inner
    :run (fn [plan]
           (def result (execute-plan inner plan))
           (try (note-telegram-write plan result)
             ([e] (tasks/log "telegram: the board could not note a write: " e)))
           result)})

# ------------------------------------------------------------ the message

(defn topic-link
  "The t.me link that opens TOPIC in a supergroup CHAT (-100...), or nil."
  [chat topic]
  (and (string? chat) (> (length chat) 4) (string/has-prefix? "-100" chat)
       (string "https://t.me/c/" (string/slice chat 4) "/" topic)))

(defn telegram-board-line
  "ROW as the board and Show all say it: the topic's name as its link, its
  age -- running or waiting for one whose turn does -- and, with QUESTION,
  the question it waits on under it."
  [row question]
  (def name (string/from-bytes ;(filter |(not (index-of $ (string/bytes "[]")))
                                        (string/bytes (or (row :name) (string "topic " (row :topic)))))))
  (def link (topic-link (row :chat) (row :topic)))
  (string (if link (string "[" name "](" link ")") name) " · " (board-when row)
          (if (and question (row :question)) (string "\n↳ " (row :question)) "")))

(defn telegram-board-text
  "ROWS, the open topics newest first, as the board's words: a heading;
  each section holding a topic, its name and count over its newest
  board-rows (Needs you's each with the question it waits on); the counts
  last, CLOSING the topics past their quiet left for the next pass."
  [rows &named closing]
  (def closing (or closing 0))
  (def sections
    (seq [[key name] :in board-sections
          :let [members (board-section-rows rows key) shown (take board-rows members)]
          :when (not (empty? members))]
      (string "**" name "** · " (length members) "\n"
              (string/join (map |(telegram-board-line $ (= key :needs)) shown) "\n")
              (if (> (length members) (length shown))
                (string "\n+" (- (length members) (length shown)) " more: Show all") ""))))
  (string "**Threads**\n\n" (string/join (if (empty? sections) ["No topic is open."] sections) "\n\n")
          "\n\n_" (length rows) " open"
          (if (pos? closing) (string " · " closing " more closing, quiet too long") "")
          " · done topics close after " (math/floor (/ board-done-close-ms 3600000)) " h quiet, any after "
          (math/floor (/ board-quiet-close-ms 86400000)) " days_"))

(defn telegram-board-controls
  "The board's buttons, one row: Show all, and Close all done while any is."
  [rows]
  (def done (length (board-section-rows rows :done)))
  [[["Show all" "nct:board:all"]
    ;(if (pos? done) [[(string "Close all done (" done ")") "nct:board:done" :danger]] [])]])

# ------------------------------------------------------------ the board's pass

(defn- board-execute [board plan]
  (execute-plan (get-in board [:adapter :host :executor]) plan))

(defn board-close-topic
  "Close ROW's topic (closeForumTopic). Whether it closed."
  [board row]
  (def result (board-execute board (topic-close-plan (row :chat) (row :topic))))
  (or (result :ok)
      (do (tasks/log "telegram: the board could not close topic " (row :id) ": " (result :error)) false)))

(defn message-gone?
  "Whether an edit's RESULT says its message is no longer there to edit."
  [result]
  (def error (string (or (result :error) "")))
  (truthy? (or (string/find "message to edit not found" error) (string/find "MESSAGE_ID_INVALID" error))))

(defn telegram-board-publish
  "Say the newest pass in the board's message: edit it in place, or post it
  when there is none yet or it was deleted."
  [board]
  (def chat (board :chat))
  (def target @{:channel-id chat})
  (def rows (board :rows))
  (def text (telegram-board-text rows :closing (board :closing)))
  (def controls (telegram-board-controls rows))
  (def said (string text "\n" (string/format "%j" controls)))
  (def id (board :message-id))
  (unless (= said (board :sent))
    (def edited (and id (board-execute board (edit-message-plan target id text :controls controls :retry true))))
    (cond
      (and edited (edited :ok)) (put board :sent said)
      # Only a message that is gone is posted again: any other refusal keeps
      # the one board, and the next pass tries the edit again.
      (or (nil? edited) (message-gone? edited))
      (let [posted (board-execute board (first (send-message-plan target (first (split-text-chunks text telegram-message-text-limit))
                                                                  :controls controls)))]
        (if (posted :ok)
          (let [new (telegram-message-id (posted :body))]
            (put board :message-id new)
            (put board :sent said)
            (when-let [st (board-store)] (store/state-put st board-state-session chat new)))
          (tasks/log "telegram: the board could not post in " chat ": " (posted :error))))
      (tasks/log "telegram: the board could not edit its message: " (edited :error)))))

(defn telegram-board-pass
  "Sort the open topics, close those past their quiet, and say the rest in
  the board's message. The open topics' rows."
  [board]
  (def host (get-in board [:adapter :host]))
  (def now (util/now-ms))
  (def phases (board-lane-phases host :key |(when-let [topic ($ :thread-id)] (topic-key ($ :channel-id) topic))))
  (def rows @[])
  (def closing @[])
  (eachp [key record] (table/clone (board :topics))
    (unless (record :closed)
      (def topic (record :topic))
      (def said-id (record :said-id))
      (def [row close]
        (board-row key :phase (phases key) :bot (record :bot) :text (record :question)
                   :quiet-ms (- now (max (or (record :said) 0) (or (record :opened) 0)))
                   # The mark is read each pass, never kept.
                   :waits (and (record :bot) said-id (answer-waiting host topic said-id))))
      (cond row (array/push rows (merge row @{:name (record :name) :chat (record :chat) :topic topic}))
            close (array/push closing @{:id key :chat (record :chat) :topic topic}))))
  (var closed 0)
  (each row (take board-closes-per-pass closing)
    (when (board-close-topic board row) (++ closed)))
  (put board :rows (sort-by |($ :quiet-ms) rows))
  (put board :closing (- (length closing) closed))
  (telegram-board-publish board)
  (board :rows))

# ------------------------------------------------------------ its buttons

(defn telegram-board-pressed
  "A press on one of the board's own buttons, answered on a fiber of its
  own -- Show all sends the presser every open topic in their own chat with
  the bot; Close all done, a room operator's, closes every Done topic -- or
  nil for any other press."
  [adapter callback]
  (def data (callback "data"))
  (def board telegram-board)
  (when (and board (string? data) (string/has-prefix? "nct:board:" data))
    (def query (number-string (callback "id")))
    (def user (number-string (get-in callback ["from" "id"])))
    (ev/go
      (fn []
        (try
          (do
            (def host (adapter :host))
            (def rows (board :rows))
            (def done (board-section-rows rows :done))
            (def closer (and (= data "nct:board:done") (operator? host user)))
            (def said
              (cond
                (= data "nct:board:all")
                (let [sent (board-execute board (first (send-message-plan @{:channel-id user}
                                                                          (first (split-text-chunks (board-list-text rows telegram-board-line)
                                                                                                    telegram-message-text-limit)))))]
                  (if (sent :ok) "Every open topic is in your chat with the bot."
                    "Open a chat with the bot first: Telegram lets a bot write only to who wrote to it."))
                (not= data "nct:board:done") "This button is out of date."
                (not closer) "Only the room's operators can close topics from the board."
                (empty? done) "No topic is done."
                (string "Closing " (length done) " done topic" (if (= 1 (length done)) "" "s") ".")))
            (execute-delivery (answer-callback-plans @{:id query} :text said) (host :executor))
            (when (and closer (not (empty? done)))
              (each row done (board-close-topic board row))
              ((board :runner-poke))))
          ([e] (tasks/log "telegram: a board press failed: " e)))))
    true))

(defn start-telegram-board
  "Start the thread board channels.telegram.board_chat names, on a fiber of
  its own. Its stop thunk, or nil when no board chat is named."
  [adapter section]
  (def chat (config-string section "board_chat" ""))
  (unless (empty? chat)
    (def board @{:adapter adapter :chat chat :topics @{} :rows @[] :closing 0 :runner-poke (fn [])
                 :message-id (when-let [st (board-store)] (store/state-get st board-state-session chat))})
    (load-topics board)
    # One board edits the message: a board already running stands down.
    (when-let [old telegram-board] ((old :stop)))
    (set telegram-board board)
    (def runner (run-board "telegram: the board" |(telegram-board-pass board)))
    (put board :runner-poke (runner :poke))
    (def id (get-in adapter [:host :id]))
    # /threads is the kit's; it answers this board's list.
    (def thunk (register-board id (fn [] (board-list-text (board :rows) telegram-board-line))))
    (def stop (fn []
                ((runner :stop))
                (unregister-board id thunk)
                (when (= telegram-board board) (set telegram-board nil))))
    (put board :stop stop)
    stop))
