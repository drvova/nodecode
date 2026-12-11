# channel-slack/board.janet -- the thread board on Slack: the threads the
# bot answers in, by who moves next, in one message it keeps.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (board.lisp).
#
# channels.slack.board_channel names a channel the bot keeps ONE message
# in, edited in place: every open thread the bot answers in, by who moves
# next -- the sections, a thread's state and when it leaves are the kit's
# (board-row); this file knows the threads and draws the message.
#
# A Slack thread is the replies under one message, and the bot's answer
# opens one under its ask, so the board knows a thread by what passes the
# bot: its own posts in one, which the host's executor shows it
# (note-slack-write -- a turn's card puts the thread on the board, any other
# post says the bot spoke last), and what people say there (the events,
# note-slack-message). A DM is one person's and stays off it. A thread's
# name is the first line of the message it hangs off and its link Slack's
# permalink, each read once (conversations.replies, chat.getPermalink).
# What the board knows is kept in the store as one value, so a restart
# reads the same threads; it is kept only while a board runs. Running and
# waiting are the kit's lanes, and an answer's waiting mark the kit's
# (answer-waiting).
#
# Slack closes no thread, so a finished one leaves the board: a Done thread
# after 48 hours quiet, any other after 7 days. Show all shows the presser
# every open thread in a message only they see; Clear done, a room
# operator's, takes every Done thread off the board.

(def board-reads-per-pass
  "The most threads one pass reads the name and link of, newest first: a
  backlog is read over several passes."
  10)

(def board-kept "The most threads the board keeps, newest first: what one stored value holds." 500)

(def board-state-session
  "The state the board keeps: \"threads\", every thread it knows as one JSON
  array, and \"message:<channel>\", the ts of its message in that channel."
  "channel-slack-board")

(var slack-board
  "The live thread board, or nil when no board_channel is set: threads are
  noted only while it runs."
  nil)

# ------------------------------------------------------------ the threads, as the bot saw them

(defn thread-said
  "The newest moment anything happened in RECORD's thread."
  [record]
  (max (or (record :said) 0) (or (record :opened) 0)))

(defn board-threads-json
  "RECORDS as the one JSON array the store keeps."
  [records]
  (json/encode
    (seq [r :in records]
      @{"channel" (r :channel) "root" (r :root) "opened" (or (r :opened) 0) "said" (or (r :said) 0)
        "bot" (if (r :bot) 1 0) "said_id" (or (r :said-id) "") "question" (or (r :question) "")
        "read" (if (r :read) 1 0) "name" (or (r :name) "") "link" (or (r :link) "")})))

(defn thread-record-of
  "One stored JSON OBJECT as a thread record."
  [object]
  (defn text [key] (let [v (object key)] (when (and (string? v) (not (empty? v))) v)))
  (defn number [key] (let [v (object key)] (if (number? v) (math/floor v) 0)))
  @{:channel (text "channel") :root (text "root") :opened (number "opened") :said (number "said")
    :bot (= 1 (number "bot")) :said-id (text "said_id") :question (text "question")
    :read (= 1 (number "read")) :name (text "name") :link (text "link")})

(defn- board-store [] (try (organism/store) ([_] nil)))

(defn load-board
  "Read what the store keeps of BOARD: its threads, and its message in its
  channel."
  [board]
  (when-let [st (board-store)]
    (try
      (do
        (def threads (store/state-get st board-state-session "threads"))
        (def message (store/state-get st board-state-session (string "message:" (board :channel))))
        (each object (or (and threads (json/decode threads)) [])
          (def record (thread-record-of object))
          (when (and (record :channel) (record :root))
            (put (board :threads) (book-key (record :channel) (record :root)) record)))
        (put board :message-id (and message (get (json/decode message) "ts"))))
      ([e] (tasks/log "slack: the board could not read its threads: " e)))))

(defn save-board
  "Tell the store what BOARD knows of its threads, when that changed: the
  newest board-kept, the rest forgotten."
  [board]
  (when (board :dirty)
    (def table (board :threads))
    (def all (sort-by |(- (thread-said ($ 1))) (pairs table)))
    (each [key _] (drop board-kept all) (put table key nil))
    (put board :dirty false)
    (when-let [st (board-store)]
      (try (store/state-put st board-state-session "threads"
                            (board-threads-json (map |($ 1) (take board-kept all))))
        ([e] (tasks/log "slack: the board could not keep its threads: " e))))))

(defn set-thread
  "CHANGES, a table, over what BOARD knows of thread KEY -- one it knows,
  or, with CREATE, one in CHANNEL that ROOT starts. Whether the thread is
  on the board."
  [board key changes &named create channel root]
  (def record ((board :threads) key))
  (when (or record create)
    (def record (table/clone (or record @{:channel channel :root root :opened (util/now-ms)})))
    (eachp [k v] changes (put record k v))
    # A change that clears a member writes it as nil: put drops it.
    (each k (keys changes) (when (nil? (changes k)) (put record k nil)))
    (put (board :threads) key record)
    (put board :dirty true)
    true))

(defn forget-thread
  "Take thread KEY off BOARD."
  [board key]
  (when ((board :threads) key)
    (put (board :threads) key nil)
    (put board :dirty true)))

(defn note-thread
  "What the bot saw of the thread ROOT starts in CHANNEL: CHANGES over what
  it knew -- only of a thread on the board (CREATE: one the bot posts in
  now; never a DM's). nil when no board runs."
  [channel root changes &named create]
  (def board slack-board)
  (when (and board channel root (not (dm-channel? channel)))
    (when (set-thread board (book-key channel root) changes :create create :channel channel :root root)
      ((board :runner-poke))
      true)))

(defn posted-words
  "The words a post's BODY says: its markdown block's, else its text."
  [body]
  (when (dictionary? body)
    (or (when-let [blocks (body "blocks")]
          (when (indexed? blocks)
            (get (find |(and (dictionary? $) (= "markdown" ($ "type"))) blocks) "text")))
        (body "text"))))

(defn note-slack-write
  "What a write the bot made says of its threads: a post in one. A turn's
  card (the post send_card labels) puts its thread on the board; any other
  post there, an answer's words or files, says the bot spoke last. PLAN nil
  -- a typing beat Slack cannot show -- says nothing."
  [plan result]
  (def body (and (dictionary? plan) (plan :body)))
  (when (and slack-board (dictionary? body) (result :ok))
    (def [channel thread words]
      (cond (= (plan :path) "/chat.postMessage")
            [(body "channel") (body "thread_ts") (posted-words body)]
            (= (plan :method) upload-method)
            (let [message (body "message")]
              [(body "channel_id")
               (or (and (dictionary? message) (message "thread_ts")) (body "thread_ts"))
               (posted-words message)])
            [nil nil nil]))
    (when (and channel thread)
      (if (= (plan :audit-label) "send_card")
        (note-thread channel thread @{:said (util/now-ms)} :create true)
        (note-thread channel thread @{:said (util/now-ms) :bot true
                                      :said-id (slack-message-id (result :body))
                                      :question (and words (board-question words))}
                     :create true)))))

(defn note-slack-message
  "What a message event says of the bot's threads: someone other than the
  bot spoke in one."
  [adapter message]
  (when slack-board
    (def channel (message "channel"))
    (def ts (message "ts"))
    (def root (message "thread_ts"))
    (def subtype (message "subtype"))
    (when (and (string? channel) (string? ts) (string? root) (not= ts root)
               (or (nil? subtype) (index-of subtype ["file_share" "thread_broadcast" "me_message"]))
               (nil? (message "bot_id"))
               (not= (message "user") (adapter :bot-user-id)))
      (note-thread channel root @{:said (ts-ms ts) :bot false :said-id nil :question nil}))))

(defn board-noting-executor
  "INNER, every write it carries out told to the board (note-slack-write)."
  [inner]
  @{:inner inner
    :run (fn [plan]
           (def result (execute-plan inner plan))
           (try (note-slack-write plan result)
             ([e] (tasks/log "slack: the board could not note a write: " e)))
           result)})

(defn lane-thread-key
  "The board's key of the thread a lane whose TARGET is that answers in:
  the thread its ask lives in, or the one the answer opens under it."
  [book target]
  (def channel (target :channel-id))
  (def message (target :message-id))
  (and channel message (book-key channel (or (thread-root book channel message) message))))

# ------------------------------------------------------------ names and links

(var board-user-name
  "(fn [adapter user-id]) -> the person's display name, or nil: the
  adapter's own users.info reader, set once adapter.janet defines it."
  (fn [adapter user-id] nil))

(defn- strip-bytes [text]
  (string/from-bytes ;(filter |(not (index-of $ (string/bytes "[]`*"))) (string/bytes text))))

(defn thread-name
  "The name the board gives a thread whose first message says TEXT: its
  first line as a person reads it, the bot's own mention left out and
  anyone else's as their name (NAME-OF a user id's name, or nil)."
  [text bot-user-id name-of]
  (do
    (def plain (slack-plain-text (slack-strip-mention (or text "") bot-user-id)))
    (def named
      (peg/replace-all ~(* "<@" (<- (some (+ (range "AZ") (range "09")))) (? (* "|" (any (if-not ">" 1)))) ">")
                       (fn [_ id] (string "@" (or (name-of id) id)))
                       plain))
    (def line (find |(not (empty? $))
                    (map |(string/trim (board-strip-marks (string/trim $)))
                         (string/split "\n" named))))
    (when line (board-clip (strip-bytes line) 60))))

(defn- board-execute [board plan]
  (execute-plan (get-in board [:adapter :host :executor]) plan))

(defn read-thread
  "What Slack says of the thread ROOT starts in CHANNEL: [NAME LINK], its
  first message's first line (thread-name) and its permalink, nil for
  either Slack would not say."
  [board channel root]
  (def adapter (board :adapter))
  (def said (board-execute board (rest-plan "GET" (string "/conversations.replies?channel=" channel "&ts=" root "&limit=1")
                                            "board_thread_root" false 10)))
  (def messages (and (said :ok) (dictionary? (said :body)) (get-in said [:body "messages"])))
  (def first-message (and (indexed? messages) (not (empty? messages)) (messages 0)))
  (def linked (board-execute board (rest-plan "GET" (string "/chat.getPermalink?channel=" channel "&message_ts=" root)
                                              "board_thread_link" false 10)))
  (def link (and (linked :ok) (dictionary? (linked :body)) (get-in linked [:body "permalink"])))
  [(and (dictionary? first-message) (= root (first-message "ts"))
        (thread-name (first-message "text") (adapter :bot-user-id) |(board-user-name adapter $)))
   (and (string? link) (not (empty? link)) link)])

(defn read-thread-names
  "Read the name and link of ROWS' threads not read yet, the newest
  board-reads-per-pass of them. ROWS, each named and linked as its thread
  now is."
  [board rows]
  (def unread (filter |(when-let [r ((board :threads) ($ :id))] (not (r :read))) rows))
  (each row (take board-reads-per-pass unread)
    (def [name link] (read-thread board (row :channel) (row :root)))
    (set-thread board (row :id) @{:read true :name name :link link}))
  (seq [row :in rows :let [r (or ((board :threads) (row :id)) @{})]]
    (merge row @{:name (r :name) :link (r :link)})))

# ------------------------------------------------------------ the message

(defn slack-board-line
  "ROW as the board and Show all say it: an item, the thread's name as its
  link and its age -- running or waiting for one whose turn does -- and,
  with QUESTION, the question it waits on under it."
  [row question]
  (def name (or (row :name) "A thread"))
  (string "- " (if (row :link) (string "[" name "](" (row :link) ")") name) " · " (board-when row)
          (if (and question (row :question)) (string "\n  ↳ " (row :question)) "")))

(defn slack-board-text
  "ROWS, the open threads newest first, as the board's words: a heading;
  each section holding a thread, its name and count over its newest
  board-rows (Needs you's each with the question it waits on); under them,
  small (the footer), the count and when a thread leaves."
  [rows]
  (def sections
    (seq [[key name] :in board-sections
          :let [members (board-section-rows rows key) shown (take board-rows members)]
          :when (not (empty? members))]
      (string "**" name "** · " (length members) "\n"
              (string/join (map |(slack-board-line $ (= key :needs)) shown) "\n")
              (if (> (length members) (length shown))
                (string "\n+" (- (length members) (length shown)) " more: Show all") ""))))
  (slack-answer-body
    (string "**Threads**\n\n" (string/join (if (empty? sections) ["No thread is open."] sections) "\n\n"))
    (string (length rows) " open · a done thread leaves the board after "
            (math/floor (/ board-done-close-ms 3600000)) " h quiet, any after "
            (math/floor (/ board-quiet-close-ms 86400000)) " days")))

(defn slack-board-controls
  "The board's buttons, one row: Show all, and Clear done while any is."
  [rows]
  (def done (length (board-section-rows rows :done)))
  [[["Show all" "ncs:board:all"]
    ;(if (pos? done) [[(string "Clear done (" done ")") "ncs:board:done" :danger]] [])]])

(defn slack-board-publish
  "Say the newest pass in the board's message: edit it in place, or post it
  when there is none yet or it was deleted."
  [board]
  (def channel (board :channel))
  (def target @{:channel-id channel})
  (def rows (board :rows))
  (def text (slack-board-text rows))
  (def controls (slack-board-controls rows))
  (def said (string text "\n" (string/format "%j" controls)))
  (def id (board :message-id))
  (unless (= said (board :sent))
    (def edited (and id (board-execute board (edit-plan target id text :controls controls :retry true))))
    (cond
      (and edited (edited :ok) (edited :body)) (put board :sent said)
      # Only a message that is gone is posted again -- the Slack executor
      # settles message_not_found as done, with no body -- and any other
      # refusal keeps the one board: the next pass tries the edit again.
      (or (nil? edited) (edited :ok))
      (let [posted (board-execute board (api-plan "chat.postMessage" (message-body target text :controls controls)
                                                  "board_post" :retry true))]
        (if (posted :ok)
          (let [new (slack-message-id (posted :body))]
            (put board :message-id new)
            (put board :sent said)
            (when-let [st (board-store)]
              (store/state-put st board-state-session (string "message:" channel) (json/encode @{"ts" new}))))
          (tasks/log "slack: the board could not post in " channel ": " (posted :error))))
      (tasks/log "slack: the board could not edit its message: " (edited :error)))))

# ------------------------------------------------------------ the board's pass

(defn slack-board-pass
  "Sort the open threads, take those past their quiet off the board, read
  the names and links not read yet, and say the rest in the board's
  message. The open threads' rows."
  [board]
  (def adapter (board :adapter))
  (def host (adapter :host))
  (def now (util/now-ms))
  (def phases (board-lane-phases host :key |(lane-thread-key (adapter :threads) $)))
  (def rows @[])
  (eachp [key record] (table/clone (board :threads))
    (def said-id (record :said-id))
    (def [row leave]
      (board-row key :phase (phases key) :bot (record :bot) :text (record :question)
                 :quiet-ms (- now (thread-said record))
                 # The mark is read each pass, never kept; a Slack lane's
                 # room is its channel.
                 :waits (and (record :bot) said-id (answer-waiting host (record :channel) said-id))))
    (cond row (array/push rows (merge row @{:channel (record :channel) :root (record :root)}))
          leave (forget-thread board key)))
  (put board :rows (read-thread-names board (sort-by |($ :quiet-ms) rows)))
  (save-board board)
  (slack-board-publish board)
  (board :rows))

# ------------------------------------------------------------ its buttons

(defn slack-board-pressed
  "A PRESS on one of the board's own buttons, answered on a fiber of its
  own -- Show all shows the presser every open thread in a message only
  they see; Clear done, a room operator's, takes every Done thread off the
  board -- or nil for any other press."
  [adapter press]
  (def data (press :data))
  (def board slack-board)
  (when (and board (string? data) (string/has-prefix? "ncs:board:" data))
    (ev/go
      (fn []
        (try
          (do
            (def host (adapter :host))
            (def rows (board :rows))
            (def done (board-section-rows rows :done))
            (def clearer (and (= data "ncs:board:done") (operator? host (press :user-id))))
            (def said (cond (= data "ncs:board:all") (board-list-text rows slack-board-line :limit 11000)
                            (not= data "ncs:board:done") "This button is out of date."
                            (not clearer) "Only the room's operators can clear the board."
                            (empty? done) "No thread is done."
                            (string "Cleared " (length done) " done thread" (if (= 1 (length done)) "" "s") " from the board.")))
            (when (and clearer (not (empty? done)))
              (each row done (forget-thread board (row :id)))
              ((board :runner-poke)))
            (each plan (or (ack-plan press :text said) []) (board-execute board plan)))
          ([e] (tasks/log "slack: a board press failed: " e)))))
    true))

(defn start-slack-board
  "Start the thread board channels.slack.board_channel names, on a fiber of
  its own. Its stop thunk, or nil when no board channel is named."
  [adapter section]
  (def channel (config-string section "board_channel" ""))
  (unless (empty? channel)
    (def board @{:adapter adapter :channel channel :threads @{} :dirty false :rows @[]
                 :runner-poke (fn [])})
    (load-board board)
    # One board edits the message: a board already running stands down.
    (when-let [old slack-board] ((old :stop)))
    (set slack-board board)
    (def runner (run-board "slack: the board" |(slack-board-pass board)))
    (put board :runner-poke (runner :poke))
    (def id (get-in adapter [:host :id]))
    # /threads is the kit's; it answers this board's list.
    (def thunk (register-board id (fn [] (board-list-text (board :rows) slack-board-line))))
    (def stop (fn []
                ((runner :stop))
                (unregister-board id thunk)
                (when (= slack-board board) (set slack-board nil))))
    (put board :stop stop)
    stop))
