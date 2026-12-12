# channel-discord/board.janet -- the thread board: one message saying which
# threads wait on whom.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (board.lisp).
#
# channels.discord.board_channel names a channel the bot keeps ONE message
# in, edited in place: every open thread the bot started, by who moves next
# -- the sections, a thread's state and when it closes are the kit's
# (board-row); this file reads Discord's threads and draws the message, a
# stacked list that reads the same on a phone as on a desktop.
#
# Closing is Discord's archive: the thread leaves the channel's open
# threads, kept and searchable, and opens again once anyone writes in it.
# The board's Close all done closes every Done thread.
#
# One authority per fact, and the board owns none of them: open or closed
# is Discord's archive, who spoke last and what is the thread's own newest
# message, running and waiting are the kit's lanes. The board keeps only
# its message's id, in the store, so a restart edits the same message. A
# pass reads the guild's open threads once and a thread's newest words only
# when its newest message moved, and edits the message only when what it
# says changed.

(def board-closes-per-pass "The most threads one pass closes: a backlog closes over several passes." 40)

(def board-state-session
  "The state namespace the board keeps its message's id in, one key a
  board channel."
  "channel-board")

(def board-accents
  "Each of the kit's sections (board-sections) by the accent its container
  wears."
  {:needs 0xFA8B3E :noans 0xF23F43 :running 0x23A55A :done 0x80848E})

(var discord-board "The live thread board, or nil when no board_channel is set." nil)

(defn- board-store [] (try (organism/store) ([_] nil)))

# ------------------------------------------------------------ the pure halves

(defn discord-board-line
  "ROW as the board's line: the thread's link and its age -- running or
  waiting for one whose turn does (board-when) -- and, with QUESTION, the
  question it ends on in small print under it."
  [row &named question]
  (string "<#" (row :id) "> · " (board-when row)
          (if (and question (row :question)) (string "\n-# " (discord-escape (row :question))) "")))

(defn board-list-line
  "ROW as Show all and /threads list it (board-list-text): its line, and
  with QUESTION its question after a dash."
  [row question]
  (string (discord-board-line row)
          (if (and question (row :question)) (string " — " (discord-escape (row :question))) "")))

(defn board-section-data
  "The data a section's own Show all sends: ncd:board:all:<section>."
  [key]
  (string "ncd:board:all:" key))

(defn board-show-text
  "What a Show all press sending DATA answers: every one of ROWS by section
  for the board's own, every thread of one section for a section's
  (board-section-data) -- never cut, however many messages it takes -- or
  nil for a press that is no Show all this board draws."
  [data rows]
  (defn listed [rows] (board-list-text rows board-list-line :limit math/int-max))
  (if (= data "ncd:board:all")
    (listed rows)
    (when-let [[key name] (find |(= data (board-section-data ($ 0))) board-sections)]
      (def members (board-section-rows rows key))
      (if (empty? members) (string "No thread is under " name " now.") (listed members)))))

(defn board-components
  "ROWS, the open threads newest first, as the board's Components V2
  message: a heading; for each section holding a thread, a container
  wearing its accent, its name and count over its newest board-rows threads
  (Needs you's each with the question it ends on), and a section holding
  more its own Show all; the counts in small print, CLOSING the threads
  left to close; Show all, and Close all done while any is done."
  [rows &named closing]
  # Discord's caps on one message: 40 components however nested, 4000
  # characters across its text. Four sections of a text and a one-button
  # row each, a heading, a footer and two buttons -- 21 -- stay inside both.
  (def closing (or closing 0))
  (def sections
    (seq [[key name] :in board-sections
          :let [members (board-section-rows rows key) shown (take board-rows members)]
          :when (not (empty? members))]
      @{"type" 17 "accent_color" (board-accents key)
        "components"
        @[(text-display (string "**" name "** · " (length members) "\n"
                                (string/join (map |(discord-board-line $ :question (= key :needs)) shown) "\n"))
                        850)
          # The threads this section leaves out are one press away, under
          # the section they belong to.
          ;(if (> (length members) (length shown))
             [@{"type" 1 "components" @[(control-button [(string "Show all " (length members)) (board-section-data key) :secondary])]}]
             [])]}))
  (def done (length (board-section-rows rows :done)))
  @[(text-display "### Threads" 40)
    ;(if (empty? sections) [(text-display "No thread is open." 40)] sections)
    (text-display (string "-# " (length rows) " open"
                          (if (pos? closing) (string " · " closing " more closing, quiet too long") "")
                          " · done threads close after " (math/floor (/ board-done-close-ms 3600000))
                          " h quiet, any after " (math/floor (/ board-quiet-close-ms 86400000)) " days")
                  200)
    @{"type" 1 "components" @[(control-button ["Show all" "ncd:board:all" :secondary])
                              ;(if (pos? done) [(control-button [(string "Close all done (" done ")") "ncd:board:done" :danger])] [])]}])

# ------------------------------------------------------------ the board's pass

(defn board-call
  "One REST call as the bot: [OK BODY STATUS ERROR]."
  [board method path &opt body]
  (def r (execute-plan (get-in board [:adapter :host :executor]) (rest-plan method path "board" true 30 body)))
  [(r :ok) (r :body) (r :status) (r :error)])

(defn board-words
  "[BOT TEXT READ SAID-ID] of THREAD-ID's newest words: its newest message
  with words or files in it, SAID-ID, a card's wordless message passed over
  -- read again only when the thread's newest message, LAST-ID, moved. READ
  false: the thread could not be read."
  [board thread-id last-id]
  (def bot (get-in board [:adapter :bot-user-id]))
  (def known ((board :heard) thread-id))
  (if (and known (= (known 0) last-id))
    [(known 1) (known 2) true (known 3)]
    (let [[ok body] (board-call board "GET" (string "/channels/" thread-id "/messages?limit=10"))]
      (if (not (and ok (indexed? body)))
        [nil nil false nil]
        (let [said (find |(and (dictionary? $) (index-of ($ "type") [0 19])
                               (or (not (util/blank? (or ($ "content") "")))
                                   (not (empty? (or ($ "attachments") [])))))
                         body)
              bot-said (truthy? (and said bot (= bot (get-in said ["author" "id"]))))
              text (and said (said "content"))
              said-id (and said (said "id"))]
          (put (board :heard) thread-id [last-id bot-said text said-id])
          [bot-said text true said-id])))))

(defn board-close
  "Close THREAD-ID (thread-close-plan). Whether it closed."
  [board thread-id]
  (def r (execute-plan (get-in board [:adapter :host :executor]) (thread-close-plan thread-id)))
  (or (r :ok)
      (do (tasks/log "discord: the board could not close thread " thread-id ": " (r :error)) false)))

(defn discord-board-publish
  "Say the newest pass in the board's message: edit it in place, or post it
  when there is none yet or it was deleted."
  [board]
  (def channel (board :channel))
  (def body @{"flags" discord-components-v2
              "components" (board-components (board :rows) :closing (board :closing))
              "allowed_mentions" @{"parse" @[]}})
  (def encoded (json/encode body))
  (def id (board :message-id))
  (unless (= encoded (board :sent))
    (def [edited _ status error]
      (if id (board-call board "PATCH" (string "/channels/" channel "/messages/" id) body) [false nil 404 nil]))
    (cond
      edited (put board :sent encoded)
      # Only a message that is gone is posted again: any other refusal
      # keeps the one board, and the next pass tries the edit again.
      (= status 404)
      (let [[posted message] (board-call board "POST" (string "/channels/" channel "/messages") body)]
        (if posted
          (let [new (and (dictionary? message) (message "id"))]
            (put board :message-id new)
            (put board :sent encoded)
            (when-let [st (board-store)] (store/state-put st board-state-session channel new)))
          (tasks/log "discord: the board could not post in " channel)))
      (tasks/log "discord: the board could not edit its message (" status "): " error))))

(defn discord-board-pass
  "Read the open threads, close those past their quiet, and say the rest in
  the board's message. The open threads' rows."
  [board]
  (def adapter (board :adapter))
  (def host (adapter :host))
  (def now (util/now-ms))
  (unless (board :guild)
    (def [ok body] (board-call board "GET" (string "/channels/" (board :channel))))
    (when (and ok (dictionary? body)) (put board :guild (body "guild_id"))))
  (when-let [guild (board :guild)]
    (def [ok body status error] (board-call board "GET" (string "/guilds/" guild "/threads/active")))
    (if (not ok)
      (tasks/log "discord: the board could not read the open threads (" status "): " error)
      (do
        (def phases (board-lane-phases host))
        (def rows @[])
        (def closing @[])
        (each thread (or (and (dictionary? body) (body "threads")) [])
          (def id (thread "id"))
          (def last-id (or (thread "last_message_id") id))
          (def quiet (- now (or (snowflake-ms last-id) now)))
          (def phase (phases id))
          (when (= (adapter :bot-user-id) (thread "owner_id"))
            (if (and (nil? phase) (>= quiet board-quiet-close-ms))
              # Quiet past any thread's time: it closes whatever was said last.
              (array/push closing id)
              (let [[bot text read said-id] (board-words board id last-id)]
                (when (or read phase)
                  # The mark is read each pass, never kept: an answer read
                  # the moment it posted is marked a moment later.
                  (def [row close]
                    (board-row id :phase phase :bot bot :text text :quiet-ms quiet
                               :waits (and bot said-id (answer-waiting host id said-id))))
                  (cond row (array/push rows row)
                        close (array/push closing id)))))))
        (var closed 0)
        (each id (take board-closes-per-pass closing)
          (when (board-close board id) (++ closed)))
        (put board :rows (sort-by |($ :quiet-ms) rows))
        (put board :closing (- (length closing) closed))
        (discord-board-publish board)
        (board :rows)))))

# ------------------------------------------------------------ its buttons

(defn discord-board-pressed
  "A press on one of the board's own buttons, answered on a fiber of its
  own -- Show all lists every open thread, a section's Show all every one
  of that section, to the presser alone and whole (board-show-text); Close
  all done, a room operator's, closes every Done thread -- or nil for any
  other press."
  [press]
  (def data (press :data))
  (def board discord-board)
  (when (and board (string? data) (string/has-prefix? "ncd:board:" data))
    (ev/go
      (fn []
        (try
          (do
            (def host (get-in board [:adapter :host]))
            (def rows (board :rows))
            (def done (board-section-rows rows :done))
            (def closer (and (= data "ncd:board:done") (operator? host (press :user-id))))
            (execute-delivery
              (interaction-ack-plans press :whole true
                                     :text (or (board-show-text data rows)
                                               (cond (not= data "ncd:board:done") "This button is out of date."
                                                     (not closer) "Only the room's operators can close threads from the board."
                                                     (empty? done) "No thread is done."
                                                     (string "Closing " (length done) " done thread"
                                                             (if (= 1 (length done)) "" "s") "."))))
              (host :executor))
            (when (and closer (not (empty? done)))
              (each row done (board-close board (row :id)))
              ((board :runner-poke))))
          ([e] (tasks/log "discord: a board press failed: " e)))))
    true))

(defn start-discord-board
  "Start the thread board channels.discord.board_channel names, on a fiber
  of its own. Its stop thunk, or nil when no board channel is named."
  [adapter section]
  (def channel (config-string section "board_channel" ""))
  (unless (empty? channel)
    (def board @{:adapter adapter :channel channel :guild nil :heard @{} :rows @[] :closing 0
                 :runner-poke (fn [])
                 :message-id (when-let [st (board-store)] (store/state-get st board-state-session channel))})
    # One board edits the message: a board already running stands down.
    (when-let [old discord-board] ((old :stop)))
    (set discord-board board)
    # Discord's board reads the threads themselves: no burst of notes to wait out.
    (def runner (run-board "discord: the board" |(discord-board-pass board) :settle 0))
    (put board :runner-poke (runner :poke))
    (def id (get-in adapter [:host :id]))
    # /threads is the kit's; it answers this board's list.
    (def thunk (register-board id (fn [] (board-list-text (board :rows) board-list-line))))
    (def stop (fn []
                ((runner :stop))
                (unregister-board id thunk)
                (when (= discord-board board) (set discord-board nil))))
    (put board :stop stop)
    stop))
