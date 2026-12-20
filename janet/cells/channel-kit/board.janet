# channel-kit/board.janet -- what a thread board says, on every platform
# that keeps one, and /threads.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (board.lisp). A thread board is
# one message a platform keeps, edited in place: every open thread the bot
# started, by who moves next. What a thread's state is, when it closes by
# itself and how its age and question read are the kit's (here); reading
# the threads and drawing the message are the platform's
# (channel-slack/board.janet, channel-telegram/board.janet,
# channel-discord/board.janet).
#
# Needs you: the thread's newest words are an answer of the bot's its turn
# marked waiting on someone (channel_answer_waits, or choices on it) --
# marked, never guessed from a question mark. No answer: someone else spoke
# last, or nobody did, and nothing runs there. Running: a turn runs there,
# or waits to. Done: the bot answered and asked nothing. Most urgent first.
#
# A board closes what is finished: a Done thread after 48 hours quiet, any
# other after 7 days, never one a turn runs or waits in. /threads answers
# the board of the platform it is typed on (every board, typed elsewhere).

(def board-done-close-ms "How long a Done thread stays open with nothing said in it." (* 48 60 60 1000))
(def board-quiet-close-ms "How long any thread stays open with nothing said in it." (* 7 24 60 60 1000))
(def board-rows "The threads a section shows, newest first; Show all lists every one." 5)

(def board-sections
  "The board's sections in the order it shows them: the state and its name.
  Running holds the threads whose turn waits, too."
  [[:needs "Needs you"] [:noans "No answer"] [:running "Running"] [:done "Done"]])

(defn board-clip
  "TEXT cut to LIMIT characters, an ellipsis ending one that was cut."
  [text limit]
  (if (<= (code-point-count text) limit) text
    (string (string/slice text 0 (code-point-offset text 0 (- limit 1))) "…")))

(defn board-strip-marks
  "LINE without the list, quote and heading marks it starts with."
  [line]
  (if-let [m (peg/match ~(* (some (set "-*>#")) (any (set " \t")) (<- (any 1))) line)] (m 0) line))

(defn board-said-lines
  "TEXT's lines with words in them, small print (`-#') left out."
  [text]
  (filter |(not (or (empty? $) (string/has-prefix? "-#" $))) (map string/trim (string/split "\n" (or text "")))))

(defn board-state
  "One thread's state: PHASE, its lane's :running or :queued, first; else
  from its newest words, the bot's when BOT: an answer marked waiting
  (WAITS) :needs, the bot's otherwise :done, anyone else's or none :noans."
  [&named phase bot waits]
  (cond (index-of phase [:running :queued]) phase
        (not bot) :noans
        waits :needs
        :done))

(defn board-close?
  "Whether a thread in STATE, QUIET-MS since anything was said in it,
  closes by itself."
  [state quiet-ms]
  (case state
    :running false
    :queued false
    :done (>= quiet-ms board-done-close-ms)
    (>= quiet-ms board-quiet-close-ms)))

(defn board-age
  "MS as the board says an age: minutes, then hours, then days."
  [ms]
  (def minutes (math/floor (/ (max ms 0) 60000)))
  (cond (< minutes 60) (string (max 1 minutes) "m")
        (< minutes (* 48 60)) (string (math/floor (/ minutes 60)) "h")
        (string (math/floor (/ minutes 1440)) "d")))

(defn board-question
  "The question TEXT ends on, as a line the board can show under its thread."
  [text]
  (when-let [line (last (board-said-lines text))]
    (def bare (board-strip-marks line))
    (board-clip (string (peg/replace-all '(+ "**" "__" "`") "" bare)) 90)))

(defn board-when
  "How the board dates ROW: running or waiting for one whose turn does,
  else its age."
  [row]
  (case (row :state) :running "running" :queued "waiting" (board-age (row :quiet-ms))))

(defn board-section-rows
  "The ROWS section KEY shows: :running's are those running and waiting."
  [rows key]
  (filter |(index-of ($ :state) (if (= key :running) [:running :queued] [key])) rows))

(defn board-row
  "[ROW CLOSE]: thread ID's row {:id :state :quiet-ms :question}, from its
  lane's PHASE and its newest words -- the bot's when BOT, TEXT, marked
  WAITS (a question, \"\" for the answer's own last line) -- or [nil true]
  when the thread is to close. A Needs-you row carries the question it
  waits on."
  [id &named phase bot waits text quiet-ms]
  (def state (board-state :phase phase :bot bot :waits waits))
  (if (board-close? state quiet-ms)
    [nil true]
    [@{:id id :state state :quiet-ms quiet-ms
       :question (when (= state :needs)
                   (if (and (string? waits) (not (empty? waits))) (board-clip waits 90) (board-question text)))}
     false]))

(defn board-lane-phases
  "KEY of a lane's target -> :running where a turn of HOST's runs in that
  thread, :queued where one only waits to. KEY answers nil for a lane in no
  thread."
  [host &named key]
  (def key (or key |($ :thread-id)))
  (def phases @{})
  (each lane (values (host :lanes))
    (when-let [thread (key (or (lane :target) @{}))]
      (cond (lane :active-turn-id) (put phases thread :running)
            (and (lane :digest) (= :queued ((lane :digest) :phase)))
            (unless (phases thread) (put phases thread :queued)))))
  phases)

(defn board-list-text
  "Every one of ROWS by section, LINE's line a thread -- LINE takes a row
  and whether its section shows its question -- cut to LIMIT characters
  with what was left out counted: what Show all and /threads answer."
  [rows line &named limit]
  (def limit (or limit 1900))
  (def lines @[])
  (var left 0)
  (var size 0)
  (each [key name] board-sections
    (def members (board-section-rows rows key))
    (unless (empty? members)
      (each text [(string "**" name "** · " (length members)) ;(map |(line $ (= key :needs)) members)]
        (if (< (+ size (length text) 1) limit)
          (do (array/push lines text) (+= size (+ 1 (length text))))
          (++ left)))))
  (if (empty? rows) "No thread is open."
    (string (string/join lines "\n") (if (pos? left) (string "\n+" left " more lines") ""))))

# ------------------------------------------------------------ the board's beat

(var board-pass-seconds "How often a board reads its threads again with nothing new said." 60)
(var board-settle-seconds "The least time between two passes: what a turn's burst of posts waits." 3)

(defn run-board
  "Run PASS, a board's pass, on a fiber of its own: now, then every
  EVERY seconds (board-pass-seconds), or sooner after a poke, a burst of
  pokes one pass SETTLE seconds (board-settle-seconds) after the first.
  {:poke (fn []) :stop (fn [])}."
  [name pass &named every settle]
  (def ch (ev/chan 16))
  (var stopped false)
  (def fiber
    (ev/go (fn []
             (while (not stopped)
               (try (pass) ([e f] (tasks/log name " pass failed: " e)))
               (def got (try (ev/with-deadline (or every board-pass-seconds) (ev/take ch)) ([_] :beat)))
               (when (= got :stop) (break))
               (unless stopped (ev/sleep (or settle board-settle-seconds)))
               # Pokes that came meanwhile are this pass's.
               (while (pos? (ev/count ch))
                 (when (= :stop (ev/take ch)) (set stopped true)))))))
  @{:poke (fn [] (when (< (ev/count ch) 16) (ev/give ch :pass)))
    :stop (fn [] (set stopped true) (when (< (ev/count ch) 16) (ev/give ch :stop)))
    :fiber fiber})

# ------------------------------------------------------------ /threads

(def boards "Channel id -> the thunk answering its running board as /threads' text." @{})

(defn register-board
  "THUNK answers /threads for PLATFORM-ID's board from now on. THUNK."
  [platform-id thunk]
  (put boards platform-id thunk)
  thunk)

(defn unregister-board
  "PLATFORM-ID's board stops answering /threads -- when THUNK is still the
  one answering, so a stale stop never takes a newer board's place."
  [platform-id thunk]
  (when (= thunk (boards platform-id)) (put boards platform-id nil)))

(defn board-command
  "/threads: every open thread, by who moves next -- the board of the
  platform SESSION-ID's room is on, or, typed outside every room, each
  board under its platform's name."
  [args session-id]
  (def host (and session-id (get (room-host session-id) 0)))
  (def id (and host (host :id)))
  (cond
    # Refused, not answered: a word typed after it is no slip to ignore.
    (not (empty? (string/trim (or args ""))))
    (error "/threads takes no argument; /threads alone lists every open thread")
    id (if-let [thunk (boards id)] (thunk)
         (string "No board here: channels." id " names no place to keep one."))
    # Said as /sethome says it: what is missing, and how to set it up.
    (empty? boards) (if (empty? hosts)
                      "No channel is running, so there are no threads: /gateway setup sets one up."
                      (string "No channel here keeps a thread board: "
                              (string/join (map |(string "channels." $) (sort (keys hosts))) ", ")
                              " names no place to keep one."))
    (string/join (seq [platform :in (sort (keys boards))]
                   (string "**" (string/ascii-upper (string/slice platform 0 1)) (string/slice platform 1) "**\n"
                           ((boards platform))))
                 "\n\n")))
