# store.janet -- the durable event log and single-process ownership.
#
# SPDX-License-Identifier: MIT
#
# Every fact is one JSON line in <home>/history.jsonl: a prompt, an answer,
# a tool call, its result, a definition kept.  The transcript every client
# shows and the model's context are both read from it.  A line's `seq` is
# its log position: dense, increasing, the cursor a resume names.
#
# The upstream store is SQLite; this one is an append-only file with an
# in-memory offset index, which is all the access paths need (append, read
# one session from a position, list sessions).  A torn final line -- a crash
# mid-write -- is left out as the log opens and cut off by the next append,
# and an append that fails (a full disk) takes back what reached the file, so
# the log is always a sequence of whole facts.
#
# Ownership: <store>.lock carries an OS record lock held for the owner's
# lifetime, freed by the OS however the owner exits; <store>.owner
# advertises the owner's pid and gateway port so a contender attaches as a
# client instead of starting a second organism.

(import ./util)
(import ./json)
(import ./sys)

(defn lock-path [path] (string path ".lock"))
(defn owner-path [path] (string path ".owner"))

# -------------------------------------------------------------- ownership

(def- held-locks
  "Locks this process holds, by path. A lock closes its file when it is
  collected, so every held lock stays reachable from here."
  @{})

(def- booting
  "Stores this process owns and does not serve yet -> when it last said what
  it is at (note-boot)."
  @{})

(def boot-note-seconds "The least time between two counts a start says." 0.5)

(defn note-boot
  "Say in PATH's .owner that this process is still starting and WORDS, what
  it is at: a client waiting for it reads them (client/find-or-start), and
  waits on while they come.  WORDS a function is a count under way, asked
  for at most every `boot-note-seconds'.  Nothing once it serves, or when it
  is not PATH's owner."
  [path words]
  (when-let [last-said (booting path)]
    (def now (util/monotonic))
    (when (or (string? words) (>= (- now last-said) boot-note-seconds))
      (put booting path now)
      # Windows refuses the replace while a client reads the file: the next
      # word says it.
      (try (util/write-atomic (owner-path path)
                              (string (json/encode {"pid" (os/getpid) "at" (util/now-ms)
                                                    "starting" (if (string? words) words (words))}) "\n"))
        ([_] nil)))))

(defn try-own
  "Take PATH's ownership lock: the lock, or nil when another process holds it."
  [path]
  (util/mkdirp (util/dirname path))
  (def lock (sys/try-lock (lock-path path)))
  (when lock
    (put held-locks path lock)
    (put booting path 0)
    (util/write-atomic (owner-path path) (string (json/encode {"pid" (os/getpid)}) "\n")))
  lock)

(defn release
  "Give up PATH's ownership lock."
  [path]
  (put booting path nil)
  (when-let [l (held-locks path)] (sys/unlock l) (put held-locks path nil)))

(defn owned-elsewhere? [path] (sys/lock-held? (lock-path path)))

(defn publish-endpoint
  "Say in PATH's .owner that this process serves it on PORT, and with FREES
  that it takes the signal that frees its event loop (client/free-loop)."
  [path port &named frees]
  (put booting path nil)
  (util/write-atomic (owner-path path)
                     (string (json/encode (merge {"pid" (os/getpid) "port" port} (if frees {"frees" true} {}))) "\n")))

(defn read-owner [path]
  # On Windows the file refuses an open for the moment publish-endpoint
  # replaces it: no owner to read yet, as before it was written.
  (def text (try (util/slurp-or (owner-path path)) ([_] nil)))
  (when text (try (json/decode text) ([_] nil))))

# -------------------------------------------------------------------- log

(defn- index-type!
  "Fold EV's position into IN's :types, its positions by type."
  [in ev]
  (when-let [t (ev "type")]
    (unless (get-in in [:types t]) (put (in :types) t @[]))
    (array/push (get-in in [:types t]) (ev "seq"))))

(defn- index-session!
  "Fold EV into the session index: its session's positions and the facts the
  directory reads -- the created fact's fields, the newest name, the newest
  model selection (session.model_selected: the whole pin, absent fields
  clear). A session.deleted fact takes the sessions it names out of every
  read; their lines stay in the log, which is append-only."
  [store ev]
  (def sid (ev "session_id"))
  (def payload (or (ev "payload") {}))
  (when (and (= "session.deleted" (ev "type")) (indexed? (payload "sessions")))
    (each gone (payload "sessions") (put (store :sessions) gone nil)))
  (when sid
    (unless (get-in store [:sessions sid])
      (put (store :sessions) sid @{:id sid :seqs @[] :types @{}}))
    (def s (get-in store [:sessions sid]))
    (array/push (s :seqs) (ev "seq"))
    (index-type! s ev)
    # A name or a model picked is no activity: the session keeps its place
    # and its age in the list (a rename never moves it to the top).  Nor is
    # a head move (/tree, /undo, /redo) or the workspace capture it writes:
    # a session moved and moved back sits where it sat.
    (unless (index-of (ev "type") ["session.title" "session.titled" "session.model_selected"
                                   "session.head_moved" "session.workspace_captured"])
      (put s :updated-at (ev "occurred_at"))
      (put s :active-seq (ev "seq")))
    # A session a prompt was ever sent in: `nodecode -c' continues one.
    (when (= "turn.input_committed" (ev "type")) (put s :prompted true))
    (case (ev "type")
      "session.created" (merge-into s payload {:created-at (ev "occurred_at")})
      # session.title is upstream's name for the fact; before it this
      # port wrote session.titled, and old logs still read.
      "session.title" (do (put s "title" (let [t (payload "title")] (unless (= "" t) t)))
                        # A name a model wrote from a turn's prompt names that turn;
                        # one a head move took away keeps what it was, for a /redo.
                        (put s :title-turn (payload "turn_id"))
                        (put s :title-dropped (when (payload "dropped") [(payload "dropped") (payload "was")])))
      "session.titled" (put s "title" (let [t (payload "title")] (unless (= "" t) t)))
      "session.model_selected" (each k ["provider" "model" "effort"] (put s k (payload k)))
      # A session's folder from here on (move-sessions).
      "session.moved" (when (string? (payload "cwd")) (put s "cwd" (payload "cwd")))
      nil)))

(defn- record-in
  "The fact the log's LINE holds and where in LINE it starts, or nil.  Before
  an append took back what a full disk cut short, the next fact went on
  behind the torn one on its line: that fact is whole, and is found."
  [line]
  (var out nil)
  (var at 0)
  (while (and at (nil? out))
    (def [ok ev] (json/decode-safe (if (zero? at) line (string/slice line at))))
    (if (and ok (dictionary? ev) (nat? (ev "seq")) (string? (ev "type"))
             (all |(or (nil? (ev $)) (string? (ev $))) ["session_id" "turn_id" "occurred_at"])
             (or (nil? (ev "payload")) (dictionary? (ev "payload"))))
      (set out [ev at])
      (set at (string/find `{"` line (inc at)))))
  out)

(def- payload-indexed
  "The facts whose payload the index reads (index-session!)."
  ["session.created" "session.deleted" "session.title" "session.titled" "session.model_selected" "session.moved"])

(def- envelope
  "The grammar of a whole line, one JSON object: the members the index reads
  captured, its payload checked and passed over.  An open decodes no more of
  a long log than that."
  (peg/compile
    ~{:ws (any (set " \t\r\n"))
      :hex (range "09" "af" "AF")
      :string (* "\"" (any (+ (some (if-not (set "\"\\") 1)) (* "\\" (+ (set "\"\\/bfnrt") (* "u" (4 :hex)))))) "\"")
      :plain (* "\"" (<- (any (if-not (set "\"\\") 1))) "\"")
      :number (* (? "-") (some :d) (? (* "." (some :d))) (? (* (set "eE") (? (set "+-")) (some :d))))
      :object (* "{" :ws (? (* :member (any (* "," :member)))) "}")
      :array (* "[" :ws (? (* :value (any (* "," :value)))) "]")
      :value (* :ws (+ :object :array :string :number "true" "false" "null") :ws)
      :member (* :ws :string :ws ":" :value)
      :top (* :ws (+ (* (<- "\"seq\"") ":" (<- (some :d)))
                     (* (<- (+ "\"type\"" "\"session_id\"" "\"turn_id\"" "\"occurred_at\"")) ":" (+ :plain (* "null" (constant nil))))
                     (* "\"payload\":" (+ :object "null"))
                     (if-not (* "\"" (+ "seq" "type" "session_id" "turn_id" "occurred_at" "payload") "\"") :member))
              :ws)
      :main (* "{" :top (any (* "," :top)) "}" -1)}))

(defn- line-record
  "What the index reads of the log's LINE and where in LINE it starts, or
  nil: a whole line by its `envelope', any other, or one whose payload the
  index reads, decoded (record-in)."
  [line]
  (def read (try (peg/match envelope line) ([_] nil)))
  (def ev @{})
  (each [k v] (partition 2 (or read [])) (put ev (string/slice k 1 -2) v))
  (put ev "seq" (when-let [q (ev "seq")] (scan-number q)))
  (if (and (nat? (ev "seq")) (ev "type") (not (index-of (ev "type") payload-indexed)))
    [ev 0]
    (record-in line)))

(defn- index-event!
  "Fold EV into the indexes by type and by session."
  [store ev]
  (index-type! store ev)
  (index-session! store ev))

(defn- scan
  "Index every whole line of the file into STORE. => the bytes they take."
  [path store]
  (def text (util/slurp-or path ""))
  (var pos 0)
  (var good 0)
  (def n (length text))
  (while (< pos n)
    (note-boot path |(string "reading the session log, " (util/size-text pos) " of " (util/size-text n)))
    (def nl (string/find "\n" text pos))
    (if (nil? nl)
      (set pos n) # torn tail
      (do
        (def line (string/slice text pos nl))
        (when-let [[ev at] (line-record line)]
          (def q (ev "seq"))
          (put (store :offsets) q [(+ pos at) (- nl pos at)])
          (index-event! store ev)
          (set (store :seq) (max (store :seq) q)))
        (set good (inc nl))
        (set pos (inc nl)))))
  good)

(defn- log-failed
  "Raise that the log at PATH could not be DID (opened, written), and WHY."
  [did path why]
  (error (string "the session log could not be " did ": " path " (" why ")")))

(defn open
  "Open (creating) the log at PATH."
  [path]
  (util/mkdirp (util/dirname path))
  # :size is where the next fact goes; :torn, set while the file may hold
  # more than that, sends the next append through sys/write-at, which cuts it.
  # :owed are the facts told and not yet written (append's REGARDLESS).
  (def store @{:path path :seq 0 :offsets @{} :sessions @{} :types @{} :listeners @[] :decoded @{} :owed @[]})
  (try
    (do (put store :out (file/open path :abn))
      (put store :in (file/open path :rbn)))
    ([e] (log-failed "opened" path (last (string/split ": " (string e))))))
  (put store :size (scan path store))
  (put store :torn (< (store :size) (os/stat path :size)))
  store)

(defn- write-out
  "Append TEXT to STORE's file, whole or not at all. => where it starts."
  [store text]
  (def path (store :path))
  (unless (store :in) (log-failed "written" path "it is closed"))
  (def out (store :out))
  (unless (and (not (store :torn))
               (try
                 (do
                   (file/seek out :end)
                   (put store :size (file/tell out))
                   (file/write out text)
                   (file/flush out)
                   true)
                 ([_] false)))
    # What reached the file is cut off and TEXT written once more, by a call
    # that says why it cannot.  The handles are made anew: one may still hold
    # bytes of the write that failed, the other may have read them.
    (put store :torn true)
    (when out (try (file/close out) ([_] nil)))
    (put store :out nil)
    (def why (try (do (sys/write-at path (store :size) text) nil) ([why] why)))
    (when-let [in (file/open path :rb)]
      (file/close (store :in))
      (put store :in in))
    (when why (log-failed "written" path why))
    (put store :out (file/open path :ab))
    (put store :torn (nil? (store :out))))
  (def at (store :size))
  (put store :size (+ at (length text)))
  at)

(defn- write-facts
  "Write FACTS, [seq line] each, after the ones STORE still owes its file."
  [store facts]
  (def owed (store :owed))
  (def all (if (empty? owed) facts [;owed ;facts]))
  (var at (write-out store (string/join (map |($ 1) all))))
  (each [q line] all
    (put (store :offsets) q [at (dec (length line))])
    (+= at (length line)))
  (array/clear owed))

(defn close [store]
  (when (store :in)
    (unless (empty? (store :owed))
      (try (write-facts store []) ([e] (eprint e))))
    (when (store :out) (file/close (store :out)) (put store :out nil))
    (file/close (store :in))
    (put store :in nil)))

# Decoded events, by log position: an event is immutable once written, and
# a turn reads its session several times, so each is decoded once.  The
# cache starts over when it holds more than this many events.
(def- cache-limit 50000)

(defn- read-at [store q]
  (def cache (store :decoded))
  (or (get cache q)
      (when-let [line (if-let [[off len] (get-in store [:offsets q])]
                        (do (file/seek (store :in) :set off) (file/read (store :in) len))
                        (some |(when (= q ($ 0)) ($ 1)) (store :owed)))]
        (def e (json/decode line))
        (when (>= (length cache) cache-limit) (table/clear cache))
        (put cache q e)
        e)))

(defn listen
  "Call F with every event appended from now on. Returns an unlisten thunk."
  [store f]
  (array/push (store :listeners) f)
  (fn [] (put store :listeners (filter |(not= $ f) (store :listeners)))))

(defn append
  "Append one fact. Returns the event as written (a table). SCHEMA-VERSION,
  when given, rides the envelope (turn.started is 2 since the turn tree).
  OCCURRED-AT, when given, is when the fact happened (UTC ISO-8601): a
  recorder folding in what happened elsewhere, earlier, keeps that clock.
  EVENT-ID, when given, is the fact's id (a session file brought back keeps
  the ids its payloads name).  One the file cannot take raises and is no
  fact, the file left as it was; REGARDLESS (a turn's end, what it was paid
  for) it is told and read all the same, and written ahead of the next fact
  the file takes."
  [store session-id type payload &named turn-id command-id schema-version occurred-at event-id regardless]
  (def q (inc (store :seq)))
  (def ev @{"seq" q
            "session_id" session-id
            "turn_id" turn-id
            "command_id" command-id
            "type" type
            "payload" (or payload @{})
            "event_id" (or event-id (util/random-id "e-" 10))
            "occurred_at" (or occurred-at (util/iso-time))})
  (when schema-version (put ev "schema_version" schema-version))
  (def line (string (json/encode ev) "\n"))
  (try (write-facts store [[q line]])
    ([e f] (if regardless (array/push (store :owed) [q line]) (propagate e f))))
  (set (store :seq) q)
  (index-event! store ev)
  (each f (store :listeners)
    (try (f ev) ([e] (eprint "store listener: " e))))
  ev)

(defn event [store q] (read-at store q))

(defn session-events
  "SESSION-ID's events past AFTER (a log position), in log order."
  [store session-id &opt after]
  (default after 0)
  (def s (get-in store [:sessions session-id]))
  (if (nil? s) @[]
    (seq [q :in (s :seqs) :when (> q after)] (read-at store q))))

(defn session-spend
  "What SESSION-ID spent, every provider round its own log holds: those on
  turns an undo or a /tree move left off its chain too (billed all the
  same), and none of a fork's parent's.  The rounds' numbers summed under
  their names with _ for - (input_tokens, cost_usd, ...), and cost_known
  true when any round's cost is known."
  [store session-id]
  (def spent @{})
  (each e (session-events store session-id)
    (when (= "turn.usage" (e "type"))
      (eachp [k v] (or (e "payload") {})
        (when (number? v)
          (def k (string/replace-all "-" "_" k))
          (put spent k (+ v (get spent k 0)))))
      (when (= true (get-in e ["payload" "cost_known"])) (put spent "cost_known" true))))
  spent)

(defn prompt-input?
  "Whether EV is a prompt given: a turn.input_committed that opened a turn,
  not one attached to a running turn or held over the limit."
  [ev]
  (and (= "turn.input_committed" (ev "type"))
       (not (index-of (get-in ev ["payload" "disposition"]) ["attached" "limit"]))))

(defn first-prompt-line
  "The first line that says something of EVENTS' first prompt an operator
  gave (a scheduled wake is none), or nil: what names an untitled session."
  [events]
  (when-let [ev (find |(and (prompt-input? $) (not= "wake" (get-in $ ["payload" "kind"]))) events)]
    (find |(not (util/blank? $)) (util/lines (or (get-in ev ["payload" "message"]) "")))))

(def title-kind "The fact a session's name is (upstream's session.title)." "session.title")

(def terminal-kinds
  "The facts a turn ends on: one of these closes it, and nothing follows it
  for that turn."
  ["turn.completed" "turn.failed" "turn.cancelled"])

(defn- of-type [in types after]
  (sort (seq [t :in (if (indexed? types) types [types]) q :in (get-in in [:types t] []) :when (> q after)] q)))

(defn session-events-of-type
  "SESSION-ID's events of TYPES (a type or a list of them), in log order: no
  other event of it is read, its tools' output above all."
  [store session-id types]
  (seq [q :in (of-type (get-in store [:sessions session-id] {}) types 0)] (read-at store q)))

(defn session-newest-of-type
  "SESSION-ID's newest event of TYPES (a type or a list of them), or nil."
  [store session-id types]
  (def at (max 0 ;(map |(or (last (get-in store [:sessions session-id :types $] [])) 0) (if (indexed? types) types [types]))))
  (when (pos? at) (read-at store at)))

(defn events-of-type
  "Every event of TYPES (a type or a list of them), in any session, past
  AFTER (a log position), in log order: the cross-session read upstream's
  event table answers by kind."
  [store types &opt after]
  (default after 0)
  (seq [q :in (of-type store types after)] (read-at store q)))

(defn fold-events
  "Call F with every event of TYPES (a list of them), in any session, past
  AFTER, in log order, one at a time; one that does not read is passed over.
  WHAT is what F makes of them, said while this organism starts (note-boot)."
  [store types after what f]
  (def seqs (of-type store types after))
  (eachp [i q] seqs
    (note-boot (store :path) |(string what ", " (util/grouped i) " of " (util/grouped (length seqs))))
    (when-let [ev (try (read-at store q) ([_] nil))] (f ev))))

(defn session [store id] (get-in store [:sessions id]))

# --------------------------------------------------------- session state
# Upstream keeps a small key/value table per session beside the event log
# (session_state); here it is one JSON file beside the log, written whole
# on each change.  A cell's cursor, a counter, a pseudo session's rows.

(defn- state-path [store] (string (store :path) ".state.json"))

(defn- state-table [store]
  (or (store :state)
      (let [read (try (json/decode (util/slurp-or (state-path store) "{}")) ([_] nil))
            # What is no session's table was not written here.
            t (if (dictionary? read) (tabseq [[sid kept] :pairs read :when (dictionary? kept)] sid kept) @{})]
        (put store :state t)
        t)))

(defn state-get
  "The session state SESSION-ID keeps under KEY, or nil."
  [store session-id key]
  (get-in (state-table store) [session-id key]))

(defn state-put
  "Keep VALUE (nil removes) under KEY in SESSION-ID's state. Returns VALUE."
  [store session-id key value]
  (def t (state-table store))
  (unless (t session-id) (put t session-id @{}))
  (put-in t [session-id key] value)
  (util/write-atomic (state-path store) (json/encode t))
  value)

(defn sessions
  "Every session's metadata, newest first."
  [store]
  (sort-by |(- (or ($ :active-seq) (last ($ :seqs)) 0)) (values (store :sessions))))

(defn cursor [store] (store :seq))

(defn session-cursor [store id]
  (if-let [s (session store id)] (or (last (s :seqs)) 0) 0))

(defn accumulated-frame
  "EV as the protocol's AccumulatedFrame."
  [ev]
  @{"seq" (ev "seq")
    "session_id" (ev "session_id")
    "turn_id" (ev "turn_id")
    "event" @{"type" (ev "type")
              "payload" (ev "payload")
              "metadata" @{"event_id" (ev "event_id")
                           "log_position" (ev "seq")
                           "turn_id" (ev "turn_id")
                           "command_id" (ev "command_id")
                           "occurred_at" (ev "occurred_at")}}})
