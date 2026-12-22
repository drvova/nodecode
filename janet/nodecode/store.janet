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
# mid-write -- is cut off at open, so the log is always a sequence of whole
# facts.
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

(defn try-own
  "Take PATH's ownership lock: the lock, or nil when another process holds it."
  [path]
  (util/mkdirp (util/dirname path))
  (def lock (sys/try-lock (lock-path path)))
  (when lock
    (put held-locks path lock)
    (util/write-atomic (owner-path path) (string (json/encode {"pid" (os/getpid)}) "\n")))
  lock)

(defn release
  "Give up PATH's ownership lock."
  [path]
  (when-let [l (held-locks path)] (sys/unlock l) (put held-locks path nil)))

(defn owned-elsewhere? [path] (sys/lock-held? (lock-path path)))

(defn publish-endpoint
  "Say in PATH's .owner that this process serves it on PORT, and with FREES
  that it takes the signal that frees its event loop (client/free-loop)."
  [path port &named frees]
  (util/write-atomic (owner-path path)
                     (string (json/encode (merge {"pid" (os/getpid) "port" port} (if frees {"frees" true} {}))) "\n")))

(defn read-owner [path]
  # On Windows the file refuses an open for the moment publish-endpoint
  # replaces it: no owner to read yet, as before it was written.
  (def text (try (util/slurp-or (owner-path path)) ([_] nil)))
  (when text (try (json/decode text) ([_] nil))))

# -------------------------------------------------------------------- log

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
      (put (store :sessions) sid @{:id sid :seqs @[]}))
    (def s (get-in store [:sessions sid]))
    (array/push (s :seqs) (ev "seq"))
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

(defn- scan
  "Index every whole line of the file: [offsets-by-seq sessions last-seq good-bytes]."
  [path store]
  (def text (util/slurp-or path ""))
  (var pos 0)
  (var good 0)
  (def n (length text))
  (while (< pos n)
    (def nl (string/find "\n" text pos))
    (if (nil? nl)
      (set pos n) # torn tail
      (do
        (def line (string/slice text pos nl))
        (def [ok ev] (try [true (json/decode line)] ([_] [false nil])))
        (if (and ok (dictionary? ev) (number? (ev "seq")))
          (do
            (def q (ev "seq"))
            (put (store :offsets) q [pos (- nl pos)])
            (when-let [t (ev "type")]
              (unless (get-in store [:types t]) (put (store :types) t @[]))
              (array/push (get-in store [:types t]) q))
            (set (store :seq) (max (store :seq) q))
            (index-session! store ev)
            (set good (inc nl)))
          (set good (inc nl)))
        (set pos (inc nl)))))
  good)

(defn open
  "Open (creating) the log at PATH."
  [path]
  (util/mkdirp (util/dirname path))
  (def store @{:path path :seq 0 :offsets @{} :sessions @{} :types @{} :listeners @[] :decoded @{}})
  (def good (scan path store))
  (when (and (util/file? path) (< good (os/stat path :size)))
    # Cut a torn final line so the next append starts on a line boundary.
    (def keep (string/slice (slurp path) 0 good))
    (util/write-atomic path keep))
  (put store :out (file/open path :ab))
  (put store :in (file/open (if (util/file? path) path (do (spit path "") path)) :rb))
  store)

(defn close [store]
  (when (store :out) (file/close (store :out)) (put store :out nil))
  (when (store :in) (file/close (store :in)) (put store :in nil)))

# Decoded events, by log position: an event is immutable once written, and
# a turn reads its session several times, so each is decoded once.  The
# cache starts over when it holds more than this many events.
(def- cache-limit 50000)

(defn- read-at [store q]
  (def cache (store :decoded))
  (or (get cache q)
      (when-let [[off len] (get-in store [:offsets q])]
        (file/seek (store :in) :set off)
        (def e (json/decode (file/read (store :in) len)))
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
  the ids its payloads name)."
  [store session-id type payload &named turn-id command-id schema-version occurred-at event-id]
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
  (def out (store :out))
  (file/seek out :end)
  (def off (file/tell out))
  (file/write out line)
  (file/flush out)
  (set (store :seq) q)
  (put (store :offsets) q [off (dec (length line))])
  (unless (get-in store [:types type]) (put (store :types) type @[]))
  (array/push (get-in store [:types type]) q)
  (index-session! store ev)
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

(defn events-of-type
  "Every event of TYPES (a type or a list of them), in any session, past
  AFTER (a log position), in log order: the cross-session read upstream's
  event table answers by kind."
  [store types &opt after]
  (default after 0)
  (def ts (if (indexed? types) types [types]))
  (def qs (sort (seq [t :in ts q :in (get-in store [:types t] []) :when (> q after)] q)))
  (seq [q :in qs] (read-at store q)))

(defn session [store id] (get-in store [:sessions id]))

# --------------------------------------------------------- session state
# Upstream keeps a small key/value table per session beside the event log
# (session_state); here it is one JSON file beside the log, written whole
# on each change.  A cell's cursor, a counter, a pseudo session's rows.

(defn- state-path [store] (string (store :path) ".state.json"))

(defn- state-table [store]
  (or (store :state)
      (let [t (or (try (json/decode (util/slurp-or (state-path store) "{}")) ([_] nil)) @{})]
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
