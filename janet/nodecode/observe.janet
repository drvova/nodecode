# observe.janet -- where one session's time and money went (its timeline),
# the bytes one model call sent (its request), and what the agent did over
# a range (the activity read).
#
# SPDX-License-Identifier: MIT
#
# Upstream: gateway/observe.lisp's timeline, request and activity reads, and
# store/bodies.lisp's request log.  Projections, never sources: every number
# is a fact the turn loop recorded, so each rebuilds from the log alone, and a
# number no fact carries is absent from the answer.
#
#   timeline   GET /api/gateway/sessions/ID/timeline: the session's turns,
#              each model call and step on the turn's clock with the flags
#              worth a look.  Folded from the session's facts on each read,
#              as upstream folds its rows.
#   request    GET /api/gateway/sessions/ID/request?turn=T&round=N: the
#              exact body that call sent, beside X-Shared-Bytes,
#              X-Diverged-In and X-Previous.  Upstream keeps the bodies in a
#              SQLite table; here they live in <store>.bodies, an
#              append-only file of records (a JSON head line, then the
#              delta's bytes), each body a delta against the body kept
#              before it (the session's last, else the store's newest), its
#              chain restarting from a body kept whole past
#              request-chain-bytes.  Past request_bodies.keep_mb the oldest
#              chains go, and the file is written again without them.  Only
#              the rows' heads stay in memory, and the one body kept last.
#   activity   GET /api/gateway/activity?range=: each step sorted into the
#              families its card is titled by (activity.janet), what each
#              family cost, the hours the turns ran, the provider's retries
#              and switches, the failed turns and the newest calls.
#              Upstream reads its SQL tables per request; Janet has no
#              SQLite, so the same sums live in memory per UTC quarter hour,
#              kept on disk as a journal beside the log (<store>.activity.jsonl)
#              exactly as usage.janet keeps its rollup: a line per change,
#              each carrying the log position it came from, replayed at
#              boot, the log past it folded again, derived again from the log
#              when missing or another store's, compacted when it grows.
#              What is kept is bounded: sums per quarter hour, the six
#              slowest steps of each day, the six newest failed turns, the
#              thirty newest calls.

(import ./util)
(import ./json)
(import ./store)
(import ./config)
(import ./activity)
(import ./usage)
(import ./delta)

# ------------------------------------------------------------- the timeline

(def timeline-kinds
  "The facts a session's timeline is folded from."
  ["turn.started" "turn.completed" "turn.failed" "turn.cancelled" "turn.usage" "turn.provider_request"
   "turn.tool_call_started" "turn.tool_result" "turn.provider_retry" "turn.provider_fallback"
   "session.context.evicted" "context.evicted" "turn.context_evicted"])

(defn- at-ms [ev] (usage/iso-epoch-ms (ev "occurred_at")))
(defn- num [x] (when (number? x) x))
(defn prompt-line "TEXT on one line, at most LIMIT characters." [text &opt limit] (util/one-line text :cap (or limit 200) :ellipsis ""))

(defn- turn-origin [started completed]
  (cond (= "wake" (get-in started ["payload" "kind"])) "wake"
        (= "reflection" (get-in completed ["payload" "recorder"])) "reflection"))

(defn fold-timeline
  "EVENTS, a session's facts oldest first, as its turns, oldest first."
  [events]
  (def turns @[])
  (def by-id @{})
  (each ev events
    (def kind (ev "type"))
    (when (index-of kind timeline-kinds)
      (def at (at-ms ev))
      (def p (or (ev "payload") {}))
      (when (= kind "turn.started")
        (def t @{:id (ev "turn_id") :prompt (p "input") :started-at (ev "occurred_at") :started at
                 :status "running" :calls @[] :steps @[] :retries @[] :fallbacks @[] :tool-calls @{}
                 :voided-usd 0 :origin (when (= "wake" (p "kind")) "wake")})
        (put by-id (ev "turn_id") t)
        (array/push turns t))
      (when-let [t (or (by-id (ev "turn_id")) (last turns))]
        (case kind
          "turn.completed"
          (do (put t :ended at) (put t :status "completed")
            (unless (t :origin) (when (= "reflection" (p "recorder")) (put t :origin "reflection")))
            (when-let [e (and at (num (p "elapsed-ms")))] (put t :started (- at e))))
          "turn.failed" (do (put t :ended at) (put t :status "failed") (put t :detail (or (p "detail") (p "error"))))
          "turn.cancelled" (do (put t :ended at) (put t :status "cancelled"))
          "turn.provider_request" (put t :pending [at p])
          "turn.usage"
          (if (= true (p "voided"))
            (when (= true (p "cost_known")) (put t :voided-usd (+ (t :voided-usd) (or (num (p "cost_usd")) 0))))
            (let [[rat req] (or (t :pending) [nil nil])]
              (put t :pending nil)
              (array/push (t :calls) {:usage p :request req :end (or rat at)})))
          "turn.tool_call_started" (put (t :tool-calls) (p "call-id") p)
          "turn.tool_result" (array/push (t :steps) [at p])
          "turn.provider_retry" (array/push (t :retries) [at p])
          "turn.provider_fallback" (array/push (t :fallbacks) [at p])
          (put t :evicted true)))))
  turns)

(defn- median-integer [values]
  (when (not (empty? values)) (get (sort (array ;values)) (math/floor (/ (length values) 2)))))

(defn- call-flags [used sent usual first]
  (def wait (when sent (num (sent "ttft-ms"))))
  (def cached (or (num (used "cached-input-tokens")) 0))
  (def fresh (+ (or (num (used "input-tokens")) 0) (or (num (used "cache-write-tokens")) 0)))
  (def out @[])
  (when (and wait usual (>= wait (max 10000 (* 3 usual)))) (array/push out "slow_start"))
  (when (and (not first) (>= fresh 8192) (< cached (* 0.5 (+ cached fresh)))) (array/push out "cache_miss"))
  out)

(defn- put-opt [o k v] (unless (nil? v) (put o k v)) o)

(defn- call-json [call turn-start usual first]
  (def used (call :usage))
  (def sent (call :request))
  (def wait (when sent (num (sent "ttft-ms"))))
  (def stream (when sent (num (sent "stream-duration-ms"))))
  (def end (call :end))
  (def start (when end (- end (or wait 0) (or stream 0))))
  (def diverged (when sent (sent "prefix-diverged-in")))
  (def bracket (when (string? diverged) (string/find "[" diverged)))
  (def o @{"model" (used "model") "provider" (used "provider")
           "flags" (call-flags used sent usual first)})
  (put-opt o "at_ms" (when (and start turn-start) (max 0 (- start turn-start))))
  (put-opt o "wait_ms" wait)
  (put-opt o "stream_ms" stream)
  (put-opt o "effort" (used "reasoning-effort"))
  (each [k f] [["input" "input-tokens"] ["cached" "cached-input-tokens"] ["cache_write" "cache-write-tokens"]
               ["output" "output-tokens"] ["reasoning" "reasoning-tokens"]]
    (put-opt o k (num (used f))))
  (put-opt o "cost_usd" (when (= true (used "cost_known")) (num (used "cost_usd"))))
  (when sent
    (put-opt o "context" (num (sent "estimated-context-tokens")))
    (put-opt o "messages" (num (sent "provider-message-count")))
    (put-opt o "diverged_in" diverged)
    (put-opt o "diverged_at" (when bracket (scan-number (string/slice diverged (inc bracket) (or (string/find "]" diverged) -1)))))
    (put-opt o "attempts" (num (sent "transport-attempts")))
    (put-opt o "round" (num (sent "provider-round"))))
  (put-opt o "finish" (used "finish-reason"))
  (when (= true (used "estimated")) (put o "estimated" true))
  o)

(defn- step-json [[at result] t turn-start]
  (def ms (num (result "duration-ms")))
  (def call (get (t :tool-calls) (result "call-id")))
  (def o @{"tool" (result "tool-name") "call_id" (result "call-id")})
  (put-opt o "at_ms" (when (and at ms turn-start) (max 0 (- at ms turn-start))))
  (put-opt o "ms" ms)
  (when call
    (when-let [a (try (activity/tool-arguments-activity (call "tool-name") (or (call "input") (call "arguments"))) ([_] nil))]
      (put o "title" (activity/title a))))
  o)

(defn- sum-known [values]
  (def ns (filter number? values))
  (unless (empty? ns) (sum ns)))

(defn session-timeline-json
  "SESSION-ID's turns as where their time and money went, with the totals."
  [st session-id]
  (def now (util/now-ms))
  (def turns (filter |(not= "reflection" ($ :origin)) (fold-timeline (store/session-events st session-id))))
  (def calls (mapcat |($ :calls) turns))
  (def usual (median-integer (seq [c :in calls :let [w (when (c :request) (num ((c :request) "ttft-ms")))] :when w] w)))
  (var asked 0)
  (def turn-objects
    (seq [[i t] :pairs turns
          :let [n (inc i)
                number (unless (t :origin) (++ asked) asked)
                start (t :started)
                call-objects (map |(call-json $ start usual (= $ (first calls))) (t :calls))
                step-objects (map |(step-json $ t start) (t :steps))
                costs (map |($ "cost_usd") call-objects)
                flags (distinct [;(mapcat |($ "flags") call-objects)
                                 ;(if (empty? (t :retries)) [] ["retried"])
                                 ;(if (empty? (t :fallbacks)) [] ["switched_model"])
                                 ;(if (t :evicted) ["memory_trimmed"] [])
                                 ;(if (= "failed" (t :status)) ["failed"] [])])]]
      (def o @{"turn_id" (t :id) "n" n "prompt" (prompt-line (t :prompt)) "status" (t :status)
               "calls" call-objects "steps" step-objects
               "retries" (seq [[at r] :in (t :retries)]
                           (put-opt (put-opt @{"detail" (r "detail") "delay_s" (r "delay-seconds")}
                                             "at_ms" (when (and at start) (max 0 (- at start))))
                                    "status" (r "status")))
               "fallbacks" (seq [[at f] :in (t :fallbacks)]
                             (put-opt @{"from" (string (or (f "from-provider") "") "/" (or (f "from-model") ""))
                                        "to" (string (or (f "to-provider") (f "provider") "") "/" (or (f "to-model") (f "model") ""))
                                        "reason" (f "reason")}
                                      "at_ms" (when (and at start) (max 0 (- at start)))))
               "flags" flags})
      (put-opt o "number" number)
      (put-opt o "origin" (t :origin))
      (put-opt o "detail" (t :detail))
      (put-opt o "started_at" (t :started-at))
      (put-opt o "ms" (when start (- (or (t :ended) now) start)))
      (put-opt o "cost_usd" (sum-known [(when (pos? (t :voided-usd)) (t :voided-usd)) ;costs]))
      (unless (empty? (t :calls)) (put o "cost_complete" (all number? costs)))
      o))
  (defn across [k] (mapcat |($ k) turn-objects))
  (defn total [k &opt objects] (sum-known (map |($ k) (or objects (across "calls")))))
  (def totals @{"turns" (count |(nil? ($ :origin)) turns)
                "cost_complete" (all |(get $ "cost_complete" true) turn-objects)
                "calls" (length calls)
                "steps" (sum (map |(length ($ "steps")) turn-objects))})
  (put-opt totals "ms" (total "ms" turn-objects))
  (put-opt totals "cost_usd" (total "cost_usd" turn-objects))
  (each k ["input" "cached" "cache_write" "output" "reasoning" "wait_ms" "stream_ms"] (put-opt totals k (total k)))
  (put-opt totals "step_ms" (total "ms" (across "steps")))
  (put-opt totals "usual_wait_ms" usual)
  (put-opt totals "peak_prompt"
           (unless (empty? calls)
             (max ;(map |(let [u ($ :usage)] (+ (or (num (u "input-tokens")) 0) (or (num (u "cached-input-tokens")) 0)
                                                (or (num (u "cache-write-tokens")) 0))) calls))))
  @{"session_id" session-id "turns" turn-objects "totals" totals})

# ---------------------------------------------------- the request bodies

(def request-chain-bytes
  "The most a rebuild may copy: a chain whose next body would take it past
  this starts over from a body kept whole."
  (* 1024 1024 1024))

(defn- path-state [] @{:at 0 :depth 0 :key nil :index nil :in-string false :escaped false :string-start 0 :pending nil})

(defn- scan-json!
  "Run STATE, a JSON scan of BODY at (STATE :at), on through byte TO."
  [state body to]
  (var depth (state :depth)) (var key (state :key)) (var index (state :index))
  (var in-string (state :in-string)) (var escaped (state :escaped))
  (var string-start (state :string-start)) (var pending (state :pending))
  (for i (state :at) to
    (def c (body i))
    (if in-string
      (cond escaped (set escaped false)
            (= c 92) (set escaped true)
            (= c 34) (do (set in-string false)
                       (when (= depth 1) (set pending (string/slice body (inc string-start) i)))))
      (case c
        34 (do (set in-string true) (set string-start i))
        58 (when (and (= depth 1) pending) (set key pending) (set pending nil) (set index nil))
        44 (cond (and (= depth 2) index) (++ index) (= depth 1) (set pending nil))
        123 (++ depth)
        91 (do (++ depth) (when (= depth 2) (set index 0)))
        125 (do (-- depth) (when (= depth 1) (set index nil)))
        93 (do (-- depth) (when (= depth 1) (set index nil))))))
  (put state :at (max (state :at) to))
  (put state :depth depth) (put state :key key) (put state :index index)
  (put state :in-string in-string) (put state :escaped escaped)
  (put state :string-start string-start) (put state :pending pending)
  state)

(defn- path-of [state]
  (def key (state :key))
  (def index (state :index))
  (cond (nil? key) "" index (string key "[" index "]") key))

(defn json-path-at
  "Where byte OFFSET of the JSON object BODY falls: a top-level key
  (\"tools\"), an element of a top-level array (\"input[3]\"), or \"\"
  before the first key. A scan, not a parse."
  [body offset]
  (path-of (scan-json! (path-state) body (min (inc offset) (length body)))))

# The scan a session's last diagnosis stopped at: session -> [body state].
# A round's body shares its prefix with the one before, which was the last
# round's current body, so the next scan goes on from where that one
# stopped instead of walking the whole history again -- a body of a
# megabyte would otherwise be walked byte by byte, in the interpreter, every
# round.
(def- path-scans @{})

(defn request-prefix-diagnosis
  "How much of CURRENT the PREVIOUS body already sent: [shared path], or
  [nil nil] with no previous body.  SESSION-ID, when given, lets the scan go
  on from that session's last."
  [previous current &opt session-id]
  (if (and previous current)
    (let [shared (delta/common-prefix previous current)
          to (min (inc shared) (length current))
          [body state] (or (when session-id (path-scans session-id)) [nil nil])
          state (if (and state (<= (state :at) to) (or (= body previous) (= body current))
                         # what was scanned is within what both share
                         (<= (state :at) shared))
                  state
                  (path-state))]
      (scan-json! state current to)
      (when session-id
        # One body a session, and only the sessions lately asked.
        (when (and (nil? (path-scans session-id)) (>= (length path-scans) 32)) (table/clear path-scans))
        (put path-scans session-id [current state]))
      [shared (path-of state)])
    [nil nil]))

(def bodies
  "The kept bodies: :path the file, :rows id -> row head (with :at, the
  offset of its delta), :next the next id, :last [id octets] the body kept or
  rebuilt last, :total the bytes stored, :newest session -> its newest row's
  id, :recent id -> octets of the bodies kept or rebuilt lately (at most
  `recent-bodies` of them, `recent-bytes` in all): a session's next body is
  kept against its last, and with sessions running side by side a rebuild
  of that body along its chain, file read by file read, on every round
  would cost the turn loop more than the model call it records."
  @{:path nil :rows @{} :next 1 :last nil :total 0 :newest @{} :recent @{} :recent-order @[]})

(def- recent-bodies 16)
(def- recent-bytes (* 16 1024 1024))

(defn- remember-body [id octets]
  (def recent (bodies :recent))
  (unless (recent id)
    (array/push (bodies :recent-order) id))
  (put recent id octets)
  (def order (bodies :recent-order))
  (var held (sum (map length (values recent))))
  (while (and (> (length order) 1)
              (or (> (length order) recent-bodies) (> held recent-bytes)))
    (def gone (order 0))
    (array/remove order 0)
    (when-let [o (recent gone)] (-= held (length o)))
    (put recent gone nil)))

(defn- forget-recent []
  (put bodies :recent @{})
  (put bodies :recent-order @[]))

(defn- note-newest [row]
  (def newest (bodies :newest))
  (def sid (row :session))
  (when (> (row :id) (get newest sid 0)) (put newest sid (row :id))))

(defn bodies-cap
  "The bytes the kept bodies may take: request_bodies.keep_mb in megabytes,
  256 unless it says, 0 to keep none."
  []
  (def mb (config/get-in ["request_bodies" "keep_mb"]))
  (* 1024 1024 (if (and (number? mb) (>= mb 0)) mb 256)))

(defn- head-of [row]
  @{"id" (row :id) "session" (row :session) "turn" (row :turn) "round" (row :round) "sha256" (row :sha)
    "size" (row :size) "base" (row :base) "root" (row :root) "chain" (row :chain) "bytes" (row :bytes)})

(defn- read-records
  "The records of the bodies file TEXT: [[row delta-offset]...]; a torn
  tail ends the read."
  [text]
  (def out @[])
  (var at 0)
  (forever
    (def nl (string/find "\n" text at))
    (unless nl (break))
    (def h (try (json/decode (string/slice text at nl)) ([_] nil)))
    (unless (dictionary? h) (break))
    (def start (inc nl))
    (def len (h "bytes"))
    (unless (and (number? len) (<= (+ start len) (length text))) (break))
    (array/push out @{:id (h "id") :session (h "session") :turn (h "turn") :round (h "round") :sha (h "sha256")
                      :size (h "size") :base (h "base") :root (h "root") :chain (h "chain") :bytes len :at start})
    (set at (+ start len)))
  out)

(defn attach-bodies
  "Keep the request bodies of the store at STORE-PATH."
  [store-path]
  (def path (string store-path ".bodies"))
  (put bodies :path path) (put bodies :rows @{}) (put bodies :last nil) (put bodies :total 0) (put bodies :next 1)
  (put bodies :newest @{})
  (forget-recent)
  (def text (util/slurp-or path ""))
  (def records (read-records text))
  (def good (if (empty? records) 0 (let [r (last records)] (+ (r :at) (r :bytes)))))
  # A torn tail is cut back to the last whole record.
  (when (< good (length text)) (util/write-atomic path (string/slice text 0 good)))
  (each r records
    (put-in bodies [:rows (r :id)] r)
    (note-newest r)
    (put bodies :total (+ (bodies :total) (r :bytes)))
    (put bodies :next (max (bodies :next) (inc (r :id)))))
  bodies)

(defn- delta-of [row &opt f]
  (if f
    (do (file/seek f :set (row :at))
      (or (file/read f (row :bytes)) @""))
    (with [f (file/open (bodies :path) :rb)] (delta-of row f))))

(defn rebuild
  "Row ID's body, rebuilt along its chain and checked against its sha256:
  [octets base-octets], or nil for no such row."
  [id &opt need-base]
  (when-let [row (get-in bodies [:rows id])]
    (def recent (bodies :recent))
    (cond
      (and (bodies :last) (= id ((bodies :last) 0)) (not (and need-base (row :base))))
      [((bodies :last) 1) nil]
      (and (recent id) (not (and need-base (row :base))))
      [(recent id) nil]
      (let [chain @[]]
        # Back along the chain to its root, or to a body held already: the
        # rest is rebuilt from there, every delta read through one handle.
        (var r row)
        (var from nil)
        (while r
          (when (and (not= r row) (recent (r :id)))
            (set from (recent (r :id)))
            (break))
          (array/insert chain 0 r)
          (set r (when (r :base) (get-in bodies [:rows (r :base)]))))
        (var body (or from @""))
        (var base nil)
        (with [f (file/open (bodies :path) :rb)]
          (each c chain
            (set base body)
            (set body (delta/apply (delta-of c f) base))))
        (def octets (string body))
        (unless (= (row :sha) (util/sha256-hex octets))
          (error (string "request body " id " rebuilt to " (length octets) " bytes that are not " (row :sha))))
        (remember-body id octets)
        [octets (when (or from (> (length chain) 1)) (string base))]))))

(defn- max-of [xs] (when (not (empty? xs)) (max ;xs)))

(defn- rows-sorted [] (sort-by |($ :id) (values (bodies :rows))))

(defn- prune! [cap]
  (when (> (bodies :total) cap)
    # The chains whose newest row is oldest go first.
    (def newest @{})
    (each r (rows-sorted) (put newest (r :root) (r :id)))
    (def roots (sort-by newest (keys newest)))
    (def drop @{})
    (var total (bodies :total))
    (each root roots
      (when (<= total cap) (break))
      (put drop root true)
      (each r (values (bodies :rows)) (when (= root (r :root)) (-= total (r :bytes)))))
    # The file again, without them.
    (def kept (filter |(not (drop ($ :root))) (rows-sorted)))
    (def out @"")
    (def moved @[])
    (with [f (file/open (bodies :path) :rb)]
      (each r kept
        (def d (delta-of r f))
        (buffer/push out (json/encode (head-of r)) "\n")
        (array/push moved [r (length out)])
        (buffer/push out d)))
    (util/write-atomic (bodies :path) out)
    (put bodies :rows @{})
    (put bodies :newest @{})
    (each [r at] moved (put r :at at) (put-in bodies [:rows (r :id)] r) (note-newest r))
    (each id (array/slice (bodies :recent-order))
      (unless (get-in bodies [:rows id])
        (put (bodies :recent) id nil)
        (array/remove (bodies :recent-order) (index-of id (bodies :recent-order)))))
    (put bodies :total total)
    (when (and (bodies :last) (nil? (get-in bodies [:rows ((bodies :last) 0)]))) (put bodies :last nil))))

(defn keep-request-body
  "Keep OCTETS, the exact body round ROUND of TURN-ID in SESSION-ID sent, as
  a delta against the body kept before it; then drop the oldest chains past
  CAP. Returns the row's id."
  [session-id turn-id round octets cap &opt sha]
  (when (bodies :path)
    (def octets (if (string? octets) octets (string octets)))
    (def rows (bodies :rows))
    (def base-id (or (get-in bodies [:newest session-id])
                     (if (rows (dec (bodies :next))) (dec (bodies :next)) (max-of (keys rows)))))
    (def base-row (when base-id (rows base-id)))
    (def size (length octets))
    (def whole (or (nil? base-row) (> (+ (base-row :chain) size) request-chain-bytes)))
    (def base (if whole "" (or (get (try (rebuild base-id) ([_] nil)) 0) "")))
    (def whole (or whole (and (empty? base) base-row (pos? (base-row :size)))))
    (def packed (delta/encode base octets))
    (def id (bodies :next))
    (put bodies :next (inc id))
    (def row @{:id id :session session-id :turn turn-id :round round :sha (or sha (util/sha256-hex octets)) :size size
               :base (unless whole base-id) :root (if whole id (base-row :root))
               :chain (if whole size (+ (base-row :chain) size)) :bytes (length packed)})
    (def f (file/open (bodies :path) :ab))
    (file/seek f :end)
    (def head (string (json/encode (head-of row)) "\n"))
    (put row :at (+ (file/tell f) (length head)))
    (file/write f head packed)
    (file/close f)
    (put rows id row)
    (note-newest row)
    (put bodies :total (+ (bodies :total) (length packed)))
    (put bodies :last [id octets])
    (remember-body id octets)
    (prune! cap)
    id))

(defn kept-request-body
  "The body round ROUND of TURN-ID in SESSION-ID sent: [octets previous
  from], PREVIOUS the body it was kept against and FROM that body's
  [session turn round]; nil when it was not kept."
  [session-id turn-id round]
  (when-let [row (last (sort-by |($ :id) (filter |(and (= session-id ($ :session)) (= turn-id ($ :turn)) (= round ($ :round)))
                                                    (values (bodies :rows)))))]
    (def [octets previous] (rebuild (row :id) true))
    (def b (when (row :base) (get-in bodies [:rows (row :base)])))
    [octets previous (when b [(b :session) (b :turn) (b :round)])]))

(defn last-request-body
  "The body SESSION-ID's newest kept request sent, or nil."
  [session-id]
  (when-let [id (get-in bodies [:newest session-id])]
    (get (try (rebuild id) ([_] nil)) 0)))

(defn request-bodies-size
  "What the kept bodies take: [bytes count size]."
  []
  [(bodies :total) (length (bodies :rows)) (sum (map |($ :size) (values (bodies :rows))))])

(defn request-fact-fields
  "The fields a round's turn.provider_request carries about its body, and
  the body kept: ROUND the round's number, BODY its bytes, PREVIOUS the
  turn's previous round's body (nil at round zero, which reads the
  session's last kept body). Returns the fields."
  [session-id turn-id round body previous message-count]
  (def cap (bodies-cap))
  (def previous (or previous (when (and (pos? cap) (bodies :path)) (last-request-body session-id))))
  (def [shared diverged] (request-prefix-diagnosis previous body session-id))
  (def sha (util/sha256-hex body))
  (def out @{"provider-round" round "body-sha256" sha})
  (when message-count (put out "provider-message-count" message-count))
  (when shared (put out "prefix-shared-bytes" shared) (put out "prefix-diverged-in" diverged))
  # The body itself is kept off the turn's path, as upstream keeps it after
  # the fact: encoding a delta against a body of a megabyte costs
  # milliseconds the round's next step need not wait for.  One keep runs at
  # a time and in the order they were asked, so the ids and bases are the
  # ones a keep in place would give.
  (when (and (pos? cap) (bodies :path))
    (ev/go (fn [] (try (keep-request-body session-id turn-id round body cap sha)
                    ([e] (eprint "request body not kept: " e))))))
  out)

# ------------------------------------------------------- the activity read

(def activity-schema "The activity journal's shape; another one is derived again." 1)

(def act
  "The activity projection, per UTC quarter hour: :fams [b family] -> [calls
  items failed], :tools [b tool] -> [calls failed], :steps b -> [count failed
  ms], :slow day -> top six steps, :rounds b -> spend sums, :hours b -> turn
  starts, :retries [b status] -> [count detail], :fallbacks [b from to
  reason] -> count, :failed b -> count, :cancelled b -> count, :latest the
  six newest failed turns, :calls the thirty newest calls; and what is still
  open: :open-rounds turn -> round, :pending [turn call] -> step, :requests
  turn -> the request waiting for its usage, :targets turn -> its model."
  @{:path nil :out nil :store nil :through 0 :lines 0})

(defn- reset-act! []
  (each k [:fams :tools :steps :slow :rounds :hours :retries :fallbacks :failed :cancelled
           :open-rounds :pending :requests :targets :hour-of]
    (put act k @{}))
  (put act :latest @[]) (put act :calls @[]) (put act :through 0) (put act :lines 0))

(defn- bump [tbl k i n] (def v (or (get tbl k) (let [v @[0 0 0]] (put tbl k v) v))) (put v i (+ (v i) n)))

(defn- apply-act
  "One journal line into the tables."
  [l]
  (def b (l "b"))
  (case (l "t")
    "step"
    (let [failed (if (= 1 (l "failed")) 1 0)
          ms (l "ms")]
      (bump (act :steps) b 0 1) (bump (act :steps) b 1 failed)
      (when (number? ms) (bump (act :steps) b 2 ms))
      (if-let [fams (l "fam")]
        (each [f items] fams
          (def k (json/encode [b f]))
          (bump (act :fams) k 0 1) (bump (act :fams) k 1 items) (bump (act :fams) k 2 failed))
        (let [k (json/encode [b (l "tool")])]
          (bump (act :tools) k 0 1) (bump (act :tools) k 1 failed)))
      (when (number? ms)
        (def day (string/slice b 0 10))
        (def top (or (get-in act [:slow day]) (let [a @[]] (put-in act [:slow day] a) a)))
        (array/push top @{:ms ms :b b :session (l "s") :turn (l "turn") :tool (l "tool") :title (l "title")})
        (sort-by |(- ($ :ms)) top)
        (while (> (length top) 6) (array/pop top))))
    "round"
    (let [r (or (get-in act [:rounds b]) (let [r @{:spent nil :answered 0 :unpriced 0 :parts @{}}] (put-in act [:rounds b] r) r))
          price (l "price")
          calls (or (l "calls") [])]
      (defn charge [key cost share]
        (def p (or (get-in r [:parts key]) (let [p @[nil 0 0]] (put-in r [:parts key] p) p)))
        (when cost (put p 0 (+ (or (p 0) 0) cost)))
        (put p 1 (+ (p 1) share)) (put p 2 (inc (p 2))))
      (when (number? price) (put r :spent (+ (or (r :spent) 0) price)))
      (if (= true (l "voided"))
        (when (number? price) (charge "#voided" price 0))
        (do (put r :answered (inc (r :answered)))
          (unless (number? price) (put r :unpriced (inc (r :unpriced))))
          (if (empty? calls)
            (charge "#reply" price 1)
            (each keys calls
              (each key keys
                (def share (/ 1 (length calls) (length keys)))
                (charge key (when (number? price) (* price share)) share)))))))
    "hour" (put-in act [:hours b] (+ (get-in act [:hours b] 0) (l "n")))
    "retry" (let [k (json/encode [b (l "status")])
                  v (or (get-in act [:retries k]) (let [v @[0 nil]] (put-in act [:retries k] v) v))]
              (put v 0 (inc (v 0))) (put v 1 (l "detail")))
    "fallback" (let [k (json/encode [b (l "from") (l "to") (l "reason")])]
                 (put-in act [:fallbacks k] (inc (get-in act [:fallbacks k] 0))))
    "failed" (do (put-in act [:failed b] (inc (get-in act [:failed b] 0)))
               (array/push (act :latest) @{:b b :session (l "s") :turn (l "turn") :at (l "at") :detail (l "detail") :status (l "status")})
               (while (> (length (act :latest)) 6) (array/remove (act :latest) 0)))
    "cancelled" (put-in act [:cancelled b] (inc (get-in act [:cancelled b] 0)))
    "call" (do (array/push (act :calls) l)
             (while (> (length (act :calls)) 30) (array/remove (act :calls) 0)))
    nil)
  (when-let [p (l "pos")] (put act :through (max (act :through) p))))

(defn- journal-act! [l]
  (when-let [out (act :out)]
    (file/write out (json/encode l) "\n")
    (file/flush out)
    (++ (act :lines))))

(defn- note-session? [sid]
  (when-let [st (act :store) s (store/session st sid)] (= "experience" (s "source"))))

(defn- close-round [turn lines]
  (when-let [r (get-in act [:open-rounds turn])]
    (put-in act [:open-rounds turn] nil)
    (array/push lines @{"t" "round" "b" (r :b) "price" (r :price) "voided" (r :voided) "calls" (r :calls)})))

(defn fold-activity
  "Fold one fact EV into the activity projection, journaling each change."
  [ev]
  (def q (ev "seq"))
  (def kind (ev "type"))
  (def p (or (ev "payload") {}))
  (def turn (ev "turn_id"))
  (def sid (ev "session_id"))
  (def b (when (string? (ev "occurred_at")) (usage/bucket-of (ev "occurred_at"))))
  (def lines @[])
  (when b
    (case kind
      "turn.provider_request"
      (do (put-in act [:requests turn] p)
        (when turn (put-in act [:targets turn] [(p "provider") (p "model")])))
      "turn.usage"
      (let [voided (= true (p "voided"))
            price (when (= true (p "cost_known")) (num (p "cost_usd")))]
        (when turn
          (close-round turn lines)
          (unless voided (put-in act [:open-rounds turn] @{:b b :price price :voided false :calls @[]}))
          (when voided (array/push lines @{"t" "round" "b" b "price" price "voided" true "calls" @[]})))
        (unless voided
          (def req (get-in act [:requests turn]))
          (put-in act [:requests turn] nil)
          (def call @{"t" "call" "at" (ev "occurred_at") "session_id" sid "turn_id" turn
                      "model" (p "model") "provider" (p "provider")})
          (each [k f] [["input" "input-tokens"] ["cached" "cached-input-tokens"] ["cache_write" "cache-write-tokens"] ["output" "output-tokens"]]
            (put-opt call k (num (p f))))
          (put-opt call "cost_usd" price)
          (when req (put-opt call "wait_ms" (num (req "ttft-ms"))) (put-opt call "stream_ms" (num (req "stream-duration-ms"))))
          (array/push lines call)))
      "turn.tool_call_started"
      (let [name (p "tool-name")
            args (or (p "input") (p "arguments"))
            did (activity/step-families name args)]
        (when-let [r (get-in act [:open-rounds turn])]
          (array/push (r :calls) (if did (map |(string ($ 0)) did) [name])))
        (put-in act [:pending (json/encode [turn (p "call-id")])]
                @{"t" "step" "b" b "s" sid "turn" turn "tool" name
                  "fam" (when did (map |[(string ($ 0)) ($ 1)] did))
                  "title" (activity/step-title name args)}))
      "turn.tool_result"
      (let [k (json/encode [turn (p "call-id")])]
        (when-let [s (get-in act [:pending k])]
          (put-in act [:pending k] nil)
          (put s "ms" (num (p "duration-ms")))
          (put s "failed" (if (or (= true (p "failed")) (string/has-prefix? "ERROR:" (string (or (p "result") "")))) 1 0))
          (array/push lines s)))
      "turn.started"
      (unless (note-session? sid)
        (put-in act [:hour-of turn] b)
        (array/push lines @{"t" "hour" "b" b "n" 1}))
      "turn.provider_retry"
      (array/push lines @{"t" "retry" "b" b "status" (p "status") "detail" (prompt-line (p "detail") 160)})
      "turn.provider_fallback"
      (let [[fp fm] (or (get-in act [:targets turn]) [nil nil])
            to (or (p "to-model") (p "model"))]
        (array/push lines @{"t" "fallback" "b" b "from" (or (p "from-model") fm) "to" to "reason" (p "reason")})
        (when turn (put-in act [:targets turn] [(or (p "to-provider") (p "provider")) to])))
      nil)
    (when (and turn (index-of kind store/terminal-kinds))
      (close-round turn lines)
      # A call whose result never came still counts, with no time.
      (eachp [k s] (act :pending)
        (when (= turn (s "turn")) (put s "failed" 0) (array/push lines s) (put-in act [:pending k] nil)))
      (when (and (= kind "turn.completed") (= "reflection" (p "recorder")))
        (when-let [hb (get-in act [:hour-of turn])] (array/push lines @{"t" "hour" "b" hb "n" -1})))
      (unless (note-session? sid)
        (case kind
          "turn.failed" (array/push lines @{"t" "failed" "b" b "s" sid "turn" turn "at" (ev "occurred_at")
                                            "detail" (prompt-line (or (p "detail") (p "error")) 200) "status" (p "status")})
          "turn.cancelled" (array/push lines @{"t" "cancelled" "b" b})
          nil))
      (put-in act [:hour-of turn] nil)
      (put-in act [:targets turn] nil)
      (put-in act [:requests turn] nil)))
  (each l lines
    (put l "pos" q)
    (apply-act l)
    (journal-act! l))
  (put act :through (max (act :through) q)))

(def- folded-kinds "The facts `fold-activity` reads."
  ["turn.provider_request" "turn.usage" "turn.tool_call_started" "turn.tool_result" "turn.started"
   "turn.provider_retry" "turn.provider_fallback" ;store/terminal-kinds])

(defn- fold-past
  "Fold every fact past AFTER, a log position."
  [after]
  (store/fold-events (act :store) folded-kinds after "counting what was done" fold-activity)
  (put act :through (max (act :through) (store/cursor (act :store)))))

(defn activity-journal-path [store-path] (string store-path ".activity.jsonl"))

(defn- act-lines
  "The tables as the fewest journal lines that rebuild them."
  []
  (def out @[@{"t" "schema" "version" activity-schema}])
  # The sums are written as the steps and rounds that make them: a line
  # per key with its counts, read back by `sum' lines.
  (eachp [k v] (act :fams) (array/push out @{"t" "sum" "of" "fams" "k" k "v" v}))
  (eachp [k v] (act :tools) (array/push out @{"t" "sum" "of" "tools" "k" k "v" v}))
  (eachp [k v] (act :steps) (array/push out @{"t" "sum" "of" "steps" "k" k "v" v}))
  (eachp [k v] (act :hours) (array/push out @{"t" "sum" "of" "hours" "k" k "v" v}))
  (eachp [k v] (act :retries) (array/push out @{"t" "sum" "of" "retries" "k" k "v" v}))
  (eachp [k v] (act :fallbacks) (array/push out @{"t" "sum" "of" "fallbacks" "k" k "v" v}))
  (eachp [k v] (act :failed) (array/push out @{"t" "sum" "of" "failed" "k" k "v" v}))
  (eachp [k v] (act :cancelled) (array/push out @{"t" "sum" "of" "cancelled" "k" k "v" v}))
  (eachp [k v] (act :slow) (array/push out @{"t" "sum" "of" "slow" "k" k
                                             "v" (map |@{"ms" ($ :ms) "b" ($ :b) "s" ($ :session) "turn" ($ :turn)
                                                         "tool" ($ :tool) "title" ($ :title)} v)}))
  (eachp [k r] (act :rounds) (array/push out @{"t" "sum" "of" "rounds" "k" k
                                               "v" @{"spent" (r :spent) "answered" (r :answered) "unpriced" (r :unpriced)
                                                     "parts" (r :parts)}}))
  (each l (act :latest) (array/push out @{"t" "failed-latest" "v" @{"b" (l :b) "s" (l :session) "turn" (l :turn) "at" (l :at)
                                                                    "detail" (l :detail) "status" (l :status)}}))
  (each c (act :calls) (array/push out c))
  (array/push out @{"t" "through" "pos" (act :through)})
  out)

(defn- apply-sum [l]
  (def v (l "v"))
  (case (l "t")
    "sum" (case (l "of")
            "slow" (put-in act [:slow (l "k")] (map |@{:ms ($ "ms") :b ($ "b") :session ($ "s") :turn ($ "turn")
                                                       :tool ($ "tool") :title ($ "title")} v))
            "rounds" (put-in act [:rounds (l "k")] @{:spent (v "spent") :answered (v "answered") :unpriced (v "unpriced")
                                                     :parts (tabseq [[k p] :pairs (v "parts")] k (array ;p))})
            (put-in act [(keyword (l "of")) (l "k")] (if (indexed? v) (array ;v) v)))
    "failed-latest" (array/push (act :latest) @{:b (v "b") :session (v "s") :turn (v "turn") :at (v "at")
                                                :detail (v "detail") :status (v "status")})
    "through" (put act :through (max (act :through) (l "pos")))
    (apply-act l)))

(defn- rewrite-act! []
  (when (act :out) (file/close (act :out)) (put act :out nil))
  (def lines (act-lines))
  (util/write-atomic (act :path) (string/join (map |(string (json/encode $) "\n") lines) ""))
  (put act :lines (length lines))
  (put act :out (file/open (act :path) :ab)))

(defn- derive-act! []
  (reset-act!)
  (fold-past 0)
  (rewrite-act!))

(defn- act-size []
  (+ (length (act :fams)) (length (act :tools)) (length (act :steps)) (length (act :hours)) (length (act :rounds))
     (length (act :retries)) (length (act :fallbacks)) (length (act :slow)) 40))

(defn attach-activity
  "Keep the activity projection of STORE (opened at STORE-PATH)."
  [store-path st]
  (when (act :out) (file/close (act :out)) (put act :out nil))
  (reset-act!)
  (put act :store st)
  (def path (activity-journal-path store-path))
  (put act :path path)
  (def lines (seq [l :in (string/split "\n" (util/slurp-or path "")) :when (not (empty? l))
                   :let [v (try (json/decode l) ([_] nil))] :when (dictionary? v)] v))
  (def head (first lines))
  (if (and head (= "schema" (head "t")) (= activity-schema (head "version")))
    (do (each l (slice lines 1) (apply-sum l))
      (put act :lines (length lines))
      (if (> (act :through) (store/cursor st))
        (derive-act!)
        (do (put act :out (file/open path :ab))
          (fold-past (act :through))
          (when (> (act :lines) (+ 1000 (* 4 (act-size)))) (rewrite-act!)))))
    (derive-act!))
  act)

(defn attach
  "Keep the request bodies and the activity projection of STORE (opened at
  STORE-PATH), folding every fact appended from now on."
  [store-path st]
  (attach-bodies store-path)
  (attach-activity store-path st)
  (store/listen st (fn [ev] (fold-activity ev)))
  act)

(def- family-order (tabseq [[i r] :pairs activity/families] (r 0) i))

(defn- by-count [tbl]
  (sort (pairs tbl) (fn [[ka a] [kb b]] (if (= (a 0) (b 0)) (< (string ka) (string kb)) (> (a 0) (b 0))))))

(defn- hour-of-week
  "The local [weekday hour] the quarter hour B (UTC) falls in."
  [b]
  (when-let [e (util/iso-epoch (string b ":00Z"))]
    (def d (os/date e true))
    # os/date's week-day counts from Sunday; upstream's from Monday.
    [(% (+ 6 (d :week-day)) 7) (d :hours)]))

(defn activity-json
  "What the agent did over RANGE and what went wrong: its steps by family,
  the slowest of them, where the money went by step, the hour each asked
  turn started, the provider's retries and switches, the failed turns, and
  the newest calls."
  [range]
  (def start (usage/range-start range))
  (def from (when start (util/iso-time (* 1000 start))))
  (def since (if from (string/slice from 0 16) ""))
  (defn in-range? [b] (>= b since))
  (defn key-b [k] (get (json/decode k) 0))
  (def st (act :store))
  (defn title-of [sid] (or (when st (get (store/session st sid) "title")) :null))
  # steps
  (var steps 0) (var failed-steps 0) (var step-ms 0)
  (eachp [b v] (act :steps) (when (in-range? b) (+= steps (v 0)) (+= failed-steps (v 1)) (+= step-ms (v 2))))
  (def fams @{})
  (eachp [k v] (act :fams)
    (def [b f] (json/decode k))
    (when (in-range? b)
      (def s (or (fams f) (let [s @[0 0 0]] (put fams f s) s)))
      (for i 0 3 (put s i (+ (s i) (v i))))))
  (def others @{})
  (eachp [k v] (act :tools)
    (def [b t] (json/decode k))
    (when (in-range? b)
      (def s (or (others t) (let [s @[0 0]] (put others t s) s)))
      (put s 0 (+ (s 0) (v 0))) (put s 1 (+ (s 1) (v 1)))))
  (def slowest (take 6 (sort-by |(- ($ :ms)) (filter |(in-range? ($ :b)) (mapcat identity (values (act :slow)))))))
  # spend, the open rounds included
  (def parts @{})
  (var spent nil) (var answered 0) (var unpriced 0)
  (eachp [_ r] (act :open-rounds)
    (when (in-range? (r :b))
      (def price (r :price))
      (when (number? price) (set spent (+ (or spent 0) price)))
      (++ answered)
      (unless (number? price) (++ unpriced))
      (def calls (r :calls))
      (defn charge [key cost share]
        (def p (or (parts key) (let [p @[nil 0 0]] (put parts key p) p)))
        (when cost (put p 0 (+ (or (p 0) 0) cost))) (put p 1 (+ (p 1) share)) (put p 2 (inc (p 2))))
      (if (empty? calls) (charge "#reply" price 1)
        (each keys calls (each key keys (def share (/ 1 (length calls) (length keys)))
                           (charge key (when (number? price) (* price share)) share))))))
  (eachp [b r] (act :rounds)
    (when (in-range? b)
      (when (number? (r :spent)) (set spent (+ (or spent 0) (r :spent))))
      (+= answered (r :answered)) (+= unpriced (r :unpriced))
      (eachp [k p] (r :parts)
        (def s (or (parts k) (let [s @[nil 0 0]] (put parts k s) s)))
        (when (p 0) (put s 0 (+ (or (s 0) 0) (p 0)))) (put s 1 (+ (s 1) (p 1))) (put s 2 (+ (s 2) (p 2))))))
  (def money (and spent (>= (- answered unpriced) unpriced)))
  (defn weight [p] (if money (or (p 0) 0) (p 2)))
  (def spend @{"rounds" answered "unpriced" unpriced "by" (if money "cost" "calls")
               "parts" (seq [[k p] :in (sort (pairs parts) (fn [[ka a] [kb b]]
                                                              (if (= (weight a) (weight b)) (> (a 2) (b 2)) (> (weight a) (weight b)))))
                             :let [fam (keyword k) plist (activity/family-plist fam)
                                   o @{"rounds" (p 1) "calls" (p 2)}]]
                         (cond plist (do (put o "family" k) (put o "verb" (plist :past)) (put o "many" (plist :many)))
                               (= k "#reply") (put o "reply" true)
                               (= k "#voided") (put o "voided" true)
                               (put o "tool" k))
                         (put-opt o "cost_usd" (p 0)))})
  (put-opt spend "cost_usd" spent)
  # hours
  (def hours (seq [_ :range [0 7]] (array/new-filled 24 0)))
  (eachp [b n] (act :hours)
    (when (in-range? b)
      (when-let [[d h] (hour-of-week b)] (put (hours d) h (+ ((hours d) h) n)))))
  (def retries @{})
  (eachp [k v] (act :retries)
    (def [b status] (json/decode k))
    (when (in-range? b)
      (def s (or (retries status) (let [s @[0 nil]] (put retries status s) s)))
      (put s 0 (+ (s 0) (v 0))) (put s 1 (v 1))))
  (def fallbacks @{})
  (eachp [k n] (act :fallbacks)
    (def [b from to reason] (json/decode k))
    (when (in-range? b) (def fk (json/encode [from to reason])) (put fallbacks fk (+ (get fallbacks fk 0) n))))
  (var failed 0) (var cancelled 0)
  (eachp [b n] (act :failed) (when (in-range? b) (+= failed n)))
  (eachp [b n] (act :cancelled) (when (in-range? b) (+= cancelled n)))
  (def out @{"range" range
             "steps" (put-opt @{"count" steps "failed" failed-steps} "ms" (when (pos? step-ms) step-ms))
             "families" (seq [[f [used items fail]] :in (sort (pairs fams) (fn [[ka a] [kb b]]
                                                                              (if (= (a 0) (b 0)) (< (family-order (keyword ka)) (family-order (keyword kb))) (> (a 0) (b 0)))))
                              :let [plist (activity/family-plist (keyword f))]]
                          @{"family" f "verb" (plist :past) "one" (or (plist :one) :null) "many" (or (plist :many) :null)
                            "calls" used "items" items "failed" fail})
             "other_tools" (seq [[t [used fail]] :in (by-count others)] @{"tool" t "calls" used "failed" fail})
             "spend" spend
             "slowest" (seq [s :in slowest] @{"ms" (s :ms) "session_id" (s :session) "title" (title-of (s :session))
                                               "turn_id" (s :turn) "tool" (s :tool) "step" (s :title)})
             "hours" hours
             "retries" (seq [[status [n detail]] :in (by-count retries)]
                         (put-opt @{"count" n "detail" (or detail "")} "status" status))
             "fallbacks" (seq [[k n] :pairs fallbacks :let [[from to reason] (json/decode k)]]
                           @{"from" from "to" to "reason" reason "count" n})
             "failed_turns" @{"count" failed "cancelled" cancelled
                              "latest" (seq [l :in (reverse (filter |(in-range? ($ :b)) (act :latest)))]
                                         (put-opt @{"session_id" (l :session) "title" (title-of (l :session)) "turn_id" (l :turn)
                                                    "at" (l :at) "detail" (or (l :detail) "")} "status" (l :status)))}
             "calls" (seq [c :in (reverse (filter |(in-range? (usage/bucket-of ($ "at"))) (act :calls)))]
                       (def o (merge c {"title" (title-of (c "session_id"))}))
                       (put o "t" nil) (put o "pos" nil) o)})
  (put-opt out "from" from)
  out)
