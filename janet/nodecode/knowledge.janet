# knowledge.janet -- the use ledger and the index ranked by it: which kept
# memories, skills and layer definitions are hot, best first, and which are
# cold; the page's index route over them.
#
# SPDX-License-Identifier: MIT
#
# Upstream: organism/knowledge.lisp's ledger and ranking, and the index
# route of gateway/control.lisp.  The ledger is usage.jsonl under the home,
# one JSON line per use: at, name (downcased), kind -- view, keep, patch,
# forget, call, helped, harm -- session, and the line's own members.  It is
# read as running totals, never kept whole: name -> [last vouched hours],
# hours an hour number -> what that hour's lines weigh, folded from the
# byte the last fold read to; a ledger that is not the one folded (shorter,
# or its first or last folded bytes changed) is folded again from its first
# line.  A definition's score is what its lines of the last stale_days add
# up to; the organism's own memory is always hot, anything else hot while
# its newest activity is fresh, and an import's rule of the operator's word
# is never hot until this organism's own use vouched for it.
#
#   /api/gateway/index   GET every documented definition, hot first in rank
#                        order; ?name=NAME one with its text.  POST {op: save,
#                        name, text} keeps TEXT as NAME's definition; POST
#                        {op: forget, name} forgets it.

(import ./util)
(import ./json)
(import ./paths)
(import ./config)
(import ./layer)
(import ./registry)

(defn ledger-path "The use ledger." [] (paths/home "usage.jsonl"))

(defn- iso-now [] (string (string/slice (util/iso-time) 0 19) "Z"))

(defn note-use
  "Append one line to the use ledger: NAME (downcased), KIND, SESSION and
  EXTRA's members where a value is given. => the line."
  [name kind &named session extra at]
  (def line @{"at" (or at (iso-now)) "name" (string/ascii-lower (string name)) "kind" kind})
  (when session (put line "session" session))
  (eachp [k v] (or extra {}) (unless (nil? v) (put line k v)))
  (util/mkdirp (paths/home))
  (def f (file/open (ledger-path) :ab))
  (file/write f (json/encode line) "\n")
  (file/close f)
  line)

(defn ledger-weight
  "What one ledger line of KIND, made by SESSION, adds to a score: a view, a
  keep, a call and a helped sighting one each -- a reflection's view a
  tenth -- harm minus one, anything else nothing."
  [kind session]
  (case kind
    "view" (if (and (string? session) (string/has-prefix? "experience-" session)) 0.1 1)
    "keep" 1 "call" 1 "helped" 1 "harm" -1
    0))

(defn import-session
  "The session an import of WORLDS keeps under: its commit's, and each
  ledger line it seeds."
  [worlds]
  (string (string/join worlds ", ") " import"))

(defn import-use?
  "Whether ledger LINE is an import's own: seeded under an import's session,
  or a use brought from another home's ledger."
  [line]
  (def s (line "session"))
  (or (truthy? (line "imported")) (and (string? s) (string/has-suffix? " import" s))))

(defn- iso-epoch [iso]
  (when-let [m (and (string? iso) (peg/match ~(* (<- (4 :d)) "-" (<- (2 :d)) "-" (<- (2 :d))
                                                 "T" (<- (2 :d)) ":" (<- (2 :d)) (? (* ":" (<- (2 :d))))) iso))]
    (def [y mo d h mi s] (map scan-number m))
    (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds (or s 0)} false)))

(defn- fold-line [tbl line]
  (def name (line "name"))
  (def kind (line "kind"))
  (def at (iso-epoch (line "at")))
  (when (and (string? name) (string? kind) at)
    (def k (string/ascii-lower name))
    (def total (or (tbl k) (let [t @[0 false @{}]] (put tbl k t) t)))
    (put total 0 (max (total 0) at))
    (when (and (index-of kind ["keep" "helped"]) (not (import-use? line))) (put total 1 true))
    (def w (ledger-weight kind (line "session")))
    (unless (zero? w)
      (def hour (math/floor (/ at 3600)))
      (put (total 2) hour (+ (get (total 2) hour 0) w)))))

(def totals
  "The ledger as running totals: :offset the byte read to, :head and :tail
  the bytes the fold opened on and read last, :table name -> [last vouched
  hours], :path the file."
  @{:offset 0 :head "" :tail "" :table @{} :path nil})

(defn fold-ledger
  "The ledger's running totals, every line appended since the last fold
  folded in first."
  []
  (def path (ledger-path))
  (def size (or (os/stat path :size) 0))
  (defn bytes [from to]
    (if (<= to from) ""
      (with [f (file/open path :rb)] (file/seek f :set from) (string (or (file/read f (- to from)) "")))))
  (unless (and (= path (totals :path)) (<= (totals :offset) size)
               (= (totals :head) (bytes 0 (length (totals :head))))
               (= (totals :tail) (bytes (- (totals :offset) (length (totals :tail))) (totals :offset))))
    (merge-into totals {:offset 0 :head "" :tail "" :table @{} :path path}))
  (when (< (length (totals :head)) (min size 256)) (put totals :head (bytes 0 (min size 256))))
  (when (< (totals :offset) size)
    (def new (bytes (totals :offset) size))
    (def end (last (string/find-all "\n" new)))
    (when end
      (each l (string/split "\n" (string/slice new 0 end))
        (def v (try (json/decode l) ([_] nil)))
        (when (dictionary? v) (fold-line (totals :table) v)))
      (put totals :offset (+ (totals :offset) end 1))
      (put totals :tail (bytes (max 0 (- (totals :offset) 256)) (totals :offset)))))
  (totals :table))

(defn knowledge-stats
  "name -> [score last vouched] from the ledger's running totals: SCORE what
  its lines of the last STALE-DAYS days add up to, LAST the epoch second of
  its newest line, VOUCHED once a keep or a helped sighting came from this
  organism's own use."
  [&opt stale-days now]
  (def now (or now (os/time)))
  (def since (math/floor (/ (- now (* (or stale-days 30) 86400)) 3600)))
  (tabseq [[name [last vouched hours]] :pairs (fold-ledger)]
    name [(sum (seq [[h w] :pairs hours :when (>= h since)] w)) last vouched]))

(defn index-settings
  "The index section's settings: :hot-budget and :stale-days."
  []
  (def s (or (config/get-in ["index"]) {}))
  (def budget (s "hot_budget"))
  (def stale (s "stale_days"))
  {:hot-budget (if (and (int? budget) (>= budget 120)) budget 8192)
   :stale-days (if (and (int? stale) (>= stale 1)) stale 30)})

# ------------------------------------------------------------ the entries

(def- layer-operators {"fn" "defn" "value" "def" "macro" "defmacro"})

(defn entries
  "Every documented definition the organism keeps, each {:name :kind
  :operator :type :summary :origin :project :cell :path :written}: the
  knowledge cells' memories and skills, then the layer's definitions that
  carry a docstring."
  []
  (def out @[])
  (each k (layer/knowledge)
    (when (and (k :name) (not (util/blank? (or (k :summary) ""))))
      (array/push out @{:name (string/ascii-lower (k :name)) :kind (or (k :kind) "memory")
                        :operator (if (= "skill" (k :kind)) "define-skill" "define-memory")
                        :type (k :type) :summary (k :summary) :origin (k :origin) :project (k :project)
                        :cell (k :cell) :path (k :path) :written (or (os/stat (k :path) :modified) 0)})))
  (def taken (tabseq [e :in out] (e :name) true))
  (each f (try (layer/files) ([_] @[]))
    (def h (f :header))
    (def name (h :nodecode-layer))
    (def op (layer-operators (h :kind)))
    (when (and name op (not (taken name)))
      (def docstring (get-in (registry/entry (symbol name)) [:binding :doc]))
      (when (and (string? docstring) (not (util/blank? docstring)))
        (put taken name true)
        (array/push out @{:name name :kind "definition" :operator op :summary (util/first-line docstring)
                          :cell (util/basename (layer/dir)) :path (f :path)
                          :written (or (os/stat (f :path) :modified) 0)}))))
  out)

(defn- rank-before? [a b]
  (var out false)
  (loop [i :range [0 (length a)]]
    (def [x y] [(a i) (b i)])
    (unless (= x y)
      (set out (if (string? x) (< x y) (> x y)))
      (break)))
  out)

(defn hot-knowledge
  "[hot cold]: ENTRIES split by STATS, hot best first. The organism's own
  memory is always hot; anything else is hot while its newest activity is
  inside STALE-DAYS, but an import's rule of the operator's word (:feedback,
  :user) is never hot until vouched for. Best is its own or vouched, then
  the higher score, then a memory of the operator's own word, then the
  newer activity, then the name."
  [entries stats stale-days &opt now]
  (def now (or now (os/time)))
  (def hot @[])
  (def cold @[])
  (each e entries
    (def stat (stats (e :name)))
    (def activity (if stat (stat 1) (e :written)))
    (def own (or (nil? (e :origin)) (and stat (stat 2))))
    (def word (index-of (string (or (e :type) "")) ["feedback" "user" ":feedback" ":user"]))
    (def fresh (< (- now activity) (* stale-days 86400)))
    (if (cond own (or fresh (= "define-memory" (e :operator)))
              word false
              fresh)
      (array/push hot [[(if own 1 0) (if stat (stat 0) 0) (if (and own word) 1 0) activity (e :name)] e])
      (array/push cold e)))
  [(map |($ 1) (sort hot (fn [a b] (rank-before? (a 0) (b 0)))))
   (sort-by |($ :name) cold)])

(defn ranked
  "Every documented definition, hot first in rank order, then cold by name:
  [entry hot?] each."
  []
  (def {:stale-days stale} (index-settings))
  (def [hot cold] (hot-knowledge (entries) (knowledge-stats stale) stale))
  [;(map |[$ true] hot) ;(map |[$ false] cold)])

(defn- iso-of [epoch]
  (def d (os/date epoch))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02dZ" (d :year) (inc (d :month)) (inc (d :month-day))
                 (d :hours) (d :minutes) (d :seconds)))

(defn definition-json
  "ENTRY as the page lists it."
  [e stats hot]
  (def stat (stats (e :name)))
  (def o @{"name" (e :name) "description" (or (e :summary) "") "kind" (e :kind) "operator" (e :operator)
           "cell" (or (e :cell) "") "file" (or (e :path) "") "hot" (truthy? hot)
           "score" (if stat (stat 0) 0)})
  (when (e :type) (put o "type" (string/triml (string (e :type)) ":")))
  (when (e :project) (put o "project" (e :project)))
  (when (e :origin) (put o "origin" (e :origin)))
  (when (and stat (pos? (stat 1))) (put o "last" (iso-of (stat 1))))
  o)

(defn index-json
  "Every documented definition, hot first in rank order, the counts, and
  SAID: what the last write printed."
  [&opt said]
  (def {:stale-days stale :hot-budget budget} (index-settings))
  (def stats (knowledge-stats stale))
  (def [hot cold] (hot-knowledge (entries) stats stale))
  (def o @{"hot" (length hot) "cold" (length cold) "budget" budget
           "definitions" @[;(map |(definition-json $ stats true) hot) ;(map |(definition-json $ stats false) cold)]})
  (when said (put o "text" said))
  o)

# ------------------------------------------------------- what a session reads
#
# Upstream: organism/knowledge.lisp's KNOWLEDGE-SURFACE and its parts.  The
# index is a harness section pinned on a conversation at its first request
# and taken again only when the prefix breaks anyway -- an eviction -- never
# at a keep (context.janet's turn-prompt): it lists every documented
# definition a session reads, ranked by the ledger and laid out within
# index.hot_budget, and counts the rest.

(defn project-root
  "The nearest directory at or above DIR that holds a .git -- a repository
  or a worktree -- without its trailing slash, or nil."
  [dir]
  (var d (when dir (string/trimr (util/resolve-path dir) "/")))
  (var found nil)
  (var steps 0)
  (while (and d (not found) (< steps 256))
    (if (util/exists? (util/path-join (if (empty? d) "/" d) ".git"))
      (set found (if (empty? d) "/" d))
      (let [parent (util/dirname (if (empty? d) "/" d))]
        (set d (if (or (= parent d) (empty? d)) nil (string/trimr parent "/")))))
    (++ steps))
  found)

(defn visible-entries
  "The documented definitions a session in CWD reads: every one whose
  project, if it names one, is CWD's repository."
  [cwd]
  (def root (when cwd (project-root cwd)))
  (filter |(or (nil? ($ :project)) (= (string/trimr ($ :project) "/") root)) (entries)))

(defn folder-label
  "CELL, a definition folder's name, as the index names it: a cell of the
  organism's own without its <identity>- prefix (`memory'), any other
  folder by its name."
  [cell]
  (def own (string (util/basename (layer/dir)) "-"))
  (def cell (string (or cell "")))
  (if (and (string/has-prefix? own cell) (> (length cell) (length own)))
    (string/slice cell (length own))
    cell))

(defn entry-label
  "ENTRY's folder label as the index heads it, and the world another
  harness kept it in while nothing in STATS vouched for it: `memory from
  hermes'."
  [e stats]
  (def stat (stats (e :name)))
  (string (folder-label (e :cell))
          (if (and (e :origin) (not (and stat (stat 2)))) (string " from " (e :origin)) "")))

(defn- flat-line [s]
  (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (string/replace-all "\r" " " (string/replace-all "\n" " " (or s "")))))) " "))

(defn entry-gist
  "ENTRY's description as one index line carries it: its first sentence on
  one line, clipped to LIMIT (80)."
  [e &opt limit]
  (def flat (flat-line (e :summary)))
  # a period closing a word ends the sentence; " . " is no sentence's end
  (def end (when-let [m (peg/match ~(any (+ (* (! " ") 1 "." (> 0 (+ " " -1)) (/ (position) ,identity) (constant :end)) 1)) flat)]
             (when-let [i (index-of :end m)] (m (dec i)))))
  (def first-sentence (string/triml (if end (string/slice flat 0 end) flat) " "))
  (def limit (or limit 80))
  (if (> (length first-sentence) limit) (string (string/slice first-sentence 0 limit) "...") first-sentence))

(defn described-line "ENTRY as the index describes it: `name — gist'." [e]
  (string (e :name) " — " (entry-gist e)))

(defn knowledge-tiers
  "[DESCRIBED NAMED]: ENTRIES, best first, as an index of BUDGET characters
  holds them -- the first described, the next named on the `also:' line;
  the rest do not fit. Every one described when all fit; else the first
  described within half of BUDGET and the next named while the whole fits,
  and when that names every one with room to spare, names become described
  lines again, best first, while the whole still fits."
  [entries budget]
  (def n (length entries))
  (def lines (map |(inc (length (described-line $))) entries))
  (def names (map |(inc (length ($ :name))) entries))
  (defn size [upto through]
    (+ (sum (slice lines 0 upto))
       (if (< upto through) (+ 6 (sum (slice names upto through))) 0)))
  (defn grow [start fits]
    (var k start)
    (while (and (< k n) (fits (inc k))) (++ k))
    k)
  (def all-fit (<= (size n n) budget))
  (var described (if all-fit n (grow 0 |(<= (size $ $) (/ budget 2)))))
  (def listed (if all-fit n (grow described |(<= (size described $) budget))))
  (when (and (not all-fit) (= listed n))
    (set described (grow described |(<= (size $ n) budget))))
  [(slice entries 0 described) (slice entries described listed)])

(defn knowledge-surface
  "The index a session in CWD reads: a first line saying how to read one and
  how many more (index \"text\") finds, then the hot definitions as
  knowledge-tiers lays them out within index.hot_budget, described under
  their folder's label in rank order, the rest named on the `also:' line;
  \"\" when there is nothing to read."
  [cwd]
  (def {:stale-days stale :hot-budget hot-budget} (index-settings))
  (def stats (knowledge-stats stale))
  (def [hot cold] (hot-knowledge (visible-entries cwd) stats stale))
  (if (and (empty? hot) (empty? cold)) ""
    (do
      # A label's header is paid out of the budget before the tiers are laid.
      (def labels (distinct (map |(entry-label $ stats) hot)))
      (def budget (- hot-budget (sum (map |(+ 3 (length $)) labels))))
      (def [described named] (knowledge-tiers hot (max 0 budget)))
      (def unlisted (- (+ (length hot) (length cold)) (length described) (length named)))
      (def out @[(string "(help 'name) reads one before you follow it, as a $name in a request asks"
                         (if (pos? unlisted) (string "; (index \"text\") finds " unlisted " more") "")
                         "; (help :layer) says how to keep one.")])
      (each lbl (distinct (map |(entry-label $ stats) described))
        (array/push out (string "[" lbl "]"))
        (each e described
          (when (= lbl (entry-label e stats)) (array/push out (described-line e)))))
      (unless (empty? named)
        (array/push out (string "also: " (string/join (map |($ :name) named) " "))))
      (string/join out "\n"))))
