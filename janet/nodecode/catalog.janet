# catalog.janet -- what the models.dev catalog says of a model: the family
# it is filed under, what a million of its tokens cost, its window and
# output limit, its reasoning ladder and the inputs it reads.
#
# SPDX-License-Identifier: MIT
#
# Upstream (src/engine/provider.lisp) keeps a disk cache of models.dev's
# api.json and reads it for families, prices, limits and effort ladders.
# This port reads the same disk cache, at the same path, for the two facts
# its readers ask: the loop guard's family and cache warming's price.  As
# upstream, a read that finds the cache absent or older than an hour answers
# what is there and starts a fetch behind itself, at most once per five
# minutes; the file moves only by an atomic rename, so a failed fetch leaves
# the old copy serving.  NODECODE_MODELS_CATALOG names another file, as
# upstream; NODECODE_MODELS_CATALOG_URL another source, empty for none (the
# hermetic posture tests take).

(import ./util)
(import ./json)
(import ./http)

(defn catalog-path
  "Where the models.dev api.json disk cache lives: NODECODE_MODELS_CATALOG,
  else nodecode/models.dev/api.json under the cache directory."
  []
  (defn env [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))
  (or (env "NODECODE_MODELS_CATALOG")
      (util/path-join (or (env "XDG_CACHE_HOME")
                          (when (= :windows (os/which)) (env "LOCALAPPDATA"))
                          (util/path-join (or (env "HOME") (env "USERPROFILE") ".") ".cache"))
                      "nodecode" "models.dev" "api.json")))

(def- max-bytes (* 8 1024 1024))
(var- memo nil)   # [path mtime size rows-by-id every-id-read], rows-by-id false when unparseable

(def ttl-seconds "How old the cache may grow before a read refetches it." 3600)
(def retry-seconds "How long a started fetch holds off the next." 300)

(defn catalog-url
  "Where the catalog is fetched from; nil fetches nothing."
  []
  (def v (os/getenv "NODECODE_MODELS_CATALOG_URL"))
  (cond (nil? v) "https://models.dev/api.json"
        (util/blank? v) nil
        v))

(def fetch-state "The last fetch: :fiber, :started (epoch s), :failure."
  @{})

(defn fetch
  "Fetch the catalog into PATH atomically. Returns PATH; raises on any
  failure, and nothing is written then: a body that does not open a JSON
  object (a captive portal's page) never replaces a catalog."
  [&opt path url]
  (def path (or path (catalog-path)))
  (def url (or url (catalog-url) (error "no models.dev source is configured")))
  (def r (http/request {:url url :timeout 30 :headers {"accept" "application/json"}}))
  (unless (= 200 (r :status)) (error (string "models.dev answered HTTP " (r :status))))
  (def body (r :body))
  (when (or (nil? body) (empty? body)) (error "models.dev answered an empty body"))
  (unless (= 123 (get (string/trim body) 0))
    (error "models.dev answered a body that is not a JSON object"))
  (util/mkdirp (util/dirname path))
  (def tmp (string path ".part-" (util/token 4)))
  (spit tmp body)
  (util/rename-over tmp path)
  (set memo nil)
  path)

(defn refresh
  "Fetch the catalog behind the caller unless a fetch is running. Returns
  the fetching fiber, or nil when there is no path or no source."
  []
  (def path (catalog-path))
  (def url (catalog-url))
  (when (and path url)
    (def running (fetch-state :fiber))
    (if (and running (not (has-value? [:dead :error] (fiber/status running))))
      running
      (do
        (put fetch-state :started (os/time))
        (put fetch-state :failure nil)
        (put fetch-state :fiber
             (ev/go (fn []
                      (try (fetch path url)
                        ([e] (put fetch-state :failure (string e)))))))))))

(defn fetch-failure
  "Why the last finished fetch failed, or nil."
  []
  (fetch-state :failure))

(defn- maybe-refresh [mtime]
  (def now (os/time))
  (def started (fetch-state :started))
  (when (and (or (nil? mtime) (> (- now mtime) ttl-seconds))
             (or (nil? started) (>= (- now started) retry-seconds)))
    (refresh)))

# The catalog runs to megabytes (some 10,000 models across 330 providers),
# and its readers ask two facts of one model at a time: its family and its
# cost.  Decoded whole, the document is a hundred megabytes of tables, built
# in seconds of interpreted parsing on the first turn and walked by every
# collection after.  So a compiled PEG reads it instead, per model id asked:
# it checks the whole document is well-formed JSON, passes over everything
# else, and captures each provider's id and, for the rows carrying the id,
# the raw text of those two members, which are then decoded alone.  What a
# read found is kept per id until the file changes.
(def- facts
  "The members of a catalog row its readers ask."
  ["family" "cost" "limit" "limits" "modalities" "reasoning" "reasoning_options" "tool_call" "name" "release_date"])

(defn- json-string [raw]
  (if (string/find "\\" raw) (json/decode raw) (string/slice raw 1 -2)))

(defn- rows-peg
  "The grammar capturing, per provider, its id and the rows whose model id
  WANTED? accepts: [pid [[id [name raw-value ...]] ...]] ..."
  [wanted?]
  (peg/compile
    ~{:ws (any (set " \t\r\n"))
      :string (* "\"" (any (+ (some (if-not (set "\"\\") 1)) (* "\\" 1))) "\"")
      :number (* (? "-") (+ "0" (* (range "19") (any (range "09"))))
                 (? (* "." (some (range "09")))) (? (* (set "eE") (? (set "+-")) (some (range "09")))))
      :member (* :ws :string :ws ":" :value)
      :object (* "{" :ws (? (* :member (any (* "," :member)))) "}")
      :array (* "[" :ws (? (* :value (any (* "," :value)))) "]")
      :value (* :ws (+ :object :array :string :number "true" "false" "null") :ws)
      # A row: the raw text of the members its readers ask, others passed over.
      :fact (+ (* :ws (<- (+ ,;(map |(string "\"" $ "\"") facts))) :ws ":" (<- :value)) :member)
      :row-object (group (* "{" :ws (? (* :fact (any (* "," :fact)))) "}"))
      :id (cmt (<- :string) ,(fn [raw] (let [id (json-string raw)] (when (wanted? id) id))))
      :row (+ (group (* :ws :id :ws ":" :ws :row-object :ws)) :member)
      :models (* "{" :ws (? (* :row (any (* "," :row)))) "}")
      :pfield (+ (* :ws "\"models\"" :ws ":" :ws (group :models) :ws) :member)
      :provider (* "{" :ws (? (* :pfield (any (* "," :pfield)))) "}")
      :pmember (+ (group (* :ws (<- :string) :ws ":" :ws :provider :ws)) :member)
      :main (* :ws "{" :ws (? (* :pmember (any (* "," :pmember)))) "}" :ws -1)}))

(defn- read-rows
  "Per model id in IDS (every id when IDS is :all), every (provider-id entry)
  row carrying it in TEXT, provider-id order; ENTRY holds the members of the
  row its readers ask (`facts`).  nil when TEXT is not one well-formed JSON
  object."
  [text ids]
  (def wanted? (if (= ids :all) (fn [_] true) |(index-of $ ids)))
  (when-let [providers (peg/match (rows-peg wanted?) text)]
    # A provider or a row named twice is its last object, as a decoded
    # table keeps it.  Rows share a value whose text repeats (most prices
    # do): read-only facts.
    (def seen @{})
    (defn value [raw] (or (seen raw) (let [x (json/decode raw)] (put seen raw x) x)))
    (def by-pid @{})
    (each [pid & groups] providers
      (def models (last groups))
      (put by-pid (json-string pid)
           (when models
             (def t @{})
             (each [id members] models
               (def e @{})
               (each [k v] (partition 2 members)
                 (def x (value v))
                 (unless (nil? x) (put e (json-string k) x)))
               (put t id e))
             t)))
    (def out (if (= ids :all) @{} (tabseq [id :in ids] id @[])))
    (each pid (sort (keys by-pid))
      (eachp [id entry] (or (by-pid pid) {})
        (unless (out id) (put out id @[]))
        (array/push (out id) [pid entry])))
    out))

(def- few-ids
  "How many model ids are read one at a time before a miss reads them all:
  a turn asks one or two, a usage report across many models every one."
  8)

(defn- catalog-rows
  "Every [provider-id entry] carrying exactly model ID (empty when none
  does), memoized on the file's identity; nil when the cache is absent,
  oversized or unparseable.  ALSO is read along with ID on a miss."
  [id &opt also]
  (def p (catalog-path))
  (def st (os/stat p))
  (maybe-refresh (when st (st :modified)))
  (unless (and memo st (= p (memo 0)) (= (st :modified) (memo 1)) (= (st :size) (memo 2)))
    (set memo nil))
  (cond
    (or (nil? st) (not= :file (st :mode)) (> (st :size) max-bytes)) (do (set memo nil) nil)
    (and memo (= false (memo 3))) nil
    (and memo (get (memo 3) id)) (get (memo 3) id)
    (and memo (memo 4)) @[]
    (let [all (and memo (>= (length (memo 3)) few-ids))
          found (try (read-rows (slurp p) (if all :all (distinct (filter identity [id also])))) ([_] nil))]
      (cond
        (nil? found) (do (set memo [p (st :modified) (st :size) false false]) nil)
        all (do (set memo [p (st :modified) (st :size) found true]) (get found id @[]))
        (do (unless memo (set memo [p (st :modified) (st :size) @{} false]))
          (merge-into (memo 3) found)
          (found id))))))

(defn every-row
  "Every model id -> its [provider-id entry] rows, provider-id order: the
  whole catalog, read once per file identity; nil when the cache is absent,
  oversized or unparseable. What /models lists from."
  []
  (def p (catalog-path))
  (def st (os/stat p))
  (maybe-refresh (when st (st :modified)))
  (def same (and memo st (= p (memo 0)) (= (st :modified) (memo 1)) (= (st :size) (memo 2))))
  (cond
    (or (nil? st) (not= :file (st :mode)) (> (st :size) max-bytes)) nil
    (and same (= false (memo 3))) nil
    (and same (memo 4)) (memo 3)
    (let [found (try (read-rows (slurp p) :all) ([_] nil))]
      (set memo [p (st :modified) (st :size) (or found false) (truthy? found)])
      found)))

(defn bare-id
  "ID as models.dev keys the model under any provider: lowercase, past its
  last / (a router's vendor prefix) and short of its first : (a variant
  such as :free)."
  [id]
  (def id (string/ascii-lower (or id "")))
  (def start (inc (or (last (string/find-all "/" id)) -1)))
  (def colon (string/find ":" id start))
  (string/slice id start (or colon (length id))))

(var- release-memo nil) # [every-row table index]

(defn release-date
  "When MODEL was released, as models.dev dates it: its own row under
  PROVIDER, else the earliest date any provider gives its bare id (a
  router's listing carries none of its own); nil when none does."
  [provider model]
  (when-let [every (every-row)]
    (def own (get (find |(= provider ($ 0)) (or (every model) [])) 1))
    (def d (when own (own "release_date")))
    (if (and (string? d) (not (empty? d)))
      d
      (do
        (unless (and release-memo (= every (release-memo 0)))
          (def index @{})
          (eachp [id rs] every
            (def b (bare-id id))
            (each [_ e] rs
              (def date (e "release_date"))
              (when (and (string? date) (not (empty? date))
                         (or (nil? (index b)) (< date (index b))))
                (put index b date))))
          (set release-memo [every index]))
        ((release-memo 1) (bare-id model))))))

(defn turn-model?
  "Whether a turn can run on catalog ENTRY: it takes tool calls and answers
  in text alone."
  [e]
  (and (= true (e "tool_call"))
       (all |(= "text" $) (or (get-in e ["modalities" "output"]) []))))

(defn rows
  "Every [provider-id entry] carrying MODEL-ID, in provider-id order: the
  exact id first, then the id after a reseller prefix (\"kr/claude-x\")."
  [model-id]
  (def id (or model-id ""))
  (def bare (when-let [slash (string/find "/" id)]
              (when (< (inc slash) (length id)) (string/slice id (inc slash)))))
  (def exact (catalog-rows id bare))
  (cond
    (nil? exact) nil
    (not (empty? exact)) exact
    bare (let [r (catalog-rows bare)] (when (and r (not (empty? r))) r))))

(defn entry
  "The catalog row for MODEL-ID: PROVIDER's own, else the first in id order.
  A row holds the members its readers ask: family, cost, limit(s),
  modalities, reasoning, reasoning_options and tool_call."
  [model-id &opt provider]
  (def rs (rows model-id))
  (when rs
    (or (get (find |(= provider ($ 0)) rs) 1)
        (get (first rs) 1))))

(defn family
  "The family models.dev files MODEL-ID under, from the row ENTRY lands on."
  [model-id &opt provider]
  (def e (entry model-id provider))
  (def f (when e (e "family")))
  (when (and (string? f) (not (empty? f))) f))

(defn- prices [obj]
  (defn price [k] (let [v (get obj k)] (when (and (number? v) (>= v 0)) v)))
  (when (dictionary? obj)
    (def input (price "input"))
    (def output (price "output"))
    (when (and input output (or (pos? input) (pos? output)))
      [input output (price "cache_read") (price "cache_write")])))

(defn entry-price
  "ENTRY's price as [input output cache-read cache-write tiers], dollars per
  million tokens, or nil when none or a zero plan row. TIERS are
  [size input output cache-read cache-write], smallest size first."
  [e]
  (when-let [base (prices (get e "cost"))]
    (def tiers (seq [t :in (or (get-in e ["cost" "tiers"]) [])
                     :let [size (get-in t ["tier" "size"])
                           p (when (and (= "context" (get-in t ["tier" "type"])) (number? size)) (prices t))]
                     :when p]
                 [size ;p]))
    [;base (sort-by first tiers)]))

(defn price
  "What a million tokens of MODEL-ID cost: PROVIDER's own priced row, else
  the price the most priced rows agree on, else nil."
  [model-id provider]
  (def rs (or (rows model-id) []))
  (def own (find |(= provider ($ 0)) rs))
  (or (when own (entry-price (own 1)))
      (let [ps (filter identity (map |(entry-price ($ 1)) rs))
            uniq (util/distinct-by |(string/format "%j" $) ps)
            score (fn [p] (+ (* 10 (count |(deep= $ p) ps))
                             (count identity (slice p 0 4))))]
        (var best nil)
        (each p uniq (when (or (nil? best) (> (score p) (score best))) (set best p)))
        best)))

(defn- tier-of [p prompt-tokens]
  (var rates (slice p 0 4))
  (each t (or (get p 4) []) (when (> prompt-tokens (t 0)) (set rates (slice t 1 5))))
  rates)

(defn round-cost
  "The US dollars price P makes of one round's disjoint counts, or nil when
  there is no price or no count."
  [p &named input-tokens output-tokens cached-input-tokens cache-write-tokens]
  (when (and p (or input-tokens output-tokens cached-input-tokens cache-write-tokens))
    (def [input output cache-read cache-write]
      (tier-of p (+ (or input-tokens 0) (or cached-input-tokens 0) (or cache-write-tokens 0))))
    (/ (+ (* (or input-tokens 0) input)
          (* (or cached-input-tokens 0) (or cache-read input))
          (* (or cache-write-tokens 0) (or cache-write input))
          (* (or output-tokens 0) output))
       1000000)))

# ----------------------------------------------------------- capability

(defn limit
  "The first of KEYS row E carries as an integer, within limit then limits
  (context reads context, input, context_input in that order; output reads
  output), or nil."
  [e & ks]
  (some (fn [table]
          (some (fn [k] (let [v (get-in e [table k])] (when (and (number? v) (= v (math/floor v))) v))) ks))
        ["limit" "limits"]))

(def effort-ladder "Every reasoning rung, weakest to strongest." ["off" "minimal" "low" "medium" "high" "xhigh" "max"])

(defn effort-rank "VALUE's rank in the ladder, or nil." [v]
  (when (string? v) (index-of (string/ascii-lower v) effort-ladder)))

(defn effort-levels
  "Row (or a config models[] entry) E's declared reasoning rungs, weakest
  first, or nil when it declares no effort option: the effort values of its
  reasoning_options, in models.dev's shape, \"none\" read as off."
  [e]
  (def levels @[])
  (each o (let [x (get e "reasoning_options")] (if (indexed? x) x []))
    (when (and (dictionary? o) (= "effort" (o "type")))
      (each v (or (o "values") [])
        (def rung (when (string? v) (if (= "none" (string/ascii-lower v)) "off" (string/ascii-lower v))))
        (when (and (effort-rank rung) (not (index-of rung levels))) (array/push levels rung)))))
  (unless (empty? levels) (sort-by effort-rank levels)))

(defn declared-efforts
  "The ladder MODEL-ID declares for PROVIDER, or nil: PROVIDER's own row
  whenever one is (its silence is a fact), else the ladder the most rows
  agree on, the wider on a tie."
  [model-id provider]
  (def rs (or (rows model-id) []))
  (def own (find |(= provider ($ 0)) rs))
  (if own
    (effort-levels (own 1))
    (let [ladders (filter identity (map |(effort-levels ($ 1)) rs))
          uniq (util/distinct-by |(string/format "%j" $) ladders)]
      (var best nil)
      (defn score [l] (+ (* 10 (count |(deep= $ l) ladders)) (length l)))
      (each l uniq (when (or (nil? best) (> (score l) (score best))) (set best l)))
      best)))

(defn inputs
  "The input modalities MODEL-ID's row for PROVIDER publishes, or nil."
  [model-id &opt provider]
  (def e (entry model-id provider))
  (def i (when e (get-in e ["modalities" "input"])))
  (when (indexed? i) i))

# ------------------------------------------------- catalog providers
# A models.dev provider no config entry names is reachable all the same:
# its npm package names the wire and its api the base (blanks ${NAME} and
# all).  The provider-level members are read apart from the rows, once per
# file.

(def- provider-facts ["api" "npm" "name"])

(def- providers-peg
  (peg/compile
    ~{:ws (any (set " \t\r\n"))
      :string (* "\"" (any (+ (some (if-not (set "\"\\") 1)) (* "\\" 1))) "\"")
      :number (* (? "-") (+ "0" (* (range "19") (any (range "09"))))
                 (? (* "." (some (range "09")))) (? (* (set "eE") (? (set "+-")) (some (range "09")))))
      :member (* :ws :string :ws ":" :value)
      :object (* "{" :ws (? (* :member (any (* "," :member)))) "}")
      :array (* "[" :ws (? (* :value (any (* "," :value)))) "]")
      :value (* :ws (+ :object :array :string :number "true" "false" "null") :ws)
      :pfield (+ (* :ws (<- (+ ,;(map |(string "\"" $ "\"") provider-facts))) :ws ":" :ws (<- :string) :ws) :member)
      :provider (group (* "{" :ws (? (* :pfield (any (* "," :pfield)))) "}"))
      :pmember (+ (group (* :ws (<- :string) :ws ":" :ws :provider :ws)) :member)
      :main (* :ws "{" :ws (? (* :pmember (any (* "," :pmember)))) "}" :ws -1)}))

(var- providers-memo nil) # [path mtime size table]

(defn provider-info
  "What the catalog says of provider ID: {\"api\" \"npm\" \"name\"} as
  published, or nil when the catalog is absent or carries no such provider."
  [id]
  (def p (catalog-path))
  (def st (os/stat p))
  (when (and st (= :file (st :mode)) (<= (st :size) max-bytes))
    (unless (and providers-memo (= p (providers-memo 0)) (= (st :modified) (providers-memo 1))
                 (= (st :size) (providers-memo 2)))
      (def found (try (peg/match providers-peg (slurp p)) ([_] nil)))
      (def t @{})
      (each [pid members] (or found [])
        (def e @{})
        (each [k v] (partition 2 members) (put e (json-string k) (json-string v)))
        (put t (json-string pid) e))
      (set providers-memo [p (st :modified) (st :size) t]))
    (get (providers-memo 3) id)))

(defn provider-ids
  "Every provider id the catalog carries, sorted; empty when it is absent."
  []
  (provider-info "")
  (sort (if (and providers-memo (os/stat (catalog-path))) (keys (providers-memo 3)) @[])))
