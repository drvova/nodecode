# catalog.janet -- what the models.dev catalog says of a model: the family
# it is filed under and what a million of its tokens cost.
#
# SPDX-License-Identifier: MIT
#
# Upstream (src/engine/provider.lisp) keeps a disk cache of models.dev's
# api.json and reads it for families, prices, limits and effort ladders.
# This port reads the same disk cache, at the same path, for the two facts
# its readers ask: the loop guard's family and cache warming's price. It
# does not fetch the catalog itself: a home whose cache is absent answers
# no family (the model id speaks) and no price (a warmer stands down as
# unprofitable). NODECODE_MODELS_CATALOG names another file, as upstream.

(import ./util)
(import ./json)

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
(var- memo nil)   # [path mtime size root index]

(defn- index-of-root
  "Per model id, every (provider-id entry) row carrying it, provider-id order."
  [root]
  (def index @{})
  (each pid (sort (keys root))
    (def models (get-in root [pid "models"]))
    (when (dictionary? models)
      (eachp [id entry] models
        (when (dictionary? entry)
          (unless (index id) (put index id @[]))
          (array/push (index id) [pid entry])))))
  index)

(defn catalog-index
  "The parsed catalog's per-model-id row index, memoized on the file's
  identity; nil when the cache is absent, oversized or unparseable."
  []
  (def p (catalog-path))
  (def st (os/stat p))
  (cond
    (or (nil? st) (not= :file (st :mode)) (> (st :size) max-bytes)) (do (set memo nil) nil)
    (and memo (= p (memo 0)) (= (st :modified) (memo 1)) (= (st :size) (memo 2))) (memo 4)
    (let [root (try (json/decode (slurp p)) ([_] nil))]
      (if (dictionary? root)
        (let [index (index-of-root root)]
          (set memo [p (st :modified) (st :size) root index])
          index)
        (do (set memo nil) nil)))))

(defn rows
  "Every [provider-id entry] carrying MODEL-ID, in provider-id order: the
  exact id first, then the id after a reseller prefix (\"kr/claude-x\")."
  [model-id]
  (def index (catalog-index))
  (def id (or model-id ""))
  (when index
    (or (index id)
        (when-let [slash (string/find "/" id)]
          (when (< (inc slash) (length id)) (index (string/slice id (inc slash))))))))

(defn entry
  "The catalog row for MODEL-ID: PROVIDER's own, else the first in id order."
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
