# usage.janet -- where the time and money went: the usage projection over
# the log, and the usage read every surface prints.
#
# SPDX-License-Identifier: MIT
#
# Upstream: gateway/observe.lisp's usage half.  Upstream keeps four
# projections as SQLite tables beside its event log, filled by triggers in
# each fact's own transaction and derived again whenever their shape
# changes -- rebuildable, never authority:
#   usage_rollup     rounds summed per UTC quarter hour, session, model,
#                    provider, voided, priced, prompt band and side call
#   usage_tier_sizes the prompt sizes the bands are bounded by: every tier
#                    size the prices of the models in the log name
#   request_timings  one row per provider request: its wait for the first
#                    token (ttft) and the time it spent writing (streamed)
#   turn_spans       each turn's start, end, how it ended, and whether it
#                    was a reflection
#   model_history    which operator turns used which model, for
#                    /api/gateway/models/frequent
# Janet has no SQLite.  The same rows live here in memory, folded from each
# fact as the store appends it, and are kept on disk as one append-only
# journal beside the log (<store>.usage.jsonl): a line per row change, each
# carrying the log position of the fact it came from.  At open the journal
# is replayed and every fact past its last position is folded again, so a
# crash between a fact and its journal line loses nothing; a journal of
# another shape, or a band size the journal does not know, derives
# everything again from the log, and the journal is rewritten whole.
#
# The read (usage-json) is upstream's: the totals, each day, each model with
# its failed attempts, waits and speed, each folder with its turns, and the
# costliest sessions; GET /api/gateway/usage?range= serves it and /usage
# prints it (report-text).

(import ./util)
(import ./verbs)
(import ./json)
(import ./store)
(import ./catalog)
(import ./registry)
(import ./term/width)
(import ./tui/format)

(def schema-version "The journal's shape; another one is derived again." 1)

(def usage-kinds "The facts a call's spend is recorded in." ["turn.usage" "side_call.usage"])
(def note-source "The session source a note session carries: its spend is its parent's." "experience")

(def state
  "The projection: :rollup key -> sums, :timings rows, :spans turn -> span,
  :models [provider model turn session] -> position, :attempts failed
  attempts, :sizes the band sizes, :through the last folded position."
  @{:store nil :path nil :out nil :rollup @{} :timings @[] :spans @{} :models @{} :attempts @[]
    :targets @{} :sizes @[] :through 0 :lines 0})

# ------------------------------------------------------------- the fold

(defn- ensure
  "TBL's K, made by MK and kept there when it is absent."
  [tbl k mk]
  (or (get tbl k) (let [v (mk)] (put tbl k v) v)))

(defn- num [x] (if (number? x) x 0))
(defn- num-or-nil [x] (when (number? x) x))
(defn- text [x] (if (string? x) x ""))

(defn bucket-of
  "The UTC quarter hour an ISO stamp falls in: YYYY-MM-DDTHH:MM; \"\" for no stamp."
  [iso]
  (if (< (length iso) 16) ""
    (let [minute (or (scan-number (string/slice iso 14 16)) 0)]
      (string (string/slice iso 0 14) (string/format "%02d" (* 15 (math/floor (/ minute 15))))))))

(defn- band-of [sizes sent]
  (count |(< $ sent) sizes))

(defn- journal! [line]
  (when-let [out (state :out)]
    (file/write out (json/encode line) "\n")
    (file/flush out)
    (++ (state :lines))))

(defn- add-rollup! [key row]
  (def k (string/format "%j" key))
  (def cur (get-in state [:rollup k]))
  (if cur
    (do (each f [:rounds :input :cached :write :output] (put cur f (+ (cur f) (row f))))
      (when (row :cost) (put cur :cost (+ (or (cur :cost) 0) (row :cost)))))
    (put-in state [:rollup k] (merge @{:key key} row))))

(defn- rollup-row
  "One usage fact as its rollup key and its numbers, banded by SIZES."
  [ev sizes]
  (def p (or (ev "payload") {}))
  (def input (num (p "input-tokens")))
  (def cached (num (p "cached-input-tokens")))
  (def write (num (p "cache-write-tokens")))
  (def cost (when (= true (p "cost_known")) (num-or-nil (p "cost_usd"))))
  [[(bucket-of (text (ev "occurred_at"))) (or (ev "session_id") "") (text (p "model")) (text (p "provider"))
    (if (= true (p "voided")) 1 0) (if cost 1 0) (band-of sizes (+ input cached write))
    (if (= "side_call.usage" (ev "type")) 1 0)]
   {:rounds 1 :input input :cached cached :write write :output (num (p "output-tokens")) :cost cost}])

(defn- span! [turn fields]
  (def s (ensure (state :spans) turn |@{:turn turn}))
  (eachp [k v] fields
    (if (= k :started-at)
      (unless (s :started-at) (put s k v))
      (put s k v))))

(defn- line-fits?
  "Whether the journal line L holds what the tables' readers take from one
  of its kind."
  [l]
  (defn every [ok & ks] (all |(ok (l $)) ks))
  (defn or-none [ok] |(or (nil? $) (ok $)))
  (def key (get l "key"))
  (and (dictionary? l) ((or-none number?) (l "pos"))
       (case (l "t")
         "schema" (and (= schema-version (l "version")) (indexed? (l "sizes")) (all number? (l "sizes")))
         "rollup" (and (indexed? key) (= 8 (length key)) (all string? (slice key 0 4)) (all number? (slice key 4))
                       (every number? "rounds" "input" "cached" "write" "output") (every (or-none number?) "cost"))
         "timing" (and (every (or-none string?) "occurred_at") (every (or-none number?) "ttft" "streamed"))
         "span" (and (every string? "turn_id") (every (or-none string?) "session_id" "started_at" "ended_at" "kind"))
         "model" (and (every string? "provider" "model" "turn_id" "session_id") (every number? "pos"))
         "attempt" (every (or-none string?) "occurred_at")
         "through" (every number? "pos")
         true)))

(defn- apply-line
  "One journal line into the tables."
  [l]
  (case (l "t")
    "rollup" (add-rollup! (tuple ;(l "key"))
                          {:rounds (l "rounds") :input (l "input") :cached (l "cached") :write (l "write")
                           :output (l "output") :cost (l "cost")})
    "timing" (array/push (state :timings) {:at (l "occurred_at") :pos (l "log_position") :model (l "model")
                                           :provider (l "provider") :ttft (l "ttft") :streamed (l "streamed")})
    "span" (span! (l "turn_id") (tabseq [[jk k] :in [["session_id" :session] ["started_at" :started-at]
                                                     ["ended_at" :ended-at] ["kind" :kind] ["reflection" :reflection]]
                                         :when (not (nil? (l jk)))]
                                  k (l jk)))
    "model" (put-in state [:models (string/format "%j" [(l "provider") (l "model") (l "turn_id") (l "session_id")])]
                    {:provider (l "provider") :model (l "model") :turn (l "turn_id") :session (l "session_id") :pos (l "pos")})
    "attempt" (array/push (state :attempts) {:at (l "occurred_at") :turn (l "turn_id") :model (l "model")
                                             :provider (l "provider") :status (l "status")})
    nil)
  (when-let [p (l "pos")] (put state :through (max (state :through) p))))

(defn fold
  "Fold one fact EV into the projection, journaling each row it changes."
  [ev]
  (def q (ev "seq"))
  (def kind (ev "type"))
  (def p (or (ev "payload") {}))
  (def turn (ev "turn_id"))
  (def lines @[])
  (cond
    (index-of kind usage-kinds)
    (let [[key row] (rollup-row ev (state :sizes))]
      (array/push lines @{"t" "rollup" "key" key "rounds" 1 "input" (row :input) "cached" (row :cached)
                          "write" (row :write) "output" (row :output) "cost" (row :cost)})
      (when (and (= kind "turn.usage") turn (ev "session_id") (not= true (p "voided"))
                 (not (empty? (text (p "provider")))) (not (empty? (text (p "model")))))
        (array/push lines @{"t" "model" "provider" (p "provider") "model" (p "model") "turn_id" turn
                            "session_id" (ev "session_id")})))
    (= kind "turn.provider_request")
    (do (when turn (put-in state [:targets turn] [(text (p "model")) (text (p "provider"))]))
      (array/push lines @{"t" "timing" "occurred_at" (ev "occurred_at") "log_position" q
                          "model" (p "model") "provider" (p "provider")
                          "ttft" (num-or-nil (p "ttft-ms")) "streamed" (num-or-nil (p "stream-duration-ms"))}))
    (and (= kind "turn.started") turn)
    (array/push lines @{"t" "span" "turn_id" turn "session_id" (ev "session_id") "started_at" (ev "occurred_at")})
    (and (index-of kind store/terminal-kinds) turn)
    (array/push lines @{"t" "span" "turn_id" turn "session_id" (ev "session_id") "ended_at" (ev "occurred_at")
                        "kind" kind "reflection" (if (and (= kind "turn.completed") (= "reflection" (p "recorder"))) 1 0)}))
  # A failed attempt: retried, moved off (the fallback's from-model), or a
  # provider failure that ended the turn. One that names no model is
  # charged to the model its turn's last attempt went to.
  (when (or (index-of kind ["turn.provider_retry" "turn.provider_fallback"])
            (and (= kind "turn.failed") (string/has-prefix? "PROVIDER-" (text (p "condition-type")))))
    (def named-model (or (p "from-model") (unless (= kind "turn.provider_fallback") (p "model"))))
    (def named-provider (or (p "from-provider") (unless (= kind "turn.provider_fallback") (p "provider"))))
    (def [model prov] (if (not (empty? (text named-model))) [named-model named-provider]
                        (or (get-in state [:targets turn]) ["" ""])))
    (unless (empty? (text model))
      (array/push lines @{"t" "attempt" "occurred_at" (ev "occurred_at") "turn_id" turn
                          "model" model "provider" prov "status" (p "status")})))
  (when (and turn (index-of kind ["turn.provider_retry" "turn.provider_fallback"]))
    (def to-model (or (p "to-model") (when (= kind "turn.provider_fallback") (p "model"))))
    (when to-model (put-in state [:targets turn] [to-model (text (or (p "to-provider") (p "provider")))])))
  (each l lines
    (put l "pos" q)
    (apply-line l)
    (journal! l))
  (put state :through (max (state :through) q)))

(def- folded-kinds "The facts `fold` reads."
  [;usage-kinds "turn.provider_request" "turn.started" "turn.provider_retry" "turn.provider_fallback" ;store/terminal-kinds])

(defn- fold-past
  "Fold every fact past AFTER, a log position."
  [after]
  (store/fold-events (state :store) folded-kinds after "counting what was spent" fold)
  (put state :through (max (state :through) (store/cursor (state :store)))))

# -------------------------------------------------------- the journal

(defn journal-path [store-path] (string store-path ".usage.jsonl"))

(defn- reset-tables! []
  (put state :rollup @{}) (put state :timings @[]) (put state :spans @{}) (put state :models @{})
  (put state :attempts @[]) (put state :targets @{}) (put state :through 0) (put state :lines 0))

(defn- header [] @{"t" "schema" "version" schema-version "sizes" (state :sizes)})

(defn- rows-as-lines
  "The tables as the fewest journal lines that rebuild them."
  []
  (def out @[(header)])
  (eachp [_ r] (state :rollup)
    (array/push out @{"t" "rollup" "key" (r :key) "rounds" (r :rounds) "input" (r :input) "cached" (r :cached)
                      "write" (r :write) "output" (r :output) "cost" (r :cost)}))
  (each r (state :timings)
    (array/push out @{"t" "timing" "occurred_at" (r :at) "log_position" (r :pos) "model" (r :model)
                      "provider" (r :provider) "ttft" (r :ttft) "streamed" (r :streamed)}))
  (eachp [turn s] (state :spans)
    (array/push out @{"t" "span" "turn_id" turn "session_id" (s :session) "started_at" (s :started-at)
                      "ended_at" (s :ended-at) "kind" (s :kind) "reflection" (s :reflection)}))
  (eachp [_ m] (state :models)
    (array/push out @{"t" "model" "provider" (m :provider) "model" (m :model) "turn_id" (m :turn)
                      "session_id" (m :session) "pos" (m :pos)}))
  (each a (state :attempts)
    (array/push out @{"t" "attempt" "occurred_at" (a :at) "turn_id" (a :turn) "model" (a :model)
                      "provider" (a :provider) "status" (a :status)}))
  (array/push out @{"t" "through" "pos" (state :through)})
  out)

(defn- rewrite! []
  (def path (state :path))
  (when (state :out) (file/close (state :out)) (put state :out nil))
  (def lines (rows-as-lines))
  (util/write-atomic path (string/join (map |(string (json/encode $) "\n") lines) ""))
  (put state :lines (length lines))
  (put state :out (file/open path :ab)))

(defn derive!
  "Fold every fact in the log again, banded by SIZES, and write the journal
  whole."
  [sizes]
  (reset-tables!)
  (put state :sizes (sort (array ;sizes)))
  (def out (state :out))
  (put state :out nil)
  (fold-past 0)
  (put state :out out)
  (rewrite!))

(defn attach
  "Keep the projection of STORE (opened at STORE-PATH): replay its journal,
  fold what the log holds past it, and fold every fact appended from now on."
  [store-path st]
  (when (state :out) (file/close (state :out)) (put state :out nil))
  (reset-tables!)
  (put state :store st)
  (put state :sizes @[])
  (def path (journal-path store-path))
  (put state :path path)
  (def text (util/slurp-or path ""))
  (def lines (seq [l :in (string/split "\n" text) :when (not (empty? l))]
               (try (json/decode l) ([_] nil))))
  (def head (first lines))
  # A line torn, or written by another hand: the log says it all again.
  (if (and head (all line-fits? lines) (= "schema" (head "t")))
    (do (put state :sizes (array ;(head "sizes")))
      (each l (slice lines 1) (if (= "through" (l "t")) (put state :through (max (state :through) (l "pos"))) (apply-line l)))
      (put state :lines (length lines))
      # A journal longer than the log is another store's: derive again.
      (if (> (state :through) (store/cursor st))
        (derive! (state :sizes))
        (do (put state :out (file/open path :ab))
          (fold-past (state :through))
          # Compact a journal that grew well past its rows.
          (when (> (state :lines) (+ 1000 (* 2 (+ (length (state :rollup)) (length (state :timings))
                                                 (length (state :spans)) (length (state :models))))))
            (rewrite!)))))
    (derive! @[]))
  (store/listen st (fn [ev] (fold ev)))
  state)

(defn detach []
  (when (state :out) (file/close (state :out)) (put state :out nil))
  (put state :store nil))

# ------------------------------------------------------------- reading

(defn- session-meta [id]
  (when-let [st (state :store)] (store/session st id)))

(defn- first-prompt
  "The first line that says something of session ID's first prompt, or nil:
  what names a session no title has yet."
  [id]
  (when-let [st (state :store)] (store/first-prompt-line (store/session-events st id))))

(defn- note-session? [id]
  (when-let [s (session-meta id)] (= note-source (s "source"))))

(defn- root-of
  "The session SID's spend is charged to: a note session's parent, through
  every note between; any other session is its own."
  [sid]
  (var id sid)
  (var depth 0)
  (while (and (< depth 64) (note-session? id) (string? (get (session-meta id) "parent")))
    (set id ((session-meta id) "parent"))
    (++ depth))
  id)

(defn- asked-span? [s]
  (and (not= 1 (s :reflection)) (not (note-session? (s :session)))))

(defn- prices-of [model prov memo]
  (def k [model prov])
  (def v (ensure memo k |(or (try (catalog/price model prov) ([_] nil)) :none)))
  (unless (= v :none) v))

(defn tier-sizes-of
  "Every tier size the prices of PAIRS ([model provider]) name, ascending."
  [pairs memo]
  (sort (distinct (mapcat (fn [[m p]] (map first (or (get (prices-of m p memo) 4) []))) pairs))))

(defn band-sizes
  "The band sizes, once they bound every tier the prices of the models that
  spent since SINCE name; a size the bands lack derives the projection again."
  [since memo]
  (def since16 (string/slice since 0 (min 16 (length since))))
  (def pairs (distinct (seq [[_ r] :pairs (state :rollup) :when (>= ((r :key) 0) since16)] [((r :key) 2) ((r :key) 3)])))
  (def needed (tier-sizes-of pairs memo))
  (def have (state :sizes))
  (unless (all |(index-of $ have) needed)
    (derive! (distinct [;have ;needed])))
  (state :sizes))

(defn- new-sum [] @{:calls 0 :priced 0 :cost nil :input 0 :cached 0 :write 0 :output 0 :sessions 0
                    :ms 0 :turns 0 :failed 0 :statuses @[]})

(defn- add-round! [sum r]
  (+= (sum :calls) (r :rounds))
  (when (r :cost) (+= (sum :priced) (r :rounds)) (put sum :cost (+ (or (sum :cost) 0) (r :cost))))
  (+= (sum :input) (r :input)) (+= (sum :cached) (r :cached))
  (+= (sum :write) (r :write)) (+= (sum :output) (r :output)))

(defn sum-json
  "SUM's numbers as the usage read sends them, then MORE's keys and values."
  [sum & more]
  # The cache hit as the header and /context count it
  # (format-cache-hit-percent): reads over all the input sent, a write
  # being input the cache did not answer.
  (def sent (+ (sum :input) (sum :cached) (sum :write)))
  (def o @{"calls" (sum :calls) "unpriced" (- (sum :calls) (sum :priced)) "sessions" (sum :sessions)
           "input" (sum :input) "cached" (sum :cached) "cache_write" (sum :write) "output" (sum :output)})
  (when (pos? (sum :priced)) (put o "cost_usd" (or (sum :cost) 0)))
  (when (pos? sent) (put o "cached_share" (/ (sum :cached) sent)))
  (when (pos? (sum :ms)) (put o "ms" (sum :ms)))
  (when (pos? (sum :turns))
    (put o "turns" (sum :turns)) (put o "failed_turns" (sum :failed))
    (put o "error_rate" (/ (sum :failed) (sum :turns))))
  (each [k v] (partition 2 more) (put o k v))
  o)

(defn- ranked [tbl &opt limit]
  (def entries (sort (pairs tbl)
                     (fn [[_ a] [_ b]]
                       (def ca (or (a :cost) 0)) (def cb (or (b :cost) 0))
                       (if (= ca cb) (> (a :calls) (b :calls)) (> ca cb)))))
  (if (and limit (> (length entries) limit)) (slice entries 0 limit) entries))

(defn range-start
  "The epoch second RANGE starts at: local midnight of the first of its
  days, today counting as one -- today, 30d, all (nil), else seven."
  [range &opt now]
  (def now (or now (os/time)))
  (def days (case range "today" 1 "30d" 30 "all" nil 7))
  (when days
    (def d (os/date now true))
    (- now (d :seconds) (* 60 (d :minutes)) (* 3600 (d :hours)) (* 86400 (dec days)))))

(defn local-day
  "EPOCH's local date as YYYY-MM-DD."
  [epoch]
  (def d (os/date epoch true))
  (string/format "%04d-%02d-%02d" (d :year) (inc (d :month)) (inc (d :month-day))))

(defn iso-epoch-ms
  "The epoch millisecond an ISO-8601 UTC stamp with milliseconds names."
  [iso]
  (when-let [e (util/iso-epoch iso)]
    (+ (* 1000 e) (or (when (> (length iso) 23) (scan-number (string/slice iso 20 23))) 0))))

(defn- turn-ms [s]
  (def a (iso-epoch-ms (s :started-at)))
  (def b (iso-epoch-ms (s :ended-at)))
  (when (and a b) (- b a)))

(defn- median-at [sorted at] (get sorted at))

(defn request-waits
  "Over the requests since SINCE, the waits for a first token:
  [P50 P90 MEDIANS STREAMED], MEDIANS each model's middle wait and STREAMED
  each model's time spent writing, keyed [model provider]."
  [since]
  (def rows (filter |(>= (or ($ :at) "") since) (state :timings)))
  (def all-waits (sort (seq [r :in rows :when (r :ttft)] (r :ttft))))
  (def by-model @{})
  (each r rows
    (def k [(r :model) (r :provider)])
    (def e (ensure by-model k |@{:waits @[] :streamed nil}))
    (when (r :ttft) (array/push (e :waits) (r :ttft)))
    (when (r :streamed) (put e :streamed (+ (or (e :streamed) 0) (r :streamed)))))
  (def n (length all-waits))
  [(when (pos? n) (median-at all-waits (math/floor (/ n 2))))
   (when (pos? n) (median-at all-waits (math/floor (/ (* 9 n) 10))))
   (tabseq [[k e] :pairs by-model :when (not (empty? (e :waits)))]
     k (let [w (sort (e :waits))] (median-at w (math/floor (/ (length w) 2)))))
   (tabseq [[k e] :pairs by-model :when (e :streamed)] k (e :streamed))])

(defn- cache-saving
  "What the prompt cache saved rounds at PRICE in one band, in US dollars."
  [price band sizes input cached write]
  (def sent (if (pos? band) (inc (get sizes (dec band) 0)) 0))
  (def [in out cr cw] (let [rates (slice price 0 4)]
                        (var r rates)
                        (each t (or (get price 4) []) (when (> sent (t 0)) (set r (slice t 1 5))))
                        r))
  (def billed (/ (+ (* input in) (* cached (or cr in)) (* write (or cw in))) 1000000))
  (- (/ (* (+ input cached write) in) 1000000) billed))

(defn usage-json
  "What every session spent over RANGE: the totals, each day, each model
  with its failed attempts, each folder with its failed turns, and the
  costliest sessions."
  [range &opt now]
  (def now (or now (os/time)))
  (def start (range-start range now))
  (def since (if start (util/iso-time (* 1000 start)) ""))
  (def since16 (string/slice since 0 (min 16 (length since))))
  (def memo @{})
  (def sizes (band-sizes since memo))
  (def total (new-sum))
  (def side (new-sum))
  (def models @{})
  (def days @{})
  (def roots @{})          # root -> sum
  (def bands @{})          # [model provider band] -> [input cached write]
  (var voided 0)
  (var account 0)
  (defn sum-of [tbl k] (ensure tbl k new-sum))
  (eachp [_ r] (state :rollup)
    (def [bucket sid model prov is-voided priced band is-side] (r :key))
    (when (>= bucket since16)
      (if (= 1 is-voided)
        (+= voided (or (r :cost) 0))
        (let [root (root-of sid)]
          (add-round! total r)
          (when (= 1 is-side) (add-round! side r))
          (add-round! (sum-of models [model prov]) r)
          (when (and (= 0 priced) (= prov "nodecode")) (+= account (r :rounds)))
          (when (or (pos? (r :cached)) (pos? (r :write)))
            (def b (ensure bands [model prov band] |@[0 0 0]))
            (put b 0 (+ (b 0) (r :input))) (put b 1 (+ (b 1) (r :cached))) (put b 2 (+ (b 2) (r :write))))
          (when-let [e (util/iso-epoch bucket)] (add-round! (sum-of days (local-day e)) r))
          (add-round! (sum-of roots root) r)))))
  (put total :sessions (count |(not= "" $) (keys roots)))
  (put side :sessions (count |(not= "" $) (distinct (seq [[_ r] :pairs (state :rollup)
                                                          :let [k (r :key)]
                                                          :when (and (>= (k 0) since16) (= 0 (k 4)) (= 1 (k 7)))]
                                                      (root-of (k 1))))))
  (put total :cost (+ (or (total :cost) 0) voided))
  (when (and (zero? (total :priced)) (zero? voided)) (put total :cost nil))
  # One band's rounds bill at one tier of the price.
  (var saved 0)
  (eachp [[model prov band] [input cached write]] bands
    (when-let [price (prices-of model prov memo)]
      (+= saved (cache-saving price band sizes input cached write))))
  # The folders: each root session's spend under its folder, then the turns.
  # A side call of no session ran in none.
  (def folders @{})
  (loop [[root sum] :pairs roots :when (not= root "")]
    (def cwd (or (get (session-meta root) "cwd") ""))
    (def f (sum-of folders cwd))
    (each k [:calls :priced :input :cached :write :output] (+= (f k) (sum k)))
    (when (sum :cost) (put f :cost (+ (or (f :cost) 0) (sum :cost))))
    (++ (f :sessions)))
  (var failed 0)
  (var turns 0)
  (def timed @{})
  (eachp [_ s] (state :spans)
    (when (asked-span? s)
      # One that failed before it started, or started before the range and
      # ended in it, is a turn too: the failed are always some of them.
      (when (some |(and (s $) (>= (s $) since)) [:started-at :ended-at]) (++ turns))
      (when (and (s :kind) (s :ended-at) (>= (s :ended-at) since))
        (def f (sum-of folders (or (get (session-meta (s :session)) "cwd") "")))
        (++ (f :turns))
        (when (= "turn.failed" (s :kind)) (++ (f :failed)) (++ failed))
        (when-let [ms (turn-ms s)]
          (+= (f :ms) ms)
          (put timed (s :session) (+ (or (timed (s :session)) 0) ms))))))
  (each a (state :attempts)
    (when (>= (or (a :at) "") since)
      (array/push ((sum-of models [(a :model) (a :provider)]) :statuses) (if (nil? (a :status)) :none (a :status)))))
  # The sessions: the costliest eight, then the busiest; one that only ran turns last.
  (def ranked-sessions @{})
  (eachp [root sum] roots (unless (= root "") (put ranked-sessions root (merge sum {:sessions 1}))))
  (eachp [sid ms] timed (unless (ranked-sessions sid) (put ranked-sessions sid (merge (new-sum) {:sessions 0}))))
  (def top (slice (ranked ranked-sessions) 0 (min 8 (length ranked-sessions))))
  (def [p50 p90 medians streamed] (request-waits since))
  (def o @{"range" range
           "totals" (sum-json total "unpriced" (- (total :calls) (total :priced) account)
                              "account_calls" account "saved_usd" saved "turns" turns "failed_turns" failed)
           "side_calls" (sum-json side)
           "days" (if start
                    (seq [t :range [start (inc now) 86400] :let [day (local-day t)]]
                      (sum-json (or (days day) (new-sum)) "day" day))
                    (seq [day :in (sort (keys days))] (sum-json (days day) "day" day)))
           "models" (seq [[[model prov] sum] :in (ranked models)
                          :let [failures (sum :statuses)
                                attempts (+ (sum :calls) (length failures))
                                statuses (sort-by |(- (count (fn [x] (deep= x $)) failures)) (distinct failures))
                                wait (medians [model prov])
                                writing (or (streamed [model prov]) 0)]]
                      (def extra @["model" model "provider" prov "attempts" attempts "failed" (length failures)
                                   "error_rate" (if (pos? attempts) (/ (length failures) attempts) 0)
                                   "statuses" (seq [st :in statuses]
                                                (def so @{"count" (count |(deep= st $) failures)})
                                                (unless (= st :none) (put so "status" st))
                                                so)])
                      (when wait (array/push extra "wait_p50_ms" wait))
                      (when (and (pos? writing) (pos? (sum :output)))
                        (array/push extra "speed" (math/round (/ (sum :output) (/ writing 1000)))))
                      (sum-json sum ;extra))
           "folders" (seq [[name sum] :in (ranked folders 8)] (sum-json sum "folder" name))
           "sessions" (seq [[id sum] :in top
                            :let [m (session-meta id)]]
                        (put sum :ms (or (timed id) 0))
                        (sum-json sum "id" id "title" (or (get m "title") (first-prompt id) "") "folder" (or (get m "cwd") "")))})
  (when start (put o "from" since))
  (when p50 (put o "wait_p50_ms" p50))
  (when p90 (put o "wait_p90_ms" p90))
  o)

(defn frequent-models-json
  "Past models ranked by distinct operator turns, newest usage first on a
  tie: GET /api/gateway/models/frequent."
  []
  (def by @{})
  (eachp [_ m] (state :models)
    (def span (get-in state [:spans (m :turn)]))
    (unless (or (note-session? (m :session)) (and span (= 1 (span :reflection))))
      (def k [(m :provider) (m :model)])
      (def e (ensure by k |@{:turns @{} :pos 0}))
      (put (e :turns) (m :turn) true)
      (put e :pos (max (e :pos) (m :pos)))))
  @{"models" (seq [[[prov model] e] :in (sort (pairs by)
                                                 (fn [[_ a] [_ b]]
                                                   (def ta (length (a :turns))) (def tb (length (b :turns)))
                                                   (if (= ta tb) (> (a :pos) (b :pos)) (> ta tb))))]
               @{"provider" prov "model" model "turns" (length (e :turns))})})

# ---------------------------------------------------------- the text

(def range-words
  "The words /usage's ranges are named by, as a short form begins them."
  ["today" "7 days" "week" "30 days" "month" "all"])

(defn- range-spelled
  "The range ARGS spells whole -- seven days when empty -- or nil: the
  tabs' own words (\"7 days\") too, however spaced or run together
  (\"7days\")."
  [args]
  (case (string/replace-all " " "" (string/ascii-lower (string/trim (or args "") " \t")))
    "" "7d" "today" "today" "7d" "7d" "7" "7d" "7days" "7d" "week" "7d"
    "30d" "30d" "30" "30d" "30days" "30d" "month" "30d" "all" "all" nil))

(defn range-word
  "The range ARGS names for /usage -- seven days when empty -- or nil:
  spelled whole, or begun (`tod', `mon')."
  [args]
  (or (range-spelled args)
      (when-let [named (first (verbs/resolve-choice args range-words))]
        (range-spelled named))))

(defn range-lead
  "The range LEAD, the first words of a longer /usage line, names, or nil:
  as range-word, save a begun range of more words than LEAD (`3' of `30
  days'): the words after it are that range typed wrong (`3 days'), not
  words past a range."
  [lead]
  (or (range-spelled lead)
      (when-let [named (first (verbs/resolve-choice lead range-words))
                 _ (<= (length (string/split " " named)) (length (string/split " " (string/trim lead))))]
        (range-spelled named))))

(def range-choices
  "The ranges /usage takes, as a refusal names them."
  "/usage takes today, 7 days (week), 30 days (month) or all")

(def range-refusal
  "What /usage says to a range it does not know."
  (string "No such range: " range-choices))

(defn field
  "O's K, or nil for a JSON null or false: a usage record's field as the panels read it."
  [o k] (let [v (when (dictionary? o) (get o k))] (if (or (= v :null) (= v false)) nil v)))

(defn ms-text
  "MS as a wait reads: milliseconds, seconds to a tenth, then util/duration-text
  (its units against the number, as `12s' is)."
  [ms]
  (cond (not (number? ms)) "-"
        (< ms 1000) (string (math/round ms) "ms")
        (< ms 10000) (string/format "%.1fs" (/ ms 1000))
        (util/duration-text (/ ms 1000))))


(defn folder-tail
  "DIR's last N (two unless said) segments: what tells one project from another."
  [dir &opt n]
  (def parts (filter |(not (empty? $)) (string/split "/" (or dir ""))))
  (if (empty? parts) "-" (string/join (slice parts (max 0 (- (length parts) (or n 2)))) "/")))

(defn folder-tails
  "DIRS' tails, each as short as folder-tail's and longer only where two
  would read alike (`tui/home/work', `r8/home/work')."
  [dirs]
  (def n (array/new-filled (length dirs) 2))
  (var labels (seq [[i d] :pairs dirs] (folder-tail d (n i))))
  (var grew true)
  (while grew
    (set grew false)
    # A label two different folders share grows; one folder twice stays.
    (def owners @{})
    (eachp [i d] dirs (put owners (labels i) (put (or (owners (labels i)) @{}) d true)))
    (eachp [i d] dirs
      (when (and (> (length (owners (labels i))) 1) (< (n i) (length (string/split "/" (or d "")))))
        (++ (n i))
        (set grew true)))
    (set labels (seq [[i d] :pairs dirs] (folder-tail d (n i)))))
  labels)

(defn counted [n word] (string (util/grouped n) " " word (if (= n 1) "" "s")))

(defn range-phrase [range]
  (case range "today" "today" "30d" "these 30 days" "all" "all told" "these 7 days"))

(defn nothing-ran?
  "Whether the usage read counts no model call and no session in its range."
  [usage]
  (def totals (field usage "totals"))
  (and (zero? (or (field totals "calls") 0)) (zero? (or (field totals "sessions") 0))
       (empty? (or (field usage "sessions") []))))

(defn headline
  "The sentence the usage read leads with: the range, the spend or the
  calls, and the sessions; a range nothing ran in said so, no counts of
  nothing."
  [usage]
  (def totals (field usage "totals"))
  (def cost (field totals "cost_usd"))
  (def range (field usage "range"))
  (if (nothing-ran? usage)
    (case range "today" "Nothing ran today." "all" "Nothing has run yet."
      (string "Nothing ran in " (range-phrase range) "."))
    (string (util/capitalized (range-phrase range)) ", "
            (if cost (format/usd-text cost) (counted (or (field totals "calls") 0) "model call"))
            " across " (counted (or (field totals "sessions") 0) "session") ".")))

(defn since-text
  "The first local day USAGE counts, as Sep 20, or nil for everything."
  [usage]
  (when-let [e (util/iso-epoch (field usage "from"))]
    (def d (os/date e true))
    (string (util/month-names (d :month)) " " (inc (d :month-day)))))

(defn- sentence-facts
  "What follows the headline, each [what sentence], the sentence nil where
  it would say nothing: :calls, :side, :cache-saved or :cache-share,
  :account, :unpriced, :failed."
  [usage]
  (def totals (field usage "totals"))
  (def cost (field totals "cost_usd"))
  (def calls (or (field totals "calls") 0))
  (def unpriced (or (field totals "unpriced") 0))
  (def saved (field totals "saved_usd"))
  (def turns (or (field totals "turns") 0))
  (def side (field usage "side_calls"))
  (def side-count (or (field side "calls") 0))
  (def acct (or (field totals "account_calls") 0))
  [[:calls (when cost (string (counted calls "model call") "."))]
   [:side (when (and (number? side-count) (pos? side-count))
            (string (if (= side-count 1) "1 call was" (string (util/grouped side-count) " calls were"))
                    " side work (a /btw answer, a session's title, a note or a cache refresh)"
                    (if (number? (field side "cost_usd")) (string ", " (format/usd-text (field side "cost_usd"))) "") "."))]
   (cond (and (number? saved) (> saved 0.005))
         [:cache-saved (string "Reusing the prompt from cache saved about " (format/usd-text saved) ".")]
         (and (number? saved) (< saved -0.005))
         [:cache-saved (string "Writing the prompt to cache cost about " (format/usd-text (- saved)) " more than reading it back saved.")]
         [:cache-share (when (field totals "cached_share")
                         (string "The cache answered " (format/share-percent (field totals "cached_share")) " of prompt reads."))])
   [:account (when (pos? acct)
               (string (if (= acct 1) "1 call ran" (string (util/grouped acct) " calls ran"))
                       " on your nodecode.ai account, paid in its plan's requests or its credit."))]
   [:unpriced (when (pos? unpriced)
                (string (if (= unpriced 1) "1 call has" (string (util/grouped unpriced) " calls have"))
                        " no price" (if cost ", so the spend is a floor" "") "."))]
   [:failed (let [failed (or (field totals "failed_turns") 0)]
              (when (and (pos? turns) (pos? failed))
                (string (util/grouped failed) " of " (counted turns "turn") " failed.")))]])

(registry/defl sentences
  "What follows the headline: the calls, the cache, the unpriced calls, the
  failed turns -- each only when it says something."
  [usage]
  (seq [[_ s] :in (sentence-facts usage) :when s] s))

(defn sentences-past-totals
  "The sentences that say what the totals' rows (spend, calls, sessions,
  cache hit, failed turns) do not: the side work, what the cache saved or
  cost, the account's calls."
  [usage]
  (seq [[what s] :in (sentence-facts usage) :when (and s (index-of what [:side :cache-saved :account]))] s))

# Measured in columns, not bytes: an accented or CJK name keeps its row's
# columns in line, and a cut never splits a character.  term/width's
# measure, not ui/text's: this module rides the eager image, ui/text the
# TUI's pack.
(defn- cut-at
  "The byte offset where S's first BUDGET columns end, and S's columns."
  [s budget]
  (var w 0) (var i 0) (var cut nil)
  (while (< i (length s))
    (def [cw len] (width/glyph-at s i))
    (+= w cw)
    (when (and (nil? cut) (> w budget)) (set cut i))
    (+= i (max 1 len)))
  [cut w])

(defn- columns [s] ((cut-at s math/int-max) 1))

(defn- clip [s width]
  (def s (string (or s "")))
  (def [cut _] (cut-at s width))
  (if (nil? cut) s (string (string/slice s 0 (or ((cut-at s (dec width)) 0) (length s))) "…")))

(defn- pad [s width &opt right]
  (def s (string s))
  (def gap (string/repeat " " (max 0 (- width (columns s)))))
  (if right (string gap s) (string s gap)))

(registry/defl report-text
  "USAGE, the usage read, as the lines a text surface prints: the
  sentence and its tables."
  [usage]
  (def out @"")
  (def took |(if (and (number? $) (pos? $)) (ms-text $) "-"))
  (def cost (field (field usage "totals") "cost_usd"))
  (buffer/push out "Usage · " (range-phrase (field usage "range"))
               (if-let [s (since-text usage)] (string " (since " s ")") "") " · API-equivalent prices\n")
  (buffer/push out (headline usage) "\n" (string/join (sentences usage) " ") "\n")
  (when (field usage "wait_p50_ms")
    (buffer/push out "First word " (ms-text (field usage "wait_p50_ms")) " typical (TTFT p50), "
                 (ms-text (field usage "wait_p90_ms")) " at p90.\n"))
  (def models (or (field usage "models") []))
  (unless (empty? models)
    (buffer/push out "\n" (pad "model" 32) " " (pad "calls" 8 true) " " (pad "cache" 6 true) " " (pad "spend" 9 true) "\n")
    (each m (slice models 0 (min 6 (length models)))
      (buffer/push out (pad (clip (field m "model") 32) 32) " " (pad (util/grouped (or (field m "calls") 0)) 8 true) " "
                   (pad (format/share-percent (field m "cached_share")) 6 true) " " (pad (format/usd-text (field m "cost_usd")) 9 true) "\n")))
  (def rows (or (field usage "sessions") []))
  (unless (empty? rows)
    (buffer/push out "\n" (if cost "costliest sessions" "busiest sessions") "\n")
    (each r (slice rows 0 (min 5 (length rows)))
      (def title (field r "title"))
      (buffer/push out (pad (clip (if (and title (not (empty? title))) title (field r "id")) 32) 32) " "
                   (pad (clip (folder-tail (field r "folder")) 16) 16) " " (pad (took (field r "ms")) 8 true) " "
                   (pad (if (field r "cost_usd") (format/usd-text (field r "cost_usd")) (string (util/grouped (or (field r "calls") 0)) " calls")) 9 true)
                   "\n")))
  (def folders (or (field usage "folders") []))
  (unless (empty? folders)
    (buffer/push out "\n" (pad "folder" 32) " " (pad "sessions" 16 true) " " (pad "time" 8 true) " " (pad "spend" 9 true) "\n")
    (each f (slice folders 0 (min 5 (length folders)))
      (buffer/push out (pad (clip (folder-tail (field f "folder")) 32) 32) " " (pad (util/grouped (or (field f "sessions") 0)) 16 true) " "
                   (pad (took (field f "ms")) 8 true) " " (pad (format/usd-text (field f "cost_usd")) 9 true) "\n")))
  (string out))

(defn headless-usage
  "The /usage answer as text: the usage read over the range ARGS names."
  [args]
  (if-let [r (range-word args)]
    (string/trimr (report-text (usage-json r)) "\n")
    range-refusal))
