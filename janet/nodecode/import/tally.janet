# tally.janet -- which models a home ran, how much, and how lately.
#
# SPDX-License-Identifier: MIT
#
# A home's config names the model it is set to; what it ran is in its
# ledgers, and on a working box the two part ways.  The default model an
# import sets is the one the operator ran.  Two shapes hold every record:
#
#   a daily ledger   a JSON array of days, each a date beside a map of
#                    model -> tokens (Claude Code's stats-cache.json)
#   a session table  a sqlite table of threads or sessions, each a model (or
#                    a JSON object naming its provider too), token counts, a
#                    time and maybe the reasoning effort (Codex, OpenCode,
#                    Hermes)
#
# A model's score is its share of the home's tokens on each day it ran,
# halved for every `half-life` days back; only the last `days` count.

(import ../util)
(import ../json)
(import ./text)
(import ./shape)
(import ./catalog)
(import ./worlds)
(import ./sqlite)
(import ./transcripts)

(def days "How many days back a world's use counts." 90)
(def half-life "The days over which a day of use comes to count half as much." 14)

(var *now* "The time a tally is read at, seconds since 1970; nil for now (a test sets it)." nil)
(defn now [] (or *now* (text/now-seconds)))

# --- the daily ledger ----------------------------------------------------------

(defn day-seconds
  "A `YYYY-MM-DD' date as the seconds since 1970 of its noon UTC, or nil."
  [s]
  (when-let [m (and (string? s) (peg/match ~(* (<- (4 :d)) "-" (<- (2 :d)) "-" (<- (2 :d)) -1) s))]
    (def [y mo d] (map scan-number m))
    (when (and (<= 1 mo 12) (<= 1 d 31))
      (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours 12 :minutes 0 :seconds 0}))))

(defn ledger-rows
  "The [SECONDS PROVIDER MODEL TOKENS EFFORT] rows of a daily ledger OBJECT."
  [object]
  (def rows @[])
  (when (dictionary? object)
    (each k (shape/sorted-keys object)
      (def ds (object k))
      (when (indexed? ds)
        (each day ds
          (when-let [at (and (dictionary? day) (day-seconds (day "date")))]
            (each ck (shape/sorted-keys day)
              (def counts (day ck))
              (when (and (dictionary? counts) (all number? (values counts)))
                (each model (shape/sorted-keys counts)
                  (array/push rows [at nil model (counts model) nil])))))))))
  rows)

# --- the session table ----------------------------------------------------------

(defn json-effort
  "The reasoning effort a row's JSON TEXT names, or nil."
  [s]
  (def o (when (and (string? s) (string/has-prefix? "{" s)) (try (json/decode s) ([_] nil))))
  (when (dictionary? o)
    (def index (shape/object-index o))
    (or (shape/text-of index "effort" "reasoningEffort" "variant")
        (some |(when (dictionary? (o $)) (shape/text-of (shape/object-index (o $)) "effort" "reasoningEffort"))
              (shape/sorted-keys o)))))

(defn row-model
  "[MODEL PROVIDER EFFORT]: a row's model TEXT beside its PROVIDER, or the
  JSON object OpenCode keeps there."
  [s provider]
  (if (and (string? s) (string/has-prefix? "{" s))
    (let [index (shape/object-index (try (json/decode s) ([_] nil)))]
      [(shape/text-of index "id" "modelID" "model")
       (or (shape/text-of index "providerID" "provider") provider)
       (json-effort s)])
    [s provider nil]))

(defn table-rows
  "The [SECONDS PROVIDER MODEL TOKENS EFFORT] rows after SINCE of the sqlite
  store at PATH: its threads or sessions table, when it has a model, a time
  and a token count."
  [path since]
  (def tables (sqlite/tables path))
  (var out @[])
  (each table ["threads" "sessions" "session"]
    (when-let [t (find |(= table (string/ascii-lower $)) tables)]
      (def cols (sqlite/columns path t))
      (def names (map first cols))
      (def model (transcripts/column-like names "model" "model_id"))
      (def provider (transcripts/column-like names "model_provider" "billing_provider" "provider" "provider_id"))
      (def at (transcripts/column-like names "updated_at" "time_updated" "started_at" "created_at" "time_created"))
      (def effort (transcripts/column-like names "reasoning_effort" "effort"))
      (def settings (transcripts/column-like names "model_config" "config"))
      (def tokens (seq [[n ty] :in cols
                        :when (and (string/find "token" (shape/normalize-key n))
                                   (index-of (string/ascii-upper (or ty "")) ["INTEGER" "INT" "REAL"]))]
                    n))
      (when (and model at (not (empty? tokens)))
        (def q sqlite/quoted)
        (def newest (get-in (sqlite/query path (string "select max(" (q at) ") from " (q t))) [0 0]))
        # OpenCode's times are milliseconds
        (def scale (if (and (number? newest) (> newest 1e11)) 1000 1))
        (def rows (sqlite/query path
                                (string "select " (if provider (q provider) "NULL") ", " (q model) ", "
                                        (string/join (map |(string "coalesce(" (q $) ", 0)") tokens) " + ") ", "
                                        (q at) ", " (if effort (q effort) "NULL") ", " (if settings (q settings) "NULL")
                                        " from " (q t) " where " (q at) " > ?")
                                (* since scale)))
        (set out
             (seq [[ptext mtext used stamp etext stext] :in rows
                   :let [[name named rung] (row-model mtext ptext)
                         ran (or (and (string? etext) (not (empty? etext)) etext) rung (json-effort stext))]
                   :when (and (string? name) (number? stamp))]
               [(/ stamp scale) (catalog/provider-id-text named) name used (when ran (string/ascii-lower ran))]))
        (break))))
  out)

# --- the score -------------------------------------------------------------------

(defn tally-scores
  "ROWS as one table per provider and model -- :provider :model :score
  :tokens :days :last, and the :effort most of its tokens ran at -- the
  highest score first. A row out of the window or of no tokens counts nothing."
  [rows]
  (def t (now))
  (def since (- t (* days 86400)))
  (def day-totals @{})
  (def kept (seq [row :in rows
                  :let [[at _ model tokens] row]
                  :when (and (number? tokens) (> tokens 0) (<= since at (+ t 86400)) (string? model) (not (empty? model)))]
              (def day (math/floor (/ at 86400)))
              (put day-totals day (+ (get day-totals day 0) tokens))
              row))
  (def models @{})
  (def order @[])
  (each [at provider model tokens effort] kept
    (def day (math/floor (/ at 86400)))
    (def k [provider model])
    (unless (models k)
      (array/push order k)
      (put models k @{:provider provider :model model :score 0 :tokens 0 :days @{} :last 0 :effort @{}}))
    (def e (models k))
    (put e :score (+ (e :score) (* (/ tokens (day-totals day)) (math/pow 0.5 (/ (max 0 (- t at)) 86400 half-life)))))
    (put e :tokens (+ (e :tokens) tokens))
    (put (e :days) day true)
    (put e :last (max (e :last) at))
    (when effort (put (e :effort) effort (+ (get (e :effort) effort 0) tokens))))
  (def out (seq [k :in order :let [e (models k)]]
             (put e :days (length (e :days)))
             (put e :effort (get (first (sort-by |(- ($ 1)) (sort (pairs (e :effort))))) 0))
             e))
  (map last (sort (seq [[i e] :in (pairs out)] [(- (e :score)) i e]))))

# --- a home's tally ----------------------------------------------------------------

(defn- glob-match? [pattern name]
  (def star (string/find "*" pattern))
  (if star
    (and (string/has-prefix? (string/slice pattern 0 star) name)
         (string/has-suffix? (string/slice pattern (inc star)) name)
         (>= (length name) (dec (length pattern))))
    (= pattern name)))

(defn newest-match
  "The newest file PATTERN, relative to the agent home and maybe wild in its
  last part (`.codex/state_*.sqlite'), names, or nil."
  [pattern]
  (def full (worlds/agent-home-path pattern))
  (def dir (util/dirname full))
  (def base (util/basename full))
  (def found (seq [n :in (util/list-dir dir) :when (glob-match? base n)
                   :let [p (util/path-join dir n)] :when (util/file? p)]
               p))
  (get (sort-by |(- (or (os/stat $ :modified) 0)) found) 0))

(defn tally-facts
  "[FACTS NOTES]: the :tally facts the stores HOME's world records use in
  yield, and a note for each store that would not read."
  [home]
  (def facts @[])
  (def notes @[])
  (when-let [world (home :world)]
    (each pattern (world :tally)
      (when-let [path (newest-match pattern)]
        (def source (string/slice path (length (worlds/agent-home-path ""))))
        (try
          (each e (tally-scores
                    (if (index-of (string/ascii-lower (or (last (string/split "." path)) "")) ["db" "sqlite" "sqlite3"])
                      (table-rows path (- (now) (* days 86400)))
                      (ledger-rows (json/decode (slurp path)))))
            (array/push facts (shape/make-fact :tally (string (if (e :provider) (string (e :provider) "/") "") (e :model))
                                               (world :name) source e)))
          ([err] (array/push notes (string source ": " (text/error-text err))))))))
  [facts notes])
