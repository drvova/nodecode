# cache-warming.janet -- a prompt cache kept alive while its session waits.
#
# SPDX-License-Identifier: MIT
#
# A request that places cache_control breakpoints writes its prompt into the
# provider's cache for that marker's lifetime: five minutes, or an hour.
# Every read refreshes the entry; nothing else does. A session that waits
# past the lifetime -- an operator reading the answer, a tool that runs for
# ten minutes -- sends its next round into an expired entry, and the whole
# prompt is written again at the write price.
#
# So each round that went out with breakpoints arms one warmer for its
# session. At nine tenths of the lifetime the warmer sends the round's own
# request again, byte for byte, with max_tokens 1: the provider reads the
# cached prefix, which refreshes it, and answers one token. The next round
# replaces the warmer, so a session never holds more than one. The lifetime
# runs from when the request went out, not from when its answer ended.
#
# A refresh is sent only when it pays: its price is a cache read of the
# prompt and one output token, against the write the next round saves,
# weighed by how likely that round is to come before the entry expires --
# certain while the turn that sent the request is still open, 0.15 once it
# settled. Warming stops 60 minutes after the round while the turn is open,
# 30 after it settled, when the session moved to another model, when a
# refresh fails, and when the expected saving drops under five cents. A
# round in flight reads the prefix itself, so a warmer that comes due then
# waits. The price is the models.dev catalog's (catalog.janet): without
# one, a warmer that comes due stands down as unprofitable.
#
# What a refresh cost is a side_call.usage fact of its session, purpose
# cache_warming. What the warmers met is counted in `stats`, and a refresh
# that fails says so on stderr. Port of upstream's
# src/engine/cache-warming.lisp; config key cache_warming.mode.

(import ./util)
(import ./config)
(import ./http)
(import ./store)
(import ./organism)
(import ./catalog)
(import ./provider)
(import ./registry)

(def modes "cache_warming.mode's choices: idle warms while a turn runs a tool
  and after it ends; streaming only while the turn is still open; off never."
  ["idle" "streaming" "off"])

(def delay-fraction "How far into the entry's lifetime a refresh is sent." 0.9)
(def margin-seconds "The least time a refresh leaves before the entry would expire." 10)
(def max-age-seconds "How long after its round a warmer keeps refreshing, by phase." {:streaming 3600 :idle 1800})
(def continuation "The chance, by phase, that the next round comes before the entry expires." {:streaming 1 :idle 0.15})
(def minimum-saving "US dollars a refresh must be expected to save to be sent." 0.05)
(def wait-seconds "How soon a warmer that came due while a round was on the wire looks again." 30)

(def warmers "Session id -> its armed warmer." @{})
(def rounds-in-flight "Session id -> how many of its provider rounds are on the wire." @{})

# ---------------------------------------------------- what the warmers met

(def tally "Outcome keyword -> how many times this process's warmers met it." @{})
(var last-failure "The newest refresh that failed, or nil." nil)

(defn- count-outcome [outcome] (put tally outcome (inc (get tally outcome 0))))

(defn stats
  "What this process's warmers met: {:counts [[outcome n] ...] :last-failure},
  most frequent first. Arming reads :armed or :unarmed-*, a warmer that came
  due :refreshed, :waited, :failed or the :stop-* that ended it."
  []
  {:counts (sort-by |(- ($ 1)) (pairs tally)) :last-failure last-failure})

# ------------------------------------------------------------- the request

(defn cache-control-ttls
  "The lifetime in seconds of every cache_control marker in the request
  BODY: 3600 for a marker whose ttl is 1h, 300 for any other. A scan, no
  parse."
  [body]
  (seq [start :in (string/find-all `"cache_control"` body)]
    (def close (or (string/find "}" body start) (length body)))
    (def one-hour (string/find `"1h"` body start))
    (if (and one-hour (< one-hour close)) 3600 300)))

(defn- string-end
  "The index of the quote that closes the JSON string whose text begins at START."
  [body start]
  (var escaped false)
  (var found nil)
  (var i start)
  (while (and (nil? found) (< i (length body)))
    (def b (body i))
    (cond escaped (set escaped false)
          (= b 92) (set escaped true)
          (= b 34) (set found i))
    (++ i))
  (or found (length body)))

(defn top-level-value-span
  "[start end]: the bytes of KEY's value in the JSON object BODY, KEY a
  member of the object itself, never of one nested in it; nil when it has
  none."
  [body key]
  (var depth 0)
  (var in-string false)
  (var escaped false)
  (var string-start 0)
  (var pending nil)
  (var found nil)
  (var i 0)
  (def n (length body))
  (while (and (nil? found) (< i n))
    (def c (body i))
    (if in-string
      (cond escaped (set escaped false)
            (= c 92) (set escaped true)
            (= c 34) (do (set in-string false)
                       (when (= depth 1) (set pending (string/slice body (inc string-start) i)))))
      (case c
        34 (do (set in-string true) (set string-start i))
        123 (do (++ depth) (set pending nil))
        91 (do (++ depth) (set pending nil))
        125 (do (-- depth) (set pending nil))
        93 (do (-- depth) (set pending nil))
        44 (set pending nil)
        58 (do
             (when (and (= depth 1) (= pending key))
               (var start (inc i))
               (while (and (< start n) (index-of (body start) [32 9 10 13])) (++ start))
               (when (< start n)
                 (def end (if (= 34 (body start))
                            (inc (string-end body (inc start)))
                            (do (var e start)
                              (while (and (< e n) (not (index-of (body e) [44 125 32 9 10 13]))) (++ e))
                              e)))
                 (set found [start end])))
             (set pending nil))
        nil))
    (++ i))
  found)

(defn- budget-thinking?
  "Whether BODY thinks on a token budget: such a request cannot be repeated
  with one output token, since the budget must stay under max_tokens."
  [body]
  (when-let [[start] (top-level-value-span body "thinking")]
    (def close (or (string/find "}" body start) start))
    (def budget (string/find `"budget_tokens"` body start))
    (truthy? (and budget (< budget close)))))

(defn warming-request
  "BODY with max_tokens 1, everything else byte for byte, or nil when a
  refresh cannot repeat it: no cache_control marker, no top-level
  max_tokens, or thinking on a token budget."
  [body]
  (when (and (not (empty? (cache-control-ttls body))) (not (budget-thinking? body)))
    (when-let [[start end] (top-level-value-span body "max_tokens")]
      (string (string/slice body 0 start) "1" (string/slice body end)))))

# --------------------------------------------------------------- the policy

(defn mode
  "The config's cache_warming.mode: \"idle\", \"streaming\" or \"off\"."
  []
  (def m (try (config/get-in ["cache_warming" "mode"]) ([_] nil)))
  (if (index-of m modes) m "idle"))

(defn delay-for
  "Seconds from now that a cache entry living TTL seconds, read AGE seconds
  ago, is refreshed, or nil when what it has left is too brief to."
  [ttl &opt age]
  (def age (or age 0))
  (when (> (- ttl age) margin-seconds)
    (max 1 (math/floor (- (min (* ttl delay-fraction) (- ttl margin-seconds)) age)))))

(defn saving
  "The US dollars a refresh of a PROMPT-TOKENS prompt is expected to save in
  PHASE under PRICE (catalog/price): the write the next round avoids,
  weighed by the chance it comes in time, less the refresh's own read and
  output token. Nil without a price or a prompt."
  [price prompt-tokens phase]
  (when (and price (pos? (or prompt-tokens 0)))
    (def read (catalog/round-cost price :cached-input-tokens prompt-tokens))
    (def write (catalog/round-cost price :cache-write-tokens prompt-tokens))
    (def refresh (catalog/round-cost price :cached-input-tokens prompt-tokens :output-tokens 1))
    (- (* (continuation phase) (max 0 (- write read))) refresh)))

# ----------------------------------------------------------------- arming

(var- fire nil)

(defn disarm
  "Take SID's warmer down -- only WARMER, when given and still the
  session's -- its timer stopped."
  [sid &opt warmer]
  (def armed (warmers sid))
  (when (and armed (or (nil? warmer) (= armed warmer)))
    # A pending timer is stopped; one already firing finishes its refresh,
    # and finds itself no longer the session's.
    (when-let [timer (armed :timer)]
      (when (and (not (armed :firing)) (not= timer (fiber/current))
                 (index-of (fiber/status timer) [:pending :suspended :new]))
        (ev/cancel timer :disarmed)))
    (put warmers sid nil)))

(defn- schedule [w seconds]
  (put w :delay seconds)
  (put w :firing false)
  (put w :timer (ev/go (fn []
                         (when (try (do (ev/sleep seconds) true) ([_] false))
                           (put w :firing true)
                           (fire w))))))

(registry/defl arm-cache-warming
  "After a round's request went out and answered: arm SESSION-ID's warmer to
  repeat REQUEST ({:url :headers :body}, DIALECT's) before its cache entry
  expires, replacing the one an earlier round armed. SENT-AT is the
  monotonic time the request went out. OPEN? answers whether the round's
  turn is still open, SELECTION the session's [provider model] now. A
  request that placed no breakpoint, cannot be repeated, or whose round
  outlived its entry leaves the session unarmed. Returns the warmer or nil."
  [&named session-id open? selection request dialect usage provider model sent-at]
  (when session-id
    (def body (when (and request usage) (warming-request (string (request :body)))))
    (def ttl (when body (min ;(cache-control-ttls (string (request :body))))))
    (def prompt-tokens (when usage (+ (or (usage "input_tokens") 0) (or (usage "cache_read") 0)
                               (or (usage "cache_write") 0))))
    (def age (if sent-at (max 0 (- (util/monotonic) sent-at)) 0))
    (def due (when ttl (delay-for ttl age)))
    (disarm session-id)
    (if (and body due (pos? prompt-tokens))
      (let [now (os/time)
            w @{:session-id session-id :open? open? :selection selection
                :selected (try (selection) ([_] nil))
                :request request :dialect dialect :body body
                :provider provider :model model :ttl ttl :prompt-tokens prompt-tokens
                :armed-at now :refreshed-at now :refreshes 0}]
        (count-outcome :armed)
        (put warmers session-id w)
        (schedule w due)
        w)
      (do
        (count-outcome (cond (nil? request) :unarmed-no-request
                             (not (and usage (pos? prompt-tokens))) :unarmed-no-usage
                             (nil? body) :unarmed-unrepeatable
                             :unarmed-outlived))
        nil))))

(defn with-round-in-flight
  "Run F counted as one of SID's rounds on the wire: a warmer that comes due
  meanwhile waits, since the round reads the cached prefix itself."
  [sid f]
  (if (nil? sid) (f)
    (do
      (put rounds-in-flight sid (inc (get rounds-in-flight sid 0)))
      (defer (let [left (dec (get rounds-in-flight sid 1))]
               (put rounds-in-flight sid (when (pos? left) left)))
        (f)))))

# ------------------------------------------------------------------ firing

(defn phase
  ":streaming while the turn that sent W's round is still open, else :idle."
  [w]
  (if (try ((w :open?)) ([_] false)) :streaming :idle))

(defn- moved?
  "Whether W's session picked a model since its round went out: one that is
  neither the round's own nor the pick it had then."
  [w]
  (def now (try ((w :selection)) ([_] nil)))
  (def [p m] (or now [nil nil]))
  (and m
       (not (and (= p (w :provider)) (= m (w :model))))
       (not (deep= [p m] (w :selected)))))

(defn verdict
  "What W does now: [action phase saving reason], action :warm, :wait (a
  round is on the wire) or :stop, reason a :stop's cause -- :stop-off,
  :stop-settled (streaming mode, the turn ended), :stop-aged, :stop-moved
  or :stop-unprofitable."
  [w &opt now]
  (def now (or now (os/time)))
  (def ph (phase w))
  (def m (mode))
  (def s (saving (try (catalog/price (w :model) (w :provider)) ([_] nil)) (w :prompt-tokens) ph))
  (def in-flight (pos? (get rounds-in-flight (w :session-id) 0)))
  (def reason
    (cond (= m "off") :stop-off
          (and (= m "streaming") (= ph :idle)) :stop-settled
          (> (- now (w :armed-at)) (max-age-seconds ph)) :stop-aged
          in-flight nil
          (moved? w) :stop-moved
          (or (nil? s) (< s minimum-saving)) :stop-unprofitable))
  [(cond reason :stop in-flight :wait :warm) ph s reason])

(defn- record-side-call
  "W's refresh as a side_call.usage fact of its session, purpose cache_warming."
  [w usage finish-reason]
  (when (organism/state :store)
    (try
      (let [counts @{"input-tokens" (usage "input_tokens") "output-tokens" (usage "output_tokens")
                     "cached-input-tokens" (usage "cache_read") "cache-write-tokens" (usage "cache_write")
                     "total-tokens" (+ (or (usage "input_tokens") 0) (or (usage "output_tokens") 0)
                                       (or (usage "cache_read") 0) (or (usage "cache_write") 0))}
            cost (catalog/round-cost (catalog/price (w :model) (w :provider))
                                     :input-tokens (usage "input_tokens") :output-tokens (usage "output_tokens")
                                     :cached-input-tokens (usage "cache_read")
                                     :cache-write-tokens (usage "cache_write"))
            payload (merge @{"purpose" "cache_warming" "model" (or (w :model) "") "provider" (or (w :provider) "")
                             "cost_known" (truthy? cost)}
                           (if cost {"cost_usd" cost} {})
                           (if finish-reason {"finish-reason" finish-reason} {})
                           counts)]
        (store/append (organism/store) (w :session-id) "side_call.usage" payload))
      ([e] (eprint ";; side call: its usage went unrecorded (" e ")")))))

(defn refresh
  "Send W's request once, max_tokens 1, and record what it cost. Returns
  [usage finish-reason]."
  [w]
  (def d (or (provider/dialects (w :dialect))
             (error {:provider-error (string "unknown dialect " (w :dialect))})))
  (def folder ((d :folder) (fn [_])))
  (def resp (ev/with-deadline 300
              (http/stream-sse (merge (w :request) {:body (w :body)}) (folder :on-event))))
  (unless (<= 200 (resp :status) 299)
    (error {:provider-error (string "HTTP " (resp :status) ": " (or (resp :body) "")) :status (resp :status)}))
  (def r ((folder :result)))
  (def usage (or (r "usage") {}))
  (record-side-call w usage (r "stop_reason"))
  [usage (r "stop_reason")])

(defn failure-text
  "E as the log reads a failed refresh: a provider's refusal by its status
  and its own words, clipped; anything else by its type."
  [e]
  (if (and (dictionary? e) (e :provider-error))
    (string "provider-error" (if (e :status) (string " " (e :status)) "") ": "
            (util/truncate (string/replace-all "\n" " " (string (e :provider-error))) 200))
    (string (type e))))

(defn- failed [w e]
  # Not retried: the next real round arms again.
  (try
    (let [text (failure-text e)]
      (count-outcome :failed)
      (set last-failure {:at (os/time) :session-id (w :session-id)
                         :provider (w :provider) :model (w :model) :error text})
      (eprint ";; cache warming: the refresh of session " (w :session-id) " on " (w :provider) "/" (w :model)
              " failed, its warmer stands down until the next round (" text ")"))
    ([_] nil))
  (disarm (w :session-id) w))

(set fire
  (fn [w]
    (def sid (w :session-id))
    (try
      (when (= w (warmers sid))
        (def [action ph _ reason] (verdict w))
        (case action
          :stop (do (count-outcome reason) (disarm sid w))
          # The round on the wire reads the prefix itself; look again soon.
          :wait (do (count-outcome :waited)
                  (schedule w (min wait-seconds (or (delay-for (w :ttl)) wait-seconds))))
          :warm (let [started (util/monotonic)]
                  (refresh w)
                  (count-outcome :refreshed)
                  (put w :refreshes (inc (w :refreshes)))
                  (put w :refreshed-at (os/time))
                  # the refresh read the entry as it went out, not as it ended
                  (def next (delay-for (w :ttl) (- (util/monotonic) started)))
                  (if (and next (= w (warmers sid)))
                    (schedule w next)
                    (disarm sid w)))))
      ([e] (failed w e)))))

(defn fire-now
  "Run W's timer at once, as if it came due (tests, an operator's nudge)."
  [w]
  (fire w))
