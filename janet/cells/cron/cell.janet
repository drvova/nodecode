# cron -- prompts that run on a schedule, each job a durable session of its own.
#
# SPDX-License-Identifier: MIT
#
# Ported from nodecode-cron in the cells hub (github.com/nodecode-ai/cells,
# tools/nodecode-cron, MIT): its schedule grammar, jobs, ticker and verbs.
#
# A job is a session, cron-<id>, made when the job is added: every fire
# lands there and its transcript is the run ledger.  The schedule and its
# cursor live in <home>/cron/jobs.json.  One ticker fiber sleeps until the
# nearest due instant and is poked by every mutation.  A fire is one
# turn/submit into the job's session with a command id naming the due
# instant (cron:<id>:<unix>); the schedule moves BEFORE the submit, so a
# crash loses a fire and never doubles one.  The outcome is read off the
# store as the turn's facts land; the ticker settles it: the job's last
# outcome, a standing notice under cron:<id>, and -- unless the answer is
# SILENT -- one request into the session that scheduled the job.  A fire
# runs under its job's timeout as the turn's budget (turn-budget).  A job
# whose fires keep failing pauses itself and tells its origin once.  A job
# may carry a :check, a shell command run before each scheduled fire: exit 0
# fires with its output as run context, exit 1 lets the instant pass, any
# other exit is a failed check.
#
# Grammar (hermes-agent's, as upstream reads it):
#   "30m"  "every 2h"  "every hour"  "1h 30m"   recurring interval (at least 1m)
#   "in 45m"                                     once, that far from now
#   "at 17:30"  "at 9am"                         once, the next such time
#   "every day at 9am"  "weekdays at 9:30"
#   "every monday 9am"  "every mon,wed at 18:00" recurring, local wall clock
#   "0 9 * * 1-5"                                five-field cron (Vixie)
#   "2026-09-10T09:00"  "2026-09-10 09:00"       once, at that time
#
# Config: "cron": {"enabled": true, "timeout_minutes": 10,
#                  "pause_after_failures": 3, "check_timeout_seconds": 60}
# Jobs are not config: (cron/add ...) writes them, through eval.
#
# The one wake job, its gates, its observe level and its news sources are
# wake.janet's (loaded after this file, with the cell's declaration); this
# file calls them through `wake-seam'.

# ------------------------------------------------------------ settings

(def settings
  "The running section's values, and the seams a test moves: :clock (unix
  seconds now), :ticker (whether start runs the ticker fiber), :file."
  @{:timeout-minutes 10 :pause-after-failures 3 :check-timeout-seconds 60
    :clock os/time :ticker true :file nil :most-jobs 250})

(defn now "Unix seconds, by the cell's clock." [] ((settings :clock)))

(defn- refuse [& parts] (error (string "CRON-ERROR: " ;parts)))

(defn- trimmed [s] (string/trim (string (or s "")) " \t\r\n"))

(defn- first-line [text &opt cap]
  (def line (trimmed (first (string/split "\n" (trimmed text)))))
  (if (and cap (> (length line) cap)) (string/slice line 0 cap) line))

(defn- lisp-quote
  "TEXT in double quotes, \" and \\ escaped: a string as upstream prints one."
  [text]
  (string "\"" (string/replace-all "\"" "\\\"" (string/replace-all "\\" "\\\\" text)) "\""))

(defn- plural [n word] (string n " " word (if (= n 1) "" "s")))

(defn- words [text]
  (peg/match ~(any (+ (<- (some (if-not (set " \t\r\n,") 1))) 1)) (string text)))

# ------------------------------------------------------------- instants
#
# Unix seconds throughout; the machine's local zone is the zone of every
# wall-clock field.

(defn local-fields
  "UNIX as local {:year :month (1-12) :day :hour :minute :second :weekday (0 Sunday)}."
  [unix]
  (def d (os/date unix true))
  {:year (d :year) :month (inc (d :month)) :day (inc (d :month-day)) :hour (d :hours)
   :minute (d :minutes) :second (d :seconds) :weekday (d :week-day)})

(defn encode-local
  "The unix instant of local wall time YEAR-MONTH-DAY HOUR:MINUTE:SECOND."
  [year month day hour minute &opt second]
  (def t (os/mktime {:year year :month (dec month) :month-day (dec day)
                     :hours hour :minutes minute :seconds (or second 0)} true))
  # A daylight-saving shift can land mktime an hour off what was asked.
  (def back (local-fields t))
  (cond (= (back :hour) hour) t
        (= (back :hour) (% (inc hour) 24)) (- t 3600)
        (= (back :hour) (% (+ hour 23) 24)) (+ t 3600)
        t))

(defn local-text
  "UNIX as local wall time, \"2026-09-07 09:00\"."
  [unix]
  (def f (local-fields unix))
  (string/format "%04d-%02d-%02d %02d:%02d" (f :year) (f :month) (f :day) (f :hour) (f :minute)))

(defn duration-text
  "SECONDS as the shortest unit words: 7200 -> \"2h\", 5400 -> \"1h 30m\"."
  [seconds]
  (var left (math/floor seconds))
  (def parts @[])
  (each [unit size] [["d" 86400] ["h" 3600] ["m" 60] ["s" 1]]
    (def count (math/floor (/ left size)))
    (when (pos? count)
      (array/push parts (string count unit))
      (-= left (* count size))))
  (if (empty? parts) "0s" (string/join parts " ")))

(defn left-text
  "How far NOW is from UNIX: \"in 23h 55m\" ahead, \"3m ago\" behind, \"now\"."
  [unix &opt at]
  (def at (or at (now)))
  (def seconds (math/abs (- unix at)))
  (def span (if (>= seconds 60) (- seconds (% seconds 60)) seconds))
  (cond (> unix at) (string "in " (duration-text span))
        (< unix at) (string (duration-text span) " ago")
        "now"))

(defn at-text
  "UNIX as local wall time and how far off it is: \"2026-09-13 20:37 (in 23h 55m)\"."
  [unix &opt at]
  (string (local-text unix) " (" (left-text unix at) ")"))

# ------------------------------------------------------------- grammar

(def grammar-help
  "The refusal every unparseable schedule carries, so the model can repair it."
  (string "a schedule is one of: an interval \"30m\" / \"every 2h\" / \"every hour\" / \"1h 30m\" "
          "(recurring); \"in 45m\" (once, that far from now); \"at 17:30\" (once, the next such time); "
          "\"every day at 9am\" / \"weekdays at 9:30\" / \"every monday 9am\" / \"every mon,wed at 18:00\" "
          "(recurring, local wall clock); five-field cron \"0 9 * * 1-5\"; or an ISO time "
          "\"2026-09-10T09:00\" (once)"))

(def- duration-units
  {"s" 1 "sec" 1 "secs" 1 "second" 1 "seconds" 1
   "m" 60 "min" 60 "mins" 60 "minute" 60 "minutes" 60
   "h" 3600 "hr" 3600 "hrs" 3600 "hour" 3600 "hours" 3600
   "d" 86400 "day" 86400 "days" 86400
   "w" 604800 "week" 604800 "weeks" 604800})

(defn parse-duration
  "TEXT (\"30m\", \"1h 30m\", \"2 hours\", \"hour\") as seconds, or nil."
  [text]
  (def t (string/ascii-lower (trimmed text)))
  (def pairs (peg/match ~(* (some (* (any :s) (<- :d+) (any :s) (<- (some (range "az"))) (any (set " \t,")))) -1) t))
  (cond
    pairs
    (do (var total 0)
      (var ok true)
      (each [n unit] (partition 2 pairs)
        (if-let [size (duration-units unit)] (+= total (* (scan-number n) size)) (set ok false)))
      (when (and ok (pos? total)) total))
    (duration-units t) (duration-units t)))

(defn parse-clock
  "[HOUR MINUTE] for \"9\", \"9am\", \"9:30\", \"9:30pm\", \"17:30\", \"noon\",
  \"midnight\"; nil when TEXT is not a clock time."
  [text]
  (cond
    (= text "noon") [12 0]
    (= text "midnight") [0 0]
    (when-let [m (peg/match ~(* (<- (between 1 2 :d)) (? (* ":" (<- (2 :d)))) (any :s) (? (<- (+ "am" "pm"))) -1) text)]
      (var hour (scan-number (m 0)))
      (def rest (slice m 1))
      (def minute-text (find |(peg/match ~(* :d :d -1) $) rest))
      (def minute (if minute-text (scan-number minute-text) 0))
      (def meridiem (find |(index-of $ ["am" "pm"]) rest))
      (def bad-meridiem (and meridiem (or (zero? hour) (> hour 12))))
      (when meridiem (set hour (+ (% hour 12) (if (= meridiem "pm") 12 0))))
      (when (and (not bad-meridiem) (<= 0 hour 23) (<= 0 minute 59)) [hour minute]))))

(def- weekday-numbers
  {"sunday" 0 "sun" 0 "monday" 1 "mon" 1 "tuesday" 2 "tue" 2 "tues" 2 "wednesday" 3 "wed" 3
   "weds" 3 "thursday" 4 "thu" 4 "thur" 4 "thurs" 4 "friday" 5 "fri" 5 "saturday" 6 "sat" 6})

(def- month-numbers
  {"jan" 1 "feb" 2 "mar" 3 "apr" 4 "may" 5 "jun" 6 "jul" 7 "aug" 8 "sep" 9 "oct" 10 "nov" 11 "dec" 12})

(def- day-words
  {"day" "*" "daily" "*" "everyday" "*" "weekday" "1-5" "weekdays" "1-5" "weekend" "0,6" "weekends" "0,6"})

(defn natural-cron-expr
  "The five-field expression for \"<days> [at] <time>\" -- \"monday 9am\",
  \"weekdays at 9:30\", \"mon, wed and fri at 18:00\", \"day at noon\" -- or
  nil when TEXT does not read that way."
  [text]
  (def tokens (words text))
  (def word (day-words (first tokens)))
  (def days @[])
  (var rest (if word (slice tokens 1) tokens))
  (unless word
    (while (and (not (empty? rest)) (or (weekday-numbers (first rest)) (= "and" (first rest))))
      (when-let [d (weekday-numbers (first rest))] (unless (index-of d days) (array/push days d)))
      (set rest (slice rest 1))))
  (when (and (or word (not (empty? days))) (not (empty? rest)))
    (when-let [[hour minute] (parse-clock (string/join (if (= "at" (first rest)) (slice rest 1) rest) " "))]
      (string minute " " hour " * * " (or word (string/join (map string (sort days)) ","))))))

(def- field-names ["minute" "hour" "day-of-month" "month" "day-of-week"])
(def- field-bounds [[0 59] [0 23] [1 31] [1 12] [0 7]])

(defn- field-number [token index]
  (def named (case index
               3 (and (peg/match ~(* (some (range "az")) -1) token)
                      (month-numbers (string/slice token 0 (min 3 (length token)))))
               4 (weekday-numbers token)))
  (cond named named
        (peg/match ~(* :d+ -1) token) (scan-number token)
        (refuse "cron " (field-names index) " field: " (lisp-quote token) " is not a number"
                (if (index-of index [3 4]) " or a name" ""))))

(defn parse-cron-field
  "true for a bare `*'; else the sorted array of values TEXT names in field
  INDEX: lists, ranges, steps (`*/15', `1-5', `1-30/5', `5/10'), names."
  [text index]
  (def [low high] (field-bounds index))
  (def field (field-names index))
  (if (= text "*") true
    (do
      (def values @{})
      (each item (string/split "," text)
        (when (empty? item) (refuse "cron " field " field: empty list item in " (lisp-quote text)))
        (def m (peg/match ~(* (<- (some (if-not "/" 1))) (? (* "/" (<- :d+))) -1) item))
        (unless m (refuse "cron " field " field: cannot read " (lisp-quote item)))
        (def range-text (m 0))
        (def step (if (> (length m) 1) (scan-number (m 1)) 1))
        (def [from to]
          (cond (= range-text "*") [low high]
                (peg/match ~(* (some (if-not "-" 1)) "-" (some (if-not "-" 1)) -1) range-text)
                (let [[a b] (string/split "-" range-text)] [(field-number a index) (field-number b index)])
                (let [one (field-number range-text index)] [one (if (> step 1) high one)])))
        (when (zero? step) (refuse "cron " field " field: step 0 in " (lisp-quote item)))
        (unless (and (<= low from high) (<= low to high) (<= from to))
          (refuse "cron " field " field: " (lisp-quote item) " is outside " low "-" high))
        (var v from)
        (while (<= v to)
          (put values (if (and (= index 4) (= v 7)) 0 v) true)
          (+= v step)))
      (sort (keys values)))))

(defn cron-next
  "The first minute strictly after AFTER (unix) that FIELDS match, or nil
  inside five years."
  [fields after]
  (def [minutes hours doms months dows] fields)
  (def start (local-fields (* 60 (inc (math/floor (/ after 60))))))
  (def first-noon (encode-local (start :year) (start :month) (start :day) 12 0))
  (defn has [set v] (or (= set true) (index-of v set)))
  (var out nil)
  (var offset 0)
  # Days are stepped at local noon, which no daylight-saving shift moves.
  (while (and (nil? out) (< offset 1830))
    (def day (local-fields (+ first-noon (* offset 86400))))
    (when (and (has months (day :month))
               (if (and (indexed? doms) (indexed? dows))
                 (or (index-of (day :day) doms) (index-of (day :weekday) dows))
                 (and (has doms (day :day)) (has dows (day :weekday)))))
      (def today (zero? offset))
      (each hour (if (= hours true) (range 24) hours)
        (when (and (nil? out) (or (not today) (>= hour (start :hour))))
          (each minute (if (= minutes true) (range 60) minutes)
            (when (and (nil? out) (or (not today) (> hour (start :hour)) (>= minute (start :minute))))
              (set out (encode-local (day :year) (day :month) (day :day) hour minute)))))))
    (++ offset))
  out)

(defn parse-iso
  "Unix time for \"2026-09-10T09:00[:SS][Z|+HH:MM]\" or \"2026-09-10 09:00\";
  a bare date is that day's midnight. No zone means local. nil otherwise."
  [text]
  (when-let [m (peg/match ~(* (<- (4 :d)) "-" (<- (2 :d)) "-" (<- (2 :d))
                              (? (* (set "T ") (<- (2 :d)) ":" (<- (2 :d)) (? (* ":" (<- (2 :d))))
                                    (any :s) (? (<- (+ "Z" "z" (* (set "+-") (2 :d) (? ":") (2 :d)))))))
                              -1)
                          text)]
    (def [y mo d] (map scan-number (slice m 0 3)))
    (def rest (slice m 3))
    (def zone (find |(peg/match ~(+ "Z" "z" (set "+-")) $) rest))
    (def nums (map scan-number (filter |(not= $ zone) rest)))
    (def [h mi s] [(get nums 0 0) (get nums 1 0) (get nums 2 0)])
    (unless (and (<= 1 mo 12) (<= 1 d 31) (<= 0 h 23) (<= 0 mi 59) (<= 0 s 59)) (break nil))
    (if (nil? zone)
      (encode-local y mo d h mi s)
      (let [utc (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds s})]
        (if (index-of zone ["Z" "z"]) utc
          (let [digits (string/replace ":" "" (string/slice zone 1))
                offset (+ (* 3600 (scan-number (string/slice digits 0 2))) (* 60 (scan-number (string/slice digits 2))))]
            (if (= (zone 0) (chr "-")) (+ utc offset) (- utc offset))))))))

(defn next-clock-instant
  "The next local instant reading HOUR:MINUTE strictly after AT."
  [hour minute at]
  (def f (local-fields at))
  (def today (encode-local (f :year) (f :month) (f :day) hour minute))
  (if (> today at) today
    (let [g (local-fields (+ (encode-local (f :year) (f :month) (f :day) 12 0) 86400))]
      (encode-local (g :year) (g :month) (g :day) hour minute))))

(defn once-schedule [at display] @{:kind :once :at at :display display})

(defn interval-schedule [seconds]
  # A job is a model turn: one a second is a bill, not a schedule.
  (when (< seconds 60) (refuse "an interval under a minute is refused: " (duration-text seconds)))
  @{:kind :interval :seconds seconds :display (string "every " (duration-text seconds))})

(defn cron-schedule [expr display]
  (def parts (filter |(not (empty? $)) (string/split " " (string/trim expr))))
  (unless (= 5 (length parts))
    (refuse "a cron expression has five fields (minute hour day month weekday), "
            (lisp-quote expr) " has " (length parts)))
  @{:kind :cron :expr expr :display display
    :fields (seq [[i part] :pairs parts] (parse-cron-field part i))})

(defn parse-schedule
  "TEXT as a schedule table, or a CRON-ERROR carrying the grammar. AT
  anchors the two relative forms."
  [text &opt at]
  (def at (or at (now)))
  (unless (and (string? text) (not (empty? (trimmed text))))
    (refuse "a schedule is a string; " grammar-help))
  (def original (trimmed text))
  (def lower (string/ascii-lower original))
  (cond
    (string/has-prefix? "in " lower)
    (let [seconds (parse-duration (string/slice lower 3))]
      (unless seconds (refuse "cannot read the duration in " (lisp-quote original) "; " grammar-help))
      (once-schedule (+ at seconds) (string "once, in " (duration-text seconds))))
    (string/has-prefix? "at " lower)
    (let [clock (parse-clock (trimmed (string/slice lower 3)))]
      (unless clock (refuse "cannot read the time in " (lisp-quote original) "; " grammar-help))
      (def instant (next-clock-instant (clock 0) (clock 1) at))
      (once-schedule instant (string "once, at " (local-text instant))))
    (string/has-prefix? "every " lower)
    (let [rest (trimmed (string/slice lower 6))
          expr (natural-cron-expr rest)
          seconds (and (nil? expr) (parse-duration rest))]
      (cond expr (cron-schedule expr original)
            seconds (interval-schedule seconds)
            (refuse "cannot read " (lisp-quote original) "; " grammar-help)))
    (parse-duration lower) (interval-schedule (parse-duration lower))
    (natural-cron-expr lower) (cron-schedule (natural-cron-expr lower) original)
    (= 5 (length (filter |(not (empty? $)) (string/split " " lower)))) (cron-schedule lower original)
    (parse-iso original)
    (let [instant (parse-iso original)]
      (unless (> instant at) (refuse (lisp-quote original) " is in the past (local now is " (local-text at) ")"))
      (once-schedule instant (string "once, at " (local-text instant))))
    (refuse "cannot read " (lisp-quote original) "; " grammar-help)))

(defn next-fire
  "The first fire strictly after AFTER, or nil when the schedule has none
  left. ANCHOR is the fire an interval counts from, so its phase holds."
  [schedule after &opt anchor]
  (case (schedule :kind)
    :once (let [at (schedule :at)] (when (> at after) at))
    :interval (let [s (schedule :seconds) base (or anchor after)]
                (+ base (* s (inc (math/floor (/ (- after base) s))))))
    :cron (cron-next (schedule :fields) after)))

(defn schedule-grace
  "How late the fire due AT may still fire rather than count as missed: half
  its period, clamped to two minutes and two hours."
  [schedule at]
  (def period (case (schedule :kind)
                :once nil
                :interval (schedule :seconds)
                :cron (when-let [n (cron-next (schedule :fields) at)] (- n at))))
  (if period (max 120 (min (math/floor (/ period 2)) 7200)) 120))

# ---------------------------------------------------------------- jobs

(var jobs "Every job, oldest first." @[])
(var inflight "Fires whose turn has not settled." @[])
(var checks "Checks not settled yet, running or ended." @[])

(defn slug
  "TEXT as an id: lowercase, runs of anything but letters and digits as one
  dash, trimmed, at most 32 characters; \"job\" when nothing survives."
  [text]
  (def dashed (peg/replace-all ~(some (if-not (+ (range "az") (range "09")) 1)) "-" (string/ascii-lower text)))
  (def t (string/trim (string dashed) "-"))
  (def cut (string/trim (string/slice t 0 (min 32 (length t))) "-"))
  (if (empty? cut) "job" cut))

(defn find-job
  "The job whose id is ID, letter case aside: ids are slugs, so `WAKE' names wake."
  [id]
  (def want (string/ascii-lower id))
  (find |(= want (string/ascii-lower ($ :id))) jobs))

(defn job-named
  "The job NAMED names: the one of that id (find-job), else the one job of
  that name, letter case aside; a name two jobs share names neither."
  [named]
  (def want (string/ascii-lower named))
  (or (find-job named)
      (let [found (filter |(= want (string/ascii-lower ($ :name))) jobs)]
        (when (one? (length found)) (first found)))))

(def wake-seam
  "What wake.janet hands this file: :due (job at &named forced), :settled
  (job status answer at), :read-news (at &named any), :safety-next (job at)."
  @{})

(var wake-read
  "[SINCE NEWS GAPS]: what the wake's sources said, read at the top of a tick
  (or of a (cron/wake :now)) for its gate to use; nil otherwise."
  nil)

(def- wake-integer-keys [[:min "min"] [:max "max"] [:gap "gap"] [:calls "calls"] [:asked "asked"] [:wakes "wakes"]])
(def- wake-instant-keys [[:cursor "cursor"] [:fired-at "fired_at"] [:said-at "said_at"] [:off-at "off_at"]])
(def- wake-string-keys [[:why "why"] [:said "said"] [:off-by "off_by"]])

(defn wake-json
  "The wake table as JSON: instants as unix seconds, the cause as a word,
  every absent key absent."
  [wake]
  (when wake
    (def out @{})
    (each [k name] [;wake-integer-keys ;wake-instant-keys ;wake-string-keys]
      (when-let [v (wake k)] (put out name v)))
    (when-let [a (wake :allowance)] (put out "allowance" a))
    (when-let [c (wake :cause)] (put out "cause" (string c)))
    out))

(defn wake-from-json [o]
  (when (dictionary? o)
    (def out @{})
    (each [k name] [;wake-integer-keys ;wake-instant-keys]
      (when (int? (o name)) (put out k (o name))))
    (each [k name] wake-string-keys
      (when (string? (o name)) (put out k (o name))))
    (when (number? (o "allowance")) (put out :allowance (o "allowance")))
    (when (string? (o "cause"))
      (put out :cause (case (o "cause") "asked" :asked "now" :now :timer)))
    out))

(defn- ids-text
  "The jobs there are, as a refusal names them: each id in quotes."
  []
  (def ids (map |(verbs/curly ($ :id)) (reverse jobs)))
  (case (length ids)
    0 "there are no jobs yet"
    1 (string "the only job is " (ids 0))
    (string "the jobs are " (string/join ids ", "))))

(defn require-job
  "The job ID names (job-named), or a refusal listing the ids there are."
  [id]
  (unless (string? id) (refuse "a job is named by its id string; " (ids-text)))
  (or (job-named id) (refuse "no job " (lisp-quote id) "; " (ids-text))))

(defn job-json [job]
  (def s (job :schedule))
  (def out @{"id" (job :id) "name" (job :name) "prompt" (job :prompt) "session" (job :session)
             "state" (string (job :state)) "fires" (job :fires) "created_at" (job :created-at)
             "schedule" (merge @{"kind" (string (s :kind)) "display" (s :display)}
                               (case (s :kind)
                                 :interval {"seconds" (s :seconds)}
                                 :cron {"expr" (s :expr)}
                                 :once {"at" (s :at)}))})
  (each [k field] [[:cwd "cwd"] [:next-at "next_at"] [:origin "origin"] [:timeout "timeout"] [:check "check"]]
    (unless (nil? (job k)) (put out field (job k))))
  (when (pos? (job :failures)) (put out "failures" (job :failures)))
  (when-let [t (job :target)] (put out "target" t))
  (when-let [l (job :last)]
    (put out "last" (merge @{"at" (l :at) "status" (l :status)}
                           (if (l :line) {"line" (l :line)} {})
                           (if (l :turn-id) {"turn_id" (l :turn-id)} {}))))
  (when-let [r (job :report)]
    (put out "report" @{"input" (r :input) "answer" (r :answer) "at" (r :at)}))
  (when-let [w (wake-json (job :wake))] (put out "wake" w))
  out)

(defn job-from-json [o]
  (def s (o "schedule"))
  (def kind (get s "kind"))
  (def display (or (get s "display") ""))
  (def last (o "last"))
  (def report (o "report"))
  @{:id (o "id") :name (or (o "name") "")
    :schedule (case kind
                "interval" @{:kind :interval :seconds (s "seconds") :display display}
                "cron" (cron-schedule (s "expr") display)
                "once" (once-schedule (s "at") display)
                (error (string "cron registry: unknown schedule kind " (string/format "%j" kind))))
    :prompt (or (o "prompt") "") :cwd (o "cwd") :session (o "session")
    :state (case (o "state") "paused" :paused "done" :done :active)
    :next-at (o "next_at") :fires (or (o "fires") 0)
    :last (when last @{:at (last "at") :status (last "status") :line (last "line") :turn-id (last "turn_id")})
    :failures (or (o "failures") 0) :created-at (or (o "created_at") 0)
    :origin (o "origin") :timeout (o "timeout") :check (o "check")
    :target (when (dictionary? (o "target")) (o "target"))
    :report (when (and report (report "input") (report "answer") (report "at"))
              @{:input (report "input") :answer (report "answer") :at (report "at")})
    :wake (wake-from-json (o "wake"))})

# The registry is one file, written whole (through a temporary file and a
# rename) when its text changed.

(defn registry-path [] (or (settings :file) (paths/home "cron" "jobs.json")))

(var- written-text nil)
(var- loaded false)
# True once this process has read the registry (`load-jobs`): only then do
# the jobs in hand stand for it.  The stop that `start-cell` runs first, on
# a fresh process, holds no jobs yet and must not write that over the file.

(defn persist-jobs
  "Write the registry when it changed."
  []
  (def text (json/encode @{"version" 2 "jobs" (map job-json jobs)}))
  (unless (= text written-text)
    (try (do (util/write-atomic (registry-path) text) (set written-text text))
      ([e] (eprint "cron registry: not written: " e))))
  true)

(defn load-jobs
  "Replace the jobs with the registry's; their count."
  []
  (set written-text nil)
  (set loaded true)
  (def path (registry-path))
  (def text (when (util/file? path) (slurp path)))
  (def document (when text (try (json/decode text) ([e] (eprint "cron registry: unreadable: " e) nil))))
  (set jobs @[])
  (each o (or (and (dictionary? document) (document "jobs")) [])
    (try (array/push jobs (job-from-json o))
      ([e] (eprint "cron registry: dropping an unreadable job: " e))))
  (when text (set written-text (string text)))
  (length jobs))

(defn- last-text [job]
  (if-let [l (job :last)]
    (string (l :status) " " (string/slice (local-text (l :at)) 5) (if (l :line) (string " " (lisp-quote (l :line))) ""))
    "never fired"))

(defn- next-text
  "When JOB fires next; a job that will not fire says why, as the /cron
  panel does: `- (paused)'."
  [job]
  (if (and (= :active (job :state)) (job :next-at))
    (at-text (job :next-at))
    (string "- (" (job :state) ")")))

(defn jobs-text
  "Every job, one line each, oldest first: what (cron/jobs) answers.  A job
  that will not fire has said so by its state, one that never did says
  `never fired': neither stands behind a label."
  []
  (if (empty? jobs)
    "no jobs; (cron/add \"every day at 9am\" \"...\") schedules one"
    (string/join (seq [job :in jobs]
                   (string (job :id) "  " (job :state) "  " ((job :schedule) :display)
                           (if (and (= :active (job :state)) (job :next-at)) (string "  next " (next-text job)) "")
                           "  " (if (job :last) "last " "") (last-text job)))
                 "\n")))

(defn job-timeout-seconds [job]
  (or (job :timeout) (* 60 (settings :timeout-minutes))))

(defn job-text
  "The whole record: what (cron/show id) answers."
  [job]
  (string "job " (job :id)
          "\n  name: " (job :name)
          "\n  state: " (job :state)
          "\n  schedule: " ((job :schedule) :display)
          "\n  next: " (next-text job)
          "\n  fires: " (job :fires)
          "\n  last: " (last-text job) (if (> (job :failures) 1) (string ", " (job :failures) " failed in a row") "")
          "\n  session: " (job :session)
          "\n  cwd: " (or (job :cwd) "-")
          "\n  timeout: " (if (job :timeout) (duration-text (job :timeout)) "default")
          "\n  check: " (or (job :check) "none: every fire runs")
          "\n  origin: " (or (job :origin) "-")
          "\n  report: " (if-let [r (job :report)]
                           (string "waiting to be sent to " (job :origin) " (since " (local-text (r :at)) ")")
                           "none pending")
          # A prompt is often hard-wrapped source text: its paragraphs, each
          # one line the reader wraps; several stand under the label.
          (let [ps (util/paragraphs (job :prompt))]
            (if (> (length ps) 1)
              (string "\n  prompt:\n" (string/join (map |(string "    " $) ps) "\n\n"))
              (string "\n  prompt: " ;ps)))))

# ---------------------------------------------------------------- seams

(defn store-open? [] (truthy? (organism/state :store)))

(defn session-exists? [sid] (and (store-open?) (truthy? (turn/session sid))))

(defn session-turn-active?
  "Whether SID runs a turn or has one queued."
  [sid]
  (truthy? (and (store-open?)
                (or (turn/running-turn sid)
                    (not (empty? (get-in turn/runtime [sid :queue] [])))))))

(defn- admitted?
  "Whether COMMAND-ID was already admitted on SID: a turn of the log, or one queued."
  [sid command-id]
  (or (some |(= command-id ($ :command-id)) (get-in turn/runtime [sid :queue] []))
      (= command-id (get-in turn/runtime [sid :turn :command-id]))
      (some |(and (= command-id ($ "command_id")) (= "turn.started" ($ "type")))
            (store/session-events (organism/store) sid))))

(var submit-prompt
  "PROMPT into SESSION through the in-process ingress: [DISPOSITION TURN-ID],
  DISPOSITION one of :started :queued :duplicate.  The one seam that reaches
  the organism's ingress; a test replaces it."
  (fn [session text command-id job-id]
    (if (admitted? session command-id)
      [:duplicate nil]
      (let [r (turn/submit session (turn/content-of text) :command-id command-id :kind "cron")]
        [(if (= "queued" (r :status)) :queued :started) (r :turn_id)]))))

(defn ensure-job-session
  "Make JOB's session unless it exists: its cwd, its model when pinned, and
  its title -- the job, as every list reads it. With no store open (an
  import landing with no organism running) the record keeps the model, and
  the session is made at the job's first fire."
  [job &opt target]
  (when (and (store-open?) (not (session-exists? (job :session))))
    (turn/new-session :id (job :session) :cwd (job :cwd) :kind "cron" :target (or target (job :target)))
    (store/append (organism/store) (job :session) "session.title"
                  @{"title" (string (job :name) " · " ((job :schedule) :display))})))

(defn post
  "Say TEXT about JOB on the board under its key."
  [job level text]
  (try (organism/notice text :level level :key (string "cron:" (job :id)))
    ([e] (eprint "cron: notice for " (job :id) " not posted: " e))))

(defn post-clear [job]
  (try (organism/notice nil :key (string "cron:" (job :id))) ([e] nil)))

(def line-limit 160)

# ------------------------------------------------------- the ticker poke

(var- poke-chan nil)
(var- ticker-fiber nil)

(defn poke "Wake the ticker: something due, or an outcome changed." []
  (when (and poke-chan (zero? (ev/count poke-chan))) (ev/give poke-chan true)))

# ------------------------------------------------------------- the fire

(def fire-preamble
  "The line every fire opens with: the job, the count, the local time, the
  schedule, the delivery rule, the limit."
  "[cron %s, fire %d, %s, schedule %s. This session is the job's durable record. Your final answer, whole, is sent to the session that scheduled this job as its next request, and its first line stands on every attached shell as a notice; answer exactly SILENT when there is nothing to report. A fire has %s: past it, tool calls are refused, so end with what is done and what is left.]")

(defn- set-last [job at status &opt line turn-id]
  (put job :last @{:at at :status status :line line :turn-id turn-id}))

(defn- terminal-kind [events turn-id]
  (when-let [e (find |(and (= turn-id ($ "turn_id")) (index-of ($ "type") store/terminal-kinds)) events)]
    (e "type")))

(defn- cron-fire-turn? [events turn-id]
  (truthy? (find |(and (= turn-id ($ "turn_id")) (= "turn.started" ($ "type"))
                       (= "cron" (get-in $ ["payload" "kind"])))
                 events)))

(defn take-back-failed-fires
  "Move JOB's session head back past the fires at its tip that failed or
  were cancelled, so the next fire's request carries none of their prompts:
  the turns taken back, oldest first."
  [job]
  (def sid (job :session))
  (def taken @[])
  (when (session-exists? sid)
    (def st (organism/store))
    (def events (store/session-events st sid))
    (def parents (checkpoint/composed-parents st sid))
    (var t (checkpoint/head-turn-id st sid))
    (while (and t (index-of (terminal-kind events t) ["turn.failed" "turn.cancelled"]) (cron-fire-turn? events t))
      (array/insert taken 0 t)
      (set t (parents t)))
    (unless (empty? taken)
      (def target (parents (first taken)))
      (checkpoint/move-head st sid target :reason checkpoint/head-move-reason-retract :boundary-kind "user_message")
      (checkpoint/broadcast-head-moved sid target (last taken) "user_message" checkpoint/head-move-reason-retract)))
  taken)

(defn advance-job
  "Move JOB past the fire due at DUE: the next fire after AT, an interval
  anchored on DUE; none left is :done. The wake job's next instant is set
  when its fire settles; until then it stands at its longest gap, so a fire
  that never settles still wakes."
  [job at due]
  (def next (if (job :wake) ((wake-seam :safety-next) job at) (next-fire (job :schedule) at due)))
  (put job :next-at next)
  (unless next (put job :state :done))
  next)

(defn fire-job
  "Fire JOB now: advance its schedule, then submit one prompt into its
  session. MANUAL is a (cron/run); DUE an instant a check let through. The
  fire in flight, or nil when nothing was submitted."
  [job at &named extra manual due]
  (def id (job :id))
  (def checked due)
  (def due (or due (job :next-at) at))
  (def command-id (if manual (string "cron:" id ":run:" at) (string "cron:" id ":" due)))
  (unless (or manual checked) (advance-job job at due))
  (put job :fires (inc (job :fires)))
  (if (session-turn-active? (job :session))
    (do (set-last job at "overrun" "previous fire still running")
      (post job :warning (string "cron " id ": previous fire still running; this fire skipped"))
      nil)
    (do
      (try (take-back-failed-fires job)
        ([e] (eprint "cron: the failed fires of " id " not taken back: " e)))
      (def fire @{:job-id id :session (job :session) :turn-id nil :answer nil :status nil :detail nil})
      (array/push inflight fire)
      (def text (string (string/format fire-preamble (lisp-quote (job :name)) (job :fires) (local-text at)
                                         ((job :schedule) :display) (duration-text (job-timeout-seconds job)))
                          "\n\n" (job :prompt)
                          (if extra (string "\n\nRun context: " extra) "")))
      (def outcome
        (try
          (do (ensure-job-session job)
            (def [disposition turn-id] (submit-prompt (job :session) text command-id id))
            (case disposition
              :started (do (unless (fire :turn-id) (put fire :turn-id turn-id)) fire)
              :queued (do (unless (fire :turn-id) (put fire :turn-id turn-id)) fire)
              :duplicate (do (set-last job at "duplicate" "this fire was already admitted")
                           (post job :warning (string "cron " id ": the " (local-text due) " fire was already admitted; not fired twice"))
                           nil)
              (do (set-last job at "error" (string "admission answered " disposition)) nil)))
          ([e] (set-last job at "error" (string e))
            (post job :error (string "cron " id " not fired: " e))
            nil)))
      (unless outcome (set inflight (filter |(not= $ fire) inflight)))
      outcome)))

# ------------------------------------------------------------- the check

(defn run-check
  "Run COMMAND through the shell in DIRECTORY, past TIMEOUT seconds killed:
  [OUTPUT STATUS], the output carrying [exit N] or [timed out after N s]."
  [command directory session timeout]
  (def [r w] (os/pipe))
  (def env (merge (os/environ) {"NODECODE_SESSION_ID" (or session "")}))
  (def opts (merge env {:in :pipe :out w :err w}))
  (when (and directory (util/dir? directory)) (put opts :cd directory))
  (def proc (os/spawn (util/shell-argv command) :pe opts))
  (ev/close w)
  (ev/close (proc :in))
  (def out @"")
  (var code nil)
  (defer (do (when (nil? code) (try (util/kill-tree proc) ([_] nil)))
           (try (os/proc-close proc) ([_] nil))
           (ev/close r))
    (try
      (ev/with-deadline timeout
        (while (ev/read r 65536 out))
        (set code (os/proc-wait proc)))
      ([e] (unless (= e "deadline expired") (error e)))))
  (def text (string out))
  (def sep (if (or (empty? text) (string/has-suffix? "\n" text)) "" "\n"))
  (cond (nil? code) [(string text sep "[timed out after " timeout " s]") 124]
        (zero? code) [text 0]
        [(string text sep "[exit " code "]") code]))

(defn- start-check [job due]
  (def run @{:job-id (job :id) :due due :command (job :check)
             :timeout (settings :check-timeout-seconds) :output nil :status nil})
  (array/push checks run)
  (def directory (job :cwd))
  (def session (job :session))
  (ev/go (fn []
           (def [output status] (try (run-check (run :command) directory session (run :timeout))
                                  ([e] [(string e) -1])))
           (put run :output (or output ""))
           (put run :status (if (int? status) status -1))
           (poke)))
  run)

(defn- check-due [job at due]
  (advance-job job at due)
  (if (find |(= (job :id) ($ :job-id)) checks)
    (do (set-last job at "overrun" "previous check still running")
      (post job :warning (string "cron " (job :id) ": previous check still running; this fire skipped"))
      nil)
    (start-check job due)))

(def check-context-limit 4000)

(defn- check-output-text [run]
  (trimmed (peg/replace-all ~(* (+ (* "[exit " (? "-") :d+ "]") (* "[timed out after " (some (if-not "]" 1)) "]")) (any (set " \t")) (+ "\n" -1))
                            "" (or (run :output) ""))))

(defn- check-context [run]
  (def output (check-output-text run))
  (string "the check `" (run :command) "` exited 0"
          (if (empty? output) " and printed nothing"
            (string "; it printed:\n" (string/slice output 0 (min (length output) check-context-limit))
                    (if (> (length output) check-context-limit) (string "\n[cut at " check-context-limit " characters]") "")))))

(defn- check-detail [run]
  (def output (check-output-text run))
  (first-line (string "check "
                      (if (string/find "[timed out after" (or (run :output) ""))
                        (string "timed out after " (run :timeout) " s")
                        (string "exited " (run :status)))
                      (if (empty? output) "" (string ": " (first-line output line-limit))))
              line-limit))

(var pause-on-failures nil)

(defn pause-on-failures?
  "Whether JOB's run of failed fires has reached the section's limit."
  [job]
  (def limit (settings :pause-after-failures))
  (and (pos? limit) (>= (job :failures) limit) (= :active (job :state)) (nil? (job :wake))))

(defn- settle-check [run at]
  (set checks (filter |(not= $ run) checks))
  (def job (find-job (run :job-id)))
  (when (and job (not= :paused (job :state)) (= (job :check) (run :command)))
    (case (run :status)
      0 (fire-job job at :due (run :due) :extra (check-context run))
      1 (do (when (= "check failed" (get-in job [:last :status]))
              (put job :failures 0)
              (post-clear job))
          (set-last job at "quiet" "the check found nothing to do")
          nil)
      (let [detail (check-detail run)]
        (set-last job at "check failed" detail)
        (put job :failures (inc (job :failures)))
        (if (pause-on-failures? job)
          (pause-on-failures job at detail "checks")
          (post job :error (string "cron " (job :id) ": " detail)))
        nil))))

# ------------------------------------------------------- the outcome

(defn- blocks-text [payload]
  (string/join (seq [b :in (or (payload "blocks") []) :when (= "text" (b "type"))] (or (b "text") "")) ""))

(defn observe
  "Fold one appended fact into the fire it belongs to, if any: the newest
  assistant text, the terminal kind."
  [e]
  (def sid (e "session_id"))
  (def type (e "type"))
  (def tid (e "turn_id"))
  (when (and (string? sid) type)
    (when-let [fire (find |(and (= sid ($ :session)) (nil? ($ :status))
                                (or (nil? ($ :turn-id)) (= tid ($ :turn-id))))
                          inflight)]
      (when (and tid (nil? (fire :turn-id))) (put fire :turn-id tid))
      (cond
        (= type "turn.assistant_message_completed")
        (let [text (blocks-text (or (e "payload") {}))]
          (unless (empty? text) (put fire :answer text)))
        (index-of type store/terminal-kinds)
        (let [p (or (e "payload") {})]
          (put fire :status type)
          (put fire :detail (or (p "detail") (p "error") (p "reason")))
          (poke))))))

(def report-input "[cron %s fired %s, schedule %s; its session is %s]")
(def pause-input "[cron %s paused %s after %d failed %s in a row, schedule %s; its session is %s]")
(def pause-answer
  "The last one failed%s. The job fires no more until (cron/resume %s); (cron/edit %s :prompt \"...\") changes what it sends, (cron/remove %s) drops it, and (cron/runs %s) lists the failed fires.")

(defn- report-message [input answer] (string input ": " answer))

(defn- origin-to-tell [job]
  (def origin (job :origin))
  (when (and (string? origin) (not (empty? origin)) (not= origin (job :session))) origin))

(set pause-on-failures
  (fn [job at detail-line &opt what]
    (def what (or what "fires"))
    (def id (job :id))
    (def detail (unless (empty? detail-line) detail-line))
    (def q (lisp-quote id))
    (def input (string/format pause-input (lisp-quote (job :name)) (local-text at) (job :failures) what
                              ((job :schedule) :display) (job :session)))
    (def answer (string/format pause-answer (if detail (string ": " detail) "") q q q q))
    (put job :state :paused)
    (post job :error (string "cron " id " paused after " (job :failures) " failed " what " in a row"
                             (if detail (string ": " detail) "") "; (cron/resume " q ") runs it again"))
    (when (origin-to-tell job)
      (def pending (job :report))
      (put job :report
           (if pending
             @{:input (pending :input) :at (pending :at)
               :answer (string (pending :answer) "\n\n" (report-message input answer))}
             @{:input input :answer answer :at at})))))

(defn silent-answer?
  "Whether ANSWER is the silence marker -- SILENT, [SILENT], NO_REPLY, NO
  REPLY, trimmed, any case -- or no answer at all."
  [answer]
  (truthy? (index-of (string/ascii-lower (trimmed answer)) ["" "silent" "[silent]" "no_reply" "no reply"])))

(defn- settle-fire [fire at]
  (set inflight (filter |(not= $ fire) inflight))
  (when-let [job (find-job (fire :job-id))]
    (def id (job :id))
    (def status (fire :status))
    (def detail-line (first-line (or (fire :detail) "") line-limit))
    (def turn-id (fire :turn-id))
    (cond
      (= status "turn.completed")
      (do (put job :failures 0)
        (if (silent-answer? (fire :answer))
          (do (when (index-of (get-in job [:last :status]) ["failed" "cancelled"]) (post-clear job))
            (set-last job at "silent" nil turn-id))
          (let [line (first-line (fire :answer) line-limit)]
            (set-last job at "ok" (unless (empty? line) line) turn-id)
            (when (and (not (empty? line)) (origin-to-tell job))
              (put job :report @{:input (string/format report-input (lisp-quote (job :name)) (local-text at)
                                                       ((job :schedule) :display) (job :session))
                                 :answer (fire :answer) :at at}))
            (post job :info (string "cron " id ": " (if (empty? line) "(finished with no text)" line))))))
      (= status "turn.failed")
      (do (set-last job at "failed" detail-line turn-id)
        (put job :failures (inc (job :failures)))
        (if (pause-on-failures? job)
          (pause-on-failures job at detail-line)
          (post job :error (string "cron " id " failed: " detail-line))))
      (do (set-last job at "cancelled" detail-line turn-id)
        (post job :info (string "cron " id ": cancelled" (if (empty? detail-line) "" (string ": " detail-line))))))
    (when (job :wake)
      ((wake-seam :settled) job status (fire :answer) at))))

# ------------------------------------------------------------- the tick

(defn tick
  "Everything the clock owes at AT: settle the fires and checks that ended,
  send the reports owed, fire or miss every due job, write the registry. The
  number of fires started."
  [&opt at]
  (def at (or at (now)))
  # The wake's news is read first, before anything moves.
  (set wake-read (when-let [f (wake-seam :read-news)] (try (f at) ([e] (eprint "cron wake news: " e) nil))))
  (var fired 0)
  (var changed false)
  (each fire (filter |($ :status) inflight)
    (settle-fire fire at)
    (set changed true))
  (each run (filter |($ :status) checks)
    (when (settle-check run at) (++ fired))
    (set changed true))
  (each job (array/slice jobs)
    (def report (job :report))
    (def origin (job :origin))
    (cond
      (or (nil? report) (not (store-open?))) nil
      (not (session-exists? origin))
      (do (put job :report nil)
        (set changed true)
        (post job :warning (string "cron " (job :id) ": session " origin " that scheduled it is gone; the answer stands in " (job :session))))
      (let [[disposition] (try (submit-prompt origin (report-message (report :input) (report :answer))
                                              (string "cron:" (job :id) ":report:" (report :at)) (job :id))
                            ([e] (eprint "cron: report for " (job :id) " not sent to " origin ": " e) [nil]))]
        (when (index-of disposition [:started :queued :steered :duplicate])
          (put job :report nil)
          (set changed true)))))
  (each job (array/slice jobs)
    (def due (job :next-at))
    (when (and (= :active (job :state)) due (<= due at))
      (set changed true)
      (cond
        # A wake is never missed: late or not, its due instant passes its gates once.
        (job :wake) (when ((wake-seam :due) job at) (++ fired))
        (> (- at due) (schedule-grace (job :schedule) due))
        (let [late (- at due)
              next (advance-job job at due)]
          (set-last job at "missed" (string "due " (local-text due) ", seen " (duration-text late) " late"))
          (post job :warning (string "cron " (job :id) ": missed its " (local-text due) " fire by " (duration-text late)
                                     (if next (string "; next " (at-text next at)) ""))))
        (and (job :check) (not (session-turn-active? (job :session))))
        (check-due job at due)
        (when (fire-job job at) (++ fired)))))
  (set wake-read nil)
  (when changed (persist-jobs))
  fired)

(defn seconds-until-wake
  "Seconds to the nearest due instant, at most an hour; a report the
  ingress refused for now is tried again within a minute."
  [at]
  (var soonest (+ at 3600))
  (each job jobs
    (when (and (= :active (job :state)) (job :next-at)) (set soonest (min soonest (job :next-at))))
    (when (job :report) (set soonest (min soonest (+ at 60)))))
  (max 0.05 (- soonest at)))

(defn- ticker-loop
  "Tick, then sleep until the nearest due instant or a poke, while CHAN is
  the cell's poke channel."
  [chan]
  (while (= chan poke-chan)
    (try (tick) ([e] (eprint "cron tick: " e)))
    (def wait (seconds-until-wake (now)))
    (try (ev/with-deadline wait (ev/take chan))
      ([e] (unless (= e "deadline expired") (error e))))))

# ------------------------------------------------------------- the verbs

(defn calling-session
  "The session whose turn or eval runs now: the eval's context, else the
  tool call's (the tool-call hook runs before the eval binds its context)."
  []
  (or (get (dyn :nc/ctx) :session-id) (dyn :cron/tool-session)))

(defn- refuse-wake-job
  "The wake job keeps its own verbs: its bounds and its stop are (cron/wake
  ...), or /wake's where a person asks (:cron/wake-on is bound)."
  [job verb]
  (when (job :wake)
    (when (dyn :cron/wake-on)
      (refuse "the wake job is /wake's: /wake on turns it on, /wake now wakes it once, /wake off stops it"))
    (refuse "(cron/" verb ") leaves the wake job alone: (cron/wake :on ...) sets its bounds and turns it on, (cron/wake :off) stops it, (cron/wake :now) wakes it once")))

(defn refuse-from-job-session []
  (def caller (calling-session))
  (when (and (string? caller) (find |(= caller ($ :session)) jobs))
    (refuse "a scheduled job's session cannot add, edit, resume, run or remove jobs")))

(defn timeout-seconds-from-minutes [minutes]
  (unless (and (number? minutes) (pos? minutes))
    (refuse ":timeout-minutes must be a positive number, not " (string/format "%j" minutes)))
  (max 60 (math/round (* 60 minutes))))

(defn check-prompt [text]
  (unless (and (string? text) (not (empty? (trimmed text))))
    (refuse "prompt must be a non-empty string")))

(defn- valid-check [check]
  (cond (nil? check) nil
        (and (string? check) (not (empty? (trimmed check)))) check
        (refuse ":check must be a shell command string, or nil for none, not " (string/format "%j" check))))

(defn- unused-id [base]
  (if (find-job base) (do (var n 2) (while (find-job (string base "-" n)) (++ n)) (string base "-" n)) base))

(defn- named-args
  "The keyword pairs of ARGS as a table, nil values kept as :nil, with VERB
  naming a refusal."
  [args allowed verb]
  (unless (even? (length args)) (refuse verb " takes keyword value pairs after its arguments"))
  (def out @{})
  (each [k v] (partition 2 args)
    (unless (index-of k allowed) (refuse verb " takes " (string/join (map |(string $) allowed) " ") ", not " (string/format "%j" k)))
    (put out k (if (nil? v) :nil v)))
  out)

(defn- arg [opts k] (let [v (opts k)] (if (= v :nil) nil v)))

(defn add-job
  "The whole of (cron/add) behind an explicit clock: parse, make the record
  and its session, pin the model, persist, poke. The job."
  [schedule the-prompt &named name cwd timeout-minutes model provider check at origin]
  (check-prompt the-prompt)
  (valid-check check)
  (refuse-from-job-session)
  (when (>= (length jobs) (settings :most-jobs))
    (refuse "the registry holds at most " (settings :most-jobs) " jobs; (cron/remove \"id\") one first"))
  (def at (or at (now)))
  (def parsed (parse-schedule schedule at))
  (def origin (or origin (calling-session)))
  (def id (unused-id (slug (or name the-prompt))))
  (def job @{:id id :name (or name id) :schedule parsed :prompt the-prompt
             :cwd (or cwd (when (session-exists? origin) ((turn/session origin) "cwd")) (os/cwd))
             :session (string "cron-" id) :state :active :next-at (next-fire parsed at)
             :fires 0 :last nil :failures 0 :created-at at :origin origin
             :timeout (when timeout-minutes (timeout-seconds-from-minutes timeout-minutes))
             :check check :report nil
             :target (when (or model provider) (table ;(kvs {"provider" provider "model" model})))})
  (ensure-job-session job)
  (array/push jobs job)
  (persist-jobs)
  (poke)
  # A schedule fires whether or not a shell is open: the organism outliving
  # its last shell is the organism's to arrange, once.
  (organism/keep-running (string "the cron job " (job :name)))
  job)

(defn add
  "(cron/add SCHEDULE PROMPT :name :cwd :timeout-minutes :model :provider :check):
  schedule PROMPT. Answers the job's id, schedule, next fire and session."
  [schedule the-prompt & args]
  (def o (named-args args [:name :cwd :timeout-minutes :model :provider :check] "cron/add"))
  (def job (add-job schedule the-prompt :name (arg o :name) :cwd (arg o :cwd) :timeout-minutes (arg o :timeout-minutes)
                    :model (arg o :model) :provider (arg o :provider) :check (arg o :check)))
  (string "job " (job :id) " added: " ((job :schedule) :display) (if (job :check) ", gated by its check" "")
          "; next fire " (next-text job) "; session " (job :session)))

(defn list-jobs "(cron/jobs): every job, one line each." [] (jobs-text))

(defn show "(cron/show ID): the whole record of job ID." [id] (job-text (require-job id)))

(defn- after-mutation [&opt no-poke] (persist-jobs) (unless no-poke (poke)))

(defn edit
  "(cron/edit ID :schedule :prompt :name :cwd :timeout-minutes :check): change
  job ID in place. A new schedule counts from now; :check nil drops the check."
  [id & args]
  (refuse-from-job-session)
  (def job (require-job id))
  (refuse-wake-job job "edit")
  (def o (named-args args [:schedule :prompt :name :cwd :timeout-minutes :check] "cron/edit"))
  (when-let [s (arg o :schedule)]
    (def at (now))
    (def parsed (parse-schedule s at))
    (put job :schedule parsed)
    (put job :next-at (next-fire parsed at))
    (when (and (job :next-at) (= :done (job :state))) (put job :state :active)))
  (when-let [p (arg o :prompt)] (check-prompt p) (put job :prompt p))
  (when-let [n (arg o :name)] (put job :name n))
  (when-let [c (arg o :cwd)] (put job :cwd c))
  (when-let [m (arg o :timeout-minutes)] (put job :timeout (timeout-seconds-from-minutes m)))
  (when (has-key? o :check) (put job :check (valid-check (arg o :check))))
  (after-mutation)
  (job-text job))

(defn pause "(cron/pause ID): hold job ID; it fires nothing until resumed." [id]
  (def job (require-job id))
  (if (= :paused (job :state))
    (string "job " (job :id) " is already paused")
    (do (put job :state :paused)
      (after-mutation)
      (string "job " (job :id) " paused"))))

(defn resume "(cron/resume ID): let job ID fire again, from the next due instant after now." [id]
  (refuse-from-job-session)
  (def job (require-job id))
  (refuse-wake-job job "resume")
  (def next (next-fire (job :schedule) (now)))
  (unless next
    (refuse "job " (job :id) " has no fire left (" ((job :schedule) :display) "); (cron/edit " (lisp-quote (job :id)) " :schedule ...) gives it one"))
  # One that never stopped keeps its next fire, only its failures forgotten.
  (def already (= :active (job :state)))
  (put job :state :active)
  (unless already (put job :next-at next))
  (put job :failures 0)
  (after-mutation)
  (string "job " (job :id) (if already " is already active" " resumed") "; next fire " (next-text job)))

(defn remove "(cron/remove ID): forget job ID. Its session and transcript stay." [id]
  (refuse-from-job-session)
  (def job (require-job id))
  (set jobs (filter |(not= $ job) jobs))
  (after-mutation)
  (string "job " (job :id) " removed; its session " (job :session) " keeps its history"))

(defn run "(cron/run ID [EXTRA]): fire job ID now, beside its schedule; EXTRA rides as run context." [id &opt extra]
  (refuse-from-job-session)
  (def job (require-job id))
  (refuse-wake-job job "run")
  (def fire (fire-job job (now) :extra extra :manual true))
  (after-mutation true)
  (if fire
    (string "job " (job :id) " fired into session " (job :session) (if (fire :turn-id) (string " (turn " (fire :turn-id) ")") ""))
    (string "job " (job :id) " not fired: " (last-text job))))

(defn runs "(cron/runs ID [LIMIT]): the last LIMIT outcomes of job ID, newest first." [id &opt limit]
  (def job (require-job id))
  (unless (store-open?) (refuse "no store is open; nothing to read"))
  (def ended (reverse (filter |(index-of ($ "type") store/terminal-kinds)
                              (store/session-events (organism/store) (job :session)))))
  (def shown (array/slice ended 0 (min (length ended) (or limit 10))))
  (if (empty? shown)
    (string "job " (job :id) " has not run yet")
    (string/join (seq [e :in shown
                       :let [p (or (e "payload") {})
                             detail (case (e "type") "turn.failed" (p "error") "turn.cancelled" (p "reason"))]]
                   (string (e "occurred_at") "  " (e "type")
                           (if (and (string? detail) (not (empty? detail))) (string "  " (first-line detail line-limit)) "")))
                 "\n")))

# ------------------------------------------------------------------ /cron

(def no-jobs-line "No cron jobs: ask the agent for one, as in “every weekday at 9am, sum up my inbox”")

(defn- summary-order [js]
  [;(sort-by |(or ($ :next-at) math/int-max) (filter |(= :active ($ :state)) js))
   ;(filter |(not= :active ($ :state)) js)])

(defn- next-phrase [job] (if (job :next-at) (string "next " (at-text (job :next-at))) "no fire left"))
(defn- last-phrase [job]
  (if-let [l (job :last)] (string "last " (l :status) " " (string/slice (local-text (l :at)) 5)) "never fired"))

(defn summary-text
  "The bare /cron answer: how many jobs, then one line per job (the first
  three, soonest first)."
  []
  (if (empty? jobs) no-jobs-line
    (let [ordered (summary-order jobs)
          shown (array/slice ordered 0 (min 3 (length ordered)))]
      (string "cron: " (plural (length ordered) "job") "\n"
              (string/join (seq [job :in shown]
                             (string "- " (job :id) " — " (job :state) ", "
                                     (if (= :active (job :state)) (next-phrase job) (last-phrase job))))
                           "\n")
              (if (> (length ordered) 3) (string "\n+" (- (length ordered) 3) " more in /cron jobs") "")))))

(defn- refuse-tail
  "Refuse the words TAIL after VERB, which takes none of them; USAGE says
  what it takes."
  [verb tail usage]
  (error (verbs/extra-words-text verb tail usage)))

(defn slash
  "The answer to one /cron invocation.  A word it does not take, a verb
  without its job, or a verb the job refuses is raised: the shell keeps the
  line to fix, a room says `/cron: …'."
  [args session-id]
  (def [ws unclosed] (verbs/typed-words args))
  (when unclosed (error unclosed))
  (def typed (first ws))
  (def by-id ["show" "run" "pause" "resume" "remove"])
  # Begun (`jo', `pa') as every command's choice is read.
  (def head (when typed (or (first (verbs/resolve-choice typed ["jobs" "list" ;by-id])) (string/ascii-lower typed))))
  (def id (get ws 1))
  (try
    (cond
      (nil? head) (summary-text)
      (and (index-of head ["jobs" "list"]) (> (length ws) 1))
      (refuse-tail typed (array/slice ws 1) (string "/cron " head " takes nothing after it"))
      (index-of head ["jobs" "list"]) (if (empty? jobs) no-jobs-line (jobs-text))
      (and (nil? id) (index-of head by-id))
      (error (string head " takes a job's id: /cron " head " ID; " (ids-text)))
      (and (index-of head by-id) (> (length ws) 2))
      (refuse-tail typed (array/slice ws 2) (string "/cron " head " takes one job's id"))
      (and (index-of head by-id) (not (job-named id)))
      (let [[one some] (verbs/resolve-choice id (map |($ :id) jobs))
            near (if one [one] some)]
        (error (verbs/no-such-text "job" id (if near (util/capitalized (ids-text)) (ids-text)) :command "cron" :near near)))
      (= head "show") (show id)
      (= head "run") (with-dyns [:nc/ctx @{:session-id session-id} :cron/wake-on "/wake on"] (run id))
      (= head "pause") (pause id)
      (= head "resume") (with-dyns [:nc/ctx @{:session-id session-id} :cron/wake-on "/wake on"] (resume id))
      (= head "remove") (with-dyns [:nc/ctx @{:session-id session-id}] (remove id))
      (error (verbs/no-choice-text "cron" typed ["jobs" "show ID" "run ID" "pause ID" "resume ID" "remove ID"])))
    ([e] (let [t (string e)] (error (if (string/has-prefix? "CRON-ERROR: " t) (string/slice t 12) e))))))

# ------------------------------------------------------------------ manual

(def primer
  ``Scheduled prompts are available through the cron cell: Janet functions named cron/..., called
through eval. Every one returns a string; every refusal is an error that starts CRON-ERROR with the reason.
  (cron/add "schedule" "prompt" :name :cwd :timeout-minutes :model :provider :check)   schedule one.
      Schedules: "30m" / "every 2h" / "every hour" (recurring interval); "in 45m" (once, that
      far from now); "at 17:30" (once, the next such time); "every day at 9am" / "weekdays at
      9:30" / "every monday 9am" / "every mon,wed at 18:00" (recurring, wall clock); five-field
      cron "0 9 * * 1-5"; an ISO time "2026-09-10T09:00" (once). Wall-clock times are the
      machine's local time. :cwd defaults to this session's directory; :model / :provider pin
      the job's session to that model.
  (cron/jobs) or (cron/list)   one line per job: id, state, schedule, next fire (wall time and
      time left), last outcome.
  (cron/show "id")   the whole record.   (cron/runs "id" 10)   the last outcomes.
  (cron/edit "id" :schedule :prompt :name :cwd :timeout-minutes :check)   (cron/pause "id")
  (cron/resume "id")   (cron/remove "id")   (cron/run "id" "extra context") fires now.
Each job runs in its own durable session, cron-<id>: its transcript is the record. A fire's
whole final answer is sent to the session that scheduled the job as its next request - one
user message, the fire line then the answer - which starts a turn there, or queues behind the
turn it is running. Never poll for it: end your turn, and it arrives as the next one.
Its first line also stands on every attached shell as a notice under cron:<id>; a fire that
answers exactly SILENT, or nothing at all, sends nothing. A fire's time limit (:timeout-minutes,
default 10) is its turn's budget: past it the fire's tool calls are refused and it answers with
what it has. A job whose fires fail 3 times in a row (the section's pause_after_failures)
pauses itself, and the session that scheduled it is told once, with the last failure;
(cron/resume "id") runs it again. A job's own session cannot add, edit, resume, run or
remove jobs.
A job that waits on something - a build, a file, a reply - takes :check "shell command": the
command runs before each scheduled fire, in the job's cwd, at no model cost. Exit 0 fires,
with the command's output as run context; exit 1 lets the instant pass with no turn (the
job's last outcome reads quiet); any other exit, or a command past the section's
check_timeout_seconds (60), is a failed check, counted toward the pause like a failed fire.
grep -q, test and [ ] answer 0 or 1 already: :check "grep -q 'board done' run.log".
(cron/edit "id" :check nil) drops it; (cron/run "id") fires without it.

Wake-ups of its own: (cron/wake :on :min "15m" :max "4h" :allowance 2 :calls 40) turns on
one wake job, "wake", whose turns nobody types; (cron/wake :off) stops it until the next :on,
(cron/wake :status) reads it, (cron/wake :now) wakes it once. Before each wake a check in Janet,
at no cost, skips it when the allowance (dollars per 24 hours) is spent or unknown, or when
nothing changed and the longest gap has not run out. A wake turn reads what changed since
the last one, may only read (its writes are refused), answers SILENT when nothing is worth a
line, and may pick its next wake with (cron/wake-next "2h" "why") inside the bounds.``)

# ------------------------------------------------------------------ entry

(defn budget-hook
  "Advice on turn-budget: a turn in a job's session runs under the job's timeout."
  [next turn]
  (if-let [job (find |(= (turn :session-id) ($ :session)) jobs)]
    # A wake's turn is also held to its tool calls (wake.janet).
    (if (job :wake)
      {:seconds (job-timeout-seconds job) :calls (get-in job [:wake :calls])}
      {:seconds (job-timeout-seconds job)})
    (next turn)))

(var- unlisten nil)

(defn- section-integer [section key dflt least]
  (def v (get section key))
  (cond (nil? v) dflt
        (and (int? v) (>= v least)) v
        (error (string "cron: " key " must be an integer of at least " least ", got " (string/format "%j" v)))))

(defn stop-cell
  "Stop the ticker and the observer; write the registry. Idempotent."
  []
  # The ticker ends when its channel is no longer the cell's: poked awake, it
  # sees that and returns.
  (def chan poke-chan)
  (set poke-chan nil)
  (when (and chan (zero? (ev/count chan))) (ev/give chan true))
  (set ticker-fiber nil)
  (when unlisten (unlisten) (set unlisten nil))
  (when (and loaded (store-open?)) (persist-jobs))
  (set loaded false)
  (set inflight @[])
  (set checks @[])
  (set jobs @[])
  true)

(defn start-cell
  "Read the section, load the registry, observe the store, start the ticker:
  its first tick runs at once, so a report or a fire owed through a restart
  goes now."
  [section]
  (stop-cell)
  (def section (if (dictionary? section) section {}))
  (put settings :timeout-minutes (section-integer section "timeout_minutes" 10 1))
  (put settings :pause-after-failures (section-integer section "pause_after_failures" 3 0))
  (put settings :check-timeout-seconds (section-integer section "check_timeout_seconds" 60 1))
  (load-jobs)
  (when (store-open?)
    (set unlisten (store/listen (organism/store) observe)))
  (set poke-chan (ev/chan 1))
  (when (settings :ticker)
    (def chan poke-chan)
    (set ticker-fiber (ev/go (fn [] (ticker-loop chan)))))
  (def active (count |(= :active ($ :state)) jobs))
  (when (pos? active)
    (organism/keep-running (string active " cron job" (if (= 1 active) "" "s"))))
  stop-cell)
