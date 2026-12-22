# wake -- turns nobody typed: the one wake job, its own clock, its gates,
# its observe level, its spend, and the news it wakes on. Loaded after
# cell.janet; the cell's declaration closes this file.
#
# SPDX-License-Identifier: MIT
#
# Ported from nodecode-cron in the cells hub (github.com/nodecode-ai/cells,
# tools/nodecode-cron: wake.lisp, observe.lisp, wake-sources.lisp,
# wake-digest.lisp, MIT).
#
# A wake is a cron job of its own kind: the job "wake", one per home, that
# the operator turns on with bounds -- the shortest and longest gap between
# wakes, a dollar allowance per 24 hours, a tool-call limit -- and that then
# keeps its own clock. A wake turn may pick its next wake with
# (cron/wake-next "2h" "why"), held to the bounds: the one verb a job's own
# session may call, and only on its own job. A wake that picks nothing
# doubles the gap after a silent or failed wake, up to the longest, and
# resets it to the shortest after one that spoke. Events never wake it: they
# wait as news for the next due instant.
#
# The gates run in Janet before any model call, so a gate that holds costs
# nothing. An allowance spent -- or a spend the store cannot price while an
# allowance is set -- skips the fire. A due instant the wake did not ask
# for, with no news since the last admitted wake and the longest gap not yet
# run out, skips it too and doubles the gap. News is what `wake-sources'
# report since the cursor, which moves only when a fire is admitted.
#
# The level: observe only. In the wake's session every tool call passes
# `wake-call-refusal' first (the cell's hook on turn/tool-call), which
# refuses writes by a whitelist walk of the snippet's forms. It is a check
# inside this process, as every in-image guard is: it catches a wake that
# drifts, it does not hold one that rewrites the hook. What holds against
# that is outside the process: the provider's prepaid balance.

(def wake-id "The id, name and slug of the one wake job." "wake")

(def wake-defaults "Bounds a first (cron/wake :on) takes for every one it does not name."
  {:min (* 15 60) :max (* 4 3600) :calls 40})

(def wake-prompt
  "What every wake turn is asked."
  ``No one asked for this turn; it is yours. What changed since your last wake, what did you
promise and not yet do, what is worth understanding, checking or preparing? The run context
below names the news, your bounds and your spend: context, not a checklist.

This wake may only read: look, check, think. Its writes are refused, so when something should
be changed, say what and why. Do not manufacture activity. When nothing is worth a line,
answer exactly SILENT. When something is worth the operator's attention, or is a decision
only they can make, answer with it in a few lines: that answer goes to the session that
turned wakes on.

Before you end you may pick when to wake next: (cron/wake-next "2h" "why"), held to the
operator's bounds. Without it the gap doubles after a silent wake and resets after one that
spoke.``)

(def wake-settings
  "The wake's tunables (upstream's parameters); a test may move them."
  @{:jitter (fn [span] (math/floor (* (math/random) (max 1 span))))
    :wait-threshold (* 2 60 60)
    :watched-folders @[]
    :source-cap 8
    :line-cap 200
    :spend-scan 5000})

# ------------------------------------------------------------ the record

(defn wake-get [job key] (get (or (job :wake) {}) key))

(defn wake-put
  "Set each KEY VALUE on JOB's wake table; a nil value drops the key."
  [job & kvs]
  (unless (job :wake) (put job :wake @{}))
  (each [k v] (partition 2 kvs) (put (job :wake) k v)))

(defn wake-job "The wake job, or nil." []
  (def job (find-job wake-id))
  (when (and job (job :wake)) job))

(defn wake-session? "Whether SESSION is the wake job's own session." [session]
  (def job (wake-job))
  (truthy? (and job (string? session) (= session (job :session)))))

(defn wake-firing [job] (find |(= (job :id) ($ :job-id)) inflight))

(defn wake-clamp [job seconds] (max (wake-get job :min) (min (wake-get job :max) seconds)))

(defn wake-safety-next
  "Where a fired wake's clock stands until its fire settles: its longest gap."
  [job at]
  (+ at (wake-get job :max)))

(defn- push-text "Push each of XS onto BUF as text (a number as its digits, not a byte)." [buf & xs]
  (buffer/push buf (string ;xs)))

(defn usd [amount] (string/format "$%.2f" amount))

(defn seconds-from
  "VALUE -- \"15m\", \"2h\", \"in 90m\", \"1h 30m\" or whole seconds -- as seconds,
  or a refusal naming WHAT."
  [value what]
  (def seconds
    (cond (and (int? value) (pos? value)) value
          (string? value)
          (let [t (string/ascii-lower (trimmed value))]
            (parse-duration (if (string/has-prefix? "in " t) (string/slice t 3) t)))))
  (unless (and (int? seconds) (pos? seconds))
    (refuse what ": cannot read " (string/format "%j" value) " as a duration (\"15m\", \"2h\", \"1h 30m\")"))
  seconds)

(defn wake-display [job]
  (string "wake, " (duration-text (wake-get job :min)) "-" (duration-text (wake-get job :max))))

# ------------------------------------------------------------------ news
#
# Each source is a function of one argument, the instant of the last
# admitted wake, answering a list of one-line strings -- what it saw change
# since -- or :unavailable; one that raises reads as unavailable. Every
# fact is reported once: a source reads only what crossed into the window
# (SINCE, now], so a cursor that moves on admission never shows a line
# twice and a skipped tick loses nothing.

(defn- one-line-cap [text n]
  (def line (string/join (words (string/replace-all "\n" " " (string text))) " "))
  (if (> (length line) n) (string (string/slice line 0 (- n 3)) "...") line))

(defn cap-lines
  "LINES clipped to one line each, at most the source cap of them, and a
  count of the rest."
  [lines]
  (def cap (wake-settings :source-cap))
  (def clipped (map |(one-line-cap $ (wake-settings :line-cap)) lines))
  (def extra (- (length clipped) cap))
  (if (pos? extra) [;(array/slice clipped 0 cap) (string "... and " extra " more")] clipped))

(defn in-window? "Whether AT falls in (SINCE, NOW]." [at since now]
  (and at (> at since) (<= at now)))

(defn age-text [seconds]
  (def hours (math/floor (/ seconds 3600)))
  (if (pos? hours) (string hours "h") (string (math/floor (/ (% seconds 3600) 60)) "m")))

(defn event-epoch "The unix second an event's occurred_at names." [e] (util/iso-epoch (e "occurred_at")))

(defn wake-source-cron-outcomes
  "The other jobs whose newest outcome since SINCE failed, was cancelled,
  missed its instant, overran or was not fired."
  [since]
  (seq [job :in jobs
        :let [l (job :last)]
        :when (and (nil? (job :wake)) l (> (l :at) since)
                   (index-of (l :status) ["failed" "cancelled" "missed" "overrun" "error"]))]
    (string "cron " (job :id) " " (l :status) " at " (local-text (l :at)) (if (l :line) (string ": " (l :line)) ""))))

# --- CI runs gone red: the prs cell's repositories

(defn red-run-lines
  "One line per failed run in RUNS (GitHub's workflow_runs objects) of REPO
  that finished in (SINCE, NOW]."
  [repo runs since now]
  (seq [run :in runs
        :let [finished (util/iso-epoch (run "updated_at"))
              pulls (or (run "pull_requests") [])]
        :when (and (= "failure" (run "conclusion")) (in-window? finished since now))]
    (string "CI red: " repo " " (run "name") " on " (run "head_branch")
            (string/join (map |(string " #" ($ "number")) pulls)) " -- " (run "html_url"))))

(defn- cell-binding [cell name]
  (def e (get (or (get-in cells/state [:cells cell :env]) {}) (symbol name)))
  (when e (if (e :ref) ((e :ref) 0) (e :value))))

(defn wake-source-red-checks
  "Failed CI runs on the prs cell's repositories since SINCE; nil when that
  cell is not loaded."
  [since]
  (when (= :loaded (get-in cells/state [:cells "prs" :status]))
    (def prs-settings (cell-binding "prs" "settings"))
    (def api (cell-binding "prs" "api"))
    (def at (now))
    (cap-lines
      (seq [repo :in (or (get prs-settings :repos) [])
            line :in (red-run-lines repo (or (get (first (api "GET" (string "/repos/" repo "/actions/runs?status=failure&per_page=30")))
                                                  "workflow_runs") [])
                                    since at)]
        line))))

# --- answers waiting on their person: the session.waits mark

(defn wait-lines
  "One line per session in SESSIONS ({:id :title :waits :updated-at}) whose
  answer has waited on its person past the threshold, crossing it in
  (SINCE, NOW]."
  [sessions since now]
  (seq [s :in sessions
        :let [waits (s :waits) quiet (when waits (s :updated-at))]
        :when (and quiet (in-window? (+ quiet (wake-settings :wait-threshold)) since now))]
    (string "waiting on its person " (age-text (- now quiet)) ": "
            (if (empty? (or (s :title) "")) (s :id) (s :title))
            (if (empty? waits) "" (string " -- " waits)))))

(defn waiting-sessions
  "The sessions whose newest turn marked its answer as waiting on its person
  (a session.waits fact no later turn began after): {:id :title :waits
  :updated-at}."
  []
  (def st (organism/store))
  (seq [e :in (store/events-of-type st "session.waits")
        :let [sid (e "session_id") s (store/session st sid)]
        :when (and s (= (e "seq") (last (filter |(let [ev (store/event st $)]
                                                      (index-of (ev "type") ["session.waits" "turn.started"]))
                                                  (s :seqs)))))]
    {:id sid :title (s "title") :waits (or (get-in e ["payload" "question"]) "")
     :updated-at (util/iso-epoch (s :updated-at))}))

(defn wake-source-waits "Answers that started waiting too long on their person since SINCE." [since]
  (when (store-open?) (cap-lines (wait-lines (waiting-sessions) since (now)))))

# --- our own promises

(def promise-scan
  "A sentence that promises a later look, said by the agent itself."
  (regex/compile ``\b(?:I'll|I will|I'm going to|we'll|we will)\s+(?:\S+\s+){0,2}?(?:keep an eye|check back|follow up|report back|let you know|circle back)``
                 :icase true))

(defn own-session?
  "Whether SESSION-ID is a cron job's own session, a wake's included: its
  promises are its own to keep."
  [session-id]
  (string/has-prefix? "cron-" (string session-id)))

(defn promise-lines
  "One line per row in ROWS ({:seq :session-id :title :at :text}) an
  assistant said in (SINCE, NOW] that promises a later look, quoting the
  promise from where it starts."
  [rows since now]
  (def seen @{})
  (seq [row :in rows
        :when (and (in-window? (row :at) since now) (not (own-session? (row :session-id))) (not (seen (row :seq))))
        :before (put seen (row :seq) true)
        :let [hit (regex/find promise-scan (or (row :text) ""))]
        :when hit]
    (string "promised in " (if (empty? (or (row :title) "")) (row :session-id) (row :title)) ": "
            (string/slice (row :text) (hit 0)))))

(defn wake-source-promises "Follow-ups our own answers promised since SINCE, from every session's log." [since]
  (when (store-open?)
    (def st (organism/store))
    (def at (now))
    (cap-lines
      (promise-lines
        (seq [e :in (store/events-of-type st "turn.assistant_message_completed")
              :let [t (event-epoch e)]
              :when (in-window? t since at)]
          {:seq (e "seq") :session-id (e "session_id") :at t
           :title (get (store/session st (e "session_id")) "title")
           :text (string/join (seq [b :in (or (get-in e ["payload" "blocks"]) []) :when (= "text" (b "type"))] (b "text")) "")})
        since at))))

# --- watched folders

(defn folder-lines "One line per file directly in FOLDER written in (SINCE, NOW]." [folder since now]
  (unless (util/dir? folder) (error (string "watched folder " folder " does not exist")))
  (seq [name :in (util/list-dir folder)
        :let [p (util/path-join folder name)]
        :when (and (util/file? p) (in-window? (os/stat p :modified) since now))]
    (string "changed: " p)))

(defn wake-source-folders "Files changed since SINCE in the watched folders; nil when none is named." [since]
  (def at (now))
  (cap-lines (seq [f :in (wake-settings :watched-folders) line :in (folder-lines f since at)] line)))

# --- turns and goals that ended: the inward half

(def turn-end-kinds "The event kinds that end a turn: done, failed, stopped."
  ["turn.completed" "turn.failed" "turn.cancelled"])

(def- bracket-re (regex/compile ``\[m\d+(?: [^\]\s]+)*\]?:?``))

(defn clean-title
  "TITLE without the adapter's [m.. u.. r.. time] bracket a channel session's
  first line carries, on one line."
  [title]
  (def text (string (or title "")))
  (def out @"")
  (var at 0)
  (each [a b] (regex/find-all bracket-re text)
    (push-text out (string/slice text at a))
    (set at b))
  (push-text out (string/slice text at))
  (string/trim (one-line-cap (string out) 80) " :"))

(defn session-namer
  "A function from a session id to its cleaned title and the id, or the id
  alone when it has no title."
  []
  (def st (organism/store))
  (fn [id]
    (def title (clean-title (get (store/session st id) "title")))
    (if (empty? title) id (string title " (" id ")"))))

(defn counted-session?
  "Whether SESSION-ID's turns are news to a wake: not a cron job's own
  session, not a fork."
  [session-id]
  (not (or (own-session? session-id)
           (and (store-open?) (= "fork" (get (store/session (organism/store) session-id) "kind"))))))

(defn turn-lines
  "One line per counted session among ROWS -- [SESSION-ID KIND COUNT LAST]
  -- newest ending first."
  [rows now &opt name]
  (def name (or name identity))
  (def sessions @{})
  (each [session kind count at] rows
    (when (counted-session? session)
      (unless (sessions session) (put sessions session @[0 0 0 nil]))
      (def e (sessions session))
      (put e 0 (+ (e 0) count))
      (case kind "turn.failed" (put e 1 (+ (e 1) count)) "turn.cancelled" (put e 2 (+ (e 2) count)))
      (when (and at (or (nil? (e 3)) (> at (e 3)))) (put e 3 at))))
  (seq [[session [ended failed stopped at]] :in (sort-by |(- (or (get-in $ [1 3]) 0)) (pairs sessions))]
    (string "turns in " (name session) ": " ended " ended"
            (if (pos? failed) (string ", " failed " failed") "")
            (if (pos? stopped) (string ", " stopped " stopped") "")
            (if at (string ", the last " (age-text (max 0 (- now at))) " ago") ""))))

(defn wake-source-turns "The sessions whose turns ended since SINCE, and how." [since]
  (when (store-open?)
    (def at (now))
    (def grouped @{})
    (each e (store/events-of-type (organism/store) turn-end-kinds)
      (def t (event-epoch e))
      (when (in-window? t since at)
        (def k [(e "session_id") (e "type")])
        (unless (grouped k) (put grouped k @[(e "session_id") (e "type") 0 nil]))
        (def row (grouped k))
        (put row 2 (inc (row 2)))
        (when (or (nil? (row 3)) (> t (row 3))) (put row 3 t))))
    (def rows (values grouped))
    (unless (empty? rows) (cap-lines (turn-lines rows at (session-namer))))))

(defn goal-lines
  "One line per goal.ended row in ROWS -- [SESSION-ID PAYLOAD] -- in a
  counted session. CONDITION reads a goal id's condition, or nil."
  [rows &opt name condition]
  (def name (or name identity))
  (def condition (or condition (fn [_] nil)))
  (seq [[session p] :in rows :when (counted-session? session)
        :let [goal (p "goal") detail (p "detail") c (when goal (condition goal))]]
    (string "goal " (or (p "reason") "ended") (if (p "by") (string " by " (p "by")) "") " in " (name session)
            (if c (string ": " c) "")
            (if (and (string? detail) (not (empty? detail))) (string " -- " detail) ""))))

(defn goal-condition "Goal GOAL's condition, from its goal.set fact, or nil." [goal]
  (when-let [e (find |(= goal (get-in $ ["payload" "goal"])) (store/events-of-type (organism/store) "goal.set"))]
    (get-in e ["payload" "condition"])))

(defn wake-source-goals "The goals that ended since SINCE: how, by whom, on what." [since]
  (when (store-open?)
    (def at (now))
    (def rows (seq [e :in (store/events-of-type (organism/store) "goal.ended")
                    :when (in-window? (event-epoch e) since at)]
                [(e "session_id") (or (e "payload") {})]))
    (unless (empty? rows) (cap-lines (goal-lines rows (session-namer) goal-condition)))))

(def wake-sources
  "[LABEL F] per source the wake reads, in order; a layer may push one."
  @[["cron-outcomes" wake-source-cron-outcomes]
    ["red-checks" wake-source-red-checks]
    ["waits" wake-source-waits]
    ["promises" wake-source-promises]
    ["folders" wake-source-folders]
    ["turns" wake-source-turns]
    ["goals" wake-source-goals]])

(defn wake-news
  "[NEWS GAPS]: the lines the sources report since SINCE, and one line for
  each source that could not say. Only NEWS counts toward waking."
  [since]
  (def news @[])
  (def gaps @[])
  (each [label f] wake-sources
    (try
      (let [lines (f since)]
        (if (= lines :unavailable)
          (array/push gaps (string label ": unavailable"))
          (each line (or lines []) (array/push news (first-line (string line) line-limit)))))
      ([e] (array/push gaps (string label ": unavailable (" (first-line (string e) 160) ")")))))
  [news gaps])

(defn wake-read-news
  "When the wake job is due at AT -- or on, under ANY -- what its sources
  report since its cursor, as [SINCE NEWS GAPS]; else nil."
  [at &named any]
  (def job (wake-job))
  (def since (and job (= :active (job :state))
                  (or any (and (job :next-at) (<= (job :next-at) at)))
                  (or (wake-get job :cursor) (job :created-at))))
  (when since
    (def [news gaps] (wake-news since))
    [since news gaps]))

# ----------------------------------------------------------------- spend

(defn wake-session-tree
  "SESSION and every session whose parent chain reaches it."
  [session]
  (def st (organism/store))
  (def children @{})
  (each s (store/sessions st)
    (when-let [p (s "parent")]
      (unless (children p) (put children p @[]))
      (array/push (children p) (s :id))))
  (def out @[session])
  (var i 0)
  (while (and (< i (length out)) (< (length out) 4096))
    (each c (get children (out i) []) (unless (index-of c out) (array/push out c)))
    (++ i))
  out)

(defn wake-spent-24h
  "[SPENT KNOWN UNPRICED ROUNDS]: USD SESSION and every session under it
  spent in the day before AT, voided attempts counted (they were paid
  for). SPENT is nil when that is not known -- a round with no price, more
  rounds than one read takes, or no store: unknown is never read as zero."
  [session at]
  (try
    (if (not (store-open?))
      [nil nil nil nil]
      (do
        (def st (organism/store))
        (def from (- at 86400))
        (var known 0)
        (var unpriced 0)
        (var rounds 0)
        (var cut false)
        (each id (wake-session-tree session)
          (def events (reverse (filter |(= "turn.usage" ($ "type")) (store/session-events st id))))
          (when (> (length events) (wake-settings :spend-scan)) (set cut true))
          (each e (array/slice events 0 (min (length events) (wake-settings :spend-scan)))
            (def t (event-epoch e))
            (when (and t (> t from) (<= t at))
              (++ rounds)
              (def p (or (e "payload") {}))
              (if (= true (p "cost_known"))
                (+= known (or (p "cost_usd") 0))
                (++ unpriced)))))
        [(when (and (zero? unpriced) (not cut)) known) known unpriced rounds]))
    ([_] [nil nil nil nil])))

(var wake-spend
  "The spend the money gate and the status read: (SESSION AT) ->
  [SPENT KNOWN UNPRICED ROUNDS]; the seam a test stubs."
  (fn [session at] (wake-spent-24h session at)))

# --------------------------------------------------------- the due instant

(defn wake-skip
  "Pass the due instant without a fire: record why, and set the next one --
  the doubled gap after a quiet check, the longest gap after a money gate."
  [job at status &named detail backoff warn]
  (def gap (if backoff (min (wake-get job :max) (* 2 (wake-get job :gap))) (wake-get job :gap)))
  (wake-put job :gap gap :cause :timer :asked nil)
  (put job :next-at (+ at (if backoff gap (wake-get job :max))))
  (put job :last @{:at at :status "skipped" :line (string status (if detail (string ": " detail) ""))})
  (when warn (post job :warning (string "cron wake skipped: " status (if detail (string ": " detail) ""))))
  nil)

(defn wake-context
  "The run context a wake's prompt carries: the cause, the last wake, the
  bounds, the spend, then the news."
  [job at news gaps spent]
  (def since (wake-get job :cursor))
  (def allowance (wake-get job :allowance))
  (def out @"")
  (push-text out "wake " (inc (or (wake-get job :wakes) 0)) "; cause: "
               (case (wake-get job :cause) :asked "the time you picked" :now "the operator woke you" "your clock")
               (if (and (= :asked (wake-get job :cause)) (wake-get job :why)) (string " (" (wake-get job :why) ")") "")
               "\n")
  (push-text out "last wake: " (if since (left-text since at) "none yet")
               (if-let [s (wake-get job :said-at)] (string "; last said (" (left-text s at) ")") "")
               (if-let [s (wake-get job :said)] (string ": " s) "") "\n")
  (push-text out "bounds " (duration-text (wake-get job :min)) " to " (duration-text (wake-get job :max))
               ", gap now " (duration-text (wake-get job :gap)) ", " (wake-get job :calls) " tool calls a wake\n")
  (push-text out "spend over 24h: " (if spent (usd spent) "unknown")
               (if allowance (string " of an allowance of " (usd allowance)) "") "\n")
  (if (empty? news)
    (push-text out "no news since " (if since (local-text since) "the wakes began") "\n")
    (do (push-text out "news since " (if since (local-text since) "the wakes began") ":\n")
      (each n news (push-text out "- " n "\n"))))
  (unless (empty? gaps) (push-text out "could not read: " (string/join gaps "; ") "\n"))
  (string out))

(defn wake-due
  "The wake job's due instant at AT -- or the operator's wake, FORCED: the
  money gates, the news gate unless the wake asked for this instant or
  FORCED, then the fire. The fire, or nil when none was submitted."
  [job at &named forced]
  (def session (job :session))
  (def allowance (wake-get job :allowance))
  (def [spent] (wake-spend session at))
  (cond
    (and allowance (nil? spent))
    (wake-skip job at "spend unknown"
               :detail (string "a round of " session " in the last 24h has no price, and the allowance is " (usd allowance))
               :warn true)
    (and allowance (>= spent allowance))
    (wake-skip job at "allowance spent" :detail (string (usd spent) " of " (usd allowance) " in 24h") :warn true)
    (let [since (or (wake-get job :cursor) (job :created-at))
          [news gaps] (if (and wake-read (= (wake-read 0) since)) [(wake-read 1) (wake-read 2)] (wake-news since))]
      # The first wake always fires; after it, the timer's own instants wait
      # for news or the longest gap.
      (if (and (empty? news) (not forced) (not= :asked (wake-get job :cause))
               (wake-get job :fired-at) (< (- at (wake-get job :fired-at)) (wake-get job :max)))
        (wake-skip job at "no news" :backoff true)
        (let [extra (wake-context job at news gaps spent)]
          (wake-put job :asked nil)
          (when-let [fire (fire-job job at :extra extra :manual forced)]
            (wake-put job :cursor at :fired-at at :cause :timer)
            (put job :next-at (wake-safety-next job at))
            fire))))))

(defn wake-settled
  "A wake's fire ended with STATUS and ANSWER at AT: count it, keep what it
  said, set its next instant -- the delay it picked, else the gap doubled
  after a silent or failed wake, the shortest after one that spoke. A wake
  turned off meanwhile stays off."
  [job status answer at]
  (def spoke (and (= status "turn.completed") (not (silent-answer? answer))))
  (def asked (wake-get job :asked))
  (def gap (if spoke (wake-get job :min) (min (wake-get job :max) (* 2 (wake-get job :gap)))))
  (wake-put job :wakes (inc (or (wake-get job :wakes) 0)) :gap gap)
  (when spoke (wake-put job :said (first-line answer line-limit) :said-at at))
  (when (= :active (job :state))
    # The gap counts from the wake's start, so the cadence holds; a picked
    # delay from now. Either way the next wake is at least the shortest gap
    # after this one ended.
    (put job :next-at (max (if asked (+ at asked) (+ (or (wake-get job :fired-at) at) gap))
                           (+ at (wake-get job :min))))
    (wake-put job :cause (if asked :asked :timer) :asked nil))
  (unless asked (wake-put job :why nil)))

(put wake-seam :due wake-due)
(put wake-seam :settled wake-settled)
(put wake-seam :read-news wake-read-news)
(put wake-seam :safety-next wake-safety-next)

# ------------------------------------------------------- the observe level
#
# One tool call of the wake session -> nil (it only reads) or the reason it
# is refused. The test is a WHITELIST walk of the snippet's forms, never a
# list of bad verbs: an operator the walk does not know refuses the call. A
# core function passes only when it is on `pure-operators', a function
# argument only as a passing operator, (fn ...) or |(...) whose body passes,
# an assignment only to a name the snippet bound, a def only inside a scope
# of its own, and sh only with a literal command `wake-sh-refusal' admits.

(def pure-operators
  "The core operators a wake may call: each only computes over its
  arguments. Nothing on it writes, defines, reads code, or turns a computed
  value into a call. (sort mutates its argument; sorted does not.)"
  (tabseq [s :in '[array tuple struct table first last get in get-in slice length reverse keys values
                   pairs kvs map filter reduce find find-index count some all sorted sorted-by distinct
                   frequencies partition interleave flatten mapcat keep take drop take-while drop-while
                   range array/slice tuple/slice group-by partition-by invert zipcoll merge
                   + - * / = not= < > <= >= inc dec min max mod % math/abs math/floor math/ceil
                   math/round math/trunc zero? pos? neg? even? odd? number? int? nat? scan-number
                   string string/join string/split string/trim string/triml string/trimr
                   string/ascii-lower string/ascii-upper string/find string/find-all string/has-prefix?
                   string/has-suffix? string/slice string/replace string/replace-all string/repeat
                   string/format describe keyword symbol
                   string? keyword? symbol? buffer? array? tuple? table? struct? nil? true? false?
                   function? dictionary? indexed? bytes? empty? has-key? has-value? boolean?
                   deep= compare type identity truthy? not hash]]
    s true))

(def function-positions
  "Each walking operator and the zero-based place of its function argument."
  {'map 0 'filter 0 'reduce 0 'find 0 'find-index 0 'count 0 'some 0 'all 0 'sorted-by 0
   'mapcat 0 'keep 0 'take-while 0 'drop-while 0 'group-by 0 'partition-by 0 'sorted 1})

(def wake-read-operators
  "Operators beyond the core a wake may call: the organism's read set
  (help, index, recall-entry, list-evals, $) and cron's own reads, and
  cron/wake-next, the wake's own clock (the one thing it moves, inside the
  owner's bounds)."
  @{'help true 'index true 'recall-entry true 'list-evals true '$ true
    'cron/jobs true 'cron/list true 'cron/show true 'cron/runs true 'cron/wake-next true})

(defn wake-operator? [s] (truthy? (and (symbol? s) (or (wake-read-operators s) (pure-operators s)))))

# The shell: one literal command line, every segment of its pipe a program
# on the table with arguments that only read. No redirection, substitution,
# sequencing, background or escape.

(def sh-refused-characters "Characters that refuse a command line whole." ">`$(){}\\\n\r<")

(def- sh-noise (peg/compile ~(* (any (set " \t")) (+ "2>&1" (* (? (set "12")) ">" (any (set " \t")) "/dev/null")))))

(defn sh-words
  "SEGMENT's words, quotes ' and \" grouping, or :unbalanced."
  [segment]
  (def out @[])
  (var word nil)
  (var q nil)
  (each c segment
    (cond
      q (if (= c q) (set q nil) (buffer/push-byte word c))
      (index-of c [39 34]) (do (set q c) (unless word (set word @"")))
      (index-of c [32 9]) (when word (array/push out (string word)) (set word nil))
      (do (unless word (set word @"")) (buffer/push-byte word c))))
  (if q :unbalanced (do (when word (array/push out (string word))) out)))

(defn- option? [word & names]
  (some |(or (= word $) (and (> (length $) 2) (string/has-prefix? (string $ "=") word))) names))
(defn- any-option [args & names] (find |(option? $ ;names) args))
(defn- dashed? [a] (string/has-prefix? "-" a))

(def sh-plain-readers
  ["ls" "cat" "head" "wc" "grep" "cut" "tr" "date" "uptime" "free" "df"
   "du" "ps" "jq" "stat" "file" "basename" "dirname" "realpath" "readlink"
   "echo" "true" "nproc" "hostname" "id" "pwd" "md5sum" "sha256sum"])

(defn sh-program-refusal
  "nil when WORDS, one pipe segment, only reads; else why not."
  [words]
  (def program (first words))
  (def args (array/slice words 1))
  (cond
    (index-of program sh-plain-readers) nil
    (= program "cd") (when (> (length args) 1) "cd takes one folder")
    (= program "tail") (when (any-option args "-f" "-F" "--follow") "tail follows forever")
    (= program "sort") (when (any-option args "-o" "--output") "sort -o writes a file")
    (= program "uniq") (when (> (count |(not (dashed? $)) args) 1) "uniq with a second file writes it")
    (= program "sed")
    (let [options (filter dashed? args) script (find |(not (dashed? $)) args)]
      (unless (and (deep= options @["-n"]) script (> (length script) 1)
                   (= (chr "p") (last script))
                   (all |(or (<= 48 $ 57) (= $ 44)) (string/slice script 0 -2)))
        "sed runs only as sed -n 'N,Mp' FILE"))
    (= program "gh")
    (unless (and (index-of (get args 0) ["pr" "issue" "run" "release" "repo"])
                 (index-of (get args 1) ["view" "list" "checks" "diff" "status"])
                 (not (any-option args "--web" "-w")))
      (string "gh " (string/join (array/slice args 0 (min 2 (length args))) " ") " is not a read"))
    (= program "rg") (when (any-option args "--pre") "rg --pre runs a program")
    (= program "find")
    (when-let [act (any-option args "-exec" "-execdir" "-ok" "-okdir" "-delete" "-fprint" "-fprint0" "-fprintf" "-fls")]
      (string "find " act " acts"))
    (= program "nvidia-smi")
    (let [plain ["-q" "-L" "-i" "-d" "--query"]
          known |(or (index-of $ plain) (option? $ "--query-gpu" "--query-compute-apps" "--format" "--id"))
          bad (find |(not (or (known $) (all (fn [c] (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (index-of c [44 46 95]))) $))) args)]
      (when (or bad (some |(and (not (known $)) (dashed? $)) args))
        (string "nvidia-smi " (or bad "") " sets the card")))
    (= program "journalctl")
    (when-let [act (any-option args "-f" "--follow" "--rotate" "--vacuum-size" "--vacuum-time" "--vacuum-files"
                               "--flush" "--sync" "--relinquish-var" "--setup-keys" "--update-catalog")]
      (string "journalctl " act " acts or follows"))
    (= program "systemctl")
    (let [verb (find |(not (dashed? $)) args)]
      (unless (index-of verb ["status" "is-active" "is-enabled" "is-failed" "list-units" "list-timers"
                              "list-unit-files" "show" "cat"])
        (string "systemctl " (or verb "") " acts")))
    (= program "git")
    (if (any-option args "-c" "--exec-path" "--config-env")
      "git -c sets a program"
      (do
        (var verb nil)
        (var rest @[])
        (var i 0)
        (while (and (nil? verb) (< i (length args)))
          (def a (args i))
          (cond (index-of a ["-C" "--git-dir" "--work-tree"]) (+= i 2)
                (dashed? a) (++ i)
                (do (set verb a) (set rest (array/slice args (inc i))))))
        (cond
          (index-of verb ["log" "status" "diff" "show" "rev-parse" "ls-files" "blame" "shortlog" "describe"
                          "rev-list" "show-ref" "cat-file" "grep"])
          (when (any-option rest "--output" "-o") (string "git " verb " --output writes a file"))
          (= verb "branch")
          (unless (all |(index-of $ ["-a" "-r" "-v" "-vv" "-l" "--list" "--all" "--remotes" "--show-current"]) rest)
            (string "git branch with " (string/join rest " ") " makes or moves a branch"))
          (string "git " (or verb "") " acts"))))
    (= program "docker")
    (let [verb (find |(not (dashed? $)) args)]
      (cond (index-of verb ["ps" "images" "inspect" "version" "info"]) nil
            (= verb "logs") (when (any-option args "-f" "--follow") "docker logs -f follows forever")
            (= verb "stats") (unless (any-option args "--no-stream") "docker stats streams forever")
            (string "docker " (or verb "") " acts")))
    (string program " is not a reader a wake may run")))

(defn wake-sh-refusal
  "nil when the shell line COMMAND only reads; else the reason it is refused."
  [command]
  (if (not (string? command))
    "sh's command is no literal string"
    (let [line (peg/replace-all sh-noise "" command)
          bad (find |(string/find (string/from-bytes $) line) sh-refused-characters)]
      (if bad
        (string "sh line carries " (string/format "%j" (string/from-bytes bad)) ": a wake runs one plain pipe")
        (do
          (def segments (peg/match ~(any (* (<- (any (if-not (+ "&&" "||" ";" "|") 1))) (? (+ "&&" "||" ";" "|")))) line))
          (var reason nil)
          (each segment (or segments [])
            (unless reason
              (def ws (if (string/find "&" segment) :background (sh-words segment)))
              (set reason
                   (cond (= ws :background) "sh line runs a job in the background"
                         (= ws :unbalanced) "sh line has an unclosed quote"
                         (empty? ws) "sh line has an empty pipe segment"
                         (string/find "/" (first ws)) (string (first ws) ": a wake runs programs by name only")
                         (string/find "=" (first ws)) "sh line sets the environment"
                         (sh-program-refusal ws)))))
          reason)))))

(defn observe-refusal
  "nil when FORM only reads; else the reason. STRINGS is the call's $ table,
  which ($ \"key\") and (sh ($ \"key\")) read."
  [form strings]
  (var budget 4096)
  (defn no [& parts] (error {:wake-refusal (string ;parts)}))
  (defn literal? [x] (or (string? x) (number? x) (keyword? x) (boolean? x) (nil? x)))
  (var walk nil)
  (defn forms [xs bound scope]
    # A def or var binds its name for the forms after it in the same scope.
    (var b bound)
    (each x xs
      (def r (walk x b scope))
      (when (and (tuple? x) (index-of (first x) ['def 'var 'def- 'var-])) (set b [;b ;r]))))
  (defn pattern-names
    "The names a binding pattern binds: a symbol, or a tuple/array of them."
    [p]
    (cond (symbol? p) [p]
          (and (indexed? p) (all |(or (symbol? $) (= $ '&)) p)) (filter |(not= $ '&) p)
          (no "a binding pattern a wake cannot read: " (string/format "%j" p))))
  (defn fn-form [tail bound]
    # (fn name? [params] body...)
    (def tail (if (symbol? (first tail)) (slice tail 1) tail))
    (def params (first tail))
    (unless (and (indexed? params) (all |(and (symbol? $) (not (index-of $ ['&keys]))) params))
      (no "a parameter list a wake cannot read"))
    (forms (slice tail 1) [;bound ;(filter |(not (index-of $ ['& '&opt '&named])) params)] 1))
  (defn function-form [x bound]
    (cond
      (symbol? x) (unless (or (wake-operator? x) (index-of x bound))
                    (no (string x) " is not an operator a wake may call"))
      (and (tuple? x) (= 'fn (first x))) (fn-form (slice x 1) bound)
      (and (tuple? x) (= 'short-fn (first x))) (forms (slice x 1) [;bound '$ '$0 '$1 '$2 '$3 '$&] 1)
      (no (string/format "%j" x) " is called, but is no operator, (fn ...) or |(...)")))
  (defn string-arg [x]
    (cond (string? x) x
          (and (tuple? x) (= '$ (first x)) (= 2 (length x)) (string? (x 1)))
          (let [text (get strings (x 1))] (if (string? text) text (no "($ " (string/format "%j" (x 1)) ") names no string")))))
  (defn call [x bound scope]
    (def head (first x))
    (def args (slice x 1))
    (case head
      'quote nil
      'quasiquote (no "a quasiquote a wake cannot read through")
      'fn (fn-form args bound)
      'short-fn (forms args [;bound '$ '$0 '$1 '$2 '$3 '$&] 1)
      'do (forms args bound 1)
      'upscope (no "upscope reaches the organism's scope")
      ['let] nil
      (cond
        (index-of head ['let 'if-let 'when-let])
        (let [bs (first args)]
          (unless (and (indexed? bs) (even? (length bs))) (no "a malformed " head))
          (var b bound)
          (each [p v] (partition 2 bs) (walk v b 1) (set b [;b ;(pattern-names p)]))
          (forms (slice args 1) b 1))
        (index-of head ['def 'var 'def- 'var-])
        (do (when (zero? scope) (no (string head) " at the top of a snippet defines in the organism"))
          (unless (>= (length args) 2) (no "a malformed " head))
          (walk (last args) bound scope)
          (pattern-names (first args)))
        (= head 'set)
        (do (unless (and (= 2 (length args)) (symbol? (first args)) (index-of (first args) bound))
              (no (string/format "%j" (first args)) " is no name the snippet bound, and a wake assigns only its own"))
          (walk (args 1) bound scope))
        (index-of head ['each 'eachp 'eachk 'eachy])
        (do (unless (>= (length args) 2) (no "a malformed " head))
          (walk (args 1) bound scope)
          (forms (slice args 2) [;bound ;(pattern-names (first args))] 1))
        (= head 'for)
        (do (unless (and (>= (length args) 3) (symbol? (first args))) (no "a malformed for"))
          (walk (args 1) bound scope) (walk (args 2) bound scope)
          (forms (slice args 3) [;bound (first args)] 1))
        (index-of head ['if 'when 'unless 'and 'or 'cond 'case 'while 'break 'not])
        (forms args bound scope)
        (= head 'try)
        (do (walk (first args) bound 1)
          (when-let [h (get args 1)]
            (unless (and (tuple? h) (indexed? (first h))) (no "a malformed try"))
            (forms (slice h 1) [;bound ;(filter symbol? (first h))] 1)))
        (= head 'sh)
        (let [command (string-arg (first args))]
          (unless command (no "sh's command must be a literal or ($ \"key\")"))
          (unless (all literal? (slice args 1)) (no "sh's options must be literals"))
          (when-let [reason (wake-sh-refusal command)] (no reason)))
        (= head 'cron/wake)
        (unless (deep= args [:status]) (no "cron/wake " (string/join (map |(string/format "%j" $) args) " ") " is the owner's"))
        (index-of head bound) (forms args bound scope)
        (not (wake-operator? head))
        (no (string/format "%j" head) " is not an operator a wake may call")
        (let [at (function-positions head)]
          (eachp [i arg] args
            (if (or (= i at) (index-of (get args (dec i)) [:key :test]))
              (function-form arg bound)
              (walk arg bound scope)))))))
  (set walk
       (fn [x bound scope]
         (when (neg? (-- budget)) (no "a form too large to read through"))
         (cond
           (and (tuple? x) (= :brackets (tuple/type x))) (forms x bound scope)
           (tuple? x) (cond (empty? x) nil
                            (symbol? (first x)) (call x bound scope)
                            (and (tuple? (first x)) (= 'fn (first (first x))))
                            (do (fn-form (slice (first x) 1) bound) (forms (slice x 1) bound scope))
                            (no (string/format "%j" (first x)) " is no operator"))
           (or (array? x) (struct? x) (table? x)) (forms (if (dictionary? x) (kvs x) x) bound scope)
           nil)))
  (try (do (walk form @[] 0) nil)
    ([e] (if (and (dictionary? e) (e :wake-refusal)) (e :wake-refusal) (string e)))))

(defn wake-call-refusal
  "nil when OP, one tool call of the wake session ({:name :arguments ...}),
  only reads; else the reason it is refused, a line the model reads back.
  Only eval runs, and only a snippet whose every toplevel form passes the
  whitelist walk."
  [op]
  (def name (op :name))
  (if (not= name "eval")
    (string "a wake observes: only eval runs, not " name)
    (let [arguments (let [a (op :arguments)] (if (string? a) (try (json/decode a) ([_] nil)) a))
          text (get arguments "form")
          strings (or (get arguments "strings") {})
          forms (when (string? text) (try (map |($ :form) (evolve/read-cell text)) ([_] nil)))]
      (cond
        (not (string? text)) "a wake's eval carries no form"
        (or (nil? forms) (empty? forms)) "a wake's eval must read as forms"
        (do (var reason nil)
          (each f forms
            (unless reason
              (when-let [r (observe-refusal f strings)]
                (set reason (string "a wake observes, it does not act: " r)))))
          reason)))))

(defn wake-gate
  "The tool-call point: in the wake's session, a call `wake-call-refusal'
  refuses answers that refusal and does not run."
  [next op]
  (if-let [refusal (and (wake-session? (op :session-id)) (wake-call-refusal op))]
    [(string "ERROR: refused by the wake's observe level: " refusal
             "; the call did not run. A wake reads and thinks; say in your answer what should change.") true]
    (with-dyns [:cron/tool-session (op :session-id)] (next op))))

# ----------------------------------------------------------------- verbs

(var cancel-wake-turn
  "Ask the wake's running turn to stop; the seam a test stubs."
  (fn [session turn-id] (turn/cancel session turn-id)))

(defn- turn-on-call
  "How the reader turns wakes on: the call for the model, /wake on for a
  person at /wake, /cron or the jobs panel (each binds :cron/wake-on)."
  []
  (or (dyn :cron/wake-on) "(cron/wake :on)"))

(defn wake-status-text [at]
  (def job (wake-job))
  (if (nil? job)
    # Never on, or its job removed since: which, nothing here still knows.
    (string "wakes are off; " (turn-on-call) " turns them on")
    (let [allowance (wake-get job :allowance)
          [spent] (wake-spend (job :session) at)
          out @""]
      (if (= :active (job :state))
        (push-text out "wakes on; next wake "
                     (if (and (job :next-at) (not (wake-firing job))) (at-text (job :next-at) at) "when the wake in flight settles")
                     (if (= :asked (wake-get job :cause)) (string " (picked: " (or (wake-get job :why) "no reason given") ")") "")
                     "\n")
        (push-text out "wakes off"
                     (if-let [o (wake-get job :off-at)] (string " since " (local-text o)) "")
                     (if-let [b (wake-get job :off-by)] (string " (turned off from " b ")") "")
                     "; " (turn-on-call) " turns them on\n"))
      (push-text out "bounds " (duration-text (wake-get job :min)) " to " (duration-text (wake-get job :max))
                   ", gap now " (duration-text (wake-get job :gap)) ", " (wake-get job :calls) " tool calls and "
                   (duration-text (job-timeout-seconds job)) " a wake\n")
      (push-text out "allowance " (if allowance (string (usd allowance) " a day") "none")
                   ", spent " (if spent (usd spent) "unknown") " in 24h\n")
      (push-text out (plural (or (wake-get job :wakes) 0) "wake") " so far; last outcome: " (last-text job)
                   (if-let [s (wake-get job :said)] (string "; last said: " s) "") "\n")
      (push-text out "session " (job :session))
      (string out))))

(defn- clamp-gap [gap lo hi] (max lo (min hi gap)))

(defn wake-on
  "Turn the wake on at AT with OPTS (:min :max :allowance :calls
  :timeout-minutes :model :provider :prompt), each present key set."
  [at opts]
  (def existing (find-job wake-id))
  (def old (when existing (existing :wake)))
  (when (and existing (nil? old))
    (refuse "job \"wake\" exists and is not the wake; (cron/remove \"wake\") frees the id"))
  (def lo (if (has-key? opts :min) (seconds-from (opts :min) ":min") (or (get old :min) (wake-defaults :min))))
  (def hi (if (has-key? opts :max) (seconds-from (opts :max) ":max") (or (get old :max) (wake-defaults :max))))
  (def allowance (if (has-key? opts :allowance) (let [a (opts :allowance)] (if (= a :nil) nil a)) (get old :allowance)))
  (def calls (if (has-key? opts :calls) (opts :calls) (or (get old :calls) (wake-defaults :calls))))
  (when (< lo 60) (refuse ":min under a minute is refused: a wake is a model turn"))
  (when (< hi lo) (refuse ":max " (duration-text hi) " is shorter than :min " (duration-text lo)))
  (unless (or (nil? allowance) (and (number? allowance) (pos? allowance)))
    (refuse ":allowance is US dollars per 24 hours, a positive number, or nil for none, not " (string/format "%j" allowance)))
  (unless (and (int? calls) (pos? calls))
    (refuse ":calls is a positive whole number of tool calls a wake may make, not " (string/format "%j" calls)))
  (when (opts :prompt) (check-prompt (opts :prompt)))
  (def job (or existing
               (add-job (string "every " (duration-text lo)) (or (opts :prompt) wake-prompt) :name wake-id
                        :timeout-minutes (opts :timeout-minutes) :model (opts :model) :provider (opts :provider) :at at)))
  (unless (= (job :id) wake-id) (refuse "the wake job could not take the id \"wake\""))
  (when existing
    (when (opts :prompt) (put job :prompt (opts :prompt)))
    (when (opts :timeout-minutes) (put job :timeout (timeout-seconds-from-minutes (opts :timeout-minutes))))
    (when (or (opts :model) (opts :provider))
      (put job :target (table ;(kvs {"provider" (opts :provider) "model" (opts :model)})))))
  (wake-put job :min lo :max hi :calls calls :allowance allowance
            :gap (clamp-gap (or (get old :gap) lo) lo hi)
            :off-by nil :off-at nil :asked nil :cause :timer)
  (put (job :schedule) :display (wake-display job))
  (unless (and (= :active (job :state)) (wake-firing job))
    (put job :next-at (+ at (wake-get job :gap) (if old 0 ((wake-settings :jitter) (max 1 (math/floor (/ lo 2))))))))
  (put job :state :active)
  (persist-jobs)
  (poke)
  (organism/keep-running "the wake")
  (wake-status-text at))

(defn wake-off [at]
  (def job (wake-job))
  # Off already, or no wake job at all: said so, and who turned them off and
  # when stand as they were.
  (when (or (nil? job) (and (not= :active (job :state)) (nil? (wake-firing job))))
    (break (string "wakes are already off; only " (turn-on-call) " turns them on")))
  (put job :state :paused)
  (wake-put job :off-by (or (calling-session) "the operator") :off-at at :asked nil)
  (def fire (wake-firing job))
  (def turn (when fire (fire :turn-id)))
  (when turn
    (try (cancel-wake-turn (job :session) turn)
      ([e] (eprint "cron: the wake's turn " turn " was not cancelled: " e))))
  (persist-jobs)
  (poke)
  (string "wakes off" (if turn (string "; the wake in flight (turn " turn ") was asked to stop") "")
          "; only " (turn-on-call) " turns them on again"))

(defn wake-now [at]
  (def job (wake-job))
  (unless (and job (= :active (job :state))) (refuse "wakes are off; " (turn-on-call) " first"))
  (wake-put job :cause :now)
  (def fire (wake-due job at :forced true))
  (persist-jobs)
  (poke)
  (if fire
    (string "woke into session " (job :session) (if (fire :turn-id) (string " (turn " (fire :turn-id) ")") ""))
    (string "not woken: " (last-text job))))

(defn wake-verb
  "The whole of (cron/wake) behind an explicit clock: OPTS are (cron/wake)'s
  keys and :now."
  [action opts]
  (def at (or (get opts :now) (now)))
  (unless (= action :status) (refuse-from-job-session))
  (set wake-read (when (= action :now) (wake-read-news at :any true)))
  (defer (set wake-read nil)
    (case action
      :on (wake-on at (table ;(kvs opts)))
      :off (wake-off at)
      :status (wake-status-text at)
      :now (wake-now at)
      (refuse "(cron/wake ACTION ...): ACTION is :on, :off, :status or :now, not " (string/format "%j" action)))))

(defn wake
  "Wake-ups of its own: (cron/wake :on :min \"15m\" :max \"4h\" :allowance 2 :calls 40)
  turns them on, :off stops them until the next :on, :status reads them, :now
  wakes once. Answers a string."
  [action & args]
  (def o (named-args args [:min :max :allowance :calls :timeout-minutes :model :provider :prompt :now] "cron/wake"))
  (def opts @{})
  (eachp [k v] o (put opts k v))
  (each k [:timeout-minutes :model :provider :prompt :now] (when (= :nil (opts k)) (put opts k nil)))
  (wake-verb action opts))

(defn wake-next-verb
  "The whole of (cron/wake-next) behind an explicit clock."
  [delay why at]
  (def job (wake-job))
  (def session (get (dyn :nc/ctx) :session-id))
  (unless (and job (string? session) (= session (job :session)))
    (refuse "only a wake turn picks its next wake, from the wake's own session; the operator sets the bounds with (cron/wake :on :min ... :max ...)"))
  (def asked (seconds-from delay "cron/wake-next"))
  (def held (wake-clamp job asked))
  (def reason (when why (first-line (string why) line-limit)))
  (wake-put job :asked held :why reason)
  # Outside a fire -- the operator working in the wake's session -- the clock
  # moves now; inside one, wake-settled moves it.
  (unless (wake-firing job)
    (put job :next-at (+ at held))
    (wake-put job :cause :asked :asked nil))
  (persist-jobs)
  (poke)
  (string "next wake in " (duration-text held)
          (if (not= held asked)
            (string " (asked " (duration-text asked) ", held to the bounds " (duration-text (wake-get job :min))
                    " to " (duration-text (wake-get job :max)) ")") "")
          (if reason (string ": " reason) "")))

(defn wake-next
  "From a wake turn: wake next in DELAY (\"2h\", \"45m\"), held to the
  operator's bounds, WHY the reason the next wake reads. Answers a string."
  [delay &opt why]
  (wake-next-verb delay why (now)))

# ----------------------------------------------------------------- /wake

(defn wake-panel
  "The dialog bare /wake answers: STATUS over its switch and a wake now."
  [status]
  (def job (try (wake-job) ([_] nil)))
  (def on (and job (= :active (job :state))))
  (list-dialog :title "Wake" :summary (first-line status line-limit)
               :rows [(run-row "On" "/wake on" :detail "wake-ups of its own, held to the section's bounds" :mark (if on "●" ""))
                      (run-row "Off" "/wake off" :detail "no wake until it is turned on again" :mark (if on "" "●"))
                      (run-row "Wake now" "/wake now" :detail "one wake turn at once")]))

(defn wake-slash
  "/wake: the wake as it stands, and its panel; on, off, now, status.  A
  word it does not take, or a verb the wake refuses, is raised: the shell
  keeps the line to fix, a room says `/wake: …'."
  [args session-id]
  (def [ws unclosed] (verbs/typed-words args))
  (when unclosed (error unclosed))
  (def typed (first ws))
  # Begun (`st') as every command's choice is read.
  (def head (when typed (or (first (verbs/resolve-choice typed ["status" "on" "off" "now"])) (string/ascii-lower typed))))
  (with-dyns [:nc/ctx @{:session-id session-id} :cron/wake-on "/wake on"]
    (try
      (cond
        (nil? head) (let [status (wake :status)] [status (wake-panel status)])
        (and (index-of head ["status" "on" "off" "now"]) (> (length ws) 1))
        (refuse-tail typed (array/slice ws 1) (string "/wake " head " takes nothing after it"))
        (= head "status") (wake :status)
        (= head "on") (wake :on)
        (= head "off") (wake :off)
        (= head "now") (wake :now)
        (error (verbs/no-choice-text "wake" typed ["on" "off" "now" "status"])))
      ([e] (let [t (string e)] (error (if (string/has-prefix? "CRON-ERROR: " t) (string/slice t 12) e)))))))

# ------------------------------------------------------------ the route
#
# The web page's Control pane and the TUI's cron panel read the registry as
# its file holds it (job-json) and move a job through the verbs the model
# calls, so a refusal is the verb's own words. The wake job's run and resume
# are /wake's now and on. The arguments ride the query.

(defn jobs-route
  "/api/cron/jobs: GET answers {jobs}, every job oldest first; POST ?op=OP
  runs one verb -- add (schedule, prompt, name, cwd), run, pause, resume or
  remove (id) -- and answers {text, jobs}."
  [req]
  (def query (or (req :query) {}))
  (def data (let [d (req :data)] (if (dictionary? d) d {})))
  (defn param [k] (let [v (or (get query k) (get data k))] (when (and (string? v) (not (empty? v))) v)))
  (def op (when (= "POST" (req :method)) (param "op")))
  (def id (param "id"))
  # The wake job's run and resume are its own verbs'.
  (def wakes (get (find-job (or id "")) :wake))
  (def text
    (try
      (with-dyns [:cron/wake-on "/wake on"]
        (cond
          (nil? op) nil
          (= op "add") (apply add (param "schedule") (param "prompt")
                              [;(if (param "name") [:name (param "name")] []) ;(if (param "cwd") [:cwd (param "cwd")] [])])
          (and wakes (= op "run")) (wake :now)
          (and wakes (= op "resume")) (first-line (wake :on) line-limit)
          (= op "run") (run id)
          (= op "pause") (pause id)
          (= op "resume") (resume id)
          (= op "remove") (remove id)
          (refuse "no op " (string/format "%j" op) "; add, run, pause, resume or remove")))
      ([e] (let [t (string e)] (error (if (string/has-prefix? "CRON-ERROR: " t) (string/slice t 12) t))))))
  (def out @{"jobs" (map job-json jobs)})
  (when text (put out "text" text))
  out)

# ------------------------------------------------------------- the cell

(define-cell cron
  :section ["cron"]
  :start start-cell
  :hook ['turn-budget "cron" budget-hook]
  # The wake's observe level: every tool call of the wake's session, no other.
  :hook ['tool-call "cron-wake" wake-gate]
  :help [:cron "cron/add schedules a prompt (\"every day at 9am\", \"in 45m\"); a fire's answer arrives as your next turn" primer]
  :route ["/api/cron/jobs" jobs-route]
  :command ["cron" slash "Scheduled jobs: the list, a job's record, running, pausing, resuming or removing it"
            :args "[jobs|show ID|run ID|pause ID|resume ID|remove ID]"]
  :command ["wake" wake-slash "Wake-ups of its own: on, off, or one now" :args "[on|off|now|status]"]
  :expose ['cron/add add "(cron/add SCHEDULE PROMPT :name :cwd :timeout-minutes :model :provider :check): schedule a prompt."]
  :expose ['cron/jobs list-jobs "(cron/jobs): every job, one line each."]
  :expose ['cron/list list-jobs "(cron/list): every job, one line each; the same answer as (cron/jobs)."]
  :expose ['cron/show show "(cron/show ID): the whole record of a job."]
  :expose ['cron/edit edit "(cron/edit ID :schedule :prompt :name :cwd :timeout-minutes :check): change a job."]
  :expose ['cron/pause pause "(cron/pause ID): hold a job."]
  :expose ['cron/resume resume "(cron/resume ID): let a job fire again."]
  :expose ['cron/remove remove "(cron/remove ID): forget a job."]
  :expose ['cron/run run "(cron/run ID [EXTRA]): fire a job now, beside its schedule."]
  :expose ['cron/runs runs "(cron/runs ID [LIMIT]): a job's last outcomes."]
  :expose ['cron/wake wake "(cron/wake :on|:off|:status|:now :min :max :allowance :calls ...): wake-ups of its own."]
  :expose ['cron/wake-next wake-next "(cron/wake-next DELAY [WHY]): from a wake turn, when to wake next, held to the bounds."])
