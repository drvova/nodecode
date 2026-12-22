# test-cell-cron.janet -- the cron cell: the schedule grammar, the registry,
# the fire and its outcome, the check, the report to the origin, the verbs
# and /cron.
#
# SPDX-License-Identifier: MIT
#
# Ported from the tests of nodecode-cron in the cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-cron/test, MIT).  As there,
# the ticker fiber never runs: each test drives tick by hand at the instant
# it means, and the ingress seam (submit-prompt) is stubbed unless a test
# needs a real turn.  NOW is Friday 2026-09-04 10:00 local.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/checkpoint)
(import /nodecode/registry)

(def home (scratch-home "cell-cron"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def lock (store/try-own (util/path-join home "history.jsonl")))
(boot/start (util/path-join home "history.jsonl"))
(def st (organism/store))

(def rec (cells/install "cron"))

(defn m
  "The cell's binding NAME (a var's current value)."
  [name]
  (def cenv (or (get-in cells/state [:cells "cron" :env]) @{}))
  (def e (get cenv (symbol name)))
  (unless e (error (string "the cron cell has no " name)))
  (if (e :ref) ((e :ref) 0) (e :value)))

(defn set-var [name value] (put-in (get-in cells/state [:cells "cron" :env]) [(symbol name) :ref 0] value))

(defn local [y mo d h mi] ((m "encode-local") y mo d h mi))
(def NOW (local 2026 9 4 10 0))

(defn caught [f] (try (do (f) nil) ([e] (string e))))
(defn parse [text &opt at] ((m "parse-schedule") text (or at NOW)))
(defn tick [at] ((m "tick") at))

# ---------------------------------------------------------- the runtime

(var submits @[])
(var refuse-session nil)
(var disposition :started)

(defn stub-submit [session text command-id job-id]
  (when (= session refuse-session) (error (string "ingress refused " session)))
  (array/push submits {:session session :prompt text :command-id command-id :job-id job-id})
  [disposition (if (= disposition :duplicate) nil "t1")])

(def real-submit (m "submit-prompt"))
(var file-n 0)
(defn runtime
  "Start the cell afresh: no ticker, an empty registry of its own, the
  submit seam stubbed (unless REAL), SECTION as the config."
  [&opt section real]
  (put (m "settings") :ticker false)
  (put (m "settings") :file (util/path-join home (string "cron-" (++ file-n) ".json")))
  (put (m "settings") :clock (fn [] NOW))
  ((m "start-cell") (or section {}))
  (set submits @[])
  (set refuse-session nil)
  (set disposition :started)
  (table/clear (organism/state :notices))
  (set-var "submit-prompt" (if real real-submit stub-submit)))

(defn add [schedule text & kv]
  ((m "add-job") schedule text :at NOW ;kv))

(defn submits-to [sid] (filter |(= sid ($ :session)) submits))
(defn board [id] (get-in organism/state [:notices (string "cron:" id) :text]))
(defn board-level [id] (get-in organism/state [:notices (string "cron:" id) :level]))

(defn publish [sid type &opt payload turn-id]
  (store/append st sid type (or payload @{}) :turn-id (or turn-id "t1")))
(defn finish-turn [sid &opt answer]
  (when answer (publish sid "turn.assistant_message_completed" @{"blocks" @[@{"type" "text" "text" answer}]}))
  (publish sid "turn.completed"))
(defn ensure-session [sid] (unless (turn/session sid) (turn/new-session :id sid :cwd home)))

(defn verb [name & args] ((m name) ;args))
(defn as-session [sid f] (with-dyns [:nc/ctx @{:session-id sid}] (f)))

# ---------------------------------------------------------- the grammar

(deftest "schedule: durations are intervals"
  (defn secs [t] ((parse t) :seconds))
  (check (= 1800 (secs "30m")))
  (check (= 7200 (secs "every 2h")))
  (check (= 3600 (secs "every hour")))
  (check (= 86400 (secs "every day")) "every day with no time is a daily interval")
  (check (= 5400 (secs "1h 30m")) "compound durations sum")
  (check (= 604800 (secs "1w")))
  (check (= :interval ((parse "every 2h") :kind)))
  (check (= "every 2h" ((parse "every 120m") :display)))
  (check (string/has-prefix? "CRON-ERROR" (caught |(parse "30s"))) "under a minute is refused"))

(deftest "schedule: wall-clock phrases are cron expressions"
  (defn expr [t] ((parse t) :expr))
  (check (= "0 9 * * 1" (expr "every monday 9am")))
  (check (= "30 9 * * 1-5" (expr "weekdays at 9:30")))
  (check (= "0 12 * * *" (expr "every day at noon")))
  (check (= "0 18 * * 1,3,5" (expr "every mon, wed and fri at 18:00")))
  (check (= "0 0 * * 0,6" (expr "weekends at midnight")))
  (check (= "30 21 * * *" (expr "daily at 9:30pm")))
  (check (= :cron ((parse "every monday 9am") :kind)))
  (check (= "every monday 9am" ((parse "every monday 9am") :display)))
  (check (caught |(parse "every monday at 25:00"))))

(deftest "schedule: cron fields, names, steps and refusals"
  (defn fields [t] ((parse t) :fields))
  (check (deep= @[@[0] @[9] true true @[1 2 3 4 5]] (fields "0 9 * * 1-5")))
  (check (deep= @[@[0 15 30 45] true true true true] (fields "*/15 * * * *")))
  (check (deep= @[@[0] @[0] @[1] @[1 4 7 10] true] (fields "0 0 1 jan,apr,jul,oct *")) "month names")
  (check (deep= @[@[0] @[9] true true @[0 6]] (fields "0 9 * * sat,sun")) "weekday names")
  (check (deep= @[@[0] @[9] true true @[0]] (fields "0 9 * * 7")) "7 is Sunday")
  (check (deep= @[@[5 15 25 35 45 55] true true true true] (fields "5/10 * * * *")))
  (check (deep= @[@[0] @[8 9 10 11 12] true true true] (fields "0 8-12 * * *")))
  (check (caught |(parse "0 9 * *")) "four fields")
  (check (caught |(parse "0 9 * * 8")) "weekday out of range")
  (check (caught |(parse "60 * * * *")) "minute out of range")
  (check (caught |(parse "0 9 32 * *")) "day out of range")
  (def text (caught |(parse "banana")))
  (check (string/find "a schedule is one of" text))
  (check (not (string/find "\n" text)) "one line")
  (check (string/find `"1h 30m" (recurring)` text)))

(deftest "schedule: the next cron fire honours the fields"
  (defn nxt [t after] ((m "next-fire") (parse t) after))
  (check (= (local 2026 9 7 9 0) (nxt "0 9 * * 1-5" NOW)) "weekdays at 9 from a Friday 10:00 is Monday")
  (check (= (local 2026 9 4 10 15) (nxt "*/15 * * * *" (local 2026 9 4 10 7))))
  (check (= (local 2026 9 4 10 15) (nxt "*/15 * * * *" NOW)) "strictly after")
  (check (= (local 2026 10 1 0 0) (nxt "0 0 1 * *" NOW)))
  (check (= (local 2026 9 14 9 0) (nxt "0 9 15 * 1" (local 2026 9 13 10 0))) "either day field: the Monday")
  (check (= (local 2026 9 15 9 0) (nxt "0 9 15 * 1" (local 2026 9 14 10 0))) "either day field: the 15th")
  (check (= (local 2026 9 4 10 0) (nxt "0 10 * * fri" (local 2026 9 4 9 59))))
  (check (= (local 2028 2 29 12 0) (nxt "0 12 29 2 *" NOW)) "February 29 is inside the horizon"))

(deftest "schedule: an interval keeps its phase; grace"
  (def every-2h (parse "every 2h"))
  (def nf (m "next-fire"))
  (check (= (+ NOW 7200) (nf every-2h NOW)))
  (check (= (local 2026 9 4 10 30) (nf every-2h NOW (local 2026 9 4 8 30))))
  (check (= (local 2026 9 4 12 30) (nf every-2h (local 2026 9 4 11 0) (local 2026 9 4 4 30))))
  (def grace (m "schedule-grace"))
  (check (= 3600 (grace every-2h NOW)))
  (check (= 120 (grace (parse "3m") NOW)))
  (check (= 7200 (grace (parse "every day at 9am") NOW))))

(deftest "schedule: one-shots -- in, at and ISO"
  (def in (parse "in 45m"))
  (check (= :once (in :kind)))
  (check (= (+ NOW 2700) (in :at)))
  (check (nil? ((m "next-fire") in (+ NOW 2700))))
  (defn at [t] ((parse t) :at))
  (check (= (local 2026 9 4 11 0) (at "at 11:00")) "today")
  (check (= (local 2026 9 5 9 0) (at "at 9am")) "tomorrow")
  (check (= (local 2026 9 10 9 0) (at "2026-09-10T09:00")) "no zone is local")
  (check (= (local 2026 9 10 9 0) (at "2026-09-10 09:00")))
  (check (= (os/mktime {:year 2026 :month 8 :month-day 9 :hours 9 :minutes 0 :seconds 0}) (at "2026-09-10T09:00Z")))
  (check (= (- (os/mktime {:year 2026 :month 8 :month-day 9 :hours 9 :minutes 0 :seconds 0}) 7200) (at "2026-09-10T09:00+02:00")))
  (check (string/find "in the past" (caught |(parse "2026-01-01T09:00"))))
  (check (caught |(parse "in bananas"))))

(deftest "schedule: local text, durations, slugs"
  (check (= "2026-09-04 10:00" ((m "local-text") NOW)))
  (check (= "2h" ((m "duration-text") 7200)))
  (check (= "1h 30m" ((m "duration-text") 5400)))
  (check (= "1d 2m 3s" ((m "duration-text") (+ 86400 120 3))))
  (def lt (m "left-text"))
  (check (= "in 23h" (lt (local 2026 9 5 9 0) NOW)))
  (check (= "3m ago" (lt (- NOW 180) NOW)))
  (check (= "now" (lt NOW NOW)))
  (check (= "in 45s" (lt (+ NOW 45) NOW)))
  (check (= "in 1m" (lt (+ NOW 95) NOW)))
  (check (= "2026-09-05 09:00 (in 23h)" ((m "at-text") (local 2026 9 5 9 0) NOW)))
  (check (= "hn-digest" ((m "slug") "HN digest!")))
  (check (= "job" ((m "slug") "!!!")))
  (check (<= (length ((m "slug") (string/repeat "a" 80))) 32)))

# ---------------------------------------------------------- the registry

(deftest "registry: a job round-trips through its file"
  (runtime {"timeout_minutes" 3})
  (def job (add "every day at 9am" "Summarize the inbox" :name "Inbox digest" :timeout-minutes 3))
  (check (= "inbox-digest" (job :id)) "the id is the name's slug")
  (check (= "cron-inbox-digest" (job :session)))
  (check (turn/session "cron-inbox-digest") "the job's session exists")
  (check (= "Inbox digest · every day at 9am" ((turn/session "cron-inbox-digest") "title")) "named for the job")
  (check (= (local 2026 9 5 9 0) (job :next-at)))
  (check (= 180 (job :timeout)))
  (check (util/file? ((m "registry-path"))) "the registry file exists")
  (check (= "inbox-digest-2" ((add "30m" "again" :name "Inbox digest") :id)) "the next id")
  (check (= 2 ((m "load-jobs"))) "reloading reads both back")
  (def back ((m "find-job") "inbox-digest"))
  (check (= "Summarize the inbox" (back :prompt)))
  (check (= "every day at 9am" ((back :schedule) :display)))
  (check (deep= @[@[0] @[9] true true true] ((back :schedule) :fields)))
  (check (= (local 2026 9 5 9 0) (back :next-at)))
  (check (= :active (back :state)))
  (check (string/find "inbox-digest  active  every day at 9am  next 2026-09-05 09:00 (in 23h)  never fired" (verb "list-jobs")))
  (check (string/find "prompt: Summarize the inbox" (verb "show" "inbox-digest")))
  (check (string/find "has not run yet" (verb "runs" "inbox-digest")))
  (check (string/find "removed" (verb "remove" "inbox-digest-2")))
  (check (= 1 ((m "load-jobs"))) "the removal was written"))

(deftest "registry: at most its quota of jobs"
  (runtime)
  (put (m "settings") :most-jobs 2)
  (add "30m" "one")
  (add "30m" "two")
  (check (string/find "at most 2 jobs" (caught |(add "30m" "three"))))
  (check (= 2 (length (m "jobs"))))
  (put (m "settings") :most-jobs 250))

(deftest "registry: the model's verbs through eval"
  (runtime)
  (def [t e] (exec/run @{"form" `(cron/add "every day at 9am" "Summarize the inbox" :name "Inbox digest")` "yield_time_ms" 10000}
                       :session-id "s-eval" :cwd home))
  (check (string/find "job inbox-digest added: every day at 9am; next fire 2026-09-05 09:00" t) t)
  (check (= "s-eval" (((m "find-job") "inbox-digest") :origin)) "the calling session is the origin")
  (def [l] (exec/run @{"form" `(= (cron/jobs) (cron/list))` "yield_time_ms" 10000} :session-id "s-eval" :cwd home))
  (check (string/find "true" l) "(cron/list) answers what (cron/jobs) does")
  (def [h] (exec/run @{"form" `(help :cron)` "yield_time_ms" 10000} :session-id "s-eval" :cwd home))
  (check (string/find "Scheduled prompts are available through the cron cell" h) "(help :cron) is the manual"))

# ---------------------------------------------------------- the fire

(deftest "fire: a due job fires once and its outcome settles"
  (runtime)
  (def job (add "every 2h" "Say hello" :name "hello"))
  (def due (local 2026 9 4 12 0))
  (check (= due (job :next-at)))
  (check (= 0 (tick NOW)) "nothing due yet")
  (check (empty? submits))
  (check (= 1 (tick due)) "one fire at the due instant")
  (def s (first submits))
  (check (= "cron-hello" (s :session)))
  (check (= (string "cron:hello:" due) (s :command-id)))
  (check (= "hello" (s :job-id)))
  (check (string/find "Say hello" (s :prompt)))
  (check (string/find `[cron "hello", fire 1, 2026-09-04 12:00, schedule every 2h.` (s :prompt)))
  (check (string/find "answer exactly SILENT" (s :prompt)))
  (check (= (+ due 7200) (job :next-at)) "advanced before the submit")
  (check (= 1 (job :fires)))
  (check (= 1 (length (m "inflight"))))
  (check (= "t1" ((first (m "inflight")) :turn-id)))
  (check (= 0 (tick due)) "the same instant does not fire twice")
  (finish-turn "cron-hello" "Hello there\nand more")
  (check (= "turn.completed" ((first (m "inflight")) :status)))
  (tick (+ due 30))
  (check (empty? (m "inflight")) "the tick settled it")
  (check (= "ok" (get-in job [:last :status])))
  (check (= "Hello there" (get-in job [:last :line])))
  (check (= "t1" (get-in job [:last :turn-id])))
  (check (= "cron hello: Hello there" (board "hello")))
  (check (nil? (job :report)) "no origin, no report")
  (check (string/find `last ok 09-04 12:00 "Hello there"` (verb "list-jobs"))))

(deftest "fire: every silence spelling, and a blank, go quiet"
  (each answer [" [SILENT] " "NO_REPLY" " no reply " "[SILENT]" "" nil]
    (runtime)
    (def job (add "in 1m" "Report only news" :name "quiet"))
    (organism/notice nil :key "cron:quiet")
    (tick (+ NOW 60))
    (check (= :done (job :state)) "a one-shot is done once fired")
    (check (nil? (job :next-at)))
    (finish-turn "cron-quiet" answer)
    (tick (+ NOW 90))
    (check (= "silent" (get-in job [:last :status])) (string/format "%j settles silently" answer))
    (check (nil? (board "quiet")) "nothing on the board")))

(deftest "fire: a silent success takes a failure off the board"
  (runtime)
  (def job (add "15m" "Report only news" :name "watch"))
  (tick (+ NOW 900))
  (publish "cron-watch" "turn.failed" @{"error" "not logged in"})
  (tick (+ NOW 901))
  (check (= "cron watch failed: not logged in" (board "watch")))
  (tick (+ NOW 1800))
  (finish-turn "cron-watch" "SILENT")
  (tick (+ NOW 1801))
  (check (= "silent" (get-in job [:last :status])))
  (check (nil? (board "watch")) "the failure is off the board"))

(deftest "fire: failed and cancelled turns land on the record"
  (runtime)
  (def job (add "30m" "x" :name "fails"))
  (tick (+ NOW 1800))
  (publish "cron-fails" "turn.failed" @{"error" "provider said no"})
  (tick (+ NOW 1801))
  (check (= "failed" (get-in job [:last :status])))
  (check (= "provider said no" (get-in job [:last :line])))
  (check (= "cron fails failed: provider said no" (board "fails")))
  (check (= :error (board-level "fails")))
  (tick (+ NOW 3600))
  (publish "cron-fails" "turn.cancelled" @{"reason" "operator"})
  (tick (+ NOW 3601))
  (check (= "cancelled" (get-in job [:last :status])))
  (check (= "cron fails: cancelled: operator" (board "fails"))))

(deftest "fire: lateness within grace fires, beyond it misses"
  (runtime)
  (def job (add "every 2h" "x" :name "late"))
  (check (= 1 (tick (local 2026 9 4 12 30))) "fires inside the grace")
  (check (= (local 2026 9 4 14 0) (job :next-at)))
  (finish-turn "cron-late")
  (tick (local 2026 9 4 12 31))
  (check (= 0 (tick (local 2026 9 4 17 10))) "three hours late does not fire")
  (check (= 1 (length submits)))
  (check (= "missed" (get-in job [:last :status])))
  (check (= (local 2026 9 4 18 0) (job :next-at)))
  (check (string/find "cron late: missed its 2026-09-04 14:00 fire by 3h 10m; next 2026-09-04 18:00 (in 50m)" (board "late"))))

(deftest "fire: a fire runs under its job's timeout as its budget"
  (runtime {"timeout_minutes" 5})
  (def job (add "30m" "x" :name "slow" :timeout-minutes 2))
  (check (= 120 (job :timeout)))
  (check (deep= {:seconds 120} (turn/turn-budget {:session-id "cron-slow" :turn-id "t1"})))
  (check (nil? (turn/turn-budget {:session-id "s-other" :turn-id "t2"})))
  (def plain (add "30m" "y" :name "plain"))
  (check (deep= {:seconds 300} (turn/turn-budget {:session-id "cron-plain" :turn-id "t1"})) "the section's default")
  (tick (+ NOW 1800))
  (check (string/find "A fire has 2m: past it, tool calls are refused" ((find |(= "cron-slow" ($ :session)) submits) :prompt))))

(deftest "fire: a duplicate admission is recorded, not retried"
  (runtime)
  (set disposition :duplicate)
  (def job (add "30m" "x" :name "dup"))
  (check (= 0 (tick (+ NOW 1800))))
  (check (= 1 (length submits)))
  (check (empty? (m "inflight")))
  (check (= "duplicate" (get-in job [:last :status])))
  (check (= (+ NOW 3600) (job :next-at))))

(deftest "fire: run fires now, beside the schedule"
  (runtime)
  (def job (add "every day at 9am" "x" :name "manual"))
  (check (string/find "fired into session cron-manual (turn t1)" (verb "run" "manual" "look at #42")))
  (def s (first submits))
  (check (string/find "Run context: look at #42" (s :prompt)))
  (check (string/has-prefix? "cron:manual:run:" (s :command-id)))
  (check (= (local 2026 9 5 9 0) (job :next-at)))
  (check (= 1 (job :fires))))

(deftest "fire: a real turn -- the session's ingress, a duplicate and a failure taken back"
  (runtime nil true)
  (def job (add "every 1h" "Check the board" :name "board"))
  (def due (+ NOW 3600))
  (check (= 1 (tick due)) "fire 1 through the real ingress")
  (def tid ((first (m "inflight")) :turn-id))
  (check (string? tid))
  (check (wait-until |(turn/await-turn "cron-board" tid 10) 15) "the turn ends")
  (tick (+ due 30))
  # no model is configured: the fire fails, and says why
  (check (= "failed" (get-in job [:last :status])))
  (check (string/find "no model is configured" (or (get-in job [:last :line]) "")))
  (check (= 1 (job :failures)))
  # The same command id again is a duplicate the store already admitted.
  (check (= :duplicate (first ((m "submit-prompt") "cron-board" "again" (string "cron:board:" due) "board"))))
  # The next fire takes the failed one off the session's chain first.
  (check (= 1 (tick (+ due 3600))) "fire 2")
  (def moved (find |(= "session.head_moved" ($ "type")) (store/session-events st "cron-board")))
  (check moved "the failed fire was taken back")
  (check (= checkpoint/head-move-reason-retract (get-in moved ["payload" "reason"])) "as a retract")
  (def tid2 ((first (m "inflight")) :turn-id))
  (wait-until |(turn/await-turn "cron-board" tid2 10) 15)
  (tick (+ due 3630))
  (check (= 2 (job :failures))))

(deftest "verbs: pause, resume, edit and refusals"
  (runtime)
  (def job (add "30m" "x" :name "p"))
  (check (string/find "paused" (verb "pause" "p")))
  (check (= 0 (tick (+ NOW 1800))) "a paused job does not fire")
  (check (string/find "resumed" (verb "resume" "p")))
  (check (= :active (job :state)))
  (check (string/find "schedule: every 1h" (verb "edit" "p" :schedule "every hour" :prompt "y")))
  (check (= "y" (job :prompt)))
  (check (string/find ":timeout-minutes must be a positive number" (caught |(verb "edit" "p" :timeout-minutes -1))))
  (check (string/find "the only job is “p”" (caught |(verb "show" "nope"))))
  (check (string/find "cron: 1 job\n- p — active, next" ((m "slash") "" "s1"))))

(deftest "verbs: a job's session cannot schedule"
  (runtime)
  (add "30m" "x" :name "loop")
  (as-session "cron-loop"
              (fn []
                (check (caught |(verb "run" "loop")) "run is refused")
                (check (caught |(verb "resume" "loop")) "resume is refused")
                (check (string/find "cannot add" (caught |(verb "add" "30m" "z"))))
                (check (string/find "loop" (verb "list-jobs")) "reading is allowed")))
  (as-session "s-operator" (fn [] (check (= "s-operator" ((add "30m" "fine" :name "other") :origin))))))

(deftest "/cron: the summary lists every job and state"
  (runtime)
  (add "every day at 9am" "Summarize the inbox" :name "Inbox digest")
  (add "30m" "Ping" :name "health")
  (verb "pause" "health")
  (check (= "cron: 2 jobs\n- inbox-digest — active, next 2026-09-05 09:00 (in 23h)\n- health — paused, never fired"
            ((m "summary-text"))))
  (for i 0 4 (add "every 2h" "x" :name (string "j" i)))
  (check (string/find "\n+3 more in /cron jobs" ((m "summary-text"))))
  (check (string/has-prefix? "pause takes a job's id: /cron pause ID; the jobs are “j3”, “j2”, “j1”, “j0”, “health”, “inbox-digest”" (caught |((m "slash") "pause" "s1"))))
  (check (string/has-prefix? "job inbox-digest" ((m "slash") "show inbox-digest" "s1")))
  (check (string/has-prefix? "/cron has no job named “nope”: the jobs are “j3”, " (caught |((m "slash") "show nope" "s1"))) "a job it does not know is refused")
  (runtime)
  (check (= "No cron jobs: ask the agent for one, as in “every weekday at 9am, sum up my inbox”" (cells/run-command "cron" "" "s1"))))

(defn fail-fire [sid at &opt detail]
  (tick at)
  (publish sid "turn.failed" @{"error" (or detail "the provider refused to answer (finish reason refusal)")})
  (tick (+ at 5)))

(deftest "failures: a job whose fires keep failing pauses and tells its origin once"
  (runtime)
  (ensure-session "s-origin")
  (def job (add "30m" "Watch the board" :name "fails" :origin "s-origin"))
  (def refusal "the provider refused to answer (finish reason refusal)")
  (fail-fire "cron-fails" (+ NOW 1800))
  (fail-fire "cron-fails" (+ NOW 3600))
  (check (= :active (job :state)) "two failures: it still fires")
  (check (= 2 (job :failures)))
  (check (= (string "cron fails failed: " refusal) (board "fails")))
  (check (empty? (submits-to "s-origin")))
  (check (string/find ", 2 failed in a row" (verb "show" "fails")))
  (fail-fire "cron-fails" (+ NOW 5400))
  (check (= :paused (job :state)) "the third pauses it")
  (check (= (string "cron fails paused after 3 failed fires in a row: " refusal "; (cron/resume \"fails\") runs it again") (board "fails")))
  (check (= :error (board-level "fails")))
  (def told (submits-to "s-origin"))
  (check (= 1 (length told)) "the origin is told once")
  (check (= (string "cron:fails:report:" (+ NOW 5405)) ((first told) :command-id)))
  (check (= (string "[cron \"fails\" paused 2026-09-04 11:30 after 3 failed fires in a row, schedule every 30m; its session is cron-fails]: The last one failed: "
                    refusal ". The job fires no more until (cron/resume \"fails\"); (cron/edit \"fails\" :prompt \"...\") changes what it sends, (cron/remove \"fails\") drops it, and (cron/runs \"fails\") lists the failed fires.")
            ((first told) :prompt)))
  (check (nil? (job :report)) "sent in the settling tick")
  (check (= 0 (tick (+ NOW 7200))))
  (check (= 3 (length (submits-to "cron-fails"))) "no fire after the pause")
  ((m "load-jobs"))
  (def back ((m "find-job") "fails"))
  (check (= 3 (back :failures)))
  (check (= :paused (back :state)))
  (put (m "settings") :clock (fn [] (+ NOW 36000)))
  (verb "resume" "fails")
  (check (= 0 (back :failures)) "a resumed job starts a fresh count")
  (fail-fire "cron-fails" (+ NOW 37800))
  (check (= :active (back :state))))

(deftest "failures: an answer ends a run; pause_after_failures 0 never pauses"
  (runtime)
  (def job (add "30m" "x" :name "flaky"))
  (fail-fire "cron-flaky" (+ NOW 1800))
  (fail-fire "cron-flaky" (+ NOW 3600))
  (tick (+ NOW 5400))
  (finish-turn "cron-flaky" "SILENT")
  (tick (+ NOW 5405))
  (check (= 0 (job :failures)) "a silent fire ends the run")
  (runtime {"pause_after_failures" 0})
  (def stubborn (add "30m" "x" :name "stubborn"))
  (for k 0 5 (fail-fire "cron-stubborn" (+ NOW (* (inc k) 1800))))
  (check (= :active (stubborn :state)))
  (check (= 5 (stubborn :failures))))

# ---------------------------------------------------------- the report

(deftest "report: an answer is sent to the origin as its next request"
  (runtime)
  (ensure-session "s-origin")
  (def job (add "every 2h" "Summarize the inbox" :name "inbox" :origin "s-origin"))
  (def due (local 2026 9 4 12 0))
  (tick due)
  (finish-turn "cron-inbox" "Three new threads.\n- a\n- b")
  (tick (+ due 5))
  (check (nil? (job :report)) "sent in the settling tick")
  (def r (first (submits-to "s-origin")))
  (check (= "inbox" (r :job-id)))
  (check (= (string "cron:inbox:report:" (+ due 5)) (r :command-id)))
  (check (= "[cron \"inbox\" fired 2026-09-04 12:00, schedule every 2h; its session is cron-inbox]: Three new threads.\n- a\n- b" (r :prompt)))
  (check (= "cron inbox: Three new threads." (board "inbox")))
  (tick (+ due 7200))
  (finish-turn "cron-inbox" "Nothing new.")
  (set disposition :queued)
  (tick (+ due 7205))
  (check (nil? (job :report)) "a queued request counts as sent")
  (check (= 2 (length (submits-to "s-origin")))))

(deftest "report: one the ingress refuses waits on the row"
  (runtime)
  (ensure-session "s-origin")
  (def job (add "30m" "x" :name "late" :origin "s-origin"))
  (tick (+ NOW 1800))
  (finish-turn "cron-late" "Nothing new.")
  (set refuse-session "s-origin")
  (tick (+ NOW 1805))
  (check (job :report) "refused: the report waits")
  (check (string/find "report: waiting to be sent to s-origin" (verb "show" "late")))
  (check (<= ((m "seconds-until-wake") (+ NOW 1805)) 60))
  ((m "load-jobs"))
  (check (= "Nothing new." (get-in ((m "find-job") "late") [:report :answer])) "the registry carries it")
  (set refuse-session nil)
  (tick (+ NOW 1900))
  (check (nil? (((m "find-job") "late") :report)) "sent")
  (check (string/find "cron-late]: Nothing new." ((first (submits-to "s-origin")) :prompt))))

(deftest "report: a gone origin is dropped and said; silence sends nothing"
  (runtime)
  (def job (add "30m" "x" :name "orphan" :origin "s-gone"))
  (tick (+ NOW 1800))
  (finish-turn "cron-orphan" "hello?")
  (tick (+ NOW 1805))
  (check (nil? (job :report)))
  (check (empty? (submits-to "s-gone")))
  (check (string/find "session s-gone that scheduled it is gone" (board "orphan")))
  (ensure-session "s-quiet")
  (def q (add "30m" "x" :name "quiet2" :origin "s-quiet"))
  (tick (+ NOW 3600))
  (finish-turn "cron-quiet2" "SILENT")
  (tick (+ NOW 3605))
  (check (empty? (submits-to "s-quiet"))))

# ---------------------------------------------------------- the check

(defn await-checks [] (wait-until |(all |($ :status) (m "checks")) 20))
(defn check-tick [at] (tick at) (await-checks) (tick (inc at)))

(deftest "check: one that finds nothing costs no turn"
  (runtime)
  (def job (add "every 30m" "Report the board" :name "board" :check "exit 1"))
  (def due (+ NOW 1800))
  (check (= 0 (tick due)) "the due instant starts the check")
  (check (= 1 (length (m "checks"))))
  (check (= (+ due 1800) (job :next-at)) "the schedule moved on at once")
  (check (await-checks))
  (check (= 0 (tick (inc due))))
  (check (empty? (m "checks")))
  (check (empty? submits))
  (check (= "quiet" (get-in job [:last :status])))
  (check (= "the check found nothing to do" (get-in job [:last :line])))
  (check (= 0 (job :fires)))
  (check (nil? (board "board")))
  (check (string/find "last quiet 09-04 10:30" (verb "list-jobs"))))

(deftest "check: one that finds work fires that instant with its output"
  (runtime)
  (def job (add "every 30m" "Report the board" :name "board" :check "echo 'board done: 8 of 8 pass'"))
  (def due (+ NOW 1800))
  (check (= 1 (check-tick due)) "exit 0: the job fires")
  (def s (first submits))
  (check (= (string "cron:board:" due) (s :command-id)) "the command id names the instant")
  (check (string/find `[cron "board", fire 1, 2026-09-04 10:30,` (s :prompt)))
  (check (string/find "Report the board\n\nRun context: the check `echo 'board done: 8 of 8 pass'` exited 0; it printed:\nboard done: 8 of 8 pass" (s :prompt)))
  (check (= (+ due 1800) (job :next-at)) "advanced once")
  (check (= 1 (job :fires))))

(deftest "check: failing checks pause the job and tell the origin once"
  (runtime)
  (ensure-session "s-origin")
  (def job (add "every 30m" "Report the board" :name "board" :origin "s-origin"
                :check "echo 'grep: board.log: No such file' >&2; exit 2"))
  (check-tick (+ NOW 1800))
  (check-tick (+ NOW 3600))
  (check (= :active (job :state)))
  (check (= 2 (job :failures)))
  (check (= "cron board: check exited 2: grep: board.log: No such file" (board "board")))
  (check-tick (+ NOW 5400))
  (check (= :paused (job :state)))
  (check (= "check failed" (get-in job [:last :status])))
  (check (= "cron board paused after 3 failed checks in a row: check exited 2: grep: board.log: No such file; (cron/resume \"board\") runs it again" (board "board")))
  (check (empty? (submits-to "cron-board")))
  (check (= 1 (length (submits-to "s-origin"))))
  (check (string/find "[cron \"board\" paused 2026-09-04 11:30 after 3 failed checks in a row" ((first (submits-to "s-origin")) :prompt)))
  (check (= 0 (check-tick (+ NOW 7200))) "paused, it checks no more"))

(deftest "check: past its timeout it is killed and failed"
  (runtime {"check_timeout_seconds" 1})
  (def job (add "every 30m" "Report" :name "slow" :check "sleep 30"))
  (def t0 (os/clock :monotonic))
  (check-tick (+ NOW 1800))
  (check (< (- (os/clock :monotonic) t0) 10) "timed out")
  (check (= "check failed" (get-in job [:last :status])))
  (check (= "check timed out after 1 s" (get-in job [:last :line])))
  (check (= 1 (job :failures))))

(deftest "check: runs in the job's cwd; a quiet one ends a run of failed checks"
  (runtime)
  (def dir (util/path-join home "check-dir"))
  (util/mkdirp dir)
  (def job (add "every 30m" "Report" :name "flaky" :cwd dir :check "exit $(cat code)"))
  (spit (util/path-join dir "code") "2")
  (check-tick (+ NOW 1800))
  (check (= 1 (job :failures)))
  (check (string/find "exited 2" (board "flaky")))
  (spit (util/path-join dir "code") "1")
  (check-tick (+ NOW 3600))
  (check (= 0 (job :failures)))
  (check (nil? (board "flaky"))))

(deftest "check: a check still running skips the next instant"
  (runtime)
  (def job (add "every 30m" "Report" :name "long" :check "sleep 2; echo done"))
  (tick (+ NOW 1800))
  (tick (+ NOW 3600))
  (check (= "overrun" (get-in job [:last :status])))
  (check (= "previous check still running" (get-in job [:last :line])))
  (check (= 1 (length (m "checks"))))
  (check (await-checks))
  (check (= 1 (tick (+ NOW 3601))) "the first check's instant fires")
  (check (= (string "cron:long:" (+ NOW 1800)) ((first submits) :command-id))))

(deftest "check: rides the registry, show, edit and run"
  (runtime)
  (add "every 30m" "Report" :name "board" :check "grep -q 'board done' run.log")
  ((m "load-jobs"))
  (check (= "grep -q 'board done' run.log" (((m "find-job") "board") :check)))
  (check (string/find "check: grep -q 'board done' run.log" (verb "show" "board")))
  (check (string/find "job board fired into session cron-board" (verb "run" "board")) "no check on a run")
  (check (empty? (m "checks")))
  (verb "edit" "board" :check nil)
  (check (nil? (((m "find-job") "board") :check)) ":check nil drops it")
  (check (string/find "check: none: every fire runs" (verb "show" "board")))
  (check (string/find "gated by its check" (verb "add" "every 1h" "x" :name "g" :check "true")))
  (check (string/find ":check must be a shell command" (caught |(verb "add" "1h" "x" :check 42))))
  (check (string/find ":check must be a shell command" (caught |(verb "add" "1h" "x" :check "  ")))))

# ---------------------------------------------------------- lifecycle

(deftest "lifecycle: the section, the hook, the ticker, the stop"
  (check (string/find "must be an integer of at least 1" (caught |((m "start-cell") {"timeout_minutes" 0}))) "timeout_minutes 0 is refused")
  (put (m "settings") :ticker true)
  (put (m "settings") :clock os/time)
  (put (m "settings") :file (util/path-join home "cron-live.json"))
  ((m "start-cell") {"timeout_minutes" 3})
  (check (= 3 ((m "settings") :timeout-minutes)))
  (check (= 3 ((m "settings") :pause-after-failures)) "pause_after_failures defaults to 3")
  (set-var "submit-prompt" stub-submit)
  (set submits @[])
  # A one-shot a second ahead: the ticker sleeps toward it and fires it.
  (def job ((m "add-job") "in 1m" "x" :name "soon"))
  (put job :next-at (+ (os/time) 1))
  ((m "poke"))
  (check (wait-until |(not (empty? submits)) 10) "the ticker fires a due job on its own")
  ((m "stop-cell"))
  (check (empty? (m "jobs")) "stop drops the in-image list")
  (check (= 1 ((m "load-jobs"))) "and the registry stays"))

(deftest "/cron: a slip is refused naming its choices, and jobs answers the list itself"
  (runtime)
  (check (= "/cron has no choice named “ZZ”: it takes jobs, show ID, run ID, pause ID, resume ID or remove ID." (caught |((m "slash") "ZZ" "s1"))))
  (check (= "run takes a job's id: /cron run ID; there are no jobs yet" (caught |((m "slash") "run" "s1"))))
  (check (= "No cron jobs: ask the agent for one, as in “every weekday at 9am, sum up my inbox”" ((m "slash") "list" "s1")))
  (add "30m" "Ping" :name "health")
  (def listed ((m "slash") "JOBS" "s1"))
  (check (string/has-prefix? "health  active  every 30m" listed) (string "the jobs themselves, not news that they were posted: " listed))
  (check (= "[jobs|show ID|run ID|pause ID|resume ID|remove ID]" (get-in cells/state [:commands "cron" :args])) "its usage names the verbs"))

(deftest "/cron jobs and show: a paused job names no next fire time"
  (runtime)
  (add "30m" "Ping" :name "health")
  (verb "pause" "health")
  (def listed ((m "slash") "jobs" "s1"))
  (check (= "health  paused  every 30m  never fired" listed) listed)
  (def shown ((m "slash") "show health" "s1"))
  (check (string/find "\n  next: - (paused)\n" shown) shown)
  (verb "resume" "health")
  (check (string/find "  next 2026-" ((m "slash") "jobs" "s1")) "an active job keeps its time"))

(deftest "/cron: words after a verb's last argument are refused, nothing run"
  (runtime)
  (add "30m" "Ping" :name "health")
  (check (= "/cron jobs takes nothing after it (not “extra”)" (caught |((m "slash") "jobs extra" "s1"))))
  (check (= "pause does not take “now” “please”: /cron pause takes one job's id" (caught |((m "slash") "pause health now please" "s1"))))
  (check (= :active ((first (m "jobs")) :state)) "the refused pause did not pause")
  (check (string/find "paused" ((m "slash") "pause health" "s1")) "the verb alone still runs"))

(deftest "/cron: a job's id is matched whatever its letter case"
  (runtime)
  (add "30m" "Ping" :name "health")
  (check (string/has-prefix? "job health" ((m "slash") "SHOW HEALTH" "s1")) "SHOW HEALTH shows health")
  (check (string/find "paused" ((m "slash") "pause Health" "s1")) "pause Health pauses it")
  (check (= :paused ((first (m "jobs")) :state)))
  (check (= "/cron has no job named “nope”: the only job is “health”" (caught |((m "slash") "run nope" "s1")))
         "an unknown id is refused before the verb runs, in curly quotes"))

(deftest "/cron takes a job by the name it shows, answers with its id, and offers the nearest id for a slip"
  (runtime)
  (add "every day at 9am" "Sum up the day" :name "Daily report")
  (add "30m" "Ping" :name "fix exits")
  (check (string/has-prefix? "job daily-report" ((m "slash") "show \"daily report\"" "s1")) "its name shows it, letter case aside")
  (check (= "job fix-exits paused" ((m "slash") "PAUSE Fix-Exits" "s1")) "the answer names the id, not the letters typed")
  (check (= "job fix-exits is already paused" (verb "pause" "Fix Exits")) "the agent's call takes the name too")
  (def e (caught |((m "slash") "run daly-report" "s1")))
  (check (= "/cron has no job named “daly-report”: did you mean “daily-report”? The jobs are “fix-exits”, “daily-report”" e) e)
  # A name two jobs share names neither.
  (verb "edit" "fix-exits" :name "Daily report")
  (def e (caught |((m "slash") "pause \"daily report\"" "s1")))
  (check (string/has-prefix? "/cron has no job named “daily report”: " e) e)
  (check (= :active (((m "find-job") "daily-report") :state)) "and touches no job"))

(deftest "/cron show: a hard-wrapped prompt reads as its paragraphs, each one line under the label"
  (runtime)
  (add "30m" "What did you\npromise and not yet do?\n\nThis wake may only read." :name "paras")
  (def shown ((m "slash") "show paras" "s1"))
  (check (string/has-suffix? "\n  prompt:\n    What did you promise and not yet do?\n\n    This wake may only read." shown) shown)
  (add "30m" "Ping\nthe host" :name "one")
  (check (string/has-suffix? "\n  prompt: Ping the host" ((m "slash") "show one" "s1")) "one paragraph stays beside its label"))

(deftest "lifecycle: a fresh process's start reads the registry before any stop can write over it"
  (put (m "settings") :ticker false)
  (put (m "settings") :clock (fn [] NOW))
  (put (m "settings") :file (util/path-join home "cron-restart.json"))
  ((m "start-cell") {})
  ((m "add-job") "every day at 9:00" "the morning brief" :name "brief")
  ((m "persist-jobs"))
  (check (= 1 ((m "load-jobs"))) "the job is written")
  # A new process: nothing read yet, nothing written, no jobs in hand.
  (set-var "jobs" @[])
  (set-var "written-text" nil)
  (set-var "loaded" false)
  ((m "start-cell") {})
  (check (= 1 (length (m "jobs"))) (string "the job survives the restart: " (slurp (util/path-join home "cron-restart.json"))))
  ((m "stop-cell"))
  (check (= 1 ((m "load-jobs"))) "and stays in the registry after a stop"))

(deftest "/cron: a verb typed in capitals is said in lower case, and the one job there is named in quotes"
  (runtime)
  (add "30m" "Ping" :name "wake")
  (check (= "/cron jobs takes nothing after it (not “extra”)" (caught |((m "slash") "JOBS extra" "s1"))))
  (check (= "show takes a job's id: /cron show ID; the only job is “wake”" (caught |((m "slash") "Show" "s1")))))

(deftest "/cron takes a verb begun as that verb, and a shared start names its verbs first"
  (runtime)
  (add "30m" "Ping" :name "health")
  (check (string/find "health" ((m "slash") "jo" "s1")) "`jo' lists the jobs")
  (check (string/has-prefix? "job health" ((m "slash") "sh health" "s1")) "`sh' shows one")
  (check (string/has-prefix? "/cron has no choice named “re”: did you mean “resume” or “remove”? It takes "
                             (caught |((m "slash") "re health" "s1")))
         (caught |((m "slash") "re health" "s1"))))

(deftest "/cron: a quoted id is one word, and a quote never closed is refused"
  (runtime)
  (add "30m" "Ping" :name "health")
  (check (string/has-prefix? "job health" ((m "slash") "show \"health\"" "s1")) "a quoted id is the id")
  (def e (caught |((m "slash") "show \"a b\"" "s1")))
  (check (= "/cron has no job named “a b”: the only job is “health”" e) e)
  (def e (caught |((m "slash") "show \"a" "s1")))
  (check (= "the quote before “a” is never closed: close it after the word" e) e))

(deftest "/cron pause and resume of a job already so say it is, and move no fire"
  (runtime)
  (def job (add "every 2h" "x" :name "twice"))
  (defn later [seconds] (put (m "settings") :clock (fn [] (+ NOW seconds))))
  (later 600)
  (check (= "job twice paused" ((m "slash") "pause twice" "s1")))
  (check (= "job twice is already paused" ((m "slash") "pause twice" "s1")))
  (check (string/has-prefix? "job twice resumed; next fire " ((m "slash") "resume twice" "s1")))
  (def next (job :next-at))
  (later 1200)
  (def said ((m "slash") "resume twice" "s1"))
  (check (string/has-prefix? "job twice is already active; next fire " said) said)
  (check (= next (job :next-at)) "its next fire stays"))

(finish)
