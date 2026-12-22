# test-cron-wake.janet -- the cron cell's wake: its verbs, its clock, its
# gates, its observe level, its spend, its sources and digest, /wake and the
# /api/cron/jobs route.
#
# SPDX-License-Identifier: MIT
#
# Ported from the wake tests of nodecode-cron in the cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-cron/test: wake-test.lisp,
# wake-spec-test.lisp, observe-test.lisp, wake-sources-test.lisp,
# wake-digest-test.lisp, MIT).  As there, the ticker never runs: each test
# drives tick by hand, the ingress seam is stubbed, and the wake's sources
# and spend are replaced where a test means them.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/api)

(def home (scratch-home "cron-wake"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def lock (store/try-own (util/path-join home "history.jsonl")))
(boot/start (util/path-join home "history.jsonl"))
(def st (organism/store))
(cells/install "cron")

(defn m [name]
  (def e (get (get-in cells/state [:cells "cron" :env]) (symbol name)))
  (unless e (error (string "the cron cell has no " name)))
  (if (e :ref) ((e :ref) 0) (e :value)))
(defn set-var [name value] (put-in (get-in cells/state [:cells "cron" :env]) [(symbol name) :ref 0] value))

(def NOW ((m "encode-local") 2026 9 4 10 0))
(def OPERATOR "s-wake-operator")
(defn caught [f] (try (do (f) nil) ([e] (string e))))

(var submits @[])
(defn stub-submit [session text command-id job-id]
  (array/push submits {:session session :prompt text :command-id command-id})
  [:started "t1"])
(defn submits-to [sid] (filter |(= sid ($ :session)) submits))

(var file-n 0)
(def real-sources (array/slice (m "wake-sources")))
(defn runtime []
  (put (m "settings") :ticker false)
  (put (m "settings") :file (util/path-join home (string "cron-" (++ file-n) ".json")))
  (put (m "settings") :clock (fn [] NOW))
  ((m "start-cell") {})
  (set submits @[])
  (set-var "submit-prompt" stub-submit)
  (put (m "wake-settings") :jitter (fn [_] 0))
  (set-var "wake-spend" (fn [s a] [0 0 0 0]))
  (array/clear (m "wake-sources"))
  (unless (turn/session OPERATOR) (turn/new-session :id OPERATOR :cwd home)))

(defn sources [& fs] (array/clear (m "wake-sources")) (each f fs (array/push (m "wake-sources") ["test" f])))
(defn news [& lines] (fn [since] lines))
(defn as-session [sid f] (with-dyns [:nc/ctx @{:session-id sid}] (f)))
(defn wake [& args] (as-session OPERATOR |((m "wake-verb") (first args) (table ;(array/slice args 1)))))
(defn wake-on [&opt min max & more] (wake :on :min (or min "30m") :max (or max "4h") :now NOW ;more))
(defn job [] ((m "find-job") "wake"))
(defn tick [at] ((m "tick") at))
(defn publish [sid type &opt payload turn-id]
  (store/append st sid type (or payload @{}) :turn-id (or turn-id "t1")))
(defn finish-turn [sid answer]
  (publish sid "turn.assistant_message_completed" @{"blocks" @[@{"type" "text" "text" answer}]})
  (publish sid "turn.completed"))
(defn settle [at answer] (finish-turn "cron-wake" answer) (tick at))
(defn as-wake [f] (as-session "cron-wake" f))

# ---------------------------------------------------------- the clock

(deftest "wake: on makes one job that status reads"
  (runtime)
  (check (string/find "wakes on" (wake-on)))
  (check (job) "on made the wake job")
  (check (= "cron-wake" ((job) :session)))
  (wake-on "1h" "8h")
  (check (= 1 (length (m "jobs"))) "a second on re-bounds the one job")
  (check (string/find "bounds 1h to 8h" (wake :status)))
  (check (string/find "allowance none" (wake :status)))
  (check (string/find "is not the wake" (do ((m "remove") "wake")
                                            ((m "add-job") "every 1h" "x" :name "wake" :at NOW)
                                            (caught |(wake-on))))
         "a job named wake that is not the wake keeps its id"))

(deftest "wake: the first wake fires, then the timer waits for news"
  (runtime)
  (wake-on)
  (def t0 (+ NOW 1800))
  (check (= t0 ((job) :next-at)) "the first wake is one shortest gap away")
  (check (= 1 (tick t0)) "the first wake fires with no news")
  (settle (+ t0 60) "SILENT")
  (check (= (+ t0 3600) ((job) :next-at)) "silent: the gap doubles, from the start")
  (check (= 0 (tick (+ t0 3600))) "no news: no fire")
  (check (= 1 (length submits)) "and no model call")
  (check (= "skipped" (get-in (job) [:last :status])))
  (check (= (+ t0 3600 7200) ((job) :next-at)) "the gap doubled again"))

(deftest "wake: quiet at the longest gap still fires; news fires"
  (runtime)
  (wake-on "30m" "1h")
  (tick (+ NOW 1800))
  (settle (+ NOW 1860) "SILENT")
  (check (= 1 (tick (+ NOW 1800 3600))) "the longest gap run out: it fires without news")
  (settle (+ NOW 5460) "SILENT")
  (sources (news "CI red: a/b build on main"))
  (check (= 1 (tick (+ NOW 1800 3600 3600))) "news fires it")
  (check (string/find "- CI red: a/b build on main" ((last submits) :prompt)) "the prompt names the news"))

(deftest "wake: a picked instant fires without news"
  (runtime)
  (wake-on)
  (def t0 (+ NOW 1800))
  (tick t0)
  (check (string/find "next wake in 45m" (as-wake |((m "wake-next-verb") "45m" "check CI" (+ t0 60)))))
  (settle (+ t0 120) "SILENT")
  (check (= (+ t0 120 2700) ((job) :next-at)) "the picked delay, from the wake's end")
  (check (= 1 (tick (+ t0 120 2700))) "a picked instant fires with no news")
  (check (string/find "the time you picked (check CI)" ((last submits) :prompt)) "it reads why"))

(deftest "wake: next is held to the bounds and to its own session"
  (runtime)
  (wake-on "30m" "2h")
  (check (string/find "held to the bounds 30m to 2h" (as-wake |((m "wake-next-verb") "9h" nil NOW))))
  (check (= (+ NOW 7200) ((job) :next-at)) "outside a fire the clock moves now")
  (check (string/find "only a wake turn" (as-session OPERATOR |(caught |((m "wake-next") "1h")))) "not from another session")
  (check (string/find "cannot read" (as-wake |(caught |((m "wake-next") "soon")))))
  (check (string/find "picked: no reason given" (wake :status))))

(deftest "wake: a wake that spoke resets the gap and reports"
  (runtime)
  (wake-on)
  (def t0 (+ NOW 1800))
  (tick t0)
  (settle (+ t0 60) "PR #178 went red on macOS.")
  (check (= (+ t0 60 1800) ((job) :next-at)) "spoke: the shortest gap, from its end")
  (check (= "PR #178 went red on macOS." (get-in (job) [:wake :said])))
  (tick (+ t0 61))
  (check (string/find "PR #178 went red" ((first (submits-to OPERATOR)) :prompt)) "the answer went to the operator")
  (check (string/find "last said" (wake :status))))

(deftest "wake: the prompt carries the facts and the verbs"
  (runtime)
  (sources (news "a fact"))
  (wake-on)
  (tick (+ NOW 1800))
  (def p ((first submits) :prompt))
  (check (string/find "it is yours" p) p)
  (check (string/find "cron/wake-next" p))
  (check (string/find "wake 1; cause: your clock" p) (string/slice p -400))
  (check (string/find "bounds 30m to 4h" p))
  (check (string/find "spend over 24h: $0.00" p))
  (check (string/find "- a fact" p)))

# ---------------------------------------------------------- the gates

(deftest "wake: the allowance skips before any submit"
  (runtime)
  (wake-on "30m" "4h" :allowance 1)
  (set-var "wake-spend" (fn [s a] [1.25 1.25 0 3]))
  (check (= 0 (tick (+ NOW 1800))) "spent: no fire")
  (check (empty? submits))
  (check (string/find "allowance spent: $1.25 of $1.00" (get-in (job) [:last :line])))
  (check (= (+ NOW 1800 14400) ((job) :next-at)) "a money gate waits the longest gap")
  (set-var "wake-spend" (fn [s a] [nil 0.5 1 3]))
  (check (= 0 (tick (+ NOW 1800 14400))) "unknown spend under an allowance: no fire")
  (check (string/find "spend unknown" (get-in (job) [:last :line])))
  (runtime)
  (set-var "wake-spend" (fn [s a] [nil nil nil nil]))
  (wake-on)
  (check (= 1 (tick (+ NOW 1800))) "no allowance, no money gate"))

(deftest "wake: a source that fails reads unavailable and is not news"
  (runtime)
  (sources (fn [_] (error "the prs cell is not running")) (fn [_] :unavailable))
  (def [n gaps] ((m "wake-news") 0))
  (check (empty? n))
  (check (string/find "test: unavailable (the prs cell is not running)" (first gaps)))
  (check (= "test: unavailable" (gaps 1))))

(deftest "wake: the cursor moves only on admission"
  (runtime)
  (def sinces @[])
  (sources (fn [since] (array/push sinces since) []))
  (wake-on)
  (tick (+ NOW 1800))
  (settle (+ NOW 1860) "SILENT")
  (tick (+ NOW 1800 3600))
  (check (= NOW (first sinces)) "the first read is since the wake was turned on")
  (check (all |(= (+ NOW 1800) $) (array/slice sinces 1)) "a skip keeps the cursor at the last admitted wake"))

# ---------------------------------------------------------- off, now, the record

(deftest "wake: off sticks until the next on"
  (runtime)
  (wake-on)
  (tick (+ NOW 1800))
  (def cancelled @[])
  (set-var "cancel-wake-turn" (fn [s t] (array/push cancelled [s t])))
  (check (string/find "was asked to stop" (wake :off)) "off stops the wake in flight")
  (check (deep= @[["cron-wake" "t1"]] cancelled))
  (settle (+ NOW 1900) "SILENT")
  (check (= :paused ((job) :state)) "a settle does not turn it back on")
  (as-session OPERATOR
    (fn []
      (check (string/find "wake" (caught |((m "resume") "wake"))) "resume leaves the wake alone")
      (check (caught |((m "run") "wake")) "so does run")
      (check (caught |((m "edit") "wake" :schedule "5m")) "and edit")))
  (check (caught |(as-wake |((m "wake") :on))) "the wake cannot turn itself on")
  ((m "load-jobs"))
  (check (= :paused ((job) :state)) "off survives a reload")
  (check (= OPERATOR (get-in (job) [:wake :off-by])))
  (check (string/find "wakes off since" (wake :status)))
  (check (string/find "wakes on" (wake :on :now (+ NOW 4000))))
  (check (= :active ((job) :state))))

(deftest "wake: off twice says they are already off, keeping who turned them off"
  (runtime)
  (wake-on)
  (check (string/find "wakes off;" (wake :off)))
  (def off-at (get-in (job) [:wake :off-at]))
  (def again (wake :off :now (+ NOW 600)))
  (check (string/has-prefix? "wakes are already off; only " again) again)
  (check (string/has-suffix? " turns them on" again) again)
  (check (= :paused ((job) :state)))
  (check (= off-at (get-in (job) [:wake :off-at])) "the first off's time stands"))

(deftest "wake: now fires at once"
  (runtime)
  (check (string/find "wakes are off" (caught |(wake :now))))
  (wake-on)
  (check (string/find "woke into session cron-wake" (wake :now :now (+ NOW 60))))
  (check (string/find "the operator woke you" ((first submits) :prompt))))

(deftest "wake: the record round-trips"
  (runtime)
  (wake-on "20m" "3h" :allowance 2.5)
  (as-wake |((m "wake-next-verb") "1h" "see #178" NOW))
  (def before (table/clone ((job) :wake)))
  ((m "load-jobs"))
  (def after ((job) :wake))
  (each k [:min :max :gap :calls :allowance :cause :why]
    (check (deep= (before k) (after k)) (string k " comes back"))))

(deftest "wake: a wake turn is held to its calls"
  (runtime)
  (wake-on)
  (check (deep= {:seconds 600 :calls 40} (turn/turn-budget {:session-id "cron-wake" :turn-id "t1"}))))

# ---------------------------------------------------------- the observe level

(defn verdict [form &opt strings name]
  ((m "wake-call-refusal") {:name (or name "eval") :arguments @{"form" form "strings" (or strings @{})}}))

(deftest "observe: reads pass"
  (each form [`(sh "git log -3 --oneline")`
              `(sh "gh pr checks 178 --repo nodecode-ai/nodecode | head -20")`
              `(sh "rg -n wake /tmp/project")`
              `(cron/wake-next "2h" "check CI")`
              `(cron/wake :status)`
              `(index "keep an eye")`
              `(let [rows (list-evals)] (length rows))`
              `(map first [[1 2]])`
              `(filter (fn [r] (not (nil? r))) [1 nil])`
              `(sorted [3 1] <)`
              `(string/format "%d of %d" 1 2)`
              `(help 'cron/add)`
              `(cron/runs "wake")`
              `(sh "git log --oneline -5 | head -3")`
              `(sh "git -C /r status --short")`
              `(sh "git branch -a")`
              `(sh "grep -rn 'two words' src | wc -l")`
              `(sh "nvidia-smi --query-gpu=memory.used --format=csv")`
              `(sh "systemctl --user status nodecode")`
              `(sh "journalctl -n 50 -u x")`
              `(sh "docker logs --tail 50 web")`
              `(sh "df -h" :timeout 10)`
              `(sh "sed -n 1,40p file.janet")`
              `(do (var n 0) (set n (inc n)) n)`
              `(sh "cd ~/Lab && rg -n wake tools 2>/dev/null | wc -l")`
              `(cron/list)` `(cron/jobs)`]
    (check (nil? (verdict form)) (string "passes: " form)))
  (check (nil? (verdict `(sh ($ "s"))` @{"s" "git status"})) "a ($ key) read command passes")
  (check (nil? ((m "wake-call-refusal") {:name "eval" :arguments (json/encode {"form" `(sh ($ "s"))` "strings" {"s" "git status"}})}))
         "and from JSON arguments"))

(deftest "observe: acts are refused"
  (each form [`(map os/rm ["x"])`
              `(find |(sh $) ["x"])`
              `(eval '(os/rm "x"))`
              `(parse "(os/rm 1)")`
              `((symbol "sh") "x")`
              `(spit "x" "y")` `(def f 1)` `(defn f [] 1)` `(set wake-prompt "")`
              `(put (dyn :x) :a 1)` `(array/push @[] 1)` `(sort @[3 1])`
              `(sh "rm -rf x")` `(sh "ls; rm x")` `(sh "cat a > b")`
              `(sh "echo $(rm x)")` `(sh "/bin/rm x")` `(sh "X=1 ls")`
              `(sh "git push")` `(sh "git -c core.pager=sh log")` `(sh "git -C /r commit -m x")`
              `(sh "git branch -D main")` `(sh "git diff --output=f")`
              `(sh "find . -delete")` `(sh "find . -exec rm {} +")` `(sh "sort -o f g")`
              `(sh "tail -f log")` `(sh "nvidia-smi -pl 100")` `(sh "systemctl restart x")`
              `(sh "journalctl --vacuum-time=1s")` `(sh "docker rm x")` `(sh "curl -X POST u")`
              `(sh "sed -i s/a/b/ f")` `(sh "sed -n w,out f")` `(sh "gh pr merge 1")` `(sh "gh api -X DELETE x")`
              `(cron/wake :on)` `(cron/remove "wake")` `(cron/add "1m" "loop")`
              `(sh "ls 'unclosed")` `(sh (string "r" "m x"))`
              `(sh "ls &")` "(upscope (def x 1))" "~(sh ,x)"]
    (check (string? (verdict form)) (string "refused: " form)))
  (check (string/find "touch" (verdict `(sh ($ "s"))` @{"s" "touch x"})) "a ($ key) command is judged by the text it names")
  (check (string/find "only eval" (verdict "(+ 1 2)" nil "report_issue")) "a tool other than eval is refused")
  (check (string? (verdict "(+ 1")) "an unreadable snippet is refused")
  (check (string? (verdict `(index "x") (sh "rm x")`)) "one acting form refuses the whole snippet"))

(deftest "observe: the gate holds the wake's session only"
  (runtime)
  (wake-on)
  (var ran 0)
  (defn call [session]
    ((m "wake-gate") (fn [op] (++ ran) :ran) @{:name "eval" :session-id session :arguments @{"form" `(spit "x" "y")`}}))
  (check (= :ran (call OPERATOR)) "another session's write runs")
  (def [text err] (call "cron-wake"))
  (check (and err (string/find "refused by the wake's observe level" text)) "the wake's write does not")
  (check (= 1 ran))
  # Through the real tool-call point.
  (def [t2 e2] (turn/tool-call @{:name "eval" :session-id "cron-wake" :call-id "c1" :arguments @{"form" `(spit "x" "y")`}}))
  (check (and e2 (string/find "observe level" t2)) "the hook is installed on turn/tool-call"))

# ---------------------------------------------------------- the spend

(defn round [session cost &opt voided at]
  (publish session "turn.usage" @{"cost_known" (not (nil? cost)) "cost_usd" cost "voided" (truthy? voided)}))

(deftest "spend: the wake and its forks over 24h, unknown never zero"
  (turn/new-session :id "spend-wake" :cwd home)
  (turn/new-session :id "spend-fork" :cwd home :parent "spend-wake" :kind "fork")
  (turn/new-session :id "spend-other" :cwd home)
  (round "spend-wake" 1.0)
  (round "spend-wake" 0.5)
  (round "spend-fork" 0.25 true)
  (round "spend-other" 7)
  (def at (+ (os/time) 60))
  (def spent (m "wake-spent-24h"))
  (check (= 0 (first (spent "nobody" at))) "a session that ran nothing spent nothing")
  (def [usd known unpriced rounds] (spent "spend-wake" at))
  (check (< (math/abs (- usd 1.75)) 1e-6) "the wake and its fork, the voided attempt paid for, the other not")
  (check (and (= known usd) (= 0 unpriced) (= 3 rounds)))
  (check (= 0 (first (spent "spend-wake" (+ at (* 2 86400))))) "rounds older than a day are out")
  (check (= 0 (first (spent "spend-wake" (- at 86400 3600)))) "rounds after AT are not yet spent")
  (round "spend-fork" nil)
  (def [u2 k2 n2] (spent "spend-wake" at))
  (check (nil? u2) "a round with no price makes the spend unknown")
  (check (and (< (math/abs (- k2 1.75)) 1e-6) (= 1 n2)) "the known part still says how much is known"))

# ---------------------------------------------------------- sources and digest

(deftest "sources: registered in order, capped"
  (check (deep= @["cron-outcomes" "red-checks" "waits" "promises" "folders" "turns" "goals"] (map first real-sources)))
  (def capped ((m "cap-lines") (map |(string "line " $) (range 12))))
  (check (= 9 (length capped)))
  (check (= "... and 4 more" (last capped)))
  (check (= 200 (length (((m "cap-lines") [(string/repeat "x" 400)]) 0))) "a line is clipped"))

(deftest "sources: promises"
  (def rows [{:seq 1 :session-id "s1" :title "Deploy" :at 100 :text "Done. I'll keep an eye on the deploy tonight."}
             {:seq 2 :session-id "s1" :title "Deploy" :at 100 :text "No promise here."}
             {:seq 3 :session-id "cron-x" :title "" :at 100 :text "I will check back soon"}
             {:seq 4 :session-id "s2" :title "" :at 50 :text "we will follow up"}])
  (def lines ((m "promise-lines") rows 60 200))
  (check (= 1 (length lines)))
  (check (= "promised in Deploy: I'll keep an eye on the deploy tonight." (first lines))))

(deftest "sources: waits"
  (def th (get (m "wake-settings") :wait-threshold))
  (def sessions [{:id "s1" :title "Ask" :waits "which branch?" :updated-at 1000}
                 {:id "s2" :title "" :waits "" :updated-at 5000}])
  (def lines ((m "wait-lines") sessions (+ 1000 th -10) (+ 1000 th 10)))
  (check (deep= @["waiting on its person 2h: Ask -- which branch?"] lines)))

(deftest "sources: red runs"
  (def runs [{"conclusion" "failure" "updated_at" "2026-09-04T10:00:00Z" "name" "build" "head_branch" "main"
              "pull_requests" [{"number" 178}] "html_url" "https://example.invalid/r/1"}
             {"conclusion" "success" "updated_at" "2026-09-04T10:00:00Z" "name" "lint" "head_branch" "main"}
             {"conclusion" "failure" "updated_at" "2026-09-01T10:00:00Z" "name" "old" "head_branch" "x"}])
  (def at (os/mktime {:year 2026 :month 8 :month-day 3 :hours 10 :minutes 0 :seconds 0}))
  (def lines ((m "red-run-lines") "a/b" runs (- at 60) (+ at 60)))
  (check (deep= @["CI red: a/b build on main #178 -- https://example.invalid/r/1"] lines))
  (check (nil? ((m "wake-source-red-checks") 0)) "without the prs cell: no line, no gap"))

(deftest "sources: folders"
  (def dir (util/path-join home "watched"))
  (os/mkdir dir)
  (spit (util/path-join dir "a.txt") "x")
  (def t (os/stat (util/path-join dir "a.txt") :modified))
  (check (deep= @[(string "changed: " (util/path-join dir "a.txt"))] ((m "folder-lines") dir (- t 1) (+ t 1))))
  (check (empty? ((m "folder-lines") dir t (+ t 1))) "not twice")
  (check (caught |((m "folder-lines") (util/path-join home "nope") 0 1)) "a missing folder reads unavailable"))

(deftest "digest: titles, turns and goals"
  (check (= "fix the build" ((m "clean-title") "[m12 u3 r1 10:00]: fix the build")))
  (def lines ((m "turn-lines") [["s1" "turn.completed" 2 900] ["s1" "turn.failed" 1 950] ["s2" "turn.cancelled" 1 800]
                                ["cron-x" "turn.completed" 5 990]] 1000))
  (check (deep= @["turns in s1: 3 ended, 1 failed, the last 0m ago" "turns in s2: 1 ended, 1 stopped, the last 3m ago"] lines))
  (def goals ((m "goal-lines") [["s1" {"goal" "g1" "reason" "met" "by" "judge" "detail" "tests pass"}]]
              nil (fn [g] "the suite is green")))
  (check (deep= @["goal met by judge in s1: the suite is green -- tests pass"] goals)))

(deftest "digest: reads a real turn and goal once"
  (turn/new-session :id "dig-1" :cwd home)
  (def since (- (os/time) 5))
  (publish "dig-1" "turn.completed")
  (publish "dig-1" "goal.set" @{"goal" "gx" "condition" "ship it"})
  (publish "dig-1" "goal.ended" @{"goal" "gx" "reason" "met" "by" "judge"})
  # A second ahead: os/time turns its second some milliseconds after the clock
  # that stamps events, and an event is never read from the future.
  (put (m "settings") :clock (fn [] (inc (os/time))))
  (def turns ((m "wake-source-turns") since))
  (check (string/find "turns in dig-1" (first turns)))
  (check (string/find "goal met by judge in dig-1: ship it" (first ((m "wake-source-goals") since))))
  (check (empty? (or ((m "wake-source-turns") (+ (os/time) 1)) [])) "nothing after the window"))

# ---------------------------------------------------------- /wake and the route

(deftest "/wake: the panel and its choices"
  (runtime)
  (def [text panel] ((m "wake-slash") "" OPERATOR))
  (check (string/find "wakes are off; /wake on turns them on" text) text)
  (check (= "Wake" (panel :title)))
  (check (string/find "wakes on" ((m "wake-slash") "on" OPERATOR)))
  (check (string/find "wakes off" ((m "wake-slash") "off" OPERATOR)))
  (check (string/find "wakes are off; /wake on first" (caught |((m "wake-slash") "now" OPERATOR)))
         "a wake now while they are off is refused, the line kept to fix"))

(deftest "route: /api/cron/jobs lists and moves jobs"
  (runtime)
  (check (deep= @[] ((cells/api "GET" "/api/cron/jobs") "jobs")) "GET answers {jobs}")
  (def r2 (cells/api "POST" "/api/cron/jobs?op=add&schedule=every%202h&prompt=hello&name=web"))
  (check (string/find "web" (r2 "text")))
  (check (= "web" (get-in r2 ["jobs" 0 "id"])))
  (check (= "paused" (get-in (cells/api "POST" "/api/cron/jobs?op=pause&id=web") ["jobs" 0 "state"])))
  (check (= "active" (get-in (cells/api "POST" "/api/cron/jobs" @{"op" "resume" "id" "web"}) ["jobs" 0 "state"]))
         "the arguments may ride the body too")
  (check (string/find "no op" (caught |(cells/api "POST" "/api/cron/jobs?op=nope"))) "an unknown op is refused")
  (check (string/find "no job" (caught |(cells/api "POST" "/api/cron/jobs?op=run&id=nope"))) "a verb's refusal in its own words")
  (check (empty? ((cells/api "POST" "/api/cron/jobs?op=remove&id=web") "jobs"))))

(deftest "/wake: a word it does not take is refused naming its choices, and its status speaks of /wake on"
  (runtime)
  (def refused (caught |((m "wake-slash") "zz" OPERATOR)))
  (check (= "/wake has no choice named “zz”: it takes on, off, now or status." refused) (string/format "refused, not a panel: %j" refused))
  (check (string/find "“ZZ”" (caught |((m "wake-slash") "ZZ" OPERATOR))) "the word as typed")
  (check (string/find "wakes are off" ((m "wake-slash") "Status" OPERATOR)) "a verb in capitals is the verb")
  (def status ((m "wake-slash") "status" OPERATOR))
  (check (= "wakes are off; /wake on turns them on" status) status)
  (check (string/find "(cron/wake :on)" (wake :status)) "the model's status still names its call")
  (check (= "[on|off|now|status]" (get-in cells/state [:commands "wake" :args])) "its usage names the verbs"))

(deftest "/wake: words after a verb are refused, and the wake stays as it was"
  (runtime)
  (check (= "/wake on takes nothing after it (not “extra”)" (caught |((m "wake-slash") "on extra" OPERATOR))))
  (check (string/find "wakes are off;" ((m "wake-slash") "status" OPERATOR)) "the refused on did not turn wakes on")
  (check (= "/wake status takes nothing after it (not “zz”)" (caught |((m "wake-slash") "Status zz" OPERATOR)))))

(deftest "/wake takes a choice begun as that choice, and a shared start names its choices first"
  (runtime)
  (check (string/find "wakes are off" ((m "wake-slash") "st" OPERATOR)) "`st' is status")
  (check (= "/wake has no choice named “o”: did you mean “on” or “off”? It takes on, off, now or status."
            (caught |((m "wake-slash") "o" OPERATOR)))
         "a start two choices share names those two"))

(deftest "/wake reads a quoted word as the word, and refuses a quote never closed"
  (def e (caught |((m "wake-slash") "\"on\" \"a b\"" OPERATOR)))
  (check (= "/wake on takes nothing after it (not “a b”)" e) e)
  (def e (caught |((m "wake-slash") "\"on" OPERATOR)))
  (check (= "the quote before “on” is never closed: close it after the word" e) e))

(deftest "/cron run wake and resume wake are refused in /wake's words, no call a person cannot type"
  (runtime)
  (wake-on)
  (wake :off)
  (each verb ["run" "resume"]
    (def e (caught |((m "slash") (string verb " wake") OPERATOR)))
    (check (= "the wake job is /wake's: /wake on turns it on, /wake now wakes it once, /wake off stops it" e) (string/format "%s: %j" verb e)))
  (check (string/find "(cron/wake :on ...)" (caught |((m "run") "wake"))) "the model's refusal still names its calls"))

(deftest "route: the jobs panel's resume and run on the wake job turn wakes on and wake it once"
  (runtime)
  (wake-on)
  (wake :off)
  (def e (caught |(cells/api "POST" "/api/cron/jobs?op=run&id=wake")))
  (check (= "wakes are off; /wake on first" e) (string/format "%j" e))
  (def on (cells/api "POST" "/api/cron/jobs?op=resume&id=wake"))
  (check (string/has-prefix? "wakes on; next wake " (on "text")) (on "text"))
  (check (not (string/find "\n" (on "text"))) "one line, for a sheet's row")
  (check (= "active" (get-in on ["jobs" 0 "state"])))
  (def ran (cells/api "POST" "/api/cron/jobs?op=run&id=wake"))
  (check (string/has-prefix? "woke into session cron-wake" (ran "text")) (ran "text"))
  (check (= 1 (length submits)) "one wake turn"))

(deftest "/wake with its job removed says wakes are off, not that they never were on; off is the same plain answer"
  (runtime)
  (wake-on)
  (wake :off)
  (def off ((m "wake-slash") "off" OPERATOR))
  ((m "slash") "remove wake" OPERATOR)
  (check (= "wakes are off; /wake on turns them on" ((m "wake-slash") "status" OPERATOR)))
  (check (= "wakes are already off; only /wake on turns them on" off) off)
  (check (= off ((m "wake-slash") "off" OPERATOR)) "with the job there or gone"))

(finish)
