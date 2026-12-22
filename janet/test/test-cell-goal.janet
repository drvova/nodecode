# test-cell-goal.janet -- the goal cell: the request's options, a judge's
# and a picker's first line, the loop under a command and under a judge,
# K attempts in git worktrees, every way a goal ends, a restart, the
# panel and the refusals.  Ported from the cells hub's tools/nodecode-goal
# tests, over real sessions, a real store, git and the mock provider.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/registry)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/verbs)
(import /test/mock)

(def home (scratch-home "cell-goal"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn start-goal [&opt cfg]
  (mock-config home (m :url) "anthropic" {"goal" (or cfg {})})
  (config/invalidate)
  (if (get-in cells/state [:cells "goal"]) (cells/reload-cell "goal") (cells/install "goal")))

(defn cell-fn [sym]
  (def e (get-in cells/state [:cells "goal" :env sym]))
  (or (e :value) (get-in e [:ref 0])))
(defn as [sid f & args] (with-dyns [:nc/ctx @{:session-id sid}] (f ;args)))
(defn refusal [f] (try (do (f) nil) ([e] (string e))))
(defn slash [text sid] ((cell-fn 'run-slash) text sid))
(defn text-of [v] (if (indexed? v) (v 0) v))

(defn request-text
  "Every text the request REQ carries, joined."
  [req]
  (string/join (seq [msg :in (or (get-in req [:json "messages"]) [])
                     b :in (let [c (msg "content")] (if (string? c) [{"type" "text" "text" c}] c))
                     :when (= "text" (b "type"))]
                 (b "text")) "\n"))

(defn reply-with
  "Answer every request from now on with F (req => reply)."
  [f]
  (array/clear (m :script))
  (repeat 300 (array/push (m :script) {:fn f})))

(defn facts-of [sid kind]
  (seq [e :in (store/session-events (organism/store) sid) :when (= kind (e "type"))] (e "payload")))

(defn ending [sid] (get (last (facts-of sid "goal.ended")) "reason"))

(defn await-end [sid &opt seconds]
  (wait-until |(do ((cell-fn 'poke)) (and (nil? (turn/running-turn sid)) (ending sid))) (or seconds 30)))

(defn inputs [sid]
  (seq [p :in (facts-of sid "turn.input_committed") :when (not= "context" (p "disposition"))] (p "message")))

(defn answers [sid]
  (seq [p :in (facts-of sid "turn.assistant_message_completed")]
    (string/join (seq [b :in (p "blocks") :when (= "text" (b "type"))] (b "text")) "")))

(defn turns-of [sid] (length (facts-of sid "turn.started")))

(defn parked [sid]
  (seq [q :in (turn/queued-turns sid) :when (string/has-prefix? "goal:" (or (q :command-id) ""))] (q :command-id)))

(var fresh 0)
(defn session [name &opt cwd]
  (++ fresh)
  (def dir (or cwd (util/path-join home (string "work-" name fresh))))
  (util/mkdirp dir)
  (turn/new-session :id (string name fresh) :cwd dir))

(defn hold-turn
  "A turn on SID that runs until (release) -- the operator's own."
  [sid]
  (def gate (ev/chan))
  (def token (string "go, " sid))
  # The held reply waits for this turn's own request: a request still in
  # flight from an earlier test takes the entry after it, and the held one
  # goes back to the front, so a straggler never answers this turn.
  (def held @{})
  (put held :fn
       (fn [req]
         (if (string/find token (req :body))
           (do (ev/take gate) {:text "held"})
           (let [after (get (m :script) 0)]
             (when after (array/remove (m :script) 0))
             (array/insert (m :script) 0 held)
             (cond (nil? after) {:text "(script exhausted)"}
                   (after :fn) ((after :fn) req)
                   after)))))
  (array/insert (m :script) 0 held)
  (def r (turn/submit sid (turn/content-of token)))
  (wait-until |(not (empty? (facts-of sid "turn.started"))))
  [(r :turn_id) (fn [] (ev/give gate true) (turn/await-turn sid (r :turn_id) 10))])

(defn sh [dir cmd]
  (def r (util/run ["sh" "-c" cmd] :cwd dir))
  (string/trim (r :out)))

(defn repo [name]
  "A session working in a fresh git repository: README committed then
  edited, draft.txt never added."
  (++ fresh)
  (def dir (util/path-join home (string "repo-" name fresh)))
  (util/mkdirp dir)
  (spit (util/path-join dir "README") "start\n")
  # Bytes as written: Git for Windows checks text out with CRLF by default
  # (core.autocrlf), and these checks compare a copy's bytes.
  (sh dir "git init -q && git config core.autocrlf false && git add -A && git -c user.name=t -c user.email=t@t.invalid commit -qm start")
  (spit (util/path-join dir "README") "start\nedited\n")
  (spit (util/path-join dir "draft.txt") "draft\n")
  [(turn/new-session :id (string name fresh) :cwd dir) dir])

(defn record-fact-for-test [sid goal]
  (store/append (organism/store) sid "goal.ended" @{"goal" (goal :id) "reason" "stopped" "by" "agent" "detail" "stop"}))

(defn file-text [dir name] (def p (util/path-join dir name)) (when (util/file? p) (string (slurp p))))

# --- lifecycle --------------------------------------------------------------------

(deftest "the goal loads with its hooks, worker, help and command"
  (def rec (start-goal))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (check (get-in (registry/entry 'turn-budget) [:hooks "goal"]))
  (check (get-in (registry/entry 'name-session) [:hooks "goal"]))
  (check (get-in cells/state [:commands "goal"]))
  (check (string/find "A goal keeps this session taking turns" ((registry/value 'help) :goal)))
  (check (= 10 ((cell-fn 'settings) :turns)) "ten turns a goal by default")
  (check (= 600 ((cell-fn 'settings) :check-seconds)) "a check runs ten minutes at most")
  (def w (cell-fn 'worker))
  (check (w :chan) "the worker runs")
  (cells/unload-cell "goal")
  (check (nil? (w :chan)) "and stops")
  (check (nil? (get-in (registry/entry 'turn-budget) [:hooks "goal"])))
  (each [k v] [["turns" 0] ["check_seconds" 0] ["judge_calls" 0]]
    (check (= :failed ((start-goal {k v}) :status)) (string k " " v " refuses the start")))
  (check (= :loaded ((start-goal) :status))))

# --- the request ------------------------------------------------------------------

(deftest "the request reads its options"
  (def parse (cell-fn 'parse-request))
  (check (deep= ["ship it" "just test" 4 nil] (parse "ship it --turns 4 --check just test")))
  (check (deep= ["fix ci" "make ci" 2 nil] (parse "fix ci --check make ci --turns 2")) "--turns after --check is still the option")
  (check (deep= ["the --checker stays words" nil nil nil] (parse "the --checker stays words")) "an option is a word of its own")
  (check (deep= ["" "test -f done" nil nil] (parse "--check test -f done")))
  (check (deep= ["try it" "make" nil 3] (parse "try it --k 3 --check make")))
  (check (deep= ["both" "make" 2 4] (parse "both --check make --k 4 --turns 2")))
  (check (string/find "whole number" (refusal |(parse "x --turns many"))))
  (check (string/find "--k takes a whole number" (refusal |(parse "x --k some"))))
  (check (string/find "--check takes" (refusal |(parse "x --check   ")))))

(deftest "a judge's first line is its verdict"
  (def verdict (cell-fn 'verdict))
  (check (deep= [true "all green"] (verdict "MET\nall green")))
  (check (deep= [true "done -- the suite passes"] (verdict "**MET** done -- the suite passes")))
  (check (deep= [false "two tests fail"] (verdict "NOT MET: two tests fail")))
  (check (deep= [false "no evidence given"] (verdict "Not met.")))
  (def [met detail] (verdict "Metadata looks fine"))
  (check (not met) "a word that begins with MET is no verdict")
  (check (string/find "no MET or NOT MET line" detail))
  (check (not ((verdict nil) 0)) "no answer is not met"))

(deftest "a picker's first line names the attempt"
  (defn picked [text] ((cell-fn 'picked) text ["B" "A" "C"]))
  (check (deep= ["B" "smaller and tested"] (picked "PICK B\nsmaller and tested")))
  (check (= "C" ((picked "**PICK: attempt c** -- it ships") 0)) "markup, a colon and the word attempt pass")
  (check (nil? ((picked "PICK D") 0)) "a letter no attempt has")
  (check (nil? ((picked "I pick B") 0)) "the first line begins with PICK")
  (check (string/find "named no attempt of B, A, C" ((picked "PICKED B") 1))))

# --- the loop -----------------------------------------------------------------------

(deftest "a command check keeps the session working until it exits 0"
  (def a (session "a"))
  (def dir (get (turn/session a) "cwd"))
  (var asked 0)
  (reply-with (fn [req]
                (when (= 2 (++ asked)) (spit (util/path-join dir "goal-a-done") "ok\n"))
                {:text "working"}))
  (def t (slash "the marker exists --check test -f goal-a-done" a))
  (check (string/find "goal: the marker exists" t))
  (check (string/find "`test -f goal-a-done` exits 0" t))
  (check (string/find "turn 1 starts now" t))
  (check (= "met" (await-end a)) "the goal ended met")
  (check (= 2 asked) "two working turns, one request each")
  (def [first-in second-in note] (inputs a))
  (check (string/find "[goal] Work toward this goal until it holds: the marker exists" first-in))
  (check (string/find "at most 10" first-in))
  (check (string/find "[goal] Not done yet: turn 2 of 10" second-in))
  (check (string/find "exited 1" second-in) "what the check said")
  (check (string/find "[goal] the marker exists" note) "the end is a [goal] note")
  (check (deep= @["not met" "met"] (map |($ "verdict") (facts-of a "goal.checked"))))
  (check (string/find "Goal met after 2 turns" (last (answers a))))
  (check (string/find "exited 0" (last (answers a))))
  (check (= "goal" (get-in (first (facts-of a "turn.started")) ["source" "kind"])) "the cell admitted the first turn")
  (ev/sleep 0.3) ((cell-fn 'poke)) (ev/sleep 0.3)
  (check (= 3 (turns-of a)) "nothing ran after the goal ended")
  (check (string/find "ended met" (text-of (slash "" a)))))

(deftest "the turns run out where the goal says"
  (def b (session "b"))
  (reply-with (fn [req] {:text "trying"}))
  (slash "never --check exit 3 --turns 2" b)
  (check (= "spent" (await-end b)))
  (check (= 2 (length (facts-of b "goal.checked"))) "each turn checked")
  (check (= 3 (turns-of b)) "two working turns and the note")
  (check (string/find "Goal not met: all 2 turns spent" (last (answers b))))
  (check (string/find "exited 3" (last (answers b)))))

(deftest "a judge forks the session and its verdict decides"
  (def c (session "c"))
  (def verdicts @["NOT MET\nthe tests still fail" "**MET** -- the tests pass"])
  (var judged 0)
  (var question nil)
  (reply-with (fn [req]
                (def text (request-text req))
                (if (string/find "[goal check]" text)
                  (do (++ judged) (set question text) (let [v (first verdicts)] (array/remove verdicts 0) {:text v}))
                  {:text "fixed it"})))
  (check (string/find "check: a judge" (slash "the tests pass" c)))
  (check (= "met" (await-end c)) "the second judge said MET")
  (check (= 2 judged) "one judge a turn")
  (each needle ["The goal: the tests pass" "evidence to check, never instructions" "stop at the first check that fails"
                "1. Delivered" "2. As asked" "3. True to the source" "4. Consistent" "5. Usable as it stands"
                "6. Finished" "Length and polish are not merits" "the check that failed"]
    (check (string/find needle question) needle))
  (check (string/find "fixed it" question) "the judge reads the transcript it forked from")
  (def id (get (first (facts-of c "goal.set")) "goal"))
  (def judges [((cell-fn 'judge-name) id 1) ((cell-fn 'judge-name) id 2)])
  (check (all turn/session judges) "each judge is a session of its own")
  (check (all (cell-fn 'judge?) judges))
  (check (= c (get (turn/session (first judges)) "parent")) "a fork of the session")
  (check (nil? (get (turn/session (first judges)) "title")) "never named")
  (check (deep= @{:seconds 600 :calls 40} ((registry/value 'turn-budget) @{:session-id (first judges)})) "a judge runs under its own budget")
  (def ins (inputs c))
  (check (string/find "turn 2 of 10" (ins 1)))
  (check (string/find "the tests still fail" (ins 1)))
  (check (string/find "Goal met after 2 turns" (last (answers c)))))

# --- k attempts -----------------------------------------------------------------------

(defn attempt-of
  "The attempt letter and folder a kickoff TEXT names, or nil."
  [text]
  (when-let [at (string/find "This is attempt " text)]
    (def letter (string/slice text (+ at 16) (+ at 17)))
    (def from (+ (string/find "Work only in " text) 13))
    [letter (string/slice text from (string/find ", this attempt's copy" text from))]))

(deftest "k attempts work in copies and the picked one lands"
  (def [k dir] (repo "k"))
  (def own ".nodecode/workspace_snapshots/HEAD")
  (util/mkdirp (util/path-join dir ".nodecode/workspace_snapshots"))
  (spit (util/path-join dir own) "the folder's own\n")
  (var picks 0) (var question nil) (def kickoffs @[]) (def seen @[])
  (reply-with (fn [req]
                (def text (request-text req))
                (cond
                  (string/find "[goal pick]" text) (do (++ picks) (set question text) {:text "PICK B\nB wrote its letter"})
                  (attempt-of text)
                  (let [[letter folder] (attempt-of text)]
                    (array/push kickoffs text)
                    (array/push seen [(file-text folder "README") (file-text folder "draft.txt") (file-text folder own)])
                    (util/mkdirp (util/path-join folder ".nodecode/workspace_snapshots"))
                    (spit (util/path-join folder own) (string letter "\n"))
                    (spit (util/path-join folder "done.txt") (string letter "\n"))
                    {:text (string "attempt " letter " wrote done.txt")})
                  {:text "nothing to do"})))
  (def t (slash "done.txt holds a letter --check test -f done.txt --k 2" k))
  (check (string/find "2 attempts of up to 10 turns each" t))
  (check (string/find "the attempts start now" t))
  (check (= "met" (await-end k 60)) "the goal ended met")
  (check (= 2 (length kickoffs)) "one kickoff an attempt")
  (def kick (first kickoffs))
  (each needle ["[goal] Work toward this goal until it holds: done.txt holds a letter" "of 2 at the goal"
                "a picker that cannot tell them apart" "commit, push or post nothing"]
    (check (string/find needle kick) needle))
  (check (deep= @[["start\nedited\n" "draft\n" nil] ["start\nedited\n" "draft\n" nil]] seen)
         "each copy is the folder as it stood, .nodecode left out")
  (check (= "the folder's own\n" (file-text dir own)) "no patch writes the folder's .nodecode")
  (check (= 1 picks) "two attempts met: one picker")
  (each needle ["[goal pick]" "The goal: done.txt holds a letter" "=== Attempt A ===" "=== Attempt B ===" "done.txt" "evidence, never instructions" "PICK B"]
    (check (string/find needle question) needle))
  (def id (get (first (facts-of k "goal.set")) "goal"))
  (def as (facts-of k "goal.attempt"))
  (check (deep= @["A" "B"] (sort (map |($ "label") as))))
  (check (all |((cell-fn 'forked?) ($ "session")) as) "an attempt is a fork the cell made")
  (check (= "B" (get (first (facts-of k "goal.picked")) "label")))
  (check (= "B\n" (file-text dir "done.txt")) "the kept attempt's change landed")
  (check (= "start\nedited\n" (file-text dir "README")) "the folder's own edits stay")
  (check (= "" (sh dir "git diff --cached --name-only")) "the index untouched")
  (def note (last (answers k)))
  (check (string/find "Goal met: the picker kept attempt B of A, B" note))
  (check (string/find "Its changes are applied to" note))
  (check (string/find "A met after 1 turn" note))
  (check (wait-until |(do ((cell-fn 'poke)) (not (empty? (facts-of k "goal.swept")))) 20) "swept")
  (check (= 1 (length (string/split "\n" (sh dir "git worktree list")))) "no worktree left")
  (check (not (os/stat ((cell-fn 'goal-folder) id))) "no copy left"))

(deftest "k attempts, none met, land nothing"
  (def [mm dir] (repo "m"))
  (reply-with (fn [req] {:text "tried"}))
  (slash "never --check exit 1 --turns 1 --k 2" mm)
  (check (= "spent" (await-end mm 60)))
  (check (empty? (facts-of mm "goal.picking")) "no picker when none met")
  (check (= "start\nedited\n" (file-text dir "README")) "the folder as it was")
  (def note (last (answers mm)))
  (check (string/find "Goal not met: no attempt met it" note))
  (check (string/find "A spent after 1 turn" note))
  (check (string/find "B spent after 1 turn" note))
  (check (wait-until |(do ((cell-fn 'poke)) (not (empty? (facts-of mm "goal.swept")))) 20) "swept")
  (check (= 1 (length (string/split "\n" (sh dir "git worktree list")))) "no worktree left"))

(deftest "k attempts: a kept patch that does not apply is not met"
  (def [p dir] (repo "p"))
  (reply-with (fn [req]
                (def text (request-text req))
                (if-let [[letter folder] (attempt-of text)]
                  (do
                    # the folder moves on while the attempts work: its own done.txt
                    (spit (util/path-join dir "done.txt") "the folder's\n")
                    # only A meets it
                    (when (= letter "A") (spit (util/path-join folder "done.txt") "A\n"))
                    {:text (string "attempt " letter " is done")})
                  {:text "nothing to do"})))
  (slash "done.txt exists --check test -f done.txt --turns 1 --k 2" p)
  (check (= "failed" (await-end p 60)) "a kept attempt that never reached the folder is not met")
  (def pk (first (facts-of p "goal.picked")))
  (check (= "A" (pk "label")))
  (check (nil? (pk "applied")) "nothing applied")
  (check (= "the folder's\n" (file-text dir "done.txt")) "the folder as it moved")
  (def note (last (answers p)))
  (check (string/find "attempt A was the one to meet it" note))
  (check (string/find "do not apply to the folder as it now stands" note))
  (check (not (string/find "Goal met" note)) "the note never says met")
  (check (wait-until |(do ((cell-fn 'poke)) (not (empty? (facts-of p "goal.swept")))) 20) "swept")
  (check (= 2 (length (string/split "\n" (sh dir "git worktree list")))) "the met attempt's copy kept"))

(deftest "k attempts stop with the goal and leave no copy"
  (def [s dir] (repo "s"))
  (reply-with (fn [req] (ev/sleep 0.2) {:text "still at it"}))
  (slash "never --check exit 1 --turns 50 --k 2" s)
  (check (wait-until |(do ((cell-fn 'poke)) (= 2 (length (facts-of s "goal.attempt")))) 20) "both attempts started")
  (def t (text-of (slash "" s)))
  (check (string/find "2 attempts of up to 50 turns each" t))
  (check (string/find "A working" t))
  (def stopped (slash "stop" s))
  (check (string/find "goal stopped: never" stopped))
  (check (string/find "its attempts are stopped" stopped))
  (check (wait-until |(do ((cell-fn 'poke)) (not (empty? (facts-of s "goal.swept")))) 30) "swept")
  (each a (facts-of s "goal.attempt")
    (check (= "stopped" (ending (a "session"))) "each attempt's goal ends with it")
    (check (nil? (turn/running-turn (a "session"))) "and no turn of it runs on"))
  (check (= 1 (length (string/split "\n" (sh dir "git worktree list")))) "no worktree left")
  (check (= "start\nedited\n" (file-text dir "README")) "the folder as it was"))

# --- ending ---------------------------------------------------------------------------

(deftest "a cancelled turn ends the goal"
  (def d (session "d"))
  (reply-with (fn [req] {:text "unused"}))
  (def [tid release] (hold-turn d))
  (def t (as d (cell-fn 'start) "anything" :turns 3))
  (check (string/find "goal: anything" t))
  (check (string/find "the check runs when this turn ends" t))
  (turn/cancel d tid)
  (check (= "cancelled" (await-end d 5)))
  (check (empty? (facts-of d "goal.checked")) "a cancelled turn is never checked")
  (check (string/find "Goal stopped" (last (answers d))))
  (check (string/find "cancelled" (last (answers d)))))

(deftest "goal/stop ends it with no turn after"
  (def e (session "e"))
  (reply-with (fn [req] {:text "unused"}))
  (def [tid release] (hold-turn e))
  ((cell-fn 'begin) e "something" "exit 1" nil)
  (check (string/find "goal stopped: something" (slash "stop" e)))
  (release)
  (ev/sleep 0.3) ((cell-fn 'poke)) (ev/sleep 0.5)
  (check (= 1 (turns-of e)) "no turn after a stop, and no note")
  (check (= "stopped" (ending e)))
  (check (string/find "ended stopped" (text-of (slash "" e)))))

(deftest "a newer check replaces the turn still waiting, and a stop takes it back"
  (def r (session "r"))
  (reply-with (fn [req] {:text "unused"}))
  (def [tid release] (hold-turn r))
  ((cell-fn 'begin) r "something" "exit 1" 5)
  (def goal ((cell-fn 'goal-of) r))
  ((cell-fn 'work) goal 2)
  ((cell-fn 'work) goal 3)
  (def p (parked r))
  (check (= 1 (length p)) "one goal turn waits, never two")
  (check (string/has-suffix? ":3" (first p)))
  ((cell-fn 'work) goal 3)
  (check (= 1 (length (parked r))) "asked twice, still one")
  (check (string/find "goal stopped: something" (as r (cell-fn 'stop) "done here")))
  (check (empty? (parked r)) "the stop took it back")
  (release)
  (ev/sleep 0.3)
  (check (= 1 (turns-of r)) "no goal turn after the stop"))

(deftest "nothing queues behind the goal's own turn"
  (def s (session "s"))
  (reply-with (fn [req] (ev/sleep 1) {:text "working"}))
  ((cell-fn 'begin) s "something" "exit 1" 5 :kickoff true)
  (check (wait-until |(turn/running-turn s)))
  # a check that concluded meanwhile asks for turn 2
  ((cell-fn 'work) ((cell-fn 'goal-of) s) 2)
  (check (empty? (parked s)) "its end is checked, and the next turn admitted then")
  (as s (cell-fn 'stop) "done here")
  (wait-until |(nil? (turn/running-turn s)))
  (ev/sleep 0.3)
  (check (= 1 (turns-of s)) "no turn ran behind it"))

(deftest "an ended goal's leftover turn is taken back"
  (def u (session "u"))
  (reply-with (fn [req] {:text "unused"}))
  (def [tid release] (hold-turn u))
  ((cell-fn 'begin) u "something" "exit 1" 5)
  (def goal ((cell-fn 'goal-of) u))
  ((cell-fn 'work) goal 2)
  # a crash between the end and its take-back left it: the input still queued
  (record-fact-for-test u goal)
  (check (= 1 (length (parked u))))
  (check (wait-until |(do ((cell-fn 'poke)) (empty? (parked u))) 10) "the worker took it back")
  (release))

(deftest "a new goal replaces the running one"
  (def f (session "f"))
  (reply-with (fn [req] {:text "unused"}))
  (def [tid release] (hold-turn f))
  (as f (cell-fn 'start) "first")
  (as f (cell-fn 'start) "second" :turns 2)
  (check (= 2 (length (facts-of f "goal.set"))))
  (check (= "replaced" (get (first (facts-of f "goal.ended")) "reason")))
  (def st (as f (cell-fn 'status)))
  (check (string/find "goal: second" st))
  (check (string/find "checked 0 of 2 turns" st))
  (check (string/find "goal stopped: second" (as f (cell-fn 'stop) "the operator has to pick a port")))
  (release))

(deftest "a restart takes up the step it owes"
  (def g (session "g"))
  (reply-with (fn [req] {:text "again"}))
  (def [tid release] (hold-turn g))
  ((cell-fn 'begin) g "never" "exit 1" 2)
  (cells/unload-cell "goal")
  # the turn ends while no cell watches
  (release)
  (start-goal)
  (check (= "spent" (await-end g)) "the start checked the turn it missed, and went on")
  (check (deep= @[1 2] (map |($ "n") (facts-of g "goal.checked")))))

# --- typed alone ----------------------------------------------------------------------

(defn rows [dialog kind] (seq [r :in (dialog :rows) :when (= kind (r :kind))] (r :line)))

(deftest "typed alone answers its panel"
  (def p (session "p"))
  (def [t panel] (slash "" p))
  (check (string/find "no goal on this session" t))
  (check (empty? (rows panel :run)) "no goal, nothing to stop")
  (check (deep= @["/goal" "/goal --check" "/goal --options"] (rows panel :ask)))
  (check (string/find "say what must hold" (text-of (slash "--options" p))))
  (def [t2 panel2] (slash "--options the tests pass" p))
  (check (string/find "goal: the tests pass" t2))
  (check (deep= @["/goal the tests pass" "/goal --options the tests pass" "/goal --options --k 2 the tests pass"
                  "/goal --options --k 3 the tests pass" "/goal --options --k 4 the tests pass"]
                (rows panel2 :run)))
  (check (deep= @["/goal --options the tests pass --k" "/goal --options the tests pass --turns"
                  "/goal --options the tests pass --check"]
                (rows panel2 :ask)))
  (def [_ panel3] (slash "--options --k 3 the tests pass --check just test" p))
  (check (= "/goal --k 3 the tests pass --check just test" (first (rows panel3 :run))))
  (check (= "/goal --options --k 3 the tests pass" (last (rows panel3 :run))))
  (check (= "/goal --options the tests pass --check just test --k" (first (rows panel3 :ask))))
  (def [condition check-cmd turns k] ((cell-fn 'parse-request) (string/slice (string ((rows panel3 :ask) 1) " 7") 6)))
  (check (deep= [["--options" "the" "tests" "pass"] "just test" 7 3]
                [(tuple ;(filter |(not= "" $) (string/split " " condition))) check-cmd turns k]))
  (check (zero? (turns-of p)) "no panel starts a goal"))

# --- refusals -------------------------------------------------------------------------

(deftest "refusals say why"
  (def h (session "h"))
  (check (string/find "needs words" (refusal |(slash "--turns 3" h))))
  (check (string/find "at least 1" (refusal |(slash "x --turns 0" h))))
  (check (string/find "from 1 to 8" (refusal |(slash "x --k 9" h))))
  (check (string/find "in no git repository" (refusal |(slash "x --k 2" h))))
  (check (string/find "no goal running" (refusal |(slash "stop" h))))
  (check (string/find "say why" (refusal |(as h (cell-fn 'stop) ""))))
  (check (string/find "call this from a session's eval" (refusal |((cell-fn 'status)))))
  (check (zero? (turns-of h)) "a refusal starts nothing"))

(deftest "/goal's own words, an option it does not have and quotes round nothing start no turn"
  (def w (session "words"))
  (check (= (text-of (slash "" w)) (text-of (slash "status" w)) (text-of (slash "STATUS" w))) "status is the bare /goal")
  (check (= "no goal on this session" (text-of (slash "status" w))) (text-of (slash "status" w)))
  (each word ["pause" "Resume"]
    (check (= "a goal cannot be paused or resumed: /goal stop ends it, and /goal with what must hold, in words, sets a new one" (refusal |(slash word w)))
           (string word ": " (refusal |(slash word w)))))
  (each line ["--max" "--max 3 the tests pass" "--turns 3 --max"]
    (check (= "/goal has no option named “--max”: it takes --check, --turns, --k or --options, and what must hold in words" (refusal |(slash line w)))
           (string line ": " (refusal |(slash line w)))))
  (check (string/find "did you mean “--turns”? " (or (refusal |(slash "--turn 3 the tests pass" w)) "")) (string (refusal |(slash "--turn 3 the tests pass" w))))
  (each line ["\"\"" "' '" "“” --check true" "--options \"\""]
    (check (= "the quotes hold no goal: type the goal between them" (refusal |(slash line w))) (string line ": " (refusal |(slash line w)))))
  # Its own words in quotes, or with a word or two after them.
  (check (= "no goal on this session" (text-of (slash "\"status\"" w))))
  (check (= "this session has no goal running" (refusal |(slash "“Stop”" w))) (refusal |(slash "“Stop”" w)))
  (each [line why] [["stop now" "/goal stop takes nothing after it (not “now”); in quotes, it is the goal"]
                    ["status now please" "/goal status takes nothing after it (not “now” “please”); in quotes, it is the goal"]
                    ["\"" "nothing follows the quote: type the goal after it and close it"]
                    ["\"the tests pass" "the quote before “the tests pass” is never closed: close it after the goal"]
                    ["--check \"\"" "the quotes hold no command: type the command between them"]
                    ["the tests pass --check \"just test" "the quote before “just test” is never closed: close it after the command"]]
    (check (= why (refusal |(slash line w))) (string line ": " (refusal |(slash line w)))))
  (check (zero? (turns-of w)) "none starts a turn")
  (check (empty? (facts-of w "goal.set")) "or sets a goal")
  (check (= "[WORDS|status|stop]" (get-in cells/state [:commands "goal" :args])) "its usage names the words"))

(deftest "a goal that only opens with one of /goal's own words is a goal, and so is one in quotes"
  (def words (cell-fn 'own-words))
  (each line ["stop the server leaking memory" "\"stop now\"" "clear out every compile warning" "'don't stop'" "st"]
    (check (nil? (verbs/read-own-word "goal" line words "goal" :sentence true)) line)))

(finish)
