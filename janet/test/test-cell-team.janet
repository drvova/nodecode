# test-cell-team.janet -- the team cell: its section, team/open's directory
# and nodes, the byte-identical prompt, the slot claim, what a node has left
# and the budget hook, the layer hook, /team's standing team (seat, steer,
# replace a spent node, stop), the SCORES reading and the watch.  Ported
# from the cells hub's tools/nodecode-team tests, over real sessions, a real
# store and the mock provider.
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
(import /nodecode/paths)
(import /test/mock)

(def home (scratch-home "cell-team"))
# The scripts a team's directory holds call this program back (its lock
# and append); main sets this in the executable.
(set util/self-argv (bin))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn start-team [&opt cfg]
  (mock-config home (m :url) "anthropic" {"team" (or cfg {"nodes" 2})})
  (config/invalidate)
  (if (get-in cells/state [:cells "team"]) (cells/reload-cell "team") (cells/install "team")))

(defn cell-fn [sym]
  (def e (get-in cells/state [:cells "team" :env sym]))
  (or (e :value) (get-in e [:ref 0])))
(defn as [sid f & args] (with-dyns [:nc/ctx @{:session-id sid}] (f ;args)))
(defn refusal [f] (try (do (f) nil) ([e] (string e))))
(defn slash [sid text] ((cell-fn 'run-slash) text sid))
(defn text-of [v] (if (indexed? v) (v 0) v))

(defn reply-with [f]
  (array/clear (m :script))
  (repeat 300 (array/push (m :script) {:fn f})))

(defn facts-of [sid kind]
  (seq [e :in (store/session-events (organism/store) sid) :when (= kind (e "type"))] (e "payload")))

(defn inputs [sid]
  (seq [p :in (facts-of sid "turn.input_committed") :when (not= "context" (p "disposition"))] (p "message")))

(defn settled? [nodes] (all |(and (nil? (turn/running-turn $)) (empty? (turn/queued-turns $))) nodes))

(defn sh [dir cmd]
  (string/trim ((util/run ["sh" "-c" cmd] :cwd dir) :out)))

(defn lines-of [dir name]
  (filter |(not= "" $) (string/split "\n" (string (slurp (util/path-join dir name))))))

(var fresh 0)
(defn session [name]
  (++ fresh)
  (def dir (util/path-join home (string "work-" name fresh)))
  (util/mkdirp dir)
  (turn/new-session :id (string name fresh) :cwd dir))

(def scorer (util/path-join home "toy-score"))
(spit scorer "#!/bin/sh\nn=$(cat \"$1\" 2>/dev/null) || exit 1\necho \"$n\"\n[ \"$n\" -ge 10 ]\n")
(os/chmod scorer 8r755)

(reply-with (fn [req] {:text "done"}))

# --- the section -------------------------------------------------------------------

(deftest "the team loads with its hooks, verbs, help and command"
  (def rec (start-team))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (check (get-in (registry/entry 'turn-budget) [:hooks "team"]))
  (check (get-in (registry/entry 'may-keep?) [:hooks "team"]))
  (check (get-in cells/state [:commands "team"]))
  (check (= (cell-fn 'primer) ((registry/value 'help) :team)))
  (check (= 2 ((cell-fn 'settings) :nodes)) "nodes is read")
  (check (= 1500000 ((cell-fn 'settings) :budget-tokens)) "and the defaults stand")
  (check (= 7200 ((cell-fn 'settings) :budget-seconds)))
  (each [k v] [["nodes" 0] ["nodes" 6] ["budget_tokens" 0] ["budget_seconds" -1]]
    (check (= :failed ((start-team {k v}) :status)) (string k " " v " refuses the start")))
  (check (string/find "a team is 1 to 5 sessions" (string ((start-team {"nodes" 6}) :error))))
  (check (= :loaded ((start-team) :status))))

# --- open ---------------------------------------------------------------------------

(deftest "team/open writes the directory and starts N identical nodes"
  (def opener (session "opener"))
  (def dir (util/path-join home "teams" "big"))
  (def answer (as opener (cell-fn 'open) "Make the number big." :score scorer :dir dir))
  (def d (string dir "/"))
  (check (string/find d answer) "the answer names the directory")
  (def config ((cell-fn 'read-config) d))
  (def nodes (config :nodes))
  (check (wait-until |(settled? nodes) 20) "both nodes ran their first turn")
  (each name ["TASK.md" "LOG" "DISCONFIRMED" "ADOPTED" "best.lock" "SCORES" "score" "verify" "note" "lock" "best" "slots" "team.jdn"]
    (check (os/stat (util/path-join d name)) name))
  (check (nil? (os/stat (util/path-join d "SOLVED"))) "SOLVED is a node's to write")
  (check (deep= @["Make the number big."] (lines-of d "TASK.md")))
  (check (= opener (config :origin)))
  (check (deep= [(string "team-" opener "-node-0") (string "team-" opener "-node-1")] (tuple ;nodes))
         "each node is named team-<team>-node-<k>")
  (each id nodes
    (def s (turn/session id))
    (check (= d (s "cwd")) "its directory is the team's")
    (check (= opener (s "parent")) "a node of the session that opened the team")
    (check (nil? (s "anchor-turn-id")) "detached")
    (check (= "team" (s "kind")))
    (check (= "team" (get-in (first (facts-of id "turn.started")) ["source" "kind"])) "provenance: source kind team"))
  (def first-input (first (inputs (nodes 0))))
  (def second-input (first (inputs (nodes 1))))
  (check (string/has-prefix? (string "[" (nodes 0) "] ") first-input) "the node's marker leads its first input")
  (check (string/has-prefix? (string "[" (nodes 1) "] ") second-input))
  (def body (string/slice second-input (+ 3 (length (nodes 1)))))
  (check (= body (string/slice first-input (+ 3 (length (nodes 0))))) "the body behind the marker is byte-identical")
  (check (string/has-prefix? "Make the number big.\n\nYou are one of 2 identical" body))
  (check (nil? (string/find "\n" body (length "Make the number big.  "))) "one paragraph")
  (def claim (sh d (string/format "awk 'match($0,/`for i in [^`]*`/){print substr($0,RSTART+1,RLENGTH-2)}' <<'EOF'\n%s\nEOF" body)))
  (check (string/find "$(seq 0 1)" claim) "the slots are 0 to N-1")
  (check (= "0" (sh d claim)) "the first claim wins slot 0")
  (check (= "1" (sh d claim)) "the second a distinct one")
  (check (= "" (sh d claim)) "and the team is full")
  (check (= :directory (os/stat (util/path-join d "slots/slot-1") :mode)))
  (check (= "solo task" ((cell-fn 'node-prompt) "solo task" 1)) "a team of one reads the task alone")
  # The scripts the nodes run.
  (check (string/has-prefix? "[node 0 " (sh d "./note 0 note \"first finding\"")))
  (check (string/find "note: first finding" (string (slurp (util/path-join d "LOG")))))
  (sh d "./note 1 fail \"it broke\"")
  (check (string/find "fail: it broke" (string (slurp (util/path-join d "DISCONFIRMED")))) "a failure goes to DISCONFIRMED")
  # ./note and ./verify append under this program's own lock (no flock),
  # ./lock runs a command holding best.lock: side by side, no line is cut.
  (sh d "for i in 1 2 3 4 5 6; do ./note $i note \"many $i\" >/dev/null & done; wait")
  (check (= 7 (length (filter |(string/find "] note: " $) (lines-of d "LOG")))) "six writers at once, six whole lines")
  (check (= "held" (sh d "./lock 'echo held > best/held.txt && cat best/held.txt'")) "./lock runs its command")
  (check (= "1" (sh d "./lock 'exit 1'; echo $?")) "and answers its exit code")
  (check (not (string/find "flock" (string (slurp (util/path-join d "note"))))) "no flock(1) in the scripts")
  (spit (util/path-join d "work-0.txt") "7")
  (check (= "score=7 met=0" (sh d "./verify 0 work-0.txt")) "./verify prints the score")
  (spit (util/path-join d "work-1.txt") "12")
  (sh d "./verify 1 work-1.txt")
  (def scores ((cell-fn 'read-scores) d))
  (check (= 2 (length scores)) "and records it in SCORES")
  (check (= 12 ((scores 1) :score)))
  (check ((scores 1) :met))
  (def best (as opener (cell-fn 'best) dir))
  (check (string/find "best: score 12 (task met) by slot 1, artifact work-1.txt, confirmed by ./verify" best) best)
  (spit (util/path-join d "work-1.txt") "3")
  (check (string/find "best: score 7 by slot 0" (as opener (cell-fn 'best) dir)) "a claim ./verify no longer stands behind is passed over"))

(deftest "team/open refuses what it cannot start"
  (def opener (session "refuser"))
  (def dir (util/path-join home "teams" "refused"))
  (check (string/find ":score" (refusal |(as opener (cell-fn 'open) "task" :score "/no/such/score" :dir dir))))
  (check (nil? (os/stat dir)) "a refused open makes nothing")
  (check (refusal |(as opener (cell-fn 'open) "  " :dir dir)) "no task")
  (as opener (cell-fn 'open) "task" :dir dir)
  (def nodes (((cell-fn 'read-config) dir) :nodes))
  (check (wait-until |(settled? nodes) 20))
  (check (string/find "already holds a team" (refusal |(as opener (cell-fn 'open) "again" :dir dir))))
  (check (string/find "node cannot open" (refusal |(as (nodes 0) (cell-fn 'open) "nested" :dir (util/path-join home "teams" "nested"))))))

(deftest "an unscored team/open makes no scorer files and reads its digest"
  (def opener (session "plain"))
  (def dir (util/path-join home "teams" "plain"))
  (def answer (as opener (cell-fn 'open) "Write notes." :dir dir))
  (check (string/find ", unscored" answer))
  (def d (string dir "/"))
  (each name ["score" "verify" "SCORES" "slots"]
    (check (nil? (os/stat (util/path-join d name))) (string "no " name)))
  (def nodes (((cell-fn 'read-config) d) :nodes))
  (check (wait-until |(settled? nodes) 20))
  (def body (string/slice (first (inputs (nodes 0))) (+ 3 (length (nodes 0)))))
  (check (string/find "This team has no scorer" body))
  (check (string/find (get (turn/session opener) "cwd") body) "the opener's directory rides in the task")
  (sh d "./note 0 note \"a finding\"")
  (def best (as opener (cell-fn 'best) dir))
  (check (string/find "best: none -- the team has no scorer" best))
  (check (string/find "last 1 finding of LOG:" best))
  (check (string/find "TASK.md  12 chars" best) best))

# --- what a node has left -------------------------------------------------------------

(deftest "a node runs under what it has left"
  (def opener (session "budget"))
  (start-team {"nodes" 1 "budget_tokens" 1000 "budget_seconds" 600})
  (reply-with (fn [req] {:text "spent" :input-tokens 300 :output-tokens 100}))
  (def dir (util/path-join home "teams" "budget"))
  (as opener (cell-fn 'open) "Spend." :dir dir)
  (def config ((cell-fn 'read-config) dir))
  (def id ((config :nodes) 0))
  (check (wait-until |(settled? [id]) 20))
  (check (= 400 (+ (((cell-fn 'node-spend) id) :input) (((cell-fn 'node-spend) id) :output))))
  (check (= 600 (((cell-fn 'node-left) id config) 0)))
  (def b (turn/turn-budget @{:session-id id}))
  (check (= 600 (b :tokens)) "the hook answers the tokens left")
  (check (<= 590 (b :seconds) 600) "and the team's clock")
  (check (= 10 (((cell-fn 'node-left) id config (+ (config :opened-at) 590)) 1)))
  (check (= -100 (((cell-fn 'node-left) id config (+ (config :opened-at) 700)) 1)))
  (check (not ((cell-fn 'node-spent?) id config)))
  (check ((cell-fn 'node-spent?) id config (+ (config :opened-at) 580)) "a twentieth or less left is spent")
  (check (nil? (turn/turn-budget @{:session-id "team-lookalike"})) "a lookalike is not a node")
  (check (nil? (turn/turn-budget @{:session-id opener})) "nor the opener")
  (turn/submit id (turn/content-of "again"))
  (check (wait-until |(and (settled? [id]) (= 2 (length (facts-of id "turn.started")))) 20))
  (turn/submit id (turn/content-of "and again"))
  (check (wait-until |(and (settled? [id]) (= 3 (length (facts-of id "turn.started")))) 20))
  (check (= 1 ((turn/turn-budget @{:session-id id}) :tokens)) "spent: one token, so the first call is refused")
  (reply-with (fn [req] {:text "done"}))
  (start-team))

(deftest "a node's definitions stay out of the layer"
  (def opener (session "layer"))
  (def dir (util/path-join home "teams" "layer"))
  (as opener (cell-fn 'open) "Define." :dir dir)
  (def id ((((cell-fn 'read-config) dir) :nodes) 0))
  (check (wait-until |(settled? [id]) 20))
  (def may-keep? (registry/value 'may-keep?))
  (check (not (may-keep? @{:session-id id})) "a node keeps nothing")
  (check (= (may-keep? @{:session-id opener}) (may-keep? @{:session-id "anyone"})) "every other session is next's"))

# --- the standing team ------------------------------------------------------------------

(deftest "/team seats the standing team"
  (def op (session "op"))
  (check (= "team: no standing team yet" (text-of (slash op ""))) "before the first /team")
  (check (= "team: no standing team to stop" (slash op "stop")))
  (check (= "team: no standing team yet" (text-of (slash op "status")) (text-of (slash op "“Status”"))) "status is the bare /team")
  (each [typed why] [["\"\"" "the quotes hold no task: type the task between them"]
                     ["\"" "nothing follows the quote: type the task after it and close it"]
                     ["stop now" "/team stop takes nothing after it (not “now”); in quotes, it is the task"]
                     ["pause" "a team cannot be paused or resumed: /team stop ends its turns, and /team with a task, in words, puts it to the team"]]
    (check (= why (refusal |(slash op typed))) (string typed ": " (refusal |(slash op typed)))))
  (check (= "team: no standing team yet" (text-of (slash op ""))) "none of them seats a node")
  (check (= "[WORDS|status|stop]" (get-in cells/state [:commands "team" :args])))
  (def line (slash op "Make the build green."))
  (check (string/find "2 nodes took it" line) line)
  (def dir ((cell-fn 'standing-dir) op))
  (def config ((cell-fn 'read-config) dir))
  (def nodes (config :nodes))
  (check (deep= [(string "team-" op "-node-0") (string "team-" op "-node-1")] (tuple ;nodes)))
  (check (wait-until |(settled? nodes) 20) "every node ran its first turn")
  (check (empty? (facts-of op "turn.started")) "and the session itself took no turn")
  (check (= op (config :origin)))
  (check (deep= @["Make the build green."] (lines-of dir "TASK.md")))
  (each name ["score" "verify" "SCORES" "slots"]
    (check (nil? (os/stat (util/path-join dir name))) (string "no " name ": the standing team has no scorer")))
  (each id nodes
    (check (= (string/slice dir 0 -2) (string/slice ((turn/session id) "cwd") 0 (dec (length dir)))) "the standing directory")
    (check (= op ((turn/session id) "parent")))
    (check (= 1 (length (inputs id)))))
  (def body (string/slice (first (inputs (nodes 0))) (+ 3 (length (nodes 0)))))
  (check (string/has-prefix? "Make the build green.\n\nYou are one of 2 identical" body))
  (check (string/find "nothing you define is kept past this image" body))
  (def [text panel] (slash op ""))
  (check (string/find "best: none -- the team has no scorer" text))
  (check (deep= @["/team" "/team stop"] (map |($ :line) (panel :rows))) "the panel asks a task and offers the stop")
  # A second /team goes to the same nodes, as a follow-up of an idle one.
  (slash op "second")
  (check (wait-until |(and (settled? nodes) (all |(= 2 (length (inputs $))) nodes)) 20))
  (check (= 2 (length (((cell-fn 'read-config) dir) :nodes))) "still team.nodes sessions")
  (each id nodes (check (= (string "[" id "] second") (get (inputs id) 1)) "the marker, then the operator's text"))
  (check (= 1 (length (os/dir (paths/home "team" op)))) "one directory"))

(deftest "/team refuses what it cannot seat"
  (check (string/find "has no session" (refusal |(slash "ghost" "work"))))
  (check (string/find "has no session" (refusal |(slash nil "work"))))
  (def op (session "seated"))
  (slash op "work")
  (def node (string "team-" op "-node-0"))
  (check (wait-until |(settled? [node (string "team-" op "-node-1")]) 20))
  (check (string/find "seats no team" (refusal |(slash node "work"))) "a node's own shell")
  (check (= 1 (length (inputs node))) "and the node took nothing"))

(deftest "a spent node is replaced at the next /team, not prompted"
  (def op (session "spent"))
  (slash op "first")
  (def dir ((cell-fn 'standing-dir) op))
  (def [spent kept] (((cell-fn 'read-config) dir) :nodes))
  (check (wait-until |(settled? [spent kept]) 20))
  # Spend the first node's tokens in the log.
  (store/append (organism/store) spent "turn.usage" @{"input-tokens" 1500000 "output-tokens" 0})
  (check ((cell-fn 'node-spent?) spent ((cell-fn 'read-config) dir)))
  (slash op "second")
  (def nodes (((cell-fn 'read-config) dir) :nodes))
  (def fresh-id (string "team-" op "-node-2"))
  (check (deep= [spent kept fresh-id] (tuple ;nodes)) "the next free k takes the seat; the spent node stays listed")
  (check (wait-until |(settled? nodes) 20))
  (check (= 1 (length (inputs spent))) "the spent node was not prompted")
  (check (= (string "[" kept "] second") (get (inputs kept) 1)))
  (check (string/has-prefix? (string "[" fresh-id "] second\n\nYou are one of 2 identical") (first (inputs fresh-id)))))

(deftest "/team steers each working node and stop stops them"
  (def op (session "steer"))
  (def gate (ev/chan 10))
  (reply-with (fn [req] (ev/take gate) {:text "worked"}))
  (slash op "work")
  (def dir ((cell-fn 'standing-dir) op))
  (def nodes (((cell-fn 'read-config) dir) :nodes))
  (check (wait-until |(all |(= 1 (length (facts-of $ "turn.started"))) nodes) 20) "both nodes are working")
  (def running (map |((turn/running-turn $) :id) nodes))
  (slash op "change course")
  (each [id t] (map tuple nodes running)
    (check (= t ((turn/running-turn id) :id)) "the node's turn runs on")
    (check (empty? (turn/queued-turns id)) "the input waits as a steer, never a follow-up"))
  (def text (slash op "stop"))
  (check (string/find "2 nodes asked to stop" text) text)
  (check (string/find "is kept" text))
  (reply-with (fn [req] {:text "done"}))
  (repeat 4 (ev/give gate true))
  (check (wait-until |(settled? nodes) 20) "every node's turn ended")
  (each id nodes
    (check (= 1 (length (facts-of id "turn.cancelled")))
           (string "one cancel each: " id " wrote "
                   (string/join (seq [e :in (store/session-events (organism/store) id)]
                                  (string (e "type")
                                          (if-let [p (e "payload")]
                                            (string " " (util/truncate (string/format "%j" p) 160)) "")))
                                "; ")))
    (check (= 1 (length (facts-of id "turn.started"))) "and nothing is prompted after it")))

# --- the watch ----------------------------------------------------------------------------

(deftest "team/watch answers once every node settles or SOLVED exists"
  (def opener (session "watch"))
  (def dir (util/path-join home "teams" "watch"))
  (as opener (cell-fn 'open) "Get to ten." :score scorer :dir dir)
  (def d (string dir "/"))
  (def nodes (((cell-fn 'read-config) d) :nodes))
  (check (wait-until |(settled? nodes) 20))
  (spit (util/path-join d "SOLVED") "slot 0")
  (spit (util/path-join d "cand") "11")
  (sh d "./verify 0 cand")
  (def answer (as opener (cell-fn 'watch) dir :poll 0.05))
  (check (string/find "SOLVED" answer) answer)
  (check (string/find "best: score 11 (task met) by slot 0" answer))
  (check (all |(= 1 (length (facts-of $ "turn.started"))) nodes) "a solved team is not prompted again")
  # An unsolved scored team prompts an idle node to go on, three times at most.
  (def dir2 (util/path-join home "teams" "goon"))
  (as opener (cell-fn 'open) "Get to ten." :score scorer :dir dir2)
  (def nodes2 (((cell-fn 'read-config) dir2) :nodes))
  (check (wait-until |(settled? nodes2) 20))
  (def answer2 (as opener (cell-fn 'watch) dir2 :poll 0.05))
  (check (string/find "not solved" answer2))
  (check (string/find "best: none -- no SCORES line was confirmed" answer2))
  (each id nodes2
    (check (= 4 (length (facts-of id "turn.started"))) "the first turn and three promptings")
    (check (= (string "[" id "] " (cell-fn 'continue-text)) (last (inputs id))))))

(deftest "unload removes the hooks"
  (cells/unload-cell "team")
  (check (nil? (get-in (registry/entry 'turn-budget) [:hooks "team"])))
  (check (nil? (get-in (registry/entry 'may-keep?) [:hooks "team"])))
  (check (nil? (get-in cells/state [:commands "team"]))))

(finish)
