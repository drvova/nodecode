# test-cell-experience.janet -- the experience cell: the section, a
# sighting as a ledger line, the decision, the fence, the budget and the
# naming, the recap landing or dropped, attention, and the whole loop -- an
# operator turn, its reflection in an anchored fork, the recap back.  Ported
# from the cells hub's tools/nodecode-experience tests, over real sessions,
# a real store and the mock provider.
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
(import /nodecode/evolve)
(import /test/mock)

(def home (scratch-home "cell-experience"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn start-experience [&opt cfg]
  (mock-config home (m :url) "anthropic" {"experience" (or cfg {})})
  (config/invalidate)
  (if (get-in cells/state [:cells "experience"]) (cells/reload-cell "experience") (cells/install "experience")))

(defn binding-of [sym] (get-in cells/state [:cells "experience" :env sym]))
(defn cell-fn [sym]
  (def e (binding-of sym))
  (or (e :value) (get-in e [:ref 0])))
(defn as [sid f & args] (with-dyns [:nc/ctx @{:session-id sid}] (f ;args)))
(defn refusal [f] (try (do (f) nil) ([e] (string e))))
(defn text-of [v] (if (indexed? v) (v 0) v))

(defn facts-of [sid kind]
  (seq [e :in (store/session-events (organism/store) sid) :when (= kind (e "type"))] e))

(defn settled? [sid] (and (nil? (turn/running-turn sid)) (empty? (turn/queued-turns sid))))

(var fresh 0)
(defn session [name]
  (++ fresh)
  (def dir (util/path-join home (string "work-" name fresh)))
  (util/mkdirp dir)
  (turn/new-session :id (string name fresh) :cwd dir))

(defn run-in [sid text]
  (def ctx @{:session-id sid :strings {}})
  (with-dyns [:nc/ctx ctx]
    (each f (evolve/read-cell text)
      (evolve/eval-form (evolve/rewrite (f :form) (f :text) ctx)))))

(defn exchange [sid input answer] (turn/record-exchange sid input answer))

(defn reflection [& kv]
  (merge @{:origin "nobody" :turn "t0" :child "experience-nobody-t0" :command-id "c" :started 0
           :answer nil :status nil :child-turn nil}
         (table ;kv)))

(defn head-turn [sid] ((last (facts-of sid "turn.completed")) "turn_id"))
(defn input-of [sid turn]
  (get-in (find |(= turn ($ "turn_id")) (facts-of sid "turn.input_committed")) ["payload" "message"]))
(defn answer-of [sid turn]
  ((cell-fn 'answer-text) (get (find |(= turn ($ "turn_id")) (facts-of sid "turn.assistant_message_completed")) "payload")))

(def ledger (util/path-join home "usage.jsonl"))

(array/clear (m :script))
(repeat 50 (array/push (m :script) {:text "ok"}))

# --- the section ------------------------------------------------------------------------

(deftest "the cell loads with its hooks, verbs, help and command"
  (def rec (start-experience))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (each point ['tool-call 'turn-budget 'name-session]
    (check (get-in (registry/entry point) [:hooks "experience"]) (string point)))
  (check (get-in cells/state [:commands "experience"]))
  (check (= (cell-fn 'primer) ((registry/value 'help) :experience)))
  (def s (cell-fn 'settings))
  (check (= "tools" (s :reflect)))
  (check (= true (s :recap)))
  (check (= 1 (s :recap-lines)))
  (check (deep= ["gateway" "in_process"] (s :sources)) "the sources default when empty")
  (check (= 1 (s :repairs)))
  (check ((cell-fn 'state) :chan) "the reflector runs")
  (check (string/find "tools, every or off" (string ((start-experience {"reflect" "maybe"}) :error))) "a choice it does not know")
  (check (= :failed ((start-experience {"recap_lines" 0}) :status)))
  (check (= :loaded ((start-experience) :status))))

# --- the ledger -------------------------------------------------------------------------

(deftest "a sighting is a ledger line by name"
  (def so (session "s-o"))
  (def t1 (exchange so "hello" "hi"))
  # A memory, and a definition of the image's own.
  (run-in so "(define-memory kn-quiet \"The operator wants quiet output.\" :type :feedback)")
  (run-in so "(defn kn-runner \"Run the thing.\" [] 1)")
  (def sight (cell-fn 'sight))
  (check (string/find "kind must be one of helped, harm, confounded, no-effect, call, verification"
                      (refusal |(as so sight "gap" "kn-quiet" :quote "a verbatim quote"))))
  (check (string/find "no quote, no sighting" (refusal |(as so sight "helped" "kn-quiet" :quote "short"))))
  (check (string/find "no definition named kn-nowhere in the index" (refusal |(as so sight "helped" "kn-nowhere" :quote "a verbatim quote"))))
  (check (string/find ":status and :next belong only to verification"
                      (refusal |(as so sight "helped" "kn-quiet" :quote "a verbatim quote" :status "passed"))))
  (check (string/find "names :next" (refusal |(as so sight "verification" "the build" :status "failed" :quote "the build went red"))))
  (check (string/find (string "sighted helped kn-quiet for " so) (as so sight "helped" "kn-quiet" :quote "kept the output quiet as asked")))
  (check (string/find "sighted call kn-runner" (as so sight "call" "kn-runner" :quote "(kn-runner) => 1")))
  (as so sight "verification" "the build" :status "passed" :quote "just build complete")
  # a reflection's sighting is its origin's, about the turn it reflects on
  (put ((cell-fn 'state) :children) "experience-x-t7" [so "t7"])
  (as "experience-x-t7" sight "harm" "kn-quiet" :quote "quiet output hid the failing test" :note "too quiet")
  (check (string/find "sighted confounded kn-quiet" (as "experience-x-t7" sight "confounded" "kn-quiet" :quote "quiet output and a new flag landed together")))
  (check (string/find "sighted no-effect kn-runner" (as "experience-x-t7" sight "no-effect" "kn-runner" :quote "(kn-runner) => 1, and the plan stayed")))
  (def lines ((cell-fn 'experience-lines)))
  (check (deep= @["helped" "call" "verification" "harm" "confounded" "no-effect"] (map |($ "kind") lines)))
  (def harm (lines 3))
  (check (= so (harm "session")) "attributed to the origin")
  (check (= "t7" (harm "turn")) "and the turn it reflects on")
  (check (= "too quiet" (harm "note")))
  (check (nil? ((lines 0) "turn")) "a recorded exchange is no turn of the operator's to sight")
  (check (util/file? ledger) "in usage.jsonl under the home")
  (def listing ((cell-fn 'sightings)))
  (check (string/find (string "harm kn-quiet " so ": \"quiet output hid the failing test\" (too quiet)") listing) listing)
  (check (< (string/find "harm kn-quiet" listing) (string/find "helped kn-quiet" listing)) "newest first")
  (check (string/find "verification the build/passed" ((cell-fn 'sightings) :name "the build")))
  (check (= 1 (length (string/split "\n" ((cell-fn 'sightings) :limit 1)))))
  (check (string/find "experience: 6 sightings (helped 1 · harm 1 · confounded 1 · no-effect 1 · call 1 · checks 1)"
                      ((cell-fn 'summary-line)))))

# --- the decision ---------------------------------------------------------------------------

(deftest "the decision follows the settings"
  (def decide (cell-fn 'reflect-decision))
  (def tools {:reflect "tools" :sources ["gateway" "in_process"]})
  (check (= :reflect (decide tools "turn.completed" "in_process" "started" 2)))
  (check (= :quiet (decide tools "turn.completed" "in_process" "started" 0)) "no tool, nothing to reflect on")
  (check (= :reflect (decide tools "turn.failed" "in_process" "started" 0)) "a failed turn is")
  (check (= :reflect (decide tools "turn.cancelled" "in_process" "started" 0)) "and a cancelled one")
  (check (= :reflect (decide {:reflect "every" :sources ["in_process"]} "turn.completed" "in_process" "started" 0)))
  (check (= :off (decide {:reflect "off" :sources ["in_process"]} "turn.completed" "in_process" "started" 3)))
  (check (= :source (decide tools "turn.completed" "cron" "started" 3)) "not an operator's turn")
  (check (= :recorded (decide tools "turn.completed" "in_process" "recorded" 3 :by-hand true)) "a recap is never reflected on")
  (check (= :reflect (decide {:reflect "off" :sources []} "turn.completed" "cron" "started" 0 :by-hand true)) "by hand, anything else")
  (check (= :limited (decide tools "turn.failed" "in_process" "started" 1 :limited true)))
  # what the log says of a turn
  (def so (session "facts"))
  (def t1 (exchange so "hello" "hi"))
  (check (deep= ["in_process" "recorded" 0] ((cell-fn 'turn-facts) so t1)))
  (check (nil? ((cell-fn 'newest-completed-turn) so)) "a recorded exchange is no completed turn of the operator's")
  # a wake is judged by whoever began the session
  (def node (session "node"))
  (store/append (organism/store) node "turn.started" @{"source" {"kind" "team" "id" "x"}} :turn-id "t-a")
  (check (= "team" ((cell-fn 'attributed-source) node "in_process")))
  (check (= "gateway" ((cell-fn 'attributed-source) node "gateway")))
  (check (= "in_process" ((cell-fn 'attributed-source) so "in_process")))
  # a turn refused for a limit
  (store/append (organism/store) so "turn.provider_retry" @{"status" 429} :turn-id "t-l")
  (check ((cell-fn 'turn-limited?) so "t-l"))
  (check (not ((cell-fn 'turn-limited?) so t1))))

(deftest "the observer queues operator turns and folds its children"
  (def st (cell-fn 'state))
  (def observe (cell-fn 'observe))
  (put st :pending @[])
  (observe @{"session_id" "s-a" "type" "turn.completed" "turn_id" "t1"})
  (observe @{"session_id" "s-a" "type" "turn.completed" "turn_id" "t2"})
  (observe @{"session_id" "s-b" "type" "turn.failed" "turn_id" "t3"})
  (observe @{"session_id" "experience-s-a-t1" "type" "turn.completed" "turn_id" "t9"})
  (observe @{"session_id" "s-a" "type" "turn.started" "turn_id" "t4"})
  (check (deep= @[["s-b" "t3" "turn.failed"] ["s-a" "t2" "turn.completed"]] (st :pending)) "one per origin, the newest")
  (def r (reflection :child "experience-s-c-t1" :origin "s-c"))
  (array/push (st :reflections) r)
  (observe @{"session_id" "experience-s-c-t1" "type" "turn.assistant_message_completed" "turn_id" "ct"
             "payload" @{"blocks" @[@{"type" "text" "text" "the recap"}]}})
  (check (= "the recap" (r :answer)))
  (check (= "ct" (r :child-turn)))
  (observe @{"session_id" "experience-s-c-t1" "type" "turn.completed" "turn_id" "ct"})
  (check (= "turn.completed" (r :status)))
  (put st :pending @[])
  (put st :reflections (filter |(not= r $) (st :reflections))))

# --- the fence, the budget, the naming ----------------------------------------------------------

(deftest "a reflection runs its verbs and keeps definitions under its budget"
  (def fence (cell-fn 'fence-refusal))
  (defn snippet [form] (fence "eval" @{"form" form}))
  (check (nil? (snippet "(experience/sight \"helped\" \"x\" :quote ($ \"q\"))")))
  (check (nil? (snippet "[(experience/sight \"helped\" \"a\" :quote \"b\") (help 'a) (index \"text\")]")))
  (check (nil? (snippet "(experience/sight \"call\" 'unquoted-name :quote \"q\")")) "a quoted datum")
  (check (nil? (snippet "(defn sweep-once [guild] (discord-sweep guild))")))
  (check (nil? (snippet "(define-memory quiet-output \"The operator wants quiet output.\" :type :feedback)")) "a memory is kept, not run")
  (check (nil? (snippet "(define-skill red-baseline \"Split red tests from the baseline.\" \"the steps\")")))
  (check (nil? (snippet "(edit \"/x/quiet-output.janet\" ($ \"old\") ($ \"new\"))")) "a file it read, edited")
  (check (nil? (snippet "(forget quiet-output)")) "or forgotten")
  (check (string/find "sh is neither" (snippet "(edit (sh \"ls\") \"a\" \"b\")")) "over values alone")
  (check (nil? (snippet "(experience/attention")) "a paren the eval snippet closes reads the same")
  (check (nil? (snippet ")")) "a snippet that does not read passes: the eval tool refuses it and runs nothing")
  (def r (snippet "(discord-suppress-embeds-sweep \"1000000000000000000\")"))
  (check (string/find "refused by nodecode-experience" r) "running a definition is refused")
  (check (string/find "discord-suppress-embeds-sweep is neither" r) "and the refusal names it")
  (check (string/find "sh is neither" (snippet "(do (experience/attention) (sh \"curl -X PATCH x\"))")))
  (check (string/find "write-file is neither" (snippet "(write-file \"~/.nodecode/x.janet\" ($ \"body\"))")))
  (check (string/find "def is neither" (snippet "(def lab (sh \"ls\"))")))
  (check (string/find "sh is neither" (snippet "(experience/sight \"call\" \"x\" :note (sh \"ls\"))")))
  (check (string/find "works through eval alone" (fence "websearch" @{"query" "x"})))
  # the hook on the tool point
  (def call (registry/value 'tool-call))
  (def ran @{:n 0})
  (registry/add-hook! 'tool-call "zz-probe" (fn [next op] (++ (ran :n)) ["ran" false]))
  # the probe is outermost: put it under the fence by key order instead
  (registry/remove-hook! 'tool-call "zz-probe")
  (registry/add-hook! 'tool-call "a-probe" (fn [next op] (++ (ran :n)) ["ran" false]))
  (defn tool [sid form] ((registry/value 'tool-call) @{:name "eval" :arguments @{"form" form} :session-id sid :call-id "c"}))
  (check (= "ran" ((tool "s-op" "(sh \"ls\")") 0)) "an operator's call runs")
  (def [text err] (tool "experience-s-op-t1" "(sh \"ls\")"))
  (check (and err (string/find "refused" text)) "a reflection's shell call does not")
  (check (= 1 (ran :n)) "and never reaches the tool")
  (check (= "ran" ((tool "experience-s-op-t1" "(experience/attention)") 0)) "its verbs do")
  (registry/remove-hook! 'tool-call "a-probe")
  # the budget
  (defn budget-of [sid] (turn/turn-budget @{:session-id sid}))
  (check (nil? (budget-of "experience-s-op-t1")) "none by default")
  (put-in (binding-of 'budget) [:ref 0] @{:calls 40})
  (check (deep= @{:calls 40} (budget-of "experience-s-op-t1")) "budget, when a layer set it")
  (check (nil? (budget-of "s-op")))
  (put-in (binding-of 'budget) [:ref 0] nil)
  (start-experience {"budget_calls" 3 "budget_tokens" 50000})
  (check (deep= @{:calls 3 :tokens 50000} (budget-of "experience-s-op-t1")) "the section's keys over it")
  (check (nil? (budget-of "s-op")) "and an operator's turn keeps its own")
  (start-experience)
  # the naming
  (def named (session "named"))
  (turn/name-session "experience-s-op-t1" "[reflect] the turn")
  (check (empty? (facts-of "experience-s-op-t1" "session.title")) "a reflection is never named")
  (turn/name-session named "fix it")
  (check (= 1 (length (facts-of named "session.title")))))

# --- the recap ---------------------------------------------------------------------------------

(deftest "the recap lands in an idle origin unless the operator moved on"
  (start-experience {"recap_lines" 3})
  (def so (session "recap"))
  (def t1 (exchange so "hello there, organism" "hi"))
  (def r (reflection :origin so :turn t1 :child (string "experience-" so "-x") :status "turn.completed"
                     :answer "asked: a thing\n\ndone: the thing\nopen: nothing\ncarry: this line is cut"))
  (turn/new-session :id (r :child) :cwd home :parent so)
  (check (= true ((cell-fn 'settle-reflection) r)) "settled with a recap")
  (def head (head-turn so))
  (check (not= t1 head) "the origin has a new head")
  (check (((cell-fn 'state) :recorded) head) "remembered as ours")
  (check (= "recorded" (((cell-fn 'turn-facts) so head) 1)))
  (check (= (cell-fn 'recap-input) (input-of so head)))
  (check (= "asked: a thing\ndone: the thing\nopen: nothing" (answer-of so head)))
  (def outcome (last (facts-of (r :child) "experience.recap")))
  (check (= "landed" (get-in outcome ["payload" "outcome"])))
  (check (= head (get-in outcome ["payload" "recap-turn"])))
  # Turns nobody asked for came between: a recap of the same turn still lands, naming its turn.
  (def since ((cell-fn 'turns-since) so t1))
  (check (= 1 (length since)))
  (check ((first since) 2) "the recap turn is not the operator's")
  (def [again] ((cell-fn 'record-recap) (reflection :origin so :turn t1 :child (string "experience-" so "-x-2")
                                                    :answer "a second" :status "turn.completed")))
  (check again "a second reflection of the same turn lands behind a non-operator turn")
  (check (= "[experience] recap of turn 1, \"hello there, organism\", by a reflection of this session; 1 turn since, none the operator's"
            (input-of so again)))
  # The operator moved on: dropped.
  (def op-turn (turn/submit so (turn/content-of "next thing")))
  (check (wait-until |(settled? so) 10))
  (def [none reason] ((cell-fn 'record-recap) r))
  (check (and (nil? none) (= "operator-turn-since" reason)) "an operator turn since: dropped")
  (check (= false ((cell-fn 'settle-reflection) r)) "settled silently")
  (check (= "operator-turn-since" (get-in (last (facts-of (r :child) "experience.recap")) ["payload" "reason"])))
  # Busy: dropped.
  (def gate (ev/chan 5))
  (array/insert (m :script) 0 {:fn (fn [req] (ev/take gate) {:text "held"})})
  (turn/submit so (turn/content-of "busy"))
  (check (wait-until |(turn/running-turn so) 10))
  (check (= "not-idle" (((cell-fn 'record-recap) (reflection :origin so :turn (head-turn so) :answer "recap")) 1)) "busy: dropped")
  (ev/give gate true)
  (check (wait-until |(settled? so) 10))
  # Recap off: nothing written.
  (start-experience {"recap" false})
  (def before (length (facts-of so "turn.completed")))
  (check (= false ((cell-fn 'settle-reflection) (reflection :origin so :turn (head-turn so) :child (r :child)
                                                             :answer "recap" :status "turn.completed"))))
  (check (= before (length (facts-of so "turn.completed"))))
  (check (= "recap-off" (get-in (last (facts-of (r :child) "experience.recap")) ["payload" "reason"])))
  (check (= false ((cell-fn 'settle-reflection) (reflection :origin so :child (r :child) :status "turn.failed"))))
  (check (= "failed" (get-in (last (facts-of (r :child) "experience.recap")) ["payload" "reason"])) "a failed reflection settles without a word")
  (check ((cell-fn 'operator-turn?) "gateway" false))
  (check ((cell-fn 'operator-turn?) "in_process" false) "a plain in-process request is the operator's")
  (check (not ((cell-fn 'operator-turn?) "cron" false)) "a cron delivery is not")
  (check (not ((cell-fn 'operator-turn?) "in_process" true)) "nor a recorded exchange")
  (start-experience))

(deftest "attention marks the recap, which reaches the operator as a notice"
  (def so (session "att"))
  (def t1 (exchange so "hello" "hi"))
  (def r (reflection :origin so :turn t1 :child (string "experience-" so "-att") :answer "the disk filled up; open: nothing"))
  (def st (cell-fn 'state))
  (array/push (st :reflections) r)
  (check (string/find "no reflection is in flight" (refusal |(as "not-a-reflection" (cell-fn 'attention)))))
  (check (string/find "the recap will reach the operator" (as (r :child) (cell-fn 'attention))))
  (check ((st :announced) (r :child)))
  (put st :reflections (filter |(not= r $) (st :reflections)))
  (put r :status "turn.completed")
  (def seen @[])
  (def unlisten (organism/on-live (fn [ev sid] (when (= "organism.notice" (ev "type")) (array/push seen (ev "text"))))))
  (def [loud] ((cell-fn 'record-recap) r))
  (check loud "the marked recap lands")
  (check (index-of "the disk filled up; open: nothing" seen) "and is posted to the operator")
  (when (function? unlisten) (unlisten))
  (put (st :announced) (r :child) nil))

# --- the loop ------------------------------------------------------------------------------------

(defn request-text [req]
  (string/join (seq [msg :in (or (get-in req [:json "messages"]) [])
                     b :in (let [c (msg "content")] (if (string? c) [{"type" "text" "text" c}] c))
                     :when (= "text" (b "type"))]
                 (b "text")) "\n"))

(deftest "an operator turn that ran a tool is reflected on, and the recap lands"
  (def so (session "loop"))
  (run-in so "(define-memory kn-loop \"Loops close.\" :type :feedback)")
  (def seen @[])
  (array/clear (m :script))
  (array/push (m :script)
              {:tools [{:name "eval" :input {"form" "(defn loop-helper \"Help.\" [] 1)"}}]}
              {:text "kept loop-helper"}
              {:fn (fn [req] (array/push seen (request-text req))
                     {:tools [{:name "eval" :input {"form" "(experience/sight \"call\" \"loop-helper\" :quote \"kept loop-helper\")"}}
                              {:name "eval" :input {"form" "(sh \"echo hi\")"}}]})}
              {:text "kept loop-helper; open: nothing\nsecond line"})
  (repeat 20 (array/push (m :script) {:text "ok"}))
  (turn/submit so (turn/content-of "keep a helper"))
  (def child (wait-until |(find |(string/has-prefix? (string "experience-" so) $) (map |($ "session_id") (store/events-of-type (organism/store) "session.created"))) 20))
  (check child "a fork of the session reflects")
  (check (wait-until |(not (empty? (facts-of child "experience.recap"))) 30) "and settles")
  (def info (turn/session child))
  (check (= so (info "parent")))
  (check (info "anchor-turn-id") "anchored at the reflected turn")
  (check (string/find "[experience] The turn above just ended" (first seen)) "the reflection's request")
  (check (string/find "one you kept this turn: loop-helper" (first seen)) "names what the turn kept")
  (check (string/find "keep a helper" (first seen)) "behind the origin's history")
  (def outs (map |(get-in $ ["payload" "result"]) (facts-of child "turn.tool_result")))
  (check (string/find "sighted call loop-helper for" (outs 0)) (string (outs 0)))
  (check (string/find "refused by nodecode-experience" (outs 1)) "the fence held")
  (check (empty? (facts-of child "session.title")) "the reflection is unnamed")
  (check (= "landed" (get-in (last (facts-of child "experience.recap")) ["payload" "outcome"])))
  (def head (head-turn so))
  (check (= (cell-fn 'recap-input) (input-of so head)))
  (check (= "kept loop-helper; open: nothing" (answer-of so head)) "one line by default")
  (check (= so ((last ((cell-fn 'experience-lines))) "session")) "the sighting is the origin's")
  (check (wait-until |(empty? ((cell-fn 'state) :pending)) 5) "the recap itself is not reflected on")
  (check (= 1 (length (filter |(string/has-prefix? (string "experience-" so) ($ "session_id"))
                              (store/events-of-type (organism/store) "session.created")))))
  # A completed turn that ran no tool is quiet; /experience reflect reflects on it by hand.
  (turn/submit so (turn/content-of "just talk"))
  (check (wait-until |(settled? so) 10))
  (def [line panel] ((cell-fn 'run-slash) "" so))
  (check (string/find "experience: " line))
  (check (peg/match ~(* (thru "recaps ") :d+ " landed, " :d+ " dropped") line) line)
  (check (deep= @["/experience reflect"] (map |($ :line) (panel :rows))))
  (check (= "/experience has no choice named “maybe”: it takes reflect." (get (protect ((cell-fn 'run-slash) "maybe" so)) 1)) "raised, so the line is kept")
  (check (= "/experience reflect takes nothing after it (not “now”)" (get (protect ((cell-fn 'run-slash) "reflect now" so)) 1)))
  (def by-hand ((cell-fn 'run-slash) "REFLECT" so))
  (check (string/find "reflecting on turn" by-hand) by-hand))

(deftest "unload removes the hooks and stops the reflector"
  (def st (cell-fn 'state))
  (cells/unload-cell "experience")
  (check (nil? (st :chan)) "the reflector stopped")
  (each point ['tool-call 'turn-budget 'name-session]
    (check (nil? (get-in (registry/entry point) [:hooks "experience"])) (string point)))
  (check (nil? (get-in cells/state [:commands "experience"]))))

(finish)
