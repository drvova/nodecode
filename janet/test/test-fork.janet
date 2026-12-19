# test-fork.janet -- the fork verb: forks of the running turn answer back
# to the eval that made them, a fork past its seconds answers where it
# stands, :from takes a fork back to an earlier turn, the refusals, the
# fence around a fork's definitions, the progress frames, and a way back
# through the generations with the fresh processes stubbed.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/fork)
(import /nodecode/evolve)
(import /nodecode/registry)
(import /nodecode/generations)
(import /test/mock)

(def home (scratch-home "fork"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn text-of-message [msg]
  (def c (msg "content"))
  (if (string? c) c
    (string/join (seq [b :in c]
                   (or (b "text") (if (= "tool_result" (b "type")) (string "TOOL_RESULT " (json/encode (b "content"))) "")))
                 "\n")))

(defn last-text [req] (text-of-message (last (get-in req [:json "messages"]))))

(defn reply-with [f]
  (array/clear (m :script))
  (repeat 300 (array/push (m :script) {:fn f})))

(var parent-form nil)
(var tool-result nil)

(defn responder
  "The parent calls eval with PARENT-FORM, then says done; a fork answers
  by its task's word; HANG hangs."
  [req]
  (def t (last-text req))
  (def all-text (json/encode (get-in req [:json "messages"])))
  (def task (when-let [i (string/find "You are a fork of this session" all-text)]
              (string/slice all-text i)))
  (cond
    (and (nil? task) (string/find "TOOL_RESULT" t)) (do (set tool-result t) {:text "parent done"})
    (nil? task) {:tools [{:name "eval" :input {"form" parent-form}}]}
    (let [t task]
     (cond
    (string/find "TASK-HANG" t) {:text "thinking" :hang 20}
    (string/find "TASK-DEFINE" t)
    (if (string/find "fork-made-fn" t)
      {:text "defined it"}
      {:tools [{:name "eval" :input {"form" "(defn fork-made-fn [] 7)"}}]})
    (string/find "TASK-STANDING" t)
    (if (string/find "select-model [] 1" t)
      {:text "refused"}
      {:tools [{:name "eval" :input {"form" "(defn select-model [] 1)"}}]})
    (string/find "TASK-RACE" t)
    (if (string/find "fork-1/race-sq [x]" t)
      {:text "mine skips the loop"}
      {:tools [{:name "eval" :input {"form" "(defn fork-1/race-sq [x] (* x x))"}}]})
    (string/find "TASK-A" t) {:text "answer A"}
    (string/find "TASK-BACK" t)
    {:text (if (string/find "SECOND-PROMPT" all-text) "saw too much" "saw only the first")}
    (string/find "TASK-B" t) {:text "answer B"}
    {:text "no task matched"}))))

(defn run-parent [sid words form &opt seconds]
  (set parent-form form)
  (set tool-result nil)
  (reply-with responder)
  (def r (turn/submit sid (turn/content-of words)))
  (def end (turn/await-turn sid (r :turn_id) (or seconds 40)))
  [(r :turn_id) end])

(def frames @[])
(organism/on-live (fn [p sid] (when (= "session_fork_progress" (p "type")) (array/push frames p))))

(deftest "two forks answer back to the eval that made them"
  (def sid (turn/new-session :cwd home))
  (def [tid end] (run-parent sid "go" `(map |[($ :status) ($ :answer)] (fork "TASK-A" "TASK-B" :seconds 60))`))
  (check (= "turn.completed" (end "type")))
  (check (string/find "answer A" (or tool-result "")) "the first fork's answer came back")
  (check (string/find "answer B" (or tool-result "")) "the second fork's answer came back")
  (check (string/find ":completed" (or tool-result "")))
  (def kids (filter |(= sid ((turn/session $) "parent"))
                    (map |($ "session_id") (filter |(= "session.created" ($ "type")) (store/events-of-type (organism/store) "session.created")))))
  (check (= 2 (length kids)) "two fork sessions")
  (check (all |(= "fork" ((turn/session $) "kind")) kids))
  (check (all |(fork/fork-session? $) kids))
  (check (not (empty? frames)) "progress frames were published")
  (def final (last frames))
  (check (final "done") "the last frame says done")
  (check (= 2 (length (final "forks"))))
  (check (deep= @["completed" "completed"] (map |($ "status") (final "forks"))))
  (check (= "answer A" ((first (final "forks")) "answer")))
  (check (empty? (fork/progress-snapshots sid)) "nothing still running"))

(deftest "a fork is named as it is made, through the one title writer, never a character cut in two"
  (def sid (turn/new-session :cwd home))
  (def task (string "TASK-A " (string/repeat "日本語の課題 " 20)))
  (def [tid end] (run-parent sid "go" (string/format "(map |($ :status) (fork %j :seconds 60))" task)))
  (check (= "turn.completed" (end "type")))
  (def kid (find |(= sid ((turn/session $) "parent"))
                 (map |($ "session_id") (store/events-of-type (organism/store) "session.created"))))
  (def title ((store/session (organism/store) kid) "title"))
  (check (string/has-prefix? "fork 1: TASK-A 日本語" title) title)
  (check (util/utf8? title) "whole characters only")
  (check (= title (util/clip-chars title 64)) "at most 64 characters")
  (check (find |(= store/title-kind ($ "type")) (store/session-events (organism/store) kid))
         "written as the store's one title fact"))

(deftest "a fork past its seconds is stopped and answers where it stands"
  (def grace (fork/limits :grace-seconds))
  (put fork/limits :grace-seconds 1)
  (def sid (turn/new-session :cwd home))
  (def [tid end] (run-parent sid "go" `(map |($ :status) (fork "TASK-HANG" :seconds 1))` 60))
  (put fork/limits :grace-seconds grace)
  (check (= "turn.completed" (end "type")))
  (check (string/find ":timeout" (or tool-result "")) (string "timed out: " tool-result)))

(deftest "the refusals"
  (each [form says]
        [[`(fork "TASK-A" :seconds 0)` ":seconds is a whole number"]
         [`(fork "a" "b" "c" "d" "e")` "at most 4"]
         [`(fork "  ")` "blank"]
         [`(fork "TASK-A" :bogus 1)` "fork takes the tasks"]
         [`(fork "TASK-A" :from 3)` "judged by a check"]
         [`(fork "TASK-A" :check true)` ":check judges a way back or a race"]
         [`(fork "TASK-A" :from -5)` "goes back past this session's first turn"]
         [`(fork "TASK-A" :from "t-nope")` "is not a turn of this session"]
         [`(fork "TASK-A" :keep "no-such-fn" :check true)` ":keep names a function"]]
    (run-parent (turn/new-session :cwd home) "go" form)
    (check (string/find says (or tool-result "")) (string form " => " tool-result))))

(deftest "outside a turn, fork refuses"
  (def r (try (with-dyns [:nc/ctx @{:session-id "nobody"}] (fork/fork "x")) ([e] e)))
  (check (string/find "inside a turn" (string r))))

(deftest ":from -1 forks back at the turn before, without what came after"
  (def sid (turn/new-session :cwd home))
  (reply-with (fn [req] {:text "first reply"}))
  (def r1 (turn/submit sid (turn/content-of "FIRST-PROMPT")))
  (turn/await-turn sid (r1 :turn_id) 20)
  (def [tid end] (run-parent sid "SECOND-PROMPT" `(map |($ :answer) (fork "TASK-BACK" :from -1))`))
  (check (= "turn.completed" (end "type")))
  (check (string/find "saw only the first" (or tool-result "")) (string "taken back: " tool-result)))

(deftest "a fork defines only new names, and the parent hears what it made"
  (def sid (turn/new-session :cwd home))
  (def [tid end] (run-parent sid "go" `(map |($ :answer) (fork "TASK-DEFINE" "TASK-STANDING"))`))
  (check (= "turn.completed" (end "type")))
  (check (string/find "defined it" (or tool-result "")))
  (def kids (filter |(= sid ((turn/session $) "parent"))
                    (map |($ "session_id") (filter |(= "session.created" ($ "type")) (store/events-of-type (organism/store) "session.created")))))
  (def said (seq [k :in kids e :in (store/session-events (organism/store) k)
                     :when (= "turn.tool_result" (e "type"))] (json/encode (e "payload"))))
  (check (some |(string/find "already answers in the operator's image" $) said)
         "a standing name is refused to a fork")
  (check (not (util/file? (util/path-join home "layer" "fork-made-fn.janet"))) "nothing a fork defines is kept"))

(deftest "a way back bisects to the step where the check turned"
  (def asked @[])
  # Generations 1..3 pass, 4..9 fail.
  (defn ask [ns] (array/push asked ;ns) (map |@{:score (if (<= $ 3) 1 0)} ns))
  (def r (fork/bisect (range 1 10) ask))
  (check (= :found (r :verdict)) (string/format "%j" r))
  (check (= 3 (r :good)))
  (check (= 4 (r :bad)))
  (check (= 2 (length (r :again))) "the step is asked again, both ends")
  (check (< (length (distinct asked)) 9) "not every generation was asked")
  (check (= :clean ((fork/bisect [1 2 3] (fn [ns] (map (fn [_] @{:score 1}) ns))) :verdict)))
  (check (= :program ((fork/bisect [1 2 3] (fn [ns] (map (fn [_] @{:score 0}) ns))) :verdict)))
  (check (= :unanswered ((fork/bisect [1 2 3] (fn [ns] (map (fn [_] @{:score nil}) ns))) :verdict)))
  (var flip 0)
  (check (= :unsteady ((fork/bisect [1 2] (fn [ns] (++ flip) (if (< flip 2) [@{:score 1} @{:score 0}] [@{:score 0} @{:score 0}])))
                       :verdict))
         "a check that answers differently twice names no step"))

(deftest "a way back needs two sealed generations"
  (def sid (turn/new-session :cwd home))
  (run-parent sid "go" `(fork :from 1 :check true)`)
  (check (string/find "needs two sealed generations" (or tool-result "")) tool-result))

(defn define [text]
  (def ctx @{:session-id "s-define" :receipts @[] :calls @[]})
  (with-dyns [:nc/ctx ctx]
    (each f (evolve/read-cell text)
      (evolve/eval-form (evolve/rewrite (f :form) (f :text) ctx)))))

(defn stub-ask [score-of]
  (put fork/state :ask (fn [jobs directory]
                         (seq [[g text] :in jobs] @{:score (score-of g text) :notes @[] :seconds 0}))))

(deftest "a way back from the verb: the generations, the report, the forks told"
  (def old-ask (fork/state :ask))
  (define "(defn way-back-a [] 1)")
  (def g1 ((generations/seal! "test") "n"))
  (define "(defn way-back-b [] 2)")
  (def g2 ((generations/seal! "test") "n"))
  (check (< g1 g2) "two generations sealed")
  (stub-ask (fn [g text] (if (<= g g1) 1 0)))
  (def sid (turn/new-session :cwd home))
  (run-parent sid "go" (string "(let [r (fork \"TASK-A\" :from " g1 " :check true)] [((r :bisect) :verdict) ((r :bisect) :good) ((r :bisect) :bad) ((r :bisect) :says) (map |($ :answer) (r :forks))])"))
  (put fork/state :ask old-ask)
  (check (string/find ":found" (or tool-result "")) tool-result)
  (check (string/find "it held at generation" (or tool-result "")))
  (check (string/find "answer A" (or tool-result "")) "the fork ran after the way back"))

(deftest "a race: a fork's version passes the check, is timed on live calls, and goes live held"
  (def old-ask (fork/state :ask))
  (def old (table/clone fork/limits))
  (merge-into fork/limits {:race-seconds 5 :race-calls 10 :race-least 4})
  (define "(defn race-sq [x] (var s 0) (for i 0 200000 (+= s 1)) (* x x))")
  (generations/seal! "test")
  (stub-ask (fn [g text] 1))
  (var calling true)
  (ev/go (fn [] (while calling
                  (with-dyns [:nc/ctx @{}] (evolve/eval-form '(race-sq 3)))
                  (ev/sleep 0.01))))
  (def sid (turn/new-session :cwd home))
  (run-parent sid "go" `(let [r (fork "TASK-RACE" :keep "race-sq" :check '(= 9 (race-sq 3)))] [((r :race) :winner) ((r :race) :says)])` 60)
  (set calling false)
  (merge-into fork/limits old)
  (put fork/state :ask old-ask)
  (check (string/find "fork 1" (or tool-result "")) (string "the fork's version won: " tool-result))
  (check (string/find "HELD" (or tool-result "")))
  (check (= 9 (with-dyns [:nc/ctx @{}] (evolve/eval-form '(race-sq 3)))) "the live version answers")
  (check (nil? (registry/entry 'fork-1/race-sq)) "the rival's name is forgotten"))

(deftest "a race refuses a name that is no function"
  (def sid (turn/new-session :cwd home))
  (run-parent sid "go" `(fork "TASK-RACE" :keep "nope-nope" :check true)`)
  (check (string/find ":keep names a function" (or tool-result "")) tool-result))

(finish)
