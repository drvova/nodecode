# test-execs.janet -- an eval's life past its call (execs.janet): the
# live frames a watcher sends (chunks spliced by offset, a running
# preview, how a backgrounded one ended), the snapshot a subscriber regains
# the band from, the backgrounding handoff and the durable exit fact on its
# turn (kept out of the model's context, closing the call's detached
# workspace window), and the gateway's interrupt_exec with its refusals.
# Ported from upstream's test/gateway/background-test.lisp where it applies.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/boot)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/exec)
(import /nodecode/execs)
(import /nodecode/context)
(import /nodecode/config)
(import /nodecode/gateway)
(import /nodecode/client)
(import /test/mock)

(def home (scratch-home "execs"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(config/invalidate)
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)
(def port (gateway/start))

(defn events-of [sid type]
  (filter |(= type ($ "type")) (store/session-events (organism/store) sid)))

(defn finished [ev] (wait-until |(not= :running (ev :status)) 10) ev)

# The gateway's watcher also collects frames, five times a second, and may
# take one before a test does: a test reads both, what the watcher published
# and what is still owed.
(def watched @[])
(organism/on-live (fn [payload _] (when (= "session_background_process_updated" (payload "type")) (array/push watched payload))))
(defn frames-of [ev]
  (def owed (execs/collect-updates))
  (def all [;watched ;owed])
  (array/clear watched)
  (filter |(= (ev :id) (get-in $ ["process" "shell_session_id"])) all))

(deftest "a frame carries the chunk since the last, a preview while running, and how it ended"
  (def ev (exec/start "(print \"one\") (ev/sleep 0.3) (print \"two\") :done" :session-id "s-frames"))
  (wait-until |(pos? (length (ev :output))))
  # The watcher may already have sent the eval's silent first frame: only
  # frames that carry output count here.
  (def first-frames (filter |(not (empty? (get-in $ ["process" "output_b64"]))) (frames-of ev)))
  (check (= 1 (length first-frames)) "one frame for the new output")
  (def p (get-in first-frames [0 "process"]))
  (check (= "session_background_process_updated" (get-in first-frames [0 "type"])))
  (check (= "s-frames" (get-in first-frames [0 "session_id"])))
  (check (= "running" (p "status")))
  (check (= 0 (p "offset")) "the first chunk starts at 0")
  (check (= "one\n" (string (util/base64-decode (p "output_b64")))))
  (check (p "preview_b64") "a running eval carries its preview")
  (check (nil? (p "exit_code")) "no exit code while it runs")
  (finished ev)
  (def last-frames (frames-of ev))
  (def q (get-in last-frames [0 "process"]))
  (check (= "exited" (q "status")))
  (check (= 4 (q "offset")) "the next chunk splices behind the first")
  (check (= "two\n" (string (util/base64-decode (q "output_b64")))))
  (check (= 0 (q "exit_code")))
  (check (empty? (frames-of ev))
         "an ended eval says so once"))

(deftest "a running eval that has printed nothing yet is framed once, at once"
  (def ev (exec/start "(ev/sleep 0.3) :quiet" :session-id "s-quiet"))
  (defn mine [] (frames-of ev))
  (def first-frames (mine))
  (check (= 1 (length first-frames)) "framed before any output")
  (check (= "running" (get-in first-frames [0 "process" "status"])))
  (check (empty? (mine)) "and not again while still silent")
  (finished ev)
  (check (= "exited" (get-in (mine) [0 "process" "status"])) "its end still said"))

(deftest "an eval names the call it runs for while it still runs"
  (def done (ev/chan 1))
  (ev/spawn (ev/give done (exec/run {"form" "(ev/sleep 0.4) :ok" "yield_time_ms" 5000} :session-id "s-call" :tool-call-id "call-42")))
  (def running (wait-until |(find |(and (= "call-42" ($ :tool-call-id)) (= :running ($ :status))) (values (exec/state :evals))) 2))
  (check running "named before it ends, so its frames carry it")
  (ev/take done))

(deftest "exit codes, the error report, the stop document and the tail"
  (def bad (finished (exec/start "(print \"before\") (error \"boom\")" :session-id "s-x")))
  (check (= 1 (execs/exit-code bad)))
  (check (string/has-prefix? "in form 2 of 2" (execs/error-report bad)) (execs/error-report bad))
  (check (string/has-suffix? ": boom" (execs/error-report bad)))
  (def long (exec/start "(print \"start\") (ev/sleep 5)" :session-id "s-x"))
  (wait-until |(pos? (length (long :output))))
  (check (exec/interrupt (long :id) :by :operator))
  (finished long)
  (check (= 130 (execs/exit-code long)))
  (def stop (execs/stop-document long))
  (check (= "operator" (stop "by")))
  (check (number? (stop "after_ms")))
  (check (nil? (stop "reason")) "an operator's stop gives no reason")
  (check (= "start" (stop "tail")))
  (def chatty (finished (exec/start "(for i 0 400 (print \"line \" i))" :session-id "s-x")))
  (def [tail cut] (execs/exit-tail chatty))
  (check cut "more was written than the tail keeps")
  (check (string/has-prefix? "line " tail) "the tail starts at a line's start")
  (check (string/has-suffix? "line 399" tail))
  (check (<= (length tail) execs/tail-bytes)))

(deftest "a backgrounded eval: the handoff says running, the exit fact says how it ended"
  (array/push (m :script) {:tools [{:name "eval" :id "call-bg"
                                    :input {"form" "(print \"working\") (ev/sleep 0.4) (print \"bye\") :done"
                                            "yield_time_ms" 50}}]})
  (array/push (m :script) {:text "it runs on"})
  (array/push (m :script) {:text "noted the exit"})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "go")))
  (check (= "turn.completed" ((turn/await-turn sid (r :turn_id) 10) "type")))
  (def handoff (first (events-of sid "turn.tool_result")))
  (def shell (get-in handoff ["payload" "metadata" "background_shell"]))
  (check (= "running" (shell "status")) "the handoff says it runs on")
  (check (int? (shell "shell_session_id")))
  (check (string/find "(ev/sleep 0.4)" (shell "command")))
  (wait-until |(= 2 (length (events-of sid "turn.tool_result"))) 10)
  (def exit-fact (get-in (events-of sid "turn.tool_result") [1]))
  (def p (exit-fact "payload"))
  (check (= (r :turn_id) (exit-fact "turn_id")) "the exit fact lands on its turn")
  (check (= "call-bg" (p "call-id")))
  (check (= "eval" (p "tool-name")))
  (check (= "" (p "result")))
  (def ended (get-in p ["metadata" "background_shell"]))
  (check (= "exited" (ended "status")))
  (check (= 0 (ended "exit_code")))
  (check (= (shell "shell_session_id") (ended "shell_session_id")))
  (check (string/find "bye" (ended "tail")) (ended "tail"))
  (check (execs/exit-fact? p))
  # The model's context holds the call's one answer, never the exit fact.
  (def answers (seq [msg :in (context/messages (organism/store) sid)
                     b :in (if (indexed? (msg "content")) (msg "content") [])
                     :when (= "tool_result" (b "type")) :when (= "call-bg" (b "id"))] b))
  (check (= 1 (length answers)) "one tool result for the call in the context")
  # The wake still tells the model.
  (wait-until |(<= 2 (length (events-of sid "turn.completed"))) 10)
  (check (string/find "exited" (string/format "%j" (events-of sid "turn.input_committed"))) "the wake says it exited"))

(deftest "a background exit its turn already read to the end wakes no second turn"
  (array/push (m :script) {:tools [{:name "eval" :id "call-quiet"
                                    :input {"form" "(print \"done\") (ev/sleep 1) :ok" "yield_time_ms" 50}}]})
  (array/push (m :script) {:tools [{:name "eval" :id "call-look"
                                    :input {"form" "(ev/sleep 0.1) (eval-status ((find |(and ($ :backgrounded) (= :running ($ :status))) (list-evals)) :id))"}}]})
  (array/push (m :script) {:text "it printed done"})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "go")))
  (check (= "turn.completed" ((turn/await-turn sid (r :turn_id) 10) "type")))
  (wait-until |(= 3 (length (events-of sid "turn.tool_result"))) 10)
  (check (= 3 (length (events-of sid "turn.tool_result"))) "the exit fact is kept")
  (ev/sleep 0.5)
  (check (= 1 (length (events-of sid "turn.completed"))) "no wake turn retells what was read")
  (check (not (string/find "exited" (string/format "%j" (events-of sid "turn.input_committed")))) "no wake input"))

(deftest "the exit closes a detached call's workspace window"
  (def dir (util/path-join home "work"))
  (util/mkdirp dir)
  (spit (util/path-join dir "a.txt") "a\n")
  (array/push (m :script) {:tools [{:name "eval" :id "call-write"
                                    :input {"form" "(ev/sleep 0.3) (write-file \"late.txt\" \"written late\\n\") :ok"
                                            "yield_time_ms" 30}}]})
  (array/push (m :script) {:text "running"})
  (array/push (m :script) {:text "seen"})
  (def sid (turn/new-session :cwd dir))
  (def r (turn/submit sid (turn/content-of "write later")))
  (turn/await-turn sid (r :turn_id) 10)
  (wait-until |(= 2 (length (events-of sid "turn.tool_result"))) 10)
  (def p ((get-in (events-of sid "turn.tool_result") [1]) "payload"))
  (def diff (get-in p ["metadata" "workspace_diff"]))
  (check diff "the exit fact carries the late writes' diff")
  (check (string/find "late.txt" (string/format "%j" diff)))
  (def captures (filter |(= "call-write" (get-in $ ["payload" "tool-call-id"])) (events-of sid "session.workspace_captured")))
  (check (<= 2 (length captures)) "the completion tree is recorded as the call's capture")
  (wait-until |(<= 2 (length (events-of sid "turn.completed"))) 10))

(deftest "an /export while a call runs on in the background is left out of what its exit says it wrote"
  (def dir (util/path-join home "exported"))
  (util/mkdirp dir)
  (array/push (m :script) {:tools [{:name "eval" :id "call-on"
                                    :input {"form" "(ev/sleep 2) (write-file \"late.txt\" \"late\n\") :ok" "yield_time_ms" 30}}]})
  (array/push (m :script) {:text "running"})
  (array/push (m :script) {:text "seen"})
  (def sid (turn/new-session :cwd dir))
  (def r (turn/submit sid (turn/content-of "write later")))
  (turn/await-turn sid (r :turn_id) 10)
  (def [status _ body] (client/http-raw port "GET" (string "/api/gateway/sessions/" sid "/export?format=markdown")))
  (check (= 200 status))
  (spit (util/path-join dir "t1.md") body)
  (check (= 1 (length (events-of sid "turn.tool_result"))) "the call is still running")
  (wait-until |(= 2 (length (events-of sid "turn.tool_result"))) 10)
  (def files (get-in (events-of sid "turn.tool_result") [1 "payload" "metadata" "workspace_diff" "files"]))
  (check (deep= @["late.txt"] (map |($ "path") (or files []))) (string/format "%j" files))
  (wait-until |(<= 2 (length (events-of sid "turn.completed"))) 10))

(defn attach [sid]
  (def conn (client/connect port))
  (def frames @[])
  (ev/go (fn [] (forever (def f (try ((conn :recv)) ([_] nil))) (unless f (break)) (array/push frames f))))
  ((conn :send) {"type" "client_command"
                 "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (put conn :frames frames)
  conn)

(defn process-frames [conn id]
  (seq [f :in (conn :frames)
        :when (= "session_background_process_updated" (get-in f ["payload" "type"]))
        :when (= id (get-in f ["payload" "process" "shell_session_id"]))]
    (get-in f ["payload" "process"])))

(deftest "a subscriber gets a running eval's snapshot, then the live frames, and may interrupt it"
  (def sid (turn/new-session :cwd home))
  (def ev (exec/start "(print \"early\") (ev/sleep 30)" :session-id sid))
  (wait-until |(pos? (length (ev :output))))
  (execs/watch-once)
  (def conn (attach sid))
  (wait-until |(not (empty? (process-frames conn (ev :id)))) 5)
  (def snap (first (process-frames conn (ev :id))))
  (check (= 0 (snap "offset")) "the snapshot carries the whole retained output")
  (check (= "early\n" (string (util/base64-decode (snap "output_b64")))))
  (def commands (client/connect port))
  (defn cmd [c] (client/command commands c))
  (check (= "unknown_exec" ((cmd {"type" "interrupt_exec" "session_id" sid "exec_id" 99999}) "code")))
  (check (= "exec_session_mismatch" ((cmd {"type" "interrupt_exec" "session_id" "s-other" "exec_id" (ev :id)}) "code")))
  (def ok (cmd {"type" "interrupt_exec" "session_id" sid "exec_id" (ev :id)}))
  (check (= "accepted" (ok "status")) (ok "message"))
  (finished ev)
  (check (= :operator (get-in ev [:stopped :by])))
  (check (= "exec_exited" ((cmd {"type" "interrupt_exec" "session_id" sid "exec_id" (ev :id)}) "code")))
  (wait-until |(find |(= "exited" ($ "status")) (process-frames conn (ev :id))) 5)
  (def end (find |(= "exited" ($ "status")) (process-frames conn (ev :id))))
  (check (= 130 (end "exit_code")) "the watcher's frame says it was stopped"))

(finish)
