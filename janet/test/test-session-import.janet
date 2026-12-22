# test-session-import.janet -- a session file brought back: its facts land
# again in order under new log positions, ids and clocks kept, a fork's
# cursor and a capture's anchor moved with the rows; a composed ancestor the
# store holds is composed in place; a session held already, a file that is
# not one and the wrong media type are refused before anything lands.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/tui/format)

(def home (scratch-home "session-import"))

(defn open-store [name]
  (def st (store/open (util/path-join home name)))
  (put organism/state :store st)
  st)

(def a (open-store "a.jsonl"))
(store/append a "noise" "session.created" {"title" "noise"})
(store/append a "s1" "session.created" {"title" "one" "cwd" "/tmp"})
(store/append a "s1" "turn.started" {"text" "hi"} :turn-id "t1")
(store/append a "noise" "turn.started" {"text" "elsewhere"} :turn-id "tn")
(def done (store/append a "s1" "turn.completed" {} :turn-id "t1"))
(store/append a "s1" "workspace.captured" {"checkpoint-id" "c1" "anchor-position" (done "seq")} :turn-id "t1")
(store/append a "s2" "session.created" {"title" "fork" "parent" "s1" "fork_cursor" (done "seq") "anchor-turn-id" "t1"})
(store/append a "s2" "turn.started" {"text" "again"} :turn-id "t2")

(defn post [body &opt media]
  (gateway/dispatch @{:method "POST" :path "/api/gateway/sessions/import" :query @{}
                      :headers @{"content-type" (or media "application/x-ndjson")} :body body} true))

(def file (string (api/export-sessions "s1")))

(deftest "a session file lands in another store, positions moved with the rows"
  (def b (open-store "b.jsonl"))
  (store/append b "other" "session.created" {"title" "first here"})
  (store/append b "other" "turn.started" {"text" "x"} :turn-id "tx")
  (def r (post file))
  (check (= 200 (r :status)) (string/format "%j" (r :body)))
  (check (deep= @["s1" "s2"] ((r :body) "sessions")))
  (check (= 6 ((r :body) "events")))
  (def s1 (store/session-events b "s1"))
  (check (= "t1" ((s1 1) "turn_id")) "turn ids are kept")
  (check (= ((first (store/session-events a "s1")) "event_id") ((first s1) "event_id")) "event ids are kept")
  (check (= ((first (store/session-events a "s1")) "occurred_at") ((first s1) "occurred_at")) "and the clock")
  (def completed (find |(= "turn.completed" ($ "type")) s1))
  (def captured (find |(= "workspace.captured" ($ "type")) s1))
  (check (= (completed "seq") (get-in captured ["payload" "anchor-position"])) "a capture's anchor moved")
  (def created (first (store/session-events b "s2")))
  (check (= (completed "seq") (get-in created ["payload" "fork_cursor"])) "the fork's cursor moved")
  (check (= "s1" ((store/session b "s2") "parent")))
  (def again (post file))
  (check (= 409 (again :status)) "a session held already refuses the file")
  (check (= "session_exists" (get-in again [:body "error" "code"]))))

(deftest "a composed ancestor the store holds is composed in place"
  (def c (open-store "c.jsonl"))
  (put organism/state :store a)
  (def fork-file (string (api/export-sessions "s2")))
  (put organism/state :store c)
  (store/append c "pad" "session.created" {})
  (def r (post (string file)))
  (check (= 200 (r :status)))
  (def before (store/cursor c))
  # A store that holds s1 but not s2: s2's file keeps s1 where it is.
  (def d (open-store "d.jsonl"))
  (def lines (map json/decode (filter |(not (empty? $)) (string/split "\n" file))))
  (def header (merge (first lines) {"sessions" ["s1"]}))
  (def s1-only (filter |(= "s1" (get-in $ ["events" "session_id"])) (slice lines 1)))
  (check (= 200 ((post (string/join (map json/encode [header ;s1-only]) "\n")) :status)))
  (check (store/session d "s1"))
  (check (nil? (store/session d "s2")))
  (store/append d "pad" "session.created" {})
  (def r2 (post fork-file))
  (check (= 200 (r2 :status)) (string/format "%j" (r2 :body)))
  (check (deep= @["s1"] ((r2 :body) "kept")))
  (check (deep= @["s2"] ((r2 :body) "sessions")))
  (check (= 2 ((r2 :body) "events")))
  (check (= (done "seq") (get-in (first (store/session-events d "s2")) ["payload" "fork_cursor"]))
         "a cursor into a kept parent is the position it always had"))

(deftest "what is no session file is refused before anything lands"
  (def e (open-store "e.jsonl"))
  (check (= 415 ((post file "application/json") :status)))
  (check (= 400 ((post "") :status)))
  (check (= "invalid_file" (get-in (post "{\"format\":\"other\",\"version\":1}\n") [:body "error" "code"])))
  (check (= 400 ((post "not json\n") :status)))
  (def headless (string/join (filter |(not (string/find "session.created" $)) (string/split "\n" file)) "\n"))
  (def r (post headless))
  (check (string/find "has no created fact" (get-in r [:body "error" "message"])))
  (check (zero? (store/cursor e)) "nothing landed"))

(deftest "a session's Markdown counts its turns in digits"
  (put organism/state :store a)
  (def md (string (api/session-markdown "s1")))
  (def started (find |(string/has-prefix? "- Started" $) (string/split "\n" md)))
  (check (peg/match ~(* "- Started " (thru " · ") :d+ " turn" (? "s") -1) started) (string/format "%j" started)))

(deftest "a session's Markdown marks a turn an exit woke, and counts it"
  (def f (open-store "f.jsonl"))
  (store/append f "s3" "session.created" {"title" "bg" "cwd" "/tmp"})
  (store/append f "s3" "turn.input_committed" {"message" "run it in the background" "disposition" "started"} :turn-id "u1")
  (store/append f "s3" "turn.started" {} :turn-id "u1")
  (store/append f "s3" "turn.assistant_message_completed" {"blocks" [{"type" "text" "text" "Started."}]} :turn-id "u1")
  (store/append f "s3" "turn.completed" {} :turn-id "u1")
  (store/append f "s3" "turn.input_committed" {"message" "[eval 1 exited: exited]\nfinished" "disposition" "started" "kind" "wake"}
                :turn-id "u2")
  (store/append f "s3" "turn.started" {} :turn-id "u2")
  (store/append f "s3" "turn.assistant_message_completed" {"blocks" [{"type" "text" "text" "It finished."}]} :turn-id "u2")
  (store/append f "s3" "turn.completed" {} :turn-id "u2")
  (def md (string (api/session-markdown "s3")))
  (check (string/find "_Woke: exec 1 finished_" md) md)
  (check (string/find " · 2 turns" md) "the woken turn is counted")
  (check (= 2 (length (string/find-all "**Nodecode**" md))) "its answer heard as a reply of its own")
  (put organism/state :store a))

(deftest "a session's Markdown marks a cancelled turn and a stopped call"
  (def f (open-store "g.jsonl"))
  (store/append f "s4" "session.created" {"title" "stop" "cwd" "/tmp"})
  (store/append f "s4" "turn.input_committed" {"message" "run sleep 20" "disposition" "started"} :turn-id "v1")
  (store/append f "s4" "turn.started" {} :turn-id "v1")
  (store/append f "s4" "turn.assistant_message_completed"
                {"blocks" [{"type" "tool_call" "id" "c1" "name" "eval" "input" {"form" "(sh \"sleep 20\")"}}]} :turn-id "v1")
  (store/append f "s4" "turn.tool_result" {"call-id" "c1" "tool-name" "eval" "result" "stopped" "failed" true
                                           "metadata" {"stopped" {"by" "turn"}}} :turn-id "v1")
  (store/append f "s4" "turn.cancelled" {} :turn-id "v1")
  (def md (string (api/session-markdown "s4")))
  (check (string/find "_Stopped_" md) md)
  (check (peg/find ~(* "- `eval`" (thru " · stopped")) md) md)
  (put organism/state :store a))

(deftest "a session's Markdown marks a call the cancel cut short as stopped"
  (def f (open-store "h.jsonl"))
  (store/append f "s5" "session.created" {"title" "cut" "cwd" "/tmp"})
  (store/append f "s5" "turn.input_committed" {"message" "run sleep 20" "disposition" "started"} :turn-id "w1")
  (store/append f "s5" "turn.started" {} :turn-id "w1")
  (store/append f "s5" "turn.assistant_message_completed"
                {"blocks" [{"type" "tool_call" "id" "c1" "name" "eval" "input" {"form" "(sh \"sleep 20\")"}}]} :turn-id "w1")
  (store/append f "s5" "turn.cancelled" {} :turn-id "w1")
  (def md (string (api/session-markdown "s5")))
  (check (peg/find ~(* "- `eval`" (thru " · stopped")) md) md)
  (put organism/state :store a))

(deftest "a session's Markdown says what a call wrote, not its placeholders"
  (def f (open-store "i.jsonl"))
  (store/append f "s6" "session.created" {"title" "write" "cwd" "/tmp"})
  (store/append f "s6" "turn.input_committed" {"message" "make hello.py" "disposition" "started"} :turn-id "x1")
  (store/append f "s6" "turn.started" {} :turn-id "x1")
  (store/append f "s6" "turn.assistant_message_completed"
                {"blocks" [{"type" "tool_call" "id" "c1" "name" "eval"
                            "input" {"form" "(write-file \"hello.py\" ($ \"t\"))" "strings" {"t" "print(1)\n"}}}
                           {"type" "tool_call" "id" "c2" "name" "eval"
                            "input" {"form" "(slurp ($ \"p\"))" "strings" {"p" "notes.txt"}}}]} :turn-id "x1")
  (store/append f "s6" "turn.tool_result"
                {"call-id" "c1" "tool-name" "eval" "result" "ok"
                 "metadata" {"workspace_diff" {"files" [{"path" "hello.py" "added" 1 "removed" 0
                                                         "patch" "--- /dev/null\n+++ b/hello.py\n"}]}}} :turn-id "x1")
  (store/append f "s6" "turn.tool_result" {"call-id" "c2" "tool-name" "eval" "result" "hi"} :turn-id "x1")
  (store/append f "s6" "turn.completed" {} :turn-id "x1")
  (def md (string (api/session-markdown "s6")))
  (check (string/find "- `eval` Created hello.py (+1 -0)" md) md)
  (check (string/find "(slurp \"notes.txt\")" md) md)
  (check (not (string/find "($ " md)) "no placeholder is left")
  (put organism/state :store a))

(deftest "a fork's Markdown stamps its parent's turns too"
  (def f (open-store "j.jsonl"))
  (store/append f "p1" "session.created" {"title" "parent" "cwd" "/tmp"})
  (store/append f "p1" "turn.input_committed" {"message" "first" "disposition" "started"} :turn-id "y1")
  (store/append f "p1" "turn.started" {} :turn-id "y1")
  (def end (store/append f "p1" "turn.completed" {} :turn-id "y1"))
  (store/append f "p1" "workspace.captured" {"checkpoint-id" "k1" "anchor-position" (end "seq")} :turn-id "y1")
  (store/append f "f1" "session.created" {"title" "fork" "parent" "p1" "fork_cursor" (end "seq") "anchor-turn-id" "y1"})
  (store/append f "f1" "turn.input_committed" {"message" "second" "disposition" "started"} :turn-id "y2")
  (store/append f "f1" "turn.started" {"parent-turn-id" "y1"} :turn-id "y2")
  (store/append f "f1" "turn.completed" {} :turn-id "y2")
  (def md (string (api/session-markdown "f1")))
  (check (= 2 (length (string/find-all "**You** · " md))) md)
  (put organism/state :store a))

(deftest "a session's Markdown keeps a prompt's lines apart and its marks as typed"
  (def f (open-store "k.jsonl"))
  (store/append f "s7" "session.created" {"title" "lines" "cwd" "/tmp"})
  (store/append f "s7" "turn.input_committed" {"message" "Run sleep 5 then say ok\nsecond queued\n# not a heading\n1. not a list *or bold*\n" "disposition" "started"} :turn-id "z1")
  (store/append f "s7" "turn.started" {} :turn-id "z1")
  (store/append f "s7" "turn.assistant_message_completed" {"blocks" [{"type" "text" "text" "ok"}]} :turn-id "z1")
  (store/append f "s7" "turn.completed" {} :turn-id "z1")
  (def md (string (api/session-markdown "s7")))
  (check (string/find "\n\nRun sleep 5 then say ok\\\nsecond queued\\\n\\# not a heading\\\n1\\. not a list \\*or bold\\*\n\n**Nodecode**" md)
         (string "a hard break between its lines, its marks escaped, no blank line kept after it: " md))
  (put organism/state :store a))

(deftest "a session's Markdown says how each reply ended, in the transcript's words, and keeps what a failed turn had said"
  (def f (open-store "ends.jsonl"))
  (store/append f "e1" "session.created" {"title" "ends" "cwd" "/tmp"})
  (defn ask [tid text] (store/append f "e1" "turn.input_committed" {"message" text "disposition" "started"} :turn-id tid)
    (store/append f "e1" "turn.started" {} :turn-id tid))
  (defn reply [tid text &opt more]
    (store/append f "e1" "turn.assistant_message_completed" (merge {"blocks" [{"type" "text" "text" text}]} (or more {})) :turn-id tid))
  (defn cut [tid text disposition]
    (store/append f "e1" "turn.attempt_voided" {"attempt" 1 "text" text "reasoning" "" "detail" "reset" "disposition" disposition} :turn-id tid))
  (defn end [tid how &opt more] (store/append f "e1" (string "turn." how) (or more {}) :turn-id tid))
  (ask "e-limit" "q-limit") (reply "e-limit" "half" {"stop_reason" "length" "output_tokens" 14}) (end "e-limit" "completed" {"stop-reason" "length"})
  (ask "e-filter" "q-filter") (reply "e-filter" "part" {"stop_reason" "content_filter"}) (end "e-filter" "completed")
  (ask "e-empty" "q-empty") (reply "e-empty" "") (end "e-empty" "completed")
  (ask "e-fail" "q-fail") (cut "e-fail" "first try" "rerun") (cut "e-fail" "w0 w1" "continued") (cut "e-fail" " w2 w3" "stood")
  (end "e-fail" "failed" {"error" "Connection reset by peer"})
  (ask "e-stop" "q-stop") (cut "e-stop" "as far as" "rerun") (end "e-stop" "cancelled")
  (ask "e-again" "q-again") (cut "e-again" "lost words" "rerun") (reply "e-again" "whole" {"stop_reason" "stop"}) (end "e-again" "completed")
  (store/append f "e1" "turn.input_committed" {"message" "q-noted" "disposition" "recorded"} :turn-id "e-noted")
  (store/append f "e1" "turn.started" {"kind" "recorded"} :turn-id "e-noted") (end "e-noted" "completed")
  (def md (string (api/session-markdown "e1")))
  (defn after [q] (def at (string/find q md))
    (def rest (string/slice md (+ at (length q))))
    (string/trim (string/slice rest 0 (or (string/find "**You**" rest) (length rest)))))
  (each [q said] [["q-limit" (string "**Nodecode**\n\nhalf\n\n_" (format/reply-cut-text "length" 14) "_")]
                  ["q-filter" (string "**Nodecode**\n\npart\n\n_" (format/reply-cut-text "content_filter") "_")]
                  ["q-empty" (string "_" format/empty-reply-text "_")]
                  ["q-fail" "**Nodecode**\n\nw0 w1 w2 w3\n\n_Failed: Connection reset by peer_"]
                  ["q-stop" "**Nodecode**\n\nas far as\n\n_Stopped_"]
                  ["q-again" "**Nodecode**\n\nwhole"]
                  ["q-noted" ""]]
    (check (= said (after q)) (string/format "%s: %j" q (after q))))
  (put organism/state :store a))

(finish)
