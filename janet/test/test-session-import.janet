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

(finish)
