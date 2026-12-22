# test-questions.janet -- the organism asks a person at an answering
# surface, and waits (questions.janet), against a real gateway in this
# process: nobody is asked with no answering client attached; an answering
# one is sent the board, its answer_question settles the wait, and the
# board empties; a bad answer is refused; time runs out; and a subscribe
# that says it answers marks the client and is sent the board.  Ported from
# upstream's test/gateway/questions-test.lisp.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/gateway)
(import /nodecode/client)
(import /nodecode/questions)
(import /nodecode/mailbox)

(def home (scratch-home "questions"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)
(def port (gateway/start))

(defn attach
  "A client subscribed to SID, answering questions when ANSWERS: its frames
  collect in :frames as they come."
  [sid answers]
  (def conn (client/connect port))
  (def frames @[])
  (ev/go (fn [] (forever (def f (try ((conn :recv)) ([_] nil))) (unless f (break)) (array/push frames f))))
  ((conn :send) {"type" "client_command"
                 "command" (merge {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}
                                  (if answers {"answers" true} {}))})
  (put conn :frames frames)
  conn)

(defn boards
  "The questions arrays of the organism.questions frames CONN got, oldest first."
  [conn]
  (seq [f :in (conn :frames) :when (= "organism.questions" (get-in f ["payload" "type"]))]
    (get-in f ["payload" "questions"])))

(defn answers-of
  "The command results CONN got, as [status code] pairs."
  [conn]
  (seq [f :in (conn :frames) :when (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
        :let [r (get-in f ["payload" "result"])]
        :when (= "answer_question" (r "command"))]
    [(r "status") (r "code")]))

(defn answer [conn sid qid choice]
  ((conn :send) {"type" "client_command"
                 "command" {"type" "answer_question" "session_id" sid "question_id" qid "answer" choice
                            "command_id" (util/random-id "c-" 8)}}))

(defn asking
  "ask-operator in a fiber of its own; take from the channel for [answer why]."
  [title & keys]
  (def ch (ev/chan 1))
  (ev/go (fn [] (ev/give ch (questions/ask-operator title ;keys))))
  ch)

(deftest "nobody is asked without an answering surface"
  (def sid (turn/new-session :cwd home))
  (def t0 (os/clock :monotonic))
  (check (= [nil :nobody] (questions/ask-operator "Run it?" :session-id sid :seconds 30)) "no client: no question, at once")
  (def shell (attach sid false))
  (ev/sleep 0.2)
  (check (= [nil :nobody] (questions/ask-operator "Run it?" :session-id sid :seconds 30))
         "a client that never said it answers is not asked")
  (check (empty? (boards shell)) "and is never sent the board")
  (check (< (- (os/clock :monotonic) t0) 1) "neither waited")
  ((shell :close)))

(deftest "the wait ends with the answer a surface sends"
  (def sid (turn/new-session :cwd home))
  (def other (turn/new-session :cwd home))
  (def page (attach sid true))
  (check (wait-until |(not (empty? (boards page)))) "a subscribe that answers is sent the board at once")
  (def ch (asking "The guard stopped a call: privilege" :session-id sid :seconds 10
                  :detail "sudo ls" :choices ["Allow once" "Deny"]))
  (check (wait-until |(get-in (last (boards page)) [0])) "the page is sent the question")
  (def q (get-in (last (boards page)) [0]))
  (check (= sid (q "session_id")) "naming the session")
  (check (= "sudo ls" (q "detail")) "with the detail")
  (check (deep= @["Allow once" "Deny"] (q "choices")) "and the choices")
  (check (> (q "expires_at") 0) "and when it ends")
  (answer page sid (q "question_id") "Maybe")
  (answer page sid "q-none" "Deny")
  (answer page other (q "question_id") "Deny")
  (answer page sid (q "question_id") "Allow once")
  (answer page sid (q "question_id") "Deny")
  (check (= ["Allow once" :answered] (ev/take ch)) "the first good answer ends the wait with it")
  (check (wait-until |(= 5 (length (answers-of page)))))
  (def rs (answers-of page))
  (check (deep= @[["rejected" "unknown_choice"] ["rejected" "unknown_question"]
                  ["rejected" "question_session_mismatch"] ["accepted" "ok"]]
                (array/slice rs 0 4))
         (string/format "%j" rs))
  (check (index-of (rs 4) [["rejected" "already_answered"] ["rejected" "unknown_question"]]) "a late answer is refused")
  (check (wait-until |(empty? (last (boards page)))) "and the board empties")
  ((page :close)))

(deftest "the wait gives up when time runs out"
  (def sid (turn/new-session :cwd home))
  (def page (attach sid true))
  (ev/sleep 0.2)
  (check (= [nil :timeout] (questions/ask-operator "Run it?" :session-id sid :seconds 1)) "no answer within the seconds")
  (check (empty? (questions/state :open)) "the question goes")
  (check (wait-until |(empty? (last (boards page)))) "and the board says so")
  ((page :close)))

(deftest "a cancelled wait takes its question with it"
  (def sid (turn/new-session :cwd home))
  (def page (attach sid true))
  (ev/sleep 0.2)
  (def f (ev/go (fn [] (try (questions/ask-operator "Run it?" :session-id sid :seconds 30) ([_] :cancelled)))))
  (check (wait-until |(not (empty? (questions/state :open)))))
  (ev/cancel f "cancelled")
  (check (wait-until |(empty? (questions/state :open))) "the cancel ends the question")
  ((page :close)))

(deftest "a subscribe that answers marks the client and gets the board"
  (def sid (turn/new-session :cwd home))
  (def page (attach sid true))
  (check (wait-until |(= 1 (gateway/answering-count))) "answers: true marks the client")
  (check (wait-until |(not (empty? (boards page)))) "which is sent the open questions at once")
  ((page :send) {"type" "client_command"
                 "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (check (wait-until |(zero? (gateway/answering-count))) "a subscribe without it unmarks it")
  ((page :close)))

(deftest "answer_question needs its fields and write scope"
  (def sid (turn/new-session :cwd home))
  (def conn (client/connect port))
  (def r (client/command conn {"type" "answer_question" "session_id" sid}))
  (check (and (= "rejected" (r "status")) (= "invalid_request" (r "code"))) "the fields are required")
  ((conn :close))
  (def ro (client/connect port :scopes ["sync.read"]))
  (def r2 (client/command ro {"type" "answer_question" "session_id" sid "question_id" "q" "answer" "Allow"}))
  (check (and (= "rejected" (r2 "status")) (= "scope" (r2 "code"))) "a read-only connection may not answer")
  ((ro :close)))

(deftest "an answer accepted is the one the asker gets, and one after its time is refused"
  (def sid (turn/new-session :cwd home))
  (def page (attach sid true))
  (check (wait-until |(not (empty? (boards page)))))
  # The process stands still past the end (a stopped machine): os/sleep blocks the loop.
  (each [first-answered said] [[true [:ok ["Allow" :answered]]] [false [:unknown-question [nil :timeout]]]]
    (def ch (asking "Push now?" :session-id sid :seconds 0.5))
    (check (wait-until |(not (empty? (questions/state :open)))))
    (def qid (get-in questions/state [:open 0 :id]))
    (unless first-answered (os/sleep 0.8))
    (def outcome (questions/answer sid qid "Allow"))
    (when first-answered (os/sleep 0.8))
    (def got [outcome (ev/take ch)])
    (check (deep= said got) (string/format "%q" got)))
  ((page :close)))

(finish)
