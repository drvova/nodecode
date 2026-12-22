# questions.janet -- the organism asks the person watching a session, and waits.
#
# SPDX-License-Identifier: MIT
#
# Upstream: src/gateway/questions.lisp.  ASK-OPERATOR is one question put to
# the person at a surface that said it answers them (set_session_subscriptions
# with "answers": true -- the web page, the desktop app, `nodecode acp`, the
# line-mode shell), in the calling fiber, which waits for a choice.  It
# answers [choice :answered], or [nil why]: :nobody when no such surface is
# attached, so a caller never waits on an empty room; :timeout when the
# seconds ran out first.  A turn's cancel interrupts the wait like any tool
# call's, and the question goes with it.
#
# The open questions are one standing board, "organism.questions", sent
# whole each time it changes and once when an answering surface subscribes,
# so a surface that reattaches mid-question still shows it.  Only answering
# clients are sent it.  answer_question settles one; the first answer wins
# and a later one is rejected.
#
# Nothing here grants anything: a cell decides what a question is for (the
# guard asks before a call its rules match runs, when its `ask' is on).
#
# The gateway plugs itself in through `state`: :answering, a thunk answering
# how many answering clients are attached, and :publish, which sends a board
# payload to each of them.  With no gateway (a test, a bare process) nobody
# answers.

(import ./util)
(import ./registry)

(def ask-operator-seconds
  "Seconds ask-operator waits for a choice when its caller names none."
  120)

(def state @{:open @[] :answering nil :publish nil})

(defn- unix-now [] (os/time))

(defn answering-count
  "How many attached clients answer questions."
  []
  (if-let [f (state :answering)] (or (try (f) ([_] 0)) 0) 0))

(defn questions-payload
  "The board as the organism.questions frame carries it: the gateway's clock,
  so a surface on another machine counts down true, and every open question."
  []
  @{"type" "organism.questions"
    "now" (unix-now)
    "questions" (seq [q :in (state :open)]
                  (def o @{"question_id" (q :id) "session_id" (q :session-id) "title" (q :title)
                           "choices" (q :choices) "expires_at" (q :expires-at)})
                  (when (q :detail) (put o "detail" (q :detail)))
                  o)})

(defn publish-questions
  "The whole board of open questions to every answering client."
  []
  (when-let [f (state :publish)] (f (questions-payload))))

(registry/defl ask-operator
  "Ask the person watching SESSION-ID (the running eval's session when nil)
  TITLE, DETAIL beneath it, offering CHOICES (default Allow, Deny), and wait up
  to SECONDS for one.  => [choice :answered], or [nil :nobody] (no surface
  that answers is attached) or [nil :timeout]."
  [title &named choices detail seconds session-id]
  (def choices (or choices ["Allow" "Deny"]))
  (unless (string? title) (error "a question's title is a string"))
  (unless (and (indexed? choices) (not (empty? choices)) (all string? choices))
    (error "a question offers at least one choice, each a string"))
  (def seconds (or seconds ask-operator-seconds))
  (def sid (or session-id (get (dyn :nc/ctx) :session-id)))
  (if (or (not (string? sid)) (zero? (answering-count)))
    [nil :nobody]
    (do
      (def q @{:id (string "q-" (string/ascii-lower (util/token 5)))
               :session-id sid :title title :detail detail :choices (tuple ;choices)
               :expires-at (+ (unix-now) (math/ceil seconds))
               :deadline (+ (os/clock :monotonic) seconds)
               :answer nil :answered (ev/chan 1)})
      (array/push (state :open) q)
      (defer (do (put state :open (filter |(not= $ q) (state :open)))
               (try (publish-questions) ([_] nil)))
        (publish-questions)
        (try (ev/with-deadline seconds (ev/take (q :answered)))
          ([e] (unless (= e "deadline expired") (error e))))
        # An answer accepted is the one given, though the deadline woke first.
        (if-let [choice (q :answer)] [choice :answered] [nil :timeout])))))

(defn answer-command
  "The client command that answers question Q with CHOICE."
  [q choice]
  {"type" "answer_question" "session_id" (q "session_id")
   "question_id" (q "question_id") "answer" choice
   "command_id" (util/random-id "c-" 10)})

(defn answer
  "Settle QUESTION-ID of SESSION-ID with ANSWER.  => :ok, or the code the
  refusal goes out as: :unknown-question, :question-session-mismatch,
  :unknown-choice, :already-answered.  One whose time has passed is open no
  more, though its asker has not woken yet (a machine that stood still)."
  [session-id question-id answer]
  (def q (find |(and (= question-id ($ :id)) (< (os/clock :monotonic) ($ :deadline))) (state :open)))
  (cond
    (nil? q) :unknown-question
    (not= session-id (q :session-id)) :question-session-mismatch
    (not (index-of answer (q :choices))) :unknown-choice
    (q :answer) :already-answered
    (do (put q :answer answer)
      (ev/give (q :answered) true)
      :ok)))

(def refusal-messages
  {:unknown-question "no open question with that id"
   :question-session-mismatch "that question belongs to another session"
   :unknown-choice "that answer is not one of the question's choices"
   :already-answered "that question is already answered"})

(defn refusal-code
  "OUTCOME, a refusal keyword, as its wire code: unknown_question and the like."
  [outcome]
  (string/replace-all "-" "_" (string outcome)))
