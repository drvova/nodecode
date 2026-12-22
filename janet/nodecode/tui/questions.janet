# questions.janet -- the organism's open questions in the full-screen TUI:
# the standing board ("organism.questions") put up as a picker, one
# question at a time, oldest first, its choices the rows.
#
# SPDX-License-Identifier: MIT
#
# Upstream's shell never asks to answer questions; its answering surface is
# the web page's question board (gateway/questions.lisp: the board, sent
# whole each time it changes, the first answer winning).  The Janet TUI
# subscribes as an answering surface, so it draws the board the way the
# page does: the question's title over its detail, each choice a row,
# Enter answering with the choice, the time left on the subtitle.  What is
# approved is read whole: the text is wrapped, and what the panel has no
# room for is counted there and paged with PgUp and PgDn.  And it is
# approved by nobody who could not have read it: an Enter on its way to the
# composer as the question comes up answers nothing (`read-yet?').  Esc
# puts the board away; the question stays open (a typed line naming a
# choice, or /answer putting it back up, still answers it) and the next change to the board
# puts it up again.  One that comes while another dialog stands comes up
# when that closes.  It is said to be answered once the gateway says so
# (`send-answer'); one that ends unanswered is said to have (`say-ended').

(import ../util)
(import ../ui/text)
(import ./dialog)
(import ./composer)
(import ./gateway :as gw)
(import ./waiting)
(import ./transcript/layout :as lay)
(import ../questions :as qs)

(def seg lay/seg)

(defn seconds-left "Whole seconds until Q expires, never negative." [q]
  (max 0 (- (or (q "expires_at") 0) (os/time))))

(defn- wrapped
  "TEXT's lines wrapped to ROOM columns, a row of segments each, in TONE."
  [text room tone &opt bold]
  (seq [line :in (util/lines text)
        l :in (text/wrap (text/expand-tabs line text/code-tab-stop) (max 1 room) :soft true)]
    [(seg :text l :tone tone :bold bold)]))

(defn- letters
  "The bytes ROW shows but blanks and `·', which a wrap may drop at a break:
  the same words count the same at any width."
  [row]
  (sum (seq [s :in row] (length (string/replace-all "·" "" (string/replace-all " " "" (s :text)))))))

(defn question-summary-rows
  "[TITLE DETAIL]: Q's title (and its session, when not OWN-SID) and its
  detail, every line of both, as rows wrapped to ROOM columns."
  [q own-sid room]
  [[;(wrapped (or (q "title") "") room :foreground true)
    ;(if (= own-sid (q "session_id")) [] (wrapped (string "session " (q "session_id")) room :muted))]
   (wrapped (or (q "detail") "") room :muted)])

(def read-seconds
  "Seconds a question stands on the screen, and Enter rests, before Enter
  answers it."
  1)

(defn- read-yet?
  "Whether an Enter on D, a question, is an answer: one on a question drawn
  `read-seconds' ago or more, with no Enter since -- and, where it came up
  by itself over a draft, not the first on its first choice or one a digit
  picked, which was meant to send the draft.  One that is not is said."
  [model d]
  (def now (os/clock :monotonic))
  (def since (d :read-since))
  (def held (and (d :draft-held) (or (d :by-number) (zero? (d :selection)))))
  (put d :read-since (when (d :drawn) now))
  (put d :draft-held nil)
  (if (and since (not held) (>= (- now since) read-seconds))
    true
    (when (d :drawn)
      (composer/show-status model "Not answered yet: read it first" :about d)
      false)))

(defn connected?
  "Whether an answer can be sent now; where not it is said (over D, the
  question up), and the question stays as it is."
  [model &opt d]
  (def lane (model :client))
  (if (and lane (not (lane :closed)) (not (model :disconnected)))
    true
    (do (composer/show-status model (string "Not answered: " gw/away) :error-p true :wrap true :about d)
      false)))

(defn oldest
  "The oldest open question with no answer of this shell on its way."
  [model]
  (find |(not= :sent (get-in model [:asked ($ "question_id")])) (or (model :questions) [])))

(defn- titled
  "LEAD, question Q's title in quotes and TAIL, as a status (titled-status)."
  [q lead tail]
  (fn [model] (composer/titled-status model (string lead "“") (util/one-line (or (q "title") "")) (string "”" tail))))

(var- show-again nil)

(defn- settle
  "Say what came of answering Q with CHOICE: R, the gateway's result, is the
  only word that it was answered."
  [model q choice r]
  (def code (r "code"))
  (def accepted (= "accepted" (r "status")))
  (def ended (index-of code ["unknown_question" "already_answered"]))
  # Not taken, and maybe still open: it may come up again.
  (unless (or accepted ended (r :late))
    (put-in model [:asked (q "question_id")] nil)
    (unless (= code "connection_lost") (show-again model)))
  (when-let [late (r :late)]
    (dialog/off-loop model (fn [] (ev/take late)) (fn [model r] (settle model q choice r) nil)))
  (composer/say-late
    model
    (cond accepted (titled q (string "Answered “" choice "” to ") "")
          ended (titled q "Not answered: " " had already ended")
          (r :late) (titled q (string "No answer from the gateway yet: “" choice "” to ") " may still count")
          (= code "connection_lost") (titled q (string "The connection was lost: “" choice "” may not have reached ") "")
          (string "Not answered: " (or (r "message") "the gateway refused it")))
    :error-p (not accepted)))

(defn send-answer
  "Answer question Q with CHOICE, and say so once the gateway has taken it."
  [model q choice]
  (def lane (model :client))
  # Answered, it does not come back by itself (show-questions).
  (put-in model [:asked (q "question_id")] :sent)
  (waiting/saving model "Sending your answer…"
                  (fn [then] (dialog/off-loop model (fn [] (gw/await-command lane (qs/answer-command q choice))) then))
                  (fn [model r] (settle model q choice r) nil)))

(defn open-question
  "Put question Q up: its choices the rows, Enter answering."
  [model q]
  (def d (dialog/open-picker-dialog
           model "Question"
           (seq [[i c] :pairs (or (q "choices") [])]
             (dialog/picker-row :label (string (inc i) ". " c) :value c :wrap true))
           (fn [model choice] (send-answer model q choice) nil)
           :on-cancel (fn [model]
                        # Put away, it does not come back by itself (show-questions).
                        (put-in model [:asked (q "question_id")] true)
                        (composer/show-status model "Question put away: /answer brings it back"))
           :kind :question :hint "enter answer  esc later  ↑↓ choose"
           :summary-scrolls true
           :numbered true
           :enter-ready (fn [model d] (and (read-yet? model d) (connected? model d)))
           # The question itself shows, three rows of it at least, and the
           # line that counts the rest: a window with less room says so.
           :needs-room 1
           :on-width (fn [d panel]
                       (def room (dialog/docked-panel-room panel))
                       (unless (= room (d :summary-room))
                         (put d :summary-room room)
                         (def [title detail] (question-summary-rows q (model :session-id) room))
                         (def rows [;title ;detail])
                         # The first row that shows holds the same words still:
                         # none is passed over unread.
                         (when-let [was (and (pos? (or (d :summary-offset) 0)) (d :summary-rows))]
                           (var above (sum (map letters (take (d :summary-offset) was))))
                           (var at 0)
                           (while (and (< (inc at) (length rows)) (>= above (letters (rows at))))
                             (-= above (letters (rows at)))
                             (++ at))
                           (put d :summary-offset at))
                         (put d :summary-rows rows)
                         (put d :needs-room (min (length rows) (inc (min 3 (length title)))))))
           :on-tick (fn [model dialog]
                      # The first tick after it is drawn starts its reading;
                      # a window that no longer shows it ends that.
                      (if-not (dialog :drawn) (put dialog :read-since nil)
                        (unless (dialog :read-since) (put dialog :read-since (os/clock :monotonic))))
                      (def left (string (seconds-left q) "s left"))
                      (unless (= left (dialog :context)) (put dialog :context left) true))))
  (put d :question q)
  (put d :context (string (seconds-left q) "s left"))
  d)

(defn- say-ended
  "Say that question Q, never answered here, is asked no more."
  [model q]
  (def expired (zero? (seconds-left q)))
  # Ambient: the next question's keys stay.
  (composer/show-status model
                        (if expired (titled q "Time ran out: " " was not answered")
                          (titled q "" " closed: it was answered elsewhere, or its turn stopped"))
                        :error-p expired :stays true :wrap true :ambient true))

(defn enter-too-late?
  "Whether an Enter now, the first key since CLOSED (:question-closed), was
  meant for the question that ended just before it: said, the draft kept."
  [model closed]
  (when (and closed (< (- (os/clock :monotonic) (closed 0)) read-seconds))
    (composer/show-status model (titled (closed 1) "" " closed before your Enter: your draft is not sent, Enter sends it")
                          :held true :wrap true)
    true))

(defn show-questions
  "Put the oldest question up that was neither answered nor put away, when
  no other dialog stands: with BOARD, the open questions now, a put-up
  question no longer open closes first and is said to have ended, one put
  away comes back when there is no other, and a dialog that keeps a new one
  waiting says so."
  [model &opt board]
  (def was (or (model :questions) @[]))
  (when board (put model :questions board))
  (def open (or (model :questions) @[]))
  (def left (or (model :asked) @{}))
  (def next (find |(not (left ($ "question_id"))) open))
  (def d (model :dialog))
  (defn ended? [q] (not (find |(= (q "question_id") ($ "question_id")) open)))
  (def up (and d (= :question (d :kind)) (d :question)))
  (def closed (and up (ended? up) up))
  (when closed
    (dialog/set-dialog model nil)
    (put model :question-closed [(os/clock :monotonic) closed]))
  (when-let [q (or closed
                   # One put away and left till its time ran out.
                   (find |(and (= true (left ($ "question_id"))) (ended? $) (zero? (seconds-left $))) was))]
    (say-ended model q))
  (cond
    (nil? (model :dialog))
    (when-let [q (or next (and board (oldest model)))]
      (def d (open-question model q))
      (put d :draft-held (not (util/blank? (d :over-draft)))))
    (and next (not= :question ((model :dialog) :kind)) (or board (not (dialog/press-status model))))
    (composer/show-status model "A question is waiting: esc shows it" :about (model :dialog)))
  model)

(set show-again show-questions)
