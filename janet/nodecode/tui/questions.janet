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
# Enter answering with the choice, the time left on the subtitle.  Esc
# puts the board away; the question stays open (a typed line naming a
# choice, or /answer putting it back up, still answers it) and the next change to the board
# puts it up again.

(import ../util)
(import ./dialog)
(import ./composer)
(import ./gateway :as gw)
(import ./transcript/layout :as lay)

(def seg lay/seg)

(defn answer-command
  "The client command that answers question Q with CHOICE."
  [q choice]
  {"type" "answer_question" "session_id" (q "session_id")
   "question_id" (q "question_id") "answer" choice
   "command_id" (util/random-id "c-" 10)})

(defn seconds-left "Whole seconds until Q expires, never negative." [q]
  (max 0 (- (or (q "expires_at") 0) (os/time))))

(defn question-summary-rows
  "Q's title and detail as the dialog's summary rows (segment lists)."
  [q own-sid]
  @[[(seg :text (or (q "title") "") :tone :foreground :bold true)
     ;(if (= own-sid (q "session_id")) [] [(seg :text (string "  session " (q "session_id")) :tone :muted)])]
    ;(seq [l :in (if-let [d (q "detail")] (array/slice (string/split "\n" d) 0 (min 12 (length (string/split "\n" d)))) [])]
       [(seg :text l :tone :muted)])])

(defn open-question
  "Put question Q up: its choices the rows, Enter answering."
  [model q]
  (def lane (model :client))
  (def d (dialog/open-picker-dialog
           model "Question"
           (seq [[i c] :pairs (or (q "choices") [])] (dialog/picker-row :label (string (inc i) ". " c) :value c))
           (fn [model choice]
             (when lane (ev/go (fn [] (gw/send-command lane (answer-command q choice)))))
             (string "answered: " choice))
           :kind :question :hint "enter answer  esc later  ↑↓ choose"
           :summary-rows (question-summary-rows q (model :session-id))
           :header-rows (+ 3 (length (question-summary-rows q (model :session-id))))
           :on-tick (fn [model dialog]
                      (def left (string (seconds-left q) "s left"))
                      (unless (= left (dialog :context)) (put dialog :context left) true))))
  (put d :question-id (q "question_id"))
  (put d :context (string (seconds-left q) "s left"))
  d)

(defn show-questions
  "The board changed: close a put-up question no longer open, then put the
  oldest open one up when no other dialog stands."
  [model]
  (def open (or (model :questions) @[]))
  (def d (model :dialog))
  (when (and d (= :question (d :kind)) (not (find |(= ($ "question_id") (d :question-id)) open)))
    (dialog/set-dialog model nil))
  (unless (model :dialog)
    (when-let [q (first open)] (open-question model q)))
  model)
