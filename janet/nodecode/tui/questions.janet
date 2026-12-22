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
# room for is counted there and paged with PgUp and PgDn.  Esc
# puts the board away; the question stays open (a typed line naming a
# choice, or /answer putting it back up, still answers it) and the next change to the board
# puts it up again.

(import ../util)
(import ../ui/text)
(import ./dialog)
(import ./composer)
(import ./gateway :as gw)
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

(defn question-summary-rows
  "[TITLE DETAIL]: Q's title (and its session, when not OWN-SID) and its
  detail, every line of both, as rows wrapped to ROOM columns."
  [q own-sid room]
  [[;(wrapped (or (q "title") "") room :foreground true)
    ;(if (= own-sid (q "session_id")) [] (wrapped (string "session " (q "session_id")) room :muted))]
   (wrapped (or (q "detail") "") room :muted)])

(defn open-question
  "Put question Q up: its choices the rows, Enter answering."
  [model q]
  (def lane (model :client))
  (def d (dialog/open-picker-dialog
           model "Question"
           (seq [[i c] :pairs (or (q "choices") [])]
             (dialog/picker-row :label (string (inc i) ". " c) :value c :wrap true))
           (fn [model choice]
             (when lane (ev/go (fn [] (gw/send-command lane (qs/answer-command q choice)))))
             (string "answered: " choice))
           :kind :question :hint "enter answer  esc later  ↑↓ choose"
           :summary-scrolls true
           # The question itself shows, three rows of it at least, and the
           # line that counts the rest: a window with less room says so.
           :needs-room 1
           :on-width (fn [d panel]
                       (def room (dialog/docked-panel-room panel))
                       (unless (= room (d :summary-room))
                         (put d :summary-room room)
                         (def [title detail] (question-summary-rows q (model :session-id) room))
                         (def rows [;title ;detail])
                         (put d :summary-rows rows)
                         (put d :needs-room (min (length rows) (inc (min 3 (length title)))))))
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
