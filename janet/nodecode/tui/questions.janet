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
# when that closes.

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

(def read-seconds
  "Seconds a question stands on the screen, and Enter rests, before Enter
  answers it."
  1)

(defn- read-yet?
  "Whether an Enter on D, a question, is an answer: one on a question drawn
  `read-seconds' ago or more, with no Enter since -- and, where it came up
  by itself over a draft, not the first on its first choice, which was
  meant to send the draft.  One that is not is said."
  [model d]
  (def now (os/clock :monotonic))
  (def since (d :read-since))
  (def held (and (d :draft-held) (zero? (d :selection))))
  (put d :read-since (when (d :drawn) now))
  (put d :draft-held nil)
  (if (and since (not held) (>= (- now since) read-seconds))
    true
    (when (d :drawn)
      (composer/show-status model "Not answered yet: read it first" :about d)
      false)))

(defn say-answered
  "Say that question Q was answered with CHOICE, over a draft too."
  [model q choice]
  (composer/say-late
    model
    (fn [model]
      (composer/titled-status model (string "Answered “" choice "” to “") (util/one-line (or (q "title") "")) "”"))))

(defn open-question
  "Put question Q up: its choices the rows, Enter answering."
  [model q]
  (def lane (model :client))
  # Answered or put away, it does not come back by itself (show-questions).
  (defn leave [model] (put-in model [:asked (q "question_id")] true) nil)
  (def d (dialog/open-picker-dialog
           model "Question"
           (seq [[i c] :pairs (or (q "choices") [])]
             (dialog/picker-row :label (string (inc i) ". " c) :value c :wrap true))
           (fn [model choice]
             (when lane (ev/go (fn [] (gw/send-command lane (qs/answer-command q choice)))))
             (leave model)
             (say-answered model q choice))
           :on-cancel (fn [model]
                        (leave model)
                        (composer/show-status model "Question put away: /answer brings it back"))
           :kind :question :hint "enter answer  esc later  ↑↓ choose"
           :summary-scrolls true
           :enter-ready read-yet?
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
                      # The first tick after it is drawn starts its reading;
                      # a window that no longer shows it ends that.
                      (if-not (dialog :drawn) (put dialog :read-since nil)
                        (unless (dialog :read-since) (put dialog :read-since (os/clock :monotonic))))
                      (def left (string (seconds-left q) "s left"))
                      (unless (= left (dialog :context)) (put dialog :context left) true))))
  (put d :question-id (q "question_id"))
  (put d :context (string (seconds-left q) "s left"))
  d)

(defn show-questions
  "Put the oldest question up that was neither answered nor put away, when
  no other dialog stands: with BOARD, the board changed, so a put-up
  question no longer open closes first, one put away comes back when there
  is no other, and a dialog that keeps a new one waiting says so."
  [model &opt board]
  (def open (or (model :questions) @[]))
  (def left (or (model :asked) @{}))
  (def next (find |(not (left ($ "question_id"))) open))
  (def d (model :dialog))
  (when (and board d (= :question (d :kind)) (not (find |(= ($ "question_id") (d :question-id)) open)))
    (dialog/set-dialog model nil))
  (cond
    (nil? (model :dialog))
    (when-let [q (or next (and board (first open)))]
      (def d (open-question model q))
      (put d :draft-held (not (util/blank? (d :over-draft)))))
    (and next (not= :question ((model :dialog) :kind)) (or board (not (dialog/press-status model))))
    (composer/show-status model "A question is waiting: esc shows it" :about (model :dialog)))
  model)
