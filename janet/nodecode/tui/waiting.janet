# waiting.janet -- what the composer says of a request the organism has not
# answered yet: the one place that does, for a typed command and a prompt.
#
# SPDX-License-Identifier: MIT
#
# A command a person typed (frame/run-slash names it in :typed-line while its
# handler runs) that asks the gateway something is followed here: past half a
# second it `Running /undo…', until its answer.  The same line entered again
# meanwhile is refused, for a second /undo rewinds a second turn.  With no
# answer in the time it is given, or no connection to ask on, the line goes
# back to the composer; an answer that comes after all is still taken.
# So is a pick made in a dialog or a sheet (saving): `Saving…' is said until
# its answer, the pick made again meanwhile is not sent, and what its answer
# opens it opens only over a free shell.

(import ../util)
(import ./model :as m)
(import ./editor)
(import ./history)
(import ./slash)
(import ./composer)
(import ./dialog)
(import ./prompt-stash)
(import ./gateway :as gw)

(def running-shown-after "Seconds a command runs before the composer says it does." 0.5)
(def saving-shown-after "Seconds a pick is being saved before it says so." 0.25)
(def prompt-shown-after "Seconds a prompt sent waits for the gateway's word before the composer says it does." 1)

(defn- after-delay
  "Run F (fn [model]) on MODEL's loop SECONDS from now; never without a
  program (a test's model)."
  [model seconds f]
  (when (model :program)
    (dialog/off-loop model (fn [] (ev/sleep seconds)) (fn [model _] (f model) nil))))

(defn line-key
  "What makes two typed LINES the same request in MODEL's session: the
  command, whichever of its names was typed, and its words."
  [model line]
  (def [name args] (or (slash/parse-slash-input line) [line ""]))
  [(m/session-id model) (get (slash/find-command name) :name name) args])

(defn unanswered "The request of KEY that is out, or nil." [model key]
  (when key (find |(= key ($ :key)) (or (model :unanswered) []))))

(defn- drop-request [model request]
  (put model :unanswered (filter |(not= request $) (or (model :unanswered) [])))
  (composer/show-work model request))

(defn typed
  "Run RUN, the handler of the slash LINE typed into MODEL, what it asks the
  gateway followed as LINE's (follow).  A handler that opened a dialog says
  there that it reads, and one with a word of its own for its work (`Backing
  up this home…') keeps it.  LINE again while the first has no answer is refused."
  [model line run]
  (if-let [request (unanswered model (line-key model line))]
    (do (composer/refuse-line model line
                              (string (util/first-line line) (if (request :overdue)
                                                               " has no answer yet and may still happen: it is not sent twice"
                                                               " is still running: its answer comes here")))
      [model nil])
    (do
      (def dialog-was (dialog/current model))
      (def line-was (model :typed-line))
      (def before (or (model :unanswered) []))
      (def said-was (model :composer-status))
      (put model :typed-line line)
      (def answer (defer (put model :typed-line line-was) (run)))
      (def in-dialog (and (dialog/current model) (not= dialog-was (dialog/current model))))
      (def said (model :composer-status))
      (def worded (and said (not= said said-was) (string/has-suffix? "…" (said :text))))
      (each request (filter |(not (index-of $ before)) (or (model :unanswered) []))
        (put request :worded worded)
        (when in-dialog
          (put request :read-in-dialog true)
          (drop-request model request)))
      answer)))

(defn- untouched?
  "Whether the person has begun nothing since REQUEST's line was put back."
  [model request]
  (def draft (string/trim (editor/value (model :editor))))
  (and (= ((request :key) 0) (m/session-id model))
       (nil? (dialog/current model))
       (or (empty? draft) (= draft (request :kept)))))

(defn- note-lost
  "Keep REQUEST's line for say-lost when R, its answer, is that the
  connection was lost."
  [model request r]
  (when (= "connection_lost" (get r "code"))
    (put model :lost-lines [;(or (model :lost-lines) []) (request :kept)])))

(defn- take-late-answer
  "REQUEST's answer R came after it was given up on: THEN gets it as if it
  were in time when nothing was begun meanwhile, the line put back gone; else
  it is only said."
  [model request r then]
  (drop-request model request)
  (note-lost model request r)
  (def [line idle done] [(util/first-line (request :line)) (untouched? model request) (= "accepted" (get r "status"))])
  (if (and done (not idle))
    (composer/say-late model (string "The gateway has now answered " line ": check what it did before you run it again"))
    (do
      (when (and done idle)
        (editor/reset (model :editor))
        (composer/show-status model nil))
      (then model r))))

(defn follow
  "Ask the gateway through ASK (fn [then]) for LINE, a command typed into
  MODEL (nil: nobody typed it, and nothing is said); THEN gets (model answer
  & more) as ASK's does."
  [model line then ask]
  # The answer said, so are the commands held behind a move it ended; after
  # a lost connection, once the shell is back (say-lost).
  (def then (fn [model answer & more]
              (def out (then model answer ;more))
              (unless (and (dictionary? answer) (= "connection_lost" (get answer "code"))) (prompt-stash/say-not-run model))
              out))
  (if (nil? line)
    # A pick's (saving): one not answered in its time is out until it is.
    (if-let [pick (model :asking)]
      (ask (fn [model answer & more]
             (when (dictionary? answer) (put pick :late (answer :late)))
             (then model answer ;more)))
      (ask then))
    (do
      # :kept is the line as the composer holds it, put back.
      (def request @{:line line :key (line-key model line) :kept (string/trim (composer/fold-composer-pastes model line))
                     # The session it asks for, where what is typed waits to go.
                     :move (model :move)})
      (put model :unanswered [;(or (model :unanswered) []) request])
      (var answered false)
      (ask (fn [model answer & more]
             (set answered true)
             (def code (and (dictionary? answer) (get answer "code")))
             (def late (when (= code "unanswered") (answer :late)))
             (cond
               (request :read-in-dialog) (then model answer ;more)
               late
               (do
                 (composer/show-work model request)
                 (put request :overdue true)
                 (prompt-stash/give-up-waiting model (request :move))
                 (composer/keep-line model line)
                 (composer/show-status model (string "No answer from the gateway yet: " (util/first-line line) " may still happen")
                                       :error-p true :stays (not (untouched? model request)))
                 (prompt-stash/say-not-run model)
                 (dialog/off-loop model (fn [] (ev/take late))
                                  (fn [model r] (take-late-answer model request r then))))
               (do
                 (drop-request model request)
                 # Nothing was done: the line is there to send again.
                 (when (index-of code ["not_connected" "connection_lost"]) (composer/keep-line model line))
                 (note-lost model request answer)
                 (def before (model :composer-status))
                 (def out (then model answer ;more))
                 # An answer waited for is not news of five seconds: it stands
                 # until the draft changes.
                 (when-let [said (and (request :shown) (model :composer-status))]
                   (unless (or (= said before) (said :work)) (put said :held true)))
                 out))))
      (unless answered
        (after-delay model running-shown-after
                     (fn [model]
                       (unless (or answered (request :read-in-dialog))
                         (put request :shown true)
                         (unless (request :worded)
                           (def standing (composer/active-status model))
                           (composer/show-work model request (fn [m] (composer/titled-status m "Running " (util/first-line (composer/fold-composer-pastes m line)) "…")))
                           (when (and standing (not (standing :work))) (put model :composer-status standing))))))))))

(defn- say-pick
  "Say that the pick REQUEST is out: on the key row of the dialog or sheet
  that stands, for as long as it does, else in the composer."
  [model request]
  (def d (dialog/current model))
  (def {:words words :only only} request)
  (when (and words (or (nil? only) (= only d)))
    (composer/show-work model request words)
    (when d (merge-into (model :composer-status) {:ambient false :about d :only only}))))

(defn saving
  "Ask the gateway through ASK (fn [then]) for what was picked in a dialog;
  THEN gets what ASK's does.  Past a moment with no answer WORDS
  (`Saving…') say so (say-pick); nil says nothing.  KEY names what is asked:
  while one of that KEY is out another is not sent, and WORDS are said again.
  ONLY: a read for that dialog, its words gone with it.  Whether it was sent."
  [model words ask then &named key only]
  (if-let [out (unanswered model key)]
    (do
      (if (out :late)
        (composer/show-status model (string (util/capitalized gw/no-answer-yet) ", so it is not sent twice") :error-p true :wrap true)
        (say-pick model out))
      false)
    (do
      (def request @{:key key :words words :only only})
      (var answered false)
      (put model :unanswered [;(or (model :unanswered) []) request])
      (put model :asking request)
      (defer (put model :asking nil)
        (ask (fn [model & answer]
               (set answered true)
               (if-let [late (request :late)]
                 (do (composer/show-work model request)
                   (dialog/off-loop model (fn [] (ev/take late)) (fn [model _] (drop-request model request))))
                 (drop-request model request))
               (then model ;answer))))
      (unless answered
        (after-delay model saving-shown-after (fn [model] (unless answered (say-pick model request)))))
      true)))

(defn not-done
  "WHY, a refusal of the request said as WORDS, for the user: one the
  gateway never gave names what was not done, WHAT (`cron not turned off'),
  or, where it may still be, WORDS."
  [what words why]
  (cond (= why gw/no-answer-yet) (string words " " why)
        (gw/unheard? why) (string what ": " why)
        why))

(defn say-lost
  "MODEL is connected again: say which commands typed got no answer before
  the connection was lost (what they said then went with it), and where
  their lines are.  True when there were any."
  [model]
  (when-let [lines (model :lost-lines)]
    (put model :lost-lines nil)
    (composer/show-status model
                          (string "No answer to " (string/join (map util/first-line lines) ", ") " before the connection was lost: "
                                  (cond (> (length lines) 1) (string "they are kept in history " (history/up-hint model))
                                        (= (lines 0) (string/trim (editor/value (model :editor)))) "it is back in the composer"
                                        (string "it is kept in history " (history/up-hint model))))
                          :error-p true :wrap true)
    (prompt-stash/say-not-run model)
    true))

(defn prompt-answered
  "The gateway has answered for the prompt under way (ID, or whichever it
  is), or nothing will: its word goes."
  [model &opt id]
  (when (and (model :prompt-unanswered) (or (nil? id) (= id (model :prompt-unanswered))))
    (put model :prompt-unanswered nil)
    (composer/show-work model :prompt)))

(defn prompt-sent
  "The prompt ID was sent down MODEL's lane: past a second with no word of it
  the composer says the gateway is waited for."
  [model id]
  (prompt-answered model)
  (put model :prompt-unanswered id)
  (after-delay model prompt-shown-after
               (fn [model]
                 (when (= id (model :prompt-unanswered))
                   (composer/show-work model :prompt "Waiting for the gateway…")))))
