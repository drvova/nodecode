# cell-control.janet -- the gateway's cell commands as this shell runs them,
# and the dialog and the effects a command's answer carries.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/cell-control.lisp.  A shell runs its builtins in
# its own image and a cell's command where the cell runs: it reads the
# catalog the gateway serves (GET /api/gateway/slash; slash/set-gateway-
# commands keeps each command's session, trigger and reads) and runs one
# through POST /api/gateway/slash, as the web page does.  The answer's text
# is the notice; the effects it names are done here (the clipboard, the
# draft, a dismissal, a session opened in a new tab: tui/open-effect.janet);
# the panel it carries opens as this shell's picker, a row's value going
# into the draft at the caret, a row's run lines running at the gateway
# (Enter, Space), Esc going back to the dialog under it, read again.
#
# The gateway answers off the loop here (api-call), so a gesture's answer,
# and the dialog a reopen reads again, land a frame later than upstream's
# blocking call; a reopen that lands over a dialog opened meanwhile gives
# way to it.  A row that asks for text (its "ask") asks in the panel's
# field rather than under the composer's own label: Enter runs its line
# with the text as a typed line, Esc puts it away, and the draft the
# composer held is never touched.

(import ../term/message :as msg)
(import ../term/width)
(import ../term/program)
(import ./editor)
(import ./keys)
(import ./composer)
(import ./dialog)
(import ./slash)
(import ./frame)
(import ./open-effect)
(import ./model :as m)
(import ../util)

(var api-call
  "(fn [model method path body then]): the control surface off the loop,
  THEN getting (model value), a refusal a table carrying :error (tui/commands
  sets it)."
  nil)


# ------------------------------------------------------------ JSON reads

(defn- jget [o path]
  (var v o)
  (each k path (set v (and (dictionary? v) (get v k))))
  v)
(defn- jstring "The string at PATH in O, or nil." [o & path] (let [v (jget o path)] (when (or (string? v) (buffer? v)) (string v))))
(defn- jtext "The non-empty string at PATH in O, or nil." [o & path]
  (let [v (jstring o ;path)] (when (and v (pos? (length v))) v)))
(defn- jbool [o & path] (= true (jget o path)))
(defn- jarray [o & path] (let [v (jget o path)] (if (indexed? v) v [])))
(defn- jobject [o & path] (let [v (jget o path)] (when (dictionary? v) v)))

# ------------------------------------------------ the gateway's cell commands

(defn command-draft
  "The composer's text when ENTRY, a slash command or nil, declares it reads
  the draft; else nil, so a command that did not ask is never sent it."
  [model entry]
  (when (and entry (index-of :draft (or (entry :reads) [])))
    (editor/value (model :editor))))

(def running-shown-after "Seconds a cell's command runs before the composer says it does." 0.5)

(defn gateway-slash-answer
  "Ask MODEL's gateway for its answer to the slash LINE (POST
  /api/gateway/slash), run in MODEL's session, DRAFT the composer's text for
  a command that reads it; THEN gets (model answer failure), FAILURE the
  refusal's words.  This shell names the effects it performs, so a command
  words its text by what will happen here.  It runs on its own fiber
  organism-side, for as long as five minutes: a prompt, a dialog's read or
  another command sent while a slow one works is not held behind it.  Not
  answered within `running-shown-after', it says `Running LINE…' as work
  under way, giving way to any answer that stands by then."
  [model line then &named draft]
  (def body @{"line" line "effects" (open-effect/shell-effect-names)})
  (when-let [sid (m/session-id model)] (put body "session_id" sid))
  (when draft (put body "draft" draft))
  (def work @{})
  (var answered false)
  (api-call model "POST" "/api/gateway/slash" body
            (fn [model v]
              (set answered true)
              (composer/show-work model work)
              (if (and (dictionary? v) (v :error))
                (then model nil (string (v :error)))
                (then model v nil)))
            :seconds 300 :detached true)
  (unless answered
    (dialog/off-loop
      model (fn [] (ev/sleep running-shown-after))
      (fn [model _]
        (unless answered
          (def standing (composer/active-status model))
          (composer/show-work model work (fn [m] (composer/titled-status m "Running " (util/first-line line) "…")))
          (when (and standing (not (standing :work))) (put model :composer-status standing)))
        nil))))

(defn- show [model text &named error-p title wrap]
  (composer/show-status model text :error-p error-p :title title :wrap wrap))

(defn answer-status
  "A cell's text ANSWER as the composer status says it: one line that opens
  on a plain word reads as the TUI's own statuses do, its first letter up
  and no full stop (`nobody is paired' -> `Nobody is paired', `No board is
  running.' -> `No board is running'); a line opening on a name
  (`channels.telegram: off'), a row of columns set apart by two spaces
  (`wake  paused  …', a job's id first) and a several-line answer stay as
  written."
  [answer]
  (def said (or (jstring answer "text") ""))
  (if (string/find "\n" (string/trim said)) said
    (let [text (util/unstopped (string/trim said))]
      (if (peg/match ~(* (some (range "az")) (+ (set ",;") (* " " (! " ")))) text) (util/capitalized text) text))))

(defn- run-cmd
  "Run CMD, a command an update answered, through MODEL's program."
  [model cmd]
  (when-let [prog (and cmd (model :program))]
    (ev/go (fn [] (when-let [m (cmd)] (program/send prog m))))))

(defn run-here
  "Run LINE in this shell, as if typed (a builtin's dialog, a row's ask)."
  [model line]
  (def [_ cmd] (frame/run-slash model line))
  (run-cmd model cmd))

(defn show-dismissed-answer
  "Keep a completed operation's acknowledgement under an untouched draft:
  held until the draft changes, like a multiline answer."
  [model answer]
  (show model (answer-status answer))
  (when-let [s (model :composer-status)] (put s :held true))
  nil)

# ------------------------------------------------ the effects an answer carries
# What only this shell can do for a cell: copy with its own clipboard
# writer, where the person sits, set its own draft, or dismiss its picker
# without changing that draft.  An effect this shell does not know is
# passed over; the answer's text is the notice either way.

(var clipboard-writer
  "(fn [model text]): put TEXT on the clipboard through MODEL's program; with
  no live program, say nothing was written."
  (fn [model text]
    (if-let [prog (model :program)]
      (ev/go (fn [] (program/send prog ((frame/copy-command text)))))
      (show model composer/selection-copy-failed-hint :error-p true))))

(defn perform-answer-effects
  "Do in MODEL's shell what ANSWER's effects ask, in order."
  [model answer]
  (def ed (model :editor))
  (each effect (jarray answer "effects")
    # A draft comes in as a paste does, each control as its Control
    # Picture, its blanks kept.
    (def draft (when-let [t (jstring effect "draft")] (keys/pictured-text t)))
    # Never the dialog's on-cancel: an answer picker uses it to reopen its parent.
    (when (jbool effect "dismiss") (dialog/dismiss-dialog model nil))
    (cond
      (jstring effect "open")
      (open-effect/perform-open-effect model (jstring effect "open") (jstring effect "prompt")
                                       (fn [model text error-p] (show model text :error-p error-p)))
      (jstring effect "clipboard") (clipboard-writer model (jstring effect "clipboard"))
      draft
      (case (or (jstring effect "how") "set")
        "set" (do (editor/reset ed) (editor/insert ed draft))
        "insert" (editor/insert ed draft)
        "append" (do (put ed :row (dec (editor/line-count ed)))
                   (editor/cursor-end ed)
                   (editor/insert ed draft))))))

(defn answer-dismisses-dialog-p
  "Whether ANSWER explicitly retires the current picker and its inherited stack."
  [answer]
  (truthy? (some |(jbool $ "dismiss") (jarray answer "effects"))))

(defn answer-sets-draft-p
  "Whether ANSWER's effects put anything in the composer."
  [answer]
  (truthy? (some |(jstring $ "draft") (jarray answer "effects"))))

# ------------------------------------------------ the dialog an answer carries
# A command's answer may carry a docked picker (cells/list-dialog): the
# shell that ran the command owns the panel, so a cell describes the list
# once and every shell paints it.

(defn dialog-rows
  "The picker rows DIALOG's JSON carries, each row's own JSON its value:
  what Enter inserts and the lines its keys run are read off it."
  [d]
  (seq [r :in (jarray d "rows")]
    (def tone (jtext r "mark_tone"))
    (dialog/picker-row :key (or (jstring r "key") "") :label (or (jstring r "label") "")
                       :detail (or (jstring r "detail") "") :suffix (or (jstring r "suffix") "")
                       :value r :mark (or (jstring r "mark") "")
                       :mark-tone (if tone (keyword tone) :muted)
                       # A table's column names: painted, never chosen.
                       :heading (jbool r "heading"))))

(defn dialog-tabs
  "The tab strip DIALOG's JSON carries, as register-picker-tabs takes it, or
  nil for a dialog with no strip."
  [d]
  (def tabs (jarray d "tabs"))
  (unless (empty? tabs)
    (seq [t :in tabs]
      (def o @{:label (or (jstring t "label") "")})
      (each k ["count" "value"]
        (def v (get t k))
        (unless (or (nil? v) (= :null v)) (put o (keyword k) v)))
      o)))

(defn dialog-picture
  "The picture DIALOG's JSON carries, as register-picker-picture takes it,
  or nil for a dialog with none."
  [d]
  (when-let [p (jobject d "picture")]
    (def palette (filter string? (jarray p "palette")))
    (def o @{:rows (filter string? (jarray p "rows")) :label (or (jstring p "label") "")})
    (unless (empty? palette) (put o :palette palette))
    (when (jbool p "beside") (put o :beside true))
    o))

(defn ask-line "The line an ask for LINE runs once TEXT is given: LINE, a blank, TEXT." [line text]
  (string line " " (string/trim (string/replace-all "\n" " " (or text "")))))

(defn ask-in-field
  "Ask for ASK's text (a row's ask as its JSON) in the panel's field: Enter
  runs its line with the text as a typed line, Esc puts it away -- back on
  PARENT's list when there is one."
  [model ask &opt parent]
  (def what (or (jtext ask "label") "Text"))
  (def line (jtext ask "line"))
  (def d (dialog/picker-dialog :title what :input-label what :input ""
                               :input-context (or (jtext ask "placeholder") "")
                               :hint (string "enter " (or (jtext ask "verb") "run") (if parent "  esc back" "  esc put away"))
                               :kind :ask))
  (put d :on-input
       (fn [model text]
         (cond
           (nil? text) (if parent (dialog/back-to model parent)
                         (do (dialog/set-dialog model nil) (show model (string what " put away"))))
           (empty? (string/trim text)) (show model (string "Type the " (string/ascii-lower what) " first, or Esc"))
           (do (dialog/set-dialog model nil)
             (when line (run-here model (ask-line line text)))))))
  (dialog/set-dialog model d)
  nil)

(var answer-gesture nil)


(var reopen-answer-dialog
  "(fn [model stack]): the answer dialog atop STACK read again (below)."
  nil)

(defn open-answer-dialog
  "Open the dialog ANSWER -- the answer to the slash LINE -- carries as
  MODEL's picker, on the row SEAT-LABEL names, else row SELECTION, over UNDER:
  the answer dialogs it was opened from, nearest first, as [line selection
  label].  HERE runs a row's line in this shell instead of at the gateway.
  TRIGGER is the composer's trigger character when it opened the command.
  An answer with no dialog opens nothing.  The dialog, or nil."
  [model answer &named line trigger under selection seat-label here]
  # The row's value is what Enter hands the composer: a command that answers
  # with a list of things to name picks one into the draft at the caret.
  # Opened by its TRIGGER, the character typed is still at the caret, and a
  # value that begins with it takes its place.  A row's run lines outrank
  # it: Enter and Space run them, and Esc -- or Enter on a row that does
  # neither -- goes back to the dialog under this one, read again.
  (when-let [d (jobject answer "dialog")]
    (def rows (dialog-rows d))
    (var picker nil)
    (defn stack []
      # This dialog atop UNDER, on the row the cursor is on: read again, the
      # row keeps the cursor wherever the list moved it.
      (def r (dialog/selected-of (dialog/picker-visible-rows picker) (picker :selection)))
      [[line (or (and r (index-of r rows)) 0) (and r (r :label))] ;(or under [])])
    (defn gesture [model value key]
      (when-let [run (jtext value "run" key)]
        (def s (stack))
        (dialog/set-dialog model nil)
        (if here (run-here model run) (answer-gesture model run s))
        true))
    (defn ask [model value]
      (when-let [a (jobject value "ask")]
        (dialog/set-dialog model nil)
        (ask-in-field model a picker)
        true))
    (set picker
         (dialog/open-picker-dialog
           model (or (jtext d "title") "Pick one") rows
           (fn [model value]
             (def text (jtext value "value"))
             (cond
               (gesture model value "enter") nil
               (ask model value) nil
               text (let [ed (model :editor)]
                      (when (and trigger (string/has-prefix? trigger text)
                                 (string/has-suffix? trigger (editor/value ed)))
                        (repeat (width/char-count trigger) (editor/handle-key ed (msg/key :backspace))))
                      (editor/insert ed text))
               (reopen-answer-dialog model under))
             nil)
           :selection (or (and seat-label (find-index |(= seat-label ($ :label)) rows))
                          (min (or selection 0) (max 0 (dec (length rows)))))
           :on-cancel (fn [model] (reopen-answer-dialog model under))
           :on-space (when (find |(jtext ($ :value) "run" "space") rows)
                       (fn [model dlg] (gesture model (dialog/picker-highlighted-value dlg) "space")))
           :searchable (jbool d "searchable")
           :search-placeholder (or (jstring d "search_placeholder") "")
           :empty-label (or (jtext d "empty_label") "Nothing to pick")
           :no-match-label (jtext d "no_match_label")
           :hint (jtext d "hint")
           :context (or (jstring d "context") "")
           :subtitle (or (jstring d "summary") "")
           :summary-tone (if-let [t (jtext d "summary_tone")] (keyword t) :muted)
           :kind :answer))
    (dialog/register-picker-tabs picker (dialog-tabs d))
    (dialog/register-picker-picture picker (dialog-picture d))
    (dialog/forget-visible-memo picker)
    # A heading is never chosen: the list opens on the first row that can
    # be, in the tab the strip opened on.
    (put picker :selection (dialog/past-headings (dialog/picker-visible-rows picker) (picker :selection) 1))
    picker))

# Open the answer dialog atop STACK -- [line selection label] entries,
# nearest first -- read again on its row; one whose line answers no dialog
# now, what it showed gone, gives way to the one under it.  An empty STACK
# opens nothing, nor does a reopen landing over a dialog opened meanwhile.
(set reopen-answer-dialog
     (fn reopen-answer-dialog [model stack]
       (when (and stack (pos? (length stack)))
         (def [line selection seat-label] (first stack))
         (def under (slice stack 1))
         (gateway-slash-answer
           model line
           (fn [model answer failed]
             (when (nil? (dialog/current model))
               (if (and (not failed) (jobject answer "dialog"))
                 (open-answer-dialog model answer :line line :under under :selection selection :seat-label seat-label)
                 (reopen-answer-dialog model under))))))))

(set answer-gesture
     (fn answer-gesture
       [model line stack]
       # Run LINE, the line a row's key names in the answer dialog atop
       # STACK, where the command ran: a dialog it answers opens over STACK;
       # else what it says is the notice and STACK is read again -- unless
       # the answer set the draft (the composer is where the person goes
       # next) or dismissed the picker (a new dialog with it opens as a new
       # root).  A command that reads the draft is handed it.
       (def entry (when-let [[name] (slash/parse-slash-input line)] (slash/find-gateway-command name)))
       (gateway-slash-answer
         model line
         (fn [model answer failed]
           (unless failed (perform-answer-effects model answer))
           (if (and (not failed) (jobject answer "dialog"))
             (open-answer-dialog model answer :line line
                                 :under (unless (answer-dismisses-dialog-p answer) stack))
             (do
               (if (and (not failed) (answer-dismisses-dialog-p answer))
                 (show-dismissed-answer model answer)
                 # A cell's answer, like a built-in note, ends on what to
                 # do: it wraps on a narrow window rather than lose that.
                 (show model (if failed (string line " failed: " failed) (answer-status answer))
                       :error-p (truthy? failed) :wrap true))
               (unless (and (not failed) (or (answer-sets-draft-p answer) (answer-dismisses-dialog-p answer)))
                 (reopen-answer-dialog model stack)))))
         :draft (command-draft model entry))))

(def kept-answer-seconds
  "How long an answer that came over a draft waits for its line to be run
  again; a later run asks anew."
  600)

(defn- keep-answer
  "Keep the answer to LINE, asked in SID, that would have opened over what
  was typed or opened meanwhile, and say so: OPEN, (fn [model]), shows it
  once LINE is run again."
  [model sid line open]
  (put-in model [:kept-answers [sid line]] {:open open :at (os/clock :monotonic)})
  (composer/show-status model (fn [m] (composer/titled-status m "" (util/first-line line) " is done: run it again to read it")) :stays true))

(defn- take-kept-answer "The OPEN of the answer kept for LINE in SID, forgotten here; nil for none." [model sid line]
  (when-let [kept (get-in model [:kept-answers [sid line]])]
    (put-in model [:kept-answers [sid line]] nil)
    (when (< (- (os/clock :monotonic) (kept :at)) kept-answer-seconds) (kept :open))))

(defn run-gateway-command
  "Run ENTRY, a cell's command MODEL's gateway serves, with its verbatim
  argument tail ARGS: the answer's effects done, then the panel it carries
  opened, or its text the notice (the Answer picker titled /NAME ARGS when
  tall).  An answer that finds the user at something begun since -- a draft,
  a dialog -- takes neither the keys nor the draft: it stands under them,
  or, a panel or too tall for that, is kept until the line is run again
  (keep-answer).  TRIGGER when the composer's trigger character opened it; TYPED
  the command word as typed, a refused line put back as it was."
  [model entry args &named trigger typed]
  (def name (entry :name))
  (defn line-of [word] (string "/" word (if (empty? (or args "")) "" (string " " args))))
  (def line (line-of name))
  (def sid (m/session-id model))
  (def [draft-then dialog-then] [(editor/value (model :editor)) (dialog/current model)])
  (defn busy? [model]
    (def draft (editor/value (model :editor)))
    (or (and (not= draft draft-then) (not (util/blank? draft)))
        (and (dialog/current model) (not= (dialog/current model) dialog-then))))
  (if-let [open (take-kept-answer model sid line)]
    (open model)
    (gateway-slash-answer
      model line
      (fn [model answer failed]
        (def busy (truthy? (busy? model)))
        (if failed
          # A refusal reads as a channel room says it, the line kept to fix;
          # one that names its command already (`/threads takes no
          # argument; ...') is a sentence of its own, the name typed in
          # lower case, as the usage line writes it.
          (composer/refuse-line model (line-of (or typed name))
                                (if (string/has-prefix? (string "/" name " ") failed)
                                  (string "/" (string/ascii-lower (or typed name)) (string/slice failed (inc (length name))))
                                  (string "/" name ": " failed))
                                :stays busy)
          (let [said (answer-status answer)
                open (fn [model]
                       (perform-answer-effects model answer)
                       (cond (jobject answer "dialog") (open-answer-dialog model answer :line line :trigger trigger)
                             (answer-dismisses-dialog-p answer) (show-dismissed-answer model answer)
                             (show model said :title line :wrap true)))]
            (cond (not busy) (open model)
                  (or (jobject answer "dialog") (answer-sets-draft-p answer)
                      (and (string/find "\n" said) (not (composer/status-fits? model said))))
                  (keep-answer model sid line open)
                  (do (perform-answer-effects model answer)
                    (composer/say-late model said))))))
      :draft (command-draft model entry)))
  nil)

(defn composer-trigger-command
  "The cell command whose trigger the key K just typed as the draft's first
  character, or nil: only as the whole draft so far -- anywhere later the
  character is text."
  [model k]
  (def typed (let [t (k :text)] (if (and t (pos? (length t))) t (k :code))))
  (when (and (bytes? typed) (= (string typed) (editor/value (model :editor))))
    (find |(= (string typed) ($ :trigger)) slash/gateway-commands)))
