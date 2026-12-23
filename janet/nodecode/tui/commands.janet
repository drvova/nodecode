# commands.janet -- what a slash command does in the full-screen TUI: the
# catalog's dispatch, the bare dialogs each command answers typed alone
# (help, sessions, rename, export, tree, history, changes, themes, details,
# think, evict, status, usage, account, privacy, snapshots, gateway; /fork,
# /context, /btw, /doctor, /backup, /profile, /web, /import, /gc and /execs are
# tui/home-commands.janet's), the cell commands the gateway serves, and the
# `?`, Ctrl+R and Ctrl+S chords.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/ (dispatch.lisp's execute-slash-command and the
# per-command ops, bare.lisp's typed-alone dialogs, headless.lisp's /export)
# and history.lisp's help and prompt-history dialogs.  The `!' local command
# (local-command.lisp) is tui/local-command.janet's; a cell command's answer
# -- its effects and the dialog it carries -- tui/cell-control.janet's
# (cell-control.lisp, open-effect.lisp); /tree, the checkpoints picker,
# tui/tree.janet's (tree.lisp).
# Every dialog stands on tui/dialog.janet; what waits on the organism runs
# off the loop (dialog/off-loop) through the gateway lane: a command, or
# the control surface (the admin "api" op, /api/gateway/...).  A command
# with no dialog here -- /add, /remove, /rollback, /resume, /answer and the
# rest of the line shell's -- runs through the line shell's handlers
# (m/slash-fallback), its words shown in the composer status or, when tall,
# in the Answer picker.
#
# Narrowed, said here: /sessions folds forks under their sessions, as
# upstream does, but has no tab of this folder against all; /status composes
# what the Janet organism reports (version, cells, tasks, the target,
# today's usage) without upstream's attention ranking.

(import ../util)
(import ../verbs)
(import ../import/worlds)
(import ../paths)
(import ../json)
(import ../client)
(import ../images)
(import ../provider)
(import ../side)
(import ../term/message :as msg)
(import ./theme)
(import /nodecode/ui/text)
(import /nodecode/ui/list)
(import ./themes)
(import ./keys)
(import ./model :as m)
(import ./editor)
(import ./history)
(import ./composer)
(import ./prompt-stash)
(import ./exit-guard)
(import ./connection)
(import ./dialog)
(import ./waiting)
(import ./slash)
(import ./frame)
(import ./format)
(import ./gateway :as gw)
(import ./transcript/layout :as lay)
(import ./transcript/ingest :as ig)
(import ./transcript/markdown :as md)
(import ./mouse)
(import ./models)
(import ./setup)
(import ./channel-setup)
(import ../channel-setup :as cs)
(import ./account-login)
(import ./account-meter)
(import ./usage-dialog)
(import ../usage)
(import ./cells-sheet)
(import ./cell-panels)
(import ./settings-sheet)
(import ./home-commands :as home)
(import ./gc-report)
(import ./paint)
(import ./cell-control)
(import ./tree)
(import ./questions)

(def seg lay/seg)
(def row dialog/picker-row)

(var- typed-name
  "The command word as the operator typed it (an alias, say), while its
  handler runs: a refusal names it and puts it back, not the catalog's."
  nil)

(defn- typed-line
  "The line /NAME ARGS as the operator typed it, the alias they used kept.
  Read it while the handler runs, not in a later callback: by then the
  command word typed is forgotten."
  [name args]
  (string "/" (or typed-name name) " " args))

(defn- said-name
  "The command word as a refusal names it: the word typed (an alias stays
  the alias), in lower case as the usage line writes it -- `/MODEL zz' is
  told `/model alone lists them'."
  [name]
  (string/ascii-lower (or typed-name name)))

(defn- help-lead-line
  "The words a usage answer puts back after the command word: those before
  the help word (slash/help-lead), a blank after any."
  [args]
  (def lead (slash/help-lead args))
  (if (empty? lead) "" (string lead " ")))

(defn- refuse-args
  "Say NAME's REFUSAL and put the line back as typed, to fix; INFO, a
  usage asked for, as refuse-line's."
  [model name args refusal &named info]
  (composer/refuse-line model (typed-line name args) refusal :info info))

# ------------------------------------------------------------- the organism

(varfn lane-call
  "Send CMD down MODEL's gateway lane off the loop; THEN gets (model result).
  Asked by a command the person typed, the wait is said (tui/waiting)."
  [model cmd then &opt seconds]
  (def lane (model :client))
  # Named now: by the time it runs the lane may be on another session.
  (def cmd (merge {"session_id" (m/session-id model)} cmd))
  (waiting/follow model (model :typed-line) then
                  (fn [then]
                    (dialog/off-loop model
                                     (fn [] (if lane (gw/await-command lane cmd seconds)
                                              @{"status" "rejected" "message" "not connected"}))
                                     then))))

(defn api-value
  "The decoded answer of an admin api RESULT, or raises its refusal."
  [r]
  (cond (dialog/off-loop-failure r) (error (dialog/off-loop-failure r))
        (= "accepted" (r "status")) (json/decode (get-in r ["response" "value"] "null"))
        (error (string (r "message")))))

(varfn api-call
  "METHOD PATH BODY on the organism's control surface off the loop; THEN
  gets (model value) with VALUE the decoded answer, or a table carrying
  :error on a refusal.  :seconds is how long to wait (30)."
  [model method path body then &named seconds]
  # The body also as JSON text: its null members (a setting cleared) live
  # through the lane only so.
  (lane-call model {"type" "admin" "op" "api" "args" [method path body (if (nil? body) :null (json/encode body))]}
             (fn [model r]
               (def [ok v] (try [true (api-value r)] ([e] [false e])))
               (then model (if ok (if (and (dictionary? v) (v "error"))
                                    @{:error (or (get-in v ["error" "message"]) (string/format "%j" (v "error")))}
                                    v)
                             @{:error (string v)})))
             seconds))

(varfn admin-call
  "The admin OP with ARGS off the loop; THEN gets (model text error-p)."
  [model op args then]
  (lane-call model {"type" "admin" "op" op "args" args}
             (fn [model r]
               (if-let [f (dialog/off-loop-failure r)] (then model f true)
                 (then model (string (or (get-in r ["response" "value"]) (r "message") "")) (= "rejected" (r "status")))))
             300))


(defn show
  "A command's answer TEXT: the composer status, the Answer picker titled
  TITLE when it is too tall there; WRAP, OF, STAYS, and TEXT a function
  of the model, as composer/show-status's."
  [model text &named error-p title held wrap of stays]
  (def t (if (function? text) text (string/trimr (string (or text "")))))
  (unless (= "" t) (composer/show-status model t :error-p error-p :title title :held held :wrap wrap :of of :stays stays))
  nil)

# -------------------------------------------------------------- /help, `?`

(defn help-dialog-rows
  "Every slash command (the gateway's cell commands too), then every keybind
  action with its resolved chords."
  [model]
  [;(seq [e :in [;slash/slash-catalog ;slash/gateway-commands]]
      (row :label (slash/command-label e) :value (slash/command-label e)
           # The one-line description shows; the longer help words a search still finds.
           # The aliases too: "effort" finds /think, as the slash menu does.
           :detail (e :description)
           # Its usage line whole, then its longer help, read on Right:
           # a description cut on a narrow window is read there.
           :help (or (e :help-detail) "")
           # A command that runs only with words (/btw QUESTION) is typed, not run.
           :type-first (slash/words-required? e)
           :usage (slash/usage-text (e :name))
           # Its other names and its key, as the slash menu shows them.
           :also (let [aliases (or (e :aliases) [])
                       key (composer/suggestion-hotkey model {:entry e})]
                   (string/join [;(if (empty? aliases) [] [(string "Also " (string/join (map |(string "/" $) aliases) ", "))])
                                 ;(if key [(string (if (empty? aliases) "Press " "press ") key)] [])]
                                " · "))
           :search (string/join [(or (e :help-detail) "") ;(map |(string "/" $) (or (e :aliases) []))] " ")
           :names [(e :name) ;(or (e :aliases) [])]))
   ;(seq [[action words] :in keys/keybind-actions]
      (let [chords (keys/keybind-chords-label (model :keymap) action)
            # The key column holds one chord, so the descriptions stay in
            # one column; the others are named after the words.
            [lead & more] (if chords (string/split " / " chords) [nil])
            # Ctrl+D quits on an empty prompt only: over a draft it deletes.
            empty-only (and (= action :quit) chords (find |(= "Ctrl+D" $) (string/split " / " chords)))
            others (and empty-only (filter |(not= "Ctrl+D" $) (string/split " / " chords)))
            how (cond (nil? chords) (string words ": no key is bound to it")
                      (not empty-only) (string "Press " chords ": " words)
                      (empty? others) (string "Press Ctrl+D on an empty prompt: " words " (over a draft it deletes)")
                      (string "Press " (string/join others " / ") ": " words
                              ". Ctrl+D also quits on an empty prompt (over a draft it deletes)"))]
        (row :label (or lead "unbound")
             :detail (if (empty? more) words
                       (string words " · also " (string/join more ", ")
                               (if (and empty-only (find |(= "Ctrl+D" $) more)) " (empty prompt)" "")))
             :search (or chords "")
             # Enter or Right reads it whole, as a command's longer help.
             :value {:key-help how} :help how)))
   # Esc is no keymap action (it cannot be rebound), yet a search for it finds it.
   (let [how "Press Esc: close a menu or dialog, else stop the turn"]
     (row :label "Esc" :detail "Close a menu or dialog, else stop the turn" :value {:key-help how} :help how))])

(defn- run-from-help
  "Enter on /help's command LINE: it runs as if typed, but one that runs
  only with words (/btw QUESTION) is put in the composer, its usage words
  ghosted after it, for them to be typed."
  [model line]
  (if (slash/words-required? (slash/find-command (string/slice line 1)))
    (let [ed (model :editor)
          draft (string/trim (editor/value ed))]
      # A draft it replaces is kept in the history, not lost.
      (unless (empty? draft)
        (history/note-cleared-draft model (composer/expand-composer-pastes model (editor/value ed))))
      (history/replace-composer-text model (string line " ")))
    (cell-control/run-here model line)))

(defn- help-enter-word "The footer's word for Enter on /help row R." [r]
  (if (get r :type-first) "type it" "run"))

(defn- open-command-help
  "Right on /help's row R: the command's usage line, its other names and
  key, then its longer help (a key's words alone) a row a sentence, each
  wrapped at the panel's width on every paint (a resize wraps them again),
  Enter running the command as the list's Enter does (its Esc closes, not
  back to Help), Esc or Left back on
  its row in HELP."
  [model help r]
  (def usage (if (r :usage) [(row :label (r :usage) :tone :muted :wrap true)] []))
  (def also (if (empty? (or (r :also) "")) [] [(row :label (r :also) :tone :muted :wrap true)]))
  (def lines (seq [para :in (string/split ". " (r :help))
                   :let [para (string/trimr para ".")]
                   :when (not (empty? para))]
               (row :label (string para ".") :wrap true)))
  (def back (fn [model] (dialog/back-to model help)))
  (def command (when (string? (r :value)) (r :value)))
  (dialog/come-back-to model help)
  (dialog/open-picker-dialog model (r :label) [;usage ;also ;lines]
                             # The command runs as from the list: Help is done, so the
                             # way back to it is dropped, and the command's own Esc closes.
                             (when command (fn [model _]
                                             (put model :return-to (get (help :way-back) 0))
                                             (run-from-help model command)
                                             nil))
                             :on-cancel back
                             # Left goes back as Esc does, as /settings' details page does.
                             :on-arrow (fn [model dialog code] (when (= code :left) (back model) true))
                             :hint (if command (string "enter " (help-enter-word r) "  esc/← back  ↑↓ scroll") "esc/← back  ↑↓ scroll"))
  nil)

(defn- help-search
  "The /help ROWS SEARCH answers: the commands whose name or alias starts
  with it (a leading / or not) first, then the rest as any picker ranks them.  A row found by an
  alias names it, as the slash menu does: `/clear (/new)'.  The name of a
  command whose cell does not run heads them with a row saying so."
  [rows search]
  (def q (string/ascii-lower (string/triml (string/trim search) "/")))
  # Each alias a field of its own, so `/quit' typed finds /exit.
  (def fields |(when-let [f (dialog/picker-search-fields $)]
                 [;f ;(map |(string "/" $) (drop 1 (or ($ :names) [])))]))
  (def found (seq [r :in (list/rank rows search fields)]
               (def name (and (pos? (length q)) (find |(string/has-prefix? q $) (or (r :names) []))))
               [name (if (and name (not= name (first (r :names))))
                       (merge r {:label (string (r :label) " (/" name ")")})
                       r)]))
  (def unrun (when (and (pos? (length q)) (not (slash/find-command q))) (slash/unrun-text q)))
  [;(if unrun
      (let [name (string "/" q)]
        [(row :label name :detail (string/slice unrun (inc (length name))) :uncounted true
              :value {:key-help unrun} :help unrun)])
      [])
   ;(seq [[name r] :in found :when name] r) ;(seq [[name r] :in found :unless name] r)])

(defn open-help-dialog "The keyboard help dialog: `?` and /help." [model]
  (def rows (help-dialog-rows model))
  (var d nil)
  # Right on a row reads its longer help, a sentence a row, wrapped.
  (defn more [model v]
    (if-let [r (find |(and (= v ($ :value)) ($ :help)) (dialog/picker-visible-rows d))]
      (open-command-help model d r)
      # A key, or a command with nothing more to say: the list stays.
      (dialog/set-dialog model d))
    nil)
  # Enter on a command runs it, as if typed; on a key's row it reads how to
  # press it, as Right does: a one-row status cut the sentence short.
  (dialog/open-picker-dialog model (string "Shortcuts (" (length rows) ")") rows
                             (fn [model line]
                               (cond (string? line) (run-from-help model line)
                                     (dictionary? line) (more model line))
                               nil)
                             :searchable true :search-placeholder "Type to search shortcuts…"
                             :search-filter help-search
                             :empty-label "No shortcuts"
                             # A click picks a row; a command runs on Enter or a second click.
                             # A three-key chord does not narrow every description.
                             :label-column :most
                             # A command's row runs it; a key's row says how to press it.
                             :hint-for (fn [d]
                                         (string (if (dictionary? (dialog/picker-highlighted-value d)) "enter/→ read"
                                                   (string "enter " (help-enter-word (dialog/picker-highlighted-row d))
                                                           (if (get (dialog/picker-highlighted-row d) :help) "  → more" "")))
                                                 "  esc close  ↑↓ navigate")))
  (set d (dialog/current model))
  (put d :on-detail more)
  nil)

# ------------------------------------------------------- /history, Ctrl+R

(defn open-prompt-history-dialog "The prompts this shell submitted, newest first, each once: Enter puts one in the composer." [model]
  (history/ensure-composer-history model)
  # One row a prompt, where it was last sent: Up in the composer still walks every send.
  (def seen @{})
  # The line that opened this list is no prompt to pick again.
  (def prompts (filter |(unless (or (seen $) (= "/history" (string/trim $))) (put seen $ true)) (model :prompt-history)))
  (dialog/open-picker-dialog
    model (string "History (" (length prompts) ")")
    (seq [p :in prompts] (row :label (string/replace-all "\n" " ⏎ " p) :value p))
    (fn [model text]
      # A draft the pick replaces is kept, first in this list, not lost.
      (def draft (string/trim (editor/value (model :editor))))
      (def kept (and (not (empty? draft)) (not= draft (string/trim text))))
      (when kept (history/note-cleared-draft model (composer/expand-composer-pastes model (editor/value (model :editor)))))
      (history/replace-composer-text model text)
      (history/reset-history-navigation model)
      (when kept (show model "Your draft is kept: ctrl+r lists it first" :held true))
      nil)
    :kind :prompt-history :searchable true :search-placeholder "Type to search prompts…"
    :empty-label "No prompts submitted yet"
    :hint "enter to composer  esc/ctrl+r close  ↑↓ navigate")
  nil)

# ---------------------------------------------------- /sessions, Ctrl+S

(defn switch-to
  "Switch MODEL to SESSION-ID, then run SAY (fn [model]), the status the
  move gives and the name the header shows.  A fork no prompt was sent in
  is dropped by leaving it, so every way out says that over SAY's status.
  A draft typed in it has no session to wait in: it goes to the composer's
  history (Up), as a cleared one does.  So is a session named with /rename
  before its first prompt and left with no draft to wait in it: the rename
  said its name is kept once a prompt is sent, so leaving says it was not.
  A draft typed since a move here was asked for (tui/prompt-stash) goes
  along instead."
  [model sid &opt say]
  (prompt-stash/leave-other-move model sid)
  (def along (prompt-stash/goes-along? model))
  (def standby (model :standby-fork))
  (def dropped (and standby (= (m/session-id model) (standby "id")) (not= sid (standby "id"))))
  (def ed (model :editor))
  (def here (m/session-id model))
  (def unsent-name (and (not dropped) (not= sid here) (= here (model :name-pending)) (paint/home-screen? model)
                        (or along (editor/empty-editor? ed)) (format/text? (model :session-title))))
  (def drafted (and dropped (not along) (not (util/blank? (editor/value ed)))))
  (when drafted
    (history/note-cleared-draft model (composer/expand-composer-pastes model (editor/value ed)))
    (editor/reset ed)
    (put model :pastes @[]))
  (def [_ cmd] (frame/switch-session model sid))
  (when cmd (ev/go (fn [] (cmd))))
  # Named with /rename, it is said by that name, which gives way to what
  # became of it.
  (defn left [tail]
    (if-let [t (and dropped (standby "title"))]
      |(composer/titled-status $ "Left the unsent fork “" t (string "”" tail) (string "Left the unsent fork" tail))
      (string "Left the unsent fork" tail)))
  # SAY still runs when the fork was dropped, for the name it gives the
  # header; what became of the fork is said over its status.
  (when say (say model))
  (cond drafted (show model (left ": your draft is kept in history (↑)") :wrap true)
        dropped (show model (left ": nothing was kept") :wrap true)
        unsent-name (show model |(composer/titled-status $ "Left “" unsent-name "”: nothing was kept"
                                                         "Left the empty session: nothing was kept")
                          :wrap true))
  (prompt-stash/say-not-run model)
  nil)

(defn- named-text
  "The status a rename says: the new title, then NOTES and KEPT (a note
  said last: a fork's name is lost unless a prompt is sent).  The notes are
  always said, and so is the name, wrapping to a second row: a wider window
  never shows less of it.  Only a line past two rows cuts the name, once at
  a word with an … to the status row's room, keeping its start, the part
  the header shows and the user knows it by, while 24 columns of it (or all
  of it, shorter) still fit beside the notes; short of that it is said
  whole rather than cut to a few words.  CLEARED, the name was saved empty:
  TITLE is the name the session goes by now."
  [model title &opt notes kept cleared]
  (def [lead close] (if cleared ["Name cleared: now “" "”"] ["Named: " ""]))
  (def tail (string close ;(or notes []) (or kept "")))
  (def width (composer/status-width model))
  (def room (- width (text/display-width lead) (text/display-width tail)))
  (def whole (string lead title tail))
  (cond
    (not (and (string? title) (pos? (length (string/trim title)))))
    "Name cleared: the first prompt's line names the session"
    (or (<= (length (composer/status-text-lines whole width)) 2) (< room (min 24 (text/display-width title))))
    whole
    (composer/titled-status model lead title tail)))

(defn- label-session
  "MODEL's header says TITLE while its open session has no name of its own:
  what the gateway or the sessions list names it by (its first prompt, or
  `Fork of' its parent)."
  [model title]
  (put model :session-label (util/first-line (string/trim title))))

(defn- name-session
  "Name SID TEXT, cut at a word to 64 characters, and say the name now in
  effect, the cut and a fork's wait included.  REFUSE takes the gateway's
  refusal (else said as one); LANDS runs (fn [model]) as the name lands,
  before it is said; AFTER runs with the name once named."
  [model sid text &named refuse lands after]
  (when-let [why (format/unseen-name text)]
    (if refuse (refuse why) (show model (util/capitalized why) :error-p true))
    (break))
  (def [title cut] (format/session-name text))
  (def cut-note (case cut
                  :word " · cut at a word (64-character limit)"
                  :chars " · cut to 64 characters"
                  ""))
  # The name the open session goes by already: said so, and nothing sent.
  # A longer name whose cut is that name says the cut, or the typed name
  # would seem ignored.  With a rename of it not answered yet, the name now
  # is not the one it is about to have: sent after it.
  (unless (model :names-asked) (put model :names-asked @{}))
  (def asked (model :names-asked))
  (def already (and (= sid (m/session-id model)) (not (util/blank? title)) (= title (model :session-title))
                    (nil? (asked sid))))
  (unless already (put asked sid (inc (get asked sid 0))))
  (if already
    (do (when lands (lands model))
      (show model (string "Already named “" title "”" cut-note (if (m/unsent-fork? model) " · kept once you send a prompt" "")) :wrap true)
      (when after (after model title)))
    (api-call model "POST" (string "/api/gateway/sessions/" sid "/title") {"title" title}
              (fn [model v]
                (put asked sid (when (> (asked sid) 1) (dec (asked sid))))
                (if (v :error) (if refuse (refuse (v :error)) (show model (v :error) :error-p true))
                  (do (def cleared (util/blank? title))
                      (when lands (lands model))
                      (when (= sid (m/session-id model))
                        (put model :session-title (unless cleared (v "title")))
                        (when-let [t (and cleared (format/text? (v "title")))] (label-session model t))
                        # Kept once a prompt is sent: leaving before that says it was not.
                        (put model :name-pending (when (v "pending") sid)))
                    # A fork not yet sent is listed from the shell's own row: it takes the name too.
                    (when (= sid (get (model :standby-fork) "id"))
                      (put model :standby-fork (put (merge (model :standby-fork)) "title" (unless cleared (v "title"))))
                      # Stored already (a /context or /btw asked in it), the name lists it: kept.
                      (unless (v "pending") (m/keep-unsent-fork model :named-only)))
                    # The parent of the fork in view, kept or standing by: the
                    # fork's line, and its header while no prompt of its own
                    # names it, say the parent's new name, as the list does.  Cleared, the parent goes by
                    # its first prompt, the fork's first row.
                    (def parent (or (format/text? (v "title")) (paint/session-display-title @{:state (model :state)} nil)))
                    (when (and (m/named-by-parent? model)
                               (index-of sid [(get (model :standby-fork) "parent_id") (get (model :replay-fork) :parent)]))
                      (label-session model (home/fork-label parent)))
                    (ig/retitle-fork-point (model :state) sid parent)
                    (composer/say-late model |(named-text $ (v "title")
                                            # Least needed first: the cut gives way before the shared name.
                                            [;(if cut [cut-note] [])
                                             ;(if (v "same_name") [" · another session has this name"] [])]
                                            (if (v "pending") " · kept once you send a prompt")
                                            cleared))
                    (when after (after model (v "title")))))))))

(defn rename-session
  "Ask for SID's new name in DIALOG's field (pre-filled with CURRENT), then
  name it; AFTER runs with the new name once named, and with nil when the
  rename is cancelled (Esc) -- the list it came from takes the screen back.
  A CURRENT that is only PROMPT's line -- the session's first prompt, which
  names a session given no name -- is no name to type onto: the field opens
  empty, which names it the same.  DERIVED is the `Fork of …' name a fork
  with no prompt of its own goes by, named or not, the name an empty field
  leaves it: pre-filled to edit when it has no other, but saved unchanged
  it would freeze (and cut) that name -- nothing is saved, and a fork
  named otherwise has its name cleared.  An empty field reads, muted, the
  name it leaves (the prompt's line, or DERIVED): which session is being
  renamed shows when the field opens empty.  A line typed as the command
  itself, `/rename NAME' out of habit, names it NAME, as /rename would;
  `/rename' alone opens the field again, as it would in the composer.
  The field stays open, saying that it saves, until the gateway answers: a
  refusal is read there with the name still in it, and another name
  entered there meanwhile is saved next.  Left meanwhile, only the status
  says what came of it, and AFTER does not run."
  [model sid current &opt after &named prompt derived]
  (var current (when (and (string? current)
                          (not (and (string? prompt) (= (util/one-line prompt) (util/one-line current)))))
                 current))
  # The name saved while the field stayed open for another.
  (var named nil)
  (def derived (format/text? derived))
  (def d (dialog/picker-dialog :title "Rename session" :input-label "Name" :input (or current "")
                               :input-placeholder (or derived (format/text? (util/one-line prompt)))
                               :input-context (string "One line, cut at a word past 64 characters; left empty, "
                                                      (if derived "it is named after its parent"
                                                        "the first prompt's line names it"))
                               :hint (if after "enter save  esc back" "enter save  esc cancel")))
  (defn save [model name typed]
    (dialog/dialog-input-saving d "Saving…" typed)
    (var stayed false)
    (var more nil)
    (name-session model sid name
                  :refuse (fn [why]
                            (def more (dialog/dialog-input-saving d nil))
                            (cond (string? more) ((d :on-input) model more)
                                  (= d (dialog/current model)) (dialog/dialog-input-refuse d (util/capitalized why))
                                  (composer/say-late model (string "Not named “" name "”: " why) :error-p true)))
                  :lands (fn [model]
                           (set more (dialog/dialog-input-saving d nil))
                           (set stayed (= d (dialog/current model)))
                           (when (and stayed (not more)) (dialog/set-dialog model nil)))
                  :after (fn [model title]
                           (set current title)
                           (set named title)
                           (cond (string? more) ((d :on-input) model more)
                                 more nil
                                 (and after stayed) (after model title)))))
  (put d :on-input
       (fn [model text]
         (when (and text (dialog/dialog-input-later d text)) (break nil))
         # `/rename' alone, as typed in the composer, opens the field: it
         # opens again as it was, rather than read as an empty name.
         (def typed text)
         (def cmd (when-let [[name args] (and text (slash/parse-slash-input text))]
                    (when (= "rename" (get (slash/find-command name) :name)) args)))
         (def text (if cmd (util/unquoted cmd) text))
         (def unchanged (and text derived (= (util/one-line text) (util/one-line derived))))
         (def saves (and text (not= cmd "") (not (and unchanged (or (nil? current) (= current derived))))))
         (unless (or saves (not= d (dialog/current model))) (dialog/set-dialog model nil))
         (cond
           (nil? text) (when after (after model named))
           (= cmd "") (rename-session model sid current after :prompt prompt :derived derived)
           (not saves)
           (do (show model |(composer/titled-status $ "Name unchanged: it goes by “" derived "” until you name it" "Name unchanged"))
             (when after (after model nil)))
           (save model (if unchanged "" text) typed))))
  (dialog/set-dialog model d)
  nil)

(defn- folder-parts [path]
  (filter |(not (empty? $)) (string/split "/" (util/home-abbreviated (or path "")))))

(defn short-folder
  "PATH as a session row names it: ~ for the home, and past WIDTH columns
  (32 unless said) its last folders under …/, the end that tells two
  folders apart.  When its last SHARED folders end another folder listed
  too, the one before them is what tells the two apart: kept, as
  …/one/…/last (…/one/… when FORM is :short, or when the room holds no
  more), where the end alone would not reach it, and "" when not even
  …/one/… fits: the shared end alone would read the same as the other
  folder's.  FORM :elided gives …/one/…/last where the end alone would
  reach the folder too, so every row reads in one form."
  [path &opt width shared form]
  # The room it is given, down to the six columns a folder's name needs
  # (session-tree-rows leaves out a folder with less): a wider floor ran
  # past the column, which cut it to a lone `…'.
  (def width (max 6 (or width 32)))
  (def p (util/home-abbreviated (or path "")))
  (if (<= (length p) width) p
    (let [parts (filter |(not (empty? $)) (string/split "/" p))]
      (var tail (last parts))
      (var i (- (length parts) 2))
      (while (and (>= i 0) (<= (+ (length (parts i)) 1 (length tail)) (- width 2)))
        (set tail (string (parts i) "/" tail))
        (-- i))
      (def telling (- (length parts) (or shared 0) 1))
      # Where the end alone does not reach the folder that tells it apart,
      # that folder is kept and the shared end gives way: …/one/…/last,
      # else …/one/… when the room holds no more.
      (def reached (<= telling i))
      (if (and (pos? (or shared 0)) (>= telling 0) (or reached (and (= form :elided) (>= shared 2))))
        (or (find |(<= (text/display-width $) width)
                  [;(if (and (>= shared 2) (not= form :short)) [(string "…/" (parts telling) "/…/" (last parts))] [])
                   ;(if reached [(string "…/" (parts telling) "/…")] [])])
            (if reached "" (string "…/" tail)))
        (string "…/" tail)))))

(defn- tree-row-label
  "A sessions row's label: NAME indented to DEPTH, after ARROW, the fold
  mark (`▾ ' its forks shown, `▸ ' folded, \"\" none to fold).  Of a label
  ROOM columns wide the name keeps a dozen: a fork too deep for its indent
  stands with the others past that depth, its depth said (`⋯14 ')."
  [depth arrow name &opt room]
  (def mark (string "⋯" depth " "))
  (def lead (if (or (nil? room) (<= (+ (* 2 depth) 2) (- room 12))) (string/repeat "  " depth)
              (string (string/repeat " " (max 0 (- room 12 2 (text/display-width mark)))) mark)))
  (string lead arrow name))

(defn- session-fork-name
  "A fork E with no prompt of its own yet, named as the header names it:
  `Fork of' its parent's name, the parent read from BY-ID (the sessions
  directory by id) and named the same way when it is such a fork itself;
  nil when the session they come off has no name either."
  [by-id e]
  (when-let [p (by-id (e "parent_id"))]
    (def named (or (find |(and (string? $) (pos? (length (string/trim $)))) [(p "title") (p "prompt")])
                   (session-fork-name by-id p)))
    (when named (string "Fork of " (util/first-line (string/trim named))))))

(defn- session-row-name
  "The name session E's row in the sessions list goes by: its title, else
  its first prompt, else the draft waiting in it, else a fork's `Fork of'
  its parent's name (BY-ID, the directory by id); nil for none."
  [by-id e]
  (def t (e "title"))
  (def p (e "prompt"))
  (cond (and (string? t) (pos? (length t))) t
        (and (string? p) (pos? (length p))) p
        (e "draft") (string "Draft: " (e "draft"))
        (session-fork-name by-id e)))

(defn session-tree-rows
  "The sessions dialog's rows from ENTRIES, the directory in fork-tree order
  (GET /api/gateway/sessions: id, parent_id, depth, updated_at, ...): a
  session's forks drawn only while its id is in OPEN, under a heading for
  each day the top-level sessions moved on; HERE badged current, and a
  folded session holding it `current inside'.
  DETAIL-WIDTH, the columns the details get, fits every row's folder in
  what the age leaves; the turns beside it go first when short of room,
  then the forks count.
  RUNNING, a table by id, holds the sessions with a turn running: their
  rows say so in the age's place, a folded one for any fork it hides.
  LABEL-ROOM, the columns a label has, is tree-row-label's."
  [entries open here &opt now-ms detail-width running label-room]
  (def now-ms (or now-ms (* 1000 (os/time))))
  (def kids @{})
  (each e entries (when-let [p (e "parent_id")] (when (string? p) (put kids p (inc (or (kids p) 0))))))
  (def by-id (tabseq [e :in entries :when (string? (e "id"))] (e "id") e))
  (defn fork-name [e] (session-fork-name by-id e))
  (defn forks-text [n] (if n (string "  " n (if (= n 1) " fork" " forks")) ""))
  # HERE's forebears: a folded one holding it says so, its row then the
  # only mark of where the open session is.
  (def holds-here @{})
  (var up (get-in by-id [here "parent_id"]))
  (while (and (string? up) (not (holds-here up)))
    (put holds-here up true)
    (set up (get-in by-id [up "parent_id"])))
  # The rows listed, each with its entry and forks, for their details.
  (def listed @[])
  (def out @[])
  (var hide-below nil)
  (var day nil)
  (each e entries
    (def depth (or (e "depth") 0))
    (when (and hide-below (<= depth hide-below)) (set hide-below nil))
    (unless hide-below
      (def id (e "id"))
      (def n (kids id))
      (when (zero? depth)
        (when-let [ms (or (e "tree_updated_ms") (try (format/iso-8601-ms (e "updated_at")) ([_] nil)))]
          (def heading (format/day-heading ms now-ms))
          (unless (= heading day)
            (set day heading)
            (array/push out (row :label heading :heading true)))))
      (def title (or (session-row-name by-id e) "(untitled)"))
      (def arrow (cond (nil? n) "" (open id) "▾ " "▸ "))
      (def label (tree-row-label depth arrow title label-room))
      (def r (row :label label :name title
                  # The indent and fold mark are no title: a badge gives
                  # way before the title past them would be a bare "…".
                  :label-lead (- (text/display-width label) (text/display-width title))
                  :value id :title (e "title") :depth depth :forks n :where (e "working_directory")
                  # Cut where its column ends: the age column lines up, so
                  # a cut back to a word's start leaves blanks before it.
                  :cut-tight true
                  # The name a fork with no prompt on its path goes by
                  # unnamed, or once its name is cleared: `Fork of' its parent.
                  :shown (when (not (string? (e "prompt"))) (fork-name e))
                  :badge (cond (= here id) ["current" :success]
                               (and n (not (open id)) (holds-here id)) ["current inside" :success])))
      (array/push out r)
      (array/push listed [r e n])
      (when (and n (not (open id))) (set hide-below depth))))
  # Every row in one folder (the This folder tab): the folder names nothing
  # a row does not share; its length in messages says more.
  (def one-folder (>= 1 (length (distinct (map |(string/trimr (or (get-in $ [1 "working_directory"]) "") "/\\") listed)))))
  # Turns, as /export and /context count them; a gateway that sends no
  # turn count yet has its messages counted. A fork not yet sent says so:
  # it carries its parent's turns but holds none of its own.  A session
  # rewound to its start still holds the turns it left: `0 turns' is the
  # word of an empty one.
  (defn standing [e] (cond (e "unsent") "unsent" (= true (e "rewound_to_start")) "at its start"))
  (defn msgs [e] (let [t (e "turn_count") c (e "message_count")]
                   (cond (standing e) (standing e)
                         (number? t) (string t (if (= 1 t) " turn" " turns"))
                         (number? c) (string c (if (= 1 c) " msg" " msgs"))
                         "")))
  # After the folder: the turns and the forks count, or, short of room for
  # the turns, `unsent' or `at its start' alone.
  (def turns-width (max 0 ;(map |(length (msgs ($ 1))) listed)))
  (defn turns-tail [e n] (string "  " (string/format (string "%-" turns-width "s") (msgs e)) (forks-text n)))
  (defn standing-tail [e n] (string (if-let [s (standing e)] (string "  " s) "") (forks-text n)))
  # The folder gets one room on every row, so it reads the same on each
  # row it names: what the age and the widest forks count leave, or, when
  # that leaves any listed folder naming nothing, what the age leaves, the
  # forks count dropped: a wider window never shows fewer folders.
  # Each folder's last folders that end another listed folder too: the
  # cut keeps the one before them, so two folders never read the same.
  # Counted by each end the listed folders have, and each folder cut once
  # for all its rows: a search lays hundreds of rows out at every key.
  (def folders (tabseq [[_ e] :in listed :let [path (or (e "working_directory") "")]] path (folder-parts path)))
  (defn ends [parts] (seq [n :range-to [1 (length parts)]] (string/join (array/slice parts (- (length parts) n)) "/")))
  (def ending (frequencies (mapcat ends (distinct (map tuple/slice (values folders))))))
  (def shared-ends (tabseq [[path parts] :pairs folders] path (length (take-while |(> (ending $) 1) (ends parts)))))
  (def cuts @{})
  (defn folder-in [e room form]
    (def path (or (e "working_directory") ""))
    (def key [path room form])
    (or (cuts key) (put cuts key (short-folder path room (shared-ends path) form)))
    (cuts key))
  (defn room-beside [tail least]
    (def beside (- detail-width 8 2 (max 0 ;(map |(length (tail ($ 1) ($ 2))) listed))))
    (when (and (>= beside least) (all |(not= "" (folder-in ($ 1) beside nil)) listed)) beside))
  # The turns are the first to go: they stand only beside a folder with 20
  # columns, room for the end of its path.
  (def turns-room (when (and detail-width (pos? turns-width)) (room-beside turns-tail 20)))
  (def turns-shown (and (not one-folder) (pos? turns-width) (or (nil? detail-width) turns-room)))
  (def room (when detail-width
              (or turns-room (room-beside (if one-folder (fn [e n] (forks-text n)) standing-tail) 6) (- detail-width 8 2))))
  (defn folder-text [e form] (folder-in e room form))
  # Under six columns a folder is a lone "…" that names nothing; and where
  # one listed folder names nothing, the column names none, so a row
  # without one never reads as a session with no folder.
  (def no-folder (and room (or (< room 6) (some |(= "" (folder-text ($ 1) nil)) listed))))
  # One form on every row: where one folder keeps only …/one/…, the others
  # leave out their shared end too, rather than read …/one/…/last beside it;
  # where one reads …/one/…/last, the others do, not …/one/shared/last.
  (def form (when (and room (not no-folder))
              (def natural (map |(folder-text ($ 1) nil) listed))
              (cond (some |(string/has-suffix? "/…" $) natural) :short
                    (some |(string/find "/…/" $) natural) :elided)))
  # Each running session, and those above it: a folded one says it for all.
  (def holds-running @{})
  (eachk id (or running {})
    (var at id)
    (while (and (string? at) (not (holds-running at)))
      (put holds-running at true)
      (set at (get-in by-id [at "parent_id"]))))
  # The turns start at one column, past the widest folder.
  (def folder-width (when turns-shown (max 0 ;(map |(text/display-width (folder-text ($ 1) form)) listed))))
  (each [r e n] listed
    # The age first, at one width: two sessions with one title in one
    # folder differ by it, and every folder starts in one column after it.
    # The forks count follows the folder, where room is left for it.
    # A folded tree is aged by its newest member, as its day heading is:
    # a fork worked in today makes a 5-day-old root read today.
    (def folded (and n (not (open (e "id")))))
    (put r :detail (let [age (string/format "%-8s" (if (get (if folded holds-running (or running {})) (e "id")) "running"
                                                     (format/age-ago (or (and folded (e "tree_updated_ms")) (e "updated_at")))))
                         tail (cond one-folder (forks-text n) turns-shown (turns-tail e n) (standing-tail e n))
                         second (cond one-folder (string/format "%-8s" (msgs e))
                                      no-folder ""
                                      turns-shown (text/pad (folder-text e form) folder-width)
                                      (folder-text e form))
                         full (string/trimr (string age "  " second tail))]
                     # Short of room, whole columns go, never part of one: the
                     # forks, then the turns or folder, then the age.
                     (if (or (nil? detail-width) (<= (text/display-width full) detail-width)) full
                       (or (find |(<= (text/display-width $) detail-width)
                                 [(string/trimr (string age "  " second)) (string/trimr age)])
                           "")))))
  out)

(defn session-folder
  "The folder the tree of session ID (in ENTRIES, by id in BY-ID) began in:
  the working directory of the top-level session it hangs from, without a
  trailing separator, or \"\" (upstream's sessions-fold-directory).  A fork
  belongs to the folder its tree began in, so a tree is listed whole."
  [by-id id]
  (def seen @{})
  (var at id)
  (while (let [p (get-in by-id [at "parent_id"])]
           (and (string? p) (by-id p) (not (seen p))))
    (put seen at true)
    (set at (get-in by-id [at "parent_id"])))
  (string/trimr (or (get-in by-id [at "working_directory"]) "") "/\\"))

(defn sessions-folder-tabs
  "The /sessions tab strip over ENTRIES (nil while the read is out, and no
  count then): the sessions opened in HERE, the open session's folder, then every
  session.  A day's heading stands while a row under it is HERE's."
  [entries by-id here]
  [@{:label "This folder" :value here
     :count (when entries (length (filter |(= here (session-folder by-id ($ "id"))) entries)))
     :match (fn [row folder] (if (row :heading) (truthy? (index-of folder (or (row :folders) [])))
                               (= folder (row :key))))}
   @{:label "All" :value nil :count (when entries (length entries))}])

(defn sessions-fold-rows
  "session-tree-rows over ENTRIES (BY-ID their table by id), each session
  row's :key the folder its tree began in, the bucket the folder tab
  selects, and each day heading's :folders those of the rows under it.
  Given FOLDER (the This folder tab's), only the trees begun there: their
  details are worked out over the rows that tab shows.  RUNNING and
  LABEL-ROOM, as session-tree-rows'."
  [entries by-id open here &opt now-ms detail-width folder running label-room]
  (def entries (if folder (filter |(= folder (session-folder by-id ($ "id"))) entries) entries))
  (def rows (session-tree-rows entries open here now-ms detail-width running label-room))
  (var heading nil)
  (each r rows
    (if (r :heading)
      (do (set heading r) (put r :folders @[]))
      (let [folder (session-folder by-id (r :value))]
        (put r :key folder)
        (when (and heading (not (index-of folder (heading :folders))))
          (array/push (heading :folders) folder)))))
  rows)

(defn listable-sessions
  "ENTRIES less the sessions nothing was said in -- no message, no fork --
  each shell start leaves one behind, and a name alone keeps none (a
  session named before its first prompt is listed once it has one); HERE, the session open
  now, stays, and so does one holding a draft (DRAFTED, by id): left
  for another, it is where the draft waits."
  [entries here &opt drafted]
  (def parents @{})
  (each e entries (when (string? (e "parent_id")) (put parents (e "parent_id") true)))
  (filter |(or (= here ($ "id")) (parents ($ "id")) (and (string? ($ "title")) (string? ($ "parent_id")))
               (and drafted (get drafted ($ "id")))
               (pos? (or ($ "message_count") 1)))
          # A session with no prompt yet is listed by its draft, kept apart
          # from its prompt: the draft names the row, never the session.
          (map (fn [e]
                 (def d (and drafted (get drafted (e "id"))))
                 (if (and d (not (string? (e "title"))) (not (and (string? (e "prompt")) (pos? (length (e "prompt"))))))
                   (merge e {"draft" (util/first-line (string/trim (d :text)))})
                   e))
               entries)))

(defn with-standby-fork
  "ENTRIES and, while it is the session open and no prompt was sent in it,
  the fork /fork just made, marked \"unsent\": added when the gateway lists
  it not yet, and marked where it lists it empty (/context or /export
  touched it)."
  [model entries]
  (def f (model :standby-fork))
  (def sid (m/session-id model))
  (def at (and f (= sid (f "id")) (find-index |(= sid ($ "id")) entries)))
  (def f (and f (merge f {"unsent" true})))
  (cond
    (not (and f (= sid (f "id")))) entries
    at (let [e (entries at) c (or (e "message_count") (e "turn_count"))]
         (if (and (number? c) (pos? c)) entries
           (let [out (array ;entries)] (put out at (merge e {"unsent" true})) out)))
    # In the tree's order: right under its parent, a level deeper.
    (if-let [i (find-index |(= (f "parent_id") ($ "id")) entries)]
      (let [out (array ;entries)]
        (array/insert out (inc i) (merge f {"depth" (inc (or ((entries i) "depth") 0))}))
        out)
      @[f ;entries])))

(defn newest-trees-first
  "ENTRIES, the directory in fork-tree order, each top-level session's tree
  moved by the newest updated_at among its members (stable otherwise): a
  fork worked in just now brings its tree up.  Each root's
  \"tree_updated_ms\" is that time, for its day heading."
  [entries]
  (def trees @[])
  (each e entries
    (if (or (zero? (or (e "depth") 0)) (empty? trees))
      (array/push trees @[e])
      (array/push (last trees) e)))
  # A fork not yet sent was not worked in: its "just now" moves nothing.
  (defn newest [tree] (max 0 ;(map |(if ($ "unsent") 0 (or (try (format/iso-8601-ms ($ "updated_at")) ([_] nil)) 0)) tree)))
  (def keyed (seq [[i tree] :pairs trees] [(- (newest tree)) i tree]))
  (sort keyed)
  (def out @[])
  (each [n _ tree] keyed
    (def root (first tree))
    (array/push out (if (and (table? root) (pos? (- n))) (merge root {"tree_updated_ms" (- n)}) root))
    (array/concat out (array/slice tree 1)))
  out)

(def- sessions-listed "The most sessions the list reads at once, the newest." 300)

(defn- read-sessions
  "Ask for the newest sessions, the one open and the one left last with them
  however old, or, given SEARCH, for those of all there are
  that answer it best: THEN takes (model entries total), TOTAL how many
  there are to list, or how many answer (nil from a gateway that does not
  say); a refusal goes to FAILED (fn [why])."
  [model search then failed]
  (api-call model "GET" (string "/api/gateway/sessions?limit=" sessions-listed "&total=1"
                                (if search (string "&search=" (util/percent-encode search))
                                  (string "&include=" (string/join (filter identity [(m/session-id model) (model :previous-session)]) ","))))
            nil
            (fn [model v]
              (cond (indexed? v) (then model v nil)
                    (and (dictionary? v) (v :error)) (failed (v :error))
                    (then model (or (get v "sessions") @[]) (get v "total"))))))

(defn- joined-sessions
  "The sessions of READ and those of FOUND it lacks, in fork-tree order."
  [read found]
  (def known (tabseq [e :in read] (e "id") true))
  (def more (filter |(not (known ($ "id"))) found))
  (if (empty? more) read
    (seq [[e depth] :in (util/tree-order [;read ;more] |($ "id") |($ "parent_id"))]
      (merge e {"depth" depth}))))

(defn open-ancestors
  "Put in OPEN every session above SID (BY-ID the entries by id): a fork
  shown where it hangs."
  [open by-id sid]
  (var up (get-in by-id [sid "parent_id"]))
  (var hops 0)
  (while (and (string? up) (by-id up) (< (++ hops) 64))
    (put open up true)
    (set up (get-in by-id [up "parent_id"])))
  open)

(defn- say-opened
  "Say which session is open now, by TITLE (its name or first prompt, else
  nil), and have the header name it so (a fork by its own prompt).  An
  untitled one is named by its id SID, and by its folder CWD when that is
  not this shell's, when they are given."
  [model title &opt sid cwd]
  (when title (label-session model title))
  # The session's draft just put back says so, held under it; said alone,
  # the opening would take its place and, unheld, be hidden by the draft.
  (def st (model :composer-status))
  (def restored (when (and st (st :held) (not (util/blank? (composer/composer-draft model)))
                           (index-of (st :text) [prompt-stash/restored-status prompt-stash/kept-status]))
                  (st :text)))
  (def tail (if restored (string " · " (string/ascii-lower (string/slice restored 0 1)) (string/slice restored 1)) ""))
  (def untitled (when (and (nil? title) sid)
                   (string "Opened " sid " (untitled"
                           (if (and (string? cwd) (pos? (length cwd)) (not (util/same-path? cwd (m/shell-folder))))
                             (string ", in " (util/home-abbreviated cwd)) "")
                           ")" tail)))
  # One row, never wrapped: a name cut under eight columns says nothing,
  # so a narrow window says less.  Asked again of the window it is painted
  # on, so a resize cuts the name afresh at a word.
  (defn opened [model]
    (def room (composer/status-width model))
    (def name-room (- room (text/display-width (string "Opened “”" tail))))
    (cond (and title (>= name-room 8))
          (string "Opened “" (text/clip-at-word (util/first-line (string/trim title)) name-room) "”" tail)
          (and untitled (<= (text/display-width untitled) room)) untitled
          (<= (text/display-width (string "Opened the session" tail)) room) (string "Opened the session" tail)
          restored restored
          "Opened"))
  (defn say [model] (show model opened :held (truthy? restored)))
  # Said once it shows, unless another word has come meanwhile.
  (if (frame/drawn? model) (say model)
    (do (prompt-stash/say-opening model (if title (composer/titled-status model "Opening “" (util/first-line (string/trim title)) "”…" "Opening the session…")
                                          "Opening the session…"))
      (put model :when-drawn
           (fn [model]
             (def said (composer/active-status model))
             (composer/show-work model :opening)
             (when (or (nil? said) (said :work)) (say model)))))))

(defn open-sessions-dialog
  "Every session in its fork tree, newest first, under the tabs This folder
  (the sessions begun in the open session's folder, the one the footer
  names) and All: Enter switches to
  one, Right opens a session's forks and Left folds them, Tab moves
  between the tabs, F2 renames.  A session with a turn running says so,
  live while the list is open.  SEARCH (a name two sessions go by) opens
  it on All, searched for that name."
  [model &opt search]
  (def open @{})
  (var entries @[])
  (var by-id @{})
  # The newest sessions as last read, and how many there are where that is
  # more; what a search found among all of them, the search it answers and
  # how many it found (or why it could not), and the one being asked.
  (var newest @[])
  (var total nil)
  (var found @[])
  (var answered nil)
  (var asking nil)
  # The list's first read is out; an Enter pressed meanwhile waits for it.
  (var reading true)
  (var early nil)
  (def here (string/trimr (m/session-directory model) "/\\"))
  (def d (dialog/open-picker-dialog model "Sessions" @[]
                                    (fn [model sid]
                                      (def current (m/session-id model))
                                      # Say what Enter did when nothing on screen shows it.
                                      (if (= sid current)
                                        (show model "Already in this session")
                                        # Said as every other move is: which session is open now.
                                        (switch-to model sid
                                                   (fn [model]
                                                     (let [e (or (by-id sid) {})]
                                                       # A fork with no prompt of its own by the name its row shows.
                                                       (say-opened model (or (find |(and (string? $) (pos? (length (string/trim $)))) [(e "title") (e "prompt")])
                                                                             (session-fork-name by-id e)))))))
                                      # The folder it works in, for the paths its calls name.
                                      (frame/note-session-cwd model (get-in by-id [sid "working_directory"]))
                                      nil)
                                    :kind :sessions :searchable true :search-placeholder "Type to search sessions…"
                                    :empty-label "Reading sessions…"
                                    # → and ← are offered only where they fold something.
                                    :footer-hints (fn [d]
                                                    (def r (dialog/picker-highlighted-row d))
                                                    # While a search is typed the arrows move its caret.
                                                    (def fold (cond (nil? r) nil
                                                                    (pos? (length (or (d :search) ""))) nil
                                                                    (open (r :value)) ["←" "fold"]
                                                                    (r :forks) ["→" "forks"]
                                                                    (pos? (or (r :depth) 0)) ["←" "fold"]))
                                                    # Esc before the extras, folding one of them: a narrow footer cuts from the end.
                                                    [["enter" "open"] ["esc" "close"] ;(if fold [fold] []) ["tab" "folder/all"] ["f2" "rename"]])))
  # The picker opens on this folder's sessions, and Tab reaches every one.
  (dialog/register-picker-tabs d (sessions-folder-tabs nil by-id here) (if search 1 0))
  # What a search looks through of each session, by id: its name, then its
  # folder and what was asked in it (a renamed session is found by its
  # prompts), a line each -- a `1 fork' count is no match for "fork" (the
  # fork itself is).  Made once for the rows as they stand, not at every key.
  (def texts @{})
  (defn answers? [id q]
    (unless (texts id)
      (def e (or (by-id id) {}))
      (put texts id (map string/ascii-lower
                         [id (or (session-row-name by-id e) "(untitled)")
                          (string/join (filter bytes? [(e "working_directory") ;(let [p (e "prompts")] (if (indexed? p) p []))]) "\n")])))
    (truthy? (util/session-rank (string/ascii-lower q) ;(texts id))))
  (put d :search-match (fn [r q] (and (not (r :heading)) (answers? (r :value) q))))
  # What the list does not hold under the search Q, in words, or nil: the
  # sessions older than those it read are asked for (look-further), and one
  # it has not heard of is never said not to be there.
  (defn unlisted [q]
    (def [text n why] (or answered []))
    (cond (nil? total) nil
          (and (= q text) why) (string "The older sessions could not be searched: " why)
          (and (= q text) (> n sessions-listed)) (string "More than " sessions-listed " sessions match: type more to find the others")
          # All that answered `fix' were listed: so are those that answer `fix t',
          # but one whose id `mdw6' begins had no word to answer to `mdw'.
          (and text (not why) (<= n sessions-listed) (string/has-prefix? text q)
               (or (util/session-id-start text) (not (util/session-id-start q)))) nil
          "Looking through the older sessions…"))
  # A fork that matches brings the sessions it hangs from, so it never
  # stands alone under a search.
  (put d :search-filter (fn [shown q]
                          (def out @[])
                          (def kept @{})
                          (def context @{})
                          (def above @[])
                          (each r shown
                            (unless (r :heading)
                              (def depth (or (r :depth) 0))
                              (while (and (not (empty? above)) (>= (or ((last above) :depth) 0) depth)) (array/pop above))
                              (when ((d :search-match) r q)
                                (each a above (unless (kept a) (put kept a true) (put context a true) (array/push out a)))
                                (put context r nil)
                                (unless (kept r) (put kept r true) (array/push out r)))
                              (array/push above r)))
                          (put d :search-context context)
                          # Open (▾) only over a fork the search lists: a session
                          # whose forks all miss reads folded, and says so when
                          # the open session is among them, as a folded row does.
                          (def here (m/session-id model))
                          (def holds-here (open-ancestors @{} by-id here))
                          (eachp [i r] out
                            (when (r :forks)
                              (def next (get out (inc i)))
                              (def folded (not (and next (> (or (next :depth) 0) (or (r :depth) 0)))))
                              (put r :label (tree-row-label (or (r :depth) 0) (if folded "▸ " "▾ ") (r :name) (d :label-room)))
                              (unless (= here (r :value))
                                (put r :badge (when (and folded (holds-here (r :value))) ["current inside" :success])))))
                          # A session shown only for the fork under it reads muted.
                          (each r out (put r :tone (when (context r) :muted)))
                          # What was not looked through, or not listed, is said.
                          (def left (unlisted q))
                          (put d :no-match-label left)
                          (if (and left (not asking) (not (empty? out)))
                            [;out (row :label left :heading true :tone :muted)]
                            out)))
  # While a search is typed every fork is drawn, so a fork is found by its
  # title, and the match keeps tree order: a fork stays under its session.
  (defn searching? [] (not (empty? (dialog/picker-query d))))
  (var drawn-searching false)
  (defn rebuild [model]
    (set drawn-searching (searching?))
    (table/clear texts)
    (def fold (if (searching?) (tabseq [e :in entries :when (string? (e "id"))] (e "id") true) open))
    (put d :rows (sessions-fold-rows entries by-id fold (m/session-id model) nil (d :detail-width)
                                     (get-in d [:tabs (d :tab) :value])
                                     (tabseq [r :in (or (model :running-sessions) [])] (r "id") true) (d :label-room)))
    (when total
      (array/push (d :rows) (row :label (string "Older sessions are not listed: type to search all " (util/grouped total))
                                 :heading true :tone :muted :every-tab true)))
    (dialog/forget-visible-memo d))
  # Each tab's rows carry their own details: in one folder a row names its
  # length, not the folder every row shares.
  # Tab keeps the session highlighted when the other tab lists it, else
  # seats on the open one: the top row is no session Enter was aimed at.
  (put d :rows-by-tab true)
  (put d :on-tab (fn [d] (unless (empty? entries) (rebuild model))))
  (put d :seat-value (fn [d]
                       (def shown (dialog/picker-visible-rows d))
                       (find (fn [v] (and v (find |(= v ($ :value)) shown))) [(d :tab-left-value) (m/session-id model)])))
  (defn lay-out [model keep]
    (rebuild model)
    (if keep (dialog/picker-reseat-selection d keep) (dialog/picker-seat-top d))
    true)
  # The folder fits the detail column the panel leaves it, its end kept:
  # cut once here rather than twice, there.
  (put d :on-width (fn [d panel]
                     (def room (- (dialog/docked-panel-room panel true) 2))
                     # The most the title may take of it: deep forks indent within that.
                     (def half (max 1 (- room (max 14 (math/floor (/ room 2))))))
                     (def label-room (max half (min 24 (max 0 (- room 2)))))
                     (unless (= label-room (d :label-room))
                       (put d :label-room label-room)
                       (unless (empty? entries) (lay-out model (dialog/picker-highlighted-value d))))
                     (def label (max 0 ;(map |(lay/segs-display-width (dialog/picker-field-segs $ :label ($ :label) :system))
                                             (d :rows))))
                     # The title keeps two dozen columns (all of a shorter one)
                     # before the details do: they drop whole columns to fit.
                     (def title (max (min label 24 (max 0 (- room 2)))
                                     (min label half)))
                     (def width (max 0 (- room 2 title)))
                     (unless (= width (d :detail-width))
                       (put d :detail-width width)
                       (unless (empty? entries)
                         (lay-out model (dialog/picker-highlighted-value d))))))
  (def still "Still reading the sessions")
  (defn say-reading [model] (when reading (composer/show-status model still :about d)))
  (put d :on-rename (fn [model dialog]
                      (say-reading model)
                      (when-let [r (dialog/picker-highlighted-row dialog)
                                 _ (by-id (r :value))]
                        (def sid (r :value))
                        # Back to this list as it stood: its tab, its search, the row renamed.
                        # Pre-filled with the name the row shows, a fork's `Fork of …' included,
                        # unless that name is only its first prompt's line.
                        (rename-session model sid (or (r :title) (r :shown))
                                        (fn [model title]
                                          (each e [(by-id sid) ;newest ;found]
                                            (when (and title (table? e) (= sid (e "id"))) (put e "title" title)))
                                          # Renamed, the row may no longer answer the search:
                                          # the list comes back whole, on it.
                                          (when title
                                            (dialog/picker-search-mutate d "")
                                            (open-ancestors open by-id sid))
                                          (dialog/set-dialog model d)
                                          (lay-out model sid))
                                        :prompt (get-in by-id [sid "prompt"]) :derived (r :shown)))))
  # The arrows only fold: Tab walks the tabs, so → on a row with no forks
  # does nothing rather than jump to another list.
  # The rows change only as the search starts or ends.
  # While a search is typed each tab counts the sessions it finds, so a
  # tab that finds none says where the others are.
  (defn tabs-of [shown]
    (def q (dialog/picker-query d))
    (def tabs (sessions-folder-tabs shown by-id here))
    # A list cut short says so: `300 of 2,030', and `12+' where more may be.
    (when (if (empty? q) total (unlisted q))
      (each t tabs (put t :count (string (t :count) "+")))
      (when (empty? q) (put (last tabs) :count (string (util/grouped (length shown)) " of " (util/grouped total)))))
    tabs)
  (defn count-tabs []
    (def q (dialog/picker-query d))
    (def shown (if (searching?) (filter |(answers? ($ "id") q) entries) entries))
    (eachp [i t] (tabs-of shown) (put (get (d :tabs) i) :count (t :count))))
  (defn take-sessions [model]
    (table/clear texts)
    (set entries (newest-trees-first (listable-sessions (with-standby-fork model (joined-sessions newest found)) (m/session-id model) (model :prompt-stashes))))
    (set by-id (tabseq [e :in entries :when (string? (e "id"))] (e "id") e)))
  (put d :on-early (fn [model] (set early reading) (say-reading model)))
  # All the search asks for is here, or could not be read: an Enter pressed
  # before the rows opens the one session that answers it, as it would now.
  (defn take-early [model]
    (def pressed early)
    (set early nil)
    (def context (or (d :search-context) {}))
    (def found (filter |(and (by-id ($ :value)) (not (context $))) (dialog/picker-visible-rows d)))
    (when (= still (get (model :composer-status) :text)) (composer/show-status model nil))
    (when (and pressed (searching?) (not (unlisted (dialog/picker-query d))) (one? (length found)))
      (dialog/picker-reseat-selection d ((first found) :value))
      (dialog/picker-dialog-key model (msg/key :enter))))
  # A search asks the gateway for the sessions older than the list's: one
  # call at a time, the next for what the search says by then.
  (defn look-further [model]
    (def q (dialog/picker-query d))
    (when (and (searching?) (not asking) (unlisted q) (not= q (get answered 0)))
      (set asking q)
      (defn done [model n why]
        (set asking nil)
        (when (= d (dialog/current model))
          (set answered [q n why])
          # One that failed is asked again once the gateway is back.
          (put d :refresh (when why
                            (fn [model]
                              (put d :refresh nil)
                              (set answered nil)
                              (look-further model)
                              (lay-out model (dialog/picker-highlighted-value d)))))
          (take-sessions model)
          (count-tabs)
          (lay-out model (dialog/picker-highlighted-value d))
          (look-further model)
          (unless asking (take-early model))))
      (read-sessions model q
                     (fn [model es n] (set found es) (done model (or n 0) nil))
                     (fn [why] (done model 0 why)))))
  (put d :on-search (fn [dialog text]
                      (set early nil)
                      (unless (empty? entries)
                        (look-further model)
                        (count-tabs)
                        (unless (= drawn-searching (searching?)) (rebuild model)))))
  (put d :on-arrow (fn [model dialog code]
                     (when-let [r (dialog/picker-highlighted-row dialog)]
                       (def id (r :value))
                       (cond
                         (and (= code :right) (r :forks) (not (open id)))
                         (do (put open id true) (lay-out model id)
                           # The forks it opens come into view under it.
                           (def rows (dialog/picker-visible-rows dialog))
                           (var end (dialog :selection))
                           (while (> (or (get-in rows [(inc end) :depth]) -1) (or (r :depth) 0)) (++ end))
                           (dialog/picker-show-below model dialog end))
                         (and (= code :left) (open id)) (do (put open id nil) (lay-out model id))
                         (and (= code :left) (pos? (or (r :depth) 0)))
                         # Left on a fork folds the session it came off.
                         (let [parent (get (find |(= id ($ "id")) entries) "parent_id")]
                           (when (string? parent) (put open parent nil) (lay-out model parent)))))
                     true))
  # The sessions as the organism lists them now, then THEN; with none read,
  # FAILED gets its words.
  (defn read-entries [model then failed]
    (read-sessions model nil
                   (fn [model es n]
                     (when (= d (dialog/current model))
                       (set newest es)
                       (set total (when (and n (> n sessions-listed)) n))
                       (take-sessions model)
                       (then model)))
                   (fn [why] (when (= d (dialog/current model)) (failed why)))))
  # A turn that starts or ends while the list is open: its row says so at
  # once, then the list is read again for the time and the turns it left.
  (var running (model :running-sessions))
  (put d :on-tick (fn [model _]
                    (unless (or (empty? entries) (= running (model :running-sessions)))
                      (set running (model :running-sessions))
                      (defn again [model]
                        (count-tabs)
                        (lay-out model (dialog/picker-highlighted-value d)))
                      (again model)
                      (read-entries model again (fn [_] nil))
                      true)))
  (defn fill [model]
   (set reading true)
   (read-entries model
    (fn [model]
      (set reading false)
      # Kept till now: a second Enter on the row that failed asks again too.
      (put d :refresh nil)
      # A fork open now shows where it is: the sessions above it opened.
      (open-ancestors open by-id (m/session-id model))
      # And the one left last, for the seat below.
      (def previous (model :previous-session))
      (when (and previous (by-id previous)) (open-ancestors open by-id previous))
      # The counts arrive with the rows, on the tab the
      # operator may already have moved to.
      # The session open now begun in another folder: the
      # list opens on All, where it is, unless a tab was picked.
      # So does the session left last, begun in another
      # folder: the seat below is on it, and This folder
      # would not list it.
      (def unsent (m/unsent-fork? model))
      (defn begun-elsewhere [sid] (and (by-id sid) (not= here (session-folder by-id sid))))
      (def elsewhere (and (= 0 (d :tab))
                          (or (begun-elsewhere (m/session-id model))
                              (and (not unsent) previous (not= previous (m/session-id model))
                                   (begun-elsewhere previous)))))
      (dialog/register-picker-tabs d (tabs-of entries) (if elsewhere 1 (d :tab)))
      # A search typed while the read was out counts what it finds.
      (when (searching?) (look-further model) (count-tabs))
      (put d :empty-label "No sessions yet")
      (lay-out model nil)
      # Searched for a name: on its best match, as typing it would seat.
      (when (and search (empty? (or (d :search) "")))
        (dialog/picker-search-mutate d search)
        (break))
      # Under a search typed meanwhile the seat is its best match.
      (when (searching?)
        (unless asking (take-early model))
        (break))
      # On the session left last, else the newest other than
      # the one open now: Enter there switches (back), where
      # the open one would do nothing. Alone, the open one
      # keeps the seat -- and so does a fork not sent yet,
      # which leaving would drop.
      (def other (and (not unsent)
                  (or (and previous (not= previous (m/session-id model))
                          (find |(= previous ($ :value)) (dialog/picker-visible-rows d)))
                     (find |(and (string? ($ :value)) (not= (m/session-id model) ($ :value)))
                           (dialog/picker-visible-rows d)))))
      (cond
        other (dialog/picker-reseat-selection d (other :value))
        (find |(= (m/session-id model) ($ :value)) (dialog/picker-visible-rows d))
        (dialog/picker-reseat-selection d (m/session-id model))))
    (fn [why]
      (set reading false)
      (dialog/read-failed d "Could not read the sessions" why fill)
      (take-early model))))
  (fill model)
  nil)

(defn- resume-session
  "/sessions ID (or /resume ID): switch to the session ID and say so as
  the picker does; an ID no session has is refused, LINE kept to fix.
  Not found as typed, ID is tried as the shell writes ids, s- and
  upper case (`mdw6m2yq' finds s-MDW6M2YQ), then as the start of the
  one listed id it begins (`wcp9' finds s-WCP9PN8G), four characters at
  least: a shorter start is too likely a slip to act on.  Last it is
  tried as the name a session is listed by (its title, else its first
  prompt, else a fork's `Fork of …'), ignoring case: the one session so named, else the one whose
  name it begins, else the one whose name holds each of its words at a
  word's start (three characters at least; else the list opens searched).  Of
  two so found, the one not open here is meant; of more, the list opens
  searched for them."
  [model typed line]
  (defn usual-of [t] (string "s-" (string/ascii-upper (if (string/has-prefix? "s-" (string/ascii-lower t)) (string/slice t 2) t))))
  (def usual (usual-of typed))
  (def short (< (length usual) (+ 2 4)))
  # What is typed while the gateway looks goes to the session it finds.
  (def move (prompt-stash/begin-move model "Opening the session…"))
  (defn stay [f] (when (prompt-stash/arrive model move) (prompt-stash/end-move model) (f)))
  # The verb typed alone lists them (`/sessions zzzq' is not told to type /sessions):
  # read now, for the refusals come from a later callback.
  (def said (said-name "sessions"))
  (def lists (string "/" said " alone lists them"))
  (defn refuse [&opt why] (stay |(composer/refuse-line model line (or why (verbs/no-such-text "session" typed lists)))))
  # A session is said not to be there only on the gateway's word.
  (defn open-id [sid then-not-found]
    (if (= sid (m/session-id model))
      (stay |(show model "Already in this session"))
      (api-call model "GET" (string "/api/gateway/sessions/" sid) nil
                (fn [model v]
                  (cond
                    (gw/unheard? (v :error)) (refuse (v :error))
                    (v :error) (then-not-found)
                    (not (prompt-stash/arrive model move)) nil
                    (do (switch-to model sid
                                   |(say-opened $ (let [t (v "title")] (when (and (string? t) (pos? (length (string/trim t)))) t))
                                                sid (v "cwd")))
                      (frame/note-session-cwd model (v "cwd"))))))))
  (var by-id @{})
  # The name its row in the list shows, and the same in lower case.
  (defn shown-name [e]
    (when-let [t (session-row-name by-id e)]
      (util/first-line (string/trim t))))
  (defn listed-name [e] (when-let [t (shown-name e)] (string/ascii-lower t)))
  (defn refuse-unknown [&opt entries]
    (if short
      # The s- every id starts with is not counted: say so when it was typed.
      (refuse (verbs/no-such-text "session" typed
                                  (string "type at least 4 characters of an id"
                                          (if (string/has-prefix? "s-" (string/ascii-lower typed)) " after s-" ", or part of a name") "; " lists)))
      # A slip of a listed name (`say hii') names the session it likely meant.
      (refuse (verbs/no-such-text "session" typed lists
                                  :near (get (verbs/resolve-choice typed (filter identity (map shown-name (or entries [])))) 1)))))
  # ENTRIES: what the gateway found for the name among every session, then,
  # where none goes by it, AGAIN reads the list, for a name it may be a slip of.
  (defn by-name [entries &opt again]
    (set by-id (tabseq [e :in entries] (e "id") e))
    (def want (string/ascii-lower typed))
    # As the list's search finds them, by the name alone: those named so,
    # else those begun so, else those with each word inside the name.
    (def ranked (group-by |(when-let [n (listed-name $)] (util/session-rank want nil n "")) entries))
    (def named (get ranked 0 []))
    (def begun (if (empty? named) (get ranked 1 []) named))
    (def wanted (util/words want))
    (def found (if (empty? begun) [;(get ranked 2 []) ;(get ranked 3 [])] begun))
    # A name typed whole opens it.  The start of a name, or words found
    # inside one, open it only from three characters (and those words
    # where each starts a word of it): `a' of `Ask color…' or `x' inside
    # `explainer' is too likely a slip to switch on, so the list opens
    # searched for it instead.
    (defn starts-words? [e] (def n (string " " (listed-name e))) (all |(string/find (string " " $) n) wanted))
    (def picked (or (not (empty? named))
                    (and (>= (length (string/join wanted)) 3) (or (not (empty? begun)) (all starts-words? found)))))
    # Two named so, one of them this session: the other is the one asked for.
    (def others (filter |(not= (m/session-id model) ($ "id")) found))
    (def hits (if (= 1 (length others)) others found))
    # An id named right, then words: no session goes by the whole.
    (def words (util/words typed))
    (def id (when (> (length words) 1)
              (find |(index-of $ [(first words) (usual-of (first words))]) [(m/session-id model) ;(map |($ "id") entries)])))
    (case (length hits)
      0 (cond again (again)
          id
          (refuse (verbs/extra-words-text id (array/slice words 1) (string "/" said " " id " takes nothing after it")
                                          :command said :as-written true))
          (refuse-unknown entries))
      1 (if picked (open-id ((first hits) "id") refuse) (stay |(open-sessions-dialog model typed)))
      # Several go by the words: the list shows them, searched for them, to pick one.
      (stay |(open-sessions-dialog model typed))))
  # Only the sessions the list shows go by a name.
  (defn listed [model entries]
    (listable-sessions (with-standby-fork model (filter |(string? (get $ "id")) entries)) (m/session-id model) (model :prompt-stashes)))
  (defn by-prefix []
    (read-sessions model typed
                   (fn [model entries n]
                     (def ids (if short @[] (seq [e :in entries :let [id (e "id")] :when (and (string? id) (string/has-prefix? usual id))] id)))
                     (cond
                       (empty? ids) (by-name (listed model entries)
                                             |(read-sessions model nil (fn [model entries n] (by-name (listed model entries))) refuse))
                       (one? (length ids)) (open-id (first ids) refuse)
                       (refuse (string (length ids) " session ids start with " typed ": type more of the id"))))
                   refuse))
  # A name with a space or a mark no id has is not asked for as an id.
  (if (peg/match ~(* (some (+ :w (set "-_"))) -1) typed)
    (open-id typed (if (= usual typed) by-prefix |(open-id usual by-prefix)))
    (by-prefix)))

# ---------------------------------------------------------------- /tree

(defn- prompt-text
  "A turn's committed input as the words typed: a string, or its text parts."
  [input]
  (cond (bytes? input) (string input)
        (indexed? input) (string/join (seq [p :in input :when (and (dictionary? p) (bytes? (p "text")))] (p "text")) "\n")
        ""))

(defn- files-moved-text
  "` · 2 files put back, 1 removed' for what a head move did on disk, or
  empty when it touched nothing."
  [resp]
  (def back (let [n (resp "restored")] (if (number? n) n 0)))
  (def gone (let [n (resp "removed")] (if (number? n) n 0)))
  (def files |(util/plural $ "file"))
  (cond
    (and (pos? back) (pos? gone)) (string " · " (files back) " put back, " gone " removed")
    (pos? back) (string " · " (files back) " put back")
    (pos? gone) (string " · " (files gone) " removed")
    ""))

(defn- undone-steers
  "What was typed into the turn a head move's answer RESP took back, as it ran."
  [resp]
  (filter |(and (bytes? $) (not (empty? (string/trim $)))) (let [v (get resp "undone_steers")] (if (indexed? v) v []))))

(defn- undone-text
  "The prompt RESP gives back and, a line each, its undone-steers; empty for none."
  [resp]
  (slash/escaped-text (string/join (filter |(not (empty? $)) [(prompt-text (get resp "undone_prompt")) ;(undone-steers resp)]) "\n")))

(defn navigated-text
  "What a head move that answered R did, in words -- a function of the
  model, giving the words that fit its window, as composer/show-status
  takes; a rewind's prompt goes back into an empty composer of MODEL (as
  the tree's Rewind promises)."
  [model cmd r]
  (def resp (let [v (r "response")] (if (dictionary? v) v {})))
  (def steers (undone-steers resp))
  (def undone (undone-text resp))
  (def ed (model :editor))
  (def redo (= "redo" (cmd "direction")))
  # The turn is back, its prompt with it: the copy an /undo answered just
  # before put in the composer, left as it came, would only send it twice.
  (when (and redo ed (model :rewound-draft) (= (model :rewound-draft) (editor/value ed)))
    (editor/reset ed))
  (def restored (and (not (empty? undone)) ed (empty? (editor/value ed))
                     (do (editor/insert ed undone) true)))
  # Typed over unchanged, `/' starts a command (frame): /redo is one step.
  (put model :rewound-draft (when restored (editor/value ed)))
  (def conflicts (or (resp "conflicts") 0))
  (def woken (= true (resp "undone_wake")))
  # A move picked from /tree -- a rewind or a Continue -- leaves a branch:
  # /redo goes back to it, rather than bringing one turn back as after /undo.
  # The gateway says whether /redo can go back, and how many turns it did.
  (def picked (nil? (cmd "direction")))
  (def can-redo (= true (resp "redo_available")))
  (def from-tree (model :rewound-from-tree))
  (def redone (resp "redone_turns"))
  # Forward along the turns ahead: the gateway counts them as put back. What
  # /redo still offers is an older rewind, further on, not the place left.
  (def forward (number? redone))
  (put model :rewound-from-tree (and picked can-redo (not forward)))
  (def said (cond redo
                  # The count the gateway put back decides: a /redo after an
                  # /undo-/redo pair can still return to a branch /tree left.
                  (cond (and (number? redone) (> redone 1)) (string "Redone: back on the branch you left (" (util/plural redone "turn") ")")
                        from-tree "Redone: back on the branch you left"
                        "Redone: the turn is back")
                  woken "Rewound: the woken turn is gone"
                  (not (empty? undone)) (cond (and restored (empty? steers)) "Rewound: your prompt is back in the composer"
                                               restored "Rewound: your prompt and what you added as it ran are back in the composer"
                                               "Rewound to before that prompt")
                  "Moved to that turn"))
  (def moved (files-moved-text resp))
  # A move that left the files says so: what the dropped turns wrote stays.
  (def left (if (and (= false (cmd "restore_files")) (not redo)) " · files left as they are" ""))
  (def alone (if (and (number? conflicts) (pos? conflicts)) (string " · " (util/plural conflicts "file") " left alone: changed outside this session") ""))
  (def again (cond redo ""
                   (and can-redo (not picked)) " · /redo brings the turn back"
                   (and can-redo forward) " · /redo goes further forward"
                   can-redo " · /redo returns to where you were"
                   # Turns left with no /redo to them: another branch has the head.
                   (and picked (number? (resp "undone_turns"))) " · /tree goes back to the branch you left"
                   ""))
  # Where the whole sentence would be cut on a narrow window, the parts the
  # screen shows anyway give way first -- that files stayed, then what came
  # back to the composer (the draft there says it) -- so the way back, /redo,
  # is never the part cut.
  (def short (if (string/has-prefix? "Rewound" said) "Rewound" said))
  (def ladder [(string said moved left alone again)
               (string said moved alone again)
               (string short moved alone again)
               (string short again)])
  (fn [model] (or (find |(composer/status-fits? model $) ladder) (last ladder))))

(defn- navigate
  "Send the navigate_checkpoint CMD down MODEL's lane: a move made says what
  moved; a refusal goes to REFUSE (fn [text]), the error status by default.
  One picked in /tree says it is under way until its answer, and no other
  is made meanwhile: a typed /undo would go back from where it lands."
  [model cmd &opt refuse]
  (default refuse |(show model $ :error-p true))
  # An unnamed session goes by its first prompt, which a move to the start
  # takes off the screen: the header keeps the name it went by.
  # One a model wrote may go with the turns: the replay says what it goes
  # by then.
  (def name (unless (format/text? (model :session-title)) (paint/session-display-title model nil)))
  (def here (m/session-id model))
  (def typed (cmd "direction"))
  (def moving "Moving to that turn…")
  (def key [:move here])
  (defn landed [model r]
    (cond
      # Answered after the session was left, or on the
      # way out of it: the prompt it gives back waits
      # there, not in another's composer.
      (or (not= here (m/session-id model)) (prompt-stash/leaving? model))
      (if (= "accepted" (r "status"))
        (let [undone (undone-text (r "response"))]
          (unless (empty? undone) (prompt-stash/stash-text model here undone)))
        (show model (string "Not done in the session you left: " (or (r "message") (r "status"))) :error-p true))
      (= "accepted" (r "status"))
      # Held: the rewound prompt fills the composer,
      # and the word of what moved stands over it.  The
      # view goes to the end, where the turn went or came
      # back: scrolled up, it would look as if nothing moved.
      (do (frame/pin-transcript-bottom model)
        # Under a line typed meanwhile it stays as the typing goes on.
        (let [said (navigated-text model cmd r)]
          (show model said :held true :wrap true :of :moved
                :stays (not (or (model :rewound-draft) (editor/empty-editor? (model :editor))))))
        # Back at the start, the session is still this one.
        (put model :rewound-to-start (= "" (get-in r ["response" "turn_id"])))
        (when (and (model :rewound-to-start) name
                   (not (format/text? (model :session-title))) (not (format/text? (model :session-label))))
          (put model :session-label name))
        # A fork is named by its own first prompt its chain
        # holds: one the move took off goes back to `Fork
        # of' its parent, the name the gateway gives it,
        # until the next prompt sent names it again.
        (when (and (model :replay-fork) (not (format/text? (model :session-title))))
          (def sid (m/session-id model))
          (api-call model "GET" (string "/api/gateway/sessions/" sid) nil
                    (fn [model v]
                      (when-let [t (and (not (v :error)) (= sid (m/session-id model)) (format/text? (v "title")))]
                        (label-session model t)))))
        (frame/note-rewound-start model)
        # The head moved: the window holds another chain now.
        (home/refresh-context-estimate model))
      # A turn running is said in the TUI's words, as its
      # spinner's "esc stop"; else the gateway's, as a
      # sentence.  The end of the undo or redo line is
      # an everyday state, no failure: a note, the line gone.
      (cond
        (index-of (r "code") ["turn_active" "turn_in_progress"])
        (refuse (tree/turn-running-text (if-let [d (cmd "direction")] (string "/" d) "/tree")))
        (and (= "noop" (r "code")) (cmd "direction"))
        (show model (util/capitalized (r "message")))
        (refuse (util/capitalized (let [why (string (or (r "message") (r "status")))]
                                    (if typed why (waiting/not-done "Not moved" moving why))))))))
  (cond (nil? typed) (waiting/saving model moving |(lane-call model cmd $) landed :key key)
        (waiting/unanswered model key) (refuse (string "The move picked in /tree is still under way: send /" typed " again once it is done"))
        (lane-call model cmd landed)))

# --------------------------------------------------------------- /changes

(defn- counts-text [e] (string "+" (e :added) " -" (e :removed)))

(defn- counts-segs
  "E's lines added and removed as the transcript's changed-file rows paint
  them: the added in the success tone, the removed in the danger tone."
  [e]
  @[(seg :text (string "+" (e :added)) :tone :success) (seg :text " " :tone :muted)
    (seg :text (string "-" (e :removed)) :tone :danger)])

(var changed-file-opener
  "(fn [uri] -> cmd) opening a changed file: tui/mouse's, the one a clicked
  link opens with."
  mouse/open-target)

(var files-openable?
  "(fn [] -> truthy) whether this machine has an opener for a file (a
  display to show it on, or Windows): /changes offers Enter open only then."
  mouse/openable?)

(defn open-changed-file
  "Open PATH, a ledger path, resolved against the session's folder, with
  the desktop's opener; the notice."
  [model path]
  (def abs (if (md/absolute-path? path) path (util/path-join (m/session-directory model) path)))
  (def taken (when-let [uri (md/file-uri abs) cmd (changed-file-opener uri)] (cmd)))
  (if taken (string "Opened " path) (string "Nothing here opens files: " path)))

(defn- live-ledger
  "Lay D's rows out with LAY-OUT, (fn [entries ledger]), now and again on
  each tick the transcript moved the changes ledger while D is open."
  [model d lay-out]
  (var seen nil)
  (defn again [model]
    (def state (model :state))
    (def entries (lay/changes-ledger state))
    (def ledger (state :changes-ledger))
    (unless (and seen (= ledger (seen 0)) (= (ledger :stamp) (seen 1)))
      (set seen [ledger (ledger :stamp)])
      (lay-out entries ledger)
      (dialog/forget-visible-memo d)
      true))
  (put d :on-tick (fn [model _] (when (model :transcript-dirty) (again model))))
  (again model)
  d)

(defn open-call-patch-dialog
  "The patch CALL (a tool-call row) made to the file at PATH: its hunks,
  added lines in the added tone, removed in the danger tone; Esc goes BACK."
  [model path call back]
  (def f (find |(= path ($ "path")) (lay/row-diff-files call)))
  (def patch (or (and f (format/text? (f "patch"))) ""))
  (def body (filter |(not (or (string/has-prefix? "diff --git" $) (string/has-prefix? "index " $)
                              (string/has-prefix? "--- " $) (string/has-prefix? "+++ " $)))
                    (string/split "\n" (string/trimr patch))))
  (def rows (seq [l :in (if (empty? patch) [] body)]
              (def tone (cond (string/has-prefix? "+" l) :diff-added (string/has-prefix? "-" l) :danger :muted))
              (row :label l :label-segs @[(seg :text l :tone tone)])))
  (dialog/open-picker-dialog model path rows nil
                             :kind :call-patch :empty-label "No patch was kept for this change."
                             :on-cancel back :footer-hints [["↑↓" "scroll"] ["esc" "back"]])
  nil)

(defn open-file-changes-dialog
  "The calls that changed the file at PATH, newest first: each one's lines
  added and removed, its turn and its command, live while open; Enter
  opens the file (where something can) or shows the call's patch, which
  Right shows too; Esc goes BACK.  CALL, a row, is where it opens."
  [model path back &opt call]
  (var d nil)
  (defn patch [model _]
    (when-let [c (get (dialog/picker-highlighted-row d) :call)]
      (open-call-patch-dialog model path c |(open-file-changes-dialog $ path back c)))
    nil)
  # With nothing here to open a file, Enter shows the call's patch.
  (def openable (files-openable?))
  (set d (dialog/open-picker-dialog
           model path @[] (if openable (fn [model path] (open-changed-file model path)) patch)
           :kind :file-changes :empty-label "No call changed it." :on-cancel back :on-detail patch
           :footer-hints (if openable [["enter" "open"] ["→" "diff"] ["esc" "back"]] [["enter" "diff"] ["esc" "back"]])))
  (live-ledger
    model d
    (fn [entries _]
      (def e (or (find |(= path ($ :path)) entries) {:calls [] :added 0 :removed 0}))
      (def keep (or (when-let [r (dialog/picker-highlighted-row d)] (r :call)) call))
      (put d :rows (seq [c :in (e :calls) :let [r (c :row) command (lay/tool-command-string (r :tool-args))]]
                     (row :label (counts-text c) :label-segs (counts-segs c) :value path :call r
                          :detail (string/join [;(if (c :turn) [(string "turn " (c :turn))] [])
                                                (or (format/text? (r :tool-name)) "call")
                                                ;(if command [(util/one-line (first (string/split "\n" (string/trim command))))] [])]
                                               " · "))))
      (put d :subtitle (string (length (e :calls)) " call" (if (= 1 (length (e :calls))) "" "s") " · " (counts-text e)))
      (put d :selection (or (find-index |(= keep ($ :call)) (d :rows))
                            (max 0 (min (d :selection) (dec (length (d :rows)))))))))
  nil)

(defn open-changes-dialog
  "/changes: every file the session's calls changed (the changes ledger),
  newest first, its lines added and removed summed and the turns that
  touched it, then how many files the bounded diffs did not list; live
  while open, its search offered once there is a file to find.  Enter opens
  the file, Right lists the calls that changed it; SEARCH and PATH, the
  highlighted file, are where it opens."
  [model &named search path]
  (var d nil)
  (defn calls [model path]
    (def search (d :search))
    (when path
      (open-file-changes-dialog model path |(open-changes-dialog $ :search search :path path)))
    nil)
  # With nothing here to open a file, Enter lists its calls instead.
  (def openable (files-openable?))
  (set d (dialog/open-picker-dialog
           model "Changes" @[] (if openable (fn [model path] (when path (open-changed-file model path))) calls)
           :kind :changes :searchable true :search (or search "") :search-placeholder "Type to search files…"
           :empty-label "No call has changed a file yet."
           :footer-hints (if openable [["enter" "open"] ["→" "calls"] ["esc" "close"]] [["enter" "calls"] ["esc" "close"]])
           :on-detail calls))
  (live-ledger
    model d
    (fn [entries ledger]
      (def keep (when-let [r (dialog/picker-highlighted-row d)] (r :value)))
      (put d :title (string "Changes (" (length entries) ")"))
      (put d :searchable (not (empty? entries)))
      (put d :rows @[;(seq [e :in entries :let [turns (string "  " (e :turns) " turn" (if (= 1 (e :turns)) "" "s"))]]
                        (row :label (e :path) :value (e :path)
                             :detail (string (counts-text e) turns)
                             :detail-segs @[;(counts-segs e) (seg :text turns :tone :muted)]))
                     ;(if (pos? (ledger :unlisted)) [(row :label (lay/unlisted-files-text (ledger :unlisted)) :heading true)] [])])
      (dialog/forget-visible-memo d)
      (dialog/picker-reseat-selection d keep)))
  (when path (dialog/picker-reseat-selection d path))
  nil)

# --------------------------------------------------------------- /themes

(defn- land-theme
  "Engage and save theme NAME => the line that says so; WAS, the theme in
  use before it, the same one is said as already the theme, or as saved
  where the next launch would not have come back to it.  One that could not
  be saved is said to last only as long as this shell."
  [model name was]
  (def kept (themes/launch-theme-name))
  (themes/engage-theme :name name)
  (def unsaved (themes/save-theme-selection name))
  (put model :transcript-dirty true)
  (cond unsaved (string "Theme: " name " for now · could not save it in " unsaved)
        (= name was kept) (string name " is already the theme")
        (= name was) (string "Theme: " name ", saved")
        (string "Theme: " name)))

(defn- current-row-keys
  "A picker's footer keys over D's highlighted row: Enter's, unless the row
  is the one in use (its badge), where Enter has nothing to change; then
  Esc's."
  [d]
  [;(if (get (dialog/picker-highlighted-row d) :badge) [] [["enter" "select"]]) ["esc" "close"]])

(defn open-themes-dialog
  "Every theme, the engaged one marked: the highlight previews it, Enter
  keeps it (and saves the selection), Esc goes back.  Enter on the theme
  already in use says so and the list stays, to pick another."
  [model]
  (def was themes/engaged-name)
  (def names (themes/theme-catalog))
  (def current (or was (themes/configured-theme-name)))
  (var d nil)
  (set d (dialog/open-picker-dialog
           model (string "Themes (" (length names) ")")
           # A themes.json that cannot be read heads the list, as auth.json does Connect's.
           [;(if-let [why (themes/user-themes-trouble)] [(row :label why :heading true :tone :danger :wrap true)] [])
            ;(seq [n :in names] (row :label n :value n :badge (when (= n current) ["current" :success])))]
           (fn [model name]
             (if (= name current (themes/launch-theme-name))
               (do (dialog/back-to model d) (string current " is already the theme"))
               (try (show model (land-theme model name current) :wrap true)
                 ([e] (string "themes: " e)))))
           :footer-hints current-row-keys
           # Opened on the current theme: the preview of row 0 at open
           # painted every screen in another palette.
           :selection (or (index-of current names) 0)
           :searchable true :search-placeholder "Type to search themes…"
           # The pointer passing over a row does not repaint the app in it.
           :hover-keeps-selection true
           :on-highlight (fn [model row] (try (themes/engage-theme :name (row :value)) ([_] nil)) (put model :transcript-dirty true))
           :on-cancel (fn [model] (try (themes/engage-theme :name current) ([_] nil)) (put model :transcript-dirty true))))
  (dialog/picker-reseat-selection d current)
  nil)

# ---------------------------------------------------------------- /details

(defn open-details-dialog
  "Developer or Standard viewport, the one in use marked: Enter on it says
  so and the list stays."
  [model]
  (def now (or (model :tool-detail) :standard))
  (var d nil)
  (set d (dialog/open-picker-dialog
           model "Transcript view"
           [(row :label "Standard" :value :standard :detail "a turn's calls grouped, each with a plain comment" :badge (when (= now :standard) ["current" :success]))
            (row :label "Developer" :value :developer :detail "every call on its own as its code, output previewed" :badge (when (= now :developer) ["current" :success]))]
           (fn [model v]
             (when (= v now) (dialog/back-to model d))
             (frame/toggle-tool-detail model v) (frame/render-state model) nil)
           :footer-hints current-row-keys))
  (put d :selection (if (= now :developer) 1 0))
  nil)

# ------------------------------------------------------------ /think, /effort

(defn open-effort-dialog
  "/effort and /think: this session's ladder as /models shows it
  (models/open-effort-view), the pick applied from the next turn.  With
  DEFAULT, /settings' Reasoning effort: the default model's ladder, the
  pick its rung alone."
  [model &named default]
  (var d nil)
  (set d (models/open-effort-view
           model (fn [model effort]
                   (def was (d :effort-now))
                   (models/apply-effort model effort
                                        (fn [model answer] (when answer (composer/say-late model (models/effort-landed-text model effort answer was))))
                                        :default default :back d))
           :default default))
  nil)

(defn set-effort-named
  "/think WORDS: the rung WORDS name (Default too), set as the dialog would
  set it; words the target offers no rung for are refused, the line kept.
  A help word gets the usage line and the rungs this model offers."
  [model words]
  (def sid (m/session-id model))
  # Matched in lower case, quoted and kept as typed.
  (def said (string/trim words))
  (def help-asked (slash/help-word? said (slash/find-command "think")))
  (def line (typed-line "think" (if help-asked (help-lead-line said) said)))
  # The command word as typed (/effort), read now: the answer comes later.
  (def typed (string "/" (said-name "think")))
  (def usage (slash/usage-text (said-name "think")))
  (defn refuse [why &opt info] (composer/refuse-line model line why :info info))
  (api-call model "GET" (string "/api/gateway/target?session_id=" sid) nil
            (fn [model v]
              (def efforts (or (and (not (v :error)) (v "efforts")) []))
              (def was (if (v "effort_set") (v "effort") :default))
              # A rung typed short too: hig, x.
              (defn rung? [w] (first (verbs/resolve-choice w ["default" ;efforts])))
              (def [word near] (verbs/resolve-choice said ["default" ;efforts]))
              # A rung named right, then words it does not take.
              (def [choice tail] (or (verbs/leading-choice (util/words said) rung?) []))
              (def takes (string typed " takes " (string/join (array/slice ["default" ;efforts] 0 -2) ", ")
                                 " or " (last efforts) "; " typed " alone opens the list"))
              (cond help-asked
                    (refuse (string usage " · " (cond (v :error) (string "Couldn't read the target: " (v :error))
                                                      (empty? efforts) "This model offers no reasoning control"
                                                      takes))
                            # Help asked for: no mistake, unless the target could not be read.
                            (not (v :error)))
                    (v :error) (refuse (string "Couldn't read the target: " (v :error)))
                    (empty? efforts) (refuse "This model offers no reasoning control")
                    (and choice (not (rung? said)))
                    (refuse (verbs/extra-words-text choice tail (string typed " " choice " takes nothing after it") :command typed))
                    (not (rung? said))
                    (refuse (verbs/no-such-text "effort" said takes :near near))
                    (api-call model "POST" (string "/api/gateway/sessions/" sid "/effort") {"effort" (if (= word "default") :null word)}
                              (fn [model v] (if (v :error) (refuse (v :error))
                                              (do (paint/refresh-target model)
                                                (composer/say-late model (models/effort-landed-text model (if (= word "default") nil word) v was)))))))))
  nil)

# ------------------------------------------------------------------ /evict

(defn open-evict-dialog "How much of the retained history to drop from the provider context." [model]
  (def sid (m/session-id model))
  (var self nil)
  (set self (dialog/open-picker-dialog
    model "Evict context"
    [(row :label "Half" :value 50 :detail "the older half of the retained turns")
     (row :label "A quarter" :value 25 :detail "the oldest quarter of the retained turns")
     (row :label "Three quarters" :value 75 :detail "the oldest three quarters of the retained turns")
     (row :label "All" :value 100 :detail "every retained turn but the newest")
     (row :label "Through a turn you pick" :value :through :detail "the retained turns, each with what evicting through it frees")]
    (fn [model percent]
      # Esc in the turns list comes back here, on this row.
      (when (= percent :through) (home/open-context model "history" self) (break nil))
      (waiting/saving model "Evicting…"
                |(api-call model "POST" (string "/api/gateway/sessions/" sid "/evict") {"percent" percent} $)
                (fn [model v] (if (v :error)
                                (let [e (string (v :error))]
                                  (composer/say-late model (util/capitalized e) :error-p true))
                                (home/evicted model v))))
      nil)))
  nil)

# ------------------------------------------------------------- /privacy

(defn open-privacy-dialog
  "Who can read a prompt to the chosen model, and how it gets there; then
  whoever else a prompt, or a part of one, goes to."
  [model]
  # What the read finds, and each verdict that lands, fills the rows in on
  # the next tick.
  (paint/follow-config model)
  (var target nil)
  (var others nil)
  (defn state-now []
    [(model :target) ;(map |(connection/connection-checks [(get $ "provider") (get $ "model")]) [target ;(map last others)])])
  (defn read-target []
    (set target (or (model :target) @{}))
    (set others (side/other-readers target))
    # Opening it measures the connections nothing has yet.
    (each t [target ;(map last others)] (connection/check-connection t)))
  (defn empty-now []
    (cond (nil? (get target "model")) "No model chosen yet"
          (= :checking (connection/connection-checks [(get target "provider") (get target "model")])) "Checking…"
          "Could not be measured"))
  (defn rows-now [] (seq [r :in (or (connection/connection-dialog-rows target others (empty-now)) [])] (row ;(kvs r))))
  (read-target)
  (var seen (state-now))
  (dialog/open-picker-dialog
    model "Privacy" (rows-now)
    nil :kind :privacy :header-rows 2 :hint "esc close"
    :empty-label (empty-now)
    :on-tick (fn [model d]
               (unless (= target (or (model :target) target)) (read-target))
               (def now (state-now))
               (unless (= now seen)
                 (set seen now)
                 (put d :rows (rows-now))
                 (put d :empty-label (empty-now))
                 (dialog/forget-visible-memo d)
                 true)))
  nil)

# ------------------------------------------------- /status, /usage, /account

(defn open-usage-dialog "What every session spent: today, 7 days, 30 days, all." [model &opt args]
  (usage-dialog/open-usage model args)
  nil)

(defn open-account-dialog "The nodecode.ai account's slabs, read again." [model]
  (usage-dialog/open-account model)
  nil)

(defn- cell-status-lines
  "The organism report's cell lines (`cron 2.0.0 peripheral FAILED: why')
  as tables of :name :version :kind :state (lower case) and :error."
  [text]
  (seq [l :in (string/split "\n" (string (or text "")))
        :let [[head err] (let [at (string/find ": " l)]
                           (if at [(string/slice l 0 at) (string/trim (string/slice l (+ 2 at)))] [l nil]))
              words (util/words (string/trim head))]
        :when (not (empty? words))]
    @{:name (words 0) :version (get words 1) :kind (get words 2)
      :state (when (>= (length words) 4) (string/ascii-lower (string/join (array/slice words 3) " ")))
      :error err :line (string/trim l)}))

(defn- cell-failed? [c] (truthy? (string/find "fail" (string (c :state)))))

(defn cell-status-rows
  "The organism report's cell lines (`channel-kit 0.1.0 peripheral LOADED')
  as rows: the cell's name, then its state, its version and what it is --
  in that order, so a narrow panel drops what it is (the same word on
  most rows) first, then the version, never the state."
  [text]
  (seq [c :in (cell-status-lines text)]
    (if (c :state)
      (row :label (c :name)
           :detail (string/join [(c :state) (c :version) (c :kind)] " · ")
           :tone (when (cell-failed? c) :danger))
      (row :label (c :line)))))

(defn failed-cell-rows
  "The organism report's cells that failed, one row each: the cell, its
  state and the whole reason, wrapped at the panel's width."
  [text]
  (seq [c :in (cell-status-lines text) :when (cell-failed? c)]
    (row :label (string (c :name) " " (c :state) (if (c :error) (string ": " (c :error)) ""))
         :tone :danger :wrap true)))

(defn open-status-dialog
  "The serving organism right now: what needs a look (cells that failed,
  and the health facts /doctor marks ✗), version, profile, uptime, active
  turns, the default model (and this session's, when it runs on another),
  running tasks, today's usage.  Enter refreshes.  A report that did not
  come leaves the facts read before as they stand, or says so where there
  are none, and is asked for again once the gateway is back."
  [model]
  (def d (dialog/open-picker-dialog model "Status" @[] nil :kind :status :empty-label "Reading…"
                                    :hint "enter refresh  esc close  ↑↓ scroll"))
  (var refresh nil)
  (defn failed [model why]
    (put d :refresh refresh)
    # A report: its rows take no value, and scroll.  The facts read before
    # stay under it.
    (put d :rows @[(dialog/unread-row "Could not read the status" why :value nil :unread true)
                   (row :label "Enter tries again" :tone :muted :unread true)
                   ;(if (find |($ :fact) (d :rows)) (filter |(not ($ :unread)) (d :rows)) [])])
    (dialog/forget-visible-memo d)
    (dialog/picker-seat-top d))
  (set refresh (fn [model]
    (put d :refresh nil)
    # The facts read before stand meanwhile: they are said to be read again.
    (waiting/saving model (unless (empty? (d :rows)) "Reading…")
               (fn [done]
                (lane-call model {"type" "organism_report"}
                 (fn [model r]
                  (if (dictionary? (r "response"))
                    (api-call model "GET" "/api/gateway/health" nil (fn [model health] (done model r health)))
                    (done model r nil)))))
               (fn [model r health]
                (def rep (r "response"))
                (if-not (dictionary? rep) (failed model (or (dialog/off-loop-failure r) (r "message") "no answer"))
                 (do
                 (when (get health :error) (put d :refresh refresh))
                 (def target (or (model :target) {}))
                 (def default (or (try (provider/target) ([_] nil)) {}))
                 (defn target-text [t] (string (get t "model") " · " (or (get t "provider") "?")))
                 (def failed (failed-cell-rows (rep "cells")))
                 # The health facts that want doing, as /doctor marks them; the
                 # cells' own is said above, a row a cell with its reason.  In
                 # the failed cells' form, the check's name leading its words:
                 # a /doctor key column would push every fact below past it.
                 (def problems (seq [f :in (if (indexed? health) health [])
                                     :when (and (dictionary? f) (not= "ok" (get f "tone" "ok")) (not= "cells" (get f "key")))]
                                 (row :label (string (f "label") ": " (f "detail") (if (f "remedy") (string " — " (f "remedy")) ""))
                                      :tone :danger :wrap true)))
                 (def attention [;failed ;problems])
                 # Each refresh's Today lands on its own rows: a reply from an
                 # earlier Enter, still out, finds them replaced and adds nothing.
                 (def rows @[;(if (empty? attention) [] [(row :label "Needs a look" :heading true :tone :danger) ;attention])
                                (row :label "Runtime" :heading true)
                                (row :label "Version" :fact true :detail (string (or (rep "version") "?")))
                                (row :label "Profile" :detail (string (or (rep "profile") "?")))
                                # The pid after the uptime, so a narrow panel cuts it, not the version.
                                (row :label "Uptime" :detail (string (if (number? (rep "started_at"))
                                                                       (util/duration-text (- (os/time) (rep "started_at")))
                                                                       "?")
                                                                     " · pid " (rep "pid")))
                                (row :label "Active turns" :detail (string (or (rep "turns") 0)))
                                # The runtime's own fibers (pollers and the like), not the model's
                                # execs: /execs and the footer count those.
                                (row :label "Runtime tasks" :detail (string (or (rep "tasks") 0)))
                                # The default a new session starts on, as /settings says it;
                                # this session's own beside it when a pin moved it elsewhere.
                                (row :label "Default model" :detail (if (get default "model")
                                                                       (target-text default)
                                                                       "none chosen"))
                                ;(if (and (get target "model")
                                          (or (not= (get target "model") (get default "model"))
                                              (not= (get target "provider") (get default "provider"))))
                                   [(row :label "Session model" :detail (target-text target))]
                                   [])
                                (row :label "Cells" :heading true)
                                ;(let [cells (cell-status-rows (rep "cells"))]
                                   (if (empty? cells) [(row :label "none loaded: /cells turns one on" :tone :muted)] cells))])
                 (put d :rows rows)
                 (dialog/forget-visible-memo d)
                 # Today as /usage draws it: its sentences wrapped, its
                 # figures in columns.
                 (api-call model "GET" "/api/gateway/usage?range=today" nil
                           (fn [model v]
                             (when (get v :error) (put d :refresh refresh))
                             (when (= rows (d :rows))
                               (array/concat rows [(row :label "Today" :heading true)
                                                   ;(usage-dialog/usage-dialog-rows model "today" v :report true)])
                               (dialog/forget-visible-memo d)))))))
               :key d :only d)))
  (put d :on-select (fn [model _] (dialog/set-dialog model d) (refresh model) nil))
  (refresh model)
  nil)

# -------------------------------------------------------------- snapshots

(defn- snapshot-name-refusal
  "Why a snapshot cannot be given NAME, in the field's words: the store's
  reasons, its CLI manual's quoting left out."
  [name]
  (def why (images/new-image-name-refusal name))
  (cond (nil? why) nil
        (string/find "needs a NAME" why) "Type a name first"
        (string/find "letters, digits" why) "Letters, digits, . _ and - only"
        (string/find "starts with" why) "A name starts with a letter or a digit"
        (string/find "longer than" why) "At most 64 characters"
        (or (string/find "pointer" why) (string/find "a word" why))
        (string (string/ascii-lower name) " is a word the snapshots keep for themselves")
        (util/capitalized (string/trim why))))

(defn- typed-snapshot-name-refusal
  "Why /snapshots rename cannot give a snapshot NAME, naming it: a typed
  line has no field to stand under."
  [name]
  (when-let [why (snapshot-name-refusal name)]
    (if (string/find "keep for themselves" why) why
      (string (verbs/curly name) " is not a snapshot name: names take letters, digits, . _ and -, start with a letter or a digit, 64 at most"))))

(varfn snapshot-details "Each snapshot's {:saved MS :bytes N :fault KIND}, by name (images/saved-image-details)." []
  (try (images/saved-image-details) ([_] @{})))

(varfn snapshot-names
  "This machine's snapshots, newest first: by when each was taken (a rename
  keeps its place), the name breaking a tie."
  []
  (def details (snapshot-details))
  (defn taken [n] (or (get-in details [n :saved]) 0))
  (try (sort (array ;(images/saved-image-names))
             (fn [a b] (if (= (taken a) (taken b)) (> a b) (> (taken a) (taken b)))))
       ([_] @[])))

(defn- snapshot-detail
  "DETAIL, a snapshot's {:saved :bytes :fault}, as `Dec 15 05:07 · 22 KB' on
  the operator's clock, after `other build' or `incomplete' where it cannot
  boot; nil when nothing says."
  [detail]
  (def fault (case (get detail :fault) :other-build "other build" :incomplete "incomplete"))
  (def ms (or (get detail :saved) 0))
  (def taken (when (pos? ms)
               (def d (os/date (math/floor (/ ms 1000)) true))
               (string (util/month-names (d :month)) " " (inc (d :month-day))
                       (string/format " %02d:%02d" (d :hours) (d :minutes)))))
  (def said (filter truthy? [fault taken (when taken (when-let [b (get detail :bytes)] (util/size-text b)))]))
  (unless (empty? said) (string/join said " · ")))

(defn open-snapshots-dialog
  "The snapshots and Fresh from files: Enter switches, F2 renames, Delete
  removes after a confirm.  One this build cannot boot says so on its row;
  a switch the organism refuses comes back to the list with the reason."
  [model]
  (def names (snapshot-names))
  (def details (snapshot-details))
  # The value of the row this organism runs from, once the gateway says.
  (var running nil)
  # The value of the row a switch waits to go to, until the turn ends.
  (var waiting nil)
  (var d nil)
  (set d (dialog/open-picker-dialog
           model (if (empty? names) "Snapshots" (string "Snapshots (" (length names) ")"))
           [# Its words only describe it: narrow, they go before its name
            # is cut beside its badge.
            (row :label "Fresh from files" :value "fresh" :detail "the cells as their files say" :detail-yields true
                 :uncounted true)
            # When each was taken says which is newest; it gives way first.
            ;(seq [n :in names] (row :label n :value n :detail (snapshot-detail (get details n)) :detail-yields true))]
           (fn [model name]
             (if (and (= name running) (nil? waiting))
               # The one already running: nothing to switch to.  The list
               # stays on it, as /profile's roster does, to pick another.
               # With a switch waiting, it is asked for: that calls it off.
               (do (dialog/back-to model d)
                   (show model (if (= name "fresh") "Already running fresh from files" (string "Already running from snapshot " name))))
               (waiting/saving model "Switching…" |(admin-call model "image-switch" [name] $)
                               (fn [model text error-p]
                                 (def said (util/capitalized (string/trim text)))
                                 (if error-p (dialog/back-refused model d said) (composer/say-late model said)))))
             nil)
           :searchable true :search-placeholder "Type to search snapshots…" :empty-label "No snapshots yet: /snapshot takes one"
           # Fresh from files is no snapshot: nothing to rename or delete.
           # The one running has nothing to switch to; one that cannot boot is
           # no switch to offer.
           :footer-hints (fn [d]
                           (def r (dialog/picker-highlighted-row d))
                           [;(if (and waiting (= running (get r :value))) [["enter" "stay"]] [])
                            ;(if (or (get r :badge) (get-in details [(get r :value) :fault])) [] [["enter" "switch"]])
                            ;(if (index-of (get r :value) names) [["f2" "rename"] ["del" "delete"]] [])
                            ["esc" "close"]])))
  (def rows (d :rows))
  # Rows put over the list's, the highlight kept on its row unless it was
  # never moved off the first.
  (defn lay-out [shown]
    (def on (when (pos? (d :selection)) (dialog/picker-highlighted-value d)))
    (put d :rows shown)
    (dialog/forget-visible-memo d)
    (if (and on (find |(= on ($ :value)) (dialog/picker-visible-rows d))) (dialog/picker-reseat-selection d on)
      (put d :selection 0)))
  # The snapshot this organism runs from (or Fresh from files) carries the
  # current badge once the gateway says which; not answered, the list says
  # so and asks again as any read that failed.
  (defn read-running [model]
    (put d :refresh nil)
    (lay-out rows)
    (admin-call model "images" []
                (fn [model text error-p]
                  (if error-p
                    (do (lay-out [(dialog/unread-row "Could not read which one is running" text :uncounted true) ;rows])
                      (put d :refresh read-running))
                    (do
                      (defn marked [mark]
                        (some |(when (string/find mark $) (first (string/split "  " $))) (string/split "\n" text)))
                      (set running (or (marked "<- running now") "fresh"))
                      (set waiting (when-let [to (marked "<- switching to it")] (if (= to "fresh from files") "fresh" to)))
                      (when-let [r (find |(= running ($ :value)) rows)] (put r :badge ["current" :success]))
                      (when-let [r (find |(= waiting ($ :value)) rows)] (put r :badge ["waiting" :warning]))
                      # The list opens on the one running, as /themes and /think
                      # do, unless the highlight was moved or a search typed meanwhile.
                      (when (and (= 0 (d :selection)) (empty? (or (d :search) "")))
                        (when-let [i (find-index |(= running ($ :value)) (dialog/picker-visible-rows d))] (put d :selection i)))
                      (dialog/forget-visible-memo d))))))
  (read-running model)
  (defn done
    "What a rename or a delete did, SAID: the list rebuilt, on the row
    SEAT, unless a draft or another dialog has the keys by now.  The list
    open meanwhile keeps the search typed in it, and its own row."
    [model said seat]
    (def searched (and (= d (dialog/current model)) (not (empty? (or (d :search) "")))))
    (if (or (= d (dialog/current model)) (composer/unoccupied? model d))
      (do (open-snapshots-dialog model)
        (def new (dialog/current model))
        (dialog/picker-reseat-selection new seat)
        (when searched
          (def on (dialog/picker-highlighted-value d))
          (dialog/picker-search-mutate new (d :search))
          (put new :search-caret (d :search-caret))
          (when (find |(= on ($ :value)) (dialog/picker-visible-rows new)) (dialog/picker-reseat-selection new on)))
        (show model said))
      (composer/say-late model said)))
  (put d :on-delete
       (fn [model name]
         (when (index-of name names)
           (dialog/come-back-to model d)
           (dialog/open-picker-dialog
             model (string "Delete " name "?")
             [(row :label "Keep it" :value false) (row :label (string "Delete " name) :value true :tone :danger)]
             (fn [model yes]
               (if yes
                 (waiting/saving model (string "Deleting " name "…") |(admin-call model "image-delete" [name] $)
                             (fn [model text error-p]
                               (def said (util/capitalized (string/trim text)))
                               (if error-p (dialog/back-refused model d said)
                                 # On the row after the one gone (the one before, when it was last).
                                 (let [was (map |($ :value) (dialog/picker-visible-rows d))
                                       i (or (index-of name was) 0)]
                                   (put model :return-to nil)
                                   (done model said (or (get was (inc i)) (get was (dec i))))))))
                 (dialog/back-to model d))
               nil)))
         nil))
  (put d :on-rename
       (fn [model dialog]
         (when-let [r (dialog/picker-highlighted-row dialog)]
           (when (index-of (r :value) names)
             # Its name now: another once one was saved and the field stayed.
             (var from (r :value))
             (def f (dialog/picker-dialog :title (string "Rename " from) :input-label "New name" :input from
                                          :input-context "Letters, digits, . _ and -, at most 64 characters"
                                          :hint "enter rename  esc back"))
             (defn refuse [model text why]
               (def why (string/trim why))
               (if (= f (dialog/current model)) (dialog/dialog-input-refuse f (util/capitalized why))
                 (composer/say-late model (string "Not renamed to “" text "”: " why) :error-p true)))
             (put f :on-input (fn [model text]
                                (def text (and text (string/trim text)))
                                (cond
                                  (and text (dialog/dialog-input-later f text)) nil
                                  # Esc: back on the list, on the row.
                                  (nil? text) (if (= from (r :value)) (dialog/back-to model dialog)
                                                (do (dialog/set-dialog model nil)
                                                  (done model (string "Renamed " (r :value) " to " from) from)))
                                  # Its own name: nothing to rename, said in place.
                                  (= text from) (refuse model text "That is its name already: type a new one")
                                  # A name the store refuses stays in the field to fix.
                                  (snapshot-name-refusal text) (refuse model text (snapshot-name-refusal text))
                                  (do (dialog/dialog-input-saving f "Renaming…" text)
                                      (admin-call model "image-rename" [from text]
                                                  (fn [model out error-p]
                                                    (def stayed (= f (dialog/current model)))
                                                    (def more (dialog/dialog-input-saving f nil))
                                                    (def said (string "Renamed " from " to " text))
                                                    (unless error-p
                                                      (set from text)
                                                      (put f :title (string "Rename " text))
                                                      (when (and stayed (not more)) (dialog/set-dialog model nil)))
                                                    (cond (string? more) ((f :on-input) model more)
                                                          (and more stayed (not error-p)) (show model said)
                                                          (not error-p) (done model said text)
                                                          (refuse model text out))))))))
             (dialog/set-dialog model f)))))
  nil)

# -------------------------------------------------------------- cell commands

(defn refresh-gateway-commands
  "Read the gateway's cell commands into the catalog, off the loop."
  [model]
  (api-call model "GET" "/api/gateway/slash" nil
            (fn [model v] (unless (v :error) (slash/set-gateway-commands (v "commands"))))))

(set frame/on-commands-changed refresh-gateway-commands)
(set frame/refresh-context-estimate home/refresh-context-estimate)

(defn run-gateway-command
  "Run ENTRY, a cell command the gateway serves, with ARGS: its answer's
  effects done and the dialog it carries opened, else its text shown
  (tui/cell-control.janet)."
  [model entry args &named trigger typed]
  (cell-control/run-gateway-command model entry args :trigger trigger :typed typed))

# ------------------------------------------------------------- the dispatch

(def line-shell-commands
  "The names the line shell's own handlers answer (shell/slash-command) and
  this catalog has no dialog for."
  @["channels"])

(def handlers
  "Builtin name -> (fn [model args] -> [model cmd] or nil)."
  @{})

(defn- delete-snapshot-asked
  "/snapshots delete NAME, a snapshot there is: Delete NAME? asked as the
  picker asks it."
  [model name]
  (dialog/open-picker-dialog
    model (string "Delete " name "?")
    [(row :label "Keep it" :value false) (row :label (string "Delete " name) :value true :tone :danger)]
    (fn [model yes]
      (when yes (waiting/saving model (string "Deleting " name "…") |(admin-call model "image-delete" [name] $) (fn [model text error-p] (composer/say-late model (util/capitalized (string/trim text)) :error-p error-p))))
      nil)))

(defn- fallback [model line]
  (if m/slash-fallback (m/slash-fallback model line) [model nil]))

(defn- switch-fresh
  "/snapshots fresh (or switch fresh) typed: as the picker's Fresh from files
  row, the organism asked to run the folder; its answer, or why not, shown."
  [model]
  (admin-call model "image-switch" [] (fn [model text error-p] (composer/say-late model (util/capitalized (string/trim text)) :error-p error-p))))

(defn- snapshot-verb-typed
  "/snapshots switch|restore|delete|rename typed with WORDS: the names
  checked here, the line kept to fix when one is wanting or unknown, the
  answer in the picker's words."
  [model words args]
  (def verb (words 0))
  (def wants (if (= verb "rename") 3 2))
  (def usage (case verb
               "switch" "/snapshots switch NAME, or /snapshots fresh"
               "restore" "/snapshots restore NAME"
               "delete" "/snapshots delete NAME"
               "rename" "/snapshots rename NAME NEW"))
  (def typed (get words 1))
  # As written, else the one it names in another case, never one begun.
  (def names (snapshot-names))
  (def name (if (index-of typed names) typed
              (let [same (filter |(= (string/ascii-lower $) (string/ascii-lower (or typed ""))) names)]
                (if (one? (length same)) (first same) typed))))
  (def what (if (= verb "rename") "a NAME and the NEW one" "one NAME"))
  # What the organism refuses (NEW taken, say) keeps the line to fix too.
  (def line (typed-line "snapshots" args))
  (defn refuse [model text] (composer/refuse-line model line text))
  (cond
    (< (length words) wants)
    (refuse-args model "snapshots" args (verbs/missing-word-text verb (if (= verb "rename") what "a NAME") usage :command "snapshots"))
    (> (length words) wants)
    (refuse-args model "snapshots" args
                 (verbs/extra-words-text verb (array/slice words wants) (string "/snapshots " verb " takes " what) :command "snapshots"))
    (and (= verb "switch") (= name "fresh")) (switch-fresh model)
    (not (index-of name names))
    (let [[one some] (verbs/resolve-choice name names)]
      (refuse-args model "snapshots" args
                   # A date begins every snapshot taken that day: the newest three.
                   (verbs/no-such-text "snapshot" name "/snapshots lists them" :near (if one [one] (when some (take 3 some))))))
    # A delete typed asks first, as the picker's Delete does.
    (= verb "delete") (delete-snapshot-asked model name)
    (= verb "rename")
    (let [new (words 2)]
      (if-let [why (typed-snapshot-name-refusal new)]
        (refuse-args model "snapshots" args why)
        (admin-call model "image-rename" [name new]
                    (fn [model out error-p]
                      (if error-p (refuse model out)
                        (composer/say-late model (if (= name new) (string name " keeps its name") (string "Renamed " name " to " new))))))))
    (admin-call model (string "image-" verb) [name]
                (fn [model text error-p] (if error-p (refuse model text) (composer/say-late model (util/capitalized (string/trim text))))))))

(defn- cell-named
  "The row of ROWS, the cells there are, that TYPED names, or nil with
  /cells' refusal said and its line, ARGS after it, put back.  VERBS: the
  words /cells takes where TYPED stands, a slip on one told so."
  [model rows typed args &opt verbs]
  (def names (map |($ "name") rows))
  (def [name near] (verbs/resolve-choice typed [;names ;(or verbs [])]))
  (or (find |(= name ($ "name")) rows)
      (do (refuse-args model "cells" args
                       (verbs/no-such-text "cell" typed "/cells alone lists them, and /cells new NAME makes one" :near near))
        nil)))

(defn- open-cell-named
  "/cells NAME: the sheet opened on that cell, or closed over the refusal."
  [model args]
  (cells-sheet/open-cells-sheet
    model :choose (fn [model rows]
                    (get (or (cell-named model rows (string/trim args) args ["new"])
                             (dialog/dismiss-dialog model nil)) "name"))))

(defn- switch-cell-typed
  "/cells on NAME and /cells off NAME (VERB): the sheet's switch from the
  line, its answer said; a cell the organism refuses to turn keeps the line."
  [model verb args]
  (def [words why] (verbs/typed-words args "cells"))
  (def name (get words 1))
  (def usage (string "/cells " verb " NAME"))
  (defn refuse [text] (refuse-args model "cells" args text))
  (cond why (refuse why)
        (nil? name) (refuse (verbs/missing-word-text verb "a cell's NAME" usage :command "cells"))
        (> (length words) 2) (refuse (verbs/extra-words-text verb (array/slice words 2) (string usage " takes one cell") :command "cells"))
        (let [work @{}
              turning (= verb "on")]
          (composer/show-work model work (string "Turning " name " " verb "…"))
          (defn done [] (composer/show-work model work))
          (api-call
            model "GET" "/api/gateway/cells" nil
            (fn [model answer]
              (def row (unless (answer :error) (cell-named model (or (answer "cells") []) name args)))
              (cond (answer :error) (do (done) (refuse (answer :error)))
                    (nil? row) (done)
                    # Sent though the cell reads as asked: another switch may be
                    # on its way, and the organism takes them in order.
                    (api-call model "POST" "/api/gateway/cells" {"name" (row "name") "on" turning}
                              (fn [model v]
                                (done)
                                (if (v :error) (refuse (v :error)) (composer/say-late model (v "text")))))))))))

(defn- step-checkpoint
  "/undo or /redo (DIRECTION): a refusal keeps the line typed, to send again."
  [model direction]
  (def line (typed-line direction ""))
  (defn refuse [text] (composer/refuse-line model line text))
  (cond (m/unsent-fork? model) (show model (home/unsent-fork-text direction model) :wrap true)
        # Known here: the gateway would only refuse it.
        (m/turn-under-way? model) (composer/refuse-line model line (tree/turn-running-text (string "/" direction)) :while-turn true)
        # A session with no prompt has nothing to undo: said as /fork and
        # /export say it.  A redo is the gateway's to answer: a head
        # rewound to the start may still have turns to bring back.
        (and (= direction "undo") (paint/home-screen? model))
        (show model (string "Nothing to " (said-name "undo") " yet: the session has no prompt"))
        (navigate model {"type" "navigate_checkpoint" "direction" direction} refuse)))

(defn- bare
  "A handler running F (fn [model]) when the command took no arguments, the
  no-arguments gate's line otherwise (VERB what the command alone does)."
  [name f &opt verb]
  (fn [model args]
    (if-let [refusal (slash/no-args-guard (said-name name) args verb)]
      (refuse-args model name args refusal)
      (f model))
    [model nil]))

(defn execute-slash-command
  "Run the slash LINE: a builtin's handler, the line shell's handler where
  the TUI has no dialog, a cell command on the gateway, or the unknown
  line.  [model cmd]."
  [model line]
  (def [name args typed] (or (slash/parse-slash-input line) [nil ""]))
  (cond
    (or (nil? name) (empty? name)) [model nil]
    # help, --help or -h after any command, a cell's too, is its usage,
    # never a value: no session named `help', no file `-h.md', no search
    # for "-h".
    # The line comes back as the command and the words before the help
    # word, a blank after them: what is typed next is the argument, not
    # `?Bar' for /rename to take.
    (let [e (slash/find-command name)] (and e (not (e :own-help)) (slash/help-word? args e)))
    (do (set typed-name typed)
      (defer (set typed-name nil)
        (refuse-args model name (help-lead-line args) (slash/usage-text name) :info true))
      [model nil])
    (let [e (slash/find-builtin name)] (and e (handlers (e :name))))
    (do (set typed-name typed)
      (defer (set typed-name nil)
        (def e (slash/find-builtin name))
        (if-let [why (slash/quote-refusal e typed args)]
          (do (refuse-args model (e :name) args why) [model nil])
          ((handlers (e :name)) model args))))
    (slash/find-builtin name) (fallback model line)
    # A cell command typed alone whose cell the TUI draws a panel for.
    (and (empty? args) (slash/find-gateway-command name)
         (cell-panels/panels ((slash/find-gateway-command name) :name)))
    (do ((cell-panels/panels ((slash/find-gateway-command name) :name)) model) [model nil])
    (slash/find-gateway-command name) (do (run-gateway-command model (slash/find-gateway-command name) args :typed typed) [model nil])
    (fallback model line)))

# /gateway opens /settings, defined further down with the pickers its rows open.
(varfn open-settings [model &opt at] nil)

(defn open-gateway-dialog
  "/gateway typed alone: a chat channel to set up, or where the channels
  stand (/settings, which lists each one)."
  [model &opt select]
  (dialog/open-picker-dialog
    model "Gateway"
    [;(seq [[id what] :in cs/offered] (row :label (string "Set up " (cs/display-label id)) :value id :detail what))
     (row :label "The channels" :value :status :detail "each chat channel and whether it runs, in /settings")]
    (fn [model v]
      # The channels' rows of /settings, not its first (the theme's).
      (if (= v :status) (open-settings model :channels)
        (channel-setup/open-channel-setup model v))
      # Esc in the setup comes back here, on the row that opened it.
      (when (dialog/current model)
        (dialog/come-back-to model (fn [model] (open-gateway-dialog model v))))
      nil)
    :kind :gateway)
  (when select
    (when-let [d (dialog/current model)
               i (find-index |(= select ($ :value)) (dialog/picker-visible-rows d))]
      (put d :selection i)))
  nil)

(def settings-actions
  "What a /settings row's Enter opens."
  @{:theme (fn [model] (open-themes-dialog model))
    :details (fn [model] (open-details-dialog model))
    :models (fn [model] (models/open-models-picker model :lands :default))
    :effort (fn [model] (open-effort-dialog model :default true))
    # A key saved says so; a provider ready already has nothing to change.
    :connect (fn [model] (models/open-connect-dialog model nil))
    :channel (fn [model ch] (channel-setup/open-channel-setup model ch))
    :login (fn [model] (account-login/open-login model))
    :logout (fn [model] (account-login/open-logout model))})

(varfn open-settings
  "/settings, the selection on AT: a row's label, or :channels for the first
  chat channel's row."
  [model &opt at]
  (settings-sheet/open-settings-sheet model settings-actions at))

# -------------------------------------------------------------- /export

(defn markdown-export-path
  "Where an export to ARGS writes the file the gateway named NAME: ARGS as a
  path from HERE, the session's folder (~/ the home's; default this shell's),
  NAME inside it when it is a folder, NAME in HERE when ARGS is empty."
  [args name &opt here]
  (def here (or here (m/shell-folder)))
  (def args (string/trim args))
  (def given (unless (empty? args) (util/resolve-path args here)))
  (cond (nil? given) (util/path-join here name)
        (or (string/has-suffix? "/" given) (util/dir? given)) (util/path-join (util/folded-path given) name)
        # A file named with no extension is Markdown all the same.
        (let [path (util/folded-path given)]
          (if (string/find "." (util/basename path)) path (string path ".md")))))

(defn export-path-words
  "What /export ARGS names: [PATH FORCE REFUSAL].  A trailing `!' is FORCE;
  the path is read as a shell reads one word (verbs/typed-path): in quotes
  it may hold spaces, a quote never closed is refused, and so are words
  after the closing quote.  Bare words after a file or folder that is
  there when the whole is not (from HERE, as markdown-export-path reads
  it) are no part of a path: REFUSAL says so."
  [args &opt here]
  (def t (string/trim (or args "")))
  (def force (string/has-suffix? "!" t))
  (def t (if force (string/trimr (string/slice t 0 -2)) t))
  (def [path why quoted] (verbs/typed-path t "export"))
  (def words (string/split " " t))
  # Words read as typed (no quote, no backslash): the part that is there.
  (def there (unless (or why quoted (not= path t) (os/stat (util/resolve-path t here)))
               (find |(os/stat (util/resolve-path (string/join (array/slice words 0 $) " ") here))
                     (range (dec (length words)) 0 -1))))
  (cond
    why [nil force why]
    there [nil force (verbs/said-by "export" (string (verbs/curly (string/trim (string/join (array/slice words there) " ")))
                                                     " is not part of the path: quote a path with spaces"))]
    [path force nil]))

(defn- gone-from
  "The topmost folder missing on the way to the folder DIR, its parent as the
  disk spells it; nil when DIR is there."
  [dir]
  (unless (os/stat dir)
    (def up (util/dirname dir))
    (if (or (= up dir) (os/stat up)) (util/path-join (util/real-path up) (util/basename dir)) (gone-from up))))

(defn export-target
  "Where /export ARGS writes NAME, or [nil why]: a file named outright that
  already exists is kept unless ARGS end in `!' (WHY names it by its
  file's name, the path being on the line given back); a name the export chose
  (a folder, or no ARGS) steps to `NAME-2.md', `-3' ... past files there.
  What is there and is no file (a named pipe, a device) is never written,
  and a file whose folder went with the session's is refused: writing it
  would make that folder again, empty, and the session would work in it.
  => [path nil] or [nil refusal].  HERE: the folder a relative path is from."
  [args name &opt here]
  (def [t force refusal] (export-path-words args here))
  (def path (when t (markdown-export-path t name here)))
  # Named outright, the path ends in the name typed; else the export chose it.
  (def chosen (when t (or (empty? t) (not (index-of (util/basename path) [(util/basename t) (string (util/basename t) ".md")])))))
  (cond
    refusal [nil refusal]
    (and here (util/same-path? (gone-from (string/trimr here "/\\")) (gone-from (util/dirname path))))
    [nil (string "this session's folder is gone (" (util/home-abbreviated (string/trimr here "/\\"))
                 "): export to a folder that is there, e.g. /export ~/notes.md")]
    (not (os/stat path)) [path nil]
    (and chosen (not force))
    (let [base (util/basename path)
          dot (last (or (string/find-all "." base) []))
          stem (if (and dot (pos? dot)) (string/slice path 0 (- (length path) (- (length base) dot))) path)
          ext (if (and dot (pos? dot)) (string/slice base dot) "")]
      (var n 2)
      (while (os/stat (string stem "-" n ext)) (++ n))
      [(string stem "-" n ext) nil])
    # A write to a pipe waits for its reader, and holds the screen with it.
    (not (index-of (os/stat path :mode) [:file :directory]))
    [nil (string (util/basename path) " is not a regular file: name another")]
    force [path nil]
    # The typed line, given back, shows the path: the refusal names the
    # file and leads with the fix, so a narrow row still shows it.
    [nil (string (util/basename path) " is already there; end the path with ! to replace it")]))

(defn export-write-refusal
  "Why PATH could not be written, in words, its place shown once: the part
  of its folder that is a file, the folder it names, a name longer than a
  file system takes, else that it cannot be written there and where to
  export instead, for want of permission where the system's words, ERR, say
  so.  HERE: the folder ./ names."
  [path err &opt here]
  (def here (string (string/trimr (or here (m/shell-folder)) "/\\") "/"))
  (defn shown [p] (if (string/has-prefix? here p) (string "./" (string/slice p (length here))) (util/home-abbreviated p)))
  (var dir (util/dirname path))
  (while (and (not (os/stat dir)) (not= dir (util/dirname dir))) (set dir (util/dirname dir)))
  # The step of PATH whose name is too long, its top when none is.
  (var step path)
  (while (and (<= (length (util/basename step)) 255) (not= step (util/dirname step))) (set step (util/dirname step)))
  (def bytes (length (util/basename step)))
  (cond
    (> bytes 255) (string "the " (if (= step path) "file" "folder") " name is too long (" bytes " bytes, at most 255): give a shorter one")
    (= :directory (os/stat path :mode)) (string (shown path) " is a folder: name a file in it, or the folder itself without the name")
    (and (os/stat dir) (not= :directory (os/stat dir :mode))) (string (shown dir) " is a file, not a folder")
    (string (shown path) " cannot be written"
            (if (some |(string/find $ (string err)) ["denied" "not permitted" "Read-only"]) " (no permission, or a read-only place)" "") ": "
            "/export PATH in a folder you can write, e.g. /export notes.md")))

(defn export-notice
  "Where an export went, for MODEL's status (said with :wrap): PATH from
  the session's folder (./x.md, the folder the footer names), as a path
  from it when TYPED (the path /export was given) was one (../../x/), else
  with ~ for the home.  Whole, as /backup's path is: the status wraps it
  between its folders, and a status cut to the composer's rows reads
  whole on a click."
  [model path &opt typed]
  (def here (string (string/trimr (m/session-directory model) "/\\") "/"))
  (def typed (string/trim (or typed "")))
  (string "Exported to "
          (if (string/has-prefix? here path) (string "./" (string/slice path (length here)))
            (util/path-as-typed path typed here))))

(defn- nothing-to-export
  "Why MODEL's session has nothing to export, or nil: no prompt yet, a
  fork not yet sent, which is not stored until a prompt keeps it, as /fork,
  /undo and /evict say, or a stored session that holds no turn (one rewound
  to its start says how its turns come back)."
  [model]
  (cond (paint/home-screen? model) "Nothing to export yet: the session has no prompt"
        (m/unsent-fork? model) (home/unsent-fork-text "export" model)
        (paint/holds-no-turn? model) (or (home/rewound-text model "Nothing to export")
                                         "Nothing to export yet: the session has no turn")))

(defn- theme-names-matching
  "The catalog's themes the words WORDS find, best first, as the /themes
  picker's search finds them (a word inside a name: `kitty')."
  [words]
  (list/rank (themes/theme-catalog) words (fn [name] [name])))

(defn- theme-names-holding
  "Of theme-names-matching WORDS, those with a word of their name begun by
  each of the words, in any case (`kitty', `day' of Daylight): the search's
  looser hits (`kmorebi', the `a' inside Daylight) are a spelling to name
  back, never a theme to engage."
  [words]
  (defn words-of [text] (util/words (string/replace-all "-" " " (string/ascii-lower text))))
  (def want (words-of words))
  (filter (fn [name]
            (def has (words-of name))
            (all (fn [w] (some |(string/has-prefix? w $) has)) want))
          (theme-names-matching words)))

(defn run-export
  "/export ARGS: this shell's session as Markdown, in a file on the
  machine this shell runs on: in the session's folder, a relative path
  read from there (markdown-export-path).  The gateway writes the text, this shell the
  file, so a shell attached from elsewhere keeps the file."
  [model args]
  (def lane (model :client))
  (def here (m/session-directory model))
  # The line as typed, read now: the write answers after the handler.
  (def line (typed-line "export" (or args "")))
  (if-let [why (or (nothing-to-export model) (get (export-path-words args here) 2))]
    # The path typed keeps its line, as /evict's amount does.
    (composer/refuse-line model line why)
    (do
      (show model "Writing the export…")
      (dialog/off-loop
        model
        (fn []
          (def [status headers body]
            (gw/fetch (lane :port) (string "/api/gateway/sessions/" (m/session-id model) "/export?format=markdown")))
          (unless (= 200 status)
            (error (or (get-in (try (json/decode body) ([_] nil)) ["error" "message"]) (string "the gateway answered " status))))
          (def name (or (when-let [[n] (peg/match ~(* (thru "filename=\"") (<- (some (if-not (set "\"/\\") 1))) "\"")
                                                  (or (headers "content-disposition") ""))]
                          n)
                        "session.md"))
          (def [path refusal] (export-target args name here))
          (when refusal (error refusal))
          (try (do (util/mkdirp (util/dirname path))
                 # :n, so what it raises says why.
                 (with [f (file/open path :wbn)] (file/write f body)))
            ([e] (error (export-write-refusal path e here))))
          path)
        (fn [model v]
          (if-let [why (dialog/off-loop-failure v)]
            # The line goes back to fix, as a refused command's does.
            (composer/refuse-line model line (string "Could not export: " why))
            (let [typed (get (export-path-words args here) 0)]
              (composer/say-late model (export-notice model v typed) :of v)))))))
  nil)

(defn open-export-dialog
  "/export typed alone: this folder, the session's (where its tools run
  and the footer names), or a folder or file it asks for."
  [model]
  (if-let [why (nothing-to-export model)]
    (show model why :wrap true)
    (let [here (string (string/trimr (m/session-directory model) "/\\") "/")]
      (var choice nil)
      (set choice (dialog/open-picker-dialog
        model "Export as Markdown"
        # The folder by its end, the part that names it, cut where painted.
        [(row :label "This folder" :value :here
              :detail (util/home-abbreviated here) :detail-path true)
         (row :label "Somewhere else…" :value :ask :detail "a folder, or the file to write")]
        (fn [model v]
          (if (= v :here)
            (run-export model here)
            (let [d (dialog/picker-dialog :title "Export as Markdown" :kind :export
                                          :input-label "Path" :input "" :input-path true
                                          :input-context "A folder or a file, from this session's folder"
                                          :hint "enter save  esc back")]
              (put d :on-input (fn [model text]
                                 (cond
                                   # Esc: back on the two choices.
                                   (nil? text) (dialog/back-to model choice)
                                   # Empty is not this folder: that is the other choice.
                                   (util/blank? text) (dialog/dialog-input-refuse d "Type a folder or a file first, or Esc to go back")
                                   (do (dialog/set-dialog model nil) (run-export model text)))))
              (dialog/set-dialog model d)))
          nil)
        :subtitle "The prompts, the answers, the plans and a line per call, in a file named after the session"
        :kind :export))))
  nil)

(defn put-handlers
  "Fill the handler table (each command's typed-alone dialog) and hand the
  frame its dispatch."
  []
  (merge-into handlers
              @{"help" (fn [model args]
                         # /help WORDS: the list, searched for them; a help word (help,
                         # -h, --help) asks for the list itself.
                         # Words in quotes are the words (`/help "undo"').
                         (def words (if (slash/help-word? args) "" (util/unquoted args)))
                         (open-help-dialog model)
                         (unless (empty? words)
                           (when-let [d (dialog/current model)] (dialog/picker-search-mutate d words)))
                         [model nil])
                # /cancel stops the running turn as Esc does, queued prompts back in
                # the composer; with none, it says so in a sentence.  Words after
                # it are refused, never taken as the stop.
                "cancel" (fn [model args]
                           (if-let [refusal (slash/no-args-guard (said-name "cancel") args)]
                             (do (refuse-args model "cancel" args refusal) [model nil])
                             (if-let [cmd (frame/interrupt-turn model)]
                               [model cmd]
                               (do (cond (model :turn-in-flight) (show model "Stopping the turn…")
                                       # Said by interrupt-turn: it stops as it begins.
                                       (nil? (model :pending-command-id)) (show model "No turn is running"))
                                 [model nil]))))
                "history" (bare "history" open-prompt-history-dialog)
                # A session with no prompt has changed nothing: said in a line,
                # as /tree says it, with no empty dialog to close.
                "changes" (bare "changes" |(if (paint/home-screen? $)
                                             (show $ "Nothing changed yet: the session has no prompt")
                                             (open-changes-dialog $)))
                "sessions" (fn [model args]
                             # An id or a name in quotes is that id or name.
                             (def sid (util/unquoted args))
                             (if (empty? sid) (open-sessions-dialog model)
                               (resume-session model sid (typed-line "sessions" args)))
                             [model nil])
                "clear" (bare "clear"
                              (fn [model]
                                # Nothing said here yet, and no unsent fork to leave: another
                                # empty session would be one ctrl+s never lists.
                                (def line (typed-line "clear" ""))
                                (cond
                                  (and (m/session-id model) (paint/home-screen? model) (not (model :standby-fork)))
                                  (show model "Already a fresh session: nothing to clear")
                                  (m/shell-folder-gone) (composer/refuse-line model line (m/shell-folder-gone))
                                  (account-meter/start-session lane-call model
                                    (fn [model sid why]
                                      (if sid
                                        (switch-to model sid |(show $ "New session: ctrl+s lists the one before"))
                                        (composer/refuse-line model line (or why "could not start a session"))))))))
                "rename" (fn [model args]
                           (def sid (m/session-id model))
                           (if (empty? args)
                             # A fork not yet named starts from the `Fork of …' its header shows
                             # (the name a cleared one is answered with, too).  A named fork
                             # with no prompt of its own on its path goes by `Fork of' the
                             # parent its fork line names, once its name is cleared.
                             (let [prompt (ig/own-first-prompt (model :state))
                                   title (format/text? (model :session-title))
                                   label (when-let [t (format/text? (model :session-label))]
                                           (def t (util/first-line (string/trim t)))
                                           (when (and (string/has-prefix? "Fork of " t) (or (nil? title) (= title t))) t))
                                   parent (when-let [row (and (nil? prompt) (find |($ :fork-point) (ig/transcript-rows (model :state))))]
                                            (format/text? (row :fork-title)))
                                   derived (or label (when parent (home/fork-label (util/first-line (string/trim parent)))))]
                               (rename-session model sid (or (model :session-title) derived)
                                               nil :prompt prompt :derived derived))
                             # A refusal keeps the line to fix, as the usage's does.
                             # A name quoted as a shell quotes it loses the quotes:
                             # `/rename ""' clears it, as the dialog's empty field does.
                             (let [line (typed-line "rename" args)]
                               (name-session model sid (util/unquoted args) :refuse |(composer/refuse-line model line $))))
                           [model nil])
                "export" (fn [model args]
                           (if (empty? (string/trim args)) (open-export-dialog model) (run-export model args))
                           [model nil])
                # A session with no prompt has no tree: said in a line, as
                # /fork and /evict say it, with no empty dialog to close.
                "tree" (bare "tree" |(if (paint/home-screen? $)
                                       (show $ "Nothing in the tree yet: the session has no prompt")
                                       (tree/open-tree-dialog $)))
                # A fork not yet sent holds no turn to move: said here, as /fork
                # says it, for the gateway knows nothing of it.
                "undo" (bare "undo" |(step-checkpoint $ "undo"))
                "redo" (bare "redo" |(step-checkpoint $ "redo"))
                "themes" (fn [model typed]
                           # A name in quotes is the name (`/themes "komorebi"'); the
                           # line put back to fix keeps them.
                           (def args (util/unquoted typed))
                           (if (empty? typed) (open-themes-dialog model)
                             (try (let [name (themes/canonical-theme-name args)
                                        # No name begun: a word inside one, as the picker's search finds it.
                                        found (theme-names-holding args)
                                        name (if (and (= name args) (one? (length found))) (first found) name)]
                                    (show model (land-theme model name (or themes/engaged-name (themes/configured-theme-name))) :wrap true))
                               ([e] (def begun (themes/theme-names-begun args))
                                    # A theme named right, then words it does not take.
                                    (def catalog (themes/theme-catalog))
                                    (def choice (verbs/leading-choice (util/words (string/trim args))
                                                                      |(index-of (themes/canonical-theme-name $) catalog)))
                                    (refuse-args model "themes" typed
                                                (if (string/find "not found" (string e))
                                                  (cond
                                                    choice
                                                    (verbs/extra-words-text (choice 0) (choice 1) (string "/" (said-name "themes") " " (choice 0) " takes nothing after it")
                                                                            :command (said-name "themes"))
                                                    (> (length begun) 1)
                                                    (string "“" args "” begins " (length begun) " themes: "
                                                            (string/join (array/slice begun 0 (min 3 (length begun))) ", ")
                                                            (if (> (length begun) 3) ", …" ""))
                                                    (> (length (theme-names-holding args)) 1)
                                                    (let [found (theme-names-holding args)]
                                                      (string "“" args "” matches " (length found) " themes: "
                                                              (string/join (array/slice found 0 (min 3 (length found))) ", ")
                                                              (if (> (length found) 3) ", …" "")))
                                                    (verbs/no-such-text "theme" args (string "/" (said-name "themes") " alone lists them")
                                                                        :near (or ((verbs/resolve-choice args catalog) 1)
                                                                                  (let [loose (theme-names-matching args)]
                                                                                    (when (pos? (length loose)) (array/slice loose 0 (min 3 (length loose))))))))
                                                  (string "/themes: " e))))))
                           [model nil])
                "details" (fn [model args]
                            (def words (util/words (string/trim args)))
                            # A view's name typed short too: dev, s.
                            (def [view near] (verbs/resolve-choice (get words 0 "") ["developer" "standard"]))
                            (def view (or view (if (empty? words) "" (get words 0))))
                            (cond
                              # A view named right, then words it does not take.
                              (and (index-of view ["developer" "standard"]) (> (length words) 1))
                              (refuse-args model "details" args
                                           (verbs/extra-words-text view (array/slice words 1)
                                                                   (string "/" (said-name "details") " " view " takes nothing after it")
                                                                   :command (said-name "details")))
                              (= view "") (open-details-dialog model)
                              (= view "developer") (do (frame/toggle-tool-detail model :developer) (frame/render-state model))
                              (= view "standard") (do (frame/toggle-tool-detail model :standard) (frame/render-state model))
                              (refuse-args model "details" args (verbs/no-such-text "view" (string/trim args) "/details takes developer or standard" :near near)))
                            [model nil])
                "think" (fn [model args]
                          (if (empty? args) (open-effort-dialog model) (set-effort-named model args))
                          [model nil])
                "evict" (fn [model args]
                          # `40', `40%' or `through TURN' (the line /context's history list runs).
                          (def t (string/trim args))
                          (def through (when (or (= "through" (string/ascii-lower t)) (string/has-prefix? "through " (string/ascii-lower t)))
                                         (string/trim (string/slice t 7))))
                          # The dialog's own words too: all, half, a quarter, three quarters.
                          # Begun too (`ha'); `through' is among them so that `thr' is
                          # asked about, not read as three quarters.
                          (def named {"all" 100 "half" 50 "quarter" 25 "a quarter" 25 "three quarters" 75})
                          (def amount-words ["all" "half" "quarter" "a quarter" "three quarters" "through"])
                          (defn amount [w] (or (named (first (verbs/resolve-choice w amount-words))) (scan-number (string/trimr w "%"))))
                          (defn amount? [w] (def p (amount w)) (and (int? p) (< 0 p 101)))
                          (def percent (unless through (amount t)))
                          (def line (typed-line "evict" args))
                          # Why nothing can go: said whole, on as many rows as it
                          # takes, since the reason is its point; a line typed with
                          # words is refused and kept, as any refusal is.
                          (defn nothing [why] (if (empty? t) (show model why :wrap true) (composer/refuse-line model line why)))
                          (def valid (and (int? percent) (< 0 percent 101)))
                          # The turns the context holds, numbered as /context's history
                          # numbers them: every turn the transcript shows, less those an
                          # eviction dimmed.
                          (def rows (ig/transcript-rows (model :state)))
                          (def held (keep (fn [[i id]] (when (some |(and (= id ($ :turn-id)) (not ($ :evicted-p))) rows) (inc i)))
                                          (pairs (distinct (keep |($ :turn-id) rows)))))
                          (def held (sort held))
                          (defn tn [n] (string "t" n))
                          (def held-text (cond (empty? held) "no turn" (one? (length held)) (tn (first held))
                                               (string (tn (first held)) " to " (tn (last held)))))
                          # The example names a turn this session has: the one before
                          # the newest (the newest is never evicted), t1 with none.
                          (def example (tn (if (> (length held) 1) (get held (- (length held) 2)) (or (first held) 1))))
                          # An amount named right, or through a turn, then words it does not take.
                          (def through-words (when through (util/words through)))
                          (def [choice tail] (or (when (> (length (or through-words [])) 1)
                                                   [(string "through " (first through-words)) (array/slice through-words 1)])
                                                 (unless (or through valid)
                                                   (verbs/leading-choice (util/words t) amount?))
                                                 []))
                          (cond
                            # A session with no prompt has nothing to drop: said
                            # whatever was typed, before any menu opens, as /export
                            # and /fork do, and before any example names a turn it
                            # does not have.  An amount typed keeps its line, as any
                            # refusal does.  Each named by the word typed: /compact
                            # is told "Nothing to compact".
                            (paint/home-screen? model) (nothing (string "Nothing to " (said-name "evict") " yet: the session has no prompt"))
                            # A fork not yet sent says why it has nothing of its own.
                            (m/unsent-fork? model) (nothing (home/unsent-fork-text (said-name "evict") model))
                            # One turn held is the newest, which is never evicted:
                            # whatever was typed, nothing can go, so no example
                            # names it and no menu opens.
                            # A stored session holding no turn (one rewound to its
                            # start): no menu opens only to say so after a pick.
                            (paint/holds-no-turn? model)
                            (nothing (let [none (string "Nothing to " (said-name "evict"))]
                                       (or (home/rewound-text model none) (string none " yet: the session has no turn"))))
                            (one? (length held))
                            (nothing (string "Only " (tn (first held)) " is in the context, and the newest turn is never evicted"))
                            choice
                            (refuse-args model "evict" args
                                         (verbs/extra-words-text choice tail
                                                                 (string "/" (said-name "evict") " " choice " takes nothing after it")
                                                                 :command (said-name "evict") :as-written (truthy? through)))
                            (= "" through)
                            (refuse-args model "evict" args (string "/" (said-name "evict") " through takes a turn: /" (said-name "evict") " through " example))
                            (and (number? percent) (not valid))
                            (refuse-args model "evict" args (string "No amount named “" t "”: a percent is a whole number from 1 to 100"))
                            # A turn named alone: what it is short of.
                            # Through it is offered only for a turn it can drop.
                            (peg/match ~(* (set "tT") :d+ -1) t)
                            (let [n (scan-number (string/slice t 1))
                                  turn (string/ascii-lower t)]
                              (refuse-args model "evict" args
                                           (cond (or (empty? held) (and (index-of n held) (not= n (last held))))
                                                 (string "No amount named “" t "”: did you mean /" (said-name "evict") " through " turn "?")
                                                 (= n (last held))
                                                 (string "“" turn "” is the newest turn, which is never evicted; /" (said-name "evict")
                                                         " through " example " drops every one before it")
                                                 (and (pos? n) (< n (first held)))
                                                 (string "Turn " turn " is already evicted: the context holds " held-text)
                                                 (string "No turn “" turn "” here: the context holds " held-text))))
                            (not (or (empty? t) through valid))
                            (refuse-args model "evict" args (verbs/no-such-text "amount" t (string "/" (said-name "evict") " takes all, half, a quarter, three quarters, a percent or through TURN (" example ")")
                                                                :near (get (verbs/resolve-choice t amount-words) 1)))
                            # Known here: the gateway would only refuse it, in its own words.
                            (m/turn-under-way? model) (composer/refuse-line model line (tree/turn-running-text (string/trimr line)) :while-turn true)
                            (empty? t) (open-evict-dialog model)
                            (home/api-call model "POST" (string "/api/gateway/sessions/" (m/session-id model) "/evict")
                                      (if through {"through" through} {"percent" percent})
                                      # A refusal keeps the line to fix, as the usage's does.
                                      (fn [model v] (if (v :error) (composer/refuse-line model line (v :error))
                                                      (home/evicted model v)))))
                          [model nil])
                "execs" (bare "execs" home/run-execs)
                "answer" (bare "answer" (fn [model]
                                          (if-let [q (questions/oldest model)]
                                            (questions/open-question model q)
                                            (show model "No question is waiting for an answer"))))
                "fork" (bare "fork" |(home/fork-session $ (typed-line "fork" "")))
                "context" (fn [model args] (home/open-context model (string/trim args) nil (typed-line "context" (string/trim args))) [model nil])
                "btw" (fn [model args]
                        (cond (util/blank? (util/unquoted args)) (refuse-args model "btw" "" "/btw takes a QUESTION: /btw what did we decide?")
                              # A command after /btw (typed onto the line a refusal left): the
                              # command alone put back, to run, and no paid side call.
                              (home/btw-command args)
                              (composer/refuse-line model (string/trim args)
                                                    (string "/" (home/btw-command args) " is a command, not a question: Enter runs it"))
                              # Said before the pane opens, the question kept, as /evict's amount is.
                              (paint/holds-no-turn? model)
                              (refuse-args model "btw" (string/trim args)
                                           |(or (home/rewound-text $ "Nothing to ask about")
                                                (string "Nothing to ask about yet: /" (said-name "btw") " answers over this session's turns, and it has none")))
                              # The gateway's cap, said before the pane opens over the line.
                              (> (util/char-count (string/trim args)) verbs/btw-question-cap)
                              (refuse-args model "btw" (string/trim args)
                                           (string "/" (said-name "btw") " takes at most " (util/grouped verbs/btw-question-cap)
                                                   " characters: this is " (util/grouped (util/char-count (string/trim args)))))
                              (home/open-btw model (string/trim args)))
                        [model nil])
                "doctor" (bare "doctor" home/run-doctor)
                "backup" (bare "backup" home/run-backup)
                "profile" (fn [model args] (if (empty? (string/trim args)) (home/open-profiles model)
                                             (home/profile-command model (string/trim args) (typed-line "profile" (string/trim args)))) [model nil])
                "web" (bare "web" home/run-web)
                "import" (fn [model args]
                           (def said (string/trim args))
                           (def words (util/words said))
                           # A path read as a shell reads one word: quotes round it,
                           # or backslashed spaces, as a dropped folder pastes.
                           (def [path why] (verbs/typed-path said "import"))
                           (def bare-word (when (one? (length words)) (string/ascii-lower (first words))))
                           # Words in all: a slip on a label of more than one word
                           # (`cladue code', `claude cod'), which /import takes too.
                           (def labels (seq [n :in (worlds/world-names)
                                             :let [l (string/ascii-lower (worlds/world-label n))]
                                             :when (string/find " " l)] l))
                           (def label-near (when (> (length words) 1)
                                             (let [[label near] (verbs/resolve-choice said labels)]
                                               (if label [label] near))))
                           (def found-here (string "/" (said-name "import") " alone lists the agents found here"))
                           (defn no-folder [] (not (util/exists? (util/resolve-path path (m/session-directory model)))))
                           (cond (empty? said) (home/open-import model)
                                 why (refuse-args model "import" said why)
                                 # The steps its description names, typed as words, and
                                 # no folder of that name here: where each is done.
                                 (and (index-of bare-word ["apply" "preview"]) (no-folder))
                                 (refuse-args model "import" said
                                              (string (if (= "apply" bare-word) "Nothing to apply yet" "Name what to preview")
                                                      ": /" (said-name "import") " AGENT or /" (said-name "import")
                                                      " FOLDER shows the preview, and its Import applies it"))
                                 # Plain words, the first no agent's name, and no folder
                                 # here: a slip on an agent's name (`codx', `cladue
                                 # code'), named as every command's choice is.
                                 (and (not (empty? words)) (nil? (worlds/find-world (first words))) (nil? (worlds/find-world said))
                                      (not (peg/match ~(+ "." (to (set "/\\~:\"'"))) said))
                                      (no-folder))
                                 (let [near (or label-near
                                                (let [[name near] (verbs/resolve-choice (first words) (worlds/world-names))]
                                                  (if name [name] near)))]
                                   # No near name: the agents it takes, for that list
                                   # holds only the ones found on this machine, and the
                                   # repository form its usage names.  Words
                                   # after a near name are more than an agent takes.
                                   (refuse-args model "import" said
                                                (verbs/no-such-text "agent or folder" said
                                                                    (cond (nil? near)
                                                                          (string "/" (said-name "import") " takes an agent ("
                                                                                  (verbs/joined (worlds/world-names)) "), a folder or OWNER/REPO; " found-here)
                                                                          (or bare-word label-near) found-here
                                                                          (one? (length near))
                                                                          (string "/" (said-name "import") " " (first near) " takes nothing after it")
                                                                          found-here)
                                                                    :near near)))
                                 # An agent named right, then words, and no folder of
                                 # that whole name here: a slip on its longer label
                                 # (`claude cod') names the label, else the words are refused.
                                 (and (> (length words) 1) (worlds/find-world (first words))
                                      (nil? (worlds/find-world said)) (no-folder) label-near)
                                 (refuse-args model "import" said (verbs/no-such-text "agent or folder" said found-here :near label-near))
                                 (and (> (length words) 1) (worlds/find-world (first words))
                                      (nil? (worlds/find-world said)) (no-folder))
                                 (refuse-args model "import" said
                                              (verbs/extra-words-text (first words) (array/slice words 1)
                                                                      (string "/" (said-name "import") " " (string/ascii-lower (first words)) " takes nothing after it")
                                                                      :command (said-name "import")))
                                 (home/import-preview model path path (typed-line "import" said)))
                           [model nil])
                "gc" (fn [model args] (def words (util/words (string/trim args)))
                                      # A choice typed short too: sh, r.
                                      (def [choice near] (verbs/resolve-choice (get words 0 "") ["show" "reset"]))
                                      (cond (empty? words) (home/open-gc model)
                                            # A choice named right, then words it does not take.
                                            (and choice (> (length words) 1))
                                            (refuse-args model "gc" args
                                                         (verbs/extra-words-text choice (array/slice words 1)
                                                                                 (string "/" (said-name "gc") " " choice " takes nothing after it")
                                                                                 :command (said-name "gc")))
                                            choice
                                            (show model (gc-report/gc-text choice) :title (string "/gc " choice) :wrap true)
                                            (refuse-args model "gc" args (verbs/no-such-text "choice" (words 0) "/gc takes show or reset; /gc alone offers both" :near near)))
                       [model nil])
                "privacy" (bare "privacy" open-privacy-dialog)
                "status" (bare "status" open-status-dialog)
                "usage" (fn [model args]
                          (def words (util/words (string/trim args)))
                          # A range named right, then words it does not take.
                          (def [choice tail] (or (verbs/leading-choice words usage/range-lead) []))
                          (cond
                            (or (empty? words) (usage/range-word args)) (open-usage-dialog model args)
                            choice (refuse-args model "usage" args
                                                (verbs/extra-words-text choice tail
                                                                        (string "/" (said-name "usage") " " choice " takes nothing after it")
                                                                        :command (said-name "usage")))
                            (refuse-args model "usage" args (verbs/no-such-text "range" (string/trim args) usage/range-choices
                                                                 :near (get (verbs/resolve-choice args usage/range-words) 1))))
                          [model nil])
                "account" (bare "account" open-account-dialog)
                "snapshots" (fn [model args]
                              (def [words unclosed] (verbs/typed-words args "snapshots"))
                              (when unclosed (refuse-args model "snapshots" args unclosed) (break [model nil]))
                              # The verb in any case, as command names are, and begun (`fr',
                              # `del'); the names as typed.
                              (def [verb near] (verbs/resolve-choice (get words 0 "") ["list" "switch" "restore" "delete" "rename" "fresh"]))
                              (when verb (put words 0 verb))
                              (cond (or (empty? words) (deep= words @["list"])) (do (open-snapshots-dialog model) [model nil])
                                    (index-of (words 0) ["switch" "restore" "delete" "rename"])
                                    (do (snapshot-verb-typed model words args) [model nil])
                                    (deep= words @["fresh"])
                                    (do (switch-fresh model) [model nil])
                                    # list and fresh take nothing: the words past them are refused.
                                    (index-of (words 0) ["list" "fresh"])
                                    (do (refuse-args model "snapshots" args (verbs/extra-words-text (words 0) (array/slice words 1) (string "/snapshots " (words 0) " takes nothing after it") :command "snapshots")) [model nil])
                                    (do (refuse-args model "snapshots" args
                                                     (verbs/no-such-text "action" (words 0)
                                                                        # Its usage line's choices, so the two never drift.
                                                                        (string "/snapshots takes " (verbs/joined (string/split "|" (string/trim ((slash/find-command "snapshots") :args) "[]")))
                                                                                "; alone, it lists them")
                                                                        :near near))
                                      [model nil])))
                # It ends in the way back: wrapped, never cut before it.
                "snapshot" (bare "snapshot" (fn [model] (admin-call model "image-save" [] (fn [model text error-p] (composer/say-late model (util/capitalized (string/trim text)) :error-p error-p)))))
                # Words after /exit are a slip, not a reason to lose the session.
                # With a turn running (here, or in a session left mid-turn) or a backup it asks
                # a second /exit, as Ctrl+Q does:
                # the line comes back, and Enter on it inside the window quits.
                "exit" (fn [model args]
                         (cond
                           (when-let [refusal (slash/no-args-guard (said-name "exit") args "quits")]
                             (refuse-args model "exit" args refusal) true)
                           [model nil]
                           (and (not (exit-guard/armed? model)) (exit-guard/running-turn-hint model (string "/" (said-name "exit"))))
                           (let [hint (exit-guard/running-turn-hint model (string "/" (said-name "exit")))]
                             (history/replace-composer-text model (string/trimr (typed-line "exit" args)))
                             (put model :suggestion-dismissed (editor/value (model :editor)))
                             (exit-guard/arm! model hint :line (editor/value (model :editor)))
                             [model nil])
                           [model (msg/quit-cmd)]))
                "models" (fn [model args]
                           (if (empty? (string/trim args))
                             (models/open-models-picker model)
                             (models/land-model-named model args typed-name))
                           [model nil])
                "setup" (bare "setup" setup/open-setup)
                "login" (bare "login" (fn [model] (account-login/open-login model)))
                "logout" (bare "logout" account-login/open-logout)
                "cells" (fn [model args]
                          (def words (string/trim (or args "")))
                          # Its one choice in any case, or begun (`ne'), as every command's is.
                          (def first-word (first (string/split " " words)))
                          (def [verb near] (verbs/resolve-choice first-word ["new" "on" "off"]))
                          (cond (empty? words) (do (cells-sheet/open-cells-sheet model) [model nil])
                                (index-of verb ["on" "off"]) (do (switch-cell-typed model verb args) [model nil])
                                (and (nil? verb) (= words first-word)) (do (open-cell-named model args) [model nil])
                                verb
                                (do (cells-sheet/cells-new model ;(format/new-cell-words (string/slice words (length first-word)))) [model nil])
                                (do (refuse-args model "cells" args (verbs/no-such-text "choice" first-word "/cells takes a cell's NAME, on NAME, off NAME, new NAME, or new and what it should do; /cells alone opens the sheet" :near near))
                                  [model nil])))
                "generations" (bare "generations" cells-sheet/open-generations-sheet)
                "settings" (bare "settings" (fn [model] (open-settings model)))
                "gateway" (fn [model args]
                            (def words (util/words args))
                            # The part's word in any case, as command names are, and
                            # begun (`se', `tel') as every command's choice is.
                            (def said (string/ascii-lower (get words 0 "")))
                            (def parts ["setup" ;(map first cs/offered)])
                            (def [begun near] (verbs/resolve-choice said parts))
                            (def part (if (or (= said "setup") (find |(= (cs/channel-id said) ($ 0)) cs/offered)) said (or begun said)))
                            (def channel (find |(= (cs/channel-id part) ($ 0)) cs/offered))
                            (cond
                              (empty? words) (do (open-gateway-dialog model) [model nil])
                              (and (= "setup" part) (<= (length words) 2))
                              (do (channel-setup/open-channel-setup model (get words 1) (when (get words 1) (typed-line "gateway" args))) [model nil])
                              (= "setup" part)
                              (let [named (find |(= (cs/channel-id (string/ascii-lower (words 1))) ($ 0)) cs/offered)]
                                # A channel named right is part of what setup took: the
                                # words after it are what it does not take.
                                (refuse-args model "gateway" args (if named
                                                                    (verbs/extra-words-text (string "setup " (named 0)) (array/slice words 2)
                                                                                            (string "/gateway setup " (named 0) " takes nothing after it")
                                                                                            :command "gateway")
                                                                    (verbs/extra-words-text "setup" (array/slice words 2) "/gateway setup takes one channel"
                                                                                            :command "gateway")))
                                [model nil])
                              # A channel named alone is set up, as the menu's row would.
                              (and (= 1 (length words)) channel)
                              (do (channel-setup/open-channel-setup model (channel 0)) [model nil])
                              channel
                              (do (refuse-args model "gateway" args (verbs/extra-words-text part (array/slice words 1) (string "/gateway " part " sets it up") :command "gateway")) [model nil])
                              # The gateway itself runs from the shell.
                              (index-of part ["on" "off" "status" "start" "stop"])
                              (do (refuse-args model "gateway" args "The gateway runs from the shell: nodecode gateway on keeps it running; /gateway sets a channel up") [model nil])
                              (do (refuse-args model "gateway" args (verbs/no-such-text "part" (words 0) "/gateway setup [CHANNEL] sets a channel up; /gateway alone shows the channels" :near near))
                                [model nil])))})
  (set home/api-call api-call)
  (set home/admin-call admin-call)
  (set home/switch-to switch-to)
  (set models/api-call api-call)
  (set paint/api-call api-call)
  (set setup/admin-call admin-call)
  (set account-login/api-call api-call)
  (set account-login/admin-call admin-call)
  (set account-meter/api-call api-call)
  (set account-meter/lane-call lane-call)
  (set account-meter/switch-to (fn [model sid &opt title] (switch-to model sid (when title |(say-opened $ title)))))
  (set cells-sheet/api-call api-call)
  (set cells-sheet/admin-call admin-call)
  (set cell-panels/api-call api-call)
  (set cell-control/api-call api-call)
  (set tree/navigate navigate)
  (set frame/trigger-hook
       (fn [model k]
         (when-let [entry (cell-control/composer-trigger-command model k)]
           (run-gateway-command model entry "" :trigger (entry :trigger)))))
  (set slash/fallback-names line-shell-commands)
  (set frame/slash-dispatch execute-slash-command)
  handlers)
