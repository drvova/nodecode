# channel-setup.janet -- /gateway setup in the full-screen TUI: a chat
# channel set up step by step on one panel, each finished step one line
# over the open one.
#
# SPDX-License-Identifier: MIT
#
# Port of the sheet half of src/tui/channel-setup.lisp over the state
# machine nodecode/channel-setup.janet keeps (its steps, calls and words):
# the channel to set up a list, the token a secret field never shown, the
# check's lines with Go on / Paste another token, the wait's clock asking
# again every few seconds, a field's choices a checklist (the all row
# first), a typed field a text field, the end a Close row.  Every step's
# call runs off the loop through the gateway's control surface.
#
# Narrowed, said here: the panel is the docked dialog, not upstream's
# centred sheet with its per-step illustrations.

(import ../channel-setup :as cs)
(import ../util)
(import ../verbs)
(import ./gateway :as gw)
(import ./dialog)
(import ./composer)
(import ./settings-sheet)
(import ../ui/text)
(import ./transcript/layout :as lay)

(def seg lay/seg)
(def row dialog/picker-row)

(defn setup-call
  "A channel-setup CALL over the gateway lane of MODEL: blocks its fiber,
  so only ever run off the loop."
  [model]
  (fn [method path body] (gw/api (model :client) method path body)))

(var make-call
  "(fn [model] -> call): the CALL a walk runs its steps through; the
  gateway lane's (setup-call) unless a test gives its own."
  setup-call)

(defn- hung
  "TEXT wrapped to ROOM, its first row led by LEAD and the rest hung under
  it, in TONE: one part of the summary."
  [text room lead tone &opt lead-tone]
  (def lead-width (text/display-width lead))
  (def hang (string/repeat " " lead-width))
  (seq [[j l] :pairs (text/wrap text (max 8 (- room lead-width)) :soft true)]
    (def head (if (zero? j) lead hang))
    (if (and lead-tone (zero? j)) [(seg :text head :tone lead-tone) (seg :text l :tone tone)]
      [(seg :text (string head l) :tone tone)])))

(defn summary-rows
  "The finished steps, then what the open step says, wrapped to ROOM: a
  part each, a part an array of rows."
  [setup room]
  @[;(seq [[text ok] :in (setup :done)]
       (def [mark tone] (case ok :refused ["✗ " :danger] false ["- " :muted] nil ["- " :muted] ["✓ " :success]))
       (hung text room mark :foreground tone))
    ;(if-let [[text tone] (setup :said)] [(hung text room "" (or tone :danger))] [])])

(defn- wrapped-summary
  "D, a step's dialog, its summary SETUP's finished steps then (LINES room),
  parts of rows: wrapped to the panel's room, wrapped again when a resize
  changes it, a cut for a short panel falling between parts.  LEAD: the
  step's lines come first (a refusal), so a short panel shows why before
  the steps already done."
  [model setup d lines lead]
  (put d :on-width (fn [d panel]
                     (def room (dialog/docked-panel-room panel))
                     (unless (= room (d :summary-room))
                       (put d :summary-room room)
                       (def state (summary-rows setup room))
                       (def parts (if lead [;(lines room) ;state] [;state ;(lines room)]))
                       (put d :summary-state-parts (if lead 0 (length state)))
                       (put d :summary-breaks (reduce |(array/push $0 (+ (last $0) (length $1))) @[0] parts))
                       (put d :summary-rows (array/concat @[] ;parts)))))
  ((d :on-width) d (max 8 (model :term-width)))
  d)

(var refresh nil)

(defn- leave
  "Out of SETUP, its dialog closed: a cell it switched on with nothing saved
  goes off; what was kept of a channel not finished is said.  A step still
  at work leaves once it is answered (act)."
  [model setup]
  (when (and (or (setup :turned-on) (setup :asked-over) (setup :wrote) (setup :refused))
             (not (setup :kept)) (not (setup :busy)))
    (dialog/off-loop model (fn [] (cs/abandon setup))
                     (fn [model r] (when (string? r) (composer/say-late model r :error-p (setup :still-on)))))))

(defn leave-at-quit
  "The shell is quitting: what Esc would do to MODEL's open setup, waited
  for a moment only.  The words to say, or nil."
  [model]
  (when-let [setup (get (dialog/current model) :setup)]
    (try (ev/with-deadline 1 (cs/abandon setup)) ([_] (cs/may-be-on setup)))))

(defn- act
  "Run F (fn [setup]) on SETUP off the loop, then show where it stands.
  TYPED, the field's text F sends: not saved, or with no answer to it, it is
  back in the field."
  [model setup f &opt typed]
  (put setup :busy true)
  (put setup :doing nil)
  (put setup :unsaved nil)
  (refresh model setup)
  (def busy (dialog/current model))
  (dialog/off-loop model (fn [] (f setup))
                   (fn [model r]
                     (put setup :busy nil)
                     (when-let [e (dialog/off-loop-failure r)] (put setup :said [e :danger]))
                     (put setup :unsent (when (or (setup :unsaved) (gw/unheard? (get (setup :said) 0))) typed))
                     (if (not= busy (dialog/current model))
                       # Closed while it worked (Esc, or another dialog over
                       # it): the walk stays closed, and is left now.
                       (leave model setup)
                       (cond
                         (= r :closed) (do (dialog/set-dialog model nil) (leave model setup))
                         # A channel typed on the line that is none on offer:
                         # refused there, the line kept to fix, not asked.
                         (and (setup :line) (setup :unknown))
                         (let [[word near] (setup :unknown)]
                           (dialog/set-dialog model nil)
                           (composer/refuse-line model (setup :line)
                                                 (verbs/no-such-text "channel" (or (setup :typed) word)
                                                                     (string "/gateway setup takes " (verbs/joined (map first (setup :cells))))
                                                                     :near near)))
                         (refresh model setup))))))

(defn- waiting-text "What SETUP's open step waits for on the platform, on one line; nil at any other step." [setup]
  (when (= :wait (setup :step)) (string/replace-all "\n" " " (or (setup :wait) ""))))

(defn step-dialog
  "The open step of SETUP as a dialog."
  [model setup]
  (def title (string "Set up " (cs/channel-label setup)))
  # The header is sized by the panel (dialog/dialog-header-row-count): no
  # blank rows held for a summary not there yet, and on a short window
  # the blanks and the summary's last parts give way, never the step's
  # field or rows.  LINES: what the open step adds under the finished ones.
  (var lines (fn [room] []))
  # A refusal leads the summary: on a short panel the steps done give way.
  (var lead false)
  (def common [:kind :channel-setup :setup setup :on-cancel (fn [model] (leave model setup))])
  (defn close-row [& kv] (row :label "Close" :value :close ;kv))
  (def d (wrapped-summary model setup (cond
    (setup :busy)
    # What it does now, and past a second for how long; a wait asking again
    # goes on saying what it waits for.
    (dialog/picker-dialog :title title :rows @[] :empty-label (or (waiting-text setup) "…") :hint "esc close"
                          :on-tick (fn [_ d]
                                     (def [words since] (or (setup :doing) ["…" (os/clock :monotonic)]))
                                     (def secs (math/floor (- (os/clock :monotonic) since)))
                                     (def shown (string (or (waiting-text setup) words)
                                                        (if (pos? secs) (string " " (util/duration-text secs)) "")))
                                     (unless (= shown (d :empty-label)) (put d :empty-label shown) true)) ;common)
    (= :channel (setup :step))
    (dialog/picker-dialog :title title :context "Which channel?" :hint "enter select  esc close  ↑↓ navigate"
                          :rows (seq [[i [id r]] :pairs (setup :cells)]
                                  # Each channel by whether it is set up, as /settings says it:
                                  # its cell being on is not a channel that answers.
                                  (row :label (cs/display-label id) :value (string (inc i)) :badge (settings-sheet/channel-badge id)))
                          :on-select (fn [model v] (act model setup |(cs/reply $ v)) nil) ;common)
    (index-of (setup :step) [:token :input])
    (let [[noun _ _ set hint] (or (cs/secret setup) ["token"])
          field (setup :field)
          secret (= :token (setup :step))
          # Where the first token comes from, the steps the line view
          # numbers, wrapped under one another over the field; the heading
          # one part with the first step, never shown over none.
          steps (if secret (cs/guide-steps setup) [])
          d (dialog/picker-dialog :title title :input (or (setup :unsent) "")
                                  :input-label (if secret (cs/display-label noun) (string/replace-all "_" " " (field "name")))
                                  :input-secret secret
                                  # A secret already kept says so on the field's own row,
                                  # which every panel height shows; the context under it
                                  # gives way to the guide on a short one.
                                  :input-placeholder (when (and secret set)
                                                       (if (setup :check-failed) "kept, refused: paste another"
                                                         "kept: Enter keeps it"))
                                  # The context names only what that row cannot: the
                                  # shape of a token to paste, and where it is kept.
                                  :input-context (if secret
                                                   (string (if (and set (not (setup :check-failed))) "or paste a new one: " "")
                                                           (if hint (string hint "…, ") "") "kept in a 0600 file, never shown")
                                                   (or (field "doc") ""))
                                  # A guide taller than the panel pages with
                                  # PgUp/PgDn while the field keeps the keys.
                                  :summary-scrolls true
                                  :hint "enter save  esc close" ;common)]
      (set lines (fn [room]
                   (def parts (seq [[i step] :pairs steps] (hung step room (string/format "  %d. " (inc i)) :foreground)))
                   (when (pos? (length parts))
                     (array/insert (parts 0) 0 ;(hung (string "On " (cs/channel-label setup) "'s side first:") room "" :muted)))
                   parts))
      (put d :on-input (fn [model typed]
                         (def text (when typed (string/trim typed)))
                         (cond
                           (nil? text) (do (dialog/set-dialog model nil) (leave model setup))
                           # Nothing pasted and nothing to keep: said under the
                           # field, where the next keystroke takes it back.  An
                           # earlier token's refusal goes, as an answer's would.
                           (and secret (empty? text) (or (not set) (setup :check-failed)))
                           (do
                             (put setup :unsent nil)
                             (when (setup :said) (put setup :said nil) (refresh model setup))
                             (dialog/dialog-input-refuse (dialog/current model) (string "Paste the " noun " first")))
                           (act model setup |(cs/reply $ text) text))))
      d)
    (= :check (setup :step))
    (let [failed (setup :check-failed)
          # A refusal is read whole, wrapped to the panel's row; a check
          # that read the token is a list of short lines, kept as they are.
          tone (if failed :danger :muted)]
      (set lead failed)
      (set lines (fn [room]
                   (seq [l :in (setup :check)]
                     (if failed (hung l room "  " tone) @[[(seg :text (string "  " l) :tone tone)]]))))
      (dialog/picker-dialog :title title :context (if failed "The check refused the token" "What the token sees")
                          :rows (if failed @[(row :label "Paste another token" :value "e")]
                                  @[(row :label "Go on" :value "") (row :label "Paste another token" :value "e")])
                          :on-select (fn [model v] (act model setup |(cs/reply $ v)) nil)
                          :summary-scrolls true ;common))
    (= :wait (setup :step))
    (let [since (os/clock :monotonic)
          d (dialog/picker-dialog :title title :context "Waiting" :rows @[]
                                  :empty-label (waiting-text setup)
                                  :hint (string "asking again every " cs/poll-seconds " s  esc close") ;common)]
      (put d :on-tick (fn [model d]
                        (when (and (not (setup :busy)) (>= (- (os/clock :monotonic) since) cs/poll-seconds))
                          (act model setup |(cs/offer $ true))
                          true)))
      d)
    (= :pick (setup :step))
    (let [field (setup :field)
          choices (setup :choices)
          d (dialog/picker-dialog :title title :context (string/replace-all "_" " " (field "name")) :subtitle (or (field "doc") "")
                                  :hint "space tick  enter save  esc close  ↑↓ navigate" ;common)]
      (defn rows []
        (put d :rows @[(row :label (string (if (and (not (empty? choices)) (all |(index-of ($ 0) (setup :picked)) choices)) "[x] " "[ ] ")
                                           "all " (length choices)) :value 0)
                       ;(seq [[i [id lbl]] :pairs choices]
                          (row :label (string (if (index-of id (setup :picked)) "[x] " "[ ] ") (cs/choice-name lbl)) :value (inc i) :detail id))
                       (row :label "Keep it as it is" :value :keep)])
        (dialog/forget-visible-memo d))
      (rows)
      (put d :on-space (fn [model d]
                         (when-let [r (dialog/picker-highlighted-row d)]
                           (put setup :picked (cs/toggle-pick choices (setup :picked) (r :value)))
                           (rows))
                         true))
      (put d :on-select (fn [model v] (act model setup |(cs/reply $ (if (= v :keep) "-" ""))) nil))
      d)
    (= :start (setup :step))
    (dialog/picker-dialog :title title :rows @[] :empty-label "Starting the channels…" ;common)
    (= :launch-failed (setup :step))
    # The channel was set up but did not connect: no Done; why, in red,
    # and a way back to the token and the fields before Close.
    (do
      (set lines (fn [room] [(hung (or (setup :failure) "") room "  " :danger)]))
      (dialog/picker-dialog :title (string (cs/channel-label setup) " did not connect")
                            :hint "enter select  esc close  ↑↓ navigate"
                            :rows @[(row :label "Fix it" :value "f" :detail "the tokens and the fields again, each as it stands")
                                    (close-row)]
                            :on-select (fn [model v] (if (= v :close) nil (do (act model setup |(cs/reply $ v)) nil)))
                            ;common))
    (= :loading (setup :step))
    # Its first calls failed: nothing is set up, and Try again (or the
    # gateway's return) starts over.
    (let [d (dialog/picker-dialog :title (string title " · could not start") :hint "enter select  esc close  ↑↓ navigate"
                                  :rows @[(row :label "Try again" :value :again) (close-row)]
                                  :on-select (fn [model _] (leave model setup) nil) ;common)]
      # Why it could not start has been read: it is not the next step's.
      (put d :refresh (fn [model] (put setup :said nil) (act model setup cs/start)))
      d)
    (dialog/picker-dialog :title title :context "Done" :hint "enter close"
                          :rows @[(close-row :detail (if (setup :channel) (string "change it any time: /gateway setup " (setup :channel)) ""))]
                          :on-select (fn [model _] (leave model setup) nil) ;common))
    # Read after the step has set its own.
    lines lead))
  # What was refused for want of a connection reads as it is once that is
  # back, the step and what is typed in it left alone.
  (when-let [now (and (nil? (d :refresh)) (gw/back-now (get (setup :said) 0)))]
    (put d :refresh (fn [model]
                      (put setup :said [now :danger])
                      (put d :summary-room nil)
                      ((d :on-width) d (max 8 (model :term-width))))))
  d)

(set refresh
     (fn [model setup] (dialog/set-dialog model (step-dialog model setup))))

(varfn open-channel-setup
  "/gateway setup [CHANNEL]: the walk over the organism's control surface.
  LINE, the command as typed: a CHANNEL that is none on offer is refused
  on it, the line kept, rather than asked for."
  [model &opt channel line]
  (def setup (cs/new-setup (make-call model) channel))
  (when line (put setup :line line) (put setup :typed channel))
  (act model setup cs/start)
  nil)
