# prompt-stash.janet -- the per-session composer draft stash.
#
# SPDX-License-Identifier: MIT
#
# After prime-agent's prompt_stash.rs: a draft left in the composer when
# the shell switches session (the sessions picker, /resume, /fork, /new)
# belongs to the session it was typed in.  The stash keeps it keyed by the
# session's id, in this process only, and the session's next opening puts
# it back -- text, caret, and the `[Paste #N]' contents and staged
# `[Image #N]' pictures its markers name (both live on the model, not the
# editor, so they travel with it).
#
# A draft left when the shell quits is kept on disk, under the session
# it was typed in (~/.nodecode/drafts), and put back when that session
# opens in a later shell; staged pictures are not kept.
#
# What is typed on the way to a session (/clear, /fork, /resume, and until
# its replay lands) goes there: see `on the way to a session' below.
#
# Narrowed: prime queues a new head in front of an unrestored draft; here
# a switch always empties the composer before restoring, so a session's
# draft is always restored on its opening and one draft per session is
# all there is to keep.

(import ../util)
(import ../json)
(import ../paths)
(import ../verbs)
(import ./editor)
(import ./history)
(import ./composer)
(import ./model :as m)
(import ./slash)

(def restored-status "What the composer says over a draft put back." "Draft restored")
(def kept-status "What the composer says over a draft a quit left." "Your draft from last time is back")

(var drafts-path
  "Where drafts left at a quit persist, a JSON object by session id; nil
  persists nothing (tests)."
  :default)

(defn set-drafts-path! "Point the kept drafts at PATH (nil: no file)." [path]
  (set drafts-path path))

(defn- drafts-file []
  (if (= drafts-path :default) (paths/home "drafts") drafts-path))

(defn- stashes [model] (model :prompt-stashes))

(defn take-draft
  "The composer's draft, its caret, pastes and pictures, taken out of it;
  nil when it holds none (blanks are none, and go)."
  [model]
  (def ed (model :editor))
  (if (editor/no-draft? ed) (do (editor/reset ed) nil)
    (let [draft @{:text (editor/value ed) :row (ed :row) :col (ed :col)
                  :pastes (array/slice (model :pastes))
                  :images (array/slice (or (model :pending-images) @[]))}]
      (editor/reset ed)
      (put model :pastes @[])
      (put model :pending-images @[])
      (history/reset-history-navigation model)
      draft)))

(defn put-draft
  "Put DRAFT, one take-draft gave, in an empty composer, the caret where it
  was."
  [model draft]
  (def ed (model :editor))
  (editor/insert ed (draft :text))
  (def row (min (draft :row) (dec (editor/line-count ed))))
  (put ed :row row)
  (put ed :col (min (draft :col) (length ((ed :lines) row))))
  (put model :pastes (array/concat @[] (model :pastes) (draft :pastes)))
  # A paste made next numbers past the markers put back.
  (put model :paste-counter (max (or (model :paste-counter) 0) ;(map |(or (get $ 0) 0) (draft :pastes))))
  (put model :pending-images (array/concat @[] (or (model :pending-images) @[]) (draft :images)))
  (history/reset-history-navigation model))

(defn- joined
  "OLDER and NEWER as one draft, a blank line between, the caret NEWER's;
  either may be nil."
  [older newer]
  (cond (nil? older) newer
        (nil? newer) older
        (let [lead (string (older :text) "\n\n")]
          @{:text (string lead (newer :text))
            :row (+ (newer :row) (dec (length (string/split "\n" lead)))) :col (newer :col)
            :pastes (array/concat @[] (older :pastes) (newer :pastes))
            :images (array/concat @[] (older :images) (newer :images))})))

(defn- runs?
  "Whether TEXT is a command line, `/' or `!': no words for the model."
  [text]
  (or (string/has-prefix? "!" text) (truthy? (slash/parse-slash-input text))))

(defn typing-command?
  "Whether the composer holds a command its user is at: nothing is put
  before it or in its place.  One kept there because it did not run
  (:kept-line) is only waiting."
  [model]
  (def draft (editor/value (model :editor)))
  (and (runs? draft) (not= draft (model :kept-line))))

(defn give-back
  "Put DRAFTS, lines sent or held that no session took, back in the
  composer, oldest first, ahead of the draft there.  A command line among
  several pieces is no words for the model: it goes to the history (Up),
  as a cleared draft does.  Where a command is being typed DRAFTS go there
  instead, all of them, and the composer stays as it is; ASKED for with a
  key (Esc), they come back even so.  => [N KEPT], how many of DRAFTS are
  in the composer and the drafts that went to the history."
  [model drafts &opt asked]
  (def typing (and (not asked) (typing-command? model)))
  (def draft (unless typing (take-draft model)))
  (def all [;drafts ;(if draft [draft] [])])
  (def words (if typing [] (filter |(or (= 1 (length all)) (not (runs? ($ :text)))) all)))
  (def kept (filter |(not (index-of $ words)) all))
  (each d kept (history/note-cleared-draft model (composer/expand-composer-pastes d (d :text))))
  (when-let [back (reduce joined nil words)]
    (put-draft model back)
    # A line held that is a command, back alone: kept as a refused one is.
    (when (and (nil? draft) (runs? (back :text))) (composer/note-kept-line model)))
  [(count |(index-of $ words) drafts) kept])

(defn give-back-to-name
  "give-back's DRAFTS, those that went to the history waiting in :not-run
  to be named (say-not-run)."
  [model drafts]
  (def [_ kept] (give-back model drafts))
  # Not the composer's own draft: it may be the very line the move answers.
  (put model :not-run [;(or (model :not-run) []) ;(filter |(index-of $ drafts) kept)]))

(defn- lines-named "The lines of DRAFTS as a status names them, a prompt in quotes, the third and on counted past three." [drafts]
  (def [a b & more] (map |(let [t (util/clip-ellipsis (util/first-line (string/trim ($ :text))) 40)]
                            (if (runs? t) t (verbs/curly t)))
                         drafts))
  (util/and-list (if (> (length more) 1) [a b (string (length more) " more")] (filter truthy? [a b ;more]))))

(defn say-given-back
  "LEAD (`Not sent') and where the lines GIVEN, give-back's answer, are now."
  [model lead [back kept]]
  (def history (unless (empty? kept)
                 (string (lines-named kept) (if (= 1 (length kept)) " is" " are") " kept in history " (history/up-hint model))))
  (composer/show-status
    model
    (string lead ": "
            (cond (nil? history) (if (= 1 back) "it is back in the composer" "they are back in the composer")
                  (zero? back) history
                  (string (if (= 1 back) "your prompt is" "your prompts are") " back in the composer; " history)))
    :held true :wrap true
    # Under a command being typed it stays as the typing goes on.
    :stays (typing-command? model)))

(defn stash-draft
  "Keep the composer's draft, with its pastes and pictures, under
  SESSION-ID and empty the composer; true when there was a draft (blanks
  are none).  One already waiting there stays, ahead of it."
  [model session-id]
  (def ed (model :editor))
  (when (editor/no-draft? ed) (editor/reset ed))
  (unless (or (nil? session-id) (editor/no-draft? ed))
    (put (stashes model) session-id (joined (get (stashes model) session-id) (take-draft model)))
    true))

(defn stash-text
  "Keep TEXT as a draft of SESSION-ID, a session not in view, for its next
  opening."
  [model session-id text]
  (put (stashes model) session-id
       (joined (get (stashes model) session-id)
               @{:text text :row (dec (length (string/split "\n" text)))
                 :col (length (last (string/split "\n" text))) :pastes @[] :images @[]})))

(defn restore-draft
  "Put SESSION-ID's stashed draft back in an empty composer, the caret
  where it was, and say so; true when one was put back.  A composer that
  holds text keeps it and the stash waits."
  [model session-id]
  (def ed (model :editor))
  (when-let [s (and session-id (editor/empty-editor? ed) (get (stashes model) session-id))]
    (put (stashes model) session-id nil)
    (put-draft model s)
    (composer/show-status model (if (s :kept) kept-status restored-status))
    # Held under the draft until it changes: a draft hides a passing status.
    (when-let [st (model :composer-status)] (put st :held true))
    true))

# ------------------------------------------------- on the way to a session
# /clear, /fork and /resume wait for the gateway before the shell stands on
# another session, and a session opened shows nothing until its replay
# lands.  The model's :move is that wait: Enter holds its line for the
# session the user was told they are going to (hold-line), a draft typed
# meanwhile goes along, and a move that fails gives both back.

(defn- say-move
  "Say MODEL's move as work under way, naming the line that waits for it."
  [model]
  (def {:saying saying :held held} (model :move))
  (def more (dec (length held)))
  (composer/show-work model :move
                      (if (empty? held) saying
                        (fn [m] (composer/titled-status m (string saying " · “")
                                                        (util/first-line (string/trim ((first held) :text)))
                                                        (if (pos? more) (string "” and " more " more wait for it") "” waits for it")
                                                        saying)))))

(defn- take-held
  "The lines Enter held for MODEL's move, taken off it; nil for none."
  [model]
  (when-let [move (model :move) held (move :held)]
    (put move :held @[])
    (unless (empty? held) held)))

(defn leaving?
  "Whether the session in view is on its way out: the move asked for has not
  landed yet, and the composer is the next session's."
  [model]
  (truthy? (and (model :move) (not ((model :move) :landed)))))

(defn end-move
  "MODEL's move is over with no session reached, or not the one the held
  lines were for: they go back to the composer, a draft put aside for the
  session meanwhile (leaving?) too, when it holds none.  Those that went
  to the history wait in :not-run to be named (say-not-run)."
  [model]
  (def staying (leaving? model))
  (when-let [held (take-held model)]
    (give-back-to-name model held))
  (when (model :move)
    (put model :move nil)
    (composer/show-work model :move))
  (when staying (restore-draft model (m/session-id model))))

(defn say-not-run
  "Name the lines that went to the history, not the composer (end-move),
  after what MODEL's status says of the move, or alone where it says nothing."
  [model]
  (def lines (or (model :not-run) []))
  (put model :not-run nil)
  (unless (empty? lines)
    (def said (string (lines-named lines) (if (= 1 (length lines)) " was" " were")
                      (if (all |(runs? ($ :text)) lines) " not run" " not sent")))
    (def s (composer/active-status model))
    (if (and s (not (s :work)))
      (let [tail (string " · " said " " (history/up-hint model)) fit (s :fit)]
        (merge-into s {:text (string (s :text) tail) :fit (when fit |(string (fit $) tail)) :wrap true
                       # Under a draft it stays as the typing goes on.
                       :stays (or (s :stays) (not (composer/unoccupied? model)))}))
      # Ambient: a list the move opened instead keeps its keys.
      (composer/show-status model (string said ": kept in history " (history/up-hint model)) :held true :wrap true :ambient true
                            :stays (not (composer/unoccupied? model))))))

(defn begin-move
  "A command asked the gateway for the session the shell goes to next:
  SAYING (`Starting a new session…') stands until it answers, and what is
  typed meanwhile goes along.  A move asked for before it is given up.
  => the move, for arrive."
  [model saying]
  (end-move model)
  (put model :move @{:saying saying :draft (editor/value (model :editor)) :held @[]})
  (say-move model)
  (model :move))

(defn give-up-waiting
  "MOVE has had no answer in its time: the composer is the session in
  view's again, the lines held back in it.  Its answer may still come
  (arrive)."
  [model move]
  (when (and move (= move (model :move)))
    (end-move model)
    (put move :overdue true)))

(defn arrive
  "MOVE's answer is in: true when the shell still waits for it, or gave up
  waiting and stands where it was; false once another move or a session
  picked since took its place."
  [model move]
  (when (and (move :overdue) (nil? (model :move))) (put model :move move))
  (when (= move (model :move))
    (put move :arrived true)
    true))

(defn goes-along?
  "Whether the composer's draft was typed since the move now landing was
  asked for: it goes with the user, not back to the session left."
  [model]
  (def move (model :move))
  (truthy? (and move (move :arrived) (not (move :landed))
                (not= (move :draft) (editor/value (model :editor))))))

(defn leave-other-move
  "The shell goes to SESSION-ID: a move to any other session is given up."
  [model session-id]
  (when-let [move (model :move)]
    (unless (if (move :landed) (= session-id (move :landed)) (move :arrived))
      (end-move model))))

(defn land-move
  "The shell stands on SESSION-ID, asked for its replay: Enter's lines are
  held until it is in (release-move), so none goes above the turns there,
  or starts a turn where one runs."
  [model session-id]
  (unless (model :move) (put model :move @{:saying "Opening the session…" :held @[]}))
  (put (model :move) :landed session-id)
  (if (empty? ((model :move) :held)) (composer/show-work model :move) (say-move model)))

(defn say-opening
  "SAYING (`Opening “X”…') is the work under way till the session the shell
  stands on is drawn (show-work :opening), a line held for it named after."
  [model saying]
  (composer/show-work model :opening saying)
  (when-let [move (model :move)]
    (put move :saying saying)
    (unless (empty? (move :held)) (say-move model))))

(defn hold-line
  "Enter on the way to a session: the composer's line waits for it, to be
  sent as it was entered (QUEUE, Tab's; the menu's row it was on).  True
  when it was held."
  [model &opt queue]
  (when-let [move (model :move)]
    (def picked (model :suggestion-selection))
    (when-let [line (take-draft model)]
      (array/push (move :held) (merge-into line {:picked picked :queue queue}))
      (say-move model)
      true)))

(defn take-back-held
  "Esc: the lines held for MODEL's move are given back, unsent (give-back).
  True when there were any."
  [model]
  (when-let [held (take-held model)]
    (def given (give-back model held true))
    (if ((model :move) :landed) (composer/show-work model :move) (say-move model))
    (say-given-back model "Not sent" given)
    true))

(defn release-move
  "The session in view stands, its turns replayed: MODEL's move to it is
  over.  => the lines it held, or nil.  A replay of the session being left
  (an /undo answered before the /clear behind it) ends no move."
  [model]
  (unless (leaving? model)
    (def held (take-held model))
    (when (model :move)
      (put model :move nil)
      (composer/show-work model :move))
    held))

(defn switch-draft
  "Move the composer's draft off FROM onto the stash and put TO's back: a
  switch between two sessions.  The same session (a reattach) keeps the
  composer as it is; a draft typed under no session (the landing screen)
  goes along with the person, and so does one typed on the way (goes-along?)."
  [model from to]
  (when (not= from to)
    (unless (goes-along? model) (stash-draft model from))
    (restore-draft model to)))

(defn- read-kept []
  (def f (drafts-file))
  (def v (when f (try (json/decode (slurp f)) ([_] nil))))
  (if (dictionary? v) v @{}))

(defn load-kept-drafts
  "Take the drafts a quit left (~/.nodecode/drafts) into the stash, each
  for its session's opening, and put SESSION-ID's back now; true when it
  was.  Taken drafts leave the file: two shells never both put one back."
  [model session-id]
  (def kept (read-kept))
  (when (pos? (length kept))
    (eachp [sid d] kept
      (when (and (string? sid) (dictionary? d) (string? (d "text")) (not (util/blank? (d "text"))) (not (get (stashes model) sid)))
        (put (stashes model) sid
             @{:text (d "text") :row (or (d "row") 0) :col (or (d "col") 0) :kept true
               :pastes (seq [p :in (or (d "pastes") []) :when (and (indexed? p) (number? (get p 0)) (string? (get p 1)))]
                         [(p 0) (p 1)])
               :images @[]})))
    (when-let [f (drafts-file)] (try (os/rm f) ([_] nil))))
  (restore-draft model session-id))

(defn save-kept-drafts
  "Write the composer's draft under SESSION-ID and every stashed one to
  ~/.nodecode/drafts, beside what another shell left there, for a later
  shell to put back; true when the composer's own draft was kept."
  [model session-id]
  # A line held for a session not reached yet is a draft too.
  (end-move model)
  (when-let [f (drafts-file)]
    (def out (read-kept))
    (defn keep [sid text row col pastes]
      (put out sid @{"text" text "row" row "col" col
                     "pastes" (seq [[id t] :in (or pastes [])] [id t])}))
    (eachp [sid s] (stashes model)
      (when (and (string? sid) s) (keep sid (s :text) (s :row) (s :col) (s :pastes))))
    (def ed (model :editor))
    (when session-id
      (if (editor/no-draft? ed)
        (unless (get (stashes model) session-id) (put out session-id nil))
        (let [d (joined (get (stashes model) session-id)
                        @{:text (editor/value ed) :row (ed :row) :col (ed :col) :pastes (model :pastes) :images @[]})]
          (keep session-id (d :text) (d :row) (d :col) (d :pastes)))))
    (try
      (do (if (empty? out) (when (os/stat f) (os/rm f))
            (spit f (json/encode out)))
        (and session-id (not (editor/no-draft? ed))))
      ([_] nil))))
