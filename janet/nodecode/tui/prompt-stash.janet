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
# Narrowed: prime queues a new head in front of an unrestored draft; here
# a switch always empties the composer before restoring, so a session's
# draft is always restored on its opening and one draft per session is
# all there is to keep.

(import ../util)
(import ../json)
(import ../paths)
(import ./editor)
(import ./history)
(import ./composer)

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

(defn stash-draft
  "Keep the composer's draft, with its pastes and pictures, under
  SESSION-ID and empty the composer; true when there was a draft (blanks
  are none)."
  [model session-id]
  (def ed (model :editor))
  (when (editor/no-draft? ed) (editor/reset ed))
  (unless (or (nil? session-id) (editor/no-draft? ed))
    (put (stashes model) session-id
         @{:text (editor/value ed) :row (ed :row) :col (ed :col)
           :pastes (array/slice (model :pastes))
           :images (array/slice (or (model :pending-images) @[]))})
    (editor/reset ed)
    (put model :pastes @[])
    (put model :pending-images @[])
    (history/reset-history-navigation model)
    true))

(defn restore-draft
  "Put SESSION-ID's stashed draft back in an empty composer, the caret
  where it was, and say so; true when one was put back.  A composer that
  holds text keeps it and the stash waits."
  [model session-id]
  (def ed (model :editor))
  (when-let [s (and session-id (editor/empty-editor? ed) (get (stashes model) session-id))]
    (put (stashes model) session-id nil)
    (editor/insert ed (s :text))
    (def row (min (s :row) (dec (editor/line-count ed))))
    (put ed :row row)
    (put ed :col (min (s :col) (length ((ed :lines) row))))
    (put model :pastes (array/concat @[] (model :pastes) (s :pastes)))
    # A paste made next numbers past the markers put back.
    (put model :paste-counter (max (or (model :paste-counter) 0) ;(map |(or (get $ 0) 0) (s :pastes))))
    (put model :pending-images (array/concat @[] (or (model :pending-images) @[]) (s :images)))
    (history/reset-history-navigation model)
    (composer/show-status model (if (s :kept) kept-status restored-status))
    # Held under the draft until it changes: a draft hides a passing status.
    (when-let [st (model :composer-status)] (put st :held true))
    true))

(defn switch-draft
  "Move the composer's draft off FROM onto the stash and put TO's back: a
  switch between two sessions.  The same session (a reattach) keeps the
  composer as it is; a draft typed under no session (the landing screen)
  goes along with the person."
  [model from to]
  (when (not= from to)
    (stash-draft model from)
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
        (put out session-id nil)
        (keep session-id (editor/value ed) (ed :row) (ed :col) (model :pastes))))
    (try
      (do (if (empty? out) (when (os/stat f) (os/rm f))
            (spit f (json/encode out)))
        (and session-id (not (editor/no-draft? ed))))
      ([_] nil))))
