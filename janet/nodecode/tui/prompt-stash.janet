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
# Narrowed: prime queues a new head in front of an unrestored draft; here
# a switch always empties the composer before restoring, so a session's
# draft is always restored on its opening and one draft per session is
# all there is to keep.

(import ./editor)
(import ./history)
(import ./composer)

(def restored-status "What the composer says over a draft put back." "Draft restored")

(defn- stashes [model] (model :prompt-stashes))

(defn stash-draft
  "Keep the composer's draft, with its pastes and pictures, under
  SESSION-ID and empty the composer; true when there was a draft."
  [model session-id]
  (def ed (model :editor))
  (unless (or (nil? session-id) (editor/empty-editor? ed))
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
    (put model :pending-images (array/concat @[] (or (model :pending-images) @[]) (s :images)))
    (history/reset-history-navigation model)
    (composer/show-status model restored-status)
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
