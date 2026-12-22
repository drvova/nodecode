# history.janet -- the composer's prompt history ring.
#
# SPDX-License-Identifier: MIT
#
# Port of the prompt-history half of src/tui/history.lisp: newest-first
# entries, dedupe-to-front on submit, a 1000-entry cap, prefix-filtered
# walking -- the draft the walk started from filters which entries Up/Down
# visit and is restored when Down passes the newest match.  Durable across
# restarts as one JSON-encoded prompt per line in ~/.nodecode/composer-history,
# appended on submit and loaded lazily on first recall.
#
# The help dialog and the Ctrl+R history dialog that history.lisp also holds
# are dialogs, and dialogs are the second TUI agent's part (see
# tui/model.janet's overlay stack); this file is what they read.

(import ../json)
(import ../paths)
(import ./editor)

(def max-composer-history-entries "Bound on recallable prompts." 1000)

(var composer-history-path
  "Where submitted prompts persist, one JSON string per line; nil persists
  nothing (tests)."
  :default)

(defn- history-file []
  (if (= composer-history-path :default) (paths/home "composer-history") composer-history-path))

(defn set-composer-history-path! "Point the ring at PATH (nil: no file)." [path]
  (set composer-history-path path))

(defn ensure-composer-history
  "Load the ring from its file on first use; an unreadable line is skipped."
  [model]
  (unless (model :history-loaded)
    (def entries @[])
    (when-let [f (history-file)
               text (try (slurp f) ([_] nil))]
      (each line (string/split "\n" text)
        (when (pos? (length line))
          (def v (try (json/decode line) ([_] nil)))
          (when (string? v) (array/push entries v)))))
    (def newest (reverse entries))
    (put model :prompt-history (array/slice newest 0 (min (length newest) max-composer-history-entries)))
    (put model :history-loaded true)))

(defn reset-history-navigation "End a history walk." [model]
  (put model :history-index nil)
  (put model :history-stash ""))

(defn note-cleared-draft
  "Keep TEXT, a draft Ctrl+C cleared, recallable with Up: dedupe to the
  front, cap, reset the walk -- in this process only, as it was never sent."
  [model text]
  (ensure-composer-history model)
  (def entries @[text ;(filter |(not= $ text) (model :prompt-history))])
  (put model :prompt-history (array/slice entries 0 (min (length entries) max-composer-history-entries)))
  (reset-history-navigation model))

(defn note-submitted-prompt
  "Record TEXT on submit: dedupe to the front, cap, persist, reset the walk."
  [model text]
  (note-cleared-draft model text)
  (when-let [f (history-file)]
    (try (with [out (file/open f :ab)] (file/write out (json/encode text) "\n")) ([_] nil))))

(defn composer-cursor-at-end?
  "Whether the caret sits at the very end of the composer text."
  [ta]
  (and (= (ta :row) (dec (editor/line-count ta)))
       (= (ta :col) (length (last (ta :lines))))))

(defn replace-composer-text
  "Install TEXT with the caret at its end."
  [model text]
  (def ta (model :editor))
  (editor/reset ta)
  (editor/insert ta text))

(defn- walk-prefix
  "What the entries a walk from DRAFT stops at begin with: DRAFT, or nothing
  when it is a command that did not run (:kept-line), which nobody typed to
  search by."
  [model draft]
  (if (= draft (model :kept-line)) "" draft))

(defn up-hint
  "The key that brings back what was just kept in the history, as a status
  names it: Up over a draft searches by it (walk-prefix)."
  [model]
  (if (empty? (walk-prefix model (editor/value (model :editor)))) "(↑)" "(↑ once the composer is empty)"))

(defn composer-history-previous
  "Walk one entry older; true when the key was consumed.  Declines -- so the
  caret moves instead -- mid-text, with nothing matching, or no history."
  [model]
  (ensure-composer-history model)
  (def ta (model :editor))
  (when (and (not (empty? (model :prompt-history))) (composer-cursor-at-end? ta))
    (def index (model :history-index))
    (def draft (if index (model :history-stash) (editor/value ta)))
    (def prefix (walk-prefix model draft))
    (def entries (model :prompt-history))
    (var done false)
    (loop [candidate :range [(if index (inc index) 0) (length entries)] :until done]
      (def entry (entries candidate))
      (when (and (string/has-prefix? prefix entry)
                 (not (and (nil? index) (pos? (length draft)) (= entry draft))))
        (when (nil? index) (put model :history-stash draft))
        (replace-composer-text model entry)
        (put model :history-index candidate)
        (set done true)))
    done))

(defn composer-history-next
  "Walk one entry newer, restoring the stashed draft past the newest match;
  true when the key was consumed.  Declines while not navigating."
  [model]
  (when-let [index (model :history-index)]
    (def draft (model :history-stash))
    (def prefix (walk-prefix model draft))
    (def entries (model :prompt-history))
    (var done false)
    (loop [candidate :down-to [(dec index) 0] :until done]
      (def entry (entries candidate))
      (when (string/has-prefix? prefix entry)
        (replace-composer-text model entry)
        (put model :history-index candidate)
        (set done true)))
    (unless done
      (replace-composer-text model draft)
      (reset-history-navigation model))
    true))
