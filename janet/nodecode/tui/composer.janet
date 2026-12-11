# composer.janet -- the composer: its status, pastes, the @file lane and
# the painted box.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/composer.lisp's core (composer status, paste capture and
# expansion, the @ workspace-path suggestions with their ghost and
# dropdown) and frame.lisp's composer-rows (the boxed composer, its steer
# rail and key chips, the single-line mode of short windows).
#
# Narrowed: the slash dropdown (slash.lisp, the command catalog) belongs to
# the second agent's port; cell-offered sigil lanes (composer-lanes.lisp)
# need gateway lane catalogs the Janet organism does not publish, so only
# the built-in @ file lane is offered; image pastes are not staged (the
# Janet start_turn takes text).

(import ./theme)
(import ./editor)
(import ./keys)
(import ./model :as m)
(import ./transcript/layout :as lay)

(def seg lay/seg)

# --------------------------------------------------------------- the status

(def selection-copy-failed-hint
  "Copy failed: no clipboard path worked here. Shift+drag selects with the terminal's own selection")

(defn composer-draft "The composer's text." [model] (editor/value (model :editor)))

(defn status-text-lines "TEXT's lines at WIDTH, each wrapped, a blank line kept." [text width]
  (mapcat |(let [w (theme/wrapped-lines $ (max 1 width))] (if (empty? w) @[""] w))
          (string/split "\n" text)))

(defn show-status
  "Say TEXT in the composer status (a failure with ERROR-P); nil or empty
  takes it down.  A failure or a several-line answer is held until the
  composer moves off the draft it was said over; news stands 5 seconds.
  Text taller than the composer may grow is cut to what fits, the last line
  saying how many lines were cut."
  [model text &named error-p]
  (def text (and (bytes? text) (string/trimr text)))
  (def width (m/composer-text-width (model :term-width)))
  (def lines (and text (pos? (length text)) (status-text-lines text width)))
  (if (not lines)
    (put model :composer-status nil)
    (let [cap (max 1 (m/composer-max-rows (model :term-height)))
          shown (if (> (length lines) cap)
                  (string (string/join (array/slice lines 0 (dec cap)) "\n")
                          "\n… " (- (length lines) cap -1) " more lines")
                  text)]
      (put model :composer-status
           @{:text shown :error-p (truthy? error-p) :held (truthy? (or error-p (> (length lines) 1)))
             :draft (composer-draft model) :born (os/clock :monotonic)})))
  nil)

(defn active-status
  "The composer status while it stands, else nil."
  [model]
  (when-let [s (model :composer-status)]
    (if (if (s :held) (= (s :draft) (composer-draft model)) (< (- (os/clock :monotonic) (s :born)) 5))
      s
      (do (put model :composer-status nil) nil))))

(defn composer-status-lines
  "[lines under status] of the status at WIDTH, or nil: every status over an
  empty composer, under a draft only a held one."
  [model width]
  (def s (active-status model))
  (def empty (= "" (composer-draft model)))
  (when (and s (or empty (s :held)))
    [(status-text-lines (s :text) width) (not empty) s]))

(defn note-status-rows
  "Record on MODEL the composer rows its status asks for this frame (read
  by model/composer-visible-rows): the status's lines over an empty
  composer, the draft plus them under one."
  [model]
  (def columns (if (m/shell-footer? (model :term-height)) (m/composer-text-width (model :term-width)) (max 1 (- (model :term-width) 2))))
  (put model :status-rows
       (when-let [[lines under] (composer-status-lines model columns)]
         (if under (+ (editor/height (model :editor)) (length lines)) (length lines)))))

# --------------------------------------------------------------- pastes

(defn attach-composer-paste
  "Insert pasted TEXT: verbatim when small, else a `[Paste #N] ' marker
  whose content is expanded at submit.  True when anything landed."
  [model text]
  (def normalized (keys/normalize-pasted-text (or text "")))
  (when (pos? (length normalized))
    (if (or (> (length normalized) keys/paste-collapse-max-chars)
            (> (inc (length (string/find-all "\n" normalized))) keys/paste-collapse-max-lines))
      (let [id (inc (model :paste-counter))]
        (put model :paste-counter id)
        (editor/insert (model :editor) (string "[Paste #" id "] "))
        (array/push (model :pastes) [id normalized]))
      (editor/insert (model :editor) normalized))
    true))

(defn attach-composer-prompt
  "Put TEXT, a prompt the command line gave, in the composer exactly:
  verbatim when a paste would land unchanged, else a `[Paste #N]' marker
  whose stash is TEXT itself."
  [model text]
  (if (and (= text (keys/normalize-pasted-text text))
           (<= (length text) keys/paste-collapse-max-chars)
           (<= (inc (length (string/find-all "\n" text))) keys/paste-collapse-max-lines))
    (editor/insert (model :editor) text)
    (let [id (inc (model :paste-counter))]
      (put model :paste-counter id)
      (editor/insert (model :editor) (string "[Paste #" id "]"))
      (array/push (model :pastes) [id text]))))

(defn expand-composer-pastes
  "TEXT with every stored `[Paste #N]' marker replaced by its content."
  [model text]
  (def stash (model :pastes))
  (def peg (peg/compile ~(% (any (+ (/ (<- (* "[Paste #" (some :d) "]"))
                                       ,(fn [marker] (or (when-let [p (find |(= marker (string "[Paste #" ($ 0) "]")) stash)] (p 1))
                                                         marker)))
                                    (<- 1))))))
  (in (peg/match peg text) 0))

(defn clear-composer-attachments "Drop stored pastes after a submit." [model]
  (array/clear (model :pastes)))

# ---------------------------------------------------------- the @ file lane

(def dropdown-max-rows "Suggestion rows the dropdown shows." 8)

(defn composer-token
  "[start filter] of the @ token the caret ends, or nil."
  [model]
  (def ed (model :editor))
  (def line ((ed :lines) (ed :row)))
  (def col (ed :col))
  (var s col)
  (while (and (pos? s) (not (theme/blank-byte? (in line (dec s))))) (-- s))
  (when (and (< s col) (= (chr "@") (in line s)))
    [s (string/slice line (inc s) col)]))

(defn file-suggestions
  "The @ lane's rows for FILTER: [path ...] ranked by the search score,
  the catalog walked once per token."
  [model filter]
  (unless (model :file-catalog)
    (put model :file-catalog (try (keys/workspace-file-catalog (os/cwd)) ([_] @[]))))
  (def scored (seq [p :in (model :file-catalog)
                    :let [s (if (empty? filter) 0 (keys/search-score filter [p]))]
                    :when s]
                [s p]))
  (map |($ 1) (array/slice (sort-by |(- ($ 0)) scored) 0 (min dropdown-max-rows (length scored)))))

(defn composer-suggestions
  "The dropdown's rows for the composer's live text, or nil."
  [model]
  (when-let [[_ filter] (and (not= (model :suggestion-dismissed) (composer-draft model)) (composer-token model))]
    (def rows (file-suggestions model filter))
    (unless (empty? rows) rows)))

(defn accept-suggestion
  "Replace the @ token with the selected path and a space.  True when one
  was accepted."
  [model]
  (when-let [rows (composer-suggestions model)
             [start _] (composer-token model)]
    (def pick (rows (% (or (model :suggestion-selection) 0) (length rows))))
    (def ed (model :editor))
    (def line ((ed :lines) (ed :row)))
    (put (ed :lines) (ed :row) (string (string/slice line 0 (inc start)) (string/slice line (ed :col))))
    (put ed :col (inc start))
    (put ed :epoch (inc (ed :epoch)))
    (editor/insert ed (string pick " "))
    (put model :suggestion-selection 0)
    true))

(defn composer-dropdown-key
  "Move the dropdown's selection for :up / :down, accept for :tab.  True
  when the key was the dropdown's."
  [model key]
  (when-let [rows (composer-suggestions model)]
    (def n (length rows))
    (def sel (or (model :suggestion-selection) 0))
    (case key
      :up (do (put model :suggestion-selection (% (+ sel n -1) n)) true)
      :down (do (put model :suggestion-selection (% (inc sel) n)) true)
      :tab (accept-suggestion model))))

(defn composer-ghost-remainder
  "The selected suggestion's remainder past the typed filter, dim after the
  caret, or nil."
  [model]
  (when-let [rows (composer-suggestions model)
             [_ filter] (composer-token model)]
    (def pick (rows (% (or (model :suggestion-selection) 0) (length rows))))
    (when (and (string/has-prefix? filter pick) (> (length pick) (length filter)))
      (string/slice pick (length filter)))))

(defn dropdown-rows
  "The suggestion panel docked under the composer: one row per path, the
  selected one lit."
  [model width bg]
  (when-let [rows (composer-suggestions model)]
    (def sel (% (or (model :suggestion-selection) 0) (length rows)))
    (def indent (+ (m/composer-left-margin (model :term-height)) (m/composer-text-indent (model :term-height))))
    (seq [[i p] :pairs rows]
      (lay/render-row [(seg :text (lay/spaces indent))]
                      [(seg :text (string "@" p) :tone (if (= i sel) :accent :muted) :bold (= i sel))]
                      bg width))))

# ------------------------------------------------------------- the box

(defn steer-key-segs "Enter steers, the queue key queues: filled caps before their verbs." [model]
  (mapcat (fn [[action verb]]
            (if-let [chord (first (get (model :keymap) action []))]
              [(seg :text (string " " (string/ascii-lower (keys/key-chord-label chord)) " ") :tone :key-chip)
               (seg :text (string " " verb "  ") :tone :muted)]
              []))
          [[:submit "steer"] [:submit-turn-queue "queue"]]))

(defn- surface-row
  "SEGS over the box SURFACE, filled out to COLS columns, every tone forced
  onto the surface."
  [segs cols surface]
  (lay/render-row [] (map |(merge $ {:ground nil}) segs) surface cols))

(defn- force-surface [segs surface]
  (string/join (map |(lay/seg-render $ surface :force-bg true) segs) ""))

(defn composer-rows
  "The composer band: on 12+ rows the box (a pad row, the text rows, a pad
  row naming the keys while steering, the lines scrolled out of view
  counted on the pads), else one full-width row.  Returns painted rows."
  [model width height bg]
  (def ed (model :editor))
  (def value (editor/value ed))
  (def typed (pos? (length value)))
  (def steering (and typed (model :turn-in-flight)))
  (def tone (cond steering :composer-steer typed :user-block :composer))
  (def surface (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone tone) :bg)))
  (def columns (if (m/shell-footer? height) (m/composer-text-width width) (max 1 (- width 2))))
  (def status-info (composer-status-lines model columns))
  (def [status-lines under status] (or status-info [nil nil nil]))
  (def hint-tone (if (and status (status :error-p)) :danger :muted))
  (def ta-lines (editor/visible-lines ed))
  (def ta-lines (if (and status (not under)) status-lines ta-lines))
  (def under-lines (if under (array/slice status-lines 0 (min (length status-lines)
                                                              (max 1 (- (m/composer-max-rows height) (max 1 (editor/height ed))))))
                     @[]))
  (def ghost (composer-ghost-remainder model))
  (def indent (m/composer-text-indent height))
  (defn run [line &opt run-tone] (seg :text (string (lay/spaces indent) line) :tone (or run-tone tone)))
  (defn row [cols & segs]
    (def content (string/join (map |(lay/seg-render $ surface :force-bg true) (lay/clip-segs segs cols :mark "…")) ""))
    (lay/pad-frame-row content (min cols (lay/segs-display-width segs)) cols surface))
  (if (m/shell-footer? height)
    (let [side (string (lay/blank-frame-row 1 bg)
                       (if steering (lay/seg-render (seg :text "▐" :tone :tool) bg) (lay/blank-frame-row 1 bg)))
          keys (when steering (steer-key-segs model))
          box (m/composer-box-width width)
          right (lay/blank-frame-row (- width 2 box) bg)
          visible-count (min (length ta-lines) (- (m/composer-visible-rows model) (length under-lines)))
          [above below] (editor/hidden-lines ed)
          pad (fn [n where] (if (pos? n) [(run (string "+" n " line" (if (= n 1) "" "s") " " where) :muted)] []))
          rows @[]]
      (array/push rows (pad above "above"))
      (for i 0 (max 1 visible-count)
        (def line (get ta-lines i ""))
        (array/push rows
                    (cond (and status (not under)) [(run line hint-tone)]
                          (and ghost (= i (dec visible-count))) [(run line) (seg :text ghost :tone :muted :dim true)]
                          [(run line)])))
      (each l under-lines (array/push rows [(run l hint-tone)]))
      (array/push rows (pad below "below"))
      (seq [[i segs] :pairs rows]
        (string side
                (if (and keys (= i (dec (length rows))))
                  (let [room (- box (lay/segs-display-width keys))]
                    (if (>= room (+ 2 (lay/segs-display-width segs)))
                      (string (row room ;segs) (lay/render-row [] keys surface (- box room)))
                      (row box ;segs)))
                  (row box ;segs))
                right)))
    @[(if (and status (not under))
        (row width (run (first ta-lines) hint-tone))
        (row width (run (first ta-lines))))]))
