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
# The dropdown carries two lanes (composer.lisp composer-suggestions-for):
# the slash catalog (tui/slash.janet) owns a `/` draft, the @ workspace
# path lane takes the rest.  Narrowed: cell-offered sigil lanes (composer-lanes.lisp)
# need gateway lane catalogs the Janet organism does not publish, so only
# the built-in @ file lane is offered; image pastes are not staged (the
# Janet start_turn takes text).

(import ./theme)
(import ./editor)
(import ./keys)
(import ./model :as m)
(import ./slash)
(import ./composer-lanes :as lanes)
(import ./select)
(import ./transcript/layout :as lay)

(def seg lay/seg)

# --------------------------------------------------------------- the status

(def selection-copy-failed-hint
  "Copy failed: no clipboard path worked here. Shift+drag selects with the terminal's own selection")

(defn composer-draft "The composer's text." [model] (editor/value (model :editor)))

(defn status-text-lines "TEXT's lines at WIDTH, each wrapped, a blank line kept." [text width]
  (mapcat |(let [w (theme/wrapped-lines $ (max 1 width))] (if (empty? w) @[""] w))
          (string/split "\n" text)))

(var answer-list-hook
  "(fn [model text title]) opening TEXT too tall for the composer as a list
  (tui/dialog.janet's Answer picker)."
  nil)

(defn show-status
  "Say TEXT in the composer status (a failure with ERROR-P); nil or empty
  takes it down.  A failure or a several-line answer is held until the
  composer moves off the draft it was said over; news stands 5 seconds.
  Text taller than the composer may grow opens as a searchable list titled
  TITLE (the Answer picker) while no dialog is open; under one it is cut to
  what fits, the last line saying how many lines were cut."
  [model text &named error-p title]
  (def text (and (bytes? text) (string/trimr text)))
  (def width (m/composer-text-width (model :term-width)))
  (def lines (and text (pos? (length text)) (status-text-lines text width)))
  (cond
    (not lines)
    (put model :composer-status nil)
    # Taller than the composer may grow, while no dialog is open: a list
    # titled TITLE, the Answer picker.
    (and answer-list-hook (nil? (model :dialog))
         (> (length lines) (m/composer-max-rows (model :term-height))))
    (do (put model :composer-status nil)
      (answer-list-hook model text (or title "Answer")))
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
  (def sigil (lanes/composer-sigil model "file"))
  (when (and sigil (< s col) (= (sigil 0) (in line s)))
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

(defn- editor-at-end? [ed]
  (and (= (ed :row) (dec (length (ed :lines)))) (= (ed :col) (length (last (ed :lines))))))

(defn slash-suggestion-rows
  "The slash lane's rows for the composer's TEXT: one per catalog entry
  whose name or alias the typed /prefix starts, nil when none."
  [model text]
  (when-let [entries (slash/suggestions text)]
    (def typed (string/slice text 1))
    (unless (empty? entries)
      (seq [e :in entries]
        (def alias (find |(string/has-prefix? (string/ascii-lower typed) $) (e :aliases)))
        (def via (if (and alias (not (string/has-prefix? (string/ascii-lower typed) (e :name)))) alias nil))
        @{:source :slash :entry e :text (slash/command-label e)
          :alias (if (empty? (e :aliases)) "" (string/join (map |(string "/" $) (e :aliases)) ", "))
          :detail (e :description)
          :remainder (let [n (or via (e :name))]
                       (if (string/has-prefix? (string/ascii-lower typed) n) (string/slice n (length typed)) ""))}))))

(defn composer-suggestions
  "The dropdown's rows for the composer's live text, or nil: the slash
  catalog owns a `/` draft outright, the @ file lane takes the rest."
  [model]
  (def text (composer-draft model))
  (unless (or (= (model :suggestion-dismissed) text) (model :dialog))
    (or (slash-suggestion-rows model text)
        (when-let [[lane token] (and (editor-at-end? (model :editor)) (lanes/composer-active-lane model text))]
          (def rows (lanes/lane-token-suggestions model lane token text))
          (unless (empty? rows) (array/slice rows 0 (min (length rows) 64))))
        (when-let [[_ filter] (composer-token model)]
          (def rows (file-suggestions model filter))
          (unless (empty? rows)
            (seq [p :in rows]
              @{:source :file :text (string (lanes/composer-sigil model "file") p) :path p :detail "" :alias ""
                :remainder (if (string/has-prefix? filter p) (string/slice p (length filter)) "")}))))))

(defn selected-suggestion "The highlighted row of the live lane, else nil." [model]
  (when-let [rows (composer-suggestions model)]
    (rows (% (or (model :suggestion-selection) 0) (length rows)))))

(defn accept-suggestion
  "Complete the highlighted row: a slash row rewrites the composer with the
  canonical /name alone, an @ row replaces the token with its path and a
  space.  True when one was accepted."
  [model]
  (when-let [pick (selected-suggestion model)]
    (def ed (model :editor))
    (case (pick :source)
      :slash (do (editor/reset ed) (editor/insert ed (pick :text)))
      # A lane row replaces the token after its sigil with its text and a space.
      :lane (let [line ((ed :lines) (ed :row))
                  start (max 0 (- (ed :col) (length (pick :replace))))]
              (put (ed :lines) (ed :row) (string (string/slice line 0 start) (string/slice line (ed :col))))
              (put ed :col start)
              (put ed :epoch (inc (ed :epoch)))
              (editor/insert ed (string (pick :text) " ")))
      (when-let [[start _] (composer-token model)]
        (def line ((ed :lines) (ed :row)))
        (put (ed :lines) (ed :row) (string (string/slice line 0 (inc start)) (string/slice line (ed :col))))
        (put ed :col (inc start))
        (put ed :epoch (inc (ed :epoch)))
        (editor/insert ed (string (pick :path) " "))))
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
  "The selected row's remainder past the typed text, dim after the caret
  while it sits at the end of the text, or nil."
  [model]
  (def ed (model :editor))
  (when (and (pos? (length (composer-draft model))) (editor-at-end? ed))
    (when-let [pick (selected-suggestion model)]
      (def r (pick :remainder))
      (when (pos? (length r)) r))))

(defn suggestion-hotkey
  "The chord ROW's command also answers to, or nil."
  [model row]
  (when-let [e (row :entry)]
    (or (when-let [action (e :keybind)
                   chord (first (get (model :keymap) action []))]
          (keys/key-chord-label chord))
        (keys/keybind-line-label (model :keymap) (string "/" (e :name))))))

(defn dropdown-rows
  "The suggestion panel docked under the composer: the windowed rows (eight
  at most) on the composer's surface, the completion target in the
  command-word tone, the selected row's description brightened, a hotkey
  lane at the right, then one padding row."
  [model width bg]
  (when-let [rows (composer-suggestions model)]
    (def height (model :term-height))
    (def count (length rows))
    (def room (max 0 (- height (m/shell-overhead height (m/composer-visible-rows model)) 1)))
    (def panel (min (inc (min count dropdown-max-rows)) room))
    (when (>= panel 2)
      (def visible (dec panel))
      (def sel (% (or (model :suggestion-selection) 0) count))
      (def top (max 0 (min (- count visible) (inc (- sel visible)))))
      (def window (array/slice rows top (+ top visible)))
      (def margin (m/composer-left-margin height))
      (def indent (m/composer-text-indent height))
      (def box (m/composer-box-width width))
      (def surface (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone :user-block) :bg)))
      (defn label-width [r] (+ (theme/text-display-width (r :text))
                               (if (pos? (length (r :alias))) (+ 3 (theme/text-display-width (r :alias))) 0)))
      (def widest (max 0 ;(map label-width window)))
      (def hotkeys (map |(suggestion-hotkey model $) window))
      (def key-width (max 0 ;(map |(if $ (theme/text-display-width $) 0) hotkeys)))
      (def bar (> count visible))
      (def [thumb-top thumb-height] (if bar (theme/scrollbar-thumb visible visible count top) [0 0]))
      (defn wrap [inner] (string (lay/blank-frame-row margin bg) inner (lay/blank-frame-row (max 0 (- width margin box)) bg)))
      (defn panel-row [segs right bar-cell]
        (def lane (if bar 5 0))
        (def right-w (if right (lay/segs-display-width right) 0))
        (def room (max 1 (- box lane right-w)))
        (def clipped (lay/clip-segs segs room :mark "…"))
        (def body (string/join (map |(lay/seg-render $ surface :force-bg true) clipped) ""))
        (string (lay/pad-frame-row body (lay/segs-display-width clipped) room surface)
                (if right (string/join (map |(lay/seg-render $ surface :force-bg true) right) "") "")
                (if bar (string (lay/blank-frame-row 2 surface)
                                (if bar-cell (lay/seg-render (seg :text "▐" :tone :muted) surface :force-bg true)
                                  (lay/blank-frame-row 1 surface))
                                (lay/blank-frame-row 2 surface))
                  "")))
      (array/concat
        (seq [[i r] :pairs window]
          (def selected (= (+ top i) sel))
          (def target [:suggestion (+ top i)])
          (def gap (+ 2 (- widest (label-width r))))
          (wrap (panel-row [(seg :text (string (lay/spaces (max 0 (- indent 2))) (if (and (nil? surface) selected) "> " "  ")) :tone :user-block :target target)
                            (seg :text (r :text) :tone :syntax-command :target target)
                            ;(if (pos? (length (r :alias))) [(seg :text (string " (" (r :alias) ")") :tone :muted :target target)] [])
                            (seg :text (lay/spaces gap) :tone :user-block :target target)
                            (seg :text (r :detail) :tone (if selected :user-block :muted) :target target)]
                           (when-let [h (get hotkeys i)]
                             [(seg :text (string (lay/spaces (- key-width (theme/text-display-width h))) h) :tone :muted)])
                           (and bar (<= thumb-top i (+ thumb-top thumb-height -1))))))
        @[(wrap (panel-row [] nil false))]))))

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
  # A lane token paints recognised or unresolved (composer-lanes.janet).
  (def lane-spans (if (and (not status) (not (model :dialog))) (lanes/visible-lane-spans model ta-lines) []))
  (defn text-run [i line]
    (def spans (get lane-spans i []))
    (if (empty? spans) [(run line)]
      [(seg :text (lay/spaces indent) :tone tone)
       ;(lanes/lane-span-segs line spans (fn [t tn] (seg :text t :tone (or tn tone))))]))
  (defn row [cols & segs]
    (def content (string/join (map |(lay/seg-render $ surface :force-bg true) (lay/clip-segs segs cols :mark "…")) ""))
    (lay/pad-frame-row content (min cols (lay/segs-display-width segs)) cols surface))
  (if (m/shell-footer? height)
    (let [side (string (lay/blank-frame-row 1 bg)
                       (if steering (lay/seg-render (seg :text "▐" :tone :tool) bg) (lay/blank-frame-row 1 bg)))
          keys (cond (model :select) (map |(seg :text ($ :text) :tone ($ :tone)) (select/select-key-segs (model :select)))
                     steering (steer-key-segs model))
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
                          (and ghost (= i (dec visible-count))) [;(text-run i line) (seg :text ghost :tone :muted :dim true)]
                          (text-run i line))))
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
