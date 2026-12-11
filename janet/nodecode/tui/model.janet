# model.janet -- the live TUI model: its slots, the frame geometry, the
# transcript band's scroll window, and the extension points the slash
# commands and dialogs plug into.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/model.lisp.  Upstream's chat-model is a CLOS class; here
# it is a table whose keys are the slot names (kebab-case keywords).  The
# geometry functions are the same arithmetic: the 2-column inset, the
# scroll gutter, the boxed composer from 12 rows, the 30% composer cap.
#
# Extension points (the second agent's interfaces, documented in
# PORTING.md):
#
#   * the overlay stack -- `push-overlay!`, `pop-overlay!`, `top-overlay`.
#     An overlay is a table: :name, and any of
#       :key    (fn [model msg] -> [model cmd] or nil)  owns keys and pastes
#               while it is on top; nil passes the key on to the shell.
#       :mouse  (fn [model msg] -> [model cmd] or nil)
#       :panel  (fn [model width bg] -> painted rows) docked in the
#               composer's place, under the transcript band (a dialog).
#       :frame  (fn [model rows width height] -> rows) painted over the
#               whole composed frame (a sheet).
#       :cursor (fn [model] -> [x y] or nil) where the caret parks.
#       :tick   (fn [model] -> truthy when it owes a frame).
#   * `slash-commands` -- name -> (fn [model args] -> [model cmd] or nil):
#     a typed `/name args` is looked up here first, then falls back to
#     `slash-fallback`, by default the line shell's handlers.
#   * `ingest/event-folds` -- stored event type -> reducer.

(import ./editor)
(import ./keys)
(import ./theme)
(import ./transcript/ingest :as ig)

# ------------------------------------------------------------------ geometry

(defn transcript-text-width
  "Columns transcript rows wrap at: the frame minus the 2-column left inset
  and the 2 the scroll gutter keeps at the right edge."
  [width]
  (max 1 (- width 4)))

(defn composer-box-width "Columns the composer box spans: the transcript's own." [width]
  (transcript-text-width width))

(defn composer-text-inset
  "Columns between the composer box's left edge and its text: the prose gutter."
  []
  ((theme/body-gutter :prose) 2))

(defn shell-footer?
  "Whether the shell carries the footer and the boxed composer (12+ rows)."
  [height]
  (>= height 12))

(defn composer-left-margin "Canvas columns left of the composer." [height]
  (if (shell-footer? height) 2 0))

(defn composer-text-indent "Columns from the composer's left edge to its text." [height]
  (if (shell-footer? height) (composer-text-inset) 2))

(defn composer-text-width
  "Columns the composer's text wraps at: the box less its inset and two
  reserved trailing columns."
  [width]
  (max 1 (- (composer-box-width width) (composer-text-inset) 2)))

(defn shell-overhead
  "Rows the chrome owns around the transcript: blank, header, padding, the
  gap, then the boxed composer's COMPOSER-ROWS between two pad rows, the
  status gap, the footer and the final blank; 7 on short windows."
  [height &opt composer-rows]
  (if (shell-footer? height) (+ 9 (max 1 (or composer-rows 1))) 7))

(defn composer-max-rows
  "The composer growth cap: 30% of the window, at least 5, never past
  HEIGHT - 10; single-line on short windows."
  [height]
  (if (shell-footer? height)
    (max 1 (min (max 5 (math/floor (/ (* height 3) 10))) (- height 10)))
    1))

# ------------------------------------------------------------ the band window

(defn make-band-window
  "The transcript band's scroll model: :lines (painted projected rows),
  :tail (live chrome under them), :height, :top (the requested first row)."
  [&named height]
  @{:lines @[] :tail @[] :plains @[] :tail-plains @[] :refs @[] :tail-refs @[]
    :count 0 :base-count 0 :height (or height 1) :top 0})

(defn band-window-max-offset "The last scroll offset." [w]
  (max 0 (- (w :count) (w :height))))

(defn band-window-offset "The first source row, clamped to the content." [w]
  (max 0 (min (w :top) (band-window-max-offset w))))

(defn set-band-window-offset "Scroll to OFFSET, clamped." [w offset]
  (put w :top (max 0 (min offset (band-window-max-offset w)))))

(defn band-window-set-lines
  "Replace the content with LINES (and PLAINS, REFS) followed by the TAIL
  lanes; an offset past the new end clamps."
  [w lines plains refs &opt tail tail-plains tail-refs]
  (put w :lines lines) (put w :plains plains) (put w :refs refs)
  (put w :tail (or tail @[])) (put w :tail-plains (or tail-plains @[])) (put w :tail-refs (or tail-refs @[]))
  (put w :base-count (length lines))
  (put w :count (+ (length lines) (length (w :tail))))
  (set-band-window-offset w (w :top))
  w)

(defn band-window-scroll "Move DELTA rows, negative for up." [w delta]
  (set-band-window-offset w (+ (band-window-offset w) delta)))

(defn band-window-goto-top [w] (set-band-window-offset w 0))
(defn band-window-goto-bottom [w] (set-band-window-offset w (band-window-max-offset w)))
(defn band-window-at-bottom? "Whether the window shows the last row." [w]
  (>= (band-window-offset w) (band-window-max-offset w)))

(defn band-window-row
  "[painted plain ref] of content row I (projection then tail), or nil."
  [w i]
  (def base (w :base-count))
  (cond (< i 0) nil
        (< i base) [((w :lines) i) (get (w :plains) i "") (get (w :refs) i)]
        (< i (w :count)) (let [j (- i base)] [((w :tail) j) (get (w :tail-plains) j "") (get (w :tail-refs) j)])))

(defn band-window-visible
  "The rows the window shows: [[painted plain ref] ...], at most HEIGHT."
  [w]
  (def off (band-window-offset w))
  (seq [i :range [off (min (w :count) (+ off (w :height)))]] (band-window-row w i)))

# ------------------------------------------------------------- the model

(defn make-model
  "A fresh TUI model for SESSION-ID; CLIENT is the gateway lane
  (tui/gateway.janet) or nil in tests."
  [&named session-id client]
  (def ed (editor/make-editor :width 40 :max-height 5))
  @{:session-id session-id :client client
    :state (ig/make-state) :editor ed :band (make-band-window)
    :term-width 80 :term-height 24 :parked-cursor nil
    :turn-in-flight nil :turn-started-at nil :turn-activity nil :stopping nil
    :pending-command-id nil
    :follow-bottom true :tool-detail :standard :expanded-tool-call nil
    :keymap (keys/resolve-keybinds)
    :pastes @[] :paste-counter 0
    :prompt-history @[] :history-loaded false :history-index nil :history-stash ""
    :hover-row nil :hover-target nil :rail-hover false
    :selection nil :selection-anchor nil :selection-dragged false
    :scrollbar-drag nil :pressed-row nil :pressed-link nil
    :composer-status nil :toasts @[]
    :overlays @[] :transcript-dirty false :projection nil
    :session-title nil :target nil :connection nil
    :home-tip nil :mark-glow nil
    :frame-plains @[] :quit false})

(defn push-overlay! "Put OVERLAY on top of MODEL's stack." [model overlay]
  (array/push (model :overlays) overlay)
  overlay)

(defn pop-overlay! "Take the top overlay off (or OVERLAY itself, wherever it stands)." [model &opt overlay]
  (def stack (model :overlays))
  (if overlay
    (when-let [i (index-of overlay stack)] (array/remove stack i))
    (array/pop stack)))

(defn top-overlay "The overlay on top, or nil." [model] (last (model :overlays)))

(def slash-commands
  "Slash command name -> (fn [model args] -> [model cmd] or nil).  The
  second agent registers the ported tui/commands here; a name not found
  falls back to `slash-fallback`."
  @{})

(var slash-fallback
  "(fn [model line] -> [model cmd]) for a slash line no entry in
  `slash-commands` takes: set by tui/app to the line shell's handlers."
  nil)

# ------------------------------------------------------------ live geometry

(defn composer-visible-rows
  "Rows the composer's text takes this frame: the editor's height, at
  least one, under the cap."
  [model]
  (def h (model :term-height))
  (if (shell-footer? h)
    (max 1 (min (composer-max-rows h) (max (editor/height (model :editor)) (or (model :status-rows) 0))))
    1))

(defn sync-viewport-geometry
  "Settle the editor's width and cap and the band's height for the current
  window and composer contents."
  [model]
  (def w (model :term-width))
  (def h (model :term-height))
  (def ed (model :editor))
  (put ed :width (if (shell-footer? h) (composer-text-width w) (max 1 (- w 4))))
  (put ed :max-height (composer-max-rows h))
  (def band (model :band))
  (def panel-rows (or (model :panel-height) 0))
  (put band :height (max 1 (- h (shell-overhead h (composer-visible-rows model)) panel-rows)))
  (set-band-window-offset band (if (model :follow-bottom) (band-window-max-offset band) (band :top)))
  model)
