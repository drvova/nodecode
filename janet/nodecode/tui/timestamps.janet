# timestamps.janet -- a message's clock and its owning turn's details: the
# tooltip a pointer resting on the clock raises.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/timestamps.lisp's hover half: format-message-elapsed,
# message-timestamp-details, message-timestamp-span (the clock a message's
# first row ends on, never a timestamp quoted in its body),
# message-timestamp-at-position, the tooltip's rows, the hover note a
# motion with no button held keeps, and the overlay that paints it under
# the pointer, or over it where the frame runs out.  The turn facts the
# details read (started, ended, elapsed, the usage snapshot) are noted by
# the fold, transcript/ingest.janet's note-transcript-time and apply-event.

(import ./theme)
(import ./format)
(import ./model :as m)
(import ./select)
(import ./paint)
(import ./toast)
(import ./transcript/layout :as lay)
(import ./transcript/ingest :as ig)
(import ../term/screen)
(import ../ui/layout)
(import ../ui/bar)
(import ../ui/panel)

(defn format-message-elapsed
  "ELAPSED-MS as whole seconds, `<1s' under one, `1d 2h 3m 4s' with each
  larger unit only when it holds any."
  [elapsed-ms]
  (if (< 0 elapsed-ms 1000)
    "<1s"
    (let [days (math/floor (/ elapsed-ms 86400000))
          r1 (- elapsed-ms (* days 86400000))
          hours (math/floor (/ r1 3600000))
          r2 (- r1 (* hours 3600000))
          minutes (math/floor (/ r2 60000))
          seconds (math/floor (/ (- r2 (* minutes 60000)) 1000))]
      (string (if (pos? days) (string days "d ") "")
              (if (pos? hours) (string hours "h ") "")
              (if (pos? minutes) (string minutes "m ") "")
              seconds "s"))))

(defn message-timestamp-details
  "ROW's owning turn as tooltip lines: elapsed, model and effort; a user's
  message also shows the turn's usage.  STATE is the transcript fold."
  [state row]
  (def timing (or (get-in state [:turn-times (row :turn-id)]) {}))
  (def elapsed (timing :elapsed))
  (def model-id (or (format/text? (timing :response-model)) (format/text? (timing :model))))
  [(cond elapsed (string "Elapsed: " (format-message-elapsed elapsed))
         (and (timing :started) (not (timing :ended))) "Elapsed: turn still running"
         "Elapsed: unavailable")
   (string "Model: " (if model-id (format/status-identity-label (timing :provider) model-id) "unavailable"))
   (string "Effort: " (or (format/text? (timing :effort)) "unavailable"))
   ;(if (= "user" (row :role))
      [(string "Usage: " (if-let [meter (ig/usage-meter-text (timing :usage))]
                           (string/triml meter " ·")
                           "unavailable"))]
      [])])

(defn message-timestamp-span
  "[ROW LEFT RIGHT]: the message whose clock transcript LINE ends on, and
  the lane columns the clock takes (RIGHT inclusive), or nil -- the first
  row's clock only, never a timestamp quoted in the body."
  [model line]
  (def w (model :band))
  (when-let [entry (and line (m/band-window-row w line))
             row (entry 2)]
    (when (lay/message-timestamp-row? row)
      (var first-line line)
      (while (and (pos? first-line) (= row (get (m/band-window-row w (dec first-line)) 2))) (-- first-line))
      (while (and (< first-line line) (= row (get (m/band-window-row w first-line) 2))
                  (empty? (string/trim (get (m/band-window-row w first-line) 1 ""))))
        (++ first-line))
      (when (= first-line line)
        (def plain (string/trimr (select/line-text-with-clock model line)))
        (def clock (lay/transcript-clock row))
        (def start (- (length plain) (length clock)))
        (when (and (> start 2) (string/has-suffix? clock plain)
                   (= "  " (string/slice plain (- start 2) start)))
          (def left (theme/text-display-width (string/slice plain 0 start)))
          [row left (+ left (theme/text-display-width clock) -1)])))))

(defn message-timestamp-at-position
  "The message whose first-row clock is under frame cell X, Y (1-based),
  or nil; a dialog or a toast over it hides it."
  [model x y]
  (unless (or (model :dialog) (toast/toast-at model x y))
    (when-let [[line column] (select/transcript-position model x y)
               [row left right] (message-timestamp-span model line)]
      (when (<= left column right) row))))

(defn tooltip-rows
  "TEXTS painted as a WIDTH-column tooltip on the toast ground: each wrapped
  inside two-column margins, between a blank row above and one below."
  [texts width]
  (def lines (mapcat |(theme/wrapped-lines $ (max 1 (- width 4))) texts))
  (layout/strings (panel/panel {:pad [1 0]}
                    ;(map |(bar/node {:left [(lay/seg :text (string "  " $ "  ") :tone :foreground)]}) lines))
                  width (+ 2 (length lines)) :pen (lay/pen ((theme/style-for-tone :toast) :bg))))

(defn session-detail-text
  "The header's usage lane as Developer reads it, the tooltip's Session line."
  [model]
  (when-let [parts (paint/header-status-parts (table/setproto @{:tool-detail :developer} model))]
    (string/join (map first parts) " · ")))

(defn message-timestamp-tooltip-rows
  "[ROWS WIDTH]: ROW's tooltip, its turn's details and the session's usage,
  wrapped to the widest line (within the frame)."
  [model row]
  (def session (session-detail-text model))
  (def texts [;(message-timestamp-details (model :state) row)
              ;(if (and session (pos? (length session))) [(string "Session: " session)] [])])
  (def width (min (- (model :term-width) 2) (+ 4 (max ;(map theme/text-display-width texts)))))
  [(tooltip-rows texts width) width])

(defn note-message-timestamp-hover
  "Note which message's clock the pointer of motion MM rests on (none
  while a button is held); whether that changed."
  [model mm]
  (def was (model :timestamp-hover))
  (def x (mm :x)) (def y (mm :y))
  (def row (and (nil? (mm :button)) (message-timestamp-at-position model x y)))
  (def now (and row [row x y]))
  (put model :timestamp-hover now)
  (not (deep= was now)))

(defn message-timestamp-overlay
  "The tooltip's painter, (fn [buffer]), while the pointer still rests on
  the clock it was noted on; nil otherwise."
  [model]
  (when-let [[row x y] (model :timestamp-hover)]
    (when (= row (message-timestamp-at-position model x y))
      (def [rows width] (message-timestamp-tooltip-rows model row))
      (def left (max 0 (min (dec x) (- (model :term-width) width))))
      (def top (if (<= (+ y (length rows)) (model :term-height)) y (max 0 (- y (length rows) 1))))
      (fn [buffer] (screen/paint-rows buffer rows :x left :y top)))))
