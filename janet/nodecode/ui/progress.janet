# progress.janet -- progress: a bar that fills by eighths of a cell, and a
# spinner's frame for a moment in time.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).
#
#   (spinner frames elapsed-ms period-ms)   the frame showing ELAPSED-MS in
#   (spinners kind)                         a stock spinner's frames
#   (bar fraction width)                    [filled rest]: the bar's two runs
#   (paint c x y w fraction &named ink rest-ink note note-ink)
#                                           a bar onto a canvas, a label after

(import ./text)
(import ./canvas)

(def stock-spinners
  "Spinner frames by kind."
  {:dots ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
   :line ["-" "\\" "|" "/"]
   :arc ["◜" "◠" "◝" "◞" "◡" "◟"]
   :pulse ["·" "•" "●" "•"]})

(defn spinners "KIND's stock frames (:dots by default)." [&opt kind]
  (or (stock-spinners (or kind :dots)) (stock-spinners :dots)))

(defn spinner
  "Which of FRAMES shows ELAPSED-MS into a spin that steps every PERIOD-MS."
  [frames elapsed-ms period-ms]
  (frames (% (math/trunc (/ elapsed-ms period-ms)) (length frames))))

(def- eighths ["" "▏" "▎" "▍" "▌" "▋" "▊" "▉"])

(defn bar
  "A bar WIDTH cells wide filled FRACTION (clamped to 0..1) of the way, by
  eighths of a cell: [filled rest], the filled run and the blank run after
  it, together WIDTH columns."
  [fraction width]
  (def width (max 0 width))
  (def eighth (math/round (* 8 width (max 0 (min 1 (or fraction 0))))))
  (def whole (div eighth 8))
  (def part (eighths (% eighth 8)))
  (def filled (string (string/repeat "█" whole) part))
  [filled (text/spaces (- width whole (if (empty? part) 0 1)))])

(defn paint
  "A bar W columns wide from X on row Y of canvas C, FRACTION filled in INK on
  REST-INK; NOTE (say \"42%\") after it in NOTE-INK, the bar giving it room.
  The column after what was drawn."
  [c x y w fraction &named ink rest-ink note note-ink]
  (def lw (if note (inc (text/display-width note)) 0))
  (def [filled rest] (bar fraction (max 0 (- w lw))))
  (var at (canvas/write c x y filled ink (+ x w)))
  (set at (canvas/write c at y rest (or rest-ink ink) (+ x w)))
  (if note (canvas/write c (inc at) y note (or note-ink ink) (+ x w)) at))
