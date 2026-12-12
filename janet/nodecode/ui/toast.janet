# toast.janet -- toasts: short notices stacked down a corner of the screen,
# each standing for a while or until dismissed.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A toast is a
# table with at least :text and :born (os/clock :monotonic when raised); a
# :sticky one (or whatever STICKY? says) stays past its time.  The queue
# is an array, newest first.
#
#   (raise queue toast &opt kept)      TOAST in front, the queue cut to KEPT
#   (expire queue now ms &opt sticky?) the toasts younger than MS, and the
#                                      sticky: [kept any-went]
#   (lines text width most)            TEXT's wrapped lines, at most MOST
#   (stack toasts width floor rows-of &named top item-width margin)
#                                      [[toast x y rows] ...]: top right,
#                                      stacked down, none past FLOOR
#   (at placed x y item-width)         the toast placed over cell X, Y
#   (paint c x y w toast &named ink edge-ink most)
#                                      a toast as a bordered card on a canvas

(import ./text)
(import ./canvas)
(import ./hit)

(defn raise "TOAST at the front of QUEUE, which keeps at most KEPT; QUEUE." [queue toast &opt kept]
  (array/insert queue 0 toast)
  (when kept (while (> (length queue) kept) (array/pop queue)))
  queue)

(defn expire
  "[kept went]: QUEUE's toasts that are STICKY? (by default their :sticky) or
  younger than MS milliseconds at NOW, as a fresh array, and whether any went."
  [queue now ms &opt sticky?]
  (def sticky? (or sticky? |($ :sticky)))
  (def kept (filter |(or (sticky? $) (< (* 1000 (- now ($ :born))) ms)) queue))
  [(array ;kept) (not= (length queue) (length kept))])

(defn lines
  "TEXT's lines wrapped at WIDTH columns, at most MOST of them, the last
  marked … when there were more."
  [text width most]
  (text/cap-lines (mapcat |(text/wrap $ width) (string/split "\n" text)) most width))

(defn stack
  "Where TOASTS stand on a WIDTH-column screen: [[toast x y rows] ...], each
  ITEM-WIDTH wide, MARGIN columns from the right edge, from row TOP down a
  blank row apart; one whose (ROWS-OF toast) would pass row FLOOR, or a
  screen under ITEM-WIDTH + MARGIN + 1 columns, places none."
  [toasts width floor rows-of &named top item-width margin]
  (default top 3)
  (default item-width 44)
  (default margin 3)
  (var y top)
  (def out @[])
  (each t toasts
    (def rows (rows-of t))
    (when (and (>= width (+ item-width margin 1)) (<= (+ y (length rows)) floor))
      (array/push out [t (- width item-width margin) y rows])
      (+= y (inc (length rows)))))
  out)

(defn at "The toast of PLACED ([toast x y rows] each) over 0-based cell X, Y." [placed x y item-width]
  (when-let [hit (hit/find-at placed (fn [[_ tx ty rows]] [tx ty item-width (length rows)]) x y)]
    (hit 0)))

(defn paint
  "TOAST as a card W columns wide from X, Y of canvas C: a rounded border in
  EDGE-INK round its text, wrapped to at most MOST lines (4 by default), on
  INK.  The rows it took."
  [c x y w toast &named ink edge-ink most]
  (def ls (lines (toast :text) (- w 4) (or most 4)))
  (def h (+ 2 (length ls)))
  (canvas/box c x y w h :ink (or edge-ink ink) :fill ink)
  (eachp [i l] ls (canvas/write c (+ x 2) (+ y 1 i) l ink (+ x w -2)))
  h)
