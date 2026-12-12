# hit.janet -- what lies under the pointer: hit regions a paint records and
# a click or a hover looks up.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A painter that
# draws something clickable records a region as it draws; the pointer's
# handler asks which region holds a cell.  Coordinates are 0-based cells in
# whatever space the painter drew in (a canvas, a frame); translating a
# mouse event's 1-based screen cell into it is the caller's.  A region is
# [row from to action hover]: the cells FROM below TO of ROW, ACTION what a
# click runs, HOVER what the pointer resting there runs (either may be nil).
#
#   (regions)                          an empty set of regions
#   (add hits row from to action &opt hover)
#   (add-rect hits [x y w h] action &opt hover)   a region on every row
#   (at hits x y &opt which)           the first region's :action (or
#                                      :hover) holding cell X, Y
#   (inside? [x y w h] x y)            whether the rectangle holds the cell
#   (find-at items rect-of x y)        the first item whose rect holds it
#   (seg-at segs start x)              the :target of the segment painted
#                                      under column X, the row from START

(import ./text)

(defn regions "An empty set of hit regions." [] @[])

(defn add
  "Make cells FROM below TO of ROW a region: a click runs ACTION, the pointer
  resting there HOVER.  HITS."
  [hits row from to action &opt hover]
  (array/push hits [row from to action hover]))

(defn add-rect "Make the W x H cells from X, Y a region (one per row).  HITS." [hits rect action &opt hover]
  (def [x y w h] rect)
  (for row y (+ y h) (add hits row x (+ x w) action hover))
  hits)

(defn at
  "The ACTION (or, WHICH :hover, the hover) of the first region in HITS that
  holds cell X, Y and has one; nil when none does."
  [hits x y &opt which]
  (var found nil)
  (each [row from to action hover] hits
    (def t (if (= which :hover) hover action))
    (when (and (nil? found) t (= row y) (<= from x) (< x to)) (set found t)))
  found)

(defn inside? "Whether RECT [x y w h] holds cell X, Y." [rect x y]
  (def [rx ry rw rh] rect)
  (and (<= rx x (+ rx rw -1)) (<= ry y (+ ry rh -1))))

(defn find-at
  "The first of ITEMS whose rectangle, (RECT-OF item) -> [x y w h], holds
  cell X, Y."
  [items rect-of x y]
  (find |(inside? (rect-of $) x y) items))

(defn seg-at
  "The :target of the segment of SEGS, painted from column START, under
  column X; the last one there wins.  nil when it has none."
  [segs start x]
  (var at start)
  (var found nil)
  (each s segs
    (def w (text/display-width (s :text)))
    (when (and (s :target) (<= at x) (< x (+ at w))) (set found (s :target)))
    (+= at w))
  found)
