# table.janet -- a table: columns sized to their cells or the room left,
# a header, rows cut and aligned in their columns.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A column is a
# table {:title :width :align}: :width a number of columns, :fit (the
# widest of its title and cells, the default) or :grow (a share of what the
# fixed and fitted columns leave); :align :left, :right or :center.  A row
# is an indexed collection of cell strings.
#
#   (widths columns rows width &named gap)   each column's width
#   (paint c x y w h columns rows &named gap header-ink ink selected
#          selected-ink offset rule-ink)     the table onto a canvas: the
#                                            rows drawn, from OFFSET

(import ./text)
(import ./canvas)

(defn widths
  "The width of each of COLUMNS over ROWS in WIDTH columns, GAP (2) between
  them: fixed and fitted columns as asked, :grow columns sharing what is
  left (the first taking the odd column); a fitted column narrows, last
  first, when they do not all fit."
  [columns rows width &named gap]
  (default gap 2)
  (def n (length columns))
  (def room (- width (* gap (max 0 (dec n)))))
  (def out (seq [[i col] :pairs columns]
             (def spec (or (col :width) :fit))
             (cond (number? spec) spec
                   (= spec :grow) 0
                   (max (text/display-width (or (col :title) ""))
                        ;(map |(text/display-width (string (get $ i ""))) rows)))))
  (def grow (seq [[i col] :pairs columns :when (= :grow (col :width))] i))
  (var left (- room (sum out)))
  # Too wide: fitted columns give way from the last.
  (var i (dec n))
  (while (and (neg? left) (>= i 0))
    (unless (number? (get (columns i) :width))
      (def give (min (out i) (- left)))
      (put out i (- (out i) give))
      (+= left give))
    (-- i))
  (unless (empty? grow)
    (def share (div (max 0 left) (length grow)))
    (eachp [k gi] grow
      (put out gi (+ share (if (< k (% (max 0 left) (length grow))) 1 0)))))
  out)

(defn- cells [c x y ws gap row cols ink right]
  (var at x)
  (eachp [i w] ws
    (canvas/write c at y (text/pad (string (get row i "")) w (get (get cols i) :align)) ink right)
    (+= at (+ w gap))))

(defn paint
  "COLUMNS and ROWS in the W x H rectangle from X, Y of canvas C: the titles
  in HEADER-INK over a rule in RULE-INK (when given), then the rows from
  OFFSET in INK, row SELECTED filled in SELECTED-INK.  The rows of ROWS
  shown, as [first count]."
  [c x y w h columns rows &named gap header-ink ink selected selected-ink offset rule-ink]
  (default gap 2)
  (def ws (widths columns rows w :gap gap))
  (def right (+ x w))
  (cells c x y ws gap (map |(or ($ :title) "") columns) columns header-ink right)
  (def top (if rule-ink (do (canvas/hline c x (inc y) w rule-ink) (+ y 2)) (inc y)))
  (def room (max 0 (- (+ y h) top)))
  (def first (max 0 (or offset 0)))
  (def count (max 0 (min room (- (length rows) first))))
  (for k 0 count
    (def r (+ first k))
    (def chosen (= r selected))
    (when chosen (canvas/fill c x (+ top k) w 1 selected-ink))
    (cells c x (+ top k) ws gap (rows r) columns (if chosen selected-ink ink) right))
  [first count])
