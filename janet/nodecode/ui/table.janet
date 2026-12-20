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
#   (widths columns rows width &named gap fair)
#                                            each column's width
#   (place used width align)                 [before after]: the blank
#                                            columns around a cell USED
#                                            wide in a column WIDTH wide
#   (row-segs cells widths columns &named sep open)
#                                            one row as segments: each
#                                            cell's (a list of segments)
#                                            placed in its column, SEP
#                                            between, the last cell's
#                                            after left off when OPEN
#   (paint c x y w h columns rows &named gap header-ink ink selected
#          selected-ink offset rule-ink)     the table onto a canvas: the
#                                            rows drawn, from OFFSET
#   (node props)                             a ui/layout leaf of the
#                                            table: header and rows as
#                                            row strings through a pen

(import ./text)
(import ./canvas)
(import ./layout)

(defn widths
  "The width of each of COLUMNS over ROWS in WIDTH columns, GAP (2) between
  them: fixed and fitted columns as asked, :grow columns sharing what is
  left (the first taking the odd column); a fitted column narrows, last
  first, when they do not all fit, or under FAIR each fitted column keeps
  its :min (a column's floor, its longest word say), a short column takes
  its whole width while the others still keep theirs and the rows, their
  cells wrapped, grow no taller, and they share the
  rest of the room in proportion to how much wider than that floor each
  is."
  [columns rows width &named gap fair]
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
  (def fitted (seq [[i col] :pairs columns :unless (number? (get col :width)) :unless (= :grow (col :width))] i))
  (when (and fair (neg? left) (not (empty? fitted)))
    (def floors (tabseq [i :in fitted] i (min (out i) (or (get (columns i) :min) 0))))
    (def excess (tabseq [i :in fitted] i (- (out i) (floors i))))
    (var spare (max 0 (+ left (sum excess))))
    # Each fitted column its floor and its share of the spare in proportion
    # to its excess, the odd columns going to the widest first.
    (defn settle [floors excess spare]
      (def ws (array/slice out))
      (def total (sum excess))
      (each i fitted (put ws i (+ (floors i) (if (pos? total) (div (* spare (excess i)) total) 0))))
      (var odd (- room (sum ws)))
      (each i (sort-by |(- (excess $)) (array ;fitted))
        (when (and (pos? odd) (< (- (ws i) (floors i)) (excess i)))
          (put ws i (inc (ws i)))
          (-- odd)))
      ws)
    # The rows the cells take wrapped at WS, each row as tall as its
    # tallest cell.
    (defn height [ws]
      (sum (map (fn [row] (max 1 ;(seq [i :in fitted]
                                     (length (text/break-fragments (string (get row i "")) (max 1 (ws i)) (max 1 (ws i)) :soft true)))))
                rows)))
    # A short column (12 wide at most, or 3 over its floor) takes its whole
    # width first, the nearest whole first, while the rest keep their
    # floors -- where that makes the table no taller: `项目甲' and
    # `In Progress' stay on one row beside a URL column that wraps either
    # way, yet wrap rather than push a long column beside them to twice
    # its rows.
    (each i (sort-by |(excess $) (filter |(or (<= (out $) 12) (<= (excess $) 3)) fitted))
      (when (<= (excess i) spare)
        (def granted (merge floors {i (out i)}))
        (def left-over (merge excess {i 0}))
        (when (<= (height (settle granted left-over (- spare (excess i))))
                  (height (settle floors excess spare)))
          (-= spare (excess i))
          (put floors i (out i))
          (put excess i 0))))
    (eachp [i w] (settle floors excess spare) (put out i w))
    (set left (- room (sum out))))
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

(defn place
  "[before after]: the blank columns around a cell USED columns wide in a
  column WIDTH wide under ALIGN (:left, :right, :center -- the odd column
  after)."
  [used width align]
  (def room (max 0 (- width used)))
  (def before (case align :right room :center (div room 2) 0))
  [before (- room before)])

(defn row-segs
  "CELLS, each a list of segments (ui/text's), as one row of segments: each
  cut with an … to its column of WIDTHS and placed in it by its column's
  :align (COLUMNS), its blanks spacer segments, the segment SEP between
  columns; OPEN leaves the last cell's trailing blanks off (the row's pad
  closes it)."
  [cells widths columns &named sep open]
  (def out @[])
  (def n (length widths))
  (eachp [i w] widths
    (def cell (text/clip-segs (get cells i []) w :mark "…"))
    (def [before after] (place (text/segs-width cell) w (get (get columns i) :align)))
    (when (and sep (pos? i)) (array/push out sep))
    (when (pos? before) (array/push out @{:text (text/spaces before)}))
    (array/concat out cell)
    (when (and (pos? after) (not (and open (= i (dec n))))) (array/push out @{:text (text/spaces after)})))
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

(defn node
  "A ui/layout leaf of a table: PROPS :columns and :rows (each cell a
  string or a list of segments), :gap (2), :sep (a segment between columns,
  else GAP blanks), :header (a segment's style keys the titles take, or nil
  for no header row), :width (:grow by default) and :id.  As many rows tall
  as there are rows (and the header); laid at its width, each row cut with
  an … to it, the last cell open so the pen's pad closes the row."
  [props]
  (def columns (props :columns))
  (def sep (or (props :sep) @{:text (text/spaces (or (props :gap) 2))}))
  (def header (props :header))
  (defn segs [cell style] (if (bytes? cell) [(merge (or style {}) {:text cell})] cell))
  (def body (seq [r :in (props :rows)] (map |(segs $ nil) r)))
  (def texts (map |(map text/segs-text $) body))
  (def all (if header [(map |(segs (or ($ :title) "") header) columns) ;body] body))
  (def gap (text/segs-width [sep]))
  (def natural (widths columns texts 1e9 :gap gap))
  (defn laid [w]
    (def ws (widths columns texts w :gap gap))
    (seq [cells :in all] (text/clip-segs (row-segs cells ws columns :sep sep :open true) w :mark "…")))
  (layout/leaf
    @{:id (props :id) :width (or (props :width) :grow) :height (length all)
      :size [(+ (sum natural) (* gap (max 0 (dec (length columns))))) (length all)]
      :rows (fn [_ [_ _ w _] pen]
              (seq [row :in (laid w)]
                (def used (text/segs-width row))
                (string (string/join (map (pen :seg) row)) (if (< used w) ((pen :pad) (- w used)) ""))))
      :paint (fn [c [x y w h] _]
               (eachp [r row] (laid w)
                 (when (< r h)
                   (var at x)
                   (each s row (set at (canvas/write c at (+ y r) (s :text) (s :ink) (+ x w)))))))}))
