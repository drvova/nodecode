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
#   (widths columns rows width &named gap fair wraps)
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

(defn wrapped-rows "How many rows CELL wraps in, W columns wide." [cell w]
  (length (text/break-fragments cell w w :soft true)))

(defn widths
  "The width of each of COLUMNS over ROWS in WIDTH columns, GAP (2) between
  them: fixed and fitted columns as asked, :grow columns sharing what is
  left (the first taking the odd column); a fitted column narrows, last
  first, when they do not all fit, or under FAIR each fitted column keeps
  its :min (a column's floor, its longest word say) and the rest of the
  room goes where the rows, their cells wrapped, are fewest: the table's
  rows first, then the rows of its cells (a short cell kept whole where
  that costs the table no row).  WRAPS, a caller's own count of the rows
  [CELL COLUMNS] wraps in, to remember it from one call to the next."
  [columns rows width &named gap fair wraps]
  (default gap 2)
  (default wraps wrapped-rows)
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
    (def spare (max 0 (+ left (sum excess))))
    # The rows each cell of column I takes wrapped at W, one count a row,
    # and that of row R's alone (remembered: the search below asks for the
    # same widths again).
    (def seen @{})
    (defn counts-at [i w]
      (or (get-in seen [i w])
          (let [counts (array/new-filled (length rows))] (put-in seen [i w] counts) counts)))
    (defn lines-of [r i w]
      (def counts (counts-at i w))
      (or (counts r)
          (let [cell (string (get (rows r) i ""))]
            (set (counts r) (if (<= (text/display-width cell) w) 1 (wraps cell (max 1 w)))))))
    (defn lines [i w]
      (def counts (counts-at i w))
      (for r 0 (length rows) (unless (counts r) (lines-of r i w)))
      counts)
    # The table's rows at WS, each row as tall as its tallest cell.
    (defn height [ws]
      (def columns (map |(lines $ (ws $)) fitted))
      (sum (seq [r :range [0 (length rows)]] (max 1 ;(map |($ r) columns)))))
    # Fewest rows first: the narrowest widths at which no cell takes
    # more than T rows, for the least T the room holds.  Then the room
    # left goes to the widening that saves the most rows of the table per
    # column given -- one column's, or a row's tallest cells' together
    # (the header on one row); then to short cells kept whole,
    # and what is left a column at a time to the one with the most still
    # to show.
    # The least W from LO to HI for which (OK W) holds, nil for none: OK
    # holds for every W past the first (a cell wider wraps in no more rows).
    # Searched in steps that double from LO, then halved: each width tried
    # wraps every cell, and the one sought is most often near.
    (defn least [lo hi ok]
      (var [a b step] [lo nil 1])
      (while (and (nil? b) (<= a hi))
        (def probe (min hi (+ a step -1)))
        (if (ok probe) (set b probe) (do (set a (inc probe)) (*= step 2))))
      (when b
        (while (< a b) (let [m (div (+ a b) 2)] (if (ok m) (set b m) (set a (inc m)))))
        a))
    # Nil where it is wider than the spare room allows.
    (defn narrowest [i t] (least (floors i) (min (out i) (+ (floors i) spare)) |(<= (max 0 ;(lines i $)) t)))
    (def tallest (max 1 ;(map |(max 0 ;(lines $ (floors $))) fitted)))
    (def t (least 1 tallest (fn [t] (def ws (map |(narrowest $ t) fitted))
                              (and (all truthy? ws) (<= (sum (map |(- $0 (floors $1)) ws fitted)) spare)))))
    (def ws (array/slice out))
    (each i fitted (put ws i (narrowest i t)))
    (var left-over (- spare (sum (map |(- (ws $) (floors $)) fitted))))
    # A row of the table is one row shorter only when every cell of it
    # that tallest takes a row less: the widths, {column width}, that do
    # that for row R, nil where the room left does not hold them all.
    (defn shorten [r]
      (def tall (max 1 ;(map |(lines-of r $ (ws $)) fitted)))
      (when (> tall 1)
        (def wide @{})
        (var held true)
        (each i fitted
          (when (= tall (lines-of r i (ws i)))
            (if-let [w (least (inc (ws i)) (min (+ (ws i) left-over) (out i)) |(< (lines-of r i $) tall))]
              (put wide i w)
              (set held false))))
        (when (and held (<= (sum (seq [[i w] :pairs wide] (- w (ws i)))) left-over)) wide)))
    (forever
      (def h (height ws))
      (var best nil)
      # Most rows of a long table ask for the same few widenings: each is
      # weighed once.
      (def weighed @{})
      (defn weigh [wide]
        (def k (table/to-struct wide))
        (unless (weighed k)
          (put weighed k true)
          (def given (sum (seq [[i w] :pairs wide] (- w (ws i)))))
          (def score (/ (- h (height (merge ws wide))) given))
          (when (and (pos? score) (or (nil? best) (> score (best 0)))) (set best [score wide]))))
      (each i fitted
        (when-let [w (least (inc (ws i)) (min (+ (ws i) left-over) (out i)) |(< (height (merge ws {i $})) h))]
          (weigh @{i w})))
      # Rows in order, the header's first: its cells widened together.
      (each r (range (length rows))
        (when-let [wide (shorten r)] (weigh wide)))
      (unless best (break))
      (eachp [i w] (best 1)
        (-= left-over (- w (ws i)))
        (put ws i w)))
    # A short column the rest of the room holds whole takes it, the
    # nearest whole first: `In Progress' on one row where no row of the
    # table is lost.  Short: whole, it is no wider than the widest column
    # already is -- a long one made whole would only leave the table
    # lopsided, every row as tall as before.
    (def widest (max 0 ;(map ws fitted)))
    (each i (sort-by |(- (out $) (ws $)) (array ;fitted))
      (when (and (<= (- (out i) (ws i)) left-over) (<= (out i) widest))
        (-= left-over (- (out i) (ws i)))
        (put ws i (out i))))
    # What is left goes a column at a time to the one with the most still
    # to show: a long description takes it, or long columns share it.
    (while (pos? left-over)
      (def i (last (sort-by |(- (out $) (ws $)) (array ;fitted))))
      (when (or (nil? i) (>= (ws i) (out i))) (break))
      (put ws i (inc (ws i)))
      (-- left-over))
    (each i fitted (put out i (ws i)))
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
