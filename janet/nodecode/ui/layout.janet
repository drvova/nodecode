# layout.janet -- boxes in rows, columns and stacks: measured, arranged into
# rectangles, painted onto a canvas.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  An element is a
# table: its :kind (:row, :column, :stack or :leaf), its :children, and
# props --
#   :width :height  a number of cells, :fit (its content's size, the
#                   default), :grow (a share of the room left) or [:grow K]
#                   (K shares)
#   :pad            cells inside the border: N, [V H] or [T R B L]
#   :gap            cells between children along a row's or column's axis
#   :border         a ui/canvas border kind (:rounded :square :heavy ...)
#   :title :ink :title-ink   the border's title and inks
#   :fill           the ink the element's rectangle is blanked in
#   :align          across the axis: :stretch (the default: a child without
#                   a fixed size fills it), :start, :center, :end (a child
#                   takes its own size)
#   :justify        along the axis, room left over: :start, :center, :end,
#                   :between
#   :size           a leaf's content size, [w h] or (fn [el] -> [w h])
#   :paint          a leaf's painter, (fn [canvas [x y w h] el]), its draws
#                   clipped to the rectangle it is given
#   :min-width :max-width :min-height :max-height
#                   bounds on the size, whatever the spec gives
#   :priority       a child left out whole (a number: the lowest first)
#                   when its row's or column's least sizes overflow;
#                   children without one always stay
#   :keep           a row's or column's end that stays in view when the
#                   children overflow: :start (the default: the last are
#                   cut, the first shrunk last) or :end (the children keep
#                   their sizes, the first are cut off the top or left)
#   :rows           a leaf's rows for `strings`, (fn [el [x y w h] pen] ->
#                   H row strings, each W columns, or nil for a row it
#                   leaves empty)
#   :pen            the pen `strings` paints the element and its children
#                   with
#   :id             a name `find` looks the element up by
# A row lays its children left to right, a column top to bottom, a stack
# one over another.  Children that do not fit are cut, the last first:
# what overflows is clipped, never wrapped.  `arrange` leaves each
# element's rectangle in its :rect, inside its border and pad in :inner.
#
# Two ways out.  `paint` draws onto a ui/canvas (borders, fills, leaves'
# :paint).  `strings` gives row strings, each leaf's :rows set side by
# side, for screens composed as rows (the TUI's frame): a PEN says how --
# a table of (:seg seg) a segment's painted text, (:blank n) n empty
# columns inside a row, (:pad n) the n columns closing a row a leaf did not
# fill, (:empty w) a row nothing paints, (:on ground) the pen over a
# panel's ground.  `pen` is one over ui/style; `plain-pen` the text alone.
#
#   (row props & children) (column props & children) (stack props & children)
#   (leaf props)                       an element
#   (line text &named ink width align)    a one-line leaf
#   (block rows &named id width)       a leaf of row strings painted already
#   (space &named width height id)     an empty leaf: room, nothing painted
#   (measure el)                       [w h]: its size at :fit
#   (arrange el [x y w h])             EL, every element given its :rect
#   (paint el canvas)                  EL drawn
#   (render el w h &named canvas)      a canvas W x H with EL arranged and
#                                      painted into it
#   (strings el w h &named pen)        EL arranged in W x H, as H row strings
#   (pen &named profile ground) plain-pen   pens
#   (find el id)                       the element with :id ID

(import ./text)
(import ./canvas)
(import ./style)

(defn- node [kind props children]
  (def el (merge (or props {})))
  (put el :kind kind)
  (put el :children (array ;children))
  el)

(defn row "Children left to right." [props & children] (node :row props children))
(defn column "Children top to bottom." [props & children] (node :column props children))
(defn stack "Children one over another, each over the whole of it." [props & children] (node :stack props children))
(defn leaf "An element with no children: its :size and :paint." [props] (node :leaf props []))

(defn line
  "TEXT on one line in INK: :fit wide unless WIDTH says, cut with an … when
  its rectangle is narrower, ALIGNed (:left :right :center) in it."
  [text &named ink width align]
  (leaf @{:width (or width :fit) :height 1 :size [(text/display-width text) 1]
          :paint (fn [c [x y w h] _]
                   (when (and (pos? w) (pos? h))
                     (canvas/write c x y (text/pad text w align) ink (+ x w))))}))

(defn block
  "A leaf of ROWS, row strings painted already, each WIDTH columns (the
  rectangle's, :grow, by default): as tall as there are rows."
  [rows &named id width]
  (leaf @{:id id :width (or width :grow) :height (length rows) :size [0 (length rows)]
          :rows (fn [_ _ _] rows)}))

(defn space
  "An empty leaf WIDTH x HEIGHT (each 0 by default; :grow takes the room):
  room between elements, painted as nothing."
  [&named width height id]
  (leaf @{:id id :width (or width 0) :height (or height 0)}))

(defn- pads [el]
  (def p (or (el :pad) 0))
  (cond (number? p) [p p p p]
        (= 2 (length p)) [(p 0) (p 1) (p 0) (p 1)]
        p))

(defn- frame
  "[left top right bottom]: what EL's border and pad take on each side."
  [el]
  (def b (if (el :border) 1 0))
  (def [t r bo l] (pads el))
  [(+ l b) (+ t b) (+ r b) (+ bo b)])

(defn- grow-weight [spec]
  (cond (= spec :grow) 1
        (and (indexed? spec) (= :grow (first spec))) (or (get spec 1) 1)
        0))

(var measure nil)

(defn- content-size [el]
  (def kids (el :children))
  (def gap (or (el :gap) 0))
  (def sizes (map measure kids))
  (def between (* gap (max 0 (dec (length kids)))))
  (case (el :kind)
    :row [(+ between (sum (map first sizes))) (max 0 ;(map last sizes))]
    :column [(max 0 ;(map first sizes)) (+ between (sum (map last sizes)))]
    :stack [(max 0 ;(map first sizes)) (max 0 ;(map last sizes))]
    (let [s (el :size)] (cond (function? s) (s el) s s [0 0]))))

(defn- bound
  "SIZE held within EL's bounds along AXIS (0 across, 1 down)."
  [el axis size]
  (def lo (el (if (= axis 0) :min-width :min-height)))
  (def hi (el (if (= axis 0) :max-width :max-height)))
  (cond (and hi (> size hi)) hi (and lo (< size lo)) lo size))

(set measure
     (fn measure [el]
       (def [cw ch] (content-size el))
       (def [l t r b] (frame el))
       (def ws (el :width))
       (def hs (el :height))
       [(bound el 0 (if (number? ws) ws (+ l r cw))) (bound el 1 (if (number? hs) hs (+ t b ch)))]))

(defn- main-sizes
  "The sizes along the axis of KIDS (AXIS 0 across a row, 1 down a column) in
  ROOM cells: fixed and fitted as asked, the grown sharing what is left, the
  last cut first when they overflow."
  [kids axis room]
  (def key (if (= axis 0) :width :height))
  (def base (seq [k :in kids]
              (def spec (k key))
              (cond (number? spec) (bound k axis spec)
                    (pos? (grow-weight spec)) (bound k axis 0)
                    ((measure k) axis))))
  (def weights (map |(grow-weight ($ key)) kids))
  (def total-weight (sum weights))
  (var free (- room (sum base)))
  (if (and (pos? free) (pos? total-weight))
    (let [shares (map |(div (* free $) total-weight) weights)]
      (var odd (- free (sum shares)))
      (seq [[i b] :pairs base]
        (def extra (if (and (pos? odd) (pos? (weights i))) (do (-- odd) 1) 0))
        (bound (kids i) axis (+ b (shares i) extra))))
    (do
      (var left room)
      (seq [b :in base]
        (def s (max 0 (min b left)))
        (-= left s)
        s))))

(defn- cross-place
  "[offset size] of child K across the axis (AXIS) in ROOM cells: the whole
  ROOM when it grows, or when its :align (else the parent's) is :stretch
  and it has no fixed size; its own size, placed by the :align, else."
  [k axis room parent-align]
  (def key (if (= axis 0) :height :width))
  (def spec (k key))
  (def align (or (k :align) parent-align :stretch))
  (def natural (min room (cond (number? spec) (bound k (- 1 axis) spec) ((measure k) (- 1 axis)))))
  (def size (if (or (pos? (grow-weight spec)) (and (= align :stretch) (not (number? spec))))
              (min room (bound k (- 1 axis) room)) natural))
  [(case align :center (div (- room size) 2) :end (- room size) 0) size])

(defn- least [k axis]
  (def spec (k (if (= axis 0) :width :height)))
  (cond (number? spec) (bound k axis spec)
        (pos? (grow-weight spec)) (bound k axis 0)
        ((measure k) axis)))

(defn- shown
  "KIDS without those left out to fit ROOM: while their least sizes and GAPs
  overflow, the child of the lowest :priority goes (marked :dropped)."
  [kids axis room gap]
  (each k kids (put k :dropped nil))
  (if (not (find |($ :priority) kids))
    kids
    (let [out (array/slice kids)]
      (defn total [] (+ (sum (map |(least $ axis) out)) (* gap (max 0 (dec (length out))))))
      (var low true)
      (while (and low (> (total) room))
        (set low nil)
        (each k out (when (and (k :priority) (or (nil? low) (< (k :priority) (low :priority)))) (set low k)))
        (when low (array/remove out (index-of low out)) (put low :dropped true)))
      out)))

(defn arrange
  "Give EL the rectangle RECT [x y w h] and every element under it its own:
  :rect the whole, :inner inside its border and pad.  EL."
  [el rect]
  (def [x y w h] rect)
  (def [l t r b] (frame el))
  (def inner [(+ x l) (+ y t) (max 0 (- w l r)) (max 0 (- h t b))])
  (put el :rect rect)
  (put el :inner inner)
  (def [ix iy iw ih] inner)
  (def kids (el :children))
  (case (el :kind)
    :stack
    (each k kids
      (def [ox sw] (cross-place k 1 iw (el :align)))
      (def [oy sh] (cross-place k 0 ih (el :align)))
      (arrange k [(+ ix ox) (+ iy oy) sw sh]))
    :leaf nil
    (let [axis (if (= :row (el :kind)) 0 1)
          gap (or (el :gap) 0)
          room (if (= axis 0) iw ih)
          kids (shown kids axis room gap)
          n (length kids)
          between (* gap (max 0 (dec n)))
          natural (and (= :end (el :keep)) (map |(least $ axis) kids))
          keep-end (and natural (> (+ between (sum natural)) room))
          sizes (if keep-end natural (main-sizes kids axis (- room between)))
          spare (- room (sum sizes) between)
          justify (el :justify)
          lead (cond keep-end spare (neg? spare) 0 (case justify :center (div spare 2) :end spare 0))
          stretch (if (and (= justify :between) (> n 1) (pos? spare)) spare 0)]
      (var at lead)
      (eachp [i k] kids
        (def size (sizes i))
        (def extra (if (pos? stretch) (+ (div stretch (dec n)) (if (< i (% stretch (dec n))) 1 0)) 0))
        (def [off cs] (cross-place k axis (if (= axis 0) ih iw) (el :align)))
        (def clipped (if keep-end size (max 0 (min size (- room at)))))
        (arrange k (if (= axis 0)
                     [(+ ix at) (+ iy off) clipped cs]
                     [(+ ix off) (+ iy at) cs clipped]))
        (+= at (+ size gap extra)))
      (each k (el :children) (when (k :dropped) (arrange k [ix iy 0 0])))))
  el)

(defn paint
  "EL, arranged, drawn onto canvas C: its fill, its border and title, then
  its children, or a leaf's own :paint clipped to its inner rectangle.  EL."
  [el c]
  (def [x y w h] (el :rect))
  (when (and (pos? w) (pos? h))
    (when (el :fill) (canvas/fill c x y w h (el :fill)))
    (when (el :border)
      (canvas/box c x y w h :kind (el :border) :ink (el :ink) :title (el :title) :title-ink (el :title-ink)))
    (if (= :leaf (el :kind))
      (when-let [p (el :paint)]
        (def inner (el :inner))
        (canvas/with-clip c inner (fn [] (p c inner el))))
      (canvas/with-clip c (el :rect) (fn [] (each k (el :children) (unless (k :dropped) (paint k c)))))))
  el)

(defn render
  "EL arranged in a W x H rectangle and painted onto CANVAS (a fresh blank
  one by default).  The canvas."
  [el w h &named canvas]
  (def c (or canvas (canvas/make w h)))
  (arrange el [0 0 w h])
  (paint el c)
  c)

(defn find
  "The element under EL (EL included) whose :id is ID, or nil."
  [el id]
  (if (= id (el :id)) el
    (do (var found nil)
      (each k (el :children) (unless found (set found (find k id))))
      found)))

# ------------------------------------------------------------ strings

(def- pens @{})

(defn pen
  "A pen over ui/style under PROFILE: a segment painted in its own style
  keys (:fg :bg :bold ...), blanks as spaces, a row nothing paints as
  spaces; over a ground, every segment's :bg defaults to it."
  [&named profile ground]
  (def k [profile ground])
  (or (pens k)
      (let [bg (and ground (style/vstyle :bg ground))
            blanks @{}
            blank (fn [n] (or (blanks n) (let [b (style/styled (text/spaces n) bg profile)] (put blanks n b) b)))
            p @{:seg (fn [s] (style/styled (s :text) (style/inherit (or bg {}) s) profile))
               :blank blank :pad blank :empty blank
               :on (fn [g] (pen :profile profile :ground g))}]
        (put pens k p)
        p)))

(defn- default-pen [] (pen :profile :truecolor))

(def plain-pen
  "The pen of the text alone: segments' text, blanks as spaces, nothing
  after a row's last segment, a row nothing paints empty."
  @{:seg (fn [s] (s :text)) :blank text/spaces :pad (fn [_] "") :empty (fn [_] "")})

(defn- compose
  "A row of EL (its rect's) from PIECES [x string w] in order: the gaps
  blank, the row closed to EL's width.  nil when no piece stands."
  [el pieces pen]
  (when pieces
    (def [x _ w _] (el :rect))
    (if (and (= 1 (length pieces)) (= x ((pieces 0) 0)) (= w ((pieces 0) 2)))
      ((pieces 0) 1)
      (let [out @""]
        (var at x)
        (each [px s pw] pieces
          (when (> px at) (buffer/push out ((pen :blank) (- px at))))
          (buffer/push out s)
          (set at (+ px pw)))
        (when (> (+ x w) at) (buffer/push out ((pen :blank) (- (+ x w) at))))
        (string out)))))

(defn- rows-of
  "EL's rows (its rect's), each a string or nil for one nothing paints."
  [el pen]
  (def pen (if-let [g (el :ground)] (if (pen :on) ((pen :on) g) pen) (or (el :pen) pen)))
  (def [x y w h] (el :rect))
  (def out (array/new-filled (max 0 h) nil))
  (when (and (pos? w) (pos? h))
    (if (= :leaf (el :kind))
      (when-let [f (el :rows)]
        (def [ix iy iw ih] (el :inner))
        (def rs (f el (el :inner) pen))
        (def whole (and (= ix x) (= iw w)))
        (for r 0 (min ih (length rs))
          (when-let [s (rs r)]
            (put out (+ r (- iy y)) (if whole s (compose el [[ix s iw]] pen))))))
      (let [stack (= :stack (el :kind))]
        # Each child's rows land in the rows they stand on, left to
        # right (a stack's top layer alone): a row one child spans
        # whole is its string, else its pieces.
        (each k (el :children)
          (unless (k :dropped)
            (def [kx ky kw] (k :rect))
            (def whole (and (= kx x) (= kw w)))
            (eachp [r s] (rows-of k pen)
              (def at (- (+ ky r) y))
              (when (and s (<= 0 at) (< at h))
                (def row (out at))
                (cond (or stack (nil? row)) (put out at (if whole s @[[kx s kw]]))
                      (string? row) (put out at @[[x row w] [kx s kw]])
                      (array/push row [kx s kw]))))))
        (for r 0 h (when (array? (out r)) (put out r (compose el (out r) pen)))))))
  out)

(defn strings
  "EL arranged in a W x H rectangle as H row strings through PEN (`pen`'s by
  default): each leaf's :rows at its place, the gaps between them blank, a
  row nothing paints the pen's :empty.  A :ground on an element paints its
  subtree with the pen's (:on ground); a :pen, with that pen."
  [el w h &named pen]
  (def p (or pen (default-pen)))
  (arrange el [0 0 w h])
  (map |(or $ ((p :empty) w)) (rows-of el p)))
