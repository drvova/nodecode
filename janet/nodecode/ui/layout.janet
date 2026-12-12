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
#   :id             a name `find` looks the element up by
# A row lays its children left to right, a column top to bottom, a stack
# one over another.  Children that do not fit are cut, the last first:
# what overflows is clipped, never wrapped.  `arrange` leaves each
# element's rectangle in its :rect, inside its border and pad in :inner.
#
#   (row props & children) (column props & children) (stack props & children)
#   (leaf props)                       an element
#   (line text &named ink width align)    a one-line leaf
#   (measure el)                       [w h]: its size at :fit
#   (arrange el [x y w h])             EL, every element given its :rect
#   (paint el canvas)                  EL drawn
#   (render el w h &named canvas)      a canvas W x H with EL arranged and
#                                      painted into it
#   (find el id)                       the element with :id ID

(import ./text)
(import ./canvas)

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

(set measure
     (fn measure [el]
       (def [cw ch] (content-size el))
       (def [l t r b] (frame el))
       (def ws (el :width))
       (def hs (el :height))
       [(if (number? ws) ws (+ l r cw)) (if (number? hs) hs (+ t b ch))]))

(defn- main-sizes
  "The sizes along the axis of KIDS (AXIS 0 across a row, 1 down a column) in
  ROOM cells: fixed and fitted as asked, the grown sharing what is left, the
  last cut first when they overflow."
  [kids axis room]
  (def key (if (= axis 0) :width :height))
  (def base (seq [k :in kids]
              (def spec (k key))
              (cond (number? spec) spec
                    (pos? (grow-weight spec)) 0
                    ((measure k) axis))))
  (def weights (map |(grow-weight ($ key)) kids))
  (def total-weight (sum weights))
  (var free (- room (sum base)))
  (if (and (pos? free) (pos? total-weight))
    (let [shares (map |(div (* free $) total-weight) weights)]
      (var odd (- free (sum shares)))
      (seq [[i b] :pairs base]
        (def extra (if (and (pos? odd) (pos? (weights i))) (do (-- odd) 1) 0))
        (+ b (shares i) extra)))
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
  (def natural (min room (cond (number? spec) spec ((measure k) (- 1 axis)))))
  (def size (if (or (pos? (grow-weight spec)) (and (= align :stretch) (not (number? spec)))) room natural))
  [(case align :center (div (- room size) 2) :end (- room size) 0) size])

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
          n (length kids)
          room (if (= axis 0) iw ih)
          sizes (main-sizes kids axis (- room (* gap (max 0 (dec n)))))
          spare (max 0 (- room (sum sizes) (* gap (max 0 (dec n)))))
          justify (el :justify)
          lead (case justify :center (div spare 2) :end spare 0)
          stretch (if (and (= justify :between) (> n 1)) spare 0)]
      (var at lead)
      (eachp [i k] kids
        (def size (sizes i))
        (def extra (if (pos? stretch) (+ (div stretch (dec n)) (if (< i (% stretch (dec n))) 1 0)) 0))
        (def [off cs] (cross-place k axis (if (= axis 0) ih iw) (el :align)))
        (def clipped (max 0 (min size (- room at))))
        (arrange k (if (= axis 0)
                     [(+ ix at) (+ iy off) clipped cs]
                     [(+ ix off) (+ iy at) cs clipped]))
        (+= at (+ size gap extra)))))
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
      (canvas/with-clip c (el :rect) (fn [] (each k (el :children) (paint k c))))))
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
