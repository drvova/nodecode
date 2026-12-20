# bar.janet -- a bar: one row of segments in a left lane and a right lane,
# the right one chosen from alternatives by what fits.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A segment is a
# table with a :text (ui/text's segments); its other keys are the pen's
# (a ui/layout pen paints it) or, on a canvas, its :ink.  A bar is
#
#   LEAD blank columns | the left lane | a spacer | the right lane | pad
#
# The left lane is cut with an … to the room after LEAD.  RIGHT is a list
# of alternatives, the first the most wanted: the first that fits with
# MIN-GAP columns before it and TRAIL after stands, else none does --
# header and footer rows shed their less wanted parts this way.  A :flush
# right lane ends TRAIL columns from the edge (the spacer takes the slack,
# or FILL does: a function of the spacer's width giving segments exactly
# that wide, say a gauge between the lanes);
# otherwise it follows the left lane MIN-GAP columns on.  Without a right
# lane, :align :center or :end places the left lane in the room (as though
# SPAN columns wide when given), the spaces before it a spacer segment.
# Spacers are segments, painted by the pen; LEAD is the pen's :blank, the
# room the lanes leave at the end its :pad.
#
#   (fit left right width &named lead trail min-gap flush align span fill
#        fallback-gap)                the laid bar: :segs :used :right :lead
#   (render bar width pen)            its row string under a ui/layout pen
#   (spans bar key)                   [from to value] of the segments
#                                     carrying KEY (click targets)
#   (node props)                      a one-row ui/layout leaf: :left
#                                     :right and the options above as
#                                     props; laid at its width, the laid
#                                     bar left in its :bar

(import ./text)
(import ./canvas)
(import ./layout)

(defn- spacer [n] @{:text (text/spaces n)})

(defn fit
  "LEFT and the first of the RIGHT alternatives that fits laid in WIDTH
  columns: a table of :segs (the segments in order, spacers included),
  :used (the columns LEAD and they take), :right (the alternative that
  stood, or nil) and :lead.  FILL, (fn [n]) -> segs or nil, draws the gap;
  with no alternative fitting MIN-GAP the alternatives try FALLBACK-GAP (a
  gap, or a list of narrowing gaps tried in turn), and with none fitting
  those either it takes the room alone."
  [left right width &named lead trail min-gap flush align span fill fallback-gap]
  (default lead 0) (default trail 0) (default min-gap 0) (default flush true)
  (def left (text/clip-segs left (max 1 (- width lead)) :mark "…"))
  (def lw (text/segs-width left))
  (var rw 0)
  (defn first-fit [gap] (find |(<= (+ lead lw gap (set rw (text/segs-width $)) trail) width) (or right [])))
  (def room (- width lead lw trail))
  (var chosen (first-fit min-gap))
  # An alternative at the narrower gap outranks the fill alone.
  (each gap (if (indexed? fallback-gap) fallback-gap (if fallback-gap [fallback-gap] []))
    (unless chosen (set chosen (first-fit gap))))
  (def alone (and (not chosen) fill (pos? room) (fill room)))
  (def segs @[])
  (var used (+ lead lw))
  (cond
    chosen
    (let [gap (if flush (- width lead lw rw trail) min-gap)]
      (array/concat segs left)
      (when (pos? gap)
        (array/concat segs (or (and fill (fill gap)) [(spacer gap)]))
        (+= used gap))
      (array/concat segs chosen)
      (+= used rw))
    alone
    (do (array/concat segs left alone)
      (+= used room))
    (and align (not= align :start))
    (let [room (- width lead trail)
          slack (max 0 (- room (or span lw)))
          lag (if (= align :center) (math/floor (/ slack 2)) slack)]
      (array/push segs (spacer lag))
      (+= used lag)
      (array/concat segs left))
    (array/concat segs left))
  @{:segs segs :used used :right chosen :lead lead})

(defn render
  "BAR, laid by `fit` in WIDTH columns, as one row string through PEN (a
  ui/layout pen): LEAD blank, the segments, the pad to WIDTH."
  [bar width pen]
  (def out @"")
  (when (pos? (bar :lead)) (buffer/push out ((pen :blank) (bar :lead))))
  (each s (bar :segs) (buffer/push out ((pen :seg) s)))
  (def pad (- width (bar :used)))
  (when (pos? pad) (buffer/push out ((pen :pad) pad)))
  (string out))

(defn spans
  "[from to value] for each segment of BAR carrying KEY: columns from the
  bar's left, TO past the last cell."
  [bar key]
  (def out @[])
  (var col (bar :lead))
  (each s (bar :segs)
    (def w (text/display-width (s :text)))
    (when (and (s key) (pos? w)) (array/push out [col (+ col w) (s key)]))
    (+= col w))
  out)

(defn paint
  "BAR onto row Y of canvas C from column X, each segment in its :ink."
  [bar c x y]
  (var at (+ x (bar :lead)))
  (each s (bar :segs) (set at (canvas/write c at y (s :text) (s :ink))))
  c)

(defn node
  "A one-row ui/layout leaf of the bar PROPS describe (:left, :right and
  `fit`'s options, and an element's :id :width (:grow by default)
  :min-width :max-width :priority :pen :ground): `fit` at its arranged
  width, the result kept in its :bar."
  [props]
  (def opts (fn [w] (fit (or (props :left) []) (props :right) w
                         :lead (props :lead) :trail (props :trail) :min-gap (props :min-gap)
                         :flush (get props :flush true) :align (props :align) :span (props :span)
                         :fill (props :fill) :fallback-gap (props :fallback-gap))))
  (layout/leaf
    @{:id (props :id) :width (or (props :width) :grow) :height 1 :priority (props :priority)
      :min-width (props :min-width) :max-width (props :max-width) :pen (props :pen) :ground (props :ground)
      :size [(+ (or (props :lead) 0) (text/segs-width (or (props :left) [])) (or (props :trail) 0)) 1]
      :rows (fn [el [_ _ w _] pen]
              (def b (opts w))
              (put el :bar b)
              [(render b w pen)])
      :paint (fn [c [x y w _] el]
               (def b (opts w))
               (put el :bar b)
               (paint b c x y))}))
