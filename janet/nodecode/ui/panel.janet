# panel.janet -- the building blocks screens are made of besides bars: a
# panel (a surface), a scroll rail, a scrolled viewport, an overlay.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  Each answers a
# ui/layout element, so it goes wherever an element goes and paints both
# ways: onto a canvas (`layout/paint`) and as row strings
# (`layout/strings`).
#
#   (panel props & children)    a column on a ground: :ground (the pen's
#                               :on paints the subtree over it), :fill (its
#                               canvas ink), :pad, :border, :title, :gap;
#                               :heading, a one-row element (a bar) first
#   (rail props)                a one-column scroll rail: :total rows of
#                               which :visible (the rail's height by
#                               default) show from :offset, the track as
#                               long as they; the thumb's cells the
#                               segment :thumb, the track's :track (blank
#                               by default), blank below the track
#   (scroll props)              a viewport: :count rows from :offset, row I
#                               (fn [i width pen] -> string) (:row), and a
#                               rail beside them (:thumb, :track, :gap
#                               between), its thumb while they overflow
#   (overlay base layer &named align pad)
#                               LAYER over BASE, placed by ALIGN in the room
#                               PAD leaves; as strings a row the layer
#                               paints is the layer's whole

(import ./layout)
(import ./canvas)
(import ./list)

(defn panel
  "A column on a ground: PROPS as a column's, :ground the pen's (:on
  ground) paints its rows with, :fill its ink on a canvas, :heading a
  one-row element set first."
  [props & children]
  (def heading (props :heading))
  (layout/column props ;(if heading [heading] []) ;children))

(defn- thumb-rows [el h]
  (def visible (or (el :visible) h))
  (when (> (el :total) visible)
    (list/scrollbar-thumb visible visible (el :total) (el :offset))))

(defn rail
  "A scroll rail one column wide: PROPS :total, :visible (the rail's height
  by default: the track's length), :offset, :thumb (a segment) and :track
  (a segment, or nil for blank).  The thumb shows while :total passes
  :visible."
  [props]
  (layout/leaf
    (merge @{:width 1 :height :grow :size [1 0]
             :rows (fn [el [_ _ _ h] pen]
                     (def [top size] (or (thumb-rows el h) [h 0]))
                     (def thumb ((pen :seg) (el :thumb)))
                     (def track (if (el :track) ((pen :seg) (el :track)) ((pen :blank) 1)))
                     (seq [r :range [0 h]] (if (<= top r (+ top size -1)) thumb track)))
             :paint (fn [c [x y _ h] el]
                      (def [top size] (or (thumb-rows el h) [h 0]))
                      (for r 0 h
                        (def s (if (<= top r (+ top size -1)) (el :thumb) (el :track)))
                        (when s (canvas/write c x (+ y r) (s :text) (s :ink)))))}
           props)))

(defn scroll
  "A viewport: PROPS :count rows, the first shown :offset, row I painted by
  :row (fn [i width pen] -> string); a rail (:thumb, :track) :gap (1)
  columns to their right, its thumb shown while they overflow.  :id, :width,
  :height as an element's."
  [props]
  (def body (layout/leaf
              @{:width :grow :height :grow
                :rows (fn [_ [_ _ w h] pen]
                        (seq [r :range [0 h] :let [i (+ (props :offset) r)]]
                          (when (< i (props :count)) ((props :row) i w pen))))}))
  (def bar (rail {:total (props :count) :offset (props :offset) :thumb (props :thumb) :track (props :track)}))
  (layout/row {:id (props :id) :width (or (props :width) :grow) :height (or (props :height) :grow)
               :gap (or (props :gap) 1)}
              body bar))

(defn overlay
  "LAYER over BASE: BASE takes the whole, LAYER its own size placed by ALIGN
  (:center by default) inside PAD.  As strings, a row LAYER paints is
  LAYER's row, blank around it; on a canvas it is laid over BASE's cells."
  [base layer &named align pad]
  (layout/stack {} base (layout/stack {:align (or align :center) :pad pad} layer)))
