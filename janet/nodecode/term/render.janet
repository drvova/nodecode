# render.janet -- one frame onto the terminal.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/render.lisp (derived from cl-tuition's renderer.lisp),
# with the placement diff of src/term/image.lisp and the sixel bookkeeping
# of raster.lisp.  A frame is the view-state's rows laid out into cells, its
# overlay applied to them, diffed against the previous frame, and written
# inside a synchronized update so the terminal shows no tearing.  The mode
# transitions between the two view-states go first, the image placements
# are diffed after the cells, and the cursor, hidden for the whole paint, is
# placed and shown last, reached from where the paint left it.
#
# The two grids alternate: the buffer just diffed becomes the next frame's
# scratch, so a frame of an unchanged geometry allocates no grid.
#
# A placement is a table {:image :x :y :rows :columns :placement-id :crop-y
# :crop-height}, :image one of image/term's pictures ({:protocol :kitty :id
# ...}, {:protocol :sixel :data ...}, {:protocol :blocks :data GRID}).  A
# kitty picture not yet sent carries its transmission under :transmit,
# written ahead of its first placement and then dropped.

(import ./screen)
(import ./terminal)
(import ../image/term :as picture)

(defn make-renderer
  "The painter's memory: the last frame's cells and view-state, the
  terminal's size, the placements on screen."
  [&named width height]
  @{:last-buffer nil :last-view nil :width (or width 80) :height (or height 24)
    :last-images @[] :scratch nil :frames 0})

(defn- protocol [p] (get-in p [:image :protocol]))

(defn- same-placement? [a b]
  (and (= (a :image) (b :image)) (= (a :x) (b :x)) (= (a :y) (b :y)) (= (a :rows) (b :rows))
       (= (a :columns) (b :columns)) (= (a :placement-id) (b :placement-id))
       (= (a :crop-y) (b :crop-y)) (= (a :crop-height) (b :crop-height))))

(defn- member? [p ps] (some |(same-placement? p $) ps))

(defn- each-placement-cell [p buf f]
  (def img (p :image))
  (def x0 (p :x))
  (def y0 (p :y))
  (def x1 (min (buf :width) (+ x0 (or (img :columns) (p :columns) 0))))
  (def y1 (min (buf :height) (+ y0 (or (p :rows) (img :rows) 0))))
  (for y (max 0 y0) y1
    (for x (max 0 x0) x1
      (f (+ (* y (buf :width)) x)))))

(defn paint-block-images
  "Lay each block placement of PLACEMENTS into BUFFER's cells, over what the
  rows painted there."
  [buf placements]
  (each p placements
    (when (= :blocks (protocol p))
      (def grid (get-in p [:image :data]))
      (var y (p :y))
      (var n 0)
      (each row grid
        (when (or (>= y (buf :height)) (>= n (or (p :rows) (length grid)))) (break))
        (var x (p :x))
        (each spec row
          (when (>= x (buf :width)) (break))
          (when (and spec (>= x 0) (>= y 0))
            (def [ch fg bg] spec)
            (def i (+ (* y (buf :width)) x))
            (screen/set-cell! buf i ch 1 fg (if (= bg :keep) (in (buf :bg) i) bg) 0 nil))
          (++ x))
        (++ y) (++ n))))
  buf)

(defn- forget-departed-sixels [old-buffer old new]
  (when old-buffer
    (each p old
      (when (and (= :sixel (protocol p)) (not (member? p new)))
        (each-placement-cell p old-buffer |(put (old-buffer :attrs) $ -1))))))

(defn- damaged-sixels [old-buffer new-buffer old new]
  (when old-buffer
    (filter (fn [p]
              (and (= :sixel (protocol p)) (member? p old)
                   (do (var differ false)
                     (each-placement-cell p new-buffer
                                          (fn [i] (unless (and (= (in (old-buffer :ch) i) (in (new-buffer :ch) i))
                                                               (= (in (old-buffer :attrs) i) (in (new-buffer :attrs) i))
                                                               (= (in (old-buffer :fg) i) (in (new-buffer :fg) i))
                                                               (= (in (old-buffer :bg) i) (in (new-buffer :bg) i)))
                                                    (set differ true))))
                     differ)))
            new)))

(defn- render-placements [old new out force damaged]
  (each p (if force old (filter |(not (member? $ new)) old))
    (buffer/push out (picture/delete-placements (p :image) (p :placement-id))))
  (def placed (filter |(not= :blocks (protocol $))
                      (if force new (array/concat (filter |(not (member? $ old)) new) (or damaged @[])))))
  (each p placed
    # A kitty picture's transmission rides its first placement.
    (when-let [t (get-in p [:image :transmit])]
      (buffer/push out t)
      (put (p :image) :transmit nil))
    (buffer/push out (picture/place-image (p :image) (p :x) (p :y) :rows (p :rows) :columns (p :columns)
                                          :placement-id (p :placement-id) :crop-y (p :crop-y)
                                          :crop-height (p :crop-height))))
  (not (empty? placed)))

(defn resize
  "The terminal is WIDTH by HEIGHT now.  Another size than before: what it
  shows was cut or moved, and the next frame paints whole over a cleared
  screen, whatever size it has by then."
  [renderer width height]
  (unless (and (= width (renderer :width)) (= height (renderer :height)))
    (merge-into renderer {:width width :height height :clear-next true})
    (put renderer :last-buffer nil)))

(defn render
  "Paint VIEW, a view-state, through RENDERER: the escape bytes appended to
  OUT, which the caller writes to the terminal."
  [renderer view out]
  (def width (renderer :width))
  (def height (renderer :height))
  (terminal/apply-terminal-transitions (renderer :last-view) view out)
  (put renderer :last-view view)
  # The screen is cleared inside the synchronized update, so a terminal
  # that holds the frame shows no blank between.
  (def cleared (renderer :clear-next))
  (put renderer :clear-next nil)
  (def new (screen/parse-styled-string (view :rows) width height :buffer (renderer :scratch)))
  (def images (or (view :images) @[]))
  (paint-block-images new images)
  (when-let [overlay (view :overlay)] (overlay new))
  (forget-departed-sixels (renderer :last-buffer) (renderer :last-images) images)
  (buffer/push out "\e[?2026h\e[?25l")
  (when cleared (buffer/push out "\e[2J"))
  (def damaged (damaged-sixels (renderer :last-buffer) new (renderer :last-images) images))
  (def [x y] (screen/render-diff (renderer :last-buffer) new out :unknown-start true))
  (def placed (render-placements (renderer :last-images) images out (nil? (renderer :last-buffer)) damaged))
  (put renderer :last-images images)
  (when-let [[cx cy] (view :cursor)]
    (screen/move-cursor out (and (not placed) x) (and (not placed) y) cx cy)
    (buffer/push out "\e[?25h"))
  (buffer/push out "\e[?2026l")
  (put renderer :frames (inc (renderer :frames)))
  (put renderer :scratch (renderer :last-buffer))
  (put renderer :last-buffer new)
  renderer)

(defn forget
  "Forget the last frame, so the next one paints whole (after the terminal
  was handed away and taken back)."
  [renderer]
  (put renderer :last-buffer nil)
  (put renderer :last-view nil)
  (put renderer :last-images @[]))

(defn repaint
  "Paint the next frame whole over a cleared screen."
  [renderer]
  (forget renderer)
  (put renderer :clear-next true))
