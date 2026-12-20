# animate.janet -- the frame's light: the fading places, the running
# lines' ember, the glints crossing chips that just arrived, and the clock
# that repaints them.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/view.lisp's fade-overlay, ember-heat, ember-overlay and
# glint-overlay, and of frame.lisp's band walk that finds their rows on
# screen.  The layout marks painted rows (transcript/layout.janet's
# fade-line, ember-line and row-glints); `note-band-rows` finds the marked
# rows the band shows this frame; `animation-overlay` paints their light
# over the frame's cells; `animation-tick`, a frame tick hook, says when a
# tick that moved nothing else repaints.  The home mark's glow is
# paint.janet's (it is cells of the landing screen, not an overlay).
#
# An ember flares when its call is first seen and whenever the call's
# background exec writes a line (the band row's line count, tui/execs.janet),
# then breathes while it is quiet.

(import ./theme)
(import ./select)
(import ./model :as m)
(import ./transcript/layout :as lay)
(import ./transcript/fades)

(def ember-flare-ms "Milliseconds a flare takes to cool back to the line's amber." 700)
(def ember-breath-ms "Milliseconds one breath of a quiet running line takes." 2400)
(def ember-breath-heat "How hot a breath runs at its peak, a flare's being 1." 0.3)
(def glint-ms "Milliseconds a glint takes to cross a chip that has just arrived." 800)
(def inset "Columns the band insets its rows." 2)

(defn- words-span
  "[X0 X1) frame cells PLAIN's words take on its row: from its first glyph
  to past its last, past the inset."
  [plain]
  (def text (string/trimr (or plain "")))
  (def lead (or (find-index |(not= $ 32) text) (length text)))
  [(+ inset (theme/text-display-width (string/slice text 0 lead)))
   (+ inset (theme/text-display-width text))])

(defn note-band-rows
  "Note where this frame's VISIBLE band rows ([painted plain ref] each, from
  row 0) stand that the light paints: the running lines (:ember-rows, [Y X0
  X1 CALL]), the places still fading (:fade-rows, [Y X0 X1 FADE ITEM]), the
  chips a glint still crosses (:glint-rows, [Y X0 X1 AT])."
  [model visible]
  (def now (fades/now-ms))
  (def embers @[]) (def fading @[]) (def glints @[])
  (def band-top (m/band-top model))
  (eachp [r entry] visible
    (def painted (get entry 0))
    (def y (+ band-top r))
    (when (and painted (pos? (length painted)))
      (when-let [call (lay/ember-line painted)]
        (array/push embers [y ;(words-span (entry 1)) call]))
      (when-let [[fade item] (lay/fade-line painted)]
        (unless (fades/fade-settled? fade now)
          (array/push fading [y ;(words-span (entry 1)) fade item])))
      (each [x0 x1 at] (or (lay/row-glints painted) [])
        (when (and at (< (- now at) glint-ms))
          (array/push glints [y (+ inset x0) (+ inset x1) at])))))
  (put model :ember-rows embers)
  (put model :fade-rows fading)
  (put model :glint-rows glints)
  model)

(def- ember-stamps (table/weak-keys 64))

(defn- written-lines
  "The lines CALL's exec among BACKGROUNDS (the band's rows) has written, 0
  for a call with none."
  [call backgrounds]
  (def id (get call :tool-call-id))
  (def exec (when id (find |(= id ($ :tool-call-id)) (or backgrounds []))))
  (if exec (or (exec :lines) 0) 0))

(defn ember-heat
  "How hot CALL's listed line burns at NOW, in twentieths: 0 its amber, 20
  white-hot.  A flare when it is first seen and whenever its exec among
  BACKGROUNDS writes a line, then a breath while it is quiet."
  [call &opt now backgrounds]
  (def now (or now (fades/now-ms)))
  (def lines (written-lines call backgrounds))
  (var stamp (ember-stamps call))
  (unless (and stamp (= lines (stamp 0)))
    (set stamp [lines now])
    (put ember-stamps call stamp))
  (def quiet (- now (stamp 1)))
  (math/round (* 20 (if (< quiet ember-flare-ms)
                      (math/pow (- 1 (/ quiet ember-flare-ms)) 2)
                      (* ember-breath-heat (/ (- 1 (math/cos (/ (* 2 math/pi (- quiet ember-flare-ms)) ember-breath-ms))) 2))))))

(defn ember-heats "The heat of each running line the last frame showed." [model &opt now]
  (def backgrounds (get-in model [:state :background-rows]))
  (map |(ember-heat ($ 3) now backgrounds) (or (model :ember-rows) [])))

(defn- ink-rgb [sgr]
  (or (select/sgr-rgb sgr) ((theme/style-for-tone :foreground) :fg)))

(defn fade-paint
  "The fading rows' light over BUFFER: a cell's ink blended toward the
  ground under it; a place whose tokens come up one by one lights each on
  its own, counted in reading order down its rows."
  [model buffer profile now]
  (def canvas (or (lay/canvas-rgb) [0 0 0]))
  (def blends @{})
  (def counts @{})
  (def width (buffer :width))
  (defn paint [i light]
    (when (< light 100)
      (def fg (in (buffer :fg) i))
      (def bg (in (buffer :bg) i))
      (def k [fg bg light])
      (def sgr (or (blends k)
                   (let [v (theme/color-sgr (theme/blend-rgb (ink-rgb fg) (or (select/sgr-rgb bg) canvas) light) true profile)]
                     (put blends k v) v)))
      (when sgr (put (buffer :fg) i sgr))))
  (each [y x0 x1 fade item] (or (model :fade-rows) [])
    (when (< y (buffer :height))
      (if (and (pos? (fade :step)) (= item (fades/fade-on fade now)) (not= item (fade :leaving)))
        (do (var token (or (counts fade) -1))
          (var blank true)
          (for x x0 (min x1 width)
            (def i (+ (* y width) x))
            (def space (and (= " " (in (buffer :ch) i)) (pos? (in (buffer :w) i))))
            (when (and blank (not space)) (++ token))
            (set blank space)
            (unless space (paint i (fades/fade-light fade item now (max 0 token)))))
          (put counts fade token))
        (let [light (fades/fade-light fade item now)]
          (for x x0 (min x1 width) (paint (+ (* y width) x) light)))))))

(defn ember-paint
  "The running lines' heat over BUFFER: a warm cell's ink the line's amber
  blended toward its white-hot, the title's ink with a quarter of the amber."
  [model buffer profile heats]
  (def amber ((theme/style-for-tone :tool) :fg))
  (def core (theme/blend-rgb ((theme/style-for-tone :title) :fg) amber 75))
  (def width (buffer :width))
  (eachp [k [y x0 x1]] (or (model :ember-rows) [])
    (def heat (get heats k 0))
    (when (and amber core (pos? heat) (< y (buffer :height)))
      (def fg (theme/color-sgr (theme/blend-rgb core amber (* 5 heat)) true profile))
      (for x x0 (min x1 width) (put (buffer :fg) (+ (* y width) x) fg)))))

(defn glint-paint
  "The glints crossing chips just arrived over BUFFER: a band of the chip's
  ink laid into its ground, eased in from the left and out past the right.
  Truecolor only: quantized, the band jumps."
  [model buffer now]
  (def glow (theme/blend-rgb ((theme/style-for-tone :inline-strong) :fg) ((theme/style-for-tone :chip) :bg) 55))
  (def width (buffer :width))
  (each [y x0 x1 at] (or (model :glint-rows) [])
    (when (and glow (< y (buffer :height)))
      (def s (min 1 (/ (- now at) glint-ms)))
      (def half (max 1.5 (* 0.45 (- x1 x0))))
      (def centre (+ x0 (- half) (* (/ (- 1 (math/cos (* math/pi s))) 2) (+ (- x1 x0) half half))))
      (for x x0 (min x1 width)
        (def heat (- 1 (/ (math/abs (- (+ x 0.5) centre)) half)))
        (when (pos? heat)
          (def i (+ (* y width) x))
          (put (buffer :bg) i (theme/color-sgr (theme/blend-rgb glow (or (select/sgr-rgb (in (buffer :bg) i)) glow)
                                                                 (math/round (* 100 heat)))
                                               false :truecolor)))))))

(defn animation-overlay
  "The frame's light as one paint over its cells, or nil while nothing
  shows: the fades, the ember, the glints.  No light under :none."
  [model]
  (def profile (theme/effective-color-profile))
  (def now (fades/now-ms))
  (def fading (and (not (empty? (or (model :fade-rows) [])))
                   (not (all |(fades/fade-settled? ($ 3) now) (model :fade-rows)))))
  (put model :fade-painted (not fading))
  (def heats (put model :ember-painted (ember-heats model now)))
  (def embers (some pos? heats))
  (def glints (and (= profile :truecolor) (not (empty? (or (model :glint-rows) [])))))
  (when (and (not= profile :none) (or fading embers glints))
    (fn [buffer]
      (when fading (fade-paint model buffer profile now))
      (when embers (ember-paint model buffer profile heats))
      (when glints (glint-paint model buffer now)))))

(defn fade-due?
  "Whether a row on screen stands in a place gone over to what holds it:
  the thing that left is out, and a render puts the newcomer where it stood."
  [model &opt now]
  (def now (or now (fades/now-ms)))
  (truthy? (some (fn [[_ _ _ fade item]] (and (not= item (fades/fade-on fade now)) (= item (fade :leaving))))
                 (or (model :fade-rows) []))))

(defn animation-moved?
  "Whether the light moved since the last frame painted it: a running line
  burns hotter or cooler, a place still rises (or stood still since it was
  painted lower), a glint still crosses."
  [model]
  (def now (fades/now-ms))
  (or (and (not (empty? (or (model :ember-rows) [])))
           (not (deep= (ember-heats model now) (model :ember-painted))))
      (and (not (empty? (or (model :fade-rows) [])))
           (or (not (all |(fades/fade-settled? ($ 3) now) (model :fade-rows))) (not (model :fade-painted))))
      (not (empty? (or (model :glint-rows) [])))))
