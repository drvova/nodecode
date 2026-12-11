# images.janet -- the transcript's pictures on the terminal: what the
# terminal said it takes them as, and the placements that draw each band's
# picture over its reserved rows as the transcript scrolls.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/view.lisp's image half (image-protocol, block-cell,
# ensure-kitty-image, raster-image, ensure-raster-image, kitty-image-box,
# image-placements) and of frame.lisp's folds of the terminal's answers
# (the kitty graphics query, DA1, XTVERSION, the cell size).  The queries
# go out once as the TUI boots (`probe-terminal`); the answers arrive as
# messages through term/input.janet.  A kitty picture is transmitted once,
# its escapes riding its first placement (term/render.janet), and placed
# through a source rectangle of the rows that show; a sixel or block
# picture is drawn again for the rows that show.  Placement identity is
# deterministic, so an unchanged frame emits no image traffic.  Sixteen
# pictures are held at once (upstream's Zig max_cached_images).

(import ../term/message :as msg)
(import ../image/term :as picture)
(import ../image/media)
(import ../image/fit)
(import ../image/jpeg)
(import ../util)
(import ./theme)
(import ./model :as m)
(import ./transcript/pictures)

(def max-cached-images "Pictures one shell holds at once." 16)
(def band-top "The frame row (0-based) the transcript band starts on." 3)

(defn image-protocol
  "How MODEL's terminal takes a picture: :kitty once it answered the kitty
  graphics query OK; once it answered DA1 instead, :sixel when that listed
  sixel, else :blocks where the colour profile draws block glyphs; nil
  until then, and for a terminal of no colour."
  [model]
  (def graphics (model :terminal-graphics))
  (cond (model :kitty-graphics) :kitty
        (nil? graphics) nil
        (= graphics :sixel) :sixel
        (index-of (theme/effective-color-profile) [:truecolor :ansi256]) :blocks))

(defn probe-terminal
  "The queries the TUI asks its terminal as it boots, a terminal-io
  message: the kitty graphics query (none behind a multiplexer), then the
  cell size, XTVERSION and DA1, which every terminal answers, in order."
  []
  (def mux (picture/multiplexer))
  (msg/terminal-io (fn [out] (buffer/push out (picture/kitty-query mux) picture/attributes-query))))

(defn fold-terminal-answer
  "Fold one of the terminal's answers M into MODEL; whether it was one."
  [model m]
  (case (m :type)
    :kitty-graphics (do (put model :kitty-graphics (truthy? (m :ok))) true)
    :device-attributes
    (do (put model :terminal-graphics
             (if (and (index-of 4 (or (m :attributes) [])) (nil? (picture/multiplexer))) :sixel :none))
      true)
    :terminal-version (do (put model :terminal-name (m :name)) true)
    :cell-size
    (do (when (and (pos? (or (m :width) 0)) (pos? (or (m :height) 0)))
          (put model :cell-pixels [(m :width) (m :height)]))
      true)
    false))

(defn- cache [model k]
  (or (model k) (let [t @{}] (put model k t) t)))

(defn- image-bytes [path]
  (when (and path (util/file? path))
    (def size (os/stat path :size))
    (when (<= size (* 8 1024 1024)) (slurp path))))

(defn- png-base64
  "PATH's picture as base64 PNG: its own bytes when they are a PNG, else
  its pixels encoded as one; nil when nothing here opens it."
  [path]
  (when-let [b (image-bytes path)
             kind (media/media-type b)]
    (if (= kind "image/png")
      (util/base64-encode b)
      (let [px (fit/image-pixels b kind)
            px (if (= kind "image/jpeg") (fit/orient-pixels px (jpeg/orientation b)) px)]
        (util/base64-encode (fit/pixels-png px))))))

(defn ensure-kitty-image
  "The transmitted kitty picture for PAYLOAD under KEY, cached: its escapes
  ride its first placement.  nil when the payload opens no picture, it
  failed before, or the cache is full."
  [model key payload]
  (def c (cache model :kitty-image-cache))
  (def hit (c key))
  (cond (dictionary? hit) hit
        (or (= hit :failed) (>= (length c) max-cached-images)) nil
        (let [encoded (try (png-base64 payload) ([_] nil))
              image (when encoded
                      (let [[escapes image] (picture/kitty-transmit encoded)]
                        (put image :transmit escapes)
                        image))]
          (put c key (or image :failed))
          image)))

(defn block-cell
  "The pixels [width height] a cell of MODEL's block picture holds (image/term's block-cell)."
  [model]
  (picture/block-cell (model :terminal-name) :mux (picture/multiplexer)
                      :alacritty-window (os/getenv "ALACRITTY_WINDOW_ID")))

(defn raster-image
  "ENTRY's picture as a sixel or block picture (PROTOCOL) for a band of
  ROWS rows, the VISIBLE on screen below the SKIP scrolled above it, COLUMNS
  wide, under CELL ([width height] pixels a cell), each pixel ASPECT times
  as tall as wide.  nil when none of it falls in the rows shown."
  [entry protocol rows skip visible columns cell &opt aspect]
  (def aspect (or aspect 1))
  (def px (entry :pixels))
  (def [tw th] (picture/raster-size (px :width) (px :height) rows columns cell aspect))
  (def [cw ch] cell)
  (def profile (theme/effective-color-profile))
  (def shape [protocol cell tw th profile])
  (unless (deep= shape (entry :shape))
    (def small (fit/shrink-pixels px tw th))
    (def colors (picture/raster-colors (small :data) tw th (small :channels)))
    (put entry :shape shape) (put entry :images @[])
    (if (= protocol :sixel)
      (let [[indices palette] (picture/quantize-colors colors)]
        (put entry :indices indices) (put entry :palette palette))
      (let [sgr (fn [c fg] (picture/color-sgr c fg profile))]
        (put entry :grid (if (deep= cell [1 2])
                           (picture/half-block-grid colors tw th sgr)
                           (picture/mosaic-grid colors tw th sgr cell))))))
  (def top (min th (* skip ch)))
  (def bottom (min th (* (+ skip visible) ch)))
  (when (< top bottom)
    (def cut [top bottom])
    (or (get (find |(deep= ($ 0) cut) (entry :images)) 1)
        (let [image (if (= protocol :sixel)
                      @{:protocol :sixel :width tw :height (- bottom top)
                        :columns (math/ceil (/ tw cw)) :rows (math/ceil (/ (- bottom top) ch))
                        :data (picture/sixel-data (entry :indices) (entry :palette) tw (- bottom top) top)}
                      (let [grid (entry :grid)]
                        @{:protocol :blocks :width tw :height (- bottom top)
                          :columns (math/ceil (/ tw cw)) :rows (math/ceil (/ (- bottom top) ch))
                          :data (array/slice grid (math/floor (/ top ch)) (min (length grid) (math/ceil (/ bottom ch))))}))]
          (array/insert (entry :images) 0 [cut image])
          (while (> (length (entry :images)) 8) (array/pop (entry :images)))
          image))))

(defn ensure-raster-image
  "The sixel or block picture (PROTOCOL) drawing PAYLOAD under KEY for a
  band of ROWS rows, VISIBLE of them below the SKIP above, COLUMNS wide; nil
  when the payload opens no picture or the cache is full."
  [model protocol key payload rows skip visible columns]
  (def c (cache model :raster-cache))
  (var entry (c key))
  (cond
    (= entry :failed) nil
    (and (nil? entry) (>= (length c) max-cached-images)) nil
    (do
      (unless entry
        (def px (try (when-let [b (image-bytes payload) kind (media/media-type b)]
                       (def px (fit/image-pixels b kind))
                       (if (= kind "image/jpeg") (fit/orient-pixels px (jpeg/orientation b)) px))
                  ([_] nil)))
        (set entry (if px @{:pixels px :images @[]} :failed))
        (put c key entry))
      (when (dictionary? entry)
        (try
          (if (= protocol :sixel)
            (raster-image entry protocol rows skip visible columns (or (model :cell-pixels) picture/sixel-cell-pixels))
            (let [cell (block-cell model)]
              (raster-image entry protocol rows skip visible columns cell (/ (* 2 (cell 0)) (cell 1)))))
          ([_] (put c key :failed) nil))))))

(defn- toast-rows-cover? [model top rows]
  (some (fn [[_ _ ty trows]] (and (< ty (+ top rows)) (< top (+ ty (length trows)))))
        (or (model :toast-layout) [])))

(defn image-placements
  "The placements drawing the pictures whose bands show in the transcript
  band, through the terminal's protocol: each at the first row of its band
  that shows, at the body column.  None while a dialog is open over the
  frame."
  [model]
  (def protocol (image-protocol model))
  (def w (model :band))
  (def bands (and w (w :image-bands)))
  (when (and protocol bands (not (empty? bands)) (not (model :dialog)) (not (model :sheet)))
    (def width (or (w :width) (m/transcript-text-width (model :term-width))))
    (def columns (max 8 (- width 4)))
    (def x (+ 2 ((theme/body-gutter :image-slot) 2)))
    (def counts @{})
    (def out @[])
    (var above nil)
    (for row 0 (w :height)
      (def index (m/band-window-row-index w row))
      (when-let [[opens image] (and index (find (fn [[at img]] (and (<= at index)
                                                                    (< index (+ at (pictures/image-preview-rows img width)))))
                                                bands))
                 skip (- index opens)]
        (when (or (zero? skip) (not= above (dec index)))
          (def payload (pictures/image-preview-payload image))
          (def band (pictures/image-preview-rows image width))
          (def key (or (image "id") payload))
          (def visible (min (- band skip) (- (w :height) row)))
          (def img (and payload
                        (if (= protocol :kitty)
                          (ensure-kitty-image model key payload)
                          (ensure-raster-image model protocol key payload band skip visible columns))))
          (def [cols span] (if (and img (= protocol :kitty))
                             (picture/kitty-box (img :width) (img :height) band columns (model :cell-pixels))
                             [nil band]))
          (def rows (min (- span skip) (- (w :height) row)))
          (def height (and img (= protocol :kitty) (< 0 rows span) (img :height)))
          (def top (+ band-top row))
          (when (and img (pos? rows)
                     (or (not= protocol :kitty) (= rows span) height)
                     (or (= protocol :blocks) (not (toast-rows-cover? model top rows))))
            (def id (or (img :id) img))
            (put counts id (inc (or (counts id) 0)))
            (array/push out @{:image img :x x :y top :rows rows :columns cols
                              :placement-id (counts id)
                              :crop-y (and height (math/round (/ (* height skip) span)))
                              :crop-height (and height (max 1 (math/round (/ (* height rows) span))))}))))
      (set above index))
    out))
