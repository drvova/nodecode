# fit.janet -- an image as a provider takes it: shrunk, re-encoded.
#
# SPDX-License-Identifier: MIT
#
# Upstream's engine/image/image-fit.lisp (itself pi's resize, earendil-works/
# pi, packages/coding-agent/src/utils/image-resize-core.ts, with the
# smaller-of fix of its #11577).  An image past `max-side` or
# `send-max-bytes` is decoded, shrunk by area and re-encoded, keeping
# whichever of PNG and JPEG comes out smaller, so a photo goes as a JPEG and
# a screenshot as a PNG; when neither fits, JPEG at lower qualities, then a
# quarter smaller a side.  An image within both goes as its own bytes.  PNG
# is read and written here, JPEG read and written in jpeg.janet, WebP read
# in webp.janet, a GIF's first frame in gif.janet.  A file none of them
# reads goes through whichever transcoder the box has (media.janet) and then
# through the PNG reader, and with none installed it goes as itself when it
# is within what a provider takes whole.
#
# Decoded, an image is its pixels: a table {:width :height :channels :data},
# DATA a buffer of 8-bit samples, row-major, 1 channel for gray, 3 for RGB,
# 4 for RGBA.  Every reader lands there and every writer starts there.

(import ../util)
(import ../registry)
(import ../slot)
(import ./zlib)
(import ./media)

# The codecs are wanted only when a picture is: the built executable carries
# them packed (slot.janet), unpacked the first time one is.
(def- jpeg-slot (slot/declare "./jpeg" ['decode 'encode 'orientation]))
(def- gif-slot (slot/declare "./gif" ['decode]))
(def- webp-slot (slot/declare "./webp" ['decode]))

(defn jpeg-decode "jpeg.janet's decode." [& args] ((slot/resolve jpeg-slot 'decode) ;args))
(defn jpeg-encode "jpeg.janet's encode." [& args] ((slot/resolve jpeg-slot 'encode) ;args))
(defn jpeg-orientation "jpeg.janet's orientation: the EXIF orientation of JPEG bytes." [& args]
  ((slot/resolve jpeg-slot 'orientation) ;args))
(defn gif-decode "gif.janet's decode." [& args] ((slot/resolve gif-slot 'decode) ;args))
(defn webp-decode "webp.janet's decode." [& args] ((slot/resolve webp-slot 'decode) ;args))

# ------------------------------------------------------------- the ceilings

(def limits
  "The ceilings, upstream's values:
  :max-side      the longest side, in pixels, an image reaches a model at;
  :send-max-bytes one image's bytes as a provider receives them (Anthropic's
                 5 MiB of base64 less half a MiB, as bytes: 3,538,944);
  :whole-max-bytes an image no codec here opens goes as itself up to this
                 (5 MiB of base64, as bytes);
  :whole-max-side and no wider or taller than this;
  :max-pixels    the pixels an image is opened at, read from its header first;
  :jpeg-qualities the JPEG qualities tried, best first;
  :read-max-bytes the largest file `look` reads to fit."
  @{:max-side 2000
    :send-max-bytes (div (* 9 1024 1024 3) 8)
    :whole-max-bytes (div (* 5 1024 1024 3) 4)
    :whole-max-side 8000
    :max-pixels (* 8000 8000)
    :jpeg-qualities [80 70 55 40]
    :read-max-bytes (* 64 1024 1024)})

(defn unfit
  "Raise the refusal FIT-IMAGE and the readers raise: REASON in words a
  refusal can carry."
  [reason]
  (error @{:image-unfit true :reason reason}))

(defn unfit-reason
  "The reason an error value E carries: an unfit refusal's, else E as text."
  [e]
  (if (and (table? e) (e :image-unfit)) (e :reason) (string e)))

(defn commas
  "N with its thousands separated by commas, as upstream's ~:d writes it."
  [n]
  (def s (string (math/floor n)))
  (def out @"")
  (def k (length s))
  (for i 0 k
    (when (and (pos? i) (zero? (% (- k i) 3))) (buffer/push out ","))
    (buffer/push out (string/slice s i (+ i 1))))
  (string out))

(defn pixels
  "WIDTH x HEIGHT pixels of CHANNELS samples, DATA or all zero."
  [width height channels &opt data]
  @{:width width :height height :channels channels
    :data (or data (buffer/new-filled (* width height channels) 0))})

# ------------------------------------------------------------- PNG, read
# Every PNG the format allows: gray, RGB, palette, gray with alpha and RGBA,
# at each depth it allows, a tRNS colour or table, Adam7 interlaced or not.
# Sixteen-bit samples keep their high byte.  Ancillary chunks are skipped.

(def- adam7 [[0 0 8 8] [4 0 8 8] [0 4 4 8] [2 0 4 4] [0 2 2 4] [1 0 2 2] [0 1 1 2]])

(defn- unfilter
  "Undo, in place, the filter on the STRIDE bytes of RAW at START, whose type
  is the byte before them; PRIOR is where the row above starts, or nil."
  [raw start stride bpp prior]
  (def f (get raw (- start 1)))
  (def end (+ start stride))
  (case f
    0 nil
    1 (do (var i (+ start bpp))
        (while (< i end)
          (put raw i (band (+ (get raw i) (get raw (- i bpp))) 255))
          (++ i)))
    2 (when prior
        (var i start)
        (var p prior)
        (while (< i end)
          (put raw i (band (+ (get raw i) (get raw p)) 255))
          (++ i) (++ p)))
    3 (do
        (var i start)
        (def lead (+ start bpp))
        (while (< i end)
          (def a (if (>= i lead) (get raw (- i bpp)) 0))
          (def b (if prior (get raw (+ prior (- i start))) 0))
          (put raw i (band (+ (get raw i) (brshift (+ a b) 1)) 255))
          (++ i)))
    4 (do
        (var i start)
        (def lead (+ start bpp))
        (while (< i end)
          (def left (>= i lead))
          (def a (if left (get raw (- i bpp)) 0))
          (def b (if prior (get raw (+ prior (- i start))) 0))
          (def c (if (and prior left) (get raw (+ prior (- i start bpp))) 0))
          (def p (- (+ a b) c))
          (def pa (math/abs (- p a)))
          (def pb (math/abs (- p b)))
          (def pc (math/abs (- p c)))
          (def pred (if (and (<= pa pb) (<= pa pc)) a (if (<= pb pc) b c)))
          (put raw i (band (+ (get raw i) pred) 255))
          (++ i)))
    (unfit (string "a PNG row names filter " f ", which PNG has not"))))

(defn- put-row
  "Write the PW pixels of one undone PNG row of RAW at START into DATA, the
  CHANNELS-sample image WIDTH wide, at row Y from column X0 every DX columns."
  [raw start pw depth color palette trns data channels width x0 dx y]
  (def base (* (+ (* y width) x0) channels))
  (if (and (= depth 8) (= dx 1) (nil? trns)
           (or (and (= color 0) (= channels 1)) (and (= color 2) (= channels 3))
               (and (= color 6) (= channels 4))))
    (buffer/blit data raw base start (+ start (* pw channels)))
    (do
      (def samples (case color 0 1 2 3 3 1 4 2 6 4))
      (def top (- (blshift 1 depth) 1))
      (def key (when (and trns (or (= color 0) (= color 2)))
                 (seq [i :range [0 (- (length trns) 1) 2]] (media/be trns i 2))))
      (defn sample [i k]
        (def n (+ (* i samples) k))
        (case depth
          8 (get raw (+ start n))
          16 (+ (* 256 (get raw (+ start (* 2 n)))) (get raw (+ start (* 2 n) 1)))
          (let [bit (* n depth)
                byte (get raw (+ start (brshift bit 3)))]
            (band (brshift byte (- 8 depth (band bit 7))) top))))
      (defn eight [v]
        (case depth 16 (brshift v 8) 8 v (div (* v 255) top)))
      (def step (* dx channels))
      (var at base)
      (for i 0 pw
        (var r 0) (var g 0) (var b 0) (var a 255)
        (case color
          0 (let [v (sample i 0) e (eight v)]
              (set r e) (set g e) (set b e)
              (when (and key (= v (key 0))) (set a 0)))
          2 (let [rv (sample i 0) gv (sample i 1) bv (sample i 2)]
              (set r (eight rv)) (set g (eight gv)) (set b (eight bv))
              (when (and key (>= (length key) 3) (= rv (key 0)) (= gv (key 1)) (= bv (key 2))) (set a 0)))
          3 (let [index (sample i 0)]
              (if (< (+ (* 3 index) 2) (length palette))
                (do (set r (get palette (* 3 index))) (set g (get palette (+ 1 (* 3 index))))
                  (set b (get palette (+ 2 (* 3 index))))
                  (when (and trns (< index (length trns))) (set a (get trns index))))
                (do (set r 0) (set g 0) (set b 0))))
          4 (let [e (eight (sample i 0))] (set r e) (set g e) (set b e) (set a (eight (sample i 1))))
          6 (do (set r (eight (sample i 0))) (set g (eight (sample i 1))) (set b (eight (sample i 2)))
              (set a (eight (sample i 3)))))
        (case channels
          1 (put data at r)
          3 (do (put data at r) (put data (+ at 1) g) (put data (+ at 2) b))
          (do (put data at r) (put data (+ at 1) g) (put data (+ at 2) b) (put data (+ at 3) a)))
        (+= at step)))))

(defn png-pixels
  "The PNG BYTES decoded to pixels: gray without transparency stays one
  channel, a palette or RGB without it three, anything with alpha or a tRNS
  four. Raises an unfit refusal on bytes it cannot read."
  [b]
  (var pos 8)
  (def end (length b))
  (var width nil) (var height nil) (var depth nil) (var color nil) (var interlace nil)
  (var palette nil) (var trns nil)
  (def idat @"")
  (var going true)
  (while (and going (<= (+ pos 12) end))
    (def len (media/be b pos 4))
    (def kind (string/slice b (+ pos 4) (+ pos 8)))
    (def start (+ pos 8))
    (def stop (min end (+ start len)))
    (case kind
      "IHDR" (when (>= (- stop start) 13)
               (set width (media/be b start 4)) (set height (media/be b (+ start 4) 4))
               (set depth (get b (+ start 8))) (set color (get b (+ start 9)))
               (set interlace (get b (+ start 12))))
      "PLTE" (set palette (buffer/slice b start stop))
      "tRNS" (set trns (buffer/slice b start stop))
      "IDAT" (buffer/blit idat b (length idat) start stop)
      "IEND" (set going false))
    (set pos (+ stop 4)))
  (unless (and width height (pos? width) (pos? height) (pos? (length idat)))
    (unfit "the PNG has no header or no image data"))
  (unless (index-of color [0 2 3 4 6]) (unfit (string "PNG colour type " color " is not one PNG has")))
  (unless (index-of depth (case color 0 [1 2 4 8 16] 3 [1 2 4 8] [8 16]))
    (unfit (string "PNG colour type " color " does not come at " depth " bits")))
  (when (> (* width height) (limits :max-pixels))
    (unfit (string "it is " (commas width) "x" (commas height) ", over the "
                   (commas (limits :max-pixels)) " pixels one image is opened at")))
  (when (and (= color 3) (nil? palette)) (unfit "the PNG names a palette it does not carry"))
  (def samples (case color 0 1 2 3 3 1 4 2 6 4))
  (def bpp (max 1 (div (* samples depth) 8)))
  (def passes (if (= interlace 1) adam7 [[0 0 1 1]]))
  (def channels (cond (or (= color 4) (= color 6) trns) 4 (= color 0) 1 3))
  (defn pass-size [[x0 y0 dx dy]]
    [(div (+ (max 0 (- width x0)) dx -1) dx) (div (+ (max 0 (- height y0)) dy -1) dy)])
  (var expected 0)
  (each p passes
    (def [pw ph] (pass-size p))
    (when (and (pos? pw) (pos? ph))
      (+= expected (* ph (+ 1 (div (+ (* pw samples depth) 7) 8))))))
  (when (> expected (* 4 (limits :max-pixels)))
    (unfit (string "it would open at " (commas expected) " bytes")))
  (def raw (try (zlib/inflate idat (+ expected 1048576))
             ([e] (unfit (string "its image data does not inflate: " e)))))
  (when (< (length raw) expected) (unfit "its image data stops short"))
  (def out (pixels width height channels))
  (def data (out :data))
  (var offset 0)
  (each p passes
    (def [x0 y0 dx dy] p)
    (def [pw ph] (pass-size p))
    (def stride (div (+ (* pw samples depth) 7) 8))
    (when (and (pos? pw) (pos? ph))
      (for row 0 ph
        (def start (+ offset 1 (* row (+ 1 stride))))
        (unfilter raw start stride bpp (when (pos? row) (- start stride 1)))
        (put-row raw start pw depth color palette trns data channels width x0 dx (+ y0 (* row dy))))
      (+= offset (* ph (+ 1 stride)))))
  out)

# ------------------------------------------------------------- PNG, written
# Eight bits a sample, gray, RGB or RGBA as the pixels are; each row under
# whichever filter leaves its bytes smallest as signed values (libpng's
# heuristic); zlib's stream by deflate.

(defn- png-chunk [out kind data]
  (def len (length data))
  (buffer/push-byte out (% (div len 16777216) 256) (% (div len 65536) 256) (% (div len 256) 256) (% len 256))
  (def start (length out))
  (buffer/push out kind data)
  (def crc (zlib/crc32 out start (length out)))
  (buffer/push-byte out (% (div crc 16777216) 256) (% (div crc 65536) 256) (% (div crc 256) 256) (% crc 256)))

(defmacro- signed
  "A filtered byte's size as a signed value, libpng's measure."
  [v] ~(let [x ,v] (if (< x 128) x (- 256 x))))

(defn- png-filtered
  "The pixels' rows as PNG's image data before compression: each row its
  filter's type byte, then its bytes under that filter."
  [px]
  (def data (px :data))
  (def bpp (px :channels))
  (def stride (* (px :width) bpp))
  (def height (px :height))
  (def raw (buffer/new-filled (* height (+ 1 stride)) 0))
  (def cand (seq [_ :range [0 5]] (buffer/new-filled stride 0)))
  (def [c0 c1 c2 c3 c4] cand)
  (def zero-row (buffer/new-filled stride 0))
  (for y 0 height
    (def row (* y stride))
    # The row above, or zeros for the first.
    (def [above ab] (if (pos? y) [data (- row stride)] [zero-row 0]))
    (var s0 0) (var s1 0) (var s2 0) (var s3 0) (var s4 0)
    (var i 0)
    # The first pixel has no left neighbour.
    (while (< i bpp)
      (def x (get data (+ row i)))
      (def b (get above (+ ab i)))
      (put c0 i x) (+= s0 (signed x))
      (put c1 i x) (+= s1 (signed x))
      (def v2 (band (- x b) 255)) (put c2 i v2) (+= s2 (signed v2))
      (def v3 (band (- x (brshift b 1)) 255)) (put c3 i v3) (+= s3 (signed v3))
      (put c4 i v2) (+= s4 (signed v2))
      (++ i))
    (while (< i stride)
      (def x (get data (+ row i)))
      (def a (get data (+ row (- i bpp))))
      (def b (get above (+ ab i)))
      (def c (get above (+ ab (- i bpp))))
      (put c0 i x) (+= s0 (signed x))
      (def v1 (band (- x a) 255)) (put c1 i v1) (+= s1 (signed v1))
      (def v2 (band (- x b) 255)) (put c2 i v2) (+= s2 (signed v2))
      (def v3 (band (- x (brshift (+ a b) 1)) 255)) (put c3 i v3) (+= s3 (signed v3))
      (def p (- (+ a b) c))
      (def pa (math/abs (- p a)))
      (def pb (math/abs (- p b)))
      (def pc (math/abs (- p c)))
      (def v4 (band (- x (if (and (<= pa pb) (<= pa pc)) a (if (<= pb pc) b c))) 255))
      (put c4 i v4) (+= s4 (signed v4))
      (++ i))
    (var best 0) (var least s0)
    (when (< s1 least) (set best 1) (set least s1))
    (when (< s2 least) (set best 2) (set least s2))
    (when (< s3 least) (set best 3) (set least s3))
    (when (< s4 least) (set best 4) (set least s4))
    (def out (+ (* y (+ 1 stride)) 1))
    (put raw (- out 1) best)
    (buffer/blit raw (cand best) out))
  raw)

(defn pixels-png
  "The pixels as the bytes of a PNG file."
  [px]
  (def out @"\x89PNG\r\n\x1A\n")
  (def w (px :width))
  (def h (px :height))
  (def header (buffer/new-filled 13 0))
  (for k 0 4
    (put header k (% (div w (math/pow 256 (- 3 k))) 256))
    (put header (+ 4 k) (% (div h (math/pow 256 (- 3 k))) 256)))
  (put header 8 8)
  (put header 9 (case (px :channels) 1 0 3 2 4 6))
  (png-chunk out "IHDR" header)
  (png-chunk out "IDAT" (zlib/deflate (png-filtered px)))
  (png-chunk out "IEND" "")
  out)

# ------------------------------------------------------------- alpha, orientation

(defn opaque-pixels
  "The pixels with no alpha, a fresh copy in three channels: RGBA laid over
  white, RGB copied, gray spread."
  [px]
  (def src (px :data))
  (def ch (px :channels))
  (def count (* (px :width) (px :height)))
  (def out (pixels (px :width) (px :height) 3))
  (def data (out :data))
  (case ch
    3 (buffer/blit data src 0)
    1 (for i 0 count
        (def v (get src i)) (def o (* 3 i))
        (put data o v) (put data (+ o 1) v) (put data (+ o 2) v))
    4 (for i 0 count
        (def s (* 4 i)) (def o (* 3 i))
        (def a (get src (+ s 3)))
        (def wa (* 255 (- 255 a)))
        (put data o (div (+ (* (get src s) a) wa 127) 255))
        (put data (+ o 1) (div (+ (* (get src (+ s 1)) a) wa 127) 255))
        (put data (+ o 2) (div (+ (* (get src (+ s 2)) a) wa 127) 255))))
  out)

(defn opaque?
  "Whether the pixels carry no alpha, or alpha that hides nothing."
  [px]
  (if (not= 4 (px :channels)) true
    (do (def d (px :data))
      (var i 3) (def n (length d)) (var ok true)
      (while (and ok (< i n)) (when (not= 255 (get d i)) (set ok false)) (+= i 4))
      ok)))

(defn orient-pixels
  "The pixels turned upright by EXIF ORIENTATION: 2 to 8 mirror and turn
  them, 5 to 8 swapping width and height; 1 is the pixels themselves."
  [px orientation]
  (if (or (nil? orientation) (= 1 orientation)) px
    (do
      (def w (px :width)) (def h (px :height)) (def ch (px :channels))
      (def swap (>= orientation 5))
      (def out (pixels (if swap h w) (if swap w h) ch))
      (def ow (out :width)) (def oh (out :height))
      (def from (px :data)) (def to (out :data))
      (for y 0 oh
        (for x 0 ow
          (def [sx sy]
            (case orientation
              2 [(- w 1 x) y] 3 [(- w 1 x) (- h 1 y)] 4 [x (- h 1 y)]
              5 [y x] 6 [y (- h 1 x)] 7 [(- w 1 y) (- h 1 x)] 8 [(- w 1 y) x]))
          (def s (* (+ (* sy w) sx) ch))
          (buffer/blit to from (* (+ (* y ow) x) ch) s (+ s ch))))
      out)))

# ------------------------------------------------------------- shrinking
# By area: each new pixel is the mean of the old ones it covers, a part of a
# pixel by the part it covers -- the filter that cannot alias a shrink.
# Alpha is premultiplied, so a transparent pixel's colour never bleeds.

(defn- area-weights
  "How FROM samples fold into TO (TO <= FROM): [starts counts weights], new
  sample I the sum over the COUNTS[I] old ones from STARTS[I] of each times
  its next weight. Exact: each weight is an integer overlap over FROM."
  [from to]
  (def starts (array/new to))
  (def counts (array/new to))
  (def weights @[])
  (for i 0 to
    (def lo (* i from))           # in units of 1/TO of a source sample
    (def hi (* (+ i 1) from))
    (def first (div lo to))
    (def last (- (div (+ hi to -1) to) 1))
    (array/push starts first)
    (array/push counts (+ 1 (- last first)))
    (for j first (+ last 1)
      (array/push weights (/ (- (min hi (* (+ j 1) to)) (max lo (* j to))) from))))
  [starts counts weights])

(defn- round-even
  "V rounded to the nearest integer, a half to the even one (Lisp's ROUND)."
  [v]
  (def r (math/floor (+ v 0.5)))
  (if (and (= (- r v) 0.5) (odd? r)) (- r 1) r))

(defn- byte-of [v]
  (def r (round-even v))
  (if (< r 0) 0 (if (> r 255) 255 r)))

(defn shrink-pixels
  "The pixels resampled by area to WIDTH x HEIGHT, neither larger than theirs."
  [px width height]
  (def w (px :width))
  (def h (px :height))
  (if (and (= w width) (= h height)) px
    (do
      (def [xs xn xw] (area-weights w width))
      (def [ys yn yw] (area-weights h height))
      (def ch (px :channels))
      (def alpha (= ch 4))
      (def from (px :data))
      (def out (pixels width height ch))
      (def to (out :data))
      (def rowlen (* w ch))
      (def row (array/new-filled rowlen 0))
      (def sums (array/new-filled 4 0))
      (var yk 0)
      (for oy 0 height
        (for i 0 rowlen (put row i 0))
        # Down: the old rows this new row covers, summed by their weights.
        (var sy (ys oy))
        (repeat (yn oy)
          (def wy (yw yk))
          (++ yk)
          (def base (* sy rowlen))
          (if alpha
            (do
              (var at base) (var r 0)
              (while (< r rowlen)
                (def a (* wy (get from (+ at 3))))
                (put row r (+ (get row r) (* a (get from at))))
                (put row (+ r 1) (+ (get row (+ r 1)) (* a (get from (+ at 1)))))
                (put row (+ r 2) (+ (get row (+ r 2)) (* a (get from (+ at 2)))))
                (put row (+ r 3) (+ (get row (+ r 3)) a))
                (+= at 4) (+= r 4)))
            (do
              (var i 0)
              (while (< i rowlen)
                (put row i (+ (get row i) (* wy (get from (+ base i)))))
                (++ i))))
          (++ sy))
        # Across: the summed row folded into the new one.
        (var xk 0)
        (for ox 0 width
          (put sums 0 0) (put sums 1 0) (put sums 2 0) (put sums 3 0)
          (var sx (xs ox))
          (repeat (xn ox)
            (def wx (xw xk))
            (++ xk)
            (def s (* sx ch))
            (for k 0 ch (put sums k (+ (sums k) (* wx (get row (+ s k))))))
            (++ sx))
          (def at (* (+ (* oy width) ox) ch))
          (if alpha
            (let [a (sums 3)]
              (for k 0 3 (put to (+ at k) (if (> a 0) (byte-of (/ (sums k) a)) 0)))
              (put to (+ at 3) (byte-of a)))
            (for k 0 ch (put to (+ at k) (byte-of (sums k)))))))
      out)))

(defn fit-size
  "WIDTH x HEIGHT scaled down to no more than SIDE on either, the shape kept:
  [width height]."
  [width height side]
  (def m (max width height))
  (if (<= m side) [width height]
    (do
      # round(v * side / m), exactly, a half to even.
      (defn scaled [v]
        (def n (* v side))
        (def q (div n m))
        (def r (- n (* q m)))
        (max 1 (cond (> (* 2 r) m) (+ q 1) (< (* 2 r) m) q (if (odd? q) (+ q 1) q))))
      [(scaled width) (scaled height)])))

# ------------------------------------------------------------- decoding

(defn- wrap-decoder [what f]
  (fn [b]
    (try (f b)
      ([e] (if (and (table? e) (e :image-unfit)) (error e)
             (unfit (string "the " what " does not decode here: " e)))))))

(def decoders
  "Media type -> the function that decodes such bytes to pixels here,
  raising an unfit refusal on bytes it cannot read. A type with no entry,
  or bytes its entry refuses, goes through a transcoder."
  @{"image/png" png-pixels
    "image/jpeg" (wrap-decoder "JPEG" |(pixels ;(jpeg-decode $ (limits :max-pixels))))
    "image/webp" (wrap-decoder "WebP" |(pixels ;(webp-decode $ (limits :max-pixels))))
    "image/gif" (wrap-decoder "GIF" |(pixels ;(gif-decode $ (limits :max-pixels))))})

(defn- cache-dir []
  (def base (or (os/getenv "XDG_CACHE_HOME") (util/path-join (or (os/getenv "HOME") (os/getenv "USERPROFILE") ".") ".cache")))
  (util/path-join base "nodecode" "fit"))

(defn transcoded-pixels
  "BYTES opened by the first transcoder this box has, as pixels; nil when
  none of them makes a PNG of them."
  [b]
  (def stem (util/path-join (cache-dir) (string/slice (util/sha256-hex b) 0 32)))
  (def source (string stem ".source"))
  (def target (string stem ".png"))
  (defer (do (try (os/rm source) ([_] nil)) (try (os/rm target) ([_] nil)))
    (util/mkdirp (cache-dir))
    (spit source b)
    (when (media/transcode-to-png source target)
      (png-pixels (slurp target)))))

(defn image-pixels
  "BYTES, an image of MEDIA, decoded to pixels as stored: by its entry in
  `decoders`, else through a transcoder. Raises an unfit refusal, saying
  why, when nothing opens it."
  [b media]
  (def dims (media/dimensions b))
  (when (and dims (> (* (dims 0) (dims 1)) (limits :max-pixels)))
    (unfit (string "it is " (commas (dims 0)) "x" (commas (dims 1)) ", over the "
                   (commas (limits :max-pixels)) " pixels one image is opened at")))
  (def decoder (decoders media))
  (def [own why] (if decoder
                   (try [(decoder b) nil] ([e] [nil (unfit-reason e)]))
                   [nil (string "this reads no " media)]))
  (or own
      (try (transcoded-pixels b) ([_] nil))
      (unfit (string why "; no ImageMagick, ffmpeg or sips here opens it either"))))

# ------------------------------------------------------------- fitting

(registry/defl fit-image
  "BYTES, an image's bytes, as a provider takes them: BYTES themselves when
  the image is no wider or taller than :max-side and no larger than
  :max-bytes; else decoded, turned upright by its EXIF orientation, shrunk
  to :max-side and re-encoded as the smaller of PNG and JPEG, then as JPEG at
  lower qualities, then a quarter smaller a side, until it fits. An image no
  codec here opens goes as itself when it is within what a provider takes
  whole. => [bytes media-type width height]; raises an unfit refusal when
  nothing fits."
  [b &named max-side max-bytes]
  (default max-side (limits :max-side))
  (default max-bytes (limits :send-max-bytes))
  (def media (or (media/media-type b) (unfit "its bytes open no PNG, JPEG, GIF or WebP")))
  (def [width height] (or (media/dimensions b) [nil nil]))
  (if (and width height (<= (max width height) max-side) (<= (length b) max-bytes))
    [b media width height]
    (do
      (def [ok px] (try [true (image-pixels b media)] ([e] [false e])))
      (cond
        (and (not ok) width height (<= (max width height) (limits :whole-max-side))
             (<= (length b) (limits :whole-max-bytes)))
        [b media width height]
        (not ok) (error px)
        (do
          (def [w h] (fit-size (px :width) (px :height) max-side))
          (var base (orient-pixels (shrink-pixels px w h)
                                   (if (= media "image/jpeg") (jpeg-orientation b) 1)))
          (when (and (= 4 (base :channels)) (opaque? base)) (set base (opaque-pixels base)))
          (var p base)
          (var result nil)
          (def qualities (limits :jpeg-qualities))
          (while (nil? result)
            (def png (pixels-png p))
            (def jpg (jpeg-encode p (first qualities)))
            (def [best kind] (if (< (length jpg) (length png)) [jpg "image/jpeg"] [png "image/png"]))
            (if (<= (length best) max-bytes)
              (set result [best kind (p :width) (p :height)])
              (each q (slice qualities 1)
                (unless result
                  (def lower (jpeg-encode p q))
                  (when (<= (length lower) max-bytes)
                    (set result [lower "image/jpeg" (p :width) (p :height)])))))
            (when (nil? result)
              (when (and (= 1 (p :width)) (= 1 (p :height)))
                (unfit (string "not even one pixel of it comes under " (commas max-bytes) " bytes")))
              (set p (shrink-pixels base (max 1 (div (* 3 (p :width)) 4)) (max 1 (div (* 3 (p :height)) 4))))))
          result)))))
