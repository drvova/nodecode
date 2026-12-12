# channel-kit/typeface.janet -- the table picture's typeface: DejaVu Sans
# Mono and its bold, as TrueType outlines read and drawn here.
#
# SPDX-License-Identifier: MIT
#
# Upstream's tools/table-png.py hands each cell to Pillow, which draws it
# with FreeType from DejaVu Sans Mono (Bold for the header). This port
# carries the same two faces beside this file (fonts/, subset to Latin,
# Greek, Cyrillic, punctuation, currency, arrows, mathematical operators,
# technical symbols, box drawing, blocks, geometric shapes, dingbats; their
# license in fonts/LICENSE) and reads their quadratic outlines itself: the
# glyph table, its composites, the character map, the horizontal metrics.
# Each glyph is filled with exact-area anti-aliasing (the accumulation
# rasterizer of font-rs, Apache-2.0, Copyright 2015 Google Inc.; its
# draw_line ported in accumulate-line), unhinted, as Pillow's basic layout
# measures it: advances in 1/64 pixel, the ascender rounded up. The faces
# ride the binary inside the cell's deflated pack, are written into the
# cell's folder when it installs, and are read from there the first time a
# table is drawn -- never at load, so no launch holds them.

(def typeface-dir
  "The folder the faces sit in: fonts/ beside this cell's files."
  (util/path-join (get (dyn :nc/cell) :dir ".") "fonts"))

(def typeface-files
  "Face -> its file in typeface-dir: the regular face and the bold."
  {:regular "DejaVuSansMono.ttf" :bold "DejaVuSansMono-Bold.ttf"})

(def- faces "Face -> the face read, once." @{})

(defn- u8 [s at] (s at))
(defn- u16 [s at] (bor (blshift (s at) 8) (s (+ at 1))))
(defn- i16 [s at] (let [v (u16 s at)] (if (>= v 0x8000) (- v 0x10000) v)))
(defn- u32 [s at] (+ (* (u16 s at) 65536) (u16 s (+ at 2))))

(defn- read-cmap
  "The face's character map, code point -> glyph index, from its Unicode
  subtable (format 4, or format 12 when present)."
  [s at]
  (def n (u16 s (+ at 2)))
  (def subtables (seq [i :range [0 n]]
                   (def e (+ at 4 (* 8 i)))
                   [(u16 s e) (u16 s (+ e 2)) (+ at (u32 s (+ e 4)))]))
  (def by-format (tabseq [[_ _ off] :in subtables] (u16 s off) off))
  (def out @{})
  (cond
    (by-format 12)
    (let [off (by-format 12) groups (u32 s (+ off 12))]
      (for g 0 groups
        (def e (+ off 16 (* 12 g)))
        (def first-cp (u32 s e))
        (def last-cp (u32 s (+ e 4)))
        (def glyph (u32 s (+ e 8)))
        (for cp first-cp (+ last-cp 1) (put out cp (+ glyph (- cp first-cp))))))
    (by-format 4)
    (let [off (by-format 4)
          segs (/ (u16 s (+ off 6)) 2)
          ends (+ off 14)
          starts (+ ends (* 2 segs) 2)
          deltas (+ starts (* 2 segs))
          ranges (+ deltas (* 2 segs))]
      (for i 0 segs
        (def end (u16 s (+ ends (* 2 i))))
        (def start (u16 s (+ starts (* 2 i))))
        (def delta (u16 s (+ deltas (* 2 i))))
        (def range-at (+ ranges (* 2 i)))
        (def range (u16 s range-at))
        (when (< start 0xFFFF)
          (for cp start (+ end 1)
            (def glyph
              (if (zero? range)
                (band (+ cp delta) 0xFFFF)
                (let [g (u16 s (+ range-at range (* 2 (- cp start))))]
                  (if (zero? g) 0 (band (+ g delta) 0xFFFF)))))
            (unless (zero? glyph) (put out cp glyph)))))))
  out)

(defn read-face
  "The TrueType font in BYTES, read: {:upem :ascent :advances :cmap
  :bytes :glyf :loca}."
  [bytes]
  (def s bytes)
  (def tables @{})
  (for i 0 (u16 s 4)
    (def e (+ 12 (* 16 i)))
    (put tables (string/slice s e (+ e 4)) (u32 s (+ e 8))))
  (each tag ["head" "hhea" "hmtx" "loca" "glyf" "cmap" "maxp"]
    (unless (tables tag) (error (string "the font has no " tag " table"))))
  (def head (tables "head"))
  (def long-loca (= 1 (i16 s (+ head 50))))
  (def glyph-count (u16 s (+ (tables "maxp") 4)))
  (def hhea (tables "hhea"))
  (def metrics (u16 s (+ hhea 34)))
  (def hmtx (tables "hmtx"))
  (def advances (seq [g :range [0 glyph-count]]
                  (u16 s (+ hmtx (* 4 (min g (- metrics 1)))))))
  (def loca-at (tables "loca"))
  (def loca (seq [g :range [0 (+ glyph-count 1)]]
              (if long-loca (u32 s (+ loca-at (* 4 g))) (* 2 (u16 s (+ loca-at (* 2 g)))))))
  @{:upem (u16 s (+ head 18)) :ascent (i16 s (+ hhea 4)) :descent (i16 s (+ hhea 6))
    :advances advances :cmap (read-cmap s (tables "cmap"))
    :bytes s :glyf (tables "glyf") :loca loca :outlines @{} :bitmaps @{}})

(defn face
  "FACE (:regular or :bold) read from its file the first time it is asked
  for; nil when the file is missing or unreadable."
  [which]
  (or (faces which)
      (when-let [file (typeface-files which)
                 bytes (try (slurp (util/path-join typeface-dir file)) ([_] nil))]
        (when-let [f (try (read-face (string bytes))
                       ([e] (eprint "channel: the table typeface " file " could not be read: " e) nil))]
          (put faces which f)
          f))))

(defn- simple-outline
  "The contours of the simple glyph at AT: [[[x y on?] ...] ...]."
  [s at contours]
  (def ends (seq [i :range [0 contours]] (u16 s (+ at 10 (* 2 i)))))
  (def points (if (empty? ends) 0 (+ 1 (last ends))))
  (def code-len (u16 s (+ at 10 (* 2 contours))))
  (var p (+ at 12 (* 2 contours) code-len))
  (def flags @[])
  (while (< (length flags) points)
    (def f (u8 s p))
    (++ p)
    (array/push flags f)
    (when (pos? (band f 8))
      (def times (u8 s p))
      (++ p)
      (repeat times (array/push flags f))))
  (defn coords [short-bit same-bit]
    (var v 0)
    (seq [f :in flags]
      (cond
        (pos? (band f short-bit)) (let [d (u8 s p)] (++ p) (+= v (if (pos? (band f same-bit)) d (- d))))
        (zero? (band f same-bit)) (do (+= v (i16 s p)) (+= p 2)))
      v))
  (def xs (coords 2 16))
  (def ys (coords 4 32))
  (var from 0)
  (seq [end :in ends]
    (def contour (seq [i :range [from (+ end 1)]] [(xs i) (ys i) (pos? (band (flags i) 1))]))
    (set from (+ end 1))
    contour))

(defn outline
  "Glyph G of face F as contours in font units, composites resolved."
  [f g]
  (or (get-in f [:outlines g])
      (let [s (f :bytes)
            loca (f :loca)
            at (+ (f :glyf) (loca g))
            out
            (if (or (>= g (- (length loca) 1)) (= (loca g) (loca (+ g 1))))
              @[]
              (let [contours (i16 s at)]
                (if (>= contours 0)
                  (simple-outline s at contours)
                  (let [all @[]]
                    (var p (+ at 10))
                    (var more true)
                    (while more
                      (def flags (u16 s p))
                      (def child (u16 s (+ p 2)))
                      (+= p 4)
                      (def words (pos? (band flags 1)))
                      (def dx (if words (i16 s p) (let [v (u8 s p)] (if (>= v 128) (- v 256) v))))
                      (def dy (if words (i16 s (+ p 2)) (let [v (u8 s (+ p 1))] (if (>= v 128) (- v 256) v))))
                      (+= p (if words 4 2))
                      (defn f2dot14 [at] (/ (i16 s at) 16384))
                      (var [a b c d] [1 0 0 1])
                      (cond
                        (pos? (band flags 8)) (do (set a (f2dot14 p)) (set d a) (+= p 2))
                        (pos? (band flags 0x40)) (do (set a (f2dot14 p)) (set d (f2dot14 (+ p 2))) (+= p 4))
                        (pos? (band flags 0x80)) (do (set a (f2dot14 p)) (set b (f2dot14 (+ p 2)))
                                                   (set c (f2dot14 (+ p 4))) (set d (f2dot14 (+ p 6))) (+= p 8)))
                      (def [ox oy] (if (pos? (band flags 2)) [dx dy] [0 0]))
                      (each contour (outline f child)
                        (array/push all (seq [[x y on] :in contour]
                                          [(+ (* a x) (* c y) ox) (+ (* b x) (* d y) oy) on])))
                      (set more (pos? (band flags 0x20))))
                    all))))]
        (put-in f [:outlines g] out)
        out)))

(defn- contour-segments
  "CONTOUR's quadratic outline as line segments in pixel space, through
  PLACE (font point -> pixel point)."
  [contour place out]
  (def n (length contour))
  (when (>= n 2)
    # Start at an on-curve point, or the midpoint of two off-curve ones.
    (def start-i (or (find-index |($ 2) contour) 0))
    (def start
      (if ((contour start-i) 2)
        (contour start-i)
        (let [[x0 y0] (contour 0) [x1 y1] (contour (- n 1))] [(/ (+ x0 x1) 2) (/ (+ y0 y1) 2) true])))
    (var pen (place start))
    (var ctrl nil)
    (defn line-to [pt] (array/push out [pen pt]) (set pen pt))
    (defn curve-to [c pt]
      (def [x0 y0] pen)
      (def [cx cy] c)
      (def [x1 y1] pt)
      (def steps (max 1 (min 16 (math/ceil (/ (+ (math/abs (- (+ x0 x1) (* 2 cx))) (math/abs (- (+ y0 y1) (* 2 cy)))) 0.5)))))
      (for i 1 (+ steps 1)
        (def t (/ i steps))
        (def u (- 1 t))
        (line-to [(+ (* u u x0) (* 2 u t cx) (* t t x1)) (+ (* u u y0) (* 2 u t cy) (* t t y1))])))
    (for k 1 (+ n 1)
      (def [x y on] (contour (% (+ start-i k) n)))
      (def pt (place [x y]))
      (cond
        on (do (if ctrl (curve-to ctrl pt) (line-to pt)) (set ctrl nil))
        ctrl (let [[cx cy] ctrl mid [(/ (+ cx (pt 0)) 2) (/ (+ cy (pt 1)) 2)]]
               (curve-to ctrl mid) (set ctrl pt))
        (set ctrl pt)))
    (if ctrl (curve-to ctrl (place start)) (line-to (place start)))))

(defn- accumulate-line
  "One line segment of an outline into ACC (W wide, H tall), the area it
  covers in each cell, signed by its direction -- font-rs's draw_line."
  [acc w h [p0 p1]]
  (def [x0 y0] p0)
  (def [x1 y1] p1)
  (unless (< (math/abs (- y0 y1)) 1e-9)
    (def [dir [ax ay] [bx by]] (if (< y0 y1) [1 p0 p1] [-1 p1 p0]))
    (def dxdy (/ (- bx ax) (- by ay)))
    (var x ax)
    (when (< ay 0) (-= x (* ay dxdy)))
    (for y (max 0 (math/floor ay)) (min h (math/ceil by))
      (def line (* y w))
      (def dy (- (min (+ y 1) by) (max y ay)))
      (def xnext (+ x (* dxdy dy)))
      (def d (* dy dir))
      (def [xa xb] (if (< x xnext) [x xnext] [xnext x]))
      (def xa-floor (math/floor xa))
      (def xai (max 0 xa-floor))
      (def xbi (math/ceil xb))
      (if (<= xbi (+ xa-floor 1))
        (let [xmf (- (* 0.5 (+ x xnext)) xa-floor)]
          (put acc (+ line xai) (+ (acc (+ line xai)) (- d (* d xmf))))
          (put acc (+ line xai 1) (+ (acc (+ line xai 1)) (* d xmf))))
        (let [s (/ 1 (- xb xa))
              xaf (- xa xa-floor)
              a0 (* 0.5 s (- 1 xaf) (- 1 xaf))
              xbf (+ (- xb xbi) 1)
              am (* 0.5 s xbf xbf)]
          (put acc (+ line xai) (+ (acc (+ line xai)) (* d a0)))
          (if (= xbi (+ xa-floor 2))
            (put acc (+ line xai 1) (+ (acc (+ line xai 1)) (* d (- 1 a0 am))))
            (let [a1 (* s (- 1.5 xaf))]
              (put acc (+ line xai 1) (+ (acc (+ line xai 1)) (* d (- a1 a0))))
              (for xi (+ xa-floor 2) (- xbi 1)
                (put acc (+ line xi) (+ (acc (+ line xi)) (* d s))))
              (def a2 (+ a1 (* (- xbi xa-floor 3) s)))
              (put acc (+ line xbi -1) (+ (acc (+ line xbi -1)) (* d (- 1 a2 am))))))
          (put acc (+ line xbi) (+ (acc (+ line xbi)) (* d am)))))
      (set x xnext))))

(defn glyph-bitmap
  "Code point CP in face F at SIZE pixels to the em, its pen FRAC (0..1)
  past a pixel edge: {:left :top :w :h :alpha} -- LEFT and TOP its offset
  from the pen on the baseline, ALPHA a coverage byte per pixel. Kept."
  [f cp size frac]
  (def key [cp size frac])
  (or (get-in f [:bitmaps key])
      (let [g (get (f :cmap) cp 0)
            scale (/ size (f :upem))
            contours (outline f g)
            pts (seq [c :in contours [x y] :in c] [(+ frac (* x scale)) (- (* y scale))])
            bitmap
            (if (empty? pts)
              {:left 0 :top 0 :w 0 :h 0 :alpha @""}
              (let [left (math/floor (min ;(map first pts)))
                    top (math/floor (min ;(map last pts)))
                    w (+ 2 (- (math/ceil (max ;(map first pts))) left))
                    h (+ 1 (- (math/ceil (max ;(map last pts))) top))
                    acc (array/new-filled (+ (* w h) 4) 0)
                    segs @[]]
                (defn place [[x y]] [(- (+ frac (* x scale)) left) (- (- (* y scale)) top)])
                (each c contours (contour-segments c place segs))
                (each seg segs (accumulate-line acc w h seg))
                (def alpha (buffer/new-filled (* w h) 0))
                (var run 0)
                (for i 0 (* w h)
                  (+= run (acc i))
                  (put alpha i (math/round (* 255 (min 1 (math/abs run))))))
                {:left left :top top :w w :h h :alpha alpha}))]
        (put-in f [:bitmaps key] bitmap)
        bitmap)))

(defn utf8-code-points
  "TEXT's code points, a malformed byte read as U+FFFD."
  [text]
  (def out @[])
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def b (text i))
    (def [len init] (cond (< b 0x80) [1 b] (< b 0xC0) [1 nil] (< b 0xE0) [2 (band b 0x1F)]
                          (< b 0xF0) [3 (band b 0x0F)] (< b 0xF8) [4 (band b 0x07)] [1 nil]))
    (if (or (nil? init) (> (+ i len) n)
            (some |(not= 0x80 (band (text $) 0xC0)) (range (+ i 1) (+ i len))))
      (do (array/push out 0xFFFD) (++ i))
      (do
        (var cp init)
        (for k (+ i 1) (+ i len) (set cp (bor (blshift cp 6) (band (text k) 0x3F))))
        (array/push out cp)
        (+= i len))))
  out)

(defn text-length
  "TEXT's advance in face F at SIZE, as Pillow's getlength gives it: each
  glyph's advance in 1/64 pixel, summed."
  [f text size]
  (def scale (/ size (f :upem)))
  (/ (sum (seq [cp :in (utf8-code-points text)]
            (math/round (* 64 scale ((f :advances) (get (f :cmap) cp 0))))))
     64))

(defn ascender
  "Face F's ascender at SIZE in whole pixels, rounded up as FreeType gives it."
  [f size]
  (math/ceil (/ (* size (f :ascent)) (f :upem))))

(defn draw-text
  "TEXT in face F at SIZE onto PAINT (fn [x y colour alpha]), its top-left
  anchor at X, Y as Pillow's \"la\" anchor puts it: the ascender line."
  [f text x y size colour paint]
  (def scale (/ size (f :upem)))
  (def baseline (+ y (ascender f size)))
  (var pen64 (* 64 x))
  (each cp (utf8-code-points text)
    (def pen (/ pen64 64))
    (def whole (math/floor pen))
    (def frac (/ (math/round (* 4 (- pen whole))) 4))
    (def b (glyph-bitmap f cp size frac))
    (def alpha (b :alpha))
    (for gy 0 (b :h)
      (for gx 0 (b :w)
        (def a (alpha (+ gx (* gy (b :w)))))
        (when (pos? a)
          (paint (+ whole (b :left) gx) (+ baseline (b :top) gy) colour a))))
    (+= pen64 (math/round (* 64 scale ((f :advances) (get (f :cmap) cp 0)))))))
