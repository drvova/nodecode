# jpeg.janet -- JPEG read and written here, as libjpeg does it.
#
# SPDX-License-Identifier: MIT AND IJG
#
# Upstream's NOTICE credits a JPEG decoder that follows the Independent JPEG
# Group's libjpeg, as libjpeg-turbo runs it, step for step; this is that
# decoder in Janet.  It reads baseline, extended and progressive Huffman
# JPEGs at 8 bits a sample -- the marker segments, the Huffman entropy
# decoder with restart intervals (jdhuff.c, jdphuff.c), the accurate integer
# inverse DCT (jidctint.c, jpeg_idct_islow), "fancy" triangle upsampling of
# subsampled chroma (jdsample.c) and the fixed-point YCbCr to RGB tables
# (jdcolor.c) -- so a picture decodes to the samples libjpeg-turbo (and so
# PIL) gives at its defaults.  Gray stays one channel; CMYK and YCCK (Adobe)
# become RGB.  Arithmetic-coded, lossless, hierarchical and 12-bit JPEGs
# are refused, and fit.janet takes them through a transcoder.
#
# The writer is baseline JPEG, as upstream writes through cl-jpeg: colour
# unsubsampled (4:4:4), the Annex K tables scaled by libjpeg's quality
# formula, libjpeg's forward DCT (jfdctint.c) and quantizer rounding, its
# RGB to YCbCr tables (jccolor.c) and the standard Huffman tables.
#
# `orientation` reads an EXIF orientation, in either byte order.
#
# This software is based in part on the work of the Independent JPEG Group.
# The IJG's terms are at the end of this file.

(import ./media)

(def- natural
  [0 1 8 16 9 2 3 10 17 24 32 25 18 11 4 5 12 19 26 33 40 48 41 34 27 20 13 6 7 14 21 28
   35 42 49 56 57 50 43 36 29 22 15 23 30 37 44 51 58 59 52 45 38 31 39 46 53 60 61 54 47 55 62 63])

# jidctint.c / jfdctint.c constants: FIX(x) at CONST_BITS 13.
(def- CB 13)
(def- P1 2)
(def- F0298 2446) (def- F0390 3196) (def- F0541 4433) (def- F0765 6270)
(def- F0899 7373) (def- F1175 9633) (def- F1501 12299) (def- F1847 15137)
(def- F1961 16069) (def- F2053 16819) (def- F2562 20995) (def- F3072 25172)

# ------------------------------------------------------------ EXIF orientation

(defn orientation
  "The EXIF orientation of the JPEG BYTES, 1 to 8; 1 when it names none."
  [b]
  (var pos 2)
  (def end (length b))
  (var result nil)
  (while (and (nil? result) (< (+ pos 4) end))
    (if (not= 0xFF (get b pos))
      (set result 1)
      (let [marker (get b (+ pos 1)) len (media/be b (+ pos 2) 2)]
        (cond
          (or (= marker 0xDA) (= marker 0xD9)) (set result 1)
          (and (= marker 0xE1) (< (+ pos 10) end) (= "Exif\0\0" (string/slice b (+ pos 4) (+ pos 10))))
          (let [tiff (+ pos 10)
                little (and (< (+ tiff 1) end) (= 0x49 (get b tiff)))
                u (fn [at count] (if (> (+ at count) end) 0
                                   (if little (media/le b at count) (media/be b at count))))
                ifd (+ tiff (u (+ tiff 4) 4))
                entries (u ifd 2)]
            (set result 1)
            (for e 0 entries
              (def at (+ ifd 2 (* 12 e)))
              (when (and (= result 1) (= 0x0112 (u at 2)))
                (def v (u (+ at 8) 2))
                (set result (if (<= 1 v 8) v 1))
                (break))))
          (+= pos (+ 2 len))))))
  (or result 1))

# ------------------------------------------------------------ the inverse DCT

(defmacro- out!
  "Pass 2's output K of row O: V descaled by 18 bits, level-shifted, clamped."
  [k v]
  ~(let [x (+ 128 (div (+ ,v 131072) 262144))]
     (put out (+ o ,k) (if (< x 0) 0 (if (> x 255) 255 x)))))

(defmacro- extend
  "HUFF_EXTEND: the S-bit magnitude V as the signed value it codes."
  [v s]
  ~(let [vv ,v ss ,s] (if (< vv (blshift 1 (- ss 1))) (+ vv (- 1 (blshift 1 ss))) vv)))

(defmacro- cget
  "Coefficient I of BUF, a signed 16-bit little-endian value."
  [buf i]
  ~(let [j (* 2 ,i) v (+ (get ,buf j) (* 256 (get ,buf (+ j 1))))] (if (>= v 32768) (- v 65536) v)))

(defmacro- cput
  "Set coefficient I of BUF to V."
  [buf i v]
  ~(let [j (* 2 ,i) x ,v] (put ,buf j (band x 255)) (put ,buf (+ j 1) (band (brshift x 8) 255))))

(defn- idct-block
  "jpeg_idct_islow: BLK, 64 quantized coefficients in natural order, through
  quantization table Q, written as 8x8 samples into OUT at AT, STRIDE a row.
  WS is a 64-entry work array."
  [blk q out at stride ws]
  # Pass 1: columns from the input into the work array, scaled up by 2^P1.
  (for c 0 8
    (if (and (zero? (blk (+ c 8))) (zero? (blk (+ c 16))) (zero? (blk (+ c 24)))
             (zero? (blk (+ c 32))) (zero? (blk (+ c 40))) (zero? (blk (+ c 48)))
             (zero? (blk (+ c 56))))
      (let [dc (* 4 (blk c) (q c))]
        (put ws c dc) (put ws (+ c 8) dc) (put ws (+ c 16) dc) (put ws (+ c 24) dc)
        (put ws (+ c 32) dc) (put ws (+ c 40) dc) (put ws (+ c 48) dc) (put ws (+ c 56) dc))
      (let [z2 (* (blk (+ c 16)) (q (+ c 16)))
            z3 (* (blk (+ c 48)) (q (+ c 48)))
            z1 (* (+ z2 z3) F0541)
            tmp2 (- z1 (* z3 F1847))
            tmp3 (+ z1 (* z2 F0765))
            y0 (* (blk c) (q c))
            y4 (* (blk (+ c 32)) (q (+ c 32)))
            tmp0 (* (+ y0 y4) 8192)
            tmp1 (* (- y0 y4) 8192)
            tmp10 (+ tmp0 tmp3) tmp13 (- tmp0 tmp3)
            tmp11 (+ tmp1 tmp2) tmp12 (- tmp1 tmp2)
            o0 (* (blk (+ c 56)) (q (+ c 56)))
            o1 (* (blk (+ c 40)) (q (+ c 40)))
            o2 (* (blk (+ c 24)) (q (+ c 24)))
            o3 (* (blk (+ c 8)) (q (+ c 8)))
            z5 (* (+ o0 o1 o2 o3) F1175)
            w1 (* (+ o0 o3) (- F0899))
            w2 (* (+ o1 o2) (- F2562))
            w3 (+ (* (+ o0 o2) (- F1961)) z5)
            w4 (+ (* (+ o1 o3) (- F0390)) z5)
            a0 (+ (* o0 F0298) w1 w3)
            a1 (+ (* o1 F2053) w2 w4)
            a2 (+ (* o2 F3072) w2 w3)
            a3 (+ (* o3 F1501) w1 w4)]
        # DESCALE by CONST_BITS - PASS1_BITS = 11.
        (put ws c (div (+ tmp10 a3 1024) 2048))
        (put ws (+ c 56) (div (+ (- tmp10 a3) 1024) 2048))
        (put ws (+ c 8) (div (+ tmp11 a2 1024) 2048))
        (put ws (+ c 48) (div (+ (- tmp11 a2) 1024) 2048))
        (put ws (+ c 16) (div (+ tmp12 a1 1024) 2048))
        (put ws (+ c 40) (div (+ (- tmp12 a1) 1024) 2048))
        (put ws (+ c 24) (div (+ tmp13 a0 1024) 2048))
        (put ws (+ c 32) (div (+ (- tmp13 a0) 1024) 2048)))))
  # Pass 2: rows from the work array, descaled by CONST_BITS + PASS1_BITS + 3
  # and level-shifted into 0..255.
  (var o at)
  (for r 0 8
    (def w (* 8 r))
    (def z2 (ws (+ w 2)))
    (def z3 (ws (+ w 6)))
    (def z1 (* (+ z2 z3) F0541))
    (def tmp2 (- z1 (* z3 F1847)))
    (def tmp3 (+ z1 (* z2 F0765)))
    (def tmp0 (* (+ (ws w) (ws (+ w 4))) 8192))
    (def tmp1 (* (- (ws w) (ws (+ w 4))) 8192))
    (def tmp10 (+ tmp0 tmp3)) (def tmp13 (- tmp0 tmp3))
    (def tmp11 (+ tmp1 tmp2)) (def tmp12 (- tmp1 tmp2))
    (def o0 (ws (+ w 7))) (def o1 (ws (+ w 5))) (def o2 (ws (+ w 3))) (def o3 (ws (+ w 1)))
    (def z5 (* (+ o0 o1 o2 o3) F1175))
    (def w1 (* (+ o0 o3) (- F0899)))
    (def w2 (* (+ o1 o2) (- F2562)))
    (def w3 (+ (* (+ o0 o2) (- F1961)) z5))
    (def w4 (+ (* (+ o1 o3) (- F0390)) z5))
    (def a0 (+ (* o0 F0298) w1 w3))
    (def a1 (+ (* o1 F2053) w2 w4))
    (def a2 (+ (* o2 F3072) w2 w3))
    (def a3 (+ (* o3 F1501) w1 w4))
    (out! 0 (+ tmp10 a3)) (out! 7 (- tmp10 a3))
    (out! 1 (+ tmp11 a2)) (out! 6 (- tmp11 a2))
    (out! 2 (+ tmp12 a1)) (out! 5 (- tmp12 a1))
    (out! 3 (+ tmp13 a0)) (out! 4 (- tmp13 a0))
    (+= o stride)))

# ------------------------------------------------------------ upsampling

(defn- upsample
  "Component plane SRC (STRIDE a row, DW x DH real samples) brought to the
  W x H image by HX across and VY down, as libjpeg-turbo's jdsample.c does
  with fancy upsampling on. => a W x H buffer."
  [src stride dw dh hx vy w h]
  (def out (buffer/new-filled (* w h) 0))
  (defn row-of [r] (* stride (if (< r 0) 0 (if (>= r dh) (- dh 1) r))))
  (cond
    (and (= hx 1) (= vy 1))
    (for y 0 h (buffer/blit out src (* y w) (* y stride) (+ (* y stride) w)))

    (and (= hx 2) (= vy 1) (> dw 2))
    # h2v1_fancy_upsample
    (do
      (def tmp (buffer/new-filled (* 2 dw) 0))
      (for y 0 h
        (def s (* y stride))
        (var v (get src s))
        (put tmp 0 v)
        (put tmp 1 (brshift (+ (* 3 v) (get src (+ s 1)) 2) 2))
        (var o 2)
        (for i 1 (- dw 1)
          (def c (* 3 (get src (+ s i))))
          (put tmp o (brshift (+ c (get src (+ s i -1)) 1) 2))
          (put tmp (+ o 1) (brshift (+ c (get src (+ s i 1)) 2) 2))
          (+= o 2))
        (set v (get src (+ s dw -1)))
        (put tmp o (brshift (+ (* 3 v) (get src (+ s dw -2)) 1) 2))
        (put tmp (+ o 1) v)
        (buffer/blit out tmp (* y w) 0 w)))

    (and (= hx 1) (= vy 2))
    # h1v2_fancy_upsample
    (for y 0 h
      (def r (brshift y 1))
      (def near (* stride (min r (- dh 1))))
      (def far (if (even? y) (row-of (- r 1)) (row-of (+ r 1))))
      (def bias (if (even? y) 1 2))
      (def o (* y w))
      (for x 0 w
        (put out (+ o x) (brshift (+ (* 3 (get src (+ near x))) (get src (+ far x)) bias) 2))))

    (and (= hx 2) (= vy 2) (> dw 2))
    # h2v2_fancy_upsample
    (do
      (def tmp (buffer/new-filled (* 2 dw) 0))
      (for y 0 h
        (def r (brshift y 1))
        (def near (* stride (min r (- dh 1))))
        (def far (if (even? y) (row-of (- r 1)) (row-of (+ r 1))))
        (var this (+ (* 3 (get src near)) (get src far)))
        (var next (+ (* 3 (get src (+ near 1))) (get src (+ far 1))))
        (put tmp 0 (brshift (+ (* 4 this) 8) 4))
        (put tmp 1 (brshift (+ (* 3 this) next 7) 4))
        (var last this)
        (set this next)
        (var o 2)
        (for i 2 dw
          (set next (+ (* 3 (get src (+ near i))) (get src (+ far i))))
          (put tmp o (brshift (+ (* 3 this) last 8) 4))
          (put tmp (+ o 1) (brshift (+ (* 3 this) next 7) 4))
          (+= o 2)
          (set last this)
          (set this next))
        (put tmp o (brshift (+ (* 3 this) last 8) 4))
        (put tmp (+ o 1) (brshift (+ (* 4 this) 7) 4))
        (buffer/blit out tmp (* y w) 0 w)))

    # int_upsample: each sample replicated HX x VY.
    (for y 0 h
      (def s (* stride (min (div y vy) (- dh 1))))
      (def o (* y w))
      (for x 0 w (put out (+ o x) (get src (+ s (div x hx)))))))
  out)

# ------------------------------------------------------------ colour

# jdcolor.c's tables, SCALEBITS 16.
(defn- fix16 [x] (math/floor (+ (* x 65536) 0.5)))
(def- cr-r (seq [i :range [0 256]] (brshift (+ (* (fix16 1.40200) (- i 128)) 32768) 16)))
(def- cb-b (seq [i :range [0 256]] (brshift (+ (* (fix16 1.77200) (- i 128)) 32768) 16)))
(def- cr-g (seq [i :range [0 256]] (* (- (fix16 0.71414)) (- i 128))))
(def- cb-g (seq [i :range [0 256]] (+ (* (- (fix16 0.34414)) (- i 128)) 32768)))

(defmacro- clamp8 [x] ~(let [v ,x] (if (< v 0) 0 (if (> v 255) 255 v))))

# ------------------------------------------------------------ the decoder

(defn- huff-table
  "A decoding table from a DHT's BITS (16 counts) and VALS: [lookup maxcode
  valoff vals], LOOKUP by the next 9 bits holding length*256 + symbol."
  [bits vals]
  (def lookup (array/new-filled 512 0))
  (def maxcode (array/new-filled 18 -1))
  (def valoff (array/new-filled 18 0))
  (var code 0)
  (var p 0)
  (for l 1 17
    (def n (bits (- l 1)))
    (when (pos? n)
      (put valoff l (- p code))
      (for _ 0 n
        (when (<= l 9)
          (def shift (- 9 l))
          (def base (blshift code shift))
          (for s 0 (blshift 1 shift) (put lookup (+ base s) (+ (* l 256) (vals p)))))
        (++ code) (++ p))
      (put maxcode l (- code 1)))
    (set code (* code 2)))
  [lookup maxcode valoff vals])

(defn decode
  "The JPEG BYTES decoded: [width height channels data], DATA a buffer of
  CHANNELS (1 gray, 3 RGB) 8-bit samples a pixel, row-major. MAX-PIXELS,
  when given, refuses a larger frame from its header. Raises a string
  saying why on bytes it does not read."
  [b &opt max-pixels]
  (def n (length b))
  (unless (and (>= n 4) (= 0xFF (get b 0)) (= 0xD8 (get b 1))) (error "its bytes open no JPEG"))
  (def qt (array/new-filled 4 nil))
  (def dc-tables (array/new-filled 4 nil))
  (def ac-tables (array/new-filled 4 nil))
  (var restart 0)
  (var adobe nil)
  (var jfif false)
  (var frame nil)            # {:w :h :progressive :comps}
  (var hmax 1) (var vmax 1) (var mcux 0) (var mcuy 0)
  (var pos 2)
  (var done false)
  (def blk (array/new-filled 64 0))
  (def ws (array/new-filled 64 0))
  # The entropy-coded data: a bit buffer, most significant first.
  (var bb 0) (var bc 0) (var marker-hit false)
  (defn fill []
    (while (< bc 16)
      (var byte 0)
      (unless marker-hit
        (if (>= pos n) (set marker-hit true)
          (let [x (get b pos)]
            (if (= x 0xFF)
              (let [y (get b (+ pos 1))]
                (if (= y 0) (do (set byte 0xFF) (+= pos 2))
                  (set marker-hit true)))
              (do (set byte x) (++ pos))))))
      (set bb (bor (blshift (band bb 0x7FFF) 8) byte))
      (+= bc 8)))
  (defn bits [k]
    (when (< bc k) (fill))
    (-= bc k)
    (band (brshift bb bc) (- (blshift 1 k) 1)))
  (defn huff [t]
    (when (< bc 16) (fill))
    (def e (get (t 0) (band (brshift bb (- bc 9)) 511)))
    (if (pos? e)
      (do (-= bc (brshift e 8)) (band e 255))
      (do
        (def code16 (band (brshift bb (- bc 16)) 0xFFFF))
        (def maxcode (t 1))
        (var l 10)
        (var sym nil)
        (while (and (nil? sym) (<= l 16))
          (def code (brshift code16 (- 16 l)))
          (when (<= code (maxcode l))
            (set sym (get (t 3) (+ code ((t 2) l))))
            (-= bc l))
          (++ l))
        # A code no table holds: libjpeg warns and takes 0.
        (or sym (do (-= bc 16) 0)))))
  (defn reset-bits [] (set bb 0) (set bc 0) (set marker-hit false))
  (defn next-marker
    "Move POS to the next marker, past any entropy-coded bytes left."
    []
    (while (and (< (+ pos 1) n)
                (not (and (= 0xFF (get b pos)) (let [y (get b (+ pos 1))] (and (not= y 0) (not= y 0xFF))))))
      (++ pos)))
  (defn seg-len [] (media/be b (+ pos 2) 2))
  # Component planes and, for a progressive frame, coefficient buffers.
  (var comps nil)
  (while (not done)
    (next-marker)
    (when (>= (+ pos 1) n) (break))
    (def m (get b (+ pos 1)))
    (cond
      (or (= m 0xD8) (<= 0xD0 m 0xD7) (= m 0x01)) (+= pos 2)
      (= m 0xD9) (set done true)
      (do
        (when (> (+ pos 4) n) (error "a marker segment cut short"))
        (def len (seg-len))
        (def s (+ pos 4))
        (def e (min n (+ pos 2 len)))
        (cond
          (= m 0xDB)
          (do (var p s)
            (while (< p e)
              (def pq (brshift (get b p) 4))
              (def tq (band (get b p) 15))
              (when (> tq 3) (error "a quantization table numbered past 3"))
              (def tab (array/new-filled 64 0))
              (for k 0 64
                (put tab (natural k) (if (zero? pq) (get b (+ p 1 k)) (media/be b (+ p 1 (* 2 k)) 2))))
              (put qt tq tab)
              (+= p (+ 1 (if (zero? pq) 64 128)))))
          (= m 0xC4)
          (do (var p s)
            (while (< p e)
              (def tc (brshift (get b p) 4))
              (def th (band (get b p) 15))
              (when (> th 3) (error "a Huffman table numbered past 3"))
              (def counts (seq [k :range [0 16]] (get b (+ p 1 k))))
              (def total (sum counts))
              (def vals (seq [k :range [0 total]] (get b (+ p 17 k))))
              (put (if (zero? tc) dc-tables ac-tables) th (huff-table counts vals))
              (+= p (+ 17 total))))
          (= m 0xDD) (set restart (media/be b s 2))
          (= m 0xE0) (when (= "JFIF\0" (string/slice b s (min e (+ s 5)))) (set jfif true))
          (= m 0xEE) (when (and (>= (- e s) 12) (= "Adobe" (string/slice b s (+ s 5))))
                       (set adobe (get b (+ s 11))))
          (or (= m 0xC0) (= m 0xC1) (= m 0xC2))
          (do
            (when frame (error "a second frame header"))
            (def precision (get b s))
            (unless (= precision 8) (error (string "a " precision "-bit JPEG, which this does not read")))
            (def h (media/be b (+ s 1) 2))
            (def w (media/be b (+ s 3) 2))
            (def nc (get b (+ s 5)))
            (when (or (zero? w) (zero? h)) (error "a JPEG of no pixels (or one whose height comes later)"))
            (when (and max-pixels (> (* w h) max-pixels)) (error (string "a JPEG of " w "x" h ", past what one is opened at")))
            (unless (or (= nc 1) (= nc 3) (= nc 4)) (error (string "a JPEG of " nc " components")))
            (set comps
                 (seq [i :range [0 nc]]
                   (def at (+ s 6 (* 3 i)))
                   @{:id (get b at) :h (brshift (get b (+ at 1)) 4) :v (band (get b (+ at 1)) 15)
                     :tq (get b (+ at 2)) :pred 0}))
            (each c comps
              (unless (and (<= 1 (c :h) 4) (<= 1 (c :v) 4)) (error "a JPEG sampling factor outside 1..4"))
              (set hmax (max hmax (c :h))) (set vmax (max vmax (c :v))))
            (set mcux (div (+ w (* 8 hmax) -1) (* 8 hmax)))
            (set mcuy (div (+ h (* 8 vmax) -1) (* 8 vmax)))
            (each c comps
              (when (or (not= 0 (% hmax (c :h))) (not= 0 (% vmax (c :v))))
                (error "a JPEG whose sampling factors do not divide evenly"))
              (put c :bw (* mcux (c :h)))
              (put c :bh (* mcuy (c :v)))
              (put c :stride (* 8 (c :bw)))
              (put c :dw (div (+ (* w (c :h)) hmax -1) hmax))
              (put c :dh (div (+ (* h (c :v)) vmax -1) vmax))
              (put c :plane (buffer/new-filled (* (c :stride) 8 (c :bh)) 0))
              (when (= m 0xC2) (put c :coef (buffer/new-filled (* 128 (c :bw) (c :bh)) 0))))
            (set frame {:w w :h h :progressive (= m 0xC2)}))
          (or (= m 0xC3) (<= 0xC5 m 0xC7) (<= 0xC9 m 0xCB) (<= 0xCD m 0xCF))
          (error (if (>= m 0xC9) "an arithmetic-coded JPEG, which this does not read"
                   "a lossless or hierarchical JPEG, which this does not read"))
          (= m 0xDA)
          (do
            (unless frame (error "a scan before the frame header"))
            (def ns (get b s))
            (def scomps
              (seq [i :range [0 ns]]
                (def id (get b (+ s 1 (* 2 i))))
                (def c (or (find |(= id ($ :id)) comps) (error "a scan of a component the frame has not")))
                (def t (get b (+ s 2 (* 2 i))))
                (put c :dct (dc-tables (brshift t 4)))
                (put c :act (ac-tables (band t 15)))
                c))
            (def ss (get b (+ s 1 (* 2 ns))))
            (def se (get b (+ s 2 (* 2 ns))))
            (def ah (brshift (get b (+ s 3 (* 2 ns))) 4))
            (def al (band (get b (+ s 3 (* 2 ns))) 15))
            (set pos e)
            (reset-bits)
            (each c scomps (put c :pred 0))
            (def progressive (frame :progressive))
            (var eobrun 0)
            # One block's decoding, by the scan's kind.
            (defn baseline-block [c bx by]
              (for k 0 64 (put blk k 0))
              (def t (c :dct))
              (unless t (error "a scan naming a DC table not defined"))
              (def s (huff t))
              (def diff (if (pos? s) (extend (bits s) s) 0))
              (def dc (+ (c :pred) diff))
              (put c :pred dc)
              (put blk 0 dc)
              (def at (c :act))
              (unless at (error "a scan naming an AC table not defined"))
              (var k 1)
              (while (< k 64)
                (def rs (huff at))
                (def r (brshift rs 4))
                (def sz (band rs 15))
                (if (pos? sz)
                  (do (+= k r)
                    (when (< k 64) (put blk (natural k) (extend (bits sz) sz)))
                    (++ k))
                  (if (= r 15) (+= k 16) (set k 64))))
              (def q (or (qt (c :tq)) (error "a component naming a quantization table not defined")))
              (idct-block blk q (c :plane) (+ (* by 8 (c :stride)) (* bx 8)) (c :stride) ws))
            (defn prog-block [c bx by]
              (def coef (c :coef))
              (def base (* 64 (+ (* by (c :bw)) bx)))
              (cond
                (and (zero? ss) (zero? ah))
                (let [t (or (c :dct) (error "a scan naming a DC table not defined"))
                      s (huff t)
                      diff (if (pos? s) (extend (bits s) s) 0)
                      dc (+ (c :pred) diff)]
                  (put c :pred dc)
                  (cput coef base (* dc (blshift 1 al))))
                (zero? ss)
                (when (= 1 (bits 1)) (cput coef base (bor (cget coef base) (blshift 1 al))))
                (zero? ah)
                (if (pos? eobrun) (-- eobrun)
                  (do
                    (def t (or (c :act) (error "a scan naming an AC table not defined")))
                    (var k ss)
                    (while (<= k se)
                      (def rs (huff t))
                      (def r (brshift rs 4))
                      (def sz (band rs 15))
                      (if (pos? sz)
                        (do (+= k r)
                          (when (<= k 63) (cput coef (+ base (natural k)) (* (extend (bits sz) sz) (blshift 1 al))))
                          (++ k))
                        (if (= r 15) (+= k 16)
                          (do (set eobrun (blshift 1 r))
                            (when (pos? r) (+= eobrun (bits r)))
                            (-- eobrun)
                            (set k 64)))))))
                # AC refinement, jdphuff.c's decode_mcu_AC_refine.
                (do
                  (def p1 (blshift 1 al))
                  (def m1 (- p1))
                  (def t (or (c :act) (error "a scan naming an AC table not defined")))
                  (var k ss)
                  (defn refine [k]
                    (def i (+ base (natural k)))
                    (def v (cget coef i))
                    (when (and (not= v 0) (= 1 (bits 1)) (zero? (band v p1)))
                      (cput coef i (if (>= v 0) (+ v p1) (+ v m1))))
                    v)
                  (when (zero? eobrun)
                    (var going true)
                    (while (and going (<= k se))
                      (def rs (huff t))
                      (var r (brshift rs 4))
                      (def sz (band rs 15))
                      (var s 0)
                      (if (pos? sz)
                        (set s (if (= 1 (bits 1)) p1 m1))
                        (when (not= r 15)
                          (set eobrun (blshift 1 r))
                          (when (pos? r) (+= eobrun (bits r)))
                          (set going false)))
                      (when going
                        (var stop false)
                        (while (and (not stop) (<= k se))
                          (if (not= 0 (refine k))
                            (++ k)
                            (if (< (-- r) 0) (set stop true) (++ k))))
                        (when (and (not= s 0) (<= k 63))
                          (cput coef (+ base (natural k)) s))
                        (++ k))))
                  (when (pos? eobrun)
                    (while (<= k se) (refine k) (++ k))
                    (-- eobrun)))))
            (def block (if progressive prog-block baseline-block))
            (var mcus 0)
            (defn restart-check []
              (when (and (pos? restart) (pos? mcus) (zero? (% mcus restart)))
                # Discard the bits left, then pass the RSTn marker.
                (reset-bits)
                (next-marker)
                (when (and (< (+ pos 1) n) (<= 0xD0 (get b (+ pos 1)) 0xD7)) (+= pos 2))
                (set eobrun 0)
                (each c scomps (put c :pred 0))))
            (if (= ns 1)
              (let [c (scomps 0)
                    bw (div (+ (c :dw) 7) 8)
                    bh (div (+ (c :dh) 7) 8)]
                (for by 0 bh
                  (for bx 0 bw
                    (restart-check)
                    (block c bx by)
                    (++ mcus))))
              (for my 0 mcuy
                (for mx 0 mcux
                  (restart-check)
                  (each c scomps
                    (for v 0 (c :v)
                      (for h 0 (c :h)
                        (block c (+ (* mx (c :h)) h) (+ (* my (c :v)) v)))))
                  (++ mcus))))
            # The marker after the scan is found from where the bits stopped.
            nil)
          nil)
        (when (and (< pos e) (not= m 0xDA)) (set pos e)))))
  (unless frame (error "a JPEG with no frame header"))
  (unless (some |($ :dct) comps) (error "a JPEG with no scan"))
  # A progressive frame's coefficients go through the inverse DCT now.
  (when (frame :progressive)
    (each c comps
      (def q (or (qt (c :tq)) (error "a component naming a quantization table not defined")))
      (def coef (c :coef))
      (for by 0 (c :bh)
        (for bx 0 (c :bw)
          (def base (* 64 (+ (* by (c :bw)) bx)))
          (for k 0 64
            (def j (* 2 (+ base k)))
            (def v (+ (get coef j) (* 256 (get coef (+ j 1)))))
            (put blk k (if (>= v 32768) (- v 65536) v)))
          (idct-block blk q (c :plane) (+ (* by 8 (c :stride)) (* bx 8)) (c :stride) ws)))))
  (def w (frame :w))
  (def h (frame :h))
  (def planes (seq [c :in comps]
                (upsample (c :plane) (c :stride) (c :dw) (c :dh) (div hmax (c :h)) (div vmax (c :v)) w h)))
  (def count (* w h))
  (case (length comps)
    1 [w h 1 (planes 0)]
    3 (let [out (buffer/new-filled (* 3 count) 0)
            [p0 p1 p2] planes
            ids (map |($ :id) comps)
            rgb (if jfif false
                  (if adobe (= adobe 0) (deep= (tuple ;ids) [82 71 66])))]
        (if rgb
          (for i 0 count
            (def o (* 3 i))
            (put out o (get p0 i)) (put out (+ o 1) (get p1 i)) (put out (+ o 2) (get p2 i)))
          (for i 0 count
            (def y (get p0 i)) (def cb (get p1 i)) (def cr (get p2 i))
            (def o (* 3 i))
            (put out o (clamp8 (+ y (cr-r cr))))
            (put out (+ o 1) (clamp8 (+ y (brshift (+ (cb-g cb) (cr-g cr)) 16))))
            (put out (+ o 2) (clamp8 (+ y (cb-b cb))))))
        [w h 3 out])
    4 (let [out (buffer/new-filled (* 3 count) 0)
            [p0 p1 p2 p3] planes
            ycck (= adobe 2)]
        # Adobe writes CMYK inverted: each stored value is 255 less the ink.
        (for i 0 count
          (var c (get p0 i)) (var m (get p1 i)) (var y (get p2 i))
          (def k (get p3 i))
          (when ycck
            (def yy (get p0 i)) (def cb (get p1 i)) (def cr (get p2 i))
            (set c (- 255 (clamp8 (+ yy (cr-r cr)))))
            (set m (- 255 (clamp8 (+ yy (brshift (+ (cb-g cb) (cr-g cr)) 16)))))
            (set y (- 255 (clamp8 (+ yy (cb-b cb))))))
          (def o (* 3 i))
          (put out o (div (+ (* c k) 127) 255))
          (put out (+ o 1) (div (+ (* m k) 127) 255))
          (put out (+ o 2) (div (+ (* y k) 127) 255)))
        [w h 3 out])))

# ------------------------------------------------------------ the encoder

(def- luminance
  [16 11 10 16 24 40 51 61 12 12 14 19 26 58 60 55 14 13 16 24 40 57 69 56
   14 17 22 29 51 87 80 62 18 22 37 56 68 109 103 77 24 35 55 64 81 104 113 92
   49 64 78 87 103 121 120 101 72 92 95 98 112 100 103 99])

(def- chrominance
  [17 18 24 47 99 99 99 99 18 21 26 66 99 99 99 99 24 26 56 99 99 99 99 99
   47 66 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99
   99 99 99 99 99 99 99 99 99 99 99 99 99 99 99 99])

(defn tables
  "The quantization tables of QUALITY, 1 to 100, by libjpeg's scaling, in
  natural order: [luminance chrominance]."
  [quality]
  (def scale (if (< quality 50) (div 5000 quality) (- 200 (* 2 quality))))
  (defn scaled [base] (seq [v :in base] (max 1 (min 255 (div (+ (* v scale) 50) 100)))))
  [(scaled luminance) (scaled chrominance)])

(def- std-dc-l-bits [0 1 5 1 1 1 1 1 1 0 0 0 0 0 0 0])
(def- std-dc-l-vals [0 1 2 3 4 5 6 7 8 9 10 11])
(def- std-dc-c-bits [0 3 1 1 1 1 1 1 1 1 1 0 0 0 0 0])
(def- std-dc-c-vals [0 1 2 3 4 5 6 7 8 9 10 11])
(def- std-ac-l-bits [0 2 1 3 3 2 4 3 5 5 4 4 0 0 1 125])
(def- std-ac-l-vals
  [1 2 3 0 4 17 5 18 33 49 65 6 19 81 97 7 34 113 20 50 129 145 161 8 35 66 177 193 21 82 209 240
   36 51 98 114 130 9 10 22 23 24 25 26 37 38 39 40 41 42 52 53 54 55 56 57 58 67 68 69 70 71 72 73
   74 83 84 85 86 87 88 89 90 99 100 101 102 103 104 105 106 115 116 117 118 119 120 121 122 131 132
   133 134 135 136 137 138 146 147 148 149 150 151 152 153 154 162 163 164 165 166 167 168 169 170
   178 179 180 181 182 183 184 185 186 194 195 196 197 198 199 200 201 202 210 211 212 213 214 215
   216 217 218 225 226 227 228 229 230 231 232 233 234 241 242 243 244 245 246 247 248 249 250])
(def- std-ac-c-bits [0 2 1 2 4 4 3 4 7 5 4 4 0 1 2 119])
(def- std-ac-c-vals
  [0 1 2 3 17 4 5 33 49 6 18 65 81 7 97 113 19 34 50 129 8 20 66 145 161 177 193 9 35 51 82 240
   21 98 114 209 10 22 36 52 225 37 241 23 24 25 26 38 39 40 41 42 53 54 55 56 57 58 67 68 69 70 71
   72 73 74 83 84 85 86 87 88 89 90 99 100 101 102 103 104 105 106 115 116 117 118 119 120 121 122
   130 131 132 133 134 135 136 137 138 146 147 148 149 150 151 152 153 154 162 163 164 165 166 167
   168 169 170 178 179 180 181 182 183 184 185 186 194 195 196 197 198 199 200 201 202 210 211 212
   213 214 215 216 217 218 226 227 228 229 230 231 232 233 234 242 243 244 245 246 247 248 249 250])

(defn- encode-table
  "Code and length by symbol for a DHT's BITS and VALS: [codes lengths]."
  [bits vals]
  (def codes (array/new-filled 256 0))
  (def lens (array/new-filled 256 0))
  (var code 0) (var p 0)
  (for l 1 17
    (for _ 0 (bits (- l 1))
      (put codes (vals p) code) (put lens (vals p) l)
      (++ code) (++ p))
    (set code (* code 2)))
  [codes lens])

(def- enc-dc-l (encode-table std-dc-l-bits std-dc-l-vals))
(def- enc-dc-c (encode-table std-dc-c-bits std-dc-c-vals))
(def- enc-ac-l (encode-table std-ac-l-bits std-ac-l-vals))
(def- enc-ac-c (encode-table std-ac-c-bits std-ac-c-vals))

# jccolor.c's tables, SCALEBITS 16, CBCR_OFFSET 128 << 16.
(def- r-y (seq [i :range [0 256]] (* (fix16 0.29900) i)))
(def- g-y (seq [i :range [0 256]] (* (fix16 0.58700) i)))
(def- b-y (seq [i :range [0 256]] (+ (* (fix16 0.11400) i) 32768)))
(def- r-cb (seq [i :range [0 256]] (* (- (fix16 0.16874)) i)))
(def- g-cb (seq [i :range [0 256]] (* (- (fix16 0.33126)) i)))
(def- b-cb (seq [i :range [0 256]] (+ (* (fix16 0.5) i) (* 128 65536) 32767)))
(def- g-cr (seq [i :range [0 256]] (* (- (fix16 0.41869)) i)))
(def- b-cr (seq [i :range [0 256]] (* (- (fix16 0.08131)) i)))

(defn- fdct-quantize
  "jpeg_fdct_islow over the 64 level-shifted samples in D (in place), then
  each coefficient divided by its quantizer as jcdctmgr.c rounds: the
  results, in zigzag order, into Z."
  [d q z]
  (for r 0 8
    (def o (* 8 r))
    (def t0 (+ (d o) (d (+ o 7)))) (def t7 (- (d o) (d (+ o 7))))
    (def t1 (+ (d (+ o 1)) (d (+ o 6)))) (def t6 (- (d (+ o 1)) (d (+ o 6))))
    (def t2 (+ (d (+ o 2)) (d (+ o 5)))) (def t5 (- (d (+ o 2)) (d (+ o 5))))
    (def t3 (+ (d (+ o 3)) (d (+ o 4)))) (def t4 (- (d (+ o 3)) (d (+ o 4))))
    (def t10 (+ t0 t3)) (def t13 (- t0 t3)) (def t11 (+ t1 t2)) (def t12 (- t1 t2))
    (put d o (* 4 (+ t10 t11)))
    (put d (+ o 4) (* 4 (- t10 t11)))
    (def z1 (* (+ t12 t13) F0541))
    (put d (+ o 2) (div (+ z1 (* t13 F0765) 1024) 2048))
    (put d (+ o 6) (div (+ z1 (* t12 (- F1847)) 1024) 2048))
    (def z5 (* (+ t4 t5 t6 t7) F1175))
    (def w1 (* (+ t4 t7) (- F0899)))
    (def w2 (* (+ t5 t6) (- F2562)))
    (def w3 (+ (* (+ t4 t6) (- F1961)) z5))
    (def w4 (+ (* (+ t5 t7) (- F0390)) z5))
    (put d (+ o 7) (div (+ (* t4 F0298) w1 w3 1024) 2048))
    (put d (+ o 5) (div (+ (* t5 F2053) w2 w4 1024) 2048))
    (put d (+ o 3) (div (+ (* t6 F3072) w2 w3 1024) 2048))
    (put d (+ o 1) (div (+ (* t7 F1501) w1 w4 1024) 2048)))
  (for c 0 8
    (def t0 (+ (d c) (d (+ c 56)))) (def t7 (- (d c) (d (+ c 56))))
    (def t1 (+ (d (+ c 8)) (d (+ c 48)))) (def t6 (- (d (+ c 8)) (d (+ c 48))))
    (def t2 (+ (d (+ c 16)) (d (+ c 40)))) (def t5 (- (d (+ c 16)) (d (+ c 40))))
    (def t3 (+ (d (+ c 24)) (d (+ c 32)))) (def t4 (- (d (+ c 24)) (d (+ c 32))))
    (def t10 (+ t0 t3)) (def t13 (- t0 t3)) (def t11 (+ t1 t2)) (def t12 (- t1 t2))
    (put d c (div (+ t10 t11 2) 4))
    (put d (+ c 32) (div (+ (- t10 t11) 2) 4))
    (def z1 (* (+ t12 t13) F0541))
    (put d (+ c 16) (div (+ z1 (* t13 F0765) 16384) 32768))
    (put d (+ c 48) (div (+ z1 (* t12 (- F1847)) 16384) 32768))
    (def z5 (* (+ t4 t5 t6 t7) F1175))
    (def w1 (* (+ t4 t7) (- F0899)))
    (def w2 (* (+ t5 t6) (- F2562)))
    (def w3 (+ (* (+ t4 t6) (- F1961)) z5))
    (def w4 (+ (* (+ t5 t7) (- F0390)) z5))
    (put d (+ c 56) (div (+ (* t4 F0298) w1 w3 16384) 32768))
    (put d (+ c 40) (div (+ (* t5 F2053) w2 w4 16384) 32768))
    (put d (+ c 24) (div (+ (* t6 F3072) w2 w3 16384) 32768))
    (put d (+ c 8) (div (+ (* t7 F1501) w1 w4 16384) 32768)))
  (for k 0 64
    (def i (natural k))
    (def qv (* 8 (q i)))
    (def v (d i))
    (put z k (if (< v 0) (- (div (+ (- v) (brshift qv 1)) qv)) (div (+ v (brshift qv 1)) qv)))))

(defn encode
  "The pixels PX ({:width :height :channels :data}) as the bytes of a
  baseline JPEG of QUALITY: gray as one component, colour unsubsampled,
  alpha laid over white since JPEG carries none."
  [px quality]
  (def w (px :width))
  (def h (px :height))
  (def ch (px :channels))
  (def src (px :data))
  (def gray (= ch 1))
  (def nc (if gray 1 3))
  (def [ql qc] (tables quality))
  (def out @"\xFF\xD8")
  (defn seg [m body]
    (def len (+ 2 (length body)))
    (buffer/push-byte out 0xFF m (brshift len 8) (band len 255))
    (buffer/push out body))
  (seg 0xE0 "JFIF\0\x01\x01\0\0\x01\0\x01\0\0")
  (defn dqt [id tab]
    (def body (buffer/new 65))
    (buffer/push-byte body id)
    (for k 0 64 (buffer/push-byte body (tab (natural k))))
    body)
  (seg 0xDB (if gray (dqt 0 ql) (buffer (dqt 0 ql) (dqt 1 qc))))
  (def sof (buffer/new 20))
  (buffer/push-byte sof 8 (brshift h 8) (band h 255) (brshift w 8) (band w 255) nc)
  (for i 0 nc (buffer/push-byte sof (+ i 1) 0x11 (if (zero? i) 0 1)))
  (seg 0xC0 sof)
  (defn dht [id bits vals]
    (def body (buffer/new 200))
    (buffer/push-byte body id ;bits ;vals)
    body)
  (seg 0xC4 (buffer (dht 0x00 std-dc-l-bits std-dc-l-vals) (dht 0x10 std-ac-l-bits std-ac-l-vals)
                    ;(if gray [] [(dht 0x01 std-dc-c-bits std-dc-c-vals) (dht 0x11 std-ac-c-bits std-ac-c-vals)])))
  (def sos (buffer/new 12))
  (buffer/push-byte sos nc)
  (for i 0 nc (buffer/push-byte sos (+ i 1) (if (zero? i) 0x00 0x11)))
  (buffer/push-byte sos 0 63 0)
  (seg 0xDA sos)
  # The entropy-coded data, with 0xFF stuffed.
  (var acc 0) (var cnt 0)
  (defn emit [code len]
    (set acc (bor (blshift acc len) code))
    (+= cnt len)
    (while (>= cnt 8)
      (-= cnt 8)
      (def byte (band (brshift acc cnt) 255))
      (buffer/push-byte out byte)
      (when (= byte 0xFF) (buffer/push-byte out 0))
      (set acc (band acc (- (blshift 1 cnt) 1)))))
  (defn magnitude [v]
    (var a (math/abs v)) (var s 0)
    (while (pos? a) (++ s) (set a (brshift a 1)))
    s)
  (def d (array/new-filled 64 0))
  (def z (array/new-filled 64 0))
  (def preds (array/new-filled 3 0))
  (defn block [ci q dct act]
    (fdct-quantize d q z)
    (def diff (- (z 0) (preds ci)))
    (put preds ci (z 0))
    (def s (magnitude diff))
    (emit ((dct 0) s) ((dct 1) s))
    (when (pos? s) (emit (if (< diff 0) (+ diff (- (blshift 1 s) 1)) diff) s))
    (var run 0)
    (for k 1 64
      (def v (z k))
      (if (zero? v) (++ run)
        (do
          (while (> run 15) (emit ((act 0) 0xF0) ((act 1) 0xF0)) (-= run 16))
          (def sz (magnitude v))
          (def sym (+ (* run 16) sz))
          (emit ((act 0) sym) ((act 1) sym))
          (emit (if (< v 0) (+ v (- (blshift 1 sz) 1)) v) sz)
          (set run 0))))
    (when (pos? run) (emit ((act 0) 0) ((act 1) 0))))
  # Edge pixels are replicated to fill the last blocks, as libjpeg does.
  (def bw (div (+ w 7) 8))
  (def bh (div (+ h 7) 8))
  (for by 0 bh
    (for bx 0 bw
      (if gray
        (do
          (for r 0 8
            (def y (min (- h 1) (+ (* by 8) r)))
            (for c 0 8
              (def x (min (- w 1) (+ (* bx 8) c)))
              (put d (+ (* r 8) c) (- (get src (+ (* y w) x)) 128))))
          (block 0 ql enc-dc-l enc-ac-l))
        (do
          (def ys (array/new-filled 64 0))
          (def cbs (array/new-filled 64 0))
          (def crs (array/new-filled 64 0))
          (for r 0 8
            (def y (min (- h 1) (+ (* by 8) r)))
            (for c 0 8
              (def x (min (- w 1) (+ (* bx 8) c)))
              (def at (* ch (+ (* y w) x)))
              (var rr (get src at)) (var gg (get src (+ at 1))) (var bb (get src (+ at 2)))
              (when (= ch 4)
                (def a (get src (+ at 3)))
                (def wa (* 255 (- 255 a)))
                (set rr (div (+ (* rr a) wa 127) 255))
                (set gg (div (+ (* gg a) wa 127) 255))
                (set bb (div (+ (* bb a) wa 127) 255)))
              (def k (+ (* r 8) c))
              (put ys k (- (brshift (+ (r-y rr) (g-y gg) (b-y bb)) 16) 128))
              (put cbs k (- (brshift (+ (r-cb rr) (g-cb gg) (b-cb bb)) 16) 128))
              (put crs k (- (brshift (+ (b-cb rr) (g-cr gg) (b-cr bb)) 16) 128))))
          (for k 0 64 (put d k (ys k)))
          (block 0 ql enc-dc-l enc-ac-l)
          (for k 0 64 (put d k (cbs k)))
          (block 1 qc enc-dc-c enc-ac-c)
          (for k 0 64 (put d k (crs k)))
          (block 2 qc enc-dc-c enc-ac-c)))))
  # Pad the last byte with ones.
  (when (pos? cnt) (emit (- (blshift 1 (- 8 cnt)) 1) (- 8 cnt)))
  (buffer/push-byte out 0xFF 0xD9)
  out)

# ---------------------------------------------------------------------------
# The Independent JPEG Group's terms (libjpeg's README, "LEGAL ISSUES"):
#
# The authors make NO WARRANTY or representation, either express or implied,
# with respect to this software, its quality, accuracy, merchantability, or
# fitness for a particular purpose.  This software is provided "AS IS", and
# you, its user, assume the entire risk as to its quality and accuracy.
#
# This software is copyright (C) 1991-2010, Thomas G. Lane, Guido Vollbeding.
# All Rights Reserved except as specified below.
#
# Permission is hereby granted to use, copy, modify, and distribute this
# software (or portions thereof) for any purpose, without fee, subject to
# these conditions:
# (1) If any part of the source code for this software is distributed, then
# this README file must be included, with this copyright and no-warranty
# notice unaltered; and any additions, deletions, or changes to the original
# files must be clearly indicated in accompanying documentation.
# (2) If only executable code is distributed, then the accompanying
# documentation must state that "this software is based in part on the work
# of the Independent JPEG Group".
# (3) Permission for use of this software is granted only if the user accepts
# full responsibility for any undesirable consequences; the authors accept
# NO LIABILITY for damages of any kind.
#
# These conditions apply to any software derived from or based on the IJG
# code, not just to the unmodified library.  If you use our work, you ought
# to acknowledge us.
#
# Permission is NOT granted for the use of any IJG author's name or company
# name in advertising or publicity relating to this software or products
# derived from it.  This software may be referred to only as "the Independent
# JPEG Group's software".
#
# We specifically permit and encourage the use of this software as the basis
# of commercial products, provided that all warranty or liability claims are
# assumed by the product vendor.
#
# Changes from the original: this is a rewrite in Janet of the algorithms of
# jdmarker.c, jdhuff.c, jdphuff.c, jidctint.c, jdsample.c and jdcolor.c
# (decoding) and jccolor.c, jfdctint.c, jcdctmgr.c and jchuff.c's standard
# tables (encoding), not a copy of those files; the decoder and encoder
# structure, buffering and error handling are this file's own.
