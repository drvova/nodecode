# gif.janet -- GIF read here: its first frame, as PIL shows it.
#
# SPDX-License-Identifier: MIT
#
# Upstream's engine/image/gif.lisp.  `decode` reads a GIF's first frame:
# its LZW codes, the frame's own palette or the global one, the transparent
# index of the graphic control extension before it, and interlaced rows.
# The frame lands on its logical screen as PIL lays it (Pillow's
# GifImagePlugin): the screen widened to a frame that overhangs it, the rest
# of it the transparent index when there is one, else index 0, and an index
# past the palette gray, as Pillow's palette ramp leaves it.  A file cut
# short keeps what it decoded.

(defn- u16 [d at] (+ (get d at) (* 256 (get d (+ at 1)))))

(defn- sub-blocks
  "The data sub-blocks from POS in D, each a length byte and that many bytes,
  up to the empty one: => [their bytes joined, the position past them]. A
  sub-block the end of D cuts short is dropped, as Pillow drops it."
  [d pos end]
  (def out @"")
  (var p pos)
  (var going true)
  (while (and going (< p end))
    (def size (get d p))
    (++ p)
    (if (or (zero? size) (> (+ p size) end))
      (do (set p (min end (+ p size))) (set going false))
      (do (buffer/blit out d (length out) p (+ p size)) (+= p size))))
  [out p])

(defn- lzw
  "The first COUNT pixel indices the LZW CODES make with MIN-SIZE bits a
  literal, as Pillow's GifDecode.c makes them: a code size that grows as the
  table reaches it, to 12 bits, and a table that stops growing at 4096 codes
  until a clear code. => a buffer of COUNT indices, zero past what the codes
  held."
  [codes min-size count]
  (def out (buffer/new-filled count 0))
  (def prefix (array/new-filled 4096 0))
  (def suffix (buffer/new-filled 4096 0))
  (def head (buffer/new-filled 4096 0))
  (def lengths (array/new-filled 4096 0))
  (def clear (blshift 1 min-size))
  (def eoi (+ clear 1))
  (var size (+ min-size 1))
  (var next (+ clear 2))
  (var prev -1)
  (var pos 0)
  (def end (length codes))
  (var buf 0)
  (var bits 0)
  (var at 0)
  (for i 0 clear
    (put suffix i (band i 255)) (put head i (band i 255)) (put lengths i 1))
  (defn emit [code]
    # The string of CODE into OUT at AT, back to front along its prefixes.
    (def n (lengths code))
    (var c code)
    (var k (- n 1))
    (while (>= k 0)
      (def p (+ at k))
      (when (< p count) (put out p (get suffix c)))
      (set c (prefix c))
      (-- k))
    (+= at n))
  (var going true)
  (while going
    (while (and (< bits size) (< pos end))
      (set buf (bor buf (blshift (get codes pos) bits)))
      (++ pos)
      (+= bits 8))
    (if (< bits size)
      (set going false)
      (do
        (def code (band buf (- (blshift 1 size) 1)))
        (set buf (brshift buf size))
        (-= bits size)
        (cond
          (= code clear) (do (set size (+ min-size 1)) (set next (+ clear 2)) (set prev -1))
          (= code eoi) (set going false)
          (< prev 0) (if (> code clear) (set going false)
                       (do (emit code) (set prev code)))
          (> code next) (set going false)
          (do
            # The new entry: the previous string and the first index of this
            # one -- which, for the code the table is about to make, is the
            # previous string's own first.
            (when (< next 4096)
              (put prefix next prev)
              (put suffix next (get head (if (< code next) code prev)))
              (put head next (get head prev))
              (put lengths next (min 4095 (+ 1 (lengths prev))))
              (when (and (= next (- (blshift 1 size) 1)) (< size 12)) (++ size))
              (++ next))
            (emit code)
            (set prev code)))
        (when (>= at count) (set going false)))))
  out)

(defn- canvas
  "The frame's INDICES, WIDTH x HEIGHT, laid at LEFT, TOP on a CW x CH screen
  of the TRANSPARENT index or 0, its rows in the interlaced order when
  INTERLACED, coloured by PALETTE: => [CW CH channels data]."
  [indices left top width height interlaced cw ch palette transparent]
  (def channels (if transparent 4 3))
  (def screen (buffer/new-filled (* cw ch) (or transparent 0)))
  (def rows (when interlaced
              (def r @[])
              (each [start step] [[0 8] [4 8] [2 4] [1 2]]
                (var y start) (while (< y height) (array/push r y) (+= y step)))
              r))
  (def colours (buffer/new-filled 768 0))
  (for i 0 256
    (for k 0 3
      (def j (+ (* 3 i) k))
      (put colours j (if (and palette (< j (length palette))) (get palette j) i))))
  (for i 0 height
    (def y (+ top (if rows (rows i) i)))
    (buffer/blit screen indices (+ (* y cw) left) (* i width) (* (+ i 1) width)))
  (def out (buffer/new-filled (* cw ch channels) 0))
  (for p 0 (* cw ch)
    (def index (get screen p))
    (def o (* p channels))
    (def c (* 3 index))
    (put out o (get colours c))
    (put out (+ o 1) (get colours (+ c 1)))
    (put out (+ o 2) (get colours (+ c 2)))
    (when transparent (put out (+ o 3) (if (= index transparent) 0 255))))
  [cw ch channels out])

(defn decode
  "BYTES, a GIF, its first frame decoded on its logical screen as PIL shows
  it: => [width height channels data], DATA row-major RGB, or RGBA when the
  frame has a transparent index. MAX-PIXELS, when given, refuses a larger
  screen. Raises a string saying why on bytes it cannot read."
  [d &opt max-pixels]
  (def end (length d))
  (unless (and (>= end 13) (= "GIF8" (string/slice d 0 4))
               (or (= 55 (get d 4)) (= 57 (get d 4))) (= 97 (get d 5)))
    (error "its bytes do not open a GIF"))
  (def sw (u16 d 6))
  (def sh (u16 d 8))
  (var pos 13)
  (var transparent nil)
  (defn palette [flags what]
    (when (pos? (band flags 128))
      (def size (* 3 (blshift 2 (band flags 7))))
      (when (> (+ pos size) end) (error (string what " is cut short")))
      (def p (buffer/slice d pos (+ pos size)))
      (+= pos size)
      p))
  (var global (palette (get d 10) "its global palette"))
  (var result nil)
  (while (nil? result)
    (when (>= pos end) (error "it ends before its first frame"))
    (def tag (get d pos))
    (++ pos)
    (case tag
      0x21
      (do
        (when (>= pos end) (error "it ends inside an extension"))
        (def ext (get d pos))
        (++ pos)
        (when (and (= ext 0xF9) (< (+ pos 4) end) (>= (get d pos) 4)
                   (odd? (get d (+ pos 1))))
          (set transparent (get d (+ pos 4))))
        (set pos ((sub-blocks d pos end) 1)))
      0x2C
      (do
        (when (> (+ pos 10) end) (error "its first frame's descriptor is cut short"))
        (def left (u16 d pos))
        (def top (u16 d (+ pos 2)))
        (def width (u16 d (+ pos 4)))
        (def height (u16 d (+ pos 6)))
        (def flags (get d (+ pos 8)))
        (def cw (max sw (+ left width)))
        (def ch (max sh (+ top height)))
        (+= pos 9)
        (when (or (zero? cw) (zero? ch)) (error (string "it is " cw "x" ch)))
        (when (and max-pixels (> (* cw ch) max-pixels))
          (error (string "it is " cw "x" ch ", past the " max-pixels " pixels one image is opened at")))
        (set global (or (palette flags "its first frame's palette") global))
        (when (>= pos end) (error "its first frame has no image data"))
        (def min-size (get d pos))
        (unless (<= 1 min-size 11) (error (string "its LZW codes start at " min-size " bits")))
        (set result (canvas (lzw ((sub-blocks d (+ pos 1) end) 0) min-size (* width height))
                            left top width height (pos? (band flags 64)) cw ch global transparent)))
      0x3B (error "it holds no frame")
      # Any other byte between blocks is skipped.
      nil))
  result)
