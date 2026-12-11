# media.janet -- what image bytes are: their media type and pixel size, read
# from the bytes, never a name; and the box's transcoders to PNG.
#
# SPDX-License-Identifier: MIT
#
# Upstream's term/image.lisp holds these beside the kitty transmitter: the
# one authority on the shape of image bytes.  A .png that is not a PNG
# reaches no provider and no terminal as one.

(import ../util)

(defn- lead? [b & want]
  (and (>= (length b) (length want))
       (do (var ok true)
         (for i 0 (length want)
           (def w (want i))
           (when (and w (not= w (get b i))) (set ok false)))
         ok)))

(defn media-type
  "The media type BYTES declare in their leading bytes -- image/png,
  image/jpeg, image/gif, image/webp -- or nil."
  [b]
  (when (bytes? b)
    (cond
      (lead? b 0x89 0x50 0x4E 0x47 0x0D 0x0A 0x1A 0x0A) "image/png"
      (lead? b 0xFF 0xD8 0xFF) "image/jpeg"
      (lead? b 0x47 0x49 0x46 0x38) "image/gif"
      (lead? b 0x52 0x49 0x46 0x46 nil nil nil nil 0x57 0x45 0x42 0x50) "image/webp")))

(defn be
  "The COUNT bytes of B at AT as one unsigned integer, high byte first."
  [b at count]
  (var v 0)
  (for i 0 count (set v (+ (* v 256) (get b (+ at i)))))
  v)

(defn le
  "The COUNT bytes of B at AT as one unsigned integer, low byte first."
  [b at count]
  (var v 0)
  (var i (- count 1))
  (while (>= i 0) (set v (+ (* v 256) (get b (+ at i)))) (-- i))
  v)

(defn- png-dimensions [b]
  (when (and (>= (length b) 24) (= "IHDR" (string/slice b 12 16)))
    (def w (be b 16 4))
    (def h (be b 20 4))
    (when (and (pos? w) (pos? h)) [w h])))

(defn- jpeg-dimensions
  "The size in the first frame header: segments are walked by their own
  lengths until a start-of-frame marker, which carries the height first."
  [b]
  (var i 2)
  (def n (length b))
  (var found nil)
  (var going true)
  (while going
    (if (>= (+ i 9) n)
      (set going false)
      (let [m (get b (+ i 1))]
        (cond
          (not= 0xFF (get b i)) (set going false)
          # A run of 0xFF before the marker byte is fill.
          (= 0xFF m) (++ i)
          # Every SOF but DHT (C4), JPG (C8) and DAC (CC).
          (and (<= 0xC0 m 0xCF) (not (index-of m [0xC4 0xC8 0xCC])))
          (do (set found [(be b (+ i 7) 2) (be b (+ i 5) 2)]) (set going false))
          # RSTn, SOI, EOI and TEM stand alone.
          (or (<= 0xD0 m 0xD9) (= m 0x01)) (+= i 2)
          (let [len (be b (+ i 2) 2)]
            (if (< len 2) (set going false) (+= i (+ 2 len))))))))
  found)

(defn- gif-dimensions [b]
  (when (>= (length b) 10) [(le b 6 2) (le b 8 2)]))

(defn- webp-dimensions [b]
  (when (>= (length b) 30)
    (case (string/slice b 12 16)
      "VP8 " [(band (le b 26 2) 0x3FFF) (band (le b 28 2) 0x3FFF)]
      "VP8L" (let [bits (le b 21 4)]
               [(+ 1 (% bits 16384)) (+ 1 (% (div bits 16384) 16384))])
      "VP8X" [(+ 1 (le b 24 3)) (+ 1 (le b 27 3))]
      nil)))

(defn dimensions
  "[width height] in pixels for PNG, JPEG, GIF or WebP BYTES, read from the
  format's own header; nil when they open none of them or it carries none."
  [b]
  (case (media-type b)
    "image/png" (png-dimensions b)
    "image/jpeg" (jpeg-dimensions b)
    "image/gif" (gif-dimensions b)
    "image/webp" (webp-dimensions b)
    nil))

# ------------------------------------------------------------- transcoders
# The programs tried, in order, to turn an image file into a PNG: each a
# command whose :source is the file read, :first-frame that file's first
# frame as ImageMagick names it, and :target the .png written.  sips is
# macOS's own.  None is a dependency; none is told to turn the picture
# upright, which is the reader's to do, once.

(def png-transcoders
  @[["magick" :first-frame :target]
    ["convert" :first-frame :target]
    ["ffmpeg" "-v" "error" "-y" "-noautorotate" "-i" :source "-frames:v" "1" :target]
    ["sips" "-s" "format" "png" :source "--out" :target]])

(defn transcode-to-png
  "Write the image file SOURCE to TARGET as a PNG through the first of
  `png-transcoders` that runs and leaves PNG bytes there. => TARGET, or nil
  when every transcoder is missing or refused the file."
  [source target]
  (var done nil)
  (each command png-transcoders
    (unless done
      (def argv (map |(case $ :source source :target target :first-frame (string source "[0]") $) command))
      (when (util/which (first argv))
        (def r (try (util/run argv) ([_] {:code -1})))
        (when (and (zero? (r :code)) (util/file? target)
                   (= "image/png" (media-type (slurp target))))
          (set done target)))))
  done)
