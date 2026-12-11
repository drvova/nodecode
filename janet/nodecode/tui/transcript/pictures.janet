# pictures.janet -- the transcript's picture bands: the rows a message
# reserves under the line naming a picture, which the view draws the
# picture over (tui/images.janet), and the caption under them.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/transcript/cards.lisp's image half: image-fact-plist (the
# fact read as it comes, string keys), image-preview-payload,
# image-preview-rows, image-card-detail, image-band-llines and
# answer-llines, and of row-body-llines' band note (the offsets the
# placement reads).  A band is reserved only while the terminal said how
# it takes a picture (the render scope's :image-protocol); the caption
# stands either way.  An answer's pictures stand under the line that names
# each, one no line names under the last; a prompt's pasted pictures under
# the line holding their `[Image #N]' marker (upstream draws a prompt's
# pictures nowhere; the port shows the operator what was sent).

(import ../theme)
(import ../format)
(import ../../image/term :as picture)
(import ../../image/facts)
(import ./markdown :as md)

(defn row-images
  "The image facts ROW's metadata carries under \"images\": an answer's
  named pictures, a prompt's pasted ones."
  [row]
  (def images (get-in row [:metadata "images"]))
  (if (indexed? images) (filter dictionary? images) []))

(defn image-preview-payload
  "The file the terminal is given for IMAGE: the kept copy, else the path
  it names; nil when it names neither."
  [image]
  (or (format/text? (image "copy_path")) (format/text? (image "png_path")) (format/text? (image "path"))))

(defn image-preview-rows
  "Rows the band reserves for IMAGE at frame WIDTH: the picture's own aspect
  at the nominal cell, never taller than its pixels ask for nor than
  `picture/preview-max-rows` (image/term's preview-rows)."
  [image width]
  (def w (image "width")) (def h (image "height"))
  (picture/preview-rows (and (int? w) w) (and (int? h) h) width))

(defn- size-text [n]
  (cond (< n 1024) (string n " B")
        (< n (* 1024 1024)) (string/format "%.1f KB" (/ n 1024))
        (string/format "%.1f MB" (/ n 1024 1024))))

(defn image-card-detail
  "The caption under a picture: its path (or a prompt's `pasted image'),
  what it is and how big -- `/home/me/shot.png · image/png · 1920x1080 ·
  412.0 KB'."
  [image]
  (def w (image "width")) (def h (image "height")) (def bytes (image "bytes"))
  (string/join (filter identity
                       [(or (format/text? (image "path")) (if (= "prompt" (image "source")) "pasted image" "image"))
                        (or (format/text? (image "media_type")) "image")
                        (and (int? w) (int? h) (string w "x" h))
                        (and (int? bytes) (size-text bytes))])
               " · "))

(defn image-band-llines
  "What stands under the line naming IMAGE: the band a terminal draws it
  over, its first row carrying the fact for the placement, while PROTOCOL
  says the terminal takes pictures; then the caption.  FILL is the block's
  ground (a prompt's)."
  [image width protocol &opt fill]
  [;(if (and protocol (image-preview-payload image))
      (seq [i :range [0 (image-preview-rows image width)]]
        (md/lline :text "" :role :image-slot :image (when (zero? i) image) :fill fill
                  :tone (if fill :user-block :foreground)))
      [])
   (md/lline :text (image-card-detail image) :tone (if fill :user-block :foreground) :dim true :role :tool
             :gutter-tone :muted :fill fill)])

(defn answer-llines
  "LLINES, an answer's prose, with each picture ROW's facts name drawn under
  the line that names it, and one no line names (a table's cell) under the
  last."
  [row llines width protocol]
  (def images (array ;(row-images row)))
  (if (empty? images)
    llines
    (let [out @[]]
      (each line llines
        (array/push out line)
        (unless (= :code (line :role))
          (each target (facts/markdown-image-targets (line :text))
            (when-let [i (find-index |(= target ($ "target")) images)]
              (array/concat out (image-band-llines (images i) width protocol))
              (array/remove images i)))))
      (each image images (array/concat out (image-band-llines image width protocol)))
      out)))

(defn prompt-llines
  "LLINES, a prompt's lines, with its Nth pasted picture drawn under the
  line holding `[Image #N]', one no line holds under the last."
  [row llines width protocol]
  (def images (row-images row))
  (if (empty? images)
    llines
    (let [out @[] shown @{}]
      (each line llines
        (array/push out line)
        (each m (or (peg/match ~(any (+ (* "[Image #" (<- :d+) "]") 1)) (line :text)) [])
          (def n (dec (scan-number m)))
          (when (and (< -1 n (length images)) (not (shown n)))
            (put shown n true)
            (array/concat out (image-band-llines (images n) width protocol :user-block)))))
      (eachp [n image] images
        (unless (shown n) (array/concat out (image-band-llines image width protocol :user-block))))
      out)))

(defn band-offsets
  "[[OFFSET IMAGE] ...]: the painted row each picture band of LLINES opens
  on, counted from the first, ROWS-OF (fn [lline]) counting an lline's rows."
  [llines rows-of]
  (var at 0)
  (def out @[])
  (each line llines
    (when (line :image) (array/push out [at (line :image)]))
    (+= at (rows-of line)))
  out)
