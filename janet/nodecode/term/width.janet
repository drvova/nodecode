# width.janet -- how many columns a codepoint paints, and the UTF-8 walk
# every measurer shares.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/width.lisp.  One table for measure and paint: the cell
# parser lays a row out by it, and the theme's char width (which pictures
# controls first) measures by it, so a row can never be measured wider or
# narrower than it paints.  Upstream derives its table from SBCL's Unicode
# database at load; Janet has none, so the same rule (Mn/Me/Cf zero, East
# Asian Wide and Fullwidth two, the wcwidth conventions below) was applied
# once to Python's unicodedata and kept as ranges in width-table.janet.
#
# Text in the Janet port is UTF-8 bytes: offsets into a line are byte
# offsets that always stand on a codepoint boundary, where upstream counts
# characters.  `decode` is the one step from one boundary to the next.

(import ./width-table)

(def- ranges width-table/ranges)

(defn codepoint-width
  "Columns codepoint CP paints: 0, 1, or 2.  A C0 control paints nothing
  here (tab paints one space); the shell pictures controls before they reach
  a row."
  [cp]
  (var lo 0)
  (var hi (dec (length ranges)))
  (var found 1)
  (while (<= lo hi)
    (def mid (div (+ lo hi) 2))
    (def [a b w] (in ranges mid))
    (cond (< cp a) (set hi (dec mid))
          (> cp b) (set lo (inc mid))
          (do (set found w) (break))))
  found)

(defn decode
  "The codepoint at byte I of S and the bytes it takes: [cp len].  A byte
  that starts no valid sequence decodes as itself, one byte long."
  [s i]
  (def b (in s i))
  (cond
    (< b 0x80) [b 1]
    (and (>= b 0xC2) (< b 0xE0) (< (+ i 1) (length s)))
    (let [c (in s (+ i 1))]
      (if (= 0x80 (band c 0xC0)) [(bor (blshift (band b 0x1F) 6) (band c 0x3F)) 2] [b 1]))
    (and (>= b 0xE0) (< b 0xF0) (< (+ i 2) (length s)))
    (let [c (in s (+ i 1)) d (in s (+ i 2))]
      (if (and (= 0x80 (band c 0xC0)) (= 0x80 (band d 0xC0)))
        [(bor (blshift (band b 0x0F) 12) (blshift (band c 0x3F) 6) (band d 0x3F)) 3]
        [b 1]))
    (and (>= b 0xF0) (< b 0xF5) (< (+ i 3) (length s)))
    (let [c (in s (+ i 1)) d (in s (+ i 2)) e (in s (+ i 3))]
      (if (and (= 0x80 (band c 0xC0)) (= 0x80 (band d 0xC0)) (= 0x80 (band e 0xC0)))
        [(bor (blshift (band b 0x07) 18) (blshift (band c 0x3F) 12) (blshift (band d 0x3F) 6) (band e 0x3F)) 4]
        [b 1]))
    [b 1]))

(defn encode
  "The UTF-8 bytes of codepoint CP, as a string."
  [cp]
  (def buf @"")
  (cond
    (< cp 0x80) (buffer/push-byte buf cp)
    (< cp 0x800) (buffer/push-byte buf (bor 0xC0 (brshift cp 6)) (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (buffer/push-byte buf (bor 0xE0 (brshift cp 12)) (bor 0x80 (band (brshift cp 6) 0x3F))
                                     (bor 0x80 (band cp 0x3F)))
    (buffer/push-byte buf (bor 0xF0 (brshift cp 18)) (bor 0x80 (band (brshift cp 12) 0x3F))
                      (bor 0x80 (band (brshift cp 6) 0x3F)) (bor 0x80 (band cp 0x3F))))
  (string buf))

(defn chars
  "S as an array of its characters, each a string of one codepoint."
  [s]
  (def out @[])
  (var i 0)
  (def n (length s))
  (while (< i n)
    (def [_ len] (decode s i))
    (array/push out (string/slice s i (+ i len)))
    (+= i len))
  out)

(defn- step-back [s i]
  (var j (dec i))
  (while (and (> j 0) (= 0x80 (band (in s j) 0xC0))) (-- j))
  (max 0 j))

(defn- indicator-at?
  "Whether a regional indicator (half a flag) starts at byte I of S."
  [s i]
  (and (< i (length s)) (<= 0x1F1E6 (get (decode s i) 0) 0x1F1FF)))

(defn- indicators-before
  "How many regional indicators run back from byte I of S."
  [s i]
  (var n 0)
  (var j i)
  (while (and (pos? j) (indicator-at? s (step-back s j))) (++ n) (set j (step-back s j)))
  n)

(defn next-boundary
  "The byte offset of the character after the one at I in S (S's length at
  its end): a flag's two regional indicators are one character, paired
  from the start of their run as the screen pairs them."
  [s i]
  (if (>= i (length s)) (length s)
    (let [j (+ i (get (decode s i) 1))]
      (if (and (indicator-at? s i) (indicator-at? s j) (even? (indicators-before s i)))
        (+ j (get (decode s j) 1))
        j))))

(defn prev-boundary
  "The byte offset of the character before offset I in S (0 at its start),
  a flag's pair stepped over whole."
  [s i]
  (def j (step-back s i))
  (if (and (pos? j) (indicator-at? s j) (indicator-at? s (step-back s j)) (odd? (indicators-before s j)))
    (step-back s j)
    j))

(defn char-count
  "How many codepoints S holds."
  [s]
  (var n 0)
  (var i 0)
  (while (< i (length s)) (+= i (get (decode s i) 1)) (++ n))
  n)
