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

(import ../util)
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

(def encode "The UTF-8 bytes of a codepoint, as a string: `decode's way back." util/utf8-encode)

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

(defn- indicator? [cp] (<= 0x1F1E6 cp 0x1F1FF))

(defn- emoji-tail?
  "Whether CP rides on the emoji before it: a skin tone (U+1F3FB-U+1F3FF),
  the emoji variation selector (U+FE0F), a keycap (U+20E3) or a tag
  (U+E0020-U+E007F, a subdivision flag's letters)."
  [cp]
  (or (<= 0x1F3FB cp 0x1F3FF) (= cp 0xFE0F) (= cp 0x20E3) (<= 0xE0020 cp 0xE007F)))

(defn glyph-at
  "[columns bytes] of the glyph that starts at byte I of S, as terminals
  draw it: a flag's two regional indicators are one glyph two columns wide
  (paired from the start of their run, as a walk from it pairs them); an
  emoji with its skin tone, selector and tags, and the emoji a joiner
  (U+200D) adds to it, one glyph two columns wide (a family, not three
  people); any other codepoint its own, `codepoint-width' columns."
  [s i]
  (def n (length s))
  (def [cp len] (decode s i))
  (def cw (codepoint-width cp))
  (cond
    (indicator? cp)
    (let [j (+ i len)]
      (if (and (< j n) (indicator? (get (decode s j) 0)))
        [2 (+ len (get (decode s j) 1))]
        [cw len]))
    (and (= cw 2) (>= cp 0x2000))
    (do
      (var j (+ i len))
      (var going true)
      (while (and going (< j n))
        (def [c l] (decode s j))
        (cond (emoji-tail? c) (+= j l)
              # A joiner joins only an emoji after it; a lone one ends the glyph.
              (and (= c 0x200D) (< (+ j l) n)
                   (let [[c2 _] (decode s (+ j l))] (and (= 2 (codepoint-width c2)) (>= c2 0x2000))))
              (+= j (+ l (get (decode s (+ j l)) 1)))
              (set going false)))
      [2 (- j i)])
    [cw len]))

(defn next-boundary
  "The byte offset of the character after the one at I in S (S's length at
  its end): a glyph `glyph-at' draws as one (a flag, an emoji sequence) is
  one character."
  [s i]
  (if (>= i (length s)) (length s) (+ i (get (glyph-at s i) 1))))

(defn prev-boundary
  "The byte offset of the character before offset I in S (0 at its start),
  a glyph `glyph-at' draws as one stepped over whole."
  [s i]
  (defn codepoint-before [i]
    (var k (max 0 (dec i)))
    (while (and (pos? k) (= 0x80 (band (in s k) 0xC0))) (-- k))
    k)
  (defn code-at [k] (get (decode s k) 0))
  # The walk starts at the nearest codepoint that surely opens a glyph: no
  # half of a flag, nothing that rides on an emoji, nor what a joiner adds.
  # (In a long line of Japanese that is the very one before I: walked from
  # further back, each step cost the length of the line.)
  (var at (codepoint-before i))
  (while (and (pos? at)
              (or (let [cp (code-at at)] (or (indicator? cp) (emoji-tail? cp) (= cp 0x200D)))
                  (= 0x200D (code-at (codepoint-before at)))))
    (set at (codepoint-before at)))
  (var before at)
  (while (< at i) (set before at) (set at (next-boundary s at)))
  before)

(defn char-count
  "How many codepoints S holds."
  [s]
  (var n 0)
  (var i 0)
  (while (< i (length s)) (+= i (get (decode s i) 1)) (++ n))
  n)
