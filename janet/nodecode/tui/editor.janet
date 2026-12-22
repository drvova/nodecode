# editor.janet -- the composer's editing engine.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/editor.lisp (derived from cl-tuition's textarea):
# soft-wrapped at the composer's own width, no prompt, no painted caret --
# the shell parks the terminal's cursor at `cursor-screen-position` -- and a
# height that follows the content up to a cap.  Lines wrap by the theme's
# `break-fragments` and the caret's column is measured by
# `text-display-width`, so the caret lands where the row was painted.
#
# The engine mutates in place; every text mutation bumps :epoch and the
# joined value and the visual map are memoized on it.  Offsets are byte
# offsets on codepoint boundaries (upstream counts characters); a word
# character is an ASCII letter or digit or any non-ASCII codepoint (Lisp's
# ALPHANUMERICP is Unicode-aware; the byte port reads every non-ASCII
# codepoint as part of a word).

(import ../util)
(import ../term/width)
(import ../term/message :as msg)
(import ../ui/text)
(import ./theme)

(defn make-editor
  "An empty editor: WIDTH the wrap width, MAX-HEIGHT the cap on visible rows
  (0 = uncapped), PLACEHOLDER what the shell shows while it is empty,
  CHAR-LIMIT the byte budget (0 = unlimited)."
  [&named width max-height placeholder char-limit]
  @{:lines @[""] :row 0 :col 0 :width (or width 40) :max-height (or max-height 0)
    :offset 0 :placeholder (or placeholder "") :char-limit (or char-limit 0)
    :epoch 0 :value-memo nil :visual-memo nil :mark nil})

(defn- touch [e]
  (put e :epoch (inc (e :epoch)))
  (put e :mark nil)
  e)

(defn- set-lines [e start end rows]
  (def lines (e :lines))
  (put e :lines (array/concat (array/slice lines 0 start) rows (array/slice lines end)))
  e)

(defn frame-lines
  "TEXT split on newlines, keeping empty rows; one empty row for empty TEXT."
  [text]
  (def parts (string/split "\n" (or text "")))
  (if (empty? parts) @[""] parts))

(defn split-lines
  "TEXT split on newlines, nil for empty text."
  [text]
  (when (and (bytes? text) (pos? (length text))) (frame-lines text)))

(defn value
  "The whole text, lines joined by newlines.  Memoized on the edit epoch."
  [e]
  (def m (e :value-memo))
  (if (and m (= (m 0) (e :epoch)))
    (m 1)
    (let [v (string/join (e :lines) "\n")]
      (put e :value-memo [(e :epoch) v])
      v)))

(defn line-count "The number of logical lines." [e] (length (e :lines)))
(defn- current-line [e] ((e :lines) (e :row)))

(defn empty-editor? "Whether the buffer holds no text." [e] (= "" (value e)))
(defn no-draft? "Whether the buffer holds nothing worth keeping: no text, or only blanks." [e]
  (util/blank? (value e)))

(defn mark "The selection anchor [row col], or nil." [e] (e :mark))
(defn forget-mark "Drop the mark." [e] (put e :mark nil) e)

(defn selection
  "[start-row start-col end-row end-col] of the marked text, earlier end
  first, or nil while nothing (or nothing wide) is marked."
  [e]
  (when-let [m (e :mark)]
    (def [row col] m)
    (cond (or (< row (e :row)) (and (= row (e :row)) (< col (e :col)))) [row col (e :row) (e :col)]
          (or (> row (e :row)) (> col (e :col))) [(e :row) (e :col) row col])))

(defn selected-text
  "The marked text, its lines joined by newlines, or nil."
  [e]
  (when-let [[r1 c1 r2 c2] (selection e)]
    (def lines (e :lines))
    (if (= r1 r2)
      (string/slice (lines r1) c1 c2)
      (string/join [(string/slice (lines r1) c1) ;(array/slice lines (inc r1) r2)
                    (string/slice (lines r2) 0 c2)] "\n"))))

(defn select
  "Mark the text from FROM to TO, both [row col], the caret at TO."
  [e from to]
  (put e :mark [(from 0) (from 1)])
  (put e :row (to 0))
  (put e :col (to 1))
  e)

(defn delete-selection
  "Delete the marked text, the caret at its start.  True when any was marked."
  [e]
  (def s (selection e))
  (put e :mark nil)
  (when s
    (def [r1 c1 r2 c2] s)
    (set-lines e r1 (inc r2) @[(string (string/slice ((e :lines) r1) 0 c1) (string/slice ((e :lines) r2) c2))])
    (put e :row r1) (put e :col c1)
    (touch e)
    true))

(defn reset
  "Empty the buffer and home the caret."
  [e]
  (set-lines e 0 (length (e :lines)) @[""])
  (put e :row 0) (put e :col 0) (put e :offset 0)
  (touch e))

(def- paste-marker-peg
  (peg/compile ~(any (+ (/ (* ($) "[Paste #" (some :d) "]" (? " ") ($)) ,(fn [a b] [a b])) 1))))

(defn- marker-glue
  "The spaces inside LINE's `[Paste #N]' markers, as break-fragments' GLUED:
  a marker wraps whole, never `[Paste' on one row and `#N]' on the next."
  [line]
  (when (string/find "[Paste #" line)
    (tabseq [[a _] :in (or (peg/match paste-marker-peg line) [])] (+ a 6) true)))

(defn- out-of-marker
  "COL, or where it lands out of a `[Paste #N]' marker on LINE it sits
  strictly inside: the marker's start (DIR -1) or end (1).  A marker is
  one glyph: no motion or edit lands within it."
  [line col dir]
  (if-let [[a b] (find (fn [[a b]] (and (< a col) (< col b))) (or (peg/match paste-marker-peg line) []))]
    (if (neg? dir) a b)
    col))

(defn insert
  "Insert TEXT at the caret, the caret after it; a newline splits the line.
  Trimmed to the char limit (newlines excluded); marked text is replaced."
  [e text]
  (delete-selection e)
  # Typed inside a paste's marker, the text goes after it, the marker whole.
  (put e :col (out-of-marker (current-line e) (e :col) 1))
  (def text
    (if (pos? (e :char-limit))
      (let [used (sum (map length (e :lines)))
            room (max 0 (- (e :char-limit) used))]
        (util/clip-utf8 text room))
      text))
  (when (pos? (length text))
    (def row (e :row))
    (def current ((e :lines) row))
    (def tail (string/slice current (e :col)))
    (def parts (frame-lines text))
    (put parts 0 (string (string/slice current 0 (e :col)) (parts 0)))
    (def n (dec (length parts)))
    (put parts n (string (parts n) tail))
    (set-lines e row (inc row) parts)
    (put e :row (+ row n))
    (put e :col (- (length (parts n)) (length tail)))
    (touch e))
  e)

(defn- splice-text [e start end &opt text]
  (def line (current-line e))
  (put (e :lines) (e :row) (string (string/slice line 0 start) (or text "") (string/slice line end)))
  (touch e))

(defn- paste-marker-at
  "The [start end] of the `[Paste #N]' marker (its trailing space too) on
  the caret's line that BACKWARD (Backspace: the caret past its start, at
  most at its end) or forward (Delete: the caret at or past its start,
  before its end) would cut into, or nil."
  [e backward]
  (def col (e :col))
  (find (fn [[a b]] (if backward (and (> col a) (<= col b)) (and (>= col a) (< col b))))
        (or (peg/match paste-marker-peg (current-line e)) [])))

(defn delete-before
  "Delete the COUNT codepoints before the caret on its line."
  [e count]
  (def line (current-line e))
  (var start (e :col))
  (repeat count (when (pos? start) (set start (width/prev-boundary line start))))
  (when (< start (e :col))
    (splice-text e start (e :col))
    (put e :col start))
  e)

(defn cursor-end "Caret to the end of its line." [e]
  (put e :col (length (current-line e))) e)

(defn cursor-left "Caret one character left, wrapping to the previous line." [e]
  (cond (pos? (e :col)) (put e :col (out-of-marker (current-line e) (width/prev-boundary (current-line e) (e :col)) -1))
        (pos? (e :row)) (do (put e :row (dec (e :row))) (cursor-end e)))
  e)

(defn cursor-right "Caret one character right, wrapping to the next line." [e]
  (cond (< (e :col) (length (current-line e))) (put e :col (out-of-marker (current-line e) (width/next-boundary (current-line e) (e :col)) 1))
        (< (e :row) (dec (line-count e))) (do (put e :row (inc (e :row))) (put e :col 0)))
  e)

# ----------------------------------------------------------------------- words

(defn- word-byte? [b] (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (>= b 0x80)))

(defn prev-word-boundary
  "The start of the word at or before POS, skipping whitespace first."
  [line pos]
  (var i (min (max 0 pos) (length line)))
  (while (and (pos? i) (not (word-byte? (in line (dec i))))) (-- i))
  (if (zero? i) 0
    (do (while (and (pos? i) (word-byte? (in line (dec i)))) (-- i)) i)))

(defn next-word-boundary
  "The end of the word at or after POS, skipping what is no word first (as
  readline and the dialogs' fields move)."
  [line pos]
  (def n (length line))
  (var i (min (max 0 pos) n))
  (while (and (< i n) (not (word-byte? (in line i)))) (++ i))
  (while (and (< i n) (word-byte? (in line i))) (++ i))
  i)

(defn word
  "Caret to the previous word's start (DIRECTION -1) or the next word's
  (1); with DELETE, delete that span instead."
  [e direction &opt delete]
  (def col (e :col))
  (def line (current-line e))
  (def to (out-of-marker line (if (neg? direction) (prev-word-boundary line col) (next-word-boundary line col))
                         (if (neg? direction) -1 1)))
  (cond (not delete) (put e :col to)
        (not= to col) (do (splice-text e (min to col) (max to col)) (put e :col (min to col))))
  e)

(defn transpose-chars
  "Swap the codepoints around the caret (readline Ctrl+T)."
  [e]
  (def line (current-line e))
  (def len (length line))
  (def col (e :col))
  (when (and (pos? len) (pos? col))
    (def b (if (>= col len) (width/prev-boundary line len) col))
    (def a (width/prev-boundary line b))
    (when (< a b)
      (def c (if (>= col len) len (width/next-boundary line col)))
      (when (and (< b c) (or (< col len) (> b 0)))
        (splice-text e a c (string (string/slice line b c) (string/slice line a b)))
        (when (< col len) (put e :col c)))))
  e)

(defn case-word
  "Apply F (string -> string) to the word at or after the caret, the caret
  past it."
  [e f]
  (def line (current-line e))
  (def n (length line))
  (var start (min (e :col) n))
  (while (and (< start n) (not (word-byte? (in line start)))) (++ start))
  (when (< start n)
    (var end start)
    (while (and (< end n) (word-byte? (in line end))) (++ end))
    (splice-text e start end (f (string/slice line start end)))
    (put e :col end))
  e)

(defn capitalize "The first letter up, the rest down (ASCII)." [s]
  (if (empty? s) s (string (string/ascii-upper (string/slice s 0 1)) (string/ascii-lower (string/slice s 1)))))

# ------------------------------------------------------------------- visual rows

(defn- common-prefix "Bytes A and B share from their start." [a b]
  (def n (min (length a) (length b)))
  (var i 0)
  (while (and (< i n) (= (in a i) (in b i))) (++ i))
  i)

(defn drawn-text
  "LINE from byte START to END as its row draws it: a tab as the blanks to
  the next stop, counted from the row's start."
  [line start end]
  (text/expand-tabs (string/slice line start end) text/code-tab-stop))

(defn- drawn-width "Columns LINE takes from its row's START to END." [line start end]
  (theme/text-display-width (drawn-text line start end)))

(defn- wrap-line "LINE's fragments at W; FROM, the start of one to go on from." [line w &opt from]
  (theme/break-fragments line w w :from from :glued (marker-glue line) :literal true :tabs text/code-tab-stop))

(defn- line-fragments
  "LINE's wrap fragments at W, from E's per-row memo: the same line again
  is its fragments; an edited one keeps the fragments well before the edit
  and wraps on from there, so a key typed into a long draft does not wrap
  it all again."
  [e row line w]
  (unless (= w (get-in e [:fragment-memo :width])) (put e :fragment-memo @{:width w}))
  (def memo (e :fragment-memo))
  (def cached (get memo row))
  (def frags
    (cond
      (and cached (= (cached 0) line)) (cached 1)
      cached
      (let [old (cached 1)
            # The caret's column is where an edit at it began, or past it:
            # checked whole at C speed, else counted byte by byte.
            guess (min (if (= row (e :row)) (e :col) 0) (length (cached 0)) (length line))
            p (if (and (pos? guess) (= (string/slice (cached 0) 0 guess) (string/slice line 0 guess)))
                guess
                (common-prefix (cached 0) line))
            # A fragment's scan reads past its end by less than a row (4
            # bytes a column at most): one ending two such rows before the
            # edit stands as it was.
            safe (- p (* 8 w))
            kept (take-while |(<= ($ 1) safe) old)
            from (if (empty? kept) 0 ((last kept) 1))]
        (if (zero? from)
          (wrap-line line w)
          @[;kept ;(wrap-line line w from)]))
      (wrap-line line w)))
  (put memo row [line frags])
  frags)

(defn- visuals [e]
  (def w (max 1 (e :width)))
  (def m (e :visual-memo))
  (if (and m (= (m 0) (e :epoch)) (= (m 1) w))
    (m 2)
    (let [v @[]]
      (eachp [row line] (e :lines)
        (each [s en] (line-fragments e row line w) (array/push v [row s en])))
      (put e :visual-memo [(e :epoch) w v])
      v)))

(defn visual-rows "E's rows as wrapped: [row start end] each." [e] (visuals e))

(defn- cursor-visual [e vs]
  (def row (e :row))
  (def col (e :col))
  (or (find-index (fn [[r s en]] (and (= r row) (<= s col en))) vs) 0))

(defn- visual-step [e delta]
  (def vs (visuals e))
  (def current (cursor-visual e vs))
  (def target (+ current delta))
  (when (and (<= 0 target) (< target (length vs)))
    (def offset (- (e :col) ((vs current) 1)))
    (def [r s en] (vs target))
    (put e :row r)
    # The last place a caret can stand on at or before that offset.
    (def goal (min (+ s offset) en))
    (def line ((e :lines) r))
    (var col s)
    (while (and (< col goal) (<= (width/next-boundary line col) goal)) (set col (width/next-boundary line col)))
    (put e :col col)
    true))

(defn height
  "Rows the editor shows: the visual row count, at least one, capped."
  [e]
  (def rows (length (visuals e)))
  (def cap (e :max-height))
  (max 1 (if (pos? cap) (min rows cap) rows)))

(defn- settle
  "E's wrapped rows, its offset brought to the caret's.  A sliding view
  (:slide) of one row shows more than the caret's wrapped piece: that
  piece with the text of its line before it, as much as the width holds,
  so a short last piece never stands alone on a row of blanks."
  [e]
  (def vs (visuals e))
  (def h (height e))
  (def cursor (cursor-visual e vs))
  (var offset (e :offset))
  (cond (< cursor offset) (set offset cursor)
        (>= cursor (+ offset h)) (set offset (inc (- cursor h))))
  (def top (max 0 (min offset (max 0 (- (length vs) h)))))
  (put e :offset top)
  (def piece (get vs top))
  (if (and (e :slide) (= h 1) piece (pos? (piece 1)))
    (let [[r s en] piece
          line ((e :lines) r)
          w (max 1 (e :width))]
      (var from s)
      # A tab counts its whole stop here, the most it takes from any start.
      (defn most-width [a b] (+ (theme/text-display-width (string/slice line a b))
                                (* (dec text/code-tab-stop) (length (string/find-all "\t" (string/slice line a b))))))
      (var used (most-width s en))
      (var going true)
      (while (and going (pos? from))
        (def k (width/prev-boundary line from))
        (def cw (most-width k from))
        (if (<= (+ used cw) w) (do (+= used cw) (set from k)) (set going false)))
      # Nor does it open on the blank before a word: the … the row's mark
      # ends on stands right against the word.
      (while (and (< from s) (= 32 (in line from))) (++ from))
      (if (= from s) vs (put (array/slice vs) top [r from en])))
    vs))

(defn visible-lines
  "The visible rows as drawn, exactly `height` strings, blank past the
  content."
  [e]
  (def vs (settle e))
  (seq [i :range [0 (height e)] :let [vi (+ (e :offset) i)]]
    (if (< vi (length vs))
      (let [[r s en] (vs vi)] (drawn-text ((e :lines) r) s en))
      "")))

(defn visible-ranges
  "The visible rows as [line start end row], ROW the logical line's index,
  nil past the content."
  [e]
  (def vs (settle e))
  (seq [i :range [0 (height e)] :let [vi (+ (e :offset) i)]]
    (when (< vi (length vs))
      (let [[r s en] (vs vi)] [((e :lines) r) s en r]))))

(defn hidden-lines
  "[above below lines-above lines-below cut-above cut-below]: the rows, as
  wrapped, out of view above the visible ones and below them -- a long
  wrapped line counted by what it hides; the lines of the draft wholly
  out of view on each side; and whether the first visible row continues
  a line begun above it, and the last one's line goes on below it."
  [e]
  (def vs (settle e))
  (def top (e :offset))
  (def bottom (min (dec (length vs)) (+ top (height e) -1)))
  (if (neg? bottom)
    [0 0 0 0 false false]
    (let [[first-line first-start] (vs top)
          last-line ((vs bottom) 0)
          # Rows above that a sliding row shows after all are not out of view.
          shown-above (count (fn [[r s]] (and (= r first-line) (>= s first-start))) (array/slice vs 0 top))]
      [(- top shown-above) (- (length vs) 1 bottom)
       first-line (- (length (e :lines)) 1 last-line)
       (pos? first-start) (= last-line (get-in vs [(inc bottom) 0]))])))

(defn cursor-screen-position
  "The caret's cell within the visible rows as [x y], or nil when the caret
  row is not visible."
  [e]
  (def vs (settle e))
  (def vi (cursor-visual e vs))
  (def y (- vi (e :offset)))
  (when (and (<= 0 y) (< y (height e)) (< vi (length vs)))
    (def start ((vs vi) 1))
    (def line (current-line e))
    (def col (max start (min (e :col) (length line))))
    [(drawn-width line start col) y]))

(defn visible-marks
  "[[y first last] ...]: each visible row the mark covers, FIRST and LAST the
  display columns of its first and last marked cell, inclusive."
  [e]
  (when-let [[r1 c1 r2 c2] (selection e)]
    (def vs (settle e))
    (def out @[])
    (loop [y :range [0 (height e)] :let [vi (+ (e :offset) y)] :while (< vi (length vs))]
      (def [row start end] (vs vi))
      (def line ((e :lines) row))
      (def from (max start (if (= row r1) c1 0)))
      (def to (min end (if (= row r2) c2 (length line))))
      (when (and (<= r1 row r2) (< from to))
        (array/push out [y (drawn-width line start from) (dec (drawn-width line start to))])))
    out))

(defn position-at
  "[row col]: the place in the text the visible cell at column X of row Y
  stands on, clamped into the visible rows."
  [e x y]
  (def vs (settle e))
  (def vi (max 0 (min (dec (length vs)) (+ (e :offset) (max 0 (min y (dec (height e))))))))
  (def [row start end] (vs vi))
  (def line ((e :lines) row))
  (var col start) (var found nil)
  (while (and (< col end) (nil? found))
    (def next (+ col ((theme/char-width-at line col) 1)))
    (if (> (drawn-width line start next) x) (set found col) (set col next)))
  [row (or found end)])

(defn word-at
  "[from to] places of the word at PLACE [row col], or nil off a word."
  [e place]
  (def line ((e :lines) (place 0)))
  (def col (min (place 1) (length line)))
  (when (and (< col (length line)) (word-byte? (in line col)))
    (var end col)
    (while (and (< end (length line)) (word-byte? (in line end))) (++ end))
    [[(place 0) (prev-word-boundary line (width/next-boundary line col))] [(place 0) end]]))

# --------------------------------------------------------------------------- keys

(defn handle-key
  "Apply the key press MSG: arrows and Home/End, the readline motion, kill
  and word chords, Backspace/Delete, Enter (and Ctrl+M / Ctrl+J) as a
  newline, plain characters as text.  Shift with a motion marks as it moves.
  A ctrl or alt chord the table does not name never types its letter.
  Answers true when the text changed."
  [e m]
  (def before (e :epoch))
  (when (msg/is? m :key)
    (def key (m :code))
    (def md (or (m :mod) 0))
    (def ctrl (msg/mod-contains md msg/mod-ctrl))
    (def alt (msg/mod-contains md msg/mod-alt))
    (def shift (msg/mod-contains md msg/mod-shift))
    (def marked (selection e))
    (defn chord [c] (= key c))
    (def motion? (index-of key [:left :right :up :down :home :end]))
    (cond (and shift motion?)
          (unless (e :mark) (put e :mark [(e :row) (e :col)]))
          (or (not marked)
              (index-of key [:up :down :home :end])
              (and (index-of key [:left :right]) (or ctrl alt))
              (and ctrl (or (chord "a") (chord "e") (chord "b") (chord "f")))
              (and alt (or (chord "b") (chord "f"))))
          (put e :mark nil))
    (cond
      (and (e :mark) (not shift) (index-of key [:left :right]))
      (let [[r1 c1 r2 c2] (or (selection e) [(e :row) (e :col) (e :row) (e :col)])]
        (if (= key :left) (do (put e :row r1) (put e :col c1)) (do (put e :row r2) (put e :col c2)))
        (put e :mark nil))
      (and marked (or (index-of key [:backspace :delete]) (and ctrl (or (chord "d") (chord "w")))
                      (and alt (chord "d"))))
      (delete-selection e)
      (or (and (or ctrl alt) (= key :left)) (and alt (chord "b"))) (word e -1)
      (or (and (or ctrl alt) (= key :right)) (and alt (chord "f"))) (word e 1)
      (= key :up) (visual-step e -1)
      (= key :down) (visual-step e 1)
      (or (= key :left) (and ctrl (chord "b"))) (cursor-left e)
      (or (= key :right) (and ctrl (chord "f"))) (cursor-right e)
      (and ctrl (= key :home)) (do (put e :row 0) (put e :col 0))
      (and ctrl (= key :end)) (do (put e :row (dec (line-count e))) (cursor-end e))
      (or (and ctrl (chord "w")) (and (or ctrl alt) (= key :backspace))) (word e -1 true)
      (or (and alt (chord "d")) (and (or ctrl alt) (= key :delete))) (word e 1 true)
      (and ctrl (chord "t")) (transpose-chars e)
      (and alt (chord "c")) (case-word e capitalize)
      (and alt (chord "l")) (case-word e string/ascii-lower)
      (and alt (chord "u")) (case-word e string/ascii-upper)
      (or (= key :home) (and ctrl (chord "a"))) (put e :col 0)
      (or (= key :end) (and ctrl (chord "e"))) (cursor-end e)
      # A paste's marker goes whole: cut, it would send its literal text and
      # none of the paste.
      (and (index-of key [:backspace :delete]) (not ctrl) (not alt)
           (paste-marker-at e (= key :backspace)))
      (let [[a b] (paste-marker-at e (= key :backspace))]
        (splice-text e a b)
        (put e :col a))
      (or (= key :delete) (and ctrl (chord "d"))
          (and (= key :backspace) (or (pos? (e :col)) (pos? (e :row))) (cursor-left e)))
      (cond (< (e :col) (length (current-line e)))
            (splice-text e (e :col) (width/next-boundary (current-line e) (e :col)))
            (< (e :row) (dec (line-count e)))
            (do (set-lines e (e :row) (+ (e :row) 2)
                           @[(string ((e :lines) (e :row)) ((e :lines) (inc (e :row))))])
              (touch e)))
      (or (= key :enter) (and ctrl (or (chord "m") (chord "j")))) (insert e "\n")
      (and ctrl (chord "k"))
      (let [end (length (current-line e))] (when (< (e :col) end) (splice-text e (e :col) end)))
      (and ctrl (chord "u"))
      (cond (pos? (e :col)) (do (splice-text e 0 (e :col)) (put e :col 0))
            (and (zero? (length (current-line e))) (> (line-count e) 1))
            (do (set-lines e (e :row) (inc (e :row)) @[])
              (when (pos? (e :row)) (put e :row (dec (e :row))) (cursor-end e))
              (touch e)))
      (and (string? key) (not ctrl) (not alt))
      (insert e (let [t (m :text)] (if (and t (pos? (length t))) t key)))))
  (not= before (e :epoch)))
