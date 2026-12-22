# screen.janet -- the screen as cells, and the diff that paints it.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/screen.lisp (derived from cl-tuition's cells.lisp).  A
# cell is one terminal column: its character, the columns it paints (0 for
# the trailing half of a wide glyph, 2 for its leading half), its SGR
# foreground and background as the parameter strings the terminal will be
# sent ("38;2;R;G;B", "31", nil for default), an attribute bitmask, and the
# OSC 8 link it sits in.  A screen buffer is a row-major grid of them, kept
# here as parallel arrays (one per field) so a frame allocates no cell
# objects.  `paint-rows` lays row strings into a buffer at a position, over
# what is already there; `parse-styled-string` is that into a blanked
# buffer; `render-diff` writes the minimal escape bytes that turn the
# previous buffer into the new one.

(import ../util)
(import ./width)

# --- attributes ------------------------------------------------------------

(def attr-bold 1)
(def attr-italic 2)
(def attr-underline 4)
(def attr-blink 8)
(def attr-reverse 16)
(def attr-strikethrough 32)
(def attr-faint 64)

(def sgr-attributes
  "Each SGR attribute parameter with its text and the attribute bit it sets,
  in parameter order.  The parameter twenty above one clears its bit again."
  [[1 "1" attr-bold] [2 "2" attr-faint] [3 "3" attr-italic]
   [4 "4" attr-underline] [5 "5" attr-blink] [7 "7" attr-reverse]
   [9 "9" attr-strikethrough]])

(defn- attr-bit [v] (when-let [row (find |(= v (in $ 0)) sgr-attributes)] (in row 2)))

# --- the screen buffer -----------------------------------------------------

(defn- blank! [buf i]
  (put (buf :ch) i " ") (put (buf :w) i 1) (put (buf :fg) i nil)
  (put (buf :bg) i nil) (put (buf :attrs) i 0) (put (buf :link) i nil))

(defn make-buffer
  "A WIDTH x HEIGHT grid of blank cells."
  [width height]
  (def n (* width height))
  (def buf @{:width width :height height
             :ch (array/new-filled n " ") :w (array/new-filled n 1)
             :fg (array/new-filled n nil) :bg (array/new-filled n nil)
             :attrs (array/new-filled n 0) :link (array/new-filled n nil)})
  buf)

(defn reusable-buffer
  "BUFFER when it is a WIDTH x HEIGHT buffer, blanked; a fresh one otherwise."
  [buffer width height]
  (if (and buffer (= (buffer :width) width) (= (buffer :height) height))
    (do (for i 0 (* width height) (blank! buffer i)) buffer)
    (make-buffer width height)))

(defn cell
  "The cell at column X, row Y as a struct {:char :width :fg :bg :attrs :link}."
  [buf x y]
  (def i (+ (* y (buf :width)) x))
  {:char (in (buf :ch) i) :width (in (buf :w) i) :fg (in (buf :fg) i)
   :bg (in (buf :bg) i) :attrs (in (buf :attrs) i) :link (in (buf :link) i)})

(defn- same-cell? [a ai b bi]
  (and (= (in (a :ch) ai) (in (b :ch) bi)) (= (in (a :w) ai) (in (b :w) bi))
       (= (in (a :fg) ai) (in (b :fg) bi)) (= (in (a :bg) ai) (in (b :bg) bi))
       (= (in (a :attrs) ai) (in (b :attrs) bi)) (= (in (a :link) ai) (in (b :link) bi))))

(defn row-text
  "The characters row Y of BUFFER paints, trailing-half cells skipped."
  [buf y]
  (def out @"")
  (for x 0 (buf :width)
    (def i (+ (* y (buf :width)) x))
    (when (pos? (in (buf :w) i)) (buffer/push out (in (buf :ch) i))))
  (string out))

(defn set-cell!
  "Set every field of the cell at index I."
  [buf i ch w fg bg attrs link]
  (put (buf :ch) i ch) (put (buf :w) i w) (put (buf :fg) i fg)
  (put (buf :bg) i bg) (put (buf :attrs) i attrs) (put (buf :link) i link))

(defn unseat [buf x y]
  "Make the cell at X, Y stand alone before it is painted over: the other
  half of a wide glyph it belongs to becomes a blank in that glyph's style."
  (def w (buf :width))
  (def i (+ (* y w) x))
  (case (in (buf :w) i)
    0 (when (pos? x)
        (when (= 2 (in (buf :w) (dec i)))
          (put (buf :ch) (dec i) " ") (put (buf :w) (dec i) 1)))
    2 (when (< (inc x) w)
        (when (zero? (in (buf :w) (inc i)))
          (put (buf :ch) (inc i) " ") (put (buf :w) (inc i) 1)))))

(def- cell-bytes
  "The most bytes one cell sends: more than any emoji has, and an end to
  marks heaped on one letter."
  64)

(defn- sgr-extended [v mode a b c]
  (if (= mode 5) (string v ";5;" a) (string v ";2;" a ";" b ";" c)))

(defn paint-rows
  "Lay ROWS, row strings, into BUFFER over what it holds, the first at
  column X of row Y and each on the screen row below: SGR sequences set the
  style the following cells carry, OSC 8 sets the link, every other escape
  is skipped at zero width, a tab is one space, a wide glyph two cells (the
  second blank at width 0), a mark with no letter under it and any other
  zero-width glyph dropped.  A painted cell with no background of
  its own keeps the one under it.  A row stops at WIDTH columns from X (the
  buffer's right edge by default); with WRAP it goes on at column X of the
  next screen row instead.  Returns BUFFER."
  [buffer rows &named x y width wrap]
  (def height (buffer :height))
  (def bw (buffer :width))
  (def left (or x 0))
  (var cx left)
  (var cy (or y 0))
  (def right (min bw (+ left (or width bw))))
  (var fg nil) (var bg nil) (var attrs 0) (var link nil)
  (defn put-glyph [ch cw]
    (unseat buffer cx cy)
    (when (= cw 2) (unseat buffer (inc cx) cy))
    (def i (+ (* cy bw) cx))
    (set-cell! buffer i ch cw fg (or bg (in (buffer :bg) i)) attrs link)
    (when (= cw 2)
      (def j (inc i))
      (set-cell! buffer j " " 0 fg (or bg (in (buffer :bg) j)) attrs link))
    (+= cx cw))
  (defn sgr [params]
    (var p 0)
    (def count (length params))
    (while (< p count)
      (def v (in params p))
      (cond
        (= v 0) (do (set fg nil) (set bg nil) (set attrs 0))
        (= v 21) (set attrs (bor attrs attr-underline))
        (= v 22) (set attrs (band attrs (bnot (bor attr-bold attr-faint))))
        (attr-bit v) (set attrs (bor attrs (attr-bit v)))
        (attr-bit (- v 20)) (set attrs (band attrs (bnot (attr-bit (- v 20)))))
        (or (<= 30 v 37) (<= 90 v 97)) (set fg (string v))
        (= v 39) (set fg nil)
        (or (<= 40 v 47) (<= 100 v 107)) (set bg (string v))
        (= v 49) (set bg nil)
        (or (= v 38) (= v 48))
        (let [span (and (< (inc p) count) (case (in params (inc p)) 5 2 2 4))]
          (when (and span (< (+ p span) count))
            (def value (sgr-extended v (in params (inc p)) (in params (+ p 2))
                                     (if (= span 4) (in params (+ p 3)) 0)
                                     (if (= span 4) (in params (+ p 4)) 0)))
            (if (= v 38) (set fg value) (set bg value))
            (+= p span))))
      (++ p)))
  (each s rows
    (when (>= cy height) (break))
    (def len (length s))
    (var i 0)
    (while (< i len)
      (def b (in s i))
      (if (= b 27)
        (do
          (++ i)
          (when (< i len)
            (def nx (in s i))
            (++ i)
            (cond
              (= nx (chr "["))
              (do
                (def params @[0])
                (while (< i len)
                  (def c (in s i))
                  (++ i)
                  (cond
                    (<= 48 c 57) (put params (dec (length params)) (+ (* 10 (last params)) (- c 48)))
                    (or (= c 59) (= c 58)) (if (< (length params) 16) (array/push params 0) (put params 15 0))
                    (<= 0x40 c 0x7E) (do (when (= c (chr "m")) (sgr params)) (break)))))
              (= nx (chr "]"))
              (do
                (def bel (string/find "\x07" s i))
                (def st (string/find "\e\\" s i))
                (def end (if (and bel st) (min bel st) (or bel st)))
                (def body (string/slice s i (or end len)))
                (set i (if end (+ end (if (= end bel) 1 2)) len))
                (when (string/has-prefix? "8;" body)
                  (def p2 (string/find ";" body 2))
                  (set link (when (and p2 (< (inc p2) (length body))) (string/slice body (inc p2)))))))))
        # A flag, an emoji with its skin tone and the emoji joined to it, or
        # a letter with its marks, is one glyph written in one go (term/width
        # glyph-at).
        (let [[cw n] (width/glyph-at s i)]
          (def glyph (string/slice s i (+ i n)))
          (def ch (cond (= b 9) " " (<= n cell-bytes) glyph (util/clip-utf8 glyph cell-bytes)))
          (+= i n)
          (unless (zero? cw)
            (when (> (+ cx cw) right)
              (if wrap (do (++ cy) (set cx left)) (set cx right)))
            (when (and (< cy height) (<= (+ cx cw) right))
              (put-glyph ch cw))))))
    (++ cy)
    (set cx left))
  buffer)

(defn parse-styled-string
  "Lay ROWS out into a blank WIDTH x HEIGHT buffer, each row on its own
  screen row and a row that overflows WIDTH wrapping onto the next.  BUFFER,
  when given and of the right size, is blanked and reused."
  [rows width height &named buffer]
  (paint-rows (reusable-buffer buffer width height) rows :wrap true))

# --- the diff painter ------------------------------------------------------

(defn- digits [n] (length (string n)))

(defn- step-length [n] (if (= n 1) 3 (+ 3 (digits n))))

(defn- write-step [out n final]
  (if (= n 1) (buffer/push out "\e[" final) (buffer/push out "\e[" (string n) final)))

(defn move-cursor
  "Write to OUT the shortest motion that takes the cursor from FROM-X,
  FROM-Y to X, Y (zero-based), and answer whether its column is then known
  for certain.  FROM-Y nil is a cursor whose place is not known: only an
  absolute move brings it home.  SURE false is a column taken on trust
  (after a glyph the terminal may draw wider or narrower than its table):
  no step builds on it, a carriage return or an absolute move does, so a
  width that differs stays the one glyph's."
  [out from-x from-y x y &opt sure]
  (default sure true)
  (def known (and from-x from-y))
  (def dx (and known (- x from-x)))
  (def dy (and known (- y from-y)))
  (def column (cond (not known) nil
                    (zero? dx) :stay
                    (zero? x) :return
                    (< -4 dx 0) :back
                    :step))
  (def relative (and known (or sure (= column :return))
                     (+ (case column :stay 0 :return 1 :back (- dx) :step (step-length (math/abs dx)))
                        (if (zero? dy) 0 (step-length (math/abs dy))))))
  (def absolute (cond (not= x 0) (+ 4 (digits (inc y)) (digits (inc x)))
                      (not= y 0) (+ 3 (digits (inc y)))
                      3))
  (if (and relative (< relative absolute))
    (do
      (unless (zero? dy) (write-step out (math/abs dy) (if (pos? dy) "B" "A")))
      (case column
        :return (buffer/push out "\r")
        :back (for _ 0 (- dx) (buffer/push out "\b"))
        :step (write-step out (math/abs dx) (if (pos? dx) "C" "D")))
      (or sure (= column :return)))
    (do
      (cond (not= x 0) (buffer/push out "\e[" (string (inc y)) ";" (string (inc x)) "H")
            (not= y 0) (buffer/push out "\e[" (string (inc y)) "H")
            (buffer/push out "\e[H"))
      true)))

(defn unsure-width?
  "Whether terminals disagree on how wide codepoint CP draws: emoji, their
  modifiers, joiners and selectors, the symbols that may take an emoji's
  face, a mark with a column of its own (width/spacing-mark?).  Box drawing, arrows, CJK and letters every terminal agrees on."
  [cp]
  (or (>= cp 0x1F000) (<= 0x2600 cp 0x27BF) (<= 0xFE00 cp 0xFE0F)
      (= cp 0x200D) (= cp 0x20E3) (<= 0x2B00 cp 0x2BFF) (width/spacing-mark? cp)))

(defn- spacing-marks-in
  "The columns of BUF's row Y that a spacing mark has for its own."
  [buf y]
  (def w (buf :width))
  (seq [x :range [0 w]
        :let [ch (in (buf :ch) (+ (* y w) x))]
        :when (and (> (length ch) 2) (width/spacing-mark? (first (width/decode ch 0))))]
    x))

(defn render-diff
  "Write to OUT the escape bytes that turn buffer OLD (nil for a full paint)
  into buffer NEW: only changed cells, with the shortest cursor motion
  between them, an SGR only when the style changes, OSC 8 opened and closed
  around linked cells, and the style reset at the end.  A changed row that
  holds spacing marks, or did, is written whole, their columns blanked
  first: a terminal that gives such a mark no column draws it on the letter
  before and leaves its column as it was.  The cursor starts at CURSOR-X,
  CURSOR-Y (the home unless told; nil where its place is not known).  Returns [x y], where the paint leaves the cursor, both nil unless
  that is certain."
  [old new out &named cursor-x cursor-y unknown-start]
  (def w (new :width))
  (def h (new :height))
  (var cur-x (if unknown-start nil (or cursor-x 0)))
  (var cur-y (if unknown-start nil (or cursor-y 0)))
  (var sure true)
  (var wrote false)
  (var fg nil) (var bg nil) (var attrs 0) (var link nil)
  (defn paint-cell [x y ch]
    (def i (+ (* y w) x))
    (def cw (in (new :w) i))
    (set sure (move-cursor out cur-x cur-y x y sure))
    (set cur-x x) (set cur-y y)
    (def cfg (in (new :fg) i))
    (def cbg (in (new :bg) i))
    (def cattrs (in (new :attrs) i))
    (when (or (not= cfg fg) (not= cbg bg) (not= cattrs attrs))
      (buffer/push out "\e[0")
      (each [_ text bit] sgr-attributes
        (when (not= 0 (band cattrs bit)) (buffer/push out ";" text)))
      (when cfg (buffer/push out ";" cfg))
      (when cbg (buffer/push out ";" cbg))
      (buffer/push out "m")
      (set fg cfg) (set bg cbg) (set attrs cattrs))
    (def clink (in (new :link) i))
    (unless (= clink link)
      (buffer/push out "\e]8;;" (or clink "") "\e\\")
      (set link clink))
    (unless (zero? cw)
      (buffer/push out ch)
      (when (unsure-width? (first (width/decode ch 0))) (set sure false)))
    (+= cur-x (max 1 cw))
    (when (>= cur-x w) (set cur-x nil) (set cur-y nil))
    (set wrote true))
  (def [ow oh] (if old [(old :width) (old :height)] [0 0]))
  (for y 0 h
    (var x 0)
    (var seen false)
    (var whole false)
    (while (< x w)
      (def i (+ (* y w) x))
      (def changed (or whole (>= y oh) (>= x ow) (not (same-cell? old (+ (* y ow) x) new i))))
      (def marks (when (and changed (not seen)) (set seen true) (spacing-marks-in new y)))
      (if (and marks (not (and (empty? marks) (or (>= y oh) (empty? (spacing-marks-in old y))))))
        (do (each m marks (paint-cell m y " "))
          (set whole true)
          (set x 0))
        (do (when changed (paint-cell x y (in (new :ch) i)))
          (+= x (max 1 (in (new :w) i)))))))
  (when (and wrote (or fg bg (not= attrs 0))) (buffer/push out "\e[0m"))
  (when (and wrote link) (buffer/push out "\e]8;;\e\\"))
  (if sure [cur-x cur-y] [nil nil]))
