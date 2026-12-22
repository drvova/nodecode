# canvas.janet -- a grid of cells to draw on, its rows out, and passes over a
# screen buffer.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A canvas is a
# WIDTH x HEIGHT grid of cells, each a character and an ink: whatever the
# renderer of its rows takes (a style struct from ui/style by default; nil
# is no style).  A wide glyph takes two cells, the second holding nil; a
# glyph painted over half of one blanks its other half.  Text goes through
# ui/text, so it is measured as it paints and its controls are pictured.
# Every draw is clipped to the canvas and, while one is set, to its clip
# rectangle (`with-clip`).  `rows` turns the canvas into row strings, each
# run of one ink styled once; `blit` lays them onto a term/screen buffer.
#
#   (make w h)                          a blank canvas
#   (fill c x y w h ink)                blank cells in INK
#   (write c x y text ink &opt end)     TEXT from X, stopping before END
#   (hline c x y w ink &opt glyph) (vline c x y h ink &opt glyph)
#   (box c x y w h &named kind ink title title-ink fill)
#                                       a border, :rounded :square :heavy
#                                       :double or :ascii, the title in it
#   (with-clip c [x y w h] f)           F's draws clipped to the rectangle
#   (rows c &named paint profile)       row strings
#   (blit c buf x y &named profile)     the rows laid onto a screen buffer
#   (spans-outside bw bh [x y w h])     [row first last] spans of the cells
#                                       of a BW x BH screen outside a rect
#   (wash buf spans &named fg bg attrs) recolour a screen buffer's cells

(import ../term/width)
(import ../term/screen)
(import ./text)
(import ./style)

(defn make "A WIDTH x HEIGHT canvas of blank cells." [width height]
  @{:width width :height height
    :chars (seq [_ :range [0 height]] (array/new-filled width " "))
    :inks (seq [_ :range [0 height]] (array/new-filled width nil))})

(defn- bounds
  "[x0 y0 x1 y1]: where a draw may land, the canvas cut to its clip."
  [canvas]
  (def w (canvas :width))
  (def h (canvas :height))
  (if-let [[cx cy cw ch] (canvas :clip)]
    [(max 0 cx) (max 0 cy) (min w (+ cx cw)) (min h (+ cy ch))]
    [0 0 w h]))

(defn- unseat [canvas x y]
  (def chars ((canvas :chars) y))
  (def ch (chars x))
  (cond (and (nil? ch) (pos? x)) (put chars (dec x) " ")
        (and (string? ch) (= 2 (text/display-width ch)) (< (inc x) (canvas :width)))
        (put chars (inc x) " ")))

(defn fill "Blank W x H cells from X, Y in INK." [canvas x y w h ink]
  (def [x0 y0 x1 y1] (bounds canvas))
  (for row (max y0 y) (min y1 (+ y h))
    (for col (max x0 x) (min x1 (+ x w))
      (unseat canvas col row)
      (put ((canvas :chars) row) col " ")
      (put ((canvas :inks) row) col ink))))

(defn write
  "TEXT in INK from column X of row Y, stopping at the first glyph that would
  pass END (the right edge by default).  The column after the last painted."
  [canvas x y text ink &opt end]
  (def [x0 y0 x1 y1] (bounds canvas))
  (def end (min (or end x1) x1))
  (var x x)
  (var stop false)
  (each ch (width/glyphs (text/display-text (string text)))
    (unless stop
      (def w (text/display-width ch))
      (if (> (+ x w) end)
        (set stop true)
        (when (pos? w)
          (when (and (<= x0 x) (<= y0 y) (< y y1))
            (unseat canvas x y)
            (put ((canvas :chars) y) x ch)
            (put ((canvas :inks) y) x ink)
            (when (= w 2)
              (unseat canvas (inc x) y)
              (put ((canvas :chars) y) (inc x) nil)
              (put ((canvas :inks) y) (inc x) ink)))
          (+= x w)))))
  x)

(defn hline "GLYPH (─ by default) along W cells from X on row Y." [canvas x y w ink &opt glyph]
  (write canvas x y (string/repeat (or glyph "─") (max 0 w)) ink (+ x w)))

(defn vline "GLYPH (│ by default) down H cells from row Y in column X." [canvas x y h ink &opt glyph]
  (for r y (+ y (max 0 h)) (write canvas x r (or glyph "│") ink (inc x))))

(def- fill-rect fill)

(def borders
  "Border glyphs by kind: [top-left top-right bottom-left bottom-right
  horizontal vertical]."
  {:rounded ["╭" "╮" "╰" "╯" "─" "│"]
   :square ["┌" "┐" "└" "┘" "─" "│"]
   :heavy ["┏" "┓" "┗" "┛" "━" "┃"]
   :double ["╔" "╗" "╚" "╝" "═" "║"]
   :ascii ["+" "+" "+" "+" "-" "|"]})

(defn box
  "A border of KIND (:rounded by default) around the W x H rectangle from X,
  Y in INK, TITLE set into its top edge in TITLE-INK; FILL, when given, the
  ink its inside is blanked in.  Nothing under 2 x 2."
  [canvas x y w h &named kind ink title title-ink fill]
  (when (and (>= w 2) (>= h 2))
    (def [tl tr bl br hz vt] (or (borders (or kind :rounded)) (error (string "no border kind " kind))))
    (when fill (fill-rect canvas (inc x) (inc y) (- w 2) (- h 2) fill))
    (write canvas x y tl ink)
    (hline canvas (inc x) y (- w 2) ink hz)
    (write canvas (+ x w -1) y tr ink)
    (vline canvas x (inc y) (- h 2) ink vt)
    (vline canvas (+ x w -1) (inc y) (- h 2) ink vt)
    (write canvas x (+ y h -1) bl ink)
    (hline canvas (inc x) (+ y h -1) (- w 2) ink hz)
    (write canvas (+ x w -1) (+ y h -1) br ink)
    (when (and title (> w 4))
      (write canvas (+ x 2) y (text/clip (string " " title " ") (- w 4)) (or title-ink ink) (+ x w -2)))))

(defn with-clip
  "Call F with CANVAS's draws clipped to RECT [x y w h] (within any clip
  already set); F's answer."
  [canvas rect f]
  (def was (canvas :clip))
  (def [x y w h] rect)
  (def clip (if was
              (let [[a b c d] was
                    nx (max x a) ny (max y b)]
                [nx ny (max 0 (- (min (+ x w) (+ a c)) nx)) (max 0 (- (min (+ y h) (+ b d)) ny))])
              rect))
  (put canvas :clip clip)
  (defer (put canvas :clip was) (f)))

(defn rows
  "CANVAS as row strings, each run of one ink painted once by PAINT (fn
  [text ink] -> string), by default ui/style's `styled` under PROFILE with
  the ink as the style (an ink that is no style paints plain)."
  [canvas &named paint profile]
  (def paint (or paint (fn [t ink] (style/styled t (if (dictionary? ink) ink nil) profile))))
  (seq [row :range [0 (canvas :height)]]
    (def out @"")
    (def run @"")
    (var ink :none)
    (defn flush []
      (when (pos? (length run))
        (buffer/push out (paint (string run) ink))
        (buffer/clear run)))
    (for col 0 (canvas :width)
      (def ch (((canvas :chars) row) col))
      (when ch
        (def i (((canvas :inks) row) col))
        (unless (= ink i) (flush) (set ink i))
        (buffer/push run ch)))
    (flush)
    (string out)))

(defn blit
  "Lay CANVAS onto screen buffer BUF (term/screen) with its top left at X, Y,
  through its rows; BUF."
  [canvas buf x y &named paint profile]
  (screen/paint-rows buf (rows canvas :paint paint :profile profile) :x x :y y :width (canvas :width)))

# ------------------------------------------------------------ screen passes

(defn spans-outside
  "The cells of a BW x BH screen outside RECT [x y w h], as [row first last]
  spans (LAST inclusive)."
  [bw bh rect]
  (def [x y w h] rect)
  (def out @[])
  (for row 0 bh
    (if (and (<= y row) (< row (+ y h)))
      (do (when (pos? x) (array/push out [row 0 (min (dec bw) (dec x))]))
        (when (< (+ x w) bw) (array/push out [row (max 0 (+ x w)) (dec bw)])))
      (array/push out [row 0 (dec bw)])))
  out)

(defn wash
  "Recolour the cells SPANS ([row first last] each, LAST inclusive) cover
  in screen buffer BUF: FG (fn [fg bg] -> fg) gives a cell its foreground
  from its own SGR colours, BG (fn [bg] -> bg) its background, ATTRS (fn
  [attrs] -> attrs) its attribute bits.  Each answer is computed once per
  distinct input.  BUF."
  [buf spans &named fg bg attrs]
  (def width (buf :width))
  (def fgs @{})
  (def bgs @{})
  (each [row first last] spans
    (when (< -1 row (buf :height))
      (for col (max 0 first) (min width (inc last))
        (def i (+ (* row width) col))
        (def f (in (buf :fg) i))
        (def b (in (buf :bg) i))
        (when fg
          (def k [f b])
          (put (buf :fg) i (if-let [[v] (fgs k)] v (let [v (fg f b)] (put fgs k [v]) v))))
        (when bg
          (def k (or b :none))
          (put (buf :bg) i (if-let [[v] (bgs k)] v (let [v (bg b)] (put bgs k [v]) v))))
        (when attrs (put (buf :attrs) i (attrs (in (buf :attrs) i)))))))
  buf)
