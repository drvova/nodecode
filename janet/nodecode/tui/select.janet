# select.janet -- marking the transcript's words: the pointer's mark held
# on transcript points, the double-click word, the drag's edge scroll, the
# selection wash, the copy's text, and the keyboard selection (Ctrl+Y).
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/mouse.lisp's transcript lane (transcript-lane, word-span-at,
# selection-rows-text, line-joint, the drag edge, selection-overlay) and its
# keyboard selection (select-state ... select-key-segs).
#
# A mark on the transcript is held on transcript points, [LINE COLUMN]: the
# band's content index and the display column in the lane, so it stays on
# the words it marked while the window scrolls under it.  The lane is the
# band's rows between the inset and the scroll gutter; the header, composer
# and panels keep the frame-cell mark mouse.janet lays.  The copy reads
# each row's words from the line it was cut from (its facts' :source): no
# gutter, no clock, a wrapped line whole, a tab a tab.  Content
# indices are the projection's: a projection that inserts rows above a
# standing mark moves what it covers, where upstream's points carry their
# owner rows.

(import ../util)
(import ./theme)
(import ./model :as m)
(import ./transcript/layout :as lay)
(import ../ui/style)
(import ../ui/canvas :as ui-canvas)
(import ../ui/field)
(import ../ui/hints)
(import ../term/screen)

(def double-click-ms "How soon a second press on the same cell marks its word." 400)
(def drag-scroll-period-ms "How often a drag held past the band's edge scrolls it." 50)
(def selection-overlay-alpha "Opacity (percent) of the selection wash." 35)

(defn now-ms [] (math/floor (* 1000 (os/clock :monotonic))))

(defn transcript-lane
  "[TOP BOTTOM LEFT RIGHT], the frame cells (0-based, inclusive) of the
  transcript's words: the band's rows, inside the inset and the gutter."
  [model]
  (def w (model :band))
  (def band-top (m/band-top model))
  [band-top (+ band-top (w :height) -1) 2 (+ 2 (m/transcript-text-width (model :term-width)) -1)])

(defn line-text
  "Transcript LINE's words as a copy reads them: the gutter's marks and a
  message's clock blanked, so its display columns are the lane's.  Empty
  past the content."
  [model line]
  (if-let [e (m/band-window-row (model :band) line)]
    (lay/without-line-clock (lay/without-gutter-marks (e 1)) (e 3))
    ""))

(defn line-text-with-clock
  "Transcript LINE's words with the gutter's marks blanked and a message's
  clock kept: what a pointer resting on the clock stands over."
  [model line]
  (if-let [e (m/band-window-row (model :band) line)]
    (lay/without-gutter-marks (e 1))
    ""))

(defn plain-column-index
  "The byte index in TEXT at display COLUMN (a wide glyph claims both cells)."
  [text column]
  (var acc 0) (var i 0) (var found nil)
  (while (and (nil? found) (< i (length text)))
    (if (>= acc column) (set found i)
      (let [[w n] (theme/char-width-at text i)] (+= acc w) (+= i n))))
  (or found (length text)))

(defn- glyph-column
  "The first column of the glyph COLUMN falls in; COLUMN itself past TEXT."
  [text column]
  (def before (theme/take-display-prefix text column))
  (if (= (length before) (length text)) column (theme/text-display-width before)))

(defn- column-of "The first column of the glyph of TEXT byte INDEX is in." [text index]
  (var column 0) (var i 0)
  (while (and (< i (length text))
              (let [[w n] (theme/char-width-at text i)] (when (<= (+ i n) index) (+= column w) (+= i n)))))
  column)

(defn word-byte? "Whether byte C belongs to a word: ASCII alphanumerics, _, and every non-ASCII byte." [c]
  (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (= c 95) (>= c 128)))

(defn word-span-at
  "[START END) byte indices of the word around INDEX in TEXT, or nil on a
  separator or past the end."
  [text index]
  (when (and (int? index) (<= 0 index) (< index (length text)) (word-byte? (text index)))
    (var s index) (var e index)
    (while (and (pos? s) (word-byte? (text (dec s)))) (-- s))
    (while (and (< e (length text)) (word-byte? (text e))) (++ e))
    [s e]))

(defn line-band-row
  "The band row (0-based) transcript LINE is painted on, or nil."
  [model line]
  (def w (model :band))
  (var r nil)
  (loop [row :range [0 (w :height)] :until r]
    (when (= line (m/band-window-row-index w row)) (set r row)))
  r)

(defn- shown-runs
  "What band W shows as runs [TOP BOTTOM FIRST LAST], band rows and the
  content lines on them, no line between two of a run's left out: a pinned
  prompt over rows it hides is a run apart from the one that scrolls, the
  last."
  [w]
  (def runs @[])
  (var r 0)
  (each piece (m/band-window-pieces w)
    (def [start n] (if (and (indexed? piece) (number? (first piece))) piece [nil 1]))
    (when start
      (def above (last runs))
      (def end [(+ r n -1) (+ start n -1)])
      (if (and above (m/band-rows-all? w m/blank-band-row? (inc (above 3)) start))
        (do (put above 1 (end 0)) (put above 3 (end 1)))
        (array/push runs @[r (end 0) start (end 1)])))
    (+= r n))
  runs)

(defn apart?
  "Whether LINE is one of a pinned prompt's shown over rows it hides.  A mark
  begun there (its :apart) stays in it, and one begun under it stays under
  it: neither takes the rows between, which are not on the screen."
  [model line]
  (when-let [run (last (shown-runs (model :band)))] (< line (run 2))))

(defn- drag-run "The run of `shown-runs' MODEL's drag reaches, or nil." [model]
  (def runs (shown-runs (model :band)))
  (def mark (model :mark))
  (if (get mark :apart)
    (find |(<= ($ 2) ((mark :anchor) 0) ($ 3)) runs)
    (last runs)))

(defn transcript-position
  "The transcript point [LINE COLUMN] under frame cell X, Y (1-based), COLUMN
  the first of the glyph there, or nil outside the lane; with CLAMP a cell past the rows the drag reaches
  (`drag-run') or the lane's edge lands on the nearest row and column."
  [model x y &opt clamp]
  (def [top bottom left right] (transcript-lane model))
  (def row (dec y)) (def col (dec x))
  (def inside (and (<= top row bottom) (<= left col right)))
  (def w (model :band))
  (def reach (if clamp (drag-run model) [0 (dec (w :height))]))
  (when (and reach (or inside clamp))
    (def r (max (reach 0) (min (reach 1) (- row top))))
    (var line (m/band-window-row-index w r))
    (when (and (nil? line) clamp)
      (var k r)
      (while (and (nil? line) (>= k (reach 0))) (set line (m/band-window-row-index w k)) (-- k)))
    (when line
      [line (glyph-column (line-text-with-clock model line) (- (max left (min right col)) left))])))

(defn move-marks
  "Carry MODEL's marks ROWS content rows down: the rows above what the band
  shows were laid out again, the marked words were not."
  [model rows]
  (unless (zero? rows)
    (each [holder k] [[:mark :anchor] [:mark :point] [:select :anchor] [:select :cursor]]
      (when-let [[line col] (get-in model [holder k])]
        (put-in model [holder k] [(+ line rows) col])))))

(defn ordered-points "The two points in reading order." [a b]
  (if (or (< (a 0) (b 0)) (and (= (a 0) (b 0)) (<= (a 1) (b 1)))) [a b] [b a]))

(defn mark-span "MODEL's transcript mark as [FROM TO] in reading order, or nil." [model]
  (when-let [mark (model :mark)]
    (ordered-points (mark :anchor) (mark :point))))

(defn cut-marked-row "TEXT cut to display columns FROM..TO inclusive, right-trimmed." [text from to]
  (def s (plain-column-index text from))
  (def e (plain-column-index text (inc to)))
  (string/trimr (string/slice text s (max s e)) " "))

(defn- row-facts [model line] (or (get (m/band-window-row (model :band) line) 3) {}))

(defn- table-row "The [FIRST LAST] lines of the table row LINE is of, where that wraps in its cells; else nil." [model line]
  (defn cells [l] ((row-facts model l) :cells))
  (when (cells line)
    (var f line) (var e line)
    (while (and (get (cells f) 0) (cells (dec f))) (-- f))
    (while (get (cells (inc e)) 0) (++ e))
    [f e]))

(defn- crossed-cells
  "Where LINE is of a table row that wraps in its cells, what the mark
  FROM..TO takes there: [FIRST LAST I J WITHIN], the row's lines and the
  cells I..J the mark crosses, each whole.  A mark WITHIN one cell takes
  what it covers of it.  Else nil."
  [model [l1 c1] [l2 c2] line]
  (when-let [[f e] (table-row model line)]
    (def {:cells [_ pieces] :source [_ _ _ _ left]} (row-facts model f))
    (def [from-here to-here] [(<= f l1 e) (<= f l2 e)])
    (def end (dec (length pieces)))
    (def i (if from-here (or (find-index |(> (+ left ($ 1)) c1) pieces) end) 0))
    (def j (if to-here (max 0 (dec (count |(<= (+ left ($ 0)) c2) pieces))) end))
    [f e (min i j) (max i j) (and from-here to-here (= i j))]))

(defn- cells-text "The cells I..J of the table row that opens on line F, each whole, as one line." [model f i j]
  (def facts (row-facts model f))
  (def out @"")
  (var past 0)
  (var wrapped false)
  (for k 0 (inc j)
    (def [_ _ byte len text] (get-in facts [:cells 1 k]))
    (when (>= k i)
      (def gap (if (and (= k i) (pos? k)) "" (lay/source-slice facts past byte)))
      # The blanks to the end of the column are for the words in it.
      (buffer/push out (if wrapped (string " " (string/triml gap " ")) gap) (string/trim (string/replace-all "\n" " " text))))
    (set past (+ byte len))
    (set wrapped (and (>= k i) (< len (length text)))))
  (string/trimr out " "))

(defn- cell-text-between "What the mark FROM..TO, inside cell I of a table row, covers of the cell's own text." [model [l1 c1] [l2 c2] i]
  (defn at [l c]
    (def facts (row-facts model l))
    (def [_ _ byte len _ start] (get-in facts [:cells 1 i]))
    (+ start (max 0 (min len (- (lay/source-index facts c) byte)))))
  (def s (at l1 c1))
  (string/slice (get-in (row-facts model l1) [:cells 1 i 4]) s (max s (at l2 (inc c2)))))

(defn- marked-lines
  "The logical lines [FROM TO], points in reading order, covers: [TEXT PAST]
  each, TEXT what a copy takes of it and PAST what it stands past there.  A
  table row that wraps in its cells is one line, its cells whole.  A
  row that names no source (the home screen's, a rule) is read off the row,
  right-trimmed."
  [model start end]
  (def [[l1 c1] [l2 c2]] [start end])
  (def out @[])
  (var l l1)
  (while (<= l l2)
    (def first-row l)
    (def facts (row-facts model l))
    (def crossed (crossed-cells model start end l))
    (if crossed (set l (crossed 1))
      (while (and (< l l2) ((row-facts model (inc l)) :continues)) (++ l)))
    (def end-facts (row-facts model l))
    (def from (if (= first-row l1) c1 0))
    (def to (if (= l l2) c2 math/int32-max))
    (array/push out
                (cond
                  crossed (let [[f _ i j within] crossed]
                            [(if within (cell-text-between model start end i) (cells-text model f i j)) ""])
                  (and (facts :source) (end-facts :source))
                  (let [s (lay/source-index facts from) e (lay/source-index end-facts (inc to))]
                    [(lay/source-slice facts s (max s e)) (lay/source-slice facts 0 s)])
                  (let [text (line-text model first-row)]
                    [(cut-marked-row text from to) (string/slice text 0 (plain-column-index text from)) true])))
    (++ l))
  out)

(defn- shared-indent "The bytes of the blanks and tabs the non-blank LINES all open on." [lines]
  (def lines (filter |(not (empty? (string/trim $ " \t"))) lines))
  (def most (min ;(map |(- (length $) (length (string/triml $ " \t"))) lines) math/int32-max))
  (var n 0)
  (while (and (< n most) (not (empty? lines)) (all |(= ($ n) ((lines 0) n)) lines)) (++ n))
  n)

(defn mark-text
  "The text MODEL's transcript mark covers, or nil: its source's own
  characters, a wrapped line whole, no gutter.  A mark begun at the first
  letter of an indented line takes the indent it stands past off the lines
  under it too; rows read off the screen lose the margin they share."
  [model]
  (when-let [[from to] (mark-span model)]
    (def lines (marked-lines model from to))
    (def past (get-in lines [0 1]))
    (def indent (if (empty? (string/trim past " \t"))
                  (shared-indent [(string past "x") ;(map first (drop 1 lines))])
                  0))
    (def margin (shared-indent (seq [[text past bare] :in lines :when bare] (string past text))))
    (def out (string/join (seq [[i [text past bare]] :pairs lines
                                :let [cut (cond bare (max 0 (- margin (length past))) (pos? i) indent 0)]]
                            (string/slice text (min cut (length text))))
                          "\n"))
    (string/triml (string/trimr out " \n") "\n")))

(defn mark-cells
  "The frame cells MODEL's transcript mark covers on screen: [ROW FIRST
  LAST] each, both columns inclusive."
  [model]
  (when-let [[[l1 c1] [l2 c2]] (mark-span model)]
    (def [top bottom left right] (transcript-lane model))
    (def w (model :band))
    (seq [r :range [0 (w :height)]
          :let [l (m/band-window-row-index w r)
                [f e i j within] (or (and l (crossed-cells model [l1 c1] [l2 c2] l)) [l l])]
          # The cells of a table row are washed whole, as they are copied.
          :when (and l (if (and i (not within)) (and (<= f l2) (<= l1 e)) (<= l1 l l2)))]
      (def facts (row-facts model l))
      (defn column [cell end] (+ (get-in facts [:source 4]) (get-in facts [:cells 1 cell end])))
      (def first-column (if (and (= l l1) (or within (nil? i))) c1 0))
      (def last-column (if (and (= l l2) (or within (nil? i))) c2 (- right left)))
      [(+ top r) (+ left (if i (max first-column (column i 0)) first-column))
       (+ left (if i (min last-column (dec (column j 1))) last-column))])))

(def sgr-rgb "The rgb an SGR colour text names (truecolor or 256), or nil (ui/style)." style/sgr-rgb)

(defn wash-cells
  "The overlay washing CELLS ([row first last] each) in the :selection
  background blended over each cell's own at `selection-overlay-alpha`;
  under :none, reverse video."
  [cells]
  (def profile (theme/effective-color-profile))
  (def sel ((theme/style-for-tone :selection) :bg))
  (def canvas (or (lay/canvas-rgb) [0 0 0]))
  (fn [buf]
    (if (or (= profile :none) (nil? sel))
      (ui-canvas/wash buf cells :attrs |(bor $ screen/attr-reverse))
      (ui-canvas/wash buf cells
                      :bg (fn [under]
                            (theme/color-sgr (theme/blend-rgb sel (or (sgr-rgb under) canvas) selection-overlay-alpha)
                                             false profile))))))

# ------------------------------------------------------------- the drag edge

(defn- past-edge
  "How many rows frame row Y (1-based) stands past the rows MODEL's drag
  scrolls: negative above them (the pinned prompt and the count under it
  are), 0 on them, and for a mark that stays in the pinned prompt."
  [model y]
  (def [top bottom] (transcript-lane model))
  (def row (dec y))
  (def first-row (+ top (get (drag-run model) 0 0)))
  (cond (get-in model [:mark :apart]) 0
        (< row first-row) (- row first-row)
        (max 0 (- row bottom))))

(defn note-drag-edge
  "Hold the drag's edge scroll while the pointer at X, Y stands past the
  rows it scrolls (`past-edge'); drop it otherwise."
  [model x y]
  (if (not= 0 (past-edge model y))
    (put model :drag-edge @[x y (get (model :drag-edge) 2)])
    (put model :drag-edge nil)))

(defn extend-mark-to "Carry the mark's point to the cell under X, Y." [model x y]
  (when-let [p (and (model :mark) (transcript-position model x y true))]
    (put (model :mark) :point p)))

(var scroll-hook
  "(fn [model action count]): the frame's scroll-transcript, set by the frame."
  nil)

(defn drag-scroll-step
  "Scroll a drag held past the band's edge one step -- a row for each row
  the pointer stands past it, up to three -- at most every
  `drag-scroll-period-ms`, the mark carried to the cell under the pointer.
  The motion asks and so does every tick while the pointer holds still.
  Whether the window moved."
  [model]
  (def held (model :drag-edge))
  (cond
    (nil? held) false
    (not (and (model :mark) (model :mark-dragging))) (do (put model :drag-edge nil) false)
    (let [[x y last] held]
      (when (or (nil? last) (>= (- (now-ms) last) drag-scroll-period-ms))
        (def past (past-edge model y))
        (def w (model :band))
        (def before (m/band-window-offset w))
        (put held 2 (now-ms))
        (unless (zero? past)
          (scroll-hook model (if (neg? past) :line-up :line-down) (min 3 (math/abs past)))
          (unless (= before (m/band-window-offset w))
            (extend-mark-to model x y)
            true))))))

# ------------------------------------------------------- the keyboard mode

(defn- text-bounds "[FIRST LAST] byte indices of TEXT's non-blank ends, or nil." [text]
  (when-let [f (find-index |(not= $ 32) text)]
    [f (- (length text) 1 (find-index |(not= $ 32) (reverse text)))]))

(defn- line-count [model] ((model :band) :count))

(defn- continues? [model line]
  (truthy? (get-in (m/band-window-row (model :band) line) [3 :continues])))

(defn select-logical-line "[FIRST LAST] lines of LINE's wrapped logical line, or of the table row it is of." [model line]
  (def [first-line last-line] (or (table-row model line) [line line]))
  (var f first-line) (var l last-line)
  (def n (line-count model))
  (while (and (< 0 f n) (continues? model f)) (-- f))
  (while (and (< (inc l) n) (continues? model (inc l))) (++ l))
  [f l])

(defn- point-at [model line index] [line (column-of (line-text model line) index)])

(defn- cursor-position [model state]
  (def [line col] (state :cursor))
  (def text (line-text model line))
  [line (min (plain-column-index text col) (max 0 (dec (length text))))])

(defn- beside "The byte before the glyph of TEXT at INDEX (DELTA -1), or the one after it (1)." [text index delta]
  (+ index (if (or (neg? delta) (>= index (length text))) delta ((theme/char-width-at text index) 1))))

(defn- step-char [model line index delta]
  (def text (line-text model line))
  (def b (text-bounds text))
  (def to (beside text index delta))
  (if (and b (if (neg? delta) (>= to (b 0)) (<= to (b 1))))
    [line to]
    (do (var r nil) (var at (+ line delta))
      (while (and (nil? r) (< -1 at (line-count model)))
        (when-let [b (text-bounds (line-text model at))] (set r [at (if (neg? delta) (b 1) (b 0))]))
        (+= at delta))
      r)))

(defn- word-edge? [text i edge]
  (and (< -1 i (length text)) (word-byte? (text i))
       (let [beside (if (= edge :start) (dec i) (inc i))]
         (not (and (< -1 beside (length text)) (word-byte? (text beside)))))))

(defn- step-word [model line index delta edge]
  (var r nil) (var at line)
  (while (and (nil? r) (< -1 at (line-count model)))
    (def text (line-text model at))
    (var i (cond (= at line) (beside text index delta) (pos? delta) 0 (dec (length text))))
    (while (and (nil? r) (< -1 i (length text)))
      (when (word-edge? text i edge) (set r [at i]))
      (+= i delta))
    (+= at delta))
  r)

(defn- line-end [model line end]
  (def [f l] (select-logical-line model line))
  (def at (if end l f))
  (def b (text-bounds (line-text model at)))
  [at (if b (if end (b 1) (b 0)) 0)])

(defn- step-rows [model line rows column]
  (def at (max 0 (min (dec (line-count model)) (+ line rows))))
  (def text (line-text model at))
  (if-let [b (text-bounds text)]
    [at (min (b 1) (plain-column-index text (glyph-column text column)))]
    [at 0 (min column (let [[_ _ left right] (transcript-lane model)] (- right left)))]))

(defn- boundary [model end]
  (def n (line-count model))
  (var r nil)
  (loop [i :range [0 n] :until r]
    (def at (if end (- n i 1) i))
    (when-let [b (text-bounds (line-text model at))] (set r [at (if end (b 1) (b 0))])))
  r)

(defn- text-column [model line end]
  (def text (line-text model line))
  (def {:cells cells :source source} (row-facts model line))
  (if-let [b (text-bounds text)]
    # The end of a table row that wraps is its last cell's, words there or none.
    (if (and end cells) (+ (source 4) (dec ((last (cells 1)) 1))) (column-of text (if end (b 1) (b 0))))
    0))

(defn sync-select-mark
  "Lay STATE's mark as MODEL's: anchor to cursor, or whole logical lines;
  with nothing marked, take the mark down."
  [model state]
  (if-let [anchor (state :anchor)]
    (let [cursor (state :cursor)]
      (if (= :line (state :unit))
        (let [[f] (select-logical-line model (min (anchor 0) (cursor 0)))
              [_ l] (select-logical-line model (max (anchor 0) (cursor 0)))]
          (put model :mark @{:anchor [f (get-in (row-facts model f) [:source 4] (text-column model f false))] :point [l (text-column model l true)]}))
        (put model :mark @{:anchor anchor :point cursor})))
    (put model :mark nil)))

(defn reveal-line
  "Scroll the window the least that shows LINE; the follow re-pinned only at the bottom."
  [model line]
  (def w (model :band))
  (unless (line-band-row model line)
    (put model :transcript-pin nil)
    (var tries 4)
    (while (and (pos? tries) (not (line-band-row model line)))
      (-- tries)
      (def run (last (m/band-window-pieces w)))
      (if (and (indexed? run) (number? (run 0)))
        (let [[start count] run]
          (m/band-window-scroll w (if (< line start) (- line start) (- line (+ start count -1)))))
        (set tries 0)))
    (put model :follow-bottom (m/band-window-at-bottom? w))))

(defn select-move
  "Move STATE's cursor by MOTION (:left :right [:rows N] :word-forward
  :word-backward :word-end :line-start :line-end :beginning :end), carry
  its mark and show it."
  [model state motion]
  (when (or (index-of motion [:word-backward :beginning]) (and (indexed? motion) (neg? (motion 1))))
    (put model :follow-bottom false))
  (def [line index] (cursor-position model state))
  (def rows (and (indexed? motion) (motion 1)))
  (def column (or (state :goal) ((state :cursor) 1)))
  (def r (if rows (step-rows model line rows column)
           (case motion
             :left (step-char model line index -1)
             :right (step-char model line index 1)
             :word-forward (step-word model line index 1 :start)
             :word-backward (step-word model line index -1 :start)
             :word-end (step-word model line index 1 :end)
             :line-start (line-end model line false)
             :line-end (line-end model line true)
             :beginning (boundary model false)
             :end (boundary model true))))
  (when-let [[to at to-column] r]
    (put state :cursor (if to-column [to to-column] (point-at model to at)))
    (put state :goal (and rows column))
    (sync-select-mark model state)
    (when (= motion :end)
      (put model :follow-bottom true) (m/band-window-goto-bottom (model :band)))
    (reveal-line model to)))

(defn select-toggle-mark "v and V: open a mark of UNIT, the same key again takes it away." [model state unit]
  (cond (nil? (state :anchor)) (do (put state :anchor (state :cursor)) (put state :unit unit))
        (= unit (state :unit)) (put state :anchor nil)
        (put state :unit unit))
  (sync-select-mark model state))

(defn select-swap-ends "o: the cursor goes to the mark's other end." [model state]
  (when-let [anchor (state :anchor)]
    (put state :anchor (state :cursor))
    (put state :cursor anchor)
    (put state :goal nil)
    (sync-select-mark model state)
    (reveal-line model (anchor 0))))

(defn begin-transcript-select
  "Open the keyboard selection: a standing mark is taken up, the cursor on
  its later end; else the cursor stands on the first words of the last
  line the window shows.  With no words it says so.  Whether it opened."
  [model show-status]
  (def w (model :band))
  (def span (mark-span model))
  (def line (unless span
              (var r nil)
              (loop [row :down-to [(dec (w :height)) 0] :until r]
                (def l (m/band-window-row-index w row))
                (when (and l (text-bounds (line-text model l))) (set r l)))
              r))
  (cond
    span (let [[from to] span
               text (line-text model (to 0))
               b (text-bounds text)
               state @{:cursor (point-at model (to 0) (min (if b (b 1) 0) (plain-column-index text (glyph-column text (to 1)))))
                       :anchor from :unit :char}]
           (put model :select state)
           (sync-select-mark model state)
           true)
    line (do (put model :mark nil)
           (put model :select @{:cursor (point-at model line ((text-bounds (line-text model line)) 0)) :unit :char})
           true)
    (do (show-status model "Nothing to select yet") false)))

(defn end-transcript-select "Close the keyboard selection; the mark goes unless KEEP." [model &opt keep]
  (put model :select nil)
  (unless keep (put model :mark nil)))

(defn select-cursor-cell
  "The frame cell [COLUMN ROW] (0-based) the keyboard cursor stands on, or
  nil while the window does not show its line."
  [model]
  (when-let [state (model :select)]
    (def [line col] (state :cursor))
    (when-let [row (line-band-row model line)]
      (def [top bottom left right] (transcript-lane model))
      (when (<= (+ top row) bottom) [(min right (+ left col)) (+ top row)]))))

(defn copied-text
  "The notice after the keyboard selection copied TEXT."
  [text]
  (def n (length (string/split "\n" (string/trim text))))
  (cond (empty? (string/trim text)) "Nothing copied: the mark holds only blank rows"
        (= n 1) "Copied 1 line"
        (string "Copied " n " lines")))

(defn select-key-segs
  "The keys the keyboard selection answers, each a filled cap before its
  verb: as many as ROOM columns hold, esc first, then y."
  [state &opt room]
  (def gap @{:text "  " :tone :muted})
  (def units (map (fn [[cap verb]] [@{:text (string " " cap " ") :tone :key-chip} @{:text (string " " verb) :tone :muted}])
                  (if (state :anchor)
                    [["o" "swap ends"] ["y" "copy"] ["esc" "unmark"] ["↑↓" "extend"]]
                    [["v" "mark"] ["V" "lines"] ["esc" "leave"] ["↑↓" "move"]])))
  [;(hints/fit units (- (or room math/inf) 2) gap
               :rank (fn [[cap]] (case (cap :text) " esc " 0 " y " 1 2)))
   gap])

(defn transcript-select-key
  "One key while the keyboard selection runs: [took copy-text note], TOOK
  true for every key but the quit chord, COPY-TEXT what a copy took, NOTE
  what to say of a letter that is no key here (a prompt typed).  MATCHES
  is (fn [action]) over the keymap; CODE, CTRL, ALT and SHIFT the press."
  [model matches code ctrl alt shift]
  (def state (model :select))
  (def height (max 1 ((model :band) :height)))
  (def page (max 1 (dec height)))
  (def half (math/ceil (/ height 2)))
  (defn char-key [c] (and (not ctrl) (not alt) (= code c)))
  (defn ctrl-key [c] (and ctrl (not alt) (string? code) (= (string/ascii-lower code) c)))
  (def motion (cond (or (ctrl-key "b") (and (= code :page-up) (not ctrl))) [:rows (- page)]
                    (or (ctrl-key "f") (and (= code :page-down) (not ctrl))) [:rows page]
                    (ctrl-key "u") [:rows (- half)]
                    (ctrl-key "d") [:rows half]
                    (and (or ctrl alt) (= code :left)) :word-backward
                    (and (or ctrl alt) (= code :right)) :word-forward
                    (and ctrl (= code :home)) :beginning
                    (and ctrl (= code :end)) :end
                    (or ctrl alt) nil
                    (or (= code :left) (char-key "h")) :left
                    (or (= code :right) (char-key "l")) :right
                    (or (= code :up) (char-key "k")) [:rows -1]
                    (or (= code :down) (char-key "j")) [:rows 1]
                    (char-key "w") :word-forward
                    (char-key "b") :word-backward
                    (char-key "e") :word-end
                    (or (= code :home) (char-key "0") (char-key "^")) :line-start
                    (or (= code :end) (char-key "$")) :line-end
                    (char-key "g") :beginning
                    (char-key "G") :end))
  (var copied nil)
  (var note nil)
  (def took
    (cond
      (matches :select-transcript) (do (end-transcript-select model) true)
      (or (matches :copy-selection) (ctrl-key "c") (char-key "y") (and (= code :enter) (not ctrl) (not alt)))
      (do (if (state :anchor)
            (do (set copied (mark-text model)) (end-transcript-select model true))
            (unless (char-key "y") (end-transcript-select model)))
        true)
      (= code :escape) (do (if (state :anchor) (select-toggle-mark model state (state :unit)) (end-transcript-select model)) true)
      (char-key "q") (do (end-transcript-select model) true)
      (or (char-key "v") (char-key " ")) (do (select-toggle-mark model state :char) true)
      (char-key "V") (do (select-toggle-mark model state :line) true)
      (char-key "o") (do (select-swap-ends model state) true)
      motion (do (when (and shift (index-of code [:left :right :up :down]) (nil? (state :anchor)))
                   (select-toggle-mark model state :char))
               (select-move model state motion)
               true)
      (matches :quit) false
      (do (when (field/printable? code :ctrl ctrl :alt alt) (set note "Selecting text: esc, then type")) true)))
  [took copied note])
