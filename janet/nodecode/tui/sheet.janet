# sheet.janet -- a sheet: a dialog drawn in the middle of the frame over the
# shell as it is, dimmed behind it; its canvas, inks, the cells a click acts
# on, the line its key row says, and the calls it runs off the loop.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/sheet.lisp and the sheet half of dialog.lisp (the
# sheet-dialog, sheet-box, settle-sheet, sheet-at, sheet-overlay).  A sheet
# IS a picker dialog (tui/dialog.janet) with :sheet set and its own :paint,
# :key, :paste, :click, :wheel and :hover; the frame paints its window last
# through the view's overlay, every cell outside it dimmed toward its ground.

(import ../term/width)
(import ../term/message :as msg)
(import ../term/screen)
(import ./theme)
(import ./keys)
(import ./model :as m)
(import ./dialog)
(import ./paint)
(import ./transcript/layout :as lay)

# ------------------------------------------------------------ the canvas

(defn make-sheet-canvas "A WIDTH x HEIGHT canvas of blank cells." [width height]
  @{:width width :height height
    :chars (seq [_ :range [0 height]] (array/new-filled width " "))
    :inks (seq [_ :range [0 height]] (array/new-filled width nil))})

(defn- unseat [canvas x y]
  (def chars ((canvas :chars) y))
  (def ch (chars x))
  (cond (and (nil? ch) (pos? x)) (put chars (dec x) " ")
        (and (string? ch) (= 2 (theme/text-display-width ch)) (< (inc x) (canvas :width)))
        (put chars (inc x) " ")))

(defn canvas-fill "Blank WIDTH x HEIGHT cells from X, Y in INK." [canvas x y w h ink]
  (for row (max 0 y) (min (canvas :height) (+ y h))
    (for col (max 0 x) (min (canvas :width) (+ x w))
      (unseat canvas col row)
      (put ((canvas :chars) row) col " ")
      (put ((canvas :inks) row) col ink))))

(defn canvas-put
  "TEXT in INK from column X of row Y, stopping at the first glyph that would
  pass END (the right edge by default).  The column after the last painted."
  [canvas x y text ink &opt end]
  (def end (min (or end (canvas :width)) (canvas :width)))
  (var x x)
  (var stop false)
  (each ch (width/chars (theme/display-text (string text)))
    (unless stop
      (def w (theme/text-display-width ch))
      (if (> (+ x w) end)
        (set stop true)
        (when (pos? w)
          (when (and (<= 0 x) (< -1 y (canvas :height)))
            (unseat canvas x y)
            (put ((canvas :chars) y) x ch)
            (put ((canvas :inks) y) x ink)
            (when (= w 2)
              (unseat canvas (inc x) y)
              (put ((canvas :chars) y) (inc x) nil)
              (put ((canvas :inks) y) (inc x) ink)))
          (+= x w)))))
  x)

(defn canvas-rows "CANVAS as row strings, each run of one ink styled once." [canvas]
  (seq [row :range [0 (canvas :height)]]
    (def out @"")
    (def run @"")
    (var ink :none)
    (defn flush []
      (when (pos? (length run))
        (buffer/push out (theme/styled (string run) (if (dictionary? ink) ink nil)))
        (buffer/clear run)))
    (for col 0 (canvas :width)
      (def ch (((canvas :chars) row) col))
      (when ch
        (def i (((canvas :inks) row) col))
        (unless (= ink i) (flush) (set ink i))
        (buffer/push run ch)))
    (flush)
    (string out)))

(def- inks @{})
(var- inks-palette nil)

(defn sheet-ink
  "TONE's ink on GROUND (an rgb or nil): its own background when it has one,
  else GROUND's; BOLD as asked or as the tone has it.  TONE may be an rgb.
  With EDGE, the ink of a half block of GROUND."
  [tone &named ground bold edge]
  (unless (= inks-palette theme/palette) (table/clear inks) (set inks-palette theme/palette))
  (def k [tone ground bold edge])
  (or (inks k)
      (let [v (cond edge (theme/vstyle :fg ground)
                    (and (indexed? tone) (number? (get tone 0))) (theme/vstyle :fg tone :bg ground :bold bold)
                    (let [style (and tone (theme/style-for-tone tone))]
                      (theme/vstyle :fg (and style (style :fg))
                                    :bg (or (and style (style :bg)) ground)
                                    :bold (or bold (and style (style :bold))))))]
        (put inks k v)
        v)))

(defn sheet-ground "The rgb TONE's background is." [tone] ((theme/style-for-tone tone) :bg))

# ------------------------------------------------------------ painting

(defn sheet-hit
  "Make cells FROM below TO of ROW a pointer target: a click runs ACTION
  (fn [model sheet]), the pointer resting there HOVER."
  [sheet row from to action &opt hover]
  (array/push (sheet :hits) [row from to action hover]))

(defn paint-lanes
  "Fill each [X WIDTH GROUND] of LANES down CANVAS; with EDGES the first and
  last rows are half blocks.  [top inner]."
  [canvas edges lanes]
  (def none (= (theme/effective-color-profile) :none))
  (def height (canvas :height))
  (each [x w ground] lanes
    (if edges
      (do (canvas-fill canvas x 1 w (- height 2) (sheet-ink nil :ground ground))
        (unless none
          (canvas-put canvas x 0 (string/repeat "▄" w) (sheet-ink nil :ground ground :edge true))
          (canvas-put canvas x (dec height) (string/repeat "▀" w) (sheet-ink nil :ground ground :edge true))))
      (canvas-fill canvas x 0 w height (sheet-ink nil :ground ground))))
  (if edges [1 (- height 2)] [0 height]))

(defn wide-sheet
  "CANVAS laid as a rail RAIL-WIDTH wide beside a pane: a table of :width
  :rail-width :pane :rail :field :top :inner :px :pw."
  [canvas edges rail-width]
  (def w (canvas :width))
  (def pane (sheet-ground :sheet))
  (def rail (sheet-ground :sheet-rail))
  (def [top inner] (paint-lanes canvas edges [[0 rail-width rail] [rail-width (- w rail-width) pane]]))
  @{:width w :rail-width rail-width :pane pane :rail rail :field (sheet-ground :composer)
    :top top :inner inner :px (+ rail-width 3) :pw (- w rail-width 6)})

(defn stacked-sheet
  "CANVAS laid as one pane: :width :pane :top :inner :px :pw :pad-row
  :header-row :hint-row."
  [canvas edges]
  (def w (canvas :width))
  (def pane (sheet-ground :sheet))
  (def [top inner] (paint-lanes canvas edges [[0 w pane]]))
  (def pad (if (>= w 60) 3 2))
  (def pad-row (if (and edges (>= inner 20)) 1 0))
  @{:width w :pane pane :top top :inner inner :px pad :pw (- w (* 2 pad)) :pad-row pad-row
    :header-row (+ top pad-row) :hint-row (- (+ top inner) 1 pad-row) :field (sheet-ground :composer)})

(defn sheet-box
  "[x y w h edges]: where a sheet asking WANT-W x WANT-H stands on a WIDTH x
  HEIGHT frame -- centred over the rows above the footer -- or, under 50
  columns or 16 rows, or WHOLE, every one of those rows from the top."
  [width height want-w want-h &named whole]
  (def bottom (if (m/shell-footer? height) (- height 3) height))
  (if (or whole (< width 50) (< bottom 16))
    [0 0 width bottom false]
    (let [w (min want-w (- width (* 2 (cond (>= width 100) 6 (>= width 70) 4 2))))
          h (min want-h (- bottom 2))]
      [(math/floor (/ (- width w) 2)) (max 1 (math/floor (/ (- bottom h) 2))) w h true])))

(defn paint-sheet
  "SHEET for a WIDTH x HEIGHT frame, SIZE the [columns rows] it asks: WIDE
  paints it from 84 columns, STACKED narrower, each (fn [sheet canvas edges])
  answering the caret's [x y] or nil.  [rows x y caret]."
  [model sheet width height size wide stacked]
  (def [x y w h edges] (sheet-box width height (size 0) (size 1) :whole (model :dialog-fullscreen)))
  (def canvas (make-sheet-canvas w h))
  (put sheet :hits @[])
  (put sheet :stacked (< w 84))
  (def caret ((if (sheet :stacked) stacked wide) sheet canvas edges))
  [(canvas-rows canvas) x y (and caret [(+ x (caret 0)) (+ y (caret 1))])])

(defn sheet-painter "A sheet's :paint over SIZE, WIDE and STACKED." [size wide stacked]
  (fn [model sheet width height] (paint-sheet model sheet width height size wide stacked)))

(defn paint-lift "Row R from X, WIDTH wide, on GROUND as the chosen row." [canvas x r w ground]
  (canvas-fill canvas x r w 1 (sheet-ink nil :ground ground))
  (when (= (theme/effective-color-profile) :none) (canvas-put canvas x r "›" nil)))

(defn clip-tail "The last WIDTH columns of TEXT, an … leading when it was cut." [text w]
  (if (<= (theme/text-display-width text) w) text
    (let [cs (width/chars text)
          kept @[]]
      (var used 0)
      (var i (dec (length cs)))
      (while (and (>= i 0) (<= (+ used (theme/text-display-width (cs i))) (max 0 (dec w))))
        (array/insert kept 0 (cs i))
        (+= used (theme/text-display-width (cs i)))
        (-- i))
      (string "…" (string/join kept "")))))

(defn paint-search-field
  "The search field W wide from X on ROW: QUERY, else PLACEHOLDER quiet.  The
  caret's cell, or nil."
  [canvas x row w query placeholder ground]
  (canvas-fill canvas (dec x) row (+ w 2) 1 (sheet-ink nil :ground ground))
  (if (pos? (length query))
    [(canvas-put canvas x row (clip-tail query (dec w)) (sheet-ink :composer :ground ground)) row]
    (do (canvas-put canvas x row (paint/clip-text-to-width placeholder (dec w)) (sheet-ink :muted :ground ground)) nil)))

(defn paint-search-line "A stacked sheet's header while QUERY is typed.  The caret's cell." [canvas x row w query ground room]
  (def at (canvas-put canvas x row "Search " (sheet-ink :muted :ground ground)))
  [(canvas-put canvas at row (clip-tail query (max 1 (- w room))) (sheet-ink :foreground :ground ground)) row])

(defn sheet-type-query
  "Whether key K edits the search QUERY (a printable character, Space only
  with SPACE; Backspace, Ctrl+U, Ctrl+W while one is going); SEARCH gets
  the edited query."
  [query k search &named space]
  (def code (k :code))
  (def ctrl (msg/mod-contains (k :mod) msg/mod-ctrl))
  (def alt (msg/mod-contains (k :mod) msg/mod-alt))
  (when (or (and (string? code) (not ctrl) (not alt) (>= (in code 0) 32) (or space (not= code " ")))
            (and (pos? (length query))
                 (or (= code :backspace) (and ctrl (index-of code ["u" "w"])))))
    (when-let [edited (dialog/edit-text-field query code :ctrl ctrl :alt alt :max keys/max-dialog-search-chars)]
      (search edited))
    true))

(defn paint-scroll-marks "A ▴ on TOP when lines stand above OFFSET, a ▾ on BOTTOM when more follow." [canvas x top bottom offset rows count ground]
  (when (pos? offset) (canvas-put canvas x top "▴" (sheet-ink :muted :ground ground)))
  (when (< (+ offset rows) count) (canvas-put canvas x bottom "▾" (sheet-ink :muted :ground ground))))

(defn paint-keys
  "KEYS, [KEY WORD] pairs, as caps and words on ROW from FROM, as many whole
  as fit before TO and FLASH [text tone] flush against TO; a cap naming one
  key is that key to click."
  [sheet canvas row from to keys flash ground]
  (def flash-text (and flash (flash 0)))
  (def room (- to from (if flash-text (+ 2 (theme/text-display-width flash-text)) 0)))
  (var used 0)
  (var at from)
  (var stop false)
  (each [key word] keys
    (unless stop
      (def w (+ (theme/text-display-width key) 3 (theme/text-display-width word) (if (pos? used) 2 0)))
      (if (> (+ used w) room)
        (set stop true)
        (do (when (pos? used) (+= at 2))
          (def start at)
          (set at (canvas-put canvas at row (string " " key " ") (sheet-ink :key-chip)))
          (set at (canvas-put canvas at row (string " " word) (sheet-ink :muted :ground ground)))
          (when (keys/hint-key-press key)
            (sheet-hit sheet row start at (fn [model sheet] (keys/hint-key-press key))))
          (+= used w)))))
  (when (and flash-text (<= from (- to (theme/text-display-width flash-text))))
    (canvas-put canvas (- to (theme/text-display-width flash-text)) row flash-text
                (sheet-ink (flash 1) :ground ground))))

# ------------------------------------------------------------ the pointer

(defn sheet-target "The :action or :hover of the first target on frame cell X, Y (0-based)." [sheet x y which]
  (when-let [[rows left top] (sheet :layout)]
    (def col (- x left))
    (def row (- y top))
    (var found nil)
    (each [at from to action hover] (sheet :hits)
      (def t (if (= which :hover) hover action))
      (when (and (nil? found) t (= at row) (<= from col) (< col to)) (set found t)))
    found))

(defn sheet-click "A left click on frame cell X, Y: the target there, if any." [model sheet x y]
  (when-let [action (sheet-target sheet x y :action)] (action model sheet)))

(defn sheet-hover "The pointer resting on X, Y: the hover there.  Whether it moved anything." [model sheet x y]
  (when-let [hover (sheet-target sheet x y :hover)] (hover model sheet)))

# ------------------------------------------------------------ the key row's line

(def sheet-flash-ms "How long a saved line stays on the key row." 3000)

(defn sheet-tick "Take a saved line down once its time is up." [model sheet]
  (def born (get-in sheet [:flash 2]))
  (when (or (nil? born) (>= (* 1000 (- (os/clock :monotonic) born)) sheet-flash-ms))
    (put sheet :flash nil)
    (put sheet :on-tick nil)
    true))

(defn sheet-flash "TEXT in TONE at the right of the key row: for a while, or while it STAYS." [sheet text tone &named stays]
  (put sheet :flash [text tone (if stays nil (os/clock :monotonic))])
  (put sheet :on-tick (unless stays sheet-tick)))

(defn sheet-call
  "Run THUNK off the loop, SHEET busy and SAYING so on its key row; THEN takes
  (model answer) once it lands while SHEET is still the open dialog."
  [model sheet thunk then saying]
  (put sheet :busy true)
  (sheet-flash sheet saying :muted :stays true)
  (dialog/off-loop model thunk
                   (fn [model answer]
                     (when (= sheet (dialog/current model))
                       (put sheet :busy nil)
                       (put sheet :flash nil)
                       (then model answer))))
  nil)

# ------------------------------------------------------------ the frame

(defn settle-sheet
  "Paint the open sheet for this WIDTH x HEIGHT frame, keep it for the
  overlay and the pointer, park the cursor.  Whether a sheet is open."
  [model width height]
  (def sheet (dialog/current model))
  (when (dialog/sheet? sheet)
    (def [rows x y cursor] ((sheet :paint) model sheet width height))
    (put sheet :layout [rows x y (max 0 ;(map theme/text-display-width rows))])
    (put model :parked-cursor cursor)
    true))

(defn sheet-at "The 0-based frame cell [col row] under mouse X, Y (1-based) in the sheet, or nil." [model x y]
  (def sheet (dialog/current model))
  (when (and (dialog/sheet? sheet) (sheet :layout))
    (def [rows left top w] (sheet :layout))
    (def col (dec x))
    (def row (dec y))
    (when (and (<= left col (+ left w -1)) (<= top row (+ top (length rows) -1)))
      [col row])))

(def sheet-backdrop-light "Percent of its own ink the frame behind a sheet keeps." 40)

(defn- sgr-rgb [sgr]
  (when (and sgr (> (length sgr) 3))
    (def parts (string/split ";" sgr))
    (cond (and (= "2" (get parts 1)) (= 5 (length parts))) (map scan-number (array/slice parts 2))
          (= "5" (get parts 1)) (let [n (scan-number (get parts 2 ""))] (when n (theme/ansi256-rgb n))))))

(defn sheet-overlay
  "The open sheet's window as a paint over the frame's buffer, every cell
  outside it dimmed toward its ground; nil while no sheet is open."
  [model]
  (def sheet (dialog/current model))
  (def profile (theme/effective-color-profile))
  (when (and (dialog/sheet? sheet) (sheet :layout))
    (def [rows left top w] (sheet :layout))
    (def canvas (or (lay/canvas-rgb) ((theme/style-for-tone :selection-ground) :bg)))
    (def ink ((theme/style-for-tone :foreground) :fg))
    (def dimmed @{})
    (fn [buf]
      (when (and canvas (index-of profile [:truecolor :ansi256]))
        (def bw (buf :width))
        (for row 0 (buf :height)
          (for col 0 bw
            (unless (and (<= top row (+ top (length rows) -1)) (<= left col (+ left w -1)))
              (def i (+ (* row bw) col))
              (def fg (in (buf :fg) i))
              (def bg (in (buf :bg) i))
              (def k [fg bg])
              (put (buf :fg) i
                   (or (dimmed k)
                       (let [v (theme/color-sgr (theme/blend-rgb (or (sgr-rgb fg) ink) (or (sgr-rgb bg) canvas)
                                                                 sheet-backdrop-light)
                                                true profile)]
                         (put dimmed k v)
                         v)))))))
      (screen/paint-rows buf rows :x left :y top))))

(defn sheet-mouse
  "The pointer over an open sheet: a click on a target, the wheel, a hover.
  [model cmd] when the sheet took it (every event while it is open)."
  [model mm]
  (def sheet (dialog/current model))
  (when (dialog/sheet? sheet)
    (def [x y] [(dec (mm :x)) (dec (mm :y))])
    (def inside (sheet-at model (mm :x) (mm :y)))
    (case (mm :kind)
      :click (do (put sheet :pressed (and inside (= :left (mm :button)) [x y])) [model nil])
      :release
      (let [pressed (sheet :pressed)]
        (put sheet :pressed nil)
        (if (and pressed inside)
          (let [r (sheet-click model sheet x y)]
            (if (and (dictionary? r) (= :key (r :type)) dialog/key-handler)
              (dialog/key-handler model r)
              [model nil]))
          [model nil]))
      :wheel (do (when (and inside (sheet :wheel))
                   ((sheet :wheel) model sheet (* (if (= (mm :direction) :up) -1 1) (or (mm :count) 1)) x y))
               [model nil])
      :motion (do (when (and inside (nil? (mm :button))) (sheet-hover model sheet x y)) [model nil])
      [model nil])))

(set dialog/sheet-mouse-hook sheet-mouse)

(defn open-sheet
  "Open a sheet over MODEL: TITLE, and the sheet's :paint :key :paste :click
  :wheel :hover among KVS.  The sheet."
  [model title & kvs]
  (def sheet (dialog/picker-dialog :title title :sheet true :hits @[] :flash nil :busy nil :layout nil ;kvs))
  (dialog/set-dialog model sheet)
  sheet)

# ------------------------------------------------------------ a list sheet
# The shape the cells and generations sheets share (cells-sheet.lisp,
# generations.lisp): a list on a rail, the chosen item laid open beside it
# from 84 columns, one at a time narrower (Right opens it, Left goes back);
# a query typed narrows the list; the key row at the bottom.

(defn list-sheet-visible
  "SHEET's items its query keeps, headings only over a kept item."
  [sheet]
  (def q (sheet :query))
  (def items (sheet :items))
  (if (empty? q) items
    (let [kept (filter |(and (not ($ :heading)) (keys/search-score q [($ :label) (or ($ :search) "")])) items)]
      kept)))

(defn list-sheet-chosen "The item the selection rests on, or nil." [sheet]
  (def v (list-sheet-visible sheet))
  (get v (min (sheet :sel) (dec (length v)))))

(defn list-sheet-move
  "Move the selection DELTA items, past headings, clamped."
  [sheet delta]
  (def v (list-sheet-visible sheet))
  (def n (length v))
  (when (pos? n)
    (var at (max 0 (min (dec n) (+ (sheet :sel) delta))))
    (def step (if (neg? delta) -1 1))
    (while (and (get v at) ((v at) :heading) (< -1 (+ at step) n)) (+= at step))
    (when (and (get v at) ((v at) :heading))
      (set at (or (find-index |(not ($ :heading)) v) 0)))
    (put sheet :sel at)
    (put sheet :detail-offset 0)))

(defn- paint-item [canvas x r w item selected ground]
  (def g (if selected (sheet-ground :panel-lift) ground))
  (when selected (paint-lift canvas x r w g))
  (if (item :heading)
    (canvas-put canvas (inc x) r (item :label) (sheet-ink :muted :ground ground :bold true) (+ x w))
    (do
      (def badge (item :badge))
      (def bw (if badge (+ 1 (theme/text-display-width (badge 0))) 0))
      (canvas-put canvas (inc x) r (paint/clip-text-to-width (item :label) (max 1 (- w 2 bw)))
                  (sheet-ink (or (item :tone) :foreground) :ground g :bold selected))
      (when badge
        (canvas-put canvas (- (+ x w) bw) r (badge 0) (sheet-ink (badge 1) :ground g))))))

(defn- paint-detail [sheet canvas x top w h ground]
  (def item (list-sheet-chosen sheet))
  (when item
    (canvas-put canvas x top (paint/clip-text-to-width (item :label) w) (sheet-ink :title :ground ground :bold true))
    (def lines (mapcat (fn [[text tone]]
                         (if (empty? text) [["" tone]]
                           (map |[$ tone] (theme/wrapped-lines text w))))
                       (or ((sheet :detail) item) [])))
    (def room (- h 2))
    (def offset (max 0 (min (sheet :detail-offset) (- (length lines) room))))
    (put sheet :detail-offset offset)
    (for i 0 (min room (- (length lines) offset))
      (def [text tone] (lines (+ offset i)))
      (canvas-put canvas x (+ top 2 i) text (sheet-ink (or tone :foreground) :ground ground)))
    (paint-scroll-marks canvas (+ x w) (+ top 2) (+ top h -1) offset room (length lines) ground)))

(defn- paint-list [sheet canvas x top w h ground]
  (def v (list-sheet-visible sheet))
  (def sel (min (sheet :sel) (dec (length v))))
  (def offset (max 0 (min (sheet :offset) sel (max 0 (- (length v) h)))))
  (def offset (if (>= sel (+ offset h)) (- sel h -1) offset))
  (put sheet :offset offset)
  (if (empty? v)
    (canvas-put canvas (inc x) top (sheet :empty-label) (sheet-ink :muted :ground ground))
    (for i 0 (min h (- (length v) offset))
      (def at (+ offset i))
      (paint-item canvas x (+ top i) w (v at) (= at sel) ground)
      (sheet-hit sheet (+ top i) x (+ x w)
                 (fn [model sheet] (put sheet :sel at) (put sheet :detail-offset 0) nil))))
  (paint-scroll-marks canvas (+ x w -1) top (+ top h -1) offset h (length v) ground))

(defn- list-sheet-wide [sheet canvas edges]
  (def l (wide-sheet canvas edges (min 36 (math/floor (/ (canvas :width) 3)))))
  (def top (l :top))
  (def inner (l :inner))
  (def rail (l :rail-width))
  (canvas-put canvas 2 (inc top) (sheet :title) (sheet-ink :title :ground (l :rail) :bold true))
  (def caret (paint-search-field canvas 2 (+ top 3) (- rail 4) (sheet :query) "Type to search" (l :field)))
  (paint-list sheet canvas 1 (+ top 5) (- rail 2) (- inner 7) (l :rail))
  (paint-detail sheet canvas (l :px) (inc top) (l :pw) (- inner 4) (l :pane))
  (paint-keys sheet canvas (+ top inner -1) (l :px) (+ (l :px) (l :pw)) (sheet :keys) (sheet :flash) (l :pane))
  caret)

(defn- list-sheet-stacked [sheet canvas edges]
  (def l (stacked-sheet canvas edges))
  (def top (l :header-row))
  (def h (- (l :hint-row) top 2))
  (if (sheet :open)
    (paint-detail sheet canvas (l :px) top (l :pw) h (l :pane))
    (do (canvas-put canvas (l :px) top (sheet :title) (sheet-ink :title :ground (l :pane) :bold true))
      (when (pos? (length (sheet :query)))
        (paint-search-line canvas (+ (l :px) (theme/text-display-width (sheet :title)) 2) top (l :pw) (sheet :query) (l :pane) 20))
      (paint-list sheet canvas (dec (l :px)) (+ top 2) (+ (l :pw) 2) h (l :pane))))
  (paint-keys sheet canvas (l :hint-row) (l :px) (+ (l :px) (l :pw)) (sheet :keys) (sheet :flash) (l :pane))
  nil)

(defn list-sheet-key
  "The list sheet's keys: ON-KEY first (truthy when it took K), then the
  selection, the detail's scroll, Right/Left, Enter, Space, the query,
  Esc."
  [model sheet k]
  (def code (k :code))
  (def page (max 1 (- (m/shell-overhead (model :term-height)) 0)))
  (cond
    (and (sheet :on-key) ((sheet :on-key) model sheet k)) nil
    (= code :up) (list-sheet-move sheet -1)
    (= code :down) (list-sheet-move sheet 1)
    (= code :page-up) (list-sheet-move sheet -10)
    (= code :page-down) (list-sheet-move sheet 10)
    (and (= code :right) (sheet :stacked) (not (sheet :open))) (put sheet :open true)
    (and (= code :left) (sheet :open)) (put sheet :open nil)
    (and (= code :enter) (sheet :on-enter)) (when-let [i (list-sheet-chosen sheet)] ((sheet :on-enter) model sheet i))
    (and (= code " ") (sheet :on-space)) (when-let [i (list-sheet-chosen sheet)] ((sheet :on-space) model sheet i))
    (sheet-type-query (sheet :query) k (fn [q] (put sheet :query q) (put sheet :sel 0) (list-sheet-move sheet 0))) nil
    (= code :escape)
    (cond (pos? (length (sheet :query))) (do (put sheet :query "") (list-sheet-move sheet 0))
          (sheet :open) (put sheet :open nil)
          (dialog/dismiss-dialog model (sheet :on-cancel)))))

(defn open-list-sheet
  "A list sheet titled TITLE: ITEMS ({:label :badge :tone :heading ...}),
  DETAIL (fn [item] -> [[text tone] ...]), KEYS for the key row, and
  :on-enter :on-space :on-key (fn [model sheet item-or-key]) among KVS."
  [model title items detail keys & kvs]
  (def sheet (open-sheet model title
                         :items items :detail detail :keys keys :sel 0 :offset 0 :detail-offset 0
                         :query "" :open nil :empty-label "Nothing here" ;kvs))
  (put sheet :paint (sheet-painter [110 32] list-sheet-wide list-sheet-stacked))
  (put sheet :key list-sheet-key)
  (put sheet :paste (fn [model sheet text] (put sheet :query (string (sheet :query) text)) (put sheet :sel 0)))
  (put sheet :wheel (fn [model sheet delta x y] (put sheet :detail-offset (max 0 (+ (sheet :detail-offset) delta)))))
  (list-sheet-move sheet 0)
  sheet)
