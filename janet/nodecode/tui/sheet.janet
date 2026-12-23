# sheet.janet -- a sheet: a dialog drawn in the middle of the frame over the
# shell as it is, dimmed behind it; its inks, the components it is built of,
# the cells a click acts on, the line its key row says, and the calls it runs
# off the loop.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/sheet.lisp and the sheet half of dialog.lisp (the
# sheet-dialog, sheet-box, settle-sheet, sheet-at, sheet-overlay).  A sheet
# IS a picker dialog (tui/dialog.janet) with :sheet set and its own :paint,
# :key, :paste, :click, :wheel and :hover; the frame paints its window last
# through the view's overlay, every cell outside it dimmed toward its ground.
#
# A sheet is a ui/layout tree (docs/ui.md) rendered onto a canvas: lanes
# (`sheet-lane`) of the sheet's grounds holding its parts -- a title, the
# search field, the list, the chosen item laid open, the key row -- each a
# leaf painting into the rectangle the layout gives it; where it stands is
# the layout's, never counted here.

(import ../term/message :as msg)
(import ../util)
(import ../term/screen)
(import ./theme)
(import ./keys)
(import ./model :as m)
(import ./dialog)
(import ./composer)
(import ./transcript/layout :as lay)
(import ../ui/text)
(import ../ui/field)
(import ../ui/style)
(import ../ui/canvas)
(import ../ui/layout)
(import ../ui/panel)
(import ../ui/list)
(import ../ui/hints)
(import ../ui/hit)

# ------------------------------------------------------------ the canvas

(defn canvas-rows "CANVAS as row strings, each run of one ink styled once." [c]
  (canvas/rows c :profile (theme/effective-color-profile)))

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
  (hit/add (sheet :hits) row from to action hover))

(defn sheet-leaf
  "A part of the sheet: a ui/layout leaf (one row by default) of PROPS whose
  PAINT (fn [canvas x y w h]) draws it in the rectangle it is given."
  [props paint]
  (layout/leaf (merge @{:height 1} props {:paint (fn [c [x y w h] _] (paint c x y w h))})))

(defn sheet-lane
  "A lane of the sheet in GROUND, PROPS :width wide: filled, its first and
  last rows half blocks when EDGES, CHILDREN a column (PROPS :pad) between."
  [ground edges props & children]
  (defn edge [glyph]
    (sheet-leaf {} (fn [c x y w _]
                     (unless (= (theme/effective-color-profile) :none)
                       (canvas/write c x y (string/repeat glyph w) (sheet-ink nil :ground ground :edge true))))))
  (layout/column {:width (props :width)}
                 ;(if edges [(edge "▄")] [])
                 (panel/panel {:fill (sheet-ink nil :ground ground) :height :grow :pad (props :pad)} ;children)
                 ;(if edges [(edge "▀")] [])))

(defn sheet-box
  "[x y w h edges]: where a sheet asking WANT-W x WANT-H stands on a WIDTH x
  HEIGHT frame -- centred over the rows above the footer, a row and a margin
  clear of their edges -- or, under 50 columns or 16 rows, or WHOLE, or
  when the box would cut what the sheet NEEDS (its rows, at most WANT-H),
  every one of those rows from the top."
  [width height want-w want-h &named whole composer-rows need]
  # Clear of the composer's box too (its rows and two pads): over it, the
  # box peeked out around the sheet as a second frame.
  (def bottom (if (m/shell-footer? height) (- height 3 (+ 2 (or composer-rows 1))) height))
  # A sheet cut short beside the composer's idle rows (keys go to the
  # sheet) takes them instead, as a short window's does.
  (if (or whole (< width 50) (< bottom 16) (> (min want-h (or need 0)) (- bottom 2)))
    # Edgeless from the top, nothing peeks out around it: the composer's
    # rows (keys go to the sheet) are the list's too.
    [0 0 width (if (m/shell-footer? height) (- height 3) height) false]
    # A margin under ten columns shows a letter or two of each transcript
    # line beside the sheet: it takes the width instead, clear of the gutter.
    (let [fill (< (- width want-w) 20)
          box (layout/leaf {:width (if fill (- width 4) want-w) :height want-h})]
      (layout/arrange (layout/stack {:pad [1 (if fill 2 6)] :align :center} box)
                      [0 0 width bottom])
      [;(box :rect) true])))

(defn paint-sheet
  "SHEET for a WIDTH x HEIGHT frame, SIZE the [columns rows] it asks (and
  the rows its content needs, when known): WIDE
  builds it from 84 columns, STACKED narrower, each (fn [sheet edges width
  height]) answering its ui/layout tree; a part with a caret leaves it in the sheet's
  :caret.  [rows x y caret]."
  [model sheet width height size wide stacked]
  (def [x y w h edges] (sheet-box width height (size 0) (size 1) :whole (model :dialog-fullscreen)
                                   :composer-rows (m/composer-visible-rows model) :need (get size 2)))
  (put sheet :hits (hit/regions))
  (put sheet :stacked (< w 84))
  # Wide, the detail always shows: a detail opened while narrow is not
  # left open behind it, to eat the next Esc.
  (unless (sheet :stacked) (put sheet :open nil))
  (put sheet :caret nil)
  (def canvas (layout/render ((if (sheet :stacked) stacked wide) sheet edges w h) w h))
  (def caret (sheet :caret))
  [(canvas-rows canvas) x y (and caret [(+ x (caret 0)) (+ y (caret 1))])])

(defn query-caret
  "Where the caret stands in SHEET's query: where a key last left it while
  the query is still the text it left there, else at the end (a query set
  any other way: a paste, Esc's clear)."
  [sheet]
  (def query (or (sheet :query) ""))
  (def [text caret] (or (sheet :query-caret) [nil nil]))
  (if (= text query) (min caret (length query)) (length query)))

(defn search-field
  "SHEET's search field on GROUND: its query a column in, else PLACEHOLDER
  quiet; the caret where the query's keys left it, in SHEET's :caret."
  [sheet placeholder ground]
  (def query (sheet :query))
  (sheet-leaf {}
              (fn [c x y w _]
                (canvas/fill c x y w 1 (sheet-ink nil :ground ground))
                (if (pos? (length query))
                  (let [room (- w 3)
                        end (canvas/write c (inc x) y (text/clip-tail query room) (sheet-ink :composer :ground ground))
                        after (text/display-width (string/slice query (query-caret sheet)))]
                    # A query wider than the field shows its tail: the caret
                    # counts back from the end, not past the field's start.
                    (put sheet :caret [(max (inc x) (- end after)) y]))
                  (canvas/write c (inc x) y (text/clip placeholder (- w 3)) (sheet-ink :muted :ground ground))))))

(defn sheet-type-query
  "Whether key K edits SHEET's search query at its caret (ui/field): a
  printable character (a Space too); while a query is going,
  Backspace, Delete, Ctrl+U/W/K, Ctrl+A/E/B/F, Alt+B/F/D and, but on a
  stacked sheet (where they open and close the item), Left and Right.
  SEARCH gets the edited query."
  [model sheet k search]
  (def code (k :code))
  (def ctrl (msg/mod-contains (k :mod) msg/mod-ctrl))
  (def alt (msg/mod-contains (k :mod) msg/mod-alt))
  (def query (or (sheet :query) ""))
  (when (or (field/printable? code :ctrl ctrl :alt alt)
            (and (pos? (length query))
                 (or (index-of code [:backspace :delete])
                     (and ctrl (index-of code ["u" "w" "k" "a" "e" "b" "f"]))
                     (and alt (index-of code ["b" "f" "d"]))
                     (and (not (sheet :stacked)) (index-of code [:left :right])))))
    (def f @{:text query :caret (query-caret sheet)})
    (dialog/type-into model sheet f code keys/max-dialog-search-chars :ctrl ctrl :alt alt :search true)
    (unless (= (f :text) query) (search (f :text)))
    (put sheet :query-caret [(sheet :query) (f :caret)])
    true))

(defn space-acts?
  "Whether Space is SHEET's own key now rather than a space typed into its
  search: with no search typed, or on a row picked (the arrows, a click,
  Enter) since the search was last edited."
  [sheet]
  (def query (or (sheet :query) ""))
  (or (empty? query) (= query (sheet :picked-under))))

(defn sheet-keys
  "SHEET's keys: (:keys-for SHEET) where the sheet names its keys by what
  is chosen (nil falls back), else its :keys; ROOM, the columns its row
  has, when known."
  [sheet &opt room]
  (def keys (let [ks (or (when-let [f (sheet :keys-for)] (f sheet)) (sheet :keys))
                  # Stacked, the list alone shows: → lays the chosen row open, and says so,
                  ks (if (and (indexed? ks) (sheet :stacked) (not (sheet :open)) (sheet :detail)
                              (not (find |(and (indexed? $) (= "→" ($ 0))) ks)))
                       # First: narrow, the keys shed from the end (Esc kept), and
                       # the only way to the detail must not be the one shed; the
                       # row's own action is offered again on the detail's keys.
                       [["→" "details"] ;ks]
                       ks)]
              # Esc as the key handler takes it: stacked with the detail open,
              # back to the list, as ← is; else, while a query is typed, it clears that.
              (cond (not (indexed? ks)) ks
                    (and (sheet :stacked) (sheet :open))
                    (map |(if (and (indexed? $) (= "esc" ($ 0))) ["esc/←" "back"] $) ks)
                    (pos? (length (or (sheet :query) "")))
                    (map |(if (and (indexed? $) (= "esc" ($ 0))) ["esc" "clear search"] $) ks)
                    ks)))
  # Opened from a list Esc returns to, Esc's close says back, as a docked step's does.
  (def keys (if (and (sheet :returns) (indexed? keys))
              (map |(if (and (indexed? $) (= "esc" ($ 0)) (= "close" ($ 1))) ["esc" "back"] $) keys)
              keys))
  # With no row to act on, the keys that act on a row are left out, as a
  # docked picker's are.
  (def keys (if (and (indexed? (sheet :items)) keys
                     (or (empty? (sheet :items))
                         (and dialog/sheet-visible-hook (pos? (length (or (sheet :query) "")))
                              (empty? (dialog/sheet-visible-hook sheet)))))
              (filter |(not (and (indexed? $) (index-of ($ 0) ["space" "enter" "x" "r" "t" "l" "o" "ctrl+r" "f2" "i" "↑↓" "→" "del"]))) keys)
              keys))
  # A key a search takes as text is no key of the sheet's while it is typed.
  (def keys (if (and (indexed? keys) (pos? (length (or (sheet :query) ""))))
              (filter |(not (and (indexed? $) (or (= 1 (length ($ 0)))
                                                  (and (= "space" ($ 0)) (not (space-acts? sheet)))))) keys)
              keys))
  # A command typed into the search, where nothing answers it, is Enter's to run.
  (dialog/with-typed-command-key sheet keys room))

(defn key-row
  "SHEET's key row on GROUND, PROPS its leaf's (:pad): its keys as caps and
  words, as many whole as fit, and its flash [text tone] flush right; a cap
  naming a key is that key to click, its first where it names two."
  [sheet ground &opt props]
  (def flash (sheet :flash))
  (sheet-leaf (or props {})
              (fn [c x y w _]
                # A flash cut to the row is kept whole in the composer (settle-sheet).
                (put sheet :flash-cut (and flash (> (text/display-width (flash 0)) w)))
                (hints/paint c y x (+ x w) (sheet-keys sheet (- w (if flash (+ 2 (text/display-width (flash 0))) 0)))
                             :flash flash :flash-ink (and flash (flash 0) (sheet-ink (flash 1) :ground ground))
                             :cap-ink (sheet-ink :key-chip) :word-ink (sheet-ink :muted :ground ground)
                             :on-key (fn [key start end]
                                       (when (keys/hint-key-press key)
                                         (sheet-hit sheet y start end (fn [model sheet] (keys/hint-key-press key)))))))))

# ------------------------------------------------------------ the pointer

(defn sheet-target "The :action or :hover of the first target on frame cell X, Y (0-based)." [sheet x y which]
  (when-let [[rows left top] (sheet :layout)]
    (hit/at (sheet :hits) (- x left) (- y top) which)))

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

(defn say-done
  "TEXT, what an action of SHEET's came to: on its key row, or in the
  composer when the sheet was left meanwhile."
  [model sheet text]
  (if (= sheet (dialog/current model)) (sheet-flash sheet text :success :stays true)
    (composer/say-late model text)))

# ------------------------------------------------------------ the frame

(defn settle-sheet
  "Paint the open sheet for this WIDTH x HEIGHT frame, keep it for the
  overlay and the pointer, park the cursor.  Whether a sheet is open."
  [model width height]
  (def sheet (dialog/current model))
  (when (dialog/sheet? sheet)
    (put sheet :returns (truthy? (model :return-to)))
    # A failure said there is read until the next key.
    (when (and (sheet :failed) (> (or (model :key-epoch) 0) (sheet :failed)))
      (when (= :danger (get (sheet :flash) 1)) (put sheet :flash nil))
      (when (get (model :composer-status) :on-sheet) (composer/show-status model nil))
      (put sheet :failed nil))
    # A line said under this press (a pick made in a step the sheet opened,
    # the sheet back on the row it changed) is said on its key row: the
    # composer it was said in is behind the sheet.  One too wide for the
    # key row, cut there, stays whole in the composer, read after Esc.
    # Work under way is said there until it is done, but for what the sheet
    # says meanwhile.  How an outage goes is said over no failure, and stays
    # the composer's too: it keeps the refusal it was said over.
    (def status (dialog/press-status model))
    (def work (when (get status :work) status))
    (def outage (get status :outage))
    (def said (when (and status (not work) (not (status :on-sheet))
                         (not (and outage (= :danger (get (sheet :flash) 1)))))
                status))
    (when (and (sheet :work-flash) (= (sheet :flash) (sheet :work-flash)) (not work)) (put sheet :flash nil))
    (cond
      said
      (do (sheet-flash sheet (said :text) (cond outage :warning (said :error-p) :danger :success)
                       :stays (and (said :error-p) (not outage)))
        (when (said :error-p) (put sheet :failed (said :epoch))))
      (and work (or (nil? (sheet :flash)) (not= work (sheet :work))))
      (do (sheet-flash sheet (work :text) :muted :stays true)
        (put sheet :work-flash (sheet :flash))))
    (put sheet :work work)
    (defn paint [] (put sheet :flash-cut nil) ((sheet :paint) model sheet width height))
    (put sheet :failure nil)
    (var painted (paint))
    # Too wide for the key row, a failure is read whole in the detail.
    (when (and (sheet :flash-cut) (= :danger (get (sheet :flash) 1)))
      (put sheet :failure (get (sheet :flash) 0))
      (set painted (paint)))
    (def [rows x y cursor] painted)
    (when said
      (if (or outage (sheet :flash-cut))
        (do (put said :on-sheet true) (put said :held true))
        (composer/show-status model nil)))
    (put sheet :layout [rows x y (max 0 ;(map |(theme/text-display-width (text/strip-escapes $)) rows))])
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

(defn sheet-overlay
  "The open sheet's window as a paint over the frame's buffer, every cell
  outside it dimmed toward its ground; nil while no sheet is open."
  [model]
  (def sheet (dialog/current model))
  (def profile (theme/effective-color-profile))
  (when (and (dialog/sheet? sheet) (sheet :layout))
    (def [rows left top w] (sheet :layout))
    (def ground (or (lay/canvas-rgb) ((theme/style-for-tone :selection-ground) :bg)))
    (def ink ((theme/style-for-tone :foreground) :fg))
    (fn [buf]
      (when (and ground (index-of profile [:truecolor :ansi256]))
        (canvas/wash buf (canvas/spans-outside (buf :width) (buf :height) [left top w (length rows)])
                     :fg (fn [fg bg]
                           (theme/color-sgr (theme/blend-rgb (or (style/sgr-rgb fg) ink) (or (style/sgr-rgb bg) ground)
                                                             sheet-backdrop-light)
                                            true profile))))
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
  (def sheet (dialog/picker-dialog :title title :sheet true :hits (hit/regions) :flash nil :layout nil ;kvs))
  (dialog/set-dialog model sheet)
  sheet)

# ------------------------------------------------------------ a list sheet
# The shape the cells and generations sheets share (cells-sheet.lisp,
# generations.lisp): a list on a rail, the chosen item laid open beside it
# from 84 columns, one at a time narrower (Right opens it, Left goes back);
# a query typed narrows the list; the key row at the bottom.

(defn list-sheet-visible
  "SHEET's items its query keeps, best match first (a name's before a
  description's scattered letters), the list's order among equals; no
  headings while a query is typed.  The value a row shows (its badge)
  answers a search too, last; so does the heading a row stands under
  (`channel': Telegram, Slack, Discord), after every row found by its own
  words."
  [sheet]
  (def q (dialog/query-words (sheet :query)))
  (def items (sheet :items))
  (if (empty? q) items
    (do
      (def own @[])
      (def under @[])
      (var section "")
      (each it items
        (if (it :heading) (set section (or (it :label) ""))
          (let [fields [(it :label) (or (it :search) "") (get-in it [:badge 0] "")]]
            (cond (keys/search-score q fields) (array/push own [it fields])
                  (keys/search-score q [;fields section]) (array/push under [it [;fields section]])))))
      (defn ranked [found] (map first (list/rank found q |($ 1))))
      (array/concat (ranked own) (ranked under)))))

(set dialog/sheet-visible-hook list-sheet-visible)

(defn list-sheet-chosen "The item the selection rests on, or nil." [sheet]
  (def v (list-sheet-visible sheet))
  (get v (min (sheet :sel) (dec (length v)))))

(defn- list-sheet-pick
  "The operator chose the row the selection rests on: a search that still
  shows it keeps it, and Space acts on it until the search is edited."
  [sheet]
  (put sheet :picked (list-sheet-chosen sheet))
  (put sheet :picked-under (sheet :query)))

(defn list-sheet-move
  "Move the selection DELTA items, past headings, clamped; WRAP, a step of
  one past either end comes round to the other, as in the pickers."
  [sheet delta &opt wrap]
  (def v (list-sheet-visible sheet))
  (def n (length v))
  (when (pos? n)
    (def first-row (or (find-index |(not ($ :heading)) v) 0))
    (def last-row (or (last (seq [[i it] :pairs v :when (not (it :heading))] i)) (dec n)))
    (var at (max 0 (min (dec n) (+ (sheet :sel) delta))))
    (when (and wrap (= 1 (math/abs delta)))
      (cond (and (neg? delta) (<= (sheet :sel) first-row)) (set at last-row)
            (and (pos? delta) (>= (sheet :sel) last-row)) (set at first-row)))
    (def step (if (neg? delta) -1 1))
    (while (and (get v at) ((v at) :heading) (< -1 (+ at step) n)) (+= at step))
    (when (and (get v at) ((v at) :heading))
      (set at first-row))
    (put sheet :sel at)
    # A move up onto the list's top row brings the headings just over it
    # into view ("Models" above "Default model"), as one that scrolls does
    # (list/paint); on the first row they all show ("General" above it).
    (when-let [h (and (neg? delta) (<= at (or (sheet :offset) 0)) (get (sheet :list-rect) 3))]
      (put sheet :offset (list/headings-above v at at h)))
    (when (= at first-row) (put sheet :offset 0))
    (put sheet :detail-offset 0)))

(defn- paint-item [canvas x r w item selected ground]
  (def g (if selected (sheet-ground :panel-lift) ground))
  # With no colour the chosen row's lift is gone and bold is the headings'
  # weight: the label steps one column past the caret instead, in plain
  # weight, as a picker's `› ' row does, so it never reads as a heading.
  (def plain (and selected (= :none (theme/effective-color-profile))))
  (when selected
    (canvas/fill canvas x r w 1 (sheet-ink nil :ground g))
    # The lift may not show (16 colours, none, or a light palette where it
    # is a shade off the rail): the caret says which row it is, always.
    (canvas/write canvas x r list/selected-mark (unless plain (sheet-ink :dialog-accent :ground g))))
  (if (item :heading)
    (canvas/write canvas (inc x) r (item :label) (sheet-ink :muted :ground ground :bold true) (+ x w))
    (do
      # The label stays whole and a long value gives way (`Default model
      # anthropic · claude-…'); only a value with no room left cuts the label.
      (def lw (theme/text-display-width (item :label)))
      # Two columns between the label and its value, so the two never read as one phrase.
      (def room (- w 4 lw))
      # A value of parts (`1 connected · 1 local') keeps the leading ones
      # that fit whole, and is cut only when not even its first one does.
      # With under 4 columns left beside the label the value takes the
      # label's place, never the caret's: it ends one column past it.
      (def fit (if (>= room 4) room (max 1 (- w 2))))
      (def badge (when-let [b (item :badge)]
                   (if (> (theme/text-display-width (b 0)) fit)
                     [(or (find |(<= (theme/text-display-width $) fit) (dialog/detail-heads (b 0)))
                          (text/clip (b 0) fit))
                      (b 1)]
                     b)))
      (def bw (if badge (+ 1 (theme/text-display-width (badge 0))) 0))
      (def lx (if plain 2 1))
      (canvas/write canvas (+ x lx) r (text/clip (item :label) (max 1 (- w 1 lx bw)))
                  (sheet-ink (or (item :tone) :foreground) :ground g :bold (and selected (not plain))))
      (when badge
        (canvas/write canvas (- (+ x w) bw) r (badge 0) (sheet-ink (badge 1) :ground g))))))

(defn- whole-lines
  "PARAGRAPHS, [TEXT TONE] each, wrapped to W columns in at most H rows, as
  [LINE TONE] rows: those that fit whole, from the first on, so that none
  stops mid-sentence; a first one taller than H is cut, an … at its end."
  [paragraphs w h]
  (def rows @[])
  (each [words tone] paragraphs
    (def lines (if (empty? words) [""] (theme/wrapped-lines words w)))
    (def whole (<= (+ (length rows) (length lines)) h))
    (when (or whole (empty? rows))
      (array/concat rows (map |[$ tone] (theme/cap-lines lines (max 0 h) w))))
    (unless whole (break)))
  rows)

(defn- detail
  "The chosen item laid open on GROUND: its label, its lines wrapped and
  scrolled, a scroll mark in its last column.  The blank under the label
  and the blank lines between its lines stay only while every line then
  fits whole; otherwise the rows go to what the item says, so a taller
  pane never shows less."
  [sheet ground &opt props]
  (sheet-leaf
    (merge {:height :grow} (or props {}))
    (fn [canvas x top w h]
      (def w (dec w))
      # ROWS, [TEXT TONE] each a row, as they stand: spaced when they fit
      # whole under the label and its blank, else with no blank at all.
      (defn fitted [rows]
        (if (<= (length rows) (- h 2))
          [2 rows]
          [1 (filter |(not (empty? ($ 0))) rows)]))
      # Nothing to lay open: the sheet's :empty-detail, [TITLE [TEXT TONE]...],
      # says in the wide pane what the list's column only names.
      (when-let [[title & lines] (and (empty? (list-sheet-visible sheet)) (sheet :empty-detail))]
        (canvas/write canvas x top (text/clip title w) (sheet-ink :title :ground ground :bold true))
        (def [gap rows] (fitted (whole-lines lines w math/inf)))
        (eachp [i [text tone]] (if (<= (length rows) (- h gap)) rows
                                 (whole-lines (filter |(not (empty? ($ 0))) lines) w (- h gap)))
          (canvas/write canvas x (+ top gap i) text (sheet-ink (or tone :foreground) :ground ground))))
      (when-let [item (list-sheet-chosen sheet)]
        (canvas/write canvas x top (text/clip (item :label) w) (sheet-ink :title :ground ground :bold true))
        # A line [LEAD TONE PATH] names a folder: the path is cut by its
        # end to the pane (`/…/cells/channel-kit'), never broken mid-name.
        (def [gap lines] (fitted (mapcat (fn [[t tone path]]
                                           (cond
                                             path [[(string t (text/clip-path path (max 8 (- w (theme/text-display-width t))))) tone]]
                                             (empty? t) [["" tone]]
                                             (map |[$ tone] (theme/wrapped-lines t w))))
                                         [;(if-let [why (sheet :failure)] [[why :danger] ["" nil]] [])
                                          ;(or ((sheet :detail) item) [])])))
        (def room (- h gap))
        (def offset (max 0 (min (sheet :detail-offset) (- (length lines) room))))
        (put sheet :detail-offset offset)
        (for i 0 (min room (- (length lines) offset))
          (def [text tone] (lines (+ offset i)))
          (canvas/write canvas x (+ top gap i) text (sheet-ink (or tone :foreground) :ground ground)))
        (list/scroll-marks canvas (+ x w) (+ top gap) (+ top h -1) offset room (length lines) (sheet-ink :muted :ground ground))))))

(defn- item-list
  "The items on GROUND, the chosen lifted, each a row to click; while there
  are none, the empty label wrapped.  The sheet's :note (`Reading the
  cells…'), while it stands, is read under them, or alone where none shows."
  [sheet ground &opt props whole]
  (sheet-leaf
    (merge {:height :grow} (or props {}))
    (fn [canvas x top w h]
      # Where the list lies, for the wheel: over it, the wheel moves the
      # selection; elsewhere it scrolls the detail.
      (put sheet :list-rect [x top w h])
      (def v (list-sheet-visible sheet))
      (def sel (min (sheet :sel) (dec (length v))))
      # Why the items are not all there: under them, or in their place.
      (def note (sheet :note))
      (def n (min h (length v)))
      (when (and note (< 0 n h))
        (eachp [i [line]] (whole-lines [[note]] (dec w) (- h n))
          (canvas/write canvas (inc x) (+ top n i) line (sheet-ink :muted :ground ground))))
      (when (empty? v)
        # WHOLE, the one pane a narrow sheet has: the empty detail's words
        # too, which the wide one lays beside the list.
        (def query (or (sheet :query) ""))
        (def label (cond
                     note note
                     # Items there, none matching: the search, not the list, is empty.
                     (and (not (empty? query)) (not (empty? (or (sheet :items) []))))
                     (dialog/no-match-text query)
                     (sheet :empty-label)))
        (def more (if (and whole (= label (sheet :empty-label)))
                    (filter |(not (empty? ($ 0))) (drop 1 (or (sheet :empty-detail) [])))
                    []))
        (def named (whole-lines [[label]] (dec w) h))
        (eachp [i [line]] [;named ;(whole-lines more (dec w) (- h (length named)))]
          (canvas/write canvas (inc x) (+ top i) line (sheet-ink :muted :ground ground))))
      (put sheet :offset
           (list/paint canvas x top w h (length v) sel (sheet :offset)
                       (fn [at r selected]
                         # The last column is kept for the ▴/▾ marks, apart
                         # from the values, scrolling or not: a search that
                         # makes the list fit leaves the values where they were.
                         (paint-item canvas x r (dec w) (v at) selected ground)
                         # A heading is no row to choose: a click on it does nothing,
                         # as the arrows pass it by.
                         (unless ((v at) :heading)
                         (sheet-hit sheet r x (+ x w)
                                    (fn [model sheet]
                                      # A click on the row already chosen acts as Enter does,
                                      # as one click runs a picker's row (a first only chooses,
                                      # so no click acts by accident); with no Enter, a
                                      # stacked sheet lays the row open.
                                      (def again (and (= at (sheet :sel)) (not (sheet :open))))
                                      (put sheet :sel at) (put sheet :detail-offset 0)
                                      (list-sheet-pick sheet)
                                      (when again
                                        (if (find |(and (indexed? $) (= "enter" ($ 0))) (or (sheet-keys sheet) []))
                                          @{:type :key :code :enter :mod 0 :text ""}
                                          (when (sheet :stacked) (put sheet :open true) nil)))))))
                       :marks-ink (sheet-ink :muted :ground ground) :items v)))))

(defn- rail-width
  "The rail's columns at a sheet WIDTH wide: a third (36 at most), or as
  much as its title or its widest row asks -- a label and its value whole --
  up to half."
  [sheet width]
  (def base (min 36 (math/floor (/ width 3))))
  # The title stands a column in from the rows' marks, and as far from the edge.
  (def asks (max (+ 2 (theme/text-display-width (sheet :title)))
                 ;(seq [item :in (or (sheet :items) [])]
                      (+ (theme/text-display-width (or (item :label) ""))
                         (if (item :heading) 1 4)
                         (if-let [b (item :badge)] (+ 1 (theme/text-display-width (b 0))) 0)))))
  # The lane's own padding, a column each side.
  (max base (min (+ asks 2) (math/floor (/ width 2)))))

(defn- list-sheet-wide
  "From 84 columns: the title, the search field and the list on a rail a
  third of the sheet wide (36 at most, more while a row asks for it), the
  chosen item and the key row in the pane beside it."
  [sheet edges width height]
  (def [rail pane] [(sheet-ground :sheet-rail) (sheet-ground :sheet)])
  (layout/row {}
    (sheet-lane rail edges {:width (rail-width sheet width) :pad [1 1 2 1]}
        (sheet-leaf {:pad [0 1]}
                    (fn [c x y w _]
                      (canvas/write c x y (text/clip-at-word (sheet :title) w) (sheet-ink :title :ground rail :bold true))))
        (layout/space :height 1)
        (search-field sheet (let [p (sheet :search-placeholder)] (if (pos? (length p)) p "Type to search…"))
                      (sheet-ground :composer))
        (layout/space :height 1)
        (item-list sheet rail))
    (sheet-lane pane edges {:width :grow :pad [1 2 0 3]}
        (detail sheet pane)
        (layout/space :height 2)
        (key-row sheet pane {:pad [0 1 0 0]}))))

(defn- list-sheet-stacked
  "Narrower: one pane -- the title (and a query typed) over the list, or the
  chosen item laid open -- and the key row."
  [sheet edges width height]
  (def pane (sheet-ground :sheet))
  (def pad (if (>= width 60) 3 2))
  (defn header [c x y w _]
    (canvas/write c x y (sheet :title) (sheet-ink :title :ground pane :bold true))
    # No query yet: the search the wide sheet shows as a field is named, room permitting.
    (def after (+ x (theme/text-display-width (sheet :title)) 2))
    (when (and (empty? (sheet :query)) (not (empty? (or (sheet :items) [])))
               (<= (+ after (length "type to search")) (+ x w (- pad))))
      (canvas/write c after y "type to search" (sheet-ink :muted :ground pane)))
    (when (pos? (length (sheet :query)))
      (def at (canvas/write c (+ x (theme/text-display-width (sheet :title)) 2) y "Search " (sheet-ink :muted :ground pane)))
      (canvas/write c at y (text/clip-tail (sheet :query) (max 1 (- w pad 20))) (sheet-ink :foreground :ground pane))))
  # A row clear above and below the parts from 20 rows inside the edges.
  (sheet-lane pane edges {:width :grow :pad (if (and edges (>= height 22)) [1 0] 0)}
    ;(if (sheet :open)
       # Down to the key row, as the list it stands in for: a short
       # window's text gets every row before it scrolls.
       [(detail sheet pane {:pad [0 (dec pad) 0 pad]})]
       [(sheet-leaf {:pad [0 0 0 pad]} header)
        # Under ten rows the list takes the blank under the title: a row
        # of the list is worth more there than the air.
        ;(if (>= height 10) [(layout/space :height 1)] [])
        (item-list sheet pane {:pad [0 (dec pad)]} true)])
    (key-row sheet pane {:pad [0 pad]})))

(defn- list-sheet-search
  "SHEET's search edited to Q, a key's or a paste's: the list narrowed to it."
  [sheet q]
  # The row it rested on stays while the new words still show it, if the
  # operator picked it, the search was cleared or widened, or it asks for
  # the same words (a stray Space); else the best match.  Fewer characters
  # anywhere (the caret moves) widen it.
  (def widened (or (< (length q) (length (sheet :query)))
                   (= (dialog/query-words q) (dialog/query-words (sheet :query)))))
  # Out of a search nothing matched, the pick comes back.
  (def chosen (let [c (list-sheet-chosen sheet)]
                (if c
                  (and (or widened (= c (sheet :picked))) c)
                  (and widened (sheet :picked)))))
  (put sheet :query q)
  (put sheet :sel (or (and chosen (find-index |(= $ chosen) (list-sheet-visible sheet))) 0))
  (list-sheet-move sheet 0)
  # Stacked, the open detail hides the list: typing goes back to it, the
  # search and what it found in view, rather than swap the detail unseen.
  (when (sheet :stacked) (put sheet :open nil)))

(defn list-sheet-key
  "The list sheet's keys: ON-KEY first (truthy when it took K), then the
  selection, the detail's scroll, Right/Left, Enter, Space (space-acts?),
  the query, Esc."
  [model sheet k]
  (def code (k :code))
  (cond
    (and (sheet :on-key) ((sheet :on-key) model sheet k)) nil
    # Stacked, the open detail stands where the list was: the arrows scroll
    # it (← goes back to the list to move between items).
    (and (sheet :stacked) (sheet :open) (index-of code [:up :down :page-up :page-down :home :end]))
    (put sheet :detail-offset (case code :home 0 :end 100000
                                (max 0 (+ (sheet :detail-offset) (case code :up -1 :down 1 :page-up -10 10)))))
    # A row moved to is the operator's pick: a search that still shows it
    # keeps it (else the search seats its best match).
    (index-of code [:up :down :page-up :page-down :home :end])
    (do (list-sheet-move sheet (case code :up -1 :down 1 :page-up -10 :page-down 10
                                 # Home and End reach the ends, as in the pickers.
                                 :home (- (length (list-sheet-visible sheet)))
                                 (length (list-sheet-visible sheet)))
                          (index-of code [:up :down]))
      (list-sheet-pick sheet))
    # With nothing found there is no item to lay open: → is left to the search.
    (and (= code :right) (sheet :stacked) (not (sheet :open)) (list-sheet-chosen sheet)) (put sheet :open true)
    (and (= code :left) (sheet :open)) (put sheet :open nil)
    (and (= code :enter) (sheet :on-enter)) (when-let [i (list-sheet-chosen sheet)]
                                                (list-sheet-pick sheet)
                                                ((sheet :on-enter) model sheet i))
    # In a search a space is one of its words, unless the row is picked.
    (and (= code " ") (sheet :on-space) (space-acts? sheet)) (when-let [i (list-sheet-chosen sheet)] ((sheet :on-space) model sheet i))
    (sheet-type-query model sheet k |(list-sheet-search sheet $)) nil
    (= code :escape)
    # Stacked, the detail stands where the list was: Esc goes back to the
    # list first.  The search cleared, the selection stays on its item.
    (cond (and (sheet :stacked) (sheet :open)) (put sheet :open nil)
          (pos? (length (sheet :query)))
          (let [chosen (list-sheet-chosen sheet)]
            (put sheet :query "")
            (put sheet :sel (or (and chosen (find-index |(= $ chosen) (sheet :items))) 0))
            (list-sheet-move sheet 0))
          (sheet :open) (put sheet :open nil)
          (dialog/dismiss-dialog model (sheet :on-cancel)))))

(defn open-list-sheet
  "A list sheet titled TITLE: ITEMS ({:label :badge :tone :heading ...}),
  DETAIL (fn [item] -> [[text tone] ...]), KEYS for the key row, and
  :on-enter :on-space :on-key (fn [model sheet item-or-key]) and
  :search-placeholder (what the empty search field says: `Type to search
  jobs…') among KVS."
  [model title items detail keys & kvs]
  (def sheet (open-sheet model title
                         :items items :detail detail :keys keys :sel 0 :offset 0 :detail-offset 0
                         :query "" :open nil :empty-label "Nothing here" ;kvs))
  (put sheet :paint (fn [model sheet width height]
                      # Every item and the rows round the list: the wide
                      # sheet's title, search and their blanks, its pads
                      # and its edges.
                      (paint-sheet model sheet width height [110 32 (+ 9 (length (or (sheet :items) [])))]
                                   list-sheet-wide list-sheet-stacked)))
  (put sheet :key list-sheet-key)
  (put sheet :paste (fn [model sheet line]
                      (def f @{:text (sheet :query) :caret (query-caret sheet)})
                      (dialog/insert-said model sheet f line keys/max-dialog-search-chars :search true :pasted true)
                      (list-sheet-search sheet (f :text))
                      (put sheet :query-caret [(sheet :query) (f :caret)])))
  (put sheet :wheel (fn [model sheet delta x y]
                      (def [lx ly lw lh] (or (sheet :list-rect) [-1 -1 0 0]))
                      # X, Y are the frame's cells; the rect is the sheet's.
                      (def [_ left top] (or (sheet :layout) [nil 0 0]))
                      (def [sx sy] [(- x left) (- y top)])
                      (if (and (not (sheet :open)) (<= lx sx (+ lx lw -1)) (<= ly sy (+ ly lh -1)))
                        (list-sheet-move sheet delta)
                        (put sheet :detail-offset (max 0 (+ (sheet :detail-offset) delta))))))
  (list-sheet-move sheet 0)
  sheet)
