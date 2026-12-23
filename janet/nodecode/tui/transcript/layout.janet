# layout.janet -- the display policy: transcript rows to logical lines, logical
# lines to painted rows, rows to display blocks, blocks to the line table the
# band scrolls.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/transcript/layout.lisp (paint segments, the wrap with its
# gutters, hangs and grounds), cards.lisp (row chrome: the per-kind table),
# groups.lisp (the Standard viewport's per-turn work trail, the projection
# and the transcript rhythm) and the timestamp stamping of timestamps.lisp.
#
# Built from the UI library's components (docs/ui.md): a transcript line
# is an element (`line-node`) whose rows are bars -- the gutter and words
# in the left lane, a message's clock in the right -- on the ground of its
# fill; a row's block is its lines' own rows one under another, which each
# line keeps, so an arriving reply lays out only its new lines; a run's card
# is a panel headed by its title, its rows and plain twins out of
# layout/strings, and where a call's rows stand is read off the arranged
# lines.
#
# Render-scope state lives in the `scope` table, set by the model before a
# projection (upstream binds specials): :detail (:standard / :developer),
# :expanded (the expand key of the one clicked-open card or run), :folds
# (the blocks a click flipped from the level's default), :hover-row and
# :hover-target.
#
# A card and a run's listed line are worded by the tool-activity engine
# (./activity, upstream engine/tool-summary.lisp): `Read src/x.janet',
# `Searched 'peg'', a cell's tool by its name and arguments.  Edit diffs
# are not drawn.

(import ../theme)
(import ../../ui/text)
(import ../format)
(import ./markdown :as md)
(import ./ingest :as ig)
(import ../../activity)
(import ./pictures)
(import ./fades)
(import ../prompt-highlight :as hl)
(import ../../json)
(import ../../util)
(import ../../ui/layout)
(import ../../ui/bar)
(import ../../ui/panel)

(def scope
  "Render-scope state: :detail, :expanded, :folds (the flipped folds),
  :hover-row, :hover-target,
  :image-protocol (how the terminal takes a picture, which reserves bands),
  :fades (places fade: a terminal paints), :on-fault (fn [err fiber]) (told
  of a row that raised as it was laid out), :live-turn (the running turn)
  and :now-ms (the wall clock a running call's time counts to; none, no
  time while it runs)."
  @{:detail :standard :expanded nil :folds nil :hover-row nil :hover-target nil})

(def lline md/lline)
(def mspan md/mspan)
(def seg md/seg)

(defn- tabbed-lines "TEXT's lines, each as md/tabbed-line gives it." [text stop]
  (map |(md/tabbed-line $ stop) (string/split "\n" text)))

(defn copy-lline "A copy of LINE with KVS replaced." [line & kvs]
  (def c (table/clone line))
  (each [k v] (partition 2 kvs) (put c k v))
  c)

# ------------------------------------------------------------------- painting

(defn canvas-fill-bg "The canvas RGB, or nil under :none." []
  (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone :background) :bg)))

(defn canvas-rgb "The rgb a cell with no ground of its own shows." []
  ((theme/style-for-tone :background) :bg))

(defn grounds-shown? "Whether an answer's grounds paint (256 colours and more)." []
  (truthy? (index-of (theme/effective-color-profile) [:truecolor :ansi256])))

(defn osc8-wrap "CONTENT wrapped in the OSC-8 hyperlink pair for URL." [content url]
  (def clean (string/join (seq [b :in url :when (and (>= b 32) (not= b 127))] (string/from-bytes b)) ""))
  (string "\e]8;;" clean "\e\\" content "\e]8;;\e\\"))

(defn seg-render
  "Paint SEG over FILL-BG; SHADOW lays the shadow over the finished style."
  [s fill-bg &named force-bg shadow]
  (def tone (or (s :tone) :foreground))
  (def session-id? (= tone :session-id))
  (var style (theme/style-for-tone (if session-id? :session-title tone)))
  (when session-id?
    (def fg (style :fg))
    (def bg (or (style :bg) ((theme/style-for-tone :background) :bg)))
    (when (and fg bg) (set style (theme/style-with style :fg (theme/blend-rgb fg bg 63)))))
  (when (s :dim) (set style (theme/dim-style style)))
  (when (or (s :bold) (s :italic) (s :underline) (s :strike))
    (set style (theme/style-with style :bold (or (s :bold) (style :bold)) :italic (or (s :italic) (style :italic))
                                 :underline (or (s :underline) (style :underline)) :strike (or (s :strike) (style :strike)))))
  (when (and (s :ground) (not (s :dim)) (not shadow) (grounds-shown?))
    (set style (theme/style-with style :bg ((theme/style-for-tone (s :ground)) :bg))))
  (when (and fill-bg (or force-bg (nil? (style :bg)))) (set style (theme/style-with style :bg fill-bg)))
  (when (and shadow (not= tone :thought)) (set style (theme/shadow-style style)))
  (def painted (theme/styled (s :text) style))
  (if (and (bytes? (s :link)) (theme/hyperlinks?))
    (osc8-wrap painted (s :link))
    painted))

(def segs-text "The plain text SEGS paint (ui/text)." text/segs-text)
(def segs-display-width "Columns SEGS occupy (ui/text)." text/segs-width)
(def spaces "COUNT spaces (ui/text)." text/spaces)

(defn blank-frame-row "A full-WIDTH canvas row." [width bg]
  (if bg (theme/styled (spaces width) (theme/vstyle :bg bg)) (spaces width)))

(def plain-frame-row
  "ROW with its escape sequences removed: the characters a display column
  indexes, and what a copy carries (ui/text)."
  text/strip-escapes)

(defn pad-frame-row "CONTENT, USED columns wide, padded to WIDTH with canvas cells." [content used width bg]
  (def pad (- width used))
  (if (pos? pad) (string content (blank-frame-row pad bg)) content))

(def clip-segs
  "SEGS when they fit WIDTH, else the longest prefix that does, MARK (an …)
  painted at the cut when it fits (ui/text)."
  text/clip-segs)

(def- pens @{})

(defn pen
  "The ui/layout pen the TUI's rows paint with over BG: segs by
  `seg-render` (FORCE lays BG under every tone, SHADOW lays the shadow over
  each), blanks and pads as canvas cells.  LINES paints as a transcript
  line does: no pad without a BG, a row nothing paints empty (\"\").  A
  panel's ground gets the pen forced onto it; a line's ground, {:bg
  :shadow}, the pen of its fill and shadow."
  [bg &named force lines shadow]
  (def k [bg force lines shadow (theme/effective-color-profile)])
  (or (pens k)
      (let [blanks @{}
            blank (fn [n] (or (blanks n) (let [b (blank-frame-row n bg)] (put blanks n b) b)))
            p @{:seg (fn [s] (seg-render s bg :force-bg force :shadow shadow))
                :blank blank
                :pad (if (and lines (nil? bg)) (fn [_] "") blank)
                :empty (if lines (fn [_] "") blank)
                :on (fn [ground]
                      (if (dictionary? ground)
                        (pen (ground :bg) :lines lines :shadow (ground :shadow))
                        (pen ground :force true :lines lines)))}]
        (put pens k p)
        p)))

(defn render-row
  "One painted row, a bar of PREFIX-SEGS and BODY-SEGS cut with an … to
  WIDTH; a fill paints to WIDTH."
  [prefix-segs body-segs fill-bg width &named shadow]
  (bar/render (bar/fit [;prefix-segs ;body-segs] nil width) width (pen fill-bg :lines true :shadow shadow)))

(defn- spans-in-order "LINE's painted spans by their start." [line]
  (sort-by |($ :start) (filter |(nil? ($ :source)) (line :spans))))

(defn- line-source
  "What a copy takes for LINE's bytes where it is not what they hold: [start
  end source hidden] by their start, SOURCE \"\" for what it leaves behind,
  HIDDEN what is not painted either (Markdown's markers)."
  [line]
  (sort-by first (seq [s :in (line :spans) :when (or (s :hidden) (s :source))]
                   [(s :start) (s :end) (or (s :source) "") (s :hidden)])))

(defn source-index
  "The byte of a row's line its display COLUMN shows, FACTS the row's
  (`plain-facts`): the row's first left of its words, its end past them."
  [{:source [text subs from to left]} column]
  (def hidden (filter |($ 3) subs))
  (var acc left) (var i from) (var k 0)
  (while (and (< i to) (< acc column))
    (while (and (< k (length hidden)) (<= ((hidden k) 1) i)) (++ k))
    (if (and (< k (length hidden)) (<= ((hidden k) 0) i))
      (set i ((hidden k) 1))
      (let [[w n] (theme/char-width-at text i)] (+= acc w) (+= i n))))
  (min i to))

(defn source-slice
  "What a copy takes for bytes [FROM TO) of the line of the row FACTS are of:
  its source's characters.  A tab cut through is the blanks taken of it."
  [{:source [text subs]} from to]
  (def out @"")
  (var at from)
  (each [s e source] subs
    (def a (max at s))
    (def b (min to e))
    (when (< a b)
      (buffer/push out (string/slice text at a)
                   (if (or (empty? source) (and (= a s) (= b e))) source (string/slice text a b)))
      (set at b)))
  (string (buffer/push out (string/slice text at to))))

(defn fragment-segs
  "Paint segments for the fragment [S E) of LINE: spans styled, hidden marker
  runs skipped, unspanned runs in the line's base style.  One after
  another down a line, its rows share SPANS, the line's in order, and read
  them from the FROMth on: those before it end above S."
  [line s e &opt spans from]
  (def spans (or spans (spans-in-order line)))
  (def text (line :text))
  (def out @[])
  (var pos s)
  (defn run [from to &opt span]
    (def span (or span {}))
    (when (< from to)
      (array/push out (seg :text (string/slice text from to)
                           :tone (or (span :tone) (line :tone))
                           :bold (or (span :bold) (line :bold))
                           :italic (or (span :italic) (line :italic))
                           :dim (or (span :dim) (line :dim))
                           :underline (or (span :underline) (line :underline)
                                          (and (scope :hover-target) (= (span :link) (scope :hover-target))))
                           :strike (span :strike) :link (span :link) :ground (span :ground)
                           :glint (span :glint)))))
  (loop [i :range [(or from 0) (length spans)] :let [span (spans i)] :while (< (span :start) e)]
    (def ss (max s (span :start)))
    (def se (min e (span :end)))
    (when (< ss se)
      (when (< pos ss) (run pos ss))
      (unless (span :hidden) (run (max pos ss) se span))
      (set pos (max pos se))))
  (run pos e)
  out)

(def aside-min-width "Narrowest frame a line's aside stands in." 40)

(defn- fragments-at
  "LINE's rows (MOST of them, or all) as [start end] byte ranges, its first
  row FW columns wide and the rest CW, and the bytes its hidden spans take
  out (or nil)."
  [line fw cw &opt most]
  (def text (line :text))
  (var hidden nil)
  (each span (line :spans)
    (when (span :hidden)
      (unless hidden (set hidden (array/new-filled (length text) false)))
      (for i (span :start) (min (span :end) (length text)) (put hidden i true))))
  [(theme/break-fragments text fw cw :soft true :hidden hidden :glued (line :glued) :most most) hidden])

(defn- continuation-width "Columns LINE's rows after its first wrap at, at WIDTH." [line width]
  (def [_ _ _ cont-indent] (theme/body-gutter (line :role)))
  (max 1 (- width cont-indent (or (line :hang) 0) theme/transcript-right-padding)))

(defn- aside-fits?
  "Whether an aside reading TEXT stands at the right of LINE's first row at
  WIDTH: a frame 40 wide at least, and the words that land on that row
  beside it (all of the line, or half its columns at least), so a dated
  stamp never leaves a word or two beside it.  A MARK (a word that says
  what the row is) stands on a narrower frame too, by the words' rule alone."
  [line text width &opt mark]
  (def room (- width ((theme/body-gutter (line :role)) 2) theme/transcript-right-padding))
  (def fw (- room 2 (theme/text-display-width text)))
  (and (or mark (>= width aside-min-width))
       (>= fw (div room 2))
       (let [[frags hidden] (fragments-at line (max 1 fw) (continuation-width line width) 2)
             [s e] (first frags)
             shown (string/trimr (string/slice (line :text) s e))]
         (or (< (length frags) 2)
             (>= (- (theme/text-display-width shown)
                    (if hidden (count truthy? (array/slice hidden s (+ s (length shown)))) 0))
                 (div room 2))))))

(defn lline-aside-shown [line width]
  (def aside (line :aside))
  (and aside (aside-fits? line (aside :text) width (aside :mark)) aside))

(defn lline-widths "[first-row-width continuation-width] for LINE at WIDTH." [line width]
  (def [_ _ first-indent _] (theme/body-gutter (line :role)))
  (def aside (lline-aside-shown line width))
  [(max 1 (- width first-indent theme/transcript-right-padding
             (if aside (+ 2 (theme/text-display-width (aside :text))) 0)))
   (continuation-width line width)])

(defn lline-fragments "LINE's rows at WIDTH as [start end] byte ranges." [line width]
  (def [fw cw] (lline-widths line width))
  ((fragments-at line fw cw) 0))

# The side tables below hang facts on a laid-out painted row, as
# upstream's do on the row object (eq, weak keys).  A Janet table compares
# strings by value and keeps the first key object it was given, so each row
# is interned (`shared-row`): equal rows are one string, the one the line
# caches hold, and an entry lives exactly as long as some cached line still
# lays out that row.  What a click or a copy reads of a plain row (its
# links, the blanks its wrap took out, its clock) differs between equal
# rows, so it is no table's: it rides with the row, the row's facts
# (`plain-facts`), a lane beside the plain rows.

(def- interned-rows (table/weak 256))

(defn- shared-row
  "ROW, or the equal row string already laid out and still held: one object
  for equal rows, so a side table's key is the row every cache shows."
  [row]
  (or (interned-rows row) (do (put interned-rows row row) row)))

(defn- plain-facts
  "A plain row's facts, or nil when it has none: :links [[start end
  target] ...] the byte ranges of its links (how a click finds the link
  under it), :continues the blanks its wrap took out between it and the
  row above, :source [text subs from to left] what a copy reads its words
  from: its line's text, what stands for its source there (`line-source`),
  the bytes the row shows and the column they start at, :aside the
  aside (a message's clock) at its right end, which a copy leaves behind,
  :follows true where the row reads only with the one above (the lline's
  :follows: a table row's wrapped tail, a rule between rows), which a
  window cut at its top does not open on, :headed true where the row
  reads under a header further up (the lline's :headed: a table's body
  row), which a window cut at its top opens on under a count of the rows
  above, :cells [tail pieces] on each line of a table row that wraps in
  its cells, TAIL true under its first, and each cell's piece there
  (markdown's cell-piece)."
  [links continues aside follows headed &opt source cells]
  (unless (and (empty? links) (nil? continues) (nil? aside) (not follows) (not headed) (nil? source))
    {:links links :continues continues :aside aside :follows follows :headed headed :source source :cells cells}))

(def ember-line
  "Painted transcript row -> the running call its words list: how the
  frame's ember finds a running line on screen."
  (table/weak-keys 64))

(def row-glints
  "Painted transcript row -> [[X0 X1 AT] ...]: the cells of each chip it
  carries that arrived while its message streamed, and the time it did, so
  the frame's glint finds it on screen."
  (table/weak-keys 64))

(def fade-line
  "Painted transcript row -> the fade of the place it stands in, so the
  frame's fade finds it on screen."
  (table/weak-keys 256))

(defn gutter-mark?
  "Whether the one-glyph string CH is a mark the transcript's gutter paints:
  a role's mark, the ▌ edge or the ↦ a wrapped line goes on under."
  [ch]
  (or (index-of ch ["▌" "↦"])
      (truthy? (some |(let [m ($ 1)] (and (pos? (length m)) (string/has-prefix? ch m))) (values theme/body-gutters)))))

(defn without-gutter-marks
  "ROW, a plain row, with the gutter marks it opens on blanked, a blank for
  each column they held, so the columns a selection is cut at stay put."
  [row]
  (def out @"")
  (var i 0)
  (var done false)
  (while (and (not done) (< i (length row)))
    (def [_ n] (theme/char-width-at row i))
    (def ch (string/slice row i (+ i n)))
    (cond (= ch " ") (do (buffer/push out " ") (+= i n))
          (gutter-mark? ch) (do (buffer/push out (string/repeat " " (theme/text-display-width ch))) (+= i n))
          (set done true)))
  (string out (string/slice row i)))

(defn without-line-clock
  "ROW without the clock aside a message's first row ends on, FACTS the
  row's (`plain-facts`)."
  [row facts]
  (if-let [aside (get facts :aside)]
    (if (string/has-suffix? aside row) (string/trimr (string/slice row 0 (- (length row) (length aside)))) row)
    row))

(defn- seg-links [segs start]
  (var from start)
  (def out @[])
  (each s segs
    (def to (+ from (length (s :text))))
    (when (s :link) (array/push out [from to (s :link)]))
    (set from to))
  out)

(def ground-fade-floor 8)

(defn ground-segs
  "SEGS standing on GROUND [tone from to fade]: TONE's background from FROM
  below TO (:text two past the words, :edge the text's edge), the last cells
  fading into the canvas under truecolor."
  [segs ground text-end width]
  (def [tone from to-spec fade] ground)
  (def edge (- width theme/transcript-right-padding))
  (def canvas (canvas-rgb))
  (def want (case to-spec :text (+ text-end 2) :edge edge to-spec))
  (def end (max (min from edge) (min want edge)))
  (def fade (if (and fade canvas (= (theme/effective-color-profile) :truecolor))
              (max 0 (min fade (- end from 1) (max ground-fade-floor (math/ceil (/ (- end from) 2)))))
              0))
  (def solid-to (- end fade))
  (def fill ((theme/style-for-tone tone) :bg))
  (def shown (segs-display-width segs))
  (var column 0)
  (defn key [at] (cond (or (< at from) (>= at end)) :none (< at solid-to) :solid at))
  (defn ground-of [k] (case k :none nil :solid tone
                        (theme/vstyle :bg (theme/blend-rgb fill canvas (math/round (/ (* 100 (- end k 1)) fade))))))
  (def all-segs (if (< shown end) [;segs (seg :text (spaces (- end shown)))] segs))
  (def out @[])
  (each s all-segs
    (def text (s :text))
    (var start 0)
    (var k (key column))
    (var i 0)
    (while (< i (length text))
      (def here (key column))
      (unless (= here k)
        (array/push out (merge s {:text (string/slice text start i) :ground (or (s :ground) (ground-of k))}))
        (set start i) (set k here))
      (def [w n] (theme/char-width-at text i))
      (+= column w) (+= i n))
    (array/push out (merge s {:text (string/slice text start) :ground (or (s :ground) (ground-of k))})))
  out)

(defn line-fill-bg
  "The rgb LINE's rows stand on: its :fill's, else the canvas's; nil under
  :none."
  [line]
  (unless (= (theme/effective-color-profile) :none)
    (or (and (line :fill) ((theme/style-for-tone (line :fill)) :bg)) (canvas-fill-bg))))

(defn- line-bars
  "LINE wrapped at WIDTH as bars (ui/bar), one per row: the gutter (lead and
  mark, or the hang under them) and the words in the left lane, the aside
  in the right lane, flush, the right padding past it.  Each row is
  [bar plain-bar facts]: BAR with the line's ground laid under its
  segments, PLAIN-BAR the words alone, FACTS [ember glints links
  continues aside follows headed source cells] the side tables want."
  [line width]
  (def [lead mark first-indent cont-indent] (theme/body-gutter (line :role)))
  (def ground (and (line :ground) (not (line :shadow)) (not (line :dim)) (grounds-shown?) (line :ground)))
  (def gutter [(seg :text lead) (seg :text mark :tone (or (line :gutter-tone) (line :tone)) :italic (line :gutter-italic))])
  (def marks (let [m (line :hang-mark)] (cond (nil? m) [] (indexed? m) m [m])))
  (def cont [(seg :text (spaces cont-indent)) ;marks (seg :text (spaces (- (or (line :hang) 0) (segs-display-width marks))))])
  (if (line :rule)
    (let [b (bar/fit [(seg :text lead) (seg :text (string/repeat "─" ((lline-widths line width) 0)) :tone (line :tone) :dim (line :dim))] nil width)]
      [[b b [nil [] [] nil nil (line :follows) nil]]])
    (let [aside (lline-aside-shown line width)
          frags (lline-fragments line width)
          spans (spans-in-order line)
          subs (line-source line)]
      # Rows run down the line as its spans do: one long line's rows share
      # one pass over them.
      (var reached 0)
      (seq [[row [s e]] :pairs frags]
        (while (and (< reached (length spans)) (<= ((spans reached) :end) s)) (++ reached))
        (def firstp (zero? row))
        (def prefix (if firstp gutter cont))
        (def words (fragment-segs line s e spans reached))
        (def b (bar/fit [;prefix ;words] (when (and firstp aside) [[aside]]) width
                        :trail theme/transcript-right-padding :min-gap 2))
        (def text-end (+ (segs-display-width prefix) (segs-display-width words)))
        (def grounded (if (and ground (or firstp (not (int? (ground 2)))))
                        (let [g (ground-segs (b :segs) ground text-end width)]
                          (merge b {:segs g :used (segs-display-width g)}))
                        b))
        # The plain twin is never cut: a copy carries the whole line.
        [grounded (if (> text-end width) (merge b {:segs [;prefix ;words]}) b)
         [(line :ember) (if (some |($ :glint) words) (bar/spans b :glint) []) (seg-links (b :segs) 0)
          (unless firstp (string/slice (line :text) ((frags (dec row)) 1) s))
          (and (b :right) (aside :text)) (and firstp (line :follows)) (and firstp (line :headed))
          [(line :text) subs s e (segs-display-width prefix)] (and firstp (line :cells))]]))))

(def- render-cache (table/weak-keys 256))

(defn- line-laid
  "LINE's layout at WIDTH, memoized on the lline's identity, the width, the
  palette, the profile and the hovered link it carries: :count its rows,
  :rows them by pen, :bars its bars (`line-bars`) until its painted rows
  and their plain twin are both made, :facts each plain row's
  (`plain-facts`)."
  [line width]
  (def hovered (and (scope :hover-target) (find |(= ($ :link) (scope :hover-target)) (line :spans)) (scope :hover-target)))
  (def key [width theme/palette (theme/effective-color-profile) hovered])
  (def hit (render-cache line))
  (if (and hit (= (hit :key) key))
    hit
    (let [bars (line-bars line width)
          v @{:key key :bars bars :count (length bars) :rows @{}
              :facts (map (fn [[_ _ [_ _ & facts]]] (plain-facts ;facts)) bars)}]
      (put render-cache line v)
      v)))

(defn line-rows
  "LINE's rows at WIDTH through PEN (layout/plain-pen for the plain twin,
  the hit-test and copy lane): its bars rendered, the side tables noted for
  the painted rows they key; memoized (`line-laid`)."
  [line width pen]
  (def hit (line-laid line width))
  (def by-pen (hit :rows))
  (or (by-pen pen)
      (let [plain (= pen layout/plain-pen)
            bars (or (hit :bars) (put hit :bars (line-bars line width)) (hit :bars))
            rows (seq [[b pb [ember glints]] :in bars]
                   (def r (shared-row (bar/render (if plain pb b) width pen)))
                   (unless plain
                     (when ember (put ember-line r ember))
                     (unless (empty? glints) (put row-glints r glints)))
                   r)]
        (put by-pen pen rows)
        (when (by-pen layout/plain-pen) (when (= 2 (length by-pen)) (put hit :bars nil)))
        rows)))

(var- facts-at
  "While `element-rows` lays out the plain rows: an array, one slot per
  row, that each line's leaf fills with [COLUMN FACTS] for its rows."
  nil)

(defn line-node
  "LINE (an lline) as a ui/layout element WIDTH wide: a leaf as tall as its
  wrapped rows, on the ground of its fill and shadow, painting its bars
  through the pen it is given; :line names the lline.  Laid out plain
  for `element-rows`, it leaves its rows' facts where they land."
  [line width]
  (layout/leaf @{:width :grow :height ((line-laid line width) :count) :line line
                 :ground {:bg (line-fill-bg line) :shadow (line :shadow)}
                 :rows (fn [_ [x y w _] pen]
                         (def rows (line-rows line w pen))
                         (when (and facts-at (= pen layout/plain-pen))
                           (eachp [i f] ((line-laid line w) :facts)
                             (when (and f (< (+ y i) (length facts-at))) (put facts-at (+ y i) [x f]))))
                         rows)}))

(defn lline-rows
  "[painted plain facts] for LINE at WIDTH, the painted rows, the
  style-free text of each (the hit-test and copy lane) and each plain
  row's facts (`plain-facts`)."
  [line width]
  (def b (pen (line-fill-bg line) :lines true :shadow (line :shadow)))
  [(line-rows line width b) (line-rows line width layout/plain-pen) ((line-laid line width) :facts)])

(defn- shift-facts
  "FACTS of a line laid COLUMN columns into PLAIN, its links moved by the
  bytes the row holds left of that column, its words by the columns."
  [facts column plain]
  (def by (length (theme/take-display-prefix plain column)))
  (if (zero? by)
    facts
    (merge facts {:links (map (fn [[s e t]] [(+ s by) (+ e by) t]) (facts :links))
                  :source (when-let [[text subs from to left] (facts :source)] [text subs from to (+ left column)])})))

(defn element-rows
  "[painted plains facts]: EL, a column of line elements, laid WIDTH wide
  as row strings through the transcript's pen and through
  layout/plain-pen, each row interned (`shared-row`) for the side tables
  keyed by it, and each plain row's facts (`plain-facts`)."
  [el width]
  (def h ((layout/measure el) 1))
  (def painted (map shared-row (layout/strings el width h :pen (pen nil :lines true))))
  (def outer facts-at)
  (def at (array/new-filled h nil))
  (set facts-at at)
  (def plains (defer (set facts-at outer)
                (map shared-row (layout/strings el width h :pen layout/plain-pen))))
  [painted plains (seq [i :range [0 h] :let [slot (at i)]] (when slot (shift-facts (slot 1) (slot 0) (plains i))))])

(defn- stacked
  "[painted plains facts tops]: PARTS, each line's rows (`lline-rows`), one
  under another, TOPS the row each line opens on."
  [parts]
  (def painted @[]) (def plains @[]) (def facts @[]) (def tops @[])
  (each [p pl f] parts
    (array/push tops (length plains))
    (array/concat painted p) (array/concat plains pl) (array/concat facts f))
  [painted plains facts tops])

(defn llines-rows
  "[painted plains facts tops] for a column of LLINES at WIDTH, each line's
  own rows (`lline-rows`) one under another, TOPS the row each opens on."
  [llines width]
  (stacked (seq [l :in llines] (util/pause) (lline-rows l width))))

(def- pads @{})
(defn block-pad-lline
  "One blank padding row, TONE extending a filled block's ground through it."
  [tone]
  (def k (or tone :canvas))
  (or (pads k) (let [l (lline :text "" :role :status :fill tone)] (put pads k l) l)))

(defn notice-url-spans "Link spans for every bare http(s) URL in TEXT." [text]
  (def out @[])
  (var pos 0)
  (while (< pos (length text))
    (def start (or (string/find "h" text pos) (string/find "H" text pos)))
    (if (nil? start) (set pos (length text))
      (let [end (md/bare-url-end text start 0)]
        (when end (array/push out (mspan start end :tone :link :underline true :link (string/slice text start end))))
        (set pos (or end (inc start))))))
  out)

(defn system-notice-llines "A notice's text as filled system (or diagnostic) llines." [text error-p]
  (def tone (if error-p :diagnostic-block :system-block))
  (def lines (or (format/text? text) ""))
  (seq [[i l] :pairs (string/split "\n" (if (empty? lines) "" text))]
    (def m (peg/match ~(* (any " ") (? (+ (* (some (if-not :s 1)) (at-least 2 " ")) (* (+ "•" "·") " "))) ($)) l))
    (lline :text l :tone tone :italic true :role (if (zero? i) (if error-p :diagnostic :system) :system-cont)
           :gutter-tone tone :gutter-italic true :spans (notice-url-spans l)
           :hang (or (when-let [[e] (md/list-marker-end l)] e) (if m (theme/text-display-width (string/slice l 0 (m 0))) 0))
           :fill tone)))

# ----------------------------------------------------------------- tool cards

(defn- string-preview
  "A ($ \"name\") string as the call shows it: quoted, a one-line string
  whole, a longer one its first line and `… +N lines', so a file written
  through strings reads as a string, not as code run together."
  [v]
  (def ls (string/split "\n" (string/trimr v)))
  (def quoted (activity/quoted-string (first ls)))
  (if (<= (length ls) 1)
    quoted
    (string (string/slice quoted 0 -2) "…\" +" (dec (length ls)) " lines")))

(defn tool-command-string
  "The executable text a tool call's ARGUMENTS JSON carries: the first of
  command, cmd, code, form that is a string, ($ \"name\") references
  resolved from its strings as quoted previews; nil when none (a streaming partial)."
  [arguments]
  (when (and (bytes? arguments) (pos? (length arguments)))
    (def root (try (json/decode arguments) ([_] nil)))
    (when (dictionary? root)
      (when-let [text (some |(let [v (root $)] (when (bytes? v) v)) activity/tool-command-keys)]
        (activity/resolve-string-refs text (root "strings") string-preview)))))

(defn append-lline-run "Write TEXT onto LINE's end as a span of its own under STYLE." [line text & style]
  (when (pos? (length text))
    (def start (length (line :text)))
    (put line :text (string (line :text) text))
    (when (some |(not (nil? $)) (map last (partition 2 style)))
      (put line :spans @[;(line :spans) (mspan start (length (line :text)) ;style)])))
  line)

(defn hidden-lines-text "The muted note a summary ends on: ` · N more lines'." [hidden]
  (string " · " hidden " more line" (if (= hidden 1) "" "s")))

(defn error-summary-lline
  "An error's TEXT as one lline, the way the Standard viewport says a
  failure: its summary (format/error-summary) in TONE, ` · N more lines'
  muted after it when it stands for more; KEEP (`turn failed: ') kept
  ahead of a summary that dropped it; TAIL reads a tool's output from its
  end; OPEN, the header of an unfolded failure, ends on a muted ` ▾'
  instead of the count.  Nil for a blank TEXT."
  [text &named tone role gutter-tone keep dim italic tail open]
  (def [said hidden] (format/error-summary text :tail tail))
  (unless (empty? said)
    (def said (if (and keep (string/has-prefix? keep (string/triml text)) (not (string/has-prefix? keep said)))
                (string keep said) said))
    (def l (lline :text said :tone tone :role role :gutter-tone (or gutter-tone tone) :dim dim :italic italic
                  :gutter-italic italic :fill (and (= tone :diagnostic-block) tone)))
    (cond open (append-lline-run l " ▾" :tone :muted)
          (pos? hidden) (append-lline-run l (hidden-lines-text hidden) :tone :muted)
          l)))

(defn- notice-meta [row k] (and (dictionary? (row :metadata)) ((row :metadata) k)))
(defn row-notice-summary [row] (and (= :system-notice (row :kind)) (not (row :error-p)) (dictionary? (notice-meta row "summary")) (notice-meta row "summary")))
(defn row-notice-label [row] (and (= :system-notice (row :kind)) (not (row :error-p)) (format/text? (notice-meta row "label"))))
(defn row-notice-bare? [row] (and (= :system-notice (row :kind)) (truthy? (notice-meta row "bare"))))

(defn tool-row-expand-key "The expand key of a tool row." [row]
  [:tool (or (row :tool-call-id) row)])

(defn detail-open? "Whether the accordion holds KEY." [k]
  (def e (scope :expanded))
  (and e (deep= e k)))

# A collapsible block (prime's fold.rs): one header row, `▸ Title ·
# summary', while it is collapsed; `▾ Title' and its content while it is
# expanded.  The conversation level picks every block's default --
# Developer expanded, Standard collapsed -- and a click on a header flips
# that block alone.  The flipped blocks are the model's fold set (scope
# :folds), keyed by the block's row table, so a flip outlives repaints and
# resizes and stays relative when the level switches.  The blocks: a
# thought; a failed turn's several-line notice (its summary row over its
# whole text); a failed call's output in Standard (its `⎿ error … · N more
# lines' row over its whole text).  A call's rows lie in its run's card,
# where a click on the call works the accordion, so its error's rows are
# owned by a stand-in, @{:fold-of row}, that names the block a click on
# them flips.

(defn notice-fold?
  "Whether ROW is a failed turn's notice of several lines: a fold."
  [row]
  (and (= :system-notice (row :kind)) (truthy? (row :error-p)) (not (row-notice-bare? row))
       (pos? ((format/error-summary (string/trim (string (or (row :text) "")))) 1))))

(defn fold-block
  "The collapsible block a click on ITEM flips -- a thought's row, a
  several-line failure's notice, the call a stand-in folds for -- or nil."
  [item]
  (when (and (dictionary? item) (not (item :group)))
    (cond (item :fold-of) (item :fold-of)
          (or (= :reasoning (item :kind)) (notice-fold? item)) item)))

(defn fold-flipped? "Whether a click has flipped BLOCK from the level's default." [block]
  (truthy? (get (or (scope :folds) {}) block)))

(defn fold-open? "Whether BLOCK shows expanded: the level's default, flipped by its clicks." [block]
  (not= (= (scope :detail) :developer) (fold-flipped? block)))

(defn toggle-fold "Flip BLOCK in the fold set FOLDS.  FOLDS." [folds block]
  (put folds block (if (folds block) nil true)))

(defn shown-text "The text LINE shows: its text less its hidden spans (markup)." [line]
  (def text (line :text))
  (def out @"")
  (var at 0)
  (each span (sort-by |($ :start) (filter |($ :hidden) (line :spans)))
    (when (> (span :start) at) (buffer/push out (string/slice text at (span :start))))
    (set at (max at (span :end))))
  (when (< at (length text)) (buffer/push out (string/slice text at)))
  (string out))

(defn fold-header-lline
  "A block's header row: `▸ TITLE · SUMMARY' collapsed, `▾ TITLE · SUMMARY'
  when OPEN (an empty SUMMARY leaves the separator out); the glyph muted in
  the gutter, TITLE bold in TITLE-TONE, SUMMARY muted, cut with an … so the
  header stays one row at WIDTH."
  [open title title-tone summary width]
  (def role (if open :disclosure-open :disclosure))
  (def room (- ((lline-widths (lline :role role) width) 0) (theme/text-display-width title) 3))
  (def summary (util/one-line (or summary "")))
  (def summary (cond (<= (theme/text-display-width summary) room) summary
                     (> room 1) (string (theme/take-display-prefix summary (dec room)) "…")
                     ""))
  (def l (lline :text title :tone :muted :italic true :role role :gutter-tone :muted
                :spans @[(mspan 0 (length title) :tone title-tone :bold true)]))
  (if (empty? summary) l (append-lline-run l (string " · " summary))))

(defn tool-status-text "The status word a tool card's header ends with." [status]
  (case status "running" " running" "error" " failed" "exited" " exited" "stopped" " stopped"
    "background" " in the background" ""))

(defn append-status-text "STATUS-TEXT onto TITLE's end in the tone STATUS earns." [title status status-text]
  (append-lline-run title status-text :tone (cond (= status "error") :danger
                                                  (index-of status ["running" "background"]) :tool
                                                  :muted)))

(defn command-llines "COMMAND one lline per line, each by its own syntax spans." [command &named dim]
  (map |(lline :text $ :tone :syntax-function :dim dim :spans (md/command-token-spans $))
       (let [ls (string/split "\n" command)] (if (empty? ls) @[""] ls))))

(defn tool-command-llines
  "The call's own text: an eval snippet one line per line, a command on one
  line, or the tool name bold with its raw arguments muted -- STATUS-TEXT
  after the last line."
  [row &named status-text]
  (def name (or (format/text? (row :tool-name)) "…"))
  (def command (tool-command-string (row :tool-args)))
  (def args (string/replace-all "\n" " " (or (row :tool-args) "")))
  (def llines
    (cond (nil? command)
          @[(append-lline-run (lline :text name :tone :muted :spans @[(mspan 0 (length name) :tone :tool :bold true)])
                              (if (pos? (length args)) (string " " args) "") :tone :muted)]
          (= name "eval") (command-llines command)
          @[(lline :text (string/replace-all "\n" " " command) :tone :syntax-function :spans (md/command-token-spans command))]))
  (append-status-text (last llines) (row :tool-status) (or status-text (tool-status-text (row :tool-status))))
  llines)

(defn title-phrases-lline
  "One title lline over PHRASES, [verb text detail target] each, comma joined."
  [phrases &named verb-tone]
  (def title (lline :text "" :tone :foreground))
  (eachp [i [verb text detail target]] phrases
    (unless (zero? i) (append-lline-run title ", "))
    (when verb
      (append-lline-run title verb :tone (or verb-tone :tool) :bold true)
      (when (pos? (length (or text ""))) (append-lline-run title " ")))
    (append-lline-run title (or text "") :link target)
    (when detail (append-lline-run title (string " (" detail ")"))))
  title)

(defn append-title-detail
  "A muted detail in the shared content column; compact labels hang under it."
  [line text]
  (when-let [detail (and text (util/one-line text))]
    (unless (empty? detail)
      (def width (theme/text-display-width (line :text)))
      (def compact (and (= (scope :detail) :standard) (<= width 6)))
      (def hang (- theme/transcript-detail-column ((theme/body-gutter :prose) 2)))
      (def pad (if compact (- hang 1 width) 0))
      (append-lline-run line (string (spaces pad) (if compact " " " · ") detail) :tone :muted)
      (when (and compact (zero? (or (line :hang) 0))) (put line :hang hang))))
  line)

(defn tool-note "The call's comment: an explicit description/comment argument, or eval's leading ;; or # note." [row]
  (def args (try (json/decode (or (row :tool-args) "")) ([_] nil)))
  (or (and (dictionary? args) (or (format/text? (args "description")) (format/text? (args "comment"))))
      (when (= "eval" (row :tool-name))
        (when-let [code (tool-command-string (row :tool-args))
                   m (peg/match ~(* (any :s) (+ (* ";;" (any ";")) "#") (any " ") (<- (to (+ "\n" -1)))) code)]
          (format/text? (m 0))))))

(defn command-call?
  "Whether call ROW ran a command: an eval snippet or a shell line, by its
  tool's name or by the command its arguments carry."
  [row]
  (truthy? (or (= "eval" (row :tool-name)) (index-of (row :tool-name) activity/shell-tool-names)
               (activity/tool-argument-text (row :tool-args) activity/tool-command-keys))))

(def- activity-cache (table/weak-keys 256))

(defn row-activity
  "ROW's activity (./activity): what its tool call did, in words -- nil for
  a row that is no tool call, or a tool the engine has no words for.
  Memoized on the fields it is a function of."
  [row]
  (when (= :tool-call (row :kind))
    (def key [(row :tool-name) (row :tool-args) (row :metadata) (row :error-p)])
    (def hit (activity-cache row))
    (if (and hit (deep= (hit 0) key))
      (hit 1)
      (let [a (activity/tool-arguments-activity (row :tool-name) (row :tool-args)
                                                :metadata (row :metadata) :error (row :error-p))]
        (put activity-cache row [key a])
        a))))

(defn row-diff-files "The files the call's workspace diff names." [row]
  (def files (get-in (if (dictionary? (row :metadata)) (row :metadata) {}) ["workspace_diff" "files"]))
  (if (indexed? files) (filter dictionary? files) []))

(defn row-diff-unlisted
  "The files the call's bounded workspace diff counted but did not list
  (its \"truncated\"), or 0."
  [row]
  (def cut (get-in (if (dictionary? (row :metadata)) (row :metadata) {}) ["workspace_diff" "truncated"]))
  (if (and (number? cut) (pos? cut)) cut 0))

(defn unlisted-files-text "`+N more files not listed'." [n]
  (string "+" (util/plural n "more file") " not listed"))

(def diff-files-shown "Changed files a listed call names before `+N files'." 3)

(def- diff-owners
  "Per call row, its changed files' click owners: one table a file, the
  same table every projection, so hover and the accordion know it again.
  Weak on the row: a row the transcript let go takes its owners with it."
  (table/weak-keys 8))

(defn diff-file-owner
  "The click owner of call ROW's changed file F: its :diff-key opens the
  file's patch under its row."
  [row f]
  (unless (diff-owners row) (put diff-owners row @{}))
  (def by-row (diff-owners row))
  (def path (or (format/text? (f "path")) ""))
  (unless (by-row path)
    (put by-row path @{:diff-key [:diff (or (row :tool-call-id) row) path] :diff-row row}))
  (by-row path))

(def diff-patch-max-lines "The patch lines an opened file shows before the rest is counted." 60)

(defn diff-patch-llines
  "File F's patch, as an opened changed-file row shows it under itself: the
  hunks, added lines in the added tone, removed in the danger tone, the
  rest muted; past diff-patch-max-lines, how many more."
  [f &named role owner]
  (def patch (or (format/text? (f "patch")) ""))
  (def body (filter |(not (or (string/has-prefix? "diff --git" $) (string/has-prefix? "index " $)
                              (string/has-prefix? "--- " $) (string/has-prefix? "+++ " $)))
                    (string/split "\n" (string/trimr patch))))
  (defn one [l]
    (lline :text (string "      " l) :role (or role :prose) :owner owner
           :tone (cond (string/has-prefix? "+" l) :diff-added (string/has-prefix? "-" l) :danger :muted)))
  (cond
    (empty? patch) [(lline :text "      (no patch kept for this file)" :tone :muted :role (or role :prose) :owner owner)]
    (> (length body) diff-patch-max-lines)
    [;(map one (take diff-patch-max-lines body))
     (lline :text (string "      … " (- (length body) diff-patch-max-lines) " more lines: /changes opens the file")
            :tone :muted :role (or role :prose) :owner owner)]
    (map one body)))

(defn diff-file-llines
  "A listed call's changed files, prime's sub-rows under its line:
  `  ▸ src/x.janet +3 -1', the path muted, the added green, the removed in
  the danger tone; the first three, then `+N files' for the rest it
  lists and `+N more files not listed' for those the bounded diff cut.  At
  WIDTH, laid in ROLE's gutter, a long path loses its middle folders so
  the counts stay on its row."
  [row &opt width &named role]
  (def files (row-diff-files row))
  (def cut (row-diff-unlisted row))
  (def more (max 0 (- (length files) diff-files-shown)))
  (defn build [path f open]
    (def lead (string "  " (if open "▾" "▸") " " path))
    (def plus (string "+" (or (f "added") 0)))
    (def text (string lead " " plus " -" (or (f "removed") 0)))
    (lline :text text :tone :muted :role (or role :prose) :owner (diff-file-owner row f)
           :spans @[(mspan (inc (length lead)) (+ 1 (length lead) (length plus)) :tone :diff-added)
                    (mspan (+ 2 (length lead) (length plus)) (length text) :tone :danger)]))
  (defn fit [f]
    (def path (or (format/text? (f "path")) "…"))
    (def open (detail-open? ((diff-file-owner row f) :diff-key)))
    (def line (build path f open))
    (def over (if width (- (theme/text-display-width (line :text)) ((lline-widths line width) 0)) 0))
    (def keep (- (theme/text-display-width path) over))
    [(if (pos? over) (build (text/clip-path path (max 8 keep)) f open) line)
     ;(if open (diff-patch-llines f :role role :owner (diff-file-owner row f)) [])])
  [;(mapcat fit (take diff-files-shown files))
   ;(if (pos? more) [(lline :text (string "    +" (util/plural more "file")) :tone :muted :role (or role :prose))] [])
   ;(if (pos? cut) [(lline :text (string "    " (unlisted-files-text cut)) :tone :muted :role (or role :prose))] [])])

(defn changes-ledger
  "The session's changes ledger, folded from STATE's rows into the table
  it keeps on STATE: every file a call's workspace diff named, newest
  first, as {:path :added :removed :turns :calls}, CALLS the touching calls
  newest first, each {:row :turn :added :removed}, TURN the ordinal of the
  call's turn (nil for a call outside one).  Incremental: a row is
  counted once, again only when its metadata changed (a result landing on
  a running call); the ledger's :stamp moves with every recount and its
  :unlisted sums the files the bounded diffs counted but did not list."
  [state]
  (unless (state :changes-ledger)
    (put state :changes-ledger @{:seen @{} :by-row @{} :files @{} :turns @{} :clock 0
                                 :stamp 0 :cut @{} :unlisted 0}))
  (def ledger (state :changes-ledger))
  (def {:seen seen :by-row by-row :files files :turns turns :cut cut} ledger)
  (each row (ig/transcript-rows state)
    (when-let [t (row :turn-id)] (unless (turns t) (put turns t (inc (length turns)))))
    (def meta (or (row :metadata) false))
    (when (and (= :tool-call (row :kind)) (not= meta (seen row)))
      (put seen row meta)
      (put ledger :stamp (inc (ledger :stamp)))
      (put ledger :unlisted (+ (ledger :unlisted) (- (or (cut row) 0)) (row-diff-unlisted row)))
      (put cut row (row-diff-unlisted row))
      # A recount takes the row's earlier share back out first.
      (each path (or (by-row row) [])
        (def e (files path))
        (def old (find |(= row ($ :row)) (e :calls)))
        (put e :calls (filter |(not= row ($ :row)) (e :calls)))
        (update e :added - (old :added))
        (update e :removed - (old :removed))
        (when (empty? (e :calls)) (put files path nil)))
      (def paths @[])
      (each f (row-diff-files row)
        (when-let [path (format/text? (f "path"))]
          (unless (files path) (put files path @{:path path :added 0 :removed 0 :calls @[]}))
          (def e (files path))
          (def [a r] [(or (f "added") 0) (or (f "removed") 0)])
          (array/push (e :calls) @{:row row :turn (turns (row :turn-id)) :added a :removed r})
          (update e :added + a)
          (update e :removed + r)
          (put ledger :clock (inc (ledger :clock)))
          (put e :at (ledger :clock))
          (array/push paths path)))
      (put by-row row paths)))
  (seq [e :in (sort-by |(- ($ :at)) (values files))]
    (merge e {:turns (length (distinct (map |($ :turn) (e :calls)))) :calls (reverse (e :calls))})))

(defn tool-summary-words
  "What the call did, in words: its note, the files it edited, or its
  activity's title.  Nil for a call with none."
  [row]
  (def activity (row-activity row))
  (def files (row-diff-files row))
  (or (tool-note row)
      (unless (empty? files)
        # A file that was not there before was created, one now gone deleted.
        (def verbs (distinct (map |(util/patch-verb ($ "patch")) files)))
        (def lead (if (= 1 (length verbs)) (first verbs) "Changed"))
        (if (= 1 (length files))
          (when-let [path (format/text? ((first files) "path"))] (string lead " " path))
          (string lead " " (length files) " files")))
      # A call still running, stopped mid-way, or failed did not do the
      # whole of it: its title says it in the present ("Waiting 8s",
      # "Listing /x · failed"), not "Waited" or "Listed", as its run's does.
      (and activity (activity/activity-title activity
                                             :running (or (row :error-p)
                                                          (truthy? (index-of (row :tool-status) ["running" "background" "stopped" "error" "exited"])))))))

(defn tool-call-words
  "What a listed call ROW reads as: its words, else its name as words with
  the action and subject its arguments take, else its name."
  [row]
  (def name (format/text? (row :tool-name)))
  (or (tool-summary-words row) (activity/tool-arguments-words name (row :tool-args)) name))

(defn tool-summary-lline
  "The tool's own identity, note and status: `Eval  Read src/x.janet', or a
  call no words name by its name and what it was handed."
  [row]
  (def name (or (format/text? (row :tool-name)) "…"))
  (def title (title-phrases-lline [[(if (= name "eval") "Eval" name) "" nil nil]]))
  (def summary (or (tool-summary-words row) (activity/tool-arguments-detail (row :tool-args))))
  (append-title-detail title summary)
  (append-status-text title (row :tool-status) (tool-status-text (row :tool-status)))
  title)

(defn ember-call?
  "Whether call ROW still runs, here or in the background: its listed line
  burns amber and the frame's ember warms it."
  [row]
  (truthy? (index-of (row :tool-status) ["running" "background"])))

(defn- line-count [text]
  (def t (string/trimr (string (or text ""))))
  # An eval that answered the empty string printed `""': no output to count.
  (if (or (empty? t) (= t `""`)) 0 (inc (length (string/find-all "\n" t)))))

(defn live-call-elapsed
  "How long running call ROW has run, whole seconds (`45s', `2m 05s'), from
  its start to the scope's :now-ms; nil once it ends or with no clock."
  [row]
  (def [from now] [(row :started-ms) (scope :now-ms)])
  (when (and from now (ember-call? row))
    (def ms (* 1000 (math/floor (/ (max 0 (- now from)) 1000))))
    (if (< ms 60000) (string (/ ms 1000) "s") (format/format-turn-elapsed ms))))

(defn call-duration
  "How long call ROW took, `1.2s', by its facts' clocks; while it runs, how
  long it has run so far (live-call-elapsed)."
  [row]
  (def [from to] [(row :started-ms) (row :ended-ms)])
  (if (ember-call? row)
    (live-call-elapsed row)
    # Under a tenth of a second is no time worth reading (`0.0s').
    (when (and from to (<= (+ from 100) to)) (format/format-turn-elapsed (- to from)))))

(defn call-line-parts
  "A listed call's parts: [mark mark-tone name words counts took] -- ✓
  done, ✗ failed or stopped, • while it runs; the tool's name; what it did
  (its words, else its command's first line); `↑ 3 ↓ 2 lines', the lines it
  was handed and the lines it answered; its time."
  [row]
  (def status (row :tool-status))
  (def [mark tone] (cond (ember-call? row) ["•" :tool]
                         (or (row :error-p) (index-of status ["error" "stopped" "exited"])) ["✗" :danger]
                         ["✓" :context-tools]))
  (def name (or (format/text? (row :tool-name)) "…"))
  (def command (tool-command-string (row :tool-args)))
  (def first-line (and command (util/one-line (first (string/split "\n" (string/trim command))))))
  # A stopped call says what it was doing in the present ("Waiting 15s"),
  # as a failed one does: never the snippet's own syntax.
  (def words (or (tool-summary-words row)
                 first-line
                 (activity/tool-arguments-words name (row :tool-args))))
  (def up (if command (line-count command) 0))
  # The `[text: N lines, …]' header the model reads is not a line of output.
  (def down (if (ember-call? row) 0 (line-count (util/without-text-header (or (row :text) "")))))
  # The noun agrees with the count next to it: `↑ 3 ↓ 1 line'.
  (def counts (cond (and (pos? up) (pos? down)) (string "↑ " up " ↓ " (util/plural down "line"))
                    (pos? up) (string "↑ " (util/plural up "line"))
                    (pos? down) (string "↓ " (util/plural down "line"))))
  [mark tone name (and words (not= words name) words) counts (call-duration row)])

(defn run-tail-lline
  "A call ROW as one line under its run, the way prime lists a call:
  `✓ eval · Listed src · ↑ 1 ↓ 4 lines · 1.2s', amber while it runs; the
  words cut inside so the rest stays whole on one row, laid in ROLE's
  gutter.  Where the words are too short to cut, the line counts go, then
  the time; a row too narrow even then wraps its fewest parts."
  [row width &named role]
  # The status is a part of its own, not a word run onto the counts
  # (`↑ 1 line · stopped', not `↑ 1 line stopped').
  (def status (let [t (tool-status-text (row :tool-status))] (if (empty? t) t (string " ·" t))))
  (def [mark mark-tone name words counts took] (call-line-parts row))
  # Eval is every call's tool: where the call has words, they name it.
  (def bare (and words (= name "eval")))
  (def lead (if bare mark (string mark " " name)))
  (defn build [w &opt counts took]
    (def tail (if counts (string " · " counts) ""))
    (def text (string lead (if w (string (if bare " " " · ") w) "") tail))
    (def l (lline :text text :tone (if (ember-call? row) :tool :muted) :ember (and (ember-call? row) row) :role (or role :prose)
                  :spans @[(mspan 0 (length mark) :tone mark-tone :bold true)
                           ;(if bare [] [(mspan (inc (length mark)) (length lead) :tone (if (ember-call? row) :tool :foreground))])]))
    (append-status-text l (row :tool-status) status)
    (def l (if (and (row :backgrounded) (not= "background" (row :tool-status)))
             (append-lline-run l " · background" :tone :muted)
             l))
    (def l (if took (append-lline-run l (string " · " took) :tone :muted) l))
    # A row too narrow for even its fewest parts wraps between them, never
    # inside one (`↑ 1' `line'): past the words, only the blank after a
    # ` · ' breaks.
    (def t (l :text))
    (put l :glued (tabseq [i :range [(- (length text) (length tail)) (length t)]
                           :when (and (= 32 (in t i)) (not= "·" (string/slice t (max 0 (- i 2)) i)))]
                    i true)))
  (def words (and words (util/one-line words)))
  # The row with COUNTS and TOOK, its words cut to fit; nil where they are
  # too short to cut.
  (defn fit [counts took]
    (def line (build words counts took))
    (def over (- (theme/text-display-width (line :text)) ((lline-widths line width) 0)))
    (def keep (- (theme/text-display-width (or words "")) over))
    (cond (not (pos? over)) line
          (and words (>= keep 12)) (build (string (theme/take-display-prefix words (dec keep)) "…") counts took)))
  # Where none fits, the fewest parts wrap: never a part a wider window
  # drops (`↑ 1 line' at 30 columns where 40 shows none).
  (or (fit counts took) (fit nil took) (fit nil nil) (build words nil nil)))

(defn call-error-llines
  "A failed call's answer as the Standard viewport says it, under its line:
  a fold (ROW the block), one ⎿ row of its error's summary (`error: boom ·
  4 more lines') in ROLE while folded, that row ▾ over every line of its
  output once a click unfolds it; its rows owned (:owner) by a stand-in
  for the fold (a one-line error is no fold).  None for a call that did not fail or said nothing, nor in
  Developer, whose card shows the output itself."
  [row &named role]
  (def failed (and (not (ember-call? row)) (or (row :error-p) (= "error" (row :tool-status)))))
  (def role (or role :tool))
  (def text (string (or (row :text) "")))
  (def folds (pos? ((format/error-summary text :tail true) 1)))
  (def open (and folds (fold-open? row)))
  (if-let [l (and failed (= (scope :detail) :standard)
                  (error-summary-lline text :tone :danger :role role :gutter-tone :danger :dim true :tail true :open open))]
    (let [owner (when folds @{:fold-of row})]
      (map |(put $ :owner owner)
           [l ;(if open
                 (map (fn [[t tabs]]
                        (lline :text t :spans tabs :tone :danger :dim true :gutter-tone :danger
                               :role (if (indexed? role) [:tool-cont (role 1)] :tool-cont)))
                      (tabbed-lines (string/trim text) 8))
                 [])]))
    []))

(defn cut-lline "A copy of LINE carrying only [START END) of its text and spans." [line &named start end role]
  (def start (or start 0))
  (def end (or end (length (line :text))))
  (copy-lline line :text (string/slice (line :text) start end)
              :spans (seq [s :in (line :spans) :let [from (max start (s :start)) to (min end (s :end))] :when (< from to)]
                       (merge s {:start (- from start) :end (- to start)}))
              :role (or role (line :role))))

(defn llines-window
  "The first BUDGET wrapped rows of LLINES at WIDTH -- the last with FROM-END."
  [llines width budget &named from-end role]
  (var rows 0)
  (def kept @[])
  (each l (if from-end (reverse llines) llines)
    (when (< rows budget)
      (def frags (lline-fragments l width))
      (def keep (- budget rows))
      (array/push kept (cond (<= (length frags) keep) l
                             from-end (cut-lline l :role role :start ((frags (- (length frags) keep)) 0))
                             (cut-lline l :end ((frags (dec keep)) 1) :role role)))
      (+= rows (min keep (length frags)))))
  (if from-end (reverse kept) kept))

(defn omission-text [hidden] (string "+" hidden " line" (if (= hidden 1) "" "s") " (click to expand)"))

(defn stop-words "The line a stopped call's card ends on." [stop]
  (def by (stop "by"))
  (def after (stop "after_ms"))
  (string (case by "operator" "stopped by you" "shutdown" "stopped: the gateway shut down while this ran"
            "model" "stopped by the model"
            (string "stopped" (if (format/text? (stop "reason")) (string ": " (stop "reason")) "")))
          (if (and after (not= by "shutdown")) (string " after " (format/format-turn-elapsed after)) "")))

(defn tool-output-llines
  "Tool output behind the ⎿ gutter, dimmed, collapsed to the 5-row window:
  two head rows, `+N lines (click to expand)', two tail rows."
  [row width]
  (def stop (and (dictionary? (row :metadata)) (dictionary? ((row :metadata) "stopped")) ((row :metadata) "stopped")))
  (def raw (string/trim (string (or (row :text) ""))))
  # An empty string a call returned prints as "": nothing to show.
  # A tab stands at the terminal's 8-column stops, so columns line up.
  (def lines (if (index-of raw ["" "\"\""]) @[] (tabbed-lines raw 8)))
  (def error-p (row :error-p))
  (def llines (seq [[i [l tabs]] :pairs lines]
                (lline :text l :spans tabs :tone (if error-p :danger :foreground) :dim true
                       :role (if (zero? i) :tool :tool-cont) :gutter-tone (if error-p :danger :muted))))
  (def rows (map |(length (lline-fragments $ width)) llines))
  (def total (sum rows))
  # The count is of lines, as the card's `[text: N lines]' counts them: those
  # the two windows do not show whole (a long line they cut counts as one),
  # never the rows they wrap to.
  (defn whole [rows]
    (var left 2) (var n 0)
    (each r rows (if (and (pos? left) (<= r left)) (do (++ n) (-= left r)) (set left 0)))
    n)
  [;(if (or (detail-open? (tool-row-expand-key row)) (<= total 5))
      llines
      [;(llines-window llines width 2)
       (lline :text (omission-text (- (length llines) (whole rows) (whole (reverse rows))))
              :tone :muted :role :tool-omission :gutter-tone :muted)
       ;(llines-window llines width 2 :from-end true :role :tool-cont)])
   ;(if stop [(lline :text (stop-words stop) :tone :muted :role (if (empty? llines) :tool :tool-cont) :gutter-tone :muted)] [])])

(defn tool-header-llines
  "The Developer card's header: the call as it went, its note in the title
  when it has one, the snippet under it while open; its time last."
  [row]
  (def took (if-let [t (call-duration row)] (string " · " t) ""))
  (if (tool-note row)
    [(append-lline-run (tool-summary-lline row) took :tone :muted)
     ;(if (detail-open? (tool-row-expand-key row)) (tool-command-llines row) [])]
    (tool-command-llines row :status-text (string (tool-status-text (row :tool-status)) took))))

# ------------------------------------------------------------------ row chrome

(defn redundant-finish-divider?
  "A terminal turn divider (the live bar at rest says it), not the eviction
  count notice sharing its shape, nor a turn's worked footer."
  [row]
  (and (dictionary? row) (= :finish-divider (row :kind)) (truthy? (row :outcome)) (not (row :worked))))

(defn message-timestamp-row? "Only user/assistant message blocks carry timestamps." [row]
  (and (dictionary? row) (= :text (row :kind)) (truthy? (index-of (row :role) ["user" "assistant"]))))

(defn transcript-clock
  "A row's clock: its fact's own time, or a stable first-paint time for
  live ephemera; dated when not today's, so a resumed session's turns are
  not read as today's."
  [row]
  (unless (row :at-ms) (put row :at-ms (math/floor (* 1000 (os/clock :realtime)))))
  (format/format-clock-stamp (row :at-ms)))

(defn stamp-transcript-llines
  "LINES with CLOCK muted at the right end of the first one's first row (a
  heading's too, a list item's, and a code block's label row), or on a row of its own
  above a rule, an image, a grid or a block that cannot be cut short;
  none where it would leave the first row's words under half its columns.
  CLOCK may be a list of stamps, longest first: the first that fits stands.
  MARK, a word saying what the row is (a steer's `added'), comes after
  them all and stands where the clock cannot, a frame under 40 wide too."
  [lines clock width &named mark]
  (if (empty? lines)
    lines
    (let [first-line (first lines)
          role (first-line :role)
          beside (and (not (first-line :rule)) (not (first-line :image)) (not (first-line :grid))
                      (index-of (if (indexed? role) (role 0) role) [:prose :status :heading :code :ordinal]))
          own (unless beside (lline :text "" :tone (first-line :tone) :fill (first-line :fill)))
          stamp (find |(aside-fits? (or own first-line) $ width) (if (bytes? clock) [clock] clock))
          marked (and (not stamp) mark (aside-fits? (or own first-line) mark width true))
          aside (cond stamp (seg :text stamp :tone :muted)
                      marked (put (seg :text mark :tone :muted) :mark true))]
      (cond (not aside) lines
            beside [(copy-lline first-line :aside aside) ;(array/slice lines 1)]
            [(put own :aside aside) ;lines]))))

(defn thinking? "Whether ROW is a thought still arriving." [row]
  (and (not (row :hydrated)) (not (row :voided)) (nil? (row :thought-ms))))


(def- md-cache (table/weak-keys 64))

(defn row-markdown-llines
  "MARKDOWN-LLINES over the trimmed RAW, memoized on the row's text
  revision, the width and the shadow.  While RAW arrives only what stands
  below its last settled place is read again, and a line that reads as it
  did keeps its table, so its laid-out rows (`line-laid`) are found again.
  What was worked out of its tables is kept for the next reading (:memo)."
  [row raw &named shadow width]
  (def key [(row :text-rev) (length raw) shadow width (row :hydrated)])
  (def hit (md-cache row))
  (if (and hit (deep= (hit :key) key))
    (hit :llines)
    (let [text (string/trim (string raw))
          arriving (not (row :hydrated))
          before (when (and hit (hit :text) (= shadow (hit :shadow)) (= width (hit :width)) (string/has-prefix? (hit :text) text)) hit)
          above (if before (before :text) "")
          v (if before (array/slice (before :llines) 0 (before :settled)) @[])
          kept (length v)
          memo (md/table-memo (when (and hit (= shadow (hit :shadow))) (hit :memo)))
          below (string/slice text (length above))
          settled @{:lines 0 :llines 0}]
      (array/concat v (md/markdown-llines below :shadow shadow :width width :arriving arriving :settled settled :memo memo))
      (unless shadow (fades/stamp-glints row v))
      (when before
        (for i kept (min (length v) (length (before :llines)))
          (def was ((before :llines) i))
          (when (and (not= was (v i)) (deep= was (v i))) (put v i was))))
      (def cut (if (zero? (settled :lines)) 0 (inc ((string/find-all "\n" below) (dec (settled :lines))))))
      (put md-cache row
           {:key key :llines v :shadow shadow :width width :memo (memo :now)
            :text (when arriving (string above (string/slice below 0 cut))) :settled (+ kept (settled :llines))})
      v)))

(defn- blank? [s] (all theme/blank-byte? (string (or s ""))))

(defn- diamond-spans
  "A `◆ Context ...' line's lead lit like a heading: the mark and its word."
  [t]
  (if (string/has-prefix? "◆ " t)
    (let [word-end (or (string/find " · " t) (length t))]
      @[(mspan 0 3 :tone :context-tools :bold true) (mspan 4 word-end :tone :foreground :bold true)])
    @[]))

(defn prompt-token-spans
  "LINE's prompt tokens (prompt-highlight.janet) as spans, moved OFFSET
  bytes along when LINE stands after a lead; FIRST when it opens the
  prompt, where a leading /command may stand."
  [line first &opt offset]
  (default offset 0)
  (seq [[s e tone] :in (hl/prompt-spans line :command first)] (mspan (+ offset s) (+ offset e) :tone tone)))

(defn- fork-line-fit
  "A fork's line T in ROOM columns. Too wide, it cuts the parent's title
  inside its quotes, so `after turn N' and what to do next stay; narrower,
  the title goes, then `after turn N', then what to do next takes its short
  words: it is the part kept longest, never dropped whole."
  [row t room]
  (def title (string/trim (or (row :fork-title) "")))
  (def title-room (- room (- (theme/text-display-width t) (theme/text-display-width title))))
  (def plain (merge row {:fork-turns 0 :fork-above false}))
  (def narrow (ig/fork-point-text plain "" true))
  (or (find |(and $ (<= (theme/text-display-width $) room))
            [t (when (>= title-room 4) (ig/fork-point-text row (text/clip title title-room)))
             (ig/fork-point-text row "") (ig/fork-point-text plain "") narrow])
      (text/clip narrow room)))

(defn row-llines
  "The logical lines for ROW under the row-chrome table; INSET, the columns
  a card insets them by, narrows a header that must stay one row."
  [row width &named inset]
  (unless (redundant-finish-divider? row)
    (def text (string (or (row :text) "")))
    (def lines
      (case (row :kind)
        :text
        (cond (= (row :role) "assistant")
              # While it streams, the answer paints only whole graphemes:
              # half a flag or a dangling joiner waits for the next delta.
              (let [text (if (or (row :hydrated) (row :voided)) text (string/slice text 0 (text/settled-length text)))]
                (pictures/answer-llines row (row-markdown-llines row text :width width) width (scope :image-protocol)))
              (= (row :role) "user")
              # Under :none the card has no ground to tell it from the
              # answer: its words are bold instead.
              (pictures/prompt-llines row
                                      (seq [[i [t tabs]] :pairs (tabbed-lines (string/trim text) text/code-tab-stop)]
                                        (lline :text t :tone :user-block :fill :user-block
                                               :bold (= :none (theme/effective-color-profile))
                                               :spans [;(prompt-token-spans t (zero? i)) ;tabs]))
                                      width (scope :image-protocol))
              (system-notice-llines (string/trim text) nil))
        :reasoning
        # A fold: collapsed, the header sums the thought up in its first
        # line (its newest while it streams); expanded, it gives the time
        # and the count over the thought itself.
        (let [open (fold-open? row)
              thinking (thinking? row)
              title (if thinking "Thinking…" "Thought")]
          (cond (blank? text) nil
                open
                # ~: the turn's reasoning count spans all its thoughts; with
                # none reported, four bytes a token.
                (let [n (or (row :reasoning-tokens) 0)
                      n (if (pos? n) n (math/ceil (/ (length (string/trim text)) 4)))
                      stats (string/join (filter identity [(and (row :thought-ms) (not thinking) (format/format-turn-elapsed (row :thought-ms)))
                                                           (and (not thinking) (pos? n) (string "~" (format/format-token-count n) " tokens"))])
                                         " · ")]
                  [(fold-header-lline true title :thought stats (- width (or inset 0)))
                   ;(row-markdown-llines row text :shadow true :width width)])
                (let [end (do (var e (length text)) (while (and (pos? e) (theme/blank-byte? (in text (dec e)))) (-- e)) e)
                      start (if thinking
                              (let [nl (last (string/find-all "\n" (string/slice text 0 end)))] (if nl (inc nl) 0))
                              (do (var s 0) (while (theme/blank-byte? (in text s)) (++ s)) s))
                      stop (if thinking end (or (string/find "\n" text start) (length text)))
                      body (first (md/markdown-llines (string/slice text start stop) :shadow true))]
                  [(fold-header-lline false title :thought (if (and body (not (body :rule))) (shown-text body) "")
                                      (- width (or inset 0)))])))
        :tool-call
        (cond (and (= (scope :detail) :standard) (not (detail-open? (tool-row-expand-key row))))
              [(tool-summary-lline row) ;(call-error-llines row)]
              [;(if (= (scope :detail) :standard)
                  [(tool-summary-lline row) ;(if (tool-command-string (row :tool-args)) (tool-command-llines row) [])]
                  (tool-header-llines row))
               ;(tool-output-llines row width)])
        :system-notice
        (if-let [summary (row-notice-summary row)]
          (let [title (title-phrases-lline [[(summary "name") "" nil nil]] :verb-tone :success)]
            (append-title-detail title (summary "comment"))
            [title ;(if (detail-open? [:notice row]) (system-notice-llines (string/trim text) nil) [])])
          (let [t (string/trim text)]
            (if-let [lbl (row-notice-label row)]
              (let [hang (- theme/transcript-detail-column ((theme/body-gutter :prose) 2))
                    l (lline :text "" :tone :system :hang hang)]
                (append-lline-run l lbl :bold true)
                (append-lline-run l (spaces (max 1 (- hang (theme/text-display-width lbl)))))
                [(append-lline-run l (util/one-line t))])
              (if (row-notice-bare? row)
                (map |(lline :text $ :tone :system :italic true :role :system-cont :spans (notice-url-spans $))
                     (if (empty? t) @[""] (string/split "\n" t)))
                (if (notice-fold? row)
                  # A several-line failure is a fold: its one-line summary
                  # (Standard's default), ▾ over every line of it once
                  # unfolded (Developer's).
                  (let [open (fold-open? row)]
                    [(error-summary-lline t :tone :diagnostic-block :role :diagnostic :italic true :keep "turn failed: " :open open)
                     ;(if open (map |(copy-lline $ :role :system-cont) (system-notice-llines t true)) [])])
                  (system-notice-llines (if (row :error-p) (format/http-said t) t) (row :error-p)))))))
        :finish-divider (let [t (if (row :worked) (ig/turn-worked-text (row :worked)) (string/trim text))
                              build |(lline :text $ :tone :muted :role :status :hang 2 :spans (diamond-spans $))
                              room ((lline-widths (build t) width) 0)
                              parts (string/split " · " t)]
                          # Too wide for one row: whole " · " parts go from the end
                          # (the time and the calls stay longest), never a lone word
                          # wrapped; the time alone too wide loses its "for"/"after"
                          # (`Worked 4.5s'), then the time itself (`Worked'), never cut
                          # inside its digits; only the bare word is cut with its …, so
                          # the line never takes a short window's rows from the reply.
                          # A retried turn's keeps the provider and what it said, cut
                          # with its …: nothing else may say why it waited.
                          (def lead (peg/match ~(* (<- (to " ")) " " (+ "for " "after ") (<- (some 1)) -1)
                                               (first parts)))
                          [(build (cond
                                    (row :fork-point) (fork-line-fit row t room)
                                    (row :retry-tally) (text/clip t room)
                                    (or (find |(<= (theme/text-display-width $) room)
                                              [;(seq [n :down-to [(length parts) 1]]
                                                  (string/join (array/slice parts 0 n) " · "))
                                               ;(if lead [(string (lead 0) " " (lead 1)) (lead 0)] [])])
                                        (text/clip (if lead (lead 0) (first parts)) room))))])
        :eviction-divider (let [t (string/trim text)]
                            [(lline :text t :tone :muted :role :status :hang 2 :dim true :spans (diamond-spans t))])
        :pending-input nil
        nil))
    # A prompt added to a running turn says so by its clock, as /export
    # and /tree do: it is no turn of its own. A narrow window keeps the
    # short `added' with the clock, then `added' alone: the mark outlives
    # the clock, never the other way round.
    (if (message-timestamp-row? row)
      (let [clock (transcript-clock row)]
        (if (row :steer-p)
          (stamp-transcript-llines (or lines @[]) [(string "added while it ran · " clock) (string "added · " clock)]
                                   width :mark "added")
          (stamp-transcript-llines (or lines @[]) clock width)))
      lines)))

(defn row-llines-with-eviction
  "ROW-LLINES with evicted and voided rows dimmed, a sealed voided row closing
  on its label."
  [row width &named inset]
  (var lines (or (row-llines row width :inset inset) @[]))
  (when (or (row :evicted-p) (row :voided))
    (set lines (map |(copy-lline $ :dim true) lines)))
  (if (bytes? (row :voided))
    [;lines (lline :text (row :voided) :tone :muted :role :status :dim true)]
    lines))

(defn row-block-fill
  "The background tone ITEM's block paints behind its body and pads, nil on
  the canvas."
  [item]
  (when (and (dictionary? item) (not (item :group)))
    (cond (or (row-notice-summary item) (row-notice-label item) (row-notice-bare? item)) nil
          (= (item :kind) :system-notice) (if (item :error-p) :diagnostic-block :system-block)
          (or (not= (item :kind) :text) (= (item :role) "assistant")) nil
          (= (item :role) "user") :user-block
          :system-block)))

(defn row-block-padding?
  "Whether ROW owns padding: thoughts, compact notices and Standard tools own none."
  [row]
  (not (or (redundant-finish-divider? row)
           (and (dictionary? row) (row :group))
           (row-notice-summary row)
           (= :reasoning (row :kind))
           (and (= (scope :detail) :standard) (= :tool-call (row :kind))))))

(defn row-hover-llines "Hover paint for ROW." [row llines]
  (cond
    (not= row (scope :hover-row)) llines
    (and (= :text (row :kind)) (= "user" (row :role)))
    (map |(copy-lline $ :fill :user-block-hover :tone (if (= :user-block ($ :tone)) :user-block-hover ($ :tone))) llines)
    (or (fold-block row) (and (= (scope :detail) :standard) (or (= :tool-call (row :kind)) (row-notice-summary row))))
    # The header lights: the first line with words, past a block's pad.
    (if-let [i (find-index |(not (blank? ($ :text))) llines)]
      [;(array/slice llines 0 i)
       (copy-lline (llines i) :tone :disclosure-hover :shadow nil
                   :spans (map |(merge $ {:tone :disclosure-hover}) ((llines i) :spans)))
       ;(array/slice llines (inc i))]
      llines)
    (map |(copy-lline $ :fill (or ($ :fill) :hover)) llines)))

(defn display-block
  "One rendered transcript unit: painted LINES, PLAIN-LINES and each plain
  line's FACTS (`plain-facts`), the ROW (or run) it came from, per-line
  REFS when it holds several owners, its FILL."
  [& kvs]
  (def t @{:lines @[] :plain-lines @[] :facts @[] :retention :live-only :kind :text :row nil :refs nil :fill nil})
  (each [k v] (partition 2 kvs) (put t k v))
  t)

(defn- row-key
  "The fields of ROW its display is a function of, a running call's whole
  seconds among them, its text's revision first."
  [row]
  [(row :text-rev) (row :kind) (row :role) (row :text) (row :tool-name) (row :tool-args) (row :tool-status)
   (row :metadata) (row :hydrated) (row :error-p) (row :evicted-p) (row :voided) (row :thought-ms)
   (row :reasoning-tokens) (row :started-ms) (row :ended-ms) (live-call-elapsed row)])

(defn- look-key
  "What every block's look is a function of at WIDTH beside its own rows:
  ITEM the block's row or run, STATE what else shapes it."
  [item width state]
  [width theme/palette (theme/effective-color-profile) (scope :detail) (scope :expanded)
   (scope :image-protocol) state (= item (scope :hover-row)) (scope :hover-target)])

(defn- rewrap-alone?
  "Whether a block kept under look key WAS needs only new wrapping, or new
  words, to stand under KEY: the width differs, the view does not (where
  the pointer rests aside)."
  [was key]
  (and (not= (was 0) (key 0)) (= (tuple/slice was 1 7) (tuple/slice key 1 7))))

(def- block-cache (table/weak-keys 256))

(defn- mark-fading-rows [lines fade item]
  (each l lines (put fade-line l [fade item])))

(defn note-row-fades
  "Mark block B's painted rows with the fade of the place ROW stands in,
  while the render scope paints for a terminal (:fades): a running turn's
  newest words, a finished thought's folded line under the live bar."
  [row b]
  (when (and (scope :fades) (dictionary? row) (not (row :group)))
    (def live (and (row :turn-id) (= (row :turn-id) (scope :live-turn))))
    (cond
      (and (= :text (row :kind)) (= "assistant" (row :role)))
      (if-let [fade (fades/turn-words-fade (row :turn-id) row live)]
        (do (mark-fading-rows (b :lines) fade row)
          (unless live (fades/forget-turn-words (row :turn-id))))
        nil)
      (and (= :reasoning (row :kind)) (= (scope :detail) :standard) (not (thinking? row)))
      (when-let [fade (fades/thought-fade row (max 1 (length (string/split " " (string/trim (string (first (b :plain-lines))))))) live)]
        (mark-fading-rows (b :lines) fade row))))
  b)

(defn- line-owners
  "The owner of each of ROW's block's COUNT rows, its LLINES opening on
  TOPS, or nil when all are ROW's: a line a stand-in owns (a call's error
  fold) answers for it."
  [row llines tops count]
  (when (some |($ :owner) llines)
    (mapcat (fn [[i l]] (array/new-filled (- (get tops (inc i) count) (tops i)) (or (l :owner) row))) (pairs llines))))

(defn- plainer
  "ROW, which raised as it was laid out, with less to go wrong: a call by
  its name alone, else the line that says a step could not be shown.  Nil
  when it is that line already."
  [row]
  (cond (and (= :tool-call (row :kind)) (or (row :metadata) (not= "" (or (row :tool-args) ""))))
        (merge-into row {:tool-args "" :metadata nil})
        (not= :system-notice (row :kind))
        (merge-into row {:kind :system-notice :role "system" :hydrated true :voided nil :metadata nil
                         :text (ig/unshown-text 1)})))

(defn row-display-block
  "One row's display block, its padding included when its policy owns any;
  memoized on everything the block is a function of; its rows marked for
  the fade of the place it stands in (note-row-fades).  A row that raises
  is said to the scope's :on-fault and laid out `plainer', so that it never
  keeps the others from the screen."
  [row &named width]
  (def width (or width 80))
  (def key [(look-key row width (fold-flipped? row)) (row-key row)])
  (def hit (block-cache row))
  (defn laid []
    (let [fill (row-block-fill row)
          body (row-llines-with-eviction row width)
          llines (cond (not (row-block-padding? row)) body
                       (some |(or ($ :rule) (not (blank? ($ :text)))) body)
                       [(block-pad-lline fill) ;body (block-pad-lline fill)]
                       @[])
          shown (row-hover-llines row llines)
          [lines plains facts tops] (llines-rows shown width)
          images (seq [[i l] :pairs shown :when (l :image)] [(tops i) (l :image)])
          b (display-block :retention (row :retention) :kind (row :kind) :row row :fill fill
                           :lines lines :plain-lines plains :facts facts :images images
                           :llines shown :tops tops :refs (line-owners row shown tops (length lines)))]
      (put block-cache row [key b])
      (note-row-fades row b)))
  (if (and hit (deep= (hit 0) key))
    (note-row-fades row (hit 1))
    (try (laid)
      ([err fib]
        (unless (plainer row) (propagate err fib))
        (when-let [f (scope :on-fault)] (f err fib))
        (row-display-block row :width width)))))

# -------------------------------------------------------- the Standard work trail

(defn- user-prompt? [row] (and (= :text (row :kind)) (= "user" (row :role))))

(defn group-rows
  "ROWS as projection items, in order: a row, or -- in the Standard viewport --
  one run per turn holding its whole work trail (calls, thoughts, summarized
  notices) under one `Ran N commands', the turn's newest words after it.
  A prompt added while the turn ran parts it: the words that answered what
  came before stay too, unless calls followed them.
  Unsummarized notices and diagnostics stay their own items.  In Developer
  every row stands alone."
  [rows]
  (if (= (scope :detail) :developer)
    (array/slice rows)
    (let [ended @{} newest @{} items @[]]
      # From the end: a turn is DONE once the words to keep are found, up to
      # the next prompt added to it.
      (def done @{})
      (loop [i :down-to [(dec (length rows)) 0] :let [row (rows i) turn (row :turn-id)] :when turn]
        (cond (row :outcome) (put ended turn true)
              (user-prompt? row) (put done turn :prompt)
              (= true (done turn)) nil
              (and (ig/assistant-text? row) (not (blank? (row :text)))) (do (put done turn true) (put newest row true))
              (and (= :tool-call (row :kind)) (= :prompt (done turn))) (put done turn true)))
      (var run nil)
      (var aside @[])
      (defn close-run []
        (when run (array/push items run) (set run nil))
        (array/concat items aside)
        (set aside @[]))
      (each row rows
        (cond
          (and (row :turn-id) (not (row :outcome)) (not (user-prompt? row)))
          (do
            (when (and run (not= (row :turn-id) (run :turn-id))) (close-run))
            (cond (or (index-of (row :kind) [:tool-call :reasoning]) (row-notice-summary row))
                  (do (unless run (set run @{:group true :turn-id (row :turn-id) :members @[] :key [:process (row :turn-id)]}))
                    (array/push (run :members) row))
                  (= :system-notice (row :kind)) (do (close-run) (array/push items row))
                  (ig/assistant-text? row)
                  (if (newest row)
                    (array/push aside row)
                    # Earlier words of the turn (said between its calls) ride
                    # in the run: shown when it is opened, never dropped.
                    (unless (blank? (row :text))
                      (unless run (set run @{:group true :turn-id (row :turn-id) :members @[] :key [:process (row :turn-id)]}))
                      (array/push (run :members) row)))
                  (do (close-run) (array/push items row))))
          (do (close-run) (array/push items row))))
      (close-run)
      (each item items
        (when (item :group)
          (put item :live (not (ended (item :turn-id))))))
      items)))

(defn- newest-round
  "The newest round of a run's calls: the calls after its last thought or
  answer boundary."
  [members]
  (def calls @[])
  (loop [i :down-to [(dec (length members)) 0] :until (and (not (empty? calls)) (not= :tool-call ((members i) :kind)))]
    (when (= :tool-call ((members i) :kind)) (array/insert calls 0 (members i))))
  calls)

(defn- call-family-entries
  "What command call ROW did as activity entries [FAMILY SOURCE ...]: the
  files its diff names as edits, else what its words name -- nil when it
  ran something no family but `command' names (a script, a note)."
  [row]
  (def files (row-diff-files row))
  (if (not (empty? files))
    (map |[:edit (format/text? ($ "path")) nil] files)
    (when-let [a (row-activity row)]
      (def es (a :entries))
      (unless (or (a :note) (empty? es) (some |(index-of ($ 0) [:command :eval :define]) es))
        es))))

(defn- commands-by-family
  "COMMANDS' counts by family, `read 2 files', `edited 1 file', `waited
  5s', in first-appearance order -- nil when any call names no family."
  [commands running]
  (def per (map call-family-entries commands))
  (unless (or (empty? per) (some nil? per))
    (def entries (array/concat @[] ;per))
    (seq [family :in (distinct (map first entries))
          :let [es (filter |(= family ($ 0)) entries)
                props (activity/family-props family)
                # Edits that only made new files say so, as each row does.
                made (and (= family :edit) (not running)
                          (let [cs (seq [[c e] :in (map tuple commands per) :when (some |(= :edit ($ 0)) e)] c)]
                            (and (not (empty? cs))
                                 (all |(string/has-prefix? "Created " (or (tool-summary-words $) "")) cs))))
                verb (if made "created" (string/ascii-lower (props (if running :present :past))))
                n (length (distinct (map |(or ($ 1) $) es)))]]
      (if (= family :wait)
        (let [t (activity/waits-text (map |($ 1) es))] (if (empty? t) verb (string verb " " t)))
        (string verb " " n " " (props (if (= 1 n) :one :many)))))))

(defn group-title
  "A run's one line: `Ran 3 commands, made 1 tool call' once done,
  `Running 3 commands, making 1 tool call…' while it works,
  and without calls by what it holds: `Thinking…' / `Thought', `2 cut-off
  attempts', else `Earlier words'."
  [group]
  (def members (group :members))
  (def calls (filter |(= :tool-call ($ :kind)) members))
  # A call put in the background still runs: it is not done till its exit.
  (def running (some |(index-of ($ :tool-status) ["running" "background"]) calls))
  (def mutations (count row-notice-summary members))
  (def cut-off (count |(bytes? ($ :voided)) members))
  (def tools (count |(not (command-call? $)) calls))
  (def commands (- (length calls) tools))
  # While a call still runs the verbs are the present's: "Ran" over a
  # command not done yet reads as finished.
  # Commands that only read, search, list, wait or edit say so: `Read 1
  # file, edited 1 file', not `Ran 2 commands'.
  # A run stopped mid-way did not do the whole of what it set out to: its
  # family words stay in the present ("Waiting 20s") and it says stopped.
  (def stopped (and (not running) (some |(= "stopped" ($ :tool-status)) calls)))
  # Calls that failed: all of them, and the run's words are what it set out
  # to do, said failed ("Listing 1 directory · failed"); some, it counts them.
  (def failed (if (or running stopped) 0
                (count |(or ($ :error-p) (index-of ($ :tool-status) ["error" "exited"])) calls)))
  (def all-failed (and (pos? failed) (= failed (length calls))))
  (def named (and (pos? commands) (commands-by-family (filter command-call? calls) (or running stopped all-failed))))
  (def counts (filter identity [;(or named [])
                                (and (not named) (or (pos? commands) (zero? tools)) (string (if running "running " "ran ") commands " command" (if (= commands 1) "" "s")))
                                (and (pos? tools) (string (if running "making " "made ") tools " tool call" (if (= tools 1) "" "s")))]))
  (cond (or (not (empty? calls)) (pos? mutations))
        (let [head (first counts)]
          (string (util/capitalized head)
                  (string/join (map |(string ", " $) (array/slice counts 1)) "")
                  (if (pos? mutations) (string ", Mutated " (util/plural mutations "time")) "")
                  (cond running "…" stopped " · stopped" all-failed " · failed"
                        (pos? failed) (string " · " failed " failed") "")))
        (some |(and (= :reasoning ($ :kind)) (thinking? $)) members) "Thinking…"
        # A failed attempt's label is on its last row.
        (and (pos? cut-off) (all |($ :voided) members)) (util/plural cut-off "cut-off attempt")
        (some |(= :reasoning ($ :kind)) members) "Thought"
        "Earlier words"))

(def- group-cache (table/weak-keys 64))

(defn- group-card
  "A run's card: its title the heading of a panel of its listed calls, each
  line an element owned by the row it shows."
  [group width]
  (def open (detail-open? (group :key)))
  # Open adds the run's thinking and notices; a run of calls alone has
  # nothing more to show, and an arrow that opens nothing reads as broken:
  # its title stands plain (each call still opens on its own).
  (def foldable (some |(or (row-notice-summary $) (and (= :reasoning ($ :kind)) (not (blank? ($ :text))))
                          (ig/assistant-text? $))
                      (group :members)))
  (def title (lline :text (group-title group) :tone :muted
                    :role (cond (not foldable) :prose open :disclosure-open :disclosure) :gutter-tone :muted))
  (def title (if (= group (scope :hover-row)) (copy-lline title :tone :disclosure-hover) title))
  (def listing (cond open (filter |(or (= :tool-call ($ :kind)) (row-notice-summary $) (ig/assistant-text? $)
                                       (and (= :reasoning ($ :kind)) (not (blank? ($ :text))))) (group :members))
                     (group :live) (newest-round (group :members))
                     (filter |(= :tool-call ($ :kind)) (group :members))))
  (defn nodes [llines owner] (seq [l :in llines] (util/pause) (put (line-node l width) :owner (or (l :owner) owner))))
  (def members
    (mapcat (fn [row]
              (def body (if (= :tool-call (row :kind))
                          # Measured in the card's inset gutter, the row it is laid in.
                          [(run-tail-lline row width :role [:prose 2]) ;(diff-file-llines row width :role [:prose 2])
                           ;(if (detail-open? (tool-row-expand-key row))
                              [;(if (tool-command-string (row :tool-args)) (tool-command-llines row) []) ;(tool-output-llines row width)]
                              (call-error-llines row :role [:tool 2]))]
                          (row-llines-with-eviction row width :inset 2)))
              (nodes (map |(copy-lline $ :role (if (index-of ($ :role) [:prose :disclosure :disclosure-open]) [($ :role) 2] ($ :role)))
                          body)
                     row))
            listing))
  # One call whose own words are the title: the title would say it twice
  # (three times live, the spinner's label too), so the call line alone.
  (def lone (and (not open) (not foldable) (= 1 (length listing)) (= :tool-call ((first listing) :kind))))
  (def bare-title (let [t (group-title group)]
                    (cond (string/has-suffix? "…" t) (string/slice t 0 (- (length t) (length "…")))
                          (string/has-suffix? " · stopped" t) (string/slice t 0 (- (length t) (length " · stopped")))
                          t)))
  (def echo (and lone (= bare-title (tool-summary-words (first listing)))))
  (def card (panel/panel {:heading (unless echo (first (nodes [title] :group)))} ;members))
  (def [lines plains facts] (element-rows card width))
  [lines plains (mapcat |(array/new-filled (($ :rect) 3) ($ :owner)) (card :children)) facts])

(defn- group-look [group width] (look-key group width (group :live)))

(defn- group-block
  "GROUP's display block of a card laid out as [lines plains refs facts]."
  [group [lines plains refs facts]]
  (display-block :kind :tool-call :row group :lines lines :plain-lines plains :facts facts
                 :refs (map |(if (= $ :group) group $) refs)))

(defn group-display-block
  "A run rendered: its title (▸ shut, ▾ open), then its calls listed one line
  each while open, or while it is live the newest round under the title.
  Memoized on its first row, keyed on everything the card is a function
  of; the run's own table is new each projection, so its rows own refs."
  [group width]
  (def key [(group-look group width) ;(map row-key (group :members)) ;(map fold-flipped? (group :members))])
  (def members (tuple ;(group :members)))
  (def hit (group-cache (first members)))
  (group-block group (if (and hit (= (hit 1) members) (deep= (hit 0) key)) (hit 2)
                       (let [v (try (group-card group width)
                                 # The row that raised is laid out plainer, then the card again.
                                 ([_] (each row members (row-display-block row :width width))
                                   (group-card group width)))]
                         (put group-cache (first members) [key members v])
                         v))))

(defn- item-block [item width]
  (if (item :group) (group-display-block item width) (row-display-block item :width width)))

(defn- projection-items [state]
  (group-rows (filter |(not= :pending-input ($ :kind)) (ig/transcript-rows state))))

(defn- rebound
  "Block B of a row that gives way, as the block of the row NOW (old row ->
  new) has for it; nil where a stand-in owns a line of it."
  [b now]
  (when (all |(or (nil? $) (now $)) (or (b :refs) []))
    (merge b {:row (now (b :row)) :refs (when (b :refs) (map |(when $ (now $)) (b :refs)))})))

(defn keep-blocks
  "The rows OLD give way to NEW, another session's or the same one's
  replayed: a new row that says what an old one said is laid out already,
  its block taken over.  Every other block is let go: the caches hold the
  rows of what they keep, and would hold a session left for good."
  [old new]
  (defn place [row] [(row :log-position) (row :kind) (row :tool-call-id)])
  (defn says [row] (tuple/slice (row-key row) 1))
  (def at (tabseq [row :in new :when (row :log-position)] (place row) row))
  (def now @{:group :group})
  (each row old
    (when-let [to (at (place row))] (when (deep= (says row) (says to)) (put now row to))))
  (def blocks (seq [row :in old :let [to (now row) hit (block-cache row) b (and to hit (rebound (hit 1) now))] :when b]
                [to [[((hit 0) 0) (row-key to)] b]]))
  (def groups (seq [[key members [lines plains refs facts]] :in (filter identity (map |(group-cache $) old))
                    :when (and (all now members) (all now refs))
                    :let [to (tuple ;(map now members)) n (length to)]]
                [(first to) [[(key 0) ;(map row-key to) ;(tuple/slice key (inc n))] to [lines plains (map now refs) facts]]]))
  (each t [block-cache group-cache md-cache] (table/clear t))
  (each [row v] blocks (put block-cache row v))
  (each [row v] groups (put group-cache row v)))

# A session whose width changed is long to lay out afresh.  Till that is
# done (tui/frame, in slices) it is projected from drafts: a block as it
# was laid out at the width before, only the lines near what the band shows
# wrapped anew (`lay-near`).  A line's rows keep their facts and owners, so
# a click, a copy and a held place read a draft as they do the real block.

(defn- block-before
  "ITEM's block as it was laid out at another width than WIDTH, or nil:
  laid out at WIDTH, never, or in another view."
  [item width]
  (if (item :group)
    (when-let [[[was] _ card] (group-cache (first (item :members)))]
      (when (rewrap-alone? was (group-look item width)) (group-block item card)))
    (when-let [[[was] b] (block-cache item)]
      (when (rewrap-alone? was (look-key item width (fold-flipped? item))) b))))

(defn lay-out-blocks
  "Lay out every block of STATE at WIDTH into the caches, the newest first:
  a reply still arriving is the first to go on."
  [state width]
  (each item (reverse (projection-items state)) (item-block item width)))

# A session just opened has no block at all: the blocks about the place it
# opens at show as soon as they are laid out, the rest once all are
# (tui/frame).

(defn- item-rows [item] (if (item :group) (item :members) [item]))

(defn- never-laid? [item]
  (nil? (if (item :group) (group-cache (first (item :members))) (block-cache item))))

(defn rows-to-lay
  "About how many rows of STATE have no layout at WIDTH: those laid out at
  another width alone, and as many as the text of those never laid out fills."
  [state width]
  (sum (seq [item :in (projection-items state)]
         (if-let [before (block-before item width)]
           (length (before :lines))
           (if (never-laid? item)
             (sum (map |(let [t (string (or ($ :text) ""))] (+ 1 (length (string/find-all "\n" t)) (div (length t) width))) (item-rows item)))
             0)))))

(def- piece-lines "A part of an answer has as many lines at least: a shorter answer is laid out whole." 200)

(defn- piece
  "ROW's block at WIDTH, or of a long answer never laid out the block of a
  part of it, LINES lines of its text or more: its first, or with UP its
  last.  Kept in PIECES by row, so that a part once laid out stays."
  [row width lines up pieces]
  (def had (pieces row))
  (if (and had (>= (had :asked) lines))
    (merge (row-display-block (had :row) :width width) {:row row :part (had :part)})
    (if-let [text (when (and (= :text (row :kind)) (= "assistant" (row :role)) (row :hydrated) (never-laid? row))
                    (string/trim (string (row :text))))
             asked (max lines piece-lines)
             at (md/cut-at text asked up)]
      (do (put pieces row {:asked asked :part (if up :end :start)
                           :row (merge row {:text (if up (string/slice text at) (string/slice text 0 at))})})
        (piece row width lines up pieces))
      (do (put pieces row nil) (row-display-block row :width width)))))

(defn blocks-near
  "The blocks of STATE at WIDTH about a place, laid out before the others:
  AT, [log-position unit] of a pin (tui/frame), or nil for the end.  BEFORE
  and AFTER are the rows wanted on each side of it; where the conversation
  ends short of AFTER, as many more before.  They open on the prompt they
  answer.  PIECES, a table kept with the place, holds the parts of long
  answers and how far up the blocks went, so that they never give way to
  newer ones.  [blocks above below]: ABOVE and BELOW whether any more stand
  there; ABOVE is the number of rows under which some are missing, the
  prompt's where rows between it and the rest are."
  [state width at before after pieces]
  (def items (projection-items state))
  (defn block [item lines up]
    (if (item :group) (group-display-block item width) (piece item width lines up pieces)))
  (def [position unit] (or at [math/inf 0]))
  (def place (or (find-index (fn [item] (some |(>= (or ($ :log-position) -1) position) (item-rows item))) items) (length items)))
  (def blocks @[])
  # Down from the place, UNIT units into its block: each is of two lines of
  # the text at most (a table's header, rule and first row, and the blank).
  (var i place)
  (var room (+ after (* 2 (or unit 0))))
  (while (and (pos? room) (< i (length items)))
    (def b (block (items i) room false))
    (array/push blocks b)
    (-= room (length (b :lines)))
    (++ i)
    (when (= :start (b :part)) (set room 0) (-- i)))
  (def below (< i (length items)))
  # Up from it.
  (def missing (if at (max 0 room) 0))
  (var room (+ before missing))
  (var i place)
  (var part false)
  (while (and (not part) (pos? i) (or (pos? room) (> i (get pieces :top math/inf))))
    (-- i)
    (def b (block (items i) (max 1 room) true))
    (array/insert blocks 0 b)
    (-= room (length (b :lines)))
    (set part (= :end (b :part))))
  (put pieces :top i)
  (defn prompt? [i] (let [item (items i)] (and (user-prompt? item) (not (item :steer-p)))))
  (def asked (when (and (pos? i) (not (and (< i (length items)) (not part) (prompt? i)))) (find prompt? (range (dec i) -1 -1))))
  (def lone (and asked (or part (< asked (dec i)))))
  (when asked (array/insert blocks 0 (block (items asked) 1 false)))
  [(filter |(not (empty? ($ :lines))) blocks)
   (cond lone (length ((first blocks) :lines))
         (or part (pos? (or asked i))) 0)
   below])

(defn- draft-block
  "ITEM's draft at WIDTH, or nil when its block is to be laid out for real;
  a row's is kept in DRAFTS, the lines wrapped anew in it."
  [item width drafts]
  (when-let [before (block-before item width)]
    (def kept (drafts item))
    # A picture is fitted to the width it was laid out for: none here.
    (def d (if (and kept (= before (kept :draft-of))) kept (merge before {:draft-of before :images nil})))
    (unless (item :group) (put drafts item d))
    (note-row-fades item d)))

(def- whole-draft-rows "A block of so few rows is laid out for real once it nears the band." 60)

(defn- wrap-draft-lines
  "Wrap draft B's lines on its rows [FROM TO) at WIDTH.  Whether any was not yet."
  [b from to width]
  (def {:llines llines :tops tops :plain-lines plains :row row} b)
  (def wrapped ((if (b :wrapped) b (put b :wrapped @{})) :wrapped))
  (defn end-of [i] (get tops (inc i) (length plains)))
  (def due (seq [i :range [0 (length llines)] :when (and (not (wrapped i)) (< (tops i) to) (> (end-of i) from))] i))
  (when-let [head (first due) tail (last due)]
    (def [at past] [(tops head) (end-of tail)])
    (def [painted plain facts opens]
      (stacked (seq [i :range [head (inc tail)]]
                 (if (wrapped i)
                   (map |(array/slice (b $) (tops i) (end-of i)) [:lines :plain-lines :facts])
                   (do (put wrapped i true) (lline-rows (llines i) width))))))
    (each [k rows] [[:lines painted] [:plain-lines plain] [:facts facts]]
      (put b k (array/concat (array/slice (b k) 0 at) rows (array/slice (b k) past))))
    (put b :tops (array/concat (array/slice tops 0 head) (map |(+ at $) opens)
                               (map |(+ $ (- (length plain) (- past at))) (array/slice tops (inc tail)))))
    (put b :refs (line-owners row llines (b :tops) (length (b :plain-lines))))
    true))

(defn lay-near
  "Lay out at WIDTH what the drafts of BLOCKS (`project-state`'s, stacked by
  `transcript-line-table`) hold on the content rows of SPANS, [from to)
  each: a small block for real, of a long one the lines there.  Whether
  any was not yet."
  [blocks spans width]
  (var any false)
  (each b blocks
    (when (b :draft-of)
      (def [at rows] [(b :at) (length (b :lines))])
      (each [from to] spans
        (when (and at (< from (+ at rows)) (> to at))
          (if (or (<= rows whole-draft-rows) (nil? (b :llines)))
            (do (item-block (b :row) width) (set any true))
            (when (wrap-draft-lines b (- from at) (- to at) width) (set any true)))))))
  any)

(defn project-state
  "Project STATE's conversation in order at WIDTH: one display block per
  item, queued prompts left to the status band.  With DRAFTS, a table kept
  while the width stands, a block laid out at another width is a draft."
  [state &named width drafts]
  (def width (or width 80))
  (seq [item :in (projection-items state)
        :let [b (or (and drafts (draft-block item width drafts)) (item-block item width))]
        :when (and b (not (empty? (b :lines))))]
    b))

(defn transcript-line-table
  "Flatten BLOCKS into parallel paint, copy and hit-test lanes: [lines
  plains refs bands facts], BANDS the picture bands as [LINE IMAGE] each,
  LINE the content index the band opens on, FACTS each plain row's
  (`plain-facts`); each block's :at is the row it opens on.  Blocks stand one canvas row apart: two touching canvas pads
  share one row, and a user or filled block with none gets an unowned one."
  [blocks]
  (def lines @[]) (def plains @[]) (def refs @[]) (def bands @[]) (def facts @[])
  (var previous-fill nil) (var previous-heavy nil)
  (defn emit [p pl r &opt f] (array/push lines p) (array/push plains pl) (array/push refs r) (array/push facts f))
  (defn canvas-pad? [plain owner]
    (and plain (empty? (string/trim plain " ")) (dictionary? owner) (not (owner :group))
         (row-block-padding? owner) (nil? (row-block-fill owner))))
  (each b blocks
    (unless (empty? (b :lines))
      (def fill (b :fill))
      (def row (b :row))
      (def heavy (or (and row (not (row :group)) (= :text (row :kind)) (= "user" (row :role)))
                     (and row (row :group))))
      (def opening-pad (canvas-pad? (first (b :plain-lines)) (if (b :refs) (first (b :refs)) row)))
      (def closing-pad (canvas-pad? (last plains) (last refs)))
      (unless (empty? lines)
        (cond (and closing-pad opening-pad) (do (array/pop lines) (array/pop plains) (array/pop refs) (array/pop facts))
              (or closing-pad opening-pad) nil
              (or (and previous-fill fill) previous-heavy heavy) (emit "" "" nil)))
      (def base (length lines))
      (put b :at base)
      (each [at image] (or (b :images) []) (array/push bands [(+ base at) image]))
      (eachp [i l] (b :lines)
        (emit l (get (b :plain-lines) i "") (if (b :refs) ((b :refs) i) row) (get (b :facts) i)))
      (set previous-fill fill)
      (set previous-heavy heavy)))
  [lines plains refs bands facts])
