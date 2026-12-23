# tree.janet -- /tree: the session's checkpoints as a picker -- the metro,
# the turn fold, the files preview, and the confirm stage over a turn.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/tree.lisp.  The listing (GET
# /api/gateway/sessions/ID/checkpoints) is one row per checkpoint: the
# dialog folds a turn's tool rows under it (Right opens them, Left folds
# them, a tool row's Left folds its turn), every turn starting closed, and
# paints the turns as the metro -- one rail per line, the head's line the
# leftmost, a line branched off it a rail of its own joined to the turn it
# left by a fork -- each turn's clock time ahead of the rails and, flush
# right, how it ended, its calls and how long it ran.  The highlighted row
# with a capture fetches its changed files, staged on the frame clock
# (.../checkpoints/CID/files): "· 3 file changes: a, b, c, +2 more".
# Enter on a prompt row opens the confirm stage: continue from the turn,
# rewind to before its message, or the same with the code changes, the
# highlighted move drawn as a sentence over the graph the tree opened on;
# a tool row navigates at once.
#
# The listing is read off the loop: the picker opens on "Reading the
# tree…" and the rows land into it, the selection on the head.

(import ../util)
(import ../client)
(import ./theme)
(import ./format)
(import ./dialog)
(import ./gateway :as gw)
(import ./transcript/layout :as lay)
(import ./transcript/ingest :as ig)
(import ./composer)
(import ./paint)
(import ./model :as m)

(def seg lay/seg)

(var navigate
  "(fn [model cmd]): send a navigate_checkpoint COMMAND down the gateway lane,
  its answer the notice (tui/commands sets it)."
  nil)

(defn turn-running-text
  "The refusal of a move asked while a turn runs: AGAIN is the command that
  asks it again once Esc has stopped the turn (\"/undo\")."
  [again]
  (string "A turn is running: Esc stops it, then " again))

(var http-get
  "(fn [model path then]): GET PATH from MODEL's gateway off the loop, THEN
  getting (model [status body]); [0 {}] when it could not be asked."
  (fn [model path then]
    (def port (get-in model [:client :port]))
    (dialog/off-loop model
                     (fn [] (if port (client/http-get port path) [0 @{}]))
                     (fn [model answer]
                       (then model (if (dialog/off-loop-failure answer) [0 @{}] answer))))))

(defn- str [v] (when (or (string? v) (buffer? v)) (string v)))
(defn- yes [v] (= true v))

# ---------------------------------------------- the files preview, the confirm stage

(defn checkpoint-file-change-label
  "\"N file change(s)\": the singular drops the s."
  [count]
  (util/plural count "file change"))

(defn checkpoint-file-list-label
  "Up to MAX-PATHS paths \", \"-joined with a \", +K more\" overflow tail."
  [paths &opt max-paths]
  (default max-paths 3)
  (def shown (array/slice paths 0 (min max-paths (length paths))))
  (def overflow (- (length paths) (length shown)))
  (string (string/join shown ", ") (if (pos? overflow) (string ", +" overflow " more") "")))

(defn checkpoint-files-suffix
  "The selected row's files chrome: \"  ·  N file changes\" bare until the
  path list lands, then \": p1, p2, p3, +K more\".  Empty PATHS keep the bare
  count."
  [count &opt paths]
  (string "  ·  " (checkpoint-file-change-label count)
          (if (and paths (not (empty? paths))) (string ": " (checkpoint-file-list-label paths)) "")))

(defn checkpoint-row-ensure-files
  "The lazy files arm for one highlighted /tree ROW: a row without a
  capture never fetches, a loaded row never fetches again, nor does one
  whose fetch is out; FETCH (fn [checkpoint-id then]) hands THEN (files ok),
  and a failed fetch leaves the row bare so the next highlight retries.
  The files answer IS the count: the number and the list land together.
  The row's value's :on-files, when set, is called once the answer is in.
  => ROW."
  [row fetch]
  (def value (row :value))
  (def id (and (dictionary? value) (value :checkpoint-id)))
  (when (and id (not (value :files-loaded)) (not (value :files-pending)))
    (put value :files-pending true)
    (fetch id (fn [files ok]
                (put value :files-pending nil)
                (when ok
                  (def count (length files))
                  (put value :files-loaded true)
                  (put value :files files)
                  (put value :file-change-count count)
                  # No files: no chrome (a bare `0 file changes' is chrome
                  # upstream never drew either).
                  (put row :suffix (if (pos? count) (checkpoint-files-suffix count files) "")))
                (when-let [landed (value :on-files)]
                  (put value :on-files nil)
                  (landed)))))
  row)

(defn checkpoint-option-rows
  "The moves a picked prompt row offers, in order: continue from the turn
  (absent on the head row: the session is already there), rewind to before
  its message, and the same rewind with the code changes when a capture
  recorded some (VALUE's :file-change-count; while its files read is out
  the move waits for the count, and an unknown count gets the static label)."
  [value]
  (def count (value :file-change-count))
  (def waiting (and (nil? count) (value :files-pending)))
  [;(if (value :head-p) []
      [(dialog/picker-row :label "Continue from this turn" :detail "new turns branch from its answer"
                          :value {:move :continue})])
   (dialog/picker-row :label "Rewind to before this message" :detail "files kept; the prompt returns to the composer"
                      :value {:move :rewind :restore-files false})
   # With no file changed the code rewind is the plain one: not offered.
   ;(if (and (value :checkpoint-id) (not= 0 count) (not waiting))
      # A label as short as its siblings', so the three share two columns.
      [(dialog/picker-row
         :label "Rewind + code changes"
         :detail (if (int? count)
                   (string count " file" (if (= 1 count) " goes" "s go") " back; the prompt returns")
                   "the files go back; the prompt returns")
         :value {:move :rewind :restore-files true})]
      [])])

(defn open-checkpoint-dialog
  "The /tree confirm stage over a picked prompt row (its VALUE): its moves as
  options, Enter calling MOVE with the chosen kind (:continue or :rewind)
  and its restore-files, Esc closing without moving.  PREVIEW, when given,
  draws the highlighted move: a function of the option's value and the
  panel's room answering the painted rows that stand in the header's third
  row, drawn again as the highlight moves and as the panel's width changes."
  [model value move &named preview]
  (def rows (checkpoint-option-rows value))
  (def summary (value :summary))
  (dialog/open-picker-dialog
    model "Checkpoint" rows
    (fn [model option] (move (option :move) (option :restore-files)) nil)
    :context (string " " (or (value :detail) ""))
    :subtitle (if (and (bytes? summary) (pos? (length summary))) summary
                "Continue from this turn, or rewind to before its message")
    :option-marker true
    :footer-hints :checkpoint
    ;(if preview
       # The picture is a pure read of the graph the tree opened on, so
       # every landing draws at once.
       [:summary-rows (preview ((first rows) :value) (dialog/docked-panel-room (model :term-width)))
        :highlight-delivery :live
        :on-highlight (fn [model row]
                        (when row
                          (def d (dialog/current model))
                          (put d :preview-option (row :value))
                          (put d :summary-rows (preview (row :value) (or (d :preview-room) (dialog/docked-panel-room (model :term-width)))))))]
       []))
  # The sentence is wrapped to the panel as it is now: a resize wraps it again.
  (when preview
    (def d (dialog/current model))
    (put d :preview-option ((first rows) :value))
    (put d :on-width (fn [d panel]
                       (def room (dialog/docked-panel-room panel))
                       (unless (= room (d :preview-room))
                         (put d :preview-room room)
                         (put d :summary-rows (preview (d :preview-option) room))))))
  # The turn's files read still out: its answer settles the code rewind,
  # added below the moves already offered (none of them moves).
  (when (value :files-pending)
    (def d (dialog/current model))
    (put value :on-files (fn []
                           (when (= d (dialog/current model))
                             (put d :rows (checkpoint-option-rows value))
                             (dialog/forget-visible-memo d)))))
  nil)

(defn prompt-words
  "A turn's prompt as the tree names it: a wake's runtime words as the
  transcript's notice says them (`woke: exec 2 finished')."
  [text]
  (if (and (bytes? text) (peg/match ~(* "[" (+ "eval " "held definition ")) text))
    (ig/wake-notice-text (string text))
    text))

(defn checkpoint-row-excerpt
  "TEXT's first line cut at CAP (48) characters, `…' marking the cut -- the row's excerpt of a prompt
  or of a tool command -- and \"\" for anything that is not a string."
  [text &opt cap]
  (default cap 48)
  (if (or (string? text) (buffer? text))
    (let [line (string/slice text 0 (or (string/find "\n" text) (length text)))]
      (def cut (util/clip-chars line cap))
      # A cut excerpt says so: one that stopped mid-sentence read as whole.
      (if (< (length cut) (length line)) (string cut "…") line))
    ""))

(defn- entry-steers
  "The texts typed into listing ENTRY's turn while it ran."
  [entry]
  (let [s (entry "steers")] (if (indexed? s) (filter bytes? s) [])))

(defn turn-ask-parts
  "Listing ENTRY's ask as its /tree row reads it, as [first-line tell]: its
  prompt's first line and, given TELL (a sibling turn's first line reads
  the same), what tells this one apart -- ` ⏎ ' and its prompt's next line,
  else ` + ' and its first steer -- or nil."
  [entry &opt tell]
  (def ask (checkpoint-row-excerpt (prompt-words (entry "prompt")) 400))
  (def rest (let [r (entry "prompt_rest")] (when (and (bytes? r) (pos? (length r))) r)))
  (def steer (first (entry-steers entry)))
  [ask (cond (not tell) nil
             rest (string " ⏎ " (checkpoint-row-excerpt rest 200))
             steer (string " + " (checkpoint-row-excerpt steer 200)))])

(defn turn-ask
  "Listing ENTRY's ask as one line: turn-ask-parts joined."
  [entry &opt tell]
  (string ;(filter identity (turn-ask-parts entry tell))))

(defn tree-lane-prefix
  "The tree glyphs in front of a row: a two-column cell per lane the row
  sits inside (LANES, outermost first, true while that lane's line has more
  forks below), `│ ' down an open lane and blank down a closed one, except
  the innermost cell on a FORK row -- where a later line leaves its parent
  -- which reads `├ ' with more forks below or `╰ ' as the last."
  [fork lanes]
  (def n (length lanes))
  (string/join
    (seq [[i open] :pairs lanes]
      (def more (< (inc i) n))
      (cond more (if open "│ " "  ")
            (and fork open) "├ "
            fork "╰ "
            open "│ "
            "  "))
    ""))

# --------------------------------------------------------------- the metro
# The picture the /tree rows paint: the session's turns in the order they
# ran, one row each, on a graph of one rail per line.  A reflection's recap
# is a note on the turn it follows, never a row of its own.  The rows keep
# their slots -- label, detail, value -- for the search, the tests and the
# moves; the paint (a row's :paint) is only the look.

(defn checkpoint-turn-entry?
  "Whether listing ENTRY is a turn's own row: its prompt."
  [entry]
  (= "user_message" (entry "kind")))

(defn metro-recap?
  "Whether listing prompt ENTRY is a reflection's recap: a note on a turn."
  [entry]
  (= "reflection" (entry "origin")))

(def- metro-clock-width "Columns of a row's clock: `12:59 PM'." 8)

(defn- metro-clock-room
  "The columns a /tree row ROOM wide gives its clock and the gap after it:
  none under 48 or CLOCK-FROM, where the ask needs them more -- the rows
  already stand in order -- so turn, call and day rows keep one column."
  [room &opt clock-from]
  (if (>= room (max 48 (or clock-from 0))) (+ 2 metro-clock-width) 0))

(defn metro-clock
  "The local time of epoch milliseconds MS as the transcript says it
  (`6:10 PM'); nil for nil."
  [ms]
  (when ms (format/format-clock-minute ms)))

(defn metro-span-ms
  "Listing ENTRY's span in milliseconds, its started_at to its ended_at; nil
  while it has no end."
  [entry]
  (def from (when-let [s (str (entry "started_at"))] (format/iso-8601-ms s)))
  (def to (when-let [s (str (entry "ended_at"))] (format/iso-8601-ms s)))
  (when (and from to) (max 0 (- to from))))

(defn metro-nodes
  "The graph's turns over the listing ENTRIES, in the order they ran: a
  table per prompt row that is no recap -- :id :entry :parent (the nearest
  listed turn above it that is no recap) :calls (CHILDREN's tool rows under
  it) :head-p :on-chain :start :span :ending :position.  A recap whose turn
  the listing does not carry stays a node.  => [nodes by-id]."
  [entries children]
  (def prompts @{})
  (def by-id @{})
  (def nodes @[])
  (each e entries
    (when (checkpoint-turn-entry? e) (put prompts (e "turn_id") e)))
  (defn up [entry]
    # The nearest listed ancestor that is no recap.
    (var parent (entry "parent_turn_id"))
    (var found nil)
    (while (and (nil? found) (string? parent) (prompts parent))
      (if (metro-recap? (prompts parent))
        (set parent ((prompts parent) "parent_turn_id"))
        (set found parent)))
    found)
  (each e entries
    (when (checkpoint-turn-entry? e)
      (def id (e "turn_id"))
      (def parent (up e))
      (unless (and parent (metro-recap? e))
        (def start (str (e "started_at")))
        (def node @{:id id :entry e :parent parent :calls (get children id)
                    :head-p (yes (e "is_head")) :on-chain (yes (e "on_head_chain"))
                    :inherited (yes (e "inherited"))
                    # The forks of this session taken at this turn.
                    :forks (let [f (e "forks")] (when (and (indexed? f) (not (empty? f))) f))
                    :start (and start (format/iso-8601-ms start))
                    :span (metro-span-ms e)
                    :ending (str (e "ending"))
                    :position (let [p (e "log_position")] (if (int? p) p 0))})
        (put by-id id node)
        (array/push nodes node))))
  # A recap at the head puts the head on its turn, the one it is read under.
  (each e entries
    (when (and (checkpoint-turn-entry? e) (metro-recap? e) (yes (e "is_head")))
      (when-let [node (by-id (up e))] (put node :head-p true))))
  (sort-by |($ :position) nodes)
  # In a fork, the last turn it copied from its parent is where it left.
  (when-let [at (last (filter |($ :inherited) nodes))] (put at :fork-point true))
  [nodes by-id])

(defn metro-layout
  "NODES on rails: {:lines (the head's line first) :holder (node id -> its
  line) :lanes (how many)}.  A node MAIN? (called with its id) puts on the
  head's line stands on lane 0; any other continues the line of the turn it
  left while that turn ends its line, else starts a line of its own.  A
  line's :top is the row it leaves its parent on (its first row when it has
  none): its lane is drawn from there, so the turn it forked from shows, in
  the first lane right of the head's whose line ended above that row.  A
  line that turns off no mark (it begins at the session's start) keeps a row
  clear under the line its lane held, or it would read as that line's next
  turn."
  [nodes main?]
  (def index @{})
  (def holder @{})
  (def main @{:lane 0 :main true :from nil :nodes @[] :start 0 :end -1})
  (def lines @[main])
  (eachp [i node] nodes
    (def id (node :id))
    (put index id i)
    (def line
      (if (main? id) main
        (let [parent (node :parent)
              up (and parent (holder parent))]
          (if (and up (not (up :main)) (= parent (last (up :nodes))))
            up
            (let [l @{:lane 0 :main false :from parent :nodes @[] :start 0 :end -1}]
              (array/push lines l)
              l)))))
    (array/push (line :nodes) id)
    (put holder id line))
  (each line lines
    (unless (empty? (line :nodes))
      (put line :start (index (first (line :nodes))))
      (put line :end (index (last (line :nodes))))
      (put line :top (let [p (and (line :from) (holder (line :from)) (index (line :from)))]
                       (if (and p (< p (line :start))) p (line :start))))))
  (def ends @[(main :end)])
  (each line (slice lines 1)
    (def free-from (if (< (line :top) (line :start)) (line :top) (dec (line :top))))
    (var lane 1)
    (while (and (< lane (length ends)) (>= (ends lane) free-from)) (++ lane))
    (put line :lane lane)
    (if (< lane (length ends)) (put ends lane (line :end)) (array/push ends (line :end))))
  @{:lines lines :holder holder :lanes (length ends)})

(defn metro-glyph
  "NODE's mark on its rail, [glyph tone]: the head's (its id HEAD), a failed
  turn's, a cancelled one's, else one on the head's line (MAIN) or off it."
  [node main head]
  (cond (= (node :id) head) ["◉" :tool]
        (= (node :ending) "failed") ["✕" :diff-removed]
        (= (node :ending) "cancelled") ["◦" :muted]
        main ["●" :dialog-accent]
        ["○" :success]))

(defn metro-cells
  "The graph cells of row I, NODE's, two columns a lane, as [text tone]: a
  rail down every line spanning the row, NODE's mark on its own, and on the
  row of the turn a line left (its :top) the fork turning from that turn's
  mark into the line's lane, which runs down to the line's first turn: a
  branch reads as leaving the turn it came from, not the row above it.
  SUB draws a row hung under row I instead: the rails running on below it.
  HEAD is the head's id."
  [layout i node &named sub head]
  (def holder (layout :holder))
  (def own (holder (node :id)))
  (def cells (array/new-filled (* 2 (layout :lanes)) [" " nil]))
  (defn rail [line] (if (line :main) :list-mark :scrollbar-rail))
  (def forks @[])
  (each line (layout :lines)
    (when (and (not (empty? (line :nodes))) (<= (line :top) i (line :end)))
      (def column (* 2 (line :lane)))
      (cond (and (not sub) (= line own)) (put cells column (metro-glyph node (line :main) head))
            sub (when (< i (line :end)) (put cells column ["│" (rail line)]))
            (and (= i (line :top)) (< i (line :start))) (array/push forks line)
            (> i (line :top)) (put cells column ["│" (rail line)]))))
  # Each line leaving this row's turn turns off its mark into its lane; a
  # second off the same turn joins the first's turn (┬), the nearest drawn first.
  (each line (sort-by |(math/abs (- ($ :lane) ((holder ($ :from)) :lane))) forks)
    (def from (* 2 ((holder (line :from)) :lane)))
    (def to (* 2 (line :lane)))
    (for x (inc (min from to)) (max from to)
      (def [t] (cells x))
      (put cells x (case t " " ["─" :scrollbar-rail] "╮" ["┬" :scrollbar-rail] "╭" ["┬" :scrollbar-rail] (cells x))))
    (put cells to [(if (> to from) "╮" "╭") (rail line)]))
  cells)

(defn metro-cell-segs "CELLS as segments." [cells]
  (map (fn [[text tone]] (seg :text text :tone (or tone :muted))) cells))

(defn selection-edge-seg
  "A picker row's left edge: the accent bar on the SELECTED row, a PLAIN blank on the rest."
  [selected plain]
  (if selected (seg :text "▌" :tone :dialog-accent) (seg :text " " :tone plain)))

(defn- lane-width [lane]
  (sum (seq [[i cell] :pairs lane] (+ (lay/segs-display-width cell) (if (zero? i) 0 2)))))

(defn- lane-segs [lane]
  (def out @[])
  (eachp [i cell] lane
    (unless (zero? i) (array/push out (seg :text "  " :tone :muted)))
    (array/concat out cell))
  out)

# WORDS-LABEL, a /tree row's ask, cut to WIDTH columns, a bare … at the
# cut (the row keeps its own gap before what stands right of it).  A label's last
# segment marked :keep (what tells two sibling asks apart) stays whole
# while the segments before it are cut, its tail cut instead for eight
# columns of them; on a row too narrow for both it goes, never the first
# line.
(defn- metro-clip-label [words-label width]
  (def mark "…")
  (def label-w (lay/segs-display-width words-label))
  (def keep (let [l (last words-label)] (when (and l (l :keep)) l)))
  (if (or (nil? keep) (<= label-w width))
    (lay/clip-segs words-label width :mark mark)
    # The kept part brings its own leading blank: the cut before it wears a
    # bare ….  The first line keeps eight columns, the tell's tail cut for
    # them while the tell keeps ten (` + then … '); narrower still the
    # tell goes and the first line has the row: never a bare … for it.
    (let [before (array/slice words-label 0 -2)
          first-w (lay/segs-display-width before)
          room (max (- width (theme/text-display-width (keep :text))) (min 8 first-w (- width 10)))]
      (if (>= room (min 8 first-w))
        (lay/clip-segs [;(lay/clip-segs before room :mark "…") keep] width :mark mark)
        (lay/clip-segs before width :mark mark)))))

# Columns of its ask a /tree row keeps before anything joins beside it:
# the clock, the words, the calls column, the HEAD chip.
(def- metro-label-floor 20)

# Whether WORDS-LABEL cut to WIDTH columns keeps its whole text or twenty
# columns of it, the cut's … aside.
(defn- metro-label-keeps? [words-label width]
  (or (>= width (lay/segs-display-width words-label))
      (let [t (string/trimr (string/join (map |($ :text) (metro-clip-label words-label width))))
            t (string/trimr (if (string/has-suffix? "…" t) (string/slice t 0 (- -1 (length "…"))) t))]
        (>= (theme/text-display-width t) metro-label-floor))))

(defn- metro-label-room
  "The least columns WORDS-LABEL keeps its whole text or twenty columns in."
  [words-label]
  (def label-w (lay/segs-display-width words-label))
  (var w (min label-w metro-label-floor))
  (while (not (metro-label-keeps? words-label w)) (++ w))
  w)

# The blank head of COLUMNS (a short time padded to its column) a row's
# ask may take, a column kept before what they say -- all of it after
# WORDS, whose lane keeps its own two columns before them.
(defn- metro-blank-head [columns &opt words]
  (def n (length (first (peg/match ~(<- (any " ")) (string/join (map |($ :text) columns))))))
  (if words n (max 0 (dec n))))

(defn metro-row
  "One painted /tree row ROOM wide: LEFT, then LABEL -- SUFFIX after it, the
  selected row's files chrome -- in the room the right lane leaves, then the
  right lane flush right: WORDS (cells of segments, two columns apart) ahead
  of the fixed COLUMNS.  Nothing beside the label costs it the whole of its
  text or its twenty columns (metro-label-keeps?), so a wider window never
  cuts an ask under what it showed one column narrower, nor under twenty:
  the WORDS take their :shorter texts first (one by one, for the label and
  the chip alike), then a :spare column goes, then the WORDS themselves
  (one marked :yields first, else the last), then the COLUMNS: the rest
  (the time) kept till the label is under twelve columns.  A CHIP (a cell) stands after
  the WORDS while the label keeps its twenty columns beside it; under 72
  columns, where the calls column has gone for the label, only while the
  label fits whole.  COLUMN-NEED, given, is the room every row of the tree
  keeps for its label beside the COLUMNS, whatever this row's label: the
  columns go on every row at one width, never leaving gaps down the tree.
  => [segs ground]."
  [left words-label suffix words columns room selected &named chip column-need]
  (def plain (if selected :system :muted))
  (def lead (lay/segs-display-width left))
  (def label-w (lay/segs-display-width words-label))
  (var words (if words (array ;words) nil))
  (var columns columns)
  (defn blanks [t] (length (first (peg/match ~(<- (any " ")) t))))
  # The columns' blank head is the label's while it is cut: the times stay
  # flush right, and no word goes beside blanks the ask could have had.
  (defn spare-head [] (metro-blank-head columns (and words (not (empty? words)))))
  # The words lane stands two columns from the ask, as from the columns
  # after it: counted here with the one every right lane keeps.
  # With no column after them the words keep one column before the edge,
  # as the time does, not the two that part them from a column.
  (defn tail-gap [] (if (empty? columns) 1 2))
  (defn right-width []
    (- (+ (if (and words (not (empty? words))) (+ (lane-width words) 1 (tail-gap)) 0) (lay/segs-display-width columns))
       (spare-head)))
  # A word whose first segment offers :shorter texts (a fork's note,
  # `forked → Fig fork', then `1 fork') takes the next before it goes.
  (defn shorten [ws]
    (when-let [i (find-index |(not (empty? (or (get-in $ [0 :shorter]) []))) (reverse ws))]
      (def at (- (length ws) 1 i))
      (def [s] (ws at))
      (put ws at [(merge s {:text (first (s :shorter)) :shorter (array/slice (s :shorter) 1)})])
      true))
  (defn keeps? [width] (metro-label-keeps? words-label width))
  # The words take their short forms while the label is cut, before the
  # chip or the label gives way: a long form shows only beside the whole
  # label, so a wider window never shows less of the ask.
  (defn label-room [ws] (- room lead 1 (+ (if (empty? ws) 0 (+ (lane-width ws) 1 (tail-gap))) (lay/segs-display-width columns)) (- (spare-head))))
  # Where every row gives up its time (COLUMN-NEED), it goes before the
  # words are weighed: no word goes for a time the row will not show.
  (when (and column-need
             (< (- room lead 1 (lay/segs-display-width (filter |(not ($ :spare)) columns))) column-need))
    (set columns []))
  (when words
    (while (and (< (label-room words) label-w) (shorten words))))
  (when chip
    (def with-chip (array ;(or words []) chip))
    (while (and (< (label-room with-chip) label-w) (shorten with-chip)))
    # A blank calls column (a turn with no call) is the label's before the
    # chip cuts it, as under 72 columns where the column is gone.
    (when (and (< (label-room with-chip) label-w) (get (first columns) :spare)
               (empty? (string/trim ((first columns) :text))))
      (set columns (array/slice columns 1)))
    # The calls column gives way before the chip, said or blank: a wider
    # window never trades HEAD for the calls a narrower one lacked.
    (when (and (>= room 72) (get (first columns) :spare) (not (keeps? (label-room with-chip))))
      (set columns (array/slice columns 1)))
    (when (if (>= room 72) (keeps? (label-room with-chip)) (>= (label-room with-chip) label-w))
      (set words with-chip)))
  # Short of room, a word takes its short form; then the :spare column
  # goes (narrow, a row has none), then the words, the one marked :yields
  # (the steer note) first: a wider window never loses a word for the
  # calls column it lacked one column narrower.
  (while (and words (not (empty? words)) (not (keeps? (- room lead 1 (right-width)))))
    (cond (shorten words) nil
          (get (first columns) :spare) (set columns (array/slice columns 1))
          (if-let [i (find-index |(get-in $ [0 :yields]) words)]
            (array/remove words i)
            (array/pop words))))
  (if column-need
    (when (< (- room lead 1 (lay/segs-display-width columns)) column-need)
      (set columns []))
    (do
      # A :spare column (the calls count) goes while the label is short of
      # its twenty columns; the rest, its time, only under twelve.
      (while (and (get (first columns) :spare) (not (keeps? (- room lead 1 (right-width)))))
        (set columns (array/slice columns 1)))
      (when (< (- room lead 1 (right-width)) (min label-w 12))
        (set columns []))))
  (def words? (and words (not (empty? words))))
  (def words-w (if words? (+ (lane-width words) (tail-gap)) 0))
  (def asked (+ label-w (if suffix (theme/text-display-width suffix) 0)))
  (var reclaim (max 0 (min (spare-head)
                           (- asked (max 0 (- room lead words-w (lay/segs-display-width columns)
                                              (cond words? 2 (empty? columns) 0 1)))))))
  (set columns (seq [c :in columns
                     :let [n (min reclaim (blanks (c :text)))]]
                 # Only the head: past the first thing a column says, nothing is taken.
                 (set reclaim (if (= n (length (c :text))) (- reclaim n) 0))
                 (merge c {:text (string/slice (c :text) n)})))
  (def right [;(if words? [;(lane-segs words) (seg :text (string/repeat " " (tail-gap)) :tone plain)] [])
              ;columns])
  (def has-right (not (empty? right)))
  (def gap (cond words? 2 has-right 1 0))
  (def open (max 0 (- room lead (lay/segs-display-width right) gap)))
  # The files chrome gives way before the ask: whole, then its count alone
  # ("  ·  1 file change"), then not at all -- the ask keeps most of the row.
  (def want (min label-w (max 12 (math/floor (* 0.6 open)))))
  (def suffix (when suffix
                (def short (when-let [i (string/find ":" suffix)] (string/slice suffix 0 i)))
                (find |(>= (- open (theme/text-display-width $)) want) (filter identity [suffix short]))))
  (def shown (metro-clip-label words-label (if suffix (- open (theme/text-display-width suffix)) open)))
  (def tail (and suffix (paint/clip-text-to-width suffix (max 0 (- open (lay/segs-display-width shown))))))
  (def body [;left ;shown ;(if (and tail (pos? (length tail))) [(seg :text tail :tone :muted)] [])])
  [[;body
    (seg :text (string/repeat " " (max gap (- room (lay/segs-display-width body) (lay/segs-display-width right))))
         :tone plain)
    ;right]
   (and selected :panel-lift)])

# NODE's ask as its /tree row paints it, in TONE (bold on the HEAD's row).
# What tells two sibling asks apart is kept whole: their shared first line
# is cut for it.
(defn- metro-ask-segs [node tone head]
  (def [first-line tell] (or (node :ask-parts) (turn-ask-parts (node :entry))))
  [(seg :text first-line :tone tone :bold (truthy? head))
   ;(if tell [(seg :text tell :tone tone :bold (truthy? head) :keep true)] [])])

# NODE's words beside its /tree row's ask, as cells, QUIET their tone: how
# it ended, its steers (the first to give way, :yields), where its own fork
# left the parent, and where forks of it left.
(defn- metro-node-words [node quiet]
  (def ending (node :ending))
  (def [_ tell] (or (node :ask-parts) (turn-ask-parts (node :entry))))
  (def word (cond (= ending "failed") (seg :text "failed" :tone :diff-removed)
                  (= ending "cancelled") (seg :text "stopped" :tone quiet)
                  # The turn in flight reads as the transcript reads it;
                  # one that started and never ended, and runs no more, says so.
                  (node :running) (seg :text "running" :tone quiet)
                  (and (node :start) (nil? ending)) (seg :text "unfinished" :tone quiet)))
  # Steered while it ran: said beside how it ended, the first to give way.
  # A row whose tell is its steer (` + also say kiwi') says so already.
  (def steers (length (entry-steers (node :entry))))
  (def steer-told (and tell (string/has-prefix? " + " tell)))
  (filter truthy? [(when word [word])
                   (when (and (pos? steers) (not steer-told)) [(merge (seg :text (string "+" (util/plural steers "steer")) :tone quiet) {:yields true})])
                   (when (node :fork-point) [(seg :text "fork point" :tone quiet)])
                   # Where a fork of this session left it: one by name, more by count.
                   # Short of room its title is cut, then the count alone says it.
                   # A fork with no name of its own goes by `Fork of' this
                   # session's: the count says as much.
                   (when-let [f (node :forks)]
                     (def count (util/plural (length f) "fork"))
                     (def title (util/first-line (string (get (first f) "title" ""))))
                     (def forms (if (and (one? (length f)) (not (string/has-prefix? "Fork of " title)))
                                  (distinct (seq [w :in [24 16 8]
                                                  :let [[t cut] (util/clip-words title w)]]
                                              (string "forked → " t (if cut "…" ""))))
                                  @[]))
                     [(seg :text (or (first forms) count) :shorter (if (empty? forms) [] [;(array/slice forms 1) count])
                           :tone quiet)])]))

# The columns NODE's words keep at their narrowest, the gap before them
# counted: each word in its short form, its steers too, and on the HEAD's
# row its chip.  The clock goes on every row before one of these does.
(defn- metro-words-floor [node head]
  (def ws [;(metro-node-words node :muted) ;(if head [[(seg :text " HEAD ")]] [])])
  (if (empty? ws) 0
    (+ 3 (sum (seq [[i [s]] :pairs ws]
                (+ (if (zero? i) 0 2) (theme/text-display-width (or (last (or (s :shorter) [])) (s :text)))))))))

# NODE's columns on its /tree row ROOM wide, flush right: its calls (QUIET)
# and how long it ran (PLAIN).  Narrow, the calls column goes (→ lists
# them) and the prompt keeps the room it took.  A turn with no call keeps
# the column, blank: the ending word and the time stand in one column down
# the tree.
(defn- metro-node-columns [node room quiet plain]
  (def calls (length (or (node :calls) [])))
  (def span (node :span))
  [;(if (>= room 72)
      [(merge (seg :text (string/format "%8s" (if (pos? calls) (util/plural calls "call") "")) :tone quiet)
              {:spare true})]
      [])
   ;(if span [(seg :text (string/format "  %7s " (format/format-turn-elapsed span)) :tone plain)] [])])

(defn metro-node-paint
  "The painter (a row's :paint) of NODE's /tree row ROW: the edge, its CLOCK
  time (blank under a row of the same minute, REPEAT, unless selected), its
  graph CELLS, the fold's ARROW, its ask and, flush right, how it ended,
  the HEAD tag on the head's row, its calls and how long it ran.  The
  selected row carries ROW's files chrome after the ask.  COLUMN-NEED, the
  room every row of the tree keeps for its ask (`metro-row'): every row
  gives up its time at one width, so the time column has no gaps."
  [row node cells &named clock repeated arrow head column-need clock-from]
  (default arrow "  ")
  (fn [selected room]
    (def plain (if selected :system :muted))
    (def quiet :sheet-undone)
    (def ending (node :ending))
    (def left [(selection-edge-seg selected plain)
               (seg :text " " :tone plain)
               ;(if (pos? (metro-clock-room room clock-from))
                  [(seg :text (string/format (string "%" metro-clock-width "s") (if (and clock (or selected (not repeated))) clock ""))
                        :tone (if selected :system quiet))
                   (seg :text "  " :tone plain)]
                  [])
               ;(metro-cell-segs cells)
               (seg :text " " :tone plain)
               (seg :text arrow :tone quiet)])
    (def tone (cond head :title
                    (= ending "cancelled") quiet
                    (node :on-chain) :foreground
                    :muted))
    (def ask (metro-ask-segs node tone head))
    (def suffix (let [t (row :suffix)] (and selected (pos? (length t)) t)))
    (def words (metro-node-words node quiet))
    (def columns (metro-node-columns node room quiet plain))
    # The HEAD chip stands in the right lane, beside the time, so every
    # ask starts in one column; a long ask is cut shorter for it.
    # A chip stands on its own ground, so its tone is the resolved style
    # (a keyword tone takes the row's).
    (def chip (when head [(seg :text " HEAD " :tone (theme/style-for-tone :sheet-chip-on) :bold true)]))
    (metro-row left ask suffix (unless (empty? words) words) columns room selected :chip chip
               :column-need column-need)))

(defn metro-call-paint
  "The painter of a call's /tree row, listing ENTRY, hung under its turn:
  the rails running on (CELLS), the tool's name and what it was asked to
  do, and flush right how long the call ran."
  [entry cells &opt clock-from]
  (fn [selected room]
    (def plain (if selected :system :muted))
    (def span (metro-span-ms entry))
    (def left [(selection-edge-seg selected plain)
               # Under the turn's clock and the gap after it.
               (seg :text (string/repeat " " (+ 1 (metro-clock-room room clock-from))) :tone plain)
               ;(metro-cell-segs cells)
               (seg :text " " :tone plain)
               (seg :text "    ┆ " :tone :scrollbar-rail)])
    (def name (let [n (str (entry "tool_name"))] (if (and n (pos? (length n))) n "tool")))
    (def call [(seg :text (string name "  ") :tone :tool)
                (seg :text (or (str (entry "tool_command")) "") :tone (if selected :foreground :muted))
                # A call the turn's stop cut off, as the transcript says it.
                ;(if (= "cancelled" (entry "ending")) [(seg :text " · stopped" :tone :warn)] [])])
    (def columns [(seg :text (string/format "%7s" (if span (format/format-turn-elapsed span) "")) :tone :sheet-undone)
                  (seg :text " " :tone plain)])
    (metro-row left call nil nil columns room selected)))

(defn metro-day-row
  "The /tree heading over a day's first turn, DAY (Today, Mon 14 Dec), in
  the asks' column, the rails of the row above (CELLS, blank at the top)
  running on through it.  A heading: the cursor passes it."
  [day cells &opt clock-from]
  (def r (dialog/picker-row :label day :heading true))
  (put r :paint (fn [selected room]
                  (def left [(seg :text (string/repeat " " (+ 2 (metro-clock-room room clock-from))) :tone :muted)
                             ;(metro-cell-segs cells)
                             (seg :text "   " :tone :muted)])
                  (metro-row left [(seg :text day :tone :muted :bold true)] nil nil [] room false)))
  r)

(defn metro-chain
  "ID and every turn above it by BY-ID's parents: the line a head on ID
  stands on, as a set."
  [by-id id]
  (def chain @{})
  (var node (by-id id))
  (while node
    (put chain (node :id) true)
    (set node (by-id (node :parent))))
  chain)

(defn tree-move-name
  "How a move names NODE's turn: `turn 4', `the wake'."
  [node]
  (def e (node :entry))
  (cond (e "turn_number") (string "turn " (e "turn_number"))
        (= "wake" (e "origin")) "the wake"
        "this turn"))


(defn- turns-join
  "`; 3 turns join the head line'."
  [n]
  (string "; " (util/plural n "turn") " join" (if (= 1 n) "s" "") " the head line"))

(defn- tree-move-turns
  "[leaving joining]: the turns of STATE's graph a move of the head to the
  turn ID (nil, before the first) takes off the head's line and puts on it."
  [state id]
  (def chain (metro-chain (state :by-id) id))
  [(filter |(and ($ :on-chain) (not (chain ($ :id)))) (state :nodes))
   (filter |(not (or ($ :on-chain) (not (chain ($ :id))))) (state :nodes))])

(defn tree-move-sentence
  "OPTION's move on NODE, the turn of picked row VALUE, in a sentence: where
  the head goes, the turns it takes off the head's line (LEAVING) and puts
  on it (JOINING), and the files.  A rewind along the head's own line is
  /redo's to take back; one that puts turns on it goes to another branch,
  where /redo has nowhere to return to (checkpoint/redo-origin): the turns
  left are reached in /tree."
  [node option value leaving joining]
  (def name (tree-move-name node))
  (def count (length leaving))
  (if (= :continue (option :move))
    (string "Continue from " name ": the head moves here"
            (if (empty? leaving) ""
              (let [calls (sum (map |(length (or ($ :calls) [])) leaving))
                    ms (sum (map |(or ($ :span) 0) leaving))
                    # A part that is zero is left out: `(0 calls, 0.9s)' says nothing.
                    what (filter truthy? [(when (pos? calls) (util/plural calls "call"))
                                           (when (pos? ms) (format/format-turn-elapsed ms))])]
                (string "; " (util/plural count "turn")
                        (if (empty? what) "" (string " (" (string/join what ", ") ")"))
                        " stay" (if (= 1 count) "s" "") " as a branch")))
            # The turn continued from is named already: said when others come with it.
            (if (> (length joining) 1) (turns-join (length joining)) "")
            ".")
    # What tells the two rewinds apart comes first: a narrow panel keeps it.
    (string "Rewind to before " name ", "
            (let [files (value :file-change-count)]
              (cond (not (option :restore-files)) "files kept"
                    (int? files) (string (util/plural files "file") " restored")
                    "its files restored"))
            ": its ask returns to the composer"
            (cond (zero? count) ""
                  (empty? joining)
                  (string "; " (util/plural count "turn") " leave" (if (= 1 count) "s" "")
                          " the head line (/redo brings " (if (= 1 count) "it" "them") " back)")
                  (string "; " (util/plural count "turn") " stay" (if (= 1 count) "s" "") " as a branch in /tree"))
            (if (empty? joining) "" (turns-join (length joining)))
            ".")))

(defn- tree-move-lines
  "OPTION's sentence on the turn whose row VALUE was picked in STATE's
  graph, wrapped ROOM wide; nil for a turn the graph does not hold."
  [state value option room]
  (def by-id (state :by-id))
  (when-let [node (by-id (value :turn-id))]
    (def [leaving joining] (tree-move-turns state (if (= :continue (option :move)) (node :id) (node :parent))))
    (theme/wrapped-lines (tree-move-sentence node option value leaving joining) (max 20 (dec room)))))

(defn tree-move-rows
  "The confirm stage's words for OPTION, a move on the turn whose row VALUE
  was picked in STATE's graph: the move in a sentence, ROOM wide, on as many
  rows as the longest of VALUE's moves needs -- two, or three -- so every
  option draws as many rows.  A sentence longer still ends its last row in
  a mark, never a cut nothing marks.  nil for a turn the graph does not
  hold."
  [state value option room]
  (when-let [sentence (tree-move-lines state value option room)]
    (def most (max 2 ;(seq [r :in (checkpoint-option-rows value)]
                        (length (or (tree-move-lines state value (r :value) room) [])))))
    (def n (min 3 most))
    # Past the last row the rest runs on in it, cut with the mark.
    (def lines (if (> (length sentence) n)
                 [;(array/slice sentence 0 (dec n)) (string/join (array/slice sentence (dec n)) " ")]
                 sentence))
    (seq [k :range [0 n]]
      (if-let [line (get lines k)]
        # Flush with the title and the rows, as the call's checkpoint note is.
        (lay/clip-segs [(seg :text line :tone :tool)] room :mark dialog/dialog-row-overflow-mark)
        @[]))))

(defn tree-fold-context
  "The /tree context: how many turns, how many of them lead up to the HEAD
  where that is fewer, how many branches off the main line (none said when
  there are none), in a fork the turn it left its parent
  at, how many forks were taken off its turns, from the first one's clock time to the
  last one's end, each end's day named as the transcript stamps it (`Mon 14
  Dec, 3:53 AM') unless the span is today's alone (NOW-MS, the clock, unless
  given)."
  [state &opt now-ms]
  (def nodes (state :nodes))
  (def branches (dec (count |(not (empty? ($ :nodes))) (get-in state [:layout :lines]))))
  (def starts (seq [n :in nodes :when (n :start)] (n :start)))
  (def ends (seq [n :in nodes :when (n :start)] (+ (n :start) (or (n :span) 0))))
  (defn day [ms] (format/local-date (math/floor (/ ms 1000))))
  (def span
    (unless (empty? starts)
      (def [from to] [(min ;starts) (max ;ends)])
      (def [[from-day] [to-day]] [(day from) (day to)])
      # One clock time when both ends read the same: `9:38 PM → 9:38 PM' repeats it.
      (def to-clock (if (= (metro-clock from) (metro-clock to)) "" (string " → " (metro-clock to))))
      # Each end's day against the other's, so a span over two days names both,
      # today's end included.
      (if (deep= from-day to-day)
        (string (format/format-clock-stamp from now-ms) to-clock)
        (string (format/format-clock-stamp from to) " → " (format/format-clock-stamp to from)))))
  # A fork names the turn it left its parent at: the turns up to it are copied.
  (def fork-point (find |($ :fork-point) nodes))
  # The forks taken off this session's turns, which the rows mark.
  (def forks (sum (seq [n :in nodes] (length (or (n :forks) [])))))
  # The turns the conversation holds, the head's own line: what the
  # sessions list, /export and /context count, said where it is fewer.
  (def held (count |($ :on-chain) nodes))
  (string " " (util/plural (length nodes) "turn")
          (if (< 0 held (length nodes)) (string " · " held " up to HEAD") "")
          (if (pos? branches) (string " · " (util/plural branches "branch")) "")
          (if fork-point (string " · forked after " (tree-move-name fork-point)) "")
          (if (pos? forks) (string " · " (util/plural forks "fork")) "")
          (if span (string " · " span) "")))

# ---------------------------------------------------------------- the fold
# A session of 20 turns and 270 tool calls is 290 rows: the turns drown in
# their own tool traffic.  The dialog folds it the way /sessions folds
# forks -- a turn is one row, its tool rows the branch under it, drawn only
# while the turn is open -- and every turn starts closed.  The fold rides
# the dialog (:tree-fold), so Esc drops it and a reopened picker starts
# folded.

(defn checkpoint-picker-row
  "One /tree picker row from a checkpoint listing ENTRY: its label and
  detail are what the search reads, its value what the moves carry.  CHILD
  hangs a tool row one indent deeper under its turn; CHILDREN the calls a
  turn holds, OPEN whether they are drawn."
  [entry &named child children open tell]
  (def kind (entry "kind"))
  (def user (= kind "user_message"))
  (def head-p (yes (entry "is_head")))
  (def on-chain (yes (entry "on_head_chain")))
  (def lanes (let [l (entry "lanes")] (if (indexed? l) (map yes l) [])))
  (def indent (tree-lane-prefix (yes (entry "fork")) lanes))
  # The row's clip cuts at the room it has: a fixed cap left 80 columns blank.
  (def ask (turn-ask entry tell))
  (def steers (entry-steers entry))
  (def command (checkpoint-row-excerpt (entry "tool_command") 400))
  (def caret (if (and (not child) children) (if open "▾ " "▸ ") ""))
  (def origin (str (entry "origin")))
  (def text (if user
               (string indent caret (cond head-p "●" on-chain "○" "◇") " " ask)
               (string indent (if child "    " "  ") "· "
                       (cond (pos? (length command)) command
                             (str (entry "tool_name")) (str (entry "tool_name"))
                             "tool"))))
  # The descriptor the picked row hands the confirm stage (`turn 3 ·
  # branch') stays clean: the calls count is the row's own display.  A turn
  # no one asked -- a reflection's recap, an exit's wake -- carries no
  # number: it says what it is instead.
  (def descriptor (if user
                    (string (case origin "reflection" "recap" "wake" "woke"
                              (string "turn " (let [n (entry "turn_number")] (if (or (nil? n) (= :null n)) "?" n))))
                            (if on-chain "" " · branch")
                            (if head-p " · head" ""))
                    (if on-chain "" "branch")))
  (def detail (string descriptor
                      (if (and user (not (empty? steers))) (string " · " (util/plural (length steers) "steer")) "")
                      (if (and user children (not open)) (string " · " (util/plural children "call")) "")))
  # A count the listing does not carry is unknown, not none: the confirm
  # stage's static label stands until the files read lands it.
  (def files (let [n (entry "file_change_count")] (when (int? n) n)))
  (dialog/picker-row
    :label text :detail detail
    # The search reads the prompt's other lines and its steers too.
    :search (when user (string/join [;(if (bytes? (entry "prompt_rest")) [(entry "prompt_rest")] []) ;steers] " "))
    # The bare count renders at once; the path tail lands via the highlight fetch.
    :suffix (if (and files (pos? files)) (checkpoint-files-suffix files) "")
    :value @{:kind kind :turn-id (str (entry "turn_id")) :head-p head-p :on-chain on-chain
             :detail descriptor
             :checkpoint-id (let [c (str (entry "checkpoint_id"))] (when (and c (pos? (length c))) c))
             # The prompt excerpt doubles as the confirm stage's third row.
             :summary (if user ask "")
             :file-change-count files}))

(defn tree-fold-index
  "The /tree dialog's fold over the listing ENTRIES: the turns it names and,
  under each, the tool rows that followed it -- filed by their own turn_id,
  against the turns seen so far, so a row never hangs under a turn the
  listing did not list -- and the graph the rows paint.  Every turn starts
  closed."
  [entries]
  (def turns @{})
  (def children @{})
  (each e entries
    (def turn-id (e "turn_id"))
    (when (string? turn-id)
      (if (checkpoint-turn-entry? e)
        (put turns turn-id true)
        (when (turns turn-id)
          (def kids (or (children turn-id) (do (put children turn-id @[]) (children turn-id))))
          # A backgrounded call's exit comes as a later row of the same
          # call: one call, as the transcript counts it, ended by the exit.
          (def cid (e "tool_call_id"))
          (if-let [at (and (string? cid) (find-index |(= cid ($ "tool_call_id")) kids))]
            (put kids at (merge e (let [first-row (kids at)]
                                    (if (first-row "started_at") {"started_at" (first-row "started_at")} {}))))
            (array/push kids e))))))
  (def [nodes by-id] (metro-nodes entries children))
  @{:entries entries :turns turns :children children :open @{}
    :nodes nodes :by-id by-id
    :layout (metro-layout nodes (fn [id] ((by-id id) :on-chain)))})

(defn tree-fold-rows
  "STATE's fold laid out on its graph: a turn's own row in the order the
  turns ran, and while the turn is open its tool rows under it, the rails
  running on beside them.  A tool row whose turn the listing never named
  stays a row of its own, ahead of the graph, so nothing the listing
  carried is lost.  When a turn ran on another day than NOW-MS's (the clock
  unless given), a muted heading names each day above its first turn, as
  the sessions list's do: the rows' clocks say only the time.  While STATE
  is :searching, the rows a search keeps stand apart from the tree around
  them: each turn's mark alone, no rail of a line the search may hide."
  [state &opt now-ms]
  (def now-ms (or now-ms (* 1000 (os/time))))
  (def turns (state :turns))
  (def open (state :open))
  (def layout (state :layout))
  (def nodes (state :nodes))
  (def head (get (find |($ :head-p) nodes) :id))
  (def searching (state :searching))
  (defn cells-of [i node]
    (if searching
      @[(metro-glyph node (get-in layout [:holder (node :id) :main]) head) [" " nil]]
      (metro-cells layout i node :head head)))
  (defn under-cells [i node]
    (if searching @[[" " nil] [" " nil]] (metro-cells layout i node :sub true)))
  (def rows @[])
  (each e (state :entries)
    (def turn-id (e "turn_id"))
    (unless (or (checkpoint-turn-entry? e) (and (string? turn-id) (turns turn-id)))
      (array/push rows (checkpoint-picker-row e :child true))))
  (var last-clock nil)
  (defn day-of [node] (when-let [ms (node :start)] (format/day-heading ms now-ms)))
  (def dated (some |(when-let [d (day-of $)] (not= "Today" d)) nodes))
  (var last-day nil)
  # Sibling turns whose first lines read the same each say what tells
  # them apart.
  (def alike @{})
  (each node nodes
    (def k [(node :parent) (turn-ask (node :entry))])
    (put alike k (inc (or (alike k) 0))))
  (def told (truthy? (find |(> $ 1) (values alike))))
  (each node nodes
    (put node :ask-parts (turn-ask-parts (node :entry) (> (alike [(node :parent) (turn-ask (node :entry))]) 1))))
  # The time joins every row at one width: where each ask keeps its whole
  # text or twenty columns beside it, so a wider window never shows less
  # of an ask than one a column narrower.  A tell shows from eight columns
  # of the first line and ten of its own: eighteen at least.
  (def column-need (max (if told 18 0) ;(seq [node :in nodes] (metro-label-room (metro-ask-segs node :muted false)))))
  # The clock joins every row at one width: where each turn row keeps
  # beside the clock its time (one blank before it), its words at their
  # narrowest and its ask whole, or, a long ask, as many columns as twenty
  # and the clock's (the edge, the graph, the fold's arrow and the gaps
  # around them before): how a turn ended, its steers and where a fork left
  # it outlast the clock, which the rows above tell, and the clock joining
  # cuts no ask one column narrower showed whole, a long one by less than
  # the clock's own width.
  # From 72 columns the calls column stands beside them too, but on the
  # HEAD's row, where it gives way to the chip.
  (defn clock-need [room]
    (max 0 ;(seq [[i node] :pairs nodes
                  :let [ask (metro-ask-segs node :muted false)
                        columns (metro-node-columns node (if (= (node :id) head) 0 room) :muted :muted)]]
              (+ 5 (length (cells-of i node)) (+ 2 metro-clock-width) 1
                 (- (lay/segs-display-width columns)
                    (metro-blank-head columns (pos? (metro-words-floor node (= (node :id) head)))))
                 (metro-words-floor node (= (node :id) head))
                 (max (metro-label-room ask)
                      (min (lay/segs-display-width ask) (+ metro-label-floor 2 metro-clock-width)))))))
  (def clock-from (let [w (clock-need 0)] (if (>= w 72) (clock-need 72) w)))
  (eachp [i node] nodes
    (def id (node :id))
    (def kids (node :calls))
    (def opened (truthy? (open id)))
    (def tell (> (alike [(node :parent) (turn-ask (node :entry))]) 1))
    (def r (checkpoint-picker-row (node :entry) :children (and kids (length kids)) :open opened :tell tell))
    (def clock (metro-clock (node :start)))
    (def day (and dated (day-of node)))
    (when (and day (not= day last-day))
      (set last-day day)
      (set last-clock nil)
      (array/push rows (metro-day-row day (if (pos? i) (under-cells (dec i) (nodes (dec i)))
                                            (array/new-filled (if searching 2 (* 2 (layout :lanes))) [" " nil]))
                                      clock-from)))
    # A recap at the head puts the head on its turn: the turn's row offers
    # what the head's does.
    (when (node :head-p) (put (r :value) :head-p true))
    (put r :paint (metro-node-paint r node (cells-of i node)
                                    :clock clock :repeated (= clock last-clock)
                                    :head (= id head) :column-need column-need :clock-from clock-from
                                    :arrow (cond (not kids) "  " opened "▾ " "▸ ")))
    (set last-clock clock)
    (array/push rows r)
    (when opened
      (def under (under-cells i node))
      (each kid kids
        (def kr (checkpoint-picker-row kid :child true))
        (put kr :paint (metro-call-paint kid under clock-from))
        (array/push rows kr))))
  rows)

(defn tree-fold-turn-value
  "The row value TURN-ID's own row carries in ROWS -- the seat a gesture
  leaves the cursor on."
  [rows turn-id]
  (when-let [r (find |(and (= turn-id (get-in $ [:value :turn-id])) (= "user_message" (get-in $ [:value :kind]))) rows)]
    (r :value)))

(defn fold-arrow
  "One Left/Right over a picker fold whose OPEN table holds the ids drawn
  open: Right opens ID when it has children (CHILDREN-P) and is closed;
  Left closes ID when it is open, else PARENT (nil at a root) with the
  cursor parked there.  RELAY lays the dialog's rows out again, the cursor
  back on the id it is handed.  => true when the fold moved; a gesture with
  nothing to fold declines, leaving the key what it was."
  [direction id open children-p parent relay]
  (when-let [target (case direction
                      :right (and children-p (not (open id)) id)
                      :left (if (open id) id parent))]
    (if (= direction :right) (put open target true) (put open target nil))
    (relay target)
    true))

(defn tree-fold-gesture
  "One Left/Right on the open /tree picker DIALOG -- the fold the highlight
  drives.  Right opens the highlighted turn's tool rows under it; Left
  closes the highlighted turn, or -- on a tool row -- the turn it hangs
  under, parking the cursor on that turn.  A gesture with nothing to fold
  declines, and so does a box holding a query: the rows on screen are the
  search's, not the fold's.  => true when the fold moved."
  [model dialog direction]
  (def state (dialog :tree-fold))
  (when (and state (empty? (dialog/picker-query dialog)))
    (def value (dialog/picker-highlighted-value dialog))
    (def turn-id (and value (value :turn-id)))
    (when (and (string? turn-id) ((state :turns) turn-id))
      (fold-arrow direction turn-id (state :open)
                  (truthy? (get-in state [:by-id turn-id :calls]))
                  (unless (= "user_message" (value :kind)) turn-id)
                  (fn [seat-turn]
                    # The rows laid out again with the fold as it now
                    # stands, the cursor back on SEAT-TURN's row.
                    (put dialog :rows (tree-fold-rows state))
                    (dialog/forget-visible-memo dialog)
                    (dialog/picker-reseat-selection dialog (tree-fold-turn-value (dialog :rows) seat-turn)))))))

# ------------------------------------------------------------------- /tree

(defn- navigate-to [model value boundary restore-files]
  (navigate model {"type" "navigate_checkpoint" "target_turn_id" (value :turn-id)
                   "boundary" boundary "restore_files" restore-files}))

(defn- watch-moves
  "The moves of VALUE's row, just opened over TREE, are those of the head as
  it stood: read again with TREE while they are open, they give way to it
  where another shell has moved the head since."
  [model tree value]
  (when tree
    (def step (dialog/current model))
    (defn standing []
      (map |(truthy? (get (tree-fold-turn-value (tree :rows) (value :turn-id)) $)) [:head-p :on-chain]))
    (def was (standing))
    (put step :refresh
         (fn [model]
           ((tree :refresh) model step
            (fn [model]
              (unless (deep= was (standing))
                (dialog/back-to model tree)
                (composer/show-status model "The session moved to another turn meanwhile: pick again"
                                      :error-p true :wrap true :about tree)))))))
  nil)

(defn tree-select
  "Enter on the /tree row whose value is VALUE: a prompt row opens the
  confirm stage of its moves, drawn on STATE's graph; a tool row navigates
  at once -- the head on the turn, the workspace at that call."
  [model state value &opt tree]
  (cond
    (nil? (value :turn-id)) "checkpoint carries no turn"
    # No move is made while a turn runs: said before its moves are offered,
    # the tree left open where it was.
    (m/turn-under-way? model)
    (do (when tree (dialog/set-dialog model tree))
      (turn-running-text "/tree"))
    (= "user_message" (value :kind))
    (do
      # The row's files read starts now if its staged highlight has not
      # landed yet: the moves are offered by what the turn changed.
      (when tree (dialog/picker-notify-highlight model tree :instant true))
      # Esc in the moves comes back to TREE, the row still highlighted.
      (dialog/come-back-to model tree)
      (open-checkpoint-dialog
      model value
      (fn [move restore-files]
        (case move
          :continue (navigate-to model value "turn" false)
          :rewind (navigate-to model value "user_message" restore-files)))
      :preview (fn [option room] (tree-move-rows state value option room)))
      (watch-moves model tree value))
    # A call of the turn the session stands on: nowhere to move, and the
    # tree stays open on it (its footer offers no Enter there).
    (get-in state [:by-id (value :turn-id) :head-p])
    (do (when tree (dialog/set-dialog model tree))
      "The session is already on this turn")
    # A call row moves the head and, chosen so, the files: a confirm first,
    # as a turn row's, for files may go.
    (do
      (dialog/come-back-to model tree)
      (dialog/open-picker-dialog
        model "Checkpoint"
        [(dialog/picker-row :label "Go to this call + code changes" :detail "files as they were after it"
                            :value true)
         (dialog/picker-row :label "Go to this call" :detail "files left as they are" :value false)]
        (fn [model restore] (navigate-to model value "turn" restore) nil)
        # The head moves to the call's turn.  Back along the head's own
        # line /redo returns; forward on it no turn is left behind; from
        # another branch /redo has nowhere to go, and the line left is
        # reached in /tree.
        :subtitle (let [[leaving joining] (tree-move-turns state (value :turn-id))]
                    (cond
                      (value :on-chain) "Move the session to this call's turn; /redo comes back"
                      (empty? leaving) (string "Move the session forward to this call's turn" (turns-join (length joining)))
                      "Move the session to this call's turn; where you are now stays as a branch in /tree"))
        :option-marker true
        :footer-hints :checkpoint)
      (watch-moves model tree value))))

(defn fill-tree-dialog
  "Lay the listing ENTRIES into the open /tree DIALOG: the fold, the rows,
  the graph's measure as its context, the selection on the head (on KEEP's
  row, a row value of an earlier listing, when it is still there: its call,
  else its turn), and the highlighted row's files staged."
  [model d entries &opt keep]
  # A fork /fork just made holds nothing till its first prompt keeps it,
  # though a /btw or a /context has made the gateway store it already and
  # list the parent's turns: the tree says unsent, as the divider, the
  # picker and /undo do.
  (def unsent (m/unsent-fork? model))
  (def entries (if unsent @[] entries))
  (def state (tree-fold-index entries))
  # The turn in flight: the one the frame names, else (its id not known
  # yet) the head's, the turn a prompt always runs on.
  (when-let [running (model :turn-in-flight)]
    (each node (state :nodes)
      (when (and (node :start) (nil? (node :ending))
                 (if (string? running) (= running (node :id)) (node :head-p)))
        (put node :running true))))
  (put state :searching (not (empty? (dialog/picker-query d))))
  (def rows (tree-fold-rows state))
  (put d :tree-fold state)
  (put d :rows rows)
  (put d :on-select (fn [model value] (tree-select model state value d)))
  # The graph's measure: ` 18 turns · 2 lines · 13:22 → 14:31'; an empty
  # tree has none to give.
  (def measure (if (empty? entries) "" (tree-fold-context state)))
  (put d :context measure)
  # A search lists its rows apart from the graph, and the header counts
  # them: ` 1 matching ·  6 turns · 2 branches'.
  (put d :on-search (fn [d text]
                      (def searching (not (empty? (dialog/query-words text))))
                      (unless (= searching (truthy? (state :searching)))
                        (put state :searching searching)
                        (put d :rows (tree-fold-rows state))
                        (dialog/forget-visible-memo d))
                      (put d :context
                           (if searching
                             (string " " (count |(not ($ :heading)) (dialog/picker-visible-rows d)) " matching ·" measure)
                             measure))))
  (put d :empty-label (if unsent
                        "This fork keeps its turns once you send a prompt; /tree lists them then"
                        "Nothing in the tree yet: the session has no prompt"))
  (dialog/forget-visible-memo d)
  (put d :view-offset 0)
  (def kept (when keep
              (or (when-let [c (keep :checkpoint-id)] (find-index |(= c (get-in $ [:value :checkpoint-id])) rows))
                  (when-let [v (tree-fold-turn-value rows (keep :turn-id))] (find-index |(= v ($ :value)) rows)))))
  (put d :selection (or kept (find-index |(get-in $ [:value :head-p]) rows) 0))
  (put d :selection (dialog/past-headings (dialog/picker-visible-rows d) (d :selection) 1))
  (dialog/picker-notify-highlight model d)
  d)

(defn open-tree-dialog
  "/tree: the session's checkpoints as the metro, folded by turn: Enter on a
  turn opens its moves, on a call navigates there; Right and Left fold."
  [model]
  (def sid (m/session-id model))
  (def d (dialog/open-picker-dialog
           model "Session tree" @[] (fn [model value] nil)
           # A fork not yet sent lists nothing: no search to offer.
           :searchable (not (m/unsent-fork? model))
           :search-placeholder "Type to search checkpoints…"
           :empty-label "Reading the tree…"
           # A call of the turn the session stands on has nowhere to go:
           # Enter there only says so, and its hint goes.
           :footer-hints (fn [d]
                           (def row (dialog/picker-highlighted-row d))
                           (def value (and row (row :value)))
                           (def turn (and (dictionary? value) (get-in d [:tree-fold :by-id (value :turn-id)])))
                           (def on-turn (and (dictionary? value) (= "user_message" (value :kind))))
                           # A call of the head's turn is where the session is (its
                           # turn row still offers the moves: a rewind of it).
                           (def stays (and turn (not on-turn) (turn :head-p)))
                           # A turn with no calls has nothing to fold; nor has a search's list.
                           (def no-fold (or (not (empty? (dialog/picker-query d))) (= :again value)
                                            (and on-turn (empty? (or (and turn (turn :calls)) [])))))
                           (filter |(not (or (and stays (= "enter" ($ 0))) (and no-fold (= "←→" ($ 0)))))
                                   (get dialog/footer-hint-sets :session-tree)))
           :kind :session-tree
           :on-arrow tree-fold-gesture
           # A search finds the words typed as they stand in a row -- its
           # ask, the prompt's other lines and steers, a call's command --
           # as the sessions picker does: scattered letters are no match.
           :search-match (fn [r q]
                           (def q (string/ascii-lower (string/trim q)))
                           (and (not (r :heading))
                                (truthy? (find |(and (bytes? $) (string/find q (string/ascii-lower $)))
                                               [(r :label) (r :search)]))))
           # The highlight fetch is a whole staged-diff read on the gateway,
           # so it is staged, never paid between the keystroke and the rows:
           # the selected row's files chrome lands on the frame clock.
           :highlight-delivery :staged
           :on-highlight
           (fn [model row]
             (checkpoint-row-ensure-files
               row
               (fn [checkpoint-id then]
                 (http-get model (string "/api/gateway/sessions/" sid "/checkpoints/" checkpoint-id "/files")
                           (fn [model [status body]]
                             (if (and (= 200 status) (indexed? (get body "files")))
                               (then (filter string? (body "files")) true)
                               (then nil false)))))))))
  # OVER, the step open over the tree, if any: THEN once it is read under it.
  (defn load [model &opt keep over then]
    (http-get model (string "/api/gateway/sessions/" sid "/checkpoints")
              (fn [model [status body]]
                (when (= (or over d) (dialog/current model))
                  (if (= 200 status)
                    (do (fill-tree-dialog model d (let [c (get body "checkpoints")] (if (indexed? c) c [])) keep)
                      (when then (then model)))
                    # Turns read before stay as they were.
                    (unless (d :tree-fold)
                      (dialog/read-failed d "Could not read the tree"
                                          (or (get-in body ["error" "message"])
                                              (if (= 0 status) gw/away (string "the gateway answered " status)))
                                          (d :refresh))))))))
  # A turn that ends while it is open, or a head moved in another shell,
  # reads the tree again, the highlight kept on its row: the turn shows its
  # calls and its time, not `running', and HEAD stands where it is.
  (put d :refresh (fn [model & more]
                    (def on (dialog/picker-highlighted-value d))
                    (load model (when (dictionary? on) on) ;more)))
  (load model)
  nil)
