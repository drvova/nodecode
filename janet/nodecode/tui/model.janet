# model.janet -- the live TUI model: its slots, the frame geometry, the
# transcript band's scroll window, and the extension points the slash
# commands and dialogs plug into.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/model.lisp.  Upstream's chat-model is a CLOS class; here
# it is a table whose keys are the slot names (kebab-case keywords).  The
# geometry functions are the same arithmetic: the 2-column inset, the
# scroll gutter, the boxed composer from 12 rows, the 30% composer cap.
#
# Extension points (the second agent's interfaces, documented in
# PORTING.md):
#
#   * the overlay stack -- `push-overlay!`, `pop-overlay!`, `top-overlay`.
#     An overlay is a table: :name, and any of
#       :key    (fn [model msg] -> [model cmd] or nil)  owns keys and pastes
#               while it is on top; nil passes the key on to the shell.
#       :mouse  (fn [model msg] -> [model cmd] or nil)
#       :panel  (fn [model width bg] -> painted rows) docked in the
#               composer's place, under the transcript band (a dialog).
#       :frame  (fn [model rows width height] -> rows) painted over the
#               whole composed frame (a sheet).
#       :cursor (fn [model] -> [x y] or nil) where the caret parks.
#       :tick   (fn [model] -> truthy when it owes a frame).
#   * `slash-commands` -- name -> (fn [model args] -> [model cmd] or nil):
#     a typed `/name args` is looked up here first, then falls back to
#     `slash-fallback`, by default the line shell's handlers.
#   * `ingest/event-folds` -- stored event type -> reducer.

(import ../util)
(import ./editor)
(import ./keys)
(import ./theme)
(import ../ui/text)
(import ./transcript/ingest :as ig)

# ------------------------------------------------------------------ geometry

(defn transcript-text-width
  "Columns transcript rows wrap at: the frame minus the 2-column left inset
  and the 2 the scroll gutter keeps at the right edge."
  [width]
  (max 1 (- width 4)))

(defn composer-box-width "Columns the composer box spans: the transcript's own." [width]
  (transcript-text-width width))

(defn composer-text-inset
  "Columns between the composer box's left edge and its text: the prose gutter."
  []
  ((theme/body-gutter :prose) 2))

(defn shell-footer?
  "Whether the shell carries the footer and the boxed composer (14+ rows):
  below, their three rows more would leave a turn's answer none."
  [height]
  (>= height 14))

(defn composer-left-margin "Canvas columns left of the composer." [height]
  (if (shell-footer? height) 2 0))

(defn composer-text-indent
  "Columns from the composer's left edge to its text.  A short window's one
  row has no box, yet its `>' and text stand where the box's do: in line
  with the header, the transcript and the footer."
  [height]
  (if (shell-footer? height) (composer-text-inset) (+ 2 (composer-text-inset))))

(defn composer-text-width
  "Columns the composer's text wraps at: the box less its inset and two
  reserved trailing columns."
  [width]
  (max 1 (- (composer-box-width width) (composer-text-inset) 2)))

(defn shell-overhead
  "Rows the chrome owns around the transcript: blank, header, padding, the
  gap, then the boxed composer's COMPOSER-ROWS between two pad rows, the
  status gap, the footer and the final blank; on short windows the
  blank, header and padding over the band, the gap, the composer's rows,
  the footer and the final blank."
  [height &opt composer-rows]
  (+ (if (shell-footer? height) 9 6) (max 1 (or composer-rows 1))))

(defn composer-max-rows
  "The composer growth cap: 30% of the window, at least 5, never past
  HEIGHT - 10; single-line on short windows."
  [height]
  (if (shell-footer? height)
    (max 1 (min (max 5 (math/floor (/ (* height 3) 10))) (- height 10)))
    1))

# ------------------------------------------------------------ the band window

(defn make-band-window
  "The transcript band's scroll model: :lines (painted projected rows, those
  of :given a :tight band keeps, fit-rows), :tail (live chrome under
  them), :height, :top (the requested first row)."
  [&named height]
  @{:lines @[] :tail @[] :plains @[] :tail-plains @[] :refs @[] :tail-refs @[] :facts @[] :tail-facts @[]
    :given [@[] @[] @[] @[]] :count 0 :base-count 0 :height (or height 1) :top 0})

(def max-pinned-prompt-rows
  "Rows of a user prompt block the pinned band paints while the rows under
  it fill the band: a truncated block keeps its opening pad, first body
  line, an omission marker and its final wrapped body line."
  4)

(defn transcript-user-prompt-row?
  "Whether ROW is a prompt submitted here, the block the pinned band stands
  for; a recorded pair's input is not one."
  [row]
  (and (dictionary? row) (not (row :group)) (= :text (row :kind)) (= "user" (row :role)) (not (row :recorded))))

(defn refs-prompt-spans
  "REFS, a projection's per-line owners, as the content-index spans of its
  user prompt blocks: [START END] per run of lines owned by one prompt."
  [refs]
  (def spans @[])
  (var owner nil) (var start 0)
  (eachp [i ref] refs
    (def p (and (transcript-user-prompt-row? ref) ref))
    (unless (= p owner)
      (when owner (array/push spans [start i]))
      (set owner p) (set start i)))
  (when owner (array/push spans [start (length refs)]))
  spans)

(defn band-window-row
  "[painted plain ref facts] of content row I (projection then tail), or
  nil: FACTS the plain row's links, wrap and clock (transcript/layout's
  plain-facts), nil when it has none."
  [w i]
  (def base (w :base-count))
  (cond (< i 0) nil
        (< i base) [((w :lines) i) (get (w :plains) i "") (get (w :refs) i) (get (w :facts) i)]
        (< i (w :count)) (let [j (- i base)] [((w :tail) j) (get (w :tail-plains) j "") (get (w :tail-refs) j) (get (w :tail-facts) j)])))

(defn band-window-range "Content rows [START, END) as [painted plain ref] each." [w start end]
  (seq [i :range [(max 0 start) (min end (w :count))]] (band-window-row w i)))

(defn band-rows-all?
  "Whether every content row [START, END) of W is one PRED holds of, read
  no further than the first that is not."
  [w pred start end]
  (var i (max 0 start))
  (def end (min end (w :count)))
  (while (and (< i end) (pred (band-window-row w i))) (++ i))
  (>= i end))

(defn blank-band-row? "Whether a band row shows no character." [entry]
  (empty? (string/trim (or (get entry 1) ""))))

(defn bare-edge-band-row?
  "Whether a band row shows only the ▌ edge of a code block or a quote,
  nothing to read beside it."
  [entry]
  (def plain (string/trim (or (get entry 1) "")))
  (and (string/find "▌" plain) (empty? (string/trim (string/replace-all "▌" "" plain)))))

(defn band-window-after-prompt
  "The first content row past SPAN's prompt block, past the blank row after
  it, which a pin's own canvas gap stands for."
  [w [_ end]]
  (def next (band-window-row w end))
  (+ end (if (and next (blank-band-row? next)) 1 0)))

(defn- pin-cut
  "[FROM HEAD LAST MARKER] of a prompt card pinned in ROWS rows from START
  that cannot show whole (its span [S E], S its top pad row): HEAD rows
  from FROM, then the marker when MARKER, then the last line when LAST.
  Rows are scarce under 4: the pad goes first, then the last line, then
  the marker -- the first line, where the clock is, stays: a pin of one
  row is that line, never a count with no word of the prompt.  (A
  one-line prompt's marker row is its line.)"
  [[s e] start rows]
  (def marker (or (>= rows 2) (<= (- e s 2) 1)))
  (def last (>= rows 3))
  (def pad (and (= start s) (>= rows 4)))
  [(if (and (= start s) (not pad)) (inc s) start)
   (if marker (max 0 (- rows 1 (if last 1 0))) rows)
   last marker])

(defn- pin-omitted
  "The prompt lines the `[+N lines omitted]' marker counts for a prompt
  card SPAN pinned in ROWS rows from START (pin-cut); 0 when it shows
  whole."
  [span start rows]
  (def [s e] span)
  (if (and (pos? rows) (> (dec e) (+ start rows)))
    (let [[from head last] (pin-cut span start rows)]
      (- (- e s 2) (- head (- (inc s) from)) (if last 1 0)))
    0))

(defn- line-starts
  "Running counts over FACTS, N rows' own: at I, how many of the rows
  before I start a line, no wrap's continuation of the one above."
  [facts n]
  (def out (array/new (inc n)))
  (array/push out 0)
  (for i 0 n (array/push out (+ (out i) (if (get-in facts [i :continues]) 0 1))))
  out)

(defn- band-line-starts "How many of W's first I content rows start a line." [w i]
  (def base (w :base-count))
  (+ ((w :line-starts) (min i base))
     (count |(not (get-in (w :tail-facts) [$ :continues])) (range 0 (- (min i (w :count)) base)))))

(defn- band-rows-lines
  "The lines rows [FROM, TO) of W hold, wrapped rows counting as the one
  line they wrap: the rows that start a line, and the line FROM's row
  continues, whose rest they hide."
  [w from to]
  (if (>= from to) 0
    (+ 1 (- (band-line-starts w to) (band-line-starts w (inc from))))))

(defn- lines-above
  "The count of W's lines over row TO, all of them or those from row FROM
  on: with `+' while more of them are still being laid out: turns above W's
  rows (:more-above), or for a FROM those under its first :more-above rows."
  [w to &opt from]
  (def n (band-rows-lines w (or from 0) to))
  (def more (w :more-above))
  [:hidden (if (and more (or (nil? from) (pos? more))) (string n "+") n)])

(def band-short-rows
  "A band this short (a short window, or one under a docked panel) ends on
  its last text: its trailing blank rows would take rows the reply needs."
  10)

(def- counted-band-rows
  "The fewest rows of a band cut inside the newest reply that open on the
  count of the lines above: in fewer, every row is the reply's."
  5)

(defn- band-trailing-blanks
  "The rows ending W's content, up to its count (its tail lanes, then its
  lines), that show nothing to read: blank, or only a code block's or
  quote's ▌ edge."
  [w]
  (var n 0)
  (while (and (< n (w :count))
              (let [row (band-window-row w (- (w :count) n 1))]
                (or (blank-band-row? row) (bare-edge-band-row? row))))
    (++ n))
  n)

(defn band-content-rows
  "The rows W's text spans, its first written row to its last (blank fill
  around it left out)."
  [w]
  (def ps [;(or (w :plains) []) ;(or (w :tail-plains) [])])
  (defn text? [p] (and p (not (empty? (string/trim (string p))))))
  (def first-at (find-index text? ps))
  (if (nil? first-at) 0
    (- (length ps) first-at (length (take-while |(not (text? $)) (reverse ps)))))) 

(defn summary-band-row?
  "Whether a band row shows nothing of the reply: blank, a code block's or
  quote's bare ▌ edge, or the turn's `Worked for' summary.  A fork's
  `◆ Forked from' line, an eviction's `◆ Context evicted' line and a
  stopped turn's `Stopped after' share the summary's look but say
  something of their own (the last, that the reply above is cut short):
  not summaries."
  [entry]
  (def row (get entry 2))
  (or (blank-band-row? entry) (bare-edge-band-row? entry)
      (and (dictionary? row) (= :finish-divider (row :kind)) (not (row :fork-point)) (not (row :eviction-summary))
           (not= "cancelled" (row :outcome)))))

(defn- stopped-row? "Whether ROW, a band row's owner, is a stopped turn's `Stopped after' line." [row]
  (and (dictionary? row) (= :finish-divider (row :kind)) (= "cancelled" (row :outcome))))

(defn- turn-closing-band-row?
  "Whether a band row shows nothing of a reply: a SUMMARY-BAND-ROW?, or a
  line that closes or marks a turn -- a fork's or an eviction's line, or
  the `◆ Context retained from here' seam."
  [entry]
  (def row (get entry 2))
  (or (summary-band-row? entry)
      (and (dictionary? row) (truthy? (index-of (row :kind) [:finish-divider :eviction-divider])))))

(defn- band-summary-tail
  "Of the rows before the last END of W holding only the turn's summary
  and blanks, those the reply's last paragraph over them leaves no room
  for when it would show whole without them and cut with them (and the
  blanks then ending it); all of them over a paragraph taller than W's
  height, cut whether they show or not; else 0: a band of a row or two
  would show the summary in place of the reply it sums up, and a short
  one the summary under half a paragraph (a row more of the band would
  show the paragraph's row less: a taller window showing less of it);
  what fits under the paragraph whole still shows (a one-row call's
  `Stopped after', a fork's line under it).  In a :tight band (fit-rows)
  a stopped turn's `Stopped after' gives way like a summary where the
  paragraph shows whole without it; under one cut either way it stays."
  [w end]
  (def height (or (w :height) 0))
  (var n 0)
  (def stopped (and (w :tight) (pos? end) (stopped-row? (get (band-window-row w (dec end)) 2))))
  (when stopped (++ n))
  (while (and (< n end) (summary-band-row? (band-window-row w (- end n 1)))) (++ n))
  (var r 0)
  (while (and (< (+ n r) end) (not (blank-band-row? (band-window-row w (- end n r 1))))) (++ r))
  (cond (and (<= r height) (> (+ r n) height))
        (do (var cut (- (+ r n) height))
          (while (and (< cut n) (let [row (band-window-row w (- end cut 1))]
                                  (or (blank-band-row? row) (bare-edge-band-row? row))))
            (++ cut))
          cut)
        stopped 0
        (or (>= n height) (> r height)) n
        0))

(defn- band-window-ending
  "W with its count ending where its bottom ends: a short band leaves out
  its trailing blank rows, and a summary filling it, as band-short-rows
  says -- until a scroll down past that end asks for the summary
  (:summary-shown, band-window-show-summary).  A W ended already ends
  there again."
  [w]
  (def short (<= (or (w :height) 0) band-short-rows))
  (def blanks (if short (band-trailing-blanks w) 0))
  (def trim (+ blanks (if (and short (not (w :summary-shown))) (band-summary-tail w (- (w :count) blanks)) 0)))
  (if (pos? trim) (merge w {:count (- (w :count) trim)}) w))

(defn- unshown-summary
  "W, a window of HEIGHT, as it ends with no scroll asking for the
  summary: what the band shows on its own, to size the frame by."
  [w height]
  (def w (merge w {:height height}))
  (put w :summary-shown nil)
  w)

(defn band-window-prompt-header
  "SPAN's pinned header: [START ROWS SPACER OMITTED]; BOTTOM when W shows
  its last row."
  [w span &opt bottom]
  (def height (w :height))
  (def [s e] span)
  (def start (+ s (if (= height 1) 1 0)))
  (def full (- e start))
  # The answer is measured to where the band ends (band-window-ending),
  # as the max offset measures it.
  (def end-count ((band-window-ending w) :count))
  (def below (when (<= (- end-count e) height) (- end-count (band-window-after-prompt w span))))
  (var rows (min full height (cond (nil? below) max-pinned-prompt-rows
                                   (<= (+ full 1 below) height) full
                                   (max max-pinned-prompt-rows (- height 2 below)))))
  (var spacer (if (pos? rows) (min (- height rows) (if (< (+ start rows) e) 2 1)) 0))
  # An answer that shows whole under the prompt's line keeps that line
  # over it, the blank between them giving way last: a short band one
  # row short of the whole turn loses the gap under the prompt, not the
  # prompt.
  # (One row shows a one-line prompt; a longer one needs two, its line
  # and the marker.)
  (def need (if (<= (- e s 2) 1) 1 2))
  (def whole-under (and below (pos? rows) (> (+ rows spacer below) height)
                         (<= (+ need below) height)))
  # A pin filling the band would hide the live lanes under it (a running
  # turn's status): no pin -- unless the whole answer, those lanes too,
  # shows under it.
  (when (and (not whole-under) (not (empty? (w :tail))) (>= (+ rows spacer) height)) (set rows 0))
  (when whole-under
    (set spacer (max 0 (min 1 (- height need below))))
    (set rows (- height spacer below)))
  # A short window keeps its rows for the answer: the pin is cut to leave
  # half the band at least, and 4 rows, to read; no room, no pin (the
  # header names the prompt already).
  (def allowed (- height spacer (max 4 (div height 2))))
  (when (and (not whole-under) (> rows allowed)) (set rows (if (< allowed 2) 0 allowed)))
  # At the bottom a pin takes at most one row more than in a window one
  # row shorter -- the prompt's line first, then the spacer (where the
  # marker counts what it hides), then its other rows: a taller window
  # never shows fewer rows of the newest answer.
  (var counted false)
  (when (and bottom (pos? rows) (not whole-under))
    (def [_ shorter-rows shorter-spacer] (band-window-prompt-header (merge w {:height (dec height)}) span true))
    (def budget (+ 1 shorter-rows shorter-spacer))
    (set rows (min rows (max 1 (- budget spacer))))
    (set spacer (min spacer (- budget rows)))
    # A lone prompt line straight over a cut answer reads as the whole
    # reply to a one-line prompt: its one row counts the rows it covers
    # instead (the header names the prompt already).
    (when (and (= rows 1) (zero? spacer) (or (nil? below) (> (+ rows below) height)))
      (set rows 0)
      (set spacer 1)
      (set counted true)))
  [start rows (if (or (pos? rows) counted) spacer 0) (pin-omitted span start rows)])

(defn band-window-answer-passed?
  "Whether the answer in rows [FROM, TO) has text, all above the ROWS shown
  from START, and the next prompt at TO shows: an answer scrolled wholly
  under its pinned prompt.  The rows shown before that prompt may hold
  what closes the turn -- its summary, a fork's or an eviction's line --
  none of them the answer."
  [w from to start rows]
  (and (< from (min to start))
       (< to (+ start rows))
       (or (<= to start)
           (band-rows-all? w turn-closing-band-row? start to))
       (not (band-rows-all? w blank-band-row? from (min to start)))))

(defn- band-prompt-inline?
  "Whether SPAN's prompt block shows whole in W from offset TOP, only its
  blank pad above it: it scrolls inline, as a pin would show no more of
  it and take the blank under it from the answer."
  [w [s e] top]
  (and (<= s top) (<= e (+ top (w :height)))
       (band-rows-all? w blank-band-row? s top)))

(defn- band-window-pin-at
  "[START ROWS CONTENT-START CONTENT-ROWS] of the prompt W pins with TOP its
  offset (BOTTOM, the last one), or nil while its block scrolls inline."
  [w top bottom]
  (def height (w :height))
  (when (pos? height)
    (def spans (or (w :prompt-spans) []))
    (def i (ig/find-last-index |(<= ($ 0) top) spans))
    (def span (and i (spans i)))
    (when-let [span (and span (not (band-prompt-inline? w span top)) span)]
      (def [start pinned spacer omitted] (band-window-prompt-header w span bottom))
      (when (and (pos? (+ pinned spacer)) (not (and (pos? omitted) (not bottom) (< top (span 1)))))
        (def after (band-window-after-prompt w span))
        (def content-start (min (w :count) (max after (+ top pinned))))
        (def content-rows (min (- height pinned spacer) (- (w :count) content-start)))
        (def answer-end (get-in spans [(inc i) 0]))
        # At the bottom, rows under the pin holding only what closes the
        # turn (its summary, a fork's or an eviction's line) and blanks
        # would hide the answer's end for nothing: no pin.
        (def summary-only
          (and bottom
               (band-rows-all? w turn-closing-band-row? content-start (+ content-start content-rows))))
        (unless (or summary-only
                    (and answer-end (band-window-answer-passed? w after answer-end content-start content-rows)))
          [start pinned content-start content-rows])))))

(defn- find-max-offset "band-window-max-offset, worked out from W's rows." [w]
  (def whole w)
  (def w (band-window-ending w))
  (def plain (- (w :count) (w :height)))
  (def end (max 0 plain))
  (def span (ig/find-last |(<= ($ 0) end) (or (w :prompt-spans) [])))
  (def [_ _ spacer omitted] (if span (band-window-prompt-header w span true) [0 0 0 0]))
  # The separator's rows are kept only for a pin drawn there: with none
  # (the answer it pins scrolled wholly above, the newest prompt showing)
  # they would scroll the window past the content's end.
  (def spacer (if (and (pos? spacer)
                       (or (band-prompt-inline? w span (max 0 plain))
                           (not (band-window-pin-at whole (+ plain spacer) true))))
                 0 spacer))
  (max 0 (+ plain spacer) (+ (if span (span 0) 0) (if (pos? omitted) 1 0))))

(defn band-window-max-offset
  "The last scroll offset, including the pinned prompt's separator budget.
  Kept until W's rows (band-window-set-lines), its height or its ending
  change: one draw asks for it many times over."
  [w]
  (def of [(w :height) (w :count) (w :summary-shown)])
  (unless (= of (w :max-offset-of))
    (put w :max-offset (find-max-offset w))
    (put w :max-offset-of of))
  (w :max-offset))

(defn band-whole?
  "Whether a band HEIGHT rows tall over W, at its bottom, shows its newest
  text whole: its first row of text opens a line (a blank row, or the
  content's top, above it) and its last row is the content's last text,
  the turn's summary included -- with ENDED, the last text where the band
  ends (band-window-ending: a short band's summary may give way to the
  reply)."
  [w height &opt ended]
  (and (pos? height)
       (let [w (unshown-summary w height)
             top (band-window-max-offset w)
             first-at (find |(not (summary-band-row? (band-window-row w $))) (range top (min (+ top height) (w :count))))
             end (if ended (band-window-ending w) w)
             last-at (- (end :count) (band-trailing-blanks end) 1)]
         (and first-at
              (or (zero? first-at) (blank-band-row? (band-window-row w (dec first-at))))
              (< last-at (+ top height))))))

(defn band-fragment?
  "Whether a band HEIGHT rows tall over W, at its bottom, shows under two
  rows of text (blank rows, bare edges and the turn's summary left out)
  and not its newest text whole: over a docked panel, at most the tail of
  a wrapped line between blanks, which says nothing.  A one-line reply
  is not one, over its summary or where a short band leaves it out."
  [w height]
  (or (<= height 0)
      (let [w (unshown-summary w height)
            top (band-window-max-offset w)]
        (and (< (count |(not (summary-band-row? $)) (band-window-range w top (+ top height))) 2)
             (not (band-whole? w height true))))))

(defn band-window-offset "The first source row, clamped to the content." [w]
  (max 0 (min (w :top) (band-window-max-offset w))))

(defn set-band-window-offset "Scroll to OFFSET, clamped." [w offset]
  (put w :top (max 0 (min offset (band-window-max-offset w)))))

(defn- closing-rows
  "[FROM TO) of the rows of W's content that show nothing between its
  newest reply and what closes it, the live lanes or a stopped turn's
  `Stopped after' line: the blank over it, and a code block's bare edges
  over that.  Never a prompt's own pad."
  [w plains refs]
  (defn row-is? [pred i]
    (and (>= i 0) (not (transcript-user-prompt-row? (get refs i))) (pred [nil (get plains i) (get refs i)])))
  (def end (length refs))
  (def to
    (if (not (empty? (w :tail))) end
      (let [closes (if (row-is? blank-band-row? (dec end)) (- end 2) (dec end))]
        (if (stopped-row? (get refs closes)) closes 0))))
  (var from (if (row-is? blank-band-row? (dec to)) (dec to) to))
  (while (row-is? bare-edge-band-row? (dec from)) (-- from))
  [from to])

(defn- fit-rows
  "Set W's content rows from those it was given: all of them, or for a
  :tight band without its closing-rows, whose room its reply needs."
  [w]
  (def [lines plains refs facts] (w :given))
  (def out (if (w :tight) (closing-rows w plains refs) [0 0]))
  (unless (and (= (w :given) (w :fitted)) (= out (w :without)))
    (def [from to] out)
    (defn less [rows] (if (< from (min to (length rows))) (array/remove (array/slice rows) from (- to from)) rows))
    (put w :lines (less lines)) (put w :plains (less plains)) (put w :refs (less refs)) (put w :facts (less facts))
    (put w :fitted (w :given))
    (put w :without out))
  (unless (= (w :refs) (w :spans-of))
    (put w :prompt-spans (refs-prompt-spans (w :refs)))
    (put w :spans-of (w :refs)))
  (put w :base-count (length (w :lines)))
  (put w :max-offset-of nil)
  # The live lanes alone move while a turn runs: the lines' counts stay.
  (unless (and (w :line-starts) (= (w :facts) (w :starts-of)) (= (length (w :lines)) (dec (length (w :line-starts)))))
    (put w :line-starts (line-starts (w :facts) (length (w :lines))))
    (put w :starts-of (w :facts)))
  (def count (+ (length (w :lines)) (length (w :tail))))
  # New rows (another turn) end where the band ends on its own again.
  (unless (= count (w :count)) (put w :summary-shown nil))
  (put w :count count)
  (set-band-window-offset w (w :top))
  w)

(defn band-window-set-lines
  "Replace the content with LINES (and PLAINS, REFS, FACTS) followed by
  the TAIL lanes; an offset past the new end clamps.  The projection's
  prompt spans are read here, for the pinned band."
  [w lines plains refs &opt tail tail-plains tail-refs facts tail-facts]
  (put w :given [lines plains refs (or facts @[])])
  (put w :tail (or tail @[])) (put w :tail-plains (or tail-plains @[])) (put w :tail-refs (or tail-refs @[]))
  (put w :tail-facts (or tail-facts @[]))
  (fit-rows w))

(defn- tighten-band "W TIGHT or not (fit-rows)." [w tight]
  (unless (= tight (truthy? (w :tight)))
    (put w :tight tight)
    (fit-rows w)))

(defn band-window-goto-top [w] (put w :summary-shown nil) (set-band-window-offset w 0))
(defn band-window-goto-bottom [w] (set-band-window-offset w (band-window-max-offset w)))
(defn band-window-at-bottom?
  "Whether the window shows the last row, none under W's still to be laid out."
  [w]
  (and (not (w :more-below)) (>= (band-window-offset w) (band-window-max-offset w))))

(defn band-window-pinned
  "[START ROWS CONTENT-START CONTENT-ROWS] of the pinned prompt, or nil
  while its block scrolls inline; ROWS 0 where the pin is only the count
  of the answer rows it covers."
  [w]
  (def bottom (band-window-at-bottom? w))
  (def pin (band-window-pin-at w (band-window-offset w) bottom))
  # At the bottom a pin is drawn only where the rows under it reach the
  # content's end (band-window-max-offset kept its separator's rows).
  (unless (and pin bottom (< (+ (pin 2) (pin 3)) ((band-window-ending w) :count)))
    pin))

(defn- picture-band-row?
  "Whether W's row I is one of the blank rows a picture's band reserves
  (:image-bands, [OPENS IMAGE] each): blank from where the band opens."
  [w i]
  (truthy? (some (fn [[at _]] (and (<= at i) (band-rows-all? w blank-band-row? at (inc i))))
                 (or (w :image-bands) []))))

(defn- past-bare-edges
  "The first row from AT a window cut at its top may open on, ROOM rows of
  content under it: no bare ▌ edge (bare-edge-band-row?), nor a blank
  row other than a picture's (with BLANKS, under a pin's count, always;
  else where the window past it is still full) -- a code block's empty
  last row shown without its code reads as a stray glyph, a prompt
  block's empty pad as a stray shaded strip, a blank under the count as
  nothing it counts -- and no row that
  only follows the one above (its facts' :follows: a table's rule, a
  record's later field, a table row's wrapped tail; or :continues, a
  wrapped line's tail).  Those
  rows count with the rows above.  A run of rows that read only with the
  one above as tall as ROOM is kept: past it the window would never show
  the run's middle (a table's rule in it is no text to read).  Where the
  rows past the run would leave the window short of the content's end
  (blank rows under its last), it opens on the row the run follows
  instead, at or past FLOOR, when only blank rows give way at its
  bottom."
  [w at room &opt blanks floor]
  (def content-end ((band-window-ending w) :count))
  (defn skip? [i]
    (def row (band-window-row w i))
    (or (bare-edge-band-row? row)
        (and (blank-band-row? row) (not (picture-band-row? w i)) (or blanks (<= (+ i 1 room) content-end)))
        (get-in row [3 :follows]) (get-in row [3 :continues])))
  (var end at)
  (var text-end at)
  (while (and (< (inc end) (w :count)) (skip? end))
    (def row (band-window-row w end))
    (when (and (or (get-in row [3 :follows]) (get-in row [3 :continues]))
               (not (empty? (string/replace-all "─" "" (string/trim (get row 1 ""))))))
      (set text-end (inc end)))
    (++ end))
  (var head at)
  (while (and (> head (or floor 0)) (skip? head)) (-- head))
  (cond
    # A run too tall for the window (a long record, a long wrapped line)
    # opens anywhere in it: its first rows were read a page before, and
    # a window could not show its last rows otherwise, short of skipping
    # them.
    (and (> text-end at) (not (skip? head)) (> (- text-end head) room)) at
    # Past the run, a window showing nothing of the reply (its summary and
    # blanks alone, or in a :tight band the live lanes) would read less
    # than the run's tail: the tail stays.
    (band-rows-all? w summary-band-row? end (min (+ end room) (if (w :tight) (w :base-count) (w :count)))) at
    (and (> (+ end room) (w :count)) (not (skip? head))
         (band-rows-all? w |(or (blank-band-row? $) (bare-edge-band-row? $)) (+ head room) (+ at room)))
    head
    end))

(defn- counted-steer
  "RUNS, band-window-runs' own, headed at the bottom by the count of the
  lines above where they open on a prompt added while its turn ran: that
  turn's own prompt and calls are hidden above it, and what follows would
  read as the answer to the added one alone.  The count takes a blank
  row's place (the band's last, or the one under the prompt); a band with
  neither to spare, or one too short for a count, stays as it is."
  [w runs]
  (def start (when (indexed? (get runs 0)) (get-in runs [0 0])))
  (def owner (when (number? start) (get (band-window-row w start) 2)))
  (if (not (and (transcript-user-prompt-row? owner) (owner :steer-p)
                (>= (w :height) counted-band-rows) (band-window-at-bottom? w)
                (not (find |(and (indexed? $) (= :hidden (first $))) runs))))
    runs
    (let [[from n] (last runs)
          end (+ from n -1)
          [_ under] (find |(and (<= ($ 0) start) (< start ($ 1))) (w :prompt-spans))
          drawn (sum (map |(if (and (indexed? $) (number? (first $))) ($ 1) 1) runs))
          spared (cond (< drawn (w :height)) runs
                       (and (> n 1) (blank-band-row? (band-window-row w end)) (not (picture-band-row? w end)))
                       [;(array/slice runs 0 -2) [from (dec n)]]
                       (index-of :spacer runs) (filter |(not= :spacer $) runs)
                       (and (= start from) (< under end) (blank-band-row? (band-window-row w under)))
                       [[start (- under start)] [(inc under) (- end under)]])]
      (if spared [(lines-above w start) ;spared] runs))))

(defn- band-window-runs
  "band-window-pieces' runs of a band that is no fragment at its bottom."
  [w]
  (def pinned (band-window-pinned w))
  (def prefix @[])
  (var top (band-window-offset w))
  (var room (w :height))
  (when pinned
    (def [start pin-rows pin-content-start] pinned)
    (def pspan (find |(and (<= ($ 0) start) (< start ($ 1))) (w :prompt-spans)))
    (def after (band-window-after-prompt w pspan))
    (def [_ _ spacer pin-omitted-lines] (band-window-prompt-header w pspan (band-window-at-bottom? w)))
    # At the bottom, the answer's rows under the pin end on the content's
    # last row.  Where the row they would open on reads only with the rows
    # above it (a code block's bare edge, a blank, a table's later rows),
    # opening past it would leave blank rows under the summary (more than
    # the one blank the band ends on): the pin gives up rows of the prompt
    # (its marker counting more) so the answer opens higher, on a row that
    # reads alone -- or, the pin too short to give them (a pin of no rows,
    # only the count of the rows it covers, among them), takes that many
    # more of the prompt's lines -- and the answer still ends on the last
    # row.
    # (OPENS: the row the answer opens on past those rows, for the pin
    # that grows: its fewer rows open there still, and end on the last.)
    (def bottom (band-window-at-bottom? w))
    # The rows ROWS opening on OPENS fall short of the content's end, at
    # the bottom, past the one blank row under the last text that is the
    # band's own end; nil where they reach it.
    (defn short-of-end [opens rows]
      (def ended (band-window-ending w))
      (def short (- (+ opens rows) (ended :count)))
      (when (and bottom (pos? short) (> (+ short (band-trailing-blanks ended)) 1)) short))
    (var opens nil)
    (def shift
      (when (and bottom (or (pos? pin-omitted-lines) (zero? pin-rows)) (> pin-content-start after))
        (def answer-rows (- room pin-rows spacer))
        (set opens (past-bare-edges w pin-content-start answer-rows true after))
        (when-let [short (short-of-end opens answer-rows)]
          (or (find |(let [at (- pin-content-start $)]
                       (and (>= at after) (= at (past-bare-edges w at (+ answer-rows $) true after))))
                    (range 1 pin-rows))
              (when (pos? (pin-omitted pspan start (+ pin-rows short))) (- short))))))
    (def rows (- pin-rows (or shift 0)))
    (def content-start (if (and shift (neg? shift)) opens (- pin-content-start (or shift 0))))
    (def omitted (if shift (pin-omitted pspan start rows) pin-omitted-lines))
    (def [from head last marker] (if (pos? omitted) (pin-cut pspan start rows) [start rows false false]))
    (when (pos? head) (array/push prefix [from head :pin]))
    (when marker
      # The last line wrapped shows its first row: its last is a fragment
      # (a lone `|'), saying nothing of the prompt.  A line the rows over
      # the marker began keeps its end, the rows in order.
      (def last-at
        (when last
          (var at (- (pspan 1) 2))
          (while (and (> at (+ from head)) (get-in (band-window-row w at) [3 :continues])) (-- at))
          (if (> at (+ from head)) at (- (pspan 1) 2))))
      # One row hidden is that row, in the marker's own row: a marker
      # would cover what it stands for and save nothing.
      (array/push prefix (if (= 1 omitted)
                           [(max (+ from head) (inc (pspan 0))) 1 :pin]
                           (let [a (+ from head) b (or last-at (dec (pspan 1)))]
                             # Rows inside the one line shown around them
                             # hide no line: the marker counts those rows.
                             (if (all |(get-in (band-window-row w $) [3 :continues]) (range a b))
                               [:omitted (- b a) (pspan 0) :rows]
                               [:omitted (band-rows-lines w a b) (pspan 0)]))))
      (when last (array/push prefix [last-at 1 :pin])))
    (when (> spacer 1) (array/push prefix [(dec (pspan 1)) 1]))
    # The row under the pin says how much of the answer it covers: a blank
    # there read as the answer starting mid-way.  At the bottom, where the
    # pin can neither give rows nor take them (its prompt whole, a record
    # taller than its rows), the answer opens inside the run, on a row of
    # text, rather than leave blank rows under the summary: the count over
    # it says the run goes on above, as a window with no pin does.
    (def content-start (if (> content-start after)
                         (let [past (past-bare-edges w content-start (- room rows spacer) true after)
                               row (band-window-row w content-start)]
                           (if (and (short-of-end past (- room rows spacer))
                                    (not (blank-band-row? row)) (not (bare-edge-band-row? row)))
                             content-start past))
                         content-start))
    (def hidden (- content-start after))
    # One row covered is shown, not counted: the count takes its place.
    (when (pos? spacer) (array/push prefix (cond (= 1 hidden) [(dec content-start) 1]
                                                 # With no row of the prompt over it, the
                                                 # count is of all above, as with no pin.
                                                 (pos? hidden) (lines-above w content-start (when (pos? rows) after))
                                                 :spacer)))
    (set top content-start)
    (-= room (+ rows spacer)))
  # Nor does a window cut at its top, pinned or not.
  (when (and (empty? prefix) (pos? top)) (set top (past-bare-edges w top room)))
  # At the bottom, a window that opens past such rows ends short of its
  # room: rather than blank rows under the summary (more than the one the
  # band ends on), its first row counts the rows above it, and the rows
  # under the count still short of its end show the rows it stepped past
  # (the count says the line goes on above them).  With only blank rows
  # above (the first prompt's pad) there is nothing to count: the row is
  # the content's.
  (when (and (empty? prefix) (pos? top) (> room 1) (band-window-at-bottom? w))
    (def pad (- (+ top room) (w :count)))
    (cond
      (and (pos? pad) (> (+ pad (band-trailing-blanks w)) 1))
      (let [end ((band-window-ending w) :count)
            counted-top (min top (- end (dec room)))]
        (if (band-rows-all? w blank-band-row? 0 counted-top)
          (set top (max 0 (min top (- end room))))
          (do (-- room)
            (set top counted-top)
            (array/push prefix (lines-above w top)))))
      # Nor does it open on a row that shows nothing of a reply (a blank,
      # an earlier turn's summary) with text above it: the rows over it
      # would be hidden unsaid.  The row counts them instead, as a window
      # one row taller does -- where the band has room for the turn's
      # summary: one that gave the summary up for the reply has none for
      # a count either.
      (and (summary-band-row? (band-window-row w top)) (not (picture-band-row? w top))
           (>= ((band-window-ending w) :count) (- (w :count) (band-trailing-blanks w)))
           (not (band-rows-all? w blank-band-row? 0 top)))
      (do (++ top) (-- room)
        (array/push prefix (lines-above w top)))
      # Nor on a table's body row with its header out of sight: it reads
      # as rows of no table.  Its row counts the rows above instead, as
      # the count under a pin does, where the row after it opens a row of
      # its own.
      (and (get-in (band-window-row w top) [3 :headed])
           (not (get-in (band-window-row w (inc top)) [3 :follows])))
      (do (++ top) (-- room)
        (array/push prefix (lines-above w top)))
      # Nor on a row of an earlier turn's answer whose prompt is out of
      # sight above it, no pin over it: the reply reads as one with no
      # prompt.  Nor part-way into the newest answer, in a band with a row
      # to spare for the count (counted-band-rows): the header names the
      # session or its first prompt, not always that one's.  The
      # count says the rows above, in a blank row past the one the band
      # ends on where it has one, else in the row it opens on.
      (let [spans (or (w :prompt-spans) [])
            i (ig/find-last-index |(<= ($ 0) top) spans)
            after (when i ((spans i) 1))]
        (and i (<= after top)
             (or (< i (dec (length spans)))
                 (and (>= room counted-band-rows)
                      (not (band-rows-all? w blank-band-row? after top))))))
      (do (if (> (- (+ top room) (- (w :count) (band-trailing-blanks w))) 1)
            (-- room)
            (do (++ top) (-- room)))
        (array/push prefix (lines-above w top)))))
  (counted-steer w (if (and (pos? room) (< top (w :count)))
                     [;prefix [top (min room (- (w :count) top))]]
                     prefix)))

(defn band-window-pieces
  "The window's runs: [start count] of content rows ([start count :pin]
  the pinned prompt's), :spacer, [:hidden N] (the count of the N lines
  above the content: under the pin, the lines of its answer it covers;
  with no pin, the band's above the window; a wrapped line counts once,
  so N does not change with the width; `N+' of lines-above), or [:omitted N prompt-start]
  ([:omitted N prompt-start :rows] where N counts rows inside one
  wrapped line, no line hidden whole), the pinned prompt's header first.  A band too
  short to show more than a fragment at its bottom (:fragment, set with
  its height) is the count of its rows alone."
  [w]
  (if (and (w :fragment) (band-window-at-bottom? w))
    # With no text (a session on its way, none of its lines here yet) no
    # line is above: no count.
    (let [to (- (w :count) (band-trailing-blanks w))]
      (if (pos? to) [(lines-above w to)] []))
    (band-window-runs w)))

(defn- scroll-rows
  "band-window-scroll's move of DELTA rows."
  [w delta]
  (def was (band-window-pieces w))
  (def max-off (band-window-max-offset w))
  (def step (cmp delta 0))
  (set-band-window-offset w (+ (band-window-offset w) delta))
  (while (and (not= 0 step) (<= 0 (+ (band-window-offset w) step) max-off)
              (deep= was (band-window-pieces w)))
    (put w :top (+ (band-window-offset w) step)))
  w)

(defn- band-window-summary-scroll
  "Before a move of DELTA rows (BEFORE) or after it: a move down at a
  short band's end shows the turn's summary it left out under the reply
  (band-window-ending), the rows past that end in reach; a move up back
  to where the band ends on its own leaves it out again."
  [w delta before]
  (if before
    (when (and (pos? delta) (not (w :summary-shown)) (band-window-at-bottom? w))
      (def was (band-window-max-offset w))
      (put w :summary-shown true)
      (when (<= (band-window-max-offset w) was) (put w :summary-shown nil)))
    (when (and (neg? delta) (w :summary-shown))
      (def at (band-window-offset w))
      (put w :summary-shown nil)
      (when (> at (band-window-max-offset w)) (put w :summary-shown true)))))

(defn band-window-scroll
  "Move DELTA rows, negative for up -- on past them, a row at a time, while
  the window would still draw what it drew (a window cut inside a record
  or a wrapped line opens past its rows): every move shows a change, and
  the offset, which the scrollbar's thumb follows, is the one drawn.  At
  a short band's end, a move down shows the turn's summary
  (band-window-summary-scroll)."
  [w delta]
  (band-window-summary-scroll w delta true)
  (scroll-rows w delta)
  (band-window-summary-scroll w delta false)
  w)

(defn- word-tail-band-row?
  "Whether W's row I is a word's wrapped tail: it continues the row above
  with no blank taken out, and that row ends mid-word."
  [w i]
  (def row (band-window-row w i))
  (def prev (get (band-window-row w (dec i)) 1 ""))
  (and (= "" (get-in row [3 :continues]))
       (not (empty? prev))
       (not (empty? (string/trim (string/slice prev -2))))))

(defn band-reading
  "How much a band HEIGHT rows tall over W shows at its bottom: 0 a
  fragment (band-fragment?), 1 text cut at its top opening on nothing to
  start from (a blank row, a word's wrapped tail), 2 text cut at its top,
  3 the newest reply's text whole, its summary giving way where the band
  ends (band-whole? ENDED), 4 the newest reply whole (band-whole?), 5
  that under its prompt pinned (the blank between them squeezed), 6 under
  its prompt inline -- the whole turn as written."
  [w height]
  (cond (band-fragment? w height) 0
        (and (not (band-whole? w height)) (band-whole? w height true)) 3
        (not (band-whole? w height))
        (let [w (unshown-summary w height)
              opens (first (band-window-runs (merge w {:top (band-window-max-offset w)})))]
          (if (and (indexed? opens) (number? (first opens)) (nil? (get opens 2)) (pos? (opens 0))
                   (or (blank-band-row? (band-window-row w (opens 0))) (word-tail-band-row? w (opens 0))))
            1 2))
        (let [w (unshown-summary w height)
              top (band-window-max-offset w)
              [s e] (or (last (or (w :prompt-spans) [])) [0 0])
              pin (band-window-pinned (merge w {:top top}))]
          (cond (= s e) 6
                (and pin (<= s (pin 0)) (< (pin 0) e)) 5
                (band-rows-all? w blank-band-row? (max s top) (min e (+ top height))) 4
                6))))

(defn- band-content-run
  "[first last] of the content rows W shows at offset TOP (the pinned
  prompt's header rows aside), or nil."
  [w top]
  (put w :top top)
  (def p (last (band-window-pieces w)))
  (when (and (indexed? p) (number? (first p)) (pos? (p 1)))
    [(p 0) (+ (p 0) (p 1) -1)]))

(defn band-window-content-top
  "The first content row W draws under its pinned prompt and the count
  under it; with no pin (or no content drawn under it), the offset."
  [w]
  (def top (band-window-offset w))
  (if (band-window-pinned w) (get (band-content-run w top) 0 top) top))

(defn band-reply-whole?
  "Whether a band HEIGHT rows tall over W, at its bottom, shows the newest
  prompt's answer from its first row (its summary may give way); true
  with no prompt."
  [w height]
  (def w (unshown-summary w height))
  (def ended (band-window-ending w))
  (if-let [span (last (or (w :prompt-spans) []))
           opens (band-window-after-prompt w span)]
    (and (<= (- (ended :count) (band-trailing-blanks ended) opens) height)
         (<= (band-window-content-top (put w :top (band-window-max-offset w))) opens))
    true))

(defn band-reply-rows
  "The rows of text a band HEIGHT rows tall over W, at its bottom, shows
  under its pinned prompt and its count: blank rows, bare edges and the
  turn's summary left out."
  [w height]
  (def w (unshown-summary w height))
  (def run (last (band-window-runs (put w :top (band-window-max-offset w)))))
  (if (and (indexed? run) (number? (first run)))
    (count |(not (summary-band-row? $)) (band-window-range w (run 0) (+ (run 0) (run 1))))
    0))

(defn band-window-open-on
  "Scroll W so the first content row it draws is ROW: under a pinned
  prompt and its count, which cover the rows the offset names, the offset
  goes up by the rows they cover.  Where no offset draws ROW first (a
  run that opens past it), the nearest row before it."
  [w row]
  (var at (max 0 row))
  (while (and (pos? at) (> (band-window-content-top (set-band-window-offset w at)) row))
    (-- at))
  (set-band-window-offset w at))

(defn- page-rows
  "band-window-page's move of a page, DIR 1 down or -1 up."
  [w dir]
  (def cur (band-window-offset w))
  (def run (band-content-run w cur))
  (if (nil? run) (do (put w :top cur) (band-window-scroll w (* dir (w :height))))
    (let [[first-row last-row] run
          max-off (band-window-max-offset w)]
      (var at cur)
      # A page moves what is drawn: offsets inside a stacked record or a
      # wrapped line open past its rows (`band-window-pieces'), so several
      # offsets draw the same page, and stepping to another of them would
      # leave the reader where they were.
      (if (pos? dir)
        # The furthest offset whose content starts at or before the row
        # last seen, past the first so the page moves.  Where that moves
        # under half the page (the rows after the last seen open nowhere
        # nearer: a blank, a code block's bare edge), the one starting
        # right after it: no row is passed unseen.  None (the record
        # after the page opens past that row): the first offset whose
        # content starts past the page's first row.
        (let [target (max last-row (inc first-row))]
          (defn furthest [target]
            (var found cur)
            (loop [t :down-to [(min max-off target) (inc cur)] :until (not= found cur)]
              (def r (band-content-run w t))
              (when (and r (< first-row (r 0) (inc target))) (set found t)))
            found)
          (defn drawn-from [t] (get (band-content-run w t) 0 first-row))
          (set at (furthest target))
          (when (< (- (drawn-from at) first-row) (/ (- last-row first-row -1) 2))
            (def next (furthest (inc target)))
            (when (> (drawn-from next) (drawn-from at)) (set at next)))
          (loop [t :range-to [(inc cur) max-off] :until (not= at cur)]
            (def r (band-content-run w t))
            (when (and r (> (r 0) first-row)) (set at t)))
          (when (= at cur) (set at max-off)))
        # The nearest offset back whose content ends before the row first
        # seen gives one row too many: the page is the offset after it,
        # unless that one draws from the same first row.
        (do (var t (dec cur))
          (while (>= t 0)
            (def r (band-content-run w t))
            (if (and r (< (r 1) first-row)) (break) (-- t)))
          (set at (max 0 (min (dec cur) (inc t))))
          (def r (band-content-run w at))
          (when (and r (>= t 0) (>= (r 0) first-row)) (set at t))))
      (set-band-window-offset w at))))

(defn band-window-page
  "Move a page down (DIR 1) or up (-1) by the rows the window shows of the
  content, not its height: the pinned prompt's header covers the top of
  every page, and a whole height would skip the rows it covers.  The row
  last seen stays in view, the page's first (down) or last (up).  At a
  short band's end, a page down shows the turn's summary
  (band-window-summary-scroll)."
  [w dir]
  (band-window-summary-scroll w dir true)
  (page-rows w dir)
  (band-window-summary-scroll w dir false)
  w)

(var omitted-row
  "(fn [n hover width &opt rows] -> [painted plain]): the pinned prompt's
  `[+N lines omitted]' row in the prompt's fill (with ROWS, `[+N rows
  omitted]': the rows of a wrapped line); set by the frame, which paints."
  (fn [n hover width &opt rows]
    (def t (string "[+" n (if rows " row" " line") (if (= 1 n) "" "s") " omitted]")) [t t]))

(var hidden-row
  "(fn [n width] -> [painted plain]): the `↑ N lines above' row under a pin
  that covers part of its answer; set by the frame, which paints."
  (fn [n width] (def t (string "↑ " n " line" (if (= n 1) "" "s") " above")) [t t]))

(defn- pin-row-cut
  "Pinned prompt ENTRY, a wrapped line's row shown without the rows after
  it, painted with an … where its words end: the pin reads as the whole
  line otherwise.  The … stands after the last word where a blank is free
  (two kept before a clock at its right), else on the last word's end.
  With LEAD, ENTRY is a row shown without the row it continues: the …
  stands in the blank before its first word, so a word's wrapped tail
  reads as an end piece, not a word.  WIDTH is the band's: a row painted
  with no fill past its text still has its blanks free."
  [entry width &opt lead]
  (def [painted plain ref facts] entry)
  (when lead
    (def col (dec (- (text/display-width plain) (text/display-width (string/triml plain)))))
    (break (if (neg? col) entry [(text/put-at-column painted col "…") plain ref facts])))
  (def aside (get facts :aside))
  (def text (string/trimr (if (and aside (string/has-suffix? aside (string/trimr plain)))
                            (string/slice (string/trimr plain) 0 (- (length (string/trimr plain)) (length aside)))
                            plain)))
  (def end (text/display-width text))
  (def free (- (max (text/display-width plain) (or width 0)) end (if aside (+ 2 (text/display-width aside)) 0)))
  [(text/put-at-column painted (if (pos? free) end (dec end)) "…") plain ref facts])

(defn band-window-visible
  "The rows the window shows: [[painted plain ref] ...], at most HEIGHT; a
  pinned prompt's rows first, then the content under it."
  [w &opt hover-row]
  (def out @[])
  (def pieces (band-window-pieces w))
  (eachp [k piece] pieces
    (cond (= piece :spacer) (array/push out ["" "" nil])
          (= :hidden (first piece))
          (let [[p pl] (hidden-row (piece 1) (or (w :width) 80))] (array/push out [p pl nil]))
          (= :omitted (first piece))
          (let [owner (get-in (band-window-row w (piece 2)) [2])
                [p pl] (omitted-row (piece 1) (and owner (= owner hover-row)) (or (w :width) 80) (= :rows (get piece 3)))]
            (array/push out [p pl owner]))
          (let [[start n pin] piece
                rows (band-window-range w start (+ start n))
                after (+ start n)
                prev (get pieces (dec k))
                next (get pieces (inc k))]
            # A pinned row continuing one not shown just before it.
            (when (and pin (pos? n) (get-in rows [0 3 :continues])
                       (not (and (indexed? prev) (number? (first prev)) (= start (+ (prev 0) (prev 1))))))
              (put rows 0 (pin-row-cut (first rows) (w :width) true)))
            # A pinned line cut after this row: its next row continues it,
            # or later lines of the prompt follow with no marker to count
            # them, and that row is not the next shown.
            (when (and pin (pos? n)
                       (or (get-in (band-window-row w after) [3 :continues])
                           (and (not (and (indexed? next) (= :omitted (first next))))
                                (when-let [span (find |(and (<= ($ 0) after) (< after ($ 1))) (w :prompt-spans))]
                                  (some |(not (blank-band-row? $)) (band-window-range w after (dec (span 1)))))))
                       (not (and (indexed? next) (= after (first next)))))
              (put rows (dec n) (pin-row-cut (last rows) (w :width))))
            (array/concat out rows))))
  out)

(defn band-window-row-index
  "The content index at visible band ROW, or nil; with OWNER, an omission
  marker answers its prompt's first row (the hover owner)."
  [w row &opt owner]
  (when (>= row 0)
    (var r row)
    (var found nil)
    (var done false)
    (each piece (band-window-pieces w)
      (unless done
        (if (or (= piece :spacer) (index-of (first piece) [:omitted :hidden]))
          (if (zero? r)
            (do (set done true) (set found (and owner (indexed? piece) (get piece 2))))
            (-- r))
          (let [[start count] piece]
            (if (< r count) (do (set done true) (set found (+ start r))) (-= r count))))))
    found))

# ------------------------------------------------------------- the model

(defn session-id
  "The session MODEL works in: its gateway lane's, once it has one."
  [model] (or (get-in model [:client :session-id]) (model :session-id)))

(defn turn-under-way?
  "Whether a turn runs in MODEL's session, or a prompt was sent there whose
  turn the gateway has not begun yet: no move of the head is made then."
  [model]
  (truthy? (or (model :turn-in-flight) (model :pending-command-id))))

(defn unsent-fork?
  "Whether MODEL's open session is the fork /fork just made, no prompt sent
  in it yet: it shows its parent's turns but holds none of its own."
  [model]
  (def f (model :standby-fork))
  (truthy? (and f (= (session-id model) (get f "id")))))

(defn named-by-parent?
  "Whether MODEL's open session is a fork with no prompt of its own on its
  path, so its header says `Fork of' its parent (:session-label): its next
  prompt names it, and a rename of the parent renames it."
  [model]
  (and (string/has-prefix? "Fork of " (or (model :session-label) ""))
       (or (unsent-fork? model)
           (and (truthy? (model :replay-fork)) (nil? (ig/own-first-prompt (model :state)))))))

(defn keep-unsent-fork
  "MODEL's open session, if the fork /fork just made, is kept from here on:
  its first prompt makes the gateway store it, so leaving it no longer
  drops it and /fork, /undo and the lists treat it as any session.
  NAMED-ONLY (a /context, a /btw, a rename once stored): those store it
  too, but the lists show a fork with no prompt only by its name, so an
  unnamed one stays unsent -- dropped by leaving it, as said."
  [model &opt named-only]
  (when (and (unsent-fork? model) (or (not named-only) (let [t (get (model :standby-fork) "title")] (and (string? t) (not= "" (string/trim t))))))
    (put model :standby-fork nil)
    # Its transcript line now says /tree marks the fork point.
    (when-let [state (model :state)] (ig/keep-fork-point state))))

(defn rewound-way-back
  "How the turns a rewind to the start left MODEL's session come back, nil
  when it was not rewound there.  It counts none: /redo takes back one move,
  however many led here, and /tree reaches every turn."
  [model]
  (when (model :rewound-to-start) "/redo goes forward, /tree lists every turn"))

(var- shell-folder-seen "The folder shell-folder last read." nil)

(defn shell-folder
  "The folder this shell runs in, first read at launch: once that folder is
  deleted the system names it no more, and this still does."
  []
  (try (set shell-folder-seen (os/cwd)) ([e] (or shell-folder-seen (error e)))))

(defn shell-folder-gone
  "What to say when the shell's folder is no longer there, or nil."
  []
  (def folder (shell-folder))
  (unless (util/dir? folder)
    (string "The folder " (util/home-abbreviated folder) " is gone: start nodecode in another one")))

(defn session-directory
  "The folder MODEL's session works in, where its tools run: the one the
  session says (:session-cwd), else this shell's."
  [model]
  (or (model :session-cwd) (shell-folder)))

(defn make-model
  "A fresh TUI model for SESSION-ID; CLIENT is the gateway lane
  (tui/gateway.janet) or nil in tests."
  [&named session-id client]
  (def ed (editor/make-editor :width 40 :max-height 5))
  @{:session-id session-id :client client
    :state (ig/make-state) :editor ed :band (make-band-window)
    :term-width 80 :term-height 24 :parked-cursor nil
    :turn-in-flight nil :turn-started-at nil :turn-activity nil :stopping nil
    :pending-command-id nil
    :follow-bottom true :tool-detail :standard :expanded-tool-call nil
    # The folds a click flipped from the level's default, by their row
    # (./transcript/layout's fold-open?).
    :folds (table/weak-keys 64)
    :keymap (keys/resolve-keybinds)
    :pastes @[] :paste-counter 0 :pending-images @[]
    :prompt-history @[] :history-loaded false :history-index nil :history-stash ""
    # Each session's draft left on a switch (tui/prompt-stash), and the
    # first Ctrl+C's time while it arms the quit (tui/exit-guard).
    :prompt-stashes @{} :exit-armed-at nil
    :hover-row nil :hover-target nil :rail-hover false :tray-hover false
    :selection nil :selection-anchor nil :selection-dragged false
    :scrollbar-drag nil :pressed-row nil :pressed-link nil
    :composer-status nil :work-notes @[] :toasts @[]
    :overlays @[] :transcript-dirty false :projection nil
    :session-title nil :session-cwd nil :target nil :connection nil
    :home-tip nil :mark-glow nil
    :frame-plains @[] :quit false})

(defn push-overlay! "Put OVERLAY on top of MODEL's stack." [model overlay]
  (array/push (model :overlays) overlay)
  overlay)

(defn pop-overlay! "Take the top overlay off (or OVERLAY itself, wherever it stands)." [model &opt overlay]
  (def stack (model :overlays))
  (if overlay
    (when-let [i (index-of overlay stack)] (array/remove stack i))
    (array/pop stack)))

(defn top-overlay "The overlay on top, or nil." [model] (last (model :overlays)))

(def slash-commands
  "Slash command name -> (fn [model args] -> [model cmd] or nil).  The
  second agent registers the ported tui/commands here; a name not found
  falls back to `slash-fallback`."
  @{})

(var slash-fallback
  "(fn [model line] -> [model cmd]) for a slash line no entry in
  `slash-commands` takes: set by tui/app to the line shell's handlers."
  nil)

# ------------------------------------------------------------ live geometry

(defn draft-max-rows
  "The rows MODEL's draft may take: the composer's cap, less the row a
  status standing under it needs on a footed window (the draft scrolls to
  its caret in the rest, its rows out of view counted); on a short window,
  while no status stands under it, the band rows its text leaves blank
  too (all of them on the landing, whose mark and tips give way), up to
  half the window and never more than the box of a footed window holds:
  a draft of several lines shows them, not one row.  On a footed window
  with a session, the band keeps the four rows a 14-row window gives it
  under a one-row draft: a taller window never shows less of the turn."
  [model]
  (def h (model :term-height))
  (cond
    (model :status-rows) (max 1 (- (composer-max-rows h) (if (and (model :status-under) (shell-footer? h)) 1 0)))
    (shell-footer? h)
    (if (model :landing)
      (composer-max-rows h)
      (max 1 (min (composer-max-rows h) (- h (shell-overhead h 1) 3))))
    # The landing heads no session: the header's rows and the band's are
    # the draft's too, all but the model line and the final blank.
    (let [chrome (if (model :landing) 3 (shell-overhead h 1))
          band (- h chrome (or (model :panel-height) 0) (or (model :tray-height) 0))
          text (if (model :landing) 0 (band-content-rows (model :band)))]
      (max 1 (min (div h 2) (composer-max-rows 14) (+ 1 (- band text)))))))

(defn composer-visible-rows
  "Rows the composer's text takes this frame: the editor's height, at
  least one, under the cap (on a short window the editor's own, set from
  draft-max-rows).  A short window's one row takes a second while a status
  stands under the draft: a refusal is never left unseen."
  [model]
  (def h (model :term-height))
  (cond (shell-footer? h)
        (max 1 (min (composer-max-rows h) (max (editor/height (model :editor)) (or (model :status-rows) 0))))
        (model :status-rows) (max 1 (min 2 (model :status-rows)))
        (editor/height (model :editor))))

(defn band-top
  "The frame row (0-based) the transcript band starts on, as the last frame
  laid it out: under the header and its blanks, or higher when the landing
  or a running turn has the header's rows (:band-lent)."
  [model]
  (or (model :band-y) 3))

(defn menu-lent-rows
  "Rows the slash menu borrows on MODEL's window when WANT rows (its rows
  and the padding row under them) would not fit beside the header and a
  row of the band -- always on the landing, which heads no session: the
  header's three rows, and on a footed window the gap under the band and
  the band's last row too.  Footed, a menu those would not all be needed
  for borrows the header's two blank rows and the gap alone (3), the
  header itself kept.  0 when it borrows none."
  [model want]
  (def h (model :term-height))
  (def own (- h (shell-overhead h (composer-visible-rows model)) 1))
  (cond (not (and (pos? want) (or (model :landing) (> want own)))) 0
        (not (shell-footer? h)) 3
        (and (not (model :landing)) (<= want (+ own 3))) 3
        5))

(defn band-own-rows
  "The rows MODEL's window leaves the band past the chrome, a docked
  panel's rows and the tray's (as the last frame laid them), none of the
  header's lent to it; under 1 on a window too short for any."
  [model]
  (def h (model :term-height))
  (- h (shell-overhead h (composer-visible-rows model)) (or (model :panel-height) 0) (or (model :tray-height) 0)))

(defn band-tail-room
  "The rows MODEL's band has for its live lanes, the bar among them: its
  own, or on a short window with no panel docked the two at most the
  header's blanks make them."
  [model]
  (def own (band-own-rows model))
  (if (or (shell-footer? (model :term-height)) (pos? (or (model :panel-height) 0)))
    own
    (max own (min 2 (+ own 2)))))

(def landing-block-rows
  "Rows the landing's whole block takes (tui/paint): the mark's three, the
  version, a blank, the tip, a blank and its three fact rows."
  10)

(defn sync-viewport-geometry
  "Settle the editor's width and cap and the band's height for the current
  window and composer contents, a docked panel's and the todo tray's rows
  (as the last frame laid them) taken off the band."
  [model]
  (def w (model :term-width))
  (def h (model :term-height))
  (def ed (model :editor))
  # A short window's one row keeps 4 columns at its right end: its `↓N'
  # marker (lines of the draft below) stands there, never pushed off by
  # a row of text that reaches it, a column clear after it.  A wrapped
  # piece's own trailing blank, where the caret stands after its last
  # word, is the gap before the marker.
  (put ed :width (if (shell-footer? h) (composer-text-width w) (max 1 (- w (composer-text-indent h) 4))))
  # Its one row slides along the caret's line, not just its wrapped piece.
  (put ed :slide (not (shell-footer? h)))
  (put ed :max-height (draft-max-rows model))
  (def band (model :band))
  # Under a docked panel the band may go to nothing: the header stays.
  # The landing screen has no session to head: under a docked panel, or
  # short of the mark's rows, the header's row and its padding go to the
  # band, so the mark keeps room.
  # The slash menu short of rows (on the landing, always) borrows them
  # too (`menu-lent-rows'), and on a footed window the gap and the whole
  # band (tui/composer).
  # A turn running under a panel that leaves the band under 3 rows: the
  # blanks around the header go to it, so the live bar and the newest
  # line keep a place.  So do they to a band that would show under two
  # rows of text in its own rows but reads in theirs: the reply shows,
  # not a column of blanks; and to one that shows more of the newest
  # turn in them (band-reading) -- its reply whole, then its prompt too:
  # a taller window never shows less of it than a shorter one.  A row or
  # two of theirs that would do it counts: the band of all three shows
  # what those rows show and the cut tail of a line over it (the whole
  # reply and its summary under an earlier paragraph's end), never the
  # reply's end with its summary left off.
  # (:band-lent says which, for the frame's column.)
  (def docked (pos? (or (model :panel-height) 0)))
  (def base (band-own-rows model))
  # Two rows to counted-band-rows with both the header's blanks lent to
  # it, a band has no row for the blank beside the live bar.  (One row is
  # the bar's alone.)
  (tighten-band band (and (not (shell-footer? h)) (not docked) (< 1 (+ base 2) counted-band-rows)))
  (def menu (menu-lent-rows model (or (model :dropdown-height) 0)))
  # Footed, a menu that borrows 3 keeps the header: its blanks and the gap are lent.
  (def lent-kind (cond (and (= 3 menu) (shell-footer? h)) :menu-pads
                       (pos? menu) :menu
                       (and (model :landing) docked (shell-footer? h)) :landing
                       # Footed, the landing short of its whole block has the
                       # blanks over and under the composer's box too: the
                       # footer's three rows never cost it a fact row a
                       # window one row shorter shows.
                       (and (model :landing) (not docked) (shell-footer? h) (< (+ base 3) landing-block-rows)) :landing-gaps
                       # The landing draws no header: its rows are the band's
                       # (tui/paint centres the mark in it), so a taller window
                       # never drops the mark or a fact row a shorter one shows.
                       (and (model :landing) (not docked)) :landing
                       # A short window with no row of the band left past the
                       # chrome: the blanks around the header go, so the
                       # header heads the window over the band's one row
                       # rather than a blank row heading it.  With one row
                       # left, the blank over the header goes: the band has
                       # two rows, as a window one row shorter gives it.
                       (and (not (shell-footer? h)) (not docked) (< base 1)) :header-pads
                       # A reply the band cuts takes the fewest of them that
                       # show the most of its rows, then its summary too
                       # (band-reading): a taller window never shows less of
                       # it than a shorter one.  A running turn's takes both:
                       # each new row would move the header up or back.
                       (and (not (shell-footer? h)) (not docked) (not (band-reply-whole? band base)))
                       (if (model :turn-in-flight) :header-pads
                         (let [least (if (= base 1) 1 0)
                               shown (seq [k :range [least 3]] [(band-reply-rows band (+ base k)) (band-reading band (+ base k))])]
                           ([nil :header-pad :header-pads] (+ least (index-of (max ;shown) shown)))))
                       (and (not (shell-footer? h)) (not docked) (= base 1))
                       (if (> (band-reading band 3) (band-reading band 2)) :header-pads :header-pad)
                       # Footed, the footer and the box take three rows more:
                       # a newest reply cut by the band takes the blank or
                       # two that show it whole, and in a band under the six
                       # rows a 13-row window has, both, whole or not.  A
                       # taller band under a running turn takes none: its
                       # reply grows past the size they fit in a moment, and
                       # the header would move up and back.
                       (and (shell-footer? h) (not docked) (not (band-reply-whole? band base)))
                       (case (when (or (< base 6) (not (model :turn-in-flight)))
                               (find |(band-reply-whole? band (+ base $)) [1 2]))
                         1 :header-pad
                         2 :header-pads
                         (when (< base 6) :header-pads))
                       # A whole one takes a blank of theirs, or both, where they
                       # show more of the newest turn (band-reading): a band
                       # of three that shows the reply's last row over its
                       # summary has four, its two rows over it, as a window
                       # a row shorter shows them; a footed one under those
                       # six rows its prompt over the reply.
                       (and (not docked) (or (not (shell-footer? h)) (< base 6))
                            (> (band-reading band (+ base 1)) (band-reading band base))) :header-pad
                       (and (not docked) (or (not (shell-footer? h)) (< base 6))
                            (> (band-reading band (+ base 2)) (band-reading band base))) :header-pads
                       (not (and docked (shell-footer? h))) nil
                       (neg? base) nil
                       (if (model :turn-in-flight) (< base 3)
                         (> (max ;(seq [k :range [1 4]] (band-reading band (+ base k)))) (band-reading band base))) :header))
  (put model :band-lent lent-kind)
  (def lent (cond (= :menu-pads lent-kind) 3 (pos? menu) (dec menu)
                  (= :header-pads lent-kind) 2
                  (= :header-pad lent-kind) 1
                  (= :landing-gaps lent-kind) (if (model :cell-bar-shown) 4 5)
                  lent-kind 3 0))
  (def height (max (if (or docked (= 5 menu)) 0 1) (+ base lent)))
  # Over a docked panel or the slash menu, a band that would show under two
  # rows of text (the tail of a wrapped line between blanks) shows none.
  # Over the menu its rows go blank under the header, which keeps the top
  # (:band-gone, the rows given up, for tui/frame).  So does a band the
  # menu leaves no row of its own: its one row would push the header off.
  (def gone (and (or (and docked (nil? lent-kind)) (pos? menu))
                 (band-fragment? band (if (pos? menu) (min height (+ base lent)) height))))
  (put model :band-gone (when (and gone (pos? menu)) height))
  # A band squeezed by the window alone to such a fragment shows the count
  # of the rows above instead (band-window-pieces): the tail of a wrapped
  # line, alone, reads as the whole reply.  Not while a turn runs: its
  # live lanes are the one sign it is running.
  (put band :fragment (and (not gone) (not (model :landing)) (not (model :turn-in-flight))
                           (empty? (band :tail)) (band-fragment? band height)))
  (put band :height (if gone 0 height))
  (set-band-window-offset band (if (model :follow-bottom) (band-window-max-offset band) (band :top)))
  model)
