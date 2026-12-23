# frame.janet -- the update ladder and the frame: keys, pastes, window
# sizes, the clock and gateway frames folded into the model; the model
# composed into exactly TERM-HEIGHT painted rows.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/frame.lisp (update, transcript-band-rows, compose-frame),
# src/tui/fact-block.lisp's projection (render-state, compose-status-block,
# compose-transcript-viewport, scroll-transcript, pin-transcript-bottom) and
# the gateway fold of src/client/client-update.lisp (lifecycle, the live
# bar's activity verdicts, command results).
#
# The frame is a ui/layout column (docs/ui.md): its rows the pieces' row
# strings, the places the pointer needs read off the arranged elements.
#
# An open dialog (tui/dialog.janet) docks in the composer's place and owns
# the keys after the quit and Ctrl+C chords; a sheet (tui/sheet.janet) is
# painted over the frame by the view.  A long slash answer opens the
# Answer picker.
#
# The pinned prompt band (tui/model.janet) holds the governing prompt at the
# band's top while its answer scrolls, a `↑ N lines above' row under it.
# Narrowed, said here: the found-block pin is not ported; the frame guard's
# repairs are not needed because every row here is painted by
# render-row/pad-frame-row to the width.

(import ../term/message :as msg)
(import ../client)
(import ../config)
(import ../term/terminal)
(import ../term/program)
(import ../util)
(import ../verbs)
(import ./theme)
(import ../ui/layout)
(import ../ui/bar)
(import ../ui/panel)
(import ../ui/hit)
(import ../ui/field)
(import ../ui/text)
(import ../activity)
(import ./editor)
(import ./keys)
(import ./history)
(import ./format)
(import ./model :as m)
(import ./paint)
(import ./account-meter)
(import ./composer)
(import ./composer-lanes :as lanes)
(import ./select)
(import ./images)
(import ./animate)
(import ./connection)
(import ./toast)
(import ./dialog)
(import ./waiting)
(import ./sheet)
(import ./slash)
(import ./questions)
(import ./gateway :as gw)
(import ../shell)
(import ./transcript/ingest :as ig)
(import ./transcript/layout :as lay)
(import ./execs :as tui-execs)
(import ./local-command)
(import ./external-editor)
(import ./prompt-stash)
(import ./exit-guard)

(def seg lay/seg)

# -------------------------------------------------------------- render scope

(defn wall-ms
  "The wall clock in milliseconds a running call's time counts to: MODEL's
  :now-ms when one is pinned (tests), else the realtime clock."
  [model]
  (or (model :now-ms) (math/floor (* 1000 (os/clock :realtime)))))

(defn- log-fault "Have ERR, raised in FIB as MODEL's session was folded or laid out, logged once." [model err fib]
  (program/report-error (or (model :program) @{}) :transcript err fib))

(defn- unfailing
  "Run F, a part of folding one thing the gateway sent into MODEL: what it
  raises is logged and goes no further, so that the rest of the session is
  still folded.  => whether it went through."
  [model f]
  (try (do (f) true) ([err fib] (log-fault model err fib) false)))

(defn- with-scope
  "Bind the layout's render scope from MODEL around F."
  [model f]
  (put lay/scope :detail (model :tool-detail))
  (put lay/scope :expanded (model :expanded-tool-call))
  (put lay/scope :folds (model :folds))
  (put lay/scope :hover-row (model :hover-row))
  (put lay/scope :hover-target (model :hover-target))
  (put lay/scope :image-protocol (images/image-protocol model))
  (put lay/scope :fades (truthy? (model :program)))
  (put lay/scope :on-fault (partial log-fault model))
  (put lay/scope :live-turn (model :turn-in-flight))
  (put lay/scope :now-ms (wall-ms model))
  (f))

# --------------------------------------------------------- the live block

(defn- queued-room
  "The rows the queued prompts may take under the live bar and a retry's
  words (OVER rows): half the band's at most, and never the bar's, the
  one sign a turn runs."
  [model over]
  (def room (m/band-tail-room model))
  (min (div (inc room) 2) (- room over)))

(defn compose-status-block
  "The live block the transcript ends on: a canvas row, the bar, a retry's
  words, the queued prompts.  [lines plains refs facts], empty while
  nothing runs or waits."
  [model width blank-above]
  (def bar (paint/live-status-line model width))
  # As the queued prompts: never the bar's row.
  (def [said said-plains said-facts] (or (paint/retry-reason-rows model width (dec (m/band-tail-room model))) [@[] @[] @[]]))
  (def [queued queued-plains queued-facts]
    (or (paint/pending-input-rows model width (queued-room model (+ (if bar 1 0) (length said)))) [@[] @[] @[]]))
  (def lines @[]) (def plains @[]) (def refs @[]) (def facts @[])
  (def height (model :term-height))
  (def spaced (and (m/shell-footer? height) (not (paint/home-screen? model))))
  (when (or bar (not (empty? queued)))
    (when (and spaced (not blank-above))
      (array/push lines "") (array/push plains "") (array/push refs nil) (array/push facts nil))
    (when bar (array/push lines (bar 0)) (array/push plains (bar 1)) (array/push refs :status) (array/push facts nil))
    (array/concat lines said queued)
    (array/concat plains said-plains queued-plains)
    (array/concat facts said-facts queued-facts)
    (each _ [;said ;queued] (array/push refs :status)))
  [lines plains refs facts])

(defn status-chrome-key
  "What the live block reads this frame; a tick recomposes only when it moved."
  [model]
  # The clock moves the block only while a turn runs: a turn ended keeps
  # its start, and counting on from it repainted the idle screen 7 times
  # a second.
  (def started (and (model :turn-in-flight) (model :turn-started-at)))
  (def elapsed (if started (math/floor (* 1000 (- (os/clock :monotonic) started))) 0))
  [(model :turn-in-flight) (model :stopping) (model :turn-activity)
   (math/floor (/ elapsed theme/status-running-frame-ms))
   ((model :state) :retry-status) ((model :state) :turn-resting-status) (truthy? (paint/turn-asks? model))
   (model :term-width) (model :tool-detail) (m/band-tail-room model)
   # The prompts waiting under the bar: one taken or sent changes the block.
   (string/join (seq [r :in (or ((model :state) :tail-rows) []) :when (= :pending-input (r :kind))]
                  (string (if (r :steer-p) "s" "q") (r :text)))
                "\0")])

(defn- last-blank? [lines]
  (def l (last lines))
  (or (nil? l) (= "" l)))

(defn render-status-frame
  "Recompose only the live block under the cached projection."
  [model]
  (def band (model :band))
  (def width (m/transcript-text-width (model :term-width)))
  (def [lines plains refs facts] (band :given))
  (def [tl tp tr tf] (compose-status-block model width (last-blank? lines)))
  (put model :status-key (status-chrome-key model))
  (m/band-window-set-lines band lines plains refs tl tp tr facts tf)
  (when (model :follow-bottom) (m/band-window-goto-bottom band))
  model)

(defn- block-units
  "The rows of the band's block [FROM, TO) that open a unit of its text, a
  place that stays one at every width: a line's first row (never a row
  its wrap goes on in), a table row's or record's first, a blank.  A
  table's header is not one: a narrow window shows its rows as records,
  without it -- its rows go with the unit before."
  [band from to]
  (def facts (or (band :facts) []))
  (defn opens? [k] (let [f (get facts k)] (not (and f (or (f :continues) (f :follows))))))
  (def starts (filter |(or (= $ from) (opens? $)) (range from to)))
  (seq [[n k] :pairs starts
        :let [next (get starts (inc n))]
        :unless (and (pos? n) next (not (get-in facts [k :headed])) (get-in facts [next :headed]))]
    k))

(defn- unit-key
  "The words the band's row K opens on, its plain row trimmed: what finds
  its unit again once rewrapped."
  [band k]
  (string/trim (string (get (band :plains) k ""))))

(defn- unit-opens-on?
  "Whether the band's row K opens on KEY's words (unit-key): the same row,
  or one wrapped at another width, its words a start of KEY's or theirs
  of its."
  [band k key]
  (def t (unit-key band k))
  (if (or (empty? t) (empty? key))
    (= t key)
    (or (string/has-prefix? t key) (string/has-prefix? key t))))

(defn- block-span
  "[FROM TO]: the rows of the band's block row I is in, its rows sharing
  I's log position."
  [refs i]
  (def pos ((refs i) :log-position))
  (defn same? [k] (and (< -1 k (length refs)) (dictionary? (refs k)) (= pos ((refs k) :log-position))))
  (var from i) (while (same? (dec from)) (-- from))
  (var to i) (while (same? to) (++ to))
  [from to])

(defn apply-transcript-pin
  "Hold the band on the found block MODEL's pin names: its first row at the
  window's top, once the projection holds it (fact-block.lisp's
  APPLY-TRANSCRIPT-PIN).  A scroll, a submit or a switch spends the pin."
  [model]
  (when-let [[sid position unit into was-rows key] (model :transcript-pin)]
    (when (= sid (model :session-id))
      (def band (model :band))
      (def refs (band :refs))
      (when-let [i (find-index |(and (dictionary? $) (not ($ :group)) (number? ($ :log-position))
                                      (>= ($ :log-position) position))
                               refs)]
        # The unit of the block's text that was at the top (block-units),
        # and INTO rows down it: the line that was there, not the block's
        # first, whatever the rewrap did to the rows above it.  Rows shown
        # or hidden above it (a view's thinking) move it: the unit nearest
        # its place that opens on the words KEY opened on is it.  A unit
        # rewrapped (WAS-ROWS rows before) scales INTO to its rows now.
        (def [from to] (block-span refs i))
        (def units (block-units band from to))
        (def at (min (or unit 0) (dec (length units))))
        (def u (or (when key
                     (var best nil)
                     (eachp [n k] units
                       (when (and (unit-opens-on? band k key) (or (nil? best) (< (math/abs (- n at)) (math/abs (- best at)))))
                         (set best n)))
                     best)
                   at))
        (def start (units u))
        (def rows-now (- (get units (inc u) to) start))
        (def into (or into 0))
        (def into (if (and was-rows (pos? was-rows) (not= was-rows rows-now))
                    (math/floor (* into (/ rows-now was-rows)))
                    into))
        # That line is the first row drawn: a pinned prompt over it (one a
        # narrower window pins) moves the offset up by the rows it covers.
        (put model :follow-bottom false)
        (m/band-window-open-on band (+ start (max 0 (min into (dec rows-now))))))))
  model)

(defn transcript-top-position
  "The log position of the first found block at or under the band's top
  row -- the first drawn, under any pinned prompt -- or nil: what a pin
  opens the transcript on again."
  [model]
  (def band (model :band))
  (def refs (band :refs))
  (var found nil)
  (loop [i :range [(m/band-window-content-top band) (length refs)] :until found]
    (def r (refs i))
    (when (and (dictionary? r) (not (r :group)) (number? (r :log-position)))
      (set found (r :log-position))))
  found)

(defn transcript-top-anchor
  "[position unit rows-into unit-rows key] for the band's top row, the
  first drawn under any pinned prompt: the found block at or under it,
  the unit of its text the top is in
  (block-units), how many of that unit's rows are above the top, how many
  it has and the words it opens on (unit-key) -- where a pin opens the
  transcript on again to the line; nil when no block is there."
  [model]
  (def band (model :band))
  (def refs (band :refs))
  (def offset (m/band-window-content-top band))
  (when-let [position (transcript-top-position model)]
    (def r (get refs offset))
    (if (and (dictionary? r) (= position (r :log-position)))
      (let [[from to] (block-span refs offset)
            units (block-units band from to)
            u (dec (count |(<= $ offset) units))]
        [position u (- offset (units u)) (- (get units (inc u) to) (units u)) (unit-key band (units u))])
      [position 0 0])))

(defn hold-transcript-top
  "Scrolled up, pin the line at the band's top so a re-layout (a resize, a
  view switched) keeps it there.  A place already pinned is kept until a
  scroll spends it: a taller window clamps its top to the end, and that
  clamped top taken as the place would lose the reader's line.  The
  anchor held, or nil when following the end or on the landing."
  [model]
  (def pin (model :transcript-pin))
  (def anchor (and (not (model :follow-bottom)) (not (model :landing))
                   (if (and pin (= (model :session-id) (pin 0)))
                     (tuple/slice pin 1)
                     (transcript-top-anchor model))))
  (when anchor (put model :transcript-pin [(model :session-id) ;anchor]))
  anchor)

(defn pin-transcript-position
  "Pin the found block at log POSITION of SESSION-ID to the band's top: the
  sessions search's hit opens the conversation scrolled to it."
  [model session-id position]
  (put model :transcript-pin [session-id position])
  (apply-transcript-pin model))

(def- rewrap-rows
  "The most rows of a session just opened, or at a new width, laid out at
  once: more are laid out in slices, between the keys."
  200)

(var rewrap-slice-seconds "How long the rewrap works in one tick of the frame clock." 0.025)

(var rewrap-first-seconds
  "How long it works at once while a session just opened has nothing to
  show yet, or a key waits for the rows past those it has."
  0.04)

(defn drawn?
  "Whether the band shows MODEL's session as it stands: not so between a
  session's opening, an /undo or a reconnect and its first rows laid out."
  [model]
  (= (model :state) ((model :band) :of)))

(defn- near-place
  "The place in MODEL's session the rows shown first are about, for a
  :rewrap: :at its pin's, or nil for the end, with a window of rows to
  scroll in on each side."
  [model]
  (def h (model :term-height))
  (def [_ position unit] (or (model :transcript-pin) []))
  {:at (when position [position unit]) :before (if position h (* 2 h)) :after (if position (* 2 h) 0) :pieces @{}})

(defn- seek
  "Have R, MODEL's :rewrap, lay out at WIDTH the blocks about NEAR's place
  (near-place's fields) before it goes on with the rest."
  [model r width near]
  (each k [:at :before :after :pieces] (put r k (near k)))
  (defn blocks [] (lay/blocks-near (r :state) width (r :at) (r :before) (r :after) (r :pieces)))
  (put r :near blocks)
  (put r :seeking (fiber/new blocks :yei))
  (when (with-scope model |(util/run-slice (r :seeking) rewrap-first-seconds)) (put r :seeking nil)))

(defn- projected
  "MODEL's line table (layout/transcript-line-table) at WIDTH.  A long
  session is laid out in slices: at a new width it is drawn from drafts till
  all of it is; one just opened shows the rows about its place first.
  :rewrap, {:width :state :drafts :work :then}, WORK the fiber laying
  it out, as MODEL stood when it began (THEN); while a session is opening
  also near-place's fields, :near giving their blocks (layout/blocks-near),
  :seeking the fiber laying those out, till it is through, :above and
  :below what is missing past them.  Till they are laid out the band keeps
  what it showed of the same session, or is empty."
  [model width]
  (def state (model :state))
  (def band (model :band))
  (with-scope model
    (fn []
      (def was (when-let [r (model :rewrap)] (when (= state (r :state)) r)))
      (def kept (when (and was (= width (was :width)) (= (model :tool-detail) (get-in was [:then :tool-detail]))) was))
      (def opening (or (not (drawn? model)) (get was :near)))
      (def r (or kept
                 (when (and (not (state :opening)) (or opening (not= width (band :width)))
                            (> (lay/rows-to-lay state width) rewrap-rows))
                   (def r @{:width width :state state :drafts @{} :then (table/clone model)
                            :work (fiber/new (fn [] (lay/lay-out-blocks state width)) :yei)})
                   (when opening (seek model r width (if (get was :near) was (near-place model))))
                   r)))
      # Followed to its end since: the rows shown are the end's.
      (when (and r (r :near) (r :at) (model :follow-bottom) (nil? (model :transcript-pin)))
        (seek model r width (near-place model)))
      (def near (and r (r :near)))
      (def [blocks above below]
        (cond near (if (r :seeking) [nil (r :above) (r :below)] (near))
              (state :opening) [nil]
              [(lay/project-state state :width width :drafts (get r :drafts))]))
      (put model :rewrap (when (or near (some |($ :draft-of) (or blocks []))) r))
      (when r (put r :above above) (put r :below below))
      (cond blocks (do (put band :of state) (put band :blocks blocks) (put band :near near) (lay/transcript-line-table blocks))
            (and (= (model :session-id) (band :session)) (or (not near) (= width (band :width))))
            (let [[lines plains refs facts] (band :given)] [lines plains refs (band :image-bands) facts])
            (do (put band :of nil) (lay/transcript-line-table []))))))

(defn render-state
  "Project the transcript at the band's text width, stack the live block
  under it (or the landing screen in its place), and hand both to the band."
  [model]
  (composer/note-status-rows model)
  (def width (m/transcript-text-width (model :term-width)))
  (def [lines plains refs bands facts] (projected model width))
  # Whether the landing shows is settled before the geometry: its band has
  # the header's rows (tui/model), a session's does not.
  (put model :landing (and (empty? lines) (paint/home-screen? model)))
  (m/sync-viewport-geometry model)
  (def band (model :band))
  (put band :width width)
  (put band :image-bands bands)
  (put band :more-above (get-in model [:rewrap :above]))
  (put band :more-below (get-in model [:rewrap :below]))
  (when (drawn? model) (put band :session (model :session-id)))
  (var lines lines) (var plains plains) (var refs refs) (var facts facts)
  # The height it was laid out for is kept even when it drew nothing (a
  # band too short for any of it): a panel that shrinks lays it out again.
  (when (model :landing)
    (put model :home-height (band :height))
    (when-let [[hl hp] (paint/home-band-lines model width (band :height))]
      (set lines hl) (set plains hp) (set refs (array/new-filled (length hl) nil)) (set facts @[])
      (put band :image-bands @[])))
  (def [tl tp tr tf] (compose-status-block model width (last-blank? lines)))
  (put model :status-key (status-chrome-key model))
  (put model :transcript-dirty false)
  (put model :home (and (paint/home-screen? model) (not (empty? lines))))
  (m/band-window-set-lines band lines plains refs tl tp tr facts tf)
  # A short window's draft takes the band rows its new text leaves blank
  # (model/draft-max-rows): the geometry is settled again for them.
  (unless (m/shell-footer? (model :term-height)) (m/sync-viewport-geometry model))
  (when (model :follow-bottom) (m/band-window-goto-bottom band))
  (apply-transcript-pin model)
  (when-let [f (and (drawn? model) (model :when-drawn))]
    (put model :when-drawn nil)
    (f model))
  model)

(defn- keeping-place
  "Lay MODEL out again by F, the line at the top of a scrolled band kept
  there.  Rows no block holds yet (a turn's live text): the same share of
  the rows down, as near as the rewrap allows."
  [model f]
  (def band (model :band))
  (def anchor (hold-transcript-top model))
  (def share (and (not anchor) (not (model :follow-bottom)) (not (model :landing))
                  (let [total (length (or (band :refs) []))]
                    (when (pos? total) (/ (m/band-window-offset band) total)))))
  (f)
  (when share
    (m/set-band-window-offset band (math/round (* share (length (or (band :refs) [])))))))

(defn- block-owner [b] (let [row (b :row)] (if (row :group) (first (row :members)) row)))

(defn- stands-at
  "The row the band's block of OWNER opens on, or with END the one past it."
  [band [owner end]]
  (when-let [b (find |(= owner (block-owner $)) (band :blocks))]
    (+ (b :at) (if end (length (b :lines)) 0))))

(defn- rewrap-in-place
  "Project MODEL again under the rows it shows, the rows about them wrapped
  anew, or laid out since: they and the marks on them stay where they are."
  [model]
  (def band (model :band))
  (def top (m/band-window-content-top band))
  # Rows laid out about a place stay as far from where their block opens:
  # the last part of an answer from where it ends, as more of it comes above.
  # A band emptied till they are (a new width) goes by the place pinned then.
  (def mark (when-let [_ (and (drawn? model) (band :near) (not (model :follow-bottom)))
                       b (find |(> (+ ($ :at) (length ($ :lines))) top) (band :blocks))]
              [(block-owner b) (= :end (b :part))]))
  (if mark
    (let [offset (m/band-window-offset band) was (stands-at band mark)]
      (put model :transcript-pin nil)
      (render-state model)
      (m/set-band-window-offset band (+ offset (- (or (stands-at band mark) was) was))))
    (keeping-place model |(render-state model)))
  (select/move-marks model (- (m/band-window-content-top band) top)))

(defn- lay-shown
  "Wrap the drafts' lines the band shows, and a window's worth on each side."
  [model]
  (def band (model :band))
  (defn near []
    (def h (band :height))
    (seq [[start n] :in (filter |(and (indexed? $) (number? (first $))) (m/band-window-pieces band))]
      [(- start h) (+ start n h)]))
  (while (when-let [r (model :rewrap)] (with-scope model |(lay/lay-near ((model :band) :blocks) (near) (r :width))))
    (rewrap-in-place model)))

(defn- lay-more
  "Lay out more of MODEL's session for about SECONDS, and draw it once what
  the band or a scroll waits for is done, then once all is."
  [model seconds]
  (def r (model :rewrap))
  (def seeking (r :seeking))
  (when (with-scope (r :then) |(util/run-slice (or seeking (r :work)) seconds))
    (if seeking (put r :seeking nil) (put model :rewrap nil))
    (rewrap-in-place model)
    true))

(defn- upward? [action] (truthy? (index-of action [:page-up :line-up :home])))

(defn- rows-short
  "The rows scroll ACTION of COUNT goes, where the band does not hold so
  many that way and more are still to come; else nil."
  [model action count]
  (def band (model :band))
  (def up (upward? action))
  (def n (case action :home math/inf (or count (if (index-of action [:page-up :page-down]) (band :height) 1))))
  (def missing (band (if up :more-above :more-below)))
  (def held (if up (- (m/band-window-offset band) (or missing 0))
              (- (band :base-count) (m/band-window-offset band) (band :height))))
  (when (and missing (< held n)) n))

(defn- seek-past
  "Lay out N rows or more past those the band holds, UP or down."
  [model n up]
  (def r (model :rewrap))
  (def held ((model :band) :base-count))
  (seek model r (r :width) (merge {:at (r :at) :before (r :before) :after (r :after) :pieces (r :pieces)}
                                  {(if up :before :after) (+ held (max n held))}))
  (unless (r :seeking) (rewrap-in-place model)))

(defn pin-transcript-bottom "Re-pin the follow and snap to the tail." [model]
  (put model :scrolls-due nil)
  (put model :transcript-pin nil)
  (put model :follow-bottom true)
  # The rows shown are about another place: the end's are laid out first.
  (when ((model :band) :more-below) (render-state model))
  (m/band-window-goto-bottom (model :band))
  model)

(defn scroll-transcript
  "Apply one scroll ACTION (:page-up :page-down :line-up :line-down :home
  :end) and re-pin the follow when the window lands at the bottom.  One
  past the rows laid out so far waits for those there (scroll-due)."
  [model action &opt count]
  (def w (model :band))
  (def up (upward? action))
  (def due (when-let [due (model :scrolls-due)] (when (= up (upward? (get-in due [0 0]))) due)))
  (put model :held-follow nil)
  (when (= action :end) (break (pin-transcript-bottom model)))
  (when-let [n (and (not due) (rows-short model action count))]
    # A session's top is there once all of it is.
    (unless (or (= n math/inf) (get-in model [:rewrap :seeking])) (seek-past model n up)))
  (when (or due (rows-short model action count) (and (get-in model [:rewrap :near]) (not (drawn? model))))
    (put model :scrolls-due [;(or due []) [action count]])
    (break model))
  (put model :scrolls-due nil)
  (put model :transcript-pin nil)
  (case action
    :page-up (m/band-window-page w -1)
    :page-down (m/band-window-page w 1)
    :line-up (m/band-window-scroll w (- (or count 1)))
    :line-down (m/band-window-scroll w (or count 1))
    :home (m/band-window-goto-top w))
  (put model :follow-bottom (m/band-window-at-bottom? w))
  model)

(defn- scroll-due
  "Make the scrolls that waited for rows still to come (:scrolls-due), in
  order, as far as there are rows for them now."
  [model]
  (when-let [due (model :scrolls-due)]
    (put model :scrolls-due nil)
    (each [action count] due (scroll-transcript model action count))
    true))

# ------------------------------------------------------------ the band rows

(defn transcript-band
  "The band as a layout row: each visible row inset 2 columns, padded to
  the text width, then a blank column and the scroll rail."
  [model text-width bg]
  (def w (model :band))
  (def visible (m/band-window-visible w (model :hover-row)))
  (animate/note-band-rows model visible)
  # Scrolled up while a turn runs, its live bar stays pinned on the band's
  # last row: the one sign the turn is running and writing below.
  (when (and (model :turn-in-flight) (>= (w :height) 3) (not (m/band-window-at-bottom? w)))
    (when-let [bar (paint/live-status-line model text-width)]
      (while (< (length visible) (w :height)) (array/push visible ["" "" nil]))
      (put visible (dec (w :height)) [(bar 0) (bar 1) :status])))
  (def hot (or (model :rail-hover) (model :scrollbar-drag)))
  (layout/row {:id :band :height (w :height) :pad [0 0 0 2]}
    (layout/leaf
      @{:width text-width
        :rows (fn [_ _ _]
                (seq [row :range [0 (w :height)]]
                  (def entry (get visible row))
                  (def line (if entry (entry 0) ""))
                  (if (= "" line) (lay/blank-frame-row text-width bg)
                    # Padding measures the painted text, never its plain twin: a
                    # prompt's fill row is wider than its words.
                    (if bg line (lay/pad-frame-row line (theme/text-display-width (lay/plain-frame-row line)) text-width nil)))))})
    (layout/space :width 1)
    # Under a docked panel the panel's own bar is the one that scrolls:
    # the band's goes, so two bars never stand side by side.
    # So does it under a sheet, whose own frame scrolls what it shows.
    (panel/rail {:visible (w :height)
                 :total (if (or (pos? (or (model :panel-height) 0)) (dialog/sheet? (dialog/current model)))
                          (w :height) (+ (w :height) (m/band-window-max-offset w)))
                 :offset (m/band-window-offset w) :thumb (seg :text "▐" :tone (if hot :foreground :muted))})))

# ---------------------------------------------------------------- the frame

# ------------------------------------------------------------ status rows
# Upstream's frame.lisp status rows: the line a cell keeps in every shell's
# frame (organism/status-row), from the last organism.notices payload.  It
# takes the blank between the composer and the footer, so no geometry moves.
# Several cells share the one line, in the order they first spoke.

(defn note-cell-rows
  "Keep the status rows BOARD, an organism.notices payload, carries: every
  row, its session's or not (cell-rows-for filters per frame)."
  [model board]
  (put model :cell-rows
       (seq [r :in (or (get board "rows") [])
             :when (and (dictionary? r) (string? (r "text")) (not (empty? (r "text"))))]
         (def row @{:text (r "text")})
         (each [k f] [[:session-id "session_id"] [:draft "draft"] [:run "run"] [:verb "verb"]]
           (when (string? (r f)) (put row k (r f))))
         row)))

(defn cell-rows-for
  "The status rows MODEL draws: every row without a session, and those of
  the session it shows."
  [model]
  (filter |(let [owner ($ :session-id)] (or (nil? owner) (= owner (model :session-id))))
          (or (model :cell-rows) [])))

(defn cell-row-action
  "The row whose :draft or :run the accept-suggestion key takes while the
  composer is empty and no dialog is open: the first drawn row that has
  one, else nil."
  [model]
  (and (editor/empty-editor? (model :editor))
       (nil? (model :dialog))
       (find |(or ($ :draft) ($ :run)) (cell-rows-for model))))

(defn cell-row-hint-segs
  "The key hint for ROW's action, a filled cap before its verb: the
  accept-suggestion chord, nil while it is unbound."
  [model row]
  (when-let [chord (first (get (model :keymap) :accept-suggestion []))]
    [(lay/seg :text (string " " (string/ascii-lower (keys/key-chord-label chord)) " ") :tone :key-chip)
     (lay/seg :text (string " " (or (row :verb) (if (row :draft) "accept" "run"))) :tone :muted)]))

(defn cell-rows-bar
  "The frame row the status rows stand on, muted and clipped to WIDTH like
  the footer under it, the key hint of the row the accept-suggestion key
  takes on its right while the composer is empty (dropped first when both
  do not fit); nil while none stands."
  [model width]
  (def rows (cell-rows-for model))
  (unless (empty? rows)
    (def action (cell-row-action model))
    (def hint (and action (cell-row-hint-segs model action)))
    (paint/chrome-bar [(lay/seg :text (string/join (map |($ :text) rows) " · ") :tone :muted)]
                      (and hint [hint]) width)))

(defn compose-frame
  "The full frame as exactly TERM-HEIGHT rows, a column (ui/layout): blank,
  header, padding, the band, the gap, the todo tray, the composer (or a
  docked overlay panel), the dropdown, and on 12+ rows the status gap, the
  footer and the final blank.  A short window drops the column's top (the dropdown took
  its rows), never the composer or the footer."
  [model]
  (def width (max 8 (model :term-width)))
  (def height (max 4 (model :term-height)))
  (def bg (lay/canvas-fill-bg))
  (def text-width (m/transcript-text-width width))
  (def header (with-scope model |(paint/header-bar model width)))
  (def overlay (m/top-overlay model))
  (def panel (and overlay (overlay :panel) ((overlay :panel) model width bg)))
  (def footed (m/shell-footer? height))
  (composer/note-status-rows model)
  # A panel docked over the draft (the whole of a cut refusal, read beside
  # the line put back to fix) leaves the composer's rows in view under it.
  (def kept (when (and panel (get (model :dialog) :keeps-draft)) (composer/composer-rows model width height bg)))
  (def panel (if kept [;panel ;kept] panel))
  # The panel stands for the composer's rows, and on a footed window for
  # the box's two pad rows too: a short window's composer has none.
  (put model :panel-height (if panel (max 0 (- (length panel) (if footed 2 0) (m/composer-visible-rows model))) 0))
  # A cell's status rows stand on the row under the composer's box, which
  # the short landing otherwise lends its band (tui/model).
  (def cell-bar (when footed (cell-rows-bar model width)))
  (put model :cell-bar-shown (truthy? cell-bar))
  (def dropdown (or (and (not panel) (composer/dropdown-rows model width bg)) @[]))
  # The todo tray stands over the composer while neither a docked panel
  # nor the dropdown wants the rows, leaving the band four at least.
  (def tray (or (and footed (not panel) (empty? dropdown)
                     (composer/todo-tray-rows model width bg
                                              (- height (m/shell-overhead height (m/composer-visible-rows model)) 4)))
                @[]))
  # The dropdown's rows come off the band too: else the column, full, drops
  # its top -- the header and the conversation above the last line.
  (put model :tray-height (+ (length tray) (length dropdown)))
  (put model :dropdown-height (length dropdown))
  (m/sync-viewport-geometry model)
  # The landing screen is laid out for the band's height: a panel docked
  # since (a dialog opened over it) lays it out again, the mark whole; so
  # does a first prompt since, the header's rows the session's again.
  (when (and (model :landing) (or (not= (model :home-height) ((model :band) :height))
                                  (not (paint/home-screen? model))))
    (render-state model))
  (lay-shown model)
  (def band (transcript-band model text-width bg))
  # Short windows keep the footer too, in the first of their two last rows:
  # without the model's name nothing says the shell is alive.
  (def footer (paint/footer-bar model width :connection-tone (connection/connection-identity-tone (model :target) (model :other-readers))))
  (def status-line (when footed (paint/status-line-bar model width)))
  (def composer-part (or panel (composer/composer-rows model width height bg)))
  (defn blank [] (layout/space :height 1))
  (def composer-block (layout/block composer-part))
  (def tray-block (layout/block tray))
  (def dropdown-block (layout/block dropdown))
  # A panel taller than the room under the header's padding (a tall
  # dialog on a short window) sits right under the header: the column's
  # top would otherwise go, header and all, and its blanks stay.
  (def spare (- height 1 (length (or panel [])) (length tray) (length dropdown) (if footed 3 2)))
  # Under 14 rows the landing's panel reaches the top: no header over it,
  # its row blank where the panel leaves it.
  (def landing-top (and panel (not footed) (paint/home-screen? model)))
  # So is a band with nothing to show over the panel (tui/model).
  (def squeezed (and panel (or (< spare 3) (and (nil? (model :band-lent)) (zero? ((model :band) :height))))
                     (or landing-top (not (paint/home-screen? model)))))
  # Squeezed, the band is gone: a turn running keeps its live bar on the
  # last spare row, the one sign it runs (and that Esc stops it).
  (def live (when (and squeezed (pos? spare) (model :turn-in-flight)) (paint/live-status-line model text-width)))
  (def live-row (when live (layout/row {:height 1 :pad [0 0 0 2]}
                             (layout/leaf @{:width text-width :rows (fn [_ _ _] [(live 0)])}))))
  # Footed, the menu short of rows takes the header's row only when a cell's
  # status rows stand over the footer: else the blank there is lent in its
  # place, and the session's header stays over the menu.
  (def menu-keeps-header (and footed (= :menu (model :band-lent)) (not (model :landing)) (nil? cell-bar)))
  # The band over the menu: a fragment of a line gone (tui/model), its rows
  # are blank under the header, which heads the window as it does with no
  # band lent.  HEADED: the header is over the band already.
  (defn menu-band [headed]
    (if-let [gone (model :band-gone)]
      [header (layout/space :height (if headed gone (max 0 (dec gone))))]
      (if headed [header band] [band])))
  (def screen
    (layout/column {:keep :end}
      ;(cond squeezed [(if landing-top (blank) header) ;(seq [_ :range [0 (- (max 0 spare) (if live 1 0))]] (blank)) ;(if live [live-row] [])]
             # The landing under a panel or the menu: the band has the header's rows (tui/model).
             (= :landing (model :band-lent)) [band (blank)]
             # Footed and short, its gap too, and the blank under the box.
             (= :landing-gaps (model :band-lent)) [band]
             # The menu short of rows: footed, the gap under the band is its too.
             # Short, the band's rows given up under the header are blank down
             # to the composer; a window one row short of them keeps the
             # header and drops the blank, never the header over a blank.
             (= :menu (model :band-lent))
             (cond menu-keeps-header (menu-band true)
                   footed (menu-band false)
                   (model :band-gone)
                   [header (layout/space :height (max 0 (min (model :band-gone)
                                                             (- height 3 (length tray) (length composer-part) (length dropdown)))))]
                   [band (blank)])
             # Footed, a menu a few rows short has the header's blanks and the gap: the header stays.
             (= :menu-pads (model :band-lent)) (menu-band true)
             # A turn running under a panel, or a band too short to read: the
             # header's blanks are the band's (tui/model).
             (and panel footed (= :header (model :band-lent))) [header band]
             # Short, the header's blanks given up: the header over the band.
             (= :header-pads (model :band-lent)) [header band (blank)]
             # One row short of them, the blank over the header.
             (= :header-pad (model :band-lent)) [header (blank) band (blank)]
             [(blank) header (blank) band (blank)])
      tray-block
      composer-block
      dropdown-block
      ;(cond menu-keeps-header [footer status-line]
             (and footed (= :landing-gaps (model :band-lent)) (nil? cell-bar)) [footer status-line]
             footed [(or cell-bar (blank)) footer status-line]
             [footer (blank)])))
  (def rows (layout/strings screen width height :pen (lay/pen bg)))
  (def composer-y ((composer-block :rect) 1))
  # The menu's first row, for the pointer (tui/mouse): none without one.
  (put model :dropdown-y (unless (empty? dropdown) ((dropdown-block :rect) 1)))
  # The band's first row, for the pointer, the selection and the light
  # (m/band-top): a squeezed band is not in the column.
  (put model :band-y (when-let [r (band :rect)] (r 1)))
  (put model :footer-links (when footer (bar/spans (footer :bar) :link)))
  # The composer's key hints (its view toggle), on the row they are drawn.
  (let [[row links] (if panel [nil nil] (or (model :composer-links) [nil nil]))]
    (put model :composer-links-y (and row (+ composer-y row)))
    (put model :composer-key-links links))
  # The row a cut composer status ends on reads it whole (tui/mouse).
  (put model :composer-more-y (when-let [row (and (not panel) (model :composer-more-row))] (+ composer-y row)))
  # The header's usage lane opens /context (tui/mouse).
  (put model :header-links (when (header :bar) (bar/spans (header :bar) :link)))
  (put model :header-y (when (header :bar) ((header :rect) 1)))
  (put model :status-line-links (when status-line (bar/spans (status-line :bar) :link)))
  (put model :status-line-y (when status-line ((status-line :rect) 1)))
  # The footer's row, for its click targets (tui/mouse).
  (put model :footer-y (when footer ((footer :rect) 1)))
  # The tray's heading row folds and unfolds it (tui/mouse).
  (put model :tray-hits (let [hits (hit/regions)]
                          (unless (empty? tray) (hit/add hits ((tray-block :rect) 1) 0 width :toggle-todo-tray))
                          hits))
  # The pointer's place in the draft (tui/mouse.janet): none under a panel.
  (def origin-row (+ composer-y (or (model :composer-draft-row) 0)))
  (def origin-col (+ (m/composer-left-margin height) (m/composer-text-indent height)))
  (put model :composer-origin (unless panel [origin-row origin-col]))
  # A docked panel's caret is placed from its top: this frame's.
  (put model :panel-top (when panel composer-y))
  (put model :parked-cursor
       (cond
         # The keyboard selection parks the cursor on its cell.
         (and (model :select) (not panel)) (select/select-cursor-cell model)
         panel
         (and (overlay :cursor) ((overlay :cursor) model))
         (when-let [[x y] (editor/cursor-screen-position (model :editor))]
           (when (< y (m/composer-visible-rows model))
             (let [r (+ origin-row y) c (+ origin-col x)]
               (when (< r height) [(min c (dec width)) r]))))))
  (sheet/settle-sheet model width height)
  (def rows (if (and overlay (overlay :frame)) ((overlay :frame) model rows width height) rows))
  (put model :frame-rows rows)
  rows)

# ---------------------------------------------------------------- submitting

(defn queued-prompt-rows
  "The prompts queued behind the running turn (Tab's), oldest first: a
  steer joins the running turn and is not among them."
  [model]
  (filter |(and (= :pending-input ($ :kind)) (not ($ :steer-p)) ($ :prompt-id))
          (or (get-in model [:state :tail-rows]) [])))

(defn- draft-beside-returned
  "[TEXTS SAID]: the composer's draft as the texts joined to the prompts a
  stop gives back (one, or none), and what the status adds.  A command line
  there (a refused `/undo' kept to send again) is no words for the model:
  joined to a prompt it would be sent as part of it.  It goes, kept for Up
  as a cleared draft is, and SAID (` · /undo was not run') names it."
  [model]
  (def draft (editor/value (model :editor)))
  (def [name _ typed] (or (slash/parse-slash-input draft) [nil]))
  (cond (empty? draft) [[] ""]
        name
        (do (history/note-cleared-draft model draft)
          [[] (string " · /" typed " was not run")])
        [[draft] ""]))

(defn- take-back-queued
  "Withdraw ROWS (queued prompts) from the gateway's queue and put their
  text back into the composer, ahead of any draft there
  (draft-beside-returned).  The withdraw commands, as a function the cmd
  runs."
  [model rows]
  (def [draft not-run] (draft-beside-returned model))
  (each r rows (ig/clear-pending-input (model :state) (r :prompt-id) nil))
  (history/replace-composer-text
    model (string/join [;(map |(slash/escaped-text (string ($ :text))) rows) ;draft] "\n\n"))
  (def n (length rows))
  (composer/show-status model (string (util/plural n "queued prompt") " back in the composer: Enter sends" not-run)
                        :held true)
  # The steers the stop leaves untaken join this sentence (give-back-steers).
  (merge-into (model :composer-status) {:queued n :not-run not-run})
  (def lane (model :client))
  (def sid (m/session-id model))
  (def ids (map |($ :prompt-id) rows))
  (fn [] (when lane (each id ids (gw/send-command lane {"type" "withdraw_prompt" "session_id" sid "prompt_id" id}))) nil))

(var stop-patience
  "How long a stop waits for the gateway's word: the seconds before the
  call that may be holding it is stopped by a signal, those before the
  status says that nothing answers, and those the gateway is given to say
  it serves."
  [2 1 1])

(defn- see-stop-answered
  "Wait for the gateway of LANE to answer the stop asked of TURN.  One that
  serves others meanwhile will come to it, and is waited for.  One that
  reads nothing runs a call that never yields: that call is stopped
  (client/free-loop), and where even that brings no answer, => how to get
  out, in words."
  [model lane turn]
  (def [first-wait then-wait probe-wait] stop-patience)
  (defn waiting? []
    (and (= :asked (model :stopping)) (= turn (model :turn-in-flight)) (= lane (model :client)) (not (lane :closed))))
  (defn serving? []
    (truthy? (try (ev/with-deadline probe-wait (client/http-get (client/owner-port (lane :store-path)) "/healthz"))
               ([_] nil))))
  (ev/sleep first-wait)
  (while (and (waiting?) (serving?)) (ev/sleep first-wait))
  (when (waiting?)
    (def pid (client/free-loop (lane :store-path)))
    (ev/sleep then-wait)
    (when (and (waiting?) (not (serving?)) (waiting?))
      (string "The running call does not answer the stop"
              (if pid (string ": end process " pid " to stop it, and nodecode starts again by itself") "")))))

(defn interrupt-turn
  "Ask the gateway to stop the running turn; nil when none runs.  The
  prompts queued behind it come back to the composer, withdrawn first, so
  a stop stops them too.  :stopping is :asked until the gateway answers,
  then :answered until the turn ends.  A prompt sent whose turn has not
  begun is stopped as it begins (:stop-as-begun, in fold-frame)."
  [model]
  (when (and (nil? (model :turn-in-flight)) (model :pending-command-id))
    (put model :stop-as-begun (model :pending-command-id))
    (composer/show-status model "Stops as soon as the gateway takes the prompt"))
  (when-let [turn (model :turn-in-flight)]
    (unless (model :stopping)
      (put model :stopping :asked)
      (def lane (model :client))
      (def sid (m/session-id model))
      (def queued (queued-prompt-rows model))
      (def withdraw (when (not (empty? queued)) (take-back-queued model queued)))
      (fn []
        (when withdraw (withdraw))
        (when lane
          (gw/cancel-turn lane turn sid)
          # Watched off the worker: what is sent next is not held behind it.
          (when (lane :store-path)
            (dialog/off-loop model (fn [] (see-stop-answered model lane turn))
                             (fn [model said] (when (string? said) (composer/show-status model said :error-p true)) nil))))
        nil))))

(var slash-dispatch
  "(fn [model line] -> [model cmd]): the catalog's dispatch, set by
  tui/commands."
  nil)

(defn run-slash
  "Dispatch a typed slash LINE: a `slash-commands` entry (the extension
  point), else the catalog's dispatch (tui/commands), else the fallback
  (the line shell's handlers).  [model cmd]."
  [model line]
  (def [name args] (or (slash/parse-slash-input line) [nil ""]))
  (waiting/typed
    model line
    (fn []
      (cond (or (nil? name) (empty? name)) [model nil]
            (m/slash-commands name) (or ((m/slash-commands name) model args) [model nil])
            slash-dispatch (or (slash-dispatch model line) [model nil])
            m/slash-fallback (m/slash-fallback model line)
            (do (composer/show-status model (slash/unknown-text name) :error-p true) [model nil])))))

(defn take-cell-row
  "Do what ROW, a status row with an action, says: put its :draft in the
  composer (pictured as a paste is), or run its :run line as if typed.
  => the command to run after the update, or nil."
  [model row]
  (if-let [draft (row :draft)]
    (do (editor/insert (model :editor) (keys/pictured-text draft))
      (history/reset-history-navigation model)
      nil)
    ((run-slash model (row :run)) 1)))

(defn- begun-command
  "The entry NAME, no command's whole name, begins alone (slash/begun-entry):
  the command a line of a name's first letters runs, words or a blank
  after it or not."
  [name]
  (unless (or (m/slash-commands name) (slash/known-name? name)) (slash/begun-entry name)))

(defn- command-after-kept-line
  "The command typed onto the line a refusal or a usage answer put back
  (composer/refuse-line), the next command as a user types it: `/status'
  after `/themes zzz', never `zzz/status' for /themes to look up; its
  first letters too (`/sta').  Typed on with no blank after a path (the
  kept command takes one, or its last word holds a /), it is the path's
  next folder: `/import ./nowhere/agents' reads that folder, not /agents.
  Else nil."
  [model text]
  (when-let [kept (model :kept-line)]
    (when (string/has-prefix? kept text)
      (def rest (string/slice text (length kept)))
      (def tail (string/triml rest))
      (def glued (and (= rest tail) (not (string/has-suffix? " " kept))))
      (def [kept-name kept-args] (or (slash/parse-slash-input kept) [nil ""]))
      (def path (or (slash/takes-path? (slash/find-command kept-name))
                    (string/find "/" (last (string/split " " (string/trim kept-args))))))
      (when-let [[name] (slash/parse-slash-input tail)]
        (when (and (not (and glued path))
                   (or (m/slash-commands name) (slash/known-name? name) (begun-command name)))
          tail)))))

(defn submit
  "Send the composer's text: a slash line to its command, a prompt to the
  running turn as a steer (or queued with QUEUE, or behind a turn that is
  being stopped, which would never answer it), else as a new turn.  On the
  way to another session (tui/prompt-stash) the line waits for it.
  [model cmd]."
  [model &named queue]
  (def ed (model :editor))
  (def after-kept (command-after-kept-line model (editor/value ed)))
  (put model :kept-line nil)
  (when after-kept (history/replace-composer-text model after-kept))
  (def text (editor/value ed))
  (cond
    # A setup reading lines (/gateway setup) takes the line as its reply.
    (model :line-reader)
    (do (editor/reset ed)
      (composer/show-status model nil)
      [model (let [ch (model :line-reader)
                   reply (string/trim (composer/expand-composer-pastes model text))]
               (fn [] (ev/give ch reply) nil))])
    (util/blank? text) [model nil]
    # The `//' escape with nothing after it sends nothing: a slip, kept to fix.
    (= "//" (string/trim text))
    (do (composer/show-status model "Nothing after //: type the text to send after it" :error-p true)
      [model nil])
    # A line naming a choice of the oldest open question answers it.
    (when-let [q (questions/oldest model)] (shell/question-choice q text))
    (let [q (questions/oldest model)]
      # Said first where it cannot be sent, the line kept.
      (when (questions/connected? model)
        (editor/reset ed)
        (questions/send-answer model q (shell/question-choice q text)))
      [model nil])
    # A session is on its way: the line is meant for it, not for the one
    # still in view.  /exit alone needs none.
    (and (model :move) (not (model :disconnected))
         (not= "exit" (get (slash/find-command (get (slash/parse-slash-input text) 0 "")) :name))
         (prompt-stash/hold-line model queue))
    [model nil]
    # `!' runs the rest here, on this shell's machine, and nothing goes to
    # the session (tui/local-command.janet).
    (local-command/draft-local-command text)
    (let [line (composer/expand-composer-pastes model text)]
      (put model :submitted line)
      [model (local-command/run-local-command model line)])
    # A slash line nobody answers to, and no dropdown row under it: said,
    # the line kept to fix.
    (let [[name] (or (slash/parse-slash-input text) [nil])
          pick (composer/selected-suggestion model)]
      # `/ words', a blank after the slash, names no command either.
      (and slash-dispatch name (not (and pick (= :slash (pick :source))))
           (not (m/slash-commands name)) (not (slash/known-name? name)) (not (begun-command name))))
    # Named as typed (/HELP/), its case kept.
    (let [[_ _ typed] (slash/parse-slash-input text)]
      (composer/show-status model (slash/unknown-text typed :escape true) :error-p true)
      # Kept as a refused command's line is: the next command typed onto it runs alone.
      (put model :kept-line text)
      [model nil])
    # The first letters of several commands (/snap: /snapshot and
    # /snapshots), the menu's highlight where it opened: Enter completes the
    # top row's name, as Tab does, and runs nothing it was not asked to.
    # Moved onto a row, Enter runs that row.
    (let [rows (composer/composer-suggestions model)
          pick (composer/selected-suggestion model)
          [name] (or (slash/parse-slash-input text) [nil])]
      (and pick (= :slash (pick :source)) (< 1 (length (distinct (map |($ :entry) rows))))
           (zero? (% (or (model :suggestion-selection) 0) (length rows)))
           (not (m/slash-commands name)) (not (slash/known-name? name))))
    (do (composer/accept-suggestion model) [model nil])
    # A command picked from the menu that runs only with words (/btw
    # QUESTION), and none typed: put in the composer, its usage ghosted, for
    # them to be typed, as Tab and /help's Enter put it.
    (let [pick (composer/selected-suggestion model)
          [name args] (or (slash/parse-slash-input text) [nil])]
      (and pick (= :slash (pick :source)) (not (slash/find-command name))
           (util/blank? args) (slash/words-required? (pick :entry))))
    (do (composer/accept-suggestion model) [model nil])
    (slash/parse-slash-input text)
    (let [pick (composer/selected-suggestion model)
          [name args] (or (slash/parse-slash-input text) [nil])
          picked (and pick (= :slash (pick :source)) (not (slash/find-command name)))
          # A name begun alone, a blank or words after it (/stat x): that
          # command's, as the menu's one row runs it without them, by the
          # name or alias the letters began (/eff x runs as /effort x).
          begun (unless picked (begun-command name))
          text (cond picked (pick :text)
                     begun (string "/" (slash/begun-name begun name) (if (empty? args) "" (string " " args)))
                     text)
          # What was pasted runs with the line; a refusal puts its marker
          # back (composer/refuse-line), so its paste is kept.
          line (composer/expand-composer-pastes model text)]
      (put model :submitted line)
      (history/note-submitted-prompt model line)
      (editor/reset ed)
      (composer/show-status model nil)
      (run-slash model (string/trim line)))
    # Nothing carries a prompt while the organism is away: kept, and said.
    (model :disconnected)
    (do (composer/show-status model "Not connected: your prompt is kept; send it once reconnected" :error-p true)
      (put (model :composer-status) :outage true)
      [model nil])
    (let [text-out (composer/expand-composer-pastes model (slash/prompt-text text))
          content (composer/composer-content model text-out)
          lane (model :client)
          # Named now: the command runs later, when the lane may be another session's.
          sid (m/session-id model)
          running (model :turn-in-flight)
          draft (prompt-stash/take-draft model)
          id (util/random-id "c-" 10)]
      # History keeps the words sent, pastes in: a marker outlives its paste;
      # a `//' escape too, so a recalled line goes as the prompt it was.
      (history/note-submitted-prompt model (slash/escaped-text text-out))
      (put model :submitted (slash/escaped-text text-out))
      (composer/show-status model nil)
      (pin-transcript-bottom model)
      (if (and running (not queue) (not (model :stopping)))
        (do
          # Seen at once under the live bar until a round takes it.
          (ig/ingest-pending-input-fact (model :state) text-out :prompt-id id :steer true :draft draft)
          (render-state model)
        [model (fn [] (when lane (gw/send-command lane {"type" "steer_turn" "command_id" id "session_id" sid
                                                         "request" (merge {"prompt" text-out "expected_turn_id" running}
                                                                          (if content {"content" content} {}))})) nil)])
        (do (if running
              # Queued behind the running turn: shown under the bar until it starts.
              (ig/ingest-pending-input-fact (model :state) text-out :prompt-id id :draft draft)
              (do
                # A fork is named by its own first prompt, as the sessions list names it.
                (when (m/named-by-parent? model)
                  (put model :session-label (util/first-line (string/trim text-out))))
                (ig/ingest-submitted-prompt (model :state) text-out :prompt-id id :draft draft)
                # The fork standing by is kept by this prompt: /fork, /export
                # and the lists treat it as any session from here on.
                (m/keep-unsent-fork model)
                (put model :pending-command-id id)
                (waiting/prompt-sent model id)))
          (render-state model)
          [model (fn [] (when lane (gw/send-command lane {"type" "start_turn" "command_id" id "session_id" sid
                                                           "request" (merge {"prompt" text-out
                                                                             "sigils" (lanes/composer-sigils-json model)}
                                                                            (if content {"content" content} {}))})) nil)])))))

(defn send-launch-prompt
  "The launch's first prompt, once MODEL's session stands replayed: sent
  as if typed (submit), carrying its staged images.  Spent the first time
  it is decided, sent or not: not sent, and said, when the organism refused
  the launch's model (the prompt waits in the composer while a pick is
  made) or a turn already runs on a resumed session; not sent, silently,
  when the operator edited the composer -- the prompt is theirs now -- or
  the shell moved to another session first.  => the command to run, or nil."
  [model]
  (var cmd nil)
  (when-let [why (model :launch-refusal)]
    (put model :launch-refusal nil)
    (composer/show-status model (string "The launch's model was refused: " (string/trimr (string why) ". ")
                                        ". Nothing ran: /models picks another"
                                        (if (model :launch-prompt) ", and the prompt waits in the composer" ""))
                          :error-p true)
    (put model :launch-prompt nil))
  (when-let [launch (model :launch-prompt)]
    (put model :launch-prompt nil)
    (cond
      (not= (launch :session-id) (model :session-id)) nil
      (not= (editor/value (model :editor)) (launch :composer)) nil
      (m/turn-under-way? model)
      (composer/show-status model "A turn is running: the prompt waits in the composer (Enter steers it, Tab queues it)")
      (set cmd ((submit model) 1))))
  cmd)

(defn- send-held
  "The session the shell moved to stands replayed: the lines Enter held on
  the way go to it in order, as if typed now, and a draft typed after them
  stays; on the way out of the one replayed they wait on.  => the commands
  to run."
  [model]
  (def cmds @[])
  (when-let [held (prompt-stash/release-move model)]
    (def draft (prompt-stash/take-draft model))
    # A line refused comes back to the composer; one more to go, or a draft
    # after it, sends it to the history (Up).
    (defn clear-refused []
      (when-let [refused (prompt-stash/take-draft model)] (history/note-cleared-draft model (refused :text))))
    (each line held
      (clear-refused)
      (prompt-stash/put-draft model line)
      (put model :suggestion-selection (line :picked))
      (when-let [cmd ((submit model :queue (line :queue)) 1)] (array/push cmds cmd)))
    (when draft
      (clear-refused)
      (prompt-stash/put-draft model draft)))
  cmds)

(defn- note-unconfirmed
  "Keep the prompts of MODEL's session SID no turn is known to have taken
  (ingest's unconfirmed-prompts) past the state that shows them: the
  session is left, or the connection gone."
  [model sid]
  (unless (model :unconfirmed) (put model :unconfirmed @{}))
  (def rows (ig/unconfirmed-prompts (model :state)))
  (when (and sid (not (empty? rows)))
    (def kept (or (get (model :unconfirmed) sid) @{:prompts @[]}))
    (array/concat (kept :prompts)
                  (seq [r :in rows :unless (find |(= (r :prompt-id) ($ :id)) (kept :prompts))]
                    {:id (r :prompt-id)
                     :draft (or (r :draft)
                                (let [text (slash/escaped-text (string (r :text)))]
                                  @{:text text :row 0 :col 0 :pastes @[] :images @[]}))}))
    (put (model :unconfirmed) sid kept)))

(defn- doubt-unconfirmed
  "What was sent and not confirmed (note-unconfirmed), in session SID or in
  any, may never have been taken: its session's next replay says which."
  [model &opt sid]
  (eachp [id kept] (or (model :unconfirmed) @{})
    (when (or (nil? sid) (= sid id)) (put kept :doubted true))))

(defn- settle-unconfirmed
  "SID's replay is in, PENDING the prompts that wait there still: what was
  sent before the connection was lost and is in neither goes back to the
  composer, and the status says so."
  [model sid pending]
  (when-let [kept (get-in model [:unconfirmed sid])]
    (put (model :unconfirmed) sid nil)
    (def lost @[])
    (each p (kept :prompts)
      (def row (ig/find-transcript-row |(= (p :id) ($ :prompt-id)) (model :state)))
      (cond
        # Waiting there still: what the composer held stays with its row.
        (find |(= (p :id) ($ "prompt_id")) pending) (when row (put row :draft (p :draft)))
        (and (kept :doubted) (nil? row)) (array/push lost p)))
    (unless (empty? lost)
      (prompt-stash/say-given-back model "Not sent before the connection was lost"
                                   (prompt-stash/give-back model (map |($ :draft) lost))))))

(defn- restore-sent
  "The rows of the prompts sent while MODEL's replay was on its way
  (:sent-since) stand under it, each until its own fact comes."
  [model]
  (each row (or (model :sent-since) [])
    (if-let [replayed (ig/find-transcript-row |(= (row :prompt-id) ($ :prompt-id)) (model :state))]
      (put replayed :draft (row :draft))
      (array/push (get-in model [:state :tail-rows]) row)))
  (put model :sent-since nil))

(defn toggle-tool-detail "Developer or Standard: NEXT, by default the other." [model &opt next]
  (def was (or (model :tool-detail) :standard))
  (def next (or next (if (= :developer was) :standard :developer)))
  # Scrolled back, the line at the top stays there: the turns below it
  # are taller in one view than the other.
  (hold-transcript-top model)
  (put model :tool-detail next)
  # The view's name is the news: on a row too short for the sentence it
  # stands alone, `Developer view'.
  (def view (string (if (= next :developer) "Developer" "Standard") " view"))
  (composer/show-status model |(composer/titled-status $ (if (= next was) "Already in " "Switched to ") view "" view))
  next)

# ------------------------------------------------------ the gateway fold

(defn- event-start-monotonic
  "The monotonic second an event that occurred at OCCURRED-AT (ISO) stands
  for, so a resumed turn's clock counts from its real start."
  [occurred-at]
  (def now (os/clock :monotonic))
  (def ms (and occurred-at (try (format/iso-8601-ms occurred-at) ([_] nil))))
  (if ms (- now (max 0 (/ (- (* 1000 (os/clock :realtime)) ms) 1000))) now))

(defn notify-on-turn-end
  "How a turn that ends while the terminal is unfocused calls the person
  back (`tui.notify_on_turn_end'): \"bell\" (the default), \"notification\"
  (an OSC 9 desktop notification) or \"off\"."
  []
  (def v (try (config/get-in ["tui" "notify_on_turn_end"]) ([_] nil)))
  (if (index-of v ["bell" "notification" "off"]) v "bell"))

(defn attention-command
  "The command that raises the terminal's attention for a turn that ended
  OUTCOME (\"finished\" or \"failed\"), or nil when that is off."
  [model outcome]
  (case (notify-on-turn-end)
    "off" nil
    "notification"
    (let [title (paint/session-display-title model nil)
          said (if title (string "nodecode · " title ": turn " outcome) (string "nodecode: turn " outcome))
          text (string/replace-all "\e" "" (string/replace-all "\a" "" said))]
      (msg/terminal-io-cmd (fn [out] (buffer/push out "\e]9;" text "\e\\"))))
    (msg/terminal-io-cmd (fn [out] (buffer/push out "\a")))))

(defn note-session-cwd
  "Hold DIR as the folder MODEL's session works in (:session-cwd), when it
  names one."
  [model dir]
  (when (and (string? dir) (pos? (length dir))) (put model :session-cwd dir))
  model)

(defn- give-back-steers
  "A turn ended before it took the lines typed into it as it ran (TEXTS):
  they go back into the composer, as /undo gives them back, after any
  draft there (a blank line between, as queued prompts taken back are
  joined; draft-beside-returned), and the status says they were not sent.
  The queued prompts a stop has just put back are named in the same
  sentence, not replaced, and the lines go ahead of them: they were typed
  for the stopped turn, before the prompts queued behind it, and read as
  part of it.  Under a command being typed they go to the history."
  [model texts]
  (def ed (model :editor))
  (def s (or (composer/active-status model) {}))
  (def queued (s :queued))
  (def one (= 1 (length texts)))
  (def lines (slash/escaped-text (string/join texts "\n")))
  (def lead (string (if one "What you added as it ran was" "The lines you added as it ran were") " not sent"))
  (when (and ed (not queued) (prompt-stash/typing-command? model))
    (prompt-stash/say-given-back model lead (prompt-stash/give-back model [@{:text lines :pastes []}]))
    (break))
  (def [draft not-run] (if ed (draft-beside-returned model) [[] ""]))
  (when ed
    (history/replace-composer-text
      model (string/join (if queued [lines ;draft] [;draft lines]) "\n\n")))
  (composer/show-status model (if queued
                                (string (util/plural queued "queued prompt")
                                        " and what you added as it ran are back in the composer: Enter sends" (or (s :not-run) ""))
                                (string lead ": " (if one "it is back in the composer" "they are back in the composer") not-run))
                        :held true :wrap true))

(defn- refresh-open-panel
  "A turn has ended, the head has moved (another shell's /undo), or the
  gateway is back: the dialog open over it that
  reads what a turn changes (/context's figures, /tree's turns), or a read
  that failed (/models), reads them again, in place."
  [model]
  (when-let [d (dialog/current model)] (when (d :refresh) (unfailing model |((d :refresh) model)))))

(defn- say-back
  "The gateway is back: what was refused while it was away, said in the
  composer, on the open dialog or under its field, no longer waits for that."
  [model]
  (def d (or (dialog/current model) @{}))
  (each [at key] [[(or (composer/active-status model) @{}) :text] [d :subtitle] [d :input-context]]
    (when-let [text (gw/back-now (at key))] (put at key text)))
  (when-let [[text & more] (d :flash) now (gw/back-now text)] (put d :flash [now ;more])))

(defn- say-outage
  "Say TEXT, how the outage goes.  A refusal nobody has read yet stands
  behind it (:over), to be given back once the gateway is."
  [model text &opt error-p]
  (def was (or (composer/active-status model) {}))
  (def refusal (if (was :outage) (was :over) (when (was :error-p) was)))
  (composer/show-status model text :error-p error-p :stays (truthy? refusal))
  (merge-into (model :composer-status) {:outage true :over refusal}))

(defn- drop-rewound-note "Take note-rewound-start's line off MODEL's transcript." [model]
  (ig/remove-transcript-rows (model :state) |(get-in $ [:metadata "rewound"])))

(defn- take-back-prompt
  "The prompt sent as the command ID was not taken: its row goes, and what
  the composer held goes back there, ahead of a draft.  The caller says why, and then,
  where it could not go there, where it is (prompt-stash/say-not-run)."
  [model id]
  (def draft (get (ig/find-transcript-row |(= id ($ :prompt-id)) (model :state)) :draft))
  (when (= id (model :pending-command-id)) (put model :pending-command-id nil))
  (ig/drop-submitted-prompt (model :state) id)
  (ig/clear-pending-input (model :state) id nil)
  (when draft (prompt-stash/give-back-to-name model [draft])))

(defn- follow-turn
  "What EVENT, of KIND, says of MODEL's turn TURN-ID, begun by the command
  ID: the bar's activity, and what the person is told of its end."
  [model event kind turn-id id]
  (case kind
    "turn.started"
    (do (put model :turn-in-flight (or turn-id true))
      (put model :begun-by id)
      (put model :stopping nil)
      (put model :pending-command-id nil)
      (put model :turn-started-at (event-start-monotonic (get-in event ["metadata" "occurred_at"])))
      # Gone on from its start, the session has no rewind to go forward from.
      (when (model :rewound-to-start)
        (put model :rewound-to-start nil)
        (drop-rewound-note model))
      (put model :turn-activity nil))
    "turn.tool_result" (when (model :turn-in-flight) (paint/note-turn-activity model "waiting" :wait))
    "turn.tool_call_started"
    (when (model :turn-in-flight)
      (def [verb family] (activity/tool-activity-verb (get-in event ["payload" "tool-name"])
                                                      (get-in event ["payload" "arguments"])))
      (paint/note-turn-activity model verb family))
    "turn.completed"
    (do (when (and (model :turn-in-flight) (not (model :replaying)))
          # Done, but its reply cut short or empty, or not with what it put
          # in the background: say so.
          (def ended (or (get-in model [:state :reply-short]) "Completed"))
          (def running (tui-execs/background-count (model :state)))
          # A bare "Completed" is no news over a failure said as the turn ran.
          (unless (and (= "Completed" ended) (zero? running) (get (composer/active-status model) :error-p))
            (composer/show-status model (if (pos? running)
                                          (string ended " · " (util/plural running "exec")
                                                  " still running in the background")
                                          ended)
                                  :ambient true :wrap true))
          (when (model :unfocused) (put model :attention "finished"))
          # A turn may have spent the account's requests or credit.
          (account-meter/refresh model)
          (refresh-open-panel model)))
    "turn.failed" (do (when (and (model :turn-in-flight) (not (model :replaying)))
                        (when (model :unfocused) (put model :attention "failed"))
                        (account-meter/refresh model)
                        (refresh-open-panel model)))
    "turn.cancelled" (do (when (and (model :turn-in-flight) (not (model :replaying)))
                           (exit-guard/note-stopped! model)
                           (refresh-open-panel model)))
    # The session's folder, the paths its calls name resolve against
    # (/changes): its birth's, then each move-sessions'.
    "session.created" (note-session-cwd model (get-in event ["payload" "cwd"]))
    "session.moved" (note-session-cwd model (get-in event ["payload" "cwd"]))))

(defn fold-event
  "Fold one stored EVENT into the model: the transcript reducers, then the
  turn's lifecycle and the bar's activity.  An event the reducers cannot
  fold is left out, a line in its place; the turn still begins or ends by it."
  [model event]
  (def kind (event "type"))
  (def turn-id (get-in event ["metadata" "turn_id"]))
  # What was typed into the turn and not yet taken: its end drops the rows.
  (def ends (index-of kind ["turn.completed" "turn.failed" "turn.cancelled"]))
  (def untaken (when (and ends (model :turn-in-flight) (not (model :replaying)))
                 (seq [r :in (or ((model :state) :tail-rows) [])
                       :when (and (= :pending-input (r :kind)) (r :steer-p)
                                  (not (empty? (string/trim (string (or (r :text) ""))))))]
                   (string (r :text)))))
  # A turn that failed before the log held its prompt never began: the prompt
  # is given back, not left on the screen as if it had been sent.
  (def id (get-in event ["metadata" "command_id"]))
  (if (and (= "turn.failed" kind) id (not (model :replaying))
           (find |(= id ($ :prompt-id)) (ig/unconfirmed-prompts (model :state))))
    (do (take-back-prompt model id)
      (composer/show-status model (string "Not sent: " (get-in event ["payload" "error"])) :error-p true)
      (prompt-stash/say-not-run model))
    (unless (unfailing model |(ig/apply-event (model :state) event))
      (ig/ingest-unshown (model :state))))
  # The gateway reads config.jsonc for each turn: one edited since moved the
  # model with no model_changed, and the footer names the one that answers.
  (when (and (index-of kind ["turn.started" "turn.failed"]) (not (model :replaying)))
    (paint/follow-config model))
  (unfailing model |(follow-turn model event kind turn-id id))
  (when ends (put model :turn-in-flight nil) (put model :stopping nil))
  # A word true only while the turn ran ("A turn is running: Esc stops
  # it, then /undo") goes with it; the line it refused stays to send.
  (when (and ends (get (model :composer-status) :while-turn))
    (put model :composer-status nil))
  (unless (empty? (or untaken [])) (give-back-steers model untaken))
  model)

(defn- stream-delta "Fold DELTA of TURN-ID into MODEL: the stream reducers and the bar's verb." [model delta turn-id]
  (ig/apply-delta (model :state) delta turn-id)
  (when (model :turn-in-flight)
    (case (get delta "type")
      "reasoning" (paint/note-turn-activity model "thinking" :thinking)
      "tool_call" (let [rows (ig/transcript-rows (model :state))
                        call (find |(= :tool-call ($ :kind)) (reverse rows))
                        name (or (get delta "name") (and call (call :tool-name)))
                        [verb family] (activity/tool-activity-verb name (and call (call :tool-args)))]
                    (paint/note-turn-activity model verb family))
      "stream_reset" nil
      "fallback" nil
      (paint/note-turn-activity model "streaming" :streaming))))

(defn fold-delta
  "Fold one item_delta into the model.  One that cannot be folded is left
  out: the event that follows holds the whole of what it was part of."
  [model delta turn-id]
  (unfailing model |(stream-delta model delta turn-id))
  model)

(defn show-answer
  "A slash command's output: the composer status when it fits there, else
  the Answer picker titled TITLE (a live-only notice in the transcript
  while another dialog is open)."
  [model text error-p &opt title]
  (def text (string/trimr (or text "")))
  (unless (empty? text)
    (def lines (composer/status-text-lines text (m/composer-text-width (model :term-width))))
    (if (or (<= (length lines) (m/composer-max-rows (model :term-height))) (nil? (model :dialog)))
      (composer/show-status model text :error-p error-p :title title)
      (do (ig/tail-row (model :state) {:kind :system-notice :role "system" :retention :live-only :hydrated true
                                       :error-p error-p :metadata {"bare" true} :text text})
        (pin-transcript-bottom model)))))

(defn note-rewound-start
  "A session whose head an /undo or a /tree rewind moved back to its start
  (MODEL's :rewound-to-start) still holds its turns: its empty transcript
  says so in a line, so the screen is that session's, header and meter on
  it, not a new session's landing; in a fork it stands under the line that
  names what it was forked from.  Said again, it takes the old line's
  place; the next turn to start takes it away (fold-event)."
  [model]
  (def back (m/rewound-way-back model))
  (when (and back (paint/holds-no-turn? model))
    (drop-rewound-note model)
    (ig/ingest-system-notice (model :state)
                             (string "Rewound to the start · " back)
                             :retention :live-only :metadata {"rewound" true})
    (put model :transcript-dirty true)))

(def organism-notes-shown
  "The organism.note texts this shell has had: the organism's last note
  comes again with every attach while it is fresh."
  @[])

(var on-commands-changed
  "(fn [model]) a cell's start or stop calls: tui/commands reads the
  gateway's slash commands again (set there, which imports this)."
  nil)

(var refresh-context-estimate
  "(fn [model]): ask /context's count and hold it as the occupancy shown
  (tui/home-commands, set by tui/commands)."
  nil)

(def- session-frames
  "The frames that speak of one session's transcript: one of a session left
  since, still on its way, is not the one in view's."
  ["session_stream_resumed" "session_stream_event" "item_delta"
   "session_background_process_updated" "session_resync_required"])

(defn- left-session?
  "Whether frame F, its payload P, belongs to a session not in view."
  [model f p]
  (def sid (or (f "session_id") (p "session_id")))
  (and sid (index-of (p "type") session-frames) (not= sid (m/session-id model))))

(var- leave-lost-session "Below, after switch-session, which it calls." nil)

(defn fold-frame
  "Fold one gateway FRAME into the model.  [model cmd]."
  [model f]
  (def p (or (f "payload") {}))
  (var cmd nil)
  (case (if (left-session? model f p) :left-session (p "type"))
    "session_stream_resumed"
    (do (unless (model :gateway-lanes) (lanes/refresh-gateway-lanes model))
      (put model :replaying true)
      # A replay from the start carries only what the head's chain shows:
      # a list an undo hid has no fact in it to overwrite it with.
      (when (and (nil? (p "resumed_after")) (= 0 (or (p "replay_chunk_index") 0)))
        (put (model :state) :todos nil)
        (put (model :band) :of nil)
        # A replay the organism asked for (an undo, a rewind from /tree)
        # is the chain whole: the fold starts over, or the turns the move
        # left behind stay on the screen.
        # So does a second replay of one session's turns (left and opened
        # again before the first came), or they would show twice.
        (when (or (model :resync-pending)
                  (and (get-in model [:state :replayed]) (not (empty? (or (p "accumulated_frames") [])))))
          (put model :resync-pending nil)
          # The session's spend stays: the rounds the move left behind
          # were billed all the same (only another session starts it over).
          # So do the execs that ended here, which no replay carries.
          (def old (model :state))
          # A prompt sent since the replay was asked for may be in no fact
          # of it: its row goes on under the turns (restore-sent).  One sent
          # before the connection went is settle-unconfirmed's.
          (def kept (map |($ :id) (get-in model [:unconfirmed (m/session-id model) :prompts] [])))
          (put model :sent-since (filter |(not (index-of ($ :prompt-id) kept)) (ig/unconfirmed-prompts old)))
          (put model :state (merge-into (ig/make-state) {:opening true :before (or (old :before) old)}))
          (each k [:session-usage :session-usage-rounds :ended-band-rows]
            (put (model :state) k (get old k)))
          # The model the window is measured for stays too, its count
          # stale till /context's or a round of the new chain says it: a
          # chain with no round (an /undo to the start) still has a window
          # for the header's share and the footer's meter.
          (when-let [u (get old :context-usage)]
            (put (model :state) :context-usage @{:provider (u :provider) :model (u :model) :stale true}))
          (put model :expanded-tool-call nil)
          (put model :folds (table/weak-keys 64))
          (put model :mark nil) (put model :select nil))
        (put-in model [:state :replayed] true))
      # A fork's inherited frames carry its parent's session id: a line
      # marks where they end, after the last of them, however the chunks fall.
      # The evictions its parent had made come after them, copied to the
      # fork's own log (marked carried) as it was made: inherited as well.
      (def from (p "forked_from"))
      (when (and (nil? (p "resumed_after")) (= 0 (or (p "replay_chunk_index") 0)))
        (put model :replay-fork (when (dictionary? from) @{:turns 0 :parent (from "session_id")})))
      (def fork (model :replay-fork))
      # The turn it was forked after is named by the replay, /tree's
      # number for it: a head moved above it carries fewer inherited turns,
      # and the line says the branch goes on from before it -- unless it
      # carries none, moved to its start: no turn is there to go on from.
      (defn mark-fork []
        (when (and fork (fork :inherited) (not (fork :marked)))
          (put fork :marked true)
          (def anchor (get from "turn_id"))
          (ig/ingest-fork-point (model :state) :title (get from "title") :parent (get from "session_id")
                                :turns (let [n (get from "turns")] (if (int? n) n (fork :turns)))
                                :above (and anchor (pos? (fork :turns)) (not (fork :anchor-seen)))
                                :unsent (m/unsent-fork? model))))
      (each fr (or (p "accumulated_frames") [])
        (when fork
          (def kind (get-in fr ["event" "type"]))
          (cond (and (fr "session_id") (not= (fr "session_id") (p "session_id")))
                (do (put fork :inherited true)
                  (when (= "turn.started" kind)
                    (put fork :turns (inc (fork :turns)))
                    (when (= (get-in fr ["event" "metadata" "turn_id"]) (get from "turn_id")) (put fork :anchor-seen true))))
                (or (= "session.created" kind) (get-in fr ["event" "payload" "carried"])) nil
                (mark-fork)))
        (when-let [ev (get fr "event")] (fold-event model ev)))
      (def whole (or (nil? (p "replay_chunk_index")) (p "replay_chunk_final")))
      (when whole
        (refresh-open-panel model)
        (mark-fork)
        # The turns that stay as they were keep their layout.
        (def state (model :state))
        (when-let [before (state :before)]
          (lay/keep-blocks (ig/transcript-rows before) (ig/transcript-rows state)))
        (put state :before nil)
        (put state :opening nil))
      # The replay's last chunk says what the session spent: its own rounds.
      (when-let [spent (p "session_usage")] (when (dictionary? spent) (ig/adopt-session-spend (model :state) spent)))
      # And what was typed and still waits, steered or queued: shown under the
      # bar as before the session was left, for Esc and Up to give back.
      (each q (or (p "pending_prompts") [])
        (ig/ingest-pending-input-fact (model :state) (q "text") :prompt-id (q "prompt_id") :steer (q "steer")))
      (put model :replaying false)
      # A session rewound to its start carries no turn and is no new one:
      # its last chunk says so, with the name it goes by when it has no title.
      (when-let [start (p "rewound_to_start")]
        (put model :rewound-to-start true)
        # The name the gateway lists it by: one a model wrote from the turns
        # taken back is gone with them.
        (when-let [name (and (nil? (format/text? (p "title"))) (format/text? (start "name")))]
          (put model :session-label name)))
      (note-rewound-start model)
      # A session opened after an eviction its newest round came before:
      # that round's occupancy counted the evicted turns, so the header
      # reads /context's count, as it did when the eviction was made.
      # So does one opened with no turn on its head that spent before (a
      # fork rewound to its start): no round measured what its window holds.
      (let [u (get (model :state) :context-usage)]
        (when (and refresh-context-estimate (nil? (get u :estimate))
                   (or (get u :stale)
                       (and (pos? (ig/context-occupancy-tokens (get-in model [:state :session-usage])))
                            (zero? (ig/context-occupancy-tokens u))))
                   whole)
          (refresh-context-estimate model)))
      (when-let [t (format/text? (p "title"))] (put model :session-title t))
      # A resume past the session's birth carries its folder all the same.
      (note-session-cwd model (p "cwd"))
      (set cmd (send-launch-prompt model))
      # In whole: what a lost connection left unsent, then what Enter held
      # till the session stood.
      (when whole
        (restore-sent model)
        (settle-unconfirmed model (m/session-id model) (or (p "pending_prompts") []))
        (def held (send-held model))
        (unless (empty? held) (set cmd [;(if cmd [cmd] []) ;held]))))
    "session_stream_event" (when-let [ev (get-in p ["frame" "event"])] (fold-event model ev))
    "item_delta" (fold-delta model (or (p "delta") {}) (p "turn_id"))
    # Any session's rename is published: only this one's names the header.
    "session_titled" (when (or (nil? (p "session_id")) (= (p "session_id") (or (get-in model [:client :session-id]) (model :session-id))))
                       (put model :session-title (p "title")))
    # A running eval's output and end: the band's window and /execs.
    "session_background_process_updated" (tui-execs/fold-process (model :state) p)
    "side_retry" (when-let [d (dialog/current model)]
                   (when (and (p "ask") (= (p "ask") (d :ask))) ((d :on-retry) (ig/retry-status (p "retry")))))
    # A cell started or stopped: its lanes may have moved.
    "commands_changed" (do (lanes/refresh-gateway-lanes model)
                         # Its slash commands too: a cell switched on is /NAME at once.
                         (when on-commands-changed (on-commands-changed model)))
    "gateway_turn_command_result"
    (let [r (or (p "result") {})
          turn-command (index-of (r "command") ["start_turn" "steer_turn"])
          sid (r "session_id")]
      (waiting/prompt-answered model (r "command_id"))
      # Refused in a session left since: given back when it is opened again.
      (when (and (= "rejected" (r "status")) turn-command (string? sid) (not= sid (m/session-id model)))
        (doubt-unconfirmed model sid))
      (cond (= "rejected" (r "status"))
            (do
              (when turn-command (take-back-prompt model (r "command_id")))
              (when (= (r "command") "cancel_turn") (put model :stopping nil))
              # An admin call's caller, or a question's answer's, says its
              # own refusal, in its own place (a sheet's flash): the internal
              # word would only echo it.
              (unless (index-of (r "command") ["admin" "answer_question"])
                # What did not happen, in words, never the command's name.
                (composer/show-status model (string (case (r "command")
                                                      "start_turn" "Not sent"
                                                      "steer_turn" "Not added to the turn"
                                                      "cancel_turn" "Could not stop"
                                                      "Not done")
                                                    (if-let [why (r "message")] (string ": " why) ""))
                                      :error-p true)
                (when turn-command (prompt-stash/say-not-run model)))
              (when (and turn-command (= "no_session" (r "code"))) (set cmd (leave-lost-session model))))
            (= "cancel_turn" (r "command")) (when (model :stopping) (put model :stopping :answered))
            (and (= "start_turn" (r "command")) (= "queued" (r "status")))
            (do (ig/queue-submitted-prompt (model :state) (r "command_id"))
              (composer/show-status model "Queued behind the running turn"))))
    # The organism's open questions: each new one shown once; a typed line
    # naming a choice of the oldest answers it (submit).
    # The sessions whose turns run now, any shell's: a quit asks first
    # while one this shell left mid-turn is among them.
    "organism.activity" (put model :running-sessions (or (p "sessions") @[]))
    "organism.questions"
    (questions/show-questions model (or (p "questions") @[]))
    # A model or an effort landed, from this shell, another, or the model's
    # own eval: the footer follows.  The sign-in moved: the meter goes, or is
    # read again.
    "model_changed" (do (paint/refresh-target model)
                      (when-let [a (p "account")] (account-meter/land-account-change model a (p "text"))))
    # The board whole: the cells' status rows, the line over the footer.
    "organism.notices" (note-cell-rows model p)
    "organism.notice" (let [text (string (p "text"))
                            error-p (index-of (p "level") ["danger" "error"])]
                        # What came of a command that had to wait (a snapshot
                        # taken after the turn) stands where its answer would.
                        (if (p "answer") (composer/say-late model text :error-p error-p)
                          (toast/toast model text :key (p "key") :error-p error-p)))
    # A note the organism says once, in the model's words (a boot that is
    # back), once per text in this shell -- it comes again with every
    # attach while fresh.  A chat that has begun shows it as a notice row;
    # the landing screen shows none, and a note that came to it is spent.
    "organism.note"
    (let [t (string (p "text"))]
      (unless (index-of t organism-notes-shown)
        (array/push organism-notes-shown t)
        (unless (paint/home-screen? model)
          # A notice row, ruled and filled as one: bare it passed for the
          # model's answer to something nobody asked.
          (ig/ingest-organism-note (model :state) t))))
    "session_resync_required" (let [lane (model :client)]
                                (put model :resync-pending true)
                                (set cmd (fn [] (when lane (gw/subscribe lane)) nil)))
    "sync_protocol_error"
    (if (and (= "no_session" (p "code")) (= (p "session_id") (m/session-id model)))
      (set cmd (leave-lost-session model))
      (do (prompt-stash/end-move model)
        (composer/show-status model (string "protocol: " (p "message")) :error-p true)
        (prompt-stash/say-not-run model))))
  # The turn a stop was asked for before it began runs (interrupt-turn).
  (when (and (model :turn-in-flight) (model :stop-as-begun) (= (model :stop-as-begun) (model :begun-by)))
    (put model :stop-as-begun nil)
    (composer/show-status model nil)
    (when-let [stop (interrupt-turn model)] (set cmd [;(if cmd [cmd] []) stop])))
  (put model :transcript-dirty true)
  [model cmd])

(defn switch-session
  "Start over on SESSION-ID: a fresh fold (the one in view stays drawn till
  its replay comes; another's place is empty till then), the lane
  re-subscribed; with POSITION, the block at that log position pinned to the band's top once
  the replay lands.  [model cmd]."
  [model session-id &opt position]
  (def lane (model :client))
  (def left (model :session-id))
  (prompt-stash/leave-other-move model session-id)
  # A prompt sent there and not yet begun may still be lost with the connection.
  (when (not= left session-id) (note-unconfirmed model left))
  (waiting/prompt-answered model)
  (when lane (put lane :session-id session-id))
  # The draft stays with the session it was typed in, and so does where it
  # was read from: a session left scrolled up opens there again, one left at
  # its end at its end.
  (unless (model :scroll-by-session) (put model :scroll-by-session @{}))
  (when left
    # One left before it was drawn keeps the place it was to open at.
    (when (drawn? model)
      (put (model :scroll-by-session) left (unless (model :follow-bottom) (transcript-top-anchor model)))))
  (def position (or position (get (model :scroll-by-session) session-id)))
  # A session left with turns in it is the way back the exit offers when
  # the one open then has none (/new by habit before quitting).
  (when (and (model :session-id) (not= session-id (model :session-id)) (not (paint/home-screen? model)))
    (put model :last-said (model :session-id)))
  # A fork left before its first prompt is gone: no flag of it stays.
  (when (and (model :standby-fork) (not= session-id (get (model :standby-fork) "id"))) (put model :standby-fork nil))
  # The session left, for Ctrl+S to offer first: back is one Enter away.
  (when (and (model :session-id) (not= session-id (model :session-id)))
    (put model :previous-session (model :session-id))
    # Left mid-turn, its turn runs on: a quit would stop it, so it asks
    # first while the organism says it runs (exit-guard/running-turn-hint).
    (when (m/turn-under-way? model)
      (unless (model :left-running) (put model :left-running @{}))
      (put (model :left-running) (model :session-id) (or (format/text? (model :session-title)) ""))))
  (prompt-stash/switch-draft model left session-id)
  (prompt-stash/land-move model session-id)
  # With no gateway no replay comes to end it.
  (unless lane (prompt-stash/end-move model))
  (def state (tui-execs/keep-ended model session-id (ig/make-state)))
  (put model :session-id session-id)
  # The footer names the model this session's next turn runs on.
  (paint/refresh-target model)
  # The same one again, reconnected: it stays on the screen as it was, name
  # and folder too, till its replay takes its place (fold-frame).
  (def again (= left session-id))
  (put model :resync-pending again)
  (put model :sent-since nil)
  (unless again
    (when lane (merge-into state {:opening true :before (or (get-in model [:state :before]) (model :state))}))
    (put model :when-drawn nil)
    (composer/show-work model :opening)
    (put model :state state)
    (each k [:session-title :session-label :rewound-to-start :session-cwd] (put model k nil)))
  (put model :turn-in-flight nil)
  (put model :pending-command-id nil)
  (put model :replaying nil)
  (put model :replay-fork nil)
  (put model :stopping nil)
  (put model :expanded-tool-call nil)
  (put model :folds (table/weak-keys 64))
  (put model :mark nil) (put model :select nil)
  (pin-transcript-bottom model)
  (when position (put model :transcript-pin (if (indexed? position) [session-id ;position] [session-id position])))
  (render-state model)
  [model (fn [] (when lane (gw/subscribe lane)) nil)])

(set leave-lost-session
     # The gateway knows no session under the id in view: an unsent fork it no
     # longer holds gives way to its parent, any other to a new session, and
     # all that was typed goes along.  => the command to run, or nil.
     (fn [model]
       (def fork (when (m/unsent-fork? model) (model :standby-fork)))
       (note-unconfirmed model (m/session-id model))
       (def lost (get-in model [:unconfirmed (m/session-id model)]))
       (when lost (put (model :unconfirmed) (m/session-id model) nil))
       (prompt-stash/end-move model)
       (when lost (prompt-stash/give-back model (map |($ :draft) (lost :prompts))))
       (defn go [model sid said]
         (def draft (prompt-stash/take-draft model))
         (def [_ cmd] (switch-session model sid))
         (when draft (prompt-stash/give-back model [draft]))
         (composer/show-status model said :held true :wrap true)
         cmd)
       (if fork
         (let [label (or (model :session-label) "")
               parent (when (string/has-prefix? "Fork of " label) (string/slice label (length "Fork of ")))
               lead "The unsent fork was lost when nodecode restarted: this is "]
           (go model (fork "parent_id")
               (if parent |(composer/titled-status $ (string lead "“") parent "”") (string lead "the session it came from"))))
         (when (and account-meter/lane-call (model :client))
           (account-meter/start-session account-meter/lane-call model
             (fn [model sid why]
               (if sid [model (go model sid "That session is no longer in this home: this is a new one")]
                 (composer/show-status model (string "That session is no longer in this home, and no new one was started: " why) :error-p true))))
           nil))))

# ------------------------------------------------------------- the ladder

(defn copy-command
  "A command copying TEXT to the clipboard: a clipboard helper when one
  takes it, and the terminal's OSC 52 write either way, serialized with the
  frame.  Every copy goes through here, so none holds a control character
  (text/clipboard-text)."
  [text]
  (def text (text/clipboard-text text))
  # At once, not behind the worker's queue: a copy waited seconds there
  # for its OSC 52 write.  The terminal's write goes first; a helper
  # (xclip and the like) runs on its own fiber.
  (msg/immediate
    (fn []
      (ev/go (fn [] (try (terminal/copy-text-command text) ([_] nil))))
      (msg/terminal-io (fn [out] (terminal/copy-to-clipboard text out))))))

(var trigger-hook
  "(fn [model key-msg]): after the key K edited the draft, run the cell
  command whose trigger it typed as the draft's first character
  (tui/cell-control, set by tui/commands)."
  nil)

(def chord-handlers
  "Keymap action -> (fn [model]) for the chords that open a dialog (`?`,
  Ctrl+R, Ctrl+S): set by tui/commands."
  @{})

(defn handle-key
  "The key ladder.  [model cmd]."
  [model k]
  (def keymap (model :keymap))
  (def code (k :code))
  (def md (k :mod))
  (def ctrl (msg/mod-contains md msg/mod-ctrl))
  (def alt (msg/mod-contains md msg/mod-alt))
  (def ed (model :editor))
  (def empty (editor/empty-editor? ed))
  # Blanks alone are no draft a quit would keep; Ctrl+D still deletes them.
  (def nothing-kept (if (and ctrl (= code "d")) empty (editor/no-draft? ed)))
  (def dlg (model :dialog))
  (defn matches [action] (keys/keybind-matches? keymap action code md))
  (var cmd nil)
  (var pass false)
  # The space an @ row taken by the key before left (composer), for this key alone.
  (def auto-space (model :auto-space))
  (put model :auto-space nil)
  # A question that ended just before this key (tui/questions).
  (def question-closed (model :question-closed))
  (put model :question-closed nil)
  # The draft as the key found it: a key that replaces it outside the
  # editor (Ctrl+C, Ctrl+P, history) seats the menu on its top row.
  (def draft-before (editor/value (model :editor)))
  (unless (or (matches :interrupt) (matches :quit)
              (and (matches :submit) (exit-guard/armed-over? model draft-before)))
    (exit-guard/disarm! model))
  (cond
    # The keyboard selection owns every key but the quit chord while it runs.
    (and (model :select) (not dlg)
         (let [[took copied note] (select/transcript-select-key model matches code ctrl alt (msg/mod-contains md msg/mod-shift))]
           (when note (composer/show-status model note :wrap true))
           (when copied
             (if (empty? (string/trim copied))
               (composer/show-status model (select/copied-text copied))
               (do (set cmd (copy-command copied)) (put model :selection-text copied)
                 (composer/show-status model (select/copied-text copied)))))
           took))
    nil
    (and (matches :select-transcript) (not dlg))
    (select/begin-transcript-select model (fn [model text] (composer/show-status model text)))
    (and (matches :submit) (not dlg) (not nothing-kept) (questions/enter-too-late? model question-closed)) nil
    # Ctrl+D in a dialog is Esc, as Ctrl+C is; over a draft it deletes
    # forward (the editor's, below).
    (and (matches :quit) dlg ctrl (= code "d"))
    (dialog/picker-dialog-key model (merge k {:code :escape :mod 0}))
    # Quitting over a dialog or a draft asks a second press; the draft is
    # kept in the prompt history (Up brings it back next time).
    (and (matches :quit) (not (and ctrl (= code "d"))) (or dlg (not nothing-kept)))
    (if (exit-guard/armed? model)
      (do (unless nothing-kept (history/note-submitted-prompt model (composer/expand-composer-pastes model (editor/value ed))))
        (set cmd (msg/quit-cmd)))
      (exit-guard/arm! model (string "Press " (if (= code "d") "ctrl+d" "ctrl+q") " again to quit"
                                     (if nothing-kept "" "; your draft is kept in history"))))
    # A turn running: a stray Ctrl+D or Ctrl+Q would end it with the shell,
    # so quitting asks a second press, as Ctrl+C does.
    (and (matches :quit) nothing-kept (not (exit-guard/armed? model))
         (exit-guard/running-turn-hint model (string "press " (if (= code "d") "ctrl+d" "ctrl+q"))))
    (exit-guard/arm! model (exit-guard/running-turn-hint model (string "press " (if (= code "d") "ctrl+d" "ctrl+q"))))
    (and (matches :quit) (not (and ctrl (= code "d") (not empty))))
    (set cmd (msg/quit-cmd))
    (and ctrl (not alt) (index-of code ["c" "x"]) (editor/selection ed))
    (do (set cmd (copy-command (editor/selected-text ed)))
      (when (= code "x") (editor/delete-selection ed) (history/reset-history-navigation model)))
    # Ctrl+C over an open dialog (a docked pane too) is its Esc, and only
    # that: no draft cleared, no turn stopped, the quit guard not armed.
    # Ctrl+L, over anything: the screen painted whole again.
    (matches :redraw) (set cmd (msg/repaint-cmd))
    (and dlg (matches :interrupt) (not (matches :copy-selection)))
    (do (exit-guard/disarm! model)
      (dialog/picker-dialog-key model (merge k {:code :escape :mod 0})))
    # Ctrl+C: a draft goes (Up brings it back) and nothing else happens;
    # on an empty composer a second press inside the window quits, the
    # first stops a running turn and arms the guard (tui/exit-guard).
    (and (matches :interrupt) (not (matches :copy-selection)))
    (cond (not empty) (do (history/note-cleared-draft model (composer/expand-composer-pastes model (editor/value ed)))
                        (editor/reset ed) (exit-guard/disarm! model))
          (exit-guard/armed? model) (set cmd (msg/quit-cmd))
          # As Esc below: a turn running is stopped before the work under way.
          (and (model :under-way) (not (model :turn-in-flight))) ((get-in model [:under-way :stop]) model)
          (do (set cmd (interrupt-turn model))
            # The press that stops a turn says so: pressed twice "to make
            # sure", the second must not quit as a surprise.
            (exit-guard/arm! model (when cmd exit-guard/stop-hint))))
    # Ctrl+F over an open dialog flips it between docked and every row.
    (and dlg (matches :toggle-dialog-fullscreen))
    # A panel that already shows every row has no more to give: said, not
    # flipped into a full screen with nothing more and a restore to undo.
    (if (or (model :dialog-fullscreen) (dialog/sheet? dlg) (dialog/dialog-fullscreen-hint model dlg))
      (put model :dialog-fullscreen (not (model :dialog-fullscreen)))
      # At the window's full height with more below, the rows scroll.
      # Said in the panel's key row: a narrow one takes a shorter form.
      (let [[docked _ whole] (dialog/docked-dialog-heights model dlg)
            room (dec (dialog/docked-panel-room (max 8 (model :term-width))))
            # A paging summary names the keys that move it from where it is.
            [up down] (if (dlg :summary-scrolls) (dialog/summary-ways dlg) [false true])
            keys (cond (and up down) "pgup and pgdn show" up "pgup shows" "pgdn shows")
            forms (cond (and (dlg :summary-cap) (dlg :summary-scrolls))
                        [(string "The panel is at full height: " keys " the rest") (string "At full height: " keys " more") (string keys " more")]
                        (dlg :summary-cap) ["The panel is at full height: a taller window shows the rest"
                                            "At full height: a taller window shows more" "At full height"]
                        (> whole docked) ["The panel is at full height: ↑↓ scrolls" "At full height: ↑↓ scrolls" "↑↓ scrolls"]
                        ["Every row already shows" "All rows show"])]
        (composer/show-status model (or (find |(<= (theme/text-display-width $) room) forms) (last forms)) :about dlg)))
    # The chord that opened the history or sessions panel takes it away.
    (and dlg (or (and (= :prompt-history (dlg :kind)) (matches :history-dialog))
                 (and (= :sessions (dlg :kind)) (matches :sessions-dialog))))
    (dialog/dismiss-dialog model (dlg :on-cancel))
    # The footer under a docked dialog offers the sessions chord: it does
    # there what a click on it does.  (A sheet dims the footer, and takes the
    # click and the key.)
    (and dlg (not (dialog/sheet? dlg)) (matches :sessions-dialog) (chord-handlers :sessions-dialog))
    (do (dialog/dismiss-chain model) ((chord-handlers :sessions-dialog) model))
    # A picker nobody opened lets typing through to the composer.
    (and dlg (dlg :type-through) (string? code) (not ctrl) (not alt))
    (do (dialog/dismiss-dialog model (dlg :on-cancel))
      (unless (model :dialog) (set pass true)))
    # Esc Esc in one read decodes as Alt+Esc (term/input): over a dialog
    # it is the two presses it was, so a nested step closes, not one level.
    (and dlg (= code :escape) alt (not ctrl))
    (let [plain (merge k {:code :escape :mod 0})]
      (dialog/picker-dialog-key model plain)
      (when (model :dialog) (dialog/picker-dialog-key model plain)))
    # A command typed into a dialog's search, where no row answers it, was
    # meant for the composer: the dialog closes as Esc closes it, and the
    # line runs as if typed there.
    (and dlg (= code :enter) (dialog/picker-typed-command dlg))
    (let [line (dialog/picker-typed-command dlg)]
      (dialog/dismiss-chain model)
      (history/note-submitted-prompt model line)
      (put model :submitted line)
      (set cmd ((run-slash model line) 1)))
    # An open dialog owns every remaining key.
    dlg (dialog/picker-dialog-key model k)
    (when-let [f (and (index-of true (map matches [:history-dialog :sessions-dialog]))
                      (chord-handlers (if (matches :history-dialog) :history-dialog :sessions-dialog)))]
      (f model) true) nil
    (and (matches :help) empty (chord-handlers :help)) ((chord-handlers :help) model)
    # Over the slash or @ menu, Shift+Tab steps up it (Tab's reverse), not
    # a silent change of effort under a menu that hides the status.
    (and (matches :cycle-effort) (composer/composer-suggestions model)) (composer/composer-dropdown-key model :up)
    (and (matches :cycle-effort) (chord-handlers :cycle-effort)) ((chord-handlers :cycle-effort) model)
    (matches :open-command-palette)
    (cond empty (editor/insert ed "/")
          # A lone `/' is the menu already: it opens again, not refused.
          (= "/" (editor/value ed)) (put model :suggestion-dismissed nil)
          (composer/show-status model "Clear the draft to open commands" :held true))
    # `/' over a rewound prompt left as it came back starts a command (the
    # rewind's "/redo brings the turn back"); the prompt waits in the history (Up).
    (and (= code "/") (not ctrl) (not alt) (model :rewound-draft)
         (= (model :rewound-draft) (editor/value ed)))
    (do (history/note-cleared-draft model (composer/expand-composer-pastes model (editor/value ed)))
      (put model :rewound-draft nil)
      (editor/reset ed)
      (editor/insert ed "/"))
    # Ctrl+U over it clears it whole: it came back as one piece (a prompt and
    # its steers, a line each), and a line of it left behind turns the next
    # /redo into words of a prompt.  It waits in the history too.
    (and (= code "u") ctrl (not alt) (model :rewound-draft)
         (= (model :rewound-draft) (editor/value ed)))
    (do (history/note-cleared-draft model (composer/expand-composer-pastes model (editor/value ed)))
      (put model :rewound-draft nil)
      (editor/reset ed))
    # A line held for the session on its way comes back first.
    (and (= code :escape) (= 0 md) (nil? (composer/composer-suggestions model)) (prompt-stash/take-back-held model)) nil
    (and (= code :escape) (= 0 md))
    # An open menu goes first: Esc there means "not this", never "stop".
    # A lone `/' (Ctrl+P's, or typed) goes with its menu: kept, it only
    # turns the next command into `//name'.
    (cond (and (composer/composer-suggestions model) (= "/" (editor/value ed))) (editor/reset ed)
          (composer/composer-suggestions model) (put model :suggestion-dismissed (editor/value ed))
          (m/turn-under-way? model) (set cmd (interrupt-turn model))
          # Work this shell runs under a status that says Esc stops it
          # (/profile install's clone): it says so of a turn running first.
          (model :under-way) ((get-in model [:under-way :stop]) model)
          (composer/active-status model) (composer/show-status model nil))
    (matches :copy-selection) (when-let [t (or (select/mark-text model) (model :selection-text))] (set cmd (copy-command t)))
    (matches :toggle-viewport) (do (toggle-tool-detail model) (render-state model))
    (matches :paste-image) (composer/paste-clipboard-image model)
    (matches :external-editor) (set cmd (external-editor/external-editor-command model))
    (matches :insert-newline) (editor/insert ed "\n")
    (and (composer/composer-suggestions model)
         (let [dk (cond (matches :history-previous) :up
                        (or (matches :history-next) (and ctrl (= code "n"))) :down
                        (matches :page-up) :page-up
                        (matches :page-down) :page-down
                        (and (= code :home) (not ctrl) (not alt)) :first
                        (and (= code :end) (not ctrl) (not alt)) :last
                        (matches :accept-suggestion) :tab)]
           (and dk (composer/composer-dropdown-key model dk)))) nil
    # Tab after a command's name and a blank (`/details '), no menu open,
    # lists the words that can follow, as Tab after a letter does.
    (and (matches :accept-suggestion) (composer/open-arg-menu model)) nil
    # Accept-suggestion on an empty composer takes the status row that
    # offers something (cell-row-action): its draft goes into the composer,
    # or its slash line runs as a bound chord's does.
    (and (matches :accept-suggestion)
         (when-let [row (cell-row-action model)] (set cmd (take-cell-row model row)) true)) nil
    # Up over an empty composer with a prompt queued takes the newest back
    # to edit, out of the queue: never a copy that could be sent twice.
    (and (matches :history-previous) empty (nil? (model :history-index))
         (not (empty? (queued-prompt-rows model))))
    (set cmd (take-back-queued model [(last (queued-prompt-rows model))]))
    (or (and (matches :history-previous) (history/composer-history-previous model))
        (and (matches :history-next) (history/composer-history-next model))) nil
    # Up over a one-line draft no earlier prompt starts with would do
    # nothing at all: it says why.  One line as typed, not as shown: a
    # short window's one-row composer still steps through a longer draft.
    (and (matches :history-previous) (not empty) (nil? (model :history-index))
         (= 1 (length (editor/visual-rows ed))) (history/composer-cursor-at-end? ed))
    (composer/show-status model (string "No earlier prompt starts with " (verbs/curly (util/one-line (editor/value ed) :cap 32))) :held true)
    (when-let [action (cond (matches :page-up) :page-up (matches :page-down) :page-down
                            (not empty) nil
                            (matches :scroll-home) :home (matches :scroll-end) :end)]
      (scroll-transcript model action) true) nil
    (when-let [line (keys/keybind-slash-line keymap code md)]
      (def [_ c] (run-slash model line)) (set cmd c) true) nil
    # Enter over an open @ (or lane) menu takes its highlighted row, as the
    # slash menu's does: sending the half-typed name was never meant.
    (and (matches :submit) (composer/composer-suggestions model)
         (not= :slash (get (composer/selected-suggestion model) :source))
         (composer/accept-suggestion model))
    (history/reset-history-navigation model)
    (matches :submit) (let [[_ c] (submit model)] (set cmd c))
    # Tab queues behind a running turn; with none running there is nothing
    # to queue behind, and a Tab that completed nothing sends nothing.
    (and (matches :submit-turn-queue) (not empty) (model :turn-in-flight)) (let [[_ c] (submit model :queue true)] (set cmd c))
    (matches :submit-turn-queue) nil
    (= code :enter) nil
    (set pass true))
  # The menu's pick before the edit: a widening (Backspace) keeps it, as a
  # picker's search does; a narrowing seats the best match on top.
  (def picked (when pass (get (composer/selected-suggestion model) :text)))
  (def was (when pass (editor/value ed)))
  # A space typed right where a taken @ row left its own is that space:
  # not a second one.
  (when (and pass (= code " ") (= 0 md) auto-space
             (deep= auto-space [(ed :row) (ed :col) (ed :epoch)]))
    (set pass false))
  (when (and pass (editor/handle-key ed k))
    (history/reset-history-navigation model)
    (put model :suggestion-selection
         (or (when (and picked (string/has-prefix? (editor/value ed) was) (< (length (editor/value ed)) (length was)))
               (find-index |(= picked ($ :text)) (or (composer/composer-suggestions model) [])))
             0))
    # A command's trigger character opens its dialog over the draft.
    (when trigger-hook (trigger-hook model k)))
  (when (and (not pass) (not= draft-before (editor/value ed)))
    (put model :suggestion-selection 0))
  # Esc on the menu holds for the draft it was pressed over: once the
  # draft moves off it, a `/' typed again opens the menu again.
  (when-let [gone (model :suggestion-dismissed)]
    (unless (= gone (editor/value ed)) (put model :suggestion-dismissed nil)))
  # So does the menu Tab opened over a blank (open-arg-menu).
  (when-let [opened (model :arg-menu)]
    (unless (= opened (editor/value ed)) (put model :arg-menu nil)))
  [model cmd])

(set dialog/key-handler handle-key)

(var mouse-handler
  "(fn [model msg] -> [model cmd quiet]) set by tui/mouse."
  nil)

(defn- marker-row
  "[painted plain] of the first of TEXTS whose lline (MAKE text) is one row
  at WIDTH, else the last: a fold's marker says less on a narrow window,
  never a cut bracket."
  [texts make width]
  (def rows (fn [t] (lay/lline-rows (make t) width)))
  (def [ps pls] (or (some |(let [r (rows $)] (when (= 1 (length (r 0))) r)) texts) (rows (last texts))))
  [(first ps) (first pls)])

(set m/omitted-row
     (fn [n hover width &opt rows]
       (def unit (string (if rows " row" " line") (if (= 1 n) "" "s")))
       (marker-row [(string "[+" n unit " omitted]") (string "[+" n unit "]") (string "[+" n "]")]
                   |(lay/lline :text $ :tone (if hover :user-block-hover :muted)
                               :dim (not hover) :fill (if hover :user-block-hover :user-block))
                   width)))

(set m/hidden-row
     (fn [n width]
       (marker-row [(string "↑ " n " line" (if (= n 1) "" "s") " above") (string "↑ " n " line" (if (= n 1) "" "s")) (string "↑ " n)]
                   |(lay/lline :text $ :tone :muted :dim true :role :prose)
                   width)))

(def tick-hooks
  "(fn [model]) -> whether the frame moved: run on every tick (the drag's
  edge scroll, the animations' clocks)."
  @[])

(defn- say-raise
  "A fold of what the person did raised ERR: said in the composer, naming
  the command it stopped, and the line it had taken (:submitted) back to
  fix or to send again.  The program logs the error itself."
  [model err]
  (def line (model :submitted))
  (def [_ _ command] (or (and line (slash/parse-slash-input line)) [nil nil nil]))
  (def said (string (if command (string "/" command) "That") " did not work: " err))
  (if line (composer/refuse-line model (string/trim line) said)
    (composer/show-status model said :error-p true)))

(defn- fold-message
  "Fold MSG into MODEL: [model cmd quiet]."
  [model m]
  (var cmd nil)
  (var quiet false)
  (def overlay (m/top-overlay model))
  (def over (model :dialog))
  # Which press this is, a key's or a mouse button's: a status said under an
  # earlier one is not a dialog's this press opens (dialog.janet's footer),
  # so a click on another tab or row gives the keys back as a key does.
  (when (or (= :key (m :type)) (and (= :mouse (m :type)) (= :click (m :kind))))
    (put model :key-epoch (inc (or (model :key-epoch) 0))))
  # A key ends a click's run of Enters on the row it ran (dialog-mouse).
  (when (= :key (m :type)) (put model :click-ran nil))
  (case (m :type)
    :key
    (let [r (and overlay (overlay :key) ((overlay :key) model m))]
      (if r (set cmd (get r 1)) (set cmd ((handle-key model m) 1))))
    :paste
    (let [r (or (and (model :dialog) (do (dialog/picker-dialog-paste model (m :text)) [model nil]))
                (and overlay (overlay :key) ((overlay :key) model m)))]
      (if r (set cmd (get r 1))
        (let [text (or (m :text) "")]
          # An empty paste is the terminal's word for a picture on the
          # clipboard; a paste that is only an image file's path stages it.
          (cond (empty? text) (composer/paste-clipboard-image model)
                (when-let [[media-type data] (composer/pasted-image-file text)]
                  (composer/stage-composer-image model media-type data))
                nil
                (composer/attach-composer-paste model text))
          (history/reset-history-navigation model))))
    :window-size
    (keeping-place model
                   (fn []
                     (put model :term-width (m :width))
                     (put model :term-height (m :height))
                     (render-state model)))
    :mouse
    (let [r (and overlay (overlay :mouse) ((overlay :mouse) model m))]
      (cond r (set cmd (get r 1))
            mouse-handler (let [[_ c q] (mouse-handler model m)] (set cmd c) (set quiet q))))
    :tick
    (let [ticked (and overlay (overlay :tick) ((overlay :tick) model))
          status-was (model :composer-status)
          _ (composer/active-status model)
          expired (or (not= status-was (model :composer-status)) (toast/expire-toasts model))]
      (def hooked (reduce (fn [acc f] (or (truthy? (try (f model) ([e] (eprint "tick hook: " e) false))) acc)) false tick-hooks))
      (cond (model :transcript-dirty) (render-state model)
            hooked nil
            (not (deep= (model :status-key) (status-chrome-key model))) (render-status-frame model)
            (or ticked expired) nil
            (set quiet true)))
    :gateway-frame
    (let [[_ c] (fold-frame model (m :frame))]
      (set cmd c)
      (set quiet true))
    :gateway-closed
    (do (put model :disconnected true)
      (put model :turn-in-flight nil)
      (waiting/prompt-answered model)
      (composer/show-status model "Lost the connection to the gateway" :error-p true)
      (put (model :composer-status) :outage true))
    # The reconnect ladder (tui/gateway.janet): the stream ended and is
    # walked back; once on again the session folds afresh from its replay.
    :gateway-lost
    (do (put model :disconnected true)
      (note-unconfirmed model (model :session-id))
      (doubt-unconfirmed model)
      (put model :turn-in-flight nil)
      (put model :stopping nil)
      (waiting/prompt-answered model)
      (say-outage model "Lost the connection to the gateway · reconnecting…"))
    :gateway-reattached
    (do (put model :disconnected nil)
      # A word of the outage said over a refusal gives it back.
      (when-let [over (get (composer/active-status model) :over)] (put model :composer-status over))
      (say-back model)
      # A refusal nobody has read yet stands; what was said of the outage goes.
      (def said (composer/active-status model))
      (def refusal (and said (said :error-p) (not (said :outage))))
      (set cmd ((switch-session model (model :session-id)) 1))
      (account-meter/refresh model)
      (refresh-open-panel model)
      # A sheet's stands on its key row, where Reconnected would take its place.
      (def on-sheet (= :danger (get-in model [:dialog :flash 1])))
      (unless (or (waiting/say-lost model) (and refusal (= said (model :composer-status))))
        (composer/show-status model (unless on-sheet "Reconnected"))))
    :status (if (model :disconnected) (say-outage model (m :text) (m :error-p))
              (composer/show-status model (m :text) :error-p (m :error-p)))
    :slash-output (do (when (and (m :line) (empty? (editor/value (model :editor))))
                       (history/replace-composer-text model (composer/fold-composer-pastes model (m :line))))
                     (show-answer model (m :text) (m :error-p) (m :title)) (render-state model))
    :off-loop (let [r ((m :then) model (m :value))]
                (when (and (indexed? r) (function? (get r 1))) (set cmd (r 1))))
    :session-switched (set cmd ((switch-session model (m :session-id) (m :position)) 1))
    :connection-checked (set quiet false)
    :kitty-graphics (do (images/fold-terminal-answer model m) (render-state model))
    :device-attributes (do (images/fold-terminal-answer model m) (render-state model))
    :terminal-version (do (images/fold-terminal-answer model m) (render-state model))
    :cell-size (do (images/fold-terminal-answer model m) (render-state model))
    :quit-request (set cmd (msg/quit-cmd))
    :external-edited (external-editor/take-edit model m)
    # DEC 1004: whether a turn's end should call the person back.
    # Leaving the window forgets the docked list's picked row, so the
    # click that brings it back only picks again.
    :focus (do (put model :unfocused (not (m :in)))
             (unless (m :in)
               (put model :click-ran nil)
               (when-let [d (dialog/current model)] (put d :last-click nil)))
             (set quiet true)))
  # A turn ended while the terminal was in the background: the bell (or
  # the notification), on the first update with no command of its own.
  (when (and (model :attention) (nil? cmd))
    (set cmd (attention-command model (model :attention)))
    (put model :attention nil))
  # A question that came while a dialog stood comes up when that closes,
  # and each key there says again that it waits.
  (when (and over (or (nil? (model :dialog)) (= :key (m :type)))) (questions/show-questions model))
  (unless (index-of (m :type) [:tick :gateway-frame :focus])
    (composer/note-status-rows model)
    (m/sync-viewport-geometry model))
  [model cmd quiet])

(defn update
  "Fold MSG into MODEL: [model cmd quiet].  A raise while folding what the
  person did (a key, a click, a paste, an answer they asked for) is said to
  them, their line kept (say-raise), and raised on for the log: an empty
  composer and no word is never what a fault looks like."
  [model m]
  (put model :submitted nil)
  (try (fold-message model m)
    ([err fib]
      (when (or (index-of (m :type) [:key :paste :off-loop :external-edited])
                (and (= :mouse (m :type)) (= :click (m :kind))))
        (say-raise model err))
      (propagate err fib))))

(defn join-typing
  "The program's JOIN: [KEY N], one key press that types what the N from I in
  MESSAGES do, for characters typed on in a draft, or in a dialog where they
  are one edit or one refusal (dialog/takes-runs?); nil where each is folded
  by itself: the first of them, and any with a meaning of its own there (a
  dialog's, a selection's, a key binding's)."
  [model messages i]
  (defn types? [k] (and (msg/is? k :key) (= 0 (k :mod)) (field/printable? (k :code))))
  (def d (model :dialog))
  (when (and (pos? i) (types? (messages (dec i))) (types? (messages i))
             (if d (dialog/takes-runs? d)
               (and (not (model :select)) (not (get (m/top-overlay model) :key))
                    (not (editor/empty-editor? (model :editor))))))
    (def keymap (model :keymap))
    (def plain @{})
    (defn plain? [code]
      (when (nil? (plain code))
        (put plain code (not (or (and d (dialog/acts-when-typed? d code))
                                 (some |(and (indexed? $) (find |(and (dictionary? $) (keys/key-chord-matches? $ code 0)) $)) keymap)))))
      (plain code))
    (var end i)
    (while (and (< end (length messages)) (types? (messages end)) (plain? ((messages end) :code))) (++ end))
    (when (> (- end i) 1)
      (def keys (array/slice messages i end))
      # Its code is the whole run: no one character of it is taken for a key.
      (def typed (string/join (map |(if (empty? ($ :text)) ($ :code) ($ :text)) keys)))
      [(merge (first keys) {:code typed :text typed}) (length keys)])))

# The light's clock: a place whose old words have gone out, or a glowing
# mark, is a render; a moving ember, fade or glint is the frame's paint.
(array/push tick-hooks
            (fn [model]
              (cond (or (animate/fade-due? model) (paint/mark-glowing? model)) (do (render-state model) true)
                    (animate/animation-moved? model) true)))

# A long session's rewrap: a slice each tick, then all of it is drawn.
(array/push tick-hooks
            (fn [model]
              (def drew (when (model :rewrap)
                          (lay-more model (if (drawn? model) rewrap-slice-seconds rewrap-first-seconds))))
              (or (scroll-due model) drew)))

# A running call's clock: once a second, while a listed call still runs,
# the transcript projects afresh (its rows' keys carry the whole seconds).
(array/push tick-hooks
            (fn [model]
              (def second (math/floor (/ (wall-ms model) 1000)))
              (unless (= second (model :call-clock-second))
                (put model :call-clock-second second)
                (when (find |(and ($ :started-ms) (lay/ember-call? $)) (ig/transcript-rows (model :state)))
                  (render-state model)
                  true))))
