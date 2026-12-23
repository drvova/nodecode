# composer.janet -- the composer: its status, pastes, the @file lane and
# the painted box.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/composer.lisp's core (composer status, paste capture and
# expansion, the @ workspace-path suggestions with their ghost and
# dropdown) and frame.lisp's composer-rows (the boxed composer, its steer
# rail and key chips, the single-line mode of short windows).
#
# The dropdown carries the lanes (composer.lisp composer-suggestions-for):
# the slash catalog (tui/slash.janet) owns a `/` draft, a cell's sigil lane
# (tui/composer-lanes.janet) its own sigil, the @ workspace path lane the
# rest.  An image pasted -- the clipboard's picture on an empty paste or
# the paste-image key, or a paste that is only an image file's path -- is
# staged behind an `[Image #N] ' marker and goes with the next submit as
# start_turn's image content.

(import ../util)
(import ../sys)
(import ../term/program)
(import ../image/facts)
(import ../image/fit)
(import ../sys)
(import ./theme)
(import ./format)
(import ./editor)
(import ./history)
(import ./keys)
(import ./model :as m)
(import ./slash)
(import ./themes)
(import ./composer-lanes :as lanes)
(import ../channel-setup :as cs)
(import ../profiles)
(import ../paths)
(import ../images)
(import ../import/worlds)
(import ./prompt-highlight :as hl)
(import ./select)
(import ./transcript/layout :as lay)
(import ../ui/layout)
(import ../ui/bar)
(import ../ui/text)
(import ../ui/list)
(import ../ui/panel)

(def seg lay/seg)

# --------------------------------------------------------------- the status

(def selection-copy-failed-hint
  "Copy failed: no clipboard path worked here. Shift+drag selects with the terminal's own selection")

(defn composer-draft "The composer's text." [model] (editor/value (model :editor)))

(defn- hang-column
  "Where LINE's rows past its first start: under its value when it reads
  `label  value' (a label, two or more blanks, then words), two past its own
  indent when it is indented (an option under its section); 0 when that is
  not inside the first half of WIDTH."
  [line width]
  (def at (if-let [[indent] (peg/match ~(* (some " ") ($) 1) line)]
            (+ indent 2)
            (if-let [m (peg/match ~(* (some (if-not "  " 1)) (some " ") ($)) line)] (m 0) 0)))
  (if (and (< at (/ width 2)) (< at (length line))) at 0))

(defn status-text-lines
  "TEXT's lines at WIDTH, each wrapped, a blank line kept; a `label  value'
  line's rows past its first hang under its value.  A word wider than a
  row (a path) breaks between its folders, not inside a name."
  [text width]
  (def width (max 1 width))
  (defn wrapped [t w] (theme/wrapped-lines t w :soft true))
  (mapcat (fn [line]
            (def w (wrapped line width))
            (def hang (if (> (length w) 1) (hang-column line width) 0))
            (cond (empty? w) @[""]
                  (zero? hang) w
                  (let [rest (string/trim (string/slice line (length (first w))))
                        pad (string/repeat " " hang)]
                    @[(first w) ;(map |(string pad $) (wrapped rest (- width hang)))])))
          (string/split "\n" text)))

(def status-lead "The gap between the cursor and a status over an empty composer." "  ")

(var answer-list-hook
  "(fn [model text title &named error-p keeps-draft]) opening TEXT too
  tall for the composer as a list (tui/dialog.janet's Answer picker);
  ERROR-P, a refusal or failure read whole; KEEPS-DRAFT, docked over the
  composer's draft, which stays in view under it."
  nil)

(defn active-status
  "The composer status while it stands, else the work under way last said
  (show-work), else nil: news stands its :for seconds (5 unless said), a
  note about a dialog, or work :only for one, while that dialog is open."
  [model]
  (def s (model :composer-status))
  (defn works? [s] (or (nil? (s :only)) (= (s :only) (model :dialog))))
  (if (and s
           (cond (s :work) (works? s)
                 (and (s :about) (not= (s :about) (model :dialog))) false
                 (s :stays) true
                 (s :held)
                 # Held under its draft; one with a window (the exit guard's) for that long only.
                 (and (= (s :draft) (composer-draft model))
                      (or (nil? (s :for)) (< (- (os/clock :monotonic) (s :born)) (s :for))))
                 (< (- (os/clock :monotonic) (s :born)) (or (s :for) 5))))
    s
    (let [work (last (filter works? (model :work-notes)))] (put model :composer-status work) work)))

(defn show-status
  "Say TEXT in the composer status (a failure with ERROR-P); nil or empty
  takes it down.  A failure or a several-line answer is held until the
  composer moves off the draft it was said over, and so is work under way
  (text ending in `…'); news stands 5 seconds.
  Text taller than the composer may grow opens as a searchable list titled
  TITLE (the Answer picker) while no dialog is open; under one it is cut to
  what fits, the last line saying how many lines were cut.  A several-line
  failure says its one-line summary in the Standard viewport (` · N more
  lines' after it), every line in Developer.  HELD holds any text so, a
  word about the draft itself standing under it.  AMBIENT news (a turn's
  end) is no answer to the open dialog: it leaves that dialog's keys be.
  WRAP: a one-line note whose end says what to do wraps to the rows it
  needs on a narrow window, as a failure does, rather than be cut there.
  ABOUT: the open dialog the note speaks of (Ctrl+F's answer on its
  height): it goes with that dialog, never left under the composer.
  WHILE-TURN: a word true only while a turn runs (a move refused until it
  stops): the turn's end takes it down.
  STAYS: held whatever is typed, until another status takes its place or
  Esc.
  OF: what a late answer is about, for one that must be read beside the
  answers about other things (an /undo's and an /export's path): coming
  before a key was pressed since such a one, it stands after it on its line.
  TEXT may be a function of MODEL giving it (a title cut to the status
  row's room, titled-status): it is asked again at the width the status is
  painted at, so a status cut on a narrow window shows whole on a wider
  one."
  [model text &named error-p title held ambient wrap about while-turn stays of]
  (def was (when of (active-status model)))
  (def unread (when (and was (was :of) (not= of (was :of)) (= (was :epoch) (or (model :key-epoch) 0)))
                (or (was :fit) (fn [_] (was :text)))))
  (def stays (or stays (and unread (was :stays))))
  (def text (if unread
              (let [said text] |(string (unread $) " · " (if (function? said) (said $) said)))
              text))
  (def fit (when (function? text) text))
  (def text (if fit (fit model) text))
  (def text (and (bytes? text) (string/trimr text)))
  (def text (if (and text error-p (not= :developer (model :tool-detail)))
              (let [[said hidden] (format/error-summary text)]
                (if (pos? hidden) (string said (lay/hidden-lines-text hidden)) text))
              text))
  (def width (m/composer-text-width (model :term-width)))
  (def lines (and text (pos? (length text)) (status-text-lines text width)))
  (cond
    (not lines)
    (put model :composer-status nil)
    # An answer of more lines than the composer may grow to, while no
    # dialog is open: a list titled TITLE, the Answer picker.  One line
    # that only wraps on a narrow window (a note) is no list to search: it
    # is cut below.  A refusal stays here, red, under the line put back to
    # fix (cut where it is painted): a sheet would hide that line.
    (and answer-list-hook (nil? (model :dialog)) (not error-p) (string/find "\n" text)
         (> (length lines) (m/composer-max-rows (model :term-height))))
    (do (put model :composer-status nil)
      (answer-list-hook model text (or title "Answer")))
    (put model :composer-status
         # The whole text: composer-status-lines cuts it to the window it is
         # painted on, so a note said on a short window fits again on a
         # wider one.  Work under way ("import: reading Claude Code…") stands
         # until its answer replaces it, however long that takes: that is
         # the caller's text ending in an "…", never a cut made to fit.
         @{:text text :fit fit :error-p (truthy? error-p) :wrap (truthy? wrap)
           :stays (truthy? stays) :held (truthy? (or held stays error-p (string/find "\n" text) (string/has-suffix? "…" text)))
           :draft (composer-draft model) :born (os/clock :monotonic) :epoch (or (model :key-epoch) 0)
           :ambient (truthy? ambient) :about about :while-turn (truthy? while-turn)
           :of of}))
  nil)

(defn unoccupied?
  "Whether the shell is free for a dialog nobody asked for just now: none
  open, and no draft the keys are going into.  FROM, the closed dialog its
  answer is for: the draft that one stood over is nothing typed since."
  [model &opt from]
  (and (nil? (model :dialog))
       (or (editor/empty-editor? (model :editor)) (= (composer-draft model) (get from :over-draft)))))

(defn fold-composer-pastes
  "TEXT, a command's line with its pastes in or what a refusal says of it,
  as typed: each stored paste's content its marker again
  (expand-composer-pastes undone)."
  [model text]
  (reduce (fn [text [id content]]
            # A command's words have their wide spaces plain (slash).
            (reduce |(string/replace-all $1 (string "[Paste #" id "]") $0) text [content (util/plain-spaced content)]))
          text (reverse (or (model :pastes) []))))

(defn say-late
  "TEXT as the answer to something asked a while ago: it shows under what
  has been typed since, and stays there as the typing goes on (or once a
  dialog opened since has closed) until Esc or another status.  TITLE and
  OF, as show-status's.  ABOUT, the dialog it was asked from: while that one is
  still open the answer is said there, and goes with it."
  [model text &named error-p title about of]
  (def there (and about (= about (model :dialog))))
  (show-status model text :error-p error-p :title title :wrap true :of of :about (when there about)
               :stays (not (or there (unoccupied? model)))))

(defn note-kept-line
  "The composer holds a command that did not run: the menu stays shut under
  it, and a command typed onto it runs alone (frame's submit)."
  [model]
  (def line (editor/value (model :editor)))
  (put model :suggestion-dismissed line)
  (put model :kept-line line))

(defn keep-line
  "Put LINE, a command as typed, back in an empty composer: a line that did
  not run is never lost.  A paste it carried is its marker again
  (fold-composer-pastes)."
  [model line]
  (when (empty? (editor/value (model :editor)))
    (history/replace-composer-text model (fold-composer-pastes model line))
    (note-kept-line model)))

(defn refuse-line
  "Say REFUSAL as a status sentence, its first letter up and no closing
  full stop, and put LINE, the command as typed, back in an empty composer
  to fix (keep-line); a command typed onto it
  (`/status' after `/export -h') runs alone.  The slash menu stays shut
  under it until the line is edited, as after Esc: Enter on the menu's
  row would only run it again.  WHILE-TURN, as show-status's.  INFO: the
  line answers a help request (`/think -h'), not a mistake: said in the
  plain status tone, held as a refusal is.  REFUSAL may be a function of
  the model, as show-status's text; STAYS, as show-status's."
  [model line refusal &named while-turn info stays]
  (keep-line model line)
  (def said |(util/capitalized (util/unstopped (string/trim (fold-composer-pastes model (string $))))))
  (show-status model (if (function? refusal) |(said (refusal $)) (said refusal))
               :error-p (not info) :held true :while-turn while-turn :stays stays)
  nil)

(defn show-work
  "Say TEXT, the work KEY this shell has under way (a clone, an import
  read), until called again with no TEXT.  Another status or a dialog takes
  its place a while; it is back once none stands, over an empty composer
  and under a draft."
  [model key &opt text]
  (def notes (filter |(not= key ($ :work)) (model :work-notes)))
  (when (= key (get (model :composer-status) :work)) (put model :composer-status nil))
  (when text
    # Ambient: no answer to a dialog opened over it, whose keys stay.
    (show-status model text :held true :ambient true)
    (array/push notes (put (model :composer-status) :work key)))
  (put model :work-notes notes)
  nil)

(defn status-width
  "The columns a status over MODEL's empty composer has for one of its lines."
  [model]
  (max 1 (- (m/composer-text-width (or (model :term-width) 80)) (length status-lead))))

(defn titled-status
  "LEAD, TITLE and TAIL as one status line: TITLE alone gives way, cut at a
  word with an … to the status row's room (at least 8 columns), so TAIL --
  what the user is to do -- is never the part cut.  BARE, the line without
  TITLE, is said instead where not even 8 columns of TITLE fit."
  [model lead title tail &opt bare]
  (def room (- (status-width model) (text/display-width lead) (text/display-width tail)))
  (if (and bare (< room 8))
    bare
    (string lead (text/clip-at-word title (max 8 room)) tail)))

(defn under-status-rows
  "The rows a status under MODEL's draft has: those the draft leaves of the
  rows the composer may grow to, at least one."
  [model]
  (max 1 (- (m/composer-max-rows (model :term-height)) (max 1 (editor/height (model :editor))))))

(defn status-fits?
  "Whether TEXT, said as a status that wraps (held, or :wrap), shows whole
  over MODEL's composer as it stands -- under its draft, or over it empty
  -- with no row cut to a count of more lines."
  [model text]
  (def height (model :term-height))
  (cond (not (m/shell-footer? height)) (<= (text/display-width text) (status-width model))
        (= "" (composer-draft model)) (<= (length (status-text-lines text (status-width model))) (max 1 (m/composer-max-rows height)))
        (<= (length (status-text-lines text (m/composer-text-width (or (model :term-width) 80)))) (under-status-rows model))))

(defn more-lines-text
  "The row a status cut at N lines left out ends on, in ROOM columns: the
  count, and that a click shows them where that fits."
  [n room]
  (def said (string "… " (util/plural n "more line")))
  (def hint (string said ": click to read"))
  (if (<= (text/display-width hint) room) hint said))

(defn- read-through?
  "Whether status S, saying SAID, is to be read through: a failure, an
  answer of several lines, or a note that ends in what to do (:wrap)."
  [s said]
  (truthy? (or (s :error-p) (s :wrap) (string/find "\n" said))))

(defn cut-row-text
  "SAID on one row of ROOM columns, and whether it was cut.  A note keeps
  the row for its words, cut at a word with an … (`Already in this…'): a
  click reads it all the same, and a hint there would take the very words
  that say what happened.  One meant to be READ through (read-through?)
  ends on that a click shows the rest -- ` click to read' where that
  leaves the words 12 columns, ` read' where it leaves them 8 -- unless
  the words alone, cut at a word, show half of SAID and with the hint
  would not."
  [said room &opt read]
  (def joined (string/join (status-text-lines said room) " "))
  (def half (/ (text/display-width joined) 2))
  (def alone (text/clip-at-word joined room))
  (def hint (when read
              (get (find (fn [[h least]] (>= (- room (text/display-width h)) least))
                         [[" click to read" 12] [" read" 8]]) 0)))
  (def words (when hint (text/clip joined (- room (text/display-width hint)))))
  (defn shown [cut] (dec (text/display-width cut)))
  (cond (<= (text/display-width joined) room) [joined false]
        (and hint (or (>= (shown words) half) (< (shown alone) half))) [(string words hint) true]
        [alone true]))

(defn- status-said "S's text, asked again of MODEL when it is a function of it." [model s]
  (if-let [fit (s :fit)] (string/trimr (fit model)) (s :text)))

(defn read-status-whole
  "Open the standing composer status whole in the Answer sheet, its line
  kept to fix under it, in view: what its cut row left out can be read
  beside the line it speaks of.  A refusal or failure is titled by the
  command it answers (`Error' under any other line) and keeps its danger
  tone; a one-line note (the exit guard's) is a `Note', an answer of
  several lines an `Answer'."
  [model]
  (when-let [s (and answer-list-hook (active-status model))]
    # It stays the composer's, under its line: the sheet's key row is not
    # given to a cut copy of the text the sheet shows whole.
    (put s :epoch -1)
    (def command (get (peg/match ~(* (any :s) (<- (* "/" (some (if-not :s 1))))) (or (s :draft) "")) 0))
    (def said (status-said model s))
    (def title (cond (s :error-p) (or command "Error") (string/find "\n" said) "Answer" "Note"))
    (answer-list-hook model said title :error-p (s :error-p)
                      :keeps-draft (pos? (length (composer-draft model))))
    true))

(defn composer-status-lines
  "[lines under status cut] of the status at WIDTH, or nil: every status over
  an empty composer, under a draft only a held one.  CUT: words of it are
  left out -- its last line says how many more lines there are, or a
  one-line note ends in an … -- and a click there reads it whole.  None
  while a panel docked over the draft
  shows the status whole (`read-status-whole')."
  [model width]
  (def s (active-status model))
  (def empty (= "" (composer-draft model)))
  (when (and s (or empty (s :held)) (not (get (model :dialog) :keeps-draft)))
    (def room (max 1 (- width (length status-lead))))
    # Over an empty composer it stands two cells past the cursor, so it
    # reads as a placeholder and not as text typed there: a one-line note
    # on one row, cut at a word with an … where the row ends.  A failure,
    # an answer of several lines, or a note that ends in what to do (:wrap)
    # wraps: it is read through.
    # Past the rows the composer may grow to, the lines are cut, the last
    # saying how many were left out; a one-row composer (a short window)
    # has no row for that: its row is the text, cut with an "…" and that a
    # click reads it where the row ends (its text stands past the box's
    # inset, as a draft's does).
    (def cap (max 1 (m/composer-max-rows (model :term-height))))
    (def lead (if empty status-lead ""))
    (def said (status-said model s))
    (def lines (cond (not empty) (status-text-lines said width)
                     (read-through? s said)
                     (map |(string status-lead $) (status-text-lines said room))
                     @[(string status-lead (text/clip-at-word said room))]))
    (def one (when (= 1 cap) (cut-row-text said (min room (status-width model)) (read-through? s said))))
    (def over (> (length lines) cap))
    # A note cut at a word to its one row is cut too.
    (def clipped (and empty (not (read-through? s said)) (> (text/display-width said) room)))
    [(cond one @[(string lead (one 0))]
           (not over) lines
           @[;(array/slice lines 0 (dec cap)) (string lead (more-lines-text (- (length lines) cap -1) (- width (length lead))))])
     (not empty) s (if one (one 1) (or over clipped))]))

(defn note-status-rows
  "Record on MODEL the composer rows its status asks for this frame (read
  by model/composer-visible-rows): the status's lines over an empty
  composer, the draft plus them under one (:status-under, read by
  model/draft-max-rows)."
  [model]
  (def columns (if (m/shell-footer? (model :term-height)) (m/composer-text-width (model :term-width)) (max 1 (- (model :term-width) 2))))
  (def [lines under] (or (composer-status-lines model columns) [nil false]))
  (put model :status-under under)
  (put model :status-rows
       (when lines (if under (+ (editor/height (model :editor)) (length lines)) (length lines)))))

# --------------------------------------------------------------- pastes

(defn- pasted-command
  "[HEAD REST] of TEXT, pasted into an empty composer, when it is a line the
  composer runs: the known command's word and a blank, or `!', and what
  follows it; else nil."
  [text]
  (if (string/has-prefix? "!" text)
    ["!" (string/slice text 1)]
    (when-let [[name args typed] (slash/parse-slash-input text)]
      (when (or (m/slash-commands name) (slash/known-name? name))
        [(string "/" typed " ") args]))))

(defn- held-by-marker?
  "Whether TEXT, pasted, goes into MODEL's composer as a marker: too long to
  show there, or opening an empty one with a `//' (a comment's), which as
  text would lose a slash as the command escape (slash/prompt-text)."
  [model text]
  (or (> (length text) keys/paste-collapse-max-chars)
      (> (inc (length (string/find-all "\n" text))) keys/paste-collapse-max-lines)
      (and (editor/empty-editor? (model :editor)) (not= text (slash/prompt-text text)))))

(defn attach-composer-paste
  "Insert pasted TEXT: verbatim when small, else a `[Paste #N] ' marker
  whose content is expanded at submit.  A command pasted whole keeps its
  word as text, only what follows it a marker, so Enter runs it.  True when
  anything landed."
  [model text]
  (def normalized (keys/normalize-pasted-text (or text "")))
  (def held (held-by-marker? model normalized))
  (def command (when (and held (editor/empty-editor? (model :editor))) (pasted-command normalized)))
  (when command (editor/insert (model :editor) (command 0)))
  (def normalized (if command (command 1) normalized))
  (when (pos? (length normalized))
    (if held
      (let [id (inc (model :paste-counter))]
        (put model :paste-counter id)
        (editor/insert (model :editor) (string "[Paste #" id "] "))
        (array/push (model :pastes) [id normalized])
        # The marker hides the size: the notice says what it holds.
        (let [n (inc (length (string/find-all "\n" (string/trimr normalized))))]
          (show-status model (string "[Paste #" id "] holds " n (if (= 1 n) " line" " lines")
                                     ", " (length normalized) " characters · sent whole")
                       :held true)))
      (editor/insert (model :editor) normalized))
    true))

(defn attach-composer-prompt
  "Put TEXT, a prompt the command line gave, in the composer exactly:
  verbatim when a paste would land unchanged, else a `[Paste #N]' marker
  whose stash is TEXT itself."
  [model text]
  (if (and (= text (keys/normalize-pasted-text text))
           (not (held-by-marker? model text)))
    (editor/insert (model :editor) text)
    (let [id (inc (model :paste-counter))]
      (put model :paste-counter id)
      (editor/insert (model :editor) (string "[Paste #" id "]"))
      (array/push (model :pastes) [id text]))))

(defn expand-composer-pastes
  "TEXT with every stored `[Paste #N]' marker replaced by its content, the
  blank put after a marker TEXT ends on gone with it."
  [model text]
  (def stash (model :pastes))
  (def peg (peg/compile ~(% (any (+ (* (/ (<- (* "[Paste #" (some :d) "]"))
                                       ,(fn [marker] (or (when-let [p (find |(= marker (string "[Paste #" ($ 0) "]")) stash)] (p 1))
                                                         marker)))
                                       (? (* " " -1)))
                                    (<- 1))))))
  (in (peg/match peg text) 0))

(defn clear-composer-attachments "Drop stored pastes and staged images after a submit consumed them." [model]
  (array/clear (model :pastes))
  (array/clear (or (model :pending-images) @[])))

# --------------------------------------------------------------- images

(def image-media-types
  "The picture types the clipboard is asked for, in order (Zig image_media_types)."
  ["image/png" "image/jpeg" "image/webp" "image/gif"])

(def image-max-bytes "The bytes one pasted picture may take: a provider's ceiling." (* 5 1024 1024))

(def mac-clipboard-png
  "The Mac pasteboard's image as base64 PNG, through osascript's JavaScript:
  a screenshot lands there as PNG, an image copied from Preview or a page
  as TIFF, which is re-encoded."
  `ObjC.import('AppKit'); var p = $.NSPasteboard.generalPasteboard; var d = p.dataForType('public.png');
if (d.isNil()) { var t = p.dataForType('public.tiff');
  if (!t.isNil()) d = $.NSBitmapImageRep.imageRepWithData(t).representationUsingTypeProperties($.NSBitmapImageFileTypePNG, $({})); }
d.isNil() ? '' : d.base64EncodedStringWithOptions(0).js`)

(defn- png-through-iend
  "PNG bytes cut after their IEND chunk: clipboard memory comes rounded up."
  [b]
  (var at nil)
  (each i (string/find-all "IEND" b) (set at i))
  (if (and at (<= (+ at 8) (length b))) (string/slice b 0 (+ at 8)) b))

(defn clipboard-picture
  "PICTURE as sys/clipboard-image answers it (the Windows clipboard read
  through its own calls) => [MEDIA-TYPE BASE64], or nil: the PNG a browser
  or the snipping tool puts there as it is; the first image file an
  Explorer copy names (image/facts reads its type); the bitmap a screenshot
  key leaves, its pixels written as PNG by WIC (sys/pixels-png), else by
  image/fit with the port's own deflate)."
  [picture]
  (when (and (indexed? picture) (= 2 (length picture)))
    (def [kind value] picture)
    (case kind
      :png (when (pos? (length value)) ["image/png" (util/base64-encode (png-through-iend value))])
      :files (some |(facts/pasted-image-file $ image-max-bytes) value)
      :dib (let [px (sys/dib-pixels value)
                 png (try (sys/pixels-png (px :width) (px :height) (px :channels) (px :data))
                          ([_] nil))]
             ["image/png" (util/base64-encode (or png (fit/pixels-png px)))]))))

(defn- command-output
  "The output of the first of ARGVS that exits 0 with some, trimmed; nil."
  [argvs]
  (var out nil)
  (each argv argvs
    (unless out
      (def r (try (util/run argv) ([_] nil)))
      (when (and r (zero? (r :code)))
        (def text (string/trim (string (r :out))))
        (unless (empty? text) (set out text)))))
  out)

(defn read-clipboard-image-base64
  "[MEDIA-TYPE BASE64] for the system clipboard's picture, or nil: a Mac
  answers PNG from its pasteboard; Windows reads its clipboard through its
  own calls (`clipboard-picture'); elsewhere wl-paste, then xclip, are
  asked for each type in turn, captured through base64."
  []
  (when (= :windows (os/which))
    (break (clipboard-picture (sys/clipboard-image))))
  (var found nil)
  (each media-type image-media-types
    (unless found
      (when-let [out (if (= :macos (os/which))
                       (and (= media-type "image/png")
                            (command-output [["osascript" "-l" "JavaScript" "-e" mac-clipboard-png]]))
                       (command-output [["sh" "-c" (string "wl-paste --type " media-type " 2>/dev/null | base64 -w0")]
                                        ["sh" "-c" (string "xclip -selection clipboard -t " media-type " -o 2>/dev/null | base64 -w0")]]))]
        (set found [media-type out]))))
  found)

(defn stage-composer-image
  "Stage one picture as a pending attachment of MODEL's next submit, behind
  an `[Image #N] ' marker typed where the caret is.  True."
  [model media-type base64]
  (unless (model :pending-images) (put model :pending-images @[]))
  (editor/insert (model :editor) (string "[Image #" (inc (length (model :pending-images))) "] "))
  (array/push (model :pending-images) [media-type base64])
  true)

(defn paste-clipboard-image
  "Stage the system clipboard's picture in MODEL's composer, read off the
  loop (a model no loop runs reads it at once); says so when there is none."
  [model]
  (def then (fn [model found]
              (if (and (indexed? found) (= 2 (length found)))
                (stage-composer-image model ;found)
                (show-status model "No image on the clipboard"))
              [model nil]))
  (if-let [prog (model :program)]
    (ev/go (fn [] (program/send prog @{:type :off-loop :then then
                                       :value (try (read-clipboard-image-base64) ([_] nil))})))
    (then model (read-clipboard-image-base64)))
  true)

(defn pasted-image-file
  "TEXT, a paste, when it is nothing but the path of an image file:
  [MEDIA-TYPE BASE64], else nil (image/facts's pasted-image-file)."
  [text]
  (facts/pasted-image-file text image-max-bytes))

(defn composer-content
  "The start_turn content for TEXT with MODEL's staged pictures: the text
  item, then an image item each; nil while none is staged."
  [model text]
  (def images (or (model :pending-images) []))
  (unless (empty? images)
    @[@{"type" "text" "text" text}
      ;(map (fn [[media-type data]] @{"type" "image" "source" @{"type" "base64" "media_type" media-type "data" data}})
            images)]))

# ---------------------------------------------------------- the @ file lane

(def dropdown-max-rows "Suggestion rows the dropdown shows." 8)
(def file-suggestions-max
  "Rows the @ lane ranks: more than the dropdown shows, it scrolls to them." 64)

(defn composer-token
  "[start filter] of the @ token the caret ends, or nil."
  [model]
  (def ed (model :editor))
  (def line ((ed :lines) (ed :row)))
  (def col (ed :col))
  (var s col)
  (while (and (pos? s) (not (theme/blank-byte? (in line (dec s))))) (-- s))
  (def sigil (lanes/composer-sigil model "file"))
  (when (and sigil (< s col) (= (sigil 0) (in line s)))
    [s (string/slice line (inc s) col)]))

(var catalog-source
  "Where the @ lane's files in a FOLDER come from: the workspace walked (a
  test sets its own)."
  (fn [folder] (keys/workspace-file-catalog folder)))

(defn path-token-parts
  "[folder-text fragment] of an @ FILTER that names a path outside the
  catalog's own fuzzy search -- one starting /, ~, ./ or ../ -- split at
  its last slash; nil for any other filter."
  [filter]
  (def f (if (= filter "~") "~/" filter))
  (when (or (string/has-prefix? "/" f) (string/has-prefix? "~/" f)
            (string/has-prefix? "./" f) (string/has-prefix? "../" f))
    (def cut (inc (last (string/find-all "/" f))))
    [(string/slice f 0 cut) (string/slice f cut)]))

(var path-listing-source
  "Where an @ path token's folder entries come from (a test sets its own)."
  (fn [folder] (keys/path-listing folder)))

(defn path-suggestions
  "The @ lane's rows for a path FILTER (see path-token-parts): the named
  folder's entries the fragment starts (else fuzzy-matches), folders first
  with their slash, dot names only for a dot fragment; nil when FILTER is
  no path.  A relative path is read from BASE, the session's folder."
  [typed base]
  (when-let [[folder-text frag] (path-token-parts typed)]
    (def folder (util/resolve-path folder-text base))
    (def entries (or (try (path-listing-source folder) ([_] nil)) @[]))
    (def low (string/ascii-lower frag))
    (def shown (filter |(or (string/has-prefix? "." low) (not (string/has-prefix? "." ($ 0)))) entries))
    (def starts (filter |(string/has-prefix? low (string/ascii-lower ($ 0))) shown))
    (def picked (if (or (empty? frag) (not (empty? starts)))
                  starts
                  (map |($ 1) (sort-by |(- ($ 0))
                                       (seq [e :in shown :let [s (keys/search-score frag [(e 0)])] :when s] [s e])))))
    (def ordered (if (empty? frag) (array/concat (filter |($ 1) picked) (filter |(not ($ 1)) picked)) picked))
    (seq [[name folder?] :in (array/slice ordered 0 (min 64 (length ordered)))]
      (string folder-text name (if folder? "/" "")))))

(defn- path-depth [p] (length (string/find-all "/" p)))

(defn- ranked-paths
  "SCORED [score path] pairs best first; ties shallow first, then by name:
  Janet's sort is not stable, so a tie left alone comes out scrambled."
  [scored]
  (map |($ 1) (sort (array ;scored)
                    (fn [[sa a] [sb b]]
                      (cond (not= sa sb) (> sa sb)
                            (not= (path-depth a) (path-depth b)) (< (path-depth a) (path-depth b))
                            (< (string/ascii-lower a) (string/ascii-lower b)))))))

(defn file-suggestions
  "The @ lane's rows for FILTER: [path ...] ranked by the search score,
  the catalog walked afresh for each token and when it is seconds old.  A
  filter naming a path (/, ~, ./, ../) lists that folder instead.  Both
  read the session's folder, where its tools run, not the shell's."
  [model filter]
  (def folder (m/session-directory model))
  (when-let [rows (path-suggestions filter folder)] (break rows))
  # A fresh @ (nothing typed after it yet) walks again, and so does a
  # catalog seconds old: files made since, by hand or by a turn, are offered
  # and files since removed are not.  So does one walked in another folder
  # (a session resumed or switched to that works elsewhere).
  (def now (os/clock :monotonic))
  (when (or (nil? (model :file-catalog)) (empty? filter)
            (not= folder (model :file-catalog-folder))
            (> (- now (or (model :file-catalog-at) 0)) 3))
    (put model :file-catalog (try (catalog-source folder) ([_] @[])))
    (put model :file-catalog-folder folder)
    (put model :file-catalog-at now))
  (def scored (seq [p :in (model :file-catalog)
                    :let [s (if (empty? filter) 0 (keys/search-score filter [p]))]
                    :when s]
                [s p]))
  (def ranked (ranked-paths scored))
  (array/slice ranked 0 (min file-suggestions-max (length ranked))))

(defn- editor-at-end? [ed]
  (and (= (ed :row) (dec (length (ed :lines)))) (= (ed :col) (length (last (ed :lines))))))

(defn- slash-current-value
  "What command ENTRY sets, as it stands now on MODEL's target -- the model
  for /models, the effort for /think -- or nil."
  [model e]
  (def t (or (model :target) {}))
  (def v (case (e :name) "models" (t "model") "think" (t "effort")))
  (when (and (string? v) (pos? (length v))) v))

(defn slash-suggestion-rows
  "The slash lane's rows for the composer's TEXT: one per catalog entry
  whose name or alias the typed /prefix starts, nil when none."
  [model text]
  (when-let [entries (slash/suggestions text)]
    # Past the slash, any blanks before it (` /sta') left out.
    (def typed (string/slice text (inc (string/find "/" text))))
    (unless (empty? entries)
      (seq [e :in entries]
        (def alias (find |(string/has-prefix? (string/ascii-lower typed) $) (e :aliases)))
        (def via (if (and alias (not (string/has-prefix? (string/ascii-lower typed) (e :name)))) alias nil))
        @{:source :slash :entry e :text (slash/command-label e)
          # What Tab writes: the alias the typed prefix matched, as the ghost
          # promises, else the /name.
          :completion (string "/" (or via (e :name)))
          :alias (if (empty? (e :aliases)) "" (string/join (map |(string "/" $) (e :aliases)) ", "))
          # The alias the typed prefix matched: kept where the others give way,
          # the reason the row is offered.
          :via (when via (string "/" via))
          # A setting's command leads with its value now, as prime's menu does.
          :detail (if-let [v (slash-current-value model e)] (string v " · " (e :description)) (e :description))
          :remainder (let [n (or via (e :name))]
                       (if (string/has-prefix? (string/ascii-lower typed) n) (string/slice n (length typed)) ""))
          # The typed text in the case Tab writes it, painted under the ghost.
          :typed-as (string "/" (string/ascii-lower typed))}))))

(defn- hole-names
  "The names command E's placeholder HOLE stands for after its words WORDS,
  where they are known, read where its refusal reads them: a theme's
  (`/themes [THEME]'), a chat channel's (`setup [CHANNEL]'), an agent's
  (`/import [AGENT]'), a profile's or its verbs (`/profile [NAME|VERB]',
  `/profile switch NAME', the running profile left out where the verb
  refuses it, none for the new name `create' takes), a snapshot's
  (`/snapshots switch NAME'); else nil."
  [e hole words]
  (case hole
    "THEME" (themes/theme-catalog)
    "CHANNEL" (map first cs/offered)
    "AGENT" (worlds/world-names)
    "VERB" (when (= "profile" (e :name)) (profiles/profile-verb-names))
    "NAME" (case (e :name)
             "profile" (unless (= words "create")
                         (def refused (case words "switch" [(paths/profile-name)] "delete" [(paths/profile-name) "default"] []))
                         (filter |(not (index-of $ refused)) (try (profiles/profile-names) ([_] @[]))))
             "snapshots" (try (images/saved-image-names) ([_] nil)))))

(defn- arg-forms
  "slash/arg-choices of command E, /profile's VERB placeholder spelled out
  as each verb and the first word its arguments take (`switch NAME',
  `export NAME PATH [--whole]', `list'), read from the verb table its help
  prints."
  [e]
  (mapcat (fn [[words more hole rest]]
            (if (and (= "profile" (e :name)) (= "VERB" hole) (empty? words))
              (seq [v :in profiles/profile-verbs :when (not (v :internal))
                    :let [taken (v :arguments)
                          arg (first (util/words (or taken "")))]]
                [(v :name) (truthy? arg) (when arg (string/trim arg "[]")) (when arg taken)])
              [[words more hole rest]]))
          (slash/arg-choices e)))

(defn- typed-command
  "The entry the command word NAME runs as: its name or an alias, else the
  one entry its first letters begin alone (`theme' -> /themes), as submit
  runs it."
  [name]
  (or (slash/find-command name) (slash/begun-entry name)))

(defn arg-suggestion-rows
  "The slash lane's rows for a command's fixed words: the composer's TEXT a
  command's /name, a blank and the first letters of one of the words its
  usage writes out (`/details d', `/usage 7') or of a name its placeholder
  stands for (`/themes ko', `/gateway setup t'), one row per word they
  begin; nil when none.  TEXT ending in a blank (`/details ', `/gateway
  setup ') offers every word that can follow, once Tab has asked for them
  there (open-arg-menu)."
  [model text]
  (def blank (index-of (last text) [32 9 10 13]))
  (when-let [[typed-name said] (and (or (not blank) (= (model :arg-menu) text)) (slash/parse-slash-input text))
             e (and (or blank (not (empty? said))) (typed-command typed-name))]
    # A name begun alone (`/theme k') completes as the command Enter runs
    # (`/themes Komorebi'), by the name or alias the letters began.
    (def name (if (slash/find-command typed-name) typed-name (slash/begun-name e typed-name)))
    # The words typed after the name, a blank ending them kept: what
    # follows it is the next word's.
    (def partial (if (and blank (not (empty? said))) (string said " ") said))
    (def typed (string/ascii-lower partial))
    # A placeholder's names follow its words once they are typed whole.
    (def choices (distinct (seq [[words more hole] :in (arg-forms e)
                                 :let [lead (if (empty? words) "" (string words " "))
                                       names (when (string/has-prefix? lead typed) (hole-names e hole words))]
                                 c :in (if names (map |[(string lead $) false] names) (if (empty? words) [] [[words more]]))]
                             c)))
    (def rows (seq [[word more] :in choices
                    :let [w (string/ascii-lower word)]
                    :when (and (string/has-prefix? typed w) (or more (not= typed w)))]
                # The command as typed, an alias say (`/compact half').
                (def line (string "/" name " " word))
                @{:source :slash :text line :completion line :words more :detail "" :alias ""
                  :remainder (string/slice word (length partial))
                  # The typed letters in the case Tab writes them, painted
                  # under the ghost (`/THEMES KO' reads `/themes Ko').
                  :typed-as (string "/" name " " (string/slice word 0 (length partial)))}))
    (unless (empty? rows) rows)))

(defn open-arg-menu
  "Tab over a draft ending in a blank after a command's name or its words
  (`/details ', `/gateway setup '), no menu open: open one with every word
  that can follow.  True when it opened."
  [model]
  (def text (composer-draft model))
  (when (and (editor-at-end? (model :editor)) (pos? (length text)) (index-of (last text) [32 9]))
    (put model :arg-menu text)
    (if (arg-suggestion-rows model text)
      (do (put model :suggestion-selection 0) true)
      (do (put model :arg-menu nil) nil))))

(defn composer-suggestions
  "The dropdown's rows for the composer's live text, or nil: the slash
  catalog owns a `/` draft outright, the @ file lane takes the rest."
  [model]
  (def text (composer-draft model))
  # A history walk owns the arrows: a past `/' line it lands on opens no
  # menu over them until the line is edited.
  (unless (or (= (model :suggestion-dismissed) text) (model :dialog) (model :history-index))
    (or (slash-suggestion-rows model text)
        (and (editor-at-end? (model :editor)) (arg-suggestion-rows model text))
        (when-let [[lane token] (and (editor-at-end? (model :editor)) (lanes/composer-active-lane model text))]
          (def rows (lanes/lane-token-suggestions model lane token text))
          (unless (empty? rows) (array/slice rows 0 (min (length rows) 64))))
        (when-let [[_ filter] (composer-token model)]
          (def rows (file-suggestions model filter))
          (unless (empty? rows)
            (seq [p :in rows]
              @{:source :file :text (string (lanes/composer-sigil model "file") p) :path p :detail "" :alias ""
                :remainder (if (string/has-prefix? filter p) (string/slice p (length filter)) "")}))))))

(defn selected-suggestion "The highlighted row of the live lane, else nil." [model]
  (when-let [rows (composer-suggestions model)]
    (rows (% (or (model :suggestion-selection) 0) (length rows)))))

(defn accept-suggestion
  "Complete the highlighted row: a slash row rewrites the composer with its
  /name (the alias typed, when only an alias matched), or with its command
  and the fixed word picked, and a space when it takes words, an @ row replaces the token with its path and a
  space (a folder's path, ending in a slash, none: its entries follow).  True when one was accepted."
  [model]
  (when-let [pick (selected-suggestion model)]
    (def ed (model :editor))
    (case (pick :source)
      # A command that takes words gets a space after its name, so the
      # words typed next are its own and its usage ghosts at once; a space
      # typed there next is not doubled (frame), as after an @ row.
      # A command's fixed word gets one when more follow it (`switch NAME').
      :slash (let [words (or (get-in pick [:entry :args]) (pick :words))]
               (editor/reset ed)
               (editor/insert ed (if words (string (pick :completion) " ") (pick :completion)))
               (put model :auto-space (when words [(ed :row) (ed :col) (ed :epoch)])))
      # A lane row replaces the token after its sigil with its text and a space.
      :lane (let [line ((ed :lines) (ed :row))
                  start (max 0 (- (ed :col) (length (pick :replace))))]
              (put (ed :lines) (ed :row) (string (string/slice line 0 start) (string/slice line (ed :col))))
              (put ed :col start)
              (put ed :epoch (inc (ed :epoch)))
              (editor/insert ed (string (pick :text) " ")))
      (when-let [[start _] (composer-token model)]
        (def line ((ed :lines) (ed :row)))
        (put (ed :lines) (ed :row) (string (string/slice line 0 (inc start)) (string/slice line (ed :col))))
        (put ed :col (inc start))
        (put ed :epoch (inc (ed :epoch)))
        # A folder row keeps the menu open on that folder's entries: no space.
        (editor/insert ed (if (string/has-suffix? "/" (pick :path)) (pick :path) (string (pick :path) " ")))
        # Where the space it added ends: a space typed there next is not doubled (frame).
        (put model :auto-space (unless (string/has-suffix? "/" (pick :path)) [(ed :row) (ed :col) (ed :epoch)]))))
    (put model :suggestion-selection 0)
    true))

(defn- dropdown-visible
  "How many of COUNT suggestion rows the menu shows at this window's
  height (a row under them is its padding), or nil when it has no room."
  [model count]
  (def height (model :term-height))
  # A short boxed shell leaves the band a row or two: the menu takes 4
  # rows at least all the same (the column drops its top, the header
  # first), so it never vanishes while it still drives the draft.
  # Short of rows (and on the landing, which heads no session) it borrows
  # the header's, and footed the band's too (tui/model lends them), so a
  # short window lists more than four, a taller one never fewer.  Under
  # 8 rows it keeps one row and its padding at least, under the one-row
  # composer, the rows over it (the column drops them) given up: a menu
  # the keys move and Enter takes is never one out of sight.
  (def want (inc (min count dropdown-max-rows)))
  (def rows (m/composer-visible-rows model))
  (def room (max 0 (+ (- height (m/shell-overhead height rows) 1) (m/menu-lent-rows model want))
                 (if (m/shell-footer? height) (min 4 (- height 8)) (min 2 (- height rows 2)))))
  (def panel (min want room))
  (when (>= panel 2) (dec panel)))

(defn composer-dropdown-key
  "Move the dropdown's selection for :up / :down (:page-up /
  :page-down a page, :first / :last an end), accept for :tab.  True
  when the key was the dropdown's."
  [model key]
  (when-let [rows (composer-suggestions model)]
    (def n (length rows))
    (def sel (or (model :suggestion-selection) 0))
    # A short window's menu shows fewer than eight.
    (def page (or (dropdown-visible model n) dropdown-max-rows))
    (case key
      :up (do (put model :suggestion-selection (% (+ sel n -1) n)) true)
      :down (do (put model :suggestion-selection (% (inc sel) n)) true)
      # A page is the rows the menu shows; it stops at an end, as a picker's does.
      :page-up (do (put model :suggestion-selection (max 0 (- sel page))) true)
      :page-down (do (put model :suggestion-selection (min (dec n) (+ sel page))) true)
      :first (do (put model :suggestion-selection 0) true)
      :last (do (put model :suggestion-selection (dec n)) true)
      :tab (accept-suggestion model))))

(defn composer-ghost-remainder
  "The selected row's remainder past the typed text, dim after the caret
  while it sits at the end of the text, or nil.  With no row, a command
  word and a blank typed (`/think ') ghost the words it takes, as its
  usage line names them (`[EFFORT]'), until the first is typed; after a
  word that takes more (`/snapshots rename '), what follows that one
  (`NAME NEW')."
  [model]
  (def ed (model :editor))
  (def draft (composer-draft model))
  (when (and (pos? (length draft)) (editor-at-end? ed))
    (if-let [pick (selected-suggestion model)]
      (let [r (pick :remainder)]
        (when (pos? (length r)) r))
      (when-let [[name args] (and (index-of (last draft) [32 9]) (slash/parse-slash-input draft))
                 e (typed-command name)]
        (if (empty? args) (e :args)
          (when-let [form (find |(= (string/ascii-lower args) ($ 0)) (arg-forms e))]
            (form 3)))))))

(defn- ghost-typed
  "LINE, the draft's row the ghost follows, as it is painted: a slash row's
  typed letters in the case Tab writes them (`/SE' reads `/se' before its
  `ssions'), so the row reads what Tab will write."
  [model line]
  (def as (get (selected-suggestion model) :typed-as))
  (if (and as (= (string/ascii-lower line) (string/ascii-lower as))) as line))

(defn suggestion-hotkey
  "The chord ROW's command also answers to, or nil."
  [model row]
  (when-let [e (row :entry)
             # Lowercase, as the footer's and the status line's key chips say it.
             chord-text (or (when-let [action (e :keybind)
                                       chord (first (get (model :keymap) action []))]
                              (keys/key-chord-label chord))
                            (keys/keybind-line-label (model :keymap) (string "/" (e :name))))]
    (string/ascii-lower chord-text)))

(defn dropdown-rows
  "The suggestion panel docked under the composer: the windowed rows (eight
  at most) on the composer's surface, the completion target in the
  command-word tone, the selected row's description brightened, a hotkey
  lane at the right, then one padding row."
  [model width bg]
  (when-let [rows (composer-suggestions model)]
    (def count (length rows))
    (when-let [visible (dropdown-visible model count)]
      (def sel (% (or (model :suggestion-selection) 0) count))
      # The window holds still while the highlight moves inside it, and is
      # pulled just far enough when the highlight leaves it, as a list
      # dialog's: Up from the bottom row moves the highlight, not the list.
      (def top (list/scroll-offset count sel (or (first (model :dropdown-window)) 0) visible))
      (def window (array/slice rows top (+ top visible)))
      # The rows on screen, for the pointer (tui/mouse) and the next
      # paint's window: the first index shown, how many.
      (put model :dropdown-window [top visible])
      (def margin (m/composer-left-margin (model :term-height)))
      (def indent (m/composer-text-indent (model :term-height)))
      # Under the box, its width; under a short window's one row, which
      # has no box and spans the window, the window's: one frame either way.
      (def box (if (m/shell-footer? (model :term-height)) (m/composer-box-width width) (- width margin)))
      (def surface (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone :user-block) :bg)))
      (def scrolls (> count visible))
      (def names-width (max 0 ;(map |(theme/text-display-width ($ :text)) rows)))
      # The scroll rail's lane keeps two blanks each side; a menu too narrow
      # for its names beside them keeps one before the rail and none after
      # (20 columns: `/sessions' whole, not `/sessio…').
      (def rail-pad (if (< (- box 5 (max 0 (- indent 2)) 2) names-width) [0 1 0 0] [0 2 0 2]))
      # A short window's box spans to the window's edge, so a menu there that
      # does not scroll keeps the rail's right blanks itself: its keys end
      # where they do while it scrolls, and where a tall window's box ends.
      (def room (- box (cond scrolls (+ 1 (rail-pad 1) (rail-pad 3))
                             (m/shell-footer? (model :term-height)) 0
                             (rail-pad 3))))
      (def keyed (map |(suggestion-hotkey model $) rows))
      (def keyed-width (max 0 ;(map |(if $ (theme/text-display-width $) 0) keyed)))
      # The keys give way before a name is cut: a narrow menu shows
      # `/sessions' whole and no `ctrl+s', not `/…  ctrl+s'.
      (def keys-fit (>= (- room (+ 2 keyed-width) (max 0 (- indent 2)) 2) names-width))
      (def all-hotkeys (if keys-fit keyed (map (fn [_] nil) keyed)))
      (def hotkeys (array/slice all-hotkeys top (+ top visible)))
      (def key-width (if keys-fit keyed-width 0))
      (def text-room (max 1 (- room (if (pos? key-width) (+ 2 key-width) 0))))
      # A file's path too long for the menu keeps its name: the folders
      # between give way (`@packages/…/sidebar/Item.tsx').
      (defn row-label [r room]
        (if (and (= :file (r :source)) (r :path) (> (theme/text-display-width (r :text)) room))
          (let [sigil (string/slice (r :text) 0 (- (length (r :text)) (length (r :path))))]
            (string sigil (text/clip-path (r :path) (max 8 (- room (theme/text-display-width sigil))))))
          (r :text)))
      # The aliases a row names: all of them, or where they give way, only
      # the one its typed prefix matched (`/tree (/checkpoints)').
      (defn alias-shown [r aliases] (if (and aliases (pos? (length (r :alias)))) (r :alias) (r :via)))
      (defn label-width* [r aliases] (+ (theme/text-display-width (r :text))
                                        (if-let [a (alias-shown r aliases)] (+ 3 (theme/text-display-width a)) 0)))
      # Measured over every row, not the window: the columns hold still
      # while the menu scrolls.
      (defn widest-of [aliases] (max 0 ;(map |(label-width* $ aliases) rows)))
      (defn detail-room [aliases] (- text-room (max 0 (- indent 2)) 2 (widest-of aliases) 2))
      # Narrow, the aliases go before the descriptions are cut to a word,
      # and a description with no room to say anything goes whole.
      # The aliases stay only where they cost no description a word: all of
      # the widest fits beside them, or as much as fits without them.  A
      # wider window never shows less of a description than a narrower one.
      (def detail-widest (max 0 ;(map |(theme/text-display-width (or ($ :detail) "")) rows)))
      (def aliases (>= (detail-room true) (min detail-widest (detail-room false))))
      (def details (>= (detail-room aliases) 12))
      (defn label-width [r] (label-width* r aliases))
      (def widest (widest-of aliases))
      # The text column as wide as its widest row with a key asks, no wider:
      # on a wide window the keys sit by the words they go with, the slack
      # after them.  A row with no key runs on past them (its :width below),
      # so one long description far down the list moves no key.
      (def key-rows (let [k (seq [[i r] :pairs rows :when (get all-hotkeys i)] r)] (if (empty? k) rows k)))
      (def text-width (min (+ (max 0 (- indent 2)) 2 widest 2
                              (max 0 ;(map |(theme/text-display-width (or ($ :detail) "")) key-rows)))
                           text-room))
      (def body
        (seq [[i r] :pairs window]
          (def selected (= (+ top i) sel))
          (def target [:suggestion (+ top i)])
          (def gap (+ 2 (- widest (label-width r))))
          (def h (get hotkeys i))
          (def lane (if (pos? key-width) (+ 2 key-width) 0))
          (layout/row {}
            (bar/node {:left [(seg :text (string (lay/spaces (max 0 (- indent 2))) (if selected (string list/selected-mark " ") "  ")) :tone (if selected :dialog-accent :user-block) :target target)
                              (seg :text (row-label r (- text-width (max 0 (- indent 2)) 2)) :tone :syntax-command :target target)
                              ;(if-let [a (alias-shown r aliases)] [(seg :text (string " (" a ")") :tone :muted :target target)] [])
                              (seg :text (lay/spaces gap) :tone :user-block :target target)
                              (seg :text (if details (r :detail) "") :tone (if selected :user-block :muted) :target target)]
                       # A row with no key takes the key lane and the slack for its words.
                       :width (if h text-width (+ text-room lane))})
            # A row with a key keeps the lane (two columns of lead), so its
            # description never runs into the key and all cut at one column.
            ;(if (and h (pos? key-width))
               [(bar/node {:left [(seg :text (string (lay/spaces (+ 2 (- key-width (theme/text-display-width (or h ""))))) (or h ""))
                                       :tone :muted)]
                           :width (+ 2 key-width)})]
               [])
            (bar/node {:left []}))))
      # The rows on the composer's surface, under the box; the rail's lane
      # at their right while they scroll, then a padding row.
      (layout/strings
        (layout/row {:pad [0 0 0 margin]}
          (layout/row {:ground surface :width box}
            (layout/column {:width :grow} ;body (bar/node {:left []}))
            ;(if scrolls
               [(layout/row {:width (- box room) :pad rail-pad}
                  (panel/rail {:visible visible :total count :offset top :thumb (seg :text "▐" :tone :muted)}))]
               [])))
        width (inc visible) :pen (lay/pen bg)))))

# ------------------------------------------------------------- the todo tray

(def todo-tray-max-rows "Item rows the todo tray shows, its +N more row among them." 5)

(defn todo-tray-window
  "The items of ITEMS the tray shows in CAP rows, as [start end hidden]:
  all when they fit, else CAP - 1 of them from the one before the item in
  progress (else before the first not done), HIDDEN the rest, for the
  +N more row."
  [items cap]
  (def n (length items))
  (if (<= n cap) [0 n 0]
    (let [k (max 1 (dec cap))
          focus (or (find-index |(= :in-progress ($ :status)) items)
                    (find-index |(not= :done ($ :status)) items) 0)
          start (max 0 (min (- n k) (dec focus)))]
      [start (+ start k) (- n k)])))

(defn- todo-item-set "The texts of ITEMS, the set a fold of the tray holds for." [items]
  (sorted (map |($ :text) items)))

(defn todo-tray-folded?
  "Whether a click on the tray's heading folded MODEL's todo list to the
  heading.  The fold is the list's: one with a different item set lets it go."
  [model]
  (def folded (model :todos-folded))
  (def items (or (get-in model [:state :todos]) []))
  (cond (nil? folded) false
        (deep= folded (todo-item-set items)) true
        (do (put model :todos-folded nil) false)))

(defn toggle-todo-tray "Fold the todo tray to its heading, or unfold it." [model]
  (put model :todos-folded (unless (todo-tray-folded? model)
                             (todo-item-set (or (get-in model [:state :todos]) []))))
  model)

(defn todo-tray-rows
  "The session's todo list docked over the composer while an item is not
  done: a Todos done/total heading, then a row an item -- ✓ done muted, ▸
  in progress in the tool tone, ○ pending -- collapsed around the item in
  progress with +N more, in at most ROOM rows (none under 2, nor under 3
  for a list of more than one).  Folded (todo-tray-folded?) the heading
  alone, `Todos 1/4 ▸', in one row.  The heading lights in the disclosure
  hover tone while the pointer rests on it (:tray-hover).  Painted rows, or
  nil while nothing is left to do."
  [model width bg room]
  (def items (or (get-in model [:state :todos]) []))
  (def done (count |(= :done ($ :status)) items))
  (def folded (todo-tray-folded? model))
  (def cap (if folded 0 (min todo-tray-max-rows (dec room))))
  # One row under the heading holds a one-item list, not a row and +N more.
  (when (and (< done (length items))
             (if folded (pos? room) (and (pos? cap) (or (<= (length items) cap) (>= cap 2)))))
    (def height (model :term-height))
    (def [start end hidden] (if folded [0 0 0] (todo-tray-window items cap)))
    (def lead (max 0 (- (+ (m/composer-left-margin height) (m/composer-text-indent height)) 2)))
    (defn item-bar [it]
      (def [glyph glyph-tone text-tone]
        (case (it :status) :done ["✓ " :muted :muted] :in-progress ["▸ " :tool :tool] ["○ " :muted :foreground]))
      (bar/node {:left [(seg :text glyph :tone glyph-tone) (seg :text (it :text) :tone text-tone)]}))
    (def body @[;(map item-bar (array/slice items start end))])
    (when (pos? hidden) (array/push body (bar/node {:left [(seg :text (string "  +" hidden " more") :tone :muted)]})))
    (layout/strings
      (panel/panel {:pad [0 (max 0 (- width (m/composer-left-margin height) (m/composer-box-width width))) 0 lead]
                    :heading (let [lit (model :tray-hover)]
                               (bar/node {:left [(seg :text "Todos" :tone (if lit :disclosure-hover :title))
                                                 (seg :text (string " " done "/" (length items)) :tone (if lit :disclosure-hover :muted))
                                                 (seg :text (if folded " ▸" " ▾") :tone (if lit :disclosure-hover :muted))]}))}
        ;body)
      width (inc (length body)) :pen (lay/pen bg))))

# ------------------------------------------------------------- the box

(defn- draft-answers-question?
  "Whether DRAFT names a choice of MODEL's oldest open question, by number
  or words (frame's submit answers it then)."
  [model draft]
  (when-let [q (first (or (model :questions) []))]
    (def t (string/trim draft))
    (def n (scan-number t))
    (def choices (or (q "choices") []))
    (truthy? (or (and (int? n) (get choices (dec n)))
                 (find |(= (string/ascii-lower $) (string/ascii-lower t)) choices)))))

(defn steer-key-segs
  "Enter steers, the queue key queues: filled caps before their verbs; a
  draft naming an open question's choice answers it; a command line (a
  slash command, or `!' and what runs here) runs at once on either key,
  and the /exit the guard put back quits.  A command line its refusal
  stands under offers no key: Enter would only say that refusal again."
  [model]
  (def draft (editor/value (model :editor)))
  (def refused (when-let [s (active-status model)] (and (s :error-p) (= (s :draft) draft))))
  (mapcat (fn [[action verb]]
            (if-let [chord (first (get (model :keymap) action []))]
              [(seg :text (string " " (string/ascii-lower (keys/key-chord-label chord)) " ") :tone :key-chip)
               (seg :text (string " " verb "  ") :tone :muted)]
              []))
          (cond
            (draft-answers-question? model draft) [[:submit "answer"]]
            (and (model :exit-armed-at) (= draft (model :exit-armed-line))) [[:submit "quit"]]
            (or (slash/parse-slash-input draft) (string/has-prefix? "!" draft)) (if refused [] [[:submit "run"]])
            [[:submit "steer"] [:submit-turn-queue "queue"]])))

(defn view-key-segs
  "An empty draft's reminder of the viewport key: `ctrl+o developer view'
  in Standard, `ctrl+o standard view' in Developer; none without a chord."
  [model]
  (if-let [chord (first (get (model :keymap) :toggle-viewport []))]
    # A click on it is the key: the view it names.
    (let [to (if (= :developer (model :tool-detail)) "standard" "developer")
          link [:command (string "details " to)]]
      [(seg :text (string (string/ascii-lower (keys/key-chord-label chord)) " ") :tone :muted :link link)
       (seg :text (string to " view  ") :tone :muted :dim true :link link)])
    []))

(defn draft-token-spans
  "Each visible row of ED's draft, its prompt tokens (prompt-highlight.janet)
  as [START END TONE] on the drawn row's bytes: found on the whole logical
  line and cut to the row, so a token a wrap splits colours on both rows."
  [ed]
  (seq [r :in (editor/visible-ranges ed)]
    (if-let [[line from to row] r]
      (seq [[s e tone] :in (hl/clip-spans (hl/prompt-spans line :command (zero? row)) from to)
            :let [drawn (fn [n] (length (editor/drawn-text line from (+ from n))))]]
        [(drawn s) (drawn e) tone])
      [])))

(defn- out-of-view-mark
  "The mark a draft's view puts at its first row's start (ARROW `↑') or
  its last row's end (`↓'): the arrow and N, the lines wholly out of view
  that side, with an … where the row's line goes on out of view (CUT) --
  an … alone when no whole line is: N counts lines, not wrapped rows."
  [arrow n cut]
  (def count (if (pos? n) (string arrow n) ""))
  (def dots (if cut "…" ""))
  (if (= arrow "↑") (string count dots) (string dots count)))

(defn composer-rows
  "The composer band: on 12+ rows the box (a pad row, the text rows, a pad
  row naming the keys while steering, the lines scrolled out of view
  counted on the pads), else one full-width row (and the row under it for a status under the draft).  Returns painted rows."
  [model width height bg]
  (put model :composer-links nil)
  (put model :composer-more-row nil)
  (def ed (model :editor))
  (def value (editor/value ed))
  (def typed (pos? (length value)))
  (def steering (and typed (model :turn-in-flight)))
  (def tone (cond steering :composer-steer typed :user-block :composer))
  (def surface (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone tone) :bg)))
  (def columns (if (m/shell-footer? height) (m/composer-text-width width) (max 1 (- width 2))))
  (def status-info (composer-status-lines model columns))
  (def [status-lines under status status-cut] (or status-info [nil nil nil nil]))
  (def hint-tone (if (and status (status :error-p)) :danger :muted))
  (def indent (m/composer-text-indent height))
  (def keys (when (m/shell-footer? height)
              (cond (model :select) (model :select)
                    steering (steer-key-segs model)
                    (and (not typed) (not (model :dialog))) (let [k (view-key-segs model)] (unless (empty? k) k)))))
  # The box's pad rows hold draft lines out of view while there are any:
  # a "+N lines" row there would take a row the draft can use.  Both pads
  # go to the draft, the next lines on each side that has them -- the
  # caret on the last line, both to the lines above it.  The rest still
  # out of view are counted in the text's own rows, as the short window's
  # one row does: `↑N' in the indent, `↓N' at the right end.  A count too
  # wide for the indent keeps the top pad; the keys keep the bottom one.
  (def [above below] (editor/hidden-lines ed))
  (def lend (and (not status) (m/shell-footer? height)))
  (def bottom-ok (and lend (not keys)))
  (defn plan
    "[UP DOWN TOP-TEXT BOTTOM-TEXT]: the lines shown past the caret's view
    above and below it, and which pad rows hold draft text."
    [top-ok]
    (def slots (+ (if top-ok 1 0) (if bottom-ok 1 0)))
    (def n (min slots (+ above below)))
    # One each while both sides have lines out of view, else both to the one that has.
    (def up (min above (- n (min below (max 0 (- n (min above 1)))))))
    (def top-text (and top-ok (pos? n) (or (= n slots) (pos? up))))
    [up (- n up) top-text (and bottom-ok (pos? n) (or (= n slots) (not top-text)))])
  (def [up down top-slot bottom-slot]
    (let [p (plan lend)
          left (- above (p 0))]
      (if (and (p 2) (pos? left) (< indent (inc (theme/text-display-width (string "↑" left)))))
        (plan false)
        p)))
  (def view (if (pos? (+ up down))
              (merge ed {:max-height (+ (editor/height ed) up down) :offset (- (ed :offset) up)})
              ed))
  # The box row the caret's view starts on, for the caret and the pointer
  # (frame's :composer-origin): under the top pad and the lines lent above it.
  (put model :composer-draft-row (if (m/shell-footer? height) (+ (if top-slot 0 1) up) 0))
  (def ta-lines (editor/visible-lines view))
  (def ta-lines (if (and status (not under)) status-lines ta-lines))
  # Under the line put back to fix, the status has the rows that line
  # leaves: cut short there, its last row says how much more there is.
  # A draft that fills the composer leaves its status one row: the status
  # runs on there, cut with an "…", and a click reads it whole.
  (def under-room (under-status-rows model))
  (def under-one (when (and under (= 1 under-room) (> (length status-lines) 1)) (let [said (status-said model status)] (cut-row-text said columns (read-through? status said)))))
  (def under-cut (if under-one (under-one 1) (and under (> (length status-lines) under-room))))
  (def under-lines
    (cond (not under) @[]
          under-one @[(under-one 0)]
          (not under-cut) (array/slice status-lines 0 (min (length status-lines) under-room))
          (let [kept (array/slice status-lines 0 (dec under-room))
                already (when-let [[n] (and status-cut (peg/match ~(* "… " (number :d+) " more line") (last status-lines)))] (dec n))
                more (+ (- (length status-lines) (length kept)) (or already 0))]
            @[;kept (more-lines-text more columns)])))
  (def ghost (composer-ghost-remainder model))
  (defn run [line &opt run-tone] (seg :text (string (lay/spaces indent) line) :tone (or run-tone tone)))
  # A lane token paints recognised or unresolved (composer-lanes.janet).
  (def lane-spans (if (and (not status) (not (model :dialog))) (lanes/visible-lane-spans model ta-lines) []))
  # A lane's own span wins where it meets a prompt token.
  (def token-spans (if (and status (not under)) [] (draft-token-spans view)))
  (defn text-run [i line]
    (def spans (hl/merge-spans (get lane-spans i []) (get token-spans i [])))
    (if (empty? spans) [(run line)]
      [(seg :text (lay/spaces indent) :tone tone)
       ;(lanes/lane-span-segs line spans (fn [t tn] (seg :text t :tone (or tn tone))))]))
  (defn marked
    "SEGS, a draft row's, with MARK in its indent two columns before the
    text -- an … ending MARK stands right before it, as a pinned prompt's
    row cut at its start does -- where MARK fits; else SEGS."
    [segs mark]
    (def s (first segs))
    (def gap (if (string/has-suffix? "…" mark) 0 1))
    (def mw (+ gap (theme/text-display-width mark)))
    (if (and s (>= indent mw) (string/has-prefix? (lay/spaces indent) (s :text)))
      [(seg :text (string (lay/spaces (- indent mw)) mark (lay/spaces gap)) :tone (if steering :tool :muted))
       (merge s {:text (string/slice (s :text) indent)})
       ;(array/slice segs 1)]
      segs))
  (def rows @[])
  (if (m/shell-footer? height)
    (let [visible-count (min (length ta-lines) (+ (- (m/composer-visible-rows model) (length under-lines)) up down))
          [above below lines-above lines-below cut-above cut-below] (editor/hidden-lines view)
          pad (fn [n where] (if (pos? n) [(run (string "+" n " line" (if (= n 1) "" "s") " " where) :muted)] []))]
      (def top-pad (not top-slot))
      (when top-pad (array/push rows (pad lines-above "above")))
      (for i 0 (max 1 visible-count)
        (def line (get ta-lines i ""))
        (array/push rows
                    (cond (and status (not under)) [(merge (run line hint-tone) {:dim (not (status :error-p))})]
                          (and ghost (= i (dec visible-count))) [;(text-run i (ghost-typed model line)) (seg :text ghost :tone :muted :dim true)]
                          (text-run i line))))
      (def last-text (dec (length rows)))
      (each l under-lines (array/push rows [(run l hint-tone)]))
      # A status cut short ends on its count of more lines, a one-line
      # note on an …: a click there reads it whole (tui/mouse).
      (when (or under-cut (and status (not under) status-cut (= visible-count (length ta-lines))))
        (put model :composer-more-row (dec (length rows))))
      (unless bottom-slot (array/push rows (pad lines-below "below")))
      # The prompt's mark two columns before the draft's first line while
      # it shows; on a lent row, `↑N', the lines of the draft above it
      # (out-of-view-mark).  Under the pad's count, an … alone where the
      # row goes on from a line begun above it.
      (def first-text (if top-pad 1 0))
      (def mark (cond (zero? above) ">"
                      top-pad (when cut-above "…")
                      (out-of-view-mark "↑" lines-above cut-above)))
      (when-let [_ mark segs (get rows first-text)]
        (put rows first-text (marked segs mark)))
      # `↓N' at the last draft row's right end: the lines below it, which
      # Enter sends too (over the pad's count, an … alone where the row's
      # line goes on below it).
      (def more-below (when-let [t (when (pos? below) (if bottom-slot (out-of-view-mark "↓" lines-below cut-below) (when cut-below "…")))]
                        [(seg :text t :tone :muted)]))
      # The box on its surface, the steer rail left of it; the last row
      # names the keys at its right while they fit.
      (def last-row (dec (length rows)))
      (def side (if steering (lay/seg-render (seg :text "▐" :tone :tool) bg) (lay/blank-frame-row 1 bg)))
      # The selection's keys are shed to the row's room, never all of them.
      (def keys (if (and keys (model :select))
                  (select/select-key-segs (model :select) (- (m/composer-box-width width) 2 (lay/segs-display-width (rows last-row))))
                  keys))
      (def keys-node (when keys (bar/node {:left keys :width (lay/segs-display-width keys) :priority 0
                                           :pen (lay/pen surface :lines true)})))
      (def painted (layout/strings
        (layout/row {}
          (layout/row {:width 2 :pad [0 0 0 1]} (layout/block (array/new-filled (length rows) side) :width 1))
          (panel/panel {:ground surface :width (m/composer-box-width width)}
            ;(seq [[i segs] :pairs rows]
               (cond
                 (and keys (= i last-row))
                 (layout/row {}
                   (bar/node {:left segs :min-width (+ 2 (lay/segs-display-width segs))})
                   keys-node)
                 (and more-below (= i last-text))
                 (bar/node {:left segs :right [more-below] :min-gap 1 :fallback-gap 0 :trail 1 :hold true})
                 (bar/node {:left segs})))))
        width (length rows) :pen (lay/pen bg)))
      # Its keys' click targets, in the composer's own columns and row
      # (the frame places them; tui/mouse).
      (put model :composer-links
           (when-let [b (and keys-node (keys-node :bar)) r (keys-node :rect)]
             [last-row (seq [[from to v] :in (bar/spans b :link)] [(+ (r 0) from) (+ (r 0) to) v])]))
      painted)
    # A short window's draft takes the rows the band leaves blank
    # (model/draft-max-rows), else one; a status stands on its one row.
    # The ghost is the caret's line's: at the end of the text, the last row shows it.
    (let [shown (if (and status (not under)) 1 (max 1 (min (length ta-lines) (m/composer-visible-rows model))))
          [above below lines-above lines-below cut-above cut-below] (editor/hidden-lines ed)
          # The first row still says it is the prompt: a `>' in its indent,
          # on the draft's first line, as the box draws it -- with an …
          # after it where the row slides past the line's start; on a later
          # line, `↑N' there says N lines of the draft are above it, as the
          # box's "+N lines above" row does (out-of-view-mark).
          mark (cond (zero? above) ">"
                     (zero? lines-above) (string ">" (out-of-view-mark "↑" 0 cut-above))
                     (out-of-view-mark "↑" lines-above cut-above))
          # And `↓N' at the last row's right end the lines below it, as the
          # box's "+N lines below" row does: Enter sends those too.
          right (when (pos? below) [[(seg :text (out-of-view-mark "↓" lines-below cut-below) :tone :muted)]])]
      (defn line-segs [i]
        (def segs (cond (and status (not under)) [(merge (run (first ta-lines) hint-tone) {:dim (not (status :error-p))})]
                        (and ghost (= i (dec shown))) [;(text-run i (ghost-typed model (get ta-lines i ""))) (seg :text ghost :tone :muted :dim true)]
                        (text-run i (get ta-lines i ""))))
        (if (zero? i) (marked segs mark) segs))
      # A status under the draft (a refusal that kept it) has the row
      # under it, cut to that row: never left unseen.  Cut, a click on its
      # row reads it whole (tui/mouse).
      (def under-row (when-let [l (first under-lines)] (bar/node {:left [(run l hint-tone)]})))
      (when status-cut (put model :composer-more-row (if under-row shown 0)))
      (layout/strings (panel/panel {:ground surface}
                        ;(seq [i :range [0 shown]]
                           (bar/node {:left (line-segs i) :right (when (= i (dec shown)) right) :min-gap 1 :fallback-gap 0 :trail 1 :hold true}))
                        ;(if under-row [under-row] []))
                      width (+ shown (if under-row 1 0)) :pen (lay/pen bg)))))
