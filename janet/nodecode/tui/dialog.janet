# dialog.janet -- the docked dialog panel: the picker the slash commands
# open over the composer, its key ladder, a paste into it, its pointer,
# and the off-loop calls a dialog's handlers make.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/dialog.lisp's picker half (the picker row and dialog,
# the docked panel's rows -- tab row, search or summary row, body with its
# scrollbar, footer of key caps -- the selection, the search ranking, tabs,
# checklists, the input mode, the paged keys, the staged highlight, the
# picture, a paste, the hover, the click and the wheel).  The sheet half
# (a dialog drawn in the middle of the frame) is tui/sheet.janet's.
#
# Upstream's chat-model-dialog slot is `(model :dialog)` here; while one is
# open a single overlay stands on the model's stack (model.janet) whose
# :panel paints the docked rows in the composer's place and whose :cursor
# parks the caret on the search or input field.  The side tables upstream
# keeps beside a dialog (its tabs, picture, arrow, space and rename
# handlers, the live highlight) are plain keys of the dialog table.

(import ../util)
(import ../paths)
(import ../term/message :as msg)
(import ../term/program)
(import ./theme)
(import ../ui/layout)
(import ../ui/list)
(import ../ui/field)
(import ../ui/text)
(import ../ui/hints)
(import ../ui/hit)
(import ./keys)
(import ./model :as m)
(import ./composer)
(import ./slash)
(import ./format)
(import ./editor)
(import ./paint)
(import ./transcript/layout :as lay)

(def seg lay/seg)

# ------------------------------------------------------------ the geometry

(def dialog-frame-max-height "Tallest docked panel." 20)
(def docked-panel-pad-left "Columns of panel fill left of the content." 3)
(def docked-panel-pad-right "Columns of panel fill right of the content." 4)
(def docked-panel-content-col "Content column inside the padded rect." 1)
(def dialog-row-overflow-mark "What an entry too long for its row wears at the cut." " … ")
(def dialog-detail-least
  "The fewest columns a cut detail is shown in: six of it and the cut's
  mark.  Fewer would read as a lone … after the name, as if the name were
  cut, so the detail is left out instead."
  (+ 6 (theme/text-display-width dialog-row-overflow-mark)))
(def docked-panel-lane-gap "Columns between a row's left flow and its right lane." 2)
(def dialog-input-field-gap "Columns between an input field's label and its value." 2)
(def dialog-input-field-min "The columns an input field's value keeps on a narrow panel, its label cut for them." 8)
(def picture-beside-gap "Columns between a picture standing beside the list and the list." 4)
(def picture-beside-list-room "The fewest columns a list keeps beside a picture." 36)
(def checklist-marks "The mark a checklist row's label leads with, chosen and not." ["[x] " "[ ] "])

(var picker-highlight-rest "Seconds a staged highlight rests before the tick delivers it." 0.08)
(var picker-highlight-throttle "Seconds between deliveries while a staged highlight keeps moving." 0.3)

# ------------------------------------------------------------ rows

(defn picker-row
  "One selectable dialog entry: :key :label :detail :suffix :path :mark
  :mark-tone :tone :value :heading, :search (more words a query matches,
  not shown), :uncounted (left out of the title's count), and live-only
  :badge [TEXT TONE], :label-narrow (the label said shorter, shown whole
  where the label and its badge do not fit the row), :detail-narrow
  ([WORDS MARK], what stands for the detail where no part of it fits: its
  first part said shorter, cut where it must be, and where even that has
  no room its mark alone), :cut-tight (a label cut
  at its column's end, not back to a word's start),
  :prefix [FIELD OFFSET TEXT], :detail-yields (a detail that only
  qualifies the label, dropped before the label is cut), :no-size (a label
  that does not widen the label column: cut at it instead), :detail-cols
  (the detail as columns, most wanted first, each right-aligned but the
  last of a row marked :detail-cols-words, words read from their start: a
  narrow panel closes their gaps, then drops the last whole, then cuts the
  label; :detail is what shows where no columns are laid), and :label-segs and
  :detail-segs, segments painting the label or the detail (their text the
  same) in their tones, :label-muted (a label painted muted as a keyed
  row's is, a keyed row's wrapped piece), :wrap (prose read whole: a label wider than the
  panel goes on over :continuation rows, not cut; true breaks it between
  words, a function (fn [label room] -> lines) its own way), :detail-path (a
  detail that is a folder: cut where it is painted, to the room the row
  has then, keeping its last folders, `…/home/work/'), and :path, a folder said
  after the detail, from ~ and shortened from its middle to the room the row
  leaves."
  [& kvs]
  (def r @{:key "" :label "" :detail "" :suffix "" :path "" :mark "" :mark-tone :muted
           :tone nil :value nil :heading false})
  (each [k v] (partition 2 kvs) (put r k v))
  (each k [:key :label :detail :suffix :path :mark] (unless (bytes? (r k)) (put r k (string (or (r k) "")))))
  r)

(defn prefix-picker-row
  "Give ROW a muted PREFIX in FIELD (:label or :key) at OFFSET; ROW."
  [row prefix &named field offset]
  (default field :label)
  (default offset 0)
  (put row :prefix [field offset (string prefix "  ")])
  row)

(defn picker-badge-segs
  "BADGE [TEXT TONE] as the segments that follow a label; BARE, its words
  without the ground a cell wide round them, for a row with no room for it."
  [badge &opt bare]
  (def [text tone] badge)
  [(seg :text " " :tone :muted)
   (if (and (lay/grounds-shown?) (not bare))
     (seg :text (string " " text " ") :bold true
          :tone (theme/vstyle :fg ((theme/style-for-tone :sheet-chip-on) :fg)
                              :bg ((theme/style-for-tone tone) :fg)))
     (seg :text text :tone tone :bold true))])

(defn picker-field-segs
  "TEXT's segments in TONE, ROW's prefix muted in its field, and after the
  label its badge."
  [row field text tone]
  (def prefix (row :prefix))
  (array/concat
    (if (and prefix (= field (prefix 0)))
      (let [off (min (prefix 1) (length text))]
        (array/concat (if (pos? off) @[(seg :text (string/slice text 0 off) :tone tone)] @[])
                      @[(seg :text (prefix 2) :tone :muted) (seg :text (string/slice text off) :tone tone)]))
      @[(seg :text text :tone tone)])
    (if (and (= field :label) (row :badge)) (picker-badge-segs (row :badge)) @[])))

# ----------------------------------------------------------- selection math

(def wrap-selection "SELECTION moved by DELTA over COUNT rows, wrapping (ui/list)." list/wrap-selection)
(def selected-of "The row SELECTION points at, clamped, or nil (ui/list)." list/selected-of)
(def past-headings "AT, or the first index from it that is no heading, stepping DELTA (ui/list)." list/past-headings)

(def edit-text-field
  "One keystroke against a one-line field: its new TEXT, or nil when the key
  is none of the field's (ui/field)."
  field/edit)

(def text-field-edit "EDIT-TEXT-FIELD (one name for both spellings)." edit-text-field)

# ------------------------------------------------------------ the dialog

(defn current "The open dialog, or nil." [model] (model :dialog))

(defn sheet? "Whether DIALOG is a sheet (drawn in the middle of the frame)." [dialog]
  (and dialog (truthy? (dialog :sheet))))

(var dialog-overlay "The overlay standing on the model's stack while a dialog is open." nil)

(defn set-dialog
  "Make DIALOG the open one (nil closes); the overlay comes and goes with it."
  [model dialog]
  # A dialog opened from nothing, outside a dialog's own key, starts a new
  # chain: whatever an earlier one meant to come back to is gone.
  (when (and dialog (nil? (model :dialog)) (not (model :in-dialog-key)))
    (put model :return-to nil))
  (put model :dialog dialog)
  (when dialog (put dialog :over-draft (composer/composer-draft model)))
  # Full screen was the closed dialog's: the next one opens docked.  A
  # dialog's own key that closes it to open a step, or to come back from
  # one, leaves it to picker-dialog-key, which ends it when none is open.
  (unless (or dialog (model :in-dialog-key)) (put model :dialog-fullscreen nil))
  (def stack (model :overlays))
  (def i (index-of dialog-overlay stack))
  (cond (and dialog (nil? i)) (m/push-overlay! model dialog-overlay)
        (and (nil? dialog) i) (array/remove stack i))
  dialog)

(defn no-match-text
  "What a list says when its search QUERY matches none of its rows: one
  wording for every picker and sheet, naming what was searched (NOUN, a
  tab's :search-noun) where rows its search does not look through stay
  under it: No backup matches “zzz”."
  [query &opt noun]
  (if noun (string "No " noun " matches “" query "”") (string "Nothing matches “" query "”")))

(defn picker-dialog
  "A fresh picker dialog table with upstream's defaults, KVS over them."
  [& kvs]
  (def d @{:title "" :context "" :subtitle "" :summary-rows @[] :rows @[] :selection 0
           :view-offset 0 :on-select nil :on-highlight nil :pending-highlight nil
           :pending-highlight-since 0 :last-highlight-at 0 :on-cancel nil :on-detail nil
           :hint nil :footer-hints nil :searchable false :search "" :search-max keys/max-dialog-search-chars :search-placeholder ""
           :empty-label "No items" :no-match-label nil :option-marker false :header-rows nil
           :title-tone :dialog-accent :summary-tone :muted :kind nil :on-tick nil :on-delete nil
           :on-toggle nil :marks @[] :input-label nil :input "" :input-max keys/max-dialog-field-chars :input-secret false :input-placeholder nil
           :input-context "" :input-context-rows nil :on-input nil :tabs nil :tab 0 :on-tab nil :picture nil :on-width nil})
  (each [k v] (partition 2 kvs) (put d k v))
  d)

(defn- tab-value [dialog]
  (when-let [tabs (dialog :tabs) tab (get tabs (dialog :tab))] (tab :value)))

(defn- search-ghost
  "What DIALOG's empty search field says may be typed: its tab's own words
  (what that tab's search looks through), its own, else Type to search…"
  [dialog]
  (def p (or (get (get (dialog :tabs) (dialog :tab)) :search-placeholder) (dialog :search-placeholder)))
  (if (pos? (length p)) p "Type to search…"))

(defn- asks-search?
  "Whether what is typed into DIALOG's search field is a search: /btw's is
  a question, asked with Enter."
  [dialog]
  (string/has-prefix? "Type to search" (search-ghost dialog)))

(defn- no-match-label
  "What DIALOG's list says where its search finds no row: its own
  :no-match-label (words, or a function (fn [query]) of them, nil for the
  usual), else `no-match-text' naming its tab's :search-noun."
  [dialog]
  (def own (dialog :no-match-label))
  (or (if (function? own) (own (dialog :search)) own)
      (no-match-text (dialog :search) (get (get (dialog :tabs) (dialog :tab)) :search-noun))))

(defn- wrap-columns
  "[KEYS MARKS] the key and mark columns the painter lays for ROWS, a
  dialog's, as wide as the widest of each (a tabbed key takes none)."
  [rows tabbed]
  (def column (fn [field] (max 0 ;(map |(theme/text-display-width ($ field)) rows))))
  [(if tabbed 0 (column :key)) (column :mark)])

(defn keys-stacked?
  "Whether a :wrap row of ROWS, a dialog's, keeps under 12 of ROOM's columns
  past the key column, or fewer than its words' longest takes: its key
  then stands on a row of its own and its words go under it across the
  row (/doctor at 30 columns: `✗ channels.slack', then `still needed: bot
  token'), not squeezed beside a column wider than what is left, a name
  such as `allowed_channels' split over two rows."
  [rows room tabbed]
  (def [keys marks] (wrap-columns rows tabbed))
  (def wraps (filter |($ :wrap) rows))
  (truthy? (and room (pos? keys) (not (empty? wraps))
                # (Only where every keyed row wraps: a plain row's key has
                # no row of its own to go to.)
                (all |(or ($ :wrap) (empty? (or ($ :key) ""))) rows)
                (< (- room 2 keys (if (pos? marks) (inc marks) 0))
                   (max 12 ;(map |(text/longest-word-width (or ($ :label) "")) wraps))))))

(defn- wrapped-rows
  "ROWS with each :wrap row (a sentence, a reason: prose read whole) wider
  than ROOM, the panel's, broken into :continuation rows under its label,
  each piece's :wrap-rest the words from it to the end.  The label is
  wrapped past the key and mark columns the painter lays for ALL, the
  dialog's rows, as wide as the widest of them (a fact with no mark of its
  own still starts past the column) -- or, where that leaves too little
  (`keys-stacked?'), under its key, which then heads it on a row of its
  own.  TABBED: the key names the row's tab, and takes no column."
  [rows room all &opt tabbed]
  (if (or (nil? room) (not (find |($ :wrap) rows))) rows
    (array/concat
      @[]
      ;(let [stacked (keys-stacked? all room tabbed)
             [keys marks] (wrap-columns all tabbed)
             keys (if stacked 0 keys)
             lead (+ (if (pos? keys) (+ 2 keys) 0) (if (pos? marks) (inc marks) 0))]
         (seq [r :in rows]
         (def wrap (r :wrap))
         (def lines (cond (function? wrap) (wrap (r :label) (max 8 (- room lead)))
                          wrap (text/wrap (r :label) (max 8 (- room lead)) :soft true)
                          [(r :label)]))
         (def stack (and stacked wrap (pos? (length (r :key)))))
         # Each piece's rest is the label from where the piece starts, so
         # a ` · ' the wrap took at a break is there again (`to 2027-01-19
         # · SHA-256 …', not two facts run together); a wrap that rewords
         # (a function's) has its pieces joined.
         (def starts (do (var at 0)
                       (seq [l :in lines]
                         (def piece (string/trim l))
                         (def i (and at (if (empty? piece) at (string/find piece (r :label) at))))
                         (set at (and i (+ i (length piece))))
                         i)))
         (defn rest [i]
           (if-let [at (get starts i)]
             (string/slice (r :label) at)
             (string/join [(lines i) ;(map string/trim (array/slice lines (inc i)))] " ")))
         (cond
           # Stacked: the key on the lead row, in the key's tone, and every
           # piece of the words under it.
           stack
           [(merge r {:key "" :label (r :key) :wrap-rest (r :key) :wrap nil})
            ;(seq [[i l] :pairs lines]
               (picker-row :label l :key "" :tone (r :tone) :heading (r :heading) :continuation true
                           :label-muted true :wrap-rest (rest i)))]
           (< (length lines) 2) [r]
           [(merge r {:label (first lines) :wrap-rest (rest 0)})
            ;(seq [[i l] :pairs (array/slice lines 1)]
               # The key names a tabbed row's tab, so its pieces keep it; else
               # the key is the fact's column, said once on its lead row, and
               # each piece is painted as the lead's label is (muted past a
               # key), so a sentence keeps one colour wherever it wraps.
               (picker-row :label l :key (if tabbed (r :key) "") :tone (r :tone) :heading (r :heading) :continuation true
                           :label-muted (or (r :label-muted) (and (not tabbed) (pos? (length (r :key)))))
                           :wrap-rest (rest (inc i))))]))))))

(defn picker-search-fields
  "The fields a query ranks row R by, best first; nil for a heading.  A row
  marked :found-in-place answers with the words of its label alone (no
  letters in order, which only the first field takes)."
  [r]
  (cond (r :heading) nil
        (r :found-in-place) ["" (r :label)]
        [(r :label) (r :key) (r :detail) ;(if (bytes? (r :search)) [(r :search)] [])]))

(defn query-words
  "What a search holding TEXT asks for: its words, one space between them
  whatever stood there (two blanks, a no-break space copied from a page);
  \"\" while it holds only blanks, which name no row -- the list stands
  whole, and no matcher is handed them."
  [text]
  (util/one-line (util/plain-spaced text)))

(defn picker-query "What DIALOG's search asks for (query-words)." [dialog]
  (query-words (dialog :search)))

(defn picker-visible-rows
  "The rows DIALOG shows: the selected tab's, then those the query answers,
  best first (a stable sort, so rows of equal standing keep their order),
  and after them each :search-stays row (an action, as `Add a backup…'),
  which no query hides but one led by `/': that is a command typed here
  (picker-typed-command), and Enter takes no row for it; a :wrap row wrapped at the
  panel's width.  A :search-stays row marked :found-in-place (one of a section
  shown whole, as /models' failover triggers) keeps its place there when the
  query names it: the selection goes to it (picker-seat-top)."
  [dialog]
  (def rows (dialog :rows))
  (def search (picker-query dialog))
  (def room (dialog :wrap-room))
  (if (and (dialog :filtered-for) (= (dialog :filtered-for) (dialog :search)))
    rows
    (let [memo (dialog :visible-memo)
          tab (tab-value dialog)]
      (if (and memo (= (memo 0) rows) (= (memo 1) search) (= (memo 2) tab) (= (memo 3) (length rows)) (= (memo 5) room))
        (memo 4)
        (let [tab-match (get (get (dialog :tabs) (dialog :tab)) :match)
              shown (if tab (filter |(or ($ :every-tab) (if tab-match (tab-match $ tab) (= ($ :key) tab))) rows) rows)
              found (cond (empty? search) shown
                          # A dialog that matches its own way keeps its order.
                          (dialog :search-filter) ((dialog :search-filter) shown search)
                          (dialog :search-match) (filter |((dialog :search-match) $ search) shown)
                      (list/rank (filter |(not ($ :found-in-place)) shown) search picker-search-fields))
              stays (if (or (empty? search) (string/has-prefix? "/" (string/triml search))) []
                      (filter |(and ($ :search-stays) (not (index-of $ found))) shown))
              # Rows that stay would hide that the search found nothing:
              # the no-match words head them, as an empty list says them.
              # Over a read that failed nothing was looked through to say so.
              lead (if (and (empty? found) (not (empty? stays)) (not= :again ((first stays) :value)) (empty? (list/rank stays search picker-search-fields)))
                     [(picker-row :label (no-match-label dialog) :heading true :tone :muted)]
                     [])
              out (wrapped-rows [;found ;lead ;stays] room rows (truthy? (dialog :tabs)))
              # A blank heading spaces the sections under it: with none
              # under it (the end of a tab), it is no row of the list, and
              # counted would make a list that fits look one row too long.
              out (let [n (length out)
                        blank? |(and ($ :heading) (empty? (or ($ :label) "")) (nil? ($ :label-segs)))
                        keep (do (var k n) (while (and (pos? k) (blank? (out (dec k)))) (-- k)) k)]
                    (if (= keep n) out (array/slice out 0 keep)))]
          (put dialog :visible-memo [rows search tab (length rows) (array ;out) room])
          (array ;out))))))

(defn forget-visible-memo [dialog] (put dialog :visible-memo nil))

(defn picker-rows-filtered-for
  "Declare DIALOG's rows the answer to QUERY (nil hands them back to the
  dialog's own matcher)."
  [dialog query]
  (put dialog :filtered-for query)
  dialog)

(defn report-rows?
  "Whether ROWS are a report: none takes a value, so no row is lifted and
  the arrows scroll rather than walk."
  [rows]
  (and (pos? (length rows)) (not (find |($ :value) rows))))

(defn unread-row
  "The row that says a read failed: SAID (`Could not read usage') and WHY.
  Enter on it, its value :again, runs its dialog's :refresh, as the gateway's
  return does."
  [said why & kvs]
  (picker-row :label (string said ": " why) :tone :danger :wrap true :value :again ;kvs))

(defn read-failed
  "D was opened for a read that failed: its unread-row stands for what it
  would show, on every tab and whatever is searched for, and READ
  (fn [model]) asks again."
  [d said why read]
  (put d :rows @[(unread-row said why :every-tab true :search-stays true)])
  (put d :refresh read)
  (forget-visible-memo d))

(defn picker-highlighted-value "The value of the visible row the selection points at." [dialog]
  (when-let [row (selected-of (picker-visible-rows dialog) (dialog :selection))] (row :value)))

(defn picker-highlighted-row "The visible row the selection points at." [dialog]
  (selected-of (picker-visible-rows dialog) (dialog :selection)))

(defn picker-seat-top
  "The highlight on the first row that is no heading (nor a row a search
  shows only as context, :search-context) -- past the rows a search only
  leaves standing, where it names one of them (:found-in-place) -- the
  window at the top." [dialog]
  (def rows (picker-visible-rows dialog))
  (def context (or (dialog :search-context) {}))
  (def search (picker-query dialog))
  (def top (find-index |(and (not ($ :heading)) (not (context $))) rows))
  (def first-match (or (when (and top (not (empty? search)) (get-in rows [top :search-stays]))
                         (index-of (first (list/rank rows search picker-search-fields)) rows))
                       top))
  (put dialog :selection (or first-match (past-headings rows 0 1)))
  (put dialog :view-offset 0))

(defn picker-seat-start
  "Seat DIALOG where a fresh view of it starts: on the row its :seat-value
  (fn [dialog] -> value) names while that row shows, else as
  picker-seat-top seats it."
  [dialog]
  (picker-seat-top dialog)
  (when-let [f (dialog :seat-value)
             v (f dialog)
             i (find-index |(deep= ($ :value) v) (picker-visible-rows dialog))]
    (put dialog :selection i)))

(defn picker-reseat-selection
  "Seat the selection after the rows were swapped: the row carrying VALUE, else
  the seat it had, clamped, past headings."
  [dialog value]
  (def visible (picker-visible-rows dialog))
  (def i (and (not (nil? value)) (find-index |(deep= ($ :value) value) visible)))
  (put dialog :selection
       (past-headings visible (cond i i (empty? visible) 0 (min (dialog :selection) (dec (length visible)))) 1)))

(defn picker-mark-rows
  "Repaint every checklist row's mark from MARKS."
  [dialog]
  (each row (dialog :rows)
    (def bare (if (peg/match ~(* "[" (set "x ") "] ") (row :label)) (string/slice (row :label) 4) (row :label)))
    (put row :label (string (checklist-marks (if (find |(deep= $ (row :value)) (dialog :marks)) 0 1)) bare)))
  (forget-visible-memo dialog))

(defn picker-notify-highlight
  "Deliver (INSTANT) or stage the highlight of the selected visible row."
  [model dialog &named instant]
  (def instant (if (nil? instant) (dialog :live) instant))
  (when-let [on-highlight (dialog :on-highlight)]
    (def row (picker-highlighted-row dialog))
    (def now (os/clock :monotonic))
    (cond (or (nil? row) (row :heading)) nil
          instant (do (put dialog :pending-highlight nil) (put dialog :last-highlight-at now)
                    (on-highlight model row))
          (not= row (dialog :pending-highlight))
          (do (put dialog :pending-highlight row) (put dialog :pending-highlight-since now)))))

(defn picker-flush-highlight
  "Deliver the open dialog's staged highlight once it has rested or the
  throttle reopened.  True when one was delivered."
  [model]
  (def dialog (current model))
  (when (and dialog (not (sheet? dialog)))
    (def row (dialog :pending-highlight))
    (def f (dialog :on-highlight))
    (def now (os/clock :monotonic))
    (when (and row f (or (>= (- now (dialog :pending-highlight-since)) picker-highlight-rest)
                         (>= (- now (dialog :last-highlight-at)) picker-highlight-throttle)))
      (put dialog :pending-highlight nil)
      (put dialog :last-highlight-at now)
      (f model row)
      true)))

(defn register-picker-tabs "Give DIALOG the tab strip TABS, its ACTIVE-th selected; DIALOG." [dialog tabs &opt active]
  (when (and tabs (not (empty? tabs))) (put dialog :tabs tabs) (put dialog :tab (or active 0)))
  dialog)

(defn register-picker-picture "Give DIALOG PICTURE {:rows :label :palette :beside}; DIALOG." [dialog picture]
  (when (and picture (not (empty? (or (picture :rows) [])))) (put dialog :picture picture))
  dialog)

(defn picker-tab-mutate
  "Move the strip DELTA tabs, wrapping; the list at its top, or on the row
  the dialog's :seat-value (fn [dialog] -> value) names when that tab shows
  it (the model in use, back on /model's Main).  The value highlighted on
  the tab left is kept in :tab-left-value for it.  A search typed on a tab
  that looks through other things (its own :search-placeholder, /models'
  Backup) is left with it."
  [dialog delta]
  (when-let [tabs (dialog :tabs)]
    (put dialog :tab-left-value (picker-highlighted-value dialog))
    # A click on the tab left is no first click on this one's row.
    (put dialog :last-click nil)
    (def searched (search-ghost dialog))
    (put dialog :tab (% (+ (% (+ (dialog :tab) delta) (length tabs)) (length tabs)) (length tabs)))
    (unless (= searched (search-ghost dialog)) (put dialog :search ""))
    (forget-visible-memo dialog)
    # A tab entered: rows laid out again for it, or a failed read asked again.
    (when-let [f (dialog :on-tab)] (f dialog))
    (picker-seat-start dialog)
    (dialog :tab)))

(defn picker-tab-pick "Show tab INDEX of the open dialog's strip.  True when it is one." [model index]
  (def dialog (current model))
  (when (and dialog (dialog :tabs) (< -1 index (length (dialog :tabs))))
    (unless (= index (dialog :tab))
      (picker-tab-mutate dialog (- index (dialog :tab)))
      (picker-notify-highlight model dialog :instant true))
    true))

(defn open-picker-dialog
  "Open a picker over MODEL: TITLE, ROWS, ON-SELECT (fn [model value] ->
  notice or nil), then any dialog key as OPTIONS (:searchable :hint :kind
  :on-cancel ...), and :on-arrow :on-space :on-rename :on-search :on-width :on-tab and
  :highlight-delivery (:instant, :staged or :live).  Returns the dialog."
  [model title rows on-select & options]
  (def opts (table ;options))
  (def delivery (or (opts :highlight-delivery) :instant))
  (put opts :highlight-delivery nil)
  (def dialog (picker-dialog :title (or title "") :rows (array ;(or rows [])) :on-select on-select ;(kvs opts)))
  (when (dialog :on-toggle) (picker-mark-rows dialog))
  (when (= delivery :live) (put dialog :live true))
  (when (opts :tabs) (register-picker-tabs dialog (opts :tabs) (opts :tab)))
  # The highlight never opens on a heading.
  (put dialog :selection (past-headings (picker-visible-rows dialog) (or (dialog :selection) 0) 1))
  (set-dialog model dialog)
  (picker-notify-highlight model dialog :instant (not= delivery :staged))
  dialog)

(defn come-back-to
  "Esc in the step about to open comes back to PARENT: a dialog or sheet
  seats again as it was, its row still highlighted; a function (fn [model])
  opens it afresh.  Either way PARENT keeps the way back it had, so Esc
  there still goes on out of the chain.  The fn that comes back."
  [model parent]
  (when parent
    (def outer (model :return-to))
    (unless (function? parent) (put parent :way-back [outer]))
    (def back (fn [model]
                (if (function? parent) (parent model) (set-dialog model parent))
                (put model :return-to outer)))
    (put model :return-to back)
    back))

(defn back-to
  "Seat PARENT again now (a step's Stay or Keep): the step's way back is
  spent, and PARENT's own, if a come-back-to put one aside, stands again."
  [model parent]
  (def way-back (parent :way-back))
  (set-dialog model parent)
  (when way-back (put model :return-to (way-back 0))))

(defn back-refused
  "What was picked in D, a dialog closed since (nil: none), was refused:
  D is back on the row picked, WHY on its key row, to pick again; where a
  draft or another dialog has the keys by now, WHY is only said."
  [model d why]
  (if (and d (or (= d (current model)) (composer/unoccupied? model d)))
    (do (back-to model d)
      (composer/show-status model why :error-p true :wrap true :about d))
    (composer/say-late model why :error-p true)))

(defn leave-chain
  "The last dialog of a chain has closed: forget its way back (:return-to),
  then run it where Esc closed it (ESCAPED) or where :return-on-pick is that
  same fn."
  [model &opt escaped]
  (def back (model :return-to))
  (put model :return-to nil)
  (when (and back (or escaped (= back (model :return-on-pick))))
    (put model :return-on-pick nil)
    (back model)))

(defn dismiss-dialog "Close the dialog, then call HANDLER (its on-cancel, or nil) on MODEL." [model handler]
  (set-dialog model nil)
  (when handler (handler model)))

(defn dismiss-chain
  "Close the open dialog as Esc does (its on-cancel: a setup's cell off
  again, a previewed theme put back), and every parent it would come back
  to: what is asked for next starts afresh."
  [model]
  (when-let [open (current model)]
    (dismiss-dialog model (open :on-cancel))
    (set-dialog model nil)
    (put model :return-to nil)
    (put model :return-on-pick nil)))

(defn picker-invoke-row
  "Hand the highlighted row's value to HANDLER, closing first with CLOSE;
  the notice it answers lands in the composer status."
  [model dialog handler &named close]
  (def row (picker-highlighted-row dialog))
  (when (and row handler)
    (when close (set-dialog model nil))
    (when-let [notice (handler model (row :value))] (composer/show-status model notice))))

(defn picker-search-caret
  "Where the caret stands in DIALOG's search: where a key last left it while
  the search is still the text it left there, else at the end (a search
  set any other way, a paste, a cleared tab)."
  [dialog]
  (def search (or (dialog :search) ""))
  (def [text caret] (or (dialog :search-caret) [nil nil]))
  (if (= text search) (min caret (length search)) (length search)))

(defn picker-search-mutate [dialog text]
  # Cleared or widened (Backspace), the search leaves the highlight on the
  # row it found, and so does an edit that asks for the same words (a stray
  # Space); narrowed, it seats the best match on top.
  (def old (or (dialog :search) ""))
  (def widened (or (empty? text)
                   (= (query-words text) (query-words old))
                   (and (< (length text) (length old)) (string/has-prefix? text old))))
  (def row (picker-highlighted-row dialog))
  # A search that matches nothing remembers the row it left, and a widening
  # out of it comes back there: a typo and its Backspace move nothing.
  (def kept (and widened (cond row [(row :value)] (dialog :search-left) [((dialog :search-left) 0)])))
  (put dialog :search-left (if row (and (not widened) [(row :value)]) (dialog :search-left)))
  (put dialog :search text)
  (when-let [h (dialog :on-search)] (h dialog text))
  (if kept
    (do (forget-visible-memo dialog) (picker-reseat-selection dialog (kept 0)))
    (picker-seat-top dialog)))

(defn say-field-full
  "Say in DIALOG that its field, holding MOST characters, had no room for a
  key typed, or for the whole of a paste (PASTED)."
  [model dialog most &opt pasted]
  (composer/show-status model (string (if pasted "Pasted text cut: this" "This") " field holds at most " (util/grouped most) " characters")
                        :about dialog))

(defn- command-line? [line]
  (when-let [[name] (slash/parse-slash-input line)]
    (or (m/slash-commands name) (slash/known-name? name))))

(defn search-room
  "The most characters a search of MOST holds while TEXT is in it: any
  number for a command's line, which Enter runs whole (picker-typed-command)."
  [text most]
  (if (command-line? text) math/inf most))

(defn insert-held
  "TEXT put in the field F (ui/field) at its caret, as much of it as leaves
  F at most MOST characters.  Whether some of it was cut."
  [f text most]
  (def fits (util/clip-chars text (max 0 (- most (util/char-count (f :text))))))
  (field/insert f fits)
  (< (length fits) (length text)))

(defn insert-said
  "TEXT put in F, a field of DIALOG's held to MOST characters -- its SEARCH
  so unless TEXT makes a command's line there (search-room); a cut is said,
  as a paste's when PASTED."
  [model dialog f text most &named search pasted]
  (def room (if search (search-room ((field/insert (merge f) text) :text) most) most))
  (when (insert-held f text room) (say-field-full model dialog most pasted)))

(defn type-into
  "One key against F, a field of DIALOG's held to MOST characters, or its
  SEARCH (insert-said): what CODE types, a character or a run of them
  (takes-runs?), else an edit (ui/field/key)."
  [model dialog f code most &named ctrl alt search]
  (if (field/printable? code :ctrl ctrl :alt alt)
    (do (insert-said model dialog f code most :search search) true)
    (field/key f code :ctrl ctrl :alt alt)))

(defn takes-runs?
  "Whether characters typed on in DIALOG do there together what they do one
  by one: a field's or a search's text, or, in a list with no search that
  has refused the ones before them, a refusal.  None is a letter that acts
  (a sheet's, while its search is empty), a question's number, or typing
  that goes through to the composer."
  [dialog]
  (truthy? (cond (dialog :type-through) false
                 (sheet? dialog) (pos? (length (or (dialog :query) "")))
                 (dialog :input-label) true
                 (dialog :searchable) (not (dialog :numbered))
                 (and (dialog :typed-aside) (not (dialog :by-number))))))

(defn acts-when-typed?
  "Whether the character CODE may act on DIALOG's highlighted row rather
  than be typed: a space that marks or switches it, a list's i for its
  detail.  In a field none does."
  [dialog code]
  (truthy? (cond (dialog :input-label) false
                 (= code " ") (or (dialog :on-space) (dialog :on-toggle))
                 (index-of code ["i" "I"]) (and (dialog :on-detail) (not (dialog :searchable))))))

(defn picker-search-key
  "One key against DIALOG's search at its caret (ui/field): Left/Right
  (only while there is a query: an empty one leaves them to the tabs),
  Ctrl+A/E/B/K, Alt+B/F/D, Backspace, Ctrl+U/W and typing.  True when
  the search took the key."
  [model dialog code &named ctrl alt]
  (def search (or (dialog :search) ""))
  (def f @{:text search :caret (picker-search-caret dialog)})
  (when (type-into model dialog f code (dialog :search-max) :ctrl ctrl :alt alt :search true)
    (unless (= (f :text) search) (picker-search-mutate dialog (f :text)))
    (put dialog :search-caret [(dialog :search) (f :caret)])
    true))

(defn- search-caret-key? [dialog code ctrl alt]
  (and (dialog :searchable)
       (or (and (index-of code [:left :right]) (not ctrl) (not alt) (pos? (length (or (dialog :search) ""))))
           (and ctrl (not alt) (index-of code ["a" "e" "b" "k"]))
           (and alt (not ctrl) (index-of code ["b" "f" "d" :left :right])))))

# ------------------------------------------------------------- the panel

(defn docked-panel-surface-bg "The panel's fill, or nil under :none." []
  (unless (= (theme/effective-color-profile) :none) ((theme/style-for-tone :composer) :bg)))

(defn- option-marker?
  "Whether DIALOG's rows lead with the `› ' column (two columns) over SURFACE,
  the panel's fill: with no fill, or 16 colours, a lifted row alone does not
  say which one is selected."
  [dialog surface]
  (truthy? (or (nil? surface) (dialog :option-marker) (= :ansi (theme/effective-color-profile)))))

(def scrollbar-cell "What a row's bar lane paints at ROW: :thumb, :track or nil (ui/list)." list/scrollbar-cell)

(defn docked-panel-row
  "One full-WIDTH panel row: the left pad, SEGS at COL clipped to the rect
  (MARK at a cut), RIGHT flush right, the SCROLLBAR cell (:thumb or
  :track), then the right pad.  GROUND, an rgb, lifts a chosen row; LEAD,
  LEAD-WIDTH columns, stands left of the text (a picture beside a list)."
  [segs width surface &named col scrollbar mark right lead lead-width ground]
  (default col docked-panel-content-col)
  (default ground surface)
  (def pad-left (min docked-panel-pad-left width))
  (def pad-right (min docked-panel-pad-right (- width pad-left)))
  (def lead-width (max 0 (min (or lead-width 0) (- width pad-left pad-right))))
  (def lead (lay/clip-segs (or lead []) lead-width))
  (def inner (- width pad-left pad-right lead-width))
  (def col (min col inner))
  (def bar (and scrollbar (> inner col)))
  (def room (- inner col (if bar 1 0)))
  # The left words come first: a right lane that would cut them goes
  # (a tab strip keeps every tab, the context gives way).
  (def right (if (<= (+ (lay/segs-display-width (or segs [])) docked-panel-lane-gap (lay/segs-display-width (or right []))) room)
               (or right [])
               []))
  (def right-width (lay/segs-display-width right))
  # Beside a scrollbar a cell stays clear, as a cut row's … leaves one:
  # text never touches the bar.
  (def kept (lay/clip-segs (or segs []) (max 0 (- room right-width (if (pos? right-width) docked-panel-lane-gap 0) (if bar 1 0))) :mark mark))
  (defn fill [n &opt g] (lay/blank-frame-row (max 0 n) (or g surface)))
  (defn paint [lane g] (string/join (map |(lay/seg-render $ g :force-bg (not (dictionary? ($ :tone)))) lane)))
  (def lift (if (deep= ground surface) 0 col))
  (def thumb (if (= scrollbar :thumb) "█" " "))
  (string (if (pos? lead-width) (string (fill pad-left) (paint lead surface)) "")
          (fill (+ (if (pos? lead-width) (- lead-width (lay/segs-display-width lead)) pad-left) (- col lift)))
          (fill lift ground)
          (paint kept ground)
          (fill (- room (lay/segs-display-width kept) right-width) ground)
          (paint right ground)
          (cond (not bar) ""
                surface (theme/styled thumb (theme/style-for-tone (if (= scrollbar :thumb) :scrollbar-thumb :scrollbar-track)))
                thumb)
          (fill pad-right)))

(defn docked-panel-room "The columns a panel row gives its SEGS at WIDTH." [width &opt scrollbar]
  (max 0 (- width docked-panel-pad-left docked-panel-content-col docked-panel-pad-right (if scrollbar 1 0))))

(def dialog-list-viewport
  "[selected offset visible] for TOTAL rows in a HEIGHT-row body, the window
  pulled just far enough to keep SELECTED in it (ui/list)."
  list/viewport)

(defn- fact-end
  "The index past the fact ROWS' row I starts: its :continuation rows
  under it included."
  [rows i]
  (var end (inc i))
  (while (and (< end (length rows)) (get (get rows end) :continuation)) (++ end))
  end)

(defn- fact-start
  "The first row of the fact ROWS' row I is part of."
  [rows i]
  (var start i)
  (while (and (pos? start) (get (get rows start) :continuation)) (-- start))
  start)

(defn- tallest-choice
  "The rows the tallest of ROWS takes, wrapped."
  [rows]
  (max 0 ;(seq [[i r] :pairs rows :unless (r :continuation)] (- (fact-end rows i) i))))

(defn- report-fact-fits?
  "Whether the fact ROWS' row I is part of (its first row and the
  :continuation rows under it) fits in a VISIBLE-row view: one taller is
  read a row at a time, from inside it too."
  [rows i visible]
  (<= (- (fact-end rows i) (fact-start rows i)) visible))

(defn- report-view-offset
  "OFFSET of a report's VISIBLE-row view over ROWS, moved a row more toward
  DELTA where the view would end on a heading whose rows are below it: a
  heading says nothing without them.  Moved up onto a fact's wrapped rest
  (a :continuation), it starts at the fact's first row: the view steps by
  whole facts, as dialog-body-viewport settles it going down.  A fact
  taller than the view is stepped through a row at a time."
  [rows offset visible delta]
  (def offset (if (list/heading-last? rows offset visible)
                (max 0 (min (- (length rows) visible) (+ offset delta)))
                offset))
  (if (and (neg? delta) (report-fact-fits? rows offset visible)) (fact-start rows offset) offset))

(defn- report-whole-start
  "OFFSET of a report's VISIBLE-row view over ROWS, moved off the wrapped
  rest of a fact (its :continuation rows) that fits the view: to the next
  whole fact, or back to the fact's first row where none follows.  A fact
  taller than the view is read a row at a time, from inside it too."
  [rows offset visible]
  (if (and (pos? offset) (get (get rows offset) :continuation) (report-fact-fits? rows offset visible))
    (let [next (fact-end rows offset)]
      (if (< next (length rows)) next (fact-start rows offset)))
    offset))

(defn- report-cut-start
  "Where a report's VISIBLE-row view over ROWS, now starting at FROM, starts
  to show row T next: at T, or where T is the wrapped rest of a fact (a
  :continuation), at that fact's first row; in a fact taller than the view,
  at the row before T, shown to an … and not read yet.  Never at FROM or
  above it: there it starts at T."
  [rows from t visible]
  (if (and (< t (length rows)) (get (get rows t) :continuation))
    (let [lead (if (report-fact-fits? rows t visible) (fact-start rows t) (dec t))]
      (if (> lead from) lead t))
    t))

(defn- report-scroll
  "Move a report's view over ROWS, VISIBLE rows tall, DELTA rows (the
  arrows, the wheel): rows that take nothing have no highlight to walk,
  so the view moves, the edge stopping it; every row showing, there is
  nothing to move.  Down it never moves up: a view settled on the next
  whole fact (`report-whole-start') stays there.  Nor does it pass a row
  not shown yet: a step (a wheel gesture of several ticks) that would
  start the view past the unseen rest of a fact the view cut starts it at
  that fact instead, as a page down does.  Up the same: a view that would
  end above the row over FROM, rows between not shown, ends at that row
  instead -- from the whole fact there that fits, or a row at a time
  through one taller than the view."
  [dialog rows visible delta]
  (def count (length rows))
  (def from (or (dialog :view-offset) 0))
  (var off (report-view-offset rows (max 0 (min (- count visible) (+ from delta))) visible delta))
  (when (pos? delta)
    (def unseen (+ from (list/shown-rows rows from visible)))
    (when (and (< unseen count) (> (report-whole-start rows off visible) unseen))
      (set off (report-cut-start rows from unseen visible))))
  # (A heading over rows, skipped on its own, is no row passed: it says
  # nothing alone.  One over another heads nothing: a row like any.)
  (defn passed? [i] (not (and (get (get rows i) :heading) (not (get (get rows (inc i)) :heading)))))
  (when (and (neg? delta) (some passed? (range (+ off (list/shown-rows rows off visible)) from)))
    (def low (max 0 (- from visible)))
    (def whole (report-whole-start rows low visible))
    (set off (if (< whole from) whole (fact-start rows low))))
  (def off (if (pos? delta) (max from off) off))
  (put dialog :view-offset off)
  # The selection at the edge the view moved toward keeps it there.
  (put dialog :selection (if (pos? delta) (min (dec count) (+ off visible -1)) off)))

(defn- list-step
  "Move a list's selection DELTA rows (the arrows), past headings and a
  fact's wrapped rest.  A selected fact wrapped past the view's edge is
  read whole first: the view moves to its unseen rows -- one taller than
  the view a row at a time -- and the next press moves on, so no row goes
  by unseen.  A list with facts that take nothing (/usage's sentences and
  stats) reads as a report: its arrows stop at its edges rather than wrap."
  [dialog rows delta]
  (def count (length rows))
  (def sel (min (or (dialog :selection) 0) (dec count)))
  (def off (or (dialog :view-offset) 0))
  (def visible (min count (or (dialog :view-height) count)))
  (def end (fact-end rows sel))
  (def facts (find |(not (or ($ :value) ($ :heading) ($ :continuation))) rows))
  (cond
    (and (pos? delta) (> end (+ off (list/shown-rows rows off visible))))
    (put dialog :view-offset (if (<= (- end sel) visible) (- end visible) (inc off)))
    (and (neg? delta) (< sel off))
    (put dialog :view-offset (dec off))
    (let [to (past-headings rows (wrap-selection sel count delta) delta)]
      (unless (and facts (if (pos? delta) (<= to sel) (>= to sel)))
        (put dialog :selection to)
        # A fact taller than the view, come to from below, shows its
        # last rows: the rows above it are read going on up.
        (when (and (neg? delta) (> (- (fact-end rows to) to) visible))
          (put dialog :view-offset (- (fact-end rows to) visible)))))))

(defn- pinned-heading
  "The index of the heading over the section a VISIBLE-row window from
  OFFSET over ROWS opens inside of, painted over the window's top row so
  no row shows under no date while the rest of its section scrolls; nil
  where the window opens on a heading, in a report, or one row tall, and
  where its top row is its section's last (painted over, the section
  would show no row at all: a bare heading over the next one)."
  [rows offset visible]
  (when (and (> visible 1) (pos? offset) (not (report-rows? rows)) (not (get (get rows offset) :heading))
             (get rows (inc offset)) (not (get (get rows (inc offset)) :heading)))
    (def at (do (var j (dec offset)) (while (and (>= j 0) (not (get (get rows j) :heading))) (-- j)) j))
    (when (and (>= at 0) (not (empty? (string (get (rows at) :label) ""))) (not (get (get rows (inc at)) :heading)))
      at)))

(defn dialog-body-viewport
  "[selection offset visible] for DIALOG's list in a HEIGHT-row body; the
  stored window settles to it, a heading coming into view with its rows."
  [dialog height]
  (def rows (picker-visible-rows dialog))
  # A body grown since (the window back from small): the rows above the
  # selection that a squeeze scrolled away come back into view.
  (when (and (dialog :view-height) (> height (dialog :view-height)))
    (put dialog :view-offset (min (or (dialog :view-offset) 0)
                                  (max 0 (- (or (dialog :selection) 0) (dec height))))))
  (put dialog :view-height height)
  (var [selection offset visible] (dialog-list-viewport (length rows) (dialog :selection) (dialog :view-offset) height))
  # A selected fact taller than the view is in view while any row of it
  # is: the arrows read it a row at a time (list-step).
  (def stored (or (dialog :view-offset) 0))
  (when (and (pos? visible) (< selection stored) (<= (+ stored visible) (fact-end rows selection)))
    (set offset stored))
  (when (> (dialog :view-offset) selection)
    (set offset (list/headings-above rows selection offset visible)))
  # A question's highlighted choice shows to its last word: Enter takes it.
  (when (dialog :needs-room)
    (def end (fact-end rows selection))
    (when (and (> end (+ offset visible)) (<= (- end selection) visible)) (set offset (- end visible))))
  # Nor does a section's first row show without its heading (a day's
  # session under no date): the view takes the heading back while the
  # selection stays in view, else steps past that row too.
  (when (and (> visible 1) (pos? offset) (not (report-rows? rows))
             (get (get rows (dec offset)) :heading) (not (get (get rows offset) :heading)))
    (cond (< (- selection (dec offset)) visible) (-- offset)
          (and (< offset selection) (<= (+ offset 1 visible) (length rows))) (++ offset)))
  # Deeper in a section its heading is pinned over the top row
  # (pinned-heading): the selection on that row moves the view up one.
  (when (and (= selection offset) (pinned-heading rows offset visible))
    (-- offset))
  # A one-row report view does not show a heading with its rows below it
  # (`report-view-offset'): it shows the heading's first row, not the
  # heading alone.  (The arrows step past it.)
  (when (and (report-rows? rows) (= 1 visible))
    (set offset (report-view-offset rows offset visible 1)))
  # A report's view never starts inside a fact wrapped onto several rows
  # (its tail alone reads as a fragment): it starts at the next whole one,
  # its last rows left blank, as the list's end allows.  (Going up, the
  # arrows start it at the fact's first row: report-view-offset.)  A fact
  # taller than the view could never be read whole: it is read a row at a
  # time.  A list with a selection does so too where the selection stays
  # in view (a /usage summary's sentence over its rows).
  (def start (report-whole-start rows offset visible))
  (when (or (report-rows? rows) (and (<= start selection) (< selection (+ start visible))))
    (when (> start offset) (set visible (min visible (- (length rows) start))))
    (set offset start))
  # A taller view that would end on one leaves its last row blank rather
  # than move on past a row not yet seen: the heading comes into view with
  # its first row, the next page starting at it.
  (set visible (list/shown-rows rows offset visible))
  (put dialog :view-offset offset)
  [selection offset visible])

(defn detail-heads
  "DETAIL's leading whole parts, longest first, DETAIL itself left out: it
  breaks before each ` · ' and each two-space run past a word (a figure's
  words after it, `$0.02  at API prices'), so a narrow row drops a part
  whole rather than cut inside it (a sheet's values too).  PARTS-ONLY
  breaks before each ` · ' alone: a label's words may stand two spaces
  apart (a chart's columns)."
  [detail &opt parts-only]
  (def ends (sorted (filter |(and (pos? $) (not= 32 (in detail (dec $))))
                            [;(string/find-all " · " detail) ;(if parts-only [] (string/find-all "  " detail))])))
  (reverse (distinct (map |(string/slice detail 0 $) ends))))

(defn- row-detail-heads
  "The forms ROW's DETAIL takes whole in less room than it asks, longest
  first: its leading parts (`detail-heads'), then its shorter words
  (:detail-narrow)."
  [row detail]
  [;(detail-heads detail) ;(if-let [[words] (row :detail-narrow)] [words] [])])

(defn dialog-entry-segs
  "One list row: the primary column in the accent while selected, the
  system tone otherwise, trailing fields muted, two spaces between columns."
  [row selected &named marker tabbed room columns header under]
  (def key (if tabbed "" (row :key)))
  (var detail (string (row :detail) (if selected (row :suffix) "")))
  # The detail the row asks for, to tell one cut or dropped for room.
  (var asked detail)
  (def primary (cond (row :heading) (or (row :tone) :muted)
                     (and selected (index-of (row :tone) [nil :own-model])) :dialog-accent
                     (row :tone) (row :tone)
                     :system))
  (var key-segs (picker-field-segs row :key key primary))
  # A heading is bold, as a sheet's section names are: without colour
  # (NO_COLOR) its muted tone alone would read as one more row to pick.
  (defn label-segs-of [text]
    (def segs (picker-field-segs row :label text (if (or (pos? (length key)) (row :label-muted)) :muted primary)))
    (if (row :heading) (map |(merge $ {:bold true}) segs) segs))
  (var label-segs (if-let [segs (row :label-segs)]
                    (if (row :heading) (map |(merge $ {:bold true}) segs) segs)
                    (label-segs-of (row :label))))
  # A name of any length (:no-size, a session's title) has a column of its
  # own, as wide as those names ask where the room allows (columns 5).
  # Its details' room bounds it (columns 7), the table's title over them
  # too: the header stands over the details it names, the title cut for
  # it.  A report's (/status) is the label column every fact starts past.
  (def columns (if (and columns (row :no-size) (get columns 5) (not= :report (get columns 3)))
                 (let [c (array ;columns) w (max (columns 1) (columns 5))]
                   (put c 1 (if (nil? (get columns 7)) w (min w (columns 7)))) c)
                 columns))
  # A detail left fewer than dialog-detail-least columns is left out.
  (defn detail-fits [left]
    (>= left (min dialog-detail-least (theme/text-display-width detail))))
  # A detail of parts (`detail-heads': most wanted first, a table's
  # spend) too wide for LEFT keeps the leading ones that fit whole --
  # `$0.004', not nothing, `loaded · 0.1.0', not `loaded · 0.…' -- and is
  # cut only when not even its first one does.
  # Under a table's HEADER (its heading's detail, naming the parts), a
  # row keeps no more parts than the header keeps whole in that room: no
  # value shows without the word over it.
  # The header itself (its rows' details UNDER it) names no more parts
  # than every one of them shows: no word stands over an empty column.
  (defn parts [t] (inc (length (string/find-all " · " t))))
  (defn parts-in [t left]
    (if-let [h (find |(<= (theme/text-display-width $) left) [t ;(detail-heads t)])] (parts h) 0))
  (defn detail-in [left]
    (def most (cond (and header (> (theme/text-display-width header) left))
                    (when-let [h (find |(<= (theme/text-display-width $) left) (detail-heads header))] (parts h))
                    (and under (not (empty? under))) (min ;(map |(parts-in $ left) under))))
    (def heads (filter |(or (nil? most) (<= (parts $) most)) [detail ;(row-detail-heads row detail)]))
    (def whole (find |(<= (theme/text-display-width $) left) heads))
    (cond (= most 0) ""
          whole whole
          # A folder keeps its end, the part that names it, at the room this
          # paint gives (a resize cuts it afresh), `…/tail' as the sessions
          # list writes one.
          (and (row :detail-path) (detail-fits left))
          (let [p (text/clip-path detail left)] (if (string/has-prefix? "/…/" p) (string/slice p 1) p))
          (detail-fits left) (if most (last heads) (get-in row [:detail-narrow 0] detail))
          (get-in row [:detail-narrow 1] "")))

  # The column a tucked detail's label ends at, or false.
  (var tucked false)
  # A yielding row's section (columns 6): the column its details start at, or no detail.
  (def section (and columns (row :detail-yields) (not (row :no-size)) (get columns 6)))
  (def columns (if (number? section) (let [c (array ;columns)] (put c 1 section) c) columns))
  (when (= :drop section) (set detail ""))
  (when columns
    (when-let [cs (get columns 4) cols (row :detail-cols)]
      (def words (and (row :detail-cols-words) (dec (length cols))))
      (set detail (string/join (seq [[i w] :pairs cs]
                                 (let [t (string (get cols i ""))]
                                   (if (= i words) t
                                     (string (lay/spaces (max 0 (- w (theme/text-display-width t)))) t))))
                               "  "))
      (set asked detail))
    (set key-segs (lay/clip-segs key-segs (columns 0) :mark "…"))
    # A row with no detail of its own (a line of text, a heading) has the
    # detail column free: its label runs across it, not cut at the column.
    (defn room-past-key [] (- room (if (pos? (columns 0)) (+ 2 (columns 0)) 0)
                              (if (pos? (columns 2)) (inc (columns 2)) 0) (if marker 2 0)))
    # A headline whose detail only qualifies it (:detail-yields) is never
    # cut for it: past its section's column the detail is dropped, and
    # with no section it follows the label where both fit.
    (def label-width (lay/segs-display-width label-segs))
    (def over (and room (> label-width (columns 1)) (or (row :detail-yields) (and (get columns 3) (not (row :no-size))))))
    # Under :label-column :most the label is what is read (a command's
    # name): it runs on whole, and the detail is what gets cut.
    # A report's labels never do: its facts line up, a long label cut to
    # the column (`channel-telegr…').
    (def run-on (and over (not= :report (get columns 3)) (not (number? section))
                     (or (<= (+ label-width 2 (theme/text-display-width detail)) (room-past-key))
                              (and (get columns 3) (not (row :detail-yields))
                                   (<= (+ label-width 2 8) (room-past-key))))))
    (when (and over (row :detail-yields) (not run-on)) (set detail ""))
    # A detail the row leaves too little room past the label's column (see
    # detail-fits below) is left out before the label is cut, so the label
    # has the row.
    (when (and room (not run-on) (pos? (length detail)) (not (row :detail-segs)))
      (def whole [detail ;(row-detail-heads row detail)])
      (defn whole-in [left] (find |(<= (theme/text-display-width $) left) whole))
      (def aligned (detail-in (- (room-past-key) (columns 1) 2)))
      # A short label whose detail the column leaves no whole part of
      # tucks it two columns past itself where a part fits whole there
      # (`* home  running here'), rather than cut or drop it.
      # Every short label that tucks tucks at one column, past the widest
      # of them: `1. Claude Haiku 5.5  anthropic' over `2. Claude Opus 5.5
      # anthropic', not each two past its own.
      (defn fit-in [heads left] (find |(<= (theme/text-display-width $) left) heads))
      (def at-column (- (room-past-key) (columns 1) 2))
      (def tuck-at (max label-width
                        ;(seq [[w heads] :in (or (get columns 8) [])
                                :when (and (not (fit-in heads at-column))
                                           (< at-column (min dialog-detail-least (theme/text-display-width (first heads))))
                                           (fit-in heads (- (room-past-key) w 2)))]
                           w)))
      (def tuck (and (empty? aligned) (not header) (< label-width (columns 1))
                     (whole-in (- (room-past-key) tuck-at 2))))
      (set tucked (and tuck tuck-at))
      (set detail (or tuck aligned))
      # Nor is a name cut for its detail's shorter words.
      (when (and (> label-width (columns 1)) (index-of detail (or (row :detail-narrow) []))) (set detail "")))
    (def free (and room (zero? (length detail)) (not (row :detail-segs)) (room-past-key)))
    # Never past the row: a label column wider than what the row leaves
    # (no detail beside it at 40) is cut here, its badge kept, rather
    # than run off the panel's edge with it.
    (def room (cond (or run-on tucked) label-width
                    (and free (> free (columns 1))) free
                    (min (columns 1) (max 1 (room-past-key)))))
    # A badge (`current', `main') stays whole: the title gives way to it.
    # Where that would leave the title under six columns, the badge's (…)
    # goes first (`connected (env)' reads `connected'); the badge itself
    # goes only before the title would be cut to a lone "…", which beside
    # it says nothing.  A row's :label-lead columns (a tree row's indent and
    # fold mark) are no title: the title's room is counted past them.
    # A label with a shorter form (:label-narrow, a model's name without
    # `Claude') takes it before either is cut, and keeps it whole: the
    # badge loses its ground's two cells for it, then its own end.
    (def narrow (and (row :label-narrow) (not (row :label-segs)) (> (lay/segs-display-width label-segs) room)))
    (when narrow (set label-segs (label-segs-of (row :label-narrow))))
    (def badge (when (and (row :badge) (not (row :label-segs))) (picker-badge-segs (row :badge))))
    (def text (when badge (array/slice label-segs 0 (- (length label-segs) (length badge)))))
    (def lead (or (row :label-lead) 0))
    (def text-width (if text (lay/segs-display-width text) 0))
    (defn badge-in-room [b]
      (def chip (picker-badge-segs b))
      (if (> (+ text-width (lay/segs-display-width chip)) room) (picker-badge-segs b true) chip))
    (def badge
      (when badge
        (def [word tone] (row :badge))
        (def badge (badge-in-room (row :badge)))
        (def left (- room text-width))
        (def keep (min 6 (- text-width lead)))
        (def plain (string/trimr (string/slice word 0 (or (string/find " (" word) (length word)))))
        (def badge (cond (and (< (- room lead (lay/segs-display-width badge)) keep) (not= plain word))
                         (badge-in-room [plain tone])
                         (and narrow (< 4 left (lay/segs-display-width badge)))
                         (lay/clip-segs badge left :mark "…")
                         badge))
        (unless (< (- room lead (lay/segs-display-width badge)) 2) badge)))
    (def badge-width (if badge (lay/segs-display-width badge) 0))
    (when text (set label-segs (array/concat (array ;text) (or badge []))))
    # A label of ` · ' parts too wide keeps its leading parts whole, as a
    # detail does (`No backups yet', not `No backups yet · a…').  A fact
    # the view's last row cuts (:view-cut) says it reads on, past them.
    # A piece of a wrapped fact the view's last row cuts says it reads on:
    # its words and an … past them where that fits; else, in a view of
    # more rows (:view-cut-rest), the words from it on cut back to an …,
    # its own words showing whole a row up once the view moves -- in a view
    # of one row its words would never show, and stay whole.
    (def view-cut (and (row :view-cut) (not badge) (not (row :label-segs)) (not= (row :label) (row :wrap-rest))))
    (def view-rest (and view-cut (row :view-cut-rest) (> (+ (lay/segs-display-width label-segs) 2) room)))
    (when view-rest (set label-segs (label-segs-of (row :wrap-rest))))
    (when (and (not badge) (not (row :label-segs)) (> (lay/segs-display-width label-segs) room))
      (def more (if (row :view-cut) " …" ""))
      (when-let [head (find |(<= (theme/text-display-width (string $ more)) room)
                            (detail-heads (if view-rest (row :wrap-rest) (row :label)) true))]
        (set label-segs (label-segs-of (string head more)))))
    (when (and view-cut (not view-rest) (<= (+ (lay/segs-display-width label-segs) 2) room))
      (set label-segs (label-segs-of (string (row :label) " …"))))
    (set label-segs
         (if (and badge (> (lay/segs-display-width label-segs) room) (>= (- room badge-width) 2))
           (array/concat (lay/clip-segs text (- room badge-width) :mark "…" :tight (row :cut-tight)) badge)
           (lay/clip-segs label-segs room :mark "…" :tight (row :cut-tight) :words (row :heading)))))
  (def key-width (if columns (columns 0) (lay/segs-display-width key-segs)))
  (def label-width (cond (and columns (not tucked)) (columns 1)
                         tucked tucked
                         (lay/segs-display-width label-segs)))
  (def mark-width (if columns (columns 2) (theme/text-display-width (row :mark))))
  (defn pad [gap want have] (lay/spaces (+ gap (max 0 (- want have)))))
  (def segs @[])
  # A wrapped row's continuation is lifted with its lead, but the `›' marks
  # the lead alone: on every piece, two rows read as selected.
  (when marker (array/push segs (seg :text (if (and selected (not (row :continuation))) (string list/selected-mark " ") "  ") :tone primary)))
  (when (pos? mark-width)
    (array/push segs (seg :text (row :mark) :tone (row :mark-tone))
                (seg :text (pad 1 mark-width (theme/text-display-width (row :mark))) :tone primary)))
  (when (pos? key-width)
    (array/concat segs key-segs @[(seg :text (pad 2 key-width (lay/segs-display-width key-segs)) :tone primary)]))
  (array/concat segs label-segs)
  (def gap (pad 2 label-width (lay/segs-display-width label-segs)))
  (when (and room (pos? (length detail)) (not (row :detail-segs)))
    (set detail (detail-in (- room (lay/segs-display-width segs) (length gap)))))
  (when (pos? (length detail))
    (if-let [tinted (row :detail-segs)]
      (array/concat segs @[(seg :text gap :tone :muted)] tinted
                    (if (and selected (pos? (length (row :suffix)))) @[(seg :text (row :suffix) :tone :muted)] @[]))
      # Cut inside the detail, not back past it: a whole-row cut going
      # back to a word's start would leave the label and a lone `…'.
      (let [d [(seg :text detail :tone :muted)]
            left (and room (- room (lay/segs-display-width segs) (length gap)))]
        (array/concat segs [(seg :text gap :tone :muted)]
                      (if left (lay/clip-segs d left :mark dialog-row-overflow-mark) d)))))
  # A row's folder follows its detail on every row, shortened from its
  # middle (its head, an …, its last folders) to what the row leaves.  It
  # says less than the detail: where the detail was cut or dropped for
  # room, the folder goes too, and a short one goes rather than be cut
  # (`~/.no…ode' names nothing).
  (def path (and (pos? (length (row :path))) (= detail asked) (util/home-abbreviated (row :path))))
  # With no detail before it, it starts at the details' column where that
  # leaves it room, so such rows' folders line up.
  (defn said-past [gap least]
    (def left (and room path (- room (lay/segs-display-width segs) (length gap))))
    (when (and left (>= left least) (or (<= (theme/text-display-width path) left) (>= (theme/text-display-width path) 12)))
      (string gap (paint/clipped-path path left))))
  (if-let [text (or (when (empty? asked) (said-past gap 12)) (said-past "  " 8))]
    (array/push segs (seg :text text :tone :muted))
    segs))

(defn- summary-marker
  "The muted line a cut summary ends on: the rows past it below (BELOW) and
  above (ABOVE), and the way to them.  :summary-form, set where the panel
  is measured so the line fits, is [way words one]: way :long says it
  whole, :short names the key, nil leaves it out; words nil drops the word
  `lines', a narrow panel's last room; one counts only the rows the key
  goes to, so a narrow scrolled panel still names its key."
  [dialog below above]
  (def [way words one] (or (dialog :summary-form) [:long true]))
  (def lines |(if words (string " " (util/plural-word $ "line")) ""))
  (def counts (cond (or (zero? above) (and one (pos? below))) (string "… " below " more" (lines below))
                    (or (zero? below) one) (string "… " above (lines above) " above")
                    (string "… " below " more" (lines below) ", " above " above")))
  (def key (if (pos? below) "pgdn" "pgup"))
  (string counts
          (case way
            # Rows both ways, both counted: both keys, each to its own.
            :long (cond (not (dialog :summary-scrolls)) ": a taller window shows them"
                        (and (pos? below) (pos? above) (not one)) ": pgup and pgdn show them"
                        (string ": " key " shows them"))
            :short (if (dialog :summary-scrolls) (string " · " key) "")
            "")))

(defn- summary-window-end
  "Where DIALOG's summary window from OFFSET, FITS rows tall, ends: at the
  last part's start (:summary-breaks) it holds, where the window is half
  full or more there, or where it opens on a part and the part after fits
  whole in the next window; else full, inside a part.  So a window that
  ends inside a step carries no blank rows, none shows a row another
  showed, and each but the last moves PgDn half a window or more -- but
  past a short part, rather than open the next part that fits whole
  midway.  So too a part a full window would leave under half a window
  of, ahead of a part that fits whole: it is split evenly over two
  windows, and the next part opens a window of its own."
  [dialog offset fits]
  (def breaks (or (dialog :summary-breaks) []))
  (def n (length (or (dialog :summary-rows) [])))
  (def end (+ offset fits))
  (def at (last (filter |(< offset $ (inc end)) breaks)))
  (def part-end (or (find |(> $ end) breaks) n))
  (cond (>= end n) n
        (and at (or (>= (* 2 (- at offset)) fits)
                    (and (index-of offset breaks)
                         (<= (- (or (find |(> $ at) breaks) n) at) fits))))
        at
        (and (not at) (< part-end n) (< (* 2 (- part-end end)) fits)
             (<= (- (or (find |(> $ part-end) breaks) n) part-end) fits))
        (+ offset (math/ceil (/ (- part-end offset) 2)))
        end))

(var- summary-page-offsets nil)

(defn- summary-last-offset
  "The furthest DIALOG's summary scrolls with FITS rows of it shown: where
  its last window starts, PgDn from its top (`summary-page-down'), so the
  last window opens on the first row the one before it left, never on a
  wrapped line's tail nor on rows another window showed; it holds the
  summary's tail over blank rows where that is shorter than a window."
  [dialog fits]
  (last (summary-page-offsets dialog fits)))

(defn- summary-cut
  "DIALOG's summary cut to :summary-cap, its window from OFFSET (the
  dialog's own unless given): [rows marker], the rows shown and the muted
  line among them, nil when none shows.  See `summary-shown'."
  [dialog &opt offset]
  (def rows (or (dialog :summary-rows) []))
  (def cap (min (length rows) (max 1 (or (dialog :summary-cap) (length rows)))))
  (def asked (or offset (dialog :summary-offset) 0))
  (def offset (if (and (dialog :summary-scrolls) (pos? asked))
                (max 0 (min asked (summary-last-offset dialog (max 1 (dec cap)))))
                0))
  (cond
    (= cap (length rows)) [rows nil]
    # One row: the row itself says more than a count of the rows it leaves
    # out would; PgDn pages it a row at a time.  Where :summary-form leaves
    # it room, the row names the key to the rest; else, with rows after
    # it, it is marked cut, and the last row is not.  The marker is the
    # row, measured as the line a longer summary ends on is.
    (= cap 1)
    (let [row (rows offset)
          below (- (length rows) offset 1)
          [way] (or (dialog :summary-form) [:long true])
          key (when (and way (dialog :summary-scrolls)) (cond (pos? below) "pgdn" (pos? offset) "pgup"))
          row (cond key @[;row (seg :text (string " · " key) :tone :muted)]
                    (pos? below) @[;row (seg :text "…" :tone (get (last row) :tone :muted))]
                    row)]
      [@[row] row])
    (pos? offset)
    (let [end (summary-window-end dialog offset (dec cap))
          below (- (length rows) end)
          marker [(seg :text (summary-marker dialog below offset) :tone :muted)]]
      [(if (pos? below)
         @[;(array/slice rows offset end) marker]
         @[marker ;(array/slice rows offset end)])
       marker])
    (let [fits (dec cap)
          # A summary that pages ends its first window where PgDn opens the
          # next (`summary-window-end'), so none shows a row twice.
          shown (if-let [breaks (dialog :summary-breaks)]
                  (if (dialog :summary-scrolls) (summary-window-end dialog 0 fits)
                    (max 0 ;(filter |(<= $ fits) breaks)))
                  fits)
          # A window that pages and would hold only the walk's state (its
          # first :summary-state-parts parts) over blank rows shows the
          # next part's start under it: PgDn then opens on that part
          # whole.  A guide's own first step ends its window whole.
          state (or (dialog :summary-state-parts) 0)
          shown (if (or (zero? shown)
                        (and (dialog :summary-scrolls) (pos? state)
                             (= shown (get (dialog :summary-breaks) state))))
                  fits shown)
          hidden (- (length rows) shown)
          marker [(seg :text (summary-marker dialog hidden 0) :tone :muted)]]
      [@[;(array/slice rows 0 shown) marker] marker])))

(defn summary-shown
  "DIALOG's summary rows the panel has room for (:summary-cap, set where the
  panel is measured): the first ones, so the list keeps rows of its own,
  the last of them a muted line saying how many went and what shows them
  (`summary-marker'), never a cut nothing marks.  A summary of wrapped parts
  names where each starts (:summary-breaks, row indexes): the cut falls
  there, never inside a part but the first, whose start (the walk's state)
  beats nothing; where the first :summary-state-parts parts are a walk's
  state, a paging first window shows the next part's start under them.
  A summary that scrolls (:summary-scrolls, moved by
  PgUp/PgDn) shows the rows from :summary-offset on, cut at a part's start
  too; scrolled to its end, the line counting the rows above comes first,
  over the rows it counts.  A summary cut to one row shows that row and
  no count, from :summary-offset where it pages: the key to the rest after
  it where it fits, else `…' where rows follow it.  A window a part's start cuts short is filled
  with blank rows before its line, so the panel keeps its height while the
  summary pages."
  [dialog]
  (def [shown marker] (summary-cut dialog))
  (def cap (dialog :summary-cap))
  (if (and marker (dialog :summary-scrolls) (< (length shown) cap))
    (let [at (if (= marker (first shown)) (length shown) (dec (length shown)))]
      @[;(array/slice shown 0 at) ;(seq [_ :range [0 (- cap (length shown))]] []) ;(array/slice shown at)])
    shown))

(defn- summary-page-down
  "Where PgDn takes DIALOG's summary from OFFSET, FITS rows a window: to
  the row after the ones that show (where `summary-window-end' ends the
  window), or the start of the
  part they cut where that part fits whole in one window; OFFSET itself
  where the window shows the summary's end already."
  [dialog offset fits]
  (def breaks (or (dialog :summary-breaks) []))
  (def n (length (or (dialog :summary-rows) [])))
  (def down (if (zero? offset)
              (max 1 (dec (length (first (summary-cut dialog 0)))))
              (summary-window-end dialog offset fits)))
  # A part the window cut under the rows before it (the first window's,
  # filled) opens the next window whole, where it fits in one.
  (def start (last (filter |(< offset $ down) breaks)))
  (def whole (and start (not (index-of down breaks))
                  (<= (- (or (find |(> $ start) breaks) n) start) fits)))
  (def next (if whole start down))
  (if (< offset next n) next offset))

# Where DIALOG's summary windows start, FITS rows each (its cap's, by
# default), PgDn from its top to its end: @[0] when it is not cut.
(set summary-page-offsets
  (fn summary-page-offsets
    [dialog &opt fits]
    (def offsets @[0])
    (def cap (dialog :summary-cap))
    (when (and cap (< cap (length (or (dialog :summary-rows) []))))
      (def fits (or fits (max 1 (dec cap))))
      (forever
        (def next (summary-page-down dialog (last offsets) fits))
        (when (<= next (last offsets)) (break))
        (array/push offsets next)))
    offsets))

(defn- summary-pages
  "How many windows DIALOG's summary pages through, PgDn from its top to
  its end; 1 when it is not cut."
  [dialog]
  (length (summary-page-offsets dialog)))

(defn summary-ways
  "Which ways DIALOG's cut summary pages from the window it shows: [up
  down], true where PgUp or PgDn moves it."
  [dialog]
  (def fits (max 1 (dec (or (dialog :summary-cap) 1))))
  (def offset (max 0 (min (or (dialog :summary-offset) 0) (summary-last-offset dialog fits))))
  [(pos? offset) (> (summary-page-down dialog offset fits) offset)])

(defn- summary-page-move
  "PgUp/PgDn (ACTION) over DIALOG's summary when it scrolls and is cut: a
  window of it on.  True when it took the key."
  [dialog action]
  (when (and (dialog :summary-scrolls) (dialog :summary-cap) (index-of action [:page-up :page-down]))
    # Down as `summary-page-down' says; up back to the window PgDn came
    # from, so PgUp shows the windows PgDn did, in turn.
    (def fits (max 1 (dec (dialog :summary-cap))))
    (def offset (or (dialog :summary-offset) 0))
    (def want (if (= action :page-up) (or (last (filter |(< $ offset) (summary-page-offsets dialog))) 0)
                (summary-page-down dialog offset fits)))
    (put dialog :summary-offset (max 0 (min want (summary-last-offset dialog fits))))
    true))

(defn bare-header?
  "Whether DIALOG's header has nothing under its title row: no search, no
  subtitle, no summary -- no third row, and one blank, not three."
  [dialog]
  (and (not (dialog :searchable)) (empty? (or (dialog :summary-rows) []))
       (zero? (length (or (dialog :subtitle) "")))))

(defn dialog-header-row-count
  "Header rows: tab row, blank, summary (or its rows), blank; TIGHT
  without the blanks.  A bare header is its title row and a blank."
  [dialog &opt tight]
  (or (dialog :header-rows)
      (if (bare-header? dialog) (if tight 1 2)
        (+ (if tight 1 3) (max 1 (length (summary-shown dialog)))))))


(defn dialog-input-caret
  "DIALOG's field caret: a byte offset into :input, at its end unless a key
  moved it (:input-caret), never past it."
  [dialog]
  (def n (length (dialog :input)))
  (min n (or (dialog :input-caret) n)))

(defn dialog-input-refuse
  "Say WHY in the danger tone where DIALOG's field explains itself (the
  line under it), or under the title for a dialog with no field: the
  field's text was refused.  The next edit to the field puts its own line
  back."
  [dialog why]
  (unless (dialog :input-refused)
    (put dialog :input-refused [(dialog :subtitle) (dialog :summary-tone) (dialog :input-context) (dialog :input-context-tone)]))
  (if (dialog :input-label)
    (do (put dialog :input-context why) (put dialog :input-context-tone :danger))
    (do (put dialog :subtitle why) (put dialog :summary-tone :danger)))
  (forget-visible-memo dialog))

(defn- input-edited
  "DIALOG's field took an edit: a refusal's words give way to the field's
  own, and a line under it that follows the text (:input-context-for, a
  function of it) is said again."
  [dialog]
  (when-let [[line tone context context-tone] (dialog :input-refused)]
    (put dialog :subtitle line)
    (put dialog :summary-tone tone)
    (put dialog :input-context context)
    (put dialog :input-context-tone context-tone)
    (put dialog :input-refused nil)
    (forget-visible-memo dialog))
  (when-let [f (dialog :input-context-for)]
    (put dialog :input-context (f (dialog :input)))
    (forget-visible-memo dialog)))

(defn dialog-input-saving
  "DIALOG's field stays open while SENT, the text entered, is saved: WORDS
  (`Saving…') stand under it, and :saving says so.  Nil WORDS: answered,
  its own line is back.  => then, the text entered there meanwhile
  (dialog-input-later), to be asked for now, else whether other text than
  was sent stands in the field, which then stays open."
  [dialog words &opt sent]
  (forget-visible-memo dialog)
  (if words
    (do (input-edited dialog)
      (put dialog :saving [(dialog :input-context) (dialog :input-context-tone) (string/trim sent)])
      (put dialog :input-later nil)
      (put dialog :input-context words)
      (put dialog :input-context-tone nil))
    (when-let [[line tone sent] (dialog :saving)]
      (put dialog :saving nil)
      (put dialog :input-context line)
      (put dialog :input-context-tone tone)
      (or (dialog :input-later) (not= sent (string/trim (dialog :input)))))))

(defn dialog-input-later
  "Enter on DIALOG's field with TEXT while what it held is saved: kept to
  be asked for next (dialog-input-saving), the same text again for nothing.
  Whether it is being saved."
  [dialog text]
  (when-let [[_ _ sent] (dialog :saving)]
    (put dialog :input-later (when (not= (string/trim text) sent) text))
    true))

(defn- input-take
  "F, DIALOG's field as an edit left it, taken: its text and its caret."
  [dialog f]
  (def edited (not= (f :text) (dialog :input)))
  (put dialog :input (f :text))
  (put dialog :input-caret (f :caret))
  (when edited (input-edited dialog)))

(defn dialog-input-key
  "Key CODE against DIALOG's field at its caret, held to :input-max
  characters (not bytes: a name in Japanese gets the 64 the hint promises).
  True when the field took it."
  [model dialog code &named ctrl alt]
  # A masked field keeps its caret at the end, where the mask cannot hide
  # it: ctrl+u then clears the whole secret, as its hint says.
  (def f @{:text (dialog :input) :caret (if (dialog :input-secret) (length (dialog :input)) (dialog-input-caret dialog))})
  (when (type-into model dialog f code (dialog :input-max) :ctrl ctrl :alt alt)
    (when (dialog :input-secret) (put f :caret (length (f :text))))
    (input-take dialog f)
    true))

(defn pasted-line
  "Pasted TEXT as the one line a field takes: its lines joined with a space,
  not glued end to end, a tab a space, terminal colour codes and control
  characters gone, and each space copied from a page a plain one -- but in
  a PATH, whose file may be named with one."
  [text &opt path]
  (def plain (string/replace-all "\t" " " (format/plain-error-text text)))
  (string/join (filter |(not (empty? $)) (map string/trim (string/split "\n" (if path plain (util/plain-spaced plain))))) " "))

(defn dialog-input-insert
  "TEXT put in DIALOG's field at its caret, held to :input-max characters.
  Whether some of it was cut."
  [dialog text]
  (def f @{:text (dialog :input) :caret (dialog-input-caret dialog)})
  (def cut (insert-held f text (dialog :input-max)))
  (input-take dialog f)
  cut)

(defn dialog-input-field "[label shown] of a dialog in input mode, or nil." [dialog]
  (when (and dialog (dialog :input-label))
    [(dialog :input-label)
     (if (dialog :input-secret) (string/repeat "*" (length (dialog :input))) (dialog :input))]))

(defn- caret-window
  "[shown before-caret] of VALUE, its caret at byte CARET, in ROOM columns:
  the value whole while it fits with the caret's column, else from where
  the caret stays in view, a leading `…' marking what went before and a
  trailing one what goes on past the room.  Under four columns there is no
  room for a `…': what stands before the caret shows, as much as fits."
  [value caret room]
  (def before (string/slice value 0 caret))
  # A view that does not start at 0 has its … ahead of it, a column.
  (defn view [bound]
    (def start (field/window-start value caret bound 1))
    (if (pos? start) [(string "…" (string/slice value start)) (string "…" (string/slice value start caret))]
      [value before]))
  # Text going on past the room is cut there to a trailing `…', the
  # character under the caret kept left of it (a wide one needs its two
  # columns): the caret's bound narrows until it is.
  (if (< room 4)
    (let [start (field/window-start value caret room)]
      [(text/take-prefix (string/slice value start) (max 0 room)) (string/slice value start caret)])
    (do (var bound room)
      (var out nil)
      (while (nil? out)
        (def [shown at] (view bound))
        (def kept (text/take-prefix shown (dec room)))
        (cond (= (length shown) (length (text/take-prefix shown room))) (set out [shown at])
              (or (> (theme/text-display-width kept) (theme/text-display-width at)) (<= bound 2))
              (set out [(string kept "…") at]))
        (-- bound))
      out)))

(defn dialog-input-window
  "[label shown before-caret room] of DIALOG's field in a WIDTH-column panel:
  its value in the ROOM columns after its label (`caret-window').  A label
  too long to leave the value dialog-input-field-min columns is cut: what
  is typed is what the row is for."
  [dialog width]
  (def [field-label value] (dialog-input-field dialog))
  (def across (- (docked-panel-room width) dialog-input-field-gap 1))
  (def label (text/clip-at-word field-label (max 1 (- across dialog-input-field-min))))
  (def room (- across (theme/text-display-width label)))
  [label ;(caret-window value (min (length value) (dialog-input-caret dialog)) room) room])

(defn- search-window
  "[shown before-caret] of DIALOG's search in ROOM columns (`caret-window'):
  what is typed past the room scrolls, the caret kept in view."
  [dialog room]
  (caret-window (or (dialog :search) "") (picker-search-caret dialog) room))

(defn dialog-field-rows
  "The rows DIALOG's body shows in place of a list in the input mode: the
  field, else nil.  An empty field reads its :input-placeholder (a token
  already kept, the name an empty name leaves), cut with an … where the
  field ends, else (empty)."
  [dialog width surface]
  (when (dialog :input-label)
    (def [field-label value _ room] (dialog-input-window dialog width))
    # The context wraps rather than cut mid-word: its end is often the
    # part that explains the field.  It shows the rows the panel can
    # spare (`docked-heights-at'), one at least -- the blank row over it
    # too, where it needs more: a note cut short ends its last row with
    # an …, not mid-sentence where the panel ends.
    (def across (max 8 (- width docked-panel-pad-left docked-panel-pad-right docked-panel-content-col)))
    (def note (if (and (pos? (length (dialog :input-context))) (not (dialog :input-context-yields)))
                (text/wrap (dialog :input-context) across :soft true) []))
    (def spare (max 1 (or (dialog :input-context-rows) 3)))
    (def over (> (length note) spare))
    @[(docked-panel-row [(seg :text field-label :tone :system) (seg :text (lay/spaces dialog-input-field-gap) :tone :system)
                         (if (pos? (length value)) (seg :text value :tone :composer)
                           # A long placeholder (a session's first prompt) is cut where the field ends.
                           (seg :text (text/clip-at-word (or (dialog :input-placeholder) "(empty)") room) :tone :muted))]
                        width surface)
      ;(if over [] [(docked-panel-row [] width surface)])
      ;(map |(docked-panel-row [(seg :text $ :tone (or (dialog :input-context-tone) :muted))] width surface)
            (text/cap-lines note (if over (inc spare) spare) across))]))

(defn- fit-dialog-width
  "Hand WIDTH, the panel's, to DIALOG's :on-width before its rows are read:
  a pane whose rows are wrapped text (/btw) wraps them again at it."
  [dialog width]
  # A :wrap row's room is the room the painter gives its row: past the
  # scrollbar, the cell kept clear beside it once the rows scroll at this
  # width (:wrap-scrolls, `docked-dialog-list-rows'), and the `› ' column
  # when it shows -- wrapped wider, a piece would be cut with a `…'.
  (def room (- (docked-panel-room width true) (if (= width (dialog :wrap-scrolls)) 1 0)
               (if (option-marker? dialog (docked-panel-surface-bg)) 2 0)))
  (def was (dialog :wrap-room))
  # The selection counts wrapped rows: wrapped first, or again at a new
  # width, it is moved to the same fact's first row, not left on the row now
  # at its number (another fact, or a continuation no `›' marks).
  (if (and (not= was room) (find |($ :wrap) (dialog :rows)))
    (let [leads |(seq [[i r] :pairs $ :unless (r :continuation)] i)
          before (leads (picker-visible-rows dialog))
          nth (dec (length (filter |(<= $ (dialog :selection)) before)))]
      (put dialog :wrap-room room)
      (when-let [at (and (>= nth 0) (get (leads (picker-visible-rows dialog)) nth))]
        (put dialog :selection at)))
    (put dialog :wrap-room room))
  # A list with no search says what it is for in its subtitle (/import's
  # `preview first, then apply'): wider than the panel, it is wrapped into
  # the summary's rows, the rows the panel has to spare showing it whole --
  # past three rows as :subtitle-narrow, where given, says it: what is
  # needed first, first.
  (def sub (or (dialog :subtitle) ""))
  (def sub-room (docked-panel-room width))
  (def memo (dialog :subtitle-wrap))
  (when (and (not (dialog :searchable))
             (or (empty? (or (dialog :summary-rows) [])) (and memo (= (dialog :summary-rows) (memo 3))))
             (not (and memo (= sub (memo 0)) (= sub-room (memo 1)) (= (dialog :summary-tone) (memo 2)))))
    (def whole (if (> (theme/text-display-width sub) sub-room) (text/wrap sub sub-room :soft true) @[]))
    (def rows (map |[(seg :text $ :tone (dialog :summary-tone))]
                   (if (and (dialog :subtitle-narrow) (> (length whole) 3)) (text/wrap (dialog :subtitle-narrow) sub-room :soft true) whole)))
    (put dialog :summary-rows rows)
    (put dialog :subtitle-wrap [sub sub-room (dialog :summary-tone) rows]))
  (when-let [f (dialog :on-width)] (f dialog width)))

(defn- empty-list-text
  "What DIALOG's list says where it shows no row: a search's no-match, else
  its :empty-label."
  [dialog]
  (or (and (dialog :searchable) (pos? (length (dialog :search)))
           (pos? (length (dialog :rows)))
           (no-match-label dialog))
      (dialog :empty-label)))

(defn dialog-content-rows
  "Body rows DIALOG's content fills at WIDTH: a list with no row the rows
  its empty label wraps to, so a sentence is read whole where it fits."
  [dialog width]
  (fit-dialog-width dialog width)
  (if-let [field (dialog-field-rows dialog width nil)]
    (length field)
    (let [shown (length (picker-visible-rows dialog))
          label (when (zero? shown) (empty-list-text dialog))]
      (if (and (string? label) (pos? (length label)))
        (max 1 (length (text/wrap label (max 1 (docked-panel-room width)))))
        (max 1 shown)))))

(defn- tallest-tab-rows
  "Body rows the tallest of DIALOG's tabs fills at WIDTH, so a tabbed panel
  opens at the height every tab fits and no first visit moves the strip.  A
  dialog that lays its rows out anew for each tab (:rows-by-tab) holds only
  the current tab's rows, so it is measured at that tab."
  [dialog width]
  (def tabs (dialog :tabs))
  # Fitted on the tab shown first: a new width moves the selection by the
  # shown tab's facts, not by those of the first tab measured.
  (fit-dialog-width dialog width)
  (if (or (nil? tabs) (dialog :rows-by-tab)) (dialog-content-rows dialog width)
    (let [key [(dialog :rows) (length (dialog :rows)) (dialog :search) width]
          memo (dialog :tallest-tab-memo)]
      (if (and memo (= (memo 0) key)) (memo 1)
        (let [here (dialog :tab)
              visible (dialog :visible-memo)
              tallest (max ;(seq [i :range [0 (length tabs)]]
                              (put dialog :tab i)
                              (put dialog :visible-memo nil)
                              (dialog-content-rows dialog width)))]
          (put dialog :tab here)
          (put dialog :visible-memo visible)
          (put dialog :tallest-tab-memo [key tallest])
          tallest)))))

(defn dialog-body-height
  "Body rows the panel holds: a tabbed panel its tallest tab's; a live query
  never shrinks it, nor a step to a shorter tab (the strip stays where it
  was clicked)."
  [dialog width]
  (def rows (tallest-tab-rows dialog width))
  (def held (and (or (pos? (length (dialog :search))) (dialog :tabs)) (dialog :body-floor)))
  (def floor (max rows (or held 0)))
  (put dialog :body-floor floor)
  floor)

(defn dialog-picture-rows
  "[rows whole lead]: the rows DIALOG's picture takes over a BODY-row body
  WIDTH wide (its blank counted), whether whole, and the lead columns when it
  stands beside the list."
  [dialog body width]
  (def picture (dialog :picture))
  (if (nil? picture) [0 false nil]
    (let [rows (picture :rows)
          lines (math/ceil (/ (length rows) 2))
          wide (max ;(map length rows))
          room (docked-panel-room width)]
      (cond (and (picture :beside) (<= lines body) (<= (+ wide picture-beside-gap picture-beside-list-room) room))
            [0 true (+ wide picture-beside-gap)]
            (and (<= (+ lines 2) body) (<= wide room)) [(inc lines) true nil]
            (>= body 3) [2 false nil]
            [0 false nil]))))

(defn picture-lines
  "ROWS (strings of 1 ink and 0 paper) as half-block text, two pixel rows a
  line; PAPER-LIT draws the paper as the glyph."
  [rows paper-lit]
  (def wide (max ;(map length rows)))
  (defn lit [row x] (and row (= paper-lit (not (and (< x (length row)) (= (chr "1") (in row x)))))))
  (seq [i :range [0 (length rows) 2]]
    (def top (get rows i))
    (def bottom (get rows (inc i)))
    (string/join (seq [x :range [0 wide]]
                   (get ["█" "▀" "▄" " "] (+ (if (lit top x) 0 2) (if (lit bottom x) 0 1)))) "")))

(defn- base36 [b]
  (cond (<= 48 b 57) (- b 48) (<= 97 b 122) (+ 10 (- b 97)) (<= 65 b 90) (+ 10 (- b 65))))

(defn picture-segs "PICTURE's lines as segment lists on a panel of SURFACE." [picture surface]
  (def rows (picture :rows))
  (if (and surface (picture :palette))
    (let [colors (map |(when (pos? (length $)) (let [s (theme/style-for-tone (keyword $))] (or (s :fg) (s :bg))))
                      (picture :palette))
          wide (max ;(map length rows))]
      (defn color [row x]
        (def i (and row (< x (length row)) (base36 (in row x))))
        (or (and i (< i (length colors)) (colors i)) surface))
      (seq [i :range [0 (length rows) 2]]
        (def top (get rows i))
        (def bottom (get rows (inc i)))
        (def out @[])
        (var x 0)
        (while (< x wide)
          (def pair [(color top x) (color bottom x)])
          (var run 1)
          (while (and (< (+ x run) wide) (deep= pair [(color top (+ x run)) (color bottom (+ x run))])) (++ run))
          (array/push out (seg :text (string/repeat "▀" run) :tone (theme/vstyle :fg (pair 0) :bg (pair 1))))
          (+= x run))
        out))
    (let [fg ((theme/style-for-tone :foreground) :fg)
          paper-lit (or (nil? surface) (nil? fg) (> (sum fg) (sum surface)))
          ink (if (picture :palette) (map |(string/join (map (fn [b] (if (= b 48) "0" "1")) $) "") rows) rows)]
      (map (fn [line] @[(seg :text line :tone :foreground)]) (picture-lines ink paper-lit)))))

(defn- dialog-tab-segs [dialog &opt gap count-gap]
  # With 16 colours or none (NO_COLOR's profile), the chip's fill may not
  # show: brackets say which tab is on.  GAP goes between the tabs,
  # COUNT-GAP between a tab's label and its count.
  (def none (index-of (theme/effective-color-profile) [:none :ansi]))
  (def out @[])
  (eachp [i tab] (or (dialog :tabs) [])
    (def on (= i (dialog :tab)))
    (def text (string (tab :label) (if (tab :count) (string (or count-gap "  ") (tab :count)) "")))
    (when (and (pos? i) (not= gap "")) (array/push out (seg :text (or gap "  ") :tone :muted)))
    (array/push out (seg :text (if (and on none) (string "[" text "]") (string " " text " "))
                         :tone (theme/style-for-tone (if on :sheet-chip-on :sheet-chip))
                         :target [:dialog-tab i])))
  out)

(defn- dialog-tab-window
  "The tight tab strip when even it is too wide for ROOM: the whole tabs
  around the active one that fit, a muted … on each side that has more,
  a click on it the next tab hidden that way.  A tab is never cut."
  [dialog room]
  (def segs (dialog-tab-segs dialog " " " "))
  (def tabs (seq [i :range [0 (length segs) 2]] (segs i)))
  (def n (length tabs))
  (def on (min (max 0 (or (dialog :tab) 0)) (max 0 (dec n))))
  (defn width [lo hi]
    (+ (sum (map |(theme/text-display-width ($ :text)) (array/slice tabs lo (inc hi))))
       (- hi lo) (if (pos? lo) 2 0) (if (< hi (dec n)) 2 0)))
  (var lo on)
  (var hi on)
  (var grew true)
  (while grew
    (set grew false)
    (when (and (< hi (dec n)) (<= (width lo (inc hi)) room)) (++ hi) (set grew true))
    (when (and (pos? lo) (<= (width (dec lo) hi) room)) (-- lo) (set grew true)))
  [;(if (pos? lo) [(seg :text "… " :tone :muted :target [:dialog-tab (dec lo)])] [])
   ;(seq [i :range [lo (inc hi)] s :in (if (= i lo) [(segs (* 2 i))] [(segs (dec (* 2 i))) (segs (* 2 i))])] s)
   ;(if (< hi (dec n)) [(seg :text " …" :tone :muted :target [:dialog-tab (inc hi)])] [])])

(defn- third-row-segs [dialog room]
  (cond (not (dialog :searchable))
        (when (pos? (length (dialog :subtitle))) [(seg :text (dialog :subtitle) :tone (dialog :summary-tone))])
        (pos? (length (dialog :search))) [(seg :text ((search-window dialog room) 0) :tone :composer)]
        # Faint, as the composer's ghost is: what may be typed, not what was.
        [(seg :text (search-ghost dialog) :tone :muted :dim true)]))

(defn- line
  "A panel line, a one-row ui/layout leaf named ID: `docked-panel-row` of
  SEGS on SURFACE with OPTS, at its width.  SEGS stay in its :segs for the
  pointer."
  [id segs surface & opts]
  (layout/leaf @{:id id :height 1 :segs segs
                 :rows (fn [_ [_ _ w _] _] [(docked-panel-row segs w surface ;opts)])}))

(defn shown-title
  "DIALOG's title as the header shows it: a count `(N)' of every row reads
  `(M of N)' while a search keeps M of them.  A row marked :uncounted (an
  action beside the list, as /snapshots' Fresh from files) is in neither:
  a search that keeps only such rows drops the count, never `(0 of N)'
  over a row it lists.  A tab that says its own :title shows that one."
  [dialog]
  (def title (or (get (get (dialog :tabs) (dialog :tab)) :title) (dialog :title)))
  (def total (length (filter |(not ($ :uncounted)) (or (dialog :rows) []))))
  (def suffix (string "(" total ")"))
  (if (and (dialog :searchable) (pos? (length (or (dialog :search) "")))
           (string/has-suffix? suffix title))
    (let [kept (filter |(not ($ :heading)) (picker-visible-rows dialog))
          shown (length (filter |(not ($ :uncounted)) kept))
          bare (string/trimr (string/slice title 0 (- (length title) (length suffix))))]
      (if (and (zero? shown) (not (empty? kept))) bare
        (string bare " (" shown " of " total ")")))
    title))

(def docked-tight-list-rows
  "The fewest list rows a tight docked panel's cap allows: more where the
  first window not tight shows more, never fewer though a summary there
  leaves its list less."
  6)

(defn docked-tight?
  "Whether MODEL's window is short enough that a docked panel drops its
  blank padding rows: the list gets them.  With DIALOG, also whether its
  summary was too long for the roomy panel (`docked-dialog-heights')."
  [model &opt dialog]
  (or (<= (max 4 (model :term-height)) 20) (truthy? (and dialog (dialog :tight-lent)))))

(defn fit-summary-segs
  "SEGS, a summary row, within ROOM columns: whole trailing ` · ' parts
  dropped (a segment's tail, or segments wholly) until it fits, a part's
  `, ' clauses first; the row as it was when no part is left to drop.  What
  stays is whole, so nothing marks the parts that went, as a list row's
  dropped parts are not marked (`detail-heads')."
  [segs room]
  (var out (array ;segs))
  (defn cut-at [text] (max ;(string/find-all " · " text) ;(string/find-all ", " text)))
  (while (> (lay/segs-display-width out) room)
    (def at (find-index |(or (string/find " · " ($ :text)) (string/find ", " ($ :text))) (reverse out)))
    (if (nil? at) (break)
      (let [i (- (length out) 1 at)
            part (out i)
            text (part :text)
            kept (string/slice text 0 (cut-at text))]
        (set out (array/slice out 0 i))
        (unless (empty? kept) (array/push out (merge part {:text kept}))))))
  out)

(defn- compact-title-forms
  "The titles a panel's one title row may show for DIALOG, longest first:
  its own and the tab a tabbed list shows (`Models · Decider'), then the
  tab alone -- the tab says what the rows are, so it goes last; an
  untabbed title, then without its count, marked cut (`Shortcuts…': a
  count cut to `(7' would read as seven)."
  [dialog]
  (def own (if (pos? (length (dialog :title))) (shown-title dialog) ""))
  (def tab (when (dialog :tabs) (get (get (dialog :tabs) (dialog :tab)) :label)))
  (if tab
    (if (empty? own) [tab] [(string own " · " tab) tab])
    (if-let [[bare] (peg/match ~(* (<- (to (* " (" (some (if-not ")" 1)) ")" -1)))) own)]
      [own (string bare "…")]
      [own])))

(defn- compact-title
  "DIALOG's title in ROOM columns (`compact-title-forms'): the longest form
  that fits, else the shortest cut with its mark, nothing under 4."
  [dialog room]
  (def forms (compact-title-forms dialog))
  (or (find |(<= (theme/text-display-width $) room) forms)
      (if (>= room 4) (text/clip (last forms) room) "")))

(defn- compact-title-in
  "The compact panel's title in its row of ROOM columns: a typed search
  after it keeps 8 columns (or all of it and the caret's, shorter), the
  title giving way -- and going whole when it cannot keep its first word
  (`session', not `Shortc…  …ssion')."
  [dialog room]
  (def search (or (dialog :search) ""))
  (if (empty? search) (compact-title dialog (- room 2))
    (let [t (compact-title dialog (- room 3 (min 8 (inc (theme/text-display-width search)))))
          word (first (string/split " " (last (compact-title-forms dialog))))
          word (if (string/has-suffix? "…" word) (string/slice word 0 -4) word)]
      (if (or (index-of t (compact-title-forms dialog)) (string/has-prefix? word t)) t ""))))

(defn- compact-search-room
  "The columns the compact panel's title row leaves its search: ROOM, the
  row's, less the title and the blank after it."
  [dialog room]
  (- room (theme/text-display-width (string " " (compact-title-in dialog room) "  "))))

(defn- docked-header
  "The panel's header: the title (or the tab strip), a blank, the summary's
  rows or the search row (or the subtitle), a blank; cut to :header-rows.
  TIGHT leaves the blanks out; COMPACT is the title row alone, a typed
  search said after the title."
  [dialog surface &opt tight width compact]
  (def tabs (dialog :tabs))
  (def context (string/trim (dialog :context)))
  (def tight (and tight (nil? (dialog :header-rows))))
  (def title (if (or (not tabs) (pos? (length (dialog :title))))
               [(seg :text (string " " (shown-title dialog) " " (if tabs " " "")) :tone (if tabs :muted (dialog :title-tone))
                     :bold (and (not tabs) (not= (dialog :title-tone) :dialog-accent)))] []))
  # A tab strip too wide for the panel lets the title go, then closes up
  # its gaps (between the tabs, then inside them, the chips' own padding
  # keeping them apart), then shows the whole tabs around the active one:
  # a tab is never cut.
  (def room (if width (- width docked-panel-pad-left docked-panel-pad-right) math/inf))
  (def strip (if tabs
               (or (find |(<= (lay/segs-display-width $) room)
                         [[;title ;(dialog-tab-segs dialog)] (dialog-tab-segs dialog) (dialog-tab-segs dialog " ")
                          (dialog-tab-segs dialog "" " ")])
                   (dialog-tab-window dialog room))
               title))
  (if compact
    # A tabbed list's title is its own (or the tab it shows), as untabbed.
    (line :title [;(let [t (compact-title-in dialog room)]
                     (if (empty? t) []
                       [(seg :text (string " " t " ") :tone (dialog :title-tone)
                             :bold (not= (dialog :title-tone) :dialog-accent))]))
                  ;(if (pos? (length (dialog :search)))
                            [(seg :text (string " " ((search-window dialog (compact-search-room dialog room)) 0)) :tone :composer)] [])]
          surface :col 0 :mark dialog-row-overflow-mark)
  (layout/column
    {:height (dialog :header-rows)}
    (line :title
          [;strip
           ;(if (and (not tabs) (pos? (length (dialog :context))))
              # A context too long for the row loses whole " · " parts from
              # its end, not a cut that leaves half a clock or a lone arrow.
              # The first part, what the panel is about (a home, a
              # provider), is cut with its mark rather than left out, where
              # that keeps enough of it to read.
              (let [left (- room (lay/segs-display-width title))
                    parts (string/split " · " (dialog :context))
                    fits (find |(<= (theme/text-display-width $) left)
                               (seq [n :down-to [(length parts) 1]] (string/join (array/slice parts 0 n) " · ")))
                    shown (or fits (when (>= left 6) (text/clip (first parts) left)))]
                (if shown [(seg :text shown :tone :muted)] []))
              [])]
          # A title too long for the row says it was cut: `Shortcuts (7' would read as seven.
          surface :col 0 :mark dialog-row-overflow-mark
          :right (when (and tabs (pos? (length context))) [(seg :text context :tone :muted)]))
    ;(if tight [] [(line nil [] surface)])
    ;(cond (and (bare-header? dialog) (nil? (dialog :header-rows))) []
           (pos? (length (dialog :summary-rows)))
           # A row too wide loses whole " · " parts, a column kept clear of the rail.
           (map |(line nil (fit-summary-segs $ (dec room)) surface :mark dialog-row-overflow-mark) (summary-shown dialog))
           [(line (and (dialog :searchable) :search) (third-row-segs dialog (if width (docked-panel-room width) math/inf)) surface
                  # Typed words are not cut with a mark; a subtitle or the placeholder is.
                  :mark (and (or (not (dialog :searchable)) (empty? (dialog :search))) dialog-row-overflow-mark))])
    ;(if (or tight (and (bare-header? dialog) (nil? (dialog :header-rows)))) [] [(line nil [] surface)]))))

(defn docked-dialog-list-rows
  "The body's list: the windowed rows with the scrollbar, the input body, or
  the empty label -- exactly COUNT rows; LEAD a picture beside it."
  [dialog width surface count &named lead lead-width]
  (default lead-width 0)
  (def lead (or lead []))
  (fit-dialog-width dialog width)
  # Wrapped rows that scroll lose a column to the cell beside the bar:
  # wrapped again once, narrower, at this width.
  (when (and (pos? count) (not= width (dialog :wrap-scrolls)) (find |($ :wrap) (dialog :rows))
             (> (length (picker-visible-rows dialog)) count))
    (put dialog :wrap-scrolls width)
    (fit-dialog-width dialog width))
  (when (pos? count)
    (def rows
      (or (dialog-field-rows dialog width surface)
          (let [rows (picker-visible-rows dialog)
                total (length rows)
                tabbed (truthy? (dialog :tabs))
                widths (map (fn [row] [(lay/segs-display-width (picker-field-segs row :key (row :key) :system))
                                       (lay/segs-display-width (picker-field-segs row :label (row :label) :system))
                                       (theme/text-display-width (row :mark))])
                            (dialog :rows))
                # :label-column :most fits the label column to most labels,
                # not the longest: a few long ones (a chord of three keys)
                # run on into the detail column on their own rows instead.
                most (and (= :most (dialog :label-column)) (>= (length widths) 10))
                # A report's details are the facts it exists to show (/status):
                # its labels give way to them, the few long ones running on.
                report (report-rows? (dialog :rows))
                # A row with no detail runs across the detail column, and a
                # headline's detail yields: neither sizes the label column.
                detailed? (fn [row] (or (pos? (length (or (row :detail) ""))) (row :detail-segs)))
                sizing (seq [[w row] :in (map tuple widths (dialog :rows))
                             :when (and (detailed? row) (not (row :detail-yields)) (not (row :no-size)))]
                         (w 1))
                label-widths (if (empty? sizing) (map |($ 1) widths) sizing)
                columns @[(if (or tabbed (keys-stacked? (dialog :rows) (dialog :wrap-room) tabbed)) 0
                            (max 0 ;(map |($ 0) widths)))
                          # Labels a few columns past most still align.
                          # A search's answers are few: they all line up,
                          # one named by its alias (`/clear (/new)') too.
                          (if most
                            (let [p90 ((sorted label-widths) (math/floor (* 0.9 (dec (length label-widths)))))]
                              (max 0 ;(filter |(<= $ (+ p90 4)) label-widths)
                                   ;(if (empty? (or (dialog :search) "")) []
                                      (seq [row :in rows :when (and (detailed? row) (not (row :no-size)))]
                                        (lay/segs-display-width (picker-field-segs row :label (row :label) :system))))))
                            (max 0 ;label-widths))
                          (max 0 ;(map |($ 2) widths))
                          (cond most :most report :report)]
                # (Beside a scrollbar a cell stays clear: `docked-panel-row'.)
                room (max 1 (- (docked-panel-room width true) (if (> total count) 1 0) lead-width
                               (if (option-marker? dialog surface) 2 0)
                               (if (pos? (columns 2)) (inc (columns 2)) 0)))]
            (when (some |(pos? (length ($ :detail))) rows)
              (put columns 0 (min (columns 0) (math/floor (/ room 3))))
              # The details keep half the room, or what the widest of them
              # takes when that is less: short ones (an age) leave the
              # rest to the labels rather than to blank columns (a column
              # before it, a column after, short of the bar).  A report's
              # keep what its widest fact takes, past the half, where the
              # labels keep 12 columns: a detail of ` · ' parts needs its
              # first part only (picker-row-segs keeps the parts that fit).
              (def key-room (if (pos? (columns 0)) (+ 2 (columns 0)) 0))
              (def detail-need (+ 3 (max 0 ;(map |(theme/text-display-width (string (or ($ :detail) "") (or ($ :suffix) "")))
                                                 (dialog :rows)))))
              (def facts (when report
                           (seq [r :in (dialog :rows)
                                 :let [d (string (or (r :detail) ""))
                                       w (theme/text-display-width (or (last (detail-heads d)) d))]
                                 :when (<= (+ w 3) (- room key-room 12))]
                             (+ w 3))))
              (def label-room (max 1 (- room key-room (max (min detail-need (max 14 (math/floor (/ room 2))))
                                                           ;(or facts [])))))
              (put columns 1 (min (columns 1) label-room))
              # A badged row (`current') keeps its whole title while the
              # details still keep what they need (14 columns at least): the badge is what marks it,
              # and a cut title beside it reads as two things.
              # (A badged row with no detail runs across the detail
              # column: it needs no room in the label column.)
              (def badged (max 0 ;(seq [[w row] :in (map tuple widths (dialog :rows))
                                        :when (and (row :badge) (detailed? row))]
                                    (w 1))))
              (defn detail-width [r] (theme/text-display-width (string (or (r :detail) "") (or (r :suffix) ""))))
              (def beside-badged (- room (if (pos? (columns 0)) (+ 2 (columns 0)) 0) badged 2))
              (when (and (> badged (columns 1))
                         # Not at the cost of the other rows' details: their
                         # counts cut to "2 …" read as nothing.
                         (>= beside-badged
                             (max 14 (min 32 (+ 3 (max 0 ;(seq [r :in (dialog :rows) :when (not (r :badge))] (detail-width r)))))))
                         # Nor of its own, whole: a folded session's `1 fork'
                         # is what says → opens it.
                         (>= beside-badged (max 0 ;(seq [r :in (dialog :rows) :when (and (r :badge) (detailed? r))] (detail-width r)))))
                (put columns 1 badged))
              # Where most rows' details yield (the models, the
              # snapshots), they are the list itself, not a headline over
              # it: where their names (a badge with them) and their own
              # details fit, they line up, the other rows' details keeping
              # 14 columns at least.
              (def yielders (seq [[w row] :in (map tuple widths (dialog :rows))
                                  :when (and (row :detail-yields) (detailed? row) (not (row :no-size)))]
                              [(w 1) row]))
              (def yielding (map first yielders))
              (def yields-width (max 0 ;yielding))
              (def yields-need (+ 3 (max 0 ;(map |(theme/text-display-width (string (or (($ 1) :detail) "") (or (($ 1) :suffix) ""))) yielders))))
              (when (and (>= (length yielders) 2)
                         (> (* 2 (length yielders)) (length (filter |(and (detailed? $) (not ($ :no-size))) (dialog :rows))))
                         (> yields-width (columns 1))
                         (>= (- room (if (pos? (columns 0)) (+ 2 (columns 0)) 0) yields-width)
                             (max yields-need (min detail-need 14))))
                (put columns 1 yields-width))
              # A folder with no detail before it stands in the details'
              # column: the column widens to its names where every other
              # row's detail stays whole past them.
              (def beside (max 12 ;(seq [r :in (dialog :rows) :when (and (detailed? r) (not (r :detail-yields)))] (detail-width r))))
              (each w (sort (seq [[w r] :in (map tuple widths (dialog :rows)) :when (and (not (empty? (r :path))) (not (detailed? r)))] (w 1)))
                (when (>= (- room key-room w 2) beside) (put columns 1 (max w (columns 1)))))
              # A narrow panel keeps a name its first 12 columns (and a
              # badge's beside it): the details give way, cut with their mark.
              # Where no detail keeps even a whole part beside the names
              # (sentences, as the checkpoint's moves have), a cut detail
              # tells little: the names keep their first 32 columns, the
              # details cut or left out -- the names then have the row, so
              # a wider panel never shows less of a name than a narrower one.
              # In a report (/status) the details are the facts it exists to
              # show: they keep the least they are shown in, and the names
              # give way past that.
              (def badge-room (if (some |(and ($ :badge) (detailed? $)) (dialog :rows)) 10 0))
              (def detail-left (- room key-room (columns 1) 2))
              (def fragments (and (not report)
                                  (all (fn [r] (def d (string (or (r :detail) "")))
                                         (> (theme/text-display-width (or (last (row-detail-heads r d)) d)) detail-left))
                                       (filter |(and (detailed? $) (not ($ :detail-segs))) (dialog :rows)))))
              # (Only the labels that size the column count: a yielding
              # row's long one -- the roster's `+ Install a distribution'
              # beside its homes -- runs on past it, or drops its detail.)
              (def floor (min (max 0 ;label-widths)
                              (+ (if fragments 32 12) badge-room)
                              (- room (if (pos? (columns 0)) (+ 2 (columns 0)) 0)
                                 (if (report-rows? (dialog :rows)) (+ 2 dialog-detail-least) 8))))
              (when (< (columns 1) floor) (put columns 1 floor))
              # Rows whose detail has shorter words (:detail-narrow) keep
              # their names whole beside the shortest of them, where both fit.
              (def short (seq [[w r] :in (map tuple widths (dialog :rows)) :when (r :detail-narrow)]
                           [(w 1) (theme/text-display-width (last (r :detail-narrow)))]))
              (def names (max 0 ;(map first short)))
              (when (>= (- room key-room names 2) (max 0 ;(map last short))) (put columns 1 (max names (columns 1))))
              # :no-size names (cut at the column the others set) take
              # what their own details leave, their details in one column.
              (when-let [own (seq [[w r] :in (map tuple widths (dialog :rows)) :when (r :no-size)] [(w 1) r])
                         _ (pos? (length own))]
                (def need (+ 2 (max 0 ;(map |(theme/text-display-width (string (or (($ 1) :detail) ""))) own))))
                (def key-room (if (pos? (columns 0)) (+ 2 (columns 0)) 0))
                (def bound (- room key-room need 1))
                (def widest (max 0 ;(map first own)))
                # A name keeps its first 24 columns (all of a shorter one),
                # the details their first part beside it: the name is what
                # tells the rows apart (a session's title).  A report's
                # facts (/status) are what it shows: they keep their parts.
                (def least (if report 0 (min widest 24)))
                (put columns 5 (min widest (max bound (min least (- room key-room 2 dialog-detail-least)))))
                # Where the other rows' column leaves their details too
                # little, the names are cut, not the details' last parts
                # (a session's time), while the names keep that much
                # (columns 7); narrower, the names stay and the parts go.
                (put columns 7 (when (>= bound (max 8 least)) bound))
                # A report's (/status) facts all start at one column: its
                # no-size names widen the label column a few columns past
                # the other labels at most, as labels a few past most still
                # align (a long title does not push every fact over), and
                # are cut to it.
                (when report
                  (put columns 1 (max (columns 1) (min (columns 5) (or (columns 7) (columns 5)) label-room
                                                       (+ (columns 1) 4))))))
              # Rows whose detail is columns (/context's tokens and share)
              # lay them out of their own: the gaps close first (each column
              # six wide down to its widest), then the last column goes
              # whole, then the label is cut -- never a column cut to "…".
              (when-let [laid (seq [[w r] :in (map tuple widths (dialog :rows)) :when (r :detail-cols)] [(w 1) (r :detail-cols)])
                         _ (pos? (length laid))]
                (def n (max 0 ;(map |(length ($ 1)) laid)))
                (def col-widths (seq [i :range [0 n]]
                                  (max 0 ;(map |(theme/text-display-width (string (get ($ 1) i ""))) laid))))
                # (The labels of rows beside them with a plain detail -- a
                # list's other rows -- line up with theirs.)
                (def label-need (max 0 ;(map |($ 0) laid) ;sizing))
                # (A cell is kept clear beside the scrollbar.)
                (def avail (- room 1 (if (pos? (columns 0)) (+ 2 (columns 0)) 0)))
                (defn cells [k loose] (seq [i :range [0 k]] (if loose (max 6 (col-widths i)) (col-widths i))))
                (defn need [cs] (+ ;(map |(+ 2 $) cs)))
                (def fit (or (some (fn [[k loose]] (def cs (cells k loose))
                                     (when (<= (+ label-need (need cs)) avail) [cs label-need]))
                                   (seq [k :down-to [n 1] loose :in [true false]] [k loose]))
                             # Cut the label beside the first column, while a
                             # few letters of it are left to read.
                             (let [cs (cells (min 1 n) false)]
                               (if (>= (- avail (need cs)) 6) [cs (- avail (need cs))] [@[] avail]))))
                (put columns 1 (fit 1))
                (put columns 4 (fit 0)))
              # Rows whose detail yields (a model's size, the roster's
              # gestures beside its homes) are a section of their own: their
              # details line up past the widest of their labels where each
              # keeps its first part there (12 columns of a longer one),
              # else past the widest that wears no badge, a badged one past
              # it dropping its detail, and give way together where not
              # (columns 6, a width or :drop).
              (unless (empty? yielders)
                (def base (if (empty? sizing) 0 (columns 1)))
                (def plain (seq [[w r] :in yielders :unless (r :badge)] w))
                (defn fits? [col]
                  (all (fn [[w r]] (def d (r :detail))
                         (or (> w col) (<= (min 12 (theme/text-display-width (or (last (detail-heads d)) d))) (- room key-room col 2))))
                       yielders))
                (put columns 6 (or (find fits?
                                         [(max base ;yielding) ;(if (empty? plain) [] [(max base ;plain)])])
                                   :drop)))
              # The short labels whose details may tuck past them (columns
              # 8, [label-width detail-heads] each): those that do, tuck at
              # one column, past the widest of them (picker-row-segs).
              (put columns 8 (seq [[w r] :in (map tuple widths (dialog :rows))
                                   :when (and (detailed? r) (not (r :detail-yields)) (not (r :no-size))
                                              (not (r :detail-segs)) (not (r :heading)) (< (w 1) (columns 1)))
                                   :let [d (string (or (r :detail) ""))]]
                               [(w 1) [d ;(row-detail-heads r d)]])))
            (if (zero? total)
              (let [field-label (empty-list-text dialog)]
                # Wrapped over the body's rows, an … where they run out.
                (def room (max 1 (- (docked-panel-room width) lead-width)))
                (seq [[i l] :pairs (if (pos? (length field-label)) (text/cap-lines (text/wrap field-label room) count room) [])]
                  (docked-panel-row [(seg :text l :tone :muted)] width surface
                                    :mark dialog-row-overflow-mark :lead (get lead i) :lead-width lead-width)))
              (let [[selection offset visible] (dialog-body-viewport dialog count)
                    # A report (no row takes anything) lifts no row: its
                    # arrows only scroll.
                    # Nor does a question typed over: Enter takes no choice.
                    selection (if (or (report-rows? rows) (dialog :unpicked)) -1 selection)
                    [thumb-top thumb-height] (theme/scrollbar-thumb count visible total offset :round-fn math/ceil :fits-nil true)]
                # A fact wrapped onto continuation rows is one row to the
                # arrows (ui/list), and its whole group is lifted.
                (defn lead-of [i] (var i i) (while (and (pos? i) (get (get rows i) :continuation)) (-- i)) i)
                # A table's rows, under a heading whose detail names their
                # ` · ' parts (/usage's `spend · calls'), take it as their header.
                (defn header-of [i]
                  (unless (get (get rows i) :heading)
                    (def at (do (var j i) (while (and (pos? j) (not (get (get rows j) :heading))) (-- j)) j))
                    (def h (get rows at))
                    (when (and (h :heading) (string/find " · " (h :detail))) (h :detail))))
                # ... and the details of the rows under such a heading.
                (defn under-of [i]
                  (def h (get rows i))
                  (when (and (h :heading) (string/find " · " (h :detail)))
                    (def end (do (var j (inc i)) (while (and (< j (length rows)) (not (get (rows j) :heading))) (++ j)) j))
                    (seq [r :in (array/slice rows (inc i) end) :when (pos? (length (r :detail)))] (r :detail))))
                (def pinned (pinned-heading rows offset visible))
                (seq [r :range [0 count]]
                  (def index (if (and pinned (zero? r)) pinned (+ offset r)))
                  # (nil, not false, past the view's rows: the blank rows
                  # under them keep the scrollbar, its thumb at the end.)
                  (def entry (when (or (and pinned (zero? r)) (< index (+ offset visible))) (get rows index)))
                  # A sentence the view's last row cuts says it reads on
                  # (dialog-entry-segs), not a fragment that stops where
                  # its wrap fell.
                  (def entry (if (and entry (= index (+ offset visible -1)) (get (get rows (inc index)) :continuation))
                               (merge entry {:view-cut true :view-cut-rest (> visible 1)})
                               entry))
                  (def index (if (and entry (entry :continuation)) (lead-of index) index))
                  # Beside a scrollbar a cell stays clear (`docked-panel-row'):
                  # a row laid out to it is never cut there.
                  (def row-room (- (docked-panel-room width thumb-height) (if thumb-height 1 0) lead-width))
                  (def paint (and entry (entry :paint)))
                  (def [segs ground]
                    (if paint
                      (let [lane (+ row-room docked-panel-content-col)
                            [segs ground] (paint (= index selection) lane)
                            kept (lay/clip-segs segs lane :mark dialog-row-overflow-mark)]
                        [(if thumb-height
                           [;kept (seg :text (lay/spaces (- lane (lay/segs-display-width kept))) :tone :muted)
                            (seg :text " " :tone (if surface (theme/vstyle :bg surface) :muted))]
                           segs)
                         (when (and surface ground) ((theme/style-for-tone ground) :bg))])
                      [(when entry
                         (dialog-entry-segs entry (= index selection) :tabbed tabbed :columns columns :header (header-of index) :under (under-of index)
                                            :marker (option-marker? dialog surface)
                                            :room row-room))
                       # The cursor row lifted, as a sheet's is: a colour
                       # alone does not say which row it is.
                       (when (and surface entry (= index selection) (not (entry :heading)))
                         ((theme/style-for-tone :panel-lift) :bg))]))
                  (docked-panel-row segs width surface :col (and paint 0) :ground ground
                                    :scrollbar (scrollbar-cell thumb-top thumb-height r)
                                    :mark dialog-row-overflow-mark :lead (get lead r) :lead-width lead-width)))))))
    (seq [r :range [0 count]]
      (or (get rows r) (docked-panel-row [] width surface :lead (get lead r) :lead-width lead-width)))))

(defn- docked-body
  "The body W x H: the picture -- beside the list, whole above it, or named
  when it does not fit -- then the list (:list)."
  [dialog surface w h]
  (def [picture whole lead] (dialog-picture-rows dialog h w))
  (layout/column
    {}
    ;(cond (or lead (zero? picture)) []
           whole [;(map |(line nil $ surface) (picture-segs (dialog :picture) surface)) (line nil [] surface)]
           [(line nil [(seg :text (string (if (pos? (length (or (get-in dialog [:picture :label]) "")))
                                            (get-in dialog [:picture :label]) "The picture")
                                          ": a larger window shows it") :tone :muted)] surface)
            (line nil [] surface)])
    (layout/leaf @{:id :list :height :grow
                   :rows (fn [_ [_ _ w h] _]
                           (docked-dialog-list-rows dialog w surface h :lead-width lead
                                                    :lead (and lead (picture-segs (dialog :picture) surface))))})))

(defn- docked-panel-top-rows
  "The blank rows over a docked panel's header: one, none on a short
  window, whose every row goes to the list."
  [model]
  (if (m/shell-footer? (max 4 (model :term-height))) 1 0))

(defn kept-draft-rows
  "The composer rows a panel docked over the draft (:keeps-draft) leaves
  in view under it: the draft's rows, and on a footed window the box's pad
  rows round them; 0 for a panel that stands for the composer."
  [model dialog]
  (if (get dialog :keeps-draft)
    (+ (max 1 (editor/height (model :editor))) (if (m/shell-footer? (max 4 (model :term-height))) 2 0))
    0))

(defn press-status
  "The composer status said under this press (the one that opened the
  dialog, or one since) in the last five seconds, or a failure said since,
  an answer to it: it takes the open dialog's key row.  The next press gives the keys back,
  and one said under an earlier press belongs to whatever was there.  Work
  still under way stands: what this dialog asked for until its answer, any
  other until the next press."
  [model]
  (let [s (composer/active-status model)]
    (and s (or (and (s :work) (s :about) (= (s :about) (current model)))
               (and (not (s :ambient)) (or (s :work) (s :error-p) (< (- (os/clock :monotonic) (s :born)) 5))
                    (>= (or (s :epoch) 0) (or (model :key-epoch) 0))))
         s)))

(defn- press-status-lines
  "The rows the press status takes in a docked panel's key row at MODEL's
  width, or nil when none is said."
  [model]
  (when-let [said (press-status model)]
    (composer/status-text-lines (string/replace-all "\n" " " (said :text)) (docked-panel-room (max 8 (model :term-width))))))

(defn- docked-footer-rows
  "The rows DIALOG's docked panel gives its footer, TIGHT or not: none
  with :footer-hints :none; a blank, the key row and a blank; on a tight
  panel the key row alone, and a row more while a note said with :wrap
  (`Discord is off again:' / `nothing saved') runs on past it, which the
  blank under a roomy panel's key row takes."
  [model dialog tight]
  (cond (= :none (dialog :footer-hints)) 0
        (not tight) 3
        (and (get (press-status model) :wrap) (> (length (or (press-status-lines model) [])) 1)) 2
        1))

(defn- docked-heights-at
  "[docked reach whole body] for DIALOG in MODEL's window, its panel TIGHT
  or not, BODY the rows the docked panel leaves its body; a tight panel's
  list at most TIGHT-LIST rows.  The composer rows it keeps in view
  (`kept-draft-rows') are no panel's."
  [model dialog tight &opt tight-list]
  (def height (max 4 (model :term-height)))
  (def draft-rows (kept-draft-rows model dialog))
  # A short window lends the panel the header's padding rows (the panel
  # sits right under the header, tui/frame, the session still named),
  # and the panel drops its blank padding rows.
  # A turn running keeps a row more, for its live bar (tui/frame).
  (defn footed-reach [height]
    (- height (if tight (if (and (model :turn-in-flight) (not (paint/home-screen? model))) 4 3) (if (model :turn-in-flight) 5 4))))
  # Under 14 rows the panel spans every row but the header's (none on
  # the landing screen), a running turn's live bar and the footer's two:
  # it starts right under the header and has no blank top row
  # (`docked-panel-top-rows').  It never shows more than 14 rows do: a
  # taller window never lists fewer.
  (def reach (- (if (m/shell-footer? height)
                  (footed-reach height)
                  (min (- height (if (paint/home-screen? model) 1 2) (if (model :turn-in-flight) 1 0))
                       (dec (footed-reach 14))))
                draft-rows))
  # The rows round the header and the body: the footer's, the panel's
  # blank top row (none under 14 rows) and the row past its last
  # (`dialog-panel-rows' draws one fewer than it spans).
  (def footer-rows (+ (docked-footer-rows model dialog tight) (docked-panel-top-rows model) 1))
  # A summary taller than the reach leaves the list (two rows of it, or
  # all it has; a field every row of its own, the line under it being
  # where a refusal is said) gives up its last rows: the list stays
  # reachable.  Full screen holds the rows up to the header.  The body is
  # measured first: a pane that wraps its summary to the panel's width
  # (:on-width) has it wrapped before it is counted.
  (put dialog :summary-cap nil)
  (put dialog :input-context-yields nil)
  # A field's note takes the rows the reach leaves under the header, the
  # field and its blank row (three at least while the summary is cut to
  # make room for it): a narrow panel's note reads to its end.
  (put dialog :input-context-rows (max 3 (- reach (dialog-header-row-count dialog tight) footer-rows 2)))
  (def full (if (m/shell-footer? height) (- height 3 draft-rows (if (model :turn-in-flight) 1 0)) reach))
  # A tight window's panel whose summary is more than the reach holds (a
  # channel's guide) takes the rows up to the header: they would show
  # only the transcript's last lines, and the guide fewer of its own.
  (def lends (and tight (> (length (or (dialog :summary-rows) [])) 1) (nil? (dialog :header-rows))))
  # The landing screen shows nothing above the panel but its mark: a panel
  # with more to show takes the rows up to the top (the mark gives way
  # whole), so a taller window never lists fewer; a short one leaves the
  # mark its room.
  (def landing (and (not tight) (paint/home-screen? model)))
  # Over a short transcript the panel may take the rows its text leaves
  # blank (a row to spare): a long list then shows more of itself, and no
  # line of the conversation is pushed off.
  (def band (model :band))
  (def spare (and (not tight) (not landing) band
                  # A transcript longer than the window has no rows to spare
                  # (and is not scanned on every frame).
                  (<= (+ (length (or (band :plains) [])) (length (or (band :tail-plains) []))) (* 2 reach))
                  (- reach (m/band-content-rows band) 1)))
  # The tallest a panel not shown whole may be (a picture's or a report's
  # may take the reach): the summary is cut to it, so the rows under it
  # (its list, the key row) are never the ones that fall past the frame.
  (def frame-cap (cond (or (dialog :picture) (index-of (dialog :kind) [:status :privacy])) reach
                       (and spare (> spare dialog-frame-max-height)) (min reach spare)
                       (min reach dialog-frame-max-height)))
  (defn cut-summary []
    (let [body (let [rows (dialog-body-height dialog (max 8 (model :term-width)))]
                 # A list with no row keeps one for its empty label: wrapped
                 # longer, it takes only the rows the summary leaves.
                 # A question's choices all show, its text giving way.
                 (cond (or (dialog :input-label) (dialog :needs-room)) rows
                       (empty? (picker-visible-rows dialog)) 1
                       (min 2 rows)))
          summary (length (or (dialog :summary-rows) []))
          over (fn [room] (- (+ (dialog-header-row-count dialog tight) footer-rows body) room))
          fullscreen (model :dialog-fullscreen)
          # The landing screen's panel reaches the rows up to the top (below).
          room (cond (or fullscreen lends) (max reach full) landing (- height 3 draft-rows) frame-cap)
          over-here (over room)]
      (when (and (> summary 1) (pos? over-here) (nil? (dialog :header-rows)))
        # A question's words keep the rows it wants, but ahead of them the
        # tallest choice shows whole: the words page, a choice does not.
        (def least (if-let [wants (dialog :needs-room)]
                     (max 2 (min wants (- (+ summary body) over-here (tallest-choice (picker-visible-rows dialog)))))
                     1))
        (put dialog :summary-cap (max (min summary least) (- summary over-here)))
        # The way to the rest: a cut panel already lends the rows full
        # screen would (`docked-dialog-heights'), so only a taller window
        # shows more.
        # A narrow panel keeps the count whole: the way to the rest goes
        # short, or goes.
        (def room (- (max 8 (model :term-width)) docked-panel-pad-left docked-panel-pad-right 1))
        # None fits: the narrowest form, not the default's widest.
        (put dialog :summary-form
             (or (find (fn [form] (put dialog :summary-form form)
                         (<= (lay/segs-display-width (or ((summary-cut dialog) 1) [])) room))
                       [[:long true] [:short true] [:short nil] [:short nil true] [nil true] [nil nil]])
                 [nil nil])))))
  (cut-summary)
  # A cut into the summary's first part (the walk's state: a cell it
  # turned on) takes the field's note away first, a refusal never: the
  # note only explains the field.  On a tight window any cut does, where
  # the summary then shows more: a guide's step tells more than the note.
  (def first-part (get (dialog :summary-breaks) 1))
  # Measured on the summary's first window, unfilled: the note's yield
  # and the panel's height stay while the summary pages.
  # A guide that pages yields it too where that pages it in fewer
  # windows: a step taller than the window then shows whole, and two
  # steps share a window that left blank rows under one.
  (def kept |(dec (length (first (summary-cut dialog 0)))))
  (when (and (dialog :summary-cap) first-part
             (pos? (length (or (dialog :input-context) ""))) (not= :danger (dialog :input-context-tone)))
    (def before (kept))
    (def first-cut (or lends (< before first-part)))
    (def pages (and (dialog :summary-scrolls) (summary-pages dialog)))
    (when (or first-cut pages)
      (put dialog :input-context-yields true)
      (put dialog :summary-cap nil)
      (cut-summary)
      (unless (or (and first-cut (> (kept) before)) (and pages (< (summary-pages dialog) pages)))
        (put dialog :input-context-yields nil) (put dialog :summary-cap nil) (cut-summary))))
  (def chrome (+ (dialog-header-row-count dialog tight) footer-rows))
  (def hidden (- (length (or (dialog :summary-rows) [])) (length (summary-shown dialog))))
  (def width (max 8 (model :term-width)))
  (def [picture whole lead] (dialog-picture-rows dialog (- reach chrome) width))
  (def beside (if lead (math/ceil (/ (length (get-in dialog [:picture :rows])) 2)) 0))
  (def wants (+ chrome picture (max (dialog-body-height dialog width) beside)))
  (def cap (if (or whole (index-of (dialog :kind) [:status :privacy])) reach dialog-frame-max-height))
  (def reach (cond landing (- height 3 draft-rows) (and lends (> wants reach)) (max reach full) reach))
  # The rows a lending panel's summary was measured for are its own: the
  # tallest panel's cap would take back the body rows the cut left.
  (def cap (if lends (max cap reach) cap))
  (def cap (if (and spare (> spare cap)) (min reach spare) cap))
  (def docked (min reach wants (if landing reach cap)
                   (if (and tight tight-list) (+ chrome picture tight-list) reach)))
  # The note shows no more rows than the panel holds under the field: cut
  # there, its last row ends with an … (`dialog-field-rows').
  (put dialog :input-context-rows (min (dialog :input-context-rows) (- docked chrome picture 2)))
  [docked
   # Full screen reaches every row between the header and the footer: no
   # transcript margin kept, no composer rows (a running turn keeps its
   # live bar's).
   # The panel's own top row is blank: the header's spare one goes to it too.
   (max reach full)
   (+ chrome hidden picture (max (dialog-content-rows dialog width) beside))
   (- docked chrome picture)])

(defn docked-dialog-heights
  "[docked reach whole] for DIALOG in MODEL's window.  A summary the roomy
  panel would cut (a channel's guide) gets the short window's tight panel
  at any height (`docked-tight?' then says so for DIALOG): its blank
  padding rows and the rows up to the header go to the summary, so a
  taller window never shows less of it.  So does a full-screen panel
  that still cannot show all it has: its blank rows go to the list."
  [model dialog]
  (put dialog :tight-lent nil)
  (def short (docked-tight? model))
  # A tight panel's list stops at the rows the roomy one shows -- on a
  # short window, the first window tall enough not to be tight, over the
  # same transcript: a taller window never shows a shorter list, and the
  # rows the transcript would leave blank are the list's on both.  The
  # landing's, with no session to head, three rows more.
  (def roomy (docked-heights-at (if short (merge model {:term-height 21}) model) dialog false))
  (def tight-list (max (roomy 3) (+ docked-tight-list-rows (if (paint/home-screen? model) 3 0))))
  (def heights (if short (docked-heights-at model dialog true tight-list) roomy))
  (if (and (not short)
           (or (and (dialog :summary-cap) (nil? (dialog :header-rows))
                    (> (length (or (dialog :summary-rows) [])) 1))
               (and (model :dialog-fullscreen) (> (roomy 2) (roomy 1)))))
    (do (put dialog :tight-lent true) (docked-heights-at model dialog true tight-list))
    heights))

(defn dialog-fullscreen-hint
  "[chord verb] of the fullscreen toggle when it would show more: all the
  panel has, or 3 rows more of it at least (a row or two more is not
  worth the window)."
  [model dialog]
  (when-let [chord (first (get (model :keymap) :toggle-dialog-fullscreen []))]
    (def verb (if (model :dialog-fullscreen) "restore"
                (let [[docked reach whole] (docked-dialog-heights model dialog)
                      # The rows a summary cut at a part's start leaves
                      # unused are the panel's all the same: full screen
                      # shows more only past them.
                      slack (if-let [cap (dialog :summary-cap)] (- cap (length (summary-shown dialog))) 0)
                      shown (+ docked slack)
                      # A roomy panel that full screen cannot show whole
                      # goes tight there: its blank rows are the list's too.
                      saved (if (and (> whole reach) (not (docked-tight? model dialog)))
                              (+ 2 (- (dialog-header-row-count dialog) (dialog-header-row-count dialog true)))
                              0)]
                  (and (< shown (min reach whole))
                       (or (>= reach whole) (>= (+ (- reach shown) saved) 3))
                       "full screen"))))
    (and verb [(string/ascii-lower (keys/key-chord-label chord)) verb])))

(defn- docked-panel-chrome
  "[header footer]: the rows DIALOG's docked panel gives its header and its
  footer in MODEL's window; the footer 0 when it has none."
  [model dialog]
  (def tight (docked-tight? model dialog))
  [(dialog-header-row-count dialog tight)
   (docked-footer-rows model dialog tight)])

(defn- docked-panel-compact?
  "Whether a docked panel of ROWS rows is the compact one: three rows, the
  title (a typed search after it), one row of the list (or a text
  dialog's field) and the keys (a list's tab strip and its summary left
  out: the row Enter takes says more).  A window that short shows that
  rather than the one-row stub.  A header of set rows (:header-rows) takes
  it while it is a bare title over a blank (/privacy).  A question
  (:needs-room) never is: its words must show."
  [model dialog rows]
  (and (= rows 3) (not (dialog :needs-room)) (zero? (docked-panel-top-rows model)) (docked-tight? model dialog)
       (nil? (dialog :picture)) (or (nil? (dialog :header-rows)) (bare-header? dialog))
       (not= :none (dialog :footer-hints))))

(defn- docked-panel-footer?
  "Whether a docked panel of ROWS rows keeps its footer: only while a row
  of the body still shows under it.  A row Enter acts on is worth more
  than the keys."
  [model dialog rows]
  (def [header footer] (docked-panel-chrome model dialog))
  (def header (if (docked-panel-compact? model dialog rows) 1 header))
  (and (pos? footer) (>= (- rows (docked-panel-top-rows model) header footer) 1)))

(defn docked-dialog-panel-height
  "The rows the open docked panel spans, or nil: no panel, or too short
  for its top row, its header and one row of its body (the compact
  panel's header its title row alone).  A question's (:needs-room, the
  summary rows it must show) wants its key row and two choices too, or
  its tallest choice whole."
  [model]
  (def dialog (current model))
  (when (and dialog (not (sheet? dialog)))
    (def [docked reach] (docked-dialog-heights model dialog))
    (def panel (if (model :dialog-fullscreen) reach docked))
    (def [header] (docked-panel-chrome model dialog))
    (def least (if (dialog :needs-room) (let [rows (picker-visible-rows dialog)] (+ 1 (max (min 2 (length rows)) (tallest-choice rows)))) 1))
    (when (or (and (>= panel 5) (>= (dec panel) (+ least (docked-panel-top-rows model) header)))
              (docked-panel-compact? model dialog (dec panel)))
      panel)))

(defn hint-key-units
  "HINT's two-space runs as units: [KEY WORDS] for a run led by a cap, the
  run itself otherwise."
  [hint]
  (hints/units hint keys/hint-key-label?))

(defn- footer-unit-rank
  "Which of a footer's key UNITS (segments) holds its room first: Esc, the
  way out, and the key that leaves full screen (it names a mode the user
  turned on), then → more, the only way to the text a narrow panel cuts
  from its rows, then Enter, the row's own action, then the keys this panel
  alone has (tab, →, ←, ←→), then the rest in order."
  [unit]
  (def cap (string/trim (get (first unit) :text "")))
  (cond (string/has-prefix? "esc" cap) 0
        (= " restore" (get (get unit 1) :text)) 0
        (and (= "→" cap) (= " more" (get (get unit 1) :text))) 1
        (= "enter" cap) 2
        (index-of cap ["tab" "→" "←" "←→"]) 3
        4))

(defn fitted-hint-segs
  "UNITS two columns apart, as many as ROOM holds, in their order: Esc's
  room held first, then the panel's own keys', then the rest from the first."
  [units room]
  (hints/fit units room (seg :text "  " :tone :muted) :rank footer-unit-rank))

(defn- tight-units
  "UNITS, the footer's key hints, without the ones every list has when all
  of them would not fit ROOM: ↑↓ navigate first, then ctrl+f full screen
  in its place (the wider of the two) when that brings navigate back, and
  both only when neither alone is enough.  The keys this panel alone has
  (tab, →, ←→) are the ones kept."
  [units room]
  (defn width [us] (+ (sum (map |(lay/segs-display-width $) us)) (* 2 (max 0 (dec (length us))))))
  (defn without [us word] (filter (fn [u] (not (some |(= ($ :text) word) u))) us))
  (def fewer (without units " navigate"))
  (def no-full-screen (without units " full screen"))
  (cond (<= (width units) room) units
        (<= (width fewer) room) fewer
        (<= (width no-full-screen) room) no-full-screen
        (without fewer " full screen")))

(def footer-hint-sets
  "The key-hint sets by dialog kind."
  {:sessions [["enter" "open"] ["tab" "this folder/all"] ["→" "forks"] ["f2" "rename"]]
   :session-tree [["enter" "go here"] ["esc" "close"] ["↑↓" "navigate"] ["←→" "fold"]]
   :checkpoint [["enter" "select"] ["esc" "close"] ["↑↓" "navigate"]]
   :help [["enter" "run"] ["esc" "close"] ["↑↓" "navigate"]]})

(defn- esc-verb
  "What Esc does in MODEL's DIALOG now, VERB (its own word) unless a typed
  search makes it \"clear search\" (a question typed there, \"clear\") or a
  step with a way back \"back\"."
  [model dialog verb]
  (cond (and (dialog :searchable) (pos? (length (or (dialog :search) "")))) (if (asks-search? dialog) "clear search" "clear")
        (model :return-to) "back"
        verb))

(defn- read-again?
  "Whether Enter in DIALOG reads again what failed: on its unread-row."
  [dialog]
  (and (dialog :refresh) (= :again (picker-highlighted-value dialog))))

(defn- footer-key-units
  "DIALOG's footer keys as units, [KEY WORDS] each or a plain run: its
  :footer-hints (a set's name, a list, or a function of the dialog), else
  its hint split at its two-space runs; on an unread-row Enter tries again."
  [dialog]
  # Hints may be a function of the dialog, for keys that depend on the row.
  (def given (let [h (dialog :footer-hints)] (if (function? h) (h dialog) h)))
  (def hints (if (indexed? given) given (get footer-hint-sets given)))
  (def hint (or (when-let [f (dialog :hint-for)] (f dialog)) (dialog :hint)
                (cond (dialog :on-detail) "enter select  i details  esc close"
                      (string (if (dialog :on-select) "enter select  " "") "esc close  ↑↓ "
                              (if (report-rows? (picker-visible-rows dialog)) "scroll" "navigate")))))
  (def units (or hints (hint-key-units hint)))
  (if (read-again? dialog)
    [["enter" "try again"] ;(filter |(not (and (indexed? $) (= "enter" ($ 0)))) units)]
    units))

(var sheet-visible-hook
  "(fn [sheet] -> the items a list sheet's query keeps): tui/sheet's
  list-sheet-visible, set where it is defined."
  nil)

(defn picker-typed-command
  "The command line typed into DIALOG's search where no row answers it
  (`/usage' in /models, `/help' in /settings, typed after one Esc too
  few), or with words after the command (`/usage 30 days', whose words a
  row's text may hold): a line for the composer, which Enter runs, words
  and all; else nil.  A row the bare name finds (/help's `/rename') is the
  search's, and Enter takes it."
  [dialog]
  (def sheet (sheet? dialog))
  (def line (string/trim (or (dialog (if sheet :query :search)) "")))
  (when (and (if sheet (and sheet-visible-hook (indexed? (dialog :items))) (dialog :searchable))
             (not (dialog :input-label)))
    (when (and (command-line? line)
               (or (not (empty? ((slash/parse-slash-input line) 1)))
                   (not (find |(not (or ($ :heading) ($ :search-stays)))
                              (if sheet (sheet-visible-hook dialog) (picker-visible-rows dialog))))))
      line)))

(defn with-typed-command-key
  "Key row UNITS with Enter as DIALOG's search makes it: while a command
  is typed there for Enter to run (picker-typed-command), `enter  run
  /usage' comes first -- `enter  run' where that and Esc's key would not
  both fit ROOM -- and no row's Enter is offered."
  [dialog units &opt room]
  (if-let [line (and (indexed? units) (picker-typed-command dialog))]
    (let [rest (filter |(not (and (indexed? $) (string/has-prefix? "enter" ($ 0)))) units)
          width (fn [u] (if (indexed? u) (+ (text/display-width (u 0)) 3 (text/display-width (u 1))) (text/display-width u)))
          esc (find |(and (indexed? $) (string/has-prefix? "esc" ($ 0))) rest)
          whole ["enter" (string "run " (first (string/split " " line)))]]
      [(if (or (nil? room) (<= (+ (width whole) (if esc (+ 2 (width esc)) 0)) room)) whole ["enter" "run"])
       ;rest])
    units))

(defn- with-list-keys
  "UNITS, DIALOG's footer keys, with the two every list has said the same
  way on every list: ↑↓ navigate while more than one row can be walked to,
  after Esc's key, and not while one or none can, though the panel's own
  hint names it; type search while its field asks for a search and none
  is typed, after the arrows' (else Esc's); and ctrl+u clear on every
  text field, after Esc's.  A key UNITS name already stands where it is."
  [dialog units]
  (defn at [us k] (find-index |(and (indexed? $) (string/has-prefix? k ($ 0))) us))
  (defn put-after [us k unit]
    (def i (inc (or (at us k) (dec (length us)))))
    [;(array/slice us 0 i) unit ;(array/slice us i)])
  (def rows (picker-visible-rows dialog))
  # The rows the arrows land on: past headings and a wrapped row's rest,
  # a row with no value too (/usage's stats are walked like its sessions).
  (def walkable (count |(not (or ($ :heading) ($ :continuation))) rows))
  # (A report's arrows scroll it, no row walked: its hint stands.)
  (def us (cond (and (> walkable 1) (not (at units "↑↓"))) (put-after units "esc" ["↑↓" "navigate"])
                (and (<= walkable 1) (not (report-rows? rows)))
                (filter |(not (and (indexed? $) (= "↑↓" ($ 0)) (= "navigate" ($ 1)))) units)
                units))
  (def us (if (and (dialog :input-label) (not (at us "ctrl+u"))) (put-after us "esc" ["ctrl+u" "clear"]) us))
  (if (and (dialog :searchable) (empty? (or (dialog :search) "")) (not (at us "type"))
           (asks-search? dialog))
    (put-after us (if (at us "↑↓") "↑↓" "esc") ["type" "search"])
    us))

(defn- esc-back
  "UNIT, a footer key, with what Esc does now when it is Esc's: a typed
  search makes it \"clear search\" (esc-verb), a step with a way back \"back\"."
  [model dialog unit]
  # "esc/ctrl+r close" too: Esc is what clears a search.
  (if (not (and (indexed? unit) (string/has-prefix? "esc" (unit 0)) (index-of (unit 1) ["close" "back" "skip"]))) unit
    (let [verb (esc-verb model dialog (unit 1))]
      (cond (string/has-prefix? "clear" verb) ["esc" verb]
            (= verb (unit 1)) unit
            [(unit 0) verb]))))

(defn- docked-footer
  "The panel's footer: a blank, the key row (:keys) -- the hints that fit,
  and a status said in the last five seconds flush right of them, or alone
  when it leaves them no room -- a blank."
  [model dialog width surface]
  (def said (press-status model))
  (defn tone [target] (if (and target (deep= target (model :hover-target))) :disclosure-hover :muted))
  # With no row to act on, the keys that act on a row are left out.
  (def rowless (and (nil? (dialog :input-label)) (empty? (picker-visible-rows dialog))))
  (defn row-key? [unit] (and (indexed? unit) (index-of (unit 0) ["enter" "↑↓" "→" "←" "←→" "space" "f2" "i" "del" "ctrl+r"])))
  # A step with a way back says so: Esc there returns to the list it came from.
  # While a search is typed Esc clears it first, and says so.
  # Scroll keys are left out while every row already shows.
  (def still (let [[docked reach whole] (docked-dialog-heights model dialog)]
               (>= (if (model :dialog-fullscreen) reach docked) whole)))
  (defn scroll-key? [unit] (and still (indexed? unit) (= "scroll" (unit 1))))
  # A report's arrows scroll: no row is walked.
  (def report (report-rows? (picker-visible-rows dialog)))
  (defn arrows [unit] (if (and report (indexed? unit) (= "↑↓" (unit 0)) (= "navigate" (unit 1))) ["↑↓" "scroll"] unit))
  # A search typed already needs no offer to type one: given hints too.
  (def searching (pos? (length (or (dialog :search) ""))))
  (defn search-key? [unit] (and searching (indexed? unit) (= "type" (unit 0)) (= "search" (unit 1))))
  (def units (seq [unit :in [;(with-typed-command-key dialog (map |(esc-back model dialog $) (filter |(not (or (and rowless (row-key? $)) (scroll-key? $) (search-key? $))) (map arrows (with-list-keys dialog (footer-key-units dialog)))))
                                                      (docked-panel-room width))
                             ;(if-let [pair (dialog-fullscreen-hint model dialog)] [pair] [])]]
               (if (indexed? unit)
                 (let [target (and (keys/hint-key-press (unit 0)) [:key (unit 0)])]
                   [(seg :text (string " " (unit 0) " ") :tone (theme/style-for-tone :key-chip) :target target)
                    (seg :text (string " " (unit 1)) :tone (tone target) :target target)])
                 [(seg :text unit :tone :muted)])))
  (def tight (docked-tight? model dialog))
  # A status too long for the key row runs on over the blank under it
  # (`Discord is off again:' / `nothing saved'), the panel's height kept;
  # a tight panel has no blank to give, and cuts it, but a note said with
  # :wrap, whose end says what happened, gets a row more while it shows
  # (`docked-footer-rows').
  # A path too wide for the row breaks between its folders.
  (def said-lines (when said (composer/status-text-lines (string/replace-all "\n" " " (said :text)) (docked-panel-room width))))
  (def said-seg |(seg :text $ :tone (if (said :error-p) :danger :muted)))
  (def tight-run-on (and tight (= 2 (docked-footer-rows model dialog tight))))
  (def run-on (and said (or (not tight) tight-run-on) (> (length said-lines) 1)))
  (def room (docked-panel-room width))
  (defn keys-in [room] (fitted-hint-segs (tight-units units room) room))
  # A status that leaves room stands flush right beside the keys that fit
  # (Esc's first), as the /settings sheet's does; one that leaves none
  # takes the row alone.
  (def said-text (when said (string/replace-all "\n" " " (said :text))))
  (def beside (when (and said (not run-on))
                (let [left (- room (text/display-width said-text) 2)
                      ks (when (pos? left) (keys-in left))]
                  (when (and ks (not (empty? ks)) (<= (lay/segs-display-width ks) left))
                    [;ks (seg :text (string/repeat " " (- room (lay/segs-display-width ks) (text/display-width said-text))) :tone :muted)
                     (said-seg said-text)]))))
  (layout/column
    {}
    ;(if tight [] [(line nil [] surface)])
    (line :keys (cond run-on [(said-seg (first said-lines))]
                      beside beside
                      said [(said-seg said-text)]
                      (keys-in room))
          surface :mark dialog-row-overflow-mark)
    ;(cond run-on [(line nil [(said-seg (string/join (array/slice said-lines 1) " "))] surface :mark dialog-row-overflow-mark)]
            tight []
            [(line nil [] surface)])))

(defn- docked-panel
  "The open docked DIALOG's panel WIDTH wide and ROWS tall, a ui/layout
  column: a blank, the header, the body (:body, the rest), the footer.  A
  panel too short for a row of the body under the footer leaves the
  footer out."
  [model dialog width rows]
  (def surface (docked-panel-surface-bg))
  (layout/column
    {}
    ;(seq [_ :range [0 (docked-panel-top-rows model)]] (line nil [] surface))
    (docked-header dialog surface (docked-tight? model dialog) width (docked-panel-compact? model dialog rows))
    (layout/leaf @{:id :body :height :grow
                   :rows (fn [_ [_ _ w h] pen] (layout/strings (docked-body dialog surface w h) w h :pen pen))})
    ;(if (docked-panel-footer? model dialog rows) [(docked-footer model dialog width surface)] [])))

(defn- docked-stub-row
  "DIALOG in one WIDTH-column row, for a window too short for its panel:
  its title, what the keys typed there change (the field or the search,
  their ends in view) and the row Enter takes (after a search, past a →)
  and what Esc does -- the keys still go to it, so the screen says where.
  A question's words do not fit there, so it names no row: Enter takes none."
  [model dialog width]
  (def surface (docked-panel-surface-bg))
  # An empty list says so, as its panel would.  A row wrapped at the
  # panel's width reads on from its first piece (a sheet's sentence).
  (def target (if-let [r (picker-highlighted-row dialog)] (or (r :wrap-rest) (r :label)) (dialog :empty-label)))
  (def [label value clip]
    (cond (dialog :input-label) (let [[label shown] (dialog-input-field dialog)]
                                  [label (if (empty? shown) (or (dialog :input-placeholder) "(empty)") shown) text/clip-tail])
          (pos? (length (or (dialog :search) ""))) [nil (dialog :search) text/clip-tail]
          (dialog :needs-room) [nil "needs a taller window" text/clip]
          [nil target text/clip]))
  (def value-width (theme/text-display-width (or value "")))
  (def full (docked-panel-room width))
  (def keep (min 8 value-width))
  # Esc's word is the footer's: a step's own (\"back\", \"cancel\") stands.
  (def esc-word (let [unit (or (find |(and (indexed? $) (string/has-prefix? "esc" ($ 0))) (footer-key-units dialog)) ["esc" "close"])]
                  (string/join (esc-back model dialog unit) " ")))
  (defn laid
    "[title typed esc whole] with TITLE, Esc's word only WITH-ESC; WHOLE
    when the row Enter takes shows whole."
    [title with-esc]
    # What was typed gives way before the Esc word, from its start (the end
    # is where the keys land); a window with no room for eight columns of it
    # beside the word (or all of it, shorter) lets the word go, and then
    # the field's label.
    (def free (- full (if (empty? title) 0 (+ (theme/text-display-width title) 2))))
    (def esc (when (and with-esc (>= (- free docked-panel-lane-gap (theme/text-display-width esc-word)) keep)) esc-word))
    (def room (if esc (- free docked-panel-lane-gap (theme/text-display-width esc)) free))
    (def lead (if (and label (>= (- room (theme/text-display-width label) 2) keep)) (string label "  ") ""))
    (def avail (- room (theme/text-display-width lead)))
    # After a search the row Enter takes follows it, where four columns of
    # it fit past eight of the search (or all of it, shorter): the search
    # gives way from its start, the row from its end.
    (def then (when (and (= clip text/clip-tail) (nil? label) target
                         (>= (- avail keep (theme/text-display-width " → ")) 4))
                (string " → " target)))
    (def typed (and value
                    (if then
                      (let [q (clip value (max keep (- avail (theme/text-display-width then))))]
                        (string q (text/clip then (- avail (theme/text-display-width q)))))
                      (string lead (clip value avail)))))
    [title typed esc (and then (string/has-suffix? then (or typed "")))])
  # What the row shows -- the field or the search the keys land in, else
  # the row Enter takes or the text a sheet holds -- keeps eight columns
  # (or all of it, shorter) ahead of the title, which gives way to it
  # (`compact-title'): a row of the title alone says nothing.
  (def typing (= clip text/clip-tail))
  (def [title typed esc whole]
    (let [title (compact-title dialog (if value (- full 2 keep) math/inf))
          with-esc (laid title true)
          # The row Enter takes says more than Esc's word: where both do
          # not fit whole, the word goes (`exp → /export', not `exp  esc
          # clear search').
          wide (if (and typing (nil? label) target (with-esc 2) (not (with-esc 3)))
                 (let [bare (laid title false)] (if (bare 3) bare with-esc))
                 with-esc)
          [_ _ esc whole] wide]
      # Where Esc's word is gone and the row Enter takes is cut, the title
      # gives way to its shortest form before the row does: `exp → Ctrl…'
      # beside a whole title says nothing of where Enter goes.
      (if (and typing (nil? label) (nil? esc) (not whole))
        (let [short (laid (compact-title dialog (theme/text-display-width (last (compact-title-forms dialog)))) false)]
          (if (> (theme/text-display-width (or (short 1) "")) (theme/text-display-width (or (wide 1) ""))) short wide))
        wide)))
  (docked-panel-row [;(if (empty? title) [] [(seg :text title :tone (dialog :title-tone))])
                     ;(if (empty? (or typed "")) [] [(seg :text (string (if (empty? title) "" "  ") typed) :tone :foreground)])]
                    width surface :right (if esc [(seg :text esc :tone :muted)] []) :mark dialog-row-overflow-mark))

(defn dialog-panel-rows
  "The open docked dialog's panel rows (one fewer than it spans); on a
  window too short for a panel, the one row of `docked-stub-row' in the
  composer's place; nil with no docked dialog."
  [model width bg]
  (def dialog (current model))
  (def panel (docked-dialog-panel-height model))
  # Whether what the panel says has been on the screen (:enter-ready).
  (when dialog (put dialog :drawn (truthy? panel)))
  (if panel
    (layout/strings (docked-panel model dialog width (dec panel)) width (dec panel) :pen (lay/pen (docked-panel-surface-bg)))
    (when (and dialog (not (sheet? dialog)))
      @[(docked-stub-row model dialog width)])))

(defn- docked-layout
  "The open docked panel arranged where this frame stands it, or nil."
  [model]
  (when-let [panel (docked-dialog-panel-height model)
             top (model :panel-top)]
    (def width (max 8 (model :term-width)))
    (layout/arrange (docked-panel model (current model) width (dec panel)) [0 top width (dec panel)])))

# ---------------------------------------------------- where things stand

(defn dialog-list-selectable? "Whether the open dialog draws selectable list rows." [dialog]
  (and dialog (not (sheet? dialog)) (nil? (dialog :input-label))
       (or (nil? (dialog :step)) (= :provider (dialog :step)))))

(defn- dialog-list-rect
  "[x y w h]: the frame rect the open docked panel's list stands in, or nil
  while no panel fits."
  [model dialog]
  (when-let [el (docked-layout model)]
    (def body (layout/find el :body))
    (def [_ _ w h] (body :rect))
    (def inner (layout/arrange (docked-body dialog (docked-panel-surface-bg) w h) (body :rect)))
    ((layout/find inner :list) :rect)))

(defn dialog-body-band
  "[first-row height]: the 0-based frame row the list starts on and its
  rows, or nil while no panel fits."
  [model dialog]
  (when-let [[_ y _ height] (dialog-list-rect model dialog)]
    [y height]))

(defn picker-show-below
  "Scroll DIALOG's list down, as far as need be, to show its visible rows
  down to THROUGH under the selection, which stays in view: the rows a move
  just opened under it come into sight, as many as fit.  A view that would
  start on a section's first row starts a row further down: the viewport
  takes a heading back over its first row (dialog-body-viewport), which
  would push the last of them out again."
  [model dialog through]
  (when-let [[_ height] (dialog-body-band model dialog)]
    (def rows (picker-visible-rows dialog))
    (def sel (dialog :selection))
    (def off (or (dialog :view-offset) 0))
    (var at (max off (min sel (- through (dec height)))))
    (when (and (> at off) (< at sel) (get (get rows (dec at)) :heading) (not (get (get rows at) :heading)))
      (++ at))
    (put dialog :view-offset at)))

(defn- dialog-scrollbar-row
  "The row of the list's scrollbar under 0-based frame cell X, Y, counted
  from the band's top, or nil: off the bar, or the rows fit and there is
  none (`docked-panel-row' paints it in the last column left of the
  right pad)."
  [model x y]
  (def dialog (current model))
  (when (dialog-list-selectable? dialog)
    (when-let [[lx ly lw height] (dialog-list-rect model dialog)]
      (when (and (= x (- (+ lx lw) (min docked-panel-pad-right lw) 1)) (<= ly y (+ ly height -1)))
        (def [_ _ visible] (dialog-body-viewport dialog height))
        (when (> (length (picker-visible-rows dialog)) visible) (- y ly))))))

(defn dialog-hover-index "The visible-row index under frame row Y (0-based), or nil." [model y]
  (def dialog (current model))
  (when (dialog-list-selectable? dialog)
    (when-let [[first height] (dialog-body-band model dialog)]
      (when (<= first y (+ first height -1))
        (def [_ offset visible] (dialog-body-viewport dialog height))
        (def row (- y first))
        (when (< row visible)
          (or (and (zero? row) (pinned-heading (picker-visible-rows dialog) offset visible)) (+ offset row)))))))

(defn dialog-apply-hover "Pull the selection onto the row under Y.  True on a body row." [model y]
  (def dialog (current model))
  (when-let [i (dialog-hover-index model y)]
    (def rows (picker-visible-rows dialog))
    # A wrapped row's continuation stands for the row it continues.
    (def i (do (var i i) (while (and (pos? i) (get (get rows i) :continuation)) (-- i)) i))
    (unless (get (get rows i) :heading)
      (put dialog :unpicked nil)
      (put dialog :by-number nil)
      (unless (= i (dialog :selection))
        (put dialog :selection i)
        (picker-notify-highlight model dialog :instant true))
      true)))

(defn dialog-cursor
  "Where the caret parks over the open docked panel: past the query of a
  searchable list, or past an input field's value."
  [model]
  (def dialog (current model))
  (when-let [el (docked-layout model)]
    (def col0 (+ docked-panel-pad-left docked-panel-content-col))
    (defn past [id & texts]
      (def [_ y _ h] ((layout/find el id) :rect))
      (when (pos? h)
        [(min (dec (model :term-width)) (+ col0 ;(map theme/text-display-width texts))) y]))
    (cond
      (dialog :input-label)
      (let [[field-label _ before] (dialog-input-window dialog (model :term-width))]
        (past :body field-label (lay/spaces dialog-input-field-gap) before))
      (layout/find el :search) (past :search ((search-window dialog (docked-panel-room (max 8 (model :term-width)))) 1))
      # The compact panel's search follows its title.
      (dialog :searchable)
      (let [[_ y] ((layout/find el :title) :rect)
            room (- (max 8 (model :term-width)) docked-panel-pad-left docked-panel-pad-right)]
        [(min (dec (model :term-width))
              (+ docked-panel-pad-left (theme/text-display-width (string " " (compact-title-in dialog room) "  "))
                 (theme/text-display-width ((search-window dialog (compact-search-room dialog room)) 1))))
         y]))))

# ------------------------------------------------------------- the keys

(defn- key-matches [model action k] (keys/keybind-matches? (model :keymap) action (k :code) (k :mod)))

(defn picker-page-move
  "PgUp/PgDn/Home/End on the open picker.  True when the list moved."
  [model dialog action]
  (def rows (picker-visible-rows dialog))
  (def total (length rows))
  (when (pos? total)
    (def height (or (get (dialog-body-band model dialog) 1) total))
    (def visible (min total (max 1 height)))
    (def max-offset (max 0 (- total visible)))
    # Down, a page is the rows that show (a heading held back to the next
    # page shows one fewer): the next page starts at the first row not seen.
    (def shown (get (dialog-body-viewport dialog visible) 2))
    (def page (max 1 (if (= action :page-down) shown visible)))
    (def sel (dialog :selection))
    (def off (dialog :view-offset))
    (def page-down (= action :page-down))
    (def down (or page-down (= action :scroll-end)))
    (def report (report-rows? rows))
    (def [seat window]
      (case action
        :page-up [(max 0 (- sel page)) (max 0 (- off page))]
        :page-down [(min (dec total) (+ sel page)) (min max-offset (+ off page))]
        :scroll-home [0 0]
        :scroll-end [(dec total) max-offset]))
    # A report's view starts at a whole fact (`report-whole-start'), so its
    # end is where the last whole facts start.  Down, the next page starts
    # at the fact the view's last row cut, and never above the view; in a
    # fact taller than the view, at the row it cut (shown to an …, its
    # words not read yet).  Up, it starts at a fact's first row, as the
    # arrows do.  A list's sentences (/usage's) page down as a report's do.
    (def window
      (cond (or page-down (and report down))
            (let [end (report-whole-start rows max-offset visible)
                  next (if page-down (report-cut-start rows off (+ off page) visible) end)]
              (max off (min end next)))
            report (report-view-offset rows window visible -1)
            window))
    # A heading pinned over the next page's top row hides it: where that
    # row was not seen yet, the page starts a row sooner, on the last row
    # this one showed.
    (def window (if (and page-down (>= window (+ off shown)) (> (+ off shown -1) off)
                         (pinned-heading rows window visible))
                  (+ off shown -1) window))
    # A page that starts back at a cut sentence seats the highlight in its
    # own rows, on a sentence's first one: past them it would pull the view
    # on, over the words the page came back for.  One taller than the view
    # keeps it on the row above; its end in view, the row after takes it.
    (def seat
      (if (and page-down (not report))
        (let [at (min seat (+ window (list/shown-rows rows window visible) -1))
              [start end] [(fact-start rows at) (fact-end rows at)]]
          (if (or (>= start window) (>= end (+ window visible))) start end))
        seat))
    # A heading at the seat gives way to its first row; down the list, a
    # heading with no row below it (a trailing spacer) gives way upward
    # instead: stepping on past the end wraps to the top.  A report has no
    # highlight to seat: its selection holds the window's top.
    (def below (past-headings rows seat 1))
    (put dialog :selection
         (cond report window
               (or (>= below seat) (not down)) below
               (past-headings rows seat -1)))
    (put dialog :view-offset window)
    (def [_ settled shows] (dialog-body-viewport dialog visible))
    # A report has no highlight to seat: its selection holds the view at
    # the edge it moved toward, as the arrows' does.
    (when report
      (put dialog :selection (if down (+ settled (max 0 (dec shows))) settled)))
    true))

(defn- no-search-typing-text
  "What DIALOG, a list with no search, says to keys typed into it, in the
  panel footer's room on MODEL's window: a narrower one says less, but
  always what to do.  A report (/status, /privacy: nothing to pick) is a
  panel, not a list.  A question says how it is answered, and the number
  typed that none of its choices has."
  [model dialog]
  (def room (docked-panel-room (or (model :term-width) 80)))
  (def noun (if (or (nil? (dialog :on-select)) (report-rows? (picker-visible-rows dialog))) "panel" "list"))
  (def says [(string "This " noun " takes no typing: esc closes it, then type in the composer")
             "No typing here: esc, then type in the composer"
             "esc, then type in the composer"
             "No typing here: esc"])
  (def number (or (dialog :by-number) ""))
  (if (dialog :numbered) (if (empty? number) "Pick with ↑↓, then enter" (string "No choice " number ". Pick with ↑↓, then enter"))
    (or (find |(<= (theme/text-display-width $) room) says) (last says))))

(defn- refuse-typing
  "Text meant for the composer came to DIALOG, a list with no search: say
  so, rather than drop it unseen, and keep it from the Enter that ends it.
  A question (:numbered) then has no choice picked till a key or the
  pointer picks one: no number of Enters approves its first."
  [model dialog]
  (put dialog :typed-aside true)
  (when (dialog :numbered) (put dialog :unpicked true))
  (composer/show-status model (no-search-typing-text model dialog) :about dialog))

(var connect-key-hook
  "(fn [model dialog k] -> truthy when the /models wizard took the key)."
  nil)

(defn- route-dialog-key
  "Route the key K to the open dialog; true when it consumed it."
  [model k]
  (def dialog (current model))
  (def code (k :code))
  (def md (k :mod))
  (def ctrl (msg/mod-contains md msg/mod-ctrl))
  (def alt (msg/mod-contains md msg/mod-alt))
  (def shift (msg/mod-contains md msg/mod-shift))
  (cond
    (nil? dialog) nil
    (and (dialog :step) connect-key-hook (connect-key-hook model dialog k)) true
    (sheet? dialog) (do ((dialog :key) model dialog k) true)
    (let [rows (picker-visible-rows dialog)
          count (length rows)
          delta (cond (or (= code :up) (and ctrl (= code "p"))) -1
                      (or (= code :down) (and ctrl (= code "n"))) 1)
          # Letters typed into a list with no search (meant for the
          # composer) are kept from the next key: the Enter that ends them
          # picks nothing.
          typed-aside (dialog :typed-aside)
          # Keys that edit typing (Backspace, ctrl+u, ctrl+w, Delete, Left and
          # Right) in such a list fix the typing, so they keep it aside too:
          # only a key that moves through the list makes Enter a choice again.
          # Left and Right with nothing typed aside are no typing at all.
          editing-aside (and (not (dialog :searchable)) (not (dialog :input-label)) (not alt)
                             (if ctrl (index-of code ["u" "w"])
                               (or (= code :backspace)
                                   (and (= code :delete) (not (dialog :on-delete)))
                                   (and (index-of code [:left :right]) typed-aside
                                        (not (or (dialog :tabs) (dialog :on-arrow) (dialog :on-detail)))))))
          # A question's choice named by its number, whole: the digits typed
          # in a row (Backspace takes the last back), for Enter to take --
          # never a digit in the middle of other typing.  A digit after a
          # number no choice has starts another.
          by-number (dialog :by-number)
          number (when (and (dialog :numbered) (or by-number (not (dialog :unpicked))) (not ctrl) (not alt))
                   (cond (and (bytes? code) (= 1 (length code)) (<= (chr "0") (code 0) (chr "9"))) (string (unless (dialog :unpicked) by-number) code)
                         (and (= code :backspace) by-number (not (empty? by-number))) (string/slice by-number 0 -2)))
          numbered (when number
                     (var n 0)
                     (find |(and (not ((rows $) :continuation)) (= number (string (++ n)))) (range count)))]
      (put dialog :typed-aside nil)
      # An Enter not taken ends the number: the next digit starts another.
      (put dialog :by-number (or number (when (and by-number (= code :enter)) by-number)))
      (cond
        # A field keeps its keys, but PgUp/PgDn page a scrolling summary
        # over it (a channel's guide): the field has no use for them.
        (and (dialog :input-label)
             (when-let [edge (find |(key-matches model $ k) [:page-up :page-down])]
               (summary-page-move dialog edge)))
        true
        (dialog :input-label)
        (let [on-input (dialog :on-input)]
          (cond (= code :enter) (when on-input (on-input model (dialog :input)))
                (= code :escape) (if on-input (on-input model nil) (put dialog :input-label nil))
                (dialog-input-key model dialog code :ctrl ctrl :alt alt)))
        # The highlight typing took away comes back where it was.
        (and delta (dialog :unpicked)) (put dialog :unpicked nil)
        numbered (do (put dialog :selection numbered) (put dialog :unpicked nil))
        number (refuse-typing model dialog)
        delta (when (pos? count)
                (if (and (dialog :view-height) (report-rows? rows))
                  (report-scroll dialog rows (dialog :view-height) delta)
                  (list-step dialog rows delta)))
        # While a query is typed the arrows, Home and End edit it, ahead of
        # a list's own use of them (Sessions folds, the page jumps).
        (and (pos? (length (or (dialog :search) "")))
             # Right and Delete at the query's end have nothing to move over
             # or remove: a list that opens a row's detail with Right, or
             # deletes a row with Delete, still does.
             (not (and (or (and (= code :right) (dialog :on-detail))
                           (and (= code :delete) (dialog :on-delete)))
                       (>= (picker-search-caret dialog) (length (dialog :search)))))
             (or (search-caret-key? dialog code ctrl alt)
                 (and (dialog :searchable) (not ctrl) (not alt) (index-of code [:home :end :delete]))))
        (picker-search-key model dialog code :ctrl ctrl :alt alt)
        (when-let [edge (find |(key-matches model $ k) [:page-up :page-down :scroll-home :scroll-end])]
          (or (summary-page-move dialog edge) (picker-page-move model dialog edge)) true) nil
        (and (dialog :on-arrow) (index-of code [:left :right]) ((dialog :on-arrow) model dialog code)) nil
        (and (= code " ") (not ctrl) (not alt) (dialog :on-space) ((dialog :on-space) model dialog)) nil
        (= code :escape)
        (if (and (dialog :searchable) (pos? (length (dialog :search))))
          (picker-search-mutate dialog "")
          (dismiss-dialog model (dialog :on-cancel)))
        # Enter over no rows (a search that matches nothing, a provider with
        # no models) keeps the dialog: there is no row to take, and closing
        # lost the words typed, or a walk's step, with nothing said.  One
        # still reading its rows may keep the Enter for them (:on-early).
        (and (= code :enter) (not (dialog :on-toggle)) (empty? rows))
        (when-let [early (dialog :on-early)] (early model))
        (and (= code :enter) (dialog :unpicked))
        (composer/show-status model (no-search-typing-text model dialog) :about dialog)
        # A question takes no Enter pressed before it could be read.
        (and (= code :enter) (dialog :enter-ready) (not ((dialog :enter-ready) model dialog)))
        nil
        (and (= code :enter) (read-again? dialog)) ((dialog :refresh) model)
        # Rows that only inform: Enter has nothing to take, and keeps them.
        (and (= code :enter) (not (dialog :on-toggle)) (nil? (dialog :on-select)))
        nil
        (and (= code :enter) typed-aside)
        (composer/show-status model (no-search-typing-text model dialog) :about dialog)
        (= code :enter)
        (do (unless (dialog :enter-keeps) (set-dialog model nil))
          (if (dialog :on-toggle)
            (when-let [notice (and (dialog :on-select) ((dialog :on-select) model (dialog :marks)))]
              (composer/show-status model notice))
            (picker-invoke-row model dialog (dialog :on-select))))
        (and (dialog :on-toggle) (= code " ") (not ctrl) (not alt))
        (when-let [row (selected-of rows (dialog :selection))]
          (def marked (not (find |(deep= $ (row :value)) (dialog :marks))))
          (put dialog :marks (if marked (array/push (array ;(dialog :marks)) (row :value))
                               (filter |(not (deep= $ (row :value))) (dialog :marks))))
          (picker-mark-rows dialog)
          ((dialog :on-toggle) model (row :value) marked))
        (and (dialog :on-detail) (or (= code :right) (and (not (dialog :searchable)) (not ctrl) (not alt) (index-of code ["i" "I"]))))
        (picker-invoke-row model dialog (dialog :on-detail) :close true)
        (and (dialog :on-delete) (or (= code :delete) (and ctrl (= code "x"))))
        (picker-invoke-row model dialog (dialog :on-delete))
        (and (dialog :on-rename) (key-matches model :rename k))
        ((dialog :on-rename) model dialog)
        (and (= code :tab) (dialog :tabs)) (picker-tab-mutate dialog (if shift -1 1))
        # The query is edited where the caret stands, as every other field is.
        (search-caret-key? dialog code ctrl alt)
        (picker-search-key model dialog code :ctrl ctrl :alt alt)
        (and (index-of code [:left :right]) (not ctrl) (not alt) (dialog :tabs))
        (let [d (if (= code :left) -1 1)]
          (when (< -1 (+ (dialog :tab) d) (length (dialog :tabs))) (picker-tab-mutate dialog d)))
        (and (dialog :searchable) (or (= code :backspace) (and ctrl (index-of code ["u" "w"])) (field/printable? code :ctrl ctrl :alt alt)))
        (picker-search-key model dialog code :ctrl ctrl :alt alt)
        (or editing-aside (and (not (dialog :searchable)) (field/printable? code :ctrl ctrl :alt alt)))
        (refuse-typing model dialog))
      (when (and by-number (= code :enter)) (put dialog :by-number ""))
      (when (= dialog (current model)) (picker-notify-highlight model dialog))
      true)))

(defn picker-dialog-key
  "Route the key K to the open dialog; true when it consumed it.  When the
  key closes the last dialog of a chain that set :return-to (fn [model]),
  Esc runs it; any other close forgets it, but where :return-on-pick is
  that same fn (a sheet that shows the value a pick changes: Settings
  coming back after a picker it opened, on the new value)."
  [model k]
  (def back (model :return-to))
  (def had (current model))
  (put model :in-dialog-key true)
  (def r (try (route-dialog-key model k)
           ([e f] (put model :in-dialog-key nil)
                  (unless (current model) (put model :dialog-fullscreen nil))
                  (propagate e f))))
  (put model :in-dialog-key nil)
  (when (and back had (nil? (current model)) (= back (model :return-to)))
    (leave-chain model (= :escape (k :code))))
  # Full screen lasts while the key leaves a dialog open (a step it opened,
  # the list it came back to); the key that closes the last one ends it.
  (unless (current model) (put model :dialog-fullscreen nil))
  r)

(defn picker-dialog-paste
  "Route pasted TEXT to the open dialog as one typed line, at its field's or
  its search's caret; a dialog with neither refuses it as it does typing.
  True when it landed."
  [model text]
  (def dialog (current model))
  (def line (pasted-line text (and dialog (dialog :input-path))))
  (when (and dialog (pos? (length line)))
    (cond
      (sheet? dialog) (do ((dialog :paste) model dialog line) true)
      (dialog :input-label)
      (do (when (dialog-input-insert dialog line) (say-field-full model dialog (dialog :input-max) true)) true)
      (not (dialog :searchable)) (do (put dialog :by-number nil) (refuse-typing model dialog) nil)
      (let [f @{:text (or (dialog :search) "") :caret (picker-search-caret dialog)}]
        (insert-said model dialog f line (dialog :search-max) :search true :pasted true)
        (picker-search-mutate dialog (f :text))
        (put dialog :search-caret [(dialog :search) (f :caret)])
        (picker-notify-highlight model dialog)
        true))))

# ------------------------------------------------------------ the pointer

(defn- panel-target-at
  "The target a panel row painted under 0-based X, Y: a tab chip or a key's
  hint, read off the segments of the line there."
  [model x y]
  (when-let [el (docked-layout model)]
    (defn on [id from]
      (def l (layout/find el id))
      (when (and l (hit/inside? (l :rect) x y)) (hit/seg-at (l :segs) from x)))
    (or (when ((current model) :tabs) (on :title docked-panel-pad-left))
        (unless (press-status model) (on :keys (+ docked-panel-pad-left docked-panel-content-col))))))

(var key-handler "(fn [model key-msg] -> [model cmd]): the frame's key ladder, for a clicked key hint." nil)

(defn- dialog-list-scroll
  "Move the open list's window DELTA rows, the selection kept in it.  True
  when there was a list to move."
  [model dialog delta]
  (when-let [[_ height] (dialog-body-band model dialog)]
    (def rows (picker-visible-rows dialog))
    (def total (length rows))
    (def visible (min total height))
    # A report scrolls as its arrows do, by whole facts.
    (if (report-rows? rows)
      (do (report-scroll dialog rows visible delta) nil)
      (do (put dialog :view-offset (max 0 (min (- total visible) (+ (dialog :view-offset) delta))))
          (put dialog :selection (max (dialog :view-offset) (min (dialog :selection) (+ (dialog :view-offset) (dec visible)))))
          true))))

(defn- dialog-scroll-to-bar
  "Scroll the open list to ROW of its HEIGHT-row scrollbar: its top row at
  the top of the list, its last at the end, as the transcript's rail does."
  [model dialog row height]
  (def total (length (picker-visible-rows dialog)))
  (def max-off (max 0 (- total (min total height))))
  (def want (math/round (/ (* (max 0 (min (dec height) row)) max-off) (max 1 (dec height)))))
  (dialog-list-scroll model dialog (- want (or (dialog :view-offset) 0))))

(defn dialog-mouse
  "The pointer over the open docked panel: the wheel moves its window, a
  hover lands the selection, a click runs the row, a tab or a key's hint.
  [model cmd] when the panel took it."
  [model mm]
  (def dialog (current model))
  (def x (dec (mm :x)))
  (def y (dec (mm :y)))
  (when-let [panel (and dialog (not (sheet? dialog)) (docked-dialog-panel-height model))
             top (model :panel-top)]
    (when (<= top y (+ top panel -2))
      (case (mm :kind)
        :wheel
        (do
          (if (or (not (dialog-list-selectable? dialog)) (dialog :needs-room))
            # A panel with no list to move (a field under a guide), or a
            # question over its choices: the
            # wheel moves its summary when that scrolls, a window a gesture
            # as PgUp/PgDn do: never one opening inside a step.
            (summary-page-move dialog (if (= (mm :direction) :up) :page-up :page-down))
            (when (dialog-list-scroll model dialog (* (if (= (mm :direction) :up) -1 1) (or (mm :count) 1)))
              (dialog-apply-hover model y)))
          [model nil])
        :motion
        (let [target (panel-target-at model x y)]
          (put model :hover-target target)
          (cond
            # A press on the scrollbar holds the thumb: the drag moves it.
            (and (mm :button) (= :scrollbar (dialog :pressed)))
            (when-let [[top height] (dialog-body-band model dialog)]
              (dialog-scroll-to-bar model dialog (- y top) height))
            # A dialog whose highlight changes the whole app (/themes'
            # palette) is not previewed by a pointer passing over it: a
            # click picks the row there.
            (or (mm :button) (dialog :hover-keeps-selection) (dialog-scrollbar-row model x y)) nil
            (dialog-apply-hover model y))
          [model nil])
        :click
        (do (put dialog :pressed
                 (if-let [bar (dialog-scrollbar-row model x y)]
                   (do (dialog-scroll-to-bar model dialog bar (get (dialog-body-band model dialog) 1)) :scrollbar)
                   (or (panel-target-at model x y) (when-let [i (dialog-hover-index model y)] [:row i]))))
            [model nil])
        :release
        (let [pressed (dialog :pressed)
              target (panel-target-at model x y)]
          (put dialog :pressed nil)
          (cond
            (= pressed :scrollbar) [model nil]
            # A row's Enter changes something (a model, a turn evicted, a
            # theme kept), and a stray click (one that only focuses the
            # window) must not: one click picks the row, a second on the
            # same row is Enter, however long after, as on a sheet's list.
            # (A hover lands the selection, so the row is always chosen
            # before the press: the click that picked it is what counts.)
            # The window losing focus forgets it (tui/frame).  A click that
            # ran a row leaves it picked (a toggle flipped, the list opened
            # again on it), so each further click on it runs it again, till
            # a key is pressed; the row is known by its dialog, tab and value.
            # Pressed on one row and let go on another is no click.
            (and (tuple? pressed) (= :row (pressed 0)) (= (pressed 1) (dialog-hover-index model y))
                 (dialog-apply-hover model y))
            (do (def at [(dialog :title) (dialog :tab) (dialog :selection) (picker-highlighted-value dialog)])
                (def ran [(dialog :title) (dialog :tab) (picker-highlighted-value dialog)])
                (if (or (deep= (dialog :last-click) at) (and (ran 2) (deep= ran (model :click-ran))))
                  (do (put dialog :last-click nil)
                      (picker-dialog-key model (msg/key :enter))
                      (put model :click-ran (when (ran 2) ran)))
                  (do (put model :click-ran nil) (put dialog :last-click at)))
                [model nil])
            (and target (deep= target pressed) (= :dialog-tab (target 0))) (do (picker-tab-pick model (target 1)) [model nil])
            (and target (deep= target pressed) (= :key (target 0)) key-handler)
            (key-handler model (keys/hint-key-press (target 1)))
            [model nil]))
        [model nil]))))

# ------------------------------------------------------------- off the loop

(defn off-loop-failure "The failure text an off-loop value carries, or nil." [v]
  (and (dictionary? v) (v :off-loop-failure)))

(defn off-loop
  "Run THUNK off the update loop; THEN gets (MODEL VALUE) on the loop once it
  lands (VALUE a failure table on a raise).  Without a program (a test's
  model) it runs at once."
  [model thunk then]
  (def run (fn [] (try (thunk) ([e] @{:off-loop-failure (string e)}))))
  (if-let [prog (model :program)]
    (ev/go (fn []
             (def v (run))
             (program/send prog @{:type :off-loop :then then :value v})))
    (then model (run)))
  nil)

# ------------------------------------------------------------ the overlay

(var sheet-mouse-hook "(fn [model mm] -> [model cmd]): tui/sheet.janet's pointer." nil)

(set dialog-overlay
     @{:name :dialog
       :panel (fn [model width bg] (unless (sheet? (current model)) (dialog-panel-rows model width bg)))
       :cursor (fn [model] (dialog-cursor model))
       :mouse (fn [model mm] (if (sheet? (current model))
                               (and sheet-mouse-hook (sheet-mouse-hook model mm))
                               (dialog-mouse model mm)))
       :tick (fn [model]
               (def dialog (current model))
               (when dialog
                 (def flushed (picker-flush-highlight model))
                 (def ticked (and (dialog :on-tick) ((dialog :on-tick) model dialog)))
                 (or flushed ticked)))})

# ------------------------------------------------------------ the answer list

(defn show-answer-list
  "TEXT too tall for the composer opened as a searchable list titled TITLE.
  ERROR-P: TEXT is a refusal or failure read whole, in the danger tone and
  with no search -- it is a few lines to read, not an answer to search.
  Nor is a one-line note searched: it is read whole, its wrapped rows only.
  KEEPS-DRAFT: the panel docks over the composer's draft, which stays in
  view (`kept-draft-rows'): TEXT speaks of that line."
  [model text title &named error-p keeps-draft]
  # A row per line, wrapped at the panel's width as the composer status
  # wraps it (a value's rows hang under it), again after a resize: a search
  # finds the words inside a fact and shows all of its rows, in order.
  (def rows (seq [line :in (string/split "\n" text)]
              (picker-row :label line :search (string/ascii-lower line) :wrap composer/status-text-lines
                          :tone (when error-p :danger))))
  (if (or error-p (not (string/find "\n" text)))
    (open-picker-dialog model (or title "Answer") rows nil :keeps-draft (truthy? keeps-draft))
    (open-picker-dialog model (or title "Answer") rows nil :keeps-draft (truthy? keeps-draft)
                        :searchable true :search-placeholder "Type to search the answer…"
                        :search-match (fn [row q] (truthy? (string/find (string/ascii-lower (string/trim q)) (row :search))))
                        :hint "esc close  ↑↓ navigate")))

(set composer/answer-list-hook show-answer-list)
