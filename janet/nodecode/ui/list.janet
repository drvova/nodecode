# list.janet -- a selectable list: the selection's moves, the window that
# keeps it in view, the scrollbar and scroll marks, a fuzzy query's ranking,
# and the list painted onto a canvas.
#
# SPDX-License-Identifier: MIT
#
# Part of the UI library (nodecode/ui/, see docs/ui.md).  A list here is an
# indexed collection of items; an item that is a table with a truthy
# :heading is a heading the selection steps past.  The state a list keeps
# is two numbers: the selection and the offset (the first item in view).
#
#   selected-mark                      what leads the selected row
#   (wrap-selection sel count delta)   SEL moved DELTA, wrapping
#   (selected-of items sel)            the item SEL points at, clamped
#   (past-headings items at delta)     AT, or the first item from it that
#                                      is no heading, stepping DELTA
#   (scroll-offset count sel offset h) the offset keeping SEL in H rows,
#                                      moved as little as it can be
#   (viewport total sel offset h)      [sel offset visible]
#   (heading-last? items offset visible) whether the window ends on a
#                                      heading with its items below
#   (shown-rows items offset visible)  the rows that show: a heading last,
#                                      its items below, is left blank
#   (scrollbar-thumb track visible total scroll &named round-fn fits-nil)
#   (scrollbar-cell top height row)    :thumb, :track or nil
#   (scroll-marks canvas x top bottom offset rows count ink)
#   (match-score query fields)         how well an item answers a query
#   (rank items query fields-of)       the items answering, best first
#   (paint canvas x y w h count sel offset paint-row &named marks-ink hits on-click items)

(import ./canvas)
(import ./hit)

# ------------------------------------------------------------ the selection

(def selected-mark
  "What leads a list's selected row where its fill may not show it: never
  the composer's `>', which leads a prompt being typed."
  "›")

(defn wrap-selection "SELECTION moved by DELTA over COUNT rows, wrapping." [selection count delta]
  (if (pos? count) (% (+ (% (+ (min selection (dec count)) delta) count) count) count) 0))

(defn selected-of "The row SELECTION points at, clamped, or nil." [rows selection]
  (when (pos? (length rows)) (rows (min (max 0 selection) (dec (length rows))))))

(defn past-headings
  "AT, or the first index from it that is no heading (nor a :continuation,
  the wrapped rest of the row above), stepping DELTA."
  [rows at delta]
  (var at at)
  (def n (length rows))
  (var i 0)
  (while (and (< i n) (let [r (get rows at)] (or (get r :heading) (get r :continuation))))
    (set at (wrap-selection at n delta))
    (++ i))
  at)

# ------------------------------------------------------------ the window

(defn scroll-offset
  "The first of COUNT items a window of H rows shows so it holds SEL: OFFSET
  when it already does, else moved just far enough."
  [count sel offset h]
  (def o (max 0 (min offset sel (max 0 (- count h)))))
  (if (>= sel (+ o h)) (- sel h -1) o))

(defn headings-above
  "OFFSET, a window of H rows over ITEMS that moved up to hold SEL at its
  top, lowered over the headings just above it while SEL stays in view: a
  section's first row comes with its name."
  [items sel offset h]
  (var offset offset)
  (while (and (pos? offset) (get (get items (dec offset)) :heading) (< (- sel (dec offset)) h))
    (-- offset))
  offset)

(defn viewport
  "[selected offset visible] for TOTAL rows in a HEIGHT-row window, SELECTED
  clamped and the window pulled just far enough to keep it in view."
  [total selected offset height]
  (if (or (zero? total) (zero? height)) [0 0 0]
    (let [visible (min total height)
          selected (min selected (dec total))]
      [selected (scroll-offset total selected offset visible) visible])))

(defn heading-last?
  "Whether a VISIBLE-row window from OFFSET over ITEMS ends on a heading
  whose items are below it.  A heading followed by another (a report all
  of headings, /privacy's facts) heads nothing: it is a row like any."
  [items offset visible]
  (def below (get items (+ offset visible)))
  (truthy? (and (pos? visible) (get (get items (+ offset visible -1)) :heading)
                below (not (get below :heading)))))

(defn shown-rows
  "How many of the VISIBLE rows of a window from OFFSET over ITEMS show:
  all but a last one that is a heading with items below it -- left blank,
  the heading comes into view with its first item (alone it says
  nothing).  A one-row window shows what it has."
  [items offset visible]
  (if (and (> visible 1) (heading-last? items offset visible))
    (dec visible)
    visible))

(defn scrollbar-thumb
  "The thumb for a track of TRACK-HEIGHT rows over TOTAL-ROWS of content with
  VISIBLE-ROWS in view, scrolled to SCROLL: [top height].  ROUND-FN rounds
  the thumb's height (math/floor by default), a row short of the track
  while content stands past the view; FITS-NIL answers [nil nil] while the
  content fits."
  [track-height visible-rows total-rows scroll &named round-fn fits-nil]
  (default round-fn math/floor)
  (if (or (zero? track-height) (and fits-nil (<= total-rows visible-rows)))
    (if fits-nil [nil nil] [0 0])
    (let [total (max total-rows visible-rows)
          # Content past the view leaves the thumb a row short of the
          # track, or it fills it, stays put and reads as content that fits.
          height (min (if (and (> total visible-rows) (> track-height 1)) (dec track-height) track-height)
                      (max 1 (round-fn (/ (* track-height visible-rows) (max total 1)))))
          max-scroll (max 0 (- total visible-rows))
          top (if (zero? max-scroll) 0
                (math/floor (/ (* (min scroll max-scroll) (- track-height height)) max-scroll)))]
      [top height])))

(defn scrollbar-cell "What a row's bar lane paints at ROW: :thumb, :track or nil." [thumb-top thumb-height row]
  (when thumb-height (if (<= thumb-top row (+ thumb-top thumb-height -1)) :thumb :track)))

(defn scroll-marks
  "A ▴ at X on row TOP when items stand above OFFSET, a ▾ on row BOTTOM when
  more than ROWS follow it, of COUNT; in INK."
  [c x top bottom offset rows count ink]
  (when (pos? offset) (canvas/write c x top "▴" ink))
  (when (< (+ offset rows) count) (canvas/write c x bottom "▾" ink)))

# ------------------------------------------------------------ the query

(defn- sep? [b] (and b (or (= b 32) (= b 9) (= b 13) (= b 10) (= b 47) (= b 92) (= b 95) (= b 45) (= b 46) (= b 58))))
(defn- upper? [b] (and b (<= 65 b 90)))
(defn- lower-byte [b] (if (upper? b) (+ b 32) b))

(defn word-start?
  "Whether TEXT's byte at INDEX opens a word: the first, the one after a
  separator, or the upper of a camelCase hump."
  [text index]
  (and (< index (length text))
       (or (zero? index) (sep? (in text (dec index)))
           (and (upper? (in text index)) (not (upper? (in text (dec index))))))))

(defn subsequence?
  "Whether NEEDLE's bytes appear in HAYSTACK in order, case insensitively;
  separators in NEEDLE are ignored; WORD-STARTS restricts every match to a
  word start."
  [needle haystack &opt word-starts]
  (var pos 0)
  (var ok true)
  (each ch needle
    (when ok
      (unless (sep? ch)
        (var found false)
        (var at pos)
        (while (and (not found) (< at (length haystack)))
          (when (and (= (lower-byte ch) (lower-byte (in haystack at)))
                     (or (not word-starts) (word-start? haystack at)))
            (set found true) (set pos (inc at)))
          (++ at))
        (unless found (set ok false)))))
  ok)

(defn- find-ci [needle hay]
  (string/find (string/ascii-lower needle) (string/ascii-lower hay)))

(defn- lead-tier [needle field at]
  (and (= at 0) (if (= (length needle) (length field)) 5 4)))

(defn- strip-seps [s] (string/from-bytes ;(filter |(not (sep? $)) s)))

(defn- across-words?
  "Whether BARE, a token without separators, stands in the prose FIELD with
  its separators passed over: inside one blank-free stretch (`opus48' in
  `claude-opus-4-8'), or as whole words (`websearch' in `a web search').
  Letters that end one word and begin the next are no such place: `theme'
  is not in `the meter'."
  [bare field]
  (defn stands-at? [from]
    (var at from)
    (var blank false)
    (each b bare
      (while (sep? (get field at)) (when (= 32 (field at)) (set blank true)) (++ at))
      (if (and (< at (length field)) (= (lower-byte b) (lower-byte (field at)))) (++ at) (break (set at nil))))
    (and at (or (not blank)
                (and (word-start? field from) (or (= at (length field)) (sep? (field at)))))))
  (some |(and (not (sep? (field $))) (stands-at? $)) (range (length field))))

(defn match-score
  "How well an item exposing FIELDS (priority order) answers QUERY: a number
  to rank by, or nil when some query token answers no field.  A token found
  whole at a field's start ranks above one at a word start, above one
  inside a word, above its letters in order (in the first field alone).
  Separators are passed over: anywhere in the first field, and in the
  others where the token stands as words do (across-words?).
  A token led by `/' names a command: only a field that is one answers it,
  so a command typed into a list of models finds nothing, not the word in
  a row's detail."
  [search fields]
  (def tokens (array/slice (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (or search "")))) 0))
  (var total 0)
  (var rejected false)
  (loop [[count token] :pairs (array/slice tokens 0 (min 16 (length tokens))) :until rejected]
    (def scores @[])
    (def command (string/has-prefix? "/" token))
    (eachp [index field] fields
      (def field (or field ""))
      (def at (find-ci token field))
      (def tier
        (cond (zero? (length field)) nil
              (and command (not (string/has-prefix? "/" field))) nil
              (lead-tier token field at) (lead-tier token field at)
              at (if (word-start? field at) 3 2)
              (let [bare (strip-seps token) plain (strip-seps field)
                    bat (and (pos? (length bare)) (find-ci bare plain))
                    # Past the name, a token that writes no break of its own
                    # finds none in the middle of words.
                    bat (when (or (zero? index) (not= bare token) (and bat (across-words? bare field))) bat)]
                # Letters in order answer only the item's name: across a
                # long description they answer nearly any word.
                (cond (lead-tier bare plain bat) (lead-tier bare plain bat)
                      (and (zero? index) (subsequence? token field true)) 3
                      bat 2
                      (and (zero? index) (subsequence? token field)) 1))))
      (when tier (array/push scores (- (* 4 tier) index))))
    (if (empty? scores) (set rejected true) (+= total (max ;scores))))
  (unless rejected total))

(defn rank
  "The ITEMS that answer QUERY, best first, items of equal standing in their
  order; FIELDS-OF gives an item's fields (nil leaves it out)."
  [items query fields-of]
  (map |($ 2)
       (sort (seq [[i item] :pairs items
                   :let [fields (fields-of item)
                         score (and fields (match-score query fields))]
                   :when score]
               [score i item])
             (fn [a b] (if (= (a 0) (b 0)) (< (a 1) (b 1)) (> (a 0) (b 0)))))))

# ------------------------------------------------------------ painting

(defn paint
  "COUNT items in the W x H window from X, Y of canvas C, SEL chosen, from
  OFFSET as `scroll-offset` settles it: (PAINT-ROW index row selected) draws
  each; with HITS (ui/hit regions) a click on a row runs (ON-CLICK index);
  scroll marks in MARKS-INK at the right edge; given the ITEMS, a heading
  that would end the window is left blank (`shown-rows') unless the
  window can give up a heading at its top for it, and one just above a
  selection at the window's top comes into view (`headings-above').
  The offset painted from."
  [c x y w h count sel offset paint-row &named marks-ink hits on-click items]
  (def offset (let [o (scroll-offset count sel offset h)]
                (cond
                  (not items) o
                  (>= offset sel) (headings-above items sel o h)
                  # Else a window that would leave its last row blank for
                  # a bare heading, and starts on one that is not the
                  # selection's own, starts a row lower: a name given up
                  # at the top brings the next one in with its first item.
                  (and (> sel (inc o)) (get (get items o) :heading)
                       (heading-last? items o (min h (- count o)))
                       (not (heading-last? items (inc o) (min h (- count o 1)))))
                  (inc o)
                  o)))
  (def shown (if items (shown-rows items offset (min h (- count offset))) (min h (- count offset))))
  (for i 0 shown
    (def at (+ offset i))
    (paint-row at (+ y i) (= at sel))
    (when (and hits on-click) (hit/add hits (+ y i) x (+ x w) (fn [& _] (on-click at)))))
  # The ▾ beside the last row painted: a heading left blank under it
  # would hold the mark alone.
  (when marks-ink (scroll-marks c (+ x w -1) y (+ y (max 1 shown) -1) offset h count marks-ink))
  offset)
