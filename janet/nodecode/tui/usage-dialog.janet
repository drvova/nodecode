# usage-dialog.janet -- /usage and /account in the full-screen TUI: the
# nodecode.ai account's slabs, and a tab per range of what every session
# spent, each filled by its own read of the organism's usage.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/accounts.lisp's /usage and /account and
# src/tui/account-login.lisp's account-slab-rows.  /usage opens on the
# range its word names (seven days alone), reads every range off the loop
# from /api/gateway/usage, the one asked for first, and draws each as
# upstream does: the account's slabs as the footer's meter last read them,
# the headline and its sentences, the totals, the models, the costliest
# sessions -- Enter opens one -- and the folders.  /account is the slabs
# alone.  Both read the account again from nodecode.ai as they open
# (?fresh=1), so a top-up bought while the shell was open shows.

(import ../account)
(import ../util)
(import ../usage)
(import ../ui/text)
(import ./format)
(import ./composer)
(import ./dialog)
(import ./paint)
(import ./account-meter)
(import ./model :as m)
(import ./transcript/layout :as lay)

(def seg lay/seg)
(def row dialog/picker-row)

(def usage-tabs "The /usage dialog's tabs: each range and its label, in strip order."
  [["today" "Today"] ["7d" "7 days"] ["30d" "30 days"] ["all" "All"]])

(defn- object [v] (when (dictionary? v) v))

# ------------------------------------------------------------ the slabs

(defn account-slab-rows
  "The nodecode.ai account as /account and /usage show it: its heading, then
  the plan's slab and the credit's side by side, a row per line keyed by
  KEY (a /usage tab; empty in /account), each a heading the arrows pass
  over that paints its line of each.  An account with no plan draws the
  credit's slab alone while no plan is offered: a slab saying `No plan,
  subscribe' would sell what is not sold.  Nil when MODEL's meter has no
  usage (this home is not signed in)."
  [model key &opt now]
  (when-let [usage (get (account-meter/meter model) :usage)]
    (def all (account-meter/slabs usage now))
    (def slabs (if (or (object (get usage "plan")) (account/mode-offered? "subscription") (account/house? usage))
                 all
                 (array/slice all 1)))
    (def depth (+ 2 (max ;(map |(length ($ 1)) slabs))))
    (def blank [nil nil])
    (defn pad [lines] [blank ;lines ;(array/new-filled (- depth 1 (length lines)) blank)])
    (defn text [[left right]] (string/trim (lay/segs-text [;(or left []) ;(or right [])])))
    # Two slabs: the plan's three fifths of the room up to 60, the
    # credit's the rest up to 44; one slab the plan's measure, so it reads
    # the same width either way.
    (defn widths [room]
      (def first-width (min 60 (math/floor (/ (* 3 (max 0 (- room 7))) 5))))
      (if (> (length slabs) 1)
        [first-width (max 0 (min 44 (- room 7 first-width)))]
        [first-width]))
    (def padded (map |(pad ($ 1)) slabs))
    @[(row :key key :label "nodecode.ai account" :mark "■" :mark-tone :accent :value [:account] :account true)
      ;(seq [i :range [0 depth]]
         (def lines (map |($ i) padded))
         (def r (row :key key :heading true :value [:account] :account true
                     :label (string/join (map text lines) "  ")))
         (put r :paint
              (fn [selected room]
                [(array/concat
                   @[]
                   ;(seq [[j line] :pairs lines
                          :let [ground ((slabs j) 0) width ((widths room) j)]]
                      [(seg :text (if (zero? j) "    " "   ") :tone :muted)
                       ;(account-meter/slab-line line width ground :mark dialog/dialog-row-overflow-mark)]))
                 nil]))
         r)
      (row :key key :heading true :label "" :value [:account] :account true)]))

# ------------------------------------------------------------ /usage

(defn usage-dialog-rows
  "RANGE's rows in the /usage dialog, each keyed by RANGE so its tab shows
  them: the account's slabs, the sentence, the totals, the models, the
  costliest sessions -- Enter opens one -- and the folders.  A nil USAGE is
  a read still out; a refusal is said in one row.  REPORT draws them for
  /status: no account, no headline, only the sentences the totals do not
  say, no tab key, no marks, no stat columns, nothing Enter opens."
  [model range usage &named report]
  (defn r [words detail &named value mark tone detail-yields heading no-size detail-cols detail-cols-words]
    (row :key (if report "" range) :label words :detail detail :value (unless report value)
         :mark (or (unless report mark) "") :mark-tone (or tone :muted)
         :detail-yields detail-yields :heading heading :no-size no-size
         # /status's facts beside them keep their values: no columns of
         # its own lay the stats' label column wider.
         :detail-cols (unless report detail-cols) :detail-cols-words detail-cols-words))
  # NO-SIZE: names of any length (a session's title) have a column of
  # their own, not widen the stats' past their names; the title row's
  # header stands in it too, over the details it names.
  (defn table [title header items name-of detail &opt value no-size]
    (if (empty? items) []
      # A table's title row is its column header: the arrows pass it.
      [(r title header :heading true :no-size no-size)
       ;(seq [item :in items] (r (string "  " (name-of item)) (detail item) :value (when value (value item)) :no-size no-size))]))
  (def failure (cond (dialog/off-loop-failure usage) (dialog/off-loop-failure usage)
                     (and (dictionary? usage) (usage :error)) (usage :error)))
  (cond
    (nil? usage) @[(put (r "Adding it up…" "") :pending true)]
    failure @[(dialog/unread-row "Could not read usage" failure :key (if report "" range) :value (unless report :again))]
    # A range nothing ran in says so in its headline alone: no table of
    # zeros under it.
    (and (not report) (usage/nothing-ran? usage))
    @[;(or (account-slab-rows model range) [])
      (put (r (usage/headline usage) (if-let [since (usage/since-text usage)] (string "since " since) "")
              :mark "■" :tone :accent :detail-yields true)
           :wrap true)]
    (let [totals (usage/field usage "totals")
          cost (usage/field totals "cost_usd")
          models (or (usage/field usage "models") [])
          sessions (or (usage/field usage "sessions") [])
          folders (or (usage/field usage "folders") [])
          unpriced (usage/field totals "unpriced")
          since (usage/since-text usage)
          # One folder reads one way in both tables, and two folders that
          # share a tail (`tui/home/work', `r8/home/work') tell apart in both.
          dirs (distinct (map |(string (or (usage/field $ "folder") "")) [;sessions ;folders]))
          tail-of (let [tails (zipcoll dirs (usage/folder-tails dirs))]
                    |(tails (string (or (usage/field $ "folder") ""))))]
      @[# The nodecode.ai account first, as the footer's meter last read it.
        ;(or (unless report (account-slab-rows model range)) [])
        # The headline read whole too, its qualifier giving way first.
        # /status says its figures once, in the rows below: no headline,
        # and only the sentences that say what those rows do not.
        ;(if report []
           [(put (r (usage/headline usage) (string (if since (string "since " since " · ") "") "API-equivalent prices")
                    :mark "■" :tone :accent :detail-yields true)
                 :wrap true)])
        # Each sentence read whole, wrapped at the panel's width.
        ;(seq [s :in (if report (usage/sentences-past-totals usage) (usage/sentences usage))] (put (r s "") :wrap true))
        # The stats: each value in a column of its own, right-aligned, and
        # its words after it, starting at one column on every tab.  Narrow,
        # the words go whole and the value stays clean.
        ;(let [stats [["Spend" (format/usd-text cost)
                       (string "at API prices"
                               (if (and (number? unpriced) (pos? unpriced)) (string " · " (util/grouped unpriced) " unpriced") ""))]
                      ["Model calls" (util/grouped (or (usage/field totals "calls") 0)) "requests to a model"]
                      ["Sessions" (util/grouped (or (usage/field totals "sessions") 0))
                       (usage/counted (or (usage/field totals "turns") 0) "turn")]
                      ["Cache hit" (format/share-percent (usage/field totals "cached_share"))
                       # The header's share is the turns' alone: say this one
                       # counts the side work too, when there was any.
                       (if (pos? (or (usage/field (usage/field usage "side_calls") "calls") 0))
                         "of prompt reads, side work included" "of the prompt reads")]
                      ["First word, typical" (usage/ms-text (usage/field usage "wait_p50_ms"))
                       # No wait timed: the value's lone `-' says so, no `slow ones -'.
                       (let [slow (usage/field usage "wait_p90_ms")] (if (number? slow) (string "slow ones " (usage/ms-text slow)) ""))]
                      ["Failed turns" (util/grouped (or (usage/field totals "failed_turns") 0)) "ended in an error"]]]
           # /status lays no columns (see r): its values are padded to the
           # widest here, so their words still start at one column.
           (def value-width (if report (max ;(map |(text/display-width (string ($ 1))) stats)) 0))
           (seq [[name value words] :in stats]
             (def value (string value))
             (def shown (if report (text/pad value value-width :right) value))
             (r name (if (empty? words) shown (string shown "  " words)) :detail-cols [value words] :detail-cols-words true)))
        # The tables' spend first: a narrow panel keeps it, the fields
        # after it going whole.
        ;(table "Models" "spend · calls · cache hit" (array/slice models 0 (min 8 (length models)))
                |(string (usage/field $ "model"))
                |(string (format/usd-text (usage/field $ "cost_usd")) " · " (util/grouped (or (usage/field $ "calls") 0))
                         " · " (format/share-percent (usage/field $ "cached_share"))))
        # Sessions all in one folder do not each name it: the Folders
        # table does.
        ;(let [one-folder (and (> (length sessions) 1) (= 1 (length (distinct (map tail-of sessions)))))]
           (table (if cost "Costliest sessions" "Busiest sessions") (if one-folder "spend · time" "spend · folder · time") sessions
                  |(or (format/text? (usage/field $ "title")) (string (usage/field $ "id")))
                  |(string (if (usage/field $ "cost_usd") (format/usd-text (usage/field $ "cost_usd"))
                             (usage/counted (or (usage/field $ "calls") 0) "call"))
                           (if one-folder "" (string " · " (tail-of $))) " · " (usage/ms-text (usage/field $ "ms")))
                  # The title goes with it: the header names the session so.
                  |[:session (usage/field $ "id") (format/text? (usage/field $ "title"))] true))
        ;(table "Folders" "spend · sessions · time" folders
                tail-of
                |(string (format/usd-text (usage/field $ "cost_usd")) " · " (util/grouped (or (usage/field $ "sessions") 0))
                         " · " (usage/ms-text (usage/field $ "ms"))))])))

(defn- replace-rows
  "Swap DIALOG's rows for ROWS, the highlight kept on the row it was on."
  [dialog rows]
  (def value (dialog/picker-highlighted-value dialog))
  (put dialog :rows (array ;rows))
  (dialog/forget-visible-memo dialog)
  (dialog/picker-reseat-selection dialog value))

(defn- dialog-read
  "GET PATH for DIALOG off the loop: CONTINUATION takes (model value)
  while DIALOG is still the one open; one closed or replaced meanwhile
  takes nothing."
  [model dialog path continuation]
  (when account-meter/api-call
    (account-meter/api-call model "GET" path nil
                            (fn [model value]
                              (when (= dialog (dialog/current model)) (continuation model value))))))

(defn- dialog-account-read
  "Read the account again from nodecode.ai for DIALOG: it lands in the
  meter and DIALOG's rows become (REDRAW rows).  The footer reads it at
  connect and after a turn only, so a top-up bought while the shell was
  open would read `none' until the next prompt."
  [model dialog redraw]
  (dialog-read model dialog "/api/gateway/account?fresh=1"
               (fn [model value]
                 (when (account-meter/note-answer model value)
                   (replace-rows dialog (redraw (dialog :rows)))))))

(defn- usage-account-rows
  "ROWS, the /usage dialog's, with each tab's account rows drawn again from
  the meter -- a tab whose read landed before the meter takes them now; a
  tab whose read is still out has none and takes them when it lands."
  [model rows]
  (array/concat
    @[]
    ;(seq [[id] :in usage-tabs
           :let [own (filter |(= id ($ :key)) rows)]]
       (if (or (find |($ :account) own) (and (not (empty? own)) (not (find |($ :pending) own))))
         [;(or (account-slab-rows model id) []) ;(filter |(not ($ :account)) own)]
         own))))

(defn usage-dialog-pick
  "Enter on a /usage row: a session's row opens that session, said and
  named in the header by the title its row showed (a fork's own prompt)."
  [model value]
  (when (and (indexed? value) (= :session (first value)) (string? (get value 1)))
    # The session already open: nothing to open, said as /sessions says
    # it, the dialog kept to pick another.
    (if (= (value 1) (m/session-id model))
      (composer/show-status model "Already in this session")
      (do (dialog/set-dialog model nil)
        (when account-meter/switch-to (account-meter/switch-to model (value 1) (get value 2))))))
  nil)

(defn open-usage
  "/usage: the dialog on the range ARGS names, its reads off the loop; the
  refusal's words for a range by no name."
  [model &opt args]
  (def range (usage/range-word args))
  (if (nil? range)
    (do (composer/show-status model usage/range-refusal
                              :error-p true)
      nil)
    (let [d (dialog/open-picker-dialog
              model "Usage"
              (mapcat |(usage-dialog-rows model ($ 0) nil) usage-tabs)
              usage-dialog-pick
              :kind :usage :context "every session" :enter-keeps true
              :hint "tab range  esc close  ↑↓ navigate"
              # Enter is offered only on a row it opens: a session's, not
              # the one already open.  (Short, for a 40-column footer to hold.)
              :hint-for (fn [d]
                          (def v (get (dialog/picker-highlighted-row d) :value))
                          (if (and (indexed? v) (= :session (first v)) (not= (get v 1) (m/session-id model)))
                            "tab range  enter open  esc close  ↑↓ navigate"
                            "tab range  esc close  ↑↓ navigate")))]
      (dialog/register-picker-tabs d (seq [[id word] :in usage-tabs] {:label word :value id})
                                   (find-index |(= range ($ 0)) usage-tabs))
      (dialog/picker-seat-top d)
      (defn show [model id value]
        (replace-rows d [;(filter |(not= id ($ :key)) (d :rows)) ;(usage-dialog-rows model id value)]))
      # The ranges whose read failed are read again.
      (defn read [model ids]
        (put d :refresh nil)
        (def failed @[])
        (each id ids
          (show model id nil)
          (dialog-read model d (string "/api/gateway/usage?range=" id)
                       (fn [model value]
                         (when (get value :error)
                           (array/push failed id)
                           (put d :refresh (fn [model] (read model failed))))
                         (show model id value)))))
      (read model [range ;(filter |(not= $ range) (map first usage-tabs))])
      (dialog-account-read model d |(usage-account-rows model $))
      d)))

# ------------------------------------------------------------ /account

(defn open-account
  "/account: the plan's slab and the API credit's as the footer's meter
  last read them, then read again from nodecode.ai.  No ranges and none of
  /usage's breakdown."
  [model]
  (def d (dialog/open-picker-dialog
           model "Account" (or (account-slab-rows model "") @[]) (fn [model _] nil)
           :kind :account
           :empty-label "Not signed in to nodecode.ai: /login signs in"
           :hint "esc close"))
  (dialog-account-read model d (fn [_] (or (account-slab-rows model "") @[])))
  d)
