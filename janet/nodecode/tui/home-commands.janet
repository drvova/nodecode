# home-commands.janet -- the slash commands about this home and this
# shell rather than a session's turn: /fork, /context, /btw, /doctor,
# /backup, /profile, /web, /import, /gc and /execs.
#
# SPDX-License-Identifier: MIT
#
# Ports of upstream's shell arms: client-session.lisp slash-fork-op,
# dispatch.lisp's /context (the organism's answer over POST
# /api/gateway/slash) and context-view.lisp's picker, headless.lisp
# slash-doctor-op and headless-gc with bare.lisp's /gc dialog,
# store/backup.lisp slash-backup-op (over POST/GET /api/gateway/backups),
# dispatch.lisp's profile roster (open-profiles-picker, open-profile-actions,
# profile-picker-delete), `nodecode web' (web-text) and the import walk
# (setup.lisp's import stage).  Every call to the organism runs off the loop
# through the hooks commands.janet sets (api-call, admin-call).
#
# Narrowed, said here: /context paints no grid picture of the window -- its
# parts are rows marked in their tones -- and has no skills-and-memories
# index or notes part (context.janet says why); /import reads the homes
# found here or a folder, not a repository.

(import ../util)
(import ../term/program)
(import ../paths)
(import ../json)
(import ../client)
(import ../account)
(import ../profiles)
(import ../verbs)
(import ../import/worlds)
(import ./dialog)
(import ./composer)
(import ./model :as m)
(import ./editor)
(import ./history)
(import ./transcript/ingest :as ig)
(import ./transcript/layout :as lay)
(import ./transcript/markdown :as md)
(import ./format)
(import ../ui/progress)
(import ../ui/text)
(import ./execs :as tui-execs)
(import ./gc-report)
(import ./prompt-stash)
(import ./setup)
(import ./paint)
(import ./theme)
(import ./slash)
(import ./tree)
(import ./waiting)
(import ./gateway :as gw)

(def row dialog/picker-row)
(def- seg lay/seg)

(var api-call "(fn [model method path body then &named seconds]): the control surface, set by commands.janet." nil)
(var admin-call "(fn [model op args then]): an admin op, set by commands.janet." nil)
(var switch-to "(fn [model sid]): switch the shell to a session, set by commands.janet." nil)


(defn- show [model text &named error-p title wrap]
  (def t (if (function? text) text (string/trimr (string (or text "")))))
  (unless (= "" t) (composer/show-status model t :error-p error-p :title title :wrap wrap))
  nil)

# ------------------------------------------------------------------ /fork

(defn unsent-fork-text
  "Why VERB (fork, undo, evict ...) has nothing to work on in a fork not
  yet sent: its turns are its parent's until a prompt keeps them.  Where
  MODEL's status row is too narrow for that, the shorter `send a prompt
  first', so the instruction is never what is cut."
  [verb &opt model]
  (def long (string "Nothing to " verb " yet: this fork is kept once you send a prompt"))
  (if (and model (> (text/display-width long) (composer/status-width model)))
    (string "Nothing to " verb " yet: send a prompt first")
    long))

(defn fork-label
  "An unsent fork's name: what it came off, PARENT's TITLE, until its first
  prompt names it."
  [title]
  (string "Fork of " (or title "(untitled)")))

(defn rewound-text
  "NOTHING (`Nothing to fork') in MODEL's session rewound to its start, and
  how its turns come back, in the words its status row fits; nil when it
  was not rewound there."
  [model nothing]
  (when-let [back (m/rewound-way-back model)]
    (def long (string nothing ": the session is rewound to its start · " back))
    (if (composer/status-fits? model long) long (string nothing ": " back))))

(defn fork-session
  "/fork: a new session at the current head of this one, switched to.
  LINE, the command as typed, goes back to the composer when it is refused."
  [model &opt line]
  (def parent (m/session-id model))
  # A session with no prompt has nothing to fork: /export says the same.
  (when (paint/home-screen? model)
    (show model "Nothing to fork yet: the session has no prompt")
    (break))
  # Nor has one rewound to its start: its fork would carry no turn, and
  # /redo there would bring none back.
  (when (paint/holds-no-turn? model)
    (show model |(or (rewound-text $ "Nothing to fork") "Nothing to fork yet: the session has no turn") :wrap true)
    (break))
  # Mid-turn the fork would copy the turn still painting as running, so a
  # fork waits for it as /undo and /tree do, the line kept as theirs is.
  (when (m/turn-under-way? model)
    (composer/refuse-line model (or line "/fork") (tree/turn-running-text "/fork") :while-turn true)
    (break))
  # A fork not yet sent is not stored: there is nothing to fork from.
  (when (m/unsent-fork? model)
    (show model (unsent-fork-text "fork" model) :wrap true)
    (break))
  (def move (prompt-stash/begin-move model "Forking the session…"))
  (api-call model "POST" "/api/gateway/sessions" {"session_id" (util/random-id "s-" 8) "parent" parent}
            (fn [model v]
              (cond
                (not (prompt-stash/arrive model move)) nil
                (v :error) (do (prompt-stash/end-move model)
                             (composer/refuse-line model (or line "/fork") (string "Could not fork: " (v :error))))
                # The parent's name (a /rename sent just before may have been
                # answered since), its folder, and /context's count it holds
                # (after an /evict), read before the switch forgets them.
                (let [title (paint/session-display-title model nil)
                      folder (string/trimr (m/session-directory model) "/\\")
                      estimate (get-in model [:state :context-usage :estimate])]
                  (switch-to model (v "session_id"))
                  # Named for what it came off until its first prompt names it.
                  (put model :session-label (fork-label title))
                  # Kept by the gateway once a prompt is sent; till then the
                  # sessions list shows it from here, under its parent.
                  (put model :standby-fork {"id" (v "session_id") "parent_id" parent "title" nil "message_count" 0 "unsent" true
                                            "working_directory" folder
                                            "updated_at" (util/iso-time) :context-estimate estimate})
                  (def keep ": send a prompt to keep it")
                  # Too narrow for any of the title: the instruction alone;
                  # too narrow for that on one row: the transcript note's
                  # short form, rather than one word wrapped onto a row.
                  (show model (fn [model]
                                (def bare (string "Forked" keep))
                                (cond (> (text/display-width bare) (composer/status-width model)) "Forked: send to keep"
                                      (nil? title) (string "Forked from an untitled session" keep)
                                      (composer/titled-status model "Forked from “" title (string "”" keep) bare)))
                        :wrap true))))))

# --------------------------------------------------------------- /context

(defn- share [n data]
  (def whole (or (data "window") (max 1 (data "total"))))
  (string/format "%.1f%%" (* 100 (/ n whole))))

(defn context-amount "A row's detail: TOKENS and their share, aligned." [tokens data]
  (string/format "%6s  %6s" (format/format-token-count tokens) (share tokens data)))

(defn context-cols
  "A row's detail as its columns: TOKENS, then their share (the first to go
  where the panel is narrow)."
  [tokens data]
  [(format/format-token-count tokens) (share tokens data)])

(defn- part-label [part data]
  (case (part "key")
    "tools" (string (part "label") " · " (length (part "items")))
    "history" (let [n (length (data "units"))] (string (part "label") " · " (util/plural n "turn")))
    (part "label")))

(defn- opens-nothing?
  "Whether /context's row VALUE over DATA opens nothing: the free room, or
  history while it holds no turns."
  [data value]
  (or (= value :free) (and (= value "history") (empty? (or (data "units") [])))))

(defn context-rows
  "The /context picker's rows: each part (history always), the free room,
  the over-time row when the log holds rounds.  A part's square is its
  colour; with no colour (NO_COLOR) each part has a fill of its own, the
  free room the lightest."
  [data]
  (def plain (= :none (theme/effective-color-profile)))
  (def parts (filter |(or (= "history" ($ "key")) (pos? ($ "tokens"))) (data "parts")))
  [;(seq [[i p] :pairs parts]
      (row :label (part-label p data) :detail (context-amount (p "tokens") data)
           :detail-cols (context-cols (p "tokens") data)
           :mark (if plain (get ["██" "▓▓" "▒▒"] (% i 3)) "██") :mark-tone (keyword (p "tone")) :value (p "key")))
   ;(if (data "window")
      [(row :label "free" :detail (context-amount (max 0 (- (data "window") (data "total"))) data)
            :detail-cols (context-cols (max 0 (- (data "window") (data "total"))) data)
            :mark (if plain "░░" "██") :mark-tone :context-free :value :free)]
      [])
   ;(if (pos? (or (data "rounds") 0))
      [(row :label "over time" :mark "▸" :mark-tone :muted :value :time
            :detail (string (data "rounds") " round" (if (= 1 (data "rounds")) "" "s") " · "
                            (data "evictions") " eviction" (if (= 1 (data "evictions")) "" "s")))]
      [])])

(defn context-summary-rows
  "The lines over /context's parts: the model (prime's `Model a/m · thinking
  high · 200k window', each part when known, no thinking part while it is
  off), the occupancy against the
  window, the window as a gauge with the eviction line's tick, the summary
  and the room left before the line; then the session's prompt cache and
  cost when a round has billed them (MODEL's usage), and the evictions so
  far.  ROOM, the panel row's columns, sizes the gauge (never cut with …)
  and says how much of the model's name fits."
  [model data &opt room]
  (def total (data "total"))
  (def window (data "window"))
  (def ratio (or (data "trigger_ratio") 0.8))
  (def share-of (and window (pos? window) (/ total window)))
  (def tone (cond (nil? share-of) :muted (>= share-of ratio) :danger (>= share-of 0.75) :warn :context-prompt))
  (def session (get-in model [:state :session-usage]))
  (def cached (and session (session :cached)))
  # Fresh is all the input the cache did not answer: what it wrote too.
  (def writes (and session (session :cache-write)))
  (def input (and session (+ (or (session :input) 0) (or writes 0))))
  # The session's cost first: a narrow panel drops the cache's figures
  # from the end before it.
  (def bill (filter identity
                    [(when (and session (session :cost-known))
                       (string (format/usd-text (or (session :cost) 0)) " this session"))
                     (when (and cached (pos? cached))
                       (string "cache hit " (format/format-cache-hit-percent input cached)
                               " · read " (format/format-token-count cached) " · fresh " (format/format-token-count input)))]))
  (def rounds (or (data "rounds") 0))
  (def evictions (or (data "evictions") 0))
  (def columns (dec (or room (- (or (model :term-width) 80) 15))))
  (def gauge-width (min 56 (max 8 columns)))
  (def t (or (model :target) {}))
  (def about (filter |(and $ (not= "" $)) [(and (t "effort") (not= "off" (t "effort")) (string "thinking " (t "effort")))
                                          (and window (string (format/format-token-count window) " window"))]))
  @[;(if (or (t "provider") (t "model"))
       # Too wide for the row, the provider goes, then the word before it:
       # the version, at the name's end, is never cut for them.
       [(let [named (string/join (filter identity [(t "provider") (t "model")]) "/")
              model (or (t "model") named)
              [lead name] (or (find |(<= (text/display-width (string ;$)) columns) [["Model " named] ["Model " model]])
                              ["" model])]
          [;(if (empty? lead) [] [(seg :text lead :tone :muted)])
           (seg :text name :bold true)
           (seg :text (string/join ["" ;about] " · ") :tone :muted)])]
       [])
    [(seg :text (string (if (data "estimated") "~" "") (format/format-token-count total)
                        (if window (string " / " (format/format-token-count window)) "") " tokens") :bold true)
     (seg :text (if window (string " · " (share total data) " used") " · window unknown") :tone :muted)]
    ;(if window
       # Any use at all fills a cell, as the footer's gauge does.
       [(seq [[t part] :in (progress/gauge (if (pos? total) (max share-of (/ 1 gauge-width)) share-of) gauge-width :tick ratio)]
          (seg :text t :tone (if (= part :used) tone :muted) :dim (= part :rest)))]
       [])
    # The window's line: the model is named on the line above it.
    # The facts by worth, as a narrow panel drops them from the end: where
    # eviction starts and how far off it is (before the line's `, down to'
    # clause and its other facts), then the window's grade ("learned
    # window"), which the server says first.  An unknown window is said on
    # the tokens' line, not here again.
    (let [line (or (data "window_line") (data "summary") "")
          parts (filter |(or window (not= "window unknown" $)) (string/split " · " line))
          [grade facts] (if (and (> (length parts) 1) (not (peg/match '(to :d) (first parts))))
                          [(first parts) (array/slice parts 1)] [nil parts])
          at (or (find-index |(string/find ", " $) facts) (length facts))
          [head & clauses] (string/split ", " (get facts at ""))
          lead (string/join (filter |(not (empty? $)) [;(array/slice facts 0 at) head]) " · ")
          rest [;clauses ;(array/slice facts (min (length facts) (inc at)))]
          to-go (when (and window (< total (* window ratio)))
                  (string (format/format-token-count (math/floor (- (* window ratio) total))) " to go"))
          tone (keyword (data "summary_tone"))]
      [(seg :text lead :tone tone)
       ;(if to-go [(seg :text (string " · " to-go) :tone :muted)] [])
       ;(if (empty? rest) [] [(seg :text (string " · " (string/join rest " · ")) :tone tone)])
       ;(if grade [(seg :text (string " · " grade) :tone :muted)] [])])
    ;(if (empty? bill) [] [[(seg :text (string/join bill " · ") :tone :muted)]])
    ;(if (pos? evictions)
       [[(seg :text (string (util/plural evictions "eviction")
                            # A fork not yet sent has no round of its own to
                            # count, and /context time none to show.
                            (if (pos? rounds) (string " over " (util/plural rounds "round")
                                                      " · /context time traces them") "")) :tone :muted)]]
       [])])

(defn- context-call [model args then]
  # The gateway stores a fork not yet sent once /context is asked in it
  # (the turns it carries are then its own to evict): a named one is kept.
  (m/keep-unsent-fork model :named-only)
  (api-call model "POST" "/api/gateway/slash" {"line" (string "/context" (if (empty? args) "" (string " " args)))
                                               "session_id" (m/session-id model)}
            then))

(defn note-context-estimate
  "Hold /context's count (DATA, its answer) as the window's occupancy till
  the next round measures it: the header and footer then read as /context
  does after an /evict or a head move (the measured count :stale), or
  while no round has measured one (the window /context names held too), or
  when something was logged since the round that did.  A fresh measured
  count stays: it is no estimate."
  [model data]
  (def total (and (dictionary? data) (data "total")))
  (def state (model :state))
  (def usage (state :context-usage))
  (when (and (number? total) (or (nil? usage) (usage :stale) (usage :estimate) (data "estimated")))
    # The window it is a share of, for a session no round has named the
    # model of (one opened with no turn on its head).
    (put state :context-usage (merge (or usage @{}) @{:estimate total :estimate-window (data "window")}))))

(defn refresh-context-estimate
  "Ask /context's count now and hold it (note-context-estimate)."
  [model]
  # Not in a fork not yet sent: asking would store it unasked.  It holds
  # its parent's turns, so the count its parent held when forked is its own.
  (if (m/unsent-fork? model)
    (when-let [n (get (model :standby-fork) :context-estimate)]
      (note-context-estimate model {"total" n}))
    (context-call model "" (fn [model v] (when (dictionary? v) (note-context-estimate model (v "context")))))))

(defn evicted
  "An /evict that answered V: said, and the occupancy shown re-counted."
  [model v]
  (def n (v "evicted_turn_count"))
  (composer/say-late model (string "Evicted " (util/plural n "turn") " from the context"))
  # The newest round counted the evicted turns.
  (when-let [u (get-in model [:state :context-usage])] (put u :stale true))
  (refresh-context-estimate model))

(var open-context nil)

(defn history-rows
  "The history view's rows: each retained turn by its prompt and size, in
  the order the turns end; the selected row says what evicting through it
  frees and the history it leaves (Enter does it), the newest and a
  running turn why they stay."
  [data]
  (def units (data "units"))
  (def cap (let [i (find-index |($ "terminal") (reverse units))] (if i (- (length units) i) 0)))
  (def limit (min (dec (length units)) cap))
  # What evicting leaves of the history, the figure the view's title shows.
  (def history (or (get (find |(= "history" ($ "key")) (or (data "parts") [])) "tokens")
                   (sum (map |($ "tokens") units))))
  # The counts line up at their right, as wide as the widest of them: a
  # wider pad only takes columns the label and the freed figure need.
  (def counts (map |(format/format-token-count ($ "tokens")) units))
  (def pad (string "%" (max 0 ;(map length counts)) "s"))
  (var freed 0)
  (seq [[i u] :pairs units]
    (+= freed (u "tokens"))
    (def evictable (< i limit))
    (row :key (string "t" (u "number"))
         :label (or (util/first-line (string/trim (or (u "prompt") ""))) "(no prompt in the window)")
         :detail (string/format pad (counts i))
         # Two parts, the history left after going first where the row is narrow.
         :suffix (cond (not evictable) (if (u "terminal") "  · kept: newest" "  · kept: running")
                       (string "  −" (format/format-token-count freed) "  → " (format/format-token-count (max 0 (- history freed)))))
         :value (when evictable (u "turn_id")))))

(def- part-about
  {"prompt" "sent with every request; no eviction reaches it"
   "tools" "each tool's schema, sent with every request; /cells unloads a cell's tools"
   "history" "the conversation; the oldest turns leave first at the eviction line"})

(def- part-about-short
  "part-about in the one row a short, narrow window has for it."
  {"prompt" "no eviction reaches it"
   "tools" "/cells unloads them"
   "history" "oldest turns go first"})

(defn- part-about-rows
  "Part KEY's line in ROOM columns: whole, or its short form where it wraps
  past the rows MODEL's window spares over the list: cut there, no key
  would show the rest (PgUp and PgDn page the list)."
  [model key room]
  (def whole (text/wrap (part-about key) room))
  # The rows but the title, two of the list, the keys and the frame's own.
  (def spared (max 1 (- (model :term-height) 7 (if (model :turn-in-flight) 1 0))))
  (map |[(seg :text $ :tone :muted)]
       (if (> (length whole) spared) (text/wrap (part-about-short key) room) whole)))

(defn- context-left-back
  "A /context page's Left: back as its Esc goes."
  [model d code]
  (when (= code :left) (dialog/dismiss-dialog model (d :on-cancel)) true))

(defn open-context-part
  "/context KEY: the part's items, largest first, two of one size by name
  -- history's turns oldest first, where Enter evicts through one; Esc goes
  back (to BACK, the /context list it was opened from, at once; else
  /context read again)."
  [model data key &opt back]
  (def part (find |(= key ($ "key")) (data "parts")))
  (def sid (m/session-id model))
  (var back back)
  # Esc comes back to /context on this part's row.
  (put model :context-part key)
  (def rows (if (= key "history") (history-rows data)
              (seq [it :in (sort-by |[(- ($ "tokens")) (or ($ "text") "")] (array ;(part "items")))]
                (row :label (or (util/first-line (string/trim (or (it "text") ""))) "(empty)")
                     :detail (context-amount (it "tokens") data)
                     :detail-cols (context-cols (it "tokens") data)))))
  (var self nil)
  (set self (dialog/open-picker-dialog
    model (string "Context / " (part "label")) rows
    (when (= key "history")
      (fn [model through]
        # A kept turn evicts nothing: the list stays, and says why.
        (unless through
          (dialog/set-dialog model self)
          (show model "That turn stays: the newest is never evicted"))
        (when through
          (api-call model "POST" (string "/api/gateway/sessions/" sid "/evict") {"through" through}
                    (fn [model v] (if (v :error) (composer/say-late model (v :error) :error-p true)
                                    (do (set back nil) (evicted model v))))))
        nil))
    # The share goes before the count where the title row is narrow.
    :kind :context :context (string " " (format/format-token-count (part "tokens")) " · " (share (part "tokens") data))
    :summary-rows @[[(seg :text (part-about key) :tone :muted)]]
    :empty-label (if (= key "history") "No turns yet" "Nothing here")
    # Wrapped at the panel's room, not cut: its end says how to shrink the part.
    :on-width (fn [d panel]
                (def room (dialog/docked-panel-room panel))
                (put d :about-room room)
                (put d :summary-rows (part-about-rows model key room)))
    # Enter only on a turn it evicts through: the newest and a running
    # turn stay.  Narrow, Enter's words are cut short rather than left out:
    # Enter is what evicts.  (Its keys and Esc's as drawn: a chip pads each key.)
    :hint-for (fn [d] (cond (not (get (dialog/picker-highlighted-row d) :value)) "esc/← back  ↑↓ navigate"
                            (< (or (d :about-room) math/inf) (+ 4 (text/display-width "enter evict through  esc/← back")))
                            "enter evict  esc/← back  ↑↓ navigate"
                            "enter evict through  esc/← back  ↑↓ navigate"))
    # Left goes back as Esc does, as /help's and /settings' details pages do.
    :on-arrow context-left-back
    # Back at once to the list it came from, so a second Esc closes it; an
    # evict changed the figures, so the list is read again.
    :on-cancel (fn [model] (if back (do (put model :context-part nil) (dialog/set-dialog model back)) (open-context model ""))))))

(defn- context-time-lines
  "/context's over time LINES in ROOM columns: the rounds' bars (▇ then ·,
  20 cells) drawn narrower, all to one scale, to fit rather than be cut,
  an eviction's words after its bar going first (`◆' kept); any other line
  as it is."
  [lines room]
  (def bars (map |(peg/match ~(* (<- (to "▇")) (<- (some "▇")) (<- (any "·")) (<- (any 1)) -1) $) lines))
  (defn width [s] (theme/text-display-width s))
  (def tail-of (fn [[head full empty tail]]
                 (if (or (empty? tail) (<= (+ (width head) (width full) (width empty) (width tail)) room)) tail "  ◆")))
  (def w (min ;(seq [b :in bars :when b]
                 (def [head full empty] b)
                 (max 1 (min (+ (width full) (width empty)) (- room (width head) (width (tail-of b))))))
              math/inf))
  (seq [[l b] :in (map tuple lines bars)]
    (if-let [[head full empty] b]
      (let [bar (+ (width full) (width empty))
            n (max 1 (min w (math/round (* (width full) (/ w bar)))))]
        (string head (string/repeat "▇" n) (string/repeat "·" (- w n)) (tail-of b)))
      l)))

(defn- fill-late
  "Bring D, a dialog opened before its read was answered, up to ROWS --
  none, and EMPTY said in their place, when it failed or there is nothing."
  [d rows empty]
  (put d :rows rows)
  (put d :empty-label empty)
  (dialog/forget-visible-memo d))

(defn- open-context-time
  "/context's over time, a step of its own: each round's line, Esc back to
  /context on its row (rather than a line left in the composer).  V is its
  answer; with none it opens at once and reads its own."
  [model v &opt back]
  (put model :context-part :time)
  (var lines [])
  (def d (dialog/open-picker-dialog
    model "Context / over time" [] nil
    :kind :context :empty-label "Reading…"
    # Each bar as wide as the panel leaves it: a resize draws it again.
    :on-width (fn [d panel]
                (def room (- (dialog/docked-panel-room panel true) 2))
                (unless (= room (d :bar-room))
                  (put d :bar-room room)
                  (put d :rows (seq [l :in (context-time-lines lines room)] (row :label l)))
                  (dialog/forget-visible-memo d)))
    :hint "esc/← back  ↑↓ scroll"
    :on-arrow context-left-back
    :on-cancel (fn [model] (if back (do (put model :context-part nil) (dialog/set-dialog model back)) (open-context model "")))))
  (defn take [v read]
    (def text (string/trimr (string (or (v "text") ""))))
    (set lines (if (or (v :error) (empty? text)) [] (string/split "\n" text)))
    (put d :bar-room nil)
    (if (v :error) (dialog/read-failed d "Could not read the rounds" (v :error) read)
      (fill-late d (seq [l :in lines] (row :label l)) "No rounds yet")))
  (defn read [model]
    (put d :refresh nil)
    (context-call model "time" (fn [model v] (take v read))))
  (if v (take v read) (read model)))

(defn- open-context-list
  "/context's list, open at once and filled when its read is answered:
  closed before that, it stays closed."
  [model]
  (def left (model :context-part))
  (put model :context-part nil)
  (var cur nil)
  (var ctx nil)
  (defn nothing-there? [value] (or (nil? cur) (opens-nothing? cur value)))
  (set ctx (dialog/open-picker-dialog
    model "Context" []
    (fn [model key]
      (cond (= key :time) (do (open-context-time model nil ctx) nil)
            (= key :free) nil
            # History with no turns: nothing to open, said in place.
            (opens-nothing? cur key) "No turns yet"
            (do (open-context-part model cur key ctx) nil)))
    :kind :context :empty-label "Reading…"
    # A window too short for the figures pages them with PgUp/PgDn;
    # the arrows walk the parts.
    :summary-scrolls true
    # The gauge as wide as the panel gives it: a resize builds it again.
    :on-width (fn [d panel]
                (def room (dialog/docked-panel-room panel))
                (unless (= room (d :gauge-room))
                  (put d :gauge-room room)
                  (when cur (put d :summary-rows (context-summary-rows model cur room)))))
    # The free row, and history with no turns, open nothing: Enter keeps
    # the list there, and is offered only on a row it opens.
    :enter-keeps true
    :hint "enter open  esc close  ↑↓ navigate"
    :hint-for (fn [d] (if (nothing-there? (get (dialog/picker-highlighted-row d) :value))
                        "esc close  ↑↓ navigate" "enter open  esc close  ↑↓ navigate"))))
  (defn take [model v]
    (def data (and (dictionary? v) (v "context")))
    # What it counts, the header and footer read too.
    (when data (note-context-estimate model data))
    (def open (= ctx (dialog/current model)))
    (cond
      data (let [keep (if cur (get (dialog/picker-highlighted-row ctx) :value) left)
                 rows (context-rows data)]
             (set cur data)
             (put ctx :summary (data "summary"))
             (put ctx :summary-tone (keyword (data "summary_tone")))
             (put ctx :summary-rows (context-summary-rows model data (ctx :gauge-room)))
             (put ctx :selection (or (find-index |(= keep ($ :value)) rows) (ctx :selection)))
             (fill-late ctx rows "Reading…"))
      # Figures read before stay as they were.
      cur nil
      (v :error) (dialog/read-failed ctx "Could not read the context" (v :error) (ctx :refresh))
      open (do (dialog/set-dialog model nil)
             (show model (v "text") :title "/context"))))
  (defn ask [model] (context-call model "" take))
  # A turn that ends while it is open reads the figures again, in place:
  # the header and the footer move on, and so does it.
  (put ctx :refresh ask)
  (ask model))

(set open-context
     # BACK, the dialog it was opened from (/evict's), is where a part's Esc goes;
     # TYPED, the /context line as typed, is put back when no part has its name.
     (fn [model args &opt back typed]
       (if (empty? args) (open-context-list model)
         # Only the answer says which part, if any, ARGS names.
         (do
           (composer/show-work model :context "Reading the context…")
           (context-call
             model args
             (fn [model v]
               (composer/show-work model :context)
               (def data (and (dictionary? v) (v "context")))
               (def line (or typed (string "/context " args)))
               # Over another dialog, or a draft typed since, no step opens.
               (defn opening [f]
                 (if (composer/unoccupied? model) (f)
                   (composer/say-late model (string "The context is read: " line " opens it"))))
               (cond
                 (v :error) (show model (v :error) :error-p true)
                 (and data (v "part")) (opening |(open-context-part model data (v "part") back))
                 # `time' (or `over time') opens the step its row opens.
                 (v "over_time") (opening |(open-context-time model v back))
                 # A part by no name: said as a refusal, the line back to fix.
                 (string/has-prefix? "context: no part" (or (v "text") ""))
                 (composer/refuse-line model line
                                      (verbs/no-such-text "part" args "/context takes prompt, tools, history or time" :near (v "near")))
                 # A part named, then words it does not take: said as the answer words it.
                 (v "refused") (composer/refuse-line model line (v "text"))
                 (show model (v "text") :title (string "/context " args)))))))))

# ------------------------------------------------------------------- /btw
# A side question in a docked pane over the composer: the organism answers
# it on the auxiliary model over the session's recent turns (POST
# /api/gateway/btw), nothing written to the session but the call's spend.
# The pane's search row is the follow-up line, so its rows never filter;
# Enter on a typed line asks again with the thread so far as context.

(defn- btw-waiting-lines
  "What pending exchange X waits for, in lines at WIDTH: how long it has
  thought, or the retry its provider's failure led to and what it said."
  [x width]
  (def now (os/clock :monotonic))
  (def [head source reason] (if (x :retry) (ig/retry-status-text (x :retry) now) ["thinking…"]))
  [;(text/wrap (string/join (filter truthy? [head source (when (x :since) (util/duration-text (math/floor (- now (x :since)))))]) " · ") width)
   ;(if reason (text/wrap (util/one-line reason) width) [])])

(defn btw-rows
  "THREAD's exchanges ({\"question\" \"answer\" :pending :error} each) as the
  pane's body rows at WIDTH: the question wrapped, then its answer as the
  transcript draws Markdown, a blank between exchanges."
  [thread width]
  (def out @[])
  (defn push [segs] (array/push out (row :paint (fn [_ _] [[(seg :text " ") ;segs] nil]))))
  (eachp [i x] thread
    (when (pos? i) (push []))
    # The question wraps as the answer does, its rows past the first
    # under its words, not under the ›.
    (eachp [j l] (text/wrap (util/one-line (x "question")) (max 1 (- width 2)))
      (push [(seg :text (if (zero? j) "› " "  ") :tone :muted) (seg :text l :tone :foreground :bold true)]))
    (cond
      (x :pending) (each l (btw-waiting-lines x width) (push [(seg :text l :tone :muted)]))
      (x :error) (each l (composer/status-text-lines (format/http-said (x :error)) width) (push [(seg :text l :tone :danger)]))
      (util/blank? (x "answer"))
      (each l (text/wrap (string format/empty-reply-text ": ask again") width) (push [(seg :text l :tone :muted)]))
      (each line (md/markdown-llines (string/trim (string (x "answer"))) :width width)
        (def frags (lay/lline-fragments line width))
        (if (empty? frags) (push [])
          (each [s e] frags (push (lay/fragment-segs line s e)))))))
  out)

(def btw-history-count "How many earlier exchanges a /btw follow-up sends back." 4)

(defn- btw-wrap-width
  "The columns /btw's text wraps at in a panel WIDTH wide: the lane its rows
  paint in (the scrollbar's column kept), less the lead space."
  [width]
  (max 1 (dec (dialog/docked-panel-room width true))))

(defn- btw-show-newest
  "D's rows drawn from THREAD again at WIDTH, its newest question selected
  and at the window's top -- or the window at the end, when the rest is
  shorter."
  [d thread width]
  (put d :btw-width width)
  (put d :rows (btw-rows thread width))
  (dialog/forget-visible-memo d)
  (def at (if (one? (length thread)) 0 (inc (length (btw-rows (array/slice thread 0 -2) width)))))
  (put d :selection at)
  (put d :view-offset at))

(defn btw-command
  "The command TEXT names when it is a command line (`/tree', `/resume
  NAME') rather than a question, lower case as typed; else nil.  /btw
  never sends one to the model: it would only answer, paid, that it runs
  no commands.  A path, or a slash later in the text, is a question."
  [text]
  (when-let [[name _ typed] (slash/parse-slash-input text)]
    (when (slash/known-name? name) (string/ascii-lower typed))))

(defn open-btw
  "/btw QUESTION: the pane, its answer pending while the organism is asked,
  THREAD (the earlier exchanges, answered) above it.  The call runs on its
  own fiber organism-side, so the lane's cancel and answers are not held
  behind it, and waits as long as a slow model takes."
  [model question &opt thread]
  (def x @{"question" question :pending true :since (os/clock :monotonic)})
  (def thread (array ;(or thread []) x))
  (def width (btw-wrap-width (or (model :term-width) 80)))
  (def waits "The answer is still coming: Enter sends this once it is here")
  (var d nil)
  (set d (dialog/open-picker-dialog
           model "/btw" (btw-rows thread width)
           (fn [model _]
             (def text (string/trim (d :search)))
             (def command (btw-command text))
             (cond
               (empty? text) (dialog/set-dialog model d)
               ((last thread) :pending)
               (do (dialog/set-dialog model d)
                 (composer/show-status model waits :about d))
               # A command typed as a follow-up: the pane left closed and the
               # line put back in the composer to run, as after /btw COMMAND.
               command
               (composer/refuse-line model text (string "/" command " is a command, not a question: Enter runs it"))
               (do (history/note-submitted-prompt model (string "/btw " text))
                 (open-btw model text (filter |(not ($ :error)) thread))))
             nil)
           :kind :btw :searchable true :search-placeholder "Ask a follow-up…"
           :search-max verbs/btw-question-cap
           :footer-hints (fn [_] [;(if ((last thread) :pending) [] [["enter" "follow up"]]) ["esc" "close"]])
           :on-search (fn [d text] (dialog/picker-rows-filtered-for d text))
           # The thread wraps at the width the pane paints at: a resize re-wraps it.
           :on-width (fn [d panel]
                       (def w (btw-wrap-width panel))
                       (unless (= w (d :btw-width)) (btw-show-newest d thread w)))))
  (btw-show-newest d thread width)
  (def ask (util/random-id "ask-" 8))
  (put d :ask ask)
  (put d :on-retry (fn [retry] (put x :retry retry)))
  # The wait counted in place, whatever row the pane was scrolled to.
  (var shown nil)
  (put d :on-tick (fn [_ d]
                    (def lines (when (x :pending) (btw-waiting-lines x (d :btw-width))))
                    (when (and lines (not (deep= lines shown)))
                      (set shown lines)
                      (put d :rows (btw-rows thread (d :btw-width)))
                      (dialog/forget-visible-memo d)
                      true)))
  (def earlier (array/slice thread 0 -2))
  # The gateway stores a fork not yet sent once /btw is asked in it (the
  # side call's spend is written there): a named one is kept.
  (m/keep-unsent-fork model :named-only)
  (api-call model "POST" "/api/gateway/btw"
            {"session_id" (m/session-id model) "question" question "ask" ask
             "history" (seq [x :in (array/slice earlier (max 0 (- (length earlier) btw-history-count)))]
                         {"question" (x "question") "answer" (x "answer")})}
            (fn [model v]
              (put x :pending nil)
              (if (v :error) (put x :error (v :error)) (put x "answer" (or (v "text") "")))
              # Not answered: its words are in the field again, Enter asks them.
              (when (and (x :error) (empty? (d :search)))
                (put d :search (util/one-line question))
                (dialog/picker-rows-filtered-for d (d :search)))
              (when-let [now (gw/back-now (x :error))]
                (put d :refresh (fn [_] (put x :error now) (btw-show-newest d thread (d :btw-width)))))
              (when (= waits (get (model :composer-status) :text)) (composer/show-status model nil))
              (btw-show-newest d thread (d :btw-width)))
            :seconds 300)
  d)

# ---------------------------------------------------------------- /doctor

(defn doctor-rows
  "The doctor's FACTS (label, detail, tone, remedy) as its report's rows:
  what needs doing first, each marked ✗ in its tone with its remedy after
  it, then the checks that passed, marked ✓; the labels a column, a long
  detail wrapped under its own."
  [facts]
  (defn tone-of [f] (case (get f "tone" "ok") "ok" nil "warn" :warn :danger))
  (def problems (filter tone-of facts))
  (seq [f :in [;problems ;(filter |(not (tone-of $)) facts)]
        :let [tone (tone-of f)]]
    (row :key (string (f "label")) :wrap true :tone tone
         :label (string (f "detail") (if (and tone (f "remedy")) (string " — " (f "remedy")) ""))
         :mark (if tone "✗" "✓") :mark-tone (or tone :success))))

(defn run-doctor
  "/doctor: its report opens at once and fills when the gateway has looked:
  what needs doing first, marked.  A look that failed is asked again once
  the gateway is back."
  [model]
  (def d (dialog/open-picker-dialog model "Doctor" [] nil
                                    :kind :doctor :searchable true :hint "esc close"
                                    :search-placeholder "Type to search checks…"
                                    :empty-label "Looking…"))
  (defn look [model]
    (put d :refresh nil)
    (api-call model "POST" "/api/gateway/doctor" {}
              (fn [model v]
                (if (v :error) (dialog/read-failed d "Could not look" (v :error) look)
                  (fill-late d (doctor-rows (or (v "facts") [])) "Nothing to report")))))
  (look model))

# ---------------------------------------------------------------- /backup

(defn- size-of [text] (let [i (string/find " · " (or text ""))] (when i (string/slice text (+ i (length " · "))))))
(defn- name-of [text] (let [i (string/find " · " (or text ""))] (if i (string/slice text 0 i) text)))

(defn backup-done-text
  "What /backup says once its job FOLDER/... is done: where it went, its
  size, what it left out, and that it holds this home's keys."
  [listing]
  (def job (listing "job"))
  (def folder (string/trimr (or (listing "folder") "") "/"))
  # The path whole on a line of its own, from ~ when it is under the
  # account's home: the status wraps it between its folders, and a status
  # cut to the composer's rows reads whole on a click.
  (def path (string folder "/" (name-of (job "text"))))
  # The backup is the one the job names; what it left out is in its note.
  (def left (or (get (find |(= ($ "name") (name-of (job "text"))) (or (listing "backups") [])) "left_out") []))
  (string "Backed up" (if-let [s (size-of (job "text"))] (string " (" s ")") "")
          "; it " (if (empty? left) "" (string "leaves out " (util/and-list left) ", and "))
          "holds this home's keys, so keep it where you keep passwords:\n"
          (util/home-abbreviated path)))

(var backup-poll-seconds "How often /backup reads the job while it runs." 0.5)

(defn run-backup
  "/backup: start a backup of this home on the organism (POST
  /api/gateway/backups) and say where it went once its job is done."
  [model]
  (show model "Backing up this home…")
  (defn failed [model why] (composer/say-late model (string "Could not back up this home: " why) :error-p true))
  # :backing-up, while the job runs: a quit asks first (exit-guard).
  (defn watch [model]
    (put model :backing-up true)
    (api-call model "GET" "/api/gateway/backups" nil
              (fn [model v]
                (def job (and (dictionary? v) (v "job")))
                (put model :backing-up (= "running" (and job (job "state"))))
                (cond
                  (v :error) (failed model (v :error))
                  (model :backing-up)
                  (dialog/off-loop model (fn [] (ev/sleep backup-poll-seconds)) (fn [model _] (watch model)))
                  (= "failed" (and job (job "state"))) (failed model (job "error"))
                  job (composer/say-late model (backup-done-text v))
                  (failed model "the organism answered no job")))))
  (api-call model "POST" "/api/gateway/backups" {}
            (fn [model v]
              (if (v :error) (failed model (v :error))
                (watch model)))))

# --------------------------------------------------------------- /profile

(var relaunch-profile "The home a roster's Enter relaunches this shell in, once it quits." nil)

(defn- roster-detail
  "A home's state, then its description; its folder is the row's :path,
  said after them in the room they leave."
  [r]
  (string/join (filter |(not (empty? $))
                       [(if (r :pid) (string "serving pid " (r :pid) (if (r :port) (string " port " (r :port)) "")) "")
                        (if (r :sticky) "boots by default" "")
                        (or (r :description) "")])
               "  ·  "))

(def roster-acts
  "The roster's rows past the homes: [LABEL DETAIL VALUE], the gestures that
  make a home instead of entering one."
  [["New profile" "memory, skills and credentials shared; settings copied" :new]
   ["New empty profile" "nothing carried: the setup walk runs at its first launch" :new-blank]
   ["New fork" "your own cells and the layer copied too" :new-all]
   ["Bring a profile in" "from an archive an export wrote" :import]
   ["Install a distribution" "a home from a git repository" :install]])

(defn profile-roster-rows
  "One row per home, then the rows that make one; a home this shell runs in
  from outside the roster (NODECODE_HOME elsewhere) leads, marked current.
  A home's folder comes last, shortened from its middle where the row is
  narrow.  The gestures' details yield: the homes' names set the label
  column, and the gestures line up at their own (dialog's yielding section)."
  []
  (def homes (profiles/profiles))
  [;(if (find |($ :current) homes) []
      [(row :label (paths/profile-name) :mark "*" :mark-tone :accent :value :here
            :detail "running here · not listed" :path (string/trimr (paths/home) "/"))])
   ;(seq [r :in homes]
      (row :label (r :name) :mark (if (r :current) "*" " ") :mark-tone (if (r :current) :accent :muted)
           :detail (roster-detail r) :path (string/trimr (r :home) "/") :value (r :name)))
   ;(seq [[words detail value] :in roster-acts]
      (row :label words :mark "+" :mark-tone :accent :detail detail :detail-yields true :value value))])

(var open-profiles nil)

(defn- refusal-text [e] (string "profile: " (or (profiles/usage-refusal e) e)))

(defn- curly-quoted
  "TEXT's command-line quotes, \"word\" and `word', as the TUI says them: “word”."
  [text]
  # The word comes as %j writes it, a quote or a letter past ASCII escaped
  # (\\" \\xE2…): read back, it is the word as typed.
  (defn word [lit] (try (parse lit) ([_] (string/slice lit 1 -2))))
  (peg/replace-all ~(+ (<- (* "\"" (any (+ (* "\\" 1) (if-not "\"" 1))) "\"")) (* "`" (<- (to "'")) "'"))
                   (fn [_ w] (string "“" (if (string/has-prefix? "\"" w) (word w) w) "”")) text))

(defn profile-line-refusal
  "A refusal of /profile's words in the TUI's own form, each with its way
  forward, as verbs.janet words every slash command's: a verb's words too
  many or one wanting (`/profile: switch takes a NAME: /profile switch
  NAME'), a verb nobody has and where the verbs are listed, a profile not
  there and where they are listed -- not the command line's `Run \"…\"'.
  COMMAND is the command as typed (/profiles), /profile unless given;
  TYPED the verb word as typed, which names the verb when it is one of
  its spellings (`show' for list)."
  [e &opt command typed]
  (def command (or command "/profile"))
  (def v (when (dictionary? e) (verbs/find-verb (e :verb) profiles/profile-verbs)))
  # The verb as the user spelled it, in lower case: an alias stays the alias.
  (def said (if (and v typed (= (v :name) (get (verbs/find-verb (string/ascii-lower typed) profiles/profile-verbs) :name)))
              (string/ascii-lower typed) (get v :name)))
  (def t (string (or (profiles/usage-refusal e) e)))
  # The verb whose usage the command line points at, if it points at one.
  (def verb (get (peg/match ~(* (thru (* " Run \"" ,command " help ")) (<- (to "\""))) t) 0))
  (def t (curly-quoted (string/trim (peg/replace ~(* " Run \"" ,command " help" (any 1) -1) "" t))))
  (def no-verb (peg/match ~(* "no profile verb “" (<- (to "”")) "”." (? (* " Did you mean " (<- (to "?")) "?")) -1) t))
  (def no-profile (peg/match ~(* "no profile " (<- (some (if-not (set " ;") 1))) (? (* "; did you mean " (<- (to "?")) "?")) -1) t))
  (cond
    (and v (e :extra))
    (verbs/extra-words-text said (e :extra)
                            (string command " " said " takes " (if (empty? (v :arguments)) "nothing after it" (v :arguments)))
                            :command command)
    (and v (e :missing))
    (verbs/missing-word-text said (string "a " (e :missing)) (string command " " said " " (v :arguments)) :command command)
    no-verb
    (let [[word] no-verb
          # The verbs it begins, or its nearest spellings, as every command's
          # choice names them (`us' is no near miss of list).
          verb-near (get (verbs/resolve-choice word (profiles/profile-verb-names)) 1)]
      (if (= word typed)
        # The line's first word, where a home's name opens that home: the
        # homes it begins or nearly spells are named too, first.
        (let [names (profiles/profile-names)
              [home near] (verbs/resolve-choice word names)]
          (verbs/no-such-text "profile or verb" word (string command " lists the homes, " command " help the verbs")
                              :near [;(if home [home] (or near [])) ;(or verb-near [])]))
        (verbs/no-such-text "verb" word (string command " help lists them") :near verb-near)))
    no-profile
    (let [[name guess] no-profile]
      (verbs/no-such-text "profile" name (string command " lists them") :near (when guess [guess])))
    # The verb opens the line in lower case, as it is typed, after the
    # command; no full stop, as the TUI's other refusals end.
    verb (verbs/said-by command (string (string/trimr t ".") ": " command " help " verb " shows its usage"))
    (util/capitalized (string/trimr t "."))))

(defn- with-refusal
  "F's answer, or its refusal as the one line it is."
  [f]
  (try (f) ([e] (refusal-text e))))

(defn- shell-runs
  "How the shell says the profile NAME is run: its own verb, in this shell."
  [name]
  (string "/profile switch " name " runs it here"))

(defn- switch-here
  "Run NAME in this shell, now: app.janet starts the shell again in that
  home once the loop ends. A refusal answers as text and ends nothing;
  LINE, the /profile line as typed (COMMAND its command word), is put back
  with it."
  [model name &opt line command]
  (def [ok e] (try [true (profiles/switch-plan name (client/self))] ([e] [false e])))
  (if (not ok)
    (if line (composer/refuse-line model line (profile-line-refusal e command))
      (show model (refusal-text e) :error-p true))
    (do (set relaunch-profile name)
      (when-let [prog (model :program)] (program/send prog @{:type :quit-request}))
      (show model (string "Switching to " name ": this shell comes back in that home")))))

(defn- esc-stops
  "What Esc does to the work under way: a turn running is Esc's first."
  [model]
  (if (model :turn-in-flight) "Esc stops it after the turn" "Esc stops it"))

(defn- run-remote
  "Run WORDS, an install or an update, off the loop, for its git waits on a
  remote: `DOING WHAT · Esc stops it' stands as work under way, Esc (or
  Ctrl+C on an empty composer) ends git once no turn runs, and THEN gets (MODEL OK VALUE),
  VALUE the answer or the refusal raised.  One runs at a time: another is
  given back to THEN refused."
  [model words command doing what then]
  (if-let [work (model :under-way)]
    (then model false (string "still " (work :doing) ": " (esc-stops model) ", or run this once it is done"))
    (do
      (def work @{:doing (string (string/ascii-lower doing) " " what)})
      # Asked to end, not killed: git takes its half-made clone and locks with it.
      (defn end-git [] (when-let [proc (work :proc)] (ev/go (fn [] (util/kill-tree proc true)))))
      (put work :stop (fn [model]
                        (put work :stopped true)
                        (put model :under-way nil)
                        (composer/show-work model :under-way)
                        (end-git)
                        (composer/say-late model (fn [m] (composer/titled-status m (string "Stopped " (string/ascii-lower doing) " ") what "")))))
      (put model :under-way work)
      (composer/show-work model :under-way (fn [m] (composer/titled-status m (string doing " ") what (string " · " (esc-stops m)))))
      (dialog/off-loop
        model
        (fn [] (try [true (profiles/profile-command words :command command :runs shell-runs
                                                    :started (fn [proc] (put work :proc proc) (when (work :stopped) (end-git))))]
                 ([e] [false e])))
        (fn [model [ok v]]
          (unless (work :stopped)
            (put model :under-way nil)
            (composer/show-work model :under-way))
          # Stopped, its failure is no news; done before the stop reached it, its answer is.
          (when (or ok (not (work :stopped))) (then model ok v)))))))

(def- create-carries
  "What each kind of new home starts with, in the roster's words."
  {:settings "Memory, skills and credentials shared; settings copied"
   :blank "An empty home: the setup walk runs at its first launch"
   :all "A fork: your own cells and the layer, with its history, copied too"})

(def- create-labels
  "The field's label for each kind of new home: the roster row it was opened from."
  {:settings "New profile" :blank "New empty profile" :all "New fork"})

(defn- open-field
  "One field in the roster's pane under FIELD-LABEL: ENTER calls ACT with the
  text => the notice the roster comes back with; a refusal stays on the
  field with the words in it, said in the danger tone until the next edit
  puts the field's own line back; Esc goes back to the roster, seated on
  BACK, the row the field was opened from, SEARCH (the roster's query
  then) still typed, or, when BACK is a function, calls it with the model
  to reopen the page the field was opened from.  An empty field is refused with EMPTY, the words that
  ask for what goes in it, before ACT sees it.  INPUT-CONTEXT, the line
  under the field, may be a function of its text, said again as it is
  typed.  NARROW, SUBTITLE's words in the order a narrow panel wants them.
  PATH: what goes in it names a file, pasted as it is."
  [model context field-label subtitle act &named narrow empty input-context hint back search path]
  (def context-for (when (function? input-context) input-context))
  (def d (dialog/picker-dialog :title "Profiles" :kind :profiles :context context :subtitle subtitle
                               # A window too short for the subtitle pages it with PgUp/PgDn.
                               :subtitle-narrow narrow :summary-scrolls true
                               :input-label field-label :input "" :input-path path
                               :input-context (if context-for (context-for "") (or input-context ""))
                               :input-context-for context-for
                               :hint (or hint "enter go  esc back")))
  # An ACT that answers later (a clone) returns nil, and says so itself.
  (put d :on-input
       (fn [model text]
         (cond
           (nil? text) (if (function? back) (back model) (open-profiles model :seat back :search search))
           (empty? (string/trim text)) (do (dialog/dialog-input-refuse d empty) (dialog/set-dialog model d))
           (let [[ok v] (try [true (act model (string/trim text))] ([e] [false (profile-line-refusal e)]))]
             (cond (not ok) (do (dialog/dialog-input-refuse d v) (dialog/set-dialog model d))
                   v (open-profiles model :notice (v 1) :seat (v 0)))))))
  (dialog/set-dialog model d)
  nil)

(defn open-profile-create
  "The field that names a new home: CLONE what it carries (:settings,
  :blank or :all), FROM the profile it clones instead of this one; Esc
  goes back as open-field's BACK says, SEARCH still typed."
  [model &named clone from back search]
  (def clone (or clone :settings))
  # The rule alone: the name it is broken by stands in the field above it.
  (defn check [name] (when-let [rule (profiles/name-rule name)] (error rule)) (profiles/check-new-name name))
  (open-field model (if from (string " New from " from) " New") (create-labels clone)
              (string (create-carries clone) " — a name of a-z, 0-9, _ and -")
              (fn [model name]
                (check name)
                [name (string "Created " name " at "
                              (util/home-abbreviated (string/trimr (profiles/create-profile name :clone clone :from from) "/"))
                              " — enter takes this shell there")])
              # Where few rows show, the name rule is what the typing needs.
              :narrow (string "a-z, 0-9, _ and - · " (create-carries clone))
              # What it carries is the subtitle's, said once; the keys are the footer's.
              :empty "Type a name first"
              # The folder the name typed makes, <name> while none is; a name
              # Enter would refuse says why instead, as Enter would.
              :input-context (fn [text]
                               (def name (string/trim text))
                               (def refusal (unless (empty? name) (try (do (check name) nil) ([e] e))))
                               (if refusal
                                 (profile-line-refusal refusal)
                                 (string "enter makes " (util/home-abbreviated (paths/profiles-dir)) "/"
                                         (if (empty? name) "<name>" name) "/")))
              :hint "enter create  esc back" :back back :search search))

(defn profile-delete
  "The roster's Delete: refused homes say why at once; any other is asked
  first, then the roster comes back seated where it was, SEARCH, its query,
  still typed while the home it found is there."
  [model name &opt search]
  (def [ok e] (try [true (profiles/profile-command ["delete" name] :command "/profile")] ([e] [false e])))
  (cond
    ok (open-profiles model :notice e)
    (not (profiles/needs-yes? e)) (open-profiles model :seat name :search (when (profiles/resolve-profile name) search)
                                                 :notice (refusal-text e) :error-p true)
    (dialog/open-picker-dialog
      model "Delete profile"
      [(row :label "Cancel" :value :cancel) (row :label (string "Delete " name) :value :delete)]
      (fn [model answer]
        (if (= answer :delete)
          (let [[ok v] (try [true (do (profiles/delete-profile name) (string "Deleted " name))] ([e] [false (refusal-text e)]))]
            (open-profiles model :seat name :search (unless ok search) :notice v :error-p (not ok)))
          (open-profiles model :seat name :search search))
        nil)
      :kind :profiles :context (string " " name)
      # What goes with it first, for a short window to show, then its
      # folder: another home may go by the same name.
      :subtitle (string "Removes its store, layer and secrets, all of "
                        (util/home-abbreviated (string/trimr ((profiles/resolve-profile name) :home) "/")) ".")
      :summary-scrolls true
      :hint "enter select  esc cancel"
      :on-cancel (fn [model] (open-profiles model :seat name :search search)))))

(defn- confirm-switch
  "A switch to the home NAME, asked first as its Delete is, for it closes
  this shell.  Cancel or Esc calls BACK with the model, where it was asked
  from."
  [model name back]
  (dialog/open-picker-dialog
    model "Switch profile"
    [(row :label "Cancel" :value :cancel) (row :label (string "Run " name " here, now") :value :switch)]
    (fn [model answer]
      (if (= answer :switch) (switch-here model name) (back model))
      nil)
    :kind :profiles :context (string " " name)
    :subtitle "This shell closes and comes back in that home."
    :hint "enter select  esc cancel"
    :on-cancel back))

(defn profile-actions "What Right offers on the home R, as [label detail action]." [r]
  (filter identity
          [(when (not (r :current)) ["Run it here, now" "this shell comes back in that home" :switch])
           (case (profiles/boot-choice r)
             :unuse ["Stop booting it by default" "a launch that names no profile takes the default home" :unuse]
             :use ["Boot it by default" "from the next launch that names no profile" :use])
           ["Export its home…" "settings and cells, without its store and keys" :export]
           ["Export it whole…" "its keys and a copy of its store with it" :export-whole]
           ["New profile from it…" (if (r :current) "a clone of the home running here" "a clone of this home rather than the one running") :from]
           # A home that is a git checkout: a distribution `update' pulls.
           (when (and (r :home) (util/dir? (util/path-join (r :home) ".git")))
             ["Pull its distribution" "your edits ride on top" :update])
           (when (and (not (r :current)) (not= "default" (r :name)))
             ["Delete its whole home" "store, layer and secrets: asked first" :delete])]))

(defn- path-act
  "A field's ACT over the path typed in it, read as a slash command reads
  one (verbs/typed-path): F gets it, and gives the notice."
  [seat f]
  (fn [model text]
    (def [path why] (verbs/typed-path text))
    (when why (error why))
    [seat (f path)]))

(defn open-profile-actions
  "Right on the home NAME: what can be done to it, seated on the action
  SEAT when given; Esc goes back to the roster, seated on it, SEARCH, the
  roster's query, still typed.  A field it opens comes back here on Esc,
  seated on the action that opened it.  A home gone since (deleted from
  another shell) has none: the roster opens, and says so."
  [model name &named seat search]
  (if-let [r (profiles/resolve-profile name)]
    (do
      (defn done [model &opt notice error-p] (open-profiles model :seat name :search search :notice notice :error-p error-p))
      (defn back-to [action] (fn [model] (open-profile-actions model name :seat action :search search)))
      (def d (dialog/open-picker-dialog
        model "Profiles"
        (seq [[words detail action] :in (profile-actions r)] (row :label words :detail detail :value action))
        (fn [model action]
          (case action
            :switch (confirm-switch model name (back-to :switch))
            :use (done model (with-refusal |(profiles/profile-command ["use" name] :command "/profile")))
            :unuse (done model (with-refusal |(profiles/profile-command ["use" "default"] :command "/profile")))
            :export (open-field model (string " Export " name) "Archive path" "Where the tar.gz goes: a folder or a file"
                                (path-act name |(profiles/profile-command ["export" name $] :command "/profile" :base (m/shell-folder)))
                                :empty "Type where the archive goes first" :back (back-to :export) :path true)
            :export-whole (open-field model (string " Export " name " whole") "Archive path"
                                      "Its keys and store ride with it: keep it where you keep passwords"
                                      (path-act name |(profiles/profile-command ["export" name $ "--whole"] :command "/profile" :base (m/shell-folder)))
                                      :empty "Type where the archive goes first" :back (back-to :export-whole) :path true)
            :from (open-profile-create model :from name :back (back-to :from))
            :update (run-remote model ["update" name] "/profile" "Pulling" (string name "'s distribution")
                                (fn [model ok v]
                                  (def said (if ok v (refusal-text v)))
                                  (if (composer/unoccupied? model) (done model said (not ok))
                                    (composer/say-late model said :error-p (not ok)))))
            :delete (profile-delete model name search))
          nil)
        :kind :profiles :context (string " " name)
        :hint "enter select  esc/← back  ↑↓ navigate"
        :on-arrow (fn [model dialog code] (when (= code :left) (done model) true))
        :on-cancel done))
      (when seat (dialog/picker-reseat-selection d seat)))
    (open-profiles model :notice (string "No profile named " (verbs/curly name) " any more") :error-p true))
  nil)

(defn- install-typed
  "The Repository field's Enter on URL: the field closes while the clone
  runs.  Its answer brings the roster back, its refusal the field with the
  URL still in it; a shell busy with something else by then hears either as
  a status."
  [model url]
  (def field (dialog/current model))
  (dialog/set-dialog model nil)
  (run-remote model ["install" url] "/profile" "Cloning" url
              (fn [model ok v]
                (def said (if ok v (profile-line-refusal v)))
                (cond (not (composer/unoccupied? model)) (composer/say-late model said :error-p (not ok))
                      ok (open-profiles model :notice said)
                      (do (dialog/dialog-input-refuse field said)
                        (dialog/set-dialog model field)))))
  nil)

(defn- roster-act
  "The roster's row VALUE that is no home: its field, whose Esc comes back
  to the roster with SEARCH, its query, still typed."
  [model value search]
  (case value
    :new (open-profile-create model :back value :search search)
    :new-blank (open-profile-create model :clone :blank :back value :search search)
    :new-all (open-profile-create model :clone :all :back value :search search)
    :import (open-field model " Bring in" "Archive" "The tar.gz an export wrote: the profile is named as it says"
                        (path-act nil |(profiles/profile-command ["import" $] :command "/profile" :runs shell-runs :base (m/shell-folder)))
                        :empty "Paste the archive's path first" :back value :search search :path true)
    :install (open-field model " Install" "Repository" "A git repository laid out as a home, with a profile.jsonc naming it"
                         install-typed
                         :empty "Paste the repository's URL first" :back value :search search)))

(set open-profiles
     (fn [model &named seat notice error-p search]
       (var d nil)
       (set d (dialog/open-picker-dialog
                model "Profiles" (profile-roster-rows)
                (fn [model value]
                  (cond
                    # Nothing to switch to on the home running here, listed
                    # or not: the roster stays, seated on its row.
                    (or (= value :here) (and (string? value) (get (profiles/resolve-profile value) :current)))
                    (open-profiles model :seat value :search (d :search)
                                   :notice (string "Already running here: " (if (string? value) value (paths/profile-name))))
                    # A switch closes this shell: asked first.
                    (string? value) (confirm-switch model value (fn [model] (open-profiles model :seat value :search (d :search))))
                    (roster-act model value (d :search)))
                  nil)
                :kind :profiles :searchable true :context " Homes" :search (or search "")
                :search-placeholder "Type to search profiles…" :empty-label "No profiles"
                # → and Delete act on a home of its own: the row on it says them.
                # The default home is never deleted: its row offers no Delete.
                # The home running here (marked *, or :here from outside the
                # roster) has nothing for Enter to do and is never deleted, but
                # → opens what it can do.
                :hint-for (fn [dialog]
                            (def r (dialog/picker-highlighted-row dialog))
                            (def v (get r :value))
                            (cond (or (= :here v) (and (string? v) (= "*" (r :mark)))) "→ more  esc close  ↑↓ navigate"
                                  (= "default" v) "enter switch  → more  esc close  ↑↓ navigate"
                                  (string? v) "enter switch  → more  del/ctrl+x delete  esc close  ↑↓ navigate"
                                  "enter select  esc close  ↑↓ navigate"))))
       (put d :on-detail (fn [model v]
                           (cond (string? v) (open-profile-actions model v :search (d :search))
                                 (= :here v) (open-profile-actions model (paths/profile-name) :search (d :search))
                                 # The rows that are no home have nothing more: the roster stays.
                                 (dialog/back-to model d))
                           nil))
       (put d :on-delete (fn [model v] (when (string? v) (profile-delete model v (d :search))) nil))
       # The home running here from outside the roster is seated by its
       # name too, as its actions and fields come back to it.
       (when seat (dialog/picker-reseat-selection
                    d (if (and (= seat (paths/profile-name)) (not (find |(= seat ($ :value)) (d :rows)))) :here seat)))
       (when notice (show model notice :error-p error-p))
       nil))

(defn open-profile-verb-help
  "VERB's own help in a dialog titled `COMMAND help VERB': its usage line,
  what it does, the detail, each a paragraph wrapped to the panel.  Esc
  goes back to LIST, the verb list it was opened from, else closes."
  [model command verb &opt list]
  (def v (verbs/find-verb verb profiles/profile-verbs))
  (def paragraphs (string/split "\n\n" (string/trim (curly-quoted (verbs/verb-help-text v :command command)))))
  (when list (dialog/come-back-to model list))
  (dialog/open-picker-dialog
    model (string command " help " (v :name))
    (seq [[i p] :pairs paragraphs
          r :in [;(if (pos? i) [(row :label "")] []) (row :label (if (zero? i) (util/capitalized p) p) :wrap true)]]
      r)
    nil
    :on-cancel (when list (fn [model] (dialog/back-to model list)))
    :hint (if list "esc back  ↑↓ scroll" "esc close  ↑↓ scroll"))
  nil)

(defn open-profile-help
  "/profile help: the verbs as a list, each its name and the words it needs
  beside what it does; Enter opens its own help.  COMMAND is the command
  as typed."
  [model command]
  (var d nil)
  (set d (dialog/open-picker-dialog
           model (string command " help")
           (seq [v :in profiles/profile-verbs :when (not (v :internal))]
             # Its options are in its own help: the list's column stays narrow.
             (row :label (string/trim (peg/replace-all ~(* " [" (thru "]")) "" (verbs/verb-label v)))
                  :detail (v :summary) :value (v :name)))
           (fn [model verb] (open-profile-verb-help model command verb d) nil)
           :subtitle "A profile is a home of its own: its config, secrets, store, layer and gateway"
           :hint "enter its help  esc close  ↑↓ navigate"))
  nil)

(defn profile-command
  "/profile with ARGS: a home's name alone opens what it takes; `list'
  opens the roster, which lists every home, this shell's among them;
  `switch NAME' moves this shell; any other verb is profiles/profile-command's,
  a delete nobody said yes to asked as the roster's delete is.  LINE is
  the command as typed, put back on a refusal."
  [model args &opt line]
  # The command word as typed (/profiles), so what it says names that, in
  # lower case as its usage writes it (/Profile says /profile).
  (def command (string "/" (string/ascii-lower (or (when line (get (string/split " " (string/slice (string/trim line) 1)) 0)) "profile"))))
  # A quoted or backslashed word is one word, as a shell reads it.
  (def [words unclosed] (verbs/typed-words args command))
  (when unclosed (break (composer/refuse-line model (or line (string "/profile " args)) unclosed)))
  # A profile's name is lower case only, so a home named in another case
  # (`Default', `switch Work') is that home, as a verb is in any case.
  (defn home-word [i]
    (when-let [w (get words i)] (put words i (profiles/home-named w))))
  (unless (verbs/find-verb (string/ascii-lower (get words 0 "")) profiles/profile-verbs) (home-word 0))
  (when (= "switch" (string/ascii-lower (get words 0 ""))) (home-word 1))
  # A verb begun (`li', `del') is that verb, as every command's choice is
  # read (verbs/resolve-choice); a home's name is never read as one.
  (when-let [w (get words 0)
             _ (not (profiles/resolve-profile w))
             _ (not (verbs/find-verb (string/ascii-lower w) profiles/profile-verbs))
             verb (first (verbs/resolve-choice w (profiles/profile-verb-names)))]
    (put words 0 verb))
  # A verb's own help, asked any way: `help VERB', `VERB --help', `VERB ?'
  # or `--help VERB'.  Help words alone (`-h', `help -h', `?' as every
  # other command takes it) open the verb list.
  (defn help-flag? [w] (or (= "?" w) (verbs/help-flag? w)))
  (def lower (map string/ascii-lower words))
  (def asked (filter |(not (or (= "help" $) (help-flag? $))) lower))
  (def help-asked (or (= "help" (get lower 0)) (some help-flag? lower)))
  # The topic of `help del' is that verb begun, as the first word is.
  (def topic (get asked 0))
  (def help-of (when help-asked
                 (or (verbs/find-verb topic profiles/profile-verbs)
                     (when (and topic (not= topic (lower 0)))
                       (verbs/find-verb (first (verbs/resolve-choice topic (profiles/profile-verb-names))) profiles/profile-verbs)))))
  (cond
    # A verb or help is read first, though a home made before its word was
    # reserved is named so: `switch NAME' and the roster reach that home.
    (and (= 1 (length words)) (not (verbs/find-verb (lower 0) profiles/profile-verbs)) (profiles/resolve-profile (words 0)))
    (open-profile-actions model (words 0))
    (and (= 1 (length words)) (= "list" (get (verbs/find-verb (lower 0) profiles/profile-verbs) :name))) (open-profiles model)
    (and help-asked (empty? asked)) (open-profile-help model command)
    # A verb's help takes the verb alone: words past it are refused, as
    # `/profile list extra' is, said in the words typed (`use -h').  A flag
    # at the end, after the verb's own words (`use work -h'), is its help.
    (and help-of (> (length asked) 1) (not (verbs/help-flag? (last lower))))
    (let [verb-at (find-index |(not (or (= "help" $) (help-flag? $))) lower)
          lead? (fn [i] (or (= i verb-at) (= "help" (lower i)) (help-flag? (lower i))))
          lead (string/join (seq [i :range [0 (length words)] :when (lead? i)] (lower i)) " ")]
      (composer/refuse-line model (or line (string "/profile " args))
                            (verbs/extra-words-text lead (seq [i :range [0 (length words)] :unless (lead? i)] (words i))
                                                    (string command " " lead " takes nothing after it")
                                                    :command (string/slice command 1))))
    help-of (open-profile-verb-help model command (help-of :name))
    # A home's name, then words it does not take: refused for those words,
    # as `/profile list extra' is, not read as a verb nobody named.
    (and (profiles/resolve-profile (get words 0)) (not (verbs/find-verb (lower 0) profiles/profile-verbs)))
    (composer/refuse-line model (or line (string "/profile " args))
                          (verbs/extra-words-text (words 0) (array/slice words 1)
                                                  (string command " " (words 0) " takes nothing after it")
                                                  :command (string/slice command 1) :as-written true))
    (and (= "switch" (string/ascii-lower (get words 0 ""))) (= 2 (length words))) (switch-here model (words 1) (or line (string "/profile " args)) command)
    (let [answer (fn [model ok v]
                   # Wrapped as /export's answer is: an archive's path is read whole.
                   (cond ok (composer/say-late model v)
                         (profiles/needs-yes? v) (profile-delete model (v :name))
                         (composer/refuse-line model (or line (string "/profile " args)) (profile-line-refusal v command (get words 0)))))
          named (get words (if (= "--name" (get words 1)) 3 1))]
      (case (and named (lower 0))
        "install" (run-remote model words command "Cloning" named answer)
        "update" (run-remote model words command "Pulling" (string named "'s distribution") answer)
        (answer model ;(try [true (profiles/profile-command words :command command :runs shell-runs :base (m/shell-folder))] ([e] [false e])))))))

# ------------------------------------------------------------------- /web

(defn web-text
  "`nodecode web' for the organism on PORT: the page's link, opened where
  there is a display => [text error-p].  The link carries the operator
  token after its #, so it is shown here, live-only, never in the
  transcript.  Only its 404 says that the cell is not there: a gateway
  that does not answer is away."
  [port &opt open]
  (def token (client/operator-token))
  (def [status why] (if port (try (gw/fetch port "/web/") ([e] [nil e])) [nil "nodecode is not running for this home"]))
  (cond
    (nil? status) [why true]
    (= 404 status)
    [(if (util/dir? (util/path-join (paths/cells-dir) "web"))
       "the web cell is installed, and the nodecode running for this home has not loaded it: restart it (`nodecode gateway stop', then `nodecode'), then run this again"
       "the web cell is off: turn it on in /cells, then run this again")
     true]
    (not= 200 status) [(string "the gateway answered " status " for the page: run this again") true]
    (nil? token) ["this home has no operator token" true]
    (let [link (string "http://127.0.0.1:" port "/web/#t=" token)
          opened ((or open account/open-target) link)]
      [(string link "\n" (if opened "opened in your browser" "no display here: open the link in a browser on this machine")
               "; it carries the operator token, so keep it to yourself")
       false])))

(defn run-web "/web: the page's link, off the loop, said to run while the gateway is slow (tui/waiting)." [model]
  (def port (get-in model [:client :port]))
  (def line (or (model :typed-line) "/web"))
  (waiting/follow
    model line
    (fn [model r]
      (def [said error-p] (if-let [f (dialog/off-loop-failure r)] [(string "Could not read /web: " f) true] r))
      # The answer's words are the CLI's: a sentence here.
      (if error-p (composer/refuse-line model line said)
        (show model said :title "/web")))
    (fn [then] (dialog/off-loop model (fn [] (web-text port)) then))))

# ---------------------------------------------------------------- /import

(defn- import-plan-parts
  "The import's report TEXT at ROOM columns: a part, its rows, per line.  An
  item's rows hang under its words, past its `[kind]' (a summary's under its
  value, past `summary: '), a path broken between its folders.  The report's
  own path is one row, shortened from its middle: a wrap would break its
  file name.  So is the folder the import reads, on its `import: ' line,
  the words after it wrapping on; an item's source in that folder is
  named from it (`skills', not the folder's whole path again)."
  [text room]
  (def lines (string/split "\n" (string/trimr text)))
  (def home (when-let [[p] (some |(peg/match ~(* "import: " (<- (* (set "/~") (any (if-not " (dry run" 1))))) $) lines)]
              (string (string/trimr p "/") "/")))
  (defn in-home [l]
    (or (when home
          (some |(when-let [[lead rest] (peg/match ~(* (<- (* "  [" (thru "] ") (+ "would import " (* (some (if-not " " 1)) " "))))
                                                       ,$ (<- (some 1)) -1) l)]
                   (string lead rest))
                [(util/expand-home home) (util/home-abbreviated home)]))
        l))
  (seq [l :in (map in-home lines)]
    (def rows
      (if-let [[p] (peg/match ~(* "report: " (<- (some 1)) -1) l)]
        [(string "report: " (text/clip-path p (- room 8)))]
        (if-let [[p rest] (peg/match ~(* "import: " (<- (* (set "/~") (any (if-not " (dry run" 1)))) (<- (any 1)) -1) l)]
          (text/wrap (string "import: " (text/clip-path p (- room 8)) rest) room :hang 8)
        (let [lead (or (peg/match ~(+ (* (any " ") "[" (thru "] ") ($)) (* (some (range "az")) ": " ($))) l) [0])]
          (text/wrap l room :hang (min (first lead) (div room 2)) :soft true)))))
    (map |[(lay/seg :text $ :tone :muted)] rows)))

(defn- open-import-preview
  "The preview TEXT of the import REQUEST reads, NAMED as the operator
  knows its source, landing on Import."
  [model text named request]
  # A plan that lands nothing (an empty folder) offers no Import: only the
  # way out.
  (def landing (pos? (first (setup/summary-counts text))))
  (def d (dialog/open-picker-dialog
    model "Import"
    (if landing
      [(row :label "Import" :value true :detail "land it as planned") (row :label "Not now" :value false)]
      [(row :label "Close" :value false :detail "nothing here to bring over")])
    (fn [model yes]
      (when yes
        (show model (string "Bringing " (text/clip-path named (- (composer/status-width model) 15)) " over…"))
        (admin-call model "import" [request true]
                    (fn [model text error-p] (composer/say-late model text :error-p error-p :title "/import"))))
      nil)
    :kind :import :context (string " " named)
    # A plan taller than the window scrolls: what Import would land is read
    # before it lands.
    :summary-scrolls true
    # It lands keys, memory and skills: nothing until asked, so a stray
    # Enter brings nothing over.
    :selection (if landing 1 0)
    # Each line whole, wrapped to the panel again after a resize: a path cut
    # short says nothing of what would land.
    :on-width (fn [d panel]
                (def room (dialog/docked-panel-room panel))
                (unless (= room (d :plan-room))
                  (put d :plan-room room)
                  # The folder beside the title, shortened from
                  # its middle to the row: a narrow window keeps it.
                  (put d :context (string " " (text/clip-path named (max 8 (- room (length " Import  "))))))
                  (def parts (import-plan-parts text room))
                  (put d :summary-breaks (reduce |(array/push $0 (+ (last $0) (length $1))) @[0] parts))
                  (put d :summary-rows (array/concat @[] ;parts))))))
  ((d :on-width) d (max 8 (model :term-width))))

(defn import-preview
  "Read SOURCE's plan (NAMED as the operator knows it) off the loop, show it,
  and land it on Import; TYPED, the /import line as typed, a refusal puts
  back, and FIELD (the folder dialog it was typed in) opens again with the
  path kept and the refusal under it."
  [model source named &opt typed field]
  # A folder that is there is read, and named, as the folder it is: `..'
  # as ~/work/home, the same path whatever the server's working folder.  A
  # relative path is read from this session's folder, as /export's is.
  (def base (m/session-directory model))
  (def world (when (string? source) (worlds/find-world source)))
  (def real (when (and (string? source) (nil? world))
              (def p (util/resolve-path source base))
              (when (util/exists? p) (os/realpath p))))
  (def source (or real source))
  # Named as typed when typed whole (`/tmp', not macOS's `/private/tmp'); a
  # relative path or one with `.' or `..' steps is named as the folder it is.
  (def typed-whole (when real
                     (def p (util/expand-home (string/trim (string named))))
                     (when (and (util/absolute? p) (not (some |(index-of $ ["." ".."]) (string/split "/" p))))
                       (string/trimr p "/"))))
  # An agent is named by its label, as the /import list shows it, however
  # it was typed (`CLAUDE' reads as Claude Code).
  (def named (cond real (util/home-abbreviated (or (and (not (empty? (or typed-whole ""))) typed-whole) real))
                   world (world :label)
                   named))
  (def request {"source" source "base" base})
  # The admin calls answer in turn: a second read would wait behind the
  # first, its answer landing on whatever line stands then.
  (if-let [reading (model :import-reading)]
    (let [why (string "Still reading " reading ": run this /import once that one answers")]
      (cond typed (composer/refuse-line model typed why)
            field (do (dialog/dialog-input-refuse field why) (dialog/set-dialog model field))
            (show model why :error-p true)))
    (do
      (put model :import-reading named)
      (put model :import-ready nil)
      (composer/show-work model :import (fn [m] (string "Reading " (text/clip-path named (- (composer/status-width m) 9)) "…")))
      (admin-call model "import" [request false]
                  (fn [model text error-p]
                    (put model :import-reading nil)
                    # The answer takes the reading's status down.
                    (composer/show-work model :import)
                    (if error-p (let [width (composer/status-width model)
                                      # SAID at the most room in which its paths stand whole
                                      # within the status's two rows; past that they give
                                      # way, as little as fits, their leading ../ steps kept.
                                      fitted (fn [said]
                                               (var room (* 2 width))
                                               (while (and (> room 20) (> (length (composer/status-text-lines (said room) width)) 2))
                                                 (-= room 4))
                                               (said (max 20 room)))
                                      # The folder a bare OWNER/REPO was looked for in first.
                                      looked (get (peg/match ~(* "no folder at " (thru "” in ") (<- (to ", and "))) text) 0)
                                      # A clone's failure names the repository it read.
                                      repo (peg/match ~(* (<- (* "https://" (to " "))) (<- (* " could not be " (any 1))) -1) text)
                                      why (cond (some |(string/has-prefix? $ text) ["no home at " "cannot import "])
                                            # The reason after the path.
                                            (let [reason (if-let [at (string/find ": " text)] (string/slice text at) "")
                                                  q (get (peg/match ~(* (thru "did you mean ") (<- (to "? the words"))) reason) 0)
                                                  # Typed past a path that is there, only that
                                                  # path gives way: the words after it stay whole.
                                                  [at-path after] (let [n (util/home-abbreviated named)
                                                                        p (and q (util/home-abbreviated q))]
                                                                    (if (and p (string/has-prefix? p n))
                                                                      [p (string/slice n (length p))] [named ""]))
                                                  # The path as typed in quotes, as every refusal names a typed word:
                                                  # a path with spaces reads whole.
                                                  said (fn [room]
                                                         (def clip |(text/clip-path (util/home-abbreviated $) room))
                                                         (string (if (string/has-prefix? "no home at " text) "No agent home at " "Cannot import ")
                                                                 (verbs/curly (string (clip at-path) after))
                                                                 (if q (string/replace q (clip q) reason) reason)))]
                                              (fitted said))
                                            # The folder as the footer names it, where the line
                                            # would not fit its two rows with it whole.
                                            looked (fitted |(util/capitalized (string/replace looked (text/clip-path looked $) text)))
                                            # A home missing (`no Codex home here: looked
                                            # for ~/.codex/') is a sentence of its own.
                                            (string/has-prefix? "no " text) (util/capitalized text)
                                            # A reason that names the source itself (`URL names no
                                            # repository: …') is said once, not after it again; in
                                            # quotes, as every refusal names a typed word.
                                            (string/has-prefix? (string named " ") text)
                                            (string (verbs/curly named) (string/slice text (length named)))
                                            # So is the repository a github:OWNER/REPO reads.
                                            repo (string (verbs/curly (repo 0)) (repo 1))
                                            (string "Could not import " named ": " text))]
                                  (cond
                                    typed (composer/refuse-line model typed why)
                                    # The field says why (unless another dialog opened meanwhile).
                                    (and field (nil? (dialog/current model)))
                                    (do (dialog/dialog-input-refuse field why)
                                        (dialog/set-dialog model field))
                                    (show model why :error-p true)))
                      # A draft being typed, or another dialog, is not covered:
                      # its next Enter would answer the preview.
                      (if (composer/unoccupied? model)
                        (open-import-preview model text named request)
                        (do
                          (put model :import-ready (fn [model] (open-import-preview model text named request)))
                          (composer/show-status
                            model (fn [m] (def tail " is ready: /import opens it")
                                    (string "Preview of " (text/clip-path named (max 8 (- (composer/status-width m) (length "Preview of ") (length tail)))) tail))
                            :stays true)))))))))

(defn open-import
  "/import: the preview that came while a draft was typed, when one waits;
  else where to read from -- each coding agent's home found here, or a
  folder -- then the preview, then Import."
  [model]
  (when-let [open-ready (model :import-ready)]
    (put model :import-ready nil)
    (composer/show-status model nil)
    (break (open-ready model)))
  (def found (try (worlds/detect) ([_] @[])))
  (var agents nil)
  (set agents (dialog/open-picker-dialog
    model "Import"
    [;(seq [f :in found]
        (row :label (string "Bring over " ((f :world) :label)) :value [((f :world) :name) ((f :world) :label)]
             :detail (util/home-abbreviated (f :root))))
     (row :label "A folder…" :value :folder :detail "another harness's home at a path")]
    (fn [model v]
      (if (= v :folder)
        (let [d (dialog/picker-dialog :title "Import" :input-label "Folder" :input "" :input-path true
                                      :input-context "another coding agent's home, from this session's folder"
                                      :hint "enter read  esc back")]
          # Enter on an empty field asks for a folder, under the field (it
          # goes with the dialog); only Esc puts it away, back on the list
          # of agents, "A folder…" still highlighted: after a refusal too,
          # which seats the field again from outside its key.
          (put d :on-input (fn [model text]
                             (cond
                               (nil? text) (dialog/set-dialog model agents)
                               (util/blank? text) (dialog/dialog-input-refuse d "Type a folder first: another agent's home, ~/… or /…")
                               # Read as /import reads its path: quotes round it,
                               # or backslashed spaces, as a dropped folder pastes.
                               (let [[path why] (verbs/typed-path text)]
                                 (if why (dialog/dialog-input-refuse d (util/capitalized why))
                                   (do (dialog/set-dialog model nil)
                                     (import-preview model (util/resolve-path path (m/session-directory model)) path nil d)))))))
          (dialog/set-dialog model d))
        (import-preview model (v 0) (v 1)))
      nil)
    :kind :import :subtitle "Bring another coding agent's home into this one: preview first, then apply"
    :empty-label "No coding agent's home found here")))

# -------------------------------------------------------------------- /gc

(defn open-gc
  "/gc typed alone: show the counters, or restart the window."
  [model]
  (dialog/open-picker-dialog
    model "Collections"
    [(row :label "Show the counters" :value "show" :detail "collections, their cost and the stalls they caused")
     (row :label "Restart the window" :value "reset" :detail "count the stalls again from now")]
    (fn [model v] (show model (gc-report/gc-text v) :title (string "/gc " v) :wrap true) nil)
    :summary "What collecting garbage cost this shell, and the spans it stalled"))

# ------------------------------------------------------------------ /execs

(defn run-execs "/execs: the exec view, or a picker over the execs." [model]
  (when-let [notice (tui-execs/open-execs model)] (show model notice)))
