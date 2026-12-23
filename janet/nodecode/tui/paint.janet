# paint.janet -- the chrome: the live turn bar, the header's usage lane, the
# footer, the landing screen and its fact block, the composer status.
#
# SPDX-License-Identifier: MIT
#
# Port of the chrome halves of src/tui/paint.lisp (rendering, the live bar,
# the home screen and its mark), src/tui/frame.lisp (header-status-parts,
# bilateral-frame-row, footer-frame-row, session-display-title) and
# src/tui/fact-block.lisp (the landing screen's fact block).
#
# Built from the UI library's blocks (docs/ui.md): every chrome row is a
# ui/bar, the landing screen a ui/layout column of centred bars.
#
# The mark glows: a glint crosses it a beat after launch and again on a
# click (play-mark-glow), the frame clock repainting while it plays.
#
# Narrowed, each said: the background-process band (exec.lisp's live
# shells, which the Janet organism does not stream) is not drawn.

(import ./theme)
(import ../ui/text)
(import ../ui/layout)
(import ../ui/bar)
(import ../ui/progress)
(import ./format)
(import ./model :as m)
(import ./keys)
(import ./transcript/layout :as lay)
(import ./transcript/ingest :as ig)
(import ../paths)
(import ../util)
(import ../config)
(import ../provider)
(import ../side)
(import ../context)
(import ../organism)
(import ../generations)
(import ../cells)
(import ./account-meter)
(import ./connection)
(import ../term/program)

(def seg lay/seg)

(def- window-memo @{})
(defn context-window
  "The window of provider P's model MID, as its sources declare it
  (upstream's model-context-tokens: the variable, the operator's row, the
  listing, the catalog), nil when none knows it; read at most every 5
  seconds a model."
  [p mid]
  (when (and p mid)
    (def key [p mid])
    (def now (os/clock :monotonic))
    (def hit (window-memo key))
    (if (and hit (<= (- now (hit 0)) 5))
      (hit 1)
      (let [w (try ((provider/prior-window {"provider" p "model" mid}) 0) ([_] nil))]
        (put window-memo key [now w])
        w))))

(def context-eviction-trigger-ratio
  "The share of the window the organism evicts at (context.janet's)."
  context/eviction-trigger-ratio)

# ------------------------------------------------------------------ rows

(def clip-text-to-width "TEXT in at most MAX-WIDTH columns, an … at the cut (ui/text)." text/clip)

(defn chrome-bar
  "A chrome row for a WIDTH-column frame (ui/bar): LEFT segs from the gutter
  rail, the first of RIGHTS (alternative seg lists) that fits ending where
  the message boxes end, none when none fits."
  [left rights width &named id fill min-gap fallback-gap]
  (bar/node {:id id :left left :right rights :lead 3 :min-gap (or min-gap 2) :fill fill :fallback-gap (or fallback-gap (when min-gap 2))
             :trail (- width 2 (m/transcript-text-width width))}))

(defn chrome-left-room
  "The columns a chrome-bar's left lane has in a WIDTH-column frame."
  [width]
  (- (m/transcript-text-width width) 1))

(defn first-fitting
  "The first of ALTERNATIVES (seg lists) that fits ROOM columns, else the last."
  [alternatives room]
  (or (find |(<= (text/segs-width $) room) alternatives) (last alternatives)))

(defn format-occupancy-percent "Occupancy as a tenth-precision percent, half-up." [used window]
  (if (or (nil? window) (zero? window)) "100.0%"
    (let [tenths (min 9999 (math/floor (/ (+ (* used 1000) (math/floor (/ window 2))) window)))]
      (string (math/floor (/ tenths 10)) "." (% tenths 10) "%"))))

(defn context-occupancy
  "[used window estimated]: the tokens the window holds -- /context's count
  while one is held (after an /evict or a head move, :estimate), else what
  the newest round placed and the reply it wrote, which the next request
  carries too (as context-view counts them) -- and the window of the model
  the next request goes to, the one the footer names and /context measures
  by; no target read yet, the newest round's model's (else, held with
  /context's count, the window it named)."
  [model]
  (def usage (get-in model [:state :context-usage]))
  (def target (or (model :target) {}))
  (def estimate (get usage :estimate))
  [(or estimate (+ (ig/context-occupancy-tokens usage) (or (get usage :output) 0)))
   (or (if (target "model") (context-window (target "provider") (target "model"))
         (context-window (get usage :provider) (get usage :model)))
       (when estimate (get usage :estimate-window)))
   (truthy? estimate)])

(defn header-status-parts
  "The header's right lane as [text tone worth short] parts, nil before
  any usage: occupancy (warming near the eviction line), and the cache hit
  share and the session's cost in Standard or its ↑/↓ bill and cost in
  Developer.  WORTH orders what the lane keeps longest when it is short:
  occupancy, then the spend, then the input sent, then the output.  SHORT,
  when given, is the part's form for a lane too short for its whole text
  (↑ without its cache share)."
  [model]
  (def state (model :state))
  (def session (state :session-usage))
  (when session
    (def [used window estimated] (context-occupancy model))
    (def share (and window (pos? window) (/ used window)))
    (def past (and share (>= share context-eviction-trigger-ratio)))
    (def near (and share (>= share 0.75)))
    (def tone (cond past :danger near :warn :muted))
    (def {:input input :output output :cached cached :cache-write writes :reasoning reasoning :cost-known cost-known :cost cost} session)
    (def hit (and cached (pos? cached) (format/format-cache-hit-percent input cached writes)))
    (def parts
      (filter identity
            [(when (pos? used)
               # A count held from /context, not measured, wears its ~ as /context does.
               [(if window (string (if estimated "~" "") (format-occupancy-percent used window) "/" (format/format-token-count window))
                  (string "ctx " (if estimated "~" "") (format/format-token-count used))) tone 0])
             (when near [(if past "evicts next request"
                           (string "evicts at " (format/format-token-count (math/floor (* window context-eviction-trigger-ratio)))))
                         tone 1])
             ;(if (= :developer (model :tool-detail))
                # All the input sent, the cache's reads and writes with it: the
                # share beside it is of that whole.
                (let [sent (string "↑ " (format/format-token-count (ig/context-occupancy-tokens session)))]
                  [[(if hit (string sent " (cache " hit ")") sent) :muted 3 (when hit sent)]
                   [(string "↓ " (format/format-token-count (or output 0))
                            (if (and reasoning (pos? reasoning)) (string " (reasoning " (format/format-token-count reasoning) ")") "")) :muted 4]
                   (when cost-known [(format/usd-text (or cost 0)) :muted 2])])
                [(when hit [(string "cache " hit) :muted 3])
                 (when (and cost-known (number? cost) (pos? cost)) [(format/usd-text cost) :muted 2])])]))
    # A session with nothing counted yet (a fresh one's first prompt) has
    # no lane at all.
    (unless (empty? parts) parts)))

(defn header-status-segs
  "The header's right lane as segs; a click on any of it opens /context
  (tui/mouse)."
  [parts]
  (def out @[])
  (eachp [i [text tone]] parts
    (when (pos? i) (array/push out (seg :text " · " :tone :muted :link [:command "context"])))
    (array/push out (seg :text text :tone tone :link [:command "context"])))
  out)

(defn session-display-title
  "The session's name (session_titled), else the name it was opened under
  (:session-label: the sessions list's, or a fork's `Fork of …'), else the
  first prompt's first line, else FALLBACK."
  [model fallback]
  (or (when-let [t (format/text? (model :session-title))] (util/one-line t :cap 200))
      (when-let [t (format/text? (model :session-label))] (util/one-line t :cap 200))
      (when-let [r (ig/find-transcript-row |(and (= :text ($ :kind)) (= "user" ($ :role)) (pos? (length (string ($ :text)))))
                                           (model :state))]
        (util/one-line (first (string/split "\n" (string (r :text)))) :cap 200))
      fallback))

(defn home-screen?
  "Whether the transcript is empty: the landing screen shows.  Not while the
  session's replay is still to come: nothing says yet that it is empty."
  [model]
  (and (not (get-in model [:state :opening]))
       (empty? (filter |(not= :pending-input ($ :kind)) (ig/transcript-rows (model :state))))))

(defn holds-no-turn?
  "Whether MODEL's transcript holds no turn, though it may show something:
  a session rewound to its start shows only its notes."
  [model]
  (not (some |(and (not= :pending-input ($ :kind)) (or ($ :turn-id) (= "user" ($ :role))))
             (ig/transcript-rows (model :state)))))

(def- header-step-memo @{})
(defn- header-title-step
  "How many of STEPS join a header title FULL in ROOM columns.  STEPS are
  [cost allowed] pairs, the columns taken beside the title from the bare
  lane (the first, always taken) to each optional part that joins after
  it, and (allowed r t) whether that part may join in R columns, T the
  title's width with the parts joined so far.  A part
  joins from the narrowest room where the title it leaves is no shorter
  than the title one column less showed, and stays at every wider one: a
  wider window never shows less of the title than a narrower one."
  [full room steps]
  (def key [full room ;(map first steps)])
  (if (= key (header-step-memo :key)) (header-step-memo :k)
    (do
      # Every width from twelve columns (the least a title gets) to the
      # whole title's is clipped once.
      (def whole (text/display-width full))
      (def fits @{})
      (defn fit [r]
        (def r (min whole (max 12 r)))
        (or (fits r) (let [n (text/display-width (text/clip-at-word full r))] (put fits r n) n)))
      (var k 0)
      (var shown 0)
      (for r 1 (inc room)
        (while (and (< (inc k) (length steps))
                    (let [[cost allowed] (steps (inc k))]
                      (and (allowed r (fit (- r ((steps k) 0)))) (>= (fit (- r cost)) shown))))
          (++ k))
        (set shown (fit (- r ((steps k) 0)))))
      (put header-step-memo :key key)
      (put header-step-memo :k k)
      k)))

(defn header-bar
  "The header row: the title (and the id in Developer) centred, moved
  left of the centre as far as the usage lane needs to stand well clear
  of it; the usage lane at the right."
  [model width]
  (def parts (header-status-parts model))
  # The lane gives way part by part, the least worth first: the output
  # count, then the input sent (its cache share first), go before the
  # session's spend, which says more, and occupancy stays longest.
  # Before a part goes, the kept parts that have a short form take it.
  (def by-worth (and parts (sort-by |($ 2) (array ;parts))))
  (def right (and parts (mapcat (fn [n]
                                  (def kept (filter |(index-of $ (array/slice by-worth 0 n)) parts))
                                  (def whole (header-status-segs kept))
                                  (if (some |(get $ 3) kept)
                                    [whole (header-status-segs (map |(if (get $ 3) [($ 3) ($ 1)] $) kept))]
                                    [whole]))
                                (range (length parts) 0 -1))))
  # The landing, a session with nothing in it yet, draws no header (one
  # rewound to its start says so in its transcript, and keeps it).
  (if (home-screen? model)
    (chrome-bar [] nil width)
    (let [dev (= :developer (model :tool-detail))
          sid (string (or (model :session-id) ""))
          # The title gives way before the lane's first part (occupancy),
          # cut at a word with its … to the room left beside it: never at a
          # fixed width.
          room (- (m/transcript-text-width width) 1)
          full (session-display-title model (if dev sid ""))
          # Each wider form of the lane (the spend, then the input sent,
          # then the output) and then Developer's id join the title as the
          # window widens, each costing it columns: a lane form joins only
          # while half the row holds it and the title keeps fifteen columns
          # (all of it, shorter), the id while the title keeps a dozen.
          # Every form is a step, so a word the title gains never takes the
          # columns a wider form was using.  The id is worth less than any
          # lane part: it joins only beside the whole lane, so a wider
          # window never drops a part for it.
          floor (min 15 (text/display-width full))
          # Every form keeps the bar's two blank columns from the title.
          one (if right (+ 2 (text/segs-width (last right))) 0)
          # A form joins at the columns of the narrowest form at least as
          # full (the bar shows the first of them that fits), and also
          # where it already fits beside the title the room leaves, so the
          # title never grows into the columns it was using.
          lane-steps (do (var cost one)
                       (seq [i :down-to [(- (length (or right [])) 2) 0]
                             :let [w (min ;(map text/segs-width (array/slice right 0 (inc i))))]
                             :when (> (+ 2 w) cost)]
                         (set cost (+ 2 w))
                         [(+ 2 w) (fn [r t] (or (<= (+ t 2 w) r) (and (<= w (/ r 2)) (>= (- r 2 w) floor))))]))
          has-id (and dev (not= full sid))
          steps (filter identity
                        [[one nil] ;lane-steps
                         (when has-id
                           (let [cost (+ (if right (+ 3 (text/segs-width (first right))) 0) 3 (length sid))]
                             [cost (fn [r _] (>= (- r cost) 12))]))])
          k (header-title-step full room steps)
          id (and has-id (pos? k) (= k (dec (length steps))))
          # The title cut at a word in AT columns, unless going back to
          # the word's start leaves it under its fifteen and under the W
          # columns it has: then through the word at W, `Generate mark…'
          # beside the lane, not `Generate…' and a run of blanks.
          fit (fn [at w]
                (def word (text/clip-at-word full at))
                (if (< (text/display-width word) (min floor w))
                  (text/segs-text (text/clip-segs [@{:text full}] w :mark "…" :tight true))
                  word))
          beside (- room ((steps k) 0))
          cut (fit (max 12 beside) beside)
          # Where even the bare lane cannot stand beside the least title
          # (a dozen columns), the bar would drop it: the title then takes
          # the whole room rather than the dozen the lane left it.
          right (and right (<= (+ (text/display-width cut) one) room) right)
          title (if right cut (fit room room))
          left (if id
                 [(seg :text title :tone :session-title) (seg :text " · " :tone :muted :dim true) (seg :text sid :tone :session-id)]
                 [(seg :text title :tone :session-title)])
          # Centred over the transcript while the usage lane still fits
          # beside it, else from the left.
          tw (text/segs-width left)
          rw (if right (text/segs-width (first right)) 0)
          # A gap of a few columns would read the title as the lane's
          # first part: it keeps eight clear of it, so short of room it
          # moves left of the centre as far as that takes, a column for a
          # column the lane grows, and at the left only when none is left.
          lag (min (math/floor (/ (- room tw) 2)) (- room tw (if right (+ 8 rw) 0)))]
      (chrome-bar (if (pos? lag) [@{:text (text/spaces lag)} ;left] left) right width))))

# --------------------------------------------------------------- the footer

(def- workspace-label-memo @{})
(defn workspace-footer-label
  "The folder MODEL's session works in, home-abbreviated: `~/src/thing'."
  [model]
  (def cwd (m/session-directory model))
  # Kept for the folder it was worked out for: a move gets its own.
  (unless (= cwd (workspace-label-memo :cwd))
    (put workspace-label-memo :cwd cwd)
    (put workspace-label-memo :v (util/home-abbreviated cwd)))
  (workspace-label-memo :v))

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)

(defn- take-target
  "Hold T as the target the next turn runs on, its connection measured as
  the boot's was, so the footer's colour (private or not) never depends on
  whether the shell restarted."
  [model t]
  (put model :target t)
  (put model :other-readers (try (side/other-readers t) ([_] [])))
  (connection/check-connection t (fn [] (when-let [prog (model :program)]
                                          (program/send prog @{:type :connection-checked})))))

(defn refresh-target
  "Read the target the next turn runs on again, for the footer, /context
  and /models: after a model or effort lands, here or in any shell
  (model_changed), or another session opens.  With a gateway it is the
  session's own, as the gateway binds it: a model /models pinned to the
  session stays its model when /settings moves the default.  Without one,
  or when the gateway's read fails, it is the default's; a read that fails
  keeps the one held.  The others who may read a prompt are read with it."
  [model]
  (defn local [] (take-target model (try (provider/target) ([_] (model :target)))))
  (def sid (m/session-id model))
  (if (and api-call (model :client) sid)
    (api-call model "GET" (string "/api/gateway/target?session_id=" sid) nil
              (fn [model v]
                (if (or (not (dictionary? v)) (v :error) (not (string? (v "provider"))))
                  (local)
                  (take-target model (try (provider/target {"provider" (v "provider")
                                                            "model" (when (string? (v "model")) (v "model"))
                                                            "effort" (when (v "effort_set") (v "effort"))})
                                          ([_] (model :target)))))))
    (local)))

(defn follow-config
  "Read the target again where the gateway answers: config.jsonc may have
  been edited since by hand, which no model_changed tells of."
  [model]
  (when (and (model :client) (not (model :disconnected))) (refresh-target model)))

(defn footer-identity
  "[provider model effort state] of the target the next turn runs on, state
  :configured or :unconfigured."
  [model]
  (def t (or (model :target) (let [t (try (provider/target) ([_] @{}))] (put model :target t) t)))
  [(t "provider") (t "model") (t "effort") (if (t "unconfigured") :unconfigured :configured)])

(defn footer-gesture-hint "The footer's sessions action, under the keymap's chord." [model]
  (if-let [chord (first (get (model :keymap) :sessions-dialog []))]
    (string (string/ascii-lower (keys/key-chord-label chord)) " sessions")
    "/sessions"))

(def context-warn-ratio "The share of the window the occupancy warms at." 0.75)

(defn context-gauge-segs
  "The footer's context gauge for the N columns between its lanes: the
  window's occupancy as a ━/─ meter, a ┃ at the eviction line, warm from
  75% and in danger past the line, a blank column each side; a click
  opens /context.  nil before a round or without a known window, or in
  too few columns for its percent beside it: a bar with no number reads
  as a rule."
  [model n]
  (def state (model :state))
  # Away from the organism the session's figures stand still: no meter
  # beside the word that says so.
  (when (and (state :session-usage) (not (model :disconnected)))
    (def [used window estimated] (context-occupancy model))
    (def pct (and window (pos? window) (pos? used)
                  (string " " (if estimated "~" "") (format-occupancy-percent used window))))
    # Six cells of meter at least, and its percent beside it.
    (def cells (and pct (- n 2 (length pct))))
    (when (and cells (>= cells 6))
      (def share (/ used window))
      (def tone (cond (>= share context-eviction-trigger-ratio) :danger
                      (>= share context-warn-ratio) :warn
                      :context-prompt))
      [(seg :text " ")
       # Any use fills at least one cell, so the meter never reads as a bare rule.
       ;(seq [[t part] :in (progress/gauge (max share (/ 1 cells)) cells :tick context-eviction-trigger-ratio)]
          (seg :text t :tone (if (= part :used) tone :muted) :dim (= part :rest) :link [:command "context"]))
       (seg :text pct :tone :muted :link [:command "context"])
       (seg :text " ")])))

(defn status-line-bar
  "The status line under the footer: the backgrounded execs still running
  (a link to /execs), the organism's open questions and the prompts queued
  behind the turn, each lit while above zero."
  [model width]
  (def state (model :state))
  (def evals (count |(= :running ($ :status)) (or (state :background-rows) [])))
  (def questions (length (or (model :questions) [])))
  (def queued (count |(and (= :pending-input ($ :kind)) (not ($ :steer-p))) (or (state :tail-rows) [])))
  (defn item [mark n word link]
    (def s (seg :text (string mark " " n (if word (string " " word (if (or (= 1 n) (string/has-suffix? "ed" word)) "" "s")) "")) :tone (if (pos? n) :warn :muted) :dim (zero? n)))
    (when link (put s :link link))
    s)
  # Narrower, the gaps close, then "prompts" goes, then the words: never a
  # word cut short.
  (defn line [gap words]
    (def dot (seg :text gap :tone :muted :dim true))
    (def [e q p] words)
    [(item "▸" evals e [:command "execs"]) dot
     (item "?" questions q (when (pos? questions) [:command "answer"])) dot
     (item "⧗" queued p nil)])
  (chrome-bar (first-fitting [(line "  ·  " ["exec" "question" "queued prompt"])
                              (line " · " ["exec" "question" "queued prompt"])
                              (line " · " ["exec" "question" "queued"])
                              (line "   " [nil nil nil])]
                             (chrome-left-room width))
              nil width :id :status-line))

(defn footer-bar
  "The footer: model, effort, the sessions action and the running evals left; profile, cwd
  and the gateway right, shed in that order as the row narrows; between
  them the context gauge once a round has measured the window.  The
  linked runs are its bar's :link spans (tui/mouse)."
  [model width &named connection-tone]
  (def [provider model-id effort state] (footer-identity model))
  (def placeholder (cond (model :disconnected) "disconnected"
                         (= state :unconfigured) "run /setup to add a model"))
  (def identity
    (cond (and provider model-id)
          (let [mid (if (string/has-prefix? (string provider "/") model-id) (string/slice model-id (inc (length provider))) model-id)]
            (if (= mid (format/status-identity-label provider mid)) mid (string provider " " mid)))
          (or model-id provider)))
  (def mid (and provider model-id
                (if (string/has-prefix? (string provider "/") model-id) (string/slice model-id (inc (length provider))) model-id)))
  (defn who-of [name]
    [;(if name [(seg :text name :tone (or connection-tone :muted) :link [:command "models"])] [])
     ;(if (and provider model-id effort) [(seg :text (string " (" effort ")") :tone :muted :link [:command "think"])] [])])
  (def who (who-of identity))
  (def profile (paths/profile-name))
  (def places
    [[(seg :text (string profile " · " (workspace-footer-label model) " · gateway") :tone :muted)]
     [(seg :text (string (workspace-footer-label model) " · gateway") :tone :muted)]
     [(seg :text (workspace-footer-label model) :tone :muted)]
     # A long folder is named by its end rather than dropped.
     ;(seq [w :in [28 16]] [(seg :text (text/clip-path (workspace-footer-label model) w) :tone :muted)])])
  # The nodecode.ai meter (tui/account-meter) leads while it fits: it is
  # shed after the profile and the gateway, before the folder.
  (def meter (account-meter/meter-segs model provider))
  # The gauge shows only beside a folder (ui/bar's fill draws the gap
  # between them): standing alone where no folder fits, it would give way
  # to the folder a few columns wider.  GAUGE-LEAST, the columns it needs
  # with its percent.
  (def gauge (context-gauge-segs model 16))
  (def gauge-least (find |(context-gauge-segs model $) (range 8 17)))
  # The lanes are fitted together.  Narrow, the sessions hint goes first:
  # it joins only beside the shortest folder and, once a round has
  # measured the window, the gauge's room, so widening never trades the
  # folder or the gauge for it.  Then the provider's word goes: the
  # model's own name is cut last.
  (def room (chrome-left-room width))
  (def hinted [;who (seg :text " · " :tone :muted)
               (seg :text (footer-gesture-hint model) :tone :muted :link [:command "sessions"])])
  (def left (cond
              placeholder [(seg :text placeholder :tone :muted)]
              (<= (+ (text/segs-width hinted) (if gauge 16 2) (text/segs-width (last places))) room) hinted
              (first-fitting [who ;(if (and mid (not= mid identity)) [(who-of mid)] [])] room)))
  (chrome-bar left (if meter
                     [;(map |[;meter (seg :text " · " :tone :muted) ;$] places) (last places)]
                     places)
              width :id :footer
              # A meter to show keeps its room: the folder is named shorter
              # first (the gauge's columns and a blank each side).  Short
              # of that, a longer name joins only beside the gauge's least
              # (its percent kept): the gauge outranks it, and then the
              # folder the gauge's room.
              :min-gap (if gauge 16 2)
              :fallback-gap (if gauge [gauge-least 2] 2)
              :fill (fn [n] (context-gauge-segs model n))))

# ------------------------------------------------------------- the live bar

(defn note-turn-activity "Stamp VERB of KIND as what the running turn is on." [model verb kind]
  (put model :turn-activity [verb kind (os/clock :monotonic)]))

(defn live-usage-meter-segs
  "Developer's live token meter, and the context-pressure clause in either
  viewport from 75% of the window."
  [model]
  (def state (model :state))
  (def usage (state :usage))
  (when usage
    (def text (and (= :developer (model :tool-detail)) (ig/usage-meter-text usage)))
    (def [used window estimated] (context-occupancy model))
    (def percent (and window (pos? used) (min 999 (math/floor (/ (* used 100) window)))))
    [;(if text [(seg :text text :tone :muted :dim true)] [])
     ;(if (and percent (>= percent 75))
        (let [danger (>= percent 90)]
          [(seg :text " · ") (seg :text (string "ctx " percent "%") :tone (if danger :danger :muted) :dim (not danger))])
        [])]))

(defn turn-asks?
  "Whether MODEL's running turn waits on an open question of its session's."
  [model]
  (find |(= ($ "session_id") (m/session-id model)) (or (model :questions) [])))

(defn live-turn-clock
  "Where the running turn stands now: :elapsed-ms since it started, the
  :activity stamp and its :activity-ms, and whether that activity is
  :fresh (a tool still running, or the stream heard from within the last
  2s)."
  [model]
  (def started (model :turn-started-at))
  (def elapsed-ms (if started (math/floor (* 1000 (- (os/clock :monotonic) started))) 0))
  (def activity (model :turn-activity))
  (def activity-ms (if (and started activity) (math/floor (* 1000 (- (activity 2) started))) elapsed-ms))
  (def last-row (ig/last-tail-row (model :state)))
  (def tool-running (and activity last-row (= :tool-call (last-row :kind)) (= "running" (last-row :tool-status))))
  {:elapsed-ms elapsed-ms :activity activity :activity-ms activity-ms
   :fresh (truthy? (and activity (or tool-running (<= (- elapsed-ms activity-ms) theme/status-waiting-after-ms))))})

(defn live-mark
  "The live bar's mark this frame: the running verb's spinner while its
  activity is fresh (the wait's otherwise, and through a retry), nil out
  of flight.  The window title (tui/view) leads with the same glyph."
  [model]
  (when (model :turn-in-flight)
    (def {:elapsed-ms elapsed-ms :activity activity :fresh fresh} (live-turn-clock model))
    (if (and fresh (not ((model :state) :retry-status)))
      (theme/status-mark elapsed-ms (activity 1))
      (theme/status-mark elapsed-ms :wait))))

(defn live-status-line
  "The live turn bar: the mark, the verb (or `waiting on the model' once
  the stream is quiet past 2s), the elapsed clock, the quiet's elapse, the
  meter, then esc on a filled cap flush right.  Out of flight, the resting interrupted
  bar when the fold left one.  Returns [painted plain] or nil."
  [model width]
  (def state (model :state))
  (def bg (lay/canvas-fill-bg))
  (defn bar-segs [mark mark-tone & tails]
    [(seg :text (lay/spaces (- ((theme/body-gutter :disclosure) 2) 1 (theme/text-display-width mark))))
     (seg :text mark :tone mark-tone) (seg :text " ") ;(mapcat identity tails)])
  (defn bar-row [segs &opt stop]
    (def b (bar/fit segs (and stop [stop]) width :min-gap 3))
    [(bar/render b width (lay/pen bg :lines true)) (bar/render b width layout/plain-pen)])
  (defn stop-key [segs]
    (bar-row segs (when (and (not (model :stopping)) (empty? (model :overlays)))
                    [(seg :text " esc " :tone :key-chip) (seg :text "  stop " :tone :muted)])))
  (if (not (model :turn-in-flight))
    (when-let [resting (state :turn-resting-status)]
      (bar-row (bar-segs theme/status-mark-interrupted :danger
                         [(seg :text (ig/turn-rest-text (or (resting :outcome) "failed") (resting :elapsed-ms) (resting :ended-at-ms))
                               :tone :muted)])))
    (let [{:elapsed-ms elapsed-ms :activity activity :activity-ms activity-ms :fresh fresh} (live-turn-clock model)
          mark (live-mark model)
          asks (turn-asks? model)
          verb (cond (model :stopping) "stopping…" asks "waiting for your answer" fresh (activity 0) "waiting on the model")
          quiet (and (not fresh) activity (- elapsed-ms activity-ms))
          retry (unless (model :stopping) (state :retry-status))
          elapsed [(seg :text (string " · " (format/format-turn-elapsed elapsed-ms)) :tone :muted)]]
      (stop-key
        (if retry
          (let [[head source] (ig/retry-status-text retry (os/clock :monotonic))]
            (bar-segs mark :tool
                      [(seg :text head :tone :tool)]
                      (if source [(seg :text " · " :tone :muted) (seg :text source :tone :foreground)] [])
                      elapsed (or (live-usage-meter-segs model) [])))
          (bar-segs mark :foreground
                    [(seg :text verb :tone :foreground)]
                    elapsed
                    (if (and quiet (not asks) (not (model :stopping)))
                      [(seg :text (string " · quiet " (format/format-turn-elapsed quiet)) :tone :muted)] [])
                    (or (live-usage-meter-segs model) [])))))))

(defn retry-reason-rows
  "What the provider said of the retry the bar counts, wrapped on the bar's
  column on three rows at most, or ROOM where the band has fewer, the last cut
  with an …: [painted plains], or nil."
  [model width room]
  (when (and (model :turn-in-flight) (not (model :stopping)) (pos? room))
    (when-let [retry ((model :state) :retry-status)
               reason (get (ig/retry-status-text retry) 2)]
      (def words (util/one-line reason))
      (defn line [text] (lay/lline :text text :tone :foreground :role :prose))
      (def rows (lay/lline-fragments (line words) width))
      (def most (min 3 room))
      (lay/llines-rows [(line (if (<= (length rows) most) words
                                (let [[from] (rows (dec most))]
                                  (string (string/slice words 0 from)
                                          (text/clip (string/slice words from) (first (lay/lline-widths (line words) width)))))))]
                       width))))

(defn pending-input-rows
  "Queued follow-up prompts, under the live bar: `⌎ queued: TEXT', its
  tokens lit as the composer lights them; one sent to join the running
  turn `⌎ joins the turn: TEXT' until a round takes it.  In ROOM rows:
  each prompt whole, on the rows it wraps to, where all fit; else each on
  one row, cut with an …; else the newest alone with `+N more'; none
  where ROOM has no row."
  [model width &opt room]
  (def rows (filter |(= :pending-input ($ :kind)) ((model :state) :tail-rows)))
  (def one-row (- width ((theme/body-gutter :steer-band) 2) theme/transcript-right-padding))
  (defn painted [rows &opt cut more]
    (lay/llines-rows (seq [r :in rows]
                       (let [lead (if (r :steer-p) "joins the turn: " "queued: ")
                             text (util/one-line (string (r :text)) :cap 200)
                             text (if cut (text/clip text (- cut (length lead) (length (or more "")))) text)]
                         (lay/lline :text (string lead text more) :tone :muted :role :steer-band
                                    :spans (lay/prompt-token-spans text true (length lead)))))
                     width))
  (unless (or (empty? rows) (and room (< room 1)))
    (def whole (painted rows))
    (cond (or (nil? room) (<= (length (whole 1)) room)) whole
          (<= (length rows) room) (painted rows one-row)
          (painted [(last rows)] one-row (when (> (length rows) 1) (string " +" (dec (length rows)) " more"))))))

# ----------------------------------------------------------- the home screen

(def home-meta-label-width 14)
(def home-meta-value-width 56)
(def home-mark ["▄  ▄  ▄▄▄" "█▀▄█ █   " "▀  ▀  ▀▀▀"])

# The NC mark glows.  Once a launch a glint crosses it on the diagonal
# (column plus row), and a click plays it again; the colours are the
# nodecode.ai ramp.  The frame clock carries it: the tick repaints while it
# plays (tui/frame.janet's tick hooks), and the mark is still otherwise.

(def mark-ramp "The glow's colours from coolest to hottest; below the first, the mark's own."
  [[242 87 15] [250 139 62] [255 171 104] [255 210 171]])
(def mark-glow-seconds "How long each glow the mark plays lasts." {:shine 0.55})
(def mark-launch-delay "Seconds the mark stands still after launch before the glint sets off." 0.15)
(def mark-shine-half-width "Diagonal cells from the glint's centre to where the mark is plain again." 3.5)

(defn play-mark-glow
  "Start KIND, :shine, across the mark: now, or for a LAUNCH, a beat after it."
  [model kind &named launch]
  (put model :mark-glow [kind (+ (os/clock :monotonic) (if launch mark-launch-delay 0))]))

(defn mark-glow-elapsed "Seconds GLOW has played; negative while it waits." [glow]
  (- (os/clock :monotonic) (glow 1)))

(defn mark-glowing?
  "Whether the mark's glow owes this tick a paint: it plays on a home
  screen that stands, or has just ended and the still mark is owed."
  [model]
  (def glow (model :mark-glow))
  (when (indexed? glow)
    (unless (and (home-screen? model) (< (mark-glow-elapsed glow) (mark-glow-seconds (glow 0))))
      (put model :mark-glow :done))
    true))

(defn mark-glow-heat
  "The mark's heat this frame as (fn [x row]) -> 0 its own colour to 1 the
  ramp's core, or nil when it is still: a band crossing the diagonal,
  eased so it is quickest over the mark."
  [model]
  (def glow (model :mark-glow))
  (when (indexed? glow)
    (def s (/ (max 0 (mark-glow-elapsed glow)) (mark-glow-seconds (glow 0))))
    (when (< s 1)
      (def w mark-shine-half-width)
      (def span (+ (length (first home-mark)) (length home-mark) -2))
      (def centre (+ (- w) (* (/ (- 1 (math/cos (* math/pi s))) 2) (+ span w w))))
      (fn [x row] (max 0 (- 1 (/ (math/abs (- (+ x row) centre)) w)))))))

(defn mark-line-segs
  "LINE, row ROW of the mark, as segs: the title tone, each cell HEAT warms
  painted up the ramp."
  [line row heat]
  (if (nil? heat)
    [(seg :text line :tone :title)]
    (let [ramp [((theme/style-for-tone :title) :fg) ;mark-ramp]]
      (def cps @[])
      (var i 0)
      (while (< i (length line))
        (def [_ n] (theme/char-width-at line i))
        (array/push cps (string/slice line i (+ i n)))
        (+= i n))
      (seq [[x ch] :pairs cps]
        (def at (* (heat x row) (dec (length ramp))))
        (seg :text ch
             :tone (if (<= at 0) :title
                     (let [step (math/floor at) part (- at step)]
                       (theme/vstyle :fg (theme/blend-rgb (or (get ramp (inc step)) (ramp step)) (ramp step)
                                                          (math/round (* 100 part)))
                                     :bold true))))))))
(def home-tips
  "The landing screen's tips, each [before typed after]."
  [["Try \"" "you can't read PDFs. teach yourself." "\""]
   ["Type " "/" " to browse commands; /help shows shortcuts."]
   ["" "/generations" " restores any earlier self."]
   ["" "/tree" " rewinds to any turn, or continues from it."]
   ["" "/think" " sets how hard the model reasons."]])

(defn home-logo-start-row "The row the logo starts at." [height &opt extra]
  (if (<= height 12) 2 (max 2 (math/floor (/ (- height 11 (or extra 0)) 2)))))

(varfn generation-count "How many generations this home holds." [] (try (length (generations/all)) ([_] 0)))

(varfn ever-prompted?
  "Whether a prompt was ever sent from this home (its prompt history holds one)."
  []
  (def st (os/stat (paths/home "composer-history")))
  (truthy? (and st (pos? (st :size)))))

(defn home-tip "MODEL's tip, picked at its first landing screen." [model]
  (or (model :home-tip)
      # The first run (no prompt sent from this home yet) has the first
      # tip; later ones any, picked anew each launch (math/random is not
      # seeded per process, so it picked the same one every time).
      (let [tip (if (not (ever-prompted?)) (first home-tips)
                  (home-tips (% (get (os/cryptorand 1) 0) (length home-tips))))]
        (put model :home-tip tip)
        tip)))

(def clipped-path "PATH in WIDTH columns: its head, an … and whole trailing folders (ui/text)." text/clip-path)

(defn home-meta-rows "The fact block: [[label value tone command] ...]." [width]
  (def lane (max 12 (min (- width home-meta-label-width 4) home-meta-value-width)))
  (def home (paths/home))
  (def shown (util/home-abbreviated home))
  # The name comes first; its folder follows in the columns it leaves, and
  # goes with its ` · ' when those are too few to say more than `/…/'.
  (def name (clip-text-to-width (paths/profile-name) lane))
  (def room (- lane (theme/text-display-width name) 3))
  (def folder (when (>= room (min 8 (theme/text-display-width shown))) (string " · " (clipped-path shown room))))
  (def folders (try (length (cells/discover)) ([_] 0)))
  [["/profile" (string name folder) :chrome "profile"]
   ["/cells" (string folders " installed") :chrome "cells"]
   ["/generations" (string (generation-count) " sealed") :chrome "generations"]])

(defn home-band-lines
  "The landing screen as [painted plains], exactly BAND-HEIGHT rows: the
  mark, the version, the tip, the fact block, centred.  The band's rows
  choose what shows: under the mark's, the version and the tip, the tip
  cut at a word.  A window under 32 columns has the rest without the mark."
  [model width band-height]
  (def height (model :term-height))
  (do
    (var meta (home-meta-rows width))
    # A mark cut at the sides reads as stray blocks: a narrow window has none.
    (def marked (>= (model :term-width) 32))
    (def fixed (if marked 6 3)) # the mark, the version, a blank, the tip
    (defn extra [rows] (if (empty? rows) 0 (inc (length rows))))
    # The space above the mark gives way before the mark does.  The band
    # starts under the header's three rows, or on the top row when it has
    # them (tui/model): the mark stands on the same window row either way.
    (def above (if (index-of (model :band-lent) [:landing :landing-gaps]) 0 3))
    (defn pad [rows]
      (def room (- band-height fixed (extra rows)))
      (max 0 (if marked (min (- (home-logo-start-row height (extra rows)) above) room) (div room 2))))
    (while (and (not (empty? meta)) (> (+ (pad meta) fixed (extra meta)) band-height))
      (set meta (array/slice meta 0 (dec (length meta)))))
    (defn line [segs &opt span id] (bar/node {:left segs :align :center :span span :id id}))
    (def heat (mark-glow-heat model))
    (def [before typed after] (home-tip model))
    (def tip-line (line (text/clip-segs [(seg :text "Tip " :tone :tool) (seg :text before :tone :muted) (seg :text typed :tone :chrome) (seg :text after :tone :muted)]
                                        width :mark "…" :words true)
                        nil :tip))
    (def tip-command (when (string/has-prefix? "/" typed) (string/slice typed 1)))
    # A row too narrow for the version drops its last parts whole (the
    # commit's), never cuts inside one.
    (var version (string "v" (first (string/split "+" organism/version))))
    (while (and (> (length version) width) (string/find "." version))
      (set version (string/slice version 0 (last (string/find-all "." version)))))
    (def version-line (line [(seg :text version :tone :muted)]))
    # Under the mark's rows (a short window, or a panel docked over one) a
    # cut mark reads as stray blocks: the version and the tip stand alone
    # (on two rows, with no blank between), and on one row the tip alone.
    (when (< band-height fixed)
      (put model :home-mark-row nil)
      (put model :home-links @[])
      (def small (cond (>= band-height 3)
                       (layout/column {:pad [(max 0 (math/floor (/ (- band-height 3) 2))) 0 0 0]}
                         version-line (layout/space :height 1) tip-line)
                       (= band-height 2) (layout/column {} version-line tip-line)
                       (= band-height 1) (layout/column {} tip-line)
                       (layout/column {})))
      (def painted (layout/strings small width (max 1 band-height) :pen (lay/pen (lay/canvas-fill-bg) :lines true)))
      (when (and (>= band-height 1) tip-command)
        (put model :home-links @[[(((layout/find small :tip) :rect) 1) tip-command]]))
      (break [painted (layout/strings small width (max 1 band-height) :pen layout/plain-pen)]))
    (def span (+ home-meta-label-width (max 0 ;(map |(theme/text-display-width ($ 1)) meta))))
    (def screen
      (layout/column {:pad [(pad meta) 0 0 0]}
        ;(seq [[r l] :pairs (if marked home-mark [])] (line (mark-line-segs l r heat) nil (when (zero? r) :mark)))
        version-line
        (layout/space :height 1)
        tip-line
        ;(if (empty? meta) []
           [(layout/space :height 1)
            ;(seq [[i [lbl value tone]] :pairs meta]
               (line [(seg :text (string lbl (lay/spaces (- home-meta-label-width (length lbl)))) :tone :muted)
                      (seg :text value :tone tone)]
                     span (keyword "meta-" i)))])))
    (def lines (layout/strings screen width band-height :pen (lay/pen (lay/canvas-fill-bg) :lines true)))
    (put model :home-mark-row (when marked (((layout/find screen :mark) :rect) 1)))
    # A click on a fact row runs its command, and on the tip, the command it
    # names (tui/mouse): [band-row command] each.
    (put model :home-links
         @[;(if tip-command [[(((layout/find screen :tip) :rect) 1) tip-command]] [])
           ;(seq [[i r] :pairs meta] [(((layout/find screen (keyword "meta-" i)) :rect) 1) (r 3)])])
    [lines (layout/strings screen width band-height :pen layout/plain-pen)]))
