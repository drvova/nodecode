# account-meter.janet -- the shell's copy of the nodecode.ai account: the
# footer's badge, read again at connect, after a turn and when the sign-in
# moves, and the plan's and the credit's slabs /usage and /account draw.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/account-login.lisp's meter half (*account-meter*,
# account-meter-of, refresh-account-meter, account-chip-seg,
# account-meter-segs, account-slabs, account-slab-line,
# land-account-change).  Upstream keeps the meter in a special; here it
# rides the model (:account-meter), so a test's model starts unread.  The
# reads go through the control surface (/api/gateway/account) by
# tui/commands' api-call, set below with its lane-call and switch-to when
# the handlers are put.

(import ../account)
(import ./theme)
(import ./composer)
(import ./prompt-stash)
(import ./model :as m)
(import ./transcript/layout :as lay)

(def seg lay/seg)

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)
(var lane-call "(fn [model cmd then]): tui/commands' gateway lane call." nil)
(var switch-to "(fn [model sid &opt title]): tui/commands' session switch; TITLE, when given, is said and names the header." nil)

(def- tones {"success" :success "tool" :tool "danger" :danger})

(defn- tone-of [t] (and (string? t) (tones (string/ascii-lower t))))
(defn- object [v] (when (dictionary? v) v))
(defn- text [v] (when (string? v) v))

(defn- meter-words [m]
  (when m @{:label (text (m "label")) :value (text (m "value")) :tone (tone-of (m "tone"))}))

(defn meter-of
  "What the model's :account-meter holds for one account-json answer:
  :signed-in, the meter's :label :value :tone, the free key's in :free,
  the gate's :usage, the :lines and the :login."
  [json]
  (merge-into (or (meter-words (object (get json "meter"))) @{})
              @{:signed-in (= true (get json "signed_in"))
                :free (meter-words (object (get json "free")))
                :usage (object (get json "usage"))
                :lines (let [l (get json "lines")] (if (indexed? l) l []))
                :login (object (get json "login"))}))

(defn meter "MODEL's account meter as last read, or nil." [model] (model :account-meter))

(defn note-answer
  "Keep VALUE, an account-json answer (or a refusal carrying :error), as
  MODEL's meter; a refusal keeps what was there."
  [model value]
  (when (and (dictionary? value) (not (value :error)))
    (put model :account-meter (meter-of value))))

(defn refresh
  "Read the account's meter from MODEL's gateway off the loop and put it in
  the footer; THEN, when given, takes (model value) once it lands.  FRESH
  asks nodecode.ai again however new the organism's copy is.  A shell with
  no gateway reads nothing."
  [model &opt then fresh]
  (when (and api-call (model :client))
    (api-call model "GET" (if fresh "/api/gateway/account?fresh=1" "/api/gateway/account") nil
              (fn [model value]
                (note-answer model value)
                (when then (then model value)))))
  nil)

(defn start-session
  "Ask the gateway for a fresh session for this shell to go to, through
  CALL (tui/commands' lane-call); THEN gets (model sid why), SID nil and WHY
  its words when it made none.  What is typed meanwhile goes along
  (tui/prompt-stash's moves)."
  [call model then]
  (def move (prompt-stash/begin-move model "Starting a new session…"))
  (call model {"type" "create_session" "request" {"cwd" (m/shell-folder) "kind" "shell"}}
        (fn [model r]
          (when (prompt-stash/arrive model move)
            (def sid (get-in r ["response" "session_id"]))
            (unless sid (prompt-stash/end-move model))
            (then model sid (r "message"))))))

(defn land-account-change
  "This home's nodecode.ai sign-in moved (the organism's model_changed with
  ACCOUNT): signed out, the meter goes and the screen clears onto a fresh
  session with TEXT in the composer's status; signed in, the meter is read
  again."
  [model account &opt words]
  (case account
    "signed_out"
    (do (put model :account-meter nil)
      (def said (or (text words) "Signed out of nodecode.ai"))
      (if (and lane-call switch-to (model :client))
        (start-session lane-call model (fn [model sid _]
                               (when sid (switch-to model sid))
                               (composer/show-status model said)))
        (composer/show-status model said)))
    "signed_in" (refresh model))
  nil)

# ------------------------------------------------------------ the badge

(defn chip-seg
  "TEXT as a chip of TONE: the theme's chip ink on TONE's colour where
  grounds paint, else bold in TONE's colour on whatever it stands on."
  [text tone &named link]
  (if (lay/grounds-shown?)
    (seg :text (string " " text " ") :bold true :link link
         :tone (theme/vstyle :fg ((theme/style-for-tone :sheet-chip-on) :fg)
                             :bg ((theme/style-for-tone tone) :fg)))
    (seg :text text :tone tone :bold true :link link)))

(def badge-target "Where the footer's badge leads: /account." [:command "account"])

(defn meter-segs
  "The footer's account badge for a session on PROVIDER: the plan's name on
  a chip, then what is left on a chip of the meter's tone, both a link to
  /account -- the free key's while the session runs on it.  Nil when this
  home is not signed in to nodecode.ai, and while the session runs on any
  provider but nodecode.ai's own."
  [model provider]
  # The badge says what pays for the next turn: a session on another
  # provider is paid there, so the account's credit beside its model is
  # noise.  /account and /usage still read the account on any provider.
  (def am (meter model))
  (def m (cond (nil? am) nil
               (= provider account/free-provider) (or (am :free) am)
               (= provider account/own-provider) am))
  (when-let [value (and m (m :value))]
    (def name (or (m :label) "nodecode.ai"))
    (def tone (or (m :tone) :muted))
    (if (lay/grounds-shown?)
      [(seg :text (string " " name " ") :link badge-target :ground :sheet-chip
            :tone (if (deep= badge-target (model :footer-hover)) :disclosure-hover :sheet-chip))
       (chip-seg value tone :link badge-target)]
      [(seg :text (string name " " value) :link badge-target :bold true
            :tone (if (deep= badge-target (model :footer-hover)) :disclosure-hover tone))])))

# ------------------------------------------------------------ the slabs
#
# /usage draws the account as two slabs side by side, the plan's and the
# credit's: no rules, a ground each, the one paying now lifted and badged.
# Where grounds do not paint (16 colours) the same rows read as two plain
# columns.

(defn days-left
  "Whole days from NOW (seconds) until the day ISO names begins, never below
  0; nil for anything else."
  [iso &opt now]
  (when-let [[year month day] (account/ymd iso)]
    (when (and (<= 1 month 12) (<= 1 day 31))
      (def start (os/mktime {:year year :month (dec month) :month-day (dec day) :hours 0 :minutes 0 :seconds 0}))
      (max 0 (math/ceil (/ (- start (or now (os/time))) 86400))))))

(defn bar-segs
  "SHARE (0..1) of CELLS bar cells filled in TONE, the rest a quiet step off
  GROUND's colour."
  [share cells tone ground]
  (def on (math/round (* share cells)))
  (def quiet (theme/vstyle :fg (theme/blend-rgb ((theme/style-for-tone :muted) :fg)
                                                ((theme/style-for-tone ground) :bg) 30)))
  [(seg :text (string/repeat "▊" on) :tone tone)
   (seg :text (string/repeat "▊" (- cells on)) :tone quiet)])

(defn- threads-segs [running threads]
  [(seg :text (string/repeat "●" running) :tone :success)
   (seg :text (string/repeat "○" (- threads running)) :tone :muted)
   (seg :text (string " " running " of " threads) :tone :muted)])

(defn slabs
  "USAGE as the two slabs, the plan's then the credit's, each [GROUND
  LINES]: the toast's second step off the panel for the one that pays now,
  its first for the other; each line [LEFT RIGHT], RIGHT flush to the
  slab's far edge.  An unlimited account is one slab."
  [usage &opt now]
  (def plan (object (get usage "plan")))
  (def pays (get usage "pays"))
  (def money (account/balance-rows usage))
  (def plan-lit (and plan (= pays "plan")))
  (def credit-lit (= pays "balance"))
  (defn s [text &opt tone bold link] (seg :text text :tone (or tone :muted) :bold bold :link link))
  (defn ground [lit] (if lit :toast-hover :toast))
  (defn only [left] [left nil])
  (defn badge [lit] (if lit [(chip-seg "● PAYING" :success)] [(s "standby")]))
  (defn num [v] (if (number? v) v 0))
  (if (= pays "house")
    [[(ground true)
      (filter identity
              [[[(s "Unlimited" :foreground true)] [(chip-seg "∞" :success)]]
               (only [(s "no plan or credit needed" :foreground)])
               (when-let [threads (get-in usage ["house" "threads"])]
                 (when (number? threads)
                   (only [(s "threads ") ;(threads-segs (min threads (num (get-in usage ["house" "running"]))) threads)])))])]]
    [[(ground plan-lit)
      (if plan
        (let [left (num (plan "left"))
              requests (num (plan "requests"))
              tone (keyword (account/plan-tone left requests))
              share (if (pos? requests) (min 1 (max 0 (/ left requests))) 0)
              threads (let [t (plan "threads")] (when (number? t) t))
              running (min (or threads 0) (num (plan "running")))
              ends (plan "ends_at")
              days (days-left ends now)
              day (account/day-text ends)
              when-text (string (if day (string "ends " day) "")
                                (if days (string (if day " · " "") days " day" (if (= days 1) "" "s")) ""))]
          [[[(s (string (account/plan-name plan) " plan") :foreground true)]
            (if (or plan-lit (pos? left)) (badge plan-lit) [(chip-seg "USED UP" :danger)])]
           (only [(s (account/count-text left) :foreground true) (s " requests left" :foreground)
                  (s (string "   of " (account/count-text requests)))])
           (only [;(bar-segs share 26 tone (ground plan-lit)) (s (string "  " (math/round (* 100 share)) "%"))])
           (only [(s when-text) ;(if threads [(s "     threads ") ;(threads-segs running threads)] [])])])
        [(only [(s "No plan" :foreground true)])
         (only [(s "subscribe at nodecode.ai/pricing" :muted nil "https://nodecode.ai/pricing")])])]
     [(ground credit-lit)
      [[[(s "API credit" :foreground true)] (badge credit-lit)]
       (only [(if (empty? money) (s "none") (s (string/join (map account/money money) ", ") :foreground true))])
       (only [(s (cond credit-lit "pays for each request"
                       plan "pays when the plan runs out"
                       "pays once there is some"))])
       # A click opens the page it names (the docked row keeps the link).
       (only [(s "top up at nodecode.ai/account/top-up" :muted nil "https://nodecode.ai/account/top-up")])]]]))

(defn slab-line
  "LINE, a slab's [LEFT RIGHT], laid WIDTH columns wide on GROUND: PAD
  columns each side, LEFT clipped to what RIGHT leaves, RIGHT flush to the
  far pad and dropped when it does not fit.  MARK is what a clipped LEFT
  wears at the cut."
  [line width ground &named pad mark]
  (default pad 2)
  (def [left right] line)
  (def left (or left []))
  (def inner (max 0 (- width (* 2 pad))))
  (def right (and right (<= (+ (lay/segs-display-width left) 1 (lay/segs-display-width right)) inner) right))
  (def rw (if right (lay/segs-display-width right) 0))
  (def left (lay/clip-segs left (max 0 (- inner rw)) :mark mark))
  (def gap (max 0 (- inner (lay/segs-display-width left) rw)))
  # A docked panel lays every keyword tone on its own surface and keeps
  # only a whole style's ground, so each run here is a style carrying the
  # slab's: under 16 colours, where grounds do not paint, the runs keep
  # their tones and the slab reads as a plain column.
  (def ground-bg (and (lay/grounds-shown?) ((theme/style-for-tone ground) :bg)))
  (seq [x :in [(seg :text (lay/spaces (min pad width)) :tone :muted)
               ;left
               (seg :text (lay/spaces gap) :tone :muted)
               ;(or right [])
               (seg :text (lay/spaces (min pad (max 0 (- width pad)))) :tone :muted)]]
    (def tone (or (x :tone) :foreground))
    (if (or (nil? ground-bg) (x :ground) (and (dictionary? tone) (tone :bg)))
      x
      (merge x {:tone (theme/style-with (theme/style-for-tone tone) :bg ground-bg)}))))
