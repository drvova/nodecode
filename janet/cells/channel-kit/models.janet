# channel-kit/models.janet -- the model and reasoning effort a room runs on:
# the room's /models and /think, their picker cards, and the backups card.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (operator.lisp: room-model,
# set-room-model, room-effort, set-room-effort, lane-effort, lane-model,
# pin-room-model, apply-lane-model, apply-lane-effort, model-provider,
# checked-pick, room-models-command, room-effort-command, effort-card,
# picker-page, picker-pager, picker-current, providers-card, models-card,
# backups-chain, backup-options, backups-card, backups-command).
#
# /models typed in a room sets that room's model and no other: every lane
# forked there runs on it, a thread's on its channel's unless it has its
# own. The organism's default stays where it was. Where a platform's
# messages carry choices, bare /models answers with a picker card -- a menu
# of the providers, then of one provider's models -- every step a choice
# saying a /models line, so a press is that command typed.
#
# This port's provider layer differs where the card reads it: a provider's
# models are the ones its spec lists (providers.<id>.models), every model's
# reasoning ladder is provider/efforts, and a failing round goes to the
# backup chain on any failure that outlasts its retries -- so the backups
# card has no trigger switches to show, and says what switches it.

(def picker-page-size "The most options one picker menu shows, a Discord select's own cap." 25)
(def backup-slots "The backups the card offers, a menu each." 3)
(def backup-candidates "The most models a backup's menu offers besides its own and None." 20)

# ------------------------------------------------------------ the room's pick

(defn room-model
  "[PROVIDER MODEL] /models set in ROOM, or nil."
  [host room]
  (when-let [entry (and room ((room-settings host room-models-key) room))]
    (when (dictionary? entry) [(entry "provider") (entry "model")])))

(defn set-room-model
  "Make ROOM run on PROVIDER's MODEL; MODEL nil clears ROOM's."
  [host room provider model]
  (set-room-setting host room-models-key room (when model @{"provider" provider "model" model})))

(defn room-effort
  "ROOM's reasoning-effort pick, or nil when it follows the provider default."
  [host room]
  (and room ((room-settings host room-efforts-key) room)))

(defn set-room-effort
  "Make ROOM use EFFORT from its next ask; nil follows the provider default."
  [host room effort]
  (set-room-setting host room-efforts-key room effort))

(defn lane-effort
  "ROOM's effort pick, inherited by a thread from its channel, or nil."
  [host room target]
  (or (room-effort host room) (room-effort host (room-parent-session-id host target))))

(defn lane-model
  "[PROVIDER MODEL WHY] a lane of ROOM at TARGET, run as AGENT (a table, or
  nil), runs on: what /models set in ROOM, else in the channel room a
  thread hangs in (WHY :room), else AGENT's model (WHY :agent), else nil --
  the organism's default."
  [host room target agent]
  (label found
    (each r [room (room-parent-session-id host target)]
      (when-let [[provider model] (room-model host r)]
        (when model (return found [provider model :room]))))
    (if (and agent (agent :model)) [(agent :provider) (agent :model) :agent] [nil nil nil])))

(defn default-target
  "[PROVIDER MODEL]: the organism's default."
  []
  (def t (provider/target))
  [(t "provider") (t "model")])

(defn session-pin
  "[PROVIDER MODEL EFFORT] SESSION is pinned to."
  [session]
  (def s (or (store/session (organism/store) session) {}))
  [(s "provider") (s "model") (s "effort")])

(defn pin-session
  "Pin SESSION to PROVIDER, MODEL and EFFORT when its pin says otherwise."
  [session provider model effort]
  (unless (deep= [provider model effort] (session-pin session))
    (store/append (organism/store) session "session.model_selected"
                  @{"provider" provider "model" model "effort" effort})))

(defn pin-room-model
  "Pin SESSION to the model ROOM at TARGET, run as AGENT, runs on, and the
  room's effort, or clear its pin to follow the organism's default."
  [host session room target agent]
  (def [provider model] (lane-model host room target agent))
  (pin-session session provider model (lane-effort host room target)))

(defn provider-models
  "[IDS REFUSAL]: the models PROVIDER lists, or why it lists none."
  [provider]
  (def spec (get (provider/providers) provider))
  (cond (nil? spec) [@[] (string "no provider " provider)]
        (let [ms (seq [m :in (or (get spec "models") []) :let [id (if (dictionary? m) (m "id") m)] :when (string? id)] id)]
          (if (empty? ms) [@[] (string provider " lists no models (providers." provider ".models)")] [ms nil]))))

(defn listing-providers
  "[[PROVIDER COUNT] ...]: every provider that lists models, by name."
  []
  (seq [p :in (sort (keys (provider/providers)))
        :let [[ids] (provider-models p)] :when (not (empty? ids))]
    [p (length ids)]))

(defn model-provider
  "The configured provider that lists MODEL, or a refusal naming why none
  does: no provider lists it, or more than one does."
  [model]
  (def found (seq [[p] :in (listing-providers) :when (index-of model ((provider-models p) 0))] p))
  (cond (empty? found) (errorf "no configured provider lists %s" model)
        (> (length found) 1) (errorf "%s is served by %s: pick it under its provider" model (string/join found " and "))
        (first found)))

(defn checked-pick
  "PROVIDER, confirmed to be configured and to list MODEL -- its listing
  empty, the model is taken on its word -- or a refusal saying why."
  [provider model]
  (unless (get (provider/providers) provider) (errorf "no provider %s" provider))
  (def [ids refusal] (provider-models provider))
  (unless (or refusal (index-of model ids))
    (errorf "%s lists no model %s among its %d" provider model (length ids)))
  provider)

# ------------------------------------------------------------ the cards

(defn picker-page
  "[SHOWN PAGE PAGES]: the PAGEth run of picker-page-size ITEMS, PAGE
  clamped to the PAGES there are."
  [items page]
  (def pages (max 1 (math/ceil (/ (length items) picker-page-size))))
  (def page (min (max 1 page) pages))
  (def start (* (- page 1) picker-page-size))
  [(array/slice items start (min (length items) (+ start picker-page-size))) page pages])

(defn picker-pager
  "The row that pages a picker's menu -- back, where it is, on -- or nil
  for a menu one page holds."
  [line page pages]
  (when (> pages 1)
    [[(choice "Prev" (string line " page " (- page 1)) :disabled (= page 1))
      [(string "Page " page "/" pages) "nck:page" :secondary true]
      (choice "Next" (string line " page " (+ page 1)) :disabled (= page pages))]]))

(defn picker-current
  "[PROVIDER MODEL]: the model ROOM's next ask, run as AGENT, runs on."
  [host room target agent]
  (def [provider model] (lane-model host room target agent))
  (if model [provider model] (default-target)))

(defn backups-chain
  "The failover chain, [[PROVIDER MODEL] ...] in order."
  []
  (seq [b :in (or (config/get-in ["failover" "chain"]) (config/get-in ["backup"]) []) :when (dictionary? b)]
    [(b "provider") (b "model")]))

(defn effort-card
  "[TEXT CONTROLS]: the room's reasoning-effort picker."
  [provider model ladder current]
  [(string "## Reasoning Effort\nTarget: " provider "/" model "\nCurrent: " (or current "provider default")
           "\nSelect the effort for this room's next asks.")
   [[:menu "Select effort"
     (seq [rung :in ladder]
       (menu-choice rung (string "/think " rung) :description (if (= rung "off") "Answer without reasoning." "")
                    :current (= rung current)))]
    (choice "Provider default" "/think default" :disabled (nil? current))]])

(defn providers-card
  "[TEXT CONTROLS]: the picker's first view -- the model ROOM runs on, and
  a menu of the providers, each saying /models PROVIDER."
  [host room target agent page]
  (def providers (listing-providers))
  (def [current-provider current-model] (picker-current host room target agent))
  (def [shown page pages] (picker-page providers page))
  [(string "## Model Picker\nCurrent model: " (if current-provider (string current-provider "/") "") (or current-model "none")
           "\nSelect a provider (" (length providers) " available).")
   [[:menu "Select provider"
     (seq [[p count] :in shown]
       (menu-choice p (string "/models " p)
                    :description (string count " model" (if (= 1 count) "" "s") (if (= p current-provider) " · current" ""))))]
    ;(or (picker-pager "/models" page pages) [])
    [(choice (string "Backups (" (length (backups-chain)) ")") "/models backups")]]])

(defn models-card
  "[TEXT CONTROLS]: the picker's second view -- PROVIDER's models, each
  saying /models PROVIDER MODEL, then the way back to the providers and the
  way to the default, which only a room that picked its own can take."
  [host room target agent provider page]
  (def [ids refusal] (provider-models provider))
  (def [current-provider current-model] (picker-current host room target agent))
  (def [default-provider default-model] (default-target))
  (def [shown page pages] (picker-page ids page))
  [(string "## Model Picker\nCurrent model: " (if current-provider (string current-provider "/") "") (or current-model "none")
           "\nDefault: " default-provider "/" default-model
           "\nSelect a " provider " model"
           (if (> pages 1) (string " (page " page "/" pages ", " (length ids) " models)") "") "."
           (if refusal (string "\nlisting: " refusal) ""))
   [[:menu (string "Select " provider " model")
     (seq [id :in shown]
       (menu-choice id (string "/models " provider " " id) :current (and (= id current-model) (= provider current-provider))))]
    ;(or (picker-pager (string "/models " provider) page pages) [])
    [(choice "Providers" "/models")
     (choice "Reset to default" "/models default" :disabled (nil? (room-model host room)))]]])

(defn- frequent-pairs []
  (seq [e :in (get (try (usage/frequent-models-json) ([_] {})) "models" [])]
    [(e "provider") (e "model")]))

(defn backup-options
  "Backup SLOT's menu: CURRENT first (shown picked), the models used most
  that neither CHAIN holds nor MAIN, the room's own [PROVIDER MODEL], is,
  and None."
  [slot current chain main]
  (defn line [p m] (string "/models backups " slot " " p " " m))
  (def others (seq [pair :in (frequent-pairs)
                    :when (not (or (find |(deep= $ pair) chain) (deep= pair main)))]
                pair))
  (defn note [p m] (if (= p (first main)) (string "same provider as this room's model · " m) (string p)))
  [;(if current
      (let [[p m] current] [(menu-choice (string "Backup " slot ": " p "/" m) (line p m) :description (note p m) :current true)])
      [])
   ;(seq [[p m] :in (array/slice others 0 (min (length others) backup-candidates))]
      (menu-choice (string p "/" m) (line p m) :description (note p m)))
   (menu-choice "None" (string "/models backups " slot " none")
                :description (if current "take this backup out" "leave this backup empty"))])

(var probe-model
  "(fn [provider model] -> [OK REASON SECONDS]): one short request to
  PROVIDER's MODEL, as the backups card's Test asks each backup. Tests
  replace it."
  (fn [provider-name model]
    (def t0 (os/clock :monotonic))
    (def t (provider/target {"provider" provider-name "model" model "effort" "off"}))
    (if (t "unconfigured")
      [false "not configured" 0]
      (try
        (do (put t "key" (provider/credential provider-name (t "spec")))
          (provider/stream-once t "" [{"role" "user" "content" [{"type" "text" "text" "Say ok."}]}] [] (fn [_])
                                :total-seconds 60)
          [true nil (- (os/clock :monotonic) t0)])
        ([e] [false (string (if (dictionary? e) (or (e :provider-error) e) e)) (- (os/clock :monotonic) t0)])))))

(defn backups-card
  "[TEXT CONTROLS]: the backups card -- the chain, or what TESTED
  ([[PROVIDER MODEL] OK REASON SECONDS] entries) found; a menu per backup;
  Test and the way back."
  [main &named tested]
  (def chain (backups-chain))
  [(string "## Backup Models\nWhen a turn's model fails, the turn tries these in order, in every room and shell."
           (if (empty? chain)
             "\nNo backups: a failing turn ends on its own model."
             (string/join
               (seq [[i [p m]] :pairs chain
                     :let [test (find |(deep= ($ 0) [p m]) (or tested []))]]
                 (string "\n" (+ i 1) ". " p "/" m
                         (if test
                           (let [[_ ok reason seconds] test]
                             (if ok (string/format ": ✅ answered in %.1f s" seconds)
                               (string/format ": ❌ %s (%.1f s)" (string reason) seconds)))
                           "")))))
           "\nSwitches on: any failure that outlasts the round's retries.")
   [;(seq [slot :range [1 (+ backup-slots 1)]]
       [:menu (string "Backup " slot ": none") (backup-options slot (get chain (- slot 1)) chain main)])
    [(choice "Test backups" "/models backups test" :style :primary :disabled (empty? chain))
     (choice "Model Picker" "/models")]]])

(defn backups-command
  "[TEXT CONTROLS]: /models backups WORDS -- the card bare; N PROVIDER
  MODEL, N MODEL or N none sets backup N; test asks each backup once. MAIN
  is the room's [PROVIDER MODEL]."
  [words main]
  (def chain (backups-chain))
  (def slot (and (not (empty? words)) (scan-number (first words))))
  (cond
    (empty? words) (backups-card main)
    (and (= "test" (string/ascii-lower (first words))) (= 1 (length words)))
    (backups-card main :tested (seq [pair :in chain] [pair ;(probe-model ;pair)]))
    (and (int? slot) (<= 1 slot backup-slots) (< 1 (length words) 5))
    (let [args (slice words 1)
          pair (cond (and (= 1 (length args)) (index-of (string/ascii-lower (first args)) ["none" "remove"])) nil
                     (= 2 (length args)) [(checked-pick (args 0) (args 1)) (args 1)]
                     [(model-provider (args 0)) (args 0)])
          joined [;(array/slice chain 0 (min (- slot 1) (length chain))) ;(if pair [pair] [])
                  ;(array/slice chain (min slot (length chain)))]
          kept @[]]
      (each p joined (unless (find |(deep= $ p) kept) (array/push kept p)))
      (config/set-in! ["failover" "chain"] (map (fn [[p m]] @{"provider" p "model" m}) kept))
      (backups-card main))
    (backups-card main)))

# ------------------------------------------------------------ /models and /think

(defn- words-of [args] (filter |(not (empty? $)) (string/split " " (string/trim (or args "")))))

(defn room-models-command
  "/models ARGS in ROOM of HOST at TARGET, run as AGENT: the model ROOM
  runs on, or a pick of one for ROOM alone; where the platform's messages
  carry choices, a picker card. Text, or [TEXT CONTROLS]."
  [host room target agent args]
  (def words (words-of args))
  (def here (if (target :thread-id) "thread" "channel"))
  (def cards (get-in host [:platform :choices]))
  (defn page [word] (or (and word (scan-number word)) 1))
  (defn paged? [tail] (or (empty? tail) (and (= "page" (string/ascii-lower (first tail))) (= 2 (length tail)))))
  (def providers (map first (listing-providers)))
  (cond
    (and (not (empty? words)) (index-of (string/ascii-lower (first words)) ["list" "aux"]))
    (string/join (seq [[p n] :in (listing-providers)] (string p ": " (string/join ((provider-models p) 0) ", "))) "\n")
    (and (not (empty? words)) (= "backups" (string/ascii-lower (first words))))
    (backups-command (slice words 1) (picker-current host room target agent))
    (and cards (paged? words))
    (providers-card host room target agent (page (get words 1)))
    (empty? words)
    (let [[provider model why] (lane-model host room target agent)]
      (if model
        (string "this " here " runs " (if provider (string provider "/") "") model ", "
                (if (= why :room) (string "picked for this " here) "set by its agent"))
        (let [[p m] (default-target)]
          (string "this " here " runs the organism's default: " p "/" m
                  "\n/models PROVIDER MODEL picks one for this " here " alone"))))
    (and (= 1 (length words)) (index-of (string/ascii-lower (first words)) ["default" "reset"]))
    (do (set-room-model host room nil nil)
      (let [[p m] (lane-model host room target agent)]
        (string "this " here " runs " (if m (string (if p (string p "/") "") m) "the organism's default") " from its next ask")))
    (and (paged? (slice words 1)) (index-of (first words) providers))
    (if cards
      (models-card host room target agent (first words) (page (get words 2)))
      (string (first words) ": " (string/join ((provider-models (first words)) 0) ", ")))
    (> (length words) 2) (errorf "no model %s" (string/join words " "))
    (let [model (last words)
          provider (if (= 2 (length words)) (checked-pick (first words) model) (model-provider model))
          said (string "this " here " runs " provider "/" model " from its next ask; the organism's default is unchanged")]
      (set-room-model host room provider model)
      (if cards
        (let [[text controls] (effort-card provider model provider/efforts nil)]
          [(string said "\n\n" text) controls])
        said))))

(defn room-effort-command
  "/think ARGS in ROOM of HOST at TARGET, run as AGENT: a reasoning effort
  for ROOM alone, or a picker card where the platform carries choices."
  [host room target agent args]
  (def words (words-of args))
  (def here (if (target :thread-id) "thread" "channel"))
  (def cards (get-in host [:platform :choices]))
  (def [provider model] (picker-current host room target agent))
  (def ladder provider/efforts)
  (def current (lane-effort host room target))
  (cond
    (and cards (empty? words)) (effort-card provider model ladder current)
    (empty? words) (string "this " here " uses " provider "/" model " at " (or current "provider default"))
    (and (= 1 (length words)) (index-of (string/ascii-lower (first words)) ["default" "reset"]))
    (do (set-room-effort host room nil)
      (string "this " here " follows " provider "/" model "'s provider default from its next ask"))
    (or (> (length words) 1) (not (index-of (string/ascii-lower (first words)) ladder)))
    (errorf "%j is not a reasoning effort %s/%s offers; the ladder: %s" (string/join words " ") provider model
            (string/join ladder " "))
    (do (set-room-effort host room (string/ascii-lower (first words)))
      (string "this " here " uses " provider "/" model " at " (string/ascii-lower (first words))
              " from its next ask; the organism's default is unchanged"))))
