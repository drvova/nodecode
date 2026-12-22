# settings-sheet.janet -- /settings: the settings this home's organism
# reads, as a sheet in the middle of the window, each row saying its value
# and Enter changing it through the dialog that owns it.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/settings-sheet.lisp, narrowed: upstream builds its pages
# from the config route's schema (every section a cell or the core
# declares, each field typed and probed); the Janet organism declares no
# such schema, so this sheet lists what the Janet port reads -- General
# (the theme, the transcript view), Models (the default model, the
# reasoning effort, the providers with a saved key), Channels (the chat
# channels /gateway setup walks) and Account -- and hands each change to
# the dialog that writes it (/themes, /details, the models picker, the
# effort ladder, the connect wizard, the channel walk, /login).  The pages
# upstream draws from sections the Janet port does not have (reflections,
# memory, team, schedules, web search, chrome, guard, voice, updates,
# the desktop notice and welcome brief, diagnostics, the background gateway
# unit) are not listed.  Notifications lists the one setting of it this
# shell reads, tui.notification_popups ("Popups", Off by default), which
# Enter switches where it stands.

(import ../provider)
(import ../config)
(import ../util)
(import ../channel-setup :as cs)
(import ./composer)
(import ./sheet)
(import ./dialog)
(import ./themes)
(import ./account-meter)
(import ./models)
(import ./gateway :as gw)

(defn- target-text []
  (def t (try (provider/target) ([_] nil)))
  (if (and t (t "model")) (string (t "provider") " · " (t "model")) "Not set"))

(defn- model-text
  "The default model by its name in the models picker (the flash a pick
  says names it so too), the id where no list names it."
  []
  (def t (try (provider/target) ([_] nil)))
  (or (and t (models/model-name (t "provider") (t "model"))) (and t (t "model")) "Not set"))

(defn- effort-text
  "The rung chosen, else Default and the rung it resolves to, as the
  ladder marks Default current."
  []
  (def t (try (provider/target) ([_] nil)))
  (cond (nil? (and t (t "effort"))) "Not set"
        (t "effort_set") (t "effort")
        (string "Default (" (t "effort") ")")))

(defn- connected-providers []
  (def all (try (provider/providers) ([_] @{})))
  (seq [name :in (sort (keys all)) :when (models/provider-ready? name (all name))]
    name))

(defn- providers-text
  "The Providers row's badge over PROVIDERS, the ready ones: counted as the
  Connect list badges them, a local one apart from the connected ones."
  [providers]
  (def all (try (provider/providers) ([_] @{})))
  (def local (count |(models/local-provider? (all $)) providers))
  (def connected (- (length providers) local))
  (def words (filter truthy? [(when (pos? connected) (string connected " connected"))
                              (when (pos? local) (string local " local"))]))
  (if (empty? words) "None" (string/join words " · ")))

(defn- popups-text []
  (if (= true (try (config/get-in ["tui" "notification_popups"]) ([_] nil))) "On" "Off"))

(defn switch-popups
  "Switch tui.notification_popups and give ITEM, its row, the new value."
  [item]
  (config/set-in! ["tui" "notification_popups"] (not= "On" (popups-text)))
  (config/invalidate)
  (put item :badge [(popups-text) :muted]))

(def- turn-end-words {"bell" "Bell" "notification" "Notification" "off" "Off"})
(defn- turn-end-text []
  (def v (try (config/get-in ["tui" "notify_on_turn_end"]) ([_] nil)))
  (or (turn-end-words v) "Bell"))

(defn switch-turn-end
  "Step tui.notify_on_turn_end through bell, notification and off, and give
  ITEM, its row, the new value."
  [item]
  (def order ["bell" "notification" "off"])
  (def now (or (find |(= (turn-end-words $) (turn-end-text)) order) "bell"))
  (config/set-in! ["tui" "notify_on_turn_end"] (order (% (inc (index-of now order)) 3)))
  (config/invalidate)
  (put item :badge [(turn-end-text) :muted]))

(def- channel-secrets
  "The secrets each channel needs, by the base its _env / _file pair names."
  {"telegram" ["token"] "slack" ["bot_token" "app_token"] "discord" ["bot_token"]})

(defn- secret-names?
  "Whether SECTION's BASE secret resolves the way the channel reads it: its
  _env names a variable set to something, or its _file a file that is there."
  [section base]
  (def env (section (string base "_env")))
  (def file (section (string base "_file")))
  (defn named? [v] (and (string? v) (pos? (length (string/trim v)))))
  (or (and (named? env) (named? (os/getenv env)))
      (and (named? file) (truthy? (os/stat (util/expand-home file))))))

(defn channel-badge
  "CH's row in Channels: Not set, Incomplete, or Set.  SECTION, the
  organism's word on channels.CH once it came (read-config): Set only when
  it needs nothing more, who may write included.  Until then, from this
  home's config: Incomplete while a secret it needs is unnamed, or named
  but not there (a variable unset, a file missing)."
  [ch &opt section]
  (def table (config/get-in ["channels" ch]))
  (cond (if section (not (section "present")) (not (dictionary? table))) ["Not set" :muted]
        section (if (= "complete" (section "needs")) ["Set" :muted] ["Incomplete" :warn])
        (all |(secret-names? table $) (get channel-secrets ch []))
        ["Set" :muted]
        ["Incomplete" :warn]))

(var read-config
  "(fn [model]) -> the organism's settings (GET /api/gateway/config), each
  section with what it still needs.  Blocks: run off the loop.  A test
  gives its own."
  (fn [model] (gw/api (model :client) "GET" "/api/gateway/config" nil 10)))

(defn- channel-sections
  "The channels.* sections of ANSWER, read-config's, by channel."
  [answer]
  (tabseq [sec :in (or (and (dictionary? answer) (answer "sections")) [])
           :when (and (dictionary? sec) (string? (sec "key")) (string/has-prefix? "channels." (sec "key")))]
    (string/slice (sec "key") (length "channels.")) sec))

(defn settings-items
  "The sheet's rows over MODEL: headings, then each setting with its value
  as the badge and :act naming the action ACTIONS keeps for it."
  [model]
  (def theme (or (themes/saved-theme-selection) (themes/configured-theme-name)))
  (def view (if (= :developer (model :tool-detail)) "Developer" "Standard"))
  (def providers (connected-providers))
  @[@{:label "General" :heading true}
    @{:label "Theme" :badge [theme :muted] :act :theme
      :doc "The palette every shell on this machine paints with. Enter picks one, previewed as you move."}
    @{:label "Transcript view" :badge [view :muted] :act :details
      :doc "Standard groups a turn's calls under one line, each with a plain comment; Developer shows every call on its own as its code and previews what it wrote. Ctrl+O switches it too."}
    @{:label "Models" :heading true}
    # The rail has room for the model; the pane names its provider too.
    @{:label "Default model" :badge [(model-text) :muted] :now (target-text) :act :models
      :doc "The model a new session starts on (general.default_model). Enter opens the models picker."}
    @{:label "Reasoning effort" :badge [(effort-text) :muted] :act :effort :search "thinking"
      :doc "How hard the default model thinks before it answers, on its own ladder. /effort sets this session's, and this one too while the session runs the default model."}
    @{:label "Providers" :badge [(providers-text providers) :muted] :act :connect
      :search (string/join [;providers "api key"] " ")
      :doc (string "Providers ready: " (if (empty? providers) "none yet" (string/join providers ", "))
                   ". Enter connects another, its key checked before it is saved.")}
    @{:label "Channels" :heading true}
    ;(seq [ch :in ["telegram" "slack" "discord"]
           :let [section (get (model :channel-sections) ch)
                 badge (channel-badge ch section)]]
       @{:label (cs/display-label ch) :act [:channel ch]
         :badge badge :search "bot token chat"
         # What it still needs, in the organism's words, as /status says it.
         :now (when (and section (= "Incomplete" (badge 0))) (string "Incomplete: " (section "needs")))
         :doc (string "Talk to this organism from " (cs/display-label ch) ". Enter walks its setup: the token, the check, who may write.")})
    @{:label "Notifications" :heading true}
    @{:label "Popups" :badge [(popups-text) :muted] :act :popups :search "tui notification_popups"
      :doc "Show notification popups in the top-right corner. Off by default; notices remain available in /cells."}
    @{:label "Turn end" :badge [(turn-end-text) :muted] :act :turn-end :search "tui notify_on_turn_end bell"
      :doc "How a turn that ends while the terminal is in the background calls you back: the terminal bell, a desktop notification (OSC 9), or Off. Enter steps through them."}
    @{:label "Account" :heading true}
    # The footer's meter knows whether this home is signed in: the one
    # action that applies, with the state beside it; both while unknown.
    ;(let [m (account-meter/meter model)
           known (and m (not (nil? (m :signed-in))))
           in (and known (m :signed-in))]
       [;(if (and known in) []
           [@{:label "Sign in" :act :login :search "login" :badge (when known ["Signed out" :muted])
              :doc "Sign in to your nodecode account in the browser."}])
        ;(if (and known (not in)) []
           [@{:label "Sign out" :act :logout :search "logout" :badge (when known ["Signed in" :success])
              :doc "Sign this organism out of your nodecode account."}])])])

(defn- detail [item]
  [;(if-let [why (item :refused)] [[why :danger] ["" nil]] [])
   [(or (item :doc) "") :foreground]
   ["" nil]
   ;(if-let [b (item :badge)] [[(string "Now: " (or (item :now) (b 0))) :muted]] [])])

(defn- switch-row
  "Run SWITCH on ITEM, the row of S chosen.  One that cannot be saved says
  why in the row's own text, whole: the key row has no room for it.  A
  narrow sheet opens that text."
  [s item switch]
  (try (switch item)
    ([e] (put item :refused (string "That did not work: " e))
         (put s :detail-offset 0)
         (when (s :stacked) (put s :open true)))))

(defn open-settings-sheet
  "/settings: every setting the Janet port reads.  ACTIONS maps each row's
  :act (:theme :details :models :effort :connect :login :logout, and
  :channel with the channel's name) to (fn [model &opt arg]).  AT, a row's
  label, is where the selection opens (the row a picker came back from),
  QUERY the search typed there before it."
  [model actions &opt at &named query]
  (var s nil)
  (set s (sheet/open-list-sheet
    model "Settings" (settings-items model) detail
    [["enter" "change"] ["esc" "close"]]
    :query (or query "")
    :on-enter (fn [model s item]
                (unless (item :heading)
                  (def act (item :act))
                  # What the Enter before this one said is not about this one.
                  (composer/show-status model nil)
                  (put s :flash nil)
                  (each i (s :items) (put i :refused nil))
                  (cond
                    (= act :popups) (switch-row s item switch-popups)
                    (= act :turn-end) (switch-row s item switch-turn-end)
                    (do
                      (if (indexed? act) ((actions (act 0)) model (act 1)) ((actions act) model))
                      # Esc in what that opened, a walk of several steps
                      # too, comes back here on this row (after its own
                      # cancel, a theme's preview put back), its search
                      # still typed; so does the pick that closes it, the
                      # row saying the new value.
                      (def opened (dialog/current model))
                      (def query (s :query))
                      (when (and opened (not= opened s))
                        (put model :return-on-pick
                             (dialog/come-back-to model (fn [model] (open-settings-sheet model actions (item :label) :query query)))))))))))
  (defn seat [at]
    (when-let [i (find-index |(if (= at :channels) (and (indexed? ($ :act)) (= :channel (($ :act) 0))) (= at ($ :label)))
                             (sheet/list-sheet-visible s))]
      (put s :sel i)
      (sheet/list-sheet-move s 0)))
  (defn reread []
    (def was (sheet/list-sheet-chosen s))
    (put s :items (settings-items model))
    (when was
      (seat (was :label))
      (when-let [now (sheet/list-sheet-chosen s)] (put now :refused (was :refused)))))
  # A model or an effort lands after its pick, off the loop: the rows are
  # read again once the target the footer reads has moved.
  (def paint (s :paint))
  (put s :target (model :target))
  (put s :paint (fn [model s width height]
                  (unless (= (s :target) (model :target))
                    (put s :target (model :target))
                    (reread))
                  (paint model s width height)))
  (when at (seat at))
  # What each channel still needs is the organism's to say: asked each
  # time the sheet opens (back from a setup too), the rows read again
  # when it answers; no answer leaves them as this home's config reads.
  (dialog/off-loop model (fn [] (read-config model))
                   (fn [model answer]
                     (unless (dialog/off-loop-failure answer)
                       (put model :channel-sections (channel-sections answer))
                       (when (= s (dialog/current model)) (reread)))))
  nil)
