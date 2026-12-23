# models.janet -- /models in the full-screen TUI: the models picker, the
# connect wizard that saves a provider's key after asking the provider
# whether it takes it, and the reasoning-effort view.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/commands/models.lisp and dispatch.lisp's
# open-models-picker, src/tui/models-wizard.lisp's connect dialog (its
# steps: provider, API key, checking, result) and accounts.lisp's
# open-effort-view.  The rows come from the organism's control surface
# (/api/gateway/models, /api/gateway/target); a key is saved in this
# home's auth.json, where the organism's provider layer reads it.
#
# /models has upstream's four tabs: Main, Auxiliary (the model side work
# runs on, general.auxiliary_model), Decider (general.decider_model) and
# Backup (the failover chain, its triggers and Test).  Narrowed, said
# here: the provider list
# is the providers this build and its config know (no models.dev fetch,
# no custom-provider id step, no cell install for a provider a cell
# serves); a provider on this machine (Ollama) is offered without a key.

(import ../json)
(import ../provider)
(import ../account)
(import ../config)
(import ../secrets)
(import ../util)
(import ../verbs)
(import ../ui/list)
(import ../ui/text)
(import ./dialog)
(import ./format)
(import ./composer)
(import ./editor)
(import ./history)
(import ./model :as m)
(import ./transcript/layout :as lay)
(import ./paint)
(import ./waiting)

(def seg lay/seg)
(def row dialog/picker-row)

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)

(var- refreshing
  "While a /models open's listing refresh is in flight, what each list opened
  since waits to be told with (fn [model answer]); else nil."
  nil)

(def key-check-seconds "How long the key check waits for the provider." 15)

(def key-pages
  "Where a provider's key is made."
  {"anthropic" "console.anthropic.com"
   "openai" "platform.openai.com"
   "google" "aistudio.google.com"
   "openrouter" "openrouter.ai/keys"})

(defn model-name
  "Model MDL of provider P by its name in the models picker, as its rows and
  the lines a pick says name it; nil where no list names it."
  [p mdl]
  (def listed (when mdl (find |(and (= p ($ "provider")) (= mdl ($ "model")))
                              (first (try (provider/model-choices) ([_] [[]]))))))
  (get listed "name"))

(defn- show [model text &named error-p about wrap]
  (composer/show-status model text :error-p error-p :about about :wrap wrap))

# ------------------------------------------------------------- the key check

(defn local-provider?
  "Whether provider NAME's SPEC is served on this machine: no key to ask for."
  [spec]
  (def base (or (get spec "base_url") ""))
  (truthy? (or (string/find "127.0.0.1" base) (string/find "localhost" base))))

(defn provider-ready?
  "Whether provider NAME with SPEC can serve a turn now: local, or keyed."
  [name spec]
  (def k (try (provider/credential name spec) ([_] nil)))
  (or (local-provider? spec) (and (string? k) (not= k "public"))))

(defn key-check-request "provider/key-check-request, as a step of the shell's own." [name spec key]
  (provider/key-check-request name spec key))

(defn refusal-words
  "A key check's refusal: `(HTTP 400): API key not valid', the provider's
  own words from a JSON answer, never its raw body."
  [status body]
  (def decoded (try (json/decode (string (or body ""))) ([_] nil)))
  (def said (and (dictionary? decoded)
                 (or (and (dictionary? (decoded "error")) (get-in decoded ["error" "message"]))
                     (and (string? (decoded "error")) (decoded "error"))
                     (decoded "message"))))
  (string "(HTTP " status ")"
          (if (and (string? said) (pos? (length (string/trim said))))
            # The first sentence: the rest is the provider repeating itself.
            (let [line (first (string/split "\n" (string/trim said)))
                  stop (string/find ". " line)]
              (string ": " (if stop (string/slice line 0 stop) (string/trimr line ".")))) "")))

(defn check-key
  "Ask provider NAME whether it takes KEY: [:ok], [:unchecked] where it
  answers any key, [:refused words] or [:unreachable words]."
  [name spec key]
  (def [verdict r] (provider/check-key name spec key key-check-seconds))
  (case verdict
    :works [:ok]
    :unchecked [:unchecked]
    # The provider's own words when its answer carries them, never its raw body.
    :refused [:refused (refusal-words (r :status) (r :body))]
    [:unreachable (if (dictionary? r) (string "HTTP " (r :status)) r)]))

(var key-check
  "(fn [name spec key] -> verdict): how the wizard asks a provider about a
  key; CHECK-KEY unless a test stands in for the provider."
  check-key)

(defn save-key
  "Keep KEY as provider NAME's in this home, nil to take its key out, and
  forget the models listed with the one before.  => why it was not saved,
  nil when it was."
  [name key]
  (def why (try (do (account/save-provider-api-key name key) nil) ([e] (secrets/failure-text e))))
  (unless why (try (provider/drop-provider-models [name]) ([_] nil)))
  why)

# ------------------------------------------------------------- the wizard

(defn- env-variable
  "The variable of the environment provider NAME's KEY is in, or nil."
  [name spec key]
  (find |(and (string? $) key (= key (os/getenv $)))
        ["NODECODE_API_KEY" (get spec "api_key_env")
         (string (string/ascii-upper (string/replace-all "-" "_" name)) "_API_KEY")
         "ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN" "GOOGLE_API_KEY" "GEMINI_API_KEY" "OPENAI_API_KEY"]))

(defn key-elsewhere
  "Where the key provider NAME with SPEC is sent comes from, when it is not
  the one saved here, which alone is replaced and removed here; else nil."
  [name spec]
  (def key (try (provider/credential name spec) ([_] nil)))
  (cond
    (account/own-provider? name) (string name "'s key is your nodecode.ai account's: /logout takes it out, /login gets a new one")
    (and key (= key (secrets/saved-key name))) nil
    (env-variable name spec key) (string name "'s key is in " (env-variable name spec key) ": change it where that is set")
    (get spec "api_key") (string name "'s key is api_key in config.jsonc: change it there")
    (local-provider? spec) (string name " runs on this machine: it needs no key")
    (provider-ready? name spec) (string name " is signed in with an account, not a saved key")))

(defn provider-badge
  "The connect step's word for a ready provider NAME with SPEC: `local'
  for one served on this machine (no key; nothing says it answers),
  `connected (env)' for a key the environment holds, else `connected'."
  [name spec]
  (if (local-provider? spec)
    ["local" :muted]
    [(if (env-variable name spec (try (provider/credential name spec) ([_] nil))) "connected (env)" "connected") :success]))

(defn- unconnected-providers
  "The names of the providers this build and its config know that have no key yet."
  []
  (sort (seq [[n s] :pairs (try (provider/providers) ([_] {})) :when (not (provider-ready? n s))] n)))

(defn provider-rows
  "The connect step's rows: every provider this build and its config know
  or a key is saved for, the connected ones Suggested; :saved, a row whose
  saved key can be replaced and removed.  An auth.json that does not read
  heads them: its providers stand unconnected for it alone."
  []
  (def saved (try (secrets/saved-key-ids) ([_] [])))
  (def known (provider/providers))
  (each id saved (unless (known id) (put known id (or (provider/catalog-provider-spec id) {}))))
  (def all (sort-by first (pairs known)))
  (def on (filter (fn [[n s]] (provider-ready? n s)) all))
  (def off (unconnected-providers))
  [;(if-let [why (config/auth-trouble)] [(row :label why :heading true :tone :danger :wrap true)] [])
   ;(if (empty? on) [] [(row :label "Suggested" :heading true)
                        ;(seq [[n s] :in on] (row :label n :value n :badge (provider-badge n s)
                                                  :saved (and (index-of n saved) (not (account/own-provider? n)))))])
   ;(if (empty? off) [] [(row :label "Connect another" :heading true)
                         ;(seq [n :in off] (row :label n :value n :detail (or (key-pages n) "")))])])

(defn- runs-on
  "What runs on provider P's models: MODEL's session, new sessions, side work
  and the backups, each with its model; nil when nothing does."
  [model p]
  (defn on [t] (when (= p (get t "provider")) (or (model-name p (t "model")) (t "model"))))
  (def [now-p now-mdl _ state] (paint/footer-identity model))
  (def here (when (= state :configured) (on {"provider" now-p "model" now-mdl})))
  (def new (let [t (try (provider/target) ([_] {}))] (unless (t "unconfigured") (on t))))
  (def side (on (config/get-in ["general" "auxiliary_model"])))
  (def backups (keep on (provider/backup-chain)))
  (def said [;(if (and here (= here new)) [(string "this session and new sessions run on " here)]
                [;(if here [(string "this session runs on " here)] []) ;(if new [(string "new sessions start on " new)] [])])
             ;(if side [(string "side work runs on " side)] [])
             ;(if (empty? backups) [] [(string (util/and-list backups) (if (= 1 (length backups)) " is a backup" " are backups"))])])
  (unless (empty? said) (string/join said "; ")))

(defn- result-dialog
  "The connect step's :result: WORDS (and REMEDY, a muted row of its own),
  CONTEXT the step's name, Enter on a row, Esc back.  AGAIN names the row
  that tries."
  [model words retry back &named remedy context again]
  (dialog/open-picker-dialog model "Connect"
                             [(row :label (or again "Try another key") :value :retry) (row :label "Back to providers" :value :back)]
                             (fn [model v] (if (= v :retry) (retry model) (back model)) nil)
                             :kind :connect :context (or context "Key not checked") :subtitle "Credential setup needs attention."
                             # Wrapped, not cut: the end is what says what to do.
                             :on-width (fn [d panel]
                                         (def room (dialog/docked-panel-room panel))
                                         (defn said [t tone] (map |[(seg :text $ :tone tone)] (text/wrap (or t "") room :soft true)))
                                         (put d :summary-rows @[;(said words :danger) ;(if remedy (said remedy :muted) [])]))
                             :summary-scrolls true :hint "enter select  esc back" :on-cancel back))

(defn- checking-dialog
  "The connect step's :checking: a clock counting up to the wait; Esc goes
  BACK, the answer still to come left unread."
  [model name back]
  (def since (os/clock :monotonic))
  (dialog/open-picker-dialog model "Connect" @[] nil
                             :kind :connect :context "API key"
                             :subtitle (string "Asking " name " whether it takes this key, waiting up to " key-check-seconds " seconds.")
                             :empty-label "0.0s" :hint "esc back"
                             :on-cancel (fn [model] (back model) (show model (string name ": key not saved")))
                             :on-tick (fn [model d]
                                        (def shown (string/format "%.1fs" (- (os/clock :monotonic) since)))
                                        (unless (= shown (d :empty-label)) (put d :empty-label shown) true))))

(defn- hint-without-enter
  "HINT, a key row as text, with Enter's key left out: on a row that is
  already the choice Enter has nothing to change."
  [hint]
  (peg/replace '(* "enter " (some (if-not "  " 1)) "  ") "" hint))

(defn open-connect-dialog
  "The connect wizard: a provider, then its key, then the provider's
  answer.  ON-SUCCESS gets (model provider) once a key is saved (or a
  ready provider picked); nil, a ready provider has nothing to do (Enter
  is not offered there, and says so in place).  A saved key is replaced
  with F2, the old one kept until the provider takes the new, and removed
  with Delete, asked first.  ON-CANCEL (model) on Esc.
  CONTEXT labels the header (a walk's step), SEARCH is typed there already."
  [model on-success &named on-cancel context hint select search]
  (var top nil)
  # Back to the provider list as it was left: its row, its search, and
  # whatever the walk hung on it (setup's arrows).
  (defn back [model]
    (if top (dialog/back-to model top)
      (open-connect-dialog model on-success :on-cancel on-cancel :context context :hint hint)))
  # The key saved, or why not, with the way to save it again: no provider
  # is asked twice, and nothing is typed twice, for a disk that was full.
  (defn keep [model name key checked]
    (if-let [why (save-key name key)]
      (result-dialog model (if checked (string name " took the key, but it could not be saved") "The key could not be saved")
                     (fn [model] (keep model name key checked)) back
                     :again "Try again" :context "Key not saved" :remedy (util/capitalized why))
      (do (dialog/set-dialog model nil)
        # Saved off the loop, no key closes the list: back to what opened it.
        (unless on-success (dialog/leave-chain model))
        (show model (string name ": key saved" (if checked "" (string "; " name " " provider/public-listing-words))) :wrap true)
        (when on-success (on-success model name)))))
  (defn spec-of [name] (or (get (provider/providers) name) (provider/catalog-provider-spec name) {}))
  (defn ask-key [model name spec]
    # Whose key is in the title's row, so a short panel's rows are left to
    # the line under the field.
    (def d (dialog/picker-dialog :title "Connect" :kind :connect :context (string name " · API key")
                                 :input-label "API key" :input-secret true
                                 # Under the field, where it wraps: where to get a key is what matters.
                                 # How the key is kept is said there too, as channel setup
                                 # says it of a token: the key row names only keys.
                                 :input-context (string (if-let [p (key-pages name)] (string "Get a key at " p ". ") "")
                                                        "Kept in a 0600 file, never shown.")
                                 :hint "enter save  esc back"))
    (put d :on-input
         (fn [model key]
           (cond
             (nil? key) (back model)
             (empty? (string/trim key)) (dialog/dialog-input-refuse d "Paste the key first")
             (do
               (def checking (checking-dialog model name back))
               (dialog/off-loop model (fn [] (key-check name spec (string/trim key)))
                                (fn [model verdict]
                                  (when (= checking (dialog/current model))
                                    (def v (if (dialog/off-loop-failure verdict) [:unreachable (dialog/off-loop-failure verdict)] verdict))
                                    (case (v 0)
                                      :ok (keep model name (string/trim key) true)
                                      :unchecked (keep model name (string/trim key) false)
                                      :refused (result-dialog model (string name " refused the key " (v 1))
                                                              (fn [model] (ask-key model name spec)) back
                                                              :context "Key refused"
                                                              :remedy (when-let [p (key-pages name)] (string "Check it at " p)))
                                      (result-dialog model (string "Could not ask " name ": " (v 1))
                                                     (fn [model] (ask-key model name spec)) back
                                                     :context "Not reached")))))))))
    # No key is asked for that could not be saved.
    (if-let [why (config/auth-trouble)]
      (do (back model) (show model (string why ": mend it first") :error-p true :wrap true))
      (dialog/set-dialog model d)))
  (defn remove-key [model name]
    (def used (runs-on model name))
    (dialog/come-back-to model top)
    (dialog/open-picker-dialog
      model (string "Remove " name "'s key?")
      [(row :label "Keep it" :value false) (row :label "Remove the key" :value true :tone :danger)]
      (fn [model yes]
        (dialog/back-to model top)
        (when yes
          (if-let [why (save-key name nil)]
            (show model (string name "'s key was not removed: " why) :error-p true :wrap true)
            (do (put top :rows (provider-rows))
              (dialog/forget-visible-memo top)
              (dialog/picker-reseat-selection top name)
              (show model (string name ": key removed"
                                  (if-let [left (or (key-elsewhere name (spec-of name))
                                                    (when used (string used ": pick another model in /models")))]
                                    (string "; " left) ""))
                    :wrap true))))
        nil)
      :kind :connect
      :subtitle (string (if used (string (util/capitalized used) ". ") "") "It is deleted from this machine; " (if-let [p (key-pages name)] (string "end it at " p) (string "end it at " name)) " too if it leaked.")
      :hint "enter select  esc back  ↑↓ navigate"))
  (set top (dialog/open-picker-dialog
    model "Connect" (provider-rows)
    (fn [model name]
      (def spec (spec-of name))
      (cond
        (not (provider-ready? name spec)) (do (ask-key model name spec) nil)
        on-success (do (on-success model name) nil)
        # Ready, and nothing to go on to: the list stays, saying so.
        (do (dialog/back-to model top)
          (string name (if (local-provider? spec) " runs on this machine: it needs no key" " is already connected")))))
    :kind :connect :searchable true :search (or search "") :search-placeholder "Type to search providers…"
    :context (or context "") :subtitle "Choose a provider."
    :hint (or hint (string "enter select  esc " (if on-cancel "back" "close") "  ↑↓ navigate"))
    :hint-for (fn [d]
                (def r (dialog/picker-highlighted-row d))
                (string (if (and (nil? on-success) (get r :badge)) (hint-without-enter (d :hint)) (d :hint))
                        (if (get r :saved) "  f2 replace key  del remove key" "")))
    :on-rename (fn [model d]
                 (when-let [name (dialog/picker-highlighted-value d)]
                   (if-let [why (key-elsewhere name (spec-of name))] (show model why :wrap true)
                     (ask-key model name (spec-of name)))))
    :on-delete (fn [model name]
                 (cond (get (dialog/picker-highlighted-row top) :saved) (do (remove-key model name) nil)
                       (or (key-elsewhere name (spec-of name)) (config/auth-trouble) (string name " has no key saved"))))
    :on-cancel on-cancel))
  # SELECT, the provider a walk comes back to, is where the list opens.
  (when-let [i (and select (find-index |(= select ($ :value)) (dialog/picker-visible-rows top)))]
    (put top :selection i))
  nil)

# ------------------------------------------------------------- the picker

(defn- narrow-name
  "NAME less its first word, `Claude Opus 5.5' as `Opus 5.5', where every
  one of NAMES, its provider's models, opens with that word: it tells none
  of them apart.  Nil where it does, or where only a version would be left."
  [name names]
  (def lead (string (first (string/split " " name)) " "))
  (def rest (string/slice name (min (length name) (length lead))))
  (when (and (all |(string/has-prefix? lead $) names) (peg/find :a rest)) rest))

(defn- no-models-text
  "That provider P lists no model, and what to do where it runs here."
  [p]
  (if (local-provider? (get (provider/providers) p {}))
    (string "No models from " p ": start it on this machine, then connect it again")
    (string "No models listed under " p)))

(defn- unlisted-text
  "Why the models answer's row R, a provider it could list no model of, has
  none, or that its list is on its way when it is one of FETCHING."
  [r fetching]
  (cond (index-of (r "provider") fetching) "Reading the list…"
        (r "empty") (no-models-text (r "provider"))
        (string "Couldn't list its models: " (r "reason"))))

(defn models-rows
  "The picker's rows from a /api/gateway/models answer: each provider's
  models under its one heading, [provider model] the value.  The answer
  runs newest first across providers: they stand in the order it first
  names them, each one's models in its order.  The providers it could list
  none of (unlisted) follow, a :note under the heading saying why, or that
  its list is being read when it is one of FETCHING.  OWN, the [provider
  model] in use, has a row whether or not its provider lists it."
  [answer &opt own fetching]
  (def out @[])
  (def unlisted (tabseq [r :in (or (get answer "unlisted") [])] (r "provider") r))
  (def listed (let [ms (or (get answer "models") [])
                    [p m] (or own [])]
                (if (or (nil? p) (nil? m) (find |(and (= p ($ "provider")) (= m ($ "model"))) ms)) ms
                  [;ms {"provider" p "model" m}])))
  (defn named [r] (or (r "name") (r "model")))
  (def by-provider (group-by |($ "provider") listed))
  (each p (distinct [;(map |($ "provider") listed) ;(sort (keys unlisted))])
    (def of-p (or (by-provider p) []))
    (def names (map named of-p))
    (array/push out (row :label p :heading true))
    (when-let [r (unlisted p)]
      (array/push out (row :heading true :note true :key p :tone :muted :wrap true
                           :label (unlisted-text r (or fetching [])))))
    (each r of-p
      (array/push out (row :label (named r) :label-narrow (narrow-name (named r) names) :value [p (r "model")]
                           :key p :detail (if-let [c (r "context")] (string (if (number? c) (format/format-token-count c) c) " context") "")
                           # The window's size only qualifies the name: narrow, it goes before
                           # the name loses its version (Claude Sonnet 5… is no model).
                           :detail-yields true))))
  out)

(defn- chain-pairs [state] (seq [b :in (or (and state (state "chain")) [])] {"provider" (b "provider") "model" (b "model")}))

(defn- without-model
  "[CHAIN SAID]: STATE's chain to write back less MDL of provider P.  An
  entry no turn could use goes too, for the gateway refuses a chain that
  holds one: SAID says so of those beside MDL, empty where there are none."
  [state p mdl]
  (def others (filter |(not (and (= ($ "provider") p) (= ($ "model") mdl))) (chain-pairs state)))
  (def [flawed kept] (map |(filter $ others) [provider/backup-flaw |(not (provider/backup-flaw $))]))
  [kept (if (empty? flawed) ""
          (string " · took out " (util/plural (length flawed) "backup") " with no provider or model too"))])

(defn- effort-dropped-text
  "What a pick's line adds when its answer V says the rung set before it
  has no row on the new model; empty otherwise."
  [v]
  (if-let [r (v "effort_dropped")]
    (string " · reasoning effort back to Default (it has no " r ")")
    ""))

(defn- leave-backups
  "Take [provider model] TOKENS, now the main model, out of the backup
  chain: a backup equal to the main model fails as it does.  THEN gets
  (model left), LEFT what the pick's line says when the chain held it and
  lets it go."
  [model tokens then]
  (api-call model "GET" "/api/gateway/failover" nil
            (fn [model v]
              (def held (find |(= tokens [($ "provider") ($ "model")]) (if (v :error) [] (chain-pairs v))))
              (if (nil? held) (then model nil)
                (let [[chain said] (without-model v ;tokens)]
                  (api-call model "POST" "/api/gateway/failover" {"chain" chain}
                            (fn [model r]
                              (then model (unless (r :error)
                                            (string " (taken out of the backups: a backup must be another model)" said))))))))))

(defn unsaved-default
  "Why the default a pick moves too was not saved, from the route's answer
  V; nil when it was, or the pick moves none."
  [v]
  (when (= "failed" (v "shared_config")) (v "shared_config_error")))

(defn land-model
  "Land the picked [provider model]: LANDS :session pins this session and
  makes it the default, and the line says new sessions start on it too when
  the default was another; :default moves the gateway default alone.  A
  backup it was leaves the chain, and the line says so.  THEN gets (model
  picked-or-nil said).  QUIET says nothing on success and hands THEN the
  line it held as SAID: the next view (setup's next step, the effort view)
  would lose its hints under a status, so it says it after.  The model the
  session already runs on is said as already on it.  Every line names the
  model by NAME, its name in the list, as the list and its already-default
  line do; `provider/model' where no name is given.  BACK, the list it was
  picked on, is where a refusal is read (dialog/back-refused); KEY, as
  waiting/saving's."
  [model tokens lands then &named quiet name back key]
  (def [p mdl] tokens)
  (def shown (or name (string p "/" mdl)))
  (def [now-p now-mdl] (paint/footer-identity model))
  (def already (and (= lands :session) (= p now-p) (= mdl now-mdl)))
  (def path (if (= lands :session) (string "/api/gateway/sessions/" (m/session-id model) "/model") "/api/gateway/model"))
  (waiting/saving
    model "Saving…"
    (fn [done]
      (api-call model "POST" path {"provider" p "model" mdl}
                (fn [model v]
                  (if (v :error) (done model v)
                    (leave-backups model tokens (fn [model left] (done model v left)))))))
    (fn [model v &opt left]
      (if (v :error)
        (do (dialog/back-refused model back
                                 (waiting/not-done (if (= lands :default) "Default model not saved" "Model not changed") "Saving…" (v :error)))
          (when then (then model nil nil)))
        (let [moved (v "default_moved")
              said (string (cond (= lands :default) (string "Default model: " shown)
                                 already (string "Already on " shown (if moved ": new sessions start on it now too" ""))
                                 (string "Model: " shown (if moved ", for new sessions too" "")))
                           (or left "")
                           (effort-dropped-text v))
              unsaved (unsaved-default v)
              held (and quiet (not unsaved))]
          (paint/refresh-target model)
          (unless held
            (composer/say-late model (string said (if unsaved (string " (not saved: " unsaved ")") ""))))
          (when then (then model tokens (when held said))))))
    :key key))

(defn- in-order?
  "Whether every token of WANTED stands in HAY's tokens in order, each
  taken once: `sonnet 5 5' is in `claude sonnet 5 5', not in `claude sonnet
  5' or `claude haiku 4 5'.  A word of three letters or more may be the
  start of one (`son')."
  [hay wanted]
  (var at 0)
  (var ok true)
  (each w wanted
    (when ok
      (def i (do (var i at)
                 (while (and (< i (length hay))
                             (not (or (= w (hay i))
                                      (and (>= (length w) 3) (peg/match '(some (range "az")) w)
                                           (string/has-prefix? w (hay i))))))
                   (++ i))
                 i))
      (if (< i (length hay)) (set at (inc i)) (set ok false))))
  ok)

(var open-models-picker nil)
(def models-tabs
  "/models' strip: Main, the model this session runs on and new sessions
  start on; Auxiliary, the model side work runs on -- the two share the
  model rows; Decider, no chat model, its own rows alone; Backup, the
  failover chain every session shares.  A list opened on one provider's
  models is titled with it on Main and Auxiliary: the others show no model
  rows, so theirs stays Models."
  [{:label "Main" :value "main" :match (fn [r _] (index-of (r :tab) [nil "main"]))}
   {:label "Auxiliary" :value "aux" :match (fn [r _] (index-of (r :tab) [nil "aux"]))}
   {:label "Decider" :value "decider" :title "Models" :match (fn [r _] (= "decider" (r :tab)))}
   {:label "Backup" :value "backup" :title "Models" :match (fn [r _] (= "backup" (r :tab))) :search-placeholder "Type to search backups…"
    # Add a backup… and the triggers stay under a search that finds none of
    # them: the words say it was the backups that were searched.
    :search-noun "backup"}])

(defn- tab-named "The tab WORD names, by its label or its value, or nil." [word]
  (get (find |(or (= word (string/ascii-lower ($ :label))) (= word ($ :value))) models-tabs) :value))

(defn- connect-then-models
  "The Connect list, then the models of the provider connected there, in the
  picker OPTS open; Esc in that is back in Connect on the provider.  BACK
  (model) is Connect's own Esc, nil to close; SEARCH and SELECT as
  open-connect-dialog takes them."
  [model opts &named back search select]
  (open-connect-dialog model
                       (fn [model p]
                         (open-models-picker model ;opts :provider p
                                             :on-cancel (fn [model] (connect-then-models model opts :back back :search search :select p))))
                       :on-cancel back :search search :select select))

(defn- model-named
  "The one of MODELS a line's WORDS name, TYPED as said: its id, with or
  without the provider, or the name the list shows; nil for none or several."
  [models words typed]
  (defn lower [x] (string/ascii-lower (if (string? x) x "")))
  (def [p mdl] (if (= 2 (length words)) words [nil nil]))
  (or (and p (find |(and (= (lower p) (lower ($ "provider"))) (= (lower mdl) (lower ($ "model")))) models))
      (let [named (filter |(or (= typed (lower ($ "model")))
                               (= typed (string (lower ($ "provider")) "/" (lower ($ "model"))))
                               (= typed (lower ($ "name"))))
                          models)]
        (when (= 1 (length named)) (first named)))))

(defn- stale-listings
  "The providers whose listing is past its time, or was never fetched."
  []
  (try (provider/stale-provider-ids) ([_] [])))

(defn- list-anew
  "Have the gateway fetch the listings of IDS anew, its cells' hooks on a
  listing run; THEN gets (model answer), /api/gateway/models' answer after."
  [model ids then]
  (api-call model "POST" "/api/gateway/provider-models/refresh" {"ids" ids}
            (fn [model _] (api-call model "GET" "/api/gateway/models" nil then))))

(defn land-model-named
  "/model ARGS: `PROVIDER MODEL', `provider/model', a model's id or name,
  or words of it (`sonnet 5.5'), set as this session's model and the default once the
  provider's listing names it; a provider alone opens the list of its models,
  a tab's name (`backup') the list on that tab, and `connect' the Connect
  list, at the provider named after it; refused, said, the line put back to fix,
  otherwise (a model nobody serves would only fail the next turn).  Words
  that name nothing are looked for once more in the listings fetched anew,
  where some are past their time or were never fetched.  WORD
  is the command as typed (model, models), put back as it was."
  [model args &opt word]
  (def word (or word "model"))
  # The line goes back as typed; the refusal names the command in lower case.
  (def said (string/ascii-lower word))
  (def line (string "/" word " " (string/trim args)))
  # Said late, a refusal stays under what was typed since.
  (defn refuse [why] (composer/refuse-line model line why :stays (not (composer/unoccupied? model))))
  # A quoted name is the name, as a shell reads it.
  (def [typed-words unclosed] (verbs/typed-words args said))
  (when unclosed (break (refuse unclosed)))
  (def args (string/join typed-words " "))
  (def words (util/words (string/replace-all "/" " " args)))
  # Loose words (`sonnet 5.5'): tokens of one listed model's provider and
  # name, punctuation aside.
  (defn loose [x] (string/ascii-lower (string/join (peg/match ~(any (+ (/ (set "-._/") " ") (<- 1))) x))))
  (defn tokens [x] (util/words (loose x)))
  (def wanted (tokens args))
  (def typed (string/ascii-lower args))
  # A tab's name (`auxiliary', or `aux'), or `connect': no model's, as the
  # listing this shell reads has it, so its list opens with nothing to wait for.
  (def tab (tab-named typed))
  (def own-word (and (or tab (= "connect" typed))
                     (not (model-named (try (first (provider/model-choices)) ([_] [])) words typed))))
  (cond
    (empty? words)
    (refuse (string "/" said " takes PROVIDER MODEL, or words of its name; /" said " alone opens the list"))
    (and own-word tab) (open-models-picker model :tab tab)
    own-word (connect-then-models model [])
    (do
    (composer/show-work model :models "Reading the model list…")
    (var stale nil)
    (api-call model "GET" "/api/gateway/models" nil
              (fn landing [model v]
                # Over another dialog, or a draft typed since, no list opens.
                (defn opening [f]
                  (if (composer/unoccupied? model) (f)
                    (composer/say-late model (string "The model list is read: " line " opens it"))))
                (def all (if (v :error) [] (or (get v "models") [])))
                (def [p mdl] (if (= 2 (length words)) words [nil nil]))
                (defn lower [x] (string/ascii-lower (if (string? x) x "")))
                (def exact (model-named all words typed))
                # The models loose WANTED words name.
                (defn named-by [wanted]
                  (def found (seq [m :in all
                                   :let [hay (tokens (string (m "provider") " " (m "model")))]
                                   :when (in-order? hay wanted)]
                               [m (- (length hay) (length wanted))]))
                  # Of several, the one the words name with least left over
                  # (`sonnet 5' is claude-sonnet-5, not claude-sonnet-5-5).
                  (def least (min ;(map last found) math/inf))
                  (def closest (filter |(= least (last $)) found))
                  # Words with no version (`opus') name a family when every
                  # model they match is one family, its words the same once the
                  # versions are set aside: its first in the listing's order,
                  # the newest.  A word every family shares (`claude') names none.
                  (def versioned (some |(peg/match ~(some :d) $) wanted))
                  (defn family [m] (string/join (filter |(not (peg/match ~(some :d) $)) (tokens (string (m "provider") " " (m "model")))) " "))
                  (def one-family (= 1 (length (distinct (map |(family (first $)) found)))))
                  (cond (and (not versioned) one-family) [(first (first found))]
                        (and versioned (= 1 (length closest))) [(first (first closest))]
                        (map first found)))
                (def hits (if exact [exact] (named-by wanted)))
                # Words no model's name holds, each read as its nearest
                # spelling there (`sonet' sonnet; a version is left as typed):
                # the models, or the provider, a slip likely meant, at most 3.
                (def providers (distinct (map |($ "provider") all)))
                (def all-tokens (distinct (mapcat |(tokens (string ($ "provider") " " ($ "model"))) all)))
                (def respelt (map |(if (or (index-of $ all-tokens) (peg/match ~(some :d) $)) $
                                     (or (first (verbs/nearest-words $ all-tokens)) $))
                                  wanted))
                (def near-models
                  (when (not= respelt wanted)
                    (if-let [prov (and (one? (length respelt)) (find |(= (respelt 0) (lower $)) providers))]
                      [prov]
                      (let [ms (named-by respelt)
                            one (= 1 (length (distinct (map |($ "provider") ms))))]
                        (map |(if one ($ "model") (string ($ "provider") "/" ($ "model")))
                             (array/slice ms 0 (min 3 (length ms))))))))
                # The tab, or `connect', a slip likely meant (`bakup', `auxil'):
                # where no model is close, or it is the closer.
                (def own-words [;(map |(lower ($ :label)) models-tabs) "connect"])
                (def near (if (or (empty? (or near-models []))
                                  (every? (map |(index-of $ own-words) (or (verbs/nearest-words typed [;all-tokens ;own-words]) [nil]))))
                            (verbs/choice-near typed own-words)
                            near-models))
                # The provider P names, in any case, as the listing spells it.
                (def p-named (when p (get (find |(= (lower p) (lower ($ "provider"))) all) "provider")))
                # `connect', and the provider named after it.
                (def connecting (and (not exact) (= "connect" (lower (words 0)))))
                # The provider this build knows that the words name: P, the
                # first word typed, or the word after `connect'; and it again
                # where it is not connected, listing no model.
                (def [known spec] (or (when-let [w (if connecting mdl (words 0))]
                                        (find |(= (lower w) (lower ($ 0))) (pairs (provider/providers))))
                                      [nil nil]))
                (def unconnected (unless (or (nil? known) (find |(= (lower known) (lower $)) providers) (provider-ready? known spec))
                                   known))
                (def choice (verbs/leading-choice words |(model-named all (string/split " " $) (string/ascii-lower $))))
                # A provider named alone (`/models anthropic') opens its list.
                (def provider-named (when (and (= 1 (length words)) (not exact))
                                      (find |(= typed (lower ($ "provider"))) all)))
                (def again (when (and (nil? stale) (empty? hits) (not (or connecting provider-named unconnected (v :error))))
                             (set stale (stale-listings))
                             (not (empty? stale))))
                (unless again (composer/show-work model :models))
                (cond again (list-anew model stale landing)
                      (and connecting (or (= 1 (length words)) unconnected))
                      (opening |(connect-then-models model [] :search unconnected))
                      # Connected already: its models, as Enter on it in Connect opens.
                      (and connecting known) (opening |(open-models-picker model :provider known))
                      (and connecting p)
                      (refuse (verbs/no-such-text "provider" mdl (string "/" said " connect lists them")
                                                  :near (verbs/choice-near mdl (keys (provider/providers)))))
                      connecting
                      (refuse (verbs/extra-words-text (string "connect " (words 1)) (array/slice words 2)
                                                      (string "/" said " connect " (words 1) " takes nothing after it") :command said))
                      (v :error) (refuse (string "Couldn't check the model list: " (v :error)))
                      provider-named (opening |(open-models-picker model :provider (provider-named "provider")))
                      (= 1 (length hits)) (land-model model [((hits 0) "provider") ((hits 0) "model")] :session nil :name ((hits 0) "name"))
                      (and (empty? hits) p-named)
                      (refuse (verbs/no-such-text "model" mdl (string "/" said " alone lists them") :under p-named
                                                  :near (let [ids (seq [m :in all :when (= p-named (m "provider"))] (m "model"))
                                                              [one some] (verbs/resolve-choice mdl ids)]
                                                          (if one [one] some))))
                      # A provider this build knows that has no key yet: no
                      # model of it is listed till one is saved.
                      (and (empty? hits) unconnected)
                      (refuse (string (verbs/curly unconnected) " is not connected: /models > Connect a provider… saves its key"))
                      # Set up, and no model of it listed: why, never that
                      # there is no such provider.
                      (and (empty? hits) known (not (find |(= (lower known) (lower $)) providers)))
                      (refuse (if-let [r (find |(and (= known ($ "provider")) (not ($ "empty"))) (or (v "unlisted") []))]
                                (string "Couldn't list the models of " known ": " (r "reason"))
                                (no-models-text known)))
                      # A model named right, then words it does not take.
                      (and (empty? hits) choice)
                      (refuse (verbs/extra-words-text (choice 0) (choice 1) (string "/" said " " (choice 0) " takes nothing after it")
                                                      :command said))
                      # A tab named right, then words it does not take.
                      (and (empty? hits) (> (length words) 1) (tab-named (lower (words 0))))
                      (refuse (verbs/extra-words-text (words 0) (array/slice words 1)
                                                      (string "/" said " " (lower (words 0)) " takes nothing after it") :command said))
                      # PROVIDER MODEL whose first word is in no model's name: no such provider.
                      (and (empty? hits) p (not (some |(in-order? (tokens (string ($ "provider") " " ($ "model"))) (tokens p)) all)))
                      (refuse (verbs/no-such-text "provider" p (string "/" said " alone lists them")
                                                  :near (get (verbs/resolve-choice p providers) 1)))
                      (empty? hits) (refuse (verbs/no-such-text "model" args (string "/" said " alone lists them") :near near))
                      # What to do first, so a narrow status row still shows it;
                      # the ids bare when they share one provider.
                      (let [one (= 1 (length (distinct (map |($ "provider") hits))))]
                        (refuse (string "“" args "” matches " (length hits) " models; name one: "
                                        (string/join (map |(if one ($ "model") (string ($ "provider") "/" ($ "model")))
                                                          (array/slice hits 0 (min 3 (length hits)))) ", ")
                                        (if (> (length hits) 3) ", …" ""))))))))))

(defn- iso-seconds
  "ISO, a fact's UTC time, as epoch seconds, or nil."
  [iso]
  (when-let [[y mo d h mi sec] (and (string? iso)
                                    (peg/match ~(* (number 4) "-" (number 2) "-" (number 2) "T"
                                                   (number 2) ":" (number 2) ":" (number 2)) iso))]
    (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds sec})))

(defn- backup-test-words
  "How ENTRY's newest test (Test backups) went, `✓ 0.6 s' or `✗ ' and why
  not, or nil when none is known."
  [entry]
  (def tested (get entry "tested"))
  (when (dictionary? tested)
    (if (tested "ok") (string "✓ " (string/format "%.1f" (or (tested "seconds") 0)) " s")
      (string "✗ " (tested "reason")))))

(defn backup-record-words
  "What history says of ENTRY, one backup of the route's chain: how its
  newest test (Test backups) went, how long ago a turn last used it, and how
  many chain moves it rescued.  The test goes first: a narrow row keeps a
  detail's first parts, and the answer just asked for is the one to keep."
  [entry]
  (def at (iso-seconds (entry "answered_at")))
  (def tried (or (entry "tried") 0))
  (def tested (backup-test-words entry))
  (string (if tested (string "tested " tested " · ") "")
          (if at (string "last used " (util/duration-text (- (os/time) at) :coarse true) " ago") "not used yet")
          (if (pos? tried) (string " · rescued " (or (entry "rescued") 0) "/" tried) "")))

(defn backup-name
  "Backup B ({\"provider\" \"model\"}) as MODEL-ROWS (the picker's own rows)
  name its model, the id where they do not list it; one with no model by
  its provider."
  [b model-rows]
  (or (get (find |(deep= ($ :value) [(b "provider") (b "model")]) (or model-rows [])) :label)
      (find |(not (or (= :null $) (util/blank? $))) [(b "model") (b "provider")] "unnamed")))

(defn backup-rows
  "The rows only /models' Backup tab shows, over STATE -- the failover
  route's answer, nil while its read is out: the chain in the order a
  failing turn tries it (Enter takes one out), Add, Test, and the triggers
  as rows Enter switches.  A backup is named as MODEL-ROWS (the picker's
  own rows) name its model, the id where they do not list it."
  [state &opt model-rows]
  (defn own [& kv] (row :tab "backup" ;kv))
  (defn named [b] (backup-name b model-rows))
  (def none (and state (not (state :error)) (empty? (or (state "chain") []))))
  [(own :label (if none "No backups yet · a failing model ends the turn" "Tried in order · enter takes one out") :heading true)
   ;(cond
      (nil? state) [(own :label "Reading backups…" :detail "")]
      (state :error) [(own :label "Could not read backups" :detail (state :error) :value :again)]
      [;(seq [[i b] :pairs (or (state "chain") [])]
          (own :label (string (inc i) ". " (named b))
               # The provider last: the label names the model already.
               :detail (if-let [flaw (provider/backup-flaw b)] (string flaw ": cannot be used")
                         (string (backup-record-words b) " · " (b "provider")))
               # Narrow, the answer still stands beside the name, its mark alone at the least.
               :detail-narrow (when-let [t (backup-test-words b)] [t (string/slice t 0 (length "✓"))])
               # The backup itself, not only its place: the one that takes
               # its place is another row (a click that ran one is not
               # taken for a click on the next).
               :value [:backup :remove i (b "provider") (b "model")]))
       (own :label "Add a backup…" :detail "pick a model; it goes last" :value [:backup :add] :search-stays true)
       ;(if (every? (map provider/backup-flaw (or (state "chain") []))) [] [(own :label "Test backups" :detail "asks each backup once" :value [:backup :test])])
       # The triggers are no backups for the tab's search to list among its
       # matches: they stay whole under them and Add a backup…, under their
       # heading, and a search that names one there goes to it.
       (own :heading true :search-stays true)
       (own :label "Switch when the model hits" :heading true :search-stays true)
       ;(seq [t :in (or (state "triggers") [])]
          (own :label (string (if (t "on") "✓" " ") " " (t "label"))
               :detail (if (t "on") "on · enter turns it off" "off · enter turns it on")
               :value [:backup :toggle (t "id")] :search-stays true :found-in-place true))])
   (own :heading true)])

(defn- has-rungs?
  "Whether AUX (the auxiliary-model route's answer) names a model with
  reasoning rungs to choose from."
  [aux]
  (not (empty? (or (get aux "efforts") []))))

(defn- keep-off-auxiliary
  "Leave the auxiliary model AUX names out of the catalog's ROWS on /models'
  Auxiliary tab, whose first row it is already (`auxiliary-rows'), and its
  provider's heading where it has no other model, nor a note to head.  Main
  still lists both."
  [aux rows]
  (def in-use [(get aux "provider") (get aux "model")])
  (var head nil)
  (each r rows
    (def main-alone (or (and (r :heading) (not (r :note))) (deep= (r :value) in-use)))
    (put r :tab (when main-alone "main"))
    (cond (and main-alone (r :heading)) (set head r)
          (and head (not main-alone)) (put head :tab nil))))

(defn auxiliary-rows
  "The rows only /models' Auxiliary tab shows, over AUX (the auxiliary-model
  route's answer) and the catalog's MODEL-ROWS: what the auxiliary model
  runs, the one in use with the rung side work runs it at, and Same as
  main, which takes it out. The one in use comes first, so the tab opens
  on it, its name whole: a narrow panel lets its provider and rung go
  first, as every model's size does."
  [aux model-rows]
  (defn own [& kv] (row :tab "aux" ;kv))
  # Not read, nothing here is known to be in use.
  (def unread (or (nil? aux) (aux :error)))
  (def p (and (not unread) (string? (aux "provider")) (aux "provider")))
  (def m (and p (aux "model")))
  (def named (and p (find |(deep= ($ :value) [p m]) model-rows)))
  (def in-use ["in use" :success])
  [(own :label "Side calls, recaps, summaries" :heading true)
   ;(if p [(own :label (if named (named :label) m) :label-narrow (get named :label-narrow) :badge in-use :value [:aux p m]
                 :detail (string p (if (has-rungs? aux) (string " · " (aux "effort")) ""))
                 :detail-yields true :cut-tight true)] [])
   (own :label "Same as main" :label-narrow "As main" :detail "each session's model" :badge (unless (or p unread) in-use) :value [:aux :default])
   (own :heading true)])

(defn decider-address
  "BASE, a decider's base URL, as a row says where it answers: host:port."
  [base]
  (def m (peg/match ~(* (thru "://") (<- (to (+ "/" -1)))) (or base "")))
  (if m (m 0) (or base "")))

(defn decider-rows
  "The rows only /models' Decider tab shows, over STATE (the decider-model
  route's answer): what a decider answers, each decider with its model and
  where it answers, and None -- the one in use first."
  [state]
  (defn own [& kv] (row :tab "decider" ;kv))
  (def unread (or (nil? state) (state :error)))
  (def in-use (and (not unread) (string? (state "provider")) (state "provider")))
  (def choices
    (array/concat
      (seq [d :in (or (and (not unread) (state "deciders")) [])
            :let [here (= in-use (d "id"))]]
        [here (own :label (d "name")
                   :detail (string (d "model") " · " (if (d "local") "local · " "") (decider-address (d "base_url")))
                   :badge (when here ["in use" :success])
                   :value [:decider (d "id")])])
      @[[(not in-use) (own :label "None" :detail "nothing decides" :badge (unless (or in-use unread) ["in use" :success]) :value [:decider nil])]]))
  [(own :label "Judgments as probabilities" :heading true)
   ;(if (and state (state :error)) [(own :label "Could not read deciders" :detail (state :error) :value :again)] [])
   ;(map |($ 1) (filter |($ 0) choices)) ;(map |($ 1) (filter |(not ($ 0)) choices))
   (own :heading true)])

(defn- tab-index [tab] (or (find-index |(= tab ($ :value)) models-tabs) 0))


(defn test-summary
  "The status a backup test's ANSWER is said as: a single backup by name
  with how long it took, several as how many answered -- each one's time is
  on its row -- and why any did not.  Named as MODEL-ROWS name them
  (`backup-name')."
  [answer &opt model-rows]
  (def results (or (answer "results") []))
  (def n (length results))
  (def failed (filter |(not ($ "ok")) results))
  (defn named [r] (backup-name r model-rows))
  (case n
    0 "No backups to test"
    1 (let [r (results 0)]
        (if (r "ok") (string (named r) " answered in " (string/format "%.1f" (or (r "seconds") 0)) " s")
          (string (named r) " did not answer: " (r "reason"))))
    (string (- n (length failed)) " of " n " backups answered"
            ;(map |(string " · " (named $) " did not: " ($ "reason")) failed))))

(varfn decider-answers?
  "Whether anything takes a connection at BASE (http://HOST:PORT...), within
  two seconds."
  [base]
  (def m (peg/match ~(* "http" (? "s") "://" (<- (some (if-not (set ":/") 1))) (? (* ":" (<- :d+)))) (string base)))
  (when m
    (def [host port] [(m 0) (or (get m 1) (if (string/has-prefix? "https" base) "443" "80"))])
    (try (ev/with-deadline 2 (:close (net/connect host port)) true) ([_] false))))

(defn- land-decider
  "Pin decider ID (nil: None), picked on LIST; a decider nothing answers
  for is said so."
  [model list id]
  (waiting/saving
    model "Saving…"
    |(api-call model "POST" "/api/gateway/decider-model" {"provider" (or id :null)} $)
    (fn [model v]
      (cond
        (v :error) (dialog/back-refused model list (v :error))
        (nil? id) (composer/say-late model "Decider: none; nothing decides")
        (do (def said (string "Decider: " (v "provider") "/" (v "model") " at " (v "base_url")))
            (composer/say-late model said)
            (dialog/off-loop model (fn [] (decider-answers? (v "base_url")))
                             (fn [model up]
                               (unless (= true up)
                                 (composer/say-late model (string said ": nothing answers there yet, so judgments go without it")
                                                     :error-p true)))))))))

(defn- unsaved-effort-text
  "What an effort's line adds when the session took it and the default did
  not (`unsaved-default'); empty otherwise."
  [v]
  (if-let [why (unsaved-default v)] (string " (not saved as the default: " why ")") ""))

(defn apply-effort
  "Land EFFORT (nil: the model's own) on this session from its next turn,
  and as the default when the session runs on the default's model; with
  DEFAULT, on the default model alone (/settings), where a default that
  could not be saved is a refusal: nothing changed.  THEN gets the model and
  the route's answer, or false when it refused.  BACK, the ladder it was
  picked on, is where a refusal is read (dialog/back-refused); KEY, as
  waiting/saving's."
  [model effort then &named default back key]
  (waiting/saving
    model "Saving…"
    |(api-call model "POST" (if default "/api/gateway/model" (string "/api/gateway/sessions/" (m/session-id model) "/effort"))
               {"effort" (or effort :null)} $)
    (fn [model v]
      (def why (or (when-let [e (v :error)] (waiting/not-done (string "Reasoning effort not " (if default "saved" "changed")) "Saving…" e))
                   (when-let [unsaved (and default (unsaved-default v))] (string "Reasoning effort not saved: " unsaved))))
      (if why (do (dialog/back-refused model back why) (then model false))
        (do (paint/refresh-target model) (then model v))))
    :key key))

(defn effort-landed-text
  "What a landed EFFORT is said as: the rung, or for Default (nil) Default,
  as the ladder's row and /settings' name it; the rung the model's own
  comes to is on that row and in the footer, and a line long enough to
  name it too would push the keys off /settings' key row at 80 columns.
  ANSWER, the session's target as the route then gave it: on a model other
  than the default's the rung is this session's alone, and says so; so it does
  where the default could not be saved, with why.
  WAS, the rung set before it (:default for none) when known: the same one
  is said as already set."
  [model effort answer &opt was]
  (def already (and was (= was (or effort :default))))
  (def base (get answer "default"))
  (def own (and (dictionary? base)
                (not (and (= (base "provider") (answer "provider")) (= (base "model") (answer "model"))))))
  (string (if already "Reasoning effort is already " "Reasoning effort: ") (or effort "Default")
          (if (or own (unsaved-default answer)) ", for this session" "")
          (unsaved-effort-text answer)))

(defn open-effort-view
  "The target's reasoning ladder: ON-EFFORT (model effort) takes the pick,
  Default the model's own (nil).  Returns the dialog; its :effort-now is
  the rung set when it opened (:default for none), once read.  STEP, a
  walk's step (setup's): Enter on the rung set already takes it, and the
  walk goes on.  AUX, the auxiliary model's name, makes it that model's
  ladder instead: its Default is its lightest rung.  DEFAULT makes it the
  configured default model's ladder (/settings), whatever this session
  runs on."
  [model on-effort &named context hint on-cancel step aux default]
  (var d nil)
  # The rung the target runs at now, as the route says it (Default's too).
  (var runs nil)
  # The whole answer it came in: the default's model beside this session's.
  (var target nil)
  # The rung set already (its badge): Enter has nothing to change there, so
  # the key row offers none, and an Enter says so and keeps the ladder.
  (defn on-current? [] (and (not step) (get (dialog/picker-highlighted-row d) :badge)))
  (defn already [effort]
    (if aux
      (string aux " already runs at " runs (if (= effort :default) ", its lightest rung" ""))
      (effort-landed-text model (if (= effort :default) nil effort) target (d :effort-now))))
  (set d (dialog/open-picker-dialog
           model "Reasoning effort" @[]
           (fn [model effort]
             (if (on-current?)
               (do (dialog/back-to model d) (already effort))
               (do (on-effort model (if (= effort :default) nil effort)) nil)))
           :kind :think :empty-label (if aux "Reading the auxiliary model…" "Reading the target…") :context (or context "")
           :hint (or hint "enter select  esc close  ↑↓ navigate") :on-cancel on-cancel
           :hint-for (fn [d] (if (on-current?) (hint-without-enter (d :hint)) (d :hint)))))
  (defn read [model]
   (put d :refresh nil)
   (api-call model "GET" (cond aux "/api/gateway/auxiliary-model"
                              default "/api/gateway/target"
                              (string "/api/gateway/target?session_id=" (m/session-id model))) nil
            (fn [model v]
              (when (= d (dialog/current model))
                (if (v :error) (dialog/read-failed d "Could not read the reasoning effort" (v :error) read)
                  # No rung chosen is Default, current, and names the rung it
                  # comes to, as /settings and the footer do; not the rung it
                  # resolves to, which is no choice made.
                  (let [now (if (v "effort_set") (v "effort") :default)
                        # The auxiliary model's side calls have no decider to pick a rung.
                        efforts (filter |(not (and aux (= $ "auto"))) (or (v "efforts") []))]
                    (set runs (v "effort"))
                    (set target v)
                    (put d :effort-now now)
                    (put d :subtitle (string (or (model-name (v "provider") (v "model"))
                                                (string (or (v "provider") "") "/" (or (v "model") "")))
                                            (cond aux ", the auxiliary model" default ", the default model" "")))
                    (put d :rows @[(row :label "Default" :value :default
                                        :detail (cond aux (string (first efforts) ", the lightest it offers")
                                                      (and (= now :default) (v "effort")) (string "the model's own: " (v "effort"))
                                                      "the model's own")
                                        :badge (when (= now :default) ["current" :success]))
                                   ;(seq [e :in efforts]
                                      (row :label e :value e :badge (when (= e now) ["current" :success])
                                           :detail (when (= e "auto") "the decider picks the rung per turn")))])
                    (put d :selection (max 0 (or (find-index |(= ($ :value) now) (d :rows)) 0)))))
                (dialog/forget-visible-memo d)))))
  (read model)
  d)

(defn- open-auxiliary-ladder
  "The reasoning ladder of [P MDL], the auxiliary model in use, NAMED as the
  list shows it, over LIST, the picker it was opened from: a rung picked
  lands and closes both, Esc goes back to LIST, saying SAID when given (the
  pick that led here), else nothing: nothing changed."
  [model list [p mdl] named &opt said]
  (defn open? [d] (= d (dialog/current model)))
  (var ladder nil)
  (set ladder
       (open-effort-view
         model
         # The ladder stays until the rung has landed: a refusal is said on it.
         (fn [model effort]
           (dialog/set-dialog model ladder)
           (waiting/saving
                     model "Saving…"
                     |(api-call model "POST" "/api/gateway/auxiliary-model"
                                {"provider" p "model" mdl "effort" (or effort :null)} $)
                     (fn [model r]
                       (if (r :error) (composer/say-late model (r :error) :error-p true :about ladder)
                         (do (when (open? ladder) (dialog/set-dialog model nil) (dialog/leave-chain model))
                           (composer/say-late model (string "Auxiliary model: " (or named (string p "/" mdl)) " at "
                                                              (if (r "effort_set") (r "effort") (string (r "effort") ", its lightest rung")))))))
                     :key ladder))
         :aux (or named mdl) :hint "enter select  esc back  ↑↓ navigate"
         :on-cancel (fn [model]
                      (dialog/set-dialog model list)
                      (when said (show model said :about list))))))

(defn- land-auxiliary
  "Land TOKENS -- [p m], or :default for Same as main -- as the auxiliary
  model, NAME the one the list shows.  LIST, the picker it was picked on,
  stays open until the answer; TAKE gets it first, for LIST's rows.  A model
  with rungs to choose opens its reasoning ladder over LIST: the pick's
  line is said once that closes unpicked, back on LIST, never over the
  ladder's hints."
  [model list take tokens &opt name]
  (defn close [] (dialog/set-dialog model nil) (dialog/leave-chain model))
  (defn open? [] (= list (dialog/current model)))
  (waiting/saving
            model "Saving…"
            |(api-call model "POST" "/api/gateway/auxiliary-model"
                       (if (= tokens :default) {"model" :null} {"provider" (tokens 0) "model" (tokens 1)}) $)
            (fn [model v]
              (unless (v :error) (take v))
              (cond (v :error) (composer/say-late model (v :error) :error-p true :about list)
                    (= tokens :default) (do (when (open?) (close))
                                          (composer/say-late model "Auxiliary model: each session's own (Same as main)"))
                    (let [landed (string "Auxiliary model: " (or name (string/join tokens "/")) (effort-dropped-text v))]
                      (cond
                        # Left while the pick was on its way: only said.
                        (not (open?)) (composer/say-late model landed)
                        (empty? (or (v "efforts") [])) (do (close) (composer/say-late model landed))
                        (open-auxiliary-ladder model list tokens name landed)))))
            :key [:aux tokens]))

(defn- open-pick-ladder
  "The reasoning ladder of the main model just picked, SAID, the pick's
  line, said once it closes.  Over a draft or another dialog begun since
  LIST, where it was picked, closed nothing opens: the line says what sets
  the effort."
  [model list said]
  (var ladder nil)
  (if (composer/unoccupied? model list)
    (set ladder (open-effort-view
                  model
                  (fn [model effort]
                    (apply-effort model effort
                                  (fn [model ok]
                                    (when ok (composer/say-late model (string said " · reasoning effort: " (or effort "Default") (unsaved-effort-text ok)))))
                                  :back ladder))
                  :on-cancel (fn [model] (composer/say-late model said))))
    (composer/say-late model (string said " · /think sets its effort"))))

(set open-models-picker
  (fn open-models-picker
    [model &named lands then provider tab setup select search chain on-cancel]
    # ON-CANCEL (model), when given, is Esc's way back (to the Connect step
    # a provider's list was opened from) in place of closing.
    (def lands (or lands :session))
    (var state nil)
    (var aux nil)
    (var decider nil)
    (var model-rows @[])
    # Every provider's, for a backup's or the auxiliary's name: either may
    # be another provider's than the one the list is opened on.
    (var all-rows @[])
    # Why the list could not be read, said over its rows (the Connect row
    # stays, so the list is never empty and the empty label never shows).
    (var load-error (when (model :disconnected) "the organism is not connected"))
    # Whether the list has been read: before, no models is no news.
    (var listed false)
    (def loading "Loading the model list…")
    # The providers whose listings are being fetched for this list, and what
    # the list was last answered with.
    (var fetching [])
    (var answer nil)
    (var d nil)
    # Setup's model step and Add a backup list models and no more.
    (def models-alone (or setup (= lands :backup)))
    # Setup's model step has no tabs: it picks the main model alone.
    (defn on-tab [] (if setup "main" (get-in d [:tabs (or (d :tab) 0) :value])))
    # The model the list is about: picked as the default (/settings), the
    # configured default, badged "default"; else the one this session runs
    # on, "main".  A session pinned to another model is not the default.
    (def own-badge (if (= lands :default) "default" "main"))
    (defn own-target []
      (def t (or (if (= lands :default) (try (provider/target) ([_] nil)) (model :target)) {}))
      [(get t "provider") (get t "model")])
    # The default model, picked as the default (/settings): nothing to
    # change, so Enter is not offered there, and says so in place.
    (defn default-already? [r]
      (and (= lands :default) (not setup) (not then) (= "main" (on-tab)) (= "default" (get-in r [:badge 0]))))
    # The auxiliary model or decider in use: nothing for Enter to change
    # there, but the rung of an auxiliary model that has some.
    (defn settled? [r]
      (def v (get r :value))
      (and (indexed? v) (index-of (first v) [:aux :decider]) (r :badge)
           (not (and (= :aux (first v)) (not= :default (v 1)) (has-rungs? aux)))))
    # The one PROVIDER, where no model of it could be listed: why, or in
    # place of a bare error what to do, for one that runs here.
    (defn own-unlisted []
      (when-let [r (find |(= provider ($ "provider")) (or (get answer "unlisted") []))]
        (if (local-provider? (get (provider/providers) provider {})) (merge r {"empty" true}) r)))
    (defn restock [&opt seat]
      (def keep (unless seat (dialog/picker-highlighted-row d)))
      (keep-off-auxiliary aux model-rows)
      # A list the headings sort by provider (Add a backup, setup's) names it
      # once, there: no provider column on every row, still found by search.
      (defn by-heading [rows] (map |(if ($ :heading) $ (merge $ {:key "" :search ($ :key)})) rows))
      (put d :rows (cond
                     # The models alone, no Connect row: unread, the one
                     # thing to do is to read them again.
                     (and models-alone load-error) @[(dialog/unread-row "Couldn't load models" load-error :search-stays true)]
                     # Setup chose the provider a step back: its models alone.
                     models-alone (by-heading (if (and setup provider) (filter |(not ($ :heading)) model-rows) model-rows))
                     @[;(if load-error [(row :label (string "Couldn't load models: " load-error) :heading true :tone :danger)] [])
                       # A provider that lists none says so, and what to do,
                       # over the Connect row: not a list that looks broken.
                       ;(if (and provider listed (not load-error)
                                 (or (own-unlisted) (not (find |(not ($ :heading)) model-rows))))
                          [(row :label (if-let [r (own-unlisted)] (unlisted-text r fetching) (no-models-text provider))
                                # Main's: Auxiliary's rows start at its own heading.
                                :heading true :tone :muted :tab "main")]
                          [])
                       ;(auxiliary-rows aux all-rows) ;(decider-rows decider)
                       # A provider not connected lists no model: its name finds this
                       # row, and a search that finds nothing leaves it.
                       (row :label "Connect a provider…" :value :connect :detail "save a provider's key"
                            :search (string/join (unconnected-providers) " ") :search-stays true)
                       ;model-rows ;(backup-rows state all-rows)]))
      (dialog/forget-visible-memo d)
      # Seated afresh, on the row SELECT names (the row an action left)
      # while it is there, else the first.
      (cond keep (dialog/picker-reseat-selection d (keep :value))
            (and select (find |(deep= select ($ :value)) (dialog/picker-visible-rows d)))
            (dialog/picker-reseat-selection d select)
            (dialog/picker-seat-start d)))
    (defn mark-rows []
      (each r model-rows (put r :badge nil))
      # The model the list is about says so ("main" for this session's,
      # "default" from /settings), which reads true on Auxiliary too, where
      # it is not the auxiliary's own pick.
      (let [own (own-target)]
        (each r model-rows
          (when (deep= (r :value) own)
            (put r :badge [own-badge :success]))))
      # Adding a backup, the configured default is no backup either: the
      # chain is every session's, and a new one starts on the default.
      (when (= lands :backup)
        (let [t (or (try (provider/target) ([_] nil)) {})
              dflt [(get t "provider") (get t "model")]]
          (when-let [r (find |(deep= ($ :value) dflt) model-rows)]
            (unless (r :badge) (put r :badge ["default" :success])))))
      # The ones the chain holds say their place, on every tab that lists
      # the models (Add a backup is handed the chain; the others read it).
      (each [i b] (pairs (or chain (chain-pairs state)))
        (when-let [r (find |(deep= ($ :value) [(b "provider") (b "model")]) model-rows)]
          (unless (r :badge) (put r :badge [(string "backup " (inc i)) :muted])))))
    (defn here [] (when (= d (dialog/current model)) d))
    # The reads that failed, to ask again: path -> [own-tab setter].
    (def unread @{})
    # A step opened over the list (Add a backup) comes back to it: it is
    # read all the same while one stands there.
    (defn read-into [path own-tab setter]
      (api-call model "GET" path nil
                (fn [model v]
                  (put unread path (when (v :error) [own-tab setter]))
                  (setter v)
                  # The tab that shows these rows opens on its first: the one in use.
                  (restock (= own-tab (on-tab))))))
    (defn read-side-again []
      (def failed (pairs unread))
      (table/clear unread)
      (unless (empty? failed)
        (each [_ [_ setter]] failed (setter nil))
        (restock)
        (each [path [own-tab setter]] failed (read-into path own-tab setter))))
    (var read-models nil)
    (defn read-again
      "Ask what could not be read again: its tab is entered, the gateway is
      back, or Enter on the row that says so."
      []
      (unless (model :disconnected)
        (when load-error
          (when models-alone
            (set load-error nil)
            (put d :empty-label loading)
            (restock))
          (read-models))
        (read-side-again)))
    # The chain and the triggers as the route answers them, on the rows.
    (defn take-backups [v] (set state v) (mark-rows))
    # The writes not yet answered, each [CHANGE DONE]: the first is on its way.
    (def writes @[])
    (defn write-next []
      (when-let [[change done] (first writes)
                 [body said] (change)]
        (api-call model "POST" "/api/gateway/failover" body
                  (fn [model v]
                    (array/remove writes 0)
                    (done model v said)
                    (write-next)))))
    (defn write-backups
      "Change the failover route and say what changed, the list staying on
      its Backup tab, its rows brought up to the answer.  CHANGE () answers
      [BODY SAID], read off the chain and triggers when its turn comes: a
      second change made before the first is answered undoes none of it.
      KEY names what it changes: asked again before its answer, it is still
      being saved, no second change."
      [key change]
      (waiting/saving model "Saving…"
                      (fn [done]
                        (array/push writes [change done])
                        (when (one? (length writes)) (write-next)))
                      (fn [model v said]
                        (if (v :error) (composer/say-late model (v :error) :error-p true :about d)
                          (do (take-backups v) (restock)
                            (composer/say-late model said :about d))))
                      :key [:backup ;key]))
    (defn land-aux [tokens &opt name]
      (dialog/set-dialog model d)
      (land-auxiliary model d
                      (fn [v]
                        (set aux v) (restock)
                        (unless (= tokens :default) (dialog/picker-reseat-selection d [:aux ;tokens])))
                      tokens name))
    (set d (dialog/open-picker-dialog
             model "Models" @[]
             (fn [model tokens]
               (cond
                 (= tokens :connect)
                 (let [opts [:lands lands :then then :tab (on-tab)]]
                   (connect-then-models model opts
                                        # Back as it was left (its tab, its search, the Connect row, its
                                        # own way back), read afresh: a key may have been saved.
                                        :back (fn [model] (open-models-picker model ;opts :select :connect
                                                                              :provider provider :on-cancel on-cancel
                                                                              :search (d :search)))
                                        # A provider's name typed here is what to connect.
                                        :search (let [q (string/ascii-lower (string/trim (d :search)))]
                                                  (when (and (not (empty? q))
                                                             (some |(string/find q (string/ascii-lower $)) (unconnected-providers)))
                                                    (d :search)))))
                 (and (indexed? tokens) (= :backup (first tokens)))
                 (case (tokens 1)
                   # Asked first, Keep it on top, as /snapshots' Delete
                   # asks; taken out, the tab is back on Add a backup…, off
                   # the chain, so a second Enter takes out nothing more.
                   :remove (let [chain (chain-pairs state)
                                 name (backup-name (chain (tokens 2)) all-rows)]
                             (dialog/come-back-to model d)
                             (dialog/open-picker-dialog
                               model (string "Take out " name "?")
                               # The name read whole, over a second row on a narrow panel
                               # that cuts the title before it: which one goes.
                               [(row :label "Keep it" :value false)
                                (row :label (string "Take out " name) :value true :tone :danger :wrap true)]
                               (fn [model yes]
                                 (dialog/back-to model d)
                                 (when yes
                                   (dialog/picker-reseat-selection d [:backup :add])
                                   (write-backups tokens (fn []
                                                           (def [chain also] (without-model state (tokens 3) (tokens 4)))
                                                           [{"chain" chain} (string "Took out " name also)])))
                                 nil)
                               :hint "enter select  esc back  ↑↓ navigate"))
                   :toggle (do (dialog/set-dialog model d)
                             (write-backups
                               tokens
                               (fn []
                                 (def triggers (or (state "triggers") []))
                                 (def t (find |(= (tokens 2) ($ "id")) triggers))
                                 [{"on" (seq [x :in triggers :when (if (= x t) (not (x "on")) (x "on"))] (x "id"))}
                                  (string (util/capitalized (t "label"))
                                          (if (t "on") " no longer switches to a backup" " switches to a backup again"))])))
                   # The tab stays while the backups are asked, once however
                   # often Enter is pressed (each asks a model), then each
                   # one's answer is read onto its row.
                   :test (do (dialog/set-dialog model d)
                           (waiting/saving model "Testing backups…"
                                           # A backup is given a minute to answer.
                                           |(api-call model "POST" "/api/gateway/failover/test" {} $ :seconds 90)
                                           (fn [model v]
                                             (if (v :error) (composer/say-late model (string "Couldn't test backups: " (v :error)) :error-p true :about d)
                                               (do (read-into "/api/gateway/failover" nil take-backups)
                                                 (composer/say-late model (test-summary v all-rows) :about d))))
                                           :key :test-backups))
                   # The words typed over Add a backup… search its list where
                   # they name a model there: typed to find the model to add.
                   # Before the models are read nothing says they name none.
                   :add (open-models-picker model :lands :backup :chain (chain-pairs state)
                                            :search (when (or (empty? all-rows)
                                                              (not (empty? (list/rank all-rows (d :search) dialog/picker-search-fields))))
                                                      (d :search))
                                            :then (fn [model picked]
                                                    (dialog/set-dialog model d)
                                                    (when picked
                                                      (put d :search "")
                                                      # Off the chain, as :remove: with the search gone the
                                                      # first row is a backup, and Enter takes that out.
                                                      (dialog/picker-reseat-selection d [:backup :add])
                                                      (write-backups
                                                        picked
                                                        (fn []
                                                          (def b {"provider" (picked 0) "model" (picked 1)})
                                                          (def [others also] (without-model state ;picked))
                                                          [{"chain" [;others b]} (string (backup-name b all-rows) " is backup " (inc (length others)) also)]))))))
                 # In use, with nothing to change: the list stays on it,
                 # saying so, to pick another.
                 (settled? (find |(deep= tokens ($ :value)) (d :rows)))
                 (do (dialog/set-dialog model d) (show model "Already in use"))
                 (and (indexed? tokens) (= :aux (first tokens)))
                 (if (= :default (tokens 1)) (land-aux :default)
                   # The model in use, its rungs the only thing to change.
                   (do (dialog/set-dialog model d)
                     (open-auxiliary-ladder model d (array/slice tokens 1) ((find |(deep= tokens ($ :value)) (d :rows)) :label))))
                 (and (indexed? tokens) (= :decider (first tokens)))
                 (do (dialog/set-dialog model nil) (land-decider model d (tokens 1)))
                 # The main model, the default, or one in the chain already,
                 # is no backup: it fails as that one does.  The list stays,
                 # and says why.
                 (= lands :backup)
                 (if-let [r (find |(deep= tokens ($ :value)) model-rows)
                          taken (r :badge)]
                   (do (dialog/set-dialog model d)
                     (show model (string (r :label) (case (taken 0)
                                                     "main" " is the main model; a backup must be another model"
                                                     "default" " is the default model; a backup must be another model"
                                                     (string " is already " (taken 0))))
                           :error-p true))
                   (do (dialog/set-dialog model nil) (when then (then model tokens))))
                 (= "aux" (on-tab)) (land-aux tokens (get (find |(deep= tokens ($ :value)) model-rows) :label))
                 (default-already? (find |(deep= tokens ($ :value)) model-rows))
                 (do (dialog/back-to model d)
                   (show model (string ((find |(deep= tokens ($ :value)) model-rows) :label) " is already the default model")))
                 # Main: this session's model, then its reasoning effort view,
                 # the pick's line said once that closes.
                 (and (= lands :session) (not then))
                 (land-model model tokens lands
                             (fn [model picked said] (when said (open-pick-ladder model d said)))
                             :quiet true :back d :name (get (find |(deep= tokens ($ :value)) model-rows) :label))
                 # A walk's step stays until its pick is saved, and only then goes on.
                 setup
                 (do (dialog/set-dialog model d)
                   (land-model model tokens lands
                               (fn [model picked &opt said]
                                 (cond (nil? picked) nil
                                       (here) (then model picked)
                                       said (composer/say-late model said)))
                               :quiet true :back d :key d))
                 (land-model model tokens lands then :back d
                             :name (get (find |(deep= tokens ($ :value)) model-rows) :label)))
               nil)
             :kind :models :searchable true :search (or search "") :search-placeholder "Type to search models…"
             :empty-label loading
             :hint (string/replace "esc close" (if on-cancel "esc back" "esc close")
                                   (case lands
                                     :session "enter select  esc close  ↑↓ navigate  tab next tab"
                                     :backup "enter add  esc back  ↑↓ navigate"
                                     # Main, Auxiliary, Decider, Backup: Tab walks them (setup
                                     # has the main one alone).
                                     (if setup "enter select  esc close  ↑↓ navigate" "enter select  esc close  ↑↓ navigate  tab next tab")))
             # Enter says what it does on the tabs' own rows: a switch turns
             # on or off, a backup goes out; on a row in use with nothing to
             # change (settled?) it has nothing to do.
             :hint-for (fn [d]
                         (def r (dialog/picker-highlighted-row d))
                         (def v (get r :value))
                         (def hint (d :hint))
                         (def verb
                           (cond (default-already? r) ""
                                 (not (indexed? v)) nil
                                 (settled? r) ""
                                 # Add a backup: the main model, or one in the chain already.
                                 (and (= lands :backup) (r :badge)) ""
                                 (not= :backup (first v)) nil
                                 (case (v 1)
                                   :toggle (if (get (find |(= (v 2) ($ "id")) (or (get state "triggers") [])) "on") "turn off" "turn on")
                                   :remove "take out"
                                   :add "add"
                                   :test "test")))
                         (cond (nil? verb) hint
                               (empty? verb) (hint-without-enter hint)
                               (string/replace "enter select" (string "enter " verb) hint)))
             :on-cancel (or on-cancel (and then (fn [model] (then model nil))))))
    (unless models-alone
      (dialog/register-picker-tabs d models-tabs (tab-index tab))
      (read-into "/api/gateway/failover" "backup" take-backups)
      (read-into "/api/gateway/auxiliary-model" "aux" (fn [v] (set aux v)))
      (read-into "/api/gateway/decider-model" "decider" (fn [v] (set decider v))))
    # A search that finds nothing says so of the lists it could look through.
    (put d :no-match-label
         (fn [query]
           (def [reading failed]
             (if (index-of (on-tab) ["main" "aux"])
               (let [missing (or (get answer "unlisted") [])
                     of (fn [ok] (seq [r :in missing :let [p (r "provider")]
                                       :when (and (ok (index-of p fetching)) (not (r "empty")) (or (nil? provider) (= p provider)))] p))]
                 [(of truthy?) (of nil?)])
               [[] []]))
           (cond (not (empty? reading)) (string "Still reading " (util/and-list (map |(string $ "'s") reading)) " list…")
                 (not (empty? failed)) (string (dialog/no-match-text query) "; couldn't list the models of " (util/and-list failed)))))
    (put d :on-tab (fn [_] (read-again)))
    (put d :refresh (fn [_] (read-again)))
    (when (= lands :backup) (put d :title "Add a backup"))
    (var seated false)
    # Back on Main, the selection is on the model in use (the default's,
    # from /settings).  Backup opens on Add a backup…: its first rows are
    # the chain, where Enter takes one out.
    (put d :seat-value (fn [d] (case (on-tab) "main" (own-target) "backup" [:backup :add])))
    (defn take-models [model v]
      (set load-error (v :error))
      (set listed true)
      (set answer v)
      (set all-rows (if (v :error) @[] (models-rows v (own-target) fetching)))
      # On one provider's, what its note says heads the list (restock).
      (set model-rows (if provider
                        (let [own (filter |(and (= provider ($ :key)) (not ($ :note))) all-rows)]
                          (if (empty? own) [] [(find |(and ($ :heading) (= provider ($ :label))) all-rows) ;own]))
                        all-rows))
      (mark-rows)
      # A second reading (the refreshed listings) keeps the reader's row.
      (restock (not seated))
      (when provider (put d :title (string "Models · " provider)))
      # A provider that lists none (a local one not running) says where to go.
      (put d :empty-label (cond (v :error) (v :error)
                                (and provider setup) (string "No models found under " provider ": ← back to the providers")
                                "No models found"))
      (when (and (not seated) (not select) (= "main" (on-tab)))
        (def visible (dialog/picker-visible-rows d))
        (def own (own-target))
        (put d :selection (or (find-index |(deep= ($ :value) own) visible)
                              # Past the Connect row and the provider's heading,
                              # which setup's list has neither of.
                              (dialog/past-headings visible (if (and provider (not setup)) 2 0) 1))))
      (unless (v :error) (set seated true))
      (dialog/forget-visible-memo d)
      # It answers again: so will what failed beside it (the backups' marks here).
      (unless (v :error) (read-side-again)))
    # One at a time: Tab walked while it is out asks no more.
    (var reading false)
    (set read-models
         (fn []
           (unless reading
             (set reading true)
             (api-call model "GET" "/api/gateway/models" nil
                       (fn [model v] (set reading false) (take-models model v))))))
    # Away from the organism nothing answers: said at once, not after the
    # read's long wait.
    (if load-error
      (take-models model {:error load-error})
      (read-models))
    # The listings past their time (or never fetched) are fetched anew by
    # the gateway, whose cells' hooks on a listing run, then the list is
    # read again into the picker still open (upstream's
    # start-provider-models-refresh).  One refresh at a time.
    (def stale (stale-listings))
    (unless (or (empty? stale) (model :disconnected))
      (set fetching stale)
      (when (and answer (not (answer :error))) (take-models model answer))
      (defn land [model v] (set fetching []) (take-models model v))
      (if refreshing (array/push refreshing land)
        (do (set refreshing @[land])
          (list-anew model stale (fn [model v]
                                   (def waiting refreshing)
                                   (set refreshing nil)
                                   (each f waiting (f model v)))))))
    nil))

# ------------------------------------------------------------- the effort

(defn cycle-effort
  "Shift+Tab's step: the target's next reasoning rung after the one it is
  on (round to the first past the last), landed as /think lands it, and
  said."
  [model]
  (api-call model "GET" (string "/api/gateway/target?session_id=" (m/session-id model)) nil
            (fn [model v]
              (def efforts (or (and (not (v :error)) (v "efforts")) []))
              (if (empty? efforts)
                (show model (or (v :error) "This model has no reasoning effort to change"))
                (let [at (find-index |(= $ (v "effort")) efforts)
                      next (efforts (if at (% (inc at) (length efforts)) 0))]
                  (apply-effort model next
                                (fn [model answer]
                                  (when answer (show model (string (effort-landed-text model next answer) " · shift+tab for the next") :wrap true))))))))
  nil)

