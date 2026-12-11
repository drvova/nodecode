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
# Narrowed, said here: the Janet organism keeps one model -- the main one
# -- so /models has no Auxiliary, Decider or Backup tabs; the provider list
# is the providers this build and its config know (no models.dev fetch,
# no custom-provider id step, no cell install for a provider a cell
# serves); a provider on this machine (Ollama) is offered without a key.

(import ../config)
(import ../http)
(import ../json)
(import ../provider)
(import ./dialog)
(import ./composer)
(import ./model :as m)
(import ./transcript/layout :as lay)

(def seg lay/seg)
(def row dialog/picker-row)

(var api-call "(fn [model method path body then]): tui/commands' control-surface call." nil)

(def key-check-seconds "How long the key check waits for the provider." 15)

(def key-pages
  "Where a provider's key is made."
  {"anthropic" "console.anthropic.com"
   "openai" "platform.openai.com"
   "google" "aistudio.google.com"
   "openrouter" "openrouter.ai/keys"})

(defn session-id [model] (or (get-in model [:client :session-id]) (model :session-id)))

(defn- show [model text &named error-p]
  (composer/show-status model text :error-p error-p))

# ------------------------------------------------------------- the key check

(defn local-provider?
  "Whether provider NAME's SPEC is served on this machine: no key to ask for."
  [spec]
  (def base (or (get spec "base_url") ""))
  (truthy? (or (string/find "127.0.0.1" base) (string/find "localhost" base))))

(defn key-check-request
  "The request that asks provider NAME whether it takes KEY: its model
  listing, the key where its dialect sends it."
  [name spec key]
  (def d (provider/dialect-of name spec))
  (def base (string/trimr (or (get spec "base_url") (provider/default-endpoints d) "") "/"))
  (case d
    "anthropic" {:url (string base "/models") :headers {"x-api-key" key "anthropic-version" "2023-06-01"}}
    "google" {:url (string base "/models?key=" key)}
    {:url (string base "/models") :headers {"authorization" (string "Bearer " key)}}))

(defn check-key
  "Ask provider NAME whether it takes KEY: [:ok], [:refused words] or
  [:unreachable words]."
  [name spec key]
  (def req (merge (key-check-request name spec key) {:timeout key-check-seconds}))
  (def [ok r] (try [true (http/request req)] ([e] [false (string e)])))
  (cond (not ok) [:unreachable r]
        (= 200 (r :status)) [:ok]
        (index-of (r :status) [401 403])
        [:refused (string "HTTP " (r :status) ": " (string/slice (string (r :body)) 0 (min 160 (length (string (r :body))))))]
        [:unreachable (string "HTTP " (r :status))]))

(var key-check
  "(fn [name spec key] -> verdict): how the wizard asks a provider about a
  key; CHECK-KEY unless a test stands in for the provider."
  check-key)

(defn save-key
  "Keep KEY as provider NAME's in this home's auth.json."
  [name key]
  (config/auth-set! name @{"type" "api" "key" key}))

# ------------------------------------------------------------- the wizard

(defn provider-rows
  "The connect step's rows: every provider this build and its config know,
  the connected ones Suggested."
  []
  (def all (sort-by first (pairs (provider/providers))))
  (defn connected? [name spec]
    (def k (try (provider/credential name spec) ([_] nil)))
    (or (local-provider? spec) (and (string? k) (not= k "public"))))
  (def on (filter (fn [[n s]] (connected? n s)) all))
  (def off (filter (fn [[n s]] (not (connected? n s))) all))
  [;(if (empty? on) [] [(row :label "Suggested" :heading true)
                        ;(seq [[n s] :in on] (row :label n :value n :badge ["connected" :success]))])
   ;(if (empty? off) [] [(row :label "Connect another" :heading true)
                         ;(seq [[n s] :in off] (row :label n :value n :detail (or (key-pages n) "")))])])

(defn- result-dialog
  "The connect step's :result: WORDS, Enter retrying, Esc back."
  [model words retry back]
  (dialog/open-picker-dialog model "Connect"
                             [(row :label "Try another key" :value :retry) (row :label "Back to providers" :value :back)]
                             (fn [model v] (if (= v :retry) (retry model) (back model)) nil)
                             :kind :connect :context "Errors" :subtitle "Credential setup needs attention."
                             :summary-rows @[[(seg :text words :tone :danger)]]
                             :hint "enter retry  esc back" :on-cancel back))

(defn- checking-dialog
  "The connect step's :checking: a clock counting up to the wait."
  [model name]
  (def since (os/clock :monotonic))
  (dialog/open-picker-dialog model "Connect" @[] nil
                             :kind :connect :context "API key"
                             :subtitle (string "Asking " name " whether it takes this key, waiting up to " key-check-seconds " seconds.")
                             :empty-label "0.0s" :hint "esc back"
                             :on-tick (fn [model d]
                                        (def shown (string/format "%.1fs" (- (os/clock :monotonic) since)))
                                        (unless (= shown (d :empty-label)) (put d :empty-label shown) true))))

(defn open-connect-dialog
  "The connect wizard: a provider, then its key, then the provider's
  answer.  ON-SUCCESS gets (model provider) once a key is saved (or a
  local provider picked); ON-CANCEL (model) on Esc.  CONTEXT labels the
  header (a walk's step)."
  [model on-success &named on-cancel context hint]
  (defn back [model] (open-connect-dialog model on-success :on-cancel on-cancel :context context :hint hint))
  (defn ask-key [model name spec]
    (def d (dialog/picker-dialog :title "Connect" :kind :connect :context "API key" :input-label "API key" :input-secret true
                                 :subtitle (string "Paste your " name " API key." (if-let [p (key-pages name)] (string " " p " makes one.") ""))
                                 :hint "enter save  esc back  ctrl+u clear  type secret"))
    (put d :on-input
         (fn [model key]
           (cond
             (nil? key) (back model)
             (empty? (string/trim key)) (put d :subtitle "No secret entered")
             (do
               (def checking (checking-dialog model name))
               (dialog/off-loop model (fn [] (key-check name spec (string/trim key)))
                                (fn [model verdict]
                                  (when (= checking (dialog/current model))
                                    (def v (if (dialog/off-loop-failure verdict) [:unreachable (dialog/off-loop-failure verdict)] verdict))
                                    (case (v 0)
                                      :ok (do (save-key name (string/trim key))
                                            (dialog/set-dialog model nil)
                                            (show model (string name ": key saved"))
                                            (on-success model name))
                                      :refused (result-dialog model (string name " refused the key: " (v 1))
                                                              (fn [model] (ask-key model name spec)) back)
                                      (result-dialog model (string "Could not ask " name ": " (v 1))
                                                     (fn [model] (ask-key model name spec)) back)))))))))
    (dialog/set-dialog model d))
  (dialog/open-picker-dialog
    model "Connect" (provider-rows)
    (fn [model name]
      (def spec (get (provider/providers) name {}))
      (def k (try (provider/credential name spec) ([_] nil)))
      (if (or (local-provider? spec) (and (string? k) (not= k "public")))
        (on-success model name)
        (ask-key model name spec))
      nil)
    :kind :connect :searchable true :search-placeholder "Search providers"
    :context (or context "") :subtitle "Choose a provider."
    :hint (or hint "enter select  esc close  ↑↓ navigate  type search")
    :no-match-label "No matching providers" :on-cancel on-cancel)
  nil)

# ------------------------------------------------------------- the picker

(defn models-rows
  "The picker's rows from a /api/gateway/models answer: each provider's
  models under its heading, [provider model] the value."
  [answer]
  (def out @[])
  (var last-p nil)
  (each r (or (get answer "models") [])
    (unless (= last-p (r "provider"))
      (set last-p (r "provider"))
      (array/push out (row :label (r "provider") :heading true)))
    (array/push out (row :label (or (r "name") (r "model")) :value [(r "provider") (r "model")]
                         :key (r "provider") :detail (if (r "context") (string (r "context") " context") ""))))
  out)

(defn land-model
  "Land the picked [provider model]: LANDS :session pins this session and
  makes it the default; :default moves the gateway default alone.  THEN
  gets (model picked-or-nil)."
  [model tokens lands then]
  (def [p mdl] tokens)
  (def path (if (= lands :session) (string "/api/gateway/sessions/" (session-id model) "/model") "/api/gateway/model"))
  (api-call model "POST" path {"provider" p "model" mdl}
            (fn [model v]
              (if (v :error)
                (do (show model (v :error) :error-p true) (when then (then model nil)))
                (do (put model :target (try (provider/target) ([_] (model :target))))
                  (show model (string "Model: " p "/" mdl
                                      (if (= "failed" (v "shared_config")) (string " (not saved: " (v "shared_config_error") ")") "")))
                  (when then (then model tokens)))))))

(defn open-models-picker
  "The models picker: Enter lands the row (LANDS :session or :default),
  then THEN (model picked-or-nil); PROVIDER narrows it to one provider's
  models.  A Connect row leads, opening the wizard."
  [model &named lands then provider]
  (def lands (or lands :session))
  (def d (dialog/open-picker-dialog
           model "Models" @[]
           (fn [model tokens]
             (if (= tokens :connect)
               (open-connect-dialog model (fn [model p] (open-models-picker model :lands lands :then then :provider p))
                                    :on-cancel (fn [model] (open-models-picker model :lands lands :then then)))
               (land-model model tokens lands then))
             nil)
           :kind :models :searchable true :search-placeholder "Search models"
           :empty-label "Loading the model list…" :no-match-label "No models found"
           :hint (if (= lands :session) "enter select for session  esc close  ↑↓ navigate" "enter select  esc close  ↑↓ navigate")
           :on-cancel (and then (fn [model] (then model nil)))))
  (api-call model "GET" "/api/gateway/models" nil
            (fn [model v]
              (when (= d (dialog/current model))
                (def rows (if (v :error) @[] (models-rows v)))
                (def rows (if provider (filter |(or (= provider ($ :key)) (and ($ :heading) (= provider ($ :label)))) rows) rows))
                (put d :rows @[(row :label "Connect a provider…" :value :connect :detail "save a provider's key") ;rows])
                (when provider (put d :title (string "Models · " provider)))
                (put d :empty-label (if (v :error) (v :error) "No models found"))
                (def t (or (model :target) {}))
                (put d :selection (or (find-index |(deep= ($ :value) [(get t "provider") (get t "model")]) (d :rows))
                                      (if provider 2 0)))
                (dialog/forget-visible-memo d))))
  nil)

# ------------------------------------------------------------- the effort

(defn apply-effort
  "Land EFFORT (nil: the model's own) on this session from its next turn,
  and as the default; THEN gets (model ok)."
  [model effort then]
  (api-call model "POST" (string "/api/gateway/sessions/" (session-id model) "/effort") {"effort" (or effort :null)}
            (fn [model v]
              (if (v :error) (do (show model (v :error) :error-p true) (then model false))
                (then model true)))))

(defn open-effort-view
  "The target's reasoning ladder: ON-EFFORT (model effort) takes the pick,
  Default the model's own (nil)."
  [model on-effort &named context hint on-cancel]
  (def d (dialog/open-picker-dialog
           model "Reasoning effort" @[] (fn [model effort] (on-effort model (if (= effort :default) nil effort)) nil)
           :kind :think :empty-label "Reading the target…" :context (or context "")
           :hint (or hint "enter choose  esc close  ↑↓ navigate") :on-cancel on-cancel))
  (api-call model "GET" (string "/api/gateway/target?session_id=" (session-id model)) nil
            (fn [model v]
              (when (= d (dialog/current model))
                (if (v :error) (put d :empty-label (v :error))
                  (let [now (v "effort")]
                    (put d :subtitle (string (or (v "provider") "") "/" (or (v "model") "")))
                    (put d :rows @[(row :label "Default" :value :default :detail "the model's own")
                                   ;(seq [e :in (or (v "efforts") [])]
                                      (row :label e :value e :badge (when (= e now) ["current" :success])))])
                    (put d :selection (max 0 (or (find-index |(= ($ :value) now) (d :rows)) 0)))))
                (dialog/forget-visible-memo d))))
  nil)
