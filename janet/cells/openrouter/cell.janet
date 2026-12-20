# openrouter -- OpenRouter among the organism's providers: a key from the
# browser, oh-my-pi's bundled rows, and the request quirks omp sends.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-openrouter in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's openrouter provider (see NOTICE).
#
#   provider openrouter  the chat wire at base_url (https://openrouter.ai/api/v1),
#                   registered over the core's built-in openrouter (which
#                   answers again once the cell stops), with omp's bundled
#                   rows (models.json) as its models
#   key             a key /connect or the sign-in saved (api_keys.openrouter;
#                   the core reads it first), else OPENROUTER_API_KEY, else
#                   none: OPENAI_API_KEY is never sent to OpenRouter
#   headers         every request names the app it comes from (HTTP-Referer,
#                   X-OpenRouter-Title, X-OpenRouter-Categories: cli-agent)
#                   and asks OpenRouter's cache to keep it an hour
#   prepare         the routing variant rides the model id unless it names
#                   one; reasoning is {"effort": ...}, off {"enabled": false},
#                   never reasoning_effort; no max_tokens the operator did
#                   not set; only/order ride as the body's provider
#   /openrouter     login, code TEXT, logout, status
#
# The sign-in is OpenRouter's PKCE flow: no client registration, the S256
# verifier the only proof, no state (OpenRouter echoes none). The browser
# comes back to http://localhost:54549/callback (another port when that one
# is taken: OpenRouter takes any loopback callback); /launch on the same
# port redirects to the sign-in page. The code buys a durable key at
# /api/v1/auth/keys, saved where /connect saves one. A pasted sk-or-... key
# is checked at /api/v1/auth/key and saved the same way. Nothing refreshes:
# the key does not expire.
#
# Config, a top-level section:
#   "openrouter": {"base_url": "https://openrouter.ai/api/v1", "variant": "nitro",
#                  "only": ["anthropic"], "order": []}

(def id "The provider id, and the key /connect saves under." "openrouter")

(def endpoints
  "Where OpenRouter is reached (a test points these at a stand-in)."
  @{:base "https://openrouter.ai/api/v1"
    :authorize "https://openrouter.ai/auth"
    # where the code and its verifier buy a key
    :token "https://openrouter.ai/api/v1/auth/keys"
    # what a pasted key is checked against: it authenticates keys
    :key-check "https://openrouter.ai/api/v1/auth/key"
    # the port the callback listens on first (omp's); nil, any free one
    :callback-port 54549
    # how long a sign-in waits for its code
    :login-seconds 300})

(def callback-path "/callback")
(def key-prefix "What a pasted key starts with." "sk-or-")
(def key-page "Where a key is made by hand." "https://openrouter.ai/settings/keys")
(def env-names "Where an OpenRouter key is read from." ["OPENROUTER_API_KEY"])
(def variants "omp's routing variants; default appends nothing."
  ["default" "nitro" "floor" "online" "exacto"])

(def attribution-headers
  "The headers every OpenRouter request carries: omp's getOpenRouterHeaders,
  naming this app."
  {"HTTP-Referer" "https://nodecode.ai"
   "X-OpenRouter-Title" "Nodecode"
   "X-OpenRouter-Categories" "cli-agent"
   "X-OpenRouter-Cache" "true"
   "X-OpenRouter-Cache-TTL" "3600"})

(def settings "The section as the cell started with it." @{:base (endpoints :base) :variant "default" :only @[] :order @[]})

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def rows "omp's bundled OpenRouter rows." (signin/model-rows (util/path-join cell-dir "models.json")))
(def by-id (tabseq [r :in rows] (r "id") r))

# ------------------------------------------------------------- the key

(defn env-key [] (get (signin/env-key env-names) 1))

(defn credential
  "The key an openrouter round sends after a key /connect or the sign-in
  saved: OPENROUTER_API_KEY, else none (the round goes keyless)."
  [name spec]
  (env-key))

(defn connected? [] (truthy? (env-key)))

(defn saved-key
  "The key /connect or the sign-in saved, or nil."
  []
  (or (try (secrets/provider-secret-key id :probe true) ([_] nil))
      (try (secrets/auth-api-key (config/auth) id) ([_] nil))))

# ---------------------------------------------------------- the request

(defn wire-id
  "The id OpenRouter is asked for: MODEL with VARIANT appended as :VARIANT,
  unless VARIANT is default or the id names one after its last slash."
  [model variant]
  (def slash (or (last (string/find-all "/" model)) -1))
  (def colon (or (last (string/find-all ":" model)) -1))
  (if (or (nil? variant) (= variant "default") (> colon slash))
    model
    (string model ":" variant)))

(defn reasons?
  "Whether MODEL on OpenRouter reasons, as the bundled row or the catalog says."
  [model]
  (truthy? (or (get-in by-id [model "reasoning"])
               (try ((provider/capability id model) :reasoning) ([_] nil)))))

(defn shape-body
  "BODY, the chat request for target T, as omp sends it."
  [body t]
  (def model (t "model"))
  (def effort (t "effort"))
  (def asked (body "reasoning_effort"))
  (put body "model" (wire-id model (settings :variant)))
  (put body "reasoning_effort" nil)
  (cond asked (put body "reasoning" @{"effort" asked})
        (and (string? effort) (= "off" (string/ascii-lower effort)) (reasons? model))
        (put body "reasoning" @{"enabled" false}))
  (unless (or (t "max-tokens") ((provider/controls) :max-tokens))
    (put body "max_tokens" nil))
  (def only (settings :only))
  (def order (settings :order))
  (when (or (not (empty? only)) (not (empty? order)))
    (def p @{})
    (unless (empty? only) (put p "only" only))
    (unless (empty? order) (put p "order" order))
    (put body "provider" p))
  body)

(defn prepare [req t] (signin/rebody req |(shape-body $ t)))

(defn spec []
  @{"sdk" "openai-completions" "base_url" (settings :base) "models" rows
    "headers" attribution-headers
    "credential" credential "connected" connected? "prepare" prepare})

# ------------------------------------------------------------ sign-in

(defn pkce
  "[VERIFIER CHALLENGE]: 96 random bytes as base64url, and its S256 (omp's
  generatePKCE)."
  []
  (def verifier (signin/base64url (sys/random-bytes 96)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn check-key
  "KEY, once OpenRouter accepts it."
  [key]
  (def r (signin/exchange "GET" (endpoints :key-check) :headers {"authorization" (string "Bearer " key)}))
  (unless (signin/ok? r)
    (def t (string/trim (or (r :text) "")))
    (signin/fail "OpenRouter API key validation failed (" (r :status) ")" (if (empty? t) "" (string ": " t))))
  key)

(defn exchange-code
  "The key CODE buys with VERIFIER, or CODE itself when it is a pasted key
  OpenRouter accepts."
  [code verifier]
  (if (string/has-prefix? key-prefix code)
    (check-key code)
    (let [code (string/slice code 0 (or (string/find "#" code) (length code)))
          r (signin/exchange "POST" (endpoints :token)
                             :json {"code" code "code_verifier" verifier "code_challenge_method" "S256"})]
      (unless (signin/ok? r)
        (signin/fail "openrouter token exchange failed: " (r :status) " " (util/truncate (r :text) 500)))
      (def key (get (r :json) "key"))
      (unless (and (string? key) (not (util/blank? key)))
        (signin/fail "openrouter token response missing access token: " (util/truncate (r :text) 500)))
      key)))

(defn login
  "Listen for the browser, answer the address to open, and finish in the
  background once the code comes back (or is pasted)."
  []
  (def [verifier challenge] (pkce))
  (def flow (signin/listen-callback "OpenRouter" callback-path :port (endpoints :callback-port)
                                    :redirect-host "localhost"))
  (def url (signin/with-query (endpoints :authorize)
                              [["callback_url" (flow :redirect-uri)]
                               ["code_challenge" challenge]
                               ["code_challenge_method" "S256"]]))
  (put flow :launch url)
  (def minutes (math/floor (/ (endpoints :login-seconds) 60)))
  (signin/run-login id
    (fn [l]
      (defer (signin/close-callback flow)
        (def code (signin/await-code flow (endpoints :login-seconds)))
        (def key (exchange-code code verifier))
        (unless (l :cancelled)
          (account/save-provider-api-key id key)
          (signin/signed-in id "openrouter: signed in; the key is saved, pick a model with /models"))))
    @{:flow flow :verifier verifier :challenge challenge :url url})
  (signin/open-browser url)
  (string "Open this address and sign in to OpenRouter:\n" url
          "\n\nThe browser comes back to " (flow :redirect-uri)
          " and the sign-in finishes on its own (the same page: http://localhost:" (flow :port) "/launch)."
          " On another machine, paste the address the browser ends on, or an sk-or-... key,"
          " under Paste where the browser landed, in /openrouter (/openrouter code ADDRESS).\n"
          "The sign-in waits " minutes " minutes."))

(defn paste
  "Hand the sign-in in flight the code (or key) TEXT carries."
  [text]
  (def w (signin/waiting id))
  (if (nil? (get w :flow))
    "No sign-in is waiting for a code: start one from /openrouter, or save a key with /connect."
    (if (signin/paste-code (w :flow) text)
      "That carries no code: paste the address the browser ended on, the code in it, or an sk-or-... key."
      "Received: finishing the sign-in. The outcome follows as a notice.")))

(defn status-text []
  (def w (signin/waiting id))
  (cond (get w :flow) (string "A sign-in is waiting for the browser at " ((w :flow) :redirect-uri)
                              ", or a code pasted in /openrouter.")
        (saved-key) "Signed in: an OpenRouter key is saved in auth.json."
        (env-key) "No key saved; OPENROUTER_API_KEY is set and is used."
        "Not signed in: /openrouter signs in, or save a key with /connect."))

(defn logout []
  (signin/cancel id)
  (account/save-provider-api-key id nil)
  (string "Signed out: the key is gone from auth.json (it stays live at OpenRouter until you delete it at "
          key-page ")."))

(defn panel [summary]
  (signin/panel "OpenRouter" summary
                [["Sign in" "/openrouter login" "in the browser, for a key"]
                 ["Paste where the browser landed" "/openrouter code" "when the browser cannot reach this machine"
                  :ask "Key or address" "the address the browser landed on, its code, or a key"]
                 ["Sign out" "/openrouter logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/openrouter typed alone answers its panel; login, code TEXT, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "openrouter")
      "status" (status-text)
      "login" (let [a (login)] [a (panel (status-text))])
      "code" (paste rest)
      "logout" (logout)
      [(verbs/no-choice-text "openrouter" verb ["login" "code" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "openrouter: " (signin/failure-text e)))))

(defn- string-list [cfg k]
  (def v (get cfg k))
  (cond (nil? v) @[]
        (and (indexed? v) (all string? v)) (array ;v)
        (error (string "openrouter." k " is " (string/format "%j" v) "; a list of provider slugs"))))

(define-cell openrouter
  :section ["openrouter"]
  :command ["openrouter" command "OpenRouter: sign in from the browser for a key"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "openrouter.base_url is " (string/format "%j" b) "; an address")))
           (def v (get cfg "variant"))
           (when (and (not (nil? v)) (not (index-of v variants)))
             (error (string "openrouter.variant is " (string/format "%j" v) "; one of " (string/join variants ", "))))
           (put settings :base (string/trimr (or b (endpoints :base)) "/"))
           (put settings :variant (or v "default"))
           (put settings :only (string-list cfg "only"))
           (put settings :order (string-list cfg "order"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil))))
