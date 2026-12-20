# zai-coding-plan -- Z.AI's GLM Coding Plan among the organism's providers:
# ZCode's browser sign-in that mints a durable key, and omp's two routes.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-zai-coding-plan in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's zai-coding-plan sign-in and zai provider
# (see NOTICE).
#
#   provider zai-coding-plan  omp's bundled zai rows (models.json): every GLM
#                   model on the Anthropic Messages endpoint at
#                   anthropic_base_url (https://api.z.ai/api/anthropic/v1),
#                   its key as a bearer, thinking on a budget; GLM-5.3-Flash
#                   on the chat endpoint at base_url
#                   (https://api.z.ai/api/coding/paas/v4) with Z.AI's thinking
#                   switch beside reasoning_effort; any model omp has no row
#                   for keeps the chat endpoint
#   key             a key /connect saved (the core reads it first), else the
#                   key the sign-in minted (oauth_tokens.zai-coding-plan),
#                   else ZAI_API_KEY, else ZAI_CODING_PLAN_API_KEY, else none:
#                   OPENAI_API_KEY is never sent to Z.AI
#   /zai-coding-plan  login, code ADDRESS, logout, status
#
# The sign-in is ZCode's "Individual Plan" flow, verbatim: an
# authorization-code request with no PKCE against chat.z.ai, whose only
# allowed redirect is ZCode's desktop scheme zcode://zai-auth/callback --
# nothing loopback can catch it, so the operator pastes the address the
# browser was sent to (/zai-coding-plan code ADDRESS). The code buys a
# short-lived token at zcode.z.ai; that token buys a business token at
# api.z.ai, which finds or creates a key named `nodecode' in the account's
# default project and copies out its secret. `<apiKey>.<secretKey>' is kept
# in auth.json under oauth_tokens.zai-coding-plan; it does not expire, so
# nothing refreshes. omp's environment overrides are honored:
# ZAI_OAUTH_CLIENT_ID, ZAI_OAUTH_AUTHORIZE_URL, ZAI_OAUTH_REDIRECT_URI,
# ZAI_OAUTH_TOKEN_URL, ZAI_BIZ_BASE, ZAI_BUSINESS_LOGIN_URL.
#
# A providers.zai-coding-plan entry in the config naming an sdk or a
# base_url outranks omp's route: the operator's declaration wins.
#
# Config, a top-level section:
#   "zai-coding-plan": {"base_url": "https://api.z.ai/api/coding/paas/v4",
#                       "anthropic_base_url": "https://api.z.ai/api/anthropic/v1"}

(def id "The provider id, and the key the sign-in is kept under." "zai-coding-plan")

(def endpoints
  "Where Z.AI is reached (a test points these at a stand-in); each one an
  environment variable of omp's names overrides it where omp's does."
  @{:base "https://api.z.ai/api/coding/paas/v4"
    :anthropic-base "https://api.z.ai/api/anthropic/v1"
    # ZCode's OAuth client at chat.z.ai, and the one redirect Z.AI allows it
    :client-id "client_P8X5CMWmlaRO9gyO-KSqtg"
    :authorize "https://chat.z.ai/api/oauth/authorize"
    :redirect-uri "zcode://zai-auth/callback"
    :token "https://zcode.z.ai/api/v1/oauth/token"
    # Z.AI's business API: the customer, its projects, their keys
    :biz-base "https://api.z.ai"
    :business-login "https://api.z.ai/api/auth/z/login"
    # how long a sign-in waits for its code
    :login-seconds 300})

(def overrides
  "The environment variable that overrides each endpoint, as omp reads them."
  {:client-id "ZAI_OAUTH_CLIENT_ID" :authorize "ZAI_OAUTH_AUTHORIZE_URL"
   :redirect-uri "ZAI_OAUTH_REDIRECT_URI" :token "ZAI_OAUTH_TOKEN_URL"
   :biz-base "ZAI_BIZ_BASE" :business-login "ZAI_BUSINESS_LOGIN_URL"})

(defn endpoint "Endpoint K, or the variable that overrides it." [k]
  (or (when-let [n (overrides k)] (get (signin/env-key [n]) 1)) (endpoints k)))

(def key-name "The key the sign-in finds or makes: Nodecode's own." "nodecode")
(def key-page "https://z.ai/manage-apikey/apikey-list")
(def env-names "Where a Z.AI key is read from, in order." ["ZAI_API_KEY" "ZAI_CODING_PLAN_API_KEY"])

(def budget-effort-models
  "The models omp's zai rules give a budget AND the effort in output_config."
  ["glm-5.2" "glm-5.3" "glm-5.3-flash"])

(def thinking-budgets
  "omp's ANTHROPIC_THINKING: budget_tokens per effort on the Messages endpoint."
  {"minimal" 1024 "low" 4096 "medium" 8192 "high" 16384 "xhigh" 32768 "max" 32768})

(def settings "The section as the cell started with it."
  @{:base (endpoints :base) :anthropic-base (endpoints :anthropic-base)})

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def rows "omp's bundled zai rows, each on its own wire."
  (signin/model-rows (util/path-join cell-dir "models.json")))

# ------------------------------------------------------------- the key

(defn env-key [] (get (signin/env-key env-names) 1))

(defn credential
  "The key a round sends after a key /connect saved: the minted one, else
  ZAI_API_KEY, else ZAI_CODING_PLAN_API_KEY, else none."
  [name spec]
  (or (get (signin/entry id) "access_token") (env-key)))

(defn connected? [] (truthy? (or (signin/entry id) (env-key))))

# ------------------------------------------------- what the operator says

(defn operator-lane?
  "Whether providers.zai-coding-plan names a wire: then it outranks omp's."
  []
  (not (util/blank? (config/get-in ["providers" id "sdk"]))))

(defn operator-base?
  "Whether providers.zai-coding-plan names a base_url: then every wire
  composes from it."
  []
  (not (util/blank? (config/get-in ["providers" id "base_url"]))))

# ------------------------------------------------------------- the wire

(defn budget-thinking
  "BODY, a Messages request for MODEL, thinking on a budget: the endpoint
  takes omp's budget block, not adaptive thinking, and for the
  budget-effort models the effort beside it."
  [body model]
  (def thinking (body "thinking"))
  (def effort (get-in body ["output_config" "effort"]))
  (def max-tokens (or (body "max_tokens") 32000))
  (when (= "adaptive" (get thinking "type"))
    (def tier (get thinking-budgets (string/ascii-lower (or effort ""))))
    (def budget (when tier (min tier (max 0 (- max-tokens 1024)))))
    (if (and budget (>= budget 1024))
      (put body "thinking" @{"type" "enabled" "budget_tokens" budget})
      (put body "thinking" nil)))
  (when (= "enabled" (get-in body ["thinking" "type"]))
    (put body "thinking" (merge (body "thinking") {"display" "summarized"})))
  (unless (and (index-of model budget-effort-models) (= "enabled" (get-in body ["thinking" "type"])))
    (put body "output_config" nil))
  body)

(defn chat-thinking
  "BODY, a chat request at EFFORT, with Z.AI's thinking switch: on beside
  reasoning_effort, off when the effort is off."
  [body effort]
  (cond (and (string? effort) (= "off" (string/ascii-lower effort))) (put body "thinking" @{"type" "disabled"})
        (string? effort) (put body "thinking" @{"type" "enabled"}))
  body)

(defn bearer
  "REQ sending KEY as a bearer in place of every credential header it
  carries: what omp's Anthropic client sends a host that is not Anthropic's."
  [req key]
  (def hs @{})
  (eachp [k v] (or (req :headers) {})
    (unless (index-of (string/ascii-lower k) ["x-api-key" "authorization"]) (put hs k v)))
  (put hs "authorization" (string "Bearer " key))
  (merge req {:headers hs}))

(defn prepare
  "A round's request: a Messages round goes to the Messages endpoint, its key
  as a bearer, thinking on a budget; a chat round carries the thinking switch."
  [req t]
  (if (= "anthropic" (get-in t ["spec" "sdk"]))
    (let [r (signin/rebody req |(budget-thinking $ (t "model")))
          r (bearer r (t "key"))]
      (if (or (operator-base?) (get-in t ["spec" "endpoint"]))
        r
        (merge r {:url (string (string/trimr (settings :anthropic-base) "/") "/messages")})))
    (signin/rebody req |(chat-thinking $ (t "effort")))))

(defn spec []
  @{"sdk" "openai-completions" "base_url" (settings :base)
    # the operator's sdk outranks each row's own wire
    "models" (if (operator-lane?) (map |(merge $ {"sdk" nil}) rows) rows)
    "credential" credential "connected" connected? "prepare" prepare})

# -------------------------------------------- the business API: the key

(defn success-code?
  "Whether CODE is a success: 0 at the OAuth endpoint, 200 at the business API."
  [code]
  (or (nil? code) (index-of code [0 200 "0" "200"])))

(defn unwrap
  "BODY without Z.AI's {code, msg, data, success} envelope: its data, or BODY
  itself when it carries none; an envelope saying failure fails with its msg."
  [body operation]
  (if (and (dictionary? body) (or (has-key? body "code") (has-key? body "success")))
    (do
      (when (or (= false (body "success")) (not (success-code? (body "code"))))
        (signin/fail "Z.ai " operation " failed: "
                     (if (string? (body "msg")) (body "msg") (string "code " (body "code")))))
      (if (has-key? body "data") (body "data") body))
    body))

(defn- biz [method url &opt object token]
  (def r (signin/exchange method url :json object
                          :headers (if token {"authorization" (string "Bearer " token)} {})))
  (unless (signin/ok? r)
    (signin/fail "HTTP request failed. status=" (r :status) "; url=" url "; body=" (r :text)))
  (r :json))

(defn- text-field [object & ks]
  (when (dictionary? object)
    (some |(let [v (object $)] (when (and (string? v) (not (util/blank? v))) (string/trim v))) ks)))

(defn- key-array [v]
  (cond (indexed? v) v
        (dictionary? v) (or (some |(let [x (v $)] (when (indexed? x) x)) ["list" "keys" "apiKeys" "records"]) [])
        []))

(defn- default-of [items]
  (or (find |(and (dictionary? $) (= true ($ "isDefault"))) items) (first items)))

(defn mint-api-key
  "The durable `<apiKey>.<secretKey>' OAUTH-TOKEN provisions: business login,
  the default organization and project, the key named nodecode found or made
  there, its secret copied out (omp's mintZaiApiKey)."
  [oauth-token]
  (def base (endpoint :biz-base))
  (def login (unwrap (biz "POST" (endpoint :business-login) {"token" oauth-token}) "business login"))
  (def token (or (text-field login "access_token" "accessToken")
                 (signin/fail "Z.ai business login returned no access token")))
  (def customer (unwrap (biz "GET" (string base "/api/biz/customer/getCustomerInfo") nil token) "customer lookup"))
  (def org (default-of (or (get customer "organizations") [])))
  (def project (default-of (or (get org "projects") [])))
  (def org-id (text-field org "organizationId"))
  (def project-id (text-field project "projectId"))
  (unless (and org-id project-id)
    (signin/fail "Z.ai key provisioning failed: no organization/project on account"))
  (def keys-url (string base "/api/biz/v1/organization/" org-id "/projects/" project-id "/api_keys"))
  (def existing (find |(and (dictionary? $) (= key-name ($ "name")))
                      (key-array (unwrap (biz "GET" keys-url nil token) "api key list"))))
  (def record (or existing (unwrap (biz "POST" keys-url {"name" key-name} token) "api key create")))
  (def api-key (or (text-field record "apiKey") (signin/fail "Z.ai key provisioning returned no apiKey")))
  # the copy endpoint, always: a listing masks the secret
  (def copied (unwrap (biz "GET" (string keys-url "/copy/" (signin/form-encode api-key)) nil token) "api key copy"))
  (def secret (or (text-field copied "secretKey") (signin/fail "Z.ai key provisioning returned no secretKey")))
  (string api-key "." secret))

(defn- scalar [v]
  (cond (and (string? v) (not (empty? v))) v
        (and (number? v) (= v (math/floor v))) (string/format "%d" v)))

(defn exchange-code
  "The oauth_tokens entry CODE signs in to: ZCode's token request, then the
  key the token mints. A `code#state' paste is split, its state winning."
  [code state redirect-uri]
  (def hash (string/find "#" code))
  (def state (if (and hash (< (inc hash) (length code))) (string/slice code (inc hash)) state))
  (def code (if hash (string/slice code 0 hash) code))
  (def r (signin/exchange "POST" (endpoint :token)
                          :json {"provider" "zai" "code" code "redirect_uri" redirect-uri "state" state}))
  (unless (signin/ok? r)
    (signin/fail "zai-coding-plan token exchange failed: " (r :status) " " (util/truncate (r :text) 500)))
  (def access (get-in (r :json) ["data" "zai" "access_token"]))
  (unless (and (string? access) (not (util/blank? access)))
    (signin/fail "zai-coding-plan token response missing access token: " (util/truncate (r :text) 500)))
  (def entry @{"access_token" (mint-api-key access)})
  (when-let [e (scalar (get-in (r :json) ["data" "user" "email"]))] (put entry "email" e))
  (when-let [a (scalar (get-in (r :json) ["data" "user" "id"]))] (put entry "account_id" a))
  entry)

# ------------------------------------------------------------ sign-in

(defn- url? [text]
  (truthy? (peg/match ~(* (range "az" "AZ") (any (+ (range "az" "AZ" "09") (set "+.-"))) ":") text)))

(defn parse-pasted
  "[CODE STATE] out of what the operator pasted: the redirect address, a
  query string, or the bare code with its state after a # (omp's
  parseCallbackInput)."
  [text]
  (def v (string/trim (or text "")))
  (cond (empty? v) [nil nil]
        (or (url? v) (string/find "code=" v))
        (let [p (signin/query-params (if (url? v) v (string "?" (string/triml v "?#"))))]
          [(p "code") (p "state")])
        (let [h (string/find "#" v)]
          (if h
            [(string/slice v 0 h) (string/slice v (inc h) (or (string/find "#" v (inc h)) (length v)))]
            [v nil]))))

(defn login
  "Start a sign-in that waits for its code to be pasted; answer what to do."
  []
  (def state (signin/random-state))
  (def redirect (endpoint :redirect-uri))
  (def url (signin/with-query (endpoint :authorize)
                              [["client_id" (endpoint :client-id)] ["response_type" "code"]
                               ["redirect_uri" redirect] ["state" state]]))
  (def flow @{:title "Z.AI" :state state})
  (signin/run-login id
    (fn [l]
      (def code (signin/await-code flow (endpoints :login-seconds)))
      (def entry (exchange-code code (or (flow :pasted-state) "") redirect))
      (unless (l :cancelled)
        (signin/save id entry)
        (signin/signed-in id (string "zai-coding-plan: signed in" (if (entry "email") (string " as " (entry "email")) "")
                                     "; the GLM Coding Plan key is saved, pick a model with /models"))))
    @{:flow flow :url url :redirect redirect})
  (signin/open-browser url)
  (string "Open this address and sign in to Z.AI:\n" url
          "\n\nZ.AI then sends the browser to " redirect "?code=...; copy that whole address (or the code in it)"
          " and paste it under Paste where the browser landed, in /zai-coding-plan (/zai-coding-plan code ADDRESS).\n"
          "The sign-in waits " (math/floor (/ (endpoints :login-seconds) 60)) " minutes."))

(defn paste
  "Hand the sign-in in flight the code TEXT carries."
  [text]
  (def flow (get (signin/waiting id) :flow))
  (def [code state] (parse-pasted text))
  (cond (nil? flow) "No sign-in is waiting for a code: start one from /zai-coding-plan."
        (util/blank? code)
        "That carries no code: paste the whole zcode://zai-auth/callback?... address, or the code in it."
        (and state (not (empty? state)) (not= state (flow :state)))
        "That address belongs to another sign-in (its state differs): paste the one this sign-in's page sent."
        (do (put flow :pasted-state state)
          (put flow :code code)
          "Code received: finishing the sign-in. The outcome follows as a notice.")))

(defn status-text []
  (def e (signin/entry id))
  (cond (signin/waiting id) "A sign-in is waiting for its code: paste it in /zai-coding-plan."
        e (string "Signed in" (if (e "email") (string " as " (e "email")) "")
                  ": the minted GLM Coding Plan key is in auth.json.")
        "Not signed in: /zai-coding-plan signs in, or save a key with /connect."))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  "Signed out: the minted key is gone from auth.json (it stays live at Z.AI until you delete it there).")

(defn panel [summary]
  (signin/panel "Z.AI Coding Plan" summary
                [["Sign in" "/zai-coding-plan login" "in the browser, with a Z.AI account"]
                 ["Paste where the browser landed" "/zai-coding-plan code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on, or its code"]
                 ["Sign out" "/zai-coding-plan logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/zai-coding-plan typed alone answers its panel; login, code TEXT, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "zai-coding-plan")
      "status" (status-text)
      "login" (let [a (login)] [a (panel (status-text))])
      "code" (paste rest)
      "logout" (logout)
      [(verbs/no-choice-text "zai-coding-plan" verb ["login" "code" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "zai-coding-plan: " (signin/failure-text e)))))

(define-cell zai-coding-plan
  :section ["zai-coding-plan"]
  :command ["zai-coding-plan" command "Z.AI GLM Coding Plan: sign in from the browser"]
  :start (fn [cfg]
           (each k ["base_url" "anthropic_base_url"]
             (def v (get cfg k))
             (when (and (not (nil? v)) (not (string? v)))
               (error (string "zai-coding-plan." k " is " (string/format "%j" v) "; an address"))))
           (put settings :base (string/trimr (or (cfg "base_url") (endpoints :base)) "/"))
           (put settings :anthropic-base (string/trimr (or (cfg "anthropic_base_url") (endpoints :anthropic-base)) "/"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil))))
