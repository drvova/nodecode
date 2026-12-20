# gitlab-duo -- GitLab Duo's non-agentic chat models among the organism's
# providers: sign in with GitLab, and each round goes through GitLab's AI
# gateway on the wire its model speaks.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-gitlab-duo in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's gitlab-duo provider (see NOTICE).
#
#   provider gitlab-duo  the bundled rows (models.json), each on omp's route:
#                        a Claude model on the gateway's Anthropic proxy (the
#                        Messages wire), the GPT-5 codex models on its OpenAI
#                        proxy's Responses wire, every other model on that
#                        proxy's chat wire. Its key is the GitLab token the
#                        sign-in kept (refreshed within a minute of expiry),
#                        else GITLAB_TOKEN -- a key /connect saved answers
#                        before both, and no other vendor's key is ever sent
#   prepare              the GitLab token is traded at
#                        <gitlab>/api/v4/ai/third_party_agents/direct_access
#                        for a Duo grant and the gateway's headers (kept 25
#                        minutes per token); the round sends the grant as its
#                        bearer, asks for the upstream model a Duo alias
#                        stands for, thinks on a budget on the Messages wire,
#                        and sends a GPT-5 front no sampling parameters
#   /gitlab-duo          login, code ADDRESS, logout, status
#
# The sign-in: GitLab's authorization code with PKCE, scope api, through
# omp's registered OAuth application, whose redirect is
# http://localhost:8080/callback (another port when 8080 is taken, which
# GitLab then refuses). GITLAB_CLIENT_ID and GITLAB_REDIRECT_URI name an
# application of the operator's own; a redirect off this machine is pasted
# with /gitlab-duo code. Kept in auth.json under oauth_tokens.gitlab-duo:
# access_token, refresh_token, expires_at (five minutes inside GitLab's).
#
# Config, a top-level section:
#   "gitlab-duo": {"gitlab_url": "https://gitlab.com", "gateway_url": "https://cloud.gitlab.com"}

(def id "The provider id, and the key the sign-in is kept under." "gitlab-duo")

(def endpoints
  "Where GitLab is reached (a test points these at a stand-in), and the
  sign-in's port and patience."
  @{:gitlab "https://gitlab.com"
    :gateway "https://cloud.gitlab.com"
    :callback-port 8080
    :login-seconds 300})

(def client-id "omp's GitLab OAuth application."
  "da4edff2e6ebd2bc3208611e2768bc1c1dd7be791dc5ff26ca34ca9ee44f7d4b")
(def scope "api")
(def callback-path "/callback")
(def skew-seconds "How far inside GitLab's grant the kept expiry is." 300)
(def refresh-margin "How close to its expiry a token is refreshed before it is sent." 60)
(def direct-access-seconds "How long a direct-access grant is reused: omp's DIRECT_ACCESS_TTL_MS." (* 25 60))
(def env-names "Where a GitLab token is read from: a personal access token, scope api." ["GITLAB_TOKEN"])

(def identities
  "omp's GITLAB_DUO_MODEL_IDENTITIES: the alias a picker shows, and the
  model the proxy is asked for."
  {"duo-chat-opus-4-6" "claude-opus-4-6"
   "duo-chat-sonnet-4-6" "claude-sonnet-4-6"
   "duo-chat-opus-4-5" "claude-opus-4-5-20251101"
   "duo-chat-sonnet-4-5" "claude-sonnet-4-5-20250929"
   "duo-chat-haiku-4-5" "claude-haiku-4-5-20251001"
   "duo-chat-gpt-5-1" "gpt-5.1-2025-11-13"
   "duo-chat-gpt-5-2" "gpt-5.2-2025-12-11"
   "duo-chat-gpt-5-mini" "gpt-5-mini-2025-08-07"
   "duo-chat-gpt-5-codex" "gpt-5-codex"
   "duo-chat-gpt-5-2-codex" "gpt-5.2-codex"})

(def anthropic-prefixes "The ids that ride the Anthropic proxy on the Messages wire."
  ["duo-chat-opus-" "duo-chat-sonnet-" "duo-chat-haiku-" "claude-opus-" "claude-sonnet-" "claude-haiku-"])
(def responses-models "The ids that ride the OpenAI proxy's Responses wire."
  ["duo-chat-gpt-5-codex" "duo-chat-gpt-5-2-codex" "gpt-5-codex" "gpt-5.2-codex"])
(def budget-effort-models "The rows whose effort rides beside the budget block." ["claude-opus-4-5-20251101"])
(def thinking-budgets "omp's ANTHROPIC_THINKING: budget_tokens per effort."
  {"minimal" 1024 "low" 4096 "medium" 8192 "high" 16384 "xhigh" 32768 "max" 32768})

(def settings "The section's addresses, as the cell started with them." @{})
(defn gitlab-url [] (string/trimr (or (settings :gitlab) (endpoints :gitlab)) "/"))
(defn gateway-url [] (string/trimr (or (settings :gateway) (endpoints :gateway)) "/"))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def raw-rows (signin/model-rows (util/path-join cell-dir "models.json")))

# ------------------------------------------------------------- the routes

(defn upstream-id
  "The model the proxy is asked for when the picker says MODEL: the upstream
  id of a Duo alias, an upstream id as it is, else nil."
  [model]
  (or (identities model) (when (index-of model (values identities)) model)))

(defn model-dialect
  "The dialect MODEL rides, by omp's routes."
  [model]
  (def m (or model ""))
  (cond (some |(string/has-prefix? $ m) anthropic-prefixes) "anthropic"
        (index-of m responses-models) "openai-responses"
        "openai-completions"))

(defn proxy
  "The base of the gateway proxy DIALECT goes to."
  [dialect]
  (string (gateway-url) (if (= dialect "anthropic") "/ai/v1/proxy/anthropic/v1" "/ai/v1/proxy/openai/v1")))

(def dialect-path {"anthropic" "/messages" "openai-responses" "/responses" "openai-completions" "/chat/completions"})

(defn rows
  "The bundled rows, each on its route unless the operator's config pins
  the wire (providers.gitlab-duo.sdk)."
  []
  (def pinned (config/get-in ["providers" id "sdk"]))
  (seq [r :in raw-rows]
    (def out (table ;(kvs r)))
    (put out "sdk" (unless pinned (model-dialect (r "id"))))
    out))

# ------------------------------------------------------------- the token

(defn- excerpt [text] (let [t (string (or text ""))] (string/slice t 0 (min 500 (length t)))))

(defn token-entry
  "The oauth_tokens entry GitLab's token answer R grants: refresh_token kept
  from PREVIOUS when not rotated, expires_in counted from created_at, less
  the skew. WHAT names the request in a refusal."
  [r previous what]
  (def j (or (r :json) {}))
  (def access (j "access_token"))
  (def seconds (j "expires_in"))
  (unless (and (string? access) (not (empty? access)))
    (signin/fail "gitlab-duo " what " response missing access token: " (excerpt (r :text))))
  (unless (number? seconds) (signin/fail "gitlab-duo " what " response missing expires_in"))
  @{"access_token" access
    "refresh_token" (or (j "refresh_token") (get previous "refresh_token") "")
    "expires_at" (- (+ (math/round (or (j "created_at") (signin/now))) (math/round seconds)) skew-seconds)})

(defn- client [] (or (get (signin/env-key ["GITLAB_CLIENT_ID"]) 1) client-id))

(defn- token-request [form what]
  (def r (signin/exchange "POST" (string (gitlab-url) "/oauth/token") :form form :seconds 30))
  (unless (signin/ok? r) (signin/fail "gitlab-duo " what " failed: " (r :status) " " (excerpt (r :text))))
  r)

# The direct-access grants in hand: GitLab token -> [grant headers expires].
(def grants @{})
(defn clear-direct-access "Forget every grant: a new sign-in, a refresh, a stop." [] (table/clear grants))

(defn exchange-code
  "The entry CODE signs in to; a code#state paste is split."
  [code verifier redirect-uri]
  (def code (first (string/split "#" code)))
  (def r (token-request [["grant_type" "authorization_code"] ["client_id" (client)] ["code" code]
                         ["redirect_uri" redirect-uri] ["code_verifier" verifier]]
                        "token exchange"))
  (def e (token-entry r nil "token exchange"))
  (clear-direct-access)
  e)

(defn refresh-entry
  "ENTRY refreshed at GitLab's token endpoint."
  [entry]
  (def r (token-request [["grant_type" "refresh_token"] ["client_id" (client)]
                         ["refresh_token" (entry "refresh_token")]]
                        "token refresh"))
  (def e (token-entry r entry "token refresh"))
  (clear-direct-access)
  e)

(var- refresh-lock nil)
(defn- lock [] (or refresh-lock (set refresh-lock (ev/lock))))

(defn fresh-token
  "ENTRY's access token, refreshed and kept first when it expires within a
  minute; a refresh that fails stands as a notice and refuses the round."
  [entry]
  (def at (entry "expires_at"))
  (if (or (not (number? at)) (> at (+ (signin/now) refresh-margin)))
    (entry "access_token")
    (do
      (ev/acquire-lock (lock))
      (defer (ev/release-lock (lock))
        # another round may have refreshed it while this one waited
        (def current (or (signin/entry id) entry))
        (def at (current "expires_at"))
        (if (and (number? at) (> at (+ (signin/now) refresh-margin)))
          (current "access_token")
          (try ((signin/save id (refresh-entry current)) "access_token")
            ([e]
              (notice "gitlab-duo: the GitLab sign-in has expired and could not be refreshed; sign in again from /gitlab-duo"
                      :level :warning :key id)
              (signin/fail "the GitLab Duo sign-in could not be refreshed (" (signin/failure-text e)
                           "): sign in again from /gitlab-duo"))))))))

(defn credential
  "The key a gitlab-duo round sends: the signed-in GitLab token, refreshed
  when it is about to expire, else GITLAB_TOKEN; nothing else."
  [name spec]
  (def e (signin/entry id))
  (cond (and e (string? (e "access_token"))) (fresh-token e)
        (get (signin/env-key env-names) 1)))

(defn connected? [] (truthy? (or (signin/entry id) (signin/env-key env-names))))

# ------------------------------------------------------ the direct access

(defn direct-access
  "[GRANT HEADERS]: the Duo direct-access grant GITLAB-TOKEN buys, reused
  for 25 minutes. A refusal is a provider error with GitLab's status."
  [gitlab-token]
  (def held (grants gitlab-token))
  (if (and held (> (held 2) (signin/now)))
    [(held 0) (held 1)]
    (do
      (def r (signin/exchange "POST" (string (gitlab-url) "/api/v4/ai/third_party_agents/direct_access")
                              :headers {"Authorization" (string "Bearer " gitlab-token)}
                              :json {"feature_flags" {"DuoAgentPlatformNext" true}} :seconds 30))
      (unless (signin/ok? r)
        (error {:provider-error (if (= 403 (r :status))
                                  (string "GitLab Duo access denied. Ensure Duo is enabled for this account. " (r :text))
                                  (string "Failed to get GitLab Duo direct access token: " (r :status) " " (r :text)))
                :status (r :status) :retryable (provider/retryable-status? (or (r :status) 0))}))
      (def j (r :json))
      (def token (when (dictionary? j) (j "token")))
      (def headers (when (dictionary? j) (j "headers")))
      (unless (and (string? token) (not (empty? token)))
        (error {:provider-error "GitLab Duo direct access response missing token" :retryable false}))
      (unless (dictionary? headers)
        (error {:provider-error "GitLab Duo direct access response missing headers" :retryable false}))
      (def hs (tabseq [[k v] :pairs headers :when (string? v)] k v))
      (put grants gitlab-token [token hs (+ (signin/now) direct-access-seconds)])
      [token hs])))

# ------------------------------------------------------------- the bodies

(defn budget-thinking
  "BODY, a Messages request for MODEL, thinking on omp's budget block: the
  adaptive thinking the core asks of a ladder past high, the Duo rows do not
  declare."
  [body model]
  (def thinking (body "thinking"))
  (def effort (get-in body ["output_config" "effort"]))
  (def max-tokens (or (body "max_tokens") 32000))
  (when (and (dictionary? thinking) (= "adaptive" (thinking "type")))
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

(defn upstream-body
  "BODY asking for MODEL's upstream id; a GPT-5 front takes no sampling."
  [body model]
  (put body "model" (or (upstream-id model) model))
  (when (string/find "gpt-5" model)
    (put body "temperature" nil)
    (put body "top_p" nil))
  body)

(defn gateway-headers
  "REQ's headers for the gateway: its credential headers out, the grant in
  as a bearer, the gateway's headers beside it."
  [headers grant extra]
  (def drop (map string/ascii-lower ["x-api-key" "authorization" ;(keys extra)]))
  (def out (tabseq [[k v] :pairs (or headers {}) :unless (index-of (string/ascii-lower k) drop)] k v))
  (merge out extra {"authorization" (string "Bearer " grant)}))

(defn prepare
  "A round's request on GitLab's gateway: the proxy of its wire, the
  upstream model, the grant as its bearer."
  [req t]
  (def model (t "model"))
  (def spec (t "spec"))
  (def dialect (spec "sdk"))
  (def [grant extra] (direct-access (t "key")))
  (def req (signin/rebody req (fn [body]
                                (upstream-body body model)
                                (when (= dialect "anthropic") (budget-thinking body model))
                                body)))
  (merge req {:url (or (spec "endpoint") (string (proxy dialect) (get dialect-path dialect "")))
              :headers (gateway-headers (req :headers) grant extra)}))

(defn spec []
  @{"sdk" "anthropic" "base_url" (proxy "anthropic") "models" (rows)
    "credential" credential "connected" connected? "prepare" prepare})

# ------------------------------------------------------------ sign-in

(def flow-holder "The sign-in waiting for its code, for status and a pasted code." @{})

(defn- loopback? [host] (index-of (string/ascii-lower (or host "")) ["localhost" "127.0.0.1" "[::1]" "::1"]))

(defn open-callback
  "FLOW for this sign-in: GITLAB_REDIRECT_URI's port and path when it names
  a loopback address (that port exactly), no listener when it names another
  host (the code is pasted), else the callback port or, when that is taken,
  any free one -- at localhost, as the registered redirect says."
  [state]
  (def override (get (signin/env-key ["GITLAB_REDIRECT_URI"]) 1))
  (if override
    (let [u (try (http/parse-url override) ([_] nil))]
      (unless (and u (index-of (string/ascii-lower (u :scheme)) ["http" "https"]))
        (signin/fail "Redirect URI override must use http:// or https://, got: " override))
      (def path (let [p (first (string/split "?" (u :path)))] (if (empty? p) callback-path p)))
      (if (loopback? (u :host))
        (let [f (signin/listen-callback "GitLab" path :port (u :port) :required true :state state)]
          (put f :redirect-uri override))
        @{:title "GitLab" :path path :state state :redirect-uri override}))
    (signin/listen-callback "GitLab" callback-path :port (endpoints :callback-port)
                            :redirect-host "localhost" :state state)))

(defn authorize-url [flow challenge]
  (string (gitlab-url) "/oauth/authorize?"
          (signin/query [["client_id" (client)] ["response_type" "code"] ["redirect_uri" (flow :redirect-uri)]
                         ["scope" scope] ["code_challenge" challenge] ["code_challenge_method" "S256"]
                         ["state" (flow :state)]])))

(defn- pkce96
  "[VERIFIER CHALLENGE]: 96 random bytes as base64url, and its S256 (omp's generatePKCE)."
  []
  (def verifier (signin/base64url (sys/random-bytes 96)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn login
  "Start a sign-in: answer the address to open; the code is waited for, and
  exchanged, in the background."
  []
  (signin/cancel id)
  (def [verifier challenge] (pkce96))
  (def flow (open-callback (signin/random-state)))
  (def url (authorize-url flow challenge))
  (put flow :launch url)
  (put flow :verifier verifier)
  (def minutes (math/floor (/ (endpoints :login-seconds) 60)))
  (signin/run-login id
    (fn [l]
      (defer (signin/close-callback flow)
        (def code (signin/await-code flow (endpoints :login-seconds)))
        (unless (l :cancelled)
          (signin/save id (exchange-code code verifier (flow :redirect-uri)))
          (unless (l :cancelled)
            (signin/signed-in id "gitlab-duo: signed in to GitLab; pick a Duo model with /models" id)))))
    @{:flow flow})
  (signin/open-browser url)
  (string "Open this address and sign in to GitLab:\n" url "\n\n"
          (if (flow :listener)
            (string "The browser comes back to " (flow :redirect-uri) " and the sign-in finishes on its own. On another machine, paste")
            (string "GitLab sends the browser to " (flow :redirect-uri) "; paste"))
          " the address it ends on, or the code in it, under Paste where the browser landed, in /gitlab-duo.\n"
          "If GitLab answers \"The redirect URI included is not valid\", register an OAuth application of your own and set GITLAB_CLIENT_ID and GITLAB_REDIRECT_URI, or set GITLAB_TOKEN to a personal access token (scope api). The sign-in waits "
          minutes " minutes."))

(defn paste
  "Hand the sign-in in flight the code TEXT carries."
  [text]
  (def flow (get (signin/waiting id) :flow))
  (def text (string/trim (or text "")))
  # omp's code#state paste, beside an address and a bare code
  (def text (if (and (string/find "#" text) (not (string/find "?" text)) (not (string/find "://" text)))
              (let [[c s] (string/split "#" text)] (string "?code=" c (if (empty? (or s "")) "" (string "&state=" s))))
              text))
  (cond
    (nil? flow) "No sign-in is waiting for a code: start one from /gitlab-duo."
    (let [why (signin/paste-code flow text)]
      (cond (nil? why) "Code received: finishing the sign-in. The outcome follows as a notice."
            (= why "that answer is for another sign-in")
            "That address belongs to another sign-in (its state differs): paste the one this sign-in's page sent."
            "That carries no code: paste the address the browser ended on, or the code in it."))))

(defn- iso-time [epoch]
  (def d (os/date epoch))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02dZ" (d :year) (inc (d :month)) (inc (d :month-day))
                 (d :hours) (d :minutes) (d :seconds)))

(defn status-text []
  (def e (signin/entry id))
  (cond (signin/waiting id) "A sign-in is waiting for the browser, or a code pasted in /gitlab-duo."
        e (string "Signed in to GitLab"
                  (if (number? (e "expires_at")) (string "; the token is refreshed after " (iso-time (e "expires_at"))) "")
                  ".")
        (signin/env-key env-names) "Not signed in; GITLAB_TOKEN is set and is used."
        "Not signed in: /gitlab-duo signs in, or set GITLAB_TOKEN."))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (clear-direct-access)
  (notice nil :key id)
  "Signed out: the GitLab token is gone from auth.json.")

(defn panel [summary]
  (signin/panel "GitLab Duo" summary
                [["Sign in" "/gitlab-duo login" "in the browser, with a GitLab account"]
                 ["Paste where the browser landed" "/gitlab-duo code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on, or its code"]
                 ["Sign out" "/gitlab-duo logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/gitlab-duo typed alone answers its panel; login, code ADDRESS, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "gitlab-duo")
      "status" (status-text)
      "login" (let [a (login)] [a (panel (status-text))])
      "code" (paste rest)
      "logout" (logout)
      [(verbs/no-choice-text "gitlab-duo" verb ["login" "code" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "gitlab-duo: " (signin/failure-text e)))))

(defn- address [cfg key]
  (def v (get cfg key))
  (when (and (not (nil? v)) (not (string? v)))
    (error (string "gitlab-duo." key " is " (string/format "%j" v) "; an address")))
  v)

(define-cell gitlab-duo
  :section ["gitlab-duo"]
  :command ["gitlab-duo" command "GitLab Duo (non-agentic chat): sign in with GitLab"]
  :start (fn [cfg]
           (put settings :gitlab (address cfg "gitlab_url"))
           (put settings :gateway (address cfg "gateway_url"))
           (clear-direct-access)
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (clear-direct-access)
             (put provider/registered-providers id nil)
             (notice nil :key id))))
