# muse-code -- Muse Code, Meta's Muse subscription, among the organism's
# providers: a device-code sign-in to a Meta account that mints the Model
# API key the subscription authorizes, and the Muse Spark models on Meta's
# Responses API.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-muse-code in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# muse-code provider (see NOTICE).
#
#   provider muse-code  Responses at base_url (https://api.meta.ai/v1, the
#                   wire appends /responses), the bundled rows (models.json)
#                   as its models; its key is the Model API key the sign-in
#                   minted, never the Meta account token -- a key /connect
#                   saved answers before it; no environment variable is
#                   read, and OPENAI_API_KEY is never sent to Meta
#   prepare         x-api-version 1.0.0 beside the bearer, and no
#                   tool_choice, which Meta refuses in every form but auto;
#                   results are not stored on Meta's side (store false, the
#                   Responses wire's own default here)
#   listing         GET <base>/models with the minted key and the API version
#   /muse-code      login (a device code), logout, status
#
# The sign-in: RFC 8628 against https://auth.meta.com/oidc with Muse Code's
# client, both requests carrying x-api-version. The account token that
# arrives is spent once on https://api.meta.ai/muse-code/key, which onboards
# the account and answers the key. Meta's device answer names no expiry and
# its token endpoint refuses the refresh grant: the entry (oauth_tokens.
# muse-code: access_token, api_key, account_id, email) keeps no expires_at
# and is never refreshed; an account whose subscription lapses signs in
# again.
#
# Config, a top-level section:  "muse-code": {"base_url": "https://api.meta.ai/v1"}

(def id "The provider id, the command, and the key the sign-in is kept under." "muse-code")

(def endpoints
  "Where Meta is reached (a test points these at a stand-in); :poll-scale is
  seconds slept per second of the interval Meta names."
  @{:base "https://api.meta.ai/v1"
    :device "https://auth.meta.com/oidc/device/authorization/"
    :token "https://auth.meta.com/oidc/device/token/"
    :key "https://api.meta.ai/muse-code/key"
    :poll-scale 1})

(def client-id "Muse Code's public OAuth client." "1031625952748946")
(def api-version "The x-api-version every Meta request carries, the sign-in's included." "1.0.0")

(var base "The Responses base a round dials." (endpoints :base))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def rows "The bundled models." (signin/model-rows (util/path-join cell-dir "models.json")))

# ------------------------------------------------------------ exchanges

(defn ok? [r] (and (number? (r :status)) (< (r :status) 400)))

(defn excerpt [r] (string/trim (string/slice (r :text) 0 (min 500 (length (r :text))))))

(defn exchange
  "POST the form PARAMS to URL with Meta's headers: {:status :json :text}."
  [url params]
  (signin/exchange "POST" url :form params :headers {"x-api-version" api-version} :seconds 30))

(defn- text-of [j k]
  (def v (when (dictionary? j) (j k)))
  (cond (and (string? v) (not (empty? (string/trim v)))) v
        (number? v) (string v)))

(defn mint-key
  "Exchange the account token ACCESS for the Model API key its subscription
  authorizes, onboarding the account. => the oauth_tokens entry."
  [access]
  (def r (signin/exchange "POST" (endpoints :key) :json {"onboard" true} :seconds 20
                          :headers {"authorization" (string "Bearer " access) "x-api-version" api-version}))
  (unless (ok? r)
    (signin/fail "Muse Code key exchange failed: " (r :status) (let [t (excerpt r)] (if (empty? t) "" (string " " t)))))
  (def j (r :json))
  (unless (dictionary? j) (signin/fail "Muse Code key exchange returned invalid JSON"))
  # false, not absent
  (when (= false (j "is_subs_active")) (signin/fail "invalid_grant: Muse Code subscription is inactive"))
  (def key (string/trim (let [k (j "api_key")] (if (string? k) k ""))))
  (def action (or (text-of j "action_url") (text-of j "require_payment_action_url")))
  (when (empty? key)
    (if (or (= true (j "require_payment")) action)
      (signin/fail "Muse Code subscription is required" (if action (string ": " action) ""))
      (signin/fail "Muse Code key response is missing api_key")))
  (def email (when-let [e (text-of j "user_email")] (string/ascii-lower (string/trim e))))
  (def account (or (text-of j "user_id") email))
  (unless account (signin/fail "Muse Code key response is missing a stable account identity"))
  (def e @{"access_token" access "api_key" key "account_id" account})
  (when email (put e "email" email))
  e)

# --------------------------------------------------------- the credential

(defn credential
  "The key a muse-code round sends: the minted key, never the account token;
  nil when there is none."
  [name spec]
  (when-let [e (signin/entry id)]
    (let [k (e "api_key")] (unless (util/blank? k) k))))

(defn connected? [] (truthy? (credential id nil)))

# ------------------------------------------------------------ the round

(defn prepare
  "A round's request as Meta takes it: the API version, and no tool_choice."
  [req t]
  (signin/with-headers (signin/rebody req (fn [body] (put body "tool_choice" nil)))
                       {"x-api-version" api-version}))

(defn listing
  "Meta's model listing, asked with the minted key and the API version the
  way omp's discovery asks it. => [ROWS ERROR]."
  [name spec key]
  (if (or (util/blank? key) (= key "public"))
    [nil "not signed in"]
    (let [r (signin/exchange "GET" (string (string/trimr base "/") "/models")
                             :headers {"Authorization" (string "Bearer " key) "x-api-version" api-version}
                             :seconds provider/provider-models-fetch-seconds)]
      (if (signin/ok? r) (provider/parse-listing (r :text)) [nil (string "HTTP " (r :status))]))))

(defn spec []
  @{"sdk" "openai-responses" "base_url" base "models" rows
    "credential" credential "connected" connected? "prepare" prepare "listing" listing})

# ------------------------------------------------------------- sign-in

(defn start-flow
  "Ask for a device code. => the login table the poll runs on."
  []
  (def r (exchange (endpoints :device) [["client_id" client-id]]))
  (unless (ok? r) (signin/fail "muse-code device authorization failed: " (r :status) " " (excerpt r)))
  (def j (r :json))
  (unless (and (text-of j "user_code") (text-of j "device_code") (text-of j "verification_uri"))
    (signin/fail "muse-code device authorization response missing required fields"))
  (def interval (j "interval"))
  (def expires (j "expires_in"))
  @{:user-code (text-of j "user_code")
    :url (or (text-of j "verification_uri_complete") (text-of j "verification_uri"))
    :device-code (text-of j "device_code")
    # RFC 8628's five seconds when the answer names none, never under one
    :interval (max 1 (math/floor (if (number? interval) interval 5)))
    :deadline (when (number? expires) (+ (signin/now) expires))
    :waits @[]})

(defn poll-once
  "Ask the token endpoint once: [:complete R], [:pending], [:slow-down] or [:failed WHY]."
  [l]
  (def r (exchange (endpoints :token) [["grant_type" "urn:ietf:params:oauth:grant-type:device_code"]
                                       ["client_id" client-id] ["device_code" (l :device-code)]]))
  (def j (r :json))
  (def err (when (dictionary? j) (j "error")))
  (cond (and (ok? r) (nil? err)) [:complete r]
        (= err "authorization_pending") [:pending]
        (= err "slow_down") [:slow-down]
        (= err "expired_token") [:failed "muse-code device code expired; restart the login"]
        (= err "access_denied") [:failed "muse-code device authorization was denied"]
        [:failed (string "muse-code device token request failed: " (r :status)
                         (let [d (or (when (dictionary? j) (let [x (j "error_description")] (when (string? x) x)))
                                     (when (string? err) err))]
                           (if d (string " " d) "")))]))

(defn- pause [l seconds]
  (array/push (l :waits) seconds)
  (def until (+ (os/clock :monotonic) (* seconds (endpoints :poll-scale))))
  (while (and (not (l :cancelled)) (< (os/clock :monotonic) until))
    (ev/sleep (min 0.2 (max 0 (- until (os/clock :monotonic)))))))

(defn poll-flow
  "Poll until the grant completes: the token answer, or nil when cancelled.
  omp's poller: slow_down adds five seconds to the interval."
  [l]
  (var slowed 0)
  (var result nil)
  (while (and (nil? result) (not (l :cancelled)))
    (when (and (l :deadline) (>= (signin/now) (l :deadline)))
      (signin/fail (if (pos? slowed)
                     "device flow timed out after one or more slow_down responses; this is often clock drift in a VM, so sync its clock and try again"
                     "device flow timed out")))
    (def [state v] (poll-once l))
    (unless (l :cancelled)
      (case state
        :complete (set result v)
        :failed (signin/fail v)
        :slow-down (do (++ slowed) (put l :interval (+ (l :interval) 5)))
        nil)
      (unless result
        (pause l (if (l :deadline)
                   (max 0 (min (l :interval) (- (l :deadline) (signin/now))))
                   (l :interval))))))
  (unless (l :cancelled) result))

(defn- finish-flow [l]
  (try
    (when-let [r (poll-flow l)]
      (def access (text-of (r :json) "access_token"))
      (unless access (signin/fail "muse-code token response missing access token: " (excerpt r)))
      (def e (mint-key access))
      (unless (l :cancelled)
        (signin/save id e)
        (notice (string "Muse Code: signed in as " (or (e "email") (e "account_id"))) :key id)))
    ([e]
      (unless (l :cancelled)
        (notice (string "Muse Code: sign-in failed: " (signin/failure-text e)) :level :warning :key id)))))

(defn login
  "Start the device flow and answer what to do; the poll runs in the background."
  []
  (signin/cancel id)
  (def l (start-flow))
  (signin/run-login id finish-flow l)
  (string "Muse Code sign-in: open " (l :url) "\nEnter code: " (l :user-code)
          "\nWaiting in the background; the outcome comes as a notice."))

# ------------------------------------------------------------ the command

(defn status-text []
  (def l (signin/waiting id))
  (def e (signin/entry id))
  (cond
    l (string "Muse Code: waiting for the code " (l :user-code) " at " (l :url))
    (and e (not (util/blank? (e "api_key"))))
    (string "Muse Code: signed in as " (or (e "email") (e "account_id")) "; the key does not expire")
    "Muse Code: not signed in; /muse-code starts the sign-in"))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (notice nil :key id)
  "Muse Code: signed out")

(defn panel [summary]
  (signin/panel "Muse Code" summary
                [["Sign in" "/muse-code login" "with a device code, at Muse"]
                 ["Sign out" "/muse-code logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/muse-code typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (login)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "muse-code")
      "status" (status-text)
      "" (let [t (status-text)] [t (panel t)])
      [(verbs/no-choice-text "muse-code" verb ["login" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "muse-code: " (signin/failure-text e)))))

(define-cell muse-code
  :section ["muse-code"]
  :command ["muse-code" command "Sign in to Muse Code with a device code"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "muse-code.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (notice nil :key id))))
