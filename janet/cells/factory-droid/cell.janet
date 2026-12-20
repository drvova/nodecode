# factory-droid -- Factory Droid, Factory's model subscription, among the
# organism's providers: sign in with a WorkOS device code, and each model
# goes to Factory's LLM proxy on the wire its upstream speaks, the way the
# Factory CLI sends it.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-factory-droid in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's factory-droid provider (see NOTICE).
#
#   provider factory-droid  the roster omp's discovery answers offline
#                           (models.json), each model on its wire:
#                             openai-completions  /api/llm/o/v1/chat/completions
#                             openai-responses    /api/llm/o/v1/responses
#                             anthropic-messages  /api/llm/a/v1/messages
#                             google-generate     /api/llm/g/v1/generate
#                           on https://api.factory.ai, or api.eu.factory.ai
#                           for an account whose residency is the EU. Its key
#                           is the WorkOS token the sign-in kept, refreshed
#                           within a minute of expiry; a key /connect saved
#                           answers first. There is no key variable: Factory's
#                           API keys do not reach the LLM proxy
#   prepare                 each wire's body as the CLI sends it (wire.janet),
#                           and Factory's identity in place of the dialect's
#                           credential headers
#   dialect factory-droid-google
#                           the core's Gemini request and fold, the body set
#                           for /generate and its tool names turned back on
#                           the calls that return
#   listing                 the roster, asked of no endpoint
#   /factory-droid          login (a WorkOS device code), logout, status
#
# Config, a top-level section:  "factory-droid": {"base_url": "https://api.factory.ai"}

(def id "The provider id, and the key the sign-in is kept under." "factory-droid")
(def google-dialect "The dialect Factory's Gemini route rides." "factory-droid-google")

(def endpoints
  "Where Factory and WorkOS are reached (a test points these at a stand-in)."
  @{:host "https://api.factory.ai"
    :eu-host "https://api.eu.factory.ai"
    :device "https://api.workos.com/user_management/authorize/device"
    :token "https://api.workos.com/user_management/authenticate"
    # the least seconds between two polls
    :min-interval 1})

(def client-id "The Factory CLI's public WorkOS client." "client_01HNM792M5G5G1A2THWPXKFMXB")
(def client-version "The Factory CLI version the identity headers mirror." "0.230.0")
(def runtime-version "The Node version the SDK fingerprint names." "v26.3.0")
(def openai-platform "The OpenAI-Platform hint a request routed to OpenAI carries." "org-bHuLtG1fGmYk5YaOihAAXFBw")
(def fallback-lifetime "Seconds a token without an exp claim is taken to live." 86400)
(def refresh-margin "A token that expires within this many seconds is refreshed before use." 60)
(def timeout "Seconds one sign-in exchange may take." 15)

(def wires
  "Each Factory wire: the dialect that speaks it and its path on the host."
  {"openai-completions" ["openai-completions" "/api/llm/o/v1/chat/completions"]
   "openai-responses" ["openai-responses" "/api/llm/o/v1/responses"]
   "anthropic-messages" ["anthropic" "/api/llm/a/v1/messages"]
   "google-generate" [google-dialect "/api/llm/g/v1/generate"]})

(defn dialect-wire "The Factory wire DIALECT speaks." [dialect]
  (some (fn [[w [d]]] (when (= d dialect) w)) (pairs wires)))

(def settings "The section's base, as the cell started with it." @{})
(defn base [] (string/trimr (or (settings :base) (endpoints :host)) "/"))
(defn host
  "The host a REGION account is served at: the base, moved to the EU host
  for EU residency while the base is Factory's own."
  [region]
  (if (and (= region "eu") (= (base) (string/trimr (endpoints :host) "/"))) (endpoints :eu-host) (base)))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def roster "The bundled rows, as the file has them."
  (let [d (json/decode (slurp (util/path-join cell-dir "models.json")))] (if (indexed? d) d [])))
(def by-id (tabseq [r :in roster] (r "id") r))
(def model-rows (signin/model-rows (util/path-join cell-dir "models.json") {"google-generate" google-dialect}))

(defn rows
  "The roster, each model on its wire's dialect unless the operator's config
  pins one (providers.factory-droid.sdk)."
  []
  (def pinned (config/get-in ["providers" id "sdk"]))
  (seq [r :in model-rows] (if pinned (merge r {"sdk" nil}) r)))

# ------------------------------------------------------------- the round

(defn round-effort
  "The effort a round on ROW runs at, from EFFORT, or nil for thinking off:
  the pick, else the model's own default, which is off where the registry
  says so."
  [row effort]
  (cond (nil? effort) (when (and row (not (row "default_off"))) (row "default_effort"))
        (index-of (string/ascii-lower effort) ["off" "none"]) nil
        effort))

(defn upstream
  "The upstream that serves ROW in the inference REGION: the first of its
  rotation the region serves, or nil."
  [row region]
  (def us (get-in row ["upstreams" region]))
  (when (and (indexed? us) (not (empty? us))) (us 0)))

(defn deterministic-uuid
  "The leading 128 bits of SEED's SHA-256 in a UUID's shape: the same
  session is the same id at every round."
  [seed]
  (def h (util/sha256-hex seed))
  (string (string/slice h 0 8) "-" (string/slice h 8 12) "-" (string/slice h 12 16) "-"
          (string/slice h 16 20) "-" (string/slice h 20 32)))

(defn- assistant-in-body?
  "Whether the round's history, as BODY carries it, holds an assistant turn."
  [body]
  (truthy? (or (some |(= "assistant" (get $ "role")) (or (body "messages") []))
               (some |(and (dictionary? $) (or (= "assistant" ($ "role")) (= "function_call" ($ "type"))))
                     (let [i (body "input")] (if (indexed? i) i [])))
               (some |(= "model" (get $ "role")) (or (body "contents") [])))))

(defn round-facts
  "The facts of the round T is: model, row, regions, upstream, effort, the
  session and the message ids, the org. A model its account's region does
  not serve is refused here."
  [t]
  (def model (t "model"))
  (def row (by-id model))
  (def e (signin/entry id))
  # the sign-in's org and regions, when the round sends its token
  (def own (when (and e (= (t "key") (e "access_token"))) e))
  (def region (or (get own "region") "global"))
  (def inference (or (get own "inference_region") (if (= region "eu") "eu" "global")))
  (def up (when row (upstream row inference)))
  (when (and row (nil? up))
    (error {:provider-error "Factory Droid model is unavailable in this account region." :retryable false}))
  (def request (signin/uuid))
  @{:model model :row row :region region :inference inference :upstream up
    :effort (round-effort row (t "effort"))
    :request request
    # no session: the message id stands in for it, as omp's does
    :session (if-let [s (t "session")] (deterministic-uuid (string s)) request)
    :org (or (get own "org_id") (get (signin/jwt-claims (t "key")) "external_org_id"))
    :temperature ((provider/controls) :temperature)})

# --------------------------------------------------- the identity it carries

(defn- stainless-arch []
  (case (os/arch) :x64 "x64" :x86-64 "x64" :aarch64 "arm64" :arm64 "arm64" :x86 "x86"
    (string "other::" (os/arch))))

(defn- stainless-os []
  (case (os/which) :macos "MacOS" :windows "Windows" :mingw "Windows" :linux "Linux" :freebsd "FreeBSD"
    (string "Other::" (os/which))))

(defn identity-headers
  "The headers a Factory request on WIRE carries beyond the dialect's own."
  [key wire facts]
  (def up (facts :upstream))
  (def locked (or (facts :assistant) (index-of up ["xai" "google"])))
  (def hs @{"authorization" (string "Bearer " key)
            "User-Agent" (string "factory-cli/" client-version)
            "X-Client-Version" client-version
            "X-Factory-Client" "cli"
            "x-provider-routing-source" (if locked "session_lock" "registry_default")
            "x-session-id" (facts :session)
            "x-assistant-message-id" (facts :request)})
  (when (facts :org) (put hs "X-Factory-Org-Id" (facts :org)))
  (when up (put hs "x-api-provider" up))
  (when (index-of wire ["openai-completions" "openai-responses"])
    (put hs "Accept" "application/json")
    (when (index-of up ["openai" "azure_openai"]) (put hs "OpenAI-Platform" openai-platform)))
  (unless (= wire "google-generate")
    (merge-into hs {"X-Stainless-Lang" "js"
                    "X-Stainless-Package-Version" (if (= wire "anthropic-messages") "0.70.1" "6.25.0")
                    "X-Stainless-Runtime" "node"
                    "X-Stainless-Runtime-Version" runtime-version
                    "X-Stainless-Arch" (stainless-arch)
                    "X-Stainless-OS" (stainless-os)
                    "X-Stainless-Retry-Count" "0"}))
  (when (= wire "anthropic-messages")
    # the Anthropic SDK's own: a 600 s client, a key it insists on, and the
    # headers omp's Anthropic client sends any host but Anthropic's
    (merge-into hs {"X-Stainless-Timeout" "600" "x-api-key" "placeholder" "Accept" "text/event-stream"
                    "anthropic-dangerous-direct-browser-access" "true" "x-app" "cli"}))
  (when (= wire "google-generate") (put hs "Accept" "*/*"))
  hs)

(defn prepare
  "A Factory round's request: the body as the CLI sends it, the region's
  host and the wire's path, and Factory's identity in place of the
  dialect's credential headers."
  [req t]
  (when (or (nil? (t "key")) (= "public" (t "key")))
    (error {:provider-error "No Factory Droid credentials found. /factory-droid signs in (a WorkOS device code)."
            :retryable false}))
  (def spec (t "spec"))
  (def dialect (spec "sdk"))
  (def wire (or (dialect-wire dialect) "openai-completions"))
  (def facts (or (req :facts) (round-facts t)))
  (var betas (let [b (get-in req [:headers "anthropic-beta"])] (if (util/blank? b) @[] (string/split "," b))))
  (def req (signin/rebody req
             (fn [body]
               (put facts :assistant (assistant-in-body? body))
               (case wire
                 "openai-completions" (chat-body body facts)
                 "openai-responses" (responses-body body facts)
                 "anthropic-messages" (set betas (messages-body body betas facts))
                 nil)
               body)))
  (def path (get-in wires [wire 1]))
  # (signin/with-headers cannot take a header out: a nil value never rides
  # in a table or a struct, so the dialect's credential headers go here.)
  (def drop ["authorization" "x-api-key" "x-goog-api-key" "accept" "anthropic-beta"])
  (def kept (tabseq [[k v] :pairs (or (req :headers) {}) :unless (index-of (string/ascii-lower k) drop)] k v))
  (unless (empty? betas) (put kept "anthropic-beta" (string/join betas ",")))
  (-> (merge req {:headers kept})
      (signin/with-headers (identity-headers (t "key") wire facts))
      (merge {:url (or (spec "endpoint") (string (host (facts :region)) path))})))

# ------------------------------------------------- the Gemini route's dialect

(defn google-request
  "The core's Gemini request, its body set for Factory's /generate; the
  tool names it renamed ride beside it for the send."
  [system messages tools t]
  (def req (provider/google-request system messages tools t))
  (def facts (round-facts t))
  (def body (json/decode (req :body)))
  (put facts :assistant (assistant-in-body? body))
  (def [body names] (gemini-body body facts))
  (merge req {:body (json/encode body) :names names :facts facts}))

(defn google-send
  "Send REQ and feed ON-EVENT its events, each function call's wire name
  turned back into the tool's own."
  [req t on-event session]
  (def names (or (req :names) {}))
  (http/stream-sse req
                   (fn [e]
                     (def d (try (json/decode (e :data)) ([_] nil)))
                     (if (and (dictionary? d) (some |(get-in $ ["content" "parts"]) (or (d "candidates") [])))
                       (do (each c (d "candidates")
                             (each p (or (get-in c ["content" "parts"]) [])
                               (when-let [call (p "functionCall")
                                          own (names (call "name"))]
                                 (put call "name" own))))
                         (on-event (merge e {:data (json/encode d)})))
                       (on-event e)))))

# ------------------------------------------------------------- the key

(defn- excerpt [r]
  (def text (string (or (r :text) "")))
  (string/slice text 0 (min 500 (length text))))

(defn- ok? [r] (< (or (r :status) 0) 400))

(defn- post-form [url form]
  (signin/exchange "POST" url :form form :seconds timeout))

(defn- scalar [v]
  (cond (and (string? v) (not (empty? v))) v
        (number? v) (string v)))

(defn token-entry
  "The oauth_tokens entry the WorkOS answer R makes, PREVIOUS filling what
  the answer leaves out."
  [r &opt previous]
  (def body (or (r :json) {}))
  (def access (get body "access_token"))
  (unless (and (string? access) (not (empty? access)))
    (signin/fail "factory-droid token response missing access token: " (excerpt r)))
  (def claims (signin/jwt-claims access))
  (def exp (get claims "exp"))
  (def e @{"access_token" access
           "refresh_token" (or (scalar (body "refresh_token")) (get previous "refresh_token") "")
           "expires_at" (if (number? exp) (math/floor exp) (+ (signin/now) fallback-lifetime))})
  (when-let [v (or (scalar (get-in body ["user" "email"])) (scalar (get claims "email")) (scalar (get previous "email")))]
    (put e "email" v))
  (when-let [v (or (scalar (get-in body ["user" "id"])) (scalar (get claims "sub")) (scalar (get previous "account_id")))]
    (put e "account_id" v))
  (when-let [v (scalar (get claims "external_org_id"))] (put e "org_id" v))
  e)

(defn whoami
  "ENTRY with the org and the regions Factory's whoami names. LOGIN refuses
  what a refresh forgives."
  [entry login]
  (def org (entry "org_id"))
  (def region (entry "region"))
  (def r (try (signin/exchange "GET" (string (host region) "/api/cli/whoami") :seconds timeout
                               :headers (merge {"Authorization" (string "Bearer " (entry "access_token"))}
                                               (if org {"X-Factory-Org-Id" org} {})))
           ([e] (if login (error e) nil))))
  (when (and login (not (ok? r)))
    (signin/fail "Factory identity check failed (" (r :status) "): " (excerpt r)))
  (when (and r (ok? r) (dictionary? (r :json)))
    (def body (r :json))
    (def answered (or (scalar (body "orgId")) org))
    (def carried (or (nil? answered) (nil? org) (= answered org)))
    (def region (let [named (body "region")]
                  (if (index-of named ["eu" "global"]) named (when carried (entry "region")))))
    (def inference (let [named (body "inferenceRegion")]
                     (if (index-of named ["global" "eu" "us"])
                       named
                       (or (when carried (entry "inference_region")) (if (= region "eu") "eu" "global")))))
    (when (and login (nil? answered)) (signin/fail "Factory login did not resolve an organization"))
    (put entry "org_id" answered)
    (put entry "region" region)
    (put entry "inference_region" inference))
  (when (and login (nil? (entry "org_id"))) (signin/fail "Factory login did not resolve an organization"))
  entry)

(defn identify
  "ENTRY, the token answer RAW made, with the WorkOS organization, the
  Factory org and the regions carried from STORED while the org stays the
  same, then asked of whoami."
  [entry raw stored login]
  (unless (and (scalar (get raw "refresh_token")) (not (empty? (entry "refresh_token"))))
    (signin/fail "Factory token response missing refresh token"))
  (def stored-active (get stored "active_organization_id"))
  (def selected (or (scalar (get raw "organization_id")) stored-active))
  (def stored-org (get stored "org_id"))
  (def org (entry "org_id"))
  (def changed (and org stored-org (not= org stored-org)))
  (def same (and (not changed) (or (nil? selected) (nil? stored-active) (= selected stored-active))))
  (when selected (put entry "active_organization_id" selected))
  (when-let [o (or org (when same stored-org))] (put entry "org_id" o))
  (when same
    (when-let [r (get stored "region")] (put entry "region" r))
    (when-let [r (get stored "inference_region")] (put entry "inference_region" r)))
  (whoami entry login))

(defn refresh-entry
  "ENTRY refreshed: the refresh_token grant with its WorkOS organization,
  then whoami."
  [entry]
  (def token (entry "refresh_token"))
  (when (util/blank? token)
    (signin/fail "the Factory sign-in expired and holds no refresh token; /factory-droid signs in again"))
  (def r (post-form (endpoints :token)
                    [["grant_type" "refresh_token"] ["client_id" client-id] ["refresh_token" token]
                     ["organization_id" (entry "active_organization_id")]]))
  (unless (ok? r)
    (signin/fail "factory-droid token refresh failed: " (r :status) " " (excerpt r) "; /factory-droid signs in again"))
  (identify (token-entry r entry) (or (r :json) {}) entry false))

(defn- expiring? [e]
  (def at (e "expires_at"))
  (and (number? at) (< (- at (signin/now)) refresh-margin)))

(var- refresh-lock nil)
(defn- lock [] (or refresh-lock (set refresh-lock (ev/lock))))

(defn credential
  "The key a factory-droid round sends: the sign-in's WorkOS token,
  refreshed first when it is about to expire; nothing else."
  [name spec]
  (def e (signin/entry id))
  (when (and e (string? (e "access_token")))
    (if (expiring? e)
      (do (ev/acquire-lock (lock))
        (defer (ev/release-lock (lock))
          # another round's refresh, landed while this one waited, is used as it is
          (def current (signin/entry id))
          (if (and current (expiring? current))
            ((signin/save id (refresh-entry current)) "access_token")
            (get current "access_token"))))
      (e "access_token"))))

(defn connected? [] (truthy? (signin/entry id)))

(defn listing
  "The roster as a listing answers it: Factory has no listing endpoint."
  [name spec key]
  [(seq [r :in roster] @{"id" (r "id") "display" (r "name") "context_window" (r "context")}) nil])

(defn spec []
  @{"sdk" "openai-completions" "base_url" (string (base) "/api/llm/o/v1") "models" (rows)
    "credential" credential "connected" connected? "prepare" prepare "listing" listing})

# ------------------------------------------------------------ sign-in

(defn- start-flow []
  (def r (post-form (endpoints :device) [["client_id" client-id]]))
  (unless (ok? r) (signin/fail "factory-droid device authorization failed: " (r :status) " " (excerpt r)))
  (def j (or (r :json) {}))
  (def user-code (scalar (get j "user_code")))
  (def device-code (scalar (get j "device_code")))
  (def uri (scalar (get j "verification_uri")))
  (unless (and user-code device-code uri)
    (signin/fail "factory-droid device authorization response missing required fields"))
  (def interval (get j "interval"))
  (def expires (get j "expires_in"))
  @{:user-code user-code :device-code device-code
    :url (or (scalar (get j "verification_uri_complete")) uri)
    # RFC 8628's five seconds when the answer names none, never under the least
    :interval (max (endpoints :min-interval) (math/floor (if (number? interval) interval 5)))
    :deadline (when (number? expires) (+ (signin/now) expires))})

(defn- poll-once [l]
  (def r (post-form (endpoints :token)
                    [["grant_type" "urn:ietf:params:oauth:grant-type:device_code"]
                     ["client_id" client-id] ["device_code" (l :device-code)]]))
  (def j (r :json))
  (def err (when (dictionary? j) (j "error")))
  (cond (and (ok? r) (nil? err)) [:complete r]
        (= err "authorization_pending") [:pending]
        (= err "slow_down") [:slow-down]
        (= err "expired_token") (signin/fail "factory-droid device code expired; restart the login")
        (= err "access_denied") (signin/fail "factory-droid device authorization was denied")
        (signin/fail "factory-droid device token request failed: " (r :status)
                     (let [d (or (when (dictionary? j) (scalar (j "error_description"))) (scalar err))]
                       (if d (string " " d) "")))))

(defn- pause [seconds l]
  (def until (+ (os/clock :monotonic) seconds))
  (while (and (< (os/clock :monotonic) until) (not (l :cancelled)))
    (ev/sleep (min 0.2 (max 0 (- until (os/clock :monotonic)))))))

(defn- poll-flow
  "Poll until the grant completes: the token answer, or nil when cancelled."
  [l]
  (var slowed 0)
  (var out nil)
  (while (and (nil? out) (not (l :cancelled)))
    (when (and (l :deadline) (>= (signin/now) (l :deadline)))
      (signin/fail (if (pos? slowed)
                     "device flow timed out after one or more slow_down responses; this is often clock drift in a VM, so sync its clock and try again"
                     "device flow timed out")))
    (def [state r] (poll-once l))
    (unless (l :cancelled)
      (case state
        :complete (set out r)
        :slow-down (do (++ slowed) (put l :interval (+ (l :interval) 5)))
        nil)
      (unless out
        (pause (if (l :deadline) (max 0 (min (l :interval) (- (l :deadline) (signin/now)))) (l :interval)) l))))
  out)

(defn login
  "Ask WorkOS for a device code, answer where to enter it, and poll in the
  background; the outcome comes as a notice."
  []
  (signin/cancel id)
  (def flow (start-flow))
  (signin/run-login id
    (fn [l]
      (try
        (when-let [r (poll-flow l)]
          (def entry (identify (token-entry r) (or (r :json) {}) nil true))
          (unless (l :cancelled)
            (signin/save id entry)
            (signin/signed-in id (string "Factory Droid: signed in"
                                         (if-let [w (or (entry "email") (entry "account_id"))] (string " as " w) "")
                                         (if-let [g (entry "region")] (string ", " g " region") ""))
                              id)))
        ([e] (unless (l :cancelled)
               (notice (string "Factory Droid: sign-in failed: " (signin/failure-text e)) :level :warning :key id)))))
    flow)
  (signin/open-browser (flow :url))
  (string "Factory Droid sign-in: open " (flow :url) "\nEnter code: " (flow :user-code)
          "\nWaiting in the background; the outcome comes as a notice."))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (notice nil :key id)
  "Factory Droid: signed out")

(defn status-text []
  (def l (signin/waiting id))
  (def e (signin/entry id))
  (cond l (string "Factory Droid: waiting for the code " (l :user-code) " at " (l :url))
        e (let [left (- (or (e "expires_at") 0) (signin/now))
                who (or (e "email") (e "account_id"))]
            (string "Factory Droid: signed in" (if who (string " as " who) "")
                    (if (e "org_id") (string " (org " (e "org_id") ")") "")
                    "; the token "
                    (if (pos? left) (string "expires in " (math/ceil (/ left 60)) " min")
                      "expired, and is refreshed at the next round")))
        "Factory Droid: not signed in; /factory-droid starts the sign-in"))

(defn panel [summary]
  (signin/panel "Factory Droid" summary
                [["Sign in" "/factory-droid login" "with a device code, at Factory"]
                 ["Sign out" "/factory-droid logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/factory-droid typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (login)
      "logout" (logout)
      "" (let [t (status-text)] [t (panel t)])
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "factory-droid")
      "status" (status-text)
      [(verbs/no-choice-text "factory-droid" verb ["login" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "factory-droid: " (signin/failure-text e)))))

(define-cell factory-droid
  :section ["factory-droid"]
  :command ["factory-droid" command "Sign in to Factory Droid with a WorkOS device code"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "factory-droid.base_url is " (string/format "%j" b) "; an address")))
           (put settings :base b)
           (provider/register-dialect google-dialect
                                      {:request google-request :folder provider/google-folder :send google-send})
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (put provider/dialects google-dialect nil)
             (notice nil :key id))))
