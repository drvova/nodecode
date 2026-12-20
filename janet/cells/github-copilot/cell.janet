# github-copilot -- GitHub Copilot among the organism's providers, signed in
# with a GitHub account: each model on the wire Copilot serves it on, all at
# one address, with the Copilot CLI's identity.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-github-copilot in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# github-copilot provider (see NOTICE).
#
#   provider github-copilot  base_url (https://api.githubcopilot.com), the
#                   bundled rows (models.json) each on its own wire: Claude on
#                   Anthropic Messages (/v1/messages), the newer OpenAI, Grok
#                   and MAI models on Responses (/responses), the rest on chat
#                   (/chat/completions). Its key is the GitHub token /github-
#                   copilot login kept, else COPILOT_GITHUB_TOKEN -- a key
#                   /connect saved answers before both, and no other vendor's
#                   key is ever sent to Copilot
#   prepare         the round goes to the account's own host (the plan host
#                   GitHub named, or copilot-api.<enterprise domain>) while
#                   base_url is Copilot's own; it carries the GitHub token as
#                   its bearer, the Copilot CLI identity, who started it
#                   (X-Initiator: the operator, or the loop after a tool) and
#                   whether it carries an image; a Messages round carries no
#                   Anthropic beta and no cache-marker ttl, which Copilot refuses
#   listing         /models asks the account's host for its chat models with
#                   the CLI identity; a listed model the bundled rows do not
#                   carry joins them on the wire omp's routes give it
#   /github-copilot login [ENTERPRISE-DOMAIN], logout, status
#
# The sign-in is GitHub's device flow with the read:user grant: public
# github.com through the OpenCode OAuth app, an Enterprise instance through
# the Copilot CLI's. The GitHub token is itself Copilot's bearer and has no
# clock; it is kept with no expires_at. An entry that carries one (omp
# stamps ten years) is refreshed when it comes due the way omp does it,
# without the network: the token kept, the expiry dropped. After the token,
# the plan's host is asked of GitHub, and every bundled model's policy is
# set to enabled.
#
# Some Business organizations refuse the chat client identity and others
# the CLI's. Upstream retries a refused identity once as the other within
# the round; the organism's provider seam has no hook after a refusal, so
# here the identity the sign-in's policy calls found working is the one a
# round starts with (COPILOT_INTEGRATION_ID pins one).
#
# Config, a top-level section:  "github-copilot": {"base_url": "https://api.githubcopilot.com"}

(def id "The provider id, the command, and the key the sign-in is kept under." "github-copilot")

(def endpoints
  "Where GitHub and Copilot are reached. :hosts maps a host to the
  scheme://authority[/prefix] it is dialled at instead (a test points them
  at a stand-in); :poll-floor and :poll-scale shape the device poll."
  @{:base "https://api.githubcopilot.com"
    :github-api "https://api.github.com"
    :hosts @{}
    # the shortest wait between two polls, and seconds per interval second GitHub names
    :poll-floor 1
    :poll-scale 1})

(def env-names "Where a GitHub token for Copilot is read from." ["COPILOT_GITHUB_TOKEN"])
(def cli-version "The Copilot CLI version the identity headers mirror." "1.0.82")
(def api-version "The Copilot API version every request names." "2026-08-01")
(def chat-integration-id "The chat surface's integration id: a personal account's first." "copilot-chat")
(def cli-integration-id "The Copilot CLI's: an Enterprise account's, and the other identity." "copilot-developer-cli")
(def opencode-client-id "The OAuth app public github.com signs in through." "Ov23li8tweQw6odWQebz")
(def copilot-cli-client-id "The OAuth app an Enterprise instance signs in through." "Ov23ctDVkRmgkPke0Mmm")
(def scope "The grant the sign-in asks for." "read:user")
(def refresh-skew "A kept token this close to an expiry is refreshed before it is sent." 60)
(def not-signed-in-text
  "GitHub Copilot is not signed in: /github-copilot signs in, or set COPILOT_GITHUB_TOKEN to a GitHub token")

(var base "The Copilot base a round dials, as the section says." (endpoints :base))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def rows "The bundled models, each on its wire." (signin/model-rows (util/path-join cell-dir "models.json")))
(def bundled-ids (tabseq [r :in rows] (r "id") true))

# ------------------------------------------------------------- identity

(defn cli-user-agent [] (string "copilot/" cli-version))

(defn api-headers
  "The headers every Copilot model request starts from: the CLI identity and
  the API version (COPILOT_API_HEADERS)."
  []
  @{"User-Agent" (cli-user-agent) "Editor-Version" (cli-user-agent)
    "Copilot-Integration-Id" cli-integration-id "Copilot-Harness-Id" "copilot-sdk"
    "Openai-Intent" "conversation-agent" "X-GitHub-Api-Version" api-version})

(defn normalize-integration-id [v]
  (def s (when (string? v) (string/trim v)))
  (when (and s (not (empty? s)) (not (string/find "\r" s)) (not (string/find "\n" s))) s))

(defn pinned-integration-id
  "The integration id COPILOT_INTEGRATION_ID pins, or nil."
  []
  (normalize-integration-id (os/getenv "COPILOT_INTEGRATION_ID")))

# ------------------------------------------------------------- addresses

(defn reach
  "URL as it is dialled: its host swapped for the address endpoints :hosts
  names for it, when it names one."
  [url]
  (def at (string/find "://" url))
  (if-not at
    url
    (let [start (+ at 3)
          end (or (string/find "/" url start) (length url))
          host (string/ascii-lower (string/slice url start end))]
      (if-let [to (get-in endpoints [:hosts host])]
        (string (string/trimr to "/") (string/slice url end))
        url))))

(def public-hosts ["api.github.com" "github.com" "www.github.com"])

(defn public-host? [host] (truthy? (and (string? host) (index-of (string/ascii-lower (string/trim host)) public-hosts))))

(defn normalize-domain
  "The host INPUT names (a domain or a URL), lowercased, or nil."
  [input]
  (def s (when (string? input) (string/trim input)))
  (when (and s (not (empty? s)))
    (def at (string/find "://" s))
    (def rest (if at (string/slice s (+ at 3)) s))
    (def auth (string/slice rest 0 (or (some |(string/find $ rest) ["/" "?" "#"]) (length rest))))
    (def hostport (if-let [i (string/find "@" auth)] (string/slice auth (inc i)) auth))
    (def host (string/ascii-lower (string/slice hostport 0 (or (string/find ":" hostport) (length hostport)))))
    (when (and (not (empty? host)) (peg/match ~(* (some (+ (range "az" "09") (set "-."))) -1) host)) host)))

(defn enterprise-domain
  "The GitHub Enterprise domain INPUT names, or nil for public GitHub or nothing."
  [input]
  (def d (normalize-domain input))
  (when (and d (not (public-host? d))) d))

(defn enterprise-base [domain]
  (string "https://" (if (string/has-prefix? "copilot-api." domain) domain (string "copilot-api." domain))))

(defn normalize-api-endpoint
  "INPUT as a plan endpoint: an https URL with a host, trailing slashes
  trimmed, or nil."
  [input]
  (def s (when (string? input) (string/trim input)))
  (when (and s (string/has-prefix? "https://" s) (normalize-domain s))
    (string/trimr s "/")))

(defn account-base
  "Where an account is served when the section says CONFIGURED: the plan's
  host, else the Enterprise instance's, while CONFIGURED is Copilot's own
  host; a relay the operator configured stays."
  [configured enterprise api-endpoint]
  (def copilot (string/find "githubcopilot.com" configured))
  (cond (and api-endpoint copilot) api-endpoint
        (and enterprise copilot) (enterprise-base enterprise)
        configured))

(defn rebased
  "URL moved from the configured base to the account's host."
  [url enterprise api-endpoint]
  (def prefix (string/trimr base "/"))
  (if (string/has-prefix? prefix url)
    (string (account-base prefix enterprise api-endpoint) (string/slice url (length prefix)))
    url))

(defn parse-api-key
  "[TOKEN ENTERPRISE API-ENDPOINT] of a key: omp's {token, enterpriseUrl,
  apiEndpoint}, or a bare token."
  [raw]
  (def parsed (when (and (string? raw) (string/has-prefix? "{" (string/trim raw)))
                (try (json/decode raw) ([_] nil))))
  (def token (when (dictionary? parsed) (parsed "token")))
  (if (and (string? token) (not (util/blank? token)))
    [token (enterprise-domain (parsed "enterpriseUrl")) (normalize-api-endpoint (parsed "apiEndpoint"))]
    [raw nil nil]))

# ------------------------------------------------------------- the models

(def responses-prefixes ["grok-4." "gpt-5" "gpt-6" "oswe" "mai-"])
(def messages-families ["claude-haiku-" "claude-sonnet-" "claude-opus-" "claude-fable-" "claude-mythos-"])

(defn routed-sdk
  "The wire omp's github-copilot routes give a model the bundled rows do not
  carry: Claude on Messages, the newer OpenAI, Grok and MAI models on
  Responses, the rest on chat."
  [model-id]
  (def m (string/ascii-lower (or model-id "")))
  (cond (some |(string/has-prefix? $ m) messages-families) "anthropic"
        (some |(string/has-prefix? $ m) responses-prefixes) "openai-responses"
        "openai-completions"))

# ------------------------------------------------------------- the store

(defn token-entry
  "The auth.json entry of a GitHub TOKEN: no expiry, since it has none."
  [token enterprise endpoint]
  (def e @{"access_token" token "refresh_token" token})
  (when enterprise (put e "enterprise_url" enterprise))
  (when endpoint (put e "api_endpoint" endpoint))
  e)

(defn fresh-entry
  "ENTRY, refreshed and kept first when it carries an expiry within
  refresh-skew seconds: the refresh token becomes the access token again and
  the expiry goes. No network: omp's refresh only re-reads the entry."
  [e]
  (def at (get e "expires_at"))
  (if (and (number? at) (< (- at (signin/now)) refresh-skew))
    (signin/save id (token-entry (let [r (e "refresh_token")] (if (util/blank? r) (e "access_token") r))
                                 (e "enterprise_url") (e "api_endpoint")))
    e))

# --------------------------------------------------------- the credential

(def env-endpoints "A GitHub token's digest -> the plan host GitHub named for it, or :none." @{})

(defn discover-api-endpoint
  "The plan's own API host GitHub names for TOKEN, or nil: a best-effort probe."
  [token]
  (try
    (let [r (signin/exchange "GET" (reach (string (endpoints :github-api) "/copilot_internal/user"))
                             :headers {"authorization" (string "token " token) "user-agent" (cli-user-agent)}
                             :seconds 10)]
      (when (signin/ok? r) (normalize-api-endpoint (get-in r [:json "endpoints" "api"]))))
    ([_] nil)))

(defn env-endpoint
  "The plan host of the environment's TOKEN, asked of GitHub once per process."
  [token]
  (def k (util/sha256-hex token))
  (def known (env-endpoints k))
  (if known
    (when (string? known) known)
    (let [found (discover-api-endpoint token)]
      (put env-endpoints k (or found :none))
      found)))

(defn env-token [] (get (signin/env-key env-names) 1))

(defn credential
  "The key a github-copilot round sends: the signed-in GitHub token
  (refreshed first when it is due), else COPILOT_GITHUB_TOKEN's, else none."
  [name spec]
  (if-let [e (signin/entry id)]
    ((fresh-entry e) "access_token")
    (env-token)))

(defn connected? [] (truthy? (or (signin/entry id) (env-token))))

(defn account-of
  "{:token :enterprise :api-endpoint} the round's KEY speaks for: the sign-in's
  addresses when it is the sign-in's token, the plan host GitHub names for
  the environment's token, or the addresses omp's key envelope carries."
  [key &opt probe]
  (def [token env-enterprise env-endpoint-named] (parse-api-key key))
  (def e (signin/entry id))
  (def mine (and e (= token (e "access_token"))))
  (def from-env (and (not mine) (nil? env-enterprise) (nil? env-endpoint-named) (= token (env-token))))
  {:token token
   :enterprise (or env-enterprise (when mine (e "enterprise_url")))
   :api-endpoint (or env-endpoint-named
                     (when mine (e "api_endpoint"))
                     (when (and from-env (not probe)) (env-endpoint token)))})

# ------------------------------------------------------- the request

(defn- strip-ttl
  "BODY with every cache marker's ttl taken off: the one-hour TTL needs a
  beta Copilot refuses."
  [v]
  (cond (dictionary? v) (do (when-let [m (v "cache_control")] (when (table? m) (put m "ttl" nil)))
                          (eachp [_ x] v (strip-ttl x)))
        (indexed? v) (each x v (strip-ttl x)))
  v)

(defn- last-item [body]
  (def items (let [m (get body "messages")] (if (and (indexed? m) (not (empty? m))) m (get body "input"))))
  (when (and (indexed? items) (not (empty? items))) (last items)))

(defn initiator
  "Who started request BODY: user for the operator's own message, agent for
  a round the loop sends after a tool ran (inferCopilotInitiator)."
  [body]
  (def l (last-item body))
  (def role (when (dictionary? l) (l "role")))
  (cond (not (dictionary? l)) "user"
        (= role "user") (let [c (l "content")]
                          (if (and (indexed? c) (not (empty? c)) (dictionary? (last c))
                                   (= "tool_result" ((last c) "type")))
                            "agent" "user"))
        (or role (l "type")) "agent"
        "user"))

(defn vision?
  "Whether any message of request BODY carries an image."
  [body]
  (defn image? [v]
    (and (dictionary? v)
         (or (truthy? (index-of (v "type") ["image" "image_url" "input_image"]))
             (let [c (v "content")] (and (indexed? c) (truthy? (some image? c)))))))
  (def items (let [m (get body "messages")] (if (indexed? m) m (or (get body "input") []))))
  (truthy? (some image? items)))

(def working-identity
  "A credential-and-host key -> the integration id found working there." @{})

(defn identity-key [token url]
  (def at (string/find "://" url))
  (def host (if at (let [s (+ at 3)] (string/slice url s (or (string/find "/" url s) (length url)))) url))
  (string (string/slice (util/sha256-hex token) 0 16) " " (string/ascii-lower host)))

(defn round-headers
  "The headers a Copilot round adds over its wire's own (buildCopilotDynamicHeaders)."
  [sdk token initiator vision integration-id]
  (merge (if (= sdk "anthropic")
           {"Accept" "text/event-stream" "Anthropic-Dangerous-Direct-Browser-Access" "true"}
           {})
         {"Authorization" (string "Bearer " token)}
         (api-headers)
         {"Copilot-Integration-Id" integration-id
          "X-Initiator" initiator
          "X-Interaction-Type" (string "conversation-" initiator)}
         (if vision {"Copilot-Vision-Request" "true"} {})))

(defn without-headers
  "REQ with every header NAMES name (any case) taken out."
  [req names]
  (def drop (map string/ascii-lower names))
  (merge req {:headers (tabseq [[k v] :pairs (or (req :headers) {})
                                :unless (index-of (string/ascii-lower k) drop)]
                         k v)}))

(defn prepare
  "A round's request: at the account's host (Messages under /v1), with
  Copilot's headers, and on Messages no beta and no cache ttl."
  [req t]
  (def key (t "key"))
  (when (or (util/blank? key) (= key "public")) (signin/fail not-signed-in-text))
  (def a (account-of key))
  (def sdk (get-in t ["spec" "sdk"]))
  (def prefix (string/trimr base "/"))
  (def url0 (req :url))
  # the Anthropic SDK omp drives appends /v1 itself; the dialect appends /messages
  (def url1 (if (and (= sdk "anthropic") (= url0 (string prefix "/messages"))) (string prefix "/v1/messages") url0))
  (def url (rebased url1 (a :enterprise) (a :api-endpoint)))
  (def body (try (json/decode (req :body)) ([_] nil)))
  (def ini (initiator body))
  (def pinned (pinned-integration-id))
  (def cached (normalize-integration-id (working-identity (identity-key (a :token) url))))
  (def first-id (or pinned cached (if (a :enterprise) cli-integration-id chat-integration-id)))
  (def r (signin/with-headers (without-headers (merge req {:url (reach url)})
                                              ["authorization" "x-api-key" "anthropic-beta"])
                              (round-headers sdk (a :token) ini (vision? body) first-id)))
  (if (= sdk "anthropic") (signin/rebody r strip-ttl) r))

# ------------------------------------------------------------ the listing

(defn listing-rows
  "The chat models Copilot's listing TEXT names; embedding models left out."
  [j]
  (def data (when (dictionary? j) (j "data")))
  (def out @[])
  (when (indexed? data)
    (each e data
      (when (dictionary? e)
        (def mid (e "id"))
        (def kind (get-in e ["capabilities" "type"]))
        (when (and (string? mid) (not (util/blank? mid)) (or (nil? kind) (= kind "chat")))
          (def row @{"id" mid})
          (when (string? (e "name")) (put row "display" (e "name")))
          (when-let [w (or (get-in e ["capabilities" "limits" "max_context_window_tokens"])
                           (get-in e ["capabilities" "limits" "max_prompt_tokens"]))]
            (when (number? w) (put row "context_window" w)))
          (array/push out row)))))
  (sort-by |(string/ascii-lower ($ "id")) out))

(defn listing
  "/models: the account's host asked for its chat models with the CLI
  identity. => [ROWS ERROR]."
  [name spec key]
  (def a (when (and key (not= key "public")) (account-of key)))
  (cond
    (or (nil? a) (util/blank? (a :token)) (= "public" (a :token))) [nil "not signed in: /github-copilot signs in"]
    (let [asked (rebased (string (string/trimr base "/") "/models") (a :enterprise) (a :api-endpoint))
          r (signin/exchange "GET" (reach asked)
                             :headers (merge {"Authorization" (string "Bearer " (a :token))} (api-headers)
                                             {"X-Initiator" "user"})
                             :seconds provider/provider-models-fetch-seconds)]
      (if-not (signin/ok? r)
        [nil (string "HTTP " (r :status))]
        (let [found (listing-rows (r :json))]
          # a listed model the bundled rows do not carry rides omp's route
          (when-let [models (get spec "models")]
            (when (array? models)
              (each row found
                (unless (or (bundled-ids (row "id")) (find |(= (row "id") ($ "id")) models))
                  (def m @{"id" (row "id") "sdk" (routed-sdk (row "id"))})
                  (when (row "context_window") (put m "context_window" (row "context_window")))
                  (array/push models m)))))
          (if (empty? found) [nil "empty listing"] [found nil]))))))

(defn spec []
  @{"sdk" "openai-completions" "base_url" base "models" (array ;rows)
    "credential" credential "connected" connected? "prepare" prepare "listing" listing})

# ------------------------------------------------------------ sign-in

(defn client-id [domain] (if (public-host? domain) opencode-client-id copilot-cli-client-id))

(def oauth-headers {"user-agent" "copilot-developer-action/0.0.1"})

(defn start-device-flow
  "Ask DOMAIN for a device code: {:device-code :user-code :uri :interval :expires-in}."
  [domain]
  (def r (signin/exchange "POST" (reach (string "https://" domain "/login/device/code"))
                          :headers oauth-headers :seconds 30
                          :form [["client_id" (client-id domain)] ["scope" scope]]))
  (unless (signin/ok? r) (signin/fail (r :status) " " (r :text)))
  (def j (r :json))
  (unless (dictionary? j) (signin/fail "Invalid device code response"))
  (def f {:device-code (j "device_code") :user-code (j "user_code") :uri (j "verification_uri")
          :interval (j "interval") :expires-in (j "expires_in")})
  (unless (and (string? (f :device-code)) (string? (f :user-code)) (string? (f :uri))
               (number? (f :interval)) (number? (f :expires-in)))
    (signin/fail "Invalid device code response fields"))
  f)

(defn- wait [l seconds]
  (def until (+ (os/clock :monotonic) seconds))
  (while (and (not (l :cancelled)) (< (os/clock :monotonic) until))
    (ev/sleep (min 0.05 (max 0 (- until (os/clock :monotonic))))))
  (not (l :cancelled)))

(defn poll-for-token
  "Poll DOMAIN until the operator confirms the code: the GitHub token, or nil
  when the sign-in was cancelled. omp's cadence: the interval GitHub named
  over a floor, times 1.2; a slow_down takes the interval it names (else five
  seconds more) and 1.4."
  [l domain device]
  (def least (endpoints :poll-floor))
  (def scale (endpoints :poll-scale))
  (def deadline (+ (os/clock :monotonic) (device :expires-in)))
  (defn remaining [] (- deadline (os/clock :monotonic)))
  (var step (max least (* (device :interval) scale)))
  (var multiplier 1.2)
  (var slow-downs 0)
  (var token nil)
  (var stop false)
  (while (and (nil? token) (not stop) (pos? (remaining)))
    (if-not (wait l (min (* step multiplier) (remaining)))
      (set stop true)
      (let [r (signin/exchange "POST" (reach (string "https://" domain "/login/oauth/access_token"))
                               :headers oauth-headers :seconds 30
                               :form [["client_id" (client-id domain)] ["device_code" (device :device-code)]
                                      ["grant_type" "urn:ietf:params:oauth:grant-type:device_code"]])
            j (r :json)]
        (unless (signin/ok? r) (signin/fail (r :status) " " (r :text)))
        (def access (when (dictionary? j) (j "access_token")))
        (def err (when (dictionary? j) (j "error")))
        (cond
          (and (string? access) (not (empty? access))) (set token access)
          (= err "authorization_pending") nil
          (= err "slow_down")
          (let [named (j "interval")]
            (++ slow-downs)
            (set step (if (and (number? named) (pos? named)) (max least (* named scale)) (max least (+ step (* 5 scale)))))
            (set multiplier 1.4))
          (string? err)
          (signin/fail "Device flow failed: " err
                       (let [d (j "error_description")] (if (and (string? d) (not (empty? d))) (string ": " d) "")))))))
  (cond token token
        (or stop (l :cancelled)) nil
        (pos? slow-downs)
        (signin/fail "Device flow timed out after one or more slow_down responses. This is often caused by clock drift in WSL or VM environments. Please sync or restart the VM clock and try again.")
        (signin/fail "Device flow timed out")))

(defn identity-denied?
  "Whether answer R is Copilot denying the client identity: a 403, or a 400
  whose error code is model_not_supported."
  [r]
  (or (= 403 (r :status))
      (and (= 400 (r :status)) (= "model_not_supported" (get-in r [:json "error" "code"])))))

(defn enable-model
  "Set MODEL's policy to enabled for TOKEN's account at BASE-URL; true when
  Copilot took it. A refused chat identity is tried once more as the CLI,
  unless PINNED; the identity that worked is where rounds there start."
  [token model base-url pinned]
  (defn post [integration-id]
    (signin/exchange "POST" (reach (string base-url "/models/" model "/policy"))
                     :headers (merge (api-headers)
                                     {"content-type" "application/json"
                                      "Authorization" (string "Bearer " token)
                                      "Copilot-Integration-Id" integration-id
                                      "Openai-Intent" "chat-policy"
                                      "X-Initiator" "user"
                                      "X-Interaction-Type" "chat-policy"})
                     :body "{\"state\":\"enabled\"}" :seconds 15))
  (try
    (let [r (post (or pinned chat-integration-id))]
      (if (and (not pinned) (identity-denied? r))
        (let [ok (signin/ok? (post cli-integration-id))]
          (when ok (put working-identity (identity-key token base-url) cli-integration-id))
          ok)
        (signin/ok? r)))
    ([_] false)))

(defn enable-all-models
  "Enable every bundled model's policy for TOKEN's account: [ENABLED TOTAL],
  or nil when the sign-in was cancelled."
  [l token enterprise endpoint]
  (def at (or endpoint (if enterprise (enterprise-base enterprise) (endpoints :base))))
  (def pinned (pinned-integration-id))
  (def ids (distinct (map |($ "id") rows)))
  (var enabled 0)
  (var cancelled false)
  (each m ids
    (if (l :cancelled) (do (set cancelled true) (break)))
    (when (enable-model token m at pinned) (++ enabled)))
  (unless cancelled [enabled (length ids)]))

(defn- finish-sign-in [l domain enterprise device]
  (try
    (when-let [token (poll-for-token l domain device)]
      (def endpoint (discover-api-endpoint token))
      (unless (l :cancelled)
        (signin/save id (token-entry token enterprise endpoint))
        # a failure said before stands no longer; the success is said once
        (notice nil :key id)
        (when-let [[enabled total] (enable-all-models l token enterprise endpoint)]
          (notice (string "github-copilot: signed in" (if enterprise (string " to " enterprise) "")
                          (if endpoint (string " (served at " endpoint ")") "")
                          "; " enabled " of " total " models enabled")))))
    ([e]
      (unless (l :cancelled)
        (notice (string "github-copilot: sign-in failed: " (signin/failure-text e)) :level :warning :key id)))))

(defn login
  "Start the device sign-in at public GitHub, or at the Enterprise instance
  ARGUMENT names: answer what to do, finish in the background."
  [argument]
  (def trimmed (string/trim (or argument "")))
  (def normalized (normalize-domain trimmed))
  (if (and (not (empty? trimmed)) (nil? normalized))
    (string "github-copilot: " trimmed " is not a GitHub Enterprise URL or domain")
    (let [enterprise (enterprise-domain trimmed)
          domain (or enterprise "github.com")
          [ok device] (try [true (start-device-flow domain)] ([e] [false e]))]
      (if-not ok
        (string "github-copilot: could not start the sign-in at " domain ": " (signin/failure-text device))
        (do
          (signin/run-login id (fn [l] (finish-sign-in l domain enterprise device))
                            @{:user-code (device :user-code) :uri (device :uri)})
          (string "Open " (device :uri) " and enter the code " (device :user-code)
                  " to sign in to GitHub Copilot" (if enterprise (string " on " enterprise) "")
                  ". Nodecode finishes the sign-in once GitHub confirms it and says so in a notice."))))))

# ------------------------------------------------------------ the command

(defn status-text []
  (def e (signin/entry id))
  (def waiting (if (signin/waiting id) "; a sign-in is in progress" ""))
  (cond
    e (string "github-copilot: signed in"
              (if-let [d (e "enterprise_url")] (string " to " d) "")
              (if-let [p (e "api_endpoint")] (string ", served at " p) "")
              waiting)
    (env-token) (string "github-copilot: using the GitHub token in COPILOT_GITHUB_TOKEN" waiting)
    (signin/waiting id) "github-copilot: a sign-in is in progress"
    "github-copilot: not signed in; /github-copilot signs in at github.com or at a GitHub Enterprise instance"))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (notice nil :key id)
  "github-copilot: signed out")

(defn panel [summary]
  (signin/panel "GitHub Copilot" summary
                [["Sign in" "/github-copilot login" "at github.com, with a device code"]
                 ["Sign in at a GitHub Enterprise instance" "/github-copilot login"
                  "with a device code, at your company's GitHub" :ask "Domain"
                  "the instance's domain, like github.example.com"]
                 ["Sign out" "/github-copilot logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/github-copilot typed alone answers its panel; login [DOMAIN], logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (def arg (first (filter |(not (empty? $)) (string/split " " rest))))
  (try
    (case verb
      "login" (login arg)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "github-copilot")
      "status" (status-text)
      "" (let [t (status-text)] [t (panel t)])
      [(verbs/no-choice-text "github-copilot" verb ["login" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "github-copilot: " (signin/failure-text e)))))

(define-cell github-copilot
  :section ["github-copilot"]
  :command ["github-copilot" command "Sign in to GitHub Copilot, or out"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "github-copilot.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (notice nil :key id))))
