# kimi-code -- Kimi Code, Moonshot's coding subscription, among the
# organism's providers: a device-code sign-in, and every model on Kimi's
# Anthropic-compatible Messages wire with the Kimi CLI's fingerprint.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-kimi-code in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# kimi-code provider (see NOTICE).
#
#   provider kimi-code  Messages at base_url (https://api.kimi.com/coding/v1,
#                   the wire appends /messages), the bundled rows
#                   (models.json) as its models; its key is the sign-in's
#                   token, refreshed first when it expires within a minute,
#                   else KIMI_API_KEY, else KIMI_CODE_API_KEY -- a key /connect
#                   saved answers before all three, and ANTHROPIC_API_KEY is
#                   never sent to Kimi
#   prepare         the key as a bearer and no x-api-key; x-app and the
#                   browser-access header omp's client adds, the session, and
#                   the Kimi CLI's fingerprint (User-Agent KimiCLI/<version>,
#                   X-Msh-Platform, X-Msh-Version, the machine's name, model,
#                   OS version and a device id kept in the home's
#                   kimi-device-id); K3, K3-256k and K2.8 Preview think
#                   adaptively (thinking {type adaptive}, the effort in
#                   output_config, minimal spoken as low; off on K3 asks for
#                   its lowest rung, off on K2.8 Preview pins low); a thinking
#                   request keeps every replayed thinking block
#                   (context_management clear_thinking keep all), and every
#                   request carries the interleaved-thinking beta
#   listing         GET <base>/models as omp's discovery asks it (a bearer,
#                   User-Agent KimiCLI/1.0, X-Msh-Platform)
#   /kimi-code      login (a device code), logout, status
#
# The sign-in: RFC 8628 against https://auth.kimi.com (KIMI_CODE_OAUTH_HOST
# or KIMI_OAUTH_HOST moves it), both requests forms carrying the
# fingerprint. The token is kept in auth.json under oauth_tokens.kimi-code
# (access_token, refresh_token, expires_at, account_id from the token's
# user_id claim, else its sub) and refreshed with the refresh_token grant.
#
# Config, a top-level section:  "kimi-code": {"base_url": "https://api.kimi.com/coding/v1"}

(def id "The provider id, the command, and the key the sign-in is kept under." "kimi-code")

(def endpoints
  "Where Kimi is reached (a test points these at a stand-in); :poll-scale is
  seconds slept per second of the interval Kimi names."
  @{:base "https://api.kimi.com/coding/v1"
    :oauth "https://auth.kimi.com"
    :poll-scale 1})

(def client-id "The Kimi CLI's public OAuth client." "17e5f671-d194-4dfb-9706-5516cb48c098")
(def oauth-host-env "Where an override of the sign-in host is read from." ["KIMI_CODE_OAUTH_HOST" "KIMI_OAUTH_HOST"])
(def env-names "Where a Kimi Code key is read from, in order." ["KIMI_API_KEY" "KIMI_CODE_API_KEY"])
(def client-version "The version the fingerprint headers carry: the ported omp's." "18.8.3")
(def refresh-margin "A token that expires within this many seconds is refreshed before use." 60)
(def adaptive-models "The models whose thinking format is Kimi's own." ["k3" "k3-256k" "kimi-for-coding"])
(def effort-required-models "The models whose endpoint refuses thinking off." ["k3" "k3-256k"])
(def keep-thinking-beta "context-management-2025-06-27")
(def interleaved-beta "interleaved-thinking-2025-05-14")

(var base "The Messages base a round dials." (endpoints :base))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def models-path (util/path-join cell-dir "models.json"))
# omp declares every bundled model on the Messages wire (kimiApiFormat anthropic)
(def rows "The bundled models." (signin/model-rows models-path {"openai-completions" "anthropic"}))
(def raw-rows (let [d (try (json/decode (slurp models-path)) ([_] nil))] (if (indexed? d) d [])))

# ------------------------------------------------------ the fingerprint

(def fingerprint "The fingerprint headers, once computed." @{})

(defn sanitized
  "VALUE with every character outside printable ASCII taken out and trimmed,
  or FALLBACK (unknown) when nothing is left."
  [value &opt fallback]
  (def clean (string/trim (string/from-bytes ;(filter |(<= 32 $ 126) (string/bytes (string (or value ""))))) " "))
  (if (empty? clean) (or fallback "unknown") clean))

(defn- read-line [path]
  (when-let [t (try (slurp path) ([_] nil))]
    (def l (string/trim (first (string/split "\n" t))))
    (unless (empty? l) l)))

(defn device-name []
  (or (read-line "/etc/hostname") (os/getenv "HOSTNAME") (os/getenv "COMPUTERNAME")))

(defn device-model
  "The machine as Node's os module names it: platform, kernel release, arch."
  []
  (def label (case (os/which) :linux "Linux" :macos "macOS" :windows "Windows" (string (os/which))))
  (def arch (case (os/arch) :x64 "x64" :x86 "ia32" :aarch64 "arm64" :arm "arm" (string (os/arch))))
  (string/join (filter |(not (empty? $)) [label (or (read-line "/proc/sys/kernel/osrelease") "") arch]) " "))

(defn os-version [] (or (read-line "/proc/sys/kernel/version") (string (os/which))))

(defn device-id
  "This install's Kimi device id: the one kept in the home's kimi-device-id,
  else a fresh random one, written there for next time."
  []
  (def path (paths/home "kimi-device-id"))
  (or (read-line path)
      (let [fresh (util/hex (sys/random-bytes 16))]
        (try (do (util/write-atomic path (string fresh "\n")) (util/owner-only! path 8r600)) ([_] nil))
        fresh)))

(defn client-headers
  "The Kimi CLI's identity, which every Kimi Code request carries, the
  sign-in's included."
  []
  (when (empty? fingerprint)
    (merge-into fingerprint
                {"User-Agent" (string "KimiCLI/" client-version)
                 "X-Msh-Platform" "kimi_cli"
                 "X-Msh-Version" client-version
                 "X-Msh-Device-Name" (sanitized (device-name))
                 "X-Msh-Device-Model" (sanitized (device-model))
                 "X-Msh-Os-Version" (sanitized (os-version))
                 "X-Msh-Device-Id" (sanitized (device-id))}))
  fingerprint)

# ------------------------------------------------------------ exchanges

(defn oauth-base []
  (or (get (signin/env-key oauth-host-env) 1) (endpoints :oauth)))

(defn device-url [] (string (string/trimr (oauth-base) "/") "/api/oauth/device_authorization"))
(defn token-url [] (string (string/trimr (oauth-base) "/") "/api/oauth/token"))

(defn exchange
  "POST the form PARAMS to URL with the fingerprint: {:status :json :text}."
  [url params]
  (signin/exchange "POST" url :form params :headers (client-headers) :seconds 30))

(defn ok? [r] (and (number? (r :status)) (< (r :status) 400)))

(defn excerpt [r] (string/slice (r :text) 0 (min 500 (length (r :text)))))

# ------------------------------------------------------------- the token

(defn- claim [claims & names]
  (some (fn [n] (let [v (get claims n)]
                  (cond (and (string? v) (not (empty? v))) v
                        (number? v) (string v))))
        names))

(defn token-entry
  "The oauth_tokens entry token answer R makes, PREVIOUS (the kept entry, on
  a refresh) filling what it leaves out."
  [r &opt previous]
  (def j (r :json))
  (def access (when (dictionary? j) (j "access_token")))
  (def seconds (when (dictionary? j) (j "expires_in")))
  (unless (and (string? access) (not (empty? access)))
    (signin/fail "kimi-code token response missing access token: " (excerpt r)))
  (unless (number? seconds) (signin/fail "kimi-code token response missing expires_in"))
  (def claims (signin/jwt-claims access))
  (def refresh (j "refresh_token"))
  (def e @{"access_token" access
           "refresh_token" (cond (and (string? refresh) (not (empty? refresh))) refresh
                                 (get previous "refresh_token") (previous "refresh_token")
                                 "")
           "expires_at" (+ (signin/now) (math/round seconds))})
  (when-let [a (or (when claims (claim claims "user_id" "sub")) (get previous "account_id"))]
    (put e "account_id" a))
  e)

(defn expiring? [e]
  (def at (get e "expires_at"))
  (and (number? at) (< (- at (signin/now)) refresh-margin)))

(defn refresh-entry
  "ENTRY refreshed with its refresh token: the refresh_token grant."
  [e]
  (def token (e "refresh_token"))
  (when (util/blank? token)
    (signin/fail "the Kimi Code sign-in expired and holds no refresh token; /kimi-code signs in again"))
  (def r (exchange (token-url) [["grant_type" "refresh_token"] ["client_id" client-id] ["refresh_token" token]]))
  (unless (ok? r)
    (signin/fail "kimi-code token refresh failed: " (r :status) " " (excerpt r) "; /kimi-code signs in again"))
  (token-entry r e))

(def locks "The refresh lock, made at first use." @{})

(defn fresh-entry
  "The kept entry, refreshed and kept first when it is about to expire;
  another round's refresh, landed while this one waited, is used as it is."
  []
  (unless (locks :refresh) (put locks :refresh (ev/lock)))
  (def lock (locks :refresh))
  (ev/acquire-lock lock)
  (defer (ev/release-lock lock)
    (def e (signin/entry id))
    (if (and e (expiring? e)) (signin/save id (refresh-entry e)) e)))

# --------------------------------------------------------- the credential

(defn credential
  "The key a kimi-code round sends: the sign-in's token (refreshed first when
  it is about to expire), else KIMI_API_KEY, else KIMI_CODE_API_KEY."
  [name spec]
  (if-let [e (signin/entry id)]
    (let [e (if (expiring? e) (fresh-entry) e)] (e "access_token"))
    (get (signin/env-key env-names) 1)))

(defn connected? [] (truthy? (or (signin/entry id) (signin/env-key env-names))))

# ------------------------------------------------------------ the round

(defn lowest-effort
  "The weakest rung MODEL's bundled row offers, or nil."
  [model]
  (def row (find |(= model (get $ "id")) raw-rows))
  (def efforts (filter |(provider/effort-rank $) (or (get row "efforts") [])))
  (first (sort-by provider/effort-rank efforts)))

(defn thinking-body
  "BODY as omp asks Kimi to think at EFFORT (nil for off); => whether the
  request thinks."
  [body model effort]
  (when (index-of model adaptive-models)
    (def effort (or effort (when (index-of model effort-required-models) (lowest-effort model))))
    (put body "thinking" nil)
    (put body "output_config" nil)
    (if effort
      (do (put body "thinking" @{"type" "adaptive"})
        (put body "output_config" @{"effort" (if (= "minimal" (string/ascii-lower effort)) "low" effort)})
        (put body "temperature" nil)
        (put body "top_p" nil))
      (put body "output_config" @{"effort" "low"})))
  (def thinks (truthy? (index-of (get-in body ["thinking" "type"]) ["adaptive" "enabled"])))
  (when thinks
    (put body "context_management" @{"edits" @[@{"type" "clear_thinking_20251015" "keep" "all"}]}))
  thinks)

(defn- header-of [headers name]
  (some (fn [[k v]] (when (= (string/ascii-lower k) name) v)) (pairs (or headers {}))))

(defn prepare
  "A round's request as omp sends it to Kimi: the key as a bearer, the Kimi
  fingerprint, and thinking as Kimi takes it."
  [req t]
  (def effort (let [e (t "effort")] (unless (or (nil? e) (= "off" (string/ascii-lower e))) e)))
  (var thinks false)
  (def r (signin/rebody req (fn [body] (set thinks (thinking-body body (t "model") effort)) body)))
  (def betas (filter |(not (empty? $))
                     (map string/trim (string/split "," (or (header-of (req :headers) "anthropic-beta") "")))))
  (def betas (distinct [;betas interleaved-beta ;(if thinks [keep-thinking-beta] [])]))
  (def headers (tabseq [[k v] :pairs (or (r :headers) {})
                        :unless (index-of (string/ascii-lower k) ["x-api-key" "authorization" "anthropic-beta"])]
                 k v))
  (merge-into headers
              {"Authorization" (string "Bearer " (t "key"))
               "x-app" "cli"
               "anthropic-dangerous-direct-browser-access" "true"
               "anthropic-beta" (string/join betas ",")}
              (if-let [s (t "session")] {"X-Claude-Code-Session-Id" (string s)} {})
              (client-headers))
  (merge r {:headers headers}))

# ------------------------------------------------------------ the listing

(defn listing
  "Kimi Code's listing, asked as omp's discovery asks it. => [ROWS ERROR]."
  [name spec key]
  (if (or (util/blank? key) (= key "public"))
    [nil "not signed in"]
    (let [r (signin/exchange "GET" (string (string/trimr base "/") "/models")
                             :headers {"Authorization" (string "Bearer " key)
                                       "User-Agent" "KimiCLI/1.0" "X-Msh-Platform" "kimi_cli"}
                             :seconds provider/provider-models-fetch-seconds)]
      (if (signin/ok? r) (provider/parse-listing (r :text)) [nil (string "HTTP " (r :status))]))))

(defn spec []
  @{"sdk" "anthropic" "base_url" base "models" rows
    "credential" credential "connected" connected? "prepare" prepare "listing" listing})

# ------------------------------------------------------------- sign-in

(defn start-flow
  "Ask for a device code. => the login table the poll runs on."
  []
  (def r (exchange (device-url) [["client_id" client-id]]))
  (unless (ok? r) (signin/fail "kimi-code device authorization failed: " (r :status) " " (excerpt r)))
  (def j (or (r :json) {}))
  (def text |(let [v (get j $)] (when (and (string? v) (not (empty? v))) v)))
  (unless (and (dictionary? j) (text "user_code") (text "device_code") (text "verification_uri"))
    (signin/fail "kimi-code device authorization response missing required fields"))
  (def interval (j "interval"))
  (def expires (j "expires_in"))
  @{:user-code (text "user_code") :url (or (text "verification_uri_complete") (text "verification_uri"))
    :device-code (text "device_code")
    # RFC 8628's five seconds when the answer names none, never under one
    :interval (max 1 (math/floor (if (number? interval) interval 5)))
    :deadline (when (number? expires) (+ (signin/now) expires))
    :waits @[]})

(defn poll-once
  "Ask the token endpoint once: [:complete R], [:pending], [:slow-down] or [:failed WHY]."
  [l]
  (def r (exchange (token-url) [["grant_type" "urn:ietf:params:oauth:grant-type:device_code"]
                                ["client_id" client-id] ["device_code" (l :device-code)]]))
  (def j (r :json))
  (def err (when (dictionary? j) (j "error")))
  (cond (and (ok? r) (nil? err)) [:complete r]
        (= err "authorization_pending") [:pending]
        (= err "slow_down") [:slow-down]
        (= err "expired_token") [:failed "kimi-code device code expired; restart the login"]
        (= err "access_denied") [:failed "kimi-code device authorization was denied"]
        [:failed (string "kimi-code device token request failed: " (r :status)
                         (let [d (or (when (dictionary? j) (let [x (j "error_description")] (when (string? x) x)))
                                     (when (string? err) err))]
                           (if d (string " " d) "")))]))

(defn- pause [l seconds]
  (array/push (l :waits) seconds)
  (def until (+ (os/clock :monotonic) (* seconds (endpoints :poll-scale))))
  (while (and (not (l :cancelled)) (< (os/clock :monotonic) until))
    (ev/sleep (min 0.2 (max 0 (- until (os/clock :monotonic)))))))

(defn poll-flow
  "Poll until the grant completes: the oauth_tokens entry, or nil when
  cancelled. omp's poller: slow_down adds five seconds to the interval."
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
        :complete (set result (token-entry v))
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
    (when-let [e (poll-flow l)]
      (signin/save id e)
      (notice (string "Kimi Code: signed in" (if-let [a (e "account_id")] (string " as " a) "")) :key id))
    ([e]
      (unless (l :cancelled)
        (notice (string "Kimi Code: sign-in failed: " (signin/failure-text e)) :level :warning :key id)))))

(defn login
  "Start the device flow and answer what to do; the poll runs in the background."
  []
  (signin/cancel id)
  (def l (start-flow))
  (signin/run-login id finish-flow l)
  (string "Kimi Code sign-in: open " (l :url) "\nEnter code: " (l :user-code)
          "\nWaiting in the background; the outcome comes as a notice."))

# ------------------------------------------------------------ the command

(defn status-text []
  (def l (signin/waiting id))
  (def e (signin/entry id))
  (cond
    l (string "Kimi Code: waiting for the code " (l :user-code) " at " (l :url))
    e (let [left (- (or (e "expires_at") 0) (signin/now))]
        (string "Kimi Code: signed in" (if-let [a (e "account_id")] (string " as " a) "")
                "; the token " (if (pos? left)
                                 (string "expires in " (math/ceil (/ left 60)) " min")
                                 "expired, and is refreshed at the next round")))
    "Kimi Code: not signed in; /kimi-code starts the sign-in"))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (notice nil :key id)
  "Kimi Code: signed out")

(defn panel [summary]
  (signin/panel "Kimi Code" summary
                [["Sign in" "/kimi-code login" "with a device code, at Kimi"]
                 ["Sign out" "/kimi-code logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/kimi-code typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (login)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "kimi-code")
      "status" (status-text)
      "" (let [t (status-text)] [t (panel t)])
      [(verbs/no-choice-text "kimi-code" verb ["login" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "kimi-code: " (signin/failure-text e)))))

(define-cell kimi-code
  :section ["kimi-code"]
  :command ["kimi-code" command "Sign in to Kimi Code with a device code"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "kimi-code.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (notice nil :key id))))
