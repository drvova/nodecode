# wire.janet -- openai-codex-device: what the Codex backend is (its
# address, its models, its wire), and the kept sign-in and its refresh.
# The same wire the openai-codex cell carries, carried again here so this
# cell serves the sign-in it makes on its own.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-openai-codex-device in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# openai-codex-device sign-in and the openai-codex provider (see NOTICE).
#
# A ChatGPT Plus/Pro subscription is served at
# https://chatgpt.com/backend-api/codex/responses, not at the OpenAI API.
# The wire is the Responses API's, with the differences omp's codex
# transport makes and codex-rs makes before it:
#
#   - the bearer is the sign-in's access token, refreshed before a round
#     when it expires within a minute, and the ChatGPT workspace it draws
#     on rides as chatgpt-account-id (a region-pinned workspace's residency
#     as x-openai-internal-codex-residency)
#   - every request names its client: originator, version (the Codex CLI
#     release the backend gates models on), OpenAI-Beta, a routing hint
#   - every request carries the conversation's identity: session, thread,
#     window and turn, as headers and as client_metadata
#   - the backend refuses an output cap and every sampling control, and
#     keeps nothing (store false), so an input item never names an item id;
#     encrypted reasoning is always asked for
#   - the stream may end on response.done, and a response.failed is a
#     failure, not a finish
#   - the sticky-routing token (x-codex-turn-state) and the models etag
#     the backend answers with ride on the turn's next request
#
# The round rides a dialect of this cell's own, openai-codex-device-responses:
# the core's Responses request, shaped by the spec's "prepare", read by the
# core's Responses folder after response.done and response.failed are
# translated, and sent by the dialect's :send so the response's headers
# are read.

(def id "The provider id, and the key the sign-in is kept under (oauth_tokens.openai-codex)." "openai-codex")
(def login-id "The key this cell's sign-in in progress runs under." "openai-codex-device")
(def cell-mark "What this cell's provider spec is marked with." "openai-codex-device")
(def dialect-name "The dialect this cell's rounds ride." "openai-codex-device-responses")
(def notice-key "The key this cell's notices stand under." "openai-codex-device")

(def endpoints
  "Where OpenAI is reached (a test points these at a stand-in)."
  @{:token "https://auth.openai.com/oauth/token"
    # where a device sign-in asks for its user code
    :usercode "https://auth.openai.com/api/accounts/deviceauth/usercode"
    # where it asks whether its code was entered
    :poll "https://auth.openai.com/api/accounts/deviceauth/token"
    # where the operator types the user code
    :device-page "https://auth.openai.com/codex/device"
    # the redirect the device grant's authorization code was issued for
    :device-redirect "https://auth.openai.com/deviceauth/callback"
    # seconds added to the interval OpenAI names (omp's DEVICE_POLL_SAFETY_MARGIN_MS)
    :poll-margin 3
    # the cap on the first wait, and how many polls before giving up
    :first-poll-cap 5
    :max-polls 120
    # when set, the seconds between two polls whatever OpenAI names (a test's)
    :poll-seconds nil})

(def default-base "Where the Codex backend is served: the base omp names." "https://chatgpt.com/backend-api")

(def settings
  "The section as the cell started with it."
  @{:base default-base :originator "codex_cli_rs"})

(def env-names "Where a Codex access token is read from when no sign-in is kept (omp's variable)."
  ["OPENAI_CODEX_OAUTH_TOKEN"])
(def client-version "The Codex CLI release this client says it is (omp's CODEX_CLIENT_VERSION)." "0.159.0")
(def auth-claim "https://api.openai.com/auth")
(def profile-claim "https://api.openai.com/profile")
(def image-models "Rows omp bundles as image models: never offered for a turn." ["gpt-image-2"])
(def refresh-margin "A token expiring within this many seconds is refreshed before it is sent." 60)
(def token-seconds "How long one exchange with the token endpoint may take." 15)

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def bundled "omp's bundled openai-codex rows, as models.json holds them."
  (let [d (try (json/decode (slurp (util/path-join cell-dir "models.json"))) ([_] nil))]
    (if (indexed? d) d @[])))

(defn bundled-row [model] (find |(and (dictionary? $) (= model ($ "id"))) bundled))

(defn model-entries
  "RAW rows (models.json's shape) as the provider's models[]: image models
  left out, each riding this cell's dialect."
  [raw]
  (seq [r :in raw :when (and (dictionary? r) (string? (r "id")) (not (index-of (r "id") image-models)))]
    (def row (signin/model-row r {"openai-codex-responses" dialect-name}))
    (put row "sdk" dialect-name)
    row))

(defn codex-base
  "The base the dialect appends /responses to, out of BASE: the backend's
  root, its /codex, or the whole /codex/responses (omp's
  resolveCodexResponsesUrl)."
  [base]
  (def b (string/trimr (if (util/blank? base) default-base base) "/"))
  (cond (string/has-suffix? "/codex/responses" b) (string/slice b 0 (- (length b) (length "/responses")))
        (string/has-suffix? "/codex" b) b
        (string b "/codex")))

# ------------------------------------------------------ the token's claims

(defn jwt-claims
  "The payload of the JWT TOKEN, unverified, or nil for anything else."
  [token]
  (when (and (string? token) (= 3 (length (string/split "." token))))
    (signin/jwt-claims token)))

(defn- text-at [x & path]
  (def v (get-in x path))
  (when (and (string? v) (not (util/blank? v))) v))

(defn token-profile
  "[ACCOUNT-ID EMAIL PLAN] the ACCESS token's claims name, else the
  ID-TOKEN's (omp's getTokenProfile)."
  [access &opt id-token]
  (def a (jwt-claims access))
  (def i (jwt-claims id-token))
  (defn claim [ns k] (or (text-at a ns k) (text-at i ns k)))
  [(claim auth-claim "chatgpt_account_id")
   (when-let [e (claim profile-claim "email")] (string/ascii-lower (string/trim e)))
   (when-let [p (claim auth-claim "chatgpt_plan_type")] (string/ascii-lower (string/trim p)))])

(defn token-residency
  "The data residency a region-pinned workspace's ACCESS token names, or nil."
  [access]
  (def c (jwt-claims access))
  (some |(when-let [v (text-at c auth-claim $)] (string/trim v))
        ["chatgpt_data_residency" "chatgpt_compute_residency"]))

(defn token-expiry "The epoch second ACCESS's exp claim names, or nil." [access]
  (def exp (get (jwt-claims access) "exp"))
  (when (number? exp) (math/floor exp)))

# ------------------------------------------------------------- the store

(defn stored-entry
  "The kept sign-in (oauth_tokens.openai-codex), or nil when it holds no
  access token."
  []
  (def e (signin/entry id))
  (when (and e (string? (e "access_token")) (not (util/blank? (e "access_token")))) e))

(defn describe-failure
  "omp's formatOpenAICodexTokenEndpointError: R's status and what its body says."
  [r]
  (def j (r :json))
  (def reason (or (text-at j "error") (text-at j "error" "code")))
  (def description (or (text-at j "error_description") (text-at j "error" "message")))
  (def text (string/trim (or (r :text) "")))
  (cond (and reason description (not= reason description)) (string (r :status) " " reason ": " description)
        (or reason description) (string (r :status) " " (or reason description))
        (not (empty? text)) (string (r :status) " " (string/slice text 0 (min 300 (length text))))
        (string (r :status))))

(defn token-entry
  "The kept entry the token answer J makes, over PREVIOUS's fields. A LOGIN
  answer must carry a refresh token and say whose account it is."
  [j previous &opt login]
  (def access (text-at j "access_token"))
  (def refresh (or (text-at j "refresh_token") (text-at previous "refresh_token")))
  (def expires-in (let [v (get j "expires_in")] (when (number? v) v)))
  (when-let [missing (cond (nil? access) "access_token"
                           (and login (nil? refresh)) "refresh_token"
                           (nil? expires-in) "expires_in")]
    (signin/fail "the token response is missing " missing))
  (def id-token (text-at j "id_token"))
  (def [account email plan] (token-profile access id-token))
  (when (and login (nil? account) (nil? email))
    (signin/fail "the token names no ChatGPT account"))
  (def e (table ;(kvs (or previous {}))))
  (put e "provider" id)
  (put e "access_token" access)
  (put e "refresh_token" (or refresh ""))
  (put e "expires_at" (+ (signin/now) (math/floor expires-in)))
  (when id-token (put e "id_token" id-token))
  (when-let [a (or account (text-at previous "account_id"))] (put e "account_id" a))
  (when-let [m (or email (text-at previous "email"))] (put e "email" m))
  # the workspace and the plan are fixed at sign-in; a refresh keeps them
  (when login
    (when account (put e "org_id" account))
    (when plan (put e "org_name" plan)))
  (unless (text-at e "installation_id") (put e "installation_id" (signin/uuid)))
  e)

(def client-id "The Codex CLI's public OAuth client." "app_EMoamEEZ73f0CkXaXp7hrann")

(defn exchange-code
  "The entry the authorization CODE buys, sent with the PKCE VERIFIER and the
  REDIRECT it was issued for."
  [code verifier redirect &opt previous]
  (def r (signin/exchange "POST" (endpoints :token) :seconds token-seconds
                          :form [["grant_type" "authorization_code"] ["client_id" client-id]
                                 ["code" code] ["code_verifier" verifier] ["redirect_uri" redirect]]))
  (unless (signin/ok? r) (signin/fail "token exchange failed: " (describe-failure r)))
  (token-entry (r :json) previous true))

(defn refresh-entry
  "ENTRY with a fresh access token, bought with its refresh token."
  [entry]
  (def refresh (text-at entry "refresh_token"))
  (unless refresh (signin/fail "the saved sign-in has no refresh token; sign in again from /openai-codex-device"))
  (def r (signin/exchange "POST" (endpoints :token) :seconds token-seconds
                          :form [["grant_type" "refresh_token"] ["client_id" client-id] ["refresh_token" refresh]]))
  (unless (signin/ok? r) (signin/fail "token refresh failed: " (describe-failure r)))
  (token-entry (r :json) entry))

(defn entry-expiry
  "The epoch second ENTRY's access token expires: its expires_at, else the
  token's exp claim, else nil."
  [entry]
  (def at (get entry "expires_at"))
  (if (number? at) (math/floor at) (token-expiry (get entry "access_token"))))

(defn due? "Whether ENTRY's token expires within refresh-margin seconds." [entry]
  (when-let [x (entry-expiry entry)] (< (- x (signin/now)) refresh-margin)))

(var- store-lock-cell nil)
(defn- store-lock [] (or store-lock-cell (set store-lock-cell (ev/lock))))

(defn fresh-entry
  "ENTRY, refreshed and kept when it is due; another round's refresh is
  taken rather than repeated. A refresh that fails keeps a token that has
  not expired yet, and fails the round once it has."
  [entry]
  (ev/with-lock (store-lock)
    (def current (or (stored-entry) entry))
    (if (not (due? current))
      current
      (try (signin/save id (refresh-entry current))
        ([e]
          (if (> (or (entry-expiry current) 0) (signin/now))
            current
            (signin/fail "openai-codex-device: " (signin/failure-text e) "; sign in again from /openai-codex-device")))))))

# ------------------------------------------------------------- the key

(defn credential
  "The token a round starts from: the kept sign-in's (prepare refreshes it
  when due), else OPENAI_CODEX_OAUTH_TOKEN; nil when neither, which a probe
  reads as no credential and prepare refuses."
  [name spec]
  (or (when-let [e (stored-entry)] (e "access_token"))
      (get (signin/env-key env-names) 1)))

(defn connected? [] (truthy? (or (stored-entry) (signin/env-key env-names))))

# ------------------------------------------------------------ the account

(defn- account-headers
  "The headers KEY's account and residency ride as (ENTRY's account when the
  key is that entry's token)."
  [key entry]
  (def account (or (get (token-profile key) 0) (when entry (text-at entry "account_id"))))
  (def residency (token-residency key))
  (merge (if account {"chatgpt-account-id" account} {})
         (if residency {"x-openai-internal-codex-residency" residency} {})))

(defn resolve-key
  "[KEY ENTRY] for a request made with the core's KEY: the kept sign-in's
  token, refreshed when due, when KEY is that sign-in's; else KEY as it is."
  [key]
  (def e (stored-entry))
  (if (and e (= key (e "access_token")))
    (let [f (fresh-entry e)] [(f "access_token") f])
    [key nil]))

# ------------------------------------------------------ a round's identity
# codex-rs names every request's place in a conversation: the session, a
# thread and a window that live as long as the session does here, and a
# turn that starts with each operator turn. Kept per session, in this process.

(def threads "Session id -> its identity; \"\" for rounds outside any session." @{})
(def installation "The installation id a sign-in that saved none is sent under: this process's." (signin/uuid))

(defn- running-turn-id [session]
  (when session (try (when-let [t (turn/running-turn session)] (t :id)) ([_] nil))))

(defn round-thread
  "The identity of a round of SESSION; a new Codex turn opened when the
  session's Nodecode turn moved."
  [session]
  (def k (or session ""))
  (def th (or (threads k)
              (do (when (> (length threads) 1024) (table/clear threads))
                (put threads k @{:session (or session (signin/uuid)) :id (signin/uuid) :window (signin/uuid)})
                (threads k))))
  (def turn-key (running-turn-id session))
  (unless (and (= turn-key (th :turn-key)) (th :turn))
    (put th :turn-key turn-key)
    (put th :turn (signin/uuid))
    (put th :started (* 1000 (signin/now)))
    (put th :turn-state nil))
  th)

(defn turn-metadata
  "x-codex-turn-metadata: the round's identity as JSON text (request_kind turn)."
  [th install]
  (json/encode @{"installation_id" install "session_id" (th :session) "thread_id" (th :id)
                 "turn_id" (th :turn) "window_id" (th :window) "request_kind" "turn"
                 "turn_started_at_unix_ms" (th :started)}))

(defn client-metadata [th install metadata]
  @{"x-codex-installation-id" install "session_id" (th :session) "thread_id" (th :id)
    "x-codex-window-id" (th :window) "turn_id" (th :turn) "x-codex-turn-metadata" metadata})

# ----------------------------------------------------------- the request

(defn strip-id
  "ITEM without its item id (omp's filterInput: the backend stores nothing,
  so an id refers to nothing); a computer call keeps its id."
  [item]
  (if (and (dictionary? item) (not (nil? (get item "id"))) (not= "computer_call" (get item "type")))
    (let [c (table ;(kvs item))] (put c "id" nil) c)
    item))

(defn shape-body
  "BODY, the core's Responses request, as the Codex backend takes it
  (omp's transformRequestBody)."
  [body t th install]
  # the backend refuses a caller's output cap and every sampling control
  (each k ["max_output_tokens" "max_completion_tokens" "temperature" "top_p"] (put body k nil))
  # an effort turned off is said, not left to the backend's default
  (when (index-of (string/ascii-lower (string (or (t "effort") ""))) ["off" "none"])
    (put body "reasoning" @{"effort" "none"}))
  (def metadata (turn-metadata th install))
  (put body "store" false)
  (put body "stream" true)
  (put body "include" @["reasoning.encrypted_content"])
  (put body "input" (map strip-id (let [x (body "input")] (if (indexed? x) x []))))
  (put body "client_metadata" (client-metadata th install metadata))
  [body metadata])

(defn prepare
  "A round's request as the Codex backend takes it: the bearer refreshed
  when due, the account, the client and the conversation's identity as
  headers, the body shaped (shape-body)."
  [req t]
  (def key0 (t "key"))
  (when (or (util/blank? key0) (= key0 "public"))
    (signin/fail "openai-codex: not signed in; sign in from /openai-codex-device"))
  (def [key entry] (resolve-key key0))
  (when (table? t) (put t "key" key))
  (def model (t "model"))
  (def session (t "session"))
  (def th (round-thread session))
  (def install (or (when entry (text-at entry "installation_id")) installation))
  (var metadata nil)
  (def shaped (signin/rebody req (fn [body] (set metadata ((shape-body body t th install) 1)) body)))
  (signin/with-headers
    shaped
    (merge {"authorization" (string "Bearer " key)}
           (account-headers key entry)
           {"OpenAI-Beta" "responses=experimental"
            "originator" (settings :originator)
            "version" client-version
            "x-codex-routing-hint" (string "model=" model)
            "accept" "text/event-stream"}
           (if session {"session_id" session "conversation_id" session "x-client-request-id" session} {})
           {"session-id" (th :session) "thread-id" (th :id) "x-codex-window-id" (th :window)
            "x-codex-turn-metadata" metadata}
           (if (th :turn-state) {"x-codex-turn-state" (th :turn-state)} {})
           (if (th :models-etag) {"x-models-etag" (th :models-etag)} {}))))

# ------------------------------------------------------------ the stream

(defn note-turn-state [session state]
  (when (and (string? state) (not (empty? state)))
    (def th (round-thread session))
    # the first token a turn is given stays
    (unless (th :turn-state) (put th :turn-state state))))

(defn note-response
  "What a Codex round's response HEADERS tell the next request of its turn
  (omp's updateCodexSessionMetadataFromHeaders)."
  [session headers]
  (note-turn-state session (get headers "x-codex-turn-state"))
  (when-let [etag (get headers "x-models-etag")]
    (put (round-thread session) :models-etag etag)))

(defn failure-text
  "What a response.failed frame D says: its error's words and code."
  [d]
  (def f (let [x (or (get-in d ["response" "error"]) (get d "error"))] (if (dictionary? x) x {})))
  (def code (or (text-at f "code") (text-at f "type")))
  (def message (or (text-at f "message") (text-at d "response" "message") ""))
  (string "Codex response failed: " (if (empty? message) "no reason given" message)
          (if code (string " (code=" code ")") "")))

(defn codex-folder
  "The core's Responses folder, handed the Codex stream: response.done ends
  a response as response.completed does; response.failed fails it."
  [on-delta]
  (def f (provider/responses-folder on-delta))
  {:on-event
   (fn [e]
     (def data (or (e :data) ""))
     (def d (when (or (string/find "response.done" data) (string/find "response.failed" data))
              (try (json/decode data) ([_] nil))))
     (case (when (dictionary? d) (d "type"))
       "response.done"
       ((f :on-event) (merge e {:data (json/encode (merge d {"type" "response.completed"
                                                             "response" (or (d "response") @{})}))}))
       "response.failed"
       (error {:provider-error (failure-text d) :retryable false})
       ((f :on-event) e)))
   :result (f :result)})

(defn codex-send
  "The dialect's wire: the request over HTTPS and SSE, its response headers
  and response.metadata frames read for the turn's next request."
  [req t on-event session]
  (def session (or session (t "session")))
  (def resp (http/stream-sse req (fn [e]
                                   (def data (or (e :data) ""))
                                   (when (string/find "response.metadata" data)
                                     (when-let [d (try (json/decode data) ([_] nil))]
                                       (when (= "response.metadata" (get d "type"))
                                         (note-turn-state session (or (get-in d ["headers" "x-codex-turn-state"])
                                                                      (get-in d ["headers" "X-Codex-Turn-State"]))))))
                                   (on-event e))))
  (note-response session (or (resp :headers) {}))
  resp)

(def dialect {:request provider/responses-request :folder codex-folder :send codex-send})
