# wire.janet -- openai-codex: what the Codex backend is (its address, its
# models, its wire), the kept sign-in and its refresh, and the account's
# own model catalogue.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-openai-codex in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# openai-codex provider (see NOTICE).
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
# The round rides a dialect of this cell's own, openai-codex-responses:
# the core's Responses request, shaped by the spec's "prepare", read by the
# core's Responses folder after response.done and response.failed are
# translated, and sent by the dialect's :send so the response's headers
# are read.

(def id "The provider id, and the key the sign-in is kept under (oauth_tokens.openai-codex)." "openai-codex")
(def cell-mark "What this cell's provider spec is marked with." "openai-codex")
(def dialect-name "The dialect this cell's rounds ride." "openai-codex-responses")
(def notice-key "The key this cell's notices stand under." "openai-codex")

(def endpoints
  "Where OpenAI is reached (a test points these at a stand-in)."
  @{:authorize "https://auth.openai.com/oauth/authorize"
    :token "https://auth.openai.com/oauth/token"
    # the only base a model listing is asked of, with the account's bearer
    :listing "https://chatgpt.com/backend-api/codex"
    # OpenAI's one allowlisted redirect for this client; 0 binds a free port
    :callback-port 1455
    # where the callback listens
    :callback-host "127.0.0.1"})

(def default-base "Where the Codex backend is served: the base omp names." "https://chatgpt.com/backend-api")

(def settings
  "The section as the cell started with it."
  @{:base default-base :originator "codex_cli_rs" :client-version ""})

(def env-names "Where a Codex access token is read from when no sign-in is kept (omp's variable)."
  ["OPENAI_CODEX_OAUTH_TOKEN"])
(def client-version "The Codex CLI release this client says it is (omp's CODEX_CLIENT_VERSION)." "0.159.0")
(def listing-client-version "The release a listing asks as when the section names none." "99.0.0")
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
  (unless refresh (signin/fail "the saved sign-in has no refresh token; sign in again from /openai-codex"))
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
            (signin/fail "openai-codex: " (signin/failure-text e) "; sign in again from /openai-codex")))))))

# ------------------------------------------------------------- the key

(defn credential
  "The token a round starts from: the kept sign-in's (prepare refreshes it
  when due), else OPENAI_CODEX_OAUTH_TOKEN; nil when neither, which a probe
  reads as no credential and prepare refuses."
  [name spec]
  (or (when-let [e (stored-entry)] (e "access_token"))
      (get (signin/env-key env-names) 1)))

(defn connected? [] (truthy? (or (stored-entry) (signin/env-key env-names))))

# ------------------------------------------------- the account's catalogue
# GET <codex base>/models?client_version=V answers the models the signed-in
# account is served; models.json is the fallback until it answers. One
# snapshot per provider id, under a digest of the account it was asked as.

(def catalogue
  "@{:snapshots @{provider snapshot} :errors @{provider why} :scopes @{provider digest}
  :bootstraps @{provider when}}."
  @{:snapshots @{} :errors @{} :scopes @{} :bootstraps @{}})

(defn- sha256-hex [text] (util/hex (sys/sha256 text)))

(defn version-parts [text]
  (when (and (string? text) (peg/match ~(* (between 1 6 (range "09")) (between 0 3 (* "." (between 1 6 (range "09")))) -1) text))
    (map scan-number (string/split "." text))))

(defn version<
  "Whether release A is older than release B; false when either is none."
  [a b]
  (def x (version-parts a))
  (def y (version-parts b))
  (when (and x y)
    (var answer false)
    (var decided false)
    (for i 0 (max (length x) (length y))
      (unless decided
        (def p (get x i 0))
        (def q (get y i 0))
        (cond (< p q) (do (set answer true) (set decided true))
              (> p q) (set decided true))))
    answer))

(defn listing-version []
  (def v (settings :client-version))
  (if (version-parts v) v listing-client-version))

(defn listed-row? [row]
  (and (= "list" (get row "visibility")) (not (index-of (get row "id") image-models))))

(defn current-snapshot [provider]
  (def s (get-in catalogue [:snapshots provider]))
  (when (and s (= (s :version) (listing-version))) s))

(var spec-table "The provider spec this cell registered, or nil." nil)

(defn- offered-models
  "The models the provider offers: the account's listed rows once it
  answered, else the bundled ones."
  []
  (if-let [s (current-snapshot id)]
    (model-entries (filter listed-row? (s :rows)))
    (model-entries bundled)))

(defn- republish []
  (when spec-table (put spec-table "models" (offered-models))))

(defn forget-catalogue
  "Drop PROVIDER's catalogue and the host's cached listing of it."
  [provider]
  (def dropped (get-in catalogue [:snapshots provider]))
  (each k [:snapshots :scopes :errors :bootstraps] (put-in catalogue [k provider] nil))
  (republish)
  (when dropped (try (provider/drop-provider-models [provider]) ([_] nil))))

(defn clear-catalogue []
  (each k [:snapshots :scopes :errors :bootstraps] (put catalogue k @{}))
  (republish))

(defn note-account
  "The digest of PROVIDER's account SCOPE; a snapshot of another account is
  dropped. => [DIGEST OWNER], OWNER the generation an answer must still match."
  [provider scope]
  (def digest (sha256-hex (string provider "|" scope)))
  (def known (get-in catalogue [:scopes provider]))
  (def owner (if (and known (= (known 0) digest)) known (let [o @[digest]] (put-in catalogue [:scopes provider] o) o)))
  (def s (get-in catalogue [:snapshots provider]))
  (when (and s (not= (s :scope) digest))
    (put-in catalogue [:snapshots provider] nil)
    (put-in catalogue [:errors provider] nil)
    (put-in catalogue [:bootstraps provider] nil)
    (republish)
    (try (provider/drop-provider-models [provider]) ([_] nil)))
  [digest owner])

(defn live-row
  "One row of the backend's answer in models.json's shape, or nil when it
  names no model. What the backend does not say (the output cap, a price)
  is the bundled row's."
  [model]
  (def mid (text-at model "slug"))
  (when (and mid (< (length mid) 200) (all |(and (>= $ 33) (not= $ 127)) mid))
    (def b (bundled-row mid))
    (def efforts (seq [l :in (let [x (get model "supported_reasoning_levels")] (if (indexed? x) x []))
                       :let [e (text-at l "effort")] :when e] e))
    (def inputs (filter string? (let [x (get model "input_modalities")] (if (indexed? x) x []))))
    (def row @{"id" mid "name" (or (text-at model "display_name") mid)
               "efforts" efforts "input" (if (empty? inputs) @["text"] inputs)
               "visibility" (or (text-at model "visibility") "none")})
    (when-let [c (get model "context_window")] (when (number? c) (put row "context" (math/floor c))))
    (when-let [o (get b "output")] (put row "output" o))
    (unless (empty? efforts) (put row "reasoning" true))
    (when-let [c (get b "cost")] (put row "cost" c))
    (when-let [m (text-at model "minimal_client_version")] (when (version-parts m) (put row "min_version" m)))
    row))

(defn parse-catalogue
  "The rows of the answer TEXT, or nil when it is no catalogue."
  [text]
  (def answer (try (json/decode text) ([_] nil)))
  (def models (when (dictionary? answer) (get answer "models")))
  (def rows @[])
  (def seen @{})
  (each m (if (indexed? models) models [])
    (when-let [r (when (dictionary? m) (live-row m))]
      (unless (seen (r "id")) (put seen (r "id") true) (array/push rows r))))
  (when (some listed-row? rows) rows))

(defn listing-rows [s]
  (seq [r :in (s :rows) :when (listed-row? r)]
    (def out @{"id" (r "id") "display" (r "name") "kind" "chat"})
    (when (r "context") (put out "context_window" (r "context")))
    out))

(defn- listing-failed [provider reason]
  (put-in catalogue [:errors provider] reason)
  [nil reason])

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

(defn ask-catalogue
  "[ROWS ERROR]: the models PROVIDER's account is served, asked of the Codex
  backend with KEY's account. Only ever at endpoints' :listing."
  [provider base key]
  (if (not= (string/trimr (or base "") "/") (endpoints :listing))
    [nil "openai-codex: a model listing is asked only of the Codex backend its sign-in is served at"]
    (let [[k entry] (try (resolve-key key) ([_] [nil nil]))]
      (cond
        (nil? k) (listing-failed provider "openai-codex: no usable sign-in for listing")
        (= k "public") (listing-failed provider "openai-codex: not signed in")
        (let [scope (or (get (token-profile k) 0) (when entry (text-at entry "account_id")) (sha256-hex k))
              [digest owner] (note-account provider scope)
              version (listing-version)
              r (try (http/request {:method "GET"
                                    :url (string (endpoints :listing) "/models?client_version=" version)
                                    :headers (merge {"authorization" (string "Bearer " k)}
                                                    (account-headers k entry)
                                                    {"originator" (settings :originator) "version" version
                                                     "accept" "application/json"})
                                    :timeout provider/provider-models-fetch-seconds})
                  ([_] nil))]
          (cond
            (nil? r) (listing-failed provider "Codex listing unavailable")
            (not= 200 (r :status)) (listing-failed provider (string "HTTP " (r :status)))
            (let [rows (parse-catalogue (r :body))]
              (cond
                (nil? rows) (listing-failed provider (string "the Codex backend listed no model for client_version " version))
                (not= owner (get-in catalogue [:scopes provider]))
                [nil "openai-codex: the account changed while its models were listed"]
                (let [s @{:scope digest :version version :fetched-at (os/time) :rows rows}]
                  (put-in catalogue [:snapshots provider] s)
                  (put-in catalogue [:errors provider] nil)
                  (republish)
                  [(listing-rows s) nil])))))))))

(defn listing
  "The spec's \"listing\": the signed-in account's own models; never raises."
  [name spec key]
  (try (ask-catalogue name (spec "base_url") key)
    ([e] (listing-failed name (string "openai-codex: the model listing failed (" (signin/failure-text e) ")")))))

(defn catalogue-model [provider model]
  (when-let [s (current-snapshot provider)]
    (find |(= model ($ "id")) (s :rows))))

(defn round-version
  "The release a round on MODEL says it is: the one this client was ported
  from, or the newer one the catalogue says the model needs."
  [provider model]
  (def minimum (get (catalogue-model provider model) "min_version"))
  (if (version< client-version minimum) minimum client-version))

(defn ensure-catalogue
  "Before a round on a model neither the catalogue nor the bundled rows know:
  ask the catalogue, at most once a minute."
  [provider model key]
  (when (and (string? model) (nil? (catalogue-model provider model)) (nil? (bundled-row model)))
    (def asked (get-in catalogue [:bootstraps provider]))
    (when (or (nil? asked) (> (- (os/time) asked) 60))
      (put-in catalogue [:bootstraps provider] (os/time))
      (try (ask-catalogue provider (when spec-table (spec-table "base_url")) key) ([_] nil)))))

(defn note-models-etag
  "A round of PROVIDER answered with the models ETAG: one that differs from
  the last seen drops the host's listing, so its next open asks again."
  [provider etag]
  (when-let [s (get-in catalogue [:snapshots provider])]
    (def moved (and (s :round-etag) (not= etag (s :round-etag))))
    (put s :round-etag etag)
    (when moved (try (provider/drop-provider-models [provider]) ([_] nil)))))

(defn catalogue-status
  "What /openai-codex status says of the catalogue."
  []
  (def lines @[])
  (def now (os/time))
  (eachp [p s] (catalogue :snapshots)
    (def n (count listed-row? (s :rows)))
    (def mins (math/floor (/ (- now (s :fetched-at)) 60)))
    (array/push lines (string "catalogue " p ": the account's own listing, " n " model" (if (= n 1) "" "s")
                              ", asked " mins " minute" (if (= mins 1) "" "s") " ago as client " (s :version)
                              (if-let [e (get-in catalogue [:errors p])] (string "; the last refresh failed: " e) ""))))
  (eachp [p reason] (catalogue :errors)
    (unless (get-in catalogue [:snapshots p])
      (array/push lines (string "catalogue " p ": the bundled fallback, not the account's listing: " reason))))
  (if (empty? lines)
    "catalogue: the bundled fallback; the account's own listing is asked when /models opens"
    (string/join (sort lines) "\n")))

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
    (signin/fail "openai-codex: not signed in; sign in from /openai-codex"))
  (def [key entry] (resolve-key key0))
  (when (table? t) (put t "key" key))
  (def model (t "model"))
  (def session (t "session"))
  (ensure-catalogue id model key)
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
            "version" (round-version id model)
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
    (put (round-thread session) :models-etag etag)
    (note-models-etag id etag)))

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
