# wire.janet -- xai-oauth: what xAI Grok OAuth is (its address, its models,
# its Grok dialect of the Responses wire), and the kept sign-in, its token
# endpoint and its refresh.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-xai-oauth in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# xai-oauth provider, whose sign-in oh-my-pi adapted from
# NousResearch/hermes-agent (see NOTICE).
#
# A SuperGrok or X Premium+ subscription signs in to xAI with a device code
# and spends the access token as a bearer on the paid Responses API at
# https://api.x.ai/v1, the same wire an xAI API key rides. What sets the
# Grok dialect apart from OpenAI's:
#
#   - reasoning.effort is refused (HTTP 400) by the models that reason on
#     their own (grok-build, the -reasoning SKUs), so it is left out there;
#     elsewhere minimal is low, and xhigh and max are high except on the
#     SKUs that take xhigh
#   - reasoning.summary is refused, so it is never sent
#   - encrypted reasoning is asked for on every reasoning model, so the
#     next round can replay it
#   - a tool schema whose root is a union of bare required-key fragments
#     is refused, so that union is dropped (its object stays)
#   - the conversation rides the x-grok-conv-id header, which is what
#     xAI's prompt cache routes on
#
# The token endpoint is not fixed: it is read from xAI's OIDC discovery
# document at every login and every refresh, and refused unless it is https
# on x.ai or a subdomain of it, since every refresh token is sent there.

(def id "The provider id, and the key the sign-in is kept under (oauth_tokens.xai-oauth)." "xai-oauth")
(def notice-key "The key this cell's notices stand under." "xai-oauth")

(def default-base "Where xAI is served: the base the Responses wire appends /responses to." "https://api.x.ai/v1")

(defn xai-host?
  "Whether URL is https on x.ai or a subdomain of it."
  [url]
  (def u (try (http/parse-url (or url "")) ([_] nil)))
  (def scheme-ok (string/has-prefix? "https://" (string/ascii-lower (or url ""))))
  (def host (string/ascii-lower (or (get u :host) "")))
  (and scheme-ok (or (= host "x.ai") (string/has-suffix? ".x.ai" host))))

(def endpoints
  "Where xAI is reached (a test points these at a stand-in)."
  @{:device "https://auth.x.ai/oauth2/device/code"
    :discovery "https://auth.x.ai/.well-known/openid-configuration"
    :userinfo "https://auth.x.ai/oauth2/userinfo"
    # the check a token endpoint and the image base must pass before a
    # token is sent there: https on x.ai
    :trusted? xai-host?
    # when set, the seconds between two polls whatever xAI names (a test's)
    :poll-seconds nil})

(def settings
  "The section as the cell started with it."
  @{:base default-base :media-root "." :image-model "grok-imagine-image"})

(def env-names "Where an xAI OAuth token is read from: omp's dedicated mode, never XAI_API_KEY." ["XAI_OAUTH_TOKEN"])
(def session-header "The header xAI's prompt cache routes a conversation by." "x-grok-conv-id")
(def client-id "The Grok CLI's public OAuth client." "b1a00492-073a-47ea-816f-4c329264a828")
(def scopes "The scopes the device code is asked for." "openid profile email offline_access grok-cli:access api:access")
(def exchange-seconds "Seconds one sign-in exchange may take." 30)
(def discovery-seconds "Seconds the discovery document and the userinfo answer may take." 15)
(def refresh-margin "A token that expires within this many seconds is refreshed before use." 60)
(def xhigh-prefixes "The model families that take xhigh as it is; the others hear it as high."
  ["grok-4.6" "grok-4.7" "grok-4.20-multi-agent"])

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def bundled "omp's bundled xai-oauth rows, as models.json holds them."
  (let [d (try (json/decode (slurp (util/path-join cell-dir "models.json"))) ([_] nil))]
    (if (indexed? d) d @[])))
(def rows "The bundled rows as the provider's models[]." (signin/model-rows (util/path-join cell-dir "models.json")))

(defn model-row [model] (find |(and (dictionary? $) (= model ($ "id"))) bundled))

# ------------------------------------------------------------ requests

(defn- excerpt
  "R's body as at most 500 characters of text."
  [r]
  (def t (or (r :text) ""))
  (string/slice t 0 (min 500 (length t))))

(defn ok? "Whether R's status is a success (under 400, as omp reads it)." [r]
  (def s (r :status))
  (and (number? s) (< s 400)))

(defn- post-form
  "POST the form PARAMS to URL: {:status :json :text}. ACCEPT-JSON sends
  Accept: application/json (the device and token requests do); without it
  no Accept header goes at all (a refresh's, as omp sends it)."
  [url params accept-json]
  (if accept-json
    (signin/exchange "POST" url :form params :seconds exchange-seconds)
    (let [r (try (http/request {:method "POST" :url url :timeout exchange-seconds :body (signin/query params)
                                :headers {"content-type" "application/x-www-form-urlencoded"}})
              ([e] (signin/fail url (if (or (= e "deadline expired") (= e :cancel))
                                      (string " did not answer within " exchange-seconds " s")
                                      (string " could not be reached: " (util/truncate (string e) 200))))))
          text (or (r :body) "")]
      {:status (r :status) :headers (or (r :headers) {}) :text text
       :json (try (json/decode text) ([_] nil))})))

(defn token-url
  "The token endpoint xAI's discovery document names, pinned to x.ai."
  []
  (def r (signin/exchange "GET" (endpoints :discovery) :seconds discovery-seconds))
  (unless (= 200 (r :status)) (signin/fail "xAI OIDC discovery returned status " (r :status)))
  (def j (r :json))
  (unless (dictionary? j) (signin/fail "xAI OIDC discovery response was not a JSON object"))
  (def endpoint (string/trim (let [v (j "token_endpoint")] (if (string? v) v ""))))
  (when (empty? endpoint) (signin/fail "xAI OIDC discovery response was missing token_endpoint"))
  (unless ((endpoints :trusted?) endpoint) (signin/fail "Invalid xAI token_endpoint: " endpoint))
  endpoint)

# ------------------------------------------------------------- the token

(defn- scalar [v]
  (cond (and (string? v) (not (empty? v))) v
        (number? v) (string v)))

(defn jwt-claims [token]
  (when (and (string? token) (= 3 (length (string/split "." token)))) (signin/jwt-claims token)))

(defn token-entry
  "The kept entry the token answer R makes, PREVIOUS (the kept entry, on a
  refresh) filling what the answer leaves out."
  [r &opt previous]
  (def j (let [x (r :json)] (if (dictionary? x) x {})))
  (def access (let [v (j "access_token")] (when (and (string? v) (not (util/blank? v))) v)))
  (def seconds (let [v (j "expires_in")] (when (number? v) v)))
  (unless access (signin/fail "xai-oauth token response missing access token: " (excerpt r)))
  (unless seconds (signin/fail "xai-oauth token response missing expires_in"))
  (def claims (jwt-claims access))
  (def e @{"access_token" access
           "refresh_token" (or (scalar (j "refresh_token")) (get previous "refresh_token") "")
           "expires_at" (+ (signin/now) (math/round seconds))})
  (when-let [a (or (when claims (scalar (claims "sub"))) (scalar (get previous "account_id")))] (put e "account_id" a))
  (when-let [m (scalar (get previous "email"))] (put e "email" m))
  e)

(defn with-userinfo
  "ENTRY with the email and the subject xAI's userinfo names for its token;
  a failure leaves ENTRY as it is."
  [entry]
  (def r (try (signin/exchange "GET" (endpoints :userinfo) :seconds discovery-seconds
                               :headers {"authorization" (string "Bearer " (entry "access_token"))})
           ([_] nil)))
  (when (and r (ok? r) (dictionary? (r :json)))
    (when-let [m (scalar ((r :json) "email"))] (put entry "email" m))
    (when-let [s (scalar ((r :json) "sub"))] (put entry "account_id" s)))
  entry)

(defn stored-entry
  "The kept sign-in (oauth_tokens.xai-oauth) when it holds an access token, or nil."
  []
  (def e (signin/entry id))
  (when (and e (string? (e "access_token")) (not (util/blank? (e "access_token")))) e))

(defn expiring? "Whether ENTRY's token expires within refresh-margin seconds." [entry]
  (def at (get entry "expires_at"))
  (and (number? at) (< (- at (signin/now)) refresh-margin)))

(defn refresh-entry
  "ENTRY refreshed with its refresh token: the refresh_token grant at the
  discovered token endpoint, then userinfo."
  [entry]
  (def token (scalar (get entry "refresh_token")))
  (unless token (signin/fail "the xAI sign-in expired and holds no refresh token; /xai-oauth signs in again"))
  (def r (post-form (token-url) [["grant_type" "refresh_token"] ["client_id" client-id] ["refresh_token" token]] false))
  (unless (ok? r)
    (signin/fail "xai-oauth token refresh failed: " (r :status) " " (excerpt r) "; /xai-oauth signs in again"))
  (with-userinfo (token-entry r entry)))

(var- refresh-lock-cell nil)
(defn- refresh-lock [] (or refresh-lock-cell (set refresh-lock-cell (ev/lock))))

(defn fresh-entry
  "The kept entry, refreshed and kept first when it is about to expire;
  another round's refresh, landed while this one waited, is used as it is."
  []
  (ev/with-lock (refresh-lock)
    (def e (stored-entry))
    (if (and e (expiring? e))
      (signin/save id (refresh-entry e))
      e)))

# --------------------------------------------------------------- the key

(defn credential
  "The token a round starts from: the kept sign-in's (prepare refreshes it
  when due), else XAI_OAUTH_TOKEN; nil when neither, read as no credential.
  Never XAI_API_KEY, never OPENAI_API_KEY."
  [name spec]
  (or (when-let [e (stored-entry)] (e "access_token"))
      (get (signin/env-key env-names) 1)))

(defn connected? [] (truthy? (or (stored-entry) (signin/env-key env-names))))

# ------------------------------------------------------ the Grok dialect

(defn wire-effort
  "EFFORT as Grok MODEL hears it."
  [model effort]
  (def e (string/ascii-lower effort))
  (cond (= e "minimal") "low"
        (and (index-of e ["xhigh" "max"]) (not (some |(string/has-prefix? $ model) xhigh-prefixes))) "high"
        effort))

(defn- bare-required? [branch]
  (and (dictionary? branch)
       (nil? (get branch "type"))
       (let [req (get branch "required")]
         (and (indexed? req) (not (empty? req)) (all |(and (string? $) (not (empty? $))) req)))
       (all |(index-of $ ["required" "description" "title"]) (keys branch))))

(defn flattened-parameters
  "SCHEMA, a tool's parameters, without a root anyOf or oneOf made only of
  bare required-key fragments: xAI refuses such a union at the root."
  [schema]
  (def k (cond (indexed? (get schema "anyOf")) "anyOf" (indexed? (get schema "oneOf")) "oneOf"))
  (def t (get schema "type"))
  (if (and k (not (empty? (schema k)))
           (or (= "object" t) (and (indexed? t) (index-of "object" t)) (dictionary? (get schema "properties")))
           (all bare-required? (schema k)))
    (let [c (table ;(kvs schema))] (put c k nil) c)
    schema))

(defn grok-body
  "BODY, the core's Responses request for Grok MODEL, set as xAI takes it."
  [body model]
  (when-let [row (model-row model)]
    (if (not (row "reasoning"))
      # a model that does not reason is asked nothing about reasoning
      (do (put body "reasoning" nil) (put body "include" nil))
      (do
        (def effort (get-in body ["reasoning" "effort"]))
        (if (and (string? effort) (indexed? (row "efforts")))
          (put body "reasoning" @{"effort" (wire-effort model effort)})
          # no rung to say: the model reasons as it does, unasked
          (put body "reasoning" nil))
        (put body "include" @["reasoning.encrypted_content"]))))
  (when-let [tools (get body "tools")]
    (when (indexed? tools)
      (put body "tools" (map (fn [tool]
                               (if (dictionary? (get tool "parameters"))
                                 (merge tool {"parameters" (flattened-parameters (tool "parameters"))})
                                 tool))
                             tools))))
  body)

(defn prepare
  "A round's request in the Grok dialect: the sign-in's token refreshed when
  due, the conversation in x-grok-conv-id."
  [req t]
  (def key0 (t "key"))
  (def e (stored-entry))
  (def key (if (and e (= key0 (e "access_token")) (expiring? e))
             (let [f (fresh-entry)] (if f (f "access_token") key0))
             key0))
  (when (table? t) (put t "key" key))
  (def session (t "session"))
  (signin/with-headers
    (signin/rebody req (fn [body] (grok-body body (t "model"))))
    (merge {"authorization" (string "Bearer " key)}
           (if session {session-header session} {}))))
