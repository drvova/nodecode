# snowflake -- Snowflake Cortex among the organism's providers: Snowflake
# OAuth for local applications from the browser, or a PAT, and the Cortex
# REST API on the account's own host.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-snowflake in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's snowflake provider and sign-in (see NOTICE).
#
#   provider snowflake  omp's bundled rows (models.json): Claude on the
#                   Messages wire at <account>/api/v2/cortex/v1/messages, GPT
#                   on the chat wire at .../chat/completions, unless the
#                   config's providers.snowflake names an sdk
#   key             a PAT /connect saved (the core reads it first; omp's
#                   structured key {"token", "enterpriseUrl"} too), else the
#                   sign-in's token, refreshed when it expires within a minute,
#                   else SNOWFLAKE_PAT, else none: no other vendor's key
#   account         the sign-in's, else the structured key's, else the
#                   section's account, else SNOWFLAKE_ACCOUNT -- normalized as
#                   omp does (orgname-accountname, an account URL or a
#                   Snowsight link); plain http, another host, a China-region
#                   account and a legacy Snowsight link are refused
#   prepare         the round goes to the Cortex REST API on its account, the
#                   token as its bearer; a chat round's cap rides as
#                   max_completion_tokens, and no prompt_cache_key
#   listing         the roster: omp never fetches this credential-scoped list
#   /snowflake      login [ACCOUNT], code ADDRESS, logout, status
#
# The sign-in: the built-in LOCAL_APPLICATION client, the authorization-code
# grant with PKCE and the refresh_token scope, on the account's own
# /oauth/authorize and /oauth/token-request. The browser returns to
# http://127.0.0.1:54551/ (another free port when that one is taken). A
# browser elsewhere pastes the address it ended on. Kept in auth.json under
# oauth_tokens.snowflake: access_token, refresh_token ("" when none was
# issued), expires_at, account_url.
#
# Config, a top-level section:  "snowflake": {"account": "myorg-myaccount"}

(def id "The provider id, and the key the sign-in is kept under." "snowflake")
(def notice-key "The key this cell's standing notices stand under." "nodecode-snowflake")

(def endpoints
  "Where Snowflake is reached (a test points these at a stand-in)."
  @{# the port the callback listens on first (omp's); nil, any free one
    :callback-port 54551
    # how long a sign-in waits for its browser, one token exchange may take,
    # and how near its expiry a token is refreshed
    :login-seconds 300
    :token-seconds 15
    :refresh-margin 60
    # the account origin a request is dialled at: (fn [origin] address); a
    # test stands its server in, nil dials the origin itself
    :dial nil})

(def client-id "Snowflake's built-in OAuth client for local applications." "LOCAL_APPLICATION")
(def callback-path "Where the browser returns: some integrations refuse a subpath." "/")
(def placeholder-origin "omp's origin until the account is named: .invalid never resolves." "https://snowflake-account.invalid")
(def cortex-path "/api/v2/cortex/v1")
(def env-names "Where a PAT is read from." ["SNOWFLAKE_PAT"])
(def account-env "SNOWFLAKE_ACCOUNT")
(def invalid-account "Paste your Snowflake account identifier (orgname-accountname) or account URL")

(def settings "The section as the cell started with it." @{:account nil})

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def rows "omp's bundled Snowflake rows, each on its own wire."
  (signin/model-rows (util/path-join cell-dir "models.json")))

(defn dial [origin] (if-let [f (endpoints :dial)] (f origin) origin))

# ------------------------------------------------- the account's address

(defn dns-label? [label]
  (and (<= 1 (length label) 63)
       (truthy? (peg/match ~(* (range "az" "09") (any (+ (range "az" "09") "-")) -1) label))
       (not (string/has-suffix? "-" label))))

(defn- strip-443 [host] (if (string/has-suffix? ":443" host) (string/slice host 0 -5) host))
(defn- normal [text] (strip-443 (string/replace-all "_" "-" (string/ascii-lower text))))

(defn normalize-account-url
  "INPUT, an account identifier, an account URL or a Snowsight link, as the
  account's https origin; anything that could hand a credential to another
  host fails (omp's normalizeSnowflakeAccountUrl)."
  [input]
  (def value (string/trim (or input "") " \t\r\n"))
  (when (empty? value)
    (signin/fail "Snowflake account is required: /snowflake signs in to an account, set snowflake.account, or set " account-env))
  (def scheme (get (peg/match ~(* (<- (* (range "az" "AZ") (any (+ (range "az" "AZ" "09") (set "+.-"))))) "://") value) 0))
  (when (and scheme (not= "https" (string/ascii-lower scheme)))
    (signin/fail "Snowflake account URL must use https"))
  (when (string/find "\\" value) (signin/fail invalid-account))
  (var host nil)
  (if scheme
    (let [rest (string/slice value (+ (length scheme) 3))
          cut (min ;(filter number? (map |(string/find $ rest) ["/" "?" "#"])) (length rest))
          authority (string/slice rest 0 cut)
          path (string/slice rest cut)]
      (when (empty? authority) (signin/fail invalid-account))
      (set host (normal authority))
      (when (= host "app.snowflake.com")
        (def p (string/slice path 0 (min ;(filter number? [(string/find "?" path) (string/find "#" path)]) (length path))))
        (def segments (string/split "/" p))
        (def org (string/replace-all "_" "-" (string/ascii-lower (get segments 1 ""))))
        (def account (string/replace-all "_" "-" (string/ascii-lower (get segments 2 ""))))
        (unless (and (dns-label? org) (dns-label? account)) (signin/fail invalid-account))
        # legacy links are /<cloud-region>/<locator>: no account host in them
        (when (peg/match ~(* (2 (range "az")) (? "-gov") "-" (some (range "az")) "-" (some (range "09")) -1) org)
          (signin/fail "Legacy Snowsight links don't identify the account host; paste your account identifier (orgname-accountname) or account URL"))
        (set host (string org "-" account ".snowflakecomputing.com"))))
    (do
      (when (some |(string/find $ value) ["/" "?" "#"]) (signin/fail invalid-account))
      (set host (normal value))
      (unless (or (string/has-suffix? ".snowflakecomputing.com" host) (string/has-suffix? ".snowflakecomputing.cn" host))
        (set host (string host ".snowflakecomputing.com")))))
  (when (string/has-suffix? ".snowflakecomputing.cn" host)
    (signin/fail "Snowflake Cortex REST API is not available in China-region accounts (.snowflakecomputing.cn)"))
  (def suffix ".snowflakecomputing.com")
  (unless (and (string/has-suffix? suffix host) (> (length host) (length suffix))
               (all dns-label? (string/split "." host)))
    (signin/fail invalid-account))
  (string "https://" host))

(defn configured-account
  "The account the section or SNOWFLAKE_ACCOUNT names, unnormalized, or nil."
  []
  (def v (settings :account))
  (if (and (string? v) (not (util/blank? v))) v (get (signin/env-key [account-env]) 1)))

(defn parse-credential
  "[TOKEN ACCOUNT-URL] of a key TEXT: a bare PAT or token, or omp's
  structured key ({token, enterpriseUrl}), whose account it must name;
  malformed JSON is refused, never sent as a bearer."
  [text]
  (def v (string/trim (or text "") " \t\r\n"))
  (cond (empty? v) [nil nil]
        (not (string/has-prefix? "{" v)) [v nil]
        (let [p (try (json/decode v) ([_] nil))
              token (when (dictionary? p) (p "token"))
              account (when (dictionary? p) (p "enterpriseUrl"))]
          (unless (and (string? token) (not (util/blank? token)) (string? account) (not (util/blank? account)))
            (signin/fail "Invalid Snowflake credential; /snowflake signs in again"))
          [(string/trim token)
           (try (normalize-account-url account)
             ([e] (signin/fail "Invalid Snowflake credential account: " (signin/failure-text e) "; /snowflake signs in again")))])))

(defn account-base [account-url] (string (string/trimr account-url "/") cortex-path))

# ------------------------------------------------------- the token store

(defn token-entry
  "The entry token answer R makes over PREVIOUS: the access token, its
  expiry, and the refresh token, the one before kept when none is issued."
  [r kind &opt previous]
  (unless (< (or (r :status) 999) 300) (signin/fail "Snowflake token " kind " failed (" (r :status) ")"))
  (def j (r :json))
  (def access (when (dictionary? j) (j "access_token")))
  (def expires-in (when (dictionary? j) (j "expires_in")))
  (def refresh (when (dictionary? j) (j "refresh_token")))
  (unless (and (string? access) (not (util/blank? access)) (number? expires-in) (pos? expires-in)
               (or (nil? refresh) (and (string? refresh) (not (util/blank? refresh)))))
    (signin/fail "Snowflake returned an invalid token response"))
  (merge (or previous {})
         @{"provider" id "access_token" access
           "refresh_token" (or refresh (get previous "refresh_token") "")
           "expires_at" (+ (signin/now) (math/floor expires-in))}))

(defn- token-request [account-url form]
  (signin/exchange "POST" (string (dial account-url) "/oauth/token-request")
                   :form form :seconds (endpoints :token-seconds)))

(defn exchange-code
  "The entry the authorization CODE buys on ACCOUNT-URL."
  [account-url code verifier redirect]
  (token-entry (token-request account-url [["grant_type" "authorization_code"] ["code" code]
                                           ["redirect_uri" redirect] ["code_verifier" verifier]
                                           ["client_id" client-id]])
               "exchange" @{"account_url" account-url}))

(defn refresh-entry
  "ENTRY with a fresh access token, bought with its refresh token; one with
  none stands until it expires."
  [entry]
  (def refresh (string/trim (or (entry "refresh_token") "")))
  (if (empty? refresh)
    (if (> (or (entry "expires_at") 0) (signin/now))
      entry
      (signin/fail "Snowflake did not issue a refresh token; /snowflake signs in again or use SNOWFLAKE_ACCOUNT and SNOWFLAKE_PAT"))
    (let [account (try (normalize-account-url (entry "account_url"))
                    ([_] (signin/fail "Invalid Snowflake account; /snowflake signs in again")))]
      (token-entry (token-request account [["grant_type" "refresh_token"] ["refresh_token" refresh]
                                           ["client_id" client-id]])
                   "refresh" entry))))

(var- lock-cell nil) # made at first use: a lock cannot be marshalled into an image
(defn- store-lock
  "Held across a read, refresh and write of the entry, so two rounds never
  spend one refresh token twice."
  []
  (or lock-cell (set lock-cell (ev/lock))))

(defn fresh-entry
  "The kept sign-in, refreshed and written back when it expires within the
  margin. A refresh that fails keeps a token not yet expired; past its
  expiry it is a credential error, said as a standing notice."
  []
  (ev/acquire-lock (store-lock))
  (defer (ev/release-lock (store-lock))
    (def current (signin/entry id))
    (cond
      (nil? current) nil
      (not (signin/expired? current (endpoints :refresh-margin))) current
      (try (let [r (refresh-entry current)]
             (unless (= r current) (signin/save id r))
             r)
        ([e]
          (if (> (or (current "expires_at") 0) (signin/now))
            current
            (let [why (signin/failure-text e)]
              (notice (string "snowflake: " why) :level :warning :key notice-key)
              (signin/fail "snowflake: " why "; sign in again from /snowflake"))))))))

# ------------------------------------------------------------- the key

(defn env-key [] (get (signin/env-key env-names) 1))

(defn credential
  "The key a snowflake round sends after a PAT /connect saved: the sign-in's
  token, refreshed when due, else SNOWFLAKE_PAT, else none."
  [name spec]
  (if (signin/entry id)
    (get (fresh-entry) "access_token")
    (env-key)))

(defn connected? [] (truthy? (or (signin/entry id) (env-key))))

# ------------------------------------------------------------ one round

(defn round-route
  "[TOKEN BASE] of a round sending KEY: the bearer, and the Cortex base on
  its account -- the sign-in's, the structured key's, the section's, else
  SNOWFLAKE_ACCOUNT's."
  [key]
  (def [token key-account] (parse-credential key))
  (when (or (nil? token) (= token "public"))
    (signin/fail "Snowflake is not signed in: /snowflake signs in to an account, or save a programmatic access token with /connect or "
                 (first env-names) " (and name the account in snowflake.account or " account-env ")"))
  (def e (signin/entry id))
  (def account (or (when (and e (= token (e "access_token"))) (e "account_url"))
                   key-account
                   (normalize-account-url (configured-account))))
  [token (account-base (dial account))])

(defn prepare
  "A round's request: to the Cortex REST API on its account, the token as
  its bearer; a chat round's cap as max_completion_tokens, no cache key."
  [req t]
  (def [token base] (round-route (t "key")))
  (def anthropic (= "anthropic" (get-in t ["spec" "sdk"])))
  (def hs @{})
  (eachp [k v] (or (req :headers) {})
    (unless (index-of (string/ascii-lower k) ["authorization" "x-api-key"]) (put hs k v)))
  (put hs "Authorization" (string "Bearer " token))
  (def r (merge req {:url (string base (if anthropic "/messages" "/chat/completions")) :headers hs}))
  (if anthropic
    r
    (signin/rebody r (fn [body]
                       (when-let [cap (body "max_tokens")]
                         (put body "max_tokens" nil)
                         (put body "max_completion_tokens" cap))
                       (put body "prompt_cache_key" nil)))))

(defn listing
  "The roster as a listing answers it: never fetched."
  [name spec key]
  [(seq [r :in rows] (merge {"id" (r "id")}
                            (if (r "name") {"display" (r "name")} {})
                            (if (r "context_window") {"context_window" (r "context_window")} {})))
   nil])

(defn spec []
  (def account (try (normalize-account-url (configured-account)) ([_] placeholder-origin)))
  (def pinned (not (util/blank? (config/get-in ["providers" id "sdk"]))))
  @{"sdk" "anthropic" "base_url" (account-base account)
    "models" (if pinned (map |(merge $ {"sdk" nil}) rows) rows)
    "credential" credential "connected" connected? "prepare" prepare "listing" listing})

# ------------------------------------------------------------ sign-in

(defn pkce
  "[VERIFIER CHALLENGE]: 96 random bytes as base64url, and its S256 (omp's generatePKCE)."
  []
  (def verifier (signin/base64url (sys/random-bytes 96)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn- url? [text]
  (truthy? (peg/match ~(* (range "az" "AZ") (any (+ (range "az" "AZ" "09") (set "+.-"))) "://") text)))

(defn parse-pasted
  "[CODE STATE] of what the operator pasted: the address the browser ended
  on, its query alone, or the bare code with the state after a #."
  [text]
  (def v (string/trim (or text "") " \t\r\n"))
  (cond (empty? v) [nil nil]
        (url? v) (let [p (signin/query-params v)] [(p "code") (p "state")])
        (string/find "code=" v) (let [p (signin/query-params (string "?" (string/triml v "?#")))] [(p "code") (p "state")])
        (let [h (string/find "#" v)]
          (if h [(string/slice v 0 h) (string/slice v (inc h))] [v nil]))))

(defn login
  "Open the callback for a sign-in to ACCOUNT (else the configured one) and
  answer what to do; the rest runs in the background."
  [account]
  (def account-url (normalize-account-url (if (util/blank? account) (configured-account) account)))
  (def [verifier challenge] (pkce))
  (def state (signin/random-state))
  (def flow (signin/listen-callback "Snowflake" callback-path :port (endpoints :callback-port) :state state))
  (def redirect (flow :redirect-uri))
  (def url (signin/with-query (string account-url "/oauth/authorize")
                              [["client_id" client-id] ["response_type" "code"] ["redirect_uri" redirect]
                               ["scope" "refresh_token"] ["state" state]
                               ["code_challenge" challenge] ["code_challenge_method" "S256"]]))
  (signin/run-login id
    (fn [l]
      (defer (signin/close-callback flow)
        (def code (signin/await-code flow (endpoints :login-seconds)))
        (def code (string/slice code 0 (or (string/find "#" code) (length code))))
        (def entry (exchange-code account-url code verifier redirect))
        (unless (l :cancelled)
          (ev/acquire-lock (store-lock))
          (defer (ev/release-lock (store-lock)) (signin/save id entry))
          (signin/signed-in id (string "snowflake: signed in to " account-url
                                       "; /models lists the Cortex models under snowflake/")
                            notice-key))))
    @{:flow flow :url url :verifier verifier :challenge challenge :account-url account-url})
  (signin/open-browser url)
  (string "Open this address in a browser, sign in to Snowflake and approve access:\n\n" url
          "\n\nThis machine waits " (math/floor (/ (endpoints :login-seconds) 60))
          " minutes for the browser to return to " redirect ". If the browser runs elsewhere, copy the"
          " address it ends on (a page that does not load) and paste it in /snowflake (/snowflake code ADDRESS)."))

(defn paste
  "Hand the waiting sign-in the code the operator pasted."
  [text]
  (def flow (get (signin/waiting id) :flow))
  (unless flow (signin/fail "no sign-in is waiting; start one from /snowflake"))
  (def [code state] (parse-pasted text))
  (cond (util/blank? code) (signin/fail "no authorization code in that; paste the whole address the browser ended on")
        (and state (not= state (flow :state)))
        (signin/fail "that address belongs to another sign-in; paste the one this sign-in's browser ended on"))
  (put flow :code code)
  "snowflake: code received, finishing the sign-in")

(defn status-text []
  (def e (signin/entry id))
  (if (nil? e)
    (string "snowflake: not signed in; /snowflake signs in with a browser"
            (if (env-key) (string ", " (first env-names) " holds a PAT") ""))
    (let [at (e "expires_at")]
      (string "snowflake: signed in to " (e "account_url")
              (cond (not (number? at)) ""
                    (> at (signin/now))
                    (string "; the token is good for " (math/floor (/ (- at (signin/now)) 60)) " more minutes"
                            (if (util/blank? (e "refresh_token")) ", and no refresh token was issued" ", then refreshes"))
                    "; the token has expired and refreshes at the next round")))))

(defn logout []
  (signin/cancel id)
  (ev/acquire-lock (store-lock))
  (defer (ev/release-lock (store-lock)) (signin/save id nil))
  (notice nil :key notice-key)
  "snowflake: signed out; the token is gone from auth.json")

(defn panel [summary]
  (signin/panel "Snowflake Cortex" summary
                [["Sign in" "/snowflake login" "in the browser, to the account the section names"]
                 ["Sign in to another account" "/snowflake login" "in the browser, to the account you name"
                  :ask "Account" "orgname-accountname, or the account's URL"]
                 ["Paste where the browser landed" "/snowflake code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on"]
                 ["Sign out" "/snowflake logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/snowflake typed alone answers its panel; login [ACCOUNT], code ADDRESS, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (let [a (login rest)] [a (panel (status-text))])
      "code" (paste rest)
      "logout" (logout)
      "" (let [t (status-text)] [t (panel t)])
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "snowflake")
      "status" (status-text)
      [(verbs/no-choice-text "snowflake" verb ["login" "code" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (let [t (signin/failure-text e)]
           (if (string/has-prefix? "snowflake: " t) t (string "snowflake: " t))))))

(define-cell snowflake
  :section ["snowflake"]
  :command ["snowflake" command "Sign in to Snowflake Cortex in the browser, or out"]
  :start (fn [cfg]
           (def a (get cfg "account"))
           (when (and (not (nil? a)) (not (string? a)))
             (error (string "snowflake.account is " (string/format "%j" a) "; orgname-accountname or the account URL")))
           (put settings :account a)
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (notice nil :key notice-key))))
