# oauth -- OAuth sign-in for remote MCP servers: the client half of the MCP
# authorization spec, loaded before cell.janet in the mcp cell.
#
# SPDX-License-Identifier: MIT
#
# Ported from nodecode-mcp in the cells hub (github.com/nodecode-ai/cells,
# tools/nodecode-mcp/oauth.lisp, MIT), itself from pi's mcp oauth (MIT).
#
#   1. A request without a usable token gets 401 and a Bearer challenge
#      naming the server's protected-resource metadata (RFC 9728); without
#      one, the well-known paths under the server's own URL are read.
#   2. That document names the authorization server, whose metadata comes
#      from RFC 8414's or OpenID's well-known paths, its issuer checked. A
#      server with no resource metadata at all is its own authorization
#      server, with /authorize, /token and /register at its origin when it
#      publishes no metadata either.
#   3. The client: a configured client_id; else this client's Client ID
#      Metadata Document when the server takes one from a public client;
#      else RFC 7591 dynamic registration, kept and reused while its redirect
#      still serves.
#   4. The authorization code grant with PKCE S256, the RFC 8707 resource and
#      a loopback redirect (RFC 8252, any free port at /callback); the
#      answer's state checked, and its iss (RFC 9207) whenever it carries one
#      or the server says it sends one.
#   5. Tokens kept per server, sent as Authorization: Bearer, refreshed before
#      they expire and after a 401, the request then sent again.
#
# A connection never starts a browser on its own: it sends the kept token,
# refreshes it, and when neither works fails naming /mcp login NAME. A
# sign-in answers the address to open at once, hands it to a browser here
# when there is one, and finishes on a fiber of its own when the browser
# comes back to the loopback listener -- or when the address the browser
# landed on is pasted back.
#
# mcp/oauth.json under the home keeps the state, one member per server keyed
# by name and URL, written atomically at mode 0600. Tokens and secrets are
# never printed.

(def oauth-settings
  "The sign-in's tunables (upstream's parameters); a test may move them."
  @{:request-seconds 15
    :prepare-seconds 30
    :wait-seconds 600
    :paste-wait-seconds 30
    :refresh-skew-seconds 30
    :store-path nil
    :open-browser true})

(def client-metadata-url
  "This client's Client ID Metadata Document: its URL is the client_id."
  "https://nodecode.ai/oauth/client.json")
(def client-name "Nodecode")
(def callback-host "127.0.0.1")
(def callback-path "/callback")
(def oauth-protocol-version "2025-06-18")

(defn oauth-store-path [] (or (oauth-settings :store-path) (paths/home "mcp/oauth.json")))

# ------------------------------------------------------------ failures

(defn oauth-fail
  "Fail a step of the flow: DETAIL names the step and what the server said,
  never a token or a secret; CODE is the OAuth error code, or nil."
  [detail &opt code]
  (error @{:oauth true :detail detail :code code}))

(defn failure-code [e] (when (and (dictionary? e) (e :oauth)) (e :code)))
(defn oauth-text [e] (if (dictionary? e) (or (e :detail) (string/format "%q" e)) (string e)))

(defn sign-in-required
  "The server wants a sign-in this client cannot make on its own: a closed
  transport naming /mcp login."
  [name &named step-up why]
  (error @{:mcp :closed
           :detail (string name " needs a sign-in" (if step-up " with more scope" "")
                           ": sign " name " in from /mcp" (if why (string " (" why ")") ""))}))

# ------------------------------------------------------- JSON and URLs

(defn json-text
  "The non-empty string at KEYS under OBJECT, or nil."
  [object & keys]
  (def v (when (dictionary? object) (get-in object keys)))
  (when (and (string? v) (not (empty? v))) v))

(defn json-strings
  "The strings of the array at KEY in OBJECT."
  [object key]
  (def v (when (dictionary? object) (get object key)))
  (when (indexed? v) (filter string? v)))

(defn- json-true? [object key] (and (dictionary? object) (= true (get object key))))

(defn- unix-now [] (math/floor (os/time)))

(defn- without-fragment [url] (string/slice url 0 (or (string/find "#" url) (length url))))
(defn without-query [url] (string/slice url 0 (or (string/find "?" url) (string/find "#" url) (length url))))

(def- oauth-url-peg
  (peg/compile
    ~(* (<- (some (range "az" "AZ" "09" "++" "--" ".."))) "://"
        (? (* (some (if-not (set "@/?#") 1)) "@"))
        (<- (+ (* "[" (some (if-not "]" 1)) "]") (some (if-not (set ":/?#") 1))))
        (+ (* ":" (<- :d+)) (constant nil))
        (<- (any (if-not (set "?#") 1)))
        (+ (* "?" (<- (any (if-not "#" 1)))) (constant nil)))))

(defn oauth-url
  "{:scheme :host :port :path :query} of URL (scheme and host lower-case,
  path / for none), or nil."
  [url]
  (when-let [m (and (string? url) (peg/match oauth-url-peg url))]
    (def scheme (string/ascii-lower (m 0)))
    {:scheme scheme :host (string/ascii-lower (m 1)) :port (when (m 2) (scan-number (m 2)))
     :path (if (empty? (m 3)) "/" (m 3)) :query (m 4)}))

(defn url-origin
  "URL's scheme, host and port, a default port left out."
  [url]
  (def u (or (oauth-url url) (oauth-fail (string "not a URL: " url))))
  (def port (u :port))
  (string (u :scheme) "://" (u :host)
          (if (and port (not= port (if (= (u :scheme) "https") 443 80))) (string ":" port) "")))

(defn url-path [url] (or (get (oauth-url url) :path) "/"))

(defn- path-suffix [path] (string/trimr path "/"))

(defn loopback-host? [host] (truthy? (index-of (string/ascii-lower (or host "")) ["localhost" "127.0.0.1" "[::1]" "::1"])))

(defn http-url? [url]
  (def u (oauth-url url))
  (truthy? (and u (index-of (u :scheme) ["http" "https"]) (not (empty? (u :host))))))

(defn secure-endpoint
  "URL, once it is https or http on loopback: a code, a verifier or a secret
  never crosses plain http to another machine."
  [url what]
  (def u (oauth-url url))
  (unless (and u (or (= (u :scheme) "https") (and (= (u :scheme) "http") (loopback-host? (u :host)))))
    (oauth-fail (string "the " what " " (without-query (string url)) " is not https")))
  url)

(defn form-encode
  "TEXT percent-encoded as application/x-www-form-urlencoded does."
  [text]
  (def out @"")
  (each c (string text)
    (cond
      (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (index-of c [45 46 95 126])) (buffer/push-byte out c)
      (= c 32) (buffer/push out "+")
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

(defn encode-params "PARAMS, [[key value] ...], as a query." [params]
  (string/join (map (fn [[k v]] (string (form-encode k) "=" (form-encode v))) params) "&"))

(defn- form-decode [s]
  (def out @"")
  (var i 0)
  (def n (length s))
  (while (< i n)
    (def c (s i))
    (cond
      (and (= c 37) (<= (+ i 3) n) (scan-number (string/slice s (inc i) (+ i 3)) 16))
      (do (buffer/push-byte out (scan-number (string/slice s (inc i) (+ i 3)) 16)) (+= i 3))
      (= c 43) (do (buffer/push out " ") (++ i))
      (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn decode-params "A query as [[key value] ...]." [query]
  (seq [part :in (string/split "&" (or query "")) :when (not (empty? part))
        :let [eq (string/find "=" part)]]
    (if eq [(form-decode (string/slice part 0 eq)) (form-decode (string/slice part (inc eq)))] [(form-decode part) ""])))

(defn with-query "URL with PARAMS added to its query." [url params]
  (string url (if (string/find "?" url) "&" "?") (encode-params params)))

(defn- split-words [text] (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (or text "")))))

(defn merge-scopes
  "The words of SCOPES, each once, in order, as one scope; nil for none."
  [& scopes]
  (def seen @{})
  (def words @[])
  (each scope scopes
    (each w (split-words scope) (unless (seen w) (put seen w true) (array/push words w))))
  (unless (empty? words) (string/join words " ")))

# --------------------------------------- requests to an authorization server

(defn oauth-request
  "[TEXT STATUS HEADERS] of one request to URL, a refused status answered
  like any other; a failure when the server cannot be reached within the
  request bound. A GET follows up to 5 redirects."
  [method url &named headers content]
  (def seconds (oauth-settings :request-seconds))
  (var target url)
  (var answer nil)
  (var hops 0)
  (while (nil? answer)
    (def r (try (http/request {:method method :url target :headers headers :body content :timeout seconds})
             ([e]
               (if (or (= e "deadline expired") (= e :cancel))
                 (oauth-fail (string (without-query target) " did not answer within " seconds " s"))
                 (oauth-fail (string (without-query target) " could not be reached: " (util/truncate (string e) 200)))))))
    (def location (get-in r [:headers "location"]))
    (if (and (= method "GET") (index-of (r :status) [301 302 303 307 308]) location (< hops 5))
      (do (++ hops)
        (set target (if (string/has-prefix? "/" location) (string (url-origin target) location) location)))
      (set answer [(r :body) (r :status) (r :headers)])))
  answer)

(defn- decode-object [text]
  (def v (try (json/decode text) ([_] nil)))
  (when (dictionary? v) v))

(defn fetch-metadata
  "[OBJECT STATUS] of the JSON document at URL: OBJECT is nil when the answer
  is not a 2xx JSON object."
  [url]
  (def [text status] (oauth-request "GET" url :headers {"accept" "application/json"
                                                        "mcp-protocol-version" oauth-protocol-version}))
  [(when (<= 200 status 299) (decode-object text)) status])

(defn- discovery-miss? [status] (or (<= 400 status 499) (= status 502)))

# ------------------------------------------------------------ discovery

(defn challenge-field
  "The value of the auth-param NAME in HEADER, quoted or not; nil when absent
  or empty."
  [header name]
  (def lower (string/ascii-lower name))
  (def g (peg/compile
           ~{:sep (+ (set ", \t") -1)
             :name (* (<- (some (+ (range "az" "AZ" "09") (set "_-")))))
             :value (+ (* "\"" (<- (any (if-not "\"" 1))) "\"") (<- (some (if-not (set " \t,") 1))))
             :pair (* :name "=" :value)
             :main (any (+ (/ :pair ,(fn [n v] [n v])) 1))}))
  (def pairs (peg/match g header))
  (var found nil)
  (each p (or pairs [])
    (when (and (nil? found) (tuple? p) (= lower (string/ascii-lower (p 0))) (not (empty? (p 1))))
      (set found (p 1))))
  found)

(defn parse-www-authenticate
  "The Bearer (or DPoP) challenge in HEADER as {:resource-metadata :scope
  :error :error-description}; nil for any other scheme, or none."
  [header]
  (when (and (string? header) (not (empty? header)))
    (def scheme (string/ascii-lower (or (first (split-words header)) "")))
    (when (index-of scheme ["bearer" "dpop"])
      (def rm (challenge-field header "resource_metadata"))
      @{:resource-metadata (when (and rm (http-url? rm)) rm)
        :scope (challenge-field header "scope")
        :error (challenge-field header "error")
        :error-description (challenge-field header "error_description")})))

(defn resource-metadata-candidates [server-url]
  (def origin (url-origin server-url))
  (def suffix (path-suffix (url-path server-url)))
  (if (empty? suffix)
    [(string origin "/.well-known/oauth-protected-resource")]
    [(string origin "/.well-known/oauth-protected-resource" suffix)
     (string origin "/.well-known/oauth-protected-resource")]))

(defn discover-resource-metadata
  "SERVER-URL's protected-resource metadata (RFC 9728), from the URL its
  challenge named, else from the well-known paths under its own; nil when it
  publishes none."
  [server-url &opt resource-metadata-url]
  (var result nil)
  (var done false)
  (each url (if resource-metadata-url [resource-metadata-url] (resource-metadata-candidates server-url))
    (unless done
      (def [object status] (fetch-metadata url))
      (cond (json-text object "resource") (do (set result object) (set done true))
            (not (discovery-miss? status)) (set done true))))
  result)

(defn authorization-server-candidates
  "Where ISSUER's metadata may be: RFC 8414's path insertion, then OpenID's,
  then OpenID's appended path."
  [issuer]
  (def origin (url-origin issuer))
  (def path (path-suffix (url-path issuer)))
  [(string origin "/.well-known/oauth-authorization-server" path)
   (string origin "/.well-known/openid-configuration" path)
   ;(if (empty? path) [] [(string origin path "/.well-known/openid-configuration")])])

(defn- same-issuer? [a b] (and a b (= (string/trimr a "/") (string/trimr b "/"))))

(defn- checked-server-metadata [object url]
  (unless (and (json-text object "issuer") (json-text object "authorization_endpoint") (json-text object "token_endpoint"))
    (oauth-fail (string "the authorization server metadata at " (without-query url)
                        " names no issuer, authorization or token endpoint")))
  object)

(defn discover-server-metadata
  "ISSUER's authorization server metadata (RFC 8414, else OpenID discovery),
  its issuer checked against ISSUER; nil when it publishes none."
  [issuer]
  (var result nil)
  (var done false)
  (each url (authorization-server-candidates issuer)
    (unless done
      (def [object status] (fetch-metadata url))
      (cond
        object
        (do (checked-server-metadata object url)
          (unless (same-issuer? (json-text object "issuer") issuer)
            (oauth-fail (string "the authorization server metadata at " url " names the issuer "
                                (json-text object "issuer") ", not " issuer)))
          (set result object) (set done true))
        (discovery-miss? status) nil
        (<= 200 status 299) (oauth-fail (string "the authorization server metadata at " url " is not a JSON object"))
        (oauth-fail (string "HTTP " status " loading the authorization server metadata from " url)))))
  result)

(defn select-resource
  "The resource a token is asked for (RFC 8707): the one SERVER-URL's
  metadata names, once it covers SERVER-URL; nil without metadata."
  [server-url resource-metadata]
  (when resource-metadata
    (def resource (json-text resource-metadata "resource"))
    (def requested (without-fragment server-url))
    (defn folder [url] (let [p (url-path url)] (if (string/has-suffix? "/" p) p (string p "/"))))
    (unless (and (= (url-origin requested) (url-origin resource))
                 (string/has-prefix? (folder resource) (folder requested)))
      (oauth-fail (string "the protected resource " resource " does not cover the server " requested)))
    resource))

(defn discover
  "Where SERVER-URL signs in, as the object kept beside its tokens: issuer,
  metadata (absent when the server publishes none), resource and the
  resource's scopes_supported."
  [server-url &named resource-metadata-url auth-server-metadata-url]
  (def resource-metadata (discover-resource-metadata server-url resource-metadata-url))
  (var issuer nil)
  (var metadata nil)
  (if auth-server-metadata-url
    # Configured, so trusted as written: its issuer is not compared.
    (let [[object status] (fetch-metadata (secure-endpoint auth-server-metadata-url "metadata URL"))]
      (unless object
        (oauth-fail (string "HTTP " status " loading the authorization server metadata from " auth-server-metadata-url)))
      (set metadata (checked-server-metadata object auth-server-metadata-url))
      (set issuer (json-text object "issuer")))
    (do
      (set issuer (or (first (or (json-strings resource-metadata "authorization_servers") []))
                      (string (url-origin server-url) "/")))
      (set metadata (discover-server-metadata issuer))))
  (def out @{"issuer" issuer})
  (when metadata (put out "metadata" metadata))
  (when-let [r (select-resource server-url resource-metadata)] (put out "resource" r))
  (when-let [s (json-strings resource-metadata "scopes_supported")] (unless (empty? s) (put out "scopes_supported" (array ;s))))
  out)

(defn endpoint
  "The authorization server's KEY endpoint; a server that publishes no
  metadata has it at DEFAULT-PATH under the issuer's origin."
  [discovery key default-path]
  (if (dictionary? (get discovery "metadata"))
    (json-text discovery "metadata" key)
    (string (url-origin (discovery "issuer")) default-path)))

# --------------------------------------------------- PKCE and randomness

(defn base64url "BYTES as unpadded base64url." [bytes]
  (string/trimr (string/replace-all "/" "_" (string/replace-all "+" "-" (util/base64-encode bytes))) "="))

(defn pkce-pair
  "[VERIFIER CHALLENGE]: 32 random bytes as base64url, and its S256."
  []
  (def verifier (base64url (sys/random-bytes 32)))
  [verifier (base64url (sys/sha256 verifier))])

(defn- fresh-nonce [] (util/hex (sys/random-bytes 24)))

# ------------------------------------------------------------- the store

(defn state-key
  "The store's key for the server NAME at URL."
  [name url]
  (string name "|" (without-fragment url)))

(defn read-oauth-store []
  (def path (oauth-store-path))
  (if (util/file? path)
    (let [v (try (json/decode (slurp path)) ([_] nil))]
      # A store that cannot be read is never overwritten: it holds other servers' sign-ins.
      (unless (dictionary? v)
        (oauth-fail (string path " is not a JSON object; move it aside to sign in again")))
      v)
    @{}))

(defn stored-state "KEY's kept state, or nil." [key]
  (def s (get (read-oauth-store) key))
  (when (dictionary? s) s))

(defn update-stored-state
  "Call F on KEY's kept state -- a fresh table when none -- and keep what it
  answers as KEY's state; nil forgets it. => what F answered. Fibers share
  one thread, so a read-modify-write with no yield in it is atomic."
  [key f]
  (def store (read-oauth-store))
  (def current (get store key))
  (def next (f (if (dictionary? current) current @{})))
  (put store key next)
  (def path (oauth-store-path))
  (util/mkdirp (util/dirname path))
  (try (util/owner-only! (util/dirname path) 8r700) ([_] nil))
  (util/write-atomic path (json/encode store))
  (try (util/owner-only! path 8r600) ([_] nil))
  next)

(defn kept-tokens
  "The token endpoint's ANSWER as kept: a refresh that names no new refresh
  token keeps REFRESH-TOKEN, one that names no scope keeps SCOPE;
  expires_in becomes an absolute expires_at."
  [answer &named refresh-token scope]
  (def raw (get answer "expires_in"))
  (def expires-in (if (string? raw) (scan-number raw) raw))
  (def now (unix-now))
  (def out @{"access_token" (json-text answer "access_token")})
  (when-let [v (json-text answer "token_type")] (put out "token_type" v))
  (when-let [v (or (json-text answer "refresh_token") refresh-token)] (put out "refresh_token" v))
  (when-let [v (or (json-text answer "scope") scope)] (put out "scope" v))
  (when (and (number? expires-in) (pos? expires-in))
    (put out "issued_at" now)
    (put out "expires_at" (+ now (math/floor expires-in))))
  out)

(defn tokens-expiring?
  "Whether TOKENS' access token is about to expire, or has."
  [tokens]
  (def at (get tokens "expires_at"))
  (def issued (get tokens "issued_at"))
  (def skew (oauth-settings :refresh-skew-seconds))
  (and (number? at)
       (<= (- at (min skew (if (number? issued) (/ (- at issued) 2) skew))) (unix-now))))

# ------------------------------------------------------------ the client

(var oauth-secret-resolver
  "Resolves a client_secret reference (cell.janet sets it to the cell's
  reference resolver)."
  (fn [text where] text))

(defn configured-client
  "The client the server's oauth settings name, its secret resolved, or nil."
  [settings]
  (when-let [id (get settings :client-id)]
    (def c @{"client_id" id "via" "config"})
    (when-let [secret (get settings :client-secret)]
      (put c "client_secret" (oauth-secret-resolver secret "oauth.client_secret")))
    c))

(defn state-client
  "The client STATE's tokens belong to: the configured one, else the kept
  registration or document."
  [state settings]
  (or (configured-client settings) (when state (get state "client"))))

(defn client-document?
  "Whether METADATA takes a Client ID Metadata Document from a public client."
  [metadata]
  (and (json-true? metadata "client_id_metadata_document_supported")
       (truthy? (index-of "none" (or (json-strings metadata "token_endpoint_auth_methods_supported") [])))))

(defn register-client
  "Register this client by RFC 7591 as a public native client with
  REDIRECT-URI: the registration, marked as one."
  [discovery redirect-uri scope]
  (def url (or (endpoint discovery "registration_endpoint" "/register")
               (oauth-fail "the authorization server offers no dynamic client registration; set oauth.client_id for this server")))
  (secure-endpoint url "registration endpoint")
  (def body @{"client_name" client-name "redirect_uris" @[redirect-uri]
              "grant_types" @["authorization_code" "refresh_token"] "response_types" @["code"]
              "token_endpoint_auth_method" "none" "application_type" "native"})
  (when scope (put body "scope" scope))
  (def [text status] (oauth-request "POST" url :headers {"accept" "application/json" "content-type" "application/json"}
                                    :content (json/encode body)))
  (def value (decode-object text))
  (unless (<= 200 status 299)
    (oauth-fail (string "dynamic client registration was refused: HTTP " status
                        (if-let [e (json-text value "error")] (string " " e) ""))))
  (unless (json-text value "client_id") (oauth-fail "the dynamic client registration answered no client_id"))
  (put value "via" "dcr")
  (when (empty? (or (json-strings value "redirect_uris") [])) (put value "redirect_uris" @[redirect-uri]))
  value)

(defn choose-client
  "The client a sign-in uses: the configured one; else a kept registration
  whose redirect still serves; else this client's metadata document when the
  server takes one; else a new registration, kept at once with no tokens of
  the old client beside it."
  [key settings discovery redirect-uri scope]
  (def metadata (get discovery "metadata"))
  (def mode (or (get settings :client-registration) :auto))
  (def state (stored-state key))
  (def kept (when state (get state "client")))
  (cond
    (configured-client settings) (configured-client settings)
    (and (= "dcr" (json-text kept "via")) (not= mode :cimd)
         (index-of redirect-uri (or (json-strings kept "redirect_uris") [])))
    kept
    (and (not= mode :dcr) (client-document? metadata)) @{"client_id" client-metadata-url "via" "cimd"}
    (= mode :cimd)
    (oauth-fail "the authorization server takes no Client ID Metadata Document from a public client; remove oauth.client_registration \"cimd\"")
    (let [client (register-client discovery redirect-uri scope)]
      (update-stored-state key (fn [s] (put s "client" client) (put s "tokens" nil) s))
      client)))

(defn client-authentication
  "[PARAMS HEADERS] carrying CLIENT's authentication to the token or
  revocation endpoint: the method the registration names when the server
  takes it, else the best the server lists."
  [client discovery params headers]
  (def supported (json-strings (get discovery "metadata") "token_endpoint_auth_methods_supported"))
  (def hinted (json-text client "token_endpoint_auth_method"))
  (def id (json-text client "client_id"))
  (def secret (json-text client "client_secret"))
  (defn has [m] (truthy? (index-of m (or supported []))))
  (def method
    (cond (and hinted (index-of hinted ["client_secret_basic" "client_secret_post" "none"]) (or (nil? supported) (has hinted))) hinted
          (nil? supported) (if secret "client_secret_basic" "none")
          (and secret (has "client_secret_basic")) "client_secret_basic"
          (and secret (has "client_secret_post")) "client_secret_post"
          (has "none") "none"
          (if secret "client_secret_post" "none")))
  (if (= method "client_secret_basic")
    (do (unless secret (oauth-fail "the client authenticates with client_secret_basic but has no secret"))
      [params (merge headers {"authorization" (string "Basic " (util/base64-encode (string id ":" secret)))})])
    [[;params ["client_id" id] ;(if (and (= method "client_secret_post") secret) [["client_secret" secret]] [])]
     headers]))

(defn token-request
  "POST PARAMS, the resource and CLIENT's authentication to the token
  endpoint: the answer, once it carries an access token."
  [discovery client params]
  (def url (secure-endpoint (or (endpoint discovery "token_endpoint" "/token")
                                (oauth-fail "the authorization server names no token endpoint"))
                            "token endpoint"))
  (def resource (json-text discovery "resource"))
  (def [ps hs] (client-authentication client discovery [;params ;(if resource [["resource" resource]] [])]
                                      {"accept" "application/json" "content-type" "application/x-www-form-urlencoded"}))
  (def [text status] (oauth-request "POST" url :headers hs :content (encode-params ps)))
  (def value (decode-object text))
  # Servers report OAuth errors under any status: the body first.
  (when-let [code (json-text value "error")]
    (oauth-fail (string "the token endpoint refused: " code
                        (if-let [d (json-text value "error_description")] (string " - " (util/truncate (util/first-line d) 200)) ""))
                code))
  (unless (<= 200 status 299) (oauth-fail (string "the token endpoint answered HTTP " status) "server_error"))
  (unless (json-text value "access_token") (oauth-fail "the token endpoint's answer carries no access_token"))
  value)

# ------------------------------------------------- tokens on a connection

(def- key-locks "One refresh at a time per store key: KEY -> true while one runs." @{})

(def- challenges "The last Bearer challenge each server answered, by name." @{})
(defn note-challenge [name challenge] (put challenges name challenge))
(defn last-challenge [name] (get challenges name))

(defn spec-binding
  "What an http transport to SPEC signs in with ({:name :url :key
  :settings}), or nil when SPEC sends its own Authorization header or says
  oauth: false."
  [spec enabled?]
  (when enabled?
    @{:name (spec :name) :url (spec :url) :key (state-key (spec :name) (spec :url))
      :settings (if (dictionary? (spec :oauth)) (spec :oauth) @{})}))

(defn kept-discovery
  "KEY's kept discovery, else a fresh one, kept."
  [key url settings]
  (def d (get (stored-state key) "discovery"))
  (if (dictionary? d) d
    (let [fresh (discover url :auth-server-metadata-url (get settings :auth-server-metadata-url))]
      (update-stored-state key (fn [s] (put s "discovery" fresh) s))
      fresh)))

(defn refresh-tokens
  "Replace STALE-TOKEN, the access token that is expiring or was refused. =>
  [true] when KEY now keeps another access token, else [nil WHY]. One
  refresh per key at a time: a server that rotates refresh tokens takes the
  grant back from a second refresh with the old one."
  [key url settings stale-token]
  (def until (+ (os/clock :monotonic) (* 2 (oauth-settings :request-seconds))))
  (while (and (key-locks key) (< (os/clock :monotonic) until)) (ev/sleep 0.02))
  (put key-locks key true)
  (defer (put key-locks key nil)
    (def state (stored-state key))
    (def tokens (when state (get state "tokens")))
    (def current (json-text tokens "access_token"))
    (def refresh-token (json-text tokens "refresh_token"))
    (def client (when refresh-token (state-client state settings)))
    (cond
      (and current (not= current stale-token)) [true]
      (nil? refresh-token) [nil (when current "no refresh token is kept")]
      (nil? client) [nil "no client is kept"]
      (try
        (let [answer (token-request (kept-discovery key url settings) client
                                    [["grant_type" "refresh_token"] ["refresh_token" refresh-token]])]
          (update-stored-state key (fn [kept]
                                     (put kept "tokens" (kept-tokens answer :refresh-token refresh-token
                                                                     :scope (json-text tokens "scope")))
                                     kept))
          [true])
        ([e]
          (unless (and (dictionary? e) (e :oauth)) (propagate e (fiber/current)))
          # A refused grant or client never refreshes: forget the tokens.
          (when (index-of (failure-code e) ["invalid_grant" "invalid_client" "unauthorized_client"])
            (update-stored-state key (fn [kept] (put kept "tokens" nil) kept)))
          [nil (string "refreshing its token failed: " (oauth-text e))])))))

(defn binding-token
  "The access token a request sends: the kept one, refreshed first when it
  is about to expire; nil without one."
  [binding]
  (def key (binding :key))
  (def tokens (get (stored-state key) "tokens"))
  (def token (json-text tokens "access_token"))
  (if (and token (json-text tokens "refresh_token") (tokens-expiring? tokens))
    (do (try (refresh-tokens key (binding :url) (binding :settings) token) ([_] nil))
      (or (json-text (stored-state key) "tokens" "access_token") token))
    token))

(defn binding-kept-token
  "The kept access token as it is, never refreshed: what a session's DELETE
  sends on the way out."
  [binding]
  (try (json-text (stored-state (binding :key)) "tokens" "access_token") ([_] nil)))

(defn binding-unauthorized
  "After STATUS (401 or 403) to a request that sent USED-TOKEN, HEADER its
  WWW-Authenticate: true when the request may go again with another token;
  nil when the server asked for no OAuth or the 403 is not about scope;
  else a sign-in-required failure."
  [binding used-token header status]
  (def name (binding :name))
  (def key (binding :key))
  (def challenge (parse-www-authenticate header))
  (when challenge (note-challenge name challenge))
  (cond
    (= "insufficient_scope" (get challenge :error)) (sign-in-required name :step-up true)
    (not= status 401) nil
    (and (nil? challenge) (nil? used-token) (nil? (stored-state key))) nil
    (let [[refreshed why] (refresh-tokens key (binding :url) (binding :settings) used-token)]
      (or refreshed (sign-in-required name :why why)))))

# ------------------------------------------------------ opening a browser

(defn browser-command
  "The command that shows URL in a browser here, or nil: $BROWSER (its first
  entry; a %s in it stands for URL), else the platform's opener -- on Linux
  and the BSDs only where a desktop is.  Windows names no program: there
  `open-in-browser` hands URL to the shell's open verb (sys/open-target)."
  [url]
  (def browser (string/trim (or (os/getenv "BROWSER") "")))
  (cond
    (not (empty? browser))
    (let [ws (split-words (first (string/split ":" browser)))]
      (unless (empty? ws)
        (if (index-of "%s" ws) (map |(if (= $ "%s") url $) ws) [;ws url])))
    (= :macos (os/which)) ["open" url]
    (= :windows (os/which)) nil
    (or (not (util/blank? (os/getenv "WAYLAND_DISPLAY"))) (not (util/blank? (os/getenv "DISPLAY"))))
    ["xdg-open" url]))

(defn open-in-browser
  "Hand URL to a browser here, detached. => true when one started."
  [url]
  (when (oauth-settings :open-browser)
    (if-let [argv (browser-command url)]
      (try (do (os/spawn argv :p {:in :pipe :out :pipe :err :pipe}) true) ([_] nil))
      (when (= :windows (os/which)) (sys/open-target url)))))

# ------------------------------------------------------------ the sign-in

(def sign-ins "The sign-in in progress per server name." @{})

(defn- close-callback-listener [flow]
  (when-let [l (flow :listener)]
    (put flow :listener nil)
    (try (net/close l) ([_] nil))))

(defn- html-escape [text]
  (->> (string text) (string/replace-all "&" "&amp;") (string/replace-all "<" "&lt;")
       (string/replace-all ">" "&gt;") (string/replace-all "\"" "&quot;")))

(defn- respond-page [conn status text]
  (def body (string "<!doctype html><meta charset=utf-8><title>Nodecode</title><p>" (html-escape text)))
  (:write conn (string "HTTP/1.1 " status " " (case status 200 "OK" 400 "Bad Request" "Not Found")
                       "\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: " (length body)
                       "\r\nConnection: close\r\n\r\n" body)))

(defn redirect-answer
  "[PATH CODE STATE ISS ERROR] a redirect TARGET carries: an address the
  browser landed on, or a request target's path and query."
  [target]
  (def target (string/trim (string target) " \t\r\n<>"))
  (def scheme (string/find "://" target))
  (def start (cond scheme (or (string/find "/" target (+ scheme 3)) (length target))
                   (string/has-prefix? "/" target) 0
                   (or (string/find "/" target) (length target))))
  (def mark (string/find "?" target))
  (def end (or mark (string/find "#" target) (length target)))
  (def query (if mark (string/slice target (inc mark) (or (string/find "#" target mark) (length target))) ""))
  (def params (decode-params query))
  (defn p [name] (let [v (get (find |(= name ($ 0)) params) 1)] (when (and v (not (empty? v))) v)))
  [(if (< start end) (string/slice target start end) "/")
   (p "code") (p "state") (p "iss")
   (when-let [e (p "error")] (or (p "error_description") e))])

(defn- redirect-path [flow] (url-path (flow :redirect-uri)))

(defn- one-line-cap [text n] (util/truncate (string/join (split-words (string/replace-all "\n" " " text)) " ") n))

(defn- serve-callback
  "Answer one connection to FLOW's listener: the browser's redirect answers
  the flow."
  [flow conn]
  (defer (try (net/close conn) ([_] nil))
    (try
      (ev/with-deadline 10
        (def buf @"")
        (while (and (not (string/find "\r\n\r\n" buf)) (< (length buf) 65536) (net/read conn 4096 buf)))
        (def line (string/slice buf 0 (or (string/find "\r\n" buf) (length buf))))
        (def target (or (get (split-words line) 1) ""))
        (def [path code state iss err] (redirect-answer target))
        (cond
          (not= path (redirect-path flow)) (respond-page conn 404 "Not found.")
          (not= state (flow :state))
          (respond-page conn 400 "This answer is not for the sign-in Nodecode started. You can close this tab.")
          err
          (do (put flow :failure (string "the authorization server refused the sign-in: " (one-line-cap err 200)))
            (respond-page conn 200 (string "The sign-in was refused: " (one-line-cap err 200) ". You can close this tab.")))
          code
          (do (put flow :answer [code iss])
            (respond-page conn 200 (string "Nodecode got the answer and finishes signing in to " (flow :name) ". You can close this tab.")))
          (respond-page conn 400 "No authorization code arrived. You can close this tab.")))
      ([_] nil))))

(defn- open-callback-listener
  "[LISTENER PORT] on 127.0.0.1: at PORT, or at a free one when PORT is nil,
  or taken and not REQUIRED. Connections are served by FLOW-REF's flow once
  it is set."
  [port required flow-ref]
  (defn handler [conn]
    (if-let [flow (flow-ref 0)] (serve-callback flow conn) (net/close conn)))
  (defn listen-at [p] (net/server callback-host p handler))
  (def listener
    (if port
      (try (listen-at port)
        ([e] (if required (oauth-fail (string "the callback port " port " is taken")) (listen-at 0))))
      (listen-at 0)))
  [listener (get (net/localname listener) 1)])

(defn- await-answer
  "Wait for FLOW's answer: [CODE ISS]."
  [flow]
  (def deadline (+ (os/clock :monotonic) (oauth-settings :wait-seconds)))
  (var answer nil)
  (while (nil? answer)
    (when (flow :cancelled) (oauth-fail "the sign-in was cancelled" "cancelled"))
    (when-let [f (flow :failure)] (oauth-fail f))
    (set answer (flow :answer))
    (when (and (nil? answer) (> (os/clock :monotonic) deadline))
      (oauth-fail (string "no answer from the browser within " (math/round (/ (oauth-settings :wait-seconds) 60)) " minutes")))
    (when (nil? answer) (ev/sleep 0.05)))
  answer)

(defn check-issuer
  "RFC 9207: a code from another authorization server is never sent to this
  one. Without metadata there is no issuer to compare, so any iss is refused."
  [flow iss]
  (def metadata (get (flow :discovery) "metadata"))
  (def issuer (json-text metadata "issuer"))
  (when (or iss (json-true? metadata "authorization_response_iss_parameter_supported"))
    (unless (and iss issuer (= iss issuer))
      (oauth-fail (string "the answer names the issuer " (or iss "nobody") ", not " (or issuer "this server's"))))))

(defn- keep-sign-in [flow answer]
  (def client (flow :client))
  (update-stored-state (flow :key)
                       (fn [s]
                         (put s "client" (if (= "config" (json-text client "via"))
                                           @{"client_id" (json-text client "client_id") "via" "config"}
                                           client))
                         (put s "discovery" (flow :discovery))
                         (put s "tokens" (kept-tokens answer :scope (flow :scope)))
                         s)))

(defn- finish-sign-in
  "The background half of a sign-in: wait for the answer, exchange its code,
  keep the tokens, run ON-DONE (the server's reconnect), and say how it went
  in a notice."
  [flow]
  (def name (flow :name))
  (try
    (do
      (def [code iss] (await-answer flow))
      (close-callback-listener flow)
      (check-issuer flow iss)
      (def answer (token-request (flow :discovery) (flow :client)
                                 [["grant_type" "authorization_code"] ["code" code]
                                  ["code_verifier" (flow :verifier)] ["redirect_uri" (flow :redirect-uri)]]))
      (when (flow :cancelled) (oauth-fail "the sign-in was cancelled" "cancelled"))
      (keep-sign-in flow answer)
      (put flow :outcome :signed-in)
      (try (organism/notice (string "MCP: signed in to " name "; connecting")) ([_] nil))
      (when-let [done (flow :on-done)] (try (done) ([_] nil))))
    ([e]
      (put flow :outcome (oauth-text e))
      (unless (or (flow :cancelled) (= "cancelled" (failure-code e)))
        (try (organism/notice (string "MCP: sign-in to " name " failed: " (oauth-text e)) :level :warning) ([_] nil)))))
  (close-callback-listener flow)
  (when (= flow (sign-ins name)) (put sign-ins name nil)))

(defn cancel-sign-in
  "End NAME's sign-in in progress, if any. => true when one was."
  [name]
  (when-let [flow (sign-ins name)]
    (put sign-ins name nil)
    (put flow :cancelled true)
    (close-callback-listener flow)
    true))

(defn cancel-all-sign-ins [] (each name (keys sign-ins) (cancel-sign-in name)))

(defn- registered-port
  "The port of a kept registration's redirect, which a new sign-in reuses so
  the registration still serves."
  [client]
  (when (= "dcr" (json-text client "via"))
    (when-let [uri (first (or (json-strings client "redirect_uris") []))]
      (get (oauth-url uri) :port))))

(defn authorization-address
  "The address the operator opens: the authorization request with PKCE
  S256, the state, the scope and the resource."
  [discovery client redirect-uri challenge state scope]
  (def metadata (get discovery "metadata"))
  (def url (endpoint discovery "authorization_endpoint" "/authorize"))
  (when (and (get metadata "response_types_supported")
             (not (index-of "code" (or (json-strings metadata "response_types_supported") []))))
    (oauth-fail "the authorization server hands out no authorization codes"))
  (def methods (json-strings metadata "code_challenge_methods_supported"))
  (when (and methods (not (empty? methods)) (not (index-of "S256" methods)))
    (oauth-fail "the authorization server does not take PKCE S256"))
  # The address goes to the platform's opener, which also starts files and other schemes.
  (unless (and url (http-url? url))
    (oauth-fail (string "the authorization endpoint " url " is not an http(s) address")))
  (with-query url [["response_type" "code"] ["client_id" (json-text client "client_id")]
                   ["code_challenge" challenge] ["code_challenge_method" "S256"]
                   ["redirect_uri" redirect-uri] ["state" state]
                   ;(if scope [["scope" scope]] [])
                   ;(if (and scope (index-of "offline_access" (split-words scope))) [["prompt" "consent"]] [])
                   ;(if-let [r (json-text discovery "resource")] [["resource" r]] [])]))

(defn start-sign-in
  "Begin signing in to the MCP server NAME at URL. => :refreshed when the
  kept refresh token already brought fresh tokens (ON-DONE has run), else
  [ADDRESS REDIRECT-URI OPENED]: the address to open, where the answer is
  awaited, and whether a browser here was handed it. The rest runs on a
  fiber of its own, which runs ON-DONE once the tokens are kept."
  [name url settings &named on-done]
  (cancel-sign-in name)
  (def key (state-key name url))
  (def challenge (last-challenge name))
  (def step-up (= "insufficient_scope" (get challenge :error)))
  (def state (stored-state key))
  (def tokens (when state (get state "tokens")))
  # A kept refresh token signs in again without a browser, unless the server
  # asked for more scope than it grants.
  (if (and (not step-up) (json-text tokens "refresh_token")
           (first (refresh-tokens key url settings (json-text tokens "access_token"))))
    (do (when on-done (on-done)) :refreshed)
    (do
      (def flow-ref @[nil])
      (var listener nil)
      (var handed-off false)
      (defer (unless handed-off (when listener (try (net/close listener) ([_] nil))))
        (try
          (ev/with-deadline (oauth-settings :prepare-seconds)
            (def discovery (discover url :resource-metadata-url (get challenge :resource-metadata)
                                     :auth-server-metadata-url (get settings :auth-server-metadata-url)))
            (def scope (or (merge-scopes (get settings :scope)
                                         (if step-up
                                           (merge-scopes (json-text tokens "scope") (get challenge :scope))
                                           (get challenge :scope)))
                           (merge-scopes (string/join (or (json-strings discovery "scopes_supported") []) " "))))
            (def fixed-port (get settings :callback-port))
            (def [l port] (open-callback-listener (or fixed-port (registered-port (when state (state "client"))))
                                                  fixed-port flow-ref))
            (set listener l)
            (def redirect-uri (string "http://" callback-host ":" port callback-path))
            (def client (choose-client key settings discovery redirect-uri scope))
            (def [verifier challenge-text] (pkce-pair))
            (def oauth-state (fresh-nonce))
            (def address (authorization-address discovery client redirect-uri challenge-text oauth-state scope))
            (def flow @{:name name :url url :key key :settings settings :listener l :port port
                        :redirect-uri redirect-uri :state oauth-state :verifier verifier :client client
                        :discovery discovery :scope scope :address address :on-done on-done})
            (put flow-ref 0 flow)
            (put sign-ins name flow)
            (put flow :fiber (ev/go (fn [] (finish-sign-in flow))))
            (set handed-off true)
            [address redirect-uri (open-in-browser address)])
          ([e]
            (if (= e "deadline expired")
              (oauth-fail (string "the sign-in could not be prepared within " (oauth-settings :prepare-seconds) " s"))
              (propagate e (fiber/current)))))))))

(defn paste-sign-in
  "Hand NAME's sign-in in progress TEXT, the address the browser landed on,
  and wait for the code exchange. => what came of it, one line."
  [name text]
  (def flow (sign-ins name))
  (if (nil? flow)
    (string "no sign-in to " name " is waiting; sign " name " in from /mcp")
    (let [[path code state iss err] (redirect-answer (or text ""))]
      (cond
        (not= path (redirect-path flow))
        (string "that is not the address the sign-in to " name " waits for (" (flow :redirect-uri) "?code=...)")
        (not= state (flow :state)) "that address belongs to another sign-in"
        err (do (put flow :failure (string "the authorization server refused the sign-in: " (one-line-cap err 200)))
              (string "the authorization server refused the sign-in to " name ": " (one-line-cap err 200)))
        (nil? code) "that address carries no authorization code"
        (do (put flow :answer [code iss])
          (var n (* 10 (oauth-settings :paste-wait-seconds)))
          (while (and (pos? n) (nil? (flow :outcome))) (-- n) (ev/sleep 0.1))
          (def outcome (flow :outcome))
          (cond (= outcome :signed-in) (string "signed in to " name "; connecting")
                outcome (string "the sign-in to " name " failed: " outcome)
                (string "the answer reached the sign-in to " name "; it is still finishing")))))))

(defn revoke-tokens
  "Revoke STATE's tokens where the server offers RFC 7009, as best it can."
  [state settings]
  (def discovery (get state "discovery"))
  (def url (when (dictionary? discovery) (json-text discovery "metadata" "revocation_endpoint")))
  (def tokens (get state "tokens"))
  (def client (state-client state settings))
  (when (and url client (dictionary? tokens))
    (secure-endpoint url "revocation endpoint")
    (def saved (oauth-settings :request-seconds))
    (put oauth-settings :request-seconds 5)
    (defer (put oauth-settings :request-seconds saved)
      (each kind ["refresh_token" "access_token"]
        (when-let [token (json-text tokens kind)]
          (def [ps hs] (client-authentication client discovery [["token" token] ["token_type_hint" kind]]
                                              {"content-type" "application/x-www-form-urlencoded"}))
          (try (oauth-request "POST" url :headers hs :content (encode-params ps)) ([_] nil)))))))

(defn forget-sign-in
  "Forget what the server NAME at URL keeps -- its client and tokens --
  revoking the tokens where the server offers that. => true when something
  was kept."
  [name url settings]
  (cancel-sign-in name)
  (def key (state-key name url))
  (when-let [state (stored-state key)]
    (try (revoke-tokens state settings) ([_] nil))
    (update-stored-state key (fn [_] nil))
    true))
