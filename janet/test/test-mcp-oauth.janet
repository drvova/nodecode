# test-mcp-oauth.janet -- the mcp cell's OAuth sign-in against a local mock
# authorization server and MCP server: discovery, registration, the
# metadata document, PKCE, the loopback redirect, a pasted address, the
# token store, refresh before expiry and after a 401, a dead grant, logout
# with revocation, and oauth: false.
#
# SPDX-License-Identifier: MIT
#
# Ported from the oauth tests of nodecode-mcp in the cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-mcp/test/oauth-test.lisp, MIT).

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/http)
(import /nodecode/sys)

(def home (scratch-home "mcp-oauth"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def lock (store/try-own (util/path-join home "history.jsonl")))
(boot/start (util/path-join home "history.jsonl"))
(cells/install "mcp")

(defn m [name]
  (def e (get (get-in cells/state [:cells "mcp" :env]) (symbol name)))
  (unless e (error (string "the mcp cell has no " name)))
  (if (e :ref) ((e :ref) 0) (e :value)))

(var store-n 0)
(defn fresh-store []
  (def d (util/path-join home (string "oauth-" (++ store-n))))
  (util/mkdirp d)
  (put (m "settings") :log-directory d)
  (put (m "oauth-settings") :store-path (util/path-join d "oauth.json"))
  (put (m "oauth-settings") :open-browser false)
  (util/path-join d "oauth.json"))

# ------------------------------------------------------------ the fixture

(defn- b64url [bytes]
  (string/trimr (string/replace-all "/" "_" (string/replace-all "+" "-" (util/base64-encode bytes))) "="))

(defn- form [body] (tabseq [[k v] :in ((m "decode-params") body)] k v))

(defn oauth-fixture
  "An authorization server and an MCP server in one. OPTS: :mode (:dcr,
  :both, :confidential), :ttl, :tamper, :issuer-path, :no-prm."
  [&opt opts]
  (def opts (or opts {}))
  (def fx @{:events @[] :access @{} :refresh @{} :codes @{} :n 0})
  (defn event [kind & kv] (array/push (fx :events) (table :kind kind ;kv)))
  (defn base [] (string "http://127.0.0.1:" (fx :port)))
  (defn issuer [] (if (opts :no-prm) (string (base) "/") (string (base) (or (opts :issuer-path) ""))))
  (defn fresh [prefix] (string prefix (++ (fx :n)) "-" (util/hex (sys/random-bytes 4))))
  (defn respond [conn status headers body]
    (def hs @"")
    (eachp [k v] headers (buffer/push hs k ": " v "\r\n"))
    (:write conn (string "HTTP/1.1 " status " X\r\n" hs "Content-Length: " (length body) "\r\nConnection: close\r\n\r\n" body)))
  (defn json-answer [conn status v] (respond conn status {"Content-Type" "application/json"} (json/encode v)))
  (defn metadata []
    (def mode (or (opts :mode) :dcr))
    (def md @{"issuer" (issuer) "authorization_endpoint" (string (base) "/authorize")
              "token_endpoint" (string (base) "/token") "revocation_endpoint" (string (base) "/revoke")
              "response_types_supported" @["code"] "code_challenge_methods_supported" @["S256"]
              "token_endpoint_auth_methods_supported" (if (= mode :confidential) @["client_secret_basic"] @["none"])})
    (unless (= mode :cimd) (put md "registration_endpoint" (string (base) "/register")))
    (when (index-of mode [:both :cimd]) (put md "client_id_metadata_document_supported" true))
    md)
  (defn issue [scope]
    (def access (fresh "at-"))
    (def refresh (fresh "rt-"))
    (put (fx :access) access (if (opts :ttl) (+ (os/clock :monotonic) (opts :ttl)) math/inf))
    (put (fx :refresh) refresh true)
    (def answer @{"access_token" access "refresh_token" refresh "token_type" "Bearer" "scope" (or scope "mcp:tools")})
    (when (opts :ttl) (put answer "expires_in" (opts :ttl)))
    answer)
  (defn mcp-reply [conn msg]
    (def id (msg "id"))
    (defn reply [result] (json-answer conn 200 @{"jsonrpc" "2.0" "id" id "result" result}))
    (case (msg "method")
      "initialize" (reply @{"protocolVersion" "2025-06-18" "serverInfo" @{"name" "oauth-fixture" "version" "1"}})
      "tools/list" (reply @{"tools" @[@{"name" "echo" "description" "Echo" "inputSchema"
                                        @{"type" "object" "properties" @{"message" @{"type" "string"}}}}]})
      "tools/call" (reply @{"content" @[@{"type" "text" "text" (string "echo: " (get-in msg ["params" "arguments" "message"]))}]})
      (json-answer conn 200 @{"jsonrpc" "2.0" "id" id "error" @{"code" -32601 "message" "nope"}})))
  (defn handler [conn]
    (defer (:close conn)
      (def buf @"")
      (while (and (not (string/find "\r\n\r\n" buf)) (:read conn 4096 buf)))
      (def cut (string/find "\r\n\r\n" buf))
      (def lines (string/split "\r\n" (string/slice buf 0 cut)))
      (def [method target] (string/split " " (first lines)))
      (def headers (tabseq [l :in (slice lines 1) :let [i (string/find ":" l)] :when i]
                     (string/ascii-lower (string/slice l 0 i)) (string/trim (string/slice l (inc i)))))
      (def len (scan-number (get headers "content-length" "0")))
      (def body (buffer/slice buf (+ cut 4)))
      (while (< (length body) len) (:read conn (- len (length body)) body))
      (def body (string body))
      (def q (string/find "?" target))
      (def path (if q (string/slice target 0 q) target))
      (def query (if q (form (string/slice target (inc q))) @{}))
      (def challenge (if (opts :no-prm) "Bearer" (string "Bearer resource_metadata=\"" (base) "/.well-known/oauth-protected-resource/mcp\", scope=\"mcp:tools\"")))
      (cond
        (= path "/mcp")
        (if (= method "DELETE") (respond conn 200 {} "")
          (let [auth (get headers "authorization")
                token (when (and auth (string/has-prefix? "Bearer " auth)) (string/slice auth 7))
                expiry (get (fx :access) token)]
            (cond
              (nil? token) (do (event :mcp :auth :none) (respond conn 401 {"WWW-Authenticate" challenge "Content-Type" "application/json"} `{"error":"invalid_token"}`))
              (nil? expiry) (do (event :mcp :auth :invalid) (respond conn 401 {"WWW-Authenticate" (string challenge ", error=\"invalid_token\"")} `{"error":"invalid_token"}`))
              (< expiry (os/clock :monotonic)) (do (event :mcp :auth :expired) (respond conn 401 {"WWW-Authenticate" (string challenge ", error=\"invalid_token\"")} `{"error":"invalid_token"}`))
              (let [msg (json/decode body)]
                (event :mcp :auth :ok :method (msg "method"))
                (if (nil? (msg "id")) (respond conn 202 {} "") (mcp-reply conn msg))))))
        (= path "/.well-known/oauth-protected-resource/mcp")
        (if (opts :no-prm) (respond conn 404 {} "")
          (do (event :prm :served true)
            (json-answer conn 200 @{"resource" (string (base) "/mcp") "authorization_servers" @[(issuer)]
                                    "scopes_supported" @["mcp:tools"]})))
        (= path (string "/.well-known/oauth-authorization-server" (if (opts :no-prm) "" (or (opts :issuer-path) ""))))
        (do (event :as-metadata) (json-answer conn 200 (metadata)))
        (= path "/register")
        (let [req (json/decode body)
              client-id (fresh "client-")
              answer @{"client_id" client-id "redirect_uris" (req "redirect_uris")}]
          (event :register :auth-method (req "token_endpoint_auth_method") :redirects (req "redirect_uris"))
          (when (= (opts :mode) :confidential)
            (put answer "client_secret" "s3cret-of-client")
            (put answer "token_endpoint_auth_method" "client_secret_basic"))
          (json-answer conn 201 answer))
        (= path "/authorize")
        (let [code (fresh "code-")]
          (event :authorize :client-id (query "client_id") :ccm (query "code_challenge_method") :scope (query "scope")
                 :resource (query "resource") :redirect (query "redirect_uri"))
          (put (fx :codes) code {:challenge (query "code_challenge") :redirect (query "redirect_uri") :scope (query "scope")})
          (respond conn 302 {"Location" (string (query "redirect_uri") "?code=" code "&state="
                                                (if (opts :tamper) "forged" (query "state")))} ""))
        (= path "/token")
        (let [p (form body)
              grant (p "grant_type")
              basic (get headers "authorization")]
          (def ev @{:kind :token :grant grant :resource (p "resource")
                    :client-auth (if (and basic (string/has-prefix? "Basic " basic)) "basic" "none")})
          (array/push (fx :events) ev)
          (case grant
            "authorization_code"
            (let [c (get (fx :codes) (p "code"))]
              (cond
                (nil? c) (json-answer conn 400 @{"error" "invalid_grant"})
                (not= (c :challenge) (b64url (sys/sha256 (p "code_verifier")))) (do (put ev :pkce "bad") (json-answer conn 400 @{"error" "invalid_grant"}))
                (do (put (fx :codes) (p "code") nil) (put ev :pkce "ok") (put ev :ok true)
                  (def answer (issue (c :scope)))
                  (put ev :access (answer "access_token")) (put ev :refresh (answer "refresh_token"))
                  (json-answer conn 200 answer))))
            "refresh_token"
            (if (get (fx :refresh) (p "refresh_token"))
              (let [answer (issue nil)]
                (put (fx :refresh) (p "refresh_token") nil)
                (put ev :ok true) (put ev :access (answer "access_token")) (put ev :refresh (answer "refresh_token"))
                (json-answer conn 200 answer))
              (json-answer conn 400 @{"error" "invalid_grant" "error_description" "the grant is gone"}))
            (json-answer conn 400 @{"error" "unsupported_grant_type"})))
        (= path "/revoke")
        (do (event :revoke :hint ((form body) "token_type_hint")) (respond conn 200 {} ""))
        (respond conn 404 {} "not found"))))
  (def srv (net/server "127.0.0.1" 0 handler))
  (put fx :server srv)
  (put fx :port (get (net/localname srv) 1))
  (put fx :resource (string "http://127.0.0.1:" (fx :port) "/mcp"))
  fx)

(defn events [fx kind] (filter |(= kind ($ :kind)) (fx :events)))
(defn grants [fx grant] (length (filter |(and (= grant ($ :grant)) ($ :ok)) (events fx :token))))

(defn start [fx & pairs]
  ((m "start-cell") @{"servers" @{"remote" (merge @{"url" (fx :resource) "timeout_ms" 5000} (table ;pairs))}}))
(defn stop [] ((m "stop-cell")))
(defn server [] ((m "find-server") "remote"))
(defn wait-settled []
  (def s (server))
  (wait-until |(and (not (index-of (s :state) [:connecting :disconnected])) (s :settled)) 10)
  (s :state))
(defn await-state [state]
  (def s (server))
  (wait-until |(and (= state (s :state)) (s :settled)) 10)
  (s :state))
(defn slash [args] (cells/run-command "mcp" args "s1"))
(defn sign-in-address [] (get-in (m "sign-ins") ["remote" :address]))

(defn browse
  "Visit ADDRESS as a person who approves: the status of the loopback page
  once the redirect is followed, or (FOLLOW false) where the browser lands."
  [address &opt follow]
  (default follow true)
  (def r (http/request {:url address :timeout 5}))
  (def location (get-in r [:headers "location"]))
  (cond (not= 302 (r :status)) (r :status)
        (not follow) location
        ((http/request {:url location :timeout 5}) :status)))

(defn sign-in []
  (def answer (slash "login remote"))
  (browse (sign-in-address))
  answer)

(defn mode-of [path] (band 8r777 (os/stat path :int-permissions)))

# ------------------------------------------------------------------ units

(deftest "pkce: RFC 7636's S256 example"
  (check (= "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
            ((m "base64url") (sys/sha256 "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"))))
  (def [verifier challenge] ((m "pkce-pair")))
  (check (<= 43 (length verifier) 128) "a verifier is 43 to 128 characters")
  (check (= challenge ((m "base64url") (sys/sha256 verifier)))))

(deftest "a Bearer challenge is read"
  (def c ((m "parse-www-authenticate")
          `Bearer realm="mcp", error="invalid_token", resource_metadata="https://x.example/.well-known/oauth-protected-resource/mcp", scope="a b"`))
  (check (= "https://x.example/.well-known/oauth-protected-resource/mcp" (c :resource-metadata)))
  (check (= "a b" (c :scope)))
  (check (= "invalid_token" (c :error)))
  (check (nil? ((m "parse-www-authenticate") `Basic realm="x"`)) "another scheme is no challenge")
  (check (nil? (((m "parse-www-authenticate") `Bearer scope=""`) :scope)) "an empty value is absent")
  (check (= "insufficient_scope" (((m "parse-www-authenticate") "Bearer error=insufficient_scope") :error))))

(deftest "discovery paths, the resource and secure endpoints"
  (check (deep= ["https://as.example/.well-known/oauth-authorization-server/tenant1"
                 "https://as.example/.well-known/openid-configuration/tenant1"
                 "https://as.example/tenant1/.well-known/openid-configuration"]
                ((m "authorization-server-candidates") "https://as.example/tenant1")))
  (check (deep= ["https://as.example/.well-known/oauth-authorization-server"
                 "https://as.example/.well-known/openid-configuration"]
                ((m "authorization-server-candidates") "https://as.example/")))
  (check (deep= ["https://mcp.example/.well-known/oauth-protected-resource/v1/mcp"
                 "https://mcp.example/.well-known/oauth-protected-resource"]
                ((m "resource-metadata-candidates") "https://mcp.example/v1/mcp")))
  (check (= "https://mcp.example/v1" ((m "select-resource") "https://mcp.example/v1/mcp" @{"resource" "https://mcp.example/v1"})))
  (def refused (try ((m "select-resource") "https://mcp.example/mcp" @{"resource" "https://evil.example/mcp"}) ([e] (e :detail))))
  (check (string/find "does not cover" refused))
  (check (string/find "is not https" (try ((m "secure-endpoint") "http://as.example/token" "token endpoint") ([e] (e :detail)))))
  (check (= "http://127.0.0.1:9/token" ((m "secure-endpoint") "http://127.0.0.1:9/token" "token endpoint"))))

(deftest "an entry's oauth settings"
  (defn spec [& pairs] ((m "parse-server-entry") "r" (merge @{"url" "https://h/mcp"} (table ;pairs))))
  (check (deep= @{} ((spec) :oauth)) "an entry without oauth signs in by default")
  (check ((m "oauth-enabled?") (spec)))
  (check (= :off ((spec "oauth" false) :oauth)) "oauth: false turns it off")
  (check (not ((m "oauth-enabled?") (spec "oauth" false))))
  (check (not ((m "oauth-enabled?") (spec "headers" @{"Authorization" "Bearer x"}))))
  (def s ((spec "oauth" @{"client_id" "abc" "scope" "read" "callback_port" 33418 "client_registration" "dcr"}) :oauth))
  (check (= "abc" (s :client-id)))
  (check (= "read" (s :scope)))
  (check (= 33418 (s :callback-port)))
  (check (= :dcr (s :client-registration)))
  (check (string/find "client_registration" ((spec "oauth" @{"client_registration" "magic"}) :refusal)))
  (check (string/find "oauth must be" ((spec "oauth" "yes") :refusal))))

(deftest "a pasted address is read wherever it starts"
  (def ra (m "redirect-answer"))
  (check (deep= ["/callback" "c1" "s1" nil nil] (ra "http://127.0.0.1:4000/callback?code=c1&state=s1")))
  (check (deep= ["/callback" "c1" "s1" nil nil] (ra "127.0.0.1:4000/callback?code=c1&state=s1")) "no scheme")
  (check (= "access_denied" (get (ra "/callback?error=access_denied&state=s") 4))))

# ------------------------------------------------------ the sign-in, end to end

(deftest "a 401 names the sign-in, and nothing starts on its own"
  (fresh-store)
  (def fx (oauth-fixture))
  (start fx)
  (check (= :error (wait-settled)) "a 401 fails the connect")
  (check (string/find "remote needs a sign-in: sign remote in from /mcp" ((server) :error)))
  (check (string/find "sign remote in from /mcp" (slash "status")))
  (check (empty? (events fx :prm)) "a connect never starts a sign-in on its own")
  (stop)
  (:close (fx :server)))

(deftest "signs in by registration: PKCE, the resource, the loopback"
  (def store (fresh-store))
  (def fx (oauth-fixture {:mode :dcr}))
  (start fx)
  (wait-settled)
  (def answer (slash "login remote"))
  (check (string/find "Sign in to remote in a browser: http://127.0.0.1:" answer) "the answer is the address to open")
  (check (string/find "Paste where the browser landed" answer))
  (check (= 200 (browse (sign-in-address))) "the loopback takes the browser's answer")
  (check (= :ready (await-state :ready)) "signed in, the server connects")
  (check (= "echo: hi" ((m "call") "remote" "echo" :message "hi")) "and its tools answer")
  (def register (first (events fx :register)))
  (def authorize (first (events fx :authorize)))
  (def code (find |(= "authorization_code" ($ :grant)) (events fx :token)))
  (check (get (first (events fx :prm)) :served) "the 401's resource metadata is read")
  (check (= "none" (register :auth-method)) "it registers as a public client")
  (check (= "S256" (authorize :ccm)) "with PKCE S256")
  (check (= "mcp:tools" (authorize :scope)) "asking the challenge's scope")
  (check (= (fx :resource) (authorize :resource)) "and the RFC 8707 resource")
  (check (and code (code :ok) (= "ok" (code :pkce))) "the code exchange proves the verifier")
  (check (= (fx :resource) (code :resource)) "for the same resource")
  (check (= 8r600 (mode-of store)) "the kept sign-in is the owner's alone")
  (each e (events fx :token)
    (each token [(e :access) (e :refresh)]
      (when token
        (check (not (string/find token ((m "status")))) "no token in the status")
        (check (not (string/find token (slash "status"))) "nor in /mcp status"))))
  (stop)
  (:close (fx :server)))

(deftest "prefers the metadata document"
  (fresh-store)
  (def fx (oauth-fixture {:mode :both}))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (check (empty? (events fx :register)) "offered both, it does not register")
  (check (= "https://nodecode.ai/oauth/client.json" ((first (events fx :authorize)) :client-id)))
  (stop)
  (:close (fx :server)))

(deftest "refreshes a token about to expire"
  (fresh-store)
  (def fx (oauth-fixture {:ttl 2}))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (ev/sleep 2.5)
  (check (= "echo: later" ((m "call") "remote" "echo" :message "later")) "an expired token is refreshed")
  (check (pos? (grants fx "refresh_token")) "by the refresh grant")
  (check (not (find |(= :expired ($ :auth)) (events fx :mcp))))
  (check (= 1 (length (events fx :authorize))) "and never a second browser")
  (stop)
  (:close (fx :server)))

(deftest "refreshes a refused token and sends again"
  (fresh-store)
  (def fx (oauth-fixture))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (table/clear (fx :access))
  (def before (grants fx "refresh_token"))
  (check (= "echo: retried" ((m "call") "remote" "echo" :message "retried")))
  (check (= (inc before) (grants fx "refresh_token")) "with one refresh")
  (check (find |(= :invalid ($ :auth)) (events fx :mcp)))
  (check (= 1 (length (events fx :authorize))) "and never a second browser")
  (stop)
  (:close (fx :server)))

(deftest "a dead grant asks for a sign-in and forgets the tokens"
  (fresh-store)
  (def fx (oauth-fixture))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (table/clear (fx :access))
  (table/clear (fx :refresh))
  (def text (try (do ((m "call") "remote" "echo" :message "x") "no error") ([e] (string e))))
  (check (string/find "needs a sign-in: sign remote in from /mcp" text))
  (check (nil? (get ((m "stored-state") ((m "state-key") "remote" (fx :resource))) "tokens")))
  (stop)
  (:close (fx :server)))

(deftest "refuses an answer of another state"
  (fresh-store)
  (def fx (oauth-fixture {:tamper true}))
  (start fx)
  (wait-settled)
  (slash "login remote")
  (check (= 400 (browse (sign-in-address))) "the listener refuses it")
  (ev/sleep 0.3)
  (check (zero? (grants fx "authorization_code")) "and exchanges no code")
  (check (sign-in-address) "the sign-in still waits for its own answer")
  (stop)
  (check (nil? (sign-in-address)) "stop cancels it")
  (:close (fx :server)))

(deftest "a pasted address finishes the sign-in"
  (fresh-store)
  (def fx (oauth-fixture))
  (start fx)
  (wait-settled)
  (slash "login remote")
  (def landed (browse (sign-in-address) false))
  (check (string/find "/callback?code=" landed) "the browser lands on the loopback address")
  (def forged (peg/replace ~(* "state=" (some (if-not "&" 1))) "state=forged" landed))
  (check (string/find "another sign-in" ((m "login") "remote" forged)))
  (check (= "signed in to remote; connecting" ((m "login") "remote" landed)) "the address pasted back signs in")
  (check (= :ready (await-state :ready)))
  (check (= "echo: pasted" ((m "call") "remote" "echo" :message "pasted")))
  (stop)
  (:close (fx :server)))

(deftest "authenticates a registered secret"
  (fresh-store)
  (def fx (oauth-fixture {:mode :confidential}))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)) "a registration that issues a secret signs in")
  (check (= "basic" ((find |(= "authorization_code" ($ :grant)) (events fx :token)) :client-auth)))
  (check (not (string/find "s3cret-of-client" ((m "status")))) "the secret never shows")
  (stop)
  (:close (fx :server)))

(deftest "an issuer with a path, and a server with no resource metadata"
  (fresh-store)
  (def fx (oauth-fixture {:issuer-path "/tenant1"}))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)) "an issuer with a path signs in")
  (stop)
  (:close (fx :server))
  (fresh-store)
  (def fx2 (oauth-fixture {:no-prm true}))
  (start fx2)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (check (nil? ((first (events fx2 :authorize)) :resource)) "and no resource is asked for")
  (stop)
  (:close (fx2 :server)))

(deftest "a fresh start reconnects from the store"
  (fresh-store)
  (def fx (oauth-fixture {:ttl 1}))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (stop)
  (ev/sleep 1.5)
  (start fx)
  (check (index-of (wait-settled) [:ready :idle]))
  (check (= "echo: again" ((m "call") "remote" "echo" :message "again")) "a new start connects from the kept sign-in")
  (check (= 1 (length (events fx :authorize))) "with no browser")
  (check (string/find "signed in again with the kept refresh token" (slash "login remote"))
         "login with a live refresh token needs no browser")
  (stop)
  (:close (fx :server)))

(deftest "logout forgets and revokes"
  (fresh-store)
  (def fx (oauth-fixture))
  (start fx)
  (wait-settled)
  (sign-in)
  (check (= :ready (await-state :ready)))
  (check (= "MCP: remote: signed out; its tokens are forgotten" (slash "logout remote")))
  (check (not (empty? (events fx :revoke))) "the tokens are revoked")
  (check (nil? ((m "stored-state") ((m "state-key") "remote" (fx :resource)))) "and forgotten")
  (check (= :error (await-state :error)) "the server asks for a sign-in again")
  (check (= "MCP: remote: no sign-in is kept" (slash "logout remote")))
  (stop)
  (:close (fx :server)))

(deftest "oauth: false keeps a 401 a 401"
  (fresh-store)
  (def fx (oauth-fixture))
  (start fx "oauth" false)
  (check (= :error (wait-settled)))
  (check (string/find "HTTP 401" ((server) :error)) "the status is named")
  (check (string/find "oauth: false" (slash "login remote")) "and login says why it does not sign in")
  (check (empty? (events fx :prm)) "no discovery starts")
  (stop)
  (:close (fx :server)))

(finish)
