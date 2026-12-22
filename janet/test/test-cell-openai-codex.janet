# test-cell-openai-codex.janet -- the openai-codex cell end to end: the
# browser sign-in through its loopback callback and a pasted address, the
# kept entry, its refresh, the credential order, the account's catalogue,
# and real rounds on the Codex wire, against a local server standing in for
# OpenAI and the ChatGPT backend. Nothing reaches the network.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/account)
(import /nodecode/json)
(import /nodecode/http)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)
(import /nodecode/organism)
(import /nodecode/sys)

(def home (scratch-home "cell-openai-codex"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "OPENAI_CODEX_OAUTH_TOKEN" nil)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(defn jwt [claims]
  (string (signin/base64url (json/encode {"alg" "none"})) "." (signin/base64url (json/encode claims)) ".sig"))

(def access-1 (jwt {"https://api.openai.com/auth" {"chatgpt_account_id" "acct-7" "chatgpt_plan_type" "Pro"
                                                   "chatgpt_data_residency" "eu"}
                    "https://api.openai.com/profile" {"email" " Op@Example.com "}
                    "exp" (+ (os/time) 3600)}))
(def access-2 (jwt {"https://api.openai.com/auth" {"chatgpt_account_id" "acct-7"} "exp" (+ (os/time) 7200)}))

(def answers @{:refresh-status 200})
(def sse-done
  (string "data: " (json/encode {"type" "response.output_text.delta" "item_id" "m1" "output_index" 0 "delta" "ok"}) "\n\n"
          "data: " (json/encode {"type" "response.output_item.done" "output_index" 0
                                 "item" {"type" "message" "content" [{"type" "output_text" "text" "ok"}]}}) "\n\n"
          "data: " (json/encode {"type" "response.done" "response" {"status" "completed"
                                                                    "usage" {"input_tokens" 5 "output_tokens" 1}}}) "\n\n"))
(var round-count 0)

(def server
  (stub-http/start
    (fn [req]
      (def form (signin/query-params (req :body)))
      (cond
        (= (req :path) "/oauth/token")
        (case (form "grant_type")
          "authorization_code"
          {:status 200 :body (json/encode {"access_token" access-1 "refresh_token" "rt-2" "expires_in" 3600
                                           "id_token" (jwt {"sub" "x"})})}
          "refresh_token"
          (if (= 200 (answers :refresh-status))
            {:status 200 :body (json/encode {"access_token" access-2 "refresh_token" "rt-3" "expires_in" 3600})}
            {:status 400 :body (json/encode {"error" "invalid_grant" "error_description" "Refresh token expired"})})
          {:status 400 :body "{}"})
        (= (req :path) "/backend-api/codex/models")
        {:status 200 :body (json/encode {"models" [{"slug" "gpt-6.1-sol" "display_name" "GPT-6.1 Sol" "visibility" "list"
                                                    "context_window" 272000 "minimal_client_version" "0.150.0"
                                                    "supported_reasoning_levels" [{"effort" "low"} {"effort" "high"}]
                                                    "input_modalities" ["text" "image"]}
                                                   {"slug" "gpt-7-nova" "display_name" "GPT-7 Nova" "visibility" "list"
                                                    "context_window" 400000 "minimal_client_version" "0.170.2"}
                                                   {"slug" "gpt-secret" "visibility" "hide"}]})}
        (= (req :path) "/backend-api/codex/responses")
        (do (++ round-count)
          (if-let [s (answers :stream)]
            {:status 200 :headers {"content-type" "text/event-stream"} :body s}
            {:status 200 :headers {"content-type" "text/event-stream"
                                   "x-codex-turn-state" (string "ts-" round-count) "x-models-etag" "etag-1"}
             :body sse-done}))
        {:status 404 :body "no"}))))

(def cell (cells/install "openai-codex"))
(defn env [] (get-in cells/state [:cells "openai-codex" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["openai-codex"] nil)
  (config/set-in! ["openai-codex"] {"base_url" (string (server :url) "/backend-api")})
  (cells/reload-cell "openai-codex")
  (def ep (cell-fn "endpoints"))
  (put ep :authorize "https://auth.openai.com/oauth/authorize")
  (put ep :token (string (server :url) "/oauth/token"))
  (put ep :listing (string (server :url) "/backend-api/codex"))
  (put ep :callback-port 0)
  (get-in cells/state [:cells "openai-codex" :status]))

(defn run [line] (cells/command-answer "openai-codex" line nil))
(defn spec [] (get (provider/providers) "openai-codex"))
(defn local-get [port path] (http/request {:url (string "http://127.0.0.1:" port path) :timeout 5}))
(defn notice-text [] (get-in organism/state [:notices "openai-codex" :text]))

(defn round [&opt model effort session messages]
  (def t (provider/target {"provider" "openai-codex" "model" (or model "gpt-6.1-sol") "effort" (or effort "high")}))
  (put t "key" (provider/credential "openai-codex" (t "spec")))
  (when session (put t "session" session))
  (def r (provider/stream-once t "sys" (or messages [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}]) []
                               (fn [_]) :session session))
  (def req (last (server :requests)))
  [r req (json/decode (req :body))])

(deftest "the cell installs and registers openai-codex on its own dialect"
  (check (= :loaded (start)) (get-in cells/state [:cells "openai-codex" :error]))
  (def s (spec))
  (check s "openai-codex is a provider")
  (check (= "openai-codex-responses" (s "sdk")))
  (check (provider/dialects "openai-codex-responses") "its dialect is registered")
  (check (= (string (server :url) "/backend-api/codex") (s "base_url")) "the base gains /codex")
  (check (find |(= "gpt-6.1-sol" ($ "id")) (s "models")) "the bundled models")
  (check (not (find |(= "gpt-image-2" ($ "id")) (s "models"))) "the image model is no turn's")
  (check (not (index-of "openai-codex" (provider/connected-provider-ids))) "not connected before a sign-in"))

(deftest "the base follows the section: root, /codex or /codex/responses"
  (def codex-base (cell-fn "codex-base"))
  (check (= "https://relay.example/backend-api/codex" (codex-base "https://relay.example/backend-api/")))
  (check (= "https://relay.example/codex" (codex-base "https://relay.example/codex")))
  (check (= "https://relay.example/codex" (codex-base "https://relay.example/codex/responses"))))

(deftest "the token's claims name the account, the email, the plan and the residency"
  (def [account email plan] ((cell-fn "token-profile") access-1))
  (check (= "acct-7" account))
  (check (= "op@example.com" email) "the email lower-cased and trimmed")
  (check (= "pro" plan))
  (check (= "eu" ((cell-fn "token-residency") access-1)))
  (check (nil? (get ((cell-fn "token-profile") "a.b") 0)) "a malformed token names nobody"))

(deftest "the authorization address is omp's"
  (def [verifier challenge] ((cell-fn "pkce")))
  (check (= 128 (length verifier)) "96 random bytes, base64url")
  (check (= challenge (signin/base64url (sys/sha256 verifier))))
  (def url ((cell-fn "authorize-url") "st-1" challenge "http://localhost:1455/auth/callback"))
  (def q (signin/query-params url))
  (check (string/has-prefix? "https://auth.openai.com/oauth/authorize?client_id=app_EMoamEEZ73f0CkXaXp7hrann&" url) url)
  (check (= "http://localhost:1455/auth/callback" (q "redirect_uri")))
  (check (= "openid profile email offline_access api.connectors.read api.connectors.invoke" (q "scope")))
  (check (= "S256" (q "code_challenge_method")))
  (check (= "st-1" (q "state")))
  (check (= "true" (q "codex_cli_simplified_flow")))
  (check (= "true" (q "id_token_add_organizations")))
  (check (= "codex_cli_rs" (q "originator"))))

(deftest "no sign-in and no token: a probe reads no credential and a round is refused"
  (check (= "public" (provider/credential "openai-codex" (spec))) "never OPENAI_API_KEY")
  (def r (try (round) ([e] e)))
  (check (and (dictionary? r) (string/find "not signed in; sign in from /openai-codex" (r :provider-error)))
         (string/format "%j" r)))

(var login-port nil)
(var login-state nil)

(deftest "/openai-codex login signs in through the loopback callback"
  (account/save-provider-api-key "openai" "sk-kept")
  (def a (run "login"))
  (check (a :dialog) "the panel rides the answer")
  (check (string/find "Open this address" (a :text)) (a :text))
  (def url (first (filter |(string/has-prefix? "https://" $) (string/split "\n" (a :text)))))
  (def q (signin/query-params url))
  (def redirect (q "redirect_uri"))
  (check (peg/match ~(* "http://localhost:" (some (range "09")) "/auth/callback" -1) redirect) redirect)
  (set login-port (scan-number (string/slice redirect (length "http://localhost:") (string/find "/auth" redirect))))
  (set login-state (q "state"))
  (check (= (a :text) ((run "login") :text)) "a waiting sign-in answers its address again")
  (check (= 404 ((local-get login-port "/elsewhere") :status)) "only the callback path answers")
  (check (= 400 ((local-get login-port "/auth/callback?code=c-1&state=forged") :status)) "a forged state is refused")
  (check (= 200 ((local-get login-port (string "/auth/callback?code=c-1&state=" login-state)) :status)))
  (check (wait-until |(signin/entry "openai-codex") 5) "the token is kept")
  (def ex (find |(= "/oauth/token" ($ :path)) (server :requests)))
  (def form (signin/query-params (ex :body)))
  (check (= "authorization_code" (form "grant_type")))
  (check (= "app_EMoamEEZ73f0CkXaXp7hrann" (form "client_id")))
  (check (= "c-1" (form "code")))
  (check (= redirect (form "redirect_uri")))
  (check (= (q "code_challenge") (signin/base64url (sys/sha256 (form "code_verifier")))) "the verifier matches")
  (def e (signin/entry "openai-codex"))
  (check (= access-1 (e "access_token")))
  (check (= "rt-2" (e "refresh_token")))
  (check (<= (math/abs (- (e "expires_at") (+ (os/time) 3600))) 5))
  (check (= "acct-7" (e "account_id")))
  (check (= "op@example.com" (e "email")))
  (check (= "acct-7" (e "org_id")))
  (check (= "pro" (e "org_name")))
  (check (= 36 (length (e "installation_id"))))
  (check (= "sk-kept" (get-in (config/auth) ["api_keys" "openai" "key"])) "every other field of auth.json kept")
  (check (wait-until |(and (notice-text) (string/find "signed in as op@example.com (pro)" (notice-text))) 2) (notice-text))
  (check (index-of "openai-codex" (provider/connected-provider-ids)) "connected once signed in")
  (check (string/find "signed in as op@example.com (pro), workspace acct-7" ((run "status") :text))))

(deftest "a pasted address finishes a waiting sign-in"
  (signin/update-entry "openai-codex" {"installation_id" "inst-1"})
  (def a (run "login"))
  (def url (first (filter |(string/has-prefix? "https://" $) (string/split "\n" (a :text)))))
  (def st ((signin/query-params url) "state"))
  (check (string/find "another sign-in" ((run "code http://localhost:1455/auth/callback?code=c-9&state=other") :text)))
  (check (string/find "no authorization code" ((run "code   ") :text)))
  (def before (length (server :requests)))
  (check (string/find "code received" ((run (string "code http://localhost:1455/auth/callback?code=c-9&state=" st)) :text)))
  (check (wait-until |(> (length (server :requests)) before) 5))
  (check (wait-until |(nil? (signin/waiting "openai-codex")) 5))
  (def form (signin/query-params ((last (server :requests)) :body)))
  (check (= "c-9" (form "code")))
  (check (= "inst-1" ((signin/entry "openai-codex") "installation_id")) "a new sign-in keeps the installation id"))

(deftest "a callback port that cannot be had is said, and nothing waits"
  # an address this machine does not hold stands in for a port another
  # process holds: the listen fails either way
  (put (cell-fn "endpoints") :callback-host "192.0.2.1")
  (put (cell-fn "endpoints") :callback-port 1455)
  (def a ((run "login") :text))
  (check (string/find "OAuth callback port 1455 is in use" a) a)
  (check (string/find "openai-codex-device" a) "the device sign-in is named")
  (check (nil? (signin/waiting "openai-codex")))
  (put (cell-fn "endpoints") :callback-host "127.0.0.1")
  (put (cell-fn "endpoints") :callback-port 0))

(deftest "a round goes to the Codex backend the Codex way"
  (def [r req body] (round "gpt-6.1-sol" "high" "sess-1"))
  (def hs (req :headers))
  (check (= "ok" (get-in r ["content" 0 "text"])) (string/format "%j" r))
  (check (= "completed" (r "stop_reason")) "response.done ends the answer")
  (check (= 5 (get-in r ["usage" "input_tokens"])))
  (check (= "/backend-api/codex/responses" (req :path)))
  (check (= (string "Bearer " access-1) (hs "authorization")) "the sign-in's token")
  (check (= "acct-7" (hs "chatgpt-account-id")))
  (check (= "eu" (hs "x-openai-internal-codex-residency")))
  (check (= "codex_cli_rs" (hs "originator")))
  (check (= "responses=experimental" (hs "openai-beta")))
  (check (= "0.159.0" (hs "version")))
  (check (= "model=gpt-6.1-sol" (hs "x-codex-routing-hint")))
  (check (= "text/event-stream" (hs "accept")))
  (check (= "sess-1" (hs "session_id")))
  (check (= "sess-1" (hs "conversation_id")))
  (check (= "sess-1" (hs "session-id")))
  (check (hs "thread-id"))
  (check (= "gpt-6.1-sol" (body "model")))
  (check (= false (body "store")) "store false")
  (check (= true (body "stream")))
  (check (= "sys" (body "instructions")) "the system prompt rides as instructions")
  (check (nil? (body "max_output_tokens")) "no output cap")
  (check (nil? (body "temperature")) "no sampling control")
  (check (deep= @["reasoning.encrypted_content"] (body "include")))
  (def md (body "client_metadata"))
  (check (= "inst-1" (md "x-codex-installation-id")))
  (check (= (hs "thread-id") (md "thread_id")))
  (check (= (hs "x-codex-turn-metadata") (md "x-codex-turn-metadata")))
  (check (= "turn" ((json/decode (md "x-codex-turn-metadata")) "request_kind")))
  (check (nil? (hs "x-codex-turn-state")) "the first request has no routing token to send"))

(deftest "the turn's routing token and models etag ride its next requests"
  (def [_ req2] (round "gpt-6.1-sol" "high" "sess-1"))
  (check (= "ts-1" (get-in req2 [:headers "x-codex-turn-state"])))
  (check (= "etag-1" (get-in req2 [:headers "x-models-etag"])))
  (def [_ req3] (round "gpt-6.1-sol" "high" "sess-1"))
  (check (= "ts-1" (get-in req3 [:headers "x-codex-turn-state"])) "the first token a turn is given stays")
  (def [_ other] (round "gpt-6.1-sol" "high" "sess-2"))
  (check (nil? (get-in other [:headers "x-codex-turn-state"])) "another session has its own"))

(deftest "off is said as none, and no input item names an id"
  (def msgs [@{"role" "user" "content" [@{"type" "text" "text" "first"}]}
             @{"role" "assistant" "content" [@{"type" "opaque" "dialect" "openai-responses"
                                               "item" @{"type" "reasoning" "id" "rs_1" "encrypted_content" "enc-1"}}
                                             @{"type" "text" "text" "earlier"}]}
             @{"role" "user" "content" [@{"type" "text" "text" "second"}]}])
  (def [_ _ body] (round "gpt-6.1-sol" "off" nil msgs))
  (check (= "none" (get-in body ["reasoning" "effort"])) (string/format "%j" (body "reasoning")))
  (def item (find |(= "reasoning" ($ "type")) (body "input")))
  (check (= "enc-1" (item "encrypted_content")) "the reasoning is replayed")
  (check (nil? (item "id")) "with no item id"))

(deftest "a response.failed fails the round with the backend's reason"
  (put answers :stream (string "data: " (json/encode {"type" "response.failed"
                                                      "response" {"status" "failed"
                                                                  "error" {"code" "usage_not_included"
                                                                           "message" "Your plan does not include this model"}}})
                               "\n\n"))
  (def r (try (round) ([e] e)))
  (put answers :stream nil)
  (check (and (dictionary? r) (string/find "Your plan does not include this model" (r :provider-error))
              (string/find "code=usage_not_included" (r :provider-error)))
         (string/format "%j" r))
  (check (= false (r :retryable)) "no retry clears it"))

(deftest "an expiring token is refreshed before a round and kept"
  (signin/update-entry "openai-codex" {"expires_at" (+ (signin/now) 10)})
  (check (= access-1 (provider/credential "openai-codex" (spec))) "a probe reads the token as it is")
  (def [_ req] (round))
  (check (= (string "Bearer " access-2) (get-in req [:headers "authorization"])) "the round sends the fresh one")
  (def ex (last (filter |(= "/oauth/token" ($ :path)) (server :requests))))
  (def form (signin/query-params (ex :body)))
  (check (= "refresh_token" (form "grant_type")))
  (check (= "rt-2" (form "refresh_token")))
  (check (= "app_EMoamEEZ73f0CkXaXp7hrann" (form "client_id")))
  (def e (signin/entry "openai-codex"))
  (check (= access-2 (e "access_token")) "written back")
  (check (= "rt-3" (e "refresh_token")) "the rotated refresh token")
  (check (> (e "expires_at") (+ (signin/now) 3000)))
  (check (= "pro" (e "org_name")) "the sign-in's plan kept")
  (check (= "inst-1" (e "installation_id")))
  (check (= "acct-7" (get-in req [:headers "chatgpt-account-id"])) "the account from the new token"))

(deftest "a refresh that fails keeps a live token and fails an expired one clearly"
  (put answers :refresh-status 400)
  (signin/update-entry "openai-codex" {"expires_at" (+ (signin/now) 10)})
  (def [_ req] (round))
  (check (= (string "Bearer " access-2) (get-in req [:headers "authorization"])) "the token still good is sent")
  (signin/update-entry "openai-codex" {"expires_at" (- (signin/now) 10)})
  (def r (try (round) ([e] e)))
  (check (and (dictionary? r) (string/find "invalid_grant: Refresh token expired" (r :provider-error))
              (string/find "/openai-codex" (r :provider-error)))
         (string/format "%j" r))
  (put answers :refresh-status 200)
  (signin/update-entry "openai-codex" {"expires_at" (+ (signin/now) 3600)}))

(deftest "the credential order: a /connect key, the sign-in, the token variable"
  (os/setenv "OPENAI_CODEX_OAUTH_TOKEN" "env-token")
  (check (= access-2 (provider/credential "openai-codex" (spec))) "the sign-in before the variable")
  (account/save-provider-api-key "openai-codex" "connect-key")
  (check (= "connect-key" (provider/credential "openai-codex" (spec))) "a /connect key first")
  (def [_ req] (round))
  (check (= "Bearer connect-key" (get-in req [:headers "authorization"])))
  (check (nil? (get-in req [:headers "chatgpt-account-id"])) "an opaque key names no account")
  (account/save-provider-api-key "openai-codex" nil)
  (def saved (signin/entry "openai-codex"))
  (signin/save "openai-codex" nil)
  (check (= "env-token" (provider/credential "openai-codex" (spec))) "the variable last")
  (check (string/find "OPENAI_CODEX_OAUTH_TOKEN holds a token" ((run "status") :text)))
  (os/setenv "OPENAI_CODEX_OAUTH_TOKEN" nil)
  (signin/save "openai-codex" saved))

(deftest "the account's catalogue lists its models and names the release a round needs"
  (def [rows err] (provider/list-provider-models "openai-codex"))
  (check (nil? err) err)
  (check (deep= @["gpt-6.1-sol" "gpt-7-nova"] (map |($ "id") rows)) (string/format "%j" rows))
  (def ask (find |(= "/backend-api/codex/models" ($ :path)) (server :requests)))
  (check (= "client_version=99.0.0" (ask :query)) "asked with a ceiling version")
  (check (= (string "Bearer " access-2) (get-in ask [:headers "authorization"])))
  (check (= "acct-7" (get-in ask [:headers "chatgpt-account-id"])))
  (check (find |(= "gpt-7-nova" ($ "id")) ((spec) "models")) "the provider offers the account's models")
  (def sol (find |(= "gpt-6.1-sol" ($ "id")) ((spec) "models")))
  (check (= 272000 (sol "context_window")))
  (check (= 10 (get-in sol ["cost" "output"])) "the price from models.json")
  (def [_ req] (round "gpt-7-nova"))
  (check (= "0.170.2" (get-in req [:headers "version"])) "a newer model's own release")
  (def [_ req2] (round "gpt-6.1-sol"))
  (check (= "0.159.0" (get-in req2 [:headers "version"])))
  (check (string/find "the account's own listing, 2 models" ((run "status") :text)) ((run "status") :text)))

(deftest "a listing is asked only of the Codex backend"
  (def listing (cell-fn "listing"))
  (def [rows err] (listing "openai-codex" @{"base_url" "https://relay.example/codex"} "k"))
  (check (nil? rows))
  (check (string/find "asked only of the Codex backend" err)))

(deftest "/openai-codex logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "openai-codex")))
  (check (not (find |(= "gpt-7-nova" ($ "id")) ((spec) "models"))) "the account's catalogue goes with it")
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "not signed in" (p :text)))
  (def rows (get-in p [:dialog "rows"]))
  (check (deep= @["/openai-codex login" "/openai-codex logout" "/openai-codex accounts"] (seq [r :in rows :when (r "run")] (get-in r ["run" "enter"]))))
  (check (deep= @["/openai-codex code"] (seq [r :in rows :when (r "ask")] (get-in r ["ask" "line"]))))
  (check (string/has-prefix? "/openai-codex has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "a refused authorization fails the sign-in with a notice"
  (def a (run "login"))
  (def url (first (filter |(string/has-prefix? "https://" $) (string/split "\n" (a :text)))))
  (def redirect ((signin/query-params url) "redirect_uri"))
  (def port (scan-number (string/slice redirect (length "http://localhost:") (string/find "/auth" redirect))))
  (local-get port (string "/auth/callback?error=access_denied&state=" ((signin/query-params url) "state")))
  (check (wait-until |(nil? (signin/waiting "openai-codex")) 5) "the sign-in ends")
  (check (nil? (signin/entry "openai-codex")))
  (check (string/find "openai-codex: sign-in failed: the sign-in was refused: access_denied" (or (notice-text) ""))
         (notice-text)))

(deftest "stopping the cell takes the provider and its dialect back"
  (cells/unload-cell "openai-codex")
  (check (nil? (get provider/registered-providers "openai-codex")))
  (check (nil? (provider/dialects "openai-codex-responses"))))

((server :stop))
(finish)
