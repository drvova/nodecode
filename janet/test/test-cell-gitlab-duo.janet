# test-cell-gitlab-duo.janet -- the gitlab-duo cell end to end: the browser
# sign-in on a loopback port, the kept token and its refresh, the key a
# round sends, the direct-access trade and a round on each of the gateway's
# three wires, against a local server standing in for GitLab.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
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

(def home (scratch-home "cell-gitlab-duo"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["GITLAB_TOKEN" "GITLAB_CLIENT_ID" "GITLAB_REDIRECT_URI"] (os/setenv v nil))
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")
(os/setenv "ANTHROPIC_API_KEY" "anthropic-key-never-sent")

(def client "da4edff2e6ebd2bc3208611e2768bc1c1dd7be791dc5ff26ca34ca9ee44f7d4b")
(def token-answers @[])      # what /oauth/token answers next, newest last
(def grant-status @[])       # a status the direct-access exchange answers instead

(defn sse [& frames] (string/join (map |(string "data: " $ "\n\n") frames)))

(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (cond
        (= p "/gitlab/oauth/token")
        (or (array/pop token-answers) {:status 400 :body (json/encode {"error" "invalid_grant"})})
        (= p "/gitlab/api/v4/ai/third_party_agents/direct_access")
        (if-let [s (array/pop grant-status)]
          {:status s :body (json/encode {"message" "403 Forbidden"})}
          {:status 200 :body (json/encode {"token" "duo-grant" "headers" {"x-gitlab-realm" "saas" "x-gitlab-instance-id" "inst-1"}})})
        (= p "/gateway/ai/v1/proxy/anthropic/v1/messages")
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"type" "message_start" "message" {"id" "m1" "usage" {"input_tokens" 3}}})
                    (json/encode {"type" "content_block_start" "index" 0 "content_block" {"type" "text" "text" ""}})
                    (json/encode {"type" "content_block_delta" "index" 0 "delta" {"type" "text_delta" "text" "hi from claude"}})
                    (json/encode {"type" "message_delta" "delta" {"stop_reason" "end_turn"} "usage" {"output_tokens" 1}})
                    (json/encode {"type" "message_stop"}))}
        (= p "/gateway/ai/v1/proxy/openai/v1/chat/completions")
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"choices" [{"delta" {"content" "hi from gpt"}}]})
                    (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]})
                    "[DONE]")}
        (= p "/gateway/ai/v1/proxy/openai/v1/responses")
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"type" "response.created" "response" {"id" "r1"}})
                    (json/encode {"type" "response.output_text.delta" "item_id" "m1" "output_index" 0 "delta" "hi from codex"})
                    (json/encode {"type" "response.output_item.done" "output_index" 0
                                  "item" {"type" "message" "content" [{"type" "output_text" "text" "hi from codex"}]}})
                    (json/encode {"type" "response.completed" "response" {"id" "r1" "status" "completed"
                                                                          "usage" {"input_tokens" 3 "output_tokens" 1}}}))}
        {:status 404 :body "no"}))))

(def cell (cells/install "gitlab-duo"))
(defn env [] (get-in cells/state [:cells "gitlab-duo" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["gitlab-duo"] nil)
  (config/set-in! ["gitlab-duo"] {"gitlab_url" (string (server :url) "/gitlab")
                                  "gateway_url" (string (server :url) "/gateway")})
  (cells/reload-cell "gitlab-duo")
  (def ep (cell-fn "endpoints"))
  (put ep :callback-port 0)
  (put ep :login-seconds 10)
  (get-in cells/state [:cells "gitlab-duo" :status]))

(defn run [line] (cells/command-answer "gitlab-duo" line nil))
(defn requests-to [suffix] (filter |(string/has-suffix? suffix ($ :path)) (server :requests)))
(defn local-get [url] (http/request {:method "GET" :url url :timeout 5}))
(defn round [model &opt effort]
  (def t (provider/target {"provider" "gitlab-duo" "model" model "effort" (or effort "high")}))
  (put t "key" (provider/credential "gitlab-duo" (t "spec")))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  [r (last (server :requests))])

(deftest "the cell installs and registers gitlab-duo on omp's routes"
  (check (= :loaded (start)) (get-in cells/state [:cells "gitlab-duo" :error]))
  (def spec (get (provider/providers) "gitlab-duo"))
  (check spec "gitlab-duo is a provider")
  (check (= 16 (length (spec "models"))) "the bundled rows")
  (defn sdk [m] (get (find |(= m ($ "id")) (spec "models")) "sdk"))
  (check (= "anthropic" (sdk "duo-chat-opus-4-6")))
  (check (= "anthropic" (sdk "claude-sonnet-4-5-20250929")))
  (check (= "openai-responses" (sdk "duo-chat-gpt-5-codex")))
  (check (= "openai-completions" (sdk "duo-chat-gpt-5-1")))
  (check (= "openai-completions" (sdk "gpt-5.1-2025-11-13")) "omp's route, over the row's api")
  (check (= (string (server :url) "/gateway/ai/v1/proxy/anthropic/v1") (spec "base_url")))
  (def up (cell-fn "upstream-id"))
  (check (= "claude-opus-4-6" (up "duo-chat-opus-4-6")))
  (check (= "gpt-5.2-2025-12-11" (up "duo-chat-gpt-5-2")))
  (check (= "claude-haiku-4-5-20251001" (up "claude-haiku-4-5-20251001")))
  (check (nil? (up "duo-chat-unknown")))
  (check (not (index-of "gitlab-duo" (provider/connected-provider-ids))) "not connected before a sign-in"))

(deftest "with no sign-in and no GITLAB_TOKEN no other vendor's key is sent"
  (def spec (get (provider/providers) "gitlab-duo"))
  (check (= "public" (provider/credential "gitlab-duo" spec)))
  (os/setenv "GITLAB_TOKEN" "glpat-env")
  (check (= "glpat-env" (provider/credential "gitlab-duo" spec)))
  (check (index-of "gitlab-duo" (provider/connected-provider-ids)) "GITLAB_TOKEN connects it")
  (check (string/find "GITLAB_TOKEN is set" ((run "status") :text))))

(deftest "/gitlab-duo login: the browser's redirect on the loopback port keeps the token"
  (def now (signin/now))
  (array/push token-answers {:status 200 :body (json/encode {"access_token" "gl-at" "refresh_token" "gl-rt" "token_type" "Bearer"
                                                             "expires_in" 7200 "created_at" now})})
  (def before (length (requests-to "/oauth/token")))
  (def a (run "login"))
  (def flow (get (signin/waiting "gitlab-duo") :flow))
  (check flow "a sign-in waits")
  (def port (flow :port))
  (def redirect (string "http://localhost:" port "/callback"))
  (check (= redirect (flow :redirect-uri)) (flow :redirect-uri))
  (def url-line (get (string/split "\n" (a :text)) 1))
  (check (string/has-prefix? (string (server :url) "/gitlab/oauth/authorize?client_id=" client "&response_type=code&redirect_uri=http%3A%2F%2Flocalhost%3A" port "%2Fcallback&scope=api&code_challenge=") url-line)
         url-line)
  (def p (signin/query-params url-line))
  (check (= "S256" (p "code_challenge_method")))
  (check (= (flow :state) (p "state")))
  (check (= (p "code_challenge") (signin/base64url (sys/sha256 (flow :verifier)))) "the PKCE challenge")
  (check (= 128 (length (flow :verifier))) "96 bytes of verifier")
  (check (= 302 ((local-get (string "http://127.0.0.1:" port "/launch")) :status)) "/launch redirects to the page")
  (check (= 400 ((local-get (string "http://127.0.0.1:" port "/callback?code=forged&state=other")) :status)) "another state is refused")
  (check (= before (length (requests-to "/oauth/token"))) "and exchanges nothing")
  (check (= 200 ((local-get (string "http://127.0.0.1:" port "/callback?code=gl-code&state=" (flow :state))) :status)))
  (check (wait-until |(signin/entry "gitlab-duo") 5) "the token is kept")
  (def post (last (requests-to "/oauth/token")))
  (check (= (string "grant_type=authorization_code&client_id=" client "&code=gl-code&redirect_uri=http%3A%2F%2Flocalhost%3A"
                    port "%2Fcallback&code_verifier=" (flow :verifier))
            (post :body)) (post :body))
  (check (= "application/x-www-form-urlencoded" (get-in post [:headers "content-type"])))
  (def e (signin/entry "gitlab-duo"))
  (check (= "gl-at" (e "access_token")))
  (check (= "gl-rt" (e "refresh_token")))
  (check (= (+ now 7200 -300) (e "expires_at")) "five minutes inside GitLab's grant")
  (check (string/find "Signed in to GitLab" ((run "status") :text)))
  (check (= "gl-at" (provider/credential "gitlab-duo" (get (provider/providers) "gitlab-duo"))) "the sign-in outranks GITLAB_TOKEN")
  (os/setenv "GITLAB_TOKEN" nil))

(deftest "a Claude round goes through the Anthropic proxy with the Duo grant"
  (def before (length (requests-to "/direct_access")))
  (def [r req] (round "duo-chat-opus-4-6" "xhigh"))
  (check (string/find "hi from claude" (string/format "%j" r)))
  (def ex (last (requests-to "/direct_access")))
  (check (= (inc before) (length (requests-to "/direct_access"))) "one trade")
  (check (= "Bearer gl-at" (get-in ex [:headers "authorization"])) "the GitLab token buys the grant")
  (check (= true (get-in (json/decode (ex :body)) ["feature_flags" "DuoAgentPlatformNext"])))
  (check (= "/gateway/ai/v1/proxy/anthropic/v1/messages" (req :path)))
  (def h (req :headers))
  (check (= "Bearer duo-grant" (h "authorization")) "the grant, never the GitLab token")
  (check (nil? (h "x-api-key")))
  (check (= "saas" (h "x-gitlab-realm")) "with the gateway's headers")
  (check (= "inst-1" (h "x-gitlab-instance-id")))
  (check (= "2023-06-01" (h "anthropic-version")))
  (def body (json/decode (req :body)))
  (check (= "claude-opus-4-6" (body "model")) "the upstream model")
  (check (= "enabled" (get-in body ["thinking" "type"])) (req :body))
  (check (= "summarized" (get-in body ["thinking" "display"])))
  (check (= (min 32768 (- (body "max_tokens") 1024)) (get-in body ["thinking" "budget_tokens"])) (req :body))
  (check (nil? (body "output_config")) "a budget-mode row sends no effort"))

(deftest "a GPT round goes to the OpenAI proxy's chat wire, the grant reused"
  (def before (length (requests-to "/direct_access")))
  (os/setenv "NODECODE_TEMPERATURE" "0.5")
  (round "duo-chat-gpt-5-1")
  (def [r req] (round "duo-chat-gpt-5-1"))
  (check (string/find "hi from gpt" (string/format "%j" r)))
  (check (= before (length (requests-to "/direct_access"))) "the grant is reused for 25 minutes")
  (check (= "/gateway/ai/v1/proxy/openai/v1/chat/completions" (req :path)))
  (check (= "Bearer duo-grant" (get-in req [:headers "authorization"])))
  (def body (json/decode (req :body)))
  (check (= "gpt-5.1-2025-11-13" (body "model")))
  (check (= "high" (body "reasoning_effort")))
  (check (nil? (body "temperature")) "a GPT-5 front takes no sampling")
  (os/setenv "NODECODE_TEMPERATURE" nil))

(deftest "a codex round rides the Responses wire"
  (def [r req] (round "duo-chat-gpt-5-codex"))
  (check (string/find "hi from codex" (string/format "%j" r)))
  (check (= "/gateway/ai/v1/proxy/openai/v1/responses" (req :path)))
  (check (= "Bearer duo-grant" (get-in req [:headers "authorization"])))
  (check (= "gpt-5-codex" ((json/decode (req :body)) "model"))))

(deftest "a refused grant is a provider error with GitLab's status"
  ((cell-fn "clear-direct-access"))
  (array/push grant-status 403)
  (def e (try (round "duo-chat-opus-4-6") ([e] e)))
  (check (and (dictionary? e) (= 403 (e :status))) (string/format "%j" e))
  (check (string/find "GitLab Duo access denied" (e :provider-error))))

(deftest "a token about to expire is refreshed first, and kept"
  (def now (signin/now))
  (signin/update-entry "gitlab-duo" {"expires_at" (+ now 30) "refresh_token" "r1" "access_token" "old"})
  (array/push token-answers {:status 200 :body (json/encode {"access_token" "new" "refresh_token" "r2" "expires_in" 7200 "created_at" now})})
  (def before (length (requests-to "/oauth/token")))
  (def spec (get (provider/providers) "gitlab-duo"))
  (check (= "new" (provider/credential "gitlab-duo" spec)) "refreshed within a minute of expiry")
  (def post (last (requests-to "/oauth/token")))
  (check (= (string "grant_type=refresh_token&client_id=" client "&refresh_token=r1") (post :body)) (post :body))
  (def e (signin/entry "gitlab-duo"))
  (check (= "r2" (e "refresh_token")) "the rotated refresh token is kept")
  (check (= (+ now 7200 -300) (e "expires_at")))
  (check (= "new" (provider/credential "gitlab-duo" spec)))
  (check (= (inc before) (length (requests-to "/oauth/token"))) "once"))

(deftest "a failed refresh says sign in again, and stands as a notice"
  (signin/update-entry "gitlab-duo" {"expires_at" (- (signin/now) 10)})
  (def spec (get (provider/providers) "gitlab-duo"))
  (def e (try (provider/credential "gitlab-duo" spec) ([e] e)))
  (check (and (dictionary? e) (string/find "/gitlab-duo" (e :provider-error))) (string/format "%j" e))
  (check (string/find "invalid_grant" (e :provider-error)))
  (check (some |(and (= "gitlab-duo" ($ 0)) (string/find "sign in again" ($ 1))) (organism/standing-notices))))

(deftest "an own redirect off this machine is pasted"
  (signin/save "gitlab-duo" nil)
  (os/setenv "GITLAB_REDIRECT_URI" "https://example.test/oauth/done")
  (os/setenv "GITLAB_CLIENT_ID" "my-app")
  (array/push token-answers {:status 200 :body (json/encode {"access_token" "gl-at2" "refresh_token" "gl-rt" "expires_in" 7200})})
  (def a ((run "login") :text))
  (def flow (get (signin/waiting "gitlab-duo") :flow))
  (check (nil? (flow :listener)) "nothing listens")
  (check (string/find "client_id=my-app" a))
  (check (string/find "redirect_uri=https%3A%2F%2Fexample.test%2Foauth%2Fdone" a))
  (check (string/find "another sign-in" ((run "code https://example.test/oauth/done?code=c1&state=other") :text)))
  (check (string/find "received" ((run (string "code https://example.test/oauth/done?code=c1&state=" (flow :state))) :text)))
  (check (wait-until |(signin/entry "gitlab-duo") 5) "the token is kept")
  (check (= "gl-at2" ((signin/entry "gitlab-duo") "access_token")))
  (check (string/find "client_id=my-app" ((last (requests-to "/oauth/token")) :body)))
  (os/setenv "GITLAB_REDIRECT_URI" nil)
  (os/setenv "GITLAB_CLIENT_ID" nil))

(deftest "/gitlab-duo logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "Signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "gitlab-duo")))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (def d (string/format "%j" (p :dialog)))
  (check (string/find "/gitlab-duo login" d))
  (check (string/find "/gitlab-duo code" d))
  (check (string/find "/gitlab-duo logout" d))
  (check (string/find "Not signed in" (p :text)))
  (check (string/has-prefix? "/gitlab-duo has no choice named “frobnicate”: it takes " ((run "frobnicate") :text)))
  (check (string/find "No sign-in is waiting" ((run "code abc") :text))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "gitlab-duo")
  (check (nil? (get provider/registered-providers "gitlab-duo"))))

((server :stop))
(finish)
