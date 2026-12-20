# test-cell-zai-coding-plan.janet -- the zai-coding-plan cell end to end:
# ZCode's sign-in (the address, a pasted redirect, the token exchange, the
# business API that mints the key), the kept key, the key a round sends,
# and a Messages round and a chat round, against a local server standing
# in for Z.AI.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)
(import /nodecode/account)

(def home (scratch-home "cell-zai-coding-plan"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["ZAI_API_KEY" "ZAI_CODING_PLAN_API_KEY" "ZAI_OAUTH_CLIENT_ID" "ZAI_OAUTH_AUTHORIZE_URL"
         "ZAI_OAUTH_REDIRECT_URI" "ZAI_OAUTH_TOKEN_URL" "ZAI_BIZ_BASE" "ZAI_BUSINESS_LOGIN_URL"]
  (os/setenv v nil))
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")
(os/setenv "ANTHROPIC_API_KEY" "anthropic-key-never-sent")

(def chat-sse (string "data: " (json/encode {"choices" [{"delta" {"content" "hi from glm"}}]}) "\n\n"
                      "data: " (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]
                                             "usage" {"prompt_tokens" 3 "completion_tokens" 2}}) "\n\n"
                      "data: [DONE]\n\n"))
(defn event [name data] (string "event: " name "\ndata: " (json/encode data) "\n\n"))
(def messages-sse
  (string (event "message_start" {"type" "message_start" "message" {"usage" {"input_tokens" 3}}})
          (event "content_block_start" {"type" "content_block_start" "index" 0 "content_block" {"type" "text" "text" ""}})
          (event "content_block_delta" {"type" "content_block_delta" "index" 0 "delta" {"type" "text_delta" "text" "hi from glm"}})
          (event "content_block_stop" {"type" "content_block_stop" "index" 0})
          (event "message_delta" {"type" "message_delta" "delta" {"stop_reason" "end_turn"} "usage" {"output_tokens" 2}})
          (event "message_stop" {"type" "message_stop"})))

(def zai @{:token-answer nil})
(def keys-path "/api/biz/v1/organization/o1/projects/p1/api_keys")
(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (cond
        (= p "/api/v1/oauth/token")
        {:status 200 :body (json/encode (or (zai :token-answer)
                                            {"data" {"zai" {"access_token" "oauth-tok"} "user" {"email" "a@z.ai" "id" 42}}}))}
        (= p "/api/auth/z/login") {:status 200 :body (json/encode {"code" 200 "success" true "data" {"access_token" "biz-tok"}})}
        (= p "/api/biz/customer/getCustomerInfo")
        {:status 200 :body (json/encode {"code" 200 "data" {"organizations" [{"organizationId" "o0"} {"organizationId" "o1" "isDefault" true "projects" [{"projectId" "p1"}]}]}})}
        (and (= p keys-path) (= "GET" (req :method)))
        {:status 200 :body (json/encode {"code" 200 "data" {"list" [{"name" "zcode-api-key" "apiKey" "other-id"}]}})}
        (= p keys-path) {:status 200 :body (json/encode {"code" 200 "data" {"apiKey" "key-id"}})}
        (= p (string keys-path "/copy/key-id")) {:status 200 :body (json/encode {"code" 200 "data" {"secretKey" "sec"}})}
        (= p "/anthropic/v1/messages") {:status 200 :headers {"content-type" "text/event-stream"} :body messages-sse}
        (= p "/paas/v4/chat/completions") {:status 200 :headers {"content-type" "text/event-stream"} :body chat-sse}
        {:status 404 :body "no"}))))
(def url (server :url))

(defn requests-to [path] (filter |(= path ($ :path)) (server :requests)))

(def cell (cells/install "zai-coding-plan"))
(defn env [] (get-in cells/state [:cells "zai-coding-plan" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["zai-coding-plan"] nil)
  (config/set-in! ["zai-coding-plan"] {"base_url" (string url "/paas/v4") "anthropic_base_url" (string url "/anthropic/v1")})
  (cells/reload-cell "zai-coding-plan")
  (def ep (cell-fn "endpoints"))
  (put ep :token (string url "/api/v1/oauth/token"))
  (put ep :biz-base url)
  (put ep :business-login (string url "/api/auth/z/login"))
  (get-in cells/state [:cells "zai-coding-plan" :status]))

(defn run [line] (cells/command-answer "zai-coding-plan" line nil))
(defn kept [] (signin/entry "zai-coding-plan"))
(defn state [] (get-in (signin/waiting "zai-coding-plan") [:flow :state]))

(defn round [model effort path]
  (def t (provider/target {"provider" "zai-coding-plan" "model" model "effort" effort}))
  (put t "key" (provider/credential "zai-coding-plan" (t "spec")))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  (def req (last (requests-to path)))
  [r req (json/decode (req :body))])

(deftest "the cell installs and registers zai-coding-plan with omp's rows"
  (check (= :loaded (start)) (get-in cells/state [:cells "zai-coding-plan" :error]))
  (def spec (get (provider/providers) "zai-coding-plan"))
  (check (= "openai-completions" (spec "sdk")))
  (check (= "anthropic" (provider/dialect-of "zai-coding-plan" spec "glm-5.3")) "GLM rides the Messages wire")
  (check (= "openai-completions" (provider/dialect-of "zai-coding-plan" spec "glm-5.3-flash")) "the flash, chat")
  (check (= "openai-completions" (provider/dialect-of "zai-coding-plan" spec "glm-9-unknown")) "a model omp lacks, chat")
  (check (not (index-of "zai-coding-plan" (provider/connected-provider-ids)))))

(deftest "the key: no other vendor's, the variables in omp's order"
  (def spec (get (provider/providers) "zai-coding-plan"))
  (check (= "public" (provider/credential "zai-coding-plan" spec)))
  (os/setenv "ZAI_CODING_PLAN_API_KEY" "plan-env")
  (check (= "plan-env" (provider/credential "zai-coding-plan" spec)))
  (os/setenv "ZAI_API_KEY" "zai-env")
  (check (= "zai-env" (provider/credential "zai-coding-plan" spec)) "ZAI_API_KEY first")
  (os/setenv "ZAI_API_KEY" nil)
  (os/setenv "ZAI_CODING_PLAN_API_KEY" nil))

(deftest "/zai-coding-plan login answers ZCode's address; a pasted redirect mints the key"
  (account/save-provider-api-key "other" "k")
  (def a ((run "login") :text))
  (def s (state))
  (check (string/find (string "https://chat.z.ai/api/oauth/authorize?client_id=client_P8X5CMWmlaRO9gyO-KSqtg"
                              "&response_type=code&redirect_uri=zcode%3A%2F%2Fzai-auth%2Fcallback&state=" s) a) a)
  (check (not (string/find "code_challenge" a)) "no PKCE")
  (check (string/find "/zai-coding-plan code" a))
  (check (string/find "another sign-in" ((run "code zcode://zai-auth/callback?code=c1&state=not-ours") :text)))
  (check (string/find "carries no code" ((run "code zcode://zai-auth/callback?state=x") :text)))
  (check (string/find "Code received" ((run (string "code zcode://zai-auth/callback?code=the-code&state=" s)) :text)))
  (check (wait-until kept 5) "the key is kept")
  (def token (json/decode ((last (requests-to "/api/v1/oauth/token")) :body)))
  (check (= "zai" (token "provider")))
  (check (= "the-code" (token "code")))
  (check (= "zcode://zai-auth/callback" (token "redirect_uri")))
  (check (= s (token "state")))
  (check (= "oauth-tok" ((json/decode ((last (requests-to "/api/auth/z/login")) :body)) "token")))
  (def create (find |(= "POST" ($ :method)) (requests-to keys-path)))
  (check create "a key of Nodecode's own is made (the listing holds only ZCode's)")
  (check (= "nodecode" ((json/decode (create :body)) "name")))
  (check (= "Bearer biz-tok" (get-in create [:headers "authorization"])))
  (check (not (empty? (requests-to (string keys-path "/copy/key-id")))) "the secret is copied out")
  (def e (kept))
  (check (= "key-id.sec" (e "access_token")))
  (check (= "a@z.ai" (e "email")))
  (check (= "42" (e "account_id")))
  (check (nil? (e "expires_at")) "the key never expires")
  (check (= "k" (get-in (config/auth) ["api_keys" "other" "key"])) "every other field is kept")
  (check (= "key-id.sec" (provider/credential "zai-coding-plan" (get (provider/providers) "zai-coding-plan"))))
  (check (string/find "Signed in as a@z.ai" ((run "status") :text))))

(deftest "a key /connect saved answers before the sign-in, the sign-in before the variables"
  (def spec (get (provider/providers) "zai-coding-plan"))
  (os/setenv "ZAI_API_KEY" "zai-env")
  (check (= "key-id.sec" (provider/credential "zai-coding-plan" spec)))
  (account/save-provider-api-key "zai-coding-plan" "connected-key")
  (check (= "connected-key" (provider/credential "zai-coding-plan" spec)))
  (account/save-provider-api-key "zai-coding-plan" nil)
  (os/setenv "ZAI_API_KEY" nil))

(deftest "a Messages round: the Messages endpoint, a bearer, thinking on a budget with the effort"
  (def [r req body] (round "glm-5.3" "high" "/anthropic/v1/messages"))
  (check (string/find "hi from glm" (string/format "%j" r)) (string/format "%j" r))
  (check (= "Bearer key-id.sec" (get-in req [:headers "authorization"])))
  (check (nil? (get-in req [:headers "x-api-key"])) "no x-api-key")
  (check (= "enabled" (get-in body ["thinking" "type"])) (req :body))
  (check (= 16384 (get-in body ["thinking" "budget_tokens"])))
  (check (= "summarized" (get-in body ["thinking" "display"])))
  (check (= "high" (get-in body ["output_config" "effort"])) "a budget-effort model keeps the effort"))

(deftest "a Messages round of another GLM: the budget alone"
  (def [_ req body] (round "glm-4.7" "medium" "/anthropic/v1/messages"))
  (check (= 8192 (get-in body ["thinking" "budget_tokens"])) (req :body))
  (check (nil? (body "output_config"))))

(deftest "a chat round: the chat endpoint, Z.AI's thinking switch beside reasoning_effort"
  (def [_ req body] (round "glm-5.3-flash" "high" "/paas/v4/chat/completions"))
  (check (= "Bearer key-id.sec" (get-in req [:headers "authorization"])))
  (check (= "enabled" (get-in body ["thinking" "type"])) (req :body))
  (check (= "high" (body "reasoning_effort")))
  (def [_ _ body] (round "glm-5.3-flash" "off" "/paas/v4/chat/completions"))
  (check (= "disabled" (get-in body ["thinking" "type"]))))

(deftest "/zai-coding-plan logout forgets the key; typed alone it answers its panel"
  (check (string/find "Signed out" ((run "logout") :text)))
  (check (nil? (kept)))
  (def p (run ""))
  (check (p :dialog))
  (check (string/find "Not signed in" (p :text)))
  (def d (string/format "%j" (p :dialog)))
  (check (and (string/find "/zai-coding-plan login" d) (string/find "/zai-coding-plan code" d)
              (string/find "/zai-coding-plan logout" d)))
  (check (string/find "No sign-in" ((run "code abc") :text)))
  (check (string/has-prefix? "/zai-coding-plan has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "a refused exchange keeps nothing; a bare code#state is split"
  (put zai :token-answer {"code" 1001 "msg" "bad code"})
  (run "login")
  (def s (state))
  (check (string/find "Code received" ((run (string "code c#" s)) :text)))
  (check (wait-until |(nil? (signin/waiting "zai-coding-plan")) 5))
  (def token (json/decode ((last (requests-to "/api/v1/oauth/token")) :body)))
  (check (= "c" (token "code")))
  (check (= s (token "state")))
  (check (nil? (kept)))
  (put zai :token-answer nil))

(deftest "omp's environment overrides are honored"
  (os/setenv "ZAI_OAUTH_CLIENT_ID" "client-x")
  (check (string/find "client_id=client-x" ((run "login") :text)))
  (os/setenv "ZAI_OAUTH_CLIENT_ID" nil)
  (run "logout"))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "zai-coding-plan")
  (check (nil? (get provider/registered-providers "zai-coding-plan"))))

((server :stop))
(finish)
