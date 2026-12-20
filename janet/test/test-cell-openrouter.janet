# test-cell-openrouter.janet -- the openrouter cell end to end: the browser
# sign-in (its loopback callback dialled from here, and a pasted address
# or key), the key it saves, the key a round sends, and one round's
# address, headers and body, against a local server standing in for
# OpenRouter.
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
(import /nodecode/sys)
(import /nodecode/account)

(def home (scratch-home "cell-openrouter"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "OPENROUTER_API_KEY" nil)
(os/setenv "NODECODE_MAX_TOKENS" nil)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(def sse (string "data: " (json/encode {"choices" [{"delta" {"content" "hi from openrouter"}}]}) "\n\n"
                 "data: " (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]
                                        "usage" {"prompt_tokens" 3 "completion_tokens" 2}}) "\n\n"
                 "data: [DONE]\n\n"))

(def server
  (stub-http/start
    (fn [req]
      (case (req :path)
        "/api/v1/auth/keys" {:status 200 :body (json/encode {"key" "sk-or-v1-minted" "user_id" "u1"})}
        "/api/v1/auth/key" (if (= "Bearer sk-or-v1-bad" (get-in req [:headers "authorization"]))
                             {:status 401 :body "no such key"}
                             {:status 200 :body (json/encode {"data" {}})})
        "/api/v1/chat/completions" {:status 200 :headers {"content-type" "text/event-stream"} :body sse}
        {:status 404 :body "no"}))))

(defn requests-to [path] (filter |(= path ($ :path)) (server :requests)))

(def cell (cells/install "openrouter"))
(defn env [] (get-in cells/state [:cells "openrouter" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start [&opt section]
  (config/set-in! ["openrouter"] nil)
  (config/set-in! ["openrouter"] (merge {"base_url" (string (server :url) "/api/v1")} (or section {})))
  (cells/reload-cell "openrouter")
  (def ep (cell-fn "endpoints"))
  (put ep :token (string (server :url) "/api/v1/auth/keys"))
  (put ep :key-check (string (server :url) "/api/v1/auth/key"))
  (put ep :callback-port nil)
  (get-in cells/state [:cells "openrouter" :status]))

(defn run [line] (cells/command-answer "openrouter" line nil))

(defn local-get
  "The raw answer 127.0.0.1:PORT gives GET TARGET."
  [port target]
  (def c (net/connect "127.0.0.1" (string port)))
  (:write c (string "GET " target " HTTP/1.1\r\nHost: localhost\r\n\r\n"))
  (def buf @"")
  (while (:read c 4096 buf))
  (:close c)
  (string buf))

(defn saved [] (get-in (config/auth) ["api_keys" "openrouter"]))
(defn flow [] (get (signin/waiting "openrouter") :flow))
(defn login-state [] (signin/waiting "openrouter"))

(defn round [model effort]
  (def t (provider/target {"provider" "openrouter" "model" model "effort" effort}))
  (put t "key" (provider/credential "openrouter" (t "spec")))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  (def req (last (requests-to "/api/v1/chat/completions")))
  [r req (json/decode (req :body))])

(deftest "the cell installs and registers openrouter over the built-in"
  (check (= :loaded (start)) (get-in cells/state [:cells "openrouter" :error]))
  (def spec (get (provider/providers) "openrouter"))
  (check (= "openai-completions" (spec "sdk")))
  (check (> (length (spec "models")) 500) "omp's bundled rows")
  (check (find |(= "openai/gpt-5.5" ($ "id")) (spec "models")))
  (check (spec "prepare") "the cell's spec, not the built-in")
  (check (not (index-of "openrouter" (provider/connected-provider-ids))) "not connected with no key"))

(deftest "the key: none sends no other vendor's, the variable, a saved key first"
  (def spec (get (provider/providers) "openrouter"))
  (check (= "public" (provider/credential "openrouter" spec)) "OPENAI_API_KEY is never sent")
  (os/setenv "OPENROUTER_API_KEY" "sk-or-env")
  (check (= "sk-or-env" (provider/credential "openrouter" spec)))
  (check (index-of "openrouter" (provider/connected-provider-ids)))
  (account/save-provider-api-key "openrouter" "sk-or-saved")
  (check (= "sk-or-saved" (provider/credential "openrouter" spec)) "a saved key outranks the variable")
  (account/save-provider-api-key "openrouter" nil)
  (os/setenv "OPENROUTER_API_KEY" nil))

(deftest "/openrouter login: the address, /launch, the callback, the exchange, the key kept"
  (account/save-provider-api-key "other" "k")
  (def a ((run "login") :text))
  (def f (flow))
  (check f "a sign-in waits")
  (def port (f :port))
  (def l (login-state))
  (def expected (string "https://openrouter.ai/auth?callback_url=http%3A%2F%2Flocalhost%3A" port
                        "%2Fcallback&code_challenge=" (l :challenge) "&code_challenge_method=S256"))
  (check (string/find expected a) a)
  (check (not (string/find "state=" a)) "no state: OpenRouter echoes none")
  (check (string/find "/openrouter code" a) "the remote browser's way")
  (check (= 128 (length (l :verifier))) "96 random bytes, base64url")
  (check (= (l :challenge) (signin/base64url (sys/sha256 (l :verifier)))) "S256")
  (def launch (local-get port "/launch"))
  (check (string/has-prefix? "HTTP/1.1 302" launch) launch)
  (check (string/find (string "Location: " expected) launch) "to the sign-in page")
  (check (string/has-prefix? "HTTP/1.1 404" (local-get port "/elsewhere")))
  (def page (local-get port "/callback?code=the-code"))
  (check (string/has-prefix? "HTTP/1.1 200" page) page)
  (check (string/find "close this tab" page))
  (check (wait-until saved 5) "the key is saved")
  (def ex (last (requests-to "/api/v1/auth/keys")))
  (check (= "POST" (ex :method)))
  (check (= "application/json" (get-in ex [:headers "content-type"])))
  (def body (json/decode (ex :body)))
  (check (= "the-code" (body "code")))
  (check (= (l :verifier) (body "code_verifier")))
  (check (= "S256" (body "code_challenge_method")))
  (check (= "sk-or-v1-minted" ((saved) "key")))
  (check (= "openrouter" ((saved) "provider")))
  (check (= "k" (get-in (config/auth) ["api_keys" "other" "key"])) "every other key is kept")
  (check (= "sk-or-v1-minted" (provider/credential "openrouter" (get (provider/providers) "openrouter"))))
  (check (wait-until |(nil? (login-state)) 5) "the sign-in is over")
  (check (nil? (try (local-get port "/launch") ([_] nil))) "and its callback is closed")
  (check (string/find "Signed in" ((run "status") :text))))

(deftest "/openrouter logout forgets the key"
  (check (string/find "Signed out" ((run "logout") :text)))
  (check (nil? (saved))))

(deftest "a pasted address finishes the sign-in"
  (run "login")
  (def port ((flow) :port))
  (def before (length (requests-to "/api/v1/auth/keys")))
  (check (string/find "Received" ((run (string "code http://localhost:" port "/callback?code=pasted-code")) :text)))
  (check (wait-until saved 5))
  (def ex (last (requests-to "/api/v1/auth/keys")))
  (check (> (length (requests-to "/api/v1/auth/keys")) before))
  (check (= "pasted-code" ((json/decode (ex :body)) "code")))
  (run "logout"))

(deftest "a pasted key is checked where keys authenticate, then saved"
  (run "login")
  (def before (length (requests-to "/api/v1/auth/keys")))
  (check (string/find "Received" ((run "code sk-or-v1-pasted") :text)))
  (check (wait-until saved 5))
  (def chk (last (requests-to "/api/v1/auth/key")))
  (check (= "Bearer sk-or-v1-pasted" (get-in chk [:headers "authorization"])))
  (check (= before (length (requests-to "/api/v1/auth/keys"))) "a pasted key is not exchanged")
  (check (= "sk-or-v1-pasted" ((saved) "key")))
  (run "logout")
  (run "login")
  (run "code sk-or-v1-bad")
  (check (wait-until |(nil? (login-state)) 5))
  (check (nil? (saved)) "a key OpenRouter refuses is not kept"))

(deftest "a refusal at the callback keeps nothing"
  (run "login")
  (def port ((flow) :port))
  (local-get port "/callback?error=access_denied")
  (check (wait-until |(nil? (login-state)) 5) "the sign-in ends")
  (check (nil? (saved))))

(deftest "a round goes as omp sends it: variant, reasoning object, no cap, routing, headers"
  (check (= :loaded (start {"variant" "nitro" "only" ["anthropic" "openai"] "order" ["openai"]})))
  (account/save-provider-api-key "openrouter" "sk-or-test")
  (def [r req body] (round "openai/gpt-5.5" "high"))
  (check (string/find "hi from openrouter" (string/format "%j" r)))
  (check (= "/api/v1/chat/completions" (req :path)))
  (check (= "Bearer sk-or-test" (get-in req [:headers "authorization"])))
  (check (= "openai/gpt-5.5:nitro" (body "model")) (req :body))
  (check (= "high" (get-in body ["reasoning" "effort"])) (req :body))
  (check (nil? (body "reasoning_effort")) "never reasoning_effort")
  (check (nil? (body "max_tokens")) "no output cap the operator did not set")
  (check (deep= @["anthropic" "openai"] (get-in body ["provider" "only"])))
  (check (deep= @["openai"] (get-in body ["provider" "order"])))
  (def h (req :headers))
  (check (= "https://nodecode.ai" (h "http-referer")))
  (check (= "Nodecode" (h "x-openrouter-title")) (h "x-openrouter-title"))
  (check (= "cli-agent" (h "x-openrouter-categories")))
  (check (= "true" (h "x-openrouter-cache")))
  (check (= "3600" (h "x-openrouter-cache-ttl"))))

(deftest "a named variant is kept; no routing preferences, no provider field"
  (check (= :loaded (start {"variant" "nitro"})))
  (def [_ _ body] (round "deepseek/deepseek-v3.1-terminus:exacto" "high"))
  (check (= "deepseek/deepseek-v3.1-terminus:exacto" (body "model")))
  (check (nil? (body "provider"))))

(deftest "thinking off is {enabled: false}; a cap the operator set is sent"
  (check (= :loaded (start)))
  (os/setenv "NODECODE_MAX_TOKENS" "2048")
  (def [_ req body] (round "openai/gpt-5.5" "off"))
  (os/setenv "NODECODE_MAX_TOKENS" nil)
  (check (= "openai/gpt-5.5" (body "model")) "the default variant adds nothing")
  (check (= false (get-in body ["reasoning" "enabled"])) (req :body))
  (check (= 2048 (body "max_tokens")) (req :body))
  (account/save-provider-api-key "openrouter" nil))

(deftest "/openrouter typed alone answers its panel"
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "Not signed in" (p :text)) (p :text))
  (check (string/find "/openrouter login" (string/format "%j" (p :dialog))))
  (check (string/find "/openrouter code" (string/format "%j" (p :dialog))))
  (check (string/find "/openrouter logout" (string/format "%j" (p :dialog))))
  (check (string/find "No sign-in" ((run "code abc") :text)))
  (check (string/has-prefix? "/openrouter has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "a vetoed variant is refused"
  (check (not= :loaded (start {"variant" "turbo"}))))

(deftest "stopping the cell gives back the built-in openrouter"
  (start)
  (cells/unload-cell "openrouter")
  (check (nil? (get provider/registered-providers "openrouter")))
  (def spec (get (provider/providers) "openrouter"))
  (check (= "https://openrouter.ai/api/v1" (spec "base_url")))
  (check (nil? (spec "prepare")))
  (check (= "openai-completions" (spec "sdk"))))

((server :stop))
(finish)
