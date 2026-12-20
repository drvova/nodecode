# test-cell-snowflake.janet -- the snowflake cell end to end: the account
# rules, the browser sign-in (its loopback callback dialled from here, and
# a pasted address), the token exchange and refresh, the key a round sends
# and the account it goes to, against a local server standing in for the
# account's host.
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

(def home (scratch-home "cell-snowflake"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["SNOWFLAKE_PAT" "SNOWFLAKE_ACCOUNT" "NODECODE_MAX_TOKENS"] (os/setenv v nil))
(os/setenv "ANTHROPIC_API_KEY" "anthropic-key-never-sent")
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(defn event [name data] (string "event: " name "\ndata: " (json/encode data) "\n\n"))
(def messages-sse
  (string (event "message_start" {"type" "message_start" "message" {"usage" {"input_tokens" 3}}})
          (event "content_block_start" {"type" "content_block_start" "index" 0 "content_block" {"type" "text" "text" ""}})
          (event "content_block_delta" {"type" "content_block_delta" "index" 0 "delta" {"type" "text_delta" "text" "hi from cortex"}})
          (event "content_block_stop" {"type" "content_block_stop" "index" 0})
          (event "message_delta" {"type" "message_delta" "delta" {"stop_reason" "end_turn"} "usage" {"output_tokens" 2}})
          (event "message_stop" {"type" "message_stop"})))
(def chat-sse (string "data: " (json/encode {"choices" [{"delta" {"content" "hi from cortex"}}]}) "\n\n"
                      "data: " (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]
                                             "usage" {"prompt_tokens" 3 "completion_tokens" 2}}) "\n\n"
                      "data: [DONE]\n\n"))

# what the token endpoint answers next: :refresh-status fails a refresh
(def sf @{:refresh-status 200 :refresh-token "rt-2"})
(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (cond
        (= p "/oauth/token-request")
        (let [f (signin/query-params (string "?" (req :body)))]
          (if (= "refresh_token" (f "grant_type"))
            (if (= 200 (sf :refresh-status))
              {:status 200 :body (json/encode (merge {"access_token" "at-refreshed" "expires_in" 600}
                                                     (if (sf :refresh-token) {"refresh_token" (sf :refresh-token)} {})))}
              {:status (sf :refresh-status) :body "{}"})
            {:status 200 :body (json/encode {"access_token" "at-1" "refresh_token" "rt-1" "expires_in" 600})}))
        (= p "/api/v2/cortex/v1/messages") {:status 200 :headers {"content-type" "text/event-stream"} :body messages-sse}
        (= p "/api/v2/cortex/v1/chat/completions") {:status 200 :headers {"content-type" "text/event-stream"} :body chat-sse}
        {:status 404 :body "no"}))))
(def url (server :url))
(def dialed @[])

(defn requests-to [path] (filter |(= path ($ :path)) (server :requests)))

(def cell (cells/install "snowflake"))
(defn env [] (get-in cells/state [:cells "snowflake" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start [&opt section]
  (config/set-in! ["snowflake"] nil)
  (config/set-in! ["snowflake"] (or section {"account" "myorg-myaccount"}))
  (cells/reload-cell "snowflake")
  (def ep (cell-fn "endpoints"))
  (put ep :callback-port nil)
  (put ep :dial (fn [origin] (array/push dialed origin) url))
  (get-in cells/state [:cells "snowflake" :status]))

(defn run [line] (cells/command-answer "snowflake" line nil))
(defn kept [] (signin/entry "snowflake"))
(defn flow [] (get (signin/waiting "snowflake") :flow))
(defn spec [] (get (provider/providers) "snowflake"))

(defn local-get [port target]
  (def c (net/connect "127.0.0.1" (string port)))
  (:write c (string "GET " target " HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"))
  (def buf @"")
  (while (:read c 4096 buf))
  (:close c)
  (string buf))

(defn round [model path]
  (def t (provider/target {"provider" "snowflake" "model" model "effort" "off"}))
  (put t "key" (provider/credential "snowflake" (t "spec")))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  (def req (last (requests-to path)))
  [r req (json/decode (req :body))])

(deftest "the cell installs and registers snowflake on the account's Cortex base"
  (check (= :loaded (start)) (get-in cells/state [:cells "snowflake" :error]))
  (def s (spec))
  (check (= "https://myorg-myaccount.snowflakecomputing.com/api/v2/cortex/v1" (s "base_url")))
  (check (= "anthropic" (provider/dialect-of "snowflake" s "claude-opus-4-6")) "Claude, the Messages wire")
  (check (= "openai-completions" (provider/dialect-of "snowflake" s "openai-gpt-5")) "GPT, the chat wire")
  (check (= "anthropic" (provider/dialect-of "snowflake" s "off-roster")) "off the roster, Messages")
  (def [listed err] (provider/list-provider-models "snowflake"))
  (check (and (nil? err) (find |(= "openai-gpt-5" ($ "id")) listed)) "the listing is the roster")
  (check (empty? (requests-to "/models")) "never fetched")
  (check (not (index-of "snowflake" (provider/connected-provider-ids))))
  (check (= :loaded (start {})))
  (check (= "https://snowflake-account.invalid/api/v2/cortex/v1" ((spec) "base_url")) "omp's placeholder with no account")
  (start))

(deftest "an account is normalized as omp does, and refused where it could leak"
  (def n (cell-fn "normalize-account-url"))
  (defn refused [x] (try (do (n x) nil) ([e] (signin/failure-text e))))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (n "myorg-myaccount")))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (n "https://MyOrg_MyAccount.snowflakecomputing.com:443/x?y")))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (n "https://app.snowflake.com/myorg/myaccount/#/home")))
  (check (string/find "must use https" (refused "http://myorg-myaccount.snowflakecomputing.com")))
  (check (string/find "account identifier" (refused "https://evil.example")))
  (check (string/find "China-region" (refused "myorg-acct.snowflakecomputing.cn")))
  (check (string/find "Legacy Snowsight" (refused "https://app.snowflake.com/us-west-2/xy12345")))
  (check (string/find "account is required" (refused "")))
  (check (refused "my/org")))

(deftest "the key: none sends no other vendor's; a round without one is refused"
  (check (= "public" (provider/credential "snowflake" (spec))))
  (def t (provider/target {"provider" "snowflake" "model" "claude-opus-4-6" "effort" "off"}))
  (put t "key" (provider/credential "snowflake" (t "spec")))
  (def r (try (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])) ([e] e)))
  (check (string/find "Snowflake is not signed in" (signin/failure-text r)) (string/format "%j" r)))

(deftest "/snowflake login: the address, the callback, the exchange, the kept token"
  (def a ((run "login") :text))
  (def f (flow))
  (def l (signin/waiting "snowflake"))
  (def port (f :port))
  (def redirect (string "http://127.0.0.1:" port "/"))
  (check (= redirect (f :redirect-uri)))
  (check (string/find (string "https://myorg-myaccount.snowflakecomputing.com/oauth/authorize?client_id=LOCAL_APPLICATION"
                              "&response_type=code&redirect_uri=" (signin/form-encode redirect)
                              "&scope=refresh_token&state=" (f :state)
                              "&code_challenge=" (l :challenge) "&code_challenge_method=S256") a) a)
  (check (string/find "/snowflake code" a))
  (check (= 128 (length (l :verifier))))
  (check (= (l :challenge) (signin/base64url (sys/sha256 (l :verifier)))))
  (check (string/has-prefix? "HTTP/1.1 404" (local-get port "/elsewhere?code=x")))
  (check (string/has-prefix? "HTTP/1.1 400" (local-get port "/?code=x&state=not-ours")) "another sign-in's state")
  (check (string/has-prefix? "HTTP/1.1 200" (local-get port (string "/?code=the-code&state=" (f :state)))))
  (check (wait-until kept 5) "the token is kept")
  (def ex (signin/query-params (string "?" ((last (requests-to "/oauth/token-request")) :body))))
  (check (= "authorization_code" (ex "grant_type")))
  (check (= "the-code" (ex "code")))
  (check (= redirect (ex "redirect_uri")))
  (check (= (l :verifier) (ex "code_verifier")))
  (check (= "LOCAL_APPLICATION" (ex "client_id")))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (last dialed)) "on the account's own host")
  (def e (kept))
  (check (= "at-1" (e "access_token")))
  (check (= "rt-1" (e "refresh_token")))
  (check (= "snowflake" (e "provider")))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (e "account_url")))
  (check (< (- (e "expires_at") (signin/now) 600) 5))
  (check (index-of "snowflake" (provider/connected-provider-ids)))
  (check (wait-until |(nil? (signin/waiting "snowflake")) 5))
  (check (nil? (try (local-get port "/") ([_] nil))) "the callback is closed")
  (check (string/find "signed in to https://myorg-myaccount" ((run "status") :text))))

(deftest "a Claude round: the Messages wire on the account, the token as bearer"
  (array/clear dialed)
  (def [r req body] (round "claude-opus-4-6" "/api/v2/cortex/v1/messages"))
  (check (string/find "hi from cortex" (string/format "%j" r)))
  (check (= "Bearer at-1" (get-in req [:headers "authorization"])))
  (check (nil? (get-in req [:headers "x-api-key"])) "no x-api-key")
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (last dialed)))
  (check (= "claude-opus-4-6" (body "model"))))

(deftest "a GPT round: the chat wire, max_completion_tokens, no cache key"
  (os/setenv "NODECODE_MAX_TOKENS" "1000")
  (def [_ req body] (round "openai-gpt-5" "/api/v2/cortex/v1/chat/completions"))
  (os/setenv "NODECODE_MAX_TOKENS" nil)
  (check (= "Bearer at-1" (get-in req [:headers "authorization"])))
  (check (nil? (body "max_tokens")) (req :body))
  (check (= 1000 (body "max_completion_tokens")))
  (check (nil? (body "prompt_cache_key"))))

(deftest "a token about to expire is refreshed and written back"
  (signin/update-entry "snowflake" {"expires_at" (+ (signin/now) 30)})
  (check (= "at-refreshed" (provider/credential "snowflake" (spec))))
  (def f (signin/query-params (string "?" ((last (requests-to "/oauth/token-request")) :body))))
  (check (= "refresh_token" (f "grant_type")))
  (check (= "rt-1" (f "refresh_token")))
  (check (= "LOCAL_APPLICATION" (f "client_id")))
  (def e (kept))
  (check (= "at-refreshed" (e "access_token")))
  (check (= "rt-2" (e "refresh_token")))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (e "account_url")) "the account is kept")
  (check (> (e "expires_at") (+ (signin/now) 500)))
  # a refresh that issues no new refresh token keeps the one before
  (put sf :refresh-token nil)
  (signin/update-entry "snowflake" {"expires_at" (+ (signin/now) 30)})
  (provider/credential "snowflake" (spec))
  (check (= "rt-2" ((kept) "refresh_token")))
  (put sf :refresh-token "rt-2"))

(deftest "a failed refresh keeps a live token, and refuses an expired one"
  (put sf :refresh-status 400)
  (signin/update-entry "snowflake" {"expires_at" (+ (signin/now) 30)})
  (check (= "at-refreshed" (provider/credential "snowflake" (spec))) "not expired yet: kept")
  (signin/update-entry "snowflake" {"expires_at" (- (signin/now) 10)})
  (def r (try (provider/credential "snowflake" (spec)) ([e] e)))
  (check (string/find "sign in again" (signin/failure-text r)) (string/format "%j" r))
  (put sf :refresh-status 200)
  (signin/update-entry "snowflake" {"refresh_token" "" "expires_at" (- (signin/now) 10)})
  (def r (try (provider/credential "snowflake" (spec)) ([e] e)))
  (check (string/find "did not issue a refresh token" (signin/failure-text r)) (string/format "%j" r))
  (signin/update-entry "snowflake" {"expires_at" (+ (signin/now) 3000)}))

(deftest "the order: a /connect PAT, then the sign-in, then SNOWFLAKE_PAT"
  (os/setenv "SNOWFLAKE_PAT" "pat-env")
  (check (= "at-refreshed" (provider/credential "snowflake" (spec))) "the sign-in before the variable")
  (account/save-provider-api-key "snowflake" "pat-saved")
  (check (= "pat-saved" (provider/credential "snowflake" (spec))) "a saved PAT first")
  (account/save-provider-api-key "snowflake" nil)
  (run "logout")
  (check (= "pat-env" (provider/credential "snowflake" (spec))))
  (array/clear dialed)
  (def [_ req _] (round "claude-opus-4-6" "/api/v2/cortex/v1/messages"))
  (check (= "Bearer pat-env" (get-in req [:headers "authorization"])))
  (check (= "https://myorg-myaccount.snowflakecomputing.com" (last dialed)) "a PAT goes to the section's account")
  (os/setenv "SNOWFLAKE_PAT" nil))

(deftest "omp's structured key names its own account"
  (account/save-provider-api-key "snowflake" (json/encode {"token" "tok-s" "enterpriseUrl" "https://other-acct.snowflakecomputing.com"}))
  (array/clear dialed)
  (def [_ req _] (round "claude-opus-4-6" "/api/v2/cortex/v1/messages"))
  (check (= "Bearer tok-s" (get-in req [:headers "authorization"])))
  (check (= "https://other-acct.snowflakecomputing.com" (last dialed)))
  (account/save-provider-api-key "snowflake" "{\"token\": \"x\"}")
  (def t (provider/target {"provider" "snowflake" "model" "claude-opus-4-6" "effort" "off"}))
  (put t "key" (provider/credential "snowflake" (t "spec")))
  (def r (try (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])) ([e] e)))
  (check (string/find "Invalid Snowflake credential" (signin/failure-text r)) "malformed, never sent as a bearer")
  (account/save-provider-api-key "snowflake" nil))

(deftest "a pasted address finishes a sign-in to another account"
  (def a ((run "login https://app.snowflake.com/other/acct2") :text))
  (check (string/find "https://other-acct2.snowflakecomputing.com/oauth/authorize?" a) a)
  (def f (flow))
  (check (string/find "another sign-in" ((run (string "code http://127.0.0.1:" (f :port) "/?code=p&state=nope")) :text)))
  (check (string/find "no authorization code" ((run "code http://127.0.0.1/?state=x") :text)))
  (check (string/find "code received" ((run (string "code http://127.0.0.1:" (f :port) "/?code=pasted-code&state=" (f :state))) :text)))
  (check (wait-until kept 5))
  (def ex (signin/query-params (string "?" ((last (requests-to "/oauth/token-request")) :body))))
  (check (= "pasted-code" (ex "code")))
  (check (= "https://other-acct2.snowflakecomputing.com" ((kept) "account_url"))))

(deftest "/snowflake logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (kept)))
  (def p (run ""))
  (check (p :dialog))
  (check (string/find "not signed in" (p :text)))
  (def d (string/format "%j" (p :dialog)))
  (check (and (string/find "/snowflake login" d) (string/find "/snowflake code" d) (string/find "/snowflake logout" d)))
  (check (string/find "no sign-in is waiting" ((run "code abc") :text)))
  (check (string/has-prefix? "/snowflake has no choice named “frobnicate”: it takes " ((run "frobnicate") :text)))
  (check (string/find "must use https" ((run "login http://x.snowflakecomputing.com") :text))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "snowflake")
  (check (nil? (get provider/registered-providers "snowflake"))))

((server :stop))
(finish)
