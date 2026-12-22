# test-cell-openai-codex-device.janet -- the openai-codex-device cell end
# to end: the device sign-in, the entry kept as openai-codex, its refresh,
# the credential order, a real round on the Codex wire, and standing behind
# the openai-codex cell, against a local server standing in for OpenAI and
# the ChatGPT backend. Nothing reaches the network.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/account)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)
(import /nodecode/organism)

(def home (scratch-home "cell-openai-codex-device"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "OPENAI_CODEX_OAUTH_TOKEN" nil)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(defn jwt [claims]
  (string (signin/base64url (json/encode {"alg" "none"})) "." (signin/base64url (json/encode claims)) ".sig"))

(def access-1 (jwt {"https://api.openai.com/auth" {"chatgpt_account_id" "acct-7" "chatgpt_plan_type" "plus"}
                    "https://api.openai.com/profile" {"email" "op@example.com"}}))

(def answers @{:usercode 200 :polls @[]})
(def server
  (stub-http/start
    (fn [req]
      (def form (signin/query-params (req :body)))
      (cond
        (= (req :path) "/api/accounts/deviceauth/usercode")
        (if (= 200 (answers :usercode))
          {:status 200 :body (json/encode {"device_auth_id" "dev-1" "user_code" "ABCD-1234" "interval" "2"})}
          {:status (answers :usercode) :body "{}"})
        (= (req :path) "/api/accounts/deviceauth/token")
        (let [s (or (array/pop (answers :polls)) 200)]
          (if (= s 200)
            {:status 200 :body (json/encode {"authorization_code" "ac-1" "code_verifier" "cv-1"})}
            {:status s :body "{}"}))
        (= (req :path) "/oauth/token")
        (case (form "grant_type")
          "authorization_code"
          {:status 200 :body (json/encode {"access_token" access-1 "refresh_token" "rt-2" "expires_in" 3600})}
          "refresh_token"
          {:status 200 :body (json/encode {"access_token" "new-token" "refresh_token" "rt-3" "expires_in" 3600})}
          {:status 400 :body "{}"})
        (= (req :path) "/backend-api/codex/responses")
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (string "data: " (json/encode {"type" "response.output_text.delta" "item_id" "m" "delta" "ok"}) "\n\n"
                       "data: " (json/encode {"type" "response.output_item.done" "output_index" 0
                                              "item" {"type" "message" "content" [{"type" "output_text" "text" "ok"}]}}) "\n\n"
                       "data: " (json/encode {"type" "response.done" "response" {}}) "\n\n")}
        {:status 404 :body "no"}))))

(def cell (cells/install "openai-codex-device"))
(defn env [&opt name] (get-in cells/state [:cells (or name "openai-codex-device") :env]))
(defn cell-fn [name &opt cell] (in (get (env cell) (symbol name)) :value))
(defn point [ep]
  (put ep :token (string (server :url) "/oauth/token"))
  (when (ep :usercode)
    (put ep :usercode (string (server :url) "/api/accounts/deviceauth/usercode"))
    (put ep :poll (string (server :url) "/api/accounts/deviceauth/token"))
    (put ep :poll-seconds 0.02)))
(defn start []
  (config/set-in! ["openai-codex-device"] nil)
  (config/set-in! ["openai-codex-device"] {"base_url" (string (server :url) "/backend-api")})
  (cells/reload-cell "openai-codex-device")
  (point (cell-fn "endpoints"))
  (get-in cells/state [:cells "openai-codex-device" :status]))

(defn run [line] (cells/command-answer "openai-codex-device" line nil))
(defn spec [] (get (provider/providers) "openai-codex"))
(defn notice-text [] (get-in organism/state [:notices "openai-codex-device" :text]))

(defn round [&opt session]
  (def t (provider/target {"provider" "openai-codex" "model" "gpt-6.1-sol" "effort" "high"}))
  (put t "key" (provider/credential "openai-codex" (t "spec")))
  (when session (put t "session" session))
  (def before (length (server :requests)))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])
                               :session session))
  (def req (last (server :requests)))
  [r req (json/decode (req :body))])

(deftest "the cell installs and serves openai-codex on its own dialect"
  (check (= :loaded (start)) (get-in cells/state [:cells "openai-codex-device" :error]))
  (def s (spec))
  (check (= "openai-codex-device" (s "cell")) "this cell's spec")
  (check (= "openai-codex-device-responses" (s "sdk")))
  (check (= (string (server :url) "/backend-api/codex") (s "base_url")))
  (check (find |(= "gpt-6.1-sol" ($ "id")) (s "models")))
  (check (not (index-of "openai-codex" (provider/connected-provider-ids))) "not connected before a sign-in")
  (check (= "public" (provider/credential "openai-codex" s)) "never OPENAI_API_KEY")
  (def r (try (round) ([e] e)))
  (check (and (dictionary? r) (string/find "not signed in; sign in from /openai-codex-device" (r :provider-error)))
         (string/format "%j" r)))

(deftest "/openai-codex-device login answers the page and the code, and the poll keeps the token"
  (array/push (answers :polls) 200 403)
  (def before (length (server :requests)))
  (def a ((run "login") :text))
  (check (string/find "https://auth.openai.com/codex/device" a) a)
  (check (string/find "ABCD-1234" a) "the code to type")
  (check (string/find "every 5 seconds" a) "OpenAI's interval and the margin")
  (check (wait-until |(signin/entry "openai-codex") 5) "the token is kept")
  (def sent (slice (server :requests) before))
  (check (= 4 (length sent)) "a code, a poll still waiting, a poll answered, one exchange")
  (check (= "application/json" (get-in sent [0 :headers "content-type"])))
  (check (= "app_EMoamEEZ73f0CkXaXp7hrann" ((json/decode (get-in sent [0 :body])) "client_id")))
  (def p (json/decode (get-in sent [1 :body])))
  (check (= "dev-1" (p "device_auth_id")))
  (check (= "ABCD-1234" (p "user_code")))
  (def form (signin/query-params (get-in sent [3 :body])))
  (check (= "authorization_code" (form "grant_type")))
  (check (= "ac-1" (form "code")))
  (check (= "cv-1" (form "code_verifier")) "the verifier OpenAI made")
  (check (= "https://auth.openai.com/deviceauth/callback" (form "redirect_uri")))
  (check (nil? (signin/entry "openai-codex-device")) "not under a name of its own")
  (def e (signin/entry "openai-codex"))
  (check (= access-1 (e "access_token")) "but as openai-codex, as omp keeps it")
  (check (= "rt-2" (e "refresh_token")))
  (check (<= (math/abs (- (e "expires_at") (+ (os/time) 3600))) 5))
  (check (= "acct-7" (e "account_id")))
  (check (= "op@example.com" (e "email")))
  (check (= "plus" (e "org_name")))
  (check (= 36 (length (e "installation_id"))))
  (check (wait-until |(and (notice-text) (string/find "signed in as op@example.com (plus)" (notice-text))) 2) (notice-text))
  (check (index-of "openai-codex" (provider/connected-provider-ids)) "connected once signed in")
  (check (string/find "signed in as op@example.com (plus), workspace acct-7" ((run "status") :text))))

(deftest "a round goes to the Codex backend the Codex way"
  (signin/update-entry "openai-codex" {"installation_id" "inst-1"})
  (def [r req body] (round "sess-1"))
  (def hs (req :headers))
  (check (= "ok" (get-in r ["content" 0 "text"])) (string/format "%j" r))
  (check (= "/backend-api/codex/responses" (req :path)))
  (check (= (string "Bearer " access-1) (hs "authorization")))
  (check (= "acct-7" (hs "chatgpt-account-id")))
  (check (= "codex_cli_rs" (hs "originator")))
  (check (= "0.159.0" (hs "version")))
  (check (= "model=gpt-6.1-sol" (hs "x-codex-routing-hint")))
  (check (= "sess-1" (hs "session_id")))
  (check (nil? (body "max_output_tokens")))
  (check (= false (body "store")))
  (check (= "inst-1" (get-in body ["client_metadata" "x-codex-installation-id"]))))

(deftest "an expiring token is refreshed before a round and kept"
  (signin/update-entry "openai-codex" {"expires_at" (+ (signin/now) 30)})
  (check (= access-1 (provider/credential "openai-codex" (spec))) "a probe reads the token as it is")
  (def [_ req] (round))
  (check (= "Bearer new-token" (get-in req [:headers "authorization"])))
  (def ex (last (filter |(= "/oauth/token" ($ :path)) (server :requests))))
  (def form (signin/query-params (ex :body)))
  (check (= "refresh_token" (form "grant_type")))
  (check (= "rt-2" (form "refresh_token")))
  (check (= "app_EMoamEEZ73f0CkXaXp7hrann" (form "client_id")))
  (def e (signin/entry "openai-codex"))
  (check (= "new-token" (e "access_token")))
  (check (= "rt-3" (e "refresh_token")))
  (check (= "plus" (e "org_name")) "the sign-in's plan kept")
  (check (= "acct-7" (e "account_id")) "the workspace kept"))

(deftest "the credential order: a /connect key, the sign-in, the token variable"
  (os/setenv "OPENAI_CODEX_OAUTH_TOKEN" "env-token")
  (check (= "new-token" (provider/credential "openai-codex" (spec))))
  (account/save-provider-api-key "openai-codex" "connect-key")
  (check (= "connect-key" (provider/credential "openai-codex" (spec))))
  (account/save-provider-api-key "openai-codex" nil)
  (def saved (signin/entry "openai-codex"))
  (signin/save "openai-codex" nil)
  (check (= "env-token" (provider/credential "openai-codex" (spec))))
  (os/setenv "OPENAI_CODEX_OAUTH_TOKEN" nil)
  (signin/save "openai-codex" saved))

(deftest "beside the openai-codex cell: that one stands in front, this one behind"
  (cells/install "openai-codex")
  (config/set-in! ["openai-codex"] {"base_url" (string (server :url) "/backend-api")})
  (cells/reload-cell "openai-codex")
  (point (cell-fn "endpoints" "openai-codex"))
  (check (= "openai-codex" ((spec) "cell")) "the browser cell's spec serves openai-codex")
  (check (= "openai-codex-device" (get-in (spec) ["under" "cell"])) "this one behind it")
  (def [_ req body] (round "sess-9"))
  (check (= "codex_cli_rs" (get-in req [:headers "originator"])) "a round is shaped once, by the one in front")
  (check (= "new-token" (string/slice (get-in req [:headers "authorization"]) 7)) "the one kept entry")
  (cells/unload-cell "openai-codex")
  (check (= "openai-codex-device" ((spec) "cell")) "this one comes forward when that one goes")
  (cells/reload-cell "openai-codex-device")
  (point (cell-fn "endpoints"))
  (check (= "openai-codex-device" ((spec) "cell")) "and serves alone again"))

(deftest "a failed poll is said, and nothing is kept"
  (def saved (signin/entry "openai-codex"))
  (signin/save "openai-codex" nil)
  (array/push (answers :polls) 500 403)
  (run "login")
  (check (wait-until |(nil? (signin/waiting "openai-codex-device")) 5) "the sign-in ends")
  (check (nil? (signin/entry "openai-codex")) "nothing kept")
  (check (string/find "openai-codex-device: sign-in failed: device token polling failed: 500" (notice-text))
         (notice-text))
  (signin/save "openai-codex" saved))

(deftest "a refused initiation is said, and nothing waits"
  (put answers :usercode 429)
  (check (string/find "device authorization initiation failed: 429" ((run "login") :text)))
  (check (nil? (signin/waiting "openai-codex-device")))
  (put answers :usercode 200))

(deftest "an account change ends the device sign-in in progress"
  (def before (signin/entry "openai-codex"))
  (array/clear (answers :polls))
  (array/push (answers :polls) ;(seq [_ :range [0 500]] 403))
  (run "login")
  (check (signin/waiting "openai-codex-device") "the sign-in waits on its code")
  (check (string/find "added and in use" ((run "accounts add work") :text)))
  (check (wait-until |(nil? (signin/waiting "openai-codex-device")) 5) "the switch ends it")
  (check (nil? (signin/entry "openai-codex")) "the new account holds no token")
  (run "login")
  (check (signin/waiting "openai-codex-device"))
  (check (string/find "signed out of work" ((run "accounts signout work") :text)))
  (check (wait-until |(nil? (signin/waiting "openai-codex-device")) 5) "signing the account in use out ends it")
  (run "login")
  (check (string/find "now using default" ((run "accounts use default") :text)))
  (check (wait-until |(nil? (signin/waiting "openai-codex-device")) 5) "switching back ends it")
  (def after (signin/entry "openai-codex"))
  (check (deep= [(before "access_token") (before "refresh_token")] [(after "access_token") (after "refresh_token")])
         "the first account's sign-in is untouched")
  (check (= "default" (after "account_name")) "it carries its name now")
  (run "accounts delete work")
  (array/clear (answers :polls)))

(deftest "/openai-codex-device logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "the openai-codex token is gone" ((run "logout") :text)))
  (check (nil? (signin/entry "openai-codex")))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "not signed in" (p :text)))
  (check (deep= @["/openai-codex-device login" "/openai-codex-device logout" "/openai-codex-device accounts"]
                (seq [r :in (get-in p [:dialog "rows"])] (get-in r ["run" "enter"]))))
  (check (string/has-prefix? "/openai-codex-device has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "stopping the cell takes the provider and its dialect back"
  (cells/unload-cell "openai-codex-device")
  (check (nil? (get provider/registered-providers "openai-codex")))
  (check (nil? (provider/dialects "openai-codex-device-responses"))))

((server :stop))
(finish)
