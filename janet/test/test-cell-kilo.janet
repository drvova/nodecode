# test-cell-kilo.janet -- the kilo cell end to end: the device sign-in, the
# kept token, the key a round sends and the Qwen dialect, against a local
# server standing in for Kilo.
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

(def home (scratch-home "cell-kilo"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "KILO_API_KEY" nil)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(def polls @[])
(def server
  (stub-http/start
    (fn [req]
      (cond
        (= (req :path) "/device-auth/codes")
        {:status 200 :body (json/encode {"code" "poll-secret" "verificationUrl" "https://kilo.ai/device-auth?code=3ECM-HRLB" "expiresIn" 300})}
        (= (req :path) "/device-auth/codes/poll-secret")
        (let [s (or (array/pop polls) 200)]
          (if (= s 200) {:status 200 :body (json/encode {"status" "approved" "token" "kilo-access-token"})} {:status s :body ""}))
        (= (req :path) "/gateway/chat/completions")
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (string "data: " (json/encode {"choices" [{"delta" {"content" "hi from kilo"}}]}) "\n\n"
                       "data: " (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]
                                              "usage" {"prompt_tokens" 3 "completion_tokens" 2}}) "\n\n"
                       "data: [DONE]\n\n")}
        {:status 404 :body "no"}))))

(def cell (cells/install "kilo"))
(defn env [] (get-in cells/state [:cells "kilo" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["kilo"] nil)
  (config/set-in! ["kilo"] {"base_url" (string (server :url) "/gateway")})
  (cells/reload-cell "kilo")
  (def ep (cell-fn "endpoints"))
  (put ep :device-auth (string (server :url) "/device-auth"))
  (put ep :poll-seconds 0.05)
  (get-in cells/state [:cells "kilo" :status]))

(defn run [line] (cells/command-answer "kilo" line nil))

(deftest "the cell installs and registers kilo with its bundled models"
  (check (= :loaded (start)) (get-in cells/state [:cells "kilo" :error]))
  (def spec (get (provider/providers) "kilo"))
  (check spec "kilo is a provider")
  (check (= "openai-completions" (spec "sdk")))
  (check (> (length (spec "models")) 500) "six hundred bundled rows")
  (check (not (index-of "kilo" (provider/connected-provider-ids))) "not connected before a sign-in"))

(deftest "a round with no sign-in and no key is sent no other vendor's key"
  (def spec (get (provider/providers) "kilo"))
  (check (= "public" (provider/credential "kilo" spec))))

(deftest "/kilo login answers the page and the code, and the poll keeps the token"
  (array/push polls 200 202)
  (def a (run "login"))
  (check (string/find "https://kilo.ai/device-auth?code=3ECM-HRLB" (a :text)) (a :text))
  (check (string/find "3ECM-HRLB" (a :text)))
  (check (not (string/find "poll-secret" (a :text))) "the poll code stays a secret")
  (check (wait-until |(signin/entry "kilo") 5) "the token is kept")
  (def e (signin/entry "kilo"))
  (check (= "kilo-access-token" (e "access_token")))
  (check (> (e "expires_at") (+ (signin/now) (* 360 86400))) "for a year")
  (check (index-of "kilo" (provider/connected-provider-ids)) "connected once signed in")
  (check (string/find "signed in" ((run "status") :text))))

(deftest "a round sends the sign-in's token and the Qwen dialect"
  (def t (provider/target {"provider" "kilo" "model" "qwen/qwen3-14b" "effort" "high"}))
  (check (not (t "unconfigured")) (string/format "%j" t))
  (put t "key" (provider/credential "kilo" (t "spec")))
  (check (= "kilo-access-token" (t "key")))
  (def before (length (server :requests)))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  (check (string/find "hi from kilo" (string/format "%j" r)))
  (def req (last (server :requests)))
  (check (= "Bearer kilo-access-token" (get-in req [:headers "authorization"])))
  (def body (json/decode (req :body)))
  (check (= true (body "enable_thinking")) (req :body))
  (check (nil? (body "reasoning_effort")) "never reasoning_effort to a Qwen model"))

(deftest "/kilo accounts: a second account signs in with kilo's own sign-in, and rounds follow the one in use"
  (def spec (get (provider/providers) "kilo"))
  (check (string/find "added and in use" ((run "accounts add work") :text)))
  (check (= "public" (provider/credential "kilo" spec)) "the new account has no token yet")
  (array/push polls 200)
  (run "login")
  (check (wait-until |(signin/entry "kilo") 5) "the sign-in fills the account in use")
  (check (= "work" (signin/account-in-use "kilo")))
  (signin/update-entry "kilo" {"access_token" "kilo-work-token"})
  (check (= "kilo-work-token" (provider/credential "kilo" spec)))
  (def a (run "accounts"))
  (check (string/find "work (in use) · default" (a :text)) (a :text))
  (check (a :dialog) "a panel")
  (check (string/find "now using default" ((run "accounts use default") :text)))
  (check (= "kilo-access-token" (provider/credential "kilo" spec)) "a round sends the account in use")
  (check (string/find "work deleted" ((run "accounts delete work") :text)))
  (check (= "default" (signin/account-in-use "kilo")))
  (check (find |(= "/kilo accounts" (get-in $ ["run" "enter"])) (get-in (run "") [:dialog "rows"]))
         "the panel names the accounts"))

(deftest "an expired sign-in is refused with what to do, and a key answers instead"
  (signin/update-entry "kilo" {"expires_at" (- (signin/now) 10)})
  (def spec (get (provider/providers) "kilo"))
  (def r (try (provider/credential "kilo" spec) ([e] e)))
  (check (and (dictionary? r) (string/find "expired" (r :provider-error))) (string/format "%j" r))
  (os/setenv "KILO_API_KEY" "kilo-env-key")
  (check (= "kilo-env-key" (provider/credential "kilo" spec)))
  (os/setenv "KILO_API_KEY" nil))

(deftest "/kilo logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "kilo")))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "not signed in" (p :text)))
  (check (string/has-prefix? "/kilo has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "a denied code fails the sign-in with a notice"
  (array/push polls 403)
  (run "login")
  (check (wait-until |(nil? (signin/waiting "kilo")) 5) "the sign-in ends")
  (check (nil? (signin/entry "kilo"))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "kilo")
  (check (nil? (get provider/registered-providers "kilo"))))

((server :stop))
(finish)
