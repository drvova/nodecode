# test-cell-muse-code.janet -- the muse-code cell end to end: the device
# sign-in and the key it mints, the kept entry, the credential order, a
# real round on Meta's Responses wire, the listing and the panel, against a
# local server standing in for Meta.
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
(import /nodecode/organism)
(import /nodecode/provider)
(import /nodecode/signin)

(def home (scratch-home "cell-muse-code"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "OPENAI_API_KEY" "sk-openai-never-sent")
(os/setenv "MUSE_CODE_API_KEY" nil)
(os/setenv "NODECODE_TOOL_CHOICE" nil)

(defn sse [& events] (string ;(map |(string "data: " (json/encode $) "\n\n") events)))
(def responses-stream
  (sse {"type" "response.created" "response" {"id" "r1" "model" "muse"}}
       {"type" "response.output_text.delta" "item_id" "m1" "delta" "ok from muse"}
       {"type" "response.output_item.done" "output_index" 0
        "item" {"type" "message" "content" [{"type" "output_text" "text" "ok from muse"}]}}
       {"type" "response.completed" "response" {"usage" {"input_tokens" 1 "output_tokens" 1}}}))

# The token and key endpoints' answers, taken in order.
(def tokens @[])
(def keys-answers @[])
(defn take [q] (if (empty? q) {:status 500 :body "unscripted"} (let [x (first q)] (array/remove q 0) x)))

(def server
  (stub-http/start
    (fn [req]
      (case (req :path)
        "/oidc/device/authorization/"
        {:status 200 :body (json/encode {"user_code" "MUSE-1" "device_code" "dc-m"
                                         "verification_uri" "https://meta.ai/device"
                                         "verification_uri_complete" "https://meta.ai/device?code=MUSE-1"
                                         "interval" 5 "expires_in" 600})}
        "/oidc/device/token/" (take tokens)
        "/muse-code/key" (take keys-answers)
        "/v1/responses" {:status 200 :headers {"content-type" "text/event-stream"} :body responses-stream}
        "/v1/models" {:status 200 :body (json/encode {"data" [{"id" "muse-spark-1.4"}]})}
        {:status 404 :body "no"}))))

(def cell (cells/install "muse-code"))
(defn env [] (get-in cells/state [:cells "muse-code" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["muse-code"] nil)
  (config/set-in! ["muse-code"] {"base_url" (string (server :url) "/v1")})
  (cells/reload-cell "muse-code")
  (def ep (cell-fn "endpoints"))
  (def u (server :url))
  (put ep :device (string u "/oidc/device/authorization/"))
  (put ep :token (string u "/oidc/device/token/"))
  (put ep :key (string u "/muse-code/key"))
  (put ep :poll-scale 0.001)
  (get-in cells/state [:cells "muse-code" :status]))

(defn run [line] (cells/command-answer "muse-code" line nil))
(defn spec [] (get (provider/providers) "muse-code"))
(defn key [] (provider/credential "muse-code" (spec)))
(defn standing [] (get-in organism/state [:notices "muse-code"]))
(defn sign-in-as [fields] (signin/save "muse-code" (merge @{"access_token" "acct-token" "api_key" "mk-1" "account_id" "m-9"} fields)))
(defn form [req] (signin/query-params (req :body)))
(defn wait-notice [] (wait-until |(and (standing) (not (signin/waiting "muse-code"))) 5))

(def hi [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}])
(def tools [{"name" "eval" "description" "run code" "input_schema" {"type" "object" "properties" {}}}])

# ---------------------------------------------------------------- tests

(deftest "the cell installs and registers muse-code on the Responses wire"
  (check (= :loaded (start)) (get-in cells/state [:cells "muse-code" :error]))
  (def s (spec))
  (check (= "openai-responses" (s "sdk")))
  (check (= 5 (length (s "models"))) "the bundled Muse Spark rows")
  (check (= "openai-responses" (provider/dialect-of "muse-code" s "muse-spark-1.3")))
  (check (= "https://api.meta.ai/v1" ((cell-fn "endpoints") :base)))
  (check (not (index-of "muse-code" (provider/connected-provider-ids))) "not connected before a sign-in"))

(deftest "the minted key answers, never the account token nor another vendor's key"
  (check (= "public" (key)) "OPENAI_API_KEY is never sent to Meta")
  (os/setenv "MUSE_CODE_API_KEY" "sk-muse-env")
  (check (= "public" (key)) "no environment variable is read")
  (os/setenv "MUSE_CODE_API_KEY" nil)
  (sign-in-as {})
  (check (= "mk-1" (key)) "the minted key")
  (check (index-of "muse-code" (provider/connected-provider-ids)))
  (account/save-provider-api-key "muse-code" "saved")
  (check (= "saved" (key)) "a key /connect saved answers first")
  (account/save-provider-api-key "muse-code" nil))

(deftest "a round sends the minted key, the API version and no tool_choice"
  (sign-in-as {})
  (os/setenv "NODECODE_TOOL_CHOICE" "auto")
  (def t (provider/target {"provider" "muse-code" "model" "muse-spark-1.3" "effort" "high"}))
  (put t "key" (provider/credential "muse-code" (t "spec")))
  (def r (provider/stream-once t "sys" hi tools (fn [_])))
  (os/setenv "NODECODE_TOOL_CHOICE" nil)
  (check (string/find "ok from muse" (string/format "%j" r)))
  (def req (last (server :requests)))
  (def body (json/decode (req :body)))
  (check (= "/v1/responses" (req :path)))
  (check (= "Bearer mk-1" (get-in req [:headers "authorization"])) "the minted key, as a bearer")
  (check (= "1.0.0" (get-in req [:headers "x-api-version"])))
  (check (= "muse-spark-1.3" (body "model")))
  (check (= "high" (get-in body ["reasoning" "effort"])))
  (check (body "tools") "the tools ride")
  (check (nil? (body "tool_choice")) "Meta refuses tool_choice")
  (check (= false (body "store")) "and nothing is stored on Meta's side"))

(deftest "/models asks Meta as omp's discovery asks"
  (sign-in-as {})
  (def [rows err] (provider/list-provider-models "muse-code"))
  (check (nil? err) err)
  (check (deep= @["muse-spark-1.4"] (map |($ "id") rows)))
  (def req (last (server :requests)))
  (check (= "/v1/models" (req :path)))
  (check (= "Bearer mk-1" (get-in req [:headers "authorization"])))
  (check (= "1.0.0" (get-in req [:headers "x-api-version"])))
  (signin/save "muse-code" nil)
  (check (= "not signed in" (get (provider/list-provider-models "muse-code") 1))))

(deftest "/muse-code login polls, mints the key and keeps it"
  (signin/save "muse-code" nil)
  (array/push tokens {:status 400 :body "{\"error\":\"authorization_pending\"}"}
              {:status 200 :body "{\"access_token\":\"acct-token\",\"token_type\":\"Bearer\"}"})
  (array/push keys-answers {:status 200 :body (json/encode {"api_key" "mk-new" "user_email" "Muse@Example.com"
                                                            "user_id" "m-9" "is_subs_active" true})})
  (def before (length (server :requests)))
  (def a (run "login"))
  (check (string/find "https://meta.ai/device?code=MUSE-1" (a :text)) (a :text))
  (check (string/find "Enter code: MUSE-1" (a :text)))
  (def l (signin/waiting "muse-code"))
  (check (wait-notice) "the outcome comes as a notice")
  (check (string/find "signed in as muse@example.com" (get (standing) :text "")) (string/format "%j" (standing)))
  (def e (signin/entry "muse-code"))
  (check (= "acct-token" (e "access_token")))
  (check (= "mk-new" (e "api_key")))
  (check (= "m-9" (e "account_id")))
  (check (= "muse@example.com" (e "email")))
  (check (nil? (e "expires_at")) "the sign-in never expires")
  (check-mode (signin/auth-path) 8r600 "auth.json stays owner-only")
  (def [dev pending done mint] (array/slice (server :requests) before))
  (check (= "client_id=1031625952748946" (dev :body)))
  (check (= "1.0.0" (get-in dev [:headers "x-api-version"])))
  (check (= "dc-m" ((form pending) "device_code")))
  (check (= "urn:ietf:params:oauth:grant-type:device_code" ((form pending) "grant_type")))
  (check (= "application/json" (get-in done [:headers "accept"])))
  (check (= "/muse-code/key" (mint :path)))
  (check (= "Bearer acct-token" (get-in mint [:headers "authorization"])))
  (check (= true ((json/decode (mint :body)) "onboard")))
  (check (deep= @[5] (l :waits)) "one wait, at the interval the device answer named")
  (check (string/find "signed in as muse@example.com; the key does not expire" ((run "status") :text))))

(deftest "an inactive subscription is said, and nothing is kept"
  (signin/save "muse-code" nil)
  (array/push tokens {:status 200 :body "{\"access_token\":\"acct-token\"}"})
  (array/push keys-answers {:status 200 :body "{\"is_subs_active\":false}"})
  (run "login")
  (check (wait-notice))
  (check (string/find "subscription is inactive" (get (standing) :text "")) (string/format "%j" (standing)))
  (check (= :warning (get (standing) :level)))
  (check (nil? (signin/entry "muse-code"))))

(deftest "a required subscription says where to take one"
  (array/push tokens {:status 200 :body "{\"access_token\":\"acct-token\"}"})
  (array/push keys-answers {:status 200 :body "{\"require_payment\":true,\"action_url\":\"https://meta.ai/subscribe\"}"})
  (run "login")
  (check (wait-until |(string/find "required" (get (standing) :text "")) 5))
  (check (string/find "subscription is required: https://meta.ai/subscribe" (get (standing) :text ""))))

(deftest "a denied device code is said"
  (array/push tokens {:status 400 :body "{\"error\":\"access_denied\"}"})
  (run "login")
  (check (wait-until |(string/find "denied" (get (standing) :text "")) 5))
  (check (nil? (signin/entry "muse-code"))))

(deftest "status and logout; typed alone it answers its panel"
  (check (string/find "not signed in" ((run "status") :text)))
  (sign-in-as {"email" "muse@example.com"})
  (def p (run ""))
  (check (string/find "signed in as muse@example.com" (p :text)))
  (check (deep= @["/muse-code login" "/muse-code logout" "/muse-code accounts"] (filter identity (map |(get-in $ ["run" "enter"]) (get-in p [:dialog "rows"])))))
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "muse-code")))
  (check (string/has-prefix? "/muse-code has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "muse-code")
  (check (nil? (get provider/registered-providers "muse-code"))))

((server :stop))
(finish)
