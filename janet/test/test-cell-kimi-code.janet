# test-cell-kimi-code.janet -- the kimi-code cell end to end: the device
# sign-in, the kept token and its refresh, the credential order, real
# rounds on the Messages wire with the Kimi fingerprint and Kimi's thinking,
# the listing and the panel, against a local server standing in for Kimi.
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

(def home (scratch-home "cell-kimi-code"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["KIMI_API_KEY" "KIMI_CODE_API_KEY" "KIMI_CODE_OAUTH_HOST" "KIMI_OAUTH_HOST"] (os/setenv v nil))
(os/setenv "ANTHROPIC_API_KEY" "sk-ant-never-sent")
(os/setenv "OPENAI_API_KEY" "sk-openai-never-sent")

(defn sse [& events] (string ;(map |(string "data: " (json/encode $) "\n\n") events)))
(def messages-stream
  (sse {"type" "message_start" "message" {"id" "m1" "usage" {"input_tokens" 1}}}
       {"type" "content_block_start" "index" 0 "content_block" {"type" "text" "text" ""}}
       {"type" "content_block_delta" "index" 0 "delta" {"type" "text_delta" "text" "ok from kimi"}}
       {"type" "content_block_stop" "index" 0}
       {"type" "message_delta" "delta" {"stop_reason" "end_turn"} "usage" {"output_tokens" 1}}
       {"type" "message_stop"}))

(defn jwt [claims]
  (string (signin/base64url (json/encode {"alg" "none"})) "." (signin/base64url (json/encode claims)) ".sig"))

# The token endpoint's answers, taken in order.
(def tokens @[])
(def device @{:body (json/encode {"user_code" "ABCD-1234" "device_code" "dc-1"
                                  "verification_uri" "https://www.kimi.com/code/authorize_device"
                                  "verification_uri_complete" "https://www.kimi.com/code/authorize_device?user_code=ABCD-1234"
                                  "interval" 5 "expires_in" 600})})

(def server
  (stub-http/start
    (fn [req]
      (case (req :path)
        "/auth/api/oauth/device_authorization" {:status 200 :body (device :body)}
        "/auth/api/oauth/token" (if (empty? tokens) {:status 500 :body "unscripted"} (let [x (first tokens)] (array/remove tokens 0) x))
        "/coding/v1/messages" {:status 200 :headers {"content-type" "text/event-stream"} :body messages-stream}
        "/coding/v1/models" {:status 200 :body (json/encode {"data" [{"id" "kimi-for-coding" "display_name" "K2.8" "context_length" 262144}]})}
        {:status 404 :body "no"}))))

(def cell (cells/install "kimi-code"))
(defn env [] (get-in cells/state [:cells "kimi-code" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["kimi-code"] nil)
  (config/set-in! ["kimi-code"] {"base_url" (string (server :url) "/coding/v1")})
  (cells/reload-cell "kimi-code")
  (def ep (cell-fn "endpoints"))
  (put ep :oauth (string (server :url) "/auth"))
  (put ep :poll-scale 0.001)
  (get-in cells/state [:cells "kimi-code" :status]))

(defn run [line] (cells/command-answer "kimi-code" line nil))
(defn spec [] (get (provider/providers) "kimi-code"))
(defn key [] (provider/credential "kimi-code" (spec)))
(defn standing [] (get-in organism/state [:notices "kimi-code"]))
(defn sign-in-as [fields]
  (signin/save "kimi-code" (merge @{"access_token" "tok-1" "refresh_token" "r-1" "expires_at" (+ (signin/now) 3600)} fields)))
(defn form [req] (signin/query-params (req :body)))

(def hi [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}])

(defn round
  "One real round of MODEL at EFFORT: [the message, the request Kimi got, its body]."
  [model effort &opt session]
  (def t (provider/target {"provider" "kimi-code" "model" model "effort" effort}))
  (put t "key" (provider/credential "kimi-code" (t "spec")))
  (when session (put t "session" session))
  (def r (provider/stream-once t "sys" hi [] (fn [_])))
  (def req (last (server :requests)))
  [r req (json/decode (req :body))])

# ---------------------------------------------------------------- tests

(deftest "the cell installs and registers kimi-code, every model on Messages"
  (check (= :loaded (start)) (get-in cells/state [:cells "kimi-code" :error]))
  (def s (spec))
  (check (= "anthropic" (s "sdk")))
  (check (= 7 (length (s "models"))) "the bundled rows")
  (check (all |(= "anthropic" (provider/dialect-of "kimi-code" s ($ "id"))) (s "models")) "every model on Messages")
  (check (= "https://api.kimi.com/coding/v1" ((cell-fn "endpoints") :base)))
  (check (not (index-of "kimi-code" (provider/connected-provider-ids))) "not connected before a sign-in"))

(deftest "the key variables answer, and never the family's"
  (check (= "public" (key)) "ANTHROPIC_API_KEY is never sent to Kimi")
  (os/setenv "KIMI_CODE_API_KEY" "sk-kimi-code")
  (check (= "sk-kimi-code" (key)))
  (os/setenv "KIMI_API_KEY" "sk-kimi")
  (check (= "sk-kimi" (key)) "KIMI_API_KEY first")
  (check (index-of "kimi-code" (provider/connected-provider-ids)))
  (sign-in-as {})
  (check (= "tok-1" (key)) "the sign-in before both")
  (account/save-provider-api-key "kimi-code" "sk-saved")
  (check (= "sk-saved" (key)) "a key /connect saved before the sign-in")
  (account/save-provider-api-key "kimi-code" nil)
  (os/setenv "KIMI_API_KEY" nil)
  (os/setenv "KIMI_CODE_API_KEY" nil)
  (signin/save "kimi-code" nil))

(deftest "/kimi-code login polls and keeps the token"
  (def access (jwt {"user_id" "u-42" "sub" "s-1"}))
  (array/push tokens {:status 400 :body "{\"error\":\"authorization_pending\"}"}
              {:status 200 :body (json/encode {"access_token" access "refresh_token" "r-1" "expires_in" 3600 "token_type" "Bearer"})})
  (def before (length (server :requests)))
  (def a (run "login"))
  (check (string/find "https://www.kimi.com/code/authorize_device?user_code=ABCD-1234" (a :text)) (a :text))
  (check (string/find "Enter code: ABCD-1234" (a :text)))
  (check (string/find "waiting for the code ABCD-1234" ((run "status") :text)))
  (check (wait-until |(signin/entry "kimi-code") 5) "the token is kept")
  (check (wait-until standing 5) "the outcome comes as a notice")
  (check (string/find "signed in as u-42" ((standing) :text)))
  (def e (signin/entry "kimi-code"))
  (check (= access (e "access_token")))
  (check (= "r-1" (e "refresh_token")))
  (check (<= (math/abs (- (e "expires_at") (+ (signin/now) 3600))) 5))
  (check (= "u-42" (e "account_id")) "the user_id claim names the account")
  (check-mode (signin/auth-path) 8r600 "auth.json stays owner-only")
  (def [dev p1 p2] (array/slice (server :requests) before))
  (check (= "/auth/api/oauth/device_authorization" (dev :path)))
  (check (= "client_id=17e5f671-d194-4dfb-9706-5516cb48c098" (dev :body)))
  (check (= "KimiCLI/18.8.3" (get-in dev [:headers "user-agent"])))
  (check (= "kimi_cli" (get-in dev [:headers "x-msh-platform"])))
  (check (= "urn:ietf:params:oauth:grant-type:device_code" ((form p1) "grant_type")))
  (check (= "dc-1" ((form p2) "device_code")))
  (check (string/find "signed in as u-42" ((run "status") :text))))

(deftest "slow_down adds five seconds, and a refusal is said"
  (signin/save "kimi-code" nil)
  (put device :body (json/encode {"user_code" "C" "device_code" "d" "verification_uri" "https://k/d"}))
  (array/push tokens {:status 400 :body "{\"error\":\"slow_down\"}"} {:status 400 :body "{\"error\":\"access_denied\"}"})
  (run "login")
  (def l (signin/waiting "kimi-code"))
  (check (wait-until |(string/find "denied" (or (get (standing) :text) "")) 5) (string/format "%j" (standing)))
  (check (= :warning ((standing) :level)))
  (check (deep= @[10] (l :waits)) "slow_down adds five seconds to the default five")
  (check (nil? (signin/entry "kimi-code"))))

(deftest "an expiring token is refreshed before a round and written back"
  (sign-in-as {"expires_at" (+ (signin/now) 10) "account_id" "u-42"})
  (array/push tokens {:status 200 :body "{\"access_token\":\"tok-2\",\"expires_in\":3600}"})
  (def before (length (server :requests)))
  (check (index-of "kimi-code" (provider/connected-provider-ids)))
  (check (= before (length (server :requests))) "a probe costs no network")
  (check (= "tok-2" (key)))
  (def r (last (server :requests)))
  (check (= "/auth/api/oauth/token" (r :path)))
  (check (= "grant_type=refresh_token&client_id=17e5f671-d194-4dfb-9706-5516cb48c098&refresh_token=r-1" (r :body)))
  (check (= "kimi_cli" (get-in r [:headers "x-msh-platform"])))
  (def e (signin/entry "kimi-code"))
  (check (= "tok-2" (e "access_token")))
  (check (= "r-1" (e "refresh_token")) "an unrotated refresh token is kept")
  (check (= "u-42" (e "account_id")) "and so is the account")
  (check (> (e "expires_at") (+ (signin/now) 3000)))
  (sign-in-as {"expires_at" (+ (signin/now) 10)})
  (array/push tokens {:status 401 :body "{\"error\":\"invalid_grant\"}"})
  (def f (try (key) ([e] e)))
  (check (and (dictionary? f) (string/find "kimi-code token refresh failed: 401" (f :provider-error))) (string/format "%j" f)))

(deftest "a round carries the token as a bearer, the fingerprint and Kimi's thinking"
  (sign-in-as {})
  (def [r req body] (round "kimi-for-coding" "high" "s-7"))
  (check (string/find "ok from kimi" (string/format "%j" r)))
  (def h (req :headers))
  (check (= "/coding/v1/messages" (req :path)))
  (check (= "Bearer tok-1" (h "authorization")) "the kept token, as a bearer")
  (check (nil? (h "x-api-key")) "and no x-api-key beside it")
  (check (= "KimiCLI/18.8.3" (h "user-agent")))
  (check (= "kimi_cli" (h "x-msh-platform")))
  (check (= "18.8.3" (h "x-msh-version")))
  (check (not (empty? (or (h "x-msh-device-id") ""))))
  (check (= (h "x-msh-device-id") (string/trim (slurp (util/path-join home "kimi-device-id")))) "kept in the home")
  (check (not (empty? (or (h "x-msh-device-model") ""))))
  (check (= "cli" (h "x-app")))
  (check (= "true" (h "anthropic-dangerous-direct-browser-access")))
  (check (= "s-7" (h "x-claude-code-session-id")))
  (check (= "kimi-for-coding" (body "model")))
  (check (= "adaptive" (get-in body ["thinking" "type"])) "Kimi's own models think adaptively")
  (check (nil? (get-in body ["thinking" "budget_tokens"])))
  (check (= "high" (get-in body ["output_config" "effort"])))
  (check (= "all" (get-in body ["context_management" "edits" 0 "keep"])) "every replayed thinking block is kept")
  (check (string/find "context-management-2025-06-27" (or (h "anthropic-beta") "")))
  (check (string/find "interleaved-thinking-2025-05-14" (or (h "anthropic-beta") "")))
  (check (not (string/find "sk-ant" (string/format "%j" h)))))

(deftest "K3 never asks for thinking off; minimal is low, off pins low"
  (sign-in-as {})
  (def [_ _ b1] (round "k3" "off"))
  (check (= "adaptive" (get-in b1 ["thinking" "type"])))
  (check (= "low" (get-in b1 ["output_config" "effort"])) "off on K3 is its lowest rung")
  (def [_ _ b2] (round "kimi-for-coding" "minimal"))
  (check (= "low" (get-in b2 ["output_config" "effort"])))
  (def [_ req3 b3] (round "kimi-for-coding" "off"))
  (check (nil? (b3 "thinking")) "off is no thinking field")
  (check (= "low" (get-in b3 ["output_config" "effort"])))
  (check (nil? (b3 "context_management")))
  (check (= "interleaved-thinking-2025-05-14" (get-in req3 [:headers "anthropic-beta"]))))

(deftest "a budget model keeps its budget"
  (sign-in-as {})
  (def [_ _ b] (round "kimi-k2.5" "high"))
  (check (= "enabled" (get-in b ["thinking" "type"])) (string/format "%j" b))
  (check (number? (get-in b ["thinking" "budget_tokens"])))
  (check (b "context_management")))

(deftest "/models asks Kimi as omp's discovery asks"
  (sign-in-as {})
  (def [rows err] (provider/list-provider-models "kimi-code"))
  (check (nil? err) err)
  (check (deep= @["kimi-for-coding"] (map |($ "id") rows)))
  (check (= 262144 ((first rows) "context_window")))
  (def req (last (server :requests)))
  (check (= "/coding/v1/models" (req :path)))
  (check (= "Bearer tok-1" (get-in req [:headers "authorization"])))
  (check (= "KimiCLI/1.0" (get-in req [:headers "user-agent"])))
  (check (= "kimi_cli" (get-in req [:headers "x-msh-platform"])))
  (signin/save "kimi-code" nil)
  (check (= "not signed in" (get (provider/list-provider-models "kimi-code") 1))))

(deftest "status and logout; typed alone it answers its panel"
  (check (string/find "not signed in" ((run "status") :text)))
  (sign-in-as {"expires_at" (+ (signin/now) 600) "account_id" "u-42"})
  (def p (run ""))
  (check (string/find "signed in as u-42" (p :text)))
  (check (string/find "expires in 10 min" (p :text)) (p :text))
  (check (deep= @["/kimi-code login" "/kimi-code logout" "/kimi-code accounts"] (filter identity (map |(get-in $ ["run" "enter"]) (get-in p [:dialog "rows"])))))
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "kimi-code")))
  (check (string/has-prefix? "/kimi-code has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "kimi-code")
  (check (nil? (get provider/registered-providers "kimi-code"))))

((server :stop))
(finish)
