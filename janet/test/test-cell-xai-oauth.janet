# test-cell-xai-oauth.janet -- the xai-oauth cell end to end: the device
# sign-in with its discovered token endpoint and userinfo, the kept entry,
# its refresh, the credential order, real rounds in the Grok dialect, and
# the Grok Imagine tool, against a local server standing in for xAI.
# Nothing reaches the network.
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
(import /nodecode/turn)

(def home (scratch-home "cell-xai-oauth"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "XAI_OAUTH_TOKEN" nil)
(os/setenv "XAI_API_KEY" "xai-api-key-not-read")
(os/setenv "XAI_OAUTH_API_KEY" nil)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")

(def media (util/path-join home "media"))
(os/mkdir media)

(defn jwt [claims]
  (string (signin/base64url (json/encode {"alg" "none"})) "." (signin/base64url (json/encode claims)) ".sig"))
(def access-1 (jwt {"sub" "acct-7" "exp" (+ (os/time) 3600)}))

(def jpeg (string "\xFF\xD8\xFF\xE0" (string/repeat "j" 60)))
(def answers @{:polls @[] :token-endpoint nil :image-status 200 :image-bytes nil})
(var server-url nil)
(def server
  (stub-http/start
    (fn [req]
      (def form (signin/query-params (req :body)))
      (def url server-url)
      (cond
        (= (req :path) "/oauth2/device/code")
        {:status 200 :body (json/encode {"user_code" "WXYZ-0000" "device_code" "dc-x"
                                         "verification_uri" "https://accounts.x.ai/device"
                                         "verification_uri_complete" "https://accounts.x.ai/device?code=WXYZ-0000"
                                         "interval" 5 "expires_in" 900})}
        (= (req :path) "/.well-known/openid-configuration")
        {:status 200 :body (json/encode {"issuer" "https://auth.x.ai"
                                         "token_endpoint" (or (answers :token-endpoint) (string url "/oauth2/token"))})}
        (= (req :path) "/oauth2/token")
        (case (form "grant_type")
          "urn:ietf:params:oauth:grant-type:device_code"
          (case (or (array/pop (answers :polls)) :done)
            :pending {:status 400 :body (json/encode {"error" "authorization_pending"})}
            :slow {:status 400 :body (json/encode {"error" "slow_down"})}
            :denied {:status 400 :body (json/encode {"error" "access_denied"})}
            {:status 200 :body (json/encode {"access_token" access-1 "refresh_token" "r-x" "expires_in" 3600})})
          "refresh_token"
          {:status 200 :body (json/encode {"access_token" "tok-2" "refresh_token" "r-2" "expires_in" 3600})}
          {:status 400 :body "{}"})
        (= (req :path) "/oauth2/userinfo")
        (if (= (get-in req [:headers "authorization"]) (string "Bearer " access-1))
          {:status 200 :body (json/encode {"sub" "acct-7" "email" "grok@example.com"})}
          {:status 401 :body "{}"})
        (= (req :path) "/v1/responses")
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (string "data: " (json/encode {"type" "response.output_text.delta" "item_id" "m" "delta" "hi from grok"}) "\n\n"
                       "data: " (json/encode {"type" "response.output_item.done" "output_index" 0
                                              "item" {"type" "message" "content" [{"type" "output_text" "text" "hi from grok"}]}}) "\n\n"
                       "data: " (json/encode {"type" "response.completed" "response" {"status" "completed"}}) "\n\n")}
        (= (req :path) "/v1/images/generations")
        (if (= 200 (answers :image-status))
          {:status 200 :headers {"x-ratelimit-remaining-requests" "59"}
           :body (json/encode {"data" [(merge {"mime_type" "image/jpeg" "revised_prompt" "a red fox, snow"}
                                              (if (= :none (answers :image-bytes)) {}
                                                {"b64_json" (util/base64-encode (or (answers :image-bytes) jpeg))}))]
                               "usage" {"cost_in_usd_ticks" 700}})}
          {:status (answers :image-status) :body (json/encode {"error" "Your plan does not include images"})})
        {:status 404 :body "no"}))))

(set server-url (server :url))
(def cell (cells/install "xai-oauth"))
(defn env [] (get-in cells/state [:cells "xai-oauth" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn trust-stand-in [url] (or (string/has-prefix? (server :url) url) ((cell-fn "xai-host?") url)))
(defn start [&opt extra]
  (config/set-in! ["xai-oauth"] nil)
  (config/set-in! ["xai-oauth"] (merge {"base_url" (string (server :url) "/v1") "media_root" media} (or extra {})))
  (cells/reload-cell "xai-oauth")
  (def ep (cell-fn "endpoints"))
  (put ep :device (string (server :url) "/oauth2/device/code"))
  (put ep :discovery (string (server :url) "/.well-known/openid-configuration"))
  (put ep :userinfo (string (server :url) "/oauth2/userinfo"))
  (put ep :trusted? trust-stand-in)
  (put ep :poll-seconds 0.02)
  (get-in cells/state [:cells "xai-oauth" :status]))

(defn run [line] (cells/command-answer "xai-oauth" line nil))
(defn spec [] (get (provider/providers) "xai-oauth"))
(defn notice-text [] (get-in organism/state [:notices "xai-oauth" :text]))
(defn requests-since [n] (slice (server :requests) n))

(defn round [model &opt effort session tools]
  (def t (provider/target {"provider" "xai-oauth" "model" model "effort" (or effort "high")}))
  (put t "key" (provider/credential "xai-oauth" (t "spec")))
  (when session (put t "session" session))
  (def r (provider/stream-once t "sys" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] (or tools []) (fn [_])
                               :session session))
  (def req (last (server :requests)))
  [r req (json/decode (req :body))])

(deftest "the cell installs and registers xai-oauth with its Grok rows"
  (check (= :loaded (start)) (get-in cells/state [:cells "xai-oauth" :error]))
  (def s (spec))
  (check (= "openai-responses" (s "sdk")))
  (check (= (string (server :url) "/v1") (s "base_url")))
  (check (= 10 (length (s "models"))) "the bundled Grok rows")
  (check (= "openai-responses" ((find |(= "grok-4.5" ($ "id")) (s "models")) "sdk")))
  (check (not (index-of "xai-oauth" (provider/connected-provider-ids))) "not connected before a sign-in")
  (check (get turn/tools "xai_oauth_image") "the image tool is offered"))

(deftest "no sign-in: neither XAI_API_KEY nor OPENAI_API_KEY is sent"
  (check (= "public" (provider/credential "xai-oauth" (spec)))))

(deftest "/xai-oauth login discovers the endpoint, polls and keeps the token"
  (array/push (answers :polls) :done :pending)
  (def before (length (server :requests)))
  (def a ((run "login") :text))
  (check (string/find "https://accounts.x.ai/device?code=WXYZ-0000" a) a)
  (check (string/find "Enter code: WXYZ-0000" a))
  (check (string/find "waiting for the code WXYZ-0000" ((run "status") :text)) "status says it waits")
  (check (wait-until |(signin/entry "xai-oauth") 5) "the token is kept")
  (check (wait-until |(and (notice-text) (string/find "signed in as grok@example.com" (notice-text))) 2) (notice-text))
  (def e (signin/entry "xai-oauth"))
  (check (= access-1 (e "access_token")))
  (check (= "r-x" (e "refresh_token")))
  (check (<= (math/abs (- (e "expires_at") (+ (os/time) 3600))) 5))
  (check (= "acct-7" (e "account_id")))
  (check (= "grok@example.com" (e "email")))
  (def sent (requests-since before))
  (check (deep= @["/oauth2/device/code" "/.well-known/openid-configuration" "/oauth2/token" "/oauth2/token" "/oauth2/userinfo"]
                (map |($ :path) sent))
         (string/format "%j" (map |($ :path) sent)))
  (def device (signin/query-params ((sent 0) :body)))
  (check (= "b1a00492-073a-47ea-816f-4c329264a828" (device "client_id")))
  (check (= "openid profile email offline_access grok-cli:access api:access" (device "scope")))
  (check (= "application/json" (get-in sent [0 :headers "accept"])))
  (check (= "GET" ((sent 1) :method)))
  (check (= "dc-x" ((signin/query-params ((sent 2) :body)) "device_code")))
  (check (= "application/json" (get-in sent [3 :headers "accept"])))
  (check (= (string "Bearer " access-1) (get-in sent [4 :headers "authorization"])))
  (check (index-of "xai-oauth" (provider/connected-provider-ids)) "connected once signed in"))

(deftest "a token endpoint off x.ai is refused, and nothing polls"
  (put (cell-fn "endpoints") :trusted? (cell-fn "xai-host?"))
  (put answers :token-endpoint "https://evil.example/token")
  (check (string/find "Invalid xAI token_endpoint: https://evil.example/token" ((run "login") :text)))
  (check (nil? (signin/waiting "xai-oauth")))
  (put answers :token-endpoint nil)
  (put (cell-fn "endpoints") :trusted? trust-stand-in)
  (check ((cell-fn "xai-host?") "https://auth.x.ai/oauth2/token"))
  (check (not ((cell-fn "xai-host?") "http://auth.x.ai/oauth2/token")) "https only")
  (check (not ((cell-fn "xai-host?") "https://x.ai.evil.example/")) "x.ai or under it"))

(deftest "a round sends the sign-in's token and the Grok dialect"
  (def [r req body] (round "grok-4.5" "xhigh" "s-42"))
  (check (string/find "hi from grok" (string/format "%j" r)))
  (check (= "/v1/responses" (req :path)))
  (check (= (string "Bearer " access-1) (get-in req [:headers "authorization"])) "the kept token, as a bearer")
  (check (= "s-42" (get-in req [:headers "x-grok-conv-id"])) "the conversation names itself")
  (check (= "grok-4.5" (body "model")))
  (check (= "high" (get-in body ["reasoning" "effort"])) "xhigh is high on grok-4.5")
  (check (nil? (get-in body ["reasoning" "summary"])) "and no summary is asked")
  (check (deep= @["reasoning.encrypted_content"] (body "include"))))

(deftest "xhigh stays where the model takes it, minimal is low"
  (check (= "xhigh" (get-in (get (round "grok-4.6" "xhigh") 2) ["reasoning" "effort"])))
  (check (= "low" (get-in (get (round "grok-4.6" "minimal") 2) ["reasoning" "effort"]))))

(deftest "a self-reasoning model is asked no effort; a non-reasoning one nothing"
  (def [_ _ b1] (round "grok-build" "high"))
  (check (nil? (b1 "reasoning")) "grok-build refuses reasoning.effort")
  (check (deep= @["reasoning.encrypted_content"] (b1 "include")))
  (def [_ _ b2] (round "grok-4.20-0309-non-reasoning" "high"))
  (check (nil? (b2 "reasoning")))
  (check (nil? (b2 "include")) "a model that does not reason is asked nothing"))

(deftest "a bare required-key root union is dropped from a tool's schema"
  (def schema {"type" "object" "properties" {"a" {"type" "string"} "b" {"type" "string"}}
               "anyOf" [{"required" ["a"]} {"required" ["b"] "description" "or b"}]})
  (def flat ((cell-fn "flattened-parameters") schema))
  (check (nil? (flat "anyOf")) "the union of bare required keys goes")
  (check (get-in flat ["properties" "a"]) "and the object stays")
  (check (schema "anyOf") "the caller's schema is not touched")
  (def typed {"type" "object" "oneOf" [{"type" "object" "required" ["a"]}]})
  (check (= typed ((cell-fn "flattened-parameters") typed)) "a union that says more is kept")
  (def [_ _ body] (round "grok-4.6" "high" nil [{"name" "pick" "description" "d" "input_schema" schema}]))
  (check (nil? (get-in body ["tools" 0 "parameters" "anyOf"])) (string/format "%j" (body "tools"))))

(deftest "an expiring token is refreshed at the discovered endpoint before a round"
  (signin/update-entry "xai-oauth" {"expires_at" (+ (signin/now) 10)})
  (check (= access-1 (provider/credential "xai-oauth" (spec))) "a probe costs no network")
  (def before (length (server :requests)))
  (def [_ req] (round "grok-4.6"))
  (check (= "Bearer tok-2" (get-in req [:headers "authorization"])))
  (def sent (requests-since before))
  (check (deep= @["/.well-known/openid-configuration" "/oauth2/token" "/oauth2/userinfo" "/v1/responses"]
                (map |($ :path) sent)))
  (def form (signin/query-params ((sent 1) :body)))
  (check (= "refresh_token" (form "grant_type")))
  (check (= "r-x" (form "refresh_token")))
  (check (= "b1a00492-073a-47ea-816f-4c329264a828" (form "client_id")))
  (check (nil? (get-in sent [1 :headers "accept"])) "a refresh carries no Accept header, as omp's")
  (def e (signin/entry "xai-oauth"))
  (check (= "tok-2" (e "access_token")))
  (check (= "r-2" (e "refresh_token")) "a rotated refresh token is kept")
  (check (= "grok@example.com" (e "email")) "the email kept when userinfo refuses"))

(deftest "the credential order: a /connect key, the sign-in, XAI_OAUTH_TOKEN"
  (os/setenv "XAI_OAUTH_TOKEN" "env-token")
  (check (= "tok-2" (provider/credential "xai-oauth" (spec))) "the sign-in before the variable")
  (account/save-provider-api-key "xai-oauth" "connect-key")
  (check (= "connect-key" (provider/credential "xai-oauth" (spec))) "a /connect key first")
  (def [_ req] (round "grok-4.6"))
  (check (= "Bearer connect-key" (get-in req [:headers "authorization"])))
  (account/save-provider-api-key "xai-oauth" nil)
  (def saved (signin/entry "xai-oauth"))
  (signin/save "xai-oauth" nil)
  (check (= "env-token" (provider/credential "xai-oauth" (spec))) "the variable last")
  (os/setenv "XAI_OAUTH_TOKEN" nil)
  (check (= "public" (provider/credential "xai-oauth" (spec))) "never XAI_API_KEY")
  (signin/save "xai-oauth" saved))

(defn tool [input] (try ((get-in turn/tools ["xai_oauth_image" :run]) input @{}) ([e] (string "ERROR: " e))))

(deftest "the image tool sends the sign-in and keeps xAI's bytes"
  (def before (length (server :requests)))
  (def out (tool @{"prompt" "a red fox in snow" "output" "fox.png" "aspect_ratio" "16:9"}))
  (def a (try (json/decode out) ([_] nil)))
  (check a out)
  (check (= (util/path-join (os/realpath media) "fox.jpg") (a "path")) "fox.png asked, a JPEG answered: fox.jpg")
  (check (= "image/jpeg" (a "mime_type")))
  (check (= "fox.png" (a "requested")))
  (check (= (length jpeg) (a "bytes")))
  (check (= "a red fox, snow" (a "revised_prompt")))
  (check (= 700 (get-in a ["usage" "cost_in_usd_ticks"])))
  (check (= "59" (get-in a ["rate_limit" "x-ratelimit-remaining-requests"])))
  (check (string/find "xAI reported usage cost_in_usd_ticks=700" (a "limits")))
  (check (= jpeg (string (slurp (a "path")))) "the bytes as they came")
  (def req (last (requests-since before)))
  (check (= "/v1/images/generations" (req :path)))
  (check (= "Bearer tok-2" (get-in req [:headers "authorization"])))
  (def b (json/decode (req :body)))
  (check (= "grok-imagine-image" (b "model")))
  (check (= 1 (b "n")))
  (check (= "b64_json" (b "response_format")))
  (check (= "16:9" (b "aspect_ratio")))
  (check (= "1k" (b "resolution"))))

(deftest "the image tool never overwrites and refuses before asking"
  (def before (length (server :requests)))
  (check (string/find "fox.jpg already exists" (tool @{"prompt" "p" "output" "fox.webp"})) "a stem taken under any type")
  (check (string/find "leaf filename" (tool @{"prompt" "p" "output" "../fox.png"})))
  (check (string/find "leaf filename" (tool @{"prompt" "p" "output" "fox.gif"})))
  (check (string/find "unknown argument api_key" (tool @{"prompt" "p" "output" "a.png" "api_key" "k"})))
  (check (string/find "aspect_ratio must be one of" (tool @{"prompt" "p" "output" "a.png" "aspect_ratio" "7:3"})))
  (check (string/find "is too long" (tool @{"prompt" "p" "output" (string (string/repeat "a" 251) ".png")})))
  (check (string/find "prompt must be a nonempty string" (tool @{"prompt" "  " "output" "a.png"})))
  (check (= before (length (server :requests))) "nothing was sent"))

(deftest "the image tool says xAI's refusal, and a missing image"
  (put answers :image-status 403)
  (check (string/find "xAI refused the image request: HTTP 403: Your plan does not include images"
                      (tool @{"prompt" "p" "output" "b.png"})))
  (put answers :image-status 200)
  (put answers :image-bytes :none)
  (check (string/find "no image bytes" (tool @{"prompt" "p" "output" "b.png"})))
  (put answers :image-bytes "GIF89a not an image we keep")
  (check (string/find "not a PNG, JPEG or WebP" (tool @{"prompt" "p" "output" "b.png"})))
  (put answers :image-bytes nil)
  (check (nil? (os/stat (util/path-join media "b.png"))) "no file"))

(deftest "the image tool asks with the sign-in only"
  (def saved (signin/entry "xai-oauth"))
  (signin/save "xai-oauth" nil)
  (os/setenv "XAI_OAUTH_TOKEN" "env-token")
  (check (string/find "needs the xAI sign-in" (tool @{"prompt" "p" "output" "c.png"})))
  (os/setenv "XAI_OAUTH_TOKEN" nil)
  (signin/save "xai-oauth" saved)
  (put (cell-fn "endpoints") :trusted? (cell-fn "xai-host?"))
  (check (string/find "is not an https x.ai address" (tool @{"prompt" "p" "output" "c.png"})) "the token goes only to xAI")
  (put (cell-fn "endpoints") :trusted? trust-stand-in))

(deftest "a denied code fails the sign-in with a notice"
  (array/push (answers :polls) :denied :slow)
  (run "login")
  (check (wait-until |(nil? (signin/waiting "xai-oauth")) 5) "the sign-in ends")
  (check (string/find "xAI Grok: sign-in failed: xai-oauth device authorization was denied" (notice-text)) (notice-text)))

(deftest "status, logout, and the panel typed alone"
  (check (string/find "xAI Grok: signed in as grok@example.com; the token expires in" ((run "status") :text)))
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "xai-oauth")))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "not signed in" (p :text)))
  (check (deep= @["/xai-oauth login" "/xai-oauth logout" "/xai-oauth accounts"] (seq [r :in (get-in p [:dialog "rows"])] (get-in r ["run" "enter"]))))
  (check (string/has-prefix? "/xai-oauth has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "stopping the cell takes the provider and the tool back"
  (cells/unload-cell "xai-oauth")
  (check (nil? (get provider/registered-providers "xai-oauth")))
  (check (nil? (get turn/tools "xai_oauth_image"))))

((server :stop))
(finish)
