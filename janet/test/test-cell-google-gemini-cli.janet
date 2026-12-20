# test-cell-google-gemini-cli.janet -- the google-gemini-cli cell end to
# end: the Google sign-in on a loopback port, project discovery and
# onboarding, the kept token and its refresh, and rounds on the cell's own
# Cloud Code Assist dialect, against a local server standing in for Google.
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

(def home (scratch-home "cell-google-gemini-cli"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["GOOGLE_CLOUD_PROJECT" "GOOGLE_CLOUD_PROJECT_ID" "PI_AI_GEMINI_CLI_VERSION" "NODECODE_TEMPERATURE"]
  (os/setenv v nil))
(os/setenv "GOOGLE_API_KEY" "google-key-never-sent")
(os/setenv "GEMINI_API_KEY" "gemini-key-never-sent")

# A stand-in client: the cell carries none (GitHub refuses the Gemini CLI's).
(def client-id "test-client.apps.example")
(def secret "test-client-secret")
(os/setenv "GEMINI_CLI_OAUTH_CLIENT_ID" client-id)
(os/setenv "GEMINI_CLI_OAUTH_CLIENT_SECRET" secret)
(def sig-a "c2lnbmVkLXRob3VnaHQ=")
(def sig-b "c2lnbmVkLWFuc3dlcg==")

(def token-answers @[])    # what the token endpoint answers next, newest last
(def streams @[])          # a stream body (or {:status :body}) the next round answers instead

(defn sse [& frames] (string/join (map |(string "data: " (json/encode $) "\n\n") frames)))
(defn wrapped [chunk] {"response" chunk "traceId" "t1"})
(def default-stream
  (sse (wrapped {"candidates" [{"content" {"role" "model" "parts" [{"text" "plan it" "thought" true}
                                                                    {"text" "" "thoughtSignature" sig-a}]}}]})
       (wrapped {"candidates" [{"content" {"role" "model" "parts" [{"text" "hi from cca" "thoughtSignature" sig-b}]}
                                "finishReason" "STOP"}]
                 "usageMetadata" {"totalTokenCount" 12 "candidatesTokenCount" 4 "thoughtsTokenCount" 2}})))

(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (cond
        (= p "/oauth/token")
        (or (array/pop token-answers) {:status 400 :body (json/encode {"error" "invalid_grant"})})
        (= p "/userinfo")
        {:status 200 :body (json/encode {"email" "me@example.com"})}
        (= p "/cca/v1internal:loadCodeAssist")
        {:status 200 :body (json/encode {"allowedTiers" [{"id" "free-tier" "isDefault" true}]})}
        (= p "/cca/v1internal:onboardUser")
        {:status 200 :body (json/encode {"name" "operations/op-1" "done" false})}
        (= p "/cca/v1internal/operations/op-1")
        {:status 200 :body (json/encode {"done" true "response" {"cloudaicompanionProject" {"id" "proj-free"}}})}
        (= p "/cca/v1internal:streamGenerateContent")
        (let [s (or (array/pop streams) default-stream)]
          (if (dictionary? s) s {:status 200 :headers {"content-type" "text/event-stream"} :body s}))
        {:status 404 :body "no"}))))

(def cell (cells/install "google-gemini-cli"))
(defn env [] (get-in cells/state [:cells "google-gemini-cli" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["google-gemini-cli"] nil)
  (config/set-in! ["google-gemini-cli"] {"base_url" (string (server :url) "/cca")})
  (cells/reload-cell "google-gemini-cli")
  (def ep (cell-fn "endpoints"))
  (put ep :base (string (server :url) "/cca"))
  (put ep :token (string (server :url) "/oauth/token"))
  (put ep :userinfo (string (server :url) "/userinfo"))
  (put ep :callback-port 0)
  (put ep :login-seconds 10)
  (put ep :operation-poll-seconds 0.05)
  (get-in cells/state [:cells "google-gemini-cli" :status]))

(defn run [line] (cells/command-answer "google-gemini-cli" line nil))
(defn requests-to [path] (filter |(= path ($ :path)) (server :requests)))
(defn local-get [url] (http/request {:method "GET" :url url :timeout 5}))
(def tool {"name" "read_file" "description" "read a file"
           "input_schema" {"type" "object" "$schema" "x"
                           "properties" {"path" {"type" "string" "minLength" 1}
                                         "n" {"type" ["integer" "null"]}}
                           "required" ["path" "gone"]}})
(def hi [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}])
(defn round [model &named effort messages tools]
  (def t (provider/target {"provider" "google-gemini-cli" "model" model "effort" (or effort "high")}))
  (put t "key" (provider/credential "google-gemini-cli" (t "spec")))
  (def r (provider/stream-once t "sys" (or messages hi) (or tools []) (fn [_])))
  [r (last (server :requests))])

(deftest "the cell installs, registers its provider and its own dialect"
  (check (= :loaded (start)) (get-in cells/state [:cells "google-gemini-cli" :error]))
  (def spec (get (provider/providers) "google-gemini-cli"))
  (check (= 7 (length (spec "models"))) "the bundled rows")
  (check (all |(= "google-gemini-cli" ($ "sdk")) (spec "models")) "each on the cell's dialect")
  (def d (get provider/dialects "google-gemini-cli"))
  (check (and d (d :request) (d :folder) (d :send)) "the dialect is registered")
  (def [rows err] (provider/list-provider-models "google-gemini-cli"))
  (check (and (= 7 (length rows)) (nil? err)) "the listing is the bundled roster")
  (check (not (index-of "google-gemini-cli" (provider/connected-provider-ids)))))

(deftest "with no sign-in no other provider's key is sent, and a round says to sign in"
  (def spec (get (provider/providers) "google-gemini-cli"))
  (check (= "public" (provider/credential "google-gemini-cli" spec)) "neither GOOGLE_API_KEY nor GEMINI_API_KEY")
  (def before (length (server :requests)))
  (def e (try (round "gemini-3-pro-preview") ([e] e)))
  (check (and (dictionary? e) (string/find "not signed in" (e :provider-error))) (string/format "%j" e))
  (check (= before (length (server :requests))) "nothing is sent"))

(deftest "/google-gemini-cli login: the redirect, the token, the project onboarded"
  (array/push token-answers {:status 200 :body (json/encode {"access_token" "ya29.at" "refresh_token" "1//rt" "expires_in" 3600})})
  (def now (signin/now))
  (def a (run "login"))
  (def flow (get (signin/waiting "google-gemini-cli") :flow))
  (def port (flow :port))
  (check (= (string "http://127.0.0.1:" port "/oauth2callback") (flow :redirect-uri)))
  (def url (get (peg/match ~(* (thru "Google: ") (<- (to "\n"))) (a :text)) 0))
  (check (string/has-prefix? "https://accounts.google.com/o/oauth2/v2/auth?" url) url)
  (def q (signin/query-params url))
  (check (= client-id (q "client_id")))
  (check (= "code" (q "response_type")))
  (check (= (flow :redirect-uri) (q "redirect_uri")))
  (check (= "https://www.googleapis.com/auth/cloud-platform https://www.googleapis.com/auth/userinfo.email https://www.googleapis.com/auth/userinfo.profile"
            (q "scope")))
  (check (= "offline" (q "access_type")))
  (check (= "consent" (q "prompt")))
  (check (= 32 (length (q "state"))) "a hex state")
  (check (= 400 ((local-get (string "http://127.0.0.1:" port "/oauth2callback?code=forged&state=other")) :status)))
  (check (= 200 ((local-get (string "http://127.0.0.1:" port "/oauth2callback?code=g-code&state=" (q "state"))) :status)))
  (check (wait-until |(signin/entry "google-gemini-cli") 5) "the sign-in is kept")
  (def f (signin/query-params ((last (requests-to "/oauth/token")) :body)))
  (check (= "authorization_code" (f "grant_type")))
  (check (= "g-code" (f "code")))
  (check (= (flow :redirect-uri) (f "redirect_uri")))
  (check (= client-id (f "client_id")))
  (check (= secret (f "client_secret")))
  (def load (last (requests-to "/cca/v1internal:loadCodeAssist")))
  (check (= "Bearer ya29.at" (get-in load [:headers "authorization"])))
  (check (string/has-prefix? "GeminiCLI/0.46.0/" (get-in load [:headers "user-agent"])))
  (check (= "GEMINI" (get-in (json/decode (load :body)) ["metadata" "pluginType"])))
  (def onboard (json/decode ((last (requests-to "/cca/v1internal:onboardUser")) :body)))
  (check (= "free-tier" (onboard "tierId")))
  (check (nil? (onboard "cloudaicompanionProject")) "a free tier names no project")
  (check (= 1 (length (requests-to "/cca/v1internal/operations/op-1"))) "the operation polled")
  (def e (signin/entry "google-gemini-cli"))
  (check (= "ya29.at" (e "access_token")))
  (check (= "1//rt" (e "refresh_token")))
  (check (<= (+ now 3600 -300) (e "expires_at") (+ now 3600 -298)) "five minutes inside Google's expiry")
  (check (= "proj-free" (e "project_id")))
  (check (= "me@example.com" (e "email")))
  (check (string/find "signed in as me@example.com, project proj-free" ((run "status") :text)))
  (check (index-of "google-gemini-cli" (provider/connected-provider-ids))))

(var reply nil)

(deftest "a round goes to v1internal:streamGenerateContent, wrapped and unwrapped"
  (def [r req] (round "gemini-3-pro-preview" :tools [tool]))
  (set reply r)
  (check (= "/cca/v1internal:streamGenerateContent" (req :path)))
  (check (= "alt=sse" (req :query)))
  (def h (req :headers))
  (check (= "Bearer ya29.at" (h "authorization")))
  (check (nil? (h "x-goog-api-key")) "no key header")
  (check (string/has-prefix? "GeminiCLI/0.46.0/gemini-3-pro-preview (" (h "user-agent")) (h "user-agent"))
  (check (= "ideType=IDE_UNSPECIFIED,platform=PLATFORM_UNSPECIFIED,pluginType=GEMINI" (h "client-metadata")))
  (def body (json/decode (req :body)))
  (check (= "proj-free" (body "project")))
  (check (= "gemini-3-pro-preview" (body "model")))
  (check (= "hi" (get-in body ["request" "contents" 0 "parts" 0 "text"])))
  (check (= "sys" (get-in body ["request" "systemInstruction" "parts" 0 "text"])))
  (check (= "HIGH" (get-in body ["request" "generationConfig" "thinkingConfig" "thinkingLevel"])))
  (def decl (get-in body ["request" "tools" 0 "functionDeclarations" 0]))
  (def schema (decl "parametersJsonSchema"))
  (check schema "the JSON-Schema field")
  (check (nil? (schema "$schema")))
  (check (= ["path"] (tuple ;(schema "required"))) "only the properties it names")
  (check (= true (get-in schema ["properties" "n" "nullable"])))
  (check (string/find "minLength" (get-in schema ["properties" "path" "description"])) "a constraint said in the description")
  (check (string/find "hi from cca" (string/format "%j" r)))
  (def th (find |(= "thinking" ($ "type")) (r "content")))
  (def tx (find |(= "text" ($ "type")) (r "content")))
  (check (and th (= "plan it" (th "text"))))
  (check (= sig-a (get th "thought_signature")) "the thought's signature kept on its block")
  (check (= sig-b (get tx "thought_signature")) "the answer's too")
  (check (= "google-gemini-cli/gemini-3-pro-preview" (get tx "producer")))
  (check (= 6 (get-in r ["usage" "input_tokens"])) "the prompt count filled in"))

(deftest "the next round replays what its own model signed, and marks a first call"
  (def history [;hi @{"role" "assistant" "content" [;(reply "content")
                                                    @{"type" "tool_call" "id" "c 1" "name" "read_file" "input" @{"path" "a"}}]}
                @{"role" "tool" "content" [@{"type" "tool_result" "id" "c 1" "name" "read_file" "text" "body"}]}])
  (def [_ req] (round "gemini-3-pro-preview" :messages history :tools [tool]))
  (def contents (get-in (json/decode (req :body)) ["request" "contents"]))
  (def model-parts (get-in contents [1 "parts"]))
  (check (= {"thought" true "text" "plan it" "thoughtSignature" sig-a} (freeze (model-parts 0))) (string/format "%j" model-parts))
  (check (= sig-b (get-in model-parts [1 "thoughtSignature"])))
  (check (= "skip_thought_signature_validator" (get-in model-parts [2 "thoughtSignature"])) "Gemini 3's bypass on an unsigned first call")
  (check (= "body" (get-in contents [2 "parts" 0 "functionResponse" "response" "output"])))
  # another model is shown the thought as text, unsigned
  (def [_ req] (round "gemini-3.1-pro-preview" :messages history))
  (def parts (get-in (json/decode (req :body)) ["request" "contents" 1 "parts"]))
  (check (= "```thinking\nplan it\n```" (get-in parts [0 "text"])))
  (check (nil? (get-in parts [1 "thoughtSignature"]))))

(deftest "Gemini 2.5 thinks on a budget on its -thinking model"
  (def [_ req] (round "gemini-2.5-flash" :effort "medium"))
  (def body (json/decode (req :body)))
  (check (= "gemini-2.5-flash-thinking" (body "model")))
  (check (= 8192 (get-in body ["request" "generationConfig" "thinkingConfig" "thinkingBudget"])) (req :body))
  (def [_ req] (round "gemini-2.5-flash" :effort "off"))
  (check (= "gemini-2.5-flash" ((json/decode (req :body)) "model"))))

(deftest "a Flash model's leaked planning is held back and dropped"
  (array/push streams
              (sse (wrapped {"candidates" [{"content" {"parts" [{"text" "{\"thought\": \"I should"}]}}]})
                   (wrapped {"candidates" [{"content" {"parts" [{"text" " greet\"}Hello there"}]} "finishReason" "STOP"}]})))
  (def [r _] (round "gemini-2.5-flash" :effort "off"))
  (def tx (find |(= "text" ($ "type")) (r "content")))
  (check (= "Hello there" (get tx "text")) (string/format "%j" r)))

(deftest "a truncated stream, an in-band error and a verification refusal are said"
  (array/push streams (sse (wrapped {"candidates" [{"content" {"parts" [{"text" "half"}]}}]})))
  (def e (try (round "gemini-3-pro-preview") ([e] e)))
  (check (and (dictionary? e) (string/find "without a finish reason" (e :provider-error))) (string/format "%j" e))
  (array/push streams (sse {"error" {"code" 429 "message" "quota exhausted" "status" "RESOURCE_EXHAUSTED"}}))
  (def e (try (round "gemini-3-pro-preview") ([e] e)))
  (check (and (dictionary? e) (= 429 (e :status)) (string/find "quota exhausted" (e :provider-error))) (string/format "%j" e))
  (array/push streams {:status 403 :body (json/encode {"error" {"code" 403 "message" "VALIDATION_REQUIRED"
                                                               "details" [{"reason" "VALIDATION_REQUIRED"
                                                                           "metadata" {"validation_url" "https://example.test/verify"}}]}})})
  (def e (try (round "gemini-3-pro-preview") ([e] e)))
  (check (and (dictionary? e) (string/find "Visit https://example.test/verify" (e :provider-error))
              (string/find "me@example.com" (e :provider-error))) (string/format "%j" e)))

(deftest "a token about to expire is refreshed first; the project kept"
  (signin/update-entry "google-gemini-cli" {"expires_at" (+ (signin/now) 30)})
  (array/push token-answers {:status 200 :body (json/encode {"access_token" "ya29.new" "expires_in" 3600})})
  (check (= "ya29.new" (provider/credential "google-gemini-cli" (get (provider/providers) "google-gemini-cli"))))
  (def f (signin/query-params ((last (requests-to "/oauth/token")) :body)))
  (check (= "refresh_token" (f "grant_type")))
  (check (= "1//rt" (f "refresh_token")))
  (check (= secret (f "client_secret")))
  (def e (signin/entry "google-gemini-cli"))
  (check (= "1//rt" (e "refresh_token")) "kept when Google sends no new one")
  (check (= "proj-free" (e "project_id")))
  (check (= "me@example.com" (e "email")))
  (signin/update-entry "google-gemini-cli" {"expires_at" (- (signin/now) 10)})
  (def err (try (provider/credential "google-gemini-cli" (get (provider/providers) "google-gemini-cli")) ([e] e)))
  (check (and (dictionary? err) (string/find "/google-gemini-cli signs in again" (err :provider-error))) (string/format "%j" err))
  (check (some |(and (= "google-gemini-cli" ($ 0)) (string/find "could not be refreshed" ($ 1))) (organism/standing-notices))))

(deftest "a code pasted from another machine finishes the sign-in"
  (signin/save "google-gemini-cli" nil)
  (array/push token-answers {:status 200 :body (json/encode {"access_token" "ya29.p" "refresh_token" "1//p" "expires_in" 3600})})
  (run "login")
  (def flow (get (signin/waiting "google-gemini-cli") :flow))
  (check (string/find "not for the sign-in" ((run "code http://127.0.0.1:1/oauth2callback?code=c&state=other") :text)))
  (check (string/find "code received"
                      ((run (string "code http://127.0.0.1:1/oauth2callback?code=pasted&state=" (flow :state))) :text)))
  (check (wait-until |(signin/entry "google-gemini-cli") 5))
  (check (= "pasted" ((signin/query-params ((last (requests-to "/oauth/token")) :body)) "code"))))

(deftest "/google-gemini-cli logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "google-gemini-cli")))
  (def p (run ""))
  (check (p :dialog))
  (def d (string/format "%j" (p :dialog)))
  (check (string/find "/google-gemini-cli login" d))
  (check (string/find "/google-gemini-cli code" d))
  (check (string/find "/google-gemini-cli logout" d))
  (check (string/find "not signed in" (p :text)))
  (check (string/has-prefix? "/google-gemini-cli has no choice named “frobnicate”: it takes " ((run "frobnicate") :text)))
  (check (string/find "no sign-in is waiting" ((run "code abc") :text))))

(deftest "stopping the cell takes the provider and its dialect back"
  (cells/unload-cell "google-gemini-cli")
  (check (nil? (get provider/registered-providers "google-gemini-cli")))
  (check (nil? (get provider/dialects "google-gemini-cli"))))

((server :stop))
(finish)
