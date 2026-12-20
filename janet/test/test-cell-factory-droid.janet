# test-cell-factory-droid.janet -- the factory-droid cell end to end: the
# WorkOS device sign-in and whoami, the kept token and its refresh, a round
# on each of Factory's four wires with the Factory CLI's identity, the EU
# host, against a local server standing in for WorkOS and Factory.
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
(import /nodecode/organism)

(def home (scratch-home "cell-factory-droid"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")
(os/setenv "FACTORY_DROID_API_KEY" nil)

(defn jwt [claims]
  (string (signin/base64url (json/encode {"alg" "none"})) "." (signin/base64url (json/encode claims)) ".sig"))

(def exp (+ (signin/now) 3600))
(def access (jwt {"sub" "user_1" "external_org_id" "org_ext_1" "exp" exp "email" "me@example.com"}))

(def polls @[])          # what the token endpoint answers a device poll next, newest last
(def refreshes @[])      # what it answers a refresh next
(def whoami @{"orgId" "org_ext_1" "region" "global" "inferenceRegion" "global"})

(defn sse [& frames] (string/join (map |(string "data: " $ "\n\n") frames)))

(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (def form (signin/query-params (req :body)))
      (cond
        (= p "/workos/device")
        {:status 200 :body (json/encode {"device_code" "dev-secret" "user_code" "ABCD-EFGH"
                                         "verification_uri" "https://example.test/device"
                                         "verification_uri_complete" "https://example.test/device?code=ABCD-EFGH"
                                         "interval" 0 "expires_in" 300})}
        (and (= p "/workos/token") (= (form "grant_type") "refresh_token"))
        (or (array/pop refreshes) {:status 400 :body (json/encode {"error" "invalid_grant"})})
        (= p "/workos/token")
        (case (array/pop polls)
          :pending {:status 400 :body (json/encode {"error" "authorization_pending"})}
          :denied {:status 400 :body (json/encode {"error" "access_denied"})}
          {:status 200 :body (json/encode {"access_token" access "refresh_token" "r-1" "organization_id" "org_workos_1"
                                           "user" {"email" "me@example.com" "id" "user_1"}})})
        (string/has-suffix? "/api/cli/whoami" p)
        {:status 200 :body (json/encode whoami)}
        (string/has-suffix? "/api/llm/o/v1/chat/completions" p)
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"choices" [{"delta" {"content" "ok from chat"}}]})
                    (json/encode {"choices" [{"delta" {} "finish_reason" "stop"}]}) "[DONE]")}
        (string/has-suffix? "/api/llm/o/v1/responses" p)
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"type" "response.output_text.delta" "item_id" "m1" "delta" "ok from responses"})
                    (json/encode {"type" "response.output_item.done" "output_index" 0
                                  "item" {"type" "message" "content" [{"type" "output_text" "text" "ok from responses"}]}})
                    (json/encode {"type" "response.completed" "response" {"usage" {"input_tokens" 1 "output_tokens" 1}}}))}
        (string/has-suffix? "/api/llm/a/v1/messages" p)
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"type" "message_start" "message" {"id" "m1" "usage" {"input_tokens" 1}}})
                    (json/encode {"type" "content_block_start" "index" 0 "content_block" {"type" "text" "text" ""}})
                    (json/encode {"type" "content_block_delta" "index" 0 "delta" {"type" "text_delta" "text" "ok from messages"}})
                    (json/encode {"type" "message_delta" "delta" {"stop_reason" "end_turn"} "usage" {"output_tokens" 1}})
                    (json/encode {"type" "message_stop"}))}
        (string/has-suffix? "/api/llm/g/v1/generate" p)
        {:status 200 :headers {"content-type" "text/event-stream"}
         :body (sse (json/encode {"candidates" [{"content" {"parts" [{"text" "ok from gemini"}
                                                                      {"functionCall" {"name" "read_file" "args" {"p" 1}}}]}
                                                 "finishReason" "STOP"}]}))}
        {:status 404 :body "no"}))))

(def cell (cells/install "factory-droid"))
(defn env [] (get-in cells/state [:cells "factory-droid" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["factory-droid"] nil)
  (config/set-in! ["factory-droid"] {})
  (cells/reload-cell "factory-droid")
  (def ep (cell-fn "endpoints"))
  (put ep :host (string (server :url) "/factory"))
  (put ep :eu-host (string (server :url) "/eu"))
  (put ep :device (string (server :url) "/workos/device"))
  (put ep :token (string (server :url) "/workos/token"))
  (put ep :min-interval 0.05)
  (get-in cells/state [:cells "factory-droid" :status]))

(defn run [line] (cells/command-answer "factory-droid" line nil))
(defn requests-to [suffix] (filter |(string/has-suffix? suffix ($ :path)) (server :requests)))
(def tool {"name" "read.file" "description" "read a file"
           "input_schema" {"type" "object" "properties" {"p" {"type" ["integer" "null"] "minimum" 0 "x-odd" 1}}
                           "required" ["p"]}})
(defn round [model &named effort tools messages session]
  (def t (provider/target {"provider" "factory-droid" "model" model "effort" (or effort "high")}))
  (put t "key" (provider/credential "factory-droid" (t "spec")))
  (when session (put t "session" session))
  (def r (provider/stream-once t "sys" (or messages [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}])
                               (or tools []) (fn [_])))
  [r (last (server :requests))])
(defn uuid? [s] (and (string? s) (peg/match ~(* (8 :h) "-" (4 :h) "-" (4 :h) "-" (4 :h) "-" (12 :h) -1) s)))

(deftest "the cell installs and registers its roster, each model on its wire"
  (check (= :loaded (start)) (get-in cells/state [:cells "factory-droid" :error]))
  (def spec (get (provider/providers) "factory-droid"))
  (check (= 48 (length (spec "models"))) "the roster discovery answers with no live flags")
  (defn sdk [m] (get (find |(= m ($ "id")) (spec "models")) "sdk"))
  (check (= "openai-completions" (sdk "kimi-k3")))
  (check (= "openai-responses" (sdk "gpt-5.5")))
  (check (= "anthropic" (sdk "claude-opus-5")))
  (check (= "factory-droid-google" (sdk "gemini-3.8-flash")))
  (check (get provider/dialects "factory-droid-google") "its Gemini dialect is registered")
  (def [rows err] (provider/list-provider-models "factory-droid"))
  (def k (find |(= "kimi-k3" ($ "id")) rows))
  (check (and k (= "Kimi K3" (k "display")) (= 196608 (k "context_window"))) "the listing is the roster")
  (check (nil? err))
  (check (= "e3b0c442-98fc-1c14-9afb-f4c8996fb924" ((cell-fn "deterministic-uuid") "")) "a session's id"))

(deftest "with no sign-in nothing else is sent, and a round says to sign in"
  (def spec (get (provider/providers) "factory-droid"))
  (check (= "public" (provider/credential "factory-droid" spec)) "no other vendor's key")
  (check (not (index-of "factory-droid" (provider/connected-provider-ids))))
  (def before (length (server :requests)))
  (def e (try (round "kimi-k3") ([e] e)))
  (check (and (dictionary? e) (string/find "/factory-droid signs in" (e :provider-error))) (string/format "%j" e))
  (check (= before (length (server :requests))) "nothing is sent"))

(deftest "/factory-droid login: the device code, the poll, whoami and the kept token"
  (array/push polls :complete :pending)
  (def a ((run "login") :text))
  (check (string/find "https://example.test/device?code=ABCD-EFGH" a) a)
  (check (string/find "Enter code: ABCD-EFGH" a))
  (check (not (string/find "dev-secret" a)) "the device code stays a secret")
  (check (string/find "waiting for the code ABCD-EFGH" ((run "status") :text)))
  (check (wait-until |(signin/entry "factory-droid") 5) "the token is kept")
  (def dev (first (requests-to "/workos/device")))
  (check (= "client_01HNM792M5G5G1A2THWPXKFMXB" ((signin/query-params (dev :body)) "client_id")))
  (def poll (signin/query-params ((last (requests-to "/workos/token")) :body)))
  (check (= "urn:ietf:params:oauth:grant-type:device_code" (poll "grant_type")))
  (check (= "dev-secret" (poll "device_code")))
  (check (= 2 (length (requests-to "/workos/token"))) "pending, then complete")
  (def who (last (requests-to "/api/cli/whoami")))
  (check (= (string "Bearer " access) (get-in who [:headers "authorization"])))
  (check (= "org_ext_1" (get-in who [:headers "x-factory-org-id"])))
  (def e (signin/entry "factory-droid"))
  (check (= access (e "access_token")))
  (check (= "r-1" (e "refresh_token")))
  (check (= exp (e "expires_at")) "the token's exp")
  (check (= "me@example.com" (e "email")))
  (check (= "user_1" (e "account_id")))
  (check (= "org_ext_1" (e "org_id")))
  (check (= "org_workos_1" (e "active_organization_id")))
  (check (= "global" (e "region")))
  (check (= "global" (e "inference_region")))
  (check (index-of "factory-droid" (provider/connected-provider-ids)))
  (check (string/find "signed in as me@example.com (org org_ext_1)" ((run "status") :text))))

(deftest "a chat round carries Factory's identity and the route's reasoning"
  (def [r req] (round "kimi-k3" :effort "high"))
  (check (string/find "ok from chat" (string/format "%j" r)))
  (check (= "/factory/api/llm/o/v1/chat/completions" (req :path)))
  (def h (req :headers))
  (check (= (string "Bearer " access) (h "authorization")) "the WorkOS token, as a bearer")
  (check (= "factory-cli/0.230.0" (h "user-agent")))
  (check (= "0.230.0" (h "x-client-version")))
  (check (= "cli" (h "x-factory-client")))
  (check (= "org_ext_1" (h "x-factory-org-id")))
  (check (= "fireworks" (h "x-api-provider")) "the rotation's first upstream")
  (check (= "registry_default" (h "x-provider-routing-source")))
  (check (uuid? (h "x-session-id")))
  (check (uuid? (h "x-assistant-message-id")))
  (check (= "application/json" (h "accept")))
  (check (= "6.25.0" (h "x-stainless-package-version")))
  (def body (json/decode (req :body)))
  (check (= "kimi-k3" (body "model")))
  (check (= "system" (get-in body ["messages" 0 "role"])))
  (check (= "You are Droid, an AI software engineering agent built by Factory." (get-in body ["messages" 0 "content"])))
  (check (= 65536 (body "max_tokens")) "the model's own ceiling")
  (check (= 1 (body "temperature")))
  (check (= "high" (body "reasoning_effort")))
  (check (= "preserved" (body "reasoning_history")) "Fireworks keeps the history")
  (check (nil? (body "prompt_cache_key")))
  (def [_ off] (round "kimi-k3" :effort "off"))
  (def body (json/decode (off :body)))
  (check (= "none" (body "reasoning_effort")))
  (check (nil? (body "reasoning_history"))))

(deftest "a session is the same id at every round"
  (def [_ a] (round "kimi-k3" :session "s-1"))
  (def [_ b] (round "kimi-k3" :session "s-1"))
  (check (= ((cell-fn "deterministic-uuid") "s-1") (get-in a [:headers "x-session-id"])))
  (check (= (get-in a [:headers "x-session-id"]) (get-in b [:headers "x-session-id"])))
  (check (not= (get-in a [:headers "x-assistant-message-id"]) (get-in b [:headers "x-assistant-message-id"]))))

(deftest "a Responses round as the CLI sends GPT"
  (def [r req] (round "gpt-5.5" :effort "high" :tools [tool] :session "s-2"))
  (check (string/find "ok from responses" (string/format "%j" r)))
  (check (= "/factory/api/llm/o/v1/responses" (req :path)))
  (def h (req :headers))
  (check (= "openai" (h "x-api-provider")))
  (check (= "org-bHuLtG1fGmYk5YaOihAAXFBw" (h "openai-platform")))
  (def body (json/decode (req :body)))
  (check (string/has-prefix? "You are Droid" (body "instructions")))
  (check (= "high" (get-in body ["reasoning" "effort"])))
  (check (= "auto" (get-in body ["reasoning" "summary"])))
  (check (= "low" (get-in body ["text" "verbosity"])))
  (check (= "24h" (body "prompt_cache_retention")))
  (check (= (h "x-session-id") (body "prompt_cache_key")))
  (check (= (h "x-session-id") (body "safety_identifier")))
  (check (= false (get-in body ["tools" 0 "strict"])))
  (check (= true (body "parallel_tool_calls")))
  (check (= "auto" (body "tool_choice")))
  (check (nil? (body "max_output_tokens")) "no output cap")
  (check (nil? (body "temperature"))))

(deftest "a Messages round: the identity block, adaptive thinking, the SDK's headers"
  (def [r req] (round "claude-opus-5" :effort "high" :tools [tool]))
  (check (string/find "ok from messages" (string/format "%j" r)))
  (check (= "/factory/api/llm/a/v1/messages" (req :path)))
  (def h (req :headers))
  (check (= (string "Bearer " access) (h "authorization")))
  (check (= "placeholder" (h "x-api-key")) "the SDK's placeholder, never a key")
  (check (= "0.70.1" (h "x-stainless-package-version")))
  (check (= "text/event-stream" (h "accept")))
  (check (= "cli" (h "x-app")))
  (check (= "anthropic" (h "x-api-provider")))
  (check (string/find "fine-grained-tool-streaming-2025-05-14" (or (h "anthropic-beta") "")) (h "anthropic-beta"))
  (def body (json/decode (req :body)))
  (check (= "You are Droid, an AI software engineering agent built by Factory." (get-in body ["system" 0 "text"])))
  (check (= "sys" (get-in body ["system" 1 "text"])))
  (check (= 128000 (body "max_tokens")))
  (check (= "adaptive" (get-in body ["thinking" "type"])))
  (check (= "summarized" (get-in body ["thinking" "display"])))
  (check (= "high" (get-in body ["output_config" "effort"])))
  (check (= true (get-in body ["tools" 0 "eager_input_streaming"])))
  (def [_ req] (round "claude-sonnet-4-5-20250929" :effort "medium"))
  (def body (json/decode (req :body)))
  (check (= {"type" "enabled" "budget_tokens" 12288} (freeze (body "thinking"))) (req :body))
  (check (string/find "interleaved-thinking-2025-05-14" (or (get-in req [:headers "anthropic-beta"]) ""))))

(deftest "a Gemini round on its own dialect: the model in the body, the names turned back"
  (def [r req] (round "gemini-3.8-flash" :effort "medium" :tools [tool]))
  (check (string/find "ok from gemini" (string/format "%j" r)))
  (def call (find |(= "tool_call" ($ "type")) (r "content")))
  (check (= "read.file" (get call "name")) "the wire name turned back")
  (check (= "/factory/api/llm/g/v1/generate" (req :path)))
  (def h (req :headers))
  (check (= (string "Bearer " access) (h "authorization")))
  (check (nil? (h "x-goog-api-key")) (string/format "%j" h))
  (check (= "*/*" (h "accept")))
  (check (= "google" (h "x-api-provider")))
  (check (= "session_lock" (h "x-provider-routing-source")) "Google's route is locked")
  (check (nil? (h "x-stainless-lang")))
  (def body (json/decode (req :body)))
  (check (= "gemini-3.8-flash" (body "model")))
  (check (string/has-prefix? "You are Droid" (get-in body ["systemInstruction" "parts" 0 "text"])))
  (check (= "MEDIUM" (get-in body ["generationConfig" "thinkingConfig" "thinkingLevel"])))
  (check (= 64 (get-in body ["generationConfig" "topK"])))
  (def decl (get-in body ["tools" 0 "functionDeclarations" 0]))
  (check (= "read_file" (decl "name")))
  (check (= "integer" (get-in decl ["parameters" "properties" "p" "type"])))
  (check (= true (get-in decl ["parameters" "properties" "p" "nullable"])))
  (check (nil? (get-in decl ["parameters" "properties" "p" "x-odd"])))
  (def contents [@{"role" "user" "content" [@{"type" "text" "text" "go"}]}
                 @{"role" "assistant" "content" [@{"type" "tool_call" "id" "c1" "name" "read.file" "input" @{"p" 1}}]}
                 @{"role" "tool" "content" [@{"type" "tool_result" "id" "c1" "name" "read.file" "text" ""}]}])
  (def [_ req] (round "gemini-3.8-flash" :tools [tool] :messages contents))
  (def body (json/decode (req :body)))
  (check (= "skip_thought_signature_validator" (get-in body ["contents" 1 "parts" 0 "thoughtSignature"])))
  (check (= "Tool execution succeeded." (get-in body ["contents" 2 "parts" 0 "functionResponse" "response" "result"]))))

(deftest "an EU account goes to the EU host and its own upstream"
  (signin/update-entry "factory-droid" {"region" "eu" "inference_region" "eu"})
  (def [r req] (round "glm-5.2" :effort "high"))
  (check (string/find "ok from chat" (string/format "%j" r)))
  (check (= "/eu/api/llm/o/v1/chat/completions" (req :path)))
  (def body (json/decode (req :body)))
  (check (= "mistral" (get-in req [:headers "x-api-provider"])) "the EU's own upstream")
  (check (= 65536 (body "max_tokens")) "the EU's limit")
  (check (= "high" (body "reasoning_effort")))
  (check (nil? (body "reasoning_history")))
  (def e (try (round "kimi-k3") ([e] e)))
  (check (and (dictionary? e) (string/find "unavailable in this account region" (e :provider-error))))
  (signin/update-entry "factory-droid" {"region" "global" "inference_region" "global"}))

(deftest "a token about to expire is refreshed with its organization, and whoami asked again"
  (def fresh (jwt {"sub" "user_1" "external_org_id" "org_ext_1" "exp" (+ (signin/now) 7200)}))
  (signin/update-entry "factory-droid" {"expires_at" (+ (signin/now) 30)})
  (array/push refreshes {:status 200 :body (json/encode {"access_token" fresh "refresh_token" "r-2"})})
  (def whos (length (requests-to "/api/cli/whoami")))
  (check (= fresh (provider/credential "factory-droid" (get (provider/providers) "factory-droid"))))
  (def f (signin/query-params ((last (requests-to "/workos/token")) :body)))
  (check (= "refresh_token" (f "grant_type")))
  (check (= "r-1" (f "refresh_token")))
  (check (= "org_workos_1" (f "organization_id")) "the WorkOS organization the last answer named")
  (check (= (inc whos) (length (requests-to "/api/cli/whoami"))))
  (def e (signin/entry "factory-droid"))
  (check (= "r-2" (e "refresh_token")))
  (check (= "org_ext_1" (e "org_id")))
  (check (= "me@example.com" (e "email")) "kept from the entry")
  (signin/update-entry "factory-droid" {"expires_at" (- (signin/now) 10)})
  (def err (try (provider/credential "factory-droid" (get (provider/providers) "factory-droid")) ([e] e)))
  (check (and (dictionary? err) (string/find "token refresh failed" (err :provider-error))) (string/format "%j" err)))

(deftest "/factory-droid logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "factory-droid")))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (def d (string/format "%j" (p :dialog)))
  (check (string/find "/factory-droid login" d))
  (check (string/find "/factory-droid logout" d))
  (check (string/find "not signed in" (p :text)))
  (check (string/has-prefix? "/factory-droid has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "a denied code fails the sign-in with a notice"
  (array/push polls :denied)
  (run "login")
  (check (wait-until |(nil? (signin/waiting "factory-droid")) 5) "the sign-in ends")
  (check (nil? (signin/entry "factory-droid")))
  (check (some |(and (= "factory-droid" ($ 0)) (string/find "denied" ($ 1))) (organism/standing-notices))))

(deftest "stopping the cell takes the provider and its dialect back"
  (cells/unload-cell "factory-droid")
  (check (nil? (get provider/registered-providers "factory-droid")))
  (check (nil? (get provider/dialects "factory-droid-google"))))

((server :stop))
(finish)
