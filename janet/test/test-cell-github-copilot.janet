# test-cell-github-copilot.janet -- the github-copilot cell end to end: the
# GitHub device sign-in (public and Enterprise), the kept token and its
# refresh, the credential order, one round per wire at the account's host,
# the listing, and the panel, against a local server standing in for
# GitHub and Copilot.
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

(def home (scratch-home "cell-github-copilot"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "COPILOT_GITHUB_TOKEN" nil)
(os/setenv "COPILOT_INTEGRATION_ID" nil)
(os/setenv "OPENAI_API_KEY" "sk-openai-never-sent")
(os/setenv "ANTHROPIC_API_KEY" "sk-ant-never-sent")

(def said @[])
(organism/on-live (fn [p &opt _] (when (= "organism.notice" (p "type")) (array/push said (p "text")))))

(defn sse [& events] (string ;(map |(string "data: " (json/encode $) "\n\n") events)))

(def anthropic-stream
  (sse {"type" "message_start" "message" {"id" "m" "usage" {"input_tokens" 3}}}
       {"type" "content_block_start" "index" 0 "content_block" {"type" "text" "text" ""}}
       {"type" "content_block_delta" "index" 0 "delta" {"type" "text_delta" "text" "ok from messages"}}
       {"type" "content_block_stop" "index" 0}
       {"type" "message_delta" "delta" {"stop_reason" "end_turn"} "usage" {"output_tokens" 1}}
       {"type" "message_stop"}))
(def responses-stream
  (sse {"type" "response.output_text.delta" "item_id" "m" "delta" "ok from responses"}
       {"type" "response.output_item.done" "output_index" 0
        "item" {"type" "message" "content" [{"type" "output_text" "text" "ok from responses"}]}}
       {"type" "response.completed" "response" {"usage" {"input_tokens" 3 "output_tokens" 1}}}))
(def chat-stream
  (string (sse {"choices" [{"delta" {"content" "ok from chat"}}]}
               {"choices" [{"delta" {} "finish_reason" "stop"}] "usage" {"prompt_tokens" 3 "completion_tokens" 1}})
          "data: [DONE]\n\n"))

# What the stand-in answers: a scripted poll per entry (popped from the end),
# else the token; whether Copilot refuses the chat identity.
(def polls @[])
(def answer @{:token "gho_new" :refuse-chat false})

(defn refused? [req]
  (and (answer :refuse-chat) (= "copilot-chat" (get-in req [:headers "copilot-integration-id"]))))

(def server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (cond
        (string/has-suffix? "/login/device/code" p)
        {:status 200 :body (json/encode {"device_code" "dev-1" "user_code" "ABCD-1234"
                                         "verification_uri" "https://github.com/login/device"
                                         "interval" 5 "expires_in" 900})}
        (string/has-suffix? "/login/oauth/access_token" p)
        {:status 200 :body (or (array/pop polls) (json/encode {"access_token" (answer :token) "token_type" "bearer"}))}
        (= p "/api/copilot_internal/user")
        {:status 200 :body (json/encode {"endpoints" {"api" "https://api.individual.githubcopilot.com/"}})}
        (string/has-suffix? "/policy" p)
        (if (refused? req) {:status 403 :body "{\"error\":{\"message\":\"forbidden\"}}"} {:status 200 :body "{}"})
        (refused? req) {:status 403 :body "{\"error\":{\"message\":\"forbidden\"}}"}
        (string/has-suffix? "/v1/messages" p) {:status 200 :headers {"content-type" "text/event-stream"} :body anthropic-stream}
        (string/has-suffix? "/responses" p) {:status 200 :headers {"content-type" "text/event-stream"} :body responses-stream}
        (string/has-suffix? "/chat/completions" p) {:status 200 :headers {"content-type" "text/event-stream"} :body chat-stream}
        (string/has-suffix? "/models" p)
        {:status 200 :body (json/encode {"data" [{"id" "gpt-5.5" "name" "GPT-5.5"
                                                  "capabilities" {"type" "chat" "limits" {"max_context_window_tokens" 400000}}}
                                                 {"id" "claude-opus-9" "capabilities" {"type" "chat"}}
                                                 {"id" "text-embedding-3-small" "capabilities" {"type" "embeddings"}}]})}
        {:status 404 :body "no"}))))

(def cell (cells/install "github-copilot"))
(defn env [] (get-in cells/state [:cells "github-copilot" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["github-copilot"] nil)
  (config/set-in! ["github-copilot"] {"enabled" true})
  (cells/reload-cell "github-copilot")
  (def ep (cell-fn "endpoints"))
  (def u (server :url))
  (put ep :hosts @{"github.com" (string u "/gh") "acme.ghe.com" (string u "/ghe")
                   "api.github.com" (string u "/api")
                   "api.githubcopilot.com" (string u "/copilot")
                   "api.individual.githubcopilot.com" (string u "/individual")
                   "api.business.githubcopilot.com" (string u "/business")
                   "copilot-api.acme.ghe.com" (string u "/ent")})
  (put ep :poll-floor 0.01)
  (put ep :poll-scale 0.01)
  (get-in cells/state [:cells "github-copilot" :status]))

(defn run [line] (cells/command-answer "github-copilot" line nil))
(defn spec [] (get (provider/providers) "github-copilot"))
(defn key [] (provider/credential "github-copilot" (spec)))
(defn requests-to [suffix] (filter |(string/has-suffix? suffix ($ :path)) (server :requests)))
(defn form [req] (signin/query-params (req :body)))
(defn sign-in-as [&opt fields] (signin/save "github-copilot" (merge @{"access_token" "gho_signed" "refresh_token" "gho_signed"} (or fields {}))))

(def hi [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}])

(defn round
  "One real round of MODEL: [the message, the request the stand-in got]."
  [model &opt messages]
  (def t (provider/target {"provider" "github-copilot" "model" model "effort" "high"}))
  (put t "key" (provider/credential "github-copilot" (t "spec")))
  (def before (length (server :requests)))
  (def r (provider/stream-once t "sys" (or messages hi) [] (fn [_])))
  [r (last (server :requests)) (- (length (server :requests)) before)])

# ---------------------------------------------------------------- tests

(deftest "the cell installs and registers github-copilot, each model on its wire"
  (check (= :loaded (start)) (get-in cells/state [:cells "github-copilot" :error]))
  (def s (spec))
  (check s "github-copilot is a provider")
  (check (= 53 (length (s "models"))) "the bundled rows")
  (check (= "anthropic" (provider/dialect-of "github-copilot" s "claude-sonnet-4.5")) "Claude on Messages")
  (check (= "openai-responses" (provider/dialect-of "github-copilot" s "gpt-5.5")) "GPT-5 on Responses")
  (check (= "openai-completions" (provider/dialect-of "github-copilot" s "gpt-4.1")) "the rest on chat")
  (check (= "anthropic" ((cell-fn "routed-sdk") "claude-opus-9")) "an unlisted Claude by omp's route")
  (check (= "openai-responses" ((cell-fn "routed-sdk") "mai-2")) "an unlisted MAI model on Responses")
  (check (not (index-of "github-copilot" (provider/connected-provider-ids))) "not connected before a sign-in"))

(deftest "the account's host: a plan's or an Enterprise's, and a relay stays"
  (def account-base (cell-fn "account-base"))
  (check (= "https://api.individual.githubcopilot.com"
            (account-base "https://api.githubcopilot.com" nil "https://api.individual.githubcopilot.com")))
  (check (= "https://copilot-api.acme.ghe.com" (account-base "https://api.githubcopilot.com" "acme.ghe.com" nil)))
  (check (= "https://relay.example" (account-base "https://relay.example" "acme.ghe.com" "https://api.individual.githubcopilot.com")))
  (check (= "acme.ghe.com" ((cell-fn "enterprise-domain") "https://ACME.ghe.com/")))
  (check (nil? ((cell-fn "enterprise-domain") "github.com")) "public GitHub is no Enterprise")
  (check (= ["ghu_x" "acme.ghe.com" "https://api.business.githubcopilot.com"]
            ((cell-fn "parse-api-key") "{\"token\":\"ghu_x\",\"enterpriseUrl\":\"acme.ghe.com\",\"apiEndpoint\":\"https://api.business.githubcopilot.com/\"}"))
         "omp's key envelope"))

(deftest "with no sign-in and no token, no other vendor's key is sent"
  (check (= "public" (key)))
  (def before (length (server :requests)))
  (def r (try (round "gpt-4.1") ([e] e)))
  (check (and (dictionary? r) (string/find "/github-copilot" (or (r :provider-error) ""))) (string/format "%j" r))
  (check (= before (length (server :requests))) "nothing is sent"))

(deftest "COPILOT_GITHUB_TOKEN answers, at the plan host GitHub names once"
  (os/setenv "COPILOT_GITHUB_TOKEN" "ghp_env")
  (check (= "ghp_env" (key)))
  (check (index-of "github-copilot" (provider/connected-provider-ids)) "connected by the token")
  (def [r req] (round "gpt-4.1"))
  (check (string/find "ok from chat" (string/format "%j" r)))
  (check (= "/individual/chat/completions" (req :path)) "the plan's own host")
  (check (= "Bearer ghp_env" (get-in req [:headers "authorization"])))
  (round "gpt-5.5")
  (def asked (requests-to "/copilot_internal/user"))
  (check (= 1 (length asked)) "asked once per token")
  (check (= "token ghp_env" (get-in (first asked) [:headers "authorization"])))
  (check (string/has-prefix? "copilot/" (get-in (first asked) [:headers "user-agent"]))))

(deftest "a key /connect saved answers before the variable; the sign-in before the variable"
  (account/save-provider-api-key "github-copilot" "ghp_saved")
  (check (= "ghp_saved" (key)))
  (account/save-provider-api-key "github-copilot" nil)
  (sign-in-as {"api_endpoint" "https://api.business.githubcopilot.com"})
  (check (= "gho_signed" (key)) "the sign-in, not COPILOT_GITHUB_TOKEN")
  (def [_ req] (round "claude-sonnet-4.5"))
  (check (= "/business/v1/messages" (req :path)) "at the plan host the sign-in learned")
  (os/setenv "COPILOT_GITHUB_TOKEN" nil))

(deftest "a sign-in that came due is refreshed without the network"
  (def soon (+ (signin/now) 30))
  (sign-in-as {"expires_at" soon "api_endpoint" "https://api.individual.githubcopilot.com"})
  (def before (length (server :requests)))
  (check (= "gho_signed" (key)) "the GitHub token stays the token")
  (check (= before (length (server :requests))) "no exchange")
  (def e (signin/entry "github-copilot"))
  (check (nil? (e "expires_at")) "written back with no expiry")
  (check (= "https://api.individual.githubcopilot.com" (e "api_endpoint")) "the plan host kept"))

(deftest "a Claude round goes to Messages under /v1 with Copilot's identity and no beta"
  (sign-in-as)
  (def [r req] (round "claude-sonnet-4.5"))
  (check (string/find "ok from messages" (string/format "%j" r)))
  (def h (req :headers))
  (check (= "/copilot/v1/messages" (req :path)) (req :path))
  (check (= "Bearer gho_signed" (h "authorization")) "the GitHub token as bearer")
  (check (nil? (h "x-api-key")) "no Anthropic key header")
  (check (nil? (h "anthropic-beta")) "no beta: Copilot refuses them")
  (check (= "2023-06-01" (h "anthropic-version")))
  (check (= "true" (h "anthropic-dangerous-direct-browser-access")))
  (check (= "copilot/1.0.82" (h "user-agent")))
  (check (= "copilot/1.0.82" (h "editor-version")))
  (check (= "copilot-chat" (h "copilot-integration-id")) "the chat identity first")
  (check (= "copilot-sdk" (h "copilot-harness-id")))
  (check (= "user" (h "x-initiator")))
  (check (= "conversation-user" (h "x-interaction-type")))
  (check (= "2026-08-01" (h "x-github-api-version")))
  (check (nil? (h "copilot-vision-request")))
  (check (= "claude-sonnet-4.5" ((json/decode (req :body)) "model")))
  (check (not (string/find "sk-ant" (string/format "%j" h))) "Anthropic's key never rides"))

(deftest "a GPT-5 round goes to Responses at the plan's host"
  (sign-in-as {"api_endpoint" "https://api.individual.githubcopilot.com"})
  (def [r req] (round "gpt-5.5"))
  (check (string/find "ok from responses" (string/format "%j" r)))
  (check (= "/individual/responses" (req :path)))
  (check (= "Bearer gho_signed" (get-in req [:headers "authorization"])))
  (check (= "conversation-agent" (get-in req [:headers "openai-intent"])))
  (check (= "gpt-5.5" ((json/decode (req :body)) "model"))))

(deftest "an Enterprise round goes to its instance as the CLI"
  (sign-in-as {"enterprise_url" "acme.ghe.com"})
  (def [_ req] (round "gpt-4.1"))
  (check (= "/ent/chat/completions" (req :path)))
  (check (= "copilot-developer-cli" (get-in req [:headers "copilot-integration-id"]))))

(deftest "a round after a tool is the agent's, and an image is flagged"
  (sign-in-as)
  (def after-tool [@{"role" "user" "content" [@{"type" "text" "text" "read it"}]}
                   @{"role" "assistant" "content" [@{"type" "tool_call" "id" "c1" "name" "eval" "input" @{}}]}
                   @{"role" "tool" "content" [@{"type" "tool_result" "id" "c1" "text" "done"}]}])
  (def [_ req] (round "gpt-4.1" after-tool))
  (check (= "agent" (get-in req [:headers "x-initiator"])) "a tool result's round is not billed as the operator's")
  (check (= "conversation-agent" (get-in req [:headers "x-interaction-type"])))
  (def [_ req2] (round "claude-sonnet-4.5" after-tool))
  (check (= "agent" (get-in req2 [:headers "x-initiator"])) "a Messages tool_result too")
  (def [_ req3] (round "gpt-4.1" [@{"role" "user" "content" [@{"type" "text" "text" "see"}
                                                             @{"type" "image" "media_type" "image/png" "data" "iVBORw0KGgo="}]}]))
  (check (= "true" (get-in req3 [:headers "copilot-vision-request"])))
  (check (= "user" (get-in req3 [:headers "x-initiator"]))))

(deftest "COPILOT_INTEGRATION_ID pins the identity"
  (sign-in-as {"enterprise_url" "acme.ghe.com"})
  (os/setenv "COPILOT_INTEGRATION_ID" "vscode-chat")
  (def [_ req] (round "gpt-4.1"))
  (check (= "vscode-chat" (get-in req [:headers "copilot-integration-id"])))
  (os/setenv "COPILOT_INTEGRATION_ID" nil))

(deftest "/github-copilot login answers the page and the code, and the poll keeps the token"
  (signin/save "github-copilot" nil)
  (array/clear said)
  (def before (length (server :requests)))
  (array/push polls "{\"error\":\"authorization_pending\"}")
  (def a (run "login"))
  (check (string/find "https://github.com/login/device" (a :text)) (a :text))
  (check (string/find "ABCD-1234" (a :text)) "the code to type")
  (check (wait-until |(some |(string/find "github-copilot: signed in" $) said) 10) "the outcome is said")
  (check (nil? (get-in organism/state [:notices "github-copilot"])) "and does not stand")
  (def e (signin/entry "github-copilot"))
  (check (= "gho_new" (e "access_token")))
  (check (= "gho_new" (e "refresh_token")))
  (check (nil? (e "expires_at")) "a GitHub token keeps no expiry")
  (check (= "https://api.individual.githubcopilot.com" (e "api_endpoint")))
  (check (nil? (e "enterprise_url")))
  (check-mode (signin/auth-path) 8r600 "auth.json stays owner-only")
  (def mine (array/slice (server :requests) before))
  (def device (find |(= "/gh/login/device/code" ($ :path)) mine))
  (check (= "Ov23li8tweQw6odWQebz" ((form device) "client_id")))
  (check (= "read:user" ((form device) "scope")))
  (check (= "copilot-developer-action/0.0.1" (get-in device [:headers "user-agent"])))
  (def tokens (filter |(= "/gh/login/oauth/access_token" ($ :path)) mine))
  (check (= 2 (length tokens)) "one pending poll, then the token")
  (check (= "urn:ietf:params:oauth:grant-type:device_code" ((form (first tokens)) "grant_type")))
  (check (= "dev-1" ((form (first tokens)) "device_code")))
  (def policies (filter |(string/has-suffix? "/policy" ($ :path)) mine))
  (check (= 53 (length policies)) "every bundled model's policy")
  (check (find |(= "/individual/models/claude-sonnet-4.5/policy" ($ :path)) policies) "at the plan's host")
  (def ph ((first policies) :headers))
  (check (= "Bearer gho_new" (ph "authorization")))
  (check (= "copilot-chat" (ph "copilot-integration-id")))
  (check (= "chat-policy" (ph "openai-intent")))
  (check (= "2026-08-01" (ph "x-github-api-version")))
  (check (= "{\"state\":\"enabled\"}" ((first policies) :body)))
  (check (some |(string/find "53 of 53 models enabled" $) said))
  (check (string/find "signed in" ((run "status") :text))))

(deftest "an Enterprise sign-in names its domain and the Copilot CLI's client"
  (signin/save "github-copilot" nil)
  (array/clear said)
  (put answer :token "ghu_ent")
  (def before (length (server :requests)))
  (def a (run "login https://acme.ghe.com/"))
  (check (string/find "acme.ghe.com" (a :text)) (a :text))
  (check (wait-until |(some |(string/find "github-copilot: signed in to acme.ghe.com" $) said) 10))
  (def device (find |(= "/ghe/login/device/code" ($ :path)) (array/slice (server :requests) before)))
  (check device "asked at the instance")
  (check (= "Ov23ctDVkRmgkPke0Mmm" ((form device) "client_id")))
  (check (= "acme.ghe.com" ((signin/entry "github-copilot") "enterprise_url")))
  (check (string/find "is not a GitHub Enterprise URL" ((run "login ???") :text)))
  (put answer :token "gho_new"))

(deftest "an organization that refuses the chat identity: the CLI's is where rounds start"
  (signin/save "github-copilot" nil)
  (array/clear said)
  (put answer :refuse-chat true)
  (put answer :token "gho_biz")
  (def before (length (server :requests)))
  (run "login")
  (check (wait-until |(some |(string/find "53 of 53 models enabled" $) said) 10) (string/format "%j" said))
  (def ids (map |(get-in $ [:headers "copilot-integration-id"])
                (filter |(string/has-suffix? "/claude-sonnet-4.5/policy" ($ :path)) (array/slice (server :requests) before))))
  (check (deep= @["copilot-chat" "copilot-developer-cli"] ids) "one retry, as the CLI")
  (def [r req] (round "gpt-4.1"))
  (check (string/find "ok from chat" (string/format "%j" r)) "the round clears the gate")
  (check (= "copilot-developer-cli" (get-in req [:headers "copilot-integration-id"])))
  (put answer :refuse-chat false)
  (put answer :token "gho_new"))

(deftest "a refused sign-in stands as a notice"
  (signin/save "github-copilot" nil)
  (array/push polls "{\"error\":\"access_denied\",\"error_description\":\"the user said no\"}")
  (run "login")
  (check (wait-until |(get-in organism/state [:notices "github-copilot"]) 10))
  (check (string/find "the user said no" (get-in organism/state [:notices "github-copilot" :text])))
  (check (nil? (signin/entry "github-copilot"))))

(deftest "/models asks the account's host for its chat models"
  (sign-in-as {"api_endpoint" "https://api.individual.githubcopilot.com"})
  (def [rows err] (provider/list-provider-models "github-copilot"))
  (check (nil? err) err)
  (check (deep= @["claude-opus-9" "gpt-5.5"] (map |($ "id") rows)) "chat models only")
  (check (= 400000 ((find |(= "gpt-5.5" ($ "id")) rows) "context_window")))
  (def req (last (requests-to "/models")))
  (check (= "/individual/models" (req :path)) "at the account's host")
  (check (= "Bearer gho_signed" (get-in req [:headers "authorization"])))
  (check (= "copilot-developer-cli" (get-in req [:headers "copilot-integration-id"])))
  (check (= "user" (get-in req [:headers "x-initiator"])))
  (check (= "anthropic" (provider/dialect-of "github-copilot" (spec) "claude-opus-9"))
         "a listed model the rows lack rides omp's route")
  (signin/save "github-copilot" nil)
  (check (string/find "not signed in" (get (provider/list-provider-models "github-copilot") 1))))

(deftest "/github-copilot logout forgets the sign-in; typed alone it answers its panel"
  (sign-in-as)
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "github-copilot")))
  (check (string/find "not signed in" ((run "status") :text)))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (def prow (get-in p [:dialog "rows"]))
  (check (deep= @["/github-copilot login" "/github-copilot logout" "/github-copilot accounts"] (filter identity (map |(get-in $ ["run" "enter"]) prow))))
  (check (deep= @["/github-copilot login"] (filter identity (map |(get-in $ ["ask" "line"]) prow))))
  (check (string/has-prefix? "/github-copilot has no choice named “frobnicate”: it takes " ((run "frobnicate") :text))))

(deftest "stopping the cell takes the provider back"
  (cells/unload-cell "github-copilot")
  (check (nil? (get provider/registered-providers "github-copilot"))))

((server :stop))
(finish)
