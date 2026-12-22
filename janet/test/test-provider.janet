# test-provider.janet -- provider resolution as upstream's config documents
# it: the default model, sdk inference, base_url composition, key order.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/json)
(import /test/channel-mock)

(def home (scratch-home "provider"))
(each v ["NODECODE_PROVIDER" "NODECODE_MODEL" "NODECODE_API_KEY" "NODECODE_ENDPOINT" "NODECODE_REASONING_EFFORT"
         "ANTHROPIC_API_KEY" "OPENAI_API_KEY" "GOOGLE_API_KEY" "GEMINI_API_KEY" "ANTHROPIC_AUTH_TOKEN" "LOCAL_API_KEY"]
  (os/setenv v nil))

(defn cfg [c] (write-config home c) (config/invalidate))
(defn url-of [t] (((provider/dialects ((t "spec") "sdk")) :request) "sys" @[] @[] (merge t {"key" "k"})))

(deftest "general.default_model names the target"
  (cfg {"general" {"default_model" {"provider" "anthropic" "model" "claude-x" "effort" "high"}}})
  (def t (provider/target))
  (check (= ["anthropic" "claude-x" "high"] [(t "provider") (t "model") (t "effort")]))
  (check (not (t "unconfigured")))
  (check (= "https://api.anthropic.com/v1/messages" ((url-of t) :url)) "the default endpoint + /messages"))

(deftest "sdk picks the dialect and base_url keeps its version segment"
  (cfg {"general" {"default_model" {"provider" "local" "model" "gemma"}}
        "providers" {"local" {"sdk" "openai-completions" "base_url" "http://127.0.0.1:8000/v1/"}}})
  (check (= "http://127.0.0.1:8000/v1/chat/completions" ((url-of (provider/target)) :url)) "trailing slash trimmed"))

(deftest "an id that names a dialect needs no sdk"
  (cfg {"general" {"default_model" {"provider" "google" "model" "gemini-x"}}})
  (check (= "https://generativelanguage.googleapis.com/v1beta/models/gemini-x:streamGenerateContent?alt=sse"
            ((url-of (provider/target)) :url)))
  (cfg {"general" {"default_model" {"provider" "openai" "model" "gpt-x"}}})
  (check (= "https://api.openai.com/v1/responses" ((url-of (provider/target)) :url))))

(deftest "an unknown id with no sdk is unconfigured"
  (cfg {"general" {"default_model" {"provider" "mystery" "model" "m"}} "providers" {"mystery" {"base_url" "http://x/v1"}}})
  (check ((provider/target) "unconfigured")))

(deftest "models[].sdk overrides the provider's dialect for one model"
  (cfg {"general" {"default_model" {"provider" "hub" "model" "claude-on-hub"}}
        "providers" {"hub" {"sdk" "openai-completions" "base_url" "http://h/v1"
                            "models" [{"id" "claude-on-hub" "sdk" "anthropic"}]}}})
  (check (= "http://h/v1/messages" ((url-of (provider/target)) :url))))

(deftest "NODECODE_* variables outrank the config"
  (cfg {"general" {"default_model" {"provider" "anthropic" "model" "a"}}})
  (os/setenv "NODECODE_MODEL" "b")
  (os/setenv "NODECODE_REASONING_EFFORT" "low")
  (os/setenv "NODECODE_ENDPOINT" "http://override/full")
  (def t (provider/target))
  (check (= "b" (t "model")))
  (check (= "low" (t "effort")))
  (check (= "http://override/full" ((url-of t) :url)) "the endpoint is used whole")
  (each v ["NODECODE_MODEL" "NODECODE_REASONING_EFFORT" "NODECODE_ENDPOINT"] (os/setenv v nil)))

(deftest "keys come in upstream's order"
  (def spec {"sdk" "openai-completions"})
  (check (= "public" (provider/credential "local" spec)) "nothing set: public")
  (os/setenv "OPENAI_API_KEY" "from-dialect")
  (check (= "from-dialect" (provider/credential "local" spec)))
  (os/setenv "LOCAL_API_KEY" "from-id")
  (check (= "from-id" (provider/credential "local" spec)) "<ID>_API_KEY before the dialect's")
  (spit (util/path-join home "auth.json") (json/encode {"api_keys" {"local" {"key" "from-auth"}}}))
  (check (= "from-auth" (provider/credential "local" spec)) "auth.json before the environment")
  (check (= "from-config" (provider/credential "local" (merge spec {"api_key" "from-config"}))) "the config before auth.json")
  (os/setenv "NODECODE_API_KEY" "from-nodecode")
  (check (= "from-nodecode" (provider/credential "local" (merge spec {"api_key" "from-config"}))) "NODECODE_API_KEY first")
  (os/setenv "NODECODE_API_KEY" nil)
  (check (= "cmd-key" (provider/credential "local" (merge spec {"api_key" "!printf cmd-key"}))) "a !command key runs")
  (check (try (do (provider/credential "local" (merge spec {"api_key" "!exit 3"})) false) ([e] true)) "a failing key command fails resolution")
  (os/setenv "ANTHROPIC_AUTH_TOKEN" "tok")
  (os/rm (util/path-join home "auth.json"))
  (check (= "tok" (provider/credential "anthropic" {"sdk" "anthropic"})) "ANTHROPIC_AUTH_TOKEN for anthropic")
  (check (= "from-dialect" (provider/credential "other" {"sdk" "openai-completions"}))))

(defn chat-body [model base messages]
  (json/decode ((provider/completions-request "sys" messages @[]
                  @{"model" model "effort" "off" "key" "k"
                    "spec" {"sdk" "openai-completions" "base_url" base}}) :body)))

(def history
  @[@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}
    @{"role" "assistant" "content" [@{"type" "text" "text" "plain"}]}
    @{"role" "user" "content" [@{"type" "text" "text" ""}]}
    @{"role" "assistant" "content" [@{"type" "thinking" "text" "hmm"} @{"type" "text" "text" "a"}
                                    @{"type" "tool_call" "id" "c1" "name" "eval" "input" @{}}]}
    @{"role" "tool" "content" [@{"type" "tool_result" "id" "c1" "name" "eval" "text" "ok"}]}])

(defn assistants [body] (filter |(= "assistant" ($ "role")) (body "messages")))

(deftest "chat wire: reasoning_content rides back on every assistant message"
  (def b (chat-body "deepseek-chat" "https://api.deepseek.com/v1" history))
  (check (deep= @["" "hmm"] (map |($ "reasoning_content") (assistants b))) "backfilled \"\" and carried")
  (check (= 1 (length (filter |(= "user" ($ "role")) (b "messages")))) "an empty user message is left out")
  (def k (chat-body "kimi-k2-thinking" "https://api.moonshot.ai/v1" (slice history 0 2)))
  (check (deep= @[""] (map |($ "reasoning_content") (assistants k))) "a Kimi thinking model: backfilled")
  (def plain (chat-body "gpt-x" "https://x.test/v1" (slice history 0 2)))
  (check (nil? ((first (assistants plain)) "reasoning_content")) "no thinking model, no reasoning: no key")
  (def other (chat-body "gpt-x" "https://x.test/v1" history))
  (check (deep= @["" "hmm"] (map |($ "reasoning_content") (assistants other))) "a history carrying reasoning backfills"))

(deftest "chat wire: Mistral gets no reasoning_content"
  (def b (chat-body "magistral-medium" "https://api.mistral.ai/v1" history))
  (check (all |(nil? ($ "reasoning_content")) (assistants b)))
  (def d (chat-body "deepseek-r1" "https://api.mistral.ai/v1" history))
  (check (all |(nil? ($ "reasoning_content")) (assistants d)) "even for a thinking-mode model"))

(defn fold [events]
  (def f (provider/completions-folder (fn [_])))
  (each e events ((f :on-event) {:data (json/encode e)}))
  ((f :result)))

(deftest "chat stream: reasoning keys, presence and Mistral's typed chunks"
  (def r (fold [{"choices" [{"delta" {"reasoning_content" "" "reasoning" "deep"}}]}
                {"choices" [{"delta" {"content" "ans"} "finish_reason" "stop"}]}]))
  (check (= "deep" (get-in r ["content" 0 "text"])) "the first non-empty key")
  (def e (fold [{"choices" [{"delta" {"reasoning_content" ""}}]}
                {"choices" [{"delta" {"content" "ans"}}]}]))
  (check (deep= @{"type" "thinking" "text" ""} (get-in e ["content" 0])) "an empty key is kept")
  (def m (fold [{"choices" [{"delta" {"content" [{"type" "thinking" "thinking" [{"type" "text" "text" "think "}]}]}}]}
                {"choices" [{"delta" {"content" [{"type" "thinking" "thinking" [{"type" "text" "text" "more"}]}
                                                 {"type" "text" "text" "Hel"}]}}]}
                {"choices" [{"delta" {"content" "lo"}}]}]))
  (check (deep= @["think more" "Hello"] (map |($ "text") (m "content"))) "thinking chunks, then text"))

(deftest "the target says whether a rung was chosen, apart from Default's"
  (cfg {"general" {"default_model" {"provider" "anthropic" "model" "m1"}}})
  (def t (provider/target))
  (check (= "medium" (t "effort")) "Default resolves to a rung")
  (check (= false (t "effort_set")) "but none was chosen")
  (check (= true ((provider/target {"effort" "high"}) "effort_set")) "a pin's rung is chosen")
  (cfg {"general" {"default_model" {"provider" "anthropic" "model" "m1" "effort" "low"}}})
  (check (= true ((provider/target) "effort_set")) "so is the default's"))

(deftest "the default model's rung is not taken by a session pinned to another model"
  (cfg {"general" {"default_model" {"provider" "anthropic" "model" "m1" "effort" "high"}}})
  (def other (provider/target {"provider" "anthropic" "model" "m2"}))
  (check (= false (other "effort_set")) "a pin to another model runs on its own Default")
  (check (= "medium" (other "effort")) (string (other "effort")))
  (def same (provider/target {"provider" "anthropic" "model" "m1"}))
  (check (= "high" (same "effort")) "a pin naming the default's model keeps its rung")
  (check (= "low" ((provider/target {"provider" "anthropic" "model" "m2" "effort" "low"}) "effort"))
         "the pin's own rung answers for it"))

(deftest "a key check asks what only a key opens, and says when nothing there does"
  (check (= "https://openrouter.ai/api/v1/key"
            ((provider/key-check-request "openrouter" (get (provider/providers) "openrouter") "made-up") :url))
         "OpenRouter lists its models to anyone: its key is asked about")
  (var open true)
  (var status 200)
  (def srv (channel-mock/start (fn [req] [(if (or open (= "Bearer made-up-good" (get-in req [:headers "authorization"]))) status 401) @{"error" @{"message" (get-in req [:headers "authorization"])}}])))
  (def spec {"sdk" "openai-completions" "base_url" (string (srv :url) "/v1")})
  (defn verdict [key] ((provider/check-key "hub" spec key 5) 0))
  (check (= :unchecked (verdict "made-up")) "a listing open to anyone checks no key")
  (set open false)
  (check (= :works (verdict "made-up-good")))
  (check (= :refused (verdict "made-up")))
  (check (nil? (string/find "made-up" (((provider/check-key "hub" spec "made-up" 5) 1) :body))) "a refusal that says the key back is not handed on")
  (check (nil? (string/find "made-up" ((provider/check-key "g" {"sdk" "google" "base_url" "nowhere"} "made-up" 5) 1))) "nor an address that carries it")
  (set status 500)
  (check (= :unreachable (verdict "made-up-good")))
  ((srv :close))
  (check (= :unreachable (verdict "made-up")) "nothing listening there"))

(finish)
