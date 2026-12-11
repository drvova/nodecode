# test-provider.janet -- provider resolution as upstream's config documents
# it: the default model, sdk inference, base_url composition, key order.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/json)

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

(finish)
