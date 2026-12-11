# provider.janet -- model providers: targets, credentials, the four wire
# dialects, streaming, the retry ladder and fallback.
#
# SPDX-License-Identifier: MIT
#
# Canonical messages (string keys throughout, as the log keeps them):
#   {"role" "user"      "content" [{"type" "text" "text" ...} {"type" "image" "media_type" ... "data" ...}]}
#   {"role" "assistant" "content" [{"type" "text" ...} {"type" "thinking" "text" ... "signature" ...}
#                                  {"type" "tool_call" "id" ... "name" ... "input" {...}}
#                                  {"type" "opaque" "dialect" ... "item" {...}}]}
#   {"role" "tool"      "content" [{"type" "tool_result" "id" ... "name" ... "text" ... "is_error" bool}]}
# A dialect turns (system, messages, tools, target) into an HTTP request and
# folds the server-sent events of its response into one assistant message,
# calling on-delta with {"kind" "text"|"thinking"|"tool_call" ...} as text
# arrives.

(import ./util)
(import ./json)
(import ./http)
(import ./config)
(import ./registry)
(import ./provider-websocket)

(def efforts ["off" "minimal" "low" "medium" "high" "xhigh" "max"])

(def- thinking-budgets
  {"minimal" 1024 "low" 2048 "medium" 8192 "high" 16384 "xhigh" 32000 "max" 64000})

# ----------------------------------------------------------- providers

# The dialects and the endpoint each defaults to (base_url includes the
# version segment; the dialect appends its own path).
(def default-endpoints
  {"anthropic" "https://api.anthropic.com/v1"
   "openai-completions" "https://opencode.ai/zen/v1"
   "openai-responses" "https://api.openai.com/v1"
   "google" "https://generativelanguage.googleapis.com/v1beta"})

(def builtin-providers
  @{"anthropic" {"sdk" "anthropic" "models" [{"id" "claude-opus-5-5"} {"id" "claude-sonnet-5-5"} {"id" "claude-haiku-5-5"}]}
    "openai" {"sdk" "openai-responses"}
    "google" {"sdk" "google"}
    "openrouter" {"sdk" "openai-completions" "base_url" "https://openrouter.ai/api/v1"}
    "ollama" {"sdk" "openai-completions" "base_url" "http://127.0.0.1:11434/v1"}})

(def registered-providers @{})

(defn register-provider
  "Add or replace a provider NAME (a cell's seam): {\"sdk\" \"base_url\" \"api_key\" \"models\" \"headers\"}."
  [name spec]
  (put registered-providers (string name) spec))

(defn providers
  "Every provider: shipped, registered by cells, then the config's own."
  []
  (def out @{})
  (eachp [k v] builtin-providers (put out k v))
  (eachp [k v] registered-providers (put out k v))
  (eachp [k v] (or (config/get-in ["providers"]) {})
    (put out k (if (out k) (util/deep-merge (out k) v) v)))
  out)

(defn dialect-of
  "The wire dialect of provider NAME's SPEC for MODEL: models[].sdk, the
  provider's sdk (\"dialect\" is read too), or the id when it names one."
  [name spec &opt model]
  (def per-model (when model (find |(= model (get $ "id")) (or (get spec "models") []))))
  (or (get per-model "sdk") (get spec "sdk") (get spec "dialect")
      (when (default-endpoints name) name)
      (when (= name "openai") "openai-responses")))

(defn- key-command
  "A key that starts with ! is a shell command whose trimmed output is the key."
  [k]
  (if (and (string? k) (string/has-prefix? "!" k))
    (let [r (util/run ["sh" "-lc" (string/slice k 1)])]
      (def out (util/trim (r :out)))
      (if (and (zero? (r :code)) (not (util/blank? out))) out
        (error {:provider-error (string "the key command for this provider failed (exit " (r :code) ")") :retryable false})))
    k))

(defn credential
  "The key for provider NAME, in upstream's order: NODECODE_API_KEY, the
  config's api_key, auth.json, <ID>_API_KEY, the dialect's usual variable,
  ANTHROPIC_AUTH_TOKEN (anthropic only), else \"public\"."
  [name spec]
  (defn env [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))
  (def d (dialect-of name spec))
  (def a (config/auth))
  (or (key-command (env "NODECODE_API_KEY"))
      (key-command (get spec "api_key"))
      (get-in a ["api_keys" name "key"])
      (get-in a [name "key"])
      (when-let [v (get spec "api_key_env")] (env v))
      (env (string (string/ascii-upper (string/replace-all "-" "_" name)) "_API_KEY"))
      (case d
        "anthropic" (env "ANTHROPIC_API_KEY")
        "google" (or (env "GOOGLE_API_KEY") (env "GEMINI_API_KEY"))
        (env "OPENAI_API_KEY"))
      (when (= name "anthropic") (env "ANTHROPIC_AUTH_TOKEN"))
      "public"))

(defn- env-or [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))

(defn target
  "The provider, model and effort a turn runs on: OVERRIDES, then the
  NODECODE_* variables, then general.default_model (top-level provider/model
  are read too)."
  [&opt overrides]
  (def o (or overrides {}))
  (def c (config/load))
  (def dm (or (get-in c ["general" "default_model"]) {}))
  (def name (or (get o "provider") (env-or "NODECODE_PROVIDER") (dm "provider") (get c "provider")))
  (def model (or (get o "model") (env-or "NODECODE_MODEL") (dm "model") (get c "model")))
  (def effort (or (get o "effort") (env-or "NODECODE_REASONING_EFFORT") (dm "effort") (get c "effort") "medium"))
  (def spec0 (when name (get (providers) name (when (default-endpoints name) {}))))
  (def d (when spec0 (dialect-of name spec0 model)))
  (def spec (when (and spec0 d)
              (merge spec0 {"sdk" d
                            "base_url" (or (spec0 "base_url") (default-endpoints d))
                            "endpoint" (env-or "NODECODE_ENDPOINT")})))
  @{"provider" name "model" model "effort" effort "spec" spec
    "unconfigured" (or (nil? name) (nil? model) (nil? spec) (nil? (spec "base_url")))})

# --------------------------------------------------------- helper shapes

(defn- text-of [blocks]
  (string/join (seq [b :in blocks :when (= "text" (b "type"))] (b "text")) ""))

(defn- strip-schema
  "SCHEMA without the members Google's function declarations refuse."
  [schema]
  (cond
    (dictionary? schema)
    (let [t @{}]
      (eachp [k v] schema
        (unless (index-of k ["additionalProperties" "$schema" "default"])
          (put t k (strip-schema v))))
      t)
    (indexed? schema) (map strip-schema schema)
    schema))

(defn- data-url [b] (string "data:" (b "media_type") ";base64," (b "data")))

(defn- base [spec] (string/trimr (or (spec "base_url") "") "/"))

(defn- endpoint
  "SPEC's URL for PATH: NODECODE_ENDPOINT whole when set, else base_url + PATH."
  [spec path]
  (or (spec "endpoint") (string (base spec) path)))

# ------------------------------------------------------------- anthropic

(defn- anthropic-content [b]
  (case (b "type")
    "text" {"type" "text" "text" (b "text")}
    "image" {"type" "image" "source" {"type" "base64" "media_type" (b "media_type") "data" (b "data")}}
    "thinking" (if (b "signature")
                 {"type" "thinking" "thinking" (b "text") "signature" (b "signature")}
                 nil)
    "tool_call" {"type" "tool_use" "id" (b "id") "name" (b "name") "input" (or (b "input") @{})}
    "tool_result" {"type" "tool_result" "tool_use_id" (b "id") "content" (b "text") "is_error" (truthy? (b "is_error"))}
    nil))

(defn anthropic-request [system messages tools t]
  (def spec (t "spec"))
  (def msgs @[])
  (each m messages
    (def role (if (= "assistant" (m "role")) "assistant" "user"))
    (def content (filter identity (map anthropic-content (m "content"))))
    (unless (empty? content)
      (if (and (not (empty? msgs)) (= role ((last msgs) "role")))
        (array/concat ((last msgs) "content") content)
        (array/push msgs @{"role" role "content" (array ;content)}))))
  # Prompt caching: the system prompt and the newest message are breakpoints.
  (when-let [lm (last msgs) lc (last (lm "content"))]
    (put (lm "content") (dec (length (lm "content"))) (merge lc {"cache_control" {"type" "ephemeral"}})))
  (def effort (t "effort"))
  (def budget (get thinking-budgets effort))
  (def max-out (or (config/get-in ["turn" "max_tokens"]) 16000))
  (def body @{"model" (t "model")
              "max_tokens" (+ max-out (or budget 0))
              "system" [{"type" "text" "text" system "cache_control" {"type" "ephemeral"}}]
              "messages" msgs
              "stream" true})
  (unless (empty? tools)
    (put body "tools" (map (fn [x] {"name" (x "name") "description" (x "description") "input_schema" (x "input_schema")}) tools)))
  (when budget (put body "thinking" {"type" "enabled" "budget_tokens" budget}))
  {:url (endpoint spec "/messages")
   :headers (merge {"content-type" "application/json"
                    "anthropic-version" "2023-06-01"
                    "x-api-key" (t "key")}
                   (or (spec "headers") {}))
   :body (json/encode body)})

(defn anthropic-folder [on-delta]
  (def blocks @{})
  (def partial-json @{})
  (def usage @{})
  (var stop nil)
  (var err nil)
  {:on-event
   (fn [e]
     (def d (try (json/decode (e :data)) ([_] nil)))
     (when d
       (case (d "type")
         "message_start" (merge-into usage (or (get-in d ["message" "usage"]) {}))
         "content_block_start"
         (let [i (d "index") cb (d "content_block")]
           (put blocks i
                (case (cb "type")
                  "text" @{"type" "text" "text" (or (cb "text") "")}
                  "thinking" @{"type" "thinking" "text" (or (cb "thinking") "")}
                  "redacted_thinking" @{"type" "opaque" "dialect" "anthropic" "item" cb}
                  "tool_use" (do (put partial-json i @"")
                               (on-delta {"kind" "tool_call" "index" i "name" (cb "name") "id" (cb "id")})
                               @{"type" "tool_call" "id" (cb "id") "name" (cb "name") "input" @{}})
                  @{"type" "opaque" "dialect" "anthropic" "item" cb})))
         "content_block_delta"
         (let [i (d "index") delta (d "delta") b (blocks i)]
           (when b
             (case (delta "type")
               "text_delta" (do (put b "text" (string (b "text") (delta "text")))
                              (on-delta {"kind" "text" "index" i "text" (delta "text")}))
               "thinking_delta" (do (put b "text" (string (b "text") (delta "thinking")))
                                  (on-delta {"kind" "thinking" "index" i "text" (delta "thinking")}))
               "signature_delta" (put b "signature" (string (or (b "signature") "") (delta "signature")))
               "input_json_delta" (do (buffer/push (partial-json i) (delta "partial_json"))
                                    (on-delta {"kind" "tool_input" "index" i "text" (delta "partial_json")}))
               nil)))
         "content_block_stop"
         (let [i (d "index")]
           (when-let [pj (partial-json i)]
             (put (blocks i) "input" (if (empty? pj) @{} (json/decode pj)))))
         "message_delta"
         (do (when-let [sr (get-in d ["delta" "stop_reason"])] (set stop sr))
           (merge-into usage (or (d "usage") {})))
         "error" (set err (or (get-in d ["error" "message"]) (e :data)))
         nil)))
   :result
   (fn []
     (when err (error {:provider-error err :retryable (truthy? (string/find "overloaded" (string/ascii-lower err)))}))
     {"content" (map |(blocks $) (sort (keys blocks)))
      "stop_reason" stop
      "usage" {"input_tokens" (+ (or (usage "input_tokens") 0))
               "output_tokens" (or (usage "output_tokens") 0)
               "cache_read" (or (usage "cache_read_input_tokens") 0)
               "cache_write" (or (usage "cache_creation_input_tokens") 0)}})})

# ---------------------------------------------------- openai completions

(defn completions-request [system messages tools t]
  (def spec (t "spec"))
  (def msgs @[@{"role" "system" "content" system}])
  (each m messages
    (case (m "role")
      "user" (array/push msgs @{"role" "user"
                                "content" (seq [b :in (m "content")]
                                            (if (= "image" (b "type"))
                                              {"type" "image_url" "image_url" {"url" (data-url b)}}
                                              {"type" "text" "text" (or (b "text") "")}))})
      "assistant" (let [calls (seq [b :in (m "content") :when (= "tool_call" (b "type"))]
                                {"id" (b "id") "type" "function"
                                 "function" {"name" (b "name") "arguments" (json/encode (or (b "input") @{}))}})
                        msg @{"role" "assistant" "content" (text-of (m "content"))}]
                    (unless (empty? calls) (put msg "tool_calls" calls))
                    (array/push msgs msg))
      "tool" (each b (m "content")
               (array/push msgs @{"role" "tool" "tool_call_id" (b "id") "content" (or (b "text") "")}))))
  (def body @{"model" (t "model") "messages" msgs "stream" true
              "stream_options" {"include_usage" true}})
  (unless (empty? tools)
    (put body "tools" (map (fn [x] {"type" "function"
                                    "function" {"name" (x "name") "description" (x "description")
                                                "parameters" (x "input_schema")}}) tools)))
  (def effort (t "effort"))
  (when (and effort (not= effort "off") (spec "reasoning"))
    (put body "reasoning_effort" (case effort "minimal" "minimal" "xhigh" "high" "max" "high" effort)))
  {:url (endpoint spec "/chat/completions")
   :headers (merge {"content-type" "application/json" "authorization" (string "Bearer " (t "key"))}
                   (or (spec "headers") {}))
   :body (json/encode body)})

(defn completions-folder [on-delta]
  (def text @"")
  (def reasoning @"")
  (def calls @{})
  (def usage @{})
  (var stop nil)
  {:on-event
   (fn [e]
     (unless (= (e :data) "[DONE]")
       (def d (try (json/decode (e :data)) ([_] nil)))
       (when d
         (when-let [u (d "usage")] (merge-into usage u))
         (when-let [err (d "error")] (error {:provider-error (or (err "message") (json/encode err)) :retryable false}))
         (each ch (or (d "choices") [])
           (def delta (or (ch "delta") {}))
           (when-let [c (delta "content")]
             (when (string? c) (buffer/push text c) (on-delta {"kind" "text" "index" 0 "text" c})))
           (when-let [r (or (delta "reasoning_content") (delta "reasoning"))]
             (when (string? r) (buffer/push reasoning r) (on-delta {"kind" "thinking" "index" 0 "text" r})))
           (each tc (or (delta "tool_calls") [])
             (def i (or (tc "index") 0))
             (unless (calls i) (put calls i @{"id" nil "name" "" "args" @""}))
             (def c (calls i))
             (when (tc "id") (put c "id" (tc "id")))
             (when-let [f (tc "function")]
               (when (f "name")
                 (put c "name" (string (c "name") (f "name")))
                 (on-delta {"kind" "tool_call" "index" (inc i) "name" (f "name")}))
               (when (f "arguments") (buffer/push (c "args") (f "arguments"))
                 (on-delta {"kind" "tool_input" "index" (inc i) "text" (f "arguments")}))))
           (when (ch "finish_reason") (set stop (ch "finish_reason")))))))
   :result
   (fn []
     (def content @[])
     (unless (empty? reasoning) (array/push content @{"type" "thinking" "text" (string reasoning)}))
     (unless (empty? text) (array/push content @{"type" "text" "text" (string text)}))
     (each i (sort (keys calls))
       (def c (calls i))
       (array/push content @{"type" "tool_call" "id" (or (c "id") (util/random-id "call_" 12))
                             "name" (c "name")
                             "input" (if (empty? (c "args")) @{} (json/decode (c "args")))}))
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or (usage "prompt_tokens") 0) "output_tokens" (or (usage "completion_tokens") 0)
               "cache_read" (or (get-in usage ["prompt_tokens_details" "cached_tokens"]) 0) "cache_write" 0}})})

# ----------------------------------------------------- openai responses

(defn responses-request [system messages tools t]
  (def spec (t "spec"))
  (def input @[])
  (each m messages
    (case (m "role")
      "user" (array/push input {"role" "user"
                                "content" (seq [b :in (m "content")]
                                            (if (= "image" (b "type"))
                                              {"type" "input_image" "image_url" (data-url b)}
                                              {"type" "input_text" "text" (or (b "text") "")}))})
      "assistant" (each b (m "content")
                    (case (b "type")
                      "text" (array/push input {"role" "assistant" "content" [{"type" "output_text" "text" (b "text")}]})
                      "tool_call" (array/push input {"type" "function_call" "call_id" (b "id") "name" (b "name")
                                                     "arguments" (json/encode (or (b "input") @{}))})
                      "opaque" (when (= "openai-responses" (b "dialect")) (array/push input (b "item")))
                      nil))
      "tool" (each b (m "content")
               (array/push input {"type" "function_call_output" "call_id" (b "id") "output" (or (b "text") "")}))))
  (def body @{"model" (t "model") "instructions" system "input" input "stream" true "store" false})
  (unless (empty? tools)
    (put body "tools" (map (fn [x] {"type" "function" "name" (x "name") "description" (x "description")
                                    "parameters" (x "input_schema")}) tools)))
  (def effort (t "effort"))
  (when (and effort (not= effort "off"))
    (put body "reasoning" {"effort" (case effort "xhigh" "high" "max" "high" effort)})
    (put body "include" ["reasoning.encrypted_content"]))
  {:url (endpoint spec "/responses")
   :headers (merge {"content-type" "application/json" "authorization" (string "Bearer " (t "key"))}
                   (or (spec "headers") {}))
   :body (json/encode body)})

(defn responses-folder [on-delta]
  (def items @[])
  (def texts @{})
  (def args @{})
  (def usage @{})
  (var stop nil)
  {:on-event
   (fn [e]
     (def d (try (json/decode (e :data)) ([_] nil)))
     (when d
       (case (d "type")
         "response.output_text.delta"
         (let [k (or (d "item_id") "text")]
           (put texts k (string (or (texts k) "") (d "delta")))
           (on-delta {"kind" "text" "index" (or (d "output_index") 0) "text" (d "delta")}))
         "response.reasoning_summary_text.delta"
         (on-delta {"kind" "thinking" "index" (or (d "output_index") 0) "text" (d "delta")})
         "response.output_item.added"
         (let [it (d "item")]
           (when (= "function_call" (it "type"))
             (on-delta {"kind" "tool_call" "index" (d "output_index") "name" (it "name") "id" (it "call_id")})))
         "response.function_call_arguments.delta"
         (on-delta {"kind" "tool_input" "index" (d "output_index") "text" (d "delta")})
         "response.output_item.done" (array/push items [(d "output_index") (d "item")])
         "response.completed"
         (let [r (d "response")]
           (merge-into usage (or (r "usage") {}))
           (set stop (or (r "status") "completed")))
         "response.incomplete" (set stop "incomplete")
         "response.failed" (error {:provider-error (or (get-in d ["response" "error" "message"]) "response failed") :retryable true})
         "error" (error {:provider-error (or (d "message") (e :data)) :retryable false})
         nil)))
   :result
   (fn []
     (def content @[])
     (each [_ it] (sort-by first items)
       (case (it "type")
         "message" (each c (or (it "content") [])
                     (when (= "output_text" (c "type")) (array/push content @{"type" "text" "text" (c "text")})))
         "function_call" (array/push content @{"type" "tool_call" "id" (it "call_id") "name" (it "name")
                                               "input" (let [a (it "arguments")] (if (util/blank? a) @{} (json/decode a)))})
         "reasoning" (array/push content @{"type" "opaque" "dialect" "openai-responses" "item" it})
         nil))
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or (usage "input_tokens") 0) "output_tokens" (or (usage "output_tokens") 0)
               "cache_read" (or (get-in usage ["input_tokens_details" "cached_tokens"]) 0) "cache_write" 0}})})

# ---------------------------------------------------------------- google

(defn google-request [system messages tools t]
  (def spec (t "spec"))
  (def contents @[])
  (each m messages
    (def role (if (= "assistant" (m "role")) "model" "user"))
    (def parts
      (seq [b :in (m "content")
            :let [p (case (b "type")
                      "text" {"text" (b "text")}
                      "image" {"inline_data" {"mime_type" (b "media_type") "data" (b "data")}}
                      "tool_call" (merge {"functionCall" {"name" (b "name") "args" (or (b "input") @{})}}
                                         (if (b "signature") {"thoughtSignature" (b "signature")} {}))
                      "tool_result" {"functionResponse" {"name" (b "name") "response" {"content" (b "text")}}}
                      nil)]
            :when p] p))
    (unless (empty? parts)
      (if (and (not (empty? contents)) (= role ((last contents) "role")))
        (array/concat ((last contents) "parts") parts)
        (array/push contents @{"role" role "parts" (array ;parts)}))))
  (def body @{"contents" contents "systemInstruction" {"parts" [{"text" system}]}})
  (unless (empty? tools)
    (put body "tools" [{"functionDeclarations"
                        (map (fn [x] {"name" (x "name") "description" (x "description")
                                      "parameters" (strip-schema (x "input_schema"))}) tools)}]))
  (def budget (get thinking-budgets (t "effort")))
  (when budget (put body "generationConfig" {"thinkingConfig" {"thinkingBudget" (min budget 32768) "includeThoughts" true}}))
  {:url (endpoint spec (string "/models/" (t "model") ":streamGenerateContent?alt=sse"))
   :headers (merge {"content-type" "application/json" "x-goog-api-key" (t "key")} (or (spec "headers") {}))
   :body (json/encode body)})

(defn google-folder [on-delta]
  (def text @"")
  (def thought @"")
  (def calls @[])
  (def usage @{})
  (var stop nil)
  {:on-event
   (fn [e]
     (def d (try (json/decode (e :data)) ([_] nil)))
     (when d
       (when-let [err (d "error")] (error {:provider-error (or (err "message") (e :data)) :retryable false}))
       (when-let [u (d "usageMetadata")] (merge-into usage u))
       (each c (or (d "candidates") [])
         (when (c "finishReason") (set stop (c "finishReason")))
         (each p (or (get-in c ["content" "parts"]) [])
           (cond
             (p "functionCall")
             (let [f (p "functionCall")]
               (array/push calls @{"type" "tool_call" "id" (util/random-id "call_" 12) "name" (f "name")
                                   "input" (or (f "args") @{}) "signature" (p "thoughtSignature")})
               (on-delta {"kind" "tool_call" "index" (length calls) "name" (f "name")}))
             (and (p "text") (p "thought"))
             (do (buffer/push thought (p "text")) (on-delta {"kind" "thinking" "index" 0 "text" (p "text")}))
             (p "text")
             (do (buffer/push text (p "text")) (on-delta {"kind" "text" "index" 0 "text" (p "text")})))))))
   :result
   (fn []
     (def content @[])
     (unless (empty? thought) (array/push content @{"type" "thinking" "text" (string thought)}))
     (unless (empty? text) (array/push content @{"type" "text" "text" (string text)}))
     (array/concat content calls)
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or (usage "promptTokenCount") 0)
               "output_tokens" (+ (or (usage "candidatesTokenCount") 0) (or (usage "thoughtsTokenCount") 0))
               "cache_read" (or (usage "cachedContentTokenCount") 0) "cache_write" 0}})})

# -------------------------------------------------------------- dialects

(def dialects
  @{"anthropic" {:request anthropic-request :folder anthropic-folder}
    "openai-completions" {:request completions-request :folder completions-folder}
    "openai-responses" {:request responses-request :folder responses-folder}
    "google" {:request google-request :folder google-folder}})

(defn register-dialect [name d] (put dialects (string name) d))

# ------------------------------------------------------------ streaming

(defn retryable-status? [s] (or (index-of s [408 409 425 429 529]) (<= 500 s 599)))

(defn- error-text [resp]
  (def body (or (resp :body) ""))
  (def d (try (json/decode body) ([_] nil)))
  (or (and (dictionary? d) (or (get-in d ["error" "message"]) (d "message")
                               (when (indexed? d) (get-in d [0 "error" "message"]))))
      (util/truncate body 600)))

(defn stream-once
  "One request to target T, over nodecode.ai's WebSocket when it is there for
  it and HTTPS + SSE otherwise. Returns the assistant message, or raises
  {:provider-error text :status n :retryable bool :retry-after s}."
  [t system messages tools on-delta &named idle-seconds total-seconds session]
  (def d (or (dialects ((t "spec") "sdk"))
             (error {:provider-error (string "unknown dialect " ((t "spec") "sdk")) :retryable false})))
  (def req ((d :request) system messages tools t))
  (def folder ((d :folder) on-delta))
  # The root: the fiber the event loop resumes (`try` and the deadline run
  # the stream in child fibers, and a cancel aimed at a child is lost).
  (def me (fiber/root))
  (var last-byte (util/monotonic))
  (def idle (or idle-seconds 180))
  (def watchdog
    (ev/go (fn []
             (try
               (forever
                 (ev/sleep 1)
                 (when (> (- (util/monotonic) last-byte) idle)
                   (ev/cancel me {:provider-error (string "no bytes from the provider for " idle " seconds") :retryable true})
                   (break)))
               ([_] nil)))))
  (defn on-event [e] (set last-byte (util/monotonic)) ((folder :on-event) e))
  (defer (ev/cancel watchdog :done)
    (def resp
      (ev/with-deadline (or total-seconds 1800)
        # nodecode.ai's own API rides its WebSocket when the socket is there
        # for it (provider-websocket.janet), and HTTP otherwise.
        (if-let [r (provider-websocket/post (req :url) (req :body) (req :headers) session)]
          (if (r :whole)
            r
            (do (def feed (http/sse-parser on-event))
              (defer ((r :close))
                (while (def piece ((r :next))) (feed piece))
                (feed "\n\n"))
              r))
          (http/stream-sse req on-event))))
    (unless (and (<= 200 (resp :status) 299) (not (resp :whole)))
      (error {:provider-error (string "HTTP " (resp :status) ": " (error-text resp))
              :status (resp :status)
              :retryable (retryable-status? (resp :status))
              :retry-after (when-let [ra (get-in resp [:headers "retry-after"])] (scan-number ra))}))
    ((folder :result))))

(defn normalize-error [e]
  (cond
    (and (dictionary? e) (e :provider-error)) e
    (= e registry/cancel-signal) e
    {:provider-error (string e) :retryable true :transport true}))

(registry/defl complete
  "Stream one assistant message for SYSTEM, MESSAGES and TOOLS on target T,
  climbing the retry ladder, then the backup models. ON-EVENT receives
  {:kind :retry|:fallback ...} for each step so the turn can log it.
  SESSION names the turn's session: on nodecode.ai's WebSocket a session's
  next round sends only its new messages."
  [t system messages tools on-delta &named on-event session]
  (def on-event (or on-event (fn [_])))
  (def targets @[t])
  (each b (or (config/get-in ["failover" "chain"]) (config/get-in ["backup"]) [])
    (def bt (target {"provider" (b "provider") "model" (b "model") "effort" (t "effort")}))
    (unless (bt "unconfigured") (array/push targets bt)))
  (var result nil)
  (var last-err nil)
  (var ti 0)
  (while (and (nil? result) (< ti (length targets)))
    (def tt (targets ti))
    (put tt "key" (credential (tt "provider") (tt "spec")))
    # request_max_retries (default 4) rungs of 1, 2, 4, 8 ... seconds.
    (def retries (or (get-in tt ["spec" "request_max_retries"]) 4))
    (def ladder (seq [i :range [0 retries]] (math/pow 2 i)))
    (def idle (/ (or (get-in tt ["spec" "stream_idle_timeout_ms"]) 120000) 1000))
    (when (> ti 0)
      (on-event {:kind :fallback :provider (tt "provider") :model (tt "model") :reason (get last-err :provider-error)}))
    (var attempt 0)
    (var going true)
    (while (and going (nil? result))
      (def [ok v] (try [true (stream-once tt system messages tools on-delta :idle-seconds idle :session session)]
                    ([e] [false (normalize-error e)])))
      (cond
        ok (set result (merge v {"provider" (tt "provider") "model" (tt "model")}))
        (= v registry/cancel-signal) (error v)
        (and (v :retryable) (< attempt (length ladder)))
        (let [wait (or (v :retry-after) (ladder attempt))]
          (set last-err v)
          (on-event {:kind :retry :attempt (inc attempt) :seconds wait :reason (v :provider-error)})
          (ev/sleep wait)
          (++ attempt))
        (do (set last-err v) (set going false))))
    (++ ti))
  (or result (error last-err)))
