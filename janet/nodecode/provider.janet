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
(import ./secrets)
(import ./loop-guard)
(import ./provider-websocket)
(import ./body-wire)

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
  config's api_key, its own file secrets/providers.<NAME>.api_key (where
  `nodecode secrets split` moves it), auth.json, <ID>_API_KEY, the dialect's usual variable,
  ANTHROPIC_AUTH_TOKEN (anthropic only), else \"public\"."
  [name spec]
  (defn env [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))
  (def d (dialect-of name spec))
  (def a (config/auth))
  (or (key-command (env "NODECODE_API_KEY"))
      (key-command (get spec "api_key"))
      (secrets/provider-secret-key name)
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

(defn output-cap
  "The max_tokens the request for target T sends, or nil when its dialect
  sends none (only anthropic's messages API requires one)."
  [t]
  (when (= "anthropic" (get-in t ["spec" "sdk"]))
    (+ (or (config/get-in ["turn" "max_tokens"]) 16000) (or (get thinking-budgets (t "effort")) 0))))

(def length-finishes "The stop reasons that say the output was cut at a length." ["max_tokens" "length" "MAX_TOKENS"])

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
  (def body @{"model" (t "model")
              "max_tokens" (output-cap t)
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

(defn on-domain?
  "Whether URL's host is DOMAIN or a name under it."
  [url domain]
  (def host (string/ascii-lower (or (try ((http/parse-url (or url "")) :host) ([_] nil)) "")))
  (or (= host domain) (string/has-suffix? (string "." domain) host)))

(defn thinking-mode-model?
  "Whether MODEL's family thinks as endpoint configuration, whatever the
  request asks, and so wants reasoning on every assistant message it is
  shown: DeepSeek, and Kimi's thinking models."
  [model]
  (def id (string/ascii-lower (or model "")))
  (truthy? (or (string/find "deepseek" id)
               (and (string/find "kimi" id) (string/find "thinking" id)))))

(defn- reasoning-of
  "The reasoning_content an assistant message's blocks carry: its thinking
  text joined, or nil when it has no thinking block."
  [blocks]
  (def ts (seq [b :in blocks :when (= "thinking" (b "type"))] (or (b "text") "")))
  (unless (empty? ts) (string/join ts "")))

(defn completions-reasoning
  "What becomes of assistant reasoning on target T's chat wire for MESSAGES:
  :backfill (every assistant message carries reasoning_content, \"\" where
  none streamed -- a thinking-mode model, or a history that already carries
  some), :carry (passed on where present), or nil (dropped: Mistral's schema
  refuses a field it does not name, 422 extra_forbidden)."
  [t messages]
  (def spec (t "spec"))
  (cond
    (on-domain? (endpoint spec "/chat/completions") "mistral.ai") nil
    (or (thinking-mode-model? (t "model"))
        (some |(and (= "assistant" ($ "role")) (reasoning-of ($ "content"))) messages)) :backfill
    :carry))

(defn- empty-user-message?
  "Whether user message M goes on the chat wire with nothing in it: a strict
  endpoint refuses the whole request for one (Moonshot's 400)."
  [m]
  (not (some |(or (= "image" ($ "type")) (not (empty? (or ($ "text") "")))) (m "content"))))

(defn completions-request [system messages tools t]
  (def spec (t "spec"))
  (def msgs @[@{"role" "system" "content" system}])
  (def reasoning (completions-reasoning t messages))
  (each m messages
    (case (m "role")
      "user" (unless (empty-user-message? m)
               (array/push msgs @{"role" "user"
                                  "content" (seq [b :in (m "content")]
                                              (if (= "image" (b "type"))
                                                {"type" "image_url" "image_url" {"url" (data-url b)}}
                                                {"type" "text" "text" (or (b "text") "")}))}))
      "assistant" (let [calls (seq [b :in (m "content") :when (= "tool_call" (b "type"))]
                                {"id" (b "id") "type" "function"
                                 "function" {"name" (b "name") "arguments" (json/encode (or (b "input") @{}))}})
                        msg @{"role" "assistant" "content" (text-of (m "content"))}
                        rc (when reasoning (reasoning-of (m "content")))]
                    (unless (empty? calls) (put msg "tool_calls" calls))
                    # Thinking-mode endpoints refuse the next request unless
                    # each assistant message carries its reasoning back.
                    (cond rc (put msg "reasoning_content" rc)
                          (= reasoning :backfill) (put msg "reasoning_content" ""))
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
  (var reasoning-seen false)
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
           (defn think [r] (buffer/push reasoning r) (on-delta {"kind" "thinking" "index" 0 "text" r}))
           (defn say [c] (buffer/push text c) (on-delta {"kind" "text" "index" 0 "text" c}))
           (def c (delta "content"))
           (cond
             (string? c) (say c)
             # Mistral streams a reasoning model's content as typed chunks:
             # a thinking chunk (its trace a string or a list of text
             # chunks), then text chunks.
             (indexed? c)
             (each ch c
               (when (dictionary? ch)
                 (def th (ch "thinking"))
                 (case (ch "type")
                   "thinking" (do (set reasoning-seen true)
                                (cond (string? th) (think th)
                                      (indexed? th) (each i th (when (and (dictionary? i) (string? (i "text"))) (think (i "text"))))))
                   "text" (when (string? (ch "text")) (say (ch "text")))))))
           # The trace under whichever key the endpoint uses (llama.cpp
           # reasoning_content, vLLM reasoning), the first non-empty one;
           # kept even when empty: the key's presence is what a thinking
           # endpoint checks on replay.
           (def rfs (seq [k :in ["reasoning_content" "reasoning" "reasoning_text"] :when (string? (delta k))] (delta k)))
           (unless (empty? rfs)
             (set reasoning-seen true)
             (when-let [r (find |(not (empty? $)) rfs)] (think r)))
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
     (when (or reasoning-seen (not (empty? reasoning))) (array/push content @{"type" "thinking" "text" (string reasoning)}))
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
  (def sent-at (util/monotonic))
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
          (body-wire/post req session |(http/stream-sse $ on-event)))))
    (unless (and (<= 200 (resp :status) 299) (not (resp :whole)))
      (error {:provider-error (string "HTTP " (resp :status) ": " (error-text resp))
              :status (resp :status)
              :retryable (retryable-status? (resp :status))
              :retry-after (when-let [ra (get-in resp [:headers "retry-after"])] (scan-number ra))}))
    # The request rides out with the message: cache warming repeats it.
    (merge ((folder :result)) {:request req :dialect ((t "spec") "sdk") :sent-at sent-at})))

(defn normalize-error [e]
  (cond
    (and (dictionary? e) (e :provider-error)) e
    (= e registry/cancel-signal) e
    {:provider-error (string e) :retryable true :transport true}))

(def- rng (math/rng (os/cryptorand 8)))

(defn retry-delay
  "Seconds before per-scope retry number ATTEMPT (1-based) on upstream's
  curve: a Retry-After wins, capped at 60; else BASE doubling per retry,
  capped at 8 (a 503: base at least 5, cap 60), jittered by 10%."
  [attempt base &named retry-after status]
  (if (and (number? retry-after) (pos? retry-after))
    (min retry-after 60)
    (let [unavailable (= status 503)
          b (max base 0.001 (if unavailable 5 0))]
      (* (min (* b (math/pow 2 (dec attempt))) (max 8 b (if unavailable 60 0)))
         (+ 1 (/ (- (math/rng-int rng 2001) 1000) 10000))))))

(defn- scope-name
  "The wire name of failure V's retry scope, as upstream's retry facts
  spell it: a loop is the provider's contract, a failure before the
  response head the request, any other the stream."
  [v]
  (cond (= :contract (v :scope)) "provider_contract"
        (or (v :status) (v :transport)) "provider_request"
        "provider_stream"))

(defn- run-attempt
  "One attempt on target TT under its loop guard. Returns the message, or
  raises; STREAMED collects its text and reasoning, for a voided attempt."
  [tt system messages tools on-delta idle streamed session]
  (def guard (loop-guard/attempt-guard tt))
  (def observed
    (fn [d]
      (case (d "kind")
        "text" (buffer/push (streamed :text) (or (d "text") ""))
        "thinking" (buffer/push (streamed :reasoning) (or (d "text") "")))
      (on-delta d)
      # read last, so a loop it cuts was streamed whole
      (when guard (loop-guard/observe guard d))))
  (def v (stream-once tt system messages tools observed :idle-seconds idle :session session))
  # A server that detects the loop itself stops the generation and says so
  # (vLLM's finish_reason "repetition"): the guard's failure at any level.
  (when (= "repetition" (v "stop_reason"))
    (error (loop-guard/loop-error "the server stopped it for repetition")))
  (when guard (loop-guard/observe guard :finish))
  v)

# ------------------------------------------------- failover triggers
# The chain is walked off the selection only for a failure whose trigger
# the operator left on (failover.on, every trigger when it names none); a
# round already on a backup walks on whatever failed it.  A trigger is read
# off the failure's facts -- its status, its scope -- never its words.

(def failover-trigger-catalog
  "The failures that can move a round to the failover chain, [ID LABEL] in
  the order a picker lists them: a 429; a server or transport failure, or a
  status no retry cures; an attempt that streamed no token by its deadline;
  a stream cut short or a loop; the model's refusal."
  [["rate_limit" "rate limit"] ["outage" "outage"] ["slow_start" "slow start"]
   ["broken_answer" "broken answer"] ["refusal" "refusal"]])

(defn failover-trigger
  "The trigger id failure V (a normalized provider error) falls under."
  [v]
  (cond (v :refusal) "refusal"
        (v :slow-start) "slow_start"
        (= 429 (v :status)) "rate_limit"
        (= :contract (v :scope)) "broken_answer"
        "outage"))

(defn failover-triggers
  "The trigger ids switched on, in catalog order: config failover.on, or
  every one when it names none (an empty array is every one off)."
  []
  (def on (config/get-in ["failover" "on"]))
  (if (indexed? on)
    (seq [[id] :in failover-trigger-catalog :when (index-of id on)] id)
    (map first failover-trigger-catalog)))

(defn probe-model
  "[OK REASON SECONDS]: one short request to PROVIDER MODEL alone -- no
  retry, no chain, no turn's facts -- answered, or the failure's words;
  SECONDS how long it took, to a tenth."
  [provider-name model]
  (def t0 (util/monotonic))
  (defn took [] (/ (math/round (* 10 (- (util/monotonic) t0))) 10))
  (try
    (let [t (target {"provider" provider-name "model" model "effort" "off"})]
      (when (t "unconfigured") (error (string "no provider named " provider-name " is configured")))
      (put t "key" (credential (t "provider") (t "spec")))
      (stream-once t "Answer in one word." [@{"role" "user" "content" [@{"type" "text" "text" "Say OK."}]}] []
                   (fn [_]) :idle-seconds 30 :total-seconds 60)
      [true nil (took)])
    ([e] [false (if (dictionary? e) (or (e :provider-error) (string/format "%j" e)) (string e)) (took)])))

(registry/defl complete
  "Stream one assistant message for SYSTEM, MESSAGES and TOOLS on target T,
  climbing the retry ladder, then the backup models. ON-EVENT receives
  {:kind :retry|:fallback|:voided ...} for each step so the turn can log it.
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
  # The running index of attempts across the call, as upstream's facts name it.
  (var provider-attempt 1)
  (while (and (nil? result) (< ti (length targets)))
    (def tt (targets ti))
    (put tt "key" (credential (tt "provider") (tt "spec")))
    # request_max_retries (default 4) rungs of 1, 2, 4, 8 ... seconds.
    (def retries (or (get-in tt ["spec" "request_max_retries"]) 4))
    (def ladder (seq [i :range [0 retries]] (math/pow 2 i)))
    # A loop is a contract failure: it spends the stream budget,
    # stream_max_retries (default 5), and refills the request one.
    (def stream-retries (or (get-in tt ["spec" "stream_max_retries"]) 5))
    (def idle (/ (or (get-in tt ["spec" "stream_idle_timeout_ms"]) 120000) 1000))
    (when (> ti 0)
      (on-event {:kind :fallback :provider (tt "provider") :model (tt "model") :reason (get last-err :provider-error)}))
    (var request-retries-used 0)
    (var stream-attempt 1)
    (var going true)
    (while (and going (nil? result))
      (def streamed @{:text @"" :reasoning @"" :started (util/monotonic)})
      (def [ok v] (try [true (run-attempt tt system messages tools on-delta idle streamed session)]
                    ([e] [false (normalize-error e)])))
      (when (= v registry/cancel-signal) (error v))
      (defn void [disposition]
        # What the failed attempt streamed is sealed, not wiped.
        (unless (and (empty? (streamed :text)) (empty? (streamed :reasoning)))
          (on-event {:kind :voided :attempt provider-attempt
                     :reasoning (string (streamed :reasoning)) :text (string (streamed :text))
                     :detail (v :provider-error) :disposition disposition
                     :stream-duration-ms (math/round (* 1000 (- (util/monotonic) (streamed :started))))})))
      (def contract (and (not ok) (= :contract (v :scope))))
      (def can-retry (and (not ok) (v :retryable)
                          (if contract (< (dec stream-attempt) stream-retries)
                            (< request-retries-used (length ladder)))))
      (cond
        ok (set result (merge v {"provider" (tt "provider") "model" (tt "model")}))
        can-retry
        (let [wait (if contract
                     (retry-delay stream-attempt 0.2 :retry-after (v :retry-after) :status (v :status))
                     (or (v :retry-after) (ladder request-retries-used)))]
          (set last-err v)
          (void "rerun")
          (on-event {:kind :retry :attempt provider-attempt :scope (scope-name v)
                     :stream-attempt stream-attempt :request-retries-used request-retries-used
                     :status (v :status) :delay-seconds wait :detail (v :provider-error)
                     :provider (tt "provider") :model (tt "model")})
          (if contract
            (do (++ stream-attempt) (set request-retries-used 0))
            (++ request-retries-used))
          (++ provider-attempt)
          (ev/sleep wait))
        (do (set last-err v)
          # Off the selection, only a failure whose trigger is on walks the chain.
          (when (and (= ti 0) (not (index-of (failover-trigger v) (failover-triggers))))
            (array/remove targets 1 (length targets)))
          (void (if (< (inc ti) (length targets)) "rerun" "stood"))
          (++ provider-attempt)
          (set going false))))
    (++ ti))
  (or result (error last-err)))
