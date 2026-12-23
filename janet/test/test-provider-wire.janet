# test-provider-wire.janet -- the provider wire against the mock provider:
# reasoning_content round trips, the output cap and sampling controls,
# Anthropic thinking and cache breakpoints, slow starts, stream
# continuation, image withholding, provider listings and proxies.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/catalog)
(import /nodecode/http)
(import /test/mock)

(def home (scratch-home "provider-wire"))
(each v ["NODECODE_PROVIDER" "NODECODE_MODEL" "NODECODE_API_KEY" "NODECODE_ENDPOINT" "NODECODE_REASONING_EFFORT"
         "NODECODE_MAX_TOKENS" "NODECODE_TEMPERATURE" "NODECODE_TOP_P" "NODECODE_TOOL_CHOICE" "NODECODE_CONTEXT_TOKENS"
         "OLLAMA_HOST"]
  (os/setenv v nil))
(def m (mock/start))
(def m2 (mock/start))

(defn cfg [c] (write-config home c) (config/invalidate))
(defn mock-cfg [dialect &opt model extra]
  (cfg (util/deep-merge @{"general" {"default_model" {"provider" "mock" "model" (or model "m1") "effort" "off"}}
                          "providers" {"mock" {"sdk" dialect "base_url" (m :url) "api_key" "k"}
                                       "mock2" {"sdk" "anthropic" "base_url" (m2 :url) "api_key" "k2"}}}
                        (or extra {}))))

(defn user [text] @{"role" "user" "content" @[@{"type" "text" "text" text}]})
(defn complete [&opt messages &named session t]
  (provider/complete (or t (provider/target)) "sys" (or messages @[(user "hi")]) @[] (fn [_]) :session session))
(defn text-of [r] (string/join (seq [b :in (r "content") :when (= "text" (b "type"))] (b "text")) ""))
(defn reset [] (array/clear (m :requests)) (array/clear (m :script)) (array/clear (m2 :requests)) (array/clear (m2 :script)))

(def catalog-file (util/path-join home "api.json"))
(defn use-catalog [obj]
  (spit catalog-file (json/encode obj))
  (os/setenv "NODECODE_MODELS_CATALOG" catalog-file))

# ------------------------------------------------------------ reasoning

(deftest "a DeepSeek tool round carries its reasoning_content back"
  (reset)
  (mock-cfg "openai-completions" "deepseek-reasoner")
  (array/push (m :script) {:reasoning "think first" :tools [{:name "eval" :input {"form" "1"}}]})
  (array/push (m :script) {:text "done"})
  (def r1 (complete))
  (check (= "think first" (get-in r1 ["content" 0 "text"])) "the reasoning is kept as a thinking block")
  (def history @[(user "hi") @{"role" "assistant" "content" (r1 "content")}
                 @{"role" "tool" "content" @[@{"type" "tool_result" "id" (get-in r1 ["content" 1 "id"]) "name" "eval" "text" "1"}]}])
  (def r2 (complete history))
  (check (= "done" (text-of r2)))
  (def sent (get-in (m :requests) [1 :json "messages"]))
  (def assistant (find |(= "assistant" ($ "role")) sent))
  (check (= "think first" (assistant "reasoning_content")) "echoed on the next request"))

# ------------------------------------------------------- output cap

(deftest "the output cap: 32000 on anthropic, the model's limit shrunk to fit, a 512 floor"
  (reset)
  (mock-cfg "anthropic")
  (array/push (m :script) {:text "ok"})
  (complete)
  (check (= 32000 (get-in (m :requests) [0 :json "max_tokens"])) "anthropic's lane fallback")
  (os/setenv "NODECODE_MAX_TOKENS" "777")
  (check (= 777 (provider/output-cap (provider/target))) "NODECODE_MAX_TOKENS is the ceiling")
  (os/setenv "NODECODE_MAX_TOKENS" nil)
  (use-catalog {"mock" {"models" {"m1" {"limit" {"context" 20000 "output" 8000}}}}})
  (def t (provider/target))
  (check (deep= [8000 false] (provider/output-room t "s" @[(user "hi")] @[])) "it fits: the model's own limit")
  (def big (user (string/repeat "x" 40000)))   # ~10000 tokens
  (def [cap shrunk] (provider/output-room t "s" @[big] @[]))
  (check (and shrunk (< 5000 cap 6000)) "shrunk to the window less the prompt and 4096")
  (def huge (user (string/repeat "x" 62000)))
  (check ((provider/no-output-room t "s" @[huge] @[]) :no-output-room) "under 512: refused")
  (array/push (m :script) {:text "never"})
  (def before (length (m :requests)))
  (check (try (do (complete @[huge]) false) ([e] (truthy? (string/find "and an answer needs 512" (e :provider-error)))))
         "the round is refused before it is sent")
  (check (= before (length (m :requests))))
  (array/clear (m :script))
  (mock-cfg "openai-completions")
  (array/push (m :script) {:text "ok"})
  (complete)
  (check (= 8000 (get-in (last (m :requests)) [:json "max_tokens"])) "the chat lane sends a known cap")
  (os/setenv "NODECODE_MODELS_CATALOG" nil))

(deftest "NODECODE_* sampling controls ride every lane"
  (os/setenv "NODECODE_TEMPERATURE" "0.3")
  (os/setenv "NODECODE_TOP_P" "0.9")
  (os/setenv "NODECODE_TOOL_CHOICE" "required")
  (defn body [dialect effort]
    (mock-cfg dialect)
    (def t (merge (provider/target) {"key" "k" "effort" effort}))
    (json/decode ((((provider/dialects dialect) :request) "s" @[(user "hi")] @[{"name" "eval" "description" "d" "input_schema" {}}] t) :body)))
  (def c (body "openai-completions" "off"))
  (check (= [0.3 0.9 "required"] [(c "temperature") (c "top_p") (c "tool_choice")]))
  (def a (body "anthropic" "off"))
  (check (= [0.3 0.9 "any"] [(a "temperature") (a "top_p") (get-in a ["tool_choice" "type"])]))
  (def at (body "anthropic" "high"))
  (check (and (nil? (at "temperature")) (= 16000 (get-in at ["thinking" "budget_tokens"]))) "thinking drops sampling")
  (def r (body "openai-responses" "off"))
  (check (= [0.3 "required" "none"] [(r "temperature") (r "tool_choice") (get-in r ["reasoning" "effort"])]) "off spells none")
  (def g (body "google" "high"))
  (check (= [0.3 "ANY" "high"] [(get-in g ["generationConfig" "temperature"]) (get-in g ["toolConfig" "functionCallingConfig" "mode"])
                                (get-in g ["generationConfig" "thinkingConfig" "thinkingLevel"])]))
  (os/setenv "NODECODE_CONTEXT_TOKENS" "64000")
  (check (= 64000 ((provider/capability "mock" "m1") :context)) "NODECODE_CONTEXT_TOKENS is the window")
  (each v ["NODECODE_TEMPERATURE" "NODECODE_TOP_P" "NODECODE_TOOL_CHOICE" "NODECODE_CONTEXT_TOKENS"] (os/setenv v nil)))

# ----------------------------------------------- anthropic thinking

(deftest "per-model ladders: adaptive thinking above high, budgets under it"
  (mock-cfg "anthropic" "m1"
            {"providers" {"mock" {"models" [{"id" "m1" "reasoning_options" [{"type" "effort" "values" ["none" "low" "medium" "high" "xhigh" "max"]}]}
                                            {"id" "m2" "reasoning_options" [{"type" "effort" "values" ["low" "high"]}]}]}}})
  (defn body [model effort]
    (json/decode ((((provider/dialects "anthropic") :request) "s" @[(user "hi")] @[]
                    (merge (provider/target {"model" model}) {"key" "k" "effort" effort})) :body)))
  (def a (body "m1" "xhigh"))
  (check (= ["adaptive" "summarized" "xhigh"] [(get-in a ["thinking" "type"]) (get-in a ["thinking" "display"]) (get-in a ["output_config" "effort"])]))
  (check (= "disabled" (get-in (body "m1" "off") ["thinking" "type"])) "off: disabled until the endpoint says otherwise")
  (check (= "low" (get-in (body "m1" "minimal") ["output_config" "effort"]))
         "a rung the model does not list (side work's minimal) is lifted to its lightest, not sent to be refused")
  (check (= "max" (get-in (body "m1" "max") ["output_config" "effort"])) "a listed rung goes as it is")
  (check (= "high" (provider/admitted-effort "medium" ["low" "high"])) "the weakest listed rung above")
  (check (= "high" (provider/admitted-effort "max" ["low" "high"])) "else the strongest")
  (check (= "minimal" (provider/admitted-effort "minimal" nil)) "nothing declared: as it is")
  (check (= 8000 (get-in (body "m2" "medium") ["thinking" "budget_tokens"])) "a budget model")
  (check (deep= @["off" "low" "medium" "high" "xhigh" "max"] (provider/effort-ladder "mock" "m1")))
  (check (deep= @["off" "low" "high"] (provider/effort-ladder "mock" "m2")) "off offered once")
  (reset)
  (array/push (m :script) {:status 400 :body (json/encode {"error" {"message" "\"thinking.type.disabled\" is not supported for this model. Use \"thinking.type.adaptive\" and \"output_config.effort\""}})})
  (array/push (m :script) {:text "ok"})
  (def r (complete))
  (check (= "ok" (text-of r)) "relearned and sent again at once")
  (def second (get-in (m :requests) [1 :json]))
  (check (= ["adaptive" "low"] [(get-in second ["thinking" "type"]) (get-in second ["output_config" "effort"])])
         "a model that always thinks runs at its weakest rung"))

(deftest "adaptive thinking replays only behind the prefix it was signed against"
  (mock-cfg "anthropic" "m1"
            {"general" {"default_model" {"provider" "mock" "model" "m1" "effort" "high"}}
             "providers" {"mock" {"models" [{"id" "m1" "reasoning_options" [{"type" "effort" "values" ["low" "high" "max"]}]}
                                            {"id" "m2" "reasoning_options" [{"type" "effort" "values" ["low" "high"]}]}]}}})
  (reset)
  (array/push (m :script) {:reasoning "ponder" :signature "S1" :tools [{:name "eval" :input {"form" "1"}}]})
  (def tools @[{"name" "eval" "description" "d" "input_schema" {}}])
  (def t (provider/target))
  (def r1 (provider/complete t "sys" @[(user "hi")] tools (fn [_])))
  (def th (get-in r1 ["content" 0]))
  (check (= ["thinking" "S1"] [(th "type") (th "signature")]))
  (check (string? (th "reasoning_prefix")) "the reply's signed block carries its request's prefix")
  (def call (get-in r1 ["content" 1]))
  (def history @[(user "hi") @{"role" "assistant" "content" (r1 "content")}
                 @{"role" "tool" "content" @[@{"type" "tool_result" "id" (call "id") "name" "eval" "text" "1"}]}])
  (defn sent [system msgs tls &opt model]
    (def b (json/decode ((((provider/dialects "anthropic") :request) system msgs tls
                          (merge (provider/target (if model {"model" model} {})) {"key" "k" "effort" "high"})) :body)))
    (def a (find |(= "assistant" ($ "role")) (b "messages")))
    (map |($ "type") (a "content")))
  (check (deep= @["thinking" "tool_use"] (sent "sys" history tools)) "an unchanged prefix replays the block")
  (check (deep= @["tool_use"] (sent "another system" history tools)) "a changed system prompt sheds it")
  (check (deep= @["tool_use"] (sent "sys" history @[;tools {"name" "read" "description" "r" "input_schema" {}}]))
         "another tool sheds it")
  (check (deep= @["thinking" "tool_use"] (sent "sys" history @[;(reverse tools)])) "the tools bind as a set")
  (def moved @[(user "evicted") ;history])
  (check (deep= @["tool_use"] (sent "sys" moved tools)) "a change ahead of the message sheds it")
  (check (deep= @["thinking" "tool_use"] (sent "sys" moved tools "m2")) "budget thinking binds nothing: every signed block replays")
  (def unbound @[(user "hi") @{"role" "assistant" "content" (map |(put (table/clone $) "reasoning_prefix" nil) (r1 "content"))}])
  (check (deep= @["tool_use"] (sent "sys" unbound tools)) "an unbound block never replays to an adaptive model")
  (def redacted @[(user "hi") @{"role" "assistant"
                                "content" @[@{"type" "opaque" "dialect" "anthropic" "item" {"type" "redacted_thinking" "data" "xyz"}
                                              "reasoning_prefix" (th "reasoning_prefix")}
                                            @{"type" "text" "text" "ok"}]}])
  (def rb (json/decode ((((provider/dialects "anthropic") :request) "sys" redacted tools
                         (merge (provider/target) {"key" "k" "effort" "high"})) :body)))
  (check (= {"type" "redacted_thinking" "data" "xyz"} (freeze (get-in rb ["messages" 1 "content" 0])))
         "redacted thinking replays verbatim behind its prefix"))

(deftest "the Models API says up front how a model takes thinking off"
  (def ladder [{"type" "effort" "values" ["low" "high" "max"]}])
  (mock-cfg "anthropic" "t1"
            {"providers" {"mock" {"models" (seq [id :in ["t1" "t2" "t3" "t4" "t5"]] {"id" id "reasoning_options" ladder})}}})
  (def asked @[])
  (def answers @{(string (m :url) "/models/t1")
                 {:status 200 :body (json/encode {"id" "t1" "capabilities" {"thinking" {"types" {"adaptive" {"supported" true} "between_tools" {"supported" true}
                                                                                                "disabled" {"supported" false}}}}})}
                 (string (m :url) "/models/t2")
                 {:status 200 :body (json/encode {"capabilities" {"thinking" {"types" {"adaptive" {"supported" true} "disabled" {"supported" false}}}}})}
                 (string (m :url) "/models/t3") {:status 503 :body ""}})
  (def old provider/listing-get)
  (set provider/listing-get (fn [url headers proxy] (array/push asked [url headers]) (or (answers url) {:status 404 :body ""})))
  (defn body [model]
    (json/decode ((((provider/dialects "anthropic") :request) "s" @[(user "hi")] @[]
                   (merge (provider/target {"model" model}) {"key" "k" "effort" "off"})) :body)))
  (unless (not-on-windows "the hermetic posture asks nothing"
                          "the posture is an empty NODECODE_PROVIDER_MODELS_CACHE, and Windows holds no empty environment variable")
    (check (= "disabled" (get-in (body "t1") ["thinking" "type"])) "the hermetic posture asks nothing")
    (check (empty? asked)))
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" (util/path-join home "provider-models.json"))
  (check (= "between_tools" (get-in (body "t1") ["thinking" "type"])) "the declared spelling, with no refused round first")
  (check (= "k" (get-in asked [0 1 "x-api-key"])) "asked with the provider's own key")
  (body "t1")
  (check (= 1 (length asked)) "asked once per endpoint and model")
  (def t2 (body "t2"))
  (check (= ["adaptive" "low"] [(get-in t2 ["thinking" "type"]) (get-in t2 ["output_config" "effort"])])
         "a model declaring it always thinks runs at its weakest rung")
  (check (= "disabled" (get-in (body "t3") ["thinking" "type"])) "an endpoint that did not answer: disabled")
  (body "t3")
  (check (= 4 (length asked)) "a 503 is no answer: asked again")
  (body "t4") (body "t4")
  (check (= 5 (length asked)) "a 404 is the endpoint's answer, kept")
  (array/clear asked)
  (((provider/dialects "anthropic") :request) "s" @[(user "hi")] @[]
    (merge (provider/target {"model" "t5"}) {"key" "k" "effort" "high"}))
  (check (empty? asked) "a request that thinks asks nothing")
  (set provider/listing-get old)
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" ""))

(deftest "anthropic_cache TTLs and the tools breakpoint"
  (defn body [&opt messages]
    (json/decode ((((provider/dialects "anthropic") :request) "s" (or messages @[(user "hi")])
                    @[{"name" "eval" "description" "d" "input_schema" {}}]
                    (merge (provider/target) {"key" "k" "effort" "off"})) :body)))
  (mock-cfg "anthropic")
  (def b (body))
  (check (get-in b ["tools" 0 "cache_control"]) "the tools carry a breakpoint")
  (check (deep= @{"type" "ephemeral"} (get-in b ["system" 0 "cache_control"])))
  (mock-cfg "anthropic" "m1" {"anthropic_cache" {"static_ttl" "1h" "conversation_ttl" "1h"}})
  (def req (((provider/dialects "anthropic") :request) "s" @[(user "hi")] @[] (merge (provider/target) {"key" "k" "effort" "off"})))
  (def h (json/decode (req :body)))
  (check (= "1h" (get-in h ["system" 0 "cache_control" "ttl"])))
  (check (= "1h" (get-in h ["messages" 0 "content" 0 "cache_control" "ttl"])))
  (check (= "extended-cache-ttl-2025-04-11" (get-in req [:headers "anthropic-beta"])))
  (mock-cfg "anthropic" "m1" {"anthropic_cache" {"conversation_ttl" "1h"}})
  (check (nil? (get-in (body) ["system" 0 "cache_control" "ttl"])) "conversation 1h alone refuses: the defaults")
  # A second turn: the end of the turn ahead is marked too.
  (mock-cfg "anthropic")
  (def two (body @[(user "one") @{"role" "assistant" "content" @[@{"type" "text" "text" "a"}]} (user "two")]))
  (check (get-in two ["messages" 1 "content" 0 "cache_control"]) "the turn ahead's end")
  (check (= 4 (+ (length (filter |(get-in $ ["content" 0 "cache_control"]) (two "messages")))
                 (if (get-in two ["system" 0 "cache_control"]) 1 0) (if (get-in two ["tools" 0 "cache_control"]) 1 0)))
         "four breakpoints at most"))

# --------------------------------------------------- slow start

(deftest "a backup behind it cuts a slow first token"
  (reset)
  (mock-cfg "anthropic" "m1" {"failover" {"chain" [{"provider" "mock2" "model" "b1"}] "first_token_seconds" 1}})
  (array/push (m :script) {:text "late" :chunk-delay 2})
  (array/push (m2 :script) {:text "from the backup"})
  (def events @[])
  (def t0 (os/clock :monotonic))
  (def r (provider/complete (provider/target) "sys" @[(user "hi")] @[] (fn [_]) :on-event |(array/push events $)))
  (check (= "from the backup" (text-of r)))
  (check (= "mock2" (r "provider")))
  (check (< (- (os/clock :monotonic) t0) 5) "left within seconds, not after the slow stream")
  (check (find |(= :fallback ($ :kind)) events))
  (check (= "slow_start" (provider/failover-trigger {:slow-start true :provider-error "x"}))))

(deftest "a backup the config names no provider or no model for is never asked, and the next one is"
  (reset)
  (mock-cfg "anthropic" "m1" {"failover" {"chain" [1 {"model" "m-only"} {"provider" "mock2"} {"provider" "mock2" "model" 7} {"provider" "mock2" "model" "b1"}]}})
  (array/push (m :script) {:status 400 :body `{"error":{"message":"no such model"}}`})
  (array/push (m2 :script) {:text "from the backup"})
  (check (= "from the backup" (text-of (provider/complete (provider/target) "sys" @[(user "hi")] @[] (fn [_])))))
  (check (= 1 (length (m :requests))) "no model nobody named is asked of the default provider")
  (check (deep= @["b1"] (map |(get-in $ [:json "model"]) (m2 :requests))) (string/format "%j" (map |(get-in $ [:json "model"]) (m2 :requests)))))

(deftest "a room's press skips an attempt waiting for its first token"
  (reset)
  (mock-cfg "anthropic" "m1" {"failover" {"chain" [{"provider" "mock2" "model" "b1"}] "first_token_seconds" 0}})
  (array/push (m :script) {:text "late" :chunk-delay 3})
  (array/push (m2 :script) {:text "from the backup"})
  (def events @[])
  (def seen @{})
  (ev/go (fn []
           (for i 0 100
             (when-let [next (provider/provider-attempt-next "skip-s")]
               (put seen :next next)
               (put seen :skip (provider/skip-provider-attempt "skip-s" "skipped from the room"))
               (put seen :again (provider/provider-attempt-next "skip-s"))
               (put seen :second (provider/skip-provider-attempt "skip-s"))
               (break))
             (ev/sleep 0.05))))
  (def t0 (os/clock :monotonic))
  (def r (provider/complete (provider/target) "sys" @[(user "hi")] @[] (fn [_]) :session "skip-s"
                            :on-event |(array/push events $)))
  (check (= "from the backup" (text-of r)))
  (check (< (- (os/clock :monotonic) t0) 2.9) "left within a second of the press")
  (check (deep= {"provider" "mock2" "model" "b1"} (seen :next)) "the waiting attempt names its candidate")
  (check (deep= (seen :next) (seen :skip)) "a skip answers where the round goes")
  (check (nil? (seen :again)) "a skipped wait offers no second skip")
  (check (nil? (seen :second)))
  (check (= "skipped from the room" ((find |(= :fallback ($ :kind)) events) :reason)) "the cut's words")
  (check (nil? (provider/provider-attempt-next "skip-s")) "nothing waits once the round is done")
  (check (nil? (provider/skip-provider-attempt "nobody")) "nothing to skip"))

# ------------------------------------------------ continuation

(deftest "a stream cut past the rerun ceiling is continued, not re-run"
  (reset)
  (mock-cfg "anthropic" "m1" {"providers" {"mock" {"stream_rerun_ceiling_seconds" 0.2 "stream_idle_timeout_ms" 1000}}})
  (array/push (m :script) {:text "Hello wor" :chunk-delay 0.15 :hang 30})
  (array/push (m :script) {:text "ld!"})
  (def events @[])
  (def r (provider/complete (provider/target) "sys" @[(user "hi")] @[] (fn [_]) :on-event |(array/push events $)))
  (check (= "Hello world!" (text-of r)) "the seal and the continuation merged")
  (def sent (get-in (m :requests) [1 :json "messages"]))
  (check (= "Hello wor" (get-in sent [1 "content" 0 "text"])) "the cut reply goes back as the assistant's own")
  (check (string/find "Continue exactly from where your reply left off" (get-in sent [2 "content" 0 "text"])))
  (check (find |(and (= :voided ($ :kind)) (= "continued" ($ :disposition))) events))
  (check (find |(and (= :retry ($ :kind)) ($ :continued)) events)))

# ------------------------------------------------ a quiet cut

(deftest "a stream closed before the reply is over is cut off and tried again, on every wire"
  (each dialect ["openai-completions" "anthropic" "openai-responses" "google"]
    (reset)
    (mock-cfg dialect)
    (array/push (m :script) {:text "first half of an answer" :hang-after 3})
    (array/push (m :script) {:text "the whole answer"})
    (def events @[])
    (def r (provider/complete (provider/target) "sys" @[(user "hi")] @[] (fn [_]) :on-event |(array/push events $)))
    (check (= "the whole answer" (text-of r)) (string dialect ": " (text-of r)))
    (check (r "stop_reason") dialect)
    (check (= 2 (length (m :requests))) dialect)
    (def retry (find |(= :retry ($ :kind)) events))
    (check (= "the connection closed before the reply was finished" (get retry :detail)) (string/format "%s %j" dialect events))
    (check (find |(and (= :voided ($ :kind)) (not (empty? ($ :text)))) events) (string dialect ": what came is kept as cut"))))

(deftest "a stream that says it is over without a reason is a whole answer"
  (each dialect ["openai-completions" "anthropic"]
    (reset)
    (mock-cfg dialect)
    (array/push (m :script) {:text "all of it" :stop :none})
    (def r (complete))
    (check (= "all of it" (text-of r)) dialect)
    (check (= 1 (length (m :requests))) (string dialect ": asked once"))
    (check (index-of (r "stop_reason") ["stop" "end_turn"]) (string dialect ": " (r "stop_reason")))))

(deftest "the Responses wire says why a reply is incomplete, and what it cost"
  (def f (provider/responses-folder (fn [_])))
  ((f :on-event) {:data (json/encode {"type" "response.incomplete"
                                      "response" {"status" "incomplete" "incomplete_details" {"reason" "max_output_tokens"}
                                                  "usage" {"input_tokens" 7 "output_tokens" 80}}})})
  (def r ((f :result)))
  (check (= "max_output_tokens" (r "stop_reason")))
  (check (= 80 (get-in r ["usage" "output_tokens"]))))

(deftest "a prompt Google blocks says so rather than being tried again"
  (def f (provider/google-folder (fn [_])))
  (def e (try ((f :on-event) {:data (json/encode {"promptFeedback" {"blockReason" "SAFETY"}})}) ([e] e)))
  (check (= "Google blocked the request (SAFETY)" (get e :provider-error)) (string/format "%j" e))
  (check (not (get e :retryable))))

# ------------------------------------------------ images

(def png "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg==")
(defn with-image [] @[@{"role" "user" "content" @[@{"type" "text" "text" "look"} @{"type" "image" "media_type" "image/png" "data" png}]}])

(deftest "a failed request carrying images is re-sent without them"
  (reset)
  (mock-cfg "anthropic")
  (array/push (m :script) {:status 400 :body (json/encode {"error" {"message" "image not supported"}})})
  (array/push (m :script) {:text "seen as text"})
  (def r (complete (with-image) :session "img-s"))
  (check (= "seen as text" (text-of r)))
  (def second ((get (m :requests) 1) :body))
  (check (not (string/find png second)) "the image is gone")
  (check (string/find "1 image withheld from this request" second) "a note stands where it was")
  # The second failure carrying images withholds them for good.
  (array/push (m :script) {:status 400 :body "no"})
  (array/push (m :script) {:text "again"})
  (complete (with-image) :session "img-s")
  (check (string/find "the second this turn" ((get (m :requests) 3) :body)) "latched")
  (array/push (m :script) {:text "third"})
  (complete (with-image) :session "img-s")
  (check (not (string/find png ((get (m :requests) 4) :body))) "withheld up front from then on")
  (check (= :unknown (provider/model-reads-images "mock" "m1"))))

# ------------------------------------------------- listings

(deftest "provider listings: fetched, cached, failures kept beside rows"
  (mock-cfg "openai-completions" "m1" {"providers" {"mock" {"models" [{"id" "hand-typed"}]}}})
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" (util/path-join home "provider-models.json"))
  (def asked @[])
  (def answers @{(string (m :url) "/models")
                 {:status 200 :body (json/encode {"data" [{"id" "b-model" "context_length" 131072} {"id" "a-model"} {"id" "a-model"}]})}})
  (def old provider/listing-get)
  (set provider/listing-get (fn [url headers proxy] (array/push asked [url headers]) (or (answers url) {:status 404 :body ""})))
  (check (index-of "mock" (provider/listable-provider-ids)) "a base_url makes it listable")
  (check (deep= @["mock"] (provider/refresh-provider-models ["mock"])))
  (check (= "Bearer k" (get-in asked [0 1 "authorization"])) "the provider's own key")
  (check (= 131072 (provider/listed-context-window "b-model" "mock")) "the listing's window")
  (check (= 131072 ((provider/capability "mock" "b-model") :context)) "and the capability reads it")
  (def [rows] (provider/model-choices))
  (check (deep= @["a-model" "b-model" "hand-typed"] (seq [r :in rows :when (= "mock" (r "provider"))] (r "model")))
         "undated rows by id")
  (check (not (index-of "mock" (provider/stale-provider-ids))) "fresh for ten minutes")
  (each u (provider/listing-urls (m :url))
    (put answers u {:status 401 :body (json/encode {"error" {"code" "invalid_api_key"}})}))
  (provider/refresh-provider-models ["mock"])
  (def e (provider/provider-models-entry "mock"))
  (check (= "HTTP 401 invalid_api_key" (e :error)))
  (check (= 2 (length (e :models))) "the rows the last answer carried are kept")
  (check (deep= ["http://x/models" "http://x/v1/models"] (provider/listing-urls "http://x")) "an unversioned base tries /v1 too")
  # One that answers nothing in its time is not asked again, there or at /v1.
  (var tries 0)
  (set provider/listing-get (fn [&] (++ tries) (ev/with-deadline 0.05 (ev/sleep 5))))
  (check (= "deadline expired" (get (provider/list-provider-models "mock") 1)))
  (check (= 1 tries) (string tries " tries"))
  (check (deep= ["http://x/v1/models"] (provider/listing-urls "http://x/v1/")))
  (check (deep= [@[@{"id" "gemini-x" "display" "G"}] nil]
                (provider/parse-listing (json/encode {"models" [{"name" "models/gemini-x" "displayName" "G"}]}))))
  (check (deep= [@[] nil] (provider/parse-listing `{"object":"list","data":null}`)) "ollama with nothing pulled")
  (set provider/listing-get old)
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" ""))

(deftest "/models' rows: the catalog's turn models of retained providers, own first, newest first"
  (mock-cfg "openai-completions" "m1"
            {"providers" {"mock" {"models" [{"id" "vendor/acme-old"}]}
                          "nodecode" {"sdk" "openai-completions" "base_url" "http://127.0.0.1:9/v1" "api_key" "x"
                                      "models" [{"id" "cyber-1"}]}}})
  (def tool-text {"tool_call" true "modalities" {"input" ["text"] "output" ["text"]}})
  (use-catalog {"acme" {"npm" "@ai-sdk/openai-compatible" "api" "https://acme.example/v1" "name" "Acme"
                        "models" {"acme-2" (merge tool-text {"name" "Acme 2" "release_date" "2026-05-01" "limit" {"context" 200000}})
                                  "acme-10" (merge tool-text {"name" "Acme 10" "release_date" "2026-05-01"})
                                  "acme-old" (merge tool-text {"name" "Acme Old" "release_date" "2025-01-01"})
                                  "speech" {"tool_call" true "modalities" {"output" ["audio"]} "release_date" "2026-09-01"}
                                  "notool" {"tool_call" false "release_date" "2026-09-01"}}}
                "nolane" {"npm" "@ai-sdk/elsewhere" "api" "https://nolane.example" "models" {"nl-1" tool-text}}
                "other" {"npm" "@ai-sdk/openai-compatible" "api" "https://other.example/v1" "models" {"o-1" tool-text}}})
  (os/setenv "ACME_API_KEY" "a")
  (os/setenv "NOLANE_API_KEY" "n")
  (def [rows] (provider/model-choices))
  (def ids (map |(string ($ "provider") "/" ($ "model")) rows))
  (check (= "nodecode/cyber-1" (first ids)) "nodecode.ai's own lead")
  (check (deep= @["acme/acme-10" "acme/acme-2" "acme/acme-old" "mock/vendor/acme-old"]
                (filter |(or (string/has-prefix? "acme/" $) (= "mock/vendor/acme-old" $)) ids))
         "newest first: a release date, then the higher version; a router's row dated by its bare id, then by provider")
  (check (not (find |(string/has-prefix? "other/" $) ids)) "a provider nothing connects is not retained")
  (check (not (find |(string/has-prefix? "nolane/" $) ids)) "a provider no lane drives lists nothing")
  (check (not (find |(index-of $ ["acme/speech" "acme/notool"]) ids)) "only models a turn can run on")
  (def row (fn [id] (find |(= id (string ($ "provider") "/" ($ "model"))) rows)))
  (check (= ["Acme 2" 200000] [((row "acme/acme-2") "name") ((row "acme/acme-2") "context")]) "the catalog's name and window")
  (check (= "Acme Old" ((row "mock/vendor/acme-old") "name")) "an unnamed row takes the catalog's name")
  (check (provider/newer-version? "opus-4-6" "opus-4-5"))
  (check (provider/newer-version? "z-10" "z-2"))
  (check (provider/newer-version? "gpt-5.1" "gpt-5") "an id above its own prefix")
  (os/setenv "ACME_API_KEY" nil)
  (os/setenv "NOLANE_API_KEY" nil)
  (os/setenv "NODECODE_MODELS_CATALOG" nil))

(deftest "Ollama answers at OLLAMA_HOST with no config entry"
  (mock-cfg "anthropic")
  (check (= "http://127.0.0.1:11434/v1" (get-in (provider/providers) ["ollama" "base_url"])))
  (os/setenv "OLLAMA_HOST" "0.0.0.0:9999")
  (check (= "http://127.0.0.1:9999/v1" (provider/local-runtime-base-url "ollama")))
  (os/setenv "OLLAMA_HOST" "https://box.ts.net")
  (check (= "https://box.ts.net:443/v1" (provider/local-runtime-base-url "ollama")))
  (check (provider/local-endpoint? "https://box.ts.net:443/v1"))
  (os/setenv "OLLAMA_HOST" nil))

(deftest "a models.dev provider with no config entry resolves its api and wire"
  (use-catalog {"acme" {"npm" "@ai-sdk/openai-compatible" "api" "https://${ACME_HOST}/v1" "name" "Acme" "models" {}}})
  (mock-cfg "anthropic")
  (check ((provider/target {"provider" "acme" "model" "x"}) "unconfigured") "a blank nothing fills")
  (os/setenv "ACME_HOST" "acme.test")
  (def t (provider/target {"provider" "acme" "model" "x"}))
  (check (= ["openai-completions" "https://acme.test/v1"] [(get-in t ["spec" "sdk"]) (get-in t ["spec" "base_url"])]))
  (check (= "https://acme.test/v1/chat/completions" (provider/endpoint-url t)) "the full endpoint")
  (os/setenv "ACME_HOST" nil)
  (os/setenv "NODECODE_MODELS_CATALOG" nil))

# ------------------------------------------------- proxies and headers

(defn- proxy-server
  "A one-connection proxy that records what it was asked and answers a
  canned HTTP response itself: socks5 when SOCKS."
  [socks]
  (def seen @{})
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (ev/go (fn []
           (net/accept-loop server
             (fn [s]
               (defer (net/close s)
                 (def buf @"")
                 (defn need [n] (while (< (length buf) n) (net/read s 4096 buf)))
                 (when socks
                   (need 3) (net/write s "\x05\x00") (buffer/clear buf)
                   (need 5)
                   (def hl (buf 4))
                   (need (+ 7 hl))
                   (put seen :connect (string (string/slice buf 5 (+ 5 hl)) ":" (+ (* 256 (buf (+ 5 hl))) (buf (+ 6 hl)))))
                   (net/write s "\x05\x00\x00\x01\x00\x00\x00\x00\x00\x00")
                   (buffer/clear buf))
                 (while (not (string/find "\r\n\r\n" buf)) (net/read s 4096 buf))
                 (put seen :line (string/trim (util/first-line (string buf))))
                 (net/write s "HTTP/1.1 200 OK\r\ncontent-length: 2\r\nconnection: close\r\n\r\nok"))))))
  [(string (if socks "socks5" "http") "://127.0.0.1:" port) seen server])

(deftest "providers.<id>.proxy: an http or socks5 proxy carries the request"
  (def [hp hseen hs] (proxy-server false))
  (def r (http/request {:url "http://upstream.test:8080/v1/models" :proxy hp :timeout 5}))
  (check (= "ok" (r :body)))
  (check (= "GET http://upstream.test:8080/v1/models HTTP/1.1" (hseen :line)) "the absolute form, to the proxy")
  (net/close hs)
  (def [sp sseen ss] (proxy-server true))
  (def r2 (http/request {:url "http://upstream.test:8080/v1/models" :proxy sp :timeout 5}))
  (check (= "ok" (r2 :body)))
  (check (= "upstream.test:8080" (sseen :connect)) "socks5 CONNECT names the origin")
  (check (= "GET /v1/models HTTP/1.1" (sseen :line)))
  (net/close ss))

(deftest "OpenRouter hears the app's name; no other host does"
  (check (= "https://nodecode.ai" ((provider/attribution-headers "https://openrouter.ai/api/v1/chat/completions") "HTTP-Referer")))
  (check (= "NODECODE" ((provider/attribution-headers "https://openrouter.ai/api/v1/x") "X-OpenRouter-Title")))
  (check (nil? ((provider/attribution-headers "https://openrouter.ai/x" {"x-openrouter-title" "Mine"}) "X-OpenRouter-Title"))
         "the provider's own header outranks it")
  (check (empty? (provider/attribution-headers "https://api.openai.com/v1/x"))))

(deftest "a key command is bounded"
  (def old provider/credential-command-seconds)
  (set provider/credential-command-seconds 1)
  (def t0 (os/clock :monotonic))
  (def err (try (do (provider/credential "local" {"sdk" "openai-completions" "api_key" "!sleep 20"}) nil)
             ([e] (e :provider-error))))
  (check (= "credential command ran past 1 seconds" err))
  (check (< (- (os/clock :monotonic) t0) 5))
  (set provider/credential-command-seconds old))

(deftest "/models: every provider the operator set up has a model listed or a word why not; a runtime merely looked for has none"
  (def dir (util/path-join home "unlisted"))
  (util/mkdirp dir)
  (def path (util/path-join dir "listings.json"))
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" path)
  (mock-cfg "openai-completions" "m1"
            {"providers" {"mock" {"sdk" "openai-completions" "base_url" "http://127.0.0.1:9/v1" "api_key" "k-told-no-one"}
                          "bare" {"sdk" "openai-completions"}
                          "wireless" {"base_url" "http://127.0.0.1:9/v1"}
                          "listed" {"sdk" "openai-completions" "base_url" "http://127.0.0.1:9/v1" "models" ["one"]}}})
  (defn why [] (tabseq [r :in ((provider/model-choices) 1)] (r "provider") (r "reason")))
  (def unread (why))
  (check (= "its list has not been read yet" (unread "mock")) (string/format "%j" unread))
  (check (= "no key is saved for it" (unread "bare")) (string/format "%j" unread))
  (check (string/find "names no wire" (or (unread "wireless") "")) (string/format "%j" unread))
  (check (nil? (unread "listed")) "one with a model of its own needs no word")
  (check (nil? (unread "ollama")) "nor a runtime nobody configured")
  (def old provider/listing-get)
  (set provider/listing-get (fn [&] (error "Connection refused")))
  (provider/refresh-provider-models ["mock"])
  (check (= "Connection refused" ((why) "mock")) (string/format "%j" (why)))
  (set provider/listing-get (fn [&] {:status 200 :body `{"data":[]}`}))
  (provider/refresh-provider-models ["mock"])
  (def r (find |(= "mock" ($ "provider")) ((provider/model-choices) 1)))
  (check (= true (r "empty")) (string/format "%j" r))
  (check (not (string/find "told-no-one" (string/format "%j" ((provider/model-choices) 1)))) "and no key in any of it")
  (set provider/listing-get old)
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" ""))

(finish)
