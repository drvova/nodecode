# wire.janet -- the Cloud Code Assist request, and its stream as Gemini chunks.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-google-gemini-cli in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's google-gemini-cli provider (see NOTICE):
# buildRequest, the stream walk and the planning-leak buffer, the message
# and tool conversion of google-shared.ts, the effort mapping of stream.ts
# and model-thinking.ts, and a compact form of the two Google schema
# normalizers. Pure transforms, no I/O.
#
# A request is the Gemini generateContent body wrapped with the account's
# project and the model the request names:
#   {"project": P, "model": M, "request": {contents, systemInstruction,
#    tools, toolConfig, generationConfig}}
# and every streamed event is {"response": <a Gemini chunk>, "traceId": T},
# or {"error": {code, message, status}} when the stream fails in band.
#
# The next round replays what the last one signed. The thought's and the
# answer's signatures, and the model that made them (a signature is only
# replayed to its own model), ride the blocks of the message itself as
# thought_signature and producer -- fields no other dialect reads -- and a
# call's signature as the core's Gemini fold keeps it.

(def skip-signature "The sentinel an unsigned function call carries where Cloud Code Assist requires a signature."
  "skip_thought_signature_validator")
(def non-vision-placeholder "[image omitted: model does not support vision]")
(def google-thinking "omp's default thinking budget per effort, for a model that names none."
  {"minimal" 1024 "low" 4096 "medium" 8192 "high" 16384 "xhigh" 24575 "max" 32768})
(def min-output-tokens "The answer room a thinking budget leaves inside the output ceiling." 1024)
(def output-cap-when-unknown "The output ceiling when neither the round nor the model names one." 64000)

(defn- blank? [s] (or (nil? s) (empty? (string/trim (string s)))))
(defn- trim-start [s] (string/triml s " \t\r\n\f\xC2\xA0"))

# ------------------------------------------------------------ the models

(defn- gemini-generation [id]
  (when-let [m (peg/match ~(* "gemini-" (<- :d+)) (string/ascii-lower id))] (scan-number (m 0))))

(defn inferred-facts
  "The wire facts of a model the bundled rows do not carry, inferred from
  its id the way omp's class rules would place it."
  [model]
  (def id (string/ascii-lower model))
  (def generation (gemini-generation id))
  (def claude (truthy? (string/find "claude" id)))
  @{"id" model
    "class" (cond claude "anthropic" generation "gemini" "unknown")
    "reasoning" (truthy? (and generation (>= generation 2)))
    "images" true "tools" true
    "compat" @{"function_part_id" claude "legacy_parameters" claude "drop_unsigned_thinking" claude
               "skip_signature_first_call" (truthy? (and generation (>= generation 3)))
               "multimodal_function_response" (truthy? (and generation (>= generation 3)))}})

(defn compat [facts flag] (truthy? (get-in facts ["compat" flag])))

# ------------------------------------------------------------ tool schemas

(def unsupported-schema-fields
  ["$schema" "$ref" "$defs" "definitions" "$dynamicRef" "$dynamicAnchor" "examples" "prefixItems"
   "unevaluatedProperties" "unevaluatedItems" "patternProperties" "additionalProperties"
   "propertyNames" "minItems" "maxItems" "minLength" "maxLength" "minimum" "maximum"
   "exclusiveMinimum" "exclusiveMaximum" "multipleOf" "pattern" "format" "dependencies"
   "dependentSchemas" "dependentRequired" "x-mcp-header" "deprecated" "readOnly" "writeOnly"
   "$comment"])

(def liftable-fields
  ["pattern" "format" "minLength" "maxLength" "minimum" "maximum" "exclusiveMinimum"
   "exclusiveMaximum" "multipleOf" "minItems" "maxItems" "examples"])

(defn- schema-reference [root reference]
  (when-let [m (peg/match ~(* "#/" (<- (+ "$defs" "definitions")) "/" (<- (some 1)) -1) (or reference ""))]
    (get-in root [(m 0) (m 1)])))

(defn- merge-branches [node branches]
  (each b branches
    (when (dictionary? b)
      (eachp [k v] b
        (cond (and (= k "properties") (dictionary? v))
              (do (unless (dictionary? (node "properties")) (put node "properties" @{}))
                (def props (node "properties"))
                (eachp [n s] v (when (nil? (props n)) (put props n s))))
              (and (= k "required") (indexed? v))
              (let [seen @{} out @[]]
                (each x [;(or (node "required") []) ;v] (unless (seen x) (put seen x true) (array/push out x)))
                (put node "required" out))
              (nil? (node k)) (put node k v)))))
  node)

(defn normalize-schema
  "SCHEMA as Google's wire takes a tool's parameters: MODE :google for the
  JSON-Schema field (parametersJsonSchema), :cca for the legacy parameters
  field, which takes no combiner, no type list and no nullable."
  [schema mode &opt root depth]
  (def root (or root schema))
  (def depth (or depth 0))
  (cond
    (= schema true) @{}
    (not (dictionary? schema)) schema
    (> depth 32) @{"type" "object" "properties" @{}}
    (do
      (def node (table ;(kvs schema)))
      (def spilled @[])
      (defn sub [s] (normalize-schema s mode root (inc depth)))
      (when-let [target (schema-reference root (node "$ref"))]
        (put node "$ref" nil)
        (merge-branches node [target]))
      (when (= mode :cca)
        (when-let [all (node "allOf")]
          (put node "allOf" nil)
          (merge-branches node (map sub all)))
        (each k ["anyOf" "oneOf"]
          (when-let [branches (node k)]
            (put node k nil)
            (def kept (filter |(not= "null" (get $ "type")) (map sub branches)))
            (if (all |(= "object" (get $ "type")) kept)
              (merge-branches node kept)
              (merge-branches node [(first kept)]))))
        (put node "not" nil))
      (def t (node "type"))
      (when (indexed? t)
        (def kinds (filter |(not= "null" $) t))
        (put node "type" (or (first kinds) "string"))
        (when (and (index-of "null" t) (= mode :google)) (put node "nullable" true)))
      (when (= mode :cca) (put node "nullable" nil))
      (when (not (nil? (node "const")))
        (def c (node "const"))
        (put node "const" nil)
        (when (string? c) (put node "enum" @[c])))
      (when (indexed? (node "enum"))
        (def strings (filter string? (node "enum")))
        (put node "enum" (unless (empty? strings) strings)))
      (when (and (node "enum") (nil? (node "type"))) (put node "type" "string"))
      (each k unsupported-schema-fields
        (def v (node k))
        (unless (nil? v)
          (when (index-of k liftable-fields) (array/push spilled [k v]))
          (put node k nil)))
      (unless (empty? spilled)
        (def said (string "{" (string/join (map (fn [[k v]] (string k ": " (json/encode v))) spilled) ", ") "}"))
        (def existing (node "description"))
        (put node "description" (if (blank? existing) said (string existing "\n\n" said))))
      (when (dictionary? (node "properties"))
        (put node "properties" (tabseq [[n p] :pairs (node "properties")] n (sub p))))
      (def items (node "items"))
      (cond (dictionary? items) (put node "items" (sub items))
            (indexed? items) (put node "items" (if (empty? items) @{} (sub (items 0)))))
      (each k ["anyOf" "oneOf" "allOf"]
        (when (indexed? (node k)) (put node k (map sub (node k)))))
      (when (= "object" (node "type"))
        (unless (dictionary? (node "properties")) (put node "properties" @{}))
        (when (indexed? (node "required"))
          (def named (filter |(not (nil? (get-in node ["properties" $]))) (node "required")))
          (put node "required" (unless (empty? named) named))))
      node)))

(defn cca-tools
  "TOOLS ({name description input_schema}) as Gemini function declarations:
  the JSON-Schema field, or the legacy one where FACTS say the model reads it."
  [tools facts]
  (def legacy (compat facts "legacy_parameters"))
  @[@{"functionDeclarations"
      (map (fn [x]
             (def schema (or (x "input_schema") @{"type" "object"}))
             (if legacy
               @{"name" (x "name") "description" (or (x "description") "") "parameters" (normalize-schema schema :cca)}
               @{"name" (x "name") "description" (or (x "description") "")
                 "parametersJsonSchema" (normalize-schema schema :google)}))
           tools)}])

# ---------------------------------------------------------------- thinking

(defn- rank [e] (provider/effort-rank e))

(defn model-efforts [facts]
  (sort-by rank (filter rank (or (get-in facts ["thinking" "efforts"]) []))))

(defn supported-effort
  "ASKED as one of EFFORTS: itself, else the strongest below it, else the weakest."
  [asked efforts]
  (cond (index-of asked efforts) asked
        (empty? efforts) asked
        (or (last (filter |(< (rank $) (or (rank asked) 0)) efforts)) (first efforts))))

(defn routed-model
  "The model id a request at EFFORT names (nil for thinking off)."
  [facts effort]
  (or (get-in facts ["thinking" "routing" (or effort "off")]) (facts "request_model_id") (facts "id")))

(defn- default-effort [facts]
  (def efforts (model-efforts facts))
  (def requested (facts "request_model_id"))
  (or (when requested (find |(= requested (get-in facts ["thinking" "routing" $])) efforts))
      (first efforts)))

(defn thinking-level [effort facts]
  (case effort
    "minimal" (let [m (get-in facts ["thinking" "routing" "minimal"])]
                (if (and m (= m (get-in facts ["thinking" "routing" "low"]))) "LOW" "MINIMAL"))
    "low" "LOW"
    "medium" "MEDIUM"
    "HIGH"))

(defn thinking-plan
  "[MODEL THINKING-CONFIG MAX-TOKENS] of a round at EFFORT (nil or off for
  none) whose answer may run to BASE-TOKENS."
  [facts effort base-tokens]
  (def reasoning (truthy? (facts "reasoning")))
  (def mode (get-in facts ["thinking" "mode"]))
  (def suppress (truthy? (get-in facts ["thinking" "suppress_when_off"])))
  (def asked (or (when (and (string? effort) (not= "off" (string/ascii-lower effort))) (string/ascii-lower effort))
                 (when (and reasoning (get-in facts ["thinking" "requires_effort"]) (not suppress))
                   (default-effort facts))))
  (var plan nil)
  (when (and asked reasoning)
    (def e (supported-effort asked (model-efforts facts)))
    (if (= mode "google-level")
      (set plan [(routed-model facts e) @{"includeThoughts" true "thinkingLevel" (thinking-level e facts)} base-tokens])
      (do
        (var budget (or (get-in facts ["thinking" "budgets" e]) (google-thinking e) (google-thinking "high")))
        (def ceiling (facts "output"))
        (def total (min (if base-tokens (+ base-tokens budget) output-cap-when-unknown) (or ceiling math/inf)))
        (when (<= total budget) (set budget (max 0 (- total min-output-tokens))))
        (when (pos? budget)
          (set plan [(routed-model facts e) @{"includeThoughts" true "thinkingBudget" budget} total])))))
  # off: Cloud Code Assist re-applies the model's own default when the
  # config is absent, so a model that must be told says so
  (or plan
      [(routed-model facts nil)
       (when (and reasoning suppress)
         (if (= mode "google-level")
           @{"includeThoughts" false "thinkingLevel" "MINIMAL"}
           @{"includeThoughts" false "thinkingBudget" 0}))
       base-tokens]))

# ---------------------------------------------------------------- history

(defn signature? [text]
  (and (string? text) (not (empty? text)) (zero? (% (length text) 4))
       (truthy? (peg/match ~(* (some (+ :w (set "+/"))) (between 0 2 "=") -1) text))))

(defn demoted-thinking
  "Reasoning a model cannot take back as a thought, as text it reads."
  [facts text]
  (case (facts "class")
    "anthropic" text
    "gemini" (string "```thinking\n" text "\n```")
    (string "<think>\n" text "\n</think>")))

(defn- wire-call-id [id used]
  (def clean (string/join (map |(if (or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (= $ 95) (= $ 45)) (string/from-bytes $) "_")
                               (string/bytes (or id "")))))
  (def clean (string/slice clean 0 (min 64 (length clean))))
  (def clean (if (empty? clean) "call" clean))
  (var wire clean)
  (var n 2)
  (while (used wire)
    (set wire (string (string/slice clean 0 (min 58 (length clean))) "_" n))
    (++ n))
  (put used wire true)
  wire)

(defn cca-contents
  "MESSAGES (the core's canonical history) as Gemini contents for the round
  whose producer is SELF: user text and images, the model's own turns with
  the signatures it made, and every tool result of a step in one user turn."
  [messages facts self]
  (def contents @[])
  (def images (truthy? (facts "images")))
  (def part-ids (compat facts "function_part_id"))
  (def used @{})
  (def wire-ids @{})
  (def names @{})
  (each m messages
    (case (m "role")
      "assistant"
      (let [parts @[]]
        (var first-call true)
        (each b (or (m "content") [])
          (def same (= self (b "producer")))
          (case (b "type")
            "thinking"
            (unless (blank? (b "text"))
              (def sig (when (and same (signature? (b "thought_signature"))) (b "thought_signature")))
              (cond sig (array/push parts @{"thought" true "text" (b "text") "thoughtSignature" sig})
                    (compat facts "drop_unsigned_thinking") nil
                    (array/push parts @{"text" (demoted-thinking facts (b "text"))})))
            "text"
            (unless (blank? (b "text"))
              (def p @{"text" (b "text")})
              (when (and same (signature? (b "thought_signature"))) (put p "thoughtSignature" (b "thought_signature")))
              (array/push parts p))
            "tool_call"
            (let [id (or (b "id") "")
                  wire (wire-call-id id used)
                  sig (when (and same (signature? (b "signature"))) (b "signature"))
                  fallback (or (compat facts "skip_signature") (and first-call (compat facts "skip_signature_first_call")))
                  call @{"name" (b "name") "args" (or (b "input") @{})}]
              (put wire-ids id wire)
              (put names id (b "name"))
              (set first-call false)
              (when part-ids (put call "id" wire))
              (def p @{"functionCall" call})
              (when-let [s (or sig (when fallback skip-signature))] (put p "thoughtSignature" s))
              (array/push parts p))))
        (unless (empty? parts) (array/push contents @{"role" "model" "parts" parts})))
      "tool"
      (each b (or (m "content") [])
        (def id (or (b "id") ""))
        (def r @{"name" (or (names id) (b "name") "") "response" @{"output" (or (b "text") "")}})
        (when part-ids (put r "id" (or (wire-ids id) (wire-call-id id used))))
        (def part @{"functionResponse" r})
        (def prev (last contents))
        # every function response of a step rides one user turn
        (if (and prev (= "user" (prev "role")) (some |(get $ "functionResponse") (prev "parts")))
          (array/push (prev "parts") part)
          (array/push contents @{"role" "user" "parts" @[part]})))
      # user
      (let [parts @[]]
        (var omitted false)
        (each b (or (m "content") [])
          (case (b "type")
            "text" (unless (blank? (b "text")) (array/push parts @{"text" (b "text")}))
            "image" (if images
                      (array/push parts @{"inlineData" @{"mimeType" (if (= (b "media_type") "image/*") "image/jpeg" (b "media_type"))
                                                         "data" (b "data")}})
                      (set omitted true))))
        (when omitted (array/push parts @{"text" non-vision-placeholder}))
        (unless (empty? parts) (array/push contents @{"role" "user" "parts" parts})))))
  contents)

# -------------------------------------------------------------- the stream

(defn planning-leak-prefix?
  "Whether TEXT opens the way a leaked planning object does: {\"thought\": ..."
  [text]
  (def trimmed (trim-start text))
  (when (and (not (empty? trimmed)) (= (trimmed 0) (chr "{")))
    (def after (trim-start (string/slice trimmed 1)))
    (cond (empty? after) (<= (length trimmed) 100)
          (not= (after 0) (chr "\"")) false
          (let [q (string/find "\"" after 1)]
            (if (nil? q)
              (and (string/has-prefix? (string/slice after 1) "thought") (<= (length trimmed) 100))
              (and (= "thought" (string/slice after 1 q))
                   (let [after-key (trim-start (string/slice after (inc q)))]
                     (if (empty? after-key) (<= (length trimmed) 100) (= (after-key 0) (chr ":"))))))))))

(defn- leading-json-object [text quote-aware]
  (def trimmed (trim-start text))
  (when (and (not (empty? trimmed)) (= (trimmed 0) (chr "{")))
    (var depth 0)
    (var in-string false)
    (var escaped false)
    (var out nil)
    (for i 0 (length trimmed)
      (unless out
        (def c (trimmed i))
        (cond (and quote-aware in-string)
              (cond escaped (set escaped false)
                    (= c (chr "\\")) (set escaped true)
                    (= c (chr "\"")) (set in-string false))
              (and quote-aware (= c (chr "\""))) (set in-string true)
              (= c (chr "{")) (++ depth)
              (= c (chr "}")) (do (-- depth)
                                (when (zero? depth)
                                  (set out [(string/slice trimmed 0 (inc i)) (string/slice trimmed (inc i))]))))))
    out))

(defn- leak-signature? [text tool-names]
  (truthy? (or (string/find "\"thought\"" text)
               (some |(string/find (string "\"" $ "\"") text) tool-names)
               (string/find "\"_i\"" text) (string/find "\"paths\"" text) (string/find "\"command\"" text)
               (and (string/find "\"path\"" text) (string/find "\"content\"" text)))))

(defn- leak-object? [parsed tool-names]
  (and (dictionary? parsed)
       (truthy? (or (string? (parsed "thought"))
                    (let [c (parsed "call")] (and (string? c) (index-of c tool-names)))
                    (not (nil? (parsed "_i"))) (not (nil? (parsed "paths"))) (not (nil? (parsed "command")))
                    (and (not (nil? (parsed "path"))) (not (nil? (parsed "content"))))))))

(defn consume-planning
  "[KIND VISIBLE] of the buffered TEXT: :incomplete while it may still
  become a leak, :leak when its leading object was one (VISIBLE what follows
  it), :plain when it is text (VISIBLE all of it)."
  [text tool-names &opt final]
  (if (not (planning-leak-prefix? text))
    [:plain text]
    (let [found (or (leading-json-object text true) (leading-json-object text false))]
      (if (nil? found)
        (cond (not final) [:incomplete nil]
              (leak-signature? (string/trim text) tool-names) [:leak ""]
              [:plain text])
        (let [[js rest] found
              parsed (try (json/decode js) ([_] :unparsed))]
          (cond (= parsed :unparsed) (if (leak-signature? js tool-names) [:leak rest] [:plain text])
                (leak-object? parsed tool-names) [:leak rest]
                [:plain text]))))))

(defn ready-parts
  "Ready CANDIDATE's parts for the Gemini fold: planning text a Flash model
  leaked held back and stripped, and the signature each block carries noted
  on ROUND."
  [candidate round]
  (def leaks (compat (round :facts) "flash_leak"))
  (def names (or (round :tool-names) []))
  (each part (or (get-in candidate ["content" "parts"]) [])
    (when (dictionary? part)
      (def text (part "text"))
      (var sig (let [s (part "thoughtSignature")] (unless (blank? s) s)))
      (def call (part "functionCall"))
      (cond
        (and (string? text) (not (empty? text)) (= true (part "thought")))
        (do (put round :block :thinking)
          (when sig (put round :thinking-signature sig)))
        (and (string? text) (not (empty? text)))
        (do
          (cond (round :buffering)
                (do (put round :buffer (string (round :buffer) text))
                  (put part "text" "")
                  (when sig (put round :buffered-signature sig)))
                (and leaks (string/has-prefix? "{" (trim-start text)))
                (do (put round :buffering true)
                  (put round :buffer text)
                  (put round :buffered-signature sig)
                  (put part "text" "")))
          (when (round :buffering)
            (def [kind visible] (consume-planning (round :buffer) names))
            (unless (= kind :incomplete)
              (put part "text" visible)
              (set sig (round :buffered-signature))
              (put round :buffering false)
              (put round :buffer "")
              (put round :buffered-signature nil)))
          (unless (empty? (part "text"))
            (put round :block :text)
            (when sig (put round :text-signature sig))))
        (and (= text "") sig (not call))
        (case (round :block)
          :thinking (put round :thinking-signature sig)
          :text (put round :text-signature sig)))
      (when call
        # a call ends the block, and what was held back with it
        (put round :block nil)
        (put round :buffering false)
        (put round :buffer ""))))
  (when (and (candidate "finishReason") (round :buffering))
    (def [_ visible] (consume-planning (round :buffer) names true))
    (put round :buffering false)
    (put round :buffer "")
    (unless (empty? (or visible ""))
      (def content (or (candidate "content") (put candidate "content" @{"role" "model"})))
      (def content (candidate "content"))
      (put content "parts" @[;(or (content "parts") []) @{"text" visible}])
      (put round :block :text)
      (when-let [s (round :buffered-signature)] (put round :text-signature s)))))

(defn ready-usage
  "RESPONSE's usage with the prompt count it omits filled in, and the cached
  count clamped to it."
  [response]
  (when-let [u (response "usageMetadata")]
    (def candidates (or (u "candidatesTokenCount") 0))
    (def thoughts (or (u "thoughtsTokenCount") 0))
    (def total (or (u "totalTokenCount") 0))
    (def prompt (let [p (u "promptTokenCount")] (if (and (number? p) (pos? p)) p (max 0 (- total candidates thoughts)))))
    (put u "promptTokenCount" prompt)
    (when-let [c (u "cachedContentTokenCount")] (put u "cachedContentTokenCount" (min c prompt)))))

(defn ready-frame
  "One Cloud Code Assist event FRAME as the Gemini chunk the fold takes, or
  nil for an event without one; an in-band error or a blocked prompt fails."
  [frame round]
  (when-let [err (frame "error")]
    (def code (when (dictionary? err) (err "code")))
    (error {:provider-error (string "Cloud Code Assist stream error: "
                                    (or (when (dictionary? err) (or (err "message") (err "status"))) "unknown error"))
            :status (when (and (number? code) (>= code 400)) code)
            :retryable (and (number? code) (provider/retryable-status? code))}))
  (when-let [response (frame "response")]
    (when (dictionary? response)
      (when-let [rid (response "responseId")] (put round :response-id rid))
      (def candidates (or (response "candidates") []))
      (def blocked (get-in response ["promptFeedback" "blockReason"]))
      (when (and (empty? candidates) blocked)
        (error {:provider-error (string "Request blocked by Google (" blocked ")"
                                        (if-let [m (get-in response ["promptFeedback" "blockReasonMessage"])] (string ": " m) ""))
                :status 400 :retryable false}))
      # the first candidate is the answer, as omp reads it
      (unless (empty? candidates)
        (def c (candidates 0))
        (put response "candidates" @[c])
        (when (dictionary? c)
          (ready-parts c round)
          (when (c "finishReason") (put round :finished true))))
      (ready-usage response)
      response)))
