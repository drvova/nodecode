# wire.janet -- each Factory wire's body, as the Factory CLI sends it.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-factory-droid in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's factory-droid provider (see NOTICE):
# the four request encoders, the Gemini wire, each route's reasoning
# dialect, thinking style and betas, the schema shape Factory's Gemini
# takes, and anthropic.ts's shouldStripThinkingHistory.
#
# Each function takes the decoded body the core's dialect built for the
# round and the round's facts (cell.janet's round-facts) and sets it the way
# the CLI sends it: the identity line ahead of the system prompt, the
# model's own output ceiling, and each route's way of asking for reasoning.

(def identity-line "The line every Factory system prompt opens with."
  "You are Droid, an AI software engineering agent built by Factory.")

(defn- prefix? [prefixes model] (truthy? (some |(string/has-prefix? $ model) prefixes)))

(defn output-limit
  "ROW's output ceiling in REGION: the regional one where the registry names it."
  [row region]
  (def global (row "output"))
  (def regional (when (= region "eu") (get-in row ["limits_eu" "output"])))
  (if (and global regional) (min global regional) (or regional global)))

# ------------------------------------------------------- chat completions

(defn completions-dialect
  "[MODE HISTORY]: how MODEL served by UPSTREAM asks for reasoning on the
  chat wire (none, effort, forced-on, opt-in) and the reasoning_history it
  names (nil for none)."
  [model upstream]
  (if (not (or (prefix? ["glm-" "kimi-" "deepseek-" "nemotron-"] model)
               (index-of model ["inkling" "mistral-medium-3.5" "qwen3.8-max" "minimax-m3"])))
    ["effort" nil]
    (do
      (var mode "none")
      (var history nil)
      (cond (= upstream "fireworks") (do (set mode "effort") (set history "preserved"))
            (index-of upstream ["baseten" "databricks"]) (set mode "effort"))
      (when (and (= model "minimax-m3") (= upstream "fireworks")) (set history nil))
      (when (and (= model "nemotron-3-ultra") (= upstream "baseten")) (set mode "opt-in"))
      (when (string/has-prefix? "deepseek-" model)
        (cond (= upstream "baseten") (set mode "forced-on")
              (= upstream "fireworks") (set history "interleaved")))
      (when (and (= upstream "mistral")
                 (or (string/has-prefix? "glm-" model) (= model "mistral-medium-3.5")))
        (set mode "effort")
        (set history nil))
      [mode history])))

(defn chat-body
  "BODY, a chat completions request, as the CLI sends it."
  [body facts]
  (def effort (facts :effort))
  (def row (facts :row))
  (put body "messages" @[@{"role" "system" "content" identity-line} ;(or (body "messages") [])])
  # the dialect owns every reasoning field; the CLI sends no cache key here
  (put body "reasoning_effort" nil)
  (put body "prompt_cache_key" nil)
  (when row (put body "max_tokens" (output-limit row (facts :region))))
  (put body "temperature" (or (facts :temperature) 1))
  (def [mode history] (completions-dialect (facts :model) (facts :upstream)))
  (case mode
    "effort" (put body "reasoning_effort" (or effort "none"))
    # the route cannot turn thinking off: off is its lowest rung
    "forced-on" (put body "reasoning_effort" (or effort "low"))
    "opt-in" (put body "chat_template_args" @{"enable_thinking" (truthy? effort)}))
  (when (and effort history) (put body "reasoning_history" history))
  body)

# -------------------------------------------------------------- Responses

(defn responses-body
  "BODY, a Responses request, as the CLI sends it: GPT models with the
  OpenAI SDK's defaults, Grok models with xAI's dialect."
  [body facts]
  (def model (facts :model))
  (def gpt (string/has-prefix? "gpt-" model))
  (def grok (string/has-prefix? "grok-" model))
  (def upstream (facts :upstream))
  (def session (facts :session))
  (def effort (facts :effort))
  (def tools (body "tools"))
  (put body "instructions" (string identity-line "\n\n" (or (body "instructions") "")))
  (put body "temperature" nil)
  (put body "reasoning" nil)
  (put body "include" nil)
  (cond effort
        (do (put body "reasoning" (if grok @{"effort" effort} @{"effort" effort "summary" "auto"}))
          (put body "include" @["reasoning.encrypted_content"]))
        # the two upstreams whose off is the none rung rather than silence
        (index-of upstream ["bedrock_openai" "snowflake"])
        (put body "reasoning" @{"effort" "none"}))
  (when (and (indexed? tools) (not (empty? tools)))
    # OpenAI reads an absent strict as strict; the CLI declares none
    (put body "tools" (map |(merge $ {"strict" false}) tools))
    (put body "parallel_tool_calls" true)
    (if gpt
      (unless (body "tool_choice") (put body "tool_choice" "auto"))
      (put body "tool_choice" nil)))
  (put body "prompt_cache_key" session)
  (when gpt
    (when (and (= upstream "openai") (not= model "gpt-5.2"))
      (put body "prompt_cache_retention" "24h"))
    (put body "text" @{"verbosity" "low"})
    (unless (= model "gpt-5.2") (put body "safety_identifier" session))
    (when (string/has-suffix? "-fast" model) (put body "service_tier" "priority"))
    (put body "max_output_tokens" nil))
  (when (and grok (facts :row))
    (put body "max_output_tokens" (output-limit (facts :row) (facts :region))))
  body)

# --------------------------------------------------------------- Messages

(def budgets "The token budget each rung buys a budget-thinking model."
  {"low" 4096 "medium" 12288 "high" 24576})

(def always-thinking "The models whose thinking stays on, adaptive, when a turn asks for it off."
  ["claude-fable-5.1" "claude-opus-5-5" "claude-opus-5-5-fast" "claude-sonnet-5-5"])

(def fast-tiers "The fast tiers: distinct SKUs served with speed fast."
  ["claude-opus-5-5-fast" "claude-opus-5-fast" "claude-opus-4-8-fast"])

(defn thinking-style
  "How MODEL thinks on Factory's Messages route, or nil."
  [model]
  (cond (index-of model ["claude-opus-4-6" "claude-sonnet-4-6"]) "adaptive"
        (index-of model ["claude-sonnet-4-5-20250929" "claude-haiku-4-5-20251001"]) "budget-interleaved"
        (index-of model ["claude-opus-4-5-20251101" "minimax-m2.7"]) "budget-effort"
        (or (string/has-prefix? "claude-" model) (index-of model ["atlas-07-21" "aster-07-15"]))
        "adaptive-summarized"))

(defn- thinking-block? [b] (and (dictionary? b) (index-of (b "type") ["thinking" "redacted_thinking"])))

(defn- real-user? [m]
  (and (= "user" (m "role"))
       (let [c (m "content")]
         (or (string? c) (truthy? (some |(not= "tool_result" (get $ "type")) (or c [])))))))

(defn- opens-with-thinking? [m]
  (def c (m "content"))
  (and (indexed? c) (not (empty? c)) (thinking-block? (c 0))))

(defn strip-thinking?
  "Whether MESSAGES has stopped being thinking-led: an assistant turn exists
  and none opens with thinking, or the turn right after the last user turn
  is an assistant one that does not."
  [messages]
  (def assistants (filter |(and (= "assistant" ($ "role")) (indexed? ($ "content")) (not (empty? ($ "content"))))
                          messages))
  (def last-user (last (seq [[i m] :pairs messages :when (real-user? m)] i)))
  (def next (when last-user (get messages (inc last-user))))
  (truthy? (or (and (not (empty? assistants)) (not (some opens-with-thinking? assistants)))
               (and next (= "assistant" (next "role")) (indexed? (next "content")) (not (empty? (next "content")))
                    (not (opens-with-thinking? next))))))

(defn without-thinking
  "MESSAGES with every thinking block taken out of the assistant turns; a
  turn that held nothing else keeps its blocks."
  [messages]
  (map (fn [m]
         (def c (m "content"))
         (if (and (indexed? c) (= "assistant" (m "role")) (some thinking-block? c) (not (all thinking-block? c)))
           (merge m {"content" (filter |(not (thinking-block? $)) c)})
           m))
       messages))

(defn messages-body
  "BODY, a Messages request, as the CLI sends it. => the betas it carries,
  BETAS (the core's) among them."
  [body betas facts]
  (def model (facts :model))
  (def style (thinking-style model))
  (def effort (facts :effort))
  (def upstream (facts :upstream))
  (def tools (body "tools"))
  (def betas (array ;betas))
  (defn beta [b] (unless (index-of b betas) (array/push betas b)))
  (def system (body "system"))
  (put body "system" @[@{"type" "text" "text" identity-line}
                       ;(cond (string? system) [@{"type" "text" "text" system}] (indexed? system) system [])])
  (when (facts :row) (put body "max_tokens" (output-limit (facts :row) (facts :region))))
  (when style
    (put body "thinking" nil)
    (put body "output_config" nil)
    (def adaptive (index-of style ["adaptive" "adaptive-summarized"]))
    (def budget (when effort (get budgets effort 1024)))
    (cond (and effort adaptive)
          (do (put body "thinking" (if (= style "adaptive-summarized")
                                     @{"type" "adaptive" "display" "summarized"}
                                     @{"type" "adaptive"}))
            (put body "output_config" @{"effort" effort}))
          effort
          (do (put body "thinking" @{"type" "enabled" "budget_tokens" budget})
            (when (= style "budget-effort")
              (put body "output_config" @{"effort" (if (index-of effort ["xhigh" "max"]) "high" effort)})))
          (index-of model always-thinking)
          (put body "thinking" @{"type" "adaptive" "display" "summarized"})
          (= upstream "snowflake")
          (put body "thinking" @{"type" "disabled"}))
    # budget thinking on a history no longer thinking-led: no thinking
    # field, and the history replays without its thinking blocks
    (def stripped (and effort (not adaptive) (strip-thinking? (or (body "messages") []))))
    (when stripped
      (put body "thinking" nil)
      (put body "messages" (without-thinking (body "messages"))))
    (when (and (= style "budget-interleaved") effort (not stripped))
      (beta "interleaved-thinking-2025-05-14"))
    (when (index-of (get-in body ["thinking" "type"]) ["adaptive" "enabled"])
      (put body "temperature" nil)
      (put body "top_p" nil))
    (when (and (get-in body ["output_config" "effort"])
               (or (index-of upstream ["bedrock_anthropic" "vertex_anthropic"])
                   (= model "claude-opus-4-5-20251101")))
      (beta "effort-2025-11-24")))
  (when (and (indexed? tools) (not (empty? tools)))
    (when (index-of upstream ["anthropic" "vertex_anthropic" "bedrock_anthropic"])
      (beta "fine-grained-tool-streaming-2025-05-14"))
    (when (index-of upstream ["anthropic" "vertex_anthropic"])
      (put body "tools" (map |(merge $ {"eager_input_streaming" true}) tools))))
  (when (index-of model fast-tiers)
    (put body "speed" "fast")
    (beta "fast-mode-2026-02-01"))
  betas)

# ----------------------------------------------------------------- Gemini

(def skip-signature "What an unsigned function call in the newest turn carries."
  "skip_thought_signature_validator")

(def medium-level-models "The Gemini models that have a MEDIUM thinking level."
  ["gemini-3.1-pro-preview" "gemini-3.7-flash" "gemini-3.8-flash"])

(defn thinking-level [model effort]
  (cond (index-of effort ["low" "minimal"]) "LOW"
        (= effort "medium") (if (index-of model medium-level-models) "MEDIUM" "HIGH")
        "HIGH"))

(defn wire-tool-name
  "NAME as the CLI sends a tool name: [a-zA-Z0-9_-] only, and past 64
  characters cut there with an _ and eight hex digits of its SHA-256."
  [name]
  (def clean (string/join (map |(if (or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (= $ 95) (= $ 45))
                                  (string/from-bytes $) "_")
                               (string/bytes (string name)))))
  (if (<= (length clean) 64)
    clean
    (string (string/slice clean 0 64) "_" (string/slice (util/sha256-hex clean) 0 8))))

(def schema-keys "The schema keywords Factory's Gemini takes as they are."
  ["type" "title" "description" "required" "format" "minimum" "maximum" "minLength" "maxLength"
   "pattern" "minItems" "maxItems" "default" "example"])

(defn- present? [k node] (not (nil? (get node k))))
(defn- stringified [v] (if (string? v) v (json/encode v)))
(defn- null-type? [node]
  (def t (node "type"))
  (or (= t "null") (and (indexed? t) (truthy? (index-of "null" t)))))
(defn- dedupe [xs]
  (def seen @{})
  (def out @[])
  (each x xs (unless (seen x) (put seen x true) (array/push out x)))
  out)

(defn merge-schemas
  "LEFT and RIGHT as one schema; REQUIRED :union for a conjunction,
  :intersection for alternatives."
  [left right required]
  (def merged (table ;(kvs left)))
  (eachp [k v] right
    (cond (= k "properties")
          (let [props (table ;(kvs (or (merged "properties") {})))]
            (when (dictionary? v)
              (eachp [n s] v
                (def mine (props n))
                (put props n (if (and (dictionary? mine) (dictionary? s)) (merge-schemas mine s required) s))))
            (put merged "properties" props))
          (= k "required") nil
          (and (= k "enum") (indexed? (left "enum")) (indexed? v))
          (put merged "enum" (dedupe [;(left "enum") ;v]))
          (not (present? k merged)) (put merged k v)))
  (def lr (or (when (indexed? (left "required")) (left "required")) []))
  (def rr (or (when (indexed? (right "required")) (right "required")) []))
  (if (= required :union)
    (when (or (indexed? (left "required")) (indexed? (right "required")))
      (put merged "required" (dedupe [;lr ;rr])))
    (let [shared (dedupe (filter |(index-of $ rr) lr))]
      (put merged "required" (unless (empty? shared) shared))))
  merged)

(defn gemini-schema
  "NODE, a JSON Schema, projected onto the shape Factory's Gemini takes."
  [node]
  (when (dictionary? node)
    (var out @{})
    (each k schema-keys (when (present? k node) (put out k (node k))))
    (when (present? "const" node) (put out "enum" @[(stringified (node "const"))]))
    (when (indexed? (node "enum")) (put out "enum" (map stringified (node "enum"))))
    (when (dictionary? (node "properties"))
      (put out "properties" (tabseq [[n s] :pairs (node "properties") :let [g (gemini-schema s)] :when g] n g)))
    (when-let [items (gemini-schema (when (dictionary? (node "items")) (node "items")))]
      (put out "items" items))
    (when-let [union (let [u (or (node "anyOf") (node "oneOf"))] (when (indexed? u) u))]
      (def branches (filter identity (map gemini-schema union)))
      (def solid (filter |(not (null-type? $)) branches))
      (var collapsed nil)
      (each b solid
        (set collapsed (if collapsed (merge-schemas collapsed b :intersection) (table ;(kvs b)))))
      (when collapsed
        (put collapsed "nullable" (< (length solid) (length branches)))
        (set out (merge-schemas out collapsed :union))))
    (each b (or (when (indexed? (node "allOf")) (node "allOf")) [])
      (when-let [c (gemini-schema b)] (set out (merge-schemas out c :union))))
    (def t (out "type"))
    (when (indexed? t)
      (def types (filter string? t))
      (def solid (filter |(not= "null" $) types))
      (when (index-of "null" types) (put out "nullable" true))
      (put out "type" (or (first solid) (first types))))
    (unless (present? "type" out)
      (cond (dictionary? (out "properties")) (put out "type" "object")
            (present? "items" out) (put out "type" "array")
            (present? "enum" out) (put out "type" "string")))
    out))

(defn- function-response? [p] (and (dictionary? p) (dictionary? (p "functionResponse"))))

(defn- tool-results? [content]
  (def parts (content "parts"))
  (and (= "user" (content "role")) (indexed? parts) (not (empty? parts)) (all function-response? parts)))

(defn- factory-part [part]
  (cond
    (dictionary? (part "functionCall"))
    (merge part {"functionCall" (merge (part "functionCall") {"name" (wire-tool-name (or (get-in part ["functionCall" "name"]) ""))})})
    (function-response? part)
    (let [r (part "functionResponse")
          text (let [c (get-in r ["response" "content"])] (if (string? c) c ""))]
      @{"functionResponse" @{"name" (wire-tool-name (or (r "name") ""))
                             "response" @{"result" (if (empty? text) "Tool execution succeeded." text)}}})
    part))

(defn factory-contents
  "CONTENTS, the core's GenAI history, as the CLI sends it: consecutive tool
  results in one user turn, empty model turns dropped, and every unsigned
  call from the newest user turn on carrying the signature-skip sentinel."
  [contents]
  (def out @[])
  (each c contents
    (def parts (map factory-part (or (c "parts") [])))
    (cond (and (tool-results? c) (not (empty? out)) (tool-results? (last out)))
          (put (last out) "parts" @[;((last out) "parts") ;parts])
          (and (= "model" (c "role")) (empty? parts)) nil
          (array/push out (merge c {"parts" parts}))))
  (def newest (or (last (seq [[i c] :pairs out
                              :when (and (= "user" (c "role")) (not (all function-response? (or (c "parts") []))))]
                          i))
                  0))
  (for i newest (length out)
    (def c (out i))
    (when (= "model" (c "role"))
      (each p (c "parts")
        (when (and (dictionary? (p "functionCall")) (util/blank? (p "thoughtSignature")))
          (put p "thoughtSignature" skip-signature)))))
  out)

(defn gemini-body
  "BODY, a GenAI request, as the CLI sends it to Factory's /generate.
  => [BODY NAMES], NAMES each tool's wire name back to its own."
  [body facts]
  (def model (facts :model))
  (def effort (facts :effort))
  (def names @{})
  (def system (get-in body ["systemInstruction" "parts" 0 "text"]))
  (put body "model" model)
  (put body "systemInstruction" @{"parts" @[@{"text" (if (util/blank? system) identity-line (string identity-line "\n" system))}]})
  (put body "generationConfig"
       @{"temperature" (or (facts :temperature) 1) "topP" 0.95 "topK" 64
         "thinkingConfig" (if effort
                            @{"includeThoughts" true "thinkingLevel" (thinking-level model effort)}
                            @{"includeThoughts" false})})
  (put body "contents" (factory-contents (or (body "contents") [])))
  (put body "toolConfig" nil)
  (when-let [tools (body "tools")]
    (put body "tools"
         (map (fn [group]
                @{"functionDeclarations"
                  (map (fn [d]
                         (def name (or (d "name") ""))
                         (def wire (wire-tool-name name))
                         (put names wire name)
                         (def out @{"name" wire
                                    "parameters" (or (gemini-schema (or (d "parametersJsonSchema") (d "parameters")))
                                                     @{"type" "object"})})
                         (when (string? (d "description")) (put out "description" (d "description")))
                         out)
                       (or (group "functionDeclarations") []))})
              tools)))
  [body names])
