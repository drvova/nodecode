# wire.janet -- the Cascade exchanges: GetUserJwt, AssignModel,
# GetChatMessage, GetCliModelConfigs; the devin-agent dialect.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-devin in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE): ai/src/providers/devin.ts
# (the auth exchange, the router assignment, the chat request, the stream
# fold, the Connect trailer's error, the HTTP error's detail),
# catalog/src/wire/devin-proto.ts, catalog/src/discovery/devin.ts
# (fetchDevinModels), ai/src/utils/deterministic-id.ts and a compact form of
# ai/src/utils/schema/normalize.ts's Google normalizer.
#
# A round is up to three calls to the Cascade host, Connect over HTTP/1.1:
#
#   GetUserJwt       unary, application/proto: the Metadata carries the
#                    session token (devin-session-token$ in front; on a 401
#                    the bare key is tried once); the answer is the user JWT
#                    and, for some accounts, a chat host of their own
#   AssignModel      unary, only for a router model (`adaptive'): the router
#                    names the concrete uid and an assignment JWT
#   GetChatMessage   server streaming, application/connect+proto: one gzipped
#                    request frame; the answer is frames of
#                    GetChatMessageResponse deltas and an end-of-stream frame
#                    whose JSON may carry an error
#
# The organism's history reaches Cascade as ChatMessagePrompts: user turns
# as USER, the assistant's as SYSTEM (its text, its thinking and signature
# when this model made them, its tool calls), each tool result as TOOL.
# Message ids are derived from the conversation and the position, as omp
# derives them.
#
# Which model wrote an assistant message rides the message itself: the fold
# adds an opaque block of this dialect, {"model" "message_id" "signature"},
# which every other dialect passes by, and the thinking block carries no
# signature, so no other wire is sent Cascade's. A round of the model that
# wrote it replays its thinking, signature and Cascade's own message id;
# any other model's thinking is demoted to text ahead of the answer.

(def paths
  {:chat "/exa.api_server_pb.ApiServerService/GetChatMessage"
   :assign "/exa.api_server_pb.ApiServerService/AssignModel"
   :auth "/exa.auth_pb.AuthService/GetUserJwt"
   :models "/exa.api_server_pb.ApiServerService/GetCliModelConfigs"})

(def stop-patterns "Every chat request's stop patterns (DEVIN_DEFAULT_STOP_PATTERNS)."
  ["<|user|>" "<|bot|>" "<|context_request|>" "<|endoftext|>" "<|end_of_turn|>"])

(def large-history-bytes
  "The history size past which an opaque invalid_argument trailer before any
  output is read as a context overflow (LARGE_HISTORY_RECOVERY_BYTES)."
  (* 512 1024))

(def timeouts "Seconds: one unary call, one discovery call." @{:unary 30 :discovery 5})

(def stream-headers
  "The streaming chat request's headers, as omp sends them."
  {"content-type" "application/connect+proto"
   "connect-protocol-version" "1"
   "connect-content-encoding" "gzip"
   "accept-encoding" "identity"
   "user-agent" "connect-go/1.18.1 (go1.26.3)"
   "connect-accept-encoding" "gzip"})

(def unary-headers
  "A unary Connect call's headers."
  {"content-type" "application/proto" "connect-protocol-version" "1" "accept" "*/*"})

# ------------------------------------------------------- small helpers

(def deterministic-uuid "The leading 128 bits of SEED's SHA-256 in the 8-4-4-4-12 layout." util/seeded-uuid)

(defn seed "PARTS joined by NUL, the way omp seeds a message id." [& parts]
  (string/join (map string parts) "\0"))

(defn- ok-status? [s] (and (number? s) (<= 200 s 299)))

(defn- fail-round [text &named status retryable transport]
  (error @{:provider-error text :status status
           :retryable (if (nil? retryable) (truthy? (and status (provider/retryable-status? status))) retryable)
           :transport transport}))

# ------------------------------------------------------------- errors

(defn- c1-control? [text]
  # control characters, the C1 range included (U+0080..U+009F, \xC2\x80-\x9F)
  (var bad false)
  (for i 0 (length text)
    (def c (text i))
    (when (or (< c 32) (= c 127) (and (= c 0xc2) (< (inc i) (length text)) (<= 0x80 (text (inc i)) 0x9f)))
      (set bad true)))
  bad)

(defn error-detail
  "The human sentence an error body carries, or nil: never proxy HTML, never
  binary protobuf, never control characters (devinErrorDetail)."
  [body content-type]
  (def text (string (or body "")))
  (when (and (util/utf8? text) (not (string/find "text/html" (string/ascii-lower (or content-type "")))))
    (def trimmed (string/trim text))
    (def parsed (try (json/decode trimmed) ([_] nil)))
    (def said (or (when (dictionary? parsed)
                    (or (let [e (parsed "error")] (when (dictionary? e) (let [m (e "message")] (when (string? m) m))))
                        (let [e (parsed "error")] (when (string? e) e))
                        (let [m (parsed "message")] (when (string? m) m))))
                  trimmed))
    (def normalized (string/trim (string/join (util/words (peg/replace-all '(some :s) " " said)) " ")))
    (def lower (string/ascii-lower normalized))
    (when (and (not (empty? normalized))
               (not (peg/match '(* (any :s) (+ (* "<!doctype" (some :s) "html" (+ -1 (not (range "az" "09" "__")))) (* "<html" (+ -1 (not (range "az" "09" "__")))))) lower))
               (not (c1-control? normalized)))
      (util/truncate normalized 4096))))

(defn http-error
  "The provider error an HTTP refusal of OPERATION is (createDevinHttpError)."
  [operation status body content-type]
  (def detail (error-detail body content-type))
  @{:provider-error (string "Devin " operation " error " status (if detail (string ": " detail) ""))
    :status status :retryable (truthy? (and (number? status) (provider/retryable-status? status)))})

(def connect-statuses
  "The HTTP status the Connect protocol pairs with each error code."
  {"canceled" 499 "unknown" 500 "invalid_argument" 400 "deadline_exceeded" 504
   "not_found" 404 "already_exists" 409 "permission_denied" 403
   "resource_exhausted" 429 "failed_precondition" 400 "aborted" 409
   "out_of_range" 400 "unimplemented" 501 "internal" 500 "unavailable" 503
   "data_loss" 500 "unauthenticated" 401})

(defn- clip-evidence [text] (if (> (length text) 2000) (string (string/slice text 0 2000) "…") text))

(defn trailer-details "The trailer's error details as one line, or nil (summarizeTrailerDetails)." [details]
  (var summary "")
  (var done false)
  (each entry (if (indexed? details) details [])
    (when (and (not done) (dictionary? entry))
      (def type (let [v (entry "type")] (when (and (string? v) (not (empty? v))) v)))
      (def value (let [v (entry "value")] (when (and (string? v) (not (empty? v))) v)))
      (def debug (when (not= nil (entry "debug"))
                   (let [d (entry "debug")] (if (string? d) d (try (json/encode d) ([_] nil))))))
      (def evidence (or debug value))
      (def part (cond (and type evidence) (string (clip-evidence type) ": " (clip-evidence evidence))
                      type (clip-evidence type)
                      evidence (clip-evidence evidence)))
      (when part
        (def next (if (empty? summary) part (string summary "; " part)))
        (if (> (length next) 2000)
          (do (set summary (clip-evidence next)) (set done true))
          (set summary next)))))
  (unless (empty? summary) summary))

(defn trailer-error
  "The error an end-of-stream trailer TEXT carries, as {:code :message
  :formatted :detail :raw}, or nil (readConnectTrailerError)."
  [text]
  (def text (string/trim (string (or text ""))))
  (def parsed (unless (empty? text) (try (json/decode text) ([_] nil))))
  (def err (when (dictionary? parsed) (let [e (parsed "error")] (when (dictionary? e) e))))
  (when err
    (def code (let [c (err "code")] (if (string? c) c "")))
    (def message (let [m (err "message")] (if (string? m) m "")))
    (unless (and (empty? code) (empty? message))
      (def detail (trailer-details (err "details")))
      @{:code code :message message :detail detail :raw (clip-evidence text)
        :formatted (string "Devin stream error" (if (empty? code) "" (string " " code)) ": " message
                           (if detail (string " [details: " detail "]") ""))})))

# ----------------------------------------------------------- one unary call

(defn unary
  "{:body :status :content-type} of one unary Connect call to BASE+PATH; a
  refusal answers its status and body; a transport failure raises."
  [base path body &opt seconds]
  (def url (string base path))
  (def seconds (or seconds (timeouts :unary)))
  (def r (try (http/request {:method "POST" :url url :headers unary-headers :body (string body) :timeout seconds})
           ([e] (if (= e registry/cancel-signal) (error e)
                  (fail-round (string url (if (or (= e "deadline expired") (= e :cancel))
                                            (string " did not answer within " seconds " s")
                                            (string " could not be reached: " (util/truncate (string e) 200))))
                              :retryable true :transport true)))))
  {:body (or (r :body) "") :status (r :status) :content-type (get-in r [:headers "content-type"])})

(defn unary-message
  "BYTES decoded by DECODER, bare or gzipped (decodeDevinUnaryMessage); nil
  when neither decodes."
  [decoder bytes]
  (or (try (decoder bytes) ([_] nil))
      (try (decoder (pb/gunzip bytes)) ([_] nil))))

# ---------------------------------------------------------------- GetUserJwt

(defn user-jwt
  "[USER-JWT CHAT-BASE WIRE-KEY] for the session TOKEN at BASE
  (fetchDevinAuthMetadata): the session-token form first, the bare key once
  on a 401; CHAT-BASE the account's own host when the answer names one."
  [token base]
  (def session (session-token token))
  (var wire-key session)
  (var r (unary base (paths :auth) (encode-metadata-request (cli-metadata token))))
  (when (and (= 401 (r :status)) (not (empty? token)) (not= token session))
    (set wire-key token)
    (set r (unary base (paths :auth) (encode-metadata-request (wire-metadata token)))))
  (unless (ok-status? (r :status)) (error (http-error "auth" (r :status) (r :body) (r :content-type))))
  (def [jwt url] (or (unary-message decode-user-jwt-response (r :body)) []))
  (when (util/blank? jwt) (fail-round "Devin auth error: GetUserJwt returned an empty user JWT"))
  (def url (string/trim (or url "")))
  [jwt (if (empty? url) base (string/trimr url "/")) wire-key])

# ---------------------------------------- the history as ChatMessagePrompts

(defn- text-of [blocks]
  (string/join (seq [b :in (or blocks []) :when (= "text" (b "type"))] (or (b "text") "")) ""))

(defn- thinking-of [blocks]
  (string/join (seq [b :in (or blocks []) :when (= "thinking" (b "type"))] (or (b "text") "")) ""))

(defn- images-of [blocks]
  (seq [b :in (or blocks []) :when (and (= "image" (b "type")) (b "data"))]
    (encode-image (b "data") (b "media_type"))))

(defn user-prompt
  "A user MESSAGE as a USER prompt with its images (buildUserPrompt)."
  [message message-id]
  (encode-chat-prompt :message-id message-id :source chat-source-user
                      :prompt-text (text-of (message "content")) :images (images-of (message "content"))))

(defn authorship
  "The block a devin-agent round left on its assistant MESSAGE: {\"model\"
  \"message_id\" \"signature\"}, or nil."
  [message]
  (when-let [b (find |(and (= "opaque" ($ "type")) (= dialect ($ "dialect"))) (or (message "content") []))]
    (b "item")))

(defn assistant-prompt
  "An assistant MESSAGE as a SYSTEM prompt, or nil when it carries nothing:
  its thinking and signature replay only to the model that made them;
  another model's thinking is demoted to text ahead of the answer."
  [message index cascade-id model-id]
  (def author (authorship message))
  (def native (and author (= (author "model") model-id)))
  (def blocks (message "content"))
  (def thinking0 (thinking-of blocks))
  (def text (text-of blocks))
  (def prompt-text (if (and (not native) (not (empty? (string/trim thinking0 " \t\n"))))
                (string thinking0 "\n" text)
                text))
  (def thinking (if native thinking0 ""))
  (def signature (or (when native (author "signature")) ""))
  (def calls (seq [b :in (or blocks []) :when (= "tool_call" (b "type"))]
               (encode-tool-call (or (b "id") "") (b "name") (json/encode (or (b "input") @{})))))
  (unless (and (empty? prompt-text) (empty? thinking) (empty? signature) (empty? calls))
    (def own-id (when native (author "message_id")))
    (encode-chat-prompt
      :message-id (if (util/blank? own-id) (string "bot-" (deterministic-uuid (seed cascade-id index "assistant"))) own-id)
      :source chat-source-system :prompt-text prompt-text :thinking thinking :signature signature
      :tool-calls calls)))

(defn tool-prompts
  "A tool MESSAGE's results, each a TOOL prompt; a failed tool's marked so."
  [message index cascade-id]
  (seq [b :in (or (message "content") []) :when (= "tool_result" (b "type"))]
    (def call-id (or (b "id") ""))
    (encode-chat-prompt :message-id (deterministic-uuid (seed cascade-id index "tool" call-id))
                        :source chat-source-tool :tool-call-id call-id
                        :tool-result-is-error (truthy? (b "is_error"))
                        :prompt-text (or (b "text") "") :images (images-of (b "content")))))

(defn chat-prompts
  "MESSAGES, the round's history, as encoded ChatMessagePrompts
  (buildChatMessagePrompts). A system message is omp's developer message: a
  USER prompt."
  [messages cascade-id model-id]
  (def out @[])
  (eachp [i m] messages
    (case (m "role")
      "user" (array/push out (user-prompt m (deterministic-uuid (seed cascade-id i "user"))))
      "system" (array/push out (user-prompt m (deterministic-uuid (seed cascade-id i "developer"))))
      "assistant" (when-let [p (assistant-prompt m i cascade-id model-id)] (array/push out p))
      "tool" (array/concat out (tool-prompts m i cascade-id))))
  out)

(defn active-tail
  "How many prompts at the end of MESSAGES are the turn's own input."
  [messages]
  (def n (length messages))
  (def role-at |(get-in messages [$ "role"]))
  (case (when (pos? n) (role-at (dec n)))
    "user" 1
    "system" (do (var k 1) (var i (- n 2))
               (while (and (>= i 0) (index-of (role-at i) ["user" "system"])) (++ k) (-- i))
               k)
    0))

# ----------------------------------------------------------- tool schemas
# A compact form of normalizeSchemaForGoogle, for the Gemini backend Devin
# routes some models to: it refuses a JSON Schema type array as an opaque
# invalid_argument.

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

(defn google-schema
  "SCHEMA as Google's JSON-Schema field takes it: references resolved, a type
  list its one non-null type (null making it nullable), constants and enums
  as strings, unsupported keywords dropped with their constraints said in
  the description, every object naming its properties."
  [schema &opt root depth]
  (def root (or root schema))
  (def depth (or depth 0))
  (cond
    (= schema true) @{}
    (not (dictionary? schema)) schema
    (> depth 32) @{"type" "object" "properties" @{}}
    (do
      (def node (table ;(kvs schema)))
      (when-let [target (schema-reference root (let [r (node "$ref")] (when (string? r) r)))]
        (put node "$ref" nil)
        (when (dictionary? target) (eachp [k v] target (when (nil? (node k)) (put node k v)))))
      (def type (node "type"))
      (when (indexed? type)
        (def kinds (filter |(not= "null" $) type))
        (put node "type" (or (first kinds) "string"))
        (when (index-of "null" type) (put node "nullable" true)))
      (when (not= nil (node "const"))
        (def c (node "const"))
        (put node "const" nil)
        (when (string? c) (put node "enum" @[c])))
      (when (indexed? (node "enum"))
        (def strings (filter string? (node "enum")))
        (put node "enum" (unless (empty? strings) (array ;strings))))
      (when (and (node "enum") (nil? (node "type"))) (put node "type" "string"))
      (def spilled @[])
      (each k unsupported-schema-fields
        (when (not= nil (node k))
          (when (index-of k liftable-fields) (array/push spilled [k (node k)]))
          (put node k nil)))
      (unless (empty? spilled)
        (def said (string "{" (string/join (map (fn [[k v]] (string k ": " (json/encode v))) spilled) ", ") "}"))
        (def existing (let [d (node "description")] (when (and (string? d) (not (empty? d))) d)))
        (put node "description" (if existing (string existing "\n\n" said) said)))
      (when (dictionary? (node "properties"))
        (put node "properties" (tabseq [[k v] :pairs (node "properties")] k (google-schema v root (inc depth)))))
      (def items (node "items"))
      (cond (dictionary? items) (put node "items" (google-schema items root (inc depth)))
            (indexed? items) (put node "items" (if (empty? items) @{} (google-schema (items 0) root (inc depth)))))
      (each k ["anyOf" "oneOf" "allOf"]
        (when (indexed? (node k))
          (put node k (map |(google-schema $ root (inc depth)) (node k)))))
      (when (= "object" (node "type"))
        (unless (dictionary? (node "properties")) (put node "properties" @{}))
        (when (indexed? (node "required"))
          (def named (filter |(not= nil (get (node "properties") $)) (node "required")))
          (put node "required" (unless (empty? named) (array ;named)))))
      node)))

(defn gemini?
  "Whether the round lands on Devin's Gemini backend."
  [model-id uid]
  (truthy? (or (string/find "gemini" (string/ascii-lower (or model-id "")))
               (string/find "gemini" (string/ascii-lower (or uid "")))
               (string/has-prefix? "MODEL_GOOGLE_GEMINI_" (or uid "")))))

(defn tool-definitions
  "TOOLS ({name description input_schema}) as encoded ChatToolDefinitions;
  GOOGLE normalizes each schema for the Gemini backend first."
  [tools google]
  (seq [x :in (or tools [])]
    (def schema (or (x "input_schema") @{"type" "object"}))
    (encode-tool-definition (x "name") (or (x "description") "")
                            (json/encode (if google (google-schema schema) schema)))))

# ------------------------------------------------------------- AssignModel

(defn router-prompt "The newest user turn alone, with no message id." [messages]
  (when-let [m (last (filter |(index-of ($ "role") ["user" "system"]) messages))]
    (user-prompt m "")))

(defn assign-model
  "[ASSIGNMENT-JWT MODEL-UID] the router ROUTER-UID resolves to for this
  cascade (assignDevinModel); a failed assignment fails the round."
  [base wire-key router-uid cascade-id messages]
  (def r (unary base (paths :assign)
                (encode-assign-model-request :metadata (wire-metadata wire-key) :router-uid router-uid
                                             :cascade-id cascade-id :prompt-text (router-prompt messages))))
  (unless (ok-status? (r :status)) (error (http-error "AssignModel" (r :status) (r :body) (r :content-type))))
  (def [jwt uid] (or (unary-message decode-assign-model-response (r :body)) []))
  (when (or (util/blank? jwt) (util/blank? uid))
    (fail-round "Devin AssignModel error: response carried no assignment JWT and model uid"))
  [jwt uid])

# ------------------------------------------------------- GetChatMessage

(defn cascade-id
  "The Cascade thread a round belongs to: derived from the session, so
  every round of a session shares it, else a fresh one."
  [session]
  (if session (deterministic-uuid (seed "nodecode-devin" session)) (signin/uuid)))

(defn chat-request
  "The round's GetChatMessageRequest (buildDevinChatRequest). REDACT leaves
  the key and the JWT out, the form a round keeps."
  [{:system system :messages messages :tools tools :t t :spec spec :model-id model-id :uid uid
    :wire-key wire-key :jwt jwt :cascade-id cascade :assignment-jwt assignment :execution-id execution
    :redact redact :prompts prompts}]
  (def ctl (provider/controls))
  (def temperature (or (ctl :temperature) 0.4))
  (encode-chat-request
    :metadata (if redact (wire-metadata "" "") (wire-metadata wire-key jwt))
    :prompt-text system
    :prompts prompts
    :chat-model-uid uid
    :request-type request-type-cascade
    :configuration (encode-completion-configuration
                     :max-tokens (or (try (provider/output-cap t system messages tools) ([_] nil))
                                     (spec :output) 64000)
                     :max-newlines 200
                     :temperature temperature :first-temperature temperature
                     :top-k 50 :top-p (or (ctl :top-p) 1)
                     :stop-patterns stop-patterns :fim-eot-threshold 1)
    :tools (tool-definitions tools (gemini? model-id uid))
    :disable-parallel-tool-calls (not (spec :parallel))
    :tool-choice (encode-tool-choice "auto")
    :system-cache-options (encode-cache-options cache-control-ephemeral)
    :cascade-id cascade
    :planner-mode planner-mode-default
    :execution-id execution
    :model-assignment-jwt assignment))

(defn history-bytes "The bytes a request carrying PROMPTS but their last TAIL encodes to." [prompts tail]
  (length (encode-chat-request :prompts (array/slice prompts 0 (max 0 (- (length prompts) tail))))))

(defn trailer-failure
  "The provider error an end-of-stream TRAILER is. An opaque invalid_argument
  before any output over a history past large-history-bytes is said as a
  context overflow, so the turn's eviction runs."
  [trailer output? prompts tail]
  (def code (string/ascii-lower (trailer :code)))
  (def overflow (and (not output?) (= code "invalid_argument")
                     (string/find "internal error" (string/ascii-lower (trailer :message)))
                     (>= (history-bytes prompts tail) large-history-bytes)))
  (def status (connect-statuses code))
  @{:provider-error (string (trailer :formatted) (if overflow " (a large history: treated as a context overflow)" ""))
    :status status
    :retryable (truthy? (and status (provider/retryable-status? status)))})

# ------------------------------------------------------ GetCliModelConfigs

(defn refusal-code
  "The machine-readable reason a refusal's BODY names, or nil."
  [body]
  (def d (try (json/decode (string body)) ([_] nil)))
  (when (dictionary? d)
    (def c (or (let [e (d "error")] (when (dictionary? e) (or (e "code") (e "type"))))
               (d "code")))
    (when (and (string? c) (not (empty? c)) (not (string/find " " c))) c)))

(defn fetch-configs
  "[SPECS REASON]: the configs GetCliModelConfigs answers the identity
  METADATA at BASE; a refusal as `HTTP <status> <code>'."
  [base metadata]
  (def r (try (unary base (paths :models) (encode-metadata-request metadata) (timeouts :discovery))
           ([e] (if (and (dictionary? e) (e :provider-error)) {:failure (e :provider-error)} (error e)))))
  (cond (r :failure) [nil (r :failure)]
        (not (number? (r :status))) [nil "no answer"]
        (not (ok-status? (r :status)))
        [nil (string "HTTP " (r :status) (if-let [c (refusal-code (r :body))] (string " " c) ""))]
        (if-let [configs (unary-message decode-model-configs-response (r :body))]
          [(normalize-configs configs) nil]
          [nil "the model configs did not decode"])))

(defn- seed-only? [specs]
  (and specs (not (empty? specs)) (all |(index-of ($ :id) ["swe-1-6" "swe-1-6-fast"]) specs)))

(defn fetch-models
  "[SPECS REASON] for KEY at BASE (fetchDevinModels): the native chisel
  identity first; when it answers nothing but the seeds, the legacy
  Windsurf identity, the longer roster kept."
  [key base]
  (def [native reason] (fetch-configs base (discovery-metadata key)))
  (def native (unless (empty? (or native [])) native))
  (if (and native (not (seed-only? native)))
    [native nil]
    (let [[legacy0 legacy-reason] (fetch-configs base (legacy-metadata key))
          legacy (unless (empty? (or legacy0 [])) legacy0)
          models (if (and legacy (or (nil? native) (> (length legacy) (length native)))) legacy native)]
      (if models [models nil]
        [nil (or reason legacy-reason "Devin returned an empty model catalog")]))))

(defn discover
  "Ask the account's roster for KEY at BASE and keep it: [SPECS REASON]."
  [key base]
  (put roster :tried true)
  (def [specs reason] (fetch-models key base))
  (when specs
    (put roster :specs specs)
    (when-let [f (roster :on-change)] (f)))
  [specs reason])

(defn- discover-quietly [token base]
  (try (discover token base) ([e] (when (= e registry/cancel-signal) (error e)) nil)))

(defn send-round
  "The dialect's :send: one Cascade round for REQ (its :devin carries the
  round's system, messages and tools), its frames handed to ON-EVENT as
  decoded GetChatMessageResponses. => {:status :headers}."
  [req t on-event session]
  # one turn of the event loop first: stream-once's watchdog starts, so a
  # round refused before any I/O leaves it a fiber to cancel, not a new one
  (ev/sleep 0)
  (def round (req :devin))
  (def token (t "key"))
  (def model-id (t "model"))
  (def base (string/trimr (or (get-in t ["spec" "base_url"]) (endpoints :base)) "/"))
  (when (or (util/blank? token) (= token "public"))
    (fail-round (string "Devin is not signed in: /" id " signs in, or set DEVIN_API_KEY")
                :status 401 :retryable false))
  # a model the seeds do not name is looked up in the account's roster first
  (unless (or (model-spec model-id) (roster :tried)) (discover-quietly token base))
  (def spec (or (model-spec model-id) @{:id model-id}))
  (def messages (round :messages))
  (def cascade (cascade-id (or session (t "session"))))
  (def [jwt chat-base wire-key] (user-jwt token base))
  (def [assignment assigned]
    (if (spec :router) (assign-model chat-base wire-key (or (spec :wire-id) model-id) cascade messages) [nil nil]))
  (def uid (or assigned (wire-uid spec model-id (t "effort"))))
  (def prompts (chat-prompts messages cascade model-id))
  (def args @{:system (round :system) :messages messages :tools (round :tools) :t t :spec spec
              :model-id model-id :uid uid :cascade-id cascade :assignment-jwt assignment
              :execution-id (signin/uuid) :prompts prompts})
  (def kept (chat-request (merge args {:redact true})))
  (def request (chat-request (merge args {:wire-key wire-key :jwt jwt})))
  # the request a round keeps carries neither the key nor the JWT
  (put req :body (string kept))
  (def url (string chat-base (paths :chat)))
  (on-event {:devin-model model-id})
  (def resp (try (http/open {:method "POST" :url url :headers stream-headers
                             :body (string (pb/frame (pb/gzip request) pb/compressed-flag)) :proxy (req :proxy)})
              ([e] (if (= e registry/cancel-signal) (error e)
                     (fail-round (string url " could not be reached: " (util/truncate (string e) 200))
                                 :retryable true :transport true)))))
  (defer ((resp :close))
    (unless (ok-status? (resp :status))
      (def body @"")
      (try (while (def piece ((resp :next))) (buffer/push body piece)) ([_] nil))
      (error (http-error "API" (resp :status) (string body) (get-in resp [:headers "content-type"]))))
    (def reader (pb/frame-reader))
    (var output false)
    (var ended false)
    (defn incomplete [detail] (fail-round detail :retryable true))
    (defn next-piece []
      (try ((resp :next))
        ([e] (if (= e registry/cancel-signal) (error e) (incomplete (string "the stream was cut: " e))))))
    (var piece (next-piece))
    (while (and (not ended) piece)
      (each [flags payload0] (try ((reader :feed) piece)
                               ([e] (if (pb/failure? e) (incomplete (e :proto-error)) (error e))))
        (unless ended
          (def payload (if (pos? (band flags pb/compressed-flag))
                         (try (pb/gunzip payload0) ([e] (incomplete (if (pb/failure? e) (e :proto-error) (string e)))))
                         payload0))
          (if (pos? (band flags pb/end-stream-flag))
            (do (set ended true)
              (when-let [trailer (trailer-error payload)]
                (error (trailer-failure trailer output prompts (active-tail messages)))))
            (let [r (try (decode-chat-response payload)
                      ([e] (incomplete (string "a GetChatMessageResponse did not decode: "
                                               (if (pb/failure? e) (e :proto-error) e)))))]
              (when (or (not (empty? (r :delta-text))) (not (empty? (r :delta-thinking))) (not (empty? (r :tool-calls))))
                (set output true))
              (on-event r)))))
      (unless ended (set piece (next-piece))))
    # a clean end without the end-of-stream frame ends the round only when a
    # frame said why it stopped (the folder's); an end inside a frame is a cut
    (unless (or ended (zero? ((reader :pending))))
      (incomplete "the stream ended inside a frame"))
    (when ended (on-event {:devin-ended true}))
    {:status (resp :status) :headers (resp :headers)}))

(defn request-of
  "The dialect's :request: the chat address and headers, and the round's
  parts for send-round (the body is made there, once the JWT is known)."
  [system messages tools t]
  (def base (string/trimr (or (get-in t ["spec" "base_url"]) (endpoints :base)) "/"))
  @{:url (string base (paths :chat)) :headers stream-headers :body ""
    :devin {:system system :messages messages :tools tools}})

(defn folder
  "The dialect's :folder: the frames send-round hands it, folded into one
  assistant message as omp's stream walk folds them."
  [on-delta]
  (def text @"")
  (def thinking @"")
  (var thinking-seen false)
  (var signature nil)
  (var message-id nil)
  (var model nil)
  (var active nil)
  (def calls @[])   # @{:id :index :name :args}, in order of opening
  (var stop 0)
  (var ended false)
  (var usage nil)
  (def credits @{})
  (defn fold-call [call]
    (def cid (if (empty? (call :id)) active (call :id)))
    (when cid
      (var entry (find |(= cid ($ :id)) calls))
      (unless entry
        (set entry @{:id cid :index (length calls) :name (call :name) :args ""})
        (array/push calls entry)
        (on-delta {"kind" "tool_call" "index" (inc (entry :index)) "name" (call :name) "id" cid}))
      (unless (empty? (call :name)) (put entry :name (call :name)))
      (set active cid)
      (def delta (call :arguments))
      (unless (empty? delta)
        (def previous (entry :args))
        (def accumulated (if (string/has-prefix? previous delta) delta (string previous delta)))
        (def fragment (string/slice accumulated (length previous)))
        (put entry :args accumulated)
        (unless (empty? fragment)
          (on-delta {"kind" "tool_input" "index" (inc (entry :index)) "text" fragment})))))
  {:on-event
   (fn [r]
     (cond
       (r :devin-model) (set model (r :devin-model))
       (r :devin-ended) (set ended true)
       (do
         (when (and (not (empty? (r :message-id))) (nil? message-id)) (set message-id (r :message-id)))
         (def th (r :delta-thinking))
         (unless (empty? th)
           (set thinking-seen true)
           (buffer/push thinking th)
           (on-delta {"kind" "thinking" "index" 0 "text" th})
           # only a frame that thinks says the signature, the last one standing
           (unless (empty? (r :delta-signature)) (set signature (r :delta-signature))))
         (def tx (r :delta-text))
         (unless (empty? tx)
           (buffer/push text tx)
           (on-delta {"kind" "text" "index" 0 "text" tx}))
         (each c (r :tool-calls) (fold-call c))
         (unless (zero? (r :stop-reason)) (set stop (r :stop-reason)))
         (when-let [u (r :usage)] (set usage u))
         (each k [:credit-cost :committed-credit-cost :committed-acu-cost]
           (when (and (number? (r k)) (not (zero? (r k)))) (put credits k (r k)))))))
   :result
   (fn []
     (def content @[])
     (when thinking-seen (array/push content @{"type" "thinking" "text" (string thinking)}))
     (unless (empty? text) (array/push content @{"type" "text" "text" (string text)}))
     (each c calls
       # a call whose arguments never arrived is a call with none
       (def args (string/trim (c :args)))
       (array/push content @{"type" "tool_call" "id" (c :id) "name" (or (c :name) "")
                             "input" (if (empty? args) @{}
                                       (let [v (try (json/decode args) ([_] nil))] (if (dictionary? v) v @{})))}))
     (when (and model (or signature message-id))
       (array/push content @{"type" "opaque" "dialect" dialect
                             "item" @{"model" model "message_id" (or message-id "") "signature" (or signature "")}}))
     (def u (or usage @{}))
     (def out-usage @{"input_tokens" (or (u :input) 0) "output_tokens" (or (u :output) 0)
                      "cache_read" (or (u :cache-read) 0) "cache_write" (or (u :cache-write) 0)})
     (eachp [k v] credits (put out-usage (string/replace-all "-" "_" (string k)) v))
     {"content" content
      # none when nothing said the round was over: the stream was cut
      "stop_reason" (cond (and (zero? stop) (not ended)) nil
                          (not (empty? calls)) "tool_calls"
                          (= stop stop-reason-max-tokens) "length"
                          "stop")
      "usage" out-usage})})

