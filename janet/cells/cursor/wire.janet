# wire.janet -- a Cursor run: the request from the conversation, the
# transport, the stream folded into the round's message.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), its wire.lisp, itself ported from oh-my-pi (see NOTICE):
# ai/src/providers/cursor.ts -- buildGrpcRequestForWireMode,
# buildCursorConversationState, buildConversationTurns,
# buildRootPromptMessagesJson and their helpers (the request);
# createHttp1RunTransport (RunSSE and BidiAppend, the HTTP/1.1 transport);
# streamCursorWithWireMode, handleServerMessage and processInteractionUpdate
# (the stream); buildMcpToolDefinitions and buildCursorRequestContextRules
# (what the service is told it may call); and a compact form of
# sanitizeSchemaForCursor.
#
# A run, over HTTP/1.1, is two kinds of call against one request id:
#
#   POST /agent.v1.AgentService/RunSSE         body: one Connect frame of
#        the BidiRequestId; answer: the run's AgentServerMessages, each a
#        Connect frame, then the end-of-stream trailer
#   POST /aiserver.v1.BidiService/BidiAppend   one per client message, in
#        sequence: the run request first, then every answer to the server's
#        asks and a heartbeat every five seconds
#
# The appends ride a fiber of their own while the round reads the stream,
# since the service answers RunSSE only as the appends arrive.
#
# The request carries the whole conversation each time: the system prompt
# and the history as JSON blobs (root_prompt_messages_json, which the model
# reads) and as turn structures (which the service keeps), each referenced
# by its SHA-256 and served from this process's blob store when the service
# asks for it over the key-value channel. A checkpoint the service sent
# lends the next request the state that is not history (todos, file states,
# summaries) while the system prompt is unchanged.
#
# The cell registers the dialect cursor-agent with a :send of its own
# (provider/register-dialect): stream-once hands it the request, and the
# events it feeds the folder are its own -- {:kind :reset} (the folder puts
# its fold on the event, so the transport can read what the stream said)
# and {:kind :frame :payload BYTES}, one AgentServerMessage each.

# ------------------------------------------- conversations this process keeps
# Per conversation: the last checkpoint (its field list) and the blob store
# its blob ids point into, evicted together, at most 128 of them. An evicted
# conversation rebuilds from the history like the first request after a
# restart.

(def conversations-limit 128)
(def conversations "Conversation id -> @{:state :blobs}." @{})
(def conversation-order "Conversation ids, most recently used first." @[])

(defn conversation "The conversation kept under CID, made the first time, and now the most recent." [cid]
  (when-let [i (index-of cid conversation-order)] (array/remove conversation-order i))
  (array/insert conversation-order 0 cid)
  (while (> (length conversation-order) conversations-limit)
    (put conversations (array/pop conversation-order) nil))
  (unless (conversations cid) (put conversations cid @{:state nil :blobs @{}}))
  (conversations cid))

(defn forget-conversation "Drop what is kept of conversation CID." [cid]
  (put conversations cid nil)
  (when-let [i (index-of cid conversation-order)] (array/remove conversation-order i)))

# A conversation the service poisoned (a bare resource_exhausted with no
# output) is given a new wire id: the next attempt rebuilds it fresh from the
# history. One rotation per failure streak; a rotated id that completed a
# turn may rotate again.

(def rotated "Base conversation id -> the wire id it was rotated to." @{})
(def rotated-good "Rotated ids that completed a turn." @{})
(def rotated-fresh "Rotated ids not yet used: they rebuild from the history alone." @{})

(defn forget-conversations "Drop every kept conversation and rotation." []
  (each t [conversations rotated rotated-good rotated-fresh] (table/clear t))
  (array/clear conversation-order))

(defn rotate "Give BASE a new wire id after the service poisoned CONVERSATION-ID." [base conversation-id]
  (def current (rotated base))
  (when (or (nil? current) (rotated-good current))
    (def fresh (uuid))
    (when current (put rotated-good current nil))
    (put rotated base fresh)
    (put rotated-fresh fresh true)
    (forget-conversation conversation-id)))

# --------------------------------------------- the conversation, as omp's messages
# The canonical messages (provider.janet) become entries:
#   @{:role "user" :items [[:text T] [:image MIME BASE64] ...]}
#   @{:role "assistant" :text T :thinking R :calls [[ID NAME INPUT] ...]}
#   @{:role "tool" :id ID :text T :name NAME}    one per tool result

(defn obj
  "A JSON object of KVS in their order (json/encode follows it); a nil
  value leaves its key out."
  [& kvs]
  (def t @{})
  (def order @[])
  (each [k v] (partition 2 kvs)
    (unless (nil? v) (put t k v) (array/push order k)))
  (table/setproto t @{:json/order order}))

(defn- block-items [content]
  (cond
    (string? content) [[:text content]]
    (indexed? content)
    (seq [b :in content
          :when (dictionary? b)
          :when (index-of (b "type") ["text" "image"])]
      (if (= "image" (b "type"))
        [:image (or (b "media_type") "image/png") (or (b "data") "")]
        [:text (or (b "text") "")]))
    []))

(defn- blocks-of [content kind]
  (if (indexed? content) (filter |(and (dictionary? $) (= kind ($ "type"))) content) []))

(defn history
  "MESSAGES, the canonical conversation, as the entries the request is
  built from."
  [messages]
  (def out @[])
  (each m (or messages [])
    (def content (m "content"))
    (case (m "role")
      "assistant"
      (array/push out @{:role "assistant"
                        :text (if (string? content) content
                                (string/join (map |(or ($ "text") "") (blocks-of content "text"))))
                        :thinking (string/join (map |(or ($ "text") "") (blocks-of content "thinking")))
                        :calls (seq [b :in (blocks-of content "tool_call")]
                                 [(or (b "id") "") (or (b "name") "")
                                  (if (dictionary? (b "input")) (b "input") @{})])})
      "tool"
      (each b (blocks-of content "tool_result")
        (array/push out @{:role "tool" :id (or (b "id") "") :text (or (b "text") "") :name (b "name")}))
      # user, and the developer and system roles that ride as user turns
      (array/push out @{:role "user" :items (block-items content)})))
  out)

(defn items-text "The text of ITEMS joined by newlines; an image as `[MIME image]' when IMAGES." [items &opt images]
  (string/join (seq [it :in items :when (or (= :text (it 0)) images)]
                 (if (= :text (it 0)) (it 1) (string "[" (it 1) " image]")))
               "\n"))

(defn user-text "extractUserMessageText: the text, trimmed." [items] (string/trim (items-text items)))

(defn content-key "cursorUserContentKey: the SHA-256 of a part list." [items]
  (sha256-hex (string ;(seq [it :in items] (if (= :text (it 0)) (string "text" (it 1)) (string "image" (it 1) (it 2)))))))

(defn prompt-content "buildCursorRootPromptContent: the user content as the JSON prompt parts." [items]
  (seq [it :in items
        :let [text (when (= :text (it 0)) (string/trim (it 1)))]
        :when (or (not= :text (it 0)) (not (empty? text)))]
    (if (= :text (it 0))
      (obj "type" "text" "text" text)
      (obj "type" "image" "image" (string "data:" (it 1) ";base64," (it 2)) "mediaType" (it 1)))))

(defn normalize-call-id "A tool-call id within Cursor's charset (normalizeToolCallId)." [cid]
  (def clean (peg/replace-all '(if-not (+ (range "az" "AZ" "09") (set "_-")) 1) "_" (or cid "")))
  (string (if (> (length clean) 64) (string/slice clean 0 64) clean)))

(defn object-pairs "OBJECT's members as [[KEY VALUE] ...], in its own order or sorted." [object]
  (def order (when (table? object) (get object :json/order)))
  (def ks (sort (filter |(not (nil? (get object $))) (keys object))))
  (def ks (if order (let [rank (tabseq [[i k] :pairs order] k i)] (sort-by |(get rank $ math/inf) ks)) ks))
  (map |[$ (get object $)] ks))

# Which Cursor model wrote a round. omp keeps the provider and model on every
# assistant message; the canonical message carries neither, and a field the
# cell added would ride every other dialect's replay of the history. So the
# cell keeps it here, in this process: the round's digest (its text, its
# thinking, its call ids, which the stored message replays unchanged) -> the
# model. A round this process did not write, or wrote before a restart, has
# no known writer.

(def round-models "A round's digest -> the Cursor model that wrote it." @{})
(def round-models-limit "The most rounds whose writer is kept; past it the table starts over." 4096)

(defn round-key "The digest an assistant ENTRY is known by: what it replays." [entry]
  (sha256-hex (string (entry :text) "\0" (entry :thinking) "\0" (string/join (map |($ 0) (entry :calls)) ","))))

(defn note-round-model "Remember that MODEL-ID wrote the round ENTRY." [entry model-id]
  (when (>= (length round-models) round-models-limit) (table/clear round-models))
  (put round-models (round-key entry) model-id))

(defn round-model "The Cursor model that wrote the round ENTRY, when this process knows it." [entry]
  (round-models (round-key entry)))

(defn replay-thinking? "canReplayCursorThinking: only a Kimi K3 round's own thinking replays, to the same model." [entry target]
  (and target (k3? target) (= target (round-model entry))))

(defn- tool-history
  "[RESULTS PAIRED]: the tool results of the first END ENTRIES by call id,
  and the ids of the calls the assistant made there."
  [entries end]
  (def results @{})
  (def paired @{})
  (for i 0 (min end (length entries))
    (def e (entries i))
    (case (e :role)
      "tool" (put results (e :id) e)
      "assistant" (each c (e :calls) (put paired (c 0) true))))
  [results paired])

(defn- call-name [entries cid]
  (or (some (fn [e] (when (= "assistant" (e :role)) (some |(when (= cid ($ 0)) ($ 1)) (e :calls)))) entries) ""))

(defn- orphan-result-text "A tool result with no call before it, as text." [e]
  (string "[Tool Result]\n" (if (empty? (e :text)) "(empty result)" (e :text))))

(defn- check-k3-history
  "Refuse to continue a Kimi K3 conversation another Cursor model wrote
  (assertCursorKimiK3HistoryReplayable). A round whose writer this process
  does not know cannot be told apart, and is let through."
  [entries end target]
  (when (and target (k3? target))
    (for i 0 (min end (length entries))
      (def e (entries i))
      (when (= "assistant" (e :role))
        (def model (round-model e))
        (when (and model (not= model target))
          (error (provider-failure nil (string "Cursor " target " cannot continue history from a different model ("
                                               id "/" model "); start a new session.") false)))))))

(defn- json-blob "OBJECT's compact JSON kept in BLOBS: its blob id." [blobs object]
  (store-blob blobs (json/encode object)))

(defn system-blobs
  "buildCursorSystemPromptJsons: the system prompt as one system message
  blob, a stock greeting when there is none."
  [blobs system]
  [(json-blob blobs (obj "role" "system"
                         "content" (if (util/blank? system) "You are a helpful assistant." system)))])

(defn root-prompt-blobs
  "buildRootPromptMessagesJson: the first END ENTRIES as the prompt's JSON
  blobs behind SYSTEM-IDS, each tool result where the history has it."
  [entries blobs system-ids end target]
  (check-k3-history entries end target)
  (def [results paired] (tool-history entries end))
  (def out (array ;system-ids))
  (def emitted @{})
  (defn push-json [o] (array/push out (json-blob blobs o)))
  (for i 0 (min end (length entries))
    (def e (entries i))
    (case (e :role)
      "user" (let [content (prompt-content (e :items))]
               (unless (empty? content) (push-json (obj "role" "user" "content" content))))
      "assistant"
      (let [parts @[]]
        # one model round: the thinking it may replay, its text, its calls
        (when (and (not (empty? (e :thinking))) (replay-thinking? e target))
          (array/push parts (obj "type" "reasoning" "text" (e :thinking)
                                 "providerOptions" (obj "cursor" (obj "modelName" (round-model e))))))
        (unless (empty? (e :text)) (array/push parts (obj "type" "text" "text" (e :text))))
        (each [cid name input] (e :calls)
          (array/push parts (obj "type" "tool-call" "toolCallId" (normalize-call-id cid) "toolName" name "args" input)))
        (unless (empty? parts) (push-json (obj "role" "assistant" "content" parts))))
      "tool"
      (let [cid (e :id)]
        (cond (emitted cid) nil
              (not (paired cid))
              (push-json (obj "role" "assistant" "content" [(obj "type" "text" "text" (orphan-result-text e))]))
              (let [r (or (results cid) e)]
                (push-json (obj "role" "tool" "id" (normalize-call-id cid)
                                "content" [(obj "type" "tool-result"
                                                "toolName" (let [n (call-name entries cid)] (if (empty? n) (or (r :name) "") n))
                                                "toolCallId" (normalize-call-id cid)
                                                "result" (r :text))]))
                (put emitted cid true))))))
  out)

(defn- user-images "ITEMS's images as [[MIME BYTES] ...]." [items]
  (seq [it :in items :when (= :image (it 0)) :let [b (unbase64 (it 2))] :when b] [(it 1) b]))

(defn turn-blobs
  "buildConversationTurns: each user message before ACTIVE (the index of the
  message the action carries, or nil) and what answered it, as turn blobs."
  [entries blobs active target]
  (def [results paired] (tool-history entries (or active (length entries))))
  (def turns @[])
  (var i 0)
  (def n (length entries))
  (var stop false)
  (while (and (not stop) (< i n))
    (def e (entries i))
    (cond
      (not= "user" (e :role)) (++ i)
      (= i active) (set stop true)
      (let [items (e :items) text (user-text items)]
        (if (and (empty? text) (empty? (user-images items)))
          (++ i)
          (let [user (store-blob blobs (user-message text
                                                     (deterministic-uuid (string "u:" (length turns) ":" (content-key items)))
                                                     (user-images items)))
                steps @[]]
            (++ i)
            (while (and (< i n) (not= "user" ((entries i) :role)))
              (def step (entries i))
              (case (step :role)
                "assistant"
                (do
                  (when (and (not (empty? (step :thinking))) (replay-thinking? step target))
                    (array/push steps (store-blob blobs (thinking-step (step :thinking)))))
                  (unless (empty? (step :text))
                    (array/push steps (store-blob blobs (assistant-step (step :text)))))
                  (each [cid name input] (step :calls)
                    (def r (results cid))
                    (array/push steps (store-blob blobs (tool-call-step (normalize-call-id cid) name (object-pairs input)
                                                                         (when r [(mcp-text-item (r :text))]))))))
                "tool"
                (unless (paired (step :id))
                  (array/push steps (store-blob blobs (assistant-step (orphan-result-text step))))))
              (++ i))
            (array/push turns (store-blob blobs (agent-turn user steps))))))))
  turns)

(defn conversation-state-for
  "buildCursorConversationState: the history rebuilt over the cached
  checkpoint's other fields while its system prompt is the same."
  [entries blobs system-ids history-end target cached]
  (def turns (turn-blobs entries blobs history-end target))
  (def root (root-prompt-blobs entries blobs system-ids (or history-end (length entries)) target))
  (def cached-root (pb-all cached 1))
  (def head (array/slice cached-root 0 (min (length system-ids) (length cached-root))))
  (def matching (and (= (length head) (length system-ids)) (deep= (tuple ;head) (tuple ;system-ids))))
  (conversation-state root turns (when matching cached)))

# ---------------------------------------------- the tools and the rules the service is told

(def native-tool-names
  "Tools Cursor drives natively over the exec channel, which advertising as
  MCP tools would offer twice."
  ["bash" "read" "write" "delete" "ls" "grep" "todo"])

(def schema-value-keys
  ["additionalProperties" "unevaluatedProperties" "unevaluatedItems" "items" "additionalItems"
   "contains" "propertyNames" "contentSchema" "if" "then" "else" "not" "anyOf" "oneOf" "allOf"
   "prefixItems"])

(def schema-map-keys ["properties" "patternProperties" "$defs" "definitions" "dependentSchemas"])

(defn- schema-ref [root ref depth]
  (when (< depth 32)
    (when-let [m (peg/match ~(* "#/" (<- (+ "$defs" "definitions")) "/" (<- (some 1)) -1) ref)]
      (get-in root [(m 0) (m 1)]))))

(defn dereference "VALUE with every local $ref inlined from ROOT (local refs)." [value root &opt depth]
  (def depth (or depth 0))
  (cond
    (dictionary? value)
    (if-let [target (and (string? (value "$ref")) (schema-ref root (value "$ref") depth))]
      (dereference target root (inc depth))
      (tabseq [[k v] :pairs value :unless (index-of k ["$defs" "definitions"])] k (dereference v root depth)))
    (indexed? value) (map |(dereference $ root depth) value)
    value))

(defn combiner? "Whether VALUE carries anyOf, oneOf or allOf in a schema position." [value &opt inside-map]
  (cond
    (indexed? value) (truthy? (some combiner? value))
    (dictionary? value)
    (truthy? (or (and (not inside-map) (some |(indexed? (value $)) ["anyOf" "oneOf" "allOf"]))
                 (some (fn [[k item]]
                         (cond inside-map (combiner? item)
                               (index-of k schema-map-keys) (combiner? item true)
                               (index-of k schema-value-keys) (combiner? item)))
                       (pairs value))))
    false))

(defn- object-schema? [schema]
  (and (dictionary? schema) (or (dictionary? (schema "properties")) (= "object" (schema "type")))))

(var project-schema nil)

(defn- fold-combiners
  "NODE with anyOf, oneOf and allOf folded out, only ever widening what it
  accepts: object branches merge their properties into the node (allOf
  their required lists, the others what every branch requires), any other
  combiner is dropped."
  [node]
  (each combiner ["anyOf" "oneOf" "allOf"]
    (def branches (node combiner))
    (when (indexed? branches)
      (put node combiner nil)
      (when (and (not (empty? branches)) (all object-schema? branches))
        (def properties (let [p (node "properties")] (if (table? p) p (table ;(kvs (or p {}))))))
        (def required (array ;(or (node "required") [])))
        (def branch-required (map |(array ;(or ($ "required") [])) branches))
        (each branch branches
          (eachp [name schema] (or (branch "properties") {})
            (unless (has-key? properties name) (put properties name (project-schema schema)))))
        (put node "type" "object")
        (put node "properties" properties)
        (def extra (if (= combiner "allOf")
                     (array/concat @[] ;branch-required)
                     (reduce (fn [a b] (filter |(index-of $ b) a)) (first branch-required) (slice branch-required 1))))
        (def merged (distinct [;required ;extra]))
        (put node "required" (unless (empty? merged) merged)))))
  node)

(set project-schema
     (fn project-schema [value &opt inside-map]
       (cond
         (indexed? value) (map project-schema value)
         (dictionary? value)
         (let [result @{}]
           (eachp [k item] value
             (unless (and (not inside-map) (= k "not") (combiner? item))
               (put result k (cond inside-map (project-schema item)
                                   (and (index-of k schema-map-keys) (dictionary? item)) (project-schema item true)
                                   (index-of k schema-value-keys) (project-schema item)
                                   item))))
           (if inside-map result (fold-combiners result)))
         value)))

(defn tool-definitions
  "buildMcpToolDefinitions: Nodecode's TOOLS ({name description
  input_schema}) as [[NAME McpToolDefinition] ...], the natively driven ones
  left out (write kept whenever any tool is advertised), schemas projected
  for a model that needs it."
  [tools model-id]
  (def all-tools (or tools []))
  (def advertised (filter |(not (index-of ($ "name") native-tool-names)) all-tools))
  (def write (find |(= "write" ($ "name")) all-tools))
  (unless (empty? advertised)
    (seq [t :in (if write [;advertised write] advertised)
          :let [raw (t "input_schema")
                schema (cond (not (dictionary? raw)) (obj "type" "object" "properties" @{} "required" @[])
                             (tool-schema-projection? model-id) (project-schema (dereference raw raw))
                             raw)]]
      [(t "name") (mcp-tool-definition (t "name") (or (t "description") "") schema)])))

(defn request-rules "buildCursorRequestContextRules: the system prompt as an always-applied rule." [system]
  (unless (util/blank? system) [(cursor-rule "/omp/system-prompt/0.mdc" system)]))

# -------------------------------------------------------------- the run request

(defn build-request
  "The run request of SYSTEM and ENTRIES for MODEL-ID routed to WIRE-ID
  (buildGrpcRequestForWireMode): the trailing user message as the action,
  the rest of the history as the conversation state. FRESH builds without
  the cached checkpoint (a rotated conversation).
  => @{:bytes :fallback :model-id}"
  [system entries model-id wire-id mode conversation-id conv &opt fresh]
  (def blobs (conv :blobs))
  (def n (length entries))
  (def last-entry (last entries))
  (def active (when (and last-entry (= "user" (last-entry :role))) (dec n)))
  (def items (if active (last-entry :items) []))
  (def text (if active (items-text items) ""))
  (def images (user-images items))
  (def system-ids (system-blobs blobs system))
  (def state (conversation-state-for entries blobs system-ids active model-id (unless fresh (conv :state))))
  (def action (conversation-action (when (and active (or (not (util/blank? text)) (not (empty? images))))
                                     (user-message text (uuid) images))))
  (def [base-id details-id parameters max-mode] (resolve-wire-model model-id wire-id mode))
  (def row (models-by-id model-id))
  @{:bytes (run-request state action
                        (model-details details-id model-id (or (get row "name") model-id) max-mode)
                        (requested-model base-id max-mode parameters)
                        conversation-id)
    :fallback (when (and (= mode :normalized) (not (empty? parameters)) (not= base-id wire-id)) wire-id)
    :model-id model-id})

# ------------------------------------------------------------- folding the stream

(defn make-fold
  "One attempt's state: what the round's message holds so far, the calls in
  flight, what the stream said. ON-DELTA hears text, thinking and calls."
  [on-delta]
  @{:on-delta on-delta
    :text @"" :reasoning @"" :reasoning-seen false :text-open false :reasoning-open false
    # envelope call id -> [KIND INDEX CALL-ID]: KIND :mcp or :resolved
    :open @{} :current nil
    # tool-call id -> its buffer index; buffer index -> @{:id :name :arguments}
    :emitted @{} :buffers @{} :partial @{} :next-index 0
    :last-kind nil :turn-ended false :step-latest false :progress false :token-delta false
    :checkpoint-terminal false :end-error nil
    :usage @{}
    :send (fn [_]) :tools [] :rules [] :directory "" :conversation @{:state nil :blobs @{}} :model-id nil})

(defn- say [fold d] ((fold :on-delta) d))

(defn- close-blocks "End the open text and thinking spans." [fold]
  (put fold :text-open false)
  (put fold :reasoning-open false))

(defn- emit-call
  "File the call ID of the tool NAME on the round's message: the turn loop
  runs it. ARGUMENTS, a JSON object or nil while they stream."
  [fold cid name arguments]
  (close-blocks fold)
  (def index (fold :next-index))
  (put fold :next-index (inc index))
  (put-in fold [:emitted cid] index)
  (put fold :last-kind :tool)
  (put-in fold [:buffers index] @{:id cid :name name :arguments (if arguments (json/encode arguments) "")})
  (say fold {"kind" "tool_call" "index" (inc index) "name" name "id" cid})
  index)

(defn- settle-arguments [fold index arguments]
  (when-let [b (get-in fold [:buffers index])] (put b :arguments (json/encode arguments))))

(defn- ws-end [s i]
  (var j i)
  (while (and (< j (length s)) (index-of (s j) [32 9 10 13])) (++ j))
  j)

(defn- value-end
  "The index after the JSON value TEXT holds at I, or nil when it is cut short."
  [s i]
  (def n (length s))
  (when (< i n)
    (def c (s i))
    (cond
      (= c 34) (do (var j (inc i)) (var out nil)
                 (while (and (nil? out) (< j n))
                   (case (s j) 92 (+= j 2) 34 (set out (inc j)) (++ j)))
                 out)
      (index-of c [123 91])
      (do (var depth 0) (var j i) (var out nil)
        (while (and (nil? out) (< j n))
          (def ch (s j))
          (cond (= ch 34) (set j (or (value-end s j) n))
                (index-of ch [123 91]) (do (++ depth) (++ j))
                (index-of ch [125 93]) (do (-- depth) (++ j) (when (zero? depth) (set out j)))
                (++ j)))
        out)
      (do (var j i)
        (while (and (< j n) (not (index-of (s j) [44 93 125 32 9 10 13]))) (++ j))
        (when (> j i) j)))))

(defn rewritten-snapshot?
  "Whether TEXT holds a whole JSON value with more after it (a snapshot
  appended to another, `{...}{...}'), as against a value cut short."
  [text]
  (def start (ws-end text 0))
  (def end (value-end text start))
  (truthy? (and end (< (ws-end text end) (length text)))))

(defn merge-arguments
  "mergeCursorMcpToolCallArgs: the completion frame's arguments over the
  streamed ones, unless it downgraded a structured value to a string."
  [streamed completion]
  (def merged (if (dictionary? streamed) (table ;(kvs streamed)) @{}))
  (when (dictionary? completion)
    (eachp [k v] completion
      (def old (merged k))
      (unless (and (string? v) (or (dictionary? old) (indexed? old)))
        (put merged k v))))
  merged)

(defn- retain [fold call-id kind &opt index]
  (def entry [kind index call-id])
  (unless (empty? call-id) (put-in fold [:open call-id] entry))
  (put fold :current entry))

(defn- resolve-open [fold call-id]
  (if (empty? call-id)
    (fold :current)
    (or (get-in fold [:open call-id])
        (let [c (fold :current)] (when (and c (empty? (c 2))) c)))))

(defn- release [fold entry]
  (unless (empty? (entry 2)) (put-in fold [:open (entry 2)] nil))
  (when (= (fold :current) entry) (put fold :current nil)))

(defn- tool-call-started
  "toolCallStarted: an MCP call opens a call of the round's message; a call
  the service resolves itself, or the exec channel owns, files nothing here."
  [fold update]
  (def call-id (pb-text* update 1))
  (def tool-call (pb-sub update 2))
  (close-blocks fold)
  (put fold :last-kind :tool)
  (def [variant] (tool-call-variant tool-call))
  (cond
    (index-of variant exec-owned-tool-calls) nil
    (= variant 15)
    (let [args (mcp-call-of tool-call)
          cid (let [x (pb-text* args 3)] (if (empty? x) (uuid) x))]
      (unless (get-in fold [:emitted cid])
        (retain fold call-id :mcp (emit-call fold cid (mcp-call-name args) nil))))
    (index-of variant server-resolved-tool-calls) (retain fold call-id :resolved)))

(defn- partial-tool-call "partialToolCall: the cumulative argument text of an open MCP call." [fold update]
  (def entry (resolve-open fold (pb-text* update 1)))
  (when (and entry (= :mcp (entry 0)))
    (def index (entry 1))
    (def snapshot (pb-text* update 3))
    (def current (get-in fold [:partial index] ""))
    (def chunk (if (string/has-prefix? current snapshot) (string/slice snapshot (length current)) snapshot))
    (unless (empty? chunk)
      (put-in fold [:partial index] (string current chunk))
      (when-let [b (get-in fold [:buffers index])] (put b :arguments (string (b :arguments) chunk)))
      (say fold {"kind" "tool_input" "index" (inc index) "text" chunk}))))

(defn- tool-call-completed
  "toolCallCompleted: an MCP call's arguments settle, its streamed text read
  whole and the completion's own map laid over it."
  [fold update]
  (when-let [entry (resolve-open fold (pb-text* update 1))]
    (when (= :mcp (entry 0))
      (def index (entry 1))
      (def partial (get-in fold [:partial index]))
      (def streamed (when partial (try (json/decode partial) ([_] nil))))
      (def completion (mcp-call-arguments (mcp-call-of (pb-sub update 2))))
      (cond (or (nil? partial) (dictionary? streamed))
            (settle-arguments fold index (merge-arguments streamed completion))
            # a buffer that does not parse but is no cut-off prefix: the
            # completion frame alone; a cut-off one stays as it came
            (and completion (not (empty? completion)) (rewritten-snapshot? partial))
            (settle-arguments fold index completion)))
    (release fold entry)))

(defn- apply-turn-ended "applyTurnEndedUsage: the turn's own counters replace the streamed estimate." [fold update]
  (def usage (fold :usage))
  (defn n [k] (or (pb-signed (pb-get update k)) 0))
  (def [input output cache-read cache-write reasoning] [(n 1) (n 2) (n 3) (n 4) (n 5)])
  (when (some pos? [input output cache-read cache-write])
    (when (pos? input) (put usage "input_tokens" (max 0 (- input cache-read cache-write))))
    (when (pos? output) (put usage "output_tokens" output))
    (when (pos? cache-read) (put usage "cache_read" cache-read))
    (when (pos? cache-write) (put usage "cache_write" cache-write))
    (when (pos? reasoning) (put usage "reasoning_tokens" reasoning))))

(defn- interaction-update "processInteractionUpdate over the round's message. => the member." [fold update]
  (def [member fields] (update-member update))
  (case member
    1 (let [text (pb-text* fields 1)]
        (unless (fold :text-open) (put fold :last-kind :text))
        (put fold :text-open true)
        (put fold :reasoning-open false)
        (unless (empty? text)
          (buffer/push (fold :text) text)
          (say fold {"kind" "text" "index" 0 "text" text})))
    4 (let [text (pb-text* fields 1)]
        (unless (fold :reasoning-open) (put fold :last-kind :thinking))
        (put fold :reasoning-open true)
        (put fold :text-open false)
        (put fold :reasoning-seen true)
        (unless (empty? text)
          (buffer/push (fold :reasoning) text)
          (say fold {"kind" "thinking" "index" 0 "text" text})))
    5 (put fold :reasoning-open false)
    2 (tool-call-started fold fields)
    7 (partial-tool-call fold fields)
    3 (tool-call-completed fold fields)
    14 (apply-turn-ended fold fields)
    8 (do (put fold :token-delta true)
        (put-in fold [:usage "output_tokens"] (+ (get-in fold [:usage "output_tokens"] 0)
                                                 (or (pb-signed (pb-get fields 1)) 0)))))
  member)

(defn- handoff "An MCP call the exec channel asks for, filed unless the stream already opened it." [fold cid name arguments]
  (unless (get-in fold [:emitted cid]) (emit-call fold cid name arguments)))

(def exec-call-blocks
  "The exec asks omp files as a call block of the round even when nothing
  here runs them: a stream that ends after one did not end on answer text."
  [2 3 4 5 7 8 9 14 45 46 47 48 49 50 51 52 53])

(defn- exec-call-block? [exec]
  (def [member args] (exec-member exec))
  (and (index-of member exec-call-blocks)
       (not (and (= member 5) (empty-grep-pattern-rejection (pb-text args 1) (pb-text args 3))))))

(defn server-message "handleServerMessage: fold one AgentServerMessage, answer what it asks." [fold bytes]
  (def [member fields] (server-member bytes))
  (def upd (when (= member 1) ((update-member fields) 0)))
  # a heartbeat is no progress
  (unless (= upd 13) (put fold :progress true))
  (cond (= upd 17) (put fold :step-latest true)
        (and (not= upd 13) (not (index-of member [3 4]))) (put fold :step-latest false))
  (def send (fold :send))
  (case member
    1 (when (= 14 (interaction-update fold fields)) (put fold :turn-ended true))
    3 (do (put fold :checkpoint-terminal (fold :turn-ended))
        (put (fold :conversation) :state fields))
    4 (when-let [answer (kv-answer fields (get-in fold [:conversation :blobs]))] (send answer))
    2 (do
        (when (exec-call-block? fields)
          # omp files the asked call as a block of its own, ending the text before it
          (close-blocks fold)
          (put fold :last-kind :tool))
        (each answer (exec-answer fields :rules (fold :rules) :tools (fold :tools) :directory (fold :directory)
                                  :handoff (fn [cid name arguments] (handoff fold cid name arguments)))
          (send answer)))
    7 (when-let [answer (interaction-answer fields)] (send answer))))

(defn complete?
  "Whether the stream that ended said all of the turn: its turnEnded, or the
  final step's completion after answer text with no call left open."
  [fold]
  (truthy? (or (fold :turn-ended)
               (and (fold :step-latest) (= :text (fold :last-kind))
                    (nil? (fold :current)) (empty? (fold :open))))))

(defn round-result
  "The round, canonically: thinking, text, and the calls the turn loop runs."
  [fold]
  (def content @[])
  (when (fold :reasoning-seen) (array/push content @{"type" "thinking" "text" (string (fold :reasoning))}))
  (unless (empty? (fold :text)) (array/push content @{"type" "text" "text" (string (fold :text))}))
  (each i (sort (keys (fold :buffers)))
    (def b (get-in fold [:buffers i]))
    (def raw (b :arguments))
    (def input (if (empty? raw) @{} (try (json/decode raw) ([_] nil))))
    (unless (dictionary? input)
      # a cut-off argument text: the turn loop could not run it
      (error (provider-failure nil (string "Cursor sent arguments for " (b :name) " cut short") true)))
    (array/push content @{"type" "tool_call" "id" (b :id) "name" (b :name) "input" input}))
  (def calls (filter |(= "tool_call" ($ "type")) content))
  (when-let [m (fold :model-id)]
    (note-round-model @{:text (string (fold :text)) :thinking (string (fold :reasoning)) :calls (map |[($ "id")] calls)} m))
  (def u (fold :usage))
  {"content" content
   "stop_reason" (if (empty? calls) "end_turn" "tool_use")
   "usage" {"input_tokens" (get u "input_tokens" 0) "output_tokens" (get u "output_tokens" 0)
            "cache_read" (get u "cache_read" 0) "cache_write" (get u "cache_write" 0)}})

# ------------------------------------------------------------------ the transport

(defn- incomplete [text] (provider-failure nil text true))

(defn- string-error? [e] (or (string? e) (buffer? e)))

(defn- append-failure "The failure a refused BidiAppend is: its Connect error when it sent one." [status body]
  (def d (try (json/decode body) ([_] nil)))
  (if (and (dictionary? d) (dictionary? (d "error")))
    (connect-error (d "error"))
    (provider-failure status (string "Cursor BidiAppend failed with HTTP " status))))

(defn- post-append "Send one append; nil when the service took it, else the failure it is." [pipe seqno data]
  (def timeout (+ 60 (math/ceil (/ (length data) 131072))))
  (def [ok r] (try [true (http/request {:method "POST" :url (pipe :url)
                                        :headers (merge (pipe :headers) {"content-type" "application/proto"})
                                        :body (bidi-append-request (pipe :request-id) seqno data)
                                        :proxy (pipe :proxy) :timeout timeout})]
                ([e] [false e])))
  (cond (not ok) (provider-failure nil (string "Cursor BidiAppend failed: " (if (string-error? r) r (string/format "%j" r))))
        (<= 200 (r :status) 299) nil
        (append-failure (r :status) (r :body))))

(defn- open-pipe
  "The appends of one run, sent in order by a fiber of their own, a
  heartbeat every few seconds; the first refusal fails the run."
  [url headers request-id proxy]
  (def pipe @{:chan (ev/chan 4096) :seqno 0 :closed false :ended false :failure nil :resp nil
              :url url :headers headers :request-id request-id :proxy proxy})
  (put pipe :fiber
       (ev/go (fn []
                (while (not (pipe :closed))
                  (def m (ev/take (pipe :chan)))
                  (cond
                    (or (= m :close) (pipe :closed)) nil
                    (and (pipe :ended) (not= m :beat)) nil
                    (and (= m :beat) (pipe :ended)) nil
                    (let [seqno (pipe :seqno)
                          failure (do (put pipe :seqno (inc seqno))
                                    (post-append pipe seqno (if (= m :beat) (heartbeat-message) m)))]
                      (when failure
                        (put pipe :failure failure)
                        (put pipe :closed true)
                        # the round may be parked on the stream: wake it
                        (when-let [r (pipe :resp)] (try ((r :close)) ([_] nil))))))))))
  (put pipe :beats
       (ev/go (fn []
                (try
                  (while (not (pipe :closed))
                    (ev/sleep (endpoints :heartbeat-seconds))
                    (unless (or (pipe :closed) (pipe :ended)) (ev/give (pipe :chan) :beat)))
                  ([_] nil)))))
  pipe)

(defn- pipe-send "Queue the AgentClientMessage MESSAGE; nothing once the run has ended." [pipe message]
  (unless (or (pipe :closed) (pipe :ended)) (ev/give (pipe :chan) message)))

(defn- pipe-close "Stop the appends and let the fibers go." [pipe]
  (unless (pipe :closed)
    (put pipe :closed true)
    (try (ev/give (pipe :chan) :close) ([_] nil)))
  (try (ev/cancel (pipe :beats) :closed) ([_] nil)))

(defn- attempt
  "Send REQUEST and fold the run's stream into FOLD: RUN carries the base,
  the run's headers and the proxy."
  [run request fold]
  (def request-id (uuid))
  # the appends carry the run's headers too, their content type their own
  (def headers (merge (run :headers) {"connect-protocol-version" "1" "x-request-id" request-id
                                      "x-cursor-streaming" "true"}))
  (def pipe (open-pipe (string (run :base) bidi-append-path) headers request-id (run :proxy)))
  (put fold :send (fn [m] (pipe-send pipe m)))
  (pipe-send pipe (request :bytes))
  (var resp nil)
  (defer (do (pipe-close pipe) (when resp (try ((resp :close)) ([_] nil))))
    (set resp (try (http/open {:method "POST" :url (string (run :base) run-sse-path) :headers headers
                               :body (connect-frame (bidi-request-id request-id)) :proxy (run :proxy)})
                ([e] (error (if (string-error? e) (provider-failure nil (string "Cursor RunSSE failed: " e)) e)))))
    (unless (= 200 (resp :status))
      (def status (resp :status))
      (try (http/read-all resp) ([_] nil))
      (error (provider-failure status (string "Cursor RunSSE failed with HTTP " status))))
    (put pipe :resp resp)
    (def buf @"")
    (var done false)
    (var cut false)
    (while (not done)
      (def [ok piece] (try [true ((resp :next))] ([e] [false e])))
      (cond
        (pipe :failure) (error (pipe :failure))
        (not ok) (error (if (string-error? piece) (incomplete (string "Cursor stream failed: " piece)) piece))
        (nil? piece) (set done true)
        (do
          (buffer/push buf piece)
          (def [frames rest] (connect-frames buf))
          (buffer/clear buf)
          (buffer/push buf rest)
          (each [flags payload] frames
            (unless done
              (if (not= 0 (band flags connect-end-stream))
                (if-let [failure (end-stream-error payload)]
                  (do (put fold :end-error failure) (set cut true) (set done true))
                  (do (put pipe :ended true)))
                ((run :on-event) {:kind :frame :payload payload})))))))
    (when-let [f (pipe :failure)] (error f))
    (when (and (not cut) (pos? (length buf)))
      (error (incomplete "Cursor stream ended inside a Connect frame")))
    (def end-error (fold :end-error))
    (cond (and end-error (not (and (fold :turn-ended) (fold :checkpoint-terminal)))) (error end-error)
          (not (complete? fold)) (error (incomplete "Cursor stream ended before turnEnded")))))

# ------------------------------------------------------------------- the dialect

(defn- base-of [t]
  (string/trimr (or (get-in t ["spec" "base_url"]) (endpoints :base)) "/"))

(defn cursor-request
  "The dialect's :request: where a run goes and with what identity; the
  run itself is written by send-round, which the conversation rides to."
  [system messages tools t]
  {:url (string (base-of t) run-sse-path)
   :headers (client-headers (t "key") "application/connect+proto")
   :body ""
   :cursor {:system system :messages messages :tools tools}})

(defn cursor-folder
  "The dialect's :folder: one fold per attempt (a :reset event starts it
  afresh and lends it to the transport), each :frame one server message."
  [on-delta]
  (var fold (make-fold on-delta))
  {:on-event (fn [e]
               (case (e :kind)
                 :reset (do (set fold (make-fold on-delta)) (put e :fold fold))
                 :frame (try (server-message fold (e :payload))
                          ([err] (unless (malformed? err) (error err))))))
   :result (fn [] (round-result fold))})

(defn- session-directory "The working directory a refused shell names: the session's, else this process's." [sid]
  (or (when sid (try (get (turn/session sid) "cwd") ([_] nil))) (os/cwd)))

(defn send-round
  "The dialect's :send: one Cursor run over the conversation REQ carries,
  its stream folded, every MCP call the service asks for handed to the turn
  loop. => {:status :headers}"
  [req t on-event session]
  (def c (req :cursor))
  (def token (t "key"))
  (when (or (util/blank? token) (= token "public"))
    (error (provider-failure 401 (string "Cursor is not signed in: /" id " signs in, or set CURSOR_ACCESS_TOKEN") false)))
  (def model-id (t "model"))
  (def effort (round-effort model-id (t "effort")))
  (def wire-id (wire-model-id model-id effort))
  (def entries (history (c :messages)))
  (def system (c :system))
  (def tools (tool-definitions (c :tools) model-id))
  (def rules (or (request-rules system) []))
  (def sid (let [s (or session (t "session"))] (when s (string s))))
  (def directory (session-directory sid))
  (def given-base (when sid (deterministic-uuid (string "nodecode-cursor:" sid))))
  (def ephemeral (nil? given-base))
  (def base-id (or given-base (uuid)))
  (def run {:base (base-of t) :headers (req :headers) :proxy (req :proxy) :on-event on-event})
  (defer (when ephemeral
           (def r (rotated base-id))
           (each x [base-id r]
             (when x (forget-conversation x) (put rotated-good x nil) (put rotated-fresh x nil)))
           (put rotated base-id nil))
    (var mode :normalized)
    (var out nil)
    (while (nil? out)
      (def conversation-id (or (rotated base-id) base-id))
      (def conv (conversation conversation-id))
      (def request (build-request system entries model-id wire-id mode conversation-id conv
                                  (rotated-fresh conversation-id)))
      (def ev @{:kind :reset})
      (on-event ev)
      (def fold (ev :fold))
      (merge-into fold {:tools (or tools []) :rules rules :directory directory :conversation conv :model-id model-id})
      (def [ok e] (try [true (attempt run request fold)] ([err] [false err])))
      (cond
        ok (do (unless (= conversation-id base-id)
                 (put rotated-good conversation-id true)
                 (put rotated-fresh conversation-id nil))
             (set out {:status 200 :headers @{}}))
        # the normalized pair unknown before any output: the discovery id, once
        (and (= mode :normalized) (request :fallback) (not (fold :progress)) (model-not-found? e))
        (set mode :discovered)
        (do
          (when (and (not (fold :token-delta)) (dictionary? e)
                     (peg/find '(* (+ "r" "R") (+ "esource" "ESOURCE") (? 1) (+ "e" "E") (+ "xhausted" "XHAUSTED"))
                               (string (or (e :provider-error) ""))))
            (rotate base-id conversation-id))
          (error e))))
    out))
