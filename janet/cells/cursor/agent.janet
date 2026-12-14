# agent.janet -- the agent.v1 messages this client writes and reads, and its
# answers to the server's asks.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), its agent.lisp, itself ported from oh-my-pi (see NOTICE): the message
# shapes of ai/src/providers/cursor/proto/agent.proto and catalog/src/
# discovery/cursor-models.proto, in the field order omp's generated codecs
# write them; the exec answers of ai/src/providers/cursor.ts (no local
# handlers and an external tool executor, which is what this client is),
# cursor/exec-modern.ts, cursor/interaction-query.ts and
# cursor-external-tool-handoff.md. Pure transforms, no I/O.
#
# The service runs the agent loop and asks the client, over the exec
# channel, to run tools. This client runs none of them during a round:
# Nodecode's own turn loop runs its tools, between rounds. So an MCP call
# (one of Nodecode's tools, advertised as an MCP tool) is answered with omp's
# handoff text, which tells the model to end the turn, and becomes a tool
# call of the round's message; the next round carries its result in the
# history. Every native exec ask (shell, read, write, grep, ls, delete,
# diagnostics, the pi_* family, ...) is refused in its own typed result, as
# omp refuses it when no local handler is installed.

(def handoff-text
  "What an MCP call handed to the turn loop is answered with: the model
  ends its turn and finds the result in the next request."
  (string/trim (slurp (util/path-join cell-dir "external-tool-handoff.md"))))

(def provider-identifier "The MCP server name the advertised tools ride under, omp's." "pi-agent")
(def not-implemented-suffix "not implemented by this client")
(def not-implemented "Not implemented by this client")
(def tool-not-available "resolveExecHandler's refusal when no local handler is installed." "Tool not available")

# ------------------------------------------------------- the client's envelope

(defn client-message
  "An AgentClientMessage carrying BYTES as member FIELD: 1 runRequest,
  2 execClientMessage, 5 execClientControlMessage, 3 kvClientMessage,
  6 interactionResponse, 7 clientHeartbeat."
  [field bytes]
  (pb-message field bytes))

(defn heartbeat-message "A ClientHeartbeat, sent every five seconds while a run is open." []
  (client-message 7 (pb)))

(defn bidi-request-id "A BidiRequestId naming the run." [request-id]
  (pb (pb-string 1 request-id)))

(defn bidi-append-request
  "One BidiAppend: the run's id, the append's sequence number, and DATA, an
  AgentClientMessage."
  [request-id seqno data]
  (pb (pb-message 2 (bidi-request-id request-id))
      (pb-int 3 seqno)
      (pb-bytes 4 data)))

# ------------------------------------------------------------ the run request

(defn model-details
  "ModelDetails: the account-usable slug, the picker's id and name, max
  mode only when on."
  [details-id display-id display-name max-mode]
  (pb (pb-string 1 details-id)
      (pb-string 3 display-id)
      (pb-string 4 display-name)
      (pb-bool* 7 (when max-mode true))))

(defn requested-model "RequestedModel: the base id, max mode, and PARAMETERS [[ID VALUE] ...]."
  [model-id max-mode parameters]
  (pb (pb-string 1 model-id)
      (pb-bool 2 max-mode)
      (pb-messages 3 (map (fn [[k v]] (pb (pb-string 1 k) (pb-string 2 v))) parameters))))

(defn selected-image "A SelectedImage carrying DATA inline." [mime-type data]
  (pb (pb-string 2 (uuid))
      (pb-string 7 mime-type)
      (pb-bytes* 8 data)))

(defn user-message
  "A UserMessage; IMAGES, [[MIME BYTES] ...], ride as its selected context."
  [text message-id images]
  (pb (pb-string 1 text)
      (pb-string 2 message-id)
      (unless (empty? images)
        (pb-message 3 (pb (pb-messages 1 (map (fn [[m d]] (selected-image m d)) images)))))))

(defn conversation-action "A ConversationAction: the user's message when there is one, else a resume."
  [user-msg]
  (if user-msg
    (pb (pb-message 1 (pb (pb-message 1 user-msg))))
    (pb (pb-message 2 (pb)))))

(def state-field-order "ConversationStateStructure's fields in the order its codec writes them."
  [2 1 8 3 4 5 6 7 9 10 11 12 15 13 14 16 17 18])

(defn conversation-state
  "A ConversationStateStructure whose prompt (root_prompt_messages_json) and
  turns are ROOT-IDS and TURN-IDS, blob ids; CACHED, a checkpoint's field
  list, lends every other field it holds (todos, file states, summaries)."
  [root-ids turn-ids &opt cached]
  (def rest (filter |(not (index-of ($ 0) [1 8])) (or cached [])))
  (pb (seq [n :in state-field-order]
        (case n
          1 (map |(len-field 1 $) root-ids)
          8 (map |(len-field 8 $) turn-ids)
          (seq [f :in rest :when (= (f 0) n)] (pb-raw f))))
      # fields this client does not name ride last, as a codec keeps them
      (seq [f :in rest :unless (index-of (f 0) state-field-order)] (pb-raw f))))

(defn run-request "The AgentClientMessage that opens a run."
  [state action details requested conversation-id]
  (client-message 1 (pb (pb-message 1 state)
                        (pb-message 2 action)
                        (pb-message 3 details)
                        (pb-message 9 requested)
                        (pb-string* 5 conversation-id))))

# ---------------------------------------------------- the history's own structures

(defn agent-turn "A ConversationTurnStructure holding one agent turn of blob ids." [user-blob step-blobs]
  (pb (pb-message 1 (pb (pb-bytes 1 user-blob) (map |(len-field 2 $) step-blobs)))))

(defn assistant-step "A ConversationStep of assistant text." [text]
  (pb (pb-message 1 (pb (pb-string 1 text)))))

(defn thinking-step "A ConversationStep of thinking." [text]
  (pb (pb-message 3 (pb (pb-string 1 text)))))

(defn mcp-args
  "McpArgs of one call of the tool NAME: ARGUMENTS, [[KEY JSON] ...], each a
  google.protobuf.Value."
  [name arguments tool-call-id]
  (pb (pb-string 1 name)
      (pb-bytes-map 2 (map (fn [[k v]] [k (json-value-bytes v)]) arguments))
      (pb-string 3 tool-call-id)
      (pb-string 4 provider-identifier)
      (pb-string 5 name)))

(defn mcp-text-item "An McpToolResultContentItem of text." [text]
  (pb (pb-message 1 (pb (pb-string 1 text)))))

(defn mcp-image-item "An McpToolResultContentItem of an image." [mime-type data]
  (pb (pb-message 2 (pb (pb-bytes 1 data) (pb-string 2 mime-type)))))

(defn tool-call-step
  "A ConversationStep of one MCP call; RESULT-ITEMS, its result's content
  items, when the history holds the result."
  [tool-call-id name arguments result-items]
  (pb (pb-message 2 (pb (pb-string* 57 tool-call-id)
                        (pb-message 15 (pb (pb-message 1 (mcp-args name arguments tool-call-id))
                                           (when result-items
                                             (pb-message 2 (pb (pb-message 1 (pb (pb-messages 1 result-items))))))))))))

# ---------------------------------------- the request context: the rules and the tools

(defn cursor-rule
  "A CursorRule that always applies: the system prompt rides as one, since
  the service rebuilds the model's prompt from the rules."
  [path content]
  (pb (pb-string 1 path)
      (pb-string 2 content)
      (pb-message 3 (pb (pb-message 1 (pb))))
      (pb-int 4 2)))

(defn mcp-tool-definition "An McpToolDefinition of one of Nodecode's tools; SCHEMA its JSON schema."
  [name description schema]
  (pb (pb-string 1 name)
      (pb-string 4 provider-identifier)
      (pb-string 5 name)
      (pb-string 2 description)
      (pb-bytes 3 (json-value-bytes schema))))

(defn request-context "A RequestContext of RULES and TOOLS, encoded; everything else empty." [rules tools]
  (pb (pb-messages 2 rules) (pb-messages 7 tools)))

# ---------------------------------------------------------- reading the server

(def server-members
  "AgentServerMessage's members: 1 interactionUpdate, 2 execServerMessage,
  5 execServerControlMessage, 3 conversationCheckpointUpdate,
  4 kvServerMessage, 7 interactionQuery."
  [1 2 5 3 4 7])

(def update-members
  "InteractionUpdate's members: 1 textDelta, 7 partialToolCall, 15
  toolCallDelta, 2 toolCallStarted, 3 toolCallCompleted, 4 thinkingDelta, 5
  thinkingCompleted, 8 tokenDelta, 13 heartbeat, 14 turnEnded, 17
  stepCompleted, and others this client lets pass."
  [1 7 15 2 3 4 5 6 8 9 10 11 12 13 14 16 17])

(def tool-call-members "ToolCall's tool oneof."
  [1 3 4 5 8 9 10 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36
   61 62 63 64 65 66 67 68 69 37])

(def exec-owned-tool-calls
  "The ToolCall variants whose block the exec channel owns (the pi_* family
  and the MCP resource frames)."
  [61 62 63 64 65 66 67 20 21])

(def server-resolved-tool-calls
  "The ToolCall variants the service resolves itself: todos, edit, hosted
  fetch, connect_scm."
  [9 10 12 24 37 68])

(defn- member-of [fields numbers]
  (if-let [[n v] (pb-oneof fields numbers)]
    [n (when (string? v) (pb-decode v))]
    [nil nil]))

(defn server-member "[MEMBER FIELDS] of the AgentServerMessage BYTES." [bytes]
  (member-of (pb-decode bytes) server-members))

(defn update-member "[MEMBER FIELDS] of the InteractionUpdate FIELDS." [fields]
  (member-of fields update-members))

(defn tool-call-variant "[VARIANT FIELDS] of the ToolCall TOOL-CALL's tool oneof." [tool-call]
  (member-of tool-call tool-call-members))

(defn mcp-call-of "The McpArgs fields of TOOL-CALL when it is an MCP call, else nil." [tool-call]
  (def [variant fields] (tool-call-variant tool-call))
  (when (= variant 15) (pb-sub fields 1)))

(defn- parse-json-text [text]
  (def t (string/trim text))
  (def v (unless (empty? t) (try (json/decode t) ([_] nil))))
  (if (nil? v) text v))

(defn decode-mcp-arg
  "One MCP argument as JSON (decodeMcpArgValue): a Value, a string that is
  itself JSON parsed, anything else the text it spells."
  [bytes]
  (def [ok value] (try [true (bytes-json-value bytes)] ([_] [false nil])))
  (cond (not ok) (parse-json-text bytes)
        (and (string? value) (index-of (get (string/triml (string value " ")) 0) [123 91 34]))
        (parse-json-text value)
        value))

(defn mcp-call-arguments "The McpArgs ARGS's argument map as a JSON object, or nil when it has none." [args]
  (def entries (pb-all args 2))
  (unless (empty? entries)
    (def object @{})
    (each entry entries
      (def fields (pb-decode entry))
      (def v (decode-mcp-arg (or (pb-get fields 2) "")))
      (put object (pb-text* fields 1) (if (= v :null) nil v)))
    object))

(defn mcp-call-name "The tool an McpArgs names: its tool_name, else its name." [args]
  (def tool-name (pb-text* args 5))
  (if (pos? (length tool-name)) tool-name (pb-text* args 1)))

# ------------------------------------------------------- answering the exec channel

(defn exec-reply
  "The AgentClientMessage answering the ExecServerMessage EXEC with RESULT
  as ExecClientMessage member MEMBER."
  [exec member result]
  (client-message 2 (pb (pb-int 1 (pb-get exec 1))
                        (pb-string 15 (pb-text exec 15))
                        (pb-message member result))))

(defn exec-control "The AgentClientMessage carrying the ExecClientControlMessage CONTROL." [control]
  (client-message 5 control))

(defn exec-stream-close "Close EXEC's stream." [exec]
  (exec-control (pb (pb-message 1 (pb (pb-int 1 (pb-get exec 1)))))))

(defn exec-throw "Fail EXEC in band (sendExecClientThrow): a throw, then the stream's close." [exec err code]
  [(exec-control (pb (pb-message 2 (pb (pb-int 1 (pb-get exec 1)) (pb-string 2 err) (pb-string* 4 code)))))
   (exec-stream-close exec)])

(defn result "A result oneof set to MEMBER, a message of FIELDS." [member & fields]
  (pb (pb-message member (pb ;fields))))

(defn path-reason "The {path, reason} (or {path, error}) a refusal names." [path reason]
  (pb (pb-string 1 path) (pb-string 2 reason)))

(defn shell-rejected "A ShellRejected." [command directory reason]
  (pb (pb-string 1 command) (pb-string 2 directory) (pb-string 3 reason)))

(defn empty-grep-pattern-rejection "The refusal of a grep with an empty pattern, or nil when it has one."
  [pattern glob]
  (when (util/blank? pattern)
    (if (and glob (pos? (length glob)))
      (string "grep pattern is required (received an empty pattern). To list files matching \"" glob
              "\", pass a non-empty regex (e.g. \".\") and set path to that glob, or use the ls/read tool instead.")
      "grep pattern is required (received an empty pattern).")))

(defn shell-stream-refusal
  "What a refused streaming shell answers (handleShellStreamArgs with no
  handler): start, the refusal, the exit, the shellResult, the close."
  [exec args directory]
  (def rejected (shell-rejected (pb-text* args 1) directory tool-not-available))
  [(exec-reply exec 14 (result 4 (pb)))
   (exec-reply exec 14 (pb (pb-message 5 rejected)))
   (exec-reply exec 14 (result 3 (pb-int 1 1) (pb-string 2 directory)))
   (exec-reply exec 2 (pb (pb-message 4 rejected)))
   (exec-stream-close exec)])

(defn mcp-state-result
  "McpStateExecResult from the advertised TOOLS [[NAME DEFINITION] ...],
  regrouped under their one server (buildMcpStateResult)."
  [tools identifiers]
  (def wanted (and (not (empty? identifiers)) (index-of provider-identifier identifiers)))
  (result 1 (when (and (not (empty? tools)) (or (empty? identifiers) wanted))
              (pb-message 1 (pb (pb-string 1 provider-identifier)
                                (pb-string 2 provider-identifier)
                                (pb-messages 5 (map |($ 1) tools))
                                (pb-string* 7 "connected"))))))

(def exec-members "ExecServerMessage's members."
  [2 3 4 5 7 8 9 10 11 14 16 17 18 20 21 22 23 29 36 27 28 30 31 37 38 40 41 42 43 44
   45 46 47 48 49 50 51 52 53 54])

(defn exec-member "[MEMBER ARGS] of the ExecServerMessage EXEC." [exec]
  (member-of exec exec-members))

(defn exec-answer
  "The AgentClientMessages answering the ExecServerMessage EXEC, in order.
  RULES and TOOLS are the request context's ([NAME DEFINITION] for a tool),
  DIRECTORY the working directory a shell refusal names. HANDOFF, called
  with (TOOL-CALL-ID NAME ARGUMENTS) for an MCP call, files the call for
  the turn loop."
  [exec &named rules tools directory handoff]
  (def directory (or directory ""))
  (def [member args] (exec-member exec))
  (defn reply [field bytes] [(exec-reply exec field bytes)])
  (defn refuse-path [field variant]
    (reply field (result variant (path-reason (pb-text* args 1) tool-not-available))))
  (defn dir-of [a] (let [d (pb-text* a 2)] (if (pos? (length d)) d directory)))
  (case member
    nil (exec-throw exec "Unknown exec message variant" "unknown_exec_variant")
    10 (reply 10 (result 1 (pb-message 1 (request-context (or rules []) (map |($ 1) (or tools []))))))
    7 (refuse-path 7 3)             # read: rejected
    8 (refuse-path 8 3)             # ls: rejected
    5 (reply 5 (result 2 (pb-string 1 (or (empty-grep-pattern-rejection (pb-text args 1) (pb-text args 3))
                                          tool-not-available))))
    3 (refuse-path 3 6)             # write: rejected
    4 (refuse-path 4 6)             # delete: rejected
    2 (reply 2 (pb (pb-message 4 (shell-rejected (pb-text* args 1) (dir-of args) tool-not-available))))
    14 (shell-stream-refusal exec args (dir-of args))
    16 (reply 16 (pb (pb-message 3 (shell-rejected (pb-text* args 1) (pb-text* args 2) "Not implemented"))))
    23 (reply 23 (result 2 (pb-string 1 "Not implemented")))
    20 (reply 20 (result 2 (pb-string 1 (pb-text* args 1)) (pb-string 2 "Not implemented")))
    9 (refuse-path 9 3)             # diagnostics: rejected
    11 (let [call-id (pb-text* args 3)
             name (mcp-call-name args)]
         (if (pb-get args 7)
           # an approval probe, not a call: nothing here can approve
           (reply 11 (result 3 (pb-string 1 (string "Tool \"" name "\" is not approved to run without asking."))))
           (do
             (when handoff (handoff call-id name (or (mcp-call-arguments args) @{})))
             (reply 11 (result 1 (pb-message 1 (mcp-text-item handoff-text)))))))
    17 (reply 17 (result 1))        # no MCP servers of its own: an empty listing
    18 (reply 18 (result 4 (pb-string 1 (pb-text* args 2))))
    21 (reply 21 (result 4 (pb-string 1 not-implemented)))
    22 (reply 22 (result 2 (pb-string 1 not-implemented)))
    29 (reply 29 (result 2 (path-reason (pb-text* args 1) "Secret redaction is not implemented by this client")))
    36 (reply 36 (mcp-state-result (or tools []) (pb-all args 1)))
    27 (if-let [[c] (pb-oneof (pb-sub args 1) [1 2 3 4 5 6 7 8 9 11])]
         (reply 27 (pb (pb-message 1 (pb (pb-message c (pb))))))
         (exec-throw exec "Unsupported hook request: unset" "unknown_hook_request"))
    28 (reply 28 (result 2 (pb-string 2 (string "Subagents are " not-implemented-suffix))))
    37 (reply 37 (result 3 (pb-string 1 (pb-text* args 1))))
    30 (reply 30 (pb (pb-int 1 2)))   # NOT_FOUND
    31 (reply 31 (pb (pb-int 1 2)))   # NOT_FOUND
    38 (reply 38 (result 2 (pb-string 1 (string "Smart-mode classification is " not-implemented-suffix))))
    40 (reply 40 (result 2 (pb-string 1 (pb-text* args 1))
                         (pb-string 2 (string "Canvas diagnostics are " not-implemented-suffix))))
    53 (reply 53 (result 2 (pb-string 1 (string "Conversation search is " not-implemented-suffix))))
    54 (reply 54 (result 2 (pb-string 1 (string "Agent store conflicts are " not-implemented-suffix))))
    44 (exec-throw exec (string "Git diff is " not-implemented-suffix) "exec_variant_unsupported")
    52 (reply 55 (pb (pb-message 4 (shell-rejected (pb-text* args 1) (dir-of args) tool-not-available))))
    (cond
      # pi_read, pi_bash, pi_grep, pi_find, pi_ls: error
      (index-of member [45 46 49 50 51]) (reply (inc member) (result 2 (pb-string 1 tool-not-available)))
      # pi_edit, pi_write: rejected
      (index-of member [47 48]) (reply (inc member) (result 3 (pb-string 1 tool-not-available)))
      # allowlisted: false
      (index-of member [41 42 43]) (reply member (pb))
      (exec-throw exec (string "No handler for exec message of type " member) "exec_variant_unsupported"))))

# ---------------------------------------------------- answering an interaction query

(defn interaction-answer
  "The AgentClientMessage answering the InteractionQuery QUERY, or nil when
  it is left unanswered (handleInteractionQuery): hosted web search, Exa and
  web fetch are approved, a question, a mode switch and a plan refused, VM
  setup left alone."
  [query]
  (def qid (pb-get query 1))
  (defn respond [member bytes] (client-message 6 (pb (pb-int 1 qid) (pb-message member bytes))))
  (defn refusal [text] (pb (pb-message 2 (pb (pb-string 1 text)))))
  (def [member] (or (pb-oneof query [2 3 4 5 6 7 8 9]) [nil]))
  (case member
    3 (respond 3 (pb (pb-message 1 (pb (pb-message 3 (pb (pb-string 1 (string "Interactive questions are " not-implemented-suffix))))))))
    4 (respond 4 (refusal (string "Mode switches are " not-implemented-suffix)))
    7 (respond 7 (pb (pb-message 1 (pb (pb-message 2 (pb (pb-string 1 (string "Plan files are " not-implemented-suffix))))))))
    8 nil
    (if (index-of member [2 5 6 9])
      (respond member (result 1))
      # a query this build does not model: an `approved {}' on the matching
      # response member, when it carries one at all
      (when-let [unknown (find |(and (= 2 ($ 1)) (>= ($ 0) 2)) query)]
        (respond (unknown 0) (result 1))))))

# ------------------------------------------------------------- the key-value store

(defn store-blob "Keep BYTES in BLOBS under its SHA-256: the blob id the request names." [blobs bytes]
  (def bid (sha256-bytes bytes))
  (put blobs (hex bid) bytes)
  bid)

(defn kv-answer
  "The AgentClientMessage answering the KvServerMessage KV against the blob
  store BLOBS (hex id -> bytes): a read answers the blob when it is held, a
  write keeps it."
  [kv blobs]
  (def kid (pb-get kv 1))
  (def [member args] (member-of kv [2 3]))
  (case member
    2 (let [data (blobs (hex (or (pb-get args 1) "")))]
        (client-message 3 (pb (pb-int 1 kid) (pb-message 2 (pb (pb-bytes* 1 data))))))
    3 (do (put blobs (hex (or (pb-get args 1) "")) (or (pb-get args 2) ""))
        (client-message 3 (pb (pb-int 1 kid) (pb-message 3 (pb)))))))

# -------------------------------------------------------------- the model roster

(defn usable-models
  "The ModelDetails a GetUsableModelsResponse BYTES lists, each
  {:id :name :names :max-mode :thinking}."
  [bytes]
  (seq [model :in (pb-all (pb-decode bytes) 1)
        :let [fields (pb-decode model)
              mid (string/trim (pb-text* fields 1))
              names (filter |(not (nil? $)) [(pb-text fields 4) (pb-text fields 5) (pb-text fields 3)
                                             ;(pb-all fields 6)])]
        :when (pos? (length mid))]
    {:id mid
     :name (string/trim (or (find |(not (util/blank? $)) names) mid))
     :names names
     :max-mode (let [v (pb-get fields 7)] (and (not (nil? v)) (not= v 0)))
     :thinking (pb-has fields 2)}))

# ---------------------------------------------------------------- a Connect error

(def cursor-errors
  "aiserver.v1.ErrorDetails.CursorError: [CODE NAME STATUS RETRYABLE], the
  HTTP status omp classifies each as, and the codes it retries."
  [[0 "UNSPECIFIED"] [1 "BAD_API_KEY" 401] [2 "NOT_LOGGED_IN" 401] [3 "INVALID_AUTH_ID" 401]
   [4 "NOT_HIGH_ENOUGH_PERMISSIONS" 403] [5 "BAD_MODEL_NAME" 404] [6 "USER_NOT_FOUND" 404]
   [7 "FREE_USER_RATE_LIMIT_EXCEEDED" 429] [8 "PRO_USER_RATE_LIMIT_EXCEEDED" 429]
   [9 "FREE_USER_USAGE_LIMIT" 429] [10 "PRO_USER_USAGE_LIMIT" 429] [11 "AUTH_TOKEN_NOT_FOUND" 401]
   [12 "AUTH_TOKEN_EXPIRED" 401] [13 "OPENAI" nil true] [14 "OPENAI_RATE_LIMIT_EXCEEDED" 429]
   [18 "AGENT_REQUIRES_LOGIN" 401] [20 "MAX_TOKENS" 413] [21 "USER_ABORTED_REQUEST"]
   [22 "GENERIC_RATE_LIMIT_EXCEEDED" 429] [23 "PRO_USER_ONLY" 403] [25 "TIMEOUT" nil true]
   [28 "GPT_4_VISION_PREVIEW_RATE_LIMIT" 429] [29 "CUSTOM_MESSAGE"] [30 "OUTDATED_CLIENT"]
   [31 "CLAUDE_IMAGE_TOO_LARGE"] [33 "FILE_NOT_FOUND" 404] [34 "API_KEY_RATE_LIMIT" 429]
   [35 "DEBOUNCED" 429] [36 "BAD_REQUEST"] [37 "REPOSITORY_SERVICE_REPOSITORY_IS_NOT_INITIALIZED"]
   [38 "UNAUTHORIZED" 401] [39 "NOT_FOUND" 404] [40 "DEPRECATED"] [41 "RESOURCE_EXHAUSTED" 429]
   [42 "BAD_USER_API_KEY" 401] [43 "CONVERSATION_TOO_LONG" 413] [44 "USAGE_PRICING_REQUIRED" 429]
   [45 "USAGE_PRICING_REQUIRED_CHANGEABLE" 429] [46 "GITHUB_NO_USER_CREDENTIALS" 403]
   [47 "GITHUB_USER_NO_ACCESS" 403] [48 "GITHUB_APP_NO_ACCESS" 403] [49 "GITHUB_MULTIPLE_OWNERS" 403]
   [50 "RATE_LIMITED" 429] [51 "RATE_LIMITED_CHANGEABLE" 429] [52 "CUSTOM"] [53 "HOOKS_BLOCKED"]
   [54 "SUSPICIOUS_USAGE_BLOCKED" 403] [55 "EXTENSION_HOST_TIMEOUT" nil true] [56 "NETWORK_ERROR" nil true]
   [57 "PROVIDER_ERROR" nil true] [58 "MODEL_BLOCKED" 403] [59 "INTERNAL" nil true]
   [60 "MAX_MODE_REQUIRED"] [61 "MODEL_NO_LONGER_SUPPORTED" 404] [62 "PRICING_WARNING"]
   [63 "SLOW_POOL" nil true] [64 "UNSUPPORTED_REGION" 403] [65 "ACCOUNT_CLOSED" 401]])

(def connect-statuses "The Connect protocol's own mapping of its codes onto HTTP statuses."
  {"canceled" 499 "unknown" 500 "invalid_argument" 400 "deadline_exceeded" 504
   "not_found" 404 "already_exists" 409 "permission_denied" 403
   "resource_exhausted" 429 "failed_precondition" 400 "aborted" 409
   "out_of_range" 400 "unimplemented" 501 "internal" 500 "unavailable" 503
   "data_loss" 500 "unauthenticated" 401})

(defn provider-failure
  "A round's failure: TEXT, with STATUS when the service named one;
  retryable as the core retries that status, or as a transport's is when
  there is none. RETRYABLE, when given, decides instead."
  [status text &opt retryable]
  @{:provider-error text :status status
    :retryable (if (nil? retryable) (if status (provider/retryable-status? status) true) retryable)})

(defn structured-error
  "[CODE NAME MESSAGE RETRYABLE] of the aiserver.v1.ErrorDetails among the
  Connect ERR object's details, or nil (decodeCursorStructuredError)."
  [err]
  (var out nil)
  (each entry (or (get err "details") [])
    (when (and (nil? out) (dictionary? entry))
      (def kind (entry "type"))
      (def encoded (entry "value"))
      (when (and (index-of kind ["aiserver.v1.ErrorDetails" "type.googleapis.com/aiserver.v1.ErrorDetails"])
                 (string? encoded) (pos? (length encoded)))
        (when-let [raw (unbase64 encoded)
                   detail (try (pb-decode raw) ([_] nil))]
          (def code (or (pb-get detail 1) 0))
          (def row (find |(= code ($ 0)) cursor-errors))
          (def name (if row (row 1) (string "ERROR_" code)))
          (def custom (pb-sub detail 2))
          (def parts (filter |(not (empty? $)) [(string/trim (pb-text* custom 1)) (string/trim (pb-text* custom 2))]))
          (def message (string/join parts ": "))
          (def flag (pb-get custom 4))
          (set out [code name (if (empty? message) name message)
                    (when flag (if (not= flag 0) :true :false))])))))
  out)

(defn summarize-details "The Connect error DETAILS as one line (summarizeConnectErrorDetails), or nil." [details]
  (def parts
    (seq [entry :in (or details [])
          :when (dictionary? entry)
          :let [kind (let [k (entry "type")] (when (and (string? k) (pos? (length k))) k))
                debug (when (has-key? entry "debug") (json/encode (entry "debug")))
                value (when (has-key? entry "value") (let [v (entry "value")] (if (string? v) v (json/encode v))))
                diagnostic (or debug value)]
          :when (or kind diagnostic)]
      (cond (and kind diagnostic) (string kind ": " diagnostic)
            kind kind
            diagnostic)))
  (unless (empty? parts) (util/truncate (string/join parts "; ") 400)))

(defn retryable-detail?
  "Whether a Cursor ErrorDetails entry's debug form says the failure is
  retryable (hasRetryableCursorErrorDetail)."
  [details]
  (truthy? (some |(and (dictionary? $) (= "aiserver.v1.ErrorDetails" ($ "type"))
                       (= true (get-in $ ["debug" "details" "isRetryable"])))
                 (or details []))))

(defn connect-error-text "The Connect ERR object as a diagnosable line (formatConnectEndStreamError)." [err]
  (def code (let [c (err "code")] (if (and (string? c) (pos? (length c))) c "unknown")))
  (def message (let [m (err "message")] (if (string? m) m "")))
  (def detail (summarize-details (err "details")))
  (def extra
    (cond detail (string "[details: " detail "]")
          (index-of (string/ascii-lower (string/trim message)) ["" "error" "unknown" "unknown error" "internal" "internal error"])
          (let [extras (tabseq [[k v] :pairs err :unless (index-of k ["code" "message"])] k v)]
            (unless (empty? extras) (string "[trailer: " (util/truncate (json/encode extras) 400) "]")))))
  (string "Connect error " code ": " (if (pos? (length message)) message "Unknown error")
          (if extra (string " " extra) "")))

(defn connect-error
  "The provider failure a Connect ERR object is (classifyConnectError):
  Cursor's own error detail by its code, else the Connect code."
  [err]
  (if-let [[code name message retryable] (structured-error err)]
    (let [row (find |(= code ($ 0)) cursor-errors)
          status (cond (= code 21) 499
                       (get row 2) (row 2)
                       (or (= retryable :true) (and (nil? retryable) (get row 3))) 503
                       400)]
      (provider-failure status (string "Cursor " name ": " message)))
    (provider-failure (if (retryable-detail? (err "details")) 503 (connect-statuses (err "code")))
                      (connect-error-text err))))

(defn end-stream-error
  "The failure the end-of-stream trailer PAYLOAD carries (parseConnectEndStream),
  or nil for a clean end."
  [payload]
  (def [ok d] (try [true (json/decode payload)] ([_] [false nil])))
  (cond (not ok) (provider-failure nil "Failed to parse Connect end stream")
        (and (dictionary? d) (dictionary? (d "error"))) (connect-error (d "error"))))

(defn model-not-found? "isCursorModelNotFound." [e]
  (def detail (if (dictionary? e) (string (or (e :provider-error) "")) ""))
  (truthy? (or (string/find "BAD_MODEL_NAME" detail)
               (string/has-prefix? "Connect error not_found:" detail)
               (string/has-prefix? "gRPC error 5:" detail))))
