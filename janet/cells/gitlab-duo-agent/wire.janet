# wire.janet -- the Duo Workflow wire, as data: the start request, the
# goal, the frames. Loaded first in the gitlab-duo-agent cell.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-gitlab-duo-agent in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT): wire.lisp, itself ported from
# oh-my-pi's ai/src/providers/gitlab-duo-workflow.ts and its
# gitlab-duo-workflow-chatml-note.md (see NOTICE).
#
# Pure transforms, no I/O.  A Duo workflow is not a chat request. The
# client starts one with a startRequest over a WebSocket: an inline
# `ambient' flow whose single agent's system slot is the round's system
# prompt and whose user slot is the goal, the conversation so far rendered
# as a flat ChatML transcript (a lone user turn as its bare text); the
# round's tools ride as MCP tools, all pre-approved. The service answers
# with checkpoints, each a whole snapshot of the workflow's ui_chat_log:
# agent messages (reasoning, or the answer) between request and tool
# boundaries. When the agent calls a tool the service sends an action
# (runMCPTool) and waits for the client's actionResponse on the same
# socket. A status says how the workflow stands: FINISHED or INPUT_REQUIRED
# ends it, FAILED or STOPPED fails it, a *_APPROVAL_REQUIRED wants the
# start request again with an approval.

(def id "The provider id, the dialect it rides, and the key the sign-in is kept under."
  "gitlab-duo-agent")

(def notice-key "The key this cell's standing notices stand under." "nodecode-gitlab-duo-agent")

(def endpoints
  "Where GitLab is reached and how long it is waited on (a test repoints
  these). :gitlab is the instance -- the sign-in, the REST setup and the
  workflow socket (<instance>/api/v4/ai/duo_workflows/ws) all hang off it,
  and the Duo Workflow Service host a direct_access answer names stands in
  for the socket's when GitLab hands it out; the gitlab_url setting
  replaces it."
  @{:gitlab "https://gitlab.com"
    # how long the socket may say nothing before a round gives up on it
    :idle-seconds 90
    # the connect and read deadline of one REST setup call
    :rest-seconds 30
    # how long a sign-in waits for its pasted code: omp's callback timeout
    :login-seconds 300})

(def settings
  "The gitlab-duo-agent section as the cell's start read it."
  @{:gitlab-url "https://gitlab.com" :namespace-id "" :project "" :workflow-definition "ambient"})

(defn gitlab-url "The instance every request goes to." []
  (string/trimr (or (settings :gitlab-url) (endpoints :gitlab)) "/"))

(def client-type "What the client says it is: GitLab's language server's WebSocket client." "node-websocket")
(def language-server-version "The GitLab language server version the client headers carry." "8.104.0")
(def client-capabilities
  ["incremental_streaming" "read_file_chunked" "shell_command" "command_timeout" "tool_call_approval"])
(def workflow-definition "The inline flow omp runs, and so this cell." "ambient")
(def agent-name "The inline flow's single agent component." "nodecode_agent")
(def prompt-id "The inline flow's prompt." "nodecode_inline_prompt")
(def server-name "The MCP server name the tools are advertised under." "nodecode")
(def ui-log-events
  "The ui_chat_log events the inline agent opts into: on_agent_reasoning is
  what tags its pre-tool-call commentary as reasoning."
  ["on_agent_reasoning" "on_agent_final_answer" "on_tool_execution_success" "on_tool_execution_failed"])

(def available-models-query
  "The GraphQL that names the models a root namespace offers."
  `query nodecode_gitlabDuoWorkflowAvailableModels($rootNamespaceId: GroupID!) {
  aiChatAvailableModels(rootNamespaceId: $rootNamespaceId) {
    defaultModel { name ref }
    selectableModels { name ref }
    pinnedModel { name ref }
  }
}`)

(def chatml-start "<|im_start|>")
(def chatml-end "<|im_end|>")

(def chatml-note
  "omp's gitlab-duo-workflow-chatml-note.md: appended to the system prompt
  whenever the goal is a transcript, so the model does not copy its markers."
  "The task below is a transcript of the conversation so far, written as a plain-text log. Turn boundaries (`<|im_start|>role` … `<|im_end|>`) and any `<ran NAME>{…}</ran>` / `<ran:result>` entries inside it are a RECORD of what already happened — past tool calls and their results. They are not a syntax for you to emit. To call a tool, use your normal structured tool-calling channel; never write `<ran …>`, `<tool_call>`, `<|im_start|>`, or similar markers as your own output.")

(def goal-soft-bytes "A goal at least this large still goes, but a failure is read as the goal's size." 1048576)
(def goal-hard-bytes "A goal at least this large is not sent: the transport fails it nearly always." 2000000)

# ------------------------------------------------------ small readers

(defn digits? "Whether TEXT is one or more decimal digits." [text]
  (and (string? text) (not (empty? text)) (all |(<= 48 $ 57) text)))

(defn record "VALUE's KEY when it is an object, else nil." [value key]
  (when (dictionary? value) (let [v (get value key)] (when (dictionary? v) v))))

(defn record-string "VALUE's KEY as a string, a number printed, else nil." [value key]
  (def field (when (dictionary? value) (get value key)))
  (cond (string? field) field
        (buffer? field) (string field)
        (number? field) (if (= field (math/floor field)) (string/format "%d" field) (string field))))

(defn text-id "VALUE, a string or a number, as a trimmed non-empty id, else nil." [value]
  (def text (cond (or (string? value) (buffer? value)) (string/trim (string value))
                  (number? value) (if (= value (math/floor value)) (string/format "%d" value) (string value))))
  (when (and text (not (empty? text))) text))

(defn copy-object "A shallow copy of the object V, with PAIRS put over it." [v & pairs]
  (def out (if (dictionary? v) (table ;(kvs v)) @{}))
  (each [k x] (partition 2 pairs) (put out k x))
  out)

# ------------------------------------------------- namespace and project ids

(defn graphql-namespace-id "ID as GraphQL names a group: a bare number becomes gid://gitlab/Group/N." [id]
  (if (digits? id) (string "gid://gitlab/Group/" id) id))

(def- gid-peg (peg/compile ~(* "gid://gitlab/" (+ "Group" "Namespace") "/" (<- (some (range "09"))) -1)))

(defn rest-namespace-id "ID as REST names a group: gid://gitlab/Group/N (or Namespace) becomes N." [id]
  (or (when (string? id) (first (or (peg/match gid-peg id) []))) id))

# --------------------------------------------- the conversation, rendered

(defn part-text
  "CONTENT, a message's (a list of blocks, or a string), as one text: its
  text parts, an image as `[image/png image]', joined by newlines."
  [content]
  (cond
    (or (string? content) (buffer? content)) (string content)
    (indexed? content)
    (string/join (seq [b :in content :when (dictionary? b)
                       :when (index-of (b "type") ["text" "image" "image_url"])]
                   (if (= "text" (b "type"))
                     (string (or (b "text") ""))
                     (string "[" (or (b "media_type") "image") " image]")))
                 "\n")
    ""))

(defn replay-arguments
  "A tool call's INPUT as the object the transcript shows: the `i' intent
  key dropped, as omp drops it."
  [input]
  (def object (cond (dictionary? input) input
                    (string? input) (let [d (try (json/decode input) ([_] nil))] (if (dictionary? d) d @{}))
                    @{}))
  (if (nil? (get object "i")) object (copy-object object "i" nil)))

(defn conversation
  "MESSAGES (the canonical ones a round is handed) as the flat transcript's
  turns, every one equal-weight: {:role :content :calls :error}. A tool
  message's every result is a turn of its own."
  [messages]
  (def turns @[])
  (each m messages
    (when (dictionary? m)
      (def content (m "content"))
      (case (m "role")
        "tool"
        (if (indexed? content)
          (each b content
            (when (and (dictionary? b) (= "tool_result" (b "type")))
              (def text (string (or (b "text") "")))
              (array/push turns {:role "tool" :content text :id (b "id") :name (b "name")
                                 :error (or (truthy? (b "is_error")) (string/has-prefix? "ERROR" text))})))
          (let [text (part-text content)]
            (array/push turns {:role "tool" :content text :id (m "tool_call_id")
                               :error (string/has-prefix? "ERROR" text)})))
        "assistant"
        (let [blocks (if (indexed? content) content [])
              text (if (indexed? content)
                     (part-text (filter |(and (dictionary? $) (= "text" ($ "type"))) content))
                     (part-text content))
              calls (seq [b :in blocks :when (and (dictionary? b) (= "tool_call" (b "type")))]
                      {:name (or (b "name") "") :arguments (replay-arguments (b "input"))})]
          (when (or (not (empty? text)) (not (empty? calls)))
            (array/push turns {:role "assistant" :content text :calls calls})))
        (let [text (part-text content)]
          (unless (empty? text) (array/push turns {:role "user" :content text}))))))
  turns)

(defn render-turn
  "One TURN as a ChatML block: an assistant's tool calls as past-tense
  `<ran NAME>{args}</ran>' records, a tool result under `<ran:result>'."
  [turn]
  (def role (turn :role))
  (def content (turn :content))
  (string chatml-start role "\n"
          (if (= role "tool")
            (string "<ran:result" (if (turn :error) " status=error" "") ">\n" content "\n")
            (string (string/join [;(if (empty? content) [] [content])
                                  ;(seq [c :in (or (turn :calls) [])]
                                     (string "<ran " (c :name) ">" (json/encode (c :arguments)) "</ran>"))]
                                 "\n")
                    "\n"))
          chatml-end))

(defn latest-user-text "The text of the last user message of MESSAGES, or \"\"." [messages]
  (def last-user (last (filter |(and (dictionary? $) (index-of ($ "role") ["user" "developer"])) messages)))
  (if last-user (part-text (last-user "content")) ""))

(defn goal "The goal MESSAGES make: the bare text of a lone turn, else the ChatML transcript." [messages]
  (def turns (conversation messages))
  (if (<= (length turns) 1)
    (latest-user-text messages)
    (string/join (map render-turn turns) "\n")))

(defn system-prompt "The system slot: BASE, with the ChatML note when the goal is a transcript." [base messages]
  (def base (or base ""))
  (if (> (length (conversation messages)) 1)
    (if (empty? base) chatml-note (string base "\n\n" chatml-note))
    base))

# ------------------------------------------------------ the start request

(defn mcp-tools
  "TOOLS, the round's ({name description input_schema} each), as the MCP
  tools the flow advertises: each under its bare name, its schema as a JSON
  text, approved."
  [tools]
  (seq [x :in (or tools [])]
    @{"name" (x "name")
      "originalToolName" (x "name")
      "serverName" server-name
      "description" (or (x "description") "")
      "inputSchema" (json/encode (or (x "input_schema") {"type" "object" "properties" @{} "required" @[]}))
      "isApproved" true}))

(defn inline-flow-config
  "The inline ambient flow: one agent whose system slot is SYSTEM and whose
  user slot is the goal, routed to the end."
  [system]
  @{"version" "v1"
    "environment" "ambient"
    "flow" @{"entry_point" agent-name}
    "components" @[@{"name" agent-name "type" "AgentComponent" "prompt_id" prompt-id "toolset" @[]
                     "inputs" @[@{"from" "context:goal" "as" "goal"}]
                     "ui_log_events" ui-log-events}]
    "routers" @[@{"from" agent-name "to" "end"}]
    "prompts" @[@{"name" prompt-id "prompt_id" prompt-id "unit_primitives" @["duo_agent_platform"]
                  "prompt_template" @{"system" system "user" "{{goal}}" "placeholder" "history"}}]})

(defn start-request
  "The startRequest for WORKFLOW-ID: the goal MESSAGES make, the SYSTEM
  prompt in the inline flow, TOOLS as MCP tools, the metadata naming the
  MODEL-REF and the scope."
  [workflow-id &named system messages tools model-ref project-id namespace-id definition]
  (def mcp (mcp-tools tools))
  (def ns (when namespace-id (rest-namespace-id namespace-id)))
  @{"workflowID" workflow-id
    "clientVersion" "1.0"
    "workflowDefinition" (or definition workflow-definition)
    "goal" (goal messages)
    "workflowMetadata" (json/encode @{"environment" "ide" "client_type" client-type
                                      "projectId" project-id "namespaceId" ns "rootNamespaceId" ns
                                      "selectedModelIdentifier" model-ref})
    "additional_context" @[]
    "clientCapabilities" client-capabilities
    "mcpTools" mcp
    "preapproved_tools" (map |($ "name") mcp)
    "flowConfigSchemaVersion" "v1"
    "flowConfig" (inline-flow-config (system-prompt system messages))})

(defn approval-request "START, a startRequest, asking again with the pending approval granted." [start]
  (copy-object start "goal" "" "additional_context" @[] "approval" @{"approval" @{}}))

(defn action-response "The actionResponse returning a tool's TEXT for REQUEST-ID." [request-id text error]
  @{"actionResponse" @{"requestID" request-id
                       "plainTextResponse" (if error @{"error" text} @{"response" text})}})

(defn create-body
  "The body that creates a workflow: in PROJECT-ID when there is one, else
  in NAMESPACE-ID; the inline flow's goal rides the socket, not this."
  [namespace-id project-id &opt definition]
  @{"workflow_definition" (or definition workflow-definition)
    "environment" "ide"
    "allow_agent_to_request_user" false
    "agent_privileges" @[6]
    "pre_approved_agent_privileges" @[6]
    "requires_duo_cli_enabled" false
    "namespace_id" (when (and namespace-id (not project-id)) namespace-id)
    "project_id" project-id
    "goal" ""})

(defn direct-access-body "The body that asks for a workflow token." [root-namespace-id project-id &opt definition]
  @{"workflow_definition" (or definition workflow-definition)
    "root_namespace_id" (graphql-namespace-id root-namespace-id)
    "project_id" project-id})

(defn settings-body "The group settings the inline MCP flow needs on, and nothing else." []
  @{"experiment_features_enabled" true
    "ai_settings_attributes" @{"duo_agent_platform_enabled" true "duo_workflow_mcp_enabled" true}})

# ---------------------------------------------------- the socket's address

(defn form-encode
  "TEXT as application/x-www-form-urlencoded spells it, the way URLSearchParams does."
  [text]
  (def out @"")
  (each c (string text)
    (cond (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (index-of c (string/bytes "*-._"))) (buffer/push-byte out c)
          (= c 32) (buffer/push out "+")
          (buffer/push out (string/format "%%%02X" c))))
  (string out))

(defn query-string "PAIRS, [[key value] ...] (a nil value left out), as a query string (or a form body)." [pairs]
  (string/join (seq [[k v] :in pairs :unless (nil? v)] (string (form-encode k) "=" (form-encode v))) "&"))

(defn path-segment "TEXT encoded as one URL path segment, as encodeURIComponent does." [text]
  (def out @"")
  (each c (string text)
    (if (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (index-of c (string/bytes "-_.!~*'()")))
      (buffer/push-byte out c)
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

(def- url-peg
  (peg/compile
    ~{:scheme (<- (* (range "az" "AZ") (any (+ (range "az" "AZ" "09") (set "+.-")))))
      :userinfo (* (some (if-not (set "@/") 1)) "@")
      :host (+ (* "[" (<- (some (if-not "]" 1))) "]") (<- (some (if-not (set ":/?#") 1))))
      :port (+ (* ":" (<- :d+)) (constant nil))
      :main (* :scheme "://" (? :userinfo) :host :port (<- (any (if-not (set "?#") 1))))}))

(def default-ports {"http" 80 "https" 443 "ws" 80 "wss" 443 "ssh" 22 "git" 9418})

(defn parse-url
  "{:scheme :host :port :path} of URL (any scheme://), :port nil when it
  names none; nil when it is not one."
  [url]
  (when-let [m (peg/match url-peg (string url))]
    {:scheme (string/ascii-lower (m 0)) :host (m 1) :port (when (m 2) (scan-number (m 2))) :path (m 3)}))

(defn host-port "The host of U (parse-url's), with its port when it is not its scheme's own." [u]
  (string (u :host) (if (and (u :port) (not= (u :port) (default-ports (u :scheme)))) (string ":" (u :port)) "")))

(defn origin-of "URL's origin: scheme://host, with the port when it is not 80 or 443." [url]
  (def u (parse-url url))
  (if u
    (string (u :scheme) "://" (u :host) (if (and (u :port) (not (index-of (u :port) [80 443]))) (string ":" (u :port)) ""))
    url))

(defn socket-url
  "The WebSocket address: the instance's /api/v4/ai/duo_workflows/ws, or the
  root of a Duo Workflow Service host (SERVICE), with the scope in its query."
  [base &named project-id namespace-id model-ref definition service]
  (def base (string/trimr base "/"))
  (def definition (if (nil? definition) workflow-definition definition))
  (def url (if service (string (origin-of base) "/") (string base "/api/v4/ai/duo_workflows/ws")))
  # http is ws, anything else wss
  (def cut (string/find "://" url))
  (def url (string (if (string/has-prefix? "http://" url) "ws://" "wss://") (if cut (string/slice url (+ cut 3)) url)))
  (def ns (when namespace-id (rest-namespace-id namespace-id)))
  (def query (query-string [["project_id" project-id]
                            ["namespace_id" (unless service ns)]
                            ["root_namespace_id" ns]
                            ["user_selected_model_identifier" model-ref]
                            ["workflow_definition" definition]]))
  (if (empty? query) url (string url "?" query)))

(defn socket-headers
  "The handshake headers: the workflow TOKEN, the language server's client
  identity, the instance's origin (ORIGIN), the scope, and EXTRA (the
  service's own) beside them, never over them."
  [token origin &named project-id namespace-id extra]
  (def own @{"authorization" (string "Bearer " token)
             "x-gitlab-client-type" client-type
             "x-gitlab-language-server-version" language-server-version
             "user-agent" (string "unknown/unknown unknown/unknown gitlab-language-server/" language-server-version)
             "origin" (origin-of origin)})
  (when project-id (put own "x-gitlab-project-id" project-id))
  (when namespace-id
    (put own "x-gitlab-namespace-id" (rest-namespace-id namespace-id))
    (put own "x-gitlab-root-namespace-id" (rest-namespace-id namespace-id)))
  (def out @{})
  (eachp [k v] (or extra {})
    (unless (own (string/ascii-lower k)) (put out (string/ascii-lower k) v)))
  (merge-into out own))

# ------------------------------------------------- what the service streams

(defn status-of "The workflow status EVENT carries, wherever it carries it." [event]
  (or (record-string event "status")
      (record-string (record event "workflowStatus") "status")
      (record-string (record event "newCheckpoint") "status")))

(defn context-usage
  "[USED WINDOW]: the agent context occupancy a checkpoint reports, the Chat
  Agent's first, or nil."
  [& sources]
  (defn read-usage [value]
    (def used (get value "total_tokens"))
    (def window (get value "max_tokens"))
    (when (and (dictionary? value) (number? used) (number? window) (>= used 0) (pos? window))
      [(math/round used) (math/round window)]))
  (var found nil)
  (each source sources
    (unless found
      (when-let [usage (record source "agent_context_usage")]
        (set found (or (some |(read-usage (get usage $)) ["Chat Agent" "context_builder"])
                       (some read-usage (values usage)))))))
  found)

(defn checkpoint-entries
  "[ENTRIES] of the ui_chat_log CHECKPOINT-JSON holds: [:text KEY CONTENT],
  [:thinking KEY CONTENT] for an agent's message, [:boundary] for a request
  or a tool; nil when it holds no log."
  [checkpoint-json]
  (def checkpoint (try (json/decode checkpoint-json) ([_] nil)))
  (def log (get-in checkpoint ["channel_values" "ui_chat_log"]))
  (when (indexed? log)
    (def out @[])
    (eachp [index entry] log
      (def kind (record-string entry "message_type"))
      (cond
        (and (= kind "agent") (not (empty? (or (record-string entry "content") ""))))
        (let [reasoning (= "reasoning" (record-string entry "message_sub_type"))
              mid (record-string entry "message_id")]
          (array/push out [(if reasoning :thinking :text)
                           (if mid (string "agent:" mid) (string (if reasoning "reasoning" "agent") ":" index))
                           (record-string entry "content")]))
        (index-of kind ["request" "tool"]) (array/push out [:boundary])))
    [out]))

(defn checkpoint-of
  "{:entries :length :usage} of the checkpoint EVENT carries, or nil when it
  carries none."
  [event]
  (def action (record event "action"))
  (def checkpoint (or (record action "newCheckpoint") (record event "newCheckpoint") (record event "checkpoint")))
  (when checkpoint
    (def inner (record checkpoint "checkpoint"))
    (def direct (or (record-string checkpoint "message") (record-string checkpoint "text")
                    (record-string checkpoint "content")
                    (record-string inner "message") (record-string inner "text")))
    (def usage (context-usage event action checkpoint))
    (def text (record-string checkpoint "checkpoint"))
    (def logged (when text (checkpoint-entries text)))
    (cond direct {:entries [[:text "direct:text" direct]] :length (length direct) :usage usage}
          logged {:entries (logged 0) :length (length text) :usage usage}
          usage {:entries [] :length 0 :usage usage})))

(defn- with-call-id [args request-id]
  (def object (if (dictionary? args) args @{}))
  (if (or (string? (get object "toolCallId")) (string? (get object "tool_call_id")))
    object
    (copy-object object "toolCallId" request-id "tool_call_id" request-id)))

(defn- required-id [request-id name source]
  (or request-id
      (error {:provider-error (string "GitLab Duo Workflow action \"" name "\" missing requestID (keys: "
                                      (string/join (sorted (map string (keys source))) ", ") ")")
              :retryable false})))

(defn action-of
  "[REQUEST-ID NAME ARGS] of the tool action EVENT carries, or nil. An
  action without its requestID fails the round: an answer the service
  cannot match would never resolve, and the model would ask again forever."
  [event]
  (def wrapped (or (record event "action") (record event "workflowAction") (record event "toolCall")))
  (if wrapped
    (unless (record wrapped "newCheckpoint")
      (when-let [name (or (record-string wrapped "name") (record-string wrapped "action")
                          (record-string wrapped "type") (record-string event "actionName"))]
        (def request-id (required-id (or (record-string wrapped "requestID") (record-string wrapped "requestId")
                                         (record-string wrapped "id") (record-string event "requestID")
                                         (record-string event "requestId"))
                                     name wrapped))
        [request-id name (with-call-id (or (record wrapped "args") (record wrapped "arguments") wrapped) request-id)]))
    (some (fn [name]
            (when-let [args (record event name)]
              (def request-id (required-id (or (record-string event "requestID") (record-string event "requestId"))
                                           name event))
              [request-id name (with-call-id args request-id)]))
          ["runMCPTool" "run_mcp_tool"])))

(defn action-tool-call
  "[TOOL ARGUMENTS] the action NAME with ARGS asks for: an MCP call's tool
  under its bare name and its arguments object; another action as itself."
  [name args]
  (if (index-of name ["runMCPTool" "run_mcp_tool"])
    (let [raw (or (record-string args "toolName") (record-string args "tool_name") (record-string args "name") "")
          prefix (string "mcp__" server-name "__")
          tool (if (string/has-prefix? prefix raw) (string/slice raw (length prefix)) raw)
          value (if (has-key? args "args") (get args "args") (get args "arguments"))
          arguments (cond (string? value) (let [d (try (json/decode value) ([_] nil))] (if (dictionary? d) d @{}))
                          (dictionary? value) value
                          @{})]
      [tool arguments])
    [name (copy-object args)]))

(defn step-limit? "Whether MESSAGE is the service's graph-recursion limit." [message]
  (truthy? (string/find "reached its maximum step limit" (string/ascii-lower (string message)))))

(defn generic-failure? "Whether MESSAGE is the service's de-identified catch-all failure." [message]
  (truthy? (string/find "error processing your request in the duo agent platform" (string/ascii-lower (string message)))))

(defn overflow-message
  "What a goal of BYTES says when it is past the byte budget: the core
  reads `prompt is too long' on a 400 as the context overflowing, and evicts."
  [bytes]
  (string "prompt is too long: " bytes " bytes exceeds the GitLab Duo Agent goal byte budget (soft "
          goal-soft-bytes ", hard " goal-hard-bytes ")"))
