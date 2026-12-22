# test-cell-gitlab-duo-agent.janet -- the gitlab-duo-agent cell end to end:
# the paste-only GitLab sign-in, the refresh, the credential order, the
# model discovery, and rounds through provider/stream-once on the Duo
# workflow wire, against one local server standing in for GitLab's REST,
# GraphQL, OAuth and workflow WebSocket.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/sys)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)
(import /nodecode/websocket)
(import /nodecode/organism)
(import /test/stub-http)

(def home (scratch-home "cell-gitlab-duo-agent"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["GITLAB_TOKEN" "GITLAB_DUO_NAMESPACE_ID" "GITLAB_DUO_PROJECT_ID" "GITLAB_DUO_PROJECT_PATH"
         "GITLAB_DUO_WORKFLOW_DEFINITION" "NODECODE_API_KEY" "NODECODE_ENDPOINT"]
  (os/setenv v nil))
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")
(os/setenv "ANTHROPIC_API_KEY" "anthropic-key-never-sent")

# ------------------------------------------------- a GitLab that answers

(def log
  "Everything the stand-in saw, in order: [:http REQ], [:open N REQ],
  [:sent N FRAME], [:closed N]."
  @[])

(def token-answers "What /oauth/token answers next (the last one stays)." @[])
(var socket-count 0)

(defn- workflow-posts []
  (count |(and (= :http ($ 0)) (= "POST" (get-in $ [1 :method])) (= "/api/v4/ai/duo_workflows/workflows" (get-in $ [1 :path])))
         log))

(def models-answer
  {"data" {"aiChatAvailableModels"
           {"pinnedModel" nil
            "defaultModel" {"name" "Claude Sonnet 4.6 - Vertex" "ref" "claude_sonnet_4_6_vertex"}
            "selectableModels" [{"name" "Claude Sonnet 4.6 - Vertex" "ref" "claude_sonnet_4_6_vertex"}
                                {"name" "Claude Opus 4.8" "ref" "claude_opus_4_8"}]}}})

(defn rest-answer
  "What a GitLab with group 9 (acme), its project 77 (acme/app) and two Duo
  models answers REQ."
  [req]
  (def m (req :method))
  (def p (req :path))
  (def ok (fn [body] {:status 200 :headers {"content-type" "application/json"} :body (json/encode body)}))
  (cond
    (= p "/oauth/token")
    (let [a (if (> (length token-answers) 1) (array/remove token-answers 0) (first token-answers))
          a (or a {:status 400 :body {"error" "invalid_grant"}})]
      {:status (a :status) :body (json/encode (a :body))})
    (and (= m "GET") (= p "/api/v4/groups/9/projects")) (ok [{"id" 77 "path_with_namespace" "acme/app"}])
    (and (= m "GET") (= p "/api/v4/groups/9")) (ok {"id" 9 "full_path" "acme"})
    (= m "PUT") (ok {})
    (= p "/api/v4/ai/duo_workflows/direct_access") (ok {"gitlab_rails" {"token" "rails-tok"}})
    (and (= m "POST") (= p "/api/v4/ai/duo_workflows/workflows")) (ok {"id" (+ 554 (workflow-posts))})
    (= p "/api/graphql") (ok models-answer)
    (= m "PATCH") (ok {})
    {:status 404 :body `{"message":"404 Not Found"}`}))

(defn- frame [obj] {"message" obj})

(defn checkpoint
  "A checkpoint frame at STATUS holding the ui_chat_log ENTRIES, each
  [TYPE ID CONTENT SUB]."
  [status & entries]
  (json/encode
    {"newCheckpoint"
     {"status" status
      "checkpoint" (json/encode {"channel_values"
                                 {"ui_chat_log" (seq [[t i c sub] :in entries]
                                                  (merge {"message_type" t}
                                                         (if i {"message_id" i} {}) (if c {"content" c} {})
                                                         (if sub {"message_sub_type" sub} {})))}})}}))

(defn action [request-id tool arguments]
  (json/encode {"requestID" request-id "runMCPTool" {"name" tool "args" arguments}}))

(defn status-frame [status &opt message]
  (json/encode (merge {"workflowStatus" {"status" status} "status" status} (if message {"message" message} {}))))

(def first-log
  [["request" "q1" "what is 1+2?"]
   ["agent" "r1" "Let me compute." "reasoning"]
   ["agent" "a1" "I will evaluate it."]])

(defn script
  "What the service answers frame FRAME on socket N with: a list of texts
  to send, :close among them to close the socket."
  [n frame]
  (def start (frame "startRequest"))
  (def goal (get start "goal"))
  (cond
    (and start (start "approval")) [(checkpoint "FINISHED" ["agent" "ok" "approved and done"])]
    (= goal "approve me") [(status-frame "TOOL_CALL_APPROVAL_REQUIRED") :close]
    (= goal "fail please") [(status-frame "FAILED" "the agent broke")]
    (= goal "say nothing") []
    (= goal "hang up") [(checkpoint "RUNNING" ["agent" "h1" "Half an ans"]) :close]
    (and goal (string/has-prefix? "<|im_start|>" goal))
    [(checkpoint "FINISHED" ["request" "q" "x"] ["agent" "t1" "2+2 is 4."])]
    start [(checkpoint "RUNNING" ;first-log) (action "req-1" "eval" `{"form":"(+ 1 2)"}`)]
    (frame "actionResponse")
    [(checkpoint "FINISHED" ;first-log ["tool" "t1" "3"] ["agent" "a2" "The answer is 3."])]
    []))

(defn- read-head [stream buf]
  (var idx nil)
  (while (nil? (set idx (string/find "\r\n\r\n" buf)))
    (unless (net/read stream 65536 buf) (break)))
  (when idx
    (def head (string/slice buf 0 idx))
    (def rest (buffer/slice buf (+ idx 4)))
    (buffer/clear buf)
    (buffer/push buf rest)
    (def ls (string/split "\r\n" head))
    (def [method target] (string/split " " (first ls)))
    (def headers @{})
    (each l (slice ls 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    (def q (string/find "?" target))
    @{:method method :target target :headers headers
      :path (if q (string/slice target 0 q) target) :query (if q (string/slice target (inc q)) "")}))

(defn- serve-socket [stream buf req]
  (def n (++ socket-count))
  (array/push log [:open n req])
  (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                            "Sec-WebSocket-Accept: " (websocket/accept-key ((req :headers) "sec-websocket-key")) "\r\n\r\n"))
  (def write (fn [bytes] (net/write stream bytes)))
  (def next-message (websocket/message-reader (fn [b] (net/read stream 65536 b)) write buf))
  (var open true)
  (while open
    (def msg (try (next-message) ([_] nil)))
    (unless msg (break))
    (def f (json/decode (string (msg 1))))
    (array/push log [:sent n f])
    (each out (script n f)
      (if (= out :close)
        (do (try (write (websocket/encode-frame :close (buffer/push-byte @"" 3 232))) ([_] nil))
          (set open false))
        (write (websocket/encode-frame :text out)))))
  (array/push log [:closed n]))

(defn- serve-http [stream buf req]
  (def len (or (scan-number (get (req :headers) "content-length" "0")) 0))
  (while (< (length buf) len) (unless (net/read stream 65536 buf) (break)))
  (put req :body (string buf))
  (array/push log [:http req])
  (def r (rest-answer req))
  (stub-http/respond stream r))

(def server (net/listen "127.0.0.1" 0))
(def port (get (net/localname server) 1))
(def url (string "http://127.0.0.1:" port))
(ev/go (fn []
         (try
           (net/accept-loop server
                            (fn [stream]
                              (defer (try (net/close stream) ([_] nil))
                                (def buf @"")
                                (when-let [req (read-head stream buf)]
                                  (if ((req :headers) "sec-websocket-key")
                                    (serve-socket stream buf req)
                                    (serve-http stream buf req))))))
           ([_] nil))))

(defn http-requests [&opt method path]
  (seq [[k r] :in log :when (= k :http)
        :when (or (nil? method) (= method (r :method)))
        :when (or (nil? path) (= path (r :path)))]
    r))
(defn opens [] (seq [e :in log :when (= :open (e 0))] e))
(defn sent [&opt n] (seq [e :in log :when (and (= :sent (e 0)) (or (nil? n) (= n (e 1))))] (e 2)))

# ------------------------------------------------------------ the cell

(def cell (cells/install "gitlab-duo-agent"))
(defn env [] (get-in cells/state [:cells "gitlab-duo-agent" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start [&opt section]
  (config/set-in! ["gitlab-duo-agent"] nil)
  (config/set-in! ["gitlab-duo-agent"] (merge {"gitlab_url" url "namespace_id" "9"} (or section {})))
  (cells/reload-cell "gitlab-duo-agent")
  (def ep (cell-fn "endpoints"))
  (put ep :gitlab url)
  (put ep :idle-seconds 5)
  (put ep :rest-seconds 5)
  (get-in cells/state [:cells "gitlab-duo-agent" :status]))

(defn run [line] (cells/command-answer "gitlab-duo-agent" line nil))
(defn spec [] (get (provider/providers) "gitlab-duo-agent"))

(deftest "the cell installs; it registers the provider, its dialect and omp's fallback row"
  (check (= :loaded (get cell :status)) (get cell :error))
  (check (= :loaded (start)) (get-in cells/state [:cells "gitlab-duo-agent" :error]))
  (def s (spec))
  (check s "gitlab-duo-agent is a provider")
  (check (= "gitlab-duo-agent" (s "sdk")))
  (check (= url (s "base_url")))
  (check (get provider/dialects "gitlab-duo-agent") "its dialect is registered")
  (def row (find |(= "claude_sonnet_4_6_vertex" ($ "id")) (s "models")))
  (check row "omp's fallback row")
  (check (= "gitlab-duo-agent" (row "sdk")) "the row rides the cell's dialect")
  (check (= 1000000 (row "context_window")))
  (check (not (index-of "gitlab-duo-agent" (provider/connected-provider-ids))) "not connected before a sign-in")
  (check (empty? (http-requests)) "a start with no sign-in asks GitLab nothing"))

(deftest "the credential: never another vendor's key; GITLAB_TOKEN when not signed in"
  (check (= "public" (provider/credential "gitlab-duo-agent" (spec))))
  (os/setenv "GITLAB_TOKEN" "glpat-env")
  (check (= "glpat-env" (provider/credential "gitlab-duo-agent" (spec))))
  (check (index-of "gitlab-duo-agent" (provider/connected-provider-ids)))
  (check (string/find "GITLAB_TOKEN is set" ((run "status") :text)))
  (os/setenv "GITLAB_TOKEN" nil))

(deftest "the wire as data: the goal, the ids, the addresses"
  (def goal (cell-fn "goal"))
  (def system-prompt (cell-fn "system-prompt"))
  (def user @{"role" "user" "content" @[@{"type" "text" "text" "what is 1+2?"}]})
  (def call @{"role" "assistant" "content" @[@{"type" "thinking" "text" "hmm"}
                                              @{"type" "text" "text" "I will evaluate it."}
                                              @{"type" "tool_call" "id" "req-1" "name" "eval"
                                                "input" @{"form" "(+ 1 2)" "i" "adding"}}]})
  (def tool-results @{"role" "tool" "content" @[@{"type" "tool_result" "id" "req-1" "name" "eval" "text" "3"}
                                           @{"type" "tool_result" "id" "req-2" "name" "eval"
                                             "text" "no such form" "is_error" true}]})
  (def next-user @{"role" "user" "content" @[@{"type" "text" "text" "and 2+2?"}]})
  (check (= "what is 1+2?" (goal [user])) "a lone turn is its bare text")
  (check (= "base" (system-prompt "base" [user])) "and needs no note")
  (def want (string "<|im_start|>user\nwhat is 1+2?\n<|im_end|>\n"
                    "<|im_start|>assistant\nI will evaluate it.\n<ran eval>{\"form\":\"(+ 1 2)\"}</ran>\n<|im_end|>\n"
                    "<|im_start|>tool\n<ran:result>\n3\n<|im_end|>\n"
                    "<|im_start|>tool\n<ran:result status=error>\nno such form\n<|im_end|>\n"
                    "<|im_start|>user\nand 2+2?\n<|im_end|>"))
  (check (= want (goal [user call tool-results next-user])) (goal [user call tool-results next-user]))
  (check (string/has-prefix? "base\n\nThe task below is a transcript" (system-prompt "base" [user call tool-results next-user])))
  (check (= "gid://gitlab/Group/9" ((cell-fn "graphql-namespace-id") "9")))
  (check (= "acme" ((cell-fn "graphql-namespace-id") "acme")))
  (check (= "9" ((cell-fn "rest-namespace-id") "gid://gitlab/Group/9")))
  (def socket-url (cell-fn "socket-url"))
  (check (= "wss://dws.example/?project_id=7&root_namespace_id=9&user_selected_model_identifier=m&workflow_definition=ambient"
            (socket-url "https://dws.example" :project-id "7" :namespace-id "9" :model-ref "m" :service true)))
  (check (= "ws://gitlab.local:8080/sub/api/v4/ai/duo_workflows/ws?workflow_definition=ambient"
            (socket-url "http://gitlab.local:8080/sub/")))
  (def remote (cell-fn "remote-project-path"))
  (check (= "acme/app" (remote "git@gitlab.com:acme/app.git" "https://gitlab.com")))
  (check (= "acme/app" (remote "https://gitlab.com/acme/app.git" "https://gitlab.com")))
  (check (= "acme/app" (remote "https://host/gitlab/acme/app" "https://host/gitlab")))
  (check (nil? (remote "git@github.com:acme/app.git" "https://gitlab.com")))
  (check (= ["the-code" "st"] ((cell-fn "parse-callback-input") "the-code#st")))
  (check (= ["c" "s"] ((cell-fn "parse-callback-input") "vscode://gitlab.gitlab-workflow/authentication?code=c&state=s"))))

(deftest "/gitlab-duo-agent login answers the address; the pasted redirect signs in"
  (def created (signin/now))
  (array/push token-answers {:status 200 :body {"access_token" "gl-oauth" "refresh_token" "r1"
                                                "expires_in" 7200 "created_at" created}})
  (def a (run "login"))
  (check (a :dialog) "the panel rides along")
  (def text (a :text))
  (def page (find |(string/has-prefix? (string url "/oauth/authorize?") $) (string/split "\n" text)))
  (check page text)
  (def q (signin/query-params page))
  (check (= "36f2a70cddeb5a0889d4fd8295c241b7e9848e89cf9e599d0eed2d8e5350fbf5" (q "client_id")))
  (check (= "vscode://gitlab.gitlab-workflow/authentication" (q "redirect_uri")))
  (check (= "api" (q "scope")))
  (check (= "code" (q "response_type")))
  (check (= "S256" (q "code_challenge_method")))
  (check (= 32 (length (q "state"))) "16 random bytes of state")
  (check (string/find "A sign-in is waiting" ((run "status") :text)))
  (check (string/find "another sign-in" ((run "code vscode://gitlab.gitlab-workflow/authentication?code=x&state=nope") :text)))
  (check (string/find "carries no code" ((run "code vscode://gitlab.gitlab-workflow/authentication?state=nope") :text)))
  (def r (run (string "code vscode://gitlab.gitlab-workflow/authentication?code=the-code&state=" (q "state"))))
  (check (string/find "Code received" (r :text)) (r :text))
  (check (wait-until |(signin/entry "gitlab-duo-agent") 5) "the token is kept")
  (def e (signin/entry "gitlab-duo-agent"))
  (check (= "gl-oauth" (e "access_token")))
  (check (= "r1" (e "refresh_token")))
  (check (= (+ created 7200 -300) (e "expires_at")) "five minutes inside GitLab's grant")
  (def post (first (http-requests "POST" "/oauth/token")))
  (def form (signin/query-params (post :body)))
  (check (= "authorization_code" (form "grant_type")))
  (check (= "the-code" (form "code")))
  (check (= "vscode://gitlab.gitlab-workflow/authentication" (form "redirect_uri")))
  (check (= 128 (length (form "code_verifier"))) "96 random bytes of verifier")
  (check (= (q "code_challenge") (signin/base64url (sys/sha256 (form "code_verifier")))) "the challenge is the verifier's S256")
  (check (index-of "gitlab-duo-agent" (provider/connected-provider-ids)) "connected once signed in")
  # the sign-in looks for the models the account offers
  (check (wait-until |(find |(= "claude_opus_4_8" ($ "id")) ((spec) "models")) 5) "discovery lists the namespace's models")
  (check (nil? (find |(= "Claude Sonnet 4.6 - Vertex" ($ "name")) (filter |(= "claude_opus_4_8" ($ "id")) ((spec) "models")))))
  (check (= 1000000 ((find |(= "claude_opus_4_8" ($ "id")) ((spec) "models")) "context_window")))
  (def gql (json/decode ((last (http-requests "POST" "/api/graphql")) :body)))
  (check (= "gid://gitlab/Group/9" (get-in gql ["variables" "rootNamespaceId"])))
  (check (= "Bearer gl-oauth" (get-in (last (http-requests "POST" "/api/graphql")) [:headers "authorization"])))
  (check (string/find "Models: claude_sonnet_4_6_vertex, claude_opus_4_8" ((run "status") :text))))

(deftest "the listing /models asks for is the namespace's"
  (def [rows err] ((get (spec) "listing") "gitlab-duo-agent" (spec) "gl-oauth"))
  (check (nil? err) err)
  (check (deep= @["claude_sonnet_4_6_vertex" "claude_opus_4_8"] (map |($ "id") rows)))
  (check (= "Claude Opus 4.8" ((rows 1) "display"))))

(deftest "a token about to expire is refreshed, the redirect sent again, and written back"
  (signin/update-entry "gitlab-duo-agent" {"expires_at" (- (signin/now) 5)})
  (def now (signin/now))
  (array/clear token-answers)
  (array/push token-answers {:status 200 :body {"access_token" "new" "refresh_token" "r2" "expires_in" 7200 "created_at" now}})
  (def before (length (http-requests "POST" "/oauth/token")))
  (check (= "new" (provider/credential "gitlab-duo-agent" (spec))))
  (def posts (http-requests "POST" "/oauth/token"))
  (check (= (inc before) (length posts)))
  (check (= "grant_type=refresh_token&client_id=36f2a70cddeb5a0889d4fd8295c241b7e9848e89cf9e599d0eed2d8e5350fbf5&refresh_token=r1&redirect_uri=vscode%3A%2F%2Fgitlab.gitlab-workflow%2Fauthentication"
            ((last posts) :body)) ((last posts) :body))
  (def e (signin/entry "gitlab-duo-agent"))
  (check (= "r2" (e "refresh_token")))
  (check (= (+ now 7200 -300) (e "expires_at")))
  (check (= "new" (provider/credential "gitlab-duo-agent" (spec))) "a fresh token is sent as it is")
  (check (= (inc before) (length (http-requests "POST" "/oauth/token"))) "and not refreshed again"))

(deftest "a refresh GitLab refuses fails the round, saying to sign in again"
  (def kept (signin/entry "gitlab-duo-agent"))
  (signin/update-entry "gitlab-duo-agent" {"expires_at" (- (signin/now) 5)})
  (array/clear token-answers)
  (array/push token-answers {:status 400 :body {"error" "invalid_grant"}})
  (def r (try (provider/credential "gitlab-duo-agent" (spec)) ([e] e)))
  (check (and (dictionary? r) (string/find "could not be refreshed" (r :provider-error))) (string/format "%j" r))
  (check (string/find "token refresh failed: 400" (r :provider-error)) (r :provider-error))
  (check (find |(string/find "could not be refreshed" (string ($ 1))) (organism/standing-notices)) "a standing notice")
  (signin/save "gitlab-duo-agent" kept))

# ------------------------------------------------------------- the rounds

(def tools [{"name" "eval" "description" "Evaluate a form"
             "input_schema" {"type" "object" "properties" {"form" {"type" "string"}} "required" ["form"]}}])

(defn target []
  (def t (provider/target {"provider" "gitlab-duo-agent" "model" "claude_sonnet_4_6_vertex"}))
  (put t "key" (provider/credential "gitlab-duo-agent" (t "spec")))
  t)

(defn round [messages session &opt deltas]
  (provider/stream-once (target) "sys" messages tools (fn [d] (when deltas (array/push deltas d))) :session session))

(def user @{"role" "user" "content" @[@{"type" "text" "text" "what is 1+2?"}]})
(var first-message nil)

(deftest "a round sets the workflow up over REST and folds the socket into a tool call"
  (check (not ((target) "unconfigured")) (string/format "%j" (target)))
  (array/clear log)
  (def deltas @[])
  (def r (round [user] "s1" deltas))
  (set first-message r)
  # the REST setup, in omp's order
  (def calls (seq [x :in (http-requests)] (string (x :method) " " (x :path))))
  (check (deep= @["GET /api/v4/groups/9" "PUT /api/v4/groups/9" "GET /api/v4/groups/9/projects"
                  "POST /api/v4/ai/duo_workflows/direct_access" "POST /api/v4/ai/duo_workflows/workflows"
                  "POST /api/graphql"]
                calls) (string/format "%j" calls))
  (check (all |(= "Bearer new" (get-in $ [:headers "authorization"])) (http-requests)) "the signed-in token on every call")
  (def settings (json/decode ((first (http-requests "PUT")) :body)))
  (check (= true (get-in settings ["ai_settings_attributes" "duo_workflow_mcp_enabled"])))
  (def access (json/decode ((first (http-requests "POST" "/api/v4/ai/duo_workflows/direct_access")) :body)))
  (check (= "gid://gitlab/Group/9" (access "root_namespace_id")))
  (check (= "acme/app" (access "project_id")))
  (def create (json/decode ((first (http-requests "POST" "/api/v4/ai/duo_workflows/workflows")) :body)))
  (check (= "acme/app" (create "project_id")))
  (check (nil? (create "namespace_id")) "a workflow in a project names no namespace")
  (check (= "ambient" (create "workflow_definition")))
  (check (deep= @[6] (create "agent_privileges")))
  # the socket
  (check (= 1 (length (opens))))
  (def [_ _ req] (first (opens)))
  (check (= "/api/v4/ai/duo_workflows/ws" (req :path)))
  (check (= "project_id=77&namespace_id=9&root_namespace_id=9&user_selected_model_identifier=claude_sonnet_4_6_vertex&workflow_definition=ambient"
            (req :query)) (req :query))
  (check (= "Bearer rails-tok" (get-in req [:headers "authorization"])) "the workflow's own token")
  (check (= url (get-in req [:headers "origin"])))
  (check (= "node-websocket" (get-in req [:headers "x-gitlab-client-type"])))
  (check (= "77" (get-in req [:headers "x-gitlab-project-id"])))
  (def start ((first (sent 1)) "startRequest"))
  (check (= "555" (start "workflowID")))
  (check (= "what is 1+2?" (start "goal")))
  (check (= "sys" (get-in start ["flowConfig" "prompts" 0 "prompt_template" "system"])) "the system slot, with no note")
  (check (= "eval" (get-in start ["mcpTools" 0 "name"])))
  (check (= "nodecode" (get-in start ["mcpTools" 0 "serverName"])))
  (check (= true (get-in start ["mcpTools" 0 "isApproved"])))
  (check (deep= @["eval"] (start "preapproved_tools")))
  (check (= "string" (get-in (json/decode (get-in start ["mcpTools" 0 "inputSchema"])) ["properties" "form" "type"])))
  (def meta (json/decode (start "workflowMetadata")))
  (check (= "claude_sonnet_4_6_vertex" (meta "selectedModelIdentifier")))
  (check (= "9" (meta "rootNamespaceId")))
  # the folded message
  (def content (r "content"))
  (check (= "tool_calls" (r "stop_reason")))
  (check (deep= @[@{"type" "thinking" "text" "Let me compute."}
                  @{"type" "text" "text" "I will evaluate it."}
                  @{"type" "tool_call" "id" "req-1" "name" "eval" "input" @{"form" "(+ 1 2)"}}]
                content) (string/format "%j" content))
  (check (find |(and (= "thinking" ($ "kind")) (= "Let me compute." ($ "text"))) deltas) "reasoning streams")
  (check (find |(and (= "tool_call" ($ "kind")) (= "eval" ($ "name"))) deltas) "the call streams")
  (check (= "gitlab-duo-agent" (r :dialect)))
  (check (empty? (http-requests "PATCH")) "a workflow waiting on a tool is not stopped"))

(deftest "the next round answers the tool on the same socket and reads on"
  (def before (length (http-requests)))
  (def r (round [user @{"role" "assistant" "content" (first-message "content")}
                 @{"role" "tool" "content" @[@{"type" "tool_result" "id" "req-1" "name" "eval" "text" "3"}]}]
                "s1"))
  (check (= before (length (http-requests))) "no REST call: the workflow was waiting")
  (check (= 1 (length (opens))) "no new socket")
  (def response ((last (sent 1)) "actionResponse"))
  (check (= "req-1" (response "requestID")))
  (check (= "3" (get-in response ["plainTextResponse" "response"])))
  (check (= "stop" (r "stop_reason")))
  (check (deep= @[@{"type" "text" "text" "The answer is 3."}] (r "content")) (string/format "%j" (r "content")))
  (check (empty? (http-requests "PATCH")) "a finished workflow needs no stop"))

(deftest "a user message after the result abandons the workflow for a fresh one with the transcript"
  (def r1 (round [user] "s2"))
  (check (= "tool_calls" (r1 "stop_reason")))
  (def waiting (get-in (last (sent)) ["startRequest" "workflowID"]))
  (def r2 (round [user @{"role" "assistant" "content" (r1 "content")}
                  @{"role" "tool" "content" @[@{"type" "tool_result" "id" "req-1" "name" "eval" "text" "3"}]}
                  @{"role" "user" "content" @[@{"type" "text" "text" "and 2+2?"}]}]
                 "s2"))
  (check (wait-until |(find |(string/has-suffix? (string "/workflows/" waiting) ($ :path)) (http-requests "PATCH")) 5)
         "the abandoned workflow is stopped")
  (check (= "{\"status_event\":\"stop\"}" ((last (http-requests "PATCH")) :body)))
  (def start ((last (sent)) "startRequest"))
  (check (not= waiting (start "workflowID")) "a fresh workflow")
  (check (string/find "<ran eval>{\"form\":\"(+ 1 2)\"}</ran>" (start "goal")) (start "goal"))
  (check (string/find "<ran:result>\n3\n" (start "goal")))
  (check (string/has-suffix? "<|im_start|>user\nand 2+2?\n<|im_end|>" (start "goal")))
  (check (string/has-prefix? "sys\n\nThe task below is a transcript"
                             (get-in start ["flowConfig" "prompts" 0 "prompt_template" "system"])))
  (check (deep= @[@{"type" "text" "text" "2+2 is 4."}] (r2 "content")))
  (check (= "stop" (r2 "stop_reason"))))

(deftest "an approval the service asks for is granted on a new socket"
  (def n (length (opens)))
  (def r (round [@{"role" "user" "content" @[@{"type" "text" "text" "approve me"}]}] "s3"))
  (check (= (+ n 2) (length (opens))) "a second socket")
  (def again ((last (sent)) "startRequest"))
  (check (deep= @{"approval" @{}} (again "approval")))
  (check (= "" (again "goal")))
  (check (deep= @[@{"type" "text" "text" "approved and done"}] (r "content"))))

(deftest "a failed workflow fails the round with the service's words, and is stopped"
  (def patches (length (http-requests "PATCH")))
  (def r (try (round [@{"role" "user" "content" @[@{"type" "text" "text" "fail please"}]}] "s4") ([e] e)))
  (check (and (dictionary? r) (= "the agent broke" (r :provider-error))) (string/format "%j" r))
  (check (= 422 (r :status)))
  (check (not (r :retryable)) "omp has retried already")
  (check (wait-until |(> (length (http-requests "PATCH")) patches) 5) "the workflow is stopped"))

(deftest "a silent socket is given up on: once on a fresh workflow, then the round ends"
  (def ep (cell-fn "endpoints"))
  (put ep :idle-seconds 0.5)
  (def posts (length (http-requests "POST" "/api/v4/ai/duo_workflows/workflows")))
  (def n (length (opens)))
  (def r (try (round [@{"role" "user" "content" @[@{"type" "text" "text" "say nothing"}]}] "s6") ([e] e)))
  (put ep :idle-seconds 5)
  (check (= (+ n 2) (length (opens))) "one restart")
  (check (= (+ posts 2) (length (http-requests "POST" "/api/v4/ai/duo_workflows/workflows"))) "on a fresh workflow")
  (check (= "GitLab Duo went silent before its reply was finished" (get r :provider-error)) (string/format "%j" r))
  (check (not (r :retryable)) "the cell tried again already")
  (check (wait-until |(>= (length (filter |(string/find (string "/workflows/" (+ 554 posts 2)) ($ :path))
                                         (http-requests "PATCH"))) 1) 5)
         "the last workflow is stopped too"))

(deftest "a socket that closes before the workflow is done is a cut, not an answer"
  (def r (try (round [@{"role" "user" "content" @[@{"type" "text" "text" "hang up"}]}] "s7") ([e] e)))
  (check (= "the connection closed before the reply was finished" (get r :provider-error)) (string/format "%j" r))
  (check (get r :retryable)))

(deftest "/gitlab-duo-agent: its panel, models, an unknown verb, logout"
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "Signed in to GitLab" (p :text)))
  (check (= 5 (length (get-in p [:dialog "rows"] (get-in p [:dialog :rows] [])))) (string/format "%j" (p :dialog)))
  (check (string/has-prefix? "/gitlab-duo-agent has no choice named “frobnicate”: it takes " ((run "frobnicate") :text)))
  (check (string/find "Looking for the models" ((run "models") :text)))
  # a workflow waiting on a tool is stopped by the sign-out
  (round [user] "s5")
  (def waiting (get-in (last (sent)) ["startRequest" "workflowID"]))
  (check (string/find "Signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "gitlab-duo-agent")))
  (check (wait-until |(find |(string/has-suffix? (string "/workflows/" waiting) ($ :path)) (http-requests "PATCH")) 5)
         "the waiting workflow is stopped")
  (check (string/find "Not signed in" ((run "models") :text)))
  (check (string/find "No sign-in is waiting" ((run "code abc") :text))))

(deftest "stopping the cell takes the provider and its dialect back"
  (cells/unload-cell "gitlab-duo-agent")
  (check (nil? (get provider/registered-providers "gitlab-duo-agent")))
  (check (nil? (get provider/dialects "gitlab-duo-agent"))))

(try (net/close server) ([_] nil))
(finish)
