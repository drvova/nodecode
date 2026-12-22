# workflow.janet -- the gitlab-duo-agent dialect: a Duo workflow run as one
# round. Loaded after wire.janet in the gitlab-duo-agent cell.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-gitlab-duo-agent in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT): workflow.lisp, itself ported from
# oh-my-pi's ai/src/providers/gitlab-duo-workflow.ts (the REST setup, the
# socket loop, the checkpoint fold, the restarts, the session kept across a
# tool call) and catalog/src/discovery/gitlab-duo-workflow.ts (which
# namespace a workflow runs in, which models it offers). See NOTICE.
#
# One round, as provider/stream-once has a dialect with a wire of its own
# run it: the request goes in, its events fold into the assistant message.
# For a fresh round that is:
#
#   the namespace   the configured one, else the configured project's root,
#                   else the root of the session directory's GitLab remote,
#                   else the first top-level group (Duo-enabled first);
#                   kept per account and directory, found again once when
#                   it stops working
#   its settings    the agent platform, MCP and experiment flags turned on
#                   once per account (best effort: it needs a maintainer)
#   a project       the configured one, the remote's, else the latest one
#                   the token can develop in: the ambient flow needs one
#   direct access   a workflow token, and the service host when GitLab
#                   hands the socket to the Duo Workflow Service directly
#   a workflow      created empty; its goal rides the socket
#   the models      the namespace's pinned model outranks the picker's
#   the socket      the startRequest, then frames until a tool call (the
#                   socket is kept for the tool's result), the end, or a
#                   failure
#
# A round that ended on a tool call left its workflow waiting on the
# socket: the next round, finding that call's result in its history,
# answers it there (actionResponse) and goes on reading. A user message
# after the result, or a result that never came, abandons the workflow for
# a fresh one whose goal carries the whole conversation.
#
# Restarts on a fresh workflow, each bounded as omp bounds it: the socket
# silent for the idle window (once), the service's step limit (4), a
# workflow that stopped advancing (2), the service's catch-all failure (1).
# An approval the service asks for is granted on a new socket.

(def max-step-limit-restarts 4)
(def max-generic-retries 1)
(def max-stall-restarts 2)
(def max-attempts 12)

(def stall-message
  "GitLab Duo Agent stopped making progress (the workflow's visible history did not advance after multiple restarts).")

(defn- provider-failure [detail &named status retryable]
  {:provider-error detail :status status
   :retryable (if (nil? retryable) false retryable)})

# ------------------------------------------------------------------ REST

(defn gitlab
  "One GitLab request with TOKEN: {:status :json :headers :text}; :status is
  nil when the request never got an answer. Never raises."
  [method url token &opt body]
  (def r (try (http/request {:method method :url url :timeout (endpoints :rest-seconds)
                             :headers {"authorization" (string "Bearer " token)
                                       "content-type" "application/json"
                                       "accept" "application/json"}
                             :body (when body (json/encode body))})
           ([e] {:error (if (= e "deadline expired") (string "no answer in " (endpoints :rest-seconds) " s") (string e))})))
  (if (r :error)
    {:status nil :text (r :error) :headers {}}
    (let [text (or (r :body) "")]
      {:status (r :status) :headers (or (r :headers) {}) :text text
       :json (unless (empty? text) (try (json/decode text) ([_] nil)))})))

(defn ok? [status] (and (number? status) (<= 200 status 299)))

(defn api "PATH under the instance BASE, its install path kept." [base path]
  (string (string/trimr base "/") path))

(defn graphql "The data of one GraphQL QUERY, or nil." [base token query variables]
  (def r (gitlab "POST" (api base "/api/graphql") token @{"query" query "variables" variables}))
  (when (ok? (r :status)) (r :json)))

# -------------------------------------------------------- which namespace

(defn- root-of [value]
  (or (record value "root_namespace") (record value "rootNamespace")
      (record value "root_ancestor") (record value "rootAncestor")))

(defn- id-or-path [value]
  (or (text-id (get value "id")) (text-id (get value "full_path")) (text-id (get value "fullPath"))))

(defn explicit-root "The root namespace VALUE, a project or a namespace, names explicitly, or nil." [value]
  (when (dictionary? value)
    (or (text-id (get value "root_namespace_id"))
        (text-id (get value "rootNamespaceId"))
        (if-let [root (root-of value)]
          (id-or-path root)
          (when-let [ns (record value "namespace")] (explicit-root ns))))))

(defn root-id "The root namespace a group or project VALUE belongs to, its own id the last resort." [value]
  (when (dictionary? value)
    (or (text-id (get value "root_namespace_id"))
        (text-id (get value "rootNamespaceId"))
        (when-let [root (root-of value)] (id-or-path root))
        (when-let [ns (record value "namespace")] (or (root-id ns) (id-or-path ns)))
        (id-or-path value))))

(defn namespace-path [value]
  (when (dictionary? value)
    (or (text-id (get value "full_path")) (text-id (get value "fullPath")) (text-id (get value "path")))))

(defn override-candidate
  "The configured NAMESPACE-ID as a candidate, its root and path read from the group when it reads."
  [base token namespace-id]
  (def rest-id (or (let [n (rest-namespace-id namespace-id)] (when (digits? n) n))))
  (or (when rest-id
        (def r (gitlab "GET" (api base (string "/api/v4/groups/" (path-segment rest-id))) token))
        (when (ok? (r :status))
          {:root (or (root-id (r :json)) namespace-id) :path (namespace-path (r :json)) :source :override}))
      {:root namespace-id :source :override}))

(def project-root-query
  `query nodecode_gitlabDuoWorkflowProjectRootNamespace($fullPath: ID!) {
  project(fullPath: $fullPath) {
    namespace {
      id
      rootAncestor { id }
    }
  }
}`)

(defn project-root
  "The root namespace PROJECT, an id or a path, belongs to: from its REST
  record, else GraphQL's rootAncestor by its full path."
  [base token project]
  (def r (gitlab "GET" (api base (string "/api/v4/projects/" (path-segment project))) token))
  (def rest (when (ok? (r :status)) (r :json)))
  (def full-path (or (when (dictionary? rest) (or (text-id (get rest "path_with_namespace")) (text-id (get rest "fullPath"))))
                     (when (string/find "/" project) project)))
  (or (explicit-root rest)
      (when full-path
        (explicit-root (record (record (graphql base token project-root-query @{"fullPath" full-path}) "data")
                               "project")))))

(defn- read-file [path] (when (util/file? path) (try (slurp path) ([_] nil))))

(defn git-config-text
  "The .git/config of the repository DIRECTORY is in, walking up; a linked
  worktree's remotes are its common directory's."
  [directory]
  (var dir (util/resolve-path directory (os/cwd)))
  (var out nil)
  (var done false)
  (while (not done)
    (def dot-git (util/path-join dir ".git"))
    (cond
      (and (util/dir? dot-git) (util/file? (util/path-join dot-git "config")))
      (do (set out (read-file (util/path-join dot-git "config"))) (set done true))
      (util/file? dot-git)
      (when-let [pointer (read-file dot-git)
                 m (peg/match ~(* (any (if-not "gitdir:" 1)) "gitdir:" (any (set " \t")) (<- (some (if-not (set "\r\n") 1)))) pointer)]
        (def git-dir (let [g (string/trim (m 0))] (if (util/absolute? g) g (util/path-join dir g))))
        (def common (when-let [c (read-file (util/path-join git-dir "commondir"))] (string/trim c)))
        (set out (or (when (and common (not (empty? common)))
                       (read-file (util/path-join (if (util/absolute? common) common (util/path-join git-dir common)) "config")))
                     (read-file (util/path-join git-dir "config"))))
        (set done true)))
    (def parent (util/dirname dir))
    (when (or (= parent dir) (empty? parent)) (set done true))
    (set dir parent))
  out)

(defn remote-urls "The url of every [remote \"...\"] section of CONFIG-TEXT." [config-text]
  (var in-remote false)
  (def urls @[])
  (each line (string/split "\n" (string config-text))
    (def section (peg/match ~(* (any (set " \t")) "[" (<- (some (if-not "]" 1))) "]") line))
    (if section
      (set in-remote (truthy? (peg/match ~(* "remote" (some (set " \t")) "\"" (some (if-not "\"" 1)) "\"" -1)
                                         (string/trim (section 0)))))
      (when in-remote
        (when-let [m (peg/match ~(* (any (set " \t")) "url" (any (set " \t")) "=" (any (set " \t")) (<- (any 1))) line)]
          (array/push urls (string/trim (m 0)))))))
  urls)

(defn remote-project-path "The project path of the remote URL when it is on BASE's host, else nil." [url base]
  (def u (parse-url url))
  (def [host path port-free]
    (if u
      [(host-port u) (u :path) (= "ssh" (u :scheme))]
      (if-let [m (peg/match ~(* (? (* (some (if-not "@" 1)) "@")) (<- (some (if-not ":" 1))) ":" (<- (some 1)) -1) url)]
        [(m 0) (m 1) true]
        [nil nil nil])))
  (def b (parse-url base))
  (when (and host path b)
    (def base-host (host-port b))
    (def base-path (string/trim (b :path) "/"))
    (defn bare [h] (first (string/split ":" h)))
    (def same-host (if port-free
                     (= (string/ascii-lower (bare host)) (string/ascii-lower (bare base-host)))
                     (= (string/ascii-lower host) (string/ascii-lower base-host))))
    (when same-host
      (var project (string/triml path "/"))
      (when (and (not (empty? base-path))
                 (or (= project base-path) (string/has-prefix? (string base-path "/") project)))
        (set project (string/slice project (length base-path))))
      (set project (string/trim project "/"))
      (when (and (> (length project) 4) (= ".git" (string/ascii-lower (string/slice project -5))))
        (set project (string/slice project 0 -5)))
      (when (string/find "/" project) project))))

(defn group-candidates
  "Every top-level group the token belongs to, Duo-enabled ones first, the
  pages GitLab names followed (50 at most)."
  [base token]
  (def found @[])
  (var page "1")
  (var n 0)
  (while (and page (< n 50))
    (++ n)
    (def r (gitlab "GET" (api base (string "/api/v4/groups?top_level_only=true&per_page=100&order_by=name&sort=asc&page="
                                          (form-encode page)))
                   token))
    (if (and (ok? (r :status)) (indexed? (r :json)))
      (do
        (each group (r :json)
          (when-let [root (root-id group)]
            (array/push found {:root root :path (namespace-path group) :source :group
                               :preferred (or (= true (get group "duo_features_enabled"))
                                              (= true (get group "duo_core_features_enabled")))})))
        (set page (let [next (get-in r [:headers "x-next-page"])]
                    (when (and (string? next) (not (empty? (string/trim next)))) (string/trim next)))))
      (set page nil)))
  # a stable sort: the preferred first, each side in GitLab's order
  [;(filter |($ :preferred) found) ;(filter |(not ($ :preferred)) found)])

(defn select-namespace
  "The first candidate RESOLVE accepts, in omp's order: the configured
  namespace (read from GitLab when ENRICH), the configured project's root,
  the session directory's remote's root, the top-level groups. Nil when none."
  [base token resolve &named namespace-id project cwd enrich]
  (or (when namespace-id
        (resolve (if enrich (override-candidate base token namespace-id) {:root namespace-id :source :override})))
      (when project
        (when-let [root (project-root base token project)]
          (resolve {:root root :project-path (when (string/find "/" project) project) :source :project})))
      (when-let [remote (when cwd (some |(remote-project-path $ base) (remote-urls (or (git-config-text cwd) ""))))]
        (when-let [root (project-root base token remote)]
          (resolve {:root root :project-path remote :source :remote})))
      (some resolve (group-candidates base token))))

# ------------------------------------------------ the models a namespace offers

(defn available-models "The namespace ROOT's aiChatAvailableModels, or nil." [base token root]
  (record (record (graphql base token available-models-query @{"rootNamespaceId" (graphql-namespace-id root)}) "data")
          "aiChatAvailableModels"))

(defn model-refs
  "[[REF NAME] ...] AVAILABLE offers: the pinned model alone, else the
  selectable ones, else the default."
  [available]
  (defn ref [value]
    (when-let [r (text-id (get value "ref"))]
      [r (or (text-id (get value "name")) r)]))
  (def pinned (ref (record available "pinnedModel")))
  (def selectable (filter identity (map ref (let [s (get available "selectableModels")] (if (indexed? s) s [])))))
  (cond pinned [pinned]
        (not (empty? selectable)) selectable
        (when-let [d (ref (record available "defaultModel"))] [d])))

(defn discover-models
  "The models the first namespace with any offers: omp's model discovery."
  [base token &named namespace-id project cwd]
  (select-namespace base token
                    (fn [candidate] (let [refs (model-refs (available-models base token (candidate :root)))]
                                      (unless (empty? (or refs [])) refs)))
                    :namespace-id namespace-id :project project :cwd cwd))

# ---------------------------------------------------------- the account's state

(def accounts
  "Account key -> @{:selection :settings}: the namespace found and the
  settings ensured, per token, instance and session directory."
  @{})

(defn account-key [token base cwd]
  (string (string/slice (util/sha256-hex token) 0 16) " " base " " (or cwd "")))

(defn account [token base cwd]
  (def k (account-key token base cwd))
  (or (accounts k) (let [a @{}] (put accounts k a) a)))

(defn ensure-settings
  "Turn on the group's agent platform, MCP and experiment flags; => whether
  the answer was definitive (anything but a network failure or a 5xx)."
  [base token rest-namespace]
  (def r (gitlab "PUT" (api base (string "/api/v4/groups/" (path-segment rest-namespace))) token (settings-body)))
  (and (number? (r :status)) (< (r :status) 500)))

(defn discover-project
  "{:id :path} of the latest project in REST-NAMESPACE, else of any, the
  token can develop in; nil when there is none."
  [base token rest-namespace]
  (some (fn [path]
          (def r (gitlab "GET" (api base path) token))
          (def j (r :json))
          (def first-one (when (and (ok? (r :status)) (indexed? j) (not (empty? j))) (j 0)))
          (def pid (when (dictionary? first-one) (text-id (get first-one "id"))))
          (def ppath (when (dictionary? first-one) (text-id (get first-one "path_with_namespace"))))
          (when (and pid ppath) {:id pid :path ppath}))
        [(string "/api/v4/groups/" (path-segment rest-namespace)
                 "/projects?include_subgroups=true&per_page=1&min_access_level=30&order_by=last_activity_at&sort=desc")
         "/api/v4/projects?membership=true&per_page=1&min_access_level=30&order_by=last_activity_at&sort=desc"]))

(defn numeric-project-id "The numeric id of PROJECT-PATH, or nil." [base token project-path]
  (def r (gitlab "GET" (api base (string "/api/v4/projects/" (path-segment project-path))) token))
  (when (and (ok? (r :status)) (dictionary? (r :json))) (text-id (get (r :json) "id"))))

(defn refusal
  "The provider error for the setup call WHAT that GitLab answered R to."
  [what r]
  (def status (r :status))
  (def j (r :json))
  (def message (when (dictionary? j) (or (text-id (get j "message")) (text-id (get j "error")))))
  (provider-failure
    (cond (nil? status) (string "GitLab Duo Workflow " what " failed: " (r :text))
          message (string "GitLab Duo Workflow " what " failed with HTTP " status ": " message)
          (string "GitLab Duo Workflow " what " failed with HTTP " status))
    :status status
    :retryable (if status (provider/retryable-status? status) true)))

(defn direct-access
  "{:token :base :headers :service}: the workflow's credential, and the Duo
  Workflow Service host when GitLab hands the socket to it."
  [base token root project definition]
  (def r (gitlab "POST" (api base "/api/v4/ai/duo_workflows/direct_access") token
                 (direct-access-body root project definition)))
  (unless (ok? (r :status)) (error (refusal "direct_access" r)))
  (def j (or (r :json) {}))
  (def rails (record j "gitlab_rails"))
  (def service (record j "duo_workflow_service"))
  (def str (fn [o k] (when (dictionary? o) (let [v (get o k)] (when (and (string? v) (not (empty? v))) v)))))
  (def workflow-token (or (str rails "token") (str service "token") (str j "duo_workflow_access_token")
                          (str j "workflow_token") (str j "token") (str j "access_token") (str j "jwt")))
  (def service-base (str service "base_url"))
  (def service? (and (nil? (str rails "token")) (truthy? service-base)))
  (unless workflow-token
    (error (provider-failure "GitLab Duo Workflow direct_access did not return credentials")))
  {:token workflow-token
   :base (when service?
           (string/trimr (if (peg/match ~(* (+ "http" "HTTP") (? (set "sS")) "://") service-base)
                           service-base (string "https://" service-base)) "/"))
   :headers (when service? (tabseq [[k v] :pairs (or (record service "headers") {}) :when (string? v)] k v))
   :service service?})

(defn create-workflow "The id of a new, empty workflow." [base token namespace project definition]
  (def r (gitlab "POST" (api base "/api/v4/ai/duo_workflows/workflows") token
                 (create-body namespace project definition)))
  (unless (ok? (r :status)) (error (refusal "create" (merge r {:json nil}))))
  (def j (or (r :json) {}))
  (or (when (dictionary? j) (text-id (or (get j "id") (get j "workflow_id") (get j "workflowId"))))
      (error (provider-failure (string "GitLab Duo Workflow create response missing workflow id (HTTP " (r :status) ")")))))

(defn stop-workflow "Ask GitLab to stop WORKFLOW-ID; never raises." [base token workflow-id]
  (try (gitlab "PATCH" (api base (string "/api/v4/ai/duo_workflows/workflows/" (path-segment workflow-id))) token
               @{"status_event" "stop"})
    ([_] nil)))

# ------------------------------------------------------------------ the socket

(defn open-socket
  "A workflow socket to URL with the handshake HEADERS, connected:
  @{:client :events}, every event arriving on :events as [:message TEXT],
  [:close CODE] or [:error TEXT]."
  [url headers]
  (def c (try (websocket/connect url :headers headers :timeout (endpoints :idle-seconds))
           ([e]
             (error (provider-failure
                      (cond (and (dictionary? e) (e :websocket-refused))
                            (string "GitLab Duo Workflow WebSocket error: " (e :websocket-refused)
                                    (if (util/blank? (e :body)) "" (string ": " (util/truncate (e :body) 300))))
                            (and (dictionary? e) (string/find "no answer" (string (e :websocket-error))))
                            (string "GitLab Duo Workflow WebSocket did not open in " (endpoints :idle-seconds) " s")
                            (dictionary? e) (string "GitLab Duo Workflow WebSocket error: " (or (e :websocket-error) (string/format "%j" e)))
                            (string "GitLab Duo Workflow WebSocket error: " e))
                      :retryable true)))))
  (def events (ev/chan 4096))
  (def s @{:client c :events events})
  (ev/spawn
    (try
      (forever
        (def m (websocket/receive c))
        (if m
          (ev/give events [:message (string (m 1))])
          (do (ev/give events [:close (c :close-code)]) (break))))
      ([e] (try (ev/give events [:error (string e)]) ([_] nil)))))
  s)

(defn socket-send "Send OBJECT on SOCKET as one JSON text frame." [socket object]
  (websocket/send (socket :client) (json/encode object)))

(defn socket-end "Close SOCKET, never raising." [socket]
  (when socket (try (websocket/close (socket :client)) ([_] nil))))

(defn next-event
  "The next event on SOCKET, or nil after the idle window of silence. A
  cancelled turn unwinds from here."
  [socket]
  (def [ok v] (try [true (ev/with-deadline (endpoints :idle-seconds) (ev/take (socket :events)))] ([e] [false e])))
  (cond ok v
        (= v "deadline expired") nil
        (error v)))

# ------------------------------------------------------------ one round's fold

(def sessions
  "Session key -> the workflow left waiting on its socket for a tool's
  result, per instance, model and conversation."
  @{})

(defn session-key [base model session-id] (string base " " model " " (or session-id "")))

(defn- digest [text] (string/slice (util/sha256-hex text) 0 16))

(defn- end-blocks
  "Close the text and thinking spans: what streams next is a new block."
  [fold]
  (when (fold :text-open) (put fold :ended-text true))
  (when (fold :thinking-open) (put fold :ended-thinking true))
  (put fold :text-open false)
  (put fold :thinking-open false))

(defn- emit-segment
  "Stream TEXT as the answer (KIND :text) or as reasoning (:thinking): a new
  block after a closed one starts on a blank line, the one string a message
  carries for each."
  [fold kind text]
  (var text text)
  (if (= kind :text)
    (do (unless (fold :text-open)
          (put fold :blocks (inc (fold :blocks)))
          (when (fold :ended-text) (set text (string "\n\n" text))))
      (put fold :thinking-open false)
      (put fold :text-open true)
      ((fold :emit) [:text text]))
    (do (unless (fold :thinking-open)
          (put fold :blocks (inc (fold :blocks)))
          (when (fold :ended-thinking) (set text (string "\n\n" text))))
      (put fold :text-open false)
      (put fold :thinking-open true)
      ((fold :emit) [:thinking text]))))

(defn fold-checkpoint
  "Stream what the checkpoint snapshot ENTRIES says that this conversation
  has not heard yet. Every checkpoint repeats the whole log, so an agent
  message streams only what grew since it was last seen, and one seen at
  the same turn position under another id streams nothing."
  [fold entries len usage]
  (when usage (put fold :usage usage))
  (put fold :last-length len)
  (var turn 0)
  (def contents (fold :contents))
  (def signatures (fold :signatures))
  (each entry entries
    (if (= :boundary (entry 0))
      (do (end-blocks fold) (++ turn))
      (let [[kind key content] entry
            previous (contents key)
            hash (digest content)
            signature (string turn " " kind " " hash)
            content-signature (string turn " content " hash)
            duplicate (and (nil? previous) (or (signatures signature) (signatures content-signature)))
            rewrote (and previous (not (string/has-prefix? previous content)) (not= previous content))
            delta (cond (or duplicate rewrote) ""
                        previous (string/slice content (length previous))
                        content)]
        (put contents key content)
        (put signatures signature true)
        (put signatures content-signature true)
        (unless (empty? delta)
          (when (and (fold :active-key) (not= (fold :active-key) key) (nil? previous))
            (end-blocks fold))
          (emit-segment fold kind delta)
          (put fold :active-key key))))))

(defn- stalled?
  "Whether this tool boundary's checkpoint is byte for byte the size of the
  last one's: the service re-sending a state that did not advance."
  [fold]
  (def session (fold :session))
  (def len (fold :last-length))
  (when (and session len)
    (def same (= len (session :boundary-length)))
    (put session :boundary-length len)
    same))

(defn fold-message
  "Fold one socket message TEXT; => :continue, or how the socket's run
  ends: :terminal, :failed, :approval, :action, :step-limit,
  :retryable-error, :stalled."
  [fold text]
  (def event (try (json/decode text) ([_] nil)))
  (if (not (dictionary? event))
    :continue
    (let [status (status-of event)]
      (when-let [c (checkpoint-of event)] (fold-checkpoint fold (c :entries) (c :length) (c :usage)))
      (cond
        (index-of status ["PLAN_APPROVAL_REQUIRED" "TOOL_CALL_APPROVAL_REQUIRED"])
        (do (put fold :approval status) :approval)
        (index-of status ["INPUT_REQUIRED" "FINISHED"])
        (do (put fold :finish "stop") :terminal)
        (index-of status ["FAILED" "STOPPED"])
        (let [message (or (record-string event "error") (record-string event "message") status)]
          (put fold :failure message)
          (cond (and (= status "FAILED") (step-limit? message)) :step-limit
                (and (= status "FAILED") (generic-failure? message)) :retryable-error
                :failed))
        (let [action (action-of event)]
          (cond (nil? action) :continue
                (stalled? fold) :stalled
                (let [[request-id name args] action
                      [tool arguments] (action-tool-call name args)]
                  (end-blocks fold)
                  ((fold :emit) [:tool request-id tool arguments])
                  (put fold :finish "tool_calls")
                  (when-let [s (fold :session)] (put s :pending request-id))
                  :action)))))))

(defn run-socket
  "Send START (a startRequest) or RESUME (actionResponses) on SOCKET and
  fold what comes back until the run ends; => how it ended, as fold-message
  says, or :closed, or :timeout. The socket is closed unless the run ends on
  a tool call, whose result goes back on it."
  [socket fold &named start resume]
  (if resume
    (each response resume (socket-send socket response))
    (socket-send socket @{"startRequest" start}))
  (var result nil)
  (while (nil? result)
    (def event (next-event socket))
    (case (get event 0)
      :close (set result (if (fold :approval) :approval :closed))
      :error (do (socket-end socket)
               (error (provider-failure (string "GitLab Duo Workflow WebSocket error: " (event 1)) :retryable true)))
      :message (let [r (fold-message fold (event 1))]
                 (case r
                   :continue nil
                   :action (set result :action)
                   (do (socket-end socket) (set result r))))
      (do (socket-end socket) (set result :timeout))))
  result)

# ------------------------------------------------------------------ the dialect

(defn end-sessions
  "Close every workflow waiting on a tool and ask GitLab to stop it: a
  sign-out, a stop."
  []
  (def held (values sessions))
  (table/clear sessions)
  (each s held
    (socket-end (s :socket))
    (ev/spawn (stop-workflow (s :base) (s :token) (s :workflow-id)))))

(defn- tool-result
  "[TEXT ERROR INDEX] of the last tool result for REQUEST-ID in MESSAGES, or nil."
  [messages request-id]
  (var found nil)
  (eachp [i m] messages
    (when (and (dictionary? m) (= "tool" (m "role")) (indexed? (m "content")))
      (each b (m "content")
        (when (and (dictionary? b) (= request-id (b "id")))
          (def text (string (or (b "text") "")))
          (set found [text (or (truthy? (b "is_error")) (string/has-prefix? "ERROR" text)) i])))))
  found)

(defn- steered?
  "Whether a user spoke after the message at INDEX: the service has no way
  to hear it in a running workflow."
  [messages index]
  (truthy? (find |(and (dictionary? $) (index-of ($ "role") ["user" "developer"])) (slice messages (inc index)))))

(defn configured
  "The section's KEY when it is set, else the first of omp's ENV variables that is."
  [key & env]
  (def v (settings key))
  (if (and (string? v) (not (empty? (string/trim v))))
    (string/trim v)
    (get (signin/env-key env) 1)))

(defn- session-cwd [session-id]
  (when session-id
    (try (get (store/session (organism/store) session-id) "cwd") ([_] nil))))

(defn prepare-workflow
  "Everything a fresh workflow in the namespace SELECTION needs: settings,
  project, direct access, the workflow, the start request."
  [base token selection &named definition project-path project-id cwd system messages tools model]
  (def root (selection :root))
  (def rest-namespace (rest-namespace-id root))
  (def create-namespace (or (selection :path) rest-namespace))
  (def acct (account token base cwd))
  (unless (acct :settings)
    (when (ensure-settings base token rest-namespace) (put acct :settings true)))
  (def discovered (when (and (nil? project-path) (nil? project-id))
                    (if (selection :project-path)
                      {:path (selection :project-path)}
                      (discover-project base token rest-namespace))))
  (def id-path (and project-id (string/find "/" project-id)))
  (def path (or project-path (when id-path project-id) (get discovered :path)))
  (def numeric (or (when (and project-id (not id-path)) project-id) (get discovered :id)))
  (def rest-project (or project-path project-id (get discovered :path)))
  (def socket-project (or numeric (when path (numeric-project-id base token path))))
  (def connection (direct-access base token root rest-project definition))
  (def workflow-id (create-workflow base token create-namespace rest-project definition))
  (def available (available-models base token root))
  (def model-ref (or (text-id (get (record available "pinnedModel") "ref")) model))
  (def tools (if (= "none" (when-let [c ((provider/controls) :tool-choice)] (string/ascii-lower c))) [] tools))
  @{:root root :rest-namespace rest-namespace :create-namespace create-namespace
    :rest-project rest-project :socket-project socket-project :connection connection
    :workflow-id workflow-id :model-ref model-ref
    :start (start-request workflow-id :system system :messages messages :tools tools :model-ref model-ref
                          :project-id socket-project :namespace-id rest-namespace :definition definition)})

(defn open-workflow-socket "The socket SETUP's workflow runs on, START its start request." [base setup start]
  (def connection (setup :connection))
  (open-socket (socket-url (or (connection :base) base)
                           :project-id (setup :socket-project)
                           :namespace-id (setup :rest-namespace)
                           :model-ref (setup :model-ref)
                           :definition (start "workflowDefinition")
                           :service (connection :service))
               (socket-headers (connection :token) base
                               :project-id (setup :socket-project)
                               :namespace-id (setup :rest-namespace)
                               :extra (connection :headers))))

(defn- failure
  "The provider error a failed workflow ends the round with: the goal's
  overflow when it was past the soft budget (the core evicts on it), else
  the service's own words, which the core does not retry: omp has retried
  already."
  [fold overflow &opt message]
  (if overflow
    (provider-failure overflow :status 400)
    (provider-failure (or message (fold :failure) "GitLab Duo Workflow failed") :status 422)))

(def namespace-failure
  "GitLab Duo Workflow runtime namespace resolution failed: Unable to find a GitLab Duo Workflow namespace. Set GITLAB_DUO_NAMESPACE_ID to a root namespace or GITLAB_DUO_PROJECT_ID to a GitLab project.")

(defn duo-request
  "The dialect's :request: what a round asks for, kept for its send. The
  body is what went on the socket, filled in as it goes."
  [system messages tools t]
  @{:url (string (string/trimr (or (get-in t ["spec" "base_url"]) (gitlab-url)) "/") "/api/v4/ai/duo_workflows/ws")
    :headers @{}
    :body ""
    :duo {:system system :messages messages :tools tools}})

(defn duo-folder
  "The dialect's :folder: it takes the events duo-send feeds it -- [:text
  S] [:thinking S] [:tool ID NAME ARGUMENTS] [:usage USED] [:finish REASON]
  -- streams them on as deltas, and answers the message they make."
  [on-delta]
  (def text @"")
  (def reasoning @"")
  (var reasoning-seen false)
  (def calls @[])
  (var stop nil)
  (var used nil)
  {:on-event
   (fn [e]
     (case (e 0)
       :text (do (buffer/push text (e 1)) (on-delta {"kind" "text" "index" 0 "text" (e 1)}))
       :thinking (do (set reasoning-seen true) (buffer/push reasoning (e 1))
                   (on-delta {"kind" "thinking" "index" 0 "text" (e 1)}))
       :tool (let [[_ request-id name arguments] e
                   i (inc (length calls))]
               (array/push calls @{"type" "tool_call" "id" request-id "name" name "input" arguments})
               (on-delta {"kind" "tool_call" "index" i "name" name "id" request-id})
               (on-delta {"kind" "tool_input" "index" i "text" (json/encode arguments)}))
       :usage (set used (e 1))
       :finish (set stop (e 1))))
   :result
   (fn []
     (def content @[])
     (when reasoning-seen (array/push content @{"type" "thinking" "text" (string reasoning)}))
     (unless (empty? text) (array/push content @{"type" "text" "text" (string text)}))
     (array/concat content calls)
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or used 0) "output_tokens" 0 "cache_read" 0 "cache_write" 0}})})

(defn duo-send
  "The dialect's :send: one round on the Duo Workflow Service. Resume the
  workflow waiting on this round's tool result, else run a fresh one with
  the conversation as its goal; ON-EVENT takes what duo-folder folds."
  [req t on-event session-id]
  (def {:system system :messages messages :tools tools} (req :duo))
  (def messages (or messages []))
  (def token (t "key"))
  (def base (string/trimr (or (get-in t ["spec" "base_url"]) (gitlab-url)) "/"))
  (def model (t "model"))
  (def key (session-key base model session-id))
  (def held-session (sessions key))
  (def fold @{:contents (if held-session (held-session :contents) @{})
              :signatures (if held-session (held-session :signatures) @{})
              :blocks 0 :emit on-event})
  (defn sent [object] (put req :body (json/encode object)))
  (defn drop [&opt stop]
    (when-let [held (sessions key)]
      (put sessions key nil)
      (socket-end (held :socket))
      (when stop (let [wid (held :workflow-id)] (ev/spawn (stop-workflow base token wid))))))
  (defn answer []
    (when-let [u (fold :usage)] (on-event [:usage (u 0)]))
    # none when the socket closed before the workflow said it was done: a cut
    (on-event [:finish (fold :finish)])
    {:status 200 :headers {}})
  (var answered nil)
  # --- a workflow waiting on this round's tool result ---------------------
  (when held-session
    (def found (when (held-session :pending) (tool-result messages (held-session :pending))))
    (if (and found (not (steered? messages (found 2))))
      (let [[text err] found
            response (action-response (held-session :pending) text err)]
        (sent response)
        (put held-session :pending nil)
        (put fold :session held-session)
        (def outcome (try (run-socket (held-session :socket) fold :resume [response])
                       ([e] (drop true) (error e))))
        (case outcome
          :action (set answered (answer))
          # the fresh workflow below carries the result in its goal
          :stalled (drop true)
          :failed (do (drop) (error (failure fold nil)))
          :terminal (do (drop) (set answered (answer)))
          (do (drop (index-of outcome [:closed :timeout])) (set answered (answer)))))
      # a steer, or a call whose result never came: the service cannot hear
      # either in the running workflow
      (drop true)))
  (if answered
    answered
    # --- a fresh workflow ------------------------------------------------
    (let [definition (or (configured :workflow-definition "GITLAB_DUO_WORKFLOW_DEFINITION") workflow-definition)
          namespace-id (configured :namespace-id "GITLAB_DUO_NAMESPACE_ID")
          # the section's project is an id, or a path when it has a slash;
          # omp's variables name each, and discovery reads the id first
          section-project (configured :project)
          project-path (or (when (and section-project (string/find "/" section-project)) section-project)
                           (get (signin/env-key ["GITLAB_DUO_PROJECT_PATH"]) 1))
          project-id (or (when (and section-project (not (string/find "/" section-project))) section-project)
                         (get (signin/env-key ["GITLAB_DUO_PROJECT_ID"]) 1))
          project (or project-id project-path)
          explicit (or namespace-id project)
          cwd (session-cwd session-id)
          acct (account token base cwd)
          cached (unless explicit (acct :selection))
          resolve (fn [candidate] (when (candidate :root) candidate))]
      (defn select []
        (or (select-namespace base token resolve :namespace-id namespace-id :project project :cwd cwd :enrich true)
            (error (provider-failure namespace-failure :status 422))))
      (defn prepared [selection]
        (prepare-workflow base token selection :definition definition :project-path project-path
                          :project-id project-id :cwd cwd :system system :messages messages :tools tools
                          :model model))
      (def setup
        (if cached
          (try (prepared cached)
            ([_]
              # the namespace this account used stopped working: find it once more
              (put acct :selection nil)
              (let [selection (select)]
                (def s (prepared selection))
                (put acct :selection selection)
                s)))
          (let [selection (select)]
            (def s (prepared selection))
            (unless explicit (put acct :selection selection))
            s)))
      (var workflow-id (setup :workflow-id))
      (var start (setup :start))
      (def bytes (length (start "goal")))
      (def overflow (when (>= bytes goal-soft-bytes) (overflow-message bytes)))
      (when (>= bytes goal-hard-bytes)
        # not sent: the transport fails a goal this size nearly always
        (stop-workflow base token workflow-id)
        (error (failure fold overflow)))
      (var result :closed)
      (var settled false)
      (var timeout-restarted false)
      (var step-restarts 0)
      (var generic-retries 0)
      (var stall-restarts 0)
      (defn fresh []
        (stop-workflow base token workflow-id)
        (set workflow-id (create-workflow base token (setup :create-namespace) (setup :rest-project) definition))
        (set start (copy-object start "workflowID" workflow-id)))
      # Every way out but a tool call or the service's own end leaves the
      # workflow running with no one to answer it: stop it.
      (defn abandon []
        (put sessions key nil)
        (when-let [s (fold :session)] (socket-end (s :socket)))
        (def wid workflow-id)
        (ev/spawn (stop-workflow base token wid)))
      (try
        (do
          (var attempts 0)
          (var going true)
          (while (and going (< attempts max-attempts))
            (++ attempts)
            (def socket (open-workflow-socket base setup start))
            (def held @{:workflow-id workflow-id :start start :socket socket :base base :token token
                        :contents (fold :contents) :signatures (fold :signatures)})
            (put fold :session held)
            (put sessions key held)
            (sent @{"startRequest" start})
            (set result (run-socket socket fold :start start))
            (cond
              (= result :approval)
              (do (set start (approval-request start)) (put fold :approval nil))
              (and (= result :timeout) (not timeout-restarted))
              (do (set timeout-restarted true) (fresh))
              (and (= result :step-limit) (< step-restarts max-step-limit-restarts))
              (do (++ step-restarts) (fresh))
              (and (= result :stalled) (< stall-restarts max-stall-restarts))
              (do (++ stall-restarts) (fresh))
              (and (= result :retryable-error) (< generic-retries max-generic-retries))
              (do (++ generic-retries) (put fold :failure nil) (fresh))
              (set going false)))
          (set settled true))
        ([e] (abandon) (error e)))
      (unless (and settled (index-of result [:action :terminal]))
        (put sessions key nil)
        (when-let [s (fold :session)] (socket-end (s :socket)))
        (stop-workflow base token workflow-id))
      (case result
        :action (answer)
        :terminal (do (put sessions key nil) (answer))
        :failed (error (failure fold overflow))
        :retryable-error (error (failure fold overflow))
        :step-limit (error (failure fold overflow))
        :stalled (error (failure fold overflow stall-message))
        # silent twice over: said, and not asked a third time
        :timeout (error (provider-failure "GitLab Duo went silent before its reply was finished"))
        (answer)))))

(def dialect
  "The gitlab-duo-agent wire, as provider/register-dialect takes one."
  {:request duo-request :folder duo-folder :send duo-send})
