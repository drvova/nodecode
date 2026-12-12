# api.janet -- the gateway's HTTP routes: what a client with no image of
# its own (the web cell's page, a shell in another process) reads and
# changes over the operator's Bearer token.
#
# SPDX-License-Identifier: MIT
#
# Upstream's gateway.lisp, files.lisp and control.lisp route families,
# ported where this port has the subsystem behind them:
#   /api/gateway/sessions        GET the directory in fork-tree order; POST
#                                mints a session standing by (its first
#                                prompt makes it durable)
#   .../sessions/ID              GET its detail; DELETE it and every session
#                                under it (?dry_run=1 says what would go)
#   .../sessions/ID/title        POST names it ("" gives back the prompt's line)
#   .../sessions/ID/model|effort POST pins its target (and the default)
#   .../sessions/ID/export       GET its file (?format=markdown: to read)
#   .../sessions/ID/files        its folder: listed, read, found, uploaded
#   .../sessions/ID/images/KEY   a picture a prompt was sent with, or a
#                                look's file
#   .../sessions/ID/evict        POST folds history out of the context
#   .../sessions/ID/request|timeline  (control.janet)
#   /api/gateway/sessions/prune|search
#   /api/gateway/target, models, model, slash, folder, identity, logs, cells
# A route answers JSON, or the gateway's refusal {error: {code, message}}.
# control.janet adds the timeline, /request, activity, service, the
# generations' plan and edits, the index and session file import;
# backup.janet the backups and profiles; hub.janet the cells hub;
# import/route.janet /api/import.  Routes upstream serves for what this port
# has not (transcription, which is the channel kit's) are not registered:
# they answer 404, which the page reads as "not here".
#
# Retention: none of its own.  Deletion appends a session.deleted fact
# naming the sessions; the store's index drops them, their lines stay in
# the append-only log.

(import ./util)
(import ./json)
(import ./store)
(import ./paths)
(import ./config)
(import ./organism)
(import ./turn)
(import ./cells)
(import ./provider)
(import ./checkpoint)
(import ./context)
(import ./gateway)
(import ./registry)
(import ./rows)
(import ./image/media)
(import ./http)
(import ./secrets)
(import ./account)
(import ./generations)
(import ./boot)
(import ./side)
(import ./control)
(import ./hub)

(def- route gateway/route)
(def- response gateway/response)
(def- error-response gateway/error-response)
(def- refuse gateway/refuse)
(def- request-json gateway/request-json)

(defn- st [] (organism/store))

(defn- query-integer
  "Positive integer query parameter NAME of REQ, or nil when absent; a
  refusal when it is not one."
  [req name]
  (when-let [v (get-in req [:query name])]
    (def n (scan-number v))
    (unless (and (int? n) (pos? n)) (refuse 400 "invalid_request" (string name " must be positive")))
    n))

(defn- flag? [req name] (index-of (get-in req [:query name]) ["1" "true"]))

(defn- method [req] (req :method))

(defn- one-line
  "TEXT on one line: every run of white space one space, trimmed."
  [text]
  (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " (string/replace-all "\r" " " (string/replace-all "\n" " " (string text)))))) " "))

(defn- clip [text n]
  (if (> (length text) n) (string/slice text 0 n) text))

(defn- standby [sid] (get-in gateway/state [:standby sid]))

# ------------------------------------------------------------- the directory

(defn- events-of [sid] (store/session-events (st) sid))

(defn- prompt-line
  "The first line that says something of SID's first prompt, or nil."
  [events]
  (when-let [ev (find |(and (= "turn.input_committed" ($ "type"))
                            (not (index-of (get-in $ ["payload" "disposition"]) ["attached" "limit"]))
                            (not= "wake" (get-in $ ["payload" "kind"])))
                      events)]
    (find |(not (util/blank? $)) (util/lines (or (get-in ev ["payload" "message"]) "")))))

(defn- message-count [events]
  (count |(or (and (= "turn.input_committed" ($ "type"))
                   (not (index-of (get-in $ ["payload" "disposition"]) ["attached" "limit"])))
              (= "turn.assistant_message_completed" ($ "type")))
         events))

(defn- newest-ending [events]
  (var out nil)
  (each e events (when (index-of (e "type") ["turn.completed" "turn.failed" "turn.cancelled"]) (set out (e "type"))))
  out)

(defn- relation
  "How a directory row hangs under its parent: inherited (a fork, which
  composes the parent's history), detached (a node spawned from another
  that begins fresh), nil for a session that began on its own."
  [s]
  (cond (nil? (s "parent")) nil
        (s "anchor-turn-id") "inherited"
        "detached"))

(defn- entry-json [s depth lanes fork]
  (def events (events-of (s :id)))
  (def title (s "title"))
  @{"id" (s :id)
    "relation" (or (relation s) :null)
    "source" :null
    "title" (or title :null)
    "prompt" (or (prompt-line events) :null)
    "semantic_summary" @{"title" (or title :null)}
    "created_at" (or (s :created-at) "")
    "updated_at" (or (s :updated-at) "")
    "working_directory" (or (s "cwd") "")
    "parent_id" (or (s "parent") :null)
    "message_count" (message-count events)
    "depth" depth
    "lanes" lanes
    "fork" fork
    "waits" (if (= "turn.failed" (newest-ending events)) @{"why" "failed"} :null)})

(defn session-tree-order
  "SESSIONS (newest activity first) in fork-tree order: a child session
  follows its parent one lane deeper. Returns [[session depth lanes fork]...]."
  [sessions]
  (def ids (tabseq [s :in sessions] (s :id) true))
  (def children @{})
  (each s sessions
    (when-let [p (s "parent")]
      (when (ids p) (array/push (or (children p) (do (put children p @[]) (children p))) s))))
  (def out @[])
  (defn emit [s depth lanes fork]
    (array/push out [s depth lanes fork])
    (def kids (or (children (s :id)) []))
    (eachp [i k] kids
      (emit k (inc depth) [;lanes (< (inc i) (length kids))] true)))
  (each s sessions
    (unless (and (s "parent") (ids (s "parent"))) (emit s 0 [] false)))
  out)

(defn- session-json [s]
  (def out @{"session_id" (s :id) "cwd" (s "cwd") "parent" (or (s "parent") :null)
             "created_at" (s :created-at)})
  (when-let [a (s "anchor-turn-id")]
    (put out "anchor_turn_id" a)
    (put out "anchor_log_position" (or (s "fork_cursor") :null)))
  out)

(defn- standby-json [sid]
  (def sb (or (standby sid) {}))
  @{"session_id" sid "cwd" (or (sb :cwd) "") "parent" (or (sb :parent) :null) "standby" true})

(defn resolve-session-cwd
  "CWD as a session's created fact carries it: absolute, `~` the home, a
  relative path under this process's folder, `.` and `..` read by the text."
  [cwd]
  (def raw (util/trim (or cwd "")))
  (def base (os/cwd))
  (def path (cond (index-of raw ["" "."]) base
                  (= raw "~") (util/expand-home "~")
                  (string/has-prefix? "~/" raw) (util/expand-home raw)
                  (util/absolute? raw) raw
                  (util/path-join base raw)))
  (if (string/has-prefix? "/" path)
    (let [steps @[]]
      (each step (string/split "/" path)
        (cond (index-of step ["" "."]) nil
              (= step "..") (array/pop steps)
              (array/push steps step)))
      (string "/" (string/join steps "/")))
    path))

(defn folder-refusal
  "Why no session can work in PATH (resolved), or nil."
  [path]
  (case (os/stat path :mode)
    :directory nil
    nil (string "there is no folder at " path)
    (string path " is a file, not a folder")))

(defn- target-refusal
  "Why PROVIDER cannot serve a turn, or nil."
  [provider-name]
  (when provider-name
    (def t (provider/target {"provider" provider-name "model" "x"}))
    (when (nil? (t "spec"))
      (string "no provider named " provider-name " is configured"))))

(defn- mint
  "POST /api/gateway/sessions: a session minted standing by."
  [req]
  (def body (request-json req))
  (def id (body "session_id"))
  (unless (and (string? id) (not (empty? id)))
    (refuse 400 "invalid_request" "session_id must be a non-empty string"))
  (when (or (store/session (st) id) (standby id))
    (refuse 409 "duplicate_session" "session already exists"))
  (def parent (body "parent"))
  (def anchor (body "anchor_turn_id"))
  (when (and parent (not (string? parent))) (refuse 400 "invalid_request" "parent must be a session id"))
  (when (and parent (nil? (store/session (st) parent)))
    (refuse 404 "unknown_session" "session does not exist"))
  (when (and anchor (or (nil? parent) (not (checkpoint/known-turn? (st) parent anchor))))
    (refuse 400 "invalid_anchor" (string "turn " anchor " is not a turn of " (or parent "no parent"))))
  # A fork that names no turn is anchored at its parent's current head
  # (upstream's standby-session), so it carries the history it forks.
  (def anchor (or anchor (when parent (checkpoint/head-turn-id (st) parent))))
  (def cwd
    (if (or (body "cwd") (nil? parent))
      (let [p (resolve-session-cwd (body "cwd"))]
        (when-let [why (folder-refusal p)] (refuse 400 "no_folder" why))
        p)
      ((store/session (st) parent) "cwd")))
  (def target (tabseq [k :in ["provider" "model" "effort"] :when (body k)] k (body k)))
  (each [k v] (pairs target)
    (unless (and (string? v) (not (empty? v)))
      (refuse 400 "invalid_request" "provider, model and effort are non-empty strings when given")))
  (when-let [why (target-refusal (target "provider"))] (refuse 400 "unknown_provider" why))
  (when-let [why (side/effort-refusal (target "effort"))]
    (refuse 400 "effort_unsupported" why))
  (put-in gateway/state [:standby id]
          @{:cwd cwd :parent parent :anchor anchor :kind "client"
            :pin (unless (empty? target)
                   (let [t (provider/target target)]
                     @{"provider" (t "provider") "model" (t "model") "effort" (target "effort")}))})
  (def out (standby-json id))
  (unless (empty? target) (put out "target" target))
  out)

(defn- descendants
  "SID and every session under it, parents first."
  [sid]
  (def all (store/sessions (st)))
  (def out @[sid])
  (var i 0)
  (while (< i (length out))
    (def p (out i))
    (each s all (when (= p (s "parent")) (array/push out (s :id))))
    (++ i))
  out)

(defn delete-plan
  "What deleting SID takes: {sessions turns events}, or a refusal while a
  turn runs in one of them."
  [sid]
  (unless (store/session (st) sid) (refuse 404 "unknown_session" "session does not exist"))
  (def ids (descendants sid))
  (when-let [busy (find |(turn/running-turn $) ids)]
    (refuse 409 "turn_running" (string "a turn is running in " busy ": cancel or await it first")))
  (def turns @{})
  (var events 0)
  (each id ids
    (each e (events-of id)
      (++ events)
      (when (e "turn_id") (put turns (e "turn_id") true))))
  @{"sessions" ids "turns" (length turns) "events" events})

(defn delete-sessions!
  "Delete SID and every session under it. Returns the plan."
  [sid]
  (def plan (delete-plan sid))
  (store/append (st) nil "session.deleted" @{"sessions" (plan "sessions")})
  plan)

(route "/api/gateway/sessions"
       (fn [req]
         (case (method req)
           "GET" (let [limit (query-integer req "limit")
                       all (store/sessions (st))
                       cut (if (and limit (> (length all) limit)) (array/slice all 0 limit) all)]
                   (seq [[s depth lanes fork] :in (session-tree-order cut)] (entry-json s depth lanes fork)))
           "POST" (mint req)
           (error-response 405 "method_not_allowed" "unsupported session control operation"))))

(route "sessions/*"
       (fn [req sid]
         (case (method req)
           "GET" (cond
                   (store/session (st) sid) (session-json (store/session (st) sid))
                   (standby sid) (standby-json sid)
                   (error-response 404 "unknown_session" "session does not exist"))
           "DELETE" (if (flag? req "dry_run") (delete-plan sid) (delete-sessions! sid))
           (error-response 405 "method_not_allowed" "unsupported session control operation"))))

# ------------------------------------------------------------- naming

(defn set-title!
  "Name SID TITLE, one line of at most 64 characters; \"\" gives back the
  name its first prompt makes. Returns the name now in effect."
  [sid title]
  (def t (clip (one-line title) 64))
  (store/append (st) sid "session.titled" @{"title" t})
  (def named (or ((store/session (st) sid) "title") ""))
  (unless (empty? named)
    (organism/publish @{"type" "session_titled" "session_id" sid "title" named} nil))
  named)

(route "title"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "title is a POST"))
         (def title ((request-json req) "title"))
         (unless (string? title) (refuse 400 "invalid_request" "title must be a string"))
         (if (standby sid)
           (error-response 409 "nothing_to_name" "the session has no prompt yet: it is named once it has one")
           @{"session_id" sid "title" (set-title! sid title)})))

# ------------------------------------------------------------- the target

(defn- default-chosen? []
  (def dm (or (config/get-in ["general" "default_model"]) {}))
  (truthy? (or (dm "provider") (dm "model") (config/get-in ["provider"]) (config/get-in ["model"])
               (os/getenv "NODECODE_PROVIDER") (os/getenv "NODECODE_MODEL"))))

(defn- pin-of
  "SID's own pin {provider model effort}, durable or standing by."
  [sid]
  (cond
    (nil? sid) {}
    (standby sid) (or ((standby sid) :pin) {})
    (let [s (store/session (st) sid)]
      (if s {"provider" (s "provider") "model" (s "model") "effort" (s "effort")} {}))))

(defn- endpoint-of [t]
  (when-let [spec (t "spec")] (or (spec "endpoint") (spec "base_url"))))

(defn target-json
  "The target SID's next turn binds, as GET /api/gateway/target answers it:
  the gateway default's when SID is nil, or with AIM-PROVIDER/AIM-MODEL and
  no session, that target over the default."
  [sid &opt aim-provider aim-model]
  (def pin (pin-of sid))
  (def aim (if (and (nil? sid) (or aim-provider aim-model))
             {"provider" aim-provider "model" aim-model} {}))
  (def t (provider/target (merge (tabseq [[k v] :pairs pin :when v] k v)
                                 (tabseq [[k v] :pairs aim :when v] k v))))
  (def d (provider/target))
  (def running (when sid (turn/running-turn sid)))
  @{"provider" (or (t "provider") :null)
    "model" (or (t "model") :null)
    "unconfigured" (and (not (pin "provider")) (not (pin "model")) (empty? aim) (not (default-chosen?)))
    "default" (if (default-chosen?) @{"provider" (or (d "provider") :null) "model" (or (d "model") :null)} :null)
    "pin" (if (or (pin "provider") (pin "model"))
            @{"provider" (or (pin "provider") :null) "model" (or (pin "model") :null)} :null)
    "effort" (or (t "effort") :null)
    "efforts" (filter |(not= "off" $) (side/effort-choices))
    "running" (if running @{"effort" (or (t "effort") :null)} :null)
    "refusal" (cond (nil? (t "provider")) "no provider is chosen: pick a model"
                    (nil? (t "spec")) (string "no provider named " (t "provider") " is configured")
                    (nil? (t "model")) "no model is chosen: pick a model"
                    :null)
    "endpoint" (or (endpoint-of t) :null)})

(route "/api/gateway/target"
       (fn [req]
         (def q (req :query))
         (target-json (q "session_id") (q "provider") (q "model"))))

(defn- broadcast-model-changed [&opt sid]
  (def p @{"type" "model_changed"})
  (when sid (put p "session_id" sid))
  (organism/publish p nil))

(defn- set-default! [provider-name model effort]
  (def dm (table ;(kvs (or (config/get-in ["general" "default_model"]) {}))))
  (when provider-name (put dm "provider" provider-name))
  (when model (put dm "model" model))
  (when effort (put dm "effort" effort))
  (config/set-in! ["general" "default_model"] dm))

(defn- pin! [sid pin]
  (if (standby sid)
    (put (standby sid) :pin pin)
    (store/append (st) sid "session.model_selected" pin)))

(route "model"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "model is a POST"))
         (def body (request-json req))
         (def p (body "provider"))
         (def m (body "model"))
         (each v [p m]
           (unless (or (nil? v) (and (string? v) (not (empty? v))))
             (refuse 400 "invalid_request" "provider and model must be non-empty strings")))
         (when-let [why (target-refusal p)] (refuse 400 "unknown_provider" why))
         (def old (pin-of sid))
         (pin! sid @{"provider" p "model" m "effort" (old "effort")})
         (def [ok why] (if (or p m) (try (do (set-default! p m nil) [true nil]) ([e] [false (string e)])) [nil nil]))
         (broadcast-model-changed sid)
         (def out @{"session_id" sid "selected_provider" (or p :null) "selected_model" (or m :null)})
         (when (not (nil? ok)) (put out "shared_config" (if ok "saved" "failed")))
         (when why (put out "shared_config_error" why))
         out))

(route "effort"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "effort is a POST"))
         (def effort ((request-json req) "effort"))
         (unless (or (nil? effort) (string? effort))
           (refuse 400 "invalid_request" "effort must be a string or null"))
         (when-let [why (side/effort-refusal effort)]
           (refuse 400 "effort_unsupported" why))
         (def old (pin-of sid))
         (pin! sid @{"provider" (old "provider") "model" (old "model") "effort" effort})
         (when effort (set-default! nil nil effort))
         (broadcast-model-changed sid)
         (target-json sid)))

(defn- model-json []
  (def t (provider/target))
  @{"provider" (or (t "provider") :null) "model" (or (t "model") :null)
    "endpoint" (or (endpoint-of t) :null)
    "refusal" (if (and (t "provider") (nil? (t "spec")))
                (string "no provider named " (t "provider") " is configured") :null)
    "auxiliary" (let [[p m effort configured] (side/auxiliary-model)]
                  (if configured @{"provider" p "model" m "effort" (or effort :null)} :null))})

(route "/api/gateway/model"
       (fn [req]
         (case (method req)
           "GET" (model-json)
           "POST" (let [body (request-json req)
                        p (body "provider") m (body "model") ep (body "endpoint")]
                    (each v [p m ep]
                      (unless (or (nil? v) (and (string? v) (not (empty? v))))
                        (refuse 400 "invalid_request" "provider, model, and endpoint must be non-empty strings")))
                    (unless (or p m ep)
                      (refuse 400 "invalid_request" "at least one of provider, model, endpoint is required"))
                    (when-let [why (target-refusal p)] (refuse 400 "unknown_provider" why))
                    (def [ok why] (try (do (set-default! p m nil)
                                         (when ep
                                           (def lane (or p ((provider/target) "provider")
                                                         (refuse 400 "invalid_request" "an endpoint needs a provider")))
                                           (config/set-in! ["providers" lane "base_url"] ep))
                                         [true nil])
                                    ([e] (if (and (dictionary? e) (e :refusal)) (error e) [false (string e)]))))
                    (broadcast-model-changed)
                    (def out (model-json))
                    (put out "shared_config" (if ok "saved" "failed"))
                    (when why (put out "shared_config_error" why))
                    out)
           (error-response 405 "method_not_allowed" "model is a GET or a POST"))))

(route "/api/gateway/models"
       (fn [req]
         (def models @[])
         (def ps @[])
         (each [p spec] (sort-by first (pairs (provider/providers)))
           (each m (or (get spec "models") [])
             (def id (if (dictionary? m) (m "id") m))
             (when (string? id)
               (def row @{"provider" p "model" id})
               (when (and (dictionary? m) (m "name")) (put row "name" (m "name")))
               (when (and (dictionary? m) (m "context")) (put row "context" (m "context")))
               (array/push models row)))
           (def key (try (provider/credential p spec) ([_] nil)))
           (def base (or (get spec "base_url") ""))
           (def refusal (target-refusal p))
           (def row @{"id" p "connected" (and (string? key) (not= key "public")) "listable" (truthy? (get spec "models"))
                      "local" (truthy? (or (string/find "127.0.0.1" base) (string/find "localhost" base)))
                      "ready" (nil? refusal)})
           (when refusal (put row "refusal" refusal))
           (array/push ps row))
         @{"models" models "unlisted" @[] "providers" ps "offers" @[]}))

# ------------------------------------------------------------- slash

(defn context-slash-answer
  "/context for SID with ARGS: the readout and the breakdown a shell draws
  (context/context-answer), over the session's standing prompt, tools and
  target."
  [sid args]
  (unless (and (string? sid) (store/session (st) sid))
    (refuse 400 "invalid_request" "context needs a session: session_id names one"))
  (def s (turn/session sid))
  (def t (turn/session-target sid))
  (context/context-answer (st) sid args
                          :system (context/compose-system s) :tools (turn/tool-specs s)
                          :running (turn/running-turn sid)
                          :about (when (t "model") (string (t "provider") "/" (t "model")
                                                           (if (t "effort") (string " · " (t "effort")) "")))))

(route "/api/gateway/slash"
       (fn [req]
         (case (method req)
           "GET" @{"commands" (seq [[n c] :in (sort-by first (pairs (cells/state :commands)))]
                                @{"name" n "description" (or (c :description) "") "session" true})}
           "POST" (let [body (request-json req)
                        line (body "line")]
                    (unless (and (string? line) (not (empty? (util/trim line))))
                      (refuse 400 "invalid_request" "line must be a non-empty string"))
                    (def text (string/triml (util/trim line) "/"))
                    (def i (string/find " " text))
                    (def name (if i (string/slice text 0 i) text))
                    (def args (if i (util/trim (string/slice text (inc i))) ""))
                    # /context is the organism's own (upstream's headless arm): its
                    # estimate and the window read this store, which a shell holds not.
                    (when (and (= name "context") (not (get-in cells/state [:commands name])))
                      (break (context-slash-answer (body "session_id") args)))
                    (unless (get-in cells/state [:commands name])
                      (refuse 400 "unknown_command" (string "no command /" name)))
                    (def [ok v] (try [true (cells/run-command name args (body "session_id"))] ([e] [false e])))
                    (unless ok (refuse 400 "command_failed" (string v)))
                    @{"text" (if (string? v) v (string/format "%j" v))})
           (error-response 405 "method_not_allowed" "slash is a GET or a POST"))))

# ------------------------------------------------------------- lanes

(route "/api/gateway/lanes"
       (fn [req]
         (case (method req)
           "GET" @{"lanes" (seq [l :in (cells/state :lanes)]
                             @{"name" (l :name) "sigil" (l :sigil) "description" (l :description)})}
           "POST" (let [name ((request-json req) "lane")]
                    (unless (cells/find-composer-lane name)
                      (refuse 400 "invalid_request" "lane must name a registered lane"))
                    (try @{"rows" (seq [[t d] :in (cells/composer-lane-rows name)] @{"text" t "detail" d})}
                      ([e] @{"rows" @[] "error" (string e)})))
           (error-response 405 "method_not_allowed" "lanes is a GET or a POST"))))

# ------------------------------------------------------------- identity, logs

(route "/api/gateway/identity"
       (fn [req]
         @{"service" "nodecode-gateway"
           "protocol_version" gateway/protocol-version
           "pid" (os/getpid)
           "store_open" (truthy? (organism/state :store))
           "tools" (sort (map string (keys turn/tools)))
           "version" organism/version
           "build" organism/version
           "runtime" :null
           "profile" (paths/profile-name)
           "started_at" (or (gateway/state :started-at) :null)
           "notices" @[]}))

(def- log-window (* 1024 1024))

(route "/api/gateway/logs"
       (fn [req]
         (def lines (min 2000 (or (query-integer req "lines") 200)))
         (def after (when-let [a (get-in req [:query "after"])] (scan-number a)))
         (def path (paths/log-path))
         (unless (util/file? path)
           (refuse 400 "no_log" (string "this organism writes to the terminal it was started in and keeps no log; "
                                        "run it as the gateway (`nodecode gateway on') to keep one")))
         (def end (os/stat path :size))
         (def from (if (and after (<= after end)) after 0))
         (def start (max from (- end log-window)))
         (def bytes (with [f (file/open path :rb)] (file/seek f :set start) (or (file/read f (- end start)) "")))
         (def stop (inc (or (last (string/find-all "\n" bytes)) -1)))
         (var read (filter |true (string/split "\n" (string/slice bytes 0 stop))))
         (when (and (pos? stop) (= "" (last read))) (array/pop read))
         (when (> start from) (array/remove read 0))
         @{"source" "file" "where" path
           "lines" (if after read (array/slice read (max 0 (- (length read) lines))))
           "cursor" (string (+ start stop))}))

# ------------------------------------------------------------- cells

(registry/defl cell-off-refusal
  "Why the cell NAME cannot be turned off from here, or nil: the cells that
  require it. A cell that must stay for a reason of its own hooks this (the
  web cell does, for the page it serves)."
  [name]
  (def needers (seq [[n rec] :pairs (cells/state :cells)
                     :when (and (= :loaded (rec :status))
                                (get-in rec [:manifest :requires name]))]
                 n))
  (unless (empty? needers)
    (string (string/join (sort needers) ", ") (if (= 1 (length needers)) " needs" " need")
            " it: turn " (if (= 1 (length needers)) "that" "those") " off first")))

(defn- cell-row [name]
  (def rec (get-in cells/state [:cells name]))
  (def dir (util/path-join (paths/cells-dir) name))
  (def present (util/dir? dir))
  (def m (or (and rec (rec :manifest)) (and present (try (cells/read-manifest dir) ([_] nil)))
             (when-let [files (cells/shipped name)]
               (try (parse (files "cell.jdn")) ([_] nil)))
             {}))
  (def status (and rec (rec :status)))
  (def row @{"name" name "label" name "description" (or (m :description) "")
             "source" (cond (cells/shipped name) "shipped" (hub/marker name) "hub" present "own" "gone")
             "on" (and present (cells/enabled? name))
             "loaded" (= :loaded status)
             "started" (= :loaded status)})
  (when rec
    (put row "kind" (string (or (rec :kind) (m :kind) "peripheral")))
    (put row "level" (case status :loaded "started" :failed "error" :refused "error" "loaded"))
    (put row "detail" (if (rec :error) (string "failed: " (util/first-line (rec :error)))
                        (string (or (rec :kind) "peripheral") (if (= :loaded status) ", started" "")))))
  (when (= :refused status) (put row "refused" (rec :error)))
  (when (and rec (= :failed status)) (put row "failures" @[@{"text" (string (rec :error))}]))
  (def commands (seq [[n c] :pairs (cells/state :commands) :when (= name (c :cell))] n))
  (unless (empty? commands) (put row "commands" (sort commands)))
  (when present (put row "folder" dir))
  (when-let [[git commit path] (hub/marker name)]
    (put row "git" git) (put row "commit" commit)
    (unless (util/blank? path) (put row "path" path)))
  (when (and present (= :loaded status))
    (when-let [why (cell-off-refusal name)] (put row "kept" why)))
  row)

(defn cells-json
  "Every cell this binary ships, then every other folder this home holds or
  this process loaded; TEXT, when a switch said what came of it."
  [&opt text]
  (def shipped (sort (keys cells/shipped)))
  (def others (sort (distinct (filter |(not (cells/shipped $))
                                      [;(seq [d :in (cells/discover)] (d :name)) ;(keys (cells/state :cells))]))))
  (def out @{"folder" (paths/cells-dir) "cells" (map cell-row [;shipped ;others]) "notices" @[]})
  (when text (put out "text" text))
  out)

(defn switch-cell-on [name &opt commit]
  (def dir (util/path-join (paths/cells-dir) name))
  (when (and commit (not (util/dir? dir))) (hub/install name :commit commit))
  (if (util/dir? dir)
    (let [rec (get-in cells/state [:cells name])]
      (when (= false (config/get-in ["cells" name "enabled"]))
        (config/set-in! ["cells" name "enabled"] true))
      (unless (and rec (= :loaded (rec :status))) (cells/reload-cell name)))
    (cells/install name))
  (def rec (get-in cells/state [:cells name]))
  (string name " is on"
          (if (and rec (rec :error)) (string "; it did not start: " (util/first-line (rec :error))) "")))

(defn switch-cell-off [name]
  (when-let [why (cell-off-refusal name)] (refuse 400 "refused" (string name " stays on: " why)))
  (unless (util/dir? (util/path-join (paths/cells-dir) name))
    (refuse 400 "refused" (string name " is not in " (paths/cells-dir))))
  (cells/remove-cell name)
  (string name " is off"))

(route "/api/gateway/cells"
       (fn [req]
         (case (method req)
           "GET" (cells-json)
           "POST" (let [body (request-json req)
                        name (body "name")
                        on (body "on")]
                    (unless (and (string? name) (not (empty? name)))
                      (refuse 400 "invalid_request" "name must be a non-empty string"))
                    (def [ok v]
                      (try [true (cond (nil? on) (do (cells/restart-cells name) (string name " restarted"))
                                       on (switch-cell-on name (body "commit"))
                                       (switch-cell-off name))]
                        ([e] (if (and (dictionary? e) (e :refusal)) (error e) [false (string e)]))))
                    (unless ok (refuse 400 "refused" v))
                    (organism/publish @{"type" "organism.cells" "names" @[name]} nil)
                    (cells-json v))
           (error-response 405 "method_not_allowed" "cells is a GET or a POST"))))

# ------------------------------------------------------------- the folder

(route "/api/gateway/folder"
       (fn [req]
         (def p (resolve-session-cwd (get-in req [:query "path"])))
         (if-let [why (folder-refusal p)]
           @{"path" p "exists" false "why" why}
           @{"path" p "exists" true "why" :null})))

(def folder-text-bytes "The largest file the Files view is sent as text." (* 1024 1024))
(def folder-image-bytes "The largest image the Files view is sent to draw." (* 16 1024 1024))
(def folder-upload-bytes "The largest file an upload writes." (* 100 1024 1024))
(def folder-entries-cap "The most rows one listing sends; the rest are counted." 2000)
(def folder-find-cap "The most files one ?find=1 names." 20000)
(def folder-find-seconds "How long a walk outside a git work tree may take." 3)

(defn- session-folder [sid]
  (def cwd (or (when-let [s (store/session (st) sid)] (s "cwd"))
               (when-let [sb (standby sid)] (sb :cwd))))
  (cond
    # Never an empty or a relative one; on Windows an absolute one leads with
    # a drive, C:\ or C:/, or a share's \\ (files.lisp session-workspace-directory).
    (not (and (string? cwd) (pos? (length cwd))
              (or (util/path-separator? (cwd 0))
                  (and util/windows? (> (length cwd) 2) (= (chr ":") (cwd 1))
                       (util/path-separator? (cwd 2))))))
    (refuse 404 "no_folder" "this session names no folder")
    (not (and (= :directory (os/stat cwd :mode)) (util/real-path cwd)))
    (refuse 404 "no_folder" (string "this session's folder, " cwd ", does not exist"))
    (util/real-path cwd)))

(defn- folder-steps
  "The steps of REL, a path relative to a session's folder, the empty ones
  and `.' dropped.  Refused when REL is absolute, climbs, or holds a NUL --
  or on Windows a `:', a drive's or a stream's; there `\\' separates steps
  too, so `..\\..\\x' climbs and is refused."
  [rel]
  (when (string/find "\0" rel) (refuse 400 "invalid_path" "a path holds no NUL"))
  (when (and util/windows? (string/find ":" rel)) (refuse 400 "invalid_path" "a path holds no colon"))
  (def steps (filter |(not (index-of $ ["" "."]))
                     (if util/windows? (string/split "/" (string/replace-all "\\" "/" rel)) (string/split "/" rel))))
  (when (or (and (pos? (length rel)) (util/path-separator? (rel 0))) (index-of ".." steps))
    (refuse 403 "outside_folder" (string "the path " rel " leads outside the session's folder")))
  steps)

(defn- within? [path folder] (util/path-within? path folder))

(defn- folder-resolve
  "[path kind stat] for STEPS under FOLDER, every link followed; refused when
  nothing is there or it lies outside FOLDER."
  [folder steps]
  (def rel (string/join steps "/"))
  (def real (util/real-path (if (empty? steps) folder (util/path-join folder rel))))
  (unless real
    (when (> (length steps) 1) (folder-resolve folder (array/slice steps 0 -2)))
    (refuse 404 "not_found" (string "nothing is at " rel)))
  (unless (within? real folder)
    (refuse 403 "outside_folder" (string "the path " rel " leads outside the session's folder")))
  (def stat (os/stat real))
  (def kind (case (stat :mode) :directory :directory :file :file :other))
  [real kind stat])

(defn- iso-of [secs] (let [s (util/iso-time (* 1000 secs))] (string (string/slice s 0 19) "Z")))

(defn- folder-row [folder dir name]
  (def path (util/path-join dir name))
  (def l (os/lstat path))
  (when l
    (if (not= :link (l :mode))
      [name (case (l :mode) :directory :directory :file :file :other) l nil]
      (let [target (util/real-path path)
            inside (and target (within? target folder))
            s (and inside (os/stat target))]
        (if s
          [name (case (s :mode) :directory :directory :file :file :other) s "inside"]
          [name :link nil (if (and target (not inside)) "outside" "nowhere")])))))

(defn- folder-listing [folder steps dir]
  (def rows (filter identity (map |(folder-row folder dir $) (os/dir dir))))
  (sort rows (fn [a b] (def ad (= :directory (a 1))) (def bd (= :directory (b 1)))
               (if (= ad bd) (< (string/ascii-lower (a 0)) (string/ascii-lower (b 0))) ad)))
  (def more (max 0 (- (length rows) folder-entries-cap)))
  (def out @{"folder" folder "path" (string/join steps "/") "kind" "directory"
             "entries" (seq [[name kind stat leads] :in (array/slice rows 0 (- (length rows) more))]
                         (def e @{"name" name "kind" (string kind)})
                         (when (= kind :file) (put e "size" (stat :size)))
                         (when stat (put e "modified" (iso-of (stat :modified))))
                         (when (string/has-prefix? "." name) (put e "hidden" true))
                         (when leads (put e "link" leads))
                         e)})
  (when (pos? more) (put out "more" more))
  out)

(defn- folder-find [folder steps dir]
  (def git (util/run ["git" "-C" dir "ls-files" "-z" "--cached" "--others" "--exclude-standard" "--deduplicate"]))
  (var short false)
  (def paths
    (if (= 0 (git :code))
      (filter |(and (not (empty? $)) (= :file (os/lstat (util/path-join dir $) :mode)))
              (string/split "\0" (git :out)))
      (let [found @[] deadline (+ (os/clock :monotonic) folder-find-seconds)]
        (defn walk [d prefix]
          (each name (util/list-dir d)
            (when (or (> (length found) folder-find-cap) (> (os/clock :monotonic) deadline))
              (set short true) (break))
            (def rel (if prefix (string prefix "/" name) name))
            (case (os/lstat (util/path-join d name) :mode)
              :directory (unless (or (string/has-prefix? "." name) (= name "node_modules"))
                           (walk (util/path-join d name) rel))
              :file (array/push found rel))))
        (walk dir nil)
        found)))
  (def sorted (sort (array ;paths)))
  (def base (string/join steps "/"))
  (def out @{"folder" folder "path" base "kind" "files"
             "files" (map |(if (empty? base) $ (string base "/" $)) (array/slice sorted 0 (min (length sorted) folder-find-cap)))})
  (when (or short (> (length sorted) folder-find-cap)) (put out "cut" true))
  out)

(defn attachment-disposition
  "A Content-Disposition saving the file as NAME: an ASCII name for every
  reader, and the name itself as RFC 5987 spells it."
  [name]
  (def ascii (string/join (map |(if (and (< 32 $ 127) (not (index-of $ [34 92]))) (string/from-bytes $) "_") name)))
  (def enc (string/join (map |(if (or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (index-of $ (string/bytes "-._~")))
                                 (string/from-bytes $) (string/format "%%%02X" $)) name)))
  (string "attachment; filename=\"" ascii "\"; filename*=UTF-8''" enc))

(defn- utf8? [b]
  (try (do (peg/match ~(* (any (+ (range "\x00\x7f") (* (range "\xc2\xdf") (range "\x80\xbf"))
                                  (* (range "\xe0\xef") (2 (range "\x80\xbf")))
                                  (* (range "\xf0\xf4") (3 (range "\x80\xbf"))))) -1) b))
    ([_] nil)))

(defn- folder-file [steps path stat download]
  (def f (try (file/open path :rb) ([_] nil)))
  (unless f (refuse 403 "unreadable" "this file can't be read here (permission denied)"))
  (def name (last steps))
  (def size (stat :size))
  (def head (or (file/read f 16) ""))
  (file/seek f :set 0)
  (def headers @{"x-content-type-options" "nosniff" "cache-control" "private, no-cache"})
  (def sniffed (media/media-type head))
  (def text (when (and (not sniffed) (<= size folder-text-bytes))
              (let [b (or (file/read f :all) "")]
                (when (and (not (string/find "\0" b)) (utf8? b)) b))))
  (def out
    (cond
      download (do (file/seek f :set 0)
                 (response 200 (or (file/read f :all) "")
                           (merge headers {"content-type" "application/octet-stream"
                                           "content-disposition" (attachment-disposition name)})))
      (and sniffed (<= size folder-image-bytes))
      (do (file/seek f :set 0) (response 200 (or (file/read f :all) "") (merge headers {"content-type" sniffed})))
      text (response 200 text (merge headers {"content-type" "text/plain; charset=utf-8"}))
      @{"kind" "file" "path" (string/join steps "/") "name" name "size" size
        "modified" (iso-of (stat :modified))
        "why" (if (or sniffed (and (> size folder-text-bytes)
                                   (do (file/seek f :set 0) (not (string/find "\0" (or (file/read f 4096) ""))))))
                "too_large" "binary")}))
  (file/close f)
  out)

(defn- folder-upload [req folder steps name replace]
  (cond
    (util/blank? name) (refuse 400 "invalid_name" "name the file (name=...)")
    (string/find "/" name) (refuse 400 "invalid_name" "a file's name holds no slash")
    # Windows walks `\' as `/': `..\x' was written in the folder above.
    (and util/windows? (string/find "\\" name)) (refuse 400 "invalid_name" "a file's name holds no backslash")
    (and util/windows? (string/find ":" name)) (refuse 400 "invalid_name" "a file's name holds no colon")
    (string/find "\0" name) (refuse 400 "invalid_name" "a file's name holds no NUL")
    (index-of name ["." ".."]) (refuse 400 "invalid_name" "a file's name is not . or .."))
  (def body (or (req :body) ""))
  (when (nil? (get-in req [:headers "content-length"]))
    (refuse 411 "length_required" "an upload says its length (Content-Length)"))
  (when (> (length body) folder-upload-bytes)
    (refuse 413 "request_too_large" (string "an upload is at most " (div folder-upload-bytes (* 1024 1024)) " MiB")))
  (def [dir kind] (folder-resolve folder steps))
  (unless (= kind :directory) (refuse 400 "not_a_folder" (string "the path " (string/join steps "/") " is not a folder")))
  (def target (util/path-join dir name))
  (def there (os/lstat target :mode))
  (cond (= there :directory) (refuse 409 "is_folder" (string "a folder named " name " is here already"))
        (and there (not replace)) (refuse 409 "file_exists" (string "a file named " name " is here already")))
  (def mode (when (= there :file) (os/stat target :permissions)))
  (util/write-atomic target body)
  (when mode (os/chmod target mode))
  (folder-listing folder steps dir))

(route "files"
       (fn [req sid]
         (def folder (session-folder sid))
         (def steps (folder-steps (or (get-in req [:query "path"]) "")))
         (case (method req)
           "GET" (let [[path kind stat] (folder-resolve folder steps)]
                   (case kind
                     :directory (if (flag? req "find") (folder-find folder steps path) (folder-listing folder steps path))
                     :file (folder-file steps path stat (flag? req "download"))
                     (refuse 400 "not_a_file" (string "the path " (string/join steps "/") " is neither a file nor a folder"))))
           "POST" (folder-upload req folder steps (get-in req [:query "name"]) (flag? req "replace"))
           (error-response 405 "method_not_allowed" "files is a GET or POST control operation"))))

# ------------------------------------------------------------- images

(route "images/*"
       (fn [req sid key]
         (def headers @{"x-content-type-options" "nosniff" "cache-control" "private, no-cache"})
         (def events (events-of sid))
         # A picture sent with a prompt: KEY is <log position>-<block index>.
         (def [q i] (let [parts (string/split "-" key)] [(scan-number (or (get parts 0) "")) (scan-number (or (get parts 1) ""))]))
         (def prompt-block
           (when (and (int? q) (int? i))
             (when-let [ev (find |(and (= q ($ "seq")) (= "turn.input_committed" ($ "type"))) events)]
               (get-in ev ["payload" "content" i]))))
         # A look's picture: KEY is the call whose result names its file.
         (def look (unless prompt-block
                     (when-let [ev (last (filter |(and (= "turn.tool_result" ($ "type"))
                                                       (= key (get-in $ ["payload" "call-id"])))
                                                 events))]
                       (get-in ev ["payload" "metadata" "image"]))))
         (cond
           (and (dictionary? prompt-block) (= "image" (prompt-block "type")) (prompt-block "data"))
           (response 200 (util/base64-decode (prompt-block "data"))
                     (merge headers {"content-type" (or (prompt-block "media_type") "application/octet-stream")}))
           (and (dictionary? look) (string? (look "path")) (util/file? (look "path")))
           (response 200 (slurp (look "path"))
                     (merge headers {"content-type" (or (look "media_type") (media/media-type (slurp (look "path"))) "application/octet-stream")}))
           (error-response 404 "no_image" "no image fact of that name has a picture still on disk"))))

# ------------------------------------------------------------- history

(route "evict"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "evict is a POST"))
         (when (turn/running-turn sid)
           (refuse 409 "turn_in_progress" "a turn is in flight; cancel or await it first"))
         (def body (request-json req))
         (def percent (body "percent"))
         (def through (body "through"))
         (unless (or (nil? percent) (and (int? percent) (< 0 percent 101)))
           (refuse 400 "invalid_request" "percent must be an integer between 1 and 100"))
         (unless (or (nil? through) (and (string? through) (not (empty? through))))
           (refuse 400 "invalid_request" "through must be a turn id"))
         (def events (events-of sid))
         (def gone @{})
         (each e events (when (= "context.evicted" (e "type")) (each t (get-in e ["payload" "turns"] []) (put gone t true))))
         (def kept (filter |(not (gone $)) (context/turn-order events)))
         (def chosen
           (if through
             (let [i (index-of through kept)]
               (unless i (refuse 400 "invalid_request" (string through " is not a turn this context holds")))
               (array/slice kept 0 (inc i)))
             # By default half the turns the context holds, never the newest.
             (let [n (math/floor (/ (* (length kept) (or percent 50)) 100))]
               (array/slice kept 0 (min n (max 0 (dec (length kept))))))))
         (if (empty? chosen)
           (error-response 409 "nothing_to_evict" "the context holds no turn to drop")
           (do (store/append (st) sid "context.evicted" @{"turns" chosen "reason" "asked"})
             @{"session_id" sid "evicted_turn_count" (length chosen) "evicted_turn_ids" chosen}))))

(defn- local-stamp [iso]
  (when (and (string? iso) (>= (length iso) 16))
    (string (string/slice iso 0 10) " " (string/slice iso 11 16))))

(defn session-markdown
  "SID as a Markdown document: its settled turns as the page shows them, a
  fork's parent turns above its own."
  [sid]
  (def s (store/session (st) sid))
  (def running (turn/running-turn sid))
  (def view (rows/fold-all sid (gateway/visible-events sid) running))
  (def blocks @[])
  (def tools @[])
  (def turns @{})
  (var speaker nil)
  (def stamps @{})
  (each e (events-of sid) (when (and (= "turn.started" (e "type")) (e "turn_id")) (put stamps (e "turn_id") (e "occurred_at"))))
  (defn flush [] (unless (empty? tools) (array/push blocks (string/join tools "\n")) (array/clear tools)))
  (defn speaking [who] (unless (= who speaker) (set speaker who) (array/push blocks "**Nodecode**")))
  (each row (view :rows)
    (unless (or (row :voided) (and running (= running (row :turn-id))))
      (case (row :kind)
        "text" (when (not (util/blank? (row :text)))
                 (flush)
                 (if (= "user" (row :role))
                   (do (set speaker :you) (put turns (row :turn-id) true)
                     (array/push blocks (string "**You**" (if-let [t (local-stamp (stamps (row :turn-id)))] (string " · " t) "")))
                     (array/push blocks (row :text))
                     (def n (length (get-in row [:metadata "images"] [])))
                     (when (pos? n) (array/push blocks (string "_Sent with " n " picture" (if (= n 1) "" "s") "_"))))
                   (do (speaking :nodecode) (array/push blocks (row :text)))))
        "tool_call" (do (speaking :nodecode)
                      (def face (rows/tool-face (row :tool-name) (or (row :tool-args) "") false))
                      (def title (or (when-let [c (face :commands)] (first c)) (face :code) (face :title)))
                      (array/push tools (string "- `" (or (row :tool-name) "tool") "`"
                                                (if (util/blank? title) "" (string " " (one-line title)))
                                                (if (get-in row [:metadata "image"]) " · image" "")))))))
  (flush)
  (def name (one-line (or (s "title") "")))
  (def parent (s "parent"))
  (def out @"")
  (buffer/push out "# " (if (empty? name) sid name) "\n\n- Session: `" sid "` · " (or (s "cwd") "") "\n- Started "
               (or (local-stamp (s :created-at)) "") " · " (length turns) " turn" (if (= 1 (length turns)) "" "s") "\n")
  (when (and parent (s "anchor-turn-id"))
    (buffer/push out "- Forked from \"" (one-line (or (get (store/session (st) parent) "title") "")) "\" (`" parent "`)\n"))
  (each b blocks (buffer/push out "\n" b "\n"))
  (when running (buffer/push out "\n_A turn is running: this copy ends before it._\n"))
  (string out))

(defn- markdown-file-name [sid]
  (def title (string/ascii-lower (or ((store/session (st) sid) "title") "")))
  (def slug (string/join (filter |(not (empty? $)) (peg/match ~(any (+ (capture (some (+ (range "az") (range "09")))) 1)) title)) "-"))
  (string (if (empty? slug) (string/replace-all ":" "-" sid) (string/trimr (clip slug 60) "-")) ".md"))

(def sessions-file-format "The header word of a session file this port writes." control/sessions-file-format)

(defn export-sessions
  "SID, every session under it and the sessions it composes, as one file of
  JSON lines: a header, then each fact as {\"events\": fact}."
  [sid]
  (def ids (descendants sid))
  (def ancestors (filter |(not (index-of $ ids)) (map first (checkpoint/lineage (st) sid))))
  (when-let [busy (find |(turn/running-turn $) [;ancestors ;ids])]
    (refuse 409 "turn_running" (string "a turn is running in " busy ": cancel or await it first")))
  (def all [;ancestors ;ids])
  (def evs (sort-by |($ "seq") (mapcat events-of all)))
  (def out @"")
  (buffer/push out (json/encode @{"format" sessions-file-format "version" 1 "exported_at" (util/iso-time)
                                  "sessions" ids "ancestors" ancestors}) "\n")
  (each e evs (buffer/push out (json/encode @{"events" e}) "\n"))
  out)

(route "export"
       (fn [req sid]
         (def wanted (get-in req [:query "format"]))
         (case wanted
           nil (response 200 (export-sessions sid)
                         {"content-type" "application/x-ndjson"
                          "content-disposition" (attachment-disposition
                                                  (string "nodecode-" (peg/replace-all ~(if-not (+ (range "az" "AZ" "09") (set "._-")) 1) "-" sid) ".jsonl"))})
           "jsonl" (response 200 (export-sessions sid)
                             {"content-type" "application/x-ndjson"
                              "content-disposition" (attachment-disposition
                                                      (string "nodecode-" (peg/replace-all ~(if-not (+ (range "az" "AZ" "09") (set "._-")) 1) "-" sid) ".jsonl"))})
           "markdown" (response 200 (session-markdown sid)
                                {"content-type" "text/markdown; charset=utf-8"
                                 "content-disposition" (attachment-disposition (markdown-file-name sid))})
           (refuse 400 "invalid_request" "format is jsonl or markdown"))))

# ------------------------------------------------------------- many sessions

(route "/api/gateway/sessions/search"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "search is a POST"))
         (def body (request-json req))
         (def query (util/trim (or (body "query") "")))
         (def limit (or (body "limit") 60))
         (when (empty? query) (refuse 400 "invalid_request" "query must be a non-empty string"))
         (unless (and (int? limit) (pos? limit)) (refuse 400 "invalid_request" "limit must be a positive integer"))
         (def needle (string/ascii-lower query))
         (def rows @[])
         (each s (store/sessions (st))
           (def [visible _] (checkpoint/visible-turn-set (st) (s :id)))
           (each e (reverse (events-of (s :id)))
             (when (< (length rows) (min limit 200))
               (def p (or (e "payload") {}))
               (def [kind role tool text]
                 (case (e "type")
                   "turn.input_committed" ["message" "user" "" (p "message")]
                   "turn.assistant_message_completed"
                   ["message" "assistant" "" (string/join (seq [b :in (or (p "blocks") []) :when (= "text" (b "type"))] (or (b "text") "")) "\n")]
                   "turn.tool_result" ["tool" "" (or (p "name") "") (p "result")]
                   [nil nil nil nil]))
               (when (and (string? text) (checkpoint/turn-visible? (e "turn_id") visible))
                 (when-let [at (string/find needle (string/ascii-lower text))]
                   (array/push rows @{"session_id" (s :id) "title" (or (s "title") (s :id)) "seq" (e "seq")
                                      "kind" kind "role" role "tool" tool "occurred_at" (e "occurred_at")
                                      "snippet" (string/slice text (max 0 (- at 60)) (min (length text) (+ at (length needle) 100)))}))))))
         (sort-by |(- ($ "seq")) rows)
         @{"query" query "rows" rows}))

(route "/api/gateway/sessions/prune"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "prune is a POST"))
         (def body (request-json req))
         (def days (body "days"))
         (def source (body "source"))
         (def only (body "sessions"))
         (unless (and (int? days) (<= 0 days 36500))
           (refuse 400 "invalid_request" "days must be a whole number of days, 0 or more"))
         (unless (or (nil? source) (string? source))
           (refuse 400 "invalid_request" "source must be a source kind, \"\" or null"))
         (unless (or (nil? only) (and (indexed? only) (all string? only)))
           (refuse 400 "invalid_request" "sessions must be an array of session ids"))
         (def dry-run (truthy? (body "dry_run")))
         (def cutoff (util/iso-time (- (util/now-ms) (* days 86400000))))
         # Sources: this port records none, so a named source picks only the
         # sessions that name none ("").
         (def picks (seq [s :in (reverse (store/sessions (st)))
                          :when (and (nil? (s "parent"))
                                     (< (or (s :updated-at) "") cutoff)
                                     (or (nil? source) (= source ""))
                                     (or (not (body "empty")) (zero? (message-count (events-of (s :id))))))]
                      (s :id)))
         (def gone @[]) (def titles @[]) (def kept @[])
         (var n 0) (var turns 0)
         (each id picks
           (when (or (nil? only) (index-of id only))
             (def [ok plan] (try [true (delete-plan id)] ([e] [false e])))
             (if (not ok)
               (array/push kept @{"id" id "title" (or (get (store/session (st) id) "title") :null)
                                  "reason" (if (dictionary? plan) (get-in plan [:refusal :body "error" "message"]) (string plan))})
               (do
                 (when (< (length titles) 5) (when-let [t (get (store/session (st) id) "title")] (array/push titles t)))
                 (unless dry-run (delete-sessions! id))
                 (array/push gone id)
                 (+= n (length (plan "sessions")))
                 (+= turns (plan "turns"))))))
         @{"dry_run" dry-run "sessions" gone "count" n "turns" turns "titles" titles "kept" kept}))

# ------------------------------------------------------- config.jsonc whole
# Upstream settings.lisp's raw editor: the document as it stands, each
# secret read as the redaction sentinel, and the stamp a save brings back.
# A save puts each secret still reading the sentinel back from the file
# (the same path), so a secret never leaves the gateway and a comment never
# leaves the file.

(def redacted-secret "What a secret reads as in the raw editor." "[set]")

(defn jsonc-string-leaves
  "Each string value of the JSONC document TEXT, not a member's name, as
  [PATH START END]: PATH the member names and element indexes from the root,
  START and END its literal's span, quotes included."
  [text]
  (def out @[])
  (def stack @[])
  (var i 0)
  (def n (length text))
  (defn path [] (seq [f :in stack] (if (= :object (f :kind)) (f :key) (f :index))))
  (while (< i n)
    (def c (text i))
    (cond
      (and (= c 47) (= 47 (get text (inc i))))
      (set i (or (string/find "\n" text i) n))
      (and (= c 47) (= 42 (get text (inc i))))
      (set i (+ 2 (or (string/find "*/" text (+ i 2)) (- n 2))))
      (= c 34)
      (let [start i]
        (++ i)
        (while (and (< i n) (not= 34 (text i))) (when (= 92 (text i)) (++ i)) (++ i))
        (++ i)
        (def top (last stack))
        (if (and top (= :object (top :kind)) (top :expect-key))
          (do (put top :key (try (json/decode (string/slice text start i)) ([_] nil)))
            (put top :expect-key false))
          (array/push out [(path) start i])))
      (do
        (case c
          123 (array/push stack @{:kind :object :expect-key true})
          91 (array/push stack @{:kind :array :index 0})
          125 (array/pop stack)
          93 (array/pop stack)
          44 (when-let [top (last stack)]
               (if (= :object (top :kind)) (put top :expect-key true) (put top :index (inc (top :index)))))
          nil)
        (++ i))))
  out)

(defn secret-spans
  "Each non-empty string of TEXT that holds a secret -- its own name is a
  secret's, or for a list's element the list's -- as [PATH START END]."
  [text]
  (filter (fn [[p start end]]
            (def name (last (filter string? p)))
            (and name (config/secret-name? name) (> (- end start) 2)))
          (jsonc-string-leaves text)))

(defn- splice-spans [text spans]
  (def out @"")
  (var cursor 0)
  (each [start end new] spans
    (buffer/push out (string/slice text cursor start) new)
    (set cursor end))
  (buffer/push out (string/slice text cursor))
  (string out))

(defn config-text-json
  "The raw editor's read of TEXT: each secret as the sentinel, the stamp."
  [text &opt said]
  (def out @{"file" (paths/config-path)
             "text" (splice-spans text (seq [[_ s e] :in (secret-spans text)] [s e (json/encode redacted-secret)]))
             "stamp" (util/sha256-hex text)})
  (when said (put out "said" said))
  out)

(defn restore-secrets
  "TEXT, an edit of OLD, with each secret still reading the sentinel given
  OLD's own value at the same path back: [TEXT COUNT]. A sentinel where OLD
  holds no secret is refused."
  [text old]
  (def kept (secret-spans old))
  (def sentinel (json/encode redacted-secret))
  (def spans
    (seq [[p s e] :in (secret-spans text) :when (= sentinel (string/slice text s e))]
      (def was (or (find |(deep= p ($ 0)) kept)
                   (refuse 400 "invalid_config"
                           (string (string/join (map string p) ".") " reads " sentinel
                                   ", and config.jsonc holds no secret there to keep: write the secret itself, or take the member out"))))
      [s e (string/slice old (was 1) (was 2))]))
  [(splice-spans text spans) (length spans)])

(defn save-config-text
  "Write TEXT as config.jsonc once the file still reads as it did at STAMP,
  its secrets put back and the document read; the editor's read of it."
  [text stamp]
  (def file (paths/config-path))
  (def old (or (util/slurp-or file) ""))
  (unless (= stamp (util/sha256-hex old))
    (refuse 409 "changed" "config.jsonc changed since it was read: reload it and edit again"))
  (def [ok v] (try [true (json/decode-jsonc text)] ([e] [false e])))
  (unless ok (refuse 400 "invalid_config" (string "config.jsonc would not read: " v)))
  (unless (dictionary? v) (refuse 400 "invalid_config" "config.jsonc would not read: its root must be an object"))
  (def [restored secrets] (restore-secrets text old))
  (util/write-atomic file restored)
  (config/invalidate)
  (config-text-json restored (string "config.jsonc saved"
                                     (if (pos? secrets) (string ", " secrets " secret" (if (= 1 secrets) "" "s") " kept from the file") ""))))

(route "/api/gateway/config/raw"
       (fn [req]
         (case (method req)
           "GET" (config-text-json (or (util/slurp-or (paths/config-path)) ""))
           "POST" (let [body (request-json req)
                        text (body "text")]
                    (unless (string? text) (refuse 400 "invalid_request" "text must be a string"))
                    (save-config-text text (body "stamp")))
           (error-response 405 "method_not_allowed" "config/raw is a GET or a POST"))))

# ------------------------------------------------------------------ the keys
# Upstream control.lisp's keys: every provider this home names, where its
# key comes from and its last four; a key saved to auth.json once the
# provider has not refused it, taken out, or checked only.  A key never
# leaves the gateway.

(defn key-tail
  "KEY's last four characters when KEY is long enough that they say nothing
  of the rest, else nil."
  [key]
  (when (and (string? key) (>= (length key) 16) (not (string/has-prefix? "!" key)))
    (string/slice key -5)))

(defn- env-key [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))

(defn key-source
  "[SOURCE KEY]: where provider ID's key comes from, in the order a turn
  resolves it -- env, config, secret_file, api_key (auth.json), env -- or
  [\"none\" nil]."
  [id]
  (def spec (or (get (provider/providers) id) {}))
  (def auth (try (config/auth) ([_] {})))
  (def d (try (provider/dialect-of id spec) ([_] nil)))
  (cond
    (env-key "NODECODE_API_KEY") ["env" (env-key "NODECODE_API_KEY")]
    (string? (spec "api_key")) ["config" (spec "api_key")]
    (try (secrets/provider-secret-key id :probe true) ([_] nil)) ["secret_file" (secrets/provider-secret-key id :probe true)]
    (get-in auth ["api_keys" id "key"]) ["api_key" (get-in auth ["api_keys" id "key"])]
    (get-in auth [id "key"]) ["api_key" (get-in auth [id "key"])]
    (when-let [v (spec "api_key_env")] (env-key v)) ["env" (env-key (spec "api_key_env"))]
    (env-key (string (string/ascii-upper (string/replace-all "-" "_" id)) "_API_KEY"))
    ["env" (env-key (string (string/ascii-upper (string/replace-all "-" "_" id)) "_API_KEY"))]
    ["none" nil]))

(defn keys-json
  "Every provider this home names -- in auth.json, the config's providers,
  the default model's -- with where its key comes from and its tail."
  [&opt unchecked]
  (def ids @{})
  (def auth (try (config/auth) ([_] {})))
  (eachk id (or (get auth "api_keys") {}) (put ids id true))
  (eachp [id v] auth (when (and (dictionary? v) (v "key")) (put ids id true)))
  (eachk id (or (config/get-in ["providers"]) {}) (put ids id true))
  (when-let [p (get (provider/target) "provider")] (put ids p true))
  (def out @{"file" (paths/auth-path)
             "providers" (seq [id :in (sort (keys ids))
                               :let [[source key] (key-source id)]]
                           (def row @{"id" id "source" source})
                           (when-let [t (and (index-of source ["config" "secret_file" "api_key" "env"]) (key-tail key))]
                             (put row "tail" t))
                           row)
             "suggest" @[]})
  (when unchecked (put out "unchecked" unchecked))
  out)

(var key-check
  "(fn [provider key] -> [VERDICT WORDS]): how a key is put to its provider
  -- :works, :refused, :unreachable or :unchecked; a test stands in."
  (fn [id key]
    (def spec (get (provider/providers) id))
    (if (nil? spec) [:unchecked (string id " is no provider this home knows; the key was not tried")]
      (let [d (provider/dialect-of id spec)
            base (string/trimr (or (get spec "base_url") (provider/default-endpoints d) "") "/")
            req (case d
                  "anthropic" {:url (string base "/models") :headers {"x-api-key" key "anthropic-version" "2023-06-01"}}
                  "google" {:url (string base "/models?key=" key)}
                  {:url (string base "/models") :headers {"authorization" (string "Bearer " key)}})
            [ok r] (try [true (http/request (merge req {:timeout 15}))] ([e] [false (string e)]))]
        (cond (not ok) [:unreachable r]
              (= 200 (r :status)) [:works nil]
              (index-of (r :status) [401 403]) [:refused (string id " refused the key (HTTP " (r :status) ")")]
              [:unreachable (string id " answered HTTP " (r :status))])))))

(route "/api/gateway/keys"
       (fn [req]
         (case (method req)
           "GET" (keys-json)
           "POST"
           (let [body (request-json req)
                 id (body "provider")
                 key (body "key")]
             (unless (and (string? id) (not (util/blank? id)))
               (refuse 400 "invalid_request" "provider must be a non-empty string"))
             (cond
               (= true (body "forget"))
               (do (unless (dictionary? (config/get-in ["providers" id]))
                     (refuse 400 "invalid_request" (string id " is not an entry this list says to forget")))
                 (config/set-in! ["providers" id] nil)
                 (keys-json))
               (= true (body "check"))
               (let [[verdict words] (if (string? key) (key-check id (util/trim key)) [:none nil])
                     out @{"verdict" (string verdict)}]
                 (when words (put out "words" words))
                 out)
               (nil? key) (do (account/save-provider-api-key id nil) (keys-json))
               (string? key)
               (let [[verdict words] (key-check id (util/trim key))]
                 (when (index-of verdict [:refused :unreachable])
                   (refuse 400 "key_refused" (string words "; nothing was saved")))
                 (account/save-provider-api-key id key)
                 (keys-json (when (= verdict :unchecked) words)))
               (refuse 400 "invalid_request" "key must be a string, or null to take it out")))
           (error-response 405 "method_not_allowed" "keys is a GET or a POST"))))

# ---------------------------------------------------------- health, doctor
# Upstream health.lisp: what this organism is missing, said once, read from
# the owners that hold it -- the model pin, the cells, the key -- and the
# doctor's further looks: the store read back whole, the build, git, the
# home's disk and config.jsonc.  A fact is {key label detail tone remedy?}.

(defn- fact [key lane detail &named tone remedy]
  (def out @{"key" key "label" lane "detail" detail "tone" (string (or tone :ok))})
  (when (and remedy (not= :ok (or tone :ok))) (put out "remedy" remedy))
  out)

(defn health-facts
  "The standing facts: the default model, the cells that failed, the key."
  []
  (def t (provider/target))
  (def out @[])
  (array/push out
              (if (t "unconfigured")
                (fact "model" "default model" "none is set" :tone :danger
                      :remedy "pick one: Settings on the web page, /models in a shell")
                (fact "model" "default model" (string (t "provider") "/" (t "model")))))
  (def failed (seq [[name rec] :pairs (cells/state :cells) :when (index-of (rec :status) [:failed :refused])] name))
  (array/push out
              (if (empty? failed)
                (fact "cells" "cells" (string (length (cells/state :cells)) " loaded, none failed"))
                (fact "cells" "cells" (string (string/join (sort failed) ", ") " did not start") :tone :danger
                      :remedy "see why in /cells, or on the web page's Cells tab")))
  (unless (t "unconfigured")
    (def [source] (key-source (t "provider")))
    (array/push out
                (if (and (= source "none") (not (let [base (or (get (t "spec") "base_url") "")]
                                                    (or (string/find "127.0.0.1" base) (string/find "localhost" base)))))
                  (fact "credential" "provider key" (string (t "provider") " has no key") :tone :warn
                        :remedy "add one: Settings on the web page, /models in a shell")
                  (fact "credential" "provider key" (string (t "provider") ": " source)))))
  out)

(defn doctor-facts
  "The health facts and every look a doctor takes."
  []
  (def out (health-facts))
  (def [ok n] (try [true (do (var n 0)
                              (for q 1 (inc (store/cursor (st))) (when (store/event (st) q) (++ n)))
                              n)]
                 ([e] [false (string e)])))
  (array/push out (if ok (fact "store" "session store" (string n " facts read back"))
                    (fact "store" "session store" n :tone :danger :remedy "the log does not read back whole")))
  (array/push out (fact "build" "build" (string "nodecode " organism/version " (Janet " janet/version ")")))
  (array/push out (if (util/which "git") (fact "git" "git" (util/which "git"))
                    (fact "git" "git" "missing" :tone :warn :remedy "install git: the layer and generations need it")))
  (def [cok cv] (try [true (config/load)] ([e] [false (string e)])))
  (array/push out (if cok (fact "config" "config.jsonc" (string (paths/config-path) " reads"))
                    (fact "config" "config.jsonc" cv :tone :danger :remedy "fix the file, or edit it whole on the web page's Settings")))
  out)

(route "/api/gateway/health"
       (fn [req] (health-facts)))

(route "/api/gateway/doctor"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "doctor is a POST: it goes and looks"))
         (def start (os/clock :monotonic))
         (def facts (doctor-facts))
         @{"facts" facts "seconds" (- (os/clock :monotonic) start)}))

# ---------------------------------------------------------- the generations

(defn generations-json
  "The sealed generations newest first, the one the folders stand at."
  []
  (def gens (generations/all))
  (def heads (try (generations/heads) ([_] nil)))
  (def now (find |(deep= heads ($ "heads")) (reverse gens)))
  @{"now" (if now (now "n") :null) "version" organism/version
    "changes" (reverse gens)})

(route "/api/gateway/generations"
       (fn [req] (generations-json)))

(route "/api/gateway/generations/rollback"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "rollback is a POST"))
         (def n (get (request-json req) "number"))
         (unless (int? n) (refuse 400 "invalid_request" "rollback takes {\"number\": N}, the generation's number"))
         (def [ok v] (try [true (boot/rollback! n)] ([e] [false (string e)])))
         (unless ok (refuse 400 "refused" v))
         @{"text" (string "restored generation " n) "generations" (generations-json)}))

# ------------------------------------------------------------ the failover
# Upstream's /api/gateway/failover: the backup chain (failover.chain) a
# failing turn climbs after its retries, in order, each backup with what
# history says of it, and the triggers (failover.on) that let a failure
# walk off the selection.  /failover/test asks each backup once.

(defn failover-record
  "What history says of PROVIDER MODEL as a backup: {:answered-at :tried
  :rescued} -- the time of the newest round it answered, the rounds a chain
  moved to it, and how many of those it went on to answer."
  [provider-name model]
  (var answered nil)
  (var tried 0)
  (var rescued 0)
  (def pending @{})
  (each e (store/events-of-type (st) "turn.usage")
    (def p (e "payload"))
    (when (and (= provider-name (p "provider")) (= model (p "model")) (not= true (p "voided")))
      (set answered (e "occurred_at"))))
  (def moves (store/events-of-type (st) "turn.provider_fallback"))
  (each f moves
    (def p (f "payload"))
    (when (and (= provider-name (p "provider")) (= model (p "model")))
      (++ tried)
      (when (find |(and (= (f "turn_id") ($ "turn_id")) (> ($ "seq") (f "seq"))
                        (= provider-name (get-in $ ["payload" "provider"]))
                        (= model (get-in $ ["payload" "model"]))
                        (not= true (get-in $ ["payload" "voided"])))
                  (store/events-of-type (st) "turn.usage"))
        (++ rescued))))
  {:answered-at answered :tried tried :rescued rescued})

(defn failover-json
  "The backup chain in the order a failing turn tries it, each backup with
  what history says of it, and every trigger with whether it is on."
  [&opt said]
  (def chain (or (config/get-in ["failover" "chain"]) (config/get-in ["backup"]) []))
  (def on (provider/failover-triggers))
  (def out @{"chain" (seq [b :in chain :when (dictionary? b)
                           :let [r (failover-record (b "provider") (b "model"))]]
                       @{"provider" (b "provider") "model" (b "model")
                         "answered_at" (or (r :answered-at) :null) "tried" (r :tried) "rescued" (r :rescued)})
             "triggers" (seq [[id words] :in provider/failover-trigger-catalog]
                          @{"id" id "label" words "on" (truthy? (index-of id on))})})
  (when said (put out "said" said))
  out)

(route "/api/gateway/failover"
       (fn [req]
         (case (method req)
           "GET" (failover-json)
           "POST" (let [body (request-json req)
                        chain (body "chain")
                        on (body "on")
                        ids (map first provider/failover-trigger-catalog)]
                    (unless (or chain on) (refuse 400 "invalid_request" "chain or on is required"))
                    (when chain
                      (unless (and (indexed? chain)
                                   (all |(and (dictionary? $)
                                              (all (fn [k] (and (string? ($ k)) (not (util/blank? ($ k))))) ["provider" "model"]))
                                        chain))
                        (refuse 400 "invalid_request" "chain must be an array of {provider, model}")))
                    (when on
                      (unless (and (indexed? on) (all |(index-of $ ids) on))
                        (refuse 400 "invalid_request" (string "on must be an array of trigger ids: " (string/join ids ", ")))))
                    (when chain
                      (config/set-in! ["failover" "chain"]
                                      (map |@{"provider" (string/trim ($ "provider")) "model" (string/trim ($ "model"))} chain)))
                    (when on
                      (config/set-in! ["failover" "on"] (filter |(index-of $ on) ids)))
                    (failover-json))
           (error-response 405 "method_not_allowed" "failover is a GET or a POST"))))

(route "/api/gateway/failover/test"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "failover test is a POST"))
         (def chain (or (config/get-in ["failover" "chain"]) (config/get-in ["backup"]) []))
         @{"results" (seq [b :in chain :when (dictionary? b)
                           :let [[ok reason seconds] (provider/probe-model (b "provider") (b "model"))]]
                       @{"provider" (b "provider") "model" (b "model") "ok" ok
                         "reason" (or reason :null) "seconds" seconds})}))

# ------------------------------------------------- the auxiliary model, the decider

(defn- names?
  "Whether REQ's JSON body names KEY, a null included (decoded, a null is
  no member at all)."
  [req key]
  (truthy? (string/find (string "\"" key "\"") (string (or (req :body) "")))))

(defn auxiliary-json
  "The auxiliary target as the wire says it: the configured pin with its
  effort and the rungs it offers, or provider and model null when none is
  configured -- side work then runs on each session's own target."
  []
  (def [p m effort configured] (side/auxiliary-model))
  @{"provider" (if configured p :null) "model" (if configured m :null)
    "effort" (if configured (or effort :null) :null)
    "efforts" (if configured (filter |(not= "off" $) provider/efforts) @[])})

(route "/api/gateway/auxiliary-model"
       (fn [req]
         (case (method req)
           "GET" (auxiliary-json)
           "POST" (let [body (request-json req)
                        p (body "provider") m (body "model")]
                    (each v [p m]
                      (unless (or (nil? v) (and (string? v) (not (empty? v))))
                        (refuse 400 "invalid_request" "provider and model must be non-empty strings")))
                    (unless (names? req "model") (refuse 400 "invalid_request" "model is required"))
                    (def effort (body "effort"))
                    (unless (or (nil? effort) (string? effort))
                      (refuse 400 "invalid_request" "effort must be a string or null"))
                    (try (side/select-auxiliary-model m :provider p :effort effort :effort-given (names? req "effort"))
                      ([e] (if (and (dictionary? e) (e :effort-refusal))
                             (refuse 400 "effort_unsupported" (e :effort-refusal))
                             (refuse 400 "unknown_provider" (string e)))))
                    (auxiliary-json))
           (error-response 405 "method_not_allowed" "auxiliary-model is a GET or a POST"))))

(defn decider-json
  "The decider general.decider_model picks, provider and model null when
  none is, and every decider /models offers."
  []
  (def d (side/decider-model))
  @{"provider" (if d (d :id) :null) "model" (if d (d :model) :null) "base_url" (if d (d :base) :null)
    "deciders" (seq [c :in (side/decider-choices)]
                 @{"id" (c :id) "name" (c :name) "model" (c :model) "base_url" (c :base)
                   "local" (side/local-address? (c :base))})})

(route "/api/gateway/decider-model"
       (fn [req]
         (case (method req)
           "GET" (decider-json)
           "POST" (let [body (request-json req)
                        p (body "provider") m (body "model")]
                    (each v [p m]
                      (unless (or (nil? v) (and (string? v) (not (empty? v))))
                        (refuse 400 "invalid_request" "provider and model must be non-empty strings")))
                    (unless (names? req "provider") (refuse 400 "invalid_request" "provider is required"))
                    (try (side/select-decider-model p :model m)
                      ([e] (refuse 400 "unknown_provider" (string e))))
                    (decider-json))
           (error-response 405 "method_not_allowed" "decider-model is a GET or a POST"))))
