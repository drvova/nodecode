# control.janet -- the gateway's observability and control routes beyond
# api.janet's: a session's timeline and request bodies, the activity read,
# how this organism runs, and a generation's plan and its folders' edits.
#
# SPDX-License-Identifier: MIT
#
# Upstream: gateway/observe.lisp (timeline, request, activity),
# gateway/control.lisp (service, stop, restart), gateway/gateway.lisp
# (generations/plan, generations/edits).
#   .../sessions/ID/timeline       GET where the session's time and money went
#   .../sessions/ID/request        GET ?turn=T&round=N: the body that call sent
#   /api/gateway/activity          GET ?range=: what the agent did, what went wrong
#   /api/gateway/service           GET how this organism runs
#   /api/gateway/stop|restart      POST
#   /api/gateway/generations/plan  GET ?to=N: what restoring N would do
#   /api/gateway/generations/edits POST {name, action}: keep or discard a
#                                  folder's uncommitted edits
#   /api/gateway/index             GET the kept definitions, ranked; POST save, forget
#   /api/gateway/sessions/import   POST a session file (application/x-ndjson)
#   backup.janet: backups, profiles; hub.janet: /api/gateway/cells/hub
# Each route is a shell over its owner and keeps nothing of its own.

(import ./util)
(import ./json)
(import ./store)
(import ./paths)
(import ./organism)
(import ./gateway)
(import ./observe)
(import ./generations)
(import ./restart)
(import ./background)
(import ./git)
(import ./knowledge)
(import ./layer)
(import ./evolve)
(import ./registry)
(import ./backup)
(import ./hub)
(import ./import/route :as import-route)

# Kept as the module loads, put on the gateway by `install!` (api.janet's
# calls it): this module rides the image packed with api.janet's.
(def- routes "[path f] for each route, in the order declared." @[])
(defn- route [path f] (array/push routes [path f]) path)
(def- response gateway/response)
(def- error-response gateway/error-response)
(def- refuse gateway/refuse)

(defn- st [] (organism/store))

# ------------------------------------------------------------- observe

(route "timeline"
       (fn [req sid] (observe/session-timeline-json (st) sid)))

(route "request"
       (fn [req sid]
         (def turn (get-in req [:query "turn"]))
         (def round (scan-number (or (get-in req [:query "round"]) "")))
         (def kept (when (and turn (int? round)) (try (observe/kept-request-body sid turn round) ([_] nil))))
         (if-let [[body previous from] kept]
           (let [[shared diverged] (observe/request-prefix-diagnosis previous body)
                 headers @{"content-type" "application/json" "cache-control" "private, no-cache"}]
             (when shared (put headers "x-shared-bytes" (string shared)) (put headers "x-diverged-in" diverged))
             (when from (put headers "x-previous" (string/join (map string from) " ")))
             (response 200 body headers))
           (error-response 404 "not_kept" "that call's request body was not kept"))))

(route "/api/gateway/activity"
       (fn [req] (observe/activity-json (or (get-in req [:query "range"]) "7d"))))

# ------------------------------------------------------------- the service

(defn serving-mode
  "How this organism runs, STATE its home's background/gateway-state:
  \"unit\" when this process is the gateway unit's, \"shell\" when a shell
  started it and holds it (it exits once no client is attached and no turn
  runs), \"serve\" when it runs headless on its own (`nodecode serve`, a
  `gateway run` by hand)."
  [&opt state]
  (def state (or state (when (background/gateway-installed?) (background/gateway-state))))
  (cond (and state (= (os/getpid) (state :main-pid))) "unit"
        (organism/state :fronted) "shell"
        "serve"))

(defn lifecycle
  "What VERB (:restart or :stop) does to this organism running as MODE:
  [text able]."
  [mode verb]
  (case [mode verb]
    # Under its unit the service manager does both, as `nodecode gateway' does.
    ["unit" :restart] ["the unit starts it again on this build, with config.jsonc as it is now" true]
    ["unit" :stop] ["the gateway is turned off, as `nodecode gateway off' does: it stops now and no longer starts at login; `nodecode gateway on' brings it back" true]
    ["serve" :stop] ["it lets the store go and exits; `nodecode serve`, or opening nodecode, starts it again" true]
    ["shell" :stop] ["a shell runs this organism for its terminal: quit that shell" false]
    # A restart, served or a shell's, execs this executable in its own
    # place once the store is let go (restart/run-again); a process that
    # serves no store of its own (an in-process gateway) has none to run.
    (if (restart/state :serving)
      ["it lets the store go and runs its own command line again: this build, with config.jsonc as it is now" true]
      ["this process was not started as `nodecode serve', so it cannot run itself again" false])))

(route "/api/gateway/service"
       (fn [req]
         (def mode (serving-mode))
         (def path (when-let [s (st)] (s :path)))
         (defn verb [v] (let [[text able] (lifecycle mode v)] @{"text" text "able" able}))
         (def o @{"pid" (os/getpid) "runs" mode
                  "unit" (if (background/gateway-unit-path) (background/gateway-unit-name) :null)
                  "gateway" (string "running: pid " (os/getpid) " on 127.0.0.1:" (gateway/state :port)
                                    (if path (string " for " path) ""))
                  "home" (paths/home) "restart" (verb :restart) "restart_idle" true "stop" (verb :stop)})
         (when path
           (put o "store" path)
           (put o "store_bytes" (or (os/stat path :size) 0)))
         o))

(defn- lifecycle-http [req verb]
  (unless (= "POST" (req :method)) (refuse 405 "method_not_allowed" (string (if (= verb :stop) "stop" "restart") " is a POST")))
  (def mode (serving-mode))
  (def [text able] (lifecycle mode verb))
  (unless able (refuse 409 "refused" text))
  # A caller from before the hold posts no body, or one that is not JSON:
  # its restart is the one it always was.
  (def idle (and (= verb :restart)
                 (= "idle" (get (try (gateway/request-json req) ([_] nil)) "when"))))
  # The process that answers is the one going away: the answer leaves first.
  (cond
    # the gateway's own page asks: the process asking is the one going away
    (= mode "unit") (ev/go (fn [] (ev/sleep 0.3)
                             (try (if (= verb :restart) (background/gateway-restart :force true)
                                    (background/gateway-off :force true))
                               ([e] (organism/notice (string "gateway: " e) :level :warning)))))
    idle (restart/run-again-when-idle)
    (= verb :restart) (ev/go (fn [] (ev/sleep 0.3) (restart/run-again)))
    (ev/go (fn [] (ev/sleep 0.3) (when-let [f (gateway/state :stop)] (f)))))
  (def out @{"runs" mode "text" text})
  (when idle (put out "when" "idle"))
  out)

(route "/api/gateway/stop" (fn [req] (lifecycle-http req :stop)))
(route "/api/gateway/restart" (fn [req] (lifecycle-http req :restart)))

# ------------------------------------------------- generations: plan, edits

(defn edit-paths
  "The paths git reports uncommitted in the folder DIR."
  [dir]
  (def r (git/git dir "status" "--porcelain"))
  (if (zero? (r :code)) (filter |(not (util/blank? $)) (util/lines (r :out))) @[]))

(defn- short [sha] (string/slice (or sha "") 0 (min 7 (length (or sha "")))))

(defn restore-plan
  "What restoring generation N would do to the folders as they stand:
  [steps manifest], each step [verb name detail] -- :keep (stays), :layer
  (moves to SHA), :edits (moves once its edits are kept or discarded),
  :install (comes back from the trash), :uninstall (goes), :refuse."
  [n]
  (def g (or (generations/find-gen n) (refuse 404 "unknown_generation" (string "no generation " n))))
  (def want (g "heads"))
  (def cells-dir (paths/cells-dir))
  (def trash (util/path-join cells-dir ".trash"))
  (def steps @[])
  (each name (sort (util/list-dir cells-dir))
    (def d (util/path-join cells-dir name))
    (when (and (not (string/has-prefix? "." name)) (git/repo? d) (nil? (want name)))
      (array/push steps [:uninstall name nil])))
  (each name (sort (keys want))
    (def sha (want name))
    (def d (util/path-join cells-dir name))
    (cond
      (not (util/dir? d))
      (if (find |(and (string/has-prefix? (string name "-") $)
                      (zero? ((git/git (util/path-join trash $) "cat-file" "-e" sha) :code)))
                (util/list-dir trash))
        (array/push steps [:install name sha])
        (array/push steps [:refuse name (string name " cannot come back: its history is gone")]))
      (= sha (git/head d)) nil
      (not (empty? (edit-paths d))) (array/push steps [:edits name sha])
      (array/push steps [:layer name sha])))
  [steps g])

(defn plan-lines
  "STEPS as a look ahead says them before generation N is restored."
  [steps n version]
  (def out @[])
  (each [verb name detail] steps
    (case verb
      :layer (array/push out (string name " to " (short detail)))
      :edits (array/push out (string name " to " (short detail) ", once its uncommitted edits are kept or discarded"))
      :install (array/push out (string name " comes back"))
      :uninstall (array/push out (string name " goes: generation " n " never had it"))
      nil))
  (when (and version (not= version organism/version))
    (array/push out (string "nodecode stays at " organism/version "; generation " n " ran " version)))
  out)

(defn- edits-json [names]
  (seq [name :in names] @{"name" name "count" (length (edit-paths (util/path-join (paths/cells-dir) name)))}))

(defn generation-plan-json
  "The plan route's answer for generation TO."
  [to]
  (def [steps g] (restore-plan to))
  (def refusals (seq [[verb _ reason] :in steps :when (= verb :refuse)] reason))
  @{"to" to "sealed_at" (or (g "at") :null) "lines" (plan-lines steps to (g "version"))
    "refusal" (if (empty? refusals) :null (string/join refusals "; "))
    "edits" (edits-json (seq [[verb name] :in steps :when (= verb :edits)] name))})

(route "/api/gateway/generations/plan"
       (fn [req]
         (def to (scan-number (or (get-in req [:query "to"]) "")))
         (unless (int? to) (refuse 400 "invalid_request" "plan takes ?to=N, a generation's number"))
         (generation-plan-json to)))

(defn- seal-words [g]
  (if g (string "sealed as generation " (g "n")) "it seals once the folder proves"))

(defn- edits-folder [name]
  (def d (util/path-join (paths/cells-dir) (string name)))
  (unless (and (not (string/has-prefix? "." name)) (not (string/find "/" name)) (git/repo? d))
    (refuse 404 "unknown_folder" (string "no cell folder named " name)))
  d)

(defn keep-edits
  "Commit every uncommitted edit of the folder NAME as one commit and seal
  what it leaves: [sha generation], sha \"\" when nothing was uncommitted."
  [name]
  (def d (edits-folder name))
  (def before (git/head d))
  (def after (git/commit-all d "keep the uncommitted edits"))
  [(if (= before after) "" (short after)) (generations/seal! (string "kept " name "'s edits"))])

(defn discard-edits
  "Set every uncommitted edit of the folder NAME aside into its repository's
  stash and seal what it leaves: [count generation]."
  [name]
  (def d (edits-folder name))
  (def n (length (edit-paths d)))
  (when (pos? n)
    (git/ok! (git/git d "stash" "push" "--include-untracked" "-m" "discarded the uncommitted edits") "stash"))
  [n (generations/seal! (string "discarded " name "'s edits"))])

(route "/api/gateway/generations/edits"
       (fn [req]
         (unless (= "POST" (req :method)) (refuse 405 "method_not_allowed" "edits is a POST"))
         (def body (gateway/request-json req))
         (def name (body "name"))
         (def action (body "action"))
         (unless (and (string? name) (index-of action ["keep" "discard"]))
           (refuse 400 "invalid_request" "edits takes {\"name\": FOLDER, \"action\": \"keep\" or \"discard\"}"))
         @{"text" (if (= action "keep")
                    (let [[sha g] (keep-edits name)]
                      (if (empty? sha) (string name " had nothing uncommitted to keep; " (seal-words g))
                        (string "Kept " name "'s uncommitted edits as " sha "; " (seal-words g))))
                    (let [[n g] (discard-edits name)]
                      (string "Discarded " n " uncommitted edit" (if (= n 1) "" "s") " in " name
                              " (git stash list there still has them); " (seal-words g))))}))

# --------------------------------------------------------------- the index
# Every definition the organism keeps, as the index ranks them
# (knowledge.janet).  A save is an eval of the definition's own text, kept
# as the eval seam keeps one; a forget takes a memory or skill's file out,
# or forgets a layer definition, the same way.

(defn- index-ctx [] @{:session-id "operator, on the web page"})

(defn- definition-name
  "The name the one top-level FORM defines, or nil."
  [form]
  (when (and (tuple? form) (>= (length form) 2) (symbol? (form 0)))
    (def head (string (form 0)))
    (def n (form 1))
    (when (and (index-of head ["defn" "defn-" "defmacro" "defmacro-" "def" "def-" "var" "varfn"
                               "define-memory" "define-skill"])
               (or (symbol? n) (string? n)))
      (string n))))

(defn index-keep
  "Keep TEXT, one definition of NAME, as the eval seam keeps it: refused
  when it does not read, holds more than one form, or defines another name.
  => what the keeper said."
  [name text]
  (def forms (try (evolve/read-cell text) ([e] (refuse 400 "invalid_request" (string "the text does not read: " e)))))
  (unless (= 1 (length forms)) (refuse 400 "invalid_request" "the text is one definition"))
  (def form ((first forms) :form))
  (def defined (definition-name form))
  (unless (and defined (= (string/ascii-lower defined) (string/ascii-lower name)))
    (refuse 400 "invalid_request"
            (if defined (string "the text defines " defined ", not " name ": a new name is a new definition")
              "the text defines nothing")))
  (def ctx (index-ctx))
  (def [ok err] (try (do (with-dyns [:nc/ctx ctx]
                           (registry/transact (fn [] (evolve/eval-form (evolve/rewrite form text ctx)))))
                       [true nil])
                  ([e] [false e])))
  (unless ok (refuse 400 "refused" (string err)))
  (string/join (or (ctx :receipts) []) "\n"))

(defn index-forget
  "Forget NAME: a memory or skill's file, else a layer definition."
  [name]
  (if (find |(= (string/ascii-lower name) ($ :name)) (filter |(not= "definition" ($ :kind)) (knowledge/entries)))
    (do (layer/forget-knowledge! [name] :session "operator, on the web page")
      (knowledge/note-use name "forget" :session "operator, on the web page")
      (string "[knowledge: forgot " name "]"))
    (let [ctx (index-ctx)]
      (def [ok err] (try (do (evolve/forget-definition ctx (symbol name)) [true nil]) ([e] [false e])))
      (unless ok (refuse 400 "refused" (string err)))
      (string/join (or (ctx :receipts) []) "\n"))))

(route "/api/gateway/index"
       (fn [req]
         (if (= "POST" (req :method))
           (let [body (gateway/request-json req)
                 name (body "name")]
             (unless (and (string? name) (not (util/blank? name))) (refuse 400 "invalid_request" "name must be a non-empty string"))
             (knowledge/index-json
               (case (body "op")
                 "save" (index-keep name (or (body "text") (refuse 400 "invalid_request" "a save carries its text")))
                 "forget" (if (peg/match '(* (some (+ :w (set "*+._<>=%!?&/-"))) -1) name)
                            (index-forget name)
                            (refuse 400 "invalid_request" (string name " is no name a definition takes")))
                 (refuse 400 "invalid_request" "op is save or forget"))))
           (if-let [name (get-in req [:query "name"])]
             (let [e (or (find |(= (string/ascii-lower name) ($ :name)) (knowledge/entries))
                         (refuse 404 "not_found" (string "nothing kept is named " name)))
                   o (knowledge/definition-json e (knowledge/knowledge-stats) false)]
               (put o "text" (or (util/slurp-or (e :path)) ""))
               @{"definition" o})
             (knowledge/index-json)))))

# ------------------------------------------------------------ session import
# Upstream store/sessions.lisp IMPORT-SESSIONS and the gateway's
# /sessions/import.  A session file EXPORT-SESSIONS (api.janet) wrote, or
# several run together, recreated: every fact lands again in the order it
# had, keeping its event and turn ids, its clock and its envelope, under a
# new log position.  The positions a payload names -- a fork's
# `fork_cursor` into the parent it names (moved only when that parent comes
# in with it) and a capture's `anchor-position` -- move with the rows: a
# position lands where the newest row at or below it landed, so every row a
# watermark covered stays under it.  A composed ancestor the store already
# holds keeps its rows and positions and is composed in place.  Everything
# is checked before the first fact is written; a session the store holds
# already refuses the whole file.

(def sessions-file-format "The header word of a session file this port writes." "nodecode-janet-sessions")
(def session-import-bytes "The largest session file an import reads." (* 128 1024 1024))
(def- position-keys "The payload keys whose integer is a log position." ["fork_cursor" "anchor-position"])

(defn- file-refusal [& parts] (refuse 400 "invalid_file" (string ;parts)))

(defn read-session-file
  "TEXT, a session file or several run together: [named ancestors rows],
  the sessions its headers name in their order, the composed ancestors
  beside them, its facts by event id (a fact seen twice kept once)."
  [text]
  (def headers @[])
  (def rows @{})
  (var line 0)
  (each l (string/split "\n" text)
    (++ line)
    (unless (util/blank? l)
      (def o (try (json/decode l) ([_] nil)))
      (unless (dictionary? o) (file-refusal "line " line " is not a JSON object"))
      (cond
        (o "format")
        (do (unless (and (= sessions-file-format (o "format")) (= 1 (o "version")))
              (file-refusal "the header says " (o "format") " version " (o "version")))
          (array/push headers o))
        (dictionary? (o "events"))
        (let [e (o "events")]
          (unless (and (int? (e "seq")) (string? (e "event_id")) (string? (e "session_id")) (string? (e "type")))
            (file-refusal "a log row has no position, event id or session"))
          (put rows (e "event_id") e))
        (file-refusal "a line is neither a header nor a row"))))
  (defn listed [k] (distinct (mapcat |(let [v (get $ k)] (if (indexed? v) v [])) headers)))
  (def named (listed "sessions"))
  (def ancestors (filter |(not (index-of $ named)) (listed "ancestors")))
  (unless (and (not (empty? named)) (all string? [;named ;ancestors]))
    (file-refusal "no header names its sessions"))
  [named ancestors rows])

(defn import-sessions
  "Recreate the sessions of TEXT, a session file: {sessions kept events}."
  [st text]
  (def [named ancestors rows] (read-session-file text))
  (defn exists? [id] (truthy? (store/session st id)))
  (def kept (filter exists? ancestors))
  (def incoming (filter |(not (index-of $ kept)) [;named ;ancestors]))
  (def present (filter exists? named))
  (unless (empty? present)
    (refuse 409 "session_exists" (string "this store holds " (string/join present ", ") " already")))
  (def log (sort-by |($ "seq") (filter |(not (index-of ($ "session_id") kept)) (values rows))))
  (each r log
    (unless (index-of (r "session_id") incoming)
      (file-refusal "a row of " (r "session_id") ", which no header names")))
  (each id incoming
    (unless (find |(and (= id ($ "session_id")) (= "session.created" ($ "type"))) log)
      (file-refusal id " has no created fact")))
  (def landed @[])
  (defn here [old]
    (if (and (int? old) (pos? old))
      (do (var at 0)
        (each [o n] landed (when (<= o old) (set at n)))
        at)
      old))
  (each r log
    (def payload (if (dictionary? (r "payload")) (table ;(kvs (r "payload"))) @{}))
    (each k position-keys
      (def old (payload k))
      (when (and (int? old) (or (not= k "fork_cursor") (index-of (payload "parent") incoming)))
        (put payload k (here old))))
    (def e (store/append st (r "session_id") (r "type") payload
                         :turn-id (r "turn_id") :command-id (r "command_id")
                         :schema-version (r "schema_version") :occurred-at (r "occurred_at")
                         :event-id (r "event_id")))
    (array/push landed [(r "seq") (e "seq")]))
  @{"sessions" incoming "kept" kept "events" (length landed)})

(route "/api/gateway/sessions/import"
       (fn [req]
         (unless (= "POST" (req :method)) (refuse 405 "method_not_allowed" "import is a POST"))
         (def media (string/ascii-lower (util/trim (first (string/split ";" (or (get-in req [:headers "content-type"]) ""))))))
         (def body (or (req :body) ""))
         (cond
           (not= media "application/x-ndjson")
           (error-response 415 "unsupported_media_type" "a session file is application/x-ndjson")
           (empty? body) (error-response 400 "invalid_file" "the body is empty")
           (> (length body) session-import-bytes)
           (error-response 413 "request_too_large"
                           (string "a session file this route reads is at most " (div session-import-bytes (* 1024 1024)) " MiB"))
           (import-sessions (st) body))))

(defn install!
  "Put this module's routes on the gateway (backup.janet's first, as loading them did)."
  []
  (backup/install!)
  (each [path f] routes (gateway/route path f)))
