# api.janet -- the gateway's HTTP routes: what a client with no image of
# its own (the web cell's page, a shell in another process) reads and
# changes over the operator's Bearer token.
#
# SPDX-License-Identifier: MIT
#
# Upstream's gateway.lisp, files.lisp and control.lisp route families,
# ported where this port has the subsystem behind them:
#   /api/gateway/sessions        GET the directory in fork-tree order (?limit=N
#                                its newest; &total=1 and how many there
#                                are; &include=ID,ID those too, however
#                                old; &search=TEXT those it finds); POST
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
#   /api/gateway/target, models, model, slash, btw, folder, identity, logs,
#   cells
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
(import ./catalog)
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
(import ./images)
(import ./usage)
(import ./backup)
(import ./profiles)
(import ./verbs)
(import ./knowledge)
(import ./settings)
(import ./update)
(import ./observe)
(import ./background)
(import ./tui/slash :as tslash)
(import ./tui/format :as tfmt)
(import ./import/route :as import-route)

# The routes are kept here as the module loads and put on the gateway's
# table by `install!`, which the gateway calls the first time it is asked
# (gateway.janet): in the built executable this module rides the image
# packed (slot.janet), so a launch that never asks the gateway -- every
# client command, the organism idle -- never unpacks it.
(def- routes "[path f] for each route, in the order declared." @[])
(defn- route [path f] (array/push routes [path f]) path)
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

(defn- standby [sid] (get-in gateway/state [:standby sid]))

# ------------------------------------------------------------- the directory

(defn- events-of [sid] (store/session-events (st) sid))

(defn- message-count [sid]
  (+ (count store/prompt-input? (store/session-events-of-type (st) sid "turn.input_committed"))
     (length (get-in (store/session (st) sid) [:types "turn.assistant_message_completed"] []))))

(defn- turn-count
  "The turns SID's conversation holds now, as /export and /context count
  them: those on its head's chain, a fork's carried ones among them.  A
  steer is no turn of its own, and a turn /undo left is not held."
  [sid]
  (length (first (checkpoint/visible-turn-set (st) sid))))

(defn- prompt-texts
  "What each prompt an operator gave in EVENTS said, a steer's too, each
  cut to a few hundred characters: what the sessions list searches, so a
  renamed session is still found by what was asked in it."
  [events]
  (seq [e :in events
        :when (and (store/prompt-input? e) (not= "wake" (get-in e ["payload" "kind"])))
        :let [m (string/trim (or (get-in e ["payload" "message"]) ""))]
        :unless (empty? m)]
    (if (> (length m) 300) (string/slice m 0 300) m)))

(defn- relation
  "How a directory row hangs under its parent: inherited (a fork, which
  composes the parent's history), detached (a node spawned from another
  that begins fresh), nil for a session that began on its own."
  [s]
  (cond (nil? (s "parent")) nil
        (s "anchor-turn-id") "inherited"
        "detached"))

(defn- entry-json [s depth lanes fork]
  (def naming (gateway/naming-events (s :id)))
  (def title (s "title"))
  @{"id" (s :id)
    "relation" (or (relation s) :null)
    "source" :null
    "title" (or title :null)
    "prompt" (or (store/first-prompt-line naming) :null)
    "prompts" (prompt-texts naming)
    "semantic_summary" @{"title" (or title :null)}
    "created_at" (or (s :created-at) "")
    "updated_at" (or (s :updated-at) "")
    "working_directory" (or (s "cwd") "")
    "parent_id" (or (s "parent") :null)
    "message_count" (message-count (s :id))
    "turn_count" (turn-count (s :id))
    # Its turns are all off the chain, a /redo away: a count of 0 is not all.
    "rewound_to_start" (checkpoint/rewound-to-start? (st) (s :id))
    "depth" depth
    "lanes" lanes
    "fork" fork
    "waits" (if (= "turn.failed" (get (store/session-newest-of-type (st) (s :id) store/terminal-kinds) "type")) @{"why" "failed"} :null)})

(defn- search-rank
  "How well session S answers TEXT, in lower case: 0 named or with the id it
  gives, 1 begun by it, 2 holding it in its name, its folder or what was
  asked in it, 3 with each of its WORDS in the name; nil not at all.  What
  is looked through is kept on S until it has another event."
  [s text words]
  (def at (last (s :seqs)))
  (unless (= at (get-in s [:search 0]))
    (def naming (gateway/naming-events (s :id)))
    (def name (or (s "title") (store/first-prompt-line naming)))
    (put s :search [at (when name (string/ascii-lower (string/trim name)))
                    (string/ascii-lower (string/join [(or name "") (or (s "cwd") "") ;(prompt-texts naming)] "\n"))]))
  (def [_ own whole] (s :search))
  # A fork with no name of its own goes by its parent's, which may change.
  (def name (or own (string/ascii-lower (gateway/shown-name (s :id)))))
  (def id (string/ascii-lower (s :id)))
  (cond (or (= text name) (= text id) (= (string "s-" text) id)) 0
        (or (string/has-prefix? text name) (string/has-prefix? text id) (string/has-prefix? (string "s-" text) id)) 1
        (or (string/find text whole) (string/find text name)) 2
        (all |(string/find $ name) words) 3))

(defn- keep-with-above "Put in KEPT the id of session S and of those it hangs from." [kept s]
  (var up s)
  (while (and up (not (kept (up :id))))
    (put kept (up :id) true)
    (set up (when (up "parent") (store/session (st) (up "parent"))))))

(defn- found-sessions
  "[SESSIONS TOTAL]: of ALL, newest first, the LIMIT that answer TEXT best,
  with those they hang from, and how many answer it."
  [all text limit]
  (def text (string/ascii-lower (util/trim text)))
  (def words (util/words text))
  (def found @[])
  (eachp [i s] all
    # The first search of a big home reads every prompt: others get their turns.
    (when (= 99 (% i 100)) (ev/sleep 0))
    (when-let [rank (search-rank s text words)] (array/push found [rank i s])))
  (def kept @{})
  (each [_ _ s] (take limit (sort found)) (keep-with-above kept s))
  [(filter |(kept ($ :id)) all) (length found)])

(defn- newest-sessions
  "[SESSIONS TOTAL]: of ALL, newest first, the first LIMIT something was said
  in (or that have a fork or are a named one: tui/commands'
  listable-sessions), the empty ones between them too, and how many there are.
  The sessions INCLUDE names, and those they hang from, are among them
  however old."
  [all limit include]
  (def kept @{})
  (each id include (keep-with-above kept (store/session (st) id)))
  (def parents (tabseq [s :in all :when (s "parent")] (s "parent") true))
  (var total 0)
  (def out @[])
  (each s all
    (when (or (< total limit) (kept (s :id))) (array/push out s))
    (when (or (s :prompted) (parents (s :id)) (and (s "parent") (s "title"))) (++ total)))
  [out total])

(defn- session-json [s]
  (def out @{"session_id" (s :id) "cwd" (s "cwd") "parent" (or (s "parent") :null)
             "created_at" (s :created-at) "title" (gateway/shown-name (s :id))})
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

(def folder-refusal "Why no session can work in PATH (resolved), or nil." util/folder-refusal)

(defn- target-refusal
  "Why PROVIDER cannot serve a turn, or nil."
  [provider-name]
  (when provider-name
    (def t (provider/target {"provider" provider-name "model" "x"}))
    (when (nil? (t "spec"))
      (string "no provider named " provider-name " is configured"))))

(defn- offered-model-ids
  "The ids PROVIDER's own model listing offers: the cached one while it is
  fresh, or whatever its age when it lists MODEL -- a pick off the list the
  shell shows lands at once, ahead of the prompt sent after it -- else asked
  now within the listing deadline; nil when no listing answers. An answer
  asked here is not written to the cache."
  [p model]
  (def e (provider/provider-models-entry p))
  (def rows
    (if (and e (or (and (e :fresh) (nil? (e :error)))
                   (find |(= model (get $ "id")) (e :models))))
      (e :models)
      (when (and (provider/provider-models-path) (index-of p (provider/listable-provider-ids)))
        (try (first (ev/with-deadline provider/provider-models-fetch-seconds
                      (provider/list-provider-models p)))
          ([_] nil)))))
  (def ids (seq [r :in (or rows []) :when (and (dictionary? r) (string? (r "id")))] (r "id")))
  (unless (empty? ids) ids))

(defn- check-effort "Refuse a body's EFFORT that is no string and no null." [effort]
  (unless (or (nil? effort) (string? effort))
    (refuse 400 "invalid_request" "effort must be a string or null")))

(defn- check-target "Refuse a body's provider P or model M that is set and no word." [p m]
  (each v [p m]
    (unless (or (nil? v) (and (string? v) (not (empty? v))))
      (refuse 400 "invalid_request" "provider and model must be non-empty strings"))))

(defn model-unoffered
  "Upstream's check-model-offered as a refusal: why PROVIDER cannot be asked
  for MODEL -- its listing answers and lacks the id -- or nil when it can:
  an id providers.<id>.models declares, its own models.dev entry holds or
  its listing offers, or any id when no listing answers."
  [p m]
  (unless (or (nil? p) (nil? m)
              (find |(and (dictionary? $) (= m ($ "id"))) (or (config/get-in ["providers" p "models"]) []))
              (find |(= p ($ 0)) (or (catalog/rows m) [])))
    (when-let [ids (offered-model-ids p m)]
      (unless (index-of m ids)
        (def shown (sort (array ;ids)))
        (string p " lists no model " (describe m) "; pick one it lists: "
                (string/join (array/slice shown 0 (min 12 (length shown))) ", ")
                (if (> (length shown) 12) (string " and " (- (length shown) 12) " more") "")
                " (or declare it under providers." p ".models if " p " serves it unlisted)")))))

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
  (when-let [why (side/effort-refusal (target "effort") :provider (target "provider") :model (target "model"))]
    (refuse 400 "effort_unsupported" why))
  (put-in gateway/state [:standby id]
          @{:cwd cwd :parent parent :anchor anchor :kind "client" :at (os/time)
            # The parent's log as the fork saw it: its evictions so far carry.
            :seen (when parent (store/session-cursor (st) parent))
            :pin (unless (empty? target)
                   (let [t (provider/target target)]
                     @{"provider" (t "provider") "model" (t "model") "effort" (target "effort")}))})
  (gateway/keep-standby!)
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
                       text (get-in req [:query "search"])
                       counted (or text (flag? req "total"))
                       [cut total] (cond text (found-sessions all text (or limit math/inf))
                                         counted (newest-sessions all (or limit math/inf) (string/split "," (get-in req [:query "include"] "")))
                                         [(if limit (take limit all) all)])
                       rows (seq [[s depth lanes fork] :in (util/tree-order cut |($ :id) |($ "parent"))] (entry-json s depth lanes fork))]
                   (if counted @{"sessions" rows "total" total} rows))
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
  (turn/set-session-title sid title)
  (gateway/shown-name sid))

(route "title"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "title is a POST"))
         (def title ((request-json req) "title"))
         (unless (string? title) (refuse 400 "invalid_request" "title must be a string"))
         (when-let [why (tfmt/unseen-name title)] (refuse 400 "invalid_request" why))
         # Another session named so, case aside, is said: the list would
         # show two rows alike, and /resume NAME could not tell them apart.
         # Listed once it has a prompt; a fork /context or /btw made durable
         # by its name already (tui/commands' listable-sessions).  One named
         # and left before its first prompt is in no list: its name is free.
         (defn listed? [s] (or (s :prompted) (and (s "parent") (s "title"))))
         (defn shared [out]
           (def t (string/ascii-lower (string/trim (out "title"))))
           (when (and (not (util/blank? title))
                      (find |(and (not= sid ($ :id)) (listed? $) (string? ($ "title")) (= t (string/ascii-lower (string/trim ($ "title")))))
                            (store/sessions (st))))
             (put out "same_name" true))
           out)
         # A session standing by keeps the name for its first prompt, as
         # it keeps a pin (gateway/materialize-standby).
         (shared
           (if-let [sb (standby sid)]
             (let [t (first (tfmt/session-name title))]
               (put sb :title (if (empty? (string/trim t)) nil t))
               (gateway/keep-standby!)
               # The name now in effect, as set-title! answers: cleared, a fork's `Fork of ...'.
               @{"session_id" sid "title" (gateway/shown-name sid) "pending" true})
             (let [t (set-title! sid title)
                   unsent (when-let [s (store/session (st) sid)] (not (listed? s)))]
               (if unsent @{"session_id" sid "title" t "pending" true} @{"session_id" sid "title" t}))))))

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

(defn- endpoint-of [t] (provider/endpoint-url t))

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
    # Whether a rung was chosen: without one the session runs on Default.
    "effort_set" (t "effort_set")
    "efforts" (side/effort-choices :provider (t "provider") :model (t "model"))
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

(defn- names?
  "Whether REQ's JSON body names KEY, a null included (decoded, a null is
  no member at all)."
  [req key]
  (truthy? (string/find (string "\"" key "\"") (string (or (req :body) "")))))

(defn- rung-dropped
  "EFFORT when the (PROVIDER, MODEL) target does not offer it, else nil:
  the rung a model change cannot carry."
  [effort provider-name model]
  (when effort
    (def t (provider/target (tabseq [[k v] :pairs {"provider" provider-name "model" model} :when v] k v)))
    (when (side/effort-refusal effort :provider (t "provider") :model (t "model")) effort)))

(defn- set-default!
  "Move general.default_model to PROVIDER-NAME's MODEL and EFFORT, each
  kept as it was when nil.  A move to another model keeps the old rung
  only where the new model offers it; the rung it drops is returned."
  [provider-name model effort]
  (def dm (table ;(kvs (or (config/get-in ["general" "default_model"]) {}))))
  (when provider-name (put dm "provider" provider-name))
  (when model (put dm "model" model))
  (when effort (put dm "effort" effort))
  (config/set-in! ["general" "default_model"] dm)
  (def dropped (when (and (nil? effort) (or provider-name model))
                 (rung-dropped (dm "effort") (dm "provider") (dm "model"))))
  (when dropped (config/set-in! ["general" "default_model" "effort"] :remove))
  dropped)

(defn- pin! [sid pin]
  (if (standby sid)
    (do (put (standby sid) :pin pin) (gateway/keep-standby!))
    (store/append (st) sid "session.model_selected" pin)))

(route "model"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "model is a POST"))
         (def body (request-json req))
         (def p (body "provider"))
         (def m (body "model"))
         (check-target p m)
         (def old (pin-of sid))
         (when m
           (when-let [why (model-unoffered (or p (old "provider") ((provider/target) "provider")) m)]
             (refuse 400 "unknown_provider" why)))
         # After the listing's wait: the provider may have been removed meanwhile.
         (when-let [why (target-refusal p)] (refuse 400 "unknown_provider" why))
         # The session's rung goes with it only where the new model offers it.
         (def pin-dropped (rung-dropped (old "effort") p m))
         (pin! sid @{"provider" p "model" m "effort" (unless pin-dropped (old "effort"))})
         (var default-dropped nil)
         (defn default-named [] (let [d (provider/target)] [(d "provider") (d "model")]))
         (def default-was (default-named))
         (def [ok why] (if (or p m) (try (do (set default-dropped (set-default! p m nil)) [true nil]) ([e] [false (string e)])) [nil nil]))
         (broadcast-model-changed sid)
         (def out @{"session_id" sid "selected_provider" (or p :null) "selected_model" (or m :null)})
         (when-let [r (or pin-dropped default-dropped)] (put out "effort_dropped" r))
         # Another model for new sessions too, for the shell to say.
         (unless (deep= default-was (default-named)) (put out "default_moved" true))
         (when (not (nil? ok)) (put out "shared_config" (if ok "saved" "failed")))
         (when why (put out "shared_config_error" why))
         out))

(route "effort"
       (fn [req sid]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "effort is a POST"))
         (def effort ((request-json req) "effort"))
         (check-effort effort)
         (when-let [why (let [p (provider/target (tabseq [[k v] :pairs (pin-of sid) :when v] k v))]
                          (side/effort-refusal effort :provider (p "provider") :model (p "model")))]
           (refuse 400 "effort_unsupported" why))
         (def old (pin-of sid))
         # the default follows when the session runs on the default's model:
         # a rung, or Default (null), the model's own -- a default effort left
         # behind would answer for the session's none.  A session pinned to
         # another model keeps its rung to itself: it was checked against that
         # model's ladder, not the default's.
         (def runs (provider/target (tabseq [[k v] :pairs old :when v] k v)))
         (def d (provider/target))
         (def follows (and (= (runs "provider") (d "provider")) (= (runs "model") (d "model"))))
         # Null waits for the default to let its rung go: where that cannot be
         # written it is refused, the session as it was.
         (when (and follows (nil? effort) (config/get-in ["general" "default_model" "effort"]))
           (config/set-in! ["general" "default_model" "effort"] :remove))
         (pin! sid @{"provider" (old "provider") "model" (old "model") "effort" effort})
         # A rung is the session's by now: a default that cannot be written is
         # said beside it, as the model route says it.
         (def why (when (and follows effort)
                    (try (do (set-default! nil nil effort) nil) ([e] (string e)))))
         (broadcast-model-changed sid)
         (def out (target-json sid))
         (when follows (put out "shared_config" (if why "failed" "saved")))
         (when why (put out "shared_config_error" why))
         out))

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
                        p (body "provider") m (body "model") ep (body "endpoint")
                        # The default's own rung (null: the model's own), checked
                        # against the default's ladder, the model this call lands
                        # included: no session's model has a say in it.
                        effort-named (names? req "effort") effort (body "effort")]
                    (each v [p m ep]
                      (unless (or (nil? v) (and (string? v) (not (empty? v))))
                        (refuse 400 "invalid_request" "provider, model, and endpoint must be non-empty strings")))
                    (check-effort effort)
                    (unless (or p m ep effort-named)
                      (refuse 400 "invalid_request" "at least one of provider, model, endpoint, effort is required"))
                    (when-let [why (target-refusal p)] (refuse 400 "unknown_provider" why))
                    (when m
                      (when-let [why (model-unoffered (or p ((provider/target) "provider")) m)]
                        (refuse 400 "unknown_provider" why)))
                    (when effort-named
                      (when-let [why (let [d (provider/target (tabseq [[k v] :pairs {"provider" p "model" m} :when v] k v))]
                                       (side/effort-refusal effort :provider (d "provider") :model (d "model")))]
                        (refuse 400 "effort_unsupported" why)))
                    (var dropped nil)
                    (def [ok why] (try (do (set dropped (set-default! p m effort))
                                         (when (and effort-named (nil? effort)
                                                    (config/get-in ["general" "default_model" "effort"]))
                                           (config/set-in! ["general" "default_model" "effort"] :remove))
                                         (when ep
                                           (def lane (or p ((provider/target) "provider")
                                                         (refuse 400 "invalid_request" "an endpoint needs a provider")))
                                           (config/set-in! ["providers" lane "base_url"] ep))
                                         [true nil])
                                    ([e] (if (and (dictionary? e) (e :refusal)) (error e) [false (string e)]))))
                    (broadcast-model-changed)
                    (def out (model-json))
                    (when (and dropped (not effort-named)) (put out "effort_dropped" dropped))
                    (put out "shared_config" (if ok "saved" "failed"))
                    (when why (put out "shared_config_error" why))
                    out)
           (error-response 405 "method_not_allowed" "model is a GET or a POST"))))

(route "/api/gateway/models"
       (fn [req]
         (def [models unlisted] (provider/model-choices))
         (def listable (provider/listable-provider-ids))
         (def ps @[])
         (each [p spec] (sort-by first (pairs (provider/providers)))
           (def key (try (provider/credential p spec) ([_] nil)))
           (def base (or (get spec "base_url") ""))
           (def refusal (target-refusal p))
           (def row @{"id" p "connected" (and (string? key) (not= key "public"))
                      "listable" (truthy? (or (get spec "models") (index-of p listable)))
                      "local" (provider/local-endpoint? base)
                      "ready" (nil? refusal)})
           (when refusal (put row "refusal" refusal))
           (array/push ps row))
         @{"models" models "unlisted" unlisted "providers" ps "offers" @[]}))

(route "/api/gateway/provider-models/refresh"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "provider-models/refresh is a POST"))
         (def ids ((request-json req) "ids"))
         (unless (and (indexed? ids) (not (empty? ids)) (all string? ids))
           (refuse 400 "invalid_request" "ids must be a non-empty array of provider ids"))
         @{"refreshed" (or (provider/refresh-provider-models ids) @[])}))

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

(defn identity-json
  "Who serves: the identity route and the overview share it."
  []
  @{"service" "nodecode-gateway"
    "protocol_version" gateway/protocol-version
    "pid" (os/getpid)
    "store_open" (truthy? (organism/state :store))
    # eval is the turn's own tool; the rest are what cells registered.
    "tools" @["eval" ;(sort (filter |(not= "eval" $) (map string (keys turn/tools))))]
    "version" organism/version
    "build" organism/version
    "runtime" (or (update/runtime-directory) :null)
    "profile" (paths/profile-name)
    "started_at" (or (gateway/state :started-at) :null)
    "notices" (seq [[_ n] :in (sort (pairs (organism/state :notices)))] (n :text))})

(route "/api/gateway/identity" (fn [req] (identity-json)))

(def- log-window (* 1024 1024))

(route "/api/gateway/logs"
       (fn [req]
         (def lines (min 2000 (or (query-integer req "lines") 200)))
         (def after (when-let [a (get-in req [:query "after"])] (scan-number a)))
         (def path (paths/log-path))
         (unless (util/file? path)
           (refuse 400 "no_log" (string "this organism writes to the terminal it was started in and keeps no log; "
                                        "run it as the gateway (`nodecode gateway on') to keep one")))
         (def end (or (util/file-length path) 0))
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
    (when-let [why (cells/cell-off-refusal name)] (put row "kept" why)))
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
  (def already (and (util/dir? dir) (cells/enabled? name) (= :loaded (get-in cells/state [:cells name :status]))))
  (when (and commit (not (util/dir? dir))) (hub/install name :commit commit))
  (if (util/dir? dir)
    (let [rec (get-in cells/state [:cells name])]
      (when (= false (config/get-in ["cells" name "enabled"]))
        (config/set-in! ["cells" name "enabled"] true))
      (unless (and rec (= :loaded (rec :status))) (cells/reload-cell name)))
    (cells/install name))
  (def rec (get-in cells/state [:cells name]))
  (string name (if already " is already on" " is on")
          (if (and rec (rec :error)) (string "; it did not start: " (util/first-line (rec :error))) "")))

(defn switch-cell-off [name]
  (when-let [why (cells/cell-off-refusal name)] (refuse 400 "refused" (string name " stays on: " why)))
  (def present (util/dir? (util/path-join (paths/cells-dir) name)))
  (cond
    (and present (or (cells/enabled? name) (= :loaded (get-in cells/state [:cells name :status]))))
    (do (cells/remove-cell name) (string name " is off"))
    (or present (cells/shipped name)) (string name " is already off")
    (refuse 400 "refused" (string name " is not in " (paths/cells-dir)))))

(route "/api/gateway/cells"
       (fn [req]
         # Who asks, for a cell that answers cell-off-refusal by it.
         (with-dyns [:gateway-request req]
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
             (error-response 405 "method_not_allowed" "cells is a GET or a POST")))))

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

(defn- folder-row [folder dir name]
  (def path (util/path-join dir name))
  (def l (os/lstat path))
  (when l
    # A junction or link on Windows, whose lstat follows it, is told by its
    # reparse point (util/link?): it is listed by where it leads.
    (if (not (util/link? path))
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
                         (when stat (put e "modified" (util/iso-second (stat :modified))))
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
  (def enc (util/percent-encode name))
  (string "attachment; filename=\"" ascii "\"; filename*=UTF-8''" enc))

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
                (when (util/plain-text? b) b))))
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
        "modified" (util/iso-second (stat :modified))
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

(defn evict!
  "Fold SID's oldest turns out of its context: PERCENT of the turns it holds
  (half by default, never the newest) or THROUGH a turn. {:count :ids :kept},
  or the refusal."
  [sid percent through]
  # The turns /context's history lists, numbered as it numbers them: the
  # head's retained turns, a fork's carried ones too (its requests send
  # them), never a branch /undo or /tree left.
  (def units (context/turn-units (st) sid nil))
  (def kept (map |($ :turn-id) units))
  (defn named [u] (string "t" (u :number)))
  (def held (cond (empty? units) "no turn"
                  (= 1 (length units)) (named (first units))
                  (string (named (first units)) " to " (named (last units)))))
  (defn newest-kept []
    (if (= 1 (length units))
      # Never a turn id first: a shell capitalizes a refusal, and t1 is no T1.
      (string "Only " (named (first units)) " is in the context, and the newest turn is never evicted")
      (string "The newest turn, " (named (last units)) ", is never evicted; through "
              (named (get units (- (length units) 2))) " drops every one before it")))
  (when (empty? units) (refuse 409 "nothing_to_evict" "the context holds no turn to drop"))
  (def chosen
    (if through
      # A turn's id, or its number as /context's history list shows it:
      # `t3' or `3'.
      (let [n (when-let [m (peg/match ~(* (? "t") (<- :d+) -1) (string/ascii-lower (string through)))] (scan-number (m 0)))
            i (or (index-of through kept) (and n (find-index |(= n ($ :number)) units)))]
        # A number before the first turn held names a turn still shown,
        # dimmed: evicted, not missing.
        (unless i
          (refuse 400 "invalid_request"
                  (if (and n (pos? n) (< n ((first units) :number)))
                    (string "Turn t" n " is already evicted: the context holds " held)
                    (string "No turn “" through "” here: the context holds " held))))
        # The newest turn stays, as the percent's count keeps it.
        (when (= i (dec (length kept))) (refuse 409 "nothing_to_evict" (newest-kept)))
        (array/slice kept 0 (inc i)))
      # By default half the turns the context holds, never the newest.
      (let [n (math/floor (/ (* (length kept) (or percent 50)) 100))]
        (when (= 1 (length kept)) (refuse 409 "nothing_to_evict" (newest-kept)))
        (when (zero? n)
          (refuse 409 "nothing_to_evict"
                  (string (or percent 50) "% of " (length kept) " turns is less than one turn: name more, or through "
                          (named (get units (- (length units) 2))))))
        (array/slice kept 0 (min n (dec (length kept)))))))
  # The tokens noted are those /context's turns list promised for them
  # (scaled to the newest round's measure), not a second estimate.
  (def promised
    (try (let [s (turn/session sid)
               a (context/context-answer (st) sid "history" :system (context/system-message (st) s)
                                         :tools (turn/tool-specs s) :target (turn/session-target sid))
               wanted (tabseq [t :in chosen] t true)
               units (filter |(wanted ($ "turn_id")) (or (get-in a ["context" "units"]) []))]
           (when (= (length units) (length chosen)) (sum (map |($ "tokens") units))))
      ([_] nil)))
  (context/record-eviction (st) sid chosen "operator_requested" nil promised)
  {:count (length chosen) :ids chosen :kept (- (length kept) (length chosen))})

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
         (def r (evict! sid percent through))
         @{"session_id" sid "evicted_turn_count" (r :count) "evicted_turn_ids" (r :ids)}))

(defn- local-stamp [iso]
  (when (and (string? iso) (>= (length iso) 16))
    (string (string/slice iso 0 10) " " (string/slice iso 11 16))))

(defn- export-diff-words
  "What call ROW did to files, as the transcript says it: `Created hello.py
  (+1 -0)', `Edited 3 files (+9 -2)'; nil for a call that changed none."
  [row]
  (def files (let [f (get-in (if (dictionary? (row :metadata)) (row :metadata) {}) ["workspace_diff" "files"])]
               (if (indexed? f) (filter |(and (dictionary? $) (string? ($ "path"))) f) [])))
  (unless (empty? files)
    (def verbs (distinct (map |(util/patch-verb ($ "patch")) files)))
    (def added (sum (map |(let [n ($ "added")] (if (number? n) n 0)) files)))
    (def removed (sum (map |(let [n ($ "removed")] (if (number? n) n 0)) files)))
    (string (if (= 1 (length verbs)) (first verbs) "Changed") " "
            (if (= 1 (length files)) ((first files) "path") (string (length files) " files"))
            " (+" added " -" removed ")")))

(defn- export-call-code
  "Call ROW's code on one line, each ($ \"name\") its input's string put
  back in, cut to 120 characters."
  [row]
  (def input (try (json/decode (or (row :tool-args) "")) ([_] nil)))
  (def form (when (dictionary? input) (input "form")))
  (when (string? form)
    (def strs (if (dictionary? (input "strings")) (input "strings") {}))
    (def filled
      (or (first (peg/match ~(% (any (+ (/ (* "($" (any :s) "\"" (capture (to "\"")) "\"" (any :s) ")")
                                           ,|(let [v (get strs $)] (if (string? v) (string/format "%j" v) (string "($ \"" $ "\")"))))
                                        (capture 1))))
                          form))
          form))
    (util/one-line filled :cap 120)))

(defn- call-line
  "Call ROW on one line, as the export lists it: its tool, what it did
  (the files it changed, its command or code, else its title), and how it
  ended when it did not end well."
  [row]
  (def face (rows/tool-face (row :tool-name) (or (row :tool-args) "") false))
  (def title (or (export-diff-words row)
                 (when-let [c (face :commands)] (first c))
                 (when (face :code) (export-call-code row))
                 (face :title)))
  (string "`" (or (row :tool-name) "tool") "`"
          (if (util/blank? title) "" (string " " (util/one-line title)))
          (if (get-in row [:metadata "image"]) " · image" "")
          (cond (= "stopped" (row :status)) " · stopped"
                (row :error) " · failed"
                "")))

(defn- markdown-literal
  "TEXT, a prompt as typed, as Markdown that reads as the transcript shows
  it: each of its lines a line (a hard break, not a space, between two), and
  what Markdown would read as formatting -- `*`, `_`, a backtick, a leading
  `#`, `-` or `1.` -- escaped.  Its blank lines part paragraphs."
  [text]
  (def lines (map |(string/trimr $ "\r") (string/split "\n" (string/trim text))))
  (defn escape [mark & _] (string "\\" mark))
  # A line's lead, which would open a heading, a quote or a list.
  (def lead ~(% (* (<- (any (set " \t")))
                   (+ (* (<- (some :d)) (/ (<- (set ".)")) ,escape)) (/ (<- (set "#+-=")) ,escape) 0)
                   (<- (any 1)))))
  (defn literal [line]
    (first (peg/match lead (peg/replace-all ~(set "\\`*_[]<>~") escape line))))
  (def out @"")
  (eachp [i line] lines
    (buffer/push out (literal line))
    (when-let [next-line (get lines (inc i))]
      (buffer/push out (if (or (util/blank? line) (util/blank? next-line)) "\n" "\\\n"))))
  (string out))

(defn- export-view
  "The rows of SID's EVENTS (rows.janet) and, where the transcript shows them,
  what those leave out of how a reply ended: the text the last attempts of a
  turn that failed or was stopped had streamed, as the text it is, and why a
  reply is not the whole answer it looks, an \"ending\"."
  [sid events]
  (def view (rows/new-view sid))
  (var cut-off nil)
  (var recorded nil)
  (defn add [ev kind text]
    (array/push (view :rows) @{:kind kind :role "assistant" :turn-id (ev "turn_id") :text text}))
  (each ev events
    (def p (or (ev "payload") {}))
    (def tid (ev "turn_id"))
    (case (ev "type")
      "turn.started" (set cut-off nil)
      "turn.input_committed" (when (= "recorded" (p "disposition")) (set recorded tid))
      # An attempt run again takes the place of the one before it; one
      # continued goes on from it.
      "turn.attempt_voided" (unless (util/blank? (p "text"))
                              (set cut-off [(p "disposition") (string (if (= "continued" (get cut-off 0)) (cut-off 1) "") (p "text"))]))
      "turn.assistant_message_completed" (set cut-off nil))
    (when (and cut-off (index-of (ev "type") ["turn.failed" "turn.cancelled"]))
      (add ev "text" (cut-off 1)))
    (rows/fold-event! view ev)
    (case (ev "type")
      "turn.assistant_message_completed"
      (when-let [cut (tfmt/reply-cut-text (p "stop_reason") (p "output_tokens"))] (add ev "ending" cut))
      "turn.completed"
      # Nothing said and nothing done in it, or none since a steer.
      (unless (or (p "steered") (= tid recorded)
                  (when-let [newest (find |(and (= tid ($ :turn-id))
                                                (or ($ :steer) (= "tool_call" ($ :kind))
                                                    (and (= "text" ($ :kind)) (= "assistant" ($ :role)) (not (util/blank? ($ :text))))))
                                          (reverse (view :rows)))]
                    (not (newest :steer))))
        (add ev "ending" tfmt/empty-reply-text))))
  view)

(defn session-markdown
  "SID as a Markdown document: its settled turns as the page shows them, a
  fork's parent turns above its own."
  [sid]
  # A fork standing by has no stored record yet: its standby one says
  # where it works and what it came off, the turns it carries its parent's.
  (def s (or (store/session (st) sid)
             (when-let [sb (standby sid)] @{"parent" (sb :parent) "cwd" (sb :cwd) "anchor-turn-id" (sb :anchor)})
             @{}))
  (def running (get (turn/running-turn sid) :id))
  (def events (gateway/visible-events sid))
  (def view (export-view sid events))
  (def blocks @[])
  (def tools @[])
  (def turns @{})
  (var speaker nil)
  (def stamps @{})
  # A fork's inherited turns are stamped in its parents' events.
  (var at sid)
  (def walked @{})
  (while (and at (not (walked at)))
    (put walked at true)
    (each e (events-of at)
      (when (and (= "turn.started" (e "type")) (e "turn_id") (nil? (stamps (e "turn_id"))))
        (put stamps (e "turn_id") (e "occurred_at"))))
    # A fork standing by is in no store yet: its parent is its standby's.
    (set at (get (if (= at sid) s (store/session (st) at)) "parent")))
  (defn flush [] (unless (empty? tools) (array/push blocks (string/join tools "\n")) (array/clear tools)))
  (defn speaking [who] (unless (= who speaker) (set speaker who) (array/push blocks "**Nodecode**")))
  # A fork's inherited turns end where its own begin: marked there, as the
  # transcript marks it, with the turn it came off.
  (def parent (s "parent"))
  (def forked (and parent (s "anchor-turn-id")))
  (def parent-title (when forked (util/one-line (or (get (store/session (st) parent) "title") ""))))
  # The running turn is none of them here: the copy ends before it.
  (def own (tabseq [e :in (events-of sid) :when (and (= "turn.started" (e "type")) (not= running (e "turn_id")))] (e "turn_id") true))
  # The turn it was forked after by /tree's number for it, as the transcript
  # says it: a head moved above it carries fewer of the parent's turns, and
  # the mark says the branch goes on from before it.
  (var fork-after nil)
  (defn fork-mark [rest]
    (flush) (set speaker nil)
    (def above (not (find |(and (= "turn.started" ($ "type")) (= forked ($ "turn_id"))) events)))
    (set fork-after (string " after turn " (or (checkpoint/turn-number (st) parent forked) (length turns))
                            (if above " · continued from an earlier turn" "")))
    (array/push blocks (string "---\n\n_Forked from \"" parent-title "\"" fork-after rest "_")))
  (each row (view :rows)
    (when (and forked (nil? fork-after) (row :turn-id) (own (row :turn-id)) (pos? (length turns)))
      (fork-mark ": the turns below are this fork's own."))
    (unless (or (row :voided) (and running (= running (row :turn-id))))
      (case (row :kind)
        "text" (when (not (util/blank? (row :text)))
                 (flush)
                 (if (= "user" (row :role))
                   (do (set speaker :you)
                     # A turn's later words are a steer, added while it
                     # ran: no prompt, no turn, no time of their own.
                     (array/push blocks (if (turns (row :turn-id)) "**You** (added while it ran)"
                                          (string "**You**" (if-let [t (local-stamp (stamps (row :turn-id)))] (string " · " t) ""))))
                     (put turns (row :turn-id) true)
                     (array/push blocks (markdown-literal (row :text)))
                     (def n (length (get-in row [:metadata "images"] [])))
                     (when (pos? n) (array/push blocks (string "_Sent with " n " picture" (if (= n 1) "" "s") "_"))))
                   (do (speaking :nodecode) (array/push blocks (row :text)))))
        "ending" (do (flush) (set speaker nil) (array/push blocks (string "_" (row :text) "_")))
        # A turn that did not finish says so: its last words read as
        # whole otherwise.
        "finish_divider" (when (= "cancelled" (row :outcome))
                           (flush) (set speaker nil)
                           (array/push blocks "_Stopped_"))
        "notice" (if (= "failed" (row :outcome))
                   (do (flush) (set speaker nil)
                     (array/push blocks (string "_Failed: " (util/one-line (string/replace "turn failed: " "" (or (row :text) ""))) "_")))
                   # A turn an exit woke: its own, marked, the answer under it heard
                   # as a new reply rather than more of the one before.
                   (when (row :wake)
                   (flush)
                   (put turns (row :turn-id) true)
                   (set speaker nil)
                   (def head (string/trim (or (first (string/split "\n" (or (row :text) ""))) "")))
                   (def bare (if (and (string/has-prefix? "[" head) (string/has-suffix? "]" head)) (string/slice head 1 -2) head))
                   (array/push blocks (string "_Woke: " (util/one-line (tfmt/wake-words bare)) "_"))))
        "tool_call" (do (speaking :nodecode)
                      (array/push tools (string "- " (call-line row)))))))
  (flush)
  # None of its own on this path: none yet, or those it has wait on a
  # branch the head moved off (a /tree Continue, an /undo).
  (when (and forked (nil? fork-after) (pos? (length turns)))
    (def n (length own))
    (fork-mark (if (zero? n) ": no turns of its own yet."
                 (string ": its own " (util/plural n "turn") (if (= 1 n) " is" " are") " on a branch /tree shows, not on this path."))))
  (def name (util/one-line (gateway/shown-name sid)))
  (def out @"")
  # A fork not yet sent has no start of its own: its turns stand alone.
  (def started (local-stamp (s :created-at)))
  # A fork's own start is when it was forked, after the turns it carries:
  # said on the line that says what it came off.
  (buffer/push out "# " (if (empty? name) sid name) "\n\n- Session: `" sid "` · " (or (s "cwd") "") "\n- "
               (if (and started (not forked)) (string "Started " started " · ") "")
               (string (length turns)) " turn" (if (= 1 (length turns)) "" "s") "\n")
  (when forked
    (buffer/push out "- Forked " (if started (string started " ") "") "from \"" parent-title "\""
                 (or fork-after "") " (`" parent "`)\n"))
  (each b blocks (buffer/push out "\n" b "\n"))
  (when running (buffer/push out "\n_A turn is running: this copy ends before it._\n"))
  (string out))

(defn markdown-file-name [sid]
  (def title (string/ascii-lower (gateway/shown-name sid)))
  # Cut after a word, as the name itself is.
  (def words (filter |(not (empty? $)) (peg/match ~(any (+ (capture (some (+ (range "az") (range "09")))) 1)) title)))
  (def slug (string/replace-all " " "-" (first (util/clip-words (string/join words " ") 60))))
  (string (if (empty? slug) (string/replace-all ":" "-" sid) slug) ".md"))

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
           "markdown" (response 200 (let [text (session-markdown sid)]
                                      (checkpoint/note-app-write (st) text)
                                      text)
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
                   ["message" "assistant" "" (util/text-of-blocks (p "blocks") "\n")]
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
                                     (or (not (body "empty")) (zero? (message-count (s :id)))))]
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
             "text" (splice-spans text (seq [[_ s e] :in (secret-spans text)] [s e (json/encode config/redacted-secret)]))
             "stamp" (util/sha256-hex text)})
  (when said (put out "said" said))
  out)

(defn restore-secrets
  "TEXT, an edit of OLD, with each secret still reading the sentinel given
  OLD's own value at the same path back: [TEXT COUNT]. A sentinel where OLD
  holds no secret is refused."
  [text old]
  (def kept (secret-spans old))
  (def sentinel (json/encode config/redacted-secret))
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
  (try (config/parse text) ([e] (refuse 400 "invalid_config" (string "config.jsonc would not read: " e))))
  (def [restored secrets] (restore-secrets text old))
  (util/write-atomic file restored)
  (config/invalidate)
  (config-text-json restored (string "config.jsonc saved"
                                     (if (pos? secrets) (string ", " (util/plural secrets "secret") " kept from the file") ""))))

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
    (secrets/auth-api-key auth id) ["api_key" (secrets/auth-api-key auth id)]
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
      (let [[verdict r] (provider/check-key id spec key 15)]
        [verdict (case verdict
                   :unchecked (string id " " provider/public-listing-words)
                   :refused (string id " refused the key (HTTP " (r :status) ")")
                   :unreachable (if (dictionary? r) (string id " answered HTTP " (r :status)) r))]))))

(defn- save-key [id key]
  (try (account/save-provider-api-key id key)
    ([e] (refuse 500 "key_not_saved" (secrets/failure-text e)))))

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
               (nil? key) (do (save-key id nil) (keys-json))
               (string? key)
               (let [[verdict words] (key-check id (util/trim key))]
                 (when (index-of verdict [:refused :unreachable])
                   (refuse 400 "key_refused" (string words "; nothing was saved")))
                 (save-key id key)
                 (keys-json (when (= verdict :unchecked) words)))
               (refuse 400 "invalid_request" "key must be a string, or null to take it out")))
           (error-response 405 "method_not_allowed" "keys is a GET or a POST"))))

# ---------------------------------------------------------- health, doctor
# Upstream health.lisp: what this organism is missing, said once, read from
# the owners that hold it -- the model pin, the cells, the key -- and the
# doctor's further looks: the store read back whole, the build, git, the
# home's disk and config.jsonc.  A fact is {key label detail tone remedy?}.


(defn- fact [key lane detail &named tone remedy section]
  (def out @{"key" key "label" lane "detail" detail "tone" (string (or tone :ok))})
  (when (and remedy (not= :ok (or tone :ok))) (put out "remedy" remedy))
  (when section (put out "section" section))
  out)

(defn config-facts
  "Upstream health.lisp's: whether config.jsonc parses, then every member it
  holds that is not what its readers need (config/take-misfits!) or that
  nothing reads (a top-level key spelled with dots) and every
  declared section it holds but leaves wanting, each in the words /settings
  shows.  A section it does not hold is one never set up: /settings calls
  it Not set, so it is no problem here either."
  []
  (def text (util/slurp-or (paths/config-path)))
  (def [ok cfg] (try [true (config/parse text)] ([e] [false (string e)])))
  (if (not ok)
    @[(fact "config" "config" "config.jsonc does not parse, so the settings from before are used"
            :tone :danger :remedy cfg)]
    (let [misfits (config/take-misfits! cfg)
          sections (settings/sections)
          table-of (fn [d] (let [t (util/get-path cfg (d :path))] (when (dictionary? t) t)))
          wanting (filter (fn [d] (def t (table-of d))
                            (and t (not= false (t "enabled"))
                                 (not (empty? (settings/section-gaps d t)))))
                          sections)
          n (length sections)]
      @[(fact "config" "config"
              (cond (and (empty? cfg) (empty? misfits)) "no config.jsonc yet"
                    (not (empty? wanting))
                    (string "parses · " (length wanting) " of " (util/plural n "declared section") " incomplete")
                    (string "parses · " (util/plural n "declared section") ", all complete")))
        ;(seq [line :in misfits]
           (fact "misfit" "config.jsonc" line :tone :danger
                 :remedy (if (string/has-prefix? "general.default_model" line) "pick a model in /models, or mend it there"
                           "mend it there")))
        ;(seq [[name path] :in (config/misplaced-keys cfg)]
           (fact "misplaced-key" name "read by nothing: a dot does not nest a key" :tone :warn
                 :remedy (string "write it nested: " (config/nested-spelling path (get cfg name)))))
        ;(seq [d :in wanting]
           (fact "section" (d :key) (settings/section-needs d (table-of d)) :tone :warn :section (d :key)
                 :remedy "/settings sets it; or set it in config.jsonc and restart its cell"))])))

(defn health-facts
  "The standing facts: the default model, the cells that failed, the key,
  an auth.json that does not read, and config.jsonc (config-facts): what
  /status and the web page's health list as needing a look, and what /doctor
  starts from."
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
  (when-let [why (config/auth-trouble)]
    (array/push out (fact "auth" "saved keys" why :tone :danger
                          :remedy "mend the file, or move it away and save the keys again: /models connect")))
  # What keeps the organism running once its last shell closes (upstream
  # health.lisp): where the platform has a unit at all.
  (when (background/gateway-unit-path)
    (def owner (cond (organism/state :store) (os/getpid)
                     (store/owned-elsewhere? (paths/store-path)) (get (store/read-owner (paths/store-path)) "pid")))
    (array/push out
                (cond
                  (not (background/gateway-installed?))
                  (fact "gateway" "gateway" "off — nothing keeps this organism running once its last shell closes: nodecode gateway on keeps it running")
                  (and owner (string/find (background/gateway-unit-name) (or (background/process-cgroup owner) "")))
                  (fact "gateway" "gateway" (string "on — serving, pid " owner))
                  owner (fact "gateway" "gateway" (string "on — takes the organism over when pid " owner " closes"))
                  (fact "gateway" "gateway" "on, but nothing serves the store" :tone :warn
                        :remedy "`nodecode gateway' says where it stands, `nodecode gateway logs' why"))))
  # The sessions this store holds, as the list counts them (none for one
  # nothing was said in): orientation, not a problem.
  (array/push out (fact "sessions" "sessions" (string (if (organism/state :store) (last (newest-sessions (store/sessions (st)) 0 [])) 0))))
  # What the exact request bodies take, beside what they were as sent and the cap.
  (def [bytes n size] (observe/request-bodies-size))
  (when (pos? n)
    (array/push out (fact "requests" "requests kept"
                          (string (util/grouped n) " call" (if (= 1 n) "" "s") " in " (util/size-text bytes)
                                  " (" (util/size-text size) " as sent), up to " (util/size-text (observe/bodies-cap))
                                  " (request_bodies.keep_mb)"))))
  (array/concat out (config-facts))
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

(def- failover-tests
  "\"PROVIDER/MODEL\" -> {ok reason seconds at}: how each backup answered
  its newest test (/failover/test), in this run."
  @{})

(def- probes-out "\"PROVIDER/MODEL\" -> the channels its probe now out answers on." @{})

(defn- test-backup
  "Ask backup B once, and keep how it answered; one already being asked, by
  this shell or another, is not asked again.  => the channel its [ok reason
  seconds] comes on."
  [b]
  (def name (string (b "provider") "/" (b "model")))
  (def ch (ev/chan 1))
  (if-let [out (probes-out name)] (array/push out ch)
    (let [out @[ch]]
      (put probes-out name out)
      (ev/spawn
        (def r (provider/probe-model (b "provider") (b "model")))
        (put probes-out name nil)
        (put failover-tests name @{"ok" (r 0) "reason" (or (r 1) :null) "seconds" (r 2) "at" (os/time)})
        (each c out (ev/give c r)))))
  ch)

(defn failover-json
  "The backup chain in the order a failing turn tries it, each backup with
  what history says of it and how its newest test went, and every trigger
  with whether it is on."
  [&opt said]
  (def on (provider/failover-triggers))
  (def out @{"chain" (seq [b :in (provider/backup-chain)
                           :let [r (failover-record (b "provider") (b "model"))]]
                       @{"provider" (b "provider") "model" (b "model")
                         "answered_at" (or (r :answered-at) :null) "tried" (r :tried) "rescued" (r :rescued)
                         "tested" (or (failover-tests (string (b "provider") "/" (b "model"))) :null)})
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
         # Asked all at once: the test takes as long as its slowest backup.
         (def probes (seq [b :in (provider/backup-chain)] [b (test-backup b)]))
         @{"results" (seq [[b ch] :in probes :let [[ok reason seconds] (ev/take ch)]]
                       @{"provider" (b "provider") "model" (b "model") "ok" ok
                         "reason" (or reason :null) "seconds" seconds})}))

# ------------------------------------------------- the auxiliary model, the decider

(defn auxiliary-json
  "The auxiliary target as the wire says it: the configured pin with its
  effort and the rungs it offers, or provider and model null when none is
  configured -- side work then runs on each session's own target.
  effort_set says whether the pin names its rung: without one, effort is
  the lightest, Default's.  A pick's answer adds effort_dropped, the rung
  set before that the new model lacks."
  []
  (def [p m effort configured] (side/auxiliary-model))
  @{"provider" (if configured p :null) "model" (if configured m :null)
    "effort" (if configured (or effort :null) :null)
    "effort_set" (truthy? (get (side/pin-of "auxiliary_model") "effort"))
    "efforts" (if configured (side/auxiliary-efforts p m) @[])})

(route "/api/gateway/auxiliary-model"
       (fn [req]
         (case (method req)
           "GET" (auxiliary-json)
           "POST" (let [body (request-json req)
                        p (body "provider") m (body "model")]
                    (check-target p m)
                    (unless (names? req "model") (refuse 400 "invalid_request" "model is required"))
                    (def effort (body "effort"))
                    (check-effort effort)
                    (when m
                      (when-let [why (model-unoffered (or p ((provider/target) "provider")) m)]
                        (refuse 400 "unknown_provider" why)))
                    (def [_ _ dropped]
                      (try (side/select-auxiliary-model m :provider p :effort effort :effort-given (names? req "effort"))
                        ([e] (if (and (dictionary? e) (e :effort-refusal))
                               (refuse 400 "effort_unsupported" (e :effort-refusal))
                               (refuse 400 "unknown_provider" (string e))))))
                    (def out (auxiliary-json))
                    (when dropped (put out "effort_dropped" dropped))
                    out)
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
                    (check-target p m)
                    (unless (names? req "provider") (refuse 400 "invalid_request" "provider is required"))
                    (try (side/select-decider-model p :model m)
                      ([e] (refuse 400 "unknown_provider" (string e))))
                    (decider-json))
           (error-response 405 "method_not_allowed" "decider-model is a GET or a POST"))))

# ------------------------------------------------------------- slash
# Upstream headless.lisp, context-view.lisp's SLASH and bare.lisp: the
# catalog a caller with no shell runs -- the web page's composer, ACP, a
# room -- the builtins with a headless arm, then each cell's command (one
# shadowing a builtin left out). A command typed alone answers the dialog
# it files where it has one; an operation's failure is the caller's
# refusal.

(defn context-slash-answer
  "/context for SID with ARGS: the readout and the breakdown a shell draws
  (context/context-answer), over the session's standing prompt, tools and
  target."
  [sid args]
  # A fork standing by becomes durable here, as /btw makes it: the turns
  # it carries are its context, and eviction then reaches them.
  (when (and (string? sid) (get (standby sid) :parent)) (gateway/materialize-standby sid))
  (when (and (string? sid) (standby sid))
    (refuse 409 "nothing_in_context" "nothing in the context yet: the session has no prompt"))
  (unless (and (string? sid) (store/session (st) sid))
    (refuse 400 "invalid_request" "context needs a session: session_id names one"))
  (def s (turn/session sid))
  (def t (turn/session-target sid))
  (context/context-answer (st) sid args
                          :system (context/system-message (st) s) :tools (turn/tool-specs s)
                          :sections (try (context/system-sections (st) s) ([_] nil))
                          :target t
                          :running (turn/running-turn sid)
                          :about (when (t "model") (string (t "provider") "/" (t "model")
                                                           (if (t "effort") (string " · " (t "effort")) "")))))

# --- /btw: a side question about a session, answered by one side call
# over a compact transcript of its recent turns; nothing is written to the
# session but the call's spend (side/complete's side_call.usage fact).

(def btw-context-cap "The most bytes of a session's recent turns a /btw question reads." 12000)

(def btw-thread-cap "The most bytes of a side thread's earlier exchanges a /btw question carries." 8000)

(def btw-max-tokens "A /btw answer's completion ceiling: the instruction asks for a brief one." 2048)

(def btw-instruction
  "The /btw call's whole instruction."
  "You answer a quick side question about an ongoing coding session between a person and an assistant. The session's recent turns are given for reference, each tool call the assistant made on a line of its own (`Call: ...`, its output left out); you cannot act, call tools or change anything. Answer the question directly and briefly, in Markdown, from what the session shows; say so when it does not tell.")

(defn- clip-front
  "TEXT's newest CAP bytes, never inside a character, \"…\" marking a cut."
  [text cap]
  (if (> (length text) cap) (string "…" (util/clip-utf8 text cap true)) text))

(def- btw-nothing-text "Nothing to ask about yet: /btw answers over this session's turns, and it has none")

(defn btw-context
  "SID's recent turns as plain text: each prompt's and answer's words the
  conversation still holds -- its head's chain, a fork's inherited turns
  ahead of its own, never a turn /evict took out of it -- and a line per
  call, as the export lists it, cut from the front to the newest
  btw-context-cap bytes."
  [sid]
  (def [visible _] (checkpoint/visible-turn-set (st) sid))
  (def events (checkpoint/composed-events (st) sid))
  (def evicted (context/evicted-turns events visible))
  # A call is a row its result fills in later: written out at the end.
  (def parts @[])
  (def calls @{})
  (each e events
    (def p (or (e "payload") {}))
    (when (and (checkpoint/turn-visible? (e "turn_id") visible) (not (evicted (e "turn_id"))))
      (case (e "type")
        "turn.input_committed"
        (when (and (string? (p "message")) (not (index-of (p "disposition") ["limit" "attached"])))
          (array/push parts (string "Person: " (p "message"))))
        "turn.assistant_message_completed"
        (let [t (util/text-of-blocks (p "blocks"))]
          (unless (util/blank? t) (array/push parts (string "Assistant: " t)))
          (each b (or (p "blocks") [])
            (when (= "tool_call" (get b "type"))
              (def row @{:tool-name (b "name") :tool-args (json/encode (or (b "input") @{}))})
              (put calls (b "id") row)
              (array/push parts row))))
        "turn.tool_result"
        (when-let [row (calls (p "call-id"))]
          (put row :metadata (p "metadata"))
          (put row :error (truthy? (p "failed")))
          (when (dictionary? (get-in p ["metadata" "stopped"])) (put row :status "stopped"))))))
  (clip-front (string/join (map |(if (string? $) $ (string "Call: " (call-line $))) parts) "\n\n") btw-context-cap))

(defn btw-answer
  "Answer QUESTION about session SID on the auxiliary model, the session
  untouched: its recent turns (btw-context) and HISTORY, this side thread's
  earlier exchanges ({question answer} each, the newest btw-thread-cap bytes
  of them), as the one message.  ON-EVENT as side/complete's."
  [sid question &opt history on-event]
  (when (util/blank? question) (error "/btw needs a question: /btw QUESTION"))
  (when (> (util/char-count question) verbs/btw-question-cap)
    (error (string "a /btw question holds at most " verbs/btw-question-cap " characters")))
  (def thread (seq [h :in (or history []) :when (dictionary? h)]
                (string "Side question: " (h "question") "\nYour answer: " (h "answer") "\n\n")))
  (def context (btw-context sid))
  # Nothing to ask about: no turns and no thread -- say so, spending no call.
  (when (and (util/blank? context) (empty? thread))
    (error btw-nothing-text))
  (side/complete btw-instruction
                 (string "<session>\n" context "\n</session>\n\n"
                         (clip-front (string ;thread) btw-thread-cap) "Side question: " question)
                 :session-id sid :purpose "btw" :max-tokens btw-max-tokens :say-cut true :on-event on-event))

(defn- words-of [args] (util/words (util/trim (or args ""))))

(defn- unoffered [name] (string "/" name " offers no such choice; /" name " alone shows what it does"))

(defn- require-session
  "SID when it names a session of the open store (or one standing by), else
  the error upstream's REQUIRE-HEADLESS-SESSION raises."
  [sid name]
  (unless (string? sid)
    (error (string "/" name " has no ambient session here — pass :session-id \"s-...\"")))
  (unless (or (store/session (st) sid) (standby sid))
    (error (string "no session " (string/format "%j" sid) " in the open store")))
  sid)

(defn dialog-words
  "DIALOG (list-dialog's) as the text a caller that draws no panel reads:
  its title and summary, then a line a row (upstream's DIALOG-WORDS)."
  [d]
  (string/join [(or (d :title) "")
                ;(if (util/blank? (d :summary)) [] [(d :summary)])
                ;(seq [r :in (d :rows)]
                   (string "- " (r :label) (if (util/blank? (r :detail)) "" (string " -- " (r :detail)))))]
               "\n"))

(defn- head-move
  "The head move a headless /undo, /redo, /clear makes: conversation-only
  (no workspace restore), refused while a turn runs."
  [sid req]
  (when (turn/running-turn sid)
    (error (string "a turn is in flight on " sid "; cancel or await it first")))
  (def r (turn/navigate sid (merge {"restore_files" false} req)))
  (unless (= "accepted" (r :status)) (error (r :message)))
  r)

(defn- turn-prompt [sid turn-id]
  (when-let [e (find |(and (= turn-id ($ "turn_id")) (= "turn.input_committed" ($ "type"))) (events-of sid))]
    (get-in e ["payload" "message"])))

(defn- headless-undo [args sid]
  (require-session sid "undo")
  (if-let [head (checkpoint/head-turn-id (st) sid)]
    (let [flat (util/trim (string/replace-all "\n" " " (or (turn-prompt sid head) head)))]
      (head-move sid {"direction" "undo"})
      (string "rewound to before: " (util/clip-chars flat 120)))
    "nothing to undo"))

(defn- headless-redo [args sid]
  (require-session sid "redo")
  (if-let [origin (checkpoint/redo-origin (st) sid)]
    (do (head-move sid {"direction" "redo"})
      (string "redone: the head is back on " origin))
    "nothing to redo"))

(defn- headless-clear [args sid]
  (require-session sid "clear")
  (if (nil? (checkpoint/head-turn-id (st) sid))
    "nothing to clear: the session is at its start"
    (do (head-move sid {"target_turn_id" nil "boundary" "turn"})
      "cleared: the session is back at its start; /redo brings it back")))

(defn- headless-rename [args sid]
  (require-session sid "rename")
  (cond
    (standby sid) "nothing to name yet: a session is named once it has a prompt"
    (tfmt/unseen-name args) (error (tfmt/unseen-name args))
    (empty? args) (string "this session is named " (string/format "%j" (or ((store/session (st) sid) "title") "")))
    (string "renamed: " (set-title! sid (if (= "default" (string/ascii-lower args)) "" args)))))

(defn- auxiliary-summary []
  (def [p m effort configured] (side/auxiliary-model))
  (if configured
    (string "auxiliary model: " p "/" m (if effort (string " (" effort ")") ""))
    "auxiliary model: same as main — naming, recaps and summaries run on each session's own model at its lightest effort"))

(defn- decider-summary []
  (if-let [d (side/decider-model)]
    (string "decider model: " (d :id) "/" (d :model))
    "decider model: none — /models' Decider tab picks one"))

(defn- model-selection-summary []
  (def t (provider/target))
  (string "provider: " (or (t "provider") "nil") "\nmodel: " (or (t "model") "nil")
          "\nendpoint: " (or (endpoint-of t)
                             (string "none: " (cond (nil? (t "provider")) "no provider is chosen"
                                                    (nil? (t "spec")) (string "no provider named " (t "provider") " is configured")
                                                    "no endpoint")))
          "\n" (auxiliary-summary)))

(defn- shared-config-note [f]
  (def [ok why] (try (do (f) [true nil]) ([e] [false (string e)])))
  (unless ok (string " (shared config NOT saved — " why ")")))

(defn- select-model [sid p m]
  (when-let [why (target-refusal p)] (error why))
  (def old (pin-of sid))
  (def p (or p (and m ((provider/target (if (old "provider") {"provider" (old "provider")} {})) "provider"))))
  (when-let [why (model-unoffered p m)] (error why))
  (def pin-dropped (rung-dropped (old "effort") p m))
  (pin! sid @{"provider" p "model" m "effort" (unless pin-dropped (old "effort"))})
  (var default-dropped nil)
  (def note (when m (shared-config-note |(set default-dropped (set-default! p m nil)))))
  (broadcast-model-changed sid)
  (def dropped (or pin-dropped default-dropped))
  (if m
    (string "session " sid " pinned to " p "/" m ", the default for new sessions now" (or note "")
            (if dropped (string "; reasoning effort back to Default (it has no " dropped ")") "")
            "; sessions already begun keep theirs; attached shells follow")
    (let [t (provider/target)]
      (string "session " sid " takes the default again from its next turn (" (t "provider") "/" (t "model") ")"))))

(defn- model-list-text [p]
  (def listing ((cells/api "GET" "/api/gateway/models") "models"))
  (if p
    (let [ids (seq [r :in listing :when (= p (r "provider"))] (r "model"))]
      (string p ": " (length ids) " model" (if (= 1 (length ids)) "" "s")
              ;(map |(string "\n  " $) ids)))
    (let [counts @{}]
      (each r listing (put counts (r "provider") (inc (get counts (r "provider") 0))))
      (each [p] (pairs (provider/providers)) (unless (counts p) (put counts p 0)))
      (string/join (seq [[p n] :in (sort-by first (pairs counts))]
                     (string p ": " (util/plural n "model")))
                   "\n"))))

(defn- headless-models [args sid]
  (def tokens (words-of args))
  (def aux (= "aux" (string/ascii-lower (or (first tokens) ""))))
  (def picks (if aux (tuple/slice tokens 1) tokens))
  (cond
    (and (not aux) (= "list" (string/ascii-lower (or (first tokens) "")))) (model-list-text (get tokens 1))
    (and (= "decider" (string/ascii-lower (or (first tokens) ""))) (<= (length tokens) 3))
    (let [picks (tuple/slice tokens 1)
          note (cond (empty? picks) nil
                     (= ["none"] (map string/ascii-lower picks)) (shared-config-note |(side/select-decider-model nil))
                     (shared-config-note |(side/select-decider-model (first picks) :model (get picks 1))))]
      (string (decider-summary) (if note (string "\nshared config: NOT saved — " (string/slice note 26 -2)) "")))
    (> (length picks) 2) (unoffered "models")
    (and aux (empty? picks)) (auxiliary-summary)
    aux (let [note (if (= ["default"] (map string/ascii-lower picks))
                     (shared-config-note |(side/select-auxiliary-model nil))
                     (let [ap (if (= 2 (length picks)) (first picks) ((provider/target) "provider"))]
                       (when-let [why (model-unoffered ap (last picks))] (error why))
                       (shared-config-note |(side/select-auxiliary-model (last picks) :provider (when (= 2 (length picks)) (first picks))))))]
          (string (auxiliary-summary) (if note (string "\nshared config: NOT saved — " (string/slice note 26 -2)) "")))
    (empty? tokens)
    (let [pin (pin-of (when (string? sid) sid))]
      (string (model-selection-summary)
              (if (or (pin "provider") (pin "model"))
                (string "\nsession pin: " (or (pin "provider") "-") "/" (or (pin "model") "-")) "")))
    (do (require-session sid "models")
      (select-model sid (when (= 2 (length tokens)) (first tokens)) (last tokens)))))

(defn- effort-ladder
  "The rungs the target T (target-json's) offers: its model's own ladder."
  [t]
  (side/effort-choices :provider (unless (= :null (t "provider")) (t "provider"))
                       :model (unless (= :null (t "model")) (t "model"))))

(defn- headless-think [args sid]
  (def rung (util/trim (or args "")))
  (def t (target-json (when (string? sid) sid)))
  (def ladder (effort-ladder t))
  (if (empty? rung)
    (if (empty? ladder)
      (string (t "provider") "/" (t "model") " offers no reasoning control")
      (string "reasoning effort for " (t "provider") "/" (t "model") ": "
              (if (= :null (t "effort")) "provider default" (t "effort"))
              "\nladder: " (string/join ladder " ")))
    (do
      (require-session sid "think")
      (def effort (unless (= "default" (string/ascii-lower rung)) rung))
      (when-let [why (side/effort-refusal effort :provider (unless (= :null (t "provider")) (t "provider"))
                                                    :model (unless (= :null (t "model")) (t "model")))] (error why))
      (def old (pin-of sid))
      (pin! sid @{"provider" (old "provider") "model" (old "model") "effort" effort})
      (def note (when effort (shared-config-note |(set-default! nil nil effort))))
      (broadcast-model-changed sid)
      (string "reasoning effort for " (t "provider") "/" (t "model") ": "
              (or (old "effort") "provider default") " -> " (or effort "provider default")
              ", the default for new sessions now" (or note "")
              "; applies from the next turn; sessions already begun keep theirs"))))

(defn- headless-evict [args sid]
  (require-session sid "evict")
  (def w (words-of args))
  (def percent (when (= 1 (length w)) (let [n (scan-number (first w))] (when (and (int? n) (< 0 n 101)) n))))
  (cond
    (and (not (empty? w)) (nil? percent)) (unoffered "evict")
    (turn/running-turn sid) "a turn is in flight; cancel or await it first"
    (let [[ok v] (try [true (evict! sid percent nil)] ([e] [false e]))]
      (cond
        (and (not ok) (dictionary? v) (v :refusal)) "nothing to evict"
        (not ok) (error v)
        (let [n (v :count)]
          (string "Evicted " (util/plural n "turn") " (" (or percent 50) "% of history context) · "
                  (v :kept) " turn" (if (= 1 (v :kept)) "" "s") " retained"))))))

(defn- headless-context [args sid]
  (require-session sid "context")
  (def a (context-slash-answer sid args))
  (if (dictionary? a) a {"text" (string a)}))

(defn- read-section [f]
  (try (f) ([e] @{"error" (if (and (dictionary? e) (e :refusal)) (get-in e [:refusal :body "error" "message"] "refused") (string e))})))

(defn overview-json
  "The serving organism's cheap overview (upstream status.lisp's
  status-json): each section can fail on its own."
  [&opt sid]
  (def out @{"as_of" (os/time)
             "identity" (read-section identity-json)
             "mode" (read-section control/serving-mode)
             "health" (read-section health-facts)
             "notices" (read-section |((organism/notices-payload) "notices"))
             "activity" (read-section gateway/activity-payload)})
  (when sid (put out "target" (read-section |(target-json sid))))
  out)

(defn- status-error [v] (when (dictionary? v) (let [e (v "error")] (when (string? e) e))))
(defn- field [o k] (when (dictionary? o) (let [v (get o k)] (unless (= :null v) v))))

(defn status-lines
  "Upstream status.lisp's one overview for the panel and headless text, from
  the overview SNAPSHOT and today's USAGE: [label detail tone action] rows,
  a blank label between sections; absent is never zero."
  [snapshot usage &named usage-at now]
  (def now (or now (os/time)))
  (def rows @[])
  (defn row [lbl detail &opt tone action]
    (array/push rows [(util/one-line lbl :cap 1000) (util/one-line detail :cap 200) (or tone :muted) action]))
  (defn section [lbl detail &opt action]
    (unless (empty? rows) (row "" ""))
    (row lbl detail :accent action))
  (defn unavailable [lbl v]
    (row lbl (string "unavailable" (if-let [e (status-error v)] (string " — " e) "")) :warn))
  (defn problem? [w] (index-of w ["warn" "warning" "danger" "error"]))
  (defn tone [w] (cond (index-of w ["danger" "error"]) :danger (problem? w) :warn :muted))
  (defn fact-row [f]
    (row (field f "label")
         (string (util/one-line (field f "detail") :cap 120)
                 (if-let [r (field f "remedy")] (string " — " (util/one-line r :cap 70)) ""))
         (tone (field f "tone"))
         [:command (cond (index-of (field f "key") ["cell" "cells"]) "cells"
                         (= "model" (field f "key")) "models"
                         "doctor")]))
  (def identity (field snapshot "identity"))
  (def health (field snapshot "health"))
  (def notices (field snapshot "notices"))
  (def activity (field snapshot "activity"))
  (def stamp (field snapshot "as_of"))
  (def stream (field snapshot "stream"))
  (section "Needs attention" "known runtime facts · no diagnostic probes")
  (cond
    (nil? snapshot) (row "Runtime" "Reading the gateway…")
    (status-error snapshot) (unavailable "Gateway" snapshot)
    (do
      (if (indexed? health)
        (each f health (when (problem? (field f "tone")) (fact-row f)))
        (unavailable "Health" health))
      (if (indexed? notices)
        (each n notices
          (when (problem? (field n "level"))
            (row (field n "key") (field n "text") (tone (field n "level")) [:command "cells"])))
        (unavailable "Standing notices" notices))
      (when (and (or (nil? stream) (= stream "connected")) (= 1 (length rows)))
        (row "No reported warnings" "in the reported health facts and standing notices"))))
  (when (and stream (not= stream "connected"))
    (row "Live updates unavailable" (string stream " · snapshot sections may be stale") :warn))
  (section "Runtime" (if (number? stamp) (string "snapshot " (util/iso-time (* 1000 stamp))) "snapshot unavailable"))
  (cond
    (not (dictionary? identity)) (unavailable "Identity" snapshot)
    (status-error identity) (unavailable "Identity" identity)
    (do
      (row "Version" (or (field identity "version") "unavailable"))
      (when-let [b (field identity "build")]
        (unless (= b (field identity "version")) (row "Binary build" b)))
      (row "Profile" (or (field identity "profile") "unavailable"))
      (let [start (field identity "started_at") mode (field snapshot "mode")]
        (row "Serving" (string (if (string? mode) mode "unavailable") " · uptime "
                               (if (number? start) (util/duration-text (max 0 (- now start))) "unavailable"))))))
  (def facts (if (indexed? health) health []))
  (each f facts
    (case (field f "key")
      "model" (row "Default model" (field f "detail") (tone (field f "tone")) [:command "models"])
      "sessions" (row "Saved sessions" (field f "detail") :muted [:command "sessions"])))
  (let [target (field snapshot "target") pin (field target "pin") d (field target "default")]
    (when (and (dictionary? pin)
               (or (not= (field target "model") (field d "model"))
                   (not= (field target "provider") (field d "provider"))))
      (row "This session's model" (string (field target "model") " on " (field target "provider"))
           :muted [:command "models"])))
  (section "Connections & cells" "standing board · cell-owned status")
  (each f facts
    (unless (index-of (field f "key") ["model" "sessions" "gateway" "requests" "cell"]) (fact-row f)))
  (each n (if (indexed? notices) notices [])
    (unless (problem? (field n "level")) (row (field n "key") (field n "text") :muted [:command "cells"])))
  (section "Work now" (string "live set · elapsed shown " (util/iso-time (* 1000 now))) [:command "sessions"])
  (def sessions (field activity "sessions"))
  (cond
    (or (nil? activity) (status-error activity)) (unavailable "Activity" (or activity snapshot))
    (not (indexed? sessions)) (unavailable "Activity" activity)
    (do
      (row "Active sessions" (string (length sessions)) :muted [:command "sessions"])
      (each s sessions
        (def at (field s "started_at"))
        (def started (cond (number? at) at (string? at) (try (usage/iso-epoch-ms at) ([_] nil))))
        (row (field s "id")
             (if (number? started) (string "running " (util/duration-text (max 0 (- now (/ started 1000)))))
               "elapsed unavailable")
             :muted [:session (field s "id")]))))
  (section "Today · this store" (string "API-equivalent estimates"
                                        (if usage-at (string " · read " (util/iso-time (* 1000 usage-at))) ""))
           [:command "usage" "today"])
  (cond
    (nil? usage) (row "Usage" "Adding it up…")
    (status-error usage) (unavailable "Usage" usage)
    (let [totals (field usage "totals") cost (field totals "cost_usd")
          unpriced (let [n (field totals "unpriced")] (when (and (number? n) (pos? n)) n))
          today (fn [lbl detail] (row lbl detail :muted [:command "usage" "today"]))]
      (today "Estimated spend"
             (string (if (number? cost) (string (if unpriced "at least " "") (tfmt/usd-text cost)) "unavailable")
                     (if unpriced (string " · " unpriced " unpriced calls") "")))
      (today "Calls / turns / failed"
             (string/join (seq [k :in ["calls" "turns" "failed_turns"]] (string (or (field totals k) "unavailable"))) " / "))
      (today "Cache / TTFT p50 / p90"
             (string (tfmt/share-percent (field totals "cached_share")) " / " (usage/ms-text (field usage "wait_p50_ms"))
                     " / " (usage/ms-text (field usage "wait_p90_ms"))))))
  (row "Refresh snapshots" "Enter · activity and notices update from the runtime stream" :muted :refresh)
  rows)

(defn status-report-text
  "The same overview without a terminal or a session."
  [snapshot usage &named usage-at now]
  (def out @"Nodecode status\n")
  (each [lbl detail tone action] (status-lines snapshot usage :usage-at usage-at :now now)
    (cond (= :refresh action) nil
          (= "" lbl) (buffer/push out "\n")
          (buffer/push out (if (index-of tone [:warn :danger]) "! " "") lbl "  " detail "\n")))
  (string out))

(defn- headless-status [args sid]
  (or (tslash/no-args-guard "status" args)
      (let [snapshot (overview-json (when (string? sid) sid))
            u (try (usage/usage-json "today") ([e] @{"error" (string e)}))]
        (status-report-text snapshot u :usage-at (os/time)))))

(defn render-cells
  "Upstream slash.lisp's /cells listing: a line per cell -- its kind, the
  definitions it holds, whether it started or refused, or why it failed --
  then every standing notice this process's parts posted, or the empty
  folder's note."
  []
  (def recs (sort-by |($ :name) (values (cells/state :cells))))
  (if (empty? recs)
    (if (paths/cells-dir)
      (string "no cells: " (paths/cells-dir) " holds no cell folder")
      "no cells: the folder is disabled in this process")
    (string/join
      [;(seq [r :in recs]
          (def n (if-let [env (r :env)]
                   (length (seq [[k b] :pairs env :when (and (symbol? k) (table? b) (not (b :private)))] k))
                   0))
          (def kind (string/ascii-lower (string (or (r :kind) :code))))
          (case (r :status)
            :failed (string "cell " (r :name) ": FAILED " (or (r :error) "did not load"))
            (string "cell " (r :name) ": " kind ", " (util/plural n "definition")
                    (case (r :status)
                      :loaded ", started"
                      :refused (string ", REFUSED" (if (r :error) (string ", " (r :error)) ""))
                      :disabled ", disabled"
                      :library ", a library"
                      :unloaded ", unloaded"
                      ""))))
       ;(seq [[_ e] :in (sort (pairs (organism/state :notices))) :when (e :text)] (e :text))]
      "\n")))

(defn- headless-cells [args sid]
  (def w (util/trim (or args "")))
  (def i (string/find " " w))
  (if (= "new" (string/ascii-lower (if i (string/slice w 0 i) w)))
    (string "Say what it should do, starting “" (tfmt/cell-sentence ;(tfmt/new-cell-words (if i (string/slice w i) "")))
            "…”: the agent asks what it still needs, then builds it as a cell of its own, on at once.")
    (render-cells)))

# Upstream tui/generations.lisp's history in words and as a card, for a
# caller with no shell.  A change here is one sealed generation (from = to,
# its reason the title): this port's list carries no kinds, days or files.

(def- history-said "The changes the words name before `… N older'." 20)

(defn- history-of
  "The generations list as the history the words read: :changes newest
  first, each {:n :title :at :clock :day-label :day-long}, and :now."
  [&opt now]
  (def now (or now (os/time)))
  (def g (generations-json))
  (def [today] (tfmt/local-date now))
  (def [yesterday] (tfmt/local-date (- now 86400)))
  @{:now (unless (= :null (g "now")) (g "now"))
    :changes (seq [c :in (g "changes")]
               (def at (or (util/iso-epoch (or (c "at") "")) 0))
               (def [key words] (tfmt/local-date at))
               (def near (cond (deep= key today) "Today" (deep= key yesterday) "Yesterday"))
               @{:n (c "n") :title (or (c "reason") "") :at at :clock (tfmt/format-clock-minute (* 1000 at))
                 :day-label (or near words) :day-long (if near (string near ", " words) words)})})

(defn- history-holding [h n] (find-index |(= n ($ :n)) (h :changes)))
(defn- history-current [h] (when (h :now) (history-holding h (h :now))))

(defn- history-context [h]
  (def changes (h :changes))
  (def newest (if (empty? changes) 0 ((first changes) :n)))
  (def n (length changes))
  (string (if (h :now) (string "on #" (h :now)) (string "past #" newest ", unsealed"))
          " · " (util/plural n "change") " · " (util/plural newest "generation")))

(defn- history-row [h index current]
  (def c ((h :changes) index))
  (cells/run-row (string "#" (c :n) " " (c :title)) (string "/generations " (c :n))
                 :detail (string (if (= index current) "you are here · " "") (c :day-label) " " (c :clock))
                 :mark "•"))

(defn- history-dialog [h]
  (def current (history-current h))
  (cells/list-dialog :title "Generations" :context (history-context h)
                     :hint "enter go back to  esc close" :empty-label "No generation sealed yet"
                     :rows (seq [i :range [0 (length (h :changes))]] (history-row h i current))))

(defn- history-words [h]
  (def changes (h :changes))
  (def current (history-current h))
  (def said (min history-said (length changes)))
  (if (empty? changes)
    "No generation sealed yet: the first is sealed once a launch's folder proves."
    (string "Generations · " (history-context h)
            ;(seq [i :range [0 said] :let [r (history-row h i current)]]
               (string "\n" (r :mark) " " (r :label) " · " (r :detail)))
            "\n" (if (> (length changes) said) (string "… " (- (length changes) said) " older; ") "")
            "a pick asks before going back to it.")))

(defn- edits-words [edits]
  (if (> (length edits) 1)
    (string (string/join (map first edits) ", ") " have uncommitted edits")
    (let [[name n] (first edits)] (string name " has " (util/plural n "uncommitted edit")))))

(defn- edits-them [edits] (if (or (> (length edits) 1) (not= 1 ((first edits) 1))) "them" "it"))

(defn- history-ask-answer [h index number plan]
  (def c ((h :changes) index))
  (def current (history-current h))
  (def forward (and current (< index current)))
  (def go (if forward "go forward" "go back"))
  (def stamp (string (c :day-long) ", " (if (= number (c :n)) (c :clock) (string "generation " number))))
  (def context (string "generation " number " · " (c :title)))
  (def refusal (let [r (plan "refusal")] (when (string? r) r)))
  (def edits (seq [e :in (or (plan "edits") [])] [(e "name") (or (e "count") 0)]))
  (def moves (seq [l :in (or (plan "lines") [])]
               {:label (peg/replace-all ~(* "the checkout at " (some (if-not " " 1)) " has") "the checkout has" l)}))
  (defn runs [lbl how] (cells/run-row lbl (string "/generations " number " " how)))
  (defn answer [d how]
    @{"text" (string (d :title) (if (d :context) (string " · " (d :context)) "")
                     (if (d :summary) (string "\n" (d :summary)) "")
                     ;(seq [r :in (d :rows) :when (nil? (r :line))] (string "\n" (r :label)))
                     (if how (string "\n" how) ""))
      "dialog" (cells/dialog-json d)})
  (cond
    refusal
    (answer (cells/list-dialog :title (string "Can't go back to " stamp) :context context
                               :summary (string (util/capitalized refusal) ".") :tone :danger :hint "esc back"
                               :empty-label "Pick a change above the red line.")
            "Pick a change above the red line.")
    (and (= number (h :now)) (empty? edits))
    (answer (cells/list-dialog :title (string "You are on " stamp) :context context
                               :summary "Nothing moves: the folder stands here." :hint "esc back"
                               :empty-label "Pick another change to go to.")
            nil)
    (let [cur (or current -1)
          back (> index cur)
          between (- (max index cur) (max 0 (min index cur)))
          cost (cond (pos? between)
                     (string (if back "Undoes " "Redoes ") (util/plural between "change")
                             (if (and back (nil? current)) ", and what changed since the last seal" ""))
                     (and back (nil? current)) "Undoes what changed since the last seal"
                     "Nothing of yours moves")]
      (answer (cells/list-dialog :title (string (util/capitalized go) " to " stamp "?") :context context
                                 :summary cost :tone :warn :hint (string "enter " go "  esc stay")
                                 :rows [;(if (empty? edits) []
                                           [{:label (string (edits-words edits) ", and going back would lose " (edits-them edits) ".")}])
                                        ;moves
                                        ;(if (empty? edits)
                                           [{:label "Sessions, memory and settings stay; nodecode restarts on it once nothing is running."}
                                            (runs (string (util/capitalized go) " to #" number) "go")]
                                           [(runs "Keep the edits first, as a change you can come back to" "keep")
                                            (runs "Discard the edits into git stash first" "discard")])])
              (if (empty? edits)
                (string (util/capitalized go) " to #" number " does it.")
                "Keep the edits first, as a change you can come back to, or discard them into git stash; then it goes.")))))

(defn- history-go-words [number how]
  (def said @[])
  (try
    (do
      (unless (= "go" how)
        (each e (or ((cells/api "GET" (string "/api/gateway/generations/plan?to=" number)) "edits") [])
          (array/push said ((cells/api "POST" "/api/gateway/generations/edits" {"name" (e "name") "action" how}) "text"))))
      (string ;(map |(string $ ". ") said)
              ((cells/api "POST" "/api/gateway/generations/rollback" {"number" number}) "text")))
    ([e] (string ;(map |(string $ ". ") said)
                 (if (and (dictionary? e) (e :refusal)) (get-in e [:refusal :body "error" "message"] e) e)))))

(defn- headless-generations [args sid]
  (def tokens (words-of args))
  (def number (when (first tokens) (let [n (scan-number (first tokens))] (when (int? n) n))))
  (def how (when (get tokens 1) (string/ascii-lower (tokens 1))))
  (try
    (cond
      (empty? tokens) (let [h (history-of)] @{"text" (history-words h) "dialog" (cells/dialog-json (history-dialog h))})
      (and number (= 1 (length tokens)))
      (let [h (history-of)]
        (if-let [index (history-holding h number)]
          (history-ask-answer h index number (cells/api "GET" (string "/api/gateway/generations/plan?to=" number)))
          (if (empty? (h :changes))
            (string "There is no generation " number ": none is sealed yet")
            (string "There is no generation " number ": 1 to " ((first (h :changes)) :n) " are sealed"))))
      (and number (= 2 (length tokens)) (index-of how ["go" "keep" "discard"])) (history-go-words number how)
      "generations: no such change; /generations alone lists them")
    ([e] (string e))))

(defn- headless-snapshot [args sid]
  (try (images/save-image (images/dated-image-name)) ([e] (string "snapshot: " e))))

(defn- headless-snapshots [args sid]
  (def w (words-of args))
  (try (if (empty? w) (images/saved-images-text) (images/snapshots-command w))
    ([e] (string "snapshots: " (if (and (dictionary? e) (e :refusal)) (get-in e [:refusal :body "error" "message"] e) e)))))

(defn- headless-doctor [args sid] (tfmt/report-text (doctor-facts)))

(defn- headless-backup [args sid]
  (or (tslash/no-args-guard "backup" args)
      (let [path (backup/backup-file (backup/make-backup))]
        (string "backed up to " path " (" (util/size-text (os/stat path :size))
                "); it holds this home's keys, so keep it where you keep passwords"))))

# --- /profile without a terminal (upstream bare-sheets.lisp, dispatch.lisp)

(defn- profile-row-facts [r]
  (string/join (filter |(not (util/blank? $))
                       [(if (r :current) "this one" "") (if (r :sticky) "boots by default" "") (or (r :description) "")])
               " · "))

(defn- profile-named [name] (find |(= name ($ :name)) (profiles/profiles)))

(defn- profile-git-home? [r] (truthy? (and (r :home) (util/dir? (util/path-join (r :home) ".git")))))

(defn- profile-home-dialog
  "What can be done to R's home without a terminal, the dialog its row in
  /profile opens: booted by default, exported, cloned, pulled, deleted."
  [r]
  (def name (r :name))
  (cells/list-dialog
    :title name :summary (profile-row-facts r)
    :rows [;(case (profiles/boot-choice r)
              :unuse [(cells/run-row "Stop booting it by default" "/profile use default"
                                     :detail "a launch that names no profile takes the default home")]
              :use [(cells/run-row "Boot it by default" (string "/profile use " name)
                                   :detail "from the next launch that names no profile")]
              [])
           (cells/ask-row "Export its home" "Archive path" (string "/profile export " name)
                          :detail "settings and cells, without its store and keys"
                          :placeholder "where the tar.gz goes" :verb "export")
           (cells/ask-row "Export it whole" "Archive path" (string "/profile export " name " --whole")
                          :detail "its keys and a copy of its store with it"
                          :placeholder "where the tar.gz goes" :verb "export")
           (cells/ask-row "New profile from it" "Name" (string "/profile create --from " name)
                          :detail (if (r :current) "a clone of the home running here" "a clone of this home rather than the one running")
                          :placeholder "a-z, 0-9, - and _" :verb "create")
           ;(if (profile-git-home? r)
              [(cells/run-row "Pull its distribution" (string "/profile update " name) :detail "your edits ride on top")] [])
           ;(if (or (r :current) (= name "default")) []
              [(cells/run-row "Delete its whole home" (string "/profile delete " name)
                              :detail "store, layer and secrets: asked first")])]))

(defn- profile-room-dialog []
  (def records (profiles/profiles))
  (defn create-row [lbl line detail]
    (cells/ask-row lbl "Name" line :detail detail :placeholder "a-z, 0-9, - and _" :verb "create"))
  (cells/list-dialog
    :title "Profiles"
    :summary (string (length records) " home" (if (= 1 (length records)) "" "s") " · this one is " (paths/profile-name))
    :searchable true :search-placeholder "Type to search profiles…"
    :rows [;(seq [r :in records]
              (cells/run-row (r :name) (string "/profile " (r :name)) :detail (profile-row-facts r)
                             :mark (if (r :current) "*" " ") :mark-tone :accent))
           (create-row "+ New profile" "/profile create" "sharing your memories, skills and credentials")
           (create-row "+ New empty profile" "/profile create --blank" "nothing carried: the setup walk runs at its first launch")
           (create-row "+ New fork" "/profile create --clone-all" "your own cells and the layer copied too")
           (cells/ask-row "Bring a profile in" "Archive" "/profile import" :detail "from an archive an export wrote"
                          :placeholder "the tar.gz's path" :verb "import")
           (cells/ask-row "Install a distribution" "Repository" "/profile install" :detail "a home from a git repository"
                          :placeholder "its URL" :verb "install")]))

(defn- headless-profile [args sid]
  (def [w unclosed] (verbs/typed-words (or args "") "profile"))
  (when unclosed (break @{"text" unclosed}))
  (def verb? |(find (fn [v] (= $ (v :name))) profiles/profile-verbs))
  (cond
    (and (= 1 (length w)) (not (verb? (first w))) (profile-named (first w)))
    (let [r (profile-named (first w)) facts (profile-row-facts r)]
      @{"text" (string (r :name) (if (empty? facts) "" (string " · " facts)))
        "dialog" (cells/dialog-json (profile-home-dialog r))})
    (= "switch" (string/ascii-lower (or (first w) "")))
    (let [name (get w 1)
          out @{"text" (string "profile: switching relaunches the terminal it runs in, and this organism has none: /profile in a shell switches"
                               (if name (string "; booting " name " by default moves the next launch instead") ""))}]
      (when name
        (put out "dialog" (cells/dialog-json
                            (cells/list-dialog :title (string "Switch to " name)
                                               :summary "Only a shell switches: this organism has no terminal"
                                               :rows [(cells/run-row (string "Boot " name " by default") (string "/profile use " name)
                                                                     :detail "from the next launch that names no profile")]))))
      out)
    (try (profiles/profile-command w :command "/profile")
      ([e] (cond
             (and (dictionary? e) (e :needs-yes))
             (let [name (or (e :name) (last w))]
               @{"text" (string "profile: deleting " name " removes its whole home: its store, layer and secrets")
                 "dialog" (cells/dialog-json
                            (cells/list-dialog :title (string "Delete " name "?")
                                               :summary "Its whole home goes: store, layer and secrets" :tone :danger
                                               :rows [(cells/run-row (string "Delete " name) (string "/profile delete " name " --yes")
                                                                     :detail "nothing of it comes back")]))})
             (string "profile: " e))))))

# --- /import without a shell: the walk's own headless entry (import/slash.janet)

(defn- headless-import [args sid]
  (def [text d] ((import-route/entry 'run-slash) args (organism/store)))
  (def out @{"text" text})
  (when d (put out "dialog" (cells/dialog-json d)))
  out)

(var- headless-help "The /help arm, set once the catalog is." nil)

(defn index-slash
  "/index: bare, the meter and the picker; `reload' pins the index again at
  this conversation's next request (this port composes it fresh at every
  one); other text searches what is kept (upstream turn.lisp's INDEX-SLASH)."
  [args sid]
  # Words in quotes are the words, as every other list's search reads them,
  # and a quote never closed is refused: the shell keeps the line to fix.
  (when-let [why (verbs/unclosed-quote-text (or args "") "word")] (error why))
  (def args (util/unquoted (or args "")))
  (def {:stale-days stale} (knowledge/index-settings))
  (def stats (knowledge/knowledge-stats stale))
  (def [hot cold] (knowledge/hot-knowledge (knowledge/entries) stats stale))
  (defn cell-of [e] (or (e :cell) (e :kind)))
  (def meter (string (length hot) " hot · " (length cold) " cold · "
                     (let [n (length (distinct (map cell-of [;hot ;cold])))] (util/plural n "cell"))))
  (cond
    (empty? args)
    (let [rows @[;(map |{:key (cell-of $) :label ($ :name) :detail (or ($ :summary) "") :value (string "$" ($ :name) " ")
                         :mark "• " :mark-tone :success} hot)
                 ;(map |{:key (cell-of $) :label ($ :name) :detail (or ($ :summary) "") :value (string "$" ($ :name) " ")
                         :mark "  " :mark-tone :success} cold)]
          labels (distinct (map |($ :key) rows))]
      [meter
       (cells/list-dialog
         :title "Index" :context meter
         :tabs [{:label "all" :count (length rows)} ;(map (fn [l] {:label l :value l :count (count |(= l ($ :key)) rows)}) labels)]
         :searchable true :search-placeholder "Type to search what is kept…"
         :empty-label "Nothing kept yet: ask the model to remember something, and it keeps it here"
         :hint (string "enter " (if (empty? rows) "choose" "insert $name") (if (empty? labels) "" "  tab cell")
                       "  esc close  ↑↓ navigate  type search")
         :rows [;rows
                (cells/ask-row "Search what is kept" "Search" "/index"
                               :detail "names, descriptions and the files' own text, hot and cold"
                               :placeholder "Words to look for" :verb "search")
                (cells/run-row "Pin the index again" "/index reload"
                               :detail "this conversation reads it fresh at its next request")])])
    (= "reload" (string/ascii-lower args)) "The index is pinned again at this conversation's next request"
    (let [needle (string/ascii-lower args)
          text-of |(string/ascii-lower (or (try (slurp ($ :path)) ([_] nil)) ""))
          hits (filter |(or (string/find needle ($ :name)) (string/find needle (string/ascii-lower (or ($ :summary) "")))
                            (and ($ :path) (string/find needle (text-of $))))
                       [;hot ;cold])
          hits [;(filter |($ :project) hits) ;(filter |(not ($ :project)) hits)]
          cold? (tabseq [e :in cold] e true)]
      (if (empty? hits)
        (string "Nothing kept mentions “" args "”: ask the model to remember it")
        (string (string/join (seq [e :in (array/slice hits 0 (min 20 (length hits)))]
                               (string (e :name) " [" (cell-of e) (if (cold? e) ", cold" "") "] — " (or (e :summary) "")))
                             "\n")
                (if (> (length hits) 20) (string "\n(" (- (length hits) 20) " more: a longer text narrows it)") ""))))))

# The bare dialogs (bare.lisp): what a builtin typed alone answers.
(def- room-model-picks "The most models one provider's row offers as picks." 25)
(def- room-frequent-models "The most models /models' Frequently used rows name." 8)

(defn- room-frequent []
  (def rows (try ((usage/frequent-models-json) "models") ([_] [])))
  (def pairs (seq [r :in rows :when (and (string? (r "provider")) (string? (r "model")))] [(r "provider") (r "model")]))
  (array/slice pairs 0 (min room-frequent-models (length pairs))))

(defn- room-model-rows [key head pairs in-use]
  (def seen @{})
  (seq [[p id] :in pairs :when (not (seen [p id])) :before (put seen [p id] true)]
    (def here (deep= [p id] in-use))
    (merge (cells/run-row id (string head " " p " " id) :detail (string (if here "in use · " "") p)
                          :mark (if here "●" "") :mark-tone :accent)
           {:key key})))

(defn- room-provider-rows [key head]
  (def [models] (try (provider/model-choices) ([_] [[]])))
  (def by @{})
  (each r models
    (when (string? (r "provider"))
      (unless (by (r "provider")) (put by (r "provider") @[]))
      (array/push (by (r "provider")) (r "model"))))
  (seq [[p ids] :in (sort (pairs by)) :when (pos? (length ids))]
    {:key key :label p :detail (string (length ids) " model" (if (= 1 (length ids)) "" "s"))
     :run @{"enter" (string "/models list " p)}
     :options (seq [id :in (array/slice ids 0 (min room-model-picks (length ids)))]
                {:label id :line (string head " " p " " id)})}))

(defn- models-room-dialog
  "/models typed alone in a room or the web page: Main, Auxiliary and Decider,
  the shell's tabs, each the frequently used models, every provider's own,
  and a field for any other."
  [sid]
  (def t (target-json (when (string? sid) sid)))
  (def main-in [(t "provider") (t "model")])
  (def [ap am _ configured] (side/auxiliary-model))
  (def aux-in (when configured [ap am]))
  (def d (side/decider-model))
  (def decider (when d (d :id)))
  (def frequent (room-frequent))
  (defn another [key line]
    (merge (cells/ask-row "Another model" "Model" line :detail "any model a provider here serves"
                          :placeholder "its id, or its provider and id" :verb "switch")
           {:key key}))
  (cells/list-dialog
    :title "Models"
    :summary (string "Main " (t "provider") "/" (t "model") " · auxiliary "
                     (if aux-in (string (aux-in 0) "/" (aux-in 1)) "same as main")
                     " · decider " (or decider "none"))
    :searchable true :search-placeholder "Type to search models…"
    :tabs [{:label "Main" :value "main"} {:label "Auxiliary" :value "aux"} {:label "Decider" :value "decider"}]
    :rows [;(room-model-rows "main" "/models" [main-in ;frequent] main-in)
           ;(room-provider-rows "main" "/models")
           (another "main" "/models")
           (merge (cells/run-row "Same as main" "/models aux default"
                                 :detail (string (if aux-in "" "in use · ") "each session's own model")
                                 :mark (if aux-in "" "●") :mark-tone :accent)
                  {:key "aux"})
           ;(room-model-rows "aux" "/models aux" [;(if aux-in [aux-in] []) ;frequent] aux-in)
           ;(room-provider-rows "aux" "/models aux")
           (another "aux" "/models aux")
           ;(seq [c :in (side/decider-choices) :let [here (= (c :id) decider)]]
              (merge (cells/run-row (c :name) (string "/models decider " (c :id))
                                    :detail (string (if here "in use · " "") (c :model) " · " (side/decider-address (c :base)))
                                    :mark (if here "●" "") :mark-tone :accent)
                     {:key "decider"}))
           (merge (cells/run-row "None" "/models decider none"
                                 :detail (string (if decider "" "in use · ") "nothing decides")
                                 :mark (if decider "" "●") :mark-tone :accent)
                  {:key "decider"})]))

(defn- cells-room-dialog []
  (def recs (sort-by |($ :name) (values (cells/state :cells))))
  (def failed (count |(index-of ($ :status) [:failed]) recs))
  (def report (string/split "\n" (render-cells)))
  (defn detail-of [r]
    (def lead (string "cell " (r :name) ": "))
    (string/join (seq [l :in report :when (string/has-prefix? lead l)] (string/slice l (length lead))) " · "))
  (cells/list-dialog
    :title "Cells"
    :summary (if (empty? recs) (render-cells)
               (string (length recs) " cell" (if (= 1 (length recs)) "" "s") (if (pos? failed) (string " · " failed " failed") "")))
    :searchable true :search-placeholder "Type to search cells…"
    :rows [;(seq [r :in recs] {:label (r :name) :detail (detail-of r)})
           ;(seq [[_ e] :in (sort (pairs (organism/state :notices))) :when (e :text)] {:label "notice" :detail (e :text)})
           (cells/run-row "+ New cell" "/cells new" :detail "made by talking: the agent asks what it still needs")]))

(def- bare-dialogs
  @{"models" (fn [sid] (models-room-dialog sid))
    "usage"
    (fn [sid]
      (cells/list-dialog
        :title "Usage"
        :summary "What every session spent at catalog prices: calls, the cache, the waits, by day, model, session and folder"
        :rows (seq [[l w] :in [["Today" "today"] ["The last 7 days" "7d"] ["The last 30 days" "30d"] ["All of it" "all"]]]
                (cells/run-row l (string "/usage " w)))))
    "cells" (fn [sid] (cells-room-dialog))
    "profile" (fn [sid] (profile-room-dialog))
    "import" (fn [sid] ((import-route/entry 'import-dialog)))
    "rename"
    (fn [sid]
      (def title (when-let [s (and (string? sid) (store/session (st) sid))] (s "title")))
      (cells/list-dialog
        :title "Name this session"
        :summary (if (util/blank? title) "No name yet" (string "Now: " title))
        :rows [(cells/ask-row "Type a new name" "Name" "/rename" :detail "one line, 64 characters at most"
                              :placeholder "The session's new name" :verb "rename")
               (cells/run-row "The name the first prompt makes" "/rename default" :detail "give the made name back")]))
    "evict"
    (fn [sid]
      (cells/list-dialog
        :title "Evict context"
        :summary "Drop the oldest turns from what the model is sent; the transcript keeps them"
        :rows [;(seq [[p l] :in [[50 "Half the history"] [25 "A quarter of it"] [75 "Three quarters of it"] [100 "All of it that can go"]]]
                  (cells/run-row l (string "/evict " p) :detail (string p "% of the retained turns, oldest first")))
               (cells/run-row "Through a turn you pick" "/context history"
                              :detail "the retained turns, each with what evicting through it frees")]))
    "think"
    (fn [sid]
      (def t (target-json (when (string? sid) sid)))
      (def ladder (effort-ladder t))
      (def now (unless (= :null (t "effort")) (t "effort")))
      (unless (empty? ladder)
        (cells/list-dialog
          :title "Reasoning effort"
          :summary (string (t "provider") "/" (t "model") ", from the next turn, here and in every new session")
          :rows [(cells/run-row "Default" "/think default" :detail "the model's own" :mark (if (nil? now) "●" "") :mark-tone :accent)
                 ;(seq [r :in ladder]
                    (cells/run-row r (string "/think " r)
                                   :detail (cond (= r "off") "answer without reasoning"
                                                 (side/auto-effort? r) "the decider picks the rung per turn" "")
                                   :mark (if (= r now) "●" "") :mark-tone :accent))])))})

(def headless-builtins
  "The builtins a caller with no shell runs, in /help order: [name session?
  arm], ARM (fn [args sid]) answering text, or {text dialog}.  The names
  they answer to, aliases too, are tui/slash's catalog's."
  [["help" false (fn [a s] (headless-help a s))]
   ["clear" true headless-clear]
   ["rename" true headless-rename]
   ["undo" true headless-undo]
   ["redo" true headless-redo]
   ["models" true headless-models]
   ["evict" true headless-evict]
   ["context" true headless-context]
   ["status" false headless-status]
   ["usage" false (fn [a s] (usage/headless-usage a))]
   ["cells" false headless-cells]
   ["generations" false headless-generations]
   ["snapshot" false headless-snapshot]
   ["snapshots" false headless-snapshots]
   ["doctor" false headless-doctor]
   ["backup" false headless-backup]
   ["profile" true headless-profile]
   ["import" false headless-import]
   ["think" true headless-think]
   ["btw" true (fn [a s] (btw-answer (require-session s "btw") a))]])

(defn- find-builtin
  "The headless builtin NAME, or an alias the slash catalog gives it, names."
  [name]
  (when-let [e (tslash/find-builtin name)]
    (find |(= (e :name) ($ 0)) headless-builtins)))

(defn- builtin-description [name]
  (or (get (tslash/find-builtin name) :description) ""))

(defn slash-catalog
  "Every command a caller with no shell runs, in /help order: the builtins
  with a headless arm, then each cell's command a builtin does not shadow.
  {name description session trigger? reads? args?} each, as GET
  /api/gateway/slash lists them."
  []
  @[;(seq [[n session] :in headless-builtins]
       @{"name" n "description" (builtin-description n) "session" session})
    ;(seq [[n c] :in (sort-by first (pairs (cells/state :commands)))
           :when (not (find-builtin n))]
       (def o @{"name" n "description" (or (c :description) "") "session" (not= false (c :session))})
       (when (c :trigger) (put o "trigger" (c :trigger)))
       (when (c :args) (put o "args" (c :args)))
       (unless (empty? (or (c :reads) [])) (put o "reads" (map |(string/ascii-lower (string $)) (c :reads))))
       o)])

(set headless-help
     (fn [args sid]
       (string/join (seq [e :in (slash-catalog)] (string "/" (e "name") " — " (e "description"))) "\n")))

(defn slash
  "Run one slash command LINE without a shell for SID: {text dialog?
  effects?}, as POST /api/gateway/slash answers. EFFECTS names those the
  caller performs (bound as (dyn :slash-effects)); DRAFT the caller's input
  box, handed only to a command that reads it."
  [line sid &named effects draft]
  (def text (util/trim line))
  (unless (string/has-prefix? "/" text) (error (string "not a slash command: " (string/format "%j" line))))
  (def text (string/slice text 1))
  (def i (string/find " " text))
  (def name (string/ascii-lower (if i (string/slice text 0 i) text)))
  (def args (if i (util/trim (string/slice text (inc i))) ""))
  (def builtin (find-builtin name))
  (def command (unless builtin (get-in cells/state [:commands name])))
  (with-dyns [:slash-effects (or effects [])]
    (cond
      (and (nil? builtin) (nil? command))
      (if (tslash/find-builtin name)
        @{"text" (string "/" ((tslash/find-builtin name) :name) " needs an interactive shell")}
        @{"text" (tslash/unknown-text name)})
      builtin
      (let [[n _ arm] builtin
            bare (when (empty? args) (when-let [f (bare-dialogs n)] (f sid)))]
        (if bare
          @{"text" (dialog-words bare) "dialog" (cells/dialog-json bare)}
          (let [v (arm args sid)]
            (if (dictionary? v) v @{"text" (string v)}))))
      (let [a (cells/command-answer name args sid :draft draft)
            out @{"text" (a :text)}]
        (when (a :dialog) (put out "dialog" (a :dialog)))
        (when (a :effects) (put out "effects" (a :effects)))
        out))))

(route "/api/gateway/slash"
       (fn [req]
         (case (method req)
           "GET" @{"commands" (slash-catalog)}
           "POST" (let [body (request-json req)
                        line (body "line")]
                    (unless (and (string? line) (not (empty? (util/trim line))))
                      (refuse 400 "invalid_request" "line must be a non-empty string"))
                    (def line (if (string/has-prefix? "/" (util/trim line)) line (string "/" (util/trim line))))
                    (def effects (seq [n :in (if (indexed? (body "effects")) (body "effects") [])
                                       :when (index-of n cells/effect-names)]
                                   (keyword n)))
                    (def draft (when (string? (body "draft")) (body "draft")))
                    (def sid (when (string? (body "session_id")) (body "session_id")))
                    (def [ok v] (try [true (slash line sid :effects effects :draft draft)] ([e] [false e])))
                    (unless ok
                      (if (and (dictionary? v) (v :refusal)) (error v) (refuse 400 "command_failed" (string v))))
                    v)
           (error-response 405 "method_not_allowed" "slash is a GET or a POST"))))

(route "/api/gateway/btw"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "btw is a POST"))
         (def body (request-json req))
         (def sid (body "session_id"))
         # A session standing by (a /fork not yet spoken in) becomes
         # durable here, as its first prompt would make it: the side call's
         # spend is written to it, and a fork's carried turns are its context.
         (when (and (string? sid) (standby sid)) (gateway/materialize-standby sid))
         (unless (and (string? sid) (store/session (st) sid))
           (refuse 400 "invalid_request" "btw needs a session: session_id names one"))
         (unless (and (string? (body "question")) (not (util/blank? (body "question"))))
           (refuse 400 "invalid_request" "question must be a non-empty string"))
         (when (> (util/char-count (body "question")) verbs/btw-question-cap)
           (refuse 400 "invalid_request" (string "question holds at most " verbs/btw-question-cap " characters")))
         (def history (if (indexed? (body "history")) (body "history") []))
         (when (and (empty? history) (util/blank? (btw-context sid)))
           (refuse 409 "nothing_to_ask" btw-nothing-text))
         # The shell that asked names its question ("ask"): what the call waits
         # for goes to it live, a retry, or null once another model is asked.
         (def ask (body "ask"))
         (defn on-event [e]
           (when (and ask (index-of (e :kind) [:retry :fallback]))
             (organism/publish @{"type" "side_retry" "session_id" sid "ask" ask "retry" (provider/retry-said e)} sid)))
         (def [ok v] (try [true (btw-answer sid (body "question") history on-event)] ([e] [false e])))
         (unless ok (refuse 502 "btw_failed" (account/error-text v)))
         @{"text" v}))

# ------------------------------------------------------------- settings
# Upstream settings.lisp's routes over the declared sections (settings.janet
# holds them: the core's and every cell's): GET the sheet, POST a write
# {path, value | remove: true | secret}, POST /probe a field's choices or a
# section's check.

(route "/api/gateway/config"
       (fn [req]
         (case (method req)
           "GET" (settings/settings-json)
           "POST" (settings/settings-json (settings/write! (request-json req)))
           (error-response 405 "method_not_allowed" "config is a GET or a POST"))))

(route "/api/gateway/config/probe"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "probe is a POST"))
         (settings/probe (request-json req))))

# ------------------------------------------------------------- update, account
# Upstream update.lisp's and account-login.lisp's routes: the organism's
# update applied (or checked), and the browser sign-in begun or ended here.

(route "/api/gateway/update"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "update is a POST"))
         (def body (request-json req))
         (def version (when (string? (body "version")) (body "version")))
         (def check (= true (body "check")))
         (if (and (not (update/installed-build?)) (not (update/current-label)))
           @{"from" (update/effective-label) "to" (update/effective-label) "verdict" "same" "applied" "current"
             "text" (update/no-install-text version) "held" @[]}
           (let [result (try (update/upgrade-organism :version version :hold (truthy? version) :check check :apply true)
                          ([e] (refuse 400 "update_refused" (string e))))]
             @{"from" (result :from) "to" (result :to)
               "verdict" (string (or (result :verdict) (if (= :current (result :applied)) "same" "restart")))
               "applied" (string (result :applied))
               "text" (update/update-answer-text result)
               "held" (seq [[what why] :in (or (result :held) [])] (string what " — " why))}))))

(defn- account-refusal [e]
  (if (account/upstream-error? e)
    (refuse (if (= "upstream_timeout" (e :code)) 504 502) (e :code) (e :account-error))
    (refuse 400 "invalid_request" (account/error-text e))))

(route "/api/gateway/account/login"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "account sign-in is a POST"))
         (def mode ((request-json req) "mode"))
         (unless (index-of mode account/account-modes)
           (refuse 400 "invalid_request" "mode must be \"subscription\" or \"api\""))
         (def [ok e] (try [true (account/login-start mode)] ([e] [false e])))
         (unless ok (account-refusal e))
         (account/account-json)))

(route "/api/gateway/account/logout"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "account sign-out is a POST"))
         (account/organism-logout)))

# ------------------------------------------------------------- overview, prompts

(route "/api/gateway/overview"
       (fn [req] (overview-json (get-in req [:query "session_id"]))))

(def prompt-history-rows "The most input facts the prompt history reads." 5000)

(defn prompt-history
  "Every prompt committed to a turn on this store, newest first, as [LANE
  TEXT] (upstream history.lisp): the lane read off the session id, a
  follow-up's second commit and the reflection's own words left out."
  []
  (def events (store/events-of-type (st) "turn.input_committed"))
  (def out @[])
  (loop [i :down-to [(dec (length events)) (max 0 (- (length events) prompt-history-rows))]
         :let [e (events i) p (or (e "payload") {}) sid (or (e "session_id") "")]
         :unless (or (= "follow-up" (p "disposition"))
                     (string/has-prefix? "experience:" (string (or (p "prompt-id") "")))
                     (string/has-prefix? "experience" sid))]
    (def m (p "message"))
    (array/push out [(or (find |(string/has-prefix? $ sid) ["discord" "telegram" "cron"]) "tui")
                     (cond (string? m) m
                           (indexed? m) (string/join (seq [c :in m :when (and (dictionary? c) (string? (c "text")))] (c "text")) "")
                           "")]))
  out)

(route "/api/gateway/prompts"
       (fn [req] @{"prompts" (seq [[lane text] :in (prompt-history)] @{"lane" lane "text" text})}))

# ------------------------------------------------------------- images

(route "/api/gateway/images"
       (fn [req]
         (def out @{"text" (images/saved-images-text)})
         (when-let [img (organism/state :image)]
           (when (img :name) (put out "running" (img :name)))
           (when (img :saved) (put out "running_saved" (img :saved))))
         out))

(defn- image-name [req what &opt refusal]
  (def name ((request-json req) "name"))
  (def why ((or refusal images/image-name-refusal) name))
  (when why (refuse 400 "invalid_request" (if (string? name) why (string what " takes {\"name\": NAME}"))))
  name)

(route "/api/gateway/images/save"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "save is a POST"))
         @{"text" (images/save-image (image-name req "save" images/new-image-name-refusal))}))

(route "/api/gateway/images/restore"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "restore is a POST"))
         @{"text" (images/restore-image (image-name req "restore") :restart true)}))

(route "/api/gateway/images/switch"
       (fn [req]
         (unless (= "POST" (method req)) (refuse 405 "method_not_allowed" "switch is a POST"))
         (def name ((request-json req) "name"))
         (def name (when (string? name) name))
         (when-let [why (and name (images/image-name-refusal name))] (refuse 400 "invalid_request" why))
         (when-let [why (images/switch-refusal name)] (refuse 400 "invalid_request" why))
         @{"text" (images/switch-image name)}))

# ------------------------------------------------------------- history, header

(route "history"
       (fn [req sid]
         (unless (store/session (st) sid) (refuse 404 "unknown_session" "session does not exist"))
         (def all (events-of sid))
         (def before (or (query-integer req "before") (inc (store/session-cursor (st) sid))))
         (def limit (min (or (query-integer req "limit") 128) 512))
         (def below (filter |(< ($ "seq") before) all))
         (def rows (array/slice below (max 0 (- (length below) limit))))
         (def floor (if (empty? rows) 0 ((first rows) "seq")))
         (def [visible _] (checkpoint/visible-turn-set (st) sid))
         @{"session_id" sid
           "frames" (seq [e :in rows :when (and (gateway/streamed? (e "type"))
                                                 (checkpoint/turn-visible? (e "turn_id") visible))]
                      (store/accumulated-frame e))
           "next_before" floor
           "has_more" (and (not (empty? rows)) (truthy? (find |(< ($ "seq") floor) all)))}))

(defn- usage-slot [p]
  (tabseq [[k v] :pairs (or p {}) :when (number? v)] (string/replace-all "-" "_" k) v))

(defn session-header-json
  "What the header of a shell on SID shows (upstream's session-header-json):
  its title, what the whole session spent (store/session-spend), what its
  newest round on the head's chain put in the window, and the log position
  of that round."
  [sid]
  (def [visible _] (checkpoint/visible-turn-set (st) sid))
  (var newest nil)
  (var through 0)
  (each e (events-of sid)
    (when (and (= "turn.usage" (e "type")) (checkpoint/turn-visible? (e "turn_id") visible))
      (set newest (usage-slot (e "payload")))
      (set through (e "seq"))))
  @{"session_id" sid
    "title" (or (get (store/session (st) sid) "title") (store/first-prompt-line (events-of sid)) "")
    "session_usage" (store/session-spend (st) sid)
    "context_usage" (or newest @{})
    "through" through})

(route "header"
       (fn [req sid]
         (unless (store/session (st) sid) (refuse 404 "unknown_session" "session does not exist"))
         (session-header-json sid)))

# ------------------------------------------------------------- install

(defn install!
  "Put this module's routes, control.janet's and backup.janet's on the
  gateway, and its headless slash commands where the gateway's rpc reads
  them: what loading this module did before it rode the image packed.
  The gateway calls it once, the first time it is asked (gateway.janet's
  `ensure-routes!`)."
  []
  (control/install!)
  (each [path f] routes (gateway/route path f))
  (put gateway/state :slash slash)
  (put gateway/state :slash-catalog slash-catalog))
