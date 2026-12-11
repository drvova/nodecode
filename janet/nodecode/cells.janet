# cells.janet -- the cell system: folders under ~/.nodecode/cells/ that
# teach the organism something new.
#
# SPDX-License-Identifier: MIT
#
# A cell is a folder holding cell.jdn, its manifest:
#
#   {:name "guard" :version "1.0.0" :kind :peripheral   # or :library :layer :knowledge
#    :description "Refuses risky shell commands before they run"
#    :requires {"other-cell" ">=1.0"}                    # load order and compatibility
#    :nodecode ">=0.9"                                   # the organism versions it runs on
#    :entry "cell.janet"}                                # the code, loaded from source
#                                                        # (or a list of files, loaded in order)
#
# Presence is enabled; "cells": {"NAME": {"enabled": false}} in the config
# vetoes one.  A cell's code runs in an environment of its own whose parent
# is the eval environment, so its private names never collide with another
# cell's.  One (define-cell NAME clauses...) form declares what it adds --
# hooks, tools, providers, slash commands, a start function -- and the
# loader derives the exact inverse from it, so a cell unloads cleanly and
# hot-reloads without a restart.  A cell's load is one registry transaction:
# if any part fails, nothing it did stays.  Every folder is a git repository;
# installs, edits and removals are commits, and generations record heads.
#
# A cell's code may use the organism's own modules by name, (use-organ
# "http") binding http/request and the rest privately, and the public
# definitions of a cell it requires, (use-cell "channel-kit"): a cell that
# others stand on is a library they share.  Unloading a cell unloads the
# cells that require it first; reloading it loads them again after.  A
# cell's :route clauses answer the organism's control surface (api below),
# beside the built-in /api/gateway/cells.

(import ./util)
(import ./json)
(import ./paths)
(import ./config)
(import ./git)
(import ./registry)
(import ./evolve)
(import ./semver)
(import ./organism)
(import ./provider)
(import ./turn)
(import ./store)
(import ./secrets)
(import ./http)
(import ./websocket)
(import ./tasks)
(import ./sys)
(import ./checkpoint)
(import ./context)

(def state @{:cells @{} :commands @{} :routes @{}})   # name -> record ; slash command -> {:fn :description :cell} ; "METHOD path" -> {:fn :cell}

(def organs
  "The organism's modules a cell may use by name with use-organ."
  @{"util" (require "./util") "json" (require "./json") "paths" (require "./paths")
    "config" (require "./config") "registry" (require "./registry") "organism" (require "./organism")
    "turn" (require "./turn") "store" (require "./store") "secrets" (require "./secrets")
    "http" (require "./http") "websocket" (require "./websocket") "tasks" (require "./tasks")
    "sys" (require "./sys") "checkpoint" (require "./checkpoint") "context" (require "./context")})

(def- shipped-root
  (let [here (dyn :current-file)]
    (util/path-join (util/dirname (util/dirname (or here "nodecode/cells.janet"))) "cells")))

(def shipped
  "The cells this binary carries, read when the binary was built: name -> {path text}."
  (let [out @{}]
    (each name (util/list-dir shipped-root)
      (def d (util/path-join shipped-root name))
      (when (util/file? (util/path-join d "cell.jdn"))
        (def files @{})
        (each f (util/walk-files d) (put files f (string (slurp (util/path-join d f)))))
        (put out name files)))
    out))

# ---------------------------------------------------------------- manifest

(defn read-manifest [dir]
  (def p (util/path-join dir "cell.jdn"))
  (when (util/file? p)
    (def m (try (parse (slurp p)) ([e] (error (string "cell.jdn in " dir ": " e)))))
    (unless (dictionary? m) (error (string "cell.jdn in " dir " is not a table")))
    (merge {:name (util/basename dir) :version "0.0.0" :kind :peripheral :entry "cell.janet" :requires {}}
           m)))

(defn discover
  "Every folder under cells/ with a manifest: [{:dir :manifest}] or {:dir :error}."
  []
  (seq [name :in (util/list-dir (paths/cells-dir))
        :let [d (util/path-join (paths/cells-dir) name)]
        :when (and (util/dir? d) (not (string/has-prefix? "." name)))]
    (try {:dir d :name name :manifest (read-manifest d)}
      ([e] {:dir d :name name :error (string e)}))))

(defn enabled? [name]
  (not= false (config/get-in ["cells" name "enabled"])))

(defn load-order
  "CELLS sorted so a cell loads after every cell it requires. Cells with a
  missing, incompatible or cyclic requirement come back in :refused."
  [cells]
  (def by-name (tabseq [c :in cells :when (c :manifest)] (get-in c [:manifest :name]) c))
  (def order @[])
  (def refused @[])
  (def mark @{})
  (defn visit [name path]
    (def c (by-name name))
    (case (mark name)
      :done true
      :visiting (do (array/push refused {:name name :reason (string "requirement cycle: " (string/join [;path name] " -> "))}) false)
      (do
        (put mark name :visiting)
        (var ok true)
        (eachp [dep req] (or (get-in c [:manifest :requires]) {})
          (def d (by-name dep))
          (cond
            (nil? d) (do (set ok false) (array/push refused {:name name :reason (string "requires " dep ", which is not installed")}))
            (not (semver/satisfies? (get-in d [:manifest :version]) req))
            (do (set ok false) (array/push refused {:name name :reason (string "requires " dep " " req "; " (get-in d [:manifest :version]) " is installed")}))
            (not (visit dep [;path name])) (set ok false)))
        (when-let [need (get-in c [:manifest :nodecode])]
          (unless (semver/satisfies? organism/version need)
            (set ok false)
            (array/push refused {:name name :reason (string "runs on nodecode " need "; this is " organism/version)})))
        (put mark name :done)
        (when ok (array/push order c))
        ok)))
  (each name (sort (keys by-name)) (visit name []))
  [(distinct order) (util/distinct-by |($ :name) refused)])

# ----------------------------------------------------------- define-cell

(defn define-cell
  "Declare what this cell adds. Clauses, any number of each:
    :hook [name key (fn [next & args] ...)]
    :tool [name description schema (fn [input ctx] ...)]
    :provider [name spec]
    :command [name (fn [args session-id] ...) description]
    :start (fn [section-config] ... optional stop thunk)
    :section [\"path\" \"in\" \"config\"]
    :route [method path (fn [query body] answer)]   (api below)"
  [name & clauses]
  (def rec (or (dyn :nc/cell) (error "define-cell runs while a cell loads")))
  (def decl @{:name name :hooks @[] :tools @[] :providers @[] :commands @[] :routes @[] :start nil :section nil})
  (var i 0)
  (while (< i (length clauses))
    (def k (clauses i))
    (def v (clauses (inc i)))
    (case k
      :hook (array/push (decl :hooks) v)
      :tool (array/push (decl :tools) v)
      :provider (array/push (decl :providers) v)
      :command (array/push (decl :commands) v)
      :route (array/push (decl :routes) v)
      :start (put decl :start v)
      :section (put decl :section v)
      (error (string "define-cell: unknown clause " k)))
    (+= i 2))
  (put rec :decl decl)
  name)

(defn- section-of [rec]
  (def decl (rec :decl))
  (def path (or (and decl (decl :section)) ["cells" (rec :name)]))
  (or (config/get-in path) @{}))

(defn- apply-decl!
  "Make the cell's declaration live, recording each piece so unload can undo it."
  [rec]
  (def decl (rec :decl))
  (def undo @[])
  (put rec :undo undo)
  (when decl
    (each [n key f] (decl :hooks)
      (registry/add-hook! n key f)
      (array/push undo (fn [] (try (registry/remove-hook! n key) ([_] nil)))))
    (each [n desc schema f] (decl :tools)
      (turn/register-tool n desc schema f)
      (array/push undo (fn [] (turn/unregister-tool n))))
    (each [n spec] (decl :providers)
      (provider/register-provider n spec)
      (array/push undo (fn [] (put provider/registered-providers (string n) nil))))
    (each [n f desc] (decl :commands)
      (put-in state [:commands (string n)] {:fn f :description desc :cell (rec :name)})
      (array/push undo (fn [] (put-in state [:commands (string n)] nil))))
    (each [method path f] (decl :routes)
      (def key (string (string/ascii-upper (string method)) " " path))
      (put-in state [:routes key] {:fn f :cell (rec :name)})
      (array/push undo (fn [] (put-in state [:routes key] nil))))
    (when-let [start (decl :start)]
      (def stop (start (section-of rec)))
      (when (function? stop) (array/push undo stop)))))

(defn- unapply! [rec]
  (each u (reverse (or (rec :undo) [])) (try (u) ([e] (eprint "cell " (rec :name) " stop: " e))))
  (put rec :undo nil))

# ------------------------------------------------------------- loading

(defn load-cell
  "Load one discovered cell. Returns its record (status :loaded, :refused or :failed)."
  [c]
  (def m (c :manifest))
  (def name (m :name))
  (def rec @{:name name :dir (c :dir) :manifest m :kind (m :kind) :status :loading :env nil})
  (put-in state [:cells name] rec)
  (cond
    (index-of (m :kind) [:layer :knowledge]) (put rec :status :data)
    (not (enabled? name)) (put rec :status :disabled)
    (let [entries (map |(util/path-join (c :dir) $) (if (indexed? (m :entry)) (m :entry) [(m :entry)]))
          entry (first entries)]
      (if (not (all util/file? entries))
        (put rec :status :library)
        (let [cenv (table/setproto @{:nc/cell-name name} (evolve/env))
              [ok err] (try
                         (do
                           (registry/transact
                             (fn []
                               (with-dyns [:nc/cell rec :nc/cell-env cenv :nc/ctx @{:no-keep true :session-id (string "cell:" name)}]
                                 (each entry entries
                                   (each f (evolve/read-cell (slurp entry))
                                     (def form (f :form))
                                     (def compiled (compile form cenv entry))
                                     (if (function? compiled) (compiled)
                                       (error (string (util/basename entry) ": " (compiled :error) " (line " (compiled :line) ")"))))))
                               (put rec :env cenv)
                               (apply-decl! rec)))
                           [true nil])
                         ([e] [false e]))]
          (if ok (put rec :status :loaded)
            (do (unapply! rec)
              (put rec :status :failed)
              (put rec :error (string err))))))))
  rec)

(defn dependents
  "The loaded cells that require NAME, directly or through another, the
  nearest first."
  [name]
  (def out @[])
  (defn walk [n]
    (each [other rec] (sort-by first (pairs (state :cells)))
      (when (and (= :loaded (rec :status)) (not (index-of other out))
                 (get-in rec [:manifest :requires n]))
        (array/push out other)
        (walk other))))
  (walk name)
  out)

(defn- unload-one [name]
  (def rec (get-in state [:cells name]))
  (when rec
    (unapply! rec)
    (put rec :status :unloaded)
    (put rec :env nil))
  rec)

(defn unload-cell
  "Stop a loaded cell and take back everything its declaration added; the
  cells that require it are unloaded first, their code holding its
  definitions."
  [name]
  (each d (reverse (dependents name)) (unload-one d))
  (unload-one name))

(defn load-all
  "Load every enabled cell in dependency order (layers and knowledge are data
  here; the layer loads after, from evolve/boot-layer)."
  []
  (def found (discover))
  (each c found
    (when (c :error) (put-in state [:cells (c :name)] @{:name (c :name) :dir (c :dir) :status :failed :error (c :error)})))
  (def [order refused] (load-order (filter |($ :manifest) found)))
  (each r refused
    (put-in state [:cells (r :name)] @{:name (r :name) :status :refused :error (r :reason)}))
  (each c order (load-cell c))
  (values (state :cells)))

(defn reload-cell
  "Hot-reload NAME from its folder: unload it, then load it again, and the
  cells that require it after it."
  [name]
  (def standing (dependents name))
  (unload-cell name)
  (def found (discover))
  (def c (find |(= name ($ :name)) found))
  (unless c (error (string "no cell folder named " name)))
  (def rec (load-cell c))
  (each d standing
    (when-let [dc (find |(= d ($ :name)) found)]
      (when (dc :manifest) (load-cell dc))))
  rec)

# ------------------------------------------------------------- reporting

(defn report
  "One line per cell: its name, kind, version and state."
  []
  (def lines @[])
  (each [name rec] (sort-by first (pairs (state :cells)))
    (def m (or (rec :manifest) {}))
    (array/push lines (string name " " (or (m :version) "?") " " (or (rec :kind) "?") " "
                              (string/ascii-upper (string (rec :status)))
                              (if (rec :error) (string ": " (util/first-line (rec :error))) ""))))
  (string/join lines "\n"))

(defn restart-cells
  "Stop the started cells newest-first, re-read the config, start them again."
  [&opt name]
  (config/invalidate)
  (def names (if name [name] (seq [[n r] :pairs (state :cells) :when (= :loaded (r :status))] n)))
  (if name
    (reload-cell name)
    (let [[order _] (load-order (filter |($ :manifest) (discover)))
          ranked (map |($ :name) order)
          names (sort-by |(or (index-of $ ranked) 1e6) names)]
      (each n (reverse names) (unload-one n))
      (each n names (when-let [c (find |(= n ($ :name)) (discover))] (load-cell c)))))
  (report))

# -------------------------------------------------------- install, remove

(defn- install-files [name files]
  (def d (util/path-join (paths/cells-dir) name))
  (when (util/exists? d) (error (string "a cell named " name " is already installed")))
  (eachp [rel text] files
    (def p (util/path-join d rel))
    (util/mkdirp (util/dirname p))
    (spit p text))
  (when (git/available?) (git/commit-all d (string "install " name)))
  d)

(defn- shipped-requirements
  "The shipped cells NAME's shipped manifest requires that are not installed."
  [name]
  (def m (try (parse (get-in shipped [name "cell.jdn"] "{}")) ([_] {})))
  (seq [dep :keys (or (get m :requires) {})
        :when (and (shipped dep) (not (util/dir? (util/path-join (paths/cells-dir) dep))))]
    dep))

(defn install
  "Install a cell: a shipped NAME, a local folder, or a git URL (#REF pins a
  commit). Loads it live. Returns its record."
  [source]
  (def source (string source))
  (def bare (string/replace "nodecode-" "" (string/replace "nc://" "" source)))
  # A shipped cell brings the shipped cells it stands on.
  (when (shipped bare) (each dep (shipped-requirements bare) (install dep)))
  (def dir
    (cond
      (shipped bare) (install-files bare (shipped bare))
      (util/dir? (util/resolve-path source))
      (let [src (util/resolve-path source)
            m (or (read-manifest src) (error (string source " has no cell.jdn")))
            files (tabseq [f :in (util/walk-files src)] f (string (slurp (util/path-join src f))))]
        (install-files (m :name) files))
      (or (string/has-prefix? "https://" source) (string/has-prefix? "git@" source))
      (let [[url ref] (let [i (string/find "#" source)] (if i [(string/slice source 0 i) (string/slice source (inc i))] [source nil]))
            tmp (util/path-join (paths/cells-dir) (string ".incoming-" (util/token 4)))]
        (git/ok! (util/run ["git" "clone" "-q" url tmp]) "clone")
        (when ref (git/ok! (git/git tmp "checkout" "-q" ref) "checkout"))
        (def m (or (read-manifest tmp) (do (util/rm-rf tmp) (error (string url " has no cell.jdn")))))
        (def d (util/path-join (paths/cells-dir) (m :name)))
        (when (util/exists? d) (util/rm-rf tmp) (error (string "a cell named " (m :name) " is already installed")))
        (os/rename tmp d)
        d)
      (let [guess (util/did-you-mean bare (keys shipped))]
        (error (string "no cell \"" bare "\" is shipped" (if guess (string ". Did you mean \"" guess "\"?") ""))))))
  (def c {:dir dir :name (util/basename dir) :manifest (read-manifest dir)})
  (def [order refused] (load-order (filter |($ :manifest) (discover))))
  (if-let [r (find |(= (c :name) ($ :name)) refused)]
    (do (put-in state [:cells (c :name)] @{:name (c :name) :dir dir :status :refused :error (r :reason)})
      (get-in state [:cells (c :name)]))
    (let [rec (load-cell c)]
      (when (organism/state :store)
        (organism/publish @{"type" "organism.cells" "text" (report)}))
      rec)))

(defn remove-cell
  "Unload NAME and move its folder to cells/.trash (a rollback can bring it back)."
  [name]
  (def d (util/path-join (paths/cells-dir) name))
  (unless (util/dir? d) (error (string "no cell named " name " is installed")))
  (unload-cell name)
  (put-in state [:cells name] nil)
  (def trash (util/path-join (paths/cells-dir) ".trash"))
  (util/mkdirp trash)
  (def dest (util/path-join trash (string name "-" (util/now-ms))))
  (os/rename d dest)
  dest)

# ------------------------------------------------------- sharing code

(defn- loading-env [what]
  (or (dyn :nc/cell-env) (error (string what " runs while a cell loads"))))

(defn use-organ
  "Bind the organism's module NAME (one of `organs`) into the loading cell,
  privately, under NAME/ (or PREFIX)."
  [name &opt prefix]
  (def m (or (organs (string name)) (error (string "no organ " name "; one of " (string/join (sort (keys organs)) ", ")))))
  (merge-module (loading-env "use-organ") m (string (or prefix name) "/") false)
  name)

(defn use-cell
  "Bind the public definitions of the loaded cell NAME into the loading
  cell, which must require it in its manifest."
  [name &opt prefix]
  (def name (string name))
  (def own (dyn :nc/cell))
  (unless (get-in own [:manifest :requires name])
    (error (string (own :name) " uses " name " without requiring it in cell.jdn")))
  (def env (get-in state [:cells name :env]))
  (unless env (error (string name " is not loaded")))
  (merge-module (loading-env "use-cell") env (or prefix "") false)
  name)

# ------------------------------------------------- the control surface

(defn- cells-rows []
  (def installed (tabseq [c :in (discover)] (c :name) c))
  (seq [name :in (sort (distinct [;(keys shipped) ;(keys installed)]))]
    (def rec (get-in state [:cells name]))
    (def m (or (get-in installed [name :manifest])
               (try (parse (get-in shipped [name "cell.jdn"] "{}")) ([_] {}))))
    @{"name" name "installed" (truthy? (installed name)) "shipped" (truthy? (shipped name))
      "on" (and rec (= :loaded (rec :status)))
      "state" (if rec (string (rec :status)) (if (installed name) "unloaded" "absent"))
      "version" (get m :version) "description" (get m :description)}))

(defn api
  "Answer one call on the control surface: METHOD (get/post), TARGET a path
  with an optional ?query, BODY a decoded JSON object or nil. GET
  /api/gateway/cells lists the cells, shipped and installed; POST it with
  {name on} installs and loads (on) or removes one. Any other path is a
  cell's :route, called with the query (a table) and BODY. Answers a JSON
  value; a refusal raises."
  [method target &opt body]
  (def method (string/ascii-upper (string method)))
  (def q (string/find "?" target))
  (def path (if q (string/slice target 0 q) target))
  (def query (tabseq [part :in (if q (string/split "&" (string/slice target (inc q))) [])
                      :when (not (empty? part))
                      :let [i (string/find "=" part)]]
               (if i (string/slice part 0 i) part) (if i (string/slice part (inc i)) "")))
  (cond
    (and (= path "/api/gateway/cells") (= method "GET")) @{"cells" (cells-rows)}
    (and (= path "/api/gateway/cells") (= method "POST"))
    (let [name (string (or (get body "name") (error "cells: a name is required")))
          rec (get-in state [:cells name])]
      (if (get body "on")
        (cond
          (and rec (= :loaded (rec :status))) @{"text" (string name " is on")}
          (util/dir? (util/path-join (paths/cells-dir) name))
          (let [r (reload-cell name)] @{"text" (string name " " (r :status) (if (r :error) (string ": " (r :error)) ""))})
          (let [r (install name)] @{"text" (string name " " (r :status) (if (r :error) (string ": " (r :error)) ""))}))
        @{"text" (string "moved to " (remove-cell name))}))
    (if-let [r (get-in state [:routes (string method " " path)])]
      ((r :fn) query body)
      (error (string "no route " method " " path)))))

(defn run-command
  "Run the slash command NAME that a cell declared."
  [name args session-id]
  (def c (get-in state [:commands name]))
  (unless c (error (string "no command /" name)))
  ((c :fn) args session-id))

(evolve/expose 'define-cell* define-cell "Declare what a cell adds; NAME evaluated.")
(evolve/expose-macro 'define-cell
                     (fn [name & clauses] ~(define-cell* ,(string name) ,;clauses))
                     "(define-cell name :hook [...] :tool [...] ...): declare what a cell adds.")
(evolve/expose 'cells report "Every cell folder and its state.")
(evolve/expose 'restart-cells restart-cells "Restart cells from the config as it is now.")
(evolve/expose 'reload-cell reload-cell "Hot-reload one cell from its folder.")
(evolve/expose 'install-cell install "Install a cell and load it live.")
(evolve/expose 'use-organ use-organ "Bind one of the organism's modules into the loading cell.")
(evolve/expose 'use-cell use-cell "Bind a required cell's definitions into the loading cell.")
(evolve/expose 'remove-cell remove-cell "Unload a cell and move it to the trash.")
(evolve/expose 'register-provider provider/register-provider "Add a model provider.")

# The cell machinery itself is an organ too: a cell that answers commands
# for others (a channel's room) runs them through cells/run-command.
(put organs "cells" (curenv))
