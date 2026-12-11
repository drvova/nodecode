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
(import ./textrules)
(import ./questions)
(import ./http)

(def state @{:cells @{} :commands @{} :help @{}})   # name -> record ; slash command -> {:fn :description :cell} ; help key -> {:line :primer :cell}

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
    :help [key line primer]   (help key) answers PRIMER while the cell runs;
                              every request's harness carries LINE
    :verb [name f doc]        NAME (a symbol such as board/join) calls F in
                              eval while the cell runs (upstream's verbs in a
                              cell's package)"
  [name & clauses]
  (def rec (or (dyn :nc/cell) (error "define-cell runs while a cell loads")))
  (def decl @{:name name :hooks @[] :tools @[] :providers @[] :commands @[] :helps @[] :verbs @[] :start nil :section nil})
  (var i 0)
  (while (< i (length clauses))
    (def k (clauses i))
    (def v (clauses (inc i)))
    (case k
      :hook (array/push (decl :hooks) v)
      :tool (array/push (decl :tools) v)
      :provider (array/push (decl :providers) v)
      :command (array/push (decl :commands) v)
      :start (put decl :start v)
      :section (put decl :section v)
      :help (array/push (decl :helps) v)
      :verb (array/push (decl :verbs) v)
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
  # A present section is enabled; "enabled": false in it vetoes the cell.
  (when (and decl (= false (get (section-of rec) "enabled")))
    (put rec :vetoed true)
    (break))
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
    # (help :key) answers the primer while the cell runs, and every
    # request's harness carries the one line, as upstream's :help clause.
    (each [k line primer] (decl :helps)
      (def hk (string "cell-help:" k))
      (put-in state [:help k] {:line line :primer primer :cell (rec :name)})
      (registry/add-hook! 'help hk (fn [next &opt what] (if (= what k) primer (next what))))
      (registry/add-hook! 'compose-system hk
                          (fn [next session &opt extra]
                            (next session (string (or extra "") "\n(help " k "): " line))))
      (array/push undo (fn []
                         (put-in state [:help k] nil)
                         (try (registry/remove-hook! 'help hk) ([_] nil))
                         (try (registry/remove-hook! 'compose-system hk) ([_] nil)))))
    # A verb is bound in the eval environment while the cell runs; stop puts
    # back whatever the name meant before.
    (each [n f text] (decl :verbs)
      (def sym (symbol n))
      (def env (evolve/env))
      (def before (in env sym))
      (put env sym @{:value f :doc text :nc/verb (rec :name)})
      (array/push undo (fn [] (put env sym before))))
    (each [n f desc] (decl :commands)
      (put-in state [:commands (string n)] {:fn f :description desc :cell (rec :name)})
      (array/push undo (fn [] (put-in state [:commands (string n)] nil))))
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
    (let [entry (util/path-join (c :dir) (m :entry))]
      (if (not (util/file? entry))
        (put rec :status :library)
        (let [cenv (table/setproto @{:nc/cell-name name} (evolve/env))
              [ok err] (try
                         (do
                           (registry/transact
                             (fn []
                               (with-dyns [:nc/cell rec :nc/ctx @{:no-keep true :session-id (string "cell:" name)}]
                                 (each f (evolve/read-cell (slurp entry))
                                   (def form (f :form))
                                   (def compiled (compile form cenv entry))
                                   (if (function? compiled) (compiled)
                                     (error (string (compiled :error) " (line " (compiled :line) ")")))))
                               (put rec :env cenv)
                               (apply-decl! rec)))
                           [true nil])
                         ([e] [false e]))]
          (if ok (put rec :status (if (rec :vetoed) :disabled :loaded))
            (do (unapply! rec)
              (put rec :status :failed)
              (put rec :error (string err))))))))
  rec)

(defn unload-cell
  "Stop a loaded cell and take back everything its declaration added."
  [name]
  (def rec (get-in state [:cells name]))
  (when rec
    (unapply! rec)
    (put rec :status :unloaded)
    (put rec :env nil))
  rec)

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
  "Hot-reload NAME from its folder: unload it, then load it again."
  [name]
  (unload-cell name)
  (def c (find |(= name ($ :name)) (discover)))
  (unless c (error (string "no cell folder named " name)))
  (load-cell c))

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
  (each n (reverse (sort names)) (unload-cell n))
  (each n (sort names) (reload-cell n))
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

(defn install
  "Install a cell: a shipped NAME, a local folder, or a git URL (#REF pins a
  commit). Loads it live. Returns its record."
  [source]
  (def source (string source))
  (def bare (string/replace "nodecode-" "" (string/replace "nc://" "" source)))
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

# A command typed alone answers its text and a dialog: a row for each thing
# it does (upstream's list-dialog, run-row and ask-row).  The line-mode
# clients draw no dialog, so its rows are written under the text, each with
# the line it runs.

(defn run-row
  "A dialog row that runs LINE: {:label :line :detail}."
  [title line &named detail mark]
  {:kind :run :label title :line line :detail detail :mark mark})

(defn ask-row
  "A dialog row that asks for WHAT (its PLACEHOLDER) and runs LINE with it."
  [title what line &named placeholder verb detail]
  {:kind :ask :label title :what what :line line :placeholder placeholder :detail detail})

(defn list-dialog
  "A dialog: TITLE, SUMMARY, ROWS."
  [&named title summary rows]
  {:dialog true :title title :summary summary :rows (or rows [])})

(defn dialog-text
  "DIALOG's rows as lines: each row's label, the line it runs, its detail."
  [dialog]
  (string/join
    (seq [r :in (dialog :rows)]
      (string "  " (if (r :mark) (string (r :mark) " ") "") (r :label) ": " (r :line)
              (if (= :ask (r :kind)) (string " <" (or (r :placeholder) (r :what)) ">") "")
              (if (r :detail) (string "  -- " (r :detail)) "")))
    "\n"))

(defn run-command
  "Run the slash command NAME that a cell declared. A command answering
  [text dialog] answers its text with the dialog's rows under it."
  [name args session-id]
  (def c (get-in state [:commands name]))
  (unless c (error (string "no command /" name)))
  (def v ((c :fn) args session-id))
  (if (and (indexed? v) (= 2 (length v)) (dictionary? (v 1)) ((v 1) :dialog))
    (let [rows (dialog-text (v 1))]
      (if (empty? rows) (string (v 0)) (string (v 0) "\n" rows)))
    v))

(evolve/expose 'run-row run-row "(run-row label line :detail text): a dialog row that runs LINE.")
(evolve/expose 'ask-row ask-row "(ask-row label what line :placeholder text): a dialog row that asks, then runs LINE.")
(evolve/expose 'list-dialog list-dialog "(list-dialog :title :summary :rows [...]): what a command typed alone answers beside its text.")

(evolve/expose 'define-cell* define-cell "Declare what a cell adds; NAME evaluated.")
(evolve/expose-macro 'define-cell
                     (fn [name & clauses] ~(define-cell* ,(string name) ,;clauses))
                     "(define-cell name :hook [...] :tool [...] ...): declare what a cell adds.")
(evolve/expose 'cells report "Every cell folder and its state.")
(evolve/expose 'restart-cells restart-cells "Restart cells from the config as it is now.")
(evolve/expose 'reload-cell reload-cell "Hot-reload one cell from its folder.")
(evolve/expose 'install-cell install "Install a cell and load it live.")
(evolve/expose 'remove-cell remove-cell "Unload a cell and move it to the trash.")
(evolve/expose 'register-provider provider/register-provider "Add a model provider.")

# ------------------------------------------- the organism, as cells reach it
# A cell runs with the organism's authority, in an environment whose parent
# is the eval environment.  These are the organism's parts a cell's own
# bookkeeping needs -- the log, a session's turns, its state -- named as
# upstream's kernel names them where it can.

(defn- st [] (organism/store))

(evolve/expose 'record-fact
               (fn [sid type payload &named turn-id command-id]
                 (store/append (st) sid type payload :turn-id turn-id :command-id command-id))
               "(record-fact sid type payload): append one fact to SID's log; => the event.")
(evolve/expose 'facts-of-type (fn [types &opt after] (store/events-of-type (st) types after))
               "(facts-of-type type-or-types &opt after): every such fact in any session, in log order.")
(evolve/expose 'session-facts (fn [sid &opt after] (store/session-events (st) sid after))
               "(session-facts sid &opt after): SID's facts in log order.")
(evolve/expose 'log-head (fn [] (store/cursor (st))) "The newest log position.")
(evolve/expose 'session-info turn/session "(session-info sid): SID's metadata (cwd, parent, kind, title), or nil.")
(evolve/expose 'session-state-get (fn [sid key] (store/state-get (st) sid key))
               "(session-state-get sid key): the value SID's state keeps under KEY.")
(evolve/expose 'session-state-put (fn [sid key value] (store/state-put (st) sid key value))
               "(session-state-put sid key value): keep VALUE under KEY in SID's state.")
(evolve/expose 'create-session
               (fn [&named id cwd parent kind fork-cursor anchor-turn-id target]
                 (turn/new-session :id id :cwd cwd :parent parent :kind kind :fork-cursor fork-cursor
                                   :anchor-turn-id anchor-turn-id :target target))
               "(create-session :id :cwd :parent :kind :fork-cursor :anchor-turn-id): make a session; => its id.")
(evolve/expose 'submit-turn
               (fn [sid text &named command-id source steer]
                 (if steer
                   (let [r (turn/steer sid steer (turn/content-of text) :command-id command-id)]
                     (if (= "accepted" (r :status)) r
                       (turn/submit sid (turn/content-of text) :command-id command-id :source source)))
                   (turn/submit sid (turn/content-of text) :command-id command-id :source source)))
               "(submit-turn sid text :command-id :source {\"kind\" \"id\"} :steer turn-id): start, queue or steer a turn.")
(evolve/expose 'running-turn-id (fn [sid] (when-let [t (turn/running-turn sid)] (t :id)))
               "(running-turn-id sid): the id of SID's running turn, or nil.")
(evolve/expose 'running-turn-command (fn [sid] (when-let [t (turn/running-turn sid)] (t :command-id)))
               "(running-turn-command sid): the command id of SID's running turn, or nil.")
(evolve/expose 'queued-turns (fn [sid] (seq [t :in (turn/queued-turns sid)] {:id (t :id) :command-id (t :command-id)}))
               "(queued-turns sid): the turns waiting behind SID's running one.")
(evolve/expose 'withdraw-turn (fn [sid id] (= "accepted" ((turn/withdraw sid id) :status)))
               "(withdraw-turn sid turn-id): take a queued turn back out of SID's queue.")
(evolve/expose 'cancel-turn (fn [sid id] (= "accepted" ((turn/cancel sid id) :status)))
               "(cancel-turn sid turn-id): stop SID's running turn.")
(evolve/expose 'turn-answer turn/final-text "(turn-answer sid turn-id): the turn's last assistant text.")
(evolve/expose 'record-exchange
               (fn [sid input answer &named command-id source]
                 (turn/record-exchange sid input answer :command-id command-id :source source))
               "(record-exchange sid input answer): one settled exchange in an idle SID; => its turn id, or nil.")
(evolve/expose 'log-key (fn [] (string/slice (util/sha256-hex (get (st) :path "")) 0 12))
               "(log-key): twelve hex digits naming the open log, so a copy never writes the live one's files.")
(evolve/expose 'home-path (fn [& parts] (paths/home ;parts)) "(home-path & parts): a path under the home.")
(evolve/expose 'snippet-forms (fn [text] (map |($ :form) (evolve/read-cell text)))
               "(snippet-forms text): the forms of an eval snippet TEXT as the eval tool reads them, open forms closed by indentation; errors on one that does not read.")
(evolve/expose 'on-fact (fn [f] (store/listen (st) f))
               "(on-fact f): call F with every fact appended from now on; => the unlisten thunk.")

(defn section-value
  "KEY of a cell's config section CFG (named SECTION in messages), checked:
  TYPE is :integer :number :string :boolean or :array; absent is FALLBACK;
  a value of the wrong type, or under MIN, or over MAX, is an error that
  refuses the cell's start, as upstream's typed section keys are."
  [cfg section key type &named fallback min max]
  (def v (get cfg key))
  (if (nil? v) fallback
    (do
      (def ok (case type
                :integer (int? v)
                :number (number? v)
                :string (string? v)
                :boolean (boolean? v)
                :array (indexed? v)
                true))
      (defn bad [why] (error (string section "." key " is " (string/format "%j" v) "; " why)))
      (unless ok (bad (string "it is " (case type :integer "a whole number" :number "a number" :string "text" :boolean "true or false" :array "a list" (string type)))))
      (when (and min (< v min)) (bad (string "at least " min)))
      (when (and max (> v max)) (bad (string "at most " max)))
      v)))

(evolve/expose 'section-value section-value
               "(section-value cfg \"section\" \"key\" :integer :fallback 4 :min 0): a checked config value for a cell's :start.")

(defn run-bounded
  "Run ARGV to its end or for at most SECONDS, in DIRECTORY, with ENV (a
  table of NAME VALUE) laid over this process's.  => @{:code N :out :err},
  :code :timeout when it ran past SECONDS and was killed (it and every
  process it started), nil when it could not start.  Upstream's
  run-bounded."
  [argv &named seconds directory env]
  (def opts @{:out :pipe :err :pipe :in :pipe})
  (when directory (put opts :cd directory))
  (when env (merge-into opts (os/environ) env))
  (def proc (try (os/spawn argv (if env :pe :p) opts) ([e] e)))
  (if (not= :core/process (type proc))
    @{:code nil :out "" :err (string proc)}
    (do
      (ev/close (proc :in))
      (def out @"")
      (def err @"")
      (var code nil)
      (def r (try
               (ev/with-deadline (or seconds 600)
                 (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all err))
                 (set code (os/proc-wait proc))
                 :done)
               ([e] :timeout)))
      (when (= r :timeout)
        (util/kill-tree proc)
        (set code :timeout))
      (try (os/proc-close proc) ([_] nil))
      @{:code code :out (string out) :err (string err)})))

(evolve/expose 'run-bounded run-bounded
               "(run-bounded argv :seconds n :directory d :env {...}): => @{:code :out :err}; :code :timeout past SECONDS.")

(evolve/expose 'http-request
               (fn [req]
                 (def r (http/request (merge {:timeout 20} req)))
                 @{:status (r :status) :headers (r :headers) :body (r :body)})
               "(http-request {:method \"POST\" :url :headers {...} :body :timeout}): => @{:status :headers :body}.")
(evolve/expose 'release-version (fn [] organism/version) "This build's version, as nodecode --version prints it.")
(evolve/expose 'release-platform
               (fn [] (string (case (os/arch) :x64 "x86_64" :x86 "i686" :aarch64 "arm64" :arm "arm" (string (os/arch)))
                              "-" (case (os/which) :macos "darwin" (string (os/which)))))
               "arch-os as a release names itself: x86_64-linux, arm64-darwin.")
(evolve/expose 'base64-encode util/base64-encode "(base64-encode bytes): BYTES as standard base64 text.")
(evolve/expose 'json-encode (fn [x &opt indent] (json/encode x indent)) "(json-encode x): X as JSON text.")
(evolve/expose 'json-decode (fn [text] (json/decode text)) "(json-decode text): JSON TEXT as Janet values (objects are tables).")
