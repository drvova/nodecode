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
# How a cell reaches the organism.  The organism's modules -- the "kit",
# `kit-modules` -- are bound in every cell environment by prefix, as an
# import binds them: json/encode, turn/submit, store/listen, http/request,
# gateway/refuse and the rest (`provide` adds a module; (use-organ "http"
# "h") binds one privately under another prefix).  A cell that others
# stand on is a library they share: (use-cell "channel-kit") binds the
# public definitions of a cell the loading one requires.  Unloading a cell
# unloads the cells that require it first; reloading it loads them again
# after; installing a shipped cell installs the shipped cells it requires.
#
# A cell's :route clauses answer on the gateway's port (gateway.janet
# dispatches them, the operator's Bearer token required unless the route
# is :public) and in process through `api`, the same control surface the
# shell's /gateway setup drives with the admin op "api".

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
(import ./http)
(import ./checkpoint)
(import ./exec)
(import ./websocket)
(import ./secrets)
(import ./tasks)
(import ./sys)
(import ./context)
(import ./textrules)
(import ./questions)
(import ./regex)
(import ./image/zlib)
(import ./settings)
(import ./signin)
(import ./protobuf)

(def state @{:cells @{} :commands @{} :routes @{} :lanes @[] :no-start false :api nil :hub-source nil})
# :cells name -> record; :commands slash command -> {:fn :description :cell};
# :routes "path" or "METHOD path" -> {:fn :public :cell :method :path}, the
# routes cells answer (`find-route`); :api the control surface's in-process
# caller, which the gateway installs (`api`).

# --------------------------------------------------------------- the kit

(def kit-modules
  "The modules a cell's code reaches by prefix, as an `import` would bind
  them (json/encode, gateway/response, ...): prefix -> the module's env.
  `provide` adds one; a module that imports this one provides itself."
  @{})

(defn provide
  "Let cells reach module ENV's public bindings as PREFIX/name."
  [prefix env]
  (put kit-modules (string prefix) env)
  (put state :kit nil)
  prefix)

(defn public-view
  "ENV's public bindings alone, the binding tables themselves: all a cell
  reaches through the kit (`kit`, `use-organ`)."
  [env]
  (tabseq [[k b] :pairs env :when (and (symbol? k) (table? b) (not (b :private)))] k b))

(defn slim-kit!
  "Hold each module the kit hands out as its public bindings alone, not its
  whole environment: a module environment also holds a binding for every
  definition it imports and every private one of its own, which would ride
  the built image and be marked by every collection for nothing a cell can
  reach.  The freeze seals the kit this way, once every module has loaded."
  []
  (eachp [prefix env] kit-modules
    (put kit-modules prefix (public-view env)))
  (put state :kit nil))

(each [prefix m] [["util" (require "./util")] ["json" (require "./json")] ["paths" (require "./paths")]
                  ["config" (require "./config")] ["organism" (require "./organism")]
                  ["registry" (require "./registry")] ["store" (require "./store")]
                  ["turn" (require "./turn")] ["provider" (require "./provider")]
                  ["http" (require "./http")] ["websocket" (require "./websocket")]
                  ["secrets" (require "./secrets")] ["tasks" (require "./tasks")]
                  ["sys" (require "./sys")] ["checkpoint" (require "./checkpoint")]
                  ["context" (require "./context")] ["evolve" (require "./evolve")]
                  ["textrules" (require "./textrules")] ["questions" (require "./questions")]
                  ["regex" (require "./regex")] ["usage" (require "./usage")]
                  ["catalog" (require "./catalog")] ["image" (require "./image/fit")]
                  ["account" (require "./account")] ["settings" (require "./settings")]
                  ["pb" (require "./protobuf")] ["verbs" (require "./verbs")]]
  (provide prefix m))

(defn kit
  "The environment every cell's own environment descends from: the eval
  environment, and the provided modules' public bindings by prefix."
  []
  (or (state :kit)
      (let [k (table/setproto @{} (evolve/env))]
        (eachp [prefix m] kit-modules
          (eachp [sym b] m
            (when (and (symbol? sym) (table? b) (not (b :private)))
              (put k (symbol prefix "/" sym) b))))
        (put state :kit k)
        k)))

(def- shipped-root
  (let [here (dyn :current-file)]
    (util/path-join (util/dirname (util/dirname (or here "nodecode/cells.janet"))) "cells")))

(defn- files-stamp
  "One digest of FILES (path -> text): equal for equal files, whatever
  order they were gathered in."
  [files]
  (util/sha256-hex (string/join (seq [f :in (sort (keys files))]
                                  (string f "\0" (length (files f)) "\0" (files f))))))

(def- shipped-stamps
  "Shipped cell name -> the `files-stamp` of its files, taken when this
  binary was built: what an install's marker is checked against."
  @{})

(defn- declared-commands
  "The slash commands the Janet files among FILES (path -> text) declare:
  the names their `:command [\"NAME\" ...]' clauses open on."
  [files]
  (def out @[])
  (eachp [path text] files
    (when (string/has-suffix? ".janet" path)
      (each at (string/find-all ":command" text)
        (when-let [[name] (peg/match '(* ":command" (any :s) "[" (any :s) `"` (<- (some (if-not (+ `"` :s) 1))) `"`) text at)]
          (array/push out name)))))
  out)

(def- shipped-commands
  "Shipped cell name -> the commands it declares, read with its files."
  @{})

# The cells this binary carries are read when it is built.  Their files --
# megabytes of code, page assets and data -- are wanted only when one is
# installed, so in the built executable each cell's files ride the image as
# one deflated pack (zlib/deflate-packed) and only its manifest is held as text: every launch
# would otherwise copy them all into memory and keep them there.  Run from
# source, nothing is packed.
(def- shipped-packs
  "Shipped cell name -> its files (path -> text), or, in the built
  executable, [size bytes]: them marshalled and deflated, SIZE the
  marshalled length."
  (let [out @{}]
    (each name (util/list-dir shipped-root)
      (def d (util/path-join shipped-root name))
      (when (util/file? (util/path-join d "cell.jdn"))
        (def files @{})
        (each f (sort (util/walk-files d)) (put files f (string (slurp (util/path-join d f)))))
        (put shipped-stamps name (files-stamp files))
        (put shipped-commands name (declared-commands files))
        (put out name (if (util/building?)
                        (let [raw (marshal files)] [(length raw) (string (zlib/deflate-packed raw))])
                        files))))
    out))

(defn shipped-files
  "Every file shipped cell NAME carries, path -> text, or nil when this
  binary ships no such cell."
  [name]
  (def pack (shipped-packs name))
  (if (tuple? pack)
    (let [[size bytes] pack] (unmarshal (zlib/inflate bytes size)))
    pack))

(def shipped
  "The cells this binary carries: name -> {\"cell.jdn\" its manifest's text}.
  `shipped-files` gives all of a cell's files."
  (tabseq [name :keys shipped-packs]
    name @{"cell.jdn" ((shipped-files name) "cell.jdn")}))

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

(defn command-cell
  "[NAME ON]: the cell of this home, or shipped with this binary, that
  declares the slash command COMMAND, and whether it is installed and
  enabled; nil when none does.  For a command no running cell answers."
  [command]
  (def installed (discover))
  (or (some (fn [c]
              (def files (tabseq [f :in (util/walk-files (c :dir)) :when (string/has-suffix? ".janet" f)]
                           f (slurp (util/path-join (c :dir) f))))
              (when (index-of command (declared-commands files)) [(c :name) (enabled? (c :name))]))
            installed)
      (some (fn [name] (when (index-of command (shipped-commands name)) [name false]))
            (sort (filter (fn [name] (not (find |(= name ($ :name)) installed))) (keys shipped-commands))))))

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

(defn command-entry
  "The catalog entry of the command NAME a cell declares: F answering it,
  DESCRIPTION, and OPTS (:trigger :reads :session :args, as define-cell
  takes them) checked here, where the cell's mistake can still be named."
  [name f desc opts &opt cell]
  (def o (table ;(or opts [])))
  (each k (keys o)
    (unless (index-of k [:trigger :reads :session :args])
      (error (string "/" name ": a command takes :trigger, :reads, :session and :args, not " k))))
  (def trigger (o :trigger))
  (unless (or (nil? trigger) (and (string? trigger) (= 1 (length trigger))))
    (error (string "/" name ": :trigger is one character, as \"$\"")))
  (def reads (or (o :reads) []))
  (unless (and (indexed? reads) (all |(= :draft $) reads))
    (error (string "/" name ": :reads takes a list of :draft, not " (string/format "%j" reads))))
  (def args (o :args))
  (unless (or (nil? args) (string? args))
    (error (string "/" name ": :args is the words it takes, as \"[on|off]\"")))
  {:fn f :description (or desc "") :cell cell :trigger trigger :reads (tuple ;reads)
   :session (not= false (o :session)) :args args})

(defn define-cell
  "Declare what this cell adds. Clauses, any number of each:
    :hook [name key (fn [next & args] ...)]
    :tool [name description schema (fn [input ctx] ...)]
    :provider [name spec]
    :command [name (fn [args session-id] ...) description & opts]  a slash
        command, run through POST /api/gateway/slash, a room, ACP. Opts:
        :trigger `$` -- the one character a shell's composer opens it on
        as the draft's first; :reads [:draft] -- it is handed the
        composer's text as a :draft keyword argument; :session false --
        it acts on no session, so a client with none open runs it as it
        is; :args \"[on|off]\" -- the words it takes, as its usage line
        shows them.  It answers TEXT, or [TEXT DIALOG] (list-dialog), or [TEXT
        DIALOG EFFECTS], each effect what the shell that ran it does:
        [:clipboard TEXT] copies TEXT, [:draft TEXT :how :set|:insert|:append]
        puts it in the composer, [:open SESSION :prompt TEXT] opens that
        session in a new tab.
    :route [METHOD? path (fn [request] ...) & opts]  a route on the control
        surface: the gateway's port and `api`. METHOD (\"GET\", \"POST\", ...)
        is optional: without it the route answers every method. A PATH
        ending in / answers every path under it. The request is {:method
        :path :query :headers :body :data}, :data the body read as JSON (nil
        when it is not); the answer a gateway response {:status :headers
        :body} or a JSON value (a 200). Over HTTP it takes the operator's
        Bearer token unless opts hold :public.
  A cell's code also reaches the kit's modules by prefix, as an import
  binds them: util/, json/, paths/, config/, organism/, registry/, store/,
  turn/, provider/, http/, websocket/, secrets/, tasks/, sys/,
  checkpoint/, context/, cells/, gateway/ (`provide` adds more).
    :start (fn [section-config] ... optional stop thunk)
    :section [\"path\" \"in\" \"config\"]   the cell's config section (default
        [\"cells\" NAME]); \"enabled\": false in it vetoes the cell
    :expose [name value docstring]  NAME (a symbol or string such as
        board/join) bound in the eval environment while the cell runs; stop
        puts back whatever the name meant before. :verb is the same clause.
    :export [name value docstring]  NAME bound in the eval environment for
        good, late-bound: a reload replaces its value under code already
        compiled against it, and while the cell is down a call answers
        \"NAME: the CELL cell is not running\".
    :help [topic summary text]  (help :TOPIC) answers TEXT (a string, or a
        thunk answering one) while the cell runs; every session's harness
        lists TOPIC with its one-line SUMMARY.
    :lane [name sigil (fn [] rows) & opts]  the composer lane NAME, opened
        by the one punctuation character SIGIL; the thunk answers its
        candidates now, each a string or [text detail]; opts :description.
        Stop takes the lane out (`register-composer-lane`)."
  [name & clauses]
  (def rec (or (dyn :nc/cell) (error "define-cell runs while a cell loads")))
  (def decl @{:name name :hooks @[] :tools @[] :providers @[] :commands @[] :exposes @[] :exports @[] :helps @[] :routes @[]
              :lanes @[] :start nil :section nil})
  (var i 0)
  (while (< i (length clauses))
    (def k (clauses i))
    (def v (clauses (inc i)))
    (case k
      :hook (array/push (decl :hooks) v)
      :tool (array/push (decl :tools) v)
      :provider (array/push (decl :providers) v)
      :command (array/push (decl :commands) v)
      :expose (array/push (decl :exposes) v)
      :verb (array/push (decl :exposes) v)
      :export (array/push (decl :exports) v)
      :help (array/push (decl :helps) v)
      :route (array/push (decl :routes) v)
      :lane (array/push (decl :lanes) v)
      :start (put decl :start v)
      :section (put decl :section v)
      (error (string "define-cell: unknown clause " k)))
    (+= i 2))
  (put rec :decl decl)
  name)

# ------------------------------------------------------------- lanes
# Beside the builtin file lane, a cell can offer a composer lane of its own
# (upstream gateway/lanes.lisp): a name, the sigil that opens it, and a
# thunk answering the candidates it offers now.  A shell reads the list at
# GET /api/gateway/lanes and a lane's rows at POST {lane}, once per typed
# token; the rows are a preview, and what a prompt means is the cell's to
# decide when it is submitted.

(def composer-lane-row-limit "The most rows one lane answers." 512)

(defn register-composer-lane
  "Offer the composer lane NAME, opened by the one-character SIGIL, whose
  ROWS thunk answers its candidates now.  OWNER takes it back
  (`unregister-composer-lanes`); a name registered again is replaced."
  [owner name sigil rows &named description]
  (unless (and (string? name) (not (empty? (util/trim name))))
    (error "a composer lane needs a non-empty name"))
  (when (= "file" (string/ascii-lower name))
    (error (string "the composer lane name " name " is the builtin file lane's")))
  (unless (and (bytes? sigil) (= 1 (length sigil))
               (let [c (sigil 0)]
                 (and (< 32 c 127) (not (<= 48 c 57)) (not (<= 65 c 90)) (not (<= 97 c 122)) (not= c (chr "/")))))
    (error (string "composer lane " name ": " (string/format "%j" sigil) " is not one punctuation character")))
  (def lane @{:name name :sigil (string sigil) :rows rows :owner owner :description (or description "")})
  (def kept (filter |(not= (string/ascii-lower ($ :name)) (string/ascii-lower name)) (state :lanes)))
  (put state :lanes (array/push kept lane))
  lane)

(defn unregister-composer-lanes "Take every lane OWNER registered out; how many went." [owner]
  (def before (length (state :lanes)))
  (put state :lanes (filter |(not= owner ($ :owner)) (state :lanes)))
  (- before (length (state :lanes))))

(defn find-composer-lane "The lane registered as NAME, else nil." [name]
  (when (string? name) (find |(= (string/ascii-lower ($ :name)) (string/ascii-lower name)) (state :lanes))))

(defn composer-lane-rows
  "NAME's rows now as [text detail], at most `composer-lane-row-limit`; a
  row that is neither a string nor a list starting with one is dropped.
  The cell's own error goes up."
  [name]
  (def lane (find-composer-lane name))
  (def out @[])
  (each row ((lane :rows))
    (when (< (length out) composer-lane-row-limit)
      (def text (cond (string? row) row (and (indexed? row) (string? (first row))) (first row)))
      (def detail (and (indexed? row) (get row 1)))
      (when (and text (not (empty? (util/trim (string text)))))
        (array/push out [(string text) (if (bytes? detail) (string detail) "")]))))
  out)

# ------------------------------------------------------------- routes

(defn- route-key [method path] (if method (string method " " path) path))

(defn- route-entry
  "A :route clause, [METHOD? PATH F & OPTS], as the entry `find-route` answers."
  [clause cell]
  (def [method path f opts]
    (if (string/has-prefix? "/" (string (get clause 0)))
      [nil (clause 0) (clause 1) (slice clause 2)]
      [(string/ascii-upper (string (clause 0))) (get clause 1) (get clause 2) (slice clause 3)]))
  (unless (and (string? path) (string/has-prefix? "/" path))
    (error (string "route: " (string/format "%j" path) " is not a path starting with /")))
  (unless (or (function? f) (cfunction? f)) (error (string "route " path ": no function")))
  {:fn f :public (truthy? (index-of :public opts)) :cell cell :method method :path path})

(defn find-route
  "The cell route answering METHOD on PATH: its exact path's, for METHOD
  before any method's (a HEAD is a GET's), else the longest directory's (a
  path ending in /) PATH lies under. Returns the entry {:fn :public :cell
  :method :path}, or nil."
  [method path]
  (def routes (state :routes))
  (def method (string/ascii-upper (string (or method "GET"))))
  (def methods (if (= method "HEAD") ["HEAD" "GET"] [method]))
  (defn at [p] (or (some |(routes (route-key $ p)) methods) (routes p)))
  (or (at path)
      (do (var best nil) (var best-length 0)
        (eachp [_ entry] routes
          (def p (entry :path))
          (when (and (string/has-suffix? "/" p) (> (length p) best-length) (string/has-prefix? p path)
                     (or (nil? (entry :method)) (index-of (entry :method) methods)))
            (set best entry) (set best-length (length p))))
        best)))

(defn request-data
  "REQ's body read as JSON, or nil when it is empty or not JSON."
  [req]
  (def body (req :body))
  (unless (or (nil? body) (empty? body))
    (try (json/decode body) ([_] nil))))

(defn api
  "Call the control surface in process, as the operator: METHOD on TARGET (a
  path with an optional ?query), BODY a JSON value or nil -- the gateway's
  own routes (GET/POST /api/gateway/cells among them) and every cell's
  :route, answered as over HTTP but without the socket. Answers the JSON
  value a 2xx carries; any other answer raises its message."
  [method target &opt body]
  (def f (or (state :api) (error "the control surface is the gateway's; import nodecode/gateway")))
  (f method target body))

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
  (put rec :vetoed nil)
  # Its verbs are its code's, as upstream's are package functions: bound
  # whenever the cell loads, a vetoed one included.
  (when decl
    (each [n v docstring] (decl :exposes)
      (def sym (symbol n))
      (def before (get (evolve/env) sym))
      (put (evolve/env) sym @{:value v :doc docstring :nc/cell (rec :name)})
      (array/push undo (fn [] (put (evolve/env) sym before))))
    # An export keeps its binding across unload and reload, so code compiled
    # against it follows a reload; while the cell is down it says so.
    (each [n v docstring] (decl :exports)
      (def sym (symbol n))
      (def b (or (get (evolve/env) sym) @{:ref @[nil]}))
      (unless (b :ref) (error (string "define-cell: " n " is already a definition")))
      (put b :doc docstring)
      (put b :nc/cell (rec :name))
      (put (b :ref) 0 v)
      (put (evolve/env) sym b)
      (array/push undo (fn [] (put (b :ref) 0 (fn [&] (error (string n ": the " (rec :name) " cell is not running"))))))))
  # A present section is enabled; "enabled": false in it vetoes the cell:
  # nothing more is installed, nothing starts.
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
    (each [topic summary text] (decl :helps)
      (def topic (keyword topic))
      (organism/set-help-topic topic summary text)
      (array/push undo (fn [] (organism/set-help-topic topic nil))))
    (each [n f desc & opts] (decl :commands)
      (put-in state [:commands (string n)] (command-entry n f desc opts (rec :name)))
      (array/push undo (fn [] (put-in state [:commands (string n)] nil))))
    (each [n sigil rows & opts] (or (decl :lanes) [])
      (register-composer-lane (rec :name) n sigil rows ;opts)
      (array/push undo (fn [] (unregister-composer-lanes (rec :name)))))
    (each clause (decl :routes)
      (def entry (route-entry clause (rec :name)))
      (def key (route-key (entry :method) (entry :path)))
      (put-in state [:routes key] entry)
      (array/push undo (fn [] (when (= entry (get-in state [:routes key])) (put-in state [:routes key] nil)))))
    # A process that only loads the folder to answer or freeze it (a trial,
    # a warm image's dump) starts no cell: as upstream, peripherals start
    # where an organism serves, and a thaw starts them by their :start.
    (when-let [start (unless (state :no-start) (decl :start))]
      (def stop (start (section-of rec)))
      (when (function? stop) (array/push undo stop)))))

(defn- unapply! [rec]
  (each u (reverse (or (rec :undo) [])) (try (u) ([e] (eprint "cell " (rec :name) " stop: " e))))
  # The status rows its start set go with it, whatever its stop cleared.
  (organism/end-cell-rows (rec :name))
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
    (let [entries (map |(util/path-join (c :dir) $) (if (indexed? (m :entry)) (m :entry) [(m :entry)]))]
      (if (not (all util/file? entries))
        (put rec :status :library)
        (let [cenv (table/setproto @{:nc/cell-name name} (kit))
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
                                       (error (string (if (> (length entries) 1) (string (util/basename entry) ": ") "")
                                                      (compiled :error) " (line " (compiled :line) ")"))))))
                               (put rec :env cenv)
                               (apply-decl! rec)))
                           [true nil])
                         ([e] [false e]))]
          (if ok (do (put rec :status (if (rec :vetoed) :disabled :loaded))
                   # Its commands entered the catalog every client holds.
                   (organism/publish @{"type" "commands_changed"}))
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
    (put rec :env nil)
    (organism/publish @{"type" "commands_changed"}))
  rec)

(defn unload-cell
  "Stop a loaded cell and take back everything its declaration added; the
  cells that require it are unloaded first, their code holding its
  definitions."
  [name]
  (each d (reverse (dependents name)) (unload-one d))
  (unload-one name))

(defn refresh-shipped-cell-notice
  "Keep the board's notice of the shipped cells not installed yet (upstream
  cells.lisp's refresh-shipped-cell-notice): each named once per home, the
  names kept in <home>/cells-named, so a home that chose few is not told on
  every launch; cleared once none is new. Nothing while the cells folder is
  not there."
  []
  (def root (paths/cells-dir))
  (when (util/dir? root)
    (def named-path (paths/home "cells-named"))
    (def named (filter |(not (empty? $)) (map util/trim (string/split "\n" (or (util/slurp-or named-path) "")))))
    (def missing (seq [n :in (sort (keys shipped))
                       :when (and (not (util/exists? (util/path-join root n))) (not (index-of n named)))]
                   n))
    (unless (empty? missing)
      (try (util/write-atomic named-path (string (string/join [;named ;missing] "\n") "\n")) ([_] nil)))
    (organism/note-standing
      "nodecode-shipped-cells"
      (unless (empty? missing)
        (string (length missing) " cell" (if (= 1 (length missing)) "" "s") " not installed yet: "
                (string/join missing ", ") " · /cells turns any of them on"))
      :info)))

# A shipped cell is copied into the home when it is installed, so a newer
# binary would go on loading the copy an older one made.  The copy carries a
# marker, .shipped, holding the stamp of the shipped files it was copied
# from (upstream cells.lisp's +installed-marker+), and every boot puts this
# binary's files in place of a copy whose stamp is another's.

(def- installed-marker "The file a copied install of a shipped cell carries." ".shipped")

(defn- folder-stamp
  "The `files-stamp` of the files in folder DIR, dot entries left out (the
  marker, .git)."
  [dir]
  (files-stamp (tabseq [f :in (util/walk-files dir)] f (string (slurp (util/path-join dir f))))))

(defn- write-files
  "Write FILES (path -> text) under folder DIR."
  [dir files]
  (eachp [rel text] files
    (def p (util/path-join dir rel))
    (util/mkdirp (util/dirname p))
    (spit p text)))

(defn- copy-shipped
  "Put shipped cell NAME's files in folder DIR, everything there before but
  .git taken out, then the marker with this binary's stamp. The marker says
  partial while the copy runs, so a copy cut short is made again at the
  next boot."
  [name dir]
  (def marker (util/path-join dir installed-marker))
  (util/mkdirp dir)
  (spit marker "partial\n")
  (each e (util/list-dir dir)
    (unless (index-of e [".git" installed-marker]) (util/rm-rf (util/path-join dir e))))
  (write-files dir (shipped-files name))
  (spit marker (string (shipped-stamps name) "\n")))

(defn- installer-copy?
  "Whether DIR, shipped cell NAME's folder with no marker (installed before
  markers were written), is still the installer's copy: its one commit
  `install NAME` and nothing changed since."
  [name dir]
  (and (git/available?) (git/repo? dir)
       (deep= @[(string "install " name)]
              (map |(string/slice $ (inc (or (string/find " " $) -1))) (git/log-lines dir 2)))
       (util/blank? ((git/git dir "status" "--porcelain") :out))))

(defn refresh-installed-cells
  "Put this binary's files in place of every installed copy of a shipped
  cell that another binary made, before the cells load. A copy edited here
  is never written over: the board says a newer one ships. Each folder is
  its own error boundary. => {:refreshed names :kept names :failed {name why}}."
  []
  (def out @{:refreshed @[] :kept @[] :failed @{}})
  (def root (paths/cells-dir))
  (each name (sort (keys shipped-stamps))
    (def dir (util/path-join root name))
    (when (util/dir? dir)
      (try
        (let [want (shipped-stamps name)
              had (when-let [t (util/slurp-or (util/path-join dir installed-marker))] (util/trim t))]
          (cond
            (= had want) nil
            (if had
              (or (= had "partial") (= had (folder-stamp dir)))
              (installer-copy? name dir))
            (do (copy-shipped name dir)
              (when (git/available?) (git/commit-all dir (string "refresh " name)))
              (array/push (out :refreshed) name))
            (not= want (folder-stamp dir)) (array/push (out :kept) name)))
        ([e] (put (out :failed) name (string e))))))
  (def kept (out :kept))
  (organism/note-standing
    "nodecode-kept-cells"
    (unless (empty? kept)
      (def one (= 1 (length kept)))
      (string "A newer " (string/join kept ", ") (if one " ships" " ship") " with this build, but "
              (if one "its folder has" "their folders have") " changes of your own, so "
              (if one "it was" "they were") " left as "
              (if one "it is" "they are") " · to take the new copy: nodecode remove "
              (if one (kept 0) "NAME") ", then nodecode add " (if one (kept 0) "NAME")
              " (the old folder goes to cells/.trash)"))
    :info)
  out)

(defn- note-config
  "Tell the operator what the shared config has to say, and in every shell
  WHY it no longer reads, when it stopped while this organism runs; nil
  once it reads again."
  [&opt why]
  (organism/notice (if why (string why " · using the settings from before") (config/start-notice))
                   :level (if why :error :warning) :key "shared config" :answer (truthy? why)))

(defn load-all
  "Load every enabled cell in dependency order (layers and knowledge are data
  here; the layer loads after, from evolve/boot-layer). Copies of shipped
  cells another binary made are refreshed first."
  []
  (note-config)
  (set config/on-problem note-config)
  (try (refresh-installed-cells) ([_] nil))
  (def found (discover))
  (each c found
    (when (c :error) (put-in state [:cells (c :name)] @{:name (c :name) :dir (c :dir) :status :failed :error (c :error)})))
  (def [order refused] (load-order (filter |($ :manifest) found)))
  (each r refused
    (put-in state [:cells (r :name)] @{:name (r :name) :status :refused :error (r :reason)}))
  (each c order (load-cell c))
  (refresh-shipped-cell-notice)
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

# What the settings sheet and the cells switch ask of a cell (api.janet
# answers both over the gateway; they stand here, eager, because a cell
# hooks the one -- the web cell, at boot -- and the sheet reads the other
# before the gateway has been asked anything).

(registry/defl cell-off-refusal
  "Why the cell NAME cannot be turned off from here, or nil: the cells that
  require it. A cell that must stay for a reason of its own hooks this (the
  web cell does, for the page it serves)."
  [name]
  (def needers (seq [[n rec] :pairs (state :cells)
                     :when (and (= :loaded (rec :status))
                                (get-in rec [:manifest :requires name]))]
                 n))
  (unless (empty? needers)
    (string (string/join (sort needers) ", ") (if (= 1 (length needers)) " needs" " need")
            " it: turn " (if (= 1 (length needers)) "that" "those") " off first")))

(set settings/cell-refusal
     (fn [name]
       (when-let [rec (get-in state [:cells name])]
         (when (index-of (rec :status) [:failed :refused]) (string (rec :error))))))

(defn quiesce!
  "Stop every loaded cell and take back what its declaration added, newest
  first, keeping its record (env, declaration) whole: what a snapshot does
  before it freezes the organism, as upstream stops every thread before it
  saves its heap. Returns the names stopped, for `revive!`."
  []
  (def names (sort (seq [[n r] :pairs (state :cells) :when (= :loaded (r :status))] n)))
  (each n (reverse names) (unapply! (get-in state [:cells n])))
  names)

(defn revive!
  "Make NAMES' declarations live again from their records -- hooks, tools,
  providers, commands, and each :start run again -- as every boot does. A
  cell whose declaration fails is marked :failed, as a failed load is."
  [names]
  (each n names
    (when-let [rec (get-in state [:cells n])]
      (def [ok err] (try (do (registry/transact (fn [] (apply-decl! rec))) [true nil])
                      ([e] [false e])))
      (if ok (put rec :status (if (rec :vetoed) :disabled :loaded))
        (do (unapply! rec) (put rec :status :failed) (put rec :error (string err))))))
  names)

(defn restart-cells
  "Stop the started cells newest-first, re-read the config, start them again."
  [&opt name]
  (config/invalidate)
  (def names (if name [name] (seq [[n r] :pairs (state :cells) :when (= :loaded (r :status))] n)))
  (if name
    (reload-cell name)
    (let [[order _] (load-order (filter |($ :manifest) (discover)))
          ranked (map |($ :name) order)
          names (sort-by |(or (index-of $ ranked) 1e6) (sort names))
          found (discover)]
      (each n (reverse names) (unload-one n))
      (each n names (when-let [c (find |(= n ($ :name)) found)] (load-cell c)))))
  (report))

# -------------------------------------------------------- install, remove

(defn- install-files
  "Write FILES (path -> text) as the new cell folder NAME, or, with no
  FILES, shipped cell NAME's (marked as the installer's copy, which a later
  binary refreshes): => the folder."
  [name &opt files]
  (def d (util/path-join (paths/cells-dir) name))
  (when (util/exists? d) (error (string "a cell named " name " is already installed")))
  (if files (write-files d files) (copy-shipped name d))
  (when (git/available?) (git/commit-all d (string "install " name)))
  d)

(defn- install-folder
  "Install the local folder SOURCE, its manifest's name: => the new folder."
  [source]
  (def src (util/resolve-path source))
  (def m (or (read-manifest src) (error (string source " has no cell.jdn"))))
  (install-files (m :name) (tabseq [f :in (util/walk-files src)] f (string (slurp (util/path-join src f))))))

(defn- shipped-requirements
  "The shipped cells NAME's shipped manifest requires that are not installed."
  [name]
  (def m (try (parse (get-in shipped [name "cell.jdn"] "{}")) ([_] {})))
  (seq [dep :keys (or (get m :requires) {})
        :when (and (shipped dep) (not (util/dir? (util/path-join (paths/cells-dir) dep))))]
    dep))

(defn install
  "Install a cell: a shipped NAME, a local folder, or a git URL (#REF pins a
  commit). Loads it live. Returns its record. A shipped cell brings the
  shipped cells it requires."
  [source]
  (def source (string source))
  (def bare (string/replace "nodecode-" "" (string/replace "nc://" "" source)))
  (when (shipped bare) (each dep (shipped-requirements bare) (install dep)))
  (def dir
    (cond
      (shipped bare) (install-files bare)
      (util/dir? (util/resolve-path source)) (install-folder source)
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
      # Neither shipped nor a folder nor a URL: the hub's entry by that name
      # (hub.janet), its .hub marker kept beside the install.
      (if-let [[src staging] (when-let [f (state :hub-source)] (f bare))]
        (defer (util/rm-rf staging)
          (def d (install-folder src))
          (spit (util/path-join d ".hub") (slurp (util/path-join src ".hub")))
          d)
        (let [guess (util/did-you-mean bare (keys shipped))]
          (error (string "no cell \"" bare "\" is shipped" (if (state :hub-source) " or on the hub" "")
                         (if guess (string ". Did you mean \"" guess "\"?") "")))))))
  (def c {:dir dir :name (util/basename dir) :manifest (read-manifest dir)})
  (def [order refused] (load-order (filter |($ :manifest) (discover))))
  (if-let [r (find |(= (c :name) ($ :name)) refused)]
    (do (put-in state [:cells (c :name)] @{:name (c :name) :dir dir :status :refused :error (r :reason)})
      (get-in state [:cells (c :name)]))
    (let [rec (load-cell c)]
      (refresh-shipped-cell-notice)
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
  (refresh-shipped-cell-notice)
  dest)

# ------------------------------------------------------- sharing code

(defn- loading-env [what]
  (or (dyn :nc/cell-env) (error (string what " runs while a cell loads"))))

(defn use-organ
  "Bind the kit's module NAME (one of `kit-modules`) into the loading cell,
  privately, under NAME/ (or PREFIX/): what a cell environment already
  sees by prefix, named as the cell wants it."
  [name &opt prefix]
  (def m (or (kit-modules (string name))
             (error (string "no organ " name "; one of " (string/join (sort (keys kit-modules)) ", ")))))
  (merge-module (loading-env "use-organ") m (string (or prefix name) "/") false)
  name)

(defn use-cell
  "Bind the public definitions of the loaded cell NAME into the loading
  cell, which must require it in its manifest, unprefixed (or under
  PREFIX)."
  [name &opt prefix]
  (def name (string name))
  (def own (dyn :nc/cell))
  (unless (get-in own [:manifest :requires name])
    (error (string (own :name) " uses " name " without requiring it in cell.jdn")))
  (def env (get-in state [:cells name :env]))
  (unless env (error (string name " is not loaded")))
  (merge-module (loading-env "use-cell") env (or prefix "") false)
  name)
# A command typed alone answers its text and a dialog: a row for each thing
# it does (upstream's list-dialog, run-row and ask-row, gateway.lisp and
# tui/commands/bare.lisp).  A surface that draws a panel -- the web page, a
# shell -- reads the dialog as JSON (`dialog-json`); a line-mode client
# draws none, so its rows are written under the text, each with the line
# it runs.

(defn run-row
  "A dialog row whose Enter runs LINE: {:label :line :detail ...}; KVS are
  the rest of a row's vocabulary -- :mark :mark-tone :key :verb :suffix."
  [title line &named detail mark mark-tone key verb suffix]
  {:kind :run :label title :line line :detail detail :mark mark :mark-tone mark-tone
   :key key :verb verb :suffix suffix})

(defn ask-row
  "A dialog row that asks for WHAT (its PLACEHOLDER) and runs LINE with it:
  VERB the word Enter does there."
  [title what line &named placeholder verb detail mark key]
  {:kind :ask :label title :what what :line line :placeholder placeholder :detail detail
   :verb verb :mark mark :key key})

(defn list-dialog
  "A dialog: TITLE, SUMMARY, ROWS, and the rest of upstream's LIST-DIALOG
  -- CONTEXT the muted label beside the title, TABS ({:label :count
  :value} each, a row's :key the tab it shows under), SEARCHABLE and its
  SEARCH-PLACEHOLDER, EMPTY-LABEL, HINT, TONE, PICTURE."
  [&named title summary rows context tabs searchable search-placeholder empty-label
   no-match-label hint tone summary-tone picture]
  {:dialog true :title title :summary summary :rows (or rows []) :context context :tabs tabs
   :searchable searchable :search-placeholder search-placeholder :empty-label empty-label
   :no-match-label no-match-label :hint hint :tone tone :summary-tone summary-tone :picture picture})

(defn dialog?
  "Whether V is a dialog list-dialog made."
  [v]
  (and (dictionary? v) (truthy? (v :dialog))))

(defn- tone-name [t] (when t (string/ascii-lower (string t))))

(defn dialog-json
  "DIALOG (list-dialog's) as the JSON object an answer carries; a member
  it leaves nil is absent."
  [d]
  (def out @{"title" (or (d :title) "") "context" (or (d :context) "")
             "searchable" (truthy? (d :searchable))
             "search_placeholder" (or (d :search-placeholder) "") "empty_label" (or (d :empty-label) "")})
  (each [k j] [[:no-match-label "no_match_label"] [:hint "hint"] [:summary "summary"]]
    (when (d k) (put out j (d k))))
  (when-let [t (tone-name (d :summary-tone))] (put out "summary_tone" t))
  (when-let [t (tone-name (d :tone))] (put out "tone" t))
  (when-let [tabs (d :tabs)]
    (put out "tabs" (seq [tab :in tabs]
                      (def o @{"label" (or (tab :label) "")})
                      (when (tab :count) (put o "count" (tab :count)))
                      (when (tab :value) (put o "value" (tab :value)))
                      o)))
  (when-let [p (d :picture)]
    (def o @{"rows" (or (p :rows) @[]) "label" (or (p :label) "")})
    (when (p :palette) (put o "palette" (p :palette)))
    (when (p :beside) (put o "beside" true))
    (when (p :strip) (put o "strip" (p :strip)))
    (put out "picture" o))
  (put out "rows"
       (seq [r :in (d :rows)]
         (def o @{"key" (or (r :key) "") "label" (or (r :label) "") "detail" (or (r :detail) "")
                  "mark" (or (r :mark) "")})
         (each k [:suffix :value :verb] (when (r k) (put o (string k) (r k))))
         (case (r :kind)
           :run (put o "run" @{"enter" (r :line)})
           :ask (let [a @{"label" (or (r :what) "Text") "line" (r :line)}]
                  (when (r :placeholder) (put a "placeholder" (r :placeholder)))
                  (when (r :verb) (put a "verb" (r :verb)))
                  (put o "ask" a))
           nil)
         (when (r :run) (put o "run" (r :run)))
         (when-let [t (tone-name (r :mark-tone))] (put o "mark_tone" t))
         (when (r :heading) (put o "heading" true))
         (when-let [opts (r :options)]
           (put o "options" (seq [x :in opts]
                              (def oo @{"label" (or (x :label) "") "detail" (or (x :detail) "")
                                        "mark" (or (x :mark) "")})
                              (when (x :line) (put oo "run" @{"enter" (x :line)}))
                              oo)))
         o))
  out)

(defn dialog-text
  "DIALOG's rows as lines: each row's label, the line it runs, its detail."
  [dialog]
  (string/join
    (seq [r :in (dialog :rows)]
      (string "  " (if (r :mark) (string (r :mark) " ") "") (r :label)
              (if (r :line) (string ": " (r :line)) "")
              (if (= :ask (r :kind)) (string " <" (or (r :placeholder) (r :what)) ">") "")
              (if (r :detail) (string "  -- " (r :detail)) "")))
    "\n"))

(def effect-names
  "The effects there are, as a caller names them in POST /api/gateway/slash."
  ["clipboard" "draft" "dismiss" "open"])

(defn effects-json
  "EFFECTS, a command's third answer, as the JSON array an answer carries:
  each effect a tuple of keyword and value pairs read as an object, keys
  and keyword values lowercased, - read as _ ([:draft TEXT :how :insert] ->
  {draft: TEXT, how: insert}).  A malformed effect raises, naming it."
  [effects]
  (seq [e :in effects]
    (def kv (if (dictionary? e) (mapcat identity (pairs e)) e))
    (unless (and (indexed? kv) (even? (length kv)) (all keyword? (seq [i :range [0 (length kv) 2]] (kv i))))
      (error (string "a command's effect is keyword and value pairs, as [:clipboard TEXT]: " (string/format "%j" e))))
    (tabseq [i :range [0 (length kv) 2]
             :let [k (kv i) v (kv (inc i))]]
      (string/replace-all "-" "_" (string/ascii-lower (string k)))
      (if (keyword? v) (string/ascii-lower (string v)) v))))

(defn command-answer
  "Run the slash command NAME a cell declared with ARGS for SESSION-ID --
  DRAFT, the composer's text, handed only to a command that reads it --
  and answer {:text :dialog :effects}: TEXT what every caller shows, DIALOG
  and EFFECTS as JSON, nil when it answered none."
  [name args session-id &named draft]
  (def c (get-in state [:commands name]))
  (unless c (error (string "no command /" name)))
  (def v (if (index-of :draft (or (c :reads) []))
           ((c :fn) args session-id :draft draft)
           ((c :fn) args session-id)))
  (def [text dialog effects]
    (cond
      (and (indexed? v) (<= 2 (length v) 3) (or (dialog? (v 1)) (nil? (v 1))))
      [(v 0) (v 1) (get v 2)]
      # A room's card controls beside the words: the words alone here.
      (and (indexed? v) (= 2 (length v)) (or (indexed? (v 1)) (= :clear (v 1))))
      [(v 0) nil nil]
      [v nil nil]))
  {:text (cond (nil? text) (string "/" name " done") (string? text) text (buffer? text) (string text)
               (string/format "%j" text))
   :dialog (when dialog (dialog-json dialog))
   :effects (when (and effects (not (empty? effects))) (effects-json effects))
   :rows (when dialog (dialog-text dialog))})

(defn run-command
  "Run the slash command NAME that a cell declared. A command answering
  [text dialog] answers its text with the dialog's rows under it, for a
  caller that draws no panel."
  [name args session-id]
  (def a (command-answer name args session-id))
  (if (and (a :rows) (not (empty? (a :rows)))) (string (a :text) "\n" (a :rows)) (a :text)))

(evolve/expose 'run-row run-row "(run-row label line :detail text): a dialog row that runs LINE.")
(evolve/expose 'ask-row ask-row "(ask-row label what line :placeholder text): a dialog row that asks, then runs LINE.")
(evolve/expose 'list-dialog list-dialog "(list-dialog :title :summary :rows [...]): what a command typed alone answers beside its text.")

(evolve/expose 'define-cell* define-cell "Declare what a cell adds; NAME evaluated.")
(evolve/expose-macro 'define-cell
                     (fn [name & clauses] ~(define-cell* ,(string name) ,;clauses))
                     "(define-cell name :hook [...] :tool [...] ...): declare what a cell adds.")
(defn help-text
  "What a running cell answers for (help :TOPIC), or nil."
  [topic]
  (organism/help-topic (keyword topic)))

(evolve/expose 'cells report "Every cell folder and its state.")
(evolve/expose 'restart-cells restart-cells "Restart cells from the config as it is now.")
(evolve/expose 'reload-cell reload-cell "Hot-reload one cell from its folder.")
(evolve/expose 'install-cell install "Install a cell and load it live.")
(evolve/expose 'use-organ use-organ "Bind one of the organism's modules into the loading cell.")
(evolve/expose 'use-cell use-cell "Bind a required cell's definitions into the loading cell.")
(evolve/expose 'remove-cell remove-cell "Unload a cell and move it to the trash.")
(evolve/expose 'register-provider provider/register-provider "Add a model provider.")

# What a cell reaches the organism through: every public function of the
# modules imported above, bound in the eval environment under its qualified
# name (json/encode, turn/submit, ...).  The entries are the modules' own, so
# an evolvable one stays late-bound -- the very tables, as the kit binds
# them, not the one an import wraps each in (its prototype the module's).
(eachp [k entry] (curenv)
  (when (and (symbol? k) (string/find "/" k) (table? entry)
             (not (get (evolve/env) k)))
    (put (evolve/env) k (or (table/getproto entry) entry))))

# The cell machinery itself is in the kit: a cell that answers commands for
# others (a channel's room) runs them through cells/run-command.
(provide "cells" (curenv))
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
                   (let [r (turn/steer sid steer (turn/content-of text) :command-id command-id :source source)]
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
