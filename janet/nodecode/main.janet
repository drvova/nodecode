# main.janet -- the `nodecode` command line.
#
# SPDX-License-Identifier: MIT
#
# Exit codes: 0 success (and help, --version); 1 an error or a refused
# request; 2 a bad command line, or no terminal for a command that needs
# one; 130 interrupted.  A refusal goes to stderr, an answer to stdout.

(import ./util)
(import ./json)
(import ./paths)
(import ./store)
(import ./config)
(import ./registry)
(import ./evolve)
(import ./exec)
(import ./turn)
(import ./cells)
(import ./generations)
(import ./boot)
(import ./gateway)
(import ./api :as gateway-api)
(import ./observe)
(import ./profiles)
(import ./crash)
(import ./client)
(import ./organism)
(import ./tasks)
(import ./sandbox)
(import ./secrets)
(import ./home-sandbox)
(import ./rpc)
(import ./mcp)
(import ./slot)
(import ./shell)
(import ./tui/slash)
# The activity engine (the gateway's reads, the cards and the live bar)
# registers its head table (registry/defl), so it loads before the seal, as
# the slash catalog does; the rest of the TUI is packed.
(import ./activity)
(import ./term/terminal)
(import ./sys)
(import ./http)
(import ./import/route :as import-route)
(import ./freeze)
(import ./launch)
(import ./images)
(import ./account)
(import ./update)
(import ./restart)
(import ./usage)
(import ./import/takeover :as import-takeover)
(import ./lazy)
(import ./background)

# Seal the shipped organism into the snapshot dictionary now: in the built
# executable this runs at build time, so the dictionary ships in the image.
(freeze/seal-shipped!)

# The modules eager ones reach through a slot (slot.janet) -- the import
# walk, the image codecs, the ACP agent -- packed into the image now.
(def- acp (slot/declare "./acp" ['main]))
(def- jail (slot/declare "./jail" ['preflight]))
(lazy/pack-slots!)

# The full-screen TUI is a client's alone: the built image carries it packed
# (lazy.janet), unpacked when a shell opens, so no other command -- and no
# organism -- loads it.  Its slash catalog is an evolvable definition, so it
# loads eagerly above.
(def- tui (lazy/pack "./tui/app" ['run]))
(defn- tui-run [& args] ((lazy/resolve tui 'run) ;args))

(defn- http-probe []
  (def r (http/request {:url (or (os/getenv "NODECODE_PROBE_URL") "https://example.com/") :timeout 15}))
  (string "HTTP " (r :status)))

(var offer-sandbox
  "Whether the launch offers `--sandbox` and the two commands that serve
  it, `sandbox` and `secrets` (upstream's *OFFER-SANDBOX*, a build-time
  switch). Off until the jail ships: help names none of the three, and the
  parser refuses `--sandbox` and `secrets` as it does any word it does not
  hold. `sandbox` is still taken, so a home a jailed run marked on an
  earlier build can be reviewed and released. The code behind the three
  stays (jail.janet, secrets.janet, home-sandbox.janet), run by its tests."
  false)

(def commands
  ["serve" "rpc" "mcp" "resume" "add" "remove" "cells" "profile" "profiles" "gateway"
   "generations" "rollback" "sessions" "help" "version" "worker" "update" "login" "logout"
   "machine" "web" "import" "setup" "snapshot" "snapshots" "acp" "secrets" "sandbox" "doctor"
   "trial" "warm" "warm-dump"])

(defn full-screen?
  "Whether the shell is the full-screen TUI: stdin and stdout are terminals,
  /dev/tty opens, and NODECODE_LINE_SHELL is not set to 1.  Otherwise the
  line-mode shell runs (piped input, a dumb pipe, or the operator's choice)."
  []
  (and (os/isatty stdin) (os/isatty stdout)
       (not= "1" (os/getenv "NODECODE_LINE_SHELL"))
       (terminal/terminal-present?)))

(def usage
  ``Usage: nodecode [-p NAME] [COMMAND] [OPTIONS] [-- PROMPT]

Commands:
  (none)                  Open the shell on this home's organism; start it if none runs.
                          On a terminal the shell is full-screen; NODECODE_LINE_SHELL=1,
                          or no terminal, gives the line-mode shell.
  serve [--store PATH]    Run the organism with no shell.
  resume [SESSION-ID]     Open the shell on a session.
  rpc [SESSION-ID [--cursor N]] [--store PATH | --ephemeral]
                          Drive the organism from a program: JSON lines in and out.
  mcp                     Serve the organism as an MCP tool on stdio.
  acp [--store PATH | --ephemeral]
                          Run this home's organism as an agent in Zed, JetBrains or any ACP client.
  add NAME|PATH|URL [--yes]  Install a cell (live when the organism runs).
  remove NAME             Remove a cell.
  cells                   List the cells.
  sessions                List this home's sessions.
  generations             List the sealed generations.
  rollback N              Restore generation N.
  snapshot [NAME]         Take a snapshot: this home's running organism frozen whole, values and all.
  snapshots [VERB]        List this home's snapshots, and switch between them:
                          [switch NAME|fresh | restore NAME | delete NAME | rename NAME NEW]
  profile [list|use|create|delete|export|import] NAME
                          create NAME [--blank | --clone-all] [--from NAME] [--description TEXT];
                          export NAME PATH [--whole]; import PATH [--name NAME]
  setup                   Open the setup walk on the first frame.
  gateway [status|on|off|restart|logs|run|stop]
                          The organism serving this home; on keeps it running in the
                          background and at every login (a systemd user unit, a LaunchAgent).
  gateway setup [CHANNEL] Set a chat channel (telegram, slack, discord) up in the shell.
  secrets [split | list]  Keep each API key in a file of its own, out of auth.json.
  sandbox [review | release]
                          Review what a sandboxed organism wrote, or release the home.
  import [WORLD] [--source PATH] [--only KINDS] [--dry-run] [--overwrite] [--keep-running] [--yes]
                          Read another coding agent's home into this one; a preview until --yes.
  import --sources | --remove LABEL
                          The repositories an import holds skills and MCP servers from; take one back.
  web [--print]           Open this home's organism in a browser tab (the web cell).
  login [--api]           Sign in to your nodecode.ai account, to run on its API credit.
  logout                  Sign this machine out of your nodecode.ai account.
  machine link [CODE]     Link this machine to your account with a code from its Machines page.
  update [VERSION] [--check]
                          Move this home to the latest release, or to VERSION.
  doctor                  Check the build: TLS, git, the home.
  help [COMMAND]          This help.

Options:
  -p, --profile NAME      Run profile NAME.
  -c, --continue          Open the newest session begun in this folder.
  --store PATH            Run on the store at PATH.
  --ephemeral             Run on a throwaway store.
  --pristine              Run the binary alone: no cells, no layer, keeps refused.
  --sandbox               Run the organism in an OS jail; the shell stays outside.
                          Linux, with srt (npm install -g @anthropic-ai/sandbox-runtime),
                          bubblewrap and socat; <home>/sandbox.jsonc adds allowed_domains,
                          deny_read, allow_read and allow_write.
  -h, --help              Print help.
  --version               Print the version.``)

(def- withheld-usage
  "The lines of `usage` that name what `offer-sandbox` holds back."
  ["  secrets [split | list]  Keep each API key in a file of its own, out of auth.json.\n"
   "  sandbox [review | release]\n                          Review what a sandboxed organism wrote, or release the home.\n"
   "  --sandbox               Run the organism in an OS jail; the shell stays outside.\n                          Linux, with srt (npm install -g @anthropic-ai/sandbox-runtime),\n                          bubblewrap and socat; <home>/sandbox.jsonc adds allowed_domains,\n                          deny_read, allow_read and allow_write.\n"])

(defn usage-text
  "`nodecode --help`: `usage`, without what `offer-sandbox` holds back."
  []
  (if offer-sandbox
    usage
    (reduce (fn [text line] (string/replace line "" text)) usage withheld-usage)))

(defn withheld?
  "Whether WORD, a command or option, is held back while `offer-sandbox` is
  off: `--sandbox` and `secrets` (`sandbox` is still taken)."
  [word]
  (and (not offer-sandbox) (truthy? (index-of word ["--sandbox" "secrets"]))))

(def- verb-helps
  "help VERB for the verbs that take their own words (import's is the
  walk's own: `verb-help`)."
  {"update" update/help
   "login" ``nodecode login [--api]
  Sign in to your nodecode.ai account, to run on its API credit.

  Opens nodecode.ai in your browser with this machine's code in the page, and waits there for you to sign in with your nodecode.ai account and allow the machine; over ssh, open the printed page on any device. The key is saved locally and the account's meter printed. No terminal UI or session is opened. /login does the same from inside the shell; /models is for other providers.``
   "setup" ``nodecode setup
  Open the setup walk on the first frame.

  Connect a provider, pick a model and its reasoning effort. /setup does the same from inside the shell.``
   "logout" ``nodecode logout
  Sign this machine out of your nodecode.ai account.

  Takes the account's key out of this home's auth.json and forgets the machine link; the key stays on the account until you remove the machine at https://nodecode.ai/account/machines. No terminal UI or session is opened. /logout does the same from inside the shell; nodecode login signs in again.``
   "machine" ``nodecode machine link [CODE]
  Link this machine to your nodecode.ai account with a code from its Machines page.

  Bring the code from https://nodecode.ai/account/machines, or omit CODE to get one to type there. Approve the machine on the account page; its key is saved locally. No terminal UI or session is opened. nodecode login signs in with a browser instead.``
   "secrets" ``nodecode secrets split [--dry-run] | list
  Keep each API key in a file of its own, out of auth.json.

  split moves every api_keys entry of auth.json into secrets/providers.<id>.api_key, one 0600 file per key, and leaves the rest of auth.json (sign-in tokens) where it is; --dry-run says what would move. list names the files, never a value. --sandbox needs it: a key in a file of its own is a stand-in inside the jail, and the real one is put back only on its way to that provider.``
   "web" ``nodecode web [--print]
  Open this home's organism in a browser tab.

  Prints the page's link and opens it where there is a display. The operator token rides after the link's #, which a browser never sends to a server: keep the link to yourself. Needs the organism running (nodecode, or nodecode serve) and the web cell: nodecode add web. --print prints the link alone and opens nothing: the line a program reads.``
   "sandbox" ``nodecode sandbox review | release [--yes]
  Review what a sandboxed organism wrote, or release the home.

  A home that has run under --sandbox is marked: a launch that would load its folder outside the jail refuses, since the jail could have written code into the layer or cells. review lists what cells/ gained since the mark -- new folders, new commits and the files they touch; release --yes lifts the mark after you have read it.``
   "snapshot" ``nodecode snapshot [NAME]
  Take a snapshot: this home's running organism frozen whole, values and all.

  A snapshot is the running organism's state frozen as it stands -- its values, closures and definitions no file holds -- kept under ~/.nodecode/snapshots/NAME/ beside the folder, which loads, keeps and shares as before. It stops the organism's cells for a moment, keeps its state under NAME or a dated name, and runs straight on from that snapshot in place: the same process, the shells attached staying attached. A value that cannot be frozen (a socket, a running fiber, an OS handle) is named in the answer and left out. A snapshot holds whatever the organism held, its secrets among them, so it never leaves this machine: no profile export, clone or backup carries it.``
   "snapshots" ``nodecode snapshots [switch NAME|fresh | restore NAME | delete NAME | rename NAME NEW]
  List this home's snapshots, and switch between them.

  Bare, it prints the list. switch NAME has the running organism become that snapshot in place, and switch fresh takes it back to fresh from files. restore NAME has the next launch that owns the organism boot that snapshot in place of the folder, once (with one running, it exits once no turn is in flight for it); delete removes one; rename gives one a new name. A snapshot boots only on the build that took it: one from another build is refused, naming it.``})

(defn verb-help
  "help VERB's text for a verb that takes its own words, or nil."
  [verb]
  (cond
    (withheld? verb) nil
    (= verb "import") (import-route/entry 'help)
    (get verb-helps verb)))

(defn- answer-and-quit
  "Print TEXT -- on stdout for an :output answer, as a refusal on stderr
  otherwise -- then exit with CODE."
  [[text code stream]]
  (if (= stream :output)
    (do (prin text) (unless (string/has-suffix? "\n" text) (print)))
    (eprint "nodecode: " text))
  (flush) (eflush)
  (os/exit code true))

(defn- refuse [code & msg]
  (eprint "nodecode: " ;msg)
  (when (= code 2) (eprint "Run \"nodecode --help\" to see every command."))
  (os/exit code))

(defn parse-args
  "The command line as a table, or a refusal."
  [args]
  (def o @{:positional @[] :prompt nil})
  (var i 0)
  (def n (length args))
  (while (< i n)
    (def a (args i))
    (cond
      (= a "--") (do (put o :prompt (string/join (slice args (inc i)) " ")) (set i n))
      (index-of a ["-p" "--profile"])
      (do (when (o :profile) (refuse 2 "-p names a second profile, " (get args (inc i) "?") "; a launch runs one"))
        (put o :profile (or (get args (inc i)) (refuse 2 a " needs a profile name"))) (+= i 2))
      (index-of a ["-c" "--continue"]) (do (put o :continue true) (++ i))
      (= a "--store") (do (put o :store (or (get args (inc i)) (refuse 2 "--store needs a PATH"))) (+= i 2))
      (= a "--cursor")
      (do (def v (get args (inc i)))
        (put o :cursor (or (and v (scan-number v)) (refuse 2 "--cursor takes a log position, not \"" (or v "") "\"")))
        (+= i 2))
      (= a "--policy") (do (put o :policy (get args (inc i))) (+= i 2))
      (= a "--ephemeral") (do (put o :ephemeral true) (++ i))
      (= a "--pristine") (do (put o :pristine true) (++ i))
      (and (= a "--sandbox") (not (withheld? a))) (do (put o :sandbox true) (++ i))
      (= a "--yes") (do (put o :yes true) (++ i))
      (= a "--source") (do (put o :source (or (get args (inc i)) (refuse 2 "--source needs a PATH"))) (+= i 2))
      (= a "--only") (do (put o :only (or (get args (inc i)) (refuse 2 "--only needs KINDS, comma-separated"))) (+= i 2))
      (= a "--overwrite") (do (put o :overwrite true) (++ i))
      (= a "--keep-running") (do (put o :keep-running true) (++ i))
      (= a "--dry-run") (do (put o :dry-run true) (++ i))
      (= a "--sources") (do (put o :sources true) (++ i))
      (= a "--remove") (do (put o :remove (or (get args (inc i)) (refuse 2 "--remove needs a source's label"))) (+= i 2))
      (index-of a ["-h" "--help"]) (do (put o :help true) (++ i))
      (= a "--version") (do (put o :version true) (++ i))
      (string/has-prefix? "-" a) (refuse 2 "no option " a)
      # The rest of the line is the verb's own: its flags are its to read.
      (and (empty? (o :positional)) (index-of a ["secrets" "sandbox" "web" "login" "logout" "machine" "update" "profile" "profiles"]))
      (do (array/push (o :positional) a) (put o :words (slice args (inc i))) (set i n))
      (do (array/push (o :positional) a) (++ i))))
  (def pos (o :positional))
  (put o :command (when (not (empty? pos)) (pos 0)))
  (put o :rest (if (empty? pos) @[] (slice pos 1)))
  o)

(defn- store-of [o]
  (cond
    (and (o :ephemeral) (o :store)) (refuse 2 "--ephemeral chooses the store; --store PATH names one yourself")
    (o :ephemeral) (util/path-join (or (os/getenv "TMPDIR") "/tmp") (string "nodecode-ephemeral-" (os/getpid) ".jsonl"))
    (o :store) (util/resolve-path (o :store))
    (paths/store-path)))

# ------------------------------------------------------------------ serve

(defn admin [op args]
  (case op
    "install" (let [r (cells/install (get args 0))] (string (r :name) " " (r :status) (if (r :error) (string ": " (r :error)) "")))
    "remove" (string "moved to " (cells/remove-cell (get args 0)))
    "cells" (cells/report)
    "restart-cells" (cells/restart-cells (get args 0))
    "reload-cell" (let [r (cells/reload-cell (get args 0))] (string (r :name) " " (r :status)))
    "generations" (string/join (map |(string ($ "n") "  " ($ "at") "  " ($ "version") "  " ($ "reason")) (generations/all)) "\n")
    "rollback" (let [n (scan-number (string (get args 0)))]
                 (when (some |(turn/running-turn $) (keys turn/runtime))
                   (error "a turn is running; roll back when it ends"))
                 (string/format "%m" (boot/rollback! n)))
    "import" ((import-route/entry 'admin-op) args (organism/store))
    "account" (account/account-text (account/account-json :fresh true))
    "account-login" (account/login-text (account/login-start (let [m (get args 0)] (if (string? m) m "api"))))
    "account-logout" ((account/organism-logout) "logout")
    "update" (update/organism-update (let [v (get args 0)] (when (string? v) v)) (truthy? (get args 1)))
    "usage" (usage/headless-usage (string/join (filter string? args) " "))
    # The control surface (the channel kit's routes among it), as
    # /gateway setup calls it: [METHOD PATH BODY] -> the answer as JSON.
    "api" (json/encode (cells/api (get args 0) (get args 1) (get args 2)))
    (if (index-of op images/admin-ops)
      (images/admin-op op args)
      (error (string "no admin op " op)))))

(defn serve [store-path]
  (def lock (store/try-own store-path))
  (unless lock
    (print "ready: an organism already serves " store-path)
    (os/exit 0))
  (def auto-exit (= "1" (os/getenv "NODECODE_AUTO_EXIT")))
  (os/setenv "NODECODE_AUTO_EXIT" nil)
  (def done (ev/chan 1))
  (def stop (fn [] (ev/give done :stop)))
  # Known before the cells start: one may ask to keep running (organism/keep-running).
  (put organism/state :fronted auto-exit)
  (def report (boot/start store-path))
  (usage/attach store-path (organism/store))
  (observe/attach store-path (organism/store))
  (put gateway/get-routes "/api/gateway/account" (fn [q] [200 (account/account-json :fresh (= "1" (q "fresh")))]))
  (put gateway/get-routes "/api/gateway/usage" (fn [q] [200 (usage/usage-json (or (q "range") "7d"))]))
  (put gateway/get-routes "/api/gateway/models/frequent" (fn [_] [200 (usage/frequent-models-json)]))
  (put gateway/get-routes "/api/gateway/release" (fn [_] [200 (update/release-json)]))
  # The note on a release this home runs for the first time, said with the boot's.
  (def release (try (update/take-release) ([e] (tasks/log "release note: " e) nil)))
  (update/start-update-poller)
  # The port this store's gateway had last, when it is free: a client of
  # the organism before (an update's restart, a crash) finds this one there.
  (def port (gateway/start :on-stop stop :port (store/state-get (organism/store) "gateway" "port")))
  (unless (= port (store/state-get (organism/store) "gateway" "port"))
    (store/state-put (organism/store) "gateway" "port" port))
  (put gateway/state :admin admin)
  (store/publish-endpoint store-path port)
  # Under its systemd unit: ready, and the watchdog fed while the loop runs.
  (background/serving-heartbeat)
  # The background gateway is on by default: a home nodecode names comes up
  # at every login from its first boot, until the operator turns it off.
  (when (and (background/gateway-unit-path) (background/gateway-by-default?))
    (organism/keep-running "your sessions" :alone true))
  (restart/serving! store-path :auto-exit auto-exit)
  (restart/after-boot)
  # The turns the process before left running run on, now that the cells
  # are up and the gateway listens (restart.janet, turn.janet's recovery).
  (restart/pick-up release)
  # The watch over any bot an earlier import held for a foreign gateway
  # still running: it hands the bots over once that gateway stops.
  (import-takeover/start-watch :serving true)
  (tasks/log "organism " (os/getpid) " serves " store-path " on 127.0.0.1:" port
             " · cells: " (string/join (util/lines (report :cells)) "; ")
             " · layer: " (length (get-in report [:layer :loaded])) " loaded, "
             (length (get-in report [:layer :skipped])) " skipped"
             (if (report :snapshot) (string " · snapshot: " (report :snapshot)) "")
             (if (report :warm) " · warm image" ""))
  (each s (get-in report [:layer :skipped]) (tasks/log "layer skipped " (s :file) ": " (s :reason)))
  # Up: one collection now frees what the boot left behind and the TUI's
  # pack `main` released, rather than carrying both until the first turns
  # have allocated enough to start one.
  (gccollect)
  (launch/start-launch-image-keeper)
  (os/sigaction :term stop true)
  (os/sigaction :int stop true)
  (when auto-exit
    # Started by a client: live while one is attached or a turn runs.
    (tasks/spawn "auto-exit"
                 (fn []
                   (var idle 0)
                   (ev/sleep 3)
                   (forever
                     (ev/sleep 0.5)
                     # A cell asked for the work it runs to go on
                     # (organism/keep-running): no longer the shells' alone.
                     (when (organism/state :keep-running) (break))
                     (if (and (zero? (gateway/attached-count))
                              (not (some |(turn/running-turn $) (keys turn/runtime))))
                       (+= idle 0.5) (set idle 0))
                     (when (>= idle 2) (put restart/state :stop-reason "quit") (stop) (break))))))
  (ev/take done)
  (tasks/log "organism " (os/getpid) " stopping")
  (try (restart/note-stopped (restart/state :stop-reason)) ([e] (tasks/log "run stamp: " e)))
  (update/stop-update-poller)
  (usage/detach)
  (gateway/stop)
  (store/close (organism/store))
  (sys/unlock lock)
  (os/exit 0))

# ------------------------------------------------------------- commands

(defn- with-organism
  "Call F with a connection to the running organism, or nil when none runs."
  [store-path f]
  (def owner (store/read-owner store-path))
  (if (and (store/owned-elsewhere? store-path) owner (owner "port"))
    (let [conn (client/connect (owner "port"))]
      (defer ((conn :close)) (f conn)))
    (f nil)))

(defn- admin-call [conn op args]
  (def r (client/command conn {"type" "admin" "op" op "args" args}))
  (if (= "accepted" (r "status"))
    (do (print (get-in r ["response" "value"] (r "message"))) 0)
    (do (eprint "nodecode: " (r "message")) 1)))

(defn cmd-add [o]
  (def src (or (get (o :rest) 0) (refuse 2 "add needs a cell: nodecode add NAME|PATH|URL")))
  (def bare (string/replace "nodecode-" "" (string/replace "nc://" "" src)))
  (when (and (not (cells/shipped bare)) (not (o :yes)) (not (util/dir? (util/resolve-path src))))
    (if (os/isatty stdin)
      (do (prin "nodecode: " src " is code from outside this binary and runs with your authority. Install it? [y/N] ")
        (flush)
        (unless (string/has-prefix? "y" (string/ascii-lower (string (file/read stdin :line))))
          (print "nothing was installed") (os/exit 1)))
      (refuse 1 src " is code from outside this binary and there is no terminal to ask: nothing was installed; add --yes to install it")))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "install" [src])
        # No organism runs: the cell is installed now and loads at the next launch.
        (let [rec (try (cells/install src) ([e] (refuse 1 e)))]
          (print (rec :name) " installed; it loads at the next launch")
          0)))))

(defn cmd-remove [o]
  (def name (or (get (o :rest) 0) (refuse 2 "remove needs a cell name")))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "remove" [name])
        (do (print "moved to " (try (cells/remove-cell name) ([e] (refuse 1 e)))) 0)))))

(defn cmd-generations [o]
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "generations" [])
        (do (each g (generations/all) (print (g "n") "  " (g "at") "  " (g "version") "  " (g "reason"))) 0)))))

(defn cmd-rollback [o]
  (def n (or (scan-number (get (o :rest) 0 "")) (refuse 2 "rollback needs a generation number: nodecode rollback N")))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "rollback" [n])
        (let [changes (try (generations/restore! n) ([e] (refuse 1 e)))]
          (generations/seal! (string "rollback to " n))
          (each c changes (print c))
          (print "restored generation " n "; it loads at the next launch")
          0)))))

(defn cmd-snapshot [o]
  (when (> (length (o :rest)) 1) (refuse 2 "snapshot takes one NAME at most: nodecode snapshot [NAME]"))
  (def name (or (get (o :rest) 0) (images/dated-image-name)))
  (when-let [r (images/image-name-refusal name)] (refuse 2 r))
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "image-save" [name])
        (refuse 1 "no organism runs in this home to snapshot: start one (nodecode), then take it")))))

(defn cmd-snapshots [o]
  (def words (o :rest))
  (def verb (get words 0 "list"))
  (def [_ name new] words)
  (unless (case verb
            "list" (<= (length words) 1)
            "rename" (= (length words) 3)
            (= (length words) 2))
    (refuse 2 "snapshots takes switch NAME|fresh, restore NAME, delete NAME or rename NAME NEW: "
            "nodecode snapshots [switch NAME|fresh | restore NAME | delete NAME | rename NAME NEW]; bare, the list"))
  (unless (index-of verb ["list" "switch" "restore" "delete" "rename"])
    (refuse 2 "snapshots knows switch, restore, delete and rename, not \"" verb "\""))
  (defn local [f] (print (string/trimr (try (f) ([e] (refuse 1 e))))) 0)
  (with-organism (paths/store-path)
    (fn [conn]
      (case verb
        "list" (if conn (admin-call conn "images" []) (do (prin (images/saved-images-text)) 0))
        "switch" (if conn (admin-call conn "image-switch" [name])
                   (refuse 1 "no organism runs in this home to switch: nodecode snapshots restore " name
                           " has the next launch boot it"))
        "restore" (if conn (admin-call conn "image-restore" [name])
                    (local |(images/restore-image name :restart false)))
        "delete" (if conn (admin-call conn "image-delete" [name]) (local |(images/delete-saved-image name)))
        "rename" (if conn (admin-call conn "image-rename" [name new]) (local |(images/rename-saved-image name new)))))))

(defn cmd-cells [o]
  (with-organism (paths/store-path)
    (fn [conn]
      (if conn (admin-call conn "cells" [])
        (do (each c (cells/discover)
              (print (c :name) " " (if (c :error) (string "BROKEN: " (c :error)) (get-in c [:manifest :version]))))
          0)))))

(defn cmd-sessions [store-path]
  (def st (store/open store-path))
  (each s (take 50 (store/sessions st))
    (print (s :id) "  " (or (s :created-at) "") "  " (or (s "cwd") "") "  " (or (s "title") "")))
  (store/close st)
  0)

(defn cmd-gateway [o store-path]
  (def words (array/slice (o :rest) 1))
  (def verb (get (o :rest) 0 "status"))
  (def force (truthy? (index-of "--force" words)))
  (def command (background/gateway-command-name))
  (defn report [state] (print (background/gateway-report state :command command)))
  (defn act [f]
    (def [ok v] (try [true (f)] ([e] [false e])))
    (if ok v (refuse 1 "gateway " verb ": " v)))
  (defn only [& allowed]
    (when-let [w (find |(not (index-of $ allowed)) words)]
      (refuse 2 "gateway " verb " takes no " w)))
  (case verb
    "status" (do (only) (report (background/gateway-state)) 0)
    "run" (do (only) (background/await-free-store store-path) (serve store-path))
    "stop" (with-organism store-path
             (fn [conn] (if conn (do (client/command conn {"type" "shutdown"}) (print "stopping") 0)
                          (do (print "not running") 0))))
    "setup" (do (when (> (length (o :rest)) 2)
                  (refuse 2 "gateway setup takes one CHANNEL: nodecode gateway setup discord"))
              (unless (and (os/isatty stdin) (os/isatty stdout))
                (refuse 2 "nodecode gateway setup needs a terminal (no controlling tty); run it in one."))
              (shell/main store-path :setup (or (get (o :rest) 1) true)))
    "on" (do (only) (def st (act |(background/gateway-on)))
           (print "the gateway is on") (report st) 0)
    "off" (do (only "--force") (def st (act |(background/gateway-off :force force)))
            (print "the gateway is off") (report st) 0)
    "restart" (do (only "--force") (def st (act |(background/gateway-restart :force force)))
                (print "the gateway restarted") (report st) 0)
    "logs" (do (only "--follow")
             (if (index-of "--follow" words)
               (do (unless (background/gateway-unit-path) (refuse 1 "gateway logs: " (background/platform-reason)))
                 (os/execute (background/gateway-log-argv :follow true) :p))
               (do (print (act |(background/gateway-log-text))) 0)))
    (refuse 2 "gateway takes status, on, off, restart, logs, run, stop or setup [CHANNEL]")))

(defn- head-status
  "The status a HEAD of PATH on 127.0.0.1:PORT answers, or nil."
  [port path]
  (try
    (ev/with-deadline 3
      (with [s (net/connect "127.0.0.1" port)]
        (net/write s (string "HEAD " path " HTTP/1.1\r\nHost: 127.0.0.1:" port "\r\nConnection: close\r\n\r\n"))
        (def buf @"")
        (while (and (not (string/find "\r\n" buf)) (net/read s 1024 buf)))
        (when-let [[code] (peg/match ~(* "HTTP/1." 1 " " (capture (3 :d))) buf)] (scan-number code))))
    ([_] nil)))

(defn- open-target
  "Hand URL to the platform's own opener, detached, its output in the cache's
  nodecode/open-url.log. True when the opener started; nil on a POSIX
  machine with neither WAYLAND_DISPLAY nor DISPLAY (an ssh session)."
  [url]
  (def argv (case (os/which)
              :macos ["open" url]
              :windows ["rundll32" "url.dll,FileProtocolHandler" url]
              (when (some |(not (util/blank? (os/getenv $))) ["WAYLAND_DISPLAY" "DISPLAY"])
                ["xdg-open" url])))
  (when argv
    (def log (util/path-join (paths/cache-dir) "open-url.log"))
    (util/mkdirp (util/dirname log))
    (try (with [f (file/open log :ab)] (os/spawn argv :p {:out f :err f}) true)
      ([_] nil))))

(defn web-text
  "`nodecode web`: the page's link for the organism serving STORE-PATH,
  opened where there is a display. Returns [answer code stream]."
  [words store-path]
  (def owner (when (store/owned-elsewhere? store-path) (store/read-owner store-path)))
  (def port (when owner (get owner "port")))
  (def token (client/operator-token))
  (cond
    (index-of "--help" words) [(verb-help "web") 0 :output]
    (some |(not= "--print" $) words) [(string "web takes --print alone, not " (find |(not= "--print" $) words)) 2 :error]
    (nil? port)
    ["nodecode is not running for this home: start it with `nodecode' (or `nodecode serve' to keep it running), then run this again" 1 :error]
    (not= 200 (head-status port "/web/"))
    [(if (util/dir? (util/path-join (paths/cells-dir) "web"))
       "the web cell is installed, and the nodecode running for this home has not loaded it: restart it (`nodecode gateway stop', then `nodecode'), then run this again"
       "the web cell is not installed: run `nodecode add web', then run this again")
     1 :error]
    (nil? token) ["this home has no operator token" 1 :error]
    (let [link (string "http://127.0.0.1:" port "/web/#t=" token)]
      # --print: a program asked, which shows the page itself.
      (if (index-of "--print" words)
        [link 0 :output]
        [(string link "\n" (if (open-target link) "opened in your browser" "no display here: open the link in a browser on this machine")
                 "; it carries the operator token, so keep it to yourself")
         0 :output]))))

(defn cmd-profile
  "nodecode profile VERB ...: the named homes (profiles/profile-command)."
  [o]
  (def words (or (o :words) (o :rest)))
  # A switch from the command line replaces this process with the launch
  # that runs the profile, as upstream's launch performs it.
  (set profiles/switch-performer
       (fn [name _] (os/posix-exec (profiles/switch-plan name (client/self)) :p)
         (string "switched to " name)))
  (try (do (print (profiles/profile-command words)) 0)
    ([e] (if (profiles/needs-yes? e) (refuse 1 (e :needs-yes))
           (do (eprint "nodecode: " e) 1)))))

(defn cmd-import
  "nodecode import: the preview, landed on --yes or when the operator says
  so. With an organism serving this home it runs the import; with none the
  store's lock is held here for the length of it."
  [o]
  (when (o :help) (print (import-route/entry 'help)) (os/exit 0))
  # The repositories an import holds, listed or one taken back: files and
  # config alone, no store.
  (when (or (o :sources) (o :remove))
    (def settings ((import-route/entry 'settings)))
    (print (try (if (o :sources) ((import-route/entry 'sources) settings) ((import-route/entry 'remove-source) (o :remove) settings))
             ([e] (refuse 1 "import: " e))))
    (os/exit 0))
  (def request (try ((import-route/entry 'request-of) (o :rest) o) ([e] (refuse 2 e))))
  (def store-path (paths/store-path))
  (def ask (when (and (os/isatty stdin) (os/isatty stdout))
             (fn [] (prin "Bring it over? [y/N] ") (flush)
               (string/has-prefix? "y" (string/ascii-lower (string/trim (string (or (file/read stdin :line) ""))))))))
  (defn local [args]
    (def lock (store/try-own store-path))
    (unless lock (break [false "import: the organism serving this home started meanwhile; run the import again"]))
    (def st (store/open store-path))
    (def r (try [true ((import-route/entry 'admin-op) args st)] ([e] [false (string "import: " e)])))
    (store/close st)
    (store/release store-path)
    r)
  (def [code text]
    (with-organism store-path
      (fn [conn]
        ((import-route/entry 'command) request :ask ask
                            :call (when conn
                                    (fn [args]
                                      (def r (client/command conn {"type" "admin" "op" "import" "args" args}))
                                      (if (= "accepted" (r "status"))
                                        [true (get-in r ["response" "value"] (r "message"))]
                                        [false (string "import: " (r "message"))])))
                            :local local))))
  (if (zero? code) (print (string/trimr text "\n")) (eprint "nodecode: " (string/trimr text "\n")))
  code)

(defn- verb-words
  "WORDS with the verb's --help answered: the words, else exit."
  [verb words]
  (when (some |(index-of $ ["--help" "-h"]) words) (print (verb-help verb)) (os/exit 0))
  (when-let [flag (find |(string/has-prefix? "-" $) words)] (refuse 2 "no option " flag))
  words)

(defn- account-run
  "Run the sign-in F, its failure as a refusal: => 0."
  [f]
  (try (do (f) 0)
    ([e] (eprint "nodecode: " (account/sign-in-text e)) 1)))

(defn cmd-login
  "nodecode login [--api]: the browser sign-in, with no store or shell."
  [words]
  (when (= "--subscription" (first words))
    (unless (account/mode-offered? "subscription")
      (refuse 2 "login signs in for API credit: no plan is sold now, so there is no --subscription")))
  (def mode (when (index-of (first words) ["--api" "--subscription"]) (string/slice (first words) 2)))
  (def rest (verb-words "login" (if mode (slice words 1) words)))
  (unless (empty? rest)
    (refuse 2 "login signs in with a browser and takes no CODE; a code from the Machines page is nodecode machine link " (first rest)))
  (account-run |(account/login nil :mode (or mode (first account/offered-modes)))))

(defn cmd-machine
  "nodecode machine link [CODE]: the Machines-page link."
  [words]
  (def words (verb-words "machine" words))
  (unless (= "link" (first words)) (refuse 2 "machine takes one verb: nodecode machine link [CODE]"))
  (when (> (length words) 2) (refuse 2 "machine link takes at most one CODE"))
  (account-run |(account/login (get words 1))))

(defn cmd-logout
  "nodecode logout: through the organism serving this home, so every shell
  on it is told; with none, or one that does not answer, here."
  [words store-path]
  (unless (empty? (verb-words "logout" words)) (refuse 2 "logout takes no argument"))
  (def text
    (with-organism store-path
      (fn [conn]
        (if (nil? conn)
          ((account/logout-json) "logout")
          (let [[ok r] (try [true (client/command conn {"type" "admin" "op" "account-logout" "args" []})]
                         ([e] [false e]))]
            (if (and ok (= "accepted" (r "status")))
              (get-in r ["response" "value"])
              ((account/logout-json (string "the organism serving this home did not answer ("
                                            (if ok (r "message") r)
                                            "), so its open shells keep the account until it restarts"))
                "logout")))))))
  (print text)
  0)

(defn cmd-update
  "nodecode update [VERSION] [--check]: through the organism serving this
  home when one does, else here."
  [words store-path]
  (answer-and-quit
    (with-organism store-path
      (fn [conn]
        (update/update-text
          words
          :call (when conn
                  (fn [args]
                    (def r (client/command conn {"type" "admin" "op" "update" "args" args}))
                    (if (= "accepted" (r "status"))
                      (get-in r ["response" "value"])
                      (error (r "message"))))))))))

(defn cmd-doctor []
  (print "nodecode " organism/version " (Janet " janet/version ")")
  (print "openssl: " (sys/openssl-version))
  (print "home: " (paths/home))
  (print "git: " (or (util/which "git") "missing (the layer and generations need it)"))
  (def [ok v] (try [true (http-probe)] ([e] [false e])))
  (print "https: " (if ok (string "ok (" v ")") (string "failed: " v)))
  0)


(defn main [& argv]
  (def args (slice argv 1))
  # How to start this program again: for workers and a client's organism.
  (set client/self-argv
       (let [exe (dyn :executable)
             file (dyn :current-file)]
         (if (and file (string/has-suffix? "main.janet" (string file)) exe (not (string/find "nodecode" (util/basename exe))))
           [exe (util/resolve-path file)]
           [(or (when (= :linux (os/which)) (try (os/readlink "/proc/self/exe") ([_] nil)))
                (when-let [a (first argv)] (if (string/find "/" a) (util/resolve-path a) (util/which a)))
                "nodecode")])))
  (def o (parse-args args))
  (when (o :version) (print "nodecode " organism/version) (os/exit 0))
  (when (and (o :help) (nil? (o :command))) (print (usage-text)) (os/exit 0))
  (when-let [p (o :profile)]
    (unless (paths/profile-name? p)
      (refuse 2 "\"" p "\" is not a profile name: a-z, 0-9, _ and -, 64 at most, starting with a letter or digit"))
    (unless (or (= p "default") (util/dir? (paths/profile-home p)))
      (refuse 2 "no profile \"" p "\". \"nodecode profile create " p "\" makes one."))
    (set paths/*profile-flag* p))
  (paths/set-home!)
  (when (o :pristine) (os/setenv "NODECODE_PRISTINE" "1"))
  (def cmd (o :command))
  (when (and cmd (or (not (index-of cmd commands)) (withheld? cmd)))
    (def guess (util/did-you-mean cmd (filter |(not (withheld? $)) commands)))
    (refuse 2 "no command \"" cmd "\"." (if guess (string " Did you mean \"" guess "\"?") "")))
  (when (and (o :help) cmd) (print (or (verb-help cmd) (usage-text))) (os/exit 0))
  (when (and (index-of cmd ["add" "remove" "profile" "profiles" "generations" "rollback" "update" "secrets" "sandbox" "snapshot" "snapshots" "trial" "warm" "warm-dump" "import"]) (or (o :store) (o :ephemeral)))
    (refuse 2 cmd " is a command of its own: nodecode [-p NAME] " cmd " ..."))
  # The jail fronts the organism a shell starts: a serve, rpc or one-shot
  # command under --sandbox would run unjailed while the line said otherwise.
  (when (and (o :sandbox) (not (index-of cmd [nil "resume" "setup"])))
    (refuse 2 "--sandbox is a shell's flag: nodecode [-p NAME] --sandbox [resume SESSION-ID]"))
  # A sandboxed shell: the jail's settings written and its port chosen
  # before anything paints, or the reason it cannot run (jail.janet).
  (when (o :sandbox)
    (when-let [refusal ((slot/resolve jail 'preflight) (store-of o))]
      (answer-and-quit [refusal 1 :error])))
  # A home that has run sandboxed loads its folder in the jail only: what the
  # jail wrote into its layer or cells would otherwise run here, outside it.
  (when-let [refusal (home-sandbox/jailed-refusal
                       (paths/home)
                       :asked (o :sandbox)
                       :sandboxed (home-sandbox/sandboxed-process?)
                       :loads (or (index-of cmd [nil "resume" "setup" "serve" "rpc" "mcp"])
                                  (and (= cmd "gateway") (index-of (get (o :rest) 0) ["run" "setup"]))))]
    (answer-and-quit [refusal 1 :error]))
  # Only a shell opens the TUI: every process that never will -- the
  # organism above all, which lives as long as its home is served -- lets
  # go of its pack instead of carrying it for its whole life.
  (when (index-of cmd ["serve" "rpc" "mcp" "acp" "worker"]) (lazy/release! tui))
  (def code
    (case cmd
      nil (if (full-screen?)
            (tui-run (store-of o) :first-prompt (o :prompt) :continue (o :continue))
            (shell/main (store-of o) :first-prompt (o :prompt) :continue (o :continue)))
      # The shell with the setup walk on its first frame: the full-screen
      # shell only, as upstream's verb that says TERMINAL.
      "setup" (do (unless (empty? (o :rest)) (refuse 2 "setup takes no arguments: nodecode setup"))
                (unless (full-screen?)
                  (eprint "nodecode setup needs a terminal (no controlling tty); run it in one.")
                  (os/exit 2))
                (tui-run (store-of o) :setup true))
      "resume" (do (when (o :ephemeral) (refuse 2 "--ephemeral cannot resume: a fresh store has no session; resume one with --store PATH"))
                 (when (and (o :continue) (not (empty? (o :rest)))) (refuse 2 "a launch opens one session: nodecode resume [SESSION-ID], or nodecode -c"))
                 (when (and (o :prompt) (empty? (o :rest)))
                   (refuse 2 "a bare resume opens the picker, and a first prompt needs its session: nodecode resume SESSION-ID -- PROMPT, or nodecode -c -- PROMPT"))
                 (if (full-screen?)
                   (tui-run (store-of o) :session (get (o :rest) 0) :first-prompt (o :prompt) :continue (empty? (o :rest)))
                   (shell/main (store-of o) :session (get (o :rest) 0) :first-prompt (o :prompt) :continue (empty? (o :rest)))))
      "serve" (do (when (o :ephemeral) (refuse 2 "--ephemeral is a shell's flag: a headless owner names its store with --store PATH"))
                (let [sp (store-of o)] (crash/guarding sp |(serve sp))))
      "rpc" (do (when (and (o :cursor) (empty? (o :rest)))
                  (refuse 2 "--cursor resumes a session past a log position: nodecode rpc SESSION-ID --cursor N"))
              (rpc/main (store-of o) (get (o :rest) 0) (o :cursor)))
      "mcp" (mcp/main (store-of o))
      "acp" (do (unless (empty? (o :rest))
                  (refuse 2 "acp is a command of its own: nodecode [-p NAME] acp [--store PATH | --ephemeral]"))
              ((slot/resolve acp 'main) (store-of o)))
      "worker" (do (sandbox/worker-main (or (o :policy) "readonly")) 0)
      "add" (cmd-add o)
      "remove" (cmd-remove o)
      "cells" (cmd-cells o)
      "sessions" (cmd-sessions (store-of o))
      "generations" (cmd-generations o)
      "rollback" (cmd-rollback o)
      "snapshot" (cmd-snapshot o)
      "snapshots" (cmd-snapshots o)
      "trial" (launch/trial-main)
      "warm" (launch/warm-main)
      "warm-dump" (do (when (empty? (o :rest)) (refuse 2 "warm-dump writes one image: nodecode warm-dump PATH"))
                    (launch/warm-dump-main (get (o :rest) 0)))
      "gateway" (cmd-gateway o (store-of o))
      "profile" (cmd-profile o)
      "profiles" (cmd-profile o)
      "import" (cmd-import o)
      "doctor" (cmd-doctor)
      "web" (answer-and-quit (web-text (or (o :words) []) (store-of o)))
      "login" (cmd-login (o :words))
      "logout" (cmd-logout (o :words) (store-of o))
      "machine" (cmd-machine (o :words))
      "update" (cmd-update (o :words) (store-of o))
      "secrets" (answer-and-quit (if (index-of (o :words) [["--help"] ["-h"]]) [(verb-help "secrets") 0 :output]
                                   (secrets/answer (o :words))))
      "sandbox" (answer-and-quit (if (index-of (o :words) [["--help"] ["-h"]]) [(verb-help "sandbox") 0 :output]
                                   (home-sandbox/answer (o :words))))
      "help" (do (print (or (verb-help (get (o :rest) 0)) (usage-text))) 0)
      "version" (do (print "nodecode " organism/version) 0)
      (refuse 2 "no command " cmd)))
  # Exit at once: a reader thread blocked on a terminal must not hold up
  # (or deadlock) the C library's exit-time flush of stdio.
  (flush) (eflush)
  (os/exit (or code 0) true))
