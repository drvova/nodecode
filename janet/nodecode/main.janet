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
(import ./client)
(import ./organism)
(import ./tasks)
(import ./sandbox)
(import ./secrets)
(import ./home-sandbox)
(import ./rpc)
(import ./mcp)
(import ./acp)
(import ./shell)
(import ./sys)
(import ./http)
(import ./import/api :as import-api)
(import ./account)
(import ./update)
(import ./usage)

(defn- http-probe []
  (def r (http/request {:url (or (os/getenv "NODECODE_PROBE_URL") "https://example.com/") :timeout 15}))
  (string "HTTP " (r :status)))

(def commands
  ["serve" "rpc" "mcp" "resume" "add" "remove" "cells" "profile" "profiles" "gateway"
   "generations" "rollback" "sessions" "help" "version" "worker" "update" "login" "logout"
   "machine" "web" "import" "setup" "snapshot" "snapshots" "acp" "secrets" "sandbox" "doctor"])

(def unsupported
  {"web" "the web cell is a Common Lisp cell; the Janet gateway speaks WebSocket at ws://127.0.0.1:PORT/ for a browser client of your own"
   "setup" "the setup wizard is not part of the Janet port: write ~/.nodecode/config.jsonc (see PORTING.md)"
   "snapshot" "heap snapshots are an SBCL feature; generations (nodecode generations / rollback) carry the organism's state"
   "snapshots" "heap snapshots are an SBCL feature; generations (nodecode generations / rollback) carry the organism's state"})

(def usage
  ``Usage: nodecode [-p NAME] [COMMAND] [OPTIONS] [-- PROMPT]

Commands:
  (none)                  Open the shell on this home's organism; start it if none runs.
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
  profile [list|use|create|delete] NAME
  gateway [status|stop]   The organism serving this home.
  secrets [split | list]  Keep each API key in a file of its own, out of auth.json.
  sandbox [review | release]
                          Review what a sandboxed organism wrote, or release the home.
  import [WORLD] [--source PATH] [--only KINDS] [--dry-run] [--overwrite] [--keep-running] [--yes]
                          Read another coding agent's home into this one; a preview until --yes.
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
  -h, --help              Print help.
  --version               Print the version.``)

(def verb-help
  "help VERB for the verbs that take their own words."
  {"import" import-api/help
   "update" update/help
   "login" ``nodecode login [--api]
  Sign in to your nodecode.ai account, to run on its API credit.

  Opens nodecode.ai in your browser with this machine's code in the page, and waits there for you to sign in with your nodecode.ai account and allow the machine; over ssh, open the printed page on any device. The key is saved locally and the account's meter printed. No terminal UI or session is opened. /login does the same from inside the shell; /models is for other providers.``
   "logout" ``nodecode logout
  Sign this machine out of your nodecode.ai account.

  Takes the account's key out of this home's auth.json and forgets the machine link; the key stays on the account until you remove the machine at https://nodecode.ai/account/machines. No terminal UI or session is opened. /logout does the same from inside the shell; nodecode login signs in again.``
   "machine" ``nodecode machine link [CODE]
  Link this machine to your nodecode.ai account with a code from its Machines page.

  Bring the code from https://nodecode.ai/account/machines, or omit CODE to get one to type there. Approve the machine on the account page; its key is saved locally. No terminal UI or session is opened. nodecode login signs in with a browser instead.``
   "secrets" ``nodecode secrets split [--dry-run] | list
  Keep each API key in a file of its own, out of auth.json.

  split moves every api_keys entry of auth.json into secrets/providers.<id>.api_key, one 0600 file per key, and leaves the rest of auth.json (sign-in tokens) where it is; --dry-run says what would move. list names the files, never a value. --sandbox needs it: a key in a file of its own is a stand-in inside the jail, and the real one is put back only on its way to that provider.``
   "sandbox" ``nodecode sandbox review | release [--yes]
  Review what a sandboxed organism wrote, or release the home.

  A home that has run under --sandbox is marked: a launch that would load its folder outside the jail refuses, since the jail could have written code into the layer or cells. review lists what cells/ gained since the mark -- new folders, new commits and the files they touch; release --yes lifts the mark after you have read it.``})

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
      (= a "--yes") (do (put o :yes true) (++ i))
      (= a "--source") (do (put o :source (or (get args (inc i)) (refuse 2 "--source needs a PATH"))) (+= i 2))
      (= a "--only") (do (put o :only (or (get args (inc i)) (refuse 2 "--only needs KINDS, comma-separated"))) (+= i 2))
      (= a "--overwrite") (do (put o :overwrite true) (++ i))
      (= a "--keep-running") (do (put o :keep-running true) (++ i))
      (= a "--dry-run") (do (put o :dry-run true) (++ i))
      (index-of a ["-h" "--help"]) (do (put o :help true) (++ i))
      (= a "--version") (do (put o :version true) (++ i))
      (string/has-prefix? "-" a) (refuse 2 "no option " a)
      # The rest of the line is the verb's own: its flags are its to read.
      (and (empty? (o :positional)) (index-of a ["secrets" "sandbox" "login" "logout" "machine" "update"]))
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
    "import" (import-api/admin-op args (organism/store))
    "account" (account/account-text (account/account-json :fresh true))
    "account-login" (account/login-text (account/login-start (let [m (get args 0)] (if (string? m) m "api"))))
    "account-logout" ((account/organism-logout) "logout")
    "update" (update/organism-update (let [v (get args 0)] (when (string? v) v)) (truthy? (get args 1)))
    "usage" (usage/headless-usage (string/join (filter string? args) " "))
    (error (string "no admin op " op))))

(defn serve [store-path]
  (def lock (store/try-own store-path))
  (unless lock
    (print "ready: an organism already serves " store-path)
    (os/exit 0))
  (def auto-exit (= "1" (os/getenv "NODECODE_AUTO_EXIT")))
  (os/setenv "NODECODE_AUTO_EXIT" nil)
  (def done (ev/chan 1))
  (def stop (fn [] (ev/give done :stop)))
  (def report (boot/start store-path))
  (usage/attach store-path (organism/store))
  (put gateway/routes "/api/gateway/account" (fn [q] [200 (account/account-json :fresh (= "1" (q "fresh")))]))
  (put gateway/routes "/api/gateway/usage" (fn [q] [200 (usage/usage-json (or (q "range") "7d"))]))
  (put gateway/routes "/api/gateway/models/frequent" (fn [_] [200 (usage/frequent-models-json)]))
  (put gateway/routes "/api/gateway/release" (fn [_] [200 (update/release-json)]))
  (update/take-release)
  (update/start-update-poller)
  (def port (gateway/start :on-stop stop))
  (put gateway/state :admin admin)
  (store/publish-endpoint store-path port)
  (tasks/log "organism " (os/getpid) " serves " store-path " on 127.0.0.1:" port
             " · cells: " (string/join (util/lines (report :cells)) "; ")
             " · layer: " (length (get-in report [:layer :loaded])) " loaded, "
             (length (get-in report [:layer :skipped])) " skipped")
  (each s (get-in report [:layer :skipped]) (tasks/log "layer skipped " (s :file) ": " (s :reason)))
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
                     (if (and (zero? (gateway/attached-count))
                              (not (some |(turn/running-turn $) (keys turn/runtime))))
                       (+= idle 0.5) (set idle 0))
                     (when (>= idle 2) (stop) (break))))))
  (ev/take done)
  (tasks/log "organism " (os/getpid) " stopping")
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
  (case (get (o :rest) 0 "status")
    "status" (let [owner (store/read-owner store-path)]
               (if (store/owned-elsewhere? store-path)
                 (do (print "running: pid " (get owner "pid") " on 127.0.0.1:" (get owner "port") " for " store-path) 0)
                 (do (print "not running for " store-path) 0)))
    "run" (serve store-path)
    "stop" (with-organism store-path
             (fn [conn] (if conn (do (client/command conn {"type" "shutdown"}) (print "stopping") 0)
                          (do (print "not running") 0))))
    "on" (refuse 1 "the Janet port installs no service unit: run `nodecode serve` under systemd, launchd or a terminal you leave open")
    "off" (refuse 1 "the Janet port installs no service unit: stop it with `nodecode gateway stop`")
    (refuse 2 "gateway takes status, run or stop")))

(defn cmd-profile [o]
  (def verb (get (o :rest) 0 "list"))
  (def name (get (o :rest) 1))
  (case verb
    "list" (do (print "default" (if (= (paths/profile-name) "default") " *" ""))
             (each p (util/list-dir (paths/profiles-dir))
               (print p (if (= (paths/home) (paths/profile-home p)) " *" "")))
             0)
    "create" (do (unless (paths/profile-name? name) (refuse 2 "\"" (or name "") "\" is not a profile name: a-z, 0-9, _ and -, 64 at most, starting with a letter or digit"))
               (when (index-of name paths/reserved-profile-names) (refuse 2 name " is a reserved name"))
               (def h (paths/profile-home name))
               (when (util/exists? h) (refuse 1 "profile " name " exists"))
               (util/mkdirp h)
               (def rules (util/path-join (paths/default-home) "AGENTS.md"))
               (when (util/file? rules) (spit (util/path-join h "AGENTS.md") (slurp rules)))
               (print "created profile " name " at " h) 0)
    "use" (do (unless (or (= name "default") (util/dir? (paths/profile-home (or name ""))))
                (refuse 2 "no profile \"" (or name "") "\". \"nodecode profile create " (or name "") "\" makes one."))
            (if (= name "default") (when (util/file? (paths/active-profile-path)) (os/rm (paths/active-profile-path)))
              (util/write-atomic (paths/active-profile-path) (string name "\n")))
            (print "launches now run profile " name) 0)
    "switch" (cmd-profile (merge o {:rest ["use" name]}))
    "delete" (do (unless (and name (util/dir? (paths/profile-home name)) (not= name "default")) (refuse 2 "no profile \"" (or name "") "\""))
               (unless (o :yes) (refuse 1 "delete removes the profile's whole home; add --yes"))
               (util/rm-rf (paths/profile-home name)) (print "deleted " name) 0)
    (refuse 2 "profile takes list, use, create or delete")))

(defn cmd-import
  "nodecode import: the preview, landed on --yes or when the operator says
  so. With an organism serving this home it runs the import; with none the
  store's lock is held here for the length of it."
  [o]
  (when (o :help) (print import-api/help) (os/exit 0))
  (def request (try (import-api/request-of (o :rest) o) ([e] (refuse 2 e))))
  (def store-path (paths/store-path))
  (def ask (when (and (os/isatty stdin) (os/isatty stdout))
             (fn [] (prin "Bring it over? [y/N] ") (flush)
               (string/has-prefix? "y" (string/ascii-lower (string/trim (string (or (file/read stdin :line) ""))))))))
  (defn local [args]
    (def lock (store/try-own store-path))
    (unless lock (break [false "import: the organism serving this home started meanwhile; run the import again"]))
    (def st (store/open store-path))
    (def r (try [true (import-api/admin-op args st)] ([e] [false (string "import: " e)])))
    (store/close st)
    (store/release store-path)
    r)
  (def [code text]
    (with-organism store-path
      (fn [conn]
        (import-api/command request :ask ask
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
  (when (and (o :help) (nil? (o :command))) (print usage) (os/exit 0))
  (when-let [p (o :profile)]
    (unless (paths/profile-name? p)
      (refuse 2 "\"" p "\" is not a profile name: a-z, 0-9, _ and -, 64 at most, starting with a letter or digit"))
    (unless (or (= p "default") (util/dir? (paths/profile-home p)))
      (refuse 2 "no profile \"" p "\". \"nodecode profile create " p "\" makes one."))
    (set paths/*profile-flag* p))
  (paths/set-home!)
  (when (o :pristine) (os/setenv "NODECODE_PRISTINE" "1"))
  (def cmd (o :command))
  (when (and cmd (not (index-of cmd commands)))
    (def guess (util/did-you-mean cmd commands))
    (refuse 2 "no command \"" cmd "\"." (if guess (string " Did you mean \"" guess "\"?") "")))
  (when (and (o :help) cmd) (print (get verb-help cmd usage)) (os/exit 0))
  (when (unsupported cmd) (refuse 1 (unsupported cmd)))
  (when (and (index-of cmd ["add" "remove" "profile" "profiles" "generations" "rollback" "update" "secrets" "sandbox" "import"]) (or (o :store) (o :ephemeral)))
    (refuse 2 cmd " is a command of its own: nodecode [-p NAME] " cmd " ..."))
  # A home that has run sandboxed loads its folder in the jail only: what the
  # jail wrote into its layer or cells would otherwise run here, outside it.
  (when-let [refusal (home-sandbox/jailed-refusal
                       (paths/home)
                       :sandboxed (home-sandbox/sandboxed-process?)
                       :loads (or (index-of cmd [nil "resume" "serve" "rpc" "mcp"])
                                  (and (= cmd "gateway") (= "run" (get (o :rest) 0)))))]
    (answer-and-quit [refusal 1 :error]))
  (def code
    (case cmd
      nil (do (unless (and (os/isatty stdin) (os/isatty stdout))
                (refuse 2 "nodecode needs a terminal (no controlling tty); run it in one."))
            (shell/main (store-of o) :first-prompt (o :prompt) :continue (o :continue)))
      "resume" (do (when (o :ephemeral) (refuse 2 "--ephemeral cannot resume: a fresh store has no session; resume one with --store PATH"))
                 (when (and (o :continue) (not (empty? (o :rest)))) (refuse 2 "a launch opens one session: nodecode resume [SESSION-ID], or nodecode -c"))
                 (when (and (o :prompt) (empty? (o :rest)))
                   (refuse 2 "a bare resume opens the picker, and a first prompt needs its session: nodecode resume SESSION-ID -- PROMPT, or nodecode -c -- PROMPT"))
                 (unless (and (os/isatty stdin) (os/isatty stdout))
                   (refuse 2 "nodecode resume needs a terminal (no controlling tty); run it in one."))
                 (shell/main (store-of o) :session (get (o :rest) 0) :first-prompt (o :prompt) :continue (empty? (o :rest))))
      "serve" (do (when (o :ephemeral) (refuse 2 "--ephemeral is a shell's flag: a headless owner names its store with --store PATH"))
                (serve (store-of o)))
      "rpc" (do (when (and (o :cursor) (empty? (o :rest)))
                  (refuse 2 "--cursor resumes a session past a log position: nodecode rpc SESSION-ID --cursor N"))
              (rpc/main (store-of o) (get (o :rest) 0) (o :cursor)))
      "mcp" (mcp/main (store-of o))
      "acp" (do (unless (empty? (o :rest))
                  (refuse 2 "acp is a command of its own: nodecode [-p NAME] acp [--store PATH | --ephemeral]"))
              (acp/main (store-of o)))
      "worker" (do (sandbox/worker-main (or (o :policy) "readonly")) 0)
      "add" (cmd-add o)
      "remove" (cmd-remove o)
      "cells" (cmd-cells o)
      "sessions" (cmd-sessions (store-of o))
      "generations" (cmd-generations o)
      "rollback" (cmd-rollback o)
      "gateway" (cmd-gateway o (store-of o))
      "profile" (cmd-profile o)
      "profiles" (cmd-profile o)
      "import" (cmd-import o)
      "doctor" (cmd-doctor)
      "login" (cmd-login (o :words))
      "logout" (cmd-logout (o :words) (store-of o))
      "machine" (cmd-machine (o :words))
      "update" (cmd-update (o :words) (store-of o))
      "secrets" (answer-and-quit (if (index-of (o :words) [["--help"] ["-h"]]) [(verb-help "secrets") 0 :output]
                                   (secrets/answer (o :words))))
      "sandbox" (answer-and-quit (if (index-of (o :words) [["--help"] ["-h"]]) [(verb-help "sandbox") 0 :output]
                                   (home-sandbox/answer (o :words))))
      "help" (do (print (get verb-help (get (o :rest) 0) usage)) 0)
      "version" (do (print "nodecode " organism/version) 0)
      (refuse 2 "no command " cmd)))
  # Exit at once: a reader thread blocked on a terminal must not hold up
  # (or deadlock) the C library's exit-time flush of stdio.
  (flush) (eflush)
  (os/exit (or code 0) true))
