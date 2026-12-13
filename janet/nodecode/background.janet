# background.janet -- the gateway: this home's organism, kept running by
# the operating system.
#
# SPDX-License-Identifier: MIT
#
# Port of src/gateway/background.lisp.  An organism lives as long as the
# process that owns its store: the first shell a launch opens, or `nodecode
# serve'.  A bot, a cron job, the link -- each wants the organism up while
# no shell is open: at boot, after a logout, after a crash.  That is the
# gateway: the organism served headless by the operating system's own
# service manager, which starts it at login, restarts it when it dies and
# stops it when asked.  One unit per home -- on Linux a systemd user unit,
# nodecode-gateway.service for ~/.nodecode/, nodecode-gateway-NAME.service
# for a profile; on macOS a LaunchAgent of the same name under
# ~/Library/LaunchAgents; on Windows a Task Scheduler task of the same name,
# this user's own (no admin), its XML definition kept under
# %LOCALAPPDATA%\nodecode\gateway -- whose process is `nodecode gateway run': the
# organism, waiting while a shell owns the store and taking it over the
# moment that shell lets go.
#
# Every question to the operating system goes through one runner
# (unit-runner), and which manager is spoken to is a value
# (service-manager, NODECODE_SERVICE_MANAGER naming it: systemd, launchd,
# taskscheduler or none), so the tests script systemd and launchd instead of
# driving them.  Windows' arm (upstream has none) speaks to the Task
# Scheduler through its COM API in this process (ncsys's win-native-service
# block: register, state, run, stop, delete), and stops the organism by a
# named event (`stop-event-name'): Windows has no SIGTERM.
#
# Narrowed, each said: launchd runs the executable itself, not upstream's
# launcher that never moves (tools/build/launcher.c, a C program this port
# does not carry), so a protected folder macOS granted the gateway is asked
# again after an update moves the binary; a restart under systemd ends what
# a tool shell left running in the unit's group (upstream moves those trees
# to scopes of their own first); a stop does not watch for an organism too
# frozen to take its signal; two units serving one home are not reported.

(import ./util)
(import ./json)
(import ./paths)
(import ./store)
(import ./client)
(import ./verbs)
(import ./sys)

# ------------------------------------------------- where the unit lives, who is asked

(defn service-manager
  "Which service manager the gateway verbs speak to: :systemd on Linux,
  :launchd on macOS, :taskscheduler on Windows, nil elsewhere -- or what
  NODECODE_SERVICE_MANAGER names (systemd, launchd, taskscheduler, or none
  for no background gateway)."
  []
  (case (os/getenv "NODECODE_SERVICE_MANAGER")
    "none" nil
    "systemd" :systemd
    "launchd" :launchd
    "taskscheduler" :taskscheduler
    (case (os/which) :linux :systemd :macos :launchd :windows :taskscheduler nil)))

(defn- account-dir [] (paths/account-home))

(defn unit-directory
  "Where the gateway's unit file is written: systemd's user folder or
  launchd's LaunchAgents, or nil where there is no background gateway."
  []
  (case (service-manager)
    :systemd (util/path-join (if (util/blank? (os/getenv "XDG_CONFIG_HOME"))
                               (util/path-join (account-dir) ".config")
                               (os/getenv "XDG_CONFIG_HOME"))
                             "systemd" "user")
    :launchd (util/path-join (account-dir) "Library" "LaunchAgents")
    # The task lives in the Task Scheduler; its definition, as written, here.
    :taskscheduler (util/path-join (let [l (os/getenv "LOCALAPPDATA")]
                                     (if (util/blank? l) (util/path-join (account-dir) "AppData" "Local") l))
                                   "nodecode" "gateway")
    nil))

(defn- uid
  "This process's POSIX user id; nil on Windows, which has none."
  []
  (or (os/stat "/proc/self" :uid)
      (when util/windows? (break nil))
      (let [r (try (util/run ["id" "-u"]) ([_] nil))]
        (when (and r (zero? (r :code))) (scan-number (util/trim (r :out)))))))

(defn run-unit-program
  "ARGV run to completion, two minutes at most, under the user manager's
  XDG_RUNTIME_DIR: {:out :err :code}, :code :missing for a program that
  cannot be run."
  [argv]
  # su and cron leave it unset; systemctl --user finds the user manager through it
  (def runtime (when (util/blank? (os/getenv "XDG_RUNTIME_DIR"))
                 (when-let [u (uid)]
                   (def d (string "/run/user/" u))
                   (when (util/dir? d) d))))
  (try
    (ev/with-deadline 120
      (util/run argv :env (when runtime (merge (os/environ) {"XDG_RUNTIME_DIR" runtime}))))
    ([e] {:out "" :err (string e) :code :missing})))

(var unit-runner
  "What every question to the operating system goes through: (fn [argv]) ->
  {:out :err :code}, :code :missing for a program that is not installed."
  run-unit-program)

(defn unit-run [& argv] (unit-runner argv))

(defn answer-line
  "The first non-blank line of the first of TEXTS that has one, or nil."
  [& texts]
  (some (fn [t] (find |(not (util/blank? $)) (map util/trim (util/lines (or t ""))))) texts))

(defn manager-run
  "The service manager's own command with ARGS -- systemctl --user, or
  launchctl: the runner's answer, with :argv."
  [& args]
  (def argv [;(case (service-manager) :systemd ["systemctl" "--user"] :launchd ["launchctl"]) ;args])
  (merge (unit-run ;argv) {:argv argv}))

(defn manager-or-fail
  "The service manager's own command with ARGS, or an error quoting its
  answer.  => the output."
  [& args]
  (def r (manager-run ;args))
  (unless (= 0 (r :code))
    (def line (answer-line (r :err) (r :out)))
    (error (string (string/join (r :argv) " ") " failed" (if line (string ": " line) ""))))
  (r :out))

(defn platform-reason []
  (string "no background gateway on " (string (os/which)) " yet: it runs under systemd on Linux, "
          "launchd on macOS and the Task Scheduler on Windows — `nodecode serve' in a terminal you keep open runs the organism headless"))

# ------------------------------------------------------------ systemd supervision

(def gateway-watchdog-seconds "The watchdog window in the generated unit, in seconds." 30)

(var- notify-failed false)

(defn systemd-notify
  "Send MESSAGE to systemd's NOTIFY_SOCKET (a leading @ names an abstract
  socket), or nil outside systemd: best effort, so `nodecode gateway run'
  stays usable in a foreground shell."
  [message]
  (def address (os/getenv "NOTIFY_SOCKET"))
  (when (and (= :linux (os/which)) (not (util/blank? address)))
    (try
      (with [s (net/connect :unix address :datagram)]
        (net/write s message)
        (set notify-failed false)
        true)
      ([_]
        (unless notify-failed
          (set notify-failed true)
          (eprint "systemd notify failed"))
        nil))))

(def ready-variable
  "Set once a `gateway run' told its unit it is ready, for an exec in the
  same process: the unit hears it once."
  "NODECODE_GATEWAY_READY")

(defn systemd-ready
  "Tell a systemd notify unit that the gateway is initialized, once a
  process."
  []
  (when (util/blank? (os/getenv ready-variable))
    (systemd-notify "READY=1")
    (os/setenv ready-variable "1")
    (unless (util/blank? (os/getenv "NOTIFY_SOCKET")) (print "gateway ready") (flush))))

(defn systemd-watchdog-window
  "The watchdog's seconds when systemd arms this process, otherwise nil."
  []
  (def socket (os/getenv "NOTIFY_SOCKET"))
  (def usec (scan-number (or (os/getenv "WATCHDOG_USEC") "")))
  (def pid (os/getenv "WATCHDOG_PID"))
  (when (and (not (util/blank? socket)) (number? usec) (pos? usec)
             (or (util/blank? pid) (= (scan-number pid) (os/getpid))))
    (/ usec 1000000)))

(defn systemd-watchdog "Refresh a systemd watchdog." [] (systemd-notify "WATCHDOG=1"))

(defn await-free-store
  "`nodecode gateway run''s first step: while another process owns the
  store at STORE-PATH, tell the unit it is ready (it is, idle on purpose),
  say so, and wait, feeding the watchdog, until that process lets go."
  [store-path &named pause]
  (when (store/owned-elsewhere? store-path)
    (systemd-ready)
    (print "waiting: pid " (or (get (store/read-owner store-path) "pid") "?") " owns " store-path
           "; serving once it lets go")
    (flush)
    (while (store/owned-elsewhere? store-path)
      (systemd-watchdog)
      (ev/sleep (or pause 1)))))

(defn serving-heartbeat
  "Once the organism serves: tell its unit it is ready, and feed an armed
  watchdog from the event loop a third of its window apart, for as long as
  the loop runs.  Nothing outside systemd."
  []
  (systemd-ready)
  (os/setenv ready-variable nil)
  (when-let [window (systemd-watchdog-window)]
    (ev/go (fn [] (forever (systemd-watchdog) (ev/sleep (/ window 3)))))))

# ------------------------------------------------------------ launchd

(defn- launchd-uid [] (or (uid) 0))

(defn launchd-domain "This account's launchd domain, gui/<uid>." [] (string "gui/" (launchd-uid)))

(defn launchd-target "The service NAME in this account's domain." [name] (string (launchd-domain) "/" name))

(defn agent-loaded? "Whether launchd holds the agent NAME now." [name]
  (= 0 ((manager-run "print" (launchd-target name)) :code)))

(defn boot-out-agent
  "Boot the agent NAME out, then wait, SECONDS at most, for launchd to let
  go of it: a bootstrap that lands during the unload is refused."
  [name &opt seconds]
  (manager-run "bootout" (launchd-target name))
  (def deadline (+ (os/clock :monotonic) (or seconds 10)))
  (while (and (agent-loaded? name) (< (os/clock :monotonic) deadline)) (ev/sleep 0.2)))

(defn account-name
  "This process's login name: $USER, else id -un's; on Windows %USERNAME%,
  which the logon sets, and no program."
  []
  (or (when-let [u (os/getenv (if util/windows? "USERNAME" "USER"))] (unless (util/blank? u) u))
      (when util/windows? (break nil))
      (let [r (try (util/run ["id" "-un"]) ([_] nil))]
        (when (and r (zero? (r :code))) (util/trim (r :out))))))

# ------------------------------------------------------------------ the unit

(var account-home
  "When set, what passwd-home answers instead: the tests' account."
  nil)

(defn passwd-home
  "This account's home as the password database has it -- the one systemd
  runs a user unit in, whatever $HOME this process was handed -- or nil."
  []
  (def u (uid))
  (or account-home
      (when u
        (when-let [text (util/slurp-or "/etc/passwd")]
          (some (fn [line]
                  (def f (string/split ":" line))
                  (when (and (>= (length f) 6) (= (scan-number (f 2)) u)) (f 5)))
                (util/lines text))))
      (when (= :macos (os/which))
        (when-let [n (account-name)]
          (def r (try (util/run ["dscl" "." "-read" (string "/Users/" n) "NFSHomeDirectory"]) ([_] nil)))
          (when (and r (zero? (r :code)))
            (when-let [[_ d] (peg/match ~(* (thru "NFSHomeDirectory:") (any " ") (<- (to (+ "\n" -1)))) (r :out))]
              (util/trim d)))))))

(defn- true-name [p]
  (def p (string/trimr (string p) "/"))
  (or (try (os/realpath p) ([_] nil)) p))

(defn own-account-home?
  "Whether $HOME is the account's own home (passwd-home), by true name.
  True where there is no password entry to ask."
  []
  (def a (passwd-home))
  (or (nil? a) (= (true-name (account-dir)) (true-name a))))

(defn profile-named? "Whether HOME is a named profile: a folder directly under the profiles folder." [home]
  (and (= (util/dirname (string/trimr home "/")) (paths/profiles-dir))
       (paths/profile-name? (util/basename (string/trimr home "/")))))

(defn account-named-home?
  "Whether HOME is a home nodecode names for this account: the default one
  or a named profile's, under the account's own $HOME."
  [home]
  (def home (string/trimr home "/"))
  (and (own-account-home?) (or (= home (paths/default-home)) (profile-named? home))))

(defn gateway-by-default?
  "Whether HOME's gateway comes on by itself, at a boot or when a cell asks
  to keep running: the homes nodecode names for this account.  Any other
  folder -- a proof's scratch home -- is the operator's to turn on."
  [&opt home]
  (account-named-home? (or home (paths/home))))

(defn gateway-own-label
  "What HOME's gateway is called when no unit serves it yet:
  nodecode-gateway for the account's default home, nodecode-gateway-NAME
  for a named profile, and for any other home eight hex digits of its
  path's digest."
  [&opt home]
  (def home (string/trimr (or home (paths/home)) "/"))
  (cond (not (account-named-home? home))
        (string "nodecode-gateway-" (string/slice (util/sha256-hex (string home "/")) 7 15))
        (profile-named? home) (string "nodecode-gateway-" (util/basename home))
        "nodecode-gateway"))

(def unit-marker
  "How every unit this file writes names the home it serves, in its first
  two lines."
  "nodecode gateway: ")

(defn unit-file-owner
  "Who wrote the unit file at PATH: :ours when it opens with the marker
  (within two lines), :foreign when anything else is there, nil when
  nothing is."
  [path]
  (when (and path (util/file? path))
    (def lines (util/lines (or (util/slurp-or path) "")))
    (if (some |(string/find unit-marker $) (array/slice lines 0 (min 2 (length lines)))) :ours :foreign)))

(defn xml-escaped "TEXT as XML character data." [text]
  (->> (string text)
       (string/replace-all "&" "&amp;") (string/replace-all "<" "&lt;")
       (string/replace-all ">" "&gt;") (string/replace-all "\"" "&quot;")))

(defn xml-unescaped "TEXT with xml-escaped's references read back." [text]
  (->> (string text)
       (string/replace-all "&lt;" "<") (string/replace-all "&gt;" ">")
       (string/replace-all "&quot;" "\"") (string/replace-all "&amp;" "&")))

(defn unit-quoted
  "TEXT as one double-quoted word of a unit file: backslashes and quotes
  escaped, `%' doubled -- systemd's specifier sign -- and, under EXEC, `$'
  doubled too: ExecStart= expands variables, Environment= does not."
  [text &named exec]
  (def out @"\"")
  (each c (string text)
    (cond (or (= c (chr "\\")) (= c (chr "\""))) (buffer/push out "\\" (string/from-bytes c))
          (= c (chr "%")) (buffer/push out "%%")
          (and exec (= c (chr "$"))) (buffer/push out "$$")
          (buffer/push-byte out c)))
  (string out "\""))

(defn unit-unquoted
  "WORD as unit-quoted wrote it, read back."
  [word]
  (def bare (if (and (>= (length word) 2) (string/has-prefix? "\"" word) (string/has-suffix? "\"" word))
              (string/slice word 1 -2) word))
  (def out @"")
  (var i 0)
  (while (< i (length bare))
    (def c (bare i))
    (cond (and (= c (chr "\\")) (< (inc i) (length bare))) (do (buffer/push-byte out (bare (inc i))) (+= i 2))
          (and (index-of c [(chr "%") (chr "$")]) (< (inc i) (length bare)) (= c (bare (inc i))))
          (do (buffer/push-byte out c) (+= i 2))
          (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn- suffix [] (case (service-manager) :systemd ".service" :launchd ".plist" :taskscheduler ".xml" ""))

(defn unit-file-path "Where a unit called NAME lives in the unit folder." [name]
  (util/path-join (unit-directory) (string name (suffix))))

(defn unit-file-home
  "The home the unit file at PATH serves, by true name: its NODECODE_HOME,
  a systemd Environment= line or a plist's EnvironmentVariables entry, else
  the folder its marker names.  Nil when it names none."
  [path]
  (def text (and path (util/slurp-or path)))
  (def named
    (when text
      (or (some (fn [line]
                  (when (string/has-prefix? "Environment=" line)
                    (def w (unit-unquoted (util/trim (string/slice line 12))))
                    (when (string/has-prefix? "NODECODE_HOME=" w) (string/slice w 14))))
                (util/lines text))
          (when-let [[v] (peg/match ~(* (thru "<key>NODECODE_HOME</key>") (any (set " \t\r\n")) "<string>" (<- (to "<"))) text)]
            (xml-unescaped v))
          (some (fn [line]
                  (when-let [at (string/find unit-marker line)]
                    (util/trim (string/replace "-->" "" (string/slice line (+ at (length unit-marker)))))))
                (array/slice (util/lines text) 0 (min 2 (length (util/lines text))))))))
  (when (and named (pos? (length named))) (true-name named)))

(defn gateway-unit-files
  "Every gateway unit file nodecode wrote in the unit folder, by name."
  []
  (def dir (unit-directory))
  (if (and dir (util/dir? dir))
    (seq [name :in (util/list-dir dir)
          :when (and (string/has-prefix? "nodecode-gateway" name) (string/has-suffix? (suffix) name))
          :let [p (util/path-join dir name)]
          :when (= :ours (unit-file-owner p))]
      p)
    @[]))

(defn gateway-units-serving "The unit files nodecode wrote that serve HOME." [&opt home]
  (def t (true-name (or home (paths/home))))
  (filter |(= t (unit-file-home $)) (gateway-unit-files)))

(defn gateway-label
  "What HOME's gateway is called to the service manager: its own name when
  a unit has it or none serves HOME, else the name of the unit nodecode
  wrote that does -- one home, one gateway, whatever $HOME asks."
  [&opt home]
  (def own (gateway-own-label home))
  (or (when (and (unit-directory) (not (util/file? (unit-file-path own))))
        (when-let [serving (first (gateway-units-serving home))]
          (string/slice (util/basename serving) 0 (- (length (util/basename serving)) (length (suffix))))))
      own))

(defn gateway-unit-name
  "The unit HOME's gateway runs as: the label with systemd's .service, or
  the label itself, which is how launchd names an agent."
  [&opt home]
  (string (gateway-label home) (if (= :systemd (service-manager)) ".service" "")))

(defn gateway-unit-path "Where HOME's unit file lives, or nil." [&opt home]
  (when-let [dir (unit-directory)]
    (util/path-join dir (string (gateway-unit-name home) (case (service-manager) :launchd ".plist" :taskscheduler ".xml" "")))))

(defn gateway-log-path
  "Where HOME's gateway writes where no journal keeps it: under launchd
  Library/Logs/nodecode/<label>.log beside the LaunchAgents folder; under
  the Task Scheduler <label>.log beside its definition."
  [&opt home]
  (when-let [dir (unit-directory)]
    (if (= :taskscheduler (service-manager))
      (util/path-join dir (string (gateway-label home) ".log"))
      (util/path-join (util/dirname dir) "Logs" "nodecode" (string (gateway-label home) ".log")))))

(defn stop-event-name
  "The named event that stops the organism serving HOME on Windows, which
  has no SIGTERM: the organism waits on it, `gateway stop' and `off' set it.
  Local to the logon session; named by a digest of the home's path."
  [&opt home]
  (string "Local\\nodecode-stop-"
          (string/slice (util/sha256-hex (string/ascii-lower (string/trimr (or home (paths/home)) "/\\"))) 0 16)))

(defn windows-quoted
  "WORD as one argument of a Windows command line, as CommandLineToArgvW
  reads it back: bare when it holds no space, tab or quote; otherwise in
  quotes, a backslash run before a quote or the closing quote doubled."
  [word]
  (def word (string word))
  (if (and (not (empty? word)) (not (peg/find ~(set " \t\"") word)))
    word
    (do
      (def out @"\"")
      (var slashes 0)
      (each c word
        (cond (= c (chr "\\")) (++ slashes)
              (= c (chr "\"")) (do (buffer/push out (string/repeat "\\" (inc (* 2 slashes))) "\"") (set slashes 0))
              (do (buffer/push out (string/repeat "\\" slashes)) (set slashes 0) (buffer/push-byte out c))))
      (buffer/push out (string/repeat "\\" (* 2 slashes)) "\"")
      (string out))))

(defn organism-binary
  "The nodecode executable a unit runs, as argv words: through the
  installer's `current' link when this binary lives in that layout, so the
  unit runs the next build after an update; nil when this process is the
  janet interpreter running the source."
  []
  (def self (client/self))
  (def exe (first self))
  (when (and (= 1 (length self)) (string? exe) (string/has-prefix? "nodecode" (util/basename exe)))
    (def exe (util/resolve-path exe))
    (def root (util/dirname (util/dirname exe)))
    (def through (util/path-join root "current" (util/basename exe)))
    (if (and (or (util/exists? (util/path-join root "current"))
                 (try (os/readlink (util/path-join root "current")) ([_] nil)))
             (util/file? through))
      [through]
      [exe])))

(defn nodecode-home-folder?
  "Whether FOLDER is a nodecode home -- its event store in it -- or the
  folder the named profiles' homes sit in: neither is a folder to work in."
  [folder]
  (def f (true-name folder))
  (or (util/file? (util/path-join f "history.jsonl"))
      (= f (true-name (paths/profiles-dir)))))

(defn unit-working-directory
  "The folder the systemd unit file at PATH runs in, or nil."
  [path]
  (def text (and path (util/slurp-or path)))
  (def named (when text
               (some |(when (string/has-prefix? "WorkingDirectory=" $)
                        (string/replace-all "%%" "%" (string/triml (util/trim (string/slice $ 17)) "-")))
                     (util/lines text))))
  (when (and named (pos? (length named))) named))

(defn gateway-working-directory
  "The folder STATE's gateway runs in: the one its unit already names, so
  a `gateway on' or `restart' run from elsewhere never moves it; for a new
  unit, the folder this command runs in, unless that is a nodecode home,
  where the account's home folder stands in."
  [state]
  (def kept (and (= :ours (state :installed)) (unit-working-directory (state :file))))
  (cond (and kept (util/dir? kept) (not (nodecode-home-folder? kept))) kept
        (nodecode-home-folder? (os/cwd)) (or (passwd-home) (account-dir))
        (os/cwd)))

(defn gateway-unit-text
  "The unit that serves HOME's gateway under MANAGER: a systemd user unit
  or a LaunchAgent, running PROGRAM (argv words) `gateway run'."
  [&named manager home program path user-home working-directory carried]
  (def manager (or manager (service-manager)))
  (def home (string/trimr (or home (paths/home)) "/"))
  (def program (or program (organism-binary)))
  (def path (if (nil? path) (os/getenv "PATH") path))
  (def user-home (if (nil? user-home) (os/getenv "HOME") user-home))
  (def working-directory (or working-directory (os/cwd)))
  # the XDG folders set here: a gateway resolving others reads another machine
  (def carried (or carried
                   (seq [name :in ["XDG_CONFIG_HOME" "XDG_CACHE_HOME" "XDG_DATA_HOME"]
                         :let [v (os/getenv name)] :when (not (util/blank? v))]
                     [name v])))
  (def account (passwd-home))
  # USER-HOME is the gateway's HOME only when it is not the account's own
  (def own-home (and (not (util/blank? user-home))
                     (or (nil? account) (not= (string/trimr user-home "/") (string/trimr account "/")))))
  (def variables [["NODECODE_HOME" home]
                  ;(if own-home [["HOME" user-home]] [])
                  ;carried
                  ;(if (util/blank? path) [] [["PATH" path]])])
  (def out @"")
  (case manager
    # restarts 5 s after any exit, stops on SIGTERM; notify + watchdog show a stopped image
    :systemd
    (do
      (buffer/push out "# " unit-marker home "\n")
      (buffer/push out "[Unit]\nDescription=nodecode gateway (" (paths/profile-name home) ")\n")
      (buffer/push out "StartLimitIntervalSec=0\n\n")
      (buffer/push out "[Service]\nType=notify\nNotifyAccess=main\nWatchdogSec=" (string gateway-watchdog-seconds) "s\n")
      (buffer/push out "ExecStart=" (string/join (map |(unit-quoted $ :exec true) program) " ") " gateway run\n")
      # Bare, `%' doubled: systemd takes the line as the path and never unquotes it.
      (buffer/push out "WorkingDirectory=" (string/replace-all "%" "%%" (let [w (string/trimr working-directory "/")] (if (empty? w) "/" w))) "\n")
      (each [name value] variables
        (buffer/push out "Environment=" (unit-quoted (string name "=" value)) "\n"))
      (buffer/push out "Restart=always\nRestartSec=5\nKillMode=mixed\n")
      (buffer/push out "TimeoutStopSec=60\n\n")
      (buffer/push out "[Install]\nWantedBy=default.target\n"))
    # no journal under launchd: stdout and stderr go to the log; the marker is line two
    :launchd
    (let [log (gateway-log-path home)
          working (string/trimr (or (and own-home user-home) account home) "/")]
      (buffer/push out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
      # an XML comment may not hold two dashes in a row
      (buffer/push out "<!-- " unit-marker (string/replace-all "--" "- -" (string/replace-all "--" "- -" home)) " -->\n")
      (buffer/push out "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n")
      (buffer/push out "<plist version=\"1.0\">\n<dict>\n")
      (buffer/push out "  <key>Label</key><string>" (xml-escaped (gateway-label home)) "</string>\n")
      (buffer/push out "  <key>ProgramArguments</key>\n  <array>\n")
      (each word [;program "gateway" "run"]
        (buffer/push out "    <string>" (xml-escaped word) "</string>\n"))
      (buffer/push out "  </array>\n")
      (buffer/push out "  <key>EnvironmentVariables</key>\n  <dict>\n")
      (each [name value] variables
        (buffer/push out "    <key>" (xml-escaped name) "</key><string>" (xml-escaped value) "</string>\n"))
      (buffer/push out "  </dict>\n")
      (buffer/push out "  <key>WorkingDirectory</key><string>" (xml-escaped working) "</string>\n")
      (buffer/push out "  <key>RunAtLoad</key><true/>\n")
      (buffer/push out "  <key>KeepAlive</key><true/>\n")
      (buffer/push out "  <key>ThrottleInterval</key><integer>5</integer>\n")
      (buffer/push out "  <key>ExitTimeOut</key><integer>60</integer>\n")
      (buffer/push out "  <key>StandardOutPath</key><string>" (xml-escaped log) "</string>\n")
      (buffer/push out "  <key>StandardErrorPath</key><string>" (xml-escaped log) "</string>\n")
      (buffer/push out "</dict>\n</plist>\n"))
    # A Task Scheduler task (schema 1.2): at this user's logon, under the
    # user's own interactive token at least privilege -- no admin, no
    # password kept -- for as long as it runs, started again within a minute
    # of ending (a crash, a stop), hidden.  The task has no environment of its own: the home
    # rides the command line (`--home'), and the process inherits the
    # user's environment, PATH included.
    :taskscheduler
    (let [user (let [d (os/getenv "USERDOMAIN") u (or (account-name) "")]
                 (if (util/blank? d) u (string d "\\" u)))
          args (string/join (map windows-quoted ["--home" home "gateway" "run"]) " ")]
      (buffer/push out "<?xml version=\"1.0\" encoding=\"UTF-16\"?>\n")
      (buffer/push out "<!-- " unit-marker (string/replace-all "--" "- -" (string/replace-all "--" "- -" home)) " -->\n")
      (buffer/push out "<Task version=\"1.2\" xmlns=\"http://schemas.microsoft.com/windows/2004/02/mit/task\">\n")
      (buffer/push out "  <RegistrationInfo>\n    <Description>" (xml-escaped (string "nodecode gateway (" (paths/profile-name home) ")")) "</Description>\n  </RegistrationInfo>\n")
      (buffer/push out "  <Triggers>\n    <LogonTrigger>\n      <Enabled>true</Enabled>\n")
      (unless (util/blank? user) (buffer/push out "      <UserId>" (xml-escaped user) "</UserId>\n"))
      (buffer/push out "    </LogonTrigger>\n")
      # RestartOnFailure covers only a start that fails: a gateway that
      # dies is never started again by it.  A tick every minute is the
      # keep-alive -- ignored while the gateway runs (IgnoreNew), its start
      # within a minute once it has ended, as launchd's KeepAlive.
      (buffer/push out "    <TimeTrigger>\n      <StartBoundary>2000-01-01T00:00:00</StartBoundary>\n      <Enabled>true</Enabled>\n")
      (buffer/push out "      <Repetition>\n        <Interval>PT1M</Interval>\n        <StopAtDurationEnd>false</StopAtDurationEnd>\n      </Repetition>\n")
      (buffer/push out "    </TimeTrigger>\n  </Triggers>\n")
      (buffer/push out "  <Principals>\n    <Principal id=\"Author\">\n")
      (unless (util/blank? user) (buffer/push out "      <UserId>" (xml-escaped user) "</UserId>\n"))
      (buffer/push out "      <LogonType>InteractiveToken</LogonType>\n      <RunLevel>LeastPrivilege</RunLevel>\n")
      (buffer/push out "    </Principal>\n  </Principals>\n")
      (buffer/push out "  <Settings>\n")
      (buffer/push out "    <MultipleInstancesPolicy>IgnoreNew</MultipleInstancesPolicy>\n")
      (buffer/push out "    <DisallowStartIfOnBatteries>false</DisallowStartIfOnBatteries>\n")
      (buffer/push out "    <StopIfGoingOnBatteries>false</StopIfGoingOnBatteries>\n")
      (buffer/push out "    <AllowHardTerminate>true</AllowHardTerminate>\n")
      (buffer/push out "    <StartWhenAvailable>true</StartWhenAvailable>\n")
      (buffer/push out "    <IdleSettings>\n      <StopOnIdleEnd>false</StopOnIdleEnd>\n      <RestartOnIdle>false</RestartOnIdle>\n    </IdleSettings>\n")
      (buffer/push out "    <AllowStartOnDemand>true</AllowStartOnDemand>\n")
      (buffer/push out "    <Enabled>true</Enabled>\n    <Hidden>true</Hidden>\n")
      (buffer/push out "    <ExecutionTimeLimit>PT0S</ExecutionTimeLimit>\n    <Priority>7</Priority>\n")
      (buffer/push out "    <RestartOnFailure>\n      <Interval>PT1M</Interval>\n      <Count>999</Count>\n    </RestartOnFailure>\n")
      (buffer/push out "  </Settings>\n")
      (buffer/push out "  <Actions Context=\"Author\">\n    <Exec>\n")
      (buffer/push out "      <Command>" (xml-escaped (first program)) "</Command>\n")
      (buffer/push out "      <Arguments>" (xml-escaped (string/join [;(map windows-quoted (array/slice program 1)) args] " ")) "</Arguments>\n")
      (buffer/push out "      <WorkingDirectory>" (xml-escaped (string/trimr working-directory "/\\")) "</WorkingDirectory>\n")
      (buffer/push out "    </Exec>\n  </Actions>\n</Task>\n"))
    (error (string "no unit for the service manager " manager)))
  (string out))

# ------------------------------------------------------------------ the state

(defn linger-state
  "true when logind keeps USER's systemd instance running with no session
  open, false when it does not, :unknown when loginctl cannot say."
  [&opt user]
  (def user (or user (account-name)))
  (cond (not= :systemd (service-manager)) false
        (nil? user) :unknown
        (let [r (unit-run "loginctl" "show-user" user "--property=Linger")]
          (cond (= 0 (r :code)) (truthy? (string/find "Linger=yes" (r :out)))
                # No session and no linger: logind holds no record of USER.
                (string/find "not logged in or lingering" (or (r :err) "")) false
                :unknown))))

(defn gateway-off-path [&opt home] (util/path-join (or home (paths/home)) "gateway-off"))

(defn gateway-off?
  "Whether the operator turned HOME's gateway off: then nothing but the
  operator's own `gateway on' turns it back on."
  [&opt home]
  (util/file? (gateway-off-path home)))

(defn- home-store-path [home] (util/path-join home "history.jsonl"))

(defn process-cgroup
  "The control group PID (default this process) sits in, as systemd spells
  a unit's ControlGroup, or nil where there is none to read."
  [&opt pid]
  (some (fn [line]
          (def parts (string/split ":" line))
          (when (and (>= (length parts) 3) (or (= "0" (parts 0)) (= "name=systemd" (parts 1))))
            (string/join (array/slice parts 2) ":")))
        (util/lines (or (util/slurp-or (string "/proc/" (or pid "self") "/cgroup")) ""))))

(def task-never-ran "The last result of a task that has not run yet (SCHED_S_TASK_HAS_NOT_RUN)." 0x41303)
(def task-running "The last result of a task running now (SCHED_S_TASK_RUNNING)." 0x41301)
(def task-terminated "The last result of a task its Stop ended (SCHED_S_TASK_TERMINATED)." 0x41306)

(defn gateway-pid-path
  "Where a task's `gateway run' notes its own pid: the Task Scheduler names
  only its engine's process (IRunningTask's EnginePID), not the program
  the task runs."
  [&opt home]
  (util/path-join (or home (paths/home)) "gateway.pid"))

(defn note-gateway-pid
  "Note this process as HOME's running gateway (gateway-pid-path)."
  [&opt home]
  (try (util/write-atomic (gateway-pid-path home) (string (os/getpid) "\n")) ([_] nil)))

(defn- noted-gateway-pid [home]
  (when-let [pid (scan-number (util/trim (or (util/slurp-or (gateway-pid-path home)) "")))]
    (when (util/pid-live? pid) pid)))

(defn task-state-into
  "STATE with what the Task Scheduler says of its task (sys/task-state), in
  systemd's words: the task is the unit, its logon trigger the login, a
  run with a failing result failed.  HOME's noted gateway pid stands for
  the task's process (gateway-pid-path)."
  [state &opt home]
  (def [ok t] (protect (sys/task-state (state :unit))))
  (cond
    (not ok)
    (put state :reason (string "the Task Scheduler could not be reached (" t ") — `nodecode serve' in a terminal you keep open runs the organism headless"))
    (nil? t)
    (merge-into state {:supported true :enabled false :active "inactive" :sub "dead" :linger false})
    (let [running (= :running (t :state))
          last (t :last-result)
          failed (and (not running) (not (index-of last [0 task-never-ran task-running task-terminated])))]
      (merge-into state {:supported true :enabled (t :enabled)
                         :active (cond running "active" failed "failed" "inactive")
                         :sub (if running "running" "dead")
                         :result (when failed (string/format "exit 0x%x" last))
                         :main-pid (when running (or (and home (noted-gateway-pid home)) (first (t :pids))))
                         # A task under the interactive token ends at logoff.
                         :linger false})))
  state)

(defn gateway-state
  "HOME's gateway as the operating system and the store report it now: a
  table of :unit :file :supported :reason :installed :enabled :active :sub
  :result :main-pid :owner-pid :owner-port :linger :off :cgroup."
  [&opt home]
  (def home (string/trimr (or home (paths/home)) "/"))
  (def file (gateway-unit-path home))
  (def state @{:unit (gateway-unit-name home) :file file :supported false
               :installed (unit-file-owner file) :off (gateway-off? home) :linger :unknown})
  (def sp (home-store-path home))
  (when (store/owned-elsewhere? sp)
    (def owner (or (store/read-owner sp) {}))
    (put state :owner-pid (get owner "pid"))
    (put state :owner-port (get owner "port")))
  (unless file (put state :reason (platform-reason)) (break state))
  (def manager (service-manager))
  (when (= :taskscheduler manager) (break (task-state-into state home)))
  (def r (if (= :launchd manager)
           (manager-run "print" (launchd-target (state :unit)))
           (manager-run "show" (state :unit)
                        "--property=LoadState,ActiveState,SubState,UnitFileState,Result,MainPID,ControlGroup")))
  (def out (if (= 0 (r :code)) (r :out) ""))
  (defn field [name]
    (some (fn [line]
            (when-let [eq (string/find "=" line)]
              (when (= name (util/trim (string/slice line 0 eq)))
                (string/trim (string/slice line (inc eq)) " \t\r"))))
          (util/lines out)))
  (put state :reason
       (cond
         (= :missing (r :code))
         (string ((r :argv) 0) " is not installed, and the background gateway runs under " manager)
         (and (= :systemd manager) (not= 0 (r :code)))
         (let [line (answer-line (r :err) (r :out))]
           (string "systemd has no user manager to talk to here" (if line (string " (" line ")") "")
                   " — `sudo loginctl enable-linger " (account-name) "' starts one"))
         (and (= :systemd manager) (not (string/find "=" out)))
         (string "`" (string/join (array/slice (r :argv) 0 (min 4 (length (r :argv)))) " ")
                 "' printed nothing readable — `nodecode serve' in a terminal you keep open runs the organism headless")))
  (unless (state :reason)
    (def [enabled active sub result pid cgroup]
      (if (= :systemd manager)
        [(= "enabled" (field "UnitFileState")) (field "ActiveState") (field "SubState")
         (let [x (field "Result")] (unless (index-of x [nil "" "success"]) x))
         (field "MainPID")
         (let [g (field "ControlGroup")] (unless (util/blank? g) g))]
        # launchd's answer in systemd's words; an agent launchd holds starts at login
        (let [word (field "state") exit (field "last exit code")]
          [(= 0 (r :code))
           (if (= word "running") "active" "inactive")
           (cond (= word "running") "running"
                 (index-of word ["waiting" "spawn scheduled"]) "auto-restart"
                 "dead")
           (when (and exit (not (index-of exit ["0" "(never exited)"]))) (string "exit " exit))
           (field "pid")
           nil])))
    (def pid (scan-number (or pid "")))
    (merge-into state {:supported true :enabled enabled :active active :sub sub :result result
                       :main-pid (when (and pid (pos? pid)) pid) :cgroup cgroup
                       :linger (linger-state)}))
  state)

(defn gateway-installed?
  "Whether HOME's gateway is on: its unit file is there, and nodecode
  wrote it.  One file read, no process spawned."
  [&opt home]
  (= :ours (unit-file-owner (gateway-unit-path home))))

(defn- process-lineage
  "PID and every process it descends from, nearest first, off ps (on
  Windows the process table's own parents, sys/process-parents)."
  [pid]
  (def r (unless util/windows? (try (util/run ["ps" "-axo" "pid=,ppid="]) ([_] nil))))
  (def parents (if util/windows? (table ;(kvs (or (try (sys/process-parents) ([_] nil)) {}))) @{}))
  (when (and r (zero? (r :code)))
    (each line (util/lines (r :out))
      (def [a b] (map scan-number (filter |(not (empty? $)) (string/split " " (util/trim line)))))
      (when (and a b) (put parents a b))))
  (def out @[])
  (var p pid)
  (while (and p (< (length out) 256))
    (array/push out p)
    (if (<= p (if util/windows? 0 1)) (break))
    (def up (parents p))
    # Windows reuses pids: a parent that is its own ancestor ends the walk.
    (when (index-of up out) (break))
    (set p up))
  out)

(defn inside-gateway?
  "Whether this process runs inside STATE's gateway, so that the stop which
  ends the gateway ends it too: in the unit's control group under systemd,
  else the gateway's own process or one descended from it."
  [state]
  (def group (state :cgroup))
  (def own (process-cgroup))
  (cond (and group own) (or (= own group) (string/has-prefix? (string group "/") own))
        (state :main-pid) (truthy? (index-of (state :main-pid) (process-lineage (os/getpid))))
        false))

(defn- refuse-from-inside [state home verb]
  (when (inside-gateway? state)
    (error (string "this process runs inside " (state :unit) ", the gateway it would " verb " (home " home
                   "), and the " verb " would end this process part way: nothing was done. A script meant for "
                   "another home sets NODECODE_HOME for it first; --force " verb "s this gateway anyway"))))

# ------------------------------------------------------------ on, off, restart

(defn write-unit
  "FILE holding TEXT, written through a hidden sibling and a rename, and
  only when it holds anything else.  => true when it was written."
  [file text]
  (unless (= text (util/slurp-or file))
    (util/mkdirp (util/dirname file))
    (def tmp (util/path-join (util/dirname file) (string ".nodecode-unit-" (os/getpid) ".tmp")))
    (spit tmp text)
    (util/rename-over tmp file)
    true))

(defn gateway-serving? "Whether STATE's gateway is the store's owner." [state]
  (and (state :owner-pid) (= (state :owner-pid) (state :main-pid))))

(def stop-wait-seconds "How long a stop waits for the organism to let go of the store before it ends it." 20)

(defn- store-free-within [home seconds]
  (def sp (home-store-path home))
  (def deadline (+ (os/clock :monotonic) seconds))
  (while (and (store/owned-elsewhere? sp) (< (os/clock :monotonic) deadline)) (ev/sleep 0.2))
  (not (store/owned-elsewhere? sp)))

(defn stop-organism
  "Stop the organism serving HOME on Windows, whatever started it: its stop
  event set (it shuts down as on SIGTERM), else -- an organism that holds
  none -- the shutdown command over its connection (SEND, (fn [] ...) ->
  whether it was sent), and once STOP-WAIT-SECONDS pass with the store
  still held, its process ended.  => :stopped, :ended or :not-running."
  [&named home send]
  (def home (or home (paths/home)))
  (def sp (home-store-path home))
  (cond
    (not (store/owned-elsewhere? sp)) :not-running
    (or (sys/stop-event-set (stop-event-name home)) (and send (send)))
    (if (store-free-within home stop-wait-seconds) :stopped
      (do (when-let [pid (get (store/read-owner sp) "pid")] (try (sys/pid-kill-tree pid) ([_] nil)))
        (store-free-within home 5)
        :ended))
    (do (when-let [pid (get (store/read-owner sp) "pid")] (try (sys/pid-kill-tree pid) ([_] nil)))
      (store-free-within home 5)
      :ended)))

(defn- stop-task
  "The task's process stopped: the organism by its stop event when it is
  the one serving HOME (a clean shutdown, the store let go), then the task
  ended -- a gateway still waiting for a shell's organism to let go holds
  nothing to save."
  [home state]
  (when (and state (gateway-serving? state)) (stop-organism :home home))
  (try (sys/task-control (state :unit) :stop) ([_] nil)))

(defn- require-supported [state] (unless (state :supported) (error (state :reason))) state)

(defn gateway-on
  "Run HOME's gateway in the background from now on and at every login:
  write its unit -- again whenever what it would run has changed -- have
  the service manager run it, and on Linux ask logind to keep it running
  after a logout.  AUTO is a cell asking (keep-running), not the operator:
  it answers :off, touching nothing, once the operator turned the gateway
  off, and leaves a gateway that is already on as it is.  => the state
  after, or :off."
  [&named home auto program]
  (def home (string/trimr (or home (paths/home)) "/"))
  (def state (require-supported (gateway-state home)))
  (when (= :foreign (state :installed))
    (error (string (state :file) " is a unit nodecode did not write, so it stays as it is; "
                   "move it aside, then turn the gateway on again")))
  (cond
    (and auto (state :off)) :off
    (and auto (= :ours (state :installed))) state
    (do
      (def program (or program (organism-binary)))
      (unless program
        (error "this process is not the nodecode executable, so there is no binary for the unit to run"))
      (def text (gateway-unit-text :home home :program program
                                   :working-directory (gateway-working-directory state)))
      (case (service-manager)
        :systemd
        (do (when (write-unit (state :file) text) (manager-or-fail "daemon-reload"))
          (manager-or-fail "enable" "--now" (state :unit)))
        :taskscheduler
        (do (util/mkdirp (util/dirname (state :file)))
          (when (or (write-unit (state :file) text) (not (state :enabled)))
            (sys/task-register (state :unit) text))
          (sys/task-control (state :unit) :enable)
          (unless (= "active" ((gateway-state home) :active))
            (sys/task-control (state :unit) :run)))
        :launchd
        (do
          # launchd opens its log file but never makes the folder
          (util/mkdirp (util/dirname (gateway-log-path home)))
          (def loaded (agent-loaded? (state :unit)))
          (def written (write-unit (state :file) text))
          (when (and loaded written) (boot-out-agent (state :unit) 20))
          (manager-run "enable" (launchd-target (state :unit)))
          (unless (and loaded (not written))
            (manager-or-fail "bootstrap" (launchd-domain) (state :file)))
          (manager-run "kickstart" (launchd-target (state :unit)))))
      (try (os/rm (gateway-off-path home)) ([_] nil))
      # logind keeps the account's systemd up with no session: polkit grants most accounts that
      (def user (account-name))
      (when (and (= :systemd (service-manager)) user (not= true (linger-state user)))
        (unit-run "loginctl" "enable-linger" user))
      (gateway-state home))))

(defn gateway-off
  "Stop HOME's gateway and take it out of every login: its unit disabled,
  its file removed, then its process stopped.  Under MARK (the default) --
  the operator's off -- the home keeps a note of it, and no cell turns the
  gateway back on.  A unit nodecode did not write is left alone.  Refused
  from inside that gateway unless FORCE.  => the state after."
  [&named home mark force]
  (def home (string/trimr (or home (paths/home)) "/"))
  (def mark (if (nil? mark) true mark))
  (def unit (gateway-unit-name home))
  (def file (gateway-unit-path home))
  (def ours (= :ours (unit-file-owner file)))
  (def state (and ours (gateway-state home)))
  (when (and ours (not force)) (refuse-from-inside state home "stop"))
  (when mark
    (spit (gateway-off-path home) (string "turned off at " (util/iso-time) "\n")))
  (when ours
    (case (service-manager)
      :systemd
      (do (manager-run "disable" unit)
        (os/rm file)
        # the stop runs on the unit as loaded, KillMode=mixed included
        (manager-or-fail "stop" unit)
        (manager-run "daemon-reload")
        (manager-run "reset-failed" unit))
      :taskscheduler
      (do (try (sys/task-control unit :disable) ([_] nil))
        (os/rm file)
        (stop-task home state)
        (sys/task-delete unit))
      :launchd
      (do (os/rm file)
        (def r (manager-run "bootout" (launchd-target unit)))
        (unless (or (= 0 (r :code)) (not (agent-loaded? unit)))
          (def line (answer-line (r :err) (r :out)))
          (error (string (string/join (r :argv) " ") " failed" (if line (string ": " line) "")))))))
  (gateway-state home))

(defn gateway-restart
  "Restart HOME's gateway on what its unit would run now: the unit
  rewritten first when that changed -- an update moved the binary, the PATH
  moved.  Refused while the gateway is off, and from inside it unless
  FORCE.  => the state after."
  [&named home program force]
  (def home (string/trimr (or home (paths/home)) "/"))
  (def state (require-supported (gateway-state home)))
  (unless (= :ours (state :installed)) (error "the gateway is off; `gateway on' starts it"))
  (unless force (refuse-from-inside state home "restart"))
  (def program (or program (organism-binary)))
  (def text (and program (gateway-unit-text :home home :program program
                                            :working-directory (gateway-working-directory state))))
  (case (service-manager)
    :systemd
    (do (when (and text (write-unit (state :file) text)) (manager-or-fail "daemon-reload"))
      (manager-or-fail "restart" (state :unit)))
    :taskscheduler
    (do (when (and text (write-unit (state :file) text)) (sys/task-register (state :unit) text))
      (stop-task home state)
      (sys/task-control (state :unit) :run))
    :launchd
    (if (and text (write-unit (state :file) text))
      (do (boot-out-agent (state :unit) 20)
        (manager-or-fail "bootstrap" (launchd-domain) (state :file)))
      (manager-or-fail "kickstart" "-k" (launchd-target (state :unit)))))
  (gateway-state home))

(defn gateway-start-argv
  "The command that asks the service manager to start HOME's gateway."
  [&opt home]
  (case (service-manager)
    :systemd ["systemctl" "--user" "start" (gateway-unit-name home)]
    :launchd ["launchctl" "kickstart" (launchd-target (gateway-unit-name home))]
    nil))

(defn gateway-log-argv
  "The command that reads HOME's gateway log under systemd -- journalctl:
  the last LINES, and under FOLLOW everything after them as it comes.  nil
  under launchd and the Task Scheduler, whose log is a file this process
  reads itself (`log-tail`, `follow-log`), no tail(1) needed."
  [&named home lines follow]
  (def lines (string (or lines 60)))
  (case (service-manager)
    :systemd ["journalctl" "--user" "--unit" (gateway-unit-name home) "--lines" lines "--output" "short-iso"
              ;(if follow ["--follow"] ["--no-pager"])]
    nil))

(def- log-tail-window "The most of a log's end read for its last lines." (* 256 1024))

(defn log-tail
  "The last LINES lines of the file at PATH (its last 256 KiB at most),
  read in this process; nil when there is no file."
  [path lines]
  (when-let [f (try (file/open path :rb) ([_] nil))]
    (defer (file/close f)
      (def size (or (util/file-length path) 0))
      (file/seek f :set (max 0 (- size log-tail-window)))
      (def text (string/replace-all "\r\n" "\n" (string (or (file/read f :all) ""))))
      (def ls (util/lines (string/trimr text "\n")))
      (string/join (array/slice ls (max 0 (- (length ls) lines))) "\n"))))

(def follow-poll-seconds "How often a followed log is looked at." 0.25)

(defn follow-log
  "Print the last LINES of the file at PATH, then whatever is appended to
  it as it comes -- tail -F in this process: a file cut shorter (a new
  log) is read again from its start, one not there yet is waited for.
  Runs until the process is ended, or while KEEP-GOING (fn [] ...) says
  so; WRITE (default prin and flush) takes each piece."
  [path &named lines keep-going write]
  (def write (or write (fn [text] (prin text) (flush))))
  (def keep-going (or keep-going (fn [] true)))
  (var at 0)
  (when-let [first-text (log-tail path (or lines 60))]
    (unless (empty? first-text) (write (string first-text "\n")))
    (set at (or (util/file-length path) 0)))
  (while (keep-going)
    (def size (util/file-length path))
    (cond
      (nil? size) (set at 0)
      (< size at) (set at 0)
      (> size at)
      (when-let [f (try (file/open path :rb) ([_] nil))]
        (defer (file/close f)
          (file/seek f :set at)
          (def piece (file/read f (- size at)))
          (when piece
            (+= at (length piece))
            (write (string/replace-all "\r\n" "\n" (string piece)))))))
    (ev/sleep follow-poll-seconds)))

(defn gateway-log-text
  "The last LINES of HOME's gateway log."
  [&named home lines]
  (unless (gateway-unit-path home) (error (platform-reason)))
  (def text
    (if-let [argv (gateway-log-argv :home home :lines lines)]
      (let [r (unit-run ;argv)]
        (unless (= 0 (r :code))
          (def line (answer-line (r :err) (r :out)))
          (error (string (argv 0) " could not read the gateway's log" (if line (string ": " line) ""))))
        (string/trimr (r :out) " \n"))
      (log-tail (gateway-log-path home) (or lines 60))))
  (if (util/blank? text) (string (gateway-unit-name home) " has written no log yet") text))

# ------------------------------------------------------------ the shells' text


(defn gateway-command-name
  "The CLI command for HOME's gateway: `nodecode gateway` for the default
  home, `nodecode -p NAME gateway` for a named profile."
  [&opt home]
  (def home (or home (paths/home)))
  (if (profile-named? home) (string "nodecode -p " (util/basename (string/trimr home "/")) " gateway") "nodecode gateway"))

(defn- hint [command verb] (string "`" command " " verb "`"))

(defn gateway-summary
  "The report's first line: where STATE's gateway stands, and the one thing
  to do about it when there is one."
  [state &named command]
  (def command (or command "nodecode gateway"))
  (cond
    (not (state :supported)) (string "unavailable — " (state :reason))
    (= :foreign (state :installed))
    (string "off — " (state :file) " is a unit nodecode did not write, and it is left alone")
    (not= :ours (state :installed))
    (string "off" (if (state :off) " (you turned it off)" "") " — nothing keeps this organism running once "
            "its last shell closes; " (hint command "on") " runs it in the background, and at every login")
    (= "failed" (state :active))
    (string "on, but it failed" (if (state :result) (string " (" (state :result) ")") "") " — "
            (hint command "logs") " says why, " (hint command "restart") " tries again")
    (= "auto-restart" (state :sub))
    (string "on, restarting after it exited" (if (state :result) (string " (" (state :result) ")") "") " — "
            (hint command "logs") " says why")
    (index-of (state :active) ["inactive" "deactivating"])
    (string "on, but stopped — " (hint command "restart") " starts it")
    (gateway-serving? state)
    (string "on — serving: pid " (state :owner-pid) (if (state :owner-port) (string ", port " (state :owner-port)) ""))
    (state :owner-pid)
    (string "on — waiting: pid " (state :owner-pid) " runs the organism now, and the gateway takes it over "
            "when that closes")
    (string "on — starting" (if (state :main-pid) (string " (pid " (state :main-pid) ")") ""))))

(defn gateway-report
  "STATE as the text a shell prints: where the gateway stands, whether it
  starts at login and outlives a logout, and its unit."
  [state &named command]
  (def command (or command "nodecode gateway"))
  (def rows @[["gateway" (gateway-summary state :command command)]])
  (when (= :ours (state :installed))
    (array/push rows
                ["login"
                 (cond (not (state :enabled)) (string "does not start at login — " (hint command "on") " makes it")
                       (= :launchd (service-manager))
                       "starts when you log in, and stops when you log out — an agent lives in your login session"
                       (= :taskscheduler (service-manager))
                       "starts when you log in, and stops when you log out — a task runs under your logon"
                       (= true (state :linger)) "starts at every login, and keeps running after you log out"
                       (= false (state :linger))
                       (string "starts at every login, and stops when you log out — `sudo loginctl enable-linger "
                               (account-name) "` keeps it running")
                       "starts at every login")])
    (array/push rows [(case (service-manager) :launchd "agent" :taskscheduler "task" "unit")
                      (string (state :unit) " — `" command " logs` reads its log")]))
  (def width (max ;(map |(length ($ 0)) rows)))
  (string/join (map (fn [[head text]] (string head (string/repeat " " (- width (length head))) "  " text)) rows) "\n"))

# ------------------------------------------------------------ the verbs

(def gateway-verbs
  "The gateway verbs, in help's order: what `nodecode gateway' reads, what
  its help prints, what a mistyped verb is matched against (upstream's
  *gateway-verbs*, with this port's `stop')."
  [(verbs/make-verb "status" "whether it runs, what it serves, whether it starts at login"
                    :detail "What the command prints with no verb: serving, waiting for a shell to close, starting, stopped or failed; its pid and port; whether it starts at login and keeps running after a logout.")
   (verbs/make-verb "setup" "connect a bot to it: Discord, Telegram, Slack" :arguments "[CHANNEL]"
                    :detail "Opens the shell straight on a sheet that sets one channel up step by step (in a shell already open, /gateway's Set up rows), over the organism serving this home. It switches the channel's cell on, keeps the pasted bot token in a 0600 file in this home's secrets folder (or names the environment variable that holds it) and checks it against the platform, has the rooms and people it answers picked, and starts the channel. CHANNEL skips the choice: `setup discord'. Open it again to change one.")
   (verbs/make-verb "on" "run it in the background from now on, and at every login"
                    :detail "Writes the unit the operating system runs — a systemd user unit on Linux, a LaunchAgent on macOS, a Task Scheduler task of your own on Windows (no admin); nodecode-gateway, nodecode-gateway-NAME for a profile — enables and starts it, and on Linux asks logind to keep it running after you log out. While a shell runs the organism the gateway waits, and takes over when that shell closes; every shell opened after attaches to it.")
   (verbs/make-verb "off" "stop it, and stop starting it at login" :arguments "[--force]"
                    :detail "Disables and stops the unit and removes it; nothing turns it back on by itself after that. A shell attached to it takes the organism over. Run from inside the gateway it would stop (an agent's tool shell, a script that shell started) it refuses, since the stop would end it part way; --force stops it anyway.")
   (verbs/make-verb "restart" "restart it on this build, with the config as it is now" :arguments "[--force]"
                    :detail "Rewrites the unit first when the binary or PATH it runs has changed, then restarts it. Run from inside that gateway it refuses, since the restart would end it part way; --force restarts it anyway.")
   (verbs/make-verb "logs" "its recent log" :arguments "[--follow]"
                    :detail "The last 60 lines of its journal on Linux, of its log file on macOS and Windows; --follow, on the command line, keeps printing.")
   (verbs/make-verb "run" "the gateway in the foreground: what the unit runs"
                    :detail "Serves this home's organism headless until stopped. While another process owns the store it waits, and takes the organism over when that one lets go.")
   (verbs/make-verb "stop" "stop the organism serving this home, whatever started it"
                    :detail "Asks the organism that owns this home's store to shut down; says `not running' when none does. A gateway that is on starts again at its unit's next start; `off' stops it for good.")
   (verbs/make-verb "help" "this text, or one verb's" :arguments "[VERB]")])

(defn gateway-usage
  "The gateway verbs' help: COMMAND's usage line and the verbs' list TEXT."
  [command text]
  (string "usage: " command " [VERB]\n\nThe gateway is this home's organism kept running by the operating system: in the background, at every login, after a crash. With no verb, "
          command " says where it stands.\n\nverbs\n" text))

(defn read-gateway-words
  "WORDS, the words after `gateway', read against gateway-verbs:
  [:help TEXT], [:refused DETAIL] or [:verb NAME REST]."
  [words &named command]
  (verbs/read-verbs words gateway-verbs :usage gateway-usage :noun "gateway verb"
                    :default "status" :command (or command "nodecode gateway")))

(defn gateway-help
  "The gateway verbs' help for WORDS (`help [VERB]'), or a refusal raised."
  [words &named command]
  (def [kind text] (read-gateway-words words :command command))
  (if (= kind :help) text (error text)))
