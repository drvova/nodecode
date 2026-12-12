# test-background.janet -- the background gateway: the systemd unit and
# the LaunchAgent as background.janet writes them, their names, on, off and
# restart against a scripted systemctl, launchctl and loginctl on PATH, the
# notify socket, and keep-running's ask.  Cases follow upstream
# test/gateway/background-test.lisp where the Janet port makes the same
# claim.  Hermetic: a scratch HOME, stubs on PATH, no real service manager.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/paths)
(import /nodecode/organism)
(import /nodecode/background :as bg)

(def scratch (scratch-home "background"))
(def fake-home (util/path-join scratch "acct"))
(util/mkdirp fake-home)
(def stubs (util/path-join scratch "stubs"))
(def calls (util/path-join scratch "calls.log"))
(util/mkdirp stubs)

(defn stub
  "A program NAME on the stubs' PATH that logs its argv to calls.log and
  answers what BODY (sh) prints."
  [name body]
  (def p (util/path-join stubs name))
  (spit p (string "#!/bin/sh\necho \"" name " $*\" >> " calls "\n" body "\n"))
  (os/chmod p 8r755))

# systemctl answers `show' from a state file the test writes; anything else succeeds.
(def show-file (util/path-join scratch "show.txt"))
(stub "systemctl" (string "case \"$2\" in show) cat " show-file ";; esac\nexit 0"))
(stub "loginctl" "case \"$1\" in show-user) echo Linger=no;; esac\nexit 0")
(stub "journalctl" "echo 'Dec 11 gateway ready'")
# launchctl: an agent is loaded while loaded.flag stands.
(def loaded-flag (util/path-join scratch "loaded.flag"))
(stub "launchctl" (string "case \"$1\" in\n"
                          "  print) [ -f " loaded-flag " ] && { echo 'state = running'; echo 'pid = 4242'; exit 0; }; exit 113;;\n"
                          "  bootstrap) touch " loaded-flag ";;\n"
                          "  bootout) rm -f " loaded-flag ";;\n"
                          "esac\nexit 0"))

(def stub-path (string stubs ":" (os/getenv "PATH")))
(defn calls-said [] (filter |(not (empty? $)) (util/lines (or (util/slurp-or calls) ""))))
(defn clear-calls [] (spit calls ""))

(defn env-around
  "Run F with the env VARS set, then put them back."
  [vars f]
  (def old (seq [[k _] :pairs vars] [k (os/getenv k)]))
  (eachp [k v] vars (os/setenv k v))
  (defer (each [k v] old (os/setenv k v)) (f)))

# ------------------------------------------------------------ the text

(deftest "background: the systemd unit, as upstream writes it"
  (def home (util/path-join fake-home ".nodecode"))
  (set bg/account-home "/home/someone")
  (env-around {"NODECODE_SERVICE_MANAGER" "systemd" "HOME" fake-home}
    (fn []
      (def text (bg/gateway-unit-text :home home :program ["/opt/nc/v1/nodecode"] :path "/usr/bin:/bin"
                                      :user-home fake-home :working-directory "/work/100%"
                                      :carried [["XDG_CONFIG_HOME" "/x/cfg"]]))
      (check (= text
                (string "# nodecode gateway: " home "\n"
                        "[Unit]\nDescription=nodecode gateway (default)\nStartLimitIntervalSec=0\n\n"
                        "[Service]\nType=notify\nNotifyAccess=main\nWatchdogSec=30s\n"
                        "ExecStart=\"/opt/nc/v1/nodecode\" gateway run\n"
                        "WorkingDirectory=/work/100%%\n"
                        "Environment=\"NODECODE_HOME=" home "\"\n"
                        "Environment=\"HOME=" fake-home "\"\n"
                        "Environment=\"XDG_CONFIG_HOME=/x/cfg\"\n"
                        "Environment=\"PATH=/usr/bin:/bin\"\n"
                        "Restart=always\nRestartSec=5\nKillMode=mixed\nTimeoutStopSec=60\n\n"
                        "[Install]\nWantedBy=default.target\n"))
             text)
      (check (= home (bg/unit-file-home (do (spit (util/path-join scratch "u.service") text)
                                            (util/path-join scratch "u.service"))))
             "the unit names the home it serves")
      # The account's own HOME is not repeated.
      (check (not (string/find "Environment=\"HOME=" (bg/gateway-unit-text :home home :program ["/n"] :user-home "/home/someone")))
             "no HOME for the account's own")))
  (set bg/account-home nil)
  (check (= `"a\"b%%c$$d\\"` (bg/unit-quoted `a"b%c$d\` :exec true)) "quoted for ExecStart")
  (check (= `"a\"b%%c$d\\"` (bg/unit-quoted `a"b%c$d\`)) "Environment keeps $")
  (check (= `a"b%c$d\` (bg/unit-unquoted (bg/unit-quoted `a"b%c$d\`))) "read back"))

(deftest "background: the LaunchAgent, as upstream writes it, the executable in the launcher's place"
  (def home (util/path-join fake-home ".nodecode"))
  (set bg/account-home "/Users/someone")
  (env-around {"NODECODE_SERVICE_MANAGER" "launchd" "HOME" fake-home}
    (fn []
      (def lbl (bg/gateway-label home))
      (def text (bg/gateway-unit-text :home home :program ["/opt/nc/nodecode"] :path "/usr/bin"
                                      :user-home "/Users/someone" :carried []))
      (check (= text
                (string "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
                        "<!-- nodecode gateway: " home " -->\n"
                        "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
                        "<plist version=\"1.0\">\n<dict>\n"
                        "  <key>Label</key><string>" lbl "</string>\n"
                        "  <key>ProgramArguments</key>\n  <array>\n"
                        "    <string>/opt/nc/nodecode</string>\n    <string>gateway</string>\n    <string>run</string>\n"
                        "  </array>\n"
                        "  <key>EnvironmentVariables</key>\n  <dict>\n"
                        "    <key>NODECODE_HOME</key><string>" home "</string>\n"
                        "    <key>PATH</key><string>/usr/bin</string>\n"
                        "  </dict>\n"
                        "  <key>WorkingDirectory</key><string>/Users/someone</string>\n"
                        "  <key>RunAtLoad</key><true/>\n  <key>KeepAlive</key><true/>\n"
                        "  <key>ThrottleInterval</key><integer>5</integer>\n"
                        "  <key>ExitTimeOut</key><integer>60</integer>\n"
                        "  <key>StandardOutPath</key><string>" fake-home "/Library/Logs/nodecode/" lbl ".log</string>\n"
                        "  <key>StandardErrorPath</key><string>" fake-home "/Library/Logs/nodecode/" lbl ".log</string>\n"
                        "</dict>\n</plist>\n"))
             text)
      (check (string/find "<!-- nodecode gateway: /a- - -b -->" (bg/gateway-unit-text :home "/a---b" :program ["/n"] :carried []))
             "no two dashes in the comment")
      (check (= "x&amp;y&lt;z" (bg/xml-escaped "x&y<z")) "escaped")))
  (set bg/account-home nil))

(deftest "background: each home's name, the account's and a borrowed $HOME's"
  (set bg/account-home fake-home)
  (env-around {"NODECODE_SERVICE_MANAGER" "systemd" "HOME" fake-home}
    (fn []
      (check (= "nodecode-gateway" (bg/gateway-own-label (paths/default-home))) "the default home")
      (check (= "nodecode-gateway-work" (bg/gateway-own-label (util/path-join (paths/profiles-dir) "work"))) "a profile")
      (def other (bg/gateway-own-label "/srv/elsewhere"))
      (check (and (string/has-prefix? "nodecode-gateway-" other) (= 25 (length other))) "any other home: a digest")
      (check (bg/gateway-by-default? (paths/default-home)) "the default home is on by default")
      (check (not (bg/gateway-by-default? "/srv/elsewhere")) "a scratch home is not")
      (check (= "nodecode-gateway.service" (bg/gateway-unit-name (paths/default-home))) "systemd's suffix")
      (check (= (util/path-join fake-home ".config" "systemd" "user" "nodecode-gateway.service")
                (bg/gateway-unit-path (paths/default-home))) "under ~/.config/systemd/user")))
  # A borrowed $HOME never takes the account's own name.
  (set bg/account-home "/home/someone-else")
  (env-around {"NODECODE_SERVICE_MANAGER" "systemd" "HOME" fake-home}
    (fn [] (check (not= "nodecode-gateway" (bg/gateway-own-label (paths/default-home))) "a borrowed HOME's default home")))
  (set bg/account-home nil)
  (env-around {"NODECODE_SERVICE_MANAGER" "none"}
    (fn [] (check (nil? (bg/gateway-unit-path)) "no service manager, no unit")
      (check (string/find "unavailable" (bg/gateway-summary (bg/gateway-state))) "the state says so"))))

# ------------------------------------------------------------ on, off, restart

(unless (not-on-windows "background: `gateway on', status, restart, off and on again over a scripted systemctl"
                        "it drives sh scripts standing in for systemctl; upstream's background gateway has no Windows arm")
  (deftest "background: `gateway on', status, restart, off and on again over a scripted systemctl"
    (def home (util/path-join fake-home ".nodecode"))
    (util/mkdirp home)
    (def env (merge (os/environ) {"HOME" fake-home "NODECODE_HOME" home "PATH" stub-path
                                  "NODECODE_SERVICE_MANAGER" "systemd" "XDG_CONFIG_HOME" ""}))
    (defn nc [& args] (util/run [;(bin) ;args] :env env :cwd scratch))
    (spit show-file "LoadState=not-found\nActiveState=inactive\nSubState=dead\nUnitFileState=\nResult=success\nMainPID=0\nControlGroup=\n")
    (clear-calls)
    (def st (nc "gateway" "status"))
    (check (= 0 (st :code)) (st :err))
    (check (string/find "off — nothing keeps this organism running" (st :out)) (st :out))
    (clear-calls)
    (def on (nc "gateway" "on"))
    (check (= 0 (on :code)) (on :err))
    (check (string/find "the gateway is on" (on :out)) (on :out))
    (def units (os/dir (util/path-join fake-home ".config" "systemd" "user")))
    (check (= 1 (length units)) "one unit written")
    (def unit (first units))
    (check (string/has-prefix? "nodecode-gateway-" unit) "a borrowed HOME's unit: a name of its own")
    (def text (slurp (util/path-join fake-home ".config" "systemd" "user" unit)))
    (check (string/find (string "ExecStart=\"" ((bin) 0) "\" gateway run") text) "it runs this binary")
    (check (string/find (string "Environment=\"NODECODE_HOME=" home "\"") text) "for this home")
    (check (string/find (string "WorkingDirectory=" scratch) text) "where it was asked")
    (def said (calls-said))
    (check (index-of "systemctl --user daemon-reload" said) "reloaded")
    (check (index-of (string "systemctl --user enable --now " unit) said) "enabled and started")
    (check (index-of (string "loginctl enable-linger " (bg/account-name)) said) "linger asked for")
    # It runs; status says so.
    (spit show-file "LoadState=loaded\nActiveState=active\nSubState=running\nUnitFileState=enabled\nResult=success\nMainPID=4242\nControlGroup=/user.slice/x.service\n")
    (def st2 (nc "gateway" "status"))
    (check (string/find "on — starting (pid 4242)" (st2 :out)) (st2 :out))
    (check (string/find "stops when you log out" (st2 :out)) "the linger said")
    (check (string/find (string "unit     " unit) (st2 :out)) (st2 :out))
    # On again writes nothing new.
    (clear-calls)
    (nc "gateway" "on")
    (check (not (index-of "systemctl --user daemon-reload" (calls-said))) "an unchanged unit is not reloaded")
    (clear-calls)
    (def rs (nc "gateway" "restart"))
    (check (= 0 (rs :code)) (rs :err))
    (check (index-of (string "systemctl --user restart " unit) (calls-said)) "restarted")
    (def lg (nc "gateway" "logs"))
    (check (string/find "gateway ready" (lg :out)) "the journal read")
    (clear-calls)
    (def off (nc "gateway" "off"))
    (check (= 0 (off :code)) (off :err))
    (check (not (util/file? (util/path-join fake-home ".config" "systemd" "user" unit))) "the unit file gone")
    (check (util/file? (util/path-join home "gateway-off")) "the off is kept")
    (def said (calls-said))
    (each c [(string "systemctl --user disable " unit) (string "systemctl --user stop " unit)
             "systemctl --user daemon-reload" (string "systemctl --user reset-failed " unit)]
      (check (index-of c said) c))
    (spit show-file "LoadState=not-found\nActiveState=inactive\nSubState=dead\nUnitFileState=\nMainPID=0\n")
    (check (string/find "(you turned it off)" ((nc "gateway" "status") :out)) "status says who turned it off")
    (def rr (nc "gateway" "restart"))
    (check (= 1 (rr :code)) "no restart while off")
    (check (string/find "the gateway is off" (rr :err)) (rr :err))
    (nc "gateway" "on")
    (check (not (util/file? (util/path-join home "gateway-off"))) "on clears the off")
    # A unit of that name nodecode did not write stays as it is.
    (nc "gateway" "off")
    (spit (util/path-join fake-home ".config" "systemd" "user" unit) "[Unit]\nDescription=someone's\n")
    (def fo (nc "gateway" "on"))
    (check (= 1 (fo :code)) "a foreign unit refuses")
    (check (string/find "a unit nodecode did not write" (fo :err)) (fo :err))
    (check (= 2 ((nc "gateway" "on" "now") :code)) "a word left over")))

(unless (not-on-windows "background: a LaunchAgent bootstrapped, kicked and booted out"
                        "it drives a sh script standing in for launchctl; upstream's background gateway has no Windows arm")
  (deftest "background: a LaunchAgent bootstrapped, kicked and booted out"
    (def home (util/path-join fake-home ".nodecode"))
    (env-around {"NODECODE_SERVICE_MANAGER" "launchd" "HOME" fake-home "PATH" stub-path}
      (fn []
        (clear-calls)
        (try (os/rm loaded-flag) ([_] nil))
        (def st (bg/gateway-on :home home :program ["/opt/nc/nodecode"]))
        (def lbl (bg/gateway-label home))
        (def plist (util/path-join fake-home "Library" "LaunchAgents" (string lbl ".plist")))
        (check (util/file? plist) "the agent's plist")
        (check (util/dir? (util/path-join fake-home "Library" "Logs" "nodecode")) "its log folder made")
        (def said (calls-said))
        (check (index-of (string "launchctl bootstrap " (bg/launchd-domain) " " plist) said) "bootstrapped")
        (check (index-of (string "launchctl kickstart " (bg/launchd-target lbl)) said) "kicked")
        (check (= "active" (st :active)) "running")
        (check (= 4242 (st :main-pid)) "its pid")
        (check (string/find "an agent lives in your login session" (bg/gateway-report st)) "login said")
        (clear-calls)
        (bg/gateway-on :home home :program ["/opt/nc/nodecode"])
        (check (not (find |(string/has-prefix? "launchctl bootstrap" $) (calls-said))) "loaded and unchanged: no bootstrap")
        (clear-calls)
        (bg/gateway-off :home home :force true)
        (check (index-of (string "launchctl bootout " (bg/launchd-target lbl)) (calls-said)) "booted out")
        (check (not (util/file? plist)) "the plist gone")
        (try (os/rm (bg/gateway-off-path home)) ([_] nil))))))

# ------------------------------------------------------------ notify, keep-running

(unless (not-on-windows "background: ready and the watchdog reach systemd's notify socket"
                        "systemd's notify socket is a unix datagram socket, which Windows' Janet has not")
  (deftest "background: ready and the watchdog reach systemd's notify socket"
    (def sock (util/path-join scratch "notify.sock"))
    (def listener (net/listen :unix sock :datagram))
    (os/setenv bg/ready-variable nil)
    (env-around {"NOTIFY_SOCKET" sock "WATCHDOG_USEC" "30000000" "WATCHDOG_PID" (string (os/getpid))}
      (fn []
        (check (= 30 (bg/systemd-watchdog-window)) "the armed window")
        (bg/systemd-ready)
        (def b @"")
        (net/read listener 64 b)
        (check (= "READY=1" (string b)) "ready")
        (check (= "1" (os/getenv bg/ready-variable)) "once a process")
        (bg/systemd-watchdog)
        (def w @"")
        (net/read listener 64 w)
        (check (= "WATCHDOG=1" (string w)) "the watchdog")))
    (os/setenv bg/ready-variable nil)
    (:close listener)
    (os/setenv "NOTIFY_SOCKET" nil)
    (check (not (bg/systemd-watchdog-window)) "outside systemd")))

(deftest "background: keep-running turns the gateway on where a service manager is"
  (def asked @[])
  (set organism/gateway-on (fn [] (array/push asked true) @{:supported true}))
  (def notices @[])
  (organism/on-live (fn [p &opt _] (when (= "organism.notice" (p "type")) (array/push notices (p "text")))))
  (put organism/state :store @{:path (paths/store-path)})
  (put organism/state :fronted true)
  (set bg/account-home fake-home)
  (env-around {"NODECODE_SERVICE_MANAGER" "systemd" "HOME" fake-home}
    (fn []
      (def home-was (paths/home))
      (paths/set-home! (paths/default-home))
      (put organism/state :store @{:path (paths/store-path)})
      (check (organism/keep-running "the Telegram bot") "taken")
      (ev/sleep 0.05)
      (check (= 1 (length asked)) "the gateway asked on")
      (check (some |(string/find "keeps the Telegram bot running after this shell closes, and comes up at every login" $) notices)
             "every shell told")
      (check (nil? (organism/state :keep-running)) "the shell's organism still ends with its shell")
      (organism/keep-running "2 cron jobs")
      (ev/sleep 0.05)
      (check (= 1 (length asked)) "asked once")
      (paths/set-home! home-was)))
  (set bg/account-home nil)
  (put organism/state :store nil)
  (put organism/state :fronted nil))

(finish)
