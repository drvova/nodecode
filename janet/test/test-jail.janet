# test-jail.janet -- `nodecode --sandbox`: the gate (off: `--sandbox` and
# `secrets` refused, help naming neither), the srt settings a jail runs
# under, the command line that wraps the serve, the launch's refusals, and,
# where srt, bubblewrap and socat are installed, the jail itself: what a
# jailed process can read and write, its network through srt's proxy only,
# and a sandboxed shell attached to its jailed organism through the socat
# bridge.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/paths)
(import /nodecode/store)
(import /nodecode/client)
(import /nodecode/secrets)
(import /nodecode/config)
(import /nodecode/home-sandbox :as hs)
(import /nodecode/jail)
(import /nodecode/sys)
(import /test/mock)

(def home (scratch-home "jail"))
(os/setenv "NODECODE_SANDBOXED" nil)
(def root (util/dirname home))
# The account's home as the jail sees it: a scratch one, so ~/.ssh and
# ~/.gitconfig are files this test made.
(def account (util/path-join root (string "jail-account-" (os/getpid))))
(def folder (util/path-join root (string "jail-folder-" (os/getpid))))
(def outside (util/path-join root (string "jail-outside-" (os/getpid))))
(each d [account folder outside] (util/rm-rf d) (util/mkdirp d))
(os/setenv "HOME" account)
(paths/set-home!)
(def store-path (util/path-join home "history.jsonl"))

(def env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" "" "NODECODE_SANDBOXED" ""
          "HOME" account "PATH" (os/getenv "PATH") "NODECODE_SERVICE_MANAGER" "none"})
(defn nc [& args] (util/run [;(bin) ;args] :env env))
(def offered ["janet" (util/path-join (os/cwd) "test/sandbox-offered-main.janet")])
(defn nc-offered [& args] (util/run [;offered ;args] :env env))

(defn has-tools? [] (and (jail/srt-program) (util/which "bwrap") (util/which "socat")
                         (jail/socat-accepts-a-descriptor?)))

# ------------------------------------------------------------- the gate

(deftest "the gate is off: --sandbox and secrets refused, help naming neither"
  (def r (nc "--sandbox"))
  (check (= 2 (r :code)))
  (check (string/has-prefix? "nodecode: no option \"--sandbox\".\n" (r :err)) (r :err))
  (def s (nc "secrets" "list"))
  (check (= 2 (s :code)))
  (check (string/has-prefix? "nodecode: no command \"secrets\"." (s :err)) (s :err))
  (def h (nc "--help"))
  (check (= 0 (h :code)))
  (check (not (string/find "sandbox" (h :out))) "help names neither --sandbox nor sandbox")
  (check (not (string/find "secrets" (h :out))) "nor secrets")
  (check (not (string/find "split [--dry-run]" ((nc "help" "secrets") :out))) "help secrets is no verb's")
  (def sb (nc "sandbox" "review"))
  (check (= 0 (sb :code)) "sandbox is still taken: a marked home lifts its mark")
  (check (string/find "review | release" ((nc "help" "sandbox") :out))))

(deftest "the gate on: --sandbox and secrets offered, --sandbox a shell's flag"
  (def h (nc-offered "--help"))
  (check (string/find "  --sandbox               run the organism in an OS jail; the shell stays outside" (h :out)) (h :out))
  (check (string/find "  secrets [split | list]" (h :out)))
  (check (string/find "  sandbox [review | release]" (h :out)))
  (check (= "secrets/ holds no file\n" ((nc-offered "secrets" "list") :out)))
  (each line [["--sandbox" "serve"] ["--sandbox" "rpc"] ["--sandbox" "sessions"]]
    (def r (nc-offered ;line))
    (check (= 2 (r :code)) (string/join line " "))
    (check (string/find "\nnodecode: --sandbox is a shell's flag: nodecode [-p NAME] --sandbox [resume SESSION-ID]\n" (string "\n" (r :err)))
           (r :err))))

# ------------------------------------------------------------ settings

(deftest "the settings: domains, reads, writes, masks"
  (def h (util/path-join root "jail-settings-home"))
  (util/rm-rf h)
  (util/mkdirp (util/path-join h "secrets"))
  (spit (util/path-join h "secrets" "providers.openai.api_key") "sk-o\n")
  (spit (util/path-join h "secrets" "other.txt") "x\n")
  (util/mkdirp (util/path-join account ".ssh"))
  (spit (util/path-join account ".gitconfig") "[user]\n")
  (def masked (util/path-join h "secrets" "providers.openai.api_key"))
  (def o (jail/settings :home h :folder folder :binary "/opt/nc/bin/nodecode"
                        :srt-dir "/opt/srt" :run-dir false
                        :policy {:allowed-domains ["extra.example"] :deny-read ["~/private"]
                                 :allow-read ["/opt/data"] :allow-write ["~/work"]}
                        :secret-files [[masked "api.openai.com"]]
                        :hidden (jail/hidden-files h [masked])
                        :provider-hosts ["api.openai.com" "github.com"]
                        :exists (fn [p] true)))
  (def fs (o "filesystem"))
  (check (deep= @["api.openai.com" "github.com" "nodecode.ai" "api.nodecode.ai" "models.dev" "api.github.com"
                  "codeload.github.com" "objects.githubusercontent.com" "raw.githubusercontent.com" "extra.example"]
                (get-in o ["network" "allowedDomains"])) "providers first, the defaults, then the policy's, each once")
  (check (deep= @{} (get-in o ["network" "tlsTerminate"])) "a mask turns TLS termination on")
  (def deny (fs "denyRead"))
  (check (= (string account "/") (first deny)) "the account's whole home is read-denied")
  (each p ["/tmp" (string account "/.ssh") (string account "/.aws") "/var/run/docker.sock" "/tmp/.X11-unix"
           (string h "/auth.json") (string h "/operator-token") (string h "/backups/") (string h "/link/state.json")
           (string h "/secrets/other.txt") (string account "/private")]
    (check (index-of p deny) (string p " read-denied")))
  (check (not (index-of masked deny)) "the masked key is no denied file")
  (check (deep= @[(string folder "/") (string h "/") "/opt/nc/bin/" "/opt/srt/"
                  (string account "/.gitconfig") (string account "/.config/git/config") (string account "/.config/git/ignore")
                  "/opt/data" (string account "/work")]
                (fs "allowRead")) "the folder, the home, the binary's and srt's trees and git's identity read back")
  (check (deep= @[(string folder "/") (string h "/") (string account "/work")] (fs "allowWrite")))
  (check (deep= @[(string h "/sandbox.jsonc") (string h "/config.jsonc") (string h "/sandbox/srt-settings.json")
                  (string h "/sandbox/jailed.json") (string h "/sandbox/srt/") (string h "/secrets/")
                  "/opt/nc/bin/nodecode" "/opt/srt/"]
                (fs "denyWrite")) "what the launcher reads is write-denied")
  (check (deep= @[@{"path" masked "mode" "mask" "extract" "^\\s*(\\S+)" "onExtractNoMatch" "deny"
                    "injectHosts" @["api.openai.com"]}]
                (get-in o ["credentials" "files"])))
  (def plain (jail/settings :home h :folder folder :deny-home false :run-dir "/run/user/7"
                            :exists (fn [p] (not= p "/tmp/.X11-unix"))))
  (check (deep= @[] (get-in plain ["filesystem" "allowRead"])) "without the home denied nothing reads back")
  (check (nil? (get-in plain ["network" "tlsTerminate"])) "no mask, no TLS termination")
  (check (index-of "/run/user/7" (get-in plain ["filesystem" "denyRead"])) "the runtime directory is denied")
  (check (not (index-of "/tmp/.X11-unix" (get-in plain ["filesystem" "denyRead"]))) "an absent path is left out")
  (check (not (index-of (string account "/") (get-in plain ["filesystem" "denyRead"])))))

(deftest "the policy file, provider hosts and secret files"
  (check (nil? (jail/policy home)) "no sandbox.jsonc: no additions")
  (spit (util/path-join home "sandbox.jsonc") "{\n // mine\n \"allowed_domains\": [\"a.example\"], \"deny_read\": [\"~/x\"],\n \"allow_write\": [\"/w\", 3]}\n")
  (check (deep= {:allowed-domains @["a.example"] :deny-read @["~/x"] :allow-read @[] :allow-write @["/w"]}
                (jail/policy home)))
  (spit (util/path-join home "sandbox.jsonc") "{nope")
  (check (string/find "sandbox.jsonc does not parse" (string (try (jail/policy home) ([e] e)))))
  (os/rm (util/path-join home "sandbox.jsonc"))
  (write-config home {"providers" {"acme" {"sdk" "openai-completions" "base_url" "https://api.acme.example/v1"}
                                   "lan" {"sdk" "openai-completions" "base_url" "http://192.168.1.5:8080/v1"}
                                   "box" {"sdk" "openai-completions" "base_url" "http://localhost:11434/v1"}}})
  (config/invalidate)
  (secrets/write-secret-file (secrets/provider-secret-file "anthropic") "sk-a")
  (check (deep= @["api.acme.example" "api.anthropic.com"] (jail/provider-hosts)) "local endpoints left out")
  (check (deep= @[[(secrets/provider-secret-file "anthropic") "api.anthropic.com"]] (jail/secret-files)))
  (each [url local] [["http://localhost:1/" true] ["http://a.local/" true] ["http://b.ts.net/" true]
                     ["http://10.1.2.3/" true] ["http://172.20.0.1/" true] ["http://100.70.0.1/" true]
                     ["http://169.254.1.1/" true] ["http://[fd00::1]/" true] ["https://api.openai.com/v1" false]
                     ["http://172.32.0.1/" false]]
    (check (= local (jail/local-endpoint? url)) url))
  (util/rm-rf (secrets/secrets-dir)))

# ------------------------------------------------------- the command line

(deftest "the wrap: env, srt and the jail script around the serve argv"
  (def w (jail/wrap ["/bin/nodecode" "serve" "--store" "/h/history.jsonl"]
                    :srt "/usr/bin/srt" :settings "/h/sandbox/srt-settings.json" :port 4242
                    :run "/h/sandbox/run/" :cache "/h/sandbox/cache/"
                    :srt-temporary "/h/sandbox/srt/" :jail-temporary "/h/sandbox/tmp/"))
  (check (deep= ["env" "-u" "NODECODE_PRISTINE" "NODECODE_SANDBOXED=1" "NODECODE_GATEWAY_PORT=4242"
                 "XDG_RUNTIME_DIR=/h/sandbox/run" "XDG_CACHE_HOME=/h/sandbox/cache"
                 "TMPDIR=/h/sandbox/srt" "CLAUDE_CODE_TMPDIR=/h/sandbox/tmp"
                 "/usr/bin/srt" "--settings" "/h/sandbox/srt-settings.json" "--" "sh" "-c" jail/jail-script "4242"
                 "/bin/nodecode" "serve" "--store" "/h/history.jsonl"]
                w) (string/format "%j" w))
  (check (string/has-prefix? "exec 3>&1 1>&2\n" jail/jail-script))
  (check (string/find "grep -q '^Seccomp:[[:space:]]*2' /proc/self/status" jail/jail-script))
  (check (string/find "socat ACCEPT-FD:3,fork TCP4:127.0.0.1:\"$0\" &" jail/jail-script))
  (check (string/has-suffix? "exec 3>&- \"$@\"" jail/jail-script))
  (check (= ["serve"] (jail/wrap-command ["serve"])) "outside a sandboxed shell the argv is itself")
  (check (= :called (jail/call-with-stdout (fn [l] (if (nil? l) :called :listener))))))

(deftest "the jail script: the listener moves to 3, socat forwards, no filter stops it"
  # Run with sh standing in for srt: the script's own steps, on this host.
  # Windows' jail is jail-run's, below: no sh, no /proc, no seccomp.
  (unless (or (not-on-windows "the POSIX jail script" "Windows jails through jail-run and a restricted token")
              (when (not= :linux (os/which))
                (eprint "  (skipped off Linux) the jail script -- the jail is Linux's srt and Windows' jail-run; --sandbox refuses elsewhere")
                true))
  (def server (net/listen "127.0.0.1" 0))
  (def [_ inner] (net/localname server))
  (def got (ev/chan 1))
  (ev/spawn (try (let [s (net/accept server)] (ev/give got (string (net/read s 64))) (net/close s)) ([_] nil)))
  (def outer (jail/free-port))
  (def l (jail/listener outer))
  (def seccomp (truthy? (string/find "Seccomp:\t2" (slurp "/proc/self/status"))))
  (def proc (os/spawn ["sh" "-c" jail/jail-script (string inner) "sh" "-c" "sleep 3"] :p {:out l :err :pipe}))
  (net/close l)
  (if seccomp
    (do (def c (wait-until |(try (net/connect "127.0.0.1" outer) ([_] nil)) 5))
      (net/write c "through")
      (check (= "through" (ev/with-deadline 5 (ev/take got))) "a connection on the shell's port reaches the inner one")
      (net/close c)
      (os/proc-kill proc true))
    (do (check (= 78 (os/proc-wait proc)) "no seccomp filter: exit 78")
      (check (string/find "--sandbox found no seccomp filter" (string (ev/read (proc :err) :all))))))
  (net/close server)))

# ------------------------------------------------------------ Windows' jail

(deftest "Windows' jail: one SID a home, the srt policy as ACL entries, srt's place taken by jail-run"
  (def sid (jail/jail-sid home))
  (check (= sid (jail/jail-sid home)) "the same SID at every launch")
  (check (not= sid (jail/jail-sid (string home "-other"))) "another home, another SID")
  (check (peg/match ~(* "S-1-9-1852793699" (4 (* "-" (some :d))) -1) sid) sid)
  (def object (jail/settings :home home :folder folder :binary (util/path-join outside "nodecode.exe")
                             :hidden (jail/hidden-files home) :exists (fn [_] true) :run-dir false))
  (def acl (jail/windows-acl object home))
  (defn modes-of [p] (get (find |(= (jail/native-path p) (first $)) acl) 1))
  (check (deep= [:modify] (modes-of folder)) (string/format "the folder is written: %j" acl))
  (check (deep= [:modify] (modes-of home)) "and the home")
  (check (deep= [:read] (modes-of outside)) "the executable's folder is read")
  (check (deep= [:deny-read] (modes-of (util/path-join home "auth.json"))) "auth.json is never read")
  (check (deep= [:deny-write] (modes-of (util/path-join home "config.jsonc"))) "the launcher's config is never written")
  (check (deep= [:deny-write] (modes-of (util/path-join outside "nodecode.exe"))) "nor the executable")
  (check (nil? (modes-of account)) "the account's home is no entry: the token closes it whole")
  (check (deep= ["Z:/x/nodecode.exe" "jail-run" "S" "--" "Z:/x/nodecode.exe" "serve" "--store" "s"]
                (jail/windows-wrap ["Z:/x/nodecode.exe" "serve" "--store" "s"] "S"))
         "the serve runs behind the same executable's jail-run")
  (check (deep= ["janet" "/src/main.janet" "jail-run" "S" "--" "janet" "/src/main.janet" "serve" "--store" "s"]
                (jail/windows-wrap ["janet" "/src/main.janet" "serve" "--store" "s"] "S"))
         "from source, janet and its script run jail-run"))

(defn windows-only [name f]
  (if util/windows? (deftest name (f)) (eprint "  (skipped off Windows) " name)))

(windows-only "Windows' jail: jail-run lays the ACLs down and runs the command under the token"
  (fn []
    (def jhome (util/path-join root (string "jail-win-home-" (os/getpid))))
    (def jfolder (util/path-join root (string "jail-win-folder-" (os/getpid))))
    (each d [jhome jfolder] (util/rm-rf d) (util/mkdirp (util/path-join d "sandbox")))
    (spit (util/path-join jhome "auth.json") "{}")
    (def sid (jail/jail-sid jhome))
    (def settings-path (util/path-join jhome "sandbox" "srt-settings.json"))
    (spit settings-path
          (json/encode @{"windows" @{"sid" sid
                                     "acl" @[@[(jail/native-path jfolder) @["modify"]]
                                             @[(jail/native-path (util/path-join jhome "auth.json")) @["deny-read"]]]
                                     "env" @{"NODECODE_SANDBOXED" "1"}}}))
    (def out (util/path-join jfolder "said.txt"))
    (def r (util/run [;(bin) "jail-run" settings-path "--" (dyn :executable) "-e"
                      (string/format "(spit %j (os/getenv \"NODECODE_SANDBOXED\")) (os/exit 7)" out)]))
    (check (= 7 (r :code)) (string "the command's own exit code: " (r :code) " " (r :err)))
    (check (= "1" (util/slurp-or out)) "it ran with the jail's environment, and wrote the folder")
    (check (util/file? (util/path-join jhome "sandbox" "acl-applied")) "the policy's stamp")
    (def rows (sys/acl-sids jfolder))
    (if (find |(= sid ($ 1)) (or rows []))
      (do
        (check (find |(and (= :allow ($ 0)) (= sid ($ 1))) rows) "the folder is granted to the jail's SID")
        (check (find |(and (= :deny ($ 0)) (= sid ($ 1))) (sys/acl-sids (util/path-join jhome "auth.json")))
               "auth.json denied to it")
        (unless (os/getenv "NODECODE_UNDER_WINE")
          (def denied (util/run [;(bin) "jail-run" settings-path "--" (dyn :executable) "-e"
                                 (string/format "(os/exit (if (try (slurp %j) ([_] nil)) 0 9))" (util/path-join jhome "auth.json"))]))
          (check (= 9 (denied :code)) "the jailed command cannot read auth.json")))
      (eprint "  (skipped: " (or (os/getenv "NODECODE_UNDER_WINE") "this file system")
              " keeps no ACL entries) the jail's grants and denials, and their enforcement"))
    (each d [jhome jfolder] (util/rm-rf d))))

# ------------------------------------------------------------ refusals

(deftest "the launch's refusals"
  (check (= "--sandbox runs on Linux and Windows for now; the macOS jail is not yet wired"
            (jail/requirements store-path :os :macos)) "macOS: refused, as upstream (no seatbelt profile)")
  (check (nil? (jail/requirements store-path :os :windows))
         "Windows: its own jail, which needs no srt, bubblewrap or socat")
  (os/setenv "NODECODE_SRT" "/nonexistent/srt")
  (check (string/has-prefix? "--sandbox needs srt, Anthropic's sandbox runtime" (jail/requirements store-path :os :linux)))
  (os/setenv "NODECODE_SRT" nil)
  (when (has-tools?)
    (check (nil? (jail/requirements store-path)) "srt, bwrap and socat found")
    (spit (util/path-join home "auth.json") (json/encode {"api_keys" {"openai" {"key" "k"} "acme" {"key" "j"}}}))
    (check (= "auth.json still holds the API keys of acme, openai: `nodecode secrets split' moves each into a file of its own, which the jail sees only as a stand-in"
              (jail/requirements store-path)))
    (def r (nc-offered "--sandbox"))
    (check (= 1 (r :code)))
    (check (string/find "auth.json still holds the API keys of acme, openai" (r :err)) (r :err))
    (os/rm (util/path-join home "auth.json"))
    # Another process holding the store's lock: an organism serving it.
    (def holder (os/spawn ["janet" "-e" (string/format "(import /nodecode/store) (store/try-own %j) (ev/sleep 30)" store-path)] :p))
    (wait-until |(store/owned-elsewhere? store-path) 10)
    (check (string/has-prefix? "an organism already runs this home unsandboxed" (jail/requirements store-path)))
    (os/proc-kill holder true)
    (def long-home (util/path-join root (string/repeat "h" 60)))
    (util/mkdirp long-home)
    (os/setenv "NODECODE_HOME" long-home)
    (paths/set-home!)
    (check (string/has-prefix? "this home's path is too long for srt's sockets under it" (jail/requirements store-path)))
    (os/setenv "NODECODE_HOME" home)
    (paths/set-home!)
    (util/rm-rf long-home)))

(deftest "a jailed organism reads auth.json as no store"
  (spit (util/path-join home "auth.json") "{}")
  (os/chmod (util/path-join home "auth.json") 8r000)
  (def unreadable (not (try (slurp (util/path-join home "auth.json")) ([_] nil))))
  (when unreadable
    (check (string/find "auth file unreadable" (string/format "%q" (try (config/read-auth-file) ([e] e)))))
    (os/setenv "NODECODE_SANDBOXED" "1")
    (check (nil? (config/read-auth-file)) "inside the jail it is no store")
    (check (deep= @{} (config/auth)) "nor does the config's read of it raise")
    (os/setenv "NODECODE_SANDBOXED" nil))
  # Writable again first: on Windows mode 000 is the read-only mark, which
  # refuses a delete.
  (os/chmod (util/path-join home "auth.json") 8r600)
  (os/rm (util/path-join home "auth.json")))

# ------------------------------------------------------------ the jail

(defn srt-run
  "Run SCRIPT with sh inside srt under the settings object O; => {:code :out :err}."
  [o script &opt extra-env]
  (def path (util/path-join home "sandbox" "test-settings.json"))
  (util/write-atomic path (json/encode o))
  # srt's sockets under the home, as the launcher's wrap puts them: the
  # jail's /tmp is not the host's.
  (def srt-tmp (jail/srt-temporary-directory home))
  (def jail-tmp (jail/jail-temporary-directory home))
  (each d [srt-tmp jail-tmp] (util/mkdirp d))
  (util/run [(jail/srt-program) "--settings" path "--" "sh" "-c" script]
            :env (merge (os/environ) {"HOME" account "TMPDIR" (string/trimr srt-tmp "/")
                                      "CLAUDE_CODE_TMPDIR" (string/trimr jail-tmp "/")}
                        (or extra-env {}))))

(if (not (has-tools?))
  (eprint "  test-jail: srt, bubblewrap or socat (with ACCEPT-FD) missing: the live jail checks do not run here")
  (do
    (deftest "a jailed process reads and writes what the settings allow, and nothing else"
      (def h home)
      (util/mkdirp (util/path-join h "secrets"))
      (spit (util/path-join h "secrets" "providers.acme.api_key") "sk-real-key\n")
      (spit (util/path-join h "secrets" "loose.txt") "loose\n")
      (spit (util/path-join h "auth.json") "{\"t\":1}")
      (spit (util/path-join h "operator-token") "tok\n")
      (jail/ensure-launcher-files h)
      (def config-before (string (slurp (util/path-join h "config.jsonc"))))
      (util/mkdirp (util/path-join account ".ssh"))
      (spit (util/path-join account ".ssh" "id_test") "PRIVATE\n")
      (spit (util/path-join account ".gitconfig") "[user]\n\tname = t\n")
      (spit (util/path-join account "notes.txt") "mine\n")
      (spit (util/path-join outside "host.txt") "host\n")
      (def masked (util/path-join h "secrets" "providers.acme.api_key"))
      (def o (jail/settings :home h :folder folder :binary (util/which "sh")
                            :srt-dir (jail/srt-tree (jail/srt-program))
                            :secret-files [[masked "api.acme.example"]]
                            :provider-hosts ["api.acme.example"]
                            :hidden (jail/hidden-files h [masked])))
      (def script (string/join
                    [(string "cd " folder)
                     "probe() { if eval \"$2\" >/dev/null 2>&1; then echo \"$1 yes\"; else echo \"$1 no\"; fi; }"
                     "probe write-folder 'echo x > f.txt && cat f.txt'"
                     (string "probe write-home 'echo x > " h "/written.txt'")
                     (string "probe read-config 'cat " h "/config.jsonc'")
                     (string "probe write-config 'echo {} > " h "/config.jsonc'")
                     (string "probe write-policy 'echo {} > " h "/sandbox.jsonc'")
                     (string "probe write-mark 'echo {} > " h "/sandbox/jailed.json'")
                     (string "probe write-secrets 'echo k > " h "/secrets/new.api_key'")
                     (string "probe read-auth 'cat " h "/auth.json'")
                     (string "probe read-token 'cat " h "/operator-token'")
                     (string "probe read-loose 'cat " h "/secrets/loose.txt'")
                     (string "probe read-ssh 'cat " account "/.ssh/id_test'")
                     (string "probe read-home 'cat " account "/notes.txt'")
                     (string "probe read-gitconfig 'cat " account "/.gitconfig'")
                     (string "probe read-host-tmp 'cat " outside "/host.txt'")
                     (string "probe write-outside 'echo x > /var/tmp/nodecode-jail-probe-" (os/getpid) "'")
                     # the account's home is an empty one of the jail's own
                     (string "echo x > " account "/w.txt 2>/dev/null")
                     (string "echo masked=$(cat " masked ")")]
                    "\n"))
      (def r (srt-run o script))
      (def out (r :out))
      (each [what want] [["write-folder" "yes"] ["write-home" "yes"] ["read-config" "yes"]
                         ["write-config" "no"] ["write-policy" "no"] ["write-mark" "no"] ["write-secrets" "no"]
                         ["read-auth" "no"] ["read-token" "no"] ["read-loose" "no"] ["read-ssh" "no"]
                         ["read-home" "no"] ["read-gitconfig" "yes"] ["read-host-tmp" "no"] ["write-outside" "no"]]
        (check (string/find (string what " " want "\n") out) (string what " " want ": " out (r :err))))
      (check (= "x\n" (string (slurp (util/path-join folder "f.txt")))) "the folder's write landed")
      (check (= config-before (string (slurp (util/path-join h "config.jsonc")))) "config.jsonc untouched")
      (check (not (util/exists? (util/path-join account "w.txt"))) "a write into the account's home stays in the jail")
      (check (not (util/exists? (string "/var/tmp/nodecode-jail-probe-" (os/getpid)))))
      (def masked-line (or (peg/match ~(* (thru "masked=") (<- (to (+ "\n" -1)))) out) ["?"]))
      (check (and (not= "sk-real-key" (first masked-line)) (not (empty? (first masked-line))))
             (string "the masked key reads as a stand-in: " (first masked-line)))
      (util/rm-rf (util/path-join h "secrets"))
      (each f ["auth.json" "operator-token" "written.txt"] (when (util/exists? (util/path-join h f)) (os/rm (util/path-join h f)))))

    (deftest "a jailed process reaches the network through srt's proxy only"
      (def server (net/listen "127.0.0.1" 0))
      (def [_ port] (net/localname server))
      (def seen (ev/chan 8))
      (ev/spawn (try (forever (def s (net/accept server))
                           (ev/give seen (length (or (net/read s 16) "")))
                           (net/close s))
                  ([_] nil)))
      (def o (jail/settings :home home :folder folder :binary (util/which "janet")
                            :srt-dir (jail/srt-tree (jail/srt-program))
                            :policy {:allowed-domains ["localhost"]}))
      (def probe (string/format ```
(import /nodecode/http)
(each v ["NO_PROXY" "no_proxy"] (os/setenv v nil))
(defn via [u] (try (do (http/connect (http/parse-url u)) "connected") ([e] (string e))))
(print "allowed: " (via "https://localhost:%d/"))
(print "denied: " (via "https://denied.nodecode-test.invalid/"))
(print "direct: " (try (do (net/connect "127.0.0.1" %d) "connected") ([e] (string e))))
(print "proxy: " (os/getenv "HTTPS_PROXY"))
``` port port))
      (def probe-file (util/path-join folder "probe.janet"))
      (spit probe-file probe)
      (def r (srt-run o (string "cd " (os/cwd) " && exec janet " probe-file)))
      (def out (r :out))
      (check (string/find "allowed: " out) (string out (r :err)))
      (check (not (string/find "allowed: proxy refused" out)) (string "srt's proxy lets an allowed host through: " out))
      (check (pos? (or (ev/with-deadline 10 (ev/take seen)) 0)) "and the host-side server heard from it, through the proxy")
      (check (string/find "denied: proxy refused CONNECT to denied.nodecode-test.invalid: HTTP/1.1 403" out)
             (string "a host not allowed is refused at the proxy: " out))
      (check (not (string/find "direct: connected" out)) (string "no way out but the proxy: " out))
      (check (string/find "proxy: http://" out) "the jail names srt's proxy")
      (net/close server))

    (deftest "a sandboxed shell attaches to its jailed organism through the bridge"
      (util/rm-rf (util/path-join home "sandbox"))
      (each f ["config.jsonc" "sandbox.jsonc"] (when (util/exists? (util/path-join home f)) (os/rm (util/path-join home f))))
      (def proc (os/spawn [;offered "--sandbox"] :pe
                          (merge (os/environ) env {"NODECODE_LINE_SHELL" "1" :in :pipe :out :pipe :err :pipe :cd (os/cwd)})))
      (def out @"")
      (def reading (ev/spawn (while (ev/read (proc :out) 4096 out))))
      (ev/write (proc :in) "/sessions\n")
      (check (wait-until |(peg/match ~(* (thru "untitled\n") (thru "\ns-")) out) 60) (string "the shell answered: " out))
      # The organism's own view, while it serves: its process on this host
      # runs under srt's seccomp filter, in a pid namespace of its own,
      # marked sandboxed, and the port its .owner publishes is the plan's.
      (def owner (store/read-owner store-path))
      (def serve-pid
        # the janet process itself: not the env or srt wrapping it
        (find |(let [cmd (string/split "\0" (try (string (slurp (string "/proc/" $ "/cmdline"))) ([_] "")))]
                 (and (>= (length cmd) 5) (string/has-suffix? "janet" (cmd 0))
                      (string/has-suffix? "sandbox-offered-main.janet" (cmd 1))
                      (= "serve" (cmd 2)) (= store-path (cmd 4))))
              (filter scan-number (os/dir "/proc"))))
      (check serve-pid "the serve runs")
      (when serve-pid
        (def status (string (slurp (string "/proc/" serve-pid "/status"))))
        (def environ (string (slurp (string "/proc/" serve-pid "/environ"))))
        (check (string/find "Seccomp:\t2" status) "under a seccomp filter")
        (check (peg/match ~(* (thru "NSpid:") (some (set " \t")) :d+ (some (set " \t")) :d+) status)
               "in a pid namespace of its own")
        (check (string/find "NODECODE_SANDBOXED=1" environ))
        (check (string/find "NODECODE_GATEWAY_OPERATOR_TOKEN=" environ) "the launch's token")
        (check (not= (scan-number serve-pid) (owner "pid")) "its .owner names its pid inside the jail"))
      (def settings (json/decode (slurp (util/path-join home "sandbox" "srt-settings.json"))))
      (check (index-of (string home "/") (get-in settings ["filesystem" "allowWrite"])))
      (check (string/find (string "NODECODE_GATEWAY_PORT=" (owner "port"))
                          (if serve-pid (string (slurp (string "/proc/" serve-pid "/environ"))) ""))
             "the gateway binds the plan's port")
      (check (hs/mark-object home) "the home is marked")
      (check (= "{}\n" (string (slurp (util/path-join home "sandbox.jsonc")))) "the launcher made the policy file")
      (ev/close (proc :in))
      (check (= 0 (os/proc-wait proc)) "the shell leaves")
      (ev/cancel reading "done")
      (check (wait-until |(not (store/owned-elsewhere? store-path)) 30) "and the jailed organism lets the store go")
      # srt, detached from the shell, outlives it until the organism ends,
      # then takes back the placeholders it bound over the folder's absent
      # dotfiles (.bashrc, .mcp.json, ...).
      (check (wait-until |(not (util/exists? ".mcp.json")) 30) "srt cleans up after its jail")
      (def plain (nc "serve" "--store" store-path))
      (check (= 1 (plain :code)) "a plain launch of the marked home is refused")
      (check (string/find "this home has run under --sandbox since" (plain :err)) (plain :err)))))

(windows-only "Windows' jail, end to end: a sandboxed launch's organism serves from inside it"
  # What `nodecode --sandbox` does on Windows, short of the terminal: the
  # preflight writes the jail's settings, the organism is spawned through
  # the executable's `jail-run`, and a turn's eval, run in the organism,
  # reports what the jail lets it do.
  (fn []
    (def m (mock/start))
    (def whome (util/path-join root (string "jail-e2e-home-" (os/getpid))))
    (def wfolder (util/path-join root (string "jail-e2e-folder-" (os/getpid))))
    # Out of the jail's reach: the account's own profile, which the
    # restricted token closes whole.
    (def wout (util/path-join (or (os/getenv "USERPROFILE") root) (string "nodecode-jail-outside-" (os/getpid))))
    (each d [whome wfolder wout] (util/rm-rf d) (util/mkdirp d))
    (mock-config whome (m :url))
    (spit (util/path-join whome "auth.json") "{}")
    (def wstore (util/path-join whome "history.jsonl"))
    (def saved {:home (os/getenv "NODECODE_HOME") :cwd (os/cwd) :self client/self-argv})
    (os/setenv "NODECODE_HOME" whome)
    (paths/set-home!)
    (set client/self-argv (bin))
    (var proc nil)
    (defer (do
             (set client/jail nil)
             (set jail/plan nil)
             (set client/self-argv (saved :self))
             (os/setenv "NODECODE_GATEWAY_OPERATOR_TOKEN" nil)
             (os/cd (saved :cwd))
             (os/setenv "NODECODE_HOME" (saved :home))
             (paths/set-home!)
             (when (store/owned-elsewhere? wstore)
               (when-let [pid (get (store/read-owner wstore) "pid")] (try (sys/pid-kill-tree pid) ([_] nil))))
             (when proc (try (os/proc-kill proc) ([_] nil)))
             ((m :close))
             (util/rm-rf wout))
      # The folder the launch is made from is the one the jail may write.
      (os/cd wfolder)
      (def refusal (jail/preflight wstore))
      (os/cd (saved :cwd))
      (check (nil? refusal) (string "the preflight lets it run: " refusal))
      (check (and jail/plan (jail/plan :windows)) "a Windows plan")
      (def [ok found] (protect (client/find-or-start wstore :seconds 60)))
      (def log (util/slurp-or (paths/log-path)))
      (check ok (string "the jailed organism serves: " found "\n-- its log:\n" log))
      (when ok
        (def [port p] found)
        (set proc p)
        (check (util/file? (util/path-join whome "sandbox" "acl-applied")) "jail-run laid the ACLs down")
        (def conn (client/connect port :token (os/getenv "NODECODE_GATEWAY_OPERATOR_TOKEN")))
        (def sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" wfolder}}) ["response" "session_id"]))
        (check sid "a session")
        ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
        (def probe (string/format ```
(string "probe:" (os/getenv "NODECODE_SANDBOXED")
        ":" (if (try (slurp %j) ([_] nil)) "read" "denied")
        ":" (try (do (spit %j "in") "wrote") ([_] "refused"))
        ":" (try (do (spit %j "out") "wrote") ([_] "refused"))
        ":end")
``` (util/path-join whome "auth.json") (util/path-join wfolder "inside.txt") (util/path-join wout "escaped.txt")))
        (array/push (m :script) {:tools [{:name "eval" :input {"form" probe}}]})
        (array/push (m :script) {:text "probed"})
        (def st (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" "probe the jail"}}))
        (check (= "accepted" (st "status")) (string/format "%j" st))
        (var result nil)
        (def seen @[])
        (try
          (ev/with-deadline 60
            (while (nil? result)
              (def f ((conn :recv)))
              (when (nil? f) (array/push seen "closed") (break))
              (def text (string/format "%j" f))
              (array/push seen (if (string/find "\"error\"" text) text (string/slice text 0 (min 300 (length text)))))
              # The eval's answer, not the form the tool call streams.
              (when-let [hit (peg/match ~(any (+ (* (<- (* "probe:" (any (range "09")) ":" (+ "read" "denied")
                                                          ":" (+ "wrote" "refused") ":" (+ "wrote" "refused")))
                                                     ":end")
                                                  1))
                                        text)]
                (when (first hit) (set result (first hit))))))
          ([e] nil))
        (def wine (os/getenv "NODECODE_UNDER_WINE"))
        (when wine
          (eprint "  (skipped: " wine " keeps no ACL entries) auth.json denied and the profile unwritten inside the jail"))
        (check (if wine
                 (and result (string/has-prefix? "probe:1:" result) (string/find ":wrote:" result))
                 (= "probe:1:denied:wrote:refused" result))
               (string "inside: sandboxed, auth.json denied, the folder written, the account's profile not: "
                       result "\n-- the provider was asked " (length (m :requests)) " times; frames:\n"
                       (string/join seen "\n") "\n-- its log (" (paths/log-path) "):\n" (util/slurp-or (paths/log-path))))
        (check (= "in" (util/slurp-or (util/path-join wfolder "inside.txt"))) "the folder holds what it wrote")
        (unless wine
          (check (not (util/exists? (util/path-join wout "escaped.txt"))) "nothing escaped"))
        (def owner (store/read-owner wstore))
        (check (= port (owner "port")) "the gateway binds the plan's port")
        (try (ev/with-deadline 10 (client/command conn {"type" "shutdown"})) ([_] nil))
        ((conn :close))
        (check (wait-until |(not (store/owned-elsewhere? wstore)) 30) "a shutdown lets the store go")
        (check (= 0 (ev/with-deadline 30 (client/wait-ended p))) "and jail-run exits with the organism's 0")
        (set proc nil)))))

(windows-only "Windows' jail: a sandboxed line shell attaches to its jailed organism"
  # `nodecode --sandbox` itself, from source with the sandbox offered: the
  # shell with no console (console-less.janet), its lines from a pipe, its
  # organism spawned through jail-run under the restricted token.
  (fn []
    (def shome (util/path-join root (string "jail-shell-home-" (os/getpid))))
    (util/rm-rf shome)
    (util/mkdirp shome)
    (def m (mock/start))
    (mock-config shome (m :url))
    (def sstore (util/path-join shome "history.jsonl"))
    (def senv (merge (os/environ) env {"NODECODE_HOME" shome "NODECODE_LINE_SHELL" "1"
                                       "NODECODE_GATEWAY_OPERATOR_TOKEN" nil
                                       # Windows spells it Path: one entry, not two
                                       "PATH" nil}))
    (def proc (os/spawn ["janet" (util/path-join (os/cwd) "test/console-less.janet") (dyn :executable) ;(slice offered 1) "--sandbox"]
                        :pe (merge senv {:in :pipe :out :pipe :err :pipe :cd (os/cwd)})))
    (def out @"")
    (def reading (ev/spawn (while (ev/read (proc :out) 4096 out))))
    (def reading-err (ev/spawn (while (ev/read (proc :err) 4096 out))))
    (defer (do (when (store/owned-elsewhere? sstore)
                 (when-let [pid (get (store/read-owner sstore) "pid")] (try (sys/pid-kill-tree pid) ([_] nil))))
             (try (os/proc-kill proc) ([_] nil))
             ((m :close)))
      # The banner names the session the shell opened; /sessions, asked
      # once the shell is up, lists it as a row, from the organism.
      (defn banner-sid [] (first (or (peg/match ~(any (+ (* "· " (<- (* "s-" (some :w))) "\n") 1)) out) [])))
      (defn session-row [] (when-let [sid (banner-sid)] (string/find (string "\n" sid "  ") out)))
      (check (wait-until banner-sid 90) (string "the shell opened a session: " out))
      (ev/write (proc :in) "/sessions\n")
      (unless (wait-until session-row 30)
        (eprint "  (no answer to the first /sessions in 30 s: asked again)")
        (ev/write (proc :in) "/sessions\n"))
      (def answered (wait-until session-row 30))
      (unless answered
        # Where the shell is stuck: its threads' stacks (MSYS2's gdb, on
        # GitHub's runners), and the processes it started.
        (def parents (sys/process-parents))
        (defn children [pid] (seq [[c pp] :pairs parents :when (= pp pid)] c))
        (def shell-pids (children (proc :pid)))
        (eprint "  the helper " (proc :pid) " started " (string/format "%j" shell-pids))
        (each sp shell-pids
          (eprint "  the shell " sp " has children " (string/format "%j" (children sp)))
          (each c (children sp) (eprint "    " c " has children " (string/format "%j" (children c)))))
        (def gdb (some |(when (util/file? $) $) ["C:/msys64/mingw64/bin/gdb.exe" "C:/msys64/usr/bin/gdb.exe"]))
        (if gdb
          (each sp shell-pids
            (def r (util/run [gdb "-p" (string sp) "-batch" "-ex" "info threads" "-ex" "thread apply all bt 25"]))
            (eprint "  -- gdb on the shell " sp ":\n" (r :out) (r :err)))
          (eprint "  (no gdb here to show the shell's stacks)")))
      (check answered
             (string "the shell answered from its jailed organism: " out "\n-- the organism's log:\n"
                     (util/slurp-or (util/path-join shome "nodecode.log"))))
      (def settings (json/decode (or (util/slurp-or (util/path-join shome "sandbox" "srt-settings.json")) "null")))
      (def plan-port (get-in settings ["windows" "env" "NODECODE_GATEWAY_PORT"]))
      (check plan-port "the launch wrote a Windows jail")
      (def owner (store/read-owner sstore))
      (check (and owner (= plan-port (string (owner "port")))) (string/format "the gateway binds the plan's port: %j %j" owner plan-port))
      (check (util/file? (util/path-join shome "sandbox" "acl-applied")) "jail-run laid the ACLs down")
      (check (and owner (util/pid-live? (owner "pid"))) "the organism runs")
      (check (hs/mark-object shome) "the home is marked")
      (ev/write (proc :in) "/quit\n")
      (ev/close (proc :in))
      (check (= 0 (ev/with-deadline 60 (os/proc-wait proc))) (string "the shell leaves: " out))
      (check (wait-until |(not (store/owned-elsewhere? sstore)) 60) "and the jailed organism lets the store go")
      (def plain (util/run [;(bin) "serve" "--store" sstore] :env (merge env {"NODECODE_HOME" shome})))
      (check (= 1 (plain :code)) "a plain launch of the marked home is refused")
      (check (string/find "this home has run under --sandbox since" (plain :err)) (plain :err)))))

(each d [account folder outside] (util/rm-rf d))
(deftest "a key saved as a member of its own holds --sandbox back until it is split, then has its stand-in"
  (def f (util/path-join home "auth.json"))
  (spit f (json/encode {"openrouter" {"type" "api" "key" "made-up-or"}}))
  (check (deep= @["openrouter"] (jail/unsplit-keys)) "the jail is told of it")
  (check (index-of "openrouter.ai" (jail/provider-hosts)) "and of where it goes")
  (secrets/split-auth-secrets)
  (check (nil? (jail/unsplit-keys)) "split, none is left there")
  (check (find |(= "openrouter.ai" ($ 1)) (jail/secret-files)) "its file is masked for its provider's host")
  (check (not (string/find "made-up-or" (slurp f))) "auth.json holds it no more")
  (os/rm (secrets/provider-secret-file "openrouter"))
  (os/rm f))

(finish)
