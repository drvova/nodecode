# jail.janet -- `nodecode --sandbox`: the organism in an OS jail, the shell
# outside it.
#
# SPDX-License-Identifier: MIT
#
# Upstream: gateway/sandbox.lisp (the mark and `sandbox review|release` are
# home-sandbox.janet's).  The jail is Anthropic's sandbox-runtime (`srt`:
# bubblewrap, seccomp and a domain-allowlisting proxy on Linux).  The shell
# cannot run inside it -- bubblewrap gives the jail no controlling terminal
# -- so a sandboxed launch keeps the shell on the host and fronts a `serve`
# that srt wraps (client.janet's spawn-organism, through `client/jail`).
# The jail has its own network namespace: the gateway inside it binds a
# port the launcher chose (NODECODE_GATEWAY_PORT), the shell listens on that
# same loopback port on the host and hands the listening socket to the jail
# as its stdout, and a socat inside accepts on it and forwards each
# connection to the gateway -- so the shell's ordinary attach, by the port
# the store's .owner names, reaches the jailed gateway.  The jail never
# makes a unix socket of its own: srt's seccomp filter stays on and refuses
# every one, and the jail's /tmp is a private one.  Every secret file under
# secrets/ (providers.<id>.api_key) is masked: inside the jail it reads as a
# sentinel, and the proxy swaps the real key back only on egress to that
# provider's host.
#
# What the launcher itself reads -- config.jsonc (the providers, hence the
# hosts a real key is injected toward), sandbox.jsonc, secrets/ -- is
# write-denied in the jail, and the jail keeps a cache of its own.
#
# Offered only while main.janet's `offer-sandbox` is on, as upstream's
# *OFFER-SANDBOX*; off in 0.1.23.
#
# Windows has no srt, namespaces or seccomp: there the jail is Windows' own
# (`windows-acl`, `run-main`, ncsys's win-native-sandbox block).  The
# organism runs under a restricted token (every privilege dropped but
# change-notify; restricting SIDs this home's jail SID, Everyone, Users,
# RESTRICTED and the logon session), so beside the account's own access each
# file it opens must be granted to one of those as well.  The account's
# profile is the account's alone, so all of it -- ~/.ssh, the cloud
# credentials, other agents' homes -- is closed to the jail, as $HOME's
# denyRead closes it on Linux; srt's allowRead and allowWrite become grants
# to the jail SID on the folder, the home, the executable's folder and
# git's files, and denyRead and denyWrite deny entries for it on auth.json,
# operator-token, backups/, the config the launcher reads, secrets/, the
# mark and the executable.  The gateway binds the launch's port on the
# host's loopback (no namespace to bridge into), and `nodecode jail-run`
# stands where srt stands: it lays the ACLs down, starts the serve under the
# token, and waits for it.  What Windows does not get: no domain allowlist
# (a restricted token does not confine sockets; the Windows Filtering
# Platform needs an administrator), and no masked keys (no proxy puts the
# real one back), so secrets/ reads as itself inside, write-denied.

(import ./util)
(import ./sys)
(import ./json)
(import ./paths)
(import ./config)
(import ./provider)
(import ./secrets)
(import ./store)
(import ./client)
(import ./background)
(import ./home-sandbox)

(def default-domains
  "The hosts every jailed organism may reach: its own account and hub, the
  models catalog, and the cells repository."
  ["nodecode.ai" "api.nodecode.ai" "models.dev" "github.com" "api.github.com"
   "codeload.github.com" "objects.githubusercontent.com" "raw.githubusercontent.com"])

(def default-deny-read
  "What a jailed organism never reads: other agents' homes and credential
  stores, and the sockets that are a way out of a jail (docker, X11)."
  ["~/.ssh" "~/.gnupg" "~/.aws" "~/.azure" "~/.config/gcloud" "~/.kube" "~/.docker"
   "~/.netrc" "~/.git-credentials" "~/.claude" "~/.codex" "~/.cursor" "~/.config/gh"
   "/var/run/docker.sock" "/run/docker.sock" "/tmp/.X11-unix"])

(def home-read
  "What of the user's home a jailed organism still reads besides its folder,
  its own home and its cache: git's identity and ignores, never its
  credentials."
  ["~/.gitconfig" "~/.config/git/config" "~/.config/git/ignore"])

(def settings-name
  "The generated srt settings file's name under <home>/sandbox/."
  "srt-settings.json")

(def socket-path-room
  "How long srt's temporary directory's name may be: srt names its proxy
  sockets claude-socks-<16 hex>.sock under it, and a unix socket's whole
  path fits in 107 bytes."
  72)

(defn- dir-name
  "PATH as a directory name: with one trailing slash."
  [path]
  (string (string/trimr (string path) "/") "/"))

(defn home-path
  "RELATIVE under HOME."
  [home relative]
  (string (dir-name home) relative))

(defn srt-temporary-directory
  "Where srt keeps what it makes for one jail of HOME -- its proxy sockets
  and the stand-ins it masks secrets with: srt's TMPDIR, write-denied inside
  the jail.  Not /tmp, which the jail sees as an empty one of its own."
  [home]
  (home-path home "sandbox/srt/"))

(defn jail-temporary-directory
  "The temporary directory srt hands the jail as TMPDIR (CLAUDE_CODE_TMPDIR):
  under HOME, the jail's own, never shared with another sandbox on the host."
  [home]
  (home-path home "sandbox/tmp/"))

(defn expand
  "ENTRY with a leading ~/ expanded to the user's home directory."
  [entry]
  (if (string/has-prefix? "~/" entry)
    (string (dir-name (paths/account-home)) (string/slice entry 2))
    entry))

(defn- uid [] (os/stat "/proc/self" :uid))

(defn jail-sid
  "HOME's jail SID on Windows: S-1-9 (a resource manager's authority), a
  nodecode tag, then four words of HOME's digest -- the same SID at every
  launch of one home, never one an account or group holds."
  [home]
  (def hex (util/sha256-hex (string "nodecode-jail:" (string/ascii-lower (string/trimr (string home) "/\\")))))
  (string "S-1-9-1852793699-"
          (string/join (seq [i :range [0 4]] (string (scan-number (string/slice hex (* 8 i) (* 8 (inc i))) 16))) "-")))

(defn run-directory
  "The user's runtime directory, whose sockets (dbus, the ssh agent) a jail
  must not reach: XDG_RUNTIME_DIR, else /run/user/<uid>."
  []
  (def named (util/trim (or (os/getenv "XDG_RUNTIME_DIR") "")))
  (cond
    (not (empty? named)) named
    util/windows? nil
    (when-let [u (uid)] (string "/run/user/" u))))

(defn policy
  "The operator's additions from <HOME>/sandbox.jsonc as a table --
  {:allowed-domains :deny-read :allow-read :allow-write}, each a list of
  strings -- or nil when there is no file; a file that does not parse is an
  error naming it."
  [home]
  (def path (home-path home "sandbox.jsonc"))
  (when (util/exists? path)
    (def [ok object] (try [true (json/decode-jsonc (slurp path))] ([e] [false e])))
    (unless ok (error (string path " does not parse: " object)))
    (defn strings [key]
      (def v (when (dictionary? object) (get object key)))
      (if (indexed? v) (filter string? v) @[]))
    {:allowed-domains (strings "allowed_domains")
     :deny-read (strings "deny_read")
     :allow-read (strings "allow_read")
     :allow-write (strings "allow_write")}))

(defn hidden-files
  "The files of HOME a jail must not read: the store of keys and sign-in
  tokens, the gateway's token, the backups (each one this home whole), the
  link secret, and every file under secrets/ that is not MASKED (a list of
  paths)."
  [home &opt masked]
  (def masked (or masked []))
  (def sdir (home-path home "secrets"))
  (array/concat
    (map |(home-path home $) ["auth.json" "operator-token" "backups/" "link/state.json"])
    (seq [name :in (sort (util/list-dir sdir))
          :let [p (string (dir-name sdir) name)]
          :when (not (index-of p masked))]
      p)))

(defn user-homes
  "The user's home directories the jail read-denies whole: the one $HOME
  names, and the account's own (its passwd entry) when $HOME names another."
  []
  # A $HOME pointed elsewhere -- a wrapper, sudo, a CI user -- would
  # otherwise leave the account's real home, ~/.ssh with it, readable.
  (distinct (filter identity [(dir-name (paths/account-home))
                              (unless util/windows?
                                (when-let [h (background/passwd-home)] (dir-name h)))])))

(defn- string-list
  "ITEMS without nils, each kept once in its first place."
  [items]
  (def seen @{})
  (def out @[])
  (each x items
    (when (and x (not (seen x))) (put seen x true) (array/push out x)))
  out)

(defn settings
  "The srt settings object for a jail around HOME's organism working in
  FOLDER, ready for json/encode.  BINARY is the executable the jail runs and
  SRT-DIR where srt is installed (both write-denied, so nothing inside can
  rewrite what runs it, and read-allowed); POLICY the operator's additions
  (`policy`); SECRET-FILES a list of [PATH HOST], each masked and injected
  only toward HOST; PROVIDER-HOSTS the hosts the configured providers are
  served at; HIDDEN the files of HOME it must not read (`hidden-files`).
  With DENY-HOME (the default) the user's whole home directory is
  read-denied and only the folder, HOME, the binary's and srt's trees and
  `home-read` read back.  EXISTS decides which entries are mounted (srt
  refuses a path that is not there); RUN-DIR, the runtime directory denied,
  defaults to `run-directory`'s (false: none)."
  [&named home folder binary srt-dir policy secret-files provider-hosts hidden
   deny-home exists run-dir]
  (def deny-home (if (nil? deny-home) true deny-home))
  (def exists (or exists util/exists?))
  (def run-dir (if (nil? run-dir) (run-directory) run-dir))
  (def policy (or policy {}))
  (def home-dir (dir-name home))
  (def folder-dir (dir-name folder))
  (def binary-dir (when binary (dir-name (util/dirname binary))))
  (defn present [paths] (filter |(and $ (try (exists $) ([_] false))) paths))
  (defn expanded [key] (map expand (or (policy key) [])))
  (def domains (string-list [;(or provider-hosts []) ;default-domains ;(or (policy :allowed-domains) [])]))
  (def deny-read
    (string-list
      (present [;(if deny-home (user-homes) [])
                # the host's /tmp, whose sockets (tmux, agents, a desktop's
                # input) are ways out: the jail's /tmp is an empty one of its own
                "/tmp"
                ;(map expand default-deny-read)
                ;(if run-dir [run-dir] [])
                ;(or hidden [])
                ;(expanded :deny-read)])))
  (def allow-read
    (string-list
      (if deny-home
        (present [folder-dir home-dir binary-dir (when srt-dir (dir-name srt-dir))
                  ;(map expand home-read)
                  ;(expanded :allow-read)
                  ;(expanded :allow-write)])
        [])))
  (def allow-write (string-list [folder-dir home-dir ;(expanded :allow-write)]))
  (def deny-write
    (string-list [(home-path home "sandbox.jsonc")
                  (home-path home "config.jsonc")
                  (home-path home (string "sandbox/" settings-name))
                  (home-path home (string "sandbox/" home-sandbox/mark-name))
                  # srt's own temporary directory: its proxy sockets and the
                  # stand-ins it masks secrets with
                  (srt-temporary-directory home)
                  (home-path home "secrets/")
                  binary
                  (when srt-dir (dir-name srt-dir))]))
  # Only the key's own span is masked: a whole-file mask carries the file's
  # trailing newline back into the header it is substituted into, which the
  # proxy then refuses to forward.  No key found: the file is denied.
  (def masks (seq [[path host] :in (or secret-files [])]
               @{"path" path "mode" "mask" "extract" "^\\s*(\\S+)"
                 "onExtractNoMatch" "deny" "injectHosts" @[host]}))
  # No allowAllUnixSockets: it would turn srt's seccomp filter off, and with
  # it the jail could reach every unix socket it can see.
  (def network @{"allowedDomains" domains "deniedDomains" @[]})
  (unless (empty? masks) (put network "tlsTerminate" @{}))
  @{"network" network
    "filesystem" @{"denyRead" deny-read "allowRead" allow-read
                   "allowWrite" allow-write "denyWrite" deny-write}
    "credentials" @{"files" masks}})

(defn- url-host
  "The host URL names, or nil."
  [url]
  (when (string? url)
    (def m (peg/match ~(* (+ "https" "http" "wss" "ws") "://" (? (* (some (if-not (set "@/") 1)) "@"))
                          (+ (* "[" (<- (some (if-not "]" 1))) "]") (<- (some (if-not (set ":/?#") 1)))))
                      url))
    (when m (first m))))

(defn local-endpoint?
  "Whether URL's host is a machine of the operator's own: localhost, a
  .local, .localhost or tailnet (.ts.net) name, or a loopback, private (RFC
  1918, fc00::/7), shared tailnet (100.64/10) or link-local address."
  [url]
  (def host (string/ascii-lower (or (url-host url) "")))
  (def octets (map scan-number (string/split "." host)))
  (and (not (empty? host))
       (or (truthy? (index-of host ["localhost" "::1"]))
           (truthy? (some |(string/has-suffix? $ host) [".localhost" ".local" ".ts.net"]))
           (and (truthy? (string/find ":" host)) (truthy? (index-of (string/slice host 0 (min 2 (length host))) ["fc" "fd"])))
           (and (= 4 (length octets)) (all int? octets)
                (let [[a b] octets]
                  (or (= a 127) (= a 10) (and (= a 172) (<= 16 b 31)) (and (= a 192) (= b 168))
                      (and (= a 100) (<= 64 b 127)) (and (= a 169) (= b 254))))))))

(defn provider-base-url
  "The base provider ID is served at: its entry's base_url, else its
  dialect's default endpoint; nil when neither names one."
  [id]
  (def spec (get (provider/providers) id (when (provider/default-endpoints id) {})))
  (when spec
    (def d (provider/dialect-of id spec))
    (def base (get spec "base_url"))
    (if (and (string? base) (not (util/blank? base))) base (when d (provider/default-endpoints d)))))

(defn- provider-ids
  "The providers the jail may need to reach: those configured with an
  address or a credential, those auth.json holds a key for, and those whose
  key is kept under secrets/."
  []
  (def ids @{})
  (eachp [id entry] (or (config/get-in ["providers"]) {})
    (when (and (dictionary? entry) (some |(get entry $) ["base_url" "api_key" "api_key_env"]))
      (put ids id true)))
  (def auth (try (secrets/read-auth-file) ([_] nil)))
  (eachk id (or (when (dictionary? auth) (get auth "api_keys")) {}) (put ids id true))
  (each id (try (secrets/secret-file-provider-ids) ([_] [])) (put ids id true))
  (sort (keys ids)))

(defn provider-hosts
  "The hosts the configured providers are served at, loopback and other
  machines of the operator's own left out (they are not reachable from the
  jail anyway)."
  []
  (sort (distinct (seq [id :in (provider-ids)
                        :let [base (try (provider-base-url id) ([_] nil))
                              host (url-host base)]
                        :when (and host (not (empty? host)) (not (local-endpoint? base)))]
                    host))))

(defn secret-files
  "A list of [PATH HOST]: every providers.<id>.api_key under the secrets
  directory whose provider has a host to inject it toward."
  []
  (def dir (secrets/secrets-dir))
  (seq [name :in (sort (util/list-dir dir))
        :when (and (string/has-prefix? "providers." name) (string/has-suffix? ".api_key" name)
                   (> (length name) (length "providers..api_key")))
        :let [id (string/slice name (length "providers.") (- (length name) (length ".api_key")))
              host (url-host (try (provider-base-url id) ([_] nil)))]
        :when (and host (not (empty? host)))]
    [(string (dir-name dir) name) host]))

(defn srt-program
  "The srt executable: $NODECODE_SRT, else `srt` on PATH; nil when neither."
  []
  (def named (util/trim (or (os/getenv "NODECODE_SRT") "")))
  (if (not (empty? named))
    (when (util/exists? named) named)
    (when-let [found (util/which "srt")]
      (try (os/realpath found) ([_] found)))))

(defn srt-tree
  "The installed srt package SRT runs from -- its bin link resolved and up
  to the folder holding package.json -- which the jail reads (its seccomp
  helper runs inside) and never writes; nil when it cannot be named."
  [srt]
  (when-let [real (try (os/realpath srt) ([_] nil))]
    (var dir (util/dirname real))
    (var found nil)
    (repeat 4
      (when (and (nil? found) (util/file? (util/path-join dir "package.json"))) (set found dir))
      (set dir (util/dirname dir)))
    (dir-name (or found (util/dirname real)))))

(defn ensure-launcher-files
  "Make HOME's sandbox.jsonc and config.jsonc, empty, when either is absent:
  the launcher reads both, so the jail must never be the one to create them.
  srt write-denies an absent path by binding a placeholder over it, which
  the jailed organism could not read its config through.  => the files made."
  [home]
  (seq [name :in ["sandbox.jsonc" "config.jsonc"]
        :let [path (home-path home name)]
        :when (not (util/exists? path))]
    (unless (util/dir? home) (util/mkdirp home) (util/owner-only! home 8r700))
    (util/write-atomic path "{}\n")
    (util/owner-only! path 8r600)
    path))

(defn unsplit-keys
  "The provider ids auth.json still holds an API key for: keys a jail could
  only be given whole, so --sandbox asks for `nodecode secrets split` first."
  [&opt auth-path]
  (def auth (try (secrets/read-auth-file auth-path) ([_] nil)))
  (def keys-object (when (dictionary? auth) (get auth "api_keys")))
  (when (and (dictionary? keys-object) (not (empty? keys-object)))
    (sort (keys keys-object))))

(defn socat-accepts-a-descriptor?
  "Whether the socat on PATH takes a listening socket it is handed (its
  ACCEPT-FD address, socat 1.7.4 and later)."
  []
  (def r (try (util/run ["socat" "-h"]) ([_] nil)))
  (truthy? (and r (string/find "ACCEPT-FD" (r :out)))))

(defn gateway-supervises?
  "Whether this home's background gateway is installed and STORE-PATH is
  the store it serves (upstream's GATEWAY-SUPERVISES-P)."
  [store-path]
  (and (= store-path (paths/store-path))
       (not (empty? (background/gateway-units-serving)))))

(defn- plural [n word] (if (= n 1) word (string word "s")))

(defn requirements
  "Why `--sandbox` cannot run here, as one sentence, or nil when it can.
  OS defaults to this machine's."
  [store-path &named os]
  (def os (or os (os/which)))
  (def home (paths/home))
  (def linux (= os :linux))
  (cond
    (not (or linux (= os :windows)))
    "--sandbox runs on Linux and Windows for now; the macOS jail is not yet wired"
    (and linux (nil? (srt-program)))
    "--sandbox needs srt, Anthropic's sandbox runtime: npm install -g @anthropic-ai/sandbox-runtime (or set NODECODE_SRT to it)"
    (and linux (nil? (util/which "bwrap")))
    "--sandbox needs bubblewrap: install bwrap"
    (and linux (nil? (util/which "socat")))
    "--sandbox needs socat"
    (and linux (not (socat-accepts-a-descriptor?)))
    "--sandbox needs socat 1.7.4 or later: the jail takes its one way in as a listening socket (socat's ACCEPT-FD)"
    (and linux (> (length (srt-temporary-directory home)) socket-path-room))
    (string "this home's path is too long for srt's sockets under it (" (srt-temporary-directory home)
            "): use -p NAME for a home with a shorter one")
    (try (gateway-supervises? store-path) ([_] false))
    "the background gateway serves this home unsandboxed: `nodecode gateway off' first, or use -p NAME for another home"
    (try (store/owned-elsewhere? store-path) ([_] false))
    "an organism already runs this home unsandboxed: quit its shells or `nodecode gateway off', or use -p NAME for another home"
    (unsplit-keys)
    (let [ids (unsplit-keys)]
      (string "auth.json still holds the API " (plural (length ids) "key") " of " (string/join ids ", ")
              ": `nodecode secrets split' moves each into a file of its own, which the jail sees only as a stand-in"))))

(def jail-script
  "What runs first inside the jail, under srt's seccomp filter: the
  listening socket the shell handed in on stdout moves to descriptor 3 and
  stdout goes back to the log; a jail without the filter stops here, before
  anything of the folder loads; a socat accepts each connection on the
  socket and forwards it to the gateway's port inside the jail; the serve
  runs with the socket closed.  $0 is the port, the rest the serve argv."
  ``exec 3>&1 1>&2
if ! grep -q '^Seccomp:[[:space:]]*2' /proc/self/status; then
  echo 'nodecode: --sandbox found no seccomp filter on the jail, so it could reach the unix sockets of the host; it does not run without one (srt applies it on x64 and arm64)' >&2
  exit 78
fi
socat ACCEPT-FD:3,fork TCP4:127.0.0.1:"$0" &
exec 3>&- "$@"``)

(defn native-path
  "PATH as Windows names it: no trailing separator, backslashes."
  [path]
  (string/replace-all "/" "\\" (string/trimr (string path) "/\\")))

(defn windows-acl
  "SETTINGS (`settings`'s object) as Windows ACL entries for HOME's jail
  SID: a list of [PATH MODES], MODES of :read, :modify, :deny-read and
  :deny-write.  The user's home and the host's /tmp are left out of the
  denials: neither is granted to the jail, so the restricted token closes
  them already, and a denial inherited over a whole profile would rewrite
  every ACL under it."
  [settings home]
  (def fs (settings "filesystem"))
  (def skip @{})
  (each h (user-homes) (put skip (native-path h) true))
  (put skip (native-path "/tmp") true)
  (def modes @{})
  (def order @[])
  (defn add [path mode]
    (def p (native-path path))
    (unless (or (skip p) (empty? p))
      (unless (modes p) (put modes p @[]) (array/push order p))
      (unless (index-of mode (modes p)) (array/push (modes p) mode))))
  (each p (fs "allowWrite") (add p :modify))
  (each p (fs "allowRead") (unless (index-of (native-path p) (map native-path (fs "allowWrite"))) (add p :read)))
  (each p (fs "denyRead") (add p :deny-read))
  (each p (fs "denyWrite") (add p :deny-write))
  (seq [p :in order] [p (tuple ;(modes p))]))

(defn- apply-acl
  "Lay ACL (`windows-acl`'s entries) down for SID, each path that is there:
  once per policy, a stamp in HOME's sandbox/ folder saying which, since a
  folder's grant is inherited by everything under it and rewriting a big
  tree at every launch would be slow."
  [acl sid home]
  (def stamp-path (home-path home "sandbox/acl-applied"))
  (def stamp (util/sha256-hex (string sid "\n" (json/encode acl))))
  (unless (= stamp (util/trim (or (util/slurp-or stamp-path) "")))
    (each [path modes] acl
      (when (util/exists? path)
        (sys/acl-set path sid (map keyword modes))))
    (util/write-atomic stamp-path (string stamp "\n"))))

(defn run-main
  "The `jail-run` verb, Windows' srt: SETTINGS-PATH's ACLs laid down for
  the home's jail SID, then ARGV (after a `--`) run under the restricted
  token with the settings' environment over this one's (NODECODE_PRISTINE
  taken away), on this process's standard handles; exits with its code."
  [settings-path & argv]
  (def argv (if (= "--" (first argv)) (slice argv 1) argv))
  (when (empty? argv) (error "jail-run: no command to run"))
  (def object (json/decode (slurp settings-path)))
  (def w (get object "windows"))
  (unless w (error (string settings-path " holds no Windows jail")))
  (def home (util/dirname (util/dirname settings-path)))
  (apply-acl (w "acl") (w "sid") home)
  (def env (merge (os/environ) (w "env")))
  (put env "NODECODE_PRISTINE" nil)
  (def code (sys/jail-run (map string argv) env (w "sid")))
  (flush) (eflush)
  (os/exit code))

(defn wrap
  "ARGV, the serve's own, as the command line that runs it jailed: env sets
  the gateway port the jail binds, a runtime directory and a cache it may
  write, srt's own temporary directory (SRT-TEMPORARY) and the one it hands
  the jail (JAIL-TEMPORARY), and takes the shell's pristine marker away;
  srt jails the rest, and `jail-script` runs first inside it.  The serve's
  stdout must be the host-side listener on PORT (`call-with-stdout`)."
  [argv &named srt settings port run cache srt-temporary jail-temporary]
  # `sh -c SCRIPT A B ...' binds A to $0 and the rest to $1...: the port is
  # $0 and the serve argv is "$@" whole, so a word in it with a space (a
  # store path) stays one word.  srt's `--' is what keeps the words apart:
  # without it srt joins them into one string for bash.
  (defn directory-word [name directory] (string name "=" (string/trimr directory "/")))
  [;["env" "-u" "NODECODE_PRISTINE" "NODECODE_SANDBOXED=1"
     (string "NODECODE_GATEWAY_PORT=" port)
     (directory-word "XDG_RUNTIME_DIR" run)
     (directory-word "XDG_CACHE_HOME" (or cache (string (dir-name (util/dirname (string/trimr run "/"))) "cache/")))]
   ;(if srt-temporary [(directory-word "TMPDIR" srt-temporary)] [])
   ;(if jail-temporary [(directory-word "CLAUDE_CODE_TMPDIR" jail-temporary)] [])
   srt "--settings" settings "--" "sh" "-c" jail-script (string port)
   ;argv])

(var plan
  "In a sandboxed shell, what spawning its jailed organism takes --
  {:srt :settings :port :run :cache :srt-temporary :jail-temporary}, written
  by `preflight`; nil everywhere else."
  nil)

(defn windows-wrap
  "ARGV, the serve's own, as the command line that runs it jailed on
  Windows: the same program's `jail-run` with the settings file, which
  lays the ACLs down and runs ARGV under the restricted token."
  [argv settings]
  # The program is what comes before `serve': the executable alone, or
  # janet and the script it runs from source.
  (def program (take-while |(not= "serve" $) argv))
  [;(if (empty? program) [(first argv)] program) "jail-run" settings "--" ;argv])

(defn wrap-command
  "COMMAND, a serve argv, as this shell spawns it: unchanged outside a
  sandboxed shell; inside one, jailed (`wrap`, on Windows `windows-wrap`),
  to be spawned with the plan's listener as its stdout (`call-with-stdout`)."
  [command]
  (cond
    (not (and plan command)) command
    (plan :windows) (windows-wrap command (plan :settings))
    (wrap command ;(kvs plan))))

(defn listener
  "A socket listening on the host's loopback PORT: the jail's one way in,
  which its socat accepts on (`jail-script`)."
  [port]
  (net/listen "127.0.0.1" port))

(defn call-with-stdout
  "Call F with the stream a jailed serve's stdout must be -- a listener on
  the plan's loopback port -- or with nil outside a sandboxed shell, and
  answer what it answers.  This shell's own copy of the listener closes
  once F returns: the jail alone holds it, so the port refuses once the jail
  is gone."
  [f]
  # Windows' jail shares the host's loopback: the gateway binds the port
  # itself, and its stdout is the log as anywhere else.
  (if (or (nil? plan) (plan :windows))
    (f nil)
    (let [l (listener (plan :port))]
      (defer (net/close l) (f l)))))

(defn free-port
  "A loopback port nothing listens on now: bound, read and released."
  []
  (def s (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname s))
  (net/close s)
  port)

(defn preflight
  "Prepare a sandboxed launch of STORE-PATH's home: refuse with a sentence
  when it cannot run (`requirements`), else write the srt settings under
  <home>/sandbox/, pick the loopback port the jailed gateway binds, set
  `plan` and hand client.janet its spawn (`client/jail`), and answer nil."
  [store-path]
  (or (requirements store-path)
      (let [home (paths/home)
            windows (= :windows (os/which))
            srt (unless windows (srt-program))
            run (home-path home "sandbox/run/")
            cache (home-path home "sandbox/cache/")]
        # An absent policy or config file would be the jail's to create, and
        # the next launch would read it: each is made here, empty, and the
        # jail sees it write-denied.  The mark goes down before the settings
        # that deny writing it.
        (ensure-launcher-files home)
        (home-sandbox/mark! home)
        (def settings-path (home-path home (string "sandbox/" settings-name)))
        (def srt-temporary (srt-temporary-directory home))
        (def jail-temporary (jail-temporary-directory home))
        (def port (free-port))
        # Windows has no proxy to put a masked key back: the keys under
        # secrets/ read as themselves there (write-denied), none hidden.
        (def secret (if windows [] (secret-files)))
        (def binary (let [b (first (client/serve-program))]
                      (try (os/realpath (or (util/which b) b)) ([_] b))))
        (def object (settings :home home :folder (os/cwd)
                              :binary binary
                              :srt-dir (when srt (srt-tree srt))
                              :policy (policy home)
                              :secret-files secret
                              :hidden (hidden-files home (if windows
                                                           (map |(string (dir-name (home-path home "secrets")) $)
                                                                (util/list-dir (home-path home "secrets")))
                                                           (map first secret)))
                              :provider-hosts (provider-hosts)))
        (when windows
          (put object "windows"
               @{"sid" (jail-sid home)
                 "acl" (windows-acl object home)
                 "env" @{"NODECODE_SANDBOXED" "1" "NODECODE_GATEWAY_PORT" (string port)
                         "XDG_CACHE_HOME" (string/trimr cache "/")
                         "TMPDIR" (string/trimr jail-temporary "/") "TEMP" (string/trimr jail-temporary "/")
                         "TMP" (string/trimr jail-temporary "/")
                         "CLAUDE_CODE_TMPDIR" (string/trimr jail-temporary "/")}}))
        # The jailed gateway and this shell share a token minted for this
        # launch: the home's operator-token is read-denied in the jail.
        (os/setenv "NODECODE_GATEWAY_OPERATOR_TOKEN" (util/token 32))
        (each d [run cache srt-temporary jail-temporary]
          (util/mkdirp d)
          (util/owner-only! d 8r700))
        (util/write-atomic settings-path (json/encode object))
        (util/owner-only! settings-path 8r600)
        (set plan (if windows
                    {:windows true :settings settings-path :port port}
                    {:srt srt :settings settings-path :port port :run run :cache cache
                     :srt-temporary srt-temporary :jail-temporary jail-temporary}))
        (set client/jail {:wrap wrap-command :stdout call-with-stdout})
        nil)))
