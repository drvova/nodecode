# secrets.janet -- one secret per file: `nodecode secrets` moves the API
# keys auth.json holds into files of their own under <home>/secrets/.
#
# SPDX-License-Identifier: MIT
#
# auth.json holds every API key in one JSON object (api_keys.<id>.key). A
# sandbox can stand a sentinel in for a whole file and give the real value
# back only on the way out to the host the file is for; it cannot do that
# for one member of a JSON object. So each key goes to its own 0600 file,
# secrets/providers.<id>.api_key (in a 0700 folder), and the credential
# chain reads that file after the config's api_key and before auth.json
# (provider.janet, `credential`). Upstream: gateway/secrets.lisp and the
# secret-file tier of engine/provider.lisp.

(import ./util)
(import ./json)
(import ./paths)
(import ./config)
(import ./registry)

(defn secrets-dir
  "The secrets folder: <home>/secrets."
  []
  (paths/home "secrets"))

(defn- present-text
  "X trimmed, or nil when it is no string or blank after the trim."
  [x]
  (when (bytes? x)
    (def t (string/trim (string x) " \t\r\n"))
    (unless (empty? t) t)))

(defn- credential-fail [& detail]
  (error {:provider-error (string "credential resolution failed: " ;detail) :retryable false}))

(defn failure-text
  "The words of an error raised here (a struct carrying :provider-error, or
  anything else)."
  [e]
  (if (and (dictionary? e) (e :provider-error)) (e :provider-error) (string e)))

(defn provider-secret-file
  "The file provider ID's key is kept alone in under DIR (default the
  secrets folder): providers.<ID>.api_key; nil for an id no file can be
  named for (empty, starting with a dot, or holding / \\ or NUL)."
  [id &opt dir]
  (when (and (bytes? id) (not (empty? id))
             (not (string/find "/" id)) (not (string/find "\\" id)) (not (string/find "\0" id))
             (not (string/has-prefix? "." id)))
    (util/path-join (or dir (secrets-dir)) (string "providers." id ".api_key"))))

(defn secret-file-regular?
  "Whether PATH names a regular file, a link to one included."
  [path]
  (= :file (os/stat path :mode)))

(defn provider-secret-key
  "Provider ID's key from its own secret file: the file's first line,
  whitespace trimmed; nil when no regular file is there. A file that cannot
  be read, or reads empty, raises a credential error -- under PROBE it reads
  as none."
  [id &named dir probe]
  (when-let [path (provider-secret-file id dir)]
    (when (secret-file-regular? path)
      (def [ok text] (try [true (string (slurp path))] ([e] [false e])))
      (def key (when ok (present-text (first (string/split "\n" text)))))
      (cond
        key key
        probe nil
        (not ok) (credential-fail "secret file " (util/basename path) " unreadable: " text)
        (credential-fail "empty secret file " (util/basename path))))))

(defn secret-file-provider-ids
  "The provider ids whose key is kept alone under DIR and reads as a key
  (probed), sorted; never a value."
  [&opt dir]
  (def dir (or dir (secrets-dir)))
  (sort (seq [name :in (util/list-dir dir)
              :when (and (string/has-prefix? "providers." name) (string/has-suffix? ".api_key" name)
                         (> (length name) (length "providers..api_key")))
              :let [id (string/slice name (length "providers.") (- (length name) (length ".api_key")))]
              :when (try (provider-secret-key id :dir dir :probe true) ([_] nil))]
          id)))

(defn write-secret-file
  "TEXT and a newline into FILE, created 0600 under a 0700 folder; an
  existing file is replaced, its mode kept at 0600."
  [file text]
  (def dir (util/dirname file))
  (unless (util/dir? dir)
    (util/mkdirp dir)
    (unless util/windows? (os/chmod dir 8r700)))
  (def tmp (string file ".tmp-" (os/getpid) "-" (util/token 4)))
  (def f (file/open tmp :wb))
  (unless util/windows? (os/chmod tmp 8r600))
  (file/write f (string text "\n"))
  (file/close f)
  (when (and util/windows? (util/exists? file)) (os/rm file))
  (os/rename tmp file)
  file)

# ------------------------------------------------------------ auth.json

(defn read-auth-file
  "The parsed auth.json object at PATH, or nil when the file is absent. One
  that is unreadable, past 1 MiB or not a JSON object raises a credential
  error: a store that cannot be trusted must stop, not read as empty."
  [&opt path]
  (def path (or path (paths/auth-path)))
  (when (util/exists? path)
    (def [ok text] (try [true (string (slurp path))] ([e] [false e])))
    # A jailed organism (`nodecode --sandbox`, NODECODE_SANDBOXED set) has
    # auth.json denied: its keys sit in secrets/, masked, and the store it
    # cannot read is no store there.
    (when (and (not ok) (not (util/blank? (os/getenv "NODECODE_SANDBOXED")))) (break nil))
    (unless ok (credential-fail "auth file unreadable: " text))
    (when (> (length text) (* 1024 1024)) (credential-fail "auth file exceeds the 1MiB bound"))
    (def [parsed v] (try [true (json/decode text)] ([_] [false nil])))
    (unless parsed (credential-fail "auth file is not valid JSON"))
    (unless (table? v) (credential-fail "auth file is not a JSON object"))
    v))

(defn auth-api-key
  "auth.json api_keys.<ID>.key, trimmed, or nil when absent or blank."
  [auth id]
  (present-text (get-in auth ["api_keys" id "key"])))

(defn- write-auth-file [path auth]
  (def dir (util/dirname path))
  (unless (util/dir? dir) (util/mkdirp dir) (unless util/windows? (os/chmod dir 8r700)))
  (def tmp (string path ".tmp-" (os/getpid) "-" (util/token 4)))
  (def f (file/open tmp :wb))
  (unless util/windows? (os/chmod tmp 8r600))
  (file/write f (json/encode auth 2) "\n")
  (file/close f)
  (when (and util/windows? (util/exists? path)) (os/rm path))
  (os/rename tmp path))

(defn inline-config-key-providers
  "The provider ids whose config.jsonc api_key is the key itself, not a
  !command: a key no file move reaches. Sorted."
  []
  (def entries (or (try (config/get-in ["providers"]) ([_] nil)) {}))
  (sort (seq [[id entry] :pairs entries
              :let [v (when (dictionary? entry) (present-text (get entry "api_key")))]
              :when (and v (not (string/has-prefix? "!" v)))]
          id)))

(registry/defl split-auth-secrets
  "Move every API key auth.json holds at api_keys.<id>.key to its own file
  under DIR, then take the moved entries out of auth.json, every other member
  kept. Returns {:moved ids :kept [[id reason] ...] :inline ids :dry-run bool}.
  DRY-RUN writes nothing and answers what would move. A file already holding
  the same key counts as moved, so a split that stopped half way finishes on
  the next run; one holding another key leaves both for the operator. Files
  are written before auth.json: an interruption leaves a key in both places,
  never in neither."
  [&named auth-path dir dry-run]
  (def auth-path (or auth-path (paths/auth-path)))
  (def dir (or dir (secrets-dir)))
  (def auth (read-auth-file auth-path))
  (def api-keys (when auth (get auth "api_keys")))
  (def moved @[])
  (def kept @[])
  (when (dictionary? api-keys)
    (each id (sort (keys api-keys))
      (def key (or (auth-api-key auth id) ""))
      (def file (provider-secret-file id dir))
      (cond
        (nil? file) (array/push kept [id "no file can be named for this id"])
        (empty? key) (array/push kept [id "its entry holds no key"])
        (secret-file-regular? file)
        (if (= key (provider-secret-key id :dir dir :probe true))
          (array/push moved id)
          (array/push kept [id (string (util/basename file) " holds another key; both left")]))
        (util/exists? file)
        (array/push kept [id (string (util/basename file) " is not a regular file")])
        (do (unless dry-run (write-secret-file file key))
          (array/push moved id)))))
  (when (and (not (empty? moved)) (not dry-run))
    (def fresh (or (read-auth-file auth-path) @{}))
    (when-let [ks (get fresh "api_keys")]
      (when (table? ks)
        (each id moved (put ks id nil))
        (when (empty? ks) (put fresh "api_keys" nil))))
    (write-auth-file auth-path fresh))
  {:moved moved :kept kept :inline (inline-config-key-providers) :dry-run (truthy? dry-run)})

(defn secret-file-names
  "The names of the files under the secrets folder DIR, sorted; never their
  contents."
  [&opt dir]
  (def dir (or dir (secrets-dir)))
  (filter |(= :file (os/stat (util/path-join dir $) :mode)) (util/list-dir dir)))

(defn- plural [n word] (if (= n 1) word (string word "s")))

(defn split-report-text
  "What `nodecode secrets split` prints for REPORT (split-auth-secrets)."
  [report]
  (def {:moved moved :kept kept :inline inline :dry-run dry-run} report)
  (def out @"")
  (if (empty? moved)
    (buffer/push out "auth.json holds no API key to move\n")
    (buffer/push out (if dry-run "would move" "moved") " " (string (length moved)) " "
                 (plural (length moved) "key") " from auth.json to secrets/: "
                 (string/join moved ", ") "\n"))
  (each [id reason] kept
    (buffer/push out "kept in auth.json: " id " (" reason ")\n"))
  (unless (empty? inline)
    (buffer/push out "still inline in config.jsonc, readable inside a sandbox; move by hand: "
                 (string/join inline ", ") "\n"))
  (when dry-run (buffer/push out "nothing written (--dry-run)\n"))
  (string out))

(defn answer
  "The `secrets` command line as [TEXT EXIT-CODE STREAM]: WORDS the arguments
  after `secrets`. `split` moves auth.json's API keys to files of their own,
  `split --dry-run` says what would move, `list` names the files; anything
  else is a refusal, 2 and :error. A key file or auth.json that cannot be read
  or written is 1 and :error."
  [words]
  (def words (tuple ;words))
  (try
    (cond
      (= words ["split"]) [(split-report-text (split-auth-secrets)) 0 :output]
      (= words ["split" "--dry-run"]) [(split-report-text (split-auth-secrets :dry-run true)) 0 :output]
      (= words ["list"])
      (let [names (secret-file-names)]
        [(if (empty? names) "secrets/ holds no file\n"
           (string "secrets/ holds " (length names) " " (plural (length names) "file") ":\n"
                   ;(map |(string "  " $ "\n") names)))
         0 :output])
      [(string "secrets: " (if (empty? words) "no verb" (string "unknown " (string/join words " ")))
               "; split [--dry-run] moves auth.json's API keys to secrets/, list names the files there")
       2 :error])
    ([e] [(failure-text e) 1 :error])))
