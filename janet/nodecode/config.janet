# config.janet -- config.jsonc and auth.json.
#
# SPDX-License-Identifier: MIT
#
# The config is JSONC the operator edits by hand; it is read whole, cached
# by mtime, and every reader asks for a path into it.  Every write goes
# through set-in!, a splice of one member (json/set-jsonc-path): comments,
# key order and every other byte of the file are kept, an object value
# merges and anything else replaces, and the file is replaced atomically,
# readable by its owner alone.  Secrets never live in the config: a provider
# names an environment variable or an entry of auth.json.

(import ./util)
(import ./json)
(import ./paths)

(def default-config
  {"general" {}
   "eval" {"isolation" "in-process" "yield_time_ms" 30000 "max_result_chars" 32000}
   "turn" {"max_rounds" 64 "max_tokens" 16000}
   "gateway" {"host" "127.0.0.1"}
   "fork" {"seconds" 900}
   "providers" {}})

# The last config that read, of the file at :path, as its stamp was then;
# :problem, why the file as it stands now does not read; :misfits, what
# take-misfits! left out of the one that did.
(var- cache nil)
(var- cache-path nil)
(var- cache-mtime nil)
(var- cache-problem nil)
(var- cache-misfits @[])

(var on-problem
  "A function of why config.jsonc stopped reading, called once a change to
  it, and of nil once it reads again or holds other misfits than before
  (boot.janet tells the operator)."
  nil)

(defn parse
  "config.jsonc's TEXT as its object, empty for none; one that does not
  parse, or is no object, raises why."
  [text]
  (def v (if (util/blank? (or text "")) @{} (or (json/decode-jsonc text) @{})))
  (unless (dictionary? v) (error "its root must be an object, {...}"))
  v)

(defn- read-file []
  (def text (util/slurp-or (paths/config-path)))
  (try (parse text) ([e] (error (string "config.jsonc: " e)))))

(def- shapes
  "The members whose readers open them as an object, a list or text:
  [PATH FITS WRITE], `*' any name, WRITE what to write there instead."
  (let [text [string? "text in quotes"]
        object (fn [inside] [dictionary? (string "an object, {" inside "}")])
        model (object `"provider": "...", "model": "..."`)]
    [;(seq [k :in ["general" "providers" "cells" "channels" "mcp" "tui" "gateway" "eval" "turn"]] [[k] ;(object "...")])
     ;(mapcat (fn [k] [[["general" k] ;model]
                       ;(seq [m :in ["provider" "model" "effort"]] [["general" k m] ;text])])
              ["default_model" "auxiliary_model" "decider_model"])
     [["failover"] ;(object `"chain": [...]`)]
     ;(seq [path :in [["failover" "chain"] ["backup"]]] [path indexed? "a list, [...]"])
     [["provider"] ;text]
     [["model"] ;text]
     [["cells" "*"] ;(object `"enabled": true`)]
     [["providers" "*"] ;(object `"sdk": "...", "base_url": "..."`)]
     ;(seq [m :in ["sdk" "dialect" "base_url" "endpoint" "api_key" "api_key_env" "proxy"]] [["providers" "*" m] ;text])
     [["providers" "*" "headers"] ;(object "...")]
     [["providers" "*" "models"] indexed? "a list, [...]"]]))

(defn take-misfits!
  "Take out of CONFIG, as parsed, each member written as something its
  readers cannot use (shapes), so they find it unset and the rest works.
  => a line for each, naming it and what to write."
  [config]
  (def out @[])
  (defn walk [at path trail fits write]
    (def [k & more] path)
    (each name (if (= k "*") (sort (keys at)) [k])
      (def v (get at name))
      (def here [;trail name])
      (cond (nil? v) nil
        (not (empty? more)) (walk v more here fits write)
        (not (fits v)) (do (put at name nil)
                         (array/push out (string (string/join here ".") " must be " write ", so it is not used"))))))
  (each [path fits write] shapes (walk config path [] fits write))
  out)

(defn- file-stamp
  "What says the file at P changed: its mtime (whole seconds), and its inode
  and size -- every write here is an atomic rename, a new inode, so another
  process's write in the same second as the last read is seen too (Windows
  reports no inode: there the size alone tells such a write)."
  [p]
  (when-let [st (os/stat p)] [(st :modified) (st :inode) (st :size)]))

(defn load
  "The whole config, defaults beneath the file.  A file edited into one
  that does not read changes nothing here: the settings from before stand
  till it reads again (problem says why it does not).  With none from
  before it raises."
  []
  (def p (paths/config-path))
  (def mtime (file-stamp p))
  (when (or (nil? cache) (not= p cache-path) (not= mtime cache-mtime))
    (def before (when (= p cache-path) cache))
    (def [ok v] (try [true (read-file)] ([e] [false e])))
    (unless (or ok before) (error v))
    (def said [cache-problem cache-misfits])
    (when ok (set cache-misfits (take-misfits! v)))
    (set cache (if ok (util/deep-merge default-config v) before))
    (set cache-path p)
    (set cache-mtime mtime)
    (set cache-problem (unless ok v))
    (when (and on-problem (not (deep= said [cache-problem cache-misfits])))
      (try (on-problem cache-problem) ([_] nil))))
  cache)

(defn invalidate "Have the next load read the file again." [] (set cache-mtime :unread))

(defn problem
  "Why config.jsonc as it stands does not read, nil when it does."
  []
  (def [ok e] (try [true (load)] ([e] [false e])))
  (if ok cache-problem e))

(defn get-in [path &opt dflt]
  (def v (util/get-path (load) (map string path)))
  (if (nil? v) dflt v))

(def redacted-secret
  "What a reader answers in place of a secret's value, and the one string
  set-in! will not write where a secret belongs."
  "[set]")

(def secret-key-suffixes
  "Member names whose string values hold a secret, matched with case, `_'
  and `-' set aside: api_key, apiKey and X-Api-Key alike."
  @["api_key" "token" "secret" "password" "passwd" "passphrase"
    "access_key" "private_key" "authorization" "cookie"])

(defn secret-key?
  "Whether KEY, a member name, holds a secret (upstream's SECRET-KEY-P)."
  [key]
  (defn bare [s] (string/ascii-lower (string/replace-all "-" "" (string/replace-all "_" "" (string s)))))
  (def name (bare key))
  (truthy? (some |(string/has-suffix? (bare $) name) secret-key-suffixes)))

(defn- redacted-leaves
  "The dotted paths where VALUE, written at PATH, would put the redaction
  sentinel over a secret: a secret-named member's (or its list's) leaf
  reading \"[set]\", or a URL carrying it anywhere."
  [path value]
  (def found @[])
  (defn walk [x keys]
    (cond
      (dictionary? x) (eachp [k v] x (walk v [;keys (string k)]))
      (indexed? x) (eachp [i v] x (walk v [;keys i]))
      (bytes? x)
      (let [name (find string? (reverse keys))]
        (when (if (and name (secret-key? name))
                (= (string x) redacted-secret)
                (and (string/find "://" x) (string/find redacted-secret x)))
          (array/push found (string/join (map string keys) "."))))))
  (walk value (map string path))
  found)

(defn misplaced-keys
  "Every top-level member of CONFIG named with a dot -- \"goal.check_seconds\"
  -- which nothing reads, since a dot does not nest a key: [name path] each,
  PATH the member it meant, by name."
  [config]
  (sort-by first
           (seq [k :keys (or config {}) :when (and (string? k) (string/find "." k))]
             [k (filter |(not= "" $) (string/split "." k))])))

(defn nested-spelling
  "The member at PATH holding VALUE as config.jsonc spells it nested:
  \"goal\": {\"check_seconds\": 1920}."
  [path value]
  (def leaf (cond (nil? value) "null"
                  (let [t (json/encode value)]
                    (cond (<= (length t) 60) t
                          (dictionary? value) "{...}"
                          "[...]"))))
  (defn spell [p] (string (json/encode (p 0)) ": "
                          (if (> (length p) 1) (string "{" (spell (slice p 1)) "}") leaf)))
  (spell (if (empty? path) [""] path)))

(defn- unused-text
  "One line naming each member of CONFIG nothing uses, a misfit or a
  misplaced one, and what to write instead; nil when there is none."
  [config]
  (def lines [;(take-misfits! config)
              ;(seq [[name path] :in (misplaced-keys config)]
                 (string (json/encode name) " is read by nothing, since a dot does not nest a key: write "
                         (nested-spelling path (get config name))))])
  (unless (empty? lines) (string "config.jsonc: " (string/join lines "; "))))

(defn start-notice
  "What starting the cells says of the config (upstream's %START-CELLS
  notice): a file that does not read, or the members it holds that nothing
  uses; nil when there is nothing to say."
  []
  (def [ok v] (try [true (read-file)] ([e] [false e])))
  (if ok (unused-text v)
    (string "cells started without shared config: " v)))

(defn- diff-line
  "The write's one-line diff: `channels.discord: set enabled, bot_token_env
  (2 added, 0 replaced)', ending with how many secret-named members moved."
  [path added replaced removed]
  (def dotted (string/join path "."))
  (def prefix (string dotted "."))
  (defn relative [leaf]
    (cond (= leaf dotted) nil
          (string/has-prefix? prefix leaf) (string/slice leaf (length prefix))
          leaf))
  (def moved [;added ;replaced])
  (def secrets (count |(secret-key? (last (string/split "." $))) [;moved ;removed]))
  (string dotted ": "
          (cond
            (not (empty? removed)) "removed"
            (empty? moved) "unchanged"
            (and (= 1 (length moved)) (nil? (relative (moved 0))))
            (if (empty? added) "replaced" "added")
            (string "set " (string/join (map |(or (relative $) "value") moved) ", ")
                    " (" (length added) " added, " (length replaced) " replaced)"))
          (if (pos? secrets) (string "; " (util/plural secrets "secret")) "")))

(defn set-in!
  "Write VALUE at PATH -- a list of member keys from the root -- into the
  config (or FILE, another JSONC document): one atomic write, every comment
  and every other byte of the file kept.  An object value merges into what
  is there member by member, never removing one; anything else replaces the
  member; :remove (or nil) takes the member out, separator and all.  A value
  that would write the redaction sentinel [set] over a secret, a document
  that does not read, or a path through a member that is not an object is
  refused and nothing is written.  The file is left alone when it already
  says VALUE.  => the one-line diff: `general.theme: replaced'."
  [path value &named file]
  (def path (if (bytes? path) [(string path)] (map string path)))
  (def value (if (nil? value) :remove value))
  (def bad (if (= value :remove) [] (redacted-leaves path value)))
  (unless (empty? bad)
    (error (string (string/join bad ", ") " would be written carrying \"" redacted-secret
                   "\", the string a secret reads as -- write only the members you mean to change, or :remove to take one out")))
  (def p (or file (paths/config-path)))
  (def existing (util/slurp-or p))
  # The splice reads only what it passes: a slip anywhere in the document
  # is the operator's to mend before anything is written into it.
  (unless (util/blank? (or existing ""))
    (try (json/decode-jsonc existing)
      ([e] (error (string "nothing was saved, since " (util/basename p) " does not parse (" e "): mend it first")))))
  (def [text added replaced removed] (json/set-jsonc-path (or existing "") path value))
  (unless (and (empty? added) (empty? replaced) (empty? removed))
    (util/mkdirp (util/dirname p))
    (def tmp (string p ".tmp-" (os/getpid) "-" (util/token 4)))
    (spit tmp text)
    (util/owner-only! tmp 8r600)
    (when (and util/windows? (util/exists? p)) (os/rm p))
    (os/rename tmp p)
    (unless file (invalidate)))
  (diff-line path added replaced removed))

(defn config-set
  "(config-set path value) -- write VALUE into config.jsonc at PATH, a list
  of keys (\'(\"goal\" \"check_seconds\")) or one key, and answer the diff it
  made as one line.  An object (a table or struct) merges into what is
  there, member by member; anything else replaces the member; :remove takes
  it out -- the only way one leaves.  Comments and every other byte of the
  file are kept.  A string path with dots is one top-level member nothing
  reads, so it is refused unless the file already holds that member; a
  value that would write [set] back over a secret is refused."
  [path value]
  (def steps
    (cond
      (bytes? path)
      (let [k (string path)
            config (try (read-file) ([_] nil))]
        (when (and (string/find "." k) (not (and (dictionary? config) (has-key? config k))))
          (error (string (string/format "%j" k) " would be one top-level member named with dots, and nothing reads it: a dot does not nest a key. A path is a list of keys: '("
                         (string/join (map |(string/format "%j" $) (filter |(not= "" $) (string/split "." k))) " ") ")")))
        [k])
      (indexed? path) (map string path)
      (error (string/format "a config path is a list of member keys, not %q" path))))
  (when (nil? value)
    (error "config-set: nil is ambiguous: write :null, false, or @[] for an empty array -- or :remove to take the member out"))
  (try (set-in! steps value)
    ([e] (error (string "config-set " (string/join steps ".") ": " e)))))

# --------------------------------------------------------------------- auth

# The one reader and the one writer of auth.json.  Every API key is
# api_keys.<id> = {provider, key}; /models > Connect once saved a key as a
# member of its own, <id> = {type, key}, and those are read as if they sat
# there too, and moved there by the next write.

(defn- auth-refusal [words]
  (error {:provider-error words :retryable false}))

(defn- keys-in-one-place
  "AUTH with each key saved as a member of its own under api_keys.  An
  api_keys entry holding a key stands: it is the one a turn was sent."
  [auth]
  (each id (keys auth)
    (def e (auth id))
    (when (and (not= id "api_keys") (dictionary? e) (string? (e "key")))
      (unless (table? (auth "api_keys")) (put auth "api_keys" @{}))
      (def held (let [k (get (auth "api_keys") id)] (if (dictionary? k) k {})))
      (when (util/blank? (held "key"))
        (put (auth "api_keys") id (put (merge e held {"provider" id "key" (e "key")}) "type" nil)))
      (put auth id nil)))
  auth)

(defn- parse-auth
  "[AUTH PROBLEM] of the file at PATH: nil and nil when it is absent or
  blank, else its object, or [WHY FAULT], what is wrong with it (never a
  byte of it) said after `auth file' and after its name."
  [path]
  (def [ok text] (if (util/exists? path) (try [true (string (slurp path))] ([e] [false (string e)])) [true ""]))
  (def [parsed v] (if ok (try [true (json/decode text)] ([e] [false e])) [false nil]))
  (cond
    # A jailed organism (NODECODE_SANDBOXED) has auth.json denied -- on
    # Windows the file is there and refuses its read: its keys sit in
    # secrets/, masked, and the store it cannot read is no store there.
    (not ok) (if (util/blank? (os/getenv "NODECODE_SANDBOXED"))
               [nil [(string "unreadable: " text) (string "cannot be read (" text ")")]]
               [nil nil])
    (util/blank? text) [nil nil]
    (> (length text) (* 1024 1024)) [nil ["exceeds the 1MiB bound" "is past 1 MiB"]]
    (not parsed) [nil ["is not valid JSON"
                       (string "does not parse (malformed JSON" (or (first (peg/match '(any (+ (<- (* " at byte " :d+)) 1)) (string v))) "") ")")]]
    (not (table? v)) [nil ["is not a JSON object" "is not a JSON object"]]
    [(keys-in-one-place v) nil]))

(defn read-auth-file
  "The auth.json object at PATH (this home's), or nil when there is none.
  One that is unreadable, past 1 MiB or not a JSON object raises a
  credential error: a store that cannot be trusted must stop, not read as
  empty."
  [&opt path]
  (def [auth problem] (parse-auth (or path (paths/auth-path))))
  (when problem (auth-refusal (string "credential resolution failed: auth file " (problem 0))))
  auth)

(defn auth
  "This home's auth.json for a reader that goes on without it: empty when
  there is none or it does not parse."
  []
  (def [auth problem] (parse-auth (paths/auth-path)))
  (when (and problem (string/has-prefix? "unreadable" (problem 0))) (auth-refusal (string "auth file " (problem 0))))
  (or auth @{}))

(defn auth-trouble
  "Why no key saved in this home's auth.json is used, a sentence with no byte
  of the file; nil when it reads, or there is none."
  []
  (when-let [[_ fault] ((parse-auth (paths/auth-path)) 1)]
    (string "auth.json " fault ", so no key saved in it is used")))

(defn update-auth-file
  "Call CHANGE on the auth.json object at PATH (this home's) -- a fresh one
  when there is none -- and replace the file atomically (0700/0600), every
  field CHANGE leaves alone kept.  A file that cannot be read whole is left
  as it is, said.  => what CHANGE answers."
  [change &opt path]
  (def path (or path (paths/auth-path)))
  (def [auth problem] (parse-auth path))
  (def shown (util/home-abbreviated path))
  (when problem (auth-refusal (string "nothing was saved, since " shown " " (problem 1) ": mend it first")))
  (def auth (or auth @{}))
  (def answer (change auth))
  (def dir (util/dirname path))
  (try (do (unless (util/dir? dir) (util/mkdirp dir) (util/owner-only! dir 8r700))
         (util/write-atomic path (string (json/encode auth 2) "\n") 8r600))
    ([e] (auth-refusal (string "nothing was saved, since " shown " could not be written (" e ")"))))
  answer)

(def secret-peg
  (peg/compile ~(+ (* "sk-" (some (+ :w (set "-_"))))
                   (* "ghp_" (some :w))
                   (* "xox" (set "bpa") "-" (some (+ :w "-"))))))

(defn secret-name? [k]
  (def k (string/ascii-lower (string k)))
  (or (string/find "token" k) (string/find "secret" k) (string/find "password" k)
      (string/find "api_key" k) (string/find "apikey" k)))

(defn looks-like-credential? [s]
  (and (bytes? s) (> (length s) 12) (not (nil? (peg/find secret-peg s)))))

(defn redact
  "X with every member named like a secret, or shaped like one, as [set]."
  [x]
  (cond
    (dictionary? x)
    (let [t @{}]
      (eachp [k v] x (put t k (if (and (secret-name? k) (bytes? v)) "[set]" (redact v))))
      t)
    (indexed? x) (map redact x)
    (looks-like-credential? x) "[set]"
    x))
