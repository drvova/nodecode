# config.janet -- config.jsonc and auth.json.
#
# SPDX-License-Identifier: MIT
#
# The config is JSONC the operator edits by hand; it is read whole, cached
# by mtime, and every reader asks for a path into it.  Writes go through
# config-set, which merges an object value and replaces anything else, and
# replace the file atomically.  Secrets never live in the config: a provider
# names an environment variable or an entry of auth.json.

(import ./util)
(import ./json)
(import ./paths)

(def default-config
  {"provider" nil
   "model" nil
   "effort" "medium"
   "backup" []
   "eval" {"isolation" "in-process" "yield_time_ms" 30000 "max_result_chars" 32000}
   "turn" {"max_rounds" 64 "max_tokens" 16000}
   "gateway" {"host" "127.0.0.1"}
   "fork" {"seconds" 900}
   "providers" {}})

(var- cache nil)
(var- cache-mtime nil)

(defn- read-file []
  (def p (paths/config-path))
  (def text (util/slurp-or p))
  (if (or (nil? text) (util/blank? text)) @{}
    (let [[ok v] (try [true (json/decode-jsonc text)] ([e] [false e]))]
      (if ok (or v @{})
        (error (string "config.jsonc: " v))))))

(defn load
  "The whole config, defaults beneath the file."
  []
  (def p (paths/config-path))
  (def mtime (os/stat p :modified))
  (when (or (nil? cache) (not= mtime cache-mtime))
    (set cache (util/deep-merge default-config (read-file)))
    (set cache-mtime mtime))
  cache)

(defn invalidate [] (set cache nil))

(defn get-in [path &opt dflt]
  (def v (util/get-path (load) (map string path)))
  (if (nil? v) dflt v))

(defn set-in!
  "Write VALUE at PATH: an object merges its members in, anything else
  replaces. Returns the new config."
  [path value]
  (def path (map string path))
  (def tree (read-file))
  (var node tree)
  (each k (slice path 0 -2)
    (unless (dictionary? (get node k)) (put node k @{}))
    (set node (get node k)))
  (def k (last path))
  (def old (get node k))
  (put node k (if (and (dictionary? old) (dictionary? value)) (util/deep-merge old value) value))
  (util/write-atomic (paths/config-path) (string (json/encode tree 2) "\n"))
  (invalidate)
  (load))

# --------------------------------------------------------------------- auth

(defn auth []
  (def text (util/slurp-or (paths/auth-path)))
  (if text (or (try (json/decode text) ([_] nil)) @{}) @{}))

(defn auth-set! [provider entry]
  (def a (auth))
  (put a provider entry)
  (util/write-atomic (paths/auth-path) (string (json/encode a 2) "\n"))
  (os/chmod (paths/auth-path) 8r600)
  a)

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
