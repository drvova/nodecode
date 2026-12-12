# test-secrets.janet -- one API key per file: naming, reading, where the
# secret file sits in the credential order, `secrets split` (moves, keeps,
# dry runs, permissions, auth.json preserved) and the CLI verb (offered
# with --sandbox only, as upstream).
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/secrets)

(def home (scratch-home "secrets"))
(each v ["NODECODE_API_KEY" "OPENAI_API_KEY" "LOCAL_API_KEY" "ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN"]
  (os/setenv v nil))
(def sdir (util/path-join home "secrets"))
(def auth-file (util/path-join home "auth.json"))
(defn put-auth [x] (spit auth-file (json/encode x)))
(defn read-auth [] (json/decode (slurp auth-file)))
(defn mode [p] (os/stat p :permissions))
(defn reset []
  (util/rm-rf sdir)
  (when (util/exists? auth-file) (os/rm auth-file))
  (write-config home {})
  (config/invalidate))

# `secrets` is offered only with main.janet's offer-sandbox on (upstream's
# *OFFER-SANDBOX*, off in the build): the verb runs from source with it on,
# the source's compile warnings left out of what it says.
(def offered ["janet" (util/path-join (os/cwd) "test/sandbox-offered-main.janet")])
(defn nc [& args]
  (def r (util/run [;offered ;args] :env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""}))
  (merge r {:err (string/join (filter |(not (string/find "compile warning" $)) (string/split "\n" (r :err))) "\n")}))

(deftest "a provider's file is providers.<id>.api_key under secrets/"
  (check (= (util/path-join sdir "providers.openai.api_key") (secrets/provider-secret-file "openai")))
  (check (nil? (secrets/provider-secret-file "")) "an empty id names no file")
  (check (nil? (secrets/provider-secret-file ".hidden")) "a leading dot names no file")
  (check (nil? (secrets/provider-secret-file "a/b")) "a slash names no file")
  (check (nil? (secrets/provider-secret-file "a\\b")) "a backslash names no file"))

(deftest "a secret file reads as its first line, trimmed"
  (reset)
  (secrets/write-secret-file (secrets/provider-secret-file "local") "  k-1  ")
  (spit (secrets/provider-secret-file "two") "first\nsecond\n")
  (check (= "k-1" (secrets/provider-secret-key "local")))
  (check (= "first" (secrets/provider-secret-key "two")))
  (check (nil? (secrets/provider-secret-key "absent")) "no file: none")
  (unless util/windows?
    (check (= "rw-------" (mode (secrets/provider-secret-file "local"))) "the file is 0600")
    (check (= "rwx------" (mode sdir)) "the folder is 0700"))
  (spit (secrets/provider-secret-file "blank") "  \n")
  (check (nil? (secrets/provider-secret-key "blank" :probe true)) "probed, an empty file reads as none")
  (def err (try (do (secrets/provider-secret-key "blank") nil) ([e] e)))
  (check (and err (string/find "empty secret file providers.blank.api_key" (secrets/failure-text err)))
         "unprobed, an empty file is a credential error")
  (util/mkdirp (secrets/provider-secret-file "dir"))
  (check (nil? (secrets/provider-secret-key "dir")) "a folder is no key file")
  (check (= ["local" "two"] (tuple ;(secrets/secret-file-provider-ids))) "the ids whose file reads as a key"))

(deftest "the secret file sits after the config's api_key and before auth.json"
  (reset)
  (def spec {"sdk" "openai-completions"})
  (os/setenv "OPENAI_API_KEY" "from-env")
  (put-auth {"api_keys" {"local" {"key" "from-auth"}}})
  (check (= "from-auth" (provider/credential "local" spec)) "auth.json before the environment")
  (secrets/write-secret-file (secrets/provider-secret-file "local") "from-file")
  (check (= "from-file" (provider/credential "local" spec)) "the file before auth.json")
  (check (= "from-config" (provider/credential "local" (merge spec {"api_key" "from-config"}))) "the config before the file")
  (os/setenv "NODECODE_API_KEY" "from-nodecode")
  (check (= "from-nodecode" (provider/credential "local" spec)) "NODECODE_API_KEY first")
  (os/setenv "NODECODE_API_KEY" nil)
  (spit (secrets/provider-secret-file "local") "\n")
  (check (try (do (provider/credential "local" spec) false) ([e] true)) "an empty key file fails resolution")
  (os/setenv "OPENAI_API_KEY" nil))

(deftest "split moves each api_keys entry to a file and keeps the rest of auth.json"
  (reset)
  (write-config home {"providers" {"lit" {"api_key" "sk-inline"} "cmd" {"api_key" "!pass key"} "none" {}}})
  (config/invalidate)
  (put-auth {"api_keys" {"anthropic" {"provider" "anthropic" "key" " sk-a \n"}
                         "openai" {"key" "sk-o"}
                         "empty" {"key" "  "}}
             "oauth_tokens" {"codex" {"access" "t"}}})
  (def dry (secrets/split-auth-secrets :dry-run true))
  (check (= ["anthropic" "openai"] (tuple ;(dry :moved))) "a dry run names what would move")
  (check (dry :dry-run))
  (check (not (util/exists? sdir)) "and writes nothing")
  (check (get-in (read-auth) ["api_keys" "openai"]) "auth.json untouched by a dry run")
  (def text (secrets/split-report-text dry))
  (check (string/find "would move 2 keys from auth.json to secrets/: anthropic, openai" text) text)
  (check (string/find "kept in auth.json: empty (its entry holds no key)" text))
  (check (string/find "still inline in config.jsonc, readable inside a sandbox; move by hand: lit" text))
  (check (string/find "nothing written (--dry-run)" text))
  (def r (secrets/split-auth-secrets))
  (check (= ["anthropic" "openai"] (tuple ;(r :moved))))
  (check (= [["empty" "its entry holds no key"]] (tuple ;(r :kept))))
  (check (= ["lit"] (tuple ;(r :inline))) "a literal api_key is named; a !command is not")
  (check (= "sk-a\n" (string (slurp (secrets/provider-secret-file "anthropic")))) "the key, trimmed, a newline after")
  (check (= "sk-o" (secrets/provider-secret-key "openai")))
  (def a (read-auth))
  (check (= "t" (get-in a ["oauth_tokens" "codex" "access"])) "sign-in tokens stay")
  (check (= ["empty"] (tuple ;(keys (a "api_keys")))) "only the moved entries leave")
  (unless util/windows?
    (check (= "rw-------" (mode auth-file)) "auth.json stays 0600")
    (check (= "rw-------" (mode (secrets/provider-secret-file "openai"))))))

(deftest "split drops api_keys once it is empty, and finishes a half-done split"
  (reset)
  (put-auth {"api_keys" {"a" {"key" "ka"} "b" {"key" "kb"}}})
  (secrets/write-secret-file (secrets/provider-secret-file "a") "ka")
  (def r (secrets/split-auth-secrets))
  (check (= ["a" "b"] (tuple ;(r :moved))) "a file holding the same key counts as moved")
  (check (nil? ((read-auth) "api_keys")) "the empty api_keys member is gone")
  (check (= "auth.json holds no API key to move\n" (secrets/split-report-text (secrets/split-auth-secrets)))
         "a second split has nothing to move"))

(deftest "split leaves both keys when the file holds another, and refuses a non-file"
  (reset)
  (put-auth {"api_keys" {"a" {"key" "new"} "d" {"key" "kd"}}})
  (secrets/write-secret-file (secrets/provider-secret-file "a") "old")
  (util/mkdirp (secrets/provider-secret-file "d"))
  (def r (secrets/split-auth-secrets))
  (check (empty? (r :moved)))
  (check (= [["a" "providers.a.api_key holds another key; both left"]
             ["d" "providers.d.api_key is not a regular file"]]
            (tuple ;(r :kept))))
  (check (= "old" (secrets/provider-secret-key "a")) "the file keeps its key")
  (check (= "new" (get-in (read-auth) ["api_keys" "a" "key"])) "auth.json keeps its own"))

(deftest "the secrets verb: split, list, refusals and exit codes"
  (reset)
  (put-auth {"api_keys" {"openai" {"key" "sk-o"}}})
  (def none (nc "secrets" "list"))
  (check (= 0 (none :code)))
  (check (= "secrets/ holds no file\n" (none :out)) (none :out))
  (def dry (nc "secrets" "split" "--dry-run"))
  (check (= 0 (dry :code)))
  (check (string/find "would move 1 key from auth.json to secrets/: openai" (dry :out)) (dry :out))
  (check (not (util/exists? sdir)))
  (def s (nc "secrets" "split"))
  (check (= 0 (s :code)) (s :err))
  (check (string/find "moved 1 key from auth.json to secrets/: openai" (s :out)) (s :out))
  (def l (nc "secrets" "list"))
  (check (= "secrets/ holds 1 file:\n  providers.openai.api_key\n" (l :out)) (l :out))
  (check (not (string/find "sk-o" (l :out))) "list never shows a value")
  (def bare (nc "secrets"))
  (check (= 2 (bare :code)))
  (check (= "nodecode: secrets: no verb; split [--dry-run] moves auth.json's API keys to secrets/, list names the files there\n"
            (bare :err)) (bare :err))
  (def bad (nc "secrets" "split" "--force"))
  (check (= 2 (bad :code)))
  (check (string/find "secrets: unknown split --force;" (bad :err)) (bad :err))
  (spit auth-file "{not json")
  (def broken (nc "secrets" "split"))
  (check (= 1 (broken :code)) "an auth.json that cannot be read is 1")
  (check (string/find "auth file is not valid JSON" (broken :err)) (broken :err))
  (def help (nc "help" "secrets"))
  (check (string/find "split [--dry-run] | list" (help :out)))
  (def store (nc "--store" "/tmp/x" "secrets" "list"))
  (check (= 2 (store :code)) "secrets is a command of its own")
  (def built (util/run [;(bin) "secrets" "list"] :env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""}))
  (check (= 2 (built :code)) "with offer-sandbox off, as built, secrets is no command")
  (check (string/find "no command \"secrets\"" (built :err)) (built :err)))

(finish)
