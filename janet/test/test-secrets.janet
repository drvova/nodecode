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
(import /nodecode/account)
(import /nodecode/signin)

(def home (scratch-home "secrets"))
(each v ["NODECODE_API_KEY" "OPENAI_API_KEY" "LOCAL_API_KEY" "ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN"]
  (os/setenv v nil))
(def sdir (util/path-join home "secrets"))
(def auth-file (util/path-join home "auth.json"))
(defn put-auth [x] (spit auth-file (json/encode x)))
(defn read-auth [] (json/decode (slurp auth-file)))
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
  (check-mode (secrets/provider-secret-file "local") 8r600 "the file is 0600")
  (check-mode sdir 8r700 "the folder is 0700")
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
  (check-mode auth-file 8r600 "auth.json stays 0600")
  (check-mode (secrets/provider-secret-file "openai") 8r600 "the moved key's file is 0600"))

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

(deftest "a key saved as a member of its own is read, listed, split and moved as any other"
  (reset)
  (put-auth {"openrouter" {"type" "api" "key" "made-up-or"}
             "openai" {"key" "made-up-shadowed"}
             "local" {"type" "api" "key" "made-up-local"}
             "api_keys" {"openai" {"provider" "openai" "key" "made-up-oa"} "local" {"vars" {"ACCOUNT" "a1"}}}
             "oauth_tokens" {"codex" {"access_token" "made-up-token"}}})
  (check (deep= @["local" "openai" "openrouter"] (secrets/saved-key-ids)))
  (check (= "made-up-or" (provider/credential "openrouter" {"sdk" "openai-completions"})))
  (check (= "made-up-oa" (provider/credential "openai" {"sdk" "openai-completions"})) "the key in api_keys, the one in use, stands")
  (check (index-of "openrouter" (provider/listable-provider-ids)) "its models can be asked for")
  (check (index-of "openrouter" (provider/connected-provider-ids)) "and it is connected")
  (account/save-provider-api-key "anthropic" "made-up-an")
  (check (deep= @{"provider" "openrouter" "key" "made-up-or"} (get-in (read-auth) ["api_keys" "openrouter"])) "the next write moves it")
  (check (deep= @["api_keys" "oauth_tokens"] (sort (keys (read-auth)))) "and leaves none beside")
  (check (= "a1" (get-in (read-auth) ["api_keys" "local" "vars" "ACCOUNT"])) "an entry's own vars are kept")
  (put-auth {"openrouter" {"type" "api" "key" "made-up-or"}})
  (check (deep= @["openrouter"] ((secrets/split-auth-secrets) :moved)) "split moves it out of the sandbox's sight")
  (check (empty? (read-auth)))
  (check (= "made-up-or" (secrets/provider-secret-key "openrouter")))
  (check (index-of "openrouter" (provider/listable-provider-ids)) "a key in a file of its own is listed too")
  (check (index-of "openrouter" (provider/connected-provider-ids)))
  (account/save-provider-api-key "openrouter" "made-up-two")
  (check (= "made-up-two" (secrets/provider-secret-key "openrouter")) "a new key replaces its file")
  (check (nil? (get (config/auth) "openrouter")) "and stays out of auth.json")
  (account/save-provider-api-key "openrouter" nil)
  (check (nil? (secrets/saved-key "openrouter"))))

(deftest "a provider's key is saved under the name the config gives it"
  (reset)
  (account/save-provider-api-key "MyProxy" "made-up-proxy")
  (check (= "made-up-proxy" (provider/credential "MyProxy" {"sdk" "openai-completions"}))))

(deftest "an auth.json that does not parse is never written over, and says so without a byte of it"
  (reset)
  (def broken "{ \"api_keys\": { \"openai\": { \"key\": \"made-up-keepme\" }, } }\n")
  (each [text words] [[broken "does not parse (malformed JSON at byte "] ["[1]" "is not a JSON object"]]
    (spit auth-file text)
    (each write [|(account/save-provider-api-key "openrouter" "made-up-new")
                 |(account/save-provider-api-key "openai" nil)
                 |(signin/save "codex" @{"access_token" "made-up-token"})]
      (def why (try (do (write) "") ([e] (secrets/failure-text e))))
      (check (string/find (string "auth.json " words) why) why)
      (check (string/has-prefix? "nothing was saved, since " why) why)
      (check (string/has-suffix? ": mend it first" why) why)
      (check (not (string/find "made-up" why)) "no part of a key is said")
      (check (= text (string (slurp auth-file))) "the file is byte for byte as it was")))
  (check (deep= @{} (config/auth)) "a reader goes on without it")
  (spit auth-file "")
  (account/save-provider-api-key "openrouter" "made-up-new")
  (check (= "made-up-new" (secrets/saved-key "openrouter")) "an empty one holds nothing to lose"))

(deftest "a key that cannot be written leaves the one before, and no half-written file"
  (reset)
  (account/save-provider-api-key "openai" "made-up-old")
  (def before (string (slurp auth-file)))
  (check-mode auth-file 8r600 "auth.json is the operator's alone")
  # A path under a file can be neither made nor written, on every system.
  (check (try (do (config/update-auth-file |(put $ "a" 1) (util/path-join auth-file "x")) false) ([e] (string/find "nothing was saved, since " (secrets/failure-text e)))))
  (check (= before (string (slurp auth-file))))
  (check (empty? (filter |(string/find ".tmp-" $) (os/dir home))) "nothing is left beside it"))

(finish)
