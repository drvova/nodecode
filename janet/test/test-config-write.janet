# test-config-write.janet -- the comment-preserving config writer:
# json/set-jsonc-path's splice (upstream test/lib/json-test.lisp's cases),
# config/set-in! and config-set, and random documents edited with nothing
# but the target's span moving.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/paths)

(def home (scratch-home "config-write"))

(defn lines [& ls] (string/join ls "\n"))
(defn general-document [& members] (lines "{" "  \"general\": {" ;members "  }" "}"))
(defn jset [src path value] ((json/set-jsonc-path src path value) 0))
(defn replace-once [s from to]
  (def i (string/find from s))
  (string (string/slice s 0 i) to (string/slice s (+ i (length from)))))
(defn refused? [f] (try (do (f) false) ([e] (truthy? (string/find "malformed JSONC" (string e))))))

(deftest "replaces past a nested object"
  (def src (general-document "    \"context_window_policy\": { \"evict_trigger_pct\": 85 },"
                             "    \"default_model\": \"old-model\","
                             "    \"theme\": \"Tungstene\""))
  (def [text added replaced] (json/set-jsonc-path src ["general"] {"default_model" "new-model"}))
  (check (= text (replace-once src "\"old-model\"" "\"new-model\"")))
  (check (empty? added))
  (check (deep= @["general.default_model"] replaced)))

(deftest "inserts in the section's own style"
  (def src (general-document "    \"theme\": \"T\""))
  (def [text added] (json/set-jsonc-path src ["general"] {"default_model" "m1"}))
  (check (= text (replace-once src "\"T\"" (lines "\"T\"," "    \"default_model\": \"m1\""))))
  (check (deep= @["general.default_model"] added))
  (def src2 (general-document "    \"theme\": \"T\","))
  (check (= (jset src2 ["general"] {"default_model" "m1"})
            (replace-once src2 "\"T\"," (lines "\"T\"," "    \"default_model\": \"m1\",")))
         "a trailing comma stays, exactly one")
  (def src3 "{ \"general\": { \"theme\": \"T\" } }")
  (check (= (jset src3 ["general"] {"default_model" "m1"})
            (replace-once src3 "\"T\"" "\"T\", \"default_model\": \"m1\"")) "one line stays one line"))

(deftest "creates the missing section, fills an empty one"
  (def src (lines "{" "  \"providers\": {" "    \"p\": { \"sdk\": \"openai-responses\" }" "  }" "}"))
  (check (= (jset src ["general"] {"default_model" "m1"})
            (replace-once src "  }" (lines "  }," "  \"general\": {" "    \"default_model\": \"m1\"" "  }"))))
  (check (= (general-document "    \"default_model\": \"m1\"") (jset (lines "{" "}") ["general"] {"default_model" "m1"})))
  (check (= "{ \"general\": { \"default_model\": \"m1\" } }" (jset "{}" ["general"] {"default_model" "m1"})))
  (def e (lines "{" "  \"general\": {}" "}"))
  (check (= (jset e ["general"] {"default_model" "m1"})
            (replace-once e "{}" (lines "{" "    \"default_model\": \"m1\"" "  }"))))
  (def c (lines "{" "  \"general\": { /* keep */ }" "}"))
  (check (= (jset c ["general"] {"default_model" "m1"})
            (replace-once c "{ /* keep */ }" (lines "{ /* keep */" "    \"default_model\": \"m1\"" "  }")))
         "a comment between the braces survives the fill"))

(deftest "a fresh document"
  (def expected (lines "{" "  \"general\": {" "    \"default_model\": \"m1\"" "  }" "}" ""))
  (each empty ["" "   " "  \n  " "// nothing here\n"]
    (def [text added] (json/set-jsonc-path empty ["general"] {"default_model" "m1"}))
    (check (= expected text) (string/format "from %j" empty))
    (check (deep= @["general.default_model"] added))))

(deftest "braces in comments and strings, escaped quotes"
  (def src (lines "{" "  // } this line comment holds a close brace" "  \"general\": {"
                  "    /* } and { inside a block comment */" "    \"note\": \"}{\","
                  "    \"theme\": \"T\", // a trailing } comment" "    \"default_model\": \"old\"" "  }" "}"))
  (check (= (jset src ["general" "default_model"] "new") (replace-once src "\"old\"" "\"new\"")))
  (def esc (general-document "    \"note\": \"he said \\\"}\\\" and a trailing \\\\\"," "    \"default_model\": \"old\""))
  (check (= (jset esc ["general" "default_model"] "new") (replace-once esc "\"old\"" "\"new\"")))
  (def t (jset (general-document "    \"default_model\": \"old\"") ["general" "default_model"] "a\"b\\c"))
  (check (= "a\"b\\c" (get-in (json/decode-jsonc t) ["general" "default_model"]))))

(deftest "idempotent: the very same string comes back"
  (def src (general-document "    \"default_model\": \"m1\""))
  (def [text added replaced] (json/set-jsonc-path src ["general"] {"default_model" "m1"}))
  (check (and (empty? added) (empty? replaced)))
  (check (= text src))
  (def [t2 a2 r2] (json/set-jsonc-path src ["general"] {"default_model" "m1" "default_provider" "p"}))
  (check (= t2 (replace-once src "\"m1\"" (lines "\"m1\"," "    \"default_provider\": \"p\""))))
  (check (deep= @["general.default_provider"] a2))
  (check (empty? r2)))

(deftest "refuses rather than guesses"
  (each c ["[1, 2]" "{ \"general\": { \"default_model\": \"x\" " "{ \"general\": { \"k\": \"unterminated " "{ /* never closed"]
    (check (refused? |(jset c ["general"] {"default_model" "m"})) c))
  (check (refused? |(jset "{ \"general\": { \"theme\": \"T\" } }" ["general" "theme" "deeper"] "x")))
  (check (= "{ \"general\": { \"default_model\": \"m\" } }" (jset "{ \"general\": 5 }" ["general"] {"default_model" "m"})))
  (check (refused? |(jset "{}" ["a"] nil)) "nil is refused")
  (check (refused? |(jset "{}" [] "x")) "an empty path names nothing"))

(deftest "nested creation, merge, scalar replace, every type"
  (def src (lines "{" "  // the operator's file" "  \"general\": { \"theme\": \"T\" }" "}"))
  (def [text added] (json/set-jsonc-path src ["channels" "discord"] {"bot_token_env" "DISCORD_BOT_TOKEN" "require_mention" true}))
  (check (= text (replace-once src "  \"general\": { \"theme\": \"T\" }"
                               (lines "  \"general\": { \"theme\": \"T\" }," "  \"channels\": {" "    \"discord\": {"
                                      "      \"bot_token_env\": \"DISCORD_BOT_TOKEN\"," "      \"require_mention\": true"
                                      "    }" "  }"))))
  (check (deep= @["channels.discord.bot_token_env" "channels.discord.require_mention"] added))
  (def d (lines "{" "  \"channels\": {" "    \"discord\": {"
                "      \"bot_token_env\": \"OLD\", // the reference, never the value"
                "      \"allowed_users\": [\"1\"]," "      \"require_mention\": true" "    }" "  }" "}"))
  (def [t1 a1 r1] (json/set-jsonc-path d ["channels" "discord"] {"bot_token_env" "DISCORD_BOT_TOKEN" "allowed_channels" ["42" "43"] "require_mention" true}))
  (check (deep= @["channels.discord.allowed_channels"] a1))
  (check (deep= @["channels.discord.bot_token_env"] r1))
  (check (string/find "\"bot_token_env\": \"DISCORD_BOT_TOKEN\", // the reference, never the value" t1))
  (check (string/find "\"allowed_channels\": [\"42\", \"43\"]" t1))
  (check (string/find "\"require_mention\": false" (jset d ["channels" "discord" "require_mention"] false)))
  (check (string/find "\"allowed_users\": [\"1\", \"2\"]," (jset d ["channels" "discord" "allowed_users"] @["1" "2"])))
  (def all (json/decode-jsonc (jset "{}" ["t"] {"s" "x" "n" 7 "f" 1.5 "yes" true "no" false "nothing" :null "list" [1 2] "object" {"inner" "v"}})))
  (check (deep= (all "t") @{"s" "x" "n" 7 "f" 1.5 "yes" true "no" false "list" @[1 2] "object" @{"inner" "v"}}))
  (check (= "{ \"a\": { \"b\": 3 } }" (jset "{}" ["a" "b"] 3))))

(deftest "removal takes its separator, and nothing else"
  (def src (lines "{" "  \"providers\": {" "    \"a\": { \"sdk\": \"openai-responses\" },"
                  "    \"b\": { \"sdk\": \"anthropic\" }, // the one to go" "    \"c\": { \"sdk\": \"openai-responses\" }" "  }" "}"))
  (def [t a r removed] (json/set-jsonc-path src ["providers" "b"] :remove))
  (check (= t (replace-once src "    \"b\": { \"sdk\": \"anthropic\" }, // the one to go\n" "")))
  (check (and (empty? a) (empty? r) (deep= @["providers.b"] removed)))
  (check (= (jset src ["providers" "a"] :remove) (replace-once src "    \"a\": { \"sdk\": \"openai-responses\" },\n" "")))
  (check (= (jset src ["providers" "c"] :remove)
            (replace-once src (lines "    \"b\": { \"sdk\": \"anthropic\" }, // the one to go" "    \"c\": { \"sdk\": \"openai-responses\" }")
                          "    \"b\": { \"sdk\": \"anthropic\" } // the one to go")))
  (check (= (lines "{" "}") (jset (lines "{" "  \"only\": 1" "}") ["only"] :remove)))
  (check (= "{\"a\": 1 }" (jset "{\"a\": 1, \"b\": 2}" ["b"] :remove)))
  (def kept (lines "{" "  // kept" "  \"general\": { \"theme\": \"T\" }" "}"))
  (each p [["providers" "quiai"] ["providers"] ["general" "absent"]]
    (def [t a r rm] (json/set-jsonc-path kept p :remove))
    (check (and (= t kept) (empty? a) (empty? r) (empty? rm))))
  (check (= "" (jset "" ["a"] :remove)))
  (check (= "  // only a note" (jset "  // only a note" ["a"] :remove))))

# ------------------------------------------------------------ the config

(deftest "set-in! keeps the operator's bytes, answers the diff, 0600"
  (def p (paths/config-path))
  (def src (lines "{" "  // my model" "  \"zz\": {\"b\": 2}," "  \"general\": {" "    \"theme\": \"dark\" /* mine */" "  }" "}" ""))
  (spit p src)
  (check (= "zz.a: added" (config/set-in! ["zz" "a"] 1)))
  (check (= (string (slurp p)) (replace-once src "{\"b\": 2}" "{\"b\": 2, \"a\": 1}")) (slurp p))
  (check-mode p 8r600 "the file is its owner's")
  (check (= 1 (config/get-in ["zz" "a"])) "the cache follows the write")
  (check (= "general.theme: replaced" (config/set-in! ["general" "theme"] "light")))
  (check (= "general.theme: unchanged" (config/set-in! ["general" "theme"] "light")))
  (check (= "zz: set c, a (1 added, 1 replaced)" (config/set-in! ["zz"] {"a" 5 "c" 3})))
  (check (= "zz.a: removed" (config/set-in! ["zz" "a"] nil)) "nil takes a member out")
  (check (= "providers.p: set api_key, sdk (2 added, 0 replaced); 1 secret" (config/set-in! ["providers" "p"] {"sdk" "x" "api_key" "sk"})))
  (check (string/find "// my model" (slurp p)))
  (check (string/find "/* mine */" (slurp p))))

(deftest "config-set: :remove, the [set] guard, dotted keys"
  (spit (paths/config-path) "{\n  \"providers\": {\"p\": {\"api_key\": \"sk-real\", \"base_url\": \"u\"}},\n  \"a.b\": 1\n}\n")
  (config/invalidate)
  (def guard (try (config/config-set ["providers" "p"] {"api_key" "[set]" "base_url" "v"}) ([e] (string e))))
  (check (string/find "providers.p.api_key would be written carrying \"[set]\"" guard) guard)
  (check (string/find "sk-real" (slurp (paths/config-path))) "nothing was written")
  (check (string/find "would be written" (try (config/config-set ["providers" "p" "base_url"] "https://u:[set]@h") ([e] (string e)))) "a URL carrying it too")
  (check (= "providers.p.base_url: removed" (config/config-set ["providers" "p" "base_url"] :remove)))
  (def dotted (try (config/config-set "goal.check_seconds" 5) ([e] (string e))))
  (check (string/find "a dot does not nest a key. A path is a list of keys: '(\"goal\" \"check_seconds\")" dotted) dotted)
  (check (= "a.b: removed" (config/config-set "a.b" :remove)) "a stray dotted member already there can be taken out")
  (check (string/find "nil is ambiguous" (try (config/config-set ["x"] nil) ([e] (string e)))))
  (check (string/find "config-set general.theme.x: malformed JSONC document: general.theme is not an object"
                      (do (config/config-set ["general" "theme"] "t")
                        (try (config/config-set ["general" "theme" "x"] 1) ([e] (string e)))))))

(deftest "the dotted-key notice"
  (spit (paths/config-path) "{\"goal.check_seconds\": 1920, \"general\": {}}")
  (config/invalidate)
  (check (= "config.jsonc: \"goal.check_seconds\" is read by nothing, since a dot does not nest a key: write \"goal\": {\"check_seconds\": 1920}"
            (config/start-notice)))
  (spit (paths/config-path) "{\"general\": {}}")
  (check (nil? (config/start-notice))))

(deftest "a config.jsonc edited into one that does not read: the settings from before stand, it is said once, and nothing is written into it"
  (def p (paths/config-path))
  (def good "{\n  \"general\": {\"theme\": \"dusk\"},\n  \"zz\": {\"a\": 1}\n}\n")
  (def broken "{\n  \"general\": {\"theme\": \"dawn\"}\n  \"zz\": {\"a\": 1}\n}\n")
  (def said @[])
  (def kept config/on-problem)
  (defer (do (set config/on-problem kept) (spit p "{}") (config/invalidate))
    (spit p good)
    (config/invalidate)
    (check (= "dusk" (config/get-in ["general" "theme"])))
    (set config/on-problem (fn [why] (array/push said (or why :reads))))
    (spit p broken)
    (config/invalidate)
    (repeat 3 (check (= "dusk" (try (config/get-in ["general" "theme"]) ([e] (string e)))) "the settings from before"))
    (check (string/find "config.jsonc: malformed JSON" (or (config/problem) "")) "and why it does not read")
    (check (= 1 (length said)) (string/format "said once: %j" said))
    # A write to a member before the slip, one after it, and one of its own.
    (each path [["general" "theme"] ["zz" "a"] ["new"]]
      (def refusal (try (config/set-in! path "x") ([e] (string e))))
      (check (and (string/has-prefix? "nothing was saved, since config.jsonc does not parse (malformed JSON at byte " refusal)
                  (string/has-suffix? "): mend it first" refusal))
             (string/format "%j refused: %s" path refusal))
      (check (= broken (string (slurp p))) "the file is as the operator left it"))
    (spit p (string/replace "\"dawn\"}" "\"dawn\"}," broken))
    (config/invalidate)
    (check (= "dawn" (config/get-in ["general" "theme"])) "mended, it is read")
    (check (nil? (config/problem)))
    (check (= :reads (last said)) (string/format "and that is said: %j" said)))
  # With no settings from before there is nothing to go on: the reader hears why.
  (def other (string (util/dirname p) "/other"))
  (os/mkdir other)
  (spit (string other "/config.jsonc") broken)
  (paths/set-home! other)
  (def why (try (config/get-in ["general" "theme"]) ([e] (string e))))
  (paths/set-home! home)
  (check (string/find "config.jsonc: malformed JSON" (or why "")) (string/format "%j" why)))

# ------------------------------------------------ random documents, one span

(math/seedrandom 5)
(defn pick [xs] (xs (math/floor (* (math/random) (length xs)))))
(def comment-pool ["" "" " // note" " /* b */" " /* } { \" */" " // trailing } ,"])
(def key-pool ["a" "b" "c" "theme" "x_y" "k-1" "deep"])

(defn gen-doc
  "A random JSONC document: [text objects], OBJECTS each [path open close
  members], MEMBERS each [key value-start value-end]: the spans as written."
  []
  (def buf @"")
  (def objects @[])
  (defn ws [] (buffer/push buf (pick ["" " " "  "])))
  (defn gen-scalar []
    (buffer/push buf (pick ["1" "-2.5" "true" "false" "null" "\"s\"" "\"q\\\"}\"" "[1, \"]\"]" "[]"])))
  (defn gen-object [path depth indent]
    (def open (length buf))
    (def multi (or (= depth 0) (< (math/random) 0.6)))
    (buffer/push buf "{")
    (def n (math/floor (* (math/random) (if (> depth 2) 2 4))))
    (def members @[])
    (def used @{})
    (for i 0 n
      (def k (pick key-pool))
      (unless (used k)
        (put used k true)
        (unless (empty? members) (buffer/push buf ","))
        (when (and multi (< (math/random) 0.3)) (buffer/push buf (pick comment-pool)))
        (if multi (buffer/push buf "\n" indent "  ") (ws))
        (buffer/push buf (string/format "%j" k) ":" (pick [" " ""]))
        (def vs (length buf))
        (if (and (< depth 3) (< (math/random) 0.4))
          (gen-object [;path k] (inc depth) (string indent "  "))
          (gen-scalar))
        (array/push members [k vs (length buf)])))
    (when (and (not (empty? members)) (< (math/random) 0.2)) (buffer/push buf ","))
    (when multi (buffer/push buf (pick comment-pool)))
    (if multi (buffer/push buf "\n" indent) (ws))
    (def close (length buf))
    (buffer/push buf "}")
    (array/push objects [path open close members]))
  (when (< (math/random) 0.5) (buffer/push buf "// head comment\n"))
  (gen-object [] 0 "")
  (buffer/push buf "\n")
  [(string buf) objects])

(defn changed-span
  "[start old-end] of OLD that NEW differs in, after the common prefix and suffix."
  [old new]
  (var p 0)
  (while (and (< p (length old)) (< p (length new)) (= (get old p) (get new p))) (++ p))
  (var q 0)
  (while (and (< q (- (length old) p)) (< q (- (length new) p))
              (= (get old (- (length old) q 1)) (get new (- (length new) q 1))))
    (++ q))
  [p (- (length old) q)])

(defn within? [[a b] lo hi] (and (>= a lo) (<= b hi)))

(deftest "random documents: only the target span moves"
  (var runs 0)
  (for _ 0 300
    (def [src objects] (gen-doc))
    (def before (json/decode-jsonc src))
    (def obj (pick objects))
    (def [opath open close members] obj)
    (def op (pick [:replace :add :remove :merge]))
    (cond
      (and (= op :replace) (not (empty? members)))
      (let [[k vs ve] (pick members)
            path [;opath k]
            [text] (json/set-jsonc-path src path 42)
            span (changed-span src text)]
        (++ runs)
        (check (within? span vs ve) (string/format "replace %j in %j" path src))
        (check (= 42 (get-in (json/decode-jsonc text) path)))
        (def expected (json/decode-jsonc src))
        (put (if (empty? opath) expected (get-in expected opath)) k 42)
        (check (deep= expected (json/decode-jsonc text)) "nothing else moved"))
      (= op :add)
      (let [path [;opath "new_key"]
            [text added] (json/set-jsonc-path src path {"v" [1 "two"]})
            span (changed-span src text)]
        (++ runs)
        (check (within? span open (inc close)) (string/format "add %j in %j" path src))
        (def expected (json/decode-jsonc src))
        (put (if (empty? opath) expected (get-in expected opath)) "new_key" @{"v" @[1 "two"]})
        (check (deep= expected (json/decode-jsonc text)) (string/format "add decodes as meant: %j" text))
        (check (deep= @[(string (string/join path ".") ".v")] added)))
      (and (= op :remove) (not (empty? members)))
      (let [[k] (pick members)
            path [;opath k]
            [text _ _ removed] (json/set-jsonc-path src path :remove)
            span (changed-span src text)]
        (++ runs)
        (check (within? span open (inc close)) (string/format "remove %j in %j" path src))
        (check (deep= @[(string/join path ".")] removed))
        (def expected (json/decode-jsonc src))
        (put (if (empty? opath) expected (get-in expected opath)) k nil)
        (check (deep= expected (json/decode-jsonc text)) (string/format "remove decodes as meant: %j" text)))
      (and (= op :merge) (not (empty? opath)))
      (let [[text] (json/set-jsonc-path src opath @{})
            span (changed-span src text)]
        (++ runs)
        (check (= text src) "an empty object merge says what the document says"))))
  (check (> runs 150) "enough edits ran"))

(deftest "another process's write in the same second as the last read is seen"
  (def p (paths/config-path))
  (spit p `{"general": {"default_model": {"effort": "low"}}}`)
  (config/invalidate)
  (check (= "low" (config/get-in ["general" "default_model" "effort"])))
  # as config/set-in! writes, from a process whose cache this is not: an
  # atomic rename, a new inode, and the mtime of the same whole second
  (def tmp (string p ".other"))
  (spit tmp `{"general": {"default_model": {"effort": "high"}}}`)
  (when util/windows? (os/rm p)) # as set-in! does: Windows renames onto no existing file
  (os/rename tmp p)
  (check (= "high" (config/get-in ["general" "default_model" "effort"])) "read again, not the cached low"))

(deftest "a member with no colon: the refusal names the file, and the file stays as it is"
  (def p (paths/config-path))
  (def broken "{\n  \"general\" {\"theme\": \"dusk\"}\n}\n")
  (defer (do (spit p "{}") (config/invalidate))
    (spit p broken)
    (def refusal (try (config/set-in! ["general" "default_model" "effort"] "low") ([e] (string e))))
    (check (= "nothing was saved, since config.jsonc does not parse (malformed JSON at byte 14: expected :): mend it first" refusal) refusal)
    (check (= broken (string (slurp p))))))

(deftest "a member of config.jsonc its readers cannot use counts as unset, is named with what to write, and a write mends it"
  (def p (paths/config-path))
  (def pin {"provider" "acme" "model" "m1"})
  (def acme {"sdk" "openai-completions" "base_url" "http://127.0.0.1:1/v1" "api_key" "k"})
  (defn reads [cfg]
    (spit p (json/encode cfg))
    (config/invalidate)
    [(provider/target) (provider/providers) (config/start-notice)])
  (defer (do (spit p "{}") (config/invalidate))
    (let [[t all said] (reads {"general" {"default_model" "some-model" "theme" "dusk"} "providers" {"acme" acme}})]
      (check (t "unconfigured") "a default model written as text is none")
      (check (all "acme") "the rest is read")
      (check (= "dusk" (config/get-in ["general" "theme"])))
      (check (= `config.jsonc: general.default_model must be an object, {"provider": "...", "model": "..."}, so it is not used` said) said)
      (config/set-in! ["general" "default_model"] pin)
      (check (= "m1" ((provider/target) "model")) "a pick mends it")
      (check (nil? (config/start-notice))))
    (let [[t all said] (reads {"general" {"default_model" pin} "providers" {"acme" acme "other" "x"}})]
      (check (and (not (t "unconfigured")) (nil? (all "other"))))
      (check (string/find `providers.other must be an object, {"sdk": "...", "base_url": "..."}, so it is not used` said) said))
    (let [[_ all said] (reads {"general" {"default_model" {"provider" 5 "model" "m1"}} "providers" 5})]
      (check (all "anthropic") "the shipped ones stand")
      (check (and (string/find "providers must be an object" said) (string/find "general.default_model.provider must be text in quotes" said)) said))
    (let [[_ all said] (reads {"providers" {"acme" (merge acme {"base_url" 5 "models" 7 "headers" "x"})}})]
      (check (deep= @{"sdk" "openai-completions" "api_key" "k"} (all "acme")) (string/format "%j" (all "acme")))
      (check (not (string/find "\"k\"" said)) said))
    (each cfg [{"general" 5} {"cells" 5 "channels" [1] "mcp" "x" "tui" 1 "gateway" 2 "eval" 3 "turn" 4 "backup" 5 "failover" 6}]
      (def [_ _ said] (reads cfg))
      (each k (keys cfg) (check (string/find (string k " must be ") said) said))
      (check (= 64 (config/get-in ["turn" "max_rounds"])) "the defaults stand"))
    (reads {})
    (spit p "[1]")
    (config/invalidate)
    (check (nil? (config/get-in ["provider"])))
    (check (= "config.jsonc: its root must be an object, {...}" (config/problem)) (config/problem))))

(finish)
