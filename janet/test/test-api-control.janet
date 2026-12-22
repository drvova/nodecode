# test-api-control.janet -- the control routes the web page reads that this
# port now serves: config.jsonc whole with its secrets kept back, the keys,
# health and doctor, and the generations.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's gateway settings.lisp (the raw editor),
# control.lisp (the keys), health.lisp and gateway.lisp (generations).

(use /test/harness)
(import /nodecode/util)
(import /nodecode/tui/format)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/config)
(import /nodecode/paths)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/generations)
(import /nodecode/api)

(def home (scratch-home "api-control"))
(def config-text
  ``{
  // the operator's comment stays
  "general": {"default_model": {"provider": "acme", "model": "m1"}},
  "providers": {
    "acme": {"sdk": "openai-completions", "base_url": "https://api.example.invalid/v1", "api_key": "sk-acme-0123456789abcdef"},
    "stale": {"sdk": "openai-completions", "base_url": "https://stale.example.invalid/v1"}
  },
  "mcp": {"servers": {"docs": {"url": "https://mcp.example.invalid", "headers": {"x-token": "tok-secret-value-1"}}}}
}
``)
(spit (paths/config-path) config-text)
(config/invalidate)
(boot/start (util/path-join home "history.jsonl"))

(defn caught [f] (try (do (f) nil) ([e] (string e))))

(deftest "config/raw: the document with its secrets read as [set], and a stamp"
  (def r (cells/api "GET" "/api/gateway/config/raw"))
  (check (= (paths/config-path) (r "file")))
  (check (= (util/sha256-hex config-text) (r "stamp")))
  (def text (r "text"))
  (check (string/find "// the operator's comment stays" text) "comments stay")
  (check (not (string/find "sk-acme-0123456789abcdef" text)) "a key never leaves")
  (check (not (string/find "tok-secret-value-1" text)) "nor a header named as a token")
  (check (= 2 (length (string/find-all `"[set]"` text))))
  (check (string/find "https://mcp.example.invalid" text) "the rest is the operator's"))

(deftest "config/raw: a save keeps the secrets, refuses a stale stamp and a bad document"
  (def r (cells/api "GET" "/api/gateway/config/raw"))
  (def edited (string/replace `"m1"` `"m2"` (r "text")))
  (def saved (cells/api "POST" "/api/gateway/config/raw" {"text" edited "stamp" (r "stamp")}))
  (check (string/find "2 secrets kept from the file" (saved "said")))
  (def on-disk (slurp (paths/config-path)))
  (check (string/find "sk-acme-0123456789abcdef" on-disk) "the key is put back")
  (check (string/find `"m2"` on-disk) "the edit is written")
  (check (string/find "// the operator's comment stays" on-disk))
  (check (= "m2" (config/get-in ["general" "default_model" "model"])) "the config reads it at once")
  (check (string/find "changed since it was read" (caught |(cells/api "POST" "/api/gateway/config/raw" {"text" edited "stamp" (r "stamp")}))))
  (def now (cells/api "GET" "/api/gateway/config/raw"))
  (check (string/find "would not read" (caught |(cells/api "POST" "/api/gateway/config/raw" {"text" "{ nope" "stamp" (now "stamp")}))))
  (check (string/find "holds no secret there"
                      (caught |(cells/api "POST" "/api/gateway/config/raw"
                                          {"text" (string/replace `"general"` `"api_key": "[set]", "general"` (now "text")) "stamp" (now "stamp")})))
         "a sentinel where the file holds no secret is refused"))

(deftest "keys: where each key comes from, saved, refused, taken out"
  (def r (cells/api "GET" "/api/gateway/keys"))
  (def acme (find |(= "acme" ($ "id")) (r "providers")))
  (check (= "config" (acme "source")))
  (check (= "cdef" (acme "tail")) "the last four, never the rest")
  (check (not (string/find "0123456789" (json/encode r))))
  (check (= "none" ((find |(= "stale" ($ "id")) (r "providers")) "source")))
  (set api/key-check (fn [id key] (if (= key "bad-key-0000000000") [:refused (string id " refused the key (HTTP 401)")] [:works nil])))
  (check (string/find "nothing was saved" (caught |(cells/api "POST" "/api/gateway/keys" {"provider" "stale" "key" "bad-key-0000000000"}))))
  (def saved (cells/api "POST" "/api/gateway/keys" {"provider" "stale" "key" "good-key-11112222"}))
  (def stale (find |(= "stale" ($ "id")) (saved "providers")))
  (check (= "api_key" (stale "source")) "saved to auth.json")
  (check (= "2222" (stale "tail")))
  (check (= "good-key-11112222" (get-in (config/auth) ["api_keys" "stale" "key"])))
  (check (deep= @{"verdict" "works"} (cells/api "POST" "/api/gateway/keys" {"provider" "stale" "key" "x" "check" true})) "check saves nothing")
  (def gone (cells/api "POST" "/api/gateway/keys" {"provider" "stale" "key" :null}))
  (check (= "none" ((find |(= "stale" ($ "id")) (gone "providers")) "source")) "null takes it out")
  (def forgot (cells/api "POST" "/api/gateway/keys" {"provider" "stale" "forget" true}))
  (check (nil? (find |(= "stale" ($ "id")) (forgot "providers"))) "forget takes the entry out of config.jsonc")
  (check (string/find "not an entry" (caught |(cells/api "POST" "/api/gateway/keys" {"provider" "stale" "forget" true})))))

(deftest "health and doctor: facts with tones and remedies"
  (def facts (cells/api "GET" "/api/gateway/health"))
  (def by (tabseq [f :in facts] (f "key") f))
  (check (string/find "acme/" ((by "model") "detail")))
  (check (= "ok" ((by "cells") "tone")))
  (check (= "provider key" ((by "credential") "label")))
  (def d (cells/api "POST" "/api/gateway/doctor"))
  (def dk (tabseq [f :in (d "facts")] (f "key") f))
  (check (string/find "facts read back" ((dk "store") "detail")))
  (check (string/find "nodecode" ((dk "build") "detail")))
  (check (dk "config"))
  (check (number? (d "seconds")))
  (check (string/find "is a POST" (caught |(cells/api "GET" "/api/gateway/doctor"))))
  (check (= "256 MB" (util/size-text (* 256 1024 1024))) "a whole size says no .0")
  (check (= "1.5 MB" (util/size-text (* 1.5 1024 1024))) "a part of one keeps its place"))

(deftest "one size reads the same on every screen: bytes, whole KB, then MB to GB to TB"
  (each [n want] [[nil "0 B"] [1023 "1023 B"] [1024 "1 KB"] [(* 22.4 1024) "22 KB"]
                  [(* 1023.4 1024) "1023 KB"] [(* 1023.9 1024) "1 MB"]
                  [(* 1024 1024 1024) "1 GB"] [(* 2.5 1024 1024 1024 1024) "2.5 TB"]]
    (check (= want (util/size-text n)) (string/format "%v is %s, not %s" n want (util/size-text n)))))

(deftest "a clipped text keeps CAP characters with its ellipsis, never cutting one"
  (check (= "abcde" (util/clip-ellipsis "abcde" 5)) "an exact fit is whole")
  (check (= "abcd…" (util/clip-ellipsis "abcdef" 5)) "one character over is cut to fit the ellipsis")
  (check (= "ab  \ncd" (util/clip-ellipsis "ab  \ncd" 7)) "white space is kept as it is")
  (check (= "日本語のセッ…" (util/clip-ellipsis "日本語のセッション" 7)) "a multibyte character is never cut")
  (check (= "日本語のセッション" (util/clip-ellipsis "日本語のセッション" 9)) "multibyte text that fits is whole")
  (check (= "abc..." (util/clip-ellipsis "abcdefgh" 6 "...")) "a custom ellipsis counts its own characters"))

(deftest "a count says its noun once, the same way everywhere"
  (check (= "1 file" (util/plural 1 "file")))
  (check (= "0 files" (util/plural 0 "file")))
  (check (= "3 branches" (util/plural 3 "branch")))
  (check (= "2 boxes" (util/plural 2 "box")))
  (check (= "key" (util/plural-word 1 "key")))
  (check (= "keys" (util/plural-word 2 "key"))))

(deftest "a token count reads one way in the TUI, the import report and the relief warning"
  (each [n want] [[999 "999"] [12345 "12.3k"] [110000000 "110M"] [5100000000 "5.1B"] [999949999 "999.9M"]]
    (check (= want (format/format-token-count n)) (string n " is " want))))

(deftest "generations: listed newest first, and a rollback"
  (generations/seal! "test one")
  (def r (cells/api "GET" "/api/gateway/generations"))
  (check (indexed? (r "changes")))
  (check (= (r "version") organism/version))
  (when-let [g (first (r "changes"))]
    (check (= ((last (generations/all)) "n") (g "n")) "newest first")
    (check (= (g "n") (r "now")) "the folders stand at it"))
  (check (string/find "number" (caught |(cells/api "POST" "/api/gateway/generations/rollback" {"number" "x"}))))
  (check (string/find "no generation 999" (caught |(cells/api "POST" "/api/gateway/generations/rollback" {"number" 999})))))

(deftest "a generation sealed and one restored are facts of the log"
  (def sealed (store/events-of-type (organism/store) "organism.generation_sealed"))
  (check (not (empty? sealed)) "the boot's seal is on the record")
  (def g (last (generations/all)))
  (check (= (g "n") (get-in (last sealed) ["payload" "number"])) "under its number")
  (check (= organism/version (get-in (last sealed) ["payload" "binary"])) "and the binary's version")
  (generations/restore! (g "n"))
  (def restored (last (store/events-of-type (organism/store) "organism.generation_restored")))
  (check (= (g "n") (get-in restored ["payload" "to"])) "a restore names the generation it put back")
  (check (indexed? (get-in restored ["payload" "lines"])) "and what it changed"))

(deftest "util: text-of-blocks joins one kind of block, skipping what is not a block"
  (def blocks [{"type" "thinking" "text" "hm"} {"type" "text" "text" "a"} "stray" {"type" "text" "text" "b"} {"type" "thinking" "text" "m"}])
  (check (= "ab" (util/text-of-blocks blocks)) (util/text-of-blocks blocks))
  (check (= "a\nb" (util/text-of-blocks blocks "\n")) "a separator joins them")
  (check (= "hmm" (util/text-of-blocks blocks "" "thinking")) "thinking is its own kind")
  (check (= "" (util/text-of-blocks nil)) "nil is none"))

(deftest "health carries config.jsonc's facts, as the doctor does, once each"
  (def facts (cells/api "GET" "/api/gateway/health"))
  (check (find |(= "config" ($ "key")) facts) (string/format "the config fact in health: %j" (map |($ "key") facts)))
  (def d ((cells/api "POST" "/api/gateway/doctor") "facts"))
  (check (= 1 (count |(= "config" ($ "key")) d)) "the doctor lists it once"))

(deftest "keys: an auth.json that does not parse is named, and left as it is"
  (def broken "{ \"api_keys\": { \"openai\": { \"key\": \"made-up-keepme\" }, } }")
  (def before (util/slurp-or (paths/auth-path)))
  (def check-before api/key-check)
  (set api/key-check (fn [id key] [:works nil]))
  (spit (paths/auth-path) broken)
  (defer (do (set api/key-check check-before)
           (if before (spit (paths/auth-path) before) (os/rm (paths/auth-path))))
    (each key ["made-up-new" :null]
      (def why (caught |(cells/api "POST" "/api/gateway/keys" {"provider" "openai" "key" key})))
      (check (string/find "auth.json does not parse (malformed JSON at byte " why) why)
      (check (not (string/find "made-up" why)) "no part of a key is said"))
    (check (= broken (string (slurp (paths/auth-path)))))))

(deftest "health and doctor name an auth.json that does not read, with no part of a key"
  (def before (util/slurp-or (paths/auth-path)))
  (defn facts [] [(cells/api "GET" "/api/gateway/health") ((cells/api "POST" "/api/gateway/doctor") "facts")])
  (defn auth-facts [] (map (fn [fs] (filter |(= "auth" ($ "key")) fs)) (facts)))
  (defer (if before (spit (paths/auth-path) before) (os/rm (paths/auth-path)))
    (each [text words] [["{\"api_keys\": {\"openai\":{\"key\":\"made-up-cut" "auth.json does not parse (malformed JSON at byte "]
                        ["[1]" "auth.json is not a JSON object, so no key saved in it is used"]]
      (spit (paths/auth-path) text)
      (each found (auth-facts)
        (check (= 1 (length found)) (string/format "%j" found))
        (def f (or (first found) {}))
        (check (= "danger" (f "tone")) (string/format "%j" f))
        (check (string/has-prefix? words (string (f "detail"))) (string/format "%j" f))
        (check (string/find "mend the file" (string (f "remedy"))) (string/format "%j" f))
        (check (not (string/find "made-up" (string/format "%j" f))) "no part of a key")))
    (spit (paths/auth-path) "{}")
    (check (deep= @[@[] @[]] (auth-facts)) "one that reads is no problem")))

(finish)
