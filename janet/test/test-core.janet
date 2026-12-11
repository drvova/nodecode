(use /test/harness)
(import /nodecode/json)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/semver)
(import /nodecode/http)

(def home (scratch-home "core"))

(deftest "json round trip and errors"
  (def doc `{"a":[1,2.5,-3e2,null,true,false],"b":{"c":"hé\n😀"},"e":""}`)
  (def x (json/decode doc))
  (check (= 2.5 (get-in x ["a" 1])))
  (check (= :null (get-in x ["a" 3])) "null in an array keeps its place")
  (check (= "h\xC3\xA9\n\xF0\x9F\x98\x80" (get-in x ["b" "c"])) "unicode escapes and surrogate pairs")
  (check (deep= x (json/decode (json/encode x))) "encode then decode is identity")
  (check (= `{"a":1,"b":[1,2]}` (json/encode (json/decode-jsonc "{\n// c\n\"b\":[1,2,], /* x */ \"a\":1,}"))) "JSONC comments and trailing commas")
  (check (string/find "byte 0" (try (json/decode "say pong") ([e] e))) "error names the byte"))

(deftest "base64 and digests"
  (check (= "aGVsbG8gd29ybGQ=" (util/base64-encode "hello world")))
  (check (= "hello world" (string (util/base64-decode "aGVsbG8gd29ybGQ="))))
  (check (= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" (util/sha256-hex "abc"))))

(deftest "semver ranges"
  (check (semver/satisfies? "1.2.3" ">=1.0.0"))
  (check (not (semver/satisfies? "0.9.0" ">=1.0")))
  (check (semver/satisfies? "1.4.0" "^1.2"))
  (check (not (semver/satisfies? "2.0.0" "^1.2")))
  (check (semver/satisfies? "1.2.9" "~1.2.0"))
  (check (semver/satisfies? "0.9.0-janet" ">=0.9.0 <1.0")))

(deftest "store: append, index, torn tail, ownership"
  (def p (util/path-join home "h.jsonl"))
  (def lock (store/try-own p))
  (check lock "first owner takes the lock")
  (def s (store/open p))
  (store/append s "s-1" "session.created" @{"cwd" "/x"})
  (store/append s "s-1" "turn.started" @{} :turn-id "t-1")
  (store/append s "s-2" "session.created" @{"cwd" "/y"})
  (store/close s)
  (spit p (string (slurp p) `{"seq":4,"broke`))
  (def s2 (store/open p))
  (check (= 3 (store/cursor s2)) "a torn final line is cut")
  (store/append s2 "s-1" "turn.completed" @{} :turn-id "t-1")
  (check (= [2 4] (tuple ;(map |($ "seq") (store/session-events s2 "s-1" 1)))) "session events past a cursor")
  (check (= "/x" ((store/session s2 "s-1") "cwd")))
  (def r (util/run ["janet" "-e" (string `(import /nodecode/store) (print (store/owned-elsewhere? "` p `"))`)]))
  (check (string/find "true" (r :out)) "another process sees the lock held"))

(deftest "url parsing and no_proxy"
  (def u (http/parse-url "https://api.example.com:8443/v1/x?y=1"))
  (check (and (= 8443 (u :port)) (= "/v1/x?y=1" (u :path)) (u :tls)))
  (os/setenv "HTTPS_PROXY" "http://127.0.0.1:9")
  (os/setenv "NO_PROXY" "localhost,10.0.0.0/8,.internal")
  (check (nil? (http/proxy-for "10.2.3.4" true)) "CIDR match")
  (check (nil? (http/proxy-for "a.internal" true)) "suffix match")
  (check (http/proxy-for "api.example.com" true) "others go through the proxy"))

(finish)
