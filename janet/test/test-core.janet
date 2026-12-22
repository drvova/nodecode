(use /test/harness)
(import /nodecode/json)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/semver)
(import /nodecode/http)
(import /nodecode/sys)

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

(deftest "percent encoding and queries"
  (check (= "a-._~Z0%20%2F%25%E6%BC%A2%FF" (util/percent-encode "a-._~Z0 /%漢\xff")) "the unreserved bytes stand, every other is %XX")
  (check (= "/a:b@c%20d" (util/percent-encode "/a:b@c d" "/:@")) "and those the caller keeps")
  (check (= "漢+ %zz%4" (util/percent-decode "%E6%bc%A2+%20%zz%4")) "a % that opens no escape stands, + too")
  (check (= "a b+" (util/percent-decode "a+b%2B" true)) "+ is a space in a form")
  (check (deep= @[["a" "1"] ["a" "2 3"] ["b" ""] ["" "x"]] (util/query-pairs "a=1&&a=2+3&b&=x")) "a query's pairs, in order")
  (check (deep= @{"a" "1" "b" ""} (util/query-table "a=1&a=2&b")) "the first of a repeated name wins")
  (check (deep= @[] (util/query-pairs nil)) "no query, no pairs"))

(deftest "words parted at spaces"
  (check (deep= @["a" "b" "c\td"] (util/words "  a  b c\td ")) "the empty left out, a tab kept")
  (check (deep= @[] (util/words "   ")) "spaces alone are no word"))

(deftest "a seeded id and what a patch did"
  (check (= "ba7816bf-8f01-cfea-4141-40de5dae2223" (util/seeded-uuid "abc")) "SHA-256's first half, as a UUID")
  (check (deep= ["Created" "Deleted" "Edited" "Edited"]
                (tuple ;(map util/patch-verb ["--- /dev/null\n+++ b/x" "deleted file mode 100644" "@@ -1 +1 @@" nil])))
         "a patch's verb"))

(deftest "times in words"
  (check (deep= ["0.0s" "59.9s" "1m 00s" "59m 59s" "1h 00m" "26h 03m"]
                (tuple ;(map util/elapsed-text [0 59999 60000 3599999 3600000 93780000]))) "an elapse")
  (check (= "2009-02-13T23:31:30Z" (util/iso-second 1234567890)) "a UTC second"))

(deftest "characters counted and cut"
  (check (= "aé漢🙂" (string/join (map util/utf8-encode [97 0xE9 0x6F22 0x1F642]))) "one to four bytes")
  (check (= 3 (util/char-count "a漢🙂")) "characters, not bytes")
  (check (= 4 (util/char-offset "a漢🙂" 2)) "the byte two characters in")
  (check (= 8 (util/char-offset "a漢🙂" 9)) "past its end, the text's length")
  (check (= 8 (util/char-offset "a漢🙂" 1 4)) "counted from a byte offset")
  (check (= "漢" (util/char-slice "a漢🙂" 1 2)) "a slice by characters")
  (check (= "漢🙂" (util/char-slice "a漢🙂" 1)) "to the end without one")
  (check (= "" (util/char-slice "" 0 5))))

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
  (def r (util/run ["janet" "-e" (string `(import /nodecode/store) (print (store/owned-elsewhere? ` (string/format "%j" p) `))`)]))
  (check (string/find "true" (r :out)) "another process sees the lock held"))

(deftest "url parsing and no_proxy"
  (def u (http/parse-url "https://api.example.com:8443/v1/x?y=1"))
  (check (and (= 8443 (u :port)) (= "/v1/x?y=1" (u :path)) (u :tls)))
  (os/setenv "HTTPS_PROXY" "http://127.0.0.1:9")
  (os/setenv "NO_PROXY" "localhost,10.0.0.0/8,.internal")
  (check (nil? (http/proxy-for "10.2.3.4" true)) "CIDR match")
  (check (nil? (http/proxy-for "a.internal" true)) "suffix match")
  (check (http/proxy-for "api.example.com" true) "others go through the proxy"))


# --- the platform layer (sys.janet's win-native-proc part): shared helpers
# and their POSIX paths; test-windows.janet holds the Win32 ones.

(deftest "copy-tree copies a folder as cp -a does, in this process"
  (def from (util/path-join home "tree-from"))
  (util/mkdirp (util/path-join from "sub" "deeper"))
  (spit (util/path-join from "a.txt") "alpha")
  (def big (string/repeat "\x00\x01\xFE\xFF" 40000))
  (spit (util/path-join from "sub" "deeper" "big.bin") big)
  (spit (util/path-join from ".hidden") "dot entries too")
  (unless util/windows?
    (os/chmod (util/path-join from "a.txt") 8r751)
    (os/touch (util/path-join from "a.txt") 1000000000 1000000000)
    (os/symlink "a.txt" (util/path-join from "rel-link"))
    (os/symlink "/nonexistent/target" (util/path-join from "dangling")))
  (def to (util/path-join home "tree-to" "copy"))
  (check (= to (util/copy-tree from to)) "answers TO, its parent made")
  (check (= "alpha" (util/slurp-or (util/path-join to "a.txt"))))
  (check (= big (util/slurp-or (util/path-join to "sub" "deeper" "big.bin"))) "past one 64 KiB piece, byte for byte")
  (check (= "dot entries too" (util/slurp-or (util/path-join to ".hidden"))))
  (check-mode (util/path-join to "a.txt") 8r751 "a file's mode is kept")
  (unless util/windows?
    (check (= 1000000000 (os/stat (util/path-join to "a.txt") :modified)) "and its modification time")
    (check (= :link (os/lstat (util/path-join to "rel-link") :mode)) "a link stays a link")
    (check (= "a.txt" (os/readlink (util/path-join to "rel-link"))) "naming what it named")
    (check (= "/nonexistent/target" (os/readlink (util/path-join to "dangling"))) "even a dangling one"))
  (def one (util/path-join home "tree-file-copy"))
  (util/copy-tree (util/path-join from "a.txt") one)
  (check (= "alpha" (util/slurp-or one)) "a file alone is copied too")
  (check (try (do (util/copy-tree (util/path-join home "no-such") (util/path-join home "x")) false) ([_] true))
         "nothing there, a refusal"))

(deftest "file times to the nanosecond; processes by kill(2)"
  (def f (util/path-join home "stamp.txt"))
  (spit f "x")
  (def t (sys/modified f))
  (check (number? t) "a time")
  (check (< (math/abs (- t (os/time))) 120) "now")
  (check (nil? (sys/modified (util/path-join home "absent"))) "nothing there, nil")
  (def later (util/path-join home "stamp-later.txt"))
  (ev/sleep 0.05)
  (spit later "y")
  (check (> (sys/modified later) t) "a file written 50 ms later is later, within one second or not")
  (check (util/pid-live? (os/getpid)) "this process lives")
  (check (not (util/pid-live? 0)) "no pid 0")
  (def gone (os/spawn [(dyn :executable) "-e" "nil"] :p))
  (os/proc-wait gone)
  (check (not (util/pid-live? (gone :pid))) "a reaped child does not")
  (unless util/windows?
    # A shell's grandchild outlives a kill of the shell alone: kill-tree
    # finds it and sends SIGKILL itself.
    (def proc (os/spawn ["sh" "-c" "sleep 60 & echo $!; wait"] :p {:out :pipe}))
    (def line @"")
    (ev/with-deadline 10 (while (not (string/find "\n" line)) (ev/read (proc :out) 64 line)))
    (def grandchild (scan-number (util/trim line)))
    (check (and grandchild (util/pid-live? grandchild)) "the grandchild runs")
    (util/kill-tree proc)
    (try (os/proc-wait proc) ([_] nil))
    (check (wait-until |(not (util/pid-live? grandchild)) 10) "kill-tree ends it too")
    (check (not (sys/pid-signal 0 0)) "pid 0 is never signalled")))

(deftest "the desktop opener: open on a Mac, xdg-open where a display is"
  (check (deep= ["open" "https://x"] (sys/open-argv "https://x" :macos)) "macOS: open(1)")
  (check (nil? (sys/open-argv "https://x" :windows)) "Windows: no program (ShellExecuteExW)")
  (def saved (seq [k :in ["DISPLAY" "WAYLAND_DISPLAY"]] [k (os/getenv k)]))
  (defer (each [k v] saved (os/setenv k v))
    (os/setenv "DISPLAY" nil)
    (os/setenv "WAYLAND_DISPLAY" "")
    (check (nil? (sys/open-argv "https://x" :linux)) "no display: nothing can show it")
    # Linux alone: a Mac's open(1) needs no display, and would open it.
    (when (= :linux (os/which))
      (check (nil? (sys/open-target "https://x")) "and open-target says so"))
    (os/setenv "DISPLAY" ":0")
    (check (deep= ["xdg-open" "https://x"] (sys/open-argv "https://x" :linux)) "a display: xdg-open"))
  (check (nil? (sys/open-target nil)) "no target, nothing opened"))

(deftest "store: a head move and its workspace capture leave a session's place and age"
  (def p (util/path-join home "moves.jsonl"))
  (def s (store/open p))
  (store/append s "s-old" "session.created" @{"cwd" "/x"})
  (store/append s "s-old" "turn.completed" @{} :turn-id "t-1")
  (store/append s "s-new" "session.created" @{"cwd" "/y"})
  (def before ((store/session s "s-old") :updated-at))
  (store/append s "s-old" "session.head_moved" @{"reason" "rewind"})
  (store/append s "s-old" "session.workspace_captured" @{"boundary-kind" "preimage"})
  (store/append s "s-old" "session.head_moved" @{"reason" "redo"})
  (check (= before ((store/session s "s-old") :updated-at)) "the age is the last turn's")
  (check (= "s-new" ((first (store/sessions s)) :id)) "the newer session stays on top")
  (store/close s))

(deftest "what is not UTF-8 is written as U+FFFD, what is stays byte for byte"
  (def whole "a\tb \"q\" é 漢字 🙂 e\u0301 \x7f")
  (check (= whole (json/decode (json/encode whole))) "well-formed text comes back as it went")
  (check (= "\"漢字 🙂\"" (json/encode "漢字 🙂")) "and unescaped")
  (check (= "\"caf\uFFFD r\uFFFDsum\uFFFD\"" (json/encode "caf\xe9 r\xe9sum\xe9")) "Latin-1: one mark a byte")
  (check (= "\"x\uFFFD\\n[cut]\"" (json/encode "x\xe6\x97\n[cut]")) "half a character: one mark, the rest escaped as ever")
  (check (= "{\"k\uFFFD\":\"\uFFFD\"}" (json/encode {"k\xff" @"\xed\xa0\xbd"})) "a key too, and half a surrogate pair")
  (each s ["\xc0\xaf" "\xe0\x80\x80" "\xf4\x90\x80\x80" "\xed\xa0\x80" "\xe6\x97"]
    (check (not (util/utf8? s)) (string/format "%q is not UTF-8" s))
    (check (util/utf8? (util/valid-utf8 s)) "mended, it is")))

(deftest "a long text is cut between characters, the rest counted in characters"
  (check (= "abc" (util/truncate "abc" 3)))
  (check (= "ab\n[... 3 more characters cut]" (util/truncate "abcde" 2)))
  (each lead ["" "a" "ab"]
    (def cut (util/truncate (string lead (string/repeat "日" 100)) 90))
    (check (util/utf8? cut) (string "no half character after " (length lead) " letters"))
    (check (string/has-suffix? (string "\n[... " (if (empty? lead) 70 71) " more characters cut]") cut) (string/slice cut -40))))

(finish)
