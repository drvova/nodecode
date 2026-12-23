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

(deftest "store: a line that is no fact, and a state file that is no state, are passed over"
  (def p (util/path-join home "odd.jsonl"))
  (def s (store/open p))
  (store/append s "s-1" "session.created" @{"cwd" "/x"})
  (store/close s)
  (spit p (string (slurp p) "5\n[1]\n{\"seq\":2}\n"
                  `{"seq":2,"type":"session.title","session_id":"s-1","payload":5}` "\n"
                  `{"seq":2,"type":"turn.started","session_id":7}` "\n"))
  (each odd ["[1]" "5" `{"s-1":5}` `"x"`]
    (spit (string p ".state.json") odd)
    (def s2 (store/open p))
    (check (= 1 (store/cursor s2)) "the one fact")
    (check (= "/x" ((store/session s2 "s-1") "cwd")))
    (check (nil? (store/state-get s2 "s-1" "k")) odd)
    (check (= 3 (store/state-put s2 "s-1" "k" 3)) odd)
    (store/close s2)
    (def s3 (store/open p))
    (check (= 3 (store/state-get s3 "s-1" "k")) "what is kept after it reads back")
    (store/close s3)))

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

(deftest "store: a write that fails leaves the log as it was, and says which file and why"
  (def p (util/path-join home "failed-write.jsonl"))
  (def s (store/open p))
  (store/append s "s-1" "session.created" @{"cwd" "/x"})
  (def before (slurp p))
  (def heard @[])
  (store/listen s (fn [e] (array/push heard (e "type"))))
  (def mend (stop-log s))
  (def [ok why] (protect (store/append s "s-1" "turn.input_committed" @{"message" "lost"})))
  (check (not ok) "it raises")
  (check (and (string/has-prefix? "the session log could not be written: " (string why))
              (string/find (s :path) (string why)) (string/has-suffix? ")" (string why))) (string why))
  (check (empty? heard) "nobody is told of it")
  (check (= 1 (store/cursor s) (length (store/session-events s "s-1"))) "it is no fact")
  (check (= "/x" (get-in (store/event s 1) ["payload" "cwd"])) "what the log holds is still read")
  # A turn's end is told all the same, and written once the file takes it.
  (store/append s "s-1" "turn.failed" @{"error" "disk"} :turn-id "t-1" :regardless true)
  (put s :decoded @{})
  (check (deep= @["turn.failed"] heard))
  (check (= "disk" (get-in (store/event s 2) ["payload" "error"])) "read before it is written")
  (check (deep= before (slurp p)) "the file is as it was")
  (mend)
  (store/append s "s-2" "session.created" @{"cwd" "/y"})
  (check (= 2 (length heard)) "written late, it is not told again")
  (put s :decoded @{})
  (check (= "/y" (get-in (store/event s 3) ["payload" "cwd"])))
  (store/append s "s-1" "turn.failed" @{} :turn-id "t-2" :regardless true)
  (store/close s)
  (def lines (map json/decode (string/split "\n" (string/trimr (slurp p)))))
  (check (deep= @[1 2 3 4] (map |($ "seq") lines)) "every fact in order, none missing")
  # Closed, it takes nothing: another process may own the file by then.
  (check (not (first (protect (store/append s "s-1" "x" @{})))) "a closed log refuses")
  (os/mkdir (util/path-join home "a-folder.jsonl"))
  (def [ok why] (protect (store/open (util/path-join home "a-folder.jsonl"))))
  (check (and (not ok) (string/has-prefix? "the session log could not be opened: " (string why))) (string/format "%q" why)))

(deftest "store: what a full disk cut short is taken back, and the next fact stands on a line of its own"
  (unless (not-on-windows "a disk that fills part way through a line" "it has no /dev/full and no limit on a file's size")
    # The child may write no file past 8 blocks: the fact that crosses that
    # reaches the disk in part, as on a full one.
    (def p (util/path-join home "filled.jsonl"))
    (def child (util/path-join home "fill.janet"))
    (spit child (string/format ```
      (import /nodecode/store)
      (def s (store/open %j))
      (def text (string/repeat "x" 700))
      (var why nil)
      (for i 0 40 (unless why (try (store/append s "s-1" "note" @{"text" text}) ([e] (set why e)))))
      (def held (string (slurp %j)))
      (print (string/format "%%j" [why (store/cursor s) (string/has-suffix? "}\n" held) (length (string/find-all "\n" held))]))
      # Room again for a small one: it goes behind the last whole line.
      (store/append s "s-2" "note" @{"text" "small"})
      ``` p p))
    (def r (util/run ["sh" "-c" "trap '' XFSZ; ulimit -f 8; exec janet \"$0\"" child]))
    (def [why cursor whole n] (parse (or (first (string/split "\n" (r :out))) "nil")))
    (check (string/has-suffix? "(File too large)" (string why)) (string/format "%j" r))
    (check (and whole (pos? cursor) (= n cursor)) (string/format "whole lines only: %j" [cursor n]))
    (def s (store/open p))
    (store/append s "s-3" "note" @{"text" "after"})
    (check (= "after" (get-in (last (store/session-events s "s-3")) ["payload" "text"])))
    (store/close s)
    (def lines (map json/decode (string/split "\n" (string/trimr (slurp p)))))
    (check (deep= (range 1 (inc (length lines))) (map |($ "seq") lines)) "no fact is missing"))
  (when (util/exists? "/dev/full")
    (def s (store/open "/dev/full"))
    (def [ok why] (protect (store/append s "s-1" "note" @{})))
    (check (and (not ok) (= "the session log could not be written: /dev/full (No space left on device)" why)) (string why))
    (store/close s)))

(deftest "store: a log an older version left damaged still gives the whole fact behind a torn one"
  (def p (util/path-join home "damaged.jsonl"))
  (defn line [q sid text] (string (json/encode @{"seq" q "session_id" sid "type" "turn.input_committed" "payload" @{"message" text "content" @[@{"type" "text"}]}})))
  (def torn (string/slice (line 2 "s-1" "a {\"b\": 1}") 0 -12))
  (spit p (string (line 1 "s-1" "one") "\n" torn (line 2 "s-2" "héllo {\"q\"}") "\n" torn torn (line 3 "s-2" "three") "\n" "junk\n" (line 4 "s-1" "four") "\n" torn))
  (def s (store/open p))
  (check (deep= @["one" "four"] (map |(get-in $ ["payload" "message"]) (store/session-events s "s-1"))))
  (check (deep= @["héllo {\"q\"}" "three"] (map |(get-in $ ["payload" "message"]) (store/session-events s "s-2"))))
  (store/append s "s-2" "note" @{"text" "next"})
  (store/close s)
  (def again (store/open p))
  (check (= 5 (store/cursor again)))
  (check (= "next" (get-in (store/event again 5) ["payload" "text"])) "the torn tail is cut before the next fact")
  (store/close again))

(deftest "store: a log opens on what its lines say of themselves, a payload decoded only where the index reads one"
  (def path (util/path-join (scratch-home "core-envelope") "history.jsonl"))
  (def st (store/open path))
  (store/append st "s-1" "session.created" @{"cwd" "/w" "title" "one"})
  (def big (string/repeat "a \"quoted\" line\n\u00e9 " 20000))
  (store/append st "s-1" "turn.input_committed" @{"message" big "seq" 900 "type" "session.deleted"} :turn-id "t-1")
  (store/append st nil "organism.loaded" @{"cells" @[{"seq" 7 "deep" [[[1 -2.5e3 true nil]]]}]})
  (store/append st "s-\"2\"" "turn.started" nil :turn-id "t-2")
  (store/append st "s-1" "session.title" @{"title" "named"})
  (store/close st)
  # Written by another hand: spaced, its members in another order, one name
  # escaped; then a line whose payload is broken, which is no fact.
  (spit path (string "{ \"payload\" : {\"a\": 1} , \"type\":\"turn.completed\", \"seq\" :6, \"session_id\":\"s-1\"}\n"
                     `{"payload":{},"type":"turn.failed","\u0073eq":7,"session_id":"s-1"}` "\n"
                     `{"payload":{"a":\q},"type":"turn.failed","seq":8,"session_id":"s-1"}` "\n") :ab)
  (def back (store/open path))
  (check (= 7 (store/cursor back)) (string (store/cursor back)))
  (def s (store/session back "s-1"))
  (check (= "named" (s "title")))
  (check (= "/w" (s "cwd")))
  (check (s :prompted))
  (check (deep= @[1 2 5 6 7] (s :seqs)) (string/format "%j" (s :seqs)))
  (check (deep= @[4] ((store/session back "s-\"2\"") :seqs)) "an id with a quote in it is read whole")
  (check (= big (get-in (store/event back 2) ["payload" "message"])) "and the fact itself reads as it was written")
  (check (deep= @[2] (map |($ "seq") (store/events-of-type back "turn.input_committed"))))
  (store/close back))

(finish)
