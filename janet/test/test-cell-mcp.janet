# test-cell-mcp.janet -- the mcp cell: config, the JSON-RPC client, the stdio
# transport against test/mcp-fixture.janet, streamable HTTP against an
# in-process fixture, the generated functions, the manual, the kept
# catalog and /mcp.
#
# SPDX-License-Identifier: MIT
#
# Ported from the tests of nodecode-mcp in the cells hub
# (github.com/nodecode-ai/cells, tools/nodecode-mcp/test, MIT).

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/evolve)
(import /nodecode/api)
(import /nodecode/config)

(def home (scratch-home "cell-mcp"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def lock (store/try-own (util/path-join home "history.jsonl")))
(boot/start (util/path-join home "history.jsonl"))

(def rec (cells/install "mcp"))
(defn m
  "The cell's binding NAME (a var's current value), in its current load."
  [name]
  (def cenv (or (get-in cells/state [:cells "mcp" :env]) @{}))
  (def e (get cenv (symbol name)))
  (unless e (error (string "the mcp cell has no " name)))
  (if (e :ref) ((e :ref) 0) (e :value)))

(defn ev [form]
  (def [t e] (exec/run @{"form" form "yield_time_ms" 20000} :session-id "s-mcp" :cwd home))
  t)

(def fixture-path (util/path-join (os/cwd) "test/mcp-fixture.janet"))
(defn fixture-entry [& flags]
  @{"command" "janet" "args" @[fixture-path ;flags] "timeout_ms" 3000})

(var log-n 0)
(defn fresh-logs []
  (def d (util/path-join home (string "mcp-logs-" (++ log-n))))
  (util/mkdirp d)
  (put (m "settings") :log-directory d)
  d)

(defn config [& pairs] @{"servers" (table ;pairs)})
(defn start [section] ((m "start-cell") section))
(defn stop [] ((m "stop-cell")))
(defn server [name] ((m "find-server") name))
(defn state [name] ((server name) :state))
(defn wait-ready [name &opt seconds]
  (def s (server name))
  (wait-until |(and (not (index-of (s :state) [:connecting :disconnected])) (s :settled)) (or seconds 10))
  (s :state))
(defn call [& args] ((m "call") ;args))
(defn tool-fn [name & args] ((get-in (evolve/env) [(symbol "mcp/" name) :value]) ;args))
(defn caught [f] (try (do (f) nil) ([e] (string e))))
(defn slash [args] (cells/run-command "mcp" args "s1"))
(defn pid-live? [pid] (util/pid-live? pid))
(defn child-pid [name] (get-in (server name) [:client :transport :proc :pid]))

# ------------------------------------------------------------- config

(deftest "config: an entry's fields, defaults and refusals"
  (def pse (m "parse-server-entry"))
  (def s (pse "files" @{"command" "mcp-files" "args" ["--root" "/x"] "env" @{"B" "2" "A" "1"}}))
  (check (= :stdio (s :transport)))
  (check (deep= @["--root" "/x"] (s :args)))
  (check (deep= @[["A" "1"] ["B" "2"]] (s :env)) "env pairs in name order")
  (check (= 30000 (s :timeout-ms)) "the default timeout")
  (check (and (s :enabled) (s :lazy)))
  (def h (pse "remote" @{"url" "https://h/mcp" "headers" @{"Authorization" "Bearer x"}}))
  (check (= :http (h :transport)) "a url alone is http")
  (check (= "http https://h/mcp (1 header)" ((m "transport-text") h)))
  (check (= :http ((pse "r" @{"url" "https://h/mcp" "transport" "streamable-http"}) :transport)))
  (check (string/find "stdio needs a command" ((pse "x" @{}) :refusal)))
  (check (string/find "transport must be stdio or http" ((pse "x" @{"command" "c" "transport" "ws"}) :refusal)))
  (check (string/find "timeout_ms must be positive" ((pse "x" @{"command" "c" "timeout_ms" -1}) :refusal)))
  (check (string/find "only letters, digits" ((pse "a b" @{"command" "c"}) :refusal)))
  (check (= :refused (get-in ((m "make-registry-from-section") (config "bad" @{"transport" "http"})) [:servers 0 :state])))
  (check (not ((pse "off" @{"command" "c" "enabled" false}) :enabled)))
  (check (= :off ((pse "r" @{"url" "https://h" "oauth" false}) :oauth)))
  (check (string/find "oauth.client_registration" ((pse "r" @{"url" "https://h" "oauth" @{"client_registration" "x"}}) :refusal))))

(deftest "config: the child environment is the allowlist and the entry's env"
  (os/setenv "MCP_TEST_KEPT" "kept")
  (os/setenv "MCP_TEST_DROPPED" "dropped")
  (def spec ((m "parse-server-entry") "x" @{"command" "c" "env" @{"EXTRA" "e" "MCP_TEST_KEPT" "override"}}))
  (def env ((m "child-environment") spec ["MCP_TEST_KEPT" "PATH"]))
  (check (index-of "MCP_TEST_KEPT=override" env) "the entry's env wins")
  (check (not (index-of "MCP_TEST_KEPT=kept" env)))
  (check (index-of "EXTRA=e" env))
  (check (not (find |(string/has-prefix? "MCP_TEST_DROPPED" $) env)) "nothing outside the allowlist")
  (when util/windows?
    (check (find |(string/has-prefix? "SystemRoot=" $) env) "Windows' SystemRoot, whatever the allowlist"))
  (def [specs allowlist] ((m "parse-mcp-section") @{"servers" @{} "inherit_env_allowlist" ["A"]}))
  (check (deep= @["A"] allowlist))
  (def [_ dflt] ((m "parse-mcp-section") @{"servers" @{}}))
  (check (index-of "PATH" dflt) "the default allowlist"))

(deftest "references: ${NAME}, ${env:NAME}, ${file:PATH}"
  (def resolve (m "resolve-references"))
  (os/setenv "MCP_REF" "tok-1")
  (spit (util/path-join home "secret.txt") "  file-tok \n")
  (check (= "Bearer tok-1" (resolve "Bearer ${MCP_REF}" "headers.Authorization")))
  (check (= "tok-1" (resolve "${env:MCP_REF}" "x")))
  (check (= "file-tok" (resolve (string "${file:" home "/secret.txt}") "x")) "a file's text, trimmed")
  (check (string/find "is unset" (get (try (resolve "${MCP_NOPE_UNSET}" "x") ([e] e)) :detail "")))
  (check (string/find "not a reference" (get ((m "parse-server-entry") "x" @{"command" "c" "env" @{"A" "${what:x}"}}) :refusal "")))
  (check (string/find "absolute path" (get ((m "parse-server-entry") "x" @{"command" "c" "env" @{"A" "${file:rel}"}}) :refusal "")))
  (check (string/find "unclosed" (get ((m "parse-server-entry") "x" @{"command" "c" "env" @{"A" "${MCP_REF"}}) :refusal "")))
  (spit (util/path-join home "two-lines.txt") "a\nb")
  (check (string/find "line break" (get (try (resolve (string "${file:" home "/two-lines.txt}") "h") ([e] e)) :detail ""))
         "a header refuses a line break"))

# ------------------------------------------------------------ JSON-RPC

(defn memory-client [&opt tools]
  "A client over a scripted transport: initialize and tools/list answered."
  (def t @{:inbox @[] :sent @[] :closed false :kind :memory})
  (put t :send (fn [text deadline]
                 (def msg (json/decode text))
                 (array/push (t :sent) msg)
                 (when-let [id (msg "id")]
                   (array/push (t :inbox)
                               (case (msg "method")
                                 "initialize" @{"jsonrpc" "2.0" "id" id "result" @{"protocolVersion" "2025-06-18"
                                                                                  "serverInfo" @{"name" "memory" "version" "1"}
                                                                                  "instructions" "  Ask memory first.\n"}}
                                 "tools/list" @{"jsonrpc" "2.0" "id" id "result" @{"tools" (or tools @[])}}
                                 @{"jsonrpc" "2.0" "id" id "error" @{"code" -32601 "message" "nope"}})))))
  (put t :receive (fn [deadline]
                    (cond (t :closed) :closed
                          (empty? (t :inbox)) :timeout
                          (let [x (first (t :inbox))] (array/remove (t :inbox) 0) x))))
  (put t :close (fn [] (put t :closed true)))
  [((m "make-client") t) t])

(deftest "rpc: handshake, pagination-free list, errors and stale replies"
  (def [client t] (memory-client @[@{"name" "a" "inputSchema" @{}} @{"description" "no name"}]))
  (def deadline ((m "deadline-after") 1000))
  ((m "handshake") client deadline)
  (check (= "memory" (get-in client [:server-info "name"])))
  (check (= "Ask memory first." (client :instructions)) "instructions trimmed")
  (check (= "notifications/initialized" ((last (t :sent)) "method")))
  (check (= "nodecode" (get-in (t :sent) [0 "params" "clientInfo" "name"])))
  (check (= "2025-06-18" (get-in (t :sent) [0 "params" "protocolVersion"])))
  (def tools ((m "list-tools") client deadline))
  (check (= 1 (length tools)) "an entry without a name is skipped")
  (def e (try ((m "rpc-request") client "bogus" nil deadline) ([e] e)))
  (check (= :rpc-error (e :mcp)))
  (check (string/find "code -32601: nope" (e :detail)))
  # a stale reply, a server ping and a notification before the answer
  (array/push (t :inbox) @{"jsonrpc" "2.0" "id" 999 "result" @{}})
  (array/push (t :inbox) @{"jsonrpc" "2.0" "id" "p" "method" "ping"})
  (array/push (t :inbox) @{"jsonrpc" "2.0" "method" "notifications/tools/list_changed"})
  (def id ((m "rpc-send-request") client "tools/list" nil deadline))
  ((m "rpc-await-reply") client id "tools/list" deadline)
  (check (= 1 (client :stale)) "a stale reply is counted and skipped")
  (check (client :list-changed) "list_changed is noted")
  (check (find |(and (= "p" ($ "id")) (deep= @{} ($ "result"))) (t :sent)) "ping answered empty")
  (def answering (t :send))
  (put t :send (fn [text deadline] nil))
  (check (= :timeout ((try ((m "rpc-request") client "tools/list" nil deadline) ([e] e)) :mcp)) "silence is a timeout")
  (put t :send answering)
  ((t :close))
  (check (= :closed ((try ((m "rpc-await-reply") client 1 "x" deadline) ([e] e)) :mcp))))

(deftest "rpc: tools/list follows nextCursor and keeps 64"
  (def pages @{"first" @{"tools" (seq [i :range [0 40]] @{"name" (string "t" i)}) "nextCursor" "c2"}
               "c2" @{"tools" (seq [i :range [40 80]] @{"name" (string "t" i)})}})
  (def [client t] (memory-client))
  (put t :send (fn [text deadline]
                 (def msg (json/decode text))
                 (array/push (t :inbox) @{"jsonrpc" "2.0" "id" (msg "id")
                                          "result" (pages (or (get-in msg ["params" "cursor"]) "first"))})))
  (check (= 64 (length ((m "list-tools") client ((m "deadline-after") 1000)))) "two pages, capped at 64"))

# -------------------------------------------------------------- surface

(defn schema-of [& names]
  @{"type" "object" "properties" (tabseq [n :in names] n @{"type" "string"})})

(deftest "surface: keys fold to the schema"
  (def rk (m "resolve-key"))
  (def s (schema-of "per_page" "includeSnapshot" "plain"))
  (check (= "per_page" (rk :per-page s)))
  (check (= "includeSnapshot" (rk :include-snapshot s)))
  (check (= "plain" (rk :plain s)))
  (check (= "foo_bar" (rk :foo-bar s)))
  (check (= "Exact-Name" (rk "Exact-Name" s)))
  (check (= "perPage" (rk :per-page (schema-of "perPage"))))
  (check (string/has-prefix? "MCP-ERROR" (caught |(rk :perpage (schema-of "per_page" "perPage")))))
  (check (= "per_page" (rk :per_page (schema-of "per_page" "perPage")))))

(deftest "surface: values cross as JSON"
  (def [a timeout limit] ((m "build-arguments") (schema-of "a")
                          [:a "s" :n 3 :yes true :no :false :none nil :null-one :null
                           :list [1 "two" :three] :nested {:inner-key 1 :deep {:x true}}
                           :timeout 5 :limit 100]))
  (check (= "s" (a "a")))
  (check (= 3 (a "n")))
  (check (= true (a "yes")))
  (check (= false (a "no")) ":false is false")
  (check (not (has-key? a "none")) "nil is absent")
  (check (string/find `"null_one":null` (json/encode a)) ":null is null")
  (check (deep= @[1 "two" "three"] (a "list")))
  (check (= 1 (get-in a ["nested" "inner_key"])) "snake_case keys")
  (check (= true (get-in a ["nested" "deep" "x"])))
  (check (= 5 timeout))
  (check (= 100 limit))
  (check (not (has-key? a "timeout")))
  (check (= 600 (get ((m "build-arguments") nil [:timeout 100000]) 1)) "the timeout is capped")
  (check (string/has-prefix? "MCP-ERROR" (caught |((m "build-arguments") nil [:a])))))

(deftest "surface: every block kind renders"
  (def r (json/decode `{"content":[
     {"type":"text","text":"hello"},
     {"type":"image","data":"AAAABBBB","mimeType":"image/png"},
     {"type":"audio","data":"CC","mimeType":"audio/wav"},
     {"type":"resource_link","uri":"file:///x"},
     {"type":"resource","resource":{"uri":"file:///y","text":"y body"}},
     {"type":"resource","resource":{"uri":"file:///z","mimeType":"application/octet-stream","blob":"ZZZZ"}},
     {"type":"mystery"}]}`))
  (check (= (string "hello\n[mcp image content: image/png, 8 base64 bytes]\n[mcp audio content: audio/wav, 2 base64 bytes]\n"
                    "[mcp resource link: file:///x]\n[mcp resource file:///y]\ny body\n"
                    "[mcp resource file:///z: application/octet-stream, 4 base64 bytes]\n[mcp mystery content]")
            ((m "render-result") r)))
  (check (string/find `"answer": 42` ((m "render-result") (json/decode `{"content":[],"structuredContent":{"answer":42}}`))))
  (check ((m "result-error?") (json/decode `{"isError":true}`)))
  (check ((m "result-error?") (json/decode `{"is_error":true}`)))
  (check (not ((m "result-error?") (json/decode `{"isError":false}`))))
  (def clipped ((m "clip") (string/repeat "x" 100) 40))
  (check (= 40 (string/find "\n" clipped)))
  (check (string/find "truncated 60 chars; raise :limit" clipped))
  (check (= "short" ((m "clip") "short" 40))))

(deftest "surface: argument text and tool lines"
  (def tool @{:name "read_file" :description "Read   a\nfile  from disk"
              :schema (json/decode `{"properties":{"path":{"type":"string"},"limit":{"type":"integer"}},"required":["path"]}` false true)})
  (check (= ":path* :limit" ((m "argument-text") tool)))
  (check (= "(mcp/files/read-file :path* :limit) - Read a file from disk" ((m "tool-line") "files" tool))))

(deftest "wrappers: names fold to kebab-case, collisions get suffixes"
  (def kebab (m "kebab"))
  (check (= "read-file" (kebab "read_file")))
  (check (= "search-issues" (kebab "searchIssues")))
  (check (= "get-html2-text" (kebab "getHTML2Text")))
  (check (= "a-b" (kebab "a.b")))
  (check (= "already-kebab" (kebab "already-kebab")))
  (check (= "my-srv/read-file" ((m "tool-function-name") "my_srv" "read_file")))
  (def taken @{})
  (def u (m "unique-function-name"))
  (check (= "s/read-file" (u "s" "read_file" taken)))
  (check (= "s/readfile" (u "s" "readFile" taken)))
  (check (= "s/readfile-2" (u "s" "readfile" taken))))

(deftest "wrappers: real functions in the eval environment"
  (fresh-logs)
  (def srv ((m "make-server") ((m "parse-server-entry") "srv" @{"command" "x"})))
  (put srv :tools @[@{:name "read_file" :description "Read one file."
                      :schema (json/decode `{"type":"object","properties":{"path":{"type":"string"},"per_page":{"type":"integer"}},"required":["path"]}` false true)}
                    @{:name "gone_soon" :description "" :schema @{}}])
  ((m "sync-tool-functions") srv)
  (def entry (get (evolve/env) 'mcp/srv/read-file))
  (check (function? (get entry :value)) "the function exists")
  (check (string/find "Read one file." (entry :doc)) "the description is the docstring")
  (check (string/find "(mcp/srv/read-file :path* :per-page)" (entry :doc)) "with the call form")
  (check (string/find "required: path (string)" (entry :doc)))
  (check (get (evolve/env) 'mcp/srv/gone-soon))
  (put srv :tools @[(first (srv :tools))])
  ((m "sync-tool-functions") srv)
  (check (nil? (get (evolve/env) 'mcp/srv/gone-soon)) "a tool gone from a fresh list is unbound")
  (check (get (evolve/env) 'mcp/srv/read-file) "the survivor stays")
  ((m "undefine-tool-functions") srv)
  (check (nil? (get (evolve/env) 'mcp/srv/read-file)))
  (check (empty? (srv :symbols))))

# ---------------------------------------------------------------- stdio

(deftest "stdio: connects, lists and calls"
  (fresh-logs)
  (def stop-thunk (start (config "probe" (fixture-entry))))
  (check (function? stop-thunk) "start-cell returns a stop thunk")
  (check (= :ready (wait-ready "probe")) "the fixture connects")
  (def snap ((m "server-snapshot") (server "probe")))
  (check (= 10 (snap :tool-count)) "the catalog is listed")
  (check (= "fixture" (get-in snap [:server-info "name"])))
  (check (string/has-prefix? "echo: hi" (call "probe" "echo" :message "hi")))
  (def answer (tool-fn "probe/echo" :message "x" :per-page 5 :include-snapshot true))
  (check (string/find `"per_page": 5` answer) ":per-page folds to per_page")
  (check (string/find `"includeSnapshot": true` answer) ":include-snapshot folds")
  (check (string/find `"message": "x"` answer))
  (check (string/find "echo: via-eval" (ev `(mcp/probe/echo :message "via-eval")`)) "the model reaches it through eval")
  (check (string/find "echo: by-name" (ev `(mcp/call "probe" "echo" :message "by-name")`)))
  (check (string/find "MCP-TOOL-ERROR" (ev `(mcp/call "probe" "fail")`)) "an error reads as its kind")
  (check (string/find `"odd_key": 1` (call "probe" "echo" "message" "s" "odd_key" 1)) "string keys pass verbatim")
  (check (string/find "echo: folded" (call "probe" "Echo" :message "folded")))
  (check (string/find "probe/fail: echo refused: fail requested" (caught |(call "probe" "fail"))))
  (check (string/has-prefix? "MCP-TOOL-ERROR" (caught |(call "probe" "fail"))))
  (check (string/find "echo" (caught |(call "probe" "nonesuch"))))
  (check (string/has-prefix? "MCP-UNKNOWN-TOOL" (caught |(call "probe" "nonesuch"))))
  (check (string/has-prefix? "MCP-UNKNOWN-SERVER" (caught |(call "ghost" "echo"))))
  (check (= :ready (state "probe")) "none of that cost the connection")
  (stop))

(deftest "stdio: a timeout keeps the connection and skips the late reply"
  (fresh-logs)
  (start (config "probe" (fixture-entry)))
  (wait-ready "probe")
  (def text (caught |(call "probe" "late" :ms 800 :timeout 0.3)))
  (check (string/has-prefix? "MCP-TIMEOUT" text))
  (check (string/find "connection is kept" text))
  (check (= :ready (state "probe")))
  (check (string/has-prefix? "echo: again" (call "probe" "echo" :message "again")))
  (check (= 1 (get-in (server "probe") [:client :stale])))
  (stop))

(deftest "stdio: death, then a lazy reconnect"
  (fresh-logs)
  (start (config "probe" (fixture-entry)))
  (wait-ready "probe")
  (def first-pid (child-pid "probe"))
  (def text (caught |(call "probe" "die")))
  (check (string/has-prefix? "MCP-OFFLINE" text))
  (check (string/find ".stderr.log" text))
  (check (= :error (state "probe")))
  (check (string/has-prefix? "echo: back" (call "probe" "echo" :message "back")))
  (check (= :ready (state "probe")))
  (check (not= first-pid (child-pid "probe")) "on a fresh process")
  (check (string/find "dying on request" (slurp ((m "stderr-log-path") "probe"))))
  (stop))

(deftest "stdio: a garbage line, server requests and list_changed"
  (fresh-logs)
  (start (config "probe" (fixture-entry)))
  (wait-ready "probe")
  (check (= "exploded and survived" (call "probe" "explode")))
  (check (= "roots answered: -32601" (call "probe" "roots")))
  (check (= "ping answered: {}" (call "probe" "ping_me")))
  (check (= "changed" (call "probe" "changed")))
  (check (= 11 (length ((server "probe") :tools))))
  (check (get (evolve/env) 'mcp/probe/echo2) "the new tool is a function")
  (check (string/find "probe/echo2" ((m "primer-text"))) "and the primer names it")
  (stop))

(deftest "stdio: a slow handshake fails the server"
  (fresh-logs)
  (def entry (fixture-entry "--slow-init"))
  (put entry "timeout_ms" 500)
  (start (config "slow" entry))
  (check (= :error (wait-ready "slow")))
  (check (string/find "initialize" ((server "slow") :error)))
  (check (nil? ((server "slow") :client)) "with the child closed")
  (stop))

(deftest "stdio: pages, stderr and stop"
  (fresh-logs)
  (start (config "probe" (fixture-entry "--pages" "--stderr-noise")))
  (wait-ready "probe")
  (check (= 10 (length ((server "probe") :tools))))
  (check (string/find "hello from stderr" (slurp ((m "stderr-log-path") "probe"))))
  (check (string/find ";; mcp probe: launched" (slurp ((m "stderr-log-path") "probe"))))
  (def pid (child-pid "probe"))
  (check (pid-live? pid))
  (stop)
  (check (not (pid-live? pid)) "stop leaves no live child")
  (check (nil? (m "registry")) "and no registry")
  (check (nil? (get (evolve/env) 'mcp/probe/echo))))

(deftest "stdio: stop closes every server at once"
  (fresh-logs)
  (start (config "a" (fixture-entry "--linger") "b" (fixture-entry "--linger") "c" (fixture-entry "--linger")))
  (each n ["a" "b" "c"] (check (= :ready (wait-ready n))))
  (def pids (map child-pid ["a" "b" "c"]))
  (def t0 (os/clock :monotonic))
  (stop)
  (check (< (- (os/clock :monotonic) t0) 1.2) "the stop takes about one close")
  (check (not (some pid-live? pids)) "and every server is gone"))

(defn landing [url &opt state]
  (def q ((m "query-params") url))
  (defn p [k] (get (find |(= k ($ 0)) q) 1))
  (string (p "redirect_uri") "?code=fixture-code&state=" (or state (p "state"))))

(deftest "stdio: a command that signs in fails fast and keeps its process"
  (fresh-logs)
  (def entry (fixture-entry "--sign-in"))
  (put entry "timeout_ms" 30000)
  (def t0 (os/clock :monotonic))
  (start (config "pay" entry))
  (check (= :error (wait-ready "pay" 20)) "waiting on a browser settles in error")
  (check (< (- (os/clock :monotonic) t0) 10) "long before its deadline")
  (def srv (server "pay"))
  (def url (get-in srv [:sign-in :url]))
  (check (string/find "pay needs a sign-in" (or (srv :error) "")))
  (check (string/find "sign pay in from /mcp" (or (srv :error) "")))
  (check (string/has-prefix? "https://auth.invalid/authorize?" (or url "")))
  (check (pid-live? (child-pid "pay")) "the command is kept")
  (check (string/find (or url "none") ((m "status"))) "status names the address whole")
  (def t1 (os/clock :monotonic))
  (def text (caught |(call "pay" "echo" :message "x")))
  (check (string/find (or url "none") (or text "")) "a call fails with the address")
  (check (< (- (os/clock :monotonic) t1) 6) "at once")
  (check (string/find (or url "none") ((m "login") "pay")) "login answers the address")
  (check (string/find "does not belong" ((m "login") "pay" "http://127.0.0.1:1/oauth/callback?code=c&state=s")))
  (check (string/find "does not belong" ((m "login") "pay" (landing url "stale"))))
  (check (string/find "signed in" ((m "login") "pay" (landing url))))
  (check (= :ready (srv :state)))
  (check (nil? (srv :sign-in)))
  (check (string/has-prefix? "echo: paid" (call "pay" "echo" :message "paid")))
  # asked again mid-session
  (check (= "signed out" (call "pay" "sign_out")))
  (def held (caught |(call "pay" "echo" :message "held")))
  (def url2 (get-in srv [:sign-in :url]))
  (check (and url2 (string/find url2 (or held ""))) "a held call fails with the new address")
  (check (string/find "goes through once" (or held "")))
  (check (string/find "handed" ((m "login") "pay" (landing url2))))
  (check (string/has-prefix? "echo: after" (call "pay" "echo" :message "after")))
  (check (= :ready (srv :state)))
  (stop))

(deftest "stdio: an address on stderr that is answered anyway"
  (fresh-logs)
  (start (config "probe" (fixture-entry "--chatty")))
  (wait-ready "probe")
  (check (= "chatty answered" (call "probe" "chatty")))
  (check (= :ready (state "probe")))
  (check (nil? ((server "probe") :sign-in)))
  (stop))

(deftest "stdio: an OAuth authorization address is read off a line"
  (def ar (m "authorization-request"))
  (def [url redirect] (ar "https://access.example/mcp/oauth2/authorize?response_type=code&client_id=c1&redirect_uri=http%3A%2F%2Flocalhost%3A42286%2Foauth%2Fcallback&state=s1&scope=mcp"))
  (check (string/has-prefix? "https://access.example/mcp/oauth2/authorize?" url))
  (check (= "http://localhost:42286/oauth/callback" redirect))
  (check (nil? (ar "[1] Connecting to remote server: https://mcp.example.com")))
  (check (nil? (ar "see https://x.example/authorize?client_id=c1"))))

# ---------------------------------------------------------------- HTTP

(defn http-fixture [&opt opts]
  (def fx @{:requests @[] :deletes 0 :session-id (get opts :session-id) :sse (get opts :sse)
            :require (get opts :require)})
  (defn respond [conn status headers body]
    (def hs @"")
    (eachp [k v] headers (buffer/push hs k ": " v "\r\n"))
    (:write conn (string "HTTP/1.1 " status " X\r\n" hs "Content-Length: " (length body) "\r\nConnection: close\r\n\r\n" body)))
  (defn handler [conn]
    (defer (:close conn)
      (def buf @"")
      (while (and (not (string/find "\r\n\r\n" buf)) (:read conn 4096 buf)))
      (def cut (string/find "\r\n\r\n" buf))
      (def lines (string/split "\r\n" (string/slice buf 0 cut)))
      (def method (first (string/split " " (first lines))))
      (def headers (tabseq [l :in (slice lines 1) :let [i (string/find ":" l)] :when i]
                     (string/ascii-lower (string/slice l 0 i)) (string/trim (string/slice l (inc i)))))
      (def len (scan-number (get headers "content-length" "0")))
      (def body (buffer/slice buf (+ cut 4)))
      (while (< (length body) len) (:read conn (- len (length body)) body))
      (cond
        (= method "DELETE") (do (++ (fx :deletes)) (respond conn 200 {"Content-Type" "text/plain"} "bye"))
        (let [msg (json/decode body)
              id (msg "id")
              rmethod (msg "method")
              session (fx :session-id)
              sh (if session {"Mcp-Session-Id" session} {})]
          (array/push (fx :requests) [method headers msg])
          (defn reply [key result]
            (respond conn 200 (merge {"Content-Type" "application/json"} sh)
                     (json/encode @{"jsonrpc" "2.0" "id" id key result})))
          (cond
            (and (fx :require) (not= (get headers ((fx :require) 0)) ((fx :require) 1)))
            (respond conn 401 {"Content-Type" "text/plain"} "unauthorized")
            (nil? id) (respond conn 202 {"Content-Type" "text/plain"} "")
            (and session (not= rmethod "initialize") (not= (headers "mcp-session-id") session))
            (respond conn 404 {"Content-Type" "text/plain"} "no such session")
            (= rmethod "initialize")
            (reply "result" @{"protocolVersion" "2025-06-18" "serverInfo" @{"name" "http-fixture" "version" "1"}})
            (= rmethod "tools/list")
            (reply "result" @{"tools" @[@{"name" "echo" "description" "Echo over HTTP"
                                         "inputSchema" @{"type" "object" "properties" @{"message" @{"type" "string"}}
                                                         "required" @["message"]}}]})
            (= rmethod "tools/call")
            (let [result @{"content" @[@{"type" "text" "text" (string "echo: " (get-in msg ["params" "arguments" "message"]))}]}]
              (if (fx :sse)
                (respond conn 200 (merge {"Content-Type" "text/event-stream"} sh)
                         (string "event: message\ndata: "
                                 (json/encode @{"jsonrpc" "2.0" "method" "notifications/message" "params" @{"level" "info" "data" "first"}})
                                 "\n\nevent: message\ndata: " (json/encode @{"jsonrpc" "2.0" "id" id "result" result}) "\n\n"))
                (reply "result" result)))
            (reply "error" @{"code" -32601 "message" "nope"}))))))
  (def srv (net/server "127.0.0.1" 0 handler))
  (put fx :server srv)
  (put fx :port (get (net/localname srv) 1))
  fx)

(defn http-entry [fx & pairs]
  (merge @{"url" (string "http://127.0.0.1:" (fx :port) "/mcp") "timeout_ms" 3000} (table ;pairs)))

(deftest "http: a JSON round trip"
  (fresh-logs)
  (def fx (http-fixture))
  (start (config "remote" (http-entry fx)))
  (check (= :ready (wait-ready "remote")))
  (check (= "echo: hi" (call "remote" "echo" :message "hi")))
  (check (deep= @["initialize" "notifications/initialized" "tools/list" "tools/call"]
                (map |(get-in $ [2 "method"]) (fx :requests))))
  (def hs (get-in fx [:requests 3 1]))
  (check (= "2025-06-18" (hs "mcp-protocol-version")))
  (check (string/find "text/event-stream" (hs "accept")))
  (stop)
  (:close (fx :server)))

(deftest "http: an SSE reply after a notification"
  (fresh-logs)
  (def fx (http-fixture {:sse true}))
  (start (config "remote" (http-entry fx)))
  (wait-ready "remote")
  (check (= "echo: streamed" (call "remote" "echo" :message "streamed")))
  (stop)
  (:close (fx :server)))

(deftest "http: the session id is echoed and DELETEd"
  (fresh-logs)
  (def fx (http-fixture {:session-id "sess-42"}))
  (start (config "remote" (http-entry fx)))
  (wait-ready "remote")
  (check (= "echo: s" (call "remote" "echo" :message "s")))
  (check (nil? (get-in fx [:requests 0 1 "mcp-session-id"])))
  (check (= "sess-42" (get-in fx [:requests 2 1 "mcp-session-id"])))
  (stop)
  (check (= 1 (fx :deletes)) "stop DELETEs the session")
  (:close (fx :server)))

(deftest "http: a refused status names only its code"
  (fresh-logs)
  (def fx (http-fixture {:require ["authorization" "Bearer right"]}))
  (start (config "remote" (http-entry fx "headers" @{"Authorization" "Bearer wrong-secret"})))
  (check (= :error (wait-ready "remote")))
  (def text ((server "remote") :error))
  (check (string/find "HTTP 401" text))
  (check (not (string/find "wrong-secret" text)))
  (start (config "remote" (http-entry fx "headers" @{"Authorization" "Bearer right"})))
  (check (= :ready (wait-ready "remote")) "the right header connects")
  (stop)
  (:close (fx :server)))

(deftest "http: an expired session reconnects"
  (fresh-logs)
  (def fx (http-fixture {:session-id "one"}))
  (start (config "remote" (http-entry fx)))
  (wait-ready "remote")
  (put fx :session-id "two")
  (check (string/find "session expired" (caught |(call "remote" "echo" :message "x"))))
  (check (= "echo: y" (call "remote" "echo" :message "y")))
  (stop)
  (:close (fx :server)))

(deftest "http: a notification's POST awaits no answer"
  (def aw (m "answer-awaited?"))
  (check (aw `{"jsonrpc":"2.0","id":1,"method":"tools/list"}`))
  (check (not (aw `{"jsonrpc":"2.0","method":"notifications/initialized"}`)))
  (check (not (aw `{"jsonrpc":"2.0","id":7,"result":{}}`))))

# ------------------------------------------------------- the cell and /mcp

(deftest "cell: /mcp is registered and stop takes the manual down"
  (fresh-logs)
  (start (config "probe" (fixture-entry)))
  (check (get-in cells/state [:commands "mcp"]) "/mcp is registered")
  (check (= :ready (wait-ready "probe")))
  (check (organism/help-topic :mcp) "(help :mcp) is on the manual")
  (check (string/find "(mcp/probe/echo" (ev "(help :mcp)")) "help :mcp carries the catalog")
  (stop)
  (check (nil? (m "registry")))
  (check (nil? (organism/help-topic :mcp)) "and the manual"))

(deftest "cell: disabled, a second start, idempotent stop"
  (fresh-logs)
  (def section (config "probe" (fixture-entry)))
  (put section "enabled" false)
  (start section)
  (check (nil? (m "registry")) "enabled: false connects nothing")
  (start (config "probe" (fixture-entry)))
  (wait-ready "probe")
  (def first-registry (m "registry"))
  (def first-server (server "probe"))
  (start (config "probe" (fixture-entry)))
  (check (not= first-registry (m "registry")) "a second start replaces the registry")
  (check (= :stopped (first-server :state)))
  (wait-ready "probe")
  (check (string/has-prefix? "echo: two" (call "probe" "echo" :message "two")))
  (stop) (stop)
  (check (nil? (m "registry")) "stop is idempotent"))

(deftest "cell: /mcp status lines"
  (fresh-logs)
  (start (config "probe" (fixture-entry)
                 "dead" @{"command" "/nonexistent/mcp-server" "timeout_ms" 500}
                 "off" @{"command" "x" "enabled" false}
                 "bad" @{"transport" "http"}))
  (wait-ready "probe")
  (wait-ready "dead")
  (def line (slash ""))
  (check (string/has-prefix? "MCP: bad refused (" line))
  (check (string/find "dead error (cannot launch /nonexistent/mcp-server" line))
  (check (string/find "off off; probe ready 10 tools" line))
  (check (= line (slash "status")))
  (check (string/find "off off" (slash "off")) "a server's name answers its line")
  (check (string/has-prefix? "MCP: probe (10 tools): echo, fail, late" (slash "tools probe")))
  (check (string/has-prefix? "MCP: dead is error (" (slash "tools dead")))
  (check (= "MCP: off is off -- /mcp turns off on" (slash "tools off")))
  (check (= "/mcp has no server named “nope”: the servers are “bad”, “dead”, “off”, “probe”" (caught |(slash "tools nope"))))
  (check (= "restart takes a server's name: /mcp restart SERVER; the servers are “bad”, “dead”, “off”, “probe”" (caught |(slash "restart"))))
  (check (string/find "disabled in config" (slash "restart off")))
  (check (= "/mcp status takes nothing after it (not “x”)" (caught |(slash "status x"))))
  (check (= "/mcp has no choice named “frobnicate”: it takes status, on SERVER, off SERVER, restart SERVER, tools SERVER, login SERVER [ADDRESS], logout SERVER or test SERVER." (caught |(slash "frobnicate"))))
  (check (string/has-prefix? "/mcp has no choice named “Frob”: " (caught |(slash "Frob"))) "the word quoted as typed")
  (def status ((m "status")))
  (check (string/find "probe: ready, 10 tools, stdio janet" status))
  (check (string/find "server fixture 0.0.0" status))
  (check (string/find "stderr: " status))
  (def tools ((m "tools") "probe"))
  (check (string/has-prefix? "probe: ready, 10 tools" tools))
  (check (string/find "\n  (mcp/probe/echo :message* :per-page :include-snapshot) - Echo a message back" tools))
  (check (string/find `"required": [` ((m "schema") "probe" "echo")))
  (check (string/has-prefix? "MCP-UNKNOWN-TOOL" (caught |((m "schema") "probe" "ghost"))))
  (stop)
  (check (= "no MCP servers are configured: add one under mcp.servers in config.jsonc" (caught |(slash "tools probe")))))

(deftest "cell: headers never show"
  (fresh-logs)
  (start (config "remote" @{"url" "http://127.0.0.1:9/mcp" "headers" @{"Authorization" "Bearer secret-9"} "timeout_ms" 500}))
  (wait-ready "remote")
  (def status ((m "status")))
  (check (string/find "remote: error (" status))
  (check (string/find "http http://127.0.0.1:9/mcp (1 header)" status))
  (check (not (string/find "secret-9" status)))
  (stop))

(deftest "cell: restart answers at once and reconnects"
  (fresh-logs)
  (start (config "probe" (fixture-entry)))
  (wait-ready "probe")
  (def before ((server "probe") :connected-at))
  (ev/sleep 1.1)
  (check (= "MCP: restarting probe; /mcp follows it" (slash "restart probe")))
  (check (wait-until |(let [at ((server "probe") :connected-at)] (and at (> at before))) 10))
  (check (string/has-prefix? "echo: after" (call "probe" "echo" :message "after")))
  (stop))

(deftest "cell: /mcp on and off write the config"
  (fresh-logs)
  (write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}
                      "mcp" {"servers" {"probe" (fixture-entry)}}})
  (cells/restart-cells "mcp")
  (check (= :ready (wait-ready "probe")) "the cell starts from the config")
  (check (= "MCP: probe off" (slash "off probe")))
  (check (= false (get-in (json/decode-jsonc (slurp (util/path-join home "config.jsonc"))) ["mcp" "servers" "probe" "enabled"])))
  (check (wait-until |(and (m "registry") (= :disabled (state "probe"))) 10) "the cell starts again with it off")
  (check (string/find "on; it connects now" (slash "on probe")))
  (check (wait-until |(and (m "registry") (index-of (state "probe") [:ready :idle])) 10) "on again")
  (stop)
  (write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}}))

(deftest "cell: with no servers /mcp says so and there is no manual"
  (fresh-logs)
  (start (config))
  (check (nil? (m "registry")))
  (check (nil? ((m "primer-text"))))
  (check (nil? (organism/help-topic :mcp)))
  (check (= "No MCP servers are configured: add one under mcp.servers in config.jsonc" (slash "") (slash "status")) "no home named, whichever runs")
  # The cell runs: a word it does not take is refused for that, a verb for want of a server.
  (each word ["list" "add" "zz"]
    (check (string/has-prefix? (string "/mcp has no choice named “" word "”: ") (or (caught |(slash word)) "")) (string word ": " (caught |(slash word)))))
  (each line ["test" "restart docs"]
    (check (= "no MCP servers are configured: add one under mcp.servers in config.jsonc" (caught |(slash line))) (string line ": " (caught |(slash line))))))

# --------------------------------------------------------------- primer

(deftest "primer: the catalog, and never a server's state"
  (fresh-logs)
  (start (config "probe" (fixture-entry) "off" @{"command" "x" "enabled" false}
                 "dead" @{"command" "/nonexistent/mcp-server-binary" "timeout_ms" 3000}))
  (wait-ready "probe")
  (wait-ready "dead")
  (def text ((m "primer-text")))
  (check (string/has-prefix? "MCP servers configured by the user" text))
  (check (string/find "(mcp/probe/echo :message* :per-page :include-snapshot) - Echo a message back" text))
  (check (string/find "\n  off: disabled" text))
  (check (string/find "\n  dead: no tools listed - (mcp/status)" text))
  (each st [:connecting :error :ready :disconnected]
    ((m "set-state") (server "probe") st)
    ((m "set-state") (server "dead") st)
    ((m "refresh-primer"))
    (check (= text ((m "primer-text"))) (string "the same bytes with both " st)))
  (check (= "mcp/SERVER/TOOL calls a tool of a configured MCP server: dead, off, probe"
            (get (find |(= :mcp ($ 0)) (organism/state :help-topics)) 1)) "the help topics name it")
  (check (string/find "topics" (ev "(help)")))
  (check (string/find ":mcp - mcp/SERVER/TOOL" (ev "(help)")) "the index lists it with the core's")
  (stop))

(deftest "primer: degrades under the budget"
  (fresh-logs)
  (start (config "probe" (fixture-entry "--many" "40")))
  (wait-ready "probe")
  (check (string/find "(mcp/probe/gen-3 :value)" ((m "primer-text"))) "tier 1 lists every tool")
  (def settings (m "settings"))
  (def base (length (m "preamble")))
  (put settings :primer-budget (+ base 1200))
  ((m "refresh-primer"))
  (def text ((m "primer-text")))
  (check (string/find "probe: echo fail late" text) "tier 2 lists names per server")
  (check (string/find `(mcp/tools "probe") lists the arguments` text))
  (check (not (string/find "(mcp/probe/gen-3" text)))
  (put settings :primer-budget (+ base 10))
  ((m "refresh-primer"))
  (check (string/find `probe: 50 tools - (mcp/tools "probe")` ((m "primer-text"))))
  (put settings :primer-budget 12288)
  (stop))

(deftest "primer: each server's instructions"
  (fresh-logs)
  (start (config "probe" (fixture-entry "--instructions" "Call echo before anything else.\n\nNever call die.")
                 "plain" (fixture-entry)))
  (wait-ready "probe")
  (wait-ready "plain")
  (def text ((m "primer-text")))
  (check (string/find "\n\nServer instructions, each server's own word on using its tools:\n  probe:" text))
  (check (string/find "\n  probe:\n    Call echo before anything else.\n\n    Never call die." text))
  (check (not (string/find "\n  plain:" text)))
  (check (string/find `(mcp/instructions "files")` text) "the preamble names the reader")
  ((m "set-state") (server "probe") :error "gone")
  ((m "refresh-primer"))
  (check (= text ((m "primer-text"))) "a server that drops keeps them")
  (def probe "probe:\nCall echo before anything else.\n\nNever call die.")
  (check (= probe ((m "instructions") "probe")))
  (check (= "plain: none given" ((m "instructions") "plain")))
  (check (= (string "plain: none given\n\n" probe) ((m "instructions"))))
  (stop))

(deftest "primer: long instructions are cut, and degrade last"
  (fresh-logs)
  (def long (string/join (seq [i :range [0 600]] (string "rule" i)) " "))
  (start (config "probe" (fixture-entry "--many" "40" "--instructions" long)))
  (wait-ready "probe")
  (def text ((m "primer-text")))
  (check (string/find "(mcp/probe/gen-3 :value)" text))
  (check (string/find "    rule0 rule1 rule2" text))
  (check (not (string/find "rule599" text)))
  (check (string/find (string `    ... (mcp/instructions "probe") reads all ` ((m "commas") (length long)) " characters") text))
  (check (string/find "rule599" ((m "instructions") "probe")))
  (def settings (m "settings"))
  (def snaps [((m "server-snapshot") (server "probe"))])
  (def whole (length ((m "instructions-block") snaps true)))
  (def base (length (m "preamble")))
  (put settings :primer-budget (+ base (length ((m "catalog-tier") snaps 2)) whole))
  ((m "refresh-primer"))
  (check (string/find "probe: echo fail late" ((m "primer-text"))) "the catalog degrades first")
  (check (string/find "    rule0 rule1" ((m "primer-text"))))
  (put settings :primer-budget (+ base 10))
  ((m "refresh-primer"))
  (check (string/find (string "\n  probe: " ((m "commas") (length long)) ` characters - (mcp/instructions "probe")`) ((m "primer-text"))))
  (check (not (string/find "rule0" ((m "primer-text")))))
  (put settings :primer-budget 12288)
  (stop))

# ----------------------------------------------------------- tool cache

(defn keep-catalog [& pairs]
  (start (config ;pairs))
  (each [n _] (partition 2 pairs) (check (= :ready (wait-ready n)) "each server connects the first time"))
  (stop))

(deftest "tool cache: a kept server stands idle until its first call"
  (fresh-logs)
  (keep-catalog "probe" (fixture-entry))
  (check (util/file? ((m "tool-cache-path") "probe")))
  (start (config "probe" (fixture-entry)))
  (def srv (server "probe"))
  (check (= :idle (srv :state)) "the next start stands it idle at once")
  (check (nil? (srv :client)) "with no process")
  (check (= 10 (((m "server-snapshot") srv) :tool-count)))
  (check (get (evolve/env) 'mcp/probe/echo) "its functions are defined")
  (check (string/find "probe idle 10 tools" (slash "")))
  (def answer (tool-fn "probe/echo" :message "x" :per-page 5))
  (check (string/find "echo: x" answer) "the first call connects")
  (check (string/find `"per_page": 5` answer) "against the kept schema")
  (check (= :ready (srv :state)))
  (stop))

(deftest "tool cache: another command line, lazy false or a torn file connects"
  (fresh-logs)
  (keep-catalog "probe" (fixture-entry))
  (start (config "probe" (fixture-entry "--pages")))
  (check (not= :idle (state "probe")) "another args list connects at boot")
  (check (= :ready (wait-ready "probe")))
  (stop)
  (keep-catalog "probe" (fixture-entry))
  (def entry (fixture-entry))
  (put entry "lazy" false)
  (start (config "probe" entry))
  (check (not= :idle (state "probe")) "an entry's lazy: false connects")
  (wait-ready "probe")
  (stop)
  (def section (config "probe" (fixture-entry)))
  (put section "lazy" false)
  (start section)
  (check (not= :idle (state "probe")) "so does the section's")
  (wait-ready "probe")
  (stop)
  (spit ((m "tool-cache-path") "probe") `{"version": 1, "reached`)
  (start (config "probe" (fixture-entry)))
  (check (not= :idle (state "probe")) "a torn catalog is none")
  (wait-ready "probe")
  (check (= 10 (length (first ((m "saved-tools") ((server "probe") :spec))))) "a whole one is kept again")
  (stop))

(deftest "tool cache: instructions are kept, an older version is none, no secret"
  (fresh-logs)
  (keep-catalog "probe" (fixture-entry "--instructions" "Call echo first."))
  (start (config "probe" (fixture-entry "--instructions" "Call echo first.")))
  (check (= :idle (state "probe")))
  (check (string/find "\n  probe:\n    Call echo first." ((m "primer-text"))))
  (check (= "probe:\nCall echo first." ((m "instructions") "probe")))
  (stop)
  (def path ((m "tool-cache-path") "probe"))
  (def object (json/decode (slurp path)))
  (put object "version" 1)
  (put object "instructions" nil)
  (spit path (json/encode object))
  (start (config "probe" (fixture-entry "--instructions" "Call echo first.")))
  (check (not= :idle (state "probe")) "a version 1 catalog is none")
  (wait-ready "probe")
  (check (= "Call echo first." (get ((m "saved-tools") ((server "probe") :spec)) 1)))
  (stop)
  (def entry (fixture-entry))
  (put entry "env" @{"FIXTURE_TOKEN" "s3cret-value"})
  (keep-catalog "probe" entry)
  (check (not (string/find "s3cret-value" (slurp path))) "the kept file never holds an env value"))

# ------------------------------------------------------------ /api/mcp

(deftest "route: /api/mcp lists, tests, adds, restarts, logs and removes"
  (def listed (cells/api "GET" "/api/mcp"))
  (check (= true (listed "enabled")))
  (check (indexed? (listed "servers")))
  (def catalog ((cells/api "GET" "/api/mcp/catalog") "servers"))
  (check (find |(= "playwright" ($ "name")) catalog) "the catalog lists the well-known servers")
  (check (= false ((find |(= "playwright" ($ "name")) catalog) "added")))
  (def probe (cells/api "POST" "/api/mcp" @{"op" "test" "name" "fx" "command" "janet" "args" @[fixture-path]}))
  (check (= true (get-in probe ["test" "ok"])) "an unsaved entry is probed")
  (check (find |(= "echo" ($ "name")) (get-in probe ["test" "tools"])))
  (def added (cells/api "POST" "/api/mcp" @{"op" "add" "name" "fx" "command" "janet" "args" @[fixture-path]}))
  (check (= "fx added; it connects now" (added "text")))
  (check (= "janet" (get-in (config/load) ["mcp" "servers" "fx" "command"])) "written under mcp.servers")
  (wait-until |(= "ready" (get (find |(= "fx" ($ "name")) ((cells/api "GET" "/api/mcp") "servers")) "state")) 10)
  (def server-row (find |(= "fx" ($ "name")) ((cells/api "GET" "/api/mcp") "servers")))
  (check (= "ready" (server-row "state")))
  (check (pos? (server-row "tools")))
  (check (string? (get-in server-row ["tool_list" 0 "about"])))
  (def again (try (cells/api "POST" "/api/mcp" @{"op" "add" "name" "fx" "command" "janet"}) ([e] (string e))))
  (check (string/find "is set already" again))
  (def tested (cells/api "POST" "/api/mcp" @{"op" "test" "name" "fx"}))
  (check (= true (get-in tested ["test" "ok"])))
  (check (string/find "restarting fx" ((cells/api "POST" "/api/mcp" @{"op" "restart" "name" "fx"}) "text")))
  (check (string? (get-in (cells/api "POST" "/api/mcp" @{"op" "log" "name" "fx"}) ["tail" "text"])))
  (def bad (try (cells/api "POST" "/api/mcp" @{"op" "fly" "name" "fx"}) ([e] (string e))))
  (check (string/find "no op" bad))
  (check (= "fx removed" ((cells/api "POST" "/api/mcp" @{"op" "remove" "name" "fx"}) "text")))
  (check (nil? (get-in (config/load) ["mcp" "servers" "fx"])))
  (check (empty? ((cells/api "GET" "/api/mcp") "servers"))))

(finish)
