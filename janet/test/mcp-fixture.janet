# mcp-fixture.janet -- a stdio MCP server for test-cell-mcp.janet.
#
# SPDX-License-Identifier: MIT
#
# A Janet port of fixture-server.py in nodecode-mcp (the cells hub,
# github.com/nodecode-ai/cells, MIT).  Newline-delimited JSON-RPC on stdin and
# stdout; exits on stdin EOF.
#
#   tools: echo (message*, per_page, includeSnapshot), fail (isError),
#          late (ms: reply after a delay), explode (a non-JSON line first),
#          die (exit 3 mid-call), roots (asks roots/list first), ping_me
#          (asks ping first), changed (sends tools/list_changed, then lists
#          echo2), image (every non-text block kind), empty (no content),
#          sign_out (with --sign-in), chatty (with --chatty)
#   flags: --slow-init, --pages, --many N, --stderr-noise, --linger,
#          --sign-in, --chatty, --instructions TEXT

(import ../nodecode/json)

(def args (slice (dyn :args) 1))
(defn flag [name] (truthy? (index-of name args)))
(defn flag-value [name] (when-let [i (index-of name args)] (get args (inc i))))

(def slow-init (flag "--slow-init"))
(def pages (flag "--pages"))
(def many (or (scan-number (or (flag-value "--many") "0")) 0))
(def instructions (flag-value "--instructions"))
(def sign-in (flag "--sign-in"))
(def chatty (flag "--chatty"))

(defn err [& parts] (file/write stderr (string ;parts)) (file/flush stderr))
(when (flag "--stderr-noise") (err "fixture: hello from stderr\n"))

(var changed false)

# Python's json.dumps(x, sort_keys=True): ", " and ": " separators.
(defn pydump [x]
  (cond
    (dictionary? x) (string "{" (string/join (seq [k :in (sort (keys x))] (string (json/encode k) ": " (pydump (x k)))) ", ") "}")
    (indexed? x) (string "[" (string/join (map pydump x) ", ") "]")
    (json/encode x)))

(defn send [obj]
  (file/write stdout (json/encode obj) "\n")
  (file/flush stdout))

(defn read-message []
  (var out nil)
  (var done false)
  (while (not done)
    (def line (file/read stdin :line))
    (cond
      (nil? line) (set done true)
      (empty? (string/trim line)) nil
      (let [[ok v] (try [true (json/decode line true)] ([_] [false nil]))]
        (when ok (set out v) (set done true)))))
  out)

(defn reply [req result] (send @{"jsonrpc" "2.0" "id" (req "id") "result" result}))
(defn reply-error [req code message]
  (send @{"jsonrpc" "2.0" "id" (req "id") "error" @{"code" code "message" message}}))
(defn text [s] @{"type" "text" "text" s})
(defn obj-schema [& props] @{"type" "object" "properties" (table ;props)})

(def tools
  [@{"name" "echo" "description" "Echo a message back, with the arguments as JSON."
     "inputSchema" (json/decode `{"type": "object", "properties": {"message": {"type": "string", "description": "What to echo"}, "per_page": {"type": "integer"}, "includeSnapshot": {"type": "boolean"}}, "required": ["message"]}` false true)}
   @{"name" "fail" "description" "Always answers isError." "inputSchema" (obj-schema)}
   @{"name" "late" "description" "Replies after ms milliseconds." "inputSchema" (obj-schema "ms" @{"type" "integer"})}
   @{"name" "explode" "description" "Writes a non-JSON line before its reply." "inputSchema" (obj-schema)}
   @{"name" "die" "description" "Exits without replying." "inputSchema" (obj-schema)}
   @{"name" "roots" "description" "Asks the client for roots/list first." "inputSchema" (obj-schema)}
   @{"name" "ping_me" "description" "Pings the client first." "inputSchema" (obj-schema)}
   @{"name" "changed" "description" "Announces a catalog change." "inputSchema" (obj-schema)}
   @{"name" "image" "description" "Every non-text content kind." "inputSchema" (obj-schema)}
   @{"name" "empty" "description" "No content, only structuredContent." "inputSchema" (obj-schema)}
   @{"name" "sign_out" "description" "Forgets the sign-in: the next request waits on a browser." "inputSchema" (obj-schema)}
   @{"name" "chatty" "description" "Prints an authorization address on stderr, answers anyway." "inputSchema" (obj-schema)}])

# --sign-in: mcp-remote's way.  The loopback listener takes the browser's
# answer; a request is held until it has come back.
(var signed-in (not sign-in))
(var flow-state nil)
(var flow-port nil)

(defn query-of [path]
  (def q (string/find "?" path))
  (def out @{})
  (when q
    (each part (string/split "&" (string/slice path (inc q)))
      (def eq (string/find "=" part))
      (when eq (put out (string/slice part 0 eq) (string/slice part (inc eq))))))
  out)

(defn callback [conn]
  (defer (:close conn)
    (def buf @"")
    (while (and (not (string/find "\r\n\r\n" buf)) (:read conn 4096 buf)))
    (def line (first (string/split "\r\n" buf)))
    (def path (get (string/split " " line) 1 ""))
    (def q (query-of path))
    (def ok (and (string/has-prefix? "/oauth/callback" path) (q "code") (= (q "state") flow-state)))
    (def body (if ok "Authorization successful" "Authorization failed"))
    (:write conn (string "HTTP/1.1 " (if ok "200 OK" "400 Bad Request") "\r\nContent-Type: text/plain\r\nContent-Length: "
                         (length body) "\r\nConnection: close\r\n\r\n" body))
    (when ok (set signed-in true))))

(when sign-in
  (def server (net/server "127.0.0.1" 0 callback))
  (set flow-port (get (net/localname server) 1)))

(defn quote-url [s]
  (string/join (map |(if (or (<= 97 $ 122) (<= 65 $ 90) (<= 48 $ 57) (index-of $ [45 46 95 126]))
                       (string/from-bytes $) (string/format "%%%02X" $))
                    s)))

(defn authorization-address [port state]
  (def redirect (string "http://localhost:" port "/oauth/callback"))
  (string "https://auth.invalid/authorize?response_type=code&client_id=fixture"
          "&code_challenge=x&code_challenge_method=S256&redirect_uri=" (quote-url redirect)
          "&state=" state "&scope=mcp"))

(defn hold-for-sign-in []
  (unless signed-in
    (set flow-state (string (os/time) (math/floor (* 1000000 (math/random)))))
    (err "[fixture] Connecting to remote server: https://auth.invalid/mcp\n")
    (err "\nPlease authorize this client by visiting:\n" (authorization-address flow-port flow-state) "\n\n")
    (err "[fixture] Authentication required. Waiting for authorization...\n")
    (while (not signed-in) (ev/sleep 0.05))))

(defn catalog []
  (def out (filter |(and (or (not= ($ "name") "sign_out") sign-in) (or (not= ($ "name") "chatty") chatty)) tools))
  (when changed
    (array/push out @{"name" "echo2" "description" "The tool that appeared." "inputSchema" (obj-schema)}))
  (for n 0 many
    (array/push out @{"name" (string "gen_" n) "description" (string "Generated tool number " n)
                      "inputSchema" (obj-schema "value" @{"type" "string"})}))
  out)

(defn handle-call [req]
  (def params (or (req "params") @{}))
  (def name (params "name"))
  (def a (or (params "arguments") @{}))
  (case name
    "echo" (reply req @{"content" @[(text (string "echo: " (let [m (a "message")] (if (nil? m) "None" m))))
                                    (text (pydump a))]})
    "fail" (reply req @{"isError" true "content" @[(text "echo refused: fail requested")]})
    "late" (do (ev/sleep (/ (or (a "ms") 0) 1000)) (reply req @{"content" @[(text "late reply")]}))
    "explode" (do (file/write stdout "this line is not json\n") (file/flush stdout)
                (reply req @{"content" @[(text "exploded and survived")]}))
    "die" (do (err "fixture: dying on request\n") (os/exit 3))
    "roots" (do (send @{"jsonrpc" "2.0" "id" "srv-roots" "method" "roots/list"})
              (def answer (or (read-message) @{}))
              (reply req @{"content" @[(text (string "roots answered: " (get-in answer ["error" "code"])))]}))
    "ping_me" (do (send @{"jsonrpc" "2.0" "id" "srv-ping" "method" "ping"})
                (def answer (or (read-message) @{}))
                (reply req @{"content" @[(text (string "ping answered: " (pydump (answer "result"))))]}))
    "changed" (do (set changed true)
                (send @{"jsonrpc" "2.0" "method" "notifications/tools/list_changed"})
                (reply req @{"content" @[(text "changed")]}))
    "image" (reply req @{"content" @[(text "before")
                                     @{"type" "image" "data" "AAAABBBB" "mimeType" "image/png"}
                                     @{"type" "audio" "data" "CCCC" "mimeType" "audio/wav"}
                                     @{"type" "resource_link" "uri" "file:///tmp/x.txt" "name" "x"}
                                     @{"type" "resource" "resource" @{"uri" "file:///tmp/y.txt" "mimeType" "text/plain" "text" "y body"}}
                                     @{"type" "resource" "resource" @{"uri" "file:///tmp/z.bin" "mimeType" "application/octet-stream" "blob" "ZZZZZZ"}}
                                     @{"type" "mystery"}]})
    "empty" (reply req @{"content" @[] "structuredContent" @{"answer" 42}})
    "sign_out" (do (set signed-in false) (reply req @{"content" @[(text "signed out")]}))
    "chatty" (do (err "fixture: to use the dashboard too, visit " (authorization-address 1 "chatty") "\n")
               (ev/sleep 0.3)
               (reply req @{"content" @[(text "chatty answered")]}))
    (reply-error req -32602 (string "unknown tool '" name "'"))))

(defn handle [req]
  (def method (req "method"))
  (when (not (nil? (req "id")))
    (unless (= method "ping") (hold-for-sign-in))
    (case method
      "initialize"
      (do (when slow-init (ev/sleep 5))
        (def result @{"protocolVersion" (or (get-in req ["params" "protocolVersion"]) "2025-06-18")
                      "capabilities" @{"tools" @{"listChanged" true}}
                      "serverInfo" @{"name" "fixture" "version" "0.0.0"}})
        (when instructions (put result "instructions" instructions))
        (reply req result))
      "tools/list"
      (let [ts (catalog)
            cursor (get-in req ["params" "cursor"])]
        (if pages
          (let [half (max 1 (div (length ts) 2))]
            (if (= cursor "page2")
              (reply req @{"tools" (array/slice ts half)})
              (reply req @{"tools" (array/slice ts 0 half) "nextCursor" "page2"})))
          (reply req @{"tools" ts})))
      "tools/call" (handle-call req)
      "ping" (reply req @{})
      (reply-error req -32601 (string "method not found: " method)))))

(defn main [&]
  (forever
    (def req (read-message))
    (unless req (break))
    (when (dictionary? req) (handle req)))
  (when (flag "--linger")
    (os/sigaction :term (fn [] nil) true)
    (ev/sleep 30))
  (os/exit 0))
