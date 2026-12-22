# test-web.janet -- the web cell served from the built binary: the page and
# nothing beside it, the Board's tasks, the gateway routes the page's
# scripts call, the rows a page subscribes to, `nodecode web`, and (where
# Chromium and Playwright are installed) a real browser sending a prompt to
# the mock provider and seeing the answer.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/config)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/client)
(import /nodecode/websocket)
(import /test/mock)

(def home (scratch-home "web"))
(def m (mock/start))
(def self (bin))
(def store-path (util/path-join home "history.jsonl"))
(def work (util/mkdirp (util/path-join home "work")))
(spit (util/path-join work "notes.txt") "first line\nsecond line\n")
(util/mkdirp (util/path-join work "sub"))
(spit (util/path-join work "sub" "deep.md") "# deep\n")
(mock-config home (m :url) "anthropic")
(def env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""})

(defn nc [& args] (util/run [;self ;args] :env env))

(def serve-proc (os/spawn [;self "serve" "--store" store-path] :pe (merge (os/environ) env {:out :pipe :err :pipe})))
(def port (serving-port store-path))
(def token (util/trim (slurp (util/path-join home "operator-token"))))

(defn http
  "METHOD PATH on the gateway => {:status :headers :body}. BODY a string or
  a JSON value; HEADERS beside the operator's Bearer unless :bare."
  [method path &named body headers bare host]
  (def text (cond (nil? body) nil (bytes? body) body (json/encode body)))
  (def s (net/connect "127.0.0.1" port))
  (def head @"")
  (buffer/push head method " " path " HTTP/1.1\r\nHost: " (or host (string "127.0.0.1:" port)) "\r\nConnection: close\r\n")
  (unless bare (buffer/push head "Authorization: Bearer " token "\r\n"))
  (eachp [k v] (or headers {}) (buffer/push head k ": " v "\r\n"))
  (when text (buffer/push head "Content-Length: " (string (length text)) "\r\n"))
  (buffer/push head "\r\n")
  (when text (buffer/push head text))
  (net/write s head)
  (def buf @"")
  (try (ev/with-deadline 30 (while (net/read s 65536 buf))) ([_] nil))
  (net/close s)
  (def i (or (string/find "\r\n\r\n" buf) (length buf)))
  (def lines (string/split "\r\n" (string/slice buf 0 i)))
  @{:status (scan-number (get (string/split " " (first lines)) 1 "0"))
    :headers (tabseq [l :in (slice lines 1) :let [j (string/find ":" l)] :when j]
               (string/ascii-lower (string/slice l 0 j)) (string/trim (string/slice l (inc j))))
    :body (string/slice buf (min (length buf) (+ i 4)))})

(defn api [method path &opt body]
  (def r (http method path :body body))
  [(r :status) (try (json/decode (r :body)) ([_] (r :body)))])

(defn code-of [v] (get-in v ["error" "code"]))

(deftest "the page waits for the web cell: nodecode web says how to get it"
  (def r (nc "web" "--print"))
  (check (= 1 (r :code)))
  (check (string/find "nodecode add web" (r :err)) (r :err))
  (check (= 404 ((http "GET" "/web/" :bare true) :status)) "no cell, no page"))

(deftest "nodecode add web loads it live"
  (def r (nc "add" "web"))
  (check (zero? (r :code)) (string (r :out) (r :err)))
  (check (wait-until |(= 200 ((http "HEAD" "/web/" :bare true) :status)) 10) "the page answers"))

# ------------------------------------------------------------------ the page

(deftest "the page answers without the operator token, and loads only its own"
  (def r (http "GET" "/web/" :bare true))
  (check (= 200 (r :status)))
  (check (string/find "text/html" (get-in r [:headers "content-type"])))
  (check (string/find "<title>Nodecode</title>" (r :body)) "it is index.html")
  (def csp (get-in r [:headers "content-security-policy"] ""))
  (check (string/find "default-src 'self'" csp) "loads only its own")
  (check (string/find "frame-ancestors 'none'" csp) "never framed")
  (check (= "nosniff" (get-in r [:headers "x-content-type-options"])))
  (check (= "no-referrer" (get-in r [:headers "referrer-policy"])))
  (each [name type] [["app.js" "text/javascript"] ["md.js" "text/javascript"] ["control.js" "text/javascript"]
                     ["theme.js" "text/javascript"] ["i18n.js" "text/javascript"] ["zh.js" "text/javascript"]
                     ["app.css" "text/css"] ["mark.svg" "image/svg+xml"]
                     ["geist.woff2" "font/woff2"] ["martian-mono.woff2" "font/woff2"]]
    (def f (http "GET" (string "/web/" name) :bare true))
    (check (= 200 (f :status)) name)
    (check (string/find type (get-in f [:headers "content-type"] "")) type))
  (def font (http "GET" "/web/geist.woff2" :bare true))
  (check (deep= (slurp (util/path-join home "cells" "web" "page" "geist.woff2")) (buffer (font :body)))
         "a font arrives byte for byte")
  (each outside ["/web/cell.janet" "/web/../cell.janet" "/web/.hidden" "/web/cell.jdn" "/web/page/app.js" "/web/NOTICE"]
    (check (= 404 ((http "GET" outside :bare true) :status)) outside))
  (check (= 404 ((http "POST" "/web/app.js" :bare true :body "x") :status)) "GET and HEAD only")
  (def redirect (http "GET" "/web" :bare true))
  (check (= 302 (redirect :status)) "/web leads on")
  (check (= "/web/" (get-in redirect [:headers "location"]))))

(deftest "another host is refused, page and routes alike"
  (check (= 403 ((http "GET" "/web/" :bare true :host "evil.example:80") :status)))
  (check (= 401 ((http "GET" "/api/web/tasks" :bare true) :status)) "the board takes the operator's token"))

(deftest "the page's own Cells switch cannot take the page away"
  (def [s v] (api "POST" "/api/gateway/cells" {"name" "web" "on" false}))
  (check (= 400 s))
  (check (string/find "it serves this page" (get-in v ["error" "message"] "")) (string/format "%j" v))
  (def [s2 cells] (api "GET" "/api/gateway/cells"))
  (def row (find |(= "web" ($ "name")) (cells "cells")))
  (check (and row (row "on") (row "loaded")) "listed on and loaded")
  (check (string/find "serves this page" (or (row "kept") "")) "and kept on, saying why"))

# ------------------------------------------------------------------ the board

(defn a-task [id text & more]
  (merge @{"id" id "prompt" text "folder" "/tmp/proj" "created_at" "2026-11-03T10:00:00Z"} (table ;more)))

(deftest "the Board keeps its tasks in the home"
  (def [s board] (api "GET" "/api/web/tasks"))
  (check (= 200 s))
  (check (= 0 (board "version")) "no file: an empty board at version 0")
  (check (empty? (board "tasks")))
  (def [s2 kept] (api "PUT" "/api/web/tasks" {"version" 0 "tasks" [(a-task "t1" "Fix the login page" "worktree" true "stray" "not kept")
                                                                    (a-task "t2" "Write the release notes")]}))
  (check (= 200 s2))
  (check (= 1 (kept "version")) "a kept list moves the version on")
  (check (deep= @["t1" "t2"] (map |($ "id") (kept "tasks"))) "in the order sent")
  (check (= true (get-in kept ["tasks" 0 "worktree"])))
  (check (nil? (get-in kept ["tasks" 0 "stray"])) "a field a task does not have is not kept")
  (check (util/file? (util/path-join home "web" "tasks.json")) "the file is in the home")
  (def [_ again] (api "GET" "/api/web/tasks"))
  (check (= 1 (again "version")) "read back as kept")
  (check (= "Fix the login page" (get-in again ["tasks" 0 "prompt"])))
  # A window that read the board at version 0 sends its list after another
  # window kept one: refused, with the board as it now is.
  (def [s3 moved] (api "PUT" "/api/web/tasks" {"version" 0 "tasks" [(a-task "t3" "Other window")]}))
  (check (= 409 s3) "an older version never overwrites")
  (check (= "moved" (code-of moved)))
  (check (= 1 (moved "version")) "the current version rides the refusal")
  (check (= 2 (length (moved "tasks"))) "and the current list, to merge into")
  (check (= 2 (length ((last (api "GET" "/api/web/tasks")) "tasks"))) "the refused list was not kept"))

(deftest "the Board refuses what is not a task"
  (defn refusal [body] (let [[s v] (api "PUT" "/api/web/tasks" body)] [s (code-of v)]))
  (check (deep= [400 "not_json"] (refusal "{not json")))
  (check (deep= [400 "no_version"] (refusal {"tasks" []})))
  (check (deep= [400 "no_tasks"] (refusal {"version" 1})))
  (check (deep= [400 "bad_task"] (refusal {"version" 1 "tasks" [(a-task "t1" "   ")]})) "a task with no prompt")
  (check (deep= [400 "bad_task"] (refusal {"version" 1 "tasks" [(a-task "t1" "a" "folder" 7)]})) "a folder that is not a string")
  (check (deep= [400 "bad_task"] (refusal {"version" 1 "tasks" [(a-task "t1" "a") (a-task "t1" "b")]})) "two tasks of one id")
  (check (deep= [413 "too_many"] (refusal {"version" 1 "tasks" (seq [n :range [0 501]] (a-task (string "t" n) "x"))})))
  (check (deep= [405 "method"] (let [[s v] (api "DELETE" "/api/web/tasks")] [s (code-of v)])))
  (check (= 1 ((last (api "GET" "/api/web/tasks")) "version")) "nothing refused was kept"))

# ------------------------------------------------------------- the routes

(def sid "s-webtest1")

(deftest "a session is minted standing by, then made by its first prompt"
  (def [s v] (api "POST" "/api/gateway/sessions" {"session_id" sid "cwd" work}))
  (check (= 200 s) (string/format "%j" v))
  (check (and (= true (v "standby")) (= work (v "cwd"))))
  (check (= work ((last (api "GET" (string "/api/gateway/sessions/" sid))) "cwd")) "its detail reads standing by")
  (check (= 409 (first (api "POST" "/api/gateway/sessions" {"session_id" sid}))) "an id is minted once")
  (def [s2 v2] (api "POST" "/api/gateway/sessions" {"session_id" "s-other" "cwd" (util/path-join home "nowhere")}))
  (check (and (= 400 s2) (= "no_folder" (code-of v2))))
  (check (string/find "there is no folder at" (get-in v2 ["error" "message"] "")))
  (check (not (find |(= sid ($ "id")) (last (api "GET" "/api/gateway/sessions")))) "no directory lists it yet")
  # A name given now is kept for the first prompt; given empty, none is.
  (def [s3 v3] (api "POST" (string "/api/gateway/sessions/" sid "/title") {"title" "x"}))
  (check (and (= 200 s3) (v3 "pending") (= "x" (v3 "title"))) (string/format "%j" v3))
  (check (= 200 (first (api "POST" (string "/api/gateway/sessions/" sid "/title") {"title" ""}))) "and cleared again"))

(var rows-seen @[])

(deftest "the page's socket: rows of a turn, from the first prompt to the line it rests on"
  (def c (websocket/connect (string "ws://127.0.0.1:" port "/gateway")
                            :headers {"origin" (string "http://127.0.0.1:" port)}))
  (def challenge (json/decode ((websocket/receive c) 1)))
  (websocket/send c (json/encode {"type" "gateway_connect" "challenge_nonce" (challenge "challenge_nonce")
                                  "auth" {"operator_token" token} "requested_scopes" ["sync.read" "sync.write"]}))
  (check (= "gateway_connect_ack" ((json/decode ((websocket/receive c) 1)) "type")))
  (websocket/send c (json/encode {"type" "client_command"
                                  "command" {"type" "set_session_subscriptions" "command_id" "c-sub"
                                             "subscriptions" [{"session_id" sid "rows" true}] "answers" true}}))
  (array/push (m :script) {:text "Hello from the mock." :chunk-delay 0.01})
  (websocket/send c (json/encode {"type" "client_command"
                                  "command" {"type" "start_turn" "command_id" "c-1" "correlation_id" "c-1"
                                             "request" {"session_id" sid "content" [{"type" "text" "text" "say hello"}]
                                                        "generate_response" true}}}))
  (def rows @{})
  (var result nil)
  (var activity false)
  (try
    (ev/with-deadline 20
      (forever
        (def msg (websocket/receive c))
        (when (nil? msg) (break))
        (def p (get (json/decode (msg 1)) "payload"))
        (case (get p "type")
          "gateway_turn_command_result" (set result (p "result"))
          "organism.activity" (unless (empty? (p "sessions")) (set activity true))
          "session_rows" (each r (p "rows")
                           (def prev (rows (r "id")))
                           (put rows (r "id") (merge (or prev @{}) r
                                                     {"text" (string (if (r "append") (get prev "text" "") "") (or (r "text") (r "append") ""))}))))
        (when (find |(= "finish_divider" ($ "kind")) (values rows)) (break))))
    ([_] nil))
  (websocket/close c)
  (set rows-seen (sort-by |($ "id") (values rows)))
  (check (= "accepted" (get result "status")) (string/format "%j" result))
  (check activity "the running session is announced (organism.activity)")
  (check (find |(and (= "user" ($ "role")) (= "say hello" ($ "text"))) rows-seen) "the prompt's row")
  (check (find |(and (= "assistant" ($ "role")) (= "text" ($ "kind")) (= "Hello from the mock." ($ "text"))) rows-seen)
         (string/format "the answer's row: %j" rows-seen))
  (check (find |(and (= "finish_divider" ($ "kind")) (string/find "completed" ($ "text"))) rows-seen) "the line it rests on"))

(deftest "the directory lists the session the prompt made"
  (def [s ls] (api "GET" "/api/gateway/sessions?limit=300"))
  (check (= 200 s))
  (def row (find |(= sid ($ "id")) ls))
  (check row "listed")
  (check (= "say hello" (get row "prompt")) "with its first prompt's line")
  (check (= work (get row "working_directory")))
  (check (= 2 (get row "message_count")))
  (check (= 1 (get row "turn_count")) "one prompt, one turn")
  (check (= 0 (get row "depth"))))

(deftest "naming, the target and its pin"
  (def [s v] (api "POST" (string "/api/gateway/sessions/" sid "/title") {"title" "  Web\ntest  "}))
  (check (and (= 200 s) (= "Web test" (v "title"))) (string/format "%j" v))
  (def [sc cleared] (api "POST" (string "/api/gateway/sessions/" sid "/title") {"title" ""}))
  (check (and (= 200 sc) (= "say hello" (cleared "title"))) (string "a cleared name gives back the first prompt's: " (string/format "%j" cleared)))
  (check (= "say hello" ((last (api "GET" (string "/api/gateway/sessions/" sid))) "title")) "its detail names it as the list does")
  (def cmd (http "GET" (string "/api/gateway/sessions/" sid "/export?format=markdown")))
  (check (string/has-prefix? "# say hello\n" (cmd :body)) "and an export is headed by it")
  (check (string/find "say-hello.md" (get-in cmd [:headers "content-disposition"] "")) "and named by it")
  (api "POST" (string "/api/gateway/sessions/" sid "/title") {"title" "Web test"})
  (def [_ t] (api "GET" (string "/api/gateway/target?session_id=" sid)))
  (check (and (= "mock" (t "provider")) (= "m1" (t "model"))) (string/format "%j" t))
  (check (= :null (get t "pin" :null)) "it follows the default")
  (def [s2 sel] (api "POST" (string "/api/gateway/sessions/" sid "/model") {"provider" "mock" "model" "m2"}))
  (check (and (= 200 s2) (= "m2" (sel "selected_model"))) (string/format "%j" sel))
  (check (= "m2" (get-in (last (api "GET" (string "/api/gateway/target?session_id=" sid))) ["pin" "model"])) "pinned")
  (def [s3 eff] (api "POST" (string "/api/gateway/sessions/" sid "/effort") {"effort" "high"}))
  (check (and (= 200 s3) (= "high" (eff "effort"))) (string/format "%j" eff))
  (check (= 400 (first (api "POST" (string "/api/gateway/sessions/" sid "/effort") {"effort" "extreme"}))))
  (check (= "high" (config/get-in ["general" "default_model" "effort"])) "a rung becomes the default")
  (def [s4 none] (api "POST" (string "/api/gateway/sessions/" sid "/effort") {"effort" :null}))
  (check (= 200 s4) (string/format "%j" none))
  (check (nil? (config/get-in ["general" "default_model" "effort"])) "Default clears the default's effort")
  (check (not= "high" (none "effort")) (string "the session no longer runs at high: " (none "effort")))
  (check (= 400 (first (api "POST" (string "/api/gateway/sessions/" sid "/model") {"provider" "nobody"}))) "an unknown provider")
  (def [_ models] (api "GET" "/api/gateway/models"))
  (check (find |(= "mock" ($ "id")) (models "providers")) "the providers")
  (def [_ model] (api "GET" "/api/gateway/model"))
  (check (= "mock" (model "provider"))))

(deftest "the folder, its files, a file put there"
  (def [s f] (api "GET" (string "/api/gateway/folder?path=" work)))
  (check (and (= 200 s) (= true (f "exists"))))
  (check (= false ((last (api "GET" (string "/api/gateway/folder?path=" work "/notes.txt"))) "exists")) "a file is no folder")
  (def base (string "/api/gateway/sessions/" sid "/files"))
  (def [s2 ls] (api "GET" (string base "?path=")))
  (check (= 200 s2) (string/format "%j" ls))
  (check (= "sub" (get-in ls ["entries" 0 "name"])) "folders first")
  (check (find |(= "notes.txt" ($ "name")) (ls "entries")))
  (def text (http "GET" (string base "?path=notes.txt")))
  (check (and (= 200 (text :status)) (= "first line\nsecond line\n" (text :body))) "a text file as text")
  (check (string/find "attachment" (get-in (http "GET" (string base "?path=notes.txt&download=1")) [:headers "content-disposition"] "")))
  (def [_ found] (api "GET" (string base "?path=&find=1")))
  (check (index-of "sub/deep.md" (found "files")) (string/format "%j" found))
  (check (= "outside_folder" (code-of (last (api "GET" (string base "?path=../history.jsonl"))))))
  (check (= "outside_folder" (code-of (last (api "GET" (string base "?path=/etc/passwd"))))))
  (def up (http "POST" (string base "?path=sub&name=new.txt") :body "uploaded"))
  (check (= 200 (up :status)) (up :body))
  (check (= "uploaded" (string (slurp (util/path-join work "sub" "new.txt")))))
  (check (= 409 ((http "POST" (string base "?path=sub&name=new.txt") :body "again") :status)) "a name there already")
  (check (= 200 ((http "POST" (string base "?path=sub&name=new.txt&replace=1") :body "again") :status)) "unless replaced")
  (check (= 400 ((http "POST" (string base "?path=sub&name=a/b") :body "x") :status)) "a name holds no slash"))

(deftest "slash commands, identity, export, search, history"
  (def [_ slash] (api "GET" "/api/gateway/slash"))
  (check (indexed? (slash "commands")))
  # An unknown name is answered, as upstream's SLASH answers it.
  (def [code unknown] (api "POST" "/api/gateway/slash" {"line" "/no-such-command"}))
  (check (and (= 200 code) (= "Unknown command /no-such-command: /help lists them" (unknown "text"))))
  (check (find |(= "help" ($ "name")) (slash "commands")) "the builtins are listed")
  (def [_ id] (api "GET" "/api/gateway/identity"))
  (check (and (= "nodecode-gateway" (id "service")) (number? (id "pid"))))
  (def ex (http "GET" (string "/api/gateway/sessions/" sid "/export")))
  (check (= 200 (ex :status)))
  (check (= "application/x-ndjson" (get-in ex [:headers "content-type"])))
  (def lines (map json/decode (filter |(not (empty? $)) (string/split "\n" (ex :body)))))
  (check (deep= @[sid] ((first lines) "sessions")) "a header naming the session")
  (check (find |(= "session.created" (get-in $ ["events" "type"])) lines) "and its facts")
  (def md (http "GET" (string "/api/gateway/sessions/" sid "/export?format=markdown")))
  (check (string/has-prefix? "# Web test" (md :body)) (md :body))
  (check (string/find "Hello from the mock." (md :body)))
  (check (string/find "web-test.md" (get-in md [:headers "content-disposition"] "")))
  (def [_ found] (api "POST" "/api/gateway/sessions/search" {"query" "hello"}))
  (check (find |(= sid ($ "session_id")) (found "rows")) "search finds the conversation")
  (def [_ cps] (api "GET" (string "/api/gateway/sessions/" sid "/checkpoints?limit=64")))
  (check (= sid (cps "session_id")))
  (check (= "not_kept" (code-of (last (api "GET" (string "/api/gateway/sessions/" sid "/request"))))) "no request bodies kept")
  (check (= 404 (first (api "GET" "/api/gateway/sessions/s-nothing/title"))))
  (check (= "nothing_to_evict" (code-of (last (api "POST" (string "/api/gateway/sessions/" sid "/evict") {}))))
         "one turn: the newest stays")
  (def [s logs] (api "GET" "/api/gateway/logs?lines=5"))
  (check (or (= 200 s) (= "no_log" (code-of logs))) "the log, or why there is none"))

(deftest "a picture sent with a prompt is served back"
  (def png (slurp (util/path-join (os/cwd) "test" "fixtures" "clear.gif")))
  (def c (client/connect port :token token))
  ((c :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid "live_only" true}]}})
  (array/push (m :script) {:text "a picture"})
  (client/command c {"type" "start_turn" "session_id" sid
                     "request" {"content" [{"type" "text" "text" "look"}
                                           {"type" "image" "source" {"type" "base64" "media_type" "image/gif" "data" (util/base64-encode png)}}]}})
  (ev/sleep 1)
  ((c :close))
  (def ex (http "GET" (string "/api/gateway/sessions/" sid "/export")))
  (def ev (find |(and (= "turn.input_committed" (get-in $ ["events" "type"])) (= "look" (get-in $ ["events" "payload" "message"])))
                (map json/decode (filter |(not (empty? $)) (string/split "\n" (ex :body))))))
  (check ev "the prompt with the picture landed")
  (def key (string (get-in ev ["events" "seq"]) "-1"))
  (def img (http "GET" (string "/api/gateway/sessions/" sid "/images/" key)))
  (check (= 200 (img :status)))
  (check (= "image/gif" (get-in img [:headers "content-type"])))
  (check (deep= (buffer png) (buffer (img :body))) "byte for byte")
  (check (= "no_image" (code-of (json/decode ((http "GET" (string "/api/gateway/sessions/" sid "/images/1-9")) :body))))))

(deftest "a fork is minted from a turn, and deleting the parent takes it too"
  (def [_ cps] (api "GET" (string "/api/gateway/sessions/" sid "/checkpoints")))
  (def turn-id (get-in cps ["checkpoints" 0 "turn_id"]))
  (def [s v] (api "POST" "/api/gateway/sessions" {"session_id" "s-webfork" "parent" sid "anchor_turn_id" turn-id}))
  (check (and (= 200 s) (= work (v "cwd"))) "a fork works where its parent does")
  (check (= "invalid_anchor" (code-of (last (api "POST" "/api/gateway/sessions" {"session_id" "s-bad" "parent" sid "anchor_turn_id" "t-none"})))))
  (array/push (m :script) {:text "forked"})
  (def c (client/connect port :token token))
  ((c :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" "s-webfork" "live_only" true}]}})
  (client/command c {"type" "start_turn" "session_id" "s-webfork" "request" {"prompt" "go on"}})
  (wait-until |(find |(= "s-webfork" ($ "id")) (last (api "GET" "/api/gateway/sessions"))) 10)
  (ev/sleep 0.5)
  ((c :close))
  (def ls (last (api "GET" "/api/gateway/sessions")))
  (def child (find |(= "s-webfork" ($ "id")) ls))
  (check (and child (= 1 (child "depth")) (= "inherited" (child "relation")) (= sid (child "parent_id")))
         (string/format "the fork is drawn under its parent: %j" child))
  (def [s2 plan] (api "DELETE" (string "/api/gateway/sessions/" sid "?dry_run=1")))
  (check (and (= 200 s2) (deep= @[sid "s-webfork"] (plan "sessions"))) (string/format "%j" plan))
  (check (find |(= sid ($ "id")) (last (api "GET" "/api/gateway/sessions"))) "a dry run deletes nothing")
  (def [s3 _] (api "DELETE" (string "/api/gateway/sessions/" sid)))
  (check (= 200 s3))
  (check (not (find |(index-of ($ "id") [sid "s-webfork"]) (last (api "GET" "/api/gateway/sessions")))) "both gone")
  (check (= 404 (first (api "GET" (string "/api/gateway/sessions/" sid))))))

(deftest "nodecode web prints the page's link with the operator token"
  (def r (nc "web" "--print"))
  (check (zero? (r :code)) (r :err))
  (check (= (string "http://127.0.0.1:" port "/web/#t=" token) (util/trim (r :out))))
  (unless (or (not-on-windows "the no-display answer"
                              "Windows has no DISPLAY: `web` hands the page to the default browser there")
              (when (= :macos (os/which))
                (eprint "  (not checked on macOS) the no-display answer -- a Mac's open(1) needs no display")
                true))
    (def r2 (util/run [;self "web"] :env (merge env {"DISPLAY" "" "WAYLAND_DISPLAY" ""})))
    (check (string/find "no display here" (r2 :out)) (r2 :out))
    (check (string/find "keep it to yourself" (r2 :out))))
  (check (= 2 ((nc "web" "--bogus") :code))))

# ------------------------------------------------------------ a real browser

(def chromium (find |(and $ (util/file? $)) ["/opt/pw-browsers/chromium" (os/getenv "NODECODE_TEST_CHROMIUM")]))
(def node (or (util/which "node") (find util/file? ["/opt/node22/bin/node"])))

(defn playwright-usable? []
  # A Windows test runs a Windows node.exe: under wine the Linux one would
  # run, and take the Windows paths it is given for relative ones.
  (and node (or (not util/windows?) (string/has-suffix? ".exe" (string/ascii-lower node)))
       (zero? ((util/run [node "-e" "require('playwright')"] :env {"NODE_PATH" (or (os/getenv "NODE_PATH") "/opt/node-tools/node_modules")
                                                                   "PATH" (os/getenv "PATH")}) :code))
       (some |(string/has-prefix? "chromium" $) (util/list-dir "/opt/pw-browsers"))))

(deftest "a browser loads the page, sends a prompt and sees the answer"
  (if (not (playwright-usable?))
    (eprint "    (skipped: no Chromium or Playwright here" (if util/windows? ", nor a Windows node.exe" "") ")")
    (do
      (array/push (m :script) {:text "The browser got its answer." :chunk-delay 0.01})
      (def r (util/run [node (util/path-join (os/cwd) "test" "web-smoke.mjs")
                        (string "http://127.0.0.1:" port "/web/#t=" token) work]
                       :env (merge (os/environ) {"NODE_PATH" (or (os/getenv "NODE_PATH") "/opt/node-tools/node_modules")
                                                 "PLAYWRIGHT_BROWSERS_PATH" "/opt/pw-browsers"})))
      (check (zero? (r :code)) (string (r :out) (r :err)))
      (check (string/find "The browser got its answer." (r :out)) (r :out)))))

(deftest "a shell can turn the page off, and on again"
  (def c (client/connect port :token token))
  (defn asked [method path &opt body]
    (client/admin-value (client/command c {"type" "admin" "op" "api" "args" [method path body]})))
  (defn row [v] (find |(= "web" ($ "name")) (v "cells")))
  (check (nil? ((row (asked "GET" "/api/gateway/cells")) "kept")) "nothing keeps it on there")
  (def off (asked "POST" "/api/gateway/cells" {"name" "web" "on" false}))
  (check (= "web is off" (off "text")) (string (off "text")))
  (check (= 404 ((http "GET" "/web/" :bare true) :status)) "the page is gone")
  (asked "POST" "/api/gateway/cells" {"name" "web" "on" true})
  (check (= 200 ((http "GET" "/web/" :bare true) :status)) "and back")
  ((c :close)))

(deftest "nodecode web while the gateway answers nothing: it says so, and never to restart it"
  (unless (not-on-windows "a stopped process" "Windows has no SIGSTOP")
    (os/proc-kill serve-proc false :stop)
    (def r (defer (os/proc-kill serve-proc false :cont) (nc "web" "--print")))
    (check (= 1 (r :code)))
    (check (string/find "does not answer yet" (r :err)) (r :err))
    (check (not (string/find "restart it" (r :err))) (r :err))))

(try (client/command (client/connect port :token token) {"type" "shutdown"}) ([_] nil))
(os/proc-wait serve-proc)
((m :close))
(finish)
