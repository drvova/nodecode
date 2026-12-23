# test-cli.janet -- the built program end to end: `serve` owning a store,
# the gateway's handshake, scopes and guest isolation over JSON lines and
# WebSocket, turns through the gateway, persistence across a restart, crash
# recovery from a torn store, `rpc`, `mcp`, the CLI's refusals, its help
# (the whole, a verb's, an option's, profile's and gateway's own), the
# launch's options (--provider, --model, --effort, @FILE, --prompt-file,
# text piped in) and `add --wait', and what the executable links against.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/client)
(import /nodecode/websocket)
(import /nodecode/launch-args)
(import /nodecode/image/fit)
(import /test/mock)

(def home (scratch-home "cli"))
(def m (mock/start))
(def self (bin))
(def store-path (util/path-join home "history.jsonl"))
(mock-config home (m :url) "anthropic" {"gateway" {"guest_tokens" ["guest-secret"]}})
(def env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""})

(defn nc [& args] (util/run [;self ;args] :env env))
(defn nc-in [input & args] (util/run [;self ;args] :env env :input input))

(var serve-proc nil)
(defn start-serve []
  (set serve-proc (os/spawn [;self "serve" "--store" store-path] :pe
                            (merge (os/environ) env {:out :pipe :err :pipe})))
  (serving-port store-path))

(defn connect [port &opt token scopes]
  (client/connect port :token (or token (util/trim (slurp (util/path-join home "operator-token")))) :scopes scopes))

(defn wait-frame
  "Read frames from CONN until one satisfies PRED; returns it (nil at a timeout)."
  [conn pred &opt seconds]
  (try
    (ev/with-deadline (or seconds 20)
      (var hit nil)
      (while (nil? hit)
        (def f ((conn :recv)))
        (when (nil? f) (break))
        (when (pred f) (set hit f)))
      hit)
    ([_] nil)))

(defn ptype
  "A frame's type: the store event's type for a durable fact."
  [f]
  (if (= "session_stream_event" (get-in f ["payload" "type"]))
    (get-in f ["payload" "frame" "event" "type"])
    (get-in f ["payload" "type"])))

(var port nil)
(var sid nil)

(deftest "serve owns the store and publishes its port"
  (set port (start-serve))
  (check port "an owner file names the port")
  (def again (nc "serve" "--store" store-path))
  (check (zero? (again :code)) "a second serve exits 0")
  (check (string/find "ready" (string (again :out) (again :err))) "and says the store is served"))

(deftest "the handshake refuses a wrong token"
  (check (string/find "bad operator token" (try (connect port "nope") ([e] e)))))

(deftest "the token file is private"
  (check-mode (util/path-join home "operator-token") 8r600 "the operator token is 0600"))

(deftest "a turn through the gateway streams frames to its end"
  (def conn (connect port))
  (def r (client/command conn {"type" "create_session" "request" {"cwd" home}}))
  (set sid (get-in r ["response" "session_id"]))
  (check sid)
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(defn persisted [x] (string \"kept \" x))\n(persisted 1)"}}]})
  (array/push (m :script) {:text "defined it" :chunk-delay 0.01})
  (def st (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" "define persisted"}}))
  (check (= "accepted" (st "status")) (string/format "%j" st))
  (def deltas @[])
  (def end (wait-frame conn (fn [f]
                              (when (= "item_delta" (ptype f)) (array/push deltas f))
                              (= "turn.completed" (ptype f)))))
  (check end "turn.completed arrives")
  (check (and (end "sequence") (end "cursor") (= sid (end "session_id"))) "frames carry sequence, cursor and session")
  (check (true? (end "durable")) "store facts are durable")
  (check (not (empty? deltas)) "live deltas streamed")
  (check (not ((first deltas) "durable")) "live deltas are not durable")
  (check (util/file? (util/path-join home "cells" (util/trim ((util/run ["sh" "-c" "ls cells | grep -v '^\\.' | head -1"] :cwd home) :out)) "persisted.janet"))
         "the definition was kept to the layer")
  ((conn :close)))

(deftest "a read-only connection may not start turns"
  (def conn (connect port nil ["sync.read"]))
  (def r (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" "x"}}))
  (check (and (= "rejected" (r "status")) (= "scope" (r "code"))))
  (def s (client/command conn {"type" "get_state" "session_id" sid}))
  (check (= "accepted" (s "status")) "but may read")
  ((conn :close)))

(deftest "a guest connection evaluates in an isolated worker"
  (def conn (connect port "guest-secret"))
  (check (get-in conn [:ack "untrusted"]) "the ack marks it untrusted")
  (def adm (client/command conn {"type" "admin" "op" "cells" "args" []}))
  (check (= "rejected" (adm "status")) "no administration")
  (def gs (get-in (client/command conn {"type" "create_session" "request" {"cwd" home}}) ["response" "session_id"]))
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" gs}]}})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(slurp \"operator-token\")"}}]})
  (array/push (m :script) {:text "could not"})
  (client/command conn {"type" "start_turn" "session_id" gs "request" {"prompt" "read the token"}})
  (def res (wait-frame conn |(= "turn.tool_result" (ptype $))))
  (def text (get-in res ["payload" "payload" "text"] (get-in res ["payload" "text"] "")))
  (check (string/find "isolated" (string/format "%j" res)) "the eval ran isolated")
  (check (not (string/find (util/trim (slurp (util/path-join home "operator-token"))) (string/format "%j" res))) "the token did not leak")
  (wait-frame conn |(= "turn.completed" (ptype $)))
  (def other (client/command conn {"type" "start_turn" "session_id" sid "request" {"prompt" "run as the operator"}}))
  (check (= "rejected" (other "status")) "a guest may not drive the operator's session")
  (def gst (client/command conn {"type" "get_state" "session_id" sid}))
  (check (= "rejected" (gst "status")) "nor read its state")
  (def ls (get-in (client/command conn {"type" "list_sessions"}) ["response" "sessions"]))
  (check (and (= 1 (length ls)) (= gs ((first ls) "session_id"))) "it lists only its own sessions")
  ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (def err (wait-frame conn |(= "sync_protocol_error" (ptype $)) 5))
  (check err "subscribing to the operator's session is refused")
  ((conn :close)))

(deftest "a WebSocket client is upgraded and challenged"
  (def s (net/connect "127.0.0.1" port))
  (net/write s (string "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                       "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"))
  (def buf @"")
  (ev/with-deadline 5 (while (not (string/find "challenge_nonce" buf)) (net/read s 4096 buf)))
  (check (string/find "101 Switching Protocols" buf))
  (check (string/find "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" buf) "the RFC 6455 accept key")
  (check (string/find "gateway_connect_challenge" buf) "a text frame with the challenge")
  (net/close s))

(deftest "the WebSocket client speaks to the gateway: masked frames, the handshake, a ping"
  (def pongs @[])
  (def c (websocket/connect (string "ws://127.0.0.1:" port "/") :on-pong |(array/push pongs (string $))))
  (def challenge (json/decode ((websocket/receive c) 1)))
  (check (= "gateway_connect_challenge" (challenge "type")))
  (websocket/ping c "hello")
  (websocket/send c (json/encode {"type" "gateway_connect" "challenge_nonce" (challenge "challenge_nonce")
                                  "client" {"id" "ws-test" "version" "1" "mode" "cli"}
                                  "auth" {"operator_token" (util/trim (slurp (util/path-join home "operator-token")))}
                                  "requested_scopes" ["sync.read"]}))
  (def ack (json/decode ((websocket/receive c) 1)))
  (check (= "gateway_connect_ack" (ack "type")) "the gateway reads a masked client frame")
  (check (wait-until |(deep= @["hello"] pongs) 5) "and answers a ping with its payload")
  (websocket/close c))

(defn- raw-http [text]
  (def s (net/connect "127.0.0.1" port))
  (net/write s text)
  (def buf @"")
  (try (ev/with-deadline 5 (while (net/read s 4096 buf))) ([_] nil))
  (net/close s)
  (string buf))

(deftest "a plain HTTP GET: /healthz says who serves, an unknown route is a 404"
  (def ok (raw-http "GET /healthz HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"))
  (check (string/has-prefix? "HTTP/1.1 200" ok) ok)
  (check (string/find "\"component\":\"gateway\"" ok))
  (check (string/has-prefix? "HTTP/1.1 404" (raw-http "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n")))
  (check (string/find "operator_auth_failed"
                      (raw-http "GET /api/gateway/sessions HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"))
         "a route takes the operator's Bearer"))

(deftest "a request naming another host is refused (DNS rebinding)"
  (check (string/find "host_refused" (raw-http "GET /healthz HTTP/1.1\r\nHost: evil.example\r\nConnection: close\r\n\r\n")))
  (check (string/find "origin_refused"
                      (raw-http (string "GET / HTTP/1.1\r\nHost: 127.0.0.1:" port "\r\nOrigin: http://evil.example\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                                        "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n")))))

(defn rpc-session
  "Run `nodecode rpc ARGS`, send LINES, read frames until DONE? holds, close stdin."
  [args lines done?]
  (def p (os/spawn [;self "rpc" ;args] :pe (merge (os/environ) env {:in :pipe :out :pipe :err :pipe})))
  (each l lines (ev/write (p :in) (string (json/encode l) "\n")))
  (def frames @[])
  (def buf @"")
  (try
    (ev/with-deadline 20
      (var going true)
      (while going
        (if-let [i (string/find "\n" buf)]
          (let [line (string (buffer/slice buf 0 i))
                rest (buffer/slice buf (inc i))]
            (buffer/clear buf) (buffer/push buf rest)
            (def f (try (json/decode line) ([_] nil)))
            (when f (array/push frames f) (when (done? f) (set going false))))
          (unless (ev/read (p :out) 65536 buf) (set going false)))))
    ([e] (eprint "    rpc: " e)))
  (ev/close (p :in))
  (def code (os/proc-wait p))
  (os/proc-close p)
  [code frames])

(deftest "rpc drives the running organism and resumes from a cursor"
  (array/push (m :script) {:text "rpc answer"})
  (def [code frames] (rpc-session [sid] [{"type" "start_turn" "request" {"prompt" "via rpc"}}]
                                  |(= "turn.completed" (ptype $))))
  (check (zero? code) "rpc exits 0 when stdin closes")
  (check (find |(= "gateway_turn_command_result" (ptype $)) frames) "the command's result")
  (check (find |(= "turn.completed" (ptype $)) frames) "the turn's frames")
  (def c (get (find |(= "turn.completed" (ptype $)) frames) "cursor"))
  (def [_ f2] (rpc-session [sid "--cursor" (string c)] [] |(= "session_stream_resumed" (ptype $))))
  (check (= c (get-in (first f2) ["payload" "resumed_after"])) "a cursor resumes the stream"))

(deftest "mcp answers evaluate-in-nodecode with the organism's final message"
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(persisted 2)"}}]})
  (array/push (m :script) {:fn (fn [req] {:text (if (string/find "kept 2" (req :body)) "mcp saw kept 2" "missing")})})
  (def input (string/join (map json/encode
                               [{"jsonrpc" "2.0" "id" 1 "method" "initialize" "params" {}}
                                {"jsonrpc" "2.0" "id" 2 "method" "tools/list"}
                                {"jsonrpc" "2.0" "id" 3 "method" "tools/call" "params" {"name" "evaluate-in-nodecode" "arguments" {"prompt" "use persisted"}}}])
                          "\n"))
  (def r (nc-in (string input "\n") "mcp"))
  (check (zero? (r :code)) (r :err))
  (check (string/find "evaluate-in-nodecode" (r :out)))
  (check (string/find "mcp saw kept 2" (r :out)) "the call ran a turn on the live organism"))

(deftest "the organism stops and a restart restores the layer"
  (def conn (connect port))
  (client/command conn {"type" "shutdown"})
  ((conn :close))
  (check (wait-until |(not (store/owned-elsewhere? store-path)) 10) "the lock is released")
  (os/proc-wait serve-proc)
  (set port (start-serve))
  (def conn2 (connect port))
  (def s2 (get-in (client/command conn2 {"type" "create_session" "request" {"cwd" home}}) ["response" "session_id"]))
  ((conn2 :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" s2}]}})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(persisted 3)"}}]})
  (array/push (m :script) {:text "ok"})
  (client/command conn2 {"type" "start_turn" "session_id" s2 "request" {"prompt" "use it"}})
  (def res (wait-frame conn2 |(= "turn.tool_result" (ptype $))))
  (check (string/find "kept 3" (string/format "%j" res)) "the definition came back with the restart")
  (def sessions (client/command conn2 {"type" "list_sessions"}))
  (check (find |(= sid ($ "session_id")) (get-in sessions ["response" "sessions"])) "earlier sessions are listed")
  ((conn2 :close)))

(deftest "a killed organism's torn store is repaired at the next start"
  (os/proc-kill serve-proc true)
  (check (wait-until |(not (store/owned-elsewhere? store-path)) 10) "the OS releases the lock of a dead owner")
  (def size (os/stat store-path :size))
  (def f (file/open store-path :ab))
  (file/write f "{\"seq\": 99999, \"type\": \"half")
  (file/close f)
  (set port (start-serve))
  (check port "it starts")
  (def conn (connect port))
  (def st (client/command conn {"type" "get_state" "session_id" sid}))
  (check (= "accepted" (st "status")) "the old session reads back")
  (check (not (string/find "half" (slurp store-path))) "the torn tail is gone")
  (client/command conn {"type" "shutdown"})
  ((conn :close))
  (os/proc-wait serve-proc))

(deftest "an organism starts whatever valid but odd line its bookkeeping files end on"
  (each [suffix odd] [[".usage.jsonl" `{"t":"rollup"}`] [".state.json" "[1]"] ["" `{"seq":99999,"type":"turn.started","payload":5}`]]
    (def path (string store-path suffix))
    (spit path (string (if (= suffix ".state.json") "" (or (util/slurp-or path) "")) odd "\n")))
  (def generations (util/path-join home "generations.jsonl"))
  (spit generations (string (or (util/slurp-or generations) "") "{}\n5\n"))
  (set port (start-serve))
  (check port "it starts")
  (def conn (connect port))
  (check (= "accepted" ((client/command conn {"type" "get_state" "session_id" sid}) "status")) "the old session reads back")
  (client/command conn {"type" "shutdown"})
  ((conn :close))
  (os/proc-wait serve-proc))

(deftest "the CLI refuses with guidance"
  (def r (nc "servve"))
  (check (= 2 (r :code)))
  (check (string/find "Did you mean \"serve\"" (r :err)))
  (def v (nc "--version"))
  (check (= (string "nodecode " (built-version)) (string/trim (v :out))))
  # A Windows process with a console (a CI runner's, hidden) has a
  # terminal, as one with a controlling tty has: setup would take it.
  (unless (console-attached "setup with no terminal")
    (do
      (def l (nc "setup"))
      (check (= 2 (l :code)) "setup with no terminal fails as a bad invocation")
      (check (string/find "nodecode setup needs a terminal (no controlling tty); run it in one." (l :err)) "and says why")))
  (def g (nc "generations"))
  (check (zero? (g :code)))
  (check (string/find "boot" (g :out)) "generations are listed"))

(deftest "help: the whole, a command's, an option's, and the verbs' own"
  (def all (nc "--help"))
  (check (zero? (all :code)))
  (check (string/has-prefix? "usage: nodecode [-p NAME] [COMMAND] [OPTIONS] [@FILE...] [-- PROMPT]" (all :out)))
  (check (string/find "  --model M               open the shell's fresh session on model M: [PROVIDER/]MODEL[:EFFORT]" (all :out)))
  (check (string/find "  add nc://NAME           install a cell from the hub" (all :out)))
  (check (not (string/find "secrets" (all :out))) "a withheld verb is not listed")
  (check (string/find "Run \"nodecode help COMMAND\" to read one command." (all :out)))
  (def add (nc "help" "add"))
  (check (string/has-prefix? "usage: nodecode add nc://NAME [--yes] [--wait SECONDS]\n\nInstall a cell" (add :out)) (add :out))
  (check (= (add :out) ((nc "add" "--help") :out)) "VERB --help is help VERB")
  (check (= (add :out) ((nc "--help" "add") :out)) "and --help ahead of it too")
  (check (string/find "--wait is how long add waits, 600 s" (add :out)))
  (def serve (nc "help" "serve"))
  (check (string/has-prefix? "usage: nodecode serve [--store PATH]\n\nRun this home's organism headless" (serve :out)) (serve :out))
  (def model (nc "help" "--model"))
  (check (string/has-prefix? "usage: nodecode --model M\n\nOpen the shell's fresh session on model M: [PROVIDER/]MODEL[:EFFORT].\n" (model :out)))
  (def nope (nc "help" "nope"))
  (check (= 2 (nope :code)))
  (check (string/has-prefix? "nodecode: no command \"nope\".\nRun \"nodecode --help\"" (nope :err)) (nope :err))
  (def p (nc "profile" "--help"))
  (check (string/find "usage: nodecode profile [VERB] [ARGUMENTS]" (p :out)))
  (check (string/find "  use NAME                boot NAME when a launch names no profile" (p :out)))
  (check (string/find "usage: nodecode profile use NAME" ((nc "help" "profile" "use") :out)))
  (def pl (nc "profile" "lst"))
  (check (= 2 (pl :code)))
  (check (= "nodecode: no profile verb \"lst\". Did you mean \"list\"? Run \"nodecode profile help\" to see the verbs.\n" (pl :err)) (pl :err))
  (check (= "nodecode: use needs a NAME. Run \"nodecode profile help use\" to see its usage.\n" ((nc "profile" "use") :err)))
  (def g (nc "gateway" "--help"))
  (check (string/find "usage: nodecode gateway [VERB]" (g :out)))
  (check (string/find "  logs [--follow]         its recent log" (g :out)))
  (check (string/has-prefix? "usage: nodecode gateway setup [CHANNEL]" ((nc "gateway" "setup" "--help") :out)))
  (def gf (nc "gateway" "foo"))
  (check (= 2 (gf :code)))
  (check (= "nodecode: no gateway verb \"foo\". Run \"nodecode gateway help\" to see the verbs.\n" (gf :err)) (gf :err))
  (check (= "nodecode: status does not take \"x\". Run \"nodecode gateway help status\" to see its usage.\n"
            ((nc "gateway" "status" "x") :err))))

(deftest "a mistyped option names the nearest one; the launch's options refuse as upstream's"
  (def r (nc "--modle"))
  (check (= 2 (r :code)))
  (check (= "nodecode: no option \"--modle\". Did you mean \"--model\"?\nRun \"nodecode --help\" to see every command.\n" (r :err)) (r :err))
  (check (string/find "no option \"--stor\". Did you mean \"--store\"?" ((nc "--stor" "x") :err)))
  (defn said [& args] (def x (nc ;args)) (check (= 2 (x :code)) (string/join args " ")) (x :err))
  (check (string/find "-- needs the PROMPT after it" (said "--")))
  (check (string/find "--model needs a MODEL\n" (said "--model")))
  (check (string/find "--model needs a MODEL, not \"-x\"" (said "--model" "-x")))
  (check (string/find "--model names a second model, b; a session runs on one" (said "--model" "a" "--model" "b")))
  (check (string/find "a first prompt is the shell's: nodecode [-p NAME] [--provider P] [--model M] [--effort E] [@FILE...] -- PROMPT"
                      (said "serve" "--" "hi")))
  (check (string/find "--effort is the shell's" (said "--effort" "high" "sessions")))
  (check (string/find "resume keeps the model the session began on" (said "--effort" "high" "resume")))
  (check (string/find "a launch opens one session" (said "-c" "resume")))
  (check (string/find "a launch sends one first prompt: -- PROMPT or --prompt-file FILE" (said "--prompt-file" "x" "--" "y")))
  (check (string/find "@ needs a FILE right after it" (said "@")))
  (check (string/find "@/nonexistent-wp1: there is no file /nonexistent-wp1" (said "@/nonexistent-wp1")))
  (check (string/find (string "@" home " is a folder; name a file in it") (said (string "@" home))))
  (def empty (util/path-join home "empty-prompt.txt"))
  (spit empty "\n\n")
  (check (string/find "holds no prompt" (said "--prompt-file" empty)))
  (check (= "nodecode: add takes one cell: nodecode add nc://NAME [--yes] [--wait SECONDS]\n" ((nc "add") :err)))
  (check (= "nodecode: --wait takes the seconds add waits, a whole number above 0\n" ((nc "add" "web" "--wait" "0") :err)))
  (check (= 2 ((nc "add" "web" "--wait" "x") :code))))

(deftest "launch-args: @FILE blocks, images, --prompt-file, the spec, piped stdin"
  (def note (util/path-join home "note.txt"))
  (spit note "\xEF\xBB\xBFa note\n\n")
  (def png (util/path-join home "dot.png"))
  (spit png (fit/pixels-png (fit/pixels 2 2 3)))
  (spit (util/path-join home "zero.txt") "")
  (def [text images] (launch-args/launch-files [note png (util/path-join home "zero.txt")] "go"))
  (check (= text (string "<file name=\"" note "\">\na note\n</file>\n<file name=\"" png "\">[Image #1]</file>")) text)
  (check (= "image/png" (get-in images [0 0])) "the image rides beside its block")
  (check (= (string text "\n\ngo") (launch-args/prompt-text text "go")) "parts join with a blank line")
  (def bin-file (util/path-join home "has-nul.bin"))  # not nul.bin: Windows reads NUL.* as its null device
  (spit bin-file "a\0b")
  (check (= "@x is neither UTF-8 text nor an image (png, jpeg, gif, webp)"
            (try (launch-args/launch-files [bin-file]) ([e] (string/replace bin-file "x" (launch-args/usage-refusal e))))))
  (def big (string/repeat "x" 100001))
  (check (string/find "the first prompt comes to 100,001 characters (the prompt 100,001); a turn takes at most 100,000"
                      (try (launch-args/launch-files [] big) ([e] (launch-args/usage-refusal e)))))
  (spit (util/path-join home "pf.txt") "do the thing\n\n")
  (check (= "do the thing" (launch-args/prompt-file (util/path-join home "pf.txt"))) "its trailing newlines go")
  (check (deep= @{"provider" "mock" "model" "m2" "effort" "high"} (launch-args/target-from-spec @{"model" "mock/m2:high"})))
  (check (deep= @{"model" "deepseek/r1:free"} (launch-args/target-from-spec @{"model" "deepseek/r1:free"}))
         "a prefix that names no provider of this home stays, and :free is no rung")
  (check (deep= @{"model" "m3:high" "effort" "low"} (launch-args/target-from-spec @{"model" "m3:high" "effort" "low"}))
         "an effort said outright keeps the suffix the id's")
  (check (string/find "provider other was named without a model, and the default model mock/m1 is another provider's"
                      (launch-args/unnamed-model-refusal @{"provider" "other"})))
  (check (nil? (launch-args/unnamed-model-refusal @{"provider" "mock"})) "the default's own provider runs its model")
  # Text piped into the launch leads its first prompt.
  (def script ``(import /nodecode/launch-args) (prin (launch-args/piped "review this"))``)
  (def r (util/run ["janet" "-e" script] :input "diff --git a b\n"))
  (check (= "diff --git a b\n\nreview this" (r :out)) (string (r :out) (r :err)))
  (def blank (util/run ["janet" "-e" script] :input "  \n"))
  (check (= "review this" (blank :out)) "only blanks piped: the prompt alone")
  (def bad (util/run ["janet" "-e" ``(import /nodecode/launch-args) (prin (try (launch-args/piped nil) ([e] (launch-args/usage-refusal e))))``]
                     :input "a\0b"))
  (check (= "stdin is not UTF-8 text; @FILE attaches an image" (bad :out)) (bad :out)))

(deftest "the line shell's launch: the target pinned, @FILE text and images in the first prompt"
  # With a console the shell reads its lines there, the pipe leading only
  # the first prompt: the line shell over a pipe is the one with none.
  (unless (console-attached "the line shell over a pipe")
  (def lm (mock/start @[{:text "first answer"}]))
  (def lhome (util/path-join home "launch"))
  (util/mkdirp lhome)
  (mock-config lhome (lm :url))
  (def lenv (merge (os/environ) {"NODECODE_HOME" lhome "NODECODE_MODELS_CATALOG_URL" "" "NODECODE_LINE_SHELL" "1"}))
  (spit (util/path-join lhome "note.txt") "a note\n")
  (spit (util/path-join lhome "dot.png") (fit/pixels-png (fit/pixels 2 2 3)))
  (defn launch [until & args]
    (def p (os/spawn [;self ;args] :pe (merge lenv {:in :pipe :out :pipe :err :pipe})))
    (def out @"")
    (ev/go (fn [] (while (ev/read (p :out) 4096 out))))
    (ev/go (fn [] (while (ev/read (p :err) 4096 out))))
    (def seen (wait-until |(string/find until out) 30))
    (ev/close (p :in))
    (os/proc-wait p)
    [seen (string out)])
  (def [ok out] (launch "first answer" "--model" "mock/m2:high"
                        (string "@" (util/path-join lhome "note.txt")) (string "@" (util/path-join lhome "dot.png"))
                        "--" "hello" "there"))
  (check ok out)
  (def body (json/decode ((first (lm :requests)) :body)))
  (check (= "m2" (body "model")) "the session runs on the model the spec named")
  (check (= 16000 (get-in body ["thinking" "budget_tokens"])) (string/format "%j" (body "thinking")))
  (def content (get (last (body "messages")) "content"))
  (def said (string/join (seq [c :in content :when (= "text" (c "type"))] (c "text"))))
  (check (string/find (string "<file name=\"" (util/path-join lhome "note.txt") "\">\na note\n</file>") said) said)
  (check (string/find "[Image #1]</file>\n\nhello there" said) "the words come last")
  (check (find |(= "image" ($ "type")) content) "the image rides the message")
  (def [ok2 out2] (launch "refused" "--provider" "other" "--" "x"))
  (check ok2 out2)
  (check (string/find "the launch's model was refused: provider other was named without a model" out2))
  (check (= 1 (length (lm :requests))) "nothing ran on the default instead")
  # A bare resume, or a session that is not there: the sessions to pick
  # from, the shell on a fresh one.
  # (Each on an organism of its own: the last one's, left with no shell,
  # may be on its way out.)
  (util/run [;self "gateway" "stop"] :env lenv)
  (def [ok3 out3] (launch "/resume SESSION-ID opens one" "resume" "s-nope"))
  (check (and ok3 (string/find "No session s-nope in this home" out3)) out3)
  (util/run [;self "gateway" "stop"] :env lenv)
  (def [ok4 out4] (launch "/resume SESSION-ID opens one" "resume"))
  (check (and ok4 (string/find "Sessions" out4)) out4)
  # No terminal and no line shell asked for: upstream's refusal.
  # (setsid: no controlling terminal even where the suite runs at one.)
  (unless (not-on-windows "the no-terminal refusal"
                          "on Windows the console is the line shell's, and nothing is refused (main.janet's shell-launch)")
    (def bare (util/run [;(if (util/which "setsid") ["setsid"] []) ;self "resume"] :env (merge lenv {"NODECODE_LINE_SHELL" ""})))
    (check (= 2 (bare :code)))
    (check (= "nodecode resume needs a terminal (no controlling tty); run it in one.\n" (bare :err)) (bare :err)))
  (util/run [;self "gateway" "stop"] :env lenv)
  ((lm :close))))

(deftest "the executable links only the C library"
  (def b (first self))
  (when (and (string/has-suffix? "nodecode" b) (= :linux (os/which)) (util/which "ldd"))
    (def r (util/run ["ldd" b]))
    (def libs (filter |(not (util/blank? $)) (util/lines (r :out))))
    (def unexpected (filter |(not (some (fn [ok] (string/find ok $)) ["linux-vdso" "libc.so" "libm.so" "ld-linux" "libpthread" "libdl"])) libs))
    (check (empty? unexpected) (string "unexpected libraries: " (string/join unexpected ", ")))))

((m :close))
(finish)
