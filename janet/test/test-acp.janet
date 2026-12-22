# test-acp.janet -- `nodecode acp` end to end: the built program driven
# over stdio as an ACP client drives it, against the mock provider --
# initialize, session/new, a prompt that streams, an eval tool call as
# tool_call and tool_call_update, cancel, session/load's history, the list,
# config options, slash commands, the refusals, and a session that attaches
# again when its organism dies.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/client)
(import /test/mock)

(def home (scratch-home "acp"))
(def m (mock/start))
(def self (bin))
(def store-path (util/path-join home "history.jsonl"))
(mock-config home (m :url))
(def env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""})
(def cwd (util/path-join home "work"))
(util/mkdirp cwd)

(defn start-acp
  "Run `nodecode acp`: a client that sends messages and reads what comes back."
  [& args]
  (def p (os/spawn [;self "acp" ;args] :pe (merge (os/environ) env {:in :pipe :out :pipe :err :pipe})))
  (def seen @[])
  (def buf @"")
  (var next-id 0)
  (def c @{:proc p :seen seen})
  (defn read-one []
    (var msg nil)
    (while (nil? msg)
      (if-let [i (string/find "\n" buf)]
        (let [line (string (buffer/slice buf 0 i)) rest (buffer/slice buf (inc i))]
          (buffer/clear buf) (buffer/push buf rest)
          (set msg (json/decode line)))
        (unless (ev/read (p :out) 65536 buf) (error "acp closed its stdout"))))
    (array/push seen msg)
    msg)
  (put c :send (fn [msg] (ev/write (p :in) (string (json/encode msg) "\n"))))
  (put c :raw (fn [line] (ev/write (p :in) (string line "\n"))))
  (put c :until
       (fn [pred &opt seconds]
         (or (find pred seen)
             (try (ev/with-deadline (or seconds 20)
                    (var hit nil)
                    (while (nil? hit) (def x (read-one)) (when (pred x) (set hit x)))
                    hit)
               ([e] (eprint "    waiting: " e) nil)))))
  (put c :request
       (fn [method params &opt seconds]
         (def id (++ next-id))
         ((c :send) {"jsonrpc" "2.0" "id" id "method" method "params" params})
         ((c :until) |(and (= id ($ "id")) (nil? ($ "method"))) seconds)))
  (put c :close
       (fn []
         (ev/close (p :in))
         (def code (os/proc-wait p))
         (os/proc-close p)
         code))
  c)

(defn updates
  "The session/update notifications C has read for SID, of KIND."
  [c sid kind]
  (filter |(and (= "session/update" ($ "method")) (= sid (get-in $ ["params" "sessionId"]))
                (= kind (get-in $ ["params" "update" "sessionUpdate"])))
          (c :seen)))

(defn texts [us] (string ;(map |(get-in $ ["params" "update" "content" "text"]) us)))

(var c nil)
(var sid nil)

(deftest "initialize says what this agent can do"
  (set c (start-acp))
  (def r ((c :request) "initialize" {"protocolVersion" 1 "clientCapabilities" {}}))
  (check (= 1 (get-in r ["result" "protocolVersion"])) (string/format "%j" r))
  (check (= true (get-in r ["result" "agentCapabilities" "loadSession"])))
  (check (= true (get-in r ["result" "agentCapabilities" "promptCapabilities" "image"])))
  (check (get-in r ["result" "agentCapabilities" "sessionCapabilities" "list"]))
  (check (= "nodecode" (get-in r ["result" "agentInfo" "name"])))
  (check (empty? (get ((c :request) "authenticate" {"methodId" "x"}) "result")) "authenticate answers")
  (check (wait-until |(store/owned-elsewhere? store-path) 10) "it started an organism"))

(deftest "session/new opens a session in the client's folder"
  (def r ((c :request) "session/new" {"cwd" cwd "mcpServers" []}))
  (set sid (get-in r ["result" "sessionId"]))
  (check sid (string/format "%j" r))
  (def opts (get-in r ["result" "configOptions"]))
  (def model (find |(= "model" ($ "id")) opts))
  (check (= "mock/m1" (get model "currentValue")) (string/format "%j" opts))
  (check (find |(= "anthropic" ($ "group")) (get model "options")) "the catalog groups models by provider")
  (def effort (find |(= "effort" ($ "id")) opts))
  (check (= "off" (get effort "currentValue")) "the effort the config names")
  (check (find |(= "high" ($ "value")) (get effort "options"))))

(deftest "a prompt streams chunks and ends its turn"
  (array/push (m :script) {:text "hello from the organism" :chunk-delay 0.01})
  (def r ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "say hello"}]}))
  (check (= "end_turn" (get-in r ["result" "stopReason"])) (string/format "%j" r))
  (def chunks (updates c sid "agent_message_chunk"))
  (check (> (length chunks) 1) "the answer streamed in pieces")
  (check (= "hello from the organism" (texts chunks)) (texts chunks))
  (check (empty? (updates c sid "user_message_chunk")) "the client's own prompt is not sent back")
  (check ((c :until) |(= "say hello" (get-in $ ["params" "update" "title"]))) "the session's title"))

(deftest "a reply cut at the output limit ends its prompt as max_tokens, not end_turn"
  (def sid (get-in ((c :request) "session/new" {"cwd" cwd "mcpServers" []}) ["result" "sessionId"]))
  (array/push (m :script) {:text "half of a st" :stop "max_tokens"})
  (def r ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "a story"}]}))
  (check (= "max_tokens" (get-in r ["result" "stopReason"])) (string/format "%j" r)))

(deftest "an eval tool call is a tool_call and its tool_call_update"
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "# add two numbers\n(+ 40 2)"}}]})
  (array/push (m :script) {:text "it is 42"})
  (def r ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "add"}]}))
  (check (= "end_turn" (get-in r ["result" "stopReason"])))
  (def call (get-in (first (updates c sid "tool_call")) ["params" "update"]))
  (check call "a tool_call")
  (check (= "add two numbers" (call "title")) (string/format "%j" call))
  (check (= "in_progress" (call "status")))
  (check (= "other" (call "kind")))
  (check (string/find "(+ 40 2)" (get-in call ["rawInput" "form"])))
  (def done (get-in (first (updates c sid "tool_call_update")) ["params" "update"]))
  (check (= (call "toolCallId") (done "toolCallId")) "the update closes the same call")
  (check (= "completed" (done "status")))
  (check (string/find "42" (get-in done ["content" 0 "content" "text"])) (string/format "%j" done))
  (check (string/find "it is 42" (texts (updates c sid "agent_message_chunk")))))

(deftest "a question the organism asks is the client's permission prompt"
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ask-operator \"Run rm -rf build?\" :choices [\"Allow\" \"Deny\"] :detail \"rm -rf build\" :seconds 20)"}}]})
  (array/push (m :script) {:text "asked"})
  ((c :send) {"jsonrpc" "2.0" "id" 90 "method" "session/prompt"
              "params" {"sessionId" sid "prompt" [{"type" "text" "text" "ask me"}]}})
  (def req ((c :until) |(= "session/request_permission" ($ "method"))))
  (check req "the question is asked as a permission prompt")
  (check (= sid (get-in req ["params" "sessionId"])))
  (check (= "Run rm -rf build?" (get-in req ["params" "toolCall" "title"])))
  (check (= "rm -rf build" (get-in req ["params" "toolCall" "content" 0 "content" "text"])) "the detail rides as content")
  (check (deep= @["allow_once" "reject_once"] (map |($ "kind") (get-in req ["params" "options"]))) "the choices are options")
  ((c :send) {"jsonrpc" "2.0" "id" (req "id") "result" {"outcome" {"outcome" "selected" "optionId" "Allow"}}})
  (def r ((c :until) |(and (= 90 ($ "id")) (nil? ($ "method")))))
  (check (= "end_turn" (get-in r ["result" "stopReason"])))
  (def done (find |(string/find "Allow" (or (get-in $ ["params" "update" "content" 0 "content" "text"]) ""))
                  (updates c sid "tool_call_update")))
  (check done "the option picked is the answer the eval got"))

(deftest "session/cancel stops the turn and the prompt answers cancelled"
  (array/push (m :script) {:text "a long answer" :chunk-delay 0.2 :hang 30})
  ((c :send) {"jsonrpc" "2.0" "id" 100 "method" "session/prompt"
              "params" {"sessionId" sid "prompt" [{"type" "text" "text" "take your time"}]}})
  (check ((c :until) |(and (= "agent_message_chunk" (get-in $ ["params" "update" "sessionUpdate"]))
                           (= "a long " (get-in $ ["params" "update" "content" "text"])))) "the turn streams")
  (def busy ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "again"}]}))
  (check (= -32602 (get-in busy ["error" "code"])) "a second prompt is refused while one runs")
  ((c :send) {"jsonrpc" "2.0" "method" "session/cancel" "params" {"sessionId" sid}})
  (def r ((c :until) |(= 100 ($ "id"))))
  (check (= "cancelled" (get-in r ["result" "stopReason"])) (string/format "%j" r)))

(deftest "config options: the model and effort the client picks"
  (def r ((c :request) "session/set_config_option" {"sessionId" sid "configId" "effort" "value" "high"}))
  (def effort (find |(= "effort" ($ "id")) (get-in r ["result" "configOptions"])))
  (check (= "high" (get effort "currentValue")) (string/format "%j" r))
  (array/push (m :script) {:text "thought hard"})
  ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "think"}]})
  (def req (last (m :requests)))
  (check (get-in req [:json "thinking"]) "the turn ran at the picked effort")
  # The session had begun: the pick re-pinned it, so no turn carries it.
  (def picked ((c :request) "session/set_config_option" {"sessionId" sid "configId" "model" "value" "mock/m-picked"}))
  (def model (find |(= "model" ($ "id")) (get-in picked ["result" "configOptions"])))
  (check (= "mock/m-picked" (get model "currentValue")) (string/format "%j" picked))
  (array/push (m :script) {:text "on the picked model"})
  ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "which model"}]})
  (check (= "m-picked" (get-in (last (m :requests)) [:json "model"])) "the session's pin runs the turn")
  (check (get-in (last (m :requests)) [:json "thinking"]) "and keeps the effort picked before")
  (def back ((c :request) "session/set_config_option" {"sessionId" sid "configId" "model" "value" "mock/m1"}))
  (check (get back "result"))
  (def effort-off ((c :request) "session/set_config_option" {"sessionId" sid "configId" "effort" "value" "off"}))
  (check (get effort-off "result"))
  (def bad ((c :request) "session/set_config_option" {"sessionId" sid "configId" "model" "value" "nomodel"}))
  (check (= -32602 (get-in bad ["error" "code"])) "a model value names PROVIDER/MODEL")
  (def unknown ((c :request) "session/set_config_option" {"sessionId" sid "configId" "colour" "value" "x"}))
  (check (= -32602 (get-in unknown ["error" "code"]))))

(deftest "session/list lists this home's sessions"
  (def r ((c :request) "session/list" {}))
  (def row (find |(= sid ($ "sessionId")) (get-in r ["result" "sessions"])))
  (check row (string/format "%j" r))
  (check (= cwd (get row "cwd")))
  (check (= "say hello" (get row "title")))
  (def none ((c :request) "session/list" {"cwd" "/nowhere"}))
  (check (empty? (get-in none ["result" "sessions"])) "a cwd filters the list"))

(deftest "the refusals"
  (def r ((c :request) "session/new" {"cwd" "relative/path"}))
  (check (= -32602 (get-in r ["error" "code"])) "cwd must be absolute")
  (def r2 ((c :request) "session/prompt" {"sessionId" "s-nope" "prompt" [{"type" "text" "text" "x"}]}))
  (check (= -32002 (get-in r2 ["error" "code"])) "a session not opened here")
  (def r3 ((c :request) "session/load" {"sessionId" "s-nope" "cwd" cwd "mcpServers" []}))
  (check (= -32002 (get-in r3 ["error" "code"])) (string/format "%j" r3))
  (def r4 ((c :request) "session/prompt" {"sessionId" sid "prompt" []}))
  (check (= -32602 (get-in r4 ["error" "code"])) "an empty prompt")
  (def r5 ((c :request) "no/such" {}))
  (check (= -32601 (get-in r5 ["error" "code"])) "an unknown method")
  ((c :raw) "this is not json")
  (def r6 ((c :until) |(= -32700 (get-in $ ["error" "code"]))))
  (check (and r6 (= nil (r6 "id"))) "a line that is not JSON")
  ((c :raw) "[1,2]")
  (check ((c :until) |(= -32600 (get-in $ ["error" "code"]))) "a line that is no object"))

(deftest "stdin's end stops the organism this agent started"
  (check (zero? ((c :close))) "acp exits 0")
  (check (wait-until |(not (store/owned-elsewhere? store-path)) 10) "the organism it started stopped"))

(deftest "session/load sends the conversation again"
  (set c (start-acp))
  ((c :request) "initialize" {"protocolVersion" 1})
  (def r ((c :request) "session/load" {"sessionId" sid "cwd" cwd "mcpServers" []}))
  (check (get-in r ["result" "configOptions"]) (string/format "%j" r))
  (def users (texts (updates c sid "user_message_chunk")))
  (check (string/find "say hello" users) users)
  (check (string/find "hello from the organism" (texts (updates c sid "agent_message_chunk"))))
  (check (not (empty? (updates c sid "tool_call"))) "tool calls are history too")
  (check (not (empty? (updates c sid "tool_call_update"))))
  (check (find |(= "say hello" (get-in $ ["params" "update" "title"])) (updates c sid "session_info_update")) "and the title")
  (def i (length (c :seen)))
  (array/push (m :script) {:text "after the load"})
  (def p ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "go on"}]}))
  (check (= "end_turn" (get-in p ["result" "stopReason"])) "a loaded session takes prompts"))

(deftest "another client's prompt in the session is a user message"
  (def p (os/spawn [;self "rpc" sid] :pe (merge (os/environ) env {:in :pipe :out :pipe :err :pipe})))
  # Drained: what rpc prints would fill a Windows pipe (4 KiB) and hold it.
  (each s [(p :out) (p :err)] (ev/spawn (try (ev/read s :all) ([_] nil))))
  (array/push (m :script) {:text "answer to rpc"})
  (ev/write (p :in) (string (json/encode {"type" "start_turn" "request" {"prompt" "from rpc"}}) "\n"))
  (check ((c :until) |(= "from rpc" (get-in $ ["params" "update" "content" "text"]))) "the other prompt shows")
  (check ((c :until) (fn [_] (string/find "answer to rpc" (texts (updates c sid "agent_message_chunk")))))
         "and its answer")
  (ev/close (p :in))
  (os/proc-wait p)
  (os/proc-close p))

(deftest "slash commands are the cells' commands"
  (def conn-out (util/run [;self "add" "template" "--yes"] :env env))
  (check (zero? (conn-out :code)) (string (conn-out :out) (conn-out :err)))
  (def r ((c :request) "session/new" {"cwd" cwd}))
  (def s2 (get-in r ["result" "sessionId"]))
  (def avail ((c :until) |(and (= s2 (get-in $ ["params" "sessionId"]))
                               (= "available_commands_update" (get-in $ ["params" "update" "sessionUpdate"])))))
  (check (find |(= "template" ($ "name")) (get-in avail ["params" "update" "availableCommands"])) (string/format "%j" avail))
  (def n (length (m :requests)))
  (def p ((c :request) "session/prompt" {"sessionId" s2 "prompt" [{"type" "text" "text" "/template"}]}))
  (check (= "end_turn" (get-in p ["result" "stopReason"])) (string/format "%j" p))
  (check (string/find "hello from the template, 1 times" (texts (updates c s2 "agent_message_chunk"))) "the command's answer")
  (check (= n (length (m :requests))) "no model was asked")
  (def closed ((c :request) "session/close" {"sessionId" s2}))
  (check (closed "result") "session/close")
  (def after ((c :request) "session/prompt" {"sessionId" s2 "prompt" [{"type" "text" "text" "x"}]}))
  (check (= -32002 (get-in after ["error" "code"])) "a closed session is not open here"))

(deftest "a session attaches again when its organism dies"
  (def pid (get (store/read-owner store-path) "pid"))
  (array/push (m :script) {:text "cut short by a death" :chunk-delay 0.2 :hang 30})
  ((c :send) {"jsonrpc" "2.0" "id" 200 "method" "session/prompt"
              "params" {"sessionId" sid "prompt" [{"type" "text" "text" "a turn that dies"}]}})
  (check ((c :until) |(= "cut sho" (get-in $ ["params" "update" "content" "text"]))) "the turn streams")
  # The organism the death leaves behind resumes the turn (as upstream's
  # boot does), and the prompt waiting on it is answered when it ends.
  (array/push (m :script) {:text "resumed after the death"})
  (os/execute (if util/windows? ["taskkill" "/F" "/PID" (string pid)] ["kill" "-9" (string pid)]) :p)
  (def resumed ((c :until) |(= 200 ($ "id")) 30))
  (check (= "end_turn" (get-in resumed ["result" "stopReason"]))
         (string/format "the prompt whose turn the death cut off ends with its resumed turn: %j" resumed))
  (check (wait-until |(let [o (store/read-owner store-path)]
                        (and (store/owned-elsewhere? store-path) (o "port") (not= pid (o "pid")))) 20)
         "a new organism serves the store")
  (array/push (m :script) {:text "back again"})
  (def p ((c :request) "session/prompt" {"sessionId" sid "prompt" [{"type" "text" "text" "still there?"}]} 30))
  (check (= "end_turn" (get-in p ["result" "stopReason"])) (string/format "%j" p))
  (check (string/find "back again" (texts (updates c sid "agent_message_chunk"))))
  (check (zero? ((c :close))) "acp exits 0")
  (check (wait-until |(not (store/owned-elsewhere? store-path)) 10) "the organism it started again stopped"))

(deftest "a port the .owner names counts once it answers"
  # The .owner a new organism finds still names its predecessor's port
  # until it writes its own: a client reading it then was refused.  A
  # process of its own holds the lock, names a dead port, then a live one.
  (def other (util/path-join home "other" "history.jsonl"))
  (def script (string/format ```
(import /nodecode/store)
(def path %j)
(def lock (store/try-own path))
(def dead (let [s (net/listen "127.0.0.1" 0) [_ p] (net/localname s)] (net/close s) p))
(store/publish-endpoint path dead)
(ev/sleep 0.6)
(def server (net/listen "127.0.0.1" 0))
(store/publish-endpoint path ((net/localname server) 1))
(ev/go (fn [] (net/accept-loop server (fn [c] (net/close c)))))
(ev/sleep 5)
(os/exit 0)``` other))
  (def holder (os/spawn ["janet" "-e" script] :p))
  (check (wait-until |(get (store/read-owner other) "port") 10) "the holder named a port")
  (def stale (get (store/read-owner other) "port"))
  (def r (try (client/find-or-start other :seconds 4 :no-start true) ([e] (string e))))
  (check (and (indexed? r) (not= stale (r 0)) (= (r 0) (get (store/read-owner other) "port")))
         (string/format "the answering port, not the stale one: %j" r))
  (os/proc-kill holder)
  (os/proc-wait holder))

(deftest "a session attached again mid-reply goes on where its client was, no word said twice"
  # The frames a link gets, folded in a process of their own: what the
  # client reads is its stdout.
  (def script ```
(def acp (require "/nodecode/acp"))
(defn private [name] (get-in acp [name :value]))
(def agent @{:next-id 0 :asked @{}})
(def session ((private 'new-session-record) "s-1" "/"))
(defn frame [payload] ((private 'on-frame) agent session {"payload" payload}))
(defn say [text] (frame {"type" "item_delta" "turn_id" "t1" "delta" {"type" "text" "text" text}}))
(defn attached [] (frame {"type" "session_stream_resumed" "resumed_after" 1 "accumulated_frames" [] "replay_chunk_index" 0 "replay_chunk_final" true}))
(defn answer [text] (frame {"type" "session_stream_event" "frame" {"turn_id" "t1" "event" {"type" "turn.assistant_message_completed"
  "payload" {"message" {"role" "assistant" "content" text}}}}}))
(say "The first ") (say "words") (attached) (say "The fir") (say "st words, and ") (say "more.") (answer "The first words, and more.")
(say " Then") (attached) (answer " Then this.")
(say " Cut") (attached) (say " Another try.") (answer " Another try.")
```)
  (def r (util/run ["janet" "-e" script] :env env))
  (def said (texts (map json/decode (filter |(not (empty? $)) (string/split "\n" (r :out))))))
  (check (= "The first words, and more. Then this. Cut Another try." said) (string/format "%q %s" said (r :err))))

(deftest "acp takes no session id"
  (def r (util/run [;self "acp" "s-x"] :env env))
  (check (= 2 (r :code)) (r :err)))

((m :close))
(finish)
