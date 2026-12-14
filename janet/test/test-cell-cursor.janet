# test-cell-cursor.janet -- the cursor cell end to end: its protobuf and
# Connect framing, the browser sign-in and its refresh against a stub
# standing in for Cursor's account service, the key a round sends, the
# roster, and whole rounds through provider/stream-once against a local
# stand-in for Cursor's agent service that answers with Connect-framed
# protobuf as the cell's appends arrive.
#
# The expected protobuf bytes are written out here from agent.proto's field
# numbers (a tag byte is (NUMBER << 3) | WIRE-TYPE: 0x0a field 1, 0x12 field
# 2, 0x1a field 3, ...), never produced by the cell's own encoder. Nothing
# reaches the network.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/sys)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)
(import /nodecode/organism)

(def home (scratch-home "cell-cursor"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(each v ["CURSOR_ACCESS_TOKEN" "CURSOR_API_KEY" "NODECODE_API_KEY" "NODECODE_ENDPOINT"] (os/setenv v nil))
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")
(os/setenv "ANTHROPIC_API_KEY" "anthropic-key-never-sent")

# ------------------------------------------------------------ bytes, by hand

(defn b
  "PARTS as one byte string: a number is a byte, a string its bytes, an
  indexed its parts."
  [& parts]
  (def out @"")
  (defn add [p]
    (cond (nil? p) nil
          (number? p) (buffer/push-byte out p)
          (or (string? p) (buffer? p)) (buffer/push out p)
          (indexed? p) (each x p (add x))))
  (each p parts (add p))
  (string out))

(defn len
  "A length-delimited field: the TAG byte(s), the length, PARTS."
  [tag & parts]
  (def body (b ;parts))
  (def n @"")
  (var v (length body))
  (while (>= v 128) (buffer/push-byte n (bor 0x80 (band v 0x7f))) (set v (brshift v 7)))
  (buffer/push-byte n v)
  (b tag n body))

(defn frame [payload &opt flags]
  (def n (length payload))
  (b (or flags 0) (band (brshift n 24) 0xff) (band (brshift n 16) 0xff) (band (brshift n 8) 0xff) (band n 0xff) payload))

(defn digest "The raw SHA-256 of TEXT." [text] (string (sys/sha256 text)))
(defn hexdigest [text] (util/hex (sys/sha256 text)))
(defn uuid-of "The deterministic UUID of SEED, written out." [seed]
  (def h (hexdigest seed))
  (string (string/slice h 0 8) "-" (string/slice h 8 12) "-" (string/slice h 12 16) "-"
          (string/slice h 16 20) "-" (string/slice h 20 32)))
(defn b64url [text]
  (string/trimr (string/replace-all "/" "_" (string/replace-all "+" "-" (util/base64-encode text))) "="))
(defn jwt [sub exp]
  (string "eyJhbGciOiJIUzI1NiJ9." (b64url (string "{\"sub\":\"" sub "\",\"exp\":" exp "}")) ".c2ln"))

# ---------------------------------------------- the account service, stubbed

(def polls @[])
(def poll-answers @[])
(def profile-cookies @[])
(def refreshes @[])
(def refresh-answer @{:status 200 :body "{}"})
(def roster-asks @[])
(def roster-answer @{:status 200 :body ""})

(def account
  (stub-http/start
    (fn [req]
      (case (req :path)
        "/auth/poll"
        (do (array/push polls req)
          (or (array/pop poll-answers) {:status 404 :body ""}))
        "/api/auth/me"
        (do (array/push profile-cookies (get-in req [:headers "cookie"]))
          {:status 200 :body "{\"sub\":\"user_42\",\"email\":\"me@example.com\"}"})
        "/oauth/token"
        (do (array/push refreshes req) refresh-answer)
        "/agent.v1.AgentService/GetUsableModels"
        (do (array/push roster-asks req)
          (if (= "Bearer tok-good" (get-in req [:headers "authorization"]))
            roster-answer
            {:status 401 :body "{\"code\":\"unauthenticated\",\"message\":\"bad key\"}"}))
        {:status 404 :body "no"}))))

# ---------------------------------------------- the agent service, a stand-in
# RunSSE answers a stream this file feeds; each BidiAppend hands the client's
# message to the script, which may feed the stream of the run it names.

(defn- read-request [conn]
  (def buf @"")
  (var head-end nil)
  (while (and (nil? head-end) (:read conn 65536 buf))
    (set head-end (string/find "\r\n\r\n" buf)))
  (when head-end
    (def lines (string/split "\r\n" (string/slice buf 0 head-end)))
    (def [method target] (string/split " " (first lines)))
    (def headers @{})
    (each l (slice lines 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    (def want (scan-number (get headers "content-length" "0")))
    (while (< (- (length buf) head-end 4) want)
      (unless (:read conn 65536 buf) (break)))
    @{:method method :path target :headers headers
      :body (string/slice buf (+ head-end 4) (+ head-end 4 want))}))

(var cell-env nil)
(defn cell-fn [name]
  (def binding (get cell-env (symbol name)))
  (if (binding :ref) (get-in binding [:ref 0]) (binding :value)))
(defn decode [bytes] ((cell-fn "pb-decode") bytes))
(defn field [fields n] ((cell-fn "pb-get") fields n))
(defn sub [fields n] (when-let [v (field fields n)] (decode v)))
(defn all-of [fields n] ((cell-fn "pb-all") fields n))
(defn member [fields] ((cell-fn "pb-oneof") fields [1 2 3 4 5 6 7 8]))

(defn agent-service [script]
  (def srv @{:runs @[] :appends @[] :chans @{} :order @[] :script script})
  (defn chan-of [rid]
    (unless (get-in srv [:chans rid]) (put-in srv [:chans rid] (ev/chan 256)))
    (get-in srv [:chans rid]))
  (def server (net/listen "127.0.0.1" "0"))
  (put srv :url (string "http://127.0.0.1:" ((net/localname server) 1)))
  (ev/go (fn []
           (while (def conn (try (net/accept server) ([_] nil)))
             (ev/go
               (fn []
                 (def req (try (read-request conn) ([_] nil)))
                 (cond
                   (nil? req) (try (:close conn) ([_] nil))
                   (string/has-suffix? "/agent.v1.AgentService/RunSSE" (req :path))
                   (let [rid (field (decode (string/slice (req :body) 5)) 1)
                         ch (chan-of rid)]
                     (array/push (srv :runs) req)
                     (:write conn "HTTP/1.1 200 OK\r\ncontent-type: application/connect+proto\r\nconnection: close\r\n\r\n")
                     (var open true)
                     (while open
                       (def m (ev/take ch))
                       (cond
                         (= m :close) (set open false)
                         (and (tuple? m) (= :end (m 0)))
                         (do (try (:write conn (frame (m 1) 2)) ([_] nil)) (set open false))
                         (try (:write conn (frame m)) ([_] (set open false)))))
                     (try (:close conn) ([_] nil)))
                   (string/has-suffix? "/aiserver.v1.BidiService/BidiAppend" (req :path))
                   (let [fields (decode (req :body))
                         rid (field (sub fields 2) 1)
                         seqno (or (field fields 3) 0)
                         data (field fields 4)]
                     (unless (index-of rid (srv :order)) (array/push (srv :order) rid))
                     (array/push (srv :appends) {:rid rid :seqno seqno :data data :headers (req :headers)})
                     (each m (or ((srv :script) seqno (decode data) (index-of rid (srv :order))) [])
                       (ev/give (chan-of rid) m))
                     (:write conn "HTTP/1.1 200 OK\r\ncontent-length: 0\r\nconnection: close\r\n\r\n")
                     (try (:close conn) ([_] nil)))
                   (do (:write conn "HTTP/1.1 404 Not Found\r\ncontent-length: 0\r\nconnection: close\r\n\r\n")
                     (try (:close conn) ([_] nil)))))))))
  (put srv :stop (fn [] (try (:close server) ([_] nil))))
  srv)

# The service's messages, written out: AgentServerMessage { interaction_update 1 { ... } }
(defn update-msg [tag & parts] (len 0x0a (len tag ;parts)))
(defn text-delta [text] (update-msg 0x0a (len 0x0a text)))
(defn thinking-delta [text] (update-msg 0x22 (len 0x0a text)))
(defn mcp-tool-call [name tcid &opt args]
  # ToolCall { mcp_tool_call 15 { args 1 { name 1, args 2 { key 1, value 2 }, tool_call_id 3 } } }
  (len 0x7a (len 0x0a (len 0x0a name)
                 (seq [[k v] :in (partition 2 (or args []))] (len 0x12 (len 0x0a k) (len 0x12 (len 0x1a v))))
                 (len 0x1a tcid))))
(defn call-started [cid tool-call] (update-msg 0x12 (len 0x0a cid) (len 0x12 tool-call)))
(defn partial-call [cid text] (update-msg 0x3a (len 0x0a cid) (len 0x1a text)))
(defn call-completed [cid tool-call] (update-msg 0x1a (len 0x0a cid) (len 0x12 tool-call)))
(defn turn-ended [input output cache-read] (update-msg 0x72 0x08 input 0x10 output 0x18 cache-read))
(defn exec-frame [& parts] (len 0x12 ;parts))

(def system "Be brief.")
(def system-json (string "{\"role\":\"system\",\"content\":\"" system "\"}"))
(def tools [{"name" "eval" "description" "Run Lisp"
             "input_schema" {"type" "object" "properties" {"form" {"type" "string"}}}}])

(defn tool-round-script
  "A service that asks for the request context and the system blob,
  streams thinking, text and one MCP call, asks for the call over the exec
  channel, and ends the turn once the call is answered."
  [seqno fields run]
  (def [m v] (or (member fields) [nil nil]))
  (case m
    1 (if (= run 0)
        [(exec-frame 0x08 0x01 (len 0x52))
         # kv_server_message 4 { id 1 = 5, get_blob_args 2 { blob_id 1 } }
         (len 0x22 0x08 0x05 (len 0x12 (len 0x0a (digest system-json))))
         (thinking-delta "I should add.")
         (text-delta "Adding ")
         (text-delta "now.")
         (call-started "c1" (mcp-tool-call "eval" "tc1"))
         (partial-call "c1" "{\"form\":\"(+ 1")
         (partial-call "c1" "{\"form\":\"(+ 1 2)\"}")
         (call-completed "c1" (mcp-tool-call "eval" "tc1" ["form" "(+ 1 2)"]))
         (exec-frame 0x08 0x02 (len 0x7a "e1") (len 0x5a (len 0x0a "eval") (len 0x1a "tc1")))]
        [(text-delta "Three.") (turn-ended 50 3 40) [:end "{}"]])
    2 (when (= 2 (field (decode v) 1))
        [(turn-ended 100 20 10)
         # conversation_checkpoint_update 3 { root_prompt_messages_json 1, todos 3,
         # token_details 5 { used_tokens 1 } }
         (len 0x1a (len 0x0a (digest system-json)) (len 0x1a "todo-blob") (len 0x2a 0x08 0x78))
         [:end "{}"]])))

(def agent (agent-service (fn [& args] (tool-round-script ;args))))

# ------------------------------------------------------------------ the cell

(cells/install "cursor")
(defn start []
  (config/set-in! ["cursor"] nil)
  (config/set-in! ["cursor"] {"base_url" (agent :url)})
  (cells/reload-cell "cursor")
  (set cell-env (get-in cells/state [:cells "cursor" :env]))
  (def ep (cell-fn "endpoints"))
  (put ep :login "https://cursor.example/loginDeepControl")
  (put ep :poll (string (account :url) "/auth/poll"))
  (put ep :refresh (string (account :url) "/oauth/token"))
  (put ep :profile (string (account :url) "/api/auth/me"))
  (put ep :poll-base-delay 0.01)
  (put ep :poll-max-delay 0.02)
  (get-in cells/state [:cells "cursor" :status]))

(defn run [line] (cells/command-answer "cursor" line nil))
(defn standing "The notice standing under the cell's key, or nil." []
  (some |(when (= "cursor" ($ 0)) ($ 1)) (organism/standing-notices)))
(defn spec [] (get (provider/providers) "cursor"))

(deftest "the cell installs and registers cursor on a wire of its own"
  (check (= :loaded (start)) (get-in cells/state [:cells "cursor" :error]))
  (def s (spec))
  (check s "cursor is a provider")
  (check (= "cursor-agent" (s "sdk")))
  (check (get provider/dialects "cursor-agent") "the cursor-agent dialect is registered")
  (check (get-in provider/dialects ["cursor-agent" :send]) "with a wire of its own")
  (check (> (length (s "models")) 100) "the bundled rows")
  (check (find |(= "claude-opus-5-5" ($ "id")) (s "models")))
  (check (= (agent :url) (s "base_url")))
  (check (not (index-of "cursor" (provider/connected-provider-ids))) "not connected before a sign-in"))

# ----------------------------------------------------------------- protobuf

(deftest "varints, values and doubles are written as protobuf writes them"
  (def varint (cell-fn "varint"))
  (check (= (b 0xac 0x02) (varint 300)))
  (check (= (b 0 ) (varint 0)))
  (check (= (b 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01) (varint -1)) "a negative is ten bytes")
  (def value (cell-fn "json-value-bytes"))
  # struct_value 5 { fields 1 { key 1, value 2 } }; string_value 3, bool_value 4
  (check (= (len 0x2a (len 0x0a (len 0x0a "a") (len 0x12 (len 0x1a "x")))
                      (len 0x0a (len 0x0a "b") (len 0x12 0x20 0x01)))
            (value {"a" "x" "b" true})))
  (check (= (b 0x11 0 0 0 0 0 0 0xf8 0x3f) (value 1.5)) "1.5 is the double 0x3ff8000000000000")
  (def read-value (cell-fn "bytes-json-value"))
  (def v (read-value (len 0x2a (len 0x0a (len 0x0a "n")
                                       (len 0x12 (len 0x32 (len 0x0a 0x11 0 0 0 0 0 0 0xf0 0x3f)
                                                      (len 0x0a 0x08 0x00)
                                                      (len 0x0a 0x20 0x01)))))))
  (check (deep= @[1 :null true] (v "n")) (string/format "%j" v))
  (def big (decode (b 0x08 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01)))
  (check (= -1 ((cell-fn "pb-signed") (field big 1))) "a ten-byte varint reads back as -1"))

(deftest "fields read back in wire order, the last of a repeat winning"
  (def fields (decode (b 0x08 0x96 0x01 (len 0x12 "hi") 0x08 0x05)))
  (check (deep= @[1 2 1] (map |($ 0) fields)))
  (check (= 150 ((fields 0) 2)))
  (check (= 5 (field fields 1)) "the last of a repeated scalar wins")
  (check (= "hi" ((cell-fn "pb-text") fields 2)))
  (def r (try (decode (b 0x12 0x05 "hi")) ([e] e)))
  (check (and (dictionary? r) (r :malformed-proto)) "a field cut short is refused")
  (check (= (b 0x0a 0x02 "hi" 0x10 0x07) ((cell-fn "pb") ((cell-fn "pb-raw") [1 2 "hi"]) ((cell-fn "pb-raw") [2 0 7])))
         "a field read goes back as it came"))

(deftest "Connect messages are framed and unframed"
  (check (= (b 0 0 0 0 3 1 2 3) ((cell-fn "connect-frame") (b 1 2 3))))
  (def [frames rest] ((cell-fn "connect-frames") (b (frame (b 9)) (frame "{}" 2) 0 0 0)))
  (check (deep= @[0 2] (map |($ 0) frames)))
  (check (= "{}" ((frames 1) 1)))
  (check (= (b 0 0 0) rest) "a frame cut short waits for the rest")
  (check (= (b 7 7) ((cell-fn "connect-unary-body") (b (frame "{}" 2) (frame (b 7 7))))))
  (check (nil? ((cell-fn "connect-unary-body") (frame (b 7) 1))) "a compressed frame is not read"))

(deftest "a model is routed the way omp routes it"
  (def wire-model-id (cell-fn "wire-model-id"))
  (def resolve (cell-fn "resolve-wire-model"))
  (check (= "gpt-5.4-high" (wire-model-id "gpt-5.4" "high")) "effort routing")
  (check (= "claude-opus-5-5-high" (wire-model-id "claude-opus-5-5" "high")))
  (check (deep= ["gpt-5.4" "gpt-5.4-high" [["reasoning" "high"]] false] (resolve "gpt-5.4" "gpt-5.4-high"))
         (string/format "%j" (resolve "gpt-5.4" "gpt-5.4-high")))
  (check (deep= ["gpt-5.5" "gpt-5.5-none" [] false] (resolve "gpt-5.5" "gpt-5.5-none")) "-none is off")
  (check (deep= ["gpt-5.2-fast" "gpt-5.2-high-fast" [["reasoning" "high"]] false] (resolve "gpt-5.2-high-fast" "gpt-5.2-high-fast"))
         "the -fast lane stays on the base id")
  (check (deep= ["composer-2.5" "composer-2.5" [["fast" "false"]] false] (resolve "composer-2.5" "composer-2.5")))
  (check (deep= ["gpt-5.4-high" "gpt-5.4-high" [] false] (resolve "gpt-5.4" "gpt-5.4-high" :discovered)))
  (check (= true ((resolve "claude-opus-4-7-high-fast" "claude-opus-4-7-thinking-high-fast") 3)))
  (check ((cell-fn "max-mode-wire-id?") "claude-opus-4-7-max"))
  (check (nil? ((cell-fn "round-effort") "composer-2.5" "high")) "a model that does not think asks for no effort")
  (check ((cell-fn "k3?") "kimi-k3-high"))
  (check ((cell-fn "tool-schema-projection?") "claude-fable-5-high"))
  (check (not ((cell-fn "tool-schema-projection?") "gpt-5.4"))))

(deftest "the native tools are refused in their own results, an MCP call handed off"
  (def answer (cell-fn "exec-answer"))
  # ExecServerMessage { id 1 = 7, read_args 7 { path 1, tool_call_id 2 } }
  (check (deep= @[(len 0x12 0x08 0x07 (len 0x3a (len 0x1a (len 0x0a "/etc/x") (len 0x12 "Tool not available"))))]
                (array ;(answer (decode (b 0x08 0x07 (len 0x3a (len 0x0a "/etc/x") (len 0x12 "t9"))))))))
  (check (deep= @[(len 0x2a (len 0x12 0x08 0x09 (len 0x12 "Unknown exec message variant") (len 0x22 "unknown_exec_variant")))
                  (len 0x2a (len 0x0a 0x08 0x09))]
                (array ;(answer (decode (b 0x08 0x09))))))
  # pi_read_args 45 is answered as pi_read_result 46
  (check (deep= @[(len 0x12 0x08 0x04 (len [0xf2 0x02] (len 0x12 (len 0x0a "Tool not available"))))]
                (array ;(answer (decode (b 0x08 0x04 (len [0xea 0x02] (len 0x0a "/x"))))))))
  (var handed nil)
  (def handoff (cell-fn "handoff-text"))
  (check (string/find "end the turn" handoff) "the handoff text is omp's")
  (check (deep= @[(len 0x12 0x08 0x02 (len 0x7a "e1") (len 0x5a (len 0x0a (len 0x0a (len 0x0a (len 0x0a handoff))))))]
                (array ;(answer (decode (b 0x08 0x02 (len 0x7a "e1")
                                           (len 0x5a (len 0x0a "eval")
                                                (len 0x12 (len 0x0a "form") (len 0x12 (len 0x1a "(+ 1 2)")))
                                                (len 0x1a "tc1"))))
                                :handoff (fn [i n a] (set handed [i n (a "form")]))))))
  (check (deep= ["tc1" "eval" "(+ 1 2)"] handed) "the call reaches the round's message")
  (def rule ((cell-fn "cursor-rule") "/omp/system-prompt/0.mdc" "Be brief."))
  (check (= (b (len 0x0a "/omp/system-prompt/0.mdc") (len 0x12 "Be brief.") (len 0x1a (len 0x0a)) 0x20 0x02) rule))
  (def tool ((cell-fn "mcp-tool-definition") "eval" "Run Lisp" {"type" "object"}))
  (check (= (b (len 0x0a "eval") (len 0x22 "pi-agent") (len 0x2a "eval") (len 0x12 "Run Lisp")
               (len 0x1a (len 0x2a (len 0x0a (len 0x0a "type") (len 0x12 (len 0x1a "object"))))))
            tool)))

(deftest "blobs are served, queries answered, trailers read"
  (def blobs @{(hexdigest "{}") "{}"})
  (def kv (cell-fn "kv-answer"))
  (check (= (len 0x1a 0x08 0x05 (len 0x12 (len 0x0a "{}"))) (kv (decode (b 0x08 0x05 (len 0x12 (len 0x0a (digest "{}"))))) blobs)))
  (check (= (len 0x1a 0x08 0x07 (len 0x1a)) (kv (decode (b 0x08 0x07 (len 0x1a (len 0x0a (b 4)) (len 0x12 "z")))) blobs)))
  (check (= "z" (blobs "04")) "a set keeps the blob")
  (def ia (cell-fn "interaction-answer"))
  (check (= (len 0x32 0x08 0x04 (len 0x12 (len 0x0a))) (ia (decode (b 0x08 0x04 (len 0x12))))))
  (check (= (len 0x32 0x08 0x04 (len 0x22 (len 0x12 (len 0x0a "Mode switches are not implemented by this client"))))
            (ia (decode (b 0x08 0x04 (len 0x22))))))
  (check (nil? (ia (decode (b 0x08 0x04 (len 0x42))))) "VM setup is left alone")
  (def end-error (cell-fn "end-stream-error"))
  (check (nil? (end-error "{}")) "a clean end")
  (def e1 (end-error "{\"error\":{\"code\":\"resource_exhausted\",\"message\":\"Error\"}}"))
  (check (= 429 (e1 :status)))
  (check (= "Connect error resource_exhausted: Error" (e1 :provider-error)))
  (def detail (util/base64-encode (b 0x08 0x05 (len 0x12 (len 0x0a "Bad model") (len 0x12 "nope")))))
  (def e2 (end-error (string "{\"error\":{\"code\":\"not_found\",\"message\":\"x\",\"details\":[{\"type\":\"aiserver.v1.ErrorDetails\",\"value\":\"" detail "\"}]}}")))
  (check (= 404 (e2 :status)))
  (check (= "Cursor BAD_MODEL_NAME: Bad model: nope" (e2 :provider-error)))
  (check ((cell-fn "model-not-found?") e2))
  (check (= "Failed to parse Connect end stream" ((end-error "{nope") :provider-error))))

(deftest "tool schemas are projected for the models that need it"
  (def projected ((cell-fn "project-schema")
                   (json/decode "{\"type\":\"object\",\"properties\":{\"a\":{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"number\"}]}},\"oneOf\":[{\"properties\":{\"x\":{\"type\":\"string\"}},\"required\":[\"x\"]},{\"properties\":{\"y\":{\"type\":\"number\"}},\"required\":[\"x\",\"y\"]}],\"not\":{\"anyOf\":[{\"required\":[\"z\"]}]}}")))
  (check (not ((cell-fn "combiner?") projected)) "no composition keyword is left")
  (check (nil? (projected "not")) "a negation of one is dropped")
  (check (deep= @["a" "x" "y"] (sort (keys (projected "properties")))))
  (check (deep= @["x"] (array ;(projected "required"))) "what every branch requires stays required")
  (def snapshot? (cell-fn "rewritten-snapshot?"))
  (check (snapshot? "{\"a\":1}{\"a\":2}"))
  (check (not (snapshot? "{\"a\":\"(+ 1")))
  (check (not (snapshot? "{\"a\":1}"))))

# ------------------------------------------------------------------ the key

(deftest "with no sign-in and no token a round is sent no other vendor's key"
  (check (= "public" (provider/credential "cursor" (spec)))))

(deftest "CURSOR_ACCESS_TOKEN, then CURSOR_API_KEY, answers without a sign-in"
  (os/setenv "CURSOR_API_KEY" "tok-key")
  (check (= "tok-key" (provider/credential "cursor" (spec))))
  (os/setenv "CURSOR_ACCESS_TOKEN" "tok-env")
  (check (= "tok-env" (provider/credential "cursor" (spec))))
  (check (index-of "cursor" (provider/connected-provider-ids)) "a token connects it")
  (check (string/find "a token from the environment" ((run "status") :text)))
  (os/setenv "CURSOR_ACCESS_TOKEN" nil)
  (os/setenv "CURSOR_API_KEY" nil))

# --------------------------------------------------------------- the sign-in

(deftest "/cursor login answers the page, polls, and keeps the token"
  (def access (jwt "auth0|user_42" 2000000000))
  # answered from the end: a 404 first, then the tokens
  (array/push poll-answers {:status 200 :body (string "{\"accessToken\":\"" access "\",\"refreshToken\":\"rt-9\"}")}
              {:status 404 :body ""})
  (def a (run "login"))
  (def url (peg/match ~(* (thru "https://cursor.example/loginDeepControl?") (<- (some (if-not :s 1)))) (a :text)))
  (check url (a :text))
  (check (wait-until |(signin/entry "cursor") 5) "the token is kept")
  (def params (signin/query-params (string "?" (url 0))))
  (check (= "login" (params "mode")))
  (check (= "cli" (params "redirectTarget")))
  (check (>= (length polls) 2) "a 404 is not yet")
  (def poll (last polls))
  (def verifier (stub-http/query-param (poll :query) "verifier"))
  (check (= (params "uuid") (stub-http/query-param (poll :query) "uuid")) "the poll names the sign-in's uuid")
  (check (= (params "challenge") (b64url (sys/sha256 verifier))) "the challenge is the verifier's S256")
  (check (= 128 (length verifier)) "96 random bytes")
  (def e (signin/entry "cursor"))
  (check (= access (e "access_token")))
  (check (= "rt-9" (e "refresh_token")))
  (check (= (- 2000000000 300) (e "expires_at")) "exp less five minutes")
  (check (= "me@example.com" (e "email")))
  (check (string/find (string "WorkosCursorSessionToken=" (signin/form-encode (string "user_42::" access)))
                      (last profile-cookies)) "the profile is read with the token as the session")
  (check (index-of "cursor" (provider/connected-provider-ids)) "connected once signed in")
  (check (string/find "signed in as me@example.com" ((run "status") :text)))
  (check (= access (provider/credential "cursor" (spec))) "a round sends the sign-in's token"))

(deftest "a token /connect saved answers before the sign-in"
  (def path (signin/auth-path))
  (def auth (json/decode (slurp path)))
  (put auth "api_keys" @{"cursor" @{"provider" "cursor" "key" "tok-saved"}})
  (spit path (json/encode auth))
  (check (= "tok-saved" (provider/credential "cursor" (spec))))
  (put auth "api_keys" nil)
  (spit path (json/encode auth)))

(deftest "a due token is refreshed before a round sends it"
  (def fresh (jwt "auth0|user_42" 2100000000))
  (put refresh-answer :body (string "{\"access_token\":\"" fresh "\"}"))
  (signin/update-entry "cursor" {"expires_at" (+ (signin/now) 10)})
  (check (= fresh (provider/credential "cursor" (spec))))
  (def sent (json/decode ((last refreshes) :body)))
  (check (= "refresh_token" (sent "grant_type")))
  (check (= "KbZUR41cY7W6zRSdpSUJ7I7mLYBKOCmB" (sent "client_id")))
  (check (= "rt-9" (sent "refresh_token")))
  (def e (signin/entry "cursor"))
  (check (= fresh (e "access_token")))
  (check (= "rt-9" (e "refresh_token")) "Cursor's renewal keeps the refresh token")
  (check (= (- 2100000000 300) (e "expires_at")))
  (check (= "me@example.com" (e "email")))
  (def n (length refreshes))
  (check (= fresh (provider/credential "cursor" (spec))))
  (check (= n (length refreshes)) "a token not due is sent as it is"))

(deftest "a session Cursor ended is said, and the kept token stays"
  (def kept ((signin/entry "cursor") "access_token"))
  (put refresh-answer :body "{\"access_token\":\"\",\"shouldLogout\":true}")
  (signin/update-entry "cursor" {"expires_at" (+ (signin/now) 10)})
  (def r (try (provider/credential "cursor" (spec)) ([e] e)))
  (check (and (dictionary? r) (string/find "Cursor ended this session" (r :provider-error))) (string/format "%j" r))
  (check (= kept ((signin/entry "cursor") "access_token")))
  (check (string/find "Cursor ended this session" (or (standing) "")) "the refusal stands as a notice")
  (put refresh-answer :status 500)
  (put refresh-answer :body "nope")
  (def r2 (try (provider/credential "cursor" (spec)) ([e] e)))
  (check (and (dictionary? r2) (string/find "Cursor token refresh failed: nope" (r2 :provider-error))) (string/format "%j" r2))
  (put refresh-answer :status 200)
  (signin/update-entry "cursor" {"expires_at" (+ (signin/now) 3600)}))

(deftest "three poll errors in a row end the sign-in"
  (def saved (signin/entry "cursor"))
  (signin/save "cursor" nil)
  (each _ (range 3) (array/push poll-answers {:status 500 :body "oops"}))
  (run "login")
  (check (wait-until |(nil? (signin/waiting "cursor")) 5) "the sign-in ends")
  (check (nil? (signin/entry "cursor")))
  (check (string/find "Too many consecutive errors during Cursor auth polling" (or (standing) "")) (standing))
  (signin/save "cursor" saved))

# ---------------------------------------------------------------- the roster

(deftest "/models asks the account's roster; a refused key reads as refused"
  # GetUsableModelsResponse { models 1 { model_id 1, display_name 4, max_mode 7 } ... }
  (put roster-answer :body (b (len 0x0a (len 0x0a "gpt-5.4-high") (len 0x22 "GPT-5.4 High") 0x38 0x01)
                              (len 0x0a (len 0x0a "kimi-k3") (len 0x1a "Kimi K3 1M"))
                              (len 0x0a (len 0x0a "claude-opus-5-5"))))
  (def listing ((spec) "listing"))
  (def acct-spec (merge (spec) {"base_url" (account :url)}))
  (def [rows err] (listing "cursor" acct-spec "tok-good"))
  (check (nil? err) err)
  (check (deep= @["claude-opus-5-5" "gpt-5.4-high" "kimi-k3"] (map |($ "id") rows)))
  (check (= "GPT-5.4 High" ((rows 1) "display")))
  (check (= 1000000 ((rows 2) "context_window")) "a 1M label is a 1M window")
  (def ask (last roster-asks))
  (check (= "Bearer tok-good" (get-in ask [:headers "authorization"])))
  (check (= "application/proto" (get-in ask [:headers "content-type"])))
  (check (= "1" (get-in ask [:headers "connect-protocol-version"])))
  (check (= "" (ask :body)) "an empty GetUsableModelsRequest")
  (check (= true ((cell-fn "resolve-max-mode") "gpt-5.4-high" "gpt-5.4-high")) "the roster's max-mode marker is kept")
  (def [rows2 err2] (listing "cursor" acct-spec "tok-bad"))
  (check (nil? rows2))
  (check (= "HTTP 401 unauthenticated" err2) err2)
  (check (= "not signed in: /cursor signs in" ((listing "cursor" acct-spec "public") 1))))

# ----------------------------------------------------------------- a round

(defn target [model effort]
  (def t (provider/target {"provider" "cursor" "model" model "effort" effort}))
  (put t "key" "tok-1")
  (put t "session" "s1")
  t)

(defn appends-of [run-index]
  (filter |(= ($ :rid) ((agent :order) run-index)) (agent :appends)))

(defn client-messages [run-index] (map |(decode ($ :data)) (appends-of run-index)))

(var round-one nil)

(deftest "a round streams text and thinking, and hands its call to the turn loop"
  (def t (target "claude-opus-5-5" "high"))
  (check (not (t "unconfigured")) (string/format "%j" t))
  (def deltas @[])
  (def r (provider/stream-once t system [@{"role" "user" "content" [@{"type" "text" "text" "add one and two"}]}]
                               tools |(array/push deltas $)))
  (set round-one r)
  (def content (r "content"))
  (check (deep= @{"type" "thinking" "text" "I should add."} (content 0)) (string/format "%j" content))
  (check (deep= @{"type" "text" "text" "Adding now."} (content 1)))
  (def call (content 2))
  (check (and call (= "tool_call" (call "type")) (= "tc1" (call "id")) (= "eval" (call "name"))))
  (check (deep= @{"form" "(+ 1 2)"} (call "input")) (string/format "%j" (call "input")))
  (check (= 3 (length content)) "one call")
  (check (= "tool_use" (r "stop_reason")) "a round that ends on a call hands it on")
  (check (deep= {"input_tokens" 90 "output_tokens" 20 "cache_read" 10 "cache_write" 0} (r "usage"))
         (string/format "%j" (r "usage")))
  (check (find |(= "text" ($ "kind")) deltas) "text streamed as it came")
  (check (find |(and (= "tool_call" ($ "kind")) (= "eval" ($ "name"))) deltas))
  # the RunSSE call
  (def run-req (last (agent :runs)))
  (def h (run-req :headers))
  (check (= "Bearer tok-1" (h "authorization")))
  (check (= "application/connect+proto" (h "content-type")))
  (check (= "cli" (h "x-cursor-client-type")))
  (check (= "cli-2026.09.02-c22c1a3" (h "x-cursor-client-version")))
  (check (= "true" (h "x-ghost-mode")))
  (check (= "true" (h "x-cursor-streaming")))
  (check (= "1" (h "connect-protocol-version")))
  (def rid ((agent :order) 0))
  (check (= rid (h "x-request-id")))
  (check (= (frame (len 0x0a rid)) (run-req :body)) "the body is one frame of the BidiRequestId")
  # the appends
  (def appends (appends-of 0))
  (check (deep= (range (length appends)) (map |($ :seqno) appends)) "the appends go in sequence")
  (check (= "application/proto" (get-in appends [0 :headers "content-type"])))
  (check (= "true" (get-in appends [0 :headers "x-cursor-streaming"])) "with the run's own headers")
  (def sent (map |($ :data) appends))
  (check (index-of (len 0x1a 0x08 0x05 (len 0x12 (len 0x0a system-json))) sent) "the system blob is served")
  (check (index-of (len 0x12 0x08 0x02 (len 0x7a "e1") (len 0x5a (len 0x0a (len 0x0a (len 0x0a (len 0x0a (cell-fn "handoff-text")))))))
                   sent) "the call is answered with the handoff")
  (def context (find |(let [x (sub $ 2)] (and x (= 1 (field x 1)) (sub x 10))) (client-messages 0)))
  (check context "the request context is answered")
  (def ctx (sub (sub (sub (sub context 2) 10) 1) 1))
  (check (= "/omp/system-prompt/0.mdc" (field (sub ctx 2) 1)) "the system prompt rides as a rule")
  (check (= "eval" (field (sub ctx 7) 1)) "the tool rides as an MCP tool")
  # the run request, field by field
  (def run-msg (sub (decode (get-in appends [0 :data])) 1))
  (def requested (sub run-msg 9))
  (check (= "claude-opus-5-5-high" (field requested 1)) "a Claude sibling goes as itself")
  (def details (sub run-msg 3))
  (check (= "claude-opus-5-5-high" (field details 1)))
  (check (= "claude-opus-5-5" (field details 3)))
  (check (= (uuid-of "nodecode-cursor:s1") (field run-msg 5)) "one conversation per session")
  (def action (sub (sub (sub run-msg 2) 1) 1))
  (check (= "add one and two" (field action 1)) "the user's message is the action")
  (def state (sub run-msg 1))
  (check (deep= @[(digest system-json)] (all-of state 1)) "the system prompt is the prompt's first blob"))

(deftest "the next round carries the tool's result in the history"
  (def t (target "claude-opus-5-5" "high"))
  (def messages [@{"role" "user" "content" [@{"type" "text" "text" "add one and two"}]}
                 @{"role" "assistant" "content" (round-one "content")}
                 @{"role" "tool" "content" [@{"type" "tool_result" "id" "tc1" "name" "eval" "text" "3"}]}])
  (def r (provider/stream-once t system messages tools (fn [_])))
  (check (deep= @[@{"type" "text" "text" "Three."}] (r "content")) (string/format "%j" r))
  (check (= "end_turn" (r "stop_reason")))
  (check (= 10 (get-in r ["usage" "input_tokens"])) "input less what the cache served")
  (def run-msg (sub (decode ((first (appends-of 1)) :data)) 1))
  (check (= (b 0x12 0x00) (field run-msg 2)) "no user message: the action is a resume")
  (def state (sub run-msg 1))
  (check (= "todo-blob" (field state 3)) "the checkpoint lends what is not history")
  (def blobs (get-in (cell-fn "conversations") [(uuid-of "nodecode-cursor:s1") :blobs]))
  (defn blob [bid] (blobs (util/hex bid)))
  (def root (all-of state 1))
  (check (= 4 (length root)) "system, user, the assistant round, its result")
  (def assistant (json/decode (blob (root 2))))
  (check (= "assistant" (assistant "role")))
  (check (= "Adding now." (get-in assistant ["content" 0 "text"])))
  (check (= "tool-call" (get-in assistant ["content" 1 "type"])))
  (check (= "tc1" (get-in assistant ["content" 1 "toolCallId"])))
  (check (= "(+ 1 2)" (get-in assistant ["content" 1 "args" "form"])))
  (def result (json/decode (blob (root 3))))
  (check (= "tool" (result "role")))
  (check (= "3" (get-in result ["content" 0 "result"])))
  (check (= "eval" (get-in result ["content" 0 "toolName"])))
  (def turns (all-of state 8))
  (check (= 1 (length turns)) "one agent turn")
  (def turn (sub (decode (blob (turns 0))) 1))
  (check (= "add one and two" (field (decode (blob (field turn 1))) 1)))
  (def steps (all-of turn 2))
  (check (= 2 (length steps)) "its text and its call")
  # ConversationStep.tool_call = 2 { tool_call_id 57, mcp_tool_call 15 { args 1, result 2 } }
  (def step (sub (decode (blob (steps 1))) 2))
  (def mcp (sub step 15))
  (check (= "tc1" (field step 57)))
  (check (= "eval" (field (sub mcp 1) 1)))
  (check (= (len 0x0a (len 0x0a (len 0x0a (len 0x0a "3")))) (field mcp 2)) "the result rides the call"))

(deftest "an unknown model pair is retried once with the discovery id"
  (def detail (util/base64-encode (b 0x08 0x05 (len 0x12 (len 0x0a "Unknown model")))))
  (put agent :script
       (fn [seqno fields run]
         (when (= 1 ((member fields) 0))
           (if (= run 2)
             [[:end (string "{\"error\":{\"code\":\"not_found\",\"message\":\"x\",\"details\":[{\"type\":\"aiserver.v1.ErrorDetails\",\"value\":\"" detail "\"}]}}")]]
             [(text-delta "4") (turn-ended 5 1 0) [:end "{}"]]))))
  (def r (provider/stream-once (target "gpt-5.4" "high") system [@{"role" "user" "content" [@{"type" "text" "text" "two plus two"}]}] [] (fn [_])))
  (check (deep= @[@{"type" "text" "text" "4"}] (r "content")) (string/format "%j" r))
  (def asked (seq [i :in [2 3]]
               (let [requested (sub (sub (decode ((first (appends-of i)) :data)) 1) 9)]
                 [(field requested 1) (length (all-of requested 3))])))
  (check (deep= @[["gpt-5.4" 1] ["gpt-5.4-high" 0]] asked) (string/format "%j" asked)))

(deftest "a stream cut before the turn ended fails the round, retryably"
  (put agent :script
       (fn [seqno fields run]
         (when (= 1 ((member fields) 0))
           [(call-started "c1" (mcp-tool-call "eval" "tc1")) :close])))
  (def r (try (provider/stream-once (target "gpt-5.4" "high") system [@{"role" "user" "content" [@{"type" "text" "text" "go"}]}] [] (fn [_]))
           ([e] e)))
  (check (and (dictionary? r) (= "Cursor stream ended before turnEnded" (r :provider-error)) (r :retryable))
         (string/format "%j" r))
  (put agent :script
       (fn [seqno fields run]
         (when (= 1 ((member fields) 0))
           [[:end "{\"error\":{\"code\":\"resource_exhausted\",\"message\":\"Error\"}}"]])))
  (def r2 (try (provider/stream-once (target "gpt-5.4" "high") system [@{"role" "user" "content" [@{"type" "text" "text" "go"}]}] [] (fn [_]))
            ([e] e)))
  (check (and (dictionary? r2) (= 429 (r2 :status))) (string/format "%j" r2))
  (check (get (cell-fn "rotated") (uuid-of "nodecode-cursor:s1")) "a poisoned conversation gets a new wire id"))

(deftest "a run keeps its appends alive with a heartbeat"
  (put (cell-fn "endpoints") :heartbeat-seconds 0.05)
  (put agent :script
       (fn [seqno fields run]
         # the service answers only once a ClientHeartbeat (member 7) arrives
         (when (= 7 ((member fields) 0))
           [(text-delta "ok") (turn-ended 1 1 0) [:end "{}"]])))
  (def r (provider/stream-once (target "gpt-5.4" "high") system [@{"role" "user" "content" [@{"type" "text" "text" "go"}]}] [] (fn [_])))
  (check (deep= @[@{"type" "text" "text" "ok"}] (r "content")) (string/format "%j" r))
  (check (= (len 0x3a) (get-in (appends-of (dec (length (agent :order)))) [1 :data])) "a heartbeat is an empty ClientHeartbeat")
  (put (cell-fn "endpoints") :heartbeat-seconds 5))

(deftest "a round with no key is refused before it dials"
  (def t (target "gpt-5.4" "high"))
  (put t "key" "public")
  (def n (length (agent :runs)))
  (def r (try (provider/stream-once t system [@{"role" "user" "content" [@{"type" "text" "text" "go"}]}] [] (fn [_])) ([e] e)))
  (check (and (dictionary? r) (string/find "not signed in" (r :provider-error)) (= 401 (r :status))) (string/format "%j" r))
  (check (= n (length (agent :runs)))))

# ------------------------------------------------------------------ /cursor

(deftest "/cursor logout forgets the sign-in; typed alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (standing)) "the standing notice is cleared")
  (check (nil? (signin/entry "cursor")))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (check (string/find "not signed in" (p :text)))
  (check (string/find "/cursor login" (string/format "%j" (p :dialog))))
  (check (string/find "not one of its choices" ((run "frobnicate") :text))))

(deftest "stopping the cell takes the provider and its wire back"
  (cells/unload-cell "cursor")
  (check (nil? (get provider/registered-providers "cursor")))
  (check (nil? (get provider/dialects "cursor-agent"))))

((account :stop))
((agent :stop))
(finish)
