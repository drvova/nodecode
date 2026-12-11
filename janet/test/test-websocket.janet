# test-websocket.janet -- the WebSocket client and nodecode.ai's chat lane
# over it (upstream: test/engine/provider-websocket-test.lisp).
#
# SPDX-License-Identifier: MIT
#
# The framing is checked byte for byte; the client against small loopback
# servers; the lane against a loopback mock of nodecode.ai's gateway
# (test/ws-mock.janet): a session's next round sends only its new messages
# and the server rebuilds the very body HTTP would have sent; a turn streams
# through the socket as through HTTP; a cancel stops the answer on the
# server; and every way the socket is not there -- an upgrade refused, a
# base the server lost, a socket gone before the answer, one closed by a
# frame that leaves its stream open, one gone deaf -- still answers, on a
# fresh socket or over HTTP.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/websocket)
(import /nodecode/provider-websocket :as pws)
(import /test/ws-mock)

(def home (scratch-home "websocket"))
(each v ["NODECODE_PROVIDER" "NODECODE_MODEL" "NODECODE_API_KEY" "NODECODE_ENDPOINT" "NODECODE_WEBSOCKET"
         "HTTP_PROXY" "http_proxy" "HTTPS_PROXY" "https_proxy" "NO_PROXY" "no_proxy"]
  (os/setenv v nil))
(put organism/state :store (store/open (util/path-join home "history.jsonl")))

(defn with-lane
  "Run F with the loopback host the lane's WebSocket host and no line, base
  or down mark from before; params restored after."
  [f &opt overrides]
  (def saved (table/clone pws/params))
  (put pws/params :websocket-hosts @["127.0.0.1"])
  (merge-into pws/params (or overrides {}))
  (pws/reset)
  (defer (do (pws/reset) (table/clear pws/params) (merge-into pws/params saved))
    (f)))

(defn ws-body
  "A chat body as the completions dialect builds it: model, MESSAGES, then FIELDS."
  [messages &opt fields]
  (json/encode (merge {"model" "m" "stream" true
                       "messages" (map (fn [t] {"role" "user" "content" t}) messages)}
                      (or fields {}))))

(defn ws-round
  "BODY over M's socket as SESSION's round => the SSE text that came back,
  or nil when the socket did not take it."
  [m body &opt session]
  (def r (pws/post (m :endpoint) body {"authorization" "Bearer k"} (if (= session :none) nil (or session "s1"))))
  (when r
    (if (r :whole)
      r
      (let [out @""]
        (defer ((r :close))
          (while (def piece ((r :next))) (buffer/push out piece)))
        (string out)))))

(defn extends-of [m] (tuple ;(map |($ :extends) (ws-mock/requests m))))

# ---------------------------------------------------------------- framing

(deftest "the handshake's accept key is RFC 6455's"
  (check (= "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" (websocket/accept-key "dGhlIHNhbXBsZSBub25jZQ=="))))

(defn reader-over
  "A read function over BYTES, then EOF."
  [bytes]
  (var fed false)
  (fn [buf] (unless fed (set fed true) (buffer/push buf bytes) true)))

(deftest "client frames are masked and decode back, at every length form"
  (each n [0 5 125 126 127 300 65535 65536 70000]
    (def payload (string/repeat "x" n))
    (def f (websocket/encode-frame :text payload true))
    (check (not= 0 (band (get f 1) 0x80)) (string "mask bit set at " n))
    (when (pos? n)
      (check (not (string/find payload (string/slice f 0 (min (length f) 200))))
             (string "payload not in the clear at " n)))
    (def back (websocket/read-frame (reader-over f) @""))
    (check (and back (back :fin) (back :masked) (= 1 (back :opcode)) (= payload (string (back :payload))))
           (string "round trip at " n)))
  (def plain (websocket/encode-frame :text "hello"))
  (check (= "\x81\x05hello" (string plain)) "a server frame is unmasked"))

(deftest "fragments join into one message; a ping between them is answered"
  (def bytes (buffer (websocket/encode-frame :text "hel" false true)
                     (websocket/encode-frame :ping "p1")
                     (websocket/encode-frame :continuation "lo " false true)
                     (websocket/encode-frame :pong "p2")
                     (websocket/encode-frame :continuation "world")
                     (websocket/encode-frame :binary "\x00\x01")
                     (websocket/encode-frame :close "\x03\xe8")))
  (def written @[])
  (def pongs @[])
  (def st @{})
  (def next-message (websocket/message-reader (reader-over bytes) |(array/push written $) @""
                                              :mask true :on-pong |(array/push pongs (string $)) :state st))
  (check (= [:text "hello world"] (next-message)) "the fragments make one text message")
  (def pong (websocket/read-frame (reader-over (first written)) @""))
  (check (and (= 10 (pong :opcode)) (pong :masked) (= "p1" (string (pong :payload)))) "the ping got a masked pong with its payload")
  (check (deep= @["p2"] pongs) "a pong goes to on-pong")
  (def bin (next-message))
  (check (and (= :binary (bin 0)) (= "\x00\x01" (string (bin 1)))) "a binary message")
  (check (nil? (next-message)) "a close frame ends the messages")
  (def close (websocket/read-frame (reader-over (last written)) @""))
  (check (and (= 8 (close :opcode)) (= "\x03\xe8" (string (close :payload)))) "and is answered with a close")
  (check (= 1000 (st :close-code))))

# ------------------------------------------------------------------ client

(defn raw-server
  "A loopback server calling (HANDLE stream buf head) per connection => [port close]."
  [handle]
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (ev/go (fn [] (try (net/accept-loop server
                                      (fn [s]
                                        (def buf @"")
                                        (while (not (string/find "\r\n\r\n" buf))
                                          (unless (net/read s 65536 buf) (break)))
                                        (def i (string/find "\r\n\r\n" buf))
                                        (def head (string/slice buf 0 (or i 0)))
                                        (def rest (buffer/slice buf (if i (+ i 4) 0)))
                                        (handle s rest head)))
                   ([_] nil))))
  [port (fn [] (net/close server))])

(defn key-of [head]
  (def i (+ (string/find "sec-websocket-key: " head) (length "sec-websocket-key: ")))
  (string/slice head i (string/find "\r" head i)))

(deftest "the client's handshake, masked frames, fragments, ping and pong, close"
  (def seen @{:masked @[] :pongs @[]})
  (def [port close-server]
    (raw-server
      (fn [s buf head]
        (put seen :head head)
        (net/write s (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                             "Sec-WebSocket-Accept: " (websocket/accept-key (key-of head)) "\r\n\r\n"))
        (def read (fn [b] (net/read s 65536 b)))
        (var going true)
        (while going
          (def f (websocket/read-frame read buf))
          (if (nil? f) (set going false)
            (do
              (array/push (seen :masked) (f :masked))
              (case (f :opcode)
                1 (case (string (f :payload))
                    "frag" (net/write s (buffer (websocket/encode-frame :text "a" nil true)
                                                (websocket/encode-frame :ping "srv")
                                                (websocket/encode-frame :continuation "b")))
                    (net/write s (websocket/encode-frame :text (string "echo " (f :payload)))))
                9 (net/write s (websocket/encode-frame :pong (f :payload)))
                10 (array/push (seen :pongs) (string (f :payload)))
                8 (do (net/write s (websocket/encode-frame :close (f :payload))) (set going false))))))
        (net/close s))))
  (def pongs @[])
  (def c (websocket/connect (string "ws://127.0.0.1:" port "/v1/ws") :headers {"authorization" "Bearer k"}
                            :on-pong |(array/push pongs (string $))))
  (check (string/has-prefix? "GET /v1/ws HTTP/1.1" (seen :head)) "an upgrade GET on the path")
  (check (string/find "authorization: Bearer k" (seen :head)) "with the caller's headers")
  (check (string/find "sec-websocket-version: 13" (seen :head)))
  (websocket/send c "hi")
  (check (= [:text "echo hi"] (websocket/receive c)) "a text frame and its echo")
  (websocket/send c "frag")
  (check (= [:text "ab"] (websocket/receive c)) "a fragmented message, joined across a ping")
  (websocket/ping c "cl")
  (websocket/send c "after")
  (check (= [:text "echo after"] (websocket/receive c)))
  (check (deep= @["cl"] pongs) "our ping was answered")
  (check (deep= @["srv"] (seen :pongs)) "the server's ping was answered with its payload")
  (check (all identity (seen :masked)) "every client frame was masked")
  (websocket/close c)
  (check (= :closed (c :state)))
  (close-server))

(deftest "a refused upgrade and a handshake with no answer are errors"
  (def [port close-server]
    (raw-server (fn [s buf head]
                  (if (string/find "/silent" head)
                    (ev/sleep 5)
                    (net/write s "HTTP/1.1 403 Forbidden\r\ncontent-length: 4\r\n\r\nnope"))
                  (net/close s))))
  (def [_ e] (protect (websocket/connect (string "ws://127.0.0.1:" port "/v1/ws"))))
  (check (= 403 (e :status)) "the refusal's status")
  (check (= "nope" (e :body)) "and its body")
  (def t0 (os/clock :monotonic))
  (def [_ e2] (protect (websocket/connect (string "ws://127.0.0.1:" port "/silent") :timeout 0.3)))
  (check (string/find "no answer" (e2 :websocket-error)) "a handshake past its bound is given up")
  (check (< (- (os/clock :monotonic) t0) 2))
  (close-server))

# ---------------------------------------------------------- the chat lane

(deftest "the WebSocket is beside nodecode.ai's chat route only"
  (check (= ["wss://api.nodecode.ai/v1/ws" "/v1/chat/completions"]
            (pws/websocket-url "https://api.nodecode.ai/v1/chat/completions")) "nodecode.ai's chat route has its socket beside it")
  (check (nil? (pws/websocket-url "https://api.openai.com/v1/chat/completions")) "another host rides HTTP")
  (check (nil? (pws/websocket-url "https://api.nodecode.ai/v1/messages")) "so does another route")
  (check (nil? (pws/websocket-url "https://api.nodecode.ai/v1/chat/completions?x=1")) "and a route with a query"))

(deftest "the messages list's span skips brackets inside strings"
  (def body "{\"model\":\"m\",\"messages\":[{\"content\":\"a ] \\\" [ b\"},{\"x\":[1]}],\"tools\":[]}")
  (def [s e] (pws/messages-span body))
  (check (= "{\"content\":\"a ] \\\" [ b\"},{\"x\":[1]}" (string/slice body s e))))

(deftest "a session sends only its new messages and the server rebuilds its body"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (def big (string/repeat "a" 4000))
      (def bodies [(ws-body [big "one"]) (ws-body [big "one" "two"]) (ws-body [big "one" "two" "three"])])
      (each b bodies
        (def answer (ws-round m b))
        (check (string/find "data: [DONE]" answer) "each round's answer arrives whole, as its SSE body")
        (check (string/find "\"content\":\"hi ther\"" answer) "with its content"))
      (def seen (ws-mock/requests m))
      (check (= [nil "r1" "r2"] (extends-of m)) "the first round goes whole, each next one extends the one before")
      (check (deep= (array ;bodies) (map |($ :whole) seen)) "and the server rebuilds the very body HTTP would have sent")
      (check (< ((seen 1) :bytes) 200) "a round past the first uploads only what is new")
      (check (find |(and (= "forget" ($ :type)) (= "r1" ($ :id))) (m :seen)) "a base a later round replaced is forgotten on the server")
      (check (= 1 (m :upgrades)) "all on one socket")
      ((m :close)))))

(deftest "a body that changed beside its messages goes whole"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (ws-round m (ws-body ["one"] {"max_tokens" 10}))
      (ws-round m (ws-body ["one" "two"] {"max_tokens" 20}))
      (ws-round m (ws-body ["other"] {"max_tokens" 20}))
      (check (= [nil nil nil] (extends-of m)) "a changed field, or messages that do not continue the base, send the body whole")
      ((m :close)))))

(deftest "a round with no session is not kept on the server"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (ws-round m (ws-body ["one"]) :none)
      (ws-round m (ws-body ["one" "two"]) :none)
      (check (= [nil nil] (extends-of m)) "a side call outside a session goes whole")
      (check (empty? (m :bases)) "and asks the server to keep nothing")
      ((m :close)))))

(defn use-mock [m &opt extra]
  (mock-config home (m :url) "openai-completions" extra)
  (config/invalidate))

(defn run-prompt [text &opt seconds]
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of text)))
  [sid (r :turn_id) (turn/await-turn sid (r :turn_id) (or seconds 20))])

(deftest "a full streamed turn rides the socket: a tool round trip, the second round a delta"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (use-mock m)
      (def deltas @[])
      (def unlisten (organism/on-live (fn [p sid] (when (= "item_delta" (p "type")) (array/push deltas p)))))
      (array/push (m :script) {:text "let me compute" :tools [{:name "eval" :input {"form" "(* 6 7)"}}]})
      (array/push (m :script) {:fn (fn [req] {:text (string "the answer is 42, from "
                                                            (length (get-in req [:json "messages"])) " messages")})})
      (def [sid tid end] (run-prompt "compute"))
      (unlisten)
      (check (= "turn.completed" (end "type")) "the turn completes")
      (check (= "the answer is 42, from 4 messages" (turn/final-text sid tid)) "the second answer saw the whole conversation")
      (check (> (length deltas) 3) "its deltas streamed")
      (def tr (filter |(= "turn.tool_result" ($ "type")) (store/session-events (organism/store) sid)))
      (check (= "42" (get-in (first tr) ["payload" "result"])) "the tool ran")
      (check (= 0 (m :http)) "nothing went over HTTP")
      (check (= 1 (m :upgrades)) "both rounds on one socket")
      (check (= [nil "r1"] (extends-of m)) "the second round extends the first")
      (check (string/find "42" ((last (ws-mock/requests m)) :whole)) "the tool's result reached the model")
      ((m :close)))))

(deftest "cancel mid-stream ends the turn and stops the answer on the server"
  (with-lane
    (fn []
      (def m (ws-mock/start :hold))
      (use-mock m)
      (array/push (m :script) {:text "a long answer that will be held"})
      (def deltas @[])
      (def unlisten (organism/on-live (fn [p _] (when (= "item_delta" (p "type")) (array/push deltas p)))))
      (def sid (turn/new-session :cwd home))
      (def r (turn/submit sid (turn/content-of "hold")))
      (check (wait-until |(not (empty? deltas)) 5) "the answer started streaming")
      (unlisten)
      (check (= "accepted" ((turn/cancel sid (r :turn_id)) :status)))
      (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type")) "the turn is cancelled")
      (check (wait-until |((m :cancelled) "r1") 3) "the server was told to cancel the request")
      (def line (first (values pws/lines)))
      (check (and line (empty? (line :requests))) "the request left its line")
      (put m :mode :ok)
      (array/push (m :script) {:text "next"})
      (def [sid2 tid2 end2] (run-prompt "again"))
      (check (= "next" (turn/final-text sid2 tid2)) "the line takes the next turn")
      ((m :close)))))

(deftest "the idle watchdog cuts a socket stream that goes quiet"
  (with-lane
    (fn []
      (def m (ws-mock/start :hold))
      (use-mock m {"providers" {"mock" {"sdk" "openai-completions" "base_url" (m :url) "api_key" "k"
                                        "stream_idle_timeout_ms" 1500 "request_max_retries" 0}}})
      (array/push (m :script) {:text "held"})
      (def [sid tid end] (run-prompt "quiet" 15))
      (check (= "turn.failed" (end "type")) "the turn fails")
      (check (string/find "no bytes" (string/format "%j" end)) "on the idle deadline")
      (check (wait-until |((m :cancelled) "r1") 3) "and the request is cancelled on the server")
      ((m :close)))))

(deftest "an answer the server sends whole is a refusal the retry ladder climbs"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (use-mock m)
      (array/push (m :script) {:status 529})
      (array/push (m :script) {:text "after a retry"})
      (def events @[])
      (def t (provider/target))
      (put t "spec" (merge (t "spec") {"request_max_retries" 2}))
      (def got (provider/complete t "sys" [{"role" "user" "content" [{"type" "text" "text" "x"}]}] [] (fn [_])
                                  :on-event |(array/push events $) :session "s-whole"))
      (check (= "after a retry" (get-in got ["content" 0 "text"])))
      (check (= :retry ((first events) :kind)) "one retry")
      (check (string/find "529" ((first events) :detail)) "for the status the frame carried")
      (array/push (m :script) {:status 400 :body {"error" {"message" "bad body"}}})
      (def [_ e] (protect (provider/stream-once t "sys" [] [] (fn [_]))))
      (check (and (= 400 (e :status)) (not (e :retryable)) (string/find "bad body" (e :provider-error)))
             "a 400 answered whole fails with its message")
      (check (= 0 (m :http)))
      ((m :close)))))

(deftest "a refused upgrade answers over HTTP and is not dialled again"
  (with-lane
    (fn []
      (def m (ws-mock/start :refuse))
      (check (nil? (ws-round m (ws-body ["one"]))) "a key the socket refuses is left to HTTP")
      (check (nil? (ws-round m (ws-body ["one"]))) "and again")
      (check (= 1 (m :upgrades)) "with one upgrade asked for, never a second")
      (use-mock m)
      (array/push (m :script) {:text "over http"})
      (def [sid tid end] (run-prompt "refused"))
      (check (= "over http" (turn/final-text sid tid)) "the turn is answered over HTTP")
      (check (= [1 1] [(m :upgrades) (m :http)]))
      ((m :close)))))

(deftest "a socket that does not open is not dialled again for a while"
  (with-lane
    (fn []
      (def [port close-server] (raw-server (fn [s _ _] (net/close s))))
      (def endpoint (string "http://127.0.0.1:" port "/v1/chat/completions"))
      (check (nil? (pws/post endpoint (ws-body ["one"]) {} "s1")) "a dial that fails leaves the round to HTTP")
      (def mark (first (values pws/down)))
      (check (and (number? mark) (> mark (util/monotonic))) "the key is down for a while, not for ever")
      (close-server))))

(deftest "a base the server lost goes whole on the same socket"
  (with-lane
    (fn []
      (def m (ws-mock/start :forget))
      (ws-round m (ws-body ["one"]))
      (check (string/find "data: [DONE]" (ws-round m (ws-body ["one" "two"]))) "the round the server could not extend is answered")
      (check (deep= @[[nil nil] ["r1" true] [nil nil]]
                    (map |[($ :extends) ($ :refused)] (ws-mock/requests m))) "its extends was refused, and the body went again whole")
      (check (= 1 (m :upgrades)) "on the same socket")
      ((m :close)))))

(deftest "a socket gone before its answer goes again on a fresh one"
  (with-lane
    (fn []
      (def m (ws-mock/start :close))
      (check (string/find "data: [DONE]" (ws-round m (ws-body ["one"]))) "the round is answered")
      (check (= 2 (m :upgrades)) "on a second socket")
      (check (= 0 (m :http)) "not over HTTP")
      ((m :close)))))

(deftest "another refusal frame leaves the round to HTTP"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (array/push (m :script) {:ws-error "rate_limited"})
      (check (nil? (ws-round m (ws-body ["one"]))) "an error frame the lane does not retry is HTTP's")
      (array/push (m :script) {:ws-error "closing"})
      (check (string/find "data: [DONE]" (ws-round m (ws-body ["one"]))) "a line closing goes again on a fresh one")
      (check (= 2 (m :upgrades)))
      ((m :close)))))

(defn deaf-round [mode]
  (var out nil)
  (with-lane
    (fn []
      (def m (ws-mock/start mode))
      (def t0 (os/clock :monotonic))
      (def r (pws/post (m :endpoint) (ws-body ["one"]) {"authorization" "Bearer k"} "s1"))
      (set out [r (m :upgrades) (- (os/clock :monotonic) t0)])
      ((m :close)))
    {:quiet-seconds 0.2 :pong-seconds 0.3 :watch-seconds 0.1})
  out)

(deftest "a socket that goes deaf is closed and the round goes over HTTP"
  (def [r sockets seconds] (deaf-round :deaf))
  (check (nil? r) "a round no socket answers is left to HTTP")
  (check (= 3 sockets) "after three sockets, each found deaf by its unanswered ping and closed")
  (check (< seconds 10) "in seconds, not never"))

(deftest "a close frame closes the line though the socket stays"
  (def [r sockets seconds] (deaf-round :deaf-close))
  (check (nil? r) "a round each socket closed under is left to HTTP")
  (check (= 3 sockets) "after three sockets")
  (check (< seconds 2) "each closed at its close frame, with no ping to wait on"))

(deftest "NODECODE_WEBSOCKET=0 and a proxy in the way leave the lane to HTTP"
  (with-lane
    (fn []
      (def m (ws-mock/start))
      (os/setenv "NODECODE_WEBSOCKET" "0")
      (check (nil? (ws-round m (ws-body ["one"]))) "the socket turned off")
      (os/setenv "NODECODE_WEBSOCKET" nil)
      (os/setenv "HTTP_PROXY" "http://127.0.0.1:9")
      (check (nil? (ws-round m (ws-body ["one"]))) "a proxy for the host")
      (os/setenv "HTTP_PROXY" nil)
      (check (= 0 (m :upgrades)) "never dialled")
      (check (ws-round m (ws-body ["one"])) "and with neither, the socket")
      ((m :close)))))

(finish)
