# ws-mock.janet -- a loopback mock of nodecode.ai's gateway for tests: its
# /v1/ws protocol (request frames answered as start/event/end frames, bases
# kept and extended, forget and cancel), and /v1/chat/completions over HTTP
# with SSE beside it.
#
# SPDX-License-Identifier: MIT
#
# MODE says how its socket behaves:
#   :ok         answers every request
#   :refuse     refuses the upgrade (403)
#   :forget     loses the first base a request extends
#   :close      drops the first socket a request comes on
#   :hold       streams the answer's first events, then waits (for cancel)
#   :deaf       takes the upgrade, then reads and answers nothing, pings included
#   :deaf-close as :deaf, but answers the first frame with a close frame
#               and still keeps the socket open
# The script is mock.janet's: a queue of replies, each request pops one
# ({:text ...}, {:tools ...}, {:status n :body ...} answered whole,
# {:ws-error code} as an error frame, {:fn (fn [req] reply)}).

(import /nodecode/json)
(import /nodecode/websocket)
(import /test/mock)

(defn- read-head [stream buf]
  (var idx nil)
  (while (nil? (set idx (string/find "\r\n\r\n" buf)))
    (unless (net/read stream 65536 buf) (break)))
  (when idx
    (def head (string/slice buf 0 idx))
    (def rest (buffer/slice buf (+ idx 4)))
    (buffer/clear buf) (buffer/push buf rest)
    (def ls (string/split "\r\n" head))
    (def headers @{})
    (each l (slice ls 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    {:path (get (string/split " " (first ls)) 1) :headers headers}))

(defn- extend
  "DELTA laid over BASE, its messages appended, as the gateway's own extend."
  [base delta]
  (def out (merge base))
  (eachp [k v] delta
    (put out k (if (= k "messages") (array/concat @[] (base k) v) v)))
  out)

(defn- pop-reply [m req]
  (def script (m :script))
  (var reply (if (empty? script) {:text "hi there"} (first script)))
  (unless (empty? script) (array/remove script 0))
  (if (reply :fn) ((reply :fn) req) reply))

(defn- note [m & entry] (array/push (m :seen) (table ;entry)))

(defn- serve-request [m conn frame text]
  (def send (conn :send))
  (def id (frame "id"))
  (def extends (frame "extends"))
  (def base (when extends ((m :bases) extends)))
  (cond
    (and extends (or (nil? base) (and (= :forget (m :mode)) (not (m :tricked)))))
    (do (put m :tricked true)
      (note m :type "request" :id id :extends extends :bytes (length text) :refused true)
      (send {"type" "error" "id" id "error" {"code" "unknown_base" "message" "gone"}}))
    (and (= :close (m :mode)) (not (m :tricked)))
    (do (put m :tricked true)
      (note m :type "request" :id id :bytes (length text) :refused true)
      (net/close (conn :stream)))
    (do
      (def whole (if base (extend base (frame "body")) (frame "body")))
      (def keep (frame "keep"))
      (unless (= false keep) (put (m :bases) id whole))
      (note m :type "request" :id id :extends extends :bytes (length text) :whole (json/encode whole)
            :keep (not= false keep))
      (def reply (pop-reply m {:dialect "openai-completions" :json whole :body (json/encode whole)}))
      (cond
        (reply :status)
        (send {"type" "response" "id" id "status" (reply :status)
               "body" (or (reply :body) {"error" {"message" (string "mock error " (reply :status))}})})
        (reply :ws-error)
        (send {"type" "error" "id" id "error" {"code" (reply :ws-error) "message" "refused"}})
        (do
          (send {"type" "start" "id" id "status" (or (reply :start-status) 200)})
          (def evs (mock/events "openai-completions" reply))
          (def hold (= :hold (m :mode)))
          # :hold streams the first two events, then waits for a cancel
          (each [name data] (if hold (slice evs 0 2) evs)
            (when (reply :chunk-delay) (ev/sleep (reply :chunk-delay)))
            (send {"type" "event" "id" id "event" name "data" data}))
          (if hold
            (let [deadline (+ (os/clock :monotonic) 10)]
              (while (and (not ((m :cancelled) id)) (< (os/clock :monotonic) deadline)) (ev/sleep 0.02)))
            (send {"type" "end" "id" id})))))))

(defn- serve-deaf [m stream buf close-frame]
  (def read (fn [b] (net/read stream 65536 b)))
  (var first-frame true)
  (while (websocket/read-frame read buf)
    (when (and close-frame first-frame)
      (net/write stream (buffer/push-byte @"" 0x88 2 3 232))
      (net/flush stream))
    (set first-frame false))
  (ev/sleep 30))

(defn- serve-socket [m stream buf key]
  (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                            "Sec-WebSocket-Accept: " (websocket/accept-key key) "\r\n\r\n"))
  (net/flush stream)
  (case (m :mode)
    :deaf (serve-deaf m stream buf false)
    :deaf-close (serve-deaf m stream buf true)
    (do
      (def token (ev/chan 1))
      (ev/give token true)
      (defn write [bytes]
        (ev/take token)
        (defer (ev/give token true) (net/write stream bytes) (net/flush stream)))
      (def conn @{:stream stream
                  :send (fn [obj] (try (write (websocket/encode-frame :text (json/encode obj))) ([_] nil)))})
      ((conn :send) {"type" "open" "idle_secs" 60})
      (def next-message (websocket/message-reader (fn [b] (net/read stream 65536 b)) write buf))
      (while (def msg (try (next-message) ([_] nil)))
        (def text (string (msg 1)))
        (def frame (try (json/decode text) ([_] nil)))
        (when (dictionary? frame)
          (if (= "request" (frame "type"))
            (ev/go (fn [] (try (serve-request m conn frame text) ([e f] (debug/stacktrace f e "ws-mock: ")))))
            (do (when (= "cancel" (frame "type")) (put (m :cancelled) (frame "id") true))
              (note m :type (frame "type") :id (frame "id")))))))))

(defn- serve-http [m stream buf head]
  (put m :http (inc (m :http)))
  (def len (or (scan-number (or ((head :headers) "content-length") "0")) 0))
  (while (< (length buf) len) (unless (net/read stream 65536 buf) (break)))
  (def parsed (try (json/decode (string buf)) ([_] nil)))
  (array/push (m :http-requests) parsed)
  (def reply (pop-reply m {:dialect "openai-completions" :json parsed :body (string buf)}))
  (net/write stream "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\nconnection: close\r\n\r\n")
  (each [name data] (mock/events "openai-completions" reply)
    (net/write stream (string "data: " (if (string? data) data (json/encode data)) "\n\n")))
  (net/flush stream))

(defn start
  "Start the mock gateway on 127.0.0.1 in MODE. Returns its state table:
  :port :url :endpoint :script :seen :upgrades :http :bases :close."
  [&opt mode]
  (def m @{:mode (or mode :ok) :script @[] :seen @[] :upgrades 0 :http 0 :http-requests @[]
           :bases @{} :cancelled @{} :tricked false :streams @[]})
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (defn handler [stream]
    (array/push (m :streams) stream)
    (defer (try (net/close stream) ([_] nil))
      (def buf @"")
      (when-let [head (read-head stream buf)]
        (def key ((head :headers) "sec-websocket-key"))
        (cond
          (and key (string/has-suffix? "/ws" (head :path)))
          (do (put m :upgrades (inc (m :upgrades)))
            (if (= :refuse (m :mode))
              (let [body `{"error":{"code":"websocket_paid_only"}}`]
                (net/write stream (string "HTTP/1.1 403 Forbidden\r\ncontent-type: application/json\r\ncontent-length: "
                                          (length body) "\r\nconnection: close\r\n\r\n" body)))
              (serve-socket m stream buf key)))
          (serve-http m stream buf head)))))
  (ev/go (fn [] (try (net/accept-loop server handler) ([_] nil))))
  (merge-into m {:port port
                 :url (string "http://127.0.0.1:" port "/v1")
                 :endpoint (string "http://127.0.0.1:" port "/v1/chat/completions")
                 :close (fn []
                          (try (net/close server) ([_] nil))
                          (each s (m :streams) (try (net/close s) ([_] nil))))})
  m)

(defn requests
  "The request frames M took, in order."
  [m]
  (filter |(= "request" ($ :type)) (m :seen)))
