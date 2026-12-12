# channel-mock.janet -- loopback mocks of chat platforms for the channel
# tests: a JSON-over-HTTP server whose answers a handler computes (the
# Telegram Bot API, Slack's Web API, Discord's REST), and beside it a
# WebSocket endpoint a test drives frame by frame (Slack's Socket Mode,
# Discord's Gateway).
#
# SPDX-License-Identifier: MIT

(import /nodecode/json)
(import /nodecode/websocket)

(defn- read-request [stream buf]
  (var idx nil)
  (while (nil? (set idx (string/find "\r\n\r\n" buf)))
    (unless (net/read stream 65536 buf) (break)))
  (when idx
    (def head (string/slice buf 0 idx))
    (def rest (buffer/slice buf (+ idx 4)))
    (buffer/clear buf) (buffer/push buf rest)
    (def ls (string/split "\r\n" head))
    (def [method target] (string/split " " (first ls)))
    (def headers @{})
    (each l (slice ls 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    (def q (string/find "?" target))
    @{:method method :target target :path (if q (string/slice target 0 q) target)
      :query (if q (string/slice target (inc q)) "") :headers headers}))

(defn- serve-socket
  "Upgrade STREAM and hand the test a socket: :send pushes a JSON frame to
  the client, :frames collects what the client sends, :close drops it,
  :close-with sends a close frame carrying a code first; :request is the
  upgrade request (its :path and :query)."
  [m stream buf key req]
  (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                            "Sec-WebSocket-Accept: " (websocket/accept-key key) "\r\n\r\n"))
  (net/flush stream)
  (def lock (ev/chan 1))
  (ev/give lock true)
  (defn write [bytes]
    (ev/take lock)
    (defer (ev/give lock true) (net/write stream bytes) (net/flush stream)))
  (def sock @{:frames @[] :open true
              :send (fn [obj] (try (write (websocket/encode-frame :text (json/encode obj))) ([_] nil)))
              :close (fn [] (try (net/close stream) ([_] nil)))
              :close-with (fn [code]
                            (try (write (websocket/encode-frame :close (buffer/push-byte @"" (brshift code 8) (band code 255))))
                              ([_] nil))
                            (try (net/close stream) ([_] nil)))
              :request req})
  (array/push (m :sockets) sock)
  (when-let [f (m :on-socket)] (f sock))
  (def next-message (websocket/message-reader (fn [b] (net/read stream 65536 b)) write buf))
  (while (def msg (try (next-message) ([_] nil)))
    (def frame (try (json/decode (string (msg 1))) ([_] nil)))
    (when frame (array/push (sock :frames) frame)))
  (put sock :open false))

(defn multipart-parts
  "BODY, a multipart/form-data body under CONTENT-TYPE, as its parts in
  order: [NAME VALUE], VALUE the text of a field or {:filename :type
  :content} of a file; nil for any other body."
  [content-type body]
  (when-let [at (and (string? content-type) (string/find "boundary=" content-type))]
    (def boundary (string "--" (string/slice content-type (+ at 9))))
    (def out @[])
    (each piece (slice (string/split boundary body) 1)
      (when-let [split (string/find "\r\n\r\n" piece)]
        (def head (string/slice piece 0 split))
        (def content (string/slice piece (+ split 4) (max (+ split 4) (- (length piece) 2))))
        (def name (when-let [i (string/find "name=\"" head)] (string/slice head (+ i 6) (string/find "\"" head (+ i 6)))))
        (def filename (when-let [i (string/find "filename=\"" head)] (string/slice head (+ i 10) (string/find "\"" head (+ i 10)))))
        (def type (when-let [i (string/find "Content-Type: " head)] (string/trim (string/slice head (+ i 14)))))
        (when name (array/push out [name (if filename @{:filename filename :type type :content content} content)]))))
    out))

(defn part
  "The value of REQ's multipart part NAME, or nil."
  [req name]
  (when-let [p (find |(= name ($ 0)) (or (req :parts) []))] (p 1)))

(defn start
  "Start a mock on 127.0.0.1. HANDLER, (fn [req] [status body headers]),
  answers every HTTP request -- REQ carries :method :path :query :headers
  :body and :json, the body decoded -- and BODY, unless a string, is sent as
  JSON. A request with a WebSocket key opens a socket (see serve-socket).
  Returns {:port :url :requests :sockets :close}."
  [handler]
  (def m @{:requests @[] :sockets @[] :streams @[]})
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (defn serve [stream]
    (array/push (m :streams) stream)
    (defer (try (net/close stream) ([_] nil))
      (def buf @"")
      (when-let [req (read-request stream buf)]
        (if-let [key ((req :headers) "sec-websocket-key")]
          (serve-socket m stream buf key req)
          (do
            (def len (or (scan-number (or ((req :headers) "content-length") "0")) 0))
            (while (< (length buf) len) (unless (net/read stream 65536 buf) (break)))
            (put req :body (string buf))
            (put req :json (try (json/decode (string buf)) ([_] nil)))
            (put req :parts (multipart-parts ((req :headers) "content-type") (string buf)))
            (array/push (m :requests) req)
            (def [status body headers] (try (handler req) ([e] [500 @{"error" (string e)}])))
            (def text (if (or (string? body) (buffer? body)) (string body) (json/encode body)))
            (net/write stream (string "HTTP/1.1 " status " X\r\ncontent-type: application/json\r\ncontent-length: "
                                      (length text) "\r\nconnection: close\r\n"
                                      (string/join (seq [[k v] :pairs (or headers {})] (string k ": " v "\r\n")))
                                      "\r\n" text))
            (net/flush stream))))))
  (ev/go (fn [] (try (net/accept-loop server serve) ([_] nil))))
  (merge-into m {:port port :url (string "http://127.0.0.1:" port)
                 :close (fn []
                          (try (net/close server) ([_] nil))
                          (each s (m :streams) (try (net/close s) ([_] nil))))})
  m)

(defn calls
  "The requests M took whose path ends with SUFFIX."
  [m suffix]
  (filter |(string/has-suffix? suffix ($ :path)) (m :requests)))
