# http-mock.janet -- a plain HTTP server on 127.0.0.1 for tests that stand
# in for nodecode.ai: its account API, its gate and its release host.
#
# SPDX-License-Identifier: MIT

(import /nodecode/json)

(defn- read-request [stream]
  (def buf @"")
  (var idx nil)
  (while (nil? (set idx (string/find "\r\n\r\n" buf)))
    (unless (net/read stream 65536 buf) (break)))
  (when idx
    (def lines (string/split "\r\n" (string/slice buf 0 idx)))
    (def [method path] (string/split " " (first lines)))
    (def headers @{})
    (each l (slice lines 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    (def len (or (scan-number (or (headers "content-length") "0")) 0))
    (def body (buffer/slice buf (+ idx 4)))
    (while (< (length body) len) (unless (net/read stream 65536 body) (break)))
    (def body (string body))
    {:method method :path path :headers headers :body body
     :json (try (json/decode body) ([_] nil))}))

(defn start
  "Serve HANDLER, a function of a request ({:method :path :headers :body
  :json}) answering [STATUS BODY] or [STATUS BODY HEADERS], BODY a string
  or a value sent as JSON, HEADERS a table of extra response headers.
  => @{:url :requests :close}."
  [handler]
  (def requests @[])
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (ev/go (fn []
           (net/accept-loop server
                            (fn [stream]
                              (defer (net/close stream)
                                (when-let [req (read-request stream)]
                                  (array/push requests req)
                                  (def [status body extra] (handler req))
                                  (def text (if (bytes? body) body (json/encode body)))
                                  (def more (string/join (seq [[k v] :pairs (or extra {})] (string k ": " v "\r\n")) ""))
                                  (net/write stream (string "HTTP/1.1 " status " X\r\ncontent-length: " (length text)
                                                            "\r\n" more "connection: close\r\n\r\n" text))))))))
  @{:url (string "http://127.0.0.1:" port) :requests requests :close (fn [] (net/close server))})
