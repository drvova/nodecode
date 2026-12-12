# stub-http.janet -- a tiny in-process HTTP server for the cell tests: it
# answers each request with what a route function returns and keeps every
# request it saw, so a test can stand in for a remote API.
#
# SPDX-License-Identifier: MIT

(import /nodecode/http)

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
    (def q (string/find "?" target))
    @{:method method :target target
      :path (if q (string/slice target 0 q) target)
      :query (if q (string/slice target (inc q)) "")
      :headers headers
      :body (string/slice buf (+ head-end 4) (+ head-end 4 want))}))

(defn reason [status]
  (get {200 "OK" 202 "Accepted" 204 "No Content" 301 "Moved Permanently" 302 "Found" 400 "Bad Request"
        401 "Unauthorized" 403 "Forbidden" 404 "Not Found" 429 "Too Many Requests" 500 "Internal Server Error"}
       status "Status"))

(defn respond
  "Write the response {:status :headers :body} to CONN and close it."
  [conn resp]
  (def body (string (or (resp :body) "")))
  (def out @"")
  (buffer/push out "HTTP/1.1 " (string (or (resp :status) 200)) " " (reason (or (resp :status) 200)) "\r\n")
  (eachp [k v] (merge {"content-length" (string (length body)) "connection" "close"} (or (resp :headers) {}))
    (when v (buffer/push out k ": " v "\r\n")))
  (buffer/push out "\r\n" body)
  (try (:write conn out) ([_] nil))
  (try (:close conn) ([_] nil)))

(defn start
  "Serve ROUTE (fn [request] response) on a free local port. Returns
  @{:url \"http://127.0.0.1:PORT\" :requests @[...] :route ... :stop (fn [])}."
  [route]
  (def srv @{:requests @[] :route route})
  (def server (net/listen "127.0.0.1" "0"))
  (def [_ port] (net/localname server))
  (put srv :url (string "http://127.0.0.1:" port))
  (put srv :port port)
  (put srv :fiber
       (ev/go (fn []
                # Closing the server ends the loop: accept raises.
                (while (def conn (try (net/accept server) ([_] nil)))
                  (ev/go (fn []
                           (def req (try (read-request conn) ([_] nil)))
                           (if req
                             (do (array/push (srv :requests) req)
                               (respond conn (try ((srv :route) req)
                                               ([e] @{:status 500 :body (string "route raised: " e)}))))
                             (try (:close conn) ([_] nil)))))))))
  (put srv :stop (fn [] (try (:close server) ([_] nil))))
  srv)

(defn query-param
  "The decoded value of NAME in the query string Q, or nil."
  [q name]
  (var res nil)
  (each part (string/split "&" q)
    (def i (string/find "=" part))
    (when (and i (= name (string/slice part 0 i)))
      (def raw (string/replace-all "+" " " (string/slice part (inc i))))
      (def out @"")
      (var k 0)
      (while (< k (length raw))
        (if (and (= 37 (raw k)) (<= (+ k 3) (length raw)))
          (do (buffer/push-byte out (scan-number (string/slice raw (inc k) (+ k 3)) 16)) (+= k 3))
          (do (buffer/push-byte out (raw k)) (++ k))))
      (set res (string out))))
  res)
