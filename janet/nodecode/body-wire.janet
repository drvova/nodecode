# body-wire.janet -- a provider request's body sent as a delta to an
# endpoint whose relay keeps the bodies it forwarded.
#
# SPDX-License-Identifier: MIT
#
# Upstream: engine/provider.lisp's body wire.  A conversation's next request
# repeats the one before it but for what the round added; over a slow,
# distant link that repeat is most of the first token's wait.  A relay
# beside the server keeps the bodies it forwarded by SHA-256 and says so on
# every response (X-Body-Delta); to an endpoint that said so, a body goes as
# a delta (delta.janet, the request log's encoding) against the one its
# session sent before.  Every body still arrives whole at the server,
# checked against its hash.  A relay that no longer holds the base
# (restarted, or past its budget) answers 412, and the body goes again
# against nothing, which rebuilds from the delta alone.  Live-only: after a
# restart the first body goes against nothing.

(import ./util)
(import ./delta)

(def state
  "The endpoints (scheme://authority) whose responses said they take deltas,
  and each session's last body there: session -> [sha octets stamp]."
  @{:endpoints @{} :sent @{} :limit 32})

(defn connection-key
  "ENDPOINT's scheme://authority."
  [endpoint]
  (def start (string/find "://" endpoint))
  (if start
    (string/slice endpoint 0 (or (string/find "/" endpoint (+ start 3)) (length endpoint)))
    endpoint))

(defn delta-endpoint? [url] (truthy? (get-in state [:endpoints (connection-key url)])))

(defn wire
  "REQ (a request table with :url :body :headers) as it goes for SESSION: the
  JSON as it is, or, to an endpoint that takes deltas, the delta against
  SESSION's last body there -- against nothing when WHOLE or there is none --
  with the headers naming its base and the hash of the body it rebuilds."
  [req session &opt whole]
  (if (delta-endpoint? (req :url))
    (let [body (let [b (req :body)] (if (string? b) b (string b)))
          base (when (and (not whole) session) (get-in state [:sent session]))]
      (merge req {:body (delta/encode (if base (base 1) "") body)
                  :headers (merge (or (req :headers) {})
                                  {"content-type" "application/octet-stream"
                                   "x-body-delta" (if base (base 0) "empty")
                                   "x-body-sha256" (util/sha256-hex body)})}))
    req))

(defn note
  "After REQ's endpoint answered with HEADERS: when they say it takes
  deltas, mark it so, and keep REQ's body as SESSION's base there."
  [req session headers]
  (when (get headers "x-body-delta")
    (put-in state [:endpoints (connection-key (req :url))] true)
    (when session
      (def body (let [b (req :body)] (if (string? b) b (string b))))
      (put-in state [:sent session] [(util/sha256-hex body) body (os/clock :monotonic)])
      (def sent (state :sent))
      (when (> (length sent) (state :limit))
        (put sent (first (sort-by |((sent $) 2) (keys sent))) nil)))))

(defn post
  "REQ sent with SEND (a function of the request, answering {:status
  :headers ...}) over the body wire for SESSION: a 412 from an endpoint
  that takes deltas sends it again against nothing."
  [req session send]
  (var resp (send (wire req session)))
  (when (and (= 412 (resp :status)) (delta-endpoint? (req :url)))
    (set resp (send (wire req session true))))
  (note req session (or (resp :headers) {}))
  resp)
