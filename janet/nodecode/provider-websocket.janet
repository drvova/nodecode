# provider-websocket.janet -- nodecode.ai's chat lane over one WebSocket.
#
# SPDX-License-Identifier: MIT
#
# Upstream: src/engine/provider-websocket.lisp.  nodecode.ai serves its API
# over one WebSocket as well as over HTTP: the same routes, each request a
# frame, each answer's SSE events frames back, many requests on one socket.
# A request may name an earlier one on the same socket in `extends' and send
# only its new messages, where HTTP sends the whole conversation every round.
#
# So a round to a host in (params :websocket-hosts) goes over the socket by
# default, and over HTTP with SSE whenever the socket is not there for it: a
# host or key that refuses the upgrade (401, 403 or 404: never again this
# process; any other failure: not for (params :down-seconds)), a dial that
# fails, a socket that closes or refuses the frame before the answer starts,
# a proxy in the way, or NODECODE_WEBSOCKET=0.
#
# `post' is the one seam: provider/stream-once asks it before its POST and
# reads what it answers -- a response whose :next yields the very SSE bytes
# the POST's body would -- through the same parser, idle watchdog, total
# deadline, cancellation and retry ladder.  A stream closed before its end
# sends `cancel', so the server stops the answer as a closed HTTP connection
# stops it.
#
# Only what is new: each session's last request that started is its base,
# kept by offsets into its body.  The next body goes as a delta when
# everything but the messages is byte-for-byte the base's and the base's
# messages are a prefix of its own, and whole otherwise.  A base the server
# no longer holds is refused as `unknown_base' and the body goes again whole.
#
# A line never waits blind: while a request waits on it, a line that left
# the open state, or that heard nothing for (params :quiet-seconds) and then
# left its ping unanswered for (params :pong-seconds), is closed, and what
# waited on it goes again on a fresh one.

(import ./util)
(import ./json)
(import ./sys)
(import ./http)
(import ./websocket)

(def params
  "Upstream's tunables: the hosts whose chat lane rides the WebSocket API,
  how long a key whose socket did not open is not dialled again, how long a
  waited-on line may be quiet before it is pinged, how long a ping may go
  unanswered, how many sessions' bases stay, how often a waited-on line is
  looked after."
  @{:websocket-hosts @["api.nodecode.ai"]
    :down-seconds 60
    :quiet-seconds 15
    :pong-seconds 10
    :bases-limit 64
    :watch-seconds 1})

(def lines "A key's (ws URL and headers) current line." @{})
(def down "A key whose socket did not open => when it is dialled again, or true: never." @{})
(def bases "A session's base: {:line :id :body :start :end :used}." @{})

(def- dial-token (ev/chan 1))
(ev/give dial-token true)

(defn- now [] (util/monotonic))

(defn- note [& parts]
  (when (os/getenv "NODECODE_PHASE_LOG") (eprint "phase: " ;parts)))

(defn disabled?
  "Whether NODECODE_WEBSOCKET turns the socket off."
  []
  (truthy? (index-of (string/ascii-lower (or (os/getenv "NODECODE_WEBSOCKET") "")) ["0" "off" "false" "no"])))

(defn websocket-url
  "[ws-url path] of the WebSocket API beside chat ENDPOINT and the frame's
  path for it, when ENDPOINT is a chat route on a host in
  (params :websocket-hosts); else nil."
  [endpoint]
  (def u (try (http/parse-url endpoint) ([_] nil)))
  (def suffix "/chat/completions")
  (when (and u
             (find |(= (string/ascii-lower $) (string/ascii-lower (u :host))) (params :websocket-hosts))
             (string/has-suffix? suffix (u :path))
             (string/has-suffix? (u :path) endpoint))
    (def i (string/find "://" endpoint))
    [(string (if (= "http" (string/ascii-lower (u :scheme))) "ws" "wss")
             (string/slice endpoint i (- (length endpoint) (length suffix)))
             "/ws")
     (u :path)]))

# ------------------------------------------------------------- the frames

(defn- push
  "Queue CHUNK (or nil) on REQUEST and move it to STATE, waking its reader."
  [request chunk &opt state]
  (when chunk (array/push (request :chunks) chunk))
  (when state (put request :state state))
  (unless (ev/full (request :signal)) (ev/give (request :signal) true)))

(defn- request-done
  "REQUEST no longer runs on LINE: it ended in STATE."
  [line request state]
  (put (line :requests) (request :id) nil)
  (when (empty? (line :requests)) (put line :idle-since (now)))
  (push request nil state))

(defn sse-text
  "One SSE event, named EVENT (or not), carrying DATA, as the bytes HTTP sends."
  [event data]
  (string (if (string? event) (string "event: " event "\n") "")
          "data: " (if (string? data) data (json/encode data)) "\n\n"))

(defn- int-or [x] (when (and (number? x) (= x (math/floor x))) x))

(defn- on-frame
  "Take one frame TEXT off LINE, on its reader fiber."
  [line text]
  (def frame (try (json/decode text) ([_] nil)))
  (when (dictionary? frame)
    (def type (frame "type"))
    (def id (frame "id"))
    (def request (when (string? id) ((line :requests) id)))
    (cond
      (= type "open") (put line :idle-seconds (or (int-or (frame "idle_secs")) (line :idle-seconds)))
      (= type "closing") (put line :closing true)
      (nil? request) nil
      (= type "start") (do (put request :status (int-or (frame "status"))) (push request nil :started))
      (= type "event") (push request (sse-text (frame "event") (frame "data")))
      (= type "end") (request-done line request :ended)
      (= type "response")
      (do (put request :status (int-or (frame "status")))
        (put request :body (let [b (frame "body")] (if (string? b) b (json/encode b))))
        (request-done line request :whole))
      (= type "error")
      (do (put request :code (let [c (get-in frame ["error" "code"])] (when (string? c) c)))
        (put request :body (let [m (get-in frame ["error" "message"])] (when (string? m) m)))
        (request-done line request :refused)))))

(defn- line-closed
  "LINE's socket is gone: a request still waiting for its start is :closed,
  one streaming ends where it stopped (the walk reads that as a cut stream)."
  [line]
  (put line :closed true)
  (def requests (values (line :requests)))
  (table/clear (line :requests))
  (each r requests (push r nil (if (= :waiting (r :state)) :closed :ended))))

(defn- watch
  "Look after LINE while a request waits on it: a socket that left the open
  state or left a ping unanswered is closed now, its requests with it; one
  quiet too long is pinged."
  [line]
  (unless (line :closed)
    (def client (line :client))
    (def pinged (line :pinged))
    (cond
      (or (not= :open (client :state))
          (and pinged (> (- (now) pinged) (params :pong-seconds))))
      (do (note "ws gone state=" (client :state) (if pinged " unanswered ping" ""))
        (line-closed line)
        (websocket/sever client))
      (and (nil? pinged) (> (- (now) (line :heard)) (params :quiet-seconds)))
      (do (put line :pinged (now))
        (try (websocket/ping client) ([_] nil))))))

(defn- ensure-watch
  "A fiber looking after LINE every (params :watch-seconds) while requests
  run on it."
  [line]
  (unless (line :watching)
    (put line :watching true)
    (ev/go (fn []
             (defer (put line :watching false)
               (while (and (not (line :closed)) (not (empty? (line :requests))))
                 (ev/sleep (params :watch-seconds))
                 (watch line)))))))

(defn- send-text
  "Send TEXT, one JSON frame, on LINE => true when it went."
  [line text]
  (and (not (line :closed))
       (try (do (websocket/send (line :client) text) true) ([_] false))))

# -------------------------------------------------------------- the lines

(defn- dial
  "Open a line to URL with HEADERS => the line, or nil with KEY marked down."
  [key url headers]
  (def line @{:requests @{} :next-id 0 :closing false :closed false
              :idle-seconds 60 :idle-since (now) :heard (now) :pinged nil})
  (def [ok v] (try [true (websocket/connect url :headers headers
                                            :on-pong (fn [_] (put line :heard (now)) (put line :pinged nil)))]
                ([e] [false e])))
  (if ok
    (do
      (put line :client v)
      (ev/go (fn []
               (while (def m (websocket/receive v))
                 (put line :heard (now))
                 (when (= :text (m 0)) (try (on-frame line (m 1)) ([_] nil))))
               (line-closed line)
               (websocket/sever v)))
      line)
    (let [status (when (dictionary? v) (v :status))]
      (note "ws down status=" status " " url " "
            (util/truncate (if (dictionary? v) (or (v :websocket-refused) (v :websocket-error)) v) 160))
      (put down key (if (index-of status [401 403 404]) true (+ (now) (params :down-seconds))))
      nil)))

(defn- usable?
  "Whether LINE takes a new request: open, not closing, not about to be
  closed idle by the server, and with room."
  [line]
  (and line
       (not (line :closed))
       (not (line :closing))
       (let [running (length (line :requests))]
         (and (< running 16)
              (or (pos? running)
                  (< (- (now) (line :idle-since)) (- (line :idle-seconds) 5)))))))

(defn- line-for
  "KEY's line to take a request on: the current one while it is usable and
  FRESH is false, else a new one => the line, or nil when none opens."
  [key url headers fresh]
  (ev/take dial-token)
  (defer (ev/give dial-token true)
    (def d (down key))
    (def current (lines key))
    (cond
      (= d true) nil
      (and d (< (now) d)) nil
      (and (not fresh) (usable? current)) current
      (do
        (put down key nil)
        (when (and current (empty? (current :requests)))
          (websocket/sever (current :client)))
        (def line (dial key url headers))
        (put lines key line)
        line))))

(defn close-lines
  "Sever every line and forget every base."
  []
  (def ls (values lines))
  (table/clear lines)
  (table/clear bases)
  (each l ls (websocket/close (l :client))))

(defn reset
  "No line, no base and nothing marked down."
  []
  (close-lines)
  (table/clear down))

# ---------------------------------------------------- only what is new

(defn messages-span
  "[start end] of the top-level messages list's inside in BODY: START just
  past its [, END at its ]; or nil."
  [body]
  # A quote inside a JSON string is escaped, so the key's bytes occur
  # unescaped only as a key; the body's keys are sorted, and none before
  # messages holds such a key.
  (def key "\"messages\":[")
  (when-let [s (string/find key body)]
    (def start (+ s (length key)))
    (var depth 1)
    (var in-string false)
    (var escaped false)
    (var result nil)
    (var i start)
    (def n (length body))
    (while (and (nil? result) (< i n))
      (def c (get body i))
      (cond
        escaped (set escaped false)
        in-string (case c 92 (set escaped true) 34 (set in-string false))
        (case c
          34 (set in-string true)
          91 (++ depth) 123 (++ depth)
          93 (when (zero? (-- depth)) (set result [start i]))
          125 (when (zero? (-- depth)) (set result [start i]))))
      (++ i))
    result))

(defn delta
  "The body that extends BASE to BODY, whose messages list's inside is
  START to END: only its new messages; or nil when BODY differs from the
  base elsewhere or does not continue its messages."
  [base body start end]
  (def old (base :body))
  (def os (base :start))
  (def oe (base :end))
  (when (and (= (string/slice body 0 start) (string/slice old 0 os))
             (= (string/slice body end) (string/slice old oe))
             (<= (- oe os) (- end start))
             (= (string/slice body start (+ start (- oe os))) (string/slice old os oe)))
    (var new-start (+ start (- oe os)))
    (var ok true)
    # past the base's last message, the comma before the first new one
    (cond
      (= new-start end) nil
      (and (> oe os) (= 44 (get body new-start))) (++ new-start)
      (= oe os) nil
      (set ok false))
    (when ok (string "{\"messages\":[" (string/slice body new-start end) "]}"))))

(defn request-frame
  "The request frame for BODY (JSON text) as request ID on PATH."
  [id path body &named extends keep]
  (string "{\"type\":\"request\",\"id\":" (json/encode id) ",\"path\":" (json/encode path)
          (if extends (string ",\"extends\":" (json/encode extends)) "")
          (if keep "" ",\"keep\":false")
          ",\"body\":" body "}"))

(defn- note-base
  "SESSION's next body extends request ID on LINE.  The base it replaces on
  the same line is forgotten there."
  [session line id body span]
  (when (and session span)
    (def old (bases session))
    (put bases session @{:line line :id id :body body :start (span 0) :end (span 1) :used (now)})
    (when (> (length bases) (params :bases-limit))
      (def oldest (first (sort-by |((bases $) :used) (keys bases))))
      (put bases oldest nil))
    (when (and old (= (old :line) line) (not= (old :id) id))
      (send-text line (string "{\"type\":\"forget\",\"id\":" (json/encode (old :id)) "}")))))

# ------------------------------------------- the answer as the walk reads it

(defn- close-request
  "REQUEST's reader is done with it: one not at its end is cancelled on the
  server."
  [request]
  (unless (request :reader-closed)
    (put request :reader-closed true)
    (def line (request :line))
    (unless (index-of (request :state) [:ended :closed])
      (send-text line (string "{\"type\":\"cancel\",\"id\":" (json/encode (request :id)) "}"))
      (put (line :requests) (request :id) nil))))

(defn- next-chunk
  "The next SSE bytes of REQUEST's answer, or nil at its end."
  [request]
  (var out nil)
  (var going true)
  (while going
    (cond
      (not (empty? (request :chunks)))
      (do (set out (first (request :chunks)))
        (array/remove (request :chunks) 0)
        (set going false))
      (index-of (request :state) [:ended :closed]) (set going false)
      # a park the watchdog, the deadline and a cancel all end
      (ev/take (request :signal))))
  out)

(defn- start
  "Send BODY on LINE and wait for its answer to start => the request, in the
  state it reached."
  [line body &named extends keep path]
  (put line :next-id (inc (line :next-id)))
  (def id (string "r" (line :next-id)))
  (def request @{:id id :line line :chunks @[] :signal (ev/chan 1) :state :waiting})
  (put (line :requests) id request)
  (ensure-watch line)
  (def [ok e] (try (do
                     (unless (send-text line (request-frame id path body :extends extends :keep keep))
                       (request-done line request :closed))
                     (while (= :waiting (request :state)) (ev/take (request :signal)))
                     [true nil])
                ([err] [false err])))
  (unless ok
    # A deadline or a cancel while it waited: the server stops it.
    (close-request request)
    (error e))
  request)

(defn- stream-of
  "REQUEST's answer as provider/stream-once reads an HTTP response."
  [request]
  @{:status 200
    :headers @{"content-type" "text/event-stream"}
    :next (fn [] (next-chunk request))
    :close (fn [] (close-request request))})

(defn- answer
  "The response for REQUEST, whose answer started, after it became SESSION's
  base: its stream, or a non-200 start as a refusal."
  [session line request body span]
  (note-base session line (request :id) body span)
  (if (= 200 (request :status))
    (stream-of request)
    (do (close-request request)
      @{:status (request :status) :headers @{} :body "non-200 response" :whole true})))

(defn post
  "The answer to BODY (JSON text) as provider/stream-once reads a POST's,
  over the WebSocket API beside ENDPOINT => a response table, or nil when it
  does not go that way and HTTP takes it.  A streamed answer is
  {:status :headers :next :close}; one answered whole (a refusal) is
  {:status :headers :body :whole true}."
  [endpoint body headers session]
  (def wu (websocket-url endpoint))
  (when (and wu (not (disabled?))
             (let [u (http/parse-url endpoint)] (nil? (http/proxy-for (u :host) (u :tls)))))
    (def [url path] wu)
    (def hs @{})
    (eachp [k v] (or headers {})
      (unless (= "content-type" (string/ascii-lower (string k))) (put hs (string/ascii-lower (string k)) v)))
    (def key (string url " " (util/hex (sys/sha256 (json/encode hs)))))
    (def span (messages-span body))
    (var fresh false)
    (var whole false)
    (var result nil)
    (var attempt 0)
    (while (< attempt 3)
      (++ attempt)
      (def line (line-for key url hs fresh))
      (unless line (break))
      (def base (when (and session span (not whole)) (bases session)))
      (def d (when (and base (= (base :line) line)) (delta base body (span 0) (span 1))))
      (def request (start line (or d body) :extends (when d (base :id)) :keep (truthy? session) :path path))
      (note "ws " (request :state) " " (request :id) " req-bytes=" (length (or d body))
            (if d (string " extends=" (base :id)) ""))
      (case (request :state)
        :started (do (set result (answer session line request body span)) (break))
        :ended (do (set result (answer session line request body span)) (break))
        :whole (do (set result @{:status (request :status)
                                 :headers @{"content-type" "application/json"}
                                 :body (or (request :body) "") :whole true})
                 (break))
        :refused (cond
                   (index-of (request :code) ["unknown_base" "extends_path"]) (set whole true)
                   (= "closing" (request :code)) (set fresh true)
                   (break))
        # the socket went before the answer started: a fresh one, whole
        :closed (do (set fresh true) (set whole true))))
    result))
