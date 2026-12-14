# http.janet -- HTTP/1.1 client: TLS, CONNECT proxies, chunked bodies,
# streaming reads, deadlines.  All socket I/O runs on Janet's event loop;
# TLS is computed by the native module over memory BIOs (see native/ncsys.c).
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./sys)

# -------------------------------------------------------------------- urls

(def- url-peg
  (peg/compile
    ~{:scheme (<- (+ "https" "http" "wss" "ws"))
      :userinfo (* (<- (some (if-not (set "@/") 1))) "@")
      :host (+ (* "[" (<- (some (if-not "]" 1))) "]") (<- (some (if-not (set ":/?#") 1))))
      :port (* ":" (<- :d+))
      :main (* :scheme "://" (? :userinfo) :host (? :port) (<- (any 1)))}))

(defn parse-url
  "{:scheme :host :port :path :userinfo} of URL, or an error."
  [url]
  (def m (peg/match url-peg url))
  (unless m (error (string "bad URL: " url)))
  (def scheme (m 0))
  (def has-user (and (> (length m) 3) (string/find "@" (string/slice url 0 (+ (length scheme) 3 (length (m 1)) 1)))))
  (def [userinfo host rest-parts]
    (if has-user [(m 1) (m 2) (slice m 3)] [nil (m 1) (slice m 2)]))
  (def [port path]
    (if (= 2 (length rest-parts)) [(scan-number (rest-parts 0)) (rest-parts 1)] [nil (rest-parts 0)]))
  (def tls (or (= scheme "https") (= scheme "wss")))
  {:scheme scheme :host host :userinfo userinfo :tls tls
   :port (or port (if tls 443 80))
   :path (if (or (= path "") (string/has-prefix? "?" path)) (string "/" path) path)})

# ------------------------------------------------------------------- proxy

(defn- ipv4 [s]
  (def parts (string/split "." s))
  (when (= 4 (length parts))
    (def ns (map scan-number parts))
    (when (all |(and $ (<= 0 $ 255)) ns)
      (reduce (fn [a b] (+ (* a 256) b)) 0 ns))))

(defn- no-proxy-match? [host pattern]
  (def p (string/trim pattern))
  (cond
    (= p "") false
    (= p "*") true
    (string/find "/" p)
    (let [[net bits] (string/split "/" p)
          h (ipv4 host) n (ipv4 net) b (scan-number bits)]
      (and h n b (let [div (math/pow 2 (- 32 b))]
                   (= (math/floor (/ h div)) (math/floor (/ n div))))))
    (string/has-prefix? "*." p) (string/has-suffix? (string/slice p 1) host)
    (string/has-prefix? "." p) (or (string/has-suffix? p host) (= host (string/slice p 1)))
    (or (= host p) (string/has-suffix? (string "." p) host))))

(defn proxy-for
  "The proxy URL to reach HOST through, or nil."
  [host tls]
  (def proxy (if tls
               (or (os/getenv "HTTPS_PROXY") (os/getenv "https_proxy"))
               (or (os/getenv "HTTP_PROXY") (os/getenv "http_proxy"))))
  (def no (or (os/getenv "NO_PROXY") (os/getenv "no_proxy") ""))
  (when (and proxy (not (util/blank? proxy))
             (not (some |(no-proxy-match? host $) (string/split "," no))))
    proxy))

# -------------------------------------------------------------- transports

(var- tls-ctx nil)
(defn- ctx []
  (unless tls-ctx (set tls-ctx (sys/tls-context (os/getenv "NODECODE_CA_FILE"))))
  tls-ctx)

(defn- write-lock
  "A function running a thunk with SOCK's writes to itself: two fibers
  writing one stream at once lose a write (a WebSocket's reader answers a
  ping while a request goes out)."
  []
  (def token (ev/chan 1))
  (ev/give token true)
  (fn [thunk]
    (ev/take token)
    (defer (ev/give token true) (thunk))))

(defn- plain-transport [sock]
  (def locked (write-lock))
  @{:read (fn [buf] (net/read sock 65536 buf))
    :write (fn [data] (locked (fn [] (net/write sock data) (net/flush sock))))
    :close (fn [] (net/close sock))
    :sock sock})

(defn- tls-transport
  "Wrap SOCK in TLS for HOST, running the handshake."
  [sock host]
  (def conn (sys/tls-client (ctx) host))
  (def locked (write-lock))
  (defn flush []
    (locked (fn [] (when-let [out (sys/tls-take conn)] (net/write sock out) (net/flush sock)))))
  (defn pump []
    (def chunk (net/read sock 65536))
    (if chunk (sys/tls-feed conn chunk) (sys/tls-eof conn))
    chunk)
  (var done false)
  (while (not done)
    (def r (sys/tls-handshake conn))
    (flush)
    (if (= r :done) (set done true)
      (unless (pump) (error (string "tls: " host " closed the connection during the handshake")))))
  @{:read (fn [buf]
            (var result nil)
            (var going true)
            (while going
              (def r (sys/tls-read conn buf))
              (cond
                (buffer? r) (do (set result r) (set going false))
                (= r :closed) (set going false)
                (do (flush) (unless (pump) (set going false)))))
            result)
    :write (fn [data] (sys/tls-write conn data) (flush))
    :close (fn [] (try (do (sys/tls-close conn) (flush)) ([_] nil)) (net/close sock))
    :peer (fn [] (sys/tls-peer-facts conn))
    :sock sock})

(defn read-head
  "Read from TRANSPORT until a blank line. Returns [head-text leftover-buffer]."
  [transport]
  (def buf @"")
  (var idx nil)
  (while (nil? (set idx (string/find "\r\n\r\n" buf)))
    (unless ((transport :read) buf) (error "connection closed before the response head"))
    (when (> (length buf) 1048576) (error "response head too large")))
  [(string/slice buf 0 idx) (buffer/slice buf (+ idx 4))])

(defn percent-decoded
  "TEXT with each %XX escape read back as its byte: a proxy URL's userinfo
  as its credentials (srt's sandbox proxy names its user in base64, its =
  escaped)."
  [text]
  (def out @"")
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def c (text i))
    (def v (when (and (= c (chr "%")) (< (+ i 2) n))
             (scan-number (string/slice text (inc i) (+ i 3)) 16)))
    (if v
      (do (buffer/push-byte out v) (+= i 3))
      (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn- socks5-tunnel
  "Open SOCK, a connection to a SOCKS5 proxy P, as a tunnel to HOST:PORT
  (RFC 1928; RFC 1929 username and password when P carries userinfo)."
  [sock p host port]
  (def raw (plain-transport sock))
  (defn read-n [n]
    (def buf @"")
    (while (< (length buf) n)
      (unless (net/read sock (- n (length buf)) buf) (error "socks5: the proxy closed the connection")))
    buf)
  (def auth (when (p :userinfo) (percent-decoded (p :userinfo))))
  ((raw :write) (if auth (string "\x05\x02\x00\x02") (string "\x05\x01\x00")))
  (def method ((read-n 2) 1))
  (case method
    0 nil
    2 (let [[u pw] (let [i (string/find ":" auth)] (if i [(string/slice auth 0 i) (string/slice auth (inc i))] [auth ""]))]
        ((raw :write) (string (buffer/push-byte @"" 1 (length u)) u (buffer/push-byte @"" (length pw)) pw))
        (unless (zero? ((read-n 2) 1)) (error "socks5: the proxy refused the username and password")))
    (error "socks5: the proxy accepts no method this client offers"))
  (def req (buffer/push-byte @"" 5 1 0 3 (length host)))
  (buffer/push req host)
  (buffer/push-byte req (band (brshift port 8) 255) (band port 255))
  ((raw :write) req)
  (def head (read-n 4))
  (unless (zero? (head 1)) (error (string "socks5: the proxy refused CONNECT to " host ":" port " (reply " (head 1) ")")))
  (case (head 3)
    1 (read-n 6)
    4 (read-n 18)
    3 (read-n (+ 2 ((read-n 1) 0)))
    (error "socks5: a reply this client cannot read")))

(defn- connect-tunnel
  "SOCK, a connection to the http proxy P, as a CONNECT tunnel to U's origin."
  [sock p u]
  (def raw (plain-transport sock))
  (def auth (when (p :userinfo)
              (string "Proxy-Authorization: Basic " (util/base64-encode (percent-decoded (p :userinfo))) "\r\n")))
  ((raw :write) (string "CONNECT " (u :host) ":" (u :port) " HTTP/1.1\r\nHost: "
                        (u :host) ":" (u :port) "\r\n" (or auth "") "\r\n"))
  (def [head _] (read-head raw))
  (def status (scan-number (get (string/split " " (util/first-line head)) 1 "0")))
  (unless (= status 200)
    (net/close sock)
    (error (string "proxy refused CONNECT to " (u :host) ": " (util/first-line head)))))

(defn connect
  "A transport to the URL's origin: through PROXY (a provider's own,
  http:// or socks5://) when given, else through the proxy the environment
  names for it. TLS is verified end to end either way."
  [u &opt proxy]
  # The environment's proxy carries https only, as before; a provider's own
  # carries both.
  (def proxy (if (util/blank? proxy) (when (u :tls) (proxy-for (u :host) true)) proxy))
  (def scheme (when proxy (when-let [i (string/find "://" proxy)] (string/ascii-lower (string/slice proxy 0 i)))))
  (def socks (and scheme (string/has-prefix? "socks5" scheme)))
  # The proxy's own address, read as an http URL whatever its scheme.
  (def p (when proxy (parse-url (string "http://" (if scheme (string/slice proxy (+ 3 (string/find "://" proxy))) proxy)))))
  (cond
    socks
    (let [sock (util/connect (p :host) (p :port) :stream)]
      (socks5-tunnel sock p (u :host) (u :port))
      (if (u :tls) (tls-transport sock (u :host)) (plain-transport sock)))
    (and p (u :tls))
    (let [sock (util/connect (p :host) (p :port) :stream)]
      (connect-tunnel sock p u)
      (tls-transport sock (u :host)))
    # A plain http origin through an http proxy: the request names the
    # whole URL (the absolute form) to the proxy itself.
    p (let [sock (util/connect (p :host) (p :port) :stream)]
        (merge (plain-transport sock)
               {:absolute true
                :proxy-auth (when (p :userinfo) (string "Basic " (util/base64-encode (percent-decoded (p :userinfo)))))}))
    (let [sock (util/connect (u :host) (u :port) :stream)]
      (if (u :tls) (tls-transport sock (u :host)) (plain-transport sock)))))

# ---------------------------------------------------------------- requests

(defn parse-head
  "{:status :reason :headers} of a response HEAD (headers keyed lower-case)."
  [head]
  (def ls (string/split "\r\n" head))
  (def status-line (first ls))
  (def parts (string/split " " status-line))
  (def headers @{})
  (each l (slice ls 1)
    (when-let [i (string/find ":" l)]
      (def k (string/ascii-lower (string/trim (string/slice l 0 i))))
      (def v (string/trim (string/slice l (inc i))))
      (put headers k (if (headers k) (string (headers k) ", " v) v))))
  {:status (scan-number (get parts 1 "0")) :reason (string/join (slice parts 2) " ") :headers headers})

(defn- body-reader
  "A function returning the next piece of the decoded body, or nil at its end."
  [transport headers leftover]
  (def te (string/ascii-lower (or (headers "transfer-encoding") "")))
  (def cl (when-let [v (headers "content-length")] (scan-number v)))
  (def buf leftover)
  (defn fill [] ((transport :read) buf))
  (cond
    (string/find "chunked" te)
    (do
      (var state :size)
      (var remaining 0)
      (fn []
        (var out nil)
        (while (and (nil? out) (not= state :done))
          (case state
            :size
            (if-let [i (string/find "\r\n" buf)]
              (let [line (string/slice buf 0 i)
                    size (scan-number (first (string/split ";" line)) 16)]
                (buffer/blit (buffer) buf 0 0 0)
                (def rest (buffer/slice buf (+ i 2)))
                (buffer/clear buf) (buffer/push buf rest)
                (if (or (nil? size) (zero? size))
                  (set state :done)
                  (do (set remaining size) (set state :data))))
              (unless (fill) (set state :done)))
            :data
            (if (pos? (length buf))
              (let [n (min remaining (length buf))
                    piece (buffer/slice buf 0 n)
                    rest (buffer/slice buf n)]
                (buffer/clear buf) (buffer/push buf rest)
                (-= remaining n)
                (when (zero? remaining) (set state :crlf))
                (set out piece))
              (unless (fill) (set state :done)))
            :crlf
            (if (>= (length buf) 2)
              (let [rest (buffer/slice buf 2)]
                (buffer/clear buf) (buffer/push buf rest)
                (set state :size))
              (unless (fill) (set state :done)))))
        out))
    cl
    (do
      (var remaining cl)
      (fn []
        (cond
          (<= remaining 0) nil
          (pos? (length buf))
          (let [n (min remaining (length buf))
                piece (buffer/slice buf 0 n)
                rest (buffer/slice buf n)]
            (buffer/clear buf) (buffer/push buf rest)
            (-= remaining n)
            piece)
          (if (fill) (let [n (min remaining (length buf))
                           piece (buffer/slice buf 0 n)
                           rest (buffer/slice buf n)]
                       (buffer/clear buf) (buffer/push buf rest)
                       (-= remaining n)
                       piece)
            (do (set remaining 0) nil)))))
    (do
      (var ended false)
      (fn []
        (cond
          ended nil
          (pos? (length buf)) (let [piece (buffer/slice buf)] (buffer/clear buf) piece)
          (if (fill)
            (let [piece (buffer/slice buf)] (buffer/clear buf) piece)
            (do (set ended true) nil)))))))

(defn open
  "Send a request and read the response head. Returns a response table:
  {:status :headers :next (fn [] piece-or-nil) :close (fn [])}.
  REQ: {:method :url :headers :body :proxy}; :method defaults to POST when
  there is a body, GET when not; :proxy, a provider's own proxy URL,
  outranks the environment's."
  [req]
  (def u (parse-url (req :url)))
  (def transport (connect u (req :proxy)))
  (def body (req :body))
  (def head @"")
  # A request that carries a body and names no method is a POST: a
  # provider's round is built as {:url :headers :body}, and a GET with a body
  # is refused by every provider (405), a mock accepting it was no proof.
  (def method (or (req :method) (if body "POST" "GET")))
  (buffer/push head method " " (if (transport :absolute) (req :url) (u :path)) " HTTP/1.1\r\n")
  (when-let [a (transport :proxy-auth)] (buffer/push head "proxy-authorization: " a "\r\n"))
  (def hs @{"host" (if (or (= (u :port) 443) (= (u :port) 80)) (u :host) (string (u :host) ":" (u :port)))
            "user-agent" "nodecode-janet"
            "accept-encoding" "identity"
            "connection" "close"})
  (when body (put hs "content-length" (string (length body))))
  (eachp [k v] (or (req :headers) {}) (put hs (string/ascii-lower (string k)) v))
  (eachp [k v] hs (when v (buffer/push head k ": " (string v) "\r\n")))
  (buffer/push head "\r\n")
  (when body (buffer/push head body))
  ((transport :write) head)
  (def [head-text leftover] (read-head transport))
  (def r (parse-head head-text))
  (def next-piece (body-reader transport (r :headers) leftover))
  (merge @{:transport transport
           :next next-piece
           :close (fn [] ((transport :close)))}
         r))

(defn peer-facts
  "What RESP's TLS session says of itself and its peer: {:version :group
  :subject :issuer :not-before :not-after :fingerprint} (tls/peer-facts),
  nil for a plain connection."
  [resp]
  (when-let [f (get-in resp [:transport :peer])] (f)))

(defn read-all [resp]
  (def out @"")
  (while (def piece ((resp :next))) (buffer/push out piece))
  ((resp :close))
  out)

(defn request
  "Send REQ and read the whole response: {:status :headers :body}.
  :timeout (seconds) bounds the whole exchange."
  [req]
  (defn go []
    (def resp (open req))
    (def body (read-all resp))
    {:status (resp :status) :headers (resp :headers) :body (string body)})
  (if-let [t (req :timeout)] (ev/with-deadline t (go)) (go)))

# --------------------------------------------------------------------- SSE

(defn sse-parser
  "A function fed raw body pieces that calls ON-EVENT with {:event :data}
  for every complete server-sent event."
  [on-event]
  (def buf @"")
  (var ev-name nil)
  (def data @[])
  (fn [piece]
    (buffer/push buf piece)
    (var nl nil)
    (while (set nl (string/find "\n" buf))
      (var line (string/slice buf 0 nl))
      (def rest (buffer/slice buf (inc nl)))
      (buffer/clear buf) (buffer/push buf rest)
      (when (string/has-suffix? "\r" line) (set line (string/slice line 0 -2)))
      (cond
        (= line "")
        (when (or ev-name (not (empty? data)))
          (on-event {:event ev-name :data (string/join data "\n")})
          (set ev-name nil)
          (array/clear data))
        (string/has-prefix? ":" line) nil
        (let [i (string/find ":" line)
              field (if i (string/slice line 0 i) line)
              value (if i (let [v (string/slice line (inc i))] (if (string/has-prefix? " " v) (string/slice v 1) v)) "")]
          (case field
            "event" (set ev-name value)
            "data" (array/push data value)
            nil))))))

(defn stream-sse
  "Open REQ and call ON-EVENT for each server-sent event as it arrives.
  Returns the response status and headers; a non-2xx response's body is
  read whole and returned as :body instead of being parsed."
  [req on-event]
  (def resp (open req))
  (if (not (<= 200 (resp :status) 299))
    (let [body (read-all resp)]
      {:status (resp :status) :headers (resp :headers) :body (string body)})
    (do
      (def feed (sse-parser on-event))
      (defer ((resp :close))
        (while (def piece ((resp :next))) (feed piece))
        (feed "\n\n"))
      {:status (resp :status) :headers (resp :headers)})))
