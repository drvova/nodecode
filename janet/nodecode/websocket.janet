# websocket.janet -- WebSocket (RFC 6455): the framing both ends share and
# a client.
#
# SPDX-License-Identifier: MIT
#
# The framing (the handshake's accept key, frames, masked or not,
# fragmented messages, ping/pong, close) is the gateway's server side's as
# well as the client's.  The client rides http.janet's transports, so it
# speaks ws:// and wss:// (TLS over memory BIOs), through a CONNECT proxy
# when the environment names one for the host.  Its handshake (the dial,
# TLS, the upgrade's answer) is bounded by `handshake-seconds`, as
# upstream's src/lib/dial.lisp bounds websocket-driver's.

(import ./util)
(import ./sys)
(import ./http)

(def guid "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")

(def handshake-seconds
  "How long a client's handshake -- the dial, TLS, the upgrade's answer --
  may take before it is given up as unanswered."
  10)

(def max-message-bytes
  "The largest message (all its fragments) a reader takes."
  (* 256 1024 1024))

(def opcodes {:continuation 0 :text 1 :binary 2 :close 8 :ping 9 :pong 10})

(defn accept-key
  "The Sec-WebSocket-Accept answering Sec-WebSocket-Key KEY."
  [key]
  (util/base64-encode (sys/sha1 (string key guid))))

# --------------------------------------------------------------- frames

(defn encode-frame
  "One frame of OPCODE (a number or a key of `opcodes`) carrying PAYLOAD,
  masked with a fresh random key when MASK (as every client frame must be),
  final unless MORE (a fragment with more to come)."
  [opcode payload &opt mask more]
  (def op (if (keyword? opcode) (opcodes opcode) opcode))
  (def payload (or payload ""))
  (def n (length payload))
  (def mbit (if mask 0x80 0))
  (def out (buffer/push-byte @"" (bor (if more 0 0x80) op)))
  (cond
    (< n 126) (buffer/push-byte out (bor mbit n))
    (< n 65536) (buffer/push-byte out (bor mbit 126) (brshift n 8) (band n 255))
    (do (buffer/push-byte out (bor mbit 127))
      (for i 0 8 (buffer/push-byte out (band (math/floor (/ n (math/pow 256 (- 7 i)))) 255)))))
  (if mask
    (let [k (sys/random-bytes 4)
          start (length out)]
      (buffer/push out k payload)
      (for i 0 n
        (def j (+ start 4 i))
        (put out j (bxor (get out j) (get k (% i 4))))))
    (buffer/push out payload))
  out)

(defn read-frame
  "The next frame off BUF, calling (READ BUF) to append more bytes (nil at
  EOF) => {:fin :opcode :masked :payload}, payload unmasked, or nil at EOF."
  [read buf]
  (defn need [n]
    (var ok true)
    (while (and ok (< (length buf) n)) (unless (read buf) (set ok false)))
    ok)
  (when (need 2)
    (def b0 (get buf 0))
    (def b1 (get buf 1))
    (def masked (not= 0 (band b1 0x80)))
    (def code (band b1 0x7F))
    (var len code)
    (var off 2)
    (var ok true)
    (when (= code 126)
      (set ok (need 4))
      (when ok (set len (+ (* 256 (get buf 2)) (get buf 3))) (set off 4)))
    (when (= code 127)
      (set ok (need 10))
      (when ok (set len (reduce (fn [a i] (+ (* a 256) (get buf (+ 2 i)))) 0 (range 8))) (set off 10)))
    (when (and ok (> len max-message-bytes)) (error (string "websocket: a frame of " len " bytes")))
    (def mask-off off)
    (when masked (+= off 4))
    (when (and ok (need (+ off len)))
      (def payload (buffer/slice buf off (+ off len)))
      (when masked
        (for i 0 len (put payload i (bxor (get payload i) (get buf (+ mask-off (% i 4)))))))
      (def rest (buffer/slice buf (+ off len)))
      (buffer/clear buf)
      (buffer/push buf rest)
      {:fin (not= 0 (band b0 0x80)) :opcode (band b0 0x0F) :masked masked :payload payload})))

(defn message-reader
  "A function returning the next data message off a WebSocket as
  [:text string] or [:binary buffer], or nil once it closed (a close frame,
  answered, or EOF).  Fragments are joined; control frames between them are
  handled: a ping is answered with a pong carrying its payload, a pong goes
  to ON-PONG.  READ appends bytes to BUF (nil at EOF); WRITE sends bytes;
  MASK masks what it sends (a client).  STATE, a table, gets :close-sent
  and :close-code."
  [read write buf &named mask on-pong state]
  (def state (or state @{}))
  (fn []
    (var msg nil)
    (var done false)
    (var kind nil)
    (def acc @"")
    (while (not done)
      (def f (read-frame read buf))
      (if (nil? f)
        (set done true)
        (case (f :opcode)
          8 (let [p (f :payload)]
              (put state :close-code (when (>= (length p) 2) (+ (* 256 (get p 0)) (get p 1))))
              (unless (state :close-sent)
                (put state :close-sent true)
                (try (write (encode-frame :close (if (>= (length p) 2) (buffer/slice p 0 2) "") mask)) ([_] nil)))
              (set done true))
          9 (try (write (encode-frame :pong (f :payload) mask)) ([_] nil))
          10 (when on-pong (on-pong (f :payload)))
          (do
            (when (index-of (f :opcode) [1 2]) (set kind (if (= 1 (f :opcode)) :text :binary)) (buffer/clear acc))
            (buffer/push acc (f :payload))
            (when (> (length acc) max-message-bytes) (error "websocket: message too large"))
            (when (f :fin)
              (set msg [(or kind :binary) (if (= kind :text) (string acc) (buffer/slice acc))])
              (set done true))))))
    msg))

# --------------------------------------------------------------- client

(defn- refusal-body [transport head-rest headers]
  (def cl (when-let [v (headers "content-length")] (scan-number v)))
  (def buf head-rest)
  (try
    (ev/with-deadline 2
      (while (and cl (< (length buf) (min cl 65536)) ((transport :read) buf))))
    ([_] nil))
  (string (buffer/slice buf 0 (min (length buf) (or cl (length buf)) 65536))))

(defn connect
  "Open a WebSocket to URL (ws:// or wss://), with HEADERS (a table) on the
  upgrade => a client table for `send`, `receive`, `ping`, `close`, `sever`.
  An upgrade the server refuses raises {:websocket-refused text :status n
  :body text}; a handshake past `handshake-seconds` raises
  {:websocket-error \"the WebSocket handshake had no answer in Ns\"}.
  ON-PONG is called with each pong's payload."
  [url &named headers on-pong timeout]
  (def u (http/parse-url url))
  (var transport nil)
  (def key (util/base64-encode (sys/random-bytes 16)))
  (defn handshake []
    (set transport (http/connect u))
    (def head @"")
    (buffer/push head "GET " (u :path) " HTTP/1.1\r\n")
    (def hs @{"host" (if (or (= (u :port) 443) (= (u :port) 80)) (u :host) (string (u :host) ":" (u :port)))
              "upgrade" "websocket"
              "connection" "Upgrade"
              "sec-websocket-key" key
              "sec-websocket-version" "13"
              "user-agent" "nodecode-janet"})
    (eachp [k v] (or headers {}) (put hs (string/ascii-lower (string k)) v))
    (eachp [k v] hs (when v (buffer/push head k ": " (string v) "\r\n")))
    (buffer/push head "\r\n")
    ((transport :write) head)
    (def [head-text rest] (http/read-head transport))
    (def r (http/parse-head head-text))
    (unless (= 101 (r :status))
      (def body (refusal-body transport rest (r :headers)))
      (error {:websocket-refused (string "the WebSocket upgrade was refused, response code: " (r :status))
              :status (r :status) :body body}))
    (unless (= (accept-key key) (get-in r [:headers "sec-websocket-accept"]))
      (error {:websocket-error "the WebSocket upgrade answered with a wrong Sec-WebSocket-Accept"}))
    rest)
  (def secs (or timeout handshake-seconds))
  (def [ok v] (try [true (ev/with-deadline secs (handshake))] ([e] [false e])))
  (unless ok
    (when transport (try ((transport :close)) ([_] nil)))
    (if (and (dictionary? v) (or (v :websocket-refused) (v :websocket-error)))
      (error v)
      (error {:websocket-error (if (= v "deadline expired")
                                 (string "the WebSocket handshake had no answer in " secs "s")
                                 (string "websocket: " v))})))
  (def state @{:state :open :close-sent false})
  (def t transport)
  (def write (fn [bytes] ((t :write) bytes)))
  (put state :next (message-reader (t :read) write v :mask true :on-pong on-pong :state state))
  (merge-into state {:transport t :write write :url url})
  state)

(defn send
  "Send TEXT on client C as one text frame (OPCODE overrides: :binary, :ping ...)."
  [c data &opt opcode]
  (unless (= :open (c :state)) (error {:websocket-error "websocket: not open"}))
  ((c :write) (encode-frame (or opcode :text) data true)))

(defn ping
  "Send a ping on C carrying PAYLOAD."
  [c &opt payload]
  (send c (or payload "") :ping))

(defn receive
  "The next data message on C, [:text s] or [:binary b], or nil once C closed."
  [c]
  (def m (try ((c :next)) ([_] nil)))
  (unless m (put c :state :closed))
  m)

(defn sever
  "Close C's socket at once, with no closing handshake."
  [c]
  (put c :state :closed)
  (try (((c :transport) :close)) ([_] nil)))

(defn close
  "Close C: a close frame (CODE, default 1000), then its socket."
  [c &opt code]
  (when (and (= :open (c :state)) (not (c :close-sent)))
    (put c :close-sent true)
    (def n (or code 1000))
    (try ((c :write) (encode-frame :close (buffer/push-byte @"" (brshift n 8) (band n 255)) true)) ([_] nil)))
  (sever c))
