# test-link.janet -- the link cell, ported from the cells hub's
# rooms/nodecode-link tests: the built binary keeps a line to a fake relay
# this file serves on loopback, and every browser request comes down that
# line as the relay would hand it on -- the pairing page and its ask, the
# operator's allow and deny, the cookie, the replay against the gateway, the
# page's socket bridged without the token, a browser removed and cut off,
# the line dropped and dialled again as itself, a refused secret, a relay
# nothing answers, and the QR code against the hub's known answers.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/client)
(import /nodecode/websocket)
(import /nodecode/cells)
(import /nodecode/gateway)
(import /nodecode/evolve)
(import /test/mock)
(import /test/http-mock)
(import /nodecode/organism)
(import /nodecode/paths)

# ------------------------------------------------------------- the relay

(def inbox "[conn kind message] for every message a line sends the relay." (ev/chan 1000))
(def relay-conns @[])
(def relay-plan
  "How the relay answers a hello: :welcome with these members, or :refuse WHY."
  @{:answer :welcome
    :members {"machine" "m-line" "secret" "s3cret" "origin" "https://m-line.example.test"
              "address" "https://archlinux-4p8a94.nodecode.ai"}})

(defn relay-send
  "Send MESSAGE (a string: text; a buffer: binary) to the machine on CONN."
  [conn message]
  (net/write (conn :stream) (websocket/encode-frame (if (string? message) :text :binary) message)))

(defn relay-json [conn o] (relay-send conn (json/encode o)))

(defn read-head [stream]
  (def buf @"")
  (while (and (not (string/find "\r\n\r\n" buf)) (net/read stream 4096 buf)))
  (def i (string/find "\r\n\r\n" buf))
  (def lines (string/split "\r\n" (string/slice buf 0 i)))
  [lines (buffer/slice buf (+ i 4))])

(defn relay-handler [stream]
  (def [lines rest] (read-head stream))
  (def target ((string/split " " (first lines)) 1))
  (def headers (tabseq [l :in (slice lines 1) :let [j (string/find ":" l)] :when j]
                 (string/ascii-lower (string/slice l 0 j)) (string/trim (string/slice l (inc j)))))
  (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                            "Sec-WebSocket-Accept: " (websocket/accept-key (headers "sec-websocket-key")) "\r\n\r\n"))
  (def q (string/find "?" target))
  (def conn @{:stream stream :query (if q (string/slice target (inc q)) "")})
  (array/push relay-conns conn)
  (def next-message (websocket/message-reader (fn [b] (net/read stream 65536 b)) (fn [b] (net/write stream b)) rest))
  (forever
    (def m (try (next-message) ([_] nil)))
    (unless m (put conn :closed true) (break))
    (def [kind message] m)
    (def o (when (= kind :text) (try (json/decode message) ([_] nil))))
    (when (and o (= "hello" (o "t")))
      (put conn :hello o)
      (if (= :refuse (relay-plan :answer))
        (relay-json conn {"t" "refused" "why" (relay-plan :why)})
        (relay-json conn (merge {"t" "welcome"} (relay-plan :members)))))
    (ev/give inbox [conn kind message]))
  (try (net/close stream) ([_] nil)))

(def relay-server (net/listen "127.0.0.1" 0))
(def relay-port ((net/localname relay-server) 1))
(def relay-fiber
  (ev/go (fn [] (try (forever (def s (net/accept relay-server)) (ev/go (fn [] (relay-handler s))))
                  ([_] nil)))))
(def relay-url (string "ws://127.0.0.1:" relay-port "/line"))

(defn heard
  "The next [conn kind message] the relay took, waiting up to SECONDS; nil when none."
  [&opt seconds]
  (try (ev/with-deadline (or seconds 10) (ev/take inbox)) ([_] nil)))

(def held @[])

(defn frame-head
  "A data frame's first five bytes: stream ID, FLAGS."
  [id flags]
  (buffer/push-byte @"" (band (brshift id 24) 255) (band (brshift id 16) 255) (band (brshift id 8) 255)
                    (band id 255) flags))

(defn heard-hello
  "The next hello a line sends the relay, skipping pings: [conn kind message], or nil."
  [&opt seconds]
  (def deadline (+ (os/clock :monotonic) (or seconds 15)))
  (var out nil)
  (while (and (nil? out) (< (os/clock :monotonic) deadline))
    (def h (heard (- deadline (os/clock :monotonic))))
    (when (nil? h) (break))
    (def o (when (= :text (h 1)) (try (json/decode (h 2)) ([_] nil))))
    (when (and o (= "hello" (o "t"))) (set out h)))
  out)

(defn frame-stream [f] (+ (* (f 0) 16777216) (* (f 1) 65536) (* (f 2) 256) (f 3)))

(defn read-back [[conn kind message]]
  (if (= kind :text)
    (let [o (json/decode message)] [:control (o "s") o])
    [:data (frame-stream message) (get message 4) (buffer/slice message 5)]))

(defn next-on
  "The next frame the machine sent on stream ID: [:control id object] or
  [:data id flags bytes], or nil."
  [id &opt seconds]
  (if-let [i (find-index |(= id ($ 1)) held)]
    (let [f (held i)] (array/remove held i) f)
    (do
      (def deadline (+ (os/clock :monotonic) (or seconds 30)))
      (var out nil)
      (while (and (nil? out) (< (os/clock :monotonic) deadline))
        (def h (heard (- deadline (os/clock :monotonic))))
        (when h
          (def f (read-back h))
          (if (= id (f 1)) (set out f) (array/push held f))))
      out)))

(def line-of "The relay's side of the current line." @{:conn nil})

(var next-stream 100)

(defn link-request
  "METHOD PATH from a browser down the line => {:status :headers :body}.
  HEADERS a table, BODY a string, IP and PLACE as the relay names them."
  [method path &named headers body ip place]
  (def conn (line-of :conn))
  (def id (++ next-stream))
  (relay-json conn {"t" "open" "s" id "kind" "http" "method" method "path" path
                    "headers" (seq [[k v] :pairs (or headers {})] [k v])
                    "ip" (or ip "203.0.113.1") "place" (or place "Zagreb, HR")})
  (when body
    (relay-send conn (buffer/push (frame-head id 0) body)))
  (relay-json conn {"t" "end" "s" id})
  (def head (next-on id))
  (def out @{:status nil :headers @{} :body @""})
  (when (and head (= :control (head 0)))
    (def o (head 2))
    (if (= "head" (o "t"))
      (do (put out :status (o "status"))
        (each [k v] (o "headers") (put (out :headers) (string/ascii-lower k) v))
        (forever
          (def f (next-on id))
          (cond (nil? f) (break)
                (= :data (f 0)) (buffer/push (out :body) (f 3))
                (break))))
      (put out :reset (o "why"))))
  (put out :body (string (out :body)))
  out)

(defn link-socket
  "Open the page's socket down the line => [status id]."
  [headers]
  (def id (++ next-stream))
  (relay-json (line-of :conn) {"t" "open" "s" id "kind" "ws" "method" "GET" "path" "/gateway"
                               "headers" (seq [[k v] :pairs headers] [k v]) "ip" "203.0.113.1" "place" ""})
  (def head (next-on id))
  [(get-in head [2 "status"]) id])

(defn link-message
  "The next whole WebSocket message the machine sent on stream ID, decoded."
  [id]
  (def acc @"")
  (var out nil)
  (while (nil? out)
    (def f (next-on id))
    (if (and f (= :data (f 0)))
      (do (buffer/push acc (f 3))
        (when (zero? (band 2 (f 2))) (set out (json/decode acc))))
      (set out (or (and f (f 2)) :none))))
  out)

(defn link-say [id text]
  (relay-send (line-of :conn) (buffer/push (frame-head id 1) text)))

# ------------------------------------------------------------- the machine

# ------------------------------------------------------------- the account

(def told "[path authorization facts] for every machine-update the account took." @[])
(def account-plan @{:status 200})
(def account
  (http-mock/start
    (fn [req]
      (if (and (= "POST" (req :method)) (string/has-prefix? "/api/link/" (req :path)))
        (do (array/push told [(req :path) (get-in req [:headers "authorization"]) (req :json)])
          [(account-plan :status) {"name" "test-box" "address" "https://m-line.example.test"}])
        [404 {"error" "no route"}]))))

(def home (scratch-home "link"))
(def m (mock/start))
(def self (bin))
(def store-path (util/path-join home "history.jsonl"))
(mock-config home (m :url) "anthropic" {"link" {"relay" relay-url}})
# This home was linked to an account: its link's id and secret are kept.
(spit (util/path-join home "auth.json") (json/encode {"machine_link" {"request" "lk-1" "poll" "pl-1"}}))
(def env {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" "" "HOSTNAME" "test-box"
          "NODECODE_ACCOUNT_URL" (account :url)})

(defn nc [& args] (util/run [;self ;args] :env env))

(def serve-proc (os/spawn [;self "serve" "--store" store-path] :pe (merge (os/environ) env {:out :pipe :err :pipe})))
(def port (serving-port store-path))
(def token (util/trim (slurp (util/path-join home "operator-token"))))

(defn http
  "METHOD PATH on the gateway with the operator's Bearer (unless BARE)."
  [method path &named body bare]
  (def s (net/connect "127.0.0.1" port))
  (def head @"")
  (buffer/push head method " " path " HTTP/1.1\r\nHost: 127.0.0.1:" port "\r\nConnection: close\r\n")
  (unless bare (buffer/push head "Authorization: Bearer " token "\r\n"))
  (when body (buffer/push head "Content-Length: " (string (length body)) "\r\n"))
  (buffer/push head "\r\n")
  (when body (buffer/push head body))
  (net/write s head)
  (def buf @"")
  (try (ev/with-deadline 30 (while (net/read s 65536 buf))) ([_] nil))
  (net/close s)
  (def i (or (string/find "\r\n\r\n" buf) (length buf)))
  (def body-text (string/slice buf (min (length buf) (+ i 4))))
  [(scan-number (get (string/split " " (string/slice buf 0 i)) 1 "0"))
   (try (json/decode body-text) ([_] body-text))])

(defn link-api [&opt query]
  (def [status v] (http (if query "POST" "GET") (string "/api/link" (if query (string "?" query) ""))))
  (assert (= 200 status) (string/format "/api/link%s answered %d %j" (if query (string "?" query) "") status v))
  v)

(defn slash [line]
  (def [status v] (http "POST" "/api/gateway/slash" :body (json/encode {"line" line})))
  (if (= 200 status) (v "text") (string/format "%d %j" status v)))

(def own-origin {"origin" "https://m-line.example.test"})
(def phone "Mozilla/5.0 (Linux; Android 15) AppleWebKit/537.36 Chrome/140.0 Mobile Safari/537.36")
(defn cookie-header [c] {"cookie" (string "__Host-link=" c)})

# ------------------------------------------------------------------ tests

(deftest "nodecode add link loads it, off: nothing is dialled"
  (check (zero? ((nc "add" "web") :code)))
  (def r (nc "add" "link"))
  (check (zero? (r :code)) (string (r :out) (r :err)))
  (check (wait-until |(= 200 ((http "GET" "/api/link") 0)) 10) "the operator's route answers")
  (check (= 401 ((http "GET" "/api/link" :bare true) 0)) "and only the operator's")
  (def v (link-api))
  (check (= "off" (v "state")))
  (check (= relay-url (v "relay")))
  (check (empty? (v "browsers")))
  (check (nil? (v "ask")))
  (check (nil? (v "here")) "asked on this machine, not down the line")
  (check (nil? (heard 1)) "off, nothing is dialled")
  (check (find |(= "link" ($ "name")) (((http "GET" "/api/gateway/slash") 1) "commands")) "/link is a command"))

(deftest "on: the line is dialled, a name minted, the address drawn"
  (def v (link-api "op=on"))
  (check (= "link: on · https://archlinux-4p8a94.nodecode.ai" (v "text")) (v "text"))
  (check (= "on" (v "state")))
  (def [conn kind hello] (heard-hello 1))
  (check (= "hello" ((json/decode hello) "t")))
  (check (nil? ((json/decode hello) "machine")) "the first hello asks for a name")
  (check (= "hint=test-box" (conn :query)) "and the line says what to call it")
  (put line-of :conn conn)
  (def state-file (util/path-join home "link" "state.json"))
  (def kept (json/decode (slurp state-file)))
  (check (= "s3cret" (kept "secret")) "the minted secret is kept")
  (check-mode state-file 8r600 "the state is the operator's alone")
  (check-mode (util/path-join home "link") 8r700)
  # The address as a QR code: version 3, two light modules either side.
  (def rows (v "qr"))
  (check (= 33 (length rows)))
  (check (all |(= 33 (length $)) rows))
  (check (all |(string/has-prefix? "00" $) rows) "the margin is light")
  (check (string/has-prefix? "0011111110" (rows 2)) "and the finder's top edge is dark")
  (check (string/find "█" (slash "/link")) "the panel draws it")
  (check (wait-until |(not (empty? told)) 10) "the account is told the machine's name")
  (check (deep= ["/api/link/lk-1" "Bearer pl-1" @{"relay" "m-line"}] (first told))
         (string/format "with the link's own secret: %j" told)))

(deftest "a browser not let in reaches the pairing page and nothing else"
  (def page (link-request "GET" "/_link/pair"))
  (check (= 200 (page :status)) "the pairing page is anyone's")
  (check (string/find "Open this machine" (page :body)))
  (check (string/find "default-src 'self'" (get-in page [:headers "content-security-policy"])))
  (check (= 200 ((link-request "GET" "/_link/pair.js") :status)))
  (def r (link-request "GET" "/web/" :headers {"accept" "text/html"}))
  (check (= 302 (r :status)))
  (check (= "/_link/pair" (get-in r [:headers "location"])))
  (def r2 (link-request "GET" "/api/link"))
  (check (= 401 (r2 :status)))
  (check (= "link_not_allowed" (get-in (json/decode (r2 :body)) ["error" "code"])))
  (check (= 401 ((link-request "GET" "/api/link" :headers (cookie-header "0000")) :status)))
  (check (= 404 ((link-request "GET" "/_link/nothing") :status))))

(var ask nil)
(var cookie nil)

(deftest "the operator pairs the browser that asks"
  (check (= 403 ((link-request "POST" "/_link/ask" :headers {"user-agent" phone}) :status)) "an ask comes from the page")
  (def r (link-request "POST" "/_link/ask" :headers (merge own-origin {"user-agent" phone})))
  (check (= 200 (r :status)) (r :body))
  (set ask (json/decode (r :body)))
  (def code (string/replace-all " " "" (ask "code")))
  (check (= 6 (length code)))
  (check (= "m-line" (ask "machine")))
  (check (= 120 (ask "seconds")))
  (check (= 429 ((link-request "POST" "/_link/ask" :headers own-origin) :status)) "one ask at a time")
  (def shown (link-api))
  (check (= (ask "code") (get-in shown ["ask" "code"])) "the code as the asking page shows it")
  (check (= "Chrome on Android" (get-in shown ["ask" "agent"])) "never its text")
  (check (= "Zagreb, HR" (get-in shown ["ask" "place"])))
  (check (<= 110 (get-in shown ["ask" "seconds_left"]) 120))
  # A bare /link shows it and switches nothing.
  (def said (slash "/link"))
  (check (string/has-prefix? "link: on" said) said)
  (check (string/find (string "a browser is asking: " (ask "code") " (Chrome on Android in Zagreb, HR, ") said) said)
  (check (string/find "s left) — allow it in /link" said))
  (check (string/find (string "asking   " (ask "code")) said) "the panel leads with the ask")
  (check (string/find "a browser is asking, but not with 000 000" ((link-api "op=allow&code=000000") "text")))
  (check (string/find "a browser is asking, but not with 000000x — check the code on its screen" (slash "/link allow 000000x")))
  # The code as both screens group it, 482 913, is the code.
  (def allowed (slash (string "/link allow " (ask "code"))))
  (check (= "link: allowed Chrome on Android in Zagreb, HR" allowed) allowed)
  (def after (link-api))
  (check (nil? (after "ask")))
  (check (= 1 (length (after "browsers"))))
  (check (= "Chrome on Android" (get-in after ["browsers" 0 "agent"])))
  (check (nil? (get-in after ["browsers" 0 "hash"])) "never its cookie's digest")
  (def w (link-request "GET" (string "/_link/ask?id=" (ask "id"))))
  (check (= 200 (w :status)))
  (check (= "allowed" ((json/decode (w :body)) "state")))
  (def set-cookie (get-in w [:headers "set-cookie"]))
  (check (string/find "Secure; HttpOnly; SameSite=Lax" set-cookie))
  (set cookie (string/slice set-cookie (inc (string/find "=" set-cookie)) (string/find ";" set-cookie)))
  (check (nil? (get-in (link-request "GET" (string "/_link/ask?id=" (ask "id"))) [:headers "set-cookie"]))
         "the cookie is handed over once")
  (check (not (string/find cookie (slurp (util/path-join home "link" "state.json")))) "the state keeps its digest, never the cookie"))

(deftest "the allowed browser is replayed against the gateway with the operator's Bearer"
  (def h (cookie-header cookie))
  (def r (link-request "GET" "/api/link" :headers h))
  (check (= 200 (r :status)))
  (check (string/find "application/json" (get-in r [:headers "content-type"])))
  (check (= (get-in (link-api) ["browsers" 0 "id"]) ((json/decode (r :body)) "here")) "the page came through this browser")
  (def page (link-request "GET" "/web/" :headers (merge h {"accept" "text/html"})))
  (check (= 200 (page :status)))
  (check (string/find "<html" (page :body)))
  (check (= 302 ((link-request "GET" "/_link/pair" :headers h) :status)) "past the pairing page")
  (def root (link-request "GET" "/" :headers h))
  (check (= 302 (root :status)))
  (check (= "/web/" (get-in root [:headers "location"])))
  # Something that changes a thing must come from this machine's own page.
  (check (= 403 ((link-request "POST" "/api/gateway/slash" :body "{\"line\":\"/link\"}"
                               :headers (merge h {"origin" "https://evil.example"})) :status)))
  (def said (link-request "POST" "/api/gateway/slash" :body "{\"line\":\"/link status\"}"
                          :headers (merge h own-origin {"content-type" "application/json"})))
  (check (= 200 (said :status)) (said :body))
  (check (string/has-prefix? "link: on" ((json/decode (said :body)) "text")) "the body went down the line"))

(deftest "the page's socket is bridged without the token, and cut when its browser is removed"
  (check (= 401 ((link-socket own-origin) 0)) "no cookie")
  (check (= 403 ((link-socket (merge (cookie-header cookie) {"origin" "https://evil.example"})) 0)) "another page")
  (def [status id] (link-socket (merge (cookie-header cookie) own-origin)))
  (check (= 101 status))
  (def challenge (link-message id))
  (check (= "gateway_connect_challenge" (challenge "type")))
  (link-say id (json/encode {"type" "gateway_connect" "protocol_min" 1 "protocol_max" 1
                             "challenge_nonce" (challenge "challenge_nonce")
                             "client" {"id" "nodecode-web" "version" "0.1.0" "mode" "web"
                                       "platform" "browser" "instance_id" "web-test"}
                             "requested_scopes" ["sync.read" "sync.write"]}))
  (check (= "gateway_connect_ack" ((link-message id) "type")) "the Bearer on the upgrade is the operator at the door")
  # Taken off the list, a browser's open socket is closed at once.
  (def bid (get-in (link-api) ["browsers" 0 "id"]))
  (check (string/find "no allowed browser nobody" ((link-api "op=remove&id=nobody") "text")))
  (def removed (link-api (string "op=remove&id=" bid)))
  (check (string/find "can no longer open this machine" (removed "text")))
  (check (empty? (removed "browsers")))
  (var ended false)
  (forever
    (def f (next-on id 5))
    (when (nil? f) (break))
    (when (and (= :control (f 0)) (= "end" (get-in f [2 "t"]))) (set ended true) (break)))
  (check ended "the socket's stream ends")
  (check (= 401 ((link-request "GET" "/api/link" :headers (cookie-header cookie)) :status)) "the same cookie is a stranger's"))

(deftest "a second browser asks, and the operator says no"
  (def r (link-request "POST" "/_link/ask" :headers own-origin :ip "198.51.100.7"))
  (check (= 200 (r :status)) (r :body))
  (def a (json/decode (r :body)))
  (check (= "link: denied" ((link-api "op=deny") "text")))
  (check (nil? ((link-api) "ask")))
  (check (= "denied" ((json/decode ((link-request "GET" (string "/_link/ask?id=" (a "id"))) :body)) "state")))
  (check (= "link: no browser is asking" (slash "/link deny"))))

(deftest "the line drops: the machine dials again, as itself"
  (def old (line-of :conn))
  (put relay-plan :members {"origin" "https://m-line.example.test" "address" "https://archlinux-4p8a94.nodecode.ai"})
  (net/close (old :stream))
  (def [conn kind hello] (heard-hello))
  (def o (json/decode hello))
  (check (= "m-line" (o "machine")))
  (check (= "s3cret" (o "secret")))
  (check (= "machine=m-line" (conn :query)))
  (put line-of :conn conn)
  (check (wait-until |(= "on" ((link-api) "state")) 5))
  (check (= 200 ((link-request "GET" "/_link/pair") :status)) "the new line carries requests")
  (check (= 1 (length told)) "the same name is not told again within the hour"))

(deftest "a secret the relay will not take: a fresh name is minted"
  (put relay-plan :answer :refuse)
  (put relay-plan :why "wrong secret")
  (net/close ((line-of :conn) :stream))
  (def [conn kind hello] (heard-hello))
  (check (= "m-line" ((json/decode hello) "machine")))
  (check (wait-until |(nil? ((json/decode (slurp (util/path-join home "link" "state.json"))) "machine")) 5)
         "the name the relay no longer holds is let go")
  (put relay-plan :answer :welcome)
  (put relay-plan :members {"machine" "m-new" "secret" "s4" "origin" "https://m-new.example.test" "address" "hi"})
  # retry waits 3 s for the line; a loaded machine may take longer
  (link-api "op=retry")
  (check (wait-until |(= "on" ((link-api) "state")) 15) "the line comes back")
  (def fresh (last relay-conns))
  (check (nil? (get-in fresh [:hello "machine"])) "the next hello asks for a name")
  (check (= "hint=test-box" (fresh :query)))
  (put line-of :conn fresh)
  (check (wait-until |(= 2 (length told)) 10) "a new name is told at once")
  (check (deep= @{"relay" "m-new"} (get-in told [1 2])))
  # The QR code against qrencode's known answer for "hi" at 1-M.
  (def v (link-api))
  (check (= "hi" (v "address")))
  (def rows (map |(string/slice $ 2 (- (length $) 2)) (slice (v "qr") 2 (- (length (v "qr")) 2))))
  (check (= "b0b09bb15298d7c3e024c7f0193f0c90f8311f7244cc72884d453e04157289e1"
            (util/sha256-hex (string/join (map |(string $ "\n") rows))))))

(deftest "off: the line goes and is not dialled again"
  (def v (link-api "op=off"))
  (check (string/has-prefix? "link: off" (v "text")))
  (check (= "off" (v "state")))
  (check (nil? (v "qr")) "an address with no line behind it shows no code")
  (check (wait-until |((line-of :conn) :closed) 5))
  (def conns (length relay-conns))
  (ev/sleep 2)
  (check (= conns (length relay-conns)) "nothing dialled")
  (check (string/has-prefix? "link: off" (slash "/link")) "bare, off stays off")
  (check (= "off" ((link-api) "state")))
  # Raised, so a shell keeps the line.
  (defn refusal [line]
    (def [status v] (http "POST" "/api/gateway/slash" :body (json/encode {"line" line})))
    (when (= 400 status) (get-in v ["error" "message"])))
  (each [line why] [["/link toggle" "/link has no choice named “toggle”: it takes status, on, off, retry, allow CODE, deny or remove ID."]
                    ["/link remove" "remove takes a browser's ID: /link remove ID; /link lists them"]
                    ["/link remove zz" "/link has no browser named “zz”: /link lists them"]
                    ["/link status x" "/link status takes nothing after it (not “x”)"]
                    ["/link on now" "/link on takes nothing after it (not “now”)"]]
    (check (= why (refusal line)) (string line ": " (refusal line))))
  (check (= "off" ((link-api) "state")) "a refusal turns nothing on")
  (def [status v2] (http "POST" "/api/link?op=nope"))
  (check (= 400 status))
  (check (= "invalid_request" (get-in v2 ["error" "code"]))))

(deftest "a relay nothing answers reads as failing, in words"
  (ev/cancel relay-fiber :stopped)
  (net/close relay-server)
  (def v (link-api "op=on"))
  (def where (string "127.0.0.1:" relay-port))
  (check (string/find (string "link: on · no line yet — nothing listens at " where) (v "text")) (v "text"))
  (check (= "failing" (v "state")))
  (check (= (string "nothing listens at " where) (get-in v ["failure" "why"])))
  (check (<= 1 (get-in v ["failure" "tries"])))
  (check (<= 0 (get-in v ["failure" "next_try_seconds"]) 60))
  (check (string/find (string "link: on, failing · ") (slash "/link status")))
  (check (string/find (string "no line: nothing listens at " where "; trying again in") (slash "/link status")))
  (check (string/find (string "link: still no line — nothing listens at " where "; trying again in")
                      ((link-api "op=retry") "text")))
  (def off (link-api "op=off"))
  (check (= "off" (off "state")))
  (check (nil? (off "failure")) "off, nothing is failing"))

(deftest "the QR code is the standard symbol"
  # Known answers from the hub's tests: the standard's worked example's error
  # correction (ISO/IEC 18004 annex I) and two whole symbols qrencode draws
  # the same, version 1 and version 13.
  (def rec @{:name "link" :dir "cells/link"})
  (def cenv (table/setproto @{:nc/cell-name "link"} (cells/kit)))
  (with-dyns [:nc/cell rec]
    (each f (evolve/read-cell (slurp "cells/link/cell.janet"))
      (def c (compile (f :form) cenv "cells/link/cell.janet"))
      (if (function? c) (c) (error (c :error)))))
  (defn v [s] (def b (cenv s)) (or (b :value) (get-in b [:ref 0])))
  (check (deep= @[165 36 212 193 237 54 199 135 44 85]
                ((v 'rs-remainder) [16 32 12 86 97 128 236 17 236 17 236 17 236 17 236 17] ((v 'rs-divisor) 10))))
  (defn symbol-digest [text] (util/sha256-hex (string/join (map |(string $ "\n") ((v 'qr-rows) text 0)))))
  (check (= "b0b09bb15298d7c3e024c7f0193f0c90f8311f7244cc72884d453e04157289e1" (symbol-digest "hi")))
  (check (= "42b3b0265bed77e5b04a0d9fd6eed892a9172af6d313a31e2ae08f3cab13cec0"
            (symbol-digest (string/repeat "wxyz1" 60))))
  (check (= "Safari on iPhone" ((v 'agent-name) "Mozilla/5.0 (iPhone; CPU iPhone OS 18_0 like Mac OS X) Version/18.0 Mobile/15E148 Safari/604.1")))
  (check (= "Zagreb, HR" ((v 'place-name) "Zagreb, HR<>"))))

(deftest "the account is told a name once, again when it moves or the hour is up; a refusal waits ten minutes"
  (def rec @{:name "link" :dir "cells/link"})
  (def cenv (table/setproto @{:nc/cell-name "link"} (cells/kit)))
  (with-dyns [:nc/cell rec :nc/cell-env cenv]
    (each f (evolve/read-cell (slurp "cells/link/cell.janet"))
      (def c (compile (f :form) cenv "cells/link/cell.janet"))
      (if (function? c) (c) (error (c :error)))))
  (defn v [s] (def b (cenv s)) (or (b :value) (get-in b [:ref 0])))
  (defn set-v [s x] (put-in cenv [s :ref 0] x))
  (check (= (v 'account-update) (get-in (cells/kit) ['account/machine-update :value])) "the account's verb, found by name")
  (def asked @[])
  (var answer nil)
  (set-v 'account-update (fn [facts] (array/push asked (facts "relay")) (if (= answer :refuse) (error "wrong secret") answer)))
  (set-v 'link-state @{"machine" "m-test"})
  (def report (v 'report-address))
  # Never linked: asked each lap, nothing kept, nothing said.
  (report 1000) (report 1005)
  (check (deep= @["m-test" "m-test"] asked))
  (check (nil? (v 'reported)))
  # Linked: told once, then quiet until the name moves or the hour is up.
  (set answer @{"name" "m" "address" "https://m-test.nodecode.ai"})
  (array/clear asked)
  (report 1010) (report 1015)
  (check (deep= @["m-test"] asked) "told once")
  (put (v 'link-state) "machine" "m-other")
  (report 1020)
  (report (+ 1020 (v 'report-seconds)))
  (check (deep= @["m-test" "m-other" "m-other"] asked) "a new name at once, the same again after the hour")
  # Refused: a warning, and no asking again for ten minutes.
  (set answer :refuse) (array/clear asked) (set-v 'reported nil)
  (report 9000) (report 9300)
  (check (deep= @["m-other"] asked))
  (check (= 9600 (v 'report-after)))
  (check (= "link: nodecode.ai was not told this machine's address: wrong secret"
            (get-in organism/state [:notices "nodecode-link-account" :text])) "said as a standing warning")
  (set answer @{"name" "m"})
  (report 9600)
  (check (nil? (get-in organism/state [:notices "nodecode-link-account"])) "a report that lands takes it off")
  (set-v 'account-update nil) (set-v 'reported nil) (set-v 'report-after 0)
  (report 20000)
  (check (string/find "older than the link cell" (get-in organism/state [:notices "nodecode-link-account" :text]))
         "a build with no account verb says so"))

(try (client/command (client/connect port :token token) {"type" "shutdown"}) ([_] nil))
(os/proc-wait serve-proc)
((m :close))

(deftest "keep-running: a shell's organism stays for the work a cell asks it to keep"
  (def saved-store (organism/state :store))
  (put organism/state :store @{:path (paths/store-path)})
  (put organism/state :fronted false)
  (check (nil? (organism/keep-running "the page")) "an organism that runs by itself has nothing to do")
  (put organism/state :fronted true)
  (def said @[])
  (def off (organism/on-live (fn [p _] (when (= "organism.notice" (p "type")) (array/push said (p "text"))))))
  (check (nil? (organism/keep-running "the page")) "a home of the operator's own is not kept")
  (check (nil? (organism/keep-running "the page")))
  (check (deep= @["the page stops when this home's last shell closes: only the default home and named profiles keep running by themselves · `nodecode serve` keeps this one running"]
                said) (string/format "and the first ask says how: %j" said))
  (def acct (util/path-join home "acct"))
  (util/mkdirp acct)
  (os/setenv "HOME" acct)
  (paths/set-home! (paths/default-home))
  (put organism/state :store @{:path (util/path-join home "elsewhere.jsonl")})
  (check (nil? (organism/keep-running "the page")) "a store that is not the home's is not kept")
  (put organism/state :store @{:path (paths/store-path)})
  (check (= true (organism/keep-running "the page")) "the default home's organism keeps running")
  (check (= "nodecode's gateway keeps the page running after this shell closes · `nodecode gateway stop` stops it" (last said)))
  (check (= "the page" (organism/state :keep-running)))
  (check (nil? (organism/keep-running "the page")) "asked once")
  (off)
  (put organism/state :keep-running nil) (put organism/state :fronted nil)
  (put organism/state :store saved-store))

(deftest "keep-running: an organism a shell started stays once the link is on"
  (def acct (util/path-join home "acct2"))
  (def own (util/path-join acct ".nodecode"))
  (util/mkdirp (util/path-join own "link"))
  (mock-config own (m :url) "anthropic" {"link" {"relay" "ws://127.0.0.1:9/line"}})
  (spit (util/path-join own "link" "state.json") (json/encode {"on" true "browsers" []}))
  (def own-env (merge (os/environ) {"HOME" acct "NODECODE_MODELS_CATALOG_URL" "" "XDG_CACHE_HOME" (util/path-join acct "cache")}))
  (put own-env "NODECODE_HOME" nil)
  (check (zero? ((util/run [;self "add" "link"] :env own-env) :code)) "link added")
  (def p (os/spawn [;self "serve"] :pe (merge own-env {"NODECODE_AUTO_EXIT" "1" :out :pipe :err :pipe})))
  (def own-store (util/path-join own "history.jsonl"))
  (def own-port (serving-port own-store))
  (check own-port "it serves")
  # Started by a client, no client attached: it would stop within five seconds.
  (ev/sleep 8)
  (check (store/owned-elsewhere? own-store) "it keeps running for the link's page")
  (def c (client/connect own-port :token (util/trim (slurp (util/path-join own "operator-token")))))
  (try (client/command c {"type" "shutdown"}) ([_] nil))
  (os/proc-wait p))

(finish)
