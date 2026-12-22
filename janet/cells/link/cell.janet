# link -- this machine's page from anywhere: one line out to a relay, the
# browsers the operator allowed, every request decided here.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's rooms/nodecode-link (package, pair, line,
# proxy, qr and cell .lisp; MIT); page/ is its pairing page, verbatim.
#
# The machine dials; nothing dials it.  One WebSocket out to the relay
# carries every browser's requests at once: control frames are one JSON
# object each, as text ({"t": hello|welcome|refused|open|end|reset|head|
# ping}); data frames are binary, u32 stream, u8 flags (TEXT 1, MORE 2), a
# payload of at most 262144 bytes, a longer message cut into frames each
# but the last flagged MORE.  The first hello mints this machine's name and
# a secret the relay keeps only the digest of; every later one presents
# them.  One worker keeps the line: dials when the link is on and there is
# no line, after a wait that doubles with each failure up to a minute;
# pings every 30 s; drops a line it has heard nothing on for 90 s.
#
# A browser is allowed by the operator AT THE MACHINE: it asks, the relay's
# page shows it a 6-digit code, the operator's /link shows the same code,
# and `/link allow CODE' lets it in.  It then holds a cookie of 32 random
# bytes for this machine's origin alone (__Host-, Secure, HttpOnly), and the
# machine keeps the cookie's SHA-256.  One ask waits at a time, for two
# minutes; an address may ask three times in ten minutes.  What the asking
# browser says about itself is untrusted: its user agent is read down to a
# browser and a system from a short list, and its place kept to letters and
# a little punctuation.
#
# A browser without an allowed cookie reaches the pairing page and its two
# calls and nothing else; an allowed one is replayed on loopback against
# this organism's own gateway with the operator's Bearer added and its
# cookie taken off, and the one header added (x-nodecode-link) names it.
# A socket, and every request that changes something, must also come from
# this machine's own origin, the one the relay named at welcome.
#
# With the line up, the nodecode.ai account this machine is linked to is
# told its name at the relay (account/machine-update), so its Machines page
# shows the address; again when the name moves, or after an hour.  Turning
# the link on -- or an organism starting with it on -- asks the organism to
# keep running once its last shell closes (organism/keep-running): the page
# is reachable while no shell is open, which is the point of reaching it
# from elsewhere.
#
# Config: "link": {"relay": "wss://uplink.nodecode.ai/line"}
#
# Retention: link/state.json under the home (0600, its folder 0700) keeps
# whether the link is on, this machine's name and secret at the relay, its
# address, and each allowed browser by its cookie's digest -- until /link
# remove takes a browser out.  The ask lives in memory for two minutes.

(def default-relay "Where the line goes unless link.relay says." "wss://uplink.nodecode.ai/line")

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))

(var relay "The relay this machine dials (link.relay)." default-relay)

# ------------------------------------------------------------- what is kept

(var link-state "The kept state while the cell runs." nil)
(var state-file "Where the state is kept, fixed when the cell starts." nil)

(defn read-state
  "The kept state, or a fresh one when there is none yet."
  []
  (def v (try (json/decode (or (util/slurp-or state-file) "")) ([_] nil)))
  (if (dictionary? v) (table ;(kvs v)) @{"browsers" @[]}))

(defn write-state
  "Keep LINK-STATE: 0600, in a folder of 0700."
  []
  (def dir (util/dirname state-file))
  (util/mkdirp dir)
  (util/owner-only! dir 8r700)
  (def tmp (string state-file ".tmp-" (util/token 4)))
  (spit tmp (json/encode link-state))
  (util/owner-only! tmp 8r600)
  (util/rename-over tmp state-file))

(defn kept [key] (and link-state (link-state key)))

(defn keep!
  "Set each KEY VALUE of PAIRS in the kept state and write it once."
  [& pairs]
  (each [k v] (partition 2 pairs) (put link-state k v))
  (write-state))

# ------------------------------------------------------------------ the wire

(def payload-max "The longest payload of one data frame." 262144)
(def text-flag 1)
(def more-flag 2)

(defn data-frame
  "The data frame carrying BYTES[START,END) on STREAM."
  [stream flags bytes &opt start end]
  (default start 0)
  (default end (length bytes))
  (def f (buffer/push-byte @"" (band (brshift stream 24) 255) (band (brshift stream 16) 255)
                           (band (brshift stream 8) 255) (band stream 255) flags))
  (buffer/push f (string/slice bytes start end)))

(defn frame-stream [f] (+ (* (f 0) 16777216) (* (f 1) 65536) (* (f 2) 256) (f 3)))
(defn frame-flags [f] (f 4))
(defn frame-payload [f] (buffer/slice f 5))

(var send-frame
  "How a frame leaves: a function of one frame, a control object's JSON text
  (a string) or a data frame's bytes (a buffer). Set to the line's writer."
  nil)

(defn send-control
  "Send the control frame of TYPE with the members PAIRS."
  [type & pairs]
  (def o @{"t" type})
  (each [k v] (partition 2 pairs) (put o k v))
  (send-frame (json/encode o)))

(defn send-data
  "Send BYTES on STREAM: one HTTP body piece, or one whole WebSocket message
  cut into frames of PAYLOAD-MAX at most, all but the last flagged MORE."
  [stream bytes &opt text]
  (def n (length bytes))
  (var start 0)
  (forever
    (def end (min n (+ start payload-max)))
    (send-frame (data-frame stream (bor (if text text-flag 0) (if (< end n) more-flag 0)) bytes start end))
    (set start end)
    (unless (< end n) (break))))

# ------------------------------------------------------------- who is let in

(def cookie-name "The cookie an allowed browser holds." "__Host-link")
(def ask-seconds "How long an ask waits for the operator." 120)
(def asks-per-address "How many asks one address may make in ASK-WINDOW seconds." 3)
(def ask-window 600)

(defn now [] (os/time))

(defn digest "TEXT's SHA-256, in hex." [text] (util/sha256-hex text))

(defn browsers
  "The allowed browsers, each {id hash agent place allowed}."
  []
  (or (kept "browsers") @[]))

(defn cookie-value
  "The value of the link's cookie in a Cookie HEADER, or nil."
  [header]
  (some |(let [pair (string/trim $)]
           (when (string/has-prefix? (string cookie-name "=") pair)
             (string/slice pair (inc (length cookie-name)))))
        (string/split ";" (or header ""))))

(defn allowed-browser
  "The allowed browser whose cookie COOKIE-HEADER carries, or nil."
  [cookie-header]
  (when-let [c (cookie-value cookie-header)]
    (def h (digest c))
    (find |(= h ($ "hash")) (browsers))))

(defn allow-browser
  "Let a browser in: keep its cookie's digest. Returns the cookie it holds."
  [agent place]
  (def cookie (util/token 32))
  (keep! "browsers" @[;(browsers) @{"id" (string/slice (util/token 4) 0 6) "hash" (digest cookie)
                                     "agent" agent "place" place
                                     "allowed" (string (string/slice (util/iso-time) 0 19) "Z")}])
  cookie)

(defn remove-browser
  "Stop letting the browser ID in. True when there was one."
  [id]
  (def all (browsers))
  (def left (filter |(not= id ($ "id")) all))
  (when (< (length left) (length all))
    (keep! "browsers" left)
    true))

(def agents
  "User-agent marks, most specific first, and the browser each one names."
  [["Edg/" "Edge"] ["OPR/" "Opera"] ["SamsungBrowser" "Samsung Internet"]
   ["Firefox/" "Firefox"] ["FxiOS" "Firefox"] ["CriOS" "Chrome"]
   ["Chrome/" "Chrome"] ["Safari/" "Safari"]])

(def systems
  "User-agent marks for the system, most specific first."
  [["iPhone" "iPhone"] ["iPad" "iPad"] ["Android" "Android"] ["CrOS" "ChromeOS"]
   ["Mac OS X" "Mac"] ["Windows" "Windows"] ["Linux" "Linux"]])

(defn agent-name
  "USER-AGENT as a browser on a system from the two short lists, never its text."
  [user-agent]
  (defn pick [table] (when-let [e (find |(string/find ($ 0) (or user-agent "")) table)] (e 1)))
  (string (or (pick agents) "a browser") " on " (or (pick systems) "an unknown system")))

(defn place-name
  "PLACE, the relay's reading of the address, kept to letters, digits, spaces
  and a little punctuation, forty characters at most."
  [place]
  (def kept-chars (peg/match ~(any (+ (capture (+ (range "az" "AZ" "09") (set " ,.-'") (range "\xc0\xff") (range "\x80\xbf"))) 1)) (or place "")))
  (def s (string/join (or kept-chars @[])))
  (string/slice s 0 (min 40 (length s))))

(var ask "The ask waiting for the operator, or the last one answered." nil)
(def asked "[ip time] for every ask in the window." @[])

(defn ask-live? [a] (and a (= :waiting (a :state)) (< (now) (a :expires))))

(defn live-ask
  "A copy of the ask waiting for the operator, or nil."
  []
  (when (ask-live? ask) (table/clone ask)))

(defn code-text "A code as it is read aloud: 482 913." [code] (string (string/slice code 0 3) " " (string/slice code 3)))

(defn start-ask
  "Open an ask for a browser at IP: the ask, or a refusal as a string."
  [ip agent place]
  (def t (now))
  (def fresh (filter |(<= (- t ($ 1)) ask-window) asked))
  (array/clear asked) (array/concat asked fresh)
  (cond
    (ask-live? ask) (string "another browser is asking; try again in " (- (ask :expires) t) " s")
    (>= (count |(= ip ($ 0)) asked) asks-per-address) "too many asks from this address; try again later"
    (do
      (array/insert asked 0 [ip t])
      (def b (os/cryptorand 4))
      (def n (% (+ (* (b 0) 16777216) (* (b 1) 65536) (* (b 2) 256) (b 3)) 1000000))
      (set ask @{:id (util/token 16) :code (string/format "%06d" n) :agent agent :place place :ip ip
                 :expires (+ t ask-seconds) :state :waiting})
      ask)))

(defn answer-ask
  "Answer the waiting ask with STATE, :allowed or :denied; allowing takes its
  CODE, which must be the one the asking page shows. The ask, or nil."
  [state &opt code]
  (def a (when (ask-live? ask) ask))
  (when (and a (or (= state :denied) (= (string/replace-all " " "" (or code "")) (a :code))))
    # The cookie is minted here, in the operator's answer, and handed to the
    # page by its next wait: nothing else ever holds it.
    (def cookie (when (= state :allowed) (allow-browser (a :agent) (a :place))))
    (when (= a ask)
      (put ask :state state)
      (put ask :cookie cookie)
      ask)))

(defn await-ask
  "Wait up to SECONDS for the ask ID to be answered: [:allowed cookie],
  [:denied], [:expired] or [:waiting]."
  [id seconds]
  (def deadline (+ (now) seconds))
  (var out nil)
  (while (nil? out)
    (def a ask)
    (cond
      (or (nil? a) (not= id (a :id))) (set out [:expired])
      # Handed over once: a second wait on the same id gets nothing.
      (= :allowed (a :state)) (set out [:allowed (let [c (a :cookie)] (put a :cookie nil) c)])
      (= :denied (a :state)) (set out [:denied])
      (>= (now) (a :expires)) (set out [:expired])
      (>= (now) deadline) (set out [:waiting])
      (ev/sleep 0.2)))
  out)

# ------------------------------------------------------------------ the line

(def ping-seconds 30)
(def silence-seconds 90)
(def welcome-seconds "How long a dialled line may take to be welcomed." 10)
(def notice-key "nodecode-link")

(var line "The socket to the relay while there is one." nil)
(var worker "The fiber that keeps the line." nil)
(var failures "Dials that failed since the last welcome." 0)
(var next-dial "When the worker may dial again (seconds)." 0)
(var failure "Why the last dial failed, in words, until a welcome." nil)
(def poke "Wakes the worker." (ev/chan 8))
(def flows "The line's open flows by stream number." @{})

(defn poke-worker [] (when (< (ev/count poke) 4) (ev/give poke true)))

(defn sever
  "Cut the line L at once; it no longer counts as up, though its reader
  closes it in a moment."
  [l]
  (when l
    (put l :severed true)
    (try (websocket/sever (l :socket)) ([_] nil))))

(defn write-frame
  "FRAME -- JSON text, or a data frame's bytes -- as one message on L."
  [l frame]
  # Many flows write at once; one frame goes out whole before the next.
  (def lock (l :lock))
  (ev/acquire-lock lock)
  (def [ok err] (try [true (websocket/send (l :socket) frame (if (string? frame) :text :binary))] ([e] [false e])))
  (ev/release-lock lock)
  (unless ok
    (sever l)
    (error (string "the line refused a write: " (if (dictionary? err) (or (err :websocket-error) err) err)))))

(defn send-on-line [frame]
  (def l line)
  (unless (and l (= :up (l :state))) (error "the line to the relay is down"))
  (write-frame l frame))

(defn close-socket [flow]
  (when-let [s (flow :socket)] (try (websocket/sever s) ([_] nil))))

(defn drop-flows
  "The line is gone, and every flow with it."
  []
  (def all (values flows))
  (table/clear flows)
  (each f all (close-socket f)))

(defn on-welcome [l o]
  (if (o "secret")
    (keep! "machine" (o "machine") "secret" (o "secret") "origin" (o "origin") "address" (o "address"))
    (keep! "origin" (o "origin") "address" (o "address")))
  (put l :state :up)
  (set failures 0)
  (set failure nil)
  (organism/notice nil :key notice-key))

(defn on-refused [l why]
  # A name the relay no longer holds, or a secret it will not take, will not
  # get better by asking again: this machine mints a fresh name.
  (when (index-of why ["unknown machine" "wrong secret"])
    (when (kept "machine")
      (organism/notice (string "link: the relay no longer knows " (kept "machine") " (" why
                               "); this machine takes a new address")
                       :level :warning))
    (keep! "machine" nil "secret" nil "origin" nil "address" nil)
    (set next-dial 0))
  (put l :why why))

# The flows' handlers come below; the line's reader calls them.
(var on-open nil)
(var on-data nil)
(var on-end nil)
(var on-reset nil)

(defn on-line-message [l kind message]
  (put l :heard (now))
  (if (= kind :text)
    (let [o (try (json/decode message) ([_] nil))]
      (when (dictionary? o)
        (def type (o "t"))
        (cond
          (= type "welcome") (on-welcome l o)
          (= type "refused") (on-refused l (o "why"))
          (not= :up (l :state)) nil
          (= type "open") (on-open o)
          (= type "end") (on-end (o "s"))
          (= type "reset") (on-reset (o "s")))))
    (when (and (= :up (l :state)) (> (length message) 4))
      (on-data message))))

(defn on-line-close [l]
  (def was (l :state))
  (put l :state :closed)
  (when (= line l) (set line nil))
  (drop-flows)
  # A line that was up and dropped is dialled again at once.
  (when (= was :up) (set next-dial 0))
  (poke-worker))

(defn hello []
  (def o @{"t" "hello" "v" 1})
  (when-let [m (kept "machine")] (put o "machine" m))
  (when-let [s (kept "secret")] (put o "secret" s))
  (json/encode o))

(defn url-encode [s]
  (string/join (map |(if (or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (index-of $ (string/bytes "-._~")))
                       (string/from-bytes $) (string/format "%%%02X" $))
                    (string s))))

(defn line-url
  "The relay's line, its query naming this machine -- or, for a mint, what to
  call it. The secret goes only in the hello."
  []
  (def m (kept "machine"))
  (string relay "?" (if m "machine" "hint") "="
          (url-encode (or m (string/ascii-lower (or (os/getenv "HOSTNAME")
                                                    (try (string/trim (slurp "/etc/hostname")) ([_] nil))
                                                    "machine"))))))

(defn relay-address
  "The relay's host:port, as a failure names where nothing listens."
  []
  (def u (try (http/parse-url relay) ([_] nil)))
  (if u (string (u :host) ":" (u :port)) relay))

(defn failure-words
  "Why a dial failed, as the operator reads it: the transport fact in words,
  never an error's printed self."
  [e]
  (def w (string/ascii-lower
           (cond (and (dictionary? e) (e :websocket-error)) (e :websocket-error)
                 (dictionary? e) ""
                 (string e))))
  (cond
    (and (dictionary? e) (e :line-refused)) (e :line-refused)
    (and (dictionary? e) (e :websocket-refused)) "the relay's address answered, but not with a line"
    (string/find "refused" w) (string "nothing listens at " (relay-address))
    (or (string/find "address info" w) (string/find "resolve" w) (string/find "not known" w))
    (string "host not found at " (relay-address))
    (string/find "had no answer" w) (string "no answer from " (relay-address))
    (string/find "unreachable" w) (string "host unreachable at " (relay-address))
    (string "the line to " (relay-address) " failed")))

(defn dial
  "Open a line and say hello; true once it is welcomed, else an error."
  []
  (def socket (websocket/connect (line-url)))
  (def l @{:socket socket :state :hello :heard (now) :pinged (now) :why nil :lock (ev/lock)})
  (set line l)
  (ev/spawn
    (forever
      (def m (websocket/receive socket))
      (if (nil? m) (do (on-line-close l) (break))
        (try (on-line-message l (m 0) (m 1))
          ([e] (organism/notice (string "link: " e) :level :warning))))))
  (write-frame l (hello))
  (def deadline (+ (now) welcome-seconds))
  (while (and (not (index-of (l :state) [:up :closed])) (not (l :why)) (< (now) deadline)) (ev/sleep 0.05))
  (unless (= :up (l :state))
    (sever l)
    (error @{:line-refused (cond (l :why) (string "the relay refused this machine: " (l :why))
                                 (= :closed (l :state)) "the relay closed the line before welcoming this machine"
                                 (string "the relay did not welcome this machine in " welcome-seconds " s"))}))
  true)

(defn note-failure [e]
  (++ failures)
  (def wait (min 60 (math/pow 2 (min 6 failures))))
  (set next-dial (+ (now) wait))
  (set failure (failure-words e))
  # The first failure is often the network coming back; say it from the second.
  (when (>= failures 2)
    (organism/notice (string "link: no line to the relay at " relay " — " failure "; trying again in " wait " s")
                     :level :warning :key notice-key)))

# ------------------------------------------------------------- the account
#
# The account's Machines page shows this machine's address once the machine
# tells it its name here (account/machine-update, with the secret its link
# left in auth.json).  A lap with the line up tells it whenever the name is
# not the one last told, or `report-seconds' have gone since: a home linked
# while the line was already up is told within a lap, a new name at once.

(def report-seconds "How long the account's copy of the name stands before it is told again." 3600)
(def account-notice-key "The notice a refused report stands under." "nodecode-link-account")

(var reported "[NAME WHEN] the account was last told, or nil." nil)
(var report-after "No report before this time: a refused one waits ten minutes." 0)

(defn- organism-binding
  "The organism's binding NAME as this cell's environment holds it, looked
  up by name: a build older than this folder's cell has none, and a missing
  name must not refuse the whole link."
  [name]
  (when-let [env (dyn :nc/cell-env)]
    (def b (get env (symbol name)))
    (when (dictionary? b) (or (b :value) (get-in b [:ref 0])))))

(var account-update
  "(fn [facts]): tell the account what changed about this machine; nil when
  this home was never linked.  account/machine-update."
  (organism-binding "account/machine-update"))

(var account-error-text "(fn [e]): a failure's words." (or (organism-binding "account/error-text") string))

(defn report-address
  "Tell the account this machine's name at the relay, at T, when it was not
  told it lately."
  [t]
  (def machine (kept "machine"))
  (when (and machine (>= t report-after)
             (not (and reported (= machine (reported 0)) (< (- t (reported 1)) report-seconds))))
    (try
      (do
        (unless account-update (error "this nodecode is older than the link cell; update it"))
        # nil: this home was never linked, so there is no one to tell yet.
        (when (account-update @{"relay" machine})
          (set reported [machine t])
          (organism/notice nil :key account-notice-key)))
      ([e]
        (set report-after (+ t 600))
        (organism/notice (string "link: nodecode.ai was not told this machine's address: " (account-error-text e))
                         :level :warning :key account-notice-key)))))

(defn keep-line
  "One lap of the worker: dial, ping, or drop what went quiet; then tell the
  account."
  []
  (def l line)
  (def t (now))
  (cond
    (not (kept "on")) (when l (sever l))
    (nil? l) (when (>= t next-dial)
               (def [ok e] (try [true (dial)] ([e] [false e])))
               (unless ok (note-failure e)))
    (> (- t (l :heard)) silence-seconds) (sever l)
    (>= (- t (l :pinged)) ping-seconds)
    (do (put l :pinged t) (try (send-on-line "{\"t\":\"ping\"}") ([_] nil))))
  (when (and line (= :up (line :state)) (not (line :severed)))
    (report-address t)))

(defn linked? [] (and line (= :up (line :state)) (not (line :severed))))

(defn await-line
  "Wait up to SECONDS for a welcomed line. True when there is one."
  [seconds]
  (def deadline (+ (os/clock :monotonic) seconds))
  (while (and (not (linked?)) (< (os/clock :monotonic) deadline)) (ev/sleep 0.05))
  (linked?))

(defn retry-now
  "Dial again at once, the wait the failures earned let go."
  []
  (set next-dial 0)
  (poke-worker))

(defn start-line []
  (unless worker
    (set worker
         (ev/spawn
           (forever
             (try (keep-line) ([e] (set failure (failure-words e))))
             # Wake at a poke, or in five seconds.
             (try (ev/with-deadline 5 (ev/take poke)) ([_] nil)))))))

(defn stop-line []
  (when worker (ev/cancel worker :stopped) (set worker nil))
  (when line (sever line) (set line nil))
  (drop-flows))

# ------------------------------------------------------------- one request

(def body-max "The largest request body a browser may send down the line." (* 64 1024 1024))

(def forwarded
  "The browser's headers the gateway is shown. Not its cookie, not its
  authorization, not its origin: on the loopback leg the request is the
  operator's."
  ["accept" "accept-language" "content-type" "cache-control" "pragma"
   "if-none-match" "if-modified-since" "if-range" "range"])

(def via
  "The header the loopback leg names the allowed browser in."
  "x-nodecode-link")

(def hop
  "What never crosses back from the gateway: this leg's own framing."
  ["connection" "keep-alive" "transfer-encoding" "upgrade" "te" "trailer" "content-length" "proxy-connection"])

(defn header [flow name] (get-in flow [:headers name]))

(defn path-only [flow] (let [p (flow :path) i (string/find "?" p)] (if i (string/slice p 0 i) p)))

(defn query-value [flow name]
  (def p (flow :path))
  (def i (string/find "?" p))
  (when i
    (some |(let [j (string/find "=" $)]
             (when (= name (if j (string/slice $ 0 j) $)) (if j (gateway/url-decode (string/slice $ (inc j))) "")))
          (string/split "&" (string/slice p (inc i))))))

(defn own-origin?
  "Whether FLOW came from a page of this machine's own address."
  [flow]
  (def origin (kept "origin"))
  (and origin (= (header flow "origin") origin)))

(defn forget-flow
  "Take FLOW off the line's table. True when it was still there."
  [flow]
  (when (= flow (flows (flow :id)))
    (put flows (flow :id) nil)
    true))

(defn flow-live? [flow] (= flow (flows (flow :id))))

(defn respond
  "Answer FLOW whole: STATUS, HEADERS ([name value] ...) and BODY."
  [flow status headers &opt body]
  (when (forget-flow flow)
    (send-control "head" "s" (flow :id) "status" status
                  "headers" @[["cache-control" "no-store"] ["x-content-type-options" "nosniff"]
                              ["referrer-policy" "no-referrer"] ;headers])
    (when (and body (pos? (length body))) (send-data (flow :id) body))
    (send-control "end" "s" (flow :id))))

(defn respond-json [flow status object & headers]
  (respond flow status [["content-type" "application/json"] ;headers] (json/encode object)))

(defn refuse [flow status code message]
  (respond-json flow status @{"error" @{"code" code "message" message}}))

(defn redirect [flow location] (respond flow 302 [["location" location]]))

(defn reset [flow why]
  (when (forget-flow flow) (send-control "reset" "s" (flow :id) "why" why)))

(def page-types {"html" "text/html; charset=utf-8" "js" "text/javascript; charset=utf-8" "css" "text/css; charset=utf-8"})

(def page-policy
  (string "default-src 'self'; connect-src 'self'; style-src 'self'; script-src 'self'; "
          "img-src 'self' data:; base-uri 'none'; form-action 'none'; frame-ancestors 'none'"))

(defn serve-page-file [flow name]
  (def ext (last (string/split "." name)))
  (respond flow 200 [["content-type" (page-types ext)] ["content-security-policy" page-policy]]
           (slurp (util/path-join cell-dir "page" name))))

(defn announce-ask
  "Tell the attached clients a browser is asking: said once, never on the
  board, which rides into the model's prompt."
  [a]
  (organism/notice (string "link: " (a :agent) (if (empty? (a :place)) "" (string " in " (a :place)))
                           " asks to open this machine.\nIf its page shows " (code-text (a :code))
                           ", let it in from /link")))

(defn answer-pairing [flow browser path]
  (cond
    (and browser (= path "/_link/pair")) (redirect flow "/web/")
    (index-of path ["/_link/pair" "/_link/pair.js" "/_link/pair.css"])
    (serve-page-file flow (if (= path "/_link/pair") "pair.html" (string/slice path 7)))
    (not= path "/_link/ask") (refuse flow 404 "not_found" "unknown route")
    (= (flow :method) "GET")
    (let [[state cookie] (await-ask (query-value flow "id") 25)]
      (respond-json flow 200 @{"state" (string state)}
                    ;(if cookie [["set-cookie" (string cookie-name "=" cookie "; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=31536000")]] [])))
    (not= (flow :method) "POST") (refuse flow 405 "method_not_allowed" "GET or POST")
    (not (own-origin? flow)) (refuse flow 403 "origin_refused" "an ask from a page this machine did not serve")
    browser (respond-json flow 200 @{"state" "allowed"})
    (let [a (start-ask (flow :ip) (agent-name (header flow "user-agent")) (place-name (flow :place)))]
      (if (string? a)
        (refuse flow 429 "ask_refused" a)
        (do (announce-ask a)
          (respond-json flow 200 @{"id" (a :id) "code" (code-text (a :code)) "seconds" ask-seconds
                                   "machine" (or (kept "machine") "")}))))))

(defn gateway-endpoint
  "This organism's gateway: [base-url token], or nil while it does not listen."
  []
  (when-let [p (gateway/state :port)]
    [(string "http://127.0.0.1:" p) (gateway/operator-token)]))

(defn replay
  "Answer FLOW, a request of the allowed BROWSER's (its id), with what this
  organism's gateway answers the same request."
  [flow browser]
  (def ep (gateway-endpoint))
  (def method (string/ascii-upper (flow :method)))
  (cond
    (nil? ep) (refuse flow 503 "gateway_down" "this machine's gateway is not listening")
    (not (index-of method ["GET" "HEAD" "POST" "PUT" "PATCH" "DELETE" "OPTIONS"]))
    (refuse flow 405 "method_not_allowed" "not a method the gateway answers")
    (let [[url token] ep
          headers @{"authorization" (string "Bearer " token) via browser "host" (string/slice url 7)}]
      (each name forwarded (when-let [v (header flow name)] (put headers name v)))
      (def body (flow :body))
      (def resp (http/open {:method method :url (string url (flow :path)) :headers headers
                            :body (when (pos? (length body)) (string body))}))
      (defer ((resp :close))
        (when (flow-live? flow)
          (send-control "head" "s" (flow :id) "status" (resp :status)
                        "headers" (seq [[k v] :pairs (resp :headers) :when (not (index-of k hop))] [k v]))
          (unless (= method "HEAD")
            (forever
              (unless (flow-live? flow) (break))
              (def piece ((resp :next)))
              (unless piece (break))
              (send-data (flow :id) piece)))
          (when (forget-flow flow) (send-control "end" "s" (flow :id))))))))

(defn upgrade-refused [flow status]
  (when (forget-flow flow)
    (send-control "head" "s" (flow :id) "status" status "headers" @[])))

(defn bridge
  "Open FLOW's loopback socket to the gateway and carry messages both ways."
  [flow]
  (def ep (gateway-endpoint))
  (if (nil? ep)
    (upgrade-refused flow 503)
    (let [[url token] ep
          [ok socket] (try [true (websocket/connect (string "ws" (string/slice url 4) "/gateway")
                                                    :headers {"authorization" (string "Bearer " token)})]
                        ([e] [false e]))]
      (if (not ok)
        (upgrade-refused flow 502)
        (do
          (put flow :socket socket)
          (send-control "head" "s" (flow :id) "status" 101 "headers" @[])
          (put flow :ready true)
          (ev/spawn
            (forever
              (def m (websocket/receive socket))
              (when (nil? m)
                (when (forget-flow flow) (try (send-control "end" "s" (flow :id)) ([_] nil)))
                (break))
              (when (flow-live? flow)
                (try (send-data (flow :id) (m 1) (= :text (m 0)))
                  ([_] (close-socket flow) (forget-flow flow)))))))))))

(defn navigation? [flow]
  (and (= "GET" (flow :method)) (string/find "text/html" (or (header flow "accept") ""))))

(defn answer
  "Decide FLOW, an HTTP request whose body is in, and answer it."
  [flow]
  (def browser (allowed-browser (header flow "cookie")))
  (def path (path-only flow))
  (cond
    (string/has-prefix? "/_link/" path) (answer-pairing flow browser path)
    (nil? browser)
    (if (navigation? flow) (redirect flow "/_link/pair")
      (refuse flow 401 "link_not_allowed" "this browser is not allowed on this machine"))
    (and (not (index-of (flow :method) ["GET" "HEAD"])) (not (own-origin? flow)))
    (refuse flow 403 "origin_refused" "a request from a page this machine did not serve")
    (= path "/") (redirect flow "/web/")
    (replay flow (browser "id"))))

(defn admit-socket [flow]
  (def browser (allowed-browser (header flow "cookie")))
  (cond
    (nil? browser) (upgrade-refused flow 401)
    (not (own-origin? flow)) (upgrade-refused flow 403)
    (not= (path-only flow) "/gateway") (upgrade-refused flow 404)
    (do (put flow :browser (browser "id")) (bridge flow))))

(defn cut-browser
  "Close every socket the browser ID holds: taken off the list, it is out
  now, not at its next request."
  [id]
  (each flow (filter |(= id ($ :browser)) (values flows))
    (when (forget-flow flow)
      (close-socket flow)
      (try (send-control "end" "s" (flow :id)) ([_] nil)))))

(defn work
  "Run (F FLOW) in a fiber of its own; a failure resets the flow."
  [flow f]
  (ev/spawn
    (try (f flow)
      ([e] (close-socket flow)
        (try (reset flow (string/slice (util/first-line (string e)) 0 (min 200 (length (util/first-line (string e)))))) ([_] nil))))))

(set on-open
     (fn [o]
       (def id (o "s"))
       (when (int? id)
         (def flow @{:id id :kind (or (o "kind") "http") :method (or (o "method") "GET") :path (or (o "path") "/")
                     :ip (or (o "ip") "") :place (or (o "place") "") :body @""
                     :headers (tabseq [pair :in (or (o "headers") []) :when (and (indexed? pair) (= 2 (length pair)))]
                                (string/ascii-lower (pair 0)) (pair 1))
                     :pieces @[]})
         (put flows id flow)
         (when (= "ws" (flow :kind)) (work flow admit-socket)))))

(set on-data
     (fn [frame]
       (def flow (flows (frame-stream frame)))
       (def payload (frame-payload frame))
       (cond
         (nil? flow) nil
         (= "http" (flow :kind))
         (if (> (+ (length (flow :body)) (length payload)) body-max)
           (reset flow "request body over 64 MiB")
           (buffer/push (flow :body) payload))
         (not= 0 (band more-flag (frame-flags frame))) (array/push (flow :pieces) payload)
         (flow :socket)
         (let [whole (buffer ;(flow :pieces) payload)]
           (array/clear (flow :pieces))
           (try (websocket/send (flow :socket) (if (not= 0 (band text-flag (frame-flags frame))) (string whole) whole)
                                (if (not= 0 (band text-flag (frame-flags frame))) :text :binary))
             ([_] (close-socket flow) (reset flow "the gateway's socket closed")))))))

(set on-end
     (fn [id]
       (when-let [flow (flows id)]
         (if (= "http" (flow :kind))
           (work flow answer)
           (when (forget-flow flow) (close-socket flow))))))

(set on-reset
     (fn [id]
       (when-let [flow (flows id)]
         (forget-flow flow)
         (close-socket flow))))

# ------------------------------------------------------------- the QR code
# The address as a QR code, for a phone's camera: bytes mode, error
# correction level M, the smallest version that holds the text, and the
# mask the standard's penalty rules score lowest -- after Project Nayuki's
# QR Code generator (MIT), whose steps and tables these are.

(def qr-ecc-per-block
  "Error correction codewords in each block, versions 1 to 40, level M."
  [10 16 26 18 24 16 18 22 22 26 30 22 22 24 24 28 28 26 26 26
   26 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28])

(def qr-blocks
  "Blocks the codewords are cut into, versions 1 to 40, level M."
  [1 1 1 2 2 4 4 4 5 5 5 8 9 9 10 10 11 13 14 16
   17 17 18 20 21 23 25 26 28 29 31 33 35 37 38 40 43 45 47 49])

(defn gf*
  "X times Y in GF(2^8), modulo x^8 + x^4 + x^3 + x^2 + 1."
  [x y]
  (var z 0)
  (loop [i :down-to [7 0]]
    (set z (bxor (blshift z 1) (* (brshift z 7) 0x11d)))
    (when (not= 0 (band (brshift y i) 1)) (set z (bxor z x))))
  z)

(defn rs-divisor
  "The generator polynomial of DEGREE, highest term first, its leading 1 left out."
  [degree]
  (def d (array/new-filled degree 0))
  (put d (dec degree) 1)
  (var root 1)
  (repeat degree
    (for j 0 degree
      (put d j (gf* (d j) root))
      (when (< (inc j) degree) (put d j (bxor (d j) (d (inc j))))))
    (set root (gf* root 2)))
  d)

(defn rs-remainder
  "The error correction codewords for DATA: its remainder by DIVISOR."
  [data divisor]
  (def n (length divisor))
  (def r (array/new-filled n 0))
  (each b data
    (def factor (bxor b (r 0)))
    (for i 0 (dec n) (put r i (r (inc i))))
    (put r (dec n) 0)
    (for i 0 n (put r i (bxor (r i) (gf* (divisor i) factor)))))
  r)

(defn qr-raw-modules
  "The modules VERSION leaves for codewords once its patterns are drawn."
  [version]
  (var m (+ (* (+ (* 16 version) 128) version) 64))
  (when (>= version 2)
    (def aligns (+ (div version 7) 2))
    (-= m (- (* (- (* 25 aligns) 10) aligns) 55))
    (when (>= version 7) (-= m 36)))
  m)

(defn qr-data-codewords [version]
  (- (div (qr-raw-modules version) 8)
     (* (qr-ecc-per-block (dec version)) (qr-blocks (dec version)))))

(defn qr-version
  "The smallest version whose data holds LENGTH bytes."
  [n]
  (or (find |(<= (+ 4 (if (< $ 10) 8 16) (* 8 n)) (* 8 (qr-data-codewords $))) (range 1 41))
      (error (string "link: " n " bytes are too many for a QR code"))))

(defn qr-data
  "BYTES in bytes mode, ended and padded to VERSION's data codewords."
  [bytes version]
  (def capacity (* 8 (qr-data-codewords version)))
  (def bits @[])
  (defn put-bits [value width]
    (loop [i :down-to [(dec width) 0]] (array/push bits (band (brshift value i) 1))))
  (put-bits 4 4)
  (put-bits (length bytes) (if (< version 10) 8 16))
  (each b bytes (put-bits b 8))
  (put-bits 0 (min 4 (- capacity (length bits))))
  (put-bits 0 (% (- 8 (% (length bits) 8)) 8))
  # The two pad bytes the standard names, in turn: 0xEC, 0x11.
  (var pad 0xec)
  (while (< (length bits) capacity)
    (put-bits pad 8)
    (set pad (bxor pad 0xfd)))
  (seq [i :range [0 (/ capacity 8)]]
    (sum (seq [j :range [0 8]] (blshift (bits (+ (* 8 i) j)) (- 7 j))))))

(defn qr-codewords
  "DATA cut into VERSION's blocks, each followed by its error correction,
  and the blocks interleaved a codeword at a time."
  [data version]
  (def blocks (qr-blocks (dec version)))
  (def ecc (qr-ecc-per-block (dec version)))
  (def raw (div (qr-raw-modules version) 8))
  (def short (- blocks (% raw blocks)))
  (def short-length (div raw blocks))
  (def divisor (rs-divisor ecc))
  (var start 0)
  (def pieces
    (seq [i :range [0 blocks]]
      (def end (+ start (- short-length ecc) (if (< i short) 0 1)))
      (def piece (array/slice data start end))
      (set start end)
      # A short block holds one codeword fewer, and a 0 where the long ones
      # hold it, skipped when they interleave.
      [;piece ;(if (< i short) [0] []) ;(rs-remainder piece divisor)]))
  (def out @[])
  (for i 0 (inc short-length)
    (eachp [j piece] pieces
      (unless (and (= i (- short-length ecc)) (< j short))
        (array/push out (piece i)))))
  out)

(defn qr-alignment-positions [version size]
  (if (= version 1) []
    (let [n (+ (div version 7) 2)
          step (* 2 (div (+ (* 8 version) (* 3 n) 5) (- (* 4 n) 4)))]
      [6 ;(seq [i :range [0 (dec n)]] (- size 7 (* step (- n 2 i))))])))

(defn qr-mask? [mask x y]
  (zero? (case mask
           0 (% (+ x y) 2)
           1 (% y 2)
           2 (% x 3)
           3 (% (+ x y) 3)
           4 (% (+ (div x 3) (div y 2)) 2)
           5 (+ (% (* x y) 2) (% (* x y) 3))
           6 (% (+ (% (* x y) 2) (% (* x y) 3)) 2)
           7 (% (+ (% (+ x y) 2) (% (* x y) 3)) 2))))

(def- finder-a [1 0 1 1 1 0 1 0 0 0 0])
(def- finder-b [0 0 0 0 1 0 1 1 1 0 1])

(defn qr-penalty
  "The standard's penalty for DARK: long runs, 2x2 blocks, what looks like a
  finder pattern, and a dark share far from half."
  [dark size]
  (var score 0)
  (each across [true false]
    (for a 0 size
      (def line (seq [b :range [0 size]] (if across ((dark a) b) ((dark b) a))))
      (var run 1)
      (for b 1 (inc size)
        (if (and (< b size) (= (line b) (line (dec b))))
          (++ run)
          (do (when (>= run 5) (+= score (- run 2))) (set run 1))))
      (for b 0 (- size 10)
        (def w (array/slice line b (+ b 11)))
        (when (or (deep= w (array ;finder-a)) (deep= w (array ;finder-b))) (+= score 40)))))
  (for y 0 (dec size)
    (for x 0 (dec size)
      (def v ((dark y) x))
      (when (and (= v ((dark y) (inc x))) (= v ((dark (inc y)) x)) (= v ((dark (inc y)) (inc x))))
        (+= score 3))))
  (def total (* size size))
  (def n (sum (map sum dark)))
  (+ score (* 10 (div (math/abs (- (* 20 n) (* 10 total))) total))))

(defn qr-matrix
  "TEXT's QR code: rows of 1 dark and 0 light, (get-in code [y x])."
  [text]
  (def bytes (string text))
  (def version (qr-version (length bytes)))
  (def size (+ 17 (* 4 version)))
  (def dark (seq [_ :range [0 size]] (array/new-filled size 0)))
  (def fixed (seq [_ :range [0 size]] (array/new-filled size 0)))
  (defn pattern [x y on] (put (dark y) x (if on 1 0)) (put (fixed y) x 1))
  (defn format-bits [mask]
    # Level M's two bits are 00, so the data is the mask alone.
    (var r mask)
    (repeat 10 (set r (bxor (blshift r 1) (* (brshift r 9) 0x537))))
    (def bits (bxor (bor (blshift mask 10) r) 0x5412))
    (defn on? [i] (not= 0 (band (brshift bits i) 1)))
    (for i 0 6 (pattern 8 i (on? i)))
    (pattern 8 7 (on? 6))
    (pattern 8 8 (on? 7))
    (pattern 7 8 (on? 8))
    (for i 9 15 (pattern (- 14 i) 8 (on? i)))
    (for i 0 8 (pattern (- size 1 i) 8 (on? i)))
    (for i 8 15 (pattern 8 (+ (- size 15) i) (on? i)))
    (pattern 8 (- size 8) true))
  (defn flip [mask]
    (for y 0 size
      (for x 0 size
        (when (and (zero? ((fixed y) x)) (qr-mask? mask x y))
          (put (dark y) x (- 1 ((dark y) x)))))))
  (for i 0 size
    (pattern 6 i (even? i))
    (pattern i 6 (even? i)))
  (each [cx cy] [[3 3] [(- size 4) 3] [3 (- size 4)]]
    (for dy -4 5
      (for dx -4 5
        (def x (+ cx dx))
        (def y (+ cy dy))
        (when (and (< -1 x size) (< -1 y size))
          (pattern x y (not (index-of (max (math/abs dx) (math/abs dy)) [2 4])))))))
  (def positions (qr-alignment-positions version size))
  (def last-i (dec (length positions)))
  (eachp [i cy] positions
    (eachp [j cx] positions
      (unless (or (and (= i 0) (= j 0)) (and (= i 0) (= j last-i)) (and (= i last-i) (= j 0)))
        (for dy -2 3
          (for dx -2 3
            (pattern (+ cx dx) (+ cy dy) (not= 1 (max (math/abs dx) (math/abs dy)))))))))
  (format-bits 0)
  (when (>= version 7)
    (var r version)
    (repeat 12 (set r (bxor (blshift r 1) (* (brshift r 11) 0x1f25))))
    (def bits (bor (blshift version 12) r))
    (for i 0 18
      (def a (+ (- size 11) (% i 3)))
      (def b (div i 3))
      (def on (not= 0 (band (brshift bits i) 1)))
      (pattern a b on)
      (pattern b a on)))
  # The codewords, two columns at a time from the right, up then down,
  # stepping over the vertical timing pattern.
  (def codewords (qr-codewords (qr-data bytes version) version))
  (def total (* 8 (length codewords)))
  (var i 0)
  (var right (dec size))
  (while (>= right 1)
    (when (= right 6) (set right 5))
    (for vertical 0 size
      (for j 0 2
        (def x (- right j))
        (def y (if (zero? (band (inc right) 2)) (- size 1 vertical) vertical))
        (when (and (zero? ((fixed y) x)) (< i total))
          (put (dark y) x (band (brshift (codewords (brshift i 3)) (- 7 (band i 7))) 1))
          (++ i))))
    (-= right 2))
  (var best 0)
  (var lowest nil)
  (for mask 0 8
    (flip mask)
    (format-bits mask)
    (def p (qr-penalty dark size))
    (when (or (nil? lowest) (< p lowest)) (set best mask) (set lowest p))
    (flip mask))
  (flip best)
  (format-bits best)
  dark)

(defn qr-rows
  "TEXT as a QR code with MARGIN light modules around it: one string a row,
  1 dark and 0 light."
  [text &opt margin]
  # The standard asks for a margin of four; two is what a phone's camera needs.
  (default margin 2)
  (def code (qr-matrix text))
  (def size (length code))
  (def side (+ size (* 2 margin)))
  (seq [y :range [0 side]]
    (string/join (seq [x :range [0 side]]
                   (def cy (- y margin))
                   (def cx (- x margin))
                   (if (and (< -1 cy size) (< -1 cx size) (= 1 ((code cy) cx))) "1" "0")))))

# ------------------------------------------------------------------- /link

(var address-code "[address rows]: the last address drawn as a QR code." nil)

(defn address [] (or (kept "address") (kept "origin")))

(defn link-state-word
  "Whether the link is :on (a line the relay welcomed), :connecting (turned
  on, no line yet), :failing (turned on, and the dials keep failing) or :off."
  []
  (cond (linked?) :on (not (kept "on")) :off failure :failing :connecting))

(defn current-address-code
  "The address as a QR code while the link is on, or nil."
  []
  (def a (address))
  (when (and a (= :on (link-state-word)))
    (if (and address-code (= a (address-code 0)))
      (address-code 1)
      (do (set address-code [a (qr-rows a)]) (address-code 1)))))

(defn web-note []
  (unless (util/dir? (util/path-join (paths/cells-dir) "web"))
    "; the web cell is not installed, so the address has no page yet (nodecode add web)"))

(defn seconds-to-dial [] (max 0 (- next-dial (now))))

(defn failure-text []
  (when failure
    (string "no line: " failure "; trying again in " (seconds-to-dial) " s, /link tries now")))

(defn post-address [a]
  (organism/notice (string "link: this machine's page, for any browser you allow here:\n" a)))

(def keep-running-what "What the link keeps running while no shell is open." "this machine's page at its link address")

(defn turn-on []
  (keep! "on" true)
  (poke-worker)
  (organism/keep-running keep-running-what)
  (if (await-line 5)
    (do (post-address (address))
      (string "link: on · " (address) (or (web-note) "")))
    (string "link: on · " (if failure (string "no line yet — " failure) "the relay isn't answering yet")
            "; this machine keeps trying" (or (web-note) ""))))

(defn turn-off []
  (keep! "on" nil)
  (when line (sever line))
  # A link turned on again starts its dialling afresh.
  (set failures 0) (set failure nil) (set next-dial 0)
  "link: off · nothing reaches this machine through the relay")

(defn ask-text [a]
  (string "a browser is asking: " (code-text (a :code)) " (" (a :agent)
          (if (empty? (a :place)) "" (string " in " (a :place))) ", "
          (max 0 (- (a :expires) (now))) " s left) — allow it in /link"))

(defn status
  "Whether the link is on, where, who may use it, why it has no line, and the
  browser asking now."
  []
  (def n (length (browsers)))
  (def a (live-ask))
  (string "link: " (case (link-state-word) :on "on" :connecting "on, connecting" :failing "on, failing" :off "off")
          (if (address) (string " · " (address)) "")
          " · " n " browser" (if (= n 1) "" "s") " allowed"
          (if-let [f (failure-text)] (string " · " f) "")
          (if a (string " · " (ask-text a)) "")))

(defn retry []
  (cond (not (kept "on")) "link: off · /link turns it on"
        (linked?) (string "link: on · " (address))
        (do (retry-now)
          (if (await-line 3) (string "link: on · " (address))
            (string "link: still no line" (if failure (string " — " failure) "")
                    "; trying again in " (seconds-to-dial) " s")))))

(defn allow
  "Allow the browser asking, by the code TYPED as either screen shows it:
  482 913 or 482913."
  [typed]
  (def code (string/replace-all " " "" (or typed "")))
  (def a (answer-ask :allowed code))
  (cond a (string "link: allowed " (a :agent) (if (empty? (a :place)) "" (string " in " (a :place))))
        (empty? code) "link: allow takes the code the browser shows, like 482 913"
        (live-ask) (string "link: a browser is asking, but not with " (if (= 6 (length code)) (code-text code) code)
                           " — check the code on its screen")
        "link: no browser is asking"))

(defn deny [] (if (answer-ask :denied) "link: denied" "link: no browser is asking"))

(defn remove-one [id]
  (if (and id (remove-browser id))
    (do (cut-browser id) (string "link: " id " can no longer open this machine"))
    (string "link: no allowed browser " (or id "") "; /link lists them")))

(defn panel
  "What /link shows below its line: the ask waiting, every browser allowed,
  and the address's QR code while the link is on."
  []
  (def lines @[])
  (when-let [a (live-ask)]
    (array/push lines (string "  asking   " (code-text (a :code)) "  " (a :agent)
                              (if (empty? (a :place)) "" (string " · " (a :place)))
                              " · /link allow " (code-text (a :code)) " or /link deny")))
  (each b (browsers)
    (array/push lines (string "  allowed  " (b "agent") (if (empty? (or (b "place") "")) "" (string " · " (b "place")))
                              " · since " (b "allowed") " · /link remove " (b "id"))))
  (when-let [rows (current-address-code)]
    # Two modules to a character cell, the upper and the lower half.
    (for y 0 (length rows)
      (when (even? y)
        (def top (rows y))
        (def bottom (get rows (inc y) (string/repeat "0" (length top))))
        (array/push lines (string/join (seq [x :range [0 (length top)]]
                                         (def t (= 49 (top x)))
                                         (def b (= 49 (bottom x)))
                                         (cond (and t b) "█" t "▀" b "▄" " ")))))))
  lines)

(def- choices "The words /link takes." ["status" "on" "off" "retry" "allow CODE" "deny" "remove ID"])

(defn- check-browser
  "Raise why the words TAIL after /link remove are not one browser's ID."
  [tail]
  (def ids (map |($ "id") (browsers)))
  (cond (empty? tail) (error (verbs/missing-word-text "remove" "a browser's ID" "/link remove ID; /link lists them"))
        (> (length tail) 1) (error (verbs/extra-words-text "remove" (slice tail 1) "/link remove takes one browser's ID"))
        (not (index-of (tail 0) ids))
        (error (verbs/no-such-text "browser" (tail 0) "/link lists them" :command "link" :near (verbs/choice-near (tail 0) ids)))))

(defn run-slash
  "/link and one of its choices; typed alone, the status.  A word it does
  not take, and a browser it does not have, are raised (verbs/read-choice)."
  [args session-id]
  (def [head tail] (verbs/read-choice "link" args choices))
  (defn shown [text] (string/join [text ;(panel)] "\n"))
  (case head
    "on" (shown (turn-on))
    "off" (shown (turn-off))
    "retry" (shown (retry))
    # The code as the screens group it, 482 913, is two words.
    "allow" (allow (string/join tail))
    "deny" (deny)
    "remove" (do (check-browser tail) (remove-one (tail 0)))
    (shown (status))))

(defn link-json
  "What /link shows, as the operator's page reads it; HERE the allowed
  browser the request came through, TEXT what a verb just said."
  [&opt here text]
  (def a (live-ask))
  (def o @{"state" (string (link-state-word)) "relay" relay
           "browsers" (seq [b :in (browsers)]
                        @{"id" (b "id") "agent" (b "agent") "place" (b "place") "allowed" (b "allowed")})})
  (when (address) (put o "address" (address)))
  (when-let [rows (current-address-code)] (put o "qr" rows))
  (when failure (put o "failure" @{"why" failure "tries" failures "next_try_seconds" (seconds-to-dial)}))
  (when a (put o "ask" @{"code" (code-text (a :code)) "agent" (a :agent) "place" (a :place)
                         "seconds_left" (max 0 (- (a :expires) (now)))}))
  (when here (put o "here" here))
  (when text (put o "text" text))
  o)

(defn link-route
  "/api/link: GET answers link-json; POST ?op=on, off, retry, allow&code=CODE,
  deny or remove&id=ID does what /link does, and answers link-json with the
  verb's line as its text."
  [req]
  (def q (req :query))
  (def op (when (= "POST" (req :method)) (q "op")))
  (def text (cond (nil? op) nil
                  (= op "on") (turn-on)
                  (= op "off") (turn-off)
                  (= op "retry") (retry)
                  (= op "allow") (allow (q "code"))
                  (= op "deny") (deny)
                  (= op "remove") (remove-one (q "id"))
                  (gateway/refuse 400 "invalid_request"
                                  (string "link: no op " op "; on, off, retry, allow, deny or remove"))))
  (link-json (get-in req [:headers via]) text))

(defn install
  "Start: read the state, keep the line."
  [cfg]
  (set relay (or (get cfg "relay") default-relay))
  (set state-file (paths/home "link" "state.json"))
  (set failures 0) (set failure nil) (set next-dial 0)
  (set link-state (read-state))
  (set send-frame send-on-line)
  (set reported nil) (set report-after 0)
  (start-line)
  # The switch is kept on disk, so an organism that starts linked keeps
  # running for the page: reaching it from elsewhere is the point.
  (when (kept "on") (organism/keep-running keep-running-what))
  (fn []
    (stop-line)
    (set link-state nil) (set ask nil)
    (set state-file nil)))

(define-cell link
  :section ["link"]
  :start install
  :route ["/api/link" link-route]
  :command ["link" run-slash "This machine's page from anywhere: where it stands, the browsers you allowed, on or off"
            :args (verbs/choices-usage choices)])
