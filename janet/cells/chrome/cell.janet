# chrome -- the operator's real, signed-in Chrome, driven through a
# companion extension that long-polls a local HTTP bridge.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's tools/nodecode-chrome (MIT, nodecode-ai/cells
# at f4d1cbf): bridge.lisp, surface.lisp, format.lisp and cell.lisp.
# browser-extension/ is that cell's extension, byte for byte (pi-chrome's,
# with the changes its NOTICE lists).
#
#   the bridge   an HTTP server on 127.0.0.1:17318 (the port is the
#                extension's, hard-coded in its manifest).  The extension is
#                its client: it long-polls GET /next (held up to 25 s,
#                answered with one command or "none"), POSTs each outcome to
#                /result and preflights that with OPTIONS.  Every request
#                that moves a command carries `Authorization: Bearer
#                <secret>', the per-home secret minted 0600 into the
#                extension's loadable copy; the first authenticated Origin is
#                pinned (or the one Chrome gives the extension loaded from
#                that folder).  POST /command is the same queue for a local
#                process holding the secret.
#   the relay    a second process that finds the port served sends each
#                command to the owner's POST /command, and takes the port
#                over once the owner is gone (tried every 5 s).
#   the surface  chrome/send and its wrappers: keyword params map to
#                camelCase, :background inverts to foreground, and the
#                session's isolation keys ride on every action.  Every
#                function returns a string.
#   the formats  pi-chrome's snapshot / inspect / action-summary formatters,
#                clipped near 6000 characters with the zoom knobs named.
#
# Errors read as upstream's conditions: "CHROME-OFFLINE: ...",
# "CHROME-TIMEOUT: ..." and "CHROME-COMMAND-FAILED: ACTION failed: ...".
#
# Config (all optional):
#   "chrome": {"enabled": true, "background": true,
#              "screenshot_dir": "~/.nodecode/chrome-screenshots"}

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))

# ------------------------------------------------------------- the knobs
# Tests set an ephemeral port; deliberately not a config key, since the
# extension would not follow it.

(var bridge-port "The extension's hard-coded bridge port." 17318)
(var long-poll-seconds "How long GET /next parks before answering \"none\"; within the extension's 25 s budget." 25)
(var profile-quiet-seconds "How long a Chrome profile counts as polling after its last /next or /result." 35)
(var send-timeout-seconds "Default wait for one command's result (pi-chrome DEFAULT_TIMEOUT_MS)." 30)
(var reclaim-seconds "How often a relay tries to take the port over." 5)
(var doctor-timeout-seconds "Per-probe wait in /chrome doctor." 10)
(def max-body-bytes "Ceiling on a /result or /command body: a full-page screenshot is multi-MB." (* 16 1024 1024))
(def default-limit "Default character cap on a formatted result, under eval's clamp." 6000)
(def send-text-limit "chrome/send's JSON text cap." 7000)

(var bridge "The one live bridge or relay, or nil." nil)
(var screenshot-dir "Where chrome/screenshot writes files; set at start." nil)
(var background "Whether an action that does not say keeps Chrome's focus." true)

(def offline-detail
  "The Chrome bridge is not running in this image (cell not started). Ask the user to run the doctor in /chrome.")

(defn- now [] (os/clock :realtime))

# ------------------------------------------------------------- errors

(defn- offline [&opt detail] (error (string "CHROME-OFFLINE: " (or detail offline-detail))))
(defn- timed-out [detail] (error (string "CHROME-TIMEOUT: " detail)))
(defn- command-failed [action detail] (error (string "CHROME-COMMAND-FAILED: " action " failed: " detail)))

(defn chrome-error
  "[KIND REPORT] of a chrome error value E -- KIND offline, timeout or
  command-failed, REPORT its text without the prefix -- or nil."
  [e]
  (when (bytes? e)
    (def s (string e))
    (some (fn [[prefix kind]] (when (string/has-prefix? prefix s) [kind (string/slice s (length prefix))]))
          [["CHROME-OFFLINE: " "offline"] ["CHROME-TIMEOUT: " "timeout"]
           ["CHROME-COMMAND-FAILED: " "command-failed"]])))

(defn- reraise-unless-chrome [e fib]
  (when (or (= e registry/cancel-signal) (not (chrome-error e))) (propagate e fib)))

# ------------------------------------------------------------- text

(defn- cont? [b] (= 0x80 (band b 0xC0)))

(defn- ulen [s] (var n 0) (each b s (unless (cont? b) (++ n))) n)

(defn- byte-at [s k]
  (def len (length s))
  (var i 0) (var n 0)
  (while (and (< i len) (< n k))
    (++ i)
    (while (and (< i len) (cont? (s i))) (++ i))
    (++ n))
  i)

(defn- uslice [s start &opt end]
  (def a (byte-at s start))
  (string/slice s a (if end (+ a (byte-at (string/slice s a) (- end start))) (length s))))

(defn- commas [n]
  (def s (string (math/floor n)))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn one-line
  "V as one line: blank runs collapsed to one space, trimmed; longer than CAP,
  cut to CAP - 1 characters and \"...\"."
  [v &opt cap]
  (def text (cond (nil? v) "" (= false v) "" (bytes? v) v (string v)))
  (def out @"")
  (var blank false)
  (each b text
    (if (index-of b [32 9 10 13 12])
      (when (pos? (length out)) (set blank true))
      (do (when blank (buffer/push-byte out 32) (set blank false))
        (buffer/push-byte out b))))
  (def s (string out))
  (def cap (or cap 120))
  (if (> (ulen s) cap) (string (uslice s 0 (dec cap)) "...") s))

(defn clip
  "TEXT cut at LIMIT characters with the cut disclosed and the zoom knobs named."
  [text &opt limit]
  (def limit (or limit default-limit))
  (def n (ulen text))
  (if (> n limit)
    (string (uslice text 0 limit) "\n... [truncated " (commas (- n limit))
            " chars; zoom with :mode/:query/:near-uid or raise :limit]")
    text))

(defn- pretty [v] (json/encode v 2))

(defn- str [v] (if (nil? v) "" (string v)))

(defn- url-decode [s]
  (def out @"")
  (var i 0)
  (while (< i (length s))
    (def b (s i))
    (def code (and (= b 37) (<= (+ i 3) (length s)) (scan-number (string/slice s (inc i) (+ i 3)) 16)))
    (if code (do (buffer/push-byte out code) (+= i 3)) (do (buffer/push-byte out b) (++ i))))
  (string out))

(defn- query-params [q]
  (def out @{})
  (each part (string/split "&" (or q ""))
    (unless (empty? part)
      (def i (string/find "=" part))
      (def k (if i (string/slice part 0 i) part))
      (unless (has-key? out k) (put out k (if i (string/slice part (inc i)) "")))))
  out)

# ------------------------------------------------------------- JSON reading
# Absent, null, false and the wrong type all read nil, so a payload from a
# newer or older extension formats with its unknown keys ignored.

(defn- jget [obj path]
  (var v obj)
  (each k path (set v (when (dictionary? v) (get v k))))
  v)

(defn jv
  "The JSON value at PATH in OBJ if it is of TYPE (:text a non-empty string,
  :string, :number, :integer, :boolean true, :object, :any), else nil."
  [obj typ & path]
  (def v (jget obj path))
  (case typ
    :text (when (and (bytes? v) (pos? (length v))) (string v))
    :string (when (bytes? v) (string v))
    :number (when (number? v) v)
    :integer (when (and (number? v) (= v (math/floor v))) v)
    :boolean (when (= v true) true)
    :object (when (dictionary? v) v)
    :any (unless (= v false) v)))

(defn- jarray [obj & path]
  (def v (jget obj path))
  (when (and (indexed? v) (not (empty? v))) v))

# ================================================================ bridge

(defn- make-bridge-secret [] (util/token 32))

(defn- secret= [a b]
  (and (= (length a) (length b))
       (do (var diff 0)
         (for i 0 (length a) (set diff (bor diff (bxor (a i) (b i)))))
         (zero? diff))))

(defn bridge? [b] (and (dictionary? b) (= :bridge (b :kind))))
(defn relay? [b] (and (dictionary? b) (= :relay (b :kind))))

(defn bridge-url [b] (string "http://127.0.0.1:" (b :port)))

(defn advertised-version
  "The extension version B advertises, or a relay would on takeover."
  [b]
  (if (relay? b) (get-in b [:start-args :version] "0.0.0") (b :version)))

(defn poll-age-seconds
  "Seconds since the extension last spoke, or nil when it never has."
  [b]
  (when-let [seen (b :last-seen)] (- (now) seen)))

(defn bridge-connected? [b] (if-let [age (poll-age-seconds b)] (< age 300) false))
(defn foreign-polling? "Another extension polled in the last minute." [b]
  (if-let [seen (b :foreign-seen)] (< (- (now) seen) 60) false))
(defn unauthorized-polling? "A poll without the secret came in the last minute." [b]
  (if-let [seen (b :unauthorized-seen)] (< (- (now) seen) 60) false))

(defn profile-count
  "How many Chrome profiles polled B within profile-quiet-seconds, forgetting
  the older ones."
  [b]
  (def t (now))
  (var live 0)
  (eachp [instance seen] (table/clone (b :instances))
    (if (< (- t seen) profile-quiet-seconds) (++ live) (put (b :instances) instance nil)))
  live)

(defn- two-profiles-text [b profiles]
  (string profiles " Chrome profiles run '" (b :name) "' against this bridge, so a command would go to "
          "whichever polls first and a tab id from one is unknown to the other. Turn it "
          "off at chrome://extensions in every profile but the one to drive; commands "
          "work again within half a minute."))

(defn profiles-line [profiles]
  (string profiles " Chrome profiles run the extension; commands are refused until it is off "
          "at chrome://extensions in all but one"))

(defn- take-within
  "The next value on CH, or :timeout after SECS."
  [ch secs]
  (def timer (ev/go (fn [] (try (do (ev/sleep (max 0 secs)) (ev/give ch :timeout)) ([_] nil)))))
  (defer (try (ev/cancel timer :done) ([_] nil))
    (ev/take ch)))

(defn- wake-one [b]
  (when-let [ch (first (b :waiters))]
    (array/remove (b :waiters) 0)
    (ev/give ch :wake)))

(defn- drop-item [arr x] (when-let [i (index-of x arr)] (array/remove arr i)))

# ------------------------------------------------------------- sending

(var relay-send nil)

(defn bridge-send
  "Hand ACTION/PARAMS (a JSON object) to the extension and return its
  decoded result.  CHROME-OFFLINE with no bridge, CHROME-COMMAND-FAILED on an
  ok:false reply, CHROME-TIMEOUT when no result lands within TIMEOUT s."
  [b action params &named timeout]
  (def timeout (or timeout send-timeout-seconds))
  (cond
    (relay? b) (relay-send b action params :timeout timeout)
    (or (nil? b) (b :stopping)) (offline)
    (do
      (assert (string? action) "chrome: an action is a string")
      (def profiles (profile-count b))
      (when (< 1 profiles) (command-failed action (two-profiles-text b profiles)))
      (def p @{:id (string "chrome-" (util/token 8)) :action action
               :params (or params @{}) :done (ev/chan 4)})
      (put (b :pending) (p :id) p)
      (array/push (b :queue) p)
      (wake-one b)
      # Interrupted or not, the command leaves no orphan behind.
      (defer (do (put (b :pending) (p :id) nil) (drop-item (b :queue) p))
        (if (not= :timeout (take-within (p :done) timeout))
          (if (p :error-text) (command-failed action (p :error-text)) (p :result))
          # pi-chrome's timeout classes: delivered, not polling, not picked up.
          (let [age (poll-age-seconds b)
                quiet (or (nil? age) (> age 60))]
            (timed-out
              (cond
                (p :delivered-at)
                (string "Timed out after " timeout "s: the Chrome extension received the "
                        "command but never returned a result. The action may be "
                        "long-running, or the result post failed. Run /chrome "
                        "doctor; if it persists, reload 'Nodecode Chrome Connector' at "
                        "chrome://extensions.")
                (and quiet (foreign-polling? b))
                (string "Timed out after " timeout "s: Chrome has '" (b :foreign-name) "' polling instead of '"
                        (b :name) "'. Remove it at chrome://extensions, then install "
                        "this one from /chrome.")
                (and quiet (unauthorized-polling? b))
                (string "Timed out after " timeout "s: an extension is polling without this "
                        "bridge's secret, most likely a build from before it. Reload "
                        "'Nodecode Chrome Connector' at chrome://extensions, or install "
                        "it from /chrome and load the folder it names.")
                quiet
                (string "Timed out after " timeout "s: the Chrome extension is not polling "
                        "(last seen " (if age (string (math/floor age) "s ago") "never")
                        "). Install it from /chrome, then load the folder it "
                        "names in your normal Chrome profile and keep that Chrome "
                        "window open.")
                (string "Timed out after " timeout "s: the Chrome extension is polling "
                        "(last seen " (math/floor age) "s ago) but did not pick up this command in "
                        "time. Retry; if it persists, reload 'Nodecode Chrome Connector' "
                        "at chrome://extensions.")))))))))

# ------------------------------------------------------------- HTTP plumbing

(def- reasons
  {200 "OK" 400 "Bad Request" 401 "Unauthorized" 403 "Forbidden" 404 "Not Found"
   413 "Payload Too Large" 500 "Internal Server Error" 504 "Gateway Timeout"})

(defn- read-request
  "CONN's request: @{:method :path :query :headers :body} with :body-problem
  [STATUS TEXT] when its body was refused; nil for no request."
  [conn]
  (def buf @"")
  (var head-end nil)
  (while (and (nil? head-end) (< (length buf) 65536) (:read conn 4096 buf))
    (set head-end (string/find "\r\n\r\n" buf)))
  (when head-end
    (def lines (string/split "\r\n" (string/slice buf 0 head-end)))
    (def [method target] (string/split " " (first lines)))
    (def headers @{})
    (each l (slice lines 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    (def want (or (scan-number (get headers "content-length" "0")) 0))
    (def q (string/find "?" (or target "")))
    (def req @{:method method :headers headers
               :path (if q (string/slice target 0 q) (or target ""))
               :query (if q (string/slice target (inc q)) "")
               :content-length want})
    (def have (- (length buf) head-end 4))
    (if (> want max-body-bytes)
      # Refused unread: drained, never kept, so the client reads the answer.
      (do (var left (- want have))
        (def scratch @"")
        (while (and (pos? left) (:read conn (min left 65536) (buffer/clear scratch)))
          (-= left (length scratch)))
        (put req :body-problem [413 "request body too large"]))
      (do (while (and (< (- (length buf) head-end 4) want) (:read conn (min 65536 (- want (- (length buf) head-end 4))) buf)))
        (put req :body (string/slice buf (+ head-end 4) (min (length buf) (+ head-end 4 want))))
        (when (< (length (req :body)) want) (put req :body-problem [400 "request body ended early"]))))
    req))

(defn- write-response [conn resp]
  (def body (string (or (resp :body) "")))
  (def status (or (resp :status) 200))
  (def out @"")
  (buffer/push out "HTTP/1.1 " (string status) " " (get reasons status "Status") "\r\n")
  (eachp [k v] (merge (or (resp :headers) {}) {"content-length" (string (length body)) "connection" "close"})
    (when v (buffer/push out k ": " v "\r\n")))
  (buffer/push out "\r\n" body)
  (try (:write conn out) ([_] nil)))

(defn- json-response [status object &opt headers]
  {:status status
   :headers (merge {"content-type" "application/json; charset=utf-8" "cache-control" "no-store"} (or headers {}))
   :body (json/encode object)})

(defn- refusal [status text &opt cors]
  (json-response status {"ok" false "error" text} cors))

(defn- read-body-json
  "REQ's body decoded => [OBJECT] or [nil STATUS TEXT] naming the refusal."
  [req]
  (cond
    (req :body-problem) [nil ;(req :body-problem)]
    (zero? (req :content-length)) [nil 400 "request body required"]
    (try [(json/decode (req :body))]
      ([e] [nil 400 (string "invalid JSON: " e)]))))

(defn- header [req name] (get-in req [:headers name]))

(defn- authorized? [b req]
  (def h (or (header req "authorization") ""))
  (def scheme "Bearer ")
  (and (pos? (length (b :secret)))
       (> (length h) (length scheme))
       (= (string/ascii-lower scheme) (string/ascii-lower (string/slice h 0 (length scheme))))
       (secret= (b :secret) (string/trim (string/slice h (length scheme))))))

(defn- foreign-origin?
  "Pin ORIGIN as B's extension when none is pinned yet; => whether ORIGIN is
  another one.  Asked only of an authenticated request."
  [b origin]
  (and (pos? (length origin))
       (do (unless (b :extension-origin) (put b :extension-origin origin))
         (not= origin (b :extension-origin)))))

(defn- note-seen
  "Record the request's client; => whether it is this bridge's extension."
  [b req]
  (def params (query-params (req :query)))
  (def raw (get params "name"))
  (def name (when raw (url-decode raw)))
  (def instance (get params "instance"))
  (if (or (nil? name) (string/has-prefix? (b :name) name))
    (do (put b :last-seen (now))
      (when name (put b :client-name name))
      (when (and instance (pos? (length instance))) (put (b :instances) instance (b :last-seen)))
      true)
    (do (put b :foreign-seen (now))
      (put b :foreign-name name)
      false)))

(defn- status-object [b]
  {"url" (bridge-url b) "version" (b :version) "mode" "server"
   "connected" (bridge-connected? b)
   "lastSeenAt" (if-let [s (b :last-seen)] (math/floor s) :null)
   "clientName" (or (b :client-name) :null)
   "chromeProfiles" (profile-count b)
   "foreignClient" (or (b :foreign-name) :null)
   "unauthorizedPollAt" (if-let [s (b :unauthorized-seen)] (math/floor s) :null)
   "queuedCommands" (length (b :queue))
   "pendingCommands" (length (b :pending))})

(defn- long-poll
  "GET /next: the oldest queued command, else park until one comes; \"none\"
  at the deadline, on stop, or when the client hangs up."
  [b req conn answer]
  (def deadline (+ (now) long-poll-seconds))
  (def ours (note-seen b req))
  (def ch (ev/chan 16))
  (var gone false)
  (def version (b :version))
  (defn none [] (answer {"type" "none" "expectedExtensionVersion" version}))
  # A long-poll client sends nothing after its request, so a read that
  # ends is its hang-up.
  (ev/go (fn [] (try (unless (:read conn 1) (set gone true) (ev/give ch :gone))
                  ([_] (set gone true) (try (ev/give ch :gone) ([_] nil))))))
  (put (b :parked) ch true)
  (defer (do (put (b :parked) ch nil) (drop-item (b :waiters) ch))
    (if (not ours)
      # Another extension's poll waits out its deadline without a command:
      # answered at once, it would poll again at once.
      (do (while (and (not (b :stopping)) (not gone) (pos? (- deadline (now))))
            (take-within ch (- deadline (now))))
        (none))
      (do
        (var woken false)
        (var out nil)
        (while (nil? out)
          (cond
            # A poll whose Chrome was killed passes on the wake it took, so a
            # live poll gets the command.
            gone (do (when woken (wake-one b)) (set out (none)))
            (pos? (length (b :queue)))
            # One turn of the event loop first, so a hang-up that already
            # happened is seen before a command goes down a dead connection.
            (do (ev/sleep 0)
              (when (and (not gone) (pos? (length (b :queue))))
                (let [p (get (b :queue) 0)]
                  (array/remove (b :queue) 0)
                  (put p :delivered-at (now))
                  (set out (answer {"type" "command"
                                    "command" {"id" (p :id) "action" (p :action) "params" (p :params)}
                                    "expectedExtensionVersion" version})))))
            (let [left (- deadline (now))]
              (if (or (b :stopping) (<= left 0))
                (set out (none))
                (do (array/push (b :waiters) ch)
                  (def v (take-within ch left))
                  (drop-item (b :waiters) ch)
                  (when (= v :wake) (set woken true)))))))
        out))))

(defn- bridge-app
  "B's routes: a closed table over method and path."
  [b]
  (fn [req conn]
    (def method (req :method))
    (def path (req :path))
    (def origin (or (header req "origin") ""))
    (def version (b :version))
    # CORS only for an extension Origin; without expose-headers the version
    # handshake no-ops.
    (def cors (when (string/has-prefix? "chrome-extension://" origin)
                {"access-control-allow-origin" origin
                 "access-control-allow-methods" "GET,POST,OPTIONS"
                 "access-control-allow-headers" "content-type, authorization"
                 "access-control-expose-headers" "x-pi-chrome-version"
                 "vary" "origin"}))
    (def next? (and (= method "GET") (= path "/next")))
    (def result? (and (= method "POST") (= path "/result")))
    (def command? (and (= method "POST") (= path "/command")))
    (defn answer [object] (json-response 200 object (merge {"x-pi-chrome-version" version} (or cors {}))))
    (cond
      # pi-chrome isBrowserOriginAllowed: an extension's Origin, else
      # sec-fetch-site none/same-origin.
      (and (or (= method "OPTIONS") next? result?)
           (if (pos? (length origin))
             (nil? cors)
             (not (index-of (or (header req "sec-fetch-site") "") ["" "none" "same-origin"]))))
      (refusal 403 "browser origin not allowed")
      (= method "OPTIONS") (json-response 200 {"ok" true} cors)
      (and (= method "GET") (= path "/status")) (json-response 200 (status-object b))
      # A poll without the secret takes nothing: "none" at once with the
      # version, so an extension older than the secret reloads onto the
      # build that sends it.
      (and next? (not (authorized? b req)))
      (do (put b :unauthorized-seen (now))
        (answer {"type" "none" "reason" "unauthorized" "expectedExtensionVersion" version}))
      (and result? (not (authorized? b req)))
      (refusal 401 "the bridge secret is missing or wrong" cors)
      (and (or next? result?) (foreign-origin? b origin))
      (refusal 403 "another extension holds this bridge" cors)
      next? (long-poll b req conn answer)
      result?
      (let [[body status text] (read-body-json req)
            id (when (dictionary? body) (jv body :string "id"))
            p (when id (get (b :pending) id))]
        (when body (note-seen b req))
        (cond
          (nil? body) (refusal status text cors)
          (nil? p) (refusal 404 "unknown command id" cors)
          (do
            (if (= true (get body "ok"))
              (put p :result (get body "result"))
              (put p :error-text (or (jv body :text "error") "Chrome extension command failed")))
            (ev/give (p :done) :done)
            (json-response 200 {"ok" true} cors))))
      # Host-to-host, pi-chrome isLocalProcessRequest: no Origin, no
      # sec-fetch-site.
      (and command? (or (header req "origin") (header req "sec-fetch-site")))
      (refusal 403 "Chrome commands are accepted only from local processes")
      (and command? (not (authorized? b req)))
      (refusal 401 "the bridge secret is missing or wrong")
      command?
      (let [[body status text] (read-body-json req)
            action (when (dictionary? body) (jv body :text "action"))
            params (when (dictionary? body) (jv body :object "params"))
            ms (when (dictionary? body) (jv body :number "timeoutMs"))
            timeout (if ms (/ ms 1000) send-timeout-seconds)]
        (cond
          (nil? body) (refusal status text)
          (nil? action) (refusal 400 "Missing command action")
          (try
            (let [r (bridge-send b action params :timeout timeout)]
              (json-response 200 {"ok" true "result" (if (nil? r) :null r)}))
            ([e fib]
              (reraise-unless-chrome e fib)
              # KIND and DETAIL: a relay signals again what this send did.
              (def [kind report] (chrome-error e))
              (def prefix (string action " failed: "))
              (json-response 504 {"ok" false "error" report "kind" kind
                                  "detail" (if (and (= kind "command-failed") (string/has-prefix? prefix report))
                                             (string/slice report (length prefix)) report)})))))
      (json-response 404 {"error" "not found"}))))

# ------------------------------------------------------------- lifecycle

(defn- port-taken? [e] (and (bytes? e) (string/has-suffix? "is already bound" e)))

(defn- bind-port
  "A listener on 127.0.0.1:PORT, or the already-bound refusal when a process
  answers there.  Bound with address reuse, so the connections a previous
  bridge left in TIME_WAIT do not hold the port for a minute."
  [port]
  (def taken (string "chrome bridge: 127.0.0.1:" port " is already bound"))
  (when (try (do (net/close (net/connect "127.0.0.1" (string port))) true) ([_] false))
    (error taken))
  (try (net/listen "127.0.0.1" (string port)) ([_] (error taken))))

(defn start-bridge
  "Serve OPTS :port (default bridge-port) advertising :version (the vendored
  manifest's), handing commands only to a poll whose client name starts
  with :name, and moving one only for a request carrying :secret as its
  Bearer.  :extension-origin, when given, is the only Origin such a request
  may carry; without it the first one to authenticate is pinned.  => the
  bridge."
  [&opt opts]
  (def opts (or opts {}))
  (def port (or (opts :port) bridge-port))
  (def b @{:kind :bridge :port port :version (or (opts :version) "0.0.0")
           :name (or (opts :name) "Nodecode Chrome Connector")
           :secret (or (opts :secret) (make-bridge-secret))
           :extension-origin (opts :extension-origin)
           :queue @[] :pending @{} :waiters @[] :parked @{} :instances @{}
           :stopping false})
  (def listener (bind-port port))
  (def app (bridge-app b))
  (put b :listener listener)
  (put b :acceptor
       (ev/go (fn []
                (try
                  (forever
                    (def conn (net/accept listener))
                    (ev/go (fn []
                             (try
                               (when-let [req (read-request conn)]
                                 (write-response conn (try (app req conn)
                                                        ([e] (json-response 500 {"error" (string e)})))))
                               ([_] nil))
                             (try (:close conn) ([_] nil)))))
                  ([_] nil)))))
  b)

(var stop-relay nil)

(defn stop-bridge
  "Fail every pending send, wake parked polls so they answer \"none\" now,
  and close the port.  A relay stops relaying and watching.  Idempotent."
  [b]
  (if (relay? b)
    (stop-relay b)
    (do
      (put b :stopping true)
      (eachp [_ p] (b :pending)
        (put p :error-text "Chrome bridge stopped")
        (ev/give (p :done) :done))
      (table/clear (b :pending))
      (array/clear (b :queue))
      (eachp [ch _] (table/clone (b :parked)) (try (ev/give ch :stop) ([_] nil)))
      # Closing the listener ends the accept loop.
      (when-let [l (b :listener)] (put b :listener nil) (try (net/close l) ([_] nil)))
      true)))

# ------------------------------------------------------------- the relay

(defn take-over
  "When RELAY's port binds now, the bridge started on it replaces RELAY as
  the live bridge and RELAY stands down.  => the live bridge after."
  [relay]
  (when (and (= bridge relay) (not (relay :stopping)))
    (try (do (set bridge (start-bridge (relay :start-args)))
           (put relay :stopping true))
      ([_] nil)))
  bridge)

(defn- watch-port
  "Until RELAY stops or stands down, try its port every reclaim-seconds."
  [relay]
  (ev/go (fn []
           (try
             (while (not (relay :stopping))
               (take-within (relay :wake) reclaim-seconds)
               (unless (relay :stopping) (try (take-over relay) ([_] nil))))
             ([_] nil)))))

(defn open-bridge
  "Serve the port with start-bridge's OPTS => the bridge; when another process
  serves it, => a relay through that one, watching the port."
  [&opt opts]
  (def opts (merge {:port bridge-port :secret (make-bridge-secret)} (or opts {})))
  (try (start-bridge opts)
    ([e fib]
      (unless (port-taken? e) (propagate e fib))
      (def relay @{:kind :relay :port (opts :port) :secret (opts :secret) :start-args opts :stopping false
                   :wake (ev/chan 4)})
      (put relay :watcher (watch-port relay))
      relay)))

(defn live-bridge
  "The live bridge, once a relay whose port is free now has taken it over."
  []
  (if (relay? bridge) (take-over bridge) bridge))

(set stop-relay
     (fn [relay]
       (put relay :stopping true)
       (try (ev/give (relay :wake) :stop) ([_] nil))
       true))

(defn close-bridge
  "Stop the one live bridge or relay, if there is one."
  []
  (when-let [b bridge]
    (set bridge nil)
    (stop-bridge b)))

(defn- relay-url [relay path] (string "http://127.0.0.1:" (relay :port) path))

(defn refused-secret-text [relay]
  (string "127.0.0.1:" (relay :port) " is served by a Chrome bridge in another process that refuses "
          "this home's secret: a nodecode of another home, or a pi-chrome host. Chrome "
          "works from the process that serves it."))

(set relay-send
     (fn [relay action params &named timeout]
       (def timeout (or timeout send-timeout-seconds))
       (when (relay :stopping) (offline))
       (def resp
         (try
           (http/request {:method "POST" :url (relay-url relay "/command")
                          :headers {"authorization" (string "Bearer " (relay :secret))
                                    "content-type" "application/json"}
                          :body (json/encode {"action" action "params" (or params @{})
                                              "timeoutMs" (math/round (* timeout 1000))})
                          # The owner holds the exchange for the whole send.
                          :timeout (+ timeout 10)})
           ([e fib]
             (cond
               (= e registry/cancel-signal) (propagate e fib)
               (and (bytes? e) (string/find "refused" (string e))) :refused
               (= e "deadline expired")
               (timed-out (string "Timed out after " timeout "s: the process serving 127.0.0.1:"
                                  (relay :port) " did not answer."))
               (propagate e fib)))))
       (if (= resp :refused)
         # The owner is gone: take the port and send from here.
         (let [b (take-over relay)]
           (if (bridge? b)
             (bridge-send b action params :timeout timeout)
             (offline (string "The process serving 127.0.0.1:" (relay :port) " is gone and "
                              "another took the port; retry."))))
         (let [body (try (json/decode (resp :body)) ([_] nil))
               status (resp :status)
               field (fn [k] (when (dictionary? body) (jv body :text k)))]
           (cond
             (and (= status 200) (dictionary? body)) (get body "result")
             (= status 401) (offline (refused-secret-text relay))
             (let [detail (or (field "detail") (field "error")
                              (string "the bridge on 127.0.0.1:" (relay :port) " answered HTTP " status))]
               (case (field "kind")
                 "timeout" (timed-out detail)
                 "offline" (offline detail)
                 (command-failed action detail))))))))

(defn relay-owner
  "What the process serving RELAY's port says => [STATUS ACCEPTED]: its
  /status object or nil, and whether it takes this home's secret."
  [relay]
  # A POST /command without an action is refused after the secret is
  # checked: 400 says the secret holds, 401 that it does not.
  (defn ask [req]
    (try (http/request (merge {:timeout 3} req))
      ([e fib] (when (= e registry/cancel-signal) (propagate e fib)) nil)))
  (def st (ask {:method "GET" :url (relay-url relay "/status")}))
  (def probe (ask {:method "POST" :url (relay-url relay "/command")
                   :headers {"authorization" (string "Bearer " (relay :secret))
                             "content-type" "application/json"}
                   :body "{}"}))
  [(when (and st (= 200 (st :status)))
     (let [o (try (json/decode (st :body)) ([_] nil))] (when (dictionary? o) o)))
   (and probe (= 400 (probe :status)))])

# ================================================================ formats
# pi-chrome's formatChromeSnapshot / formatChromeInspect /
# summarizeActionResult, section by section, with the same line grammar --
# `- <uid> <role|tag>[ [flags]] <label>[ in <ctx>] @ <x>,<y> <w>x<h>` --
# because uids and rects are what click and the x,y fallback consume.

(defn- rect-text [rect]
  (if (dictionary? rect)
    (string (str (jv rect :number "x")) "," (str (jv rect :number "y")) " "
            (str (jv rect :number "width")) "x" (str (jv rect :number "height")))
    "?"))

(defn- label-of [el & ks] (some |(jv el :text $) ks))

(defn- flag-text [el]
  (def flags @[])
  (when (jv el :boolean "disabled") (array/push flags "disabled"))
  (when-let [occluded (jv el :object "occluded")]
    (array/push flags (string "occluded-by-" (or (jv occluded :text "tag") "?"))))
  (if (empty? flags) "" (string " [" (string/join flags ",") "]")))

(defn- element-line [el]
  (def context (jv el :object "context"))
  (string "- " (str (jv el :text "uid")) " " (or (label-of el "role" "tag") "element")
          (flag-text el) " " (one-line (label-of el "label" "selector"))
          (if (and context (jv context :text "label"))
            (string " in " (str (jv context :text "uid")) " " (one-line (jv context :text "label") 60))
            "")
          " @ " (rect-text (jv el :object "rect"))))

(defn- report
  "BUILD's lines (it gets LINE, SECTION and LISTING) as one text clipped at
  LIMIT; a VALUE that is not an object reads as its clipped JSON."
  [value limit build]
  (if (dictionary? value)
    (let [lines @[]
          line (fn [& parts] (array/push lines (string ;parts)))
          section (fn [title] (array/push lines (string "\n## " title)))
          listing (fn [title items cap row]
                    (when items
                      (section title)
                      (each item (take cap items) (row item))))]
      (build line section listing)
      (clip (string/join lines "\n") limit))
    (clip (pretty value) limit)))

(defn format-snapshot
  "pi-chrome's formatChromeSnapshot with tighter budgets; :full is JSON."
  [snapshot &opt limit]
  (def limit (or limit default-limit))
  (def mode (if (dictionary? snapshot) (or (jv snapshot :text "mode") "") ""))
  (if (= mode "full")
    (clip (pretty snapshot) (max limit 7000))
    (report snapshot limit
      (fn [line section listing]
        (line "# Chrome snapshot" (if (pos? (length mode)) (string " (" mode ")") ""))
        (line (or (jv snapshot :text "title") "(untitled)"))
        (when (jv snapshot :text "url") (line (jv snapshot :text "url")))
        (when-let [v (jv snapshot :object "viewport")]
          (line "viewport=" (str (jv v :number "width")) "x" (str (jv v :number "height"))
                " scroll=" (or (jv v :number "scrollX") 0) "," (or (jv v :number "scrollY") 0)))
        (when-let [modal (jv snapshot :object "summary" "modal")]
          (line "modal: " (str (jv modal :text "uid")) " " (one-line (jv modal :text "label"))))
        (when-let [focused (jv snapshot :object "summary" "focused")]
          (line "focused: " (str (jv focused :text "uid")) " " (or (jv focused :text "role") "")
                " " (one-line (jv focused :text "label"))))
        (listing "Hints" (jarray snapshot "summary" "hints") 6
                 (fn [hint] (line "- " (one-line hint 200))))
        # Changes since the previous snapshot of this page.
        (def diff (jv snapshot :object "diff"))
        (when (and diff (not (jv diff :boolean "firstSnapshot")))
          (def items
            @[;(map (fn [c] (if (= (jv c :text "kind") "textChanged")
                              "text changed"
                              (string (str (jv c :text "kind")) ": " (one-line (jv c :any "before") 50)
                                      " -> " (one-line (jv c :any "after") 50))))
                    (or (jarray diff "changes") []))
              ;(map (fn [e] (string "added " (str (jv e :text "uid")) " " (or (jv e :text "role") "")
                                   " " (one-line (jv e :text "label"))))
                    (take 4 (or (jarray diff "added") [])))
              ;(map (fn [u] (string "updated " (str (jv u :text "uid")) " "
                                   (one-line (or (jv u :text "after" "label") (jv u :text "before" "label")))))
                    (take 4 (or (jarray diff "updated") [])))])
          (listing "Changed since last snapshot" (when (not (empty? items)) items) 10
                   (fn [item] (line "- " item))))
        # Query matches.
        (listing (string "Matches for " (json/encode (or (jv snapshot :text "query") "")))
                 (jarray snapshot "matches") 12
                 (fn [m]
                   (def kind (jv m :text "kind"))
                   (cond
                     (= kind "text")
                     (line "- " (str (jv m :text "uid")) " text " (one-line (jv m :text "text"))
                           " @ " (rect-text (jv m :object "rect")))
                     (= kind "region")
                     (line "- " (str (jv m :text "uid")) " region " (one-line (jv m :text "label"))
                           " headings=" (string/join (map |(one-line $ 50) (or (jarray m "headings") [])) " | "))
                     (line "- " (str (jv m :text "uid")) " " (or (label-of m "role" "tag") "element")
                           (if (jv m :boolean "disabled") " disabled" "")
                           " " (one-line (label-of m "label" "selector")) " @ " (rect-text (jv m :object "rect"))))))
        # Page map.
        (def page-map (jv snapshot :object "pageMap"))
        (when (and (= mode "pageMap") page-map)
          (section "Page map")
          (each region (take 18 (or (jarray page-map "regions") []))
            (line "- " (str (jv region :text "uid")) " " (str (jv region :text "kind")) ": "
                  (one-line (jv region :text "label")))
            (each action (take 5 (or (jarray region "actions") []))
              (line "  - " (str (jv action :text "uid")) " " (or (jv action :text "role") "")
                    (if (jv action :boolean "disabled") " disabled" "") " " (one-line (jv action :text "label")))))
          (when-let [headings (jarray page-map "headings")]
            (line "\nHeadings:")
            (each h (take 20 headings)
              (line "- " (str (jv h :text "uid")) " h" (or (jv h :number "level") "") " "
                    (one-line (jv h :text "text"))))))
        # Layout / context.
        (def layout (jarray snapshot "layout"))
        (when (and layout (not= mode "changes"))
          (section "Layout / context")
          (each sec (take (if (= mode "pageMap") 18 6) layout)
            (def role (label-of sec "role" "tag"))
            (line "- " (str (jv sec :text "uid")) (if role (string " " role) "") " "
                  (one-line (or (label-of sec "label" "text") "(unnamed section)") 110)
                  " @ " (rect-text (jv sec :object "rect")))
            (def fields (map |(string (str (jv $ :text "uid")) " " (one-line (label-of $ "label" "role") 40))
                             (take 4 (or (jarray sec "fields") []))))
            (def actions (map |(string (str (jv $ :text "uid")) (if (jv $ :boolean "disabled") " disabled" "")
                                       " " (one-line (label-of $ "label" "role") 40))
                              (take 5 (or (jarray sec "actions") []))))
            (unless (empty? fields) (line "  fields: " (string/join fields "; ")))
            (unless (empty? actions) (line "  actions: " (string/join actions "; ")))))
        # Forms.
        (def fields (jarray snapshot "forms" "fields"))
        (def submits (jarray snapshot "forms" "submits"))
        (when (and (or (= mode "forms") fields) (not= mode "pageMap") (or fields submits))
          (section "Forms")
          (each field (take (if (= mode "forms") 40 10) (or fields []))
            (def value (jv field :text "value"))
            (line "- " (str (jv field :text "uid")) " " (or (label-of field "role" "tag") "field")
                  (if (jv field :boolean "required") " required" "")
                  (if (jv field :boolean "invalid") " invalid" "")
                  (if (jv field :boolean "disabled") " disabled" "")
                  " " (one-line (label-of field "label" "selector") 90)
                  (if value (string " value=" (one-line value 50)) "")
                  (if (and (nil? value) (jv field :boolean "valueRedacted")) " value=[redacted]" "")
                  " @ " (rect-text (jv field :object "rect"))))
          (each submit (take 8 (or submits []))
            (line "- " (str (jv submit :text "uid")) " submit/action"
                  (if (jv submit :boolean "disabled") " disabled" "")
                  " " (one-line (label-of submit "label" "selector")) " @ " (rect-text (jv submit :object "rect")))))
        # Visible actions.
        (def elements (when (not= mode "pageMap") (jarray snapshot "elements")))
        (def cap (if (= mode "interactive") 60 25))
        (listing "Visible actions" elements cap (fn [el] (line (element-line el))))
        (when (and elements (> (length elements) cap))
          (line "- ... " (- (length elements) cap) " more; retry with :max-elements or :mode :interactive"))
        # Text snippets.
        (def snippets (when (or (= mode "text") (= mode "auto")) (jarray snapshot "textSnippets")))
        (listing "Text snippets" snippets (if (= mode "text") 40 12)
                 (fn [snip] (line "- " (str (jv snip :text "uid")) " "
                                  (one-line (jv snip :text "text") (if (= mode "text") 240 140)))))
        (when (and snippets (jv snapshot :boolean "textTruncated"))
          (line "- ... page text truncated; retry with :mode :text or :max-text-chars"))
        (line "\nTip: (chrome/snapshot :query \"...\" :mode :interactive|:forms|:page-map|:text|:changes|:full) or :near-uid to zoom in.")))))

(defn format-inspect
  "pi-chrome's formatChromeInspect."
  [inspect &opt limit]
  (report inspect (or limit default-limit)
    (fn [line section listing]
      (def target (or (jv inspect :object "target") @{}))
      (line "# Chrome inspect" (if-let [u (jv target :text "uid")] (string " " u) ""))
      (line (or (label-of target "role" "tag") "element") (flag-text target) " "
            (one-line (label-of target "label" "selector")))
      (when (jv target :text "selector") (line "selector: " (jv target :text "selector")))
      (when (jv target :object "rect") (line "rect: " (rect-text (jv target :object "rect"))))
      (when-let [s (jv inspect :object "clickSuggestion")]
        (line "suggested click: (chrome/click " (json/encode (str (jv s :text "uid"))) ") or :x "
              (str (jv s :number "x")) " :y " (str (jv s :number "y"))))
      (listing "Nearby text" (jarray inspect "nearbyText") 12
               (fn [item] (line "- " (str (jv item :text "uid")) " " (one-line (jv item :text "text") 180))))
      (when-let [form (jv inspect :object "formContext")]
        (section "Form context")
        (each field (take 20 (or (jarray form "fields") []))
          (def value (jv field :text "value"))
          (line "- " (str (jv field :text "uid")) " " (or (label-of field "role" "tag") "field")
                (if (jv field :boolean "disabled") " disabled" "")
                " " (one-line (label-of field "label" "selector"))
                (if value (string " value=" (one-line value 60)) "")
                (if (and (nil? value) (jv field :boolean "valueRedacted")) " value=[redacted]" "")))
        (each action (take 10 (or (jarray form "actions") []))
          (line "- " (str (jv action :text "uid")) " action" (if (jv action :boolean "disabled") " disabled" "")
                " " (one-line (label-of action "label" "selector")))))
      (listing "Nearby actions" (jarray inspect "nearbyActions") 18 (fn [a] (line (element-line a))))
      (listing "Ancestors" (jarray inspect "ancestors") 6
               (fn [a] (line "- " (str (jv a :text "uid")) " " (or (label-of a "role" "tag") "element")
                             " " (one-line (label-of a "label" "selector") 120)))))))

(defn format-tabs
  "One line per tab: id, active marker, group, title, url."
  [tabs]
  (if (indexed? tabs)
    (if (empty? tabs)
      "(no tabs)"
      (string/join
        (map (fn [tab]
               (def group (jv tab :text "group" "title"))
               (string "- " (str (jv tab :any "id")) (if (jv tab :boolean "active") "*" "")
                       (if group (string " [" group "]") "")
                       " " (one-line (or (jv tab :text "title") "(untitled)") 80)
                       "  " (one-line (or (jv tab :text "url") "") 120)))
             tabs)
        "\n"))
    (clip (pretty tabs))))

(defn summarize-action
  "pi-chrome's summarizeActionResult: the soft hints an action's result
  carries, or nil.  pageMutated=false is a coarse heuristic, never a verdict."
  [result]
  (when (dictionary? result)
    (defn explicit-false? [k] (= false (get result k)))
    (def parts @[])
    # A hidden page, or a failed trusted path, gets page-level events: some
    # sites ignore those, so the model hears which it got.
    (when (index-of (jv result :text "input") ["dom" "dom-fallback"])
      (array/push parts (string "page-level events, not trusted input"
                                (if-let [r (jv result :text "reason")] (string " (" (clip r 160) ")") ""))))
    (when (explicit-false? "pageMutated")
      (array/push parts "no coarse DOM change detected (may still have taken effect; verify with :snapshot true)"))
    (when (jv result :boolean "defaultPrevented") (array/push parts "defaultPrevented=true"))
    (when (explicit-false? "elementVisible") (array/push parts "element NOT visible"))
    (when-let [o (jv result :object "occludedBy")]
      (array/push parts (string "occluded by <" (or (jv o :text "tag") "?")
                                (if-let [id (jv o :text "id")] (string "#" id) "") ">")))
    (when (explicit-false? "valueMatches") (array/push parts "input value did not stick"))
    (when (jv result :any "autoplayHint") (array/push parts "autoplay-gated affordance"))
    (unless (empty? parts) (string/join parts "; "))))

(defn format-action
  "\"<verb> <target> - <hints>\" plus the included snapshot when RAW is the
  {result, snapshot} envelope an :include-snapshot call returns."
  [verb target raw &opt limit]
  (def limit (or limit default-limit))
  (def snapshot (when (dictionary? raw) (jv raw :object "snapshot")))
  (def hints (summarize-action (if snapshot (get raw "result") raw)))
  (def head (string verb " " (str target) (if hints (string " - " hints) "")))
  (if snapshot
    (clip (string head "\n\n" (format-snapshot snapshot limit)) limit)
    head))

# ================================================================ surface
# Mono-tool: the model reaches Chrome from eval as plain functions; the
# primer below is their documentation.  Keyword params come as
# alternating keys and values: (chrome/send "page.scroll" :delta-y 800).

(defn- plist [args]
  (when (odd? (length args)) (error "chrome: keyword arguments come in pairs, :key value"))
  (seq [i :range [0 (length args) 2]] [(args i) (args (inc i))]))

(defn- pget [pl k &opt dflt] (if-let [e (find |(= k ($ 0)) pl)] (e 1) dflt))
(defn- phas? [pl k] (truthy? (find |(= k ($ 0)) pl)))
(defn- premove [pl & ks] (filter |(not (index-of ($ 0) ks)) pl))

(defn camel-case
  "TARGET-ID -> \"targetId\"; :include-snapshot -> \"includeSnapshot\"."
  [k]
  (def parts (string/split "-" (string/ascii-lower (string k))))
  (string (first parts)
          ;(map |(if (empty? $) $ (string (string/ascii-upper (string/slice $ 0 1)) (string/slice $ 1)))
                (slice parts 1))))

(defn- wire-value [v]
  (cond
    (or (= v true) (= v false) (string? v) (number? v) (dictionary? v)) v
    (keyword? v) (camel-case v)
    (indexed? v) (map wire-value v)
    (string v)))

(defn wire-params
  "The JSON object the extension receives for ACTION from the pairs PL."
  [action pl session-id foreground]
  # Nil-valued keys are absent; the isolation keys are what pi-chrome's
  # authorizedBridgeSend adds: sessionKey on everything, the session's tab
  # group on page.* and on tab.new/tab.group.  The call's own keys never ride.
  (def object @{})
  (each [k v] (premove pl :session-id :timeout :background :limit)
    (unless (nil? v)
      (put object (if (= k :target) "targetId" (camel-case k)) (wire-value v))))
  (put object "foreground" (truthy? foreground))
  (when session-id
    (put object "sessionKey" (string "session:" session-id))
    (when (string/has-prefix? "page." action)
      (put object "sessionGroupTitle" (string "Nodecode: " session-id))
      (put object "joinSessionGroup" true))
    (when (index-of action ["tab.new" "tab.group"])
      (put object "groupTitle" (string "Nodecode: " session-id))))
  object)

# --- a session's background default: /chrome background on|off writes one
# row per session; without it, the section's background.

(defn- background-file [] (paths/home "chrome-background.json"))

(defn- background-rows []
  (or (try (let [t (json/decode (util/slurp-or (background-file) "{}"))] (when (dictionary? t) t)) ([_] nil)) @{}))

(defn session-background
  "SESSION-ID's background default: its row, else the section's."
  [session-id]
  (def row (when (string? session-id) (get (background-rows) session-id)))
  (if (nil? row) background row))

(defn set-session-background [session-id on]
  (def rows (background-rows))
  (put rows session-id (truthy? on))
  (util/write-atomic (background-file) (json/encode rows 2)))

(defn- ambient-session [] (get (dyn :nc/ctx) :session-id))

(defn- call-action
  "Map, send; return the decoded result.  PL may carry :session-id, :timeout
  (seconds) and :background; an unstated :background takes the session's
  default."
  [action pl]
  (assert (string? action) "chrome: an action is a string")
  (def session-id (if (phas? pl :session-id) (pget pl :session-id) (ambient-session)))
  (def bg (if (phas? pl :background) (truthy? (pget pl :background)) (session-background session-id)))
  (bridge-send bridge action (wire-params action pl session-id (not bg))
               :timeout (or (pget pl :timeout) send-timeout-seconds)))

(defn- json-text [value &opt limit] (clip (pretty value) (or limit send-text-limit)))

(defn send
  "Run any extension ACTION with keyword params and return its result as JSON
  text: (chrome/send \"page.scroll\" :delta-y 800)."
  [action & params]
  (def pl (plist params))
  (json-text (call-action action pl) (pget pl :limit send-text-limit)))

(defn snapshot
  "Observe the page: structure, visible actions with uids, forms, text.
  :mode :auto (default) :interactive :forms :page-map :text :changes :full;
  :query ranks matches, :near-uid sorts by proximity."
  [& params]
  (def pl (plist params))
  (format-snapshot (call-action "page.snapshot"
                                [[:mode (pget pl :mode :auto)] [:max-elements (pget pl :max-elements 40)]
                                 ;(premove pl :mode :max-elements)])
                   (pget pl :limit default-limit)))

(defn inspect-element
  "One element in depth: its context, nearby text and actions, form context.
  UID may be nil with :selector \"css\" instead."
  [uid & params]
  (def pl (plist params))
  (format-inspect (call-action "page.inspect" [[:uid uid] ;pl]) (pget pl :limit default-limit)))

(defn- page-action [verb target action head pl & drop]
  (format-action verb target
                 (call-action action [;head [:include-snapshot (when (pget pl :snapshot) true)]
                                      ;(premove pl :snapshot ;drop)])
                 (pget pl :limit default-limit)))

(defn click
  "Click UID (or :selector \"css\", or :x N :y N with UID nil) through Chrome's
  real input layer; :snapshot true returns a fresh snapshot after."
  [uid & params]
  (def pl (plist params))
  (page-action "Clicked" (or uid (pget pl :selector) (string (str (pget pl :x)) "," (str (pget pl :y))))
               "page.click" [[:uid uid]] pl))

(defn type-text
  "Type TEXT as keystrokes into :uid or :selector (or the focused element);
  :enter true presses Enter afterwards."
  [text & params]
  (def pl (plist params))
  (page-action "Typed" (string (ulen text) " chars into " (or (pget pl :uid) (pget pl :selector) "focus"))
               "page.type" [[:text text] [:press-enter (when (pget pl :enter) true)]] pl :enter))

(defn fill-in
  "Set UID's value to TEXT (framework-aware); :submit true submits its form."
  [uid text & params]
  (def pl (plist params))
  (page-action "Filled" (or uid (pget pl :selector))
               "page.fill" [[:uid uid] [:text text] [:submit (when (pget pl :submit) true)]] pl :submit))

(defn press-key
  "Press KEY (\"Enter\", \"Escape\", \"a\", \"ArrowDown\") with :shift :ctrl :alt :meta."
  [k & params]
  (def pl (plist params))
  (page-action "Pressed" k "page.key"
               [[:key k] [:modifiers @{"shiftKey" (truthy? (pget pl :shift)) "ctrlKey" (truthy? (pget pl :ctrl))
                                       "altKey" (truthy? (pget pl :alt)) "metaKey" (truthy? (pget pl :meta))}]]
               pl :shift :ctrl :alt :meta))

(defn navigate
  "Load URL in the session's automation tab and wait for load (:timeout-ms,
  default 15000)."
  [url & params]
  (def pl (plist params))
  (def ms (pget pl :timeout-ms 15000))
  (def tab (call-action "page.navigate" [[:url url] [:timeout-ms ms] [:timeout (+ 2 (/ ms 1000))]
                                         ;(premove pl :timeout-ms :timeout)]))
  (string "Navigated to " url " (tab " (str (jv tab :any "id")) ": "
          (one-line (or (jv tab :text "title") "(untitled)") 80) ")"))

(defn wait-for
  "Wait until :selector matches or :expression is truthy, up to :timeout-ms."
  [& params]
  (def pl (plist params))
  (def selector (pget pl :selector))
  (def ms (pget pl :timeout-ms 10000))
  (def result (call-action "page.waitFor"
                           [[:kind (if selector :selector :expression)] [:value (or selector (pget pl :expression))]
                            [:timeout-ms ms] [:timeout (+ 2 (/ ms 1000))]
                            ;(premove pl :selector :expression :timeout-ms :timeout)]))
  (string "Ready after " (or (jv result :number "elapsedMs") "?") "ms"))

(defn evaluate
  "Evaluate JavaScript EXPRESSION in the page (MAIN world); the JSON value as text."
  [expression & params]
  (def pl (plist params))
  (json-text (call-action "page.evaluate" [[:expression expression] [:await-promise true] ;pl])
             (pget pl :limit default-limit)))

(defn tabs
  "Every open tab, one per line (id, * for active, [group], title, url)."
  [& params]
  (format-tabs (call-action "tab.list" (plist params))))

(var- screenshot-counter 0)

(defn- screenshot-path [fmt]
  (def dir (or screenshot-dir (paths/home "chrome-screenshots")))
  (util/mkdirp dir)
  (def d (os/date (os/time) true))
  (util/path-join dir (string/format "%04d%02d%02d-%02d%02d%02d-%d.%s"
                                     (d :year) (inc (d :month)) (inc (d :month-day))
                                     (d :hours) (d :minutes) (d :seconds)
                                     (++ screenshot-counter) fmt)))

(defn- write-data-url [data-url path]
  (def comma (string/find "," data-url))
  (spit path (util/base64-decode (string/slice data-url (if comma (inc comma) 0))))
  path)

(defn screenshot
  "Capture the viewport (or :full-page true as tiles) to a file; returns the
  PATH.  No image reaches the model -- (look PATH) shows it."
  [& params]
  (def pl (plist params))
  (def fmt (pget pl :format :png))
  (def fmt-name (string/ascii-lower (string fmt)))
  (def full (truthy? (pget pl :full-page)))
  (def result (call-action "page.screenshot"
                           [[:format fmt] [:full-page (when full true)]
                            [:timeout (if full 120 send-timeout-seconds)]
                            ;(premove pl :format :full-page :timeout)]))
  (def tiles (jarray result "tiles"))
  (cond
    (jv result :text "dataUrl")
    (string "Saved Chrome screenshot to " (write-data-url (jv result :text "dataUrl") (screenshot-path fmt-name)))
    tiles
    (let [base-file (screenshot-path fmt-name)
          base (string/slice base-file 0 (- (length base-file) (length fmt-name) 1))
          paths (seq [[i tile] :pairs tiles]
                  (write-data-url (or (jv tile :text "dataUrl") "") (string base "-tile" i "." fmt-name)))]
      (spit (string base ".json")
            (pretty {"tiles" paths "dimensions" (or (jv result :object "dimensions") :null)}))
      (string "Saved " (length paths) " full-page tiles as " base "-tile*." fmt-name
              " (manifest " base ".json); tiles are not stitched"))
    (command-failed "page.screenshot" "screenshot returned no dataUrl")))

(defn- extension-line [connected age profiles client-name]
  (cond (< 1 profiles) (profiles-line profiles)
        (nil? age) "never polled"
        connected (string "connected (" (or client-name "unnamed") ", last poll " (math/floor age) "s ago)")
        (string "not polling (last seen " (math/floor age) "s ago)")))

(defn chrome-status
  "Bridge, extension and this session's background default, as text."
  [& params]
  (def pl (plist params))
  (def session-id (if (phas? pl :session-id) (pget pl :session-id) (ambient-session)))
  (def b (live-bridge))
  (def out @"")
  (cond
    (nil? b) (buffer/push out "bridge: not running (cell not started)\n")
    (relay? b)
    (let [[owner accepted] (relay-owner b)]
      (cond
        accepted
        (let [seen (when owner (jv owner :number "lastSeenAt"))
              age (when seen (- (os/time) seen))
              profiles (or (when owner (jv owner :integer "chromeProfiles")) 0)]
          (buffer/push out "bridge: " (bridge-url b) ", served by another process; this one relays to it "
                       "(advertising extension " (or (when owner (jv owner :text "version")) "?") ")\nextension: "
                       (extension-line (when owner (jv owner :boolean "connected")) age profiles
                                       (when owner (jv owner :text "clientName")))
                       "\n"))
        owner (buffer/push out "bridge: " (refused-secret-text b) "\n")
        (buffer/push out "bridge: " (bridge-url b) " is held by a process that is not a Chrome bridge\n")))
    (buffer/push out "bridge: " (bridge-url b) " (advertising extension " (b :version) ")\nextension: "
                 (extension-line (bridge-connected? b) (poll-age-seconds b) (profile-count b) (b :client-name))
                 "\n"))
  (buffer/push out "session " (or session-id "none bound") ": background "
               (if (session-background session-id) "on" "off"))
  (string out))

# ================================================================ the cell

(def primer
  "What (help :chrome) answers while the cell runs."
  `Chrome control through the chrome cell: it drives the user's real, signed-in
Chrome profile via a companion extension. Everything is a Janet function bound
in eval as chrome/NAME, with keyword params as :key value pairs. Every function
returns a string.

  (chrome/snapshot :mode :query :near-uid :containing-text :role-filter :max-elements :limit)
      mode: :auto (default) :interactive :forms :page-map :text :changes :full
      :query "merge button" ranks matches; :near-uid "el-12" sorts by proximity
  (chrome/inspect "el-12")                   one element in depth: context, nearby text/actions
  (chrome/click "el-12" :snapshot true)       or (chrome/click nil :selector "css") / (chrome/click nil :x N :y N)
  (chrome/type "text" :uid "el-4" :selector "css" :enter true :snapshot true)
  (chrome/fill "el-3" "text" :submit true :snapshot true)
  (chrome/key "Enter" :shift true :ctrl true :alt true :meta true :snapshot true)
  (chrome/navigate "https://..." :timeout-ms 15000)
  (chrome/wait-for :selector "css" :expression "js" :timeout-ms 10000)
  (chrome/evaluate "document.title")          JSON-serializable value, as text
  (chrome/screenshot :format :png :full-page true)   saves a file and returns its PATH; (look PATH) shows it
  (chrome/tabs)  (chrome/status)
  (chrome/send "page.scroll" :delta-y 800)    raw access to any extension action; keyword params
      map to camelCase (:include-snapshot -> includeSnapshot, :target -> targetId); returns the
      result as JSON text. Actions: tab.list/new/activate/close/group/ungroup, page.hover/drag/
      tap/upload/scroll, page.console.list, page.network.list, page.network.get, page.probe.
All actions accept :background (default true: Chrome keeps its focus; false lets the user watch)
and :target / :url-includes / :title-includes to address an existing tab.

Rules:
1. Snapshot before you click or type. Prefer uids over selectors; uids come from the latest
   snapshot and die on navigation, so re-snapshot after navigate or a page-changing click.
2. Pass :snapshot true on click/type/fill/key to verify in one round trip.
3. Without a target, actions run in this session's own automation tab, never the user's
   active tab.
4. Calls block until Chrome answers (usually under 3 s). For navigate, wait-for, screenshot
   and slow pages pass yield_time_ms 40000 on the eval call so the form is not
   backgrounded; if it ever continues in the background, (eval-await N) - never re-send the action.
5. CHROME-OFFLINE or a timeout naming the extension: ask the user to run /chrome doctor
   (or /chrome onboard when the extension was never loaded).
6. Output is capped near 6000 characters; zoom with :mode, :query, :near-uid or :limit.
7. Native file pickers, permission prompts and other browser chrome cannot be driven.`)

(var chrome-openers
  "The commands /chrome onboard tries, in order, to show chrome://extensions."
  (case (os/which)
    :macos [["open" "-a" "Google Chrome" "chrome://extensions"] ["open" "-a" "Chromium" "chrome://extensions"]]
    :windows []
    (map |[$ "chrome://extensions"] ["google-chrome-stable" "google-chrome" "chromium" "chromium-browser"])))

(var folder-revealer
  "The command /chrome onboard prefixes to the extension folder to show it in
  the file manager, or nil."
  (when (= :macos (os/which)) ["open" "-R"]))

(defn shipped-extension-directory [] (util/path-join cell-dir "browser-extension"))

(defn extension-directory
  "The folder the operator loads unpacked: a copy under the home, because
  Chrome reloads an unpacked extension from the folder it was loaded from."
  []
  (paths/home "chrome-extension"))

(defn manifest-field [dir k]
  (try (jv (json/decode (slurp (util/path-join dir "manifest.json"))) :text k) ([_] nil)))

(defn vendored-extension-version
  "The version in the shipped manifest.json -- what the bridge advertises."
  []
  (or (manifest-field (shipped-extension-directory) "version")
      (error (string "chrome: cannot read " (shipped-extension-directory)))))

(defn install-extension
  "Refresh the loadable copy when its version is not the shipped one; => its
  folder.  The extension loaded from there sees the newer version the
  bridge advertises and reloads itself onto the new files."
  []
  (def source (shipped-extension-directory))
  (def target (extension-directory))
  (unless (= (manifest-field target "version") (vendored-extension-version))
    (util/mkdirp target)
    # manifest.json last: a half-copied folder still reads as the old version.
    (each f (sort-by |(if (= $ "manifest.json") "~" $) (filter |(util/file? (util/path-join source $)) (os/dir source)))
      (spit (util/path-join target f) (slurp (util/path-join source f)))))
  target)

(defn secret-file
  "Where the bridge secret lives: inside the extension's loadable copy, so the
  extension reads it as one of its own files."
  []
  (util/path-join (extension-directory) "bridge-secret.txt"))

(defn extension-id-for-path
  "Chrome's extension ID for PATH's bytes (crx_file::id_util GenerateId): the
  first 32 hex digits of their SHA-256, each digit 0-f spelled a-p."
  [path]
  (string/from-bytes ;(map |(+ (chr "a") (scan-number (string/from-bytes $) 16))
                           (string/slice (util/sha256-hex path) 0 32))))

(defn unpacked-extension-origin
  "The Origin of the extension Chrome loads unpacked from DIR: the ID of its
  absolute, symlink-free path.  Nil on Windows, where that hashing is
  unproved; the bridge pins the first authenticated Origin instead."
  [dir]
  (unless (= :windows (os/which))
    (when-let [real (try (os/realpath dir) ([_] nil))]
      (def trimmed (if (and (> (length real) 1) (string/has-suffix? "/" real)) (string/slice real 0 -2) real))
      (string "chrome-extension://" (extension-id-for-path trimmed)))))

(defn- hex-text? [s] (all |(or (<= 48 $ 57) (<= 97 $ 102) (<= 65 $ 70)) s))

(defn bridge-token
  "This home's bridge secret, minted 0600 on first use and kept across
  restarts.  A local tool posting to /command sends it as `Authorization:
  Bearer <secret>'."
  []
  (def file (secret-file))
  (def text (when (util/file? file) (string/trim (slurp file))))
  (if (and text (>= (length text) 32) (hex-text? text))
    text
    (let [secret (make-bridge-secret)
          tmp (string file ".tmp-" (os/getpid))]
      (util/mkdirp (util/dirname file))
      (def f (os/open tmp :wct 8r600))
      (util/owner-only! tmp 8r600)
      (:write f (string secret "\n"))
      (:close f)
      (util/rename-over tmp file)
      secret)))

(defn- spawn-quiet [argv]
  (def null (os/open (if (= :windows (os/which)) "NUL" "/dev/null") :rw))
  (try (os/spawn argv :p {:in null :out null :err null}) ([_] nil)))

(defn- reap [proc] (ev/go (fn [] (try (os/proc-wait proc) ([_] nil)))))

(defn- open-extensions-page
  "Show chrome://extensions with the first opener that works: one still
  running after a second is a browser it started, reaped when it exits; one
  that exited 0 handed the page to a running browser."
  []
  (var opened false)
  (each argv chrome-openers
    (unless opened
      (when-let [proc (spawn-quiet argv)]
        (def state @{})
        (ev/go (fn [] (put state :code (try (os/proc-wait proc) ([_] -1)))))
        (for _ 0 20 (unless (has-key? state :code) (ev/sleep 0.05)))
        (cond (not (has-key? state :code)) (set opened true)
              (zero? (state :code)) (set opened true)))))
  opened)

# --- subcommands: each answers its text

(defn- relay-line [relay]
  (def [owner accepted] (relay-owner relay))
  (cond
    accepted
    (let [profiles (or (when owner (jv owner :integer "chromeProfiles")) 0)]
      (string "relayed through the process serving 127.0.0.1:" (relay :port) "; "
              (cond (< 1 profiles) (profiles-line profiles)
                    (and owner (jv owner :boolean "connected")) "extension connected"
                    "extension not polling there")))
    owner (refused-secret-text relay)
    (string "127.0.0.1:" (relay :port) " is held by a process that is not a Chrome bridge; "
            "this one takes it over once it is free")))

(defn connection-line
  "Where the bridge and the extension stand, in one line."
  []
  (def b (live-bridge))
  (def profiles (if (bridge? b) (profile-count b) 0))
  (cond
    (nil? b) "bridge not running"
    (relay? b) (relay-line b)
    (< 1 profiles) (profiles-line profiles)
    (bridge-connected? b) "extension connected"
    (foreign-polling? b)
    (string "'" (b :foreign-name) "' is polling instead; remove it at chrome://extensions and install this one from /chrome")
    (unauthorized-polling? b)
    "an extension without this bridge's secret is polling; reload it at chrome://extensions or install it from /chrome"
    (poll-age-seconds b) "extension not polling"
    "extension never polled; install it from /chrome"))

(defn- panel
  "What bare /chrome lists: a line for each thing it does and, for a session,
  whether its Chrome work stays in background tabs (* marks the current)."
  [session-id]
  (def rows @["  /chrome status            the bridge, the extension and this session's tabs"
              "  /chrome doctor            probe the extension: its version, an evaluate, a page"
              "  /chrome onboard           open chrome://extensions and the folder to load unpacked"])
  (when (string? session-id)
    (def on (session-background session-id))
    (array/push rows (string (if on "* " "  ") "/chrome background on     this session's actions work behind whatever you look at")
                (string (if on "  " "* ") "/chrome background off    this session's actions take Chrome's focus")))
  (string/join rows "\n"))

(defn- do-status [session-id]
  (string (connection-line) "; background " (if (session-background session-id) "on" "off") " for this session"))

(defn- do-background [session-id word]
  (if word
    (do (set-session-background session-id (= word "on"))
      (string "Chrome background " word " for this session"))
    (string "Chrome background is " (if (session-background session-id) "on" "off") " for this session\n"
            (panel session-id))))

(defn- authority [location]
  (when-let [i (string/find "://" location)]
    (def rest (string/slice location (+ i 3)))
    (def j (or (string/find "/" rest) (length rest)))
    (def a (string/slice rest 0 j))
    (unless (empty? a) a)))

(defn doctor-report
  "The doctor's line from its three answers."
  [b version value probe]
  (def extension-version (jv version :text "extensionVersion"))
  (def warnings @[])
  (unless (= extension-version (advertised-version b))
    (array/push warnings (string "extension " (str extension-version) " differs from vendored "
                                 (advertised-version b) ": reload it at chrome://extensions")))
  (unless (= value 2) (array/push warnings "evaluate did not answer 2"))
  (unless (= 2 (jv probe :number "arithmetic")) (array/push warnings "page probe failed"))
  (when (jv probe :boolean "webdriver") (array/push warnings "Chrome reports navigator.webdriver to sites"))
  (when (and (bridge? b) (foreign-polling? b))
    (array/push warnings (string "'" (b :foreign-name) "' also polls this port: remove it at chrome://extensions")))
  (def location (jv probe :text "location"))
  (string "Chrome doctor: extension " (str extension-version) " ok, evaluate ok, probe ok ("
          (or (when location (or (authority location) location)) "?") ")"
          (if (empty? warnings) "" (string "; " (string/join (reverse warnings) "; ")))))

(defn- do-doctor
  "pi-chrome's doctor, one line: version probe, evaluate, page probe.  The
  page checks run in a tab of the doctor's own, on the bridge's /status page
  (a fresh tab is about:blank, which no extension may script), closed after."
  []
  (try
    (let [b (or (live-bridge) (offline))
          ask (fn [action & kvs]
                (def object @{"sessionKey" "doctor" "foreground" false})
                (each [k v] (partition 2 kvs) (put object k v))
                (bridge-send b action object :timeout doctor-timeout-seconds))]
      # Asked before there is a tab to close: an extension that does not
      # answer is waited for once, not again by the cleanup.
      (def version (ask "tab.version"))
      (defer (try (ask "automation.cleanup") ([e fib] (when (= e registry/cancel-signal) (propagate e fib))))
        (ask "page.navigate" "url" (string (bridge-url b) "/status"))
        (def value (ask "page.evaluate" "expression" "1+1" "awaitPromise" true))
        (doctor-report b version value (ask "page.probe"))))
    ([e fib]
      (reraise-unless-chrome e fib)
      (string "Chrome doctor: " ((chrome-error e) 1)))))

(defn- do-onboard []
  (def folder (install-extension))
  (open-extensions-page)
  (when folder-revealer
    (when-let [proc (spawn-quiet [;folder-revealer folder])] (reap proc)))
  (string "Load unpacked at chrome://extensions, Developer mode on and left on: " folder
          " (remove any 'Pi Chrome Connector' first)"))

(def- choices "The words /chrome takes." ["status" "background on" "background off" "doctor" "onboard"])

(defn run-subcommand
  "One /chrome invocation => its text.  A word it does not take is raised
  (verbs/read-choice)."
  [args session-id]
  (def [head tail] (verbs/read-choice "chrome" args choices))
  (def [switch] (if (= head "background") (verbs/read-choice "chrome background" tail ["on" "off"]) []))
  (try
    (case head
      nil (string (connection-line) "\n" (panel session-id))
      "status" (do-status session-id)
      "background" (if (string? session-id) (do-background session-id switch) "No session bound to this command")
      "doctor" (do-doctor)
      "onboard" (do-onboard))
    ([e fib]
      (reraise-unless-chrome e fib)
      ((chrome-error e) 1))))

# --- settings

(defn read-settings
  "The settings the cell runs on, from the chrome section CFG; a bad value
  refuses the start."
  [cfg]
  (def cfg (or cfg {}))
  (def enabled (get cfg "enabled" true))
  (unless (boolean? enabled) (error (string "chrome: enabled must be true or false, got " (string/format "%j" enabled))))
  (def bg (get cfg "background" true))
  (unless (boolean? bg) (error (string "chrome: background must be true or false, got " (string/format "%j" bg))))
  (def dir (get cfg "screenshot_dir" "chrome-screenshots"))
  (unless (and (string? dir) (not (empty? dir)))
    (error (string "chrome: screenshot_dir must be a directory path, got " (string/format "%j" dir))))
  # A leading ~/ expands; a relative folder is under the home.
  (def expanded (util/expand-home dir))
  (def resolved (if (util/absolute? expanded) expanded (paths/home expanded)))
  {:enabled enabled :background bg
   :screenshot-dir (if (and (> (length resolved) 1) (string/has-suffix? "/" resolved)) (string/slice resolved 0 -2) resolved)})

(define-cell chrome
  :section ["chrome"]
  :export ["chrome/send" send "Run any extension action: (chrome/send \"page.scroll\" :delta-y 800) => its result as JSON text."]
  :export ["chrome/snapshot" snapshot "Observe the page: (chrome/snapshot :mode :interactive :query \"merge\")."]
  :export ["chrome/inspect" inspect-element "One element in depth: (chrome/inspect \"el-12\")."]
  :export ["chrome/click" click "Click a uid, :selector or :x/:y: (chrome/click \"el-12\" :snapshot true)."]
  :export ["chrome/type" type-text "Type text as keystrokes: (chrome/type \"hello\" :uid \"el-4\" :enter true)."]
  :export ["chrome/fill" fill-in "Set a field's value: (chrome/fill \"el-3\" \"text\" :submit true)."]
  :export ["chrome/key" press-key "Press a key: (chrome/key \"Enter\" :ctrl true)."]
  :export ["chrome/navigate" navigate "Load a URL in the session's automation tab: (chrome/navigate \"https://...\")."]
  :export ["chrome/wait-for" wait-for "Wait for :selector or :expression: (chrome/wait-for :selector \"#done\")."]
  :export ["chrome/evaluate" evaluate "Evaluate JavaScript in the page: (chrome/evaluate \"document.title\")."]
  :export ["chrome/screenshot" screenshot "Capture the viewport (or :full-page true) to a file => its path."]
  :export ["chrome/tabs" tabs "Every open tab, one per line."]
  :export ["chrome/status" chrome-status "The bridge, the extension and this session's background default."]
  :help [:chrome "chrome: the operator's real, signed-in Chrome - snapshot, click, type, navigate" primer]
  :command ["chrome" run-subcommand "Chrome control: the connection, the doctor, the extension, background tabs"
            :args (verbs/choices-usage choices)]
  :start (fn [cfg]
           (def settings (read-settings cfg))
           (when (settings :enabled)
             (set screenshot-dir (settings :screenshot-dir))
             (set background (settings :background))
             (close-bridge)
             (def folder (install-extension))
             (set bridge (open-bridge {:version (vendored-extension-version)
                                       :name (manifest-field (shipped-extension-directory) "name")
                                       :secret (bridge-token)
                                       # The secret lives in that folder, so the extension
                                       # loaded from it is the only one that holds it rightfully.
                                       :extension-origin (unpacked-extension-origin folder)}))
             close-bridge)))
