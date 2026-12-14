# signin.janet -- what every provider cell that signs in with an account
# shares: the kept sign-in, the requests a sign-in makes, PKCE, a browser's
# redirect caught on a loopback port, a device code polled in the
# background, and the panel a /<cell> command answers.
#
# SPDX-License-Identifier: MIT
#
# A sign-in is kept in the shared auth.json under oauth_tokens.<id>, the way
# the cells hub's providers keep theirs (github.com/nodecode-ai/cells, MIT):
# read, one entry set, replaced atomically at mode 0600, every other field
# of the file kept.  A provider cell reads it back through its spec's
# "credential" function (provider/credential), so a key /connect saved
# still answers first.

(import ./util)
(import ./json)
(import ./paths)
(import ./http)
(import ./sys)
(import ./secrets)
(import ./organism)

(defn now "Now, in whole seconds since 1970." [] (math/floor (os/time)))

(defn fail
  "Stop a sign-in or a round with TEXT: a provider error that is no
  transport's, so it is not retried."
  [& parts]
  (error {:provider-error (string ;parts) :retryable false :sign-in true}))

(defn failure-text
  "What failure E says, for a notice or a command's answer."
  [e]
  (cond (and (dictionary? e) (e :provider-error)) (e :provider-error)
        (string? e) e
        (string/format "%q" e)))

# ------------------------------------------------------------ the store

(defn auth-path "Where the shared store is." [] (paths/auth-path))

(defn entry
  "The kept sign-in of provider ID (oauth_tokens.<ID>), or nil when there is
  none or it holds neither an access token nor a key."
  [id &opt path]
  (def auth (try (secrets/read-auth-file (or path (auth-path))) ([_] nil)))
  (def e (get-in auth ["oauth_tokens" id]))
  (when (and (dictionary? e)
             (or (not (util/blank? (e "access_token"))) (not (util/blank? (e "api_key")))))
    e))

(defn save
  "Keep ENTRY as oauth_tokens.<ID>, or take it out when ENTRY is nil. Every
  other field of the store is kept. => ENTRY."
  [id entry &opt path]
  (def path (or path (auth-path)))
  (def auth (or (secrets/read-auth-file path) @{}))
  (def tokens (let [t (get auth "oauth_tokens")] (if (dictionary? t) (table ;(kvs t)) @{})))
  (put tokens id entry)
  (put auth "oauth_tokens" tokens)
  (def dir (util/dirname path))
  (unless (util/dir? dir) (util/mkdirp dir) (util/owner-only! dir 8r700))
  (util/write-atomic path (string (json/encode auth 2) "\n"))
  (util/owner-only! path 8r600)
  entry)

(defn update-entry
  "Merge FIELDS into ID's kept sign-in and keep it. => the entry."
  [id fields &opt path]
  (when-let [e (entry id path)]
    (save id (merge e fields) path)))

(defn expires-in
  "Seconds until ENTRY's expires_at, or nil when it carries none."
  [entry]
  (def at (get entry "expires_at"))
  (when (number? at) (- at (now))))

(defn expired?
  "Whether ENTRY's token has passed its expires_at, or will within MARGIN
  seconds (0)."
  [entry &opt margin]
  (def left (expires-in entry))
  (and left (<= left (or margin 0))))

# ------------------------------------------------------------- requests

(var request-seconds "How long one exchange with a sign-in server may take." 15)

(defn form-encode
  "TEXT percent-encoded as application/x-www-form-urlencoded does."
  [text]
  (def out @"")
  (each c (string text)
    (cond
      (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (index-of c [45 46 95 126])) (buffer/push-byte out c)
      (= c 32) (buffer/push out "+")
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

(defn query
  "PARAMS, [[key value] ...] (a nil value left out), as a query string."
  [params]
  (string/join (seq [[k v] :in params :unless (nil? v)] (string (form-encode k) "=" (form-encode v))) "&"))

(defn with-query "URL with PARAMS added to its query." [url params]
  (def q (query params))
  (if (empty? q) url (string url (if (string/find "?" url) "&" "?") q)))

(defn- form-decode [s]
  (def out @"")
  (var i 0)
  (def n (length s))
  (while (< i n)
    (def c (s i))
    (cond
      (and (= c 37) (<= (+ i 3) n) (scan-number (string/slice s (inc i) (+ i 3)) 16))
      (do (buffer/push-byte out (scan-number (string/slice s (inc i) (+ i 3)) 16)) (+= i 3))
      (= c 43) (do (buffer/push out " ") (++ i))
      (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn query-params
  "The query of URL (or a bare query) as a table, the first of a repeated
  name winning."
  [url]
  (def url (string url))
  (def mark (string/find "?" url))
  (def q (if mark (string/slice url (inc mark) (or (string/find "#" url mark) (length url)))
           (if (string/find "://" url) "" url)))
  (def out @{})
  (each part (string/split "&" q)
    (unless (empty? part)
      (def eq (string/find "=" part))
      (def k (form-decode (if eq (string/slice part 0 eq) part)))
      (unless (out k) (put out k (if eq (form-decode (string/slice part (inc eq))) "")))))
  out)

(defn- without-query [url] (string/slice url 0 (or (string/find "?" url) (length url))))

(defn exchange
  "One request to URL: {:status :json :text :headers}, any status answered as
  a value. :form [[k v] ...] sends a form, :json a JSON body, :body raw text.
  A server that cannot be reached, or does not answer within SECONDS
  (request-seconds), fails the sign-in."
  [method url &named headers form json body seconds]
  (def seconds (or seconds request-seconds))
  (def hs (merge {"accept" "application/json"}
                 (cond form {"content-type" "application/x-www-form-urlencoded"}
                       json {"content-type" "application/json"}
                       {})
                 (or headers {})))
  (def content (cond form (query form) json (json/encode json) body))
  (def r (try (http/request {:method method :url url :headers hs :body content :timeout seconds})
           ([e] (fail (without-query url) (if (or (= e "deadline expired") (= e :cancel))
                                            (string " did not answer within " seconds " s")
                                            (string " could not be reached: " (util/truncate (string e) 200)))))))
  (def text (or (r :body) ""))
  {:status (r :status) :headers (or (r :headers) {}) :text text
   :json (try (json/decode text) ([_] nil))})

(defn ok? "Whether answer R's status is a 2xx." [r] (<= 200 (or (r :status) 0) 299))

(defn error-text
  "What answer R says went wrong: its error_description, error, message or
  status."
  [r]
  (def j (r :json))
  (or (when (dictionary? j)
        (or (j "error_description")
            (when (string? (j "error")) (j "error"))
            (get-in j ["error" "message"])
            (j "message") (j "detail")))
      (let [t (string/trim (or (r :text) ""))] (unless (empty? t) (util/truncate t 200)))
      (string "HTTP " (r :status))))

# ----------------------------------------------- PKCE, state and tokens

(defn base64url "BYTES as unpadded base64url." [bytes]
  (string/trimr (string/replace-all "/" "_" (string/replace-all "+" "-" (util/base64-encode bytes))) "="))

(defn base64url-decode "Unpadded base64url TEXT as bytes, or nil." [text]
  (def s (string/replace-all "_" "/" (string/replace-all "-" "+" (string text))))
  (try (util/base64-decode (string s (string/repeat "=" (% (- 4 (% (length s) 4)) 4)))) ([_] nil)))

(defn pkce
  "[VERIFIER CHALLENGE]: 32 random bytes as base64url, and its S256."
  []
  (def verifier (base64url (sys/random-bytes 32)))
  [verifier (base64url (sys/sha256 verifier))])

(defn random-state "A fresh unguessable state." [] (util/hex (sys/random-bytes 16)))

(defn uuid "A random version 4 UUID." []
  (def b (buffer (sys/random-bytes 16)))
  (put b 6 (bor 0x40 (band (b 6) 0x0f)))
  (put b 8 (bor 0x80 (band (b 8) 0x3f)))
  (def h (util/hex b))
  (string (string/slice h 0 8) "-" (string/slice h 8 12) "-" (string/slice h 12 16) "-"
          (string/slice h 16 20) "-" (string/slice h 20)))

(defn jwt-claims
  "The claims of JWT TOKEN as a table, or nil when it is no JWT."
  [token]
  (when (string? token)
    (def parts (string/split "." token))
    (when (>= (length parts) 2)
      (when-let [raw (base64url-decode (parts 1))]
        (def v (try (json/decode raw) ([_] nil)))
        (when (dictionary? v) v)))))

(defn expiry-of
  "The expires_at a token that lives EXPIRES-IN seconds, or whose JWT says
  exp, is kept with: MARGIN seconds (300) early. Nil when neither says."
  [token &opt expires-in margin]
  (def margin (or margin 300))
  (def exp (get (jwt-claims token) "exp"))
  (cond (and (number? expires-in) (pos? expires-in)) (- (+ (now) (math/floor expires-in)) margin)
        (number? exp) (- (math/floor exp) margin)))

# --------------------------------------------- a browser's redirect

(var open-browser-enabled
  "Whether a sign-in hands its page to a browser here (tests turn it off)."
  true)

(defn browser-command
  "The command that shows URL in a browser here, or nil: $BROWSER, else the
  platform's opener -- on Linux and the BSDs only where a desktop is."
  [url]
  (def browser (string/trim (or (os/getenv "BROWSER") "")))
  (cond
    (not (empty? browser))
    (let [ws (filter |(not (empty? $)) (string/split " " (first (string/split ":" browser))))]
      (unless (empty? ws)
        (if (index-of "%s" ws) (map |(if (= $ "%s") url $) ws) [;ws url])))
    (= :macos (os/which)) ["open" url]
    (= :windows (os/which)) nil
    (or (not (util/blank? (os/getenv "WAYLAND_DISPLAY"))) (not (util/blank? (os/getenv "DISPLAY"))))
    ["xdg-open" url]))

(defn open-browser
  "Hand URL to a browser here, detached. => true when one started."
  [url]
  (when open-browser-enabled
    (if-let [argv (browser-command url)]
      (try (do (os/spawn argv :p {:in :pipe :out :pipe :err :pipe}) true) ([_] nil))
      (when (= :windows (os/which)) (try (sys/open-target url) ([_] nil))))))

(defn- html-escape [text]
  (->> (string text) (string/replace-all "&" "&amp;") (string/replace-all "<" "&lt;")
       (string/replace-all ">" "&gt;") (string/replace-all "\"" "&quot;")))

(defn- respond-page [conn status text &opt location]
  (def body (string "<!doctype html><meta charset=utf-8><title>Nodecode</title><p>" (html-escape text)))
  (:write conn (string "HTTP/1.1 " status " " (case status 200 "OK" 302 "Found" 400 "Bad Request" "Not Found")
                       (if location (string "\r\nLocation: " location) "")
                       "\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: " (length body)
                       "\r\nConnection: close\r\n\r\n" body)))

(defn redirect-answer
  "{:path :code :state :error} a redirect TARGET carries: the address the
  browser landed on, a request target, or a bare code (then :path is nil)."
  [target]
  (def target (string/trim (string target) " \t\r\n<>\"'"))
  (if (not (or (string/find "?" target) (string/find "://" target) (string/has-prefix? "/" target)))
    {:code (unless (empty? target) target)}
    (let [scheme (string/find "://" target)
          start (cond scheme (or (string/find "/" target (+ scheme 3)) (length target))
                      (string/has-prefix? "/" target) 0
                      (or (string/find "/" target) (length target)))
          end (or (string/find "?" target) (string/find "#" target) (length target))
          p (query-params target)
          fragment (when-let [h (string/find "#" target)] (query-params (string/slice target (inc h))))
          v (fn [k] (let [x (or (p k) (get fragment k))] (unless (util/blank? x) x)))]
      {:path (if (< start end) (string/slice target start end) "/")
       :code (or (v "code") (v "authCode")) :state (v "state")
       :error (when-let [e (v "error")] (or (v "error_description") e))})))

(defn close-callback
  "Stop listening for FLOW's redirect."
  [flow]
  (when-let [l (flow :listener)]
    (put flow :listener nil)
    (try (net/close l) ([_] nil))))

(defn- serve-callback [flow conn]
  (defer (try (net/close conn) ([_] nil))
    (try
      (ev/with-deadline 10
        (def buf @"")
        (while (and (not (string/find "\r\n\r\n" buf)) (< (length buf) 65536) (net/read conn 4096 buf)))
        (def line (string/slice buf 0 (or (string/find "\r\n" buf) (length buf))))
        (def target (or (get (string/split " " line) 1) ""))
        (def a (redirect-answer target))
        (cond
          (and (flow :launch) (= (a :path) "/launch"))
          (respond-page conn 302 "Signing in." (flow :launch))
          (not= (a :path) (flow :path)) (respond-page conn 404 "Not found.")
          (and (flow :state) (not= (a :state) (flow :state)))
          (respond-page conn 400 "This answer is not for the sign-in Nodecode started. You can close this tab.")
          (a :error)
          (do (put flow :failure (string "the sign-in was refused: " (util/truncate (a :error) 200)))
            (respond-page conn 200 (string "The sign-in was refused: " (util/truncate (a :error) 200) ". You can close this tab.")))
          (a :code)
          (do (put flow :code (a :code))
            (respond-page conn 200 (string "Nodecode got the answer and finishes signing in to " (flow :title) ". You can close this tab.")))
          (respond-page conn 400 "No authorization code arrived. You can close this tab.")))
      ([_] nil))))

(defn listen-callback
  "Listen on HOST (127.0.0.1) at PORT for a browser's redirect to PATH: at a
  free port when PORT is nil, or taken and not REQUIRED. => the flow
  @{:redirect-uri :port :path :state :title}; its :code is set when the
  redirect arrives, its :failure when the server refused. REDIRECT-HOST
  names the host the redirect address carries (localhost or 127.0.0.1)."
  [title path &named port required host redirect-host state]
  (def host (or host "127.0.0.1"))
  (def flow @{:title title :path path :state state})
  (defn handler [conn] (serve-callback flow conn))
  (def listener
    (if port
      (try (net/server host port handler)
        ([e] (if required (fail "the callback port " port " is taken") (net/server host 0 handler))))
      (net/server host 0 handler)))
  (def at (get (net/localname listener) 1))
  (put flow :listener listener)
  (put flow :port at)
  (put flow :redirect-uri (string "http://" (or redirect-host host) ":" at path))
  flow)

(defn await-code
  "Wait up to SECONDS (300) for FLOW's code; fail when the server refused,
  the flow was cancelled or the time ran out. => the code."
  [flow &opt seconds]
  (def deadline (+ (os/clock :monotonic) (or seconds 300)))
  (var code nil)
  (while (nil? code)
    (when (flow :cancelled) (fail "the sign-in was cancelled"))
    (when-let [f (flow :failure)] (fail f))
    (set code (flow :code))
    (when (and (nil? code) (> (os/clock :monotonic) deadline))
      (fail "no answer from the browser within " (math/round (/ (or seconds 300) 60)) " minutes"))
    (when (nil? code) (ev/sleep 0.05)))
  (close-callback flow)
  code)

(defn paste-code
  "Answer FLOW with an address (or a bare code) pasted where the browser
  could not reach this machine. => nil, or the reason it is refused."
  [flow pasted]
  (def a (redirect-answer pasted))
  (cond (nil? flow) "no sign-in is waiting for a code"
        (a :error) (do (put flow :failure (string "the sign-in was refused: " (a :error))) nil)
        (nil? (a :code)) "that carries no code"
        (and (a :state) (flow :state) (not= (a :state) (flow :state))) "that answer is for another sign-in"
        (do (put flow :code (a :code)) nil)))

# ------------------------------------------------- background sign-ins

(def logins "The sign-in in progress per provider id: @{:cancelled :answer :flow ...}." @{})

(defn waiting "ID's sign-in in progress, or nil." [id] (logins id))

(defn cancel
  "End ID's sign-in in progress. => true when one was."
  [id]
  (when-let [l (logins id)]
    (put logins id nil)
    (put l :cancelled true)
    (when-let [f (l :flow)] (put f :cancelled true) (close-callback f))
    true))

(defn run-login
  "Run WORK, (fn [login]), in the background as ID's sign-in, after ending
  one in progress; LOGIN is its table (WORK checks :cancelled, and may put
  the browser flow it listens with under :flow, closed when it ends). A
  failure stands as a notice under ID until the next sign-in -- its text
  (:failure-text LOGIN), (fn [text]) when given -- unless cancelled; WORK
  says success itself (signed-in clears the notice). => LOGIN."
  [id work &opt login]
  (cancel id)
  (def login (or login @{}))
  (put login :id id)
  (put logins id login)
  (ev/spawn
    (try (work login)
      ([e]
        (unless (login :cancelled)
          (def why (failure-text e))
          (organism/notice (if-let [f (login :failure-text)] (f why) (string id ": sign-in failed: " why))
                           :level :warning :key id))))
    (when-let [f (login :flow)] (close-callback f))
    (when (= login (logins id)) (put logins id nil)))
  login)

(defn poll-device
  "Poll POLL, (fn [] => a result, :wait, or :slow-down), every INTERVAL
  seconds until it answers, LOGIN is cancelled, or DEADLINE (epoch seconds)
  passes. The first poll goes after one interval unless AT-ONCE. => the
  result, or nil when cancelled."
  [login poll interval deadline &named at-once]
  (var interval interval)
  (var result nil)
  (var first true)
  (while (and (nil? result) (not (login :cancelled)))
    (unless (and first at-once) (ev/sleep interval))
    (set first false)
    (when (>= (now) deadline) (fail "the code expired before it was approved; sign in again"))
    (unless (login :cancelled)
      (def r (poll))
      (case r
        :wait nil
        :slow-down (+= interval 5)
        (set result r))))
  (unless (login :cancelled) result))

(defn signed-in
  "Say ID signed in, clearing a standing notice under KEY."
  [id text &opt key]
  (when key (organism/notice nil :key key))
  (organism/notice text))

# ------------------------------------------------------- the panel

(defn verb-and-rest
  "ARGS split into its first word, lowercased, and the rest, trimmed."
  [args]
  (def args (string/trim (or args "")))
  (def sp (string/find " " args))
  [(string/ascii-lower (if sp (string/slice args 0 sp) args))
   (if sp (string/trim (string/slice args (inc sp))) "")])

(defn panel
  "What /<ID> typed alone answers beside its text (a list-dialog): SUMMARY
  over ROWS, each [label line detail] run on Enter, or [label line detail
  :ask what placeholder], which asks for a line first and runs LINE with it."
  [title summary rows]
  {:dialog true :title title :summary summary
   :rows (seq [[lbl line detail kind what placeholder] :in rows]
           (if (= kind :ask)
             {:kind :ask :label lbl :what what :line line :placeholder placeholder :detail detail}
             {:kind :run :label lbl :line line :detail detail}))})

(defn days-left
  "How ENTRY's expiry reads: `for N more days', `for N more hours', or nil."
  [entry]
  (when-let [left (expires-in entry)]
    (cond (>= left 172800) (string "for " (math/floor (/ left 86400)) " more days")
          (> left 0) (string "for " (max 1 (math/floor (/ left 3600))) " more hours"))))

(defn env-key
  "The first of NAMES set in the environment, as [NAME VALUE], or nil."
  [names]
  (some (fn [n] (let [v (os/getenv n)] (unless (util/blank? v) [n (string/trim v)]))) names))

# ------------------------------------------------- bundled model rows

(def api-dialects
  "The dialect each wire a bundled row names rides, where this build speaks it."
  {"openai-completions" "openai-completions" "anthropic-messages" "anthropic"
   "openai-responses" "openai-responses" "google-generative-ai" "google"})

(defn model-row
  "A bundled models.json ROW (the cells hub's shape: id name api context
  output reasoning efforts input cost) as a provider's models[] entry;
  DIALECTS maps a wire the row names to a dialect, over api-dialects."
  [row &opt dialects]
  (def out @{"id" (row "id")})
  (when-let [n (row "name")] (put out "name" n))
  (when-let [c (row "context")] (when (and (number? c) (pos? c)) (put out "context_window" c)))
  (when-let [o (row "output")] (when (and (number? o) (pos? o)) (put out "output" o)))
  (put out "reasoning" (truthy? (row "reasoning")))
  (when-let [e (row "efforts")]
    (when (and (indexed? e) (not (empty? e)))
      (put out "reasoning_options" @[@{"type" "effort" "values" (array ;e)}])))
  (when-let [i (row "input")] (put out "input" i))
  (when-let [c (row "cost")] (put out "cost" c))
  (when-let [d (get (merge api-dialects (or dialects {})) (row "api"))] (put out "sdk" d))
  (each k ["api" "wire_id" "thinking_mode" "upstreams" "default_effort" "requires_effort"]
    (when-let [v (row k)] (put out k v)))
  out)

(defn model-rows
  "The bundled rows of the models.json at PATH as models[] entries (model-row),
  or @[] when the file is absent or unreadable."
  [path &opt dialects]
  (def d (try (json/decode (slurp path)) ([_] nil)))
  (def rows (cond (indexed? d) d
                  (and (dictionary? d) (indexed? (d "models"))) (d "models")
                  (dictionary? d) (values d)
                  []))
  (seq [r :in rows :when (and (dictionary? r) (string? (r "id")))] (model-row r dialects)))

# ------------------------------------------------- a round's request

(defn rebody
  "REQ with its JSON body run through F, (fn [body] ...) on the decoded
  table, F's answer (or the table it changed) encoded again."
  [req f]
  (def body (json/decode (req :body)))
  (def out (f body))
  (merge req {:body (json/encode (if (dictionary? out) out body))}))

(defn with-headers
  "REQ with HEADERS over its own, and the headers DROP names taken out; a
  name matches in any case."
  [req headers &opt drop]
  (def hs (table ;(kvs (or (req :headers) {}))))
  (defn take-out [name]
    (each old (keys hs) (when (= (string/ascii-lower old) (string/ascii-lower name)) (put hs old nil))))
  (each name (or drop []) (take-out name))
  (eachp [k v] (or headers {}) (take-out k) (put hs k v))
  (merge req {:headers hs}))
