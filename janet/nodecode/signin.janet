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
#
# A provider can hold several accounts (accounts below): the one in use is
# oauth_tokens.<id> as ever, so every reader of auth.json sees one sign-in,
# its name under "account_name"; the others wait under
# oauth_accounts.<id>.<name>. Switching swaps them; a cell signs in and
# refreshes the one in use without knowing there are others.

(import ./util)
(import ./verbs)
(import ./json)
(import ./paths)
(import ./http)
(import ./sys)
(import ./secrets)
(import ./organism)
(import ./provider)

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

(def account-field "The field of oauth_tokens.<id> naming the account in use." "account_name")
(def default-account "The name of an account that was never given one." "default")

(defn- edit-store
  "Read the store at PATH, let F change its oauth_tokens and oauth_accounts
  tables (fresh copies), and write it back atomically at mode 0600, every
  other field kept. => what F answers."
  [path f]
  (def auth (or (secrets/read-auth-file path) @{}))
  (defn copy [k] (let [t (get auth k)] (if (dictionary? t) (table ;(kvs t)) @{})))
  (def tokens (copy "oauth_tokens"))
  (def accounts (copy "oauth_accounts"))
  (def answer (f tokens accounts))
  (put auth "oauth_tokens" tokens)
  (put auth "oauth_accounts" (if (empty? accounts) nil accounts))
  (def dir (util/dirname path))
  (unless (util/dir? dir) (util/mkdirp dir) (util/owner-only! dir 8r700))
  (util/write-atomic path (string (json/encode auth 2) "\n"))
  (util/owner-only! path 8r600)
  answer)

(defn- name-of [e] (let [n (when (dictionary? e) (get e account-field))] (if (util/blank? n) default-account n)))

(defn- waiting-of [accounts id]
  (let [w (get accounts id)] (if (dictionary? w) (table ;(kvs w)) @{})))

(defn save
  "Keep ENTRY as the sign-in of ID's account in use (oauth_tokens.<ID>), or
  sign that account out when ENTRY is nil. Every other field of the store is
  kept. ENTRY keeps the account's name; an ENTRY that names another account
  (a refresh that finished after a switch) goes back to that account, not
  the one in use. => ENTRY."
  [id entry &opt path]
  (def path (or path (auth-path)))
  (edit-store path
    (fn [tokens accounts]
      (def current (get tokens id))
      (def named (when (dictionary? current) (get current account-field)))
      (def own (when (dictionary? entry) (get entry account-field)))
      (cond
        # a sign-in of an account no longer in use: back to where it waits
        (and own (not= own (or named default-account)))
        (let [w (waiting-of accounts id)]
          (when (get w own) (put w own entry) (put accounts id w)))
        (nil? entry)
        (put tokens id (when named @{account-field named}))
        (put tokens id (if (and named (not own)) (merge entry {account-field named}) entry)))))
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
  (string/replace-all "%20" "+" (util/percent-encode text)))

(defn query
  "PARAMS, [[key value] ...] (a nil value left out), as a query string."
  [params]
  (string/join (seq [[k v] :in params :unless (nil? v)] (string (form-encode k) "=" (form-encode v))) "&"))

(defn with-query "URL with PARAMS added to its query." [url params]
  (def q (query params))
  (if (empty? q) url (string url (if (string/find "?" url) "&" "?") q)))

(defn query-params
  "The query of URL (or a bare query) as a table, the first of a repeated
  name winning."
  [url]
  (def url (string url))
  (def mark (string/find "?" url))
  (def q (if mark (string/slice url (inc mark) (or (string/find "#" url mark) (length url)))
           (if (string/find "://" url) "" url)))
  (util/query-table q))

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
  "[VERIFIER CHALLENGE]: BYTES (32) random bytes as base64url, and its S256."
  [&opt bytes]
  (def verifier (base64url (sys/random-bytes (or bytes 32))))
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

(defn- respond-page [conn status text &opt location]
  (def body (string "<!doctype html><meta charset=utf-8><title>Nodecode</title><p>" (util/xml-escaped text)))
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
  (defn handler [conn] (util/with-default-grammar (serve-callback flow conn)))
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

(defn pause
  "Wait SECONDS, or less once LOGIN is :cancelled. => false when it was."
  [login seconds]
  (def until (+ (os/clock :monotonic) seconds))
  (while (and (not (login :cancelled)) (< (os/clock :monotonic) until))
    (ev/sleep (min 0.05 (max 0 (- until (os/clock :monotonic))))))
  (not (login :cancelled)))

(def device-grant "The grant a device sign-in polls its token endpoint with (RFC 8628)."
  "urn:ietf:params:oauth:grant-type:device_code")

(defn device-answer
  "What the token endpoint's answer R says of ID's device sign-in, GRANTED
  whether its status is a success: [:complete R], [:pending], [:slow-down]
  or [:failed WHY].  READ takes the words of an error member (a string's)."
  [id r granted &opt read]
  (default read (fn [v] (when (string? v) v)))
  (def j (r :json))
  (def err (when (dictionary? j) (j "error")))
  (cond (and granted (nil? err)) [:complete r]
        (= err "authorization_pending") [:pending]
        (= err "slow_down") [:slow-down]
        (= err "expired_token") [:failed (string id " device code expired; restart the login")]
        (= err "access_denied") [:failed (string id " device authorization was denied")]
        [:failed (string id " device token request failed: " (r :status)
                         (if-let [d (or (when (dictionary? j) (read (j "error_description"))) (read err))] (string " " d) ""))]))

(defn poll-grant
  "Ask POLL, (fn [login]) answering as device-answer does, until the grant
  completes: its answer, or nil once LOGIN is cancelled; a refusal or a
  passed :deadline fails.  Between two asks WAIT (pause) waits EVERY
  seconds, LOGIN's :interval without it, which each slow_down lengthens by
  five (omp's poller)."
  [login poll &named wait every]
  (default wait pause)
  (var slowed false)
  (var out nil)
  (while (and (nil? out) (not (login :cancelled)))
    (when (and (login :deadline) (>= (now) (login :deadline)))
      (fail (if slowed
              "device flow timed out after one or more slow_down responses; this is often clock drift in a VM, so sync its clock and try again"
              "device flow timed out")))
    (def [state answer] (poll login))
    (unless (login :cancelled)
      (case state
        :complete (set out answer)
        :failed (fail answer)
        :slow-down (do (set slowed true) (put login :interval (+ (login :interval) 5))))
      (unless out
        (def seconds (or every (login :interval)))
        (wait login (if (login :deadline) (max 0 (min seconds (- (login :deadline) (now)))) seconds)))))
  out)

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
  :ask what placeholder], which asks for a line first and runs LINE with it.
  A panel with a /<command> login row gains an Accounts row after it:
  every sign-in cell answers /<command> accounts (accounts-command)."
  [title summary rows]
  (def login (unless (find |(and (string? ($ 1)) (string/find " accounts" ($ 1))) rows)
                (find |(and (string? ($ 1)) (string/has-suffix? " login" ($ 1))) rows)))
  (def rows (if login
              [;rows ["Accounts" (string (string/slice (login 1) 0 -7) " accounts")
                      "more than one account: add, switch, sign out of, delete"]]
              rows))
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

# --------------------------------------------- the parts of a sign-in cell

(defn setting
  "CFG's KEY, SECTION's in the config: a string or nil; anything else is
  refused as not WHAT (an address)."
  [cfg section key &opt what]
  (def v (get cfg key))
  (when (and (not (nil? v)) (not (string? v)))
    (error (string section "." key " is " (string/format "%j" v) "; " (or what "an address"))))
  v)

(defn sign-out
  "Forget ID's kept sign-in, end one in progress, and take down the notice
  that stands under NOTICE-KEY (ID)."
  [id &opt notice-key]
  (cancel id)
  (save id nil)
  (organism/notice nil :key (or notice-key id)))

(defn token-left-text "What a status line says of the token ENTRY keeps." [entry]
  (def left (- (or (entry "expires_at") 0) (now)))
  (if (pos? left)
    (string "expires in " (math/ceil (/ left 60)) " min")
    "expired, and is refreshed at the next round"))

# ------------------------------------------------------------- accounts
# Several accounts of one provider: the one in use is oauth_tokens.<id>
# (its name under account-field, `default' when it has none), the rest wait
# under oauth_accounts.<id>.<name>. A cell only ever sees the one in use.

(defn- holds-key? [e]
  (and (dictionary? e)
       (or (not (util/blank? (e "access_token"))) (not (util/blank? (e "api_key"))))))

(defn account-name-problem
  "Why NAME cannot name an account, or nil when it can."
  [name]
  (cond (or (not (string? name)) (empty? name)) "an account needs a name"
        (> (length name) 40) "an account name is at most 40 characters"
        (not (peg/match '(* (some (+ :w (set "._-@+"))) -1) name))
        (string "`" name "' is not an account name: letters, digits and . _ - @ + only")))

(defn- check-name [name]
  (when-let [problem (account-name-problem name)] (fail problem)))

(defn accounts
  "ID's accounts, the one in use first and the rest by name: each
  {:name :in-use :signed-in :entry}. Empty when ID has none kept."
  [id &opt path]
  (def auth (try (secrets/read-auth-file (or path (auth-path))) ([_] nil)))
  (def current (get-in auth ["oauth_tokens" id]))
  (def waiting (let [w (get-in auth ["oauth_accounts" id])] (if (dictionary? w) w {})))
  (def out @[])
  (when (dictionary? current)
    (array/push out {:name (name-of current) :in-use true :signed-in (holds-key? current) :entry current}))
  (each n (sort (filter string? (keys waiting)))
    (def e (waiting n))
    (array/push out {:name n :in-use false :signed-in (holds-key? e) :entry e}))
  out)

(defn account-in-use "The name of ID's account in use, or nil when it has none." [id &opt path]
  (when-let [a (first (accounts id path))] (when (a :in-use) (a :name))))

(defn account-ids
  "Every provider id with an account kept, signed in or not, sorted."
  [&opt path]
  (def auth (try (secrets/read-auth-file (or path (auth-path))) ([_] nil)))
  (def ids @{})
  (each k ["oauth_tokens" "oauth_accounts"]
    (def t (get auth k))
    (when (dictionary? t) (eachp [id v] t (when (dictionary? v) (put ids id true)))))
  (sort (keys ids)))

(defn- find-account [id name tokens accounts]
  (def current (get tokens id))
  (cond (and (dictionary? current) (= name (name-of current))) :in-use
        (get (waiting-of accounts id) name) :waiting))

(defn use-account
  "Put ID's account NAME in use, the one in use before waiting under its own
  name. A NAME it has not kept is a new account, signed out until the
  provider's sign-in fills it. Ends a sign-in in progress.
  => :already, :switched or :new."
  [id name &opt path]
  (check-name name)
  (def answer
    (edit-store (or path (auth-path))
      (fn [tokens accounts]
        (def current (get tokens id))
        (if (and (dictionary? current) (= name (name-of current)))
          :already
          (let [w (waiting-of accounts id)
                target (get w name)]
            (when (dictionary? current)
              (put w (name-of current) (merge current {account-field (name-of current)})))
            (put w name nil)
            (put accounts id (if (empty? w) nil w))
            (put tokens id (merge (or target @{}) {account-field name}))
            (if target :switched :new))))))
  (unless (= answer :already) (cancel id))
  answer)

(defn rename-account
  "Rename ID's account OLD to NEW. => NEW."
  [id old new &opt path]
  (check-name new)
  (edit-store (or path (auth-path))
    (fn [tokens accounts]
      (def where (find-account id old tokens accounts))
      (unless where (fail id " has no account `" old "'"))
      (when (and (not= old new) (find-account id new tokens accounts))
        (fail id " has an account `" new "' already"))
      (if (= where :in-use)
        (put tokens id (merge (tokens id) {account-field new}))
        (let [w (waiting-of accounts id)]
          (put w new (merge (w old) {account-field new}))
          (put w old nil)
          (put accounts id w)))))
  new)

(defn sign-out-account
  "Sign ID's account NAME out: its tokens go, its name stays, to sign in to
  again. => :in-use or :waiting, where it was."
  [id name &opt path]
  (def where
    (edit-store (or path (auth-path))
      (fn [tokens accounts]
        (def where (find-account id name tokens accounts))
        (case where
          :in-use (put tokens id @{account-field name})
          :waiting (let [w (waiting-of accounts id)] (put w name @{account-field name}) (put accounts id w))
          (fail id " has no account `" name "'"))
        where)))
  (when (= where :in-use) (cancel id))
  where)

(defn delete-account
  "Forget ID's account NAME, its tokens and its name. Deleting the one in
  use puts the first waiting one in use. => [WHERE NEXT]: :in-use or
  :waiting, and the account now in use when that changed (else nil)."
  [id name &opt path]
  (def answer
    (edit-store (or path (auth-path))
      (fn [tokens accounts]
        (def where (find-account id name tokens accounts))
        (def w (waiting-of accounts id))
        (case where
          :waiting (do (put w name nil) (put accounts id (if (empty? w) nil w)) [:waiting nil])
          :in-use (let [next (first (sort (keys w)))]
                    (put tokens id (when next (merge (w next) {account-field next})))
                    (when next (put w next nil))
                    (put accounts id (if (empty? w) nil w))
                    [:in-use next])
          (fail id " has no account `" name "'")))))
  (when (= (answer 0) :in-use) (cancel id))
  answer)

(defn- account-words [a]
  (string (a :name) (cond (and (a :in-use) (a :signed-in)) " (in use)"
                          (a :in-use) " (in use, signed out)"
                          (a :signed-in) ""
                          " (signed out)")))

(defn accounts-text "What /<COMMAND> accounts says of ID's accounts." [id command]
  (def all (accounts id))
  (if (empty? all)
    (string command ": no account kept; /" command " login signs one in, /" command " accounts add NAME names another")
    (string command " accounts: " (string/join (map account-words all) " · "))))

(defn accounts-panel "The panel /<COMMAND> accounts answers for ID." [id command]
  (def all (accounts id))
  (def cmd (string "/" command " accounts"))
  (def rows @[])
  (each a all
    (def n (a :name))
    (unless (a :in-use) (array/push rows [(string "Use " n) (string cmd " use " n) (if (a :signed-in) "signed in" "signed out")]))
    (when (and (a :in-use) (not (a :signed-in)))
      (array/push rows [(string "Sign in to " n) (string "/" command " login") "the account in use"]))
    (when (a :signed-in) (array/push rows [(string "Sign out of " n) (string cmd " signout " n) "its tokens go, its name stays"]))
    (array/push rows [(string "Rename " n) (string cmd " rename " n) "" :ask "New name" "the account's new name"])
    (array/push rows [(string "Delete " n) (string cmd " delete " n) "its tokens and its name"]))
  (array/push rows ["Add an account" (string cmd " add") "named, then signed in with its own sign-in" :ask "Name" "work, personal, ..."])
  (panel (string command " accounts") (accounts-text id command) rows))

(defn- after-change [id login-id]
  # a sign-in a cell runs under a key of its own ends too
  (when login-id (cancel login-id) (organism/notice nil :key login-id))
  # another account's models, and no failure of the last one's sign-in left standing
  (organism/notice nil :key id)
  (try (provider/drop-provider-models [id]) ([_] nil)))

(defn accounts-command
  "/<COMMAND> accounts ARGS for provider ID: alone (or list) the accounts and
  their panel; use NAME, add NAME, rename OLD NEW, signout NAME, delete NAME.
  LOGIN-ID names the key a cell runs its sign-in under when it is not ID: a
  change of the account in use ends that sign-in too."
  [id args command &named login-id]
  (def [verb rest] (verb-and-rest args))
  (def words (filter |(not (empty? $)) (string/split " " rest)))
  (defn one [] (if (= 1 (length words)) (words 0)
                 (fail "/" command " accounts " verb " takes one account name")))
  (defn shown [text] [text (accounts-panel id command)])
  (case verb
    "" (shown (accounts-text id command))
    "list" (shown (accounts-text id command))
    "use" (let [n (one) r (use-account id n)]
            (after-change id login-id)
            (case r
              :already (string command ": " n " is in use already")
              :new (string command ": " n " is a new account, in use; /" command " login signs it in")
              (string command ": now using " n
                      (if (entry id) "" (string "; it is signed out, /" command " login signs it in")))))
    "add" (let [n (one)]
            (when (find |(= n ($ :name)) (accounts id)) (fail command " has an account `" n "' already; /" command " accounts use " n))
            (use-account id n)
            (after-change id login-id)
            (string command ": " n " added and in use; /" command " login signs it in"))
    "rename" (do (unless (= 2 (length words)) (fail "/" command " accounts rename takes the old name and the new"))
               (rename-account id (words 0) (words 1))
               (string command ": " (words 0) " is now " (words 1)))
    "signout" (let [n (one) where (sign-out-account id n)]
                (when (= where :in-use) (after-change id login-id))
                (string command ": signed out of " n "; its name stays, to sign in to again"))
    "logout" (accounts-command id (string "signout " rest) command :login-id login-id)
    "delete" (let [n (one) [where next] (delete-account id n)]
               (when (= where :in-use) (after-change id login-id))
               (string command ": " n " deleted" (if next (string "; now using " next) "")))
    "remove" (accounts-command id (string "delete " rest) command :login-id login-id)
    (shown (verbs/no-choice-text (string command " accounts") verb
                               ["list" "use NAME" "add NAME" "rename OLD NEW" "signout NAME" "delete NAME"]))))

(defn command
  "/<COMMAND> ARGS of the cell signing in as provider ID (COMMAND defaults to
  ID): alone, STATUS-TEXT's answer beside its PANEL, (fn [summary]); status,
  that text; accounts REST, accounts-command; each of VERBS, an ordered list
  of [verb (fn [rest] ...)], its own answer. A verb declared as accounts or
  status replaces the shared one. Any other verb is refused naming the
  declared verbs, then accounts and status, beside the panel (bare, with
  BARE-FALLBACK). A failure answers `COMMAND: why' (DEDUPE-PREFIX: unless
  the why says COMMAND already)."
  [id args verbs status-text panel &named command dedupe-prefix bare-fallback]
  (def command (or command id))
  (def [verb rest] (verb-and-rest args))
  (try
    (if-let [own (find |(= verb ($ 0)) verbs)]
      ((own 1) rest)
      (case verb
        "" (let [t (status-text)] [t (panel t)])
        "status" (status-text)
        "accounts" (accounts-command id rest command)
        (let [names (seq [[v] :in verbs :unless (index-of v ["accounts" "status"])] v)
              t (verbs/no-choice-text command verb [;names "accounts" "status"])]
          (if bare-fallback t [t (panel (status-text))]))))
    ([e] (let [prefix (string command ": ") why (failure-text e)]
           (if (and dedupe-prefix (string/has-prefix? prefix why)) why (string prefix why))))))
