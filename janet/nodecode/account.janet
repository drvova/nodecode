# account.janet -- this machine signed in to its nodecode.ai account, and
# the account's meter.
#
# SPDX-License-Identifier: MIT
#
# Upstream: tui/account-login.lisp (the claim, the poll, the grant, the
# meter, the sign-out) and the CLI verbs `login`, `logout` and `machine
# link` in cli/entry.lisp.  The protocol owners are nodecode.ai's
# /api/link routes (the claim, its `login' mode, the poll, the machine's
# record and its sign-out) and the gate's GET <base>/usage and <base>/models.
#
# Nothing here draws anything.  The flow is a set of functions a UI drives:
#   claim    POST /api/link {code|null, login?, keys 2, host, os, arch, release}
#            -> {request, poll, code, confirm, expires_in, every}
#   await    GET /api/link/<request> with the poll secret as Bearer, every
#            `every' seconds until state is linked, refused, expired or gone
#   save     the granted key into auth.json (api_keys.nodecode), the
#            provider wired as openai-completions at the grant's base_url,
#            the free key beside it when the grant hands one over; the link's
#            id and poll secret kept as auth.json's machine_link
#   meter    GET <base>/usage with the key, read through a cache
#   sign out DELETE /api/link/<request> with the poll secret, then the keys
#            and the link forgotten here
# `nodecode login` and `nodecode machine link` print the flow on stdout; the
# organism runs the same flow for a shell's /login (login-start) and serves
# the read model (account-json).  The poll secret stays in memory until the
# grant lands; the granted key has one home, auth.json (or its own secret
# file once `nodecode secrets split` moved it there).

(import ./util)
(import ./json)
(import ./http)
(import ./paths)
(import ./config)
(import ./secrets)
(import ./organism)
(import ./tasks)
(import ./registry)

(def account-modes
  "What a sign-in is for: a plan's monthly requests, or API credit paid by
  the token. The gateway's sign-in still takes either."
  ["subscription" "api"])

(def offered-modes
  "The modes a person is offered. No plan is sold now, so a sign-in is for
  API credit alone and nothing asks which."
  ["api"])

(def own-provider "nodecode.ai's own provider id: the account key's." "nodecode")
(def free-provider "The free key's provider id, kept apart from the account's." "nodecode-free")
(def default-api-base "Where the account's API lives when the config names no base." "https://api.nodecode.ai/v1")

(defn mode-offered?
  "Whether MODE is one a person is offered."
  [mode]
  (truthy? (index-of mode offered-modes)))

(defn mode-word
  "The offered mode TEXT names -- subscription (1, s, sub, plan) or api (2,
  a, credit, credits) -- or nil."
  [text]
  (def word (string/ascii-lower (string/trim (string (or text "")) " \t\r")))
  (def mode (cond (index-of word ["subscription" "1" "s" "sub" "plan"]) "subscription"
                  (index-of word ["api" "2" "a" "credit" "credits"]) "api"))
  (when (mode-offered? mode) mode))

(defn own-provider?
  "Whether provider ID is nodecode.ai's own: the account key's or the free key's."
  [id]
  (and (bytes? id) (truthy? (index-of (string/ascii-lower id) [own-provider free-provider]))))

# ------------------------------------------------------------ the exchange

(defn account-url
  "Where nodecode.ai's account routes live: $NODECODE_ACCOUNT_URL (a mirror
  or a test's mock), else https://nodecode.ai."
  []
  (def v (os/getenv "NODECODE_ACCOUNT_URL"))
  (if (util/blank? v) "https://nodecode.ai" (string/trimr v "/")))

(defn upstream-error
  "Raise nodecode.ai not reached, or answering outside the sign-in's
  contract: DETAIL the words a person reads, CODE upstream_unreachable,
  upstream_timeout or upstream_refused, UNSENT whether the request never left
  this machine."
  [detail &named code unsent]
  (error @{:account-error detail :code (or code "upstream_refused") :unsent (truthy? unsent)}))

(defn upstream-error?
  [e]
  (and (dictionary? e) (not (nil? (e :account-error)))))

(defn error-text
  "The words of a failure raised here, or of any other."
  [e]
  (cond (upstream-error? e) (e :account-error)
        (and (dictionary? e) (e :provider-error)) (e :provider-error)
        (string e)))

(defn sign-in-text
  "Sign-in failure DETAIL as one notice line, without repeating
  `nodecode.ai' when DETAIL already starts with it."
  [detail]
  (def text (error-text detail))
  (if (string/has-prefix? "nodecode.ai" text)
    (string "sign-in: " text)
    (string "nodecode.ai sign-in: " text)))

(def transport-failures
  "[pattern label transient unsent] for each failure below HTTP a request can
  meet, matched against the error's words: what it is called, whether one
  more attempt can plausibly succeed, and whether the request never left
  this machine.  The Windows rows are Winsock's own words (FormatMessage of
  WSATRY_AGAIN, WSAECONNREFUSED, WSAHOST_NOT_FOUND, WSANO_DATA,
  WSAEHOSTUNREACH, WSAENETUNREACH, WSAECONNRESET), as Janet's errors carry
  them there."
  [["Temporary failure in name resolution" "temporary DNS failure" true true]
   ["temporary error during hostname resolution" "temporary DNS failure" true true]
   ["actively refused" "connection refused" false true]
   ["No such host is known" "host not found" false true]
   ["no data of the requested type" "host not found" false true]
   ["unreachable host" "host unreachable" false true]
   ["unreachable network" "network unreachable" false true]
   ["forcibly closed by the remote host" "connection reset" true false]
   ["Connection refused" "connection refused" false true]
   ["Name or service not known" "host not found" false true]
   ["nodename nor servname" "host not found" false true]
   ["No address associated" "host not found" false true]
   ["No route to host" "host unreachable" false true]
   ["Network is unreachable" "network unreachable" false true]
   ["deadline expired" "timeout" false false]
   ["Connection reset" "connection reset" true false]
   ["certificate verify failed" "tls certificate rejected" false false]
   ["tls" "tls failure" true false]])

(defn transport-row
  "The transport-failures row E's words match, or nil."
  [e]
  (def text (string e))
  (find |(string/find ($ 0) text) transport-failures))

(defn transport-label
  "One short reason for a request that failed below HTTP, named from the
  transport fact; a refused or unknown host names the address dialed."
  [e &opt url]
  (def where (when url (let [u (try (http/parse-url url) ([_] nil))] (when u (string (u :host) ":" (u :port))))))
  (def row (transport-row e))
  (def text (string e))
  (cond
    (and where row (= "connection refused" (row 1))) (string "nothing listens at " where)
    (and where row (index-of (row 1) ["host not found" "host unreachable"])) (string (row 1) " at " where)
    row (row 1)
    (string/find "closed before" text) (string "the connection closed before an answer" (if where (string " from " where) ""))
    (string "the request" (if where (string " to " where) "") " failed (" text ")")))

(def lookup-pauses
  "Seconds exchange waits before each new try after a name lookup failed for
  now (the resolver timed out, the network is still coming up), one try per
  entry. Nothing left this machine, so a POST is asked again as safely as a
  GET."
  @[1 2])

(defn clock "Seconds on the monotonic clock a claim's deadline is kept on." [] (util/monotonic))

(defn exchange
  "One bounded exchange with nodecode.ai at URL, BEARER its authorization,
  JSON a content-type header, BODY the JSON it sends: [REPLY STATUS], REPLY
  nil when it is no JSON object or array (or ran past MAX-BYTES). A name
  lookup that failed for now is tried again after each of lookup-pauses while
  TIMEOUT still has room for the pause and another try; nothing else is
  retried. A failure below HTTP is an upstream error that says it in words,
  HOST the name it says was not reached or did not answer."
  [method url bearer timeout max-bytes &named body json host clock wait]
  (def host (or host "nodecode.ai"))
  (def clock (or clock (fn [] (util/monotonic))))
  (def wait (or wait ev/sleep))
  (def pauses (array/slice lookup-pauses))
  (def deadline (+ (clock) timeout))
  (var result nil)
  (while (nil? result)
    (def attempt-start (clock))
    (def left (- deadline attempt-start))
    (unless (pos? left)
      (upstream-error (string host " did not answer within " timeout "s.") :code "upstream_timeout"))
    (def budget (max 1 (math/ceil left)))
    (def headers @{"user-agent" (string "nodecode/" organism/version)})
    (when json (put headers "content-type" "application/json"))
    (when bearer (put headers "authorization" (string "Bearer " bearer)))
    (def [ok r] (try [true (http/request {:method method :url url :headers headers :timeout budget
                                          :body (when body (json/encode body))})]
                  ([e] [false e])))
    (cond
      ok
      (let [text (r :body)
            reply (when (<= (length text) max-bytes) (try (json/decode text) ([_] nil)))]
        (set result [(when (or (table? reply) (array? reply)) reply) (r :status)]))
      (= (string r) "deadline expired")
      (upstream-error (string host " did not answer within " timeout "s.") :code "upstream_timeout")
      (let [row (transport-row r)
            now (clock)
            spent (max 0 (- now attempt-start))
            remaining (- deadline now)
            pause (first pauses)]
        (if (and pause row (= "temporary DNS failure" (row 1)) (>= (- remaining pause) (max 0.5 spent)))
          (do (array/remove pauses 0) (wait pause))
          (upstream-error (string host " not reached (" (transport-label r url) ")"
                                  (if (and row (row 2)) "; try again" "") ".")
                          :code "upstream_unreachable" :unsent (and row (row 3)))))))
  result)

(defn login-request
  "One bounded exchange with the account's machine-link API at PATH; no POST
  retries. [REPLY STATUS]."
  [method path body poll timeout]
  (def [reply status] (exchange method (string (account-url) path) poll timeout 8192 :body body :json true))
  (unless (table? reply)
    (upstream-error (string "nodecode.ai answered with an invalid account-link response (HTTP " status ").")))
  [reply status])

(defn checked
  "REQUEST's reply to one exchange, refused unless it is a JSON object
  answered 200."
  [request method path body poll timeout]
  (def [reply status] (request method path body poll timeout))
  (unless (table? reply)
    (upstream-error "nodecode.ai answered with an invalid account-link response."))
  (unless (= status 200)
    (upstream-error (string "Account login: " (or (when (string? (reply "error")) (reply "error")) "nodecode.ai refused the request")
                            " (HTTP " status ").")))
  reply)

# ------------------------------------------------------------- this machine

(defn- first-line-of [argv]
  (def r (try (util/run argv) ([_] nil)))
  (when (and r (zero? (r :code))) (let [t (util/trim (r :out))] (unless (empty? t) t))))

(defn machine-host
  "This machine's name, as the account's Machines page lists it."
  []
  (or (when-let [h (os/getenv "HOSTNAME")] (unless (util/blank? h) h))
      (when-let [t (util/slurp-or "/etc/hostname")] (unless (util/blank? t) (util/trim t)))
      (when-let [h (os/getenv "COMPUTERNAME")] (unless (util/blank? h) h))
      (first-line-of ["uname" "-n"])
      "unknown"))

(defn machine-os
  "The operating system and its release, as `Linux 6.18' reads."
  []
  (or (first-line-of ["uname" "-sr"])
      (string (os/which))))

(defn machine-arch
  "The machine's architecture, as a release names it."
  []
  (case (os/arch) :x64 "x86_64" :aarch64 "arm64" :arm "arm" :x86 "x86" (string (os/arch))))

# ------------------------------------------------------------- the claim

(defn claim
  "Claim CODE for this machine -- or, with none, be given one -- for MODE's
  sign-in when MODE is one of account-modes: the server's checked answer as
  {:id :poll :code :confirm :life :every}. CONFIRM is the page the person
  opens, the server's to name."
  [code mode request]
  (def body @{"code" (or code :null) "keys" 2 "host" (machine-host)
              "os" (machine-os) "arch" (machine-arch) "release" organism/version})
  (when mode (put body "login" mode))
  (def reply (checked request "POST" "/api/link" body nil 30))
  (def id (reply "request"))
  (def poll (reply "poll"))
  (def shown (reply "code"))
  (def confirm (reply "confirm"))
  (def life (reply "expires_in"))
  (def every (reply "every"))
  (def text? |(and (bytes? $) (not (empty? $))))
  (unless (and (string? id) (peg/match ~(* (36 (+ (range "af" "AF" "09") "-")) -1) id)
               (text? poll) (text? shown)
               (string? confirm) (string/has-prefix? "https://" confirm)
               (int? life) (< 0 life 3601) (int? every) (<= 1 every 60))
    (upstream-error "nodecode.ai answered with an invalid account claim; nothing was saved."))
  {:id id :poll (string poll) :code (string shown) :confirm confirm :life life :every every})

(def poll-outage-seconds
  "How long await asks on through polls that never left this machine before
  the sign-in fails with the reason."
  60)

(defn await
  "Ask after CLAIM until the person decides, answering the linked reply.
  AGAIN is the command a dead claim's sentence tells the person to run. A
  poll that never left this machine is asked again at the next beat, for up
  to poll-outage-seconds in a row; any other failure ends the wait, since a
  poll nodecode.ai answered may have handed over the key, which it hands
  over once."
  [claim &named request clock wait again]
  (def request (or request login-request))
  (def clock (or clock (fn [] (util/monotonic))))
  (def wait (or wait ev/sleep))
  (def again (or again "nodecode login"))
  (def deadline (+ (clock) (claim :life)))
  (def path (string "/api/link/" (claim :id)))
  (var outage nil)
  (var linked nil)
  (while (nil? linked)
    (def left (- deadline (clock)))
    (unless (pos? left) (error (string "Account login code expired; run " again " again.")))
    (def [ok r] (try [true (checked request "GET" path nil (claim :poll) (min 30 left))] ([e] [false e])))
    (def reply
      (if ok r
        (let [now (clock)]
          (unless (and (upstream-error? r) (r :unsent) (< (- now (or outage now)) poll-outage-seconds))
            (error r))
          (set outage (or outage now))
          nil)))
    (when reply (set outage nil))
    (def state (when reply (reply "state")))
    (cond
      (nil? reply) nil
      (= state "linked") (set linked reply)
      (= state "waiting") nil
      (= state "refused") (error "Account login was refused on nodecode.ai; nothing was saved.")
      (= state "expired") (error (string "Account login code expired; run " again " again."))
      (= state "gone") (error (string "Account login key was already collected; run " again " again."))
      (error "nodecode.ai answered with an invalid account-link state; nothing was saved."))
    (unless linked
      (wait (max 0 (min (claim :every) (- deadline (clock)))))))
  linked)

# ----------------------------------------------------- the keys, saved here

(defn- write-auth [path auth]
  (def dir (util/dirname path))
  (unless (util/dir? dir) (util/mkdirp dir) (unless util/windows? (os/chmod dir 8r700)))
  (def tmp (string path ".tmp-" (os/getpid) "-" (util/token 4)))
  (def f (file/open tmp :wb))
  (unless util/windows? (os/chmod tmp 8r600))
  (file/write f (json/encode auth 2) "\n")
  (file/close f)
  (util/rename-over tmp path))

(defn update-auth-file
  "Call CHANGE on the auth.json object -- a fresh one when the file is
  absent -- and write it back atomically (0700/0600), every field CHANGE
  leaves alone preserved."
  [change]
  (def path (paths/auth-path))
  (def auth (or (secrets/read-auth-file path) @{}))
  (change auth)
  (write-auth path auth)
  auth)

(defn save-provider-api-key
  "Keep KEY for PROVIDER in auth.json as api_keys.<id> = {provider, key};
  KEY nil takes it out. A key `nodecode secrets split` moved into its own
  file is answered from there first, so a new key replaces that file and
  none removes it. => the provider id."
  [provider key]
  (def id (string/ascii-lower (util/trim provider)))
  (def key (when key (util/trim key)))
  (when (empty? id) (error "provider id must be non-empty"))
  (when (and key (empty? key)) (error "api key must be non-empty"))
  (def file (secrets/provider-secret-file id))
  (def filed (and file (secrets/secret-file-regular? file)))
  (when filed
    (if key (secrets/write-secret-file file key) (os/rm file)))
  (update-auth-file
    (fn [auth]
      (unless (table? (auth "api_keys")) (put auth "api_keys" @{}))
      (def api-keys (auth "api_keys"))
      (def vars (get-in api-keys [id "vars"]))
      (cond
        (nil? key) (put api-keys id nil)
        filed (if (and (dictionary? vars) (not (empty? vars)))
                (put api-keys id @{"provider" id "vars" vars})
                (put api-keys id nil))
        (put api-keys id (if (and (dictionary? vars) (not (empty? vars)))
                           @{"provider" id "key" key "vars" vars}
                           @{"provider" id "key" key})))))
  id)

(defn- config-provider [id] (try (config/get-in ["providers" id]) ([_] nil)))

(defn- key-of [v]
  # A config key that starts with ! is a command whose output is the key.
  (cond
    (not (bytes? v)) nil
    (string/has-prefix? "!" v)
    (let [r (try (util/run ["sh" "-lc" (string/slice v 1)]) ([_] nil))]
      (when (and r (zero? (r :code))) (let [t (util/trim (r :out))] (unless (empty? t) t))))
    (let [t (util/trim v)] (unless (empty? t) t))))

(defn credential
  "The saved nodecode.ai key of provider ID -- the account's, or the free
  key's -- and the API base it is for, as [KEY BASE]; nil with none. The
  chain is the provider's own tiers: NODECODE_API_KEY, the config's
  api_key, its secret file, auth.json, <ID>_API_KEY. The chain's last tier,
  `public', and another vendor's variable are no account."
  [&opt id]
  (def id (or id own-provider))
  (def spec (or (config-provider id) {}))
  (defn env [v] (key-of (os/getenv v)))
  (def key (or (env "NODECODE_API_KEY")
               (key-of (get spec "api_key"))
               (try (secrets/provider-secret-key id :probe true) ([_] nil))
               (key-of (get-in (or (try (secrets/read-auth-file (paths/auth-path)) ([_] nil)) {}) ["api_keys" id "key"]))
               (env (string (string/ascii-upper (string/replace-all "-" "_" id)) "_API_KEY"))))
  (when key [key (or (get spec "base_url") default-api-base)]))

(defn forget-free-key
  "Take the free key out of auth.json and its provider out of the config.
  => whether there was either."
  []
  (def key (credential free-provider))
  (def wired (dictionary? (config-provider free-provider)))
  (when key (save-provider-api-key free-provider nil))
  (when wired (config/set-in! ["providers" free-provider] nil))
  (truthy? (or key wired)))

(defn- https-base? [base]
  # The grant's API base: https, or a loopback address, which nothing off
  # this machine can stand in the path of (a test's mock gate).
  (def u (try (http/parse-url base) ([_] nil)))
  (and u (not (util/blank? (u :host)))
       (or (= "https" (u :scheme))
           (and (= "http" (u :scheme)) (truthy? (index-of (u :host) ["127.0.0.1" "localhost" "::1"]))))))

(defn login-save
  "Validate the grant, save its key once -- and the free key beside it when
  the grant hands one over -- and wire their providers without changing the
  model. => the provider."
  [reply]
  (def prov (reply "provider"))
  (def key (reply "api_key"))
  (def base (reply "base_url"))
  (def free (reply "free_api_key"))
  (unless (and (= prov own-provider) (string? key) (not (empty? key)) (string? base) (https-base? base))
    (error "nodecode.ai answered with an invalid account grant; nothing was saved."))
  # The key is recoverable in its canonical file even if the config splice fails.
  (save-provider-api-key prov key)
  (config/set-in! ["providers" prov] @{"sdk" "openai-completions" "base_url" base})
  # A pre-existing inline key would outrank auth.json's newly granted key.
  (when (get (config-provider prov) "api_key")
    (config/set-in! ["providers" prov "api_key"] nil))
  # A free key is a provider of its own, so the model list offers it free
  # and paid; a sign-in without one takes back the free key an earlier one saved.
  (if (and (string? free) (not (empty? free)))
    (do (save-provider-api-key free-provider free)
      (config/set-in! ["providers" free-provider] @{"sdk" "openai-completions" "base_url" base}))
    (forget-free-key))
  prov)

(defn preflight
  "Refuse before a one-time code is spent when the local stores could not
  take the key."
  []
  (def [ok e] (try [true (config/load)] ([e] [false e])))
  (unless ok (error (string "Fix the shared config before linking this machine: " e)))
  (secrets/read-auth-file (paths/auth-path)))

(defn save-machine-link
  "Keep the link this machine was let in by: its request ID and POLL
  secret, in auth.json's machine_link."
  [id poll]
  (update-auth-file (fn [auth] (put auth "machine_link" @{"request" id "poll" poll}))))

(defn machine-link
  "The machine_link auth.json keeps, or nil."
  []
  (def link (get (or (try (secrets/read-auth-file (paths/auth-path)) ([_] nil)) {}) "machine_link"))
  (when (dictionary? link) link))

(defn machine-update
  "Tell the account what changed about this machine: FACTS, an object of any
  of host, os, arch, release and relay (null clears it), sent with its
  link's own secret (POST /api/link/<id>). => the account's reply, or nil
  when this home was never linked."
  [facts &named request]
  (def link (machine-link))
  (when (and link (string? (link "request")) (link "poll"))
    (checked (or request login-request) "POST" (string "/api/link/" (link "request")) facts (string (link "poll")) 15)))

# ------------------------------------------------------- the default model

(defn model-pin
  "The default model the config already names, as [PROVIDER MODEL], or nil."
  []
  (def c (try (config/load) ([_] nil)))
  (when c
    (def dm (get-in c ["general" "default_model"]))
    (cond
      (and (dictionary? dm) (string? (dm "provider")) (string? (dm "model"))) [(dm "provider") (dm "model")]
      (and (string? (c "provider")) (string? (c "model"))) [(c "provider") (c "model")])))

(defn persist-model-pin
  "general.default_model as {provider, model}, both in one write; an effort
  the operator wrote stays."
  [prov model]
  (when (and (not (util/blank? prov)) (not (util/blank? model)))
    (config/set-in! ["general" "default_model"] @{"provider" prov "model" model})))

(defn gate-request
  "One bounded GET of the gate at URL with KEY: [REPLY STATUS]."
  [url key timeout]
  (exchange "GET" url key timeout 16384 :host "api.nodecode.ai"))

(defn lead-model
  "nodecode.ai's lead chat model as the gate at BASE lists it for KEY -- the
  first model of kind chat, in the gate's order -- or nil."
  [key base &named request]
  (def request (or request gate-request))
  (def [ok r] (try [true (request (string (string/trimr base "/") "/models") key 10)] ([_] [false nil])))
  (when ok
    (def [reply status] r)
    (when (and (= status 200) (table? reply))
      (when-let [e (find |(and (dictionary? $) (= "chat" ($ "kind"))) (or (reply "data") []))]
        (e "id")))))

(defn default-model
  "The model a sign-in makes the default while none is chosen: the one the
  grant REPLY names, else nodecode.ai's lead chat model; nil when a default
  model is already chosen or nothing names one."
  [reply &named request]
  (unless (model-pin)
    (or (reply "model")
        (when (and (reply "api_key") (reply "base_url"))
          (lead-model (reply "api_key") (reply "base_url") :request request)))))

(defn grant-provider
  "The provider a sign-in's default MODEL runs on: the free key's when REPLY
  hands one over and names MODEL itself, else the account key's."
  [reply model]
  (if (and (not (util/blank? (reply "free_api_key"))) (= model (reply "model")))
    free-provider
    (reply "provider")))

# ---------------------------------------------------------------- the meter

(defn usage-read
  "The account's usage as the gate at BASE answers it for KEY, or an error
  saying why not."
  [key base &named request]
  (def request (or request gate-request))
  (def [reply status] (request (string (string/trimr base "/") "/usage") key 10))
  (cond
    (and (= status 200) (table? reply) (= "usage" (reply "object"))) reply
    (index-of status [401 403])
    (let [msg (or (when (dictionary? (get reply "error")) (get-in reply ["error" "message"]))
                  (when (string? (get reply "error")) (reply "error")))]
      (error (string "nodecode.ai refused this machine's key (HTTP " status ")" (if msg (string ": " msg) "")
                     ". Sign in again with /login or nodecode login.")))
    (error (string "api.nodecode.ai answered its usage with HTTP " status "."))))

(defn balance-rows
  "USAGE's balances above zero, as [CURRENCY MICROS], in the gate's order."
  [usage]
  (seq [row :in (or (get usage "balance") [])
        :when (dictionary? row)
        :let [currency (row "currency") micros (row "micros")]
        :when (and (string? currency) (number? micros) (pos? micros))]
    [currency micros]))

(defn money
  "A balance row as the person reads it: EUR 12.40 as €12.40, USD as $."
  [[currency micros]]
  (def c (string/ascii-lower currency))
  (string (case c "eur" "€" "usd" "$" (string (string/ascii-upper c) " "))
          (string/format "%.2f" (/ micros 1000000))))

(defn grouped
  "N as a count grouped by thousands: 41,188."
  [n]
  (def s (string/format "%d" (math/floor n)))
  (def neg (string/has-prefix? "-" s))
  (def digits (if neg (string/slice s 1) s))
  (def out @"")
  (eachp [i ch] digits
    (when (and (pos? i) (zero? (% (- (length digits) i) 3))) (buffer/push out ","))
    (buffer/push-byte out ch))
  (string (if neg "-" "") out))

(defn count-text
  "N requests as a count: 41,188, or with SHORT 41.2k from ten thousand up."
  [n &opt short]
  (def n (max 0 (math/floor (or n 0))))
  (if (and short (>= n 10000))
    (string/format "%.1fk" (/ (math/floor (/ n 100)) 10))
    (grouped n)))

(def- month-names ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"])

(defn ymd
  "[YEAR MONTH DAY] of the day an ISO timestamp names, or nil."
  [iso]
  (when (string? iso)
    (when-let [m (peg/match ~(* (<- (4 :d)) "-" (<- (2 :d)) "-" (<- (2 :d))) iso)]
      (map scan-number m))))

(defn day-text
  "The day an ISO timestamp names, as Nov 3; nil for anything else."
  [iso]
  (when-let [[_ month day] (ymd iso)]
    (when (<= 1 month 12) (string (month-names (dec month)) " " day))))

(defn plan-tone
  "How a plan with LEFT of REQUESTS reads: success, tool under a tenth
  left, danger at none."
  [left requests]
  (cond (not (pos? left)) "danger"
        (and requests (pos? requests) (< (/ left requests) 0.1)) "tool"
        "success"))

(defn- capitalize [s]
  (string/join (map |(if (empty? $) $ (string (string/ascii-upper (string/slice $ 0 1)) (string/ascii-lower (string/slice $ 1))))
                    (string/split " " s)) " "))

(defn plan-name
  "PLAN's name as the buyer knows it: the gate's label, else its id
  capitalized."
  [plan]
  (or (when (string? (plan "label")) (plan "label"))
      (capitalize (if (string? (plan "name")) (plan "name") "plan"))))

(defn house?
  "Whether USAGE is an unlimited account's: one of nodecode.ai's own, which
  no plan or credit meters."
  [usage]
  (= "house" (get usage "pays")))

(registry/defl meter
  "The footer's badge for USAGE, as [LABEL VALUE TONE]: the plan's name and
  its requests left while the plan pays, the credit once it does, and the
  tone of what pays -- success, tool when the plan runs low or a spent
  plan's credit pays, danger when nothing can pay."
  [usage]
  (def plan (let [p (get usage "plan")] (when (dictionary? p) p)))
  (def name (when plan (plan-name plan)))
  (def left (when plan (or (plan "left") 0)))
  (def requests (when plan (plan "requests")))
  (def cash (first (balance-rows usage)))
  (def pays (get usage "pays"))
  (cond
    (= pays "house") ["Unlimited" "∞" "success"]
    (= pays "free") ["Free key" "Cyber v1" "success"]
    (= pays "free_locked") ["Free key" "top up first" "danger"]
    (and plan (= pays "plan")) [name (count-text left true) (plan-tone left requests)]
    (and cash (= pays "balance")) (if plan [name (string "credit " (money cash)) "tool"]
                                    ["Credit" (money cash) "success"])
    plan [name "0 left" "danger"]
    ["nodecode.ai" (if (mode-offered? "subscription") "no plan or credit" "no credit") "danger"]))

(registry/defl usage-lines
  "USAGE as the lines /usage and a sign-in print: the plan, the credit, what
  pays now. No plan line while no plan is offered."
  [usage]
  (def plan (let [p (get usage "plan")] (when (dictionary? p) p)))
  (def rows (balance-rows usage))
  (def pays (get usage "pays"))
  (if (= pays "house")
    (let [threads (get-in usage ["house" "threads"])]
      @[(string "Unlimited: no plan or credit needed"
                (if threads (string " · " (or (get-in usage ["house" "running"]) 0) " of " threads " running") ""))
        "Paying with: nothing, this account is unlimited"])
    (filter identity
            @[(if plan
                (string (plan-name plan) " plan: " (count-text (or (plan "left") 0)) " of "
                        (count-text (or (plan "requests") 0)) " requests left"
                        (if-let [d (day-text (plan "ends_at"))] (string ", ends " d) "")
                        (if-let [threads (plan "threads")]
                          (string " · " (or (plan "running") 0) " of " threads " running") ""))
                (when (mode-offered? "subscription") "No plan."))
              (string "API credit: " (if (empty? rows) "none" (string/join (map money rows) ", ")))
              (string "Paying with: "
                      (cond (= pays "free") "a free key: Cyber v1 from this CLI, 256K context, 2 at once"
                            (= pays "free_locked") "nothing yet: a free key works once the account has topped up at https://nodecode.ai/account/top-up"
                            (= pays "plan") "the plan"
                            (= pays "balance") "API credit"
                            (mode-offered? "subscription")
                            "nothing yet: subscribe at https://nodecode.ai/pricing or add credit at https://nodecode.ai/account/top-up"
                            "nothing yet: add credit at https://nodecode.ai/account/top-up"))])))

(defn free-line
  "The line /usage and a sign-in print for the free key's USAGE."
  [usage]
  (string "Free key: "
          (if (= "free_locked" (get usage "pays"))
            "Cyber v1 at no cost once the account has topped up at https://nodecode.ai/account/top-up"
            "Cyber v1 at no cost from this CLI, 256K context, 2 at once (nodecode-free in /models)")))

# ------------------------------------------------- the verbs, on stdout

(defn open-target
  "Hand URL to the platform's own opener, detached. => true when the opener
  started, nil where none can show it (no display: an ssh session)."
  [url]
  (def argv
    (case (os/which)
      :macos ["open" url]
      :windows ["cmd" "/c" "start" "" url]
      (when (or (not (util/blank? (os/getenv "DISPLAY"))) (not (util/blank? (os/getenv "WAYLAND_DISPLAY"))))
        (when (util/which "xdg-open") ["xdg-open" url]))))
  (when argv
    (try (do (os/spawn argv :p {:in :pipe :out :pipe :err :pipe}) true) ([_] nil))))

(defn next-step
  "What a sign-in prints last: the default model it chose, LEAD on
  PROVIDER, or that /models chooses one."
  [lead &opt prov]
  (if lead
    (string "Default model: " (or prov own-provider) " " lead ". Run nodecode to start.\n")
    "Run nodecode, then /models to choose a nodecode model.\n"))

(defn usage-print-text
  "The meter a fresh sign-in prints -- FREE, a free key handed over beside
  KEY, its line too -- what MODE still lacks, and the next step."
  [mode key base request &opt lead prov free]
  (def out @"")
  (def [ok usage] (try [true (usage-read key base :request request)] ([e] [false e])))
  (if (not ok)
    (buffer/push out "The account's meter could not be read yet: " (error-text usage) "\n")
    (do
      (each l (usage-lines usage) (buffer/push out l "\n"))
      (when free
        (def [fok fusage] (try [true (usage-read free base :request request)] ([e] [false e])))
        (if fok (buffer/push out (free-line fusage) "\n")
          (buffer/push out "The account's meter could not be read yet: " (error-text fusage) "\n")))
      (cond
        (house? usage) nil
        (and (= mode "subscription") (not (dictionary? (usage "plan"))))
        (buffer/push out "This account holds no plan, and plans are not sold now: it runs on API credit, added at https://nodecode.ai/account/top-up\n")
        (and (= mode "api") (empty? (balance-rows usage)) (not (dictionary? (usage "plan"))))
        (buffer/push out "This account has no API credit yet: add some at https://nodecode.ai/account/top-up\n"))))
  (buffer/push out (next-step lead prov))
  (string out))

(defn- home-abbreviated
  "P with the operator's home written `~' (lib/paths.lisp home-abbreviated):
  a Windows path comes spelled with `\\' or `/' and in either case, so the
  home is found in it whatever its spelling, and the rest is written with `/'."
  [p]
  (def h (paths/account-home))
  (defn slashed [t] (if util/windows? (string/replace-all "\\" "/" t) t))
  (defn folded [t] (if util/windows? (string/ascii-lower (slashed t)) t))
  (if (and h (pos? (length h)) (string/has-prefix? (string (folded h) "/") (folded p)))
    (string "~" (slashed (string/slice p (length h))))
    p))

(defn login
  "Sign this machine in: with MODE, in a browser -- the page opened where
  there is a display, printed always -- then the account's meter; with CODE
  or neither and no MODE, the Machines-page link. OUTPUT takes each piece of
  text as it is said. => the name the machine was let in under."
  [code &named mode output request clock wait open usage-request]
  (def output (or output (fn [text] (prin text) (flush))))
  (def request (or request login-request))
  (def open (or open open-target))
  (def usage-request (or usage-request gate-request))
  (preflight)
  (def c (claim code mode request))
  (def url (c :confirm))
  (def again (if mode "nodecode login" "nodecode machine link"))
  (if mode
    (let [opened (= true (try (open url) ([_] nil)))]
      (output (string (if opened "Your browser is open at nodecode.ai" "Open this page in a browser, on this machine or any other")
                      ":\n  " url "\n  Code: " (c :code) " (the page shows the same code)\n"
                      "Sign in with your nodecode.ai account and allow this machine. Waiting (Ctrl+C cancels).\n")))
    (output (string "Link this machine to your account:\n  " url "\n  Code: " (c :code)
                    "\nCheck the machine shown there and approve it. Waiting for approval (Ctrl+C cancels).\n")))
  (def reply (await c :request request :clock clock :wait wait :again again))
  (def name (reply "name"))
  (def saved (home-abbreviated (paths/auth-path)))
  (login-save reply)
  (save-machine-link (c :id) (c :poll))
  (def lead (default-model reply :request usage-request))
  (def prov (grant-provider reply lead))
  (def free (let [f (reply "free_api_key")] (unless (util/blank? f) f)))
  (when lead (persist-model-pin prov lead))
  (if mode
    (do (output (string "Signed in" (if name (string " on " name) "") ". "
                        (if free "Account key and free key" "Account key") " saved to " saved ".\n"))
      (output (usage-print-text mode (reply "api_key") (reply "base_url") usage-request lead prov free)))
    (output (string "Linked" (if name (string " as " name) "") ". Account key saved to " saved ".\n"
                    "With /link turned on in nodecode, the Machines page shows its address.\n"
                    (next-step lead prov))))
  name)

# ------------------------------------------------- the organism's read model

(def state
  "What the organism holds of the account, live only: :usage and :free, the
  meters as last read ({:usage obj :read-at s} or {:error text :read-at s}),
  and :login, the sign-in a shell's /login started."
  @{:usage nil :free nil :login nil})

(defn- usage-state [prov held max-age request]
  # A failed read is kept as long as a good one, so a gate that is down is
  # asked once a MAX-AGE, not once a frame.
  (def cred (credential prov))
  (def now (os/time))
  (cond
    (nil? cred) nil
    (and held (< (- now (held :read-at)) max-age)) held
    (let [[key base] cred
          [ok u] (try [true (usage-read key base :request request)] ([e] [false e]))]
      (if ok {:usage u :read-at now} {:error (error-text u) :read-at now}))))

(defn account-usage
  "The account key's meter, read again when older than MAX-AGE seconds; nil
  with no nodecode.ai key."
  [&named max-age request]
  (put state :usage (usage-state own-provider (state :usage) (or max-age 30) request))
  (state :usage))

(defn free-usage
  "The free key's meter, as account-usage keeps the account key's."
  [&named max-age request]
  (put state :free (usage-state free-provider (state :free) (or max-age 30) request))
  (state :free))

(defn broadcast-account-changed
  "Tell every attached client that this home's nodecode.ai sign-in moved:
  ACCOUNT is signed_out or signed_in, TEXT the words that say so. It rides
  model_changed, session-less: the models a turn reaches moved with the key."
  [account &opt text]
  (def payload @{"type" "model_changed" "account" account})
  (when text (put payload "text" text))
  (organism/publish payload))

(defn- meter-json [usage]
  (if usage
    (let [[lbl value tone] (meter usage)] @{"label" lbl "value" value "tone" tone})
    :null))

(defn account-json
  "The account's read model a shell draws: whether this home is signed in,
  the meter's words and tone -- the free key's apart, in `free' -- the lines
  /usage prints, the gate's usage as it came, and the sign-in in flight.
  FRESH reads the meters again however new they are."
  [&named request fresh]
  (def max-age (when fresh 0))
  (def st (account-usage :request request :max-age max-age))
  (def usage (when st (st :usage)))
  (def fst (free-usage :request request :max-age max-age))
  (def free (when fst (fst :usage)))
  (def login (state :login))
  @{"signed_in" (truthy? (or st fst))
    "meter" (meter-json usage)
    "free" (meter-json free)
    "lines" @[;(cond usage (usage-lines usage) (and st (st :error)) [(st :error)] [])
              ;(if free [(free-line free)] [])]
    "error" (or (when st (st :error)) :null)
    "usage" (or usage :null)
    "login" (if login
              @{"state" (string (login :state)) "mode" (login :mode) "url" (login :url) "code" (login :code)
                "opened" (truthy? (login :opened)) "text" (or (login :text) :null)}
              :null)})

(defn login-start
  "Begin MODE's browser sign-in for this organism's home -- claim, open the
  page where this machine has a display, ask after it in a fiber of its own
  -- and answer the sign-in at once. A sign-in already waiting is answered
  again, not claimed twice."
  [mode &named request open usage-request]
  (unless (index-of mode account-modes)
    (error (string "/login signs in for subscription or api, not \"" mode "\".")))
  (if (= :waiting (get-in state [:login :state]))
    (state :login)
    (do
      (preflight)
      (def c (claim nil mode (or request login-request)))
      (def url (c :confirm))
      (def opened (= true (try ((or open open-target) url) ([_] nil))))
      (def login @{:state :waiting :mode mode :url url :code (c :code) :opened opened :text nil :at (os/time)})
      (put state :login login)
      (defn settle [st text] (put state :login (merge login {:state st :text text})))
      (tasks/spawn "nodecode-account-login"
                   (fn []
                     (try
                       (let [reply (await c :request request :again "/login")
                             name (reply "name")]
                         (login-save reply)
                         (save-machine-link (c :id) (c :poll))
                         (put state :usage nil) (put state :free nil)
                         (def lead (when-let [id (default-model reply :request usage-request)]
                                     (when (try (do (persist-model-pin (grant-provider reply id) id) true) ([_] nil)) id)))
                         (def st (account-usage :max-age 0 :request usage-request))
                         (def m (when (and st (st :usage)) (let [[l v] (meter (st :usage))] (string l " " v))))
                         (def text (string "Signed in to nodecode.ai" (if name (string " on " name) "")
                                           (if m (string " · " m) "") (if lead (string " · default model " lead) "")))
                         (settle :signed-in text)
                         (broadcast-account-changed "signed_in" text)
                         (organism/notice text))
                       ([e]
                         (def text (sign-in-text e))
                         (settle :failed text)
                         (organism/notice text :level :warning)))))
      login)))

(defn account-text
  "The read model J (account-json) as the line-mode shell prints /account."
  [j]
  (if (and (j "signed_in") (not (empty? (j "lines"))))
    (string/join (j "lines") "\n")
    "Not signed in to nodecode.ai: /login signs in"))

(defn login-text
  "What /login says of the sign-in LOGIN (login-start's) while it waits."
  [login]
  (string (if (login :opened) "Your browser is open at nodecode.ai" "Open this page in a browser, on this machine or any other")
          ":\n  " (login :url) "\n  Code: " (login :code) " (the page shows the same code)\n"
          "Sign in with your nodecode.ai account and allow this machine; a notice says when it lands."))

# ---------------------------------------------------------------- signing out

(defn end-machine
  "Sign this machine out on its nodecode.ai account: DELETE
  /api/link/<id> with LINK's own poll secret, which revokes its keys there.
  => :signed-out, :already when the account had signed it out before, or
  the words why the account was not told."
  [link &named request]
  (def id (link "request"))
  (def poll (link "poll"))
  (if (not (and (string? id) poll))
    "this home's link to the account is incomplete"
    (let [[ok r] (try [true ((or request login-request) "DELETE" (string "/api/link/" id) nil (string poll) 10)]
                   ([e] [false e]))]
      (if (not ok) (error-text r)
        (let [[reply status] r]
          (case status
            200 :signed-out
            410 :already
            (string (string/trimr (or (when (string? (get reply "error")) (reply "error")) "nodecode.ai refused") ".")
                    " (HTTP " status ")")))))))

(defn logout-words
  "What a sign-out says of the account, ENDED being end-machine's answer,
  or nil when this home held a key and no link to sign the machine out with."
  [ended]
  (case ended
    :signed-out "Signed out of nodecode.ai: this machine's key is ended on the account"
    :already "Signed out of nodecode.ai: the account had signed this machine out already"
    nil "Signed out of nodecode.ai here; remove this machine at https://nodecode.ai/account/machines to end its key there too"
    (string "Signed out here, but nodecode.ai was not told (" (string/trimr ended ".")
            "): sign this machine out at https://nodecode.ai/account/machines to end its key")))

(defn logout
  "Sign this home out of nodecode.ai: sign the machine out on the account
  by its link, take the account's key out of auth.json (and out of its own
  secret file, and an inline providers.nodecode.api_key), forget the
  machine link, and drop the meter and any sign-in in flight. => [WORDS
  OUT], OUT whether a key or a link went. Signed out already, it says so
  and writes nothing."
  [&named request]
  (def key (credential))
  (def free (credential free-provider))
  (def linked (machine-link))
  (put state :usage nil) (put state :free nil) (put state :login nil)
  (if (not (or key free linked))
    ["Not signed in to nodecode.ai: nothing to sign out of" false]
    (let [ended (when linked (end-machine linked :request request))]
      (when key
        (save-provider-api-key own-provider nil)
        (when (get (config-provider own-provider) "api_key")
          (config/set-in! ["providers" own-provider "api_key"] nil)))
      (when free (forget-free-key))
      (when linked (update-auth-file (fn [auth] (put auth "machine_link" nil))))
      (def still (credential))
      (def pin (model-pin))
      [(string (logout-words ended)
               (if still " · a nodecode.ai key still reaches this home from the environment or a config command: remove it there" "")
               (if (and (not still) pin (own-provider? (pin 0))) " · the default model needs /login or /models" ""))
       true])))

(defn logout-json
  "Sign this home out in this process and answer account-json, `logout' the
  words -- NOTE after them when something went -- and `signed_out' whether a
  key or a link went."
  [&opt note &named request]
  (def [text out] (logout :request request))
  (def j (account-json))
  (put j "logout" (if (and out note) (string text " · " note) text))
  (put j "signed_out" out)
  j)

(defn organism-logout
  "The organism's sign-out: logout-json, and when a key or a link went,
  every attached client is told."
  [&named request]
  (def j (logout-json nil :request request))
  (when (j "signed_out") (broadcast-account-changed "signed_out" (j "logout")))
  j)
