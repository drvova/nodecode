# client.janet -- attaching to the organism that serves a home: find it
# from the store's .owner file, or start one (`nodecode serve`) and wait for
# it; then the challenge, the operator token, and a frame stream.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./paths)
(import ./config)
(import ./store)
(import ./sys)

(var self-argv
  "The argv that starts this program again: the binary, or janet and main.janet."
  nil)

(defn self [] (or self-argv [(or (dyn :executable) "nodecode")]))

(var jail
  "In a sandboxed shell (jail.janet's preflight), how its organism is
  spawned: {:wrap (fn [argv]) giving the jailed argv, :stdout (fn [f]) calling
  F with the listener the jail's stdout must be}; nil everywhere else."
  nil)

(defn operator-token
  "The gateway's operator token as upstream's gateway-configured-operator-token
  resolves it, without the store: the environment's
  (NODECODE_GATEWAY_OPERATOR_TOKEN, then NODECODE_OPERATOR_TOKEN -- what a
  sandboxed shell mints for its jail), else the first line of this home's
  operator-token file, else the shared config's gateway.operator_token; nil
  when none says one."
  []
  (defn text [v] (when (string? v) (let [t (util/trim v)] (unless (empty? t) t))))
  (or (some |(text (os/getenv $)) ["NODECODE_GATEWAY_OPERATOR_TOKEN" "NODECODE_OPERATOR_TOKEN"])
      (text (first (string/split "\n" (or (util/slurp-or (paths/token-path)) ""))))
      (text (try (config/get-in ["gateway" "operator_token"]) ([_] nil)))))

(defn owner-port
  "The port of the organism that serves STORE-PATH, or nil when none does."
  [store-path]
  (when (store/owned-elsewhere? store-path)
    (get (store/read-owner store-path) "port")))

(defn pid-alive?
  "Whether process PID runs."
  [pid]
  (util/pid-live? pid))

(defn handing-over?
  "Whether the organism serving STORE-PATH is between itself and its
  successor (restart.janet): it let the store go for the release `current'
  names, and its .owner says so while it is alive. A client waits then; it
  never starts an organism of its own in that gap."
  [store-path]
  (def owner (store/read-owner store-path))
  # A jailed owner names its pid in the jail's own pid namespace, which
  # means nothing here: its lock vouches.
  (truthy? (and (dictionary? owner) (owner "handover")
                (if jail (store/owned-elsewhere? store-path) (pid-alive? (owner "pid"))))))

(defn serve-program
  "The executable a client starts an organism with: in the installer's
  layout, the one `current' names -- the release this home installed last,
  whichever build this client is (upstream's serve-command) -- else this
  program."
  []
  (def argv (self))
  (def exe (first argv))
  (def cur (when (and (= 1 (length argv)) (string? exe))
             (util/path-join (util/dirname (util/dirname (util/resolve-path exe))) "current" (util/basename exe))))
  (if (and cur (util/file? cur)) [cur] argv))

(defn spawn-organism
  "Start `nodecode serve` for STORE-PATH in the background, detached from
  this terminal, its output in the home's log."
  [store-path &opt extra-env]
  (def log (paths/log-path))
  (util/mkdirp (util/dirname log))
  (def out (util/child-log log))
  (def env (merge (os/environ) {"NODECODE_HOME" (paths/home)} (or extra-env {})))
  (def argv [;(serve-program) "serve" "--store" store-path])
  # A jailed serve's stdout is the listener the jail is reached by, and its
  # stderr the log (jail.janet).  Detached: srt outlives this shell until
  # the organism it jails ends, and then takes down what it set up (its
  # proxy, its placeholders in the folder) -- killed with the shell, it
  # would leave them behind.
  (def proc (if jail
              ((jail :stdout) (fn [listener]
                                (os/spawn ((jail :wrap) argv) :pde
                                          (merge env {:in :pipe :out (or listener out) :err out}))))
              (os/spawn argv :pe (merge env {:in :pipe :out out :err out}))))
  (file/close out)
  proc)

(defn- boot-failure
  "Why the organism whose log lines start at byte FROM of the home's log
  ended as it started: the error it logged last, else where to look."
  [from]
  (def text (try (with [f (file/open (paths/log-path) :rb)] (file/seek f :set from) (file/read f :all)) ([_] nil)))
  (def said (last (filter |(string/has-prefix? "error: " $) (util/lines (or text "")))))
  (if said (string/slice said (length "error: "))
    (string "it stopped as it started; " (paths/log-path) " has its last words")))

(defn- start-organism
  "spawn-organism, its end watched and reaped (a dropped handle is
  collected, and Janet's collector kills a process nobody waited on).
  => @{:proc :failure}, :failure why it ended when it ended in an error."
  [store-path extra-env]
  (def from (or (os/stat (paths/log-path) :size) 0))
  (def started @{:proc (spawn-organism store-path extra-env)})
  (ev/spawn (let [code (try (os/proc-wait (started :proc)) ([_] nil))]
              (when (and code (not= 0 code)) (put started :failure (boot-failure from)))))
  started)

(defn wait-ended
  "Wait till PROC, an organism find-or-start started, has ended; its exit code."
  [proc]
  (while (nil? (get proc :return-code)) (ev/sleep 0.02))
  (proc :return-code))

(def wait-said-after "How long a start may take before the wait for it says what it is at." 1.5)

(defn- wait-line
  "What says on stderr what a client waits for: a function of the words, nil
  taking them back.  On a terminal one row, written over; else a line for
  each thing the organism is at, its counts (past a comma) left out."
  []
  (def tty (os/isatty stderr))
  (var said "")
  (fn [words]
    (def line (cond (nil? words) "" tty (string words "…") (first (string/split ", " words))))
    (unless (= line said)
      # Blanks, not an escape: a Windows console may read none yet.
      (if tty (eprin "\r" (string/repeat " " (length said)) "\r" line)
        (unless (empty? line) (eprint line)))
      (set said line)
      (eflush))))

(defn find-or-start
  "The port of the organism serving STORE-PATH, starting one when none runs
  (and none is handing over to its successor). Returns [port
  started-proc-or-nil]; raises why the one it started ended at once, when
  it did.  A start is waited for as long as it says what it is at
  (store/note-boot), and past `wait-said-after' that is said on stderr
  (or by SAY, `wait-line''s); one that said nothing new for SECONDS (30) is
  given up, and stopped when it was started here."
  [store-path &named seconds no-start extra-env say]
  # A port counts once it answers: the .owner a new organism finds still
  # names its predecessor's port until it writes its own, and between the
  # two a stale port refuses the connection.
  (defn answering [port]
    (when port
      (when-let [c (try (util/connect "127.0.0.1" port) ([_] nil))]
        (net/close c)
        port)))
  (var port (answering (owner-port store-path)))
  (var started nil)
  (def say (or say (wait-line)))
  (def seconds (or seconds 30))
  (def began (util/monotonic))
  (var heard-at began)
  (var heard nil)
  (var at nil)
  (defer (say nil)
    (while (and (nil? port) (< (- (util/monotonic) heard-at) seconds))
      (when-let [why (get started :failure)] (error why))
      (when (and (nil? started) (not no-start) (not (store/owned-elsewhere? store-path))
                 (not (handing-over? store-path)))
        (set started (start-organism store-path extra-env)))
      (ev/sleep 0.05)
      (def owner (when (store/owned-elsewhere? store-path) (store/read-owner store-path)))
      (when (and owner (not (deep= owner heard)))
        (set heard owner)
        (set heard-at (util/monotonic))
        (set at (get owner "starting")))
      (when (and at (>= (- (util/monotonic) began) wait-said-after))
        (say (string "Starting: " at)))
      (set port (answering (get owner "port")))))
  (unless port
    (when started (try (os/proc-kill (started :proc)) ([_] nil)))
    (error (if heard
             (string "the organism that holds this home, pid " (get heard "pid") ", has said nothing for "
                     (util/duration-text seconds) (if at (string " since it was " at) "") "; "
                     (paths/log-path) " has its last words")
             (string "no organism serves " store-path))))
  [port (get started :proc)])

(defn admin-value
  "What R, the answer to an admin command, carries, decoded; a refusal
  raises its words."
  [r]
  (if (= "accepted" (r "status"))
    (json/decode (get-in r ["response" "value"] "null"))
    (error (string (r "message")))))

(defn connect
  "Connect to the gateway on PORT and authenticate. Returns a connection:
  {:send (fn [obj]) :recv (fn [] obj-or-nil) :close (fn []) :ack ack}."
  [port &named token scopes client-id]
  (def stream (util/connect "127.0.0.1" port))
  (def next-line (util/line-reader stream @""))
  (defn recv []
    (when-let [line (next-line)]
      (try (json/decode line)
        ([e] (error (string e " in a frame of " (length line) " bytes: " (util/truncate line 400)))))))
  # The shell's prompts, dialogs and commands each send from their own fiber.
  (def locked (util/write-lock))
  (defn send [obj]
    (def frame (string (json/encode obj) "\n"))
    (locked (fn [] (net/write stream frame) (net/flush stream))))
  (def challenge (recv))
  (unless (and challenge (= "gateway_connect_challenge" (challenge "type")))
    (error "the gateway sent no challenge"))
  (send {"type" "gateway_connect" "challenge_nonce" (challenge "challenge_nonce")
         "client" {"id" (or client-id "nodecode-cli") "version" "1" "mode" "cli"
                   "platform" (string (os/which)) "instance_id" (util/token 6)}
         "auth" {"operator_token" (or token (operator-token) "")}
         "requested_scopes" (or scopes ["sync.read" "sync.write"])})
  (def ack (recv))
  (unless (and ack (= "gateway_connect_ack" (ack "type")))
    (net/close stream)
    (error (string "the gateway refused the connection: " (get ack "reason" "no answer"))))
  @{:send send :recv recv :close (fn [] (try (net/close stream) ([_] nil))) :ack ack :stream stream})

(defn command
  "Send COMMAND (a table with \"type\") and return the result frame for it;
  other frames that arrive first go to ON-FRAME."
  [conn cmd &opt on-frame]
  (def id (or (cmd "command_id") (util/random-id "c-" 10)))
  (def full (merge cmd {"command_id" id "correlation_id" id}))
  ((conn :send) {"type" "client_command" "command" full})
  (var result nil)
  (while (nil? result)
    (def f ((conn :recv)))
    (when (nil? f) (error "the gateway closed the connection"))
    (if (and (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
             (= id (get-in f ["payload" "result" "command_id"])))
      (set result (get-in f ["payload" "result"]))
      (when on-frame (on-frame f))))
  result)

(defn http-raw
  "METHOD PATH on the gateway on PORT with the operator's Bearer token, BODY
  (a value) sent as JSON.  Returns [status headers body]: HEADERS a table
  of lower-cased names, BODY the bytes as sent."
  [port method path &named token body]
  (def token (or token (operator-token) ""))
  (def payload (if (nil? body) "" (json/encode body)))
  (def stream (util/connect "127.0.0.1" port))
  (defer (try (net/close stream) ([_] nil))
    (net/write stream (string method " " path " HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: Bearer " token
                              (if (nil? body) "" (string "\r\nContent-Type: application/json\r\nContent-Length: " (length payload)))
                              "\r\nConnection: close\r\n\r\n" payload))
    (net/flush stream)
    (def buf @"")
    (while (net/read stream 65536 buf))
    (def text (string buf))
    (def split (or (string/find "\r\n\r\n" text) (length text)))
    (def head-lines (string/split "\r\n" (string/slice text 0 split)))
    (def status (scan-number (get (string/split " " (first head-lines)) 1 "0")))
    (def headers @{})
    (each l (slice head-lines 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    [status headers (string/slice text (min (length text) (+ 4 split)))]))

(defn http-request
  "METHOD PATH on the gateway on PORT with the operator's Bearer token, BODY
  (a value) sent as JSON.  Returns [status decoded-json-body]."
  [port method path &named token body]
  (def [status _ text] (http-raw port method path :token token :body body))
  [status (try (json/decode text) ([_] nil))])

(defn unknown-session?
  "Whether the organism on PORT holds no session SID: its control surface
  answers 404 unknown_session.  Any other answer, or none, is not that."
  [port sid]
  (def [status body] (try (http-request port "GET" (string "/api/gateway/sessions/" sid)) ([_] [nil nil])))
  (and (= 404 status) (= "unknown_session" (get-in body ["error" "code"]))))

(defn http-get
  "GET PATH from the gateway on PORT with the operator's Bearer token.
  Returns [status decoded-json-body]."
  [port path &named token]
  (http-request port "GET" path :token token))

(def launch-target-refusals
  "The codes a session's mint answers a target it cannot run on with."
  ["unknown_provider" "effort_unsupported"])

(defn mint-session
  "A fresh session minted standing by on the organism on PORT, in CWD,
  pinned to TARGET (a table of \"provider\", \"model\" and \"effort\") --
  upstream's ensure-gateway-session.  One the organism refuses is minted
  without it, the refusal said back.  => [SESSION-ID REFUSAL]."
  [port cwd target]
  (def sid (util/random-id "s-" 8))
  (defn mint [t]
    (http-request port "POST" "/api/gateway/sessions" :body (merge {"session_id" sid "cwd" cwd} (or t {}))))
  (def [status answer] (mint target))
  (def refusal (get answer "error"))
  (cond
    (= 200 status) [sid nil]
    (and target (dictionary? refusal) (index-of (refusal "code") launch-target-refusals))
    (let [[again _] (mint nil)]
      (unless (= 200 again) (error (string "the organism would not open a session (" again ")")))
      [sid (refusal "message")])
    (error (string "the organism would not open a session: "
                   (or (and (dictionary? refusal) (refusal "message")) status)))))

(defn free-loop
  "Ask the organism serving STORE-PATH, which does not answer, to stop the
  call that holds its event loop (exec/free-loop), by the one thing that
  reaches it then, a signal: SIGUSR1, sent only where its .owner says it is
  taken.  => the organism's pid, nil when none can be told."
  [store-path]
  (def owner (store/read-owner store-path))
  # A jailed organism's pid is the jail's own, and names another here.
  (when-let [pid (and (dictionary? owner) (nil? jail) (owner "pid"))]
    (when (owner "frees")
      (try (sys/pid-signal pid (if (= :linux (os/which)) 10 30)) ([_] nil)))
    pid))

# ------------------------------------------------------- the reconnect ladder
# Upstream's client/client-update.lisp: when the stream to the organism dies
# -- an update's restart handing the home to the next release, a crash -- a
# client retries quietly with a growing pause, reads the endpoint the store's
# .owner publishes again at every rung (the organism that comes back may
# serve another port), never starts an organism while one hands over, and
# starts one (the resurrection) when the owner is gone: at most
# resurrect-budget per outage, resurrect-rearm-seconds apart.

(def backoff-base-seconds "The first pause between two attempts." 0.25)
(def backoff-max-seconds "The longest pause between two attempts." 2)
(def resurrect-budget "Organisms one outage may start." 3)
(def resurrect-rearm-seconds "The least time between two of them." 30)

(defn reattach
  "Connect again to the organism serving STORE-PATH, walking the ladder
  until it answers or SECONDS (default: for ever) pass; ON-ATTEMPT, a
  function of the attempt number, the seconds since the outage began,
  whether it stopped starting organisms and why the last one it started
  ended at once (nil when none did), hears each failed rung. => the new connection, or nil past SECONDS."
  [store-path &named seconds client-id extra-env on-attempt]
  (def began (util/monotonic))
  (var attempt 0)
  (var spawns 0)
  (var spawned-at nil)
  (var started nil)
  (var conn nil)
  (while (nil? conn)
    (++ attempt)
    (def port (owner-port store-path))
    (if port
      (set conn (try (connect port :client-id client-id) ([_] nil)))
      (when (and (not (store/owned-elsewhere? store-path)) (not (handing-over? store-path))
                 (< spawns resurrect-budget)
                 (or (nil? spawned-at) (>= (- (util/monotonic) spawned-at) resurrect-rearm-seconds)))
        (++ spawns)
        (set spawned-at (util/monotonic))
        (set started (try (start-organism store-path extra-env) ([_] nil)))))
    (when (nil? conn)
      (def elapsed (- (util/monotonic) began))
      # Given up starting: the budget spent and the last one long gone.
      (def stalled (and (>= spawns resurrect-budget) spawned-at
                        (>= (- (util/monotonic) spawned-at) resurrect-rearm-seconds)))
      (when on-attempt (try (on-attempt attempt elapsed stalled (get started :failure)) ([_] nil)))
      (when (and seconds (>= elapsed seconds)) (break))
      (ev/sleep (min backoff-max-seconds (* backoff-base-seconds (math/pow 2 (min 8 (dec attempt))))))))
  conn)
