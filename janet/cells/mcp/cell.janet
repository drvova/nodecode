# mcp -- the MCP client: every tool of the servers under mcp.servers as a
# Janet function the model calls through eval.
#
# SPDX-License-Identifier: MIT
#
# Ported from nodecode-mcp in the cells hub (github.com/nodecode-ai/cells,
# tools/nodecode-mcp, MIT).  The cell reads `mcp.servers', connects each
# server (a command over stdio, or a URL over streamable HTTP) and turns
# every remote tool into a function in the eval environment, generated from
# the server's tools/list: mcp/SERVER/TOOL in kebab-case, keyword arguments
# folded to its input schema, its description as the docstring.  No provider
# tool is registered: the model reaches a server from eval, and (help :mcp)
# is the manual.
#
#   (mcp/files/read-file :path "/etc/hosts")   one tool
#   (mcp/call "files" "read_file" :path "x")   the same by name
#   (mcp/tools) (mcp/schema S T) (mcp/instructions S) (mcp/status) (mcp/restart S)
#
# Config, upstream's contract:
#   "mcp": {"servers": {"files": {"command": "mcp-files", "args": [...], "env": {...}, "timeout_ms": 30000},
#                       "remote": {"url": "https://host/mcp", "headers": {"Authorization": "Bearer ${file:~/.secrets/x}"}},
#                       "off": {"command": "x", "enabled": false}},
#           "inherit_env_allowlist": ["PATH", "HOME"], "lazy": true}
#
# Every read runs on the calling fiber under that call's own deadline; one
# request is in flight per server (its lock).  A server whose catalog is
# kept (<home>/mcp/NAME.tools.json) stands idle at start and is connected by
# its first call; any other connects at start on a fiber of its own.  A
# server in error gets one reconnect per call.  Header values are secrets and
# never appear in a status or an error.

# ------------------------------------------------------------ settings

(def settings
  "The cell's tunables (upstream's parameters); a test may move them."
  @{:default-timeout-ms 30000
    :result-limit 7000
    :max-timeout-seconds 600
    :primer-budget 12288
    :instructions-limit 2048
    :close-grace-seconds 1
    :stop-lock-seconds 2
    :sign-in-poll-seconds 0.5
    :sign-in-settle-seconds 2
    :sign-in-grace-seconds 2
    :sign-in-wait-seconds 600
    :log-directory nil})

(def- windows-essentials
  "What a Windows program needs whatever the allowlist: without SystemRoot
  Winsock cannot start (a server cannot listen or dial)."
  ["SystemRoot" "windir"])

(def default-inherit-env
  ["PATH" "HOME" "USER" "LANG" "LC_ALL" "LC_CTYPE" "TMPDIR" "TMP" "TEMP"
   "SHELL" "TERM" "COLORTERM" "NO_COLOR" "TZ"
   # Windows' own: its shell, its program lookup, the user's folders.
   ;(if (= :windows (os/which))
      ["SystemRoot" "windir" "ComSpec" "PATHEXT" "SystemDrive" "USERNAME" "USERPROFILE"
       "APPDATA" "LOCALAPPDATA" "ProgramData" "ProgramFiles" "ProgramFiles(x86)"
       "HOMEDRIVE" "HOMEPATH"]
      [])])

(def protocol-version "2025-06-18")
(def frame-limit (* 1024 1024))
(def max-list-pages 16)
(def max-tools-per-server 64)
(def tool-cache-version 2)

# ------------------------------------------------------------- helpers

(defn- now [] (os/clock :monotonic))
(defn deadline-after "An absolute deadline MS milliseconds from now." [ms] (+ (now) (/ ms 1000)))
(defn- remaining [deadline] (max 0 (- deadline (now))))
(defn- elapsed-ms [from to] (math/round (* 1000 (- to from))))

(defn- words [text]
  (if (nil? text) @[]
    (peg/match ~(any (+ (<- (some (if-not (set " \t\r\n\f") 1))) 1)) (string text))))

(defn one-line
  "VALUE as one line, blank runs collapsed; past CAP cut to CAP - 1 and ELLIPSIS."
  [value &opt cap ellipsis]
  (def text (string/join (words (if (nil? value) "" value)) " "))
  (if (and cap (> (length text) cap))
    (string (string/slice text 0 (dec cap)) (or ellipsis "..."))
    text))

(defn- trimmed [s] (string/trim (string s) " \t\r\n"))

(defn commas "N with thousands separators." [n]
  (def digits (string (math/floor n)))
  (def out @"")
  (eachp [i c] digits
    (when (and (pos? i) (zero? (% (- (length digits) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn- plural [n word] (string n " " word (if (= n 1) "" "s")))

(defn clip
  "TEXT cut at LIMIT with the cut disclosed."
  [text &opt limit]
  (def limit (or limit (settings :result-limit)))
  (if (> (length text) limit)
    (string (string/slice text 0 limit) "\n... [truncated " (commas (- (length text) limit)) " chars; raise :limit]")
    text))

(defn- show [v] (if (string? v) (string/format "%j" v) (json/encode v)))

(defn- jstr [obj & path]
  (def v (get-in obj path))
  (when (string? v) v))

(defn- jobj [obj & path]
  (def v (get-in obj path))
  (when (dictionary? v) v))

# Internal failures are tables {:mcp KIND :detail TEXT ...}; what the model
# reads is a string naming its kind, as upstream's conditions print.
(defn- fail [kind detail &opt more] (error (merge @{:mcp kind :detail detail} (or more {}))))
(defn- kind-of [e] (when (dictionary? e) (e :mcp)))
(defn- text-of [e] (if (dictionary? e) (or (e :detail) (string/format "%q" e)) (string e)))
(defn- model-error? [e] (and (string? e) (string/has-prefix? "MCP-" e)))

(defn- mcp-error [detail] (error (string "MCP-ERROR: " detail)))
(defn- offline [server detail] (error (string "MCP-OFFLINE: " server " is not available: " detail)))
(defn- timeout-error [server detail] (error (string "MCP-TIMEOUT: " server ": " detail)))
(defn- tool-error [server tool detail] (error (string "MCP-TOOL-ERROR: " server "/" tool ": " detail)))

(defn- url-decode [s]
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
  "The query of URL as [[key value] ...], decoded; nil when it has none."
  [url]
  (when-let [q (string/find "?" url)]
    (def query (string/slice url (inc q) (or (string/find "#" url) (length url))))
    (seq [part :in (string/split "&" query) :when (not (empty? part))
          :let [eq (string/find "=" part)]]
      (if eq [(url-decode (string/slice part 0 eq)) (url-decode (string/slice part (inc eq)))]
        [(url-decode part) ""]))))

(defn- param [params key] (get (find |(= key ($ 0)) (or params [])) 1))

# --------------------------------------------------------------- config

(defn- refuse [& parts] (error @{:mcp :refusal :detail (string ;parts)}))

(defn- cfg-string [section key]
  (def v (get section key))
  (cond (nil? v) nil
        (string? v) (let [t (string/trim v " \t")] (if (empty? t) nil t))
        (refuse key " must be a string, got " (show v))))

(defn- cfg-integer [section key dflt]
  (def v (get section key))
  (cond (nil? v) dflt
        (int? v) v
        (refuse key " must be an integer, got " (show v))))

(defn- cfg-boolean [section key dflt]
  (def v (get section key))
  (if (nil? v) dflt (truthy? v)))

(defn- cfg-string-list [section key]
  (def v (get section key))
  (cond (nil? v) @[]
        (indexed? v)
        (seq [e :in v
              :let [t (if (string? e) (string/trim e " \t") (refuse key " entries must be strings, got " (show e)))]
              :when (not (empty? t))]
          t)
        (refuse key " must be an array of strings, got " (show v))))

(defn- string-pairs
  "KEY's object of SECTION as [[name value] ...] in name order."
  [section key]
  (def v (get section key))
  (cond (nil? v) @[]
        (dictionary? v)
        (sort-by first (seq [[n e] :pairs v]
                         (unless (string? e) (refuse key "." n " must be a string, got " (show e)))
                         [n e]))
        (refuse key " must be an object, got " (show v))))

# A header or env value may name its secret rather than hold it:
#   ${NAME} or ${env:NAME}   a variable of this process
#   ${file:PATH}             a file's text, trimmed; PATH absolute or under ~/
# The spec keeps the reference; each connect resolves it afresh, and the
# value lives only in the transport.

(defn variable-name? [text]
  (truthy? (peg/match ~(* (+ (range "az" "AZ") "_") (any (+ (range "az" "AZ" "09") "_")) -1) text)))

(defn- parse-reference [inner where]
  (defn refuse-it []
    (refuse where ": ${" inner "} is not a reference this client reads: ${NAME}, ${env:NAME} or ${file:PATH}"))
  (cond
    (variable-name? inner) [:env inner inner]
    (string/has-prefix? "env:" inner)
    (if (variable-name? (string/slice inner 4)) [:env (string/slice inner 4) inner] (refuse-it))
    (string/has-prefix? "file:" inner)
    (let [path (string/slice inner 5)]
      (unless (or (string/has-prefix? "~/" path) (util/absolute? path))
        (refuse where ": ${" inner "} needs an absolute path or one under ~/"))
      [:file path inner])
    (refuse-it)))

(defn reference-pieces
  "TEXT as its literal strings and a parsed reference for each ${...}."
  [text where]
  (def pieces @[])
  (var start 0)
  (forever
    (def open (string/find "${" text start))
    (unless open
      (when (< start (length text)) (array/push pieces (string/slice text start)))
      (break))
    (def close (or (string/find "}" text open) (refuse where ": a ${ is unclosed")))
    (when (< start open) (array/push pieces (string/slice text start open)))
    (array/push pieces (parse-reference (string/slice text (+ open 2) close) where))
    (set start (inc close)))
  pieces)

(defn- checked-references [pairs key]
  (each [n v] pairs (reference-pieces v (string key "." n)))
  pairs)

(defn- reference-path [path]
  (if (string/has-prefix? "~/" path)
    (util/expand-home path)
    path))

(defn- reference-value [[kind name inner] where one-line?]
  (defn unresolved [& parts] (error @{:mcp :unresolved :detail (string where ": " ;parts)}))
  (def raw (case kind
             :env (os/getenv name)
             :file (try (string (slurp (reference-path name)))
                     ([e] (unresolved "cannot read ${" inner "}: " e)))))
  (def value (and raw (trimmed raw)))
  (cond (nil? raw) (unresolved "${" inner "} is unset")
        (empty? value) (unresolved "${" inner "} is empty")
        (string/find "\0" value) (unresolved "${" inner "} holds a NUL")
        (and one-line? (or (string/find "\n" value) (string/find "\r" value)))
        (unresolved "${" inner "} holds a line break")
        value))

(defn resolve-references
  "TEXT with each reference in it replaced by what it names; WHERE heads a
  refusal. ONE-LINE (a header's rule, the default) refuses a line break."
  [text where &opt one-line?]
  (default one-line? true)
  (if (string/find "${" text)
    (string/join (map |(if (string? $) $ (reference-value $ where one-line?)) (reference-pieces text where)))
    text))

(set oauth-secret-resolver resolve-references)

(defn- resolved-pairs [pairs key &opt one-line?]
  (map (fn [[n v]] [n (resolve-references v (string key "." n) one-line?)]) pairs))

(defn- parse-oauth
  "The `oauth' member of ENTRY: :off for false, else a table of its settings."
  [entry]
  (def value (get entry "oauth"))
  (cond
    (or (nil? value) (= value true)) @{}
    (= value false) :off
    (not (dictionary? value)) (refuse "oauth must be false or an object, got " (show value))
    (let [port (cfg-integer value "callback_port" 0)
          registration (or (cfg-string value "client_registration") "auto")
          metadata-url (cfg-string value "auth_server_metadata_url")
          secret (cfg-string value "client_secret")]
      (unless (<= 0 port 65535) (refuse "oauth.callback_port must be a port, got " port))
      (unless (index-of (string/ascii-lower registration) ["auto" "dcr" "cimd"])
        (refuse "oauth.client_registration must be auto, dcr or cimd, got " (show registration)))
      (unless (or (nil? metadata-url) (string/has-prefix? "https://" metadata-url)
                  (string/has-prefix? "http://127.0.0.1" metadata-url) (string/has-prefix? "http://localhost" metadata-url))
        (refuse "oauth.auth_server_metadata_url must be https"))
      (when secret (reference-pieces secret "oauth.client_secret"))
      @{:client-id (cfg-string value "client_id") :client-secret secret :scope (cfg-string value "scope")
        :callback-port (when (pos? port) port) :client-registration (keyword (string/ascii-lower registration))
        :auth-server-metadata-url metadata-url})))

(defn parse-server-entry
  "A spec for the mcp.servers entry ENTRY, or one carrying the refusal text.
  LAZY-DEFAULT is the section's `lazy'."
  [name entry &opt lazy-default]
  (default lazy-default true)
  (try
    (do
      (unless (and (string? name) (not (empty? name))
                   (peg/match ~(* (some (+ (range "az" "AZ" "09") (set "_-"))) -1) name))
        (refuse "server name " (show name) ": only letters, digits, _ and -"))
      (unless (dictionary? entry) (refuse "server " name " must be an object"))
      (def command (cfg-string entry "command"))
      (def url (cfg-string entry "url"))
      (def transport
        (let [value (get entry "transport")]
          (if (nil? value)
            (if (and url (nil? command)) :http :stdio)
            (let [type (cond (string? value) value
                             (dictionary? value) (cfg-string value "type")
                             (refuse "transport must be a string or an object, got " (show value)))
                  lower (string/ascii-lower (or type ""))]
              (cond (= lower "stdio") :stdio
                    (index-of lower ["http" "streamable-http" "streamable_http"]) :http
                    (refuse "transport must be stdio or http, got " (show type)))))))
      (case transport
        :stdio (unless command (refuse "server " name ": stdio needs a command"))
        :http (unless (and url (or (string/has-prefix? "http://" url) (string/has-prefix? "https://" url)))
                (refuse "server " name ": http needs an http(s) url")))
      (def timeout (let [v (cfg-integer entry "timeout_ms" 0)]
                     (cond (zero? v) (settings :default-timeout-ms)
                           (neg? v) (refuse "timeout_ms must be positive, got " v)
                           v)))
      @{:name name :transport transport :command command
        :args (cfg-string-list entry "args")
        :env (checked-references (string-pairs entry "env") "env")
        :url url
        :headers (checked-references (string-pairs entry "headers") "headers")
        :oauth (if (= transport :http) (parse-oauth entry) @{})
        :timeout-ms timeout
        :enabled (cfg-boolean entry "enabled" true)
        :lazy (cfg-boolean entry "lazy" lazy-default)})
    ([e]
      (if (= :refusal (kind-of e))
        @{:name (if (string? name) name (string name)) :transport :stdio :args @[] :env @[] :headers @[]
          :timeout-ms (settings :default-timeout-ms) :enabled false :lazy false :refusal (e :detail)}
        (error e)))))

(defn parse-mcp-section
  "[SPECS ALLOWLIST]: the servers of SECTION in name order, each validated on
  its own, and the env allowlist."
  [section]
  (if (dictionary? section)
    (let [servers (get section "servers")
          allowlist (if (nil? (get section "inherit_env_allowlist"))
                      default-inherit-env
                      (try (cfg-string-list section "inherit_env_allowlist")
                        ([e] (eprint "mcp: " (text-of e) "; using the default allowlist") default-inherit-env)))
          lazy (try (cfg-boolean section "lazy" true) ([e] true))]
      [(if (dictionary? servers)
         (seq [name :in (sort (keys servers))] (parse-server-entry name (servers name) lazy))
         @[])
       allowlist])
    [@[] default-inherit-env]))

(defn child-environment
  "The child's whole environment as NAME=VALUE strings: the allowlisted
  variables that exist here (exported shell functions skipped), and on
  Windows SystemRoot and windir always, then the entry's env on top, its
  references resolved."
  [spec allowlist]
  (def env (resolved-pairs (spec :env) "env" false))
  (def named (tabseq [[n _] :in env] n true))
  # Windows' names are one whatever their case.
  (def listed (tabseq [n :in allowlist] (string/ascii-upper n) true))
  (def allowlist (if (= :windows (os/which))
                   [;allowlist ;(filter |(not (listed (string/ascii-upper $))) windows-essentials)]
                   allowlist))
  [;(seq [name :in allowlist
          :let [value (os/getenv name)]
          :when (and value (not (string/has-prefix? "() {" value)) (not (named name)))]
      (string name "=" value))
   ;(map (fn [[n v]] (string n "=" v)) env)])

(defn log-directory [] (or (settings :log-directory) (paths/home "mcp")))
(defn stderr-log-path [name] (util/path-join (log-directory) (string name ".stderr.log")))
(defn tool-cache-path [name] (util/path-join (log-directory) (string name ".tools.json")))

(defn transport-text
  "How SPEC is reached, for a status line: the command, or the url and a
  header count; never a header value."
  [spec]
  (case (spec :transport)
    :stdio (string/join (filter identity ["stdio" (spec :command) ;(or (spec :args) [])]) " ")
    :http (let [n (length (or (spec :headers) []))]
            (string "http " (or (spec :url) "") (if (pos? n) (string " (" (plural n "header") ")") "")))))

(defn- has-authorization? [spec] (truthy? (find |(= "authorization" (string/ascii-lower ($ 0))) (spec :headers))))

(defn oauth-enabled?
  "Whether SPEC would sign in with OAuth: an http server sending no
  Authorization header of its own and not saying oauth: false."
  [spec]
  (and (= :http (spec :transport)) (not= :off (spec :oauth)) (not (has-authorization? spec))))

# ------------------------------------------------------------ JSON-RPC

(defn make-client [transport]
  @{:transport transport :next-id 0 :list-changed false :stale 0
    :server-info nil :protocol-version nil :instructions nil})

(defn- check-frame [text]
  (when (> (length text) frame-limit)
    (fail :closed (string "frame of " (commas (length text)) " characters exceeds the 1 MiB limit"))))

(defn send-message [client message deadline]
  (def text (json/encode message))
  (check-frame text)
  (((client :transport) :send) text deadline))

(defn rpc-send-request
  "Write METHOD's request; the id to await."
  [client method params deadline]
  (put client :next-id (inc (client :next-id)))
  (def id (client :next-id))
  (send-message client @{"jsonrpc" "2.0" "id" id "method" method "params" (or params @{})} deadline)
  id)

(defn rpc-await-reply
  "Read until ID answers; its result. METHOD names the wait in a timeout."
  [client id method deadline]
  (var result nil)
  (var done false)
  (while (not done)
    (def message (try (((client :transport) :receive) deadline)
                   ([e] (if (= :awaits-sign-in (kind-of e))
                          (fail :awaits-sign-in (e :detail) {:url (e :url) :redirect (e :redirect)
                                                             :request-id id :method method})
                          (error e)))))
    (cond
      (= message :closed) (fail :closed "connection closed")
      (= message :timeout) (fail :timeout (string "no answer to " method " within the deadline"))
      (let [inbound (jstr message "method")
            reply-id (get message "id")]
        (cond
          (and inbound (not (nil? reply-id)))
          # A server request: ping answers empty, anything else -32601.
          (send-message client (if (= inbound "ping")
                                 @{"jsonrpc" "2.0" "id" reply-id "result" @{}}
                                 @{"jsonrpc" "2.0" "id" reply-id
                                   "error" @{"code" -32601 "message" (string "client method " inbound " not supported")}})
                        deadline)
          inbound
          (when (= inbound "notifications/tools/list_changed") (put client :list-changed true))
          (not (and (number? reply-id) (= reply-id id)))
          (put client :stale (inc (client :stale)))
          (not (nil? (get message "error")))
          (let [err (message "error")]
            (fail :rpc-error (string "code " (or (and (dictionary? err) (number? (err "code")) (err "code")) 0) ": "
                                     (or (jstr err "message") "unspecified error"))
                  {:code (and (dictionary? err) (err "code"))}))
          (do (set result (or (message "result") @{})) (set done true))))))
  result)

(defn rpc-request
  "Send METHOD with PARAMS; its result, read until DEADLINE."
  [client method params deadline]
  (rpc-await-reply client (rpc-send-request client method params deadline) method deadline))

(defn result-instructions
  "The instructions an initialize RESULT carries, trimmed; nil for none."
  [result]
  (when-let [text (jstr result "instructions")]
    (def t (trimmed text))
    (unless (empty? t) t)))

(defn handshake
  "initialize, then notifications/initialized. RESULT is initialize's answer
  when a wait for it was taken up again."
  [client deadline &opt result]
  (def result (or result
                  (rpc-request client "initialize"
                               @{"protocolVersion" protocol-version
                                 "capabilities" @{}
                                 "clientInfo" @{"name" "nodecode" "version" "0.1.0"}}
                               deadline)))
  (put client :server-info (jobj result "serverInfo"))
  (put client :protocol-version (jstr result "protocolVersion"))
  (put client :instructions (result-instructions result))
  (send-message client @{"jsonrpc" "2.0" "method" "notifications/initialized" "params" @{}} deadline)
  result)

(defn tool-entry
  "One tools/list entry as {:name :description :schema}, or nil without a name."
  [object]
  (when-let [name (jstr object "name")]
    (unless (empty? name)
      @{:name name :description (or (jstr object "description") "")
        :schema (or (jobj object "inputSchema") (jobj object "input_schema") @{})})))

(defn list-tools
  "The server's catalog, following nextCursor up to 16 pages, keeping 64 tools."
  [client deadline]
  (def tools @[])
  (var cursor nil)
  (var pages 0)
  (forever
    (++ pages)
    (def result (rpc-request client "tools/list" (when cursor @{"cursor" cursor}) deadline))
    (each object (or (let [t (get result "tools")] (when (indexed? t) t)) [])
      (when-let [tool (and (dictionary? object) (tool-entry object))] (array/push tools tool)))
    (def next (jstr result "nextCursor"))
    (when (or (nil? next) (empty? next) (>= pages max-list-pages)) (break))
    (set cursor next))
  (put client :list-changed false)
  (if (> (length tools) max-tools-per-server)
    (do (eprint "mcp: keeping " max-tools-per-server " of " (length tools) " tools (the cap)")
      (array/slice tools 0 max-tools-per-server))
    tools))

# ----------------------------------------------------------------- stdio
#
# A child process speaking newline-delimited JSON-RPC; its stderr appended
# to <home>/mcp/NAME.stderr.log.  A read that waits looks at that log every
# half second: a command that signs in on its own (mcp-remote and its kind)
# prints an OAuth authorization address there and holds every request until
# a browser comes back to its loopback listener, so an address that stood
# two seconds unanswered ends the read (awaits-sign-in) and the process is
# kept: it is the one the browser answers.

(defn- file-size
  "PATH's length as an open handle reads it: Windows' directory entry (what
  stat reads) lags a file another process still has open for writing, the
  child's stderr log."
  [path]
  (or (try (with [f (file/open path :rb)] (file/seek f :end) (file/tell f)) ([_] nil)) 0))

(defn authorization-request
  "The OAuth authorization address on LINE -- an http(s) URL whose query asks
  response_type=code of a client_id -- as [URL REDIRECT-URI], or nil."
  [line]
  (var found nil)
  (var start (string/find "http" line))
  (while (and start (nil? found))
    (def end (or (find-index |(index-of $ [32 9 34 39 60 62]) (string/slice line start)) (- (length line) start)))
    (var url (string/slice line start (+ start end)))
    (while (and (not (empty? url)) (index-of (last url) [46 44 59 41])) (set url (string/slice url 0 -2)))
    (when (or (string/has-prefix? "https://" url) (string/has-prefix? "http://" url))
      (def params (query-params url))
      (when (and (= "code" (param params "response_type")) (param params "client_id"))
        (set found [url (param params "redirect_uri")])))
    (set start (string/find "http" line (inc start))))
  found)

(defn- sign-in-asked [t]
  (def path (t :log-path))
  (def mark (t :log-mark))
  (def end (if mark (file-size path) 0))
  (when (and mark (> end mark))
    (def from (max mark (- end 65536)))
    (def octets (try (with [f (file/open path :rb)] (file/seek f :set from) (file/read f (- end from))) ([_] nil)))
    (def cut (when octets (last (seq [[i c] :pairs octets :when (= c 10)] i))))
    (when cut
      (put t :log-mark (+ from cut 1))
      (each line (string/split "\n" (string/slice octets 0 cut))
        (when-let [[url redirect] (authorization-request line)]
          (put t :asked [url redirect (now)]))))))

(defn- check-sign-in [t]
  (sign-in-asked t)
  (when-let [[url redirect seen] (t :asked)]
    (when (>= (- (now) seen) (settings :sign-in-settle-seconds))
      (put t :asked nil)
      (fail :awaits-sign-in "its command asked for a sign-in in a browser" {:url url :redirect redirect}))))

(defn- exit-text [t]
  (cond (nil? (t :proc)) "no process"
        (nil? (t :exit)) "process still running"
        (string "process exited with " (t :exit) "; see " (t :log-path))))

(defn- read-frame
  "One line from the child, or :timeout, or :closed at EOF."
  [t deadline]
  (def buf (t :buf))
  (var out nil)
  (while (nil? out)
    (if-let [i (string/find "\n" buf)]
      (do
        (def line (string (buffer/slice buf 0 i)))
        (def rest (buffer/slice buf (inc i)))
        (buffer/clear buf) (buffer/push buf rest)
        # An answer: an address printed before it was not a wait on a browser.
        (put t :asked nil)
        (when (t :log-mark) (put t :log-mark (file-size (t :log-path))))
        (set out line))
      (do
        (when (> (length buf) frame-limit)
          (fail :closed "frame over the 1 MiB limit; connection dropped"))
        (def left (remaining deadline))
        (if (<= left 0)
          (set out :timeout)
          (let [got (try (ev/with-deadline (min left (settings :sign-in-poll-seconds))
                           (if (ev/read ((t :proc) :out) 65536 buf) :read :eof))
                      ([e] (if (= e "deadline expired") :waited (error e))))]
            (case got
              :eof (set out :closed)
              :waited (check-sign-in t)
              nil))))))
  out)

(defn- stdio-receive [t deadline]
  (if (t :closed) :closed
    (do
      (var out nil)
      (while (nil? out)
        (def frame (try (read-frame t deadline)
                     ([e] (if (kind-of e) (error e)
                            (fail :closed (string "read from the process failed (" e "); " (exit-text t)))))))
        (cond
          (keyword? frame) (set out frame)
          (empty? (string/trim frame " \t\r")) nil
          (let [[ok message] (try [true (json/decode frame nil true)] ([_] [false nil]))]
            (if (and ok (dictionary? message))
              (set out message)
              (eprint "mcp " (t :label) ": skipped a line that is not a JSON object: "
                      (if (> (length frame) 80) (string/slice frame 0 80) frame))))))
      out)))

(defn- stdio-send [t text deadline]
  (when (t :closed) (fail :closed "process closed"))
  (check-frame text)
  (try (do (ev/write ((t :proc) :in) (string text "\n")) nil)
    ([e] (fail :closed (string "write to the process failed (" e "); " (exit-text t))))))

(defn- await-exit [t seconds]
  (def until (+ (now) seconds))
  (while (and (nil? (t :exit)) (< (now) until)) (ev/sleep 0.05)))

(defn- stdio-close [t]
  (unless (t :closed)
    (put t :closed true)
    (def proc (t :proc))
    (try (ev/close (proc :in)) ([_] nil))
    # Stdin closed, then SIGTERM, then the whole tree killed: a server npx or
    # uvx started is a tree, not a process.
    (await-exit t (settings :close-grace-seconds))
    (when (nil? (t :exit))
      (try (os/proc-kill proc false :term) ([_] nil))
      (await-exit t (settings :close-grace-seconds)))
    (when (nil? (t :exit))
      (try (util/kill-tree proc) ([_] nil))
      (await-exit t (settings :close-grace-seconds)))
    (try (ev/close (proc :out)) ([_] nil)))
  true)

(var launch
  "Spawn ARGV with ENV (NAME=VALUE strings), stdin and stdout ours and stderr
  appended to the file ERR: the process.  The one spawn, which a test may replace."
  (fn [argv env err]
    (def opts @{:in :pipe :out :pipe :err err})
    (each pair env
      (def i (string/find "=" pair))
      (put opts (string/slice pair 0 i) (string/slice pair (inc i))))
    (os/spawn argv :pe opts)))

(defn start-stdio
  "Launch SPEC's command: a transport, or :closed naming why."
  [spec allowlist]
  (def log-path (stderr-log-path (spec :name)))
  (def env (child-environment spec allowlist))
  (def argv [(spec :command) ;(spec :args)])
  (def [ok v]
    (try
      (do
        (util/mkdirp (util/dirname log-path))
        (with [f (file/open log-path :ab)]
          (file/write f (string ";; mcp " (spec :name) ": launched " (util/iso-time) " "
                                (string/join argv " ") "\n")))
        (def mark (file-size log-path))
        (def err (file/open log-path :ab))
        # The child writes through the handle itself, which Windows does not
        # open for appending (the C runtime emulates it): it starts at the end.
        (file/seek err :end 0)
        (def proc (defer (file/close err) (launch argv env err)))
        [true @{:proc proc :log-path log-path :log-mark mark :label (string "stdio " (spec :command))
                :buf @"" :exit nil :asked nil :closed false}])
      ([e] [false e])))
  (unless ok
    # The spawn's own words name the command again: it is said once.
    (def said (string v))
    (def cut (string/find "): " said))
    (fail :closed (string "cannot launch " (spec :command) ": " (if cut (string/slice said (+ cut 3)) said))))
  (def t v)
  (ev/go (fn [] (put t :exit (try (os/proc-wait (t :proc)) ([_] -1)))))
  (put t :send (fn [text deadline] (stdio-send t text deadline)))
  (put t :receive (fn [deadline] (stdio-receive t deadline)))
  (put t :close (fn [] (stdio-close t)))
  (put t :kind :stdio)
  t)

# ------------------------------------------------------------------ HTTP
#
# Streamable HTTP: every message is POSTed to the one endpoint; a request's
# POST answers one JSON message (or an array) or an SSE body that carries the
# reply; a notification's gets 202.  A send does the whole exchange and
# queues what came back; a receive pops the queue, and an empty queue is the
# deadline.  The Mcp-Session-Id the initialize answer issues rides every
# later request and is DELETEd on close.  A failed status is named by its
# code only: header values are secrets.

(defn- request-headers [t &opt token]
  (def hs @{"content-type" "application/json"
            "accept" "application/json, text/event-stream"
            "mcp-protocol-version" (or (t :protocol-version) protocol-version)})
  (when-let [s (t :session-id)] (put hs "mcp-session-id" s))
  (each [n v] (t :headers) (put hs (string/ascii-lower n) v))
  (when token (put hs "authorization" (string "Bearer " token)))
  hs)

(defn- decode-message [text]
  (def [ok v] (try [true (json/decode text nil true)] ([_] [false nil])))
  (when (and ok (dictionary? v)) v))

(defn answer-awaited?
  "Whether the frame TEXT is a request -- a method and an id -- whose POST's
  response carries its answer."
  [text]
  (def m (decode-message text))
  (truthy? (and m (not (nil? (m "id"))) (m "method"))))

(defn- note-session [t headers]
  (def s (get headers "mcp-session-id"))
  (when (and (string? s) (not (empty? s))) (put t :session-id s)))

(defn- queue [t message] (when message (array/push (t :pending) message)))

(defn- read-bounded [resp]
  (def out @"")
  (while (def piece ((resp :next)))
    (buffer/push out piece)
    (when (> (length out) frame-limit) (fail :closed "response body over the 1 MiB limit")))
  (string out))

(defn- consume-response [t resp]
  (def status (resp :status))
  (def ctype (or (get-in resp [:headers "content-type"]) ""))
  (cond
    (index-of status [202 204]) nil
    (string/has-prefix? "application/json" ctype)
    (let [v (try (json/decode (read-bounded resp) nil true) ([e] (if (kind-of e) (error e) nil)))]
      (cond (dictionary? v) (queue t v)
            (indexed? v) (each m v (when (dictionary? m) (queue t m)))))
    (string/has-prefix? "text/event-stream" ctype)
    (do
      # The data events into the queue, up to the first reply.
      (var replied false)
      (def feed (http/sse-parser
                  (fn [ev]
                    (def m (decode-message (ev :data)))
                    (queue t m)
                    (when (and m (not (nil? (m "id"))) (nil? (jstr m "method"))) (set replied true)))))
      (var total 0)
      (var reading true)
      (while (and reading (not replied))
        (def piece ((resp :next)))
        (if (nil? piece)
          (set reading false)
          (do (+= total (length piece))
            (when (> total (* 64 frame-limit)) (fail :closed "event stream over its limit"))
            (feed piece))))
      (unless replied (feed "\n\n")))
    (fail :closed (string "HTTP " status " with content-type " (string/format "%j" ctype)))))

(defn- post-frame
  "POST TEXT on T and queue what the answer carries. => :sent, or :retry
  when MAY-RETRY and the transport's OAuth binding repaired a 401."
  [t text deadline &opt may-retry]
  (def awaited (answer-awaited? text))
  (def left (remaining deadline))
  (def binding (t :oauth))
  (def token (when binding (try (binding-token binding) ([e] (fail :closed (oauth-text e))))))
  (def outcome
    (try
      (ev/with-deadline (max 0.001 left)
        (def resp (http/open {:method "POST" :url (t :url) :headers (request-headers t token) :body text}))
        (defer (try ((resp :close)) ([_] nil))
          (def status (resp :status))
          (note-session t (resp :headers))
          (if (<= 200 status 299)
            (do (if awaited (consume-response t resp) (try (read-bounded resp) ([_] nil))) :sent)
            (let [body (try (read-bounded resp) ([_] ""))
                  message (decode-message body)
                  # OAuth first: a 401's body is an OAuth error object, never a reply.
                  repaired (and binding (index-of status [401 403])
                                (binding-unauthorized binding token (get (resp :headers) "www-authenticate") status))]
              (cond
                (and repaired may-retry) :retry
                repaired (sign-in-required (binding :name) :why "the server refused the refreshed token too")
                # A JSON-RPC error body is a per-call answer.
                (and message (= "2.0" (message "jsonrpc")) (not (nil? (message "id"))) (dictionary? (message "error")))
                (do (queue t message) :sent)
                (and (= status 404) (t :session-id))
                (do (put t :session-id nil) (fail :closed "HTTP 404: the session expired"))
                (fail :closed (string "HTTP " status)))))))
      ([e]
        (cond
          (kind-of e) (error e)
          (and (dictionary? e) (e :oauth)) (fail :closed (e :detail))
          (or (= e "deadline expired") (<= deadline (now)))
          (fail :timeout (string "no answer from " (t :url) " within the deadline"))
          (keyword? e) (error e)
          (fail :closed (string "request to " (t :url) " failed: " e))))))
  outcome)

(defn- http-close [t]
  (unless (t :closed)
    (put t :closed true)
    (when (t :session-id)
      (try (ev/with-deadline 5
             (def resp (http/open {:method "DELETE" :url (t :url)
                                   :headers (request-headers t (when-let [b (t :oauth)] (binding-kept-token b)))}))
             (try (read-bounded resp) ([_] nil))
             ((resp :close)))
        ([_] nil)))
    (array/clear (t :pending)))
  true)

(defn start-http [spec]
  (def t @{:url (spec :url) :headers (resolved-pairs (spec :headers) "headers") :spec spec
           :oauth (spec-binding spec (oauth-enabled? spec))
           :session-id nil :protocol-version nil :pending @[] :closed false :kind :http})
  (put t :send (fn [text deadline]
                 (when (t :closed) (fail :closed "transport closed"))
                 (check-frame text)
                 (when (= :retry (post-frame t text deadline true))
                   (post-frame t text deadline false))
                 nil))
  (put t :receive (fn [deadline]
                    (cond (t :closed) :closed
                          (not (empty? (t :pending))) (let [m (first (t :pending))] (array/remove (t :pending) 0) m)
                          :timeout)))
  (put t :close (fn [] (http-close t)))
  t)

# -------------------------------------------------------------- registry

(var registry
  "The live registry {:servers :allowlist :stopping}, or nil while the cell
  is not running."
  nil)

(defn- running-registry [] (or registry (mcp-error "the MCP cell is not running")))
(defn- server-name [server] ((server :spec) :name))
(defn registry-server-names [] (if registry (map server-name (registry :servers)) @[]))

(defn- set-state [server state &opt error-text]
  (put server :state state)
  (put server :error error-text)
  state)

(defn server-snapshot
  "A server's published fields."
  [server]
  (def spec (server :spec))
  @{:name (spec :name) :state (server :state) :error (server :error)
    :tool-count (length (server :tools)) :tools (server :tools)
    :transport (transport-text spec)
    :log-path (when (= :stdio (spec :transport)) (stderr-log-path (spec :name)))
    :timing (server :timing)
    :sign-in (get-in server [:sign-in :url])
    :instructions (server :instructions)
    :server-info (when-let [c (server :client)] (c :server-info))})

(defn make-server [spec]
  @{:spec spec :state (cond (spec :refusal) :refused (not (spec :enabled)) :disabled :disconnected)
    :error (spec :refusal) :client nil :tools @[] :instructions nil :symbols @[]
    :busy false :connected-at nil :timing nil :sign-in nil :settled true})

(defn make-registry-from-section [section]
  (def [specs allowlist] (parse-mcp-section section))
  @{:allowlist allowlist :servers (map make-server specs) :stopping false})

(defn find-server
  "The server called NAME, or MCP-UNKNOWN-SERVER naming the configured ones."
  [name]
  (or (find |(= name (server-name $)) ((running-registry) :servers))
      (error (string "MCP-UNKNOWN-SERVER: no MCP server named " (string/format "%j" (string name))
                     "; configured: " (string/join (let [n (registry-server-names)] (if (empty? n) ["none"] n)) ", ")))))

# One request in flight per server: its lock, waited for against the
# caller's own deadline.
(defn- acquire [server seconds]
  (def until (+ (now) seconds))
  (while (and (server :busy) (< (now) until)) (ev/sleep 0.01))
  (if (server :busy) false (do (put server :busy true) true)))

(defn- release [server] (put server :busy false))

(var sync-tool-functions nil)
(var refresh-primer nil)

(defn open-client
  "A client over a fresh transport to SPEC, nothing said on it yet."
  [spec allowlist]
  (make-client (case (spec :transport)
                 :stdio (start-stdio spec allowlist)
                 :http (start-http spec))))

(defn greet
  "The handshake on CLIENT, then its catalog: [TOOLS CONNECT-MS LIST-MS]."
  [client deadline]
  (def start (now))
  (handshake client deadline)
  (def t (client :transport))
  (when (= :http (t :kind)) (put t :protocol-version (client :protocol-version)))
  (def shaken (now))
  (def tools (list-tools client deadline))
  [tools (elapsed-ms start shaken) (elapsed-ms shaken (now))])

(defn- close-client [server]
  (put server :sign-in nil)
  (when-let [client (server :client)]
    (put server :client nil)
    (try (((client :transport) :close)) ([_] nil))))

(defn- failure-text [server e]
  (def spec (server :spec))
  (def detail (text-of e))
  (if (and (= :stdio (spec :transport)) (not= :unresolved (kind-of e)))
    (let [log (stderr-log-path (spec :name))]
      (if (string/find log detail) detail (string detail "; see " log)))
    detail))

(defn- save-tools
  "Keep TOOLS as the catalog SPEC's server listed last, with INSTRUCTIONS."
  [spec tools instructions]
  (try
    (do
      (util/mkdirp (log-directory))
      (util/write-atomic (tool-cache-path (spec :name))
                         (json/encode @{"version" tool-cache-version
                                        "reached" (transport-text spec)
                                        "tools" (map |@{"name" ($ :name) "description" ($ :description) "inputSchema" ($ :schema)} tools)
                                        "instructions" instructions}))
      true)
    ([e] (eprint "mcp " (spec :name) ": its catalog could not be kept: " e) nil)))

(defn saved-tools
  "[TOOLS INSTRUCTIONS] SPEC's server listed last, when kept for the way SPEC
  reaches it; nil otherwise."
  [spec]
  (def path (tool-cache-path (spec :name)))
  (when (util/file? path)
    (try
      (let [object (json/decode (slurp path) nil true)]
        (when (and (dictionary? object) (= tool-cache-version (object "version"))
                   (= (transport-text spec) (object "reached")))
          [(seq [e :in (or (object "tools") []) :let [tool (and (dictionary? e) (tool-entry e))] :when tool] tool)
           (result-instructions object)]))
      ([e] (eprint "mcp " (spec :name) ": its kept catalog is unreadable: " e) nil))))

(defn- publish-ready [server tools connect-ms list-ms]
  (put server :tools tools)
  (put server :instructions (when-let [c (server :client)] (c :instructions)))
  (put server :connected-at (os/time))
  (put server :timing [connect-ms list-ms])
  (put server :sign-in nil)
  (save-tools (server :spec) tools (server :instructions))
  (sync-tool-functions server)
  (set-state server :ready)
  (refresh-primer))

(defn- note-sign-in [server e]
  (def name (server-name server))
  (def method (e :method))
  (put server :sign-in @{:url (e :url) :redirect (e :redirect)
                         :held (case method "initialize" :initialize "tools/list" :catalog :call)
                         :id (e :request-id)
                         :until (+ (now) (settings :sign-in-wait-seconds))})
  (set-state server :error (string name " needs a sign-in in a browser: sign " name " in from /mcp"))
  (refresh-primer))

(defn connect-locked
  "Connect SERVER, its lock held: transport, handshake, catalog. True when
  ready; nil with the state :error otherwise."
  [server &opt deadline]
  (def spec (server :spec))
  (def allowlist (if registry (registry :allowlist) default-inherit-env))
  (def deadline (or deadline (deadline-after (spec :timeout-ms))))
  (close-client server)
  (put server :settled false)
  (set-state server :connecting)
  (defer (put server :settled true)
    (try
      (do
        # The client is published before a word is said on it, so a stop
        # closes a handshake that hangs.
        (def client (open-client spec allowlist))
        (put server :client client)
        (def [tools connect-ms list-ms] (greet client deadline))
        (publish-ready server tools connect-ms list-ms)
        true)
      ([e]
        (cond
          (= :awaits-sign-in (kind-of e)) (do (note-sign-in server e) nil)
          (and (keyword? e) (not (kind-of e))) (error e)
          (do (def text (failure-text server e))
            (close-client server)
            (set-state server :error text)
            (refresh-primer)
            nil))))))

(defn publish-idle
  "SERVER from the catalog it listed last: its functions, then :idle, no
  process started. True; nil when it has to connect to be known."
  [server]
  (def spec (server :spec))
  (when-let [[tools instructions] (and (spec :lazy) (= :disconnected (server :state)) (saved-tools spec))]
    (unless (empty? tools)
      (put server :tools tools)
      (put server :instructions instructions)
      (sync-tool-functions server)
      (set-state server :idle)
      true)))

(defn pending-sign-in?
  "True while SERVER's command still waits on the browser it asked for."
  [server]
  (def pending (server :sign-in))
  (def client (server :client))
  (truthy? (and pending client (< (now) (pending :until))
                (let [t (client :transport)] (and (= :stdio (t :kind)) (not (t :closed)) (nil? (t :exit)))))))

(defn sign-in-text
  "What a call held on SERVER's sign-in says: the address to open, whole."
  [server]
  (def name (server-name server))
  (def pending (server :sign-in))
  (string name " needs a sign-in in a browser: open " (pending :url) " and approve it. Its command waits for the answer at "
          (or (pending :redirect) "its own listener")
          (if (= :call (pending :held)) ", and the call it held goes through once it is signed in" "")
          ". From a browser on another machine, paste the address it lands on in /mcp, under "
          name "'s Paste where the browser landed"))

(defn- resume-sign-in
  "Take up what SERVER's command held for its sign-in, waiting at most WAIT
  seconds for it to answer: true once ready, nil while it still waits."
  [server deadline &opt wait]
  (def wait (or wait (settings :sign-in-grace-seconds)))
  (def client (server :client))
  (def pending (server :sign-in))
  (def start (now))
  (try
    (do
      (def answer-by (min deadline (+ start wait)))
      (case (pending :held)
        :initialize
        (do (handshake client deadline (rpc-await-reply client (pending :id) "initialize" answer-by))
          (def shaken (now))
          (publish-ready server (list-tools client deadline) (elapsed-ms start shaken) (elapsed-ms shaken (now))))
        :catalog
        (publish-ready server (list-tools client deadline) (get (server :timing) 0) (elapsed-ms start (now)))
        # A call held: its late answer is skipped; the next call finds out.
        (do (put server :sign-in nil) (set-state server :ready) (refresh-primer)))
      true)
    ([e]
      (case (kind-of e)
        :timeout nil
        :awaits-sign-in (do (note-sign-in server e) nil)
        (error e)))))

(defn- drop-connection
  "The transport is unusable: close it, publish :error, keep the catalog."
  [server e]
  (close-client server)
  (set-state server :error (failure-text server e))
  (refresh-primer))

(defn spawn-connect
  "Connect SERVER on a fiber of its own; the fiber, or nil when it cannot."
  [server]
  (when (and registry (not (registry :stopping))
             (not (index-of (server :state) [:disabled :refused :stopped])))
    (def timeout (/ ((server :spec) :timeout-ms) 1000))
    (ev/go (fn []
             (if (acquire server timeout)
               (defer (release server)
                 (try (connect-locked server) ([e] (eprint "mcp " (server-name server) ": " (text-of e)))))
               (eprint "mcp " (server-name server) ": busy, connect skipped"))))))

(defn- relist [server client deadline]
  (def start (now))
  (def tools (list-tools client deadline))
  (def list-ms (elapsed-ms start (now)))
  (put server :tools tools)
  (save-tools (server :spec) tools (server :instructions))
  (sync-tool-functions server)
  (refresh-primer)
  [tools list-ms])

(defn call-tool
  "tools/call on SERVER: the raw result object. Every failure is one of the
  MCP-* errors the model reads."
  [server tool-name arguments &opt timeout-seconds]
  (def name (server-name server))
  (def seconds (or timeout-seconds (/ ((server :spec) :timeout-ms) 1000)))
  (def deadline (+ (now) seconds))
  (unless (acquire server (remaining deadline))
    (timeout-error name "still connecting (or busy with another call); retry"))
  (var phase :idle)
  (defer (do (when (= phase :writing) (try (drop-connection server "interrupted while writing a frame") ([_] nil)))
           (release server))
    (def result
      (try
        (do
          (def client
            (case (server :state)
              :ready (server :client)
              :disabled (offline name "disabled in config (enabled: false)")
              :refused (offline name (or (server :error) "refused config"))
              :stopped (offline name "the cell is stopped")
              (if (index-of (server :state) [:error :disconnected :idle :connecting])
                (cond
                  (pending-sign-in? server)
                  (if (resume-sign-in server deadline) (server :client) (offline name (sign-in-text server)))
                  (connect-locked server deadline) (server :client)
                  (pending-sign-in? server) (offline name (sign-in-text server))
                  (offline name (or (server :error) "connect failed")))
                (offline name (string "state " (server :state))))))
          (set phase :writing)
          (def id (rpc-send-request client "tools/call" @{"name" tool-name "arguments" (or arguments @{})} deadline))
          (set phase :reading)
          (rpc-await-reply client id "tools/call" deadline))
        ([e]
          (set phase :idle)
          (cond
            (model-error? e) (error e)
            (= :awaits-sign-in (kind-of e))
            (do (note-sign-in server e) (offline name (sign-in-text server)))
            (= :timeout (kind-of e))
            (timeout-error name (string (e :detail) " (" seconds " s); the connection is kept and the late reply will be skipped"))
            (= :rpc-error (kind-of e)) (tool-error name tool-name (e :detail))
            (= :closed (kind-of e))
            (do (drop-connection server e) (offline name (server :error)))
            (keyword? e) (error e)
            (mcp-error (string name "/" tool-name ": " (text-of e)))))))
    (set phase :idle)
    (def client (server :client))
    # A relist failure keeps the old catalog; the connection's fate is the failure's.
    (when (and client (client :list-changed))
      (try (relist server client (deadline-after ((server :spec) :timeout-ms)))
        ([e] (if (= :closed (kind-of e)) (drop-connection server e)
               (eprint "mcp " name ": tools/list after list_changed failed: " (text-of e))))))
    result))

# What the page's Test answered upstream, kept for (mcp/test NAME): a
# configured server tested on its live connection, or one not ready given
# the reconnect a call would make; a server turned off is probed on a
# connection of its own, closed before the answer.

(defn- log-mark [spec]
  (when (= :stdio (spec :transport)) (file-size (stderr-log-path (spec :name)))))

(defn- log-since [spec mark &opt lines]
  (def text (when mark (try (with [f (file/open (stderr-log-path (spec :name)) :rb)]
                              (file/seek f :set mark) (string (or (file/read f :all) "")))
                         ([_] nil))))
  (def said (filter |(not (or (empty? (string/trim $)) (string/has-prefix? ";; mcp " $))) (if text (string/split "\n" text) [])))
  (unless (empty? said)
    (def kept (array/slice said (max 0 (- (length said) (or lines 12)))))
    (def joined (string/join kept "\n"))
    (if (> (length joined) 2000) (string (string/slice joined 0 2000) "...") joined)))

(defn probe
  "Try SPEC on a connection of its own: connect, list, close. The test table."
  [spec]
  (def deadline (deadline-after (spec :timeout-ms)))
  (def mark (log-mark spec))
  (var client nil)
  (def outcome
    (defer (when client (try (((client :transport) :close)) ([_] nil)))
      (try
        (do (set client (open-client spec (if registry (registry :allowlist) default-inherit-env)))
          (def [tools connect-ms list-ms] (greet client deadline))
          @{:ok true :connect-ms connect-ms :list-ms list-ms :tools tools :server-info (client :server-info)})
        ([e] @{:error (text-of e)}))))
  (if (outcome :ok) outcome (merge outcome {:said (log-since spec mark)})))

(defn test-server
  "Test SERVER on its live connection; one turned off is probed instead."
  [server]
  (def spec (server :spec))
  (def deadline (deadline-after (spec :timeout-ms)))
  (def mark (log-mark spec))
  (case (server :state)
    :refused @{:error (or (server :error) "refused by its entry in config.jsonc")}
    :disabled (probe spec)
    (if (not (acquire server (remaining deadline)))
      @{:error "busy past its deadline with a call or a connect; test it again in a moment"}
      (let [outcome
            (defer (release server)
              (try
                (cond
                  (= :ready (server :state))
                  (let [[tools list-ms] (relist server (server :client) deadline)]
                    @{:ok true :reused true :connect-ms (get (server :timing) 0) :list-ms list-ms :tools tools
                      :server-info ((server :client) :server-info)})
                  (if (pending-sign-in? server) (resume-sign-in server deadline) (connect-locked server deadline))
                  @{:ok true :connect-ms (get (server :timing) 0) :list-ms (get (server :timing) 1)
                    :tools (server :tools) :server-info ((server :client) :server-info)}
                  (pending-sign-in? server) @{:error (sign-in-text server)}
                  @{:error (server :error)})
                ([e]
                  (case (kind-of e)
                    :awaits-sign-in (do (note-sign-in server e) @{:error (sign-in-text server)})
                    :closed (do (drop-connection server e) @{:error (server :error)})
                    @{:error (text-of e)}))))]
        (if (outcome :ok) outcome (merge outcome {:said (log-since spec mark)}))))))

# --------------------------------------------------------------- surface
#
# Arguments: a keyword names a property of the tool's inputSchema by folding
# case and the -/_ separators (:per-page names per_page, :include-snapshot
# includeSnapshot); a string names it verbatim.  Values cross as JSON:
# strings and numbers as they are, true and false as themselves (:false too),
# nil absent, :null null, an array or tuple an array, a struct or table an
# object (keyword keys in snake_case).  :timeout (seconds) and :limit
# (characters) are consumed here.

(defn fold-name [text] (string/ascii-lower (string/replace-all "_" "" (string/replace-all "-" "" (string text)))))

(defn kebab
  "read_file -> read-file, searchIssues -> search-issues, Foo.Bar -> foo-bar."
  [text]
  (def out @"")
  (def s (string text))
  (defn alnum? [c] (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57)))
  (defn lower-or-digit? [c] (or (<= 97 c 122) (<= 48 c 57)))
  (var i 0)
  (while (< i (length s))
    (def c (s i))
    (if (alnum? c)
      (do (when (and (<= 65 c 90) (pos? i) (lower-or-digit? (s (dec i)))) (buffer/push out "-"))
        (buffer/push-byte out c)
        (++ i))
      (do (buffer/push out "-")
        (while (and (< i (length s)) (not (alnum? (s i)))) (++ i)))))
  (string/ascii-lower (string/trim (string out) "-")))

(defn schema-properties
  "The property names of SCHEMA, in the server's order."
  [schema]
  (when-let [props (jobj schema "properties")]
    (or (get props :json/order) (sort (keys props)))))

(defn schema-required [schema]
  (def r (get schema "required"))
  (if (indexed? r) (filter string? r) @[]))

(defn resolve-key
  "The property name KEY addresses: a string verbatim; a keyword by exact
  snake_case spelling first, then by fold, then as-is with - for _."
  [key schema]
  (cond
    (string? key) key
    (keyword? key)
    (let [plain (string/replace-all "-" "_" (string/ascii-lower (string key)))
          names (or (schema-properties schema) [])
          matches (filter |(= (fold-name $) (fold-name plain)) names)]
      (cond (index-of plain names) plain
            (empty? matches) plain
            (= 1 (length matches)) (first matches)
            (mcp-error (string ":" key " is ambiguous between " (string/join matches " and ") "; pass the name as a string"))))
    (mcp-error (string "argument name " (string/format "%q" key) " must be a keyword or a string"))))

(defn wire-value
  "VALUE as JSON; nil for absent."
  [value]
  (cond
    (or (string? value) (number? value) (boolean? value) (= value :null)) value
    (= value :false) false
    (nil? value) nil
    (dictionary? value)
    (let [object @{}]
      (eachp [k v] value
        (def wire (wire-value v))
        (unless (nil? wire)
          (put object (if (keyword? k) (string/replace-all "-" "_" (string/ascii-lower (string k))) (string k)) wire)))
      object)
    (indexed? value) (map |(let [w (wire-value $)] (if (nil? w) :null w)) value)
    (or (keyword? value) (symbol? value)) (string/ascii-lower (string value))
    (buffer? value) (string value)
    (string/format "%q" value)))

(defn build-arguments
  "[ARGUMENTS TIMEOUT LIMIT]: the object a tools/call carries, and the two
  keys consumed here."
  [schema args]
  (unless (even? (length args)) (mcp-error "arguments must be keyword value pairs"))
  (def arguments @{})
  (var timeout nil)
  (var limit nil)
  (var i 0)
  (while (< i (length args))
    (def key (args i))
    (def value (args (inc i)))
    (case key
      :timeout (do (unless (and (number? value) (pos? value)) (mcp-error ":timeout must be a positive number of seconds"))
                 (set timeout (min value (settings :max-timeout-seconds))))
      :limit (do (unless (and (int? value) (pos? value)) (mcp-error ":limit must be a positive integer"))
               (set limit value))
      (let [wire (wire-value value)]
        (unless (nil? wire) (put arguments (resolve-key key schema) wire))))
    (+= i 2))
  [arguments timeout limit])

(defn- base64-placeholder [what object key]
  (string "[mcp " what ": " (or (jstr object "mimeType") "unknown type") ", "
          (commas (length (or (jstr object key) ""))) " base64 bytes]"))

(defn render-result
  "A tools/call result as text: its content blocks, or its structuredContent,
  else the whole result."
  [result]
  (def content (get result "content"))
  (if (and (indexed? content) (not (empty? content)))
    (string/join
      (seq [block :in content
            :let [type (or (jstr block "type") "unknown")]]
        (cond
          (= type "text") (or (jstr block "text") "")
          (index-of type ["image" "audio"]) (base64-placeholder (string type " content") block "data")
          (= type "resource_link") (string "[mcp resource link: " (or (jstr block "uri") "?") "]")
          (= type "resource")
          (let [resource (or (jobj block "resource") @{})
                uri (or (jstr resource "uri") "?")]
            (if-let [text (jstr resource "text")]
              (string "[mcp resource " uri "]\n" text)
              (base64-placeholder (string "resource " uri) resource "blob")))
          (string "[mcp " type " content]")))
      "\n")
    (json/encode (or (jobj result "structuredContent") result) 2)))

(defn result-error? [result]
  (truthy? (or (= true (get result "isError")) (= true (get result "is_error")))))

(defn server-tool
  "The tool TOOL-NAME names on SERVER's catalog: exact, else the one whose
  folded name matches; nil while the catalog is empty."
  [server tool-name]
  (def tools (server :tools))
  (unless (empty? tools)
    (or (find |(= tool-name ($ :name)) tools)
        (let [matches (filter |(= (fold-name ($ :name)) (fold-name tool-name)) tools)]
          (when (= 1 (length matches)) (first matches)))
        (error (string "MCP-UNKNOWN-TOOL: " (server-name server) " has no tool " (string/format "%j" tool-name)
                       "; it has " (string/join (map |($ :name) (array/slice tools 0 (min 5 (length tools)))) ", ")
                       (if (> (length tools) 5) " ..." ""))))))

(defn tool-function-name
  "The function name for SERVER-NAME's TOOL-NAME, mcp/ left off."
  [server-name tool-name]
  (string (kebab server-name) "/" (kebab tool-name)))

(defn argument-text
  "A tool's arguments as keywords, required ones starred: `:path* :limit`."
  [tool]
  (def schema (tool :schema))
  (def required (schema-required schema))
  (string/join (map |(string ":" (kebab $) (if (index-of $ required) "*" "")) (or (schema-properties schema) [])) " "))

(defn tool-line [server-name tool]
  (def args (argument-text tool))
  (string "(mcp/" (or (tool :symbol) (tool-function-name server-name (tool :name)))
          (if (empty? args) "" (string " " args)) ") - " (one-line (tool :description) 120)))

(defn state-line
  "One status line for a server snapshot."
  [snapshot]
  (def {:name name :state state :error err :tool-count n :transport transport :server-info info} snapshot)
  (string name ": " state
          (if (index-of state [:ready :idle]) (string ", " (plural n "tool")) "")
          (if err (string " (" (one-line err 200) ")") "")
          ", " transport
          (if info (string ", server " (or (jstr info "name") "") (if-let [v (jstr info "version")] (string " " v) "")) "")))

(defn call
  "(mcp/call SERVER TOOL :key value ...): call TOOL on SERVER and return the
  result as text. :timeout SECONDS and :limit CHARACTERS are the call's own."
  [server-name tool-name & args]
  (unless (string? server-name) (mcp-error "the server is named by a string"))
  (unless (string? tool-name) (mcp-error "the tool is named by a string"))
  (def server (find-server server-name))
  # An idle server's catalog is the one it kept: the arguments resolve against it.
  (def tool (when (index-of (server :state) [:ready :idle]) (server-tool server tool-name)))
  (def name (if tool (tool :name) tool-name))
  (def [arguments timeout limit] (build-arguments (when tool (tool :schema)) args))
  (def result (call-tool server name arguments timeout))
  (def text (clip (render-result result) (or limit (settings :result-limit))))
  (when (result-error? result) (tool-error server-name name text))
  text)

(defn tools
  "Every tool of every server (or of SERVER-NAME), one line each."
  [&opt server-name]
  (def servers (if server-name [(find-server server-name)] ((running-registry) :servers)))
  (string/join
    (seq [server :in servers
          :let [snapshot (server-snapshot server)]
          line :in [(state-line snapshot) ;(map |(string "  " (tool-line (snapshot :name) $)) (snapshot :tools))]]
      line)
    "\n"))

(defn instructions
  "What every server (or SERVER-NAME) said about using it, whole."
  [&opt server-name]
  (def servers (if server-name [(find-server server-name)] ((running-registry) :servers)))
  (clip (string/join
          (seq [server :in servers
                :let [{:name name :state state :tool-count n :instructions text} (server-snapshot server)]]
            (cond text (string name ":\n" text)
                  (or (pos? n) (index-of state [:ready :idle])) (string name ": none given")
                  (string name ": not reached yet (" state ") - (mcp/status) says why")))
          "\n\n")))

(defn schema
  "The full inputSchema of TOOL-NAME on SERVER-NAME, as JSON text."
  [server-name tool-name]
  (def server (find-server server-name))
  (def tool (or (server-tool server tool-name)
                (error (string "MCP-UNKNOWN-TOOL: " server-name " has no catalog yet (" (server :state) ")"))))
  (json/encode (tool :schema) 2))

(def- no-servers-text "What /mcp and (mcp/status) say with no server set." "no MCP servers are configured: add one under mcp.servers in config.jsonc")

(defn status
  "One line per configured server: state, tools, transport, last error, the
  sign-in it waits on and a process's stderr log."
  []
  (def servers ((running-registry) :servers))
  (if (empty? servers)
    no-servers-text
    (string/join
      (seq [server :in servers :let [s (server-snapshot server)]]
        (string (state-line s)
                (if (s :sign-in) (string "\n  sign in: " (s :sign-in)) "")
                (if (s :log-path) (string "\n  stderr: " (s :log-path)) "")))
      "\n")))

(defn restart
  "Reconnect SERVER-NAME on a fiber of its own; (mcp/status) shows the outcome."
  [server-name]
  (def server (find-server server-name))
  (when (index-of (server :state) [:disabled :refused])
    (offline server-name (or (server :error) "disabled in config")))
  (if (spawn-connect server)
    (string "restarting " server-name "; (mcp/status) to follow")
    (string server-name " cannot be restarted now")))

# A command that signs in on its own (mcp-remote and its kind): the address
# it printed, and the address the browser landed on handed back to its own
# listener here.

(defn- loopback-host? [host] (truthy? (index-of (string/ascii-lower (or host "")) ["localhost" "127.0.0.1" "[::1]" "::1"])))

(defn- url-parts
  "{:scheme :host :port :path :query} of URL, or nil."
  [url]
  (when-let [m (peg/match ~(* (<- (+ "https" "http")) "://" (<- (+ (* "[" (some (if-not "]" 1)) "]") (some (if-not (set ":/?#") 1))))
                              (? (* ":" (<- :d+))) (<- (any (if-not (set "?#") 1))) (? (* "?" (<- (any (if-not "#" 1))))))
                          (string url))]
    (def has-port (and (>= (length m) 3) (peg/match ~(* :d+ -1) (m 2))))
    (def [port path query] (if has-port [(scan-number (m 2)) (get m 3 "") (get m 4)] [nil (get m 2 "") (get m 3)]))
    {:scheme (m 0) :host (m 1) :port (or port (if (= (m 0) "https") 443 80)) :path (if (empty? path) "/" path) :query query}))

(defn landing-refusal
  "Why ADDRESS is not where the browser of PENDING lands, or nil when it is."
  [pending address]
  (def redirect (when (pending :redirect) (url-parts (pending :redirect))))
  (def state (param (query-params (pending :url)) "state"))
  (def uri (url-parts address))
  (def params (query-params address))
  (cond
    (nil? redirect) "its command named no address for the browser to come back to"
    (not (and uri (= "http" (uri :scheme)) (loopback-host? (uri :host))
              (= (uri :port) (redirect :port)) (= (uri :path) (redirect :path))
              (or (param params "code") (param params "error"))
              (or (nil? state) (= state (param params "state")))))
    (string "that address does not belong to the sign-in its command waits for: it lands on "
            (pending :redirect) ", with that sign-in's state")))

(defn- hand-back [pending address]
  (def uri (url-parts address))
  (def port ((url-parts (pending :redirect)) :port))
  (def r (http/request {:method "GET" :url (string "http://127.0.0.1:" port (uri :path) (if (uri :query) (string "?" (uri :query)) ""))
                        :timeout 10}))
  (when (>= (r :status) 400) (error (string "its command refused the address (HTTP " (r :status) ")"))))

(defn- command-login [server address]
  (def name (server-name server))
  (def spec (server :spec))
  (if (not (acquire server (/ (spec :timeout-ms) 1000)))
    (string name " is busy with a call or a connect; try again in a moment")
    (defer (release server)
      (try
        (let [deadline (deadline-after (spec :timeout-ms))]
          (cond
            address
            (let [refusal (when (pending-sign-in? server) (landing-refusal (server :sign-in) address))
                  held (get-in server [:sign-in :held])]
              (cond (not (pending-sign-in? server)) (string name " has no sign-in waiting; (mcp/login " (string/format "%j" name) ") starts one")
                    refusal (string name ": " refusal)
                    (do (hand-back (server :sign-in) address)
                      (not (resume-sign-in server deadline (/ (spec :timeout-ms) 1000))))
                    (string name ": the address was handed to its command, which has not answered yet; (mcp/status) follows it")
                    (= held :call) (string name ": the address was handed to its command; the call it held goes through once it is signed in")
                    (string name ": signed in; connected, " (plural (length (server :tools)) "tool"))))
            (pending-sign-in? server) (sign-in-text server)
            (= :ready (server :state)) (string name " is connected; its command keeps its own sign-in")
            (index-of (server :state) [:disabled :refused :stopped]) (string name " is " (server :state) "; nothing to sign in")
            (connect-locked server deadline) (string name " connected without asking for a sign-in")
            (pending-sign-in? server) (sign-in-text server)
            (string name " did not ask for a sign-in: " (server :error))))
        ([e] (string name ": " (text-of e)))))))

(defn- sign-in-server [server-name]
  (def server (find-server server-name))
  (def spec (server :spec))
  (cond (not= :http (spec :transport)) (mcp-error (string server-name " is a stdio server: it signs in through its own command"))
        (= :off (spec :oauth)) (mcp-error (string server-name " says oauth: false in config.jsonc"))
        (not (oauth-enabled? spec)) (mcp-error (string server-name " sends its own Authorization header, so it never signs in with OAuth"))
        server))

(defn- server-oauth-settings [server]
  (def s ((server :spec) :oauth))
  (if (dictionary? s) s @{}))

(defn login
  "Sign in to SERVER-NAME. A stdio server whose command signs in on its own
  answers the address its command asked a browser to open; with ADDRESS, the
  address that browser landed on, the sign-in finishes. An http server that
  asks for OAuth: the address to open in a browser (handed to a browser here
  when there is one), the sign-in finishing on its own once the browser
  comes back and the server then connecting. With ADDRESS -- pasted back
  from another machine -- finish the sign-in in progress."
  [server-name &opt address]
  (unless (string? server-name) (mcp-error "the server is named by a string"))
  (def server (find-server server-name))
  (if (= :stdio ((server :spec) :transport))
    (command-login server address)
    (do
      (sign-in-server server-name)
      (try
        (if address
          (paste-sign-in server-name address)
          (let [outcome (start-sign-in server-name ((server :spec) :url) (server-oauth-settings server)
                                       :on-done (fn [] (spawn-connect server)))]
            (if (= outcome :refreshed)
              (string server-name ": signed in again with the kept refresh token; connecting")
              (let [[address redirect-uri opened] outcome]
                (string "Sign in to " server-name " in a browser" (if opened "; one here was handed the address" "")
                        ": " address "\nNodecode waits at " redirect-uri " for the answer, then connects " server-name
                        ". If the browser runs on another machine, paste the address it lands on in /mcp, under "
                        server-name "'s Paste where the browser landed")))))
        ([e] (string server-name ": the sign-in could not start: " (oauth-text e)))))))

(defn logout
  "Forget SERVER-NAME's sign-in -- its tokens, revoked where the server
  offers that, and its client registration -- and reconnect it."
  [server-name]
  (def server (sign-in-server server-name))
  (if (forget-sign-in server-name ((server :spec) :url) (server-oauth-settings server))
    (do (spawn-connect server) (string server-name ": signed out; its tokens are forgotten"))
    (string server-name ": no sign-in is kept")))

# -------------------------------------------------------------- wrappers
#
# One function per remote tool, bound in the eval environment as
# mcp/SERVER/TOOL: both halves folded to kebab-case (a fold collision keeps
# the later tool's raw lowercase name, then a numbered suffix), its body one
# call of mcp/call, its docstring the description, the call form and the
# arguments.  Made at connect time and from a kept catalog at start; a tool
# that vanishes from a fresh list is unbound.

(defn unique-function-name
  "TOOL-FUNCTION-NAME unless TAKEN holds it, then the raw lowercase tool
  name, then a numbered suffix."
  [server-name tool-name taken]
  (var candidate (tool-function-name server-name tool-name))
  (when (taken candidate)
    (set candidate (string (kebab server-name) "/"
                           (string/join (map |(if (or (<= 97 $ 122) (<= 48 $ 57) (= $ 45) (= $ 95)) (string/from-bytes $) "-")
                                             (string/ascii-lower tool-name)))))
    (var n 1)
    (def base candidate)
    (while (taken candidate) (++ n) (set candidate (string base "-" n))))
  (put taken candidate true)
  candidate)

(defn- tool-doc [server-name tool symbol]
  (def schema (tool :schema))
  (def required (schema-required schema))
  (def props (or (schema-properties schema) []))
  (def out @"")
  (def description (trimmed (or (tool :description) "")))
  (unless (empty? description) (buffer/push out description "\n\n"))
  (def args (argument-text tool))
  (buffer/push out "(mcp/" symbol (if (empty? args) "" (string " " args)) ")\n")
  (defn listing [label names]
    (unless (empty? names)
      (buffer/push out label ": "
                   (string/join (map |(let [type (jstr schema "properties" $ "type")] (if type (string $ " (" type ")") $)) names) ", ")
                   "\n")))
  (listing "required" (filter |(index-of $ required) props))
  (listing "optional" (filter |(not (index-of $ required)) props))
  (buffer/push out "MCP server " server-name ", tool " (tool :name) ". (mcp/schema " (string/format "%j" server-name) " "
               (string/format "%j" (tool :name)) ") prints the full schema.")
  (string out))

(defn- bind-function [sym f doc] (put (evolve/env) (symbol "mcp/" sym) @{:value f :doc doc}))
(defn- unbind-function [sym] (put (evolve/env) (symbol "mcp/" sym) nil))

(set sync-tool-functions
  (fn [server]
    (def name (server-name server))
    (def taken @{})
    (def symbols @[])
    (def tools @[])
    (each tool (server :tools)
      (def sym (unique-function-name name (tool :name) taken))
      (def tool-name (tool :name))
      (try (do (bind-function sym (fn [& args] (call name tool-name ;args)) (tool-doc name tool sym))
             (array/push symbols sym))
        ([e] (eprint "mcp " name ": cannot define " sym ": " e)))
      (array/push tools (merge tool {:symbol sym})))
    (each old (server :symbols) (unless (index-of old symbols) (unbind-function old)))
    (put server :tools tools)
    (put server :symbols symbols)
    symbols))

(defn undefine-tool-functions [server]
  (each sym (server :symbols) (unbind-function sym))
  (put server :symbols @[])
  true)

# ---------------------------------------------------------------- primer
#
# (help :mcp): a preamble, the live catalog, each server's instructions.
# Four tiers under one budget: every tool with arguments; names per server;
# counts; counts with each server's instructions as a pointer.  The catalog
# says what a server offers, never how it is doing, so the text holds while
# servers come and go.

(def preamble
  ``MCP servers configured by the user are connected through the mcp cell. Every remote tool is a
Janet function named mcp/SERVER/TOOL, called through eval; every function returns a string.

  (mcp/files/read-file :path "/etc/hosts")     a tool: mcp/SERVER/TOOL in kebab-case, keyword arguments
  (mcp/call "files" "read_file" :path "x")    the same call by name; string keys pass verbatim: "per_page" 5
  (mcp/tools)  (mcp/tools "files")             every tool: call form, arguments (required ones starred), description
  (mcp/schema "files" "read_file")            the tool's full JSON input schema
  (mcp/instructions "files")                  the server's own instructions for its tools, whole
  (mcp/status)                                 every server: state, tool count, transport, last error, stderr log
  (mcp/restart "files")                        reconnect one server
  (mcp/login "docs")                           sign in to a server that needs one: an address for the user to open
  (mcp/login "docs" ADDRESS)                   finish it with the address the user's browser landed on
  (mcp/logout "docs")                          forget its sign-in

Rules:
1. Keyword arguments fold to the schema's names (:per-page is per_page, :include-snapshot is
   includeSnapshot). Values: strings and numbers as they are, true and false, nil is absent, :null is
   null, an array or tuple is an array, a struct or table ({:a 1 :b "x"}) is a nested object.
   (help 'mcp/files/read-file) shows a tool's arguments and documentation.
2. Results are text: content blocks joined, images and resources as one-line placeholders, capped near
   7000 characters. Pass :limit N on the call to change the cap.
3. A call blocks until the server answers, up to its timeout (default 30 s); :timeout SECONDS on the
   call changes it. For a tool slower than 10 s pass yield_time_ms on the eval call so the form is
   not backgrounded; if you ever see it running in the background, (eval-await ID) - never re-send the call.
4. ERROR: MCP-TOOL-ERROR is the tool's own refusal: read it, fix the arguments. MCP-OFFLINE means the
   server is down after one reconnect: run (mcp/status), tell the user what it says, do not loop on it.
   One that "needs a sign-in" waits for the user: with their go, (mcp/login NAME) answers the address
   they open; never open it or sign in for them.
   MCP-TIMEOUT keeps the connection; retry once with a larger :timeout only if the tool is known to be slow.
5. Inside a definition you keep (a defn), write (mcp/call "server" "tool" ...) rather than the
   generated name: the generated function exists only while its server is connected.

Catalog:``)

(defn catalog-tier
  "The catalog at TIER: 1 every tool with arguments, 2 names per server, 3 counts."
  [snapshots tier]
  (def out @"")
  (each s snapshots
    (def {:name name :state state :tools ts} s)
    (cond
      (index-of state [:disabled :refused]) (buffer/push out "\n  " name ": " state)
      (empty? ts) (buffer/push out "\n  " name ": no tools listed - (mcp/status) says where it stands")
      (= tier 1) (each tool ts (buffer/push out "\n  " (tool-line name tool)))
      (= tier 2) (buffer/push out "\n  " name ": "
                              (string/join (map |(if-let [sym ($ :symbol)] (string/slice sym (inc (string/find "/" sym))) ($ :name)) ts) " ")
                              " - as (mcp/" (kebab name) "/NAME ...); (mcp/tools " (string/format "%j" name) ") lists the arguments")
      (buffer/push out "\n  " name ": " (plural (length ts) "tool") " - (mcp/tools " (string/format "%j" name) ")")))
  (string out))

(defn- instructions-lines [out text]
  (each line (string/split "\n" text)
    (def line (string/trimr line " \t\r"))
    (if (empty? line) (buffer/push out "\n") (buffer/push out "\n    " line))))

(defn instructions-block
  "Each server's instructions under one heading, or a pointer to each."
  [snapshots whole]
  (def out @"")
  (def given (filter |($ :instructions) snapshots))
  (unless (empty? given)
    (buffer/push out "\n\nServer instructions, each server's own word on using its tools:")
    (each s given
      (def {:name name :instructions text} s)
      (def n (length text))
      (def limit (settings :instructions-limit))
      (cond
        (not whole) (buffer/push out "\n  " name ": " (commas n) " characters - (mcp/instructions " (string/format "%j" name) ")")
        (<= n limit) (do (buffer/push out "\n  " name ":") (instructions-lines out text))
        (do (buffer/push out "\n  " name ":")
          # Cut between two words, so the last one read is whole.
          (def cut (or (last (seq [i :range [0 limit] :when (index-of (text i) [32 9 10])] i)) limit))
          (instructions-lines out (string/slice text 0 cut))
          (buffer/push out "\n    ... (mcp/instructions " (string/format "%j" name) ") reads all " (commas n) " characters")))))
  (string out))

(var primer-text-value nil)

(defn primer-text "What (help :mcp) answers, or nil while no server is configured." [] primer-text-value)

(set refresh-primer
  (fn []
    (if (and registry (not (empty? (registry :servers))) (not (registry :stopping)))
      (let [snapshots (map server-snapshot (registry :servers))]
        (set primer-text-value
             (do
               (var chosen nil)
               (each [tier whole] [[1 true] [2 true] [3 true] [3 false]]
                 (def text (string preamble (catalog-tier snapshots tier) (instructions-block snapshots whole)))
                 (when (and (nil? chosen) (or (not whole) (<= (length text) (settings :primer-budget))))
                   (set chosen text)))
               chosen))
        (organism/set-help-topic :mcp (string "mcp/SERVER/TOOL calls a tool of a configured MCP server: "
                                              (string/join (registry-server-names) ", "))
                                 primer-text))
      (do (set primer-text-value nil)
        (organism/set-help-topic :mcp nil)))))

# -------------------------------------------------------------------- /mcp

(defn server-line
  "SERVER as /mcp's status says it: name, state, tools or why not."
  [server]
  (def {:name name :state state :tool-count n :error err} (server-snapshot server))
  (string name " " (if (= state :disabled) "off" state)
          (if (index-of state [:ready :idle]) (string " " (plural n "tool")) "")
          (if (and (index-of state [:error :refused]) err) (string " (" (one-line err 160) ")") "")))

(defn do-status []
  (def servers (if registry (registry :servers) []))
  (if (empty? servers)
    (util/capitalized no-servers-text)
    (string "MCP: " (string/join (map server-line servers) "; "))))

(defn do-tools [name]
  (def {:state state :tools ts :error err} (server-snapshot (find-server name)))
  (cond
    (index-of state [:ready :idle])
    (one-line (string "MCP: " name " (" (plural (length ts) "tool") ")"
                      (if (empty? ts) "" (string ": " (string/join (map |($ :name) ts) ", "))))
              200)
    (= state :disabled) (string "MCP: " name " is off -- /mcp turns " name " on")
    (string "MCP: " name " is " state (if err (string " (" (one-line err 120) ")") ""))))

(defn switch-server
  "Turn the server NAME on or off -- its `enabled' in config.jsonc -- and
  start this cell again on the file, off the caller's fiber."
  [name on]
  (unless (get-in (config/load) ["mcp" "servers" name]) (mcp-error (string "no server named " name " under mcp.servers")))
  (config/set-in! ["mcp" "servers" name "enabled"] on)
  (config/invalidate)
  (ev/go (fn [] (try (restart-cells "mcp") ([e] (eprint "mcp: restart: " e)))))
  (string name " " (if on "on; it connects now, /mcp follows it" "off")))

(defn- test-text [name outcome]
  (if (outcome :ok)
    (string "MCP: " name " works" (if (outcome :reused) " (its live connection)" "")
            (if (outcome :connect-ms) (string ", connected in " (outcome :connect-ms) " ms") "")
            (if (outcome :list-ms) (string ", listed in " (outcome :list-ms) " ms") "")
            ": " (plural (length (outcome :tools)) "tool")
            (if (empty? (outcome :tools)) "" (string " (" (string/join (map |($ :name) (outcome :tools)) ", ") ")")))
    (string "MCP: " name " failed: " (one-line (outcome :error) 600)
            (if (outcome :said) (string "\n" (outcome :said)) ""))))

(defn slash
  "The answer to one /mcp invocation.  A word it does not take, or a verb
  without a server it has, is raised: the shell keeps the line to fix."
  [args session-id]
  (def [tokens unclosed] (verbs/typed-words args))
  (when unclosed (error unclosed))
  (def head (string/ascii-lower (or (first tokens) "")))
  (def rest (string/join (if (empty? tokens) [] (slice tokens 1)) " "))
  (def servers (registry-server-names))
  # The server a verb names: login's address follows it.
  (def server (if (= head "login") (get tokens 1 "") rest))
  (defn servers-text [] (string "the " (if (one? (length servers)) "only server is " "servers are ") (string/join (map verbs/curly servers) ", ")))
  (cond
    (index-of head ["" "status"]) (do-status)
    (index-of head (registry-server-names)) (server-line (find-server head))
    (not (index-of head ["on" "off" "restart" "tools" "login" "logout" "test"]))
    (error (verbs/no-choice-text "mcp" (first tokens) ["status" "on SERVER" "off SERVER" "restart SERVER" "tools SERVER"
                                                       "login SERVER" "logout SERVER" "test SERVER"]))
    # The cell runs with none too: it is the config that wants one.
    (empty? servers) (error no-servers-text)
    (empty? server) (error (verbs/missing-word-text head "a server's name" (string "/mcp " head " SERVER; " (servers-text))))
    (not (index-of server servers))
    (let [[one some] (verbs/resolve-choice server servers) near (if one [one] some)]
      (error (verbs/no-such-text "server" server (if near (util/capitalized (servers-text)) (servers-text)) :command "mcp" :near near)))
    (try
      (case head
        "restart" (do (restart rest) (string "MCP: restarting " rest "; /mcp follows it"))
        "login" (string "MCP: " (login (get tokens 1) (get tokens 2)))
        "logout" (string "MCP: " (logout (get tokens 1)))
        "tools" (do-tools rest)
        "test" (test-text rest (test-server (find-server rest)))
        (string "MCP: " (switch-server rest (= head "on"))))
      ([e]
        (def text (string e))
        (string "MCP: " (if-let [i (string/find ": " text)] (if (string/has-prefix? "MCP-" text) (string/slice text (+ i 2)) text) text))))))

# --------------------------------------------------------------- the page
#
# The web page's Control pane and the TUI's MCP panel read and move the
# servers through /api/mcp, served while the cell runs whether or not a
# server is set: the page adds the first one here. Add and remove write the
# member under mcp.servers and start this cell again, which is how a changed
# section takes effect; restart is one server's own reconnect; test is
# test-server on a configured one and probe on the entry an Add form holds,
# before it is saved. The catalog is catalog.json beside this file.

(def cell-directory "This cell's folder." (get (dyn :nc/cell) :dir))

(defn tool-about
  "What a tool does as the page's ledger shows it: the first paragraph of its
  DESCRIPTION on one line, at most 240 characters."
  [description]
  (def text (or description ""))
  (def gap (string/find "\n\n" text))
  (def line (string/join (words (if gap (string/slice text 0 gap) text)) " "))
  (if (> (length line) 240) (string (string/slice line 0 239) "…") line))

(defn server-json
  "A server's SNAPSHOT as the page lists it: its state, its tools with what
  each does, how it is reached (a header count, never a value), how long its
  last connect took, its last error and its log."
  [snapshot]
  (def out @{"name" (snapshot :name) "state" (string (snapshot :state))
             "tools" (snapshot :tool-count)
             "tool_names" (map |($ :name) (snapshot :tools))
             "tool_list" (map |@{"name" ($ :name) "about" (tool-about ($ :description))} (snapshot :tools))
             "transport" (snapshot :transport)})
  (when-let [t (snapshot :timing)] (put out "connect_ms" (get t 0)) (put out "list_ms" (get t 1)))
  (when-let [e (snapshot :error)] (put out "error" (one-line e 400)))
  (when-let [l (snapshot :log-path)] (put out "log" l))
  (when-let [u (snapshot :sign-in)] (put out "sign_in" u))
  out)

(defn test-json
  "A test's OUTCOME for the server NAME as the page shows it."
  [name outcome]
  (def out @{"name" name "ok" (truthy? (outcome :ok))})
  (when (outcome :reused) (put out "reused" true))
  (when (outcome :connect-ms) (put out "connect_ms" (outcome :connect-ms)))
  (when (outcome :list-ms) (put out "list_ms" (outcome :list-ms)))
  (when-let [info (outcome :server-info)]
    (def text (string/join (filter string? [(get info "name") (get info "version")]) " "))
    (unless (empty? text) (put out "server" text)))
  (when (outcome :ok)
    (put out "tools" (map |@{"name" ($ :name) "description" ($ :description)} (outcome :tools))))
  (when-let [e (outcome :error)] (put out "error" (one-line e 600)))
  (when-let [said (outcome :said)] (put out "said" said))
  out)

(defn log-tail
  "The last LINES lines of the log at PATH, read from at most its last BYTES:
  a line cut by that start is left out. nil when there is no file."
  [path &opt lines bytes]
  (def lines (or lines 60))
  (def bytes (or bytes 16384))
  (when (and path (util/file? path))
    (with [f (file/open path :rb)]
      (def size (file-size path))
      (def start (max 0 (- size bytes)))
      (file/seek f :set start)
      (def text (string/trimr (string (or (file/read f :all) "")) "\r\n"))
      (def all (string/split "\n" text))
      (def whole (if (and (pos? start) (> (length all) 1)) (array/slice all 1) all))
      (string/join (array/slice whole (max 0 (- (length whole) lines))) "\n"))))

(defn tail-json
  "The end of the stderr log of the running server NAME, for the page's Log."
  [name]
  (def path ((server-snapshot (find-server name)) :log-path))
  (def out @{"name" name "text" (or (log-tail path) "")})
  (when path (put out "path" path))
  out)

(defn configured-server "The mcp.servers entry NAME as config.jsonc says it now, or nil." [name]
  (config/invalidate)
  (get-in (config/load) ["mcp" "servers" name]))

(defn- restart-folder [] (restart-cells "mcp"))

(defn- live-registry
  "The registry of the cell's current load: a restart loads the cell again,
  so a route that restarted it reads the new load's."
  []
  (def entry (get (or (get-in cells/state [:cells "mcp" :env]) @{}) 'registry))
  (cond (nil? entry) registry
        (entry :ref) ((entry :ref) 0)
        (entry :value)))

(defn request-entry
  "The mcp.servers entry a page REQUEST describes: its `url', with the
  `headers' it sends; else its `command', with its `args' and `env'."
  [request]
  (defn member [key pred] (let [v (get request key)] (when (pred v) v)))
  (if (member "url" string?)
    (let [e @{"url" (request "url")}]
      (when-let [h (member "headers" dictionary?)] (put e "headers" h))
      e)
    (let [e @{"command" (member "command" string?)}]
      (when-let [a (member "args" indexed?)] (unless (empty? a) (put e "args" a)))
      (when-let [v (member "env" dictionary?)] (put e "env" v))
      e)))

(defn checked-spec
  "ENTRY for the server NAME, validated as start-cell will read it: its spec,
  or the refusal."
  [name entry]
  (def spec (parse-server-entry name entry))
  (when (spec :refusal) (mcp-error (spec :refusal)))
  spec)

(defn add-server
  "Write ENTRY under mcp.servers as the server NAME, validated as start-cell
  will read it, then start this cell again. => what came of it."
  [name entry]
  (checked-spec name entry)
  (when (configured-server name) (mcp-error (string "a server named " name " is set already; remove it first")))
  (config/set-in! ["mcp" "servers" name] entry)
  (config/invalidate)
  (restart-folder)
  (string name " added" (if (live-registry) "; it connects now" ", but the mcp section says enabled: false, so no server starts")))

(defn remove-server
  "Take the server NAME out of mcp.servers and start this cell again."
  [name]
  (unless (configured-server name) (mcp-error (string "no server named " name " under mcp.servers")))
  (config/set-in! ["mcp" "servers" name] nil)
  (config/invalidate)
  (restart-folder)
  (string name " removed"))

(defn- route-text [e]
  (def text (if (dictionary? e) (or (e :detail) (string/format "%q" e)) (string e)))
  (if-let [i (and (string/has-prefix? "MCP-" text) (string/find ": " text))] (string/slice text (+ i 2)) text))

(defn servers-route
  "/api/mcp: GET answers {enabled, servers}. POST takes {op: add, name,
  command, args?, env?} or {op: add, name, url, headers?}, {op: remove, name},
  {op: restart, name}, each answering {text, enabled, servers}; {op: test,
  name} tests the configured server, {op: test, name, command|url ...} the
  unsaved entry, answering {test, ...}; {op: log, name} answers {tail, ...};
  {op: login, name, address?} and {op: logout, name} answer {text, ...}."
  [req]
  (def request (if (= "POST" (req :method)) (or (req :data) @{}) @{}))
  (def op (let [v (get request "op")] (when (string? v) v)))
  (def name (let [v (get request "name")] (when (string? v) v)))
  (def unsaved (or (string? (get request "command")) (string? (get request "url"))))
  (def out @{})
  (try
    (cond
      (nil? op) nil
      (= op "test") (put out "test" (test-json name (if unsaved (probe (checked-spec name (request-entry request)))
                                                       (test-server (find-server name)))))
      (= op "log") (put out "tail" (tail-json name))
      (= op "add") (put out "text" (add-server name (request-entry request)))
      (= op "remove") (put out "text" (remove-server name))
      (= op "restart") (put out "text" (restart name))
      (= op "login") (put out "text" (login name (let [a (get request "address")] (when (string? a) a))))
      (= op "logout") (put out "text" (logout name))
      (mcp-error (string "no op " (string/format "%j" op) "; add, remove, restart, test, log, login or logout")))
    ([e] (error (route-text e))))
  (def section (get (config/load) "mcp"))
  (put out "enabled" (or (not (dictionary? section)) (cfg-boolean section "enabled" true)))
  (put out "servers" (if-let [r (live-registry)] (map |(server-json (server-snapshot $)) (r :servers)) @[]))
  out)

(defn catalog
  "The servers catalog.json lists, each marked `added' when a server of its
  name is set under mcp.servers."
  []
  (def servers (get (json/decode (slurp (util/path-join cell-directory "catalog.json"))) "servers"))
  (def configured (get-in (config/load) ["mcp" "servers"]))
  (each entry servers
    (put entry "added" (truthy? (and (dictionary? configured) (has-key? configured (entry "name"))))))
  servers)

(defn catalog-route "/api/mcp/catalog: GET answers {servers}, the catalog." [req]
  @{"servers" (catalog)})

# ----------------------------------------------------------------- entry

(defn stop-cell
  "Close every server at once, unbind the generated functions, take the
  manual down. Idempotent."
  []
  (def r registry)
  # A sign-in waiting on its browser closes its listener.
  (cancel-all-sign-ins)
  (when r
    (set registry nil)
    (put r :stopping true)
    (def done (ev/chan (max 1 (length (r :servers)))))
    (each server (r :servers)
      (ev/go (fn []
               (def saved (settings :close-grace-seconds))
               (put settings :close-grace-seconds 0.25)
               (defer (put settings :close-grace-seconds saved)
                 (if (acquire server (settings :stop-lock-seconds))
                   (defer (release server) (close-client server))
                   (do (eprint "mcp " (server-name server) ": busy at stop; closing its connection from outside")
                     (close-client server))))
               (ev/give done true))))
    (repeat (length (r :servers)) (ev/take done))
    (each server (r :servers)
      (unless (index-of (server :state) [:disabled :refused]) (set-state server :stopped))
      (undefine-tool-functions server)))
  (refresh-primer)
  true)

(defn start-cell
  "Connect every server the `mcp' section names; the stop thunk takes it all
  down. No servers, or enabled: false, connects nothing."
  [section]
  (stop-cell)
  (when (and (dictionary? section) (cfg-boolean section "enabled" true))
    (def r (make-registry-from-section section))
    (unless (empty? (r :servers))
      (set registry r)
      # A kept catalog stands its server idle until a call needs it; any
      # other connects now, on a fiber of its own.
      (each server (r :servers)
        (unless (publish-idle server) (spawn-connect server)))
      (refresh-primer)))
  stop-cell)

(define-cell mcp
  :section ["mcp"]
  :start start-cell
  :route ["/api/mcp" servers-route]
  :route ["GET" "/api/mcp/catalog" catalog-route]
  :command ["mcp" slash "MCP servers: each one's state, turning it on or off, restarting it, its tools, its sign-in"]
  :expose ['mcp/call call "(mcp/call SERVER TOOL :key value ...): call one tool of an MCP server; the result as text."]
  :expose ['mcp/tools tools "(mcp/tools [SERVER]): every tool, its call form and arguments."]
  :expose ['mcp/schema schema "(mcp/schema SERVER TOOL): the tool's input schema."]
  :expose ['mcp/instructions instructions "(mcp/instructions [SERVER]): what each server said about using it."]
  :expose ['mcp/status status "(mcp/status): each server's state, tools, transport, last error, stderr log."]
  :expose ['mcp/restart restart "(mcp/restart SERVER): reconnect one server."]
  :expose ['mcp/login login "(mcp/login SERVER [ADDRESS]): sign in to a server that needs one."]
  :expose ['mcp/logout logout "(mcp/logout SERVER): forget a server's sign-in."]
  :expose ['mcp/test (fn [name] (test-text name (test-server (find-server name)))) "(mcp/test SERVER): connect and list, and say how long it took."])
