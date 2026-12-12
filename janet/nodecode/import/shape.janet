# shape.janet -- the artifact shapes every agent home is made of.
#
# SPDX-License-Identifier: MIT
#
# The readers here are per SHAPE, not per world: the ecosystem standardized
# on a small set of artifacts and every home is some arrangement of them --
#
#   credential entry   a key beside a provider or an endpoint, or a
#                      NAME_API_KEY in an environment file
#   OAuth grant        a refresh or id token, or `mode: oauth' -- named,
#                      never carried: it is the other harness's client's
#   MCP server map     command/args/env or url/headers under any wrapper
#   model pick         a model id, with or without its provider
#   cron job           a schedule beside a prompt
#   channel bot        a platform token beside an allowlist
#
# One classifier walks a decoded tree, whatever format it came from -- JSON,
# YAML (yaml.janet), TOML (toml.janet) -- recursively with a trail, because
# the interesting members are rarely at the top.  A map is an MCP map only
# when every member is a server by structure.
#
# A fact is a table {:kind :id :source :world :value}: :kind one of
# :provider :oauth :model :mcp :skill :instructions :memory :hot :cron
# :channel :sessions :tally; :value the table the plan works from, the only
# place a secret ever sits.  Members are visited in key order: a decoded
# table keeps no order of its own, and a plan must not change between runs.

(import ../util)
(import ./text)
(import ./catalog)
(import ./worlds)

(defn make-fact
  "One thing a home holds, as a shape reader found it."
  [kind id world source value]
  @{:kind kind :id id :world world :source source :value value})

(defn present? [v] (and (not (nil? v)) (not= v :null)))

# --- member lookup, however the home spells it ------------------------------

(defn normalize-key
  "KEY lowercased with every character but letters and digits dropped."
  [key]
  (when (bytes? key)
    (def out @"")
    (each c key (when (text/alnum? c) (buffer/push-byte out c)))
    (string/ascii-lower out)))

(defn sorted-keys [t] (sort (filter bytes? (keys t))))

(defn object-index
  "OBJECT's members under their normalized keys: NORMALIZED -> [KEY VALUE];
  the first spelling (in key order) wins."
  [object]
  (def index @{})
  (when (dictionary? object)
    (each k (sorted-keys object)
      (def n (normalize-key k))
      (when (and n (nil? (index n))) (put index n [k (object k)]))))
  index)

(defn member-of
  "The first of NAMES present in INDEX: [VALUE KEY], or nil."
  [index & names]
  (var found nil)
  (each name names
    (when-let [pair (index (normalize-key name))]
      (set found [(pair 1) (pair 0)])
      (break)))
  found)

(defn member [index & names] (when-let [m (member-of index ;names)] (m 0)))

(defn trim-text [v]
  (when (string? v) (let [t (string/trim v " ")] (unless (empty? t) t))))

(defn text-of
  "The first of NAMES whose value is a non-empty string."
  [index & names]
  (var found nil)
  (each name names
    (when-let [pair (index (normalize-key name)) t (trim-text (pair 1))]
      (set found t)
      (break)))
  found)

(defn texts-of
  "Each of ITEMS that is a string, or an object holding one of NAMES: those texts."
  [items & names]
  (seq [item :in items
        :let [t (cond (string? item) item
                      (dictionary? item) (text-of (object-index item) ;names))]
        :when t]
    t))

(defn boolean-of
  "NAME as a boolean: absent or null is DEFAULT, false is false."
  [index name dflt]
  (def m (member-of index name))
  (if (or (nil? m) (= :null (m 0))) dflt (truthy? (m 0))))

(defn url? [s] (and (string? s) (truthy? (peg/match ~(* "http" (? "s") "://") s))))

(defn number-text [n]
  (if (= n (math/floor n)) (string/format "%d" n) (string n)))

(defn string-members
  "VALUE as an array of strings: an array of them (numbers written out), one
  string, or none."
  [value]
  (seq [item :in (if (indexed? value) value [value])
        :when (or (string? item) (number? item))]
    (if (number? item) (number-text item) item)))

# --- shape: the OAuth grant -------------------------------------------------

(defn secret-looking?
  "Whether TEXT is shaped like a credential: long enough to be one, one run
  of non-blank characters, and not a URL or a path."
  [s]
  (and (string? s) (>= (length s) 16) (not (url? s))
       (not (peg/find '(set " \t\n\r") s))
       (not (string/has-prefix? "/" s)) (not (string/has-prefix? "~/" s))))

(def secret-words
  ["token" "key" "secret" "password" "passwd" "authorization" "bearer" "cookie" "credential"])

(defn secret-member?
  "Whether the member NAME holding VALUE is a secret: named like one, or
  valued like a credential with a letter and a digit in it."
  [name value]
  (and (trim-text value)
       (or (truthy? (some |(string/find $ (string/ascii-lower name)) secret-words))
           (and (secret-looking? value) (truthy? (some text/alpha? value)) (truthy? (some text/digit? value))))))

# --- shape: the credential entry --------------------------------------------

(def key-names ["key" "apiKey" "token" "authToken" "secretKey" "accessKey"])
(def key-env-names ["envKey" "keyEnv" "apiKeyEnv" "apiKeyEnvVar"])

(def container-keys
  ["providers" "provider" "apikeys" "apikey" "keys" "auth" "credentials" "credentialpool"
   "custom" "customproviders" "profiles" "accounts" "models" "config" "settings"
   "modelproviders" "llm" "llms" "agents" "agent" "env" "environment" "default"
   "options" "rows" "data" "items" "entries" "cache" "cached" "utilization"])

(defn text-of-base [index]
  (def b (text-of index "baseUrl" "api" "apiBase" "endpoint" "url" "host"))
  (when (url? b) b))

(defn entry-provider-id
  "Which provider a credential entry is for: what it says itself, then the
  nearest key on its trail, then the name it carries, then the endpoint."
  [index trail]
  (or (catalog/provider-id-text (or (text-of index "provider" "providerId") ""))
      (do (var found nil)
        (each key (reverse trail)
          (def normal (normalize-key key))
          (when (and (not (index-of normal container-keys))
                     (not (all text/digit? normal)))
            (def cut (or (find-index |(index-of $ (string/bytes ":/ ")) key) (length key)))
            (when-let [id (catalog/provider-id-text (string/slice key 0 cut))]
              (set found id) (break))))
        found)
      (catalog/provider-id-text (or (text-of index "name" "id") ""))
      (catalog/provider-for-base (text-of-base index))))

(def credential-containers
  ["providers" "provider" "auth" "authprofiles" "credentials" "credentialpool"
   "apikeys" "keys" "secrets" "accounts" "customproviders" "modelproviders"
   "endpoints" "profiles" "llm" "llms" "services" "models" "modelsstore"])

(def- host-peg
  (peg/compile ~(* (+ "http" "HTTP" "Http") (? (set "sS")) "://" (? (* (any (if-not (set "/@") 1)) "@"))
                   (<- (some (if-not (set "/:?#") 1))) (? (* ":" (<- (some :d)))))))

(defn endpoint-host
  "URL's host lowercased and its port: [HOST PORT], or nil."
  [url]
  (when (string? url)
    (when-let [m (peg/match host-peg url)]
      [(string/ascii-lower (m 0)) (get m 1)])))

(defn- dotted-number? [host] (all |(or (text/digit? $) (= $ 46)) host))

(defn endpoint-id
  "A provider id of its own for the endpoint BASE, one a built-in never has:
  the catalog's row when BASE is that provider's api, else the host's words
  (`dashscope.aliyuncs.com' is `dashscope-aliyuncs', `127.0.0.1:11434' is
  `127-0-0-1-11434'), with WORLD after them when a built-in goes by that."
  [base world]
  (or (catalog/provider-for-base base)
      (let [[host port] (or (endpoint-host base) [nil nil])
            labels (string/split "." (or host ""))
            named (and host (not (dotted-number? host)) (not= host "localhost"))
            words (if named
                    (let [kept (filter |(not (index-of $ ["api" "www"])) (slice labels 0 -2))]
                      (if (empty? kept) labels kept))
                    (if port [;labels port] labels))
            id (or (catalog/provider-id-text (string/join words "-"))
                   (catalog/provider-id-text world))]
        (if (or (catalog/entry id) (catalog/builtin id))
          (string id "-" (catalog/provider-id-text world))
          id))))

(defn- trail-text [trail]
  (string/join (map |(if (catalog/key-shaped? $) "(its key)" $) trail) "."))

(defn source-with [source trail &opt shown]
  (if (empty? trail) source (string source " " (or shown (string/join trail ".")))))

(defn provider-fact
  "The :provider fact a credential entry yields, or nil when no id resolves."
  [index trail source world]
  (def claimed (entry-provider-id index trail))
  (def base (text-of-base index))
  (def id (cond (catalog/key-shaped? claimed) (and base (endpoint-id base world))
                (and claimed base
                     (when-let [own (catalog/builtin-endpoint claimed)]
                       (not= (get (endpoint-host base) 0) (get (endpoint-host own) 0))))
                (endpoint-id base world)
                claimed))
  (def key (text-of index ;key-names))
  (def key-env (text-of index ;key-env-names))
  (def wire (string/ascii-lower (or (text-of index "sdk" "wireApi" "apiMode" "npm" "protocol" "format" "type") "")))
  (def sdk (or (and (index-of wire ["openai-completions" "openai-responses" "anthropic" "google"]) wire)
               (catalog/npm-lane wire)
               (do (var hit nil)
                 (each [name & words] [["anthropic" "anthropic"]
                                       ["openai-responses" "responses"]
                                       ["google" "gemini" "google" "vertex"]
                                       ["openai-completions" "openai" "chat" "completions" "compatible"]]
                   (when (some |(string/find $ wire) words) (set hit name) (break)))
                 hit)
               (catalog/sdk id)
               (when-let [normal (catalog/normalize-base base)]
                 (if (or (string/has-suffix? "/anthropic" normal) (string/has-suffix? "/messages" normal))
                   "anthropic" "openai-completions"))))
  (def models (let [v (member index "models")]
                (cond (dictionary? v) (sort (filter string? (keys v)))
                      (indexed? v) (texts-of v "id" "name" "model"))))
  (when id
    (make-fact :provider id world (source-with source trail (trail-text trail))
               @{:id id :sdk sdk :base base :key key :key-env key-env :models models
                 :claimed (when (not= id claimed) claimed)})))

# --- shape: an environment file, or a map keyed by variable name -------------

(def platforms
  "The platforms upstream runs a bot on: [PLATFORM TOKEN-ENV TOKEN-FIELD CHATS-KEY]."
  [["telegram" "TELEGRAM_BOT_TOKEN" "token_file" "allowed_chats"]
   ["discord" "DISCORD_BOT_TOKEN" "bot_token_file" "allowed_channels"]])

(defn- env-name? [key] (all |(or (text/upper? $) (text/digit? $) (= $ 95)) key))

(defn env-map-facts
  "A :provider fact for every member of the node whose key is an
  environment variable name holding a provider key."
  [index source world]
  (seq [n :in (sort (keys index))
        :let [[key value] (index n)
              id (and (env-name? key)
                      (or (some |(string/has-suffix? $ key) ["_API_KEY" "_KEY" "_TOKEN" "_SECRET"])
                          (catalog/provider-for-env key))
                      (trim-text value)
                      (not (string/has-suffix? "_BOT_TOKEN" key))
                      (or (catalog/provider-for-env key)
                          (do (var b key)
                            (each suffix ["_API_KEY" "_APIKEY" "_KEY" "_TOKEN" "_SECRET" "_AUTH_TOKEN"]
                              (when (string/has-suffix? suffix b)
                                (set b (string/slice b 0 (- (length b) (length suffix))))))
                            (catalog/provider-id-text (string/replace-all "_" "-" b)))))]
        :when id]
    (make-fact :provider id world (string source " " key)
               @{:id id :sdk (catalog/sdk id) :key (string/trim value " ") :env key})))

# --- shape: the MCP server map ----------------------------------------------

(defn command-words
  "A server's command as [PROGRAM & ARGUMENTS]: a string is the program, a
  list the program and its arguments."
  [value]
  (cond (trim-text value) @[(trim-text value)]
        (indexed? value) (let [w (string-members value)] (unless (empty? w) w))))

(def- server-members
  ["command" "args" "env" "url" "headers" "type" "transport" "enabled" "disabled" "timeout" "timeoutms"
   "startuptimeoutsec" "tooltimeoutsec" "cwd" "description" "name" "alwaysallow" "autoapprove" "trust"
   "icon" "note" "tools" "envfile" "startuptimeoutms" "roots" "oauth" "headersenv" "workingdirectory"
   "environment" "scope" "disabledtools" "instructions"])

(defn mcp-map?
  "Whether OBJECT is a map of MCP servers: every member a server, and either
  more than one of them or a key that names the map."
  [object trail]
  (and (dictionary? object)
       (not (empty? object))
       (all (fn [entry]
              (and (dictionary? entry) (not (empty? entry))
                   (all |(index-of (normalize-key $) server-members) (keys entry))
                   (let [index (object-index entry)]
                     (or (command-words (member index "command")) (url? (text-of index "url"))))))
            (values object))
       (or (> (length object) 1)
           (truthy? (index-of (normalize-key (or (last trail) ""))
                              ["mcpservers" "mcp" "servers" "mcpserver" "contextservers" "mcpservermap"])))))

(defn string-keyed-members
  "TABLE's string and number members, as an object; nil when there are none."
  [t]
  (when (dictionary? t)
    (def kept @{})
    (eachp [k v] t
      (when (and (bytes? k) (or (string? v) (number? v)))
        (put kept (string k) (if (number? v) (number-text v) v))))
    (unless (empty? kept) kept)))

(defn mcp-facts [object trail source world]
  (seq [name :in (sorted-keys object)
        :let [entry (object name)
              index (object-index entry)
              command (command-words (member index "command"))
              args [;(if command (slice command 1) []) ;(string-members (member index "args"))]
              url (text-of index "url")
              ms (member index "timeoutMs")
              s (member index "timeout")
              timeout-ms (if (number? ms) ms (when (number? s) (* 1000 s)))
              server @{}]]
    (when command (put server "command" (command 0)))
    (unless (empty? args) (put server "args" (array ;args)))
    (when-let [env (string-keyed-members (member index "env" "environment"))] (put server "env" env))
    (when (url? url) (put server "url" url))
    (when-let [h (string-keyed-members (member index "headers"))] (put server "headers" h))
    (when timeout-ms (put server "timeout_ms" (math/round timeout-ms)))
    (when (or (not (boolean-of index "enabled" true)) (boolean-of index "disabled" false))
      (put server "enabled" false))
    (make-fact :mcp name world (source-with source trail)
               @{:name name :object server
                 :notes (when (text-of index "cwd" "workingDirectory")
                          @["cwd dropped: the mcp folder runs a server from the organism's own directory"])})))

# --- shape: the model pick --------------------------------------------------

(def model-provider-names ["provider" "modelProvider" "providerId"])

(defn model-fact
  "The :model fact a node yields, or nil. :depth rides the value: a pick at
  the root of a config outranks one inside an agent's own section."
  [index trail source world]
  (def top (text-of index "model" "defaultModel" "modelId" "selectedModel"))
  (def nested (member index "model"))
  (def sub (when (and (nil? top) (dictionary? nested)) (object-index nested)))
  (def model (if sub (text-of sub "default" "id" "name") top))
  (when model
    (def provider (or (and sub (text-of sub ;model-provider-names))
                      (text-of index ;model-provider-names)))
    (def at (find-index |(index-of $ [47 58]) model))
    (def rest (when at (string/slice model (inc at))))
    (def id (or (and provider (catalog/provider-id-text provider))
                (and at (catalog/provider-id-text (string/slice model 0 at)))))
    (def name (cond (and at (empty? rest)) model
                    (and provider at (not= (catalog/provider-id-text (string/slice model 0 at)) id)) model
                    (or rest model)))
    (make-fact :model name world (source-with source trail)
               @{:model name :provider id :depth (if sub (inc (length trail)) (length trail))})))

# --- shape: the cron job ----------------------------------------------------

(defn cron-job-fact
  "The :cron fact a job object yields, or nil: a schedule beside something to run."
  [index source world]
  (defn every-minutes [m]
    (when (and (number? m) (> m 0)) (string "every " (max 1 (math/round m)) "m")))
  (def schedule
    (let [sched (member index "schedule")]
      (cond
        (text-of index "schedule") (text-of index "schedule")
        (dictionary? sched)
        (let [sub (object-index sched)
              kind (text-of sub "kind" "type")
              expr (text-of sub "expr" "expression" "cron")]
          (or (and expr (or (nil? kind) (= "cron" (string/ascii-lower kind))) expr)
              (every-minutes (member sub "minutes" "everyMinutes"))
              (text-of sub "runAt" "at")
              expr))
        (or (text-of index "cron" "cronExpression" "expr")
            (every-minutes (member index "intervalMinutes"))))))
  (def the-prompt (text-of index "prompt" "message" "task" "instruction" "text"))
  (def runs (or the-prompt (text-of index "script" "skill" "command" "workflow")))
  (when (and schedule runs)
    (def name (or (text-of index "name" "id" "title") "job"))
    (make-fact :cron name world source
               @{:name name :schedule schedule :prompt the-prompt :model (text-of index "model")
                 :enabled (and (boolean-of index "enabled" true) (not (boolean-of index "paused" false)))})))

# --- shape: the channel bot -------------------------------------------------

(def- id-prefix (peg/compile ~(* (some (range "az" "AZ")) ":" (? "-") (some :d) -1)))

(defn allowlist-ids
  "VALUE, an allowlist as a home writes it, as the ids in it: a `tg:' or
  `discord:' before an id dropped, and what names nobody -- `*', or an
  `accessGroup:' name -- left out."
  [value]
  (seq [t :in (string-members value)
        :let [t (string/trim t " \t@")
              id (if (peg/match id-prefix t) (string/slice t (inc (string/find ":" t))) t)]
        :when (not (or (= id "") (= id "*") (string/find ":" id)))]
    id))

(defn split-ids [s]
  (when (string? s) (allowlist-ids (filter |(not (empty? $)) (string/split "," (string/replace-all " " "," s))))))

(defn chat-id-of [s]
  (when (string? s) (string/trim (string/slice s 0 (or (string/find ":" s) (length s))) " ")))

(defn token-file-text
  "The bot token in the file PATH names, read as its harness reads it -- `~/'
  and a relative path against that harness's home, a plain file of at most
  4096 bytes, never a link -- or nil; and the file as a report names it."
  [path]
  (def home (string (string/trimr (worlds/agent-home) "/") "/"))
  (def path (string/trim path " "))
  (def file (if (util/absolute? path) path
              (worlds/agent-home-path (if (string/has-prefix? "~/" path) (string/slice path 2) path))))
  (def text (when (and (= :file (os/lstat file :mode)) (<= (os/lstat file :size) 4096)) (util/slurp-or file)))
  [(when text (text/trimmed text) (unless (empty? (text/trimmed text)) (text/trimmed text)))
   (if (string/has-prefix? home file) (string "~/" (string/slice file (length home))) file)])

(defn channel-facts
  "The :channel facts a node yields: one per platform it names, near the
  root of a document only."
  [index trail source world]
  (when (<= (length trail) 2)
    (seq [[name token-env token-field chats-key] :in platforms
          :let [upper (string/ascii-upper name)
                section (object-index (member index name))
                token-file (text-of section "tokenFile")
                [file-token file-shown] (if token-file (token-file-text token-file) [nil nil])
                token (if token-file file-token
                        (or (text-of section "token" "botToken") (text-of index token-env)))
                dms-off (= "disabled" (string/ascii-lower (or (text-of section "dmPolicy") "")))
                users (text/distinct-list
                        [;(allowlist-ids (member section "allowedUsers"))
                         ;(if dms-off [] (allowlist-ids (member section "allowFrom")))
                         ;(or (split-ids (text-of index (string upper "_ALLOWED_USERS"))) [])])
                left [;(if (empty? (allowlist-ids (member section "groupAllowFrom"))) []
                         ["groupAllowFrom left out: it names who may talk in groups, and no group is imported"])
                      ;(if (and dms-off (not (empty? (allowlist-ids (member section "allowFrom")))))
                         ["allowFrom left out: direct messages are off there (dmPolicy disabled), and no group is imported"] [])]
                homes (filter truthy? [(chat-id-of (text-of section "homeChannel"))
                                       (chat-id-of (text-of index (string upper "_HOME_CHANNEL")))])
                chats (text/keep-last-distinct
                        [;(filter |(not= $ "*") (string-members (member section "allowedChats" "allowedChannels")))
                         ;homes
                         ;(or (split-ids (text-of index (string upper "_GROUP_ALLOWED_CHATS"))) [])])
                mention (member-of section "requireMention")
                reactions (member-of section "reactions")]
          :when (or token token-file (not (empty? users)) (not (empty? chats)) mention reactions)]
      (make-fact :channel name world source
                 @{:platform name :token token :token-file file-shown
                   :users users :chats chats :left left
                   :disabled (not (boolean-of section "enabled" true))
                   :token-field token-field :chats-key chats-key :token-env token-env
                   :require-mention (when mention (mention 0)) :reactions (when reactions (reactions 0))}))))

# --- the classifier ---------------------------------------------------------

(defn- file-base-name [source]
  (def b (util/basename (or source "")))
  (def dot (last (string/find-all "." b)))
  (if (and dot (> dot 0)) (string/slice b 0 dot) b))

(defn classify-tree
  "Every fact ROOT -- a decoded JSON, YAML or TOML tree -- holds."
  [root source world]
  # A node read whole is claimed, so its members are not read again as
  # something else; a credential entry is never claimed.
  (def facts @[])
  (var budget 4000)
  (defn visit [object index trail]
    (cond
      (mcp-map? object trail)
      (do (array/concat facts (mcp-facts object trail source world)) true)
      # an OAuth grant, named, never carried
      (or (some |(secret-looking? (text-of index $)) ["refresh" "refreshToken" "idToken" "oauth" "oauthToken"])
          (= "oauth" (string/ascii-lower (or (text-of index "type" "mode" "authType" "method") "")))
          (and (text-of index "accessToken")
               (some |(member-of index $) ["expires" "expires_at" "expiry" "expiresAt"])))
      (let [id (or (entry-provider-id index trail)
                   (unless (empty? trail) (string/join trail "."))
                   source)]
        (array/push facts (make-fact :oauth id world (source-with source trail) @{:id id}))
        true)
      (do
        (when (and (or (secret-looking? (text-of index ;key-names)) (text-of index ;key-env-names))
                   (or (some |(index-of (normalize-key $) credential-containers) trail)
                       (index-of (normalize-key (file-base-name source))
                                 ["auth" "credentials" "authprofiles" "keys" "secrets" "apikeys" "env"])
                       (text-of-base index)))
          (when-let [f (provider-fact index trail source world)] (array/push facts f)))
        (array/concat facts (env-map-facts index source world))
        (each f [(model-fact index trail source world) (cron-job-fact index source world)]
          (when f (array/push facts f)))
        (array/concat facts (or (channel-facts index trail source world) @[]))
        false)))
  (defn descend [node trail depth]
    (cond
      (or (<= budget 0) (> depth 6)) nil
      (dictionary? node)
      (do (-- budget)
        (unless (visit node (object-index node) trail)
          (each k (sorted-keys node) (descend (node k) [;trail k] (inc depth)))))
      (indexed? node)
      (each item node (descend item trail (inc depth)))))
  (descend root [] 0)
  facts)
