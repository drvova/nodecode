# provider.janet -- model providers: targets, credentials, the four wire
# dialects, streaming, the retry ladder and fallback.
#
# SPDX-License-Identifier: MIT
#
# Canonical messages (string keys throughout, as the log keeps them):
#   {"role" "user"      "content" [{"type" "text" "text" ...} {"type" "image" "media_type" ... "data" ...}]}
#   {"role" "assistant" "content" [{"type" "text" ...} {"type" "thinking" "text" ... "signature" ...}
#                                  {"type" "tool_call" "id" ... "name" ... "input" {...}}
#                                  {"type" "opaque" "dialect" ... "item" {...}}]}
#   {"role" "tool"      "content" [{"type" "tool_result" "id" ... "name" ... "text" ... "is_error" bool}]}
# A dialect turns (system, messages, tools, target) into an HTTP request and
# folds the server-sent events of its response into one assistant message,
# calling on-delta with {"kind" "text"|"thinking"|"tool_call" ...} as text
# arrives, and with {"kind" "usage" "usage" {...}} when the stream reports
# its token counts before the end (no token: it opens no answer).

(import ./util)
(import ./json)
(import ./http)
(import ./config)
(import ./registry)
(import ./secrets)
(import ./loop-guard)
(import ./slot)
(import ./body-wire)
(import ./catalog)
(import ./store)
(import ./organism)

# The WebSocket API nodecode.ai's own endpoint rides: a module the image
# carries packed (slot.janet), unpacked the first time a request is sent.
(def- websocket-slot (slot/declare "./provider-websocket" ['post]))
(slot/stubs websocket-slot "provider-websocket" [post])

(def efforts ["off" "minimal" "low" "medium" "high" "xhigh" "max"])

(def- thinking-budgets
  "Effort to Anthropic thinking budget_tokens, for the models that spend
  thinking as a token budget (an extended rung clamps to high)."
  {"minimal" 1024 "low" 4000 "medium" 8000 "high" 16000})

(defn effort-rank "EFFORT's rank in the ladder, or nil." [e] (catalog/effort-rank e))

(defn clamp-effort
  "EFFORT when it ranks at or below CEILING, else CEILING; a word the
  ladder does not know passes untouched."
  [effort ceiling]
  (def r (effort-rank effort))
  (if (and r (> r (effort-rank ceiling))) ceiling effort))

# ------------------------------------------------- request controls
# Each is read from the environment, as upstream's startup parameters are:
# an unset control is an absent key, never a default the operator did not set.

(defn- env-number
  "The number environment variable NAME holds (an integer when INTEGER), or nil."
  [name &opt integer]
  (def v (os/getenv name))
  (def n (when (and v (not (empty? (string/trim v)))) (scan-number (string/trim v))))
  (when (and (number? n) (or (not integer) (= n (math/floor n)))) n))

(defn controls
  "The request controls the environment sets: :temperature
  (NODECODE_TEMPERATURE), :top-p (NODECODE_TOP_P), :max-tokens
  (NODECODE_MAX_TOKENS, the completion ceiling), :tool-choice
  (NODECODE_TOOL_CHOICE: auto, none, required) and :context-tokens
  (NODECODE_CONTEXT_TOKENS, the operator's window)."
  []
  (def choice (os/getenv "NODECODE_TOOL_CHOICE"))
  {:temperature (env-number "NODECODE_TEMPERATURE")
   :top-p (env-number "NODECODE_TOP_P")
   :max-tokens (env-number "NODECODE_MAX_TOKENS" true)
   :tool-choice (unless (empty? (or choice "")) choice)
   :context-tokens (env-number "NODECODE_CONTEXT_TOKENS" true)})

# ----------------------------------------------------------- providers

# The dialects and the endpoint each defaults to (base_url includes the
# version segment; the dialect appends its own path).
(def default-endpoints
  {"anthropic" "https://api.anthropic.com/v1"
   "openai-completions" "https://opencode.ai/zen/v1"
   "openai-responses" "https://api.openai.com/v1"
   "google" "https://generativelanguage.googleapis.com/v1beta"})

(def builtin-providers
  @{"anthropic" {"sdk" "anthropic" "models" [{"id" "claude-opus-5-5"} {"id" "claude-sonnet-5-5"} {"id" "claude-haiku-5-5"}]}
    "openai" {"sdk" "openai-responses"}
    "google" {"sdk" "google"}
    "openrouter" {"sdk" "openai-completions" "base_url" "https://openrouter.ai/api/v1"}
    "ollama" {"sdk" "openai-completions" "base_url" "http://127.0.0.1:11434/v1"}})

(def registered-providers @{})

(defn register-provider
  "Add or replace a provider NAME (a cell's seam): {\"sdk\" \"base_url\"
  \"api_key\" \"models\" \"headers\"}, and for a provider that signs in
  with an account (signin.janet) any of four functions:
    \"credential\" (fn [name spec]) the key a round sends, after a key the
                 config or /connect keeps; nil for none. The usual
                 variables (OPENAI_API_KEY ...) are then never read: a
                 sign-in's provider is sent no other vendor's key.
    \"connected\"  (fn []) whether it is signed in: /models lists it
    \"prepare\"    (fn [req t]) the request a round sends, rewritten: its
                 :url, :headers or :body (T carries \"key\" and \"model\")
    \"listing\"    (fn [name spec key]) [ROWS ERROR], its models, in place
                 of GET <base>/models
  and two more for its rounds:
    \"dialect-for\" (fn [model]) the dialect of a model its rows do not name
    \"retry\"      (fn [req resp t]) on a refused round, the request to send
                 once more (another identity), or nil to let it fail"
  [name spec]
  (put registered-providers (string name) spec))

# A model server on the operator's own machine needs no providers.<id>
# entry: Ollama answers at OLLAMA_HOST, read the way its own CLI reads it
# (a bare host, host:port, :port, [v6]:port or a URL; a wildcard listen
# address dialled as loopback), else 127.0.0.1:11434.
(def local-runtimes
  "The local runtimes looked for without a config entry: [ID NAME HOST-ENV PORT PATH]."
  [["ollama" "Ollama" "OLLAMA_HOST" 11434 "/v1"]])

(defn local-runtime-base-url
  "The OpenAI-compatible base the local runtime ID answers at, or nil when
  ID names none."
  [id]
  (when-let [[_ _ host-env port path] (find |(= id ($ 0)) local-runtimes)]
    (def raw (string/trim (or (os/getenv host-env) "")))
    (def cut (string/find "://" raw))
    (def scheme (if cut (string/ascii-lower (string/slice raw 0 cut)) "http"))
    (def rest (if cut (string/slice raw (+ cut 3)) raw))
    (def slash (string/find "/" rest))
    (def hostport (if slash (string/slice rest 0 slash) rest))
    (def prefix (if slash (string/trimr (string/slice rest slash) "/") ""))
    (def default-port (cond (not cut) port (= scheme "https") 443 80))
    (def m (peg/match ~(* (+ (* "[" (<- (any (if-not "]" 1))) "]") (<- (any (if-not (set ":[]") 1))))
                          (? (* ":" (<- (between 1 5 (range "09"))))) -1) hostport))
    (def host0 (if m (m 0) (string/trim hostport "[]")))
    (def n (when (and m (> (length m) 1)) (scan-number (m 1))))
    (def host (if (index-of host0 ["" "0.0.0.0" "::"]) "127.0.0.1" host0))
    (string scheme "://" (if (string/find ":" host) (string "[" host "]") host) ":"
            (if (and n (<= n 65535)) n default-port) prefix path)))

(defn implicit-local-runtime-ids
  "The local runtimes the config names no entry for."
  []
  (seq [[id] :in local-runtimes :unless (config/get-in ["providers" id])] id))

(defn providers
  "Every provider: shipped, registered by cells, then the config's own; a
  local runtime the config names no entry for at the address it answers on."
  []
  (def out @{})
  (eachp [k v] builtin-providers (put out k v))
  (each id (implicit-local-runtime-ids)
    (put out id {"sdk" "openai-completions" "base_url" (local-runtime-base-url id)}))
  (eachp [k v] registered-providers (put out k v))
  (eachp [k v] (or (config/get-in ["providers"]) {})
    (put out k (if (out k) (util/deep-merge (out k) v) v)))
  out)

(def npm-dialects
  "The models.dev npm packages each dialect rides, for a catalog provider
  with no config entry."
  {"@ai-sdk/openai-compatible" "openai-completions" "@openrouter/ai-sdk-provider" "openai-completions"
   "@ai-sdk/anthropic" "anthropic" "@ai-sdk/google" "google" "@ai-sdk/openai" "openai-responses"})

(defn- url-blank-value
  "auth.json api_keys.<PROVIDER>.vars.<NAME>, else the environment's NAME."
  [provider name]
  (def v (or (get-in (config/auth) ["api_keys" provider "vars" name]) (os/getenv name)))
  (unless (util/blank? v) (string/trimr (string/trim v) "/")))

(defn catalog-provider-spec
  "The spec a models.dev provider NAME no config entry names stands for:
  its npm package's dialect on its api base, its ${NAME} blanks filled from
  the key's saved vars or the environment. Nil when the catalog does not
  carry it, names no wire this build speaks, or a blank stays unfilled."
  [name]
  (when-let [info (catalog/provider-info name)
             d (npm-dialects (info "npm"))
             api (info "api")]
    (var missing false)
    (def base (peg/replace-all ~(* "${" (<- (some (if-not "}" 1))) "}")
                               (fn [_ blank]
                                 (or (url-blank-value name blank) (do (set missing true) "")))
                               api))
    (unless missing {"sdk" d "base_url" (string base) "catalog" true})))

(defn dialect-of
  "The wire dialect of provider NAME's SPEC for MODEL: models[].sdk, the
  provider's sdk (\"dialect\" is read too), or the id when it names one."
  [name spec &opt model]
  (def per-model (when model (find |(= model (get $ "id")) (or (get spec "models") []))))
  (or (get per-model "sdk")
      # A provider routes a model its rows do not name (register-provider's
      # "dialect-for").
      (when-let [f (and model (get spec "dialect-for"))] (f model))
      (get spec "sdk") (get spec "dialect")
      (when (default-endpoints name) name)
      (when (= name "openai") "openai-responses")))

(defn key-check-request
  "The request that asks provider NAME whether it takes KEY: its model
  listing, the key where its dialect sends it.  OpenRouter lists its models
  to anyone: there it is what the key is good for."
  [name spec key]
  (def d (dialect-of name spec))
  (def base (string/trimr (or (get spec "base_url") (default-endpoints d) "") "/"))
  (case d
    "anthropic" {:url (string base "/models") :headers {"x-api-key" key "anthropic-version" "2023-06-01"}}
    "google" {:url (string base "/models?key=" key)}
    {:url (string base (if (string/has-prefix? "https://openrouter.ai/" base) "/key" "/models"))
     :headers {"authorization" (string "Bearer " key)}}))

(def public-listing-words "Why a key was saved and not checked, after its provider's name."
  "lists its models whatever the key, so the key was not checked")

(defn check-key
  "Ask provider NAME whether it takes KEY, waiting up to SECONDS in all:
  [:works], [:refused RESPONSE], [:unreachable RESPONSE-OR-WORDS],
  or [:unchecked] where it answers a key nobody was given just the same."
  [name spec key seconds]
  (def deadline (+ (os/clock :monotonic) seconds))
  # No answer hands the key on: an address may carry it, a refusal say it.
  (defn unsaid [text] (string/replace-all key "[set]" (string text)))
  (defn ask [key]
    (try (http/request (merge (key-check-request name spec key) {:timeout (max 1 (- deadline (os/clock :monotonic)))}))
      ([e] (unsaid e))))
  (def r (ask key))
  (def status (when (dictionary? r) (r :status)))
  (cond
    # Google answers a bad key 400; the others 401 or 403.
    (index-of status [400 401 403]) [:refused (merge r {:body (unsaid (or (r :body) ""))})]
    (not= 200 status) [:unreachable r]
    # Only a listing at an address of its own may be open to anyone.
    (or (not (get spec "base_url")) (string/has-prefix? "https://openrouter.ai/" (spec "base_url"))) [:works]
    (= 200 (get (let [r (ask "not-a-key")] (if (dictionary? r) r {})) :status)) [:unchecked]
    [:works]))

(var credential-command-seconds "How long a !command key may run." 10)

(defn- key-command
  "A key that starts with ! is a shell command (sh -lc, under a 10 second
  bound, at every resolution) whose trimmed output is the key.  On Windows
  the shell is Git for Windows' sh.exe (util/shell-argv), as upstream's."
  [k]
  (defn fail [why] (error {:provider-error why :retryable false}))
  (if (and (string? k) (string/has-prefix? "!" k))
    (let [cmd (util/trim (string/slice k 1))]
      (when (empty? cmd) (fail "empty credential command"))
      (def proc (try (util/enroll (os/spawn (util/shell-argv cmd :login true) :p {:out :pipe :err :pipe}))
                  ([e] (fail (string "credential command failed to run: " e)))))
      (def out @"")
      (def done
        (try (ev/with-deadline credential-command-seconds
               (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all @""))
               (os/proc-wait proc))
          ([_] nil)))
      (unless done
        (try (util/kill-tree proc) ([_] nil))
        (try (os/proc-wait proc) ([_] nil))
        (try (os/proc-close proc) ([_] nil))
        (util/release proc)
        (fail (string "credential command ran past " credential-command-seconds " seconds")))
      (os/proc-close proc)
      (util/release proc)
      (unless (zero? done) (fail (string "credential command exited with status " done)))
      (def key (util/trim out))
      (when (empty? key) (fail "credential command produced no output"))
      key)
    k))

(defn credential
  "The key for provider NAME, in upstream's order: NODECODE_API_KEY, the
  config's api_key, its own file secrets/providers.<NAME>.api_key (where
  `nodecode secrets split` moves it), auth.json, <ID>_API_KEY, the dialect's usual variable,
  ANTHROPIC_AUTH_TOKEN (anthropic only), else \"public\"."
  [name spec]
  (defn env [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))
  (def d (dialect-of name spec))
  (def a (config/auth))
  (or (key-command (env "NODECODE_API_KEY"))
      (key-command (get spec "api_key"))
      (secrets/provider-secret-key name)
      (secrets/auth-api-key a name)
      # A provider that signs in answers for itself, and is sent nothing else.
      (if-let [f (get spec "credential")]
        (or (f name spec) "public")
        (or (when-let [v (get spec "api_key_env")] (env v))
            (env (string (string/ascii-upper (string/replace-all "-" "_" name)) "_API_KEY"))
            (case d
              "anthropic" (env "ANTHROPIC_API_KEY")
              "google" (or (env "GOOGLE_API_KEY") (env "GEMINI_API_KEY"))
              (env "OPENAI_API_KEY"))
            (when (= name "anthropic") (env "ANTHROPIC_AUTH_TOKEN"))
            "public"))))

(defn- env-or [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))

(defn target
  "The provider, model and effort a turn runs on: OVERRIDES, then the
  NODECODE_* variables, then general.default_model (top-level provider/model
  are read too).  effort_set says whether any of them names the effort."
  [&opt overrides]
  (def o (or overrides {}))
  (def c (config/load))
  (def dm (or (get-in c ["general" "default_model"]) {}))
  (def default-name (or (dm "provider") (get c "provider")))
  (def default-model (or (dm "model") (get c "model")))
  (def name (or (get o "provider") (env-or "NODECODE_PROVIDER") default-name))
  (def model (or (get o "model") (env-or "NODECODE_MODEL") default-model))
  # The config's rung is the default model's: a turn on another model
  # (a session's pin, NODECODE_MODEL) runs on that model's own Default.
  (def chosen-effort (or (get o "effort") (env-or "NODECODE_REASONING_EFFORT")
                         (when (and (= name default-name) (= model default-model))
                           (or (dm "effort") (get c "effort")))))
  (def effort (or chosen-effort "medium"))
  (def spec0 (when name (or (get (providers) name) (when (default-endpoints name) {})
                            (catalog-provider-spec name))))
  (def d (when spec0 (dialect-of name spec0 model)))
  (def spec (when (and spec0 d)
              (merge spec0 {"sdk" d
                            "base_url" (or (spec0 "base_url") (default-endpoints d))
                            "endpoint" (env-or "NODECODE_ENDPOINT")})))
  # effort_set: a rung was chosen somewhere; without one it is Default's.
  @{"provider" name "model" model "effort" effort "effort_set" (truthy? chosen-effort) "spec" spec
    "unconfigured" (or (nil? name) (nil? model) (nil? spec) (nil? (spec "base_url")))})

# ------------------------------------------------- provider listings
# Each provider's own GET <base>/models, cached in one file every reader
# shares (provider-models.json beside the models.dev cache): its rows name
# the models a turn can run on and, when the endpoint says, the window it
# serves.  A fetch never raises: a failure is recorded beside the rows the
# last answer kept, and the picker shows why.

(def provider-models-ttl "How long a cached listing is trusted." 600)
(def provider-models-failure-ttl "How long a recorded listing failure is trusted." 60)
(def local-provider-models-ttl "How long a listing from the operator's own machine is trusted." 10)
(def provider-models-fetch-seconds "The deadline of one listing GET." 5)

(defn provider-models-path
  "Where fetched provider listings live: NODECODE_PROVIDER_MODELS_CACHE,
  else nodecode/provider-models.json beside the models.dev cache; nil (the
  variable set empty) disables the cache and every fetch."
  []
  (def v (os/getenv "NODECODE_PROVIDER_MODELS_CACHE"))
  (cond (nil? v) (util/path-join (util/dirname (util/dirname (catalog/catalog-path))) "provider-models.json")
        (util/blank? v) nil
        v))

(var- listing-memo nil) # [path mtime size root]

(defn- provider-models-cache []
  (when-let [p (provider-models-path) st (os/stat p)]
    (unless (and listing-memo (= p (listing-memo 0)) (= (st :modified) (listing-memo 1)) (= (st :size) (listing-memo 2)))
      (set listing-memo [p (st :modified) (st :size)
                         (or (try (let [d (json/decode (slurp p))] (when (dictionary? d) d)) ([_] nil)) @{})]))
    (listing-memo 3)))

(defn local-endpoint?
  "Whether URL's host is a machine of the operator's own: localhost, a
  .local, .localhost or .ts.net name, or a loopback, private, tailnet or
  link-local address."
  [url]
  (def host (string/ascii-lower (string/trim (or (try ((http/parse-url (or url "")) :host) ([_] nil)) "") "[]")))
  (def o (map scan-number (string/split "." host)))
  (and (not (empty? host))
       (truthy?
         (or (index-of host ["localhost" "::1" "0.0.0.0"])
             (some |(string/has-suffix? $ host) [".localhost" ".local" ".ts.net"])
             (and (string/find ":" host) (index-of (string/slice host 0 (min 2 (length host))) ["fc" "fd"]))
             (and (= 4 (length o)) (all number? o)
                  (let [[a b] o]
                    (or (= a 127) (= a 10) (and (= a 172) (<= 16 b 31)) (and (= a 192) (= b 168))
                        (and (= a 100) (<= 64 b 127)) (and (= a 169) (= b 254)))))))))

(defn provider-listing-base
  "The base PROVIDER's listing is fetched against: its base_url (the config's,
  a local runtime's, or a catalog provider's), else anthropic's default
  endpoint for the anthropic dialect's own provider (its Models API lists
  chat models alone); nil when none."
  [name]
  (def spec (or (get (providers) name) (catalog-provider-spec name)))
  (or (when spec (spec "base_url"))
      (when (and spec (= "anthropic" (dialect-of name spec)) (= name "anthropic")) (default-endpoints "anthropic"))))

(defn listing-urls
  "The URLs a listing GET tries: <BASE>/models, and <BASE>/v1/models after it
  when BASE names no version segment of its own."
  [base]
  (def b (string/trimr base "/"))
  (def last-seg (last (string/split "/" b)))
  (def versioned (peg/match ~(* (set "vV") (range "09")) (or last-seg "")))
  (if versioned [(string b "/models")] [(string b "/models") (string b "/v1/models")]))

(defn parse-listing
  "[ROWS ERROR] of listing body TEXT: rows {id display context_window
  owned_by kind}, sorted and deduplicated, from data[] (openai, anthropic)
  or models[] (google, its models/ prefix stripped)."
  [text]
  (def d (try (json/decode text) ([_] nil)))
  (def entries (when (dictionary? d) (let [x (or (d "data") (d "models"))] (when (indexed? x) x))))
  (cond
    (not (dictionary? d)) [nil "unparseable listing"]
    # Ollama with nothing pulled answers data: null -- a server holding no
    # model, not a listing gone wrong.
    (and (nil? entries)
         (peg/find ~(* "\"" (+ "data" "models") "\"" (any (set " \t\r\n")) ":" (any (set " \t\r\n")) "null") text)) [@[] nil]
    (nil? entries) [nil "listing carries neither data[] nor models[]"]
    (let [rows @{}]
      (each e entries
        (when (dictionary? e)
          (def raw (or (when (string? (e "id")) (e "id")) (when (string? (e "name")) (e "name"))))
          (def id (when raw (string/trim (if (and (string/has-prefix? "models/" raw) (> (length raw) 7)) (string/slice raw 7) raw))))
          (def window (some |(let [v (get-in e $)] (when (and (number? v) (pos? v) (= v (math/floor v))) v))
                            [["max_model_len"] ["context_length"] ["inputTokenLimit"] ["meta" "n_ctx_train"] ["max_input_tokens"]]))
          (when (and id (not (empty? id)) (nil? (rows id)))
            (def row @{"id" id})
            (each [k v] [["display" (or (e "display_name") (e "displayName"))] ["context_window" window]
                         ["owned_by" (e "owned_by")] ["kind" (e "kind")]]
              (when (or (string? v) (number? v)) (put row k v)))
            (put rows id row))))
      [(map rows (sort-by string/ascii-lower (keys rows))) nil])))

(var listing-get
  "The GET a listing makes: (listing-get URL HEADERS PROXY) => {:status :body}
  or raises. A var, so a test can stand a mock in."
  (fn [url headers proxy]
    (ev/with-deadline provider-models-fetch-seconds
      (http/request {:url url :headers headers :proxy proxy :timeout provider-models-fetch-seconds}))))

(defn- auth-headers [d key]
  (case d
    "anthropic" {"x-api-key" key "anthropic-version" "2023-06-01"}
    "google" {"x-goog-api-key" key}
    {"authorization" (string "Bearer " key)}))

(defn- no-wire-text [name]
  (string "providers." name ".sdk names no wire: set it to one of anthropic, openai-completions, openai-responses, google"))

(defn list-provider-models
  "[ROWS ERROR]: GET provider NAME's model listing from BASE (its listing
  base), with KEY in place of its credential when given. Never raises."
  [name &named key base]
  (def base (or base (provider-listing-base name)))
  (def spec (or (get (providers) name) (catalog-provider-spec name) {}))
  (def d (dialect-of name spec))
  (cond
    # A provider that signs in lists its models its own way.
    (spec "listing")
    (try ((spec "listing") name spec (or key (try (credential name spec) ([_] nil))))
      ([e] [nil (util/truncate (if (dictionary? e) (or (e :provider-error) (string/format "%j" e)) (string e)) 120)]))
    (nil? base) [nil "no base_url configured"]
    (nil? d) [nil (no-wire-text name)]
    (let [k (or key (try (credential name spec) ([_] nil)) "public")
          headers (auth-headers d k)
          proxy (let [p (spec "proxy")] (unless (util/blank? p) (string/trim p)))]
      (var last-error nil)
      (var out nil)
      (each url (listing-urls base)
        (unless out
          (defn fetch [] (try (listing-get url headers proxy) ([e] {:error (string e)})))
          (var r (fetch))
          # a transient failure earns one immediate second attempt; one that
          # took the whole deadline, this GET's or a caller's, ends the asking
          (defn late? [] (= "deadline expired" (r :error)))
          (when (and (r :error) (not (late?))) (set r (fetch)))
          (cond
            (late?) (set out [nil (r :error)])
            (r :error) (set last-error (util/truncate (r :error) 80))
            (>= (r :status) 400)
            (set last-error (string "HTTP " (r :status)
                                    (let [b (try (json/decode (or (r :body) "")) ([_] nil))
                                          c (when (dictionary? b) (or (get-in b ["error" "code"]) (get-in b ["error" "type"])))]
                                      (if (string? c) (string " " c) ""))))
            (util/blank? (r :body)) (set last-error "empty listing")
            (let [[rows err] (parse-listing (r :body))]
              (if err (set last-error err) (set out [rows nil]))))))
      (or out [nil last-error]))))

(defn provider-models-entry
  "PROVIDER's cached listing {:models :error :fetched-at :fresh}, or nil when
  none is cached or it was fetched from another base than the one now."
  [name]
  (def e (get (or (provider-models-cache) {}) name))
  (def base (provider-listing-base name))
  (when (and (dictionary? e) (= (e "base_url") base))
    (def at (e "fetched_at"))
    (def err (e "error"))
    (def ttl (min (if err provider-models-failure-ttl provider-models-ttl)
                  (if (local-endpoint? base) local-provider-models-ttl math/inf)))
    {:models (or (e "models") @[]) :error err :fetched-at at
     :fresh (and (number? at) (< (- (os/time) at) ttl))}))

(defn listed-context-window
  "The window PROVIDER's own cached listing gives MODEL, or nil."
  [model name]
  (when-let [e (and (string? model) (string? name) (provider-models-entry name))
             row (find |(= model ($ "id")) (e :models))]
    (row "context_window")))

(defn listable-provider-ids
  "The providers a listing can be fetched for: config entries carrying a
  base_url, every credentialed provider whose base the catalog supplies, and
  a local runtime nothing configures once its last listing answered."
  []
  (def ids @{})
  (eachp [id e] (or (config/get-in ["providers"]) {})
    (when (and (dictionary? e) (not (util/blank? (e "base_url")))) (put ids id true)))
  (each id (implicit-local-runtime-ids)
    (when-let [e (provider-models-entry id)] (unless (e :error) (put ids id true))))
  # A provider a cell signs in to, once it is signed in.
  (eachp [id spec] registered-providers
    (when-let [f (get spec "connected")]
      (when (and (or (spec "listing") (provider-listing-base id)) (try (f) ([_] nil)))
        (put ids id true))))
  (def a (config/auth))
  (each id (distinct [;(secrets/saved-key-ids a) ;(keys (or (config/get-in ["providers"]) {}))])
    (when (and (string? id) (provider-listing-base id)
               (let [spec (get (providers) id)]
                 (or (secrets/saved-key id a) (and spec (spec "api_key")))))
      (put ids id true)))
  (sort (keys ids)))

(defn stale-provider-ids
  "The listable providers, and the local runtimes nothing configures, whose
  cached listing is absent or past its TTL: what a /models open refreshes."
  []
  (def listable (listable-provider-ids))
  (distinct (seq [id :in [;listable ;(implicit-local-runtime-ids)]
                  :unless (when-let [e (provider-models-entry id)] (e :fresh))]
              id)))

(var- listing-lock-cell nil) # made at first use: a lock cannot be marshalled into the image
(defn- listing-lock [] (or listing-lock-cell (set listing-lock-cell (ev/lock))))

(defn refresh-provider-models
  "Fetch every provider in IDS at once and merge the answers into the cache
  in one write. A failure is recorded beside the rows the last answer from
  the same base carried. Returns the ids written."
  [ids]
  (def path (provider-models-path))
  (when (and path (not (empty? ids)))
    (def ids (distinct ids))
    (def ch (ev/chan (length ids)))
    (each id ids (ev/spawn (ev/give ch [id ;(try (list-provider-models id) ([e] [nil (string e)]))])))
    (def answers (seq [_ :in ids] (ev/take ch)))
    (ev/with-lock (listing-lock)
      (def root (table ;(kvs (or (provider-models-cache) {}))))
      (each [id rows err] answers
        (def base (provider-listing-base id))
        (def prior (get root id))
        (def kept (when (and err (dictionary? prior) (= base (prior "base_url"))) (prior "models")))
        (put root id @{"fetched_at" (os/time) "base_url" (or base :null) "error" (or err :null)
                       "models" (or rows kept @[])}))
      (util/mkdirp (util/dirname path))
      (util/write-atomic path (json/encode root))
      (set listing-memo nil))
    (map first answers)))

(defn drop-provider-models
  "Forget the cached listings of IDS, so the next open refetches them."
  [ids]
  (when-let [path (provider-models-path) root (provider-models-cache)]
    (ev/with-lock (listing-lock)
      (def r (table ;(kvs root)))
      (each id ids (put r id nil))
      (util/write-atomic path (json/encode r))
      (set listing-memo nil))))

# ------------------------------------------------- model capability
# One seam for what a model can take, each field in authority order: the
# operator's own word (NODECODE_CONTEXT_TOKENS, providers.<id>.models[]),
# then the provider's own listing (the window it serves), then models.dev.
# Unknown stays unknown: no field is a guess.

(defn- model-entry [name model]
  (when (and name model)
    (find |(and (dictionary? $) (= model ($ "id"))) (or (get-in (providers) [name "models"]) []))))

(defn capability
  "What NAME's MODEL takes: {:context :context-operator :output :efforts
  :reasoning :known}, nil where no source answers."
  [name model]
  (def me (model-entry name model))
  (def cw (when me (let [v (me "context_window")] (when (and (number? v) (pos? v) (= v (math/floor v))) v))))
  (def entry (when model (try (catalog/entry model name) ([_] nil))))
  (def operator (or ((controls) :context-tokens) cw))
  (def configured-levels (when me (catalog/effort-levels me)))
  (def levels (or configured-levels (when model (try (catalog/declared-efforts model name) ([_] nil)))))
  {:context (or operator (listed-context-window model name)
                (when entry (catalog/limit entry "context" "input" "context_input")))
   :context-operator (truthy? operator)
   :output (when entry (catalog/limit entry "output"))
   :efforts levels
   :reasoning (cond configured-levels true
                    entry (truthy? (entry "reasoning"))
                    (truthy? levels))
   :known (truthy? entry)})

(defn effort-ladder
  "The rungs NAME's MODEL admits, weakest first, off among them, or nil
  when the catalog says the model does not reason."
  [name model]
  (def c (capability name model))
  (when (or (not (c :known)) (c :reasoning))
    (def l (or (c :efforts) efforts))
    (if (index-of "off" l) (array ;l) @["off" ;l])))

(def dialect-paths
  "The path each dialect appends to its base (google appends its model per request)."
  {"anthropic" "/messages" "openai-completions" "/chat/completions" "openai-responses" "/responses" "google" ""})

(defn endpoint-url
  "The full endpoint target T dials: NODECODE_ENDPOINT whole when set, else
  its base_url with its dialect's path; nil when it has no spec."
  [t]
  (when-let [spec (t "spec")]
    (or (spec "endpoint")
        (when (spec "base_url")
          (string (string/trimr (spec "base_url") "/") (get dialect-paths (spec "sdk") ""))))))

# ------------------------------------------------- model choices

(defn connected-provider-ids
  "The providers a turn can authenticate to: each one a key is kept for (the
  config's api_key, its secrets file, auth.json, its api_key_env or its own
  <ID>_API_KEY) whose wire this build speaks -- a catalog provider no config
  names included. The SDK family's shared variable (OPENAI_API_KEY ...)
  connects no provider of its own: it rides only to its vendor."
  []
  (defn env [v] (let [x (os/getenv v)] (unless (util/blank? x) x)))
  (def a (config/auth))
  (def all (providers))
  (sort (seq [id :in (distinct [;(keys all) ;(secrets/saved-key-ids a) ;(catalog/provider-ids)])
              :let [spec (or (all id) (catalog-provider-spec id))]
              :when (and (string? id) spec (dialect-of id spec)
                         (or (not (util/blank? (get spec "api_key")))
                             (when-let [f (get spec "connected")] (try (f) ([_] nil)))
                             (secrets/saved-key id a)
                             (when-let [v (get spec "api_key_env")] (env v))
                             (env (string (string/ascii-upper (string/replace-all "-" "_" id)) "_API_KEY"))))]
          id)))

(defn newer-version?
  "Whether model id A lists above B: where they first differ, a run of
  digits lists the higher number first (opus-4-6 above opus-4-5), any
  other character in alphabetical order, case-insensitively; an id lists
  above its own prefix (gpt-5.1 above gpt-5)."
  [a b]
  (def a (string/ascii-lower a))
  (def b (string/ascii-lower b))
  (defn digit? [c] (and c (<= 48 c 57)))
  (defn run-end [s i] (var j i) (while (digit? (get s j)) (++ j)) j)
  (var i 0) (var j 0) (var answer :none)
  (while (= answer :none)
    (cond
      (>= j (length b)) (set answer (< i (length a)))
      (>= i (length a)) (set answer false)
      (let [x (a i) y (b j)]
        (if (and (digit? x) (digit? y))
          (let [ea (run-end a i) eb (run-end b j)
                m (scan-number (string/slice a i ea)) n (scan-number (string/slice b j eb))]
            (if (not= m n) (set answer (> m n)) (do (set i ea) (set j eb))))
          (if (not= x y) (set answer (< x y)) (do (++ i) (++ j)))))))
  answer)

(defn newer-model?
  "Whether model A, as [date bare-id provider id], lists above B: the later
  release date first, a dated model above an undated one; then by the bare
  id (newer-version?), the provider, the id."
  [a b]
  (def [da ba pa ia] a)
  (def [db bb pb ib] b)
  (cond (not= da db) (or (nil? db) (and da (> da db)))
        (not= ba bb) (newer-version? ba bb)
        (not= (string/ascii-lower pa) (string/ascii-lower pb)) (< (string/ascii-lower pa) (string/ascii-lower pb))
        (newer-version? ia ib)))

(def own-provider "nodecode.ai's own provider id: its models lead every model list." "nodecode")
(def free-provider "The free key's provider id beside it: its rows lead ours." "nodecode-free")

(defn- configured-ids
  "The providers of the operator's own setting up: a config entry, a saved
  key, a sign-in.  A local runtime that is merely looked for is none."
  [listable]
  (def runtimes (implicit-local-runtime-ids))
  (filter |(and (string? $) (not (index-of $ runtimes)))
          (distinct [;(keys (or (config/get-in ["providers"]) {})) ;(secrets/saved-key-ids (config/auth)) ;listable])))

(defn- unlisted-reason
  "Why provider P, set up by the operator, has no model to list."
  [p spec listable connected]
  (def e (provider-models-entry p))
  (cond (and e (e :error)) (e :error)
        (nil? spec) "nothing says where it answers: set its base_url"
        (nil? (dialect-of p spec)) (no-wire-text p)
        e "it lists no models"
        (index-of p listable) "its list has not been read yet"
        (not (index-of p connected)) "no key is saved for it"
        (nil? (provider-listing-base p)) "no base_url configured"
        "it lists no models"))

(defn model-choices
  "[MODELS UNLISTED]: the (provider, model) rows a turn can run on, each
  {provider model name context}: the models.dev catalog's turn models of
  every retained provider a lane drives (connected or listable; every one
  when none is), each provider's cached listing, then its configured
  models[] -- a row sized as a turn on it is (configured window, then the
  listing's, then the catalog's) -- nodecode.ai's own first, then newest
  first (newer-model?). UNLISTED: one {provider reason} per provider whose
  listing failed and kept no row, and per provider the operator set up that
  has no model here for any other reason; empty is true where it answered
  with none."
  []
  (def rows @[])
  (def seen @{})
  (def unlisted @[])
  (defn fold [p id name ctx &opt outranks]
    (def k [(string/ascii-lower p) (string/ascii-lower id)])
    (def name (when (and (string? name) (not (util/blank? name))) name))
    (if-let [hit (seen k)]
      (do (when (and name (nil? (hit "name"))) (put hit "name" name))
        (when (and ctx (or outranks (nil? (hit "context")))) (put hit "context" ctx)))
      (let [row @{"provider" p "model" id}]
        (when name (put row "name" name))
        (when ctx (put row "context" ctx))
        (put seen k row)
        (array/push rows row))))
  (def all (providers))
  (def listable (listable-provider-ids))
  (def connected (connected-provider-ids))
  (def retained (tabseq [id :in [;connected ;listable]] (string/ascii-lower id) true))
  (def lane @{})
  (defn lane? [p]
    (when (nil? (lane p))
      (put lane p (truthy? (when-let [spec (or (all p) (catalog-provider-spec p))] (dialect-of p spec)))))
    (lane p))
  (def every (catalog/every-row))
  (when every
    (each id (sort (keys every))
      (each [p e] (every id)
        (when (and (or (empty? retained) (retained (string/ascii-lower p))) (catalog/turn-model? e) (lane? p))
          (def c (get-in e ["limit" "context"]))
          (fold p id (e "name") (when (and (number? c) (pos? c)) c))))))
  (each p (distinct [;listable ;(sort (keys all))])
    (when-let [e (provider-models-entry p)]
      (each r (e :models)
        (when (and (dictionary? r) (string? (r "id")) (not= "image" (r "kind")))
          (fold p (r "id") (r "display") (r "context_window") true)))
      # A local runtime that is not running is no provider of this home.
      (when (and (e :error) (empty? (e :models)) (not (index-of p (implicit-local-runtime-ids))))
        (array/push unlisted @{"provider" p "reason" (e :error)}))))
  (each [p spec] (sort-by first (pairs all))
    (each m (or (get spec "models") [])
      (def id (if (dictionary? m) (m "id") m))
      (when (string? id)
        (fold p id (when (dictionary? m) (or (m "name") (m "display_name")))
              (when (dictionary? m) (or (m "context") (m "context_window"))) true))))
  (def told (tabseq [r :in [;rows ;unlisted]] (string/ascii-lower (r "provider")) true))
  (each p (configured-ids listable)
    (unless (told (string/ascii-lower p))
      (def reason (unlisted-reason p (or (all p) (catalog-provider-spec p)) listable connected))
      (array/push unlisted @{"provider" p "reason" reason "empty" (= reason "it lists no models")})))
  # A row no source named or sized takes the name most catalog rows give
  # its id and the window a turn on it resolves.
  (each row rows
    (unless (row "name")
      (def names (seq [[_ e] :in (or (catalog/rows (row "model")) []) :when (and (string? (e "name")) (not (util/blank? (e "name"))))]
                   (e "name")))
      (unless (empty? names)
        (def counts (frequencies names))
        (put row "name" (reduce (fn [best n] (if (> (counts n) (counts best)) n best)) (first names) names))))
    (unless (row "context")
      (def c (try ((capability (row "provider") (row "model")) :context) ([_] nil)))
      (when (and (number? c) (pos? c)) (put row "context" c))))
  (def keyed (map (fn [r] [[(catalog/release-date (r "provider") (r "model")) (catalog/bare-id (r "model"))
                           (r "provider") (r "model")] r]) rows))
  (def newest (map |($ 1) (sort keyed (fn [a b] (newer-model? (a 0) (b 0))))))
  (defn of [p] (filter |(= p (string/ascii-lower ($ "provider"))) newest))
  [@[;(of free-provider) ;(of own-provider)
     ;(filter |(not (index-of (string/ascii-lower ($ "provider")) [own-provider free-provider])) newest)]
   (sort-by |($ "provider") unlisted)])

# --------------------------------------------------------- helper shapes

(defn- strip-schema
  "SCHEMA without the members Google's function declarations refuse."
  [schema]
  (cond
    (dictionary? schema)
    (let [t @{}]
      (eachp [k v] schema
        (unless (index-of k ["additionalProperties" "$schema" "default"])
          (put t k (strip-schema v))))
      t)
    (indexed? schema) (map strip-schema schema)
    schema))

(defn- data-url [b] (string "data:" (b "media_type") ";base64," (b "data")))

(defn- base [spec] (string/trimr (or (spec "base_url") "") "/"))

(defn- endpoint
  "SPEC's URL for PATH: NODECODE_ENDPOINT whole when set, else base_url + PATH."
  [spec path]
  (or (spec "endpoint") (string (base spec) path)))

# ------------------------------------------------------------- anthropic

(defn- redacted-thinking? [b]
  (and (= "opaque" (b "type")) (= "anthropic" (b "dialect"))
       (= "redacted_thinking" (get-in b ["item" "type"]))))

(defn- anthropic-content
  "Block B on the Messages wire, or nil. Signed thinking and redacted
  thinking only under REPLAY: unsigned reasoning (a chat lane's) cannot
  replay as thinking."
  [b &opt replay]
  (case (b "type")
    "text" {"type" "text" "text" (b "text")}
    "image" {"type" "image" "source" {"type" "base64" "media_type" (b "media_type") "data" (b "data")}}
    "thinking" (if (and replay (b "signature"))
                 {"type" "thinking" "thinking" (or (b "text") "") "signature" (b "signature")}
                 nil)
    "opaque" (when (and replay (redacted-thinking? b))
               {"type" "redacted_thinking" "data" (get-in b ["item" "data"])})
    "tool_call" {"type" "tool_use" "id" (b "id") "name" (b "name") "input" (or (b "input") @{})}
    "tool_result" {"type" "tool_result" "tool_use_id" (b "id") "content" (b "text") "is_error" (truthy? (b "is_error"))}
    nil))

(def image-estimated-tokens
  "What one attached image costs the context estimate, whatever its bytes:
  the loosest of the lanes' own per-image ceilings."
  1600)

(def- uncounted-fields
  "What a block carries that is no text the model reads: the provider's
  signatures, and the digest a signed block is bound to (anthropic-prefix)."
  ["signature" "thought_signature" "reasoning_prefix"])

(defn estimate-tokens
  "The request-shaped token estimate of SYSTEM, MESSAGES and TOOLS: a token
  per four characters of their JSON, less a block's uncounted-fields, each
  image charged as an image (image-estimated-tokens) rather than as the
  base64 it serializes to."
  [system messages tools]
  (var chars (+ (length (json/encode (or system ""))) (length (json/encode (or messages @[])))
                (length (json/encode (or tools @[])))))
  (var images 0)
  (each m (or messages [])
    (each b (or (m "content") [])
      (when (= "image" (b "type"))
        (-= chars (length (or (b "data") "")))
        (++ images))
      # The field as it stands in the block's JSON: {"k":v} is "k":v, and one more.
      (each k uncounted-fields
        (when-let [v (b k)] (-= chars (dec (length (json/encode {k v}))))))))
  (+ (math/ceil (/ (max 0 chars) 4)) (* images image-estimated-tokens)))

# ------------------------------------------------------ the window belief
# What a model's window is believed to be (upstream's context-window-belief):
# the operator's word, else the listing or the catalog, a successful round's
# prompt proving a floor and a context rejection bounding a ceiling, both
# kept in the store's state.  A model no source knows keeps a nil window.

(defn positive-integer [v] (when (and (number? v) (= v (math/floor v)) (pos? v)) v))

(defn prior-window
  "[WINDOW OPERATOR?]: what target T's sources say of its window before any
  learning -- provider/capability's seam (NODECODE_CONTEXT_TOKENS, the
  operator's providers.<id>.models[].context_window, the provider's listing,
  the catalog), this port's older context.window standing with the
  operator's word."
  [t]
  (def c (try (capability (get t "provider") (get t "model")) ([_] {})))
  (def legacy (positive-integer (config/get-in ["context" "window"])))
  (cond (c :context-operator) [(c :context) true]
        legacy [legacy true]
        [(c :context) false]))

(def observations-key "The store state that keeps what windows were learned." "context-window-observations")

(defn observation-key [t] (string (get t "provider") "/" (get t "model")))

(defn window-observation
  "[floor ceiling] learned for target T's provider and model."
  [st t]
  (def o (when st (store/state-get st observations-key (observation-key t))))
  [(get o "floor") (get o "ceiling")])

(defn observe-window-floor
  "Record that T's model processed TOKENS in one request: the window is at
  least that.  The floor only rises, and clears a ceiling it contradicts."
  [st t tokens]
  (def [floor ceiling] (window-observation st t))
  (when (and (string? (get t "provider")) (string? (get t "model")) (positive-integer tokens)
             (> tokens (or floor 0)))
    (store/state-put st observations-key (observation-key t)
                     @{"floor" tokens "ceiling" (when (and ceiling (< tokens ceiling)) ceiling)})))

(defn observe-window-rejection
  "Record that T's model rejected a request estimated at ESTIMATE tokens as
  over its window: a ceiling, never below a proven floor.  A floor over the
  declared window that this rejection falls beneath is withdrawn first.  An
  operator's window learns nothing."
  [st t estimate]
  (def [declared operator] (prior-window t))
  (when (and (string? (get t "provider")) (string? (get t "model")) (positive-integer estimate) (not operator))
    (var [floor _] (window-observation st t))
    (when (and floor declared (> floor declared) (< estimate floor)) (set floor nil))
    (store/state-put st observations-key (observation-key t)
                     @{"floor" floor "ceiling" (max estimate (or floor 0))})))

(defn window-view
  "Target T's window belief => [window grade floor]: GRADE configured,
  learned, default or unknown; WINDOW nil when no source knows.  A proven
  floor raises the prior, a rejection ceiling caps it, a floor outranks a
  ceiling it contradicts, and a floor alone never fills an unknown window
  in (upstream's context-window-belief)."
  [st t]
  (def [prior operator] (prior-window t))
  (def [floor ceiling] (window-observation st t))
  (def window
    (cond operator prior
          (nil? prior) (when ceiling (max (or floor 0) ceiling))
          ceiling (max (or floor 0) (min (max prior (or floor 0)) ceiling))
          (max prior (or floor 0))))
  [window
   (cond (nil? window) "unknown"
         operator "configured"
         (or floor ceiling) "learned"
         "default")
   floor])

# --- the measured prompt
#
# chars/4 (provider/estimate-tokens) is not what the server counts.  Every
# round it answers reports the prompt as it counted it, and that count over
# the estimate of the same request is the ratio the next request's estimate
# is scaled by.  Each observation is clamped into estimate-ratio-bounds and
# blended into the standing ratio, the model's first taken whole; in the
# process only, as upstream keeps it: the window is a fact, the estimator's
# error a parameter measured again every round.

(def estimate-ratio-bounds
  "The least and the most one round's measured/estimated ratio is believed."
  [0.5 4.0])

(def estimate-blend "The weight a round's clamped ratio carries against the standing one." 0.5)

(def- calibration @{})

(defn estimate-ratio
  "The measured/estimated prompt ratio for PROVIDER's MODEL, 1 until observed."
  [provider model]
  (or (get calibration (string provider "/" model)) 1))

(defn observe-estimate
  "Fold one round's MEASURED prompt tokens over its ESTIMATED count into
  PROVIDER's MODEL ratio.  Returns the ratio now standing, or nil when the
  counts measure nothing."
  [provider model estimated measured]
  (when (and (string? provider) (string? model) (number? estimated) (pos? estimated)
             (number? measured) (pos? measured))
    (def key (string provider "/" model))
    (def [lo hi] estimate-ratio-bounds)
    (def observed (max lo (min hi (/ measured estimated))))
    (def standing (calibration key))
    (put calibration key (if standing (+ (* estimate-blend observed) (* (- 1 estimate-blend) standing)) observed))))

(defn forget-estimate
  "Drop PROVIDER's MODEL ratio: its estimates read chars/4 again."
  [provider model]
  (put calibration (string provider "/" model) nil))

(defn request-estimate
  "The calibrated estimate of a request for target T carrying SYSTEM,
  MESSAGES and TOOLS: provider/estimate-tokens scaled by T's ratio."
  [t system messages tools]
  (math/round (* (estimate-ratio (get t "provider") (get t "model"))
                 (estimate-tokens system messages tools))))


(defn effective-window
  "The window target T is held to: the belief over the open store (or ST),
  nil when no source knows it (upstream's effective-context-budget)."
  [t &opt st]
  ((window-view (or st (organism/store)) t) 0))

# --- the provider's verdict

(def overflow-needles
  "What a 400's detail says when the request was over the model's window."
  ["context" "prompt is too long" "input token count"])

(defn overflow-error?
  "Whether provider error ERR (a {:provider-error :status} table) is the
  provider's context rejection: a 413, or a 400 (or an in-stream error
  with no status) whose detail names one of overflow-needles."
  [err]
  (when (dictionary? err)
    (def status (err :status))
    (def detail (string/ascii-lower (string (or (err :provider-error) ""))))
    (or (= status 413)
        (and (or (= status 400) (and (nil? status) (not (err :transport)))) (err :provider-error)
             (truthy? (some |(string/find $ detail) overflow-needles))))))

(def min-usable-output-tokens "The smallest window-derived output cap worth sending." 512)
(def output-safety-tokens "Headroom the shrink-to-fit leaves under the window." 4096)

(defn output-room
  "[CAP SHRUNK]: the max_tokens a request for target T with SYSTEM, MESSAGES
  and TOOLS should carry. The operator's ceiling first (T's \"max-tokens\",
  a side call's own, else NODECODE_MAX_TOKENS); else the model's output
  limit shrunk to what its window holds above the estimated prompt and 4096
  tokens of headroom; nil when neither is known. SHRUNK is true only when
  the window, not the model's own limit, set CAP."
  [t &opt system messages tools raw]
  (if-let [configured (or (t "max-tokens") ((controls) :max-tokens))]
    [configured false]
    # The window rides the learned belief and the estimate the calibration
    # ratio (RAW, chars/4 alone): the numbers eviction reads.
    (let [c (capability (t "provider") (t "model"))
          out (c :output)
          ctx (try (effective-window t) ([_] (c :context)))]
      (if (and out ctx)
        (let [est (if raw (estimate-tokens system messages tools) (request-estimate t system messages tools))
              available (max 0 (- ctx est output-safety-tokens))]
          (if (< available out) [available true] [out false]))
        [out false]))))

(defn forget-calibration-filling-window
  "When the request for T leaves an answer room at its own chars/4 estimate,
  so only the measured ratio scaling it up fills the window, forget that
  ratio and return it; else nil.  A ratio is measured again only after a
  round the server answered, and a refused round is never answered."
  [t system messages tools]
  (def ratio (estimate-ratio (t "provider") (t "model")))
  (when (and (nil? (or (t "max-tokens") ((controls) :max-tokens))) (> ratio 1))
    (def [cap shrunk] (output-room t system messages tools true))
    (when (or (not shrunk) (and (number? cap) (>= cap min-usable-output-tokens)))
      (forget-estimate (t "provider") (t "model"))
      ratio)))

(defn output-cap
  "The max_tokens the request for target T sends (OUTPUT-ROOM's cap), or
  nil when its dialect sends none for want of a number; anthropic's wire
  requires one, and falls back to 32000."
  [t &opt system messages tools]
  (def [cap] (output-room t system messages tools))
  (if (= "anthropic" (get-in t ["spec" "sdk"])) (or cap 32000) cap))

(defn no-output-room
  "The refusal a request for T leaves no room to answer in, or nil: a
  shrink-to-fit cap under 512 tokens. Refused before it is sent, as a
  request filling the window could only answer with an empty length cut."
  [t system messages tools]
  (def [cap shrunk] (output-room t system messages tools))
  (when (and shrunk (< cap min-usable-output-tokens))
    (def est (request-estimate t system messages tools))
    (def window (try (effective-window t) ([_] ((capability (t "provider") (t "model")) :context))))
    {:provider-error (string "this request leaves " (util/plural cap "token") " for output: "
                             (util/grouped est) " estimated prompt tokens against a " (util/grouped (or window 0))
                             "-token context window, and an answer needs " min-usable-output-tokens)
     :retryable false :no-output-room true}))

(def length-finishes "The stop reasons that say the output was cut at a length." ["max_tokens" "length" "MAX_TOKENS"])

# Adaptive thinking: a model whose declared ladder reaches above high
# decides how much to think, and the request names only the effort; others
# spend a budget.  The adaptive models disagree on how a request turns
# thinking off: most take {"type": "disabled"}, some refuse it and take
# {"type": "between_tools"}, some always think and refuse both (a 400).
# Anthropic's Models API declares what each takes
# (capabilities.thinking.types), so a request about to take thinking off
# asks it first, once per endpoint and model -- the hermetic posture (no
# listing cache) dials nothing.  An endpoint declaring nothing (a relay with
# no Models API) is sent "disabled", and its 400 is the declaration
# instead: the refusal names what the model takes, that is kept as if the
# endpoint had declared it, and the round goes again.

(def- anthropic-thinking-types
  "[MODELS-URL MODEL] -> the thinking types the endpoint declares MODEL
  takes, or a refusal from it named; :undeclared when its answer declared
  none."
  @{})

(defn- adaptive? [levels]
  (truthy? (some |(> (or (effort-rank $) -1) (effort-rank "high")) (or levels []))))

(defn anthropic-models-url
  "The Models API beside T's Messages endpoint, or nil when the endpoint is
  no .../messages URL."
  [t]
  (def e (endpoint (t "spec") "/messages"))
  (when (string/has-suffix? "/messages" e)
    (string (string/slice e 0 (- (length e) (length "/messages"))) "/models")))

(defn- thinking-types-key [t]
  [(or (anthropic-models-url t) (get-in t ["spec" "base_url"])) (t "model")])

(defn- fetch-anthropic-thinking-types
  "[TYPES DEFINITE]: the thinking types GET URL/<model> declares T's model
  takes (nil when it declares none), and whether that answer is the
  endpoint's own to keep. A refusal is its answer too; a timeout, a 408, a
  429 or a 5xx is not, and the next request asks again."
  [t url]
  (def model (util/percent-encode (t "model")))
  (def proxy (let [p (get-in t ["spec" "proxy"])] (unless (util/blank? p) (string/trim p))))
  (def resp (try (listing-get (string url "/" model) (auth-headers "anthropic" (t "key")) proxy) ([_] nil)))
  (def status (get resp :status))
  (cond
    (nil? status) [nil false]
    (<= 200 status 299)
    (let [d (try (json/decode (resp :body)) ([_] nil))
          types (when (dictionary? d) (get-in d ["capabilities" "thinking" "types"]))]
      [(when (dictionary? types)
         (let [names (sort (seq [[k v] :pairs types :when (and (dictionary? v) (= true (v "supported")))] k))]
           (unless (empty? names) names)))
       true])
    [nil (and (<= 400 status 499) (not (index-of status [408 429])))]))

(defn- anthropic-thinking-types-of
  "The thinking types T's endpoint declares its model takes, or nil when it
  declares none or was never asked. FETCH asks it when no answer is kept."
  [t &opt fetch]
  (def k (thinking-types-key t))
  (def kept (get anthropic-thinking-types k))
  (def url (anthropic-models-url t))
  (cond
    kept (when (indexed? kept) kept)
    (and fetch url (provider-models-path))
    (let [[types definite] (fetch-anthropic-thinking-types t url)]
      (when definite (put anthropic-thinking-types k (or types :undeclared)))
      types)))

(defn- anthropic-thinking-off [t]
  (def types (anthropic-thinking-types-of t))
  (cond (or (nil? types) (index-of "disabled" types)) "disabled"
        (index-of "between_tools" types) "between_tools"))

(defn- lowest-effort [levels]
  (def rungs (filter |(pos? (or (effort-rank $) 0)) (or levels [])))
  (unless (empty? rungs) (first (sort-by effort-rank rungs))))

(defn admitted-effort
  "EFFORT as LEVELS (a model's declared rungs) admit it: itself when listed
  or when nothing is, else the weakest listed rung above it, else the
  strongest -- so the side work's `minimal' reaches a model whose lightest
  rung is low as low."
  [effort levels]
  (def rungs (sort-by effort-rank (filter |(and (not= "off" $) (effort-rank $)) (or levels []))))
  (cond (empty? rungs) effort
        (index-of effort rungs) effort
        (or (find |(> (effort-rank $) (or (effort-rank effort) -1)) rungs) (last rungs))))

(defn- thinking-on? [effort] (and (string? effort) (not= "off" (string/ascii-lower effort))))

(defn learn-thinking-refusal
  "When failure V is T's adaptive model refusing the spelling its request
  took thinking off with (a 400 naming thinking types), keep what it says
  the model takes and answer the words for what the next request does
  instead; nil for any other failure."
  [t v]
  (def levels ((capability (t "provider") (t "model")) :efforts))
  (def sent (and (= "anthropic" (get-in t ["spec" "sdk"])) (adaptive? levels)
                 (not (thinking-on? (t "effort"))) (anthropic-thinking-off t)))
  (when (and sent (= 400 (v :status)))
    (def named (distinct (peg/match ~(any (+ (* (+ "thinking.type." (* "\"type\"" (any " ") ":" (any " ") "\""))
                                               (<- (+ "adaptive" "between_tools" "disabled" "enabled")))
                                            1))
                                    (or (v :provider-error) ""))))
    (when (index-of sent named)
      (def k (thinking-types-key t))
      (def instead (filter |(not= sent $) named))
      (def known (or (anthropic-thinking-types-of t) ["adaptive" "between_tools" "disabled" "enabled"]))
      (put anthropic-thinking-types k (distinct ["adaptive" ;(if (empty? instead) (filter |(not= sent $) known) instead)]))
      (def off (anthropic-thinking-off t))
      (cond (= off sent) nil
            off (string "this model turns thinking off with " off)
            (string "this model always thinks, so it runs at effort " (lowest-effort levels))))))

(defn anthropic-cache-policy
  "The cache TTLs a request of SESSION places, from the anthropic_cache
  section: {:static :conversation}, each \"5m\" or \"1h\". room_ttl covers
  both in a channel's sessions when set. A section that refuses
  (conversation_ttl 1h without static_ttl 1h) reads as its defaults."
  [&opt session]
  (def c (or (config/get-in ["anthropic_cache"]) {}))
  (defn ttl [k] (let [v (get c k)] (when (index-of v ["5m" "1h"]) v)))
  (def static (or (ttl "static_ttl") "5m"))
  (def conversation (or (ttl "conversation_ttl") "5m"))
  (def room (ttl "room_ttl"))
  (def channel (and room session
                    (try (= "channel" (get (store/session (organism/store) session) "kind")) ([_] false))))
  (cond channel {:static room :conversation room}
        (and (= conversation "1h") (not= static "1h")) {:static "5m" :conversation "5m"}
        {:static static :conversation conversation}))

(defn- apply-cache-breakpoints
  "Place at most four cache_control breakpoints on BODY per POLICY, in
  upstream's spend order, ENDS the wire positions [message block] of the
  last message of the turn ahead of the live one and of the turn before
  that. Returns the anthropic-beta values the TTLs need."
  [body policy ends]
  (def betas @[])
  (var remaining 4)
  (def conversation (policy :conversation))
  (def static (if (= conversation "1h") "1h" (policy :static)))
  (def messages (body "messages"))
  (def [pre-turn earlier] ends)
  (defn content [i] (when (and i (< -1 i (length messages))) ((messages i) "content")))
  (defn spend [ttl blocks &opt at]
    (def at (if (nil? at) (when blocks (dec (length blocks))) at))
    (when (and ttl (pos? remaining) blocks at (< -1 at (length blocks)))
      (def b (blocks at))
      (unless (b "cache_control")
        (def hour (= ttl "1h"))
        (when (and hour (not (index-of "extended-cache-ttl-2025-04-11" betas)))
          (array/push betas "extended-cache-ttl-2025-04-11"))
        (put blocks at (merge b {"cache_control" (if hour {"type" "ephemeral" "ttl" "1h"} {"type" "ephemeral"})}))
        (-- remaining))))
  (defn spend-end [e] (when e (spend conversation (content (e 0)) (e 1))))
  (def previous-round
    (do (var i (- (length messages) 2)) (var found nil)
      (while (and (nil? found) (>= i 0))
        (when (= "user" ((messages i) "role")) (set found i))
        (-- i))
      found))
  (spend conversation (content (dec (length messages))))
  (if pre-turn
    (do (spend-end pre-turn)
      (spend static (body "system"))
      (when (and previous-round
                 (or (> previous-round (pre-turn 0))
                     (and (= previous-round (pre-turn 0))
                          (> (length (content previous-round)) (inc (pre-turn 1))))))
        (spend conversation (content previous-round)))
      (spend-end earlier)
      (spend conversation (content previous-round))
      (spend static (body "tools")))
    (do (spend conversation (content previous-round))
      (spend static (body "system"))
      (spend static (body "tools"))))
  betas)

# The prefix a thinking block is bound to.  The adaptive models sign each
# thinking block against the conversation that produced it: provider and
# model, the system prompt, the tools as a set, every block ahead of it
# (the thinking that replayed included).  A request whose prefix changed
# behind a replayed block is refused (400 "Invalid signature in thinking
# block"); an eviction, another pinned section, another tool, a failover to
# another provider serving the model all change it.  So the request digests
# its prefix, the reply's signed blocks carry the digest
# ("reasoning_prefix"), and a block replays only while the prefix ahead of
# its message still digests the same; a changed one sheds every block behind
# the change.  Budget thinking binds nothing and replays every signed block.

(defn anthropic-prefix
  "PREFIX, the digest of a request up to here, extended by ITEM: a string
  as itself, a block or a tool declaration as its JSON."
  [prefix item]
  (util/sha256-hex (string prefix (if (string? item) item (json/encode item)))))

(defn anthropic-frame-prefix
  "The digest an adaptive request's messages extend: PROVIDER, MODEL,
  SYSTEM, then the TOOLS declarations by name (their order is no change)."
  [provider model system tools]
  (reduce anthropic-prefix
          (anthropic-prefix (anthropic-prefix (anthropic-prefix "" (or provider "")) (or model "")) (or system ""))
          (sort-by |(or ($ "name") "") (array ;(or tools [])))))

(defn anthropic-request [system messages tools t]
  (def spec (t "spec"))
  (def ctl (controls))
  (def msgs @[])
  (def levels ((capability (t "provider") (t "model")) :efforts))
  (def adaptive (adaptive? levels))
  (def wire-tools (unless (empty? tools)
                    (map (fn [x] @{"name" (x "name") "description" (x "description") "input_schema" (x "input_schema")}) tools)))
  (var prefix (when adaptive (anthropic-frame-prefix (t "provider") (t "model") system wire-tools)))
  (var role-before nil)
  # The turns ahead of the live one: a turn opens at a user message; the
  # live turn at the newest, the one before it at the one before that.
  (def openings (seq [[i m] :pairs messages :when (= "user" (m "role"))] i))
  (def live (last openings))
  (def before (when (> (length openings) 1) (openings (- (length openings) 2))))
  (def end-at @{})
  (eachp [i m] messages
    (def role (if (= "assistant" (m "role")) "assistant" "user"))
    (def bound (when prefix (some |($ "reasoning_prefix") (m "content"))))
    (def replay (or (nil? prefix) (= prefix bound)))
    (def content (filter identity (map |(anthropic-content $ replay) (m "content"))))
    (when (and prefix (not (empty? content)))
      (unless (= role role-before) (set prefix (anthropic-prefix prefix role)))
      (each b content (set prefix (anthropic-prefix prefix b))))
    (unless (empty? content) (set role-before role))
    (unless (empty? content)
      (if (and (not (empty? msgs)) (= role ((last msgs) "role")))
        (array/concat ((last msgs) "content") content)
        (array/push msgs @{"role" role "content" (array ;content)})))
    (when (and (not (empty? msgs)) (or (= i (and live (pos? live) (dec live))) (= i (and before (pos? before) (dec before)))))
      (put end-at i [(dec (length msgs)) (dec (length ((last msgs) "content")))])))
  (def max-tokens (output-cap t system messages tools))
  (def effort (t "effort"))
  (def thinking (thinking-on? effort))
  # A request about to take thinking off first learns how its model spells that.
  (when (and adaptive (not thinking)) (anthropic-thinking-types-of t true))
  (def off (when (and adaptive (not thinking)) (anthropic-thinking-off t)))
  (def adaptive-effort (when adaptive (if thinking (admitted-effort effort levels) (when (nil? off) (lowest-effort levels)))))
  # 1024 tokens of answer headroom inside max_tokens, and 1024 the wire's minimum budget
  (def tier (when (and (not adaptive) thinking) (get thinking-budgets (clamp-effort effort "high"))))
  (def budget (when tier (let [b (min tier (max 0 (- max-tokens 1024)))] (when (>= b 1024) b))))
  (def choice (when (and (not (empty? tools)) (ctl :tool-choice))
                ({"auto" "auto" "required" "any" "any" "any" "none" "none"} (string/ascii-lower (ctl :tool-choice)))))
  (def sampling (not (or budget adaptive-effort)))
  (def body @{"model" (t "model")
              "max_tokens" max-tokens
              "system" @[@{"type" "text" "text" system}]
              "messages" msgs
              "stream" true})
  (when wire-tools (put body "tools" wire-tools))
  (when choice (put body "tool_choice" {"type" choice}))
  (cond adaptive-effort (do (put body "thinking" {"type" "adaptive" "display" "summarized"})
                          (put body "output_config" {"effort" adaptive-effort}))
        off (put body "thinking" {"type" off})
        budget (put body "thinking" {"type" "enabled" "budget_tokens" budget}))
  (when sampling
    (when (ctl :temperature) (put body "temperature" (ctl :temperature)))
    (when (ctl :top-p) (put body "top_p" (ctl :top-p))))
  # Prompt caching: tools -> system -> messages, at most four breakpoints.
  (def betas (apply-cache-breakpoints body (anthropic-cache-policy (t "session"))
                                      [(when (and live (pos? live)) (end-at (dec live)))
                                       (when (and before (pos? before)) (end-at (dec before)))]))
  {:url (endpoint spec "/messages")
   :headers (merge {"content-type" "application/json"
                    "anthropic-version" "2023-06-01"
                    "x-api-key" (t "key")}
                   (if (empty? betas) {} {"anthropic-beta" (string/join betas ",")})
                   (or (spec "headers") {}))
   :body (json/encode body)
   :reasoning-prefix prefix})

(defn anthropic-folder [on-delta]
  (def blocks @{})
  (def partial-json @{})
  (def usage @{})
  (var stop nil)
  (var err nil)
  (defn counted []
    {"input_tokens" (or (usage "input_tokens") 0)
     "output_tokens" (or (usage "output_tokens") 0)
     "cache_read" (or (usage "cache_read_input_tokens") 0)
     "cache_write" (or (usage "cache_creation_input_tokens") 0)})
  # The counts so far ride a usage delta: a round cut off mid-answer is
  # billed for its prompt all the same (turn.janet's keep-partial-usage).
  (defn note-usage [u]
    (merge-into usage (or u {}))
    (on-delta {"kind" "usage" "usage" (counted)}))
  {:on-event
   (fn [e]
     (def d (try (json/decode (e :data)) ([_] nil)))
     (when d
       (case (d "type")
         "message_start" (note-usage (get-in d ["message" "usage"]))
         "content_block_start"
         (let [i (d "index") cb (d "content_block")]
           (put blocks i
                (case (cb "type")
                  "text" @{"type" "text" "text" (or (cb "text") "")}
                  "thinking" @{"type" "thinking" "text" (or (cb "thinking") "")}
                  "redacted_thinking" @{"type" "opaque" "dialect" "anthropic" "item" cb}
                  "tool_use" (do (put partial-json i @"")
                               (on-delta {"kind" "tool_call" "index" i "name" (cb "name") "id" (cb "id")})
                               @{"type" "tool_call" "id" (cb "id") "name" (cb "name") "input" @{}})
                  @{"type" "opaque" "dialect" "anthropic" "item" cb})))
         "content_block_delta"
         (let [i (d "index") delta (d "delta") b (blocks i)]
           (when b
             (case (delta "type")
               "text_delta" (do (put b "text" (string (b "text") (delta "text")))
                              (on-delta {"kind" "text" "index" i "text" (delta "text")}))
               "thinking_delta" (do (put b "text" (string (b "text") (delta "thinking")))
                                  (on-delta {"kind" "thinking" "index" i "text" (delta "thinking")}))
               "signature_delta" (put b "signature" (string (or (b "signature") "") (delta "signature")))
               "input_json_delta" (do (buffer/push (partial-json i) (delta "partial_json"))
                                    (on-delta {"kind" "tool_input" "index" i "text" (delta "partial_json")}))
               nil)))
         "content_block_stop"
         (let [i (d "index")]
           (when-let [pj (partial-json i)]
             (put (blocks i) "input" (if (empty? pj) @{} (json/decode pj)))))
         "message_delta"
         (do (when-let [sr (get-in d ["delta" "stop_reason"])] (set stop sr))
           (note-usage (d "usage")))
         # The end said with no reason given is an end all the same.
         "message_stop" (unless stop (set stop "end_turn"))
         "error" (set err (or (get-in d ["error" "message"]) (e :data)))
         nil)))
   :result
   (fn []
     (when err (error {:provider-error err :retryable (truthy? (string/find "overloaded" (string/ascii-lower err)))}))
     {"content" (map |(blocks $) (sort (keys blocks)))
      "stop_reason" stop
      "usage" (counted)})})

# ---------------------------------------------------- openai completions

(defn on-domain?
  "Whether URL's host is DOMAIN or a name under it."
  [url domain]
  (def host (string/ascii-lower (or (try ((http/parse-url (or url "")) :host) ([_] nil)) "")))
  (or (= host domain) (string/has-suffix? (string "." domain) host)))

(defn attribution-headers
  "The app-attribution headers URL's host reads, each unless HEADERS (the
  provider's own) sets it: OpenRouter credits a request's tokens to the app
  its HTTP-Referer names. Any other host gets none."
  [url &opt headers]
  (if (on-domain? url "openrouter.ai")
    (let [own (map string/ascii-lower (keys (or headers {})))]
      (tabseq [[k v] :in [["HTTP-Referer" "https://nodecode.ai"] ["X-OpenRouter-Title" "NODECODE"]
                          ["X-OpenRouter-Categories" "cli-agent,personal-agent"]]
               :unless (index-of (string/ascii-lower k) own)]
        k v))
    {}))

(defn thinking-mode-model?
  "Whether MODEL's family thinks as endpoint configuration, whatever the
  request asks, and so wants reasoning on every assistant message it is
  shown: DeepSeek, and Kimi's thinking models."
  [model]
  (def id (string/ascii-lower (or model "")))
  (truthy? (or (string/find "deepseek" id)
               (and (string/find "kimi" id) (string/find "thinking" id)))))

(defn- reasoning-of
  "The reasoning_content an assistant message's blocks carry: its thinking
  text joined, or nil when it has no thinking block."
  [blocks]
  (def ts (seq [b :in blocks :when (= "thinking" (b "type"))] (or (b "text") "")))
  (unless (empty? ts) (string/join ts "")))

(defn completions-reasoning
  "What becomes of assistant reasoning on target T's chat wire for MESSAGES:
  :backfill (every assistant message carries reasoning_content, \"\" where
  none streamed -- a thinking-mode model, or a history that already carries
  some), :carry (passed on where present), or nil (dropped: Mistral's schema
  refuses a field it does not name, 422 extra_forbidden)."
  [t messages]
  (def spec (t "spec"))
  (cond
    (on-domain? (endpoint spec "/chat/completions") "mistral.ai") nil
    (or (thinking-mode-model? (t "model"))
        (some |(and (= "assistant" ($ "role")) (reasoning-of ($ "content"))) messages)) :backfill
    :carry))

(defn- empty-user-message?
  "Whether user message M goes on the chat wire with nothing in it: a strict
  endpoint refuses the whole request for one (Moonshot's 400)."
  [m]
  (not (some |(or (= "image" ($ "type")) (not (empty? (or ($ "text") "")))) (m "content"))))

(defn completions-request [system messages tools t]
  (def spec (t "spec"))
  (def msgs @[@{"role" "system" "content" system}])
  (def reasoning (completions-reasoning t messages))
  (each m messages
    (case (m "role")
      "user" (unless (empty-user-message? m)
               (array/push msgs @{"role" "user"
                                  "content" (seq [b :in (m "content")]
                                              (if (= "image" (b "type"))
                                                {"type" "image_url" "image_url" {"url" (data-url b)}}
                                                {"type" "text" "text" (or (b "text") "")}))}))
      "assistant" (let [calls (seq [b :in (m "content") :when (= "tool_call" (b "type"))]
                                {"id" (b "id") "type" "function"
                                 "function" {"name" (b "name") "arguments" (json/encode (or (b "input") @{}))}})
                        msg @{"role" "assistant" "content" (util/text-of-blocks (m "content"))}
                        rc (when reasoning (reasoning-of (m "content")))]
                    (unless (empty? calls) (put msg "tool_calls" calls))
                    # Thinking-mode endpoints refuse the next request unless
                    # each assistant message carries its reasoning back.
                    (cond rc (put msg "reasoning_content" rc)
                          (= reasoning :backfill) (put msg "reasoning_content" ""))
                    (array/push msgs msg))
      "tool" (each b (m "content")
               (array/push msgs @{"role" "tool" "tool_call_id" (b "id") "content" (or (b "text") "")}))))
  (def ctl (controls))
  (def body @{"model" (t "model") "messages" msgs "stream" true
              "stream_options" {"include_usage" true}})
  (unless (empty? tools)
    (put body "tools" (map (fn [x] {"type" "function"
                                    "function" {"name" (x "name") "description" (x "description")
                                                "parameters" (x "input_schema")}}) tools))
    (when (ctl :tool-choice) (put body "tool_choice" (ctl :tool-choice))))
  (when (ctl :temperature) (put body "temperature" (ctl :temperature)))
  (when (ctl :top-p) (put body "top_p" (ctl :top-p)))
  (when-let [cap (output-cap t system messages tools)] (put body "max_tokens" cap))
  (def effort (t "effort"))
  (def cap (capability (t "provider") (t "model")))
  # A model that declares its rungs (models[].reasoning_options, the
  # catalog) is sent its own; else only a spec marked "reasoning" is sent one.
  (when (and effort (not= effort "off") (or (spec "reasoning") (cap :efforts) (cap :reasoning)))
    (put body "reasoning_effort"
         (if (or (index-of effort (or (cap :efforts) [])) (and (cap :reasoning) (nil? (cap :efforts))))
           effort
           (case effort "xhigh" "high" "max" "high" effort))))
  {:url (endpoint spec "/chat/completions")
   :headers (merge {"content-type" "application/json" "authorization" (string "Bearer " (t "key"))}
                   (or (spec "headers") {}))
   :body (json/encode body)})

(defn completions-folder [on-delta]
  (def text @"")
  (def reasoning @"")
  (var reasoning-seen false)
  (def calls @{})
  (def usage @{})
  (var stop nil)
  {:on-event
   (fn [e]
     # The end said with no reason given (some servers send no
     # finish_reason) is an end all the same.
     (when (and (= (e :data) "[DONE]") (nil? stop)) (set stop "stop"))
     (unless (= (e :data) "[DONE]")
       (def d (try (json/decode (e :data)) ([_] nil)))
       (when d
         (when-let [u (d "usage")] (merge-into usage u))
         (when-let [err (d "error")] (error {:provider-error (or (err "message") (json/encode err)) :retryable false}))
         (each ch (or (d "choices") [])
           (def delta (or (ch "delta") {}))
           (defn think [r] (buffer/push reasoning r) (on-delta {"kind" "thinking" "index" 0 "text" r}))
           (defn say [c] (buffer/push text c) (on-delta {"kind" "text" "index" 0 "text" c}))
           (def c (delta "content"))
           (cond
             (string? c) (say c)
             # Mistral streams a reasoning model's content as typed chunks:
             # a thinking chunk (its trace a string or a list of text
             # chunks), then text chunks.
             (indexed? c)
             (each ch c
               (when (dictionary? ch)
                 (def th (ch "thinking"))
                 (case (ch "type")
                   "thinking" (do (set reasoning-seen true)
                                (cond (string? th) (think th)
                                      (indexed? th) (each i th (when (and (dictionary? i) (string? (i "text"))) (think (i "text"))))))
                   "text" (when (string? (ch "text")) (say (ch "text")))))))
           # The trace under whichever key the endpoint uses (llama.cpp
           # reasoning_content, vLLM reasoning), the first non-empty one;
           # kept even when empty: the key's presence is what a thinking
           # endpoint checks on replay.
           (def rfs (seq [k :in ["reasoning_content" "reasoning" "reasoning_text"] :when (string? (delta k))] (delta k)))
           (unless (empty? rfs)
             (set reasoning-seen true)
             (when-let [r (find |(not (empty? $)) rfs)] (think r)))
           (each tc (or (delta "tool_calls") [])
             (def i (or (tc "index") 0))
             (unless (calls i) (put calls i @{"id" nil "name" "" "args" @""}))
             (def c (calls i))
             (when (tc "id") (put c "id" (tc "id")))
             (when-let [f (tc "function")]
               (when (f "name")
                 (put c "name" (string (c "name") (f "name")))
                 (on-delta {"kind" "tool_call" "index" (inc i) "name" (f "name")}))
               (when (f "arguments") (buffer/push (c "args") (f "arguments"))
                 (on-delta {"kind" "tool_input" "index" (inc i) "text" (f "arguments")}))))
           (when (ch "finish_reason") (set stop (ch "finish_reason")))))))
   :result
   (fn []
     (def content @[])
     (when (or reasoning-seen (not (empty? reasoning))) (array/push content @{"type" "thinking" "text" (string reasoning)}))
     (unless (empty? text) (array/push content @{"type" "text" "text" (string text)}))
     (each i (sort (keys calls))
       (def c (calls i))
       (array/push content @{"type" "tool_call" "id" (or (c "id") (util/random-id "call_" 12))
                             "name" (c "name")
                             "input" (if (empty? (c "args")) @{} (json/decode (c "args")))}))
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or (usage "prompt_tokens") 0) "output_tokens" (or (usage "completion_tokens") 0)
               "cache_read" (or (get-in usage ["prompt_tokens_details" "cached_tokens"]) 0) "cache_write" 0}})})

# ----------------------------------------------------- openai responses

(defn responses-request [system messages tools t]
  (def spec (t "spec"))
  (def input @[])
  (each m messages
    (case (m "role")
      "user" (array/push input {"role" "user"
                                "content" (seq [b :in (m "content")]
                                            (if (= "image" (b "type"))
                                              {"type" "input_image" "image_url" (data-url b)}
                                              {"type" "input_text" "text" (or (b "text") "")}))})
      "assistant" (each b (m "content")
                    (case (b "type")
                      "text" (array/push input {"role" "assistant" "content" [{"type" "output_text" "text" (b "text")}]})
                      "tool_call" (array/push input {"type" "function_call" "call_id" (b "id") "name" (b "name")
                                                     "arguments" (json/encode (or (b "input") @{}))})
                      "opaque" (when (= "openai-responses" (b "dialect")) (array/push input (b "item")))
                      nil))
      "tool" (each b (m "content")
               (array/push input {"type" "function_call_output" "call_id" (b "id") "output" (or (b "text") "")}))))
  (def ctl (controls))
  (def body @{"model" (t "model") "instructions" system "input" input "stream" true "store" false})
  (unless (empty? tools)
    (put body "tools" (map (fn [x] {"type" "function" "name" (x "name") "description" (x "description")
                                    "parameters" (x "input_schema")}) tools))
    (when (ctl :tool-choice) (put body "tool_choice" (ctl :tool-choice))))
  # Off is an explicit disable the Responses API spells "none"; only no
  # effort at all leaves the control absent.
  (def effort (let [e (t "effort")] (if (= e "off") "none" e)))
  (def reasoning (and (string? effort) (not= effort "none")))
  (when (and (ctl :temperature) (not reasoning)) (put body "temperature" (ctl :temperature)))
  (when-let [cap (output-cap t system messages tools)] (put body "max_output_tokens" cap))
  (def summary (let [asked (spec "reasoning_summary")]
                 (cond (nil? asked) "auto"
                       (index-of (string/ascii-lower (string asked)) ["off" "none" "false"]) nil
                       asked)))
  (when effort
    (put body "reasoning" (merge {"effort" effort} (if (and reasoning summary) {"summary" summary} {}))))
  (when reasoning (put body "include" ["reasoning.encrypted_content"]))
  {:url (endpoint spec "/responses")
   :headers (merge {"content-type" "application/json" "authorization" (string "Bearer " (t "key"))}
                   (or (spec "headers") {}))
   :body (json/encode body)})

(defn responses-folder [on-delta]
  (def items @[])
  (def texts @{})
  (def args @{})
  (def usage @{})
  (var stop nil)
  {:on-event
   (fn [e]
     (def d (try (json/decode (e :data)) ([_] nil)))
     (when d
       (case (d "type")
         "response.output_text.delta"
         (let [k (or (d "item_id") "text")]
           (put texts k (string (or (texts k) "") (d "delta")))
           (on-delta {"kind" "text" "index" (or (d "output_index") 0) "text" (d "delta")}))
         "response.reasoning_summary_text.delta"
         (on-delta {"kind" "thinking" "index" (or (d "output_index") 0) "text" (d "delta")})
         "response.output_item.added"
         (let [it (d "item")]
           (when (= "function_call" (it "type"))
             (on-delta {"kind" "tool_call" "index" (d "output_index") "name" (it "name") "id" (it "call_id")})))
         "response.function_call_arguments.delta"
         (on-delta {"kind" "tool_input" "index" (d "output_index") "text" (d "delta")})
         "response.output_item.done" (array/push items [(d "output_index") (d "item")])
         "response.completed"
         (let [r (d "response")]
           (merge-into usage (or (r "usage") {}))
           (set stop (or (r "status") "completed")))
         # Cut short: by the output cap, or by the filter, as its details say.
         "response.incomplete"
         (let [r (or (d "response") {})]
           (merge-into usage (or (r "usage") {}))
           (set stop (or (get-in r ["incomplete_details" "reason"]) "incomplete")))
         "response.failed" (error {:provider-error (or (get-in d ["response" "error" "message"]) "response failed") :retryable true})
         "error" (error {:provider-error (or (d "message") (e :data)) :retryable false})
         nil)))
   :result
   (fn []
     (def content @[])
     (each [_ it] (sort-by first items)
       (case (it "type")
         "message" (each c (or (it "content") [])
                     (when (= "output_text" (c "type")) (array/push content @{"type" "text" "text" (c "text")})))
         "function_call" (array/push content @{"type" "tool_call" "id" (it "call_id") "name" (it "name")
                                               "input" (let [a (it "arguments")] (if (util/blank? a) @{} (json/decode a)))})
         "reasoning" (array/push content @{"type" "opaque" "dialect" "openai-responses" "item" it})
         nil))
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or (usage "input_tokens") 0) "output_tokens" (or (usage "output_tokens") 0)
               "cache_read" (or (get-in usage ["input_tokens_details" "cached_tokens"]) 0) "cache_write" 0}})})

# ---------------------------------------------------------------- google

(defn google-request [system messages tools t]
  (def spec (t "spec"))
  (def contents @[])
  (each m messages
    (def role (if (= "assistant" (m "role")) "model" "user"))
    (def parts
      (seq [b :in (m "content")
            :let [p (case (b "type")
                      "text" {"text" (b "text")}
                      "image" {"inline_data" {"mime_type" (b "media_type") "data" (b "data")}}
                      "tool_call" (merge {"functionCall" {"name" (b "name") "args" (or (b "input") @{})}}
                                         (if (b "signature") {"thoughtSignature" (b "signature")} {}))
                      "tool_result" {"functionResponse" {"name" (b "name") "response" {"content" (b "text")}}}
                      nil)]
            :when p] p))
    (unless (empty? parts)
      (if (and (not (empty? contents)) (= role ((last contents) "role")))
        (array/concat ((last contents) "parts") parts)
        (array/push contents @{"role" role "parts" (array ;parts)}))))
  (def ctl (controls))
  # generationConfig is always present, even empty; topP is never sent.
  (def gc @{})
  (when (ctl :temperature) (put gc "temperature" (ctl :temperature)))
  (when-let [cap (output-cap t system messages tools)] (put gc "maxOutputTokens" cap))
  # Effort becomes a thinkingLevel, clamped at high (Gemini has no rung
  # above it); off still crosses the wire, with thoughts suppressed.
  (when-let [effort (t "effort")]
    (put gc "thinkingConfig" {"includeThoughts" (not= "off" effort) "thinkingLevel" (clamp-effort effort "high")}))
  (def body @{"contents" contents "systemInstruction" {"parts" [{"text" system}]} "generationConfig" gc})
  (unless (empty? tools)
    (put body "tools" [{"functionDeclarations"
                        (map (fn [x] {"name" (x "name") "description" (x "description")
                                      "parameters" (strip-schema (x "input_schema"))}) tools)}])
    (when-let [c (ctl :tool-choice)]
      (put body "toolConfig" {"functionCallingConfig" {"mode" (case c "none" "NONE" "required" "ANY" "AUTO")}})))
  {:url (endpoint spec (string "/models/" (t "model") ":streamGenerateContent?alt=sse"))
   :headers (merge {"content-type" "application/json" "x-goog-api-key" (t "key")} (or (spec "headers") {}))
   :body (json/encode body)})

(defn google-folder [on-delta]
  (def text @"")
  (def thought @"")
  (def calls @[])
  (def usage @{})
  (var stop nil)
  {:on-event
   (fn [e]
     (def d (try (json/decode (e :data)) ([_] nil)))
     (when d
       (when-let [err (d "error")] (error {:provider-error (or (err "message") (e :data)) :retryable false}))
       (when-let [u (d "usageMetadata")] (merge-into usage u))
       # A prompt the filter refuses is answered with no candidate at all.
       (when-let [why (and (empty? (or (d "candidates") [])) (get-in d ["promptFeedback" "blockReason"]))]
         (error {:provider-error (string "Google blocked the request (" why ")") :retryable false}))
       (each c (or (d "candidates") [])
         (when (c "finishReason") (set stop (c "finishReason")))
         (each p (or (get-in c ["content" "parts"]) [])
           (cond
             (p "functionCall")
             (let [f (p "functionCall")]
               (array/push calls @{"type" "tool_call" "id" (util/random-id "call_" 12) "name" (f "name")
                                   "input" (or (f "args") @{}) "signature" (p "thoughtSignature")})
               (on-delta {"kind" "tool_call" "index" (length calls) "name" (f "name")}))
             (and (p "text") (p "thought"))
             (do (buffer/push thought (p "text")) (on-delta {"kind" "thinking" "index" 0 "text" (p "text")}))
             (p "text")
             (do (buffer/push text (p "text")) (on-delta {"kind" "text" "index" 0 "text" (p "text")})))))))
   :result
   (fn []
     (def content @[])
     (unless (empty? thought) (array/push content @{"type" "thinking" "text" (string thought)}))
     (unless (empty? text) (array/push content @{"type" "text" "text" (string text)}))
     (array/concat content calls)
     {"content" content "stop_reason" stop
      "usage" {"input_tokens" (or (usage "promptTokenCount") 0)
               "output_tokens" (+ (or (usage "candidatesTokenCount") 0) (or (usage "thoughtsTokenCount") 0))
               "cache_read" (or (usage "cachedContentTokenCount") 0) "cache_write" 0}})})

# -------------------------------------------------------------- dialects

(def dialects
  @{"anthropic" {:request anthropic-request :folder anthropic-folder}
    "openai-completions" {:request completions-request :folder completions-folder}
    "openai-responses" {:request responses-request :folder responses-folder}
    "google" {:request google-request :folder google-folder}})

(defn register-dialect
  "Add dialect NAME: D is {:request :folder} and, for a wire of its own,
  :send. The folder's :result names a \"stop_reason\" once the provider has
  said the reply is over: one without it was cut off, and is tried again
  (stream-once)."
  [name d]
  (put dialects (string name) d))

# ------------------------------------------------------------ streaming

(defn retryable-status? [s] (or (index-of s [408 409 425 429 529]) (<= 500 s 599)))

(defn- error-text [resp]
  (def body (or (resp :body) ""))
  (def d (try (json/decode body) ([_] nil)))
  (or (and (dictionary? d) (or (get-in d ["error" "message"]) (d "message")
                               (when (indexed? d) (get-in d [0 "error" "message"]))))
      (util/truncate body 600)))

(defn stream-once
  "One request to target T, over nodecode.ai's WebSocket when it is there for
  it and HTTPS + SSE otherwise. Returns the assistant message, or raises
  {:provider-error text :status n :retryable bool :retry-after s}.
  FIRST-TOKEN-SECONDS, when given, cuts an attempt that streamed no token by
  then as a slow start (a failover candidate stands behind it); WATCH, an
  attempt watch (skip-provider-attempt), cuts it so at a skip."
  [t system messages tools on-delta &named idle-seconds total-seconds session first-token-seconds watch]
  (def spec (t "spec"))
  (def d (or (dialects (spec "sdk"))
             (error {:provider-error (string "unknown dialect " (spec "sdk")) :retryable false})))
  # A provider that signs in may rewrite the request: its address, headers
  # or body (register-provider's "prepare").
  (def req0 (let [r ((d :request) system messages tools t)]
              (if-let [f (spec "prepare")] (f r t) r)))
  # providers.<id>.proxy: an http:// or socks5:// proxy for an endpoint with
  # no direct route; the app's name for a host that ranks apps.
  (def proxy (let [p (spec "proxy")] (unless (util/blank? p) (string/trim p))))
  (def req (merge req0 {:headers (merge (req0 :headers) (attribution-headers (req0 :url) (spec "headers")))
                        :proxy proxy}))
  (var token false)
  (def folder ((d :folder) (fn [x]
                             (unless (or token (= "usage" (x "kind")))
                               (set token true) (when watch (put watch :token true)))
                             (on-delta x))))
  # The root: the fiber the event loop resumes (`try` and the deadline run
  # the stream in child fibers, and a cancel aimed at a child is lost).
  (def me (fiber/root))
  (def sent-at (util/monotonic))
  (var last-byte (util/monotonic))
  (def idle (or idle-seconds 180))
  # Set once the exchange is over: a watchdog that never ran before a send
  # raised (a cell's :send that fails at once) is not cancelled, it sees
  # this and ends.
  (var over false)
  (def watchdog
    (ev/go (fn []
             (try
               (forever
                 (ev/sleep 1)
                 (cond
                   over (break)
                   (> (- (util/monotonic) last-byte) idle)
                   (do (ev/cancel me {:provider-error (string "no bytes from the provider for " idle " seconds") :retryable true})
                     (break))
                   (and first-token-seconds (pos? first-token-seconds) (not token)
                        (>= (- (util/monotonic) sent-at) first-token-seconds))
                   (do (ev/cancel me {:provider-error (string "no first token in " first-token-seconds " s")
                                      :retryable false :slow-start true})
                     (break))
                   (and watch (watch :skip) (not token))
                   (do (ev/cancel me {:provider-error (watch :skip) :retryable false :slow-start true})
                     (break))))
               ([_] nil)))))
  (defn on-event [e] (set last-byte (util/monotonic)) ((folder :on-event) e))
  (defn ok? [r] (and (<= 200 (r :status) 299) (not (r :whole))))
  (defn send-once [req]
      (ev/with-deadline (or total-seconds 1800)
        # nodecode.ai's own API rides its WebSocket when the socket is there
        # for it (provider-websocket.janet), and HTTP otherwise.
        # A dialect with a wire of its own (a cell's: Connect, a socket)
        # sends the request itself and feeds the folder its events.
        (if-let [send (d :send)]
          (send req t on-event session)
        (if-let [r (unless proxy (provider-websocket/post (req :url) (req :body) (req :headers) session))]
          (if (r :whole)
            r
            (do (def feed (http/sse-parser on-event))
              (defer ((r :close))
                (while (def piece ((r :next))) (feed piece))
                (feed "\n\n"))
              r))
          (body-wire/post req session |(http/stream-sse $ on-event))))))
  (defer (do (set over true) (unless (= :new (fiber/status watchdog)) (ev/cancel watchdog :done)))
    (var sent req)
    (var resp (send-once req))
    # A provider may answer a refusal by asking once more, another way
    # (register-provider's "retry": an identity the account admits).
    (when-let [f (spec "retry")]
      (unless (ok? resp)
        (when-let [again (f req resp t)]
          (set sent again)
          (set resp (send-once again)))))
    (unless (ok? resp)
      (error {:provider-error (string "HTTP " (resp :status) ": " (error-text resp))
              :status (resp :status)
              :retryable (retryable-status? (resp :status))
              :retry-after (when-let [ra (get-in resp [:headers "retry-after"])] (scan-number ra))}))
    (def result ((folder :result)))
    # A stream that closed without saying the reply was over cut it off:
    # what came is no answer, however clean the close.
    (unless (result "stop_reason")
      (error {:provider-error "the connection closed before the reply was finished" :retryable true}))
    # The reply's signed and redacted thinking replays only behind the
    # prefix its request digested (anthropic-request).
    (when-let [p (req0 :reasoning-prefix)]
      (each b (or (result "content") [])
        (when (or (and (= "thinking" (b "type")) (b "signature")) (redacted-thinking? b))
          (put b "reasoning_prefix" p))))
    # The request rides out with the message: cache warming repeats it.
    (merge result {:request sent :dialect (spec "sdk") :sent-at sent-at})))

(defn normalize-error [e]
  (cond
    (and (dictionary? e) (e :provider-error)) e
    (= e registry/cancel-signal) e
    {:provider-error (string e) :retryable true :transport true}))

(def- rng (math/rng (os/cryptorand 8)))

(defn retry-delay
  "Seconds before per-scope retry number ATTEMPT (1-based) on upstream's
  curve: a Retry-After wins, capped at 60; else BASE doubling per retry,
  capped at 8 (a 503: base at least 5, cap 60), jittered by 10%."
  [attempt base &named retry-after status]
  (if (and (number? retry-after) (pos? retry-after))
    (min retry-after 60)
    (let [unavailable (= status 503)
          b (max base 0.001 (if unavailable 5 0))]
      (* (min (* b (math/pow 2 (dec attempt))) (max 8 b (if unavailable 60 0)))
         (+ 1 (/ (- (math/rng-int rng 2001) 1000) 10000))))))

(defn- scope-name
  "The wire name of failure V's retry scope, as upstream's retry facts
  spell it: a loop is the provider's contract, a failure before the
  response head the request, any other the stream."
  [v]
  (cond (= :contract (v :scope)) "provider_contract"
        (or (v :status) (v :transport)) "provider_request"
        "provider_stream"))

(defn- run-attempt
  "One attempt on target TT under its loop guard. Returns the message, or
  raises; STREAMED collects its text and reasoning, for a voided attempt,
  and when its first delta came (:first)."
  [tt system messages tools on-delta idle streamed session first-token-seconds &opt watch]
  (def guard (loop-guard/attempt-guard tt))
  (def observed
    (fn [d]
      (unless (or (streamed :first) (= "usage" (d "kind"))) (put streamed :first (util/monotonic)))
      (case (d "kind")
        "text" (buffer/push (streamed :text) (or (d "text") ""))
        "thinking" (buffer/push (streamed :reasoning) (or (d "text") "")))
      (on-delta d)
      # read last, so a loop it cuts was streamed whole
      (when guard (loop-guard/observe guard d))))
  (def v (stream-once tt system messages tools observed :idle-seconds idle :session session
                      :first-token-seconds first-token-seconds :watch watch))
  # A server that detects the loop itself stops the generation and says so
  # (vLLM's finish_reason "repetition"): the guard's failure at any level.
  (when (= "repetition" (v "stop_reason"))
    (error (loop-guard/loop-error "the server stopped it for repetition")))
  (when guard (loop-guard/observe guard :finish))
  v)

# ------------------------------------------------- stream continuation
# A stream retry is a fresh request: no lane resumes a generation.  Under
# the rerun ceiling a re-run is a blip; past it, the next attempt continues
# instead: what streamed goes back as the model's own cut-off reply, a nudge
# asks it to go on, and the round's message is the seal merged with what the
# continuation streams.

(def stream-rerun-ceiling "Seconds of streamed output past which a cut attempt is continued." 120)

(def continuation-reasoning-prompt
  "Your previous reply was cut off mid-stream after %d characters of reasoning — the connection ended, not your answer, and nothing of your final answer was sent yet. Pick your reasoning up from where it stopped without restarting or repeating it. Then write your final answer in full, self-contained from its first word, exactly as you would have had nothing been cut.")

(def continuation-reply-prompt
  "Your previous reply was cut off mid-stream after %d characters — the connection ended, not your answer. Continue exactly from where your reply left off; do not restart, and do not repeat what you already wrote.")

(defn rerun-ceiling
  "Target T's rerun ceiling in seconds: providers.<id>.stream_rerun_ceiling_seconds
  (0 disables continuation), else 120; nil when disabled."
  [t]
  (def v (get-in t ["spec" "stream_rerun_ceiling_seconds"]))
  (def c (if (and (number? v) (>= v 0)) v stream-rerun-ceiling))
  (when (pos? c) c))

(defn continuation-messages
  "MESSAGES followed by the sealed REASONING and TEXT as the assistant's own
  cut-off reply and the nudge to go on: reasoning rides as reasoning on the
  chat wire, which replays unsigned thinking, and as prose elsewhere."
  [t messages reasoning text]
  (def chat (= "openai-completions" (get-in t ["spec" "sdk"])))
  (def assistant
    (if chat
      @{"role" "assistant" "content" (array/concat (if (empty? reasoning) @[] @[@{"type" "thinking" "text" reasoning}])
                                                   (if (empty? text) @[] @[@{"type" "text" "text" text}]))}
      @{"role" "assistant" "content" @[@{"type" "text" "text" (cond (empty? reasoning) text (empty? text) reasoning
                                                                     (string reasoning "\n\n" text))}]}))
  (def nudge (if (empty? text)
               (string/format continuation-reasoning-prompt (length reasoning))
               (string/format continuation-reply-prompt (+ (length reasoning) (length text)))))
  [;messages assistant @{"role" "user" "content" @[@{"type" "text" "text" nudge}]}])

(defn- merge-continuation
  "Message V with the seal restored in front: reasoning on its own line,
  text joined bare."
  [v reasoning text]
  (if (and (empty? reasoning) (empty? text))
    v
    (let [content @[]
          prefix (if (empty? reasoning) "" (string reasoning "\n"))
          blocks (or (v "content") [])]
      (def thought (util/text-of-blocks blocks "" "thinking"))
      (def said (util/text-of-blocks blocks))
      (unless (and (empty? prefix) (empty? thought))
        (array/push content @{"type" "thinking" "text" (string prefix thought)}))
      (unless (and (empty? text) (empty? said))
        (array/push content @{"type" "text" "text" (string text said)}))
      (each b blocks (unless (index-of (b "type") ["thinking" "text"]) (array/push content b)))
      (merge v {"content" content "continued_from" {"reasoning" (length prefix) "content" (length text)}}))))

# ------------------------------------------------- image withholding
# A request carrying images that fails is re-sent at once without them, a
# note where each stood: a relay reports a refused image as the same
# failure as an outage, and the request minus its images tells the two
# apart in one attempt.  The first failure withholds them from that round
# alone; the second withholds them for good (this port keeps images in the
# log, so "for good" is the rest of the session's process, not the turn).

(def- refused-images @{})   # session -> @{image-data true}
(def- image-failures @{})   # session -> count

(defn withheld-images-note
  "The text that stands where COUNT images stood in the request failure V
  (on T) failed; LATCHED, the second such failure, says they are withheld
  for good."
  [t v count latched]
  (def one (= 1 count))
  (def detail (util/truncate (string/replace-all "\n" " " (or (v :provider-error) "")) 200))
  (string "[" count " image" (if one "" "s") " withheld" (if latched "" " from this request") ": "
          (t "provider") " " (t "model") " did not accept the request that carried " (if one "it" "them")
          (if (v :status) (string " (status " (v :status) ")") "")
          (if (empty? detail) "" (string ": " detail))
          (if latched ", the second this turn to carry images and fail" "")
          ". The request was sent again without " (if one "it" "them") ". "
          (if latched
            "This model may read text only here: work from the file another way, its text, its dimensions, a DOM or OCR, or (select-model ...) one whose input includes image and look again."
            (string "The failure may have nothing to do with images, so the next request carries " (if one "it" "them")
                    " again; only a second failed request carrying this turn's images withholds them for the rest of the turn."))
          "]"))

(defn- image-count [messages]
  (sum (seq [m :in messages] (count |(= "image" ($ "type")) (or (m "content") [])))))

(defn- without-images
  "MESSAGES with each image block WANTED? picks replaced by NOTE-FN's text
  for the count of them in its message. => [messages count]."
  [messages wanted? note-fn]
  (var n 0)
  (def out
    (seq [m :in messages]
      (def imgs (filter |(and (= "image" ($ "type")) (wanted? $)) (or (m "content") [])))
      (if (empty? imgs) m
        (do (+= n (length imgs))
          (def kept @[])
          (var noted false)
          (each b (m "content")
            (if (index-of b imgs)
              (unless noted (set noted true) (array/push kept @{"type" "text" "text" (note-fn (length imgs))}))
              (array/push kept b)))
          (merge m {"content" kept})))))
  [out n])

(defn model-reads-images
  "Whether NAME's MODEL takes image input, by its models.dev row: true, false
  when the row says text only, :unknown when no row or no modalities say."
  [name model]
  (def i (try (catalog/inputs model name) ([_] nil)))
  (if i (truthy? (index-of "image" i)) :unknown))

# ------------------------------------------------- failover triggers
# The chain is walked off the selection only for a failure whose trigger
# the operator left on (failover.on, every trigger when it names none); a
# round already on a backup walks on whatever failed it.  A trigger is read
# off the failure's facts -- its status, its scope -- never its words.

(def failover-trigger-catalog
  "The failures that can move a round to the failover chain, [ID LABEL] in
  the order a picker lists them: a 429; a server or transport failure, or a
  status no retry cures; an attempt that streamed no token by its deadline;
  a stream cut short or a loop; the model's refusal."
  [["rate_limit" "rate limit"] ["outage" "outage"] ["slow_start" "slow start"]
   ["broken_answer" "broken answer"] ["refusal" "refusal"]])

(defn failover-trigger
  "The trigger id failure V (a normalized provider error) falls under."
  [v]
  (cond (v :refusal) "refusal"
        (v :slow-start) "slow_start"
        (= 429 (v :status)) "rate_limit"
        (= :contract (v :scope)) "broken_answer"
        "outage"))

(defn failover-triggers
  "The trigger ids switched on, in catalog order: config failover.on, or
  every one when it names none (an empty array is every one off)."
  []
  (def on (config/get-in ["failover" "on"]))
  (if (indexed? on)
    (seq [[id] :in failover-trigger-catalog :when (index-of id on)] id)
    (map first failover-trigger-catalog)))

(defn probe-model
  "[OK REASON SECONDS]: one short request to PROVIDER MODEL alone -- no
  retry, no chain, no turn's facts -- answered, or the failure's words;
  SECONDS how long it took, to a tenth."
  [provider-name model]
  (def t0 (util/monotonic))
  (defn took [] (/ (math/round (* 10 (- (util/monotonic) t0))) 10))
  (try
    (let [t (target {"provider" provider-name "model" model "effort" "off"})]
      (when (t "unconfigured") (error (string "no provider named " provider-name " is configured")))
      (put t "key" (credential (t "provider") (t "spec")))
      (stream-once t "Answer in one word." [@{"role" "user" "content" [@{"type" "text" "text" "Say OK."}]}] []
                   (fn [_]) :idle-seconds 30 :total-seconds 60)
      [true nil (took)])
    ([e] [false (if (dictionary? e) (or (e :provider-error) (string/format "%j" e)) (string e)) (took)])))

(def first-token-seconds-default
  "Seconds a watched attempt waits for its first token before it leaves for
  its failover candidate, unless failover.first_token_seconds says otherwise."
  60)

(defn first-token-seconds
  "failover.first_token_seconds when it is a number of 0 or more (0 never
  cuts), else 60."
  []
  (def v (config/get-in ["failover" "first_token_seconds"]))
  (if (and (number? v) (>= v 0)) v first-token-seconds-default))

# A room's press: an attempt waiting for its first token, with a failover
# candidate behind it, can be cut at once rather than at its deadline.
# One attempt is in flight per session at a time; its watch is kept here.

(def- attempt-watches "Session -> the watch of its attempt in flight." @{})

(defn- waiting-attempt [session]
  (when-let [w (get attempt-watches session)] (unless (w :token) w)))

(defn provider-attempt-next
  "The candidate {\"provider\" P \"model\" M} SESSION's attempt would leave
  for, while it waits for its first token unskipped; nil when nothing waits
  so, or no candidate stands behind it."
  [session]
  (when-let [w (waiting-attempt session)] (unless (w :skip) (w :next))))

(defn retry-said
  "E, an event `complete' reports, as the retry a shell counts down, or nil
  when it is no retry."
  [e]
  (when (= :retry (e :kind))
    @{"attempt" (e :retry) "limit" (e :limit) "delay_seconds" (e :delay-seconds)
      "status" (e :status) "provider" (e :provider) "reason" (e :detail)
      "continuation" (e :continued)}))

(defn skip-provider-attempt
  "Cut SESSION's provider attempt while it waits for its first token, so its
  round leaves for the failover candidate within a second; REASON (default
  \"skipped\") is the cut's words. Returns that candidate, or nil when no
  such wait stood to cut."
  [session &opt reason]
  (when-let [w (waiting-attempt session)]
    (unless (w :skip)
      (put w :skip (or reason "skipped"))
      (w :next))))

(defn backup-flaw
  "What backup B, one entry of the chain as the config holds it, lacks to be
  asked: `no provider' or `no model'; nil when it names both.  One that
  lacks either is never asked, nor read as a model nobody named."
  [b]
  (some (fn [k] (def v (get b k)) (when (or (not (string? v)) (util/blank? v)) (string "no " k))) ["provider" "model"]))

(defn backup-chain
  "The backup models a failing turn climbs, {provider model} each, in order."
  []
  (filter dictionary? (or (config/get-in ["failover" "chain"]) (config/get-in ["backup"]) [])))

(defn backup-targets
  "The targets of the backups that can be asked, in the chain's order, at
  EFFORT: one that lacks a part, or whose provider is not set up, is
  skipped."
  [&opt effort]
  (seq [b :in (backup-chain) :unless (backup-flaw b)
        :let [t (target {"provider" (b "provider") "model" (b "model") "effort" effort})]
        :unless (t "unconfigured")]
    t))

(registry/defl complete
  "Stream one assistant message for SYSTEM, MESSAGES and TOOLS on target T,
  climbing the retry ladder, then the backup models. ON-EVENT receives
  {:kind :retry|:fallback|:voided ...} for each step so the turn can log it.
  SESSION names the turn's session: on nodecode.ai's WebSocket a session's
  next round sends only its new messages.  With RECOVERS (the turn's
  overflow recovery stands behind the call), the provider's context
  rejection is raised at once, before any backup is asked: the caller
  evicts and asks again (upstream's overflow arm precedes the chain)."
  [t system messages tools on-delta &named on-event session recovers]
  (def on-event (or on-event (fn [_])))
  (def targets @[t ;(backup-targets (t "effort"))])
  # Images a provider refused twice stay withheld, their note in place.
  (def refused (get refused-images session))
  (var messages (if (and refused (not (empty? refused)))
                  ((without-images messages |(refused ($ "data")) (refused :note)) 0)
                  messages))
  (var images-withheld false)
  (var calibration-forgotten false)
  (var result nil)
  (var last-err nil)
  (var ti 0)
  # The running index of attempts across the call, as upstream's facts name it.
  (var provider-attempt 1)
  (while (and (nil? result) (< ti (length targets)))
    (def tt (targets ti))
    (put tt "key" (credential (tt "provider") (tt "spec")))
    (when session (put tt "session" session))
    (when (t "max-tokens") (put tt "max-tokens" (t "max-tokens")))
    # request_max_retries (default 4) rungs of 1, 2, 4, 8 ... seconds.
    (def retries (or (get-in tt ["spec" "request_max_retries"]) 4))
    (def ladder (seq [i :range [0 retries]] (math/pow 2 i)))
    # A loop is a contract failure: it spends the stream budget,
    # stream_max_retries (default 5), and refills the request one.
    (def stream-retries (or (get-in tt ["spec" "stream_max_retries"]) 5))
    (def idle (/ (or (get-in tt ["spec" "stream_idle_timeout_ms"]) 120000) 1000))
    (def ceiling (rerun-ceiling tt))
    (when (> ti 0)
      (on-event {:kind :fallback :provider (tt "provider") :model (tt "model") :reason (get last-err :provider-error)}))
    (var request-retries-used 0)
    (var stream-attempt 1)
    (var going true)
    (var relearned false)
    # What cut attempts past the rerun ceiling streamed: the next attempt
    # continues from it. A candidate answers from scratch.
    (var sealed-reasoning "")
    (var sealed-text "")
    (while (and going (nil? result))
      (def streamed @{:text @"" :reasoning @"" :started (util/monotonic)})
      (def watch (when (< (inc ti) (length targets)) (first-token-seconds)))
      (def continuing (not (and (empty? sealed-reasoning) (empty? sealed-text))))
      (def sent (if continuing (continuation-messages tt messages sealed-reasoning sealed-text) messages))
      (def candidate (when watch (get targets (inc ti))))
      (def attempt-watch (when (and session candidate)
                           @{:next {"provider" (candidate "provider") "model" (candidate "model")}}))
      (when attempt-watch (put attempt-watches session attempt-watch))
      (def [ok v] (try [true (if-let [refusal (no-output-room tt system sent tools)]
                               (error refusal)
                               (run-attempt tt system sent tools on-delta idle streamed session watch attempt-watch))]
                    ([e] [false (normalize-error e)])))
      (when (and attempt-watch (= attempt-watch (get attempt-watches session)))
        (put attempt-watches session nil))
      (when (= v registry/cancel-signal) (error v))
      (defn void [disposition]
        # What the failed attempt streamed is sealed, not wiped.
        (unless (and (empty? (streamed :text)) (empty? (streamed :reasoning)))
          (on-event {:kind :voided :attempt provider-attempt
                     :reasoning (string (streamed :reasoning)) :text (string (streamed :text))
                     :detail (v :provider-error) :disposition disposition
                     :stream-duration-ms (math/round (* 1000 (- (util/monotonic) (streamed :started))))})))
      (defn rerun-at-once [scope detail]
        (void "rerun")
        (on-event {:kind :retry :attempt provider-attempt :scope scope
                   :stream-attempt stream-attempt :request-retries-used request-retries-used
                   :status (v :status) :delay-seconds 0 :detail detail
                   :provider (tt "provider") :model (tt "model")})
        (++ provider-attempt))
      (def contract (and (not ok) (= :contract (v :scope))))
      (def can-retry (and (not ok) (v :retryable)
                          (if contract (< (dec stream-attempt) stream-retries)
                            (< request-retries-used (length ladder)))))
      (def relearn (when (and (not ok) (not relearned)) (learn-thinking-refusal tt v)))
      (def image-n (when (and (not ok) (not images-withheld)
                              (not (and (v :transport) (string/find "refused" (string (v :provider-error))))))
                     (image-count sent)))
      (cond
        ok (set result (merge (merge-continuation v sealed-reasoning sealed-text)
                              {"provider" (tt "provider") "model" (tt "model")}))
        # The endpoint declared how it takes thinking off: the round goes
        # again at once, rebuilt the way the model takes.
        relearn (do (set relearned true) (set last-err v) (rerun-at-once "provider_relearn" relearn))
        # Our own refusal, when only the measured ratio fills the window:
        # the request fits at its chars/4 estimate, and the ratio is
        # measured again only after a round the server answered.  Forgotten
        # once, and the round goes.
        (and (v :no-output-room) (not calibration-forgotten)
             (set calibration-forgotten (forget-calibration-filling-window tt system sent tools)))
        (rerun-at-once (scope-name v)
                       (string/format "dropped a %.1fx correction to the prompt estimate after: %s"
                                      calibration-forgotten (v :provider-error)))
        # The request carried images and failed: re-sent at once without them.
        (and image-n (pos? image-n))
        (let [prior (get image-failures session 0)
              latched (pos? prior)
              note (fn [n] (withheld-images-note tt v n latched))]
          (set images-withheld true)
          (set last-err v)
          (when session (put image-failures session (inc prior)))
          (when (and latched session)
            (unless (get refused-images session) (put refused-images session @{}))
            (def r (get refused-images session))
            (each m sent (each b (or (m "content") []) (when (= "image" (b "type")) (put r (b "data") true))))
            (put r :note note))
          (def [stripped] (without-images messages |(= "image" ($ "type")) note))
          (set messages stripped)
          (rerun-at-once (scope-name v) (string (util/plural image-n "image") " withheld after: " (v :provider-error))))
        (v :no-output-room) (do (set last-err v) (set going false) (set ti (length targets)))
        # The provider's context rejection, before the chain: the turn's
        # recovery records the ceiling, evicts and asks again.
        (and recovers (overflow-error? v))
        (do (set last-err v) (void "stood") (set going false) (set ti (length targets)))
        can-retry
        (let [wait (if contract
                     (retry-delay stream-attempt 0.2 :retry-after (v :retry-after) :status (v :status))
                     (or (v :retry-after) (ladder request-retries-used)))
              # Past the rerun ceiling a cut attempt is continued, not
              # re-run; a loop never is, wherever it was cut.
              continue (and (not contract) ceiling (streamed :first)
                            (not (and (empty? (streamed :text)) (empty? (streamed :reasoning))))
                            (>= (- (util/monotonic) (streamed :first)) ceiling))]
          (set last-err v)
          (void (if continue "continued" "rerun"))
          (when continue
            (unless (empty? (streamed :reasoning))
              (set sealed-reasoning (if (empty? sealed-reasoning) (string (streamed :reasoning))
                                      (string sealed-reasoning "\n" (streamed :reasoning)))))
            (set sealed-text (string sealed-text (streamed :text))))
          (on-event {:kind :retry :attempt provider-attempt :scope (scope-name v)
                     :stream-attempt stream-attempt :request-retries-used request-retries-used
                     :status (v :status) :delay-seconds wait :detail (v :provider-error)
                     :continued (truthy? continue)
                     # Which of the failure's own budget this retry is.
                     :retry (if contract stream-attempt (inc request-retries-used))
                     :limit (if contract stream-retries (length ladder))
                     :provider (tt "provider") :model (tt "model")})
          (if contract
            (do (++ stream-attempt) (set request-retries-used 0))
            (++ request-retries-used))
          (++ provider-attempt)
          (ev/sleep wait))
        (do (set last-err v)
          # Off the selection, only a failure whose trigger is on walks the chain.
          (when (and (= ti 0) (not (index-of (failover-trigger v) (failover-triggers))))
            (array/remove targets 1 (length targets)))
          (void (if (< (inc ti) (length targets)) "rerun" "stood"))
          (++ provider-attempt)
          (set going false))))
    (++ ti))
  (or result (error last-err)))
