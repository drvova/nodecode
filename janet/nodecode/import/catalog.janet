# catalog.janet -- the credential vocabulary, from models.dev.
#
# SPDX-License-Identifier: MIT
#
# Every harness that talks to a provider names it the same three ways: by
# an id, by the environment variable it reads the key from, and by an
# endpoint.  models.dev publishes all three for every provider it carries --
# `env` (the variable names), `npm` (the SDK, which names the wire) and `api`
# (the base URL) -- so the import needs no provider table of its own.  The
# file is upstream's cache: $NODECODE_MODELS_CATALOG, else
# <cache>/nodecode/models.dev/api.json, fetched from https://models.dev/api.json
# when a plan of providers finds none.  What the catalog cannot answer -- a
# private router, a local server -- still lands, as a providers.<id> entry
# carrying the endpoint the home named.

(import ../util)
(import ../json)
(import ../paths)
(import ../http)
(import ../provider)
(import ./text)

(def catalog-url "https://models.dev/api.json")

(defn catalog-path
  "Where the models.dev api.json cache lives."
  []
  (def env (os/getenv "NODECODE_MODELS_CATALOG"))
  (if (util/blank? env) (util/path-join (paths/cache-dir) "models.dev" "api.json") env))

(var- memo nil)   # [path mtime root env-table base-table]

(defn normalize-base
  "URL as a base for comparison: lowercased, trailing slashes off; nil for none."
  [url]
  (when (string? url)
    (def t (string/trimr (string/ascii-lower (string/trim url " ")) "/"))
    (unless (empty? t) t)))

(defn- load-catalog []
  (def p (catalog-path))
  (def mtime (os/stat p :modified))
  (unless (and memo (= p (memo 0)) (= mtime (memo 1)))
    (def text (and mtime (<= (os/stat p :size) (* 8 1024 1024)) (util/slurp-or p)))
    (def root (when text (try (json/decode text) ([_] nil))))
    (def root (if (dictionary? root) root nil))
    (def envs @{})
    (def bases @{})
    # First provider wins, in id order: two sharing a name would otherwise flip.
    (each id (sort (keys (or root {})))
      (def entry (root id))
      (when (dictionary? entry)
        (each name (or (and (indexed? (entry "env")) (entry "env")) [])
          (when (and (string? name) (nil? (envs name))) (put envs name id)))
        (when-let [api (normalize-base (entry "api"))]
          (when (nil? (bases api)) (put bases api id)))))
    (set memo [p mtime root envs bases]))
  memo)

(defn providers
  "The catalog's root object (provider id -> entry), or nil without one."
  []
  ((load-catalog) 2))

(defn fetch!
  "Fetch the catalog into its cache when none is there. Answers nil, or why
  the fetch failed; a failure leaves the plan reading without the catalog."
  []
  (unless (providers)
    (try
      (do
        (def r (http/request {:url catalog-url :timeout 30}))
        (unless (= 200 (r :status)) (error (string "HTTP " (r :status))))
        (def body (string (r :body)))
        (json/decode body)
        (def p (catalog-path))
        (util/mkdirp (util/dirname p))
        (util/write-atomic p body)
        (set memo nil)
        nil)
      ([e] (string e)))))

(defn provider-for-env
  "The models.dev provider whose key the variable NAME holds, or nil."
  [name]
  (when (string? name) (get ((load-catalog) 3) name)))

(defn provider-for-base
  "The models.dev provider whose api base is URL, or nil."
  [url]
  (when-let [b (normalize-base url)] (get ((load-catalog) 4) b)))

(defn entry
  "The catalog's providers.<ID> object, or nil."
  [id]
  (def root (providers))
  (when (and root (string? id))
    (def e (root id))
    (when (dictionary? e) e)))

(def lane-npm
  "Which models.dev npm package each wire this build speaks rides."
  {"anthropic" ["@ai-sdk/anthropic"]
   "openai-completions" ["@ai-sdk/openai-compatible" "@openrouter/ai-sdk-provider"]
   "openai-responses" ["@ai-sdk/openai"]
   "google" ["@ai-sdk/google"]})

(defn npm-lane
  "The wire a models.dev npm package rides, or nil."
  [npm]
  (when (string? npm)
    (find |(index-of npm (lane-npm $)) (sort (keys lane-npm)))))

(defn sdk
  "The wire ID's catalog entry speaks, from its npm package, or nil."
  [id]
  (when-let [e (entry id)] (npm-lane (e "npm"))))

(defn base
  "The api base ID's catalog entry names, or nil."
  [id]
  (when-let [e (entry id)] (when (string? (e "api")) (e "api"))))

(defn models
  "ID's catalog models object, or nil."
  [id]
  (when-let [e (entry id)] (when (dictionary? (e "models")) (e "models"))))

(defn- turn-model?
  "Whether a turn can run on the catalog MODEL: it takes tool calls and
  answers in text alone."
  [m]
  (and (dictionary? m) (= true (m "tool_call"))
       (let [out (get-in m ["modalities" "output"])]
         (or (nil? out) (and (indexed? out) (all |(= "text" $) out))))))

(defn suggested-model
  "The model id ID's catalog lists that a turn can run on and was released
  last, a tie going to the id sorting first; WORD, when given, one of the
  dash-separated words the id must carry. Nil when none."
  [id &opt word]
  (var best nil)
  (var best-date nil)
  (eachp [mid m] (or (models id) {})
    (def date (and (dictionary? m) (string? (m "release_date")) (m "release_date")))
    (when (and date
               (or (nil? word) (index-of word (string/split "-" mid)))
               (turn-model? m)
               (or (nil? best-date) (> date best-date) (and (= date best-date) (< mid best))))
      (set best mid)
      (set best-date date)))
  best)

(defn model-id
  "The id provider ID's catalog serves the model NAME by, or nil: NAME
  itself, or -- NAME one word, as a harness names a line of models (`opus`,
  `sonnet[1m]`) -- the newest turn model whose id carries that word."
  [id name]
  (def ms (models id))
  (def open (and (string/has-suffix? "]" name) (last (string/find-all "[" name))))
  (def word (string/ascii-lower (if open (string/slice name 0 open) name)))
  (cond (nil? ms) nil
        (ms name) name
        (and (not (empty? word)) (all text/alpha? word)) (suggested-model id word)))

(defn provider-id-text
  "TEXT as a config key: a `custom:` prefix dropped, lowercased, only the
  characters a member name keeps; nil when nothing is left."
  [s]
  (def raw (string/trim (string (or s "")) " \t"))
  (def raw (if (string/has-prefix? "custom:" raw) (string/slice raw 7) raw))
  (def out @"")
  (each c raw (when (or (text/alnum? c) (index-of c [45 95 46])) (buffer/push-byte out c)))
  (def id (string/ascii-lower out))
  (unless (empty? id) id))

(defn key-shaped?
  "Whether TEXT reads as a credential rather than a name: a run of twenty or
  more letters and digits with a digit in it."
  [s]
  (and (string? s)
       (truthy? (some |(and (>= (length $) 20) (some text/digit? $))
                      (peg/match ~(any (+ (<- (some (range "az" "AZ" "09"))) 1)) s)))))

(defn builtin
  "This build's own spec for provider ID, or nil: a shipped provider, or a
  wire's name (which dials that wire's default endpoint)."
  [id]
  (or (get provider/builtin-providers id)
      (when (provider/default-endpoints id) {"sdk" id})))

(defn builtin-endpoint
  "The endpoint provider ID dials with no config entry: the catalog's api
  base, else this build's own spec or its wire's default. Nil for an id
  served by nothing here."
  [id]
  (or (base id)
      (when-let [b (builtin id)]
        (or (b "base_url") (provider/default-endpoints (provider/dialect-of id b))))))
