# settings.janet -- every declared config section, read and written from the
# web page's Settings tab: the core's own sections and those a cell offers.
#
# SPDX-License-Identifier: MIT
#
# Upstream: gateway/settings.lisp (SETTINGS-JSON, the config and probe
# routes) over lib/config.lisp's DEFINE-SECTION.  A section is declared
# once -- its path in config.jsonc, a guide, its fields, the groups of
# which one or any must be set, a check and a field's choices -- and the
# routes read every declaration:
#   /api/gateway/config        GET every section with each field's value, a
#                              secret only as set or unset; POST {path,
#                              value} writes a member (an object merges),
#                              {path, remove: true} takes it out, {path,
#                              secret} keeps a secret the section takes by
#                              reference in its 0600 file and names the file.
#                              Each answers the listing, `said' what it did.
#   /api/gateway/config/probe  POST {path, field?}: a field's choices, or the
#                              section's check.
# (api.janet serves the two over the functions here; cells.janet hands this
# module to every cell as settings/.)
# The core declares the sections it reads (`define-section`); a cell
# offers its own through `offer-sections` (the channel kit's channels.*,
# speech and transcription), taken back when it stops.  A write goes through
# the config's one writer (config/set-in!); one the section's own reader
# would refuse where it does not now is refused first, naming the member.

(import ./util)
(import ./paths)
(import ./config)
(import ./secrets)

(defn- refuse
  "Refuse the request being answered, in the gateway's refusal shape
  (gateway/refuse's): STATUS {error: {code, message[, field]}}."
  [status code message &opt field]
  (def e @{"code" code "message" message})
  (when field (put e "field" field))
  (error @{:refusal @{:response true :status status :body @{"error" e} :headers @{}}}))

(var cell-refusal
  "(fn [name]) -> why the cell NAME refused at its start, or nil: the cells
  module's answer, set where it loads (this module loads before it)."
  (fn [name] nil))

(def core-sections
  "The core's own declarations, dotted key -> declaration, in the order
  they were declared."
  @[])

(def offers
  "Owner (a cell's name) -> a function answering the declarations it offers
  now."
  @{})

(defn declaration
  "The declaration of the section at PATH from DECL: :guide, :check (fn
  [section] text or [text summary]), :one-of and :any-of (lists of field
  name lists) and :fields, each [name type & opts] -- type :env :path
  :string :list :boolean :integer :choice :secret; opts :default :doc
  :options :choices (fn [section] [[id label] ...] or [choices offer]) :min
  :required.  OWNER names the cell that reads it, nil for the core."
  [path decl &opt owner]
  @{:path path :key (string/join path ".") :guide (or (decl :guide) "")
    :check (decl :check) :one-of (or (decl :one-of) []) :any-of (or (decl :any-of) [])
    :owner owner
    :fields (seq [f :in (decl :fields)]
              (if (dictionary? f) f
                (let [[name type & opts] f] (merge {:name name :type type} (table ;opts)))))})

(defn define-section
  "Declare the core's section at PATH (see `declaration`); a second
  declaration of PATH replaces the first."
  [path decl]
  (def d (declaration path decl))
  (def i (find-index |(= (d :key) ($ :key)) core-sections))
  (if i (put core-sections i d) (array/push core-sections d))
  d)

(defn offer-sections
  "Let the cell OWNER offer the sections THUNK answers (declarations in the
  shape `declaration` makes, :owner filled in when absent); nil THUNK takes
  its offer back."
  [owner thunk]
  (put offers owner thunk)
  owner)

(defn sections
  "Every declared section: the core's, then each cell's offer by its key."
  []
  (def out @[;core-sections])
  (def seen (tabseq [d :in out] (d :key) true))
  (each owner (sort (keys offers))
    (each d (sort-by |($ :key) (or (try ((offers owner)) ([_] nil)) []))
      (unless (seen (d :key))
        (put seen (d :key) true)
        (array/push out (if (d :owner) d (merge d {:owner owner}))))))
  out)

(defn find-section [path]
  (def key (string/join path "."))
  (find |(= key ($ :key)) (sections)))

(defn- find-field [decl name] (find |(= name ($ :name)) (decl :fields)))

# ------------------------------------------------------------ reading a field

(defn refusal-text
  "The words of an error E: a config refusal's own, else E printed."
  [e]
  (cond (and (dictionary? e) (e :config-refusal)) (e :config-refusal)
        (and (dictionary? e) (e :message)) (string (e :message))
        (string e)))

(defn- blank-string? [v] (and (or (string? v) (buffer? v)) (util/blank? v)))

(defn field-present?
  "Whether FIELD is set in TABLE by its type's notion of set."
  [table field]
  (def v (get table (field :name)))
  (and (not (nil? v))
       (case (field :type)
         :list (or (not (indexed? v)) (truthy? (some |(and (string? $) (not (util/blank? $))) v)))
         :boolean true
         :integer true
         (not (blank-string? v)))))

(defn- string-list [v]
  (cond (indexed? v) (seq [x :in v :when (or (string? x) (number? x))
                           :let [s (util/trim (if (number? x) (string/format "%d" x) x))]
                           :when (not (empty? s))] s)
        (or (string? v) (number? v)) @[(util/trim (string v))]
        nil))

(defn field-problem
  "What is wrong with FIELD's value in TABLE, in the reader's words, or nil."
  [table field]
  (def name (field :name))
  (def v (get table name))
  (unless (nil? v)
    (case (field :type)
      :boolean (unless (boolean? v) (string name " must be true or false"))
      :integer (cond (not (int? v)) (string name " must be an integer")
                     (and (field :min) (< v (field :min))) (string name " must be at least " (field :min)))
      :list (unless (string-list v) (string name " must be a list of strings"))
      :choice (cond (not (string? v)) (string name " must be one of " (string/join (field :options) ", "))
                    (and (field :options) (not (index-of v (field :options))))
                    (string name " must be one of " (string/join (field :options) ", ")))
      (unless (or (string? v) (number? v)) (string name " must be a string")))))

(defn secret-pairs
  "Every [ENV-FIELD PATH-FIELD] of DECL, in its order: each one-of group
  made of an :env and a :path field -- a secret taken by reference.
  Slack's bot token and app token are two."
  [decl]
  (seq [group :in (or (decl :one-of) [])
        :let [fields (map |(find-field decl $) group)
              env (find |(and $ (= :env ($ :type))) fields)
              path (find |(and $ (= :path ($ :type))) fields)]
        :when (and env path (= 2 (length fields)))]
    [env path]))

(defn secret-pair
  "The first [ENV-FIELD PATH-FIELD] of DECL (secret-pairs), or nil."
  [decl]
  (first (secret-pairs decl)))

(defn secret-pair-noun
  "What a secret pair holds, from its two names' common stem: bot_token_env
  and bot_token_file hold the `bot token'."
  [pair]
  (def a ((pair 0) :name))
  (def b ((pair 1) :name))
  (var i 0)
  (while (and (< i (length a)) (< i (length b)) (= (a i) (b i))) (++ i))
  (def stem (string/trimr (string/slice a 0 i) "_"))
  (if (empty? stem) "secret" (string/replace-all "_" " " stem)))

(defn secret-file
  "Where a pasted secret of DECL is kept: <home>/secrets/<key>.<file-field>,
  of PAIR (the first pair when nil)."
  [decl &opt pair]
  (def pair (or pair (secret-pair decl)))
  (paths/home "secrets" (string (decl :key) "." ((pair 1) :name))))

(defn section-gaps
  "What keeps DECL from being complete over TABLE: [problem need] pairs in
  declaration order, NEED nil for a problem that is no missing member."
  [decl table]
  (def table (or table {}))
  (def pairs (secret-pairs decl))
  (def gaps @[])
  (defn present? [name] (when-let [f (find-field decl name)] (field-present? table f)))
  (each field (decl :fields)
    (def problem (field-problem table field))
    (def missing (and (field :required) (not (field-present? table field))))
    (cond problem (array/push gaps [problem (and missing (field :name))])
          missing (array/push gaps [(string (field :name) " is required") (field :name)])))
  (each group (decl :one-of)
    (def set (filter present? group))
    (cond (empty? set)
          (array/push gaps [(string "one of " (string/join group " / ") " is required")
                            (if-let [pair (and (= 2 (length group))
                                               (find |(and (index-of (($ 0) :name) group) (index-of (($ 1) :name) group)) pairs))]
                              (secret-pair-noun pair)
                              (string/join group " or "))])
          (> (length set) 1)
          (array/push gaps [(string "exactly one of " (string/join group " / ") " may be set, " (length set) " are") nil])))
  (each group (decl :any-of)
    (unless (some present? group)
      (array/push gaps [(string "at least one of " (string/join group " / ") " must be non-empty")
                        (string/join group " or ")])))
  gaps)

(defn section-needs
  "What DECL still needs over TABLE in the operator's words, or `complete'."
  [decl table]
  (def gaps (section-gaps decl table))
  (cond (empty? gaps) "complete"
        (all |($ 1) gaps) (string "still needed: " (string/join (map |($ 1) gaps) " · "))
        (string/join (map first gaps) "; ")))

(defn essential?
  "Whether FIELD is one DECL cannot go without over TABLE: required, half of
  a secret pair TABLE holds, or one of a choice."
  [decl field table]
  (cond (field :required) true
        (find |(or (= field ($ 0)) (= field ($ 1))) (secret-pairs decl)) (field-present? table field)
        (truthy? (some |(index-of (field :name) $) [;(decl :one-of) ;(decl :any-of)]))))

(defn- secret-field? [field]
  (or (= :secret (field :type)) (config/secret-name? (field :name))))

(defn- field-text [field table]
  (def v (get table (field :name)))
  (case (field :type)
    :env (cond (nil? v) "unset" (os/getenv (string v)) (string v " (set)") (string v " (not set in this environment)"))
    :boolean (if (nil? v) (string "default " (if (field :default) "true" "false")) (if v "true" "false"))
    :list (let [items (or (string-list v) @[])]
            (cond (empty? items) "none" (> (length items) 1) (string (length items) " entries") (first items)))
    (if (nil? v) (if (nil? (field :default)) "unset" (string "default " (field :default))) (string v))))

(defn- field-json [decl field table]
  (def secret (secret-field? field))
  (def present (not (nil? (get table (field :name)))))
  (def o @{"name" (field :name) "type" (string (field :type)) "doc" (or (field :doc) "")
           "set" (field-present? table field) "essential" (essential? decl field table)
           "text" (cond (not secret) (field-text field table) present "set" "unset")})
  (when secret (put o "secret" true))
  (when (and present (not secret)) (put o "value" (get table (field :name))))
  (unless (nil? (field :default)) (put o "default" (field :default)))
  (when (field :options) (put o "options" (field :options)))
  (when (field :min) (put o "min" (field :min)))
  (when (field :choices) (put o "choices" true))
  o)

(defn- section-table [decl]
  (def t (config/get-in (decl :path)))
  (when (dictionary? t) t))

(defn section-json
  "DECL over the config as the page draws it: its key, its guide, what it
  still needs, when a write to it applies, why its cell refused to start
  if it did, where a pasted secret goes, and every field -- a secret's
  value never."
  [decl]
  (def table (section-table decl))
  (def t (or table {}))
  (def pair (secret-pair decl))
  (def owner (decl :owner))
  (def out @{"key" (decl :key) "path" (decl :path) "guide" (decl :guide)
             "present" (truthy? table)
             "enabled" (not= false (get t "enabled"))
             "needs" (section-needs decl t)
             "check" (truthy? (decl :check))
             "applies" (if owner "cell" "now")
             "fields" (seq [f :in (decl :fields)] (field-json decl f t))})
  (when owner
    (put out "cell" owner)
    (when-let [why (cell-refusal owner)] (put out "start_refusal" (string why))))
  (when pair
    (put out "secret" @{"noun" (secret-pair-noun pair) "env" ((pair 0) :name) "file" ((pair 1) :name)
                        "to" (secret-file decl)})
    # Every pair, the first among them: a setup asks each as a pasted
    # secret, never its _env / _file members as typed fields.
    (put out "secrets" (seq [p :in (secret-pairs decl)]
                         @{"noun" (secret-pair-noun p) "env" ((p 0) :name) "file" ((p 1) :name)
                           "to" (secret-file decl p)
                           "set" (truthy? (some |(field-present? t $) p))})))
  out)

(defn settings-json
  "Every declared section as the config reads right now, the file it reads,
  why it does not read if it does not, and SAID, what a write just did."
  [&opt said]
  (def [ok e] (try [true (config/load)] ([e] [false e])))
  (def out @{"file" (paths/config-path) "sections" (map section-json (sections))})
  (unless ok (put out "error" (refusal-text e)))
  (when said (put out "said" said))
  out)

# ------------------------------------------------------------ writing

(defn- request-path [body]
  (def path (get body "path"))
  (unless (and (indexed? path) (not (empty? path)) (all |(and (string? $) (not (empty? $))) path))
    (refuse 400 "invalid_request" "path must be a non-empty array of member keys"))
  path)

(defn- request-section [body]
  (def path (request-path body))
  (or (find-section path)
      (refuse 400 "unknown_section" (string "no section " (string/join path ".") " is declared"))))

(defn- containing-section
  "The declared section PATH lies in: the one at PATH, else the nearest that
  holds it; nil outside every section."
  [path]
  (var out nil)
  (loop [end :down-to [(length path) 1] :until out]
    (set out (find-section (array/slice path 0 end))))
  out)

(defn- problems [decl table]
  (seq [f :in (decl :fields) :let [p (field-problem (or table {}) f)] :when p] p))

(defn- with-member
  "TABLE (a section's) with VALUE at the member path REST, nil taking it out."
  [table rest value]
  (def out (util/deep-merge @{} (or table {})))
  (if (empty? rest)
    (if (dictionary? value) (util/deep-merge out value) (if (nil? value) @{} value))
    (do
      (var node out)
      (each k (slice rest 0 -2)
        (unless (dictionary? (get node k)) (put node k @{}))
        (set node (get node k)))
      (def k (last rest))
      (def old (get node k))
      (put node k (if (and (dictionary? old) (dictionary? value)) (util/deep-merge old value) value))
      out)))

(defn refuse-section-write
  "Refuse writing VALUE (nil: a removal) at PATH when the section it lands
  in would read refused where it does not now, naming the member: nothing
  is written."
  [path value]
  (when-let [decl (containing-section path)]
    (def old (section-table decl))
    (def was (problems decl old))
    (def rest (array/slice path (length (decl :path))))
    (def now (problems decl (with-member old rest value)))
    (when-let [fresh (find |(not (index-of $ was)) now)]
      (def field (if (dictionary? value)
                   (find |(let [f (find-field decl $)] (and f (field-problem (with-member old rest value) f)
                                                             (not (index-of (field-problem (with-member old rest value) f) was))))
                         (keys value))
                   (get path (length (decl :path)))))
      (refuse 400 "refused" (string "nothing was saved: " fresh) field))))

(defn keep-section-secret
  "TEXT, the secret DECL takes by reference, kept in its 0600 file and named
  by the pair's path member; the env member, which would also name it, goes.
  FIELD, a member of one of its pairs, names which secret (the first pair
  when nil)."
  [decl text &opt field]
  (def pair (if field
              (or (find |(index-of field [(($ 0) :name) (($ 1) :name)]) (secret-pairs decl))
                  (refuse 400 "invalid_request" (string (decl :key) "." field " is no secret taken by reference")))
              (or (secret-pair decl) (refuse 400 "invalid_request" (string (decl :key) " takes no secret by reference")))))
  (when (or (not (string? text)) (util/blank? text)) (refuse 400 "invalid_request" "the secret is empty"))
  (def file (secret-file decl pair))
  (secrets/write-secret-file file (string/trim text))
  (config/set-in! [;(decl :path) ((pair 1) :name)] file)
  (when (config/get-in [;(decl :path) ((pair 0) :name)])
    (config/set-in! [;(decl :path) ((pair 0) :name)] nil))
  (string "set " (decl :key) "." ((pair 1) :name) "; the " (secret-pair-noun pair) " is in " file ", mode 0600"))

(defn- kept-secret-file
  "The file PATH, a secret pair's path member, names when it is the one
  keep-section-secret keeps there and it is on disk, else nil: a removal
  of that member takes the file with it, so no secret is left behind."
  [path]
  (when-let [decl (containing-section path)
             pair (and (= (length path) (inc (length (decl :path))))
                       (find |(= (last path) (($ 1) :name)) (secret-pairs decl)))
             file (secret-file decl pair)]
    (when (and (= file (config/get-in path)) (os/stat file)) file)))

(defn write!
  "A POST to the config route: BODY {path, value | remove: true | secret
  [field]}, FIELD naming which of the section's secrets. => what it did, in
  words."
  [body]
  (def path (request-path body))
  (cond
    (string? (get body "secret"))
    (keep-section-secret (request-section body) (body "secret") (let [f (get body "field")] (when (string? f) f)))
    (= true (get body "remove"))
    (let [kept (kept-secret-file path)]
      (refuse-section-write path nil)
      (config/set-in! path nil)
      (when kept (os/rm kept))
      (string "removed " (string/join path ".") (if kept (string " and " kept) "")))
    (has-key? body "value")
    (let [v (body "value")]
      (refuse-section-write path v)
      (config/set-in! path v)
      (string "set " (string/join path ".")))
    (refuse 400 "invalid_request" "a write carries value, remove: true, or secret")))

(defn probe
  "POST /api/gateway/config/probe BODY {path, field?}: FIELD's choices, or
  the section's check, over the section as config.jsonc says it now."
  [body]
  (def decl (request-section body))
  (def name (get body "field"))
  (def field (and (string? name) (find-field decl name)))
  (when (and name (not (and field (field :choices))))
    (refuse 400 "invalid_request" (string (decl :key) "." name " offers no choices")))
  (unless (or name (decl :check)) (refuse 400 "invalid_request" (string (decl :key) " declares no check")))
  (def table (or (section-table decl) @{}))
  (def [ok v]
    (try
      [true
       (if field
         (let [r ((field :choices) table)
               [choices offer] (if (and (indexed? r) (= 2 (length r)) (dictionary? (r 1))) r [r {}])
               out @{"choices" (seq [[id words] :in choices] @{"id" id "label" words})}]
           (each k [:wait :found :default] (when (offer k) (put out (string k) (offer k))))
           out)
         (let [r ((decl :check) table)
               [text summary] (if (indexed? r) r [r nil])
               out @{"text" (string text)}]
           (when summary (put out "summary" summary))
           out))]
      ([e] [false e])))
  (if ok v (refuse 400 "refused" (refusal-text v))))

# ------------------------------------------------------- the core's sections
# The sections this port's core reads, in upstream's words.

(define-section ["welcome"]
  {:guide "What nodecode says when it comes back -- after a stop, a crash or an update: a short brief in the side-work model's words, as a row in a chat that has begun and in each channel's home room; the home screen shows none."
   :fields [["note" :boolean :default true
             :doc "say the brief; off, nodecode comes back without a word and makes no model call for it"]]})

(define-section ["notify"]
  {:guide "A desktop notice when a turn ends; the section's presence turns it on. command is the argv to spawn, {title} and {body} filled into every word"
   :fields [["command" :list :doc "the argv; notify-send under the app name when unset, a toast on Windows and WSL"]
            ["scope" :choice :options ["attached" "all"] :default "attached"
             :doc "attached pops only when a shell received the frame; all always"]]})

(define-section ["index"]
  {:guide "The index section at the head of every conversation lists the definitions the organism keeps -- memories, skills, the layer's -- ranked by use."
   :fields [["hot_budget" :integer :default 8192 :min 120
             :doc "characters of the index below its first line: all described when they fit, else half for descriptions, the rest names; a small budget leaves names only"]
            ["stale_days" :integer :default 30 :min 1
             :doc "a skill or a layer definition unused this long reads as cold; a memory never does"]]})

(define-section ["request_bodies"]
  {:guide "The exact body of every model call is kept in the store, for the Run view to show what was sent; past keep_mb the oldest go."
   :fields [["keep_mb" :integer :default 256 :min 0
             :doc "megabytes the kept request bodies may take in the store; 0 keeps none"]]})

(define-section ["cache_warming"]
  {:guide "Keeps the prompt cache of a waiting session alive: a request with cache breakpoints is sent again with one output token before its cache entry expires, when that is cheaper than writing the prompt again"
   :fields [["mode" :choice :options ["idle" "streaming" "off"] :default "idle"
             :doc "idle warms while a turn runs a tool and after it ends; streaming only while the turn is still open; off never"]]})

(define-section ["update"]
  {:guide "How this organism hears of a release and takes it: auto applies one as it lands -- live where it can go live, else from the next restart; ask stages it and says so, for `nodecode update' to apply; off never looks."
   :fields [["mode" :choice :options ["auto" "ask" "off"]
             :doc "auto, ask or off; unset, auto on an installed build and off on a checkout's"]
            ["channel" :string :default "stable" :doc "the release channel followed"]
            ["check_minutes" :integer :min 1
             :doc "minutes between looks at the channel; unset, 360 where a release feed can say the moment one lands, else 30"]
            ["url" :string :doc "the release host, a mirror of your own; unset, the one this build was installed from"]
            ["feed" :string :doc "where the release feed lives, or off for none; unset, beside the release host, none for a folder"]]})

(define-section ["fork"]
  {:guide "(fork \"task\" ...) hands a turn's independent tasks to forks of its session; seconds bounds each fork's turn"
   :fields [["seconds" :integer :default 900 :min 30
             :doc "seconds a fork's turn may run before its tools are refused"]]})

(define-section ["import"]
  {:guide "session_budget bounds how many conversations one plan carries, newest first"
   :fields [["session_budget" :integer :default 200 :min 1
             :doc "conversations one plan carries before the rest wait"]]})

