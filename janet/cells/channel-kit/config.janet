# channel-kit/config.janet -- section accessors, the channel secret, the
# allowlist floor, and the declared sections a setup reads.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's rooms/nodecode-channel-kit (config.lisp) and
# the core's section declarations (src/lib/config.lisp): key names are the
# channel packs' own, so one config configures either implementation.
# Secrets are never inline: exactly one of <base>_env / <base>_file names
# where the token lives.

(use-organ "util")
(use-organ "json")
(use-organ "config")
(use-organ "paths")
(use-organ "secrets")
(use-organ "store")
(use-organ "turn")
(use-organ "organism")
(use-organ "tasks")
(use-organ "sys")
(use-organ "checkpoint")
(use-organ "context")
(use-organ "http")
(use-organ "registry")
(use-organ "cells")

(defn config-error
  "Refuse a section: raise a config refusal whose words are PARTS joined."
  [& parts]
  (error {:config-refusal (string ;parts)}))

(defn refusal-text
  "The words of an error E: a config refusal's own, else E printed."
  [e]
  (cond (and (dictionary? e) (e :config-refusal)) (e :config-refusal)
        (and (dictionary? e) (e :message)) (string (e :message))
        (string e)))

# ------------------------------------------------------------ accessors

(defn config-string
  "SECTION's KEY as a trimmed, non-empty string, else DEFAULT; a member that
  is no string refuses."
  [section key &opt default]
  (def v (get section key))
  (cond (nil? v) default
        (number? v) (string v)
        (not (or (string? v) (buffer? v))) (config-error key " must be a string")
        (util/blank? v) default
        (util/trim v)))

(defn config-boolean
  "SECTION's KEY as a boolean, else DEFAULT."
  [section key &opt default]
  (def v (get section key))
  (cond (nil? v) default
        (boolean? v) v
        (config-error key " must be true or false")))

(defn config-integer
  "SECTION's KEY as an integer of at least MIN, else DEFAULT."
  [section key default &named min]
  (def v (get section key))
  (cond (nil? v) default
        (not (int? v)) (config-error key " must be an integer")
        (and min (< v min)) (config-error key " must be at least " min)
        v))

(defn config-string-list
  "SECTION's KEY as a list of non-empty strings (a number reads as its
  digits), else an empty list."
  [section key]
  (def v (get section key))
  (cond (nil? v) @[]
        (indexed? v) (seq [x :in v :when (or (string? x) (number? x))
                           :let [s (util/trim (if (number? x) (string/format "%d" x) x))]
                           :when (not (empty? s))] s)
        (or (string? v) (number? v)) @[(util/trim (string v))]
        (config-error key " must be a list of strings")))

(defn config-enum
  "SECTION's KEY, one of OPTIONS, else DEFAULT."
  [section key default options]
  (def v (config-string section key default))
  (when (and v (not (index-of v options)))
    (config-error key " must be one of " (string/join options ", ")))
  v)

# ------------------------------------------------------------ the secret

(defn resolve-channel-secret
  "The secret named by exactly one of <BASE-KEY>_env / <BASE-KEY>_file,
  trimmed. Both present, neither present, or an empty resolution refuses."
  [section base-key]
  (def env-key (string base-key "_env"))
  (def file-key (string base-key "_file"))
  (def env-name (config-string section env-key))
  (def file-name (config-string section file-key))
  (when (and env-name file-name)
    (config-error "exactly one of " env-key " / " file-key " may be set, both are"))
  (unless (or env-name file-name)
    (config-error "one of " env-key " / " file-key " is required (secrets are never inline)"))
  (def raw (if env-name
             (os/getenv env-name)
             (let [path (util/expand-home file-name)]
               (try (string (slurp path))
                 ([e] (config-error file-key ": cannot read " file-name ": " e))))))
  (def secret (and raw (util/trim raw)))
  (when (or (nil? secret) (empty? secret))
    (config-error (if env-name env-key file-key) " names " (or env-name file-name)
                  ", which is " (if env-name "unset or " "") "empty"))
  secret)

(defn require-non-empty-allowlist
  "Fail-closed admission floor: a channel message drives full host
  authority, so a lane with no allowlist at all refuses to start. NAMED is
  name, list, name, list ..."
  [channel-id & named]
  (def pairs (partition 2 named))
  (unless (some |(not (empty? (or ($ 1) []))) pairs)
    (config-error "channels." channel-id " refuses to start open to the world: populate at least one of "
                  (string/join (map first pairs) ", ")
                  " (channel messages run with full host authority)"))
  true)

# -------------------------------------------------------- declared sections

(def sections
  "Every declared channel section: dotted key -> declaration."
  @{})

(defn define-section
  "Declare the section at PATH: DECL holds :guide, :check (fn [section] text
  [summary]), :one-of and :any-of (lists of field-name lists) and :fields,
  each [name type & opts] -- type :env :path :string :list :boolean
  :integer :choice; opts :default :doc :options :choices (fn [section]
  [[id label] ...]) :required."
  [path decl]
  (def fields (seq [[name type & opts] :in (decl :fields)]
                (merge {:name name :type type} (table ;opts))))
  (def d @{:path path :key (string/join path ".") :guide (or (decl :guide) "")
           :check (decl :check) :one-of (or (decl :one-of) []) :any-of (or (decl :any-of) [])
           :fields fields})
  (put sections (d :key) d)
  d)

(defn undefine-section
  "Take back the section at PATH: its declarer stopped, so it is wanted no
  longer."
  [path]
  (put sections (string/join path ".") nil))

(defn find-section [path] (sections (string/join path ".")))

(defn- find-field [decl name] (find |(= name ($ :name)) (decl :fields)))

(defn field-present?
  "Whether FIELD is set in TABLE by its type's notion of set."
  [table field]
  (def v (get table (field :name)))
  (and (not (nil? v))
       (case (field :type)
         :list (or (not (indexed? v)) (some |(and (string? $) (not (util/blank? $))) v))
         :boolean true
         :integer true
         (or (not (string? v)) (not (util/blank? v))))))

(defn- field-value-problem [table field]
  (try
    (do
      (case (field :type)
        :boolean (config-boolean table (field :name))
        :integer (config-integer table (field :name) nil :min (field :min))
        :list (config-string-list table (field :name))
        :choice (when (get table (field :name)) (config-enum table (field :name) nil (field :options)))
        (config-string table (field :name)))
      nil)
    ([e] (refusal-text e))))

(defn secret-pair
  "[ENV-FIELD PATH-FIELD] of a one-of group made of an :env and a :path
  field -- a secret taken by reference -- or nil."
  [decl]
  (var out nil)
  (each group (decl :one-of)
    (def fields (map |(find-field decl $) group))
    (def env (find |(and $ (= :env ($ :type))) fields))
    (def path (find |(and $ (= :path ($ :type))) fields))
    (when (and (nil? out) env path (= 2 (length fields)))
      (set out [env path])))
  out)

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
  "Where a pasted secret of DECL is kept: <home>/secrets/<key>.<file-field>."
  [decl]
  (def pair (secret-pair decl))
  (paths/home "secrets" (string (decl :key) "." ((pair 1) :name))))

(defn section-gaps
  "What keeps DECL from being complete over TABLE: [problem need] pairs in
  declaration order, NEED nil for a problem that is no missing member."
  [decl table]
  (def table (or table {}))
  (def pair (secret-pair decl))
  (def gaps @[])
  (defn present? [name] (when-let [f (find-field decl name)] (field-present? table f)))
  (each field (decl :fields)
    (def problem (field-value-problem table field))
    (def missing (and (field :required) (not (field-present? table field))))
    (cond problem (array/push gaps [problem (and missing (field :name))])
          missing (array/push gaps [(string (field :name) " is required") (field :name)])))
  (each group (decl :one-of)
    (def set (filter present? group))
    (cond (empty? set)
          (array/push gaps [(string "one of " (string/join group " / ") " is required")
                            (if (and pair (= 2 (length group)) (index-of ((pair 0) :name) group)
                                     (index-of ((pair 1) :name) group))
                              (secret-pair-noun pair)
                              (string/join group " or "))])
          (> (length set) 1)
          (array/push gaps [(string "exactly one of " (string/join group " / ") " may be set, " (length set) " are") nil])))
  (each group (decl :any-of)
    (unless (some present? group)
      (array/push gaps [(string "at least one of " (string/join group " / ") " must be non-empty")
                        (string/join group " or ")])))
  gaps)

(defn section-problems [decl table] (map first (section-gaps decl table)))

(defn section-needs
  "What DECL still needs over TABLE in the operator's words, or `complete'."
  [decl table]
  (def gaps (section-gaps decl table))
  (cond (empty? gaps) "complete"
        (all |($ 1) gaps) (string "still needed: " (string/join (map |($ 1) gaps) " · "))
        (string/join (map first gaps) "; ")))

(defn section-summary [decl table] (string (decl :key) ": " (section-needs decl table)))

(defn section-text
  "The paragraph a model reads to configure DECL."
  [decl]
  (def out @"")
  (buffer/push out (decl :key) ":")
  (each f (decl :fields)
    (def default (f :default))
    (buffer/push out "\n  " (f :name) " ("
                 (case (f :type)
                   :env "name of an environment variable" :path "file path" :string "string"
                   :boolean "boolean" :integer "integer" :list "list of strings"
                   :choice (string "one of " (string/join (f :options) " | ")) "string")
                 (if (f :required) ", required" "")
                 (if (nil? default) "" (string ", default " (if (boolean? default) (if default "true" "false") default)))
                 ")" (if (f :doc) (string ": " (f :doc)) "")))
  (each g (decl :one-of) (buffer/push out "\n  exactly one of " (string/join g " / ")))
  (each g (decl :any-of) (buffer/push out "\n  at least one of " (string/join g " / ") " non-empty"))
  (unless (empty? (decl :guide)) (buffer/push out "\n" (decl :guide)))
  (string out))

(defn- essential? [decl field table]
  (def pair (secret-pair decl))
  (cond (field :required) true
        (and pair (or (= field (pair 0)) (= field (pair 1)))) (field-present? table field)
        (truthy? (some |(index-of (field :name) $) [;(decl :one-of) ;(decl :any-of)]))))

(defn- field-text [field table]
  (def v (get table (field :name)))
  (case (field :type)
    :env (cond (nil? v) "unset" (os/getenv (string v)) (string v " (set)") (string v " (not set in this environment)"))
    :boolean (if (nil? v) (string "default " (if (field :default) "true" "false")) (if v "true" "false"))
    :list (let [items (try (config-string-list table (field :name)) ([_] @[]))]
            (cond (empty? items) "none" (> (length items) 1) (string (length items) " entries") (first items)))
    (if (nil? v) (if (nil? (field :default)) "unset" (string "default " (field :default))) (string v))))

(defn section-json
  "DECL over the config as a setup reads it: key, path, guide, what it
  needs, whether it is on, its check and its secret pair, and every field
  -- a secret's value never."
  [decl]
  (def table (or (config/get-in (decl :path)) {}))
  (def pair (secret-pair decl))
  (def out @{"key" (decl :key) "path" (decl :path) "guide" (decl :guide)
             "present" (truthy? (config/get-in (decl :path)))
             "enabled" (not= false (get table "enabled"))
             "needs" (section-needs decl table)
             "check" (truthy? (decl :check))
             "fields" (seq [f :in (decl :fields)]
                        (def o @{"name" (f :name) "type" (string (f :type)) "doc" (or (f :doc) "")
                                 "set" (field-present? table f) "essential" (essential? decl f table)
                                 "text" (field-text f table)})
                        (unless (nil? (get table (f :name))) (put o "value" (get table (f :name))))
                        (unless (nil? (f :default)) (put o "default" (f :default)))
                        (when (f :options) (put o "options" (f :options)))
                        (when (f :choices) (put o "choices" true))
                        o)})
  (when pair
    (put out "secret" @{"noun" (secret-pair-noun pair) "env" ((pair 0) :name) "file" ((pair 1) :name)
                        "to" (secret-file decl)}))
  out)

