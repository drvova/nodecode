# roster.janet -- what Devin is: its address, its identity, its models.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-devin in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE): the rules of
# compat/rules/{auth,providers}/devin.kdl, the client identities of
# catalog/src/wire/devin.ts, the roster normalization of
# catalog/src/discovery/devin.ts, the Devin rows of compat/collapse.ts's
# collapseWithTable and its reviewed table, and model-thinking.ts's
# resolveWireModelId.
#
# The roster is per account, so omp bundles only the two SWE-1.6 seeds
# (models.json) and replaces them with what GetCliModelConfigs answers once a
# credential can ask. A Cascade roster names one wire uid per reasoning
# effort (claude-opus-5-low ... claude-opus-5-max); each family folds into
# one logical model whose effort picks the uid, from the family metadata the
# server ships and from omp's reviewed table (wire.json).
#
# A model here is a spec, a table: :id :name :reasoning :input :tools :cost
# [INPUT OUTPUT CACHE-READ CACHE-WRITE] :context :output :router :parallel,
# and for a folded family :wire-id (its default uid), :routing ([KEY UID]
# pairs, KEY an effort or "off") and :efforts.

(def id "The provider id, the dialect's home, and the key the sign-in is kept under." "devin")
(def dialect "The wire dialect the cell registers: Cascade's Connect + protobuf." "devin-agent")

(def endpoints
  "Every remote address the cell dials, and the sign-in's loopback (a test
  repoints these)."
  @{:base "https://server.codeium.com"
    :authorize "https://app.devin.ai/auth/cli/continue"
    :token "https://api.devin.ai/auth/cli/token"
    :callback-host "127.0.0.1"
    # the loopback port Devin is asked to redirect to; another one when taken
    :callback-port 59653
    :callback-path "/callback"
    # how long a sign-in waits for the browser (omp's DEFAULT_TIMEOUT)
    :callback-seconds 300})

(def env-names "Where a Devin key is read from." ["DEVIN_API_KEY"])
(def session-token-prefix "The scheme a session token carries on the wire." "devin-session-token$")

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))

(defn devin-os "Metadata.os: darwin, windows or linux." []
  (case (os/which) :macos "darwin" :windows "windows" "linux"))

(defn session-token "KEY with the session-token scheme in front, unless it carries it." [key]
  (cond (util/blank? key) ""
        (string/has-prefix? session-token-prefix key) key
        (string session-token-prefix key)))

(defn wire-metadata
  "The released Devin CLI's Metadata with API-KEY as given (devinWireMetadata):
  `ideType: chisel' unlocks AssignModel and the CLI model surface."
  [api-key &opt user-jwt]
  (encode-metadata :ide-name "devin-cli" :ide-version "3000.11.3" :ide-type "chisel"
                   :extension-name "chisel" :extension-version "3000.11.3"
                   :api-key (or api-key "") :locale "en" :os (devin-os) :user-jwt (or user-jwt "")))

(defn cli-metadata "WIRE-METADATA with API-KEY as a session token (devinCliMetadata)." [api-key &opt user-jwt]
  (wire-metadata (session-token api-key) user-jwt))

(def supported-model-displays
  "The display slots discovery asks for: MODEL_ROUTER, QUICK_REVIEW, the
  internal default (6), unclassified (7) and normal (8)."
  [3 4 6 7 8])

(defn discovery-metadata
  "The dev-channel chisel identity GetCliModelConfigs answers the full native
  config set to (devinDiscoveryMetadata)."
  [api-key]
  (encode-metadata :ide-name "chisel" :ide-version "0.0.0-dev"
                   :extension-name "chisel" :extension-version "0.0.0-dev"
                   :api-key (session-token api-key) :locale "en" :os (devin-os)
                   :supported-model-displays supported-model-displays))

(defn legacy-metadata "The Windsurf identity a legacy Enterprise seat lists its whole roster to." [api-key]
  (encode-metadata :ide-name "windsurf" :ide-version "3.2.23"
                   :extension-name "windsurf" :extension-version "1.48.2"
                   :api-key (or api-key "") :locale "en"))

# ---------------------------------------------------- the bundled rows

(defn- bundled [name] (json/decode (slurp (util/path-join cell-dir name))))

(def seed-rows "omp's bundled Devin seed rows." (bundled "models.json"))
(def wire-data "What the wire reads beside the seeds: their flags, omp's reviewed families, its aliases."
  (bundled "wire.json"))

(def effort-names "omp's THINKING_EFFORTS, weakest first." ["minimal" "low" "medium" "high" "xhigh" "max"])
(def routing-keys "The keys a family's routing may carry, in omp's order." ["off" ;effort-names])

(defn- num [v] (if (number? v) v 0))

(defn seed-spec "One models.json ROW as a spec, its flags from wire.json." [row]
  (def flags (get-in wire-data ["models" (row "id")]) )
  (def c (or (row "cost") {}))
  @{:id (row "id") :name (row "name") :reasoning (truthy? (row "reasoning"))
    :input (or (row "input") ["text"]) :tools true
    :cost [(num (c "input")) (num (c "output")) (num (c "cacheRead")) (num (c "cacheWrite"))]
    :context (row "context") :output (row "output")
    :router (truthy? (get flags "model_router")) :parallel (truthy? (get flags "parallel_tool_calls"))})

(defn seed-specs "The bundled seeds as specs." [] (map seed-spec seed-rows))

# ------------------------------------- discovery's normalization (devin.ts)

(def default-context 200000)
(def default-max-tokens 64000)
(def image-blind-uids "Uids whose configs claim images their backend drops." ["swe-1-6" "swe-1-6-fast"])

(defn- has-any? [text needles] (truthy? (some |(string/find $ text) needles)))

(defn- word-at? [text i len]
  (def alnum? |(or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (= $ 95)))
  (and (or (zero? i) (not (alnum? (text (dec i)))))
       (or (>= (+ i len) (length text)) (not (alnum? (text (+ i len)))))))

(defn supports-thinking? "The server's features decide; else the config's label." [config]
  (def features (get-in config [:info :features]))
  (def lbl (string/ascii-lower (or (config :label) "")))
  (cond features (truthy? (features :thinking))
        (some |(word-at? lbl $ 11) (string/find-all "no thinking" lbl)) false
        (has-any? lbl ["think" "minimal" "high" "medium" "low" "xhigh" "max" "reasoning"])))

(def- denominator-peg
  (peg/compile ~(* (any (if-not :d 1)) (<- (* :d+ (? (* "." :d+)))) (any :s) (? (<- (set "kKmMbB"))))))

(defn denominator-tokens
  "The tokens one cost dimension covers (devinCostDenominatorTokens): a
  denominator naming no number is a million."
  [denominator]
  (def m (peg/match denominator-peg (or denominator "")))
  (def tokens (when m (* (scan-number (m 0))
                         (case (string/ascii-lower (get m 1 ""))
                           "k" 1000 "m" 1000000 "b" 1000000000 1))))
  (if (and tokens (pos? tokens)) tokens 1000000))

(defn model-cost
  "Per-million rates from the config's cost dimensions, read up to the
  composite card's `Sidekick' marker (devinModelCost)."
  [config]
  (var input 0) (var output 0) (var cache-read 0)
  (var stop false)
  (each d (or (config :dimensions) [])
    (def lbl (string/ascii-lower (string/trim (or (d :label) ""))))
    (when (= lbl "sidekick") (set stop true))
    (when (and (not stop) (index-of (d :kind) [1 2]))
      (def per-million (/ (math/floor (+ 0.5 (* (/ (* (d :value) 1000000) (denominator-tokens (d :denominator))) 1000000)))
                          1000000))
      (case lbl
        "input" (set input per-million)
        "cached input" (set cache-read per-million)
        "output" (set output per-million))))
  [input output cache-read 0])

(defn config-spec "One config as a raw spec keyed on its wire UID (devinModelSpec)." [config uid router]
  (def info (config :info))
  (def features (when info (info :features)))
  (def images (and (if features (features :images) (config :supports-images))
                   (not (index-of uid image-blind-uids))))
  (def output (or (when info (info :max-output-tokens)) 0))
  (def lbl (string/trim (or (config :label) "")))
  @{:id uid
    :name (if (empty? lbl) uid lbl)
    :reasoning (supports-thinking? config)
    :input (if images ["text" "image"] ["text"])
    # a router ships no features: Cascade serves only tool-calling models
    :tools (if features (features :tool-calls) true)
    :cost (model-cost config)
    :context (if (pos? (or (config :max-tokens) 0)) (config :max-tokens) default-context)
    :output (if (pos? output) output default-max-tokens)
    :router (truthy? router)
    :parallel (truthy? (and features (features :parallel-tool-calls)))})

(defn fusion-lead
  "The lead uid of a fusion pairing UID, :none for one whose lead is not
  LIVE, nil for a uid that is no pairing (devinFusionLeadUid)."
  [uid live]
  (when (string/has-prefix? "fusion-" uid)
    (def cut (string/find "-sidekick-" uid))
    (when (and cut (> cut 7))
      (def lead (string/slice uid 7 cut))
      (cond (live lead) lead
            (string/has-suffix? "-fast" lead)
            (let [base (string/slice lead 0 (- (length lead) 5))]
              (cond (live (string base "-priority")) (string base "-priority")
                    (live base) base
                    :none))
            :none))))

(defn route-to-lead "SPEC, a fusion pairing, sent and budgeted as its LEAD's spec." [spec lead]
  (merge spec @{:wire-id (lead :id) :reasoning (lead :reasoning) :input (lead :input) :tools (lead :tools)
                :cost (lead :cost) :context (lead :context) :output (lead :output) :parallel (lead :parallel)}))

(defn effort-of-name "A family entry's effort name as an effort, or \"off\"." [name]
  (def token (string/ascii-lower (string/join (seq [c :in (or name "") :when (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122))]
                                                (string/from-bytes c)))))
  (cond (index-of token ["none" "nothinking"]) "off"
        (index-of token effort-names) token))

(defn- dashed [text sep]
  # lowercase, every run of other than [a-z0-9] one SEP
  (def out @"")
  (var gap false)
  (each c (string/ascii-lower text)
    (if (or (<= 48 c 57) (<= 97 c 122))
      (do (when gap (buffer/push out sep)) (set gap false) (buffer/push-byte out c))
      (set gap true)))
  (when gap (buffer/push out sep))
  (string out))

(defn normalized-key "A family entry key as omp compares it." [key] (string/trim (dashed (or key "") " ") " "))

(defn collect-family-lane
  "File CONFIG under its server-declared family lane in LANES, an ordered
  array of lanes @{:id :name :members :default-member :routing}
  (collectDevinFamilyLane)."
  [lanes config uid]
  (def metadata (config :family))
  (def lbl (when metadata (string/trim (or (metadata :label) ""))))
  (when (and lbl (not (empty? lbl)))
    (var effort nil) (var thinking :unset) (var fast false) (var wide false)
    (each entry (metadata :entries)
      (def value (entry :value))
      (def key (normalized-key (entry :key)))
      (when value
        (cond (= key "fast mode") (set fast (= 1 (value :order)))
              (= key "thinking") (set thinking (= 1 (value :order)))
              (= key "1m context") (set wide (= 1 (value :order)))
              (index-of key ["effort" "reasoning effort"]) (set effort (effort-of-name (value :name))))))
    # Claude's paired configs share one effort label; its Thinking axis decides
    (when (= thinking false) (set effort "off"))
    (def base (string/trim (dashed lbl "-") "-"))
    (unless (empty? base)
      (def lid (string base (if wide "-1m" "") (if fast "-fast" "")))
      (def lane (or (find |(= lid ($ :id)) lanes)
                    (let [made @{:id lid :name (string lbl (if wide " 1M" "") (if fast " Fast" ""))
                                 :members @[] :routing @[]}]
                      (array/push lanes made)
                      made)))
      (array/push (lane :members) uid)
      (when (and (nil? (lane :default-member))
                 (or (config :is-default-in-family) (metadata :is-default)))
        (put lane :default-member uid))
      (when (and effort (not (find |(= effort ($ 0)) (lane :routing))))
        (array/push (lane :routing) [effort uid])))))

(defn route-of "The uid ROUTING sends KEY to, or nil." [routing key]
  (when-let [r (find |(= key ($ 0)) (or routing []))] (r 1)))

(defn dynamic-families "The family lanes that declare an effort ladder (devinDynamicFamilies)." [lanes]
  (seq [lane :in lanes
        :let [routing (lane :routing)
              efforts (filter |(route-of routing $) effort-names)
              dflt (lane :default-member)]
        :when (not (empty? efforts))]
    @{:id (lane :id) :name (lane :name)
      :members (if dflt [dflt ;(filter |(not= $ dflt) (lane :members))] (lane :members))
      :default-member dflt :routing routing :efforts efforts}))

(defn table-families "omp's reviewed Devin families." []
  (seq [f :in (or (wire-data "families") [])]
    (def routing (or (f "routing") {}))
    @{:id (f "id") :name (f "name") :members (or (f "members") [])
      :default-member (f "default_member")
      :routing (seq [k :in routing-keys :when (routing k)] [k (routing k)])
      :efforts (let [e (f "efforts")] (when (and e (not (empty? e))) e))}))

(defn collapse
  "SPECS with every family whose members are present folded into one logical
  spec, at the place of its first member (collapseWithTable over raw specs)."
  [specs families]
  (def by-id @{})
  (def family-of @{})
  (def replacement @{})
  (each s specs (unless (by-id (s :id)) (put by-id (s :id) s)))
  (each family families
    (def present (filter by-id (family :members)))
    (def members (map by-id present))
    (unless (empty? present)
      (each pid present (put family-of pid (family :id)))
      (when (by-id (family :id)) (put family-of (family :id) (family :id)))
      (def routing (seq [k :in routing-keys
                         :let [target (route-of (family :routing) k)]
                         :when (and target (index-of target present))]
                     [k target]))
      (def effort-route (find |(not= "off" ($ 0)) routing))
      (def reasoning (truthy? (or (some |($ :reasoning) members) effort-route)))
      (def dflt (or (when (family :default-member) (find |(= $ (family :default-member)) present))
                       (first present)))
      (def lead (first members))
      (def efforts (when (and (family :efforts) (not (empty? (family :efforts)))) (family :efforts)))
      (def out (table/clone lead))
      (each k [:wire-id :routing :efforts] (put out k nil))
      (merge-into out
                  @{:id (family :id) :name (family :name) :reasoning reasoning
                    :input [;(if (some |(index-of "text" ($ :input)) members) ["text"] [])
                            ;(if (some |(index-of "image" ($ :input)) members) ["image"] [])]
                    :context (max ;(map |(or ($ :context) 0) members))
                    :output (max ;(map |(or ($ :output) 0) members))})
      (put out :wire-id (unless (= dflt (family :id)) dflt))
      # a surface-less family keeps reasoning and no ladder: every effort would reach the same uid
      (put out :routing (when (and (not (empty? routing)) reasoning efforts) routing))
      (put out :efforts (when reasoning efforts))
      (put replacement (family :id) out)))
  (def emitted @{})
  (def result @[])
  (each s specs
    (def family (family-of (s :id)))
    (cond (nil? family) (array/push result s)
          (not (emitted family))
          (do (put emitted family true)
            (when-let [r (replacement family)] (array/push result r)))))
  result)

(defn normalize-configs
  "The specs a GetCliModelConfigs answer lists: the live configs, internal
  display slots dropped, fusion pairings routed to their lead, then the
  server's families and omp's reviewed ones collapsed (normalizeDevinModels)."
  [configs]
  (def live @{})
  (def seen @{})
  (def lanes @[])
  (def specs @[])
  (each c configs
    (def uid (string/trim (or (c :model-uid) "")))
    (when (and (not (c :disabled)) (not (empty? uid)) (nil? (live uid)))
      (put live uid c)))
  (each c configs
    (def info (c :info))
    (def display (or (when info (info :display-option)) 0))
    (def uid (string/trim (or (c :model-uid) "")))
    (unless (or (c :disabled) (index-of display [4 6]) (empty? uid) (seen uid))
      (put seen uid true)
      (def router (or (= display 3) (truthy? (when info (info :model-router)))))
      (def assign-router (and router (empty? (or (when info (info :harness-uids)) []))))
      (def lead (fusion-lead uid live))
      (unless (= lead :none)
        (def s (config-spec c uid assign-router))
        (array/push specs (if lead (route-to-lead s (config-spec (live lead) lead nil)) s))
        (unless router (collect-family-lane lanes c uid)))))
  (def dynamic (collapse specs (dynamic-families lanes)))
  (sort-by |($ :id) (collapse dynamic (table-families))))

# ------------------------------------------- the roster this process knows

(def roster
  "What discovery answered in this process: :specs (nil until it answers)
  and :tried (whether GetCliModelConfigs was asked at all)."
  @{:specs nil :tried false})

(defn forget-roster [] (put roster :specs nil) (put roster :tried false))

(defn known-specs "The discovered roster, which replaces the seeds, else the seeds." []
  (or (roster :specs) (seed-specs)))

(defn family-spec "The reviewed family MODEL-ID names, as a spec no discovery confirmed." [model-id]
  (when-let [f (find |(= model-id ($ :id)) (table-families))]
    @{:id model-id :name (f :name) :reasoning (truthy? (f :efforts)) :input ["text"] :tools true
      :wire-id (or (f :default-member) (first (f :members)))
      :routing (f :routing) :efforts (f :efforts)}))

(defn model-spec "What the wire knows of MODEL-ID: the roster's spec, a reviewed family's, or nil." [model-id]
  (def mid (or (get-in wire-data ["aliases" model-id]) model-id))
  (or (find |(= mid ($ :id)) (known-specs)) (family-spec mid)))

(defn supported-effort "ASKED as one of EFFORTS: itself, else the strongest below it, else the weakest." [asked efforts]
  (cond (index-of asked efforts) asked
        (let [rank (index-of asked effort-names)]
          (or (when rank (last (filter |(let [r (index-of $ effort-names)] (and r (<= r rank))) efforts)))
              (first efforts)))))

(defn wire-uid
  "The uid a round on MODEL-ID at EFFORT asks for (resolveWireModelId): the
  effort's route, else the family's default uid, else the id itself."
  [spec model-id effort]
  (def e (when effort (string/ascii-lower effort)))
  (def key (if (or (nil? e) (= e "off") (= e "none"))
             "off"
             (supported-effort e (or (spec :efforts) [e]))))
  (or (route-of (spec :routing) key) (spec :wire-id) (spec :id) model-id))

(defn spec-row
  "SPEC as a provider's models[] entry (signin/model-row of a hub-shaped row)."
  [s]
  (def [ci co cr cw] (or (s :cost) [0 0 0 0]))
  (def row @{"id" (s :id) "name" (s :name) "api" dialect "context" (s :context) "output" (s :output)
             "reasoning" (s :reasoning) "input" (or (s :input) ["text"])})
  (when-let [e (s :efforts)] (unless (empty? e) (put row "efforts" e)))
  # a row priced at nothing is a plan's, not a price
  (when (or (pos? ci) (pos? co))
    (put row "cost" {"input" ci "output" co "cacheRead" (or cr 0) "cacheWrite" (or cw 0)}))
  (signin/model-row row {dialect dialect}))

(defn model-rows "The models the provider lists now." [] (map spec-row (known-specs)))
