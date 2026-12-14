# models.janet -- what Cursor is: its addresses, its identity, its models,
# and how a model is named on the wire.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), its provider.lisp, itself ported from oh-my-pi (see NOTICE): the
# auth and provider rules for cursor, catalog/src/wire/cursor.ts (the client
# headers and the RPC paths), the wire-model resolution of
# ai/src/providers/cursor.ts (resolveCursorWireModel, resolveCursorMaxMode),
# catalog/src/model-thinking.ts (resolveWireModelId), the cursor rows of the
# taxonomy's _collapse.kdl (collapseVariantId), runtime/behavior.kdl (the
# fixed model parameters), and the bundled rows: models.json carries what
# the catalog reads, wire.json what the wire reads.
#
# Cursor serves Claude, GPT, Gemini, Grok, Kimi and its own Composer models
# to a Cursor account through its agent service at https://api2.cursor.sh.
# The service runs the agent loop itself and asks the client to run the
# tools. Requests carry the Cursor agent CLI's identity; the service gates
# protocol features on the client version.

(def id "The provider id, the key the sign-in is kept under, the slash command." "cursor")

(def endpoints
  "Every remote address the cell dials, and the sign-in's pacing (a test
  points these at a stand-in)."
  @{:base "https://api2.cursor.sh"
    :login "https://cursor.com/loginDeepControl"
    :poll "https://api2.cursor.sh/auth/poll"
    :refresh "https://api2.cursor.sh/oauth/token"
    :profile "https://cursor.com/api/auth/me"
    # seconds before the first poll; a 404 multiplies it by 1.2, up to the cap
    :poll-base-delay 1
    :poll-max-delay 10
    :poll-max-attempts 150
    # seconds between two heartbeats of a run
    :heartbeat-seconds 5})

(def client-version "The released Cursor agent CLI build whose protocol this client mirrors."
  "cli-2026.09.02-c22c1a3")

(def run-sse-path "The server-streaming half of a run over HTTP/1.1." "/agent.v1.AgentService/RunSSE")
(def bidi-append-path "The unary call each client message of a run rides." "/aiserver.v1.BidiService/BidiAppend")
(def usable-models-path "The account's runnable model roster." "/agent.v1.AgentService/GetUsableModels")

(def env-names
  "The environment variables a Cursor access token is read from, in order:
  the provider's own, then the one omp's discovery reads."
  ["CURSOR_ACCESS_TOKEN" "CURSOR_API_KEY"])

(def dialect "The wire the cell registers, and the api its bundled rows name." "cursor-agent")

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))

(defn client-headers
  "The headers every Cursor RPC carries (cursorClientHeaders)."
  [token &opt content-type]
  @{"content-type" (or content-type "application/proto")
    "authorization" (string "Bearer " token)
    "x-cursor-client-type" "cli"
    "x-cursor-client-version" client-version
    "x-ghost-mode" "true"})

# ------------------------------------------------------------ the models

(defn- bundled [name]
  (def d (try (json/decode (slurp (util/path-join cell-dir name))) ([_] nil)))
  (if (indexed? d) d @[]))

(def model-table "omp's bundled Cursor rows as the catalog reads them." (bundled "models.json"))
(def wire-table "omp's bundled Cursor rows as the wire reads them." (bundled "wire.json"))
(def models-by-id (tabseq [r :in model-table :when (string? (r "id"))] (r "id") r))
(def wire-by-id (tabseq [r :in wire-table :when (string? (r "id"))] (r "id") r))

(def rows "The bundled models as provider rows."
  (signin/model-rows (util/path-join cell-dir "models.json") {dialect dialect}))

(def discovered
  "Model id -> the max-mode marker the account's listing gave it, for a
  model the bundled rows do not carry."
  @{})

(defn env-token "The first token one of env-names holds, or nil." []
  (get (signin/env-key env-names) 1))

# ------------------------------------------- the model a round names on the wire

(def thinking-efforts "omp's THINKING_EFFORTS, weakest first."
  ["minimal" "low" "medium" "high" "xhigh" "max"])

(def effort-suffixes
  "The variant suffixes omp's taxonomy collapses a sibling id by:
  [SUFFIX EFFORT THINKING EXCEPT-BARE-PREFIX]."
  [["-thinking" nil true nil]
   ["-extra-high" "xhigh" false nil]
   ["-none" "off" false nil]
   ["-minimal" "minimal" false nil]
   ["-medium" "medium" false nil]
   ["-xhigh" "xhigh" false nil]
   ["-high" "high" false nil]
   ["-low" "low" false nil]
   ["-max" "max" false "qwen"]])

(def lane-suffixes "Cursor's parallel SKU lanes: they stay in the logical id." ["-fast"])

(defn bare-of "ID after its last slash." [id]
  (last (string/split "/" id)))

(defn suffix-rule
  "The longest effort-suffixes rule LOWER ends with, honouring each rule's
  bare-prefix exception; EFFORT-ONLY skips the thinking rule."
  [lower &opt effort-only]
  (def bare (bare-of lower))
  (var winner nil)
  (each rule effort-suffixes
    (def [suffix effort _ except] rule)
    (when (and (string/has-suffix? suffix lower)
               (not (and except (string/has-prefix? except bare)))
               (or effort (not effort-only))
               (or (nil? winner) (> (length suffix) (length (winner 0)))))
      (set winner rule)))
  winner)

(defn collapse-variant-id
  "[LOGICAL-ID EFFORT THINKING] of the Cursor wire id MODEL
  (collapseVariantId): the effort tier its suffix names, its lane kept."
  [model]
  (def lower (string/ascii-lower model))
  (if-let [rule (suffix-rule lower)]
    [(string/slice model 0 (- (length model) (length (rule 0)))) (rule 1) (rule 2)]
    (do
      (var out [model nil false])
      (each lane lane-suffixes
        (when (string/has-suffix? lane lower)
          (def trimmed (string/slice lower 0 (- (length lower) (length lane))))
          (when-let [er (suffix-rule trimmed true)]
            (def base (string/slice model 0 (- (length trimmed) (length (er 0)))))
            (when (and (pos? (length base)) (not (string/has-suffix? "/" base)))
              (set out [(string base (string/slice model (length trimmed))) (er 1) false])))))
      out)))

(defn max-mode-wire-id?
  "Whether WIRE-ID's effort tier is one Cursor serves in max mode
  (isCursorMaxModeWireId)."
  [wire-id]
  (truthy? (index-of ((collapse-variant-id wire-id) 1) ["xhigh" "max"])))

(defn- digit? [c] (and c (<= 48 c 57)))

(defn model-class
  "The lineage class of MODEL-ID: its bundled identity, else what its id says."
  [model-id]
  (or (get-in wire-by-id [model-id "class"])
      (let [m (string/ascii-lower (bare-of model-id))]
        (cond (or (and (string/has-prefix? "gpt-" m) (digit? (get m 4)))
                  (and (string/has-prefix? "o" m) (digit? (get m 1)))) "openai"
              (string/has-prefix? "claude" m) "anthropic"
              (or (string/find "kimi" m) (and (string/has-prefix? "k" m) (digit? (get m 1)))) "kimi"
              (string/find "grok" m) "xai"
              (string/has-prefix? "gemini" m) "gemini"))))

(defn k3?
  "Whether MODEL-ID is a Kimi K3 model, whose thinking replays (family k3)."
  [model-id]
  (if-let [family (get-in wire-by-id [model-id "family"])]
    (= family "k3")
    (truthy? (and (string? model-id)
                  (peg/find ~(* (+ (> -1 (+ "/" "-")) (not (> -1 1))) "k3" (+ -1 "-"))
                            (string/ascii-lower model-id))))))

(def fixed-parameters
  "Per exact wire id, the requestedModel parameters runtime/behavior.kdl
  pins: a bare composer-2.5 resolves to the Fast tier server-side unless told."
  {"composer-2.5" [["fast" "false"]]})

(defn model-reasoning? "Whether MODEL-ID thinks, as its row says; an unknown model may." [model-id]
  (if-let [row (models-by-id model-id)] (truthy? (row "reasoning")) true))

(defn model-efforts "The efforts MODEL-ID's bundled row declares." [model-id]
  (or (get-in models-by-id [model-id "efforts"]) []))

(defn round-effort
  "The effort a round on MODEL-ID asks for, or nil for thinking off: none
  for a model that does not think. omp refuses an effort the model does not
  take (requireSupportedEffort); here every turn carries an effort (medium
  when the operator chose none), so one the row does not list settles on
  its nearest listed rung below, else its weakest."
  [model-id effort]
  (when (and effort (not= effort "off") (model-reasoning? model-id))
    (def efforts (model-efforts model-id))
    (cond (or (empty? efforts) (index-of effort efforts)) effort
          (let [rank (or (catalog/effort-rank effort) 0)
                below (filter |(<= (or (catalog/effort-rank $) 0) rank) efforts)]
            (if (empty? below) (first efforts) (last below))))))

(defn wire-model-id
  "The wire id a round on MODEL-ID at EFFORT (nil: off) is routed to
  (resolveWireModelId): the row's effort routing, else its request id, else
  the id itself."
  [model-id effort]
  (def row (wire-by-id model-id))
  (or (get-in row ["routing" (or effort "off")])
      (get row "request")
      model-id))

(defn row-max-mode
  "The row's cursorMaxMode: :true, :false, or nil when it says nothing."
  [row model-id]
  (def v (when row (get row "max_mode")))
  (cond (not (nil? v)) (if v :true :false)
        (has-key? discovered model-id) (if (discovered model-id) :true :false)))

(defn resolve-max-mode
  "Whether the round sends WIRE-ID in max mode (resolveCursorMaxMode): the
  routed member's own marker, else the row's, else what the id's tier says."
  [model-id wire-id]
  (def row (wire-by-id model-id))
  (def routes (get row "max_routes"))
  (def routing (get row "routing"))
  (def marker (row-max-mode row model-id))
  (defn own-marker [x] (if marker (= marker :true) (max-mode-wire-id? x)))
  (cond
    (and (dictionary? routes) (not (nil? (get routes wire-id)))) (truthy? (get routes wire-id))
    (or (nil? routing) (= wire-id model-id)) (own-marker wire-id)
    (do
      (var routes-own-id (= (routing "off") model-id))
      (var inferred-max (and (string? (routing "off")) (max-mode-wire-id? (routing "off"))))
      (each effort thinking-efforts
        (def target (routing effort))
        (when (= target model-id) (set routes-own-id true))
        (when (and (string? target) (max-mode-wire-id? target)) (set inferred-max true)))
      (cond routes-own-id (own-marker wire-id)
            (and (= marker :true) (not inferred-max)) true
            (max-mode-wire-id? wire-id)))))

(defn resolve-wire-model
  "[MODEL-ID DETAILS-ID PARAMETERS MAX-MODE] the request names for WIRE-ID
  (resolveCursorWireModel): PARAMETERS [[ID VALUE] ...].

  Cursor validates the two ids apart: modelDetails keeps the account-usable
  sibling slug, requestedModel the base id with its parameters. MODE
  :discovered sends the wire id as it is, the retry after the service did
  not know the normalized pair."
  [model-id wire-id &opt mode]
  (def max-mode (resolve-max-mode model-id wire-id))
  (if (= mode :discovered)
    [wire-id wire-id [] max-mode]
    (let [[logical effort] (collapse-variant-id wire-id)
          fixed (fixed-parameters wire-id)]
      (cond
        (and effort (pos? (length logical)) (= "openai" (model-class logical))
             (or (= effort "off") (index-of effort thinking-efforts)))
        [logical wire-id (if (= effort "off") [] [["reasoning" effort]]) max-mode]
        fixed [wire-id wire-id fixed max-mode]
        [wire-id wire-id [] max-mode]))))

(defn tool-schema-projection?
  "Whether MODEL-ID's advertised tool schemas must be projected onto what
  Cursor's MCP catalog accepts (requiresCursorToolSchemaProjection)."
  [model-id]
  (truthy? (or (get-in wire-by-id [model-id "projection"])
               (string/find "fable" (string/ascii-lower (or model-id ""))))))
