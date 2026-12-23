# plan.janet -- what maps, through which seam, and the report.
#
# SPDX-License-Identifier: MIT
#
# A plan is the list of items an import would make, one per piece of the
# homes it read, each with a status -- `imported' (would, or did),
# `skipped' with its reason, `conflict' where this home already has one and
# --overwrite was not said, `error' -- and, for the imported ones, the
# action that lands it.  A dry run is the plan without its actions run;
# `apply' runs them in order and turns a failure into that item's error,
# never a stop.  Every action writes through the module that owns the
# destination: config.janet for config.jsonc, auth.json for keys, layer.janet
# for memories and skills, the cron cell's config section, the store for
# sessions (each exchange with its own clock).
#
# A plan reads MORE THAN ONE home, merged newest first, and the merge rules
# are the same for every world:
#
#   providers      union; the first world to name a provider wins it, and an
#                  endpoint never lands under a built-in's name
#   default model  the one the homes ran most, lately, on a key that comes
#                  over (tally.janet); else the newest world's pick whose
#                  provider can be reached
#   MCP servers    deduped by name and command
#   instructions   deduped by content hash
#   skills         first by world; a later collision is a conflict
#   memory         deduped by name, or by content hash for an unnamed entry
#   channels       one section per bot
#   sessions       every world's, newest first, under the budget
#
# and at every one of them a fact THIS home already holds wins.  Keys move
# with everything else -- a key lands in auth.json, a bot token in a 0600
# file under secrets/ -- and the report never shows a value.  Never brought:
# an OAuth grant, which is the other harness's client's, and an MCP server's
# secret env or header.

(import ../util)
(import ../json)
(import ../tui/format)
(import ../paths)
(import ../config)
(import ../secrets)
(import ../account)
(import ../layer)
(import ../git)
(import ../store)
(import ../cells)
(import ../provider)
(import ../knowledge)
(import ./text)
(import ./shape)
(import ./catalog)
(import ./worlds)
(import ./home)
(import ./source)
(import ./tally)
(import ./takeover)
(import ./transcripts)

(def kinds
  "The pieces, in the order they are planned and applied: what later ones
  stand on comes first. Upstream's `standing' is absent: this build pins no
  harness sections, so no retired carrier's pin is left to take off."
  ["providers" "instructions" "memory" "skills" "usage" "mcp" "channels" "cron" "sessions" "profiles"])

(defn kind-list [s] (source/kind-list s))

(defn add-item
  "Add one item to PLAN: KIND, STATUS and the members of OPTS (:fact :reason
  :source :destination :world :detail :action :keep)."
  [plan kind status &named fact reason src destination world detail action keep]
  (def item @{:kind kind :status status :reason reason
              :source (or src (and fact (fact :source)))
              :destination destination
              :world (or world (and fact (fact :world)))
              :detail (or detail @{}) :action action :keep keep})
  (array/push (plan :items) item)
  item)

(defn kind-wanted?
  "Whether the plan reads and lands KIND: named by ONLY when ONLY names
  anything, and never named by WITHOUT."
  [plan kind]
  (def only (plan :only))
  (and (or (empty? only) (some |(= (string/ascii-lower $) kind) only))
       (not (some |(= (string/ascii-lower $) kind) (plan :without)))))

(defn plan-facts
  "Every fact the plan's homes hold, newest home first; KIND narrows."
  [plan &opt kind]
  (def all-facts (mapcat |($ :facts) (plan :homes)))
  (if kind (filter |(= kind ($ :kind)) all-facts) all-facts))

(defn- v [fact key &opt none] (get-in fact [:value key] none))

(defn merge-facts
  "The facts of one id as one: each FILL key from the first fact that
  carries it, each UNION key's lists joined, the sources named together."
  [facts &named fill union from-end]
  (def from-end (if (nil? from-end) true from-end))
  (def head (first facts))
  (def value (table/clone (head :value)))
  (each f (slice facts 1)
    (each k (or fill []) (when (nil? (value k)) (put value k (v f k))))
    (each k (or union []) (put value k (text/distinct-list [;(or (value k) []) ;(or (v f k) [])]))))
  (def srcs (map |($ :source) facts))
  @{:kind (head :kind) :id (head :id) :world (head :world) :value value
    :source (string/join (if from-end (text/distinct-list srcs) (text/keep-last-distinct srcs)) ", ")})

(defn merged-facts
  "FACTS (KIND's by default) one per id, in the order the newest home first
  names them, each id's merged."
  [plan kind &named fill union from-end facts]
  (def facts (or facts (plan-facts plan kind)))
  (def order @[])
  (def groups @{})
  (each f facts
    (def id (f :id))
    (unless (groups id) (array/push order id) (put groups id @[]))
    (array/push (groups id) f))
  (map |(merge-facts (groups $) :fill fill :union union :from-end from-end) order))

(defn fact-with
  "FACT, named as read from SOURCE (its own when nil), with MEMBERS set in its value."
  [fact src & members]
  (def value (table/clone (fact :value)))
  (each [k x] (partition 2 members) (put value k x))
  @{:kind (fact :kind) :id (fact :id) :world (fact :world) :source (or src (fact :source)) :value value})

# --- what this home already holds -------------------------------------------

(defn config-present? [& path] (not (nil? (config/get-in path))))

(defn auth-key-present?
  "Whether this home already holds a key for ID."
  [id]
  (truthy? (secrets/saved-key id)))

# --- providers ----------------------------------------------------------------

(defn- builtin-serves?
  "Whether this build reaches provider ID as it would be written: a shipped
  provider (or a wire's own name) dialing BASE over SDK."
  [id sdk base-url]
  (when-let [b (catalog/builtin id)]
    (def own-sdk (provider/dialect-of id b))
    (def own-base (or (b "base_url") (provider/default-endpoints own-sdk)))
    (and (or (nil? base-url) (= (catalog/normalize-base base-url) (catalog/normalize-base own-base)))
         (or (nil? sdk) (= sdk own-sdk)))))

(defn plan-provider-entry
  "One providers.<ID> item: WHY says where an endpoint the home did not
  name came from, DIALERS the endpoints a key's name could have meant. A
  provider this build already serves as written needs no entry."
  [plan fact id sdk base-url models &named why dialers]
  (unless (builtin-serves? id sdk base-url)
    (def [status reason]
      (cond
        (nil? sdk)
        ["skipped" (string "no endpoint in the home"
                           (if (empty? (or dialers []))
                             (string " and models.dev does not carry " id)
                             (string " and " (string/join (map |(string (worlds/world-label ($ :world) :owner true) " " ($ :id)
                                                                         " (" (v $ :base) ", " (v $ :sdk) ")") dialers)
                                                          " and ")
                                     " dial its domain different ways"))
                           ": the key still lands, add providers." id ".base_url and .sdk to reach it")]
        (and (config-present? "providers" id) (not (plan :overwrite)))
        ["conflict" "providers entry already here (--overwrite replaces its members)"]
        ["imported" (string "sdk " sdk (if (empty? (or models [])) "" (string ", " (util/plural (length models) "model")))
                            (if why (string ", " why) ""))]))
    (add-item plan "providers" status :fact fact :reason reason
              :destination (string "providers." id)
              :action (fn []
                        (def entry @{"sdk" sdk})
                        (when base-url (put entry "base_url" base-url))
                        (unless (empty? (or models [])) (put entry "models" (map |@{"id" $} models)))
                        (config/set-in! ["providers" id] entry)))))

(defn endpoint-domain
  "URL's domain label -- `subrouter' for https://api.subrouter.ai/v1 -- or nil."
  [url]
  (when-let [[host] (shape/endpoint-host url)]
    (unless (all |(or (text/digit? $) (= $ 46)) host)
      (def labels (string/split "." host))
      (when (> (length labels) 1) (labels (- (length labels) 2))))))

(defn inferred-endpoint
  "[BASE SDK DIALERS] for FACT, a key read with no endpoint: the endpoint
  another provider of the homes dials on the domain the key's variable
  names, when they all dial it one way; else nil, nil and each that dials it."
  [plan fact]
  (def word (string/ascii-lower (or (first (filter |(not (empty? $)) (string/split "_" (string/replace-all "-" "_" (or (v fact :env) (fact :id)))))) "")))
  (def dialers (filter |(and (v $ :base) (v $ :sdk) (= word (endpoint-domain (v $ :base)))) (plan-facts plan :provider)))
  (def ways (text/distinct-list (map |(string (catalog/normalize-base (v $ :base)) " " (v $ :sdk)) dialers)))
  (if (= 1 (length ways))
    [(v (first dialers) :base) (v (first dialers) :sdk) dialers]
    [nil nil dialers]))

(defn joined-provider-facts
  "The plan's :provider facts, an endpoint that names the variable its key
  is read from holding that key; a key another id's endpoint took lands
  once, under that endpoint."
  [plan]
  (def facts (plan-facts plan :provider))
  (def spent @{})
  (defn key-holder [name] (find |(and (= name (v $ :env)) (v $ :key)) facts))
  (def joined
    (seq [f :in facts]
      (def name (v f :key-env))
      (def holder (and name (nil? (v f :key)) (key-holder name)))
      (if (nil? holder) f
        (let [same (= (holder :id) (f :id))]
          (unless same (put spent holder true))
          (fact-with f (unless same (string (f :source) ", " (holder :source))) :key (v holder :key))))))
  (filter |(not (spent $)) joined))

(defn homed-model-facts
  "The plan's :model facts, a pick naming the provider an endpoint of its
  world was moved off naming the id that endpoint landed under."
  [plan]
  (def moved (seq [f :in (plan-facts plan :provider) :when (v f :claimed)] [(f :world) (v f :claimed) (f :id)]))
  (seq [f :in (plan-facts plan :model)]
    (def to (text/keep-last-distinct (seq [[w c id] :in moved :when (and (= w (f :world)) (= c (v f :provider)))] id)))
    (if (= 1 (length to)) (fact-with f nil :provider (first to)) f)))

(defn placed-model-facts
  "The plan's :model facts, a pick naming no provider placed on the one
  provider of LANDED that serves it, the name the home wrote kept as
  :written; the providers of a pick served by more than one as :serving."
  [plan landed]
  (defn served [id name]
    (or (catalog/model-id id name)
        (when (some |(and (= id ($ :id)) (index-of name (or (v $ :models) []))) (plan-facts plan :provider)) name)))
  (seq [f :in (homed-model-facts plan)]
    (def name (v f :model))
    (if (v f :provider) f
      (let [serving (seq [id :in (reverse landed) :let [m (served id name)] :when m] [id m])]
        (if (= 1 (length serving))
          (fact-with f nil :provider (get-in serving [0 0]) :model (get-in serving [0 1]) :written name)
          (fact-with f nil :serving (map first serving)))))))

(defn tallied-model-facts
  "The plan's :tally facts that ran on a key this import lands or this home
  holds, as :model facts on the id that key is under, the tally as :tally,
  one per provider and model, the most used first."
  [plan landed]
  (def keyed (plan-facts plan :provider))
  (def signed (map |($ :world) (plan-facts plan :oauth)))
  (def picks @{})
  (def order @[])
  (each f (plan-facts plan :tally)
    (def {:provider prov :model model :score score :tokens tokens :days ds :last lst :effort effort} (f :value))
    (def ids (unless (and (nil? prov) (index-of (f :world) signed))
               (text/keep-last-distinct
                 (seq [a :in keyed
                       :when (and (= (a :world) (f :world))
                                  (if prov (or (= (a :id) prov) (= (v a :claimed) prov))
                                    (catalog/model-id (a :id) model)))]
                   (a :id)))))
    (def id (when (= 1 (length (or ids []))) (first ids)))
    (when (and id (or (index-of id landed) (auth-key-present? id)))
      (def name (or (catalog/model-id id model) model))
      (def k [id name])
      (if-let [held (picks k)]
        (let [t (held :tally)]
          (put held :tally @{:score (+ (t :score) score) :tokens (+ (t :tokens) tokens) :days (+ (t :days) ds)
                             :last (max (t :last) lst) :effort (or (t :effort) effort)
                             :worlds [;(t :worlds) (f :world)]}))
        (do (array/push order k)
          (put picks k @{:model name :provider id :source (f :source) :world (f :world)
                         :tally @{:score score :tokens tokens :days ds :last lst :effort effort :worlds [(f :world)]}})))))
  (def ranked (map last (sort (seq [[i k] :in (pairs order)] [(- (get-in picks [k :tally :score])) i k]))))
  (seq [k :in ranked :let [p (picks k)]]
    @{:kind :model :id (p :model) :world (p :world) :source (p :source)
      :value @{:model (p :model) :provider (p :provider) :tally (p :tally)}}))

(defn model-key
  "NAME as models compare across providers: no provider prefix, no `[1m]'
  or `@default' tail, dots as dashes, lowercase."
  [name]
  (def slash (last (string/find-all "/" name)))
  (def name (if slash (string/slice name (inc slash)) name))
  (def cut (find-index |(index-of $ [91 64]) name))
  (string/replace-all "." "-" (string/ascii-lower (string/slice name 0 (or cut (length name))))))

(defn served-model-id
  "The id provider ID serves the model NAME by, from its catalog or the
  list its home gave, or nil."
  [plan id name]
  (def k (model-key name))
  (or (catalog/model-id id name)
      (find |(= k (model-key $)) (sort (keys (or (catalog/models id) {}))))
      (some (fn [f] (and (= id (f :id)) (find |(= k (model-key $)) (or (v f :models) []))))
            (plan-facts plan :provider))))

(defn passed-over-model
  "When the homes ran another model than PICK more, on a credential that
  stays behind: the reason naming the providers this import lands that
  serve it. Else nil."
  [plan landed pick]
  (def scores @{})
  (def order @[])
  (each f (plan-facts plan :tally)
    (def k (model-key (v f :model)))
    (unless (scores k)
      (array/push order k)
      (put scores k @{:model (v f :model) :score 0 :tokens 0 :days 0 :worlds @[]}))
    (def held (scores k))
    (each m [:score :tokens :days] (put held m (+ (held m) (v f m))))
    (unless (index-of (f :world) (held :worlds)) (array/push (held :worlds) (f :world))))
  (def top (get (map last (sort (seq [[i k] :in (pairs order)] [(- (get-in scores [k :score])) i (scores k)]))) 0))
  (def picked (scores (model-key (v pick :model))))
  (when (and top (not= top picked) (> (top :score) (if picked (picked :score) 0)))
    (def routes (seq [id :in (reverse landed) :let [s (served-model-id plan id (top :model))] :when s]
                  (string id " as " s)))
    (def signed (some |(find (fn [f] (= $ (f :world))) (plan-facts plan :oauth)) (top :worlds)))
    (string (top :model) " is what " (string/join (map worlds/world-label (reverse (top :worlds))) " and ")
            " ran most lately (" (format/format-token-count (top :tokens)) " tokens over " (util/plural (top :days) "day") "), on "
            (if signed "a sign-in that stays there" "a key that did not come over") "; "
            (if (empty? routes)
              "no key here serves it: /models connects one"
              (string (string/join (slice routes 0 (min 3 (length routes))) ", ")
                      " serve" (if (> (length routes) 1) "" "s") " it, billed per token: /models picks it")))))

(defn plan-default-model [plan landed]
  (def facts (map last (sort (seq [[i f] :in (pairs (placed-model-facts plan landed))]
                               [(or (v f :depth) 99) i f]))))
  (def fact (or (first (tallied-model-facts plan landed))
                (find |(and (v $ :provider) (index-of (v $ :provider) landed)) facts)
                (find |(and (v $ :provider) (or (auth-key-present? (v $ :provider))
                                                 (config-present? "providers" (v $ :provider)))) facts)
                (find |(get (or (catalog/models (v $ :provider)) {}) (v $ :model)) facts)))
  (cond
    (nil? fact)
    (when-let [any (first (placed-model-facts plan landed))]
      (def {:model model :provider prov :serving serving} (any :value))
      (add-item plan "providers" "skipped" :fact any :destination "general.default_model"
                :reason (if prov
                          (string model " names " prov ", which no provider here can reach")
                          (string (worlds/world-label (any :world) :owner true) " " model " names no provider, and "
                                  (if (empty? (or serving []))
                                    "no key imported here serves it: pick a model in /models"
                                    (string (string/join serving " and ") " each serve it: pick one in /models"))))))
    (and (config-present? "general" "default_model") (not (plan :overwrite)))
    (add-item plan "providers" "conflict" :fact fact :destination "general.default_model"
              :reason (string "a default model is already set (--overwrite moves it to "
                              (v fact :provider) "/" (v fact :model) ")"))
    (let [{:provider prov :model model :written written :tally t} (fact :value)
          effort (when t (when (index-of (t :effort) provider/efforts) (t :effort)))
          passed (when t (passed-over-model plan landed fact))]
      (add-item plan "providers" "imported" :fact fact :destination "general.default_model"
                :reason (cond
                          t (string model " on " prov (if effort (string " at " effort " effort") "")
                                    ", the model " (string/join (map worlds/world-label (t :worlds)) " and ")
                                    " ran most lately: " (format/format-token-count (t :tokens)) " tokens over "
                                    (util/plural (t :days) "day") " of the last " tally/days ", last on "
                                    (string/slice (text/iso-time (t :last)) 0 10))
                          (nil? written) (string model " on " prov)
                          (= written model) (string model " on " prov ", the one imported provider that serves it")
                          (string model " on " prov ", for " (worlds/world-label (fact :world) :owner true) " " written))
                # the pick resolves before it is written: a provider this build
                # cannot dial is this item's error, not the first turn's
                :action (fn []
                          (config/invalidate)
                          (def spec (get (provider/providers) prov (when (provider/default-endpoints prov) {})))
                          (unless (and spec (provider/dialect-of prov spec model))
                            (text/fail prov " is no provider this build can dial: add providers." prov ".sdk"))
                          (config/set-in! ["general" "default_model"]
                                          (merge @{"provider" prov "model" model} (if effort {"effort" effort} {})))))
      (when passed
        (add-item plan "providers" "skipped" :destination "general.default_model" :reason passed)))))

(defn plan-providers [plan]
  # A box with no catalog cache yet: the plan needs its rows, so fetch it.
  (when-let [why (catalog/fetch!)]
    (array/push (plan :notes) (string "models.dev catalog: " why)))
  (def landed @[])
  (each f (merged-facts plan :provider :fill [:key :key-env :base :sdk :models] :facts (joined-provider-facts plan))
    (def {:id id :key-env key-env :base base :sdk sdk :models models} (f :value))
    (def key (or (v f :key) (when key-env (let [e (os/getenv key-env)] (unless (util/blank? e) e)))))
    (if (and (nil? key) (nil? base))
      (add-item plan "providers" "skipped" :fact f :destination (string "providers." id)
                :reason (if key-env (string "its key is read from " key-env ", which is not set here")
                          "no key and no endpoint of its own"))
      (do
        (def [inferred wire dialers]
          (if (and key (nil? base) (nil? sdk) (nil? (catalog/entry id)) (nil? (catalog/builtin id)))
            (inferred-endpoint plan f) [nil nil []]))
        # A provider only models.dev knows is reached here through an entry
        # carrying its catalog endpoint: this build reads no catalog to dial.
        (def listed (when (and (nil? base) (nil? inferred) (catalog/entry id) (nil? (catalog/builtin id)))
                      (catalog/base id)))
        (plan-provider-entry plan f id (or sdk wire) (or base inferred listed) models
                             :why (cond inferred (string "endpoint " inferred " from " (worlds/world-label ((first dialers) :world) :owner true)
                                                         " " ((first dialers) :id) ", on the domain "
                                                         (or (v f :env) id) " names")
                                        listed (string "endpoint " listed " from models.dev"))
                             :dialers (when (and (nil? inferred) (> (length dialers) 1)) dialers))
        (when (and key (not (empty? key)))
          (array/push landed id)
          (if (and (auth-key-present? id) (not (plan :overwrite)))
            (add-item plan "providers" "conflict" :fact f
                      :reason "a key for it is already saved here (--overwrite replaces it)"
                      :destination (string "auth.json api_keys." id))
            (add-item plan "providers" "imported" :fact f :reason (string "key from " (f :source))
                      :destination (string "auth.json api_keys." id)
                      :action (fn [] (account/save-provider-api-key id key))))))))
  # the grants that stay behind, so the operator knows what to connect again
  (def seen @{})
  (each f (plan-facts plan :oauth)
    (unless (seen (f :id))
      (put seen (f :id) true)
      (add-item plan "providers" "skipped" :fact f
                :reason (string "an OAuth grant of " (f :world) "'s own client; connect " (f :id) " again in /setup"))))
  (plan-default-model plan landed))

# --- instructions --------------------------------------------------------------

(def instructions-byte-limit "The bytes of UTF-8 a session reads of AGENTS.md." 65536)
(def max-harness-bytes "The characters a chat bot reads of SOUL.md." 65536)

(defn rules-heading-world? [world]
  (or (index-of world (worlds/world-names)) (string/has-prefix? "~" world) (util/absolute? world)))

(defn rules-heading
  "The heading FACT's text lands under: its world, or the path of a home
  read at one, and its file."
  [fact]
  (string "## " (if (worlds/find-world (fact :world)) (fact :world) (util/home-abbreviated (fact :world)))
          " — " (fact :source)))

(def- heading-peg (peg/compile ~(* "## " (<- (some (if-not (* " — " (if-not (set " \t\r\n") 1)) 1))) " — " (if-not (set " \t\r\n") 1))))

(defn rules-heading? [line]
  (when-let [m (peg/match heading-peg line)] (rules-heading-world? (m 0))))

(defn rules-pieces
  "TEXT, a rules file, as [[HEADING TEXT] ...]: what stands ahead of the
  first rules heading under nil, then each section from its heading on,
  blank lines trimmed off both ends of each."
  [s]
  (def pieces @[@[nil @[]]])
  (each line (string/split "\n" s)
    (def heading (string/trimr line "\r"))
    (when (rules-heading? heading) (array/push pieces @[heading @[]]))
    (array/push ((last pieces) 1) line))
  (seq [[h lines] :in pieces
        :let [body (string/trim (string/join lines "\n") "\n\r")]
        :when (not= body "")]
    [h body]))

(defn rules-text [pieces] (string/join (map |(string ($ 1) "\n") pieces) "\n"))

(defn- put-in-place [pieces heading text]
  (if (find |(= heading ($ 0)) pieces)
    (map |(if (= heading ($ 0)) [heading text] $) pieces)
    [;pieces [heading text]]))

(defn- fact-file
  "The file FACT was read from, as a reason names it."
  [plan fact]
  (def h (find |(= (fact :world) (home/home-world-name $)) (plan :homes)))
  (util/home-abbreviated
    (if h
      (let [r (first (h :roots))] (string (if (string/has-suffix? "/" r) r (string (util/dirname r) "/")) (fact :source)))
      (fact :source))))

(defn- import-again [fact]
  (if (worlds/find-world (fact :world))
    (string "nodecode import " (fact :world))
    (string "nodecode import --source " (util/home-abbreviated (fact :world)))))

(defn- too-long-reason
  "Why FACT's file, SIZE long, is left out: it is past LIMIT, what READER
  reads of it, whatever else is there."
  [plan fact size limit reader]
  (string "left out: " (fact-file plan fact) " is " (util/size-text size) ", past the "
          (util/size-text limit) " " reader " reads — trim it and run `" (import-again fact) "'"))

(defn- not-text-reason [plan fact]
  (string "left out: " (fact-file plan fact) " is not text — save it as UTF-8 and run `" (import-again fact) "'"))

(defn plan-instructions-file
  "One item per fact of FACTS, landing its text under its own heading in
  this home's file NAME: added after what the file holds, or in place of the
  section it landed before under --overwrite, and left out where it would
  take the file past LIMIT, what READER reads, sized by MEASURE. A PERSONA
  past the operator's own voice lands only under --overwrite."
  [plan name facts what reader limit measure persona]
  (def destination (util/path-join ((plan :settings) :home) name))
  (defn pieces-now [] (rules-pieces (or (util/slurp-or destination) "")))
  (defn plain [s] (string/replace-all "\r" "" s))
  (var pieces (pieces-now))
  (each fact facts
    (def heading (rules-heading fact))
    (def body (string/trim (v fact :text "") "\n\r"))
    (def section-text (string heading "\n\n" body))
    (def old (get (find |(= heading ($ 0)) pieces) 1))
    (def mine (when (and persona (not old)) (get (find |(nil? ($ 0)) pieces) 1)))
    (defn landed [ps]
      (put-in-place (if mine (filter |(not (nil? ($ 0))) ps) ps) heading section-text))
    (def size (measure (rules-text (landed pieces))))
    (def [status reason]
      (cond
        (v fact :not-text) ["skipped" (not-text-reason plan fact)]
        (v fact :size) ["skipped" (too-long-reason plan fact (v fact :size) limit reader)]
        (some |(string/find (plain body) (plain ($ 1))) pieces) ["skipped" (string "already in " name)]
        (and old (not (plan :overwrite)))
        ["conflict" (string name " already holds `" heading "', with other text (--overwrite replaces that section alone)")]
        (and mine (not (plan :overwrite)))
        ["conflict" (string name " holds a voice of your own, and your chat bots speak in one (--overwrite puts this one in its place)")]
        (> size limit)
        ["skipped" (if (> (measure body) limit)
                     (too-long-reason plan fact (measure body) limit reader)
                     (string "left out: with it " (util/home-abbreviated destination) " would be " (util/size-text size)
                             ", past the " (util/size-text limit) " " reader " reads — trim " (fact-file plan fact)
                             " or what is already there, and run `" (import-again fact) "'"))]
        (do (set pieces (landed pieces))
          ["imported" (string what "; " (cond old "replaced its own section" mine "in place of your own, under" "added under")
                              " `" heading "'" (if (or old mine) (string " (it was " (util/size-text (measure (or old mine))) ")") "")
                              "; with it " name " is " (util/size-text size) " of the " (util/size-text limit) " " reader " reads")])))
    (add-item plan "instructions" status :fact fact :reason reason :destination destination
              :action (fn [] (util/write-atomic destination (rules-text (landed (pieces-now))))))))

(defn plan-instructions [plan]
  (def seen @{})
  (def facts (seq [f :in (plan-facts plan :instructions) :when (not (seen (v f :hash)))]
               (put seen (v f :hash) true) f))
  (plan-instructions-file plan "AGENTS.md" (filter |(not (v $ :persona)) facts)
                          "rules every session reads" "a session" instructions-byte-limit length false)
  (plan-instructions-file plan "SOUL.md" (filter |(v $ :persona) facts)
                          "the voice your chat bots speak in; a terminal session does not read SOUL.md"
                          "a chat bot" max-harness-bytes util/char-count true))

# --- memory and skills: knowledge files ------------------------------------------
# A remembered entry becomes a memory and a skill a prose skill, kept as one
# NAME.md each in this home's knowledge cell (layer.janet), its origin, project
# and sources in its frontmatter; a run of them is one commit.

(def- name-peg (peg/compile ~(* (range "az" "09") (any (+ (range "az" "09") (set "._-"))) -1)))

(defn definable-name?
  "Whether NAME is a name a definition takes: lower case, digits and . _ -,
  never a number."
  [name]
  (and (string? name) (truthy? (peg/match name-peg name)) (nil? (scan-number name))))

(defn- kept-names [plan]
  (or (plan :kept)
      (let [t (tabseq [e :in (layer/knowledge) :when (e :name)] (string/ascii-lower (e :name)) e)]
        (put plan :kept t)
        t)))

(defn plan-keep
  "One item keeping KEEP, the knowledge file of NAME a FACT became: a
  conflict when NAME is no name a definition takes, a skip when this home
  keeps NAME already and the plan does not overwrite."
  [plan kind fact name keep reason]
  (cond
    (not (definable-name? name))
    (add-item plan kind "conflict" :fact fact :reason (string name " is not a name a definition takes; rename it by hand"))
    (and ((kept-names plan) (string/ascii-lower name)) (not (plan :overwrite)))
    (add-item plan kind "skipped" :fact fact :destination name :reason "already here (--overwrite replaces it)")
    (add-item plan kind "imported" :fact fact :destination name :reason reason :keep keep)))

(defn- body-lines [lines]
  (string/join (seq [s :in lines
                     line :in (if (= s "") [""] (text/lines-of s))]
                 (string/trimr line " \t\r"))
               "\n"))

(defn memory-entry
  "FACT, a remembered entry, as the knowledge file NAME: [KEEP REASON]."
  [fact name]
  (def value (fact :value))
  (def body (v fact :text))
  (def description (or (value :description) (text/one-line-of body 100)))
  (def type (when-let [t (value :type)] (find |(= (string/ascii-lower t) (string $)) layer/memory-types)))
  (def prose (if (string/has-prefix? description body) (string/slice body (length description)) body))
  (def lines [;(if (or (value :created) (value :updated))
                 [(string (if (value :created) (string "created " (value :created)) "")
                          (if (and (value :created) (value :updated)) " · " "")
                          (if (value :updated) (string "updated " (value :updated)) ""))
                  ""]
                 [])
              ;(if (empty? prose) [] [prose])])
  [@{:kind "memory" :name name :summary (util/one-line description) :type type :body (body-lines lines)
     :extra [["project" (value :project)]
             ["sources" (when (value :sources) (string/join (value :sources) ", "))]
             ["origin" (fact :world)]]}
   (string (if type (string type ": ") "") (text/clip description 80))])

(defn plan-memory
  "Each remembered entry a home holds, as a memory: its name, or a digest
  for one that names none. A second entry of one name is a conflict the
  report names, never a silent drop."
  [plan]
  (def seen @{})
  (each f (plan-facts plan :memory)
    (def name (string/ascii-lower (or (v f :name) (f :id))))
    (cond
      (v f :not-text)
      (add-item plan "memory" "skipped" :fact f :reason (not-text-reason plan f))
      (v f :size)
      (add-item plan "memory" "skipped" :fact f
                :reason (too-long-reason plan f (v f :size) home/text-byte-cap "an import"))
      (nil? (seen name))
      (do (put seen name (f :source))
        (def [keep reason] (memory-entry f name))
        (plan-keep plan "memory" f name keep reason))
      (v f :name)
      (add-item plan "memory" "conflict" :fact f :destination name
                :reason (string "a memory named " name " came from " (seen name) " first; rename one by hand")))))

(defn skill-project
  "The repository a skill belongs to when it sits in that repository's
  .nodecode/skills/, else nil: the home's own library is the operator's."
  [directory]
  (when-let [at (string/find "/.nodecode/skills/" directory)]
    (def root (string/slice directory 0 at))
    (when (and (not= (string/trimr root "/") (string/trimr (paths/account-home) "/"))
               (util/exists? (string root "/.git")))
      root)))

(defn skill-entry
  "FACT, a skill, as the prose skill of its name: [KEEP REASON]."
  [fact]
  (def name (fact :id))
  (def [fields body] (home/frontmatter (or (v fact :text) "")))
  (def [support named] (home/skill-support (v fact :directory)))
  (def description (or (home/field fields "description")
                       (let [l (text/one-line-of body 100)] (unless (empty? l) l))
                       name))
  (def lines [;(seq [[k x] :in (or fields []) :when (not (index-of (string/ascii-lower k) ["name" "description"]))]
                 (string k ": " x))
              ;(let [p (text/trimmed body)] (if (empty? p) [] [p]))
              ;support])
  [@{:kind "skill" :name name :summary (util/one-line description) :body (body-lines lines)
     :extra [["project" (skill-project (v fact :directory))] ["origin" (fact :world)]]}
   (string (text/clip (util/one-line description) 80)
           (if (empty? named) "" (string " (not carried: " (string/join named ", ") ")")))])

# --- skills linked, not copied ----------------------------------------------------
# An import brings a home's skills over without copying one: each library
# they sit in becomes one symbolic link in the linked-skills knowledge cell,
# and layer/knowledge reads every SKILL.md through it where it lives.  An edit
# made in the other harness is the skill here at its next read.

(def linked-skills-cell "The knowledge cell an import puts its links in." "linked-skills")

(var *link-skills*
  "Whether an import links skills: Windows, which makes no symbolic link,
  converts each instead."
  (not util/windows?))

(defn- real [p] (util/real-path p))

(defn skill-root
  "[ROOT HOME]: the root of one of PLAN's homes DIRECTORY sits in, nil when none."
  [plan directory]
  (def path (real directory))
  (var found nil)
  (when path
    (each h (plan :homes)
      (each r (h :roots)
        (def root (real r))
        (when (and root (util/path-within? path root))
          (set found [root h]) (break)))
      (when found (break))))
  found)

(defn skill-library
  "The folder a link brings the skill in DIRECTORY over by: the library
  holding its folder, or that folder itself when it is a home's root."
  [plan directory]
  (def folder (real directory))
  (if (= folder (get (skill-root plan directory) 0)) folder (util/dirname folder)))

(defn linked-skill?
  "Whether the skill FACT comes over as a link: always, but on Windows, for
  a skill a project's own .nodecode/skills/ holds, and for one a retired
  carrier holds."
  [plan fact]
  (def directory (v fact :directory))
  (and *link-skills*
       (nil? (skill-project directory))
       (let [h (get (skill-root plan directory) 1)]
         (not (and h (h :world) (not (empty? ((h :world) :retire))))))))

(defn library-link-name
  "LIBRARY as its link's name: its path under the agent home -- its last two
  folders when it sits elsewhere -- lowercased, each run of any other
  character one `-'."
  [library]
  (def home (string (string/trimr (or (real (worlds/agent-home)) (worlds/agent-home)) "/") "/"))
  (def rel (if (string/has-prefix? home library) (string/slice library (length home))
             (string/join (slice (filter |(not (empty? $)) (string/split "/" library)) -3) "/")))
  (string/trim (string/join (peg/match ~(any (+ (<- (some (+ (range "az" "09")))) (/ (some (if-not (+ (range "az" "09")) 1)) "-"))) (string/ascii-lower rel))) "-"))

(defn linked-library [link] (when (util/link? link) (real link)))

(defn defined-here
  "The :origin of the knowledge file kept here under NAME -- true when it
  names none -- nil when no file holds NAME."
  [plan name]
  (when-let [e ((kept-names plan) (string/ascii-lower name))]
    (unless (e :linked) (or (e :origin) true))))

(defn forget-definitions!
  "Forget each of NAMES, kept knowledge files, a commit per cell they sit in."
  [plan names world]
  (def by-cell @{})
  (each n names
    (when-let [e ((kept-names plan) (string/ascii-lower n))]
      (unless (by-cell (e :cell)) (put by-cell (e :cell) @[]))
      (array/push (by-cell (e :cell)) (e :name))))
  (eachp [cell ns] by-cell (layer/forget-knowledge! ns :topic cell :session (string world " import"))))

(defn plan-skill-links
  "Each library FACTS, skills, sit in, as one item linking it into the
  linked-skills cell: skipped when linked already, a conflict when its name
  is taken by a folder or, unless the plan overwrites, a link reaching
  another. A copy an earlier import made of a skill it links is forgotten; a
  knowledge file of the name kept here from anywhere else wins until
  --overwrite."
  [plan facts]
  (def cell (util/path-join (paths/cells-dir) linked-skills-cell))
  (def order @[])
  (def libraries @{})
  (each f facts
    (def lib (skill-library plan (v f :directory)))
    (unless (libraries lib) (array/push order lib) (put libraries lib @[]))
    (array/push (libraries lib) f))
  (each lib order
    (def fs (libraries lib))
    (def name (library-link-name lib))
    (def link (util/path-join cell name))
    (def linked (= (linked-library link) lib))
    (def world ((first fs) :world))
    (def held (text/distinct-list (seq [f :in fs :when (defined-here plan (f :id))] (string/ascii-lower (f :id)))))
    (def copies (filter |(= world (defined-here plan $)) held))
    (def own (filter |(not (index-of $ copies)) held))
    (def forget (if (plan :overwrite) held copies))
    (def note (when (and (not (empty? own)) (not (plan :overwrite)))
                (string (string/join own ", ") " kept here win" (if (> (length own) 1) "" "s")
                        " (--overwrite replaces " (if (> (length own) 1) "them" "it") ")")))
    (def keys-of [:fact (first fs) :src (util/home-abbreviated lib)
                  :destination (string linked-skills-cell "/" name) :detail @{:skills (length fs)}])
    (cond
      (and linked (empty? forget))
      (add-item plan "skills" "skipped" :reason (string "linked already" (if note (string "; " note) "")) ;keys-of)
      (and (not linked) (not (util/link? link)) (util/dir? link))
      (add-item plan "skills" "conflict" :reason "a folder of that name is in the cell; move it to link this one" ;keys-of)
      (and (not linked) (util/link? link) (not (plan :overwrite)))
      (add-item plan "skills" "conflict" :reason "a link of that name reaches another folder (--overwrite links this one)" ;keys-of)
      (add-item plan "skills" "imported"
                :reason (string (if linked "linked already"
                                  (string (util/plural (length fs) "skill")
                                          (if note "" (string ", read where " (if (> (length fs) 1) "they are" "it is")))))
                                (if (empty? copies) "" (string "; replaces the copy of " (string/join copies ", ") " kept here"))
                                (if (and (plan :overwrite) (not (empty? own))) (string "; " (string/join own ", ") " kept here forgotten") "")
                                (if note (string "; " note) ""))
                :action (fn []
                          (unless (empty? forget) (forget-definitions! plan forget world))
                          (unless linked
                            (layer/knowledge-cell cell)
                            (when (util/link? link) (util/rm-rf link))
                            (util/link-folder lib link))
                          link)
                ;keys-of))))

(defn plan-skills
  "Each skill a home holds: linked, each library of them one link read
  where it is, or where linked-skill? says no link can hold it, converted --
  a prose skill, SKILL.md's description its summary, its other frontmatter
  and its procedure the body, a small text file beside it carried along and
  anything else named."
  [plan]
  (def seen @{})
  (def rows (seq [f :in (plan-facts plan :skill)]
              (def first-world (seen (f :id)))
              (unless first-world (put seen (f :id) (f :world)))
              [f first-world]))
  (def linked (filter |(linked-skill? plan ($ 0)) rows))
  (def rest (filter |(not (index-of $ linked)) rows))
  (plan-skill-links plan (map first linked))
  (each [f first-world] rest
    (if first-world
      (add-item plan "skills" "conflict" :fact f
                :reason (string "a skill named " (f :id) " came from " first-world " first"))
      (let [[keep reason] (skill-entry f)]
        (plan-keep plan "skills" f (f :id) keep reason)))))

# --- MCP servers -----------------------------------------------------------------

(defn without-secrets
  "OBJECT, an MCP server's entry, less the members of its env and headers
  that are secrets; an emptied map goes too: [ENTRY LEFT], LEFT their names
  as `env A', `headers B'."
  [object]
  (def entry @{})
  (def left @[])
  (each k (sort (keys object))
    (def x (object k))
    (if (and (index-of k ["env" "headers"]) (dictionary? x))
      (let [kept @{}]
        (each n (sort (keys x))
          (if (shape/secret-member? n (x n)) (array/push left (string k " " n)) (put kept n (x n))))
        (unless (empty? kept) (put entry k kept)))
      (put entry k x)))
  [entry left])

(def fetching-runners
  {"npx" "npm" "bunx" "npm" "pnpx" "npm" "uvx" "PyPI" "pipx" "PyPI"
   "docker" "a container registry" "podman" "a container registry"})

(defn runner-name [command]
  (def base (string/ascii-lower (last (peg/match ~(any (+ (<- (some (if-not (set "/\\") 1))) 1)) command))))
  (if-let [m (peg/match ~(* (<- (to (* "." (+ "cmd" "exe" "bat") -1))) 1) base)] (m 0) base))

(defn masked-word
  "WORD with what could be a secret in it shown as `[set]': the value of a
  NAME=VALUE pair that is one, a URL's user and password."
  [word]
  (def eq (string/find "=" word))
  (def w (if (and eq (shape/secret-member? (string/slice word 0 eq) (string/slice word (inc eq))))
           (string (string/slice word 0 eq) "=[set]") word))
  (def at (string/find "://" w))
  (if-let [m (and at (peg/match ~(* (<- (thru "://")) (<- (some (if-not (+ (set "/@ \t\n") -1) 1))) "@" (<- (any 1))) w))]
    (string (m 0) "[set]@" (m 2))
    w))

(defn server-line
  "What the MCP server entry OBJECT would run, as the report says it: its
  command and, for a runner that fetches its package, the words up to that
  package and where it is fetched from, then how many arguments follow,
  never their text; else its url, masked."
  [object]
  (def command (object "command"))
  (if (nil? command)
    (masked-word (or (object "url") ""))
    (let [words [command ;(or (object "args") [])]
          start (if (and (= (runner-name command) "cmd") (= "/c" (string/ascii-lower (get words 1 "")))) 2 0)
          src (when-let [w (get words start)] (fetching-runners (runner-name w)))
          pkg (when src (find-index |(not (string/has-prefix? "-" $)) (slice words (inc start))))
          pkg (when pkg (+ pkg start 1))
          shown (min (length words) (if pkg (inc pkg) (inc start)))
          out @[]]
      (var hide false)
      (each word (slice words 0 shown)
        (array/push out (if hide "[set]" (masked-word word)))
        (set hide (and (string/has-prefix? "-" word) (not (string/find "=" word))
                       (truthy? (some |(string/find $ (string/ascii-lower word)) shape/secret-words)))))
      (def more (- (length words) shown))
      (string (string/join out " ")
              (if (> more 0) (string " " (if (> shown 1) (string "and " more " more") (string "with " more))
                                     " argument" (if (= more 1) "" "s")) "")
              (if src (string " (fetched from " src ")") "")))))

(defn- on-path? [command]
  (and (string? command) (not (empty? command))
       (if (string/find "/" command) (util/exists? command) (truthy? (util/which command)))))

(defn- current-cell
  "NAME's loaded record when it was loaded from this home's cells folder, else nil."
  [name]
  (def rec (get-in cells/state [:cells name]))
  (when (and rec (= :loaded (rec :status)) (= (rec :dir) (util/path-join (paths/cells-dir) name)))
    rec))

(defn- need-cell
  "Make sure cell NAME is installed in this home and loaded from it."
  [name]
  (unless (util/dir? (util/path-join (paths/cells-dir) name)) (cells/install name))
  (unless (current-cell name) (cells/reload-cell name))
  (unless (current-cell name) (error (string "the " name " cell did not load"))))

(defn- cell-binding
  "The value SYM is bound to in loaded cell NAME's environment."
  [name sym]
  (def b (get-in (current-cell name) [:env sym]))
  (unless b (error (string "the " name " cell has no " sym)))
  (if (b :ref) ((b :ref) 0) (b :value)))

(defn plan-mcp
  "Each MCP server a home declares, landing off under mcp.servers.<name>,
  its secret env and headers left in its home and named. An imported server
  lands off: a launch would otherwise start every one, and npx and uvx
  would fetch and run their packages unasked. Applying installs the mcp
  cell when this home lacks it."
  [plan]
  (def seen @{})
  (each f (plan-facts plan :mcp)
    (def name (f :id))
    (def object (v f :object))
    (def command (object "command"))
    (def url (object "url"))
    (def k (string name " " (or command url)))
    (unless (seen k)
      (put seen k true)
      (def [status reason]
        (cond
          (and (config-present? "mcp" "servers" name) (not (plan :overwrite)))
          ["conflict" "already here (--overwrite replaces its members)"]
          (not (or command url))
          ["skipped" "names neither a command nor an http(s) url, so there is nothing to start"]
          (and command (not (on-path? command)))
          ["skipped" (string command " is not on this box's PATH")]
          ["imported" (string (server-line object) "; lands off: /mcp on " name " starts it"
                              (string/join (map |(string "; " $) (or (v f :notes) []))))]))
      (add-item plan "mcp" status :fact f :reason reason :destination (string "mcp.servers." name)
                :action (fn []
                          (need-cell "mcp")
                          (def [entry] (without-secrets object))
                          (put entry "enabled" false)
                          (config/set-in! ["mcp" "servers" name] entry)))
      (def [_ left] (without-secrets object))
      (when (and (= status "imported") (not (empty? left)))
        (add-item plan "mcp" "skipped" :fact f :destination (string "mcp.servers." name)
                  :reason (string "left out, being secrets: " (string/join left ", ")
                                  ". They stay in that home. The mcp folder takes env and headers only from config.jsonc, so add them under mcp.servers."
                                  name " in " (util/home-abbreviated (paths/config-path)) " yourself, and chmod 600 that file"))))))

# --- channels ---------------------------------------------------------------------

(defn plan-takeover-units
  "The systemd user units the plan's worlds declare, deduped."
  [plan]
  (text/distinct-list (seq [h :in (plan :homes) :let [w (h :world)] :when (and w (w :takeover-unit))]
                        (w :takeover-unit))))

(defn plan-takeover-unit
  "The one unit a takeover stops: the first of the plan's units that
  :running says is up, or nil when none is -- a gateway outside its unit is
  not stopped from here."
  [plan]
  (find (fn [unit] (some |(string/find unit $) (plan :running))) (plan-takeover-units plan)))

(defn plan-channel
  "One channels.<PLATFORM> section from what a home carries: the token in a
  0600 file under this home's secrets/, the allowlists, the home chat, and
  the platform's channel cell started afresh so it reads the section as
  written."
  [plan fact]
  (def {:platform platform :token token :token-file token-file :users users :chats chats :left left
        :disabled disabled :token-env token-env :token-field token-field :chats-key chats-key} (fact :value))
  (def destination (string "channels." platform))
  # A bot switched off in its home is not polled there: it lands off, and nothing holds it.
  (def running (and (not (empty? (plan :running))) (not disabled)))
  (def unit (plan-takeover-unit plan))
  (def takeover (truthy? (and running (plan :takeover) unit)))
  (def held (and running (not takeover)))
  (def cell (string "channel-" platform))
  (def shipped (truthy? (cells/shipped cell)))
  (def refusal
    (cond (and (config-present? "channels" platform) (not (plan :overwrite)))
          ["conflict" "section already here (--overwrite replaces its members)"]
          (nil? token)
          ["skipped" (if token-file (string "its token file " token-file " cannot be read")
                       (string "an allowlist but no " token-env " in the home"))]
          (and (empty? users) (empty? chats))
          ["error" (string "no allowlist in the home: a channel never starts open to the world"
                           (string/join (map |(string "; " $) left)))]))
  (if refusal
    (add-item plan "channels" (refusal 0) :fact fact :reason (refusal 1) :destination destination)
    (let [file (paths/home "secrets" (string "channels." platform "." token-field))
          section @{token-field file}
          base (string (util/plural (length users) "user") ", " (util/plural (length chats) "chat") ", token in a 0600 file")
          # A platform whose cell this build does not ship: its section waits for it.
          waiting (if shipped "" (string "; this build ships no " cell " cell yet, so the section waits in config.jsonc"))
          tail (string waiting (string/join (map |(string "; " $) left)))]
      (unless (empty? users) (put section "allowed_users" users) (put section "owner" users))
      (unless (empty? chats) (put section chats-key chats))
      (each [k field] [[:require-mention "require_mention"] [:reactions "reactions"]]
        (def flag (v fact k))
        (unless (nil? flag) (put section field (not= flag false))))
      (var item nil)
      (set item
           (add-item plan "channels" "imported" :fact fact :destination destination
                     :detail (merge (if running @{:bot true} @{}) (if held @{:held true} @{}))
                     :reason (string base
                                     (cond disabled (string "; off in " (fact :world) ", so it lands off")
                                           held "; off while the other harness runs this bot — it comes on by itself once that gateway stops"
                                           takeover (string "; live once " unit " is stopped")
                                           "")
                                     tail)
                     :action (fn []
                               (def off (truthy? (or disabled held (and takeover (not (plan :stopped))))))
                               (when (and off (not held) (not disabled))
                                 (put item :reason (string base "; off: a foreign gateway still runs, so it comes on by itself once that gateway stops" tail)))
                               (put section "enabled" (not off))
                               (util/mkdirp (util/dirname file))
                               (util/write-atomic file (string token "\n"))
                               (util/owner-only! file 8r600)
                               (config/set-in! ["channels" platform] section)
                               (takeover/set-held platform (and off (not disabled)))
                               (when shipped (takeover/*ensure-cell* cell))))))))

(def bot-merge [:fill [:token :token-file :disabled :require-mention :reactions] :union [:users :chats :left] :from-end false])

(defn bot-groups
  "The plan's :channel facts as bots, newest first, each an array of one
  bot's facts: one home's are one bot's, and homes that hold the same token
  are one bot."
  [plan]
  (def groups @[])
  (each h (plan :homes)
    (each f (merged-facts plan :channel :facts (filter |(= :channel ($ :kind)) (h :facts)) ;bot-merge)
      (if-let [g (and (v f :token) (find |(and (= (f :id) ((first $) :id)) (= (v f :token) (v (first $) :token))) groups))]
        (array/push g f)
        (array/push groups @[f]))))
  groups)

(defn plan-channels [plan]
  (def kept @{})
  (def mark (length (plan :items)))
  (each group (bot-groups plan)
    (def f (merge-facts group ;bot-merge))
    (def platform (v f :platform))
    (def rival (and (v f :token) (kept platform)))
    (def ws (text/distinct-list (map |($ :world) group)))
    (if (and rival (not (and (config-present? "channels" platform) (not (plan :overwrite)))))
      (add-item plan "channels" "conflict" :fact f :destination (string "channels." platform)
                :reason (string (string/join rival " and ") " and " (string/join ws " and ") " both have a "
                                (util/capitalized platform)
                                " bot; kept " (string/join rival " and ") ", left " (string/join ws " and ") "'s out"))
      (do (when (v f :token) (put kept platform ws))
        (plan-channel plan f))))
  # The takeover goes in ahead of the sections it frees, so it runs before
  # them -- and only when one of them is a bot to free.  Two long-pollers on
  # one bot token fight.
  (def new (array/slice (plan :items) mark))
  (def unit (plan-takeover-unit plan))
  (when (and (not (empty? (plan-takeover-units plan))) (plan :takeover) (not (empty? (plan :running)))
             (some |(get-in $ [:detail :bot]) new))
    (def item
      (if unit
        (let [item @{:kind "channels" :status "imported" :source unit :detail @{}
                     :reason (string "stop and disable it, so the bots answer from here; `systemctl --user enable --now "
                                     unit "' gives them back")}]
          (put item :action
               (fn []
                 (def done (takeover/*gateway-stop* unit))
                 (def left (takeover/*running-probe* (plan-takeover-units plan)))
                 (put plan :stopped (empty? left))
                 (put item :reason (string done "; `systemctl --user enable --now " unit "' gives the bots back"
                                           (if (empty? left) ""
                                             (string "; still running: " (first left) ", so the bots come on by themselves once it stops"))))))
          item)
        @{:kind "channels" :status "skipped" :source (first (plan :running)) :detail @{}
          :reason "a foreign gateway outside its systemd unit is not stopped from here; its bots land off and come on by themselves once it stops"}))
    (array/insert (plan :items) mark item)))

# --- cron -------------------------------------------------------------------------

(defn- cron-job-names
  "The names of the jobs the cron cell holds: its live registry when loaded
  from this home, else its registry file."
  []
  (if (current-cell "cron")
    (map |($ :name) (cell-binding "cron" 'jobs))
    (let [doc (try (json/decode (or (util/slurp-or (paths/home "cron" "jobs.json")) "{}")) ([_] {}))
          jobs (and (dictionary? doc) (get doc "jobs"))]
      (if (indexed? jobs) (map |(and (dictionary? $) (get $ "name")) jobs) []))))

(defn plan-cron
  "Each scheduled prompt a home holds, as a job of the cron cell, added
  through the cell's own verb: its schedule as the home wrote it (a cron
  expression, every N, or a one-time instant), its model carried, and a job
  off there landing paused."
  [plan]
  (def seen @{})
  (each f (plan-facts plan :cron)
    (def {:name name :schedule schedule :prompt the-prompt :model model :enabled enabled} (f :value))
    (unless (seen name)
      (put seen name true)
      (cond
        (nil? the-prompt)
        (add-item plan "cron" "skipped" :fact f :reason "a script- or skill-only job; recreate it around a prompt")
        (index-of name (cron-job-names))
        (add-item plan "cron" "skipped" :fact f :reason "already here")
        (add-item plan "cron" "imported" :fact f :destination name
                  :reason (string schedule (if enabled "" ", paused"))
                  :action (fn []
                            (need-cell "cron")
                            (def added ((cell-binding "cron" 'add-job) schedule the-prompt :name name :model model))
                            (unless enabled ((cell-binding "cron" 'pause) (added :id)))))))))

# --- profiles ---------------------------------------------------------------------

(defn plan-profiles
  "A foreign profile is a whole home of its own: it is made here, empty, and
  the item says the one command that imports the rest under its own home."
  [plan]
  (each h (plan :homes)
    (def found @[])
    (each r (h :roots)
      (def dir (util/path-join r "profiles"))
      (when (and (string/has-suffix? "/" r) (util/dir? dir))
        (each sub (util/list-dir dir)
          (when (and (not (home/hidden-name? sub)) (util/dir? (util/path-join dir sub)))
            (array/push found [sub (util/path-join dir sub)])))))
    (each [name directory] (sort-by first found)
      (def command (string "nodecode -p " name " import " (home/home-world-name h) " --source " (string/trimr directory "/")))
      (defn add [status reason &opt destination action]
        (add-item plan "profiles" status :world (home/home-world-name h) :reason reason
                  :src (string "profiles/" name) :destination destination :action action))
      (cond
        (not (paths/profile-name? name)) (add "error" (string/format "%j is not a profile name here (a-z, 0-9, _ and -)" name))
        (index-of name paths/reserved-profile-names) (add "skipped" "a reserved name here")
        (util/dir? (paths/profile-home name))
        (add "skipped" (string "already here; its own import is `" command "'") (paths/profile-home name))
        (add "imported" (string "an empty home; then `" command "' brings its config, memory, skills and sessions")
             (paths/profile-home name) (fn [] (util/mkdirp (paths/profile-home name))))))))

# --- sessions ---------------------------------------------------------------------

(defn- append-at [st sid type payload at &named turn-id command-id]
  (store/append st sid type payload :turn-id turn-id :command-id command-id :occurred-at at))

(defn record-session!
  "RECORD, a foreign conversation, into the store ST as session ID: created,
  titled, and each exchange one settled turn stamped with its own clock."
  [st id record]
  (def started (or (record :started-at) (get (first (record :exchanges)) :at)))
  (append-at st id "session.created" @{"cwd" (record :cwd) "kind" "import" "recorder" (record :world)
                                      "model" (when (string? (record :model)) (record :model))} started)
  (when (record :title) (append-at st id store/title-kind @{"title" (record :title)} started))
  (eachp [i x] (record :exchanges)
    (def tid (util/random-id "t-" 8))
    (def cid (util/random-id "c-" 8))
    (def at (x :at))
    (def model (when (string? (record :model)) (record :model)))
    (append-at st id "turn.input_committed"
               @{"role" "user" "message" (x :input) "prompt-id" cid "sequence" 1 "disposition" "recorded"
                 "content" @[@{"type" "text" "text" (x :input)}]}
               at :turn-id tid :command-id cid)
    (append-at st id "turn.started" @{"input" (x :input) "kind" "recorded" "model" model} at :turn-id tid :command-id cid)
    (append-at st id "turn.assistant_message_completed"
               @{"role" "assistant" "message" @{"role" "assistant" "content" (x :answer)}
                 "blocks" @[@{"type" "text" "text" (x :answer)}] "stop_reason" "stop" "model" model}
               at :turn-id tid :command-id cid)
    (append-at st id "turn.completed"
               (merge @{"turn-number" (inc i) "message-count" (* 2 (inc i)) "rounds" 0 "recorder" (record :world)}
                      (if model {"model" model} {})
                      (if (int? (x :elapsed-ms)) {"elapsed-ms" (x :elapsed-ms)} {}))
               at :turn-id tid :command-id cid)))

(defn plan-sessions [plan]
  (def st ((plan :settings) :store))
  (each f (plan-facts plan :sessions)
    (def id (f :id))
    (def r (v f :record))
    (if (and st (store/session st id))
      (add-item plan "sessions" "skipped" :fact f :destination id :reason "already here")
      (add-item plan "sessions" "imported" :fact f :destination id
                :reason (string (util/plural (length (r :exchanges)) "exchange")
                                (if (> (r :dropped) 0) (string ", " (util/plural (r :dropped) "prompt") " without an answer dropped") "")
                                (if (r :title) (string ": " (r :title)) ""))
                :action (fn []
                          (unless st (text/fail "no store is open to record sessions into"))
                          (record-session! st id r))))))

# --- usage -------------------------------------------------------------------------

(defn plan-usage
  "The use a home's ledgers record, into this organism's use ledger as it
  happened -- views, keeps, sightings -- once: lines already brought from a
  world are not brought again."
  [plan]
  (def facts (plan-facts plan :usage))
  (unless (empty? facts)
    (def worlds-of (text/distinct-list (map |($ :world) facts)))
    (def here (seq [l :in (string/split "\n" (or (util/slurp-or (knowledge/ledger-path)) ""))
                    :let [line (try (json/decode l) ([_] nil))]
                    :when (dictionary? line)]
                line))
    (if (some |(index-of ($ "imported") worlds-of) here)
      (add-item plan "usage" "skipped" :reason "already here" :destination "usage.jsonl")
      (add-item plan "usage" "imported" :destination "usage.jsonl"
                :reason (string (util/plural (length facts) "line") " of use: views, keeps and sightings")
                :action (fn []
                          (each f facts
                            (def value (f :value))
                            (knowledge/note-use (value :name) (value :kind) :session (value :session)
                                                :at (value :at) :extra {"imported" (f :world)})))))))

# --- the plan ------------------------------------------------------------------------

(def planners
  {"providers" plan-providers "instructions" plan-instructions "memory" plan-memory "skills" plan-skills
   "usage" plan-usage "mcp" plan-mcp "channels" plan-channels "cron" plan-cron "sessions" plan-sessions "profiles" plan-profiles})

(defn make-plan
  "The plan for SOURCE -- a world name, a path, a repository (its skills
  and MCP servers alone), or nil for every world on the box -- over every
  kind, or ONLY the named ones, leaving out WITHOUT's; OVERWRITE replaces
  what is already here; a relative path is read against BASE. Nothing is
  written."
  [settings &named src base overwrite only without keep-running]
  (def repository (and (string? src) (not (worlds/find-world src)) (source/parse-source src base)))
  (def homes
    (if (or (nil? src) (index-of (string/ascii-lower (string src)) ["" "all"]))
      (let [found (worlds/detect)]
        (when (empty? found)
          (text/fail "no coding-agent home found on this box (looked for " (string/join (worlds/world-names) ", ") ")"))
        (map |(home/open-home (get-in $ [:world :name]) settings) found))
      (map |(home/open-home $ settings base) (if (indexed? src) src [src]))))
  (def plan @{:homes homes :settings settings :overwrite overwrite
              :only (if repository (source/narrowed-kinds only) (or (kind-list only) []))
              :without (or (kind-list without) [])
              :items @[] :running @[] :notes @[]
              # Stop a foreign gateway polling the bots, unless --keep-running.
              :takeover (not keep-running) :stopped false})
  (home/read-homes homes
                   :sessions (kind-wanted? plan "sessions")
                   :read-text (truthy? (some |(kind-wanted? plan $) ["instructions" "memory" "skills" "usage"]))
                   :tally (kind-wanted? plan "providers")
                   :budget (settings :session-budget))
  # Only a plan that brings bots over asks after a foreign gateway.
  (when (kind-wanted? plan "channels")
    (put plan :running (try (takeover/*running-probe* (plan-takeover-units plan)) ([_] @[]))))
  (each kind kinds
    (when (kind-wanted? plan kind)
      (try ((planners kind) plan)
        ([e] (add-item plan kind "error" :reason (text/error-text e))))))
  plan)

(defn- keep-run!
  "The knowledge files of RUN, imported items each, written and committed
  once, a failure that item's error."
  [run]
  (unless (empty? run)
    (def worlds-of (text/distinct-list (map |($ :world) run)))
    (each item run
      (def k (item :keep))
      (try (layer/keep-knowledge! (k :kind) (k :name) (k :summary) (k :body)
                                  :type (k :type) :extra (k :extra) :commit false)
        ([e] (put item :status "error") (put item :reason (text/error-text e)))))
    (when (git/available?)
      (try (git/commit-all (layer/memory-dir)
                           (string "keep " (util/plural (length run) "definition") " [" (string/join worlds-of ", ") " import]"))
        ([e] nil)))
    (array/clear run)))

(defn write-report
  "The report as a file under this home's import/, named by the clock."
  [plan report-text]
  (def p (paths/home "import" (string "report-" (string/replace-all ":" "-" (util/iso-time)) ".txt")))
  (try (do (util/mkdirp (util/dirname p))
         (put plan :report-path p)
         (util/write-atomic p (report-text plan)))
    ([_] (put plan :report-path nil)))
  plan)

(defn apply-plan
  "Run every imported item's action, in order; a failure is that item's
  error and the next item still runs. A run of knowledge files is written
  and committed together before the next action runs. PROGRESS, when given,
  is called with \"importing\" and the item as each starts, and with
  \"finished\" once it is done (a knowledge file once its run is
  committed)."
  [plan &opt progress]
  (def run @[])
  (defn notify [phase item] (when progress (progress phase item)))
  (defn finish-run []
    (def kept (array/slice run))
    (keep-run! run)
    (each item kept (notify "finished" item)))
  (each item (plan :items)
    (when (= "imported" (item :status))
      (unless (item :keep) (finish-run))
      (notify "importing" item)
      (if (item :keep)
        (array/push run item)
        (do
          (when (item :action)
            (try ((item :action))
              ([e] (put item :status "error") (put item :reason (text/error-text e)))))
          (notify "finished" item)))))
  (finish-run)
  (put plan :applied true)
  plan)

# --- the report -----------------------------------------------------------------------

(defn summary-counts [plan]
  (seq [s :in ["imported" "skipped" "conflict" "error"]] [s (count |(= s ($ :status)) (plan :items))]))

(defn summary-line [plan]
  (def [[_ imported] [_ skipped] [_ conflicts] [_ errors]] (summary-counts plan))
  (string imported " " (if (plan :applied) "imported" "to import") " · " skipped " skipped · "
          (util/plural conflicts "conflict") " · " (util/plural errors "error")))

(defn plan-source-line
  "The homes the report names: the ones that actually held something."
  [plan]
  (def held (filter |(not (empty? ($ :facts))) (plan :homes)))
  (def names (map |($ :name) (if (empty? held) (plan :homes) held)))
  (if (empty? names) "nothing" (util/and-list names)))

(defn report-text
  "The report: the source, the summary, then one line per item."
  [plan]
  (def out @"")
  (buffer/push out "import: " (plan-source-line plan) (if (plan :applied) "" " (dry run — nothing written)") "\n")
  # The summary right under the source: a long report is cut from its foot.
  (buffer/push out "summary: " (summary-line plan) "\n")
  (unless (empty? (plan :running))
    (buffer/push out "another gateway: running — " (string/join (plan :running) "; ") "\n"))
  (each item (plan :items)
    (buffer/push out "  [" (item :kind) "] "
                 (if (and (= "imported" (item :status)) (not (plan :applied))) "would import" (item :status))
                 (if (item :source) (string " " (item :source)) "")
                 (if (and (item :destination) (not (empty? (item :destination))))
                   (string " → " (util/home-abbreviated (item :destination))) "")
                 (if (item :reason) (string " — " (item :reason)) "")
                 "\n"))
  (each h (plan :homes)
    (each note (h :notes) (buffer/push out "  [note] " (home/home-world-name h) ": " note "\n")))
  (each note (plan :notes) (buffer/push out "  [note] " note "\n"))
  (when (plan :report-path)
    (buffer/push out "report: " (util/home-abbreviated (plan :report-path)) "\n"))
  (string out))

# --- as JSON ---------------------------------------------------------------------------

(defn item-json
  "ITEM as the import's route answers it."
  [item]
  @{"kind" (item :kind) "status" (item :status) "reason" (or (item :reason) "")
    "source" (or (item :source) "") "destination" (or (item :destination) "") "world" (or (item :world) "")})

(defn sessions-left?
  "Whether PLAN was told to leave the conversations where they are while a
  home it reads carries some: the one line that tells the operator they are
  not lost."
  [plan]
  (and (not (kind-wanted? plan "sessions"))
       (truthy? (some |(not (empty? (transcripts/session-stores $ home/skip-directory?))) (plan :homes)))))

(defn plan-json
  "The plan as the import's route answers it: the summary counts, the items,
  the worlds read, what says a foreign gateway runs, the bots it also polls,
  the unit a takeover stops, the unmapped files, the worlds whose sign-in is
  a grant this organism cannot reuse, and the report."
  [plan]
  @{"summary" (tabseq [[k n] :in (summary-counts plan)] k n)
    "applied" (truthy? (plan :applied))
    "worlds" (map home/home-world-name (plan :homes))
    "items" (map item-json (plan :items))
    "running" (plan :running)
    "bots" (seq [i :in (plan :items) :when (get-in i [:detail :bot])] (i :destination))
    "takeover" (or (plan-takeover-unit plan) :null)
    "unmapped" (mapcat |($ :unmapped) (plan :homes))
    "grants" (text/distinct-list (seq [h :in (plan :homes) :when (find |(= :oauth ($ :kind)) (h :facts))] (h :name)))
    "sessions_left" (sessions-left? plan)
    "report" (report-text plan)
    "report_path" (or (plan :report-path) :null)
    "status_text" (summary-line plan)})
