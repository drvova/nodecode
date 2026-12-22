# setup.janet -- the setup walk: /setup, `nodecode setup` and a first
# launch that has no provider or no default model.  Other coding agents'
# homes are offered for import first, then the walk's numbered steps:
# 1. a provider (its key saved and checked), 2. the default model, 3. its
# reasoning effort; it ends on a last page saying what it did and what to
# check first.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/setup.lisp: the same stages and words ("Looking for
# other coding agents…", "Choose provider", "Choose model", "Choose
# reasoning effort", each with its "step N/3", the ready page's Start row and
# its "type a task" line, the caveats that hold it), Left and Right moving
# the walk a step.  The import offer reads this box's agent homes
# (import/worlds) and lands one through the organism's import op, as
# `nodecode import` does.
#
# The import is offered a home at a time (one row per home found): a
# preview, then Import, Only some of it (the kinds the plan brings as a
# checklist, every one ticked, planned again over the ticked ones), or
# Skip.  Import lands the providers while the walk waits and every other
# kind the plan brings behind it, said on the last page when it lands (or
# in a toast once the walk is over).  As upstream's, the walk leaves a home's
# conversations where they are, and says so when it has any: /import
# --only sessions brings them over.  Narrowed, said here: nodecode.ai's
# sign-in is /login, not a row of the provider step.

(import ../util)
(import ../paths)
(import ../json)
(import ../config)
(import ../provider)
(import ../import/worlds)
(import ./dialog)
(import ./composer)
(import ./toast)
(import ./models)
(import ./transcript/layout :as lay)

(def seg lay/seg)
(def row dialog/picker-row)

(def setup-try-text
  "Where to begin when nothing is missing: the last page's Start row."
  "type a task, such as \"what is in this folder?\"")

(var admin-call "(fn [model op args then]): tui/commands' admin call." nil)

(defn make-run
  "One walk's record: what it connected, picked and found, for the last page."
  []
  @{:providers @[] :model nil :notes @[] :caveats @[] :steps [:provider :model :effort] :ledger @[] :report nil})

(defn note
  "Note TEXT on RUN's last page; a later word on the same thing (`reasoning
  effort: …', chosen again on the way back) takes the earlier one's place."
  [run text]
  (def topic (when-let [i (string/find ": " text)] (string/slice text 0 (+ i 2))))
  (def at (and topic (find-index |(string/has-prefix? topic $) (run :notes))))
  (if at (put (run :notes) at text) (array/push (run :notes) text)))
(defn caveat [run text] (array/push (run :caveats) text))

(defn setup-context
  "WORDS, a dialog's context label, then where STAGE sits in RUN's walk."
  [run stage words]
  (if-let [at (index-of stage (run :steps))]
    (string words " · step " (inc at) "/" (length (run :steps)))
    words))

# ------------------------------------------------------------ the need

(defn provider-connected?
  "Whether the default provider resolves a key (or serves on this machine),
  or any provider does -- a configured one, or a built-in one whose key
  the environment holds, as Step 1 lists it `connected (env)'."
  []
  (def t (try (provider/target) ([_] @{})))
  (def configured (or (config/get-in ["providers"]) {}))
  (defn keyed? [n spec] (let [k (try (provider/credential n spec) ([_] nil))] (and (string? k) (not= k "public"))))
  (or (some (fn [[n s]] (let [spec (or (get (provider/providers) n) s)]
                          (or (models/local-provider? spec) (keyed? n spec))))
            (pairs configured))
      # A built-in one counts by its key alone: one on this machine (ollama)
      # is listed for everyone, and serves only once configured.
      (some (fn [[n spec]] (keyed? n spec)) (pairs (try (provider/providers) ([_] {}))))
      (when-let [n (t "provider") spec (t "spec")]
        (or (models/local-provider? spec)
            (let [k (try (provider/credential n spec) ([_] nil))] (and (string? k) (not= k "public")))))))

(defn default-model-configured?
  "Whether the shared config names a default model."
  []
  (def t (try (provider/target) ([_] @{})))
  (truthy? (and (t "provider") (t "model"))))

(defn setup-required?
  "Whether a first launch needs the walk: no provider, or no default model."
  []
  (not (and (provider-connected?) (default-model-configured?))))

# ------------------------------------------------------------ the import offer

(defn import-marker-path [] (paths/home "import" "imported"))

(defn- marker [] (let [v (try (json/decode (or (util/slurp-or (import-marker-path)) "{}")) ([_] {}))]
                   (if (dictionary? v) v {})))

(defn- remember-worlds [key names]
  (def m (merge (marker) {key [;(or ((marker) key) []) ;names]}))
  (util/mkdirp (util/dirname (import-marker-path)))
  (util/write-atomic (import-marker-path) (json/encode m)))

(defn declined-worlds "The homes an operator said no to." [] (or ((marker) "declined") []))

(defn imported-worlds "The homes the walk brought over." [] (or ((marker) "imported") []))

(defn decline-worlds "Remember NAMES were declined, so the walk asks no more." [names]
  (remember-worlds "declined" names))

(defn offered-worlds "The coding-agent homes found on this box, not declined nor brought over." []
  (def no [;(declined-worlds) ;(imported-worlds)])
  (filter |(not (index-of (($ :world) :name) no)) (worlds/detect)))

(var stage-provider nil)
(var stage-finish nil)

(defn- wait-panel
  "A walk panel that waits, SUBTITLE under the title, a clock counting."
  [model run subtitle]
  (def since (os/clock :monotonic))
  (dialog/open-picker-dialog model "Setup" @[] nil :kind :setup-wait :subtitle subtitle
                             :context (setup-context run :import "Import") :empty-label "0.0s" :hint "esc skip"
                             :on-cancel (fn [model] (stage-provider model run))
                             :on-tick (fn [model d]
                                        (def shown (string/format "%.1fs" (- (os/clock :monotonic) since)))
                                        (unless (= shown (d :empty-label)) (put d :empty-label shown) true))))

(defn- lines-rows [text] (seq [l :in (string/split "\n" (string/trimr (or text "")))] [(seg :text l :tone :muted)]))

(defn plan-kinds
  "The kinds a plan's REPORT would bring something of, in the order it
  plans them, each with how many items: [[kind n] ...]."
  [report]
  (def counts @{})
  (def order @[])
  (each l (string/split "\n" (or report ""))
    (when-let [[kind] (peg/match ~(* "  [" (<- (some (if-not "]" 1))) "] would import") l)]
      (unless (counts kind) (array/push order kind) (put counts kind 0))
      (put counts kind (inc (counts kind)))))
  (map |[$ (counts $)] order))

(var- import-confirm nil)

(defn import-answer
  "An import op's answer TEXT as [REPORT SESSIONS-LEFT]: the walk asks for
  the plan's JSON, whose report and sessions_left it reads; a plain report
  is taken as it is."
  [text]
  (def v (and (string/has-prefix? "{" (string/triml (or text ""))) (try (json/decode text) ([_] nil))))
  (if (dictionary? v)
    [(string (or (v "report") "")) (= true (v "sessions_left"))]
    [text false]))

(def sessions-left-note
  "What the walk says of the conversations it leaves where they are."
  "conversations stay where they are for now — /import --only sessions brings them over")

(defn- import-plan
  "Plan REQUEST for the home F, a wait panel over it, then its question."
  [model run f request]
  (def panel (wait-panel model run "Loading the import folder and reading the home…"))
  (admin-call model "import" [request false]
              (fn [model text error-p]
                (when (= panel (dialog/current model))
                  (if error-p
                    (do (caveat run (string "import: " text)) (stage-provider model run))
                    (let [[text _] (import-answer text)]
                      (put run :report text) (import-confirm model run f request text)))))))

(defn summary-counts
  "[imported skipped conflicts errors] a report TEXT's summary line says,
  zeros where it says none."
  [text]
  (def line (find |(string/has-prefix? "summary: " $) (string/split "\n" (or text ""))))
  (def found (if line (peg/match ~(any (+ (/ (<- :d+) ,scan-number) 1)) line) @[]))
  (seq [i :range [0 4]] (get found i 0)))

(defn import-summary-line
  "`3 imported · 2 skipped · 1 conflict' over the report TEXTS' summaries
  summed: a count of zero is left out, all but the first."
  [& texts]
  (def counts (reduce (fn [acc t] (map + acc (summary-counts t))) [0 0 0 0] texts))
  (string/join [(string (counts 0) " imported")
                ;(seq [[n one many] :in [[(counts 1) "skipped" "skipped"] [(counts 2) "conflict" "conflicts"]
                                         [(counts 3) "error" "errors"]]
                       :when (pos? n)]
                   (string n " " (if (= 1 n) one many)))]
               " · "))

(var- ready-page nil)

(defn- import-rest-landed
  "Say what the import behind the walk landed -- TEXT its report, or the
  failure -- over the whole import: on RUN's last page, again, while it or
  the walk is open, else in a toast."
  [model run f text error-p]
  (def text (if error-p text ((import-answer text) 0)))
  (def d (dialog/current model))
  (def shown (and d (= :setup-ready (d :kind)) (= run (d :setup-run)) d))
  (def open (or shown (= run (model :setup-walk))))
  (def lines @[])
  (if error-p
    (do (array/push lines (string "import: " text)) (when open (caveat run (string "import: " text))))
    (let [whole (import-summary-line (run :keys-report) text)]
      (put run :report (string (or (run :keys-report) "") text))
      (array/push lines (string "import: " whole))
      (when open
        # The keys' line gives way to the whole import's.
        (put run :notes (array ;(filter |(not (string/has-prefix? "import: " $)) (run :notes))))
        (note run (string "import: " whole)))))
  (cond shown (ready-page model run :selection (shown :selection))
        (not open) (toast/toast model (string/join lines "\n") :error-p error-p))
  nil)

(defn- import-apply
  "Land REQUEST for the home F, then the walk's next stage.  A plan that
  brings providers and more lands the providers while the walk waits -- the
  one thing its steps read -- and the rest behind it, once they have landed:
  waiting for a whole home would hold the panel for seconds."
  [model run f request &opt kinds]
  (def names (map first (or kinds [])))
  (def split (and (index-of "providers" names) (> (length names) 1)))
  (def keys-request (if split (merge request {"only" "providers"}) request))
  (def panel (wait-panel model run "Importing…"))
  (admin-call model "import" [keys-request true]
              (fn [model text error-p]
                (def here (= panel (dialog/current model)))
                (def [text left] (if error-p [text false] (import-answer text)))
                (if error-p (caveat run (string "import: " text))
                  (do (put run :report text) (put run :keys-report text) (put run :migrated true)
                    (remember-worlds "imported" [((f :world) :name)])
                    (note run (string "imported " ((f :world) :label)))
                    (when left (note run sessions-left-note))))
                (when (and split (not error-p))
                  (admin-call model "import"
                              [(merge request {"only" (string/join (filter |(not= "providers" $) names) ",")}) true]
                              (fn [model text error-p] (import-rest-landed model run f text error-p))))
                (when here (stage-provider model run)))))

(defn import-kinds
  "The kinds the plan TEXT brings, as a checklist every one ticked: Enter
  plans REQUEST again over the ticked ones alone (--only); Esc, or none
  ticked, goes back to the question."
  [model run f request text]
  (def kinds (plan-kinds text))
  (dialog/open-picker-dialog
    model "Setup"
    (seq [[kind n] :in kinds] (row :label kind :value kind :detail (string n " item" (if (= n 1) "" "s"))))
    (fn [model chosen]
      (def taken (filter |(index-of $ (or chosen [])) (map first kinds)))
      (if (empty? taken)
        (import-confirm model run f request text)
        (import-plan model run f (merge request {"only" (string/join taken ",")})))
      nil)
    :kind :setup-import-choose :context (setup-context run :import "Import")
    :subtitle "Tick the kinds to bring over" :hint "space toggle  enter plan again  esc back  ↑↓ navigate"
    :marks (map first kinds) :on-toggle (fn [&] nil)
    :on-cancel (fn [model] (import-confirm model run f request text))))

(set import-confirm
     (fn [model run f request text]
       (def kinds (plan-kinds text))
       (def n (sum (map last kinds)))
       (dialog/open-picker-dialog
         model "Import"
         [(row :label (string "Import " n " item" (if (= n 1) "" "s")) :value :import :detail "land it as planned, keys and tokens with it")
          ;(if (and (> (length kinds) 1) (nil? (request "only")))
             [(row :label "Only some of it…" :value :only :detail "tick the kinds to bring over, then plan again")] [])
          (row :label "Skip" :value :skip :detail "nothing written; nodecode import later")]
         (fn [model choice]
           (case choice
             :import (import-apply model run f request kinds)
             :only (import-kinds model run f request text)
             (do (decline-worlds [((f :world) :name)]) (stage-provider model run)))
           nil)
         :kind :setup-import :context (setup-context run :import "Import")
         :summary-rows (array/slice (lines-rows text) 0 (min 10 (length (lines-rows text))))
         :on-cancel (fn [model] (stage-provider model run)))))

(defn import-offer
  "The homes found: one row each to bring over, and Not now."
  [model run found]
  (dialog/open-picker-dialog
    model "Setup"
    [;(seq [f :in found] (row :label (string "Bring over " ((f :world) :label)) :value f :detail (util/home-abbreviated (f :root))))
     (row :label "Not now" :value :skip :detail "nothing read; /import brings it later")]
    (fn [model f]
      (if (= f :skip)
        (do (decline-worlds (map |(($ :world) :name) found))
          (note run "import skipped; /import brings it later")
          (stage-provider model run))
        # The walk brings a home's keys and the rest of it, as upstream's
        # does; its conversations stay where they are (/import brings them).
        (import-plan model run f {"source" ((f :world) :name) "without" "sessions" "json" true}))
      nil)
    :kind :setup-import :context (setup-context run :import "Import") :subtitle "Another coding agent lives here: bring its keys, memory and skills?"
    :hint "enter select  esc skip  ↑↓ navigate"
    :on-cancel (fn [model] (stage-provider model run))))

# ------------------------------------------------------------ the stages

(defn- arrows
  "STAGE's Left and Right: the walk's step before it or after it."
  [run stage &named before after]
  (fn [model dialog code]
    (cond (and (= code :left) before) (do (before model) true)
          (and (= code :right) after) (do (after model) true))))

(var stage-model nil)
(var stage-effort nil)

(set stage-provider
     (fn [model run]
       (models/open-connect-dialog
         model
         (fn [model p]
           # Ticked on the last page once a model from it lands.
           (put run :provider p)
           (stage-model model run p))
         :context (setup-context run :provider "Choose provider")
         :hint "enter select  esc skip  ←→ steps  ↑↓ navigate"
         :select (run :provider)
         :on-cancel (fn [model] (stage-finish model run)))
       (when-let [d (dialog/current model)]
         # The models are a provider's: Right needs one picked, as step 2's does.
         (put d :on-arrow (arrows run :provider :after (fn [model]
                                                         (if (run :provider) (stage-model model run (run :provider))
                                                           (composer/show-status model "Pick a provider first: enter selects it"))))))))

(set stage-model
     (fn [model run chosen]
       (models/open-models-picker
         model :lands :default :provider chosen :setup true
         :then (fn [model picked &]
                 (if picked
                   (do (put run :model picked)
                     (unless (index-of (picked 0) (run :providers)) (array/push (run :providers) (picked 0)))
                     (stage-effort model run))
                   # Back from a provider without a model: step 1 opens
                   # on its own suggestion, and the last page's `Choose a
                   # model' starts there rather than at that provider.
                   (do (put run :provider nil) (stage-provider model run)))))
       (when-let [d (dialog/current model)]
         (put d :context (setup-context run :model "Choose model"))
         (put d :hint "enter select  esc back  ←→ steps  ↑↓ navigate")
         (put d :on-arrow (arrows run :model :before (fn [model] (stage-provider model run))
                                  # Effort is a model's: Right needs one picked.
                                  :after (fn [model]
                                           (if (run :model) (stage-effort model run)
                                             (composer/show-status model "Pick a model first: enter selects it"))))))))

(set stage-effort
     (fn [model run]
       (defn finish [model] (stage-finish model run))
       (var step nil)
       (var landing false)
       (set step (models/open-effort-view
         model
         # The step stays until its pick is saved: left meanwhile, the walk
         # is where its own keys took it.
         (fn [model effort]
           (dialog/set-dialog model step)
           (unless landing
             (set landing true)
             (models/apply-effort model effort
                                  (fn [model ok]
                                    (def unsaved (and ok (models/unsaved-default ok)))
                                    (if (and ok (not unsaved)) (note run (string "reasoning effort: " (or effort "provider default")))
                                      (caveat run (string "reasoning effort was not saved" (if unsaved (string ": " unsaved) ""))))
                                    (when (= step (dialog/current model)) (finish model))))))
         :context (setup-context run :effort "Choose reasoning effort")
         :hint "enter select  esc keep current  ← back  ↑↓ navigate"
         :on-cancel finish :step true))
       (when-let [d (dialog/current model)]
         (put d :on-arrow (arrows run :effort :before (fn [model] (stage-model model run (run :provider))))))))

(defn setup-caveats
  "What to check before trusting the walk: [label text] each."
  [run]
  [;(if (provider-connected?) [] [["provider" "no provider has a key yet"]])
   ;(if (default-model-configured?) [] [["model" "no default model is configured"]])
   ;(seq [c :in (run :caveats)] ["note" c])])

(defn ready-lines
  "The last page's lines: [mark label text] each, the caveats first."
  [run caveats]
  [;(seq [[what text] :in caveats] ["!" what text])
   ;(if (empty? (run :providers)) [] [["✓" (if (> (length (run :providers)) 1) "providers" "provider") (string/join (run :providers) ", ")]])
   ;(if-let [p (run :model)] [["✓" "model" (string (p 0) "/" (p 1))]] [])
   ;(seq [n :in (run :notes)] ["·" "note" n])])

(set ready-page (fn ready-page
  [model run &named selection]
  # The walk's last page: what it did, what to check first, and Start --
  # over a caveat, the way back to the providers first.
  (def caveats (setup-caveats run))
  (def lines (ready-lines run caveats))
  (dialog/open-picker-dialog
    model "Setup"
    [;(if (empty? caveats)
        [(row :label "Start" :detail setup-try-text :value :start)]
        [;(if (find |(= "provider" ($ 0)) caveats)
            [(row :label "Change provider or key" :value :provider)]
            [(row :label "Choose a model" :value :model)])
         (row :label "Start anyway" :value :start)])
     ;(if (run :report) [(row :label "Details" :value :details)] [])]
    (fn [model choice]
      (case choice
        :provider (stage-provider model run)
        :model (if (run :provider) (stage-model model run (run :provider)) (stage-provider model run))
        :details (dialog/open-picker-dialog model "Details" (seq [l :in (string/split "\n" (run :report))] (row :label l)) nil
                                            :searchable true :on-cancel (fn [model] (ready-page model run)))
        nil)
      nil)
    :kind :setup-ready :option-marker true
    :hint (string "enter select  ← back  esc start" (if (or (not (empty? caveats)) (run :report)) "  ↑↓ navigate" ""))
    :context (if (empty? caveats) "Ready" (string (length caveats) " issue" (if (= 1 (length caveats)) "" "s")))
    # The labels a column, the texts lined up after them.
    :summary-rows (let [w (max 0 ;(map |(length ($ 1)) lines))]
                    (seq [[mark what text] :in lines]
                      [(seg :text (string mark " ") :tone (case mark "!" :danger "✓" :success :muted))
                       (seg :text (string what (string/repeat " " (- (+ w 2) (length what)))) :tone :muted)
                       (seg :text text :tone :foreground)])))
  (def d (dialog/current model))
  (put d :setup-run run)
  # Left goes back a step, to fix what the page shows: the effort, or the
  # model or provider when there is no effort to choose.
  (put d :on-arrow (arrows run :ready :before (fn [model] (cond (run :model) (stage-effort model run)
                                                                (run :provider) (stage-model model run (run :provider))
                                                                (stage-provider model run)))))
  (when selection (put d :selection selection))
  (when (empty? caveats) (put d :type-through true))))

(set stage-finish
     (fn [model run]
       (put model :setup-walk nil)
       (composer/show-status model nil)
       (ready-page model run)))

(defn open-setup
  "/setup, `nodecode setup` and the first launch: look for other coding
  agents' homes, then walk provider, model and effort."
  [model]
  (def run (make-run))
  (put model :setup-walk run)
  (def panel (wait-panel model run "Looking for other coding agents…"))
  (dialog/off-loop model offered-worlds
                   (fn [model found]
                     (when (= panel (dialog/current model))
                       (cond (dialog/off-loop-failure found)
                             (do (caveat run (string "import: " (dialog/off-loop-failure found))) (stage-provider model run))
                             (empty? found) (stage-provider model run)
                             (import-offer model run found)))))
  nil)
