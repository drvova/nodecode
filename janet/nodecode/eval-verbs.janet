# eval-verbs.janet -- the eval verbs over the session an eval runs for: the
# running turn as a value, the model catalog, and the model and effort
# picks a shell's /models and /think make, and the session's todo list.
#
# SPDX-License-Identifier: MIT
#
# Upstream: engine/meter.lisp (TURN), tui/commands/dispatch.lisp (MODELS),
# gateway/gateway.lisp (SELECT-MODEL, SELECT-EFFORT).  A pick lands as a
# picker pick does: the session's pin (session.model_selected), the default
# new sessions start on (general.default_model, written through the config
# writer), and a model_changed frame every attached shell's footer follows.

(import ./util)
(import ./registry)
(import ./exec)
(import ./config)
(import ./store)
(import ./organism)
(import ./provider)
(import ./side)
(import ./evolve)
(import ./turn)
(import ./checkpoint)

(defn- eval-session [] (get (dyn :nc/ctx) :session-id))

# ------------------------------------------------------------------- turn

(defn current-turn
  "(turn) -- the turn this eval is working for, as a table, or nil outside
  one: :session-id, :turn-id and :parent (the session this one was forked
  from); its spend, :seconds since it opened, provider :rounds, tool
  :calls, the token counts its rounds reported (:input-tokens
  :cached-input-tokens :output-tokens :reasoning-tokens), :context-tokens
  the newest round placed in the window against :context-window (either
  nil until known) and :quiet-seconds since the operator last read a
  sentence from it; and :budget, the limits it runs under (:seconds :calls
  :tokens, each optional), or nil. A fresh table on every call."
  []
  (def sid (eval-session))
  (def t (when sid (turn/running-turn sid)))
  (def live (when t (t :live)))
  (when live
    (def s (turn/session sid))
    @{:session-id sid :turn-id (t :id) :parent (get s "parent")
      :seconds (math/floor (/ (- (util/now-ms) (live :started)) 1000))
      :rounds (live :rounds) :calls (live :calls)
      :input-tokens (live :input) :cached-input-tokens (or (live :cached) 0)
      :output-tokens (live :output) :reasoning-tokens (live :reasoning)
      :context-tokens (live :context-tokens) :context-window (live :context-window)
      :quiet-seconds (math/floor (/ (- (util/now-ms) (or (live :text-at) (live :started))) 1000))
      :budget (when (live :budget) (table/clone (live :budget)))}))

# ----------------------------------------------------------------- models

(defn- listed-ids
  "The model ids PROVIDER's entry lists."
  [spec]
  (seq [m :in (or (get spec "models") [])
        :let [id (if (dictionary? m) (get m "id") m)]
        :when (string? id)]
    id))

(defn models
  "(models) -- the catalog the shell's /models picker shows, as an answer:
  [provider count] pairs over every provider the picker lists; (models
  \"provider\") -- that provider's model ids, and when its fetched listing
  failed a line saying why (the configured models still count). Stale or
  absent fetched listings are refreshed first, so the answer is the
  picker's, not a cold cache's. An unconfigured provider refuses, naming
  the configured set."
  [&opt provider-name]
  (def known (sort (distinct [;(provider/connected-provider-ids) ;(provider/listable-provider-ids)])))
  (defn known? [p] (find |(= (string/ascii-lower p) (string/ascii-lower $)) known))
  (when (and provider-name (not (and (string? provider-name) (known? provider-name))))
    (error (string "no provider " (string/format "%j" provider-name) " is configured"
                   (if (empty? known) "" (string " (configured: " (string/join known ", ") ")")))))
  (def asked (if provider-name [(known? provider-name)] known))
  (def stale (filter |(index-of $ asked) (provider/stale-provider-ids)))
  (unless (empty? stale) (provider/refresh-provider-models stale))
  (def [rows] (provider/model-choices))
  (defn ids-for [p] (seq [r :in rows :when (= (string/ascii-lower p) (string/ascii-lower (r "provider")))] (r "model")))
  (if provider-name
    (let [p (known? provider-name)
          err (get (provider/provider-models-entry p) :error)]
      (when err (print "[" p ": its listing failed: " err "]"))
      (ids-for p))
    (seq [id :in known] [id (length (ids-for id))])))

(defn- refusal-of
  "Why PROVIDER cannot serve MODEL, or nil: no such provider, or a listing
  that does not offer the id."
  [provider-name model]
  (def spec (get (provider/providers) provider-name))
  (cond
    (nil? (get (provider/target {"provider" provider-name "model" "x"}) "spec"))
    (string "no provider named " provider-name " is configured")
    (and model spec (not (empty? (listed-ids spec))) (not (index-of model (listed-ids spec))))
    (string provider-name " does not offer " model "; it offers: " (string/join (listed-ids spec) ", "))))

(defn- pin-of [sid]
  (def s (or (store/session (organism/store) sid) {}))
  @{"provider" (s "provider") "model" (s "model") "effort" (s "effort")})

(defn- persist
  "[ok detail] of one config write: the shared config's outcome."
  [path value]
  (try (do (config/set-in! path value) [true nil]) ([e] [false (string e)])))

(defn- check-session [sid verb]
  (unless (string? sid)
    (error (string verb " has no ambient session here -- pass :session-id \"s-...\"")))
  (unless (store/session (organism/store) sid)
    (error (string "no session " (string/format "%j" sid) " in the open store"))))

(defn select-model
  "(select-model \"model\" :provider \"p\") -- land a model selection the way
  a /models pick does: durably pin SESSION-ID -- by default the session this
  eval runs for -- and make it the default new sessions start on; every
  attached shell's footer follows. MODEL alone keeps the current lane.
  (select-model nil) clears the pin so the session takes the default again
  at its next turn. An unknown lane, or a model its listing does not offer,
  refuses before anything moves. => one line saying what landed."
  [model &named provider session-id]
  (def sid (or session-id (eval-session)))
  (check-session sid "select-model")
  (def pin (pin-of sid))
  (def fallback (provider/target))
  (if (nil? model)
    (do
      (store/append (organism/store) sid "session.model_selected" @{"provider" nil "model" nil "effort" (pin "effort")})
      (organism/publish @{"type" "model_changed" "session_id" sid})
      (string "session " sid " takes the default again from its next turn ("
              (fallback "provider") "/" (fallback "model") ")"))
    (let [p (or provider (pin "provider") (fallback "provider"))]
      (unless (string? model) (error "select-model takes a model id, a string, or nil"))
      (when-let [why (refusal-of p model)] (error why))
      (def [ok detail] (persist ["general" "default_model"] @{"provider" p "model" model}))
      # The retired flat partner goes with the write that supersedes it.
      (when ok (persist ["general" "default_provider"] :remove))
      (def effort (let [e (pin "effort")] (when (and e (nil? (side/effort-refusal e))) e)))
      (store/append (organism/store) sid "session.model_selected" @{"provider" p "model" model "effort" effort})
      (organism/publish @{"type" "model_changed"})
      (string "session " sid " pinned to " p "/" model ", the default for new sessions now"
              (if ok "" (string " (shared config NOT saved -- " detail ")"))
              "; sessions already begun keep theirs; attached shells follow"))))

(defn select-effort
  "(select-effort \"medium\") -- land a reasoning-effort pick the way the
  shell's /think dialog does: pinned on SESSION-ID -- by default the session
  this eval runs for -- checked against the ladder, made the default new
  sessions start on; every attached shell's footer follows. (select-effort
  nil) picks the model's own reasoning. An off-ladder rung refuses and
  names the ladder. A pick binds at admission, so the running turn keeps
  its effort. => one line saying what landed."
  [effort &named session-id]
  (def sid (or session-id (eval-session)))
  (check-session sid "select-effort")
  (unless (or (nil? effort) (string? effort)) (error "select-effort takes a rung, a string, or nil"))
  (when-let [why (side/effort-refusal effort)] (error why))
  (def pin (pin-of sid))
  (def target (turn/session-target sid))
  (def old (pin "effort"))
  (def [ok detail] (persist ["general" "default_model" "effort"] (or effort :remove)))
  (store/append (organism/store) sid "session.model_selected"
                @{"provider" (pin "provider") "model" (pin "model") "effort" effort})
  (organism/publish @{"type" "model_changed" "session_id" sid})
  (string "reasoning effort for " (target "provider") "/" (target "model") ": "
          (or old "provider default") " -> " (or effort "provider default")
          ", the default for new sessions now"
          (if ok "" (string " (shared config NOT saved -- " detail ")"))
          "; applies from the next turn; sessions already begun keep theirs"))

# ------------------------------------------------------------------ todos

(def todo-statuses
  "The states a todo item stands in, as the verb takes them -> as the fact
  writes them."
  {:pending "pending" :in-progress "in_progress" :done "done" :completed "done"
   "pending" "pending" "in-progress" "in_progress" "in_progress" "in_progress" "done" "done" "completed" "done"})

(def todo-limits "The most items a list holds and bytes an item's text." {:items 30 :text 200})

(defn- todo-item
  "ITEM as the fact writes it, or an error naming what is wrong: a string
  is a pending item; a table has :text and :status."
  [item]
  (def [text status] (if (bytes? item) [item :pending]
                       (if (dictionary? item) [(item :text) (or (item :status) :pending)] [nil nil])))
  (unless (and (bytes? text) (not (empty? (string/trim text))))
    (error (string "a todo is a string or {:text \"...\" :status :pending}, not " (string/format "%j" item))))
  (when (> (length text) (todo-limits :text))
    (error (string "a todo's text is at most " (todo-limits :text) " bytes")))
  (def s (todo-statuses status))
  (unless s (error (string "a todo's :status is :pending, :in-progress or :done, not " (string/format "%j" status))))
  @{"text" (string/trim (string text)) "status" s})

(defn- last-todos
  "SID's list as its newest visible session.todos keeps it: a fact of a
  turn undone is off the head chain, as the transcript leaves it out."
  [sid]
  (def st (organism/store))
  (def [visible _] (checkpoint/visible-turn-set st sid))
  (def ev (last (filter |(and (= "session.todos" ($ "type")) (checkpoint/turn-visible? ($ "turn_id") visible))
                        (checkpoint/composed-events st sid))))
  (or (get-in ev ["payload" "items"]) @[]))

(defn todos
  "(todos [{:text \"...\" :status :pending} ...]) -- replace the session's
  todo list, the plan the operator's shell docks over the composer while
  an item is not done: :status :pending (the default; a bare string is a
  pending item), :in-progress or :done (:completed too); one item in
  progress at a time.
  (todos []) clears it; (todos) reads it. At most 30 items of 200 bytes.
  Kept in the session's log, so a resumed session shows it again.
  => the list as kept."
  [&opt items &named session-id]
  (def sid (or session-id (eval-session)))
  (check-session sid "todos")
  (if (nil? items)
    (last-todos sid)
    (do
      (unless (indexed? items) (error "todos takes a list of items"))
      (when (> (length items) (todo-limits :items))
        (error (string "a todo list holds at most " (todo-limits :items) " items")))
      (def kept (map todo-item items))
      (def t (turn/running-turn sid))
      (store/append (organism/store) sid "session.todos" @{"items" kept} :turn-id (when t (t :id)))
      kept)))

# ------------------------------------------------------------------ look

(registry/add-hook! 'look-refusal :verbs
  (fn [next sid]
    (def t (when (and (string? sid) (store/session (organism/store) sid)) (turn/session-target sid)))
    (def model (when t (t "model")))
    (if (and model (= false (provider/model-reads-images (t "provider") model)))
      (string model " reads text only, by models.dev; (select-model ...) one whose input includes image, then look again")
      (next sid))))

(evolve/expose 'turn current-turn (get (dyn 'current-turn) :doc))
(evolve/expose 'models models (get (dyn 'models) :doc))
(evolve/expose 'select-model select-model (get (dyn 'select-model) :doc))
(evolve/expose 'select-effort select-effort (get (dyn 'select-effort) :doc))
(evolve/expose 'todos todos (get (dyn 'todos) :doc))
