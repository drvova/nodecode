# side.janet -- the models side work runs on: the auxiliary model and its
# side call, and the decider.
#
# SPDX-License-Identifier: MIT
#
# Port of upstream's engine/provider.lisp auxiliary target (auxiliary-model,
# select-auxiliary-model, complete) and its deciders (decider-choices,
# decider-model, select-decider-model, decider-ask).
#
# Side work -- a recap, a summary, a classification: anything a session did
# not ask for in so many words -- runs on general.auxiliary_model when one
# is configured, and on the session's own target at its weakest reasoning
# rung when none is.  (complete SYSTEM USER) is one such call: SYSTEM the
# whole instruction, USER the one message, no tools, no history; its spend
# is a side_call.usage fact.
#
# A decider is not a chat model: it answers a map of named questions about
# a state as probabilities (POST <base>/v1/systemone), the call a guard, a
# triage or a router asks.  general.decider_model pins one of the deciders
# below; /models' Decider tab writes it.  providers.<id>.base_url moves a
# decider's address the way it moves a chat provider's.
#
# An effort of auto (the default's, or a session's /think pick) is the
# decider's to resolve: before a turn's first round, route-turn-effort asks
# it one choice question about the ask over the rungs, and the rung it
# answers binds the whole turn.  With no decider pinned, or one that fails,
# the default effort binds -- the model's own reasoning when that is auto
# too -- and the failure stands as a notice until a call succeeds.

(import ./util)
(import ./json)
(import ./http)
(import ./config)
(import ./provider)
(import ./tui/format)
(import ./store)
(import ./organism)
(import ./catalog)
(import ./evolve)
(import ./registry)

# ------------------------------------------------------- the auxiliary model

(defn pin-of
  "general.KEY as {provider model effort}, or nil when it names no model."
  [key]
  (def p (config/get-in ["general" key]))
  (when (and (dictionary? p) (string? (p "model")) (not (util/blank? (p "model"))))
    p))

(defn- session-pin [sid]
  (when (and sid (organism/state :store))
    (when-let [s (store/session (organism/store) sid)]
      (when (s "model") s))))

(defn- ladder-of
  "The (PROVIDER, MODEL) target's own rungs (provider/effort-ladder), the
  default target's when neither is given; nil when it does not reason."
  [provider-name model]
  (def t (if (or provider-name model) {"provider" provider-name "model" model} (provider/target)))
  (if (and (t "provider") (t "model"))
    (provider/effort-ladder (t "provider") (t "model"))
    provider/efforts))

(defn auxiliary-efforts
  "The rungs PROVIDER-NAME's MODEL offers side work, lightest first: its own
  ladder without off, empty when it does not reason."
  [provider-name model]
  (filter |(not= "off" $) (or (ladder-of provider-name model) [])))

(defn auxiliary-model
  "[PROVIDER MODEL EFFORT CONFIGURED]: the target side work runs on --
  general.auxiliary_model when one is configured, its effort the configured
  rung or else the lightest the model offers; otherwise SID's own target
  (its pin over the default) at its lightest rung. CONFIGURED says which."
  [&opt sid]
  (def pin (pin-of "auxiliary_model"))
  (def own (session-pin sid))
  (def t (provider/target (if pin
                            {"provider" (pin "provider") "model" (pin "model")}
                            {"provider" (and own (own "provider")) "model" (and own (own "model"))})))
  [(t "provider") (t "model")
   (or (and pin (pin "effort")) (first (auxiliary-efforts (t "provider") (t "model"))) (get provider/efforts 1))
   (truthy? pin)])

(defn- record-side-call
  "The side call's spend as a side_call.usage fact of SID, PURPOSE what it
  was for.  One made for no session (the note a boot says) is a fact of
  none: billed all the same, so counted all the same."
  [sid purpose result]
  (when (organism/state :store)
    (try
      (let [u (or (result "usage") {})
            cost (catalog/round-cost (try (catalog/price (result "model") (result "provider")) ([_] nil))
                                     :input-tokens (u "input_tokens") :output-tokens (u "output_tokens")
                                     :cached-input-tokens (u "cache_read") :cache-write-tokens (u "cache_write"))]
        (store/append (organism/store) sid "side_call.usage"
                      (merge @{"purpose" purpose "model" (or (result "model") "") "provider" (or (result "provider") "")
                               "cost_known" (truthy? cost)
                               "input-tokens" (u "input_tokens") "output-tokens" (u "output_tokens")
                               "cached-input-tokens" (u "cache_read") "cache-write-tokens" (u "cache_write")
                               "total-tokens" (+ (or (u "input_tokens") 0) (or (u "output_tokens") 0))}
                             (if cost {"cost_usd" cost} {})
                             (if (result "stop_reason") {"finish-reason" (result "stop_reason")} {}))))
      ([e] (eprint ";; side call: its usage went unrecorded (" e ")")))))

(defn complete
  "(complete SYSTEM USER): one side call -- SYSTEM the whole instruction,
  USER the single message, no tools, no history -- on the auxiliary model
  (general.auxiliary_model, else this session's own at its lightest rung).
  The answer's text. :session-id ID runs it for session ID and charges its
  spend there; :purpose names what it was for (\"side\"). A configured
  auxiliary model that fails is retried once on the session's own target
  unless :fallback false. With :say-cut, an answer the provider ended early
  says so on a last line of its own. :max-tokens is this call's completion ceiling,
  else the ambient one (NODECODE_MAX_TOKENS, the model's own). :on-event gets
  each step provider/complete reports, and {:kind :fallback} as the session's
  own target takes over."
  [system user &named session-id purpose fallback max-tokens say-cut on-event]
  (def sid (or session-id (get (dyn :nc/ctx) :session-id)))
  (def [p m effort configured] (auxiliary-model sid))
  (defn ask [p m effort]
    (def t (provider/target {"provider" p "model" m "effort" effort}))
    (when max-tokens (put t "max-tokens" max-tokens))
    (when (t "unconfigured") (error (string "no model is configured for side work (" (or p "?") "/" (or m "?") ")")))
    (def messages [@{"role" "user" "content" [@{"type" "text" "text" (string user)}]}])
    # The provider's verdict that the request is over the window stops
    # before the failover chain, as a turn's does: it bounds the window from
    # above, and with no history to evict it stands (upstream's overflow arm
    # under a side call).
    (def r (try (provider/complete t (or system "") messages [] (fn [_]) :recovers true :on-event on-event)
             ([e f]
               (when (provider/overflow-error? e)
                 (provider/observe-window-rejection (organism/store) t
                                                    (max 1 (provider/request-estimate t (or system "") messages []))))
               (propagate e f))))
    (record-side-call sid (or purpose "side") r)
    (def text (util/text-of-blocks (r "content")))
    (if-let [cut (when say-cut (format/reply-cut-text (r "stop_reason") (get-in r ["usage" "output_tokens"])))]
      (string text (if (util/blank? text) "" "\n\n") "*" cut "*")
      text))
  (if (and configured (not= false fallback))
    (try (ask p m effort)
      ([e] (let [own (session-pin sid)
                 t (provider/target {"provider" (and own (own "provider")) "model" (and own (own "model"))})]
             (when on-event (on-event {:kind :fallback}))
             (ask (t "provider") (t "model") (get provider/efforts 1)))))
    (ask p m effort)))

# ----------------------------------------------------------------- deciders

(def deciders
  "The deciders /models offers: [ID NAME MODEL BASE], BASE the address its
  own server answers on when providers.<ID>.base_url names none."
  [["djev" "DJev" "dgemma" "http://127.0.0.1:8011"]])

(def decider-timeout "Seconds one decider call may take before its caller goes on without it." 10)

(defn decider-choices
  "Each decider as {:id :name :model :base :proxy}, its address the
  configured entry's base_url over its own default."
  []
  (seq [[id name model base] :in deciders]
    (def entry (or (config/get-in ["providers" id]) {}))
    {:id id :name name :model model
     :base (let [b (entry "base_url")] (if (util/blank? b) base (string/trim b)))
     :proxy (let [x (entry "proxy")] (unless (util/blank? x) x))}))

(defn decider-model
  "The decider general.decider_model names: {:id :model :base :proxy}, or
  nil when none is picked or the pin names no decider."
  []
  (when-let [pin (config/get-in ["general" "decider_model"])
             id (and (dictionary? pin) (pin "provider"))]
    (when-let [d (find |(= (string/ascii-lower ($ :id)) (string/ascii-lower id)) (decider-choices))]
      (merge d {:model (or (pin "model") (d :model))}))))

(defn- tell-shells
  "Have every attached shell read what a prompt runs on again: who reads one
  moved."
  []
  (organism/publish @{"type" "model_changed"}))

(defn select-decider-model
  "Pin decider ID -- MODEL, else its own -- as general.decider_model; a nil
  ID takes the pin out. An ID no decider has is refused before anything
  moves. Returns [ID MODEL]."
  [id &named model]
  (if (nil? id)
    (do (config/set-in! ["general" "decider_model"] nil) (tell-shells) [nil nil])
    (let [d (or (find |(= (string/ascii-lower ($ 0)) (string/ascii-lower id)) deciders)
                (error (string id " is no decider; the deciders are " (string/join (map first deciders) ", "))))
          m (or model (d 2))]
      (config/set-in! ["general" "decider_model"] nil)
      (config/set-in! ["general" "decider_model"] @{"provider" (d 0) "model" m})
      (tell-shells)
      [(d 0) m])))

(defn local-address?
  "Whether BASE answers from this machine."
  [base]
  (truthy? (or (string/find "127.0.0.1" (or base "")) (string/find "localhost" (or base "")))))

(defn decider-address
  "BASE, a decider's base URL, as a row says where it answers: host:port."
  [base]
  (def m (peg/match ~(* (thru "://") (<- (to (+ "/" -1)))) (or base "")))
  (if m (m 0) base))

(defn decider-ask
  "(decider-ask STATE QUESTIONS): ask the decider general.decider_model pins
  QUESTIONS, a table of id -> question, about STATE, a text. The answers, a
  table of id -> answer; an error naming why when no decider is pinned, it
  cannot be reached, it refuses, or it answers no answers."
  [state questions &named timeout]
  (def d (or (decider-model) (error "no decider is pinned: /models' Decider tab picks one (general.decider_model)")))
  (def url (string (string/trimr (d :base) "/") "/v1/systemone"))
  (def [ok r] (try [true (http/request {:url url :method "POST" :timeout (or timeout decider-timeout)
                                        :proxy (d :proxy)
                                        :headers {"accept" "application/json" "content-type" "application/json"}
                                        :body (json/encode {"state" state "model" (d :model) "questions" questions})})]
                ([e] [false e])))
  (unless ok (error (string "decider " (d :id) "/" (d :model) " at " (d :base) " could not be reached: " r)))
  (unless (<= 200 (r :status) 299)
    (error (string "decider " (d :id) "/" (d :model) " answered " (r :status) ": "
                   (util/truncate (util/first-line (string (r :body))) 200))))
  (def answers (get (try (json/decode (string (r :body))) ([_] nil)) "answers"))
  (unless (dictionary? answers) (error (string "decider " (d :id) "/" (d :model) " answered no answers")))
  answers)

# ------------------------------------------------- where a prompt can go

(defn other-readers
  "Where else a prompt sent to MAIN, a target, or a part of one, goes or can
  go as the config stands: [ROLE TARGET] each, MAIN itself left out.
  :auxiliary reads what a side call is told of a session (its title, a
  recap); :reflection, the experience section's own model, reads a turn
  again; a :backup is sent the whole session when the model asked fails,
  unless every trigger is off; :decider judges a prompt.  One whose provider
  is not set up is never asked, and not named.  The one answer to who reads
  a prompt: /privacy and the footer's colour go by it."
  [main]
  (defn pinned [role pin]
    (def t (provider/target {"provider" (pin "provider") "model" (pin "model")}))
    (if (t "unconfigured") [] [[role t]]))
  (def notes (config/get-in ["experience"]))
  (defn same? [t] (all |(= (get t $) (get main $)) ["provider" "model"]))
  (filter |(not (same? ($ 1)))
          [;(if-let [pin (pin-of "auxiliary_model")] (pinned :auxiliary pin) [])
           ;(if (and (dictionary? notes) (not= "off" (notes "reflect")) (notes "provider") (notes "model")
                     (not= false (config/get-in ["cells" "experience" "enabled"])))
              (pinned :reflection notes) [])
           ;(if (empty? (provider/failover-triggers)) [] (map |[:backup $] (provider/backup-targets)))
           ;(if-let [d (decider-model)]
              [[:decider {"provider" (d :id) "model" (d :model) "spec" {"base_url" (d :base) "proxy" (d :proxy)}}]] [])]))

# ----------------------------------------------------------- effort routing

(def auto-effort "The effort that names no rung: the decider picks each turn's." "auto")

(defn auto-effort?
  "Whether VALUE is the auto effort, the decider's to resolve per turn."
  [value]
  (and (string? value) (= (string/ascii-lower value) auto-effort)))

(defn effort-choices
  "What an effort pick on the (PROVIDER, MODEL) target (the default's when
  none is given) may name: its ladder, then auto while a decider is pinned
  to resolve it."
  [&named provider model]
  (def ladder (ladder-of provider model))
  (if (and ladder (decider-model)) [;ladder auto-effort] (or ladder @[])))

(defn effort-refusal
  "Why EFFORT may not be picked on the (PROVIDER, MODEL) target (the
  default's when none is given), or nil: nil clears a pick, a rung of the
  target's own ladder is taken, auto only while a decider is pinned (with
  NO-AUTO, never)."
  [effort &named no-auto provider model]
  (def ladder (ladder-of provider model))
  (def t (if (or provider model) {"provider" provider "model" model} (provider/target)))
  (cond
    (nil? effort) nil
    (nil? ladder) (string (t "provider") "/" (t "model") " does not reason: it has no effort to pick")
    (and (auto-effort? effort) (not no-auto))
    (unless (decider-model)
      "auto lets the decider pick each turn's effort, and none is pinned: /models' Decider tab picks one (general.decider_model)")
    (index-of effort ladder) nil
    (string (describe effort) " is not a reasoning effort " (t "provider") "/" (t "model") " offers; the ladder: "
            (string/join (if no-auto ladder (effort-choices :provider provider :model model)) " "))))

(defn select-auxiliary-model
  "Make PROVIDER's MODEL general.auxiliary_model -- the one place an
  auxiliary pick is made. A nil MODEL takes it out: side work runs on each
  session's own target again. With EFFORT-GIVEN, EFFORT is the pin's rung
  (nil the lightest); without it an effort already set stays where MODEL
  offers it. PROVIDER defaults to the default model's. An unknown provider
  or rung refuses before anything moves. Returns [PROVIDER MODEL DROPPED],
  DROPPED the rung set before that MODEL lacks."
  [model &named provider effort effort-given]
  (if (nil? model)
    (do (config/set-in! ["general" "auxiliary_model"] nil) (tell-shells) [nil nil])
    (let [p (or provider ((provider/target) "provider"))
          t (provider/target {"provider" p "model" model})]
      (when (or (nil? p) (nil? (t "spec")))
        (error (string "no provider named " (or p "(none)") " is configured")))
      # No side call has a decider to pick its rung: auto is none of them.
      (defn refusal [e] (effort-refusal e :no-auto true :provider p :model model))
      (when-let [why (and effort-given (refusal effort))]
        (error {:effort-refusal why}))
      (def old (unless effort-given (get (pin-of "auxiliary_model") "effort")))
      (def dropped (when (refusal old) old))
      (def e (if effort-given effort (unless dropped old)))
      (config/set-in! ["general" "auxiliary_model"] nil)
      (config/set-in! ["general" "auxiliary_model"]
                      (merge @{"provider" p "model" model} (if e {"effort" e} {})))
      (tell-shells)
      [p model dropped])))

(registry/defl effort-rubrics
  "Each rung's rubric for the decider; a rung not here goes by its label alone."
  :value {"minimal" "A greeting, a thanks, a yes or no: nothing to work out."
   "low" "A quick routine ask with an obvious path: a lookup, a rename, a one-line fix, a short answer from what is at hand."
   "medium" "Ordinary work of a few steps: a small feature, a script, an explanation that needs checking."
   "high" "Work that needs care over many steps: debugging an unknown failure, a change across several files, a design choice with tradeoffs."
   "xhigh" "Hard reasoning: a subtle concurrency or security bug, a proof, an architecture decision where a wrong call is expensive."
   "max" "The hardest asks: open, research-grade problems where every step of reasoning counts."})

(def effort-ask-chars "How much of a turn's ask the decider reads: its opening, where the ask is." 8000)

(defn decider-effort
  "The rung the pinned decider picks for ASK, a turn's text: never off,
  which disables reasoning rather than sizing it. The rung, or an error
  naming why there is none."
  [ask]
  (def rungs (filter |(not= "off" $) provider/efforts))
  (def criteria @{})
  (each r rungs (put criteria r (or (get effort-rubrics r) :null)))
  (def answers (decider-ask (string/slice ask 0 (min (length ask) effort-ask-chars))
                            {"effort" {"type" "choice"
                                       "instructions" "How much reasoning does a coding agent need to answer this ask well? Pick the lightest level that is still enough."
                                       "criteria" criteria}}))
  (def choice (get-in answers ["effort" "choice"]))
  (or (find |(= $ choice) rungs)
      (error (string "the decider answered " (describe choice) ", no rung of the ladder"))))

(defn- note-effort-routing [text]
  (try (organism/notice text :level :warning :key "effort-auto") ([_] nil)))

(defn route-turn-effort
  "The effort a turn binds when its pick is auto: the rung the decider
  picks for ASK, else FALLBACK, the default effort -- the model's own (nil)
  when that is auto as well. => [EFFORT ROUTED?]."
  [ask fallback]
  (def fallback (unless (auto-effort? fallback) fallback))
  (if (util/blank? ask)
    [fallback false]
    (try
      (let [rung (decider-effort ask)]
        (note-effort-routing nil)
        [rung true])
      ([e]
        (note-effort-routing (string "effort auto fell back to " (or fallback "the model's own") ": " e))
        [fallback false]))))

(evolve/expose 'complete complete (get (dyn 'complete) :doc))
(evolve/expose 'decider-ask decider-ask (get (dyn 'decider-ask) :doc))
(evolve/expose 'select-auxiliary-model
               (fn [model &named provider effort] (select-auxiliary-model model :provider provider :effort effort :effort-given (not (nil? effort))))
               "Pin the auxiliary model side work runs on; nil takes it out.")
(evolve/expose 'select-decider-model (fn [id &named model] (select-decider-model id :model model))
               "Pin the decider (general.decider_model); nil takes it out.")
