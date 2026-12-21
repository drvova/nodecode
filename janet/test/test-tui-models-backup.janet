# test-tui-models-backup.janet -- /models' Backup tab over the failover
# route: the chain in the order a failing turn tries it, Enter taking one
# out, Add picking a model that goes last; and the route itself.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's tui/commands/models.lisp (models-backup-rows,
# models-backup-act) as far as this port's provider layer reads a chain.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/config)
(import /nodecode/paths)
(import /nodecode/boot)
(import /nodecode/cells)
(import /nodecode/api)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/editor)
(import /nodecode/tui/model :as m)
(import /nodecode/tui/frame)
(import /nodecode/tui/dialog)
(import /nodecode/tui/composer)
(import /nodecode/tui/models)
(import /nodecode/tui/commands)
(import /nodecode/tui/transcript/layout :as lay)
(import /nodecode/provider)
(import /test/mock)

(def home (scratch-home "tui-models-backup"))
(os/setenv "HOME" home)
(spit (paths/config-path) `{"general": {"default_model": {"provider": "acme", "model": "m1"}},
  "providers": {"acme": {"sdk": "openai-completions", "base_url": "https://a.example.invalid/v1", "models": ["m1", "m2"]}}}`)
(config/invalidate)
(boot/start (util/path-join home "history.jsonl"))
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(commands/put-handlers)

(defn caught [f] (try (do (f) nil) ([e] (string e))))

(deftest "/models: a row's context reads compactly, as the header counts tokens"
  (def rows (models/models-rows {"models" [{"provider" "p" "model" "a" "context" 1000000}
                                           {"provider" "p" "model" "b" "context" 200000}
                                           {"provider" "p" "model" "c"}]}))
  (check (deep= @["1M context" "200k context" ""] (map |($ :detail) (filter |(not ($ :heading)) rows)))
         "1M and 200k, nothing when the catalogue has no size"))

(deftest "route: /api/gateway/failover reads and writes the chain and the triggers"
  (def empty (cells/api "GET" "/api/gateway/failover"))
  (check (deep= @[] (empty "chain")))
  (check (deep= @["rate_limit" "outage" "slow_start" "broken_answer" "refusal"] (map |($ "id") (empty "triggers"))))
  (check (all |($ "on") (empty "triggers")) "every trigger is on when failover.on names none")
  (def r (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]}))
  (check (= "m2" (get-in r ["chain" 0 "model"])))
  (check (= :null (get-in r ["chain" 0 "answered_at"])) "never answered")
  (check (= 0 (get-in r ["chain" 0 "tried"])))
  (check (= "m2" (get-in (config/get-in ["failover" "chain"]) [0 "model"])) "the provider layer's key")
  (def t (cells/api "POST" "/api/gateway/failover" {"on" ["refusal" "rate_limit"]}))
  (check (deep= @["rate_limit" "refusal"] (config/get-in ["failover" "on"])) "written in catalog order")
  (check (deep= @[true false false false true] (map |($ "on") (t "triggers"))))
  (check (string/find "chain must be" (caught |(cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" 1}]}))))
  (check (string/find "trigger ids" (caught |(cells/api "POST" "/api/gateway/failover" {"on" ["nope"]}))))
  (cells/api "POST" "/api/gateway/failover" {"on" ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]}))

(deftest "route: the auxiliary model and the decider"
  (check (= :null ((cells/api "GET" "/api/gateway/auxiliary-model") "provider")) "none: each session's own")
  (def a (cells/api "POST" "/api/gateway/auxiliary-model" {"provider" "acme" "model" "m2"}))
  (check (= "m2" (a "model")))
  (check (index-of "low" (a "efforts")) "its ladder, for the effort view")
  (check (= "m2" (config/get-in ["general" "auxiliary_model" "model"])))
  (def e (cells/api "POST" "/api/gateway/auxiliary-model" {"provider" "acme" "model" "m2" "effort" "high"}))
  (check (= "high" (e "effort")))
  (check (string/find "rungs" (caught |(cells/api "POST" "/api/gateway/auxiliary-model" {"provider" "acme" "model" "m2" "effort" "loud"}))))
  (check (string/find "no provider named" (caught |(cells/api "POST" "/api/gateway/auxiliary-model" {"provider" "nope" "model" "x"}))))
  (check (= :null ((cells/api "POST" "/api/gateway/auxiliary-model" {"model" :null}) "model")) "null takes it out")
  (check (nil? (config/get-in ["general" "auxiliary_model"])))
  (def dd (cells/api "GET" "/api/gateway/decider-model"))
  (check (= :null (dd "provider")))
  (check (= "djev" (get-in dd ["deciders" 0 "id"])))
  (check (= true (get-in dd ["deciders" 0 "local"])))
  (check (= "dgemma" ((cells/api "POST" "/api/gateway/decider-model" {"provider" "djev"}) "model")))
  (check (string/find "no decider" (caught |(cells/api "POST" "/api/gateway/decider-model" {"provider" "zz"}))))
  (cells/api "POST" "/api/gateway/decider-model" {"provider" :null})
  (check (nil? (config/get-in ["general" "decider_model"]))))

# The TUI over the in-process control surface.
# The listing refresh an open asks for is recorded, not fetched: the
# provider's base is no host.
(def calls @[])
(set models/api-call (fn [model method path body then]
                       (array/push calls [method path body])
                       (then model (if (= path "/api/gateway/provider-models/refresh") @{"refreshed" (body "ids")}
                                     (try (cells/api method path body) ([e] @{:error (string e)}))))))

(defn press [model code] (frame/update model (msg/key code :text (if (bytes? code) code ""))))
(defn visible [model] (filter |(and $ (not (empty? $))) (map |($ :label) (dialog/picker-visible-rows (dialog/current model)))))
(defn highlight [model wanted]
  (def d (dialog/current model))
  (put d :selection (find-index |(= wanted ($ :label)) (dialog/picker-visible-rows d))))
(defn status [model] (string (get-in model [:composer :status :text] (get model :status ""))))

(deftest "/models: the model this session runs on says so"
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 40))
  (put model :target @{"provider" "acme" "model" "m1"})
  (models/open-models-picker model)
  (def rows (dialog/picker-visible-rows (dialog/current model)))
  (def m1 (find |(deep= ["acme" "m1"] ($ :value)) rows))
  (check (and m1 (= "main" (get-in m1 [:badge 0]))) (string/format "%j" (map |[($ :label) ($ :badge)] rows)))
  (check (not (find |(and (not= m1 $) ($ :badge) (= "main" (get-in $ [:badge 0]))) rows)) "no other row"))

(deftest "/models: Backup with no chain says so, and offers nothing to test"
  (def rows (models/backup-rows @{"chain" @[] "triggers" @[]}))
  (def labels (map |($ :label) rows))
  (check (= "No backups yet · a failing model ends the turn" (first labels)) (string/format "%j" labels))
  (check (index-of "Add a backup…" labels))
  (check (not (index-of "Test backups" labels)) "nothing to test")
  (def some (map |($ :label) (models/backup-rows @{"chain" @[@{"provider" "acme" "model" "m2"}] "triggers" @[]})))
  (check (= "Tried in order · enter takes one out" (first some)))
  (check (index-of "Test backups" some)))

(deftest "/models: four tabs; Backup: Enter takes a backup out, Add puts one last, triggers switch"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]})
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 40))
  (models/open-models-picker model)
  (def d (dialog/current model))
  (check (deep= @["Main" "Auxiliary" "Decider" "Backup"] (map |($ :label) (d :tabs))))
  (check (find |(= "m1" $) (visible model)) "Main lists the models")
  (check (not (find |(= "1. m2" $) (visible model))) "not the chain")
  (dialog/picker-tab-pick model 3)
  (check (deep= @["Tried in order · enter takes one out" "1. m2" "Add a backup…" "Test backups"
                  "Switch when the model hits" "✓ rate limit" "✓ outage" "✓ slow start" "✓ broken answer" "✓ refusal"]
                (visible model)) (string/format "%j" (visible model)))
  # Add: pick m1, it goes last.
  (highlight model "Add a backup…")
  (press model :enter)
  (def picker (dialog/current model))
  (check (= "Add a backup" (picker :title)))
  (check (nil? (picker :tabs)) "the add picker is the models alone")
  (check (all |(= "" ($ :key)) (picker :rows)) "the heading names the provider once: no column of it on each row")
  (highlight model "m1")
  (press model :enter)
  (check (deep= @["m2" "m1"] (map |($ "model") (config/get-in ["failover" "chain"]))) "it goes last")
  (def again (dialog/current model))
  (check (= 3 (again :tab)) "back on the Backup tab")
  (check (find |(= "2. m1" $) (visible model)))
  (highlight model "1. m2")
  (press model :enter)
  (check (deep= @["m1"] (map |($ "model") (config/get-in ["failover" "chain"]))) "Enter takes one out")
  # A trigger row switches it.
  (highlight model "✓ refusal")
  (press model :enter)
  (check (deep= @["rate_limit" "outage" "slow_start" "broken_answer"] (config/get-in ["failover" "on"])) "refusal off")
  (check (find |(= "  refusal" $) (visible model)) "the row says it is off")
  (check (string/find "refusal" ((dialog/picker-highlighted-row (dialog/current model)) :label)) "the selection stays on it")
  (press model :enter)
  (check (index-of "refusal" (config/get-in ["failover" "on"])) "a second Enter turns it back on, adds nothing")
  (check (= 1 (length (config/get-in ["failover" "chain"]))) "the chain as it was"))

(deftest "/models: Auxiliary lands the side model and asks its effort; Same as main takes it out"
  (def model (m/make-model :session-id "s-ma"))
  (frame/update model (msg/window-size 100 40))
  (models/open-models-picker model :tab "aux")
  (check (= 1 ((dialog/current model) :tab)))
  (check (= "Side calls, recaps, summaries" (first (visible model))))
  (check (find |(= "Same as main" $) (visible model)))
  (check (find |(= "m2" $) (visible model)) "the shared model rows")
  (highlight model "m2")
  (press model :enter)
  (check (= "m2" (config/get-in ["general" "auxiliary_model" "model"])) "the pick is general.auxiliary_model")
  (check (nil? (config/get-in ["failover" "chain" 1])) "and nothing else")
  (def effort (dialog/current model))
  (check (= :think (effort :kind)) "its reasoning ladder opens")
  (highlight model "low")
  (press model :enter)
  (check (= "low" (config/get-in ["general" "auxiliary_model" "effort"])))
  (check (= "acme" (get-in (provider/target) ["provider"])) "the main model did not move")
  (models/open-models-picker model :tab "aux")
  (check (= "m2" ((dialog/picker-highlighted-row (dialog/current model)) :label)) "the one in use comes first")
  (highlight model "Same as main")
  (press model :enter)
  (check (nil? (config/get-in ["general" "auxiliary_model"]))))

(deftest "/models: Decider pins one, None takes it out"
  (def model (m/make-model :session-id "s-md"))
  (frame/update model (msg/window-size 100 40))
  (models/open-models-picker model :tab "decider")
  (check (deep= @["Judgments as probabilities" "None" "DJev"] (visible model)) (string/format "%j" (visible model)))
  (highlight model "DJev")
  (press model :enter)
  (check (= "djev" (config/get-in ["general" "decider_model" "provider"])))
  (models/open-models-picker model :tab "decider")
  (check (deep= @["Judgments as probabilities" "DJev" "None"] (visible model)) "in use first")
  (def r (dialog/picker-highlighted-row (dialog/current model)))
  (check (= "dgemma · local · 127.0.0.1:8011" (r :detail)) (r :detail))
  (check (= "in use" (get-in r [:badge 0])) "the one in use says so in its badge")
  (highlight model "None")
  (press model :enter)
  (check (nil? (config/get-in ["general" "decider_model"]))))

(deftest "Test backups asks each backup once"
  (def mk (mock/start))
  (array/push (mk :script) {:text "OK"})
  (array/push (mk :script) {:status 401})
  (config/set-in! ["providers" "mk"] {"sdk" "openai-completions" "base_url" (string (mk :url) "/v1") "api_key" "k"})
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "mk" "model" "good"} {"provider" "mk" "model" "bad"}]})
  (def r (cells/api "POST" "/api/gateway/failover/test" {}))
  (check (deep= @[true false] (map |($ "ok") (r "results"))) (string/format "%j" r))
  (check (= 2 (length (mk :requests))) "once each: no retry, no chain")
  (check (string/find "401" (get-in r ["results" 1 "reason"])))
  (check (string/has-prefix? "backups: good ✓ " (models/test-summary r)))
  (check (string/find "bad ✗ HTTP 401" (models/test-summary r))))

(deftest "a trigger switched off keeps a failure on the selection"
  (def mk (mock/start))
  (config/set-in! ["providers" "mk"] {"sdk" "openai-completions" "base_url" (string (mk :url) "/v1") "api_key" "k" "request_max_retries" 0})
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "mk" "model" "backup"}]
                                              "on" ["outage"]})
  (array/push (mk :script) {:status 429})
  (array/push (mk :script) {:text "from the backup"})
  (def t (provider/target {"provider" "mk" "model" "main"}))
  (check (string/find "429" (string/format "%j" (try (provider/complete t "s" [] [] (fn [_])) ([e] e)))) "a rate limit stands")
  (check (= 1 (length (mk :requests))) "no backup asked")
  (array/clear (mk :script))
  (array/push (mk :script) {:status 500})
  (array/push (mk :script) {:text "from the backup"})
  (def r (provider/complete t "s" [] [] (fn [_])))
  (check (= "backup" (r "model")) "an outage walks the chain"))

(deftest "/models: an open refreshes the stale listings, then reads the list again"
  (array/clear calls)
  (def model (m/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (models/open-models-picker model)
  (def paths (map |($ 1) calls))
  (def at (index-of "/api/gateway/provider-models/refresh" paths))
  (check at (string/format "%j" paths))
  (check (index-of "acme" (get-in calls [at 2 "ids"])) (string/format "%j" (get-in calls [at 2 "ids"])))
  (check (= "/api/gateway/models" (last paths)) "the list read again after it")
  (check (< 1 (length (filter |(= "/api/gateway/models" $) paths))) "twice in all"))

(deftest "/models: away from the organism the list says why it is empty, at once"
  (array/clear calls)
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 40))
  (put model :disconnected true)
  (models/open-models-picker model)
  (def d (dialog/current model))
  (def rows (dialog/picker-visible-rows d))
  (check (= "Couldn't load models: the organism is not connected" ((first rows) :label)) ((first rows) :label))
  (check ((first rows) :heading) "a row that cannot be picked")
  (check (not ((dialog/picker-highlighted-row d) :heading)) "the highlight is past it")
  (check (not (find |(= "/api/gateway/models" ($ 1)) calls)) "nothing is asked of the organism")
  (press model :escape))

(deftest "/model PROVIDER MODEL sets this session's model only when the provider lists it"
  (array/clear calls)
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 40))
  (each c "/model acme nosuch" (press model (string/from-bytes c)))
  (press model :enter)
  (check (not (find |(= "POST" ($ 0)) calls)) "an unlisted model is not set")
  (check (= "/model acme nosuch" (string/trim (editor/value (model :editor)))) "the line comes back to fix")
  (check (string/find "No model named “nosuch” under acme" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text]))
  (editor/reset (model :editor))
  (each c "/model acme/m1" (press model (string/from-bytes c)))
  (press model :enter)
  (check (find |(and (= "POST" ($ 0)) (= "/api/gateway/sessions/s-mb/model" ($ 1)) (= "m1" (get ($ 2) "model"))) calls)
         (string/format "%j" calls))
  (array/clear calls)
  (editor/reset (model :editor))
  (each c "/model m1" (press model (string/from-bytes c)))
  (press model :enter)
  (check (find |(and (= "POST" ($ 0)) (= "m1" (get ($ 2) "model"))) calls) "loose words land the one model they name"))

(deftest "/model words: a model's own words, id and name land it; a refusal keeps the word typed"
  (def real models/api-call)
  (def posted @[])
  (def listing @{"models" @[@{"provider" "anthropic" "model" "claude-sonnet-5-5" "name" "Claude Sonnet 5.5"}
                            @{"provider" "anthropic" "model" "claude-sonnet-5" "name" "Claude Sonnet 5"}
                            @{"provider" "anthropic" "model" "claude-haiku-5-5" "name" "Claude Haiku 5.5"}
                            @{"provider" "anthropic" "model" "claude-haiku-4-5-20251001" "name" "Claude Haiku 4.5 (2025-10-01)"}
                            @{"provider" "anthropic" "model" "claude-haiku-4-5" "name" "Claude Haiku 4.5"}]})
  (set models/api-call (fn [model method path body then]
                         (if (= method "GET") (then model listing)
                           (do (array/push posted (body "model")) (then model @{})))))
  (defer (set models/api-call real)
    (def model (m/make-model :session-id "s-mb"))
    (frame/update model (msg/window-size 100 40))
    (each [typed want] [["sonnet 5.5" "claude-sonnet-5-5"] ["sonnet 5" "claude-sonnet-5"]
                        ["haiku 5.5" "claude-haiku-5-5"] ["claude-haiku-5-5" "claude-haiku-5-5"]
                        ["Claude Haiku 5.5" "claude-haiku-5-5"] ["anthropic/claude-haiku-4-5" "claude-haiku-4-5"]
                        ["haiku 4.5" "claude-haiku-4-5"] ["son 5.5" "claude-sonnet-5-5"]
                        # A family named alone: its newest, first in the listing.
                        ["sonnet" "claude-sonnet-5-5"] ["haiku" "claude-haiku-5-5"]]
      (array/clear posted)
      (editor/reset (model :editor))
      (commands/execute-slash-command model (string "/models " typed))
      (check (= want (last posted)) (string/format "%s lands %s: %j %j" typed want posted (get-in model [:composer-status :text]))))
    (array/clear posted)
    (editor/reset (model :editor))
    (commands/execute-slash-command model "/models 5 5")
    (check (empty? posted) "versions that name several alike land none")
    (check (string/find "matches 2 models" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text]))
    (check (= "/models 5 5" (string/trim (editor/value (model :editor)))) "the line comes back as typed")
    # A word every family shares names none of them.
    (array/clear posted)
    (editor/reset (model :editor))
    (commands/execute-slash-command model "/models claude")
    (check (empty? posted) (string/format "claude lands nothing: %j" posted))
    (check (= "“claude” matches 5 models; name one: claude-sonnet-5-5, claude-sonnet-5, claude-haiku-5-5, …"
              (get-in model [:composer-status :text] "")) (string "what to do first, the provider not repeated: " (get-in model [:composer-status :text])))
    # A provider named alone, in any case, opens the list of its models.
    (each typed ["anthropic" "ANTHROPIC"]
      (array/clear posted)
      (editor/reset (model :editor))
      (dialog/set-dialog model nil)
      (commands/execute-slash-command model (string "/models " typed))
      (check (empty? (filter truthy? posted)) (string typed ": lands nothing"))
      (def d (dialog/current model))
      (check (and d (= "Models · anthropic" (d :title))) (string typed ": opens the provider's list: " (and d (d :title)))))))

(deftest "/models: a narrow window keeps every tab whole, letting the title go first"
  (def model (m/make-model :session-id "s-mb"))
  (defn strip [w]
    (frame/update model (msg/window-size w 30))
    (find |(string/find "Auxiliary" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (frame/update model (msg/window-size 100 30))
  (models/open-models-picker model)
  (def wide (strip 100))
  (check (and wide (string/find "Models" wide) (string/find "Backup" wide)) wide)
  (each w [50 44]
    (def narrow (strip w))
    (check (and narrow (string/find "Backup" narrow) (string/find "Decider" narrow)) (string w ": " narrow))))

(deftest "Shift+Tab steps the reasoning effort to the next rung, round past the last"
  (def was models/api-call)
  (var effort "high")
  (def posts @[])
  (set models/api-call (fn [model method path body then]
                         (cond (string/has-prefix? "/api/gateway/target" path)
                               (then model @{"provider" "acme" "model" "m1" "effort" effort "efforts" @["low" "medium" "high"]})
                               (string/has-suffix? "/effort" path)
                               (do (array/push posts (body "effort")) (set effort (body "effort")) (then model @{}))
                               (then model @{}))))
  (put frame/chord-handlers :cycle-effort models/cycle-effort)
  (def model (m/make-model :session-id "s-cy"))
  (frame/update model (msg/window-size 100 30))
  (frame/update model (msg/key :tab :mod msg/mod-shift))
  (check (deep= @["low"] posts) "past the last rung, the first")
  (check (string/find "Reasoning effort: low" (get-in model [:composer-status :text] "")) "and it says so")
  (frame/update model (msg/key :tab :mod msg/mod-shift))
  (check (deep= @["low" "medium"] posts) "then the next")
  (set models/api-call was))

(deftest "a decider's address is tried: nothing listening is told apart from a server"
  (def srv (net/listen "127.0.0.1" "0"))
  (def [_ port] (net/localname srv))
  (check (= true (models/decider-answers? (string "http://127.0.0.1:" port))) "a listening server answers")
  (:close srv)
  (check (= false (models/decider-answers? (string "http://127.0.0.1:" port))) "a closed port does not")
  (check (nil? (models/decider-answers? "not a url")) "an address it cannot read: no verdict"))

(deftest "model picker under 80 columns: a badged name a little past the others keeps its size in the size column"
  (each [w h] [[56 18] [64 20]]
    (def model (m/make-model :session-id "s-a"))
    (frame/update model (msg/window-size w h))
    (def rows (models/models-rows {"models" [{"provider" "acme" "model" "a" "name" "Acme Fable 5.2" "context" 1000000}
                                             {"provider" "acme" "model" "b" "name" "Acme Sonnet 5.5 Turbo" "context" 1000000}
                                             {"provider" "acme" "model" "c" "name" "Acme Opus 4.5 (latest)xx" "context" 200000}]}))
    (put (rows 2) :badge ["main" :success])
    (array/insert rows 0 (dialog/picker-row :label "Connect a provider…" :value :connect :detail "save a provider's key"))
    (array/push rows (dialog/picker-row :label "Add a backup…" :tab "backup" :detail "pick a model; it goes last"))
    (dialog/register-picker-tabs (dialog/open-picker-dialog model "Models" rows nil) models/models-tabs 0)
    (def frame (map lay/plain-frame-row (frame/compose-frame model)))
    (def at (seq [r :in frame :when (string/find "Acme" r)] (first (peg/match ~(* (thru "Acme") (thru "  ") (any " ") ($)) r))))
    (check (and (= 3 (length at)) (all |(= (first at) $) at)) (string w ": the sizes line up\n" (string/join frame "\n")))))

(deftest "/models: stepping to a shorter tab keeps the panel's height, so the tab strip stays put"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 120 36))
  (def rows (models/models-rows {"models" (seq [i :range [0 9]] {"provider" "acme" "model" (string i) "name" (string "Acme " i) "context" 200000})}))
  (array/push rows (dialog/picker-row :label "None" :tab "decider" :detail "nothing decides"))
  (each i (range 4) (array/push rows (dialog/picker-row :label (string "Backup " i) :tab "backup" :detail "a backup")))
  (def d (dialog/register-picker-tabs (dialog/open-picker-dialog model "Models" rows nil) models/models-tabs 0))
  (defn strip-row [] (find-index |(string/find "Auxiliary" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (def at (strip-row))
  (each tab [1 2 3 0]
    (dialog/picker-tab-mutate d (- tab (d :tab)))
    (check (= at (strip-row)) (string/format "tab %d: the strip on row %j, not %j" tab at (strip-row)))))

(deftest "/models: the panel opens at its tallest tab's height, so a first visit to a longer tab keeps the strip put"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 120 36))
  (def rows (models/models-rows {"models" (seq [i :range [0 3]] {"provider" "acme" "model" (string i) "name" (string "Acme " i) "context" 200000})}))
  (each i (range 8) (array/push rows (dialog/picker-row :label (string "Side " i) :tab "aux" :detail "side work")))
  (def d (dialog/register-picker-tabs (dialog/open-picker-dialog model "Models" rows nil) models/models-tabs 0))
  (defn strip-row [] (find-index |(string/find "Auxiliary" $) (map lay/plain-frame-row (frame/compose-frame model))))
  (def at (strip-row))
  (each tab [1 0 2 3]
    (dialog/picker-tab-mutate d (- tab (d :tab)))
    (check (= at (strip-row)) (string/format "tab %d: the strip on row %j, not %j" tab at (strip-row)))))

(deftest "model picker at 40 columns: the window's size gives way before a name loses its version"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 40 12))
  (dialog/open-picker-dialog model "Models"
                             (models/models-rows {"models" [{"provider" "anthropic" "model" "claude-sonnet-5-5" "name" "Claude Sonnet 5.5" "context" 1000000}
                                                            {"provider" "anthropic" "model" "claude-sonnet-5" "name" "Claude Sonnet 5" "context" 200000}]})
                             nil)
  (def rows (map lay/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Claude Sonnet 5.5" $) rows) (string/join rows "\n"))
  (check (not (find |(string/find "1M…" $) rows)) "no size cut to a stub"))

(import /nodecode/tui/mouse)
(import /nodecode/ui/text)
(deftest "/models' tab strip never cuts a tab: too narrow, it shows whole tabs around the active one"
  (each [w tab] [[40 nil] [30 nil] [30 "backup"] [24 "decider"]]
    (def model (m/make-model :session-id "s-mb"))
    (frame/update model (msg/window-size w 16))
    (if tab (models/open-models-picker model :tab tab) (models/open-models-picker model))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def strip (find |(string/find "Main" $) rows))
    (def strip (or strip (find |(or (string/find "Backup" $) (string/find "Decider" $)) rows)))
    (def words (filter |(not (empty? $)) (string/split " " (string/trim (string/replace-all "[" "" (string/replace-all "]" "" (or strip "")))))))
    (check (and strip (all |(index-of $ ["Main" "Auxiliary" "Decider" "Backup" "…"]) words))
           (string/format "%d columns, %q: whole tabs only: %q" w tab strip))
    (when tab (check (string/find (util/capitalized tab) strip) (string "the active tab shows: " strip)))))

(deftest "/models' narrow tab strip: a click on a … shows the tab hidden past it"
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 30 16))
  (models/open-models-picker model)
  (defn strip [] (find |(string/find "Main" $) (map mouse/plain-frame-row (frame/compose-frame model))))
  (defn click-last-mark []
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (def y (find-index |(and (string/find "…" $) (or (string/find "Main" $) (string/find "Auxiliary" $) (string/find "Backup" $))) rows))
    (def row (rows y))
    (def x (inc (text/display-width (string/slice row 0 (last (string/find-all "…" row))))))
    (each kind [:click :release] (frame/update model (msg/mouse kind x (inc y) :button :left))))
  (check (= 0 ((dialog/current model) :tab)) "on Main")
  (check (string/has-suffix? "…" (string/trimr (or (strip) ""))) (string "more tabs past the strip: " (strip)))
  (def before ((dialog/current model) :tab))
  (click-last-mark)
  (check (> ((dialog/current model) :tab) before) (string/format "the … moved on: tab %q" ((dialog/current model) :tab))))

(deftest "/models' Backup tab: a search says it looks through backups, and Add a backup… stays"
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 30))
  (models/open-models-picker model :tab "backup")
  (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Type to search backups…" $) rows) (string/join rows "\n"))
  (each c ["o" "p" "u" "s"] (press model c))
  (check (find |(= "Add a backup…" $) (visible model)) (string/format "a query hides no action: %j" (visible model)))
  (models/open-models-picker model)
  (def main (map mouse/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "Type to search models…" $) main) "Main still searches models"))

(deftest "model picker at 120: every model's detail starts at one column; a Connect list's badges widen no column"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 120 20))
  (def rows (models/models-rows {"models" [{"provider" "anthropic" "model" "a" "name" "Claude Sonnet 5.5" "context" 1000000}
                                           {"provider" "anthropic" "model" "b" "name" "Claude Opus 4.5" "context" 200000}
                                           {"provider" "anthropic" "model" "c" "name" "Claude Haiku 4.5 (latest)" "context" 200000}]}))
  (put (rows 1) :badge ["main" :success])
  (dialog/open-picker-dialog model "Models" [(dialog/picker-row :label "Connect a provider…" :value :connect :detail "save a provider's key") ;rows] nil)
  (def shown (map lay/plain-frame-row (frame/compose-frame model)))
  (def at (seq [r :in shown :when (string/find " context" r)] (or (string/find "1M context" r) (string/find "200k context" r))))
  (check (and (= 3 (length at)) (all |(= $ (first at)) at)) (string/format "detail columns %j\n%s" at (string/join shown "\n")))
  (frame/update model (msg/key :escape))
  (dialog/open-picker-dialog model "Connect"
                             [(dialog/picker-row :label "anthropic" :value 1 :badge ["connected (env)" :success])
                              (dialog/picker-row :label "google" :value 2 :detail "aistudio.google.com")
                              (dialog/picker-row :label "openrouter" :value 3 :detail "openrouter.ai/keys")] nil)
  (def shown (map lay/plain-frame-row (frame/compose-frame model)))
  (def g (find |(string/find "aistudio" $) shown))
  (check (and g (string/find "google      aistudio.google.com" g)) (string/join shown "\n")))

(deftest "Connect list at 30 columns: a badge drops its (env) before the provider's name is cut to a stub"
  (def model (m/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 30 10))
  (dialog/open-picker-dialog model "Connect"
                             [(dialog/picker-row :label "anthropic" :value 1 :badge ["connected (env)" :success])
                              (dialog/picker-row :label "ollama" :value 2 :badge ["local" :muted])] nil)
  (def shown (map lay/plain-frame-row (frame/compose-frame model)))
  (def a (find |(string/find "connected" $) shown))
  (check (and a (string/find "anthropic connected" a) (not (string/find "(env)" a))) (string/join shown "\n"))
  (check (find |(string/find "ollama local" $) shown) "a badge that fits stays as it is")
  (frame/update model (msg/window-size 40 16))
  (def wide (map lay/plain-frame-row (frame/compose-frame model)))
  (check (find |(string/find "anthropic connected (env)" $) wide) (string/join wide "\n")))

(deftest "/models at 30 columns: Auxiliary and Decider still mark the choice in use"
  (each [tab pick] [["decider" "DJev"] ["aux" "m2"] ["decider" "None"]]
    (def model (m/make-model :session-id "s-mn"))
    (frame/update model (msg/window-size 100 40))
    (models/open-models-picker model :tab tab)
    (highlight model pick)
    (press model :enter)
    (while (dialog/current model) (press model :escape))
    (frame/update model (msg/window-size 30 12))
    (models/open-models-picker model :tab tab)
    (def shown (map lay/plain-frame-row (frame/compose-frame model)))
    (def marked (filter |(string/find "in use" $) shown))
    (check (and (= 1 (length marked)) (string/find pick (first marked)))
           (string/format "%s: %s" tab (string/join shown "\n")))))

(deftest "/models: an Auxiliary pick with no rung chosen marks Default current, says its rung, and says the pick once the ladder closes"
  (cells/api "POST" "/api/gateway/auxiliary-model" {"model" :null})
  (def model (m/make-model :session-id "s-mae"))
  (frame/update model (msg/window-size 80 24))
  (models/open-models-picker model :tab "aux")
  (highlight model "m2")
  (press model :enter)
  (def d (dialog/current model))
  (check (= :think (d :kind)) "its reasoning ladder opens")
  (def rows (dialog/picker-visible-rows d))
  (def badged (seq [r :in rows :when (r :badge)] (r :label)))
  (check (deep= @["Default"] badged) (string/format "only Default is current: %j" badged))
  (check (= "Default" ((dialog/picker-highlighted-row d) :label)) "and the selection is on it")
  (check (= "minimal, the lightest it offers" ((first rows) :detail)) ((first rows) :detail))
  (check (not (string/find "Auxiliary model" (get-in model [:composer-status :text] ""))) (string "no status over the ladder's hints: " (get-in model [:composer-status :text] "")))
  (check (peg/find '(* "enter" :s+ "choose") (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n")) "enter chooses, as Main's ladder")
  (press model :escape)
  (check (string/find "Auxiliary model: acme/m2" (get-in model [:composer-status :text] "")) (string "closed, the pick is said: " (get-in model [:composer-status :text] "")))
  (cells/api "POST" "/api/gateway/auxiliary-model" {"model" :null}))

(deftest "/models: a Main pick opens its reasoning effort view, and says the pick once that closes"
  (def was models/api-call)
  (def posts @[])
  (set models/api-call (fn [model method path body then]
                         (cond (string/has-suffix? "/model" path)
                               (do (array/push posts [path (body "model")]) (then model @{}))
                               (string/has-prefix? "/api/gateway/target" path)
                               (then model @{"provider" "acme" "model" "m2" "effort" "high" "efforts" @["low" "medium" "high"]})
                               (string/has-suffix? "/effort" path)
                               (do (array/push posts [path (body "effort")]) (then model @{}))
                               (was model method path body then))))
  (def model (m/make-model :session-id "s-me"))
  (frame/update model (msg/window-size 100 40))
  (models/open-models-picker model)
  (highlight model "m2")
  (press model :enter)
  (check (deep= @[["/api/gateway/sessions/s-me/model" "m2"]] posts) (string/format "%q" posts))
  (check (= :think ((dialog/current model) :kind)) "its reasoning effort view opens")
  (check (not (string/find "Model:" (get-in model [:composer-status :text] ""))) (string "no line over the view's hints: " (get-in model [:composer-status :text] "")))
  (highlight model "low")
  (press model :enter)
  (check (deep= ["/api/gateway/sessions/s-me/effort" "low"] (last posts)) (string/format "%q" posts))
  (check (= "Model: acme/m2 · reasoning effort: low" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text] ""))
  (models/open-models-picker model)
  (highlight model "m2")
  (press model :enter)
  (press model :escape)
  (check (nil? (dialog/current model)) "Esc closes the view")
  (check (= "Model: acme/m2" (get-in model [:composer-status :text] "")) (string "the pick said once it closes: " (get-in model [:composer-status :text] "")))
  (set models/api-call was))

(deftest "/models effort view: with no rung chosen, Default is current and selected"
  (def was models/api-call)
  (var set? false)
  (def posts @[])
  (set models/api-call (fn [model method path body then]
                         (cond (string/has-prefix? "/api/gateway/target" path)
                               (then model @{"provider" "acme" "model" "m2" "effort" "medium" "effort_set" set?
                                             "efforts" @["low" "medium" "high"]})
                               (string/has-suffix? "/effort" path)
                               (do (array/push posts (body "effort")) (then model @{}))
                               (then model @{}))))
  (def model (m/make-model :session-id "s-ed"))
  (frame/update model (msg/window-size 100 40))
  (models/open-effort-view model (fn [model effort] (array/push posts [:picked effort])))
  (def d (dialog/current model))
  (def row (dialog/picker-highlighted-row d))
  (check (= :default (row :value)) (string/format "selected: %q" (row :label)))
  (check (= "current" (get-in row [:badge 0])) "Default carries the badge")
  (check (nil? (get-in (find |(= "medium" ($ :value)) (d :rows)) [:badge])) "not the rung it resolves to")
  (press model :escape)
  (set set? true)
  (models/open-effort-view model (fn [model effort] nil))
  (check (= "medium" ((dialog/picker-highlighted-row (dialog/current model)) :value)) "a chosen rung is current")
  (press model :escape)
  (set models/api-call was))

(deftest "/models' Backup tab that fits its window draws no scrollbar: the blank row ending a tab is no row of the list"
  (def model (m/make-model :session-id "s-bk"))
  (frame/update model (msg/window-size 56 18))
  (def triggers (seq [id :in ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]]
                  @{"id" id "label" (string/replace "_" " " id) "on" true}))
  (def rows @[(dialog/picker-row :label "m1" :key "acme" :detail "200k context" :value ["acme" "m1"])
              ;(models/backup-rows @{"chain" @[] "triggers" triggers})])
  (def d (dialog/register-picker-tabs (dialog/open-picker-dialog model "Models" rows nil) models/models-tabs 3))
  (check (not (get (last (dialog/picker-visible-rows d)) :heading)) "the list ends on its last trigger")
  (def frame (map lay/plain-frame-row (frame/compose-frame model)))
  (def strip (find-index |(string/find "Auxiliary" $) frame))
  (def keys (find-index |(string/find "esc " $) frame))
  (def panel (array/slice frame strip keys))
  (check (find |(string/find "refusal" $) panel) (string/join frame "\n"))
  (check (not (find |(string/find "█" $) panel)) (string/format "no scrollbar beside a list that fits:\n%s" (string/join frame "\n")))
  (press model :escape))

(deftest "/models Backup: each click after the first on a trigger row switches it, as on the /settings sheet"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}] "on" ["rate_limit" "slow_start"]})
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 120 36))
  (models/open-models-picker model :tab "backup")
  (defn on? [] (truthy? (index-of "slow_start" (config/get-in ["failover" "on"]))))
  (defn click []
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (def y (find-index |(string/find "slow start" $) rows))
    (def x (string/find "slow start" (rows y)))
    (each kind [:click :release] (frame/update model (msg/mouse kind (+ x 2) (+ y 1) :button :left))))
  (click)
  (check (on?) "the first click only picks the row")
  (def seen (seq [_ :range [0 4]] (click) (on?)))
  (check (deep= @[false true false true] seen) (string/format "one switch a click: %j" seen))
  # A removed backup's place is another backup's row: the click that took
  # one out only picks the next.
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"} {"provider" "acme" "model" "m1"}]})
  (dialog/set-dialog model nil)
  (models/open-models-picker model :tab "backup")
  (defn chain [] (map |($ "model") (config/get-in ["failover" "chain"])))
  (defn click-first []
    (def rows (map lay/plain-frame-row (frame/compose-frame model)))
    (def y (find-index |(string/find "1. m" $) rows))
    (each kind [:click :release] (frame/update model (msg/mouse kind (+ 2 (string/find "1. m" (rows y))) (+ y 1) :button :left))))
  (click-first)
  (click-first)
  (check (deep= @["m1"] (chain)) (string/format "the second click takes m2 out: %j" (chain)))
  (click-first)
  (check (deep= @["m1"] (chain)) (string/format "the next click only picks m1: %j" (chain))))

(deftest "/MODEL refused names /model in lower case, the line back as typed"
  (array/clear calls)
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 40))
  (commands/execute-slash-command model "/MODEL acme nosuch")
  (check (= "No model named “nosuch” under acme: /model alone lists them" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text]))
  (check (= "/MODEL acme nosuch" (string/trim (editor/value (model :editor)))) "the line comes back as typed"))

(deftest "/models on a narrow window: Decider's heading too wide for the row is cut at a word"
  (each w [30 32 33 34]
    (def model (m/make-model :session-id "s-md30"))
    (frame/update model (msg/window-size w 10))
    (models/open-models-picker model :tab "decider")
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find "Judgments as…" $) rows) (string/format "%d columns:\n%s" w (string/join rows "\n")))
    (dialog/set-dialog model nil)))

(deftest "/models: Esc back from Connect a provider keeps the search typed and the Connect row"
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 80 24))
  (models/open-models-picker model)
  (each c ["c" "o" "n" "n"] (frame/update model (msg/key c :text c)))
  (def row (dialog/picker-highlighted-row (dialog/current model)))
  (check (= :connect (get row :value)) (string/format "the search finds Connect: %j" (get row :label)))
  (frame/update model (msg/key :enter))
  (check (= "Connect" (get (dialog/current model) :title)) "Connect opens")
  (frame/update model (msg/key :escape))
  (def d (dialog/current model))
  (check (and d (= "Models" (d :title)) (= "conn" (d :search))) (string/format "back on Models, the search kept: %j" (and d (d :search))))
  (check (= :connect (get (dialog/picker-highlighted-row d) :value)) "the Connect row still highlighted")
  (frame/update model (msg/key :escape)))

(deftest "/models Add a backup: the main model and a backup already in the chain are marked, and refused"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]})
  (def model (m/make-model :session-id "s-mbdup"))
  (frame/update model (msg/window-size 100 40))
  (put model :target @{"provider" "acme" "model" "m1"})
  (models/open-models-picker model :tab "backup")
  (def d (dialog/current model))
  (put d :selection (find-index |(= "Add a backup…" ($ :label)) (dialog/picker-visible-rows d)))
  (frame/update model (msg/key :enter))
  (def picker (dialog/current model))
  (check (= "Add a backup" (picker :title)))
  (defn badge-of [label] (get-in (find |(= label ($ :label)) (dialog/picker-visible-rows picker)) [:badge 0]))
  (check (= "main" (badge-of "m1")) "the main model says so")
  (check (= "backup 1" (badge-of "m2")) "the backup already in the chain says its place")
  (each [label said] [["m1" "m1 is the main model; a backup must be another model"] ["m2" "m2 is already backup 1"]]
    (put picker :selection (find-index |(= label ($ :label)) (dialog/picker-visible-rows picker)))
    (frame/update model (msg/key :enter))
    (check (deep= @["m2"] (map |($ "model") (config/get-in ["failover" "chain"])))
           (string/format "%s added nothing: %j" label (config/get-in ["failover" "chain"])))
    (check (= picker (dialog/current model)) (string label ": the list stays open"))
    (check (= said (get (model :composer-status) :text)) (string/format "%j" (get (model :composer-status) :text)))
    (def rows (map mouse/plain-frame-row (frame/compose-frame model)))
    (check (find |(string/find said $) rows) (string/format "the panel says it:\n%s" (string/join rows "\n"))))
  (dialog/set-dialog model nil)
  (cells/api "POST" "/api/gateway/failover" {"chain" []}))

(deftest "/models Backup: a chain row names the model as the picker's rows do"
  (def labels (map |($ :label) (models/backup-rows @{"chain" @[@{"provider" "p" "model" "p-5"}] "triggers" @[]}
                                                   @[@{:label "P Five" :value ["p" "p-5"]}])))
  (check (index-of "1. P Five" labels) (string/format "%j" labels)))

(deftest "/models Backup: switching a trigger or taking a backup out from a search keeps the search typed"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"} {"provider" "acme" "model" "m1"}]
                                             "on" ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]})
  (def model (m/make-model :session-id "s-mbsearch"))
  (frame/update model (msg/window-size 80 24))
  (models/open-models-picker model :tab "backup")
  (each c ["s" "l" "o" "w"] (frame/update model (msg/key c :text c)))
  (check (= "slow_start" (get (get (dialog/picker-highlighted-row (dialog/current model)) :value) 2)) "the search finds slow start")
  (frame/update model (msg/key :enter))
  (check (not (index-of "slow_start" (config/get-in ["failover" "on"]))) "Enter switched it off")
  (def d (dialog/current model))
  (check (= "slow" (d :search)) (string/format "the search kept after a switch: %j" (d :search)))
  (check (not (find |(= "✓ rate limit" $) (visible model))) (string/format "still narrowed: %j" (visible model)))
  (check (= "slow_start" (get (get (dialog/picker-highlighted-row d) :value) 2)) "the switched row still highlighted")
  (dialog/set-dialog model nil)
  (models/open-models-picker model :tab "backup")
  (each c ["m" "2"] (frame/update model (msg/key c :text c)))
  (check (= :remove (get (get (dialog/picker-highlighted-row (dialog/current model)) :value) 1)) "the search finds the backup")
  (frame/update model (msg/key :enter))
  (check (deep= @["m1"] (map |($ "model") (config/get-in ["failover" "chain"]))) "Enter took m2 out")
  (check (= "m2" ((dialog/current model) :search)) (string/format "the search kept after a removal: %j" ((dialog/current model) :search)))
  (dialog/set-dialog model nil)
  (cells/api "POST" "/api/gateway/failover" {"chain" [] "on" ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]}))

(deftest "/models Main: a backup says its place, and made the main model it leaves the backups"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]})
  (def was models/api-call)
  (set models/api-call (fn [model method path body then]
                         (cond (string/has-suffix? "/model" path) (then model @{})
                               (string/has-prefix? "/api/gateway/target" path)
                               (then model @{"provider" "acme" "model" "m2" "efforts" @["low" "high"]})
                               (was model method path body then))))
  (def model (m/make-model :session-id "s-mbmain"))
  (frame/update model (msg/window-size 100 40))
  (put model :target @{"provider" "acme" "model" "m1"})
  (models/open-models-picker model)
  (defn badge-of [label] (get-in (find |(= label ($ :label)) (dialog/picker-visible-rows (dialog/current model))) [:badge 0]))
  (check (= "backup 1" (badge-of "m2")) (string/format "Main marks the backup: %j" (badge-of "m2")))
  (check (= "main" (badge-of "m1")) "and the main model")
  (highlight model "m2")
  (press model :enter)
  (check (deep= @[] (config/get-in ["failover" "chain"])) (string/format "m2 left the chain: %j" (config/get-in ["failover" "chain"])))
  (press model :escape)
  (check (= "Model: acme/m2 (taken out of the backups: a backup must be another model)" (get-in model [:composer-status :text] ""))
         (get-in model [:composer-status :text] ""))
  (set models/api-call was)
  (cells/api "POST" "/api/gateway/failover" {"chain" []}))

(deftest "/models: Backup's status goes with its tab, not over the Add a backup picker's hints"
  (def model (m/make-model :session-id "s-mb-status"))
  (frame/update model (msg/window-size 100 40))
  (models/open-models-picker model)
  (dialog/picker-tab-pick model 3)
  (highlight model "✓ outage")
  (press model :enter)
  (def said (get (composer/active-status model) :text ""))
  (check (string/has-prefix? "backups:" said) (string/format "the toggle says what the chain holds: %j" said))
  (highlight model "Add a backup…")
  (press model :enter)
  (check (= "Add a backup" ((dialog/current model) :title)))
  (check (nil? (composer/active-status model)) (string/format "the picker's own hints, not %j" (composer/active-status model)))
  (press model :escape)
  (dialog/set-dialog model nil)
  (cells/api "POST" "/api/gateway/failover" {"on" ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]}))

(deftest "/models naming the model already on says it is already on, as /details does"
  (def real models/api-call)
  (set models/api-call (fn [model method path body then]
                         (cond (= path "/api/gateway/models")
                               (then model @{"models" @[@{"provider" "acme" "model" "m1" "name" "M1"}
                                                         @{"provider" "acme" "model" "m2" "name" "M2"}]})
                               (= method "GET") (then model @{})
                               (then model @{}))))
  (defer (set models/api-call real)
    (def model (m/make-model :session-id "s-already"))
    (frame/update model (msg/window-size 100 40))
    (put model :target @{"provider" "acme" "model" "m1"})
    (commands/execute-slash-command model "/models acme m1")
    (check (= "Already on acme/m1" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text] ""))
    (put model :target @{"provider" "acme" "model" "m1"})
    (commands/execute-slash-command model "/models acme m2")
    (check (= "Model: acme/m2" (get-in model [:composer-status :text] "")) (get-in model [:composer-status :text] ""))))

(deftest "/model ACME nosuch names the provider in any case, as the listing spells it"
  (array/clear calls)
  (def model (m/make-model :session-id "s-mb"))
  (frame/update model (msg/window-size 100 40))
  (each line ["/model ACME nosuch" "/model ACME/nosuch"]
    (commands/execute-slash-command model line)
    (check (= "No model named “nosuch” under acme: /model alone lists them" (get-in model [:composer-status :text] ""))
           (get-in model [:composer-status :text]))
    (editor/reset (model :editor)))
  (commands/execute-slash-command model "/model ACME m1")
  (check (find |(and (= "POST" ($ 0)) (= "m1" (get ($ 2) "model"))) calls) (string/format "%j" calls)))

(deftest "/models: the auxiliary model and decider in use offer no Enter; Enter there says so and keeps the list"
  (def model (m/make-model :session-id "s-mu"))
  (frame/update model (msg/window-size 80 24))
  (defn keys-row [] (string/join (frame/compose-frame model) "\n"))
  (models/open-models-picker model :tab "aux")
  (def d (dialog/current model))
  (highlight model "Same as main")
  (check (not (string/find "select" (keys-row))) "no Enter on Same as main in use")
  (press model :enter)
  (check (= d (dialog/current model)) "the list stays")
  (check (= "Already in use" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (check (nil? (config/get-in ["general" "auxiliary_model"])) "nothing changed")
  (highlight model "m2")
  (press model :down) (press model :up)
  (check (string/find "enter  select" (keys-row)) "a model row offers Enter")
  (press model :escape)
  (models/open-models-picker model :tab "decider")
  (def dd (dialog/current model))
  (highlight model "None")
  (check (not (string/find "select" (keys-row))) "no Enter on None in use")
  (press model :enter)
  (check (= dd (dialog/current model)) "the Decider list stays")
  (check (= "Already in use" ((composer/active-status model) :text)) ((composer/active-status model) :text))
  (press model :escape))

(deftest "/models Backup: the key row says what Enter does on each row"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}] "on" ["outage"]})
  (def model (m/make-model :session-id "s-mk"))
  (frame/update model (msg/window-size 100 30))
  (defn keys-row [] (string/join (frame/compose-frame model) "\n"))
  (models/open-models-picker model :tab "backup")
  (each [row says] [["✓ outage" "enter  turn off"] ["  refusal" "enter  turn on"] ["1. m2" "enter  take out"]
                    ["Add a backup…" "enter  add"] ["Test backups" "enter  test"]]
    (highlight model row)
    (press model :down) (press model :up)
    (def shown (keys-row))
    (check (and (string/find says shown) (not (string/find "enter  select" shown))) (string row ": " says "\n" shown)))
  (press model :escape)
  (cells/api "POST" "/api/gateway/failover" {"chain" [] "on" ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]}))

(deftest "the reasoning effort ladder offers no Enter on the rung set already; Enter there says so and keeps the ladder"
  (def was models/api-call)
  (var set? false)
  (def picked @[])
  (set models/api-call (fn [model method path body then]
                         (cond (string/has-prefix? "/api/gateway/target" path)
                               (then model @{"provider" "acme" "model" "m2" "effort" (if set? "high" "medium") "effort_set" set?
                                             "efforts" @["low" "medium" "high"]})
                               (then model @{}))))
  (defer (set models/api-call was)
    (def model (m/make-model :session-id "s-ecur"))
    (frame/update model (msg/window-size 80 24))
    (defn keys-row [] (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n"))
    (each [now rung] [[false "Default"] [true "high"]]
      (set set? now)
      (models/open-effort-view model (fn [model effort] (array/push picked effort)))
      (def d (dialog/current model))
      (check (= rung ((dialog/picker-highlighted-row d) :label)) (string "opened on " rung))
      (check (not (string/find "choose" (keys-row))) (string "no Enter on " rung " current:\n" (keys-row)))
      (press model :enter)
      (check (empty? picked) (string/format "nothing chosen: %q" picked))
      (check (= d (dialog/current model)) "the ladder stays")
      (check (string/has-prefix? "Reasoning effort is already " ((composer/active-status model) :text)) ((composer/active-status model) :text))
      (highlight model "low")
      (press model :down) (press model :up)
      (check (peg/find '(* "enter" :s+ "choose") (keys-row)) "another rung offers Enter")
      (press model :escape))))

(deftest "/models Add a backup: the main model and a backup already in the chain offer no Enter"
  (cells/api "POST" "/api/gateway/failover" {"chain" [{"provider" "acme" "model" "m2"}]})
  (def model (m/make-model :session-id "s-mbkeys"))
  (frame/update model (msg/window-size 100 40))
  (put model :target @{"provider" "acme" "model" "m1"})
  (defn keys-row [] (string/join (map lay/plain-frame-row (frame/compose-frame model)) "\n"))
  (models/open-models-picker model :tab "backup")
  (highlight model "Add a backup…")
  (press model :enter)
  (check (= "Add a backup" ((dialog/current model) :title)))
  (each name ["m1" "m2"]
    (highlight model name)
    (check (not (string/find "enter  add" (keys-row))) (string name ": no Enter\n" (keys-row)))
    (check (string/find "esc  back" (keys-row)) (string name ": Esc stays\n" (keys-row))))
  (dialog/set-dialog model nil)
  (cells/api "POST" "/api/gateway/failover" {"chain" []}))

(deftest "the reasoning effort ladder's Default row names the rung it comes to, as /settings does"
  (def was models/api-call)
  (set models/api-call (fn [model method path body then]
                         (if (string/has-prefix? "/api/gateway/target" path)
                           (then model @{"provider" "acme" "model" "m2" "effort" "medium" "effort_set" false
                                         "efforts" @["low" "medium" "high"]})
                           (then model @{}))))
  (defer (set models/api-call was)
    (def model (m/make-model :session-id "s-edef"))
    (frame/update model (msg/window-size 80 24))
    (models/open-effort-view model (fn [model effort] nil))
    (def row (find |(= :default ($ :value)) ((dialog/current model) :rows)))
    (check (= "the model's own: medium" (row :detail)) (row :detail))
    (press model :escape)))


(deftest "/models: a status said in the panel goes when a click shows another tab"
  (def model (m/make-model :session-id "s-mtabclick"))
  (frame/update model (msg/window-size 80 24))
  (defn rows [] (map lay/plain-frame-row (frame/compose-frame model)))
  (models/open-models-picker model :tab "aux")
  (highlight model "Same as main")
  (press model :enter)
  (check (find |(string/find "Already in use" $) (rows)) (string/join (rows) "\n"))
  (def y (find-index |(and (string/find "Main" $) (string/find "Auxiliary" $)) (rows)))
  (def x (inc (text/display-width (string/slice ((rows) y) 0 (string/find "Main" ((rows) y))))))
  (each kind [:click :release] (frame/update model (msg/mouse kind x (inc y) :button :left)))
  (check (= 0 ((dialog/current model) :tab)) "on Main")
  (check (not (find |(string/find "Already in use" $) (rows))) (string "the keys are back:\n" (string/join (rows) "\n")))
  (press model :escape))

(deftest "/models Backup: a key ends a click's run of switches on the trigger row it ran"
  (cells/api "POST" "/api/gateway/failover" {"chain" [] "on" ["rate_limit" "outage" "slow_start" "broken_answer" "refusal"]})
  (def model (m/make-model :session-id "s-mclickrun"))
  (frame/update model (msg/window-size 100 30))
  (put model :click-ran ["Models" 3 :x])
  (press model :down)
  (check (nil? (model :click-ran)) "a key forgets the row a click ran")
  (dialog/set-dialog model nil))

(finish)
