# test-side.janet -- the models side work runs on: (complete SYSTEM USER) on
# the auxiliary model, its spend a side_call.usage fact, its fallback to the
# session's own target; the decider's pin and (decider-ask STATE QUESTIONS)
# against a stand-in decider.
#
# SPDX-License-Identifier: MIT
#
# Claims follow upstream's engine/provider.lisp (complete, auxiliary-model,
# decider-ask).

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/config)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/side)
(import /nodecode/provider)
(import /test/mock)
(import /test/http-mock)

(def home (scratch-home "side"))
(def main (mock/start))
(def aux (mock/start))
(mock-config home (main :url) "anthropic"
             {"providers" {"mock" {"sdk" "anthropic" "base_url" (main :url) "api_key" "k"}
                           "auxp" {"sdk" "openai-completions" "base_url" (aux :url) "api_key" "k2"}}})
(config/invalidate)
(put organism/state :store (store/open (util/path-join home "history.jsonl")))
(def sid (turn/new-session :cwd home))

(deftest "complete runs on the session's own model when no auxiliary one is set"
  (array/push (main :script) {:text "a title"})
  (check (= "a title" (side/complete "Name it." "the ask" :session-id sid :purpose "title")))
  (def req (last (main :requests)))
  (check (empty? (or (get-in req [:json "tools"]) [])) "no tools")
  (check (string/find "Name it." (get-in req [:json "system" 0 "text"])) "the whole instruction")
  (def fact (last (store/events-of-type (organism/store) "side_call.usage")))
  (check (= sid (fact "session_id")))
  (check (= "title" (get-in fact ["payload" "purpose"])))
  (check (= "m1" (get-in fact ["payload" "model"]))))

(deftest "complete runs on general.auxiliary_model, and falls back once when it fails"
  (side/select-auxiliary-model "cheap" :provider "auxp" :effort "low" :effort-given true)
  (check (deep= ["auxp" "cheap" "low" true] (tuple ;(side/auxiliary-model sid))))
  (array/push (aux :script) {:text "from the side model"})
  (check (= "from the side model" (side/complete "s" "u" :session-id sid)))
  (check (= "cheap" (get-in (last (aux :requests)) [:json "model"])))
  (config/set-in! ["providers" "auxp" "request_max_retries"] 0)
  (array/push (aux :script) {:status 401})
  (array/push (main :script) {:text "from the session's own"})
  (check (= "from the session's own" (side/complete "s" "u" :session-id sid)))
  (array/push (aux :script) {:status 401})
  (check (string/find "401" (string/format "%j" (try (side/complete "s" "u" :session-id sid :fallback false) ([e] e)))))
  (side/select-auxiliary-model nil)
  (check (false? ((side/auxiliary-model sid) 3))))

(deftest "a side call's context rejection stands before the failover chain, the ceiling learned"
  (config/set-in! ["failover" "chain"] [{"provider" "auxp" "model" "backup"}])
  (array/push (main :script) {:status 400 :body `{"type":"error","error":{"type":"invalid_request_error","message":"prompt is too long: 250000 tokens > 200000 maximum"}}`})
  (def before (length (aux :requests)))
  (def err (try (side/complete "s" (string/repeat "u" 4000) :session-id sid :fallback false) ([e] e)))
  (check (string/find "too long" (string/format "%j" err)) "the rejection stands")
  (check (= before (length (aux :requests))) "the chain was never climbed")
  (def obs (store/state-get (organism/store) provider/observations-key "mock/m1"))
  (check (and obs (number? (obs "ceiling"))) "the window's ceiling learned")
  (store/state-put (organism/store) provider/observations-key "mock/m1" nil)
  (config/set-in! ["failover" "chain"] nil))

(deftest "the decider: its pin, its address, and an ask"
  (def stub (http-mock/start (fn [req] [200 {"answers" {"effort" {"choice" "low" "p" 0.8}}}])))
  (check (string/find "no decider is pinned" (try (side/decider-ask "x" {}) ([e] e))))
  (side/select-decider-model "djev")
  (check (= "dgemma" ((side/decider-model) :model)))
  (check (= "http://127.0.0.1:8011" ((side/decider-model) :base)) "its own address by default")
  (config/set-in! ["providers" "djev"] {"base_url" (stub :url)})
  (def answers (side/decider-ask "the state" {"effort" {"type" "choice"}}))
  (check (= "low" (get-in answers ["effort" "choice"])))
  (def req (last (stub :requests)))
  (check (= "/v1/systemone" (req :path)))
  (check (= "dgemma" (get-in req [:json "model"])))
  (check (= "the state" (get-in req [:json "state"])))
  (check (string/find "is no decider" (try (side/select-decider-model "zz") ([e] e))))
  (side/select-decider-model nil)
  (check (nil? (side/decider-model))))

(deftest "effort auto: the decider picks the turn's rung, else the default binds"
  (var choice "high")
  (def stub (http-mock/start (fn [req] [200 {"answers" {"effort" {"choice" choice "p" 0.9}}}])))
  (check (string/find "none is pinned" (side/effort-refusal "auto")) "auto refused with no decider")
  (check (nil? (side/effort-refusal "low")))
  (check (string/find "not a reasoning effort" (side/effort-refusal "loud")))
  (check (not (index-of "auto" (side/effort-choices))))
  (side/select-decider-model "djev")
  (config/set-in! ["providers" "djev"] {"base_url" (stub :url)})
  (check (nil? (side/effort-refusal "auto")) "auto taken while a decider is pinned")
  (check (side/effort-refusal "auto" :no-auto true) "the auxiliary pick takes no auto")
  (check (= "auto" (last (side/effort-choices))))
  (check (deep= ["high" true] (tuple ;(side/route-turn-effort "fix the race in the scheduler" "medium"))))
  (def req (last (stub :requests)))
  (check (= "choice" (get-in req [:json "questions" "effort" "type"])))
  (check (nil? (get-in req [:json "questions" "effort" "criteria" "off"])) "never off")
  (check (deep= ["medium" false] (tuple ;(side/route-turn-effort "  " "medium"))) "a blank ask asks no one")
  (set choice "loudest")
  (check (deep= [nil false] (tuple ;(side/route-turn-effort "hi" "auto"))) "the model's own when the default is auto")
  (check (string/find "fell back to the model's own" ((get-in organism/state [:notices "effort-auto"]) :text)))
  # A turn whose session picked auto runs at the rung the decider answers.
  (set choice "low")
  (def s2 (turn/new-session :cwd home :target {"effort" "auto"}))
  (array/push (main :script) {:text "done"})
  (def r (turn/submit s2 (turn/content-of "rename a variable")))
  (turn/await-turn s2 (r :turn_id) 20)
  (def started (find |(= "turn.started" ($ "type")) (store/session-events (organism/store) s2)))
  (check (= "low" (get-in started ["payload" "effort"])) "the routed rung rides turn.started")
  (check (nil? (get-in organism/state [:notices "effort-auto"])) "an answer clears the notice")
  (side/select-decider-model nil))

(deftest "who else reads a prompt: each configured model it can reach, and none that is never asked"
  (defn others [&opt m] (map (fn [[role t]] [role (t "provider") (t "model")])
                             (side/other-readers {"provider" "mock" "model" (or m "m1")})))
  (check (empty? (others)) "the main model alone")
  (config/set-in! ["general" "auxiliary_model"] @{"provider" "auxp" "model" "cheap"})
  (config/set-in! ["experience"] @{"provider" "auxp" "model" "notes"})
  (config/set-in! ["failover"] @{"chain" [{"provider" "mock" "model" "m1"} {"provider" "auxp" "model" "spare"}
                                           {"provider" "nowhere" "model" "x"} {"provider" "auxp"}]})
  (config/set-in! ["general" "decider_model"] @{"provider" "djev" "model" "dgemma"})
  (check (deep= @[[:auxiliary "auxp" "cheap"] [:reflection "auxp" "notes"] [:backup "auxp" "spare"] [:decider "djev" "dgemma"]]
                (others))
         (string/format "%j" (others)))
  (check (= (aux :url) (get-in (side/other-readers {"provider" "mock" "model" "m1"}) [0 1 "spec" "base_url"])) "each with its address")
  (check (deep= [:backup "mock" "m1"] ((others "m2") 2)) "a session on another model may fall back to this one")
  (config/set-in! ["failover" "on"] [])
  (config/set-in! ["experience" "reflect"] "off")
  (check (deep= @[:auxiliary :decider] (map first (others))) "every trigger off, no backup is asked; no reflection, no notes")
  (each path [["general" "auxiliary_model"] ["general" "decider_model"] ["failover"] ["experience"]] (config/set-in! path nil)))

(deftest "a pick of who does the side work, or decides, has every shell read its target again"
  (def heard @[])
  (def unhear (organism/on-live (fn [p & _] (array/push heard (p "type")))))
  (side/select-auxiliary-model "cheap" :provider "auxp")
  (side/select-auxiliary-model nil)
  (side/select-decider-model "djev")
  (side/select-decider-model nil)
  (unhear)
  (check (= 4 (length (filter |(= "model_changed" $) heard))) (string/format "%j" heard)))

(finish)
