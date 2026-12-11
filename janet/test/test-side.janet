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

(finish)
