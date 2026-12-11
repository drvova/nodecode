# test-turn.janet -- providers and turns against the mock provider: every
# wire dialect, streaming deltas, the retry ladder, backup fallback, parallel
# tools, cancellation, steering and the queue.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/tasks)
(import /test/mock)

(def home (scratch-home "turn"))
(def m (mock/start))
(def m2 (mock/start))

(defn use-dialect [dialect &opt extra]
  (mock-config home (m :url) dialect
               (merge {"providers" {"mock" {"sdk" dialect "base_url" (m :url) "api_key" "k"}
                                    "mock2" {"sdk" "anthropic" "base_url" (m2 :url) "api_key" "k2"}}}
                      (or extra {})))
  (config/invalidate))

(put organism/state :store (store/open (util/path-join home "history.jsonl")))

(defn events-of [sid type]
  (filter |(= type ($ "type")) (store/session-events (organism/store) sid)))

(defn run-prompt [text &opt seconds]
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of text)))
  (def end (turn/await-turn sid (r :turn_id) (or seconds 20)))
  [sid (r :turn_id) end])

(each dialect ["anthropic" "openai-completions" "openai-responses" "google"]
  (deftest (string "dialect " dialect ": tool round trip")
    (use-dialect dialect)
    (array/clear (m :requests))
    (array/push (m :script) {:text "let me compute" :tools [{:name "eval" :input {"form" "(* 6 7)"}}]})
    (array/push (m :script) {:fn (fn [req] {:text (string "done via " (req :dialect))})})
    (def [sid tid end] (run-prompt "compute"))
    (check (= "turn.completed" (end "type")) (string dialect " completes"))
    (check (= (string "done via " dialect) (turn/final-text sid tid)))
    (def tr (events-of sid "turn.tool_result"))
    (check (= "42" (get-in (first tr) ["payload" "result"])) "the tool ran")
    (check (= 2 (length (m :requests))))
    (check (string/find "42" ((last (m :requests)) :body)) "the result went back to the model")
    (def usage (events-of sid "turn.usage"))
    (check (= 100 (get-in (first usage) ["payload" "input-tokens"])) "usage is read")))

(deftest "streaming deltas arrive before the message completes"
  (use-dialect "anthropic")
  (def deltas @[])
  (def unlisten (organism/on-live (fn [p sid] (when (= "item_delta" (p "type")) (array/push deltas (util/now-ms))))))
  (array/push (m :script) {:text "a fairly long answer, streamed in pieces" :chunk-delay 0.02})
  (def [sid tid end] (run-prompt "stream"))
  (unlisten)
  (check (= "turn.completed" (end "type")))
  (check (> (length deltas) 3) "several deltas")
  (check (= "a fairly long answer, streamed in pieces" (turn/final-text sid tid))))

(deftest "retryable status climbs the ladder"
  (use-dialect "anthropic")
  (array/push (m :script) {:status 529 :retry-after 0})
  (array/push (m :script) {:status 503 :retry-after 0})
  (array/push (m :script) {:text "after retries"})
  (def [sid tid end] (run-prompt "retry"))
  (check (= "turn.completed" (end "type")))
  (check (= 2 (length (events-of sid "turn.provider_retry"))) "two retries are logged")
  (check (= "after retries" (turn/final-text sid tid))))

(deftest "a refusing provider falls back to the backup model"
  (use-dialect "anthropic" {"failover" {"chain" [{"provider" "mock2" "model" "m2"}]}})
  (array/clear (m2 :requests))
  (array/push (m :script) {:status 400 :body `{"error":{"message":"bad request"}}`})
  (array/push (m2 :script) {:text "from the backup"})
  (def [sid tid end] (run-prompt "fallback"))
  (check (= "turn.completed" (end "type")))
  (def fb (events-of sid "turn.provider_fallback"))
  (check (= 1 (length fb)))
  (check (= "mock2" (get-in (first fb) ["payload" "provider"])))
  (check (= "k2" (get-in (first (m2 :requests)) [:headers "x-api-key"])) "the backup's own key")
  (check (= "from the backup" (turn/final-text sid tid))))

(deftest "a non-retryable error fails the turn with the provider's message"
  (use-dialect "anthropic")
  (array/push (m :script) {:status 401 :body `{"error":{"message":"invalid x-api-key"}}`})
  (def [sid tid end] (run-prompt "unauthorized"))
  (check (= "turn.failed" (end "type")))
  (check (string/find "invalid x-api-key" (get-in end ["payload" "error"]))))

(deftest "tool calls of one round run in parallel"
  (use-dialect "anthropic")
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 0.6)\n1"}}
                                   {:name "eval" :input {"form" "(ev/sleep 0.6)\n2"}}
                                   {:name "eval" :input {"form" "(ev/sleep 0.6)\n3"}}]})
  (array/push (m :script) {:text "ok"})
  (def t0 (os/clock :monotonic))
  (def [sid tid end] (run-prompt "parallel"))
  (def took (- (os/clock :monotonic) t0))
  (check (= "turn.completed" (end "type")))
  (check (= 3 (length (events-of sid "turn.tool_result"))))
  (check (< took 1.5) (string "three 0.6 s tools took " took " s")))

(deftest "a registered tool is offered and runs"
  (use-dialect "anthropic")
  (turn/register-tool "shout" "Upper-case text." {"type" "object" "properties" {"text" {"type" "string"}}}
                      (fn [input ctx] (string/ascii-upper (input "text"))))
  (array/clear (m :requests))
  (array/push (m :script) {:tools [{:name "shout" :input {"text" "hey"}}]})
  (array/push (m :script) {:text "ok"})
  (def [sid tid end] (run-prompt "shout"))
  (turn/unregister-tool "shout")
  (check (string/find `"shout"` ((first (m :requests)) :body)) "offered in the request")
  (check (= "HEY" (get-in (first (events-of sid "turn.tool_result")) ["payload" "result"]))))

(deftest "cancel ends a streaming turn"
  (use-dialect "anthropic")
  (array/push (m :script) {:text "slow" :hang 30})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "hang")))
  (wait-until |(turn/running-turn sid))
  (ev/sleep 0.3)
  (def t0 (os/clock :monotonic))
  (check (= "accepted" ((turn/cancel sid (r :turn_id)) :status)))
  (def end (turn/await-turn sid (r :turn_id) 5))
  (check (= "turn.cancelled" (end "type")))
  (check (< (- (os/clock :monotonic) t0) 2) "promptly")
  (check (nil? (turn/running-turn sid))))

(deftest "a turn cancelled before it starts ends cancelled, not running"
  (use-dialect "anthropic")
  (array/push (m :script) {:text "never"})
  (array/push (m :script) {:text "after"})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "go")))
  # The same tick: the turn's fiber is spawned but has not run yet.
  (check (= "accepted" ((turn/cancel sid (r :turn_id)) :status)))
  (def end (turn/await-turn sid (r :turn_id) 5))
  (check (= "turn.cancelled" (get end "type")) "the turn ends cancelled")
  (check (nil? (turn/running-turn sid)) "and is no longer reported as running")
  (check (not (find |(= (string "turn " (r :turn_id)) ($ :name)) (tasks/running))) "its task ended")
  (check (empty? (events-of sid "turn.failed")) "it did not fail")
  (array/remove (m :script) 0)
  (def r2 (turn/submit sid (turn/content-of "again")))
  (check (= "accepted" (r2 :status)) "the session takes the next turn at once")
  (check (= "turn.completed" ((turn/await-turn sid (r2 :turn_id) 10) "type")))
  (array/clear (m :script)))

(deftest "cancel interrupts a running eval"
  (use-dialect "anthropic")
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 30)" "yield_time_ms" 60000}}]})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "long eval")))
  (wait-until |(not (empty? (events-of sid "turn.tool_call_started"))))
  (turn/cancel sid (r :turn_id))
  (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type"))))

(deftest "a steer joins the running turn at the next round"
  (use-dialect "anthropic")
  (array/clear (m :requests))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 0.5)\n1"}}]})
  (array/push (m :script) {:text "steered"})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "first")))
  (wait-until |(not (empty? (events-of sid "turn.tool_call_started"))))
  (check (= "accepted" ((turn/steer sid (r :turn_id) (turn/content-of "ALSO-THIS")) :status)))
  (check (= "rejected" ((turn/steer sid "t-nope" (turn/content-of "x")) :status)) "a stale turn id is refused")
  (check (= "turn.completed" ((turn/await-turn sid (r :turn_id) 10) "type")))
  (check (string/find "ALSO-THIS" ((last (m :requests)) :body)) "the model saw the steer"))

(deftest "prompts queue behind the running turn"
  (use-dialect "anthropic")
  (array/push (m :script) {:text "one" :chunk-delay 0.05})
  (array/push (m :script) {:text "two"})
  (array/push (m :script) {:text "three"})
  (def sid (turn/new-session :cwd home))
  (def a (turn/submit sid (turn/content-of "a")))
  (def b (turn/submit sid (turn/content-of "b")))
  (def c (turn/submit sid (turn/content-of "c")))
  (check (= "accepted" (a :status)))
  (check (= "queued" (b :status)))
  (check (= "accepted" ((turn/withdraw sid (c :turn_id)) :status)) "a queued prompt can be withdrawn")
  (check (= "turn.completed" ((turn/await-turn sid (b :turn_id) 10) "type")))
  (check (= "two" (turn/final-text sid (b :turn_id))))
  (check (= 1 (length (m :script))) "the withdrawn prompt never ran")
  (array/clear (m :script)))

(deftest "the context carries earlier turns"
  (use-dialect "anthropic")
  (array/clear (m :requests))
  (array/push (m :script) {:text "first answer"})
  (array/push (m :script) {:text "second answer"})
  (def sid (turn/new-session :cwd home))
  (turn/await-turn sid ((turn/submit sid (turn/content-of "Q-ONE")) :turn_id) 10)
  (turn/await-turn sid ((turn/submit sid (turn/content-of "Q-TWO")) :turn_id) 10)
  (def body ((last (m :requests)) :body))
  (check (and (string/find "Q-ONE" body) (string/find "first answer" body) (string/find "Q-TWO" body))))

(deftest "an unconfigured model fails the turn with guidance"
  (write-config home {"general" {"default_model" {"provider" "nope" "model" "x"}}})
  (config/invalidate)
  (def [sid tid end] (run-prompt "hello"))
  (check (= "turn.failed" (end "type")))
  (check (string/find "config" (get-in end ["payload" "error"]))))

((m :close))
((m2 :close))
(finish)
