# test-cache-warming.janet -- prompt-cache warming against the mock
# provider: what request a refresh repeats, when a round arms a warmer,
# what a warmer that comes due does in each case, and what it records.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/cache-warming :as cw)
(import /test/mock)

(def home (scratch-home "cache-warming"))
(def catalog-file (util/path-join home "models.dev.json"))
(os/setenv "NODECODE_MODELS_CATALOG" catalog-file)
(spit catalog-file (json/encode {"mock" {"models" {"m1" {"cost" {"input" 3 "output" 15 "cache_read" 0.3 "cache_write" 3.75}}}}}))

(def m (mock/start))
(put organism/state :store (store/open (util/path-join home "history.jsonl")))

(defn use-mock [&opt dialect extra]
  (mock-config home (m :url) (or dialect "anthropic")
               (merge {"providers" {"mock" {"sdk" (or dialect "anthropic") "base_url" (m :url) "api_key" "k"}}}
                      (or extra {})))
  (config/invalidate))

(defn events-of [sid type]
  (filter |(= type ($ "type")) (store/session-events (organism/store) sid)))

(defn run-prompt [text &opt sid]
  (def sid (or sid (turn/new-session :cwd home)))
  (def r (turn/submit sid (turn/content-of text)))
  [sid (r :turn_id) (turn/await-turn sid (r :turn_id) 20)])

(defn outcome [k] (get cw/tally k 0))

(deftest "a refresh repeats the request with max_tokens 1"
  (def body `{"max_tokens":16000,"messages":[{"content":[{"cache_control":{"type":"ephemeral"},"text":"hi"}],"role":"user"}],"model":"m1","system":[{"cache_control":{"ttl":"1h","type":"ephemeral"},"text":"s"}]}`)
  (check (= (string/replace `"max_tokens":16000` `"max_tokens":1` body) (cw/warming-request body)))
  (check (deep= @[300 3600] (cw/cache-control-ttls body)) "a 1h marker lives an hour")
  (check (nil? (cw/warming-request `{"max_tokens":10,"model":"m"}`)) "no breakpoint, nothing to keep warm")
  (check (nil? (cw/warming-request `{"messages":[{"cache_control":{}}],"model":"m"}`)) "no max_tokens")
  (check (nil? (cw/warming-request `{"max_tokens":10,"messages":[{"cache_control":{}}],"thinking":{"budget_tokens":1024,"type":"enabled"}}`))
         "thinking on a budget cannot be repeated with one token")
  (check (deep= [36 37] (tuple ;(cw/top-level-value-span `{"a":{"max_tokens":3},"max_tokens": 5}` "max_tokens")))
         "a nested key is not the request's own"))

(deftest "the refresh comes at nine tenths of the lifetime"
  (check (= 270 (cw/delay-for 300)))
  (check (= 3240 (cw/delay-for 3600)))
  (check (= 170 (cw/delay-for 300 100)) "the lifetime runs from when the request went out")
  (check (nil? (cw/delay-for 300 290)) "too little left"))

(deftest "a refresh is sent only when it pays"
  (def price [3 15 0.3 3.75 @[]])
  (check (> (cw/saving price 1000000 :idle) 0.2))
  (check (< (cw/saving price 1000 :idle) 0.05))
  (check (> (cw/saving price 100000 :streaming) (cw/saving price 100000 :idle)))
  (check (nil? (cw/saving nil 1000000 :idle)) "no price, no saving"))

(deftest "a round with breakpoints arms its session's warmer"
  (use-mock)
  (array/clear (m :requests))
  (array/push (m :script) {:text "answer" :input-tokens 1000000})
  (def armed (outcome :armed))
  (def [sid tid end] (run-prompt "arm"))
  (check (= "turn.completed" (end "type")))
  (def w (cw/warmers sid))
  (check w "armed")
  (check (= (inc armed) (outcome :armed)))
  (check (= 300 (w :ttl)))
  (check (<= 260 (w :delay) 270) "due at nine tenths of five minutes")
  (check (= 1000000 (w :prompt-tokens)))
  (check (= :idle (cw/phase w)) "the turn settled")
  # The warmer comes due: the round's request again, max_tokens 1.
  (array/push (m :script) {:text "x" :input-tokens 1000000 :output-tokens 1})
  (cw/fire-now w)
  (check (= 2 (length (m :requests))))
  (def [round refresh] (m :requests))
  (check (= 1 (get-in refresh [:json "max_tokens"])))
  (check (= (refresh :body) (string/replace `"max_tokens":32000` `"max_tokens":1` (round :body))) "byte for byte")
  (check (= "k" (get-in refresh [:headers "x-api-key"])))
  (check (= 1 (w :refreshes)))
  (check (= 1 (outcome :refreshed)))
  (check (= w (cw/warmers sid)) "rescheduled")
  (def side (events-of sid "side_call.usage"))
  (check (= 1 (length side)))
  (def p (get-in side [0 "payload"]))
  (check (= "cache_warming" (p "purpose")))
  (check (= "m1" (p "model")))
  (check (= true (p "cost_known")))
  (check (= 1000000 (p "input-tokens")))
  # The next round replaces the warmer, and the old timer stands down.
  (array/push (m :script) {:text "again" :input-tokens 1000000})
  (run-prompt "again" sid)
  (def w2 (cw/warmers sid))
  (check (and w2 (not= w w2)) "a session holds one warmer")
  (ev/sleep 0)
  (check (= :dead (fiber/status (w :timer))) "the replaced timer was stopped"))

(deftest "a dialect without breakpoints leaves the session unarmed"
  (use-mock "openai-completions")
  (array/push (m :script) {:text "answer" :input-tokens 1000000})
  (def before (outcome :unarmed-unrepeatable))
  (def [sid] (run-prompt "no cache"))
  (check (nil? (cw/warmers sid)))
  (check (= (inc before) (outcome :unarmed-unrepeatable))))

(def request {:url (string (m :url) "/messages") :headers {"content-type" "application/json" "x-api-key" "k"}
              :body `{"max_tokens":100,"messages":[{"content":[{"cache_control":{"type":"ephemeral"},"text":"hi"}],"role":"user"}],"model":"m1","stream":true}`})

(defn arm [sid &named open selection tokens model]
  (cw/arm-cache-warming :session-id sid :open? (fn [] open)
                        :selection (or selection (fn [] ["mock" (or model "m1")]))
                        :request request :dialect "anthropic" :usage {"input_tokens" (or tokens 1000000)}
                        :provider "mock" :model (or model "m1") :sent-at (util/monotonic)))

(deftest "a warmer that comes due stops when it no longer pays or applies"
  (use-mock)
  (def sid (turn/new-session :cwd home))
  (check (= :warm (first (cw/verdict (arm sid)))))
  (check (= :stop-unprofitable ((cw/verdict (arm sid :tokens 1000)) 3)) "a small prompt")
  (check (= :stop-unprofitable ((cw/verdict (arm sid :model "unpriced")) 3)) "no price in the catalog")
  (def pick @["mock" "m1"])
  (def moving (arm sid :selection (fn [] (tuple ;pick))))
  (check (= :warm (first (cw/verdict moving))))
  (put pick 1 "other")
  (check (= :stop-moved ((cw/verdict moving) 3)) "the session picked another model since")
  (check (= :warm (first (cw/verdict (arm sid :selection (fn [] ["mock" "other"]))))) "a round another name sent is still the session's")
  (check (= :stop-aged ((cw/verdict (arm sid) (+ (os/time) 1801)) 3)) "thirty minutes after a settled turn")
  (check (= :warm (first (cw/verdict (arm sid :open true) (+ (os/time) 1801)))) "an hour while the turn is open")
  (check (= :wait (first (cw/with-round-in-flight sid (fn [] (cw/verdict (arm sid)))))) "a round on the wire reads the prefix itself")
  (use-mock "anthropic" {"cache_warming" {"mode" "streaming"}})
  (check (= "streaming" (cw/mode)))
  (check (= :stop-settled ((cw/verdict (arm sid)) 3)))
  (check (= :warm (first (cw/verdict (arm sid :open true)))))
  (use-mock "anthropic" {"cache_warming" {"mode" "off"}})
  (check (= :stop-off ((cw/verdict (arm sid :open true)) 3)))
  (def w (arm sid :open true))
  (def stops (outcome :stop-off))
  (cw/fire-now w)
  (check (nil? (cw/warmers sid)) "a stopped warmer is disarmed")
  (check (= (inc stops) (outcome :stop-off)))
  (use-mock "anthropic" {"cache_warming" {"mode" "sometimes"}})
  (check (= "idle" (cw/mode)) "an unknown mode reads as the default"))

(deftest "a refresh that fails stands its warmer down"
  (use-mock)
  (def sid (turn/new-session :cwd home))
  (def w (arm sid))
  (array/push (m :script) {:status 500 :body `{"error":{"message":"down"}}`})
  (cw/fire-now w)
  (check (nil? (cw/warmers sid)))
  (check (= 1 (outcome :failed)))
  (def f cw/last-failure)
  (check (= sid (f :session-id)))
  (check (string/has-prefix? "provider-error 500:" (f :error))))

(finish)
