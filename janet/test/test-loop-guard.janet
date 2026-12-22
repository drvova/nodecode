# test-loop-guard.janet -- the reasoning/answer loop guard: each loop shape
# is caught, varied prose passes, the level follows the model's family and
# the operator's loop_guard, and a looping attempt against the mock provider
# is voided and retried, its facts carrying upstream's payload keys.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/context)
(import /nodecode/loop-guard :as lg)
(import /test/mock)

(def home (scratch-home "loop-guard"))
(def catalog-file (util/path-join home "models.dev.json"))
(os/setenv "NODECODE_MODELS_CATALOG" catalog-file)
(spit catalog-file (json/encode {"vendor" {"models" {"nodecode-cyber-v1" {"family" "deepseek-flash"}}}}))

(def m (mock/start))
(def m2 (mock/start))
(put organism/state :store (store/open (util/path-join home "history.jsonl")))

(defn use-mock [&opt model extra provider-extra]
  (mock-config home (m :url) "anthropic"
               (merge {"general" {"default_model" {"provider" "mock" "model" (or model "m1") "effort" "off"}}
                       "providers" {"mock" (merge {"sdk" "anthropic" "base_url" (m :url) "api_key" "k"}
                                                  (or provider-extra {}))
                                    "mock2" {"sdk" "anthropic" "base_url" (m2 :url) "api_key" "k2"}}}
                      (or extra {})))
  (config/invalidate))

(defn events-of [sid type]
  (filter |(= type ($ "type")) (store/session-events (organism/store) sid)))

(defn run-prompt [text]
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of text)))
  [sid (r :turn_id) (turn/await-turn sid (r :turn_id) 20)])

(defn feed
  "Push TEXT to detector D in PIECE-sized deltas, then flush: the first hit."
  [d text &opt piece]
  (def piece (or piece 7))
  (var hit nil)
  (var i 0)
  (while (and (nil? hit) (< i (length text)))
    (set hit (lg/detector-push d (string/slice text i (min (length text) (+ i piece)))))
    (+= i piece))
  (or hit (lg/detector-flush d)))

(def looping (string/repeat "abcdefghijklmn " 17))

# A deterministic shuffle, so the stall paragraphs differ in order only.
(def rng (math/rng 7))
(defn shuffled [xs]
  (def a (array ;xs))
  (loop [i :down-to [(dec (length a)) 1]]
    (def j (math/rng-int rng (inc i)))
    (def t (a i)) (put a i (a j)) (put a j t))
  a)

(def vocabulary ["checking" "whether" "the" "result" "looks" "right" "before" "moving" "on" "to"
                 "confirm" "nothing" "else" "remains" "and" "everything" "is" "consistent" "with" "plan"])

(deftest "an exact cycle is caught, digits and padding are not"
  (check (deep= [15 17] (tuple ;(lg/exact-suffix-cycle looping))))
  (check (nil? (lg/exact-suffix-cycle (string/repeat "0 " 200))) "digits and whitespace never loop")
  (check (nil? (lg/exact-suffix-cycle (string/repeat "ab" 80))) "under the short floor")
  (check (= "repeated one 15-character passage 17 times back to back" (feed (lg/make-detector false) looping)))
  (check (lg/exact-suffix-cycle (string/repeat "?!" 600)) "symbols alone loop past a kilobyte")
  (check (nil? (lg/exact-suffix-cycle (string/repeat "?!" 400))) "but not under one"))

(deftest "near-duplicate paragraphs are caught at the semantic level"
  (def base (string/join (array/concat (array ;vocabulary) (array ;vocabulary)) " "))
  (def drift ["alpha" "bravo" "charlie" "delta" "echo" "foxtrot" "golf" "hotel" "india" "juliet"])
  (def text (string/join (seq [w :in drift] (string base " " w)) "\n\n"))
  (check (= "wrote 8 near-identical paragraphs within its last 16" (feed (lg/make-detector true) text)))
  (check (nil? (feed (lg/make-detector false) text)) "the exact level does not judge paragraphs"))

(deftest "a stall that only reshuffles recent wording is caught"
  (def paragraphs (seq [_ :range [0 12]] (string/join (shuffled vocabulary) " ")))
  (check (= "wrote 8 paragraphs in a row that only reshuffle its recent wording"
            (feed (lg/make-detector true) (string/join paragraphs "\n\n"))))
  (def anchored (seq [[i p] :pairs paragraphs]
                  (string p " then " (string "check_" (string/from-bytes (+ 97 i)) "x"))))
  (check (nil? (feed (lg/make-detector true) (string/join anchored "\n\n")))
         "a paragraph naming a new identifier is progress"))

(deftest "a varied stream passes"
  (def paragraphs
    (seq [p :range [0 30]]
      (string/join (seq [w :range [0 25]] (string "w" (string/from-bytes (+ 97 (% p 26)) (+ 97 (% w 26))) "q" p "z" w)) " ")))
  (def text (string/join paragraphs "\n\n"))
  (check (nil? (feed (lg/make-detector true) text)))
  (def code (string/join (seq [i :range [0 40]] (string "    (put t :key" i " (compute value" i "))")) "\n"))
  (check (nil? (feed (lg/make-detector true) code)) "code lines are not judged as prose"))

(deftest "the guard reads reasoning until the answer starts"
  (def g (lg/make-guard false))
  (def [ok e] (protect (each i (range 0 (length looping) 5)
                         (lg/observe g {"kind" "thinking" "text" (string/slice looping i (min (length looping) (+ i 5)))}))
                       (lg/observe g {"kind" "text" "text" "Done."})))
  (check (not ok))
  (check (= "the model looped: its reasoning repeated one 15-character passage 17 times back to back" (e :provider-error)))
  (check (= :contract (e :scope)))
  (def g2 (lg/make-guard false))
  (lg/observe g2 {"kind" "tool_call" "index" 0 "name" "eval"})
  (lg/observe g2 {"kind" "text" "text" looping})
  (check (nil? (lg/observe g2 :finish)) "text after a tool call opens is arguments, not watched"))

(deftest "the level follows the family and loop_guard"
  (check (= :off (lg/loop-guard-level "claude-opus-5-5")))
  (check (= :semantic (lg/loop-guard-level "gemini-3-pro")))
  (check (= :semantic (lg/loop-guard-level "deepseek-v4")))
  (check (= :exact (lg/loop-guard-level "m1")))
  (check (= :semantic (lg/loop-guard-level "nodecode-cyber-v1" nil "vendor")) "the catalog's family")
  (check (= :exact (lg/loop-guard-level "gemini-3-pro" :exact)) "loop_guard outranks the family")
  (check (= :off (lg/configured-level {"loop_guard" false})))
  (check (= :off (lg/configured-level {"loop_guard" " None "})))
  (check (= :semantic (lg/configured-level {"loop_guard" "semantic"})))
  (check (nil? (lg/configured-level {})))
  (check (nil? (lg/attempt-guard {"model" "claude-x" "provider" "p" "spec" {}})) "claude is not guarded"))

(deftest "a looping attempt is voided and retried"
  (use-mock)
  (array/clear (m :requests))
  (array/push (m :script) {:text looping})
  (array/push (m :script) {:text "a fine answer"})
  (def [sid tid end] (run-prompt "loop"))
  (check (= "turn.completed" (end "type")))
  (check (= "a fine answer" (turn/final-text sid tid)))
  (check (= 2 (length (m :requests))) "re-run, not continued")
  (def voided (events-of sid "turn.attempt_voided"))
  (check (= 1 (length voided)))
  (def v (get-in voided [0 "payload"]))
  (check (= 1 (v "attempt")))
  (check (= looping (v "text")) "the loop is sealed whole")
  (check (= "" (v "reasoning")))
  (check (= "rerun" (v "disposition")))
  (def retries (events-of sid "turn.provider_retry"))
  (check (= 1 (length retries)))
  (def r (get-in retries [0 "payload"]))
  (check (= 1 (r "attempt")))
  (check (= "provider_contract" (r "scope")))
  (check (= 1 (r "stream-attempt")))
  (check (= 0 (r "request-retries-used")))
  (check (and (number? (r "delay-seconds")) (< 0 (r "delay-seconds") 1)))
  (check (= "the model looped: its answer repeated one 15-character passage 17 times back to back" (r "detail")))
  (check (= "mock" (r "provider")))
  (check (= "m1" (r "model")))
  (def done (filter |(= "turn.assistant_message_completed" ($ "type")) (store/session-events (organism/store) sid)))
  (check (= 1 (length done)) "the loop never reaches history"))

(deftest "a spent stream budget goes to the failover chain"
  (use-mock "m1" {"failover" {"chain" [{"provider" "mock2" "model" "m2"}]}} {"stream_max_retries" 1})
  (array/push (m :script) {:text looping})
  (array/push (m :script) {:text looping})
  (array/push (m2 :script) {:text "from the backup"})
  (def [sid tid end] (run-prompt "loop twice"))
  (check (= "turn.completed" (end "type")))
  (check (= "from the backup" (turn/final-text sid tid)))
  (check (= 1 (length (events-of sid "turn.provider_retry"))))
  (check (= 1 (length (events-of sid "turn.provider_fallback"))))
  (check (deep= @[1 2] (map |(get-in $ ["payload" "attempt"]) (events-of sid "turn.attempt_voided")))))

(deftest "loop_guard off lets a loop through"
  (use-mock "m1" {} {"loop_guard" "off"})
  (array/push (m :script) {:text looping})
  (def [sid tid end] (run-prompt "unguarded"))
  (check (= "turn.completed" (end "type")))
  (check (= looping (turn/final-text sid tid)))
  (check (empty? (events-of sid "turn.provider_retry"))))

(deftest "the context-edge length cut: only a cut our cap cannot explain"
  (check (turn/context-edge-length-cut? "length" 5 nil) "no cap sent")
  (check (turn/context-edge-length-cut? "max_tokens" 50 16000) "stopped short of the cap")
  (check (not (turn/context-edge-length-cut? "max_tokens" 16000 16000)) "the cap we asked for")
  (check (not (turn/context-edge-length-cut? "end_turn" 5 nil))))

(deftest "a context-edge length cut voids, evicts one turn and re-streams"
  (use-mock "claude-m")
  (def sid (turn/new-session :cwd home))
  (array/push (m :script) {:text "old answer"})
  (def r0 (turn/submit sid (turn/content-of "old question")))
  (turn/await-turn sid (r0 :turn_id) 20)
  (array/clear (m :requests))
  (array/push (m :script) {:text "truncated mid-thought" :stop "max_tokens" :output-tokens 50})
  (array/push (m :script) {:text "recovered"})
  (def r (turn/submit sid (turn/content-of "current task")))
  (def end (turn/await-turn sid (r :turn_id) 20))
  (check (= "turn.completed" (end "type")))
  (check (= "recovered" (turn/final-text sid (r :turn_id))))
  (check (= 2 (length (m :requests))) "one cut, one recovery")
  (def voided (events-of sid "turn.attempt_voided"))
  (check (= 1 (length voided)))
  (check (= "context-edge length cut" (get-in voided [0 "payload" "detail"])))
  (check (= "truncated mid-thought" (get-in voided [0 "payload" "text"])))
  (def usage (filter |(get-in $ ["payload" "voided"]) (events-of sid "turn.usage")))
  (check (= 1 (length usage)))
  (check (= "length" (get-in usage [0 "payload" "finish-reason"])))
  (check (= 150 (get-in usage [0 "payload" "total-tokens"])))
  (def evicted (events-of sid "session.context.evicted"))
  (check (deep= @[(r0 :turn_id)] (get-in evicted [0 "payload" "turns"])))
  (check (= "provider_rejected" (get-in evicted [0 "payload" "reason"])) "upstream's reason")
  (check (= 1 (get-in evicted [0 "payload" "evicted-turn-count"])))
  (check (pos? (get-in evicted [0 "payload" "evicted-tokens"])) "the tokens the turn held, chars/4")
  (check (< (get-in evicted [0 "payload" "evicted-start-sequence"]) (get-in evicted [0 "payload" "evicted-end-sequence"])
            (get-in evicted [0 "payload" "retained-from-sequence"])) "the span the turn covered, and where the window now starts")
  (check (not (string/find "old question" (get-in (m :requests) [1 :body]))) "the retry carries the thinned window"))

(deftest "a second length cut in a round records as it came"
  (use-mock "claude-m")
  (def sid (turn/new-session :cwd home))
  (array/push (m :script) {:text "old answer"})
  (turn/await-turn sid ((turn/submit sid (turn/content-of "old question")) :turn_id) 20)
  (array/clear (m :requests))
  (array/push (m :script) {:text "cut 1" :stop "max_tokens"})
  (array/push (m :script) {:text "cut 2" :stop "max_tokens"})
  (def r (turn/submit sid (turn/content-of "current task")))
  (check (= "turn.completed" ((turn/await-turn sid (r :turn_id) 20) "type")))
  (check (= "cut 2" (turn/final-text sid (r :turn_id))))
  (check (= 2 (length (m :requests))) "exactly one recovery"))

(deftest "a cut with nothing to evict records as it came"
  (use-mock "claude-m")
  (array/clear (m :requests))
  (array/push (m :script) {:text "only cut" :stop "max_tokens"})
  (def [sid tid end] (run-prompt "first"))
  (check (= "only cut" (turn/final-text sid tid)))
  (check (= 1 (length (m :requests)))))

(deftest "a turn is sized by what the model is sent of it: its messages once, its bookkeeping not at all"
  (use-mock "claude-m")
  (def sid (turn/new-session :cwd home))
  (array/push (m :script) {:text "red"})
  (def r (turn/submit sid (turn/content-of "say red")))
  (turn/await-turn sid (r :turn_id) 20)
  (def sizes @{})
  (each e (store/session-events (organism/store) sid)
    (when (= (r :turn_id) (e "turn_id"))
      (put sizes (e "type") (+ (get sizes (e "type") 0) (context/fact-tokens e)))))
  (each kind ["turn.started" "turn.provider_request" "turn.usage" "turn.completed"]
    (check (= 0 (sizes kind)) (string/format "%s is never sent: %q" kind (sizes kind))))
  (def words (+ (sizes "turn.input_committed") (sizes "turn.assistant_message_completed")))
  (check (< 10 words 60) (string/format "a one-word turn is tens of tokens: %q" sizes))
  # An image is charged as an image, not as the base64 it is kept as.
  (def picture (context/fact-tokens @{"type" "turn.input_committed" "seq" 1 "turn_id" "t"
                                      "payload" @{"content" @[@{"type" "image" "mime" "image/png" "data" (string/repeat "A" 400000)}]}}))
  (check (< 1000 picture 3000) (string "an image's size: " picture)))

(deftest "a reply's signature and prefix digest are no part of its size"
  (defn sized [extra]
    (context/fact-tokens
      @{"type" "turn.assistant_message_completed" "seq" 1 "turn_id" "t"
        "payload" @{"blocks" [(merge @{"type" "thinking" "text" "The user mistyped a command."} extra)
                              @{"type" "text" "text" "Did you mean /fork?"}]}}))
  (def bare (sized {}))
  (check (< 20 bare 60) (string "a short reply: " bare))
  (check (= bare (sized {"signature" (string/repeat "Eq+/" 250) "reasoning_prefix" (string/repeat "a" 64)}))
         "a signed block sizes as the same block unsigned")
  (check (= bare (sized {"thought_signature" (string/repeat "Eq+/" 250)})) "on the other wire too"))

(finish)
