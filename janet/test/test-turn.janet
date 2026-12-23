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
(import /nodecode/exec)
(import /nodecode/replay)
(import /nodecode/rows)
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

(deftest "a reply the provider cut short is recorded as cut, with its size; one that ended by itself is not"
  (use-dialect "anthropic")
  (array/push (m :script) {:text "She climbed the sp" :stop "max_tokens" :output-tokens 80})
  (def [sid _ end] (run-prompt "a story"))
  (check (= "turn.completed" (end "type")))
  (check (= "max_tokens" (get-in end ["payload" "stop-reason"])) (string/format "%j" end))
  (def said (get (last (events-of sid "turn.assistant_message_completed")) "payload"))
  (check (deep= ["max_tokens" 80] [(said "stop_reason") (said "output_tokens")]))
  (check (= "max_tokens" (get-in (last (events-of sid "turn.usage")) ["payload" "finish-reason"])) "its spend says so too")
  (array/push (m :script) {:text "She climbed the spiral stair."})
  (def [sid2 _ end2] (run-prompt "a story"))
  (check (nil? (get-in end2 ["payload" "stop-reason"])))
  (check (= "stop" (get-in (last (events-of sid2 "turn.usage")) ["payload" "finish-reason"]))))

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

(deftest "a cancel keeps what the model had thought, for the transcript alone: no provider is sent it"
  (each dialect ["anthropic" "openai-completions"]
    (each [text chunks] [[nil 5] ["Half an answer" 30]]
      (def at (string dialect (if text ", stopped in its answer" ", stopped while thinking")))
      (use-dialect dialect)
      (array/clear (m :script))
      (array/push (m :script) {:reasoning "Pondering decorators." :text (or text "never said") :hang 30 :hang-after (if text 1000 (if (= dialect "anthropic") 5 3))})
      (def sid (turn/new-session :cwd home))
      (def r (turn/submit sid (turn/content-of "explain decorators")))
      (wait-until |(when-let [parts (get (turn/running-turn sid) :partial)]
                     (string/has-suffix? (or text "decorators.") (string/join (map |(string ($ :text)) parts)))))
      (turn/cancel sid (r :turn_id))
      (turn/await-turn sid (r :turn_id) 5)
      (def all (store/session-events (organism/store) sid))
      (def kept (events-of sid "turn.thinking_kept"))
      (check (deep= @["Pondering decorators."] (map |(get-in $ ["payload" "text"]) kept)) (string/format "%s: %q" at kept))
      (check (= (if text 1 0) (length (events-of sid "turn.assistant_message_completed"))) (string at ": thoughts alone are no answer"))
      (def view (rows/new-view sid))
      (each e all (rows/fold-event! view e))
      (def shown (map |[($ :kind) ($ :text)] (filter |(= "assistant" ($ :role)) (view :rows))))
      (check (deep= @[["reasoning" "Pondering decorators."] ;(if text [["text" text]] [])] shown) (string/format "%s: a page shows %q" at shown))
      (array/clear (m :requests))
      (array/clear (m :script))
      (array/push (m :script) {:text "1 2 3"})
      (def r2 (turn/submit sid (turn/content-of "count to three")))
      (turn/await-turn sid (r2 :turn_id) 10)
      (check (find |(string/find "count to three" ($ :body)) (m :requests)) (string at ": asked again"))
      (check (not (find |(string/find "Pondering" ($ :body)) (m :requests))) (string at ": the next request carries none of it")))))

(deftest "a cancel keeps what streamed, and the next turn's model hears it was stopped"
  (use-dialect "anthropic")
  (array/push (m :script) {:text "Half an explainer" :hang 30})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "explain decorators")))
  (wait-until |(turn/running-turn sid))
  (ev/sleep 0.3)
  (turn/cancel sid (r :turn_id))
  (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type")))
  (def kept (last (events-of sid "turn.assistant_message_completed")))
  (check (and kept (get-in kept ["payload" "interrupted"])) "the streamed answer is kept, marked interrupted")
  (check (= "Half an explainer" (get-in kept ["payload" "blocks" 0 "text"])) "word for word")
  (def all (store/session-events (organism/store) sid))
  (check (< (index-of kept all) (index-of (last (events-of sid "turn.cancelled")) all)) "before the turn's end")
  (array/clear (m :requests))
  (array/push (m :script) {:text "1 2 3"})
  (def r2 (turn/submit sid (turn/content-of "count to three")))
  (turn/await-turn sid (r2 :turn_id) 10)
  (def body (get-in (last (m :requests)) [:json "messages"]))
  (def wire (string/format "%j" body))
  (check (string/find "Half an explainer" wire) "the next request carries the kept answer")
  (check (string/find "The user stopped this turn" wire) "and the harness's word that it was stopped")
  (check (< (string/find "Half an explainer" wire) (string/find "The user stopped this turn" wire) (string/find "count to three" wire))
         "in order: the answer, the stop, the new prompt"))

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
  (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type")))
  # Cancelled while the call still waited on it: the eval itself stops,
  # not only the wait.
  (def ev (find |(= (r :turn_id) ($ :turn-id)) (values (exec/state :evals))))
  (check ev "the eval is known to its turn")
  (check (= :interrupted (and ev (ev :status))) (string/format "%q" (and ev (ev :status)))))

(deftest "a byte that is not UTF-8, printed, cut or typed, is no request a provider refuses"
  # One such byte, once in the session, failed every later turn with HTTP 400.
  (each dialect ["anthropic" "openai-completions" "openai-responses" "google"]
    (use-dialect dialect)
    (def strict (fn [reply] {:fn (fn [req] (if (util/utf8? (req :body)) reply {:status 400 :body "invalid UTF-8 in the request body"}))}))
    (def sid (turn/new-session :cwd home))
    (defn say [text & replies]
      (each r replies (array/push (m :script) (strict r)))
      (def end (turn/await-turn sid ((turn/submit sid (turn/content-of text)) :turn_id) 20))
      (check (= "turn.completed" (end "type")) (string/format "%s, %q: %j" dialect text (end "payload")))
      (array/clear (m :script)))
    (say "print it" {:tools [{:name "eval" :input {"form" `(print "caf\xe9 latin1")`}}]} {:text "done"})
    (each lead ["" "a" "ab"]
      (say "a long file" {:tools [{:name "eval" :input {"form" (string `(print "` lead `" (string/repeat "日" 20000))`)}}]} {:text "done"}))
    (say "a paste: r\xe9sum\xe9" {:text "done"})
    (say "and on" {:text "done"})))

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
  (def d (turn/submit sid (turn/content-of "d") :command-id "cmd-d"))
  (check (= "accepted" ((turn/withdraw sid (c :turn_id)) :status)) "a queued prompt can be withdrawn")
  (check (= "accepted" ((turn/withdraw sid "cmd-d") :status)) "by the command that queued it too")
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

# A restart that cuts a turn off: the log as the dead process left it (the
# turn started, its eval called and never answered) is opened again, as the
# next boot does, and the turn runs on under its own id.
(defn cut-off-log
  "Run a turn on SID to its first tool call, QUEUED (texts) submitted behind
  it, take a copy of the log as it stands then, and end the turn: =>
  [turn-id copy-path queued-ids]."
  [sid text &named queued]
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 30)" "yield_time_ms" 60000}}]})
  (def r (turn/submit sid (turn/content-of text)))
  (wait-until |(not (empty? (events-of sid "turn.tool_call_started"))))
  (def ids (seq [q :in (or queued [])] ((turn/submit sid (turn/content-of q)) :turn_id)))
  (def copy (util/path-join home (string "cut-" (r :turn_id) ".jsonl")))
  (spit copy (slurp ((organism/store) :path)))
  (each id ids (turn/withdraw sid id))
  (turn/cancel sid (r :turn_id))
  (turn/await-turn sid (r :turn_id) 5)
  [(r :turn_id) copy ids])

(defn boot-on
  "Open the log at PATH as a boot does: the store, the recovery pass, the
  sessions of the turns it picks up held. => the resumable turns."
  [path]
  (store/close (organism/store))
  (put organism/state :store (store/open path))
  (table/clear turn/runtime)
  (turn/recover-interrupted-turns (organism/store))
  (def held (turn/hold-resumable (turn/recoverable-interrupted-turns (organism/store))))
  (turn/restore-queues (organism/store))
  held)

(deftest "a turn a restart cut off resumes at the next boot"
  (use-dialect "anthropic")
  (array/clear (m :requests))
  (def sid (turn/new-session :cwd home))
  (def [tid copy] (cut-off-log sid "count the files slowly"))
  (def resumable (boot-on copy))
  (check (= 1 (length resumable)) "the open turn is found")
  (check (= tid (get-in resumable [0 :turn-id])))
  (def closed (find |(= tid ($ "turn_id")) (events-of sid "turn.tool_result")))
  (check (= "interrupted by process restart" (get-in closed ["payload" "result"])) "its unanswered call is closed")
  (check (= 1 (length (events-of sid "turn.suspended"))) "and the turn marked suspended")
  (check (= 0 (turn/recover-interrupted-turns (organism/store))) "once")
  # A prompt landing before the turn is dispatched queues behind it.
  (def later (turn/submit sid (turn/content-of "and then?")))
  (check (= "queued" (later :status)) "a prompt waits behind the held turn")
  (check (= "active" ((turn/state-of sid) "admission_state")))
  (array/push (m :script) {:text "Back; there are four files."})
  (array/push (m :script) {:text "then nothing"})
  (def ids (turn/start-recovery resumable @{tid "A restart cut this turn off, and it resumes where it stopped."}))
  (check (= [tid] (tuple ;ids)) "the turn is picked up")
  (def end (turn/await-turn sid tid 10))
  (check (= "turn.completed" (end "type")) "and completes under its own id")
  (check (= "Back; there are four files." (turn/final-text sid tid)))
  (check (= 1 (length (filter |(= tid ($ "turn_id")) (events-of sid "turn.started")))) "never started twice")
  (check (= 1 (length (events-of sid "turn.resume_claimed"))) "its claim is on the record")
  (def body (((m :requests) 1) :body))
  (check (string/find "interrupted by process restart" body) "the model sees its cut-off call")
  (check (string/find "A restart cut this turn off" body) "and is told it resumes")
  (check (string/find "count the files slowly" body) "with the prompt it was asked")
  (check (= "turn.completed" ((turn/await-turn sid (later :turn_id) 10) "type")) "the prompt behind it runs after")
  (check (= 2 (get-in end ["payload" "rounds"])) "its rounds go on from the one it completed")
  (array/clear (m :script)))

(deftest "the prompts queued behind a cut-off turn wait again, and run after it"
  (use-dialect "anthropic")
  (array/clear (m :requests))
  (def sid (turn/new-session :cwd home))
  (def [tid copy queued] (cut-off-log sid "the long one" :queued ["first after" "second after"]))
  (def resumable (boot-on copy))
  (def snap (last (events-of sid "session_input_queue_snapshot_updated")))
  (check (= 2 (get-in snap ["payload" "snapshot" "count"])) "the queue was written down as it stood")
  (check (= tid (get-in snap ["payload" "snapshot" "active_turn"])) "behind the running turn")
  (check (deep= (array ;queued) (map |($ :id) (turn/queued-turns sid))) "both wait again, in order, under their ids")
  (check (= "active" ((turn/state-of sid) "admission_state")) "held until the boot dispatches")
  (array/push (m :script) {:text "long one done"})
  (array/push (m :script) {:text "first done"})
  (array/push (m :script) {:text "second done"})
  (turn/start-recovery resumable)
  (check (= "turn.completed" ((turn/await-turn sid (queued 1) 15) "type")) "the last of them runs")
  (check (= "long one done" (turn/final-text sid tid)) "the resumed turn first")
  (check (= "first done" (turn/final-text sid (queued 0))))
  (check (= "second done" (turn/final-text sid (queued 1))))
  (check (= 0 (get-in (last (events-of sid "session_input_queue_snapshot_updated")) ["payload" "snapshot" "count"]))
         "and the queue written down empty")
  (check (empty? (turn/restore-queues (organism/store))) "nothing waits at the next boot"))

(deftest "a read-only snippet the restart cut off runs again before the provider is asked"
  (use-dialect "anthropic")
  (array/clear (m :requests))
  (def sid (turn/new-session :cwd home))
  (def [tid copy] (cut-off-log sid "what is six times seven"))
  # The cut-off snippet only reads: the log as if the model had asked that.
  (spit copy (string/replace-all "(ev/sleep 30)" "(* 6 7)" (slurp copy)))
  (def resumable (boot-on copy))
  (array/clear (m :requests))
  (array/push (m :script) {:text "It is 42."})
  (turn/start-recovery resumable @{tid "A restart cut this turn off."})
  (check (= "turn.completed" ((turn/await-turn sid tid 10) "type")))
  (def answered (filter |(= tid ($ "turn_id")) (events-of sid "turn.tool_result")))
  (check (= "interrupted by process restart" (get-in answered [0 "payload" "result"])) "the cut-off call stays closed")
  (check (= "42" (get-in (last answered) ["payload" "result"])) "and the read ran again")
  (check (= 1 (length (m :requests))) "in a round of the harness's own: no provider was asked for it")
  (check (string/find "42" ((first (m :requests)) :body)) "the resumed provider is asked with its value in hand")
  (check (= "It is 42." (turn/final-text sid tid))))

(deftest "a snippet that acts is not run again: the model decides"
  (use-dialect "anthropic")
  (def sid (turn/new-session :cwd home))
  (def [tid copy] (cut-off-log sid "sleep then"))
  (def resumable (boot-on copy))
  (array/clear (m :requests))
  (array/push (m :script) {:text "The sleep was cut off; moving on."})
  (turn/start-recovery resumable)
  (check (= "turn.completed" ((turn/await-turn sid tid 10) "type")))
  (check (= 1 (length (filter |(= tid ($ "turn_id")) (events-of sid "turn.tool_result")))) "no second run of (ev/sleep 30)")
  (check (= 1 (length (m :requests)))))

(deftest "the replay classifier: what only reads, and what does not"
  (each [form want] [["(+ 1 2)" true] ["(map inc [1 2])" true] ["(help)" true] ["(string/format \"%d\" 1)\n(length [1])" true]
                     ["(let [a 1 b (inc a)] (string a b))" true] ["(each x [1 2] (print x))" true]
                     ["(loop [i :range [0 3] :when (odd? i)] (print i))" true] ["'(spit 1)" true]
                     ["(try (error 1) ([e] (string e)))" true] ["(case 1 1 :a :b)" true] ["|(+ $ 1)" true]
                     ["(spit \"x\" 1)" false] ["(sh \"ls\")" false] ["(def x 1)" false] ["(os/execute [\"ls\"])" false]
                     ["(map spit [1])" false] ["(array/push @[] 1)" false] ["(ev/sleep 30)" false] ["(read-file \"x\")" false]
                     ["~(a ,(spit 1))" false] ["(fn [x] (put x 1 2))" false] ["(eval-status 3)" false] ["(" false]]
    (check (= want (replay/replay-safe-snippet? {"form" form})) form)))

(deftest "a turn whose resume keeps dying fails after three boots"
  (use-dialect "anthropic")
  (def sid (turn/new-session :cwd home))
  (def [tid copy] (cut-off-log sid "never finishes"))
  (def resumable (boot-on copy))
  (each n [1 2 3]
    (store/append (organism/store) sid "turn.resume_claimed" @{"boot_id" (string "boot-old" n) "attempt" n} :turn-id tid))
  (check (empty? (turn/start-recovery resumable)) "nothing is resumed")
  (def failed (find |(= tid ($ "turn_id")) (events-of sid "turn.failed")))
  (check failed "the turn is failed")
  (check (= "turn-resume-exhausted" (get-in failed ["payload" "condition-type"])))
  (check (= "turn was not resumed after 3 boots" (get-in failed ["payload" "detail"])))
  (check (empty? (turn/recoverable-interrupted-turns (organism/store))) "and no longer open")
  (check (= "ready" ((turn/state-of sid) "admission_state")) "its session takes prompts again"))

(deftest "a held turn cancelled before it resumes ends"
  (use-dialect "anthropic")
  (def sid (turn/new-session :cwd home))
  (def [tid copy] (cut-off-log sid "cancel me"))
  (def resumable (boot-on copy))
  (def r (turn/runtime sid))
  (put r :resuming nil)
  (array/insert (r :queue) 0 @{:id tid :resumed @{:rounds 1}})
  (put r :resuming true)
  (check (= "accepted" ((turn/cancel sid tid) :status)))
  (check (find |(= tid ($ "turn_id")) (events-of sid "turn.cancelled")) "its end is on the record")
  (check (empty? (turn/start-recovery resumable)) "and it is not picked up"))

(deftest "a turn cancelled mid-answer bills what the round had cost"
  # Anthropic reports the prompt at message_start: billed as counted, the
  # answer so far estimated from what streamed, before the turn's end.
  (use-dialect "anthropic")
  (array/push (m :script) {:text "1, 2, 3, 4, 5, 6, 7, 8, 9, 10" :input-tokens 300 :hang-after 4 :hang 30})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "count")))
  (wait-until |(not (empty? (get (turn/running-turn sid) :partial []))))
  (turn/cancel sid (r :turn_id))
  (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type")))
  (def used (events-of sid "turn.usage"))
  (check (= 1 (length used)) (string/format "one usage fact: %q" (map |($ "payload") used)))
  (def p (get-in used [0 "payload"] {}))
  (check (= 300 (p "input-tokens")) "the reported prompt")
  (check (pos? (or (p "output-tokens") 0)) "the streamed answer, estimated")
  (check (= true (p "estimated")) "marked estimated")
  (def events (store/session-events (organism/store) sid))
  (check (< (index-of (first used) events) (index-of (last (events-of sid "turn.cancelled")) events))
         "before the turn's end, so its footer counts it")
  # A stream that reports nothing before its end: the request's estimate,
  # and no price made up for it.
  (use-dialect "openai-completions")
  (array/push (m :script) {:text "1, 2, 3, 4, 5, 6, 7, 8, 9, 10" :hang-after 3 :hang 30})
  (def sid2 (turn/new-session :cwd home))
  (def r2 (turn/submit sid2 (turn/content-of "count")))
  (wait-until |(not (empty? (get (turn/running-turn sid2) :partial []))))
  (turn/cancel sid2 (r2 :turn_id))
  (check (= "turn.cancelled" ((turn/await-turn sid2 (r2 :turn_id) 5) "type")))
  (def p2 (get-in (events-of sid2 "turn.usage") [0 "payload"] {}))
  (check (pos? (or (p2 "input-tokens") 0)) "the prompt, estimated")
  (check (pos? (or (p2 "output-tokens") 0)) "the answer, estimated")
  (check (= false (p2 "cost_known")) "no price on an estimated prompt"))

(deftest "a turn cancelled in a tool call bills its finished round once"
  (use-dialect "anthropic")
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 30)" "yield_time_ms" 60000}}]})
  (def sid (turn/new-session :cwd home))
  (def r (turn/submit sid (turn/content-of "long eval")))
  (wait-until |(not (empty? (events-of sid "turn.tool_call_started"))))
  (turn/cancel sid (r :turn_id))
  (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type")))
  (def used (events-of sid "turn.usage"))
  (check (= 1 (length used)) "one usage fact")
  (check (= false (get-in used [0 "payload" "estimated"])) "the round as the provider counted it"))

(deftest "a log that cannot be written ends the turn for everyone, and the next prompt runs once it can"
  (use-dialect "anthropic")
  (def st (organism/store))
  (def sid (turn/new-session :cwd home))
  (array/push (m :script) {:text "a whole answer, streamed" :chunk-delay 0.01})
  (var mend nil)
  (def unlive (organism/on-live (fn [p s] (when (and (= s sid) (= "item_delta" (p "type")) (nil? mend)) (set mend (stop-log st))))))
  (def r (turn/submit sid (turn/content-of "disk is full now")))
  (def end (turn/await-turn sid (r :turn_id) 10))
  (unlive)
  (check (= "turn.failed" (end "type")))
  (check (string/has-prefix? "the session log could not be written: " (get-in end ["payload" "error"])) (string/format "%j" end))
  (check (= "a whole answer, streamed" (turn/final-text sid (r :turn_id))) "the answer that was read is kept")
  (check (= 1 (length (events-of sid "turn.usage"))) "and what it cost")
  (check (nil? (turn/running-turn sid)) "no turn runs")
  # One sent meanwhile never began: it ends too, under its own command.
  (def r2 (turn/submit sid (turn/content-of "ignored") :command-id "c-ignored"))
  (def end2 (turn/await-turn sid (r2 :turn_id) 10))
  (check (deep= ["turn.failed" "c-ignored"] [(end2 "type") (end2 "command_id")]) (string/format "%j" end2))
  (check (empty? (filter |(= (r2 :turn_id) ($ "turn_id")) (events-of sid "turn.started"))))
  (mend)
  (array/push (m :script) {:text "back"})
  (def r3 (turn/submit sid (turn/content-of "again")))
  (check (= "turn.completed" ((turn/await-turn sid (r3 :turn_id) 10) "type")))
  # What was told while the log was away is in it now, in its order.
  (def read-back (store/open (st :path)))
  (check (deep= (map |[($ "seq") ($ "type")] (store/session-events st sid))
                (map |[($ "seq") ($ "type")] (store/session-events read-back sid))) "the log says the same")
  (check (deep= (range 1 (inc (store/cursor st))) (seq [q :range-to [1 (store/cursor st)] :when (store/event read-back q)] q)) "no position is missing")
  (store/close read-back))

(deftest "a turn stopped while the log cannot be written is stopped, and its queue goes on"
  (use-dialect "anthropic")
  (def st (organism/store))
  (def sid (turn/new-session :cwd home))
  (array/push (m :script) {:text "1, 2, 3, 4, 5, 6, 7, 8" :hang-after 4 :hang 30})
  (def r (turn/submit sid (turn/content-of "count")))
  (wait-until |(not (empty? (get (turn/running-turn sid) :partial []))))
  (def mend (stop-log st))
  (def r2 (turn/submit sid (turn/content-of "behind it")))
  (check (= "queued" (r2 :status)))
  (turn/cancel sid (r :turn_id))
  (check (= "turn.cancelled" ((turn/await-turn sid (r :turn_id) 5) "type")))
  (check (string/has-prefix? "1, 2" (turn/final-text sid (r :turn_id))) "what it had said is kept")
  (check (= "turn.failed" ((turn/await-turn sid (r2 :turn_id) 5) "type")) "the prompt behind it is not left waiting")
  (mend))

((m :close))
((m2 :close))
(deftest "a prompt taken off the queue still waits till its turn has written it down"
  (def taken @{:command-id "c-taken" :content [{"type" "text" "text" "say ok"}] :steer @[]})
  (put turn/runtime "s-taken" @{:queue @[] :steer @[] :turn taken})
  (check (deep= @["c-taken"] (map |($ "prompt_id") (turn/pending-prompts "s-taken"))) "a client attaching then is told of it")
  (put taken :live @{})
  (check (empty? (turn/pending-prompts "s-taken")) "written down, the log says it")
  (put turn/runtime "s-taken" nil))

(finish)
