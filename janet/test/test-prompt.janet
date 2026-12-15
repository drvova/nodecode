# test-prompt.janet -- the prompt a conversation runs under and the window
# that holds it, against the mock provider: the pinned system message and
# head, the instructions files and their budget, reminders for what changed
# (notices among them), the window's sources and its learned budget, the
# warning, eviction, the live turn's thinning, the provider's overflow
# verdict, model-written titles and recall-log.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/paths)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/context)
(import /nodecode/config)
(import /nodecode/provider)
(import /test/mock)
(import /nodecode/registry)

(def home (scratch-home "prompt"))
(def m (mock/start))

(defn use-mock [&opt extra models]
  (mock-config home (m :url) "anthropic"
               (merge {"providers" {"mock" (merge {"sdk" "anthropic" "base_url" (m :url) "api_key" "k"}
                                                  (if models {"models" models} {}))}}
                      (or extra {})))
  (config/invalidate))

(put organism/state :store (store/open (util/path-join home "history.jsonl")))
(defn st [] (organism/store))

(defn events-of [sid type]
  (filter |(= type ($ "type")) (store/session-events (st) sid)))

(defn body-of [req] (json/decode (req :body)))
(defn system-of [req] (let [s ((body-of req) "system")]
                        (if (string? s) s (string/join (map |($ "text") s) ""))))
(defn first-user-text [req]
  (def msg (first ((body-of req) "messages")))
  (def c (msg "content"))
  (if (string? c) c (string/join (seq [b :in c :when (b "text")] (b "text")) "")))

(defn ask [sid text &opt seconds]
  (def r (turn/submit sid (turn/content-of text)))
  [(r :turn_id) (turn/await-turn sid (r :turn_id) (or seconds 20))])

(def proj (util/path-join home "proj"))
(util/mkdirp proj)

# ------------------------------------------------------------ the prompt

(deftest "the instructions ride the pinned head; the system message is the base, the folder and the manual"
  (use-mock)
  (spit (util/path-join proj "AGENTS.md") "Always answer in French.\n")
  (array/clear (m :requests))
  (array/push (m :script) {:text "one"})
  (def sid (turn/new-session :cwd proj))
  (def [t1 end] (ask sid "first ask"))
  (check (= "turn.completed" (end "type")))
  (def req (first (m :requests)))
  (def system (system-of req))
  (check (string/find "<harness key=\"folder\">" system) "the folder is in the system message")
  (check (string/find "<harness key=\"help\">\nThe manual, read when a round needs it" system) "and the manual's topics")
  (check (string/find "  :context - context edits, recall" system) "a line per topic")
  (check (not (string/find "French" system)) "the instructions are not")
  (def head (first-user-text req))
  (check (string/find (string "<harness key=\"instructions\">\nFrom " (util/path-join proj "AGENTS.md") ":\n\nAlways answer in French.") head)
         "the instructions file rides the head, named")
  (check (string/find "first ask" head) "ahead of the ask")
  (check (< (string/find "Always answer in French" head) (string/find "first ask" head)))
  (check (not (string/find "Session id" system)) "no session id: the prompt stays byte-stable")
  (check (= 1 (length (filter |(get-in $ ["payload" "pin"]) (events-of sid "turn.context.prompt")))) "pinned once")
  (check (not (string/find "Always answer" (get-in (events-of sid "turn.input_committed") [0 "payload" "message"] "")))
         "the input on the record is the ask alone")

  # The file changes: the pin stands, and the model is told.
  (spit (util/path-join proj "AGENTS.md") "Always answer in Dutch.\n")
  (array/clear (m :requests))
  (array/push (m :script) {:text "two"})
  (ask sid "second ask")
  (def req2 (first (m :requests)))
  (check (= system (system-of req2)) "the system message is byte-identical")
  (check (= head (first-user-text req2)) "and so is the head: the pin holds")
  (check (string/find "<system-reminder>\\nYour standing context changed." (req2 :body)) "the change is a reminder")
  (check (string/find "+ Always answer in Dutch." (req2 :body)) "a line added")
  (check (string/find "- Always answer in French." (req2 :body)) "a line removed")
  (check (= 1 (length (filter |(get-in $ ["payload" "pin"]) (events-of sid "turn.context.prompt")))) "still one pin")
  (array/clear (m :requests))
  (array/push (m :script) {:text "three"})
  (ask sid "third ask")
  (check (= 1 (length (string/find-all "Your standing context changed" ((first (m :requests)) :body))))
         "told once: the reminder stands where it was noticed"))

(defn- shown
  "PATH as the operator is shown it: under the account's home, `~'. A CI
  runner's scratch folder is under its $HOME."
  [path]
  (def home (string/trimr (paths/account-home) "/\\"))
  (if (util/path-within? path home) (string "~" (string/slice path (length home))) path))

(deftest "an instructions file past the 64 KiB budget is refused by name"
  (def p (util/path-join proj "big"))
  (util/mkdirp p)
  (spit (util/path-join p "AGENTS.md") (string/repeat "x" 70000))
  (def big-path (util/path-join p "AGENTS.md"))
  (check (= (string (shown big-path) " is not read: 68.4 KB — trim to 64.0 KB")
            (context/rules-refusal big-path (string/repeat "x" 70000))))
  (def text (get (context/instructions-section (context/instruction-files p)) 1))
  (check (not (string/find "xxxx" text)) "none of its bytes ride")
  (check (string/find "Always answer in Dutch." text) "the farther file still does")
  (spit (util/path-join p "AGENTS.md") (string/repeat "y" 40000))
  (spit (util/path-join proj "AGENTS.md") (string/repeat "z" 40000))
  (check (= (string (shown (util/path-join proj "AGENTS.md")) " is not read: 39.1 KB, and the instructions files nearer the session already take 39.1 KB of 64.0 KB")
            (context/rules-refusal (util/path-join proj "AGENTS.md") (string/repeat "z" 40000) 40000)))
  (def both (get (context/instructions-section (context/instruction-files p)) 1))
  (check (string/find "yyyy" both) "the nearer file is read")
  (check (not (string/find "zzzz" both)) "the farther one does not fit beside it")
  (util/rm-rf p)
  (spit (util/path-join proj "AGENTS.md") "Always answer in Dutch.\n"))

(deftest "a standing notice reaches the model as a reminder, and its withdrawal too"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (array/push (m :script) {:text "a"})
  (ask sid "before the notice")
  (organism/notice "the discord peripheral is reconnecting" :key "test-discord")
  (array/clear (m :requests))
  (array/push (m :script) {:text "b"})
  (ask sid "after the notice")
  (def body ((first (m :requests)) :body))
  (check (string/find "<harness key=\\\"notices\\\">" body) "the notices section")
  (check (string/find "the discord peripheral is reconnecting" body))
  (check (not (string/find "reconnecting" (system-of (first (m :requests))))) "never in the system message")
  (organism/notice nil :key "test-discord")
  (array/clear (m :requests))
  (array/push (m :script) {:text "c"})
  (ask sid "notice gone")
  (check (string/find "<harness key=\\\"notices\\\">(withdrawn)</harness>" ((first (m :requests)) :body)) "withdrawn"))

# ------------------------------------------------------------ the window

(deftest "the tools ride the pin: one unbound is withdrawn by a reminder, one bound later waits for the next pin"
  (use-mock)
  (defn tool-names [req] (map |($ "name") (or ((body-of req) "tools") [])))
  (turn/register-tool "probe-a" "A probe." {"type" "object"} (fn [_ _] "a"))
  (def sid (turn/new-session :cwd home))
  (array/clear (m :requests))
  (array/push (m :script) {:text "one"})
  (ask sid "first")
  (check (index-of "probe-a" (tool-names (first (m :requests)))) "the pinned tools are offered")
  (def pin (find |(get-in $ ["payload" "pin"]) (events-of sid "turn.context.prompt")))
  (check (find |(= "probe-a" ($ "name")) (get-in pin ["payload" "tools"])) "and the pin holds them")
  (turn/unregister-tool "probe-a")
  (turn/register-tool "probe-b" "Another." {"type" "object"} (fn [_ _] "b"))
  (array/clear (m :requests))
  (array/push (m :script) {:text "two"})
  (ask sid "second")
  (def req (first (m :requests)))
  (check (index-of "probe-a" (tool-names req)) "the tools bytes stand as pinned")
  (check (not (index-of "probe-b" (tool-names req))) "a tool bound since waits for the next pin")
  (check (string/find "No longer available: probe-a — a call to one is refused." (req :body)) "the model is told")
  (def change (last (events-of sid "turn.context.prompt")))
  (check (deep= @["probe-a"] (get-in change ["payload" "withdrawn"])) "the change fact names it")
  (turn/register-tool "probe-a" "A probe." {"type" "object"} (fn [_ _] "a"))
  (array/clear (m :requests))
  (array/push (m :script) {:text "three"})
  (ask sid "third")
  (check (string/find "Available again: probe-a." ((first (m :requests)) :body)) "and told when it is back")
  (turn/unregister-tool "probe-a")
  (turn/unregister-tool "probe-b"))

(deftest "the estimate is calibrated by what the server counted"
  (context/forget-estimate "p" "m")
  (check (= 1 (context/estimate-ratio "p" "m")) "chars/4 until a round measures it")
  (context/observe-estimate "p" "m" 1000 1500)
  (check (= 1.5 (context/estimate-ratio "p" "m")) "the first observation taken whole")
  (context/observe-estimate "p" "m" 1000 100000)
  (check (= 2.75 (context/estimate-ratio "p" "m")) "clamped to 4, blended half and half")
  (check (= 2753 (context/request-estimate {"provider" "p" "model" "m"} (string/repeat "x" 3998) [] [])) "a request's estimate scaled")
  (context/forget-estimate "p" "m"))

(deftest "the window: the variable, the operator's row, the catalog, the learned budget"
  (use-mock nil [{"id" "m1" "context_window" 50000}])
  (def t {"provider" "mock" "model" "m1" "spec" {"models" [{"id" "m1" "context_window" 50000}]}})
  (check (deep= [50000 "configured"] (slice (context/window-view (st) t) 0 2)) "providers.<id>.models[].context_window")
  (os/setenv "NODECODE_CONTEXT_TOKENS" "12345")
  (check (= 12345 (context/window t)) "the variable outranks it")
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (def u {"provider" "mock" "model" "unknown-model" "spec" {}})
  (check (deep= [nil "unknown" nil] (context/window-view (st) u)) "a model no source knows has no window")
  (context/observe-window-rejection (st) u 30000)
  (check (deep= [30000 "learned" nil] (context/window-view (st) u)) "a rejection teaches the ceiling")
  (context/observe-window-floor (st) u 20000)
  (check (deep= [30000 "learned" 20000] (context/window-view (st) u)) "a floor under it stands beside it")
  (context/observe-window-floor (st) u 40000)
  (check (deep= [nil "unknown" 40000] (context/window-view (st) u)) "a floor past the ceiling clears it: a floor alone never fills an unknown window in")
  (context/observe-window-rejection (st) t 1000)
  (check (= 50000 (context/window t)) "the operator's window learns nothing")
  (check (deep= [nil "unknown"] (context/context-window-view (st) nil)))
  (check (= "mock/m1 · window unknown · nothing evicts until a window is known"
            ((context/context-summary "mock/m1" "unknown" nil 100) 0)))
  (check (= "mock/m1 · configured window · evicts at 85% (42.5k), down to 50%"
            ((context/context-summary "mock/m1" "configured" 50000 100) 0))))

(defn padded
  "N distinct words: a passage repeated back to back reads as a loop."
  [n]
  (string/join (map |(string "w" $) (range n)) " "))

(defn measured
  "REPLY with the prompt the mock reports measured at the request's own
  chars/4, so the estimate's calibration stays at 1."
  [reply]
  {:fn (fn [req] (merge reply {:input-tokens (div (length (req :body)) 4)}))})

(deftest "past the line the model is warned once, then the oldest turns leave"
  # 24000 tokens of window: the line at 20400, the floor at 12000; each
  # turn is some 5500.
  (use-mock nil [{"id" "m1" "context_window" 24000}])
  (context/forget-estimate "mock" "m1")
  (def sid (turn/new-session :cwd proj))
  (each i (range 5)
    (array/push (m :script) (measured {:text (padded 3600)}))
    (ask sid (string "turn " i)))
  (def warned (filter |(string/find "past the 85% line" (or (get-in $ ["payload" "text"]) "")) (events-of sid "turn.context.prompt")))
  (check (= 1 (length warned)) "one warning")
  (check (string/find "(context :drop SPANS :keep IDS :note TEXT)" (get-in warned [0 "payload" "text"] "")) "naming the call that moves first")
  (check (empty? (events-of sid "session.context.evicted")) "and nothing left yet")
  (array/clear (m :requests))
  (array/push (m :script) (measured {:text "fits now"}))
  (ask sid "turn 5")
  (def evicted (events-of sid "session.context.evicted"))
  (check (not (empty? evicted)) "the next request evicts")
  (check (= "budget_fill" (get-in evicted [0 "payload" "reason"])) "upstream's reason")
  (def body ((last (m :requests)) :body))
  (check (string/find "[system] [history evicted: seq " body) "the stub stands in their place")
  (check (string/find "(recall-log :match" body) "and names the recall")
  (check (not (string/find "turn 0" body)) "the oldest turn left the window")
  # The floor moved: the next turn pins the prompt again.
  (array/push (m :script) {:text "after"})
  (ask sid "turn 6")
  (check (= 2 (length (filter |(get-in $ ["payload" "pin"]) (events-of sid "turn.context.prompt")))) "re-pinned over the new floor"))

(deftest "the live turn thins its settled rounds past the soft ceiling"
  (use-mock {"context" {"soft_ceiling_tokens" 12000 "soft_floor_ratio" 0.5}} [{"id" "m1" "context_window" 1000000}])
  (def sid (turn/new-session :cwd proj))
  (each i (range 17)
    (array/push (m :script) (measured {:text "reading" :tools [{:name "eval" :input {"form" "(string/repeat \"abcd\" 1000)"}}]})))
  (array/push (m :script) (measured {:text "done"}))
  (array/clear (m :requests))
  (def [tid end] (ask sid "read a lot" 60))
  (check (= "turn.completed" (end "type")))
  (def relief (events-of sid "turn.context.evicted"))
  (check (not (empty? relief)) "a relief")
  (check (= "soft_ceiling" (get-in relief [0 "payload" "reason"])))
  (check (= 0 (get-in relief [0 "payload" "watermark"])) "no round leaves")
  (check (pos? (get-in relief [0 "payload" "thinned"])) "older rounds thin")
  (def body ((last (m :requests)) :body))
  (check (string/find "[thinned from " body) "an old result keeps its head and the recall")
  (check (string/find "characters; (recall-entry " body))
  (check (string/find (string/repeat "abcd" 1000) body) "the newest rounds stay whole"))

(deftest "the provider's overflow verdict evicts and the round goes again, the ceiling learned"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (array/push (m :script) {:text "old answer"})
  (ask sid "old question")
  (array/clear (m :requests))
  (array/push (m :script) {:status 400 :body `{"type":"error","error":{"type":"invalid_request_error","message":"prompt is too long: 250000 tokens > 200000 maximum"}}`})
  (array/push (m :script) {:text "recovered"})
  (def [tid end] (ask sid "current question"))
  (check (= "turn.completed" (end "type")) (string/format "%j" end))
  (check (= "recovered" (turn/final-text sid tid)))
  (def evicted (events-of sid "session.context.evicted"))
  (check (= "provider_rejected" (get-in evicted [0 "payload" "reason"])))
  (check (not (string/find "old question" ((last (m :requests)) :body))) "the retry carries the thinned window")
  (def [w grade] (context/window-view (st) {"provider" "mock" "model" "m1" "spec" {}}))
  (check (and w (= grade "learned")) "the rejection bounds the window"))

(deftest "a context rejection evicts and asks the same model again before any backup"
  (use-mock {"failover" {"chain" [{"provider" "mock" "model" "m2"}]}})
  (def sid (turn/new-session :cwd proj))
  (array/push (m :script) {:text "old answer"})
  (ask sid "old question")
  (array/clear (m :requests))
  (array/push (m :script) {:status 400 :body `{"type":"error","error":{"type":"invalid_request_error","message":"prompt is too long: 250000 tokens > 200000 maximum"}}`})
  (array/push (m :script) {:text "recovered"})
  (def [tid end] (ask sid "current question"))
  (check (= "recovered" (turn/final-text sid tid)))
  (check (= 2 (length (m :requests))) "two requests")
  (def models (map |((body-of $) "model") (m :requests)))
  (check (and (= 2 (length models)) (= 1 (length (distinct models)))) (string "both to the selected model: " (string/format "%j" models)))
  (check (empty? (events-of sid "turn.provider_fallback")) "the chain was never climbed")
  (check (= "provider_rejected" (get-in (last (events-of sid "session.context.evicted")) ["payload" "reason"]))))

(deftest "past the eighth recovery a context rejection walks the failover chain"
  (use-mock {"failover" {"chain" [{"provider" "mock" "model" "m2"}]}})
  (def sid (turn/new-session :cwd proj))
  (for i 0 10
    (array/push (m :script) {:text (string "answer " i)})
    (ask sid (string "question " i)))
  (array/clear (m :requests))
  (def too-long {:status 400 :body `{"type":"error","error":{"type":"invalid_request_error","message":"prompt is too long: 250000 tokens > 200000 maximum"}}`})
  (for i 0 9 (array/push (m :script) too-long))
  (array/push (m :script) {:text "the backup answered"})
  (def [tid end] (ask sid "current question"))
  (check (= 8 (length (filter |(= "provider_rejected" (get-in $ ["payload" "reason"])) (events-of sid "session.context.evicted"))))
         "eight recoveries, each an eviction")
  (check (= 1 (length (events-of sid "turn.provider_fallback"))) "then the ninth rejection climbs the chain")
  (check (= "m2" ((body-of (last (m :requests))) "model")))
  (check (= "the backup answered" (turn/final-text sid tid))))

(deftest "the output cap reads the learned window and the calibrated estimate"
  (def catalog-file (util/path-join home "models-cap.json"))
  (spit catalog-file (json/encode {"mock" {"id" "mock" "models" {"cap-model" {"id" "cap-model" "limit" {"context" 20000 "output" 8000}}}}}))
  (os/setenv "NODECODE_MODELS_CATALOG" catalog-file)
  (use-mock)
  (def t {"provider" "mock" "model" "cap-model" "spec" {"sdk" "anthropic"}})
  (def system (string/repeat "x" 40000))
  (provider/forget-estimate "mock" "cap-model")
  (check (deep= [5902 true] (provider/output-room t system [] [])) "chars/4: 20000 - 10002 - 4096")
  (provider/observe-estimate "mock" "cap-model" 1000 1500)
  (check (deep= [901 true] (provider/output-room t system [] [])) "scaled by the measured ratio")
  (provider/observe-window-rejection (st) t 15000)
  (check (deep= [0 true] (provider/output-room t system [] [])) "and the learned ceiling")
  (check ((provider/no-output-room t system [] []) :no-output-room) "a round with no room is refused")
  (store/state-put (st) provider/observations-key "mock/cap-model" nil)
  (check (= 1.5 (provider/forget-calibration-filling-window t system [] [])) "only the ratio fills it: forgotten")
  (check (= 1 (provider/estimate-ratio "mock" "cap-model")))
  (os/setenv "NODECODE_MODELS_CATALOG" nil))

(deftest "an eviction stub names the definitions that stand; one forgotten since drops out"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (array/push (m :script) {:text "one"})
  (def [t1] (ask sid "define two"))
  (store/append (st) sid "organism.definition_recorded" @{"names" @["kept-fn"] "kind" "fn"} :turn-id t1)
  (store/append (st) sid "organism.definition_recorded" @{"name" "old-shape-fn" "kind" "fn"} :turn-id t1)
  (store/append (st) sid "organism.definition_recorded" @{"names" @["gone-fn"] "kind" "fn"} :turn-id t1)
  (array/push (m :script) {:text "two"})
  (def [t2] (ask sid "forget one"))
  (store/append (st) sid "organism.definition_forgotten" @{"names" @["gone-fn"] "operator" "forget"} :turn-id t2)
  (array/push (m :script) {:text "three"})
  (ask sid "third")
  (context/record-eviction (st) sid @[t1 t2] "operator_requested")
  (array/clear (m :requests))
  (array/push (m :script) {:text "four"})
  (ask sid "fourth")
  (def body ((first (m :requests)) :body))
  (check (string/find "defined: old-shape-fn · kept-fn" body) body)
  (check (not (string/find "gone-fn" body)) "the forgotten name is a tombstone"))

(deftest "move-sessions: a folder renamed carries its sessions, one session.moved each"
  (def a (util/path-join home "mv-a"))
  (def b (util/path-join home "mv-b"))
  (util/mkdirp (util/path-join a "sub"))
  (def s1 (turn/new-session :cwd a))
  (def s2 (turn/new-session :cwd (util/path-join a "sub")))
  (def other (turn/new-session :cwd proj))
  (util/mkdirp b)
  (check (string/find "nothing was moved" (try (turn/move-sessions a b) ([e] e))) "a folder missing under TO refuses")
  (check (empty? (events-of s1 "session.moved")) "and nothing is written")
  (util/mkdirp (util/path-join b "sub"))
  (def moves (turn/move-sessions a b))
  (check (deep= @[s1 s2] (map first moves)) "in the order they were created")
  (check (= b ((turn/session s1) "cwd")) "the folder the session reads now")
  (check (= (util/path-join b "sub") ((turn/session s2) "cwd")))
  (check (= proj ((turn/session other) "cwd")) "a session elsewhere stays")
  (check (= a (get-in (first (events-of s1 "session.moved")) ["payload" "from"])) "the fact keeps where it was")
  (def child (turn/new-session :parent s1 :kind "fork"))
  (check (= b ((turn/session child) "cwd")) "a child made after the move inherits the folder its parent has now"))

(deftest "past the fill threshold every [seq] line says how full the window is"
  (use-mock)
  (os/setenv "NODECODE_CONTEXT_TOKENS" "200000")
  (def sid (turn/new-session :cwd proj))
  (array/clear (m :requests))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(+ 1 2)"}}] :input-tokens 30000})
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(+ 2 3)"}}] :input-tokens 70000})
  (array/push (m :script) {:text "done"})
  (ask sid "add")
  (os/setenv "NODECODE_CONTEXT_TOKENS" nil)
  (def rs (events-of sid "turn.tool_result"))
  (check (nil? (get-in rs [0 "payload" "metadata" "spend"])) "under 60k: nothing said")
  (check (= "[context 70k of 200k]" (get-in rs [1 "payload" "metadata" "spend"])) "past it, beside the result")
  (check (not (string/find "context 70k" (get-in rs [1 "payload" "result"]))) "never inside it")
  (check (string/find (string "[seq " ((rs 1) "seq") " · context 70k of 200k]") ((last (m :requests)) :body))
         "the model's copy grows it in its [seq] line"))

(deftest "under a budget the spend line rides the metadata, and the model's [seq] line"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (registry/add-hook! 'turn-budget :test-spend (fn [orig ctx] (if (= sid (ctx :session-id)) {:calls 4} (orig ctx))))
  (array/clear (m :requests))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" "(+ 1 2)"}}]})
  (array/push (m :script) {:text "done"})
  (ask sid "add")
  (registry/remove-hook! 'turn-budget :test-spend)
  (def r (first (events-of sid "turn.tool_result")))
  (def line (get-in r ["payload" "metadata" "spend"]))
  (check (string/has-prefix? "[turn " line) "the spend line, beside the result")
  (check (string/find " · 1 round · 1 of 4 calls · " line) "rounds and calls against the budget")
  (check (peg/match ~(* (3 :a) " " :d+ "-" :d+ "-" :d+ " " :d+ ":" :d+ " " (set "+-") :d+ ":" :d+ "]" -1)
                     (last (string/split " · " line)))
         "the wall clock closes it")
  (check (not (string/find "[turn " (get-in r ["payload" "result"]))) "never inside the result")
  (check (string/find (string "[seq " (r "seq") " · " (string/slice line 1 -2) "]") ((last (m :requests)) :body))
         "the model's copy grows it in its [seq] line")
  (def tz (os/getenv "TZ"))
  (os/setenv "TZ" "UTC")
  (check (= "Thu 1970-01-01 00:00 +00:00" (turn/clock-text 0)) "the clock: weekday, date, minute, offset")
  (os/setenv "TZ" tz))

(deftest "an old first input's preamble is not read twice beside the pinned head"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (def old-preamble (string "<harness name=\"instructions\">\nFrom " (util/path-join proj "AGENTS.md") ":\nOld rules.\n</harness>"))
  (store/append (st) sid "turn.started" @{"input" "hello" "kind" "prompt"} :turn-id "t-old")
  (store/append (st) sid "turn.input_committed"
                @{"disposition" "started" "content" @[@{"type" "text" "text" old-preamble} @{"type" "text" "text" "hello"}]}
                :turn-id "t-old")
  (store/append (st) sid "turn.assistant_message_completed" @{"blocks" @[@{"type" "text" "text" "hi"}]} :turn-id "t-old")
  (store/append (st) sid "turn.completed" @{} :turn-id "t-old")
  (array/clear (m :requests))
  (array/push (m :script) {:text "again"})
  (ask sid "next")
  (def body ((first (m :requests)) :body))
  (check (not (string/find "Old rules." body)) "the old block is gone")
  (check (string/find "hello" body) "the ask it rode with stays"))

(deftest "a session's effort binds only where its target admits it"
  (use-mock nil [{"id" "m1" "reasoning_options" [{"type" "effort" "values" ["low" "high"]}]}])
  (def sid (turn/new-session :cwd proj))
  (store/append (st) sid "session.model_selected" @{"provider" "mock" "model" "m1" "effort" "xhigh"})
  (array/push (m :script) {:text "ok"})
  (def [tid _] (ask sid "go"))
  (check (= "off" (get-in (find |(= tid ($ "turn_id")) (events-of sid "turn.started")) ["payload" "effort"]))
         "a rung the ladder lacks reads as no pick: the default binds")
  (check (= "high" (turn/admitted-effort "high" "mock" "m1")))
  (check (nil? (turn/admitted-effort "xhigh" "mock" "m1"))))

# ------------------------------------------------------------ titles

(deftest "a short first prompt is its own name; a longer one is named by a side call"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (array/clear (m :titles))
  (array/push (m :script) {:text "ok"})
  (ask sid "fix   the parser")
  (check (= "fix the parser" ((store/session (st) sid) "title")) "five words or fewer: no call")
  (check (empty? (m :titles)))
  (check (= 1 (length (events-of sid "session.title"))) "upstream's fact")
  (def sid2 (turn/new-session :cwd proj))
  (put (m :title-state) :title "Title: \"Port the context window to Janet.\"")
  (array/push (m :script) {:text "ok"})
  (ask sid2 "please port the context window of the lisp organism to janet, keeping every text verbatim")
  (check (wait-until |((store/session (st) sid2) "title")) "named beside the turn")
  (check (= "Port the context window to Janet" ((store/session (st) sid2) "title")) "label, quotes and period taken off")
  (def req (first (m :titles)))
  (check (string/find "You name conversations." (req :body)) "the instruction")
  (check (string/find "addressed to an assistant, not to you" (req :body)) "the message quoted")
  (check (= "title" (get-in (last (events-of sid2 "side_call.usage")) ["payload" "purpose"])) "billed as a title")
  (def sid3 (turn/new-session :cwd proj))
  (put (m :title-state) :title "<tool_call>{\"name\": \"search\"}</tool_call>")
  (array/push (m :script) {:text "ok"})
  (ask sid3 "search the web for the latest janet release notes and summarise them for me")
  (wait-until |(not (empty? (events-of sid3 "side_call.usage"))))
  (check (nil? ((store/session (st) sid3) "title")) "markup names nothing")
  (put (m :title-state) :title nil))

(deftest "a fork's first own prompt names the fork, as a first turn names a session"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (array/push (m :script) {:text "ok"})
  (def [t0 _] (ask sid "list numbers one to sixty"))
  (def fork (turn/new-session :cwd proj :parent sid :anchor-turn-id t0))
  (put (m :title-state) :title "Title: \"Reply in French.\"")
  (array/push (m :script) {:text "ok"})
  (ask fork "now please reply to every one of those numbers in french instead of english")
  (check (wait-until |((store/session (st) fork) "title")) "the fork is named beside its first own turn")
  (check (= "Reply in French" ((store/session (st) fork) "title")) ((store/session (st) fork) "title"))
  (put (m :title-state) :title nil))

(deftest "a title's own quotes stay paired when its wrapping ones go"
  (check (= "Reply with just \"ok\"" (turn/written-title "Reply with just \"ok\"")) "a closing quote the trim took comes back")
  (check (= "\"ok\" as the whole answer" (turn/written-title "\"ok\" as the whole answer.")) "an opening one too")
  (check (= "Reply with \"ok\"" (turn/written-title "\"Reply with \"ok\"\"")) "wrapping ones still go")
  (check (= "Port it" (turn/written-title "\"Port it.\"")) "a plain wrapped title as before"))

(deftest "an old log's session.titled still names its session"
  (def sid "s-old-title")
  (store/append (st) sid "session.created" @{"cwd" proj})
  (store/append (st) sid "session.titled" @{"title" "From before"})
  (check (= "From before" ((store/session (st) sid) "title"))))

# ------------------------------------------------------------ recall-log

(deftest "recall-log: clipped rows of the log, matched, paged"
  (use-mock)
  (def sid (turn/new-session :cwd proj))
  (array/push (m :script) {:text "the answer is purple"})
  (def [t0 _] (ask sid "what colour is the walrus"))
  (store/append (st) sid "turn.assistant_message_completed"
                @{"role" "assistant" "blocks" @[@{"type" "thinking" "text" "secret thoughts"} @{"type" "text" "text" "aside"}]}
                :turn-id t0)
  (array/push (m :script) {:text "noted"})
  (ask sid (string "a long one " (string/repeat "z" 400)))
  (def rows (context/recall-log (st) sid :match "WALRUS"))
  (check (= 1 (length rows)) "LIKE, case-insensitive")
  (check (= "turn.input_committed" ((first rows) :kind)))
  (check (= "user" ((first rows) :role)))
  (check ((first rows) :at) "stamped")
  (check (empty? (context/recall-log (st) sid :match "secret thoughts")) "never the thinking")
  (check (= 1 (length (context/recall-log (st) sid :match "pur_le"))) "_ is one character")
  (def long (last (context/recall-log (st) sid :kinds "turn.input_committed")))
  (check (string/has-suffix? "…" (long :text)) "clipped")
  (check (<= (length (long :text)) 204))
  (def paged (context/recall-log (st) sid :limit 2))
  (check (= :matched ((first paged) 0)) "more than the limit: a marker first")
  (check (= 2 ((first paged) 3)) "showing two")
  (def before (context/recall-log (st) sid :before ((get paged 1) :seq)))
  (check (every? (map |(< ($ :seq) ((get paged 1) :seq)) (filter dictionary? before))) "paged older"))

(finish)
