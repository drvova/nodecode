# test-cell-qa.janet -- the qa cell: the page is counts only and matches its
# schema, a refused page keeps its nonce and cursor, the first look begins at
# consent, never / unanswered / NODECODE_QA ship nothing, an answer written
# since the start is named, the tool keeps a bounded note and never fails,
# notes leave only by hand.  Ported from the cells hub's tools/nodecode-qa
# tests.  Hermetic: the collector is a stub or a server on 127.0.0.1.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/registry)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/turn)
(import /nodecode/config)

(def home (scratch-home "cell-qa"))
(def base {"general" {"default_model" {"provider" "none" "model" "none"}}})
(write-config home base)
(def store-path (util/path-join home "history.jsonl"))
(def lock (store/try-own store-path))
(boot/start store-path)

(defn start-qa [&opt section]
  (write-config home (merge base (if section {"qa" section} {})))
  (config/invalidate)
  (if (get-in cells/state [:cells "qa"]) (cells/reload-cell "qa") (cells/install "qa")))

(defn cell-fn [sym]
  (def e (get-in cells/state [:cells "qa" :env sym]))
  (or (e :value) (get-in e [:ref 0])))
(defn settings [] (cell-fn 'settings))
(defn sender [] (cell-fn 'sender))
(defn refusal [f] (try (do (f) nil) ([e] (string e))))

(def posts @[])
(var answer true)
(defn stub-collector []
  (array/clear posts)
  (set answer true)
  (put (sender) :post (fn [url body]
                        (array/push posts [url body])
                        (if (= answer true) [true nil] [false answer]))))
(defn post-body [&opt i] (json/decode ((posts (or i (dec (length posts)))) 1)))

(def sid (turn/new-session :id "s1" :cwd home))
(defn fact [type payload] (store/append (organism/store) sid type payload :turn-id "t1"))

(defn record-a-week
  "A week of facts: two opus rounds and one gpt round, a retry and a
  failover, two eval results (one an error), a look, a failed turn."
  []
  (fact "turn.input_committed" @{"message" "please read /home/me/private.txt" "content" @[]})
  (fact "turn.usage" @{"provider" "anthropic" "model" "claude-opus-5" "input-tokens" 2000 "output-tokens" 600 "cached-input-tokens" 6000})
  (fact "turn.usage" @{"provider" "anthropic" "model" "claude-opus-5" "input-tokens" 1500 "output-tokens" 400 "cached-input-tokens" 6000})
  (fact "turn.usage" @{"provider" "openai" "model" "gpt-5" "input-tokens" 300 "output-tokens" 100})
  (fact "turn.provider_request" @{"provider" "anthropic" "model" "claude-opus-5" "ttft-ms" 800})
  (fact "turn.provider_request" @{"provider" "anthropic" "model" "claude-opus-5" "ttft-ms" 1200})
  (fact "turn.provider_request" @{"provider" "openai" "model" "gpt-5" "ttft-ms" -24})
  (fact "turn.provider_retry" @{"provider" "anthropic" "model" "claude-opus-5" "detail" "overloaded"})
  (fact "turn.provider_fallback" @{"from-provider" "anthropic" "from-model" "claude-opus-5" "provider" "openai" "model" "gpt-5"})
  (fact "turn.tool_result" @{"tool-name" "eval" "result" "the contents of /home/me/private.txt" "duration-ms" 10000})
  (fact "turn.tool_result" @{"tool-name" "eval" "result" "ERROR: no such file" "duration-ms" 4000})
  (fact "turn.tool_result" @{"tool-name" "look" "result" "an image" "duration-ms" 30})
  (fact "turn.failed" @{"error" "provider said private things"})
  (fact "turn.completed" @{}))

(defn page-now [&opt nonce]
  (((cell-fn 'page) ((cell-fn 'cursor)) (store/cursor (organism/store)) (or nonce "n")) 0))

(defn week-away? [line] (or (string/find "next page in 6d 23h" line) (string/find "next page in 7d 0h" line)))

(defn row-of [rows key value] (find |(= value ($ key)) rows))

# --- lifecycle --------------------------------------------------------------------

(deftest "qa loads with its tool, command and sender"
  (def rec (start-qa {"share" "weekly" "url" "https://collector.test/"}))
  (check (= :loaded (rec :status)) (string (rec :error)))
  (stub-collector)
  (check (get turn/tools "report_issue") "the tool is registered")
  (check (get-in cells/state [:commands "qa"]))
  (check (= "weekly" ((settings) :share)))
  (check (= "https://collector.test" ((settings) :url)) "the trailing slash is off")
  (check ((sender) :fiber) "the sender runs")
  (ev/sleep 0.1)
  (check (empty? posts) "and its first look sends nothing")
  (def snd (sender))
  (cells/unload-cell "qa")
  (check (nil? (get turn/tools "report_issue")) "stop unregisters the tool")
  (check (nil? (snd :fiber)) "and the sender is gone")
  (check (= :failed ((start-qa {"share" "sometimes"}) :status)) "share sometimes refuses the start")
  (def bad (start-qa {"url" "not a url at all"}))
  (check (string/find "the collector is a web address" (bad :error)))
  (check (nil? (get turn/tools "report_issue")) "and the refused start installed nothing")
  (check (nil? (get-in cells/state [:commands "qa"]))))

(deftest "never and unanswered run the local half only"
  (start-qa {"share" "never"})
  (check (get turn/tools "report_issue") "the tool is there whatever share says")
  (check (nil? ((sender) :fiber)) "no sender")
  (start-qa)
  (check (get turn/tools "report_issue"))
  (check (nil? ((settings) :share)) "unanswered")
  (check (nil? ((sender) :fiber)))
  (check (= ((cell-fn 'collector-root)) ((settings) :url)))
  (check (= :disabled ((start-qa {"enabled" false}) :status)))
  (check (nil? (get turn/tools "report_issue")) "vetoed: not even the tool"))

# --- the tool ------------------------------------------------------------------------

(defn call-tool [args]
  ((get-in turn/tools ["report_issue" :run]) args @{:session-id sid :turn-id "t9"}))

(deftest "report_issue keeps a bounded note and never fails"
  (start-qa {"share" "never"})
  ((cell-fn 'clear-notes))
  (check (string/find "noted" (call-tool @{"tool" "eval" "symptom" "timeout" "note" "(sh \"sleep 100\") never came back"})))
  (def ns ((cell-fn 'read-notes)))
  (check (= 1 (length ns)))
  (check (= "eval" ((first ns) "tool")))
  (check (= "timeout" ((first ns) "symptom")))
  (check (string/find "sleep 100" ((first ns) "note")))
  (check (string/has-prefix? "note-" ((first ns) "id")))
  (check (= sid ((first ns) "session")) "the note names its session here")
  (call-tool @{"tool" "look" "symptom" "other" "note" (string/repeat "x" 400)})
  (check (= 280 (length ((first ((cell-fn 'read-notes))) "note"))) "a long note is clipped")
  (call-tool @{"tool" "sh" "symptom" "refused"})
  (check (= "" ((first ((cell-fn 'read-notes))) "note")) "a note left out is empty")
  (for i 0 210 ((cell-fn 'keep-note) "eval" "other" (string "note " i)))
  (check (= 200 (length ((cell-fn 'read-notes)))) "the oldest past 200 are dropped")
  (check (= "note 209" ((first ((cell-fn 'read-notes))) "note")))
  (check (string/find "200 notes kept on this machine, 200 unpushed" ((cell-fn 'notes))))
  ((cell-fn 'clear-notes)))

(import /nodecode/crash)

(deftest "crashes: the crash log's marker lines, counted by class after the cursor"
  (start-qa {"share" "never"})
  (util/rm-rf (crash/log-path store-path))
  (crash/note store-path "before consent")
  ((cell-fn 'begin-cursor))
  (crash/note store-path "boom")
  (crash/note store-path {:provider-error "HTTP 500"})
  (try (crash/guarding store-path |(error :stopped)) ([e] (check (= :stopped e) "the guard raises on")))
  (def [pg offset] ((cell-fn 'page) ((cell-fn 'cursor)) ((cell-fn 'log-head)) "n"))
  (check (deep= @{"string" 1 "provider-error" 1 "stopped" 1} (pg "crashes")) (string/format "%j" (pg "crashes")))
  (check (= offset (os/stat (crash/log-path store-path) :size)) "the cursor moves to the log's end")
  (check (string/find "in fiber main: boom" (slurp (crash/log-path store-path))))
  (def [again] ((cell-fn 'page) (merge ((cell-fn 'cursor)) {"stdio_offset" offset}) ((cell-fn 'log-head)) "n"))
  (check (empty? (again "crashes")) "a page counts what came after the last"))

(deftest "report_issue is held to the shape it advertises"
  (start-qa {"share" "never"})
  ((cell-fn 'clear-notes))
  (each [args needle] [[@{"symptom" "timeout"} "tool must be present"]
                       [@{"tool" "eval"} "symptom must be present"]
                       [@{"tool" "eval" "symptom" "meh"} "one of timeout"]
                       [@{"tool" "eval" "symptom" "timeout" "note" 7} "note must be a non-empty string"]]
    (def r (call-tool args))
    (check (and (indexed? r) (r 1)) "refused as an error result")
    (check (string/find "contract_refused" (r 0)))
    (check (string/find needle (r 0)) needle))
  (check (empty? ((cell-fn 'read-notes))) "nothing refused was kept")
  (check (deep= ["tool" "symptom"] (get-in turn/tools ["report_issue" :spec "input_schema" "required"]))))

# --- the notes leave by hand ------------------------------------------------------------

(deftest "notes leave only by hand and without their session"
  (start-qa {"share" "weekly" "url" "https://collector.test"})
  (stub-collector)
  ((cell-fn 'clear-notes))
  ((cell-fn 'keep-note) "eval" "timeout" "the snippet never came back" @{:session-id sid :turn-id "t1"})
  (check (string/find "only from /qa" (refusal |((cell-fn 'push-notes)))))
  (check (empty? posts))
  (check (string/find "pushed 1 note to https://collector.test/api/qa/notes" (cells/run-command "qa" "push" sid)))
  (check (= "https://collector.test/api/qa/notes" ((first posts) 0)))
  (def body (post-body))
  (check (= "nodecode/notes/1" (body "report")))
  (def n ((body "notes") 0))
  (check (= 1 (length (body "notes"))))
  (check (= "the snippet never came back" (n "note")))
  (check (= "eval" (n "tool")))
  (check (nil? (n "session")) "no session id rides")
  (check (nil? (n "at")) "no time rides")
  (check (nil? (n "id")) "no id rides")
  (check ((cell-fn 'pushed?) (first ((cell-fn 'read-notes)))) "marked")
  (check (string/find "1 note kept on this machine, 0 unpushed" ((cell-fn 'notes))))
  (def again (cells/run-command "qa" "push" sid))
  (check (string/find "no unpushed notes" again) "pushed once")
  (check (string/find "report_issue" again) "and says where a note comes from")
  (check (= 1 (length posts)))
  (check (not (string/find "never came back" (json/encode (page-now)))) "the weekly page never carries the text")
  (check (string/find "cleared 1 note" (cells/run-command "qa" "clear" sid)))
  (check (empty? ((cell-fn 'read-notes)))))

# --- /qa --------------------------------------------------------------------------------

(deftest "show prints the page as it would go"
  (start-qa {"share" "weekly" "url" "https://collector.test"})
  (stub-collector)
  ((cell-fn 'begin-cursor))
  (record-a-week)
  (def lines (string/split "\n" ((cell-fn 'show))))
  (check (= 2 (length lines)) "the line, then the page")
  (check (string/find "as it would go to https://collector.test/api/qa" (lines 0)))
  (def pg (json/decode (lines 1)))
  (check (= "nodecode/weekly/1" (pg "report")))
  (check (= 32 (length (pg "nonce"))))
  (check (= 2 (length (pg "rounds"))))
  (check (string/find (string (length (lines 1)) " bytes") (lines 0)))
  (def [line dialog] ((cell-fn 'run-slash) "" sid))
  (check (string/find "sharing weekly with https://collector.test, next page in " line))
  (check (week-away? line) "the next page is a week away")
  (check (string/find "the next page" ((cell-fn 'run-slash) "show" sid)))
  (check (= "/qa has no choice named “bogus”: it takes show, send, notes, push or clear." (get (protect ((cell-fn 'run-slash) "bogus" sid)) 1)) "raised, so the line is kept")
  (check (= "/qa show takes nothing after it (not “x”)" (get (protect ((cell-fn 'run-slash) "show x" sid)) 1)))
  (check (= "/qa send takes nothing after it (not “later”)" (get (protect ((cell-fn 'run-slash) "send later" sid)) 1)) "nor is a page sent")
  (check (string/find "the next page" ((cell-fn 'run-slash) "SHOW" sid)) "in any case")
  (check (deep= @["/qa show" "/qa send" "/qa notes" "/qa push" "/qa clear"] (map |($ :line) (dialog :rows))))
  (check (empty? posts) "show and status send nothing"))

# --- the page -------------------------------------------------------------------------------

(deftest "the page is counts only"
  (start-qa {"share" "never"})
  ((cell-fn 'clear-notes))
  ((cell-fn 'begin-cursor))
  (record-a-week)
  ((cell-fn 'keep-note) "eval" "timeout" "the snippet (sh \"sleep 100\") never came back")
  (def pg (page-now "abc"))
  (def body (json/encode pg))
  (check (= "nodecode/weekly/1" (pg "report")))
  (check (= "abc" (pg "nonce")))
  (check (= organism/version (pg "version")))
  (def rounds (pg "rounds"))
  (check (= 2 (length rounds)) "one lane per provider and model")
  (def opus (row-of rounds "model" "claude-opus-5"))
  (check (= 2 (opus "requests")))
  (check (= 1 (opus "retries")))
  (check (= 1 (opus "fallbacks")))
  (check (= 4000 (opus "input_tokens")) "3500 to the nearest thousand")
  (check (= 1000 (opus "output_tokens")))
  (check (= 12000 (opus "cached_tokens")))
  (check (= 1200 (opus "ttft_ms")) "the upper median of 800 and 1200")
  (def gpt (row-of rounds "model" "gpt-5"))
  (check (= 1 (gpt "requests")))
  (check (= 0 (gpt "input_tokens")) "300 rounds to nothing")
  (check (nil? (gpt "ttft_ms")) "a negative wait stays off the page")
  (check (= 1 (get-in pg ["turns" "completed"])))
  (check (= 0 (get-in pg ["turns" "cancelled"])))
  (check (= 1 (get-in pg ["turns" "failed" "error"])) "the failure class")
  (def ev (row-of (pg "tools") "tool" "eval"))
  (check (= 2 (length (pg "tools"))))
  (check (= 2 (ev "calls")))
  (check (= 1 (ev "errors")) "the ERROR: result counted")
  (check (= 10000 (ev "duration_ms")))
  (check (= 1 (length (pg "issues"))))
  (check (deep= @{"tool" "eval" "symptom" "timeout" "count" 1} ((pg "issues") 0)))
  (check (dictionary? (pg "crashes")))
  (check (not (string/find "private" body)) "no prompt, no result text, no detail")
  (check (not (string/find "/home/" body)) "no path")
  (check (not (string/find "sleep 100" body)) "the note's text never rides the page")
  (check (not (string/find "overloaded" body)) "no retry detail")
  (check (not (string/find "\"s1\"" body)) "no session id")
  ((cell-fn 'clear-notes)))

(deftest "the page matches the checked-in schema"
  (start-qa {"share" "never"})
  ((cell-fn 'begin-cursor))
  (record-a-week)
  ((cell-fn 'keep-note) "eval" "timeout" "x")
  (def schema (json/decode (slurp (util/path-join home "cells" "qa" "report.schema.json"))))
  (def pg (page-now))
  (defn walk [node object path]
    (def declared (keys (or (node "properties") {})))
    (each k (keys object)
      (check (index-of k declared) (string path ": " k " is declared")))
    (each k (or (node "required") [])
      (check (not (nil? (object k))) (string path ": " k " is present")))
    (eachp [k v] object
      (def sub (get-in node ["properties" k]))
      (cond
        (and sub (dictionary? v) (sub "properties")) (walk sub v (string path "." k))
        (and sub (indexed? v) (not (empty? v)) (sub "items")) (walk (sub "items") (v 0) (string path "." k "[]")))))
  (walk schema pg "page")
  (check (= (schema "title") (pg "report")))
  ((cell-fn 'clear-notes)))

# --- the post ---------------------------------------------------------------------------------

(deftest "a refused page keeps its nonce and cursor"
  (start-qa {"share" "weekly" "url" "https://collector.test"})
  (stub-collector)
  ((cell-fn 'begin-cursor))
  (def before (((cell-fn 'cursor)) "position"))
  (record-a-week)
  (set answer "HTTP 503")
  (check (string/find "did not take the page: HTTP 503" (refusal |((cell-fn 'send)))))
  (check (= "HTTP 503" ((sender) :last-error)))
  (check (= 1 (length posts)))
  (check (((cell-fn 'cursor)) "nonce") "the nonce is kept for the retry")
  (check (= before (((cell-fn 'cursor)) "position")) "the cursor did not move")
  (check (string/find "last refused: HTTP 503" ((cell-fn 'status-line))))
  (set answer true)
  (check (string/find "sent the page" ((cell-fn 'send))))
  (check (= 2 (length posts)))
  (check (= "https://collector.test/api/qa" ((posts 0) 0)))
  (check (= ((post-body 0) "nonce") ((post-body 1) "nonce")) "the retry resends the same page")
  (check (= 2 ((row-of ((post-body 0) "rounds") "model" "claude-opus-5") "requests")))
  (def c ((cell-fn 'cursor)))
  (check (nil? (c "nonce")) "the nonce is spent")
  (check (= (store/cursor (organism/store)) (c "position")))
  (check (= ((post-body 1) "until") (c "since")) "the cursor starts where the page sent ends")
  (check (nil? ((sender) :last-error)))
  (check (empty? ((page-now) "rounds")) "the next page is empty")
  (check (week-away? ((cell-fn 'status-line))) "the next page is a week away"))

(deftest "the first look begins at consent and sends nothing"
  (start-qa {"share" "never"})
  (store/state-put (organism/store) "qa" "cursor" nil)
  (record-a-week)
  (start-qa {"share" "weekly" "url" "https://collector.test"})
  (stub-collector)
  (ev/sleep 0.1)
  ((cell-fn 'look))
  (check (empty? posts) "nothing goes at the first look")
  (check (= (store/cursor (organism/store)) (((cell-fn 'cursor)) "position")))
  (def due ((cell-fn 'seconds-until-due)))
  (check (and (< 0 due) (<= due (* 7 86400))))
  (check (empty? ((page-now) "rounds")))
  (check (empty? ((page-now) "tools")))
  # the week passes: the look sends
  ((cell-fn 'write-row) "cursor" (merge ((cell-fn 'cursor)) {"last_sent" "2020-01-01T00:00:00.000Z"}))
  (check (zero? ((cell-fn 'seconds-until-due))))
  ((cell-fn 'look))
  (check (= 1 (length posts)) "the page went")
  (check (= 32 (length ((post-body) "nonce"))))
  (check (pos? ((cell-fn 'seconds-until-due))) "and the next is a period away"))

(deftest "never, unanswered and the environment ship nothing"
  (record-a-week)
  (start-qa {"share" "never"})
  (stub-collector)
  (check (string/find "not sharing" (refusal |((cell-fn 'send)))))
  ((cell-fn 'look))
  (check (string/find "not sharing" ((cell-fn 'status-line))))
  (start-qa)
  (stub-collector)
  (check (string/find "not answered" (refusal |((cell-fn 'send)))))
  (check (string/find "not answered" ((cell-fn 'status-line))))
  (check (string/find "qa.share in config.jsonc" ((cell-fn 'status-line))) "names where it is answered")
  (os/setenv "NODECODE_QA" "0")
  (start-qa {"share" "weekly"})
  (stub-collector)
  (os/setenv "NODECODE_QA" nil)
  (check (nil? ((sender) :fiber)) "no sender")
  (check (string/find "NODECODE_QA" (refusal |((cell-fn 'send)))))
  (check (string/find "off by NODECODE_QA" ((cell-fn 'status-line))))
  ((cell-fn 'keep-note) "eval" "timeout" "x")
  (check (string/find "NODECODE_QA" (refusal |((cell-fn 'push-notes) true))))
  (check (empty? posts))
  (each [v expected] [["0" true] ["off" true] ["never" true] ["FALSE" true] ["" false] ["1" false] ["weekly" false]]
    (check (= expected ((cell-fn 'env-off?) v)) (string "NODECODE_QA=" v)))
  ((cell-fn 'clear-notes)))

(deftest "an answer written since the start is named and ships nothing"
  (start-qa)
  (stub-collector)
  (write-config home (merge base {"qa" {"share" "weekly"}}))
  (config/invalidate)
  (check (string/find "qa.share is weekly in config.jsonc, but this cell started unanswered" ((cell-fn 'status-line))))
  (check (not (string/find "not answered" ((cell-fn 'status-line)))))
  (check (string/find "restart" (refusal |((cell-fn 'send)))))
  (start-qa {"share" "weekly"})
  (stub-collector)
  (write-config home (merge base {"qa" {"share" "never"}}))
  (config/invalidate)
  (check (string/find "qa.share is never in config.jsonc, but this cell started on weekly" (refusal |((cell-fn 'send)))) "a later never wins")
  (write-config home (merge base {"qa" {"share" "weekly"}}))
  (config/invalidate)
  (check (nil? ((cell-fn 'pending-answer))) "the same answer waits on nothing")
  (check (empty? posts)))

(deftest "a refusal names what the collector said"
  (def answers @[[400 `{"error":"rounds.0.ttft_ms: Invalid input"}`] [502 "<html>bad gateway</html>"] [204 ""]])
  (def server (net/server "127.0.0.1" 0
                          (fn [stream]
                            (defer (net/close stream)
                              (ev/read stream 65536)
                              (def [status body] (first answers))
                              (array/remove answers 0)
                              (net/write stream (string "HTTP/1.1 " status " X\r\ncontent-length: " (length body)
                                                        "\r\nconnection: close\r\n\r\n" body))))))
  (def [_ port] (net/localname server))
  (def url (string "http://127.0.0.1:" port "/api/qa"))
  (def post (cell-fn 'post-json))
  (check (deep= [false "HTTP 400: rounds.0.ttft_ms: Invalid input"] (post url "{}")) "the status and the collector's sentence")
  (check (deep= [false "HTTP 502"] (post url "{}")) "a body with no sentence, the status alone")
  (check (deep= [true nil] (post url "{}")) "a 204 is taken")
  (net/close server))

(finish)
