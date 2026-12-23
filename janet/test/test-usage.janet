# test-usage.janet -- request timings, usage rollups and turn spans as an
# append-only journal beside the log: what a turn records (the wait for the
# first token, the price), the usage read over a range and its text, the
# frequent models, the journal replayed and derived again, and the
# gateway's GET routes in a running organism.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/config)
(import /nodecode/turn)
(import /nodecode/usage)
(import /nodecode/restart)
(import /nodecode/ui/text)
(import /nodecode/update)
(import /nodecode/client)
(import /test/mock)

(def home (scratch-home "usage"))
(def m (mock/start))
(mock-config home (m :url) "anthropic")
(config/invalidate)
(def store-path (util/path-join home "history.jsonl"))
(def st (store/open store-path))
(put organism/state :store st)
(usage/attach store-path st)

(defn fact [sid tid type payload] (store/append st sid type payload :turn-id tid))

(def sid (turn/new-session :cwd "/work/project"))
(fact sid "t1" "turn.input_committed" @{"message" "\nFix the parser\nand the lexer" "disposition" "started"})
(fact sid "t1" "turn.started" @{"provider" "mock" "model" "m1"})
(fact sid "t1" "turn.provider_request" @{"provider" "mock" "model" "m1" "ttft-ms" 300 "stream-duration-ms" 1000})
(fact sid "t1" "turn.usage" @{"input-tokens" 1000 "cached-input-tokens" 3000 "cache-write-tokens" 0 "output-tokens" 500
                               "cost_known" true "cost_usd" 0.25 "model" "m1" "provider" "mock" "voided" false})
(fact sid "t1" "turn.completed" @{"rounds" 1})
(fact sid "t2" "turn.started" @{"provider" "mock" "model" "m1"})
(fact sid "t2" "turn.provider_retry" @{"provider" "mock" "model" "m1" "status" 529})
(fact sid "t2" "turn.failed" @{"error" "overloaded"})
(fact sid nil "side_call.usage" @{"input-tokens" 50 "output-tokens" 5 "model" "m2" "provider" "mock"})

(deftest "the usage read: totals, models, folders, waits"
  (def u (usage/usage-json "7d"))
  (def t (u "totals"))
  (check (= 2 (t "calls")) "a round and a side call")
  (check (= 0.25 (t "cost_usd")))
  (check (= 1 (t "unpriced")) "the side call has no price")
  (check (= 1 (t "sessions")))
  (check (= 2 (t "turns")))
  (check (= 1 (t "failed_turns")))
  (check (= (/ 3000 4050) (t "cached_share")) "3000 of the 4050 sent came from cache")
  (check (= 1 (get-in u ["side_calls" "calls"])))
  (check (= 7 (length (u "days"))) "a row a day")
  (def m1 (find |(= "m1" ($ "model")) (u "models")))
  (check (= 2 (m1 "attempts")) "one call, one failed attempt")
  (check (= 1 (m1 "failed")))
  (check (= 529 (get-in m1 ["statuses" 0 "status"])))
  (check (= 300 (m1 "wait_p50_ms")))
  (check (= 500 (m1 "speed")) "500 tokens written in a second")
  (check (= 300 (u "wait_p50_ms")))
  (check (= "/work/project" (get-in u ["folders" 0 "folder"])))
  (check (= sid (get-in u ["sessions" 0 "id"])))
  (check (= "Fix the parser" (get-in u ["sessions" 0 "title"])) "an untitled session by its first prompt"))

(deftest "the usage read as text"
  (def text (usage/headless-usage ""))
  (check (string/has-prefix? "Usage · these 7 days (since " text) text)
  (check (string/find "\nThese 7 days, $0.25 across 1 session.\n" text))
  (check (string/find "1 call was side work" text))
  (check (string/find "1 call has no price, so the spend is a floor." text))
  (check (string/find "1 of 2 turns failed." text))
  (check (string/find "m1" text))
  (check (= usage/range-refusal (usage/headless-usage "fortnight")))
  (check (string/find "/usage takes today, 7 days" usage/range-refusal) "it names what it takes")
  (each w ["7 days" "7  Days" "7" "week" "7d"] (check (= "7d" (usage/range-word w)) w))
  (each w ["30 days" "30" "month"] (check (= "30d" (usage/range-word w)) w))
  (check (string/find "\nAll told, $0.25 across 1 session." (usage/headless-usage "all"))))

(deftest "the frequent models rank by operator turns"
  (fact sid "t3" "turn.usage" @{"input-tokens" 1 "output-tokens" 1 "model" "m9" "provider" "mock"})
  (fact sid "t4" "turn.usage" @{"input-tokens" 1 "output-tokens" 1 "model" "m9" "provider" "mock"})
  (def ms ((usage/frequent-models-json) "models"))
  (check (= "m9" (get-in ms [0 "model"])))
  (check (= 2 (get-in ms [0 "turns"])))
  (check (= "m1" (get-in ms [1 "model"]))))

(deftest "the note a boot says is counted: a call and side work, of no session and no folder"
  (defn seen [] (def u (usage/usage-json "all"))
    [(get-in u ["totals" "calls"]) (get-in u ["side_calls" "calls"]) (get-in u ["totals" "sessions"])
     (length (u "folders")) (length (u "sessions"))])
  (def was (seen))
  (def listed (length (store/sessions st)))
  (check (= "Back on my feet, none the worse for the nap." (restart/say-note "You were gone a moment.")) "the note is said")
  (def now (seen))
  (check (= (inc (was 0)) (now 0)) (string/format "a model call more: %j %j" was now))
  (check (= (inc (was 1)) (now 1)) (string/format "a side call more: %j %j" was now))
  (check (deep= (tuple/slice was 2) (tuple/slice now 2)) (string/format "no session, no folder: %j %j" was now))
  (check (= listed (length (store/sessions st))) "and no session on the list")
  (check (= "note" (get-in (last (store/events-of-type st "side_call.usage")) ["payload" "purpose"]))))

(deftest "the journal replays to the same read, and is derived again without it"
  (def before (json/encode (usage/usage-json "all" 1800000000)))
  (def path (usage/journal-path store-path))
  (check (util/file? path))
  (check (string/find "\"t\":\"timing\"" (slurp path)))
  (usage/detach)
  (usage/attach store-path st)
  (check (= before (json/encode (usage/usage-json "all" 1800000000))) "replayed")
  (usage/detach)
  (os/rm path)
  (usage/attach store-path st)
  (check (= before (json/encode (usage/usage-json "all" 1800000000))) "derived from the log")
  (check (util/file? path) "and written again"))

(deftest "a line of the journal that is no row of it, or a torn one, is derived again from the log, and the journal is mended"
  (def path (usage/journal-path store-path))
  (def text (slurp path))
  (def heard (array/slice (st :listeners)))
  (def before (json/encode (usage/usage-json "7d")))
  (each line [`{"t":"rollup"}` `{"t":"rollup","key":[1,2]}` `{"t":"span"}` `{"t":"model"}` `{"t":"through"}` `{"pos":"x"}`
              `{"t":"timing","occurred_at":5}` "5" "[1]" `{"t":"roll`]
    (spit path (string text line "\n"))
    (def why (try (do (usage/attach store-path st) nil) ([e] (string e))))
    (check (nil? why) (string line ": " why))
    (check (= before (json/encode (usage/usage-json "7d"))) (string line " changes nothing the read says"))
    (check (not (string/find (string line "\n") (slurp path))) (string line " is gone")))
  (spit path "{\"t\":\"schema\",\"version\":1,\"sizes\":5}\n")
  (check (nil? (try (do (usage/attach store-path st) nil) ([e] (string e)))) "a header with no sizes")
  (check (= before (json/encode (usage/usage-json "7d"))))
  (put st :listeners heard))

(deftest "a turn that failed before it started counts among the turns its failure is counted in"
  (defn totals [] ((usage/usage-json "all") "totals"))
  (def was (totals))
  (def s (turn/new-session :cwd "/work/unstarted"))
  (fact s "t-unstarted" "turn.failed" @{"error" "config.jsonc does not parse"})
  (def now (totals))
  (check (= (inc (was "failed_turns")) (now "failed_turns")) (string/format "%j" now))
  (check (= (inc (was "turns")) (now "turns")) (string/format "%j" now)))

(deftest "a turn records its wait, its streaming time and its price"
  (array/push (m :script) {:text "a streamed answer in pieces" :chunk-delay 0.02 :input-tokens 120 :output-tokens 30})
  (def s (turn/new-session :cwd home))
  (def r (turn/submit s (turn/content-of "hi")))
  (turn/await-turn s (r :turn_id) 20)
  (def evs (store/session-events st s))
  (def req (find |(= "turn.provider_request" ($ "type")) evs))
  (check req "turn.provider_request is recorded")
  (check (and req (number? (get-in req ["payload" "ttft-ms"])) (>= (get-in req ["payload" "ttft-ms"]) 0)))
  (check (and req (pos? (get-in req ["payload" "stream-duration-ms"]))) "the deltas took time")
  (def u (find |(= "turn.usage" ($ "type")) evs))
  (check (= 0 (get-in u ["payload" "cache-write-tokens"])))
  (check (= false (get-in u ["payload" "cost_known"])) "a model with no price is no cost")
  (check (some |(= (r :turn_id) ($ :turn)) (values (usage/state :spans))) "the span is kept"))

(usage/detach)
(store/close st)

(deftest "the gateway serves the reads to the operator"
  (def sp (util/path-join home "serve.jsonl"))
  (def proc (os/spawn [;(bin) "serve" "--store" sp] :pe
                      (merge (os/environ) {"NODECODE_HOME" home "NODECODE_MODELS_CATALOG_URL" ""
                                           "NODECODE_ACCOUNT_URL" "http://127.0.0.1:1" :out :pipe :err :pipe})))
  (def port (serving-port sp))
  (check port "the organism serves")
  (when port
    (def [s1 u] (client/http-get port "/api/gateway/usage?range=today"))
    (check (= 200 s1))
    (check (= "today" (u "range")))
    (check (= 0 (get-in u ["totals" "calls"])))
    (def [s2 f] (client/http-get port "/api/gateway/models/frequent"))
    (check (and (= 200 s2) (deep= @[] (f "models"))))
    (def [s3 a] (client/http-get port "/api/gateway/account?fresh=1"))
    (check (and (= 200 s3) (= false (a "signed_in"))))
    (def [s4 rl] (client/http-get port "/api/gateway/release"))
    (check (and (= 200 s4) (= (update/version-label (built-version)) (rl "label"))))
    (def [s5 _] (client/http-get port "/api/gateway/usage" :token "wrong"))
    (check (= 401 s5) "a wrong token is refused"))
  (os/proc-kill proc true))

(deftest "folder tails read alike only where the folders are one"
  (check (deep= @["a/home/work" "b/home/work" "x/y"]
                (usage/folder-tails ["/tmp/a/home/work" "/tmp/b/home/work" "/x/y"]))
         (string/format "%q" (usage/folder-tails ["/tmp/a/home/work" "/tmp/b/home/work" "/x/y"])))
  (check (deep= @["home/work" "home/work"] (usage/folder-tails ["/a/home/work" "/a/home/work"])) "the same folder twice stays short")
  (check (deep= @["-"] (usage/folder-tails [nil])) "none is a dash"))

(deftest "the report's tables line up by columns, a wide-character title too"
  (def text (usage/report-text @{"sessions" @[@{"id" "a" "title" "日本語のセッション名前テスト漢字" "folder" "/h1/work" "ms" 1300 "cost_usd" 0.006}
                                             @{"id" "b" "title" "reply with the word ok" "folder" "/h1/work" "ms" 431 "cost_usd" 0.001}]}))
  (def rows (filter |(string/find "work" $) (string/split "\n" text)))
  (check (= 2 (length rows)) text)
  (def at (map |(text/display-width (string/slice $ 0 (string/find "h1/work" $))) rows))
  (check (= (at 0) (at 1)) (string "the folder column lines up: " (string/format "%q" at))))

(import /nodecode/tui/format)
(deftest "a share never reads 100% short of the whole, nor a spend $0.000"
  (check (= "74.1%" (format/share-percent (/ 3000 4050))) (format/share-percent (/ 3000 4050)))
  (check (= "99.99%" (format/share-percent 0.99999)) "short of the whole: never 100%")
  (check (= "100.00%" (format/share-percent 1)) "the whole")
  (check (= "99.85%" (format/share-percent 0.9985)) "two decimals at 99% and over, as the header reads")
  (check (= "-" (format/share-percent nil)))
  (check (= (format/format-cache-hit-percent 1 9999999) "99.99%") "the header's share: one fresh token keeps it under 100%")
  (check (= "<$0.001" (format/usd-text 0.0004)) "spent, under a tenth of a cent")
  (check (= "$0.000" (format/usd-text 0)) "nothing spent")
  (check (= "$0.004" (format/usd-text 0.004)))
  (check (= "$0.42" (format/usd-text 0.4213)))
  (check (= "$0.01" (format/usd-text 0.00996)) "a spend that rounds to a cent reads in cents, never $0.010")
  (check (= "$0.009" (format/usd-text 0.0094)) "under a cent once rounded: a tenth of one"))

(deftest "the usage read's cache share counts cache writes as input sent, as the header does"
  (def o (usage/sum-json @{:calls 2 :priced 0 :cost nil :input 8 :cached 8867 :write 2602 :output 1100 :sessions 1
                           :ms 0 :turns 0 :failed 0 :statuses @[]}))
  (check (= (/ 8867 (+ 8 8867 2602)) (o "cached_share")) (string/format "%j" (o "cached_share"))))

(deftest "the usage sentences say failed turns only when one failed"
  (defn said [failed] (usage/sentences @{"totals" @{"cost_usd" 0.004 "calls" 1 "sessions" 1 "turns" 1 "failed_turns" failed}}))
  (check (not (find |(string/find "failed" $) (said 0))) (string/format "%j" (said 0)))
  (check (index-of "1 of 1 turn failed." (said 1)) (string/format "%j" (said 1))))

(deftest "the usage's side work sentence names a /btw answer and a cache refresh among what it counts"
  (def said (find |(string/has-prefix? "1 call was side work" $)
                  (usage/sentences @{"range" "7d" "totals" @{"cost_usd" 0.01 "calls" 3}
                                     "side_calls" @{"calls" 1 "cost_usd" 0.000686}})))
  (check (= "1 call was side work (a /btw answer, a session's title, a note or a cache refresh), <$0.001." said) said))

(finish)
