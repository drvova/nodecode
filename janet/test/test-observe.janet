# test-observe.janet -- a session's timeline, the request bodies kept as
# deltas (and dropped past their cap), the activity read and its journal,
# the words a tool call is titled by, and the service and generation
# control routes.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/config)
(import /nodecode/turn)
(import /nodecode/gateway)
(import /nodecode/api)
(import /nodecode/observe)
(import /nodecode/delta)
(import /nodecode/activity)
(import /nodecode/usage)
(import /nodecode/paths)
(import /nodecode/git)
(import /nodecode/generations)
(import /nodecode/body-wire)
(import /test/mock)

(def home (scratch-home "observe"))
(def m (mock/start))
(mock-config home (m :url) "anthropic" {"workspace" {"captures" false} "cache_warming" {"mode" "off"}})
(config/invalidate)
(def store-path (util/path-join home "history.jsonl"))
(def st (store/open store-path))
(put organism/state :store st)
(usage/attach store-path st)
(observe/attach store-path st)

(defn get-route [target] (gateway/api "GET" target))
(defn raw [method target]
  (def q (string/find "?" target))
  (gateway/dispatch @{:method method :path (if q (string/slice target 0 q) target)
                      :query (if q (tabseq [kv :in (string/split "&" (string/slice target (inc q))) :let [[k v] (string/split "=" kv)]] k v) @{}) :headers @{} :body ""} true))

(deftest "a tool call is titled by what it did"
  (defn title [form] (activity/title (activity/tool-arguments-activity "eval" {"form" form})))
  (check (= "Searched 'foo'" (title "(sh \"rg -n foo src | head\")")))
  (check (= "Read x.janet (12-80)" (title "(sh \"sed -n 12,80p x.janet\")")))
  (check (= "Read 2 files" (title "(read-file \"a\") (read-file \"b\")")))
  (check (= "Wrote out.txt" (title "(sh \"echo hi > out.txt\")")))
  (check (= "Ran git status" (title "(sh \"git status\")")))
  (check (= "check the lanes" (title "# check the lanes\n(foo 1)")) "an unknown snippet is titled by its note")
  (check (= "Defined greet" (title "(defn greet [x] x)")))
  (check (= "Waited 2.5s" (title "(ev/sleep 2) (ev/sleep 0.5)")))
  (check (= :command ((activity/tool-arguments-activity "eval" {"form" "(sh \"ls $(pwd)\")"}) :family))
         "a command substitution is a command")
  (check (deep= @[[:read 2] [:edit 1]] (activity/step-families "eval" {"form" "(sh \"cat a b\") (edit \"c\" \"x\" \"y\")"}))))

(deftest "a delta rebuilds its body exactly"
  (math/seedrandom 7)
  (defn rnd [n] (string/from-bytes ;(seq [_ :range [0 n]] (+ 32 (math/floor (* 90 (math/random)))))))
  (def base (string (rnd 3000) "{\"messages\": [" (rnd 5000) "]}"))
  (each target [(string base (rnd 400))
                (string (string/slice base 0 1000) (rnd 50) (string/slice base 1200))
                (rnd 200) "" (string base base)]
    (check (= target (string (delta/apply (delta/encode base target) base))))
    (check (= target (string (delta/apply (delta/encode "" target) "")))))
  (def d (delta/encode base (string base "tail")))
  (check (< (length d) 40) (string "an appended round costs its tail: " (length d) " bytes"))
  (check (= "messages[2]" (observe/json-path-at "{\"system\": \"x\", \"messages\": [1, 2, 3]}" 34)))
  (check (= "system" (observe/json-path-at "{\"system\": \"x\", \"messages\": [1]}" 12))))

(array/push (m :script) {:tools [{:name "eval" :input {"form" "(os/dir \".\")"}}]})
(array/push (m :script) {:text "done"})
(def sid (turn/new-session :cwd home))
(def r (turn/submit sid (turn/content-of "look around")))
(turn/await-turn sid (r :turn_id) 20)
(def tid (r :turn_id))

(deftest "a round's request fact names its body, and the body is kept"
  (def reqs (filter |(= "turn.provider_request" ($ "type")) (store/session-events st sid)))
  (check (= 2 (length reqs)) "two rounds")
  (check (= 0 (get-in reqs [0 "payload" "provider-round"])))
  (check (= 1 (get-in reqs [1 "payload" "provider-round"])))
  (check (string? (get-in reqs [1 "payload" "body-sha256"])))
  (check (pos? (get-in reqs [1 "payload" "prefix-shared-bytes"])) "the second round repeats the first")
  (check (string? (get-in reqs [1 "payload" "prefix-diverged-in"])))
  (def resp (raw "GET" (string "/api/gateway/sessions/" sid "/request?turn=" tid "&round=1")))
  (check (= 200 (resp :status)))
  (check (= (get-in reqs [1 "payload" "body-sha256"]) (util/sha256-hex (resp :body))) "byte for byte")
  (check (= (string sid " " tid " 0") (get-in resp [:headers "x-previous"])) "kept against round zero")
  (check (get-in resp [:headers "x-shared-bytes"]))
  (check (= 404 ((raw "GET" (string "/api/gateway/sessions/" sid "/request?turn=" tid "&round=7")) :status)) "not kept"))

(deftest "the timeline: turns, calls and steps on the turn's clock"
  (def t (get-route (string "/api/gateway/sessions/" sid "/timeline")))
  (check (= sid (t "session_id")))
  (def turn0 (get-in t ["turns" 0]))
  (check (= "completed" (turn0 "status")))
  (check (= 1 (turn0 "number")))
  (check (= "look around" (turn0 "prompt")))
  (check (= 2 (length (turn0 "calls"))) "two model calls")
  (check (= 0 (get-in turn0 ["calls" 0 "round"])) "a call names the round it was")
  (check (= 1 (get-in turn0 ["calls" 1 "round"])))
  (check (= "Listed the folder" (get-in turn0 ["steps" 0 "title"])))
  (check (= "eval" (get-in turn0 ["steps" 0 "tool"])))
  (check (= 2 (get-in t ["totals" "calls"])))
  (check (= 1 (get-in t ["totals" "steps"]))))

(deftest "the activity read: families, spend, hours, calls"
  (def a (get-route "/api/gateway/activity?range=today"))
  (check (= "today" (a "range")))
  (check (= 1 (get-in a ["steps" "count"])))
  (check (= "list" (get-in a ["families" 0 "family"])))
  (check (= "Listed" (get-in a ["families" 0 "verb"])))
  (check (= 2 (get-in a ["spend" "rounds"])) "two rounds answered")
  (check (= "calls" (get-in a ["spend" "by"])) "unpriced rounds weigh by calls")
  (check (some |(= "list" ($ "family")) (get-in a ["spend" "parts"])))
  (check (some |($ "reply") (get-in a ["spend" "parts"])) "the last round wrote the reply")
  (check (= 1 (sum (mapcat identity (a "hours")))) "one asked turn")
  (check (= 2 (length (a "calls"))))
  (check (= "Listed the folder" (get-in a ["slowest" 0 "step"])))
  (check (= 0 (get-in a ["failed_turns" "count"]))))

(deftest "a failed turn and a retry are counted"
  (store/append st sid "turn.started" @{"input" "x"} :turn-id "tf")
  (store/append st sid "turn.provider_retry" @{"status" 529 "detail" "overloaded"} :turn-id "tf")
  (store/append st sid "turn.failed" @{"error" "boom"} :turn-id "tf")
  (def a (observe/activity-json "7d"))
  (check (= 1 (get-in a ["failed_turns" "count"])))
  (check (= "boom" (get-in a ["failed_turns" "latest" 0 "detail"])))
  (check (= 529 (get-in a ["retries" 0 "status"])))
  (check (= 2 (sum (mapcat identity (a "hours"))))))

(deftest "the activity journal replays to the same read, and is derived again without it"
  (def before (json/encode (observe/activity-json "all")))
  (def path (observe/activity-journal-path store-path))
  (check (util/file? path))
  (observe/attach-activity store-path st)
  (check (= before (json/encode (observe/activity-json "all"))) "replayed")
  # Windows removes no file another handle holds (the journal's own append
  # handle here): there it is emptied, which derives it again alike.
  (if (not-on-windows "the journal removed under its open handle"
                      "Windows removes no file another handle holds open; it is emptied instead")
    (spit path "")
    (os/rm path))
  (observe/attach-activity store-path st)
  (check (= before (json/encode (observe/activity-json "all"))) "derived from the log"))

(deftest "the bodies survive a restart, and the oldest chains go past the cap"
  (observe/attach-bodies store-path)
  (def [octets] (observe/kept-request-body sid tid 1))
  (check (string? octets) "read back after a restart")
  (each i (range 5) (observe/keep-request-body (string "s" i) "t" 0 (string/repeat (string "x" i) 3000) (* 1024 1024)))
  (check (= (string/repeat "x3" 3000) (get (observe/kept-request-body "s3" "t" 0) 0)) "kept along one chain")
  # Past the cap the oldest chain goes whole, as upstream's does.
  (observe/keep-request-body "s5" "t" 0 (string/repeat "x5" 3000) 9000)
  (def [bytes n] (observe/request-bodies-size))
  (check (<= bytes 9000) (string "within the cap: " bytes))
  (check (nil? (observe/kept-request-body sid tid 1)) "the oldest went")
  (observe/keep-request-body "s5" "t" 0 (string/repeat "x5" 3000) 9000)
  (check (= (string/repeat "x5" 3000) (get (observe/kept-request-body "s5" "t" 0) 0)) "a body kept under the cap stays")
  (observe/attach-bodies store-path)
  (check (= (string/repeat "x5" 3000) (get (observe/kept-request-body "s5" "t" 0) 0)) "and reads back"))

(deftest "sessions side by side: each body kept against its own session's last, and read back exactly"
  # Interleaved rounds once rebuilt each session's last body along its chain
  # from the file on every round; held bodies answer now, and what is no
  # longer held is still rebuilt exactly, from the file alone after a restart.
  (def sessions (seq [i :range [0 20]] (string "side-" i)))
  (def bodies-of @{})
  (math/seedrandom 11)
  (each round (range 6)
    (each s sessions
      (def prev (get bodies-of s ""))
      (def body (string prev "{\"round\": " round ", \"in\": \"" s "\", \"n\": " (math/floor (* 1e6 (math/random))) "}"))
      (put bodies-of s body)
      (observe/keep-request-body s "t" round body (* 64 1024 1024))))
  (defn all-read-back [why]
    (each s sessions
      (each round (range 6)
        (def [octets previous from] (observe/kept-request-body s "t" round))
        (def want (string/slice (bodies-of s) 0 (length octets)))
        (unless (and (= want octets) (or (zero? round) (= [s "t" (dec round)] from)))
          (check false (string why ": " s " round " round))))))
  (all-read-back "held")
  (check (= (bodies-of "side-7") (observe/last-request-body "side-7")) "a session's newest")
  (observe/attach-bodies store-path)
  (all-read-back "after a restart")
  (check true "every body read back"))

(deftest "a round's prefix diagnosis goes on from the last, and says what a whole scan says"
  (def json (string "{\"system\": \"be brief\", \"tools\": [1, 2], \"messages\": ["))
  (var body (string json "{\"a\": \"x\"}]}"))
  (each i (range 12)
    (def next-body (string (string/slice body 0 (- (length body) 2))
                           ", {\"turn\": " i ", \"text\": \"" (string/repeat "w" i) "\\\"q\"}]}"))
    (def edited (if (= i 6) (string/replace "be brief" "be BRIEF" next-body) next-body))
    (check (deep= (observe/request-prefix-diagnosis body edited)
                  (observe/request-prefix-diagnosis body edited "diag-session"))
           (string "round " i))
    (set body edited))
  (check (= "system" (get (observe/request-prefix-diagnosis "{\"system\": \"a\"}" "{\"system\": \"b\"}" "diag-session") 1))
         "another body starts the scan over"))

(deftest "the service route says how this organism runs"
  (def s (get-route "/api/gateway/service"))
  (check (= "serve" (s "runs")))
  (check (= true (get-in s ["stop" "able"])))
  (check (= false (get-in s ["restart" "able"])) "no `serve' here: nothing to run again")
  (check (string/find "cannot run itself again" (get-in s ["restart" "text"]))))

(deftest "a generation's plan, and a folder's edits kept or discarded"
  (def d (util/path-join (paths/cells-dir) "mine"))
  (git/ensure-repo d)
  (spit (util/path-join d "a.janet") "1")
  (git/commit-all d "one")
  (def g1 (generations/seal! "test"))
  (spit (util/path-join d "a.janet") "2")
  (git/commit-all d "two")
  (spit (util/path-join d "b.janet") "draft")
  (def p (get-route (string "/api/gateway/generations/plan?to=" (g1 "n"))))
  (check (= :null (p "refusal")))
  (check (= "mine" (get-in p ["edits" 0 "name"])) "the edits hold it")
  (check (string/find "once its uncommitted edits are kept or discarded" (get-in p ["lines" 0])))
  (def kept (gateway/api "POST" "/api/gateway/generations/edits" {"name" "mine" "action" "keep"}))
  (check (string/has-prefix? "Kept mine's uncommitted edits as " (kept "text")) (kept "text"))
  (spit (util/path-join d "c.janet") "draft")
  (def gone (gateway/api "POST" "/api/gateway/generations/edits" {"name" "mine" "action" "discard"}))
  (check (string/has-prefix? "Discarded 1 uncommitted edit in mine" (gone "text")) (gone "text"))
  (check (not (util/file? (util/path-join d "c.janet"))))
  (check (empty? ((get-route (string "/api/gateway/generations/plan?to=" (g1 "n"))) "edits")) "nothing holds it now"))

(deftest "the body wire: deltas to a relay that keeps bases, whole again on 412"
  # A relay stand-in: it keeps bodies by hash, rebuilds a delta against the
  # base it names, and answers 412 for a base it does not hold.
  (def kept @{})
  (def seen @[])
  (defn relay [req]
    (def h (req :headers))
    (def body (if (h "x-body-delta")
                (let [base (if (= "empty" (h "x-body-delta")) "" (kept (h "x-body-delta")))]
                  (when base (string (delta/apply (req :body) base))))
                (string (req :body))))
    (if (nil? body)
      {:status 412 :headers {"x-body-delta" "1"}}
      (do (check (or (nil? (h "x-body-sha256")) (= (h "x-body-sha256") (util/sha256-hex body))) "rebuilt to its hash")
        (array/push seen [(h "x-body-delta") body])
        (put kept (util/sha256-hex body) body)
        {:status 200 :headers {"x-body-delta" "1"}})))
  (def url "https://relay.example/v1/messages")
  (def b1 (string/repeat "{\"messages\": [1]}" 50))
  (def b2 (string b1 ", 2"))
  (body-wire/post {:url url :body b1 :headers {}} "S" relay)
  (check (nil? (get-in seen [0 0])) "the first body goes as it is: the endpoint has not said")
  (body-wire/post {:url url :body b2 :headers {}} "S" relay)
  (check (= (util/sha256-hex b1) (get-in seen [1 0])) "the next goes against the one before")
  (check (= b2 (get-in seen [1 1])))
  # The relay restarts: it holds no base, answers 412, the body goes whole.
  (table/clear kept)
  (body-wire/post {:url url :body (string b2 ", 3") :headers {}} "S" relay)
  (check (= "empty" (get-in seen [2 0])) "sent again against nothing")
  (check (= (string b2 ", 3") (get-in seen [2 1]))))

(finish)
