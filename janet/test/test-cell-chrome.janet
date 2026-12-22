# test-cell-chrome.janet -- the chrome cell: the formatters over a fixture,
# the HTTP bridge against a fake extension, the relay a second process
# uses, the model-facing surface, /chrome, and -- where a Chromium is
# installed -- the vendored extension itself driving a real headless one.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's tools/nodecode-chrome/test (MIT,
# nodecode-ai/cells).  As upstream, every bridge here is a real server on an
# ephemeral port and a fiber plays the extension's poll loop (GET /next, run
# the handler, POST /result), so the wire contract the vendored extension
# depends on is proved byte for byte.  test/fixtures/chrome-snapshot.json is
# upstream's fixtures/snapshot.json.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/http)
(import /nodecode/store)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/paths)
(import /test/stub-http)

(def home (scratch-home "cell-chrome"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}
                    "chrome" {"enabled" false}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

(def cell (cells/install "chrome"))
(defn env
  "The cell's environment, reloading it idle after a test unloaded it."
  []
  (or (get-in cells/state [:cells "chrome" :env])
      (do (config/set-in! ["chrome"] nil)
        (config/set-in! ["chrome"] {"enabled" false})
        (cells/reload-cell "chrome")
        (get-in cells/state [:cells "chrome" :env]))))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn cell-var [name] (get (env) (symbol name)))
(defn var-value [name] (get-in (cell-var name) [:ref 0]))
(defn set-var [name v] (put-in (cell-var name) [:ref 0] v))
(defn has? [text needle] (and (bytes? text) (string/find needle text)))
(defn ch [name & args] ((cell-fn name) ;args))

(defn raised
  "The error F raises, as text, or nil."
  [f]
  (try (do (f) nil) ([e] (string e))))

(defn free-port []
  (def s (net/listen "127.0.0.1" "0"))
  (def [_ p] (net/localname s))
  (net/close s)
  p)

(defn port-open? [port]
  (try (do (net/close (net/connect "127.0.0.1" (string port))) true) ([_] false)))

(def fake-origin "chrome-extension://abcdefghijklmnopabcdefghijklmnop")

(defn bridge-http
  "[STATUS BODY-OBJECT HEADERS] of one request to the bridge on PORT."
  [port method path &named origin body raw headers secret timeout]
  (def hs @{})
  (when origin (put hs "origin" origin))
  (when secret (put hs "authorization" (string "Bearer " secret)))
  (when (or body raw) (put hs "content-type" "application/json"))
  (eachp [k v] (or headers {}) (put hs k v))
  (def r (http/request {:method method :url (string "http://127.0.0.1:" port path) :headers hs
                        :body (or raw (when body (json/encode body))) :timeout (or timeout 10)}))
  [(r :status) (try (json/decode (r :body)) ([_] nil)) (r :headers)])

(defn start-fake-extension
  "A fiber playing the extension: poll /next, run (HANDLER COMMAND) => [OK
  VALUE], post /result.  Returns a stop thunk that ends the loop at its
  next poll."
  [port handler &named origin name instance secret]
  (def live (var-value "bridge"))
  (def origin (or origin (and (dictionary? live) (live :extension-origin)) fake-origin))
  (def secret (or secret (and (dictionary? live) (live :secret))))
  (def name (or name "Nodecode Chrome Connector fake"))
  (var stop false)
  (ev/go (fn []
           (while (not stop)
             (try
               (let [[status payload] (bridge-http port "GET"
                                                   (string "/next?name=" (string/replace-all " " "%20" name)
                                                           (if instance (string "&instance=" instance) ""))
                                                   :origin origin :secret secret :timeout 40)]
                 (when (and (= 200 status) (= "command" (get payload "type")))
                   (def command (payload "command"))
                   (def [ok value] (handler command))
                   (bridge-http port "POST" "/result" :origin origin :secret secret
                                :body (merge {"id" (command "id") "ok" (truthy? ok)}
                                             (if ok {"result" (if (nil? value) :null value)} {"error" value})))))
               ([_] (ev/sleep 0.05))))))
  (fn [] (set stop true)))

(defn with-fake [port handler f &named instance name secret origin]
  (def stop (start-fake-extension port handler :instance instance :name name :secret secret :origin origin))
  (defer (stop) (f)))

(defn with-bridge
  "Run (F PORT BRIDGE) with a real bridge on an ephemeral port, as the cell's
  live bridge too; stopped after."
  [f &named version]
  (def port (free-port))
  (def b (ch "start-bridge" {:port port :version (or version "0.15.46")}))
  (set-var "bridge" b)
  (defer (do (ch "stop-bridge" b) (set-var "bridge" nil))
    (f port b)))

(defn with-cell-vars
  "Run F with the cell vars named in PAIRS set, restored after."
  [pairs f]
  (def saved (seq [[k _] :in pairs] [k (var-value k)]))
  (each [k v] pairs (set-var k v))
  (defer (each [k v] saved (set-var k v)) (f)))

(defn echo-handler [command] [true {"action" (command "action") "params" (command "params")}])

(defn fixture []
  (json/decode (slurp "test/fixtures/chrome-snapshot.json")))

(defn with-mode [snapshot mode] (merge snapshot {"mode" mode}))

# ------------------------------------------------------------- formats

(deftest "chrome: format-snapshot ports every section"
  (def text (ch "format-snapshot" (fixture)))
  (check (string/has-prefix? "# Chrome snapshot (auto)" text))
  (each needle ["viewport=1440x900 scroll=0,480" "focused: el-4 textbox Add a comment" "## Hints"
                "## Changed since last snapshot" "- text changed" "- focus:  -> el-4"
                "- added el-7 checkbox Viewed" "- updated el-3 Squash and merge"
                "## Matches for \"merge button\"" "- el-2 button Merge pull request @ 842,512 168x32"
                "- el-40 region Merge box headings=Merge" "- el-52 text 2 approvals @ 1,2 3x4"
                "## Layout / context" "- el-41 form Leave a comment @ 100,680 1000x200"
                "actions: el-2 Merge pull request; el-3 disabled Squash and merge" "## Forms"
                "- el-8 textbox required invalid Password value=[redacted] @ 120,900 300x32"
                "value=Looks \"good\" to me" "- el-5 submit/action Comment @ 760,800 90x32"
                "## Visible actions" "- el-2 button Merge pull request in el-40 Merge box @ 842,512 168x32"
                "- el-3 button [disabled] Squash and merge" "- el-5 button [occluded-by-div] Comment"
                "- ... 9 more; retry with :max-elements or :mode :interactive" "## Text snippets"
                "- el-51 This PR makes the port probe deterministic. It also removes a sleep."
                "- ... page text truncated" "Tip: (chrome/snapshot :query"]
    (check (has? text needle) needle))
  (check (not (has? text "## Page map")) "page map only in pageMap mode")
  (check (< (length text) 6000)))

(deftest "chrome: format-snapshot modes select sections"
  (def snapshot (fixture))
  (def interactive (ch "format-snapshot" (with-mode snapshot "interactive")))
  (check (not (has? interactive "## Text snippets")))
  (check (not (has? interactive "more; retry")) "interactive shows up to 60 elements")
  (def page-map (ch "format-snapshot" (with-mode snapshot "pageMap")))
  (check (has? page-map "## Page map"))
  (check (has? page-map "- el-40 region: Merge box"))
  (check (has? page-map "  - el-2 button Merge pull request"))
  (check (has? page-map "- el-60 h1 Fix flaky bridge test #42"))
  (check (not (has? page-map "## Visible actions")))
  (def changes (ch "format-snapshot" (with-mode snapshot "changes")))
  (check (has? changes "## Changed since last snapshot"))
  (check (not (has? changes "## Layout")))
  (def full (ch "format-snapshot" (with-mode snapshot "full") 7000))
  (check (string/has-prefix? "{" full) "full mode is JSON")
  (check (has? full "\"elements\": [") "pretty-printed")
  (check (not (has? (ch "format-snapshot" (merge snapshot {"diff" {"firstSnapshot" true}})) "## Changed"))))

(deftest "chrome: formats clip and tolerate shape drift"
  (def clipped (ch "format-snapshot" (fixture) 500))
  (check (<= (length clipped) 620))
  (check (has? clipped "[truncated"))
  (check (has? clipped "raise :limit"))
  (check (has? (ch "format-snapshot" @{"title" "x" "mode" "auto" "novelKey" 1
                                       "elements" @[@{"uid" "el-9" "future" true}]})
               "- el-9 element  @ ?") "unknown keys are ignored")
  (check (= "null" (ch "format-snapshot" nil)) "a non-object falls back to JSON")
  (check (= "\"text\"" (ch "format-snapshot" "text"))))

(deftest "chrome: inspect, tabs and the action summary"
  (def inspect @{"target" @{"uid" "el-2" "role" "button" "label" "Merge pull request" "selector" "button.merge"
                            "rect" @{"x" 1 "y" 2 "width" 3 "height" 4}}
                 "clickSuggestion" @{"uid" "el-2" "x" 2.5 "y" 4}
                 "nearbyText" @[@{"uid" "el-50" "text" "2 approvals"}]
                 "formContext" @{"fields" @[@{"uid" "el-4" "role" "textbox" "label" "Comment" "value" "hi"}]
                                 "actions" @[@{"uid" "el-5" "label" "Comment"}]}
                 "nearbyActions" @[@{"uid" "el-3" "role" "button" "label" "Squash" "disabled" true}]
                 "ancestors" @[@{"uid" "el-40" "tag" "section" "label" "Merge box"}]})
  (def text (ch "format-inspect" inspect))
  (check (string/has-prefix? "# Chrome inspect el-2" text))
  (each needle ["button Merge pull request" "selector: button.merge"
                "suggested click: (chrome/click \"el-2\") or :x 2.5 :y 4" "- el-4 textbox Comment value=hi"
                "- el-5 action Comment" "- el-3 button [disabled] Squash @ ?" "- el-40 section Merge box"]
    (check (has? text needle) needle))
  (def tabs @[@{"id" 7 "active" true "title" "Pull Request #42" "url" "https://x/42" "group" @{"title" "Nodecode: s-1"}}
              @{"id" 9 "active" false "title" "" "url" "about:blank"}])
  (def tabs-text (ch "format-tabs" tabs))
  (check (has? tabs-text "- 7* [Nodecode: s-1] Pull Request #42  https://x/42"))
  (check (has? tabs-text "- 9 (untitled)  about:blank"))
  (check (= "(no tabs)" (ch "format-tabs" @[])))
  (def result @{"input" "chrome" "pageMutated" false "elementVisible" false
                "occludedBy" @{"tag" "div" "id" "toast"} "valueMatches" false})
  (def summary (ch "summarize-action" result))
  (each needle ["no coarse DOM change detected" "element NOT visible" "occluded by <div#toast>" "input value did not stick"]
    (check (has? summary needle) needle))
  (check (nil? (ch "summarize-action" @{"input" "chrome" "x" 1})))
  (check (= "page-level events, not trusted input (hidden page)"
            (ch "summarize-action" @{"input" "dom" "reason" "hidden page"})))
  (check (= "Clicked el-2" (ch "format-action" "Clicked" "el-2" @{"input" "chrome"})))
  (def with-snapshot (ch "format-action" "Clicked" "el-2" @{"result" result "snapshot" @{"title" "After" "mode" "auto"}}))
  (check (string/has-prefix? "Clicked el-2 - no coarse DOM change" with-snapshot))
  (check (has? with-snapshot "# Chrome snapshot (auto)"))
  (check (has? with-snapshot "After")))

# ------------------------------------------------------------- the bridge

(deftest "chrome: bridge status answers while idle"
  (with-bridge
    (fn [port b]
      (def [status body] (bridge-http port "GET" "/status"))
      (check (= 200 status))
      (check (= "0.15.46" (body "version")))
      (check (= false (body "connected")) "an idle bridge is not connected")
      (check (= 0 (body "queuedCommands")))
      (check (= (ch "bridge-url" b) (body "url"))))))

(deftest "chrome: the long poll delivers a command with the version"
  (with-bridge
    (fn [port b]
      (with-fake port echo-handler
        (fn []
          (def result (ch "bridge-send" b "tab.version" @{"x" 1} :timeout 10))
          (check (= "tab.version" (result "action")))
          (check (= 1 (get-in result ["params" "x"])))
          (check (empty? (b :pending)))
          (check (empty? (b :queue)))
          (check (ch "bridge-connected?" b) "a poll marks the bridge connected")
          (check (= "Nodecode Chrome Connector fake" (b :client-name)))))
      (with-cell-vars [["long-poll-seconds" 0.2]]
        (fn []
          (def [status body headers] (bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20probe"
                                                  :origin fake-origin :secret (b :secret)))
          (check (= 200 status))
          (check (= "none" (body "type")))
          (check (= "0.15.46" (body "expectedExtensionVersion")))
          (check (= "0.15.46" (headers "x-pi-chrome-version")))
          (check (= fake-origin (headers "access-control-allow-origin")))
          (check (= "x-pi-chrome-version" (headers "access-control-expose-headers")))
          (check (= "origin" (headers "vary"))))))))

(deftest "chrome: the bridge refuses foreign origins"
  (with-bridge
    (fn [port b]
      (def [status body] (bridge-http port "GET" "/next?name=x" :origin "https://evil.example"))
      (check (= 403 status))
      (check (= "browser origin not allowed" (body "error")))
      (check (= 403 ((bridge-http port "OPTIONS" "/result" :origin "https://evil.example") 0)))
      (def [status body headers] (bridge-http port "OPTIONS" "/result" :origin fake-origin))
      (check (= 200 status))
      (check (= true (body "ok")))
      (check (= "GET,POST,OPTIONS" (headers "access-control-allow-methods")))
      (check (= "content-type, authorization" (headers "access-control-allow-headers")))
      (check (= 403 ((bridge-http port "GET" "/next" :headers {"sec-fetch-site" "cross-site"}) 0))
             "a page's fetch, cross-site without an Origin, is refused too")
      (check (= 403 ((bridge-http port "POST" "/command" :origin fake-origin :body {"action" "tab.list"}) 0))
             "POST /command refuses anything that looks like a browser"))))

(deftest "chrome: results correlate by id"
  (with-bridge
    (fn [port b]
      (with-fake port (fn [command]
                        (def n (get-in command ["params" "n"]))
                        (when (= n 1) (ev/sleep 0.3))
                        [true {"n" n}])
        (fn []
          (def got @{})
          (for n 1 3
            (ev/go (fn [] (put got n (ch "bridge-send" b "page.probe" @{"n" n} :timeout 10)))))
          (wait-until |(= 2 (length got)) 10)
          (check (= 1 (get-in got [1 "n"])))
          (check (= 2 (get-in got [2 "n"]))))))))

(deftest "chrome: an unknown result id is 404"
  (with-bridge
    (fn [port b]
      (def [status body] (bridge-http port "POST" "/result" :origin fake-origin :secret (b :secret)
                                      :body {"id" "chrome-nope" "ok" true "result" 1}))
      (check (= 404 status))
      (check (= "unknown command id" (body "error"))))))

(deftest "chrome: an error result is CHROME-COMMAND-FAILED"
  (with-bridge
    (fn [port b]
      (with-fake port (fn [_] [false "boom"])
        (fn []
          (def e (raised |(ch "bridge-send" b "page.click" @{} :timeout 10)))
          (check (has? e "CHROME-COMMAND-FAILED: ") e)
          (check (has? e "boom"))
          (check (has? e "page.click")))))))

(deftest "chrome: a send times out and cleans up"
  (with-bridge
    (fn [port b]
      (def e (raised |(ch "bridge-send" b "tab.list" nil :timeout 0.3)))
      (check (has? e "CHROME-TIMEOUT: ") e)
      (check (has? e "not polling"))
      (check (has? e "last seen never"))
      (check (empty? (b :pending)) "a timeout drains pending")
      (check (empty? (b :queue)) "a timeout drains the queue")
      (with-fake port (fn [_] (ev/sleep 2) [true 1])
        (fn []
          (def e (raised |(ch "bridge-send" b "tab.list" nil :timeout 0.5)))
          (check (has? e "received the command") e))))))

(deftest "chrome: a dead poll leaves the command for a live one"
  (with-bridge
    (fn [port b]
      (def dead (net/connect "127.0.0.1" (string port)))
      (:write dead (string "GET /next?name=Nodecode%20Chrome%20Connector%20dead HTTP/1.1\r\nHost: 127.0.0.1\r\n"
                           "Authorization: Bearer " (b :secret) "\r\n\r\n"))
      (check (wait-until |(b :last-seen) 5) "the dead poll reached the bridge")
      (:close dead)
      # The bridge has seen the hang-up (its poll unparked) before the
      # command comes: a slow runner may need more than one turn of the loop.
      (check (wait-until |(empty? (b :parked)) 5) "the dead poll's hang-up was seen")
      (def out @{})
      (ev/go (fn [] (put out :r (try (ch "bridge-send" b "tab.list" nil :timeout 5) ([e] e)))))
      (ev/sleep 0.3)
      (with-fake port echo-handler (fn [] (wait-until |(out :r) 8)))
      (check (= "tab.list" (get-in out [:r "action"])) "the live poll ran the command"))))

(deftest "chrome: a foreign poll never takes a command"
  (with-bridge
    (fn [port b]
      (with-cell-vars [["long-poll-seconds" 0.5]]
        (fn []
          (with-fake port (fn [_] [true "the foreign extension ran it"])
            (fn []
              (check (wait-until |(ch "foreign-polling?" b) 5))
              (check (= "Pi Chrome Connector abc" (b :foreign-name)))
              (check (= "Pi Chrome Connector abc" (((bridge-http port "GET" "/status") 1) "foreignClient")))
              (def e (raised |(ch "bridge-send" b "tab.list" nil :timeout 1)))
              (check (has? e "'Pi Chrome Connector abc' polling instead of 'Nodecode Chrome Connector'") e)
              (with-fake port echo-handler
                (fn [] (check (= "tab.list" ((ch "bridge-send" b "tab.list" nil :timeout 5) "action"))
                              "ours, polling beside it, gets the command"))))
            :name "Pi Chrome Connector abc"))))))

(deftest "chrome: two profiles are refused, not alternated"
  (with-bridge
    (fn [port b]
      (with-cell-vars [["long-poll-seconds" 0.5] ["profile-quiet-seconds" 2]]
        (fn []
          (with-fake port (fn [_] [true "profile a"])
            (fn []
              (check (= "profile a" (ch "bridge-send" b "tab.list" nil :timeout 5)))
              (check (= 1 (ch "profile-count" b)))
              (with-fake port (fn [_] [true "profile b"])
                (fn []
                  (check (wait-until |(= 2 (ch "profile-count" b)) 5))
                  (check (= 2 (((bridge-http port "GET" "/status") 1) "chromeProfiles")))
                  (def e (raised |(ch "bridge-send" b "tab.list" nil :timeout 5)))
                  (check (has? e "2 Chrome profiles run 'Nodecode Chrome Connector'") e)
                  (check (has? e "chrome://extensions"))
                  (check (has? (ch "connection-line") "2 Chrome profiles run the extension"))
                  (def text (ch "chrome-status"))
                  (check (has? text "2 Chrome profiles run the extension"))
                  (check (not (has? text "extension: connected")))
                  (check (empty? (b :queue)) "a refused send queues nothing")
                  (check (empty? (b :pending))))
                :instance "b")
              (check (wait-until |(= 1 (ch "profile-count" b)) 8) "profile b ages out")
              (check (has? (ch "connection-line") "extension connected"))
              (check (has? (ch "chrome-status") "extension: connected"))
              (check (= "profile a" (ch "bridge-send" b "tab.list" nil :timeout 5))))
            :instance "a"))))))

(deftest "chrome: bodies are UTF-8 and capped"
  (with-bridge
    (fn [port b]
      (def text "café 中")
      (with-fake port (fn [_] [true {"label" text}])
        (fn [] (check (= text ((ch "bridge-send" b "page.snapshot" nil :timeout 10) "label")))))
      (def raw (string `{"id":"x","pad":"` (string/repeat "a" (cell-fn "max-body-bytes")) `"}`))
      (def got (try ((bridge-http port "POST" "/result" :origin fake-origin :secret (b :secret) :raw raw :timeout 60) 0)
                 ([e] e)))
      # Windows resets a connection closed with its request unread: the
      # sender's write fails before the 413 can be read.
      (when (and util/windows? (= "disconnect" (string got)))
        (eprint "  (on Windows) a body past the cap: the refusal reads as a reset, not a 413"))
      (check (or (= 413 got) (and util/windows? (= "disconnect" (string got))))
             (string "a body past the cap is refused unread, not " got)))))

(deftest "chrome: POST /command round-trips for local processes"
  (with-bridge
    (fn [port b]
      (with-fake port echo-handler
        (fn []
          (def [status body] (bridge-http port "POST" "/command" :secret (b :secret)
                                          :body {"action" "tab.list" "params" {"k" "v"} "timeoutMs" 5000}))
          (check (= 200 status))
          (check (= true (body "ok")))
          (check (= "tab.list" (get-in body ["result" "action"])))
          (check (= "v" (get-in body ["result" "params" "k"])))))
      (def [status body] (bridge-http port "POST" "/command" :secret (b :secret) :body {"params" 1}))
      (check (= 400 status))
      (check (= "Missing command action" (body "error"))))))

(deftest "chrome: a command moves only with the secret"
  (with-bridge
    (fn [port b]
      (def out @{})
      (ev/go (fn [] (put out :r (try (ch "bridge-send" b "tab.list" nil :timeout 10) ([e] e)))))
      (check (wait-until |(pos? (length (b :queue))) 5) "the command waits for a poll")
      (each args [[] [:origin fake-origin] [:secret "0000"]]
        (def [status body headers] (bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20thief" ;args))
        (check (= 200 status))
        (check (= "none" (body "type")))
        (check (= "unauthorized" (body "reason")))
        (check (= (b :version) (headers "x-pi-chrome-version"))))
      (check (= 1 (length (b :queue))) "the command is still queued")
      (check (nil? (b :extension-origin)) "a refused poll pins nothing")
      (check (not (ch "bridge-connected?" b)) "a secretless poll is not the extension")
      (check (ch "unauthorized-polling?" b))
      (def id (get-in (bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                   :origin fake-origin :secret (b :secret))
                      [1 "command" "id"]))
      (check id)
      (check (= 401 ((bridge-http port "POST" "/result" :body {"id" id "ok" true "result" "forged"}) 0)))
      (check (= 401 ((bridge-http port "POST" "/result" :origin fake-origin :secret "0000"
                                  :body {"id" id "ok" true "result" "forged"}) 0)))
      (check (= 200 ((bridge-http port "POST" "/result" :origin fake-origin :secret (b :secret)
                                  :body {"id" id "ok" true "result" "real"}) 0)))
      (wait-until |(out :r) 5)
      (check (= "real" (out :r)) "only the result carrying the secret settled it")
      (check (= 401 ((bridge-http port "POST" "/command" :body {"action" "tab.list"}) 0)))
      (check (= 401 ((bridge-http port "POST" "/command" :secret (string/reverse (b :secret)) :body {"action" "tab.list"}) 0)))
      (check (= 401 ((bridge-http port "POST" "/command" :headers {"authorization" (b :secret)} :body {"action" "tab.list"}) 0))
             "the secret counts only as a Bearer"))))

(deftest "chrome: a secretless extension is named when a send times out"
  (with-bridge
    (fn [port b]
      (check (= 200 ((bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20old" :origin fake-origin) 0)))
      (def e (raised |(ch "bridge-send" b "tab.list" nil :timeout 0.3)))
      (check (has? e "without this bridge's secret") e)
      (check (has? e "chrome://extensions")))))

(deftest "chrome: another extension is refused even with the secret"
  (def other "chrome-extension://ponmlkjihgfedcbaponmlkjihgfedcba")
  (def port (free-port))
  (def b (ch "start-bridge" {:port port :extension-origin fake-origin}))
  (with-cell-vars [["long-poll-seconds" 0.2]]
    (fn []
      (check (= 403 ((bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20fake" :origin other :secret (b :secret)) 0)))
      (check (= 403 ((bridge-http port "POST" "/result" :origin other :secret (b :secret) :body {"id" "x" "ok" true}) 0)))
      (check (= 200 ((bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20fake" :origin fake-origin :secret (b :secret)) 0)))))
  (ch "stop-bridge" b)
  (with-bridge
    (fn [port b]
      (with-cell-vars [["long-poll-seconds" 0.2]]
        (fn []
          (check (= 200 ((bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20fake" :origin fake-origin :secret (b :secret)) 0)))
          (check (= fake-origin (b :extension-origin)) "the first Origin to authenticate holds it")
          (check (= 403 ((bridge-http port "GET" "/next?name=Nodecode%20Chrome%20Connector%20fake" :origin other :secret (b :secret)) 0))))))))

(deftest "chrome: the unpacked extension's origin is Chrome's id for the folder"
  (check (= "jpignaibiiemhngfjkcpokkamffknabf" (ch "extension-id-for-path" "test")) "Chromium's own vector")
  (def folder (os/realpath home))
  (if util/windows?
    # Unproved there: the bridge pins the first authenticated Origin.
    (check (nil? (ch "unpacked-extension-origin" (string home "/"))) "on Windows no origin is computed")
    (check (= (string "chrome-extension://" (ch "extension-id-for-path" folder))
              (ch "unpacked-extension-origin" (string home "/"))))))

(deftest "chrome: stop fails pending sends and closes the port"
  (def port (free-port))
  (def b (ch "start-bridge" {:port port}))
  (def out @{})
  (ev/go (fn [] (put out :r (try (do (ch "bridge-send" b "tab.list" nil :timeout 10) :returned) ([e] e)))))
  (check (wait-until |(pos? (length (b :pending))) 5))
  (def t0 (os/clock :monotonic))
  (ch "stop-bridge" b)
  (wait-until |(out :r) 5)
  (check (< (- (os/clock :monotonic) t0) 3))
  (check (has? (out :r) "CHROME-COMMAND-FAILED: tab.list failed: Chrome bridge stopped") "a pending send fails on stop")
  (check (not (port-open? port)) "the port is closed after stop"))

(deftest "chrome: start-bridge refuses a bound port"
  (def port (free-port))
  (def holder (net/listen "127.0.0.1" (string port)))
  (def e (raised |(ch "start-bridge" {:port port})))
  (net/close holder)
  (check (has? e (string port)) e)
  (check (has? e "already bound")))

# ------------------------------------------------------------- the relay

(defn with-owner [f &named secret port]
  (def port (or port (free-port)))
  (def owner (ch "start-bridge" {:port port :version "0.15.51.6" :secret (or secret (util/token 32))}))
  (defer (ch "stop-bridge" owner) (f port owner)))

(defn with-relay [port secret f]
  (def saved (var-value "bridge"))
  (def relay (ch "open-bridge" {:port port :secret secret :version "0.15.51.6"}))
  (set-var "bridge" relay)
  (defer (do (ch "stop-bridge" relay) (ch "close-bridge") (set-var "bridge" saved))
    (f relay)))

(defn owner-fake [port owner handler f &named instance]
  (with-fake port handler f :secret (owner :secret) :origin fake-origin :instance instance))

(deftest "chrome: a relay refuses two profiles and reports them"
  (with-cell-vars [["long-poll-seconds" 0.5] ["profile-quiet-seconds" 2]]
    (fn []
      (with-owner
        (fn [port owner]
          (with-relay port (owner :secret)
            (fn [relay]
              (owner-fake port owner echo-handler
                (fn []
                  (check (= "tab.list" ((ch "bridge-send" relay "tab.list" nil :timeout 5) "action")))
                  (owner-fake port owner echo-handler
                    (fn []
                      (check (wait-until |(= 2 (ch "profile-count" owner)) 5))
                      (def e (raised |(ch "bridge-send" relay "tab.list" nil :timeout 5)))
                      (check (has? e "2 Chrome profiles run 'Nodecode Chrome Connector'") e)
                      (check (has? e "chrome://extensions"))
                      (def text (ch "chrome-status"))
                      (check (has? text "served by another process; this one relays") text)
                      (check (has? text "2 Chrome profiles run the extension"))
                      (check (not (has? text "extension: connected")))
                      (def line (ch "connection-line"))
                      (check (has? line "relayed through the process serving") line)
                      (check (has? line "2 Chrome profiles run the extension")))
                    :instance "b")
                  (check (wait-until |(= 1 (ch "profile-count" owner)) 8))
                  (check (has? (ch "chrome-status") "extension: connected"))
                  (check (has? (ch "connection-line") "extension connected"))
                  (check (= "tab.list" ((ch "bridge-send" relay "tab.list" nil :timeout 5) "action"))))
                :instance "a"))))))))

(deftest "chrome: a relay sends through the owner"
  (with-owner
    (fn [port owner]
      (with-relay port (owner :secret)
        (fn [relay]
          (check (ch "relay?" relay) "a served port: the second process relays")
          (def e (raised |(ch "bridge-send" relay "tab.list" nil :timeout 0.5)))
          (check (has? e "CHROME-TIMEOUT: ") e)
          (check (has? e "not polling") "the owner's own timeout, in its words")
          (owner-fake port owner echo-handler
            (fn []
              (def result (ch "bridge-send" relay "tab.list" @{"k" "v"} :timeout 10))
              (check (= "tab.list" (result "action")))
              (check (= "v" (get-in result ["params" "k"])))
              (check (has? (ch "send" "tab.list") "\"tab.list\"") "the model's verbs, from the second process")
              (def text (ch "chrome-status"))
              (check (has? text "served by another process; this one relays") text)
              (check (has? text "advertising extension 0.15.51.6"))
              (check (has? text "extension: connected (Nodecode Chrome Connector fake"))
              (check (has? (ch "connection-line") "relayed through the process serving"))
              (check (has? (ch "connection-line") "extension connected")))))))))

(deftest "chrome: a relay keeps the owner's failure class"
  (with-owner
    (fn [port owner]
      (with-relay port (owner :secret)
        (fn [relay]
          (owner-fake port owner (fn [_] [false "boom"])
            (fn []
              (def e (raised |(ch "bridge-send" relay "page.click" nil :timeout 10)))
              (check (has? e "CHROME-COMMAND-FAILED: ") e)
              (check (has? e "boom"))
              (check (has? e "page.click"))
              (check (not (has? e "page.click failed: page.click"))))))))))

(deftest "chrome: a refused secret is said by the command"
  (with-owner
    (fn [port owner]
      (with-relay port (util/token 32)
        (fn [relay]
          (owner-fake port owner echo-handler
            (fn []
              (def e (raised |(ch "bridge-send" relay "tab.list" nil :timeout 5)))
              (check (has? e "CHROME-OFFLINE: ") e)
              (check (has? e "refuses this home's secret"))
              (check (has? e (string port)))
              (check (has? (ch "chrome-status") "refuses this home's secret"))
              (check (has? (ch "connection-line") "refuses this home's secret"))
              (check (= relay (var-value "bridge")) "a refusal is no takeover"))))))))

(deftest "chrome: a relay takes the port when the owner exits"
  (with-cell-vars [["reclaim-seconds" 0.1]]
    (fn []
      (def secret (util/token 32))
      (def port (free-port))
      (def owner (ch "start-bridge" {:port port :version "0.15.51.6" :secret secret}))
      (with-relay port secret
        (fn [relay]
          (ev/sleep 0.4)
          (check (= relay (var-value "bridge")) "while the owner serves, the relay relays")
          (ch "stop-bridge" owner)
          (check (wait-until |(ch "bridge?" (var-value "bridge")) 5))
          (check (= port ((var-value "bridge") :port)))
          (check (relay :stopping) "the relay stood down")
          (def [status body] (bridge-http port "GET" "/status"))
          (check (= 200 status))
          (check (= "server" (body "mode")))
          (with-fake port echo-handler
            (fn [] (check (= "tab.list" ((ch "bridge-send" (var-value "bridge") "tab.list" nil :timeout 10) "action"))))
            :secret secret :origin fake-origin)
          (ch "stop-bridge" (var-value "bridge")))))))

(deftest "chrome: a relayed send takes over a port left free"
  (with-cell-vars [["reclaim-seconds" 600]]
    (fn []
      (def secret (util/token 32))
      (def port (free-port))
      (def owner (ch "start-bridge" {:port port :version "0.15.51.6" :secret secret}))
      (with-relay port secret
        (fn [relay]
          (ch "stop-bridge" owner)
          (with-fake port echo-handler
            (fn []
              (check (= "tab.list" ((ch "bridge-send" relay "tab.list" nil :timeout 10) "action")))
              (check (ch "bridge?" (var-value "bridge")))
              (check (= port ((var-value "bridge") :port))))
            :secret secret :origin fake-origin)
          (ch "stop-bridge" (var-value "bridge")))))))

# ------------------------------------------------------------- the surface

(deftest "chrome: wire params map keywords"
  (def pl (ch "plist" [:uid "el-1" :include-snapshot true :target 7 :url-includes "x" :delta-y 800
                       :mode :page-map :paths ["/a" "/b"] :absent nil :explicit-false false
                       :session-id "s" :timeout 3 :background nil :limit 9]))
  (def object (ch "wire-params" "page.click" pl "s-1" true))
  (check (= "el-1" (object "uid")))
  (check (= true (object "includeSnapshot")))
  (check (= 7 (object "targetId")) ":target aliases to targetId")
  (check (= "x" (object "urlIncludes")))
  (check (= 800 (object "deltaY")))
  (check (= "pageMap" (object "mode")) "keyword values camelCase too")
  (check (deep= @["/a" "/b"] (object "paths")) "lists become arrays")
  (check (not (has-key? object "absent")) "nil keys are dropped")
  (check (= false (object "explicitFalse")))
  (each reserved ["sessionId" "timeout" "background" "limit"]
    (check (not (has-key? object reserved)) (string reserved " never rides")))
  (check (= true (object "foreground")))
  (check (= "session:s-1" (object "sessionKey")))
  (check (= "Nodecode: s-1" (object "sessionGroupTitle")) "page.* joins the session group")
  (check (= true (object "joinSessionGroup")))
  (def tab-new (ch "wire-params" "tab.new" (ch "plist" [:url "u"]) "s-1" false))
  (check (= false (tab-new "foreground")))
  (check (= "Nodecode: s-1" (tab-new "groupTitle")) "tab.new names the group")
  (check (not (has-key? tab-new "sessionGroupTitle")))
  (check (not (has-key? (ch "wire-params" "tab.list" @[] nil false) "sessionKey")) "no session, no keys"))

(defn recording [seen &opt reply]
  (fn [command]
    (array/push seen [(command "action") (command "params")])
    [true (if reply (reply command) @{"input" "chrome"})]))

(deftest "chrome: send returns clipped JSON text"
  (def seen @[])
  (with-bridge
    (fn [port b]
      (with-fake port (recording seen (fn [_] @{"big" (string/repeat "x" 9000)}))
        (fn []
          (def text (ch "send" "page.probe" :session-id "s-chrome" :foo-bar 1))
          (check (string/has-prefix? "{" text) "send returns JSON text")
          (check (<= (length text) 7200) "clipped under the eval cap")
          (check (has? text "[truncated"))
          (def [action params] (last seen))
          (check (= "page.probe" action))
          (check (= 1 (params "fooBar")))
          (check (= false (params "foreground")) "the default background rides as foreground false")
          (check (<= (length (ch "send" "page.probe" :session-id "s-chrome" :limit 100)) 250)))))))

(deftest "chrome: the background flag inverts to foreground"
  (def seen @[])
  (with-bridge
    (fn [port b]
      (with-fake port (recording seen)
        (fn []
          (ch "send" "page.probe" :session-id "s-bg" :background false)
          (check (= true (get-in (last seen) [1 "foreground"])) "explicit :background false")
          (ch "set-session-background" "s-bg" false)
          (ch "send" "page.probe" :session-id "s-bg")
          (check (= true (get-in (last seen) [1 "foreground"])) "/chrome background off")
          (ch "send" "page.probe" :session-id "s-bg" :background true)
          (check (= false (get-in (last seen) [1 "foreground"])) "explicit :background true"))))))

(deftest "chrome: the wrappers translate and format"
  (def seen @[])
  (defn reply [command]
    (def params (command "params"))
    (case (command "action")
      "page.snapshot" @{"title" "Page" "mode" (params "mode")}
      "page.click" (if (params "includeSnapshot")
                     @{"result" @{"input" "chrome" "pageMutated" false}
                       "snapshot" @{"title" "After" "mode" "auto"}}
                     @{"input" "chrome"})
      "page.navigate" @{"id" 12 "title" "Example Domain"}
      "page.waitFor" @{"elapsedMs" 310}
      "page.evaluate" "Example Domain"
      "tab.list" @[@{"id" 12 "active" true "title" "Example" "url" "https://e/"}]
      "page.inspect" @{"target" @{"uid" "el-2" "role" "button" "label" "Go"}}
      @{"input" "chrome"}))
  (with-bridge
    (fn [port b]
      (with-fake port (recording seen reply)
        (fn []
          (def sid "s-chrome")
          (defn params [] ((last seen) 1))
          (defn action [] ((last seen) 0))
          (def text (ch "snapshot" :session-id sid :query "go" :mode :interactive))
          (check (string/has-prefix? "# Chrome snapshot (interactive)" text) text)
          (check (= "interactive" ((params) "mode")))
          (check (= 40 ((params) "maxElements")) "40 elements requested by default")
          (check (= "go" ((params) "query")))
          (check (= "Clicked el-2" (ch "click" "el-2" :session-id sid)))
          (check (not (has-key? (params) "includeSnapshot")))
          (def clicked (ch "click" "el-2" :snapshot true :session-id sid))
          (check (string/has-prefix? "Clicked el-2 - no coarse DOM change" clicked))
          (check (has? clicked "# Chrome snapshot (auto)"))
          (check (= true ((params) "includeSnapshot")))
          (check (= "Clicked #go" (ch "click" nil :selector "#go" :session-id sid)))
          (check (= "Clicked 10,20" (ch "click" nil :x 10 :y 20 :session-id sid)))
          (check (= "Typed 5 chars into el-4" (ch "type-text" "hello" :uid "el-4" :enter true :session-id sid)))
          (check (= "page.type" (action)))
          (check (= true ((params) "pressEnter")))
          (check (= "hello" ((params) "text")))
          (check (= "Filled el-4" (ch "fill-in" "el-4" "v" :submit true :session-id sid)))
          (check (= true ((params) "submit")))
          (check (= "Pressed Enter" (ch "press-key" "Enter" :ctrl true :session-id sid)))
          (check (= true (get-in (params) ["modifiers" "ctrlKey"])))
          (check (= false (get-in (params) ["modifiers" "shiftKey"])) "unset modifiers ride as explicit false")
          (check (= "Navigated to https://e/ (tab 12: Example Domain)" (ch "navigate" "https://e/" :session-id sid)))
          (check (= 15000 ((params) "timeoutMs")))
          (check (= "Ready after 310ms" (ch "wait-for" :selector "#done" :session-id sid)))
          (check (= "selector" ((params) "kind")))
          (check (= "#done" ((params) "value")))
          (ch "wait-for" :expression "x > 1" :session-id sid)
          (check (= "expression" ((params) "kind")))
          (check (= "\"Example Domain\"" (ch "evaluate" "document.title" :session-id sid)))
          (check (= true ((params) "awaitPromise")))
          (check (has? (ch "tabs" :session-id sid) "- 12* Example  https://e/"))
          (check (string/has-prefix? "# Chrome inspect el-2" (ch "inspect-element" "el-2" :session-id sid)))
          (def status (ch "chrome-status" :session-id sid))
          (check (has? status "extension: connected") status)
          (check (has? status "session s-chrome: background on")))))))

(deftest "chrome: a screenshot writes a file"
  (def png (string/from-bytes 137 80 78 71 13 10 26 10 0 1 2 3))
  (def data-url (string "data:image/png;base64," (util/base64-encode png)))
  (def dir (util/path-join home "shots"))
  (with-cell-vars [["screenshot-dir" dir]]
    (fn []
      (with-bridge
        (fn [port b]
          (with-fake port (fn [command]
                            [true (if (get-in command ["params" "fullPage"])
                                    @{"fullPage" true "dimensions" @{"width" 1 "height" 2}
                                      "tiles" @[@{"y" 0 "dataUrl" data-url} @{"y" 900 "dataUrl" data-url}]}
                                    @{"dataUrl" data-url})])
            (fn []
              (def text (ch "screenshot" :session-id "s-shot"))
              (check (string/has-prefix? "Saved Chrome screenshot to " text) text)
              (def path (string/slice text (length "Saved Chrome screenshot to ")))
              (check (string/has-suffix? ".png" path))
              (check (= png (string (slurp path))) "decoded bytes round-trip")
              (def tiles (ch "screenshot" :full-page true :format :jpeg :session-id "s-shot"))
              (check (has? tiles "Saved 2 full-page tiles") tiles)
              (check (has? tiles "tiles are not stitched"))
              (check (= 2 (length (filter |(and (string/find "-tile" $) (string/has-suffix? ".jpeg" $)) (os/dir dir)))))
              (check (= 1 (length (filter |(string/has-suffix? ".json" $) (os/dir dir))))))))))))

# ------------------------------------------------------------- the cell and /chrome

(defn start-chrome
  "(Re)load the cell, then start it on SECTION with the bridge on PORT --
  the port is set between load and start, as upstream's tests rebind it."
  [port section]
  # Loaded with no start (cells/state :no-start, what a warm image's dump
  # does): every clause but :start live, the start left to this function.
  (config/set-in! ["chrome"] nil)
  (config/set-in! ["chrome"] section)
  (put cells/state :no-start true)
  (defer (put cells/state :no-start false)
    (cells/reload-cell "chrome"))
  (def rec (get-in cells/state [:cells "chrome"]))
  (set-var "bridge-port" port)
  (set-var "chrome-openers" [["true"]])
  (set-var "folder-revealer" nil)
  (def stop ((get-in rec [:decl :start]) (config/get-in ["chrome"])))
  (when (function? stop) (array/push (rec :undo) stop))
  rec)

(defn slash [args sid] (cells/run-command "chrome" args sid))

(deftest "chrome: the cell starts, serves, and stops"
  (def port (free-port))
  (def rec (start-chrome port {"enabled" true "background" false}))
  (check (= :loaded (rec :status)) (string "loaded: " (rec :error)))
  (def b (var-value "bridge"))
  (check (ch "bridge?" b) "the bridge is the one live bridge")
  (def [status body] (bridge-http port "GET" "/status"))
  (check (= 200 status))
  (check (= "0.15.51.6" (body "version")))
  (check (= "0.15.51.6" (ch "vendored-extension-version")))
  (check (= (ch "bridge-token") (b :secret)) "the bridge holds this home's secret")
  (check (= (ch "bridge-token") (ch "bridge-token")) "minted once")
  (check (= 64 (length (ch "bridge-token"))))
  (check-mode (ch "secret-file") 8r600 "kept 0600")
  (check (= (ch "unpacked-extension-origin" (ch "extension-directory")) (b :extension-origin))
         "the extension loaded from the folder is pinned")
  (check (= 401 ((bridge-http port "POST" "/command" :body {"action" "tab.list"}) 0)))
  (check (= (cell-fn "primer") (cells/help-text :chrome)) "(help :chrome) is the manual")
  (check (= false (ch "session-background" "s1")) "the section's background default")
  (check (get-in cells/state [:commands "chrome"]) "/chrome is registered")
  (def [out] (exec/run @{"form" "(chrome/status)"} :session-id "s-eval" :cwd home))
  (check (has? out "bridge: http://127.0.0.1:") out)
  (check (has? out "session s-eval: background off") "the eval's own session")
  (def running-env (env))
  (cells/unload-cell "chrome")
  (def [out] (exec/run @{"form" "(chrome/status)"} :session-id "s-eval" :cwd home))
  (check (has? out "the chrome cell is not running") out)
  (check (nil? (get-in running-env ['bridge :ref 0])) "stop takes the bridge down")
  (check (not (port-open? port)) "stop closes the port"))

(deftest "chrome: disabled and refused configs"
  (def port (free-port))
  (start-chrome port {"enabled" false})
  (check (nil? (var-value "bridge")) "disabled installs nothing")
  (check (not (port-open? port)))
  (config/set-in! ["chrome"] nil)
  (config/set-in! ["chrome"] {"screenshot_dir" 5})
  (def rec (cells/reload-cell "chrome"))
  (check (= :failed (rec :status)) "a non-path screenshot_dir refuses the start")
  (check (has? (rec :error) "screenshot_dir") (rec :error))
  (check (nil? (var-value "bridge")))
  (config/set-in! ["chrome"] nil)
  (config/set-in! ["chrome"] {"background" "yes"})
  (check (= :failed ((cells/reload-cell "chrome") :status)) "background must be a boolean")
  (start-chrome port {})
  (check (ch "bridge?" (var-value "bridge")) "no section: the defaults start")
  (cells/unload-cell "chrome"))

(deftest "chrome: screenshot_dir expands the home"
  (def dir (fn [text] ((ch "read-settings" {"screenshot_dir" text}) :screenshot-dir)))
  (check (= (string (util/expand-home "~") "/shots") (dir "~/shots")))
  (check (= "/tmp/x" (dir "/tmp/x/")))
  (check (= (paths/home "chrome-screenshots") ((ch "read-settings" {}) :screenshot-dir)) "the default is under the home"))

(deftest "chrome: /chrome answers its text"
  (def port (free-port))
  (def sid "s-slash")
  (start-chrome port {"background" true})
  (def text (slash "status" sid))
  (check (has? text "never polled") text)
  (check (has? text "background on for this session") "the section's default")
  (check (has? (slash "background off" sid) "background off for this session"))
  (check (= false (ch "session-background" sid)))
  (check (has? (slash "background" sid) "background is off"))
  (check (has? (slash "status" sid) "background off for this session"))
  (check (has? (slash "background on" sid) "background on for this session"))
  (check (= true (ch "session-background" sid)))
  (defn refusal [args] (string (get (protect (slash args sid)) 1)))
  (check (= "/chrome has no choice named “authorize”: it takes status, background on, background off, doctor or onboard." (refusal "authorize 2h")) "there is no authorization step")
  (check (has? (refusal "Bogus") "/chrome has no choice named “Bogus”") "the word quoted as typed")
  (check (= "/chrome background has no choice named “zz”: it takes on or off." (refusal "background zz")) (refusal "background zz"))
  (check (= "/chrome background off takes nothing after it (not “x”)" (refusal "background off x")) (refusal "background off x"))
  (check (= "/chrome status takes nothing after it (not “x”)" (refusal "status x")) (refusal "status x"))
  (check (= true (ch "session-background" sid)) "a refusal switches nothing")
  (def bare (slash "" sid))
  (check (has? bare "never polled") "bare /chrome says where the bridge stands")
  (each row ["/chrome status" "/chrome doctor" "/chrome onboard" "* /chrome background on" "  /chrome background off"]
    (check (has? bare row) row))
  (check (not (has? (slash "" nil) "/chrome background")) "no session, no background rows")
  (check (has? (slash "background on" nil) "No session bound"))
  (def onboard (slash "onboard" sid))
  (check (has? onboard "chrome://extensions") onboard)
  (check (has? onboard (ch "extension-directory")))
  (check (util/file? (util/path-join (ch "extension-directory") "manifest.json")))
  (with-cell-vars [["doctor-timeout-seconds" 0.5]]
    (fn []
      (def began (os/clock :monotonic))
      (def doctor (slash "doctor" sid))
      (check (< (- (os/clock :monotonic) began) 0.9) (string "an extension that does not answer is waited for once: " (- (os/clock :monotonic) began)))
      (check (has? doctor "Chrome doctor:") doctor)
      (check (has? doctor "not polling") "no extension: the timeout class is the diagnosis")))
  (def sent @[])
  (with-fake port (fn [command]
                    (def action (command "action"))
                    (def params (command "params"))
                    (array/push sent [action (params "sessionKey") (params "url")])
                    [true (case action
                            "tab.version" @{"extensionVersion" "0.15.40"}
                            "page.evaluate" 2
                            @{"arithmetic" 2 "location" "https://example.com/x" "webdriver" false})])
    (fn []
      (def doctor (slash "doctor" sid))
      (check (has? doctor "extension 0.15.40 ok, evaluate ok, probe ok (example.com)") doctor)
      (check (has? doctor "differs from vendored 0.15.51.6"))))
  (check (deep= @["tab.version" "page.navigate" "page.evaluate" "page.probe" "automation.cleanup"] (map first sent)))
  (check (all |(= "doctor" ($ 1)) sent))
  (check (= (string "http://127.0.0.1:" port "/status") ((sent 1) 2)))
  (cells/unload-cell "chrome"))

(deftest "chrome: the extension installs under the home"
  (def folder (ch "install-extension"))
  (def manifest (util/path-join folder "manifest.json"))
  (def worker (util/path-join folder "service_worker.js"))
  (check (= folder (ch "extension-directory")))
  (check (string/has-prefix? (paths/home) folder))
  (check (= (ch "vendored-extension-version") (ch "manifest-field" folder "version")))
  (check (util/file? worker))
  (check (deep= (slurp (util/path-join (ch "shipped-extension-directory") "service_worker.js")) (slurp worker))
         "the vendored worker, byte for byte")
  (spit worker "// local mark\n" :a)
  (ch "install-extension")
  (check (has? (string (slurp worker)) "// local mark") "a current copy is left alone")
  (spit manifest `{"version": "0.0.1"}`)
  (ch "install-extension")
  (check (= (ch "vendored-extension-version") (ch "manifest-field" folder "version")) "an older one is replaced")
  (check (not (has? (string (slurp worker)) "// local mark")) "worker and all"))

(deftest "chrome: a second process starts and relays"
  (def port (free-port))
  (start-chrome port {"enabled" false})
  (with-owner
    (fn [port owner]
      (start-chrome port {"background" false})
      (check (ch "relay?" (var-value "bridge")) "the cell started, relaying")
      (check (= (cell-fn "primer") (cells/help-text :chrome)))
      (owner-fake port owner echo-handler
        (fn []
          (check (has? (ch "send" "tab.list") "\"tab.list\""))
          (check (has? (slash "status" nil) "relayed through the process serving"))
          (check (has? (slash "status" nil) "extension connected"))))
      (cells/unload-cell "chrome")
      (check (nil? (var-value "bridge")) "stop takes the relay down")
      (check (= 200 ((bridge-http port "GET" "/status") 0)) "the owner still serves"))
    :secret (ch "bridge-token") :port port))

(deftest "chrome: eval reads the bridge's refusal"
  (config/set-in! ["chrome"] nil)
  (config/set-in! ["chrome"] {"enabled" false})
  (cells/reload-cell "chrome")
  (def [out] (exec/run @{"form" "(chrome/snapshot)"} :session-id "s-off" :cwd home))
  (check (has? out "CHROME-OFFLINE: The Chrome bridge is not running") out))

# ------------------------------------------------------------- real Chromium

(def chromium (or (os/getenv "NODECODE_TEST_CHROMIUM") "/opt/pw-browsers/chromium"))

(deftest "chrome: the vendored extension drives a real headless Chromium"
  (cond
    (not (util/file? chromium)) (eprint "  skipped: no Chromium at " chromium)
    # Under wine the Linux Chromium would run, and take the Windows paths it
    # is given for relative ones.
    (and util/windows? (not (string/has-suffix? ".exe" (string/ascii-lower chromium))))
    (eprint "  skipped: " chromium " is no Windows program (NODECODE_TEST_CHROMIUM names a chrome.exe)")
    (port-open? 17318) (eprint "  skipped: 127.0.0.1:17318 is already served")
    (do
      (def rec (start-chrome 17318 {"background" true}))
      (check (= :loaded (rec :status)) (string "loaded: " (rec :error)))
      (def b (var-value "bridge"))
      (def profile (util/path-join home "chromium-profile"))
      (def null (os/open "/dev/null" :rw))
      (def log (os/open (util/path-join home "chromium.log") :wct))
      (def proc (os/spawn [chromium "--headless=new" "--no-sandbox" "--no-first-run" "--no-default-browser-check"
                           (string "--user-data-dir=" profile)
                           (string "--disable-extensions-except=" (ch "extension-directory"))
                           (string "--load-extension=" (ch "extension-directory"))
                           "about:blank"]
                          :p {:in null :out log :err log}))
      (defer (do (util/kill-tree proc) (cells/unload-cell "chrome"))
        (check (wait-until |(ch "bridge-connected?" b) 30)
               (string "the extension polls the bridge: " (if (ch "bridge?" b) (json/encode ((cell-fn "status-object") b)) (string/format "%p" (when (dictionary? b) [(b :kind) (b :port)])))))
        (when (ch "bridge-connected?" b)
          (check (string/has-prefix? "Nodecode Chrome Connector " (b :client-name)) (b :client-name))
          (def version (ch "bridge-send" b "tab.version" @{"sessionKey" "test" "foreground" false} :timeout 20))
          (check (= "0.15.51.6" (get version "extensionVersion")) (string/format "%j" version))
          (def doctor (slash "doctor" "s-real"))
          (check (string/has-prefix? "Chrome doctor: extension 0.15.51.6 ok, evaluate ok, probe ok (127.0.0.1:17318)" doctor) doctor)
          (check (= (ch "unpacked-extension-origin" (ch "extension-directory")) (b :extension-origin))
                 "results came from the pinned origin")
          # A page of the test's own: observe it, click its button by uid.
          (def page (stub-http/start
                      (fn [_] @{:status 200 :headers {"content-type" "text/html; charset=utf-8"}
                                :body (string "<html><head><title>Bridge test</title></head><body>"
                                              "<h1>Hello from the test</h1><p>A paragraph the snapshot reads.</p>"
                                              "<button id=\"b\" onclick=\"document.title='clicked'\">Press me</button>"
                                              "</body></html>")})))
          (defer ((page :stop))
            (def nav (ch "navigate" (string (page :url) "/") :session-id "s-real" :timeout-ms 15000))
            (check (has? nav "Bridge test") nav)
            (def snap (ch "snapshot" :session-id "s-real"))
            (check (has? snap "# Chrome snapshot (auto)") snap)
            (check (has? snap "Press me") snap)
            (def line (find |(has? $ "Press me") (string/split "\n" snap)))
            (def uid (when line (get (string/split " " line) 1)))
            (check (and uid (string/has-prefix? "el-" uid)) (string/format "%j" line))
            (when uid
              (def clicked (ch "click" uid :session-id "s-real"))
              (check (string/has-prefix? (string "Clicked " uid) clicked) clicked)
              (check (wait-until |(= "\"clicked\"" (ch "evaluate" "document.title" :session-id "s-real")) 5)
                     "the click ran the page's handler"))
            (check (has? (ch "tabs" :session-id "s-real") "Nodecode: s-real") "the session's tab group")))))))

(finish)
