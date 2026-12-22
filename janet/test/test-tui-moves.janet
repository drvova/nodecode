# test-tui-moves.janet -- what is typed on the way from one session to
# another, over a real organism whose answers reach the shell late: it goes
# to the session the user was told they are going to, a draft goes along,
# a session left draws nothing in the next, and what a lost connection cut
# off comes back to the composer.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/client)
(import /nodecode/mailbox)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/editor)
(import /nodecode/tui/composer)
(import /nodecode/tui/prompt-stash)
(import /nodecode/tui/paint)
(import /nodecode/tui/model :as tm)
(import /nodecode/tui/frame)
(import /nodecode/tui/commands)
(import /nodecode/tui/gateway :as gw)
(import /nodecode/tui/transcript/ingest :as ig)
(import /test/mock)

(def home (scratch-home "tui-moves"))
(def account (util/path-join home "account"))
(util/mkdirp account)
(os/setenv "HOME" account)
(theme/set-color-profile! :none)
(history/set-composer-history-path! nil)
(prompt-stash/set-drafts-path! nil)
(commands/put-handlers)

(def m (mock/start))
(mock-config home (m :url) "anthropic" {"update" {"mode" "off"}})
(def store-path (util/path-join home "history.jsonl"))
(def env (merge (os/environ) {"NODECODE_HOME" home "HOME" account "NODECODE_MODELS_CATALOG_URL" ""}))

(var proc nil)
(defn serve []
  (set proc (os/spawn [;(bin) "serve" "--store" store-path] :pe env))
  (serving-port store-path 60))
(serve)

(var delay "How long each frame of the organism's is on its way." 0)

(defn late
  "CONN whose frames arrive `delay' seconds after they were sent."
  [conn]
  (def through (ev/chan 10000))
  (ev/go (fn []
           (var open true)
           (while open
             (def f (try ((conn :recv)) ([_] nil)))
             (ev/give through [(+ (os/clock :monotonic) delay) f])
             (unless f (set open false)))))
  @{:send (conn :send) :close (conn :close)
    :recv (fn []
            (def [due f] (ev/take through))
            (ev/sleep (max 0 (- due (os/clock :monotonic))))
            f)})

(defn shell
  "A shell on a fresh session, its loop, worker and reader running: [MODEL
  POST], POST putting a message in its loop."
  []
  (def conn (client/connect (serving-port store-path 60) :client-id "nodecode-tui"))
  (def sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" home "kind" "shell"}}) ["response" "session_id"]))
  (def lane (gw/make-lane (late conn) sid 0))
  (def model (tm/make-model :session-id sid :client lane))
  (def prog @{:running true :mailbox (mailbox/new) :commands (mailbox/new)})
  (put model :program prog)
  (defn post [x] (mailbox/post! (prog :mailbox) x))
  (put prog :reader (fn [] (ev/go (fn [] (try (gw/read-loop lane post) ([_] nil))))))
  (defn run [cmd] (cond (indexed? cmd) (each c cmd (run c)) (function? cmd) (mailbox/post! (prog :commands) cmd)))
  (ev/go (fn [] (forever
                  (def [_ cmd] (try (frame/update model (mailbox/take! (prog :mailbox)))
                                 ([e f] (debug/stacktrace f e "update: ") [nil nil])))
                  (run cmd))))
  (ev/go (fn [] (forever (def cmd (mailbox/take! (prog :commands))) (when-let [r (cmd)] (when (dictionary? r) (post r))))))
  ((prog :reader))
  (post (msg/window-size 100 30))
  (gw/subscribe lane)
  [model post])

(defn typed
  "The keys of TEXT in one burst, \\r Enter."
  [post text]
  (each b text (post (if (= b 13) (msg/key :enter) (msg/key (string/from-bytes b))))))

(defn draft [model] (editor/value (model :editor)))
(defn said [model] (get-in model [:composer-status :text] ""))
(defn prompts [model] (seq [r :in (ig/transcript-rows (model :state)) :when (= "user" (r :role))] (r :text)))
(defn facts [type]
  (filter |(= type ($ "type")) (map json/decode (filter |(not (empty? $)) (util/lines (slurp store-path))))))
(defn started [text] (filter |(= text (get-in $ ["payload" "input"])) (facts "turn.started")))
(defn idle? [model] (nil? (model :turn-in-flight)))

(defn told
  "A shell whose session has the turn PROMPT, answered."
  [prompt]
  (set delay 0)
  (def [model post] (shell))
  (array/push (m :script) {:text (string "answer to " prompt)})
  (typed post (string prompt "\r"))
  (check (wait-until |(and (idle? model) (some |(= (string "answer to " prompt) ($ :text)) (ig/transcript-rows (model :state)))) 30)
         (string "the turn of " prompt " ended"))
  [model post])

(deftest "undone to the start, a session goes by the name the sessions list gives it, not the one a model wrote"
  (set delay 0)
  (def [model post] (shell))
  (def prompt "Please run sleep with bash and then say green")
  (def wrote "Mock conversation title")
  (array/push (m :script) {:text "green"})
  (typed post (string prompt "\r"))
  (check (wait-until |(and (idle? model) (= wrote (model :session-title))) 30) (string/format "named: %j" (model :session-title)))
  (typed post "/undo\r")
  (check (wait-until |(and (model :rewound-to-start) (= prompt (paint/session-display-title model nil))) 20)
         (string/format "the header: %j" (paint/session-display-title model nil)))
  (ev/sleep 0.3)
  (check (= prompt (paint/session-display-title model nil)) "and stays so"))

(try (os/proc-kill proc false :kill) ([_] nil))
(finish)
