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
(import /nodecode/store)
(import /nodecode/mailbox)
(import /nodecode/term/message :as msg)
(import /nodecode/tui/theme)
(import /nodecode/tui/history)
(import /nodecode/tui/editor)
(import /nodecode/tui/composer)
(import /nodecode/tui/prompt-stash)
(import /nodecode/tui/paint)
(import /nodecode/tui/model :as tm)
(import /nodecode/tui/dialog)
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
(defn idle? [model] (and (nil? (model :turn-in-flight)) (nil? (model :pending-command-id)) (nil? (model :move))))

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

(deftest "a paste reaches the model as it was pasted, but for the newlines it ends on: short, held as a marker, between typed words, or as keys"
  (set delay 0)
  (def [model post] (shell))
  (defn turn-ended? [] (and (idle? model) (empty? (draft model))))
  (def block "        if x:\n            return 1\n        return 2")
  (def tall (string/join (seq [i :range [1 21]] (string "        line " i)) "\n"))
  (each [name sent & keys]
    [["an indented block" block (string block "\n")]
     ["twenty indented lines" tall (string tall "\n\n")]
     ["a paste between typed words" "foo bar baz qux" [:typed "foo"] " bar baz " [:typed "qux"]]
     ["one space" "foo bar" [:typed "foo"] " " [:typed "bar"]]
     ["a tab, and blank lines before" "\n\n\tdeep  end" "\r\n\r\n\tdeep  end\r\n"]
     ["a comment, whose // is no escape" "    // a comment\n    go()" "    // a comment\n    go()\n"]
     ["keys in a burst" "    four spaces  in" [:typed "    four spaces  in"]]]
    (array/clear (m :requests))
    (array/push (m :script) {:text (string "answer to " name)})
    (each k keys (if (tuple? k) (typed post (k 1)) (post (msg/paste k))))
    (post (msg/key :enter))
    (check (wait-until |(and (turn-ended?) (some |(= (string "answer to " name) ($ :text)) (ig/transcript-rows (model :state)))) 30) (string name ": answered"))
    (def asked (seq [r :in (m :requests) w :in (or (get-in r [:json "messages"]) []) :when (= "user" (w "role"))
                     b :in (if (bytes? (w "content")) [{"text" (w "content")}] (w "content"))] (b "text")))
    (check (index-of sent asked) (string/format "%s: %q" name asked))))

(deftest "/clear, then a prompt at once: it is held, said, and goes to the new session"
  (def [model post] (told "clear one"))
  (def old (model :session-id))
  (set delay 2)
  (array/push (m :script) {:text "fresh answer"})
  (typed post "/clear\rclear two\r")
  (check (wait-until |(string/find "waits for it" (said model)) 5) (string "the wait is said: " (said model)))
  (check (= "Starting a new session… · “clear two” waits for it" (said model)) (said model))
  (check (= old (model :session-id)) "still on the old session")
  (check (deep= @["clear one"] (prompts model)) "whose transcript does not take it")
  (check (wait-until |(and (not= old (model :session-id)) (idle? model) (some |(= "fresh answer" ($ :text)) (ig/transcript-rows (model :state)))) 40)
         (string/format "answered in the new one, nothing left running: %j %j" (model :turn-in-flight) (prompts model)))
  (check (deep= @["clear two"] (prompts model)) (string/format "%j" (prompts model)))
  (def begun (started "clear two"))
  (check (= 1 (length begun)) "one turn")
  (check (= (model :session-id) (get-in begun [0 "session_id"])) "in the new session")
  (check (nil? (get-in begun [0 "payload" "parent-turn-id"])) "with none of the old one's context"))

(deftest "/clear and /fork: what is typed on the way stays in the composer, and is no draft of the session left"
  (def [model post] (told "along one"))
  (def old (model :session-id))
  (set delay 2)
  (typed post "/clear\rnew idea")
  (check (wait-until |(not= old (model :session-id)) 20) "the new session opens")
  (check (= "new idea" (draft model)) (string "the words came along: " (draft model)))
  (check (nil? (get (model :prompt-stashes) old)) "none waits in the session left")
  (check (= "New session: ctrl+s lists the one before" (said model)) (said model))
  (def [model post] (told "along two"))
  (def old (model :session-id))
  (set delay 2)
  (typed post "/fork\rfork idea here")
  (check (wait-until |(not= old (model :session-id)) 20) "the fork opens")
  (check (= "fork idea here" (draft model)) (string "the words came along: " (draft model)))
  (check (nil? (get (model :prompt-stashes) old)) "none waits in the parent")
  # Another line is held till the fork's turns are in, then goes there.
  (array/push (m :script) {:text "forked answer"})
  (typed post "\r")
  (check (wait-until |(and (idle? model) (some |(= "forked answer" ($ :text)) (ig/transcript-rows (model :state)))) 40) "answered in the fork")
  (check (= (model :session-id) (get-in (started "fork idea here") [0 "session_id"])) "whose turn it is")
  (check (deep= @["along two" "fork idea here"] (prompts model)) (string/format "under the turns it carries: %j" (prompts model))))

(deftest "/resume ID, then a prompt at once: it goes to the session asked for"
  (def [there _] (told "resume target"))
  (def target (there :session-id))
  (def [model post] (told "resume origin"))
  (set delay 2)
  (array/push (m :script) {:text "resumed answer"})
  (typed post (string "/resume " target "\rresume more\rand a draft"))
  (check (wait-until |(and (= target (model :session-id)) (idle? model) (some |(= "resumed answer" ($ :text)) (ig/transcript-rows (model :state)))) 40)
         "answered there")
  (check (= target (get-in (started "resume more") [0 "session_id"])) "in the session asked for")
  (check (deep= @["resume target" "resume more"] (prompts model)) (string/format "%j" (prompts model)))
  (check (= "and a draft" (draft model)) (string "the draft typed after it stays: " (draft model))))

(deftest "a session left before its replay arrives draws nothing in the next, and its prompt waits there"
  (def [there _] (told "mix target"))
  (def target (there :session-id))
  (def [model post] (told "mix origin"))
  (def old (model :session-id))
  (set delay 0.5)
  (typed post (string "/undo\r/resume " target "\r"))
  (check (wait-until |(and (= target (model :session-id)) (idle? model) (not (empty? (prompts model)))) 30) "the other session opens")
  (ev/sleep 1.5)
  (check (deep= @["mix target"] (prompts model)) (string/format "with its own turn alone: %j" (prompts model)))
  (check (= "mix target" (paint/session-display-title model nil)) (string/format "under its own name: %j" (paint/session-display-title model nil)))
  (check (= "" (draft model)) (string "the undone prompt is not another session's draft: " (draft model)))
  (check (= "mix origin" (get-in model [:prompt-stashes old :text])) "it waits in the one it was undone in")
  # And onto a new one.
  (def [model post] (told "mix again"))
  (def old (model :session-id))
  (set delay 0.5)
  (typed post "/undo\r/clear\r")
  (check (wait-until |(and (not= old (model :session-id)) (idle? model)) 30) "a new session opens")
  (ev/sleep 1.5)
  (check (paint/home-screen? model) (string/format "empty: %j" (map |($ :text) (ig/transcript-rows (model :state)))))
  (check (nil? (paint/session-display-title model nil)) (string/format "with no name: %j" (paint/session-display-title model nil))))

(deftest "opened, left and opened again before its first replay came: each turn shows once"
  (def [there _] (told "twice target"))
  (def [model post] (told "twice origin"))
  (def old (model :session-id))
  (set delay 0.5)
  (post @{:type :session-switched :session-id (there :session-id)})
  (post @{:type :session-switched :session-id old})
  (post @{:type :session-switched :session-id (there :session-id)})
  (check (wait-until |(and (idle? model) (not (empty? (prompts model)))) 20) "it opens")
  (ev/sleep 1.5)
  (check (deep= @["twice target"] (prompts model)) (string/format "%j" (prompts model))))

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

(deftest "Esc gives a line held for the session on its way back; a move that fails gives it back too"
  (def was commands/lane-call)
  (var answer nil)
  (set commands/lane-call (fn [model cmd then &] (set answer then)))
  (def model (tm/make-model :session-id "s-old"))
  (frame/update model (msg/window-size 100 30))
  (ig/ingest-submitted-prompt (model :state) "hi" :prompt-id "c-1")
  (defn enter [text] (each b text (frame/update model (msg/key (string/from-bytes b)))) (frame/update model (msg/key :enter)))
  (enter "/clear")
  (enter "say ok")
  (check (= "" (draft model)) "held")
  (frame/update model (msg/key :escape))
  (check (= "say ok" (draft model)) (string "Esc: " (draft model)))
  (check (= "Not sent: it is back in the composer" (said model)) (said model))
  (frame/update model (msg/key :enter))
  (enter "/status")
  (answer model @{"status" "rejected" "message" "the gateway did not answer"})
  (check (= "say ok" (draft model)) (string "the prompt is back, no command joined to it: " (draft model)))
  (check (= "/status" (first (model :prompt-history))) "the command waits in the history")
  (check (= "the gateway did not answer" (string/ascii-lower (said model))) (said model))
  (check (and (nil? (model :move)) (= "s-old" (model :session-id))) "and the shell is where it was")
  # Another session picked meanwhile: the late answer moves nobody.
  (enter "")
  (editor/reset (model :editor))
  (enter "/clear")
  (def late-answer answer)
  (frame/switch-session model "s-picked")
  (late-answer model @{"response" @{"session_id" "s-made"}})
  (check (= "s-picked" (model :session-id)) "the session picked since stays")
  (set commands/lane-call was))

(deftest "a draft typed for a session that kept one of its own: neither is lost"
  (def model (tm/make-model :session-id "s-a"))
  (frame/update model (msg/window-size 100 30))
  (editor/insert (model :editor) "waiting here")
  (frame/switch-session model "s-b")
  (def move (prompt-stash/begin-move model "Opening the session…"))
  (editor/insert (model :editor) "typed on the way")
  (prompt-stash/arrive model move)
  (frame/switch-session model "s-a")
  (check (= "typed on the way" (draft model)) (draft model))
  (frame/switch-session model "s-b")
  (frame/switch-session model "s-a")
  (check (= "waiting here\n\ntyped on the way" (draft model)) (draft model)))

(defn running
  "A shell whose session runs a long turn on PROMPT, its lane knowing its
  store as the TUI's does: [MODEL POST]."
  [prompt]
  (def [model post] (told (string "before " prompt)))
  (put (model :client) :store-path store-path)
  (array/push (m :script) {:text (string/repeat "slow " 200) :chunk-delay 0.1})
  (typed post (string prompt "\r"))
  (check (wait-until |(and (model :turn-in-flight) (not (empty? (started prompt)))) 20) (string prompt " runs"))
  [model post])

(deftest "a stop holds back nothing sent after it: the next prompt goes at once, and /undo after it takes back that prompt"
  (def [model post] (running "stopped one"))
  (post (msg/key :escape))
  (check (wait-until |(idle? model) 10) "stopped")
  (array/push (m :script) {:text "quick"})
  (typed post "after esc\r")
  (check (wait-until |(not (empty? (started "after esc"))) 1.5) "begun while the stop's watch still waits")
  (check (wait-until |(and (idle? model) (some |(= "quick" ($ :text)) (ig/transcript-rows (model :state)))) 20) "answered")
  (typed post "/undo\r")
  (check (wait-until |(= "after esc" (draft model)) 10) (string "that prompt is back: " (draft model)))
  (check (wait-until |(not (index-of "after esc" (prompts model))) 1.5)
         (string/format "and its turn off the screen with it: %q" (prompts model)))
  (check (index-of "stopped one" (prompts model)) "the stopped turn stays"))

(deftest "Esc on a prompt whose turn has not begun stops it as it begins"
  (def [model post] (told "early one"))
  (set delay 0.7)
  (array/push (m :script) {:text (string/repeat "slow " 200) :chunk-delay 0.1})
  (typed post "too soon\r")
  (post (msg/key :escape))
  (check (wait-until |(= "Stops as soon as the gateway takes the prompt" (said model)) 0.6) (said model))
  (check (wait-until |(find (fn [e] (= (get e "turn_id") (get (first (started "too soon")) "turn_id"))) (facts "turn.cancelled")) 10)
         "its turn is cancelled")
  (check (wait-until |(idle? model) 10))
  (set delay 0))

(deftest "a stop asked before the turn began: only that prompt's turn is stopped, its start read in a replay too"
  (def sent @[])
  (def lane @{:session-id "s-1" :awaiting @{} :conn {:send (fn [f] (array/push sent (f "command")))}})
  (def model (tm/make-model :session-id "s-1" :client lane))
  (frame/update model (msg/window-size 100 30))
  (defn enter [text]
    (editor/insert (model :editor) text)
    (frame/update model (msg/key :enter)))
  (defn begun [turn id] @{"event" @{"type" "turn.started" "payload" @{} "metadata" @{"turn_id" turn "command_id" id "occurred_at" "2026-12-11T00:00:00Z"}}})
  (defn stops [payload]
    (def [_ cmd] (frame/update model @{:type :gateway-frame :frame @{"payload" payload}}))
    (array/clear sent)
    (each c (if (indexed? cmd) cmd [cmd]) (when c (c)))
    (map |($ "turn_id") (filter |(= "cancel_turn" ($ "type")) sent)))
  (enter "one")
  (frame/update model (msg/key :escape))
  (def id (model :pending-command-id))
  (check (deep= @[] (stops @{"type" "session_stream_event" "frame" (begun "t-other" "c-other")})) "another shell's turn runs on")
  (put model :turn-in-flight nil)
  (check (deep= @["t-mine"] (stops @{"type" "session_stream_resumed" "session_id" "s-1" "accumulated_frames" @[(begun "t-mine" id)]
                                     "replay_chunk_index" 0 "replay_chunk_final" true})) "this prompt's is stopped")
  (check (model :stopping))
  (put model :turn-in-flight nil)
  (put model :stopping nil)
  (enter "two")
  (check (deep= @[] (stops @{"type" "session_stream_event" "frame" (begun "t-two" (model :pending-command-id))})) "the next one is not"))

(deftest "a stop still on its way to a gateway that serves others names no process to end, one that serves nobody does"
  (def patience frame/stop-patience)
  (def [model post] (running "held stop"))
  (def lane (model :client))
  (def send (get-in lane [:conn :send]))
  (put-in lane [:conn :send] (fn [f] (unless (= "cancel_turn" (get-in f ["command" "type"])) (send f))))
  (defer (set frame/stop-patience patience)
    (set frame/stop-patience [0.2 0.2 1])
    (post (msg/key :escape))
    (ev/sleep 2)
    (check (= :asked (model :stopping)) "asked, not answered")
    (check (not (string/find "end process" (said model))) (said model))
    (check (model :turn-in-flight) "and the turn is let be")
    (unless (not-on-windows "a gateway held still" "no signals")
      (def pid (string (get (store/read-owner store-path) "pid")))
      (os/execute ["kill" "-STOP" pid] :p)
      (check (wait-until |(string/find (string "end process " pid) (said model)) 10) (said model))
      (os/execute ["kill" "-CONT" pid] :p))
    (put-in lane [:conn :send] send)
    (gw/cancel-turn lane (model :turn-in-flight))
    (check (wait-until |(idle? model) 20) "stopped in the end")))

(deftest "/undo right behind a prompt is refused as a turn's running, and takes back no turn before it"
  (def [model post] (told "kept turn"))
  (def sid (model :session-id))
  (set delay 1)
  (array/push (m :script) {:text "second answer"})
  (typed post "next turn\r/undo\r")
  (check (wait-until |(= "A turn is running: Esc stops it, then /undo" (said model)) 0.9) (said model))
  (check (= "/undo" (util/trim (draft model))) (draft model))
  (check (wait-until |(and (idle? model) (some |(= "second answer" ($ :text)) (ig/transcript-rows (model :state)))) 30) "the prompt runs")
  (check (deep= @["kept turn" "next turn"] (prompts model)) (string/format "after the turn before it: %j" (prompts model)))
  (check (empty? (filter |(= sid ($ "session_id")) (facts "session.head_moved"))) "the head was not moved"))

(deftest "an open /tree, and the moves picked in it, follow a head moved in another shell"
  (def [model post] (told "shared one"))
  (def sid (model :session-id))
  (array/push (m :script) {:text "answer to shared two"})
  (typed post "shared two\r")
  (check (wait-until |(and (idle? model) (= 2 (length (prompts model)))) 30) "two turns")
  (def other (client/connect (serving-port store-path 60) :client-id "nodecode-other"))
  ((other :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]}})
  (defn move [direction]
    (def r (client/command other {"type" "navigate_checkpoint" "session_id" sid "direction" direction}))
    (check (= "accepted" (r "status")) (string/format "%j" r)))
  (put (model :client) :port (serving-port store-path 60))
  (defn head [] (when-let [r (find |(get-in $ [:value :head-p]) (get (model :dialog) :rows []))] (get-in r [:value :summary])))
  (defn on [] (get (dialog/picker-highlighted-value (model :dialog)) :summary))
  (defer ((other :close))
    (typed post "/tree\r")
    (check (wait-until |(= "shared two" (head)) 20) "the tree opens on the head")
    (move "undo")
    (check (wait-until |(= "shared one" (head)) 20) (string/format "HEAD moves in the open tree: %q" (head)))
    (check (= "shared two" (on)) (string/format "the highlight stays: %q" (on)))
    # Its moves now lead back to it.
    (post (msg/key :enter))
    (check (wait-until |(= "Checkpoint" (get (model :dialog) :title)) 10) "its moves open")
    (check (= "Continue from this turn" (get-in model [:dialog :rows 0 :label])) (string/format "%q" (get-in model [:dialog :rows 0 :label])))
    # The head moved under them: the tree is back, saying why, and moves nothing.
    (move "redo")
    (check (wait-until |(and (= "Session tree" (get (model :dialog) :title)) (= "shared two" (head))) 20)
           (string/format "%q" (get (model :dialog) :title)))
    (check (= "The session moved to another turn meanwhile: pick again" (said model)) (said model))
    (post (msg/key :escape))
    (check (wait-until |(nil? (model :dialog)) 10) "Esc closes the tree")))

(deftest "the organism killed with a steer waiting and a prompt sent: both come back to the composer, said"
  (def [model post] (told "lost one"))
  (def lane (model :client))
  (array/push (m :script) {:text (string/repeat "slow " 200) :chunk-delay 0.1})
  (typed post "lost slow\r")
  (check (wait-until |(model :turn-in-flight) 20) "a turn runs")
  (typed post "also say kiwi\r")
  (check (wait-until |(find |(= :pending-input ($ :kind)) (ig/transcript-rows (model :state))) 5) "the line joins it")
  (ev/sleep 0.3)
  # The turn resumed in the next organism is answered at once.
  (os/proc-kill proc false :kill)
  (check (wait-until |(model :disconnected) 20) "the connection is lost")
  # As the reconnect ladder says it (tui/gateway), this lane having none.
  (post @{:type :gateway-lost})
  (array/push (m :script) {:text "resumed end"} {:text "resumed end"})
  (serve)
  (put lane :conn (late (client/connect (serving-port store-path 60) :client-id "nodecode-tui")))
  (put lane :closed false)
  (((model :program) :reader))
  (post @{:type :gateway-reattached})
  (check (wait-until |(= "also say kiwi" (draft model)) 30) (string "the steer is back: " (draft model)))
  (check (= "Not sent before the connection was lost: it is back in the composer" (said model)) (said model))
  (check (not (find |(= "lost slow" (string/trim $)) (string/split "\n" (draft model)))) "the turn's own prompt was taken")
  (try (os/proc-kill proc false :kill) ([_] nil)))

(deftest "a prompt a lost connection left unread comes back with its paste; one the gateway holds does not"
  (def model (tm/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (composer/attach-composer-paste model (string/join (seq [i :range [0 12]] (string "line " i)) "\n"))
  (editor/insert (model :editor) "say ok")
  (def text (draft model))
  (frame/update model (msg/key :enter))
  (def id (model :pending-command-id))
  (defn lose [] (frame/update model @{:type :gateway-lost}) (frame/update model @{:type :gateway-reattached}))
  (defn replay [pending]
    (frame/update model @{:type :gateway-frame :frame @{"payload" @{"type" "session_stream_resumed" "session_id" "s-1" "accumulated_frames" @[]
                                                                    "replay_chunk_index" 0 "replay_chunk_final" true "pending_prompts" pending}}}))
  (lose)
  (replay @[@{"prompt_id" id "text" "say ok"}])
  (check (= "" (draft model)) "still queued there: not given back")
  (lose)
  (replay @[])
  (check (= text (draft model)) (string "gone from there: back as typed: " (draft model)))
  (check (string/find "line 11" (composer/expand-composer-pastes model (draft model))) "its paste whole")
  (check (= "Not sent before the connection was lost: it is back in the composer" (said model)) (said model)))

(deftest "the gateway back, the conversation stays on the screen till its replay takes its place, and a prompt sent meanwhile too"
  (def model (tm/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (defn event [n type payload] @{"event" @{"type" type "payload" payload "metadata" @{"turn_id" "t-1" "log_position" n "occurred_at" "2026-12-11T00:00:00Z"}}})
  (def log @[(event 1 "turn.started" @{"input" "first words"})
             (event 2 "turn.input_committed" @{"message" "first words" "kind" "prompt"})
             (event 3 "turn.completed" @{})])
  (defn replay []
    (frame/update model @{:type :gateway-frame :frame @{"payload" @{"type" "session_stream_resumed" "session_id" "s-1" "title" "The name" "accumulated_frames" log
                                                                    "replay_chunk_index" 0 "replay_chunk_final" true "pending_prompts" @[]}}}))
  (replay)
  (check (deep= @["first words"] (prompts model)) (string/format "%q" (prompts model)))
  (frame/update model @{:type :gateway-lost})
  (frame/update model @{:type :gateway-reattached})
  (check (= "Reconnected" (said model)) (said model))
  (check (deep= @["first words"] (prompts model)) (string/format "still there: %q" (prompts model)))
  (check (not (paint/home-screen? model)) "no landing")
  (check (= "The name" (model :session-title)) "its name too")
  (editor/insert (model :editor) "sent since")
  (frame/update model (msg/key :enter))
  (def id (model :pending-command-id))
  (replay)
  (check (deep= @["first words" "sent since"] (prompts model)) (string/format "once each, in order: %q" (prompts model)))
  # Refused after all, it comes back.
  (frame/update model @{:type :gateway-frame :frame @{"payload" @{"type" "gateway_turn_command_result"
                                                                  "result" @{"status" "rejected" "command" "start_turn" "command_id" id "message" "no room"}}}})
  (check (= "sent since" (draft model)) (draft model)))

(deftest "a prompt refused while the gateway was away is no longer told so once it is back"
  (def model (tm/make-model :session-id "s-1"))
  (frame/update model (msg/window-size 100 30))
  (frame/update model @{:type :gateway-lost})
  (editor/insert (model :editor) "while dead")
  (frame/update model (msg/key :enter))
  (check (= "Not connected: your prompt is kept; send it once reconnected" (said model)) (said model))
  (frame/update model @{:type :gateway-reattached})
  (check (= "Reconnected" (said model)) (said model))
  (check (= "while dead" (draft model)) "kept"))

(try (os/proc-kill proc false :kill) ([_] nil))
(finish)
