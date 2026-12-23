# test-channel-rooms.janet -- what a room sets for itself and what an
# answer says of itself, on Telegram against a loopback Bot API: /sethome
# and the home channel hearing a pairing request, /voice's replies, the
# room's /models picker and /think, the backups card, channels.<id>.agents
# and routes with /agent, a command's dialog drawn as a card with a row
# that asks for its text by force reply, answer_words cutting a long answer
# down with the whole one riding as a file, and the waiting mark
# (channel_answer_waits) written beside the answer's messages; the asks a
# stop leaves waiting, written down and taken back.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/turn)
(import /nodecode/restart)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "channel-rooms"))
(def provider (mock/start @[]))
(def token-file (util/path-join home "tg-token"))
(spit token-file "123456:SECRET-token-value")
(def agent-folder (util/path-join home "work"))
(util/mkdirp agent-folder)

(def updates @[])
(var next-id 1000)
(var queued-lag 0) # seconds the mock takes to answer a waiting line's post
(def id-of-md @{}) # markdown sent -> the message id the mock gave it
(def tg
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (string/has-suffix? "/getMe" path) [200 @{"ok" true "result" @{"id" 777 "username" "nodecode_bot" "is_bot" true}}]
        (string/has-suffix? "/getUpdates" path)
        (do (def out (array/slice updates))
          (array/clear updates)
          (when (empty? out) (ev/sleep 0.05))
          [200 @{"ok" true "result" out}])
        (or (string/has-suffix? "/sendRichMessage" path) (string/has-suffix? "/sendDocument" path)
            (string/has-suffix? "/sendPhoto" path) (string/has-suffix? "/editMessageText" path))
        (do (def id (++ next-id))
          (when-let [md (get-in req [:json "rich_message" "markdown"])]
            (put id-of-md md (or (get-in req [:json "message_id"]) id)))
          (when (string/find "Queued" (get-in req [:json "rich_message" "html"] "")) (ev/sleep queued-lag))
          [200 @{"ok" true "result" @{"message_id" id}}])
        [200 @{"ok" true "result" true}]))))

(def section
  @{"token_file" token-file "allowed_users" ["42" "99"] "owner" ["42"] "api_base" (tg :url)
    "get_updates_timeout_seconds" 0 "poll_interval_ms" 25 "status_update_ms" 250
    "agents" @{"scout" @{"folder" agent-folder "prompt" "Answer like a scout." "skills" ["maps"]}
               "clerk" @{"model" "m2" "provider" "mock"}}
    "routes" [@{"agent" "scout" "user" "99"}]})

(mock-config home (provider :url) "anthropic"
             {"channels" {"telegram" section}
              "providers" {"mock" {"sdk" "anthropic" "base_url" (provider :url) "api_key" "k" "models" ["m1" "m2"]}
                           "other" {"sdk" "anthropic" "base_url" (provider :url) "api_key" "k" "models" ["o1"]}}})
(boot/start (util/path-join home "history.jsonl"))

(cells/install "channel-telegram")
# The kit as loaded now: a restart of the channels below loads it afresh.
(defn- kit [] (get-in cells/state [:cells "channel-kit" :env]))
(defn k [sym] (get-in (kit) [sym :value] (get-in (kit) [sym :ref 0])))
(defn set-k [sym value] (put-in (kit) [sym :ref 0] value))

(defn message [id text &named from chat chat-type reply-to]
  (def m @{"message_id" id "text" text "date" (math/floor (os/time))
           "chat" @{"id" (or chat 42) "type" (or chat-type "private")}
           "from" @{"id" (or from 42) "username" (if (= from 99) "bob" "ada") "is_bot" false}})
  (when reply-to (put m "reply_to_message" @{"message_id" reply-to "text" "?" "from" @{"id" 777 "is_bot" true}}))
  m)

(var update-id 1)
(defn push-update [u] (array/push updates (merge-into @{"update_id" (++ update-id)} u)))
(defn deliver [msg] (push-update @{"message" msg}))
(defn press [data &named message-id from]
  (push-update @{"callback_query" @{"id" (string "q" (++ update-id)) "data" data
                                     "from" @{"id" (or from 42) "username" (if (= from 99) "bob" "ada")}
                                     "message" @{"message_id" (or message-id 1) "chat" @{"id" 42 "type" "private"}}}}))

(defn posts [] [;(channel-mock/calls tg "/sendRichMessage") ;(channel-mock/calls tg "/editMessageText")])
(defn md-of [req] (get-in req [:json "rich_message" "markdown"] ""))
(defn said [words] (find |(string/find words (md-of $)) (posts)))
(defn buttons [req] (seq [row :in (get-in req [:json "reply_markup" "inline_keyboard"] []) b :in row] b))
(defn button [req words] (find |(string/find words ($ "text")) (buttons req)))
(def room "telegram-42")

(defmacro check-error
  "Check that FORM raises an error whose text carries WORDS."
  [words form]
  ~(check (string/find ,words (try (do ,form "no error") ([e] (string ((k 'refusal-text) e))))) ,(string "refused: " words)))

(deftest "the lane runs"
  (check (wait-until |(string/find "telegram: running, connected" (cells/run-command "channels" "" "s")) 5)))

(deftest "/sethome: a dialog card, here, and the home channel hears a pairing request"
  (deliver (message 10 "/sethome"))
  (check (wait-until |(said "## Home channel") 10) "bare /sethome draws its dialog as a card")
  (def card (said "## Home channel"))
  (check (string/find "no home channel" (md-of card)))
  (def make (button card "Make this channel home"))
  (check make "a row that runs a line is a button")
  (press (make "callback_data") :message-id 1001)
  (check (wait-until |(said "this is the home channel now") 10) "the press runs /sethome here")
  (def [host] ((k 'room-host) room))
  (check (= "42" (((k 'home-target) host) :channel-id)))
  ((k 'tell-operator) "telegram: someone asks to be let in" :host host)
  (check (wait-until |(said "someone asks to be let in") 10) "the operator's word is said in the home channel")
  (check (string/find "this is the home channel" (((k 'sethome-command) "" room) 0)) "bare /sethome there says so")
  (check (string/find "telegram: home is channel 42" ((k 'sethome-command) "" "shell-session")) "a shell hears every home"))

(deftest "the boot's note: the model's words of it, said in the home channel"
  (check (nil? (restart/back-note nil 1)) "a home's first boot has nothing to come back from")
  (def now (os/time))
  (check (= "nodecode is running again after 5m away: it restarted for an update. It picks up the turn the stop cut off."
            (restart/back-note @{"started" 1 "stopped" (- now 300) "why" "an update"} 1 now)))
  (check (= "nodecode is running again after 2h away. It picks up 3 turns the stop cut off."
            (restart/back-note @{"started" 1 "stopped" (- now 7300) "why" "quit"} 3 now)) "a quit is not told")
  (check (= "nodecode is running again." (restart/back-note @{"started" 1} 0 now)) "a run that died left no gap")
  (array/clear (provider :notes))
  (def words (restart/say-note "nodecode is running again after 5m away."))
  (check (= "Back on my feet, none the worse for the nap." words) "the model's words")
  (check (string/find "nodecode is running again after 5m away." ((last (provider :notes)) :body)) "of the note")
  (check (= words (organism/note)) "fresh for a client that attaches")
  (check (wait-until |(said "Back on my feet, none the worse for the nap.") 10) "and said in the home channel")
  (def posts-before (length (posts)))
  (put organism/state :note nil)
  (restart/say-note "nodecode is running again after 5m away.")
  (ev/sleep 0.3)
  (check (= posts-before (length (posts))) "the same words are said there once")
  (config/set-in! ["welcome" "note"] false)
  (def calls (length (provider :notes)))
  (check (nil? (restart/say-note "nodecode is running again.")) "welcome.note off: nothing is said")
  (check (= calls (length (provider :notes))) "and no model is asked")
  (config/set-in! ["welcome" "note"] nil))

(deftest "/voice: a room's voice messages"
  (check (= "voice: every answer here comes with a voice message too, below the words." ((k 'set-voice-replies) room "tts")))
  (check (= "tts" ((k 'room-voice-replies) room)))
  (def [text dialog] ((k 'voice-command) "" room))
  (check (string/find "voice for every answer" text))
  (check (= "●" ((find |(= "/voice tts" ($ :line)) (dialog :rows)) :mark)) "the room's mode is marked")
  (def [ok why] (try [true ((k 'voice-command) "join" room)] ([e] [false (string e)])))
  (check (and (not ok) (= "/voice has no choice named “join”: it takes off, on, tts or replies." why)) (string "no voice lane, no join; the choices named: " why))
  (def [ok why] (try [true ((k 'voice-command) "ZZ" room)] ([e] [false (string e)])))
  (check (and (not ok) (string/has-prefix? "/voice has no choice named “ZZ”: " why)) (string "a word it does not take is quoted as typed: " why))
  (put (k 'voice-verbs) "join" (fn [args r] (string "joined for " r)))
  (check (= (string "joined for " room) ((k 'voice-command) "join" room)) "a voice lane's verb runs")
  ((k 'set-voice-replies) room "off"))

(deftest "/models: the picker card, a pick for this room alone, and its effort"
  (deliver (message 20 "/models"))
  (check (wait-until |(said "## Model Picker") 10))
  (def card (said "## Model Picker"))
  (check (string/find "Current model: mock/m1" (md-of card)))
  (def other (button card "other"))
  (check other "a menu of the providers")
  (check (button card "Backups (0)"))
  (press (other "callback_data") :message-id 1002)
  (check (wait-until |(said "Select a other model") 10) "a provider's models")
  (def models (said "Select a other model"))
  (press ((button models "o1") "callback_data") :message-id 1002)
  (check (wait-until |(said "runs other/o1 from its next ask") 10) "picked for this room")
  (check (said "## Reasoning Effort") "a pick asks its effort")
  (def [host target] ((k 'room-host) room))
  (check (deep= ["other" "o1" :room] ((k 'lane-model) host room target nil)))
  (check (= "mock" ((config/get-in ["general" "default_model"]) "provider")) "the organism's default is unchanged")
  (check (string/find "uses other/o1 at high" ((k 'room-effort-command) host room target nil "high")))
  (check (= "high" ((k 'lane-effort) host room target)))
  (check-error "not a reasoning effort" ((k 'room-effort-command) host room target nil "loud"))
  (check-error "no configured provider lists" ((k 'room-models-command) host room target nil "nope"))
  # An ask here runs on the room's pick.
  (array/push (provider :script) {:text "fine."})
  (deliver (message 21 "which model?"))
  (check (wait-until |(said "fine.") 15))
  (def lane (find |(string/has-prefix? (string room "-m21") $) (keys (host :lanes))))
  (def s (store/session (organism/store) lane))
  (check (deep= ["other" "o1" "high"] [(s "provider") (s "model") (s "effort")]) "the lane is pinned to the room's model")
  (check (string/find "runs the organism's default" ((k 'room-models-command) host room target nil "default")))
  ((k 'set-room-effort) host room nil))

(deftest "the backups card: a slot set, a test, the chain written"
  (def [host target] ((k 'room-host) room))
  (def [text controls] ((k 'room-models-command) host room target nil "backups 1 other o1"))
  (check (string/find "1. other/o1" text))
  (check (deep= @[@{"provider" "other" "model" "o1"}] (config/get-in ["failover" "chain"])))
  (set-k 'probe-model (fn [p m] [true nil 0.25]))
  (def [tested] ((k 'backups-command) ["test"] ["mock" "m1"]))
  (check (string/find "✅ answered in 0.2" tested))
  (check (= :menu (get-in controls [0 0])) "a menu per backup")
  ((k 'backups-command) ["1" "none"] ["mock" "m1"])
  (check (empty? (config/get-in ["failover" "chain"]))))

(deftest "agents and routes: a route, /agent hands the room over, the agent's standing words"
  (def [host target] ((k 'room-host) room))
  (check (= 2 (length (host :agents))))
  (check (deep= ["scout" :route] (tuple/slice ((k 'agent-for) host room target @{"user_id" "99"}) 0 2)) "bob's route")
  (check (nil? (((k 'agent-for) host room target @{"user_id" "42"}) 0)) "ada's: the channel itself")
  (def [text dialog] ((k 'agent-command) "" room @{"user_id" "42"}))
  (check (string/find "answered by the channel itself" text))
  (check (string/find "agents: clerk, scout" text))
  (check (= 3 (length (dialog :rows))))
  (check (string/find "answered by agent clerk" ((k 'agent-command) "clerk" room)))
  (check (deep= ["clerk" :room] (tuple/slice ((k 'agent-for) host room target @{"user_id" "99"}) 0 2)) "a room's hand beats a route")
  (check (deep= ["mock" "m2" :agent] ((k 'lane-model) host room target ((k 'agent-of) host "clerk"))) "the agent's model")
  ((k 'agent-command) "scout" room)
  (array/push (provider :script) {:text "scouted."})
  (deliver (message 30 "where now?"))
  (check (wait-until |(said "scouted.") 15))
  (def req (last (provider :requests)))
  (check (string/find "Answer like a scout." (json/encode (req :json))) "the agent's prompt rides the contract")
  (def lane (find |(string/has-prefix? (string room "-m30") $) (keys (host :lanes))))
  (check (= agent-folder ((store/session (organism/store) lane) "cwd")) "the lane works in the agent's folder")
  (check (string/find "answered by" ((k 'agent-command) "default" room)))
  (check-error "no agent ghost" ((k 'agent-command) "ghost" room))
  (check-error "type /agent there" ((k 'agent-command) "" "s-not-a-room"))
  (check-error "a provider needs its model" ((k 'agent-entry) "telegram" "x" @{"provider" "mock"}))
  (check-error "matches nothing" ((k 'route-entry) "telegram" 0 @{"agent" "scout"} (host :agents))))

(deftest "/agent while a turn still runs: the next line opens a lane in the new agent's folder, the old lane goes when its turn is over"
  (def [host] ((k 'room-host) room))
  (defn lane-of [id] ((host :lanes) (string room "-m" id)))
  (defn cwd-of [id] (get (store/session (organism/store) (string room "-m" id)) "cwd"))
  # The turn's answer is held until the room was handed over and answered.
  (var go false)
  (array/push (provider :script) {:fn (fn [_] (wait-until (fn [] go) 60) {:text "the old agent is done."})})
  (deliver (message 31 "take your time"))
  (check (wait-until |(and (empty? (provider :script)) (get (lane-of 31) :active-turn-id)) 15) "the turn runs")
  ((k 'agent-command) "scout" room)
  (check (lane-of 31) "the running turn keeps its lane")
  (array/push (provider :script) {:text "scouted anew."})
  (deliver (message 32 "and now?"))
  (check (wait-until |(said "scouted anew.") 15) "the next line does not steer the old agent's turn")
  (check (= agent-folder (cwd-of 32)) "it is answered in the agent's folder")
  (check (not= agent-folder (cwd-of 31)))
  (set go true)
  (check (wait-until |(said "the old agent is done.") 15) "the old turn still answers")
  (check (wait-until |(nil? (lane-of 31)) 15) "and then its lane goes")
  (check (lane-of 32) "the new one stays")
  ((k 'agent-command) "default" room))

(deftest "a command's dialog row that asks for its text asks by force reply, and the reply runs it"
  (def src (util/path-join home "src" "asker"))
  (util/mkdirp src)
  (spit (util/path-join src "cell.jdn") (string/format "%j" {:name "asker" :version "0.1.0"}))
  (spit (util/path-join src "cell.janet") ```
(var seen @[])
(define-cell asker
  :command ["greet" (fn [args sid]
                      (array/push seen args)
                      (if (empty? args)
                        ["greeting" (list-dialog :title "Greet" :summary "say hello"
                                                 :rows [(ask-row "Name" "a name" "/greet" :placeholder "who")
                                                        (run-row "Everyone" "/greet everyone")])]
                        (string "hello " args)))
            "greet someone"])
```)
  (check (= :loaded ((cells/install src) :status)))
  (deliver (message 40 "/greet"))
  (check (wait-until |(said "## Greet") 10))
  (def card (said "## Greet"))
  (def name (button card "Name…"))
  (check name "a row that asks says so with its ellipsis")
  (press (name "callback_data") :message-id 1003)
  (check (wait-until |(said "**Name**: reply to this message with it") 10) "a message asks for the text")
  (def asking (said "**Name**: reply to this message with it"))
  (check (= true (get-in asking [:json "reply_markup" "force_reply"])) "by force reply")
  (check (= "who" (get-in asking [:json "reply_markup" "input_field_placeholder"])))
  (def asked-id (- next-id 0))
  (deliver (message 41 "Grace" :reply-to asked-id))
  (check (wait-until |(said "hello Grace") 10) "the reply runs the row's line with the text"))

(deftest "answer_words: a long answer is cut down by its own model, the whole one riding as a file"
  (def [host] ((k 'room-host) room))
  (put host :answer-words 5)
  (check (string/find "at most 5 words" ((k 'answer-cap-paragraph) host)))
  (check (= 3 ((k 'answer-word-count) "FINAL ANSWER\none two\n```\nnot words\n```\nthree")))
  (set-k 'shorten-call (fn [sid instruction text] "Short: it works."))
  (array/push (provider :script) {:text "This answer goes on and on, far past the five words the room allows."})
  (deliver (message 50 "long one?"))
  (check (wait-until |(not (empty? (channel-mock/calls tg "/sendDocument"))) 15) "the whole answer rides as a file")
  (def sent-doc (last (channel-mock/calls tg "/sendDocument")))
  (check (string/find "Short: it works." (string (channel-mock/part sent-doc "caption") (md-of sent-doc) (json/encode (or (sent-doc :json) {}))
                                                 (string/format "%j" (sent-doc :parts))))
         "the shortened answer posts with it")
  (check (string/find "far past the five words"
                      (get (channel-mock/part (last (channel-mock/calls tg "/sendDocument")) "document") :content ""))
         "the file is the whole answer")
  (put host :answer-words 0))

(deftest "the waiting mark: a turn marks its answer, written beside its messages"
  (def [host] ((k 'room-host) room))
  (array/push (provider :script) {:tools [{:name "channel_answer_waits" :input {"question" "Ship it?"}}]})
  (array/push (provider :script) {:text "Ready. Ship it?"})
  (deliver (message 60 "ready?"))
  (check (wait-until |(said "Ready. Ship it?") 15))
  (def id (string (some (fn [[md i]] (when (string/find "Ready. Ship it?" md) i)) (pairs id-of-md))))
  (check (wait-until |(= "Ship it?" ((k 'answer-waiting) host "42" id)) 5) "the answer's message waits on its question")
  (check (nil? ((k 'answer-waiting) host "42" "1")) "another message waits on nobody"))

(deftest "the asks a stop leaves waiting wait again when the host is back"
  (def [host] ((k 'room-host) room))
  (def was (host :max-concurrent-turns))
  # No slot free: the ask waits on the line, written down as it waits.
  (put host :max-concurrent-turns 0)
  # The stop comes while the line is still being posted: it edits that line,
  # and posts no second one.
  (set queued-lag 0.5)
  (deliver (message 70 "summarize the logs"))
  (check (wait-until |(store/state-get (organism/store) "channel-telegram" "queued-asks") 10) "the waiting ask is written down")
  (def kept (json/decode (store/state-get (organism/store) "channel-telegram" "queued-asks")))
  (check (= 1 (length kept)))
  (check (string/find "summarize the logs" (get-in kept [0 "prompt"])) "with its prompt")
  (check (= "70" (get-in kept [0 "message"])) "and the message it answers")
  (defn card-saying [words] (find |(string/find words (get-in $ [:json "rich_message" "html"] "")) (posts)))
  (check (wait-until |(card-saying "Queued") 10) "its line is posted")
  # The stop: the line says the ask waits on, and it stays written down
  # with the line it shows.
  ((k 'hold-queued-lines) host)
  (set queued-lag 0)
  (check (not (some |(string/find "the bot stopped before this ran" (get-in $ [:json "rich_message" "html"] "")) (channel-mock/calls tg "/sendRichMessage")))
         "no second line is posted")
  (def line (get-in (json/decode (store/state-get (organism/store) "channel-telegram" "queued-asks")) [0 "status"]))
  (check line "the line it shows is written down")
  (check (find |(and (= line (string (get-in $ [:json "message_id"]))) (string/find "the bot stopped before this ran" (get-in $ [:json "rich_message" "html"] "")))
               (channel-mock/calls tg "/editMessageText"))
         "the waiting line says the bot stopped before it ran")
  (check (store/state-get (organism/store) "channel-telegram" "queued-asks") "still written down")
  # Back: a stale ask beside it is dropped, its line saying so.
  (def entries (json/decode (store/state-get (organism/store) "channel-telegram" "queued-asks")))
  (array/push entries (merge (entries 0) @{"lane" "telegram-42-m71" "message" "71" "status" "9071" "prompt" "old one"
                                           "queued" (- (os/time) 3600)}))
  (store/state-put (organism/store) "channel-telegram" "queued-asks" (json/encode entries))
  (put-in host [:book :pending] @[])
  (eachp [sid lane] (host :lanes) (when (string/has-suffix? "-m70" sid) (put (host :lanes) sid nil)))
  (put host :max-concurrent-turns was)
  (array/push (provider :script) {:text "The logs say all is well."})
  (check (= 1 ((k 'take-back-queued) host)) "one waits again")
  (check (nil? (store/state-get (organism/store) "channel-telegram" "queued-asks")) "taken off the record")
  (check (wait-until |(said "The logs say all is well.") 15) "the fresh one runs")
  (check (find |(and (= 9071 (get-in $ [:json "message_id"])) (string/find "the bot was down too long for this to run: ask again" (get-in $ [:json "rich_message" "html"] "")))
               (channel-mock/calls tg "/editMessageText"))
         "the stale one's line says to ask again"))

(deftest "a turn a restart of the channels cuts short is handed on: its line pauses, then its answer lands"
  (defn kit-now [sym] (let [env (get-in cells/state [:cells "channel-kit" :env])]
                        (get-in env [sym :value] (get-in env [sym :ref 0]))))
  # The line of a turn that runs, as the stop finds it (running-handoff):
  # the lane's turn is its digest's and the digest runs. The turn before,
  # answered but not yet finished on its worker, still holds the lane's
  # turn on a digest that has completed -- its line is settled, not paused.
  (defn running-lane []
    (when-let [[host] ((kit-now 'room-host) room)]
      (find |(let [d ($ :digest)]
               (and d ($ :active-turn-id) (= ($ :active-turn-id) (d :turn-id)) (= :running (d :phase)) (d :status-id)))
            (values (host :lanes)))))
  (defn edited [id words]
    (find |(and (= (string id) (string (get-in $ [:json "message_id"])))
                (string/find words (string (get-in $ [:json "rich_message" "html"] "") (md-of $))))
          (channel-mock/calls tg "/editMessageText")))
  # The call runs long enough that a slow machine still restarts the channels
  # while the turn runs: a turn already done leaves no line to pause.
  (array/push (provider :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 6)"}}]})
  (array/push (provider :script) {:text "Counted to three, slowly."})
  (deliver (message 80 "count slowly"))
  (check (wait-until running-lane 15) "the turn runs, its line posted")
  (def status (get-in (running-lane) [:digest :status-id]))
  (cells/restart-cells "channel-kit")
  (check (wait-until |(edited status "the bot stopped; this picks up where it left off") 10) "the stop pauses the running line")
  (check (wait-until |(said "Counted to three, slowly.") 20) "the answer lands after the restart")
  (check (wait-until |(edited status "Done in") 10) "on the line it had, settled")
  (check (wait-until |(nil? (store/state-get (organism/store) "channel-telegram" "interrupted-lanes")) 5)
         "nothing is left written down")
  # A turn the organism's own restart cut off: the boot resumes it, and the
  # lane taken back carries on with it -- its answer lands on the line it had.
  (def [host] ((kit-now 'room-host) room))
  (def session ((kit-now 'handoff-session) host))
  (def st (organism/store))
  (check (store/session st room) "the room's session is in the store")
  (def tid "t-cutoff1")
  (store/append st room "turn.input_committed"
                @{"role" "user" "message" "count again" "disposition" "started" "prompt-id" tid
                  "content" @[@{"type" "text" "text" "count again"}]} :turn-id tid)
  (store/append st room "turn.started" @{"input" "count again" "kind" "prompt"} :turn-id tid :schema-version 2)
  (store/state-put st session "interrupted-lanes"
                   (json/encode [@{"session" room "turn" tid "target" @{"channel-id" "42"} "room" room
                                   "prompt" "count again" "calls" 0 "started_at" (util/now-ms) "reactions" @[]
                                   "status" "9080" "trigger" "81" "owner" "42"}]))
  # As a boot finds it: the store's recovery pass, then the kit's start, then the dispatch.
  (turn/recover-interrupted-turns st)
  (def resumable (turn/hold-resumable (turn/recoverable-interrupted-turns st)))
  (check (= 1 ((kit-now 'take-back-lanes) host)) "the lane is taken back")
  (ev/sleep 0.5)
  (check (not (edited "9080" "ask again")) "a turn not yet resumed is not given up on")
  (array/push (provider :script) {:text "Counted again, after the restart."})
  (check (= [tid] (tuple ;(turn/start-recovery resumable))) "the boot resumes the turn")
  (check (wait-until |(said "Counted again, after the restart.") 20) "the resumed turn's answer lands")
  (check (wait-until |(edited "9080" "Done in") 10) "on the line it had, settled")
  (check (wait-until |(nil? (store/state-get st session "interrupted-lanes")) 5) "nothing is left written down"))

((provider :close))
((tg :close))
(deftest "/channels: a verb in any case runs; one it does not know is refused with its choices"
  (check-error "pair takes a code: /channels pair CODE" ((k 'channels-command) "PAIR" room))
  (def [ok why] (try [true ((k 'channels-command) "foo" room)] ([e] [false (string e)])))
  (check (and (not ok) (= "/channels has no choice named “foo”: it takes status, setup CHANNEL, pair CODE, unpair USER or paired." why)) (string "refused, the choices named: " why))
  (check (= "[status|setup CHANNEL|pair CODE|unpair USER|paired]" (get-in cells/state [:commands "channels" :args])) "its usage words")
  (check (= "[on|tts|off|replies]" (get-in cells/state [:commands "voice" :args])) "/voice names its choices"))

(deftest "/voice and /agent outside a room refuse with where to ask, never a session id"
  (def voice-why "voice messages are set in a chat room (Telegram, Slack, Discord): type /voice there; /gateway sets a channel up")
  (each verb ["" "on" "ON" "tts" "off" "replies"]
    (def [ok why] (try [true ((k 'voice-command) verb "s-not-a-room")] ([e] [false (string e)])))
    (check (and (not ok) (= voice-why why)) (string "/voice " verb " is refused, bare too: " why)))
  (def agent-why "who answers is set in a chat room (Telegram, Slack, Discord): type /agent there; /gateway sets a channel up")
  (each args ["" "foo" "default"]
    (def [ok why] (try [true ((k 'agent-command) args "s-not-a-room")] ([e] [false (string e)])))
    (check (and (not ok) (= agent-why why)) (string "/agent " args " is refused, bare too: " why)))
  (check (string/has-prefix? "How this room's answers come back: " (get-in cells/state [:commands "voice" :description]))
         "/voice's catalog line neither repeats its name nor uses --"))

(deftest "/channels setup outside a room answers for the channel it names"
  (def outside "s-not-a-room")
  (def one ((k 'channels-command) "setup TELEGRAM" outside))
  (check (string/has-prefix? "channels.telegram: " one) (string "telegram's own section: " one))
  (check (string/find "token_file (" one) "with its options")
  (check (not (string/find "channels.slack" one)) "and no other channel's")
  (def [ok why] (try [true ((k 'channels-command) "setup zz" outside)] ([e] [false (string e)])))
  (check (and (not ok) (string/has-prefix? "/channels has no channel named “zz”: setup takes " why) (string/find "telegram" why))
         (string "an unknown channel is refused, the channels named: " why))
  (def bare ((k 'channels-command) "setup" outside))
  (check (string/find "channels.telegram: " bare) "bare setup says each channel's state")
  (check (not (string/find "token_file (" bare)) "but not every option")
  (check (string/find "/gateway setup" bare) "and where to set one up")
  (check-error "unpair takes a user id: /channels unpair USER" ((k 'channels-command) "unpair" outside)))

(deftest "/channels setup names an off channel the same whatever ran before: off, and where to set it up"
  (def outside "s-not-a-room")
  (check (not= :loaded (get-in cells/state [:cells "channel-discord" :status])) "discord's cell is off here")
  (def off "channels.discord: off · /gateway setup discord sets it up")
  (check (= off ((k 'channels-command) "setup discord" outside)) "named while off, not refused")
  (def [ok why] (try [true ((k 'channels-command) "setup zz" outside)] ([e] [false (string e)])))
  (check (and (not ok) (string/find "discord, slack or telegram" why)) (string "every channel this build carries: " why))
  (check (string/find off ((k 'channels-command) "setup" outside)) "bare setup says it is off")
  # A section the cell declared once, while a setup had it on, lingers: it changes nothing.
  (def sections (k 'sections))
  (put sections "channels.discord" (merge (sections "channels.telegram") {:key "channels.discord" :path ["channels" "discord"]}))
  (check (= off ((k 'channels-command) "setup discord" outside)) "still off after a setup left it")
  (put sections "channels.discord" nil))

(deftest "/channels setup outside a room refuses words after the channel, as /cron and /wake do"
  (def [ok why] (try [true ((k 'channels-command) "setup telegram extra words" "s-not-a-room")] ([e] [false (string e)])))
  (check (and (not ok) (= "setup does not take “extra” “words”: /channels setup takes one channel" why))
         (string "the extra words are refused: " why)))

(deftest "/channels pair, unpair, paired and status refuse words after what they take, and status is the bare report"
  (def outside "s-not-a-room")
  (defn why-of [args] (try (do ((k 'channels-command) args outside) nil) ([e] (string e))))
  (check (= "pair does not take “extra”: /channels pair takes one code" (why-of "pair abc extra")) (why-of "pair abc extra"))
  (check (= "unpair does not take “extra”: /channels unpair takes one user id" (why-of "unpair 123 extra")) (why-of "unpair 123 extra"))
  (check (= "/channels paired takes nothing after it (not “extra”)" (why-of "paired extra")) (why-of "paired extra"))
  (check (= "/channels status takes nothing after it (not “x”)" (why-of "Status x")) (why-of "Status x"))
  (check (= "pair takes a code: /channels pair CODE" (why-of "pair")) "no code still asks for it")
  # A code nobody was given and an id nobody has are refused, not answered: the shell keeps the line.
  (check (= "no such pairing code standing; the person can write to the bot again for a new one" (why-of "pair ABCD")) (why-of "pair ABCD"))
  (check (= "nobody paired has the id 99" (why-of "unpair 99")) (why-of "unpair 99"))
  (check (deep= ((k 'channels-command) "" outside) ((k 'channels-command) "status" outside)) "status answers as the bare command does"))

(deftest "/channels, /sethome and /voice take a choice begun as that choice"
  # Outside a room `he' and `rep' are here and replies: refused for where they are set, not as words.
  (def [_ why] (try [true ((k 'sethome-command) "he" "s-not-a-room")] ([e] [false (string e)])))
  (check (string/has-prefix? "the home channel is set in a chat room" why) why)
  (def [_ why] (try [true ((k 'voice-command) "rep" "s-not-a-room")] ([e] [false (string e)])))
  (check (string/has-prefix? "voice messages are set in a chat room" why) why)
  (def [ok why] (try [true ((k 'channels-command) "pa" room)] ([e] [false (string e)])))
  (check (and (not ok) (= "/channels has no choice named “pa”: did you mean “pair” or “paired”? It takes status, setup CHANNEL, pair CODE, unpair USER or paired." why)) why)
  (check (= (string/format "%q" ((k 'channels-command) "status" room)) (string/format "%q" ((k 'channels-command) "sta" room))) "`sta' is status"))

(deftest "/voice's catalog line says what each choice its usage offers does, replies too"
  (def line (get-in cells/state [:commands "voice" :description]))
  (each choice ["(off)" "(on)" "(tts)" "replies says which is set"]
    (check (string/find choice line) (string choice " is glossed: " line))))

(deftest "/channels setup with a slip on a channel's name asks after the nearest, as /gateway setup does"
  (def [ok why] (try [true ((k 'channels-command) "setup slakc" "s-not-a-room")] ([e] [false (string e)])))
  (check (and (not ok) (= "/channels has no channel named “slakc”: did you mean “slack”? setup takes discord, slack or telegram" why))
         (string "the near name: " why)))

(finish)
