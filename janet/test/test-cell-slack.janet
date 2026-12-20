# test-cell-slack.janet -- the Slack adapter against a loopback Slack: the
# Web API over HTTP and Socket Mode over a WebSocket. A DM and a channel
# mention arrive as envelopes, are acknowledged, run as turns of the mock
# provider, and their answers are posted back (in the ask's thread in a
# channel); a slash command answers through its response_url; Slack moving
# the socket opens another; catching up, the plans, the envelope, the
# probe and the section.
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
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "cell-slack"))
(os/setenv "XDG_CACHE_HOME" (util/path-join home "cache"))
(def provider (mock/start @[]))
(def bot-token "xoxb-SECRET-bot-token")
(def app-token "xapp-SECRET-app-token")
(def bot-token-file (util/path-join home "slack-bot"))
(def app-token-file (util/path-join home "slack-app"))
(spit bot-token-file bot-token)
(spit app-token-file app-token)

(defn now-ts [&opt ago-ms]
  (def ms (- (util/now-ms) (or ago-ms 0)))
  (string/format "%d.%06d" (math/floor (/ ms 1000)) (* 1000 (mod ms 1000))))

# The Web API: every post answers with a fresh ts; the app token opens a
# socket on the same mock; reads answer from tables the tests fill.
(var slack nil)
(var post-n 0)
(var tickets 0)
(def history @{})
(def thread-replies @{})
(def slack-handler
  (fn [req]
    (def path (req :path))
    (def auth (get-in req [:headers "authorization"] ""))
    (cond
      (string/has-prefix? "/respond/" path) [200 "ok"]
      (string/has-prefix? "/upload/" path) [200 "OK - 3"]
      (= path "/apps.connections.open")
      (if (= auth (string "Bearer " app-token))
        [200 @{"ok" true "url" (string "ws://127.0.0.1:" (slack :port) "/link?ticket=" (++ tickets))}]
        [200 @{"ok" false "error" "not_allowed_token_type"}])
      (not= auth (string "Bearer " bot-token)) [200 @{"ok" false "error" "invalid_auth"}]
      (= path "/auth.test") [200 @{"ok" true "user_id" "UBOT" "team_id" "T1" "team" "acme"}]
      (= path "/chat.postMessage") [200 @{"ok" true "channel" (get-in req [:json "channel"])
                                          "ts" (string "1800000000." (string/format "%06d" (++ post-n)))}]
      (= path "/users.info") [200 @{"ok" true "user" @{"name" "ada.l" "profile" @{"display_name" "ada"}}}]
      (= path "/users.conversations") [200 @{"ok" true "channels" @[@{"id" "C1" "name" "general"}
                                                                    @{"id" "D1" "is_im" true "user" "U42"}]}]
      (= path "/users.list") [200 @{"ok" true "members" @[@{"id" "U42" "profile" @{"display_name" "ada"}}
                                                          @{"id" "UB2" "is_bot" true "name" "otherbot"}
                                                          @{"id" "USLACKBOT" "name" "slackbot"}]}]
      (= path "/conversations.history")
      [200 @{"ok" true "messages" (get history (string/slice (req :query) (inc (string/find "=" (req :query))) (string/find "&" (req :query))) @[])}]
      (= path "/conversations.replies") [200 @{"ok" true "messages" (get thread-replies (req :query) @[])}]
      (= path "/reactions.remove") [200 @{"ok" false "error" "no_reaction"}]
      (= path "/files.getUploadURLExternal")
      [200 @{"ok" true "file_id" (string "F" (++ post-n)) "upload_url" (string "http://127.0.0.1:" (slack :port) "/upload/" post-n)}]
      [200 @{"ok" true}])))
(set slack (channel-mock/start slack-handler))
# Every socket says hello as Slack's does.
(put slack :on-socket (fn [sock] ((sock :send) @{"type" "hello" "num_connections" 1})))

(defn section [& extra]
  (merge {"bot_token_file" bot-token-file "app_token_file" app-token-file
          "allowed_users" ["U42"] "api_base" (slack :url) "reactions" true}
         (table ;extra)))

(mock-config home (provider :url) "anthropic" {"channels" {"slack" (section)}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

(cells/install "channel-slack")
(def kit (get-in cells/state [:cells "channel-kit" :env]))
(def senv (get-in cells/state [:cells "channel-slack" :env]))
(defn k [sym] (get-in kit [sym :value] (get-in kit [sym :ref 0])))
(defn s [sym] (get-in senv [sym :value] (get-in senv [sym :ref 0])))

(defn sock [] (last (slack :sockets)))
(var envelope-n 0)
(defn envelope [type payload]
  (def id (string "env-" (++ envelope-n)))
  (((sock) :send) @{"envelope_id" id "type" type "payload" payload "accepts_response_payload" false})
  id)
(defn event [ev] (envelope "events_api" @{"team_id" "T1" "event" ev}))
(defn message [text &named channel channel-type user ts thread-ts]
  (def m @{"type" "message" "text" text "user" (or user "U42") "channel" (or channel "D1")
           "channel_type" (or channel-type "im") "ts" (or ts (now-ts)) "team" "T1"})
  (when thread-ts (put m "thread_ts" thread-ts))
  m)
(defn acked? [id] (find |(= id ($ "envelope_id")) ((sock) :frames)))
(defn posts [] (channel-mock/calls slack "/chat.postMessage"))
(defn post-saying [needle] (find |(string/find needle (get-in $ [:json "text"] "")) (posts)))

(deftest "both cells load and the socket says hello"
  (check (= :loaded (get-in cells/state [:cells "channel-kit" :status])) "the kit was installed first")
  (check (= :loaded (get-in cells/state [:cells "channel-slack" :status])))
  (check (wait-until |(string/find "slack: running, connected" (cells/run-command "channels" "" "s")) 5)
         "/channels shows the lane connected")
  (check (= 1 (length (channel-mock/calls slack "/apps.connections.open"))) "one ticket")
  (check (= 1 (length (slack :sockets))) "one socket"))

(deftest "a DM becomes a turn and its answer a post in the DM"
  (array/push (provider :script) {:text "Hello **Ada**, the answer is 4."})
  (def ts (now-ts))
  (def id (event (message "what is 2+2?" :ts ts)))
  (check (wait-until |(acked? id) 5) "the envelope is acknowledged by its id")
  (check (wait-until |(post-saying "the answer is 4") 30) "the answer was posted")
  (def answer (post-saying "the answer is 4"))
  (check (= "D1" (get-in answer [:json "channel"])) "in the DM")
  (check (nil? (get-in answer [:json "thread_ts"])) "a DM reads as a chat: no thread")
  (check (= "markdown" (get-in answer [:json "blocks" 0 "type"])) "as a markdown block")
  (check (= "Hello **Ada**, the answer is 4." (get-in answer [:json "blocks" 0 "text"])))
  (def body (json/encode ((last (provider :requests)) :json)))
  (check (string/find (string "ada (operator) [m" ts " uU42") body) "the speaker line with its handles and name")
  (check (string/find "one lane of a shared Slack channel" body) "the lane contract")
  (check (string/find "Slack direct_message D1 in workspace T1. The bot is <@UBOT>." body) "where it is")
  (check (wait-until |(find |(= "white_check_mark" (get-in $ [:json "name"])) (channel-mock/calls slack "/reactions.add")) 5)
         "the ask's mark settles to ✅")
  (check (find |(= "eyes" (get-in $ [:json "name"])) (channel-mock/calls slack "/reactions.add")) "👀 while it worked")
  (check (wait-until |(find |(and (= "turn.assistant_message_completed" ($ "type"))
                                  (string/find "the answer is 4" (json/encode ($ "payload"))))
                            (store/session-events (organism/store) "slack-D1")) 5)
         "the room remembers the exchange"))

(deftest "a channel mention is answered in its thread, and the thread goes on without one"
  (array/push (provider :script) {:text "Deploys go out on Tuesdays."})
  (def ts (now-ts))
  (event (message "<@UBOT> when do we deploy?" :channel "C1" :channel-type "channel" :ts ts))
  (check (wait-until |(post-saying "Tuesdays") 30) "answered")
  (def answer (post-saying "Tuesdays"))
  (check (= "C1" (get-in answer [:json "channel"])))
  (check (= ts (get-in answer [:json "thread_ts"])) "in the thread under the ask")
  (def body (json/encode ((last (provider :requests)) :json)))
  (check (string/find "]: when do we deploy?" body) "the mention is stripped from the line")
  (array/push (provider :script) {:text "And Thursdays for hotfixes."})
  (event (message "and hotfixes?" :channel "C1" :channel-type "channel" :ts (now-ts) :thread-ts ts))
  (check (wait-until |(post-saying "Thursdays") 30) "a reply in the bot's thread needs no mention")
  (check (= ts (get-in (post-saying "Thursdays") [:json "thread_ts"])) "same thread"))

(deftest "chatter without a mention is observed, a stranger is refused"
  (def before (length (provider :requests)))
  (def id (event (message "lunch anyone?" :channel "C1" :channel-type "channel")))
  (check (wait-until |(acked? id) 5))
  (event (message "hi" :user "U99"))
  (ev/sleep 0.3)
  (check (= before (length (provider :requests))) "no turn")
  (check (= "user_not_allowed" (get ((k 'adapter-status) "slack") :last-rejection)) "the refusal reason is kept"))

(deftest "a slash command answers through its response_url"
  (def url (string (slack :url) "/respond/1"))
  (envelope "slash_commands" @{"command" "/nodecode" "text" "stop" "channel_id" "C1" "user_id" "U42"
                               "user_name" "ada" "team_id" "T1" "response_url" url})
  (check (wait-until |(find |(string/find "no turn is running" (get-in $ [:json "text"] "")) (channel-mock/calls slack "/respond/1")) 5)
         "/stop answers")
  (check (= "ephemeral" (get-in (last (channel-mock/calls slack "/respond/1")) [:json "response_type"])) "to its asker alone")
  (envelope "slash_commands" @{"command" "/nodecode" "text" "" "channel_id" "C1" "user_id" "U42"
                               "user_name" "ada" "team_id" "T1" "response_url" (string (slack :url) "/respond/2")})
  (check (wait-until |(not (empty? (channel-mock/calls slack "/respond/2"))) 5) "a bare /nodecode is /help")
  (check (= "in_channel" (get-in (last (channel-mock/calls slack "/respond/2")) [:json "response_type"])))
  (envelope "slash_commands" @{"command" "/nodecode" "text" "stop" "channel_id" "C1" "user_id" "U99"
                               "user_name" "eve" "team_id" "T1" "response_url" (string (slack :url) "/respond/3")})
  (check (wait-until |(find |(string/find "not allowed here: user_not_allowed" (get-in $ [:json "text"] ""))
                            (channel-mock/calls slack "/respond/3")) 5)
         "a stranger's command hears why, privately"))

(deftest "a card's buttons are blocks; a press is a block_actions envelope; a reaction is chatter"
  (array/push (provider :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 20) 1"}}]})
  (event (message "run it long" :ts (now-ts)))
  (defn card-post [] (find |(string/find "nck:stop:" (json/encode (get-in $ [:json "blocks"] ""))) (posts)))
  (check (wait-until card-post 30) "the card posts with Stop among its blocks")
  (def card (card-post))
  (def actions (find |(= "actions" ($ "type")) (get-in card [:json "blocks"])))
  (check (= "danger" (get-in actions ["elements" 0 "style"])) "Stop is red")
  (def stop (get-in actions ["elements" 0 "value"]))
  (def card-ts (string "1800000000." (string/format "%06d" post-n)))
  (def id (envelope "interactive" @{"type" "block_actions" "user" @{"id" "U42" "username" "ada"}
                                    "container" @{"message_ts" card-ts "channel_id" "D1"}
                                    "actions" @[@{"value" stop "action_ts" "1.1"}]}))
  (check (wait-until |(acked? id) 5) "acknowledged")
  (check (wait-until |(find |(string/find "Stopped" (get-in $ [:json "text"] "")) (channel-mock/calls slack "/chat.update")) 30)
         "the card settles stopped")
  (def sid (string/slice stop (length "nck:stop:")))
  (envelope "interactive" @{"type" "block_actions" "user" @{"id" "U42" "username" "ada"}
                           "container" @{"message_ts" card-ts "channel_id" "D1"}
                           "actions" @[@{"value" (string "nck:details:" sid) "action_ts" "1.2"}]})
  (check (wait-until |(find |(string/find "Steps" (get-in $ [:json "text"] "")) (channel-mock/calls slack "/chat.postEphemeral")) 5)
         "Details answers the presser alone")
  # A choice says its line, its answer the message pressed.
  (def tok ((k 'press-token) "/help"))
  (envelope "interactive" @{"type" "block_actions" "user" @{"id" "U42" "username" "ada"} "response_url" (string (slack :url) "/respond/p1")
                           "container" @{"message_ts" card-ts "channel_id" "D1"}
                           "actions" @[@{"selected_option" @{"value" tok} "action_ts" "1.3"}]})
  (check (wait-until |(find |(= true (get-in $ [:json "replace_original"])) (channel-mock/calls slack "/respond/p1")) 5)
         "the choice ran /help and replaced the message pressed")
  # A reaction on the bot's message is chatter the next ask reads.
  (event @{"type" "reaction_added" "user" "U42" "reaction" "tada" "item_user" "UBOT"
           "item" @{"type" "message" "channel" "D1" "ts" card-ts}})
  (ev/sleep 0.4)
  (array/push (provider :script) {:text "noted the tada"})
  (event (message "anything new?" :ts (now-ts)))
  (check (wait-until |(post-saying "noted the tada") 30))
  (check (string/find "reacted :tada:" (json/encode ((last (provider :requests)) :json))) "the reaction reached the prompt"))

(deftest "files go in Slack's three upload steps; controls as blocks"
  (def host ((k 'hosts) "slack"))
  (def [ok] ((k 'host-post) host @{:channel-id "C1"} "a picture" :reply-to "1700000000.000001"
                             :files [@{:name "chart.png" :content "PNGBYTES" :type "image/png"}]))
  (check ok "delivered")
  (def minted (last (channel-mock/calls slack "/files.getUploadURLExternal")))
  (check (= "chart.png" (get-in minted [:json "filename"])))
  (check (= 8 (get-in minted [:json "length"])))
  (def sent (last (filter |(string/has-prefix? "/upload/" ($ :path)) (slack :requests))))
  (check (= "PNGBYTES" (get (channel-mock/part sent "file") :content)) "the bytes went to the minted link")
  (def share (last (channel-mock/calls slack "/files.completeUploadExternal")))
  (check (= "C1" (get-in share [:json "channel_id"])))
  (check (= "1700000000.000001" (get-in share [:json "thread_ts"])) "under the message, in its thread")
  (def blocks ((s 'control-blocks) [["A" "a" :primary] [["B" "b"] ["C" "c" :danger true]]
                                    [:menu "pick" [["One" "o1" "first" true] ["Two" "o2"]]]]))
  (check (= 3 (length blocks)))
  (check (= 1 (length (get-in blocks [1 "elements"]))) "a disabled button is left out")
  (check (= "o1" (get-in blocks [2 "elements" 0 "initial_option" "value"])) "the current option is picked"))

(deftest "Slack moving the socket opens another; link_disabled stops the lane"
  (((sock) :send) @{"type" "disconnect" "reason" "refresh_requested"})
  (check (wait-until |(= 2 (length (slack :sockets))) 5) "a fresh socket")
  (check (= 2 (length (channel-mock/calls slack "/apps.connections.open"))) "on a fresh ticket")
  (check (wait-until |(string/find "slack: running, connected" (cells/run-command "channels" "" "s")) 5))
  (array/push (provider :script) {:text "still here"})
  (event (message "still there?"))
  (check (wait-until |(post-saying "still here") 30) "the new socket carries asks"))

(deftest "the thread book and the plans"
  (def book ((s 'make-thread-book)))
  (def target @{:channel-id "C1"})
  ((s 'note-thread-message) book "C1" "2.0" "1.0")
  (check (= "1.0" ((s 'reply-thread) book target "2.0")) "a reply goes in the thread its ask lives in")
  (check (= "3.0" ((s 'reply-thread) book target "3.0")) "a channel ask starts its own thread")
  (check (nil? ((s 'reply-thread) book @{:channel-id "D1"} "3.0")) "a DM answers in the DM")
  (def plan ((s 'message-plan) book target @{:text "hi" :index 1 :total 1} :reply-to "3.0"))
  (check (= "/chat.postMessage" (plan :path)))
  (check ((s 'bot-thread?) book "C1" "3.0") "posting notes that the bot speaks there")
  (check (= "send_message_chunk_2_of_3" (((s 'message-plan) book target @{:text "x" :index 2 :total 3}) :audit-label)))
  (def reacts ((s 'reaction-plans) target "5.0" "✅" "👀"))
  (check (deep= @["/reactions.remove" "/reactions.add"] (map |($ :path) reacts)) "previous removed, then added")
  (check (= "eyes" (get-in (reacts 0) [:body "name"])) "by name")
  (check (nil? ((s 'reaction-plans) target "5.0" "✅" "✅")) "nothing when unchanged")
  (check (nil? ((s 'typing-plan) book @{:channel-id "D1" :message-id "9.0"})) "no status line in a DM")
  (check (= "is working..." (get-in ((s 'typing-plan) book @{:channel-id "C1" :message-id "9.0"}) [:body "status"])))
  (def edit ((s 'edit-plan) target "5.0" "new words"))
  (check (and (= "/chat.update" (edit :path)) (= "5.0" (get-in edit [:body "ts"]))))
  (check (= (s 'socket-hold) ((s 'respond-plan) @{"source" @{"response_url" "http://x/r"}} nil)) "the hold is the socket's ack")
  (check (nil? ((s 'respond-plan) @{"source" @{}} "words")) "no return path, no plan"))

(deftest "a card's pictures: uploaded once, private, drawn as image blocks by id"
  (def shots (util/path-join home "shots"))
  (os/mkdir shots)
  (def a (util/path-join shots "a.png"))
  (spit a "PNG-A")
  (def book ((s 'make-thread-book)))
  (def card @{:state :working :images @[["step-1.png" a "the chart"] ["step-2.png" (util/path-join shots "gone.png") nil]]})
  (def plan ((s 'message-plan) book @{:channel-id "D1"} @{:text "Drawing" :index 1 :total 1} :card card))
  (def rec ((k 'make-recording-executor)
             :responses @[[200 @{"ok" true "file_id" "F1" "upload_url" "http://files.example/up"}]
                          [200 "OK"] [200 @{"ok" true}] [200 @{"ok" true "ts" "1.5"}]]))
  (def ex ((s 'wrap-slack-executor) rec))
  (def r ((k 'execute-plan) ex plan))
  (check (r :ok) "the card posted")
  (check (deep= @["/files.getUploadURLExternal" "http://files.example/up" "/files.completeUploadExternal" "/chat.postMessage"]
                (map |($ :path) (rec :plans))) "the picture uploaded, then the card")
  (check (nil? (get-in rec [:plans 2 :body "channel_id"])) "the picture is shared nowhere")
  (def posted (get-in rec [:plans 3 :body]))
  (check (nil? (posted (s 'pictures-key))) "the pictures member is never sent")
  (def images (filter |(= "image" ($ "type")) (posted "blocks")))
  (check (= 1 (length images)) "a picture whose file is gone is left out")
  (check (= "F1" (get-in images [0 "slack_file" "id"])))
  (check (= "the chart" (get-in images [0 "alt_text"])))
  (def edit ((s 'edit-plan) @{:channel-id "D1"} "1.5" "Drawing more" :card card))
  (array/clear (rec :plans))
  ((k 'execute-plan) ex edit)
  (check (deep= @["/chat.update"] (map |($ :path) (rec :plans))) "an edit names the picture by id, never sends it again")
  (check (= "F1" (get-in (find |(= "image" ($ "type")) (get-in rec [:plans 0 :body "blocks"])) ["slack_file" "id"])))
  # Slack refusing to draw it: the card goes without, and the third time it is left out.
  (for i 0 3
    (array/clear (rec :plans))
    (array/push (rec :responses) [200 @{"ok" false "error" "invalid_blocks"}])
    (def r2 ((k 'execute-plan) ex edit))
    (check (r2 :ok) "the card goes again without its pictures")
    (check (= 2 (length (rec :plans))))
    (check (empty? (filter |(= "image" ($ "type")) (get-in rec [:plans 1 :body "blocks"])))))
  (array/clear (rec :plans))
  ((k 'execute-plan) ex edit)
  (check (= 1 (length (rec :plans))) "a picture refused three times is left out")
  (check (empty? (filter |(= "image" ($ "type")) (get-in rec [:plans 0 :body "blocks"]))))
  (table/clear (s 'card-pictures)))

(deftest "the executor reads Slack's envelope and never leaks a token"
  (def ex ((s 'make-slack-executor) :api-base (slack :url) :token "xoxb-WRONG-token"))
  (def r ((k 'execute-plan) ex ((s 'api-plan) "chat.postMessage" @{"channel" "C1"} "send_message")))
  (check (not (r :ok)) "ok false is a failure")
  (check (= "slack send_message failed with status 200: invalid_auth" (r :error)) "naming Slack's error")
  (def settled ((k 'execute-plan) ((s 'make-slack-executor) :api-base (slack :url) :token bot-token)
                ((s 'api-plan) "reactions.remove" @{} "remove_reaction")))
  (check (settled :ok) "no_reaction is the state asked for")
  (def leaky (channel-mock/start (fn [req] [500 (string "boom " (get-in req [:headers "authorization"]))])))
  (def r2 ((k 'execute-plan) ((s 'make-slack-executor) :api-base (leaky :url) :token bot-token)
           ((s 'api-plan) "chat.postMessage" @{} "send_message")))
  (check (not (string/find bot-token (r2 :error))) "the token is redacted from the failure")
  ((leaky :close)))

(deftest "events: text, mentions, edits, commands, frames"
  (check (= "see #general and Docs (https://x.y) or a@b.c, @here & <@U1>"
            ((s 'slack-plain-text) "see <#C1|general> and <https://x.y|Docs> or <mailto:a@b.c|a@b.c>, <!here> &amp; <@U1>")))
  (check ((s 'slack-mention?) "hey <@UBOT> there" "UBOT"))
  (check (not ((s 'slack-mention?) "hey <@UBOTX>" "UBOT")))
  (check (= "hey there" ((s 'slack-strip-mention) "<@UBOT> hey there" "UBOT")))
  (check (= 1700000000123 ((s 'ts-ms) "1700000000.123456")) "a ts as ms")
  (check (= "1700000000.123000" ((s 'ms-ts) 1700000000123)))
  (def c ((s 'slack-message-candidate) (message "hi" :channel "C1" :channel-type "channel" :ts "2.0" :thread-ts "1.0")
          :bot-user-id "UBOT" :bot-thread? (fn [ch root] (= root "1.0"))))
  (check (= "thread" (get-in c ["source" "chat_kind"])) "a reply in a channel's thread")
  (check (= "1.0" (get-in c ["source" "reply_to_message_id"])) "answers the thread's first message")
  (check (= true (get-in c ["source" "addressed"])) "in the bot's thread: addressed")
  (check (nil? ((s 'slack-message-candidate) @{"type" "message" "subtype" "channel_join" "channel" "C1" "ts" "1.0"}))
         "bookkeeping is no message")
  (def edited ((s 'slack-edited-message) @{"type" "message" "subtype" "message_changed" "channel" "C1"
                                           "message" @{"text" "now <@UBOT>" "user" "U42" "ts" "4.0"}}))
  (check (and (= "message" (edited "type")) (= "C1" (edited "channel"))) "an edit reads as the message it became")
  (check (nil? ((s 'slack-edited-message) @{"subtype" "message_changed" "message" @{"bot_id" "B1" "user" "U1"}}))
         "a bot's edit is not")
  (check (= "/models" (get ((s 'slack-command-candidate) @{"text" "models" "channel_id" "C1"}) "text")))
  (check (deep= @[[:ack "e1"] [:envelope "events_api" @{"x" 1}]]
                ((s 'read-socket-frame) @{"envelope_id" "e1" "type" "events_api" "payload" @{"x" 1}}))
         "an envelope is acknowledged before it is read")
  (check (= :fatal (get-in ((s 'read-socket-frame) @{"type" "disconnect" "reason" "link_disabled"}) [0 0])))
  (check (= :reconnect (get-in ((s 'read-socket-frame) @{"type" "disconnect" "reason" "warning"}) [0 0])))
  (def policy ((s 'slack-inbound-policy) :allowed-users ["U42"] :allowed-workspaces ["T1"] :bot-user-id "UBOT"))
  (def foreign ((s 'slack-message-candidate) (put (message "hi") "user_team" "T9")))
  (check (= "workspace_not_allowed" (get ((k 'decide-inbound) policy foreign) 1)) "another organization's person"))

(deftest "catching up answers what was said while the bot was away"
  (def adapter (s 'slack-adapter))
  (check adapter "the live adapter")
  (put adapter :heard-until-ms (- (util/now-ms) 300000))
  (def since ((s 'catch-up-bound) adapter))
  (check (and since (< (- (util/now-ms) 310000) since)) "reads from just before the mark")
  (array/push (provider :script) {:text "Sorry for the wait: yes."})
  (put history "D1" @[@{"type" "message" "user" "U42" "text" "are you there?" "ts" (now-ts 120000)}
                      @{"type" "message" "user" "U42" "text" "old news" "ts" (now-ts 900000)}
                      @{"type" "message" "user" "UBOT" "text" "mine" "ts" (now-ts 60000)}])
  (def handed ((s 'catch-up) adapter since))
  (check (= 1 handed) "one missed ask, not the old one, not the bot's own")
  (check (wait-until |(post-saying "Sorry for the wait") 30) "answered")
  (check (string/find "(sent 2 minutes ago, while you were offline) are you there?" (json/encode ((last (provider :requests)) :json)))
         "marked late")
  (put adapter :heard-until-ms (util/now-ms))
  (check (nil? ((s 'catch-up-bound) adapter)) "a socket just heard missed nothing"))

(deftest "the probe names the bot, the socket, the channels and the people, never a token"
  (def text ((s 'probe-channel) (section)))
  (check (string/find "bot token: ok -- <@UBOT> in workspace acme (T1)" text))
  (check (string/find "app token: ok -- Socket Mode answers" text))
  (check (string/find "channels: #general C1, DM with ada D1" text))
  (check (string/find "people: ada U42" text) "humans only")
  (check (not (string/find "SECRET" text)))
  (def bad ((s 'probe-channel) (section "app_token_file" bot-token-file)))
  (check (string/find "app token: slack connections_open failed with status 200: not_allowed_token_type" bad))
  (check (deep= @[["U42" "ada"]] ((s 'probe-user-choices) (section))) "people to pick from"))

(deftest "an absent section reads unconfigured, an incomplete one refuses"
  (config/set-in! ["channels" "slack"] nil)
  (cells/reload-cell "channel-slack")
  (check (string/find "slack: unconfigured — channels.slack: still needed: bot token · app_token_env or app_token_file · allowed_channels or allowed_users"
                      (cells/run-command "channels" "" "s")))
  (config/set-in! ["channels" "slack"] {"bot_token_file" bot-token-file "app_token_file" app-token-file "api_base" (slack :url)})
  (cells/reload-cell "channel-slack")
  (check (string/find "slack: refused — channels.slack: still needed: allowed_channels or allowed_users"
                      (cells/run-command "channels" "" "s")))
  (config/set-in! ["channels" "slack"] (section))
  (cells/reload-cell "channel-slack")
  (check (wait-until |(string/find "slack: running, connected" (cells/run-command "channels" "" "s")) 5) "back")
  (((sock) :send) @{"type" "disconnect" "reason" "link_disabled"})
  (check (wait-until |(string/find "slack: degraded" (cells/run-command "channels" "" "s")) 5)
         "Socket Mode turned off stops the lane"))

((slack :close))
((provider :close))
(deftest "Slack's setup guide sets a clause apart with an em dash, as the other channels' guides do"
  (def guide (((k 'find-section) ["channels" "slack"]) :guide))
  (check (string/find " — " guide) guide)
  (check (not (string/find " -- " guide)) guide)
  (check (not (string/find " - " guide)) guide))

(deftest "Slack's setup guide names the folder manifest.json is in"
  (def guide (((k 'find-section) ["channels" "slack"]) :guide))
  (def folder (util/home-abbreviated (get-in cells/state [:cells "channel-slack" :dir])))
  (check (string/find (string "manifest.json from " folder " — ") guide) guide)
  (check (util/file? (util/path-join (get-in cells/state [:cells "channel-slack" :dir]) "manifest.json")) folder)
  (check (not (string/find "this cell's folder" guide)) guide))

(finish)
