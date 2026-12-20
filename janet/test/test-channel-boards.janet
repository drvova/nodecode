# test-channel-boards.janet -- the thread boards: the kit's states, ages,
# questions and lists, and /threads; Slack's board against a loopback Web
# API -- a thread the bot answers in, named and linked, moving from
# running to done, to no answer when someone else speaks, to needs you when
# its answer waits; Show all and Clear done; what the store keeps, and a
# quiet thread leaving.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/cells)
(import /nodecode/boot)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "channel-boards"))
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

(var slack nil)
(var post-n 0)
(def roots @{})
(set slack
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (= path "/apps.connections.open")
        [200 @{"ok" true "url" (string "ws://127.0.0.1:" (slack :port) "/link")}]
        (= path "/auth.test") [200 @{"ok" true "user_id" "UBOT" "team_id" "T1"}]
        (= path "/chat.postMessage") [200 @{"ok" true "channel" (get-in req [:json "channel"])
                                            "ts" (string "1800000000." (string/format "%06d" (++ post-n)))}]
        (= path "/chat.update") [200 @{"ok" true "ts" (get-in req [:json "ts"])}]
        (= path "/users.info") [200 @{"ok" true "user" @{"profile" @{"display_name" "bob"}}}]
        (= path "/conversations.replies")
        (let [q (req :query) ts (last (peg/match ~(* (thru "ts=") (<- (to "&"))) q))]
          [200 @{"ok" true "messages" (if-let [text (roots ts)] @[@{"ts" ts "text" text}] @[])}])
        (= path "/chat.getPermalink")
        [200 @{"ok" true "permalink" (string "https://acme.slack.com/archives/C1/p" (string/replace "." "" (last (string/split "=" (req :query)))))}]
        [200 @{"ok" true}]))))
(put slack :on-socket (fn [sock] ((sock :send) @{"type" "hello" "num_connections" 1})))

(def section
  @{"bot_token_file" bot-token-file "app_token_file" app-token-file
    "allowed_users" ["U42" "U77"] "owner" ["U42"] "api_base" (slack :url) "board_channel" "CB"
    "catch_up_minutes" 0})

# Telegram: a forum group the bot opens a topic per ask in, a board chat.
(def tg-updates @[])
(var tg-n 500)
(def tg
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (string/has-suffix? "/getMe" path) [200 @{"ok" true "result" @{"id" 777 "username" "nodecode_bot" "is_bot" true}}]
        (string/has-suffix? "/getUpdates" path)
        (do (def out (array/slice tg-updates)) (array/clear tg-updates)
          (when (empty? out) (ev/sleep 0.05))
          [200 @{"ok" true "result" out}])
        (string/has-suffix? "/createForumTopic" path)
        [200 @{"ok" true "result" @{"message_thread_id" 55 "name" (get-in req [:json "name"])}}]
        (or (string/has-suffix? "/sendRichMessage" path) (string/has-suffix? "/editMessageText" path))
        [200 @{"ok" true "result" @{"message_id" (++ tg-n)}}]
        [200 @{"ok" true "result" true}]))))
(def tg-token-file (util/path-join home "tg-token"))
(spit tg-token-file "123456:SECRET-token-value")
(def tg-section
  @{"token_file" tg-token-file "allowed_users" ["42"] "owner" ["42"] "api_base" (tg :url)
    "get_updates_timeout_seconds" 0 "poll_interval_ms" 25 "board_chat" "-100999"})

(mock-config home (provider :url) "anthropic" {"channels" {"slack" section "telegram" tg-section}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

(cells/install "channel-slack")
(def kit (get-in cells/state [:cells "channel-kit" :env]))
(def senv (get-in cells/state [:cells "channel-slack" :env]))
(defn k [sym] (get-in kit [sym :value] (get-in kit [sym :ref 0])))
(defn set-k [sym value] (put-in kit [sym :ref 0] value))
(defn s [sym] (get-in senv [sym :value] (get-in senv [sym :ref 0])))
(set-k 'board-settle-seconds 0.05)

(defn sock [] (last (slack :sockets)))
(defn envelope [type payload]
  # The adapter's socket comes up on its own fiber: wait for it.
  (wait-until sock 20)
  (((sock) :send) @{"envelope_id" (string "e" (util/now-ms)) "type" type "payload" payload}))
(defn event [ev] (envelope "events_api" @{"team_id" "T1" "event" ev}))
(defn message [text &named channel user ts thread-ts]
  (def m @{"type" "message" "text" text "user" (or user "U42") "channel" (or channel "C1")
           "channel_type" "channel" "ts" (or ts (now-ts)) "team" "T1"})
  (when thread-ts (put m "thread_ts" thread-ts))
  m)
(defn board-says []
  (or (last (filter |(= "CB" (get-in $ [:json "channel"])) (channel-mock/calls slack "/chat.update")))
      (last (filter |(= "CB" (get-in $ [:json "channel"])) (channel-mock/calls slack "/chat.postMessage")))))
(defn board-text [] (if-let [b (board-says)] (json/encode (get-in b [:json "blocks"])) ""))

# ------------------------------------------------------------ the kit's part

(deftest "a thread's state, when it closes, its age and its question"
  (def state (k 'board-state))
  (check (= :running (state :phase :running :bot true)) "a running turn is running whatever was said")
  (check (= :queued (state :phase :queued)))
  (check (= :noans (state :bot false)) "someone else spoke last")
  (check (= :needs (state :bot true :waits "")) "a waiting answer, marked")
  (check (= :done (state :bot true)) "an answer that waits on nobody")
  (def close? (k 'board-close?))
  (check (not (close? :running (* 30 24 3600000))) "a running thread never closes")
  (check (close? :done (k 'board-done-close-ms)))
  (check (not (close? :noans (k 'board-done-close-ms))) "any other waits 7 days")
  (check (close? :noans (k 'board-quiet-close-ms)))
  (def age (k 'board-age))
  (check (= ["1m" "5m" "2h" "47h" "2d"] (tuple/slice (map age [0 300000 7200000 (* 47 3600000) (* 49 3600000)]))))
  (def question (k 'board-question))
  (check (= "Ship it now?" (question "Done.\n\n> **Ship it** `now`?\n-# small print")) "the last line, marks and markup off")
  (check (= 90 ((k 'code-point-count) (question (string/repeat "x" 200)))) "clipped to 90 characters")
  (check (string/has-suffix? "…" (question (string/repeat "x" 200))))
  (def [row close] ((k 'board-row) "t" :bot true :waits "" :text "Ok?\nShall I?" :quiet-ms 1000))
  (check (and (= :needs (row :state)) (= "Shall I?" (row :question)) (not close)) "Needs you carries its question")
  (check (= [nil true] ((k 'board-row) "t" :bot true :quiet-ms (k 'board-done-close-ms))) "a quiet done thread closes"))

(deftest "the list: sections most urgent first, cut with what was left out counted"
  (def rows [@{:id "a" :state :done :quiet-ms 60000} @{:id "b" :state :needs :quiet-ms 1 :question "Go?"}
             @{:id "c" :state :running :quiet-ms 1} @{:id "d" :state :queued :quiet-ms 1}])
  (def line (fn [row q] (string "- " (row :id) (if (and q (row :question)) (string " " (row :question)) ""))))
  (check (= "**Needs you** · 1\n- b Go?\n**Running** · 2\n- c\n- d\n**Done** · 1\n- a" ((k 'board-list-text) rows line)))
  (check (= "No thread is open." ((k 'board-list-text) [] line)))
  (check (string/has-suffix? "+5 more lines" ((k 'board-list-text) rows line :limit 30)) "cut, counted")
  (check (= ["running" "waiting" "1m"] (tuple/slice (map (k 'board-when) [@{:state :running} @{:state :queued} @{:state :done :quiet-ms 1}])))))

# ------------------------------------------------------------ Slack's board

(deftest "Slack: the board posts in its channel, the footer small under it"
  (check (wait-until |(board-says) 10) "the board's message is posted")
  (def b (board-says))
  (check (= "CB" (get-in b [:json "channel"])))
  (check (= "**Threads**\n\nNo thread is open." (get-in b [:json "blocks" 0 "text"])))
  (check (= "context" (get-in b [:json "blocks" 1 "type"])) "the footer is a context block")
  (check (= "0 open · a done thread leaves the board after 48 h quiet, any after 7 days"
            (get-in b [:json "blocks" 1 "elements" 0 "text"])))
  (check (string/find "ncs:board:all" (json/encode (get-in b [:json "blocks"]))) "Show all")
  (check (not (string/find "ncs:board:done" (json/encode (get-in b [:json "blocks"])))) "no Clear done with nothing done"))

(var ask-ts nil)
(deftest "Slack: a thread the bot answers in is on the board, named, linked, done"
  (set ask-ts (now-ts))
  (put roots ask-ts "<@UBOT> **deploy** the [staging] stack\nplease")
  (array/push (provider :script) {:text "Deployed staging."})
  (event (message "<@UBOT> deploy the staging stack" :ts ask-ts))
  (check (wait-until |(string/find "Done** · 1" (board-text)) 15) "the answered thread is done")
  (def link (string "https://acme.slack.com/archives/C1/p" (string/replace "." "" ask-ts)))
  (check (string/find (string "[deploy the staging stack](" link ")") (board-text)) "named by its first line, linked")
  (check (string/find "Clear done (1)" (board-text)) "Clear done counts it")
  (def threads (cells/run-command "threads" "" "slack-C1"))
  (check (string/find "**Done** · 1\n- [deploy the staging stack]" threads) "/threads lists the room's board"))

(deftest "Slack: someone else speaks last, then the answer waits"
  # Someone the bot does not answer: what they say still moves the thread.
  (event (message "and prod?" :user "U99" :thread-ts ask-ts))
  (check (wait-until |(string/find "No answer** · 1" (board-text)) 10) "someone else spoke last")
  (array/push (provider :script) {:tools [{:name "channel_answer_waits" :input {"question" "Prod too?"}}]})
  (array/push (provider :script) {:text "Staging is up. Prod too?"})
  (event (message "<@UBOT> status?" :thread-ts ask-ts))
  (check (wait-until |(string/find "Needs you** · 1" (board-text)) 15) "the waiting answer: needs you")
  (check (string/find "↳ Prod too?" (board-text)) "with the question it waits on"))

(deftest "Slack: Show all, Clear done, and who may clear"
  (def stale (now-ts 1000))
  ((s 'note-thread) "C1" stale @{:said (util/now-ms) :bot true} :create true)
  (check (wait-until |(string/find "Done** · 1" (board-text)) 10))
  (defn press [data user]
    (envelope "interactive" @{"type" "block_actions" "user" @{"id" user "username" "x"}
                              "container" @{"message_ts" "1800000000.000001" "channel_id" "CB"}
                              "actions" @[@{"value" data "action_ts" "1.1"}]}))
  (defn ephemeral [needle] (find |(string/find needle (get-in $ [:json "text"] "")) (channel-mock/calls slack "/chat.postEphemeral")))
  (press "ncs:board:all" "U77")
  (check (wait-until |(ephemeral "Needs you") 5) "Show all answers the presser alone")
  (press "ncs:board:done" "U77")
  (check (wait-until |(ephemeral "Only the room's operators can clear the board.") 5))
  (press "ncs:board:done" "U42")
  (check (wait-until |(ephemeral "Cleared 1 done thread from the board.") 5))
  (check (wait-until |(not (string/find "Done**" (board-text))) 5) "the done thread is off the board")
  (press "ncs:board:done" "U42")
  (check (wait-until |(ephemeral "No thread is done.") 5))
  (press "ncs:board:gone" "U42")
  (check (wait-until |(ephemeral "This button is out of date.") 5)))

(deftest "Slack: the store keeps the threads, a quiet one leaves, a DM never shows"
  (check (wait-until |(when-let [v (store/state-get (organism/store) "channel-slack-board" "threads")]
                        (string/find ask-ts v)) 5)
         "the threads are kept")
  (check (store/state-get (organism/store) "channel-slack-board" "message:CB") "and the board's message")
  (def board (s 'slack-board))
  (def old (now-ts (* 8 24 3600000)))
  ((s 'note-thread) "C1" old @{:said (- (util/now-ms) (* 8 24 3600000))} :create true)
  (check (not ((s 'note-thread) "D1" "1.0" @{:said 1} :create true)) "a DM's thread stays off")
  (put-in board [:threads (string "C1:" old) :opened] (- (util/now-ms) (* 8 24 3600000)))
  ((s 'slack-board-pass) board)
  (check (nil? (get-in board [:threads (string "C1:" old)])) "a thread quiet past 7 days leaves"))

(deftest "/threads where no board runs, and outside every room"
  (check (string/find "**Slack**\n" (cells/run-command "threads" "" "s")) "typed outside a room: every board by name")
  (def stop ((k 'boards) "slack"))
  ((k 'unregister-board) "slack" stop)
  (check (= "No board here: channels.slack names no place to keep one." (cells/run-command "threads" "" "slack-C1")))
  (check (= "No channel here keeps a thread board: channels.slack names no place to keep one." (cells/run-command "threads" "" "s")))
  # No channel running at all: what is missing, and how to set one up.
  (def hosts (k 'hosts))
  (def held (table/clone hosts))
  (each id (keys hosts) (put hosts id nil))
  (check (= "No channel is running, so there are no threads: /gateway setup sets one up." (cells/run-command "threads" "" "s")))
  (merge-into hosts held))

# ------------------------------------------------------------ Telegram's board

(def tenv (do (cells/install "channel-telegram") (get-in cells/state [:cells "channel-telegram" :env])))
(defn t [sym] (get-in tenv [sym :value] (get-in tenv [sym :ref 0])))
(var tg-update 1)
(defn tg-push [u] (array/push tg-updates (merge-into @{"update_id" (++ tg-update)} u)))
(defn tg-board [] (or (last (filter |(= "-100999" (get-in $ [:json "chat_id"])) (channel-mock/calls tg "/editMessageText")))
                      (last (filter |(= "-100999" (get-in $ [:json "chat_id"])) (channel-mock/calls tg "/sendRichMessage")))))
(defn tg-board-text [] (if-let [b (tg-board)] (get-in b [:json "rich_message" "markdown"] "") ""))

(deftest "Telegram: the topic an ask opens is on the board, done, then closed when quiet"
  (check (wait-until |(string/find "No topic is open." (tg-board-text)) 10) "the board posts in board_chat")
  (check (string/find "_0 open · done topics close after 48 h quiet, any after 7 days_" (tg-board-text)))
  (array/push (provider :script) {:text "Staging is deployed."})
  (tg-push @{"message" @{"message_id" 7 "text" "@nodecode_bot deploy staging now" "date" (math/floor (os/time))
                         "chat" @{"id" -100123 "type" "supergroup" "is_forum" true "title" "Team"}
                         "from" @{"id" 42 "username" "ada" "is_bot" false}}})
  (check (wait-until |(string/find "**Done** · 1" (tg-board-text)) 15) "the topic it opened is done once answered")
  (check (string/find "[deploy staging now](https://t.me/c/123/55) · " (tg-board-text)) "named and linked")
  (check (string/find "Close all done (1)" (json/encode (get-in (tg-board) [:json]))) "Close all done counts it")
  (tg-push @{"message" @{"message_id" 9 "message_thread_id" 55 "text" "thanks" "date" (math/floor (os/time))
                         "chat" @{"id" -100123 "type" "supergroup" "is_forum" true}
                         "from" @{"id" 43 "username" "bob" "is_bot" false}}})
  (check (wait-until |(string/find "**No answer** · 1" (tg-board-text)) 10) "someone else spoke last")
  (check (string/find "**Telegram**\n" (cells/run-command "threads" "" "s")))
  (tg-push @{"callback_query" @{"id" "cq1" "data" "nct:board:all" "from" @{"id" 42 "username" "ada"}
                                "message" @{"message_id" 501 "chat" @{"id" -100999 "type" "supergroup"}}}})
  (check (wait-until |(find |(= "Every open topic is in your chat with the bot." (get-in $ [:json "text"]))
                            (channel-mock/calls tg "/answerCallbackQuery")) 5)
         "Show all goes to the presser's own chat")
  (check (find |(and (= "42" (get-in $ [:json "chat_id"])) (string/find "No answer" (get-in $ [:json "rich_message" "markdown"] "")))
               (channel-mock/calls tg "/sendRichMessage")))
  (def board (t 'telegram-board))
  (put-in board [:topics "-100123:55" :said] (- (util/now-ms) (* 8 24 3600000)))
  (put-in board [:topics "-100123:55" :opened] (- (util/now-ms) (* 8 24 3600000)))
  ((t 'telegram-board-pass) board)
  (check (find |(= 55 (get-in $ [:json "message_thread_id"])) (channel-mock/calls tg "/closeForumTopic"))
         "a topic quiet past 7 days is closed")
  (check (get-in board [:topics "-100123:55" :closed]) "and kept as closed")
  (check (string/find "No topic is open." (tg-board-text)) "and off the board")
  (check (store/state-get (organism/store) "channel-telegram-topics" "-100123:55") "the store keeps the topic"))

# ------------------------------------------------------------ Discord's board

(def denv (do (cells/install "channel-discord") (get-in cells/state [:cells "channel-discord" :env])))
(defn d [sym] (get-in denv [sym :value] (get-in denv [sym :ref 0])))

# A REST stand-in: the board's channel, the guild's open threads, each
# thread's newest messages, and the board's own message.
(def d-calls @[])
(def d-threads @[])
(def d-messages @{})
(def d-executor
  @{:run (fn [plan]
           (array/push d-calls plan)
           (def path (plan :path))
           (def body
             (cond (= path "/channels/CB") @{"id" "CB" "guild_id" "G"}
                   (= path "/guilds/G/threads/active") @{"threads" d-threads}
                   (string/has-suffix? "/messages?limit=10" path)
                   (get d-messages (get (string/split "/" path) 2) @[])
                   (= "POST" (plan :method)) @{"id" "M1"}
                   @{}))
           @{:ok true :status 200 :body body})})
(def d-host @{:id "discord" :lanes @{} :executor d-executor :owners ["U1"]})
(def d-adapter @{:host d-host :bot-user-id "B"})
(defn snowflake [ago-ms] ((d 'ms-snowflake) (- (util/now-ms) ago-ms)))

(deftest "Discord: the board reads the guild's open threads the bot started"
  (array/push d-threads @{"id" "T1" "owner_id" "B" "last_message_id" (snowflake 60000)})
  (array/push d-threads @{"id" "T2" "owner_id" "B" "last_message_id" (snowflake 120000)})
  (array/push d-threads @{"id" "T3" "owner_id" "someone" "last_message_id" (snowflake 1000)})
  (array/push d-threads @{"id" "T4" "owner_id" "B" "last_message_id" (snowflake (* 8 24 3600000))})
  (put d-messages "T1" @[@{"id" "m2" "type" 0 "content" "" "author" @{"id" "B"}}
                         @{"id" "m1" "type" 0 "content" "Deployed.\nShip prod too?" "author" @{"id" "B"}}])
  (put d-messages "T2" @[@{"id" "m3" "type" 0 "content" "thanks!" "author" @{"id" "U9"}}])
  ((d 'note-answer-waiting) d-host "T1" ["m1"] nil)
  (def stop ((d 'start-discord-board) d-adapter @{"board_channel" "CB"}))
  (check (wait-until |(find |(and (= "POST" ($ :method)) (= "/channels/CB/messages" ($ :path))) d-calls) 5)
         "the board's message is posted in board_channel")
  (def posted (find |(and (= "POST" ($ :method)) (= "/channels/CB/messages" ($ :path))) d-calls))
  (def body (json/encode (posted :body)))
  (check (= 32768 (get-in posted [:body "flags"])) "Components V2")
  (check (string/find "### Threads" body))
  (check (string/find "**Needs you** · 1\\n<#T1> · 1m\\n-# Ship prod too?" body) "a waiting answer, its question in small print")
  (check (string/find "**No answer** · 1\\n<#T2> · 2m" body) "someone else spoke last")
  (check (not (string/find "T3" body)) "a thread someone else started is not the bot's")
  (check (string/find (string/format "%d" 0xFA8B3E) body) "Needs you wears its accent")
  (check (find |(and (= "PATCH" ($ :method)) (= "/channels/T4" ($ :path)) (= true (get-in $ [:body "archived"]))) d-calls)
         "a thread quiet past 7 days is closed")
  (check (string/find "-# 2 open · done threads close after 48 h quiet, any after 7 days" body))
  (check (= "M1" (store/state-get (organism/store) "channel-board" "CB")) "the store keeps the message's id")
  (check (string/find "<#T1> · 1m — Ship prod too?" (cells/run-command "threads" "" "s")) "/threads lists it")
  (def board (d 'discord-board))
  (def reads (length (filter |(= "/channels/T1/messages?limit=10" ($ :path)) d-calls)))
  ((d 'discord-board-pass) board)
  (check (= reads (length (filter |(= "/channels/T1/messages?limit=10" ($ :path)) d-calls)))
         "a thread whose newest message did not move is not read again")
  (check (not (find |(= "PATCH" ($ :method)) (filter |(string/has-prefix? "/channels/CB/messages/" ($ :path)) d-calls)))
         "a pass that changes nothing edits nothing")
  (put d-messages "T2" @[@{"id" "m4" "type" 0 "content" "Done: merged." "author" @{"id" "B"}}])
  (put (d-threads 1) "last_message_id" (snowflake 1000))
  ((d 'discord-board-pass) board)
  (def edit (last (filter |(= "/channels/CB/messages/M1" ($ :path)) d-calls)))
  (check (and edit (string/find "**Done** · 1\\n<#T2>" (json/encode (edit :body)))) "edited in place: done")
  (check (string/find "ncd:board:done" (json/encode (edit :body))) "Close all done while any is done")
  (defn press [data user]
    (array/clear d-calls)
    ((d 'discord-board-pressed) @{:id "i1" :token "tok" :data data :user-id user})
    (wait-until |(find |(string/has-prefix? "/interactions/" ($ :path)) d-calls) 5)
    (get-in (find |(string/has-prefix? "/interactions/" ($ :path)) d-calls) [:body "data" "content"]))
  (check (string/find "<#T1>" (press "ncd:board:all" "U9")) "Show all lists every thread")
  (check (= "<#T2> · 1m" (string/slice (press "ncd:board:all:done" "U9") (inc (length "**Done** · 1")))) "a section's own Show all")
  (check (= "No thread is under Running now." (press "ncd:board:all:running" "U9")))
  (check (= "Only the room's operators can close threads from the board." (press "ncd:board:done" "U9")))
  (check (= "Closing 1 done thread." (press "ncd:board:done" "U1")))
  (check (wait-until |(find |(and (= "PATCH" ($ :method)) (= "/channels/T2" ($ :path))) d-calls) 5) "the done thread is closed")
  (stop)
  (check (nil? (d 'discord-board)) "stopped"))

(deftest "Discord: the probe says whether the bot may close threads"
  (defn fetch-with [perms]
    (fn [path &opt method body]
      (cond (string/has-prefix? "/guilds/G/members/" path) @{:ok true :body @{"roles" ["R1"]}}
            (= path "/guilds/G/roles") @{:ok true :body @[@{"id" "G" "permissions" "0"} @{"id" "R1" "permissions" perms}
                                                          @{"id" "R2" "permissions" "8"}]}
            @{:ok false})))
  (check (deep= ["threads: can close them in \"Acme\"" true]
                (tuple/slice ((d 'guild-threads-line) "G" "Acme" "B" (fetch-with "17179869184")))) "Manage Threads")
  (check (deep= ["threads: can close them in \"Acme\"" true]
                (tuple/slice ((d 'guild-threads-line) "G" "Acme" "B" (fetch-with "8")))) "Administrator")
  (check (deep= ["threads: cannot close them in \"Acme\" - give its role Manage Threads, or invite it again with the link above" false]
                (tuple/slice ((d 'guild-threads-line) "G" "Acme" "B" (fetch-with "2048")))) "a role without either")
  (check (nil? ((d 'guild-threads-line) "G" "Acme" "B" (fn [&] @{:ok false}))) "unread roles say nothing"))

((provider :close))
((slack :close))
((tg :close))
(deftest "/threads refuses a word typed after it rather than ignore it"
  (def said (try (cells/run-command "threads" "zz" "s") ([e] (string e))))
  (check (= "/threads takes no argument; /threads alone lists every open thread" said) said))

(finish)
