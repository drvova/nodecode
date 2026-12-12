# test-cell-telegram.janet -- the Telegram adapter against a loopback Bot
# API: a private message polled in, answered by a turn of the mock provider,
# the answer posted back as a reply; the plans, the rich Markdown, the
# executor's envelope, the catch-up, the probe and the section.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/cells)
(import /nodecode/api)
(import /nodecode/boot)
(import /nodecode/config)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "cell-telegram"))
(os/setenv "XDG_CACHE_HOME" (util/path-join home "cache"))
(def provider (mock/start @[]))
(def token "123456:SECRET-token-value")
(def token-file (util/path-join home "tg-token"))
(spit token-file token)

# The Bot API: getUpdates hands out what the test queued, every send answers
# with a fresh message id.
(def updates @[])
(var next-id 1000)
(def tg
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (not (string/has-prefix? (string "/bot" token "/") path)) [404 @{"ok" false "description" "Not Found"}]
        (string/has-suffix? "/getMe" path) [200 @{"ok" true "result" @{"id" 777 "username" "nodecode_bot" "is_bot" true}}]
        (string/has-suffix? "/getUpdates" path)
        (do (def out (array/slice updates))
          (array/clear updates)
          (when (empty? out) (ev/sleep 0.05))
          [200 @{"ok" true "result" out}])
        (string/has-suffix? "/sendRichMessage" path)
        [200 @{"ok" true "result" @{"message_id" (++ next-id)}}]
        [200 @{"ok" true "result" true}]))))

(defn section [& extra]
  (merge {"token_file" token-file "allowed_users" ["42"] "api_base" (tg :url)
          "get_updates_timeout_seconds" 0 "poll_interval_ms" 25 "reactions" true}
         (table ;extra)))

(mock-config home (provider :url) "anthropic" {"channels" {"telegram" (section)}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

(def kit (do (cells/install "channel-telegram") (get-in cells/state [:cells "channel-kit" :env])))
(def tgenv (get-in cells/state [:cells "channel-telegram" :env]))
(defn k [sym] (get-in kit [sym :value] (get-in kit [sym :ref 0])))
(defn t [sym] (get-in tgenv [sym :value] (get-in tgenv [sym :ref 0])))

(defn message [id text &named from chat chat-type reply-to date]
  (def m @{"message_id" id "text" text "date" (or date (math/floor (os/time)))
           "chat" @{"id" (or chat 42) "type" (or chat-type "private")}
           "from" @{"id" (or from 42) "username" "ada" "is_bot" false}})
  (when reply-to (put m "reply_to_message" reply-to))
  m)

(var update-id 1)
(defn deliver [msg] (array/push updates @{"update_id" (++ update-id) "message" msg}))

(defn sends [] (channel-mock/calls tg "/sendRichMessage"))

(deftest "both cells load and the lane runs connected"
  (check (= :loaded (get-in cells/state [:cells "channel-kit" :status])) "the kit was installed first")
  (check (= :loaded (get-in cells/state [:cells "channel-telegram" :status])))
  (check (wait-until |(string/find "telegram: running, connected" (cells/run-command "channels" "" "s")) 5)
         "/channels shows the lane connected"))

(deftest "a private message becomes a turn and its answer a reply"
  (array/push (provider :script) {:text "Hello **Ada**, the answer is 4."})
  (deliver (message 11 "what is 2+2?"))
  (check (wait-until |(find |(string/find "the answer is 4" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 10)
         "the answer was posted")
  (def answer (find |(string/find "the answer is 4" (get-in $ [:json "rich_message" "markdown"] "")) (sends)))
  (check (= 11 (get-in answer [:json "reply_parameters" "message_id"])) "it replies to the ask")
  (check (= true (get-in answer [:json "reply_parameters" "allow_sending_without_reply"])))
  (check (= 42 (scan-number (string (get-in answer [:json "chat_id"])))) "in the asker's chat")
  (check (nil? (get-in answer [:json "disable_notification"])) "the answer pings its asker")
  # The prompt the provider saw carries the speaker line and the lane contract.
  (def req (last (provider :requests)))
  (def body (json/encode (req :json)))
  (check (string/find "ada (operator) [m11 u42" body) "the speaker line with its handles")
  (check (string/find "what is 2+2?" body))
  (check (string/find "one lane of a shared Telegram chat" body) "the lane contract rides the system message")
  (check (string/find "Telegram chat 42 (direct_message). The bot is @nodecode_bot, user id 777." body) "where it is")
  # Reactions: 👀 at admission, 👍 once answered.
  (check (wait-until |(find |(= "👍" (get-in $ [:json "reaction" 0 "emoji"])) (channel-mock/calls tg "/setMessageReaction")) 5)
         "the ask's reaction settles to 👍")
  (check (find |(= "👀" (get-in $ [:json "reaction" 0 "emoji"])) (channel-mock/calls tg "/setMessageReaction")) "👀 while it worked")
  # The exchange was written back into the room.
  (check (wait-until |(find |(and (= "turn.assistant_message_completed" ($ "type"))
                                  (string/find "the answer is 4" (json/encode ($ "payload"))))
                            (store/session-events (organism/store) "telegram-42")) 5)
         "the room remembers the exchange"))

(deftest "the next ask forks from a room that remembers the last one"
  (array/push (provider :script) {:text "You asked about 2+2."})
  (deliver (message 12 "what did I ask?"))
  (check (wait-until |(find |(string/find "You asked about" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 10))
  (def body (json/encode ((last (provider :requests)) :json)))
  (check (string/find "the answer is 4" body) "the lane's context holds the room's record"))

(deftest "a stranger's private message is refused and offered a pairing code"
  (def before (length (sends)))
  (deliver (message 13 "let me in" :from 99 :chat 99))
  (check (wait-until |(find |(string/find "Your pairing code is" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 5)
         "the stranger hears a code")
  (def text (get-in (find |(string/find "Your pairing code is" (get-in $ [:json "rich_message" "markdown"] "")) (sends))
                    [:json "rich_message" "markdown"]))
  (def code (get (peg/match ~(* (thru "code is ") (<- (some (range "AZ" "29")))) text) 0))
  (check (= 8 (length code)) "eight characters")
  (check (string/find "paired nobody; 1 code waiting" (cells/run-command "channels" "paired" "s")))
  (check (string/find "is let in" (cells/run-command "channels" (string "pair " code) "s")) "the operator pairs them")
  (check (wait-until |(find |(string/find "You're in" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 5))
  (check (string/find "paired ada (99)" (cells/run-command "channels" "paired" "s")))
  (array/push (provider :script) {:text "welcome aboard"})
  (deliver (message 14 "hello now" :from 99 :chat 99))
  (check (wait-until |(find |(string/find "welcome aboard" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 10)
         "a paired person is answered")
  (check (string/find "is no longer let in" (cells/run-command "channels" "unpair 99" "s"))))

(deftest "a slash command in the chat answers without a turn"
  (def turns (length (provider :requests)))
  (deliver (message 15 "/help"))
  (check (wait-until |(find |(string/find "/stop" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 5))
  (check (= turns (length (provider :requests))) "no model call")
  (deliver (message 16 "/stop"))
  (check (wait-until |(find |(string/find "no turn is running in this room" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 5)))

(deftest "a long answer is posted in chunks, the first replying to the ask"
  (def long (string/join (seq [i :range [0 400]] (string "line " i " of a long answer")) "\n"))
  (array/push (provider :script) {:text long})
  (def section (section "text_chunk_limit" 4000))
  (config/set-in! ["channels" "telegram"] section)
  (cells/reload-cell "channel-telegram")
  (check (wait-until |(string/find "telegram: running" (cells/run-command "channels" "" "s")) 5))
  (deliver (message 17 "write a lot"))
  (check (wait-until |(find |(string/find "line 399 of" (get-in $ [:json "rich_message" "markdown"] "")) (sends)) 10)
         "the whole answer lands")
  (def parts (filter |(string/find "of a long answer" (get-in $ [:json "rich_message" "markdown"] "")) (sends)))
  (check (> (length parts) 1) "in more than one message")
  # The limit is on the answer's own text; Telegram's hard line breaks
  # ("  " before each newline) are added after the cut.
  (check (all |(<= (length (string/replace-all "  \n" "\n" (get-in $ [:json "rich_message" "markdown"]))) 4000) parts)
         "each within the limit")
  (check (= 17 (get-in (first parts) [:json "reply_parameters" "message_id"])) "the first replies to the ask")
  (def chunks (filter |(string/find "line 399 of" (get-in $ [:json "rich_message" "markdown"] "")) (sends)))
  (check (= 1 (length chunks)) "the last line lands once")
  (def parts (filter |(get-in $ [:json "rich_message" "markdown"]) (sends)))
  (def firsts (filter |(string/find "line 0 of a long" (get-in $ [:json "rich_message" "markdown"] "")) parts))
  (check (= 17 (get-in (last firsts) [:json "reply_parameters" "message_id"])) "chunk 1 replies to the ask"))

(deftest "the poll's token never leaks into an error"
  (def failing (channel-mock/start (fn [req] [500 @{"ok" false "description" (string "boom at " (req :path))}])))
  (def exec ((t 'make-telegram-executor) :api-base (failing :url) :token token))
  (def r ((k 'execute-plan) exec ((t 'bot-plan) "/getMe" @{} 5 false "get_me")))
  (check (not (r :ok)))
  (check (not (string/find token (r :error))) "the token is redacted")
  (check (string/find "[redacted]" (r :error)))
  (check (string/find "get_me failed with status 500" (r :error)) "failure copy names the label")
  ((failing :close)))

(deftest "plans: rich markdown, reactions, edits, the envelope"
  (def plan ((t 'message-plan) @{:channel-id "-100" :thread-id "7"} @{:text "a <b> ![x](y)" :index 2 :total 3} :reply-to "5"))
  (check (= "/sendRichMessage" (plan :path)))
  (check (= "send_rich_message_chunk_2_of_3" (plan :audit-label)))
  (check (= 7 (get-in plan [:body "message_thread_id"])) "the topic as a number")
  (check (nil? (get-in plan [:body "reply_parameters"])) "only chunk 1 replies")
  (check (= true (get-in plan [:body "disable_notification"])) "a post that pings nobody is silent")
  (check (= "a &lt;b> \\![x](y)" (get-in plan [:body "rich_message" "markdown"])))
  (check (= "line one  \nline two" ((t 'rich-markdown) "line one\nline two")) "a soft break is kept")
  (check (= "```\n<x>\n```" ((t 'rich-markdown) "```\n<x>\n```")) "code passes as written")
  (def r ((t 'reaction-plans) @{:channel-id "1"} "9" "✅"))
  (check (= "👍" (get-in (r 0) [:body "reaction" 0 "emoji"])) "✅ is Telegram's 👍")
  (check (empty? (get-in ((t 'reaction-plans) @{:channel-id "1"} "9" nil) [0 :body "reaction"])) "nil takes it away")
  (def e ((t 'edit-message-plan) @{:channel-id "1" :thread-id "7"} "9" "new"))
  (check (nil? (get-in e [:body "message_thread_id"])) "an edit names no topic")
  (def rec ((k 'make-recording-executor) :responses [[400 @{"ok" false "description" "Bad Request: message is not modified"}]
                                                     [200 @{"ok" true "result" true}]]))
  (def wrapped ((t 'wrap-telegram-executor) rec))
  (check (((k 'execute-plan) wrapped e) :ok) "not modified is success")
  (check (nil? (((k 'execute-plan) wrapped e) :body)) "a bare acknowledgement is no answer")
  (check (= 3000 ((t 'telegram-retry-after-ms) 429 @{"parameters" @{"retry_after" 3}} nil))))

(deftest "message mapping: kinds, replies, topics, attachments"
  (def m ((t 'map-telegram-message)
           @{"message_id" 5 "date" 1700000000 "caption" "look"
             "chat" @{"id" -100 "type" "supergroup" "is_forum" true "title" "Team"}
             "from" @{"id" 42 "first_name" "Ada"}
             "message_thread_id" 9
             "photo" @[@{"file_id" "small" "file_size" 10} @{"file_id" "big" "file_size" 99 "file_unique_id" "u"}]
             "reply_to_message" @{"message_id" 4 "text" "earlier" "from" @{"id" 777 "username" "nodecode_bot"}}}
           :bot-user-id "777"))
  (def s (m "source"))
  (check (= "thread" (s "chat_kind")))
  (check (= "-100" (s "channel_id")))
  (check (= "9" (s "thread_id")))
  (check (= "Ada" (s "user_name")))
  (check (= true (s "addressed")) "a reply to the bot addresses it")
  (check (= "look" (m "text")) "a caption is the text")
  (check (= "big" (get-in m ["attachments" 0 "file_id"])) "the largest photo")
  (check (= "4" (get-in m ["reply" "id"])))
  (def root ((t 'map-telegram-message)
              @{"message_id" 6 "chat" @{"id" -100 "type" "supergroup"} "from" @{"id" 1} "message_thread_id" 9 "text" "hi"
                "reply_to_message" @{"message_id" 9 "forum_topic_created" @{"name" "x"}}}))
  (check (nil? (root "reply")) "a topic's root is no reply gesture")
  (check (= "hi" ((t 'telegram-strip-mention) "@NodeCode_Bot hi" "nodecode_bot")))
  (def a @{:catch-up-minutes 60})
  (def old @{"source" @{"sent_ms" (- (math/floor (* 1000 (os/time))) (* 30 60000))}})
  (check (= 30 (get-in ((t 'telegram-catch-up) a old) ["source" "late_minutes"])) "a late message says how late")
  (check (nil? ((t 'telegram-catch-up) a @{"source" @{"sent_ms" (- (math/floor (* 1000 (os/time))) (* 90 60000))}}))
         "past catch_up_minutes it is not answered")
  (check (= 11 ((t 'next-update-offset) [@{"update_id" 7} @{"update_id" 10}] 3))))

(deftest "the probe names the bot and the chats, never the token"
  (array/push updates @{"update_id" 50 "message" (message 30 "hi" :chat -5 :chat-type "group")})
  (def text ((k 'probe) "telegram"))
  (check (string/find "token: ok — bot @nodecode_bot (id 777)" text))
  (check (not (string/find token text)))
  (def r (cells/api "POST" "/api/gateway/config/probe" @{"path" ["channels" "telegram"]}))
  (check (string/find "token: ok" (r "text")) "the config probe route runs the check"))

(deftest "an absent section reads unconfigured, a disabled one has no row"
  (config/set-in! ["channels" "telegram"] nil)
  (cells/reload-cell "channel-telegram")
  (check (string/find "telegram: unconfigured — channels.telegram: still needed: token · allowed_chats or allowed_users"
                      (cells/run-command "channels" "" "s")))
  (config/set-in! ["channels" "telegram"] (section "enabled" false))
  (cells/reload-cell "channel-telegram")
  (check (not (string/find "telegram" (cells/run-command "channels" "" "s"))) "no row")
  (config/set-in! ["channels" "telegram"] nil)
  (config/set-in! ["channels" "telegram"] {"token_file" token-file "api_base" (tg :url)})
  (cells/reload-cell "channel-telegram")
  (check (string/find "telegram: refused — channels.telegram: still needed: allowed_chats or allowed_users"
                      (cells/run-command "channels" "" "s")) "an incomplete section refuses"))

((tg :close))
((provider :close))
(finish)
