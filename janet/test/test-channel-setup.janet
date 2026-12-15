# test-channel-setup.janet -- /gateway setup over the organism's control
# surface: the Telegram channel set up from nothing against a loopback Bot
# API -- the cell switched on, the token kept and checked, the chats and
# people picked from what the token sees, the channel started and
# connected -- driven line by line as the shell drives it; and the pure
# helpers a UI shares.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/api)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/channel-setup :as cs)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "channel-setup"))
(os/setenv "XDG_CACHE_HOME" (util/path-join home "cache"))
(def provider (mock/start @[]))
(def token "424242:SETUP-token")

# The Bot API: the probe's getUpdates (it asks with a limit) sees one chat;
# the lane's long poll sees nothing.
(def tg
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (not (string/has-prefix? (string "/bot" token "/") path)) [401 @{"ok" false "description" "Unauthorized"}]
        (string/has-suffix? "/getMe" path) [200 @{"ok" true "result" @{"id" 777 "username" "nodecode_bot"}}]
        (string/has-suffix? "/getUpdates" path)
        (if (get-in req [:json "limit"])
          [200 @{"ok" true "result" @[@{"update_id" 1 "message" @{"message_id" 5 "text" "hi"
                                                               "chat" @{"id" 42 "type" "private" "first_name" "Ada"}
                                                               "from" @{"id" 42 "username" "ada"}}}]}]
          (do (ev/sleep 0.05) [200 @{"ok" true "result" @[]}]))
        [200 @{"ok" true "result" true}]))))

(mock-config home (provider :url) "anthropic"
             {"channels" {"telegram" {"api_base" (tg :url) "get_updates_timeout_seconds" 0 "poll_interval_ms" 25}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

# The shell's call goes through the admin op as JSON; so does this one.
(defn call [method path body]
  (json/decode (json/encode (cells/api method path (and body (json/decode (json/encode body)))))))

(deftest "the helpers a UI shares"
  (def choices [["C1" "#random"] ["C2" "#general  Home"] ["C3" "#x"] ["C4" "#y"]])
  (check (deep= @["C1" "C3" "C4" "C2" "U9"] (cs/picks "1, 3-4, #general, U9" choices)) "numbers, ranges, names, ids")
  (check (deep= @["C1" "C2" "C3" "C4"] (cs/picks "all" choices)))
  (check (= "C2" (cs/named "General" choices)) "a name, case and # aside")
  (check (= "all 4: #random, #general, #x, +1 more" (cs/names ["C1" "C2" "C3" "C4"] choices)))
  (check (= "#random, #x" (cs/names ["C1" "C3"] choices)))
  (check (deep= @["C1" "C2" "C3" "C4"] (cs/toggle-pick choices @[] 0)) "the all row ticks every one")
  (check (deep= @[] (cs/toggle-pick choices @["C1" "C2" "C3" "C4"] 0)) "or none")
  (check (deep= @["C2"] (cs/toggle-pick choices @["C1" "C2"] 1)))
  (check (= "slack" (cs/channel-id "nodecode-channel-slack")))
  (check (= "slack" (cs/channel-id "channel-slack")))
  (check (= "Bot token variable" (cs/display-label "bot_token_env"))))

(deftest "a channel not on offer is asked for"
  (def setup (cs/new-setup call "irc"))
  (cs/start setup)
  (check (= :channel (setup :step)) "the list of channels")
  (check (= "No channel irc here; pick one." (get-in setup [:said 0])))
  (check (deep= @["discord" "slack" "telegram"] (map first (setup :cells))))
  (check (string/find "1. Discord  not installed" (cs/view setup)))
  (check (string/find "3. Telegram  not installed" (cs/view setup))))

(deftest "Telegram set up from nothing, line by line"
  (def script @[token "" "1" "" "1"])
  (def said @[])
  (def setup (cs/new-setup call "telegram"))
  (def last-line (cs/run setup (fn [text] (array/push said text))
                         (fn [&opt seconds] (if (empty? script) :eof (let [l (script 0)] (array/remove script 0) l)))))
  (def text (string/join said "\n"))
  (check (string/find "Set up Telegram" text))
  (check (string/find "channel-telegram is on" text) "the cell was switched on")
  (check (string/find "On Telegram's side first:" text) "the guide's steps")
  (check (string/find "What the token sees:" text))
  (check (string/find "token: ok — bot @nodecode_bot (id 777)" text) "the check read the token")
  (check (not (string/find token text)) "the token is never shown")
  (check (string/find "allowed chats: Ada" text) "a chat picked by number")
  (check (string/find "- allowed users: none" text) "a field left as it was")
  (check (string/find "owner: ada" text) "the owner picked")
  (check (= "telegram is connected" (get last-line 0)) "the channel started and connected")
  (check (= :done (setup :step)))
  (def section (config/get-in ["channels" "telegram"]))
  (check (deep= @["42"] (section "allowed_chats")))
  (check (deep= @["42"] (section "owner")))
  (check (= token (string/trim (slurp (section "token_file")))) "the token is in its file")
  (check-mode (section "token_file") 8r600 "mode 0600")
  (check (wait-until |(string/find "telegram: running, connected" (cells/run-command "channels" "" "s")) 5)))

(deftest "a token the check refuses: only another paste is offered, and no refusal is ticked"
  (def script @["1:bad" "" token])
  (def said @[])
  (def setup (cs/new-setup call "telegram"))
  (cs/run setup (fn [text] (array/push said text))
          (fn [&opt seconds] (if (empty? script) :eof (let [l (script 0)] (array/remove script 0) l))))
  (def text (string/join said "\n"))
  (check (string/find "unauthorized (401)" text) text)
  (check (not (find |(string/find "unauthorized" ($ 0)) (setup :done))) "the refusal is never folded as done")
  (check (string/find "token: ok — bot @nodecode_bot" text) "Enter went back to the paste, and the good token was read")
  (check (not (setup :check-failed)))
  (check (= token (string/trim (slurp ((config/get-in ["channels" "telegram"]) "token_file")))) "the good token is kept"))

((tg :close))
((provider :close))
(deftest "a setup left before anything is saved turns its cell off again"
  (defn on? [name] (get (find |(= name ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (on? "channel-slack") "on, to read what it asks")
  (check (find |(string/find "leaving before you save turns it off" ($ 0)) (setup :done)) "and it says so, not that it is on for good")
  (check (= "Nothing saved: channel-slack is off again" (cs/abandon setup)))
  (check (not (on? "channel-slack")) "off again")
  (check (nil? (cs/abandon setup)) "and once only"))

(deftest "a setup left before anything is saved turns off the kit it brought on too"
  (defn on? [name] (get (find |(= name ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (each c ["channel-telegram" "channel-kit"] (call "POST" "/api/gateway/cells" @{"name" c "on" false}))
  (check (not (on? "channel-kit")) "the kit off to begin")
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (and (on? "channel-slack") (on? "channel-kit")) "the channel brings the kit on")
  (check (= "Nothing saved: channel-slack and channel-kit are off again" (cs/abandon setup)) "both named")
  (check (not (on? "channel-kit")) "the kit off again")
  (check (not (on? "channel-slack")) "and the channel"))

(deftest "Slack: a bot token alone goes on to the app token, and leaving then turns the cells off"
  (defn on? [name] (get (find |(= name ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (= :token (setup :step)) "the bot token asked first")
  (cs/token setup "xoxb-not-real")
  (check (not= :token (setup :step)) (string/format "past the token step, not looping on it: %q %q" (setup :step) (setup :said)))
  (check (find |(string/find "checked once the rest is in" ($ 0)) (setup :done)) "the check waits, and says so")
  (check (find |(string/find "app_token" (or ($ "name") "")) (array/concat @[] (or (setup :fields) @[]) (if (setup :field) @[(setup :field)] @[])))
         (string/format "the app token is asked: %q" (get (setup :field) "name")))
  (def left (cs/abandon setup))
  (check (and left (string/has-prefix? "Not finished (what you entered is kept)" left)) (string "leaving says what is kept: " left))
  (check (not (on? "channel-slack")) "and the channel is off again"))

(finish)
