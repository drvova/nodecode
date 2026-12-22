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
(import /nodecode/paths)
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
        # A token with no bot id in it is a path the Bot API does not know.
        (string/has-prefix? "/botabc/" path) [404 @{"ok" false "error_code" 404 "description" "Not Found"}]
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
  (check (= "No channel named “irc”: pick one" (get-in setup [:said 0])))
  # In the order /gateway's menu offers them, not the cells' own.
  (check (deep= @["telegram" "slack" "discord"] (map first (setup :cells))))
  (check (string/find "1. Telegram  not installed" (cs/view setup)))
  (check (string/find "3. Discord  not installed" (cs/view setup))))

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

(deftest "a pasted token the check refuses is not kept: its member and its file go, and the refusal is in words"
  (def before (config/get-in ["channels" "telegram"]))
  (def script @["abc"])
  (def said @[])
  (def setup (cs/new-setup call "telegram"))
  (cs/run setup (fn [text] (array/push said text))
          (fn [&opt seconds] (if (empty? script) :eof (let [l (script 0)] (array/remove script 0) l))))
  (def text (string/join said "\n"))
  (check (string/find "not found (404): Telegram knows no bot by this token" text) text)
  (check (not (string/find "{\"description\"" text)) (string "no raw answer: " text))
  (check (nil? (config/get-in ["channels" "telegram" "token_file"])) "the member went")
  (check (not (os/stat (util/path-join home "secrets" "channels.telegram.token_file"))) "the file went")
  (check (not (setup :wrote)) "nothing left written")
  (check (= "Telegram: nothing saved (the token was refused)" (last said)) "leaving says nothing is kept")
  (check (nil? (cs/abandon setup)) "said once")
  (check (dictionary? (config/get-in ["channels" "telegram"])) "a section there before the walk stays")
  (config/set-in! ["channels" "telegram"] before))

((tg :close))
((provider :close))
(deftest "a setup left before anything is saved turns its cell off again"
  (defn on? [name] (get (find |(= name ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (on? "channel-slack") "on, to read what it asks")
  (check (find |(string/find "leaving before you save turns it off" ($ 0)) (setup :done)) "and it says so, not that it is on for good")
  (check (= "Slack is off again: nothing saved" (cs/abandon setup)))
  (check (not (on? "channel-slack")) "off again")
  (check (nil? (cs/abandon setup)) "and once only"))

(deftest "the line shell's setup left before anything is saved turns its cell off again, and says so"
  (def said @[])
  (cs/run (cs/new-setup call "slack") (fn [text] (array/push said text)) (fn [&opt seconds] "q"))
  (check (= "Slack is off again: nothing saved" (last said)) (string/format "%j" said))
  (check (not (get (find |(= "channel-slack" ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on")) "off again"))

(deftest "a setup left before anything is saved turns off the kit it brought on too"
  (defn on? [name] (get (find |(= name ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (each c ["channel-telegram" "channel-kit"] (call "POST" "/api/gateway/cells" @{"name" c "on" false}))
  (check (not (on? "channel-kit")) "the kit off to begin")
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (and (on? "channel-slack") (on? "channel-kit")) "the channel brings the kit on")
  (check (= "Slack and channel-kit are off again: nothing saved" (cs/abandon setup)) "both named")
  (check (not (on? "channel-kit")) "the kit off again")
  (check (not (on? "channel-slack")) "and the channel"))

(deftest "Slack: a bot token alone goes on to the app token, and leaving then turns the cells off"
  (defn on? [name] (get (find |(= name ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (= :token (setup :step)) "the bot token asked first")
  (cs/token setup "xoxb-not-real")
  (check (and (= 1 (setup :secret-at)) (nil? (setup :said))) (string/format "past the bot token, not looping on it: %q %q" (setup :step) (setup :said)))
  (check (find |(string/find "checked once the rest is in" ($ 0)) (setup :done)) "the check waits, and says so")
  (check (= "app token" (get (cs/secret setup) 0))
         (string/format "the app token is asked: %q %q" (setup :step) (cs/secret setup)))
  (def left (cs/abandon setup))
  (check (and left (string/has-prefix? "Slack" left) (string/has-suffix? " off again: not finished, what you entered is kept" left))
         (string "leaving says what went off, then what is kept: " left))
  (check (not (on? "channel-slack")) "and the channel is off again"))

# A loopback Slack Web API: every method answers ok, so the check reads
# both tokens (the bot in no channel yet).
(def slack-api
  (channel-mock/start
    (fn [req] [200 @{"ok" true "user_id" "UBOT" "team" "Acme" "team_id" "T1" "url" "ws://127.0.0.1:9/"}])))

(deftest "Slack: the app token is pasted as a secret, kept in its 0600 file, never asked as raw keys"
  (config/set-in! ["channels" "slack"] @{"api_base" (slack-api :url)})
  (config/invalidate)
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (deep= @["bot token" "app token"] (map |($ "noun") (cs/secrets (setup :section)))) "both secrets declared")
  (check (not (find |(index-of ($ "name") ["app_token_env" "app_token_file"]) (cs/asked-fields (setup :section))))
         "neither app_token_env nor app_token_file is a typed field")
  (cs/token setup "xoxb-not-real")
  (check (= :token (setup :step)) (string/format "a paste again: %q %q" (setup :step) (setup :said)))
  (check (= "App token" (cs/display-label (get (cs/secret setup) 0))))
  (check (= "xapp-" (get (cs/secret setup) 4)) "the prefix its doc names")
  (check (string/find "App token: paste it here (xapp-…); it is kept in a 0600 file, never shown" (cs/view setup)) (cs/view setup))
  (cs/token setup "xapp-not-real")
  (def section (config/get-in ["channels" "slack"]))
  (check (= "xapp-not-real" (string/trim (slurp (section "app_token_file")))) "the app token is in its file")
  (check-mode (section "app_token_file") 8r600 "mode 0600")
  (check (nil? (section "app_token_env")) "no variable named")
  (check (= "xoxb-not-real" (string/trim (slurp (section "bot_token_file")))) "the bot token kept apart")
  (check (= :check (setup :step)) (string/format "the check, once both are in: %q %q" (setup :step) (setup :said)))
  (check (not (setup :check-failed)) (string/format "%q" (setup :check)))
  (check (find |(string/has-prefix? "app token: ok" $) (setup :check)) (string/format "%q" (setup :check)))
  (cs/abandon setup)
  (config/set-in! ["channels" "slack"] :remove)
  (config/invalidate))

# An organism of its own: a Slack section whose two tokens are pasted, a
# check that reads them, and a lane that refuses -- so the walk's end is
# a channel that did not connect.
(defn stub-organism [said &opt probe-text]
  (def kept @{})
  (defn field [name words] @{"name" name "type" (if (string/has-suffix? "_env" name) "env" "path") "doc" words
                             "set" (truthy? (kept name)) "essential" (truthy? (kept name))})
  (fn [method path body]
    (array/push said [method path body])
    (cond
      (= path "/api/gateway/cells") @{"cells" @[@{"name" "channel-slack" "on" true}]}
      (and (= method "GET") (= path "/api/gateway/config"))
      @{"sections" @[@{"key" "channels.slack" "path" @["channels" "slack"] "guide" "" "check" true "enabled" true
                       "needs" (if (and (kept "bot_token_file") (kept "app_token_file")) "complete" "still needed: bot token · app token")
                       "secret" @{"noun" "bot token" "env" "bot_token_env" "file" "bot_token_file"}
                       "secrets" @[@{"noun" "bot token" "env" "bot_token_env" "file" "bot_token_file"}
                                   @{"noun" "app token" "env" "app_token_env" "file" "app_token_file"}]
                       "fields" @[(field "bot_token_env" "environment variable holding the bot token (xoxb-)")
                                  (field "bot_token_file" "file holding the bot token (xoxb-)")
                                  (field "app_token_env" "environment variable holding the app-level token (xapp-)")
                                  (field "app_token_file" "file holding the app-level token (xapp-)")]}]}
      (and (= method "POST") (= path "/api/gateway/config") (body "secret"))
      (do (put kept (or (body "field") "bot_token_file") true) "kept")
      (= path "/api/gateway/config/probe") @{"text" (or probe-text "bot token: ok -- <@UBOT>\napp token: ok -- Socket Mode answers")}
      (string/has-prefix? "/api/channels?op=restart" path) @{}
      (= path "/api/channels")
      @{"channels" @[@{"id" "slack" "state" "refused" "detail" "app_token_env names SLACK_APP_TOKEN, which is unset or empty"}]}
      (error (string "no stub for " method " " path)))))

(deftest "Slack: a launch that does not connect is no Done: it says why and offers to fix it"
  (def said @[])
  (def setup (cs/new-setup (stub-organism said) "slack"))
  (cs/start setup)
  (cs/reply setup "xoxb-1")
  (check (not (find |(get-in $ [2 "field"]) said)) "the bot token, the section's first secret, names no field")
  (cs/reply setup "xapp-1")
  (check (find |(= "app_token_file" (get-in $ [2 "field"])) said) "the app token written as the app token's secret")
  (check (= :check (setup :step)))
  (cs/reply setup "")
  (check (= :launch-failed (setup :step)) (string/format "not done: %q %q" (setup :step) (setup :said)))
  (check (= "refused - app_token_env names SLACK_APP_TOKEN, which is unset or empty" (setup :failure)))
  (check (not (find |(string/find "did not connect" ($ 0)) (setup :done))) "the failure is never folded as done")
  (check (string/find "Slack did not connect: refused" (cs/view setup)) (cs/view setup))
  (check (string/find "f goes back to fix it" (cs/view setup)))
  (cs/reply setup "f")
  (check (and (= :token (setup :step)) (= 0 (setup :secret-at))) (string/format "Fix it: back to the tokens: %q" (setup :step)))
  (check (nil? (setup :failure))))

(deftest "Slack: a token the check refuses is no longer said to be kept"
  (def setup (cs/new-setup (stub-organism @[] "bot token: slack auth_test failed: invalid_auth\napp token: ok") "slack"))
  (cs/start setup)
  (cs/reply setup "xoxb-1")
  (cs/reply setup "xapp-1")
  (check (setup :check-failed))
  (def view (cs/folded setup))
  (check (string/find "✗ bot token refused by the check" view) view)
  (check (not (string/find "bot token kept" view)) view))

(deftest "Slack: a bot token without xoxb- is refused before it is kept, an app token named as one"
  (def setup (cs/new-setup call "slack"))
  (cs/start setup)
  (check (= :token (setup :step)) "the bot token asked first")
  (cs/token setup "abc")
  (check (and (= :token (setup :step)) (= 0 (or (setup :secret-at) 0))) "still the bot token")
  (check (= "That is not a bot token: a bot token starts with xoxb-." (get-in setup [:said 0])) (string/format "%q" (setup :said)))
  (check (not (setup :wrote)) "nothing kept")
  (cs/token setup "xapp-1-pasted-here")
  (check (= "That looks like the app token (xapp-); the bot token starts with xoxb-." (get-in setup [:said 0]))
         (string/format "%q" (setup :said)))
  (check (not (setup :wrote)) "still nothing kept")
  (cs/abandon setup))

(deftest "Slack: leaving after the bot token, its cell on before, says the token is kept and how to finish"
  (def setup (cs/new-setup (stub-organism @[]) "slack"))
  (cs/start setup)
  (cs/reply setup "xoxb-1")
  (check (= 1 (setup :secret-at)) "on to the app token")
  (check (= "Slack is not finished: what you entered is kept; /gateway setup slack finishes it" (cs/abandon setup)))
  (check (nil? (cs/abandon setup)) "said once"))

(deftest "Telegram: a refused token takes back the section its paste made, so the channel reads Not set again"
  (def said @[])
  (var present false)
  (def kept @{})
  (defn organism [method path body]
    (array/push said [method path body])
    (cond
      (= path "/api/gateway/cells") @{"cells" @[@{"name" "channel-telegram" "on" true}]}
      (and (= method "GET") (= path "/api/gateway/config"))
      @{"sections" @[@{"key" "channels.telegram" "path" @["channels" "telegram"] "guide" "" "check" true "enabled" true
                       "present" present "needs" "still needed: token"
                       "secret" @{"noun" "token" "env" "token_env" "file" "token_file"}
                       "secrets" @[@{"noun" "token" "env" "token_env" "file" "token_file" "set" (truthy? (kept "token_file"))}]
                       "fields" @[@{"name" "token_env" "type" "env" "doc" "" "set" false}
                                  @{"name" "token_file" "type" "path" "doc" "" "set" (truthy? (kept "token_file"))}]}]}
      (and (= method "POST") (= path "/api/gateway/config") (body "secret"))
      (do (set present true) (put kept "token_file" true) "kept")
      (and (= method "POST") (= path "/api/gateway/config") (body "remove"))
      (do (if (= 2 (length (body "path"))) (set present false) (put kept "token_file" nil)) "removed")
      (= path "/api/gateway/config/probe") @{"text" "token: not found (404): Telegram knows no bot by this token"}
      (error (string "no stub for " method " " path))))
  (def setup (cs/new-setup organism "telegram"))
  (cs/start setup)
  (cs/reply setup "abc")
  (check (setup :check-failed) "the check refused it")
  (def removes (filter |(get-in $ [2 "remove"]) said))
  (check (deep= @[["channels" "telegram" "token_file"] ["channels" "telegram"]] (map |(tuple ;(get-in $ [2 "path"])) removes))
         (string/format "the member went, its file with it, then the section: %q" removes))
  (check (not present) "no empty section left behind")
  (check (= "Telegram: nothing saved (the token was refused)" (cs/abandon setup)) "leaving says so"))

((slack-api :close))

(deftest "a cell turned the way it already is: the organism says so, and does nothing"
  (defn switch [name on] (get (call "POST" "/api/gateway/cells" @{"name" name "on" on}) "text"))
  (switch "channel-slack" true)
  (check (= "channel-slack is already on" (switch "channel-slack" true)))
  (check (= "channel-slack is off" (switch "channel-slack" false)))
  (check (= "channel-slack is already off" (switch "channel-slack" false)))
  (check (= "channel-slack is on" (switch "channel-slack" true)))
  # Kept but disabled, it is off: its folder stays.
  (switch "channel-slack" false)
  (def dir (util/path-join (paths/cells-dir) "kept-off"))
  (util/mkdirp dir)
  (config/set-in! ["cells" "kept-off" "enabled"] false)
  (check (= "kept-off is already off" (switch "kept-off" false)))
  (check (util/dir? dir) "not sent to the trash")
  (def [ok why] (try [true (switch "no-such-cell" false)] ([e] [false (string e)])))
  (check (and (not ok) (string/find "no-such-cell is not in " why)) why))

(deftest "a config.jsonc that does not parse is said before a cell is switched on or a token asked for"
  (def file (util/path-join home "config.jsonc"))
  (def before (slurp file))
  (defn on? [] (get (find |(= "channel-slack" ($ "name")) ((call "GET" "/api/gateway/cells" nil) "cells")) "on"))
  (call "POST" "/api/gateway/cells" @{"name" "channel-slack" "on" false})
  (def setup (cs/new-setup call "slack"))
  (defer (do (spit file before) (config/invalidate) (cs/abandon setup))
    (spit file `{ "general": { nope`)
    (config/invalidate)
    (cs/start setup)
    (check (= :loading (setup :step)) (string/format "no token asked for: %q" (setup :step)))
    (check (string/has-prefix? "Nothing can be saved until this is mended: config.jsonc: malformed JSON at byte" (get (setup :said) 0 ""))
           (string/format "%q" (setup :said)))
    (check (string/find "Enter tries again" (cs/view setup)) (cs/view setup))
    (check (not (on?)) "and nothing switched on")
    (spit file before)
    (config/invalidate)
    (cs/reply setup "")
    (check (= :token (setup :step)) (string/format "mended, it goes on: %q" (setup :said)))))

(finish)
