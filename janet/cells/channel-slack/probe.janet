# channel-slack/probe.janet -- what the tokens can see, and the
# channels.slack section a setup reads.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (probe.lisp). The read-only
# half of onboarding: probe-channel resolves both secrets the way
# start-channel does, asks Slack who the bot is, whether the app token
# opens a socket (a ticket nobody dials), which conversations the bot is in
# and who is in the workspace, and answers a text -- never a token -- so
# channel and user ids are picked by name.

(def probe-shown "How many channels or people one probe line names before it counts the rest." 30)

(defn probe-executors
  "[BOT APP]: the executors the bot token and the app token speak through;
  EXECUTOR, the scripted test seam, stands for both."
  [section &opt executor]
  (def executor (or executor executor-override))
  (if executor
    (let [wrapped (wrap-slack-executor executor)] [wrapped wrapped])
    (let [api-base (config-string section "api_base" slack-api-base)]
      [(make-slack-executor :api-base api-base :token (resolve-channel-secret section "bot_token"))
       (make-slack-executor :api-base api-base :token (resolve-channel-secret section "app_token"))])))

(defn probe-reads
  "[ME SOCKET CONVERSATIONS PEOPLE], each an execution: auth.test,
  apps.connections.open, and -- when the bot token answered -- the
  conversations the bot is in and the workspace's people."
  [section &opt executor timeout]
  (def [bot app] (probe-executors section executor))
  (def timeout (or timeout 15))
  (defn read-plan [path label] (execute-plan bot (rest-plan "GET" path label false timeout)))
  (def me (execute-plan bot (api-plan "auth.test" nil "auth_test" :timeout-seconds timeout)))
  (def socket (execute-plan app (api-plan "apps.connections.open" nil "connections_open" :timeout-seconds timeout)))
  [me socket
   (and (me :ok) (read-plan "/users.conversations?types=public_channel,private_channel,mpim,im&exclude_archived=true&limit=200" "conversations"))
   (and (me :ok) (read-plan "/users.list?limit=200" "people"))])

(defn- text-at [d & path]
  (def v (and (dictionary? d) (get-in d path)))
  (when (and (string? v) (not (util/blank? v))) v))

(defn probe-people
  "PEOPLE's answer as [id name] pairs: the humans, neither bots nor
  deactivated, in the order Slack listed them."
  [people]
  (def members (and people (people :ok) (dictionary? (people :body)) (get-in people [:body "members"])))
  (seq [u :in (if (indexed? members) members [])
        :when (and (dictionary? u) (not (u "is_bot")) (not (u "deleted")) (not= "USLACKBOT" (u "id")))]
    [(u "id") (or (text-at u "profile" "display_name") (text-at u "real_name") (text-at u "name"))]))

(defn probe-conversations
  "CONVERSATIONS' answer as [id label] pairs: a channel by its #name,
  private ones said so, a DM by the person it is with."
  [conversations people]
  (def channels (and conversations (dictionary? (conversations :body)) (get-in conversations [:body "channels"])))
  (seq [c :in (if (indexed? channels) channels []) :when (dictionary? c)]
    [(c "id")
     (cond (c "is_im") (let [user (c "user")]
                         (string "DM with " (or (get (find |(= user ($ 0)) people) 1) user)))
           (c "is_mpim") "group DM"
           (string "#" (c "name") (if (c "is_private") " (private)" "")))]))

(defn token-problem
  "Why the tokens do not serve a lane, or nil."
  [me socket]
  (defn why [result noun hint]
    (unless (result :ok)
      (string noun ": " (probe-failure result)
              (if (string/find "invalid_auth" (or (result :error) "")) (string " -- " hint) ""))))
  (or (why me "bot token" "copy the Bot User OAuth Token (xoxb-) from OAuth & Permissions")
      (why socket "app token" "generate an App-Level Token (xapp-) with connections:write under Basic Information")))

(defn- named [pairs]
  (def shown (slice pairs 0 (min (length pairs) probe-shown)))
  (string (string/join (map (fn [[id label]] (string label " " id)) shown) ", ")
          (if (> (length pairs) probe-shown) (string ", +" (- (length pairs) probe-shown) " more") "")))

(defn probe-channel
  "What the tokens in SECTION can see, as lines: the bot's identity,
  whether Socket Mode answers, the conversations the bot is in and the
  people in the workspace. Read only: the socket ticket is never dialled.
  The answer never carries a token."
  [section &opt executor]
  (def [me socket conversations people] (probe-reads section executor))
  (def lines @[])
  (when (me :ok)
    (array/push lines (string "bot token: ok -- <@" (get-in me [:body "user_id"]) "> in workspace "
                              (get-in me [:body "team"]) " (" (get-in me [:body "team_id"]) ")")))
  (when (socket :ok) (array/push lines "app token: ok -- Socket Mode answers"))
  (when-let [problem (token-problem me socket)] (array/push lines problem))
  (when conversations
    (def humans (and people (people :ok) (probe-people people)))
    (def rooms (and (conversations :ok) (probe-conversations conversations (or humans []))))
    (array/push lines (cond (not (conversations :ok)) (string "channels: " (probe-failure conversations))
                            (empty? rooms) "channels: none yet -- /invite the bot into a channel, or open a DM with it and say something"
                            (string "channels: " (named rooms))))
    (when (and humans (not (empty? humans)))
      (array/push lines (string "people: " (named humans)))))
  (string/join lines "\n"))

(defn- probe-choices [section reader]
  (def [me socket conversations people] (probe-reads section))
  (when-let [problem (token-problem me socket)] (config-error problem))
  (reader conversations (if (and people (people :ok)) (probe-people people) @[])))

(defn probe-channel-choices
  "The conversations the bot is in as [[id label] ...] -- what a setup
  offers for allowed_channels."
  [section]
  (probe-choices section (fn [conversations people]
                           (if (and conversations (conversations :ok)) (probe-conversations conversations people) @[]))))

(defn probe-user-choices
  "The workspace's people as [[id name] ...] -- what a setup offers for
  allowed_users and owner."
  [section]
  (probe-choices section (fn [_ people] people)))

(def manifest-folder
  "The folder this cell's manifest.json is in, as the setup guide names
  it: where the cell is installed, the home written ~."
  (util/home-abbreviated ((dyn :nc/cell) :dir)))

(define-section ["channels" "slack"]
  {:guide (string "api.slack.com/apps: Create New App, From a manifest, pick the workspace and paste manifest.json from " manifest-folder " — it turns on Socket Mode, the bot user, the Messages tab, the scopes, the events and the /nodecode command; Install to Workspace, then copy the Bot User OAuth Token (xoxb-) from OAuth & Permissions; under Basic Information, App-Level Tokens, generate one with the connections:write scope and copy it (xapp-); both are kept in files or environment variables, never in the config; /invite the bot into a channel, or open a DM with it; with the tokens saved, channels and people are picked by name.")
   :check probe-channel
   :one-of [["bot_token_env" "bot_token_file"] ["app_token_env" "app_token_file"]]
   :any-of [["allowed_channels" "allowed_users"]]
   :fields
   [["bot_token_env" :env :doc "environment variable holding the bot token (xoxb-)"]
    ["bot_token_file" :path :doc "file holding the bot token (xoxb-)"]
    ["app_token_env" :env :doc "environment variable holding the app-level token (xapp-)"]
    ["app_token_file" :path :doc "file holding the app-level token (xapp-)"]
    ["allowed_channels" :list :doc "conversation ids the bot answers in; a DM's is its D id" :choices probe-channel-choices]
    ["allowed_users" :list :doc "user ids allowed to drive the bot" :choices probe-user-choices]
    ["owner" :list :doc "the operator's user id, whose word is standing policy in the channel" :choices probe-user-choices]
    ["require_mention" :boolean :default true :doc "in channels, answer when @mentioned or in a thread the bot answers in; a DM always answers"]
    ["allow_bots" :choice :options ["none" "mentions" "all"] :default "none" :doc "other bots' messages: none ignores them, mentions answers one that @mentions this bot, all treats them as people's; the bot's own are always ignored"]
    ["free_response_channels" :list :choices probe-channel-choices :doc "channel ids where every allowed message may open a turn"]
    ["require_mention_channels" :list :choices probe-channel-choices :doc "channel ids where a message must mention the bot, whatever require_mention says"]
    ["ignored_channels" :list :choices probe-channel-choices :doc "channel ids the bot reads neither as prompts nor as context"]
    ["allowed_workspaces" :list :doc "workspace ids (T...) whose people may drive the bot; empty admits anyone the other lists admit -- set it when a channel is shared with another organization (Slack Connect)"]
    ["mention_patterns" :list :doc "case-insensitive wake words that address the bot where a mention is required"]
    ["mention_groups" :list :doc "user group ids (S...) whose mention addresses the bot where a mention is required, as its own does"]
    ["dm_policy" :choice :options ["allow" "disabled"] :default "allow" :doc "direct messages"]
    ["group_policy" :choice :options ["allow" "disabled"] :default "allow" :doc "group direct messages"]
    ["reactions" :boolean :default false :doc "mark each ask on the message itself: 👀 from admission through the working turn, then ✅ when its answer lands or ❌ when it fails; needs reactions:write"]
    ["board_channel" :string :choices probe-channel-choices :doc "a channel the bot keeps one message in, edited in place: every thread it answers in, by who moves next (needs you, no answer, running, done), named by its ask and linked; a done thread leaves after 48 hours quiet, any other after 7 days; DM threads never show"]
    ["catch_up_minutes" :integer :default 60 :doc "after the bot was away -- a restart, a machine that was off -- read what its conversations said in the last this-many minutes of it and answer the asks it missed, each marked as late; 0 never"]
    ["turn_budget_minutes" :integer :default 0 :doc "minutes an ask's turn may run: past them it is stopped and says so; 0, the default, caps nothing"]
    ["soul_file" :path :doc "a SOUL.md whose text is the channel's standing persona"]]})
