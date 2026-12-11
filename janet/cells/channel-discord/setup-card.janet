# channel-discord/setup-card.janet -- /channels setup: the owner's card of
# Discord's own pickers.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (setup-card.lisp).
#
# Where the bot answers and who may use it, changed from Discord itself, on
# any device: the bot's owner runs /channels setup in a channel of the
# server and gets a card only they see, holding Discord's own channel, user
# and role pickers (the kit's picker), an All channels button, and Save and
# Cancel. A pick is held (setup-drafts) and the card redrawn with it; Save
# writes the members a pick changed into channels.discord and takes the
# section into the running lane's admission at once
# (discord-section-policy), no restart. The kit draws the command and gates
# it (setup-command); a press says its line back as `/channels setup VERB
# ID...' (picked-line), so typing one does what pressing does.
#
# Upstream draws the card as a panel -- a title, fields and a tone over
# the pickers; here its words carry the title, the context and the fields
# as lines, the pickers and buttons under them.

(def setup-draft-ms
  "How long a card's held picks outlive their last touch: Discord answers a
  card's press for fifteen minutes after its interaction, and a card is
  opened again with the command."
  (* 30 60 1000))

(def setup-drafts
  "[user id, guild id] -> what that person's setup card holds until Save:
  :channels :users :roles the picked ids, :touched the members a pick
  changed, :all whether All channels was pressed last, :text the server's
  text channels as [[id name] ...], :role-ids its roles, :at when it was
  touched."
  @{})

(def application-owners-of "Host -> the user ids its application names as owner." @{})

(defn setup-get
  "The decoded body of GET PATH through HOST's executor, or nil when it failed."
  [host path label]
  (def r (execute-plan (host :executor) (rest-plan "GET" path label false 15)))
  (and (r :ok) (r :body)))

(defn application-owners
  "The user ids HOST's application names its owners, read once: the owner,
  or the members of the team that owns it."
  [host]
  (or (application-owners-of host)
      (let [app (setup-get host "/applications/@me" "setup_application")
            team (and (dictionary? app) (dictionary? (app "team")) (app "team"))
            ids (if team
                  (seq [m :in (or (json-array team "members") []) :let [id (json-string m "user" "id")] :when id] id)
                  (when-let [id (and (dictionary? app) (json-string app "owner" "id"))] @[id]))]
        (when (and ids (not (empty? ids))) (put application-owners-of host ids))
        ids)))

(defn application-owner?
  "Whether USER-ID owns HOST's application (application-owners)."
  [host user-id]
  (truthy? (index-of user-id (or (application-owners host) []))))

(defn discord-section
  "channels.discord as the config says it now, or nil."
  []
  (let [s (config/get-in ["channels" "discord"])] (when (dictionary? s) s)))

(defn section-ids
  "The ids the list member NAME of SECTION holds, in order."
  [section name]
  (def v (and (dictionary? section) (section name)))
  (if (and (indexed? v) (not (string? v)))
    (filter |(and (string? $) (not (empty? $))) v)
    @[]))

(defn- among [ids others] (filter |(index-of $ others) ids))
(defn- without [ids gone] (filter |(not (index-of $ gone)) ids))

(defn setup-open
  "A fresh draft for KEY from the section as it is, over GUILD's text
  channels and roles; nil when the server could not be read."
  [host key guild]
  (def channels (setup-get host (string "/guilds/" guild "/channels") "setup_channels"))
  (def roles (setup-get host (string "/guilds/" guild "/roles") "setup_roles"))
  (def section (discord-section))
  (when (and (indexed? channels) (indexed? roles))
    (def text (seq [c :in channels :when (index-of (json-integer c "type") probed-channel-types)]
                [(json-string c "id") (json-string c "name")]))
    # @everyone is the guild's own id, and a managed role is a bot's or a
    # booster's, held by no one a pick could mean.
    (def role-ids (seq [r :in roles :let [id (json-string r "id")]
                        :unless (or (= id guild) (= true (r "managed")))]
                    id))
    (def draft @{:channels (among (section-ids section "allowed_channels") (map first text))
                 :users (section-ids section "allowed_users")
                 :roles (among (section-ids section "allowed_roles") role-ids)
                 :touched @[] :all false :text text :role-ids role-ids :at (util/now-ms)})
    (put setup-drafts key draft)
    draft))

(defn setup-draft
  "KEY's held draft while it is fresh, else nil (and forgotten)."
  [key]
  (def draft (setup-drafts key))
  (cond (nil? draft) nil
        (> (- (util/now-ms) (draft :at)) setup-draft-ms) (do (put setup-drafts key nil) nil)
        draft))

(defn setup-pick
  "Hold IDS as KEY's draft's MEMBER (:channels :users :roles), ALL saying
  the All channels button picked them. The draft, or nil when it expired."
  [key member ids &named all]
  (when-let [draft (setup-draft key)]
    (put draft member (distinct ids))
    (unless (index-of member (draft :touched)) (array/push (draft :touched) member))
    # A channel pick says whether it was All; any other keeps it.
    (when (= member :channels) (put draft :all (truthy? all)))
    (put draft :at (util/now-ms))
    draft))

(defn said-ids
  "IDS as Discord draws mentions of them, each through FORM (a function of
  the id), the first CAP of them and how many more; NONE for none."
  [ids form &named none cap]
  (def cap (or cap 10))
  (if (empty? ids)
    (or none "none yet")
    (string (string/join (map form (take cap ids)) ", ")
            (if (> (length ids) cap) (string ", +" (- (length ids) cap) " more") ""))))

(defn setup-fields
  "DRAFT's picks as the card's fields: where it answers, who may use it."
  [draft]
  (def channels (draft :channels))
  [["Channels" (if (and (draft :all) (not (empty? channels)))
                 (string "all " (length channels) " text channels")
                 (said-ids channels |(string "<#" $ ">") :none "none in this server"))]
   ["People" (said-ids (draft :users) |(string "<@" $ ">") :none "only the owner")]
   ["Roles" (said-ids (draft :roles) |(string "<@&" $ ">") :none "none")]])

(defn setup-view
  "[TEXT CONTROLS]: the card for KEY's draft, NOTICE said over it."
  [key &named notice]
  (def draft (setup-draft key))
  (def text (draft :text))
  [(string "**Where should I answer, and for whom?**\n-# Only you see this card. Nothing changes until Save."
           (if notice (string "\n" notice) "")
           "\n\n" (string/join (map (fn [[name value]] (string "**" name "**: " value)) (setup-fields draft)) "\n"))
   [(picker :channel "Pick the channels I answer in" "/channels setup channels" :current (draft :channels))
    [(choice (string "All " (length text) " channels") "/channels setup all")]
    (picker :user "Who else may use me" "/channels setup users" :current (draft :users))
    (picker :role "Roles that may use me" "/channels setup roles" :current (draft :roles))
    [(choice "Save" "/channels setup save" :style :primary) (choice "Cancel" "/channels setup cancel")]]])

(defn setup-closed
  "The card closed as TITLE over TEXT, its pickers gone: [WORDS CONTROLS]."
  [title text]
  [(string "**" title "**\n" text) :clear])

(defn who-may-use
  "Who USERS and ROLES let use the bot, in words."
  [users roles]
  (if (and (empty? users) (empty? roles))
    "its owner"
    (string/join (filter truthy? [(unless (empty? users) (string (length users) (if (= 1 (length users)) " person" " people")))
                                  (unless (empty? roles) (string (length roles) " role" (if (= 1 (length roles)) "" "s")))])
                 " and ")))

(defn take-section-live
  "Rebuild HOST's admission from channels.discord as the config says it
  now: what start-channel would make of it, with the bot's own id and
  owners as they are."
  [host]
  (put host :policy (discord-section-policy (discord-section) (host :owners)
                                            (get-in host [:policy :mention-target]))))

(defn setup-save
  "Write the members KEY's draft changed into channels.discord and take the
  section into HOST's admission live. What the card says."
  [host key]
  (def draft (setup-draft key))
  (def touched (if draft (draft :touched) @[]))
  (def section (discord-section))
  (def text-ids (if draft (map first (draft :text)) @[]))
  # This server's text channels are the card's; every other id -- another
  # server's, a forum, a thread -- stays.
  (def channels (if (index-of :channels touched)
                  [;(without (section-ids section "allowed_channels") text-ids) ;(draft :channels)]
                  (section-ids section "allowed_channels")))
  (def users (if (index-of :users touched) (draft :users) (section-ids section "allowed_users")))
  (def roles (if (index-of :roles touched)
               [;(without (section-ids section "allowed_roles") (draft :role-ids)) ;(draft :roles)]
               (section-ids section "allowed_roles")))
  (cond
    (nil? draft) (setup-closed "This card has expired" "This card has expired: open /channels again to pick.")
    (empty? touched) (do (put setup-drafts key nil) (setup-closed "Nothing changed" "You picked nothing new."))
    # The lane refuses to start on none (require-non-empty-allowlist).
    (and (empty? channels) (empty? users) (empty? roles))
    (setup-view key :notice "Pick at least one channel, person or role: with none, I would answer nobody.")
    (let [refusal (try
                    (do
                      (each [member name value] [[:channels "allowed_channels" channels] [:users "allowed_users" users]
                                                 [:roles "allowed_roles" roles]]
                        (when (index-of member touched)
                          (config/set-in! ["channels" "discord" name] (array ;value))))
                      (take-section-live host)
                      nil)
                    ([e] (refusal-text e)))]
      (if refusal
        (setup-view key :notice (string "Not saved: " refusal))
        (do (put setup-drafts key nil)
          (setup-closed "Saved"
                        (string "I answer in " (length channels) " channel" (if (= 1 (length channels)) "" "s")
                                (if (draft :all) " (all of this server's)" "")
                                ", and " (who-may-use users roles) " may use me. /channels changes it again.")))))))

(defn discord-setup-card
  "/channels setup WORDS from the person SOURCE names, in the room at
  TARGET: the card, or a pick, All channels, Save or Cancel on it. Its
  words, or [WORDS CONTROLS]."
  [host target words source]
  (def user (source "user_id"))
  (def guild (source "workspace_id"))
  (def key [user guild])
  (def verb (string/ascii-lower (or (first words) "")))
  (defn digits? [word] (and (not (empty? word)) (all |(<= 48 $ 57) word)))
  (def ids (filter digits? (drop 1 words)))
  (cond
    (not (and (string? guild) (not (empty? guild))))
    "Open /channels in a channel of the server you want to set up and pick Set this channel up: its pickers list that server's channels and roles."
    (= verb "") (if (setup-open host key guild) (setup-view key)
                  "I could not read this server's channels and roles; try again in a moment.")
    (= verb "cancel") (do (put setup-drafts key nil)
                        (setup-closed "Nothing changed" "Cancelled: what I answer stays as it was."))
    (= verb "save") (setup-save host key)
    (nil? (setup-draft key)) (setup-closed "This card has expired" "This card has expired: open /channels again to pick.")
    (= verb "all") (do (setup-pick key :channels (map first ((setup-draft key) :text)) :all true) (setup-view key))
    (index-of verb ["channels" "users" "roles"]) (do (setup-pick key (keyword verb) ids) (setup-view key))
    "setup: pick on the card, or open /channels for a new one"))

# The kit's /channels setup draws this card on Discord.
(put setup-cards "discord" @{:card discord-setup-card :owner? application-owner?})
