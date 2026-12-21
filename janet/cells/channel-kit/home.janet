# channel-kit/home.janet -- what a room sets for itself and where the bot
# reports: the rooms' settings (their agent, model, effort and voice
# messages), the home channel (/sethome) and the room's /voice.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (operator.lisp: room-settings,
# set-room-setting, lane-voice-replies, room-voice-replies,
# set-voice-replies, home-target, set-home, say-home, say-note-home,
# tell-operator, room-host, home-words, sethome-command) and the room half
# of rooms/nodecode-channel-discord's /voice (voicelap.lisp: voice-command's
# replies verbs, +voice-reply-labels+). A room's settings, the paired
# people and the home channel are kept in the host's own state session
# (handoff-session), so a restart keeps them.
#
# /voice here answers what a room hears back -- `/voice on | tts | off`,
# `/voice replies` -- everywhere a platform carries voice messages. The
# Discord voice channel's own verbs (join, leave, hear, notes, ...) are the
# Discord voice lane's: it adds them to voice-verbs, and /voice runs them.

(def room-agents-key "The state key the agents /agent handed rooms to are kept under." "room-agents")
(def room-models-key "The state key the models /models set in rooms are kept under." "room-models")
(def room-efforts-key "The state key the reasoning effort /think sets in rooms are kept under." "room-efforts")
(def room-voices-key "The state key the voice replies /voice set in rooms are kept under." "room-voices")
(def home-key "The state key a host's home channel is kept under." "home")

(defn- state-json
  "The JSON HOST's state session keeps under KEY, decoded, or nil."
  [host key]
  (def raw (try (store/state-get (organism/store) (handoff-session host) key) ([_] nil)))
  (cond (string? raw) (try (json/decode raw) ([_] nil))
        raw))

(defn room-settings
  "HOST's rooms' settings kept under the state KEY: room session id -> value."
  [host key]
  (def v (state-json host key))
  (if (dictionary? v) v @{}))

(defn set-room-setting
  "Keep VALUE as ROOM's setting under KEY; VALUE nil clears ROOM's."
  [host key room value]
  (def t (table/clone (room-settings host key)))
  (put t room value)
  (store/state-put (organism/store) (handoff-session host) key (json/encode t)))

(defn room-host
  "[HOST TARGET]: the started host whose room SESSION-ID is, and the room's
  target, or nil."
  [session-id]
  (label found
    (each host (values hosts)
      (when-let [target (session-target (get-in host [:platform :session-prefix]) session-id)]
        (return found [host target])))
    nil))

(defn room-parent-session-id
  "The channel room a thread at TARGET hangs in, for HOST, or nil."
  [host target]
  (when (target :thread-id)
    (target-room-id (get-in host [:platform :session-prefix]) @{:channel-id (target :channel-id)})))

(defn room-setting
  "ROOM's setting under KEY, else that of the channel room a thread at
  TARGET hangs in, else nil."
  [host key room target]
  (def settings (room-settings host key))
  (or (and room (settings room))
      (when-let [parent (and target (room-parent-session-id host target))] (settings parent))))

# ------------------------------------------------------------ voice messages

(def voice-reply-labels
  "What /voice calls each of voice-replies."
  {"off" "Words only" "on" "Voice for voice notes" "tts" "Voice for every answer"})

(defn lane-voice-replies
  "Whether a lane of ROOM at TARGET answers in a voice message too, as a
  key of voice-replies: what /voice set in ROOM, else in the channel room a
  thread hangs in, else the section's voice_replies."
  [host room target]
  (or (room-setting host room-voices-key room target) (host :voice-replies) "off"))

(defn room-voice-replies
  "The voice-replies key ROOM -- a room session of a running channel's --
  answers with, or nil for a session no channel holds."
  [room]
  (when-let [[host target] (room-host room)] (lane-voice-replies host room target)))

(defn set-voice-replies
  "Make ROOM -- a room session of a running channel's -- answer in voice
  messages as MODE says. The line that says so."
  [room mode]
  (def meaning (get (from-pairs voice-replies) mode))
  (def [host] (or (room-host room) []))
  (cond (nil? meaning) (errorf "voice replies are %s, not %j" (string/join (map first voice-replies) ", ") mode)
        (nil? host) (errorf "%s is no room of a running channel" room)
        (do (set-room-setting host room-voices-key room mode)
          (string "voice: " meaning "."))))

(def voice-verbs
  "Verb -> (fn [args room] [text dialog]): what /voice does beyond a room's
  voice messages -- a voice channel's seat, whom it hears -- added by the
  platform whose voice lane offers them."
  @{})

(def voice-status
  "(fn [room] -> a line, or nil): where a voice lane sits, said by bare
  /voice ahead of the room's voice messages; the voice lane sets it."
  @{})

(defn voice-replies-dialog
  "The dialog `/voice replies` answers in ROOM: a row per mode, the room's
  marked."
  [room]
  (def mode (or (room-voice-replies room) "off"))
  (cells/list-dialog
    :title "Voice messages here"
    :summary "How this room's answers come back."
    :rows (seq [[key meaning] :in voice-replies]
            (cells/run-row (voice-reply-labels key) (string "/voice " key)
                           :detail meaning :mark (if (= key mode) "●" "")))))

(defn refuse-outside-room
  "Refuse COMMAND, typed outside a chat room, where WHAT is set: the shell
  keeps the line it typed, bare or with words."
  [what command]
  (error (string what " in a chat room (Telegram, Slack, Discord): type " command
                 " there; /gateway sets a channel up")))

(defn voice-command
  "/voice in ROOM: bare, how its answers come back, and the dialog that
  changes it; on, tts or off sets it; replies is the dialog. A voice lane's
  verbs (voice-verbs) run as it says."
  [args room]
  (def words (filter |(not (empty? $)) (string/split " " (string/trim (or args "")))))
  # Begun (`of', `rep') as every command's choice is read.
  (def verb (or (first (verbs/resolve-choice (first words) [;(map first voice-replies) "replies" ;(keys voice-verbs)]))
                (string/ascii-lower (or (first words) ""))))
  (def held (room-host room))
  (cond
    # Outside a room any word but a voice lane's verb is refused as the
    # room's, a slip too: its choices would all be refused here.
    (and (nil? held) (not (voice-verbs verb)))
    (refuse-outside-room "voice messages are set" "/voice")
    (= verb "")
    (let [lead (when-let [f (voice-status :line)] (f room))]
      [(string (if lead (string lead "\n") "")
               "voice: voice messages here — " (string/ascii-lower (voice-reply-labels (room-voice-replies room))))
       (voice-replies-dialog room)])
    (index-of verb (map first voice-replies))
    [(set-voice-replies room verb) (voice-replies-dialog room)]
    (= verb "replies")
    [(string "voice: voice messages here — " (string/ascii-lower (voice-reply-labels (room-voice-replies room))))
     (voice-replies-dialog room)]
    (voice-verbs verb) ((voice-verbs verb) (string/join (slice words 1) " ") room)
    # Refused, not answered: a room says `/voice: …' and a shell keeps the line.
    (error (verbs/no-choice-text "voice" (first words) [;(map first voice-replies) "replies" ;(sort (keys voice-verbs))]))))

# ------------------------------------------------------------ the home channel

(defn home-target
  "HOST's home channel as a target, or nil when none is set."
  [host]
  (def v (state-json host home-key))
  (when (and (dictionary? v) (v "channel_id"))
    @{:channel-id (v "channel_id") :thread-id (v "thread_id")}))

(defn set-home
  "Make TARGET HOST's home channel; nil clears it."
  [host target]
  (store/state-put (organism/store) (handoff-session host) home-key
                   (when target (json/encode @{"channel_id" (target :channel-id) "thread_id" (target :thread-id)}))))

(defn say-home
  "TEXT posted in HOST's home channel when one is set, on its worker."
  [host text]
  (when-let [home (home-target host)]
    ((host :enqueue) nil (fn [] ((host :post) home text :what "home channel notice")))))

(def home-notes "Host id -> the organism's note its home channel last heard." @{})

(defn say-note-home
  "TEXT, a note the organism said once in the model's words (a boot that
  is back, a release it runs for the first time: restart.janet's
  say-note), in HOST's home channel once."
  [host text]
  (unless (= text (home-notes (host :id)))
    (put home-notes (host :id) text)
    (say-home host text)))

(defn tell-host-operator
  "TEXT to the operator: a notice on every attached shell, and a post in
  HOST's home channel when one is set."
  [host text &named level]
  (tell-operator text :level level)
  (say-home host text))

(defn home-words
  "HOME, a home target, as the words that name it."
  [home]
  (string "channel " (home :channel-id) (if (home :thread-id) (string " thread " (home :thread-id)) "")))

(defn sethome-command
  "/sethome in the room SESSION-ID: bare, where the home channel is, with
  the rows that make this room it or leave none; `here' makes it the home
  channel, `off' clears it. From a shell, where each home is."
  [args session-id]
  (def words (string/trim (or args "")))
  # Begun (`he') as every command's choice is read.
  (def verb (or (first (verbs/resolve-choice words ["here" "off"])) (string/ascii-lower words)))
  (def held (room-host session-id))
  (cond
    # Outside a room any word is refused as the room's, a slip too: its
    # choices would all be refused here.
    (and (nil? held) (not (empty? verb)))
    (refuse-outside-room "the home channel is set" "/sethome")
    # Refused, not answered: a room says `/sethome: …' and a shell keeps the line.
    (not (index-of verb ["" "here" "off"]))
    (error (verbs/no-choice-text "sethome" words ["here" "off"]))
    (nil? held)
    (let [lines (seq [id :in (sort (keys hosts)) :let [host (hosts id) home (home-target host)]]
                  (string id ": " (if home (string "home is " (home-words home))
                                    "no home channel; /sethome in the one you want sets it")))]
      (if (empty? lines) "no channel adapter is running: /gateway setup sets one up" (string/join lines "\n")))
    (let [[host target] held]
      (cond
        (empty? words)
        (let [home (home-target host)
              here (and home (= (home :channel-id) (target :channel-id)) (= (home :thread-id) (target :thread-id)))]
          [(cond here "this is the home channel"
                 home (string "the home channel is " (home-words home))
                 "no home channel: the bot reports to the operator's shells alone")
           (cells/list-dialog
             :title "Home channel"
             :summary "Where restart notices, new releases, pairing requests and refused commands are said"
             :rows [(cells/run-row "Make this channel home" "/sethome here"
                                   :detail "they come here from now on" :mark (if here "●" ""))
                    (cells/run-row "No home channel" "/sethome off"
                                   :detail "the operator's shells alone hear them" :mark (if home "" "●"))])])
        (= "off" verb)
        (do (set-home host nil)
          "no home channel now: the bot reports to the operator's shells alone")
        (do (set-home host target)
          "this is the home channel now: restart notices, new releases, pairing requests and refused commands come here")))))

(defn watch-home-notes
  "Have HOST's home channel hear the organism's note -- a boot that is
  back, in the model's words -- as it is said (an organism.note frame) and,
  at its start, the one still fresh. The unwatch thunk."
  [host]
  (when-let [words (organism/note)] (say-note-home host words))
  (organism/on-live
    (fn [frame & _]
      (when (and (dictionary? frame) (= "organism.note" (frame "type")) (string? (frame "text")))
        (say-note-home host (frame "text"))))))

(set home-teller say-home)
