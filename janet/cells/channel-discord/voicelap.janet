# channel-discord/voicelap.janet -- the live voice connection: sockets, keys,
# workers.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (voicelap.lisp). voice.janet is
# the protocol with nothing moving in it and dave.janet the encryption; this
# file is the part that runs. One voice lane holds a voice channel the
# operator asked the bot to sit in, and owns four fibers and nothing else:
#
#   lap       the supervised voice websocket: identify, heartbeat, the DAVE
#             handshake, speaking state. Never waits on audio.
#   listen    the UDP socket, read packet by packet: transport-open,
#             DAVE-open, hand the frame to that speaker's utterance.
#   work      one utterance at a time: transcribe it, then submit it as an
#             ordinary ask through the kit -- or an answer synthesized and
#             queued to be spoken. Seconds per item, which is exactly why it
#             is not the listener.
#   speak     the playback queue: paced Opus out, interruptible.
#
# The rules, kept here so they are checkable:
#   - The bot sits in voice only where it is asked to: beside whoever types
#     /voice join, or where voice_autojoin and voice_follow seat it.
#     Nothing else joins, and nothing is heard outside a seat.
#   - Only an allowlisted human's speech opens a turn. Our own audio, a
#     bot's, a stranger's, silence and a malformed packet open nothing.
#   - An utterance is ONE ask through handle-candidate, the same door a
#     typed line uses, in the room the text channel already owns. The text
#     channel keeps the transcript, the status card and the answer; the
#     voice channel is a second way in and a second way out, never a second
#     conversation.
#   - An utterance that keeps going stops whatever is being said.
#
# Where this differs from upstream: libdave is not loaded, it is
# dave.janet; a commit or welcome that does not apply is reported to the
# gateway (op 31) and the session starts over with a new key package, as
# Discord's protocol asks, where upstream only warned; every speaker's
# decryptor moves to the new epoch's ratchet at each transition, the old
# one kept ten seconds, where upstream armed a speaker once. There is one
# /voice, the kit's: its on, tts, off and replies are a room's voice
# messages, and the voice channel's verbs here join it through voice-verbs.

(use-organ "util")
(use-organ "json")
(use-organ "config")
(use-organ "store")
(use-organ "organism")
(use-organ "tasks")
(use-organ "websocket")

(def voice-frames-per-second 50)
(def voice-udp-timeout-seconds
  "How long the listener waits on a quiet socket before looking at the
  clock: an utterance ends in silence, and silence sends no packets."
  1)

(var voice-gateway-scheme
  "How the voice gateway is dialled: wss, always, but for the loopback
  gateway the tests stand up."
  "wss")

(var voice-lane "The voice channel this process is sitting in, or nil." nil)

(var voice-section
  "The channels.discord section voice started from, read live by the rules
  that seat the bot; nil while voice is not started."
  nil)

(def voice-states
  "Who sits in which voice channel of every server the bot is in: user id ->
  [CHANNEL-ID BOT], from GUILD_CREATE and every VOICE_STATE_UPDATE after it."
  @{})

(def voice-channel-guilds
  "Voice channel id -> the server it is in: what a join tells Discord
  beside the channel."
  @{})

(def voice-channel-names
  "Channel id -> [NAME TYPE GUILD] for the text, voice and stage channels of
  every server the bot is in, from GUILD_CREATE."
  @{})

(def voice-member-names
  "User id -> the name its server shows for that person, from GUILD_CREATE's
  members."
  @{})

(var voice-expecting-leave
  "Whether the bot asked Discord to take it out of voice, so the
  VOICE_STATE_UPDATE that says it is out ends no lane."
  false)

(def- voice-seat-lock (let [c (ev/chan 1)] (ev/give c true) c))

(defn- with-seat
  "F called holding the seat: one join, move or leave at a time."
  [f]
  (ev/take voice-seat-lock)
  (defer (ev/give voice-seat-lock true) (f)))

(defn- now-ms [] (util/now-ms))

(defn- plural [n word] (string n " " word (if (= 1 n) "" "s")))

# ------------------------------------------------------------ configuration

(defn voice-room-channel
  "The channel a voice lane sitting in CHANNEL talks through: the one the
  section names, else CHANNEL's own chat -- every voice channel carries one,
  where the people in the call already read and type."
  [section channel]
  (or (config-string section "voice_text_channel_id") channel))

(defn voice-speakers
  "Whose speech may open a turn: named, else the users allowed to drive the
  bot, else its owner, else ASKER, who typed /voice join. Nobody refuses:
  empty is not everyone here."
  [section &opt asker]
  (def named (config-string-list section "voice_speakers"))
  (def allowed (config-string-list section "allowed_users"))
  (def owner (config-string-list section "owner"))
  (cond (not (empty? named)) named
        (not (empty? allowed)) allowed
        (not (empty? owner)) owner
        asker @[asker]
        nil))

# ------------------------------------------------------------ the lane's own logging

(defn voice-note
  "TEXT as the Discord lane's voice line on the status surface."
  [& parts]
  (set-channel-status "discord" :voice (string ;parts)))

(defn- discord-host [] (and discord-adapter (discord-adapter :host)))

(defn voice-say-in-room
  "One line in the text channel LANE talks through: every visible thing
  voice does -- joined, left, a failure -- is said there."
  [lane text]
  (when-let [host (discord-host)]
    (when lane (try (host-post host @{:channel-id (lane :room-channel-id)} text :what "voice line") ([_] nil)))))

(defn discord-gateway-send
  "PAYLOAD sent on the main gateway's socket by its lap, the one writer it
  has."
  [adapter payload]
  (when-let [out (and adapter (adapter :outbound))]
    (ev/give out payload)))

# ------------------------------------------------------------ the lane

(defn- make-voice-lane [&named guild-id self-user-id channel-id room-channel-id speakers]
  @{:guild-id guild-id :self-user-id self-user-id :channel-id channel-id :room-channel-id room-channel-id
    :speakers speakers :session-id nil :token nil :endpoint nil :heartbeat-interval nil :ws nil :udp nil
    :ssrc nil :secret-key nil :dave-version nil :dave nil :encryptor nil :decryptors @{} :speaker-ids @{}
    :utterances @{} :binary-sequence nil :mls-joined false :play-queue nil :play-generation 0
    :work-queue nil :stop-lap nil :spoken-turns @{} :last-error nil :heard 0 :spoken 0
    :active-ms (now-ms) :leaving false :notes @[] :notes-by nil :notes-from-ms 0 :members @[]})

(defn- lane-stopped? [lane] (nil? (lane :stop-lap)))

# ------------------------------------------------------------ DAVE, driven

(defn- voice-send [lane payload]
  (when-let [ws (lane :ws)] (websocket/send ws (json/encode payload))))

(defn- voice-send-binary [lane opcode body]
  (when-let [ws (lane :ws)] (websocket/send ws (voice-binary-frame opcode body) :binary)))

(defn voice-start-dave
  "A fresh DAVE session for LANE at VERSION: a session description or a
  fresh epoch starts the group over, and anything armed against the old one
  is gone with it."
  [lane version]
  (def session (or (lane :dave) (make-dave-session)))
  (dave-init session version (lane :channel-id) (lane :self-user-id))
  (each user (or (lane :members) []) (dave-recognize session user))
  (put lane :mls-joined false)
  (put lane :decryptors @{})
  (put lane :dave session)
  (put lane :encryptor (make-dave-encryptor)))

(defn- voice-send-key-package [lane]
  (voice-send-binary lane voice-op-dave-key-package (dave-key-package (lane :dave)))
  (voice-send lane (voice-transition-ready-payload 0)))

(defn voice-arm-self
  "Take this member's ratchet out of the group and arm the encryptor with
  it. Until this happens nothing we send can be heard."
  [lane]
  (when-let [ratchet (and (lane :dave) (dave-key-ratchet (lane :dave) (lane :self-user-id)))]
    (dave-encryptor-set-ratchet (lane :encryptor) ratchet)
    (dave-encryptor-passthrough (lane :encryptor) false)
    (put lane :mls-joined true)))

(defn voice-arm-speaker
  "SSRC's decryptor on its member's ratchet in the current epoch: made the
  first time, moved on at a transition (the old ratchet kept ten seconds)."
  [lane ssrc]
  (def user ((lane :speaker-ids) ssrc))
  (when (and user (lane :dave) (lane :mls-joined))
    (when-let [ratchet (dave-key-ratchet (lane :dave) user)]
      (var decryptor ((lane :decryptors) ssrc))
      (unless decryptor
        (set decryptor (make-dave-decryptor))
        (put (lane :decryptors) ssrc decryptor))
      (dave-decryptor-transition decryptor ratchet))))

(defn voice-arm-all
  "This member's ratchet, then every speaker's decryptor on theirs."
  [lane]
  (voice-arm-self lane)
  (each ssrc (keys (lane :speaker-ids)) (voice-arm-speaker lane ssrc)))

(defn- voice-recover-group
  "A commit or welcome of TRANSITION that did not apply: tell the gateway,
  start the session over and offer a new key package."
  [lane transition why]
  (put lane :last-error (string "DAVE: " why))
  (tasks/log "discord voice (dave): transition " transition " refused: " why)
  (voice-send lane (voice-invalid-commit-welcome-payload transition))
  (voice-start-dave lane (or (lane :dave-version) dave-protocol-version))
  (when (get-in lane [:dave :external-sender])
    (voice-send-binary lane voice-op-dave-key-package (dave-key-package (lane :dave)))))

(defn voice-handle-binary
  "One binary frame off the voice gateway: the DAVE handshake."
  [lane payload]
  (when-let [[sequence opcode body] (voice-binary-parts payload)]
    (put lane :binary-sequence sequence)
    (def session (lane :dave))
    (cond
      (nil? session) nil
      (= opcode voice-op-dave-external-sender)
      (do (dave-set-external-sender session body)
        (voice-send-key-package lane))
      (= opcode voice-op-dave-proposals)
      (when-let [out (try (dave-process-proposals session body)
                       ([e] (put lane :last-error (string e)) (tasks/log "discord voice (dave): " e) nil))]
        (voice-send-binary lane voice-op-dave-commit-welcome out))
      (index-of opcode [voice-op-dave-announce-commit voice-op-dave-welcome])
      (let [[transition rest] (transition-and-rest body)
            result (try (if (= opcode voice-op-dave-welcome)
                          (dave-process-welcome session rest)
                          (dave-process-commit session rest))
                     ([e] [:failed (string e)]))]
        (if (and (indexed? result) (= :failed (result 0)))
          (voice-recover-group lane transition (result 1))
          (do (voice-arm-all lane)
            (voice-send lane (voice-transition-ready-payload transition))))))))

# ------------------------------------------------------------ the UDP socket

(defn voice-open-udp
  "Open the media socket and tell the gateway where we are: IP discovery is
  the only way to learn the address Discord will actually see."
  [lane host port]
  (when-let [old (lane :udp)] (try (net/close old) ([_] nil)))
  (def socket (net/connect host port :datagram))
  (put lane :udp socket)
  (net/write socket (ip-discovery-packet (lane :ssrc)))
  (def answer (try (net/read socket 128 @"" 5) ([_] nil)))
  (def found (and answer (ip-discovery-answer (string answer))))
  (unless found (error "the voice server did not answer IP discovery"))
  (voice-send lane (voice-select-protocol-payload (found 0) (found 1))))

# ------------------------------------------------------------ the voice websocket's text

(defn voice-handle-text
  "One JSON payload off the voice gateway."
  [lane payload]
  (def op (json-integer payload "op"))
  (def data (let [d (get payload "d")] (if (dictionary? d) d @{})))
  (cond
    (= op voice-op-hello)
    (put lane :heartbeat-interval (/ (or (json-integer data "heartbeat_interval") (get data "heartbeat_interval") 13750) 1000))
    (= op voice-op-ready)
    (do (put lane :ssrc (json-integer data "ssrc"))
      (voice-open-udp lane (json-string data "ip") (json-integer data "port")))
    (= op voice-op-session-description)
    (do (put lane :secret-key (string/from-bytes ;(json-array data "secret_key")))
      (put lane :dave-version (json-integer data "dave_protocol_version"))
      (if (and (lane :dave-version) (pos? (lane :dave-version)))
        (voice-start-dave lane (lane :dave-version))
        (put lane :dave nil))
      (voice-send lane (voice-speaking-payload (lane :ssrc) true)))
    (= op voice-op-speaking)
    (let [user (json-string data "user_id") ssrc (json-integer data "ssrc")]
      (when (and user ssrc (not= user (lane :self-user-id)))
        (put (lane :speaker-ids) ssrc user)
        (voice-arm-speaker lane ssrc)))
    (= op voice-op-clients-connect)
    (each user (json-array data "user_ids")
      (when (string? user)
        (unless (index-of user (lane :members)) (array/push (lane :members) user))
        (when (lane :dave) (dave-recognize (lane :dave) user))))
    (= op voice-op-client-disconnect)
    (when-let [user (json-string data "user_id")]
      (put lane :members (filter |(not= $ user) (lane :members)))
      (when (lane :dave) (dave-forget (lane :dave) user)))
    (= op voice-op-dave-prepare-transition)
    (let [transition (json-integer data "transition_id")]
      (voice-send lane (voice-transition-ready-payload transition))
      # Transition 0 is the reset to a sole member's pending group: it runs now.
      (when (= 0 transition) (voice-arm-all lane)))
    (= op voice-op-dave-execute-transition)
    (voice-arm-all lane)
    (= op voice-op-dave-prepare-epoch)
    (when (= 1 (json-integer data "epoch"))
      (voice-start-dave lane (or (json-integer data "protocol_version") dave-protocol-version))
      (voice-send-key-package lane))))

# ------------------------------------------------------------ hearing

(defn voice-speaker-allowed?
  "Whether USER-ID's speech is heard in LANE: notes are of everyone in the
  channel, a meeting being everyone's."
  [lane user-id]
  (def speakers (or (lane :speakers) []))
  (truthy? (and user-id (or (lane :notes-by) (index-of "*" speakers) (index-of user-id speakers)))))

(defn voice-stop-playback
  "Silence whatever is being said, now: the speaker fiber re-reads the
  generation between frames and drops what it was doing once it moves."
  [lane]
  (put lane :play-generation (inc (lane :play-generation)))
  (put lane :play-queue nil))

(defn voice-note-frame
  "One decrypted Opus frame from SSRC. Frames from anyone this lane does not
  listen to are dropped here, before any state is made for them."
  [lane ssrc frame]
  (def user ((lane :speaker-ids) ssrc))
  (when (voice-speaker-allowed? lane user)
    (unless ((lane :utterances) ssrc) (put (lane :utterances) ssrc (make-utterance user (now-ms))))
    (def u ((lane :utterances) ssrc))
    # Someone kept talking: stop talking over them. A breath or a door is a
    # frame or two, so only a run of speech cuts an answer.
    (when (and (not (opus-silence? frame)) (>= (utterance-milliseconds u) barge-in-ms))
      (voice-stop-playback lane))
    (utterance-note-frame u frame (now-ms))))

(defn voice-keep-armed
  "Take this member's ratchet again when the group has one and we do not:
  until the encryptor is armed again nothing this bot says can be heard."
  [lane]
  (when (and (lane :dave) (not (lane :mls-joined)) (dave-joined? (lane :dave)))
    (voice-arm-all lane)))

# ------------------------------------------------------------ hearing loss

(def voice-deaf-window-packets
  "Packets from speakers this lane holds a key for that make one window of
  audio: most of a second at fifty frames a second."
  40)

(def voice-deaf-windows
  "Windows of audio in a row that arrive and do not open before the lane
  gets up and sits down again -- fifteen seconds of a mouth moving and
  nothing said."
  15)

(var voice-deaf-count "Windows of audio that arrived and did not open, in a row." 0)
(var voice-deaf-retry-ms "When this lane last got up to recover its hearing." 0)

(defn voice-hearing-windows
  "WINDOWS, after one window holding PACKETS from speakers this lane holds a
  key for, of which OPENED opened. Audio that arrives and never opens is the
  one symptom of a DAVE group gone stale."
  [packets opened windows]
  (if (and (>= packets voice-deaf-window-packets) (zero? opened)) (inc windows) 0))

(var voice-act "Carry out a seat change (defined below)." nil)

(defn voice-recover-hearing
  "On the listener's tick: a lane that has sat through voice-deaf-windows of
  its speakers' audio without opening one frame has lost the group. Get up
  and sit down again, once a minute at most, and say so."
  [lane]
  (def section voice-section)
  (def now (now-ms))
  (when (and section (not (lane :leaving)) (>= voice-deaf-count voice-deaf-windows)
             (>= (- now voice-deaf-retry-ms) 60000))
    (set voice-deaf-retry-ms now)
    (set voice-deaf-count 0)
    (voice-say-in-room lane (string "voice: nothing from <#" (lane :channel-id) "> has opened in " voice-deaf-windows
                                    " seconds — the encryption group went stale; sitting down again."))
    (go-quiet "channel-discord-voice-hearing"
              (fn [] (with-seat (fn [] (when (= lane voice-lane)
                                         (try (voice-act section :move (lane :channel-id) "recovering my hearing")
                                           ([e] (voice-note e))))))))))

(defn voice-close-finished-utterances
  "Every speaker who has fallen quiet long enough hands their utterance to
  the work queue. Runs on the listener, which is why it only enqueues."
  [lane]
  (def now (now-ms))
  (eachp [ssrc u] (table/clone (lane :utterances))
    (when (or (utterance-complete? u now) (utterance-stale? u now))
      (put (lane :utterances) ssrc nil)
      # A cough is not an ask.
      (when (utterance-worth-hearing? u)
        (put lane :heard (inc (lane :heard)))
        (put lane :active-ms now)
        (ev/give (lane :work-queue) u)))))

(var voice-leave-if-idle "Get up from an idle seat (defined below)." nil)

(defn voice-listen-lap
  "The UDP socket, read until the lane stops. Everything here is cheap: a
  transport open, a DAVE open, a push. The window counters are the one
  thing not about this packet."
  [lane]
  (var window-start (now-ms))
  (var window-packets 0)
  (var window-opened 0)
  (def buf @"")
  (while (not (lane-stopped? lane))
    (buffer/clear buf)
    (def packet (try (net/read (lane :udp) 2048 buf voice-udp-timeout-seconds)
                  ([e] (unless (or (lane-stopped? lane) (string/find "timeout" (string e)))
                         (put lane :last-error (string e))
                         (ev/sleep 0.05))
                    nil)))
    (when (and packet (pos? (length packet)) (lane :secret-key))
      (def packet (string packet))
      (when-let [frame (voice-packet-frame (lane :secret-key) packet)]
        (def ssrc (rtp-ssrc packet))
        (unless ((lane :decryptors) ssrc) (voice-arm-speaker lane ssrc))
        (def decryptor ((lane :decryptors) ssrc))
        # A call Discord runs without DAVE carries its Opus bare.
        (def opus (cond (nil? (lane :dave)) frame
                        decryptor (if (opus-silence? frame) frame (dave-decrypt decryptor frame))))
        # A stranger's audio is meant not to open: only a speaker this lane
        # holds a key for fills a window.
        (when decryptor
          (++ window-packets)
          (when opus (++ window-opened)))
        (when opus (voice-note-frame lane ssrc opus))))
    (def now (now-ms))
    (when (>= (- now window-start) 1000)
      (set voice-deaf-count (voice-hearing-windows window-packets window-opened voice-deaf-count))
      (set window-start now)
      (set window-packets 0)
      (set window-opened 0))
    (voice-recover-hearing lane)
    (voice-keep-armed lane)
    (voice-close-finished-utterances lane)
    (voice-leave-if-idle lane)))

# ------------------------------------------------------------ an utterance becomes an ask

(defn voice-candidate
  "The utterance U as the same shape a typed line normalizes into, MESSAGE-ID
  the transcript's. It is addressed by construction: someone spoke into a
  voice channel this bot was asked to sit in."
  [lane u text message-id]
  @{"text" text
    "source" @{"platform" "discord" "chat_kind" "channel" "channel_id" (lane :room-channel-id)
               "message_id" message-id "user_id" (u :user-id) "workspace_id" (lane :guild-id)
               "addressed" true "voice_origin" "discord_voice" "voice_channel_id" (lane :channel-id)
               "voice_seconds" (/ (utterance-milliseconds u) 1000)}})

(defn voice-submit-utterance
  "Transcribe U and hand it to the kit as one ordinary ask. The transcript
  is POSTED in the text room first, and that message is the ask: the room
  holds a readable record of what was said, the answer replies to it, and
  the lane is keyed by its id."
  [lane u]
  (def recording (utterance-recording u))
  (def host (discord-host))
  (def [said] (transcribe-audio recording "ogg" :seconds (/ (utterance-milliseconds u) 1000)))
  (def text (string/trim (or said "")))
  (cond
    (empty? text) nil
    # Taking notes: written down, never answered.
    (lane :notes-by) (array/push (lane :notes) [(now-ms) (u :user-id) text])
    host
    (let [[delivered ids] (host-post host @{:channel-id (lane :room-channel-id)} (string "🎙 <@" (u :user-id) ">: " text)
                                     :what "voice transcript")
          message-id (first ids)]
      (if (and delivered message-id)
        (handle-candidate host (voice-candidate lane u text message-id))
        # The room could not take the transcript; saying it aloud anyway would
        # open a turn with no record, so it does not.
        (put lane :last-error "the text room refused the transcript; no turn was opened")))))

# ------------------------------------------------------------ saying the answer out loud

(defn voice-wav-to-opus
  "WAV octets as 20 ms Opus frames at 48 kHz stereo -- what Discord speaks."
  [wav]
  (call-with-scratch-directory
    (fn [dir] (opus-audio-frames (slurp (wav-to-ogg-opus wav (util/path-join dir "answer.ogg")))))))

(defn voice-play
  "Queue FRAMES to be spoken, replacing anything queued. The generation they
  belong to."
  [lane frames]
  (put lane :play-queue frames)
  (lane :play-generation))

(def voice-tail-silence-frames
  "Frames of silence sent after speech stops: without them the receiver's
  decoder interpolates from the last real frame into a smear."
  5)

(defn voice-can-speak?
  "Whether LANE's audio can be heard: a call without DAVE always, one with
  it once this member holds its ratchet."
  [lane]
  (truthy? (and (lane :secret-key) (or (nil? (lane :dave)) (lane :mls-joined)))))

(defn voice-send-packet
  "One media frame on the wire: DAVE-encrypted, then transport-sealed under
  the RTP header that is its own AAD. True when it went."
  [lane frame sequence timestamp counter]
  (def sealed (if (lane :dave) (and (lane :mls-joined) (dave-encrypt (lane :encryptor) frame)) frame))
  (when (and sealed (lane :secret-key) (lane :udp))
    (try (do (net/write (lane :udp) (voice-packet (lane :secret-key) counter sequence timestamp (lane :ssrc) sealed)) true)
      ([_] false))))

(defn voice-speak-lap
  "The paced sender: one 20 ms frame every 20 ms. The RTP timestamp is a
  CLOCK, realigned from the wall clock at the head of every burst; speaking
  is announced before each burst and taken back after it, with the tail of
  silence Discord asks for. Between frames the generation is re-read, which
  is how a new utterance cuts the answer off mid-sentence."
  [lane]
  (var sequence (math/floor (* 65536 (math/random))))
  (var timestamp (math/floor (* 1073741824 (math/random))))
  (var counter 1)
  (var last-ms nil)
  (defn send [frame]
    (def went (voice-send-packet lane frame sequence timestamp counter))
    (set sequence (mod (inc sequence) 65536))
    (set timestamp (mod (+ timestamp opus-frame-samples) 4294967296))
    (set counter (inc counter))
    (set last-ms (now-ms))
    went)
  (while (not (lane-stopped? lane))
    (def frames (lane :play-queue))
    (def generation (lane :play-generation))
    (put lane :play-queue nil)
    (if (or (nil? frames) (empty? frames))
      (ev/sleep 0.02)
      (do
        (when last-ms
          (set timestamp (mod (+ timestamp (* 48 (max 0 (- (now-ms) last-ms)))) 4294967296)))
        (voice-send lane (voice-speaking-payload (lane :ssrc) true))
        (var due (os/clock :monotonic))
        (each frame frames
          (when (or (lane-stopped? lane) (not= generation (lane :play-generation))) (break))
          (+= due (/ 1 voice-frames-per-second))
          (when (send frame) (put lane :spoken (inc (lane :spoken))))
          (def wait (- due (os/clock :monotonic)))
          (when (pos? wait) (ev/sleep wait)))
        (for _ 0 voice-tail-silence-frames
          (send opus-silence-frame)
          (ev/sleep 0.02))
        (voice-send lane (voice-speaking-payload (lane :ssrc) false))))))

(defn voice-speak-answer
  "Say TEXT in the voice channel. Text stays the answer: a failure here
  costs one line in the room and nothing else."
  [lane text]
  (try
    (let [[wav _ cut] (synthesize-speech text)
          frames (voice-wav-to-opus wav)]
      (put lane :active-ms (now-ms))
      (voice-stop-playback lane)
      (voice-play lane frames)
      (when cut (voice-say-in-room lane "voice: said the first part out loud; the rest is above."))
      true)
    ([e] (voice-say-in-room lane (string "voice: could not say that out loud (" e "). The answer above is the answer."))
      false)))

(defn voice-work-lap
  "One piece of slow work at a time: an utterance transcribed and submitted,
  or an answer synthesized and queued to be spoken."
  [lane]
  (while (not (lane-stopped? lane))
    (def item (try (ev/with-deadline 0.5 (ev/take (lane :work-queue))) ([_] nil)))
    (when item
      (try (if (and (indexed? item) (= :speak (item 0)))
             (voice-speak-answer lane (item 1))
             (voice-submit-utterance lane item))
        ([e] (put lane :last-error (string e))
          (voice-say-in-room lane (string "voice: " e)))))))

# ------------------------------------------------------------ the voice websocket lap

(defn voice-ws-lap
  "One supervised lap against the voice gateway. The DAVE handshake, the
  heartbeat and the speaking state live here; audio never does."
  [lane stop?]
  (def [host port] (voice-endpoint-parts (lane :endpoint)))
  (def url (string voice-gateway-scheme "://" host ":" port "/?v=8"))
  (def inbound (ev/chan 512))
  (def ws (try (websocket/connect url)
             ([e] (error (string "the voice gateway socket did not open: " (socket-error-text e))))))
  (put lane :ws ws)
  (def reader
    (go-quiet "channel-discord-voice-reader"
              (fn [] (forever
                       (def m (websocket/receive ws))
                       (when (nil? m) (ev/give inbound [:closed (or (ws :close-code) 1006)]) (break))
                       (ev/give inbound m)))))
  (defer (do (websocket/sever ws) (put lane :ws nil) (try (ev/cancel reader :stopped) ([_] nil)))
    (voice-send lane (voice-identify-payload (lane :guild-id) (lane :self-user-id) (lane :session-id) (lane :token)))
    (var next-beat nil)
    (prompt :lap
      (forever
        (when (stop?) (return :lap :stop))
        (when-let [interval (lane :heartbeat-interval)]
          (def now (now-ms))
          (when (or (nil? next-beat) (>= now next-beat))
            (set next-beat (+ now (math/round (* 1000 interval))))
            (voice-send lane (voice-heartbeat-payload (lane :binary-sequence)))))
        (def item (try (ev/with-deadline 0.25 (ev/take inbound)) ([_] nil)))
        (when item
          (case (item 0)
            # The gateway went away: a lane still wanted comes back on the
            # next lap.
            :closed (return :lap 2)
            :text (when-let [payload (try (json/decode (string (item 1))) ([_] nil))]
                    (when (dictionary? payload)
                      (try (voice-handle-text lane payload)
                        ([e] (put lane :last-error (string e)) (tasks/log "discord voice: " e)))))
            :binary (try (voice-handle-binary lane (string (item 1)))
                      ([e] (put lane :last-error (string e)) (tasks/log "discord voice (dave): " e)))
            nil))))))

# ------------------------------------------------------------ joining and leaving

(defn voice-start-fibers
  "The lane's lap under supervision, its listener once Ready opened the
  socket, its worker and its speaker."
  [lane]
  (set voice-deaf-count 0)
  (set voice-deaf-retry-ms 0)
  (put lane :work-queue (ev/chan 64))
  (put lane :stop-lap (start-supervised "channel-discord-voice" (fn [stop?] (voice-ws-lap lane stop?))
                                        :on-degraded (fn [e] (put lane :last-error (refusal-text e)))))
  (go-quiet "channel-discord-voice-listen"
            (fn []
              (while (and (nil? (lane :udp)) (not (lane-stopped? lane)))
                (ev/sleep 0.05))
              (when (lane :udp) (voice-listen-lap lane))))
  (go-quiet "channel-discord-voice-work" (fn [] (voice-work-lap lane)))
  (go-quiet "channel-discord-voice-speak" (fn [] (voice-speak-lap lane)))
  lane)

(defn voice-attach-server
  "What the main gateway learned about this voice connection: both halves
  present and the lane's fibers start."
  [lane &named session-id token endpoint]
  (when session-id (put lane :session-id session-id))
  (when token (put lane :token token))
  (when endpoint (put lane :endpoint endpoint))
  (when (and (lane :session-id) (lane :token) (lane :endpoint) (lane-stopped? lane))
    (voice-start-fibers lane))
  lane)

(defn gateway-ready?
  "Whether the main gateway has finished identifying: a voice state sent
  before READY is thrown away."
  []
  (truthy? (and discord-adapter (discord-adapter :application-id))))

(defn join-voice
  "Sit in CHANNEL, voice_channel_id by default, in the server it is in,
  talking through ROOM (else voice-room-channel) and hearing SPEAKERS where
  it names nobody. [LANE REFUSAL]: nothing listens yet -- the main gateway
  answers the voice state with a server to dial."
  [section &named channel room speakers]
  (if voice-lane
    [voice-lane (string "already sitting in <#" (voice-lane :channel-id) ">")]
    (let [adapter discord-adapter
          channel (or channel (config-string section "voice_channel_id"))
          guild (and channel (voice-channel-guilds channel))
          room (or room (voice-room-channel section channel))
          speakers (or speakers (voice-speakers section))
          refusal (cond (not (gateway-ready?)) "the Discord gateway is still connecting; try again in a moment"
                        (nil? channel) "sit in a voice channel first, then join from /voice"
                        (nil? guild) (string "<#" channel "> is no voice channel of a server the bot is in")
                        (or (nil? speakers) (empty? speakers)) "nobody is allowed to speak (channels.discord.voice_speakers)"
                        (nil? (adapter :bot-user-id)) "the bot does not know its own user id yet")]
      (if refusal
        [nil refusal]
        (let [lane (make-voice-lane :guild-id guild :self-user-id (adapter :bot-user-id) :channel-id channel
                                    :room-channel-id room :speakers speakers)]
          (set voice-lane lane)
          (discord-gateway-send adapter (voice-state-payload guild channel))
          (voice-note "joining <#" channel ">")
          [lane nil])))))

(var voice-seat-seconds "How long a join waits for Discord to say the bot sits down." 10)

(var leave-voice "Leave the voice channel (defined below)." nil)

(defn voice-await-seat
  "Whether Discord seated LANE within voice-seat-seconds: its own voice
  state carries the session. Discord answers a join it will not grant with
  nothing at all, so a lane it never seated is let go."
  [lane]
  (def deadline (+ (now-ms) (* 1000 voice-seat-seconds)))
  (while (not (or (lane :session-id) (not= lane voice-lane) (> (now-ms) deadline)))
    (ev/sleep 0.05))
  (cond (lane :session-id) true
        (= lane voice-lane)
        (do (leave-voice :send false)
          (discord-gateway-send discord-adapter (voice-state-payload (lane :guild-id) nil))
          false)
        false))

(defn voice-unseated-text
  "Why Discord left LANE standing, and what fixes it."
  [lane]
  (def app (and discord-adapter (discord-adapter :application-id)))
  (string "Discord did not seat me in <#" (lane :channel-id) ">. The bot needs the Connect and Speak permissions there, "
          "and the channel needs room: a server admin can grant them to the bot's role"
          (if app (string ", or invite the bot again with https://discord.com/oauth2/authorize?client_id=" app
                          "&scope=bot+applications.commands&permissions=326420778048")
            "")
          "."))

(defn voice-joining-line
  "What the room is told when the bot sits down in LANE's channel."
  [lane &opt why]
  (string "voice: joining <#" (lane :channel-id) ">" (if why (string " (" why ")") "") " — I will listen to "
          (if (index-of "*" (lane :speakers)) "everyone there"
            (string/join (map |(string "<@" $ ">") (lane :speakers)) ", "))
          " and answer here."))

(var voice-stop-notes "End a lane's notes (defined below)." nil)

(set leave-voice
  (fn leave-voice
    [&named send notes]
    (def send (if (nil? send) true send))
    (def notes (if (nil? notes) true notes))
    (when-let [lane voice-lane]
      (set voice-lane nil)
      (when notes (voice-stop-notes lane))
      (voice-stop-playback lane)
      (def stop (lane :stop-lap))
      (put lane :stop-lap nil)
      (when stop (try (stop) ([_] nil)))
      (when send
        (set voice-expecting-leave true)
        (discord-gateway-send discord-adapter (voice-state-payload (lane :guild-id) nil)))
      (when-let [udp (lane :udp)] (try (net/close udp) ([_] nil)))
      (put lane :dave nil)
      (put lane :encryptor nil)
      (put lane :decryptors @{})
      (set-channel-status "discord" :voice nil)
      true)))

# ------------------------------------------------------------ where the bot sits by its own rules
# After OpenClaw: voice_follow seats the bot beside the people it names
# wherever they sit in the server, voice_autojoin seats it in its own
# channel while somebody is in it, and it gets up when the last person
# leaves. After Hermes: a seat it took on /voice join is given up after
# voice_idle_minutes nobody spoke to it. A move is a fresh lane.

(defn voice-humans-in
  "The people, no bots, sitting in CHANNEL."
  [channel &opt states]
  (seq [[user [where bot]] :pairs (or states voice-states) :when (and (= where channel) (not bot))] user))

(defn voice-place
  "[CHANNEL WHY]: where the bot's rules seat it now -- beside the first
  person voice_follow names who is in voice, else in its own channel while
  voice_autojoin is on and somebody is there -- or nil."
  [section &opt states]
  (def states (or states voice-states))
  (def home (config-string section "voice_channel_id"))
  (or (some (fn [user] (when-let [at (states user)] [(at 0) (string "following <@" user ">")]))
            (config-string-list section "voice_follow"))
      (when (and home (config-boolean section "voice_autojoin" false) (not (empty? (voice-humans-in home states))))
        [home "somebody is in it"])))

(defn voice-reaction
  "[ACTION CHANNEL WHY] once USER, a person, has moved out of WAS -- STATES
  saying where everyone sits now, the bot in HERE (nil: nowhere): :join or
  :move to CHANNEL, :leave, or nil to stay. A nil USER asks with nobody
  having moved, as the boot does."
  [section here user was &opt states]
  (def states (or states voice-states))
  (def [place why] (or (voice-place section states) [nil nil]))
  (cond
    (and user (index-of user (config-string-list section "voice_follow")))
    (cond (= place here) nil
          place [(if here :move :join) place why]
          (and here (= was here)) [:leave nil (string "<@" user "> left")])
    (and here (= was here) (empty? (voice-humans-in here states)))
    (if place [:move place why] [:leave nil "everyone left"])
    (and (nil? here) place) [:join place why]))

(set voice-act
  (fn voice-act
    [section action channel why]
    (def lane voice-lane)
    (case action
      :leave (when lane
               (voice-say-in-room lane (string "voice: leaving <#" (lane :channel-id) "> — " why "."))
               (leave-voice))
      (let [notes (and lane [(lane :notes) (lane :notes-by) (lane :notes-from-ms)])]
        # A move carries the notes being taken to the next seat.
        (when (= action :move) (leave-voice :send false :notes false))
        (def [seated refusal] (join-voice section :channel channel :room (and lane (lane :room-channel-id))
                                          :speakers (and lane (lane :speakers))))
        (cond
          (nil? seated)
          (do (voice-note "not joined: " refusal)
            # A move that found no seat gets up from the old one too.
            (when (= action :move)
              (voice-stop-notes lane)
              (set voice-expecting-leave true)
              (discord-gateway-send discord-adapter (voice-state-payload (lane :guild-id) nil))))
          (not (voice-await-seat seated))
          (voice-say-in-room seated (string "voice: " (voice-unseated-text seated)))
          (do (when (and notes (notes 1))
                (put seated :notes (notes 0)) (put seated :notes-by (notes 1)) (put seated :notes-from-ms (notes 2)))
            (voice-say-in-room seated (voice-joining-line seated why))))))))

(defn voice-apply-rules
  "What the bot's rules make of USER having moved out of WAS, acted on off
  the gateway's lap, one seat change at a time."
  [user was]
  (when-let [section voice-section]
    (go-quiet "channel-discord-voice-seat"
              (fn [] (with-seat
                       (fn [] (try (let [lane voice-lane
                                         reaction (voice-reaction section (and lane (lane :channel-id)) user was)]
                                     (when reaction (voice-act section ;reaction)))
                                ([e] (voice-note e)))))))))

(defn voice-idle?
  "Whether LANE has sat past voice_idle_minutes with nobody speaking to it,
  in a seat it took on /voice join: one its rules hold is theirs to give
  up, and a meeting being written down is not idle."
  [lane section now]
  (def idle (* 60000 (config-integer section "voice_idle_minutes" 5 :min 0)))
  (and (pos? idle)
       (nil? (lane :notes-by))
       (not= (lane :channel-id) (get (voice-place section) 0))
       (>= (- now (lane :active-ms)) idle)))

(set voice-leave-if-idle
  (fn voice-leave-if-idle [lane]
    (def section voice-section)
    (when (and section (not (lane :leaving)) (voice-idle? lane section (now-ms)))
      (put lane :leaving true)
      (go-quiet "channel-discord-voice-idle"
                (fn [] (with-seat
                         (fn [] (when (= lane voice-lane)
                                  (voice-act section :leave nil
                                             (string "nobody has spoken to me for "
                                                     (plural (config-integer section "voice_idle_minutes" 5) "minute")))))))))))

# ------------------------------------------------------------ meeting notes
# After OpenClaw's transcripts: what is said is kept with who said it, and
# when the notes stop the room gets the transcript as a file and the model
# writes the notes from it, as an ask in the name of whoever asked for them.

(def voice-notes-asks
  "The messages notes were asked on, newest first: their answer is read, not
  said out loud."
  @[])

(defn voice-notes-transcript
  "LINES, [MS USER-ID TEXT] oldest first, one line each: minutes and seconds
  from FROM-MS, who, what."
  [lines from-ms]
  (string/join (seq [[ms user text] :in lines
                     :let [total (math/round (/ (- ms from-ms) 1000))]]
                 (string/format "[%02d:%02d] <@%s>: %s" (div total 60) (mod total 60) user text))
               "\n"))

(defn voice-notes-ask
  "What the model is asked when notes stop."
  [channel minutes people transcript]
  (string "Write up the notes of the meeting just held in the voice channel <#" channel ">: "
          "a few lines on what it was about, then what was decided, who is doing "
          "what, and what is still open — only what the transcript says, naming "
          "people as it does. " (plural minutes "minute") ", " people " " (if (= 1 people) "person" "people") "; "
          "the transcript, one line per thing said, from the start:\n\n" transcript))

(defn voice-hand-notes
  "Post LINES, the notes taken in CHANNEL, in ROOM as a transcript file, and
  ask the room in BY's name to write them up: the file's message is the
  ask."
  [room channel guild lines by from-ms]
  (def host (or (discord-host) (error "the Discord lane is not running")))
  (def people (length (distinct (map |($ 1) lines))))
  (def minutes (max 1 (math/round (/ (- (now-ms) from-ms) 60000))))
  (def transcript (voice-notes-transcript lines from-ms))
  (def r (execute-plan (host :executor)
                       (discord-file-message-plan
                         @{:channel-id room} @{:name "meeting-transcript.txt" :content transcript :type "text/plain"}
                         :content (string "voice: notes from <#" channel "> — " (plural (length lines) "line") " from "
                                          people " " (if (= 1 people) "person" "people") " over " (plural minutes "minute") "."))))
  (def message-id (and (r :ok) (json-string (r :body) "id")))
  (unless message-id (error (string "the room refused the transcript: " (r :error))))
  (array/insert voice-notes-asks 0 message-id)
  (while (> (length voice-notes-asks) 8) (array/pop voice-notes-asks))
  (handle-candidate host @{"text" (voice-notes-ask channel minutes people transcript)
                           "source" @{"platform" "discord" "chat_kind" "channel" "channel_id" room
                                      "message_id" message-id "user_id" by "workspace_id" guild
                                      "addressed" true "voice_channel_id" channel}}))

(set voice-stop-notes
  (fn voice-stop-notes [lane]
    (def lines (lane :notes))
    (def by (lane :notes-by))
    (def from (lane :notes-from-ms))
    (put lane :notes @[])
    (put lane :notes-by nil)
    (when (and by (not (empty? lines)))
      (def room (lane :room-channel-id))
      (def channel (lane :channel-id))
      (def guild (lane :guild-id))
      (go-quiet "channel-discord-voice-notes"
                (fn [] (try (voice-hand-notes room channel guild lines by from)
                         ([e] (voice-note "the notes were not handed on: " e))))))
    (length lines)))

(defn voice-announce
  "LINE, a /voice answer typed in the channel TYPED, said in LANE's room too
  unless it was typed there, where the answer already says it. LINE."
  [lane line typed]
  (unless (= typed (lane :room-channel-id)) (voice-say-in-room lane line))
  line)

(defn voice-notes-command
  "/voice notes [stop], typed by BY in the channel TYPED."
  [lane argument by typed]
  (cond
    (= argument "stop")
    (if (lane :notes-by)
      (string "voice: notes stopped — "
              (if (pos? (voice-stop-notes lane)) (string "writing them up in <#" (lane :room-channel-id) ">") "nobody said anything")
              ".")
      "voice: no notes are being taken")
    argument (string/format "voice: notes, or notes stop — not %j" argument)
    (lane :notes-by) "voice: already taking notes; stopping them in /voice writes them up"
    # The notes are written up as an ask, and an ask is somebody's.
    (nil? by) "voice: ask for notes in Discord, so they have somebody to answer"
    (do (put lane :notes @[]) (put lane :notes-by by) (put lane :notes-from-ms (now-ms))
      (voice-announce lane (string "voice: taking notes in <#" (lane :channel-id) "> — what everyone says is "
                                   "written down and nothing is answered until they are stopped in /voice.")
                      typed))))

# ------------------------------------------------------------ /voice's words

(defn voice-how-to-start
  "LEAD, how to start while the bot sits nowhere, then where its rules would
  seat it on their own."
  [section lead]
  (def home (and (config-boolean section "voice_autojoin" false) (config-string section "voice_channel_id")))
  (def follow (config-string-list section "voice_follow"))
  (string lead
          (if home (string "; voice_autojoin sits in <#" home "> whenever somebody is there") "")
          (if (empty? follow) "" (string "; I follow " (string/join (map |(string "<@" $ ">") follow) ", ") " into voice"))
          "."))

(defn voice-channel-name
  "Channel ID as /voice names it: #NAME where its server named it, else its
  mention."
  [id]
  (if-let [entry (and id (voice-channel-names id))] (string "#" (entry 0)) (string "<#" id ">")))

(defn voice-person
  "USER as /voice names them: their server name, else their mention."
  [user]
  (or (voice-member-names user) (string "<@" user ">")))

(defn voice-channels
  "[[ID NAME] ...] of GUILD's channels of TYPES -- every server's for GUILD
  nil -- in name order."
  [guild types]
  (sort-by |(string/ascii-lower ($ 1))
           (seq [[id [name type where]] :pairs voice-channel-names
                 :when (and (index-of type types) (or (nil? guild) (= guild where)))]
             [id name])))

(defn voice-whom
  "SPEAKERS, user ids where * is everyone, in words."
  [speakers]
  (cond (index-of "*" (or speakers [])) "everyone"
        (and speakers (not (empty? speakers))) (string/join (map voice-person speakers) ", ")
        "nobody"))

(defn voice-talk-through
  "The channel LANE talks through, in words: the call's own chat said so."
  [lane]
  (if (= (lane :room-channel-id) (lane :channel-id))
    (string (voice-channel-name (lane :channel-id)) " · the call's own chat")
    (voice-channel-name (lane :room-channel-id))))

(defn- voice-row [label detail line &named mark]
  (run-row label line :detail detail :mark mark))

(defn voice-pick-dialog
  "A /voice sub-list: TITLE, SUMMARY, ROWS to pick one of, EMPTY its copy
  with none."
  [title summary rows empty]
  (list-dialog :title title :summary (if (empty? rows) (string summary " " empty) summary) :rows rows))

(defn voice-join-dialog
  "/voice join with nobody to sit beside: the voice channels to sit in, and
  who is in each."
  []
  (voice-pick-dialog
    "Join" "Where to sit."
    (seq [[id name] :in (voice-channels nil [2 13]) :let [people (voice-humans-in id)]]
      (voice-row (string "#" name) (if (empty? people) "empty" (string/join (map voice-person people) ", "))
                 (string "/voice join " id) :mark (if (empty? people) nil "●")))
    "No voice channels known yet: a server lists its own when the bot connects."))

# ------------------------------------------------------------ what voice hears, speaks and thinks with

(def voice-catalog-seconds "How long what a model server lists stands before it is asked again." 300)
(def voice-catalogs "base_url -> [READ-AT MODELS VOICES]: what an OpenAI-compatible server listed at /models." @{})

(defn voice-server-catalog
  "[MODELS VOICES]: the model ids the server at BASE lists at /models and the
  voices it names beside them -- nil for a server that does not answer;
  asked again after voice-catalog-seconds."
  [base]
  (def now (os/time))
  (def seen (voice-catalogs base))
  (if (and seen (< (- now (seen 0)) voice-catalog-seconds))
    [(seen 1) (seen 2)]
    (let [r (try (http-request {:method "GET" :url (string (string/trimr base "/") "/models") :timeout 3}) ([_] nil))
          body (and r (< (r :status) 400) (try (json/decode (r :body)) ([_] nil)))
          models (and (dictionary? body) (seq [e :in (json-array body "data") :let [id (json-string e "id")] :when id] id))
          voices (and (dictionary? body) (filter string? (json-array body "voices")))]
      (put voice-catalogs base [now models voices])
      [models voices])))

(defn voice-where
  "Where the engine at BASE runs, in words: built in for none, a server on
  this machine for a loopback address, else the server's host."
  [base]
  (def host (and base (url-host base)))
  (cond (or (nil? base) (empty? base)) "built in"
        (index-of host ["127.0.0.1" "localhost" "::1" "[::1]"]) "a server on this machine"
        (or host base)))

(defn- voice-engine [section]
  [(or (and section (config-string section "base_url")) "") (and section (config-string section "model"))
   (and section (config-string section "voice"))])

(defn voice-hearing-picks
  "[PICKS CURRENT WHERE]: the models speech can be heard with -- the
  transcription server's, the one in use first -- and where they run."
  []
  (def [base model] (voice-engine (transcription-section)))
  (if (empty? base)
    [["Parakeet TDT 0.6B"] "Parakeet TDT 0.6B" "built in"]
    [(distinct (filter truthy? [model ;(or ((voice-server-catalog base) 0) [])])) model (voice-where base)]))

(defn voice-speaking-picks
  "[PICKS CURRENT WHERE MODEL]: the voices an answer can be said in -- the
  speech server's, the one in use first, 25 at most -- where they run and
  the model that says them."
  []
  (def [base model voice] (voice-engine (speech-section)))
  (if (empty? base)
    [["en_US lessac"] "en_US lessac" "built in" "Piper"]
    (let [voice (or voice "alloy")
          picks (distinct [voice ;(or ((voice-server-catalog base) 1) [])])]
      [(slice picks 0 (min 25 (length picks))) voice (voice-where base) model])))

(defn voice-thinking-picks
  "[PICKS CURRENT]: the models a room may run on, [PROVIDER MODEL WHAT] --
  the organism's default, then its fallbacks -- and the one in use."
  []
  (defn pair [e] (when (and (dictionary? e) (e "model")) [(e "provider") (e "model")]))
  (def default (pair (config/get-in ["general" "default_model"])))
  (def chain (config/get-in ["failover" "chain"]))
  (def picks @[])
  (when default (array/push picks [;default "default"]))
  (when (indexed? chain)
    (each e chain (when-let [p (pair e)]
                    (unless (find |(and (= ($ 0) (p 0)) (= ($ 1) (p 1))) picks) (array/push picks [;p "fallback"])))))
  [picks default])

(defn voice-model-rows
  "The rows saying what voice hears, speaks and thinks with, each running
  the line that offers its picks."
  []
  (def [_ heard where] (voice-hearing-picks))
  (def hearing-on (config-boolean (or (transcription-section) @{}) "enabled" true))
  (def [_ voice swhere model] (voice-speaking-picks))
  (def [thinking current] (voice-thinking-picks))
  [(voice-row "Hears with" (if hearing-on (string heard " · " where) "off") "/voice hears")
   (voice-row "Speaks with" (if (speech-enabled?) (string (if model (string model " ") "") voice " · " swhere) "off")
              "/voice speaks")
   ;(if (empty? thinking) []
      [(voice-row "Thinks with" (if current (string (current 0) "/" (current 1)) "") "/models")])])

(defn voice-pick-model
  "/voice hears|speaks [WORD], KIND :hears or :speaks: the picks as a
  sub-list, or the one WORD names made the one in use -- written to the
  config the kit hears and speaks with."
  [kind word]
  (def [picks current] (if (= kind :hears) (voice-hearing-picks) (voice-speaking-picks)))
  (def what (if (= kind :hears) "hearing with" "speaking with"))
  (def path (if (= kind :hears) ["transcription" "model"] ["speech" "voice"]))
  (def section (if (= kind :hears) (transcription-section) (speech-section)))
  (cond
    (nil? word)
    [(string "voice: " what " " current)
     (voice-pick-dialog (if (= kind :hears) "Hears with" "Speaks with")
                        (if (= kind :hears) "The model speech is heard with." "The voice answers are said in.")
                        (seq [p :in picks] (voice-row p "" (string "/voice " (if (= kind :hears) "hears" "speaks") " " p)
                                                      :mark (when (= p current) "●")))
                        "")]
    (or (nil? section) (nil? (config-string section "base_url")))
    (string "voice: the built-in engine has only " current)
    (not (index-of word picks)) (string "voice: " word " is none of " (string/join picks ", "))
    (do (config/set-in! path word)
      (string "voice: " what " " word " now."))))

(defn voice-room-choices
  "[[ID NAME] ...] of the channels LANE may talk through: the call's own
  chat, then its server's text channels -- those allowed_channels names
  where it names any."
  [lane section]
  (def allowed (config-string-list section "allowed_channels"))
  (filter |(or (empty? allowed) (index-of ($ 0) allowed))
          [[(lane :channel-id) (or (get-in voice-channel-names [(lane :channel-id) 0]) (lane :channel-id))]
           ;(voice-channels (lane :guild-id) [0 5])]))

(defn voice-room-command
  "/voice room [CHANNEL]: the text channels LANE may talk through, or talk
  through CHANNEL, typed in the channel TYPED."
  [lane channel section typed]
  (def choices (voice-room-choices lane section))
  (cond
    (nil? channel)
    [(string "voice: talking through " (voice-talk-through lane))
     (voice-pick-dialog "Talking through" "The text channel what is said in voice goes to, and answers come from."
                        (seq [[id name] :in choices]
                          (voice-row (string "#" name) (if (= id (lane :channel-id)) "the call's own chat" "")
                                     (string "/voice room " id) :mark (when (= id (lane :room-channel-id)) "●")))
                        "No text channels known yet: a server lists its own when the bot connects.")]
    (not (find |(= channel ($ 0)) choices))
    (string "voice: " (voice-channel-name channel) " is no text channel I may talk through")
    (do (put lane :room-channel-id channel)
      (voice-announce lane (string "voice: talking through " (voice-talk-through lane) " now.") typed))))

(defn voice-hear-command
  "/voice hear [everyone | default]: whom LANE could hear, or hear everyone
  in its channel or the room's speakers, typed by BY in TYPED."
  [lane whom section by typed]
  (def default (voice-speakers section by))
  (def everyone (truthy? (index-of "*" (lane :speakers))))
  (cond
    (nil? whom)
    [(string "voice: hearing " (voice-whom (lane :speakers)))
     (voice-pick-dialog "Hearing" "Whose speech opens a turn. Notes hear everyone while they run."
                        [(voice-row "Everyone" "anybody in the voice channel" "/voice hear everyone" :mark (when everyone "●"))
                         (voice-row "The room's speakers" (voice-whom default) "/voice hear default"
                                    :mark (when (and (not everyone) (deep= (lane :speakers) default)) "●"))]
                        "")]
    (= "everyone" (string/ascii-lower whom))
    (do (put lane :speakers @["*"])
      (voice-announce lane (string "voice: hearing everyone in " (voice-channel-name (lane :channel-id)) " now.") typed))
    (not= "default" (string/ascii-lower whom)) (string/format "voice: hear everyone, or default — not %j" whom)
    (nil? default) "voice: nobody is allowed to speak (channels.discord.voice_speakers)"
    (do (put lane :speakers default)
      (voice-announce lane (string "voice: hearing " (voice-whom (lane :speakers)) " now.") typed))))

(defn voice-status-text
  "What /voice status says."
  [section]
  (def lane voice-lane)
  (if (nil? lane)
    (voice-how-to-start section "voice: not in a voice channel. Sit in one and pick Join in /voice, and I sit beside you")
    (string "voice: in <#" (lane :channel-id) ">, talking through <#" (lane :room-channel-id) ">\n"
            "· encryption: " (if (lane :mls-joined)
                               (string "end-to-end, DAVE v" (or (lane :dave-version) dave-protocol-version))
                               "waiting for the group — nobody else is in the channel yet") "\n"
            "· speakers: " (string/join (if (empty? (lane :speakers)) ["nobody"] (lane :speakers)) ", ") "\n"
            "· heard " (plural (lane :heard) "utterance") ", sent " (plural (lane :spoken) "frame")
            (if (lane :notes-by) (string "\n· taking notes: " (plural (length (lane :notes)) "line") " so far") "")
            (if (lane :last-error) (string "\n· last trouble: " (lane :last-error)) ""))))

(defn voice-dialog
  "Bare /voice as a dialog: where the bot sits, the channel it talks
  through, whom it hears, its notes and the room's voice messages (the
  kit's), each row naming the line that changes it; ROOM the room session
  it was typed in, nil outside one."
  [section room]
  (def in-room (truthy? (and room (room-host room))))
  (def lane voice-lane)
  (list-dialog
    :title "Voice"
    :summary (if lane
               (string "In " (voice-channel-name (lane :channel-id)) ". Heard " (plural (lane :heard) "utterance")
                       ", sent " (plural (lane :spoken) "frame")
                       (if (lane :mls-joined) "." " — waiting for somebody else to sit down."))
               (voice-how-to-start section "Not in a voice channel. Join sits beside you, or in the channel you pick"))
    :rows [;(filter truthy?
                    [(if lane
                       (voice-row "Sitting in" (voice-channel-name (lane :channel-id)) "/voice leave" :mark "●")
                       (voice-row "Sitting in" "nowhere" "/voice join" :mark "○"))
                     (and lane (voice-row "Talking through" (voice-talk-through lane) "/voice room"))
                     (and lane (voice-row "Hearing" (voice-whom (lane :speakers)) "/voice hear"))
                     (and lane (cond (lane :notes-by)
                                     (voice-row "Notes" (string (plural (length (lane :notes)) "line") " so far") "/voice notes stop")
                                     in-room (voice-row "Notes" "not taking" "/voice notes")))
                     (and in-room (voice-row "Voice messages" (voice-reply-labels (or (room-voice-replies room) "off")) "/voice replies"))
                     (and lane (ask-row "Say something now" "Words" "/voice say"
                                        :detail "out loud, with no turn behind it"
                                        :placeholder "what to say in the voice channel"))])
           ;(voice-model-rows)]))

# ------------------------------------------------------------ the answer, said out loud

(defn voice-room-session?
  "Whether SESSION-ID is a lane of the voice lane's text room, where an ask
  is answered: the kit names a room discord-<channel>[-t<thread>] and runs
  each ask in a lane below it, <room>-m<message>. The room itself only
  carries a copy of each answer (the kit's write-back, a turn of its own),
  which is not said a second time."
  [lane session-id]
  (def prefix (string "discord-" (lane :room-channel-id)))
  (and (string? session-id) (string/has-prefix? prefix session-id)
       (truthy? (string/find "-m" (string/slice session-id (length prefix))))))

(defn voice-observe-fact
  "An answer that lands in the voice lane's room is said out loud -- the
  room the bot sits in a voice channel for, whether the ask was spoken or
  typed. Every other fact is none of voice's business; synthesis is the
  worker's."
  [e]
  (def lane voice-lane)
  (when (and lane (voice-can-speak? lane) (lane :work-queue) (= "turn.assistant_message_completed" (e "type"))
             (voice-room-session? lane (e "session_id")))
    (def blocks (or (get-in e ["payload" "blocks"]) []))
    (def turn (e "turn_id"))
    (when (and (not (find |(= "tool_call" ($ "type")) blocks))
               (not ((lane :spoken-turns) turn))
               (not (find |(string/find $ (e "session_id")) voice-notes-asks)))
      (def text (string/join (seq [b :in blocks :when (= "text" (b "type"))] (b "text")) ""))
      (unless (empty? (string/trim text))
        (put (lane :spoken-turns) turn true)
        (ev/give (lane :work-queue) [:speak text])))))

# ------------------------------------------------------------ what the main gateway tells us

(defn voice-seed-states
  "Who sits where in GUILD, a GUILD_CREATE's d, and which voice channels are
  its: that server's part of the tables, the rest kept. Its voice states
  carry no member; the members it lists say who is a bot."
  [guild bot-user-id]
  (def id (json-string guild "id"))
  (def bots @[bot-user-id ;(seq [m :in (json-array guild "members") :when (get-in m ["user" "bot"])]
                             (json-string m "user" "id"))])
  (each m (json-array guild "members")
    (when-let [name (or (json-string m "nick") (json-string m "user" "global_name") (json-string m "user" "username"))]
      (when-let [user (json-string m "user" "id")] (put voice-member-names user name))))
  (each c (json-array guild "channels")
    (def cid (json-string c "id"))
    (def type (json-integer c "type"))
    (when (and cid (index-of type [0 2 5 13]))
      (put voice-channel-names cid [(or (json-string c "name") cid) type id]))
    (when (and cid (index-of type [2 13])) (put voice-channel-guilds cid id)))
  (eachp [user [channel]] (table/clone voice-states)
    (when (= id (voice-channel-guilds channel)) (put voice-states user nil)))
  (each s (json-array guild "voice_states")
    (def user (json-string s "user_id"))
    (def channel (json-string s "channel_id"))
    (when (and user channel)
      (put voice-channel-guilds channel id)
      (put voice-states user [channel (truthy? (index-of user bots))]))))

(defn voice-own-state
  "The bot's own VOICE_STATE_UPDATE: in CHANNEL under SESSION-ID, or out."
  [channel session-id]
  (def lane voice-lane)
  (cond
    # Out because it asked to be: that leave already ended the lane.
    (and (nil? channel) voice-expecting-leave) (set voice-expecting-leave false)
    # Out because somebody disconnected it in Discord: the lane is over.
    (nil? channel)
    (when lane
      (voice-say-in-room lane (string "voice: disconnected from <#" (lane :channel-id) "> in Discord."))
      (leave-voice :send false))
    (nil? lane) nil
    # Dragged into another channel: a fresh lane there, which the server
    # update that follows dials. A room picked apart from the call goes
    # along; the call's own chat stays behind.
    (and (lane :session-id) (not= channel (lane :channel-id)))
    (let [section voice-section
          room (when (not= (lane :room-channel-id) (lane :channel-id)) (lane :room-channel-id))]
      (leave-voice :send false :notes false)
      (def [seated refusal] (if section (join-voice section :channel channel :room room :speakers (lane :speakers))
                              [nil "voice is not started"]))
      (if seated (voice-attach-server seated :session-id session-id) (voice-note "not joined: " refusal)))
    (do (put lane :channel-id channel)
      (voice-attach-server lane :session-id session-id))))

(defn route-voice-dispatch
  "GUILD_CREATE, VOICE_STATE_UPDATE and VOICE_SERVER_UPDATE: who sits where
  in the voice channels, and the two dispatches that carry a voice
  connection. GUILD_CREATE answers nil and falls through to the ordinary
  routing, which reads it too; the other two answer true. Runs on the lap:
  it only records, and hands a seat change to a fiber of its own."
  [adapter payload]
  (def event (json-string payload "t"))
  (def data (let [d (get payload "d")] (when (dictionary? d) d)))
  (when data
    (case event
      "GUILD_CREATE"
      (do (voice-seed-states data (adapter :bot-user-id))
        (when voice-section (voice-apply-rules nil nil))
        nil)
      "VOICE_STATE_UPDATE"
      (let [user (json-string data "user_id")
            channel (json-string data "channel_id")
            guild (json-string data "guild_id")]
        (when (and channel guild) (put voice-channel-guilds channel guild))
        (cond
          (= user (adapter :bot-user-id)) (voice-own-state channel (json-string data "session_id"))
          user
          (let [was (get-in voice-states [user 0])
                bot (= true (get-in data ["member" "user" "bot"]))]
            (put voice-states user (when channel [channel bot]))
            (unless (or bot (= was channel)) (voice-apply-rules user was))))
        true)
      "VOICE_SERVER_UPDATE"
      (do (when-let [lane voice-lane]
            (voice-attach-server lane :token (json-string data "token") :endpoint (json-string data "endpoint")))
        true)
      nil)))

# ------------------------------------------------------------ /voice

(def voice-lane-verbs
  "The voice channel's own /voice verbs, added to the kit's voice-verbs:
  bare /voice, and on, tts, off and replies, are the kit's (a room's voice
  messages)."
  ["join" "leave" "status" "room" "hear" "notes" "say" "hears" "speaks"])

(defn voice-lane-command
  "/voice VERB ARGUMENT in ROOM, VERB one of voice-lane-verbs: join
  [CHANNEL] | leave | status | room [CHANNEL] | hear [everyone | default] |
  notes [stop] | hears | speaks | say WORDS. Who typed it (the kit's
  command source) is where /voice join sits down, the channel it was typed
  in where it talks, and whose name notes are asked in."
  [verb argument room]
  (def section voice-section)
  (if (nil? section)
    "voice: the Discord lane is not running"
    (let [argument (string/trim (or argument ""))
          object (first (filter |(not (empty? $)) (string/split " " argument)))
          source (dyn :nck/command-source)
          by (and (dictionary? source) (let [v (source "user_id")] (when (and (string? v) (not (empty? v))) v)))
          typed (and (dictionary? source) (let [v (source "channel_id")] (when (and (string? v) (not (empty? v))) v)))
          lane voice-lane]
      (cond
        (= verb "hears") (voice-pick-model :hears object)
        (= verb "speaks") (voice-pick-model :speaks object)
        (= verb "status") [(voice-status-text section) (voice-dialog section room)]
        (= verb "join")
        (let [channel (or object (and by (get-in voice-states [by 0])))]
          (if (and (nil? channel) (nil? lane))
            ["voice: sit in a voice channel first, or pick one" (voice-join-dialog)]
            (with-seat
              (fn []
                (def [lane refusal] (join-voice section :channel channel :speakers (voice-speakers section by)))
                (cond
                  (or (nil? lane) refusal) (string "voice: " refusal)
                  (not (voice-await-seat lane)) (string "voice: " (voice-unseated-text lane))
                  (voice-announce lane (voice-joining-line lane) typed))))))
        (nil? lane) "voice: not in a voice channel"
        (= verb "room") (voice-room-command lane object section typed)
        (= verb "hear") (voice-hear-command lane object section by typed)
        (= verb "notes") (voice-notes-command lane object by typed)
        (= verb "say")
        (if (empty? argument)
          "voice: say what?"
          (do (ev/give (lane :work-queue) [:speak argument])
            (string/format "voice: saying %j out loud" argument)))
        (do (def line (voice-announce lane (string "voice: leaving " (voice-channel-name (lane :channel-id)) ".") typed))
          (leave-voice)
          line)))))

(defn voice-status-line
  "What bare /voice says ahead of a room's voice messages: where the lane
  sits, or nil while it sits nowhere."
  [room]
  (when-let [lane voice-lane]
    (string "voice: in <#" (lane :channel-id) ">, talking through <#" (lane :room-channel-id) "> — /voice status")))

# ------------------------------------------------------------ start and stop

(defn start-voice
  "Wire voice into a started Discord lane: the fact observer that speaks an
  answer, and the rules that seat the bot, which the first GUILD_CREATE puts
  to work (route-voice-dispatch), and the voice channel's verbs in the
  kit's one /voice (voice-verbs, voice-status). A thunk that undoes all of
  it."
  [section]
  (set voice-section section)
  (each verb voice-lane-verbs
    (put voice-verbs verb (fn [args room] (voice-lane-command verb args room))))
  (put voice-status :line voice-status-line)
  (def unlisten (store/listen (organism/store) (fn [e] (try (voice-observe-fact e) ([err] (tasks/log "discord voice: " err))))))
  (fn []
    (set voice-section nil)
    (try (leave-voice) ([_] nil))
    (table/clear voice-states)
    (table/clear voice-channel-guilds)
    (table/clear voice-channel-names)
    (table/clear voice-member-names)
    (try (unlisten) ([_] nil))
    (each verb voice-lane-verbs (put voice-verbs verb nil))
    (put voice-status :line nil)
    true))

(set discord-voice {:dispatch route-voice-dispatch :start start-voice})
