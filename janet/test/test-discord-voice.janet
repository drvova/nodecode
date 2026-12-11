# test-discord-voice.janet -- Discord voice against a loopback Discord: the
# REST API and the main gateway (which answers the bot's op 4 with its voice
# state and a voice server), a voice gateway over a WebSocket that speaks
# both JSON and DAVE's binary frames, and a UDP peer that answers IP
# discovery and carries RTP. The test plays Discord's external sender and a
# second member (user 42) with a DAVE session of its own: its proposals add
# 42 to the bot's pending group, the bot commits and welcomes 42, both
# arrive in one epoch. Then 42 speaks: Opus frames, DAVE-encrypted under its
# ratchet and sealed under the transport key, become one utterance, its
# transcript (a loopback transcription API) a post in the text room and an
# ask; the mock model answers, the answer is synthesized (a loopback speech
# API), encoded by ffmpeg and comes back as RTP that 42 opens with the bot's
# ratchet. A commit that does not apply is reported (op 31) and the session
# starts over with a new key package; /voice leave sends the op 4 that
# leaves. Before all that, the pure parts: payloads, packets, Ogg, the
# utterance rules, the seating rules, hearing windows, DAVE frames.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/sys)
(import /nodecode/websocket)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "discord-voice"))
(def provider (mock/start @[]))
(def token "SECRET.discord.bot-token")
(def token-file (util/path-join home "discord-token"))
(spit token-file token)

(var snow-n 0)
(defn snowflake [] (string (+ (int/u64 "1300000000000000000") (* (int/u64 4096) (int/u64 (util/now-ms))) (% (++ snow-n) 4096))))

(defn wav
  "SECONDS of a 16-bit mono 16 kHz tone as WAV bytes."
  [seconds]
  (def frames (math/floor (* 16000 seconds)))
  (def b @"")
  (defn u32 [n] (buffer/push b (band n 255) (band (brshift n 8) 255) (band (brshift n 16) 255) (band (brshift n 24) 255)))
  (defn u16 [n] (buffer/push b (band n 255) (band (brshift n 8) 255)))
  (buffer/push b "RIFF") (u32 (+ 36 (* 2 frames))) (buffer/push b "WAVEfmt ")
  (u32 16) (u16 1) (u16 1) (u32 16000) (u32 32000) (u16 2) (u16 16)
  (buffer/push b "data") (u32 (* 2 frames))
  (for i 0 frames (u16 (band (math/floor (* 8000 (math/sin (/ (* i 2 math/pi 440) 16000)))) 0xFFFF)))
  (string b))

# ------------------------------------------------------------ the loopback speech and transcription APIs

(var heard-text "what is two plus two")
(def audio
  (channel-mock/start
    (fn [req]
      (case (req :path)
        "/v1/audio/speech" [200 (wav 1) {"content-type" "audio/wav"}]
        "/v1/audio/transcriptions" [200 @{"text" heard-text}]
        "/v1/models" [200 @{"data" @[@{"id" "whisper-1"} @{"id" "tts-1"}] "voices" @["alloy" "nova"]}]
        [404 @{"error" "no"}]))))

# ------------------------------------------------------------ the loopback voice gateway and UDP peer

(def udp (net/listen "127.0.0.1" 0 :datagram))
(def udp-port ((net/localname udp) 1))
(def rtp-in @[])
(var bot-address nil)
(ev/go (fn []
         (def buf @"")
         (forever
           (buffer/clear buf)
           (def from (try (net/recv-from udp 4096 buf) ([_] nil)))
           (unless from (break))
           (def packet (string buf))
           (if (and (= 74 (length packet)) (= 1 (packet 1)))
             (do (set bot-address from)
               # The answer: type 2, the address and port Discord saw.
               (net/send-to udp from (string "\0\x02\0\x46" (string/slice packet 4 8) "127.0.0.1" (string/repeat "\0" 55)
                                             (string/from-bytes (brshift 40000 8) (band 40000 255)))))
             (array/push rtp-in [(os/clock :monotonic) packet])))))

(def voice-sockets @[])
(defn voice-send-json [s obj] ((s :write) (websocket/encode-frame :text (json/encode obj))))
(defn voice-send-binary [s seq-n opcode body]
  ((s :write) (websocket/encode-frame :binary (string (string/from-bytes (brshift seq-n 8) (band seq-n 255) opcode) body))))

(def vgw (net/listen "127.0.0.1" 0))
(def vgw-port ((net/localname vgw) 1))
(var on-voice-socket nil)
(ev/go
  (fn []
    (try
      (net/accept-loop
        vgw
        (fn [stream]
          (def buf @"")
          (while (not (string/find "\r\n\r\n" buf)) (unless (net/read stream 4096 buf) (break)))
          (def head (string buf))
          (def at (string/find "\r\n\r\n" head))
          (def key (when-let [i (string/find "sec-websocket-key: " (string/ascii-lower head))]
                     (string/trim (string/slice head (+ i 19) (string/find "\r\n" head i)))))
          (def rest (buffer/slice buf (+ at 4)))
          (net/write stream (string "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                                    "Sec-WebSocket-Accept: " (websocket/accept-key key) "\r\n\r\n"))
          (def lock (ev/chan 1))
          (ev/give lock true)
          (defn write [bytes] (ev/take lock) (defer (ev/give lock true) (net/write stream bytes)))
          (def s @{:text @[] :binary @[] :open true :write write :request head
                   :close (fn [] (try (net/close stream) ([_] nil)))})
          (array/push voice-sockets s)
          (when on-voice-socket (on-voice-socket s))
          (def next-message (websocket/message-reader (fn [b] (net/read stream 65536 b)) write rest))
          (while (def m (try (next-message) ([_] nil)))
            (if (= :text (m 0))
              (when-let [obj (try (json/decode (string (m 1))) ([_] nil))] (array/push (s :text) obj))
              (array/push (s :binary) (string (m 1)))))
          (put s :open false)))
      ([_] nil))))

# ------------------------------------------------------------ the mock Discord: REST and the main gateway

(def guild-create
  @{"id" "G1" "name" "Acme"
    "channels" @[@{"id" "100" "name" "general" "type" 0} @{"id" "101" "name" "Lounge" "type" 2}
                 @{"id" "102" "name" "Stage" "type" 13}]
    "members" @[@{"user" @{"id" "42" "username" "ada"} "nick" "Ada"}
                @{"user" @{"id" "900" "username" "nodebot" "bot" true}}]
    "voice_states" @[@{"user_id" "42" "channel_id" "101"}]})

(defn rest-handler [req]
  (def path (req :path))
  (def method (req :method))
  (cond
    (= path "/users/@me") [200 @{"id" "900" "username" "nodebot"}]
    (= path "/guilds/G1/members/900") [200 @{"roles" @[]}]
    (and (string/has-suffix? "/messages" path) (= method "POST")) [200 @{"id" (snowflake) "channel_id" (get (string/split "/" path) 2)}]
    (and (string/has-suffix? "/messages" path) (= method "GET")) [200 @[]]
    [200 @{}]))
(def discord (channel-mock/start rest-handler))
(var seq-n 0)
(defn gw-send [sock op &opt d t]
  (def p @{"op" op "d" (if (nil? d) :null d)})
  (when t (put p "t" t) (put p "s" (++ seq-n)))
  ((sock :send) p))
(def voice-state-requests @[])
(put discord :on-socket
     (fn [sock]
       (gw-send sock 10 @{"heartbeat_interval" 30000})
       (ev/go (fn []
                (var seen 0)
                (while (sock :open)
                  (ev/sleep 0.02)
                  (while (< seen (length (sock :frames)))
                    (def f ((sock :frames) seen))
                    (++ seen)
                    (case (f "op")
                      1 (gw-send sock 11)
                      2 (do (gw-send sock 0 @{"session_id" "S1" "user" @{"id" "900" "username" "nodebot"}
                                              "application" @{"id" "APP"}} "READY")
                          (gw-send sock 0 guild-create "GUILD_CREATE"))
                      4 (let [d (f "d") channel (d "channel_id")]
                          (array/push voice-state-requests d)
                          (gw-send sock 0 @{"guild_id" "G1" "user_id" "900" "session_id" "VS1"
                                            "channel_id" (if (nil? channel) :null channel)} "VOICE_STATE_UPDATE")
                          (when channel
                            (gw-send sock 0 @{"guild_id" "G1" "token" "VT" "endpoint" (string "127.0.0.1:" vgw-port)}
                                     "VOICE_SERVER_UPDATE"))))))))))

(mock-config home (provider :url) "anthropic"
             {"channels" {"discord" {"bot_token_file" token-file "allowed_users" ["42"] "api_base" (discord :url)
                                     "gateway_url" (string "ws://127.0.0.1:" (discord :port) "/gateway")
                                     "thread_behavior" "reply_in_place" "voice_text_channel_id" "100"}}
              "speech" {"base_url" (string (audio :url) "/v1") "model" "tts-1" "voice" "alloy"}
              "transcription" {"base_url" (string (audio :url) "/v1") "model" "whisper-1"}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(cells/install "channel-discord")
(def kit (get-in cells/state [:cells "channel-kit" :env]))
(def denv (get-in cells/state [:cells "channel-discord" :env]))
(defn k [sym] (get-in kit [sym :value] (get-in kit [sym :ref 0])))
(defn d [sym] (get-in denv [sym :value] (get-in denv [sym :ref 0])))
(defn d-set [sym v] (put (get-in denv [sym :ref]) 0 v))
# The loopback voice gateway speaks plain ws://.
(d-set 'voice-gateway-scheme "ws")

(defn hex [s] (string/join (map |(string/format "%02x" $) s)))

# ------------------------------------------------------------ the pure parts

(deftest "voice payloads, endpoints, binary frames, IP discovery"
  (def id ((d 'voice-identify-payload) "G1" "900" "VS1" "VT"))
  (check (= 0 (id "op")) "identify is op 0")
  (check (= 1 (get-in id ["d" "max_dave_protocol_version"])) "and says it speaks DAVE v1")
  (check (= "aead_aes256_gcm_rtpsize" (get-in ((d 'voice-select-protocol-payload) "1.2.3.4" 5) ["d" "data" "mode"]))
         "select protocol names the rtpsize AES-256-GCM transport")
  (check (= -1 (get-in ((d 'voice-heartbeat-payload) nil) ["d" "seq_ack"])) "a heartbeat with no binary seen acks -1")
  (check (string/find "\"channel_id\":null" (json/encode ((d 'voice-state-payload) "G1" nil))) "leaving is a null channel")
  (check (deep= ["c-ams.discord.media" 2087] ((d 'voice-endpoint-parts) "c-ams.discord.media:2087")) "an endpoint's port")
  (check (deep= ["host" 443] ((d 'voice-endpoint-parts) "host")) "443 when none")
  (check (deep= [258 27 "xyz"] ((d 'voice-binary-parts) "\x01\x02\x1bxyz")) "a binary frame's sequence, opcode and body")
  (check (= "\x1aabc" ((d 'voice-binary-frame) 26 "abc")) "the client's binary frame")
  (check (deep= [513 "rest"] ((d 'transition-and-rest) "\x02\x01rest")) "a transition id")
  (def ask ((d 'ip-discovery-packet) 3000000000))
  (check (= 74 (length ask)) "IP discovery asks in 74 octets")
  (check (deep= ["1.2.3.4" 8080] ((d 'ip-discovery-answer) (string "\0\x02\0\x46" "\0\0\0\0" "1.2.3.4" (string/repeat "\0" 57) "\x1f\x90")))
         "and reads the address and port back"))

(deftest "RTP and the transport cipher"
  (def key (string/repeat "k" 32))
  (def packet ((d 'voice-packet) key 7 65535 4294967295 3000000000 "hello"))
  (check ((d 'rtp-audio?) packet) "an Opus RTP packet")
  (check (= 3000000000 ((d 'rtp-ssrc) packet)) "its ssrc")
  (check (= "hello" ((d 'voice-packet-frame) key packet)) "seals and opens")
  (check (nil? ((d 'voice-packet-frame) (string/repeat "x" 32) packet)) "another key opens nothing")
  (check (nil? ((d 'voice-packet-frame) key (string "\x81\xc9" (string/slice packet 2)))) "RTCP is dropped")
  # An extension's body rides inside the ciphertext and is stepped over.
  (def head (string "\x90\x78\0\x01\0\0\0\x02\0\0\0\x03" "\xbe\xde\0\x01"))
  (def sealed ((d 'transport-seal) key 9 head (string "\x10\x20\x30\x40" "opus")))
  (check (= "opus" ((d 'voice-packet-frame) key (string head sealed ((d 'be-octets) 9 4)))) "an extension stepped over"))

(deftest "Ogg Opus out of Discord's frames, and Discord's frames out of ffmpeg's Ogg"
  (def frames @[(string/repeat "\xfc" 3) (string/repeat "a" 300) "b"])
  (def ogg ((d 'ogg-opus-file) frames))
  (check (= "OggS" (string/slice ogg 0 4)) "an Ogg stream")
  (check (deep= frames ((d 'opus-audio-frames) ogg)) "its frames read back, the headers dropped")
  (def dir (util/path-join home "ogg"))
  (util/mkdirp dir)
  (def encoded ((k 'wav-to-ogg-opus) (wav 1) (util/path-join dir "a.ogg")))
  (def real ((d 'opus-audio-frames) (slurp encoded)))
  (check (<= 49 (length real) 52) (string "a second of speech is fifty 20 ms frames: " (length real)))
  # Our own remux of ffmpeg's frames decodes in ffmpeg.
  (spit (util/path-join dir "b.ogg") ((d 'ogg-opus-file) real))
  (def r ((k 'run-bounded) ["ffmpeg" "-nostdin" "-v" "error" "-i" (util/path-join dir "b.ogg") "-f" "null" "-"] 30))
  (check (and (= 0 (r :code)) (empty? (string/trim (r :err)))) (string "ffmpeg decodes our Ogg: " (r :err))))

(deftest "an utterance: silence, the minimum, the maximum"
  (def u ((d 'make-utterance) "42" 0))
  ((d 'utterance-note-frame) u (d 'opus-silence-frame) 10)
  (check (zero? (u :count)) "silence is not kept")
  (for i 0 10 ((d 'utterance-note-frame) u "x" (* 20 i)))
  (check (= 200 ((d 'utterance-milliseconds) u)) "ten frames are 200 ms")
  (check (not ((d 'utterance-complete?) u 500)) "not finished 320 ms after the last word")
  (check ((d 'utterance-complete?) u (+ 180 900)) "finished 900 ms after it")
  (check (not ((d 'utterance-worth-hearing?) u)) "200 ms is a cough")
  (for i 0 10 ((d 'utterance-note-frame) u "x" 300))
  (check ((d 'utterance-worth-hearing?) u) "400 ms is an ask")
  (def long ((d 'make-utterance) "42" 0))
  (for i 0 3000 ((d 'utterance-note-frame) long "x" 0))
  (check ((d 'utterance-complete?) long 0) "a minute is cut however it goes on")
  (check ((d 'utterance-stale?) ((d 'make-utterance) "42" 0) 1000) "an utterance with no word in it goes stale"))

(deftest "where the rules seat the bot"
  (def states @{"42" ["101" false] "43" ["102" false] "777" ["102" true]})
  (check (nil? ((d 'voice-place) @{} states)) "no rules, no seat")
  (check (deep= ["101" "following <@42>"] ((d 'voice-place) @{"voice_follow" ["42"]} states)) "voice_follow sits beside 42")
  (check (deep= ["102" "somebody is in it"] ((d 'voice-place) @{"voice_channel_id" "102" "voice_autojoin" true} states))
         "voice_autojoin sits in its own channel while somebody is in it")
  (check (nil? ((d 'voice-place) @{"voice_channel_id" "103" "voice_autojoin" true} states)) "and not in an empty one")
  (check (deep= @["43"] ((d 'voice-humans-in) "102" states)) "a bot is nobody")
  (def follow @{"voice_follow" ["42"]})
  (check (deep= [:join "101" "following <@42>"] ((d 'voice-reaction) follow nil "42" nil states)) "42 sat down: join")
  (check (deep= [:move "102" "following <@42>"] ((d 'voice-reaction) follow "101" "42" "101" @{"42" ["102" false]}))
         "42 moved: move")
  (check (deep= [:leave nil "<@42> left"] ((d 'voice-reaction) follow "101" "42" "101" @{})) "42 left: leave")
  (check (deep= [:leave nil "everyone left"] ((d 'voice-reaction) @{} "101" "43" "101" @{})) "the last person left")
  (check (nil? ((d 'voice-reaction) @{} "101" "43" "101" @{"44" ["101" false]})) "somebody is still there: stay")
  (check (= 1 ((d 'voice-hearing-windows) 40 0 0)) "a window of audio that never opened counts")
  (check (= 0 ((d 'voice-hearing-windows) 40 1 7)) "one that opened starts the count over")
  (check (= 0 ((d 'voice-hearing-windows) 3 0 7)) "too little audio to judge starts it over")
  (check (= "[00:00] <@42>: hello\n[01:05] <@43>: bye"
            ((d 'voice-notes-transcript) [[1000 "42" "hello"] [66000 "43" "bye"]] 1000)) "the notes' transcript")
  (check (deep= @["42"] ((d 'voice-speakers) @{"allowed_users" ["42"]})) "speakers default to allowed_users")
  (check (deep= @["7"] ((d 'voice-speakers) @{} "7")) "else whoever joined")
  (check (nil? ((d 'voice-speakers) @{})) "and nobody is not everyone")
  (check (not ((d 'voice-speaker-allowed?) @{:speakers @["42"]} "43")) "a stranger's speech opens nothing")
  (check (not ((d 'voice-speaker-allowed?) @{:speakers @["42"]} nil)) "nor does audio nobody claimed")
  (check ((d 'voice-speaker-allowed?) @{:speakers @["42"] :notes-by "42"} "43") "notes hear everyone"))

(def channel-id "1234567890123456789")
(def [xsp xspub] (sys/ec-generate :p256))
(def external-sender ((d 'mls-encode-external-sender) @{:signature-key xspub :credential ((d 'mls-basic-credential) "gw")}))

(defn proposals-adding
  "A dave_mls_proposals body adding KEY-PACKAGE to the epoch-0 group of
  CHANNEL, signed by the external sender."
  [channel key-package &opt epoch]
  (def m ((d 'mls-sign-proposal) @{:suite ((d 'mls-suite) 2) :group-id ((d 'dave-id-octets) channel :be) :epoch (or epoch 0)}
          @{:type 1 :key-package ((d 'mls-decode-key-package) key-package)} @{:type 2 :index 0} xsp))
  (def inner ((d 'mls-encode-message) m))
  (string "\0" ((d 'mls-varint) (length inner)) inner))

(defn split-commit-welcome [out]
  (def commit ((d 'mls-encode-message) ((d 'mls-read-message) ((d 'mls-reader) out))))
  [commit (string/slice out (length commit))])

(deftest "DAVE: two members, one epoch, frames both ways"
  (def A ((d 'make-dave-session)))
  (def B ((d 'make-dave-session)))
  ((d 'dave-init) A 1 channel-id "111")
  ((d 'dave-init) B 1 channel-id "222")
  ((d 'dave-set-external-sender) A external-sender)
  ((d 'dave-set-external-sender) B external-sender)
  (def kpa ((d 'dave-key-package) A))
  ((d 'dave-key-package) B)
  (check (= :raised (try ((d 'dave-process-proposals) B (proposals-adding channel-id kpa)) ([e] :raised)))
         "a user nobody announced is refused")
  ((d 'dave-recognize) B "111")
  ((d 'dave-recognize) A "222")
  (def out ((d 'dave-process-proposals) B (proposals-adding channel-id kpa)))
  (def [commit welcome] (split-commit-welcome out))
  (check (= :ok (first ((d 'dave-process-commit) B commit))) "the committer applies its own commit")
  (check (= :ok (first ((d 'dave-process-welcome) A welcome))) "the other is welcomed")
  (check (= ((d 'dave-epoch-authenticator) A) ((d 'dave-epoch-authenticator) B)) "one epoch")
  (def e ((d 'make-dave-encryptor)))
  (check (= "x" ((d 'dave-encrypt) e "x")) "an encryptor with no ratchet passes through")
  ((d 'dave-encryptor-set-ratchet) e ((d 'dave-key-ratchet) A "111"))
  ((d 'dave-encryptor-passthrough) e false)
  (def dec ((d 'make-dave-decryptor)))
  ((d 'dave-decryptor-transition) dec ((d 'dave-key-ratchet) B "111"))
  (def frame (string/repeat "\x42" 60))
  (def sealed ((d 'dave-encrypt) e frame))
  (check (= (string/slice sealed -3) "\xfa\xfa") "a DAVE frame ends in its marker")
  (check (= frame ((d 'dave-decrypt) dec sealed)) "and opens with the speaker's ratchet")
  (check (nil? ((d 'dave-decrypt) dec sealed)) "a replayed frame does not")
  (check (= (d 'opus-silence-frame) ((d 'dave-decrypt) dec (d 'opus-silence-frame))) "silence passes as it is")
  (check (nil? ((d 'dave-decrypt) dec frame)) "a plain frame does not open")
  (def other ((d 'make-dave-decryptor)))
  ((d 'dave-decryptor-transition) other ((d 'dave-key-ratchet) B "222"))
  (check (nil? ((d 'dave-decrypt) other ((d 'dave-encrypt) e frame))) "nor under another member's ratchet")
  (def t0 (os/clock :monotonic))
  (var good 0)
  (for i 0 1000 (when (= frame ((d 'dave-decrypt) dec ((d 'dave-encrypt) e frame))) (++ good)))
  (def us (* 1e6 (/ (- (os/clock :monotonic) t0) 1000)))
  (eprintf "    DAVE: %.1f µs to encrypt and decrypt one 60-octet frame" us)
  (check (= 1000 good) "a thousand frames in a row")
  (check (= :raised (try ((d 'dave-process-commit) A "\0\x01garbage") ([e] :raised))) "a commit that does not parse raises"))

# ------------------------------------------------------------ the live lane

(defn main-sock [] (last (discord :sockets)))
(defn posts [&opt channel]
  (filter |(and (= "POST" ($ :method)) (string/has-suffix? "/messages" ($ :path))
                (or (nil? channel) (= ($ :path) (string "/channels/" channel "/messages"))))
          (discord :requests)))
(defn post-saying [needle] (find |(string/find needle (get-in $ [:json "content"] "")) (posts)))
(defn vsock [] (last voice-sockets))
(defn text-op [s op] (filter |(= op ($ "op")) (s :text)))
(defn binary-op [s op] (filter |(= op ($ 0)) (s :binary)))

# The second member, user 42.
(def member ((d 'make-dave-session)))
(def secret-key (string/repeat "\x07" 32))
(var vseq 0)

(set on-voice-socket
     (fn [s]
       (voice-send-json s @{"op" 8 "d" @{"heartbeat_interval" 500 "v" 8}})
       (ev/go (fn []
                (var seen 0)
                (while (s :open)
                  (ev/sleep 0.01)
                  (while (< seen (length (s :text)))
                    (def f ((s :text) seen))
                    (++ seen)
                    (case (f "op")
                      0 (voice-send-json s @{"op" 2 "d" @{"ssrc" 1111 "ip" "127.0.0.1" "port" udp-port
                                                         "modes" @["aead_aes256_gcm_rtpsize"]}})
                      1 (do (voice-send-json s @{"op" 4 "d" @{"mode" "aead_aes256_gcm_rtpsize"
                                                             "secret_key" (array ;(string/bytes secret-key))
                                                             "dave_protocol_version" 1}})
                          (voice-send-json s @{"op" 11 "d" @{"user_ids" @["42"]}})
                          (voice-send-binary s (++ vseq) 25 external-sender))
                      3 (voice-send-json s @{"op" 6 "d" @{"t" (get-in f ["d" "t"])}})
                      nil)))))))

(var join-answer nil)
(deftest "/voice join: the main gateway seats the bot, the voice gateway identifies, the group forms"
  (check (wait-until |(get-in (d 'voice-channel-guilds) ["101"]) 10) "GUILD_CREATE said where the voice channels are")
  (set join-answer (with-dyns [:nck/command-source @{"user_id" "42" "channel_id" "100"}]
                     (cells/run-command "voice" "join" "s")))
  (check (string/find "joining <#101>" join-answer) join-answer)
  (check (= "101" (get-in voice-state-requests [0 "channel_id"])) "op 4 asked for the voice channel of whoever typed it")
  (check (wait-until |(and (vsock) (not (empty? (text-op (vsock) 0)))) 5) "the voice gateway was identified")
  (def id (get (first (text-op (vsock) 0)) "d"))
  (check (and (= "G1" (id "server_id")) (= "900" (id "user_id")) (= "VS1" (id "session_id")) (= "VT" (id "token")))
         "with the server, the bot, the session and the token")
  (check (string/find "GET /?v=8" (get (vsock) :request)) "gateway version 8")
  (check (wait-until |(not (empty? (text-op (vsock) 1))) 5) "IP discovery led to select protocol")
  (check (deep= @{"address" "127.0.0.1" "port" 40000 "mode" "aead_aes256_gcm_rtpsize"}
                (get-in (first (text-op (vsock) 1)) ["d" "data"])) "with the address Discord saw")
  (check (wait-until |(not (empty? (binary-op (vsock) 26))) 5) "the bot sent its key package")
  # 42 joins: the gateway adds it to the bot's pending group.
  ((d 'dave-init) member 1 "101" "42")
  ((d 'dave-set-external-sender) member external-sender)
  (def kp42 ((d 'dave-key-package) member))
  ((d 'dave-recognize) member "900")
  (voice-send-binary (vsock) (++ vseq) 27 (proposals-adding "101" kp42))
  (check (wait-until |(not (empty? (binary-op (vsock) 28))) 5) "the bot committed the proposals")
  (def [commit welcome] (split-commit-welcome (string/slice (first (binary-op (vsock) 28)) 1)))
  (check (not (empty? welcome)) "and welcomed 42")
  (check (= :ok (first ((d 'dave-process-welcome) member welcome))) "42 joins with the welcome")
  (voice-send-binary (vsock) (++ vseq) 29 (string "\0\x05" commit))
  (check (wait-until |(find |(= 5 (get-in $ ["d" "transition_id"])) (text-op (vsock) 23)) 5) "the bot is ready for transition 5")
  (voice-send-json (vsock) @{"op" 22 "d" @{"transition_id" 5}})
  (def lane (d 'voice-lane))
  (check (lane :mls-joined) "the bot holds its ratchet")
  (check (= ((d 'dave-epoch-authenticator) member) ((d 'dave-epoch-authenticator) (lane :dave))) "one epoch, the bot's and 42's")
  (check (string/find "end-to-end, DAVE v1" (cells/run-command "voice" "status" "s")) (cells/run-command "voice" "status" "s"))
  (voice-send-json (vsock) @{"op" 5 "d" @{"user_id" "42" "ssrc" 4242 "speaking" 1}}))

(var speech-frames nil)
(deftest "42 speaks: the transcript, the ask, the answer said back"
  (def dir (util/path-join home "speech"))
  (util/mkdirp dir)
  (set speech-frames ((d 'opus-audio-frames) (slurp ((k 'wav-to-ogg-opus) (wav 1) (util/path-join dir "ask.ogg")))))
  (array/push (provider :script) {:text "Four."})
  (def enc ((d 'make-dave-encryptor)))
  ((d 'dave-encryptor-set-ratchet) enc ((d 'dave-key-ratchet) member "42"))
  ((d 'dave-encryptor-passthrough) enc false)
  (check (wait-until |bot-address 5) "the bot's UDP address is known")
  (var counter 0)
  (eachp [i frame] speech-frames
    (net/send-to udp bot-address ((d 'voice-packet) secret-key (++ counter) i (* 960 i) 4242 ((d 'dave-encrypt) enc frame)))
    (ev/sleep 0.002))
  (def spoken-at (os/clock :monotonic))
  (def transcript (wait-until |(post-saying "🎙 <@42>: what is two plus two") 10))
  (def transcribed-at (os/clock :monotonic))
  (check transcript "the transcript is posted in the text room")
  (check (and transcript (= "/channels/100/messages" (transcript :path))) "in voice_text_channel_id")
  (def heard (find |(= "/v1/audio/transcriptions" ($ :path)) (audio :requests)))
  (check (and heard (string/find "OggS" (heard :body))) "the utterance reached the transcriber as Ogg Opus")
  (check (wait-until |(post-saying "Four.") 15) "the answer is posted in the room")
  (def answered-at (os/clock :monotonic))
  (def before (length rtp-in))
  (check (wait-until |(> (length rtp-in) before) 15) "the answer comes back as RTP")
  (def first-rtp (get-in rtp-in [before 0]))
  (check (wait-until |(find |(= 0 (get-in $ ["d" "speaking"])) (text-op (vsock) 5)) 15) "and speaking is taken back after it")
  (check (find |(= "/v1/audio/speech" ($ :path)) (audio :requests)) "synthesized by the speech API")
  (check (find |(= 1 (get-in $ ["d" "speaking"])) (text-op (vsock) 5)) "speaking announced")
  (def dec ((d 'make-dave-decryptor)))
  ((d 'dave-decryptor-transition) dec ((d 'dave-key-ratchet) member "900"))
  (def opened (seq [[_ p] :in (slice rtp-in before)
                    :let [frame ((d 'voice-packet-frame) secret-key p)]
                    :when frame
                    :let [opus ((d 'dave-decrypt) dec frame)]
                    :when opus] opus))
  (check (deep= @[1 1 0] (map |(get-in $ ["d" "speaking"]) (text-op (vsock) 5))) "one answer said once")
  (check (>= (length opened) 45) (string "42 opens the bot's frames with its ratchet: " (length opened)))
  (check (all |(= 1111 ((d 'rtp-ssrc) ($ 1))) (slice rtp-in before)) "under the bot's ssrc")
  (eprintf "    voice: last frame heard -> transcript posted %.0f ms (900 ms of it the silence that ends an utterance)"
           (* 1000 (- transcribed-at spoken-at)))
  (eprintf "    voice: answer posted -> first RTP frame of it said %.0f ms (synthesis, ffmpeg, DAVE)"
           (* 1000 (- first-rtp answered-at)))
  (eprintf "    voice: last frame heard -> first frame of the spoken answer %.0f ms" (* 1000 (- first-rtp spoken-at))))

(deftest "a commit that does not apply: op 31, and a new key package"
  (def packages (length (binary-op (vsock) 26)))
  (def stranger ((d 'make-dave-session)))
  ((d 'dave-init) stranger 1 "101" "43")
  (voice-send-binary (vsock) (++ vseq) 11 "")
  (voice-send-json (vsock) @{"op" 11 "d" @{"user_ids" @["43"]}})
  (ev/sleep 0.1)
  (voice-send-binary (vsock) (++ vseq) 27 (proposals-adding "101" ((d 'dave-key-package) stranger) 1))
  (voice-send-binary (vsock) (++ vseq) 29 (string "\0\x09" "\0\x01\0\x01broken"))
  (check (wait-until |(find |(= 9 (get-in $ ["d" "transition_id"])) (text-op (vsock) 31)) 5) "the gateway is told transition 9 failed")
  (check (wait-until |(> (length (binary-op (vsock) 26)) packages) 5) "and gets a new key package")
  (check (not ((d 'voice-lane) :mls-joined)) "the bot waits for the group again"))

(deftest "/voice's dialog and leave"
  (check (and ((k 'voice-verbs) "join") ((k 'voice-verbs) "notes")) "the voice channel's verbs are in the kit's one /voice")
  (check (string/find "talking through <#100>" (((k 'voice-status) :line) "discord-100")) "bare /voice leads with where the lane sits")
  (def text (cells/run-command "voice" "status" "s"))
  (check (string/find "Sitting in: /voice leave" text) text)
  (check (string/find "Hears with: /voice hears" text) "what it hears with")
  (check (string/find "whisper-1" (cells/run-command "voice" "hears" "s")) "the transcription server's models")
  (check (string/find "nova" (cells/run-command "voice" "speaks" "s")) "the speech server's voices")
  (def left (cells/run-command "voice" "leave" "s"))
  (check (string/find "leaving #Lounge" left) left)
  (check (wait-until |(and (= 2 (length voice-state-requests)) (nil? (get (last voice-state-requests) "channel_id"))) 5)
         (string/format "op 4 with a null channel leaves: %j" voice-state-requests))
  (check (nil? (d 'voice-lane)) "the lane is gone")
  (check (string/find "not in a voice channel" (cells/run-command "voice" "status" "s")) "and /voice says so"))

((discord :close))
((audio :close))
((provider :close))
(finish)
