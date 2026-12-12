# channel-discord/voice.janet -- Discord voice, everything of it that is pure.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (voice.lisp). The twin of
# gateway.janet one layer down: the voice gateway's payloads, the RTP
# packet, the transport cipher, the Ogg container an utterance is handed to
# the transcriber in, and the rule that says when someone has stopped
# talking. No I/O and no fibers: voicelap.janet owns the sockets and the
# session, dave.janet the end-to-end encryption.
#
#   - The voice endpoint's PORT is load-bearing. VOICE_SERVER_UPDATE
#     answers a voice endpoint and the port varies by server (443, 2087,
#     8443). Dialing the host on 443 regardless is answered with close
#     4006, "Session is no longer valid", which reads like a stale session
#     and is not one.
#   - max_dave_protocol_version 0 is closed with 4017. There is no
#     presence-only mode left to fall back to.
#   - Binary frames are [seq uint16 BE][opcode uint8][payload] coming in and
#     [opcode uint8][payload] going out.
#   - Discord forms no MLS group while the bot is alone in the channel. No
#     second member, no proposals, no ratchet, and so no media in either
#     direction. That is normal and not a fault.
#   - Under an -rtpsize mode the unencrypted head is 12 octets plus four per
#     CSRC plus four more for the extension preamble when the extension bit
#     is set; that head is the AAD. The 32-bit nonce is the packet's last
#     four octets and the GCM IV is those four big-endian followed by eight
#     zeros. The extension BODY is inside the ciphertext, so it is skipped
#     after decryption, not before.

# ------------------------------------------------------------ the voice gateway's opcodes

(def voice-op-identify 0)
(def voice-op-select-protocol 1)
(def voice-op-ready 2)
(def voice-op-heartbeat 3)
(def voice-op-session-description 4)
(def voice-op-speaking 5)
(def voice-op-hello 8)
(def voice-op-clients-connect 11)
(def voice-op-client-disconnect 13)
(def voice-op-dave-prepare-transition 21)
(def voice-op-dave-execute-transition 22)
(def voice-op-dave-transition-ready 23)
(def voice-op-dave-prepare-epoch 24)
(def voice-op-dave-external-sender 25)
(def voice-op-dave-key-package 26)
(def voice-op-dave-proposals 27)
(def voice-op-dave-commit-welcome 28)
(def voice-op-dave-announce-commit 29)
(def voice-op-dave-welcome 30)
(def voice-op-dave-invalid-commit-welcome 31)

(def voice-transport-mode
  "The transport cipher asked for at Select Protocol: Discord offers this and
  aead_xchacha20_poly1305_rtpsize; AES-256-GCM is the one OpenSSL carries."
  "aead_aes256_gcm_rtpsize")

(defn voice-identify-payload
  "Op 0: who this connection is, and that it speaks DAVE."
  [guild-id user-id session-id token]
  @{"op" voice-op-identify
    "d" @{"server_id" guild-id "user_id" user-id "session_id" session-id "token" token
          "max_dave_protocol_version" dave-protocol-version}})

(defn voice-select-protocol-payload
  "Op 1: where IP discovery says we are, and the transport cipher."
  [address port]
  @{"op" voice-op-select-protocol
    "d" @{"protocol" "udp" "data" @{"address" address "port" port "mode" voice-transport-mode}}})

(defn voice-heartbeat-payload
  "Op 3, acknowledging the last binary SEQUENCE seen (-1 for none)."
  [sequence]
  @{"op" voice-op-heartbeat "d" @{"t" (os/time) "seq_ack" (if (nil? sequence) -1 sequence)}})

(defn voice-speaking-payload
  "Op 5: SSRC starts (true) or stops speaking."
  [ssrc speaking]
  @{"op" voice-op-speaking "d" @{"speaking" (if speaking 1 0) "delay" 0 "ssrc" ssrc}})

(defn voice-transition-ready-payload
  "Op 23: this member is ready for TRANSITION-ID."
  [transition-id]
  @{"op" voice-op-dave-transition-ready "d" @{"transition_id" transition-id}})

(defn voice-invalid-commit-welcome-payload
  "Op 31: the commit or welcome of TRANSITION-ID did not apply here."
  [transition-id]
  @{"op" voice-op-dave-invalid-commit-welcome "d" @{"transition_id" transition-id}})

(defn voice-state-payload
  "The main gateway's op 4. A nil CHANNEL-ID leaves the voice channel -- the
  one way out, and the one that clears the voice state Discord keeps."
  [guild-id channel-id]
  @{"op" 4 "d" @{"guild_id" guild-id "channel_id" (if (nil? channel-id) :null channel-id)
                 "self_mute" false "self_deaf" false}})

(defn voice-endpoint-parts
  "[HOST PORT] of a VOICE_SERVER_UPDATE endpoint: 443 when it names none."
  [endpoint]
  (if-let [colon (last (string/find-all ":" endpoint))]
    [(string/slice endpoint 0 colon) (or (scan-number (string/slice endpoint (inc colon))) 443)]
    [endpoint 443]))

# ------------------------------------------------------------ binary frames

(defn voice-binary-parts
  "[SEQUENCE OPCODE BODY] of a gateway-to-client binary frame, or nil."
  [payload]
  (when (>= (length payload) 3)
    [(+ (* 256 (payload 0)) (payload 1)) (payload 2) (string/slice payload 3)]))

(defn voice-binary-frame
  "A client-to-gateway binary frame: the opcode octet, then BODY."
  [opcode body]
  (string (string/from-bytes opcode) body))

(defn transition-and-rest
  "[TRANSITION-ID REST] of a welcome or announce-commit body."
  [body]
  [(+ (* 256 (body 0)) (body 1)) (string/slice body 2)])

# ------------------------------------------------------------ big-endian octets

(defn be-octets
  "N as COUNT big-endian octets."
  [n count]
  (string/from-bytes ;(seq [i :down [(dec count) -1]] (mod (math/floor (/ n (math/pow 256 i))) 256))))

(defn be-integer
  "The COUNT big-endian octets of S at AT as an integer."
  [s at count]
  (var v 0)
  (for i at (+ at count) (set v (+ (* v 256) (s i))))
  v)

(defn- le-octets [n count]
  (string/from-bytes ;(seq [i :range [0 count]] (mod (math/floor (/ n (math/pow 256 i))) 256))))

# ------------------------------------------------------------ IP discovery

(def ip-discovery-length 74)

(defn ip-discovery-packet
  "The type 0x1 request: two octets of type, two of length, the ssrc, then
  room for the address and port the server writes back."
  [ssrc]
  (string "\0\x01\0\x46" (be-octets ssrc 4) (string/repeat "\0" 66)))

(defn ip-discovery-answer
  "[ADDRESS PORT] out of a type 0x2 answer, or nil when it is not one."
  [packet]
  (when (and (>= (length packet) ip-discovery-length) (= 2 (packet 1)))
    (def end (or (find-index zero? (string/slice packet 8 72)) 64))
    [(string/slice packet 8 (+ 8 end)) (be-integer packet 72 2)]))

# ------------------------------------------------------------ the RTP packet

(def rtp-version-flag 0x80)
(def rtp-payload-type 0x78)
(def opus-frame-samples "48 kHz for 20 ms: the frame size Discord speaks in." 960)

(defn rtp-audio?
  "Whether PACKET looks like an Opus RTP packet rather than RTCP or a
  keepalive. Anything else is dropped without a word."
  [packet]
  (and (> (length packet) 16)
       (= rtp-version-flag (band (packet 0) 0xc0))
       (= rtp-payload-type (packet 1))))

(defn rtp-head-length
  "The unencrypted head under an -rtpsize mode, which is also the AAD."
  [packet]
  (+ 12 (* 4 (band (packet 0) 0x0f)) (if (pos? (band (packet 0) 0x10)) 4 0)))

(defn rtp-extension-octets
  "How many octets of extension body ride inside the ciphertext: the
  preamble's second half word, after the head and its CSRCs, counts words."
  [packet]
  (if (pos? (band (packet 0) 0x10))
    (* 4 (be-integer packet (+ 14 (* 4 (band (packet 0) 0x0f))) 2))
    0))

(defn rtp-ssrc "The ssrc of PACKET." [packet] (be-integer packet 8 4))

(defn rtp-header
  "The 12-octet RTP header of one Opus frame."
  [sequence timestamp ssrc]
  (string (string/from-bytes rtp-version-flag rtp-payload-type) (be-octets sequence 2)
          (be-octets timestamp 4) (be-octets ssrc 4)))

# ------------------------------------------------------------ the transport cipher

(defn- transport-iv [counter-octets] (string counter-octets (string/repeat "\0" 8)))

(defn transport-seal
  "PLAINTEXT under AES-256-GCM with KEY, AAD taken in, the IV the nonce
  COUNTER's four big-endian octets then eight zeros: ciphertext, then its
  16-octet tag."
  [key counter aad plaintext]
  (string (sys/aead-seal :aes-256-gcm key (transport-iv (be-octets counter 4)) aad plaintext)))

(defn transport-open
  "The plaintext under SEALED, or nil when the tag does not verify."
  [key counter-octets aad sealed]
  (when (>= (length sealed) 16)
    (when-let [plain (sys/aead-open :aes-256-gcm key (transport-iv counter-octets) aad sealed)] (string plain))))

(defn voice-packet
  "One wire packet: the RTP header, FRAME sealed under it, and the nonce."
  [key counter sequence timestamp ssrc frame]
  (def header (rtp-header sequence timestamp ssrc))
  (string header (transport-seal key counter header frame) (be-octets counter 4)))

(defn voice-packet-frame
  "The media frame inside PACKET -- transport-opened, extension body stepped
  over, still DAVE-encrypted -- or nil when it is not ours to read."
  [key packet]
  (when (rtp-audio? packet)
    (def size (length packet))
    (def head (rtp-head-length packet))
    (when (<= (+ head 4 16) size)
      (when-let [plain (transport-open key (string/slice packet (- size 4)) (string/slice packet 0 head)
                                       (string/slice packet head (- size 4)))]
        (def skip (rtp-extension-octets packet))
        (if (<= skip (length plain)) (string/slice plain skip) plain)))))

# ------------------------------------------------------------ Ogg Opus
# An utterance reaches the transcriber as a file, and the transcriber sniffs
# the container. A container is framing, not a codec: wrapping the Opus
# frames Discord already sent into Ogg pages needs no Opus implementation.

(defn- bxor-u32 [a b]
  (+ (* 65536 (bxor (math/floor (/ a 65536)) (math/floor (/ b 65536))))
     (bxor (mod a 65536) (mod b 65536))))

(def- ogg-crc-table
  (seq [index :range [0 256]]
    (var r (* index 16777216))
    (for _ 0 8
      (set r (if (>= r 2147483648)
               (mod (bxor-u32 (mod (* r 2) 4294967296) 0x04c11db7) 4294967296)
               (mod (* r 2) 4294967296))))
    r))

(defn ogg-crc
  "Ogg's CRC-32 of OCTETS: the plain polynomial, no reflection, no final xor."
  [octets]
  (var crc 0)
  (each octet octets
    (set crc (bxor-u32 (mod (* crc 256) 4294967296)
                       (ogg-crc-table (bxor (mod (math/floor (/ crc 16777216)) 256) octet)))))
  crc)

(defn- ogg-page [serial sequence granule packets flags]
  # Lacing: a packet is as many 255s as fit, then what is left, 0 included.
  (def segments @"")
  (each packet packets
    (buffer/push segments (string/repeat "\xff" (div (length packet) 255)))
    (buffer/push-byte segments (mod (length packet) 255)))
  (def body (string ;packets))
  (def head (string "OggS" (string/from-bytes 0 flags) (le-octets granule 8) (le-octets serial 4)
                    (le-octets sequence 4) "\0\0\0\0" (string/from-bytes (length segments)) segments))
  (def crc (ogg-crc (string head body)))
  (string (string/slice head 0 22) (le-octets crc 4) (string/slice head 26) body))

(defn- opus-head [channels]
  (string "OpusHead" (string/from-bytes 1 channels) (le-octets 312 2) (le-octets 48000 4) "\0\0" "\0"))

(defn- opus-tags [] (string "OpusTags" (le-octets 8 4) "nodecode" (le-octets 0 4)))

(def ogg-packets-per-page 20)

(defn ogg-opus-file
  "FRAMES, Opus packets in the order they were spoken, as the octets of an
  Ogg Opus file."
  [frames &opt channels]
  (def serial 0x4e4f4445)
  (def out @"")
  (buffer/push out (ogg-page serial 0 0 [(opus-head (or channels 2))] 0x02))
  (buffer/push out (ogg-page serial 1 0 [(opus-tags)] 0))
  (var granule 0)
  (var sequence 2)
  (var at 0)
  (while (< at (length frames))
    (def batch (slice frames at (min (length frames) (+ at ogg-packets-per-page))))
    (+= granule (* opus-frame-samples (length batch)))
    (+= at ogg-packets-per-page)
    (buffer/push out (ogg-page serial sequence granule batch (if (< at (length frames)) 0 0x04)))
    (++ sequence))
  (string out))

(defn ogg-packets
  "Every packet in an Ogg stream, in order: how a WAV turned into Ogg Opus
  by ffmpeg becomes frames to play."
  [octets]
  (def packets @[])
  (var offset 0)
  (while (and (<= (+ offset 27) (length octets)) (= "OggS" (string/slice octets offset (+ offset 4))))
    (def count (octets (+ offset 26)))
    (def table (string/slice octets (+ offset 27) (+ offset 27 count)))
    (def body (+ offset 27 count))
    (var cursor body)
    (var run 0)
    (each segment table
      (+= run segment)
      (when (< segment 255)
        (array/push packets (string/slice octets cursor (+ cursor run)))
        (+= cursor run)
        (set run 0)))
    (set offset (+ body (sum table))))
  packets)

(defn opus-audio-frames
  "The Opus frames of an Ogg Opus file, its two header packets dropped."
  [octets]
  (filter |(not (and (>= (length $) 8) (index-of (string/slice $ 0 8) ["OpusHead" "OpusTags"])))
          (ogg-packets octets)))

# ------------------------------------------------------------ when somebody has stopped talking

(def utterance-silence-ms
  "How long a speaker must be quiet before what they said is one ask: short
  enough that a sentence does not wait, long enough to sit through the pause
  in the middle of a thought."
  900)

(def utterance-minimum-ms "Shorter than this is a cough, a door, a keyboard: no ask is opened." 400)

(def barge-in-ms
  "How long somebody must keep talking before they take the floor back. A
  cough, a keyboard, a breath or a door is a frame or two and must not cut
  an answer in half; a person who wants the floor keeps going past this."
  400)

(def utterance-maximum-ms
  "The longest single utterance: past it the words so far are one ask and
  the rest begins another."
  60000)

(defn opus-silence? "Whether FRAME is the Opus silence frame." [frame] (= frame opus-silence-frame))

(defn make-utterance
  "What USER-ID has said since they last fell quiet: no frames yet, the
  clock at NOW-MS."
  [user-id now-ms]
  @{:user-id user-id :frames @[] :count 0 :last-ms now-ms})

(defn utterance-milliseconds "How long UTTERANCE runs." [u] (* 20 (u :count)))

(defn utterance-note-frame
  "FRAME added to UTTERANCE. A silence frame carries no words and is not
  kept: the quiet is measured from the last frame that did."
  [u frame now-ms]
  (unless (opus-silence? frame)
    (array/push (u :frames) frame)
    (put u :count (inc (u :count)))
    (put u :last-ms now-ms))
  u)

(defn utterance-complete?
  "Whether UTTERANCE is a finished thought: quiet long enough, or so long
  that it must be cut."
  [u now-ms]
  (and (pos? (u :count))
       (or (>= (- now-ms (u :last-ms)) utterance-silence-ms)
           (>= (utterance-milliseconds u) utterance-maximum-ms))))

(defn utterance-stale?
  "Whether UTTERANCE has sat open without one word in it long enough to be
  no utterance at all -- the shape a lane that stopped decrypting leaves."
  [u now-ms]
  (and (zero? (u :count)) (>= (- now-ms (u :last-ms)) utterance-silence-ms)))

(defn utterance-worth-hearing? "Whether UTTERANCE is long enough to be an ask." [u]
  (>= (utterance-milliseconds u) utterance-minimum-ms))

(defn utterance-recording "UTTERANCE as Ogg Opus octets, ready for the transcriber." [u]
  (ogg-opus-file (u :frames)))
