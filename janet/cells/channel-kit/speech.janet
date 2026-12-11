# channel-kit/speech.janet -- an answer said out loud, and a recording
# heard: the speech and transcription sections, the hosted OpenAI-compatible
# clients for both, the local sherpa-onnx engine fetched from its pins,
# ffmpeg's Ogg Opus, and the voice message a room's answer carries.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (speech.lisp, transcribe.lisp,
# fetch.lisp; host.lisp: voice-reply-due-p, post-voice-reply,
# recording-text). The engines and the voice are fetched on the operator's
# word (install-speaker, install-transcriber), checked against the same
# pinned sha256 digests, and run as child processes, as upstream does; the
# hosted path is one HTTP request each.

# ------------------------------------------------------------ the sections

(defn speech-section
  "The speech section of the config as it is now, or nil when absent (the
  local engine at its defaults)."
  []
  (def s (config/get-in ["speech"]))
  (when (dictionary? s) s))

(defn transcription-section
  "The transcription section of the config as it is now, or nil."
  []
  (def s (config/get-in ["transcription"]))
  (when (dictionary? s) s))

(define-section ["speech"]
  {:guide "What a turn answers with, said out loud — the voice channels speak with; locally by default: channel_install_speaker fetches the engine and one voice once (about 95 MB) and the words never leave the machine; or name a hosted OpenAI-compatible API with base_url, model and its key — Groq https://api.groq.com/openai/v1 with canopylabs/orpheus-v1-english, OpenAI https://api.openai.com/v1 with gpt-4o-mini-tts"
   :fields [["enabled" :boolean :default true :doc "say an answer out loud where a surface can play it; false leaves the answer in text alone"]
            ["max_characters" :integer :default 1200 :doc "the longest answer spoken; a longer one is cut at a sentence and said with a note that the rest is in text"]
            ["speed_percent" :integer :default 100 :min 50 :doc "how fast the local voice speaks, as a percentage of its own pace"]
            ["base_url" :string :doc "an OpenAI-compatible API root ending in /v1; absent, the local voice speaks"]
            ["model" :string :doc "the model base_url serves"]
            ["voice" :string :doc "the voice base_url should use"]
            ["api_key_env" :env :doc "environment variable holding the API key"]
            ["api_key_file" :path :doc "file holding the API key"]]})

(define-section ["transcription"]
  {:guide "Voice messages and audio files the channels receive reach the lane as their transcript; locally by default: channel_install_transcriber fetches the engine and its model once (about 510 MB) and needs ffmpeg installed, and the audio never leaves the machine; or name a hosted OpenAI-compatible API with base_url, model and its key — Groq https://api.groq.com/openai/v1 with whisper-large-v3-turbo, OpenAI https://api.openai.com/v1 with gpt-4o-mini-transcribe"
   :fields [["enabled" :boolean :default true :doc "transcribe the audio a channel message carries; false leaves a note in its place"]
            ["max_seconds" :integer :default 300 :doc "the longest recording transcribed; a longer one leaves a note"]
            ["base_url" :string :doc "an OpenAI-compatible API root ending in /v1; absent, the local transcriber runs"]
            ["model" :string :doc "the model base_url serves"]
            ["api_key_env" :env :doc "environment variable holding the API key"]
            ["api_key_file" :path :doc "file holding the API key"]]})

(def speech-max-characters "The longest answer spoken when the section names no max_characters." 1200)
(def transcription-max-seconds "The longest recording transcribed when the section names no max_seconds." 300)
(def audio-max-bytes "The most bytes one recording may take: the ceiling hosted transcription APIs share." (* 25 1024 1024))
(def ask-recordings-taken "Recordings transcribed for one ask, the chatter's voice notes and its own together." 4)

(def voice-replies
  "What a room's answers carry besides their words, by the word that sets it
  (channels.<id>.voice_replies), with what it means."
  [["off" "answers here are words alone"]
   ["on" "an ask said in a voice message is answered in one too, below the words"]
   ["tts" "every answer here comes with a voice message too, below the words"]])

(def voice-waveform-points "How many bars a voice message draws: Discord's 256, an octet each." 256)

# ------------------------------------------------------------ child processes and files

(defn run-bounded
  "Run ARGV, at most SECONDS: {:code :out :err}, :code :timeout when it took
  too long (the process tree killed). ENV adds variables."
  [argv seconds &named env]
  (def opts @{:out :pipe :err :pipe})
  (def proc (if env
              (os/spawn argv :pe (merge-into opts (os/environ) env))
              (os/spawn argv :p opts)))
  (def out @"")
  (def err @"")
  (def done
    (try
      (ev/with-deadline seconds
        (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all err))
        (os/proc-wait proc))
      ([_] (util/kill-tree proc) (try (os/proc-wait proc) ([_] nil)) :timeout)))
  (try (os/proc-close proc) ([_] nil))
  {:code done :out (string out) :err (string err)})

(defn clip-text
  "TEXT cut to N code points, an ellipsis marking the cut."
  [text n]
  (def text (string text))
  (if (<= (code-point-count text) n) text (string (string/slice text 0 (code-point-offset text 0 n)) "…")))

(defn last-line
  "TEXT's last non-blank line, clipped -- the line a failing tool says why on."
  [text]
  (when-let [l (last (filter |(not (util/blank? $)) (string/split "\n" (or text ""))))]
    (clip-text (string/trim l) 200)))

(defn call-with-scratch-directory
  "F called with a fresh directory, removed however it returns."
  [f]
  (def dir (util/path-join (or (os/getenv "TMPDIR") "/tmp") (string "nodecode-speech-" (util/token 6))))
  (util/mkdirp dir)
  (defer (util/rm-rf dir) (f dir)))

(defn ffmpeg-present?
  "Whether ffmpeg runs here."
  []
  (truthy? (try (= 0 ((run-bounded ["ffmpeg" "-version"] 10) :code)) ([_] false))))

(defn machine-key
  "[PLATFORM ARCHITECTURE] of this machine as the pinned builds name them."
  []
  [(case (os/which) :linux :linux :macos :darwin (os/which))
   (case (os/arch) :x64 :x64 :aarch64 :arm64 :arm64 :arm64 (os/arch))])

(defn machine-build
  "The [ARCHIVE SHA256] of BUILDS ({[PLATFORM ARCH] [ARCHIVE SHA256]}) for
  this machine, or nil."
  [builds]
  (builds (machine-key)))

(defn installed-marker
  "The file install-pinned-archive writes once ARCHIVE is whole under DIR."
  [archive dir]
  (util/path-join dir (string archive ".installed")))

(defn archive-installed? [archive dir] (truthy? (os/stat (installed-marker archive dir))))

(defn download-file
  "URL's body written to PATH, streamed, following up to five redirects."
  [url path]
  (var at url)
  (label done
    (for _ 0 6
      (def resp (http/open {:method "GET" :url at}))
      (def status (resp :status))
      (if (and (<= 300 status 399) (get-in resp [:headers "location"]))
        (do ((resp :close)) (set at (get-in resp [:headers "location"])))
        (do
          (unless (<= 200 status 299) ((resp :close)) (errorf "%s answered HTTP %d" at status))
          (with [f (file/open path :wb)]
            (while (def piece ((resp :next))) (file/write f piece)))
          ((resp :close))
          (return done path))))
    (errorf "%s redirected too many times" url)))

(defn install-pinned-archive
  "ARCHIVE fetched from URL-FORMAT (one %s), checked against SHA256 and
  opened into DIR, unless its marker says it is there. True when this call
  installed it."
  [archive sha256 url-format dir]
  (unless (archive-installed? archive dir)
    (util/mkdirp dir)
    (def file (util/path-join dir (string archive ".tar.bz2")))
    (defer (try (os/rm file) ([_] nil))
      (download-file (string/format url-format archive) file)
      (def digest (util/hex (sys/sha256 (slurp file))))
      (unless (= (string/ascii-lower digest) (string/ascii-lower sha256))
        (errorf "%s arrived with sha256 %s, not the pinned %s: refused" archive digest sha256))
      (def r (run-bounded ["tar" "-xjf" file "-C" dir] 600))
      (unless (= 0 (r :code)) (errorf "unpacking %s failed: %s" archive (util/first-line (r :err))))
      (spit (installed-marker archive dir) (string sha256 "\n")))
    true))

# ------------------------------------------------------------ the local engines

(defn speaker-directory
  "Where install-speaker puts the local engine and its voice: the cache."
  []
  (util/path-join (paths/cache-dir) "speaker"))

(defn transcriber-directory
  "Where install-transcriber puts the local engine and its model: the cache."
  []
  (util/path-join (paths/cache-dir) "transcriber"))

(def speaker-engines
  "The sherpa-onnx build to speak with, per machine: the shared-library
  release carrying sherpa-onnx-offline-tts (about 28 MB)."
  {[:linux :x64] ["sherpa-onnx-v1.13.8-linux-x64-shared" "c0bdb7907d3a74bba1d55d22bf4d9fa75586cf1530614ebe88a27b9118e015c4"]
   [:linux :arm64] ["sherpa-onnx-v1.13.8-linux-aarch64-shared-cpu" "4e3734f82bc1379fd91f219f5869c7e9d03b7a4f7561907d8abca4849c51a789"]
   [:darwin :arm64] ["sherpa-onnx-v1.13.8-osx-arm64-shared" "b10e5c7e2c30ea03de9c442655d14860d9edc475c6251d58a8f5f06e913a1d56"]
   [:darwin :x64] ["sherpa-onnx-v1.13.8-osx-x64-shared" "54aad64acee9d2d596535a6080d6f22602a720af5460e1d50461b1e1b06bee40"]})

(def speaker-voice
  "The voice that speaks by default: Piper's en_US lessac medium for sherpa-onnx (67 MB, MIT)."
  ["vits-piper-en_US-lessac-medium" "9e3febfacf0abf4270172d2958bcec246032b7e88efc2720840cc80c93de334e"])

(def speaker-voice-url "https://github.com/k2-fsa/sherpa-onnx/releases/download/tts-models/%s.tar.bz2")

(def transcriber-engines
  "The sherpa-onnx build with the offline recognizer, per machine (18-28 MB)."
  {[:linux :x64] ["sherpa-onnx-v1.13.8-linux-x64-shared-no-tts" "d0f96c8b65c6cd0974fada22737e337de81bc8cd2abbec2e39caf358b1eec5fc"]
   [:linux :arm64] ["sherpa-onnx-v1.13.8-linux-aarch64-shared-cpu" "4e3734f82bc1379fd91f219f5869c7e9d03b7a4f7561907d8abca4849c51a789"]
   [:darwin :arm64] ["sherpa-onnx-v1.13.8-osx-arm64-shared-no-tts" "91b96512c4fa1960f8a9ed5360a6c8dda53a4b5015d0590244f14086a234557a"]
   [:darwin :x64] ["sherpa-onnx-v1.13.8-osx-x64-shared-no-tts" "03fd4cffd98b239d74b9253c270ff637661adb4d51a5a6c9e1f7486e48306db3"]})

(def transcriber-engine-url "https://github.com/k2-fsa/sherpa-onnx/releases/download/v1.13.8/%s.tar.bz2")

(def transcriber-model
  "The model: NVIDIA Parakeet TDT 0.6B v3 exported int8 for sherpa-onnx (487 MB)."
  ["sherpa-onnx-nemo-parakeet-tdt-0.6b-v3-int8" "5793d0fd397c5778d2cf2126994d58e9d56b1be7c04d13c7a15bb1b4eafb16bf"])

(def transcriber-model-url "https://github.com/k2-fsa/sherpa-onnx/releases/download/asr-models/%s.tar.bz2")

(defn local-speaker
  "[BINARY VOICE-DIR LIBRARY-DIR] of the local speaker, or nil while any part is missing."
  []
  (def dir (speaker-directory))
  (def engine (get (machine-build speaker-engines) 0))
  (def voice (speaker-voice 0))
  (when (and engine (archive-installed? engine dir) (archive-installed? voice dir))
    [(util/path-join dir engine "bin" "sherpa-onnx-offline-tts") (util/path-join dir voice)
     (util/path-join dir engine "lib")]))

(defn install-speaker
  "Fetch the local speaker -- the sherpa-onnx engine built for this machine
  and one Piper voice, each checked against its pinned digest -- once."
  []
  (def build (machine-build speaker-engines))
  (unless build
    (errorf "no local speaker is built for %s %s: name a hosted one with speech.base_url" ;(map string (machine-key))))
  (def dir (speaker-directory))
  (install-pinned-archive (build 0) (build 1) transcriber-engine-url dir)
  (install-pinned-archive (speaker-voice 0) (speaker-voice 1) speaker-voice-url dir)
  (string "the local speaker is installed under " dir ": Piper's en_US lessac medium voice (MIT) run by sherpa-onnx (Apache-2.0)"))

(defn local-transcriber
  "[BINARY MODEL-DIR] of the local transcriber, or nil while any part is missing."
  []
  (def dir (transcriber-directory))
  (def engine (get (machine-build transcriber-engines) 0))
  (def model (transcriber-model 0))
  (when (and engine (archive-installed? engine dir) (archive-installed? model dir))
    [(util/path-join dir engine "bin" "sherpa-onnx-offline") (util/path-join dir model)]))

(defn install-transcriber
  "Fetch the local transcriber -- the engine for this machine and the
  Parakeet model, each checked against its pinned digest -- once."
  []
  (def build (machine-build transcriber-engines))
  (unless build
    (errorf "no local transcriber is built for %s %s: name a hosted one with transcription.base_url"
            ;(map string (machine-key))))
  (def dir (transcriber-directory))
  (install-pinned-archive (build 0) (build 1) transcriber-engine-url dir)
  (install-pinned-archive (transcriber-model 0) (transcriber-model 1) transcriber-model-url dir)
  (string "the local transcriber is installed under " dir ": NVIDIA Parakeet TDT 0.6B v3 (CC-BY-4.0) run by sherpa-onnx (Apache-2.0)"))

# ------------------------------------------------------------ what is worth saying

(defn speakable-text
  "TEXT with the marks that are for eyes taken out: a fenced block (open to
  the end when unclosed) read as its name, a line's heading hashes,
  backticks, underscores, and asterisks unless the text ends on one."
  [text]
  (def grammar
    ~{:fence (/ (* "```" (any (if-not "```" 1)) (+ "```" -1)) "(code) ")
      :heading (/ (* (+ (> -1 "\n") (not (> -1 1))) "#" (any (set "# "))) "")
      :tick (/ "`" "")
      :under (/ "_" "")
      :star (/ (* "*" (not -1)) "")
      :main (% (any (+ :fence :heading :tick :under :star (<- 1))))})
  (string/trim (first (peg/match grammar text)) " \n\t"))

(defn spoken-text
  "[SAID CUT]: TEXT as a voice should read it, cut past MAX-CHARACTERS at
  the last sentence that fits."
  [text max-characters]
  (def clean (speakable-text text))
  (if (<= (code-point-count clean) max-characters)
    [clean false]
    (let [window (string/slice clean 0 (code-point-offset clean 0 max-characters))
          cut (last (seq [i :range [0 (length window)] :when (index-of (window i) [46 33 63 10])] i))]
      [(string/trimr (if (and cut (> cut 80)) (string/slice window 0 (+ cut 1)) window) " \n") true])))

(defn audio-container
  "The container OCTETS open as -- ogg wav flac mp3 aac mp4 webm -- sniffed
  from the bytes, never the platform's word; nil for anything else."
  [octets]
  (defn at [offset & bytes]
    (and (>= (length octets) (+ offset (length bytes)))
         (all |(= ($ 1) (octets (+ offset ($ 0)))) (pairs bytes))))
  (cond (at 0 0x4F 0x67 0x67 0x53) "ogg"
        (and (at 0 0x52 0x49 0x46 0x46) (at 8 0x57 0x41 0x56 0x45)) "wav"
        (at 0 0x66 0x4C 0x61 0x43) "flac"
        (at 0 0x49 0x44 0x33) "mp3"
        (and (>= (length octets) 2) (= 0xFF (octets 0)) (= 0xE0 (band 0xE0 (octets 1))))
        (if (zero? (band 0x06 (octets 1))) "aac" "mp3")
        (at 4 0x66 0x74 0x79 0x70) "mp4"
        (at 0 0x1A 0x45 0xDF 0xA3) "webm"))

(defn duration-text
  "SECONDS as a person reads a recording's length: 5.5s under a minute,
  1:05 past it; nil for nil."
  [seconds]
  (when (number? seconds)
    (if (< seconds 60)
      (string/format "%.1fs" seconds)
      (let [r (math/round seconds)] (string/format "%d:%02d" (div r 60) (% r 60))))))

# ------------------------------------------------------------ speaking

(defn- section-secret
  "SECTION's api_key when it names one, else nil."
  [section]
  (when (or (config-string section "api_key_env") (config-string section "api_key_file"))
    (resolve-channel-secret section "api_key")))

(defn synthesize-over-http
  "TEXT as the WAV the OpenAI-compatible API at SECTION's base_url speaks."
  [section text]
  (def base (string/trimr (config-string section "base_url" "") "/"))
  (def model (or (config-string section "model") (error "speech.base_url is set but speech.model names no model")))
  (def voice (config-string section "voice" "alloy"))
  (def key (section-secret section))
  (def r (http-request {:method "POST" :url (string base "/audio/speech") :timeout 180
                        :headers (merge {"Content-Type" "application/json"}
                                        (if key {"Authorization" (string "Bearer " key)} {}))
                        :body (json/encode @{"model" model "input" text "voice" voice "response_format" "wav"})}))
  (when (>= (r :status) 400)
    (errorf "%s refused the words: %d %s" base (r :status) (clip-text (string (r :body)) 200)))
  (unless (= "wav" (audio-container (r :body)))
    (errorf "%s answered %d bytes that are not audio" base (length (r :body))))
  (r :body))

(defn synthesize-locally
  "TEXT as WAV octets, spoken by the installed local voice at SPEED."
  [text speed]
  (def speaker (local-speaker))
  (unless speaker
    (error "no speaker is installed: channel_install_speaker fetches the local one once (about 95 MB), or speech.base_url names a hosted one"))
  (def [binary voice library] speaker)
  (call-with-scratch-directory
    (fn [dir]
      (def wave (util/path-join dir "speech.wav"))
      (def r (run-bounded [binary (string "--vits-model=" (util/path-join voice "en_US-lessac-medium.onnx"))
                           (string "--vits-tokens=" (util/path-join voice "tokens.txt"))
                           (string "--vits-data-dir=" (util/path-join voice "espeak-ng-data"))
                           (string/format "--speed=%.2f" speed) "--num-threads=2"
                           (string "--output-filename=" wave) text]
                          120 :env {"LD_LIBRARY_PATH" library "DYLD_LIBRARY_PATH" library}))
      (unless (and (= 0 (r :code)) (os/stat wave))
        (errorf "the local speaker %s" (if (= :timeout (r :code)) "took too long"
                                         (string "failed" (if-let [l (last-line (r :err))] (string ": " l) "")))))
      (slurp wave))))

(defn speech-enabled?
  "Whether an answer may be spoken at all: an absent section is on."
  [&opt section]
  (def section (or section (speech-section)))
  (or (nil? section) (config-boolean section "enabled" true)))

(defn synthesize-speech
  "[WAV SAID CUT]: TEXT spoken, the words that were, and whether the rest
  was left in text."
  [text &opt section]
  (def section (or section (speech-section)))
  (unless (speech-enabled? section) (error "speech is turned off (speech.enabled)"))
  (def words (string/trim (or text "")))
  (when (empty? words) (error "there is nothing to say"))
  (def [said cut] (spoken-text words (config-integer section "max_characters" speech-max-characters)))
  (when (empty? said) (error "the answer has no words a voice can read"))
  [(if (and section (config-string section "base_url"))
     (synthesize-over-http section said)
     (synthesize-locally said (/ (config-integer section "speed_percent" 100 :min 50) 100)))
   said cut])

(defn wav-shape
  "[SECONDS WAVEFORM] of WAV octets: how long they play, and 256 octets
  each how loud its stretch is, the loudest 255. Not 16-bit PCM draws flat."
  [octets]
  (defn u16 [at] (bor (octets at) (blshift (octets (+ at 1)) 8)))
  (defn u32 [at] (+ (u16 at) (* 65536 (u16 (+ at 2)))))
  (var rate 0) (var channels 1) (var bits 0) (var data 0) (var end 0)
  (var at 12)
  (label scan
    (while (<= (+ at 8) (length octets))
      (def id (string/slice octets at (+ at 4)))
      (def size (u32 (+ at 4)))
      (cond (= id "fmt ") (do (set channels (max 1 (u16 (+ at 10)))) (set rate (u32 (+ at 12))) (set bits (u16 (+ at 22))))
            (= id "data") (do (set data (+ at 8)) (set end (min (length octets) (+ at 8 size))) (return scan)))
      (+= at (+ 8 size (band size 1)))))
  (def block (* channels (max 1 (div bits 8))))
  (def frames (max 0 (div (- end data) block)))
  (def loudness (array/new-filled voice-waveform-points 0))
  (when (and (= bits 16) (pos? frames))
    (for point 0 voice-waveform-points
      (def from (div (* point frames) voice-waveform-points))
      (def to (max (+ from 1) (div (* (+ point 1) frames) voice-waveform-points)))
      (var total 0) (var counted 0)
      (for frame from (min to frames)
        (def s (u16 (+ data (* frame block))))
        (+= total (math/abs (if (>= s 32768) (- s 65536) s)))
        (++ counted))
      (put loudness point (/ total (max 1 counted)))))
  (def peak (max 0 ;loudness))
  [(if (pos? rate) (/ frames rate) 0)
   (string/from-bytes ;(map |(if (pos? peak) (math/round (/ (* 255 $) peak)) 0) loudness))])

(defn wav-to-ogg-opus
  "WAV octets encoded as an Ogg Opus file at TARGET: 48 kHz, CHANNELS
  channels, 20 ms frames. TARGET."
  [wav target &opt channels]
  (unless (ffmpeg-present?) (error "ffmpeg is not installed, and a spoken answer is encoded with it"))
  (def source (string (string/slice target 0 (or (last (string/find-all "/" target)) 0)) "/speech.wav"))
  (spit source wav)
  (def r (run-bounded ["ffmpeg" "-nostdin" "-hide_banner" "-loglevel" "error" "-i" source
                       "-ac" (string (or channels 2)) "-ar" "48000" "-c:a" "libopus" "-b:a" "64k"
                       "-frame_duration" "20" "-application" "voip" "-y" target] 120))
  (unless (and (= 0 (r :code)) (os/stat target))
    (errorf "the answer did not encode as Opus: %s" (util/first-line (r :err))))
  target)

(defn voice-message
  "[PATH SECONDS WAVEFORM CUT]: TEXT said as a voice message in DIR."
  [text dir]
  (def [wav _ cut] (synthesize-speech text))
  (def [seconds waveform] (wav-shape wav))
  [(wav-to-ogg-opus wav (util/path-join dir "voice-message.ogg") 1) seconds waveform cut])

(defn voice-reply-due?
  "Whether an answer carries a voice message too, in a room whose voice
  replies are MODE, to an ask said VOICE (:note for a voice message)."
  [mode voice]
  (and (not= voice :channel) (or (= mode "tts") (and (= mode "on") (= voice :note)))))

# ------------------------------------------------------------ hearing

(defn transcription-refusal
  "Why a recording SECONDS long (nil when unknown) is not transcribed here,
  before anything is fetched -- or nil."
  [seconds &opt section]
  (def section (or section (transcription-section)))
  (def cap (config-integer section "max_seconds" transcription-max-seconds))
  (cond (not (config-boolean section "enabled" true)) "transcription is off here (transcription.enabled is false)"
        (and (number? seconds) (> seconds cap))
        (string (duration-text seconds) " long, over the " (duration-text cap) " cap (transcription.max_seconds)")))

(defn transcribe-over-http
  "OCTETS, a CONTAINER recording, as the text the OpenAI-compatible API at
  SECTION's base_url reads: one multipart POST to /audio/transcriptions.
  The key never reaches a refusal."
  [section octets container]
  (def base (string/trimr (config-string section "base_url") "/"))
  (def model (or (config-string section "model")
                 (config-error "transcription.model is required beside base_url: the model the API serves")))
  (def key (section-secret section))
  (def [body content-type] (multipart-encode [["model" model] ["response_format" "json"]
                                              ["file" @{:filename (string "audio." container) :content octets
                                                        :type "application/octet-stream"}]]))
  (def r (http-request {:method "POST" :url (string base "/audio/transcriptions") :timeout 120 :body body
                        :headers (merge {"Content-Type" content-type}
                                        (if key {"Authorization" (string "Bearer " key)} {}))}))
  (when (>= (r :status) 400)
    (errorf "%s answered HTTP %d%s" base (r :status)
            (if (util/blank? (r :body)) "" (string ": " (clip-text (util/first-line (r :body)) 200)))))
  (def text (get (try (json/decode (r :body)) ([_] nil)) "text"))
  (unless (string? text) (errorf "%s answered without a transcript" base))
  (string/trim text))

(defn sherpa-transcript
  "The text the offline recognizer printed: the \"text\" member of the JSON
  object on a line of its own."
  [output]
  (or (some |(when (string/has-prefix? "{" $)
               (string/trim (or (get (try (json/decode $) ([_] nil)) "text") "")))
            (string/split "\n" (or output "")))
      (error "the local transcriber printed no transcript")))

(defn transcribe-locally
  "[TEXT SECONDS]: OCTETS, a CONTAINER recording, decoded by ffmpeg and read
  by the local transcriber."
  [octets container max-seconds]
  (def found (local-transcriber))
  (unless found
    (error "no transcriber is installed: channel_install_transcriber fetches the local one once (about 510 MB), or transcription.base_url names a hosted one"))
  (def [binary model] found)
  (call-with-scratch-directory
    (fn [dir]
      (def source (util/path-join dir (string "audio." container)))
      (def wave (util/path-join dir "audio.wav"))
      (spit source octets)
      (unless (ffmpeg-present?) (error "ffmpeg is not installed, and the local transcriber decodes with it"))
      (def d (run-bounded ["ffmpeg" "-nostdin" "-hide_banner" "-loglevel" "error" "-i" source
                           "-t" (string (+ 1 max-seconds)) "-vn" "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le" "-y" wave] 120))
      (unless (and (= 0 (d :code)) (os/stat wave))
        (errorf "its bytes do not decode as audio%s" (if-let [l (last-line (d :err))] (string ": " l) "")))
      (def seconds (/ (max 0 (- (os/stat wave :size) 44)) 32000))
      (when (> seconds max-seconds)
        (errorf "longer than the %s cap (transcription.max_seconds)" (duration-text max-seconds)))
      (defn mf [name] (util/path-join model name))
      (def r (run-bounded [binary (string "--encoder=" (mf "encoder.int8.onnx")) (string "--decoder=" (mf "decoder.int8.onnx"))
                           (string "--joiner=" (mf "joiner.int8.onnx")) (string "--tokens=" (mf "tokens.txt"))
                           "--model-type=nemo_transducer" "--num-threads=4" wave]
                          (+ 60 (math/ceil seconds))))
      (unless (= 0 (r :code))
        (errorf "the local transcriber %s" (if (= :timeout (r :code)) "took too long"
                                             (string "failed" (if-let [l (last-line (r :err))] (string ": " l) "")))))
      [(sherpa-transcript (r :out)) seconds])))

(defn transcribe-audio
  "[TEXT SECONDS]: OCTETS, a recording in CONTAINER, as the words it says
  (\"\" when it holds none) and its length when known."
  [octets container &named seconds]
  (def section (transcription-section))
  (when-let [refusal (transcription-refusal seconds section)] (error refusal))
  (when (> (length octets) audio-max-bytes)
    (errorf "%s bytes, over the %s-byte ceiling one recording may take"
            (image/commas (length octets)) (image/commas audio-max-bytes)))
  (if (config-string section "base_url")
    [(transcribe-over-http section octets container) seconds]
    (transcribe-locally octets container (config-integer section "max_seconds" transcription-max-seconds))))

(defn recording-text
  "The text a recording leaves in the prompt: its transcript under an
  [Audio #INDEX, length, transcribed] mark, or the note saying why none.
  NAME the file's name, OCTETS its bytes, DECLARED its declared seconds."
  [name octets index &opt declared]
  (try
    (do
      (def container (or (audio-container octets) (error "its bytes are no audio file this reads")))
      (def [text seconds] (transcribe-audio octets container :seconds (when (number? declared) declared)))
      (def len (duration-text (or seconds declared)))
      (def text (room-line text))
      (if (not (empty? text))
        (string "[Audio #" index (if len (string ", " len) "") ", transcribed] \"" text "\"")
        (string "[Audio #" index (if len (string ", " len) "") ", transcribed: no speech heard]")))
    ([e] (string "[the recording " (if name (string "\"" name "\" ") "") "could not be transcribed: " e "]"))))
