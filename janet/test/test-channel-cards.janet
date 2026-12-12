# test-channel-cards.janet -- a turn's card and its controls, and every
# press the kit answers, on Telegram against a loopback Bot API: the card
# drawn as a rich message with Stop and Details inside it, a press relayed
# from callback_query and answered with answerCallbackQuery, a refused
# command's Ask for access and the request's Make operator, a reaction
# read as room chatter, a forum topic per ask and closing it, files riding
# an answer, the press vocabulary itself (tokens kept in the store), and
# what a turn hands its answer: files, choices, tables drawn as pictures;
# a voice note heard through a loopback transcription API and an answer
# said back through a loopback speech API, encoded by ffmpeg.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /test/mock)
(import /test/channel-mock)

(def home (scratch-home "channel-cards"))
(os/setenv "XDG_CACHE_HOME" (util/path-join home "cache"))
(def provider (mock/start @[]))
(def token "123456:SECRET-token-value")
(def token-file (util/path-join home "tg-token"))
(spit token-file token)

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
  (for i 0 frames (u16 (band (math/floor (* (* 8000 (/ i frames)) (math/sin (/ (* i 2 math/pi 440) 16000)))) 0xFFFF)))
  (string b))

(def audio
  (channel-mock/start
    (fn [req]
      (case (req :path)
        "/v1/audio/speech" [200 (wav 0.5) {"content-type" "audio/wav"}]
        "/v1/audio/transcriptions" [200 @{"text" " hello from a voice note "}]
        [404 @{"error" "no"}]))))

(def updates @[])
(var next-id 1000)
(def tg
  (channel-mock/start
    (fn [req]
      (def path (req :path))
      (cond
        (string/has-suffix? "/getMe" path) [200 @{"ok" true "result" @{"id" 777 "username" "nodecode_bot" "is_bot" true}}]
        (string/has-suffix? "/getUpdates" path)
        (do (def out (array/slice updates))
          (array/clear updates)
          (when (empty? out) (ev/sleep 0.05))
          [200 @{"ok" true "result" out}])
        (string/has-suffix? "/getFile" path) [200 @{"ok" true "result" @{"file_path" "voice/file_1.oga"}}]
        (string/has-prefix? "/file/" path) [200 (string "OggS" (string/repeat "\0" 60))]
        (string/has-suffix? "/createForumTopic" path) [200 @{"ok" true "result" @{"message_thread_id" 555 "name" "x"}}]
        (or (string/has-suffix? "/sendRichMessage" path) (string/has-suffix? "/sendPhoto" path)
            (string/has-suffix? "/sendDocument" path) (string/has-suffix? "/sendVoice" path))
        [200 @{"ok" true "result" @{"message_id" (++ next-id)}}]
        [200 @{"ok" true "result" true}]))))

(defn section [& extra]
  (merge {"token_file" token-file "allowed_users" ["42" "99"] "owner" ["42"] "api_base" (tg :url)
          "get_updates_timeout_seconds" 0 "poll_interval_ms" 25 "status_update_ms" 250}
         (table ;extra)))

(mock-config home (provider :url) "anthropic" {"channels" {"telegram" (section)}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

(def kit (do (cells/install "channel-telegram") (get-in cells/state [:cells "channel-kit" :env])))
(def tgenv (get-in cells/state [:cells "channel-telegram" :env]))
(defn k [sym] (get-in kit [sym :value] (get-in kit [sym :ref 0])))
(defn t [sym] (get-in tgenv [sym :value] (get-in tgenv [sym :ref 0])))

(defn message [id text &named from chat chat-type thread forum]
  (def m @{"message_id" id "text" text "date" (math/floor (os/time))
           "chat" @{"id" (or chat 42) "type" (or chat-type "private")}
           "from" @{"id" (or from 42) "username" (if (= from 99) "bob" "ada") "is_bot" false}})
  (when forum (put-in m ["chat" "is_forum"] true))
  (when thread (put m "message_thread_id" thread))
  m)

(var update-id 1)
(defn push-update [u] (array/push updates (merge-into @{"update_id" (++ update-id)} u)))
(defn deliver [msg] (push-update @{"message" msg}))
(defn press [data &named message-id from chat thread]
  (def msg @{"message_id" message-id "chat" @{"id" (or chat 42) "type" "private"}})
  (when thread (put msg "message_thread_id" thread))
  (push-update @{"callback_query" @{"id" (string "q" (++ update-id)) "data" data
                                     "from" @{"id" (or from 42) "username" (if (= from 99) "bob" "ada")}
                                     "message" msg}}))

(defmacro check-error
  "Check that FORM raises an error whose text carries WORDS."
  [words form]
  ~(check (string/find ,words (try (do ,form "no error") ([e] (string e)))) ,(string "refused: " words)))

(defn sends [] (channel-mock/calls tg "/sendRichMessage"))
(defn acks [] (channel-mock/calls tg "/answerCallbackQuery"))
(defn html-of [req] (get-in req [:json "rich_message" "html"] ""))
(defn md-of [req] (get-in req [:json "rich_message" "markdown"] ""))

(deftest "the lane runs"
  (check (wait-until |(string/find "telegram: running, connected" (cells/run-command "channels" "" "s")) 5)))

(deftest "the press vocabulary: tokens kept in the store, controls drawn as a keyboard"
  (def tok ((k 'press-token) "/models anthropic" :tab "providers" :page 2))
  (check (string/has-prefix? "nck:p:" tok))
  (check (= 18 (length tok)) "a 12-hex digest")
  (check (= tok ((k 'press-token) "/models anthropic" :tab "providers" :page 2)) "the same press is the same id")
  (table/clear (k 'presses))
  (check (= "/models anthropic" ((k 'said-line) tok)) "read back from the store after the memory is gone")
  (check (nil? ((k 'said-line) "nck:p:ffffffffffff")) "a press this home never made says nothing")
  (def markup ((t 'controls-markup) [["Stop" "nck:stop:s1" :danger]
                                     [["A" "a"] ["B" "b" :primary] ["C" "c" :secondary true]]
                                     [:menu "pick" [["One" "o1" "first" true] ["Two" "o2"]]]
                                     ["Long" (string/repeat "x" 65)]]))
  (def rows (markup "inline_keyboard"))
  (check (= "danger" (get-in rows [0 0 "style"])) "Stop is red")
  (check (= 2 (length (rows 1))) "a disabled button is left out")
  (check (= "✓ One · first" (get-in rows [2 0 "text"])) "a menu's current option is checked")
  (check (= 4 (length rows)) "data past 64 bytes is no button")
  (check (empty? (((t 'controls-markup) :clear) "inline_keyboard")) ":clear takes them away")
  (def [cap rest] ((t 'clip-caption) (string (string/repeat "word " 300) "end") 1024))
  (check (<= (length cap) 1024))
  (check (string/has-suffix? "word" cap) "cut at a space")
  (check (string/has-suffix? "end" rest))
  (def [c2 r2] ((t 'clip-caption) (string/repeat "😀" 600) 1024))
  (check (= 512 (/ (length c2) 4)) "an astral character costs two units")
  (check (= "" (((t 'clip-caption) "short" 1024) 1)) "a short caption keeps everything"))

(deftest "a working turn's card carries Stop, and the press stops it"
  (array/push (provider :script) {:tools [{:name "eval" :input {"form" "(ev/sleep 20) 1"}}]})
  (deliver (message 21 "run the long thing"))
  (check (wait-until |(find |(string/find "nck:stop:" (html-of $)) (sends)) 10) "the card is posted with Stop")
  (def card (find |(string/find "nck:stop:" (html-of $)) (sends)))
  (check (string/find "style=\"danger\"" (html-of card)) "drawn red")
  (check (string/find "Working · " (html-of card)) "the pill says it works")
  (check (string/find "nck:details:" (html-of card)) "and Details beside it")
  (check (get-in card [:json "rich_message" "skip_entity_detection"]))
  (def sid (get (peg/match ~(* (thru "nck:stop:") (<- (to "\""))) (html-of card)) 0))
  # Someone else's press moves nothing.
  (press (string "nck:stop:" sid) :message-id 1001 :from 99)
  (ev/sleep 0.4)
  (check (not (find |(string/find "Stopped" (html-of $)) (channel-mock/calls tg "/editMessageText"))) "bob may not stop ada's turn")
  (press (string "nck:stop:" sid) :message-id 1001)
  (check (wait-until |(find |(string/find "Stopped at" (html-of $)) (channel-mock/calls tg "/editMessageText")) 10)
         "the card settles stopped")
  (def settled (find |(string/find "Stopped at" (html-of $)) (channel-mock/calls tg "/editMessageText")))
  (check (not (string/find "nck:stop:" (html-of settled))) "a settled card has no Stop")
  (check (string/find "nck:details:" (html-of settled)) "it keeps Details")
  (check (wait-until |(>= (length (acks)) 2) 5) "both presses answered")
  # Details on the settled card answers the presser alone.
  (def card-id (string (get-in settled [:json "message_id"])))
  (press (string "nck:details:" sid) :message-id (scan-number card-id))
  (check (wait-until |(find |(string/find "Steps" (get-in $ [:json "text"] "")) (acks)) 5) "the details, as an alert")
  (check (= true (get-in (find |(string/find "Steps" (get-in $ [:json "text"] "")) (acks)) [:json "show_alert"])))
  (press (string "nck:details:" sid) :message-id (scan-number card-id) :from 99)
  (check (wait-until |(find |(string/find "Details are for the person who asked" (get-in $ [:json "text"] "")) (acks)) 5))
  (press (string "nck:step:" sid ":1") :message-id (scan-number card-id))
  (check (wait-until |(find |(string/find "1. " (get-in $ [:json "text"] "")) (acks)) 5) "a step's Output press")
  (press "nck:bogus" :message-id 5)
  (check (wait-until |(find |(= "This button is out of date: run the command again." (get-in $ [:json "text"])) (acks)) 5)))

(deftest "a refused command offers Ask for access, and an operator grants it"
  (deliver (message 31 "/models" :from 99 :chat 99))
  (check (wait-until |(find |(string/find "nck:access:models" (json/encode (get-in $ [:json "reply_markup"] ""))) (sends)) 5)
         "the refusal carries Ask for access")
  (press "nck:access:models" :message-id 7 :from 99 :chat 99)
  (check (wait-until |(find |(string/find "nck:grant:99" (json/encode (get-in $ [:json "reply_markup"] ""))) (sends)) 5)
         "the request posts with Make operator")
  (check (wait-until |(find |(string/find "Asked: the room's operators" (get-in $ [:json "text"] "")) (acks)) 5))
  (press "nck:access:models" :message-id 7 :from 99 :chat 99)
  (check (wait-until |(find |(string/find "Already asked" (get-in $ [:json "text"] "")) (acks)) 5) "once in ten minutes")
  (press "nck:grant:99" :message-id 8 :from 99 :chat 99)
  (check (wait-until |(find |(string/find "Only the room's operators can make" (get-in $ [:json "text"] "")) (acks)) 5))
  (press "nck:grant:99" :message-id 8)
  (check (wait-until |(find |(string/find "Made an operator (2 now). Saved as channels.telegram.owner." (get-in $ [:json "text"] "")) (acks)) 5))
  (check (deep= @["42" "99"] (array ;(config/get-in ["channels" "telegram" "owner"]))) "kept in the config")
  (check (wait-until |(find |(string/find "you're now one of this room's operators" (md-of $)) (sends)) 5)))

(deftest "a reaction on the bot's message is a line the next ask reads"
  (array/push (provider :script) {:text "first answer"})
  (deliver (message 41 "say something"))
  (check (wait-until |(find |(string/find "first answer" (md-of $)) (sends)) 10))
  (def answer-id (get-in (find |(string/find "first answer" (md-of $)) (sends)) [:json "chat_id"]))
  (def posted next-id)
  (push-update @{"message_reaction" @{"chat" @{"id" 42 "type" "private"} "message_id" posted
                                      "user" @{"id" 42 "username" "ada"} "date" (math/floor (os/time))
                                      "old_reaction" @[] "new_reaction" @[@{"type" "emoji" "emoji" "🔥"}]}})
  (ev/sleep 0.5)
  (array/push (provider :script) {:text "second answer"})
  (deliver (message 42 "and now?"))
  (check (wait-until |(find |(string/find "second answer" (md-of $)) (sends)) 10))
  (check (string/find "reacted 🔥" (json/encode ((last (provider :requests)) :json))) "the reaction reached the prompt"))

(deftest "answer files, choices and tables ride the answer"
  (def notes (util/path-join home "notes.txt"))
  (spit notes "the notes")
  (array/push (provider :script) {:tools [{:name "channel_answer_file" :input {"path" notes}}]})
  (array/push (provider :script)
              {:text "Here it is:\n\n| name | count |\n|---|---:|\n| pea | 12 |\n| bean | 3 |\n\nDone."})
  (def groups (length (channel-mock/calls tg "/sendMediaGroup")))
  (deliver (message 61 "count the beans"))
  (check (wait-until |(> (length (channel-mock/calls tg "/sendMediaGroup")) groups) 10) "the answer posts as one media group")
  (def group (last (channel-mock/calls tg "/sendMediaGroup")))
  (def media (json/decode (channel-mock/part group "media")))
  (check (= 2 (length media)) "the handed file and the table's picture")
  (check (= "notes.txt" (get (channel-mock/part group "file0") :filename)))
  (check (string/has-prefix? "\x89PNG" (get (channel-mock/part group "file1") :content)) "the table drawn as a PNG")
  (def caption (get-in media [0 "caption"]))
  (check (string/find "Here it is:" caption))
  (check (string/find "Done." caption))
  (check (not (string/find "|" caption)) "the pipe rows are gone from the words")
  (array/push (provider :script) {:tools [{:name "channel_answer_choices" :input {"labels" ["Yes" "No"]}}]})
  (array/push (provider :script) {:text "Ship it?"})
  (deliver (message 62 "ready?"))
  (check (wait-until |(find |(string/find "Ship it?" (md-of $)) (sends)) 10))
  (def asked (find |(string/find "Ship it?" (md-of $)) (sends)))
  (def row (get-in asked [:json "reply_markup" "inline_keyboard" 0]))
  (check (= ["Yes" "No"] (tuple ;(map |($ "text") row))) "the choices as one row of buttons")
  (check (= "Yes" ((k 'said-line) (get-in row [0 "callback_data"]))) "a press says its label")
  (check-error "names no platform" ((k 'answer-file) notes))
  (check-error "no lane answers" ((k 'answer-file) notes :platform "telegram" :channel "nowhere"))
  (check-error "2 to 5 distinct labels" ((k 'answer-choices-hand) ["one"] :platform "telegram" :channel "42"))
  (def [files refusals] ((k 'riding-answer-files) [notes notes "/nonexistent/x"]))
  (check (= 1 (length files)) "a file handed twice rides once")
  (check (= :gone (get-in refusals [0 1])))
  (check (= "is gone or names no file" (get-in refusals [0 2]))))

(deftest "tables: read, drawn, kept where the platform draws them, fenced when too big"
  (def text "a\n\n| x | y |\n| :- | -: |\n| 1 | 2 |\n\nb\n```\n| no | table |\n|---|---|\n```")
  (def blocks ((k 'answer-table-blocks) text))
  (check (= 1 (length blocks)) "a table inside a fence is code")
  (check (deep= @[@["x" "y"] @["1" "2"]] ((blocks 0) 2)))
  (def png ((k 'table-png) [["name" "n"] ["pea" "12"]]))
  (def px ((get-in kit ['image/png-pixels :value] (fn [_] nil)) png))
  (check (string/has-prefix? "\x89PNG" png))
  # The faces upstream's Pillow draws with: a Greek, Cyrillic, box-drawing
  # table measures as table-png.py measures it (Pillow drew this one 404 x
  # 220), and its letters are their own glyphs, not the missing-glyph box.
  (def wide ((k 'table-png) [["Name" "Ελληνικά" "Сумма"] ["café ✓" "αβγ → δ" "€1,200"]
                             ["┌─┐ box" "日本" "12%"] ["plain" "x" "3"]]))
  (def decoded ((get-in kit ['image/png-pixels :value]) wide))
  (check (= [404 220] [(decoded :width) (decoded :height)]) (string "drawn " (decoded :width) "x" (decoded :height)))
  (def regular ((k 'face) :regular))
  (def notdef ((k 'glyph-bitmap) regular 0x10FFFD 24 0))
  (each cp [0x3B1 0x416 0x2500 0xE9 0x20AC]
    (check (not (deep= (notdef :alpha) (((k 'glyph-bitmap) regular cp 24 0) :alpha))) (string "U+" cp " has a glyph")))
  (check (deep= (notdef :alpha) (((k 'glyph-bitmap) regular 0x65E5 24 0) :alpha)) "a CJK character draws the box, as upstream's")
  (check (= 9.640625 ((k 'text-length) regular "a" 16)) "advances in 1/64 pixel, as Pillow's getlength")
  (def [kept none] ((k 'answer-tables-as-images) text {:rows 100 :columns 20 :characters 10000}))
  (check (= text kept) "Slack draws it itself")
  (check (nil? none))
  (def [fenced _] ((k 'answer-tables-as-images) (string "| a |\n|---|\n| " (string/repeat "x" 201) " |")))
  (check (string/has-prefix? "```" fenced) "a cell past the cap falls back to a fence")
  (def [alone pics] ((k 'answer-tables-as-images) "| a |\n|---|\n| 1 |"))
  (check (= "*(table attached)*" alone))
  (check (= 1 (length pics)))
  (each p pics (os/rm p)))

(deftest "voice: a voice note is heard, and answered in one too"
  (config/set-in! ["speech"] @{"base_url" (string (audio :url) "/v1") "model" "tts-1"})
  (config/set-in! ["transcription"] @{"base_url" (string (audio :url) "/v1") "model" "whisper-1"})
  (config/set-in! ["channels" "telegram" "voice_replies"] "on")
  (cells/reload-cell "channel-telegram")
  (check (wait-until |(string/find "telegram: running" (cells/run-command "channels" "" "s")) 5))
  (array/push (provider :script) {:text "Heard you. **Loud** and clear."})
  (def m (message 71 nil))
  (put m "text" nil)
  (put m "voice" @{"file_id" "v1" "file_unique_id" "u1" "duration" 3 "mime_type" "audio/ogg" "file_size" 64})
  (deliver m)
  (check (wait-until |(not (empty? (channel-mock/calls tg "/sendVoice"))) 20) "the answer's voice message")
  (def prompt (json/encode ((last (provider :requests)) :json)))
  (check (string/find `[Audio #1, 3.0s, transcribed] \"hello from a voice note\"` prompt) "the transcript reached the prompt")
  (def heard (find |(= "/v1/audio/transcriptions" ($ :path)) (audio :requests)))
  (check (= "whisper-1" (channel-mock/part heard "model")))
  (check (string/has-prefix? "OggS" (get (channel-mock/part heard "file") :content)) "the recording's bytes went up")
  (def said (find |(= "/v1/audio/speech" ($ :path)) (audio :requests)))
  (check (= "Heard you. Loud and clear." (get-in said [:json "input"])) "the words, marks taken out")
  (check (= "wav" (get-in said [:json "response_format"])))
  (def voice (last (channel-mock/calls tg "/sendVoice")))
  (check (string/has-prefix? "OggS" (get (channel-mock/part voice "voice") :content)) "encoded as Ogg Opus")
  (check (= "1" (channel-mock/part voice "duration")) "half a second, rounded up")
  (check (find |(string/find "Heard you." (md-of $)) (sends)) "the words posted first")
  # An ask typed in words, in a room whose replies are on, is answered in words.
  (def voices (length (channel-mock/calls tg "/sendVoice")))
  (array/push (provider :script) {:text "just words"})
  (deliver (message 72 "typed"))
  (check (wait-until |(find |(string/find "just words" (md-of $)) (sends)) 10))
  (ev/sleep 0.3)
  (check (= voices (length (channel-mock/calls tg "/sendVoice"))) "no voice for a typed ask")
  (config/set-in! ["channels" "telegram" "voice_replies"] "off")
  (config/set-in! ["transcription" "enabled"] false)
  (cells/reload-cell "channel-telegram")
  (check (wait-until |(string/find "telegram: running" (cells/run-command "channels" "" "s")) 5))
  (array/push (provider :script) {:text "noted"})
  (def m2 (message 73 nil))
  (put m2 "text" nil)
  (put m2 "voice" @{"file_id" "v2" "file_unique_id" "u2" "duration" 4 "mime_type" "audio/ogg"})
  (deliver m2)
  (check (wait-until |(find |(string/find "noted" (md-of $)) (sends)) 10))
  (check (string/find "could not be transcribed: transcription is off here (transcription.enabled is false)"
                      (json/encode ((last (provider :requests)) :json))))
  (config/set-in! ["transcription" "enabled"] true))

(deftest "voice: the words a voice reads, a recording's shape and container"
  (check (= "Title\n(code) and bold text" ((k 'speakable-text) "# Title\n```janet\n(x)\n```and **bold** `text`")))
  (def [said cut] ((k 'spoken-text) (string (string/repeat "A sentence that runs on. " 10) "tail") 120))
  (check cut)
  (check (string/has-suffix? "on." said) "cut at a sentence")
  (def [seconds waveform] ((k 'wav-shape) (wav 1)))
  (check (= 1 seconds))
  (check (= 256 (length waveform)))
  (check (= 255 (max ;(string/bytes waveform))) "the loudest stretch is 255")
  (check (= "wav" ((k 'audio-container) (wav 0.1))))
  (check (= "ogg" ((k 'audio-container) "OggS....")))
  (check (nil? ((k 'audio-container) "hello")))
  (check (= "5.5s" ((k 'duration-text) 5.5)))
  (check (= "1:05" ((k 'duration-text) 65)))
  (check (= "6:40 long, over the 5:00 cap (transcription.max_seconds)" ((k 'transcription-refusal) 400 @{})))
  (check ((k 'voice-reply-due?) "tts" nil))
  (check (not ((k 'voice-reply-due?) "on" nil)))
  (check ((k 'voice-reply-due?) "on" :note)))

(deftest "a forum group opens a topic per ask, and Close puts it away"
  (config/set-in! ["channels" "telegram"] (section "allowed_chats" ["-100"] "require_mention" false))
  (cells/reload-cell "channel-telegram")
  (check (wait-until |(string/find "telegram: running" (cells/run-command "channels" "" "s")) 5))
  (array/push (provider :script) {:text "topic answer"})
  (deliver (message 51 "plan the release please" :chat -100 :chat-type "supergroup" :forum true))
  (check (wait-until |(find |(string/find "topic answer" (md-of $)) (sends)) 10) "answered")
  (def topic (first (channel-mock/calls tg "/createForumTopic")))
  (check topic "a topic was opened")
  (check (= "plan the release please" (get-in topic [:json "name"])) "named from the ask's first words")
  (def answer (find |(string/find "topic answer" (md-of $)) (sends)))
  (check (= 555 (get-in answer [:json "message_thread_id"])) "the answer lands in the topic")
  (check (= -100 (scan-number (string (get-in answer [:json "chat_id"])))) "in the group")
  (press "nck:close:42" :chat -100 :thread 555 :message-id 9 :from 99)
  (check (wait-until |(find |(string/find "Only the person who asked" (get-in $ [:json "text"] "")) (acks)) 5))
  (press "nck:close:42" :chat -100 :thread 555 :message-id 9)
  (check (wait-until |(find |(= 555 (get-in $ [:json "message_thread_id"])) (channel-mock/calls tg "/closeForumTopic")) 5)
         "the topic is closed")
  (check (wait-until |(find |(string/find "the topic is locked" (get-in $ [:json "text"] "")) (acks)) 5)))

(deftest "files ride an answer: a photo with its caption, the rest after"
  (def host ((k 'hosts) "telegram"))
  (def png (string "\x89PNG\r\n\x1a\n" (string/repeat "\0" 40)))
  (def [ok] ((k 'host-post) host @{:channel-id "42"} (string/repeat "long words " 200)
                             :files [@{:name "chart.png" :content png :type "image/png"}]))
  (check ok)
  (def photo (last (channel-mock/calls tg "/sendPhoto")))
  (check photo "sent as a photo, by its bytes")
  (check (= png (get (channel-mock/part photo "photo") :content)) "the bytes ride as form data")
  (check (<= (length (channel-mock/part photo "caption")) 1024) "the caption fits")
  (check (= "42" (channel-mock/part photo "chat_id")))
  (def [ok2] ((k 'host-post) host @{:channel-id "42"} "two files"
                              :files [@{:name "a.txt" :content "aaa"} @{:name "b.txt" :content "bbb"}]))
  (check ok2)
  (def group (last (channel-mock/calls tg "/sendMediaGroup")))
  (check (= "document" (get-in (json/decode (channel-mock/part group "media")) [0 "type"])) "documents, as one group")
  (check (= "two files" (get-in (json/decode (channel-mock/part group "media")) [0 "caption"]))))

((tg :close))
((audio :close))
((provider :close))
(finish)
