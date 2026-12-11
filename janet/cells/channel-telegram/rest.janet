# channel-telegram/rest.janet -- the Bot API as request plans, rich
# Markdown, the executor that speaks Telegram's envelope.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-telegram (rest.lisp). Every call is a
# plan the kit's executor runs against <api_base>/bot<token>; the token is
# redacted, as bot<token> and bare, from every failure, and failure copy
# names the audit label, never the URL. A turn's card is one rich message
# drawn as HTML (card-html), its controls inline buttons inside it; any
# other message's controls ride as an inline keyboard (controls-markup); a
# file goes as sendPhoto, sendVoice or sendDocument by what its bytes say,
# several as one media group, the answer's words its caption and the rest
# after it; a forum group's topic is the thread an ask opens.

(use-cell "channel-kit")
(use-organ "util")
(use-organ "json")

(def telegram-api-base "https://api.telegram.org")
(def telegram-message-text-limit
  "Characters per message when an answer is split: half of a rich message's 32768."
  16384)
(def telegram-caption-limit
  "UTF-16 code units a media message's caption holds, an astral character costing two."
  1024)

(defn- utf16-units [cp] (if (> cp 0xffff) 2 1))

(defn- decode-code-points
  "TEXT as [[byte-offset code-point] ...]."
  [text]
  (def out @[])
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def b (text i))
    (def [len init] (cond (< b 0x80) [1 b] (= 0xC0 (band b 0xE0)) [2 (band b 0x1F)]
                          (= 0xE0 (band b 0xF0)) [3 (band b 0x0F)] (= 0xF0 (band b 0xF8)) [4 (band b 0x07)] [1 b]))
    (var cp init)
    (for k 1 len (when (< (+ i k) n) (set cp (bor (blshift cp 6) (band (text (+ i k)) 0x3F)))))
    (array/push out [i cp])
    (+= i len))
  out)

(defn clip-caption
  "[CAPTION REST]: the longest head of TEXT that fits LIMIT UTF-16 code
  units, cut back to its last line break, else its last space, when one
  falls in the half it keeps, and the words it left; both trimmed."
  [text limit]
  (def cps (decode-code-points text))
  (var units 0)
  (var cut 0)
  (var cut-byte 0)
  (var stop false)
  (each [at cp] cps
    (unless stop
      (if (<= (+ units (utf16-units cp)) limit)
        (do (+= units (utf16-units cp)) (++ cut)
          (set cut-byte (if (< cut (length cps)) ((cps cut) 0) (length text))))
        (set stop true))))
  (if (>= cut (length cps))
    [text ""]
    (let [floor-byte ((cps (div cut 2)) 0)
          window (string/slice text floor-byte cut-byte)
          nl (last (string/find-all "\n" window))
          sp (last (string/find-all " " window))
          brk (cond nl (+ floor-byte nl) sp (+ floor-byte sp))
          at (or brk cut-byte)]
      [(string/trimr (string/slice text 0 at) " \t")
       (string/triml (string/slice text at) " \t\n")])))

(defn number-string
  "Telegram ids arrive as JSON numbers; the wire shape wants strings."
  [v]
  (cond (and (string? v) (not (empty? v))) v
        (and (number? v) (= v (math/floor v))) (string/format "%d" v)))

(defn- int-or [s] (or (and (string? s) (scan-number s)) s))

(defn target-body [target]
  (def body @{"chat_id" (target :channel-id)})
  (when-let [thread (target :thread-id)] (put body "message_thread_id" (int-or thread)))
  body)

(defn reply-parameters
  "REPLY-TO as reply_parameters: allow_sending_without_reply, so an ask
  deleted meanwhile still gets its answer."
  [reply-to]
  @{"message_id" (int-or reply-to) "allow_sending_without_reply" true})

(defn message-body [target message-id]
  @{"chat_id" (target :channel-id) "message_id" (int-or message-id)})

(defn upload-parts
  "The form-data parts an upload leads with, in order: TARGET's chat, the
  topic it names, CAPTION when it says anything, and REPLY-TO as
  reply_parameters."
  [target reply-to &opt caption]
  @[["chat_id" (target :channel-id)]
    ;(if (target :thread-id) [["message_thread_id" (string (target :thread-id))]] [])
    ;(if (and (string? caption) (not (util/blank? caption))) [["caption" caption]] [])
    ;(if (and reply-to (not (empty? (string reply-to)))) [["reply_parameters" (json/encode (reply-parameters reply-to))]] [])])

(defn bot-plan
  "The POST of BODY to the Bot API method PATH: 5xx and 429 retried when
  RETRY, LABEL naming it in audits and failure copy."
  [path body timeout-seconds retry label]
  (rest-plan "POST" path label retry timeout-seconds body))

# ------------------------------------------------------------ rich Markdown

(defn- blank-line? [line] (all |(or (= $ 32) (= $ 9)) line))

(defn- fence-run
  "[CHAR LENGTH BARE] of the run of three or more ` or ~ that starts LINE, or nil."
  [line]
  (def start (find-index |(not (or (= $ 32) (= $ 9))) line))
  (when (and start (or (= 96 (line start)) (= 126 (line start))))
    (def c (line start))
    (var end start)
    (while (and (< end (length line)) (= c (line end))) (++ end))
    (when (and (>= (- end start) 3)
               (not (and (= c 96) (string/find "`" line end))))
      [c (- end start) (blank-line? (string/slice line end))])))

(defn- table-rule? [line]
  (truthy? (and (string/find "|" line)
                (peg/match ~(* (any (set " \t")) (? "|") (any (set " \t")) (? ":") (some "-") (? ":") (any (set " \t"))
                               (any (* "|" (any (set " \t")) (? ":") (some "-") (? ":") (any (set " \t"))))
                               (? "|") (any (set " \t")) -1)
                           line))))

(defn- code-span-end [line start len]
  (var at (string/find "`" line start))
  (var found nil)
  (while (and at (nil? found))
    (var end at)
    (while (and (< end (length line)) (= 96 (line end))) (++ end))
    (if (= (- end at) len) (set found end) (set at (string/find "`" line end))))
  found)

(defn markdown-line
  "LINE outside its code spans: < spelled as an entity, and the ! of ![ and
  a leading # that opens no heading escaped."
  [line]
  (def size (length line))
  (def lead (find-index |(not (or (= $ 32) (= $ 9))) line))
  (def out @"")
  (var at 0)
  (while (< at size)
    (def c (line at))
    (def after (when (< (inc at) size) (line (inc at))))
    (if (= c 96)
      (let [run (do (var r at) (while (and (< r size) (= 96 (line r))) (++ r)) r)
            end (or (code-span-end line run (- run at)) run)]
        (buffer/push out (string/slice line at end))
        (set at end))
      (do
        (cond (= c 60) (buffer/push out "&lt;")
              (do (when (or (and (= c 33) (= after 91))
                            (and (= c 35) (= at lead) after (not (index-of after [35 32 9]))))
                    (buffer/push out "\\"))
                (buffer/push-byte out c)))
        (++ at))))
  (string out))

(defn rich-markdown
  "TEXT, markdown as a chat platform draws it, as Telegram's rich Markdown."
  [text]
  (def lines (string/split "\n" text))
  (def out @"")
  (var fence nil)
  (eachp [i line] lines
    (def next (get lines (inc i)))
    (unless (zero? i) (buffer/push out "\n"))
    (def run (fence-run line))
    (cond
      fence (do (buffer/push out line)
              (when (and run (= (run 0) (fence 0)) (>= (run 1) (fence 1)) (run 2)) (set fence nil)))
      run (do (buffer/push out line) (set fence [(run 0) (run 1)]))
      (do
        (when (and next (string/find "|" line) (table-rule? next) (pos? i) (not (blank-line? (lines (dec i)))))
          (buffer/push out "\n"))
        (buffer/push out (markdown-line line))
        (when (and next (not (blank-line? line)) (not (blank-line? next)))
          (buffer/push out "  ")))))
  (string out))

(defn typing-plan
  "sendChatAction typing: Telegram shows it for about five seconds."
  [target &named timeout-seconds]
  (def body (target-body target))
  (put body "action" "typing")
  (bot-plan "/sendChatAction" body (or timeout-seconds 60) false "typing_indicator"))

# ------------------------------------------------------------ cards and controls

(def card-pill-styles
  "The style a card's pill wears for each state: blue working, green done,
  red failed; any other state Telegram's own face."
  {:working "primary" :done "success" :failed "danger"})

(defn telegram-escape
  "TEXT with the characters Telegram's HTML reads as markup spelled as
  entities, the double quote too, so it may stand in an attribute."
  [text]
  (def out @"")
  (each c (string text)
    (case c 38 (buffer/push out "&amp;") 60 (buffer/push out "&lt;") 62 (buffer/push out "&gt;")
      34 (buffer/push out "&quot;") (buffer/push-byte out c)))
  (string out))

(defn callback-data?
  "Whether DATA fits a button's callback_data, 1-64 bytes: a button whose
  data runs longer is left out rather than cut into something else."
  [data]
  (and (string? data) (<= 1 (length data) 64)))

(defn- clip-chars [text cap]
  (if (<= (code-point-count text) cap) text
    (string (string/slice text 0 (code-point-offset text 0 (dec cap))) "…")))

(defn- buttons-of [controls]
  (if (= controls :clear) @[]
    (array/concat @[] ;(seq [c :in (or controls [])]
                         (cond (keyword? (first c)) @[]
                               (string? (first c)) @[c]
                               c)))))

(defn card-html
  "CARD (the kit's digest-card) as the HTML of one Telegram rich message:
  the pill saying its state and time; the task as a heading; what the turn
  is doing beside its thought; its note; the words it says on its way; its
  steps a checklist; the input parked behind it; under a rule the footer;
  and CONTROLS, the card's buttons, in a row of their own, Stop red."
  [card &opt controls]
  (defn esc [text] (string/replace-all "\n" "<br>" (telegram-escape text)))
  (def state (card :state))
  (def working (= state :working))
  (def steps (or (card :steps) []))
  (def now (and working (not (find |(= :running (first $)) steps)) (card :headline)))
  (def footer (filter truthy? [(and (card :earlier) (pos? (card :earlier)) (string "+" (card :earlier) " earlier"))
                               (and (card :meta) (esc (card :meta)))]))
  (def buttons (seq [[label data style disabled] :in (buttons-of controls)
                     :when (and (not disabled) (callback-data? data))]
                 (string "<tg-button type=\"callback_data\""
                         (if (index-of style [:danger :primary]) (string " style=\"" style "\"") "")
                         " data=\"" (telegram-escape data) "\">" (telegram-escape label) "</tg-button>")))
  (def pill (card-pill-styles state))
  (string
    "<tg-button-row align=\"left\"><tg-button type=\"disabled\"" (if pill (string " style=\"" pill "\"") "") ">"
    (telegram-escape (if working (string "Working · " (card :elapsed)) (card :headline))) "</tg-button></tg-button-row>"
    (if (card :task) (string "<h3>" (esc (clip-chars (card :task) 200)) "</h3>") "")
    (if (or now (card :thought))
      (string "<p>" (string/join (filter truthy? [(and now (string "<b>" (esc now) "</b>"))
                                                  (and (card :thought) (string "<i>" (esc (card :thought)) "</i>"))]) " · ") "</p>")
      "")
    (if (card :note) (string "<p><i>" (esc (card :note)) "</i></p>") "")
    (if (card :said) (string "<p>" (esc (clip-chars (card :said) 1300)) "</p>") "")
    (if (empty? steps) ""
      (string "<ul>"
              (string/join (seq [[mark words time] :in steps]
                             (string "<li><input type=\"checkbox\"" (if (= mark :done) " checked" "") ">"
                                     (case mark :failed (string (step-mark mark) " " (esc words))
                                       :stopped (string "<s>" (esc words) "</s>") (esc words))
                                     " · " time "</li>")))
              "</ul>"))
    (if (empty? (or (card :pending) [])) ""
      (string "<p><b>Waiting</b><br>" (string/join (map esc (card :pending)) "<br>") "</p>"))
    (if (empty? footer) "" (string "<hr/><footer>" (string/join footer " · ") "</footer>"))
    (if (empty? buttons) "" (string "<tg-button-row align=\"left\">" (string/join buttons) "</tg-button-row>"))))

(defn rich-message
  "The InputRichMessage that posts or edits a message: a CARD and its
  CONTROLS as HTML, every word taken as written; else TEXT as rich Markdown."
  [text card controls]
  (if card
    @{"html" (card-html card controls) "skip_entity_detection" true}
    @{"markdown" (rich-markdown text)}))

(defn controls-markup
  "CONTROLS as Telegram's InlineKeyboardMarkup, in order: a lone button a
  row of its own, a row's buttons side by side, a menu one row per option
  (the current one checked, its description after its label); :clear the
  empty keyboard. A disabled button, and one whose data does not fit, is
  left out."
  [controls]
  (defn button [label data &opt style]
    (when (callback-data? data)
      (def b @{"text" label "callback_data" data})
      (when (index-of style [:danger :primary]) (put b "style" (string style)))
      b))
  (def rows @[])
  (unless (= controls :clear)
    (each control (or controls [])
      (cond
        (= :menu (first control))
        (each [label data description current] (control 2)
          (when-let [b (button (string (if current "✓ " "") label (if description (string " · " description) "")) data)]
            (array/push rows @[b])))
        (keyword? (first control)) nil
        (let [row (seq [[label data style disabled] :in (if (string? (first control)) [control] control)
                        :let [b (and (not disabled) (button label data style))] :when b] b)]
          (unless (empty? row) (array/push rows row))))))
  @{"inline_keyboard" rows})

(defn plain-details
  "A card's details TEXT without its markdown: no bold, no fences, no quote marks."
  [text]
  (def lines (seq [l :in (string/split "\n" text) :unless (string/has-prefix? "```" l)]
               (if (string/has-prefix? "> " l) (string/slice l 2) l)))
  (string/replace-all "**" "" (string/join lines "\n")))

(defn answer-callback-plans
  "answerCallbackQuery: stops the spinner on the press PRESS carries; TEXT
  shows the presser alone an alert of it, read plainly, 199 characters."
  [press &named text alert timeout-seconds]
  (def body @{"callback_query_id" (press :id)})
  (when text
    (put body "text" (clip-chars (plain-details text) 199))
    (put body "show_alert" true))
  [(bot-plan "/answerCallbackQuery" body (or timeout-seconds 60) false "answer_callback_query")])

# ------------------------------------------------------------ plans

(defn message-plan
  "One sendRichMessage of CHUNK's words -- CARD's HTML when CARD -- its
  CONTROLS inside it; chunk 1 replies to REPLY-TO; a post that pings nobody
  is sent without notification."
  [target chunk &named reply-to ping mentions label timeout-seconds controls card]
  (def body (target-body target))
  (put body "rich_message" (rich-message (chunk :text) card controls))
  (when (and reply-to (= 1 (chunk :index))) (put body "reply_parameters" (reply-parameters reply-to)))
  (unless (or ping (and mentions (not (empty? mentions)))) (put body "disable_notification" true))
  (when (and controls (not card)) (put body "reply_markup" (controls-markup controls)))
  (def label (or label "send_rich_message"))
  (bot-plan "/sendRichMessage" body (or timeout-seconds 60) true
            (if (> (chunk :total) 1) (string label "_chunk_" (chunk :index) "_of_" (chunk :total)) label)))

(defn edit-message-plan
  "editMessageText restates a rich message in place -- a turn's CARD, its
  CONTROLS inside it, else TEXT as rich Markdown, CONTROLS its keyboard; it
  carries no message_thread_id -- the message id already names the message."
  [target message-id text &named retry timeout-seconds controls card]
  (def body (message-body target message-id))
  (put body "rich_message" (rich-message text card controls))
  (when (and controls (not card)) (put body "reply_markup" (controls-markup controls)))
  (bot-plan "/editMessageText" body (or timeout-seconds 60) (truthy? retry) "edit_message_text"))

(defn image-octets?
  "Whether OCTETS open an image Telegram renders inline: the bytes, never the name."
  [octets]
  (def b (string/slice (string octets) 0 (min 12 (length octets))))
  (truthy? (or (string/has-prefix? "\x89PNG\r\n\x1a\n" b) (string/has-prefix? "\xff\xd8\xff" b)
               (string/has-prefix? "GIF8" b)
               (and (string/has-prefix? "RIFF" b) (= "WEBP" (string/slice b 8 (min 12 (length b))))))))

(defn telegram-file-plan
  "One sendPhoto, sendVoice (VOICE {:seconds}) or sendDocument carrying FILE
  {:name :content :type} -- which one is what its bytes say unless VOICE
  says; CONTENT the caption above it."
  [target file &named content reply-to voice timeout-seconds]
  (def [method part label] (cond voice ["/sendVoice" "voice" "send_voice"]
                                 (image-octets? (file :content)) ["/sendPhoto" "photo" "send_photo"]
                                 ["/sendDocument" "document" "send_document"]))
  (bot-plan method
            @{:multipart @[;(upload-parts target reply-to content)
                           ;(if voice [["duration" (string (math/ceil (or (voice :seconds) 0)))]] [])
                           [part @{:filename (or (file :name) "file") :content (file :content)
                                   :type (or (file :type) "application/octet-stream")}]]}
            (max 60 (or timeout-seconds 0)) true label))

(defn media-group-plan
  "One sendMediaGroup carrying FILES, CAPTION above the first -- all photos
  only when every file's bytes render inline."
  [target files caption reply-to &opt timeout-seconds]
  (def photos (all |(image-octets? ($ :content)) files))
  (def media (seq [i :range [0 (length files)]]
               (def m @{"type" (if photos "photo" "document") "media" (string "attach://file" i)})
              (when (and (zero? i) (not (util/blank? caption))) (put m "caption" caption))
               m))
  (bot-plan "/sendMediaGroup"
            @{:multipart @[;(upload-parts target reply-to) ["media" (json/encode media)]
                           ;(seq [i :range [0 (length files)] :let [f (files i)]]
                              [(string "file" i) @{:filename (or (f :name) "file") :content (f :content)
                                                   :type (or (f :type) "application/octet-stream")}])]}
            (or timeout-seconds 60) true "send_media_group"))

(defn continuation-plans
  "The plans for TEXT -- the words a media message's caption could not
  hold -- as text messages after the file, CONTROLS on the last."
  [target text &named ping controls mentions]
  (unless (util/blank? text)
    (seq [chunk :in (split-text-chunks text telegram-message-text-limit)]
      (message-plan target chunk :ping ping :controls (and (= (chunk :index) (chunk :total)) controls)
                    :mentions mentions :label "answer_continuation"))))

(defn send-message-plan
  "The plans for CHUNK or a turn's CARD: FILES ride the first chunk -- one
  file as the caption-carrying file message, several as one media group --
  and the words a caption could not hold follow as text messages."
  [target chunk &named reply-to ping controls files mentions card]
  (if (and files (not (empty? files)) (= 1 (chunk :index)))
    (let [[caption rest] (clip-caption (chunk :text) telegram-caption-limit)]
      @[(if (> (length files) 1)
          (media-group-plan target files caption reply-to)
          (telegram-file-plan target (first files) :content caption :reply-to reply-to))
        ;(or (continuation-plans target rest :ping ping :mentions mentions
                                 :controls (and (= (chunk :index) (chunk :total)) controls)) [])])
    @[(message-plan target chunk :reply-to reply-to :ping ping :controls controls :mentions mentions :card card)]))

(defn mention-markdown
  "The rich Markdown that mentions USER-ID by NAME -- a link to tg://user,
  which Telegram draws as the person and notifies them by -- or nil without
  an id."
  [user-id name]
  (when (and (string? user-id) (not (empty? user-id)) (all |(<= 48 $ 57) user-id))
    (def label (string/trim (string/join (map string/from-bytes (filter |(not (index-of $ (string/bytes "[]()\\`*_"))) (string/bytes (or name "")))))))
    (string "[" (if (empty? label) "you" label) "](tg://user?id=" user-id ")")))

(defn private-answer-plan
  "sendRichMessage of TEXT to CANDIDATE's author in their own chat with the
  bot: a command's private answer, asked in a group. It opens by saying
  where it was asked, a one-line quote."
  [candidate text controls]
  (def body @{"chat_id" (source-field candidate "user_id")})
  (def where (or (source-field candidate "chat_title") "the group"))
  (put body "rich_message" (rich-message (string "> From " (markdown-line where) "\n\n" text) nil controls))
  (when controls (put body "reply_markup" (controls-markup controls)))
  (bot-plan "/sendRichMessage" body 30 false "send_private_answer"))

(defn press-response-plan
  "The answer a press on a card's choice takes: with TEXT nil the hold
  (answerCallbackQuery), with TEXT the card pressed edited into the
  answer. A PRIVATE answer to a command typed in a group goes to the
  asker's own chat, held open by a typing beat there that fails where the
  asker never opened one; nil for any other private answer."
  [candidate text &named private controls]
  (def query (source-field candidate "callback_query_id"))
  (def card (source-field candidate "reply_to_message_id"))
  (def pressed (candidate-pressed? candidate))
  (def user (source-field candidate "user_id"))
  (cond
    (and private (not pressed) user (not= "direct_message" (source-field candidate "chat_kind")))
    (if (nil? text) (typing-plan @{:channel-id user}) (private-answer-plan candidate text controls))
    (not (and query card pressed)) nil
    (nil? text) (first (answer-callback-plans @{:id query}))
    private nil
    (edit-message-plan (channel-target candidate) card text :retry true :controls controls)))

(defn ask-reply-plan
  "How a press on a row that asks for its text asks for it: PROMPT sent as
  a reply to the card, naming the presser, with a selective force reply,
  ASK's placeholder in the field."
  [candidate ask &named prompt]
  (def body (target-body (channel-target candidate)))
  (def card (source-field candidate "reply_to_message_id"))
  (def placeholder (string/trim (or (and (dictionary? ask) (ask "placeholder")) "")))
  (def who (mention-markdown (source-field candidate "user_id") (source-field candidate "user_name")))
  (put body "rich_message" (rich-message (string (if who (string who " ") "") prompt) nil nil))
  (def markup @{"force_reply" true "selective" true})
  (unless (empty? placeholder)
    (put markup "input_field_placeholder" (string/slice placeholder 0 (code-point-offset placeholder 0 64))))
  (put body "reply_markup" markup)
  (when card (put body "reply_parameters" (reply-parameters card)))
  (bot-plan "/sendRichMessage" body 30 false "send_ask"))

# ------------------------------------------------------------ forum topics

(defn topic-plan
  "createForumTopic NAME in TARGET's chat, or, a TARGET naming a :thread-id,
  editForumTopic: that topic renamed NAME. A create is not retried: a retry
  after an answer lost in transit would open a second topic."
  [target name]
  (def flat (string/join (filter |(not (empty? $)) (string/split " " (string/replace-all "\n" " " name))) " "))
  (def body @{"chat_id" (target :channel-id) "name" (clip-chars flat 127)})
  (if-let [thread (target :thread-id)]
    (do (put body "message_thread_id" (int-or thread))
      (bot-plan "/editForumTopic" body 30 true "rename_forum_topic"))
    (bot-plan "/createForumTopic" body 30 false "create_forum_topic")))

(defn topic-id-of
  "The topic a createForumTopic answer BODY names, as a string, or nil."
  [body]
  (number-string (get-in body ["result" "message_thread_id"])))

(defn topic-close-plan
  "closeForumTopic: THREAD-ID in CHAT-ID put away -- no one but an admin
  writes in it until it is reopened."
  [chat-id thread-id]
  (bot-plan "/closeForumTopic" @{"chat_id" chat-id "message_thread_id" (int-or thread-id)} 30 true "close_forum_topic"))

(defn topic-delete-plan
  "deleteForumTopic: THREAD-ID in CHAT-ID and every message in it, gone."
  [chat-id thread-id]
  (bot-plan "/deleteForumTopic" @{"chat_id" chat-id "message_thread_id" (int-or thread-id)} 30 true "delete_forum_topic"))

(defn delete-message-plan [target message-id &named timeout-seconds]
  (bot-plan "/deleteMessage" (message-body target message-id) (or timeout-seconds 60) true "delete_message"))

(def reaction-glyphs
  "The kit's marks Telegram's fixed reaction set lacks, each as its own that says the same."
  {"✅" "👍" "❌" "👎"})

(defn reaction-plans
  "setMessageReaction: the bot's one reaction on MESSAGE-ID, EMOJI, or none."
  [target message-id emoji &opt previous]
  (def body (message-body target message-id))
  (def glyph (and emoji (or (reaction-glyphs emoji) emoji)))
  (put body "reaction" (if glyph @[@{"type" "emoji" "emoji" glyph}] @[]))
  [(bot-plan "/setMessageReaction" body 60 true "set_message_reaction")])

(defn telegram-command-name?
  "Telegram's rule for a menu entry: 1-32 of [a-z0-9_]."
  [name]
  (truthy? (and (string? name) (<= 1 (length name) 32) (all |(or (<= 97 $ 122) (<= 48 $ 57) (= $ 95)) name))))

(defn set-my-commands-plan
  "setMyCommands with ENTRIES [{:name :description}] as the bot's command
  menu in the default scope. A name outside Telegram's rule would refuse
  the whole call, so it is left out; a description is cut to 256."
  [entries]
  (bot-plan "/setMyCommands"
            @{"commands" (seq [e :in entries :when (telegram-command-name? (e :name))]
                           (def d (or (e :description) (e :name)))
                           @{"command" (e :name)
                             "description" (string/slice d 0 (code-point-offset d 0 256))})}
            60 true "set_my_commands"))

(defn get-file-plan [file-id] (bot-plan "/getFile" @{"file_id" file-id} 60 true "get_file"))

(defn chat-admins-plan [chat-id &opt timeout-seconds]
  (bot-plan "/getChatAdministrators" @{"chat_id" chat-id} (or timeout-seconds 10) true "get_chat_administrators"))

(defn telegram-message-id
  "The id of the message a send created, as a string."
  [body]
  (number-string (get-in body ["result" "message_id"])))

(defn telegram-address [target message-id] (string (target :channel-id) ":" message-id))

(defn telegram-retry-after-ms
  "Telegram's 429 pacing rides the body: {\"parameters\": {\"retry_after\": s}}."
  [status body headers]
  (def s (and (dictionary? body) (get-in body ["parameters" "retry_after"])))
  (when (int? s) (* 1000 (max 0 s))))

(defn telegram-failure-message [plan status detail]
  (def lower (string/ascii-lower detail))
  (def label (plan :audit-label))
  (defn says [& needles] (some |(string/find $ lower) needles))
  (def sends (string/has-prefix? "send_rich_message" label))
  (defn copy [text] (string text " (status " status ": " detail ")"))
  (cond
    (and sends (says "thread not found"))
    (copy "telegram sendRichMessage forum topic was not found or is not accessible; verify channels.telegram.allowed_threads/message_thread_id and that the topic still exists; not retried without message_thread_id because that could deliver to the wrong topic")
    (and sends (says "chat not found" "bot was blocked" "forbidden" "not enough rights"))
    (copy "telegram sendRichMessage target chat is unavailable or the bot lacks access; verify channels.telegram.allowed_chats, bot membership, and bot permissions for the delivery chat")
    (and sends (= status 429))
    (copy "telegram sendRichMessage rate limited; retry later or reduce channel output volume")
    (and (= label "get_updates") (says "conflict"))
    (copy "telegram getUpdates conflict: duplicate Telegram poller detected; stop the other nodecode Telegram lane or switch it to a different bot token")
    (string "telegram Bot API " (plan :method) " " label " failed with status " status ": " detail)))

(defn- not-modified? [blob]
  (def s (cond (or (string? blob) (buffer? blob)) (string blob)
               (dictionary? blob) (try (json/encode blob) ([_] nil))))
  (truthy? (and s (or (string/find "message is not modified" (string/ascii-lower s))
                      (string/find "topic_not_modified" (string/ascii-lower s))))))

(defn wrap-telegram-executor
  "An executor speaking Telegram's envelope in the kit's terms: 'message is
  not modified' is success, a bare acknowledgement is no answer at all."
  [inner]
  @{:run (fn [plan]
           (def r (execute-plan inner plan))
           (when (and (not (r :ok)) (= 400 (r :status)) (or (not-modified? (r :error)) (not-modified? (r :body))))
             (put r :ok true) (put r :error nil))
           (when (and (r :ok) (dictionary? (r :body)) (= true (get (r :body) "ok")) (= true (get (r :body) "result")))
             (put r :body nil))
           r)
    :inner inner})

(defn make-telegram-executor
  "The live executor against API-BASE/bot<TOKEN>, the token redacted."
  [&named api-base token]
  (wrap-telegram-executor
    (make-http-executor :base-url (string (string/trimr (or api-base telegram-api-base) "/") "/bot" token)
                        :redact [(string "bot" token) token]
                        :failure-message-fn telegram-failure-message
                        :retry-after-fn telegram-retry-after-ms)))

(def default-allowed-updates ["message" "edited_message" "callback_query" "message_reaction"])

(defn get-updates-plan
  "The long-poll plan."
  [offset &named poll-timeout-seconds allowed-updates]
  (def t (or poll-timeout-seconds 2))
  (def body @{"timeout" t "allowed_updates" (or allowed-updates default-allowed-updates)})
  (when (int? offset) (put body "offset" offset))
  (bot-plan "/getUpdates" body (+ t 10) false "get_updates"))

(defn next-update-offset
  "The getUpdates offset after UPDATES: 1 + the highest update_id seen."
  [updates last-offset]
  (var next last-offset)
  (each u (if (indexed? updates) updates [])
    (def id (and (dictionary? u) (u "update_id")))
    (when (int? id) (set next (max (or next 0) (inc id)))))
  next)
