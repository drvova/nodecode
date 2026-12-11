# channel-discord/rest.janet -- Discord REST v10 request plans, the roles
# the bot holds, and the executor that carries the Bot authorization.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-discord (rest.lisp). Pure plan builders
# (tested against the kit's recording executor) plus the live executor.
# 2000-character chunks; allowed_mentions {parse: []} on every message so
# nothing a model writes can ping a role, a bystander or @everyone; a
# quote-reply on the first chunk only, which alone pings its asker; every
# message flagged SUPPRESS_EMBEDS so a link stays a link; a typing POST the
# kit re-asserts. Rate limits: a 429 carries {"retry_after": seconds} in
# its body, which the kit's retry loop waits out (discord-retry-after-ms);
# a 429 code 30046 is an old message's spent edits, held off, not retried.
# A turn's card is a Components V2 message (card-components): one
# container, its accent the state, a row per step with an Output button
# where the step has something to show, the kit's controls at its foot; any
# other message's controls are its components (controls-components); a
# press is answered through its interaction (interaction-ack-plans).

(def discord-rest-api-base "https://discord.com/api/v10")
(def discord-message-content-limit 2000)
(def discord-public-thread-type "Discord's PUBLIC_THREAD." 11)
(def discord-suppress-embeds "SUPPRESS_EMBEDS." 4)
(def discord-ephemeral "EPHEMERAL: an interaction's answer its asker alone sees." 64)

(def discord-message-content-intent "MESSAGE_CONTENT, the privileged intent the Developer Portal grants." 32768)

(def discord-default-intents
  "GUILDS | GUILD_VOICE_STATES | GUILD_MESSAGES | GUILD_MESSAGE_REACTIONS |
  DIRECT_MESSAGES | DIRECT_MESSAGE_REACTIONS | MESSAGE_CONTENT, upstream's
  set."
  (bor 1 128 512 1024 4096 8192 discord-message-content-intent))

(def discord-without-content-detail
  "What the channel status says while the lane runs without MESSAGE_CONTENT."
  "message content intent not granted in the Developer Portal: answering mentions, replies and DMs only")

(defn intents-without-refused
  "The intents to identify with again after the gateway closed with CODE,
  or nil when the close leaves nothing to retry with. 4014 is a privileged
  intent the portal has not granted: without MESSAGE_CONTENT Discord still
  sends a mention's words, a reply's and a DM's -- the whole of a room that
  requires a mention -- so the lane carries on with that. A 4014 with the
  intent already dropped stays fatal."
  [code intents]
  (when (and (= code 4014) (not (zero? (band intents discord-message-content-intent))))
    (band intents (bnot discord-message-content-intent))))

(defn target-rest-channel
  "Where a REST call about TARGET lands: its thread when it has one."
  [target]
  (or (target :thread-id) (target :channel-id)))

(defn percent-encode
  "TEXT percent-encoded as UTF-8, the unreserved characters kept."
  [text]
  (def out @"")
  (each c (string text)
    (if (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (index-of c [45 46 95 126]))
      (buffer/push-byte out c)
      (buffer/push out (string/format "%%%02X" c))))
  (string out))

# ------------------------------------------------------------ cards and controls

(def discord-components-v2 "The IS_COMPONENTS_V2 flag: the message is its components alone." 32768)
(def discord-voice-message "The IS_VOICE_MESSAGE flag: the one attachment plays as a voice message." 8192)

(def card-marks
  "The application emojis a card's marks wear -- :done, :running and
  :stopped, each its spelling -- once the bot holds them (marks.janet's
  ensure-card-marks); empty, the kit's text marks. Live-only: every start
  asks Discord again."
  @{})

(defn card-mark
  "MARK as a card draws it: its application emoji, else its text."
  [mark]
  (or (card-marks mark) (step-mark mark)))

(def card-colours
  "The accent a card wears for each state."
  {:working 0x5865F2 :queued 0x80848E :done 0x23A55A :stopped 0x80848E :failed 0xDA373C :paused 0xF0B232})

(defn- clip-cp
  "TEXT cut at CAP code points, the cut's mark counted."
  [text cap]
  (if (<= (code-point-count text) cap) text
    (string (string/slice text 0 (code-point-offset text 0 (dec cap))) "…")))

(defn discord-escape
  "TEXT with Discord's markdown characters escaped."
  [text]
  (def out @"")
  (each c (string text)
    (when (index-of c [42 95 126 96 124 92]) (buffer/push out "\\"))
    (buffer/push-byte out c))
  (string out))

(defn text-display
  "TEXT as one text display, cut at CAP characters."
  [text cap]
  @{"type" 10 "content" (clip-cp text cap)})

(defn control-style
  "A kit button's style as Discord's: danger red, primary blurple, else grey."
  [style]
  (case style :danger 4 :primary 1 :success 3 2))

(defn control-button
  "One kit button [LABEL DATA STYLE DISABLED] as a Discord button: its
  custom_id carries DATA back verbatim on a press."
  [[label data style disabled]]
  (def b @{"type" 2 "style" (control-style style) "label" (clip-cp label 79) "custom_id" data})
  (when disabled (put b "disabled" true))
  b)

(defn control-menu
  "One kit menu [:menu PLACEHOLDER OPTIONS] as a string select, the INDEXth
  on its message; an option whose data runs past 100 is left out. Nil for
  a menu with no option Discord would take."
  [menu index]
  (def options (seq [[label data description current] :in (menu 2) :when (<= 1 (length data) 100)]
                 (def o @{"label" (clip-cp label 99) "value" data})
                 (when description (put o "description" (clip-cp description 99)))
                 (when current (put o "default" true))
                 o))
  (unless (empty? options)
    @{"type" 3 "custom_id" (string "nck:menu:" index) "placeholder" (clip-cp (or (menu 1) "") 149)
      "options" (array/slice options 0 (min 25 (length options)))}))

(def picker-component-types "A kit picker's kind as Discord's own select." {:user 5 :role 6 :channel 8})

(defn control-picker
  "One kit picker [:pick KIND PLACEHOLDER DATA CURRENT MAX] as Discord's
  own select of KIND, DATA its custom_id, a pick of none allowed."
  [[_ kind placeholder data current most]]
  (def most (max 1 (min 25 (or most 25))))
  (def p @{"type" (picker-component-types kind) "custom_id" data "placeholder" (clip-cp (or placeholder "") 149)
           "min_values" 0 "max_values" most})
  (when (= kind :channel) (put p "channel_types" @[0 5]))
  (when current
    (put p "default_values" (seq [id :in (array/slice current 0 (min most (length current)))]
                              @{"id" id "type" (string kind)})))
  p)

(defn controls-components
  "CONTROLS as Discord's components array: an action row each, in order --
  a lone button alone, a row's buttons side by side (five at most), a menu
  its select, a picker its own select; :clear the empty array; five rows
  at most outside a Components V2 message (V2)."
  [controls &named v2]
  (cond
    (= controls :clear) @[]
    (nil? controls) nil
    (let [parts (seq [i :range [0 (length controls)]
                      :let [c (controls i)
                            inner (cond (= :menu (first c)) (when-let [m (control-menu c i)] [m])
                                        (= :pick (first c)) [(control-picker c)]
                                        (keyword? (first c)) nil
                                        (string? (first c)) [(control-button c)]
                                        (map control-button (slice c 0 (min 5 (length c)))))]
                      :when inner]
                  @{"type" 1 "components" (array ;inner)})]
      (if v2 parts (array/slice parts 0 (min 5 (length parts)))))))

(def card-gallery-max "Pictures one gallery holds, Discord's cap." 10)

(defn- picture-type
  "The media type a picture named NAME uploads as, by its extension."
  [name]
  (def dot (last (string/find-all "." name)))
  (def ext (and dot (string/ascii-lower (string/slice name (inc dot)))))
  (case ext "jpg" "image/jpeg" "jpeg" "image/jpeg" nil "application/octet-stream" (string "image/" ext)))

(defn card-pictures
  "The gallery IMAGES make -- a card's pictures, [NAME PATH DESCRIPTION]
  each, oldest first -- on a message that holds MEDIA, [NAME ATTACHMENT-ID]
  per picture it carries already; HOLD leaves out every picture it would
  gain. [ITEMS UPLOADS ATTACHMENTS]: the gallery's items, the files this
  request sends (files[i], in order, {:name :content :type}), and the
  attachments array: what the message keeps, by id, and what it gains, by
  index. A picture the message carries is kept, never sent again; a new
  one whose file is gone is left out. Every item names its file
  attachment://NAME, so a request that touches pictures lists every one it
  keeps: Discord resolves the names against that list."
  [images media &named hold]
  (def items @[])
  (def uploads @[])
  (def attachments @[])
  (def shown (array/slice (or images []) (max 0 (- (length (or images [])) card-gallery-max))))
  (each [name path description] shown
    (def kept (get (find |(= name ($ 0)) (or media [])) 1))
    (def bytes (and (not kept) (not hold) path (util/file? path) (try (slurp path) ([_] nil))))
    (when (or kept bytes)
      (array/push attachments @{"id" (or kept (length uploads)) "filename" name})
      (unless kept (array/push uploads @{:name name :content bytes :type (picture-type name)}))
      (def item @{"media" @{"url" (string "attachment://" name)}})
      (when description (put item "description" (clip-cp description 1024)))
      (array/push items item)))
  [items uploads attachments])

(defn message-media
  "The pictures the message BODY describes carries: [FILENAME ID] per
  picture its components show, the MEDIA a card's next edit keeps them by.
  A Components V2 message lists no attachments of its own: a file it
  carries is the media item showing it, its attachment_id and its name the
  URL's last segment."
  [body]
  (def out @[])
  (defn walk [part]
    (when (dictionary? part)
      (def media (part "media"))
      (def id (and (dictionary? media) (media "attachment_id")))
      (def url (and (dictionary? media) (media "url")))
      (def path (and (string? url) (string/slice url 0 (or (string/find "?" url) (length url)))))
      (def name (and path (string/slice path (inc (or (last (string/find-all "/" path)) -1)))))
      (when (and id name (not (empty? name))) (array/push out [name (string id)]))
      (each item (or (part "items") []) (walk item))
      (each child (or (part "components") []) (walk child))))
  (when (dictionary? body) (each part (or (body "components") []) (walk part)))
  out)

(defn card-components
  "CARD (the kit's digest-card) and its CONTROLS as a Components V2
  message: one container, its accent the state; the state and the time in
  small type over the task as its heading; what the turn is doing, its
  thought in italics and its note; the words it says on its way; a row per
  step, with an Output button where the step has something to show; a
  Waiting block; its pictures as a gallery; its numbers in small type
  under a rule; CONTROLS at its foot. Discord's caps -- 40 components, 4000
  characters -- are kept by cutting each part. ITEMS is the gallery
  (card-pictures)."
  [card controls &opt items]
  (def state (card :state))
  (def working (= state :working))
  (def task (card :task))
  (def steps (or (card :steps) []))
  (def now (and task working (not (find |(= :running (first $)) steps)) (card :headline)))
  (def thought (card :thought))
  (def opening (string/join (filter truthy? [(and working (card-marks :running))
                                             (and now (discord-escape now)) (and now thought "·")
                                             (and thought (string "*" (discord-escape thought) "*"))]) " "))
  (def note-lines (if (card :note) (map |(string "> " (discord-escape $)) (digest-note-lines (card :note))) []))
  (def description (string/join (filter |(not (empty? $)) [opening ;note-lines]) "\n"))
  (def description-cap (min 1100 (max 500 (code-point-count description))))
  (def parts @[(text-display (string "-# " state
                                     (if (or working (and task (not= state :queued))) (string " · " (card :elapsed)) "")
                                     "\n### " (clip-cp (discord-escape (or task (card :headline))) 200))
                             300)])
  (unless (empty? description) (array/push parts (text-display description description-cap)))
  (when (card :said) (array/push parts (text-display (card :said) (- 1300 (- description-cap 500)))))
  (when (and (card :earlier) (pos? (card :earlier)))
    (array/push parts (text-display (string "-# +" (card :earlier) " earlier") 40)))
  (each [mark words time press] steps
    (def row (text-display (string (card-mark mark) " " (discord-escape words) " · " time) 200))
    (array/push parts (if press
                        @{"type" 9 "components" @[row]
                          "accessory" @{"type" 2 "style" 2 "label" "Output" "custom_id" press}}
                        row)))
  (unless (empty? (or (card :pending) []))
    (array/push parts (text-display (string "**Waiting**\n" (string/join (card :pending) "\n")) 550)))
  (when (and items (not (empty? items))) (array/push parts @{"type" 12 "items" items}))
  (when (card :meta)
    (array/push parts @{"type" 14 "divider" true "spacing" 1})
    (array/push parts (text-display (string/join (map |(string "-# " $) (string/split "\n" (discord-escape (card :meta)))) "\n") 250)))
  (when (and controls (not= controls :clear))
    (array/concat parts (controls-components controls :v2 true)))
  @[@{"type" 17 "accent_color" (or (card-colours state) (card-colours :working)) "components" parts}])

(defn panel-components
  "Words answering a press on a message of components, with CONTROLS, as
  one Components V2 container: a message of components stays one."
  [text controls]
  (def parts @[(text-display text 1500)])
  (when (and controls (not= controls :clear)) (array/concat parts (controls-components controls :v2 true)))
  @[@{"type" 17 "accent_color" (card-colours :working) "components" parts}])

(defn card-body
  "[BODY UPLOADS]: CARD and its CONTROLS as one Components V2 message body
  on TARGET, a silent reply to REPLY-TO; EDIT for a PATCH, which empties
  the words a message posted before cards were components would still
  carry; MEDIA what the message holds of its pictures, HOLD to upload no
  picture (card-pictures)."
  [target card controls &named reply-to edit media hold]
  (def [items uploads attachments] (card-pictures (card :images) media :hold hold))
  (def body @{"flags" discord-components-v2 "components" (card-components card controls items)
              "allowed_mentions" @{"parse" @[]}})
  (when edit (put body "content" :null) (put body "embeds" @[]))
  (when reply-to
    (put body "message_reference" @{"message_id" reply-to "channel_id" (target-rest-channel target)
                                    "fail_if_not_exists" false}))
  # Pictures touched or dropped: the list of what stays, possibly none.
  (when (or (not (empty? attachments)) (not (empty? (or media []))))
    (put body "attachments" attachments))
  [body uploads])

# ------------------------------------------------------------ messages

(defn message-body
  "One message's JSON body: CONTENT, flagged SUPPRESS_EMBEDS, pinging only
  MENTIONS and -- with PING -- the author of REPLY-TO, quote-replying
  REPLY-TO in the channel the POST lands in (Discord refuses a reference to
  another channel), CONTROLS as its components, FILES attached."
  [target content &named reply-to ping mentions controls files]
  (def allowed @{"parse" @[]})
  (when (and mentions (not (empty? mentions))) (put allowed "users" (array ;mentions)))
  (when (and reply-to ping) (put allowed "replied_user" true))
  (def body @{"content" content "flags" discord-suppress-embeds "allowed_mentions" allowed})
  (when reply-to
    (put body "message_reference" @{"message_id" reply-to "channel_id" (target-rest-channel target)
                                    "fail_if_not_exists" false}))
  (when controls (put body "components" (controls-components controls)))
  (when (and files (not (empty? files)))
    (put body "attachments" (seq [i :range [0 (length files)]] @{"id" i "filename" (or ((files i) :name) "file")})))
  body)

(defn discord-file-parts
  "PAYLOAD as the payload_json multipart part, plus one files[i] part per
  FILE {:name :content :type}, in order -- the body every upload speaks."
  [payload files]
  @{:multipart @[["payload_json" (json/encode payload)]
                 ;(seq [i :range [0 (length files)] :let [f (files i)]]
                    [(string "files[" i "]") @{:filename (or (f :name) "file") :content (f :content)
                                               :type (or (f :type) "application/octet-stream")}])]})

(defn discord-message-plan
  "One chunk posted -- a turn's CARD drawn as its components, CONTROLS
  inside it, or the chunk's words, CONTROLS its components: REPLY-TO
  quote-replies the ask on chunk 1 only -- later chunks read as its
  continuation -- and PING notifies its asker there; MENTIONS, the user ids
  the post must reach, are let through on every chunk (the kit spells the
  ones that must ping ahead of the words, so chunk 1 carries them, and a
  peer's @NAME a later chunk spells still reaches it); FILES ride the first
  chunk. Retried: a post that fails is an answer lost."
  [target chunk &named reply-to ping mentions timeout-seconds controls files card media]
  (def first? (= 1 (chunk :index)))
  (def [body files]
    (if card
      (let [[b uploads] (card-body target card controls :reply-to (and first? reply-to) :media media)]
        [b (unless (empty? uploads) uploads)])
      (let [files (and first? files (not (empty? files)) files)]
        [(message-body target (chunk :text) :reply-to (and first? reply-to) :ping ping
                       :mentions mentions :controls controls :files files)
         files])))
  (def kind (if files "send_file" "send_message"))
  (rest-plan "POST" (string "/channels/" (target-rest-channel target) "/messages")
             (if (> (chunk :total) 1) (string kind "_chunk_" (chunk :index) "_of_" (chunk :total)) kind)
             true timeout-seconds
             (if files (discord-file-parts body files) body)))

(defn discord-file-message-plan
  "One multipart file upload, CONTENT its caption, REPLY-TO quote-replied;
  VOICE {:seconds :waveform} makes the Ogg Opus FILE a voice message,
  flagged IS_VOICE_MESSAGE, with no words. A minute is the floor."
  [target file &named content reply-to voice timeout-seconds]
  (def reply-to (and reply-to (not (empty? (string reply-to))) reply-to))
  (def payload
    (if voice
      (let [b @{"flags" discord-voice-message "allowed_mentions" @{"parse" @[]}
                "attachments" @[@{"id" 0 "filename" (or (file :name) "voice.ogg") "duration_secs" (voice :seconds)
                                  "waveform" (util/base64-encode (or (voice :waveform) ""))}]}]
        (when reply-to (put b "message_reference" @{"message_id" reply-to "channel_id" (target-rest-channel target)
                                                    "fail_if_not_exists" false}))
        b)
      (message-body target (or content "") :reply-to reply-to :files [file])))
  (rest-plan "POST" (string "/channels/" (target-rest-channel target) "/messages")
             (if voice "send_voice" "send_file") true (max 60 (or timeout-seconds 0))
             (discord-file-parts payload [file])))

(defn discord-retry-after-ms
  "Discord's 429 pacing rides the body as {\"retry_after\": seconds}, a
  float; the header carries it rounded, so the body wins when present."
  [status body headers]
  (def seconds (and (dictionary? body) (get body "retry_after")))
  (when (number? seconds) (math/round (* 1000 (max 0 seconds)))))

# A server's edit uploads, refused. Discord caps the files a server's
# message edits may upload: past it, an edit that uploads one is refused
# whole -- 429, code 400009 -- while the same edit keeping its pictures by
# id and uploading none is taken. A refused edit goes again without the
# pictures it would gain, and the channel's edits leave new pictures out
# for the pause Discord named; the first edit after it carries them.

(def edit-upload-holds
  "Channel id -> the ms until which a card edit there uploads no picture."
  @{})

(defn edit-uploads-held?
  "True while CHANNEL's card edits leave new pictures out."
  [channel]
  (def until (edit-upload-holds channel))
  (cond (nil? until) false
        (< (util/now-ms) until) true
        (do (put edit-upload-holds channel nil) false)))

(defn edit-uploads-refused-ms
  "The pause Discord names, in ms, when it refused an edit for the
  server's edit uploads: 429 code 400009. Nil for any other answer; a
  second is the floor."
  [status body]
  (when (and (= 429 status) (dictionary? body) (= 400009 (get body "code")))
    (max 1000 (or (discord-retry-after-ms status body nil) 0))))

(defn edit-message-plan
  "PATCH one message -- a turn's CARD restated whole, its CONTROLS inside
  it and the pictures it holds (MEDIA) kept, those it gains uploaded; or a
  message's words, CONTROLS its components. HOLD uploads none of the card's
  new pictures, as while the channel's edit uploads are refused. RETRY
  opts into 5xx/429 retries: a running update leaves it off (the next beat
  supersedes it), the settle turns it on. A plan that uploads carries
  :upload-fallback [CHANNEL THUNK], the same edit uploading none."
  [target message-id text &named retry timeout-seconds controls card media hold]
  (def channel (target-rest-channel target))
  (def hold (if (nil? hold) (edit-uploads-held? channel) hold))
  (def [body files]
    (if card
      (card-body target card controls :edit true :media media :hold hold)
      (let [b @{"content" text "allowed_mentions" @{"parse" @[]}}]
        (when controls (put b "components" (controls-components controls)))
        [b nil])))
  (def files (and files (not (empty? files)) files))
  (def plan (rest-plan "PATCH" (string "/channels/" channel "/messages/" message-id)
                       "edit_message" retry timeout-seconds
                       (if files (discord-file-parts body files) body)))
  (when files
    (put plan :upload-fallback
         [channel (fn [] (edit-message-plan target message-id text :retry retry :timeout-seconds timeout-seconds
                                            :controls controls :card card :media media :hold true))]))
  plan)

(defn hold-refused-uploads
  "EXECUTOR, a card edit Discord refuses for its uploads going again
  without them, and that channel's edits uploading none for the pause
  Discord named. Words before pictures: a refusal of anything else is the
  executor's answer as it was."
  [executor]
  (merge executor
         @{:run (fn [plan]
                  (def r (execute-plan executor plan))
                  (def [channel fallback] (or (plan :upload-fallback) []))
                  (def pause (and fallback (not (r :ok)) (edit-uploads-refused-ms (r :status) (r :body))))
                  (if pause
                    (do (put edit-upload-holds channel (+ (util/now-ms) pause))
                      (execute-plan executor (fallback)))
                    r))}))

(defn delete-message-plan
  "DELETE one message: a status line retired once its answer landed.
  Retried: a status line outliving its answer is a duplicate."
  [target message-id &named timeout-seconds]
  (rest-plan "DELETE" (string "/channels/" (target-rest-channel target) "/messages/" message-id)
             "delete_message" true timeout-seconds))

(defn typing-plan
  "Discord shows `is typing...' for about ten seconds per POST; the kit's
  beat re-asserts it while a turn runs. Not retried."
  [target &named timeout-seconds]
  (rest-plan "POST" (string "/channels/" (target-rest-channel target) "/typing")
             "typing_indicator" false timeout-seconds))

(defn thread-create-plan
  "POST /channels/<parent>/messages/<message>/threads: a public thread hung
  off the ask's own message, named NAME -- or, with no MESSAGE-ID, a public
  thread of the channel's own. A TARGET naming a thread renames it. A
  create is not retried: a retry after an answer lost in transit would
  open a second thread on the same message."
  [target name &named message-id timeout-seconds]
  (if-let [thread (target :thread-id)]
    (rest-plan "PATCH" (string "/channels/" thread) "rename_thread" true timeout-seconds @{"name" name})
    (rest-plan "POST" (string "/channels/" (target :channel-id) (if message-id (string "/messages/" message-id) "") "/threads")
               "create_thread" false timeout-seconds
               (if message-id @{"name" name} @{"name" name "type" discord-public-thread-type}))))

(defn thread-close-plan
  "PATCH /channels/<thread> {archived: true}: the thread put away, kept and
  searchable, open again once anyone writes in it. Retried."
  [thread-id &named timeout-seconds]
  (rest-plan "PATCH" (string "/channels/" thread-id) "close_thread" true timeout-seconds @{"archived" true}))

(defn thread-delete-plan
  "DELETE /channels/<thread>: the bot that opened a thread may remove it. Retried."
  [thread-id &named timeout-seconds]
  (rest-plan "DELETE" (string "/channels/" thread-id) "delete_thread" true timeout-seconds))

(def discord-thread-exists "Discord's code for a thread asked of a message that already has one." 160004)

(defn discord-thread-of-refusal
  "The thread already hanging off MESSAGE-ID when RESULT is Discord refusing
  to open a second one there, else nil: a thread started from a message
  carries that message's id."
  [result message-id]
  (and (= 400 (result :status)) (dictionary? (result :body))
       (= discord-thread-exists (get (result :body) "code"))
       message-id))

(defn message-read-plan
  "GET one message as the platform holds it now. Retried: a read changes nothing."
  [channel-id message-id &named timeout-seconds]
  (rest-plan "GET" (string "/channels/" channel-id "/messages/" message-id) "read_message" true timeout-seconds))

(defn message-restate-plan
  "PATCH a message's flags as they stand -- SUPPRESS_EMBEDS, the one flag a
  bot may set on another's message -- which Discord answers by restating
  the whole message to every client, its thread included. Retried."
  [channel-id message-id flags &named timeout-seconds]
  (rest-plan "PATCH" (string "/channels/" channel-id "/messages/" message-id) "restate_message" true timeout-seconds
             @{"flags" (band flags discord-suppress-embeds)}))

(defn reaction-plans
  "The bot's one reaction on MESSAGE-ID: PREVIOUS removed first -- Discord
  stacks reactions -- then EMOJI added, or nothing added for nil. Retried:
  the mark holds for the whole turn. The emoji rides the path
  percent-encoded."
  [target message-id emoji &opt previous timeout-seconds]
  (defn plan [method glyph label]
    (rest-plan method (string "/channels/" (target-rest-channel target) "/messages/" message-id
                              "/reactions/" (percent-encode glyph) "/@me")
               label true timeout-seconds))
  (unless (= previous emoji)
    (array/concat @[] (if previous [(plan "DELETE" previous "remove_reaction")] [])
                  (if emoji [(plan "PUT" emoji "add_reaction")] []))))

# ------------------------------------------------------------ commands and interactions

(defn discord-command-name?
  "Discord's rule for a command name: 1-32 of lowercase letters, digits,
  `-' and `_'."
  [name]
  (truthy? (and (string? name) (<= 1 (length name) 32)
                (all |(or (<= 97 $ 122) (<= 48 $ 57) (= $ 45) (= $ 95)) name))))

(defn- clip-bytes
  "TEXT cut to LIMIT code points, as Discord counts them."
  [text limit]
  (string/slice text 0 (code-point-offset text 0 limit)))

(defn commands-plan
  "PUT /applications/<id>/commands: the bulk overwrite that makes ENTRIES
  ({:name :description}) the application's global command menu. A name
  Discord would refuse is left out -- one bad name fails the whole sync --
  and a description is cut to Discord's 100, never empty. A command takes
  no option: picked from the menu it answers what it offers. Retried."
  [application-id entries &named timeout-seconds]
  (rest-plan "PUT" (string "/applications/" application-id "/commands") "set_commands" true timeout-seconds
             (seq [e :in entries :when (discord-command-name? (e :name))]
               @{"name" (e :name) "type" 1
                 "description" (clip-bytes (if (util/blank? (e :description)) (e :name) (e :description)) 100)})))

(defn interaction-callback-plan
  "POST /interactions/<id>/<token>/callback carrying BODY: the one answer an
  interaction takes. Not retried: a late one is refused as unknown."
  [interaction-id token body label &opt timeout-seconds]
  (rest-plan "POST" (string "/interactions/" interaction-id "/" token "/callback") label false timeout-seconds body))

(defn interaction-response-plan
  "An interaction's answer, in two steps: with TEXT nil, the deferred
  callback (type 5) -- the person sees the bot thinking and the
  interaction stays open fifteen minutes -- PRIVATE flagging it ephemeral,
  their answer alone; with TEXT, PATCH of the held response's @original
  into the answer, CONTROLS its components. A press on a message's choice
  is held with type 6 instead, unless PRIVATE: the answer then edits the
  message pressed, in place -- a message of components answered as a
  panel of the words. Nil for a CANDIDATE that is no interaction."
  [candidate text &named private timeout-seconds controls]
  (def id (source-field candidate "interaction_id"))
  (def token (source-field candidate "interaction_token"))
  (def application (source-field candidate "application_id"))
  (def pressed (candidate-pressed? candidate))
  (def flags (get (candidate-source candidate) "card_flags"))
  (def panel (and text pressed (not private) (int? flags) (not (zero? (band flags discord-components-v2)))))
  (cond
    (not (and id token)) nil
    (nil? text) (interaction-callback-plan id token
                                           (cond (and pressed (not private)) @{"type" 6}
                                                 private @{"type" 5 "data" @{"flags" discord-ephemeral}}
                                                 @{"type" 5})
                                           "interaction_defer" timeout-seconds)
    application (rest-plan "PATCH" (string "/webhooks/" application "/" token "/messages/@original")
                           "interaction_response" true timeout-seconds
                           (if panel
                             @{"flags" discord-components-v2 "content" :null "embeds" @[]
                               "allowed_mentions" @{"parse" @[]}
                               "components" (panel-components text (and (indexed? controls) controls))}
                             (let [b @{"content" text "embeds" @[] "allowed_mentions" @{"parse" @[]}}]
                               (when controls (put b "components" (controls-components controls)))
                               b)))))

(defn private-message
  "CONTENT as a message the presser alone sees, mentioning nobody."
  [content]
  @{"content" content "flags" discord-ephemeral "allowed_mentions" @{"parse" @[]}})

(defn private-followup-plans
  "POST /webhooks/<application>/<token>, ephemeral, once for each of
  MESSAGES: words to the presser after the press was answered. Not retried."
  [press messages &opt timeout-seconds]
  (seq [content :in messages]
    (rest-plan "POST" (string "/webhooks/" (press :application-id) "/" (press :token))
               "interaction_private_followup" false timeout-seconds (private-message content))))

(defn interaction-ack-plans
  "The one answer a control press takes: type 6 (deferred update) -- the
  spinner stops and the message stays as it is -- or, with TEXT, type 4
  flagged ephemeral: TEXT answers the presser alone, clipped to one
  message; WHOLE answers every word, each further message a follow-up."
  [press &named text whole alert timeout-seconds]
  (def limit (dec discord-message-content-limit))
  (def messages (cond (nil? text) @[]
                      whole (map |($ :text) (split-text-chunks text limit))
                      @[(clip-cp text limit)]))
  @[(interaction-callback-plan (press :id) (press :token)
                               (if (empty? messages) @{"type" 6} @{"type" 4 "data" (private-message (first messages))})
                               (if text "interaction_private_answer" "interaction_ack") timeout-seconds)
    ;(if (and (> (length messages) 1) (press :application-id))
       (private-followup-plans press (slice messages 1) timeout-seconds) [])])

(defn interaction-followup-plans
  "TEXT told to the presser alone after the press was answered: ephemeral
  follow-ups, or nil where the press names no application."
  [press &named text timeout-seconds]
  (when (and text (press :application-id) (press :token))
    (private-followup-plans press (map |($ :text) (split-text-chunks text (dec discord-message-content-limit)))
                            timeout-seconds)))

# ------------------------------------------------------------ the roles the bot holds

(defn probe-array
  "A top-level JSON array from an execution's body, or nil."
  [body]
  (when (and (indexed? body) (not (string? body))) body))

(def roster-page "The most members one read of a guild's member list answers: Discord's cap." 1000)

(def roster-pages
  "The most pages one roster read takes. A guild past them is read in part,
  and a bot it did not reach is known by what it posts."
  5)

(defn read-guild-roster
  "Read which roles GUILD's bots hold off Discord -- the bot's own among
  them -- and note them (note-guild-member). The member list needs the
  Server Members intent the developer portal grants; without it only the
  bot's own member object is read, and the other bots stay as their
  messages showed them. :roster when the list was read, :self when only the
  bot's own member was, :failed when neither could be. Blocks: a fiber of
  its own, never the gateway's."
  [executor guild bot-user-id &named timeout-seconds]
  (def seen @[])
  (var after "0")
  (var whole false)
  (var pages 0)
  (while (< pages roster-pages)
    (++ pages)
    (def page (execute-plan executor (rest-plan "GET" (string "/guilds/" guild "/members?limit=" roster-page "&after=" after)
                                                "read_roster" false (or timeout-seconds 30))))
    (def members (and (page :ok) (probe-array (page :body))))
    (when (or (nil? members) (empty? members)) (break))
    (each m members
      (when-let [id (and (dictionary? m) (note-guild-member guild (m "user") (json-array m "roles") bot-user-id))]
        (array/push seen id)
        (set after id)))
    (when (< (length members) roster-page) (set whole true) (break)))
  (cond
    whole
    # The whole list was read: a bot it no longer names left the guild.
    (do (when-let [bots (guild-bots guild)]
          (eachp [id _] (table/clone bots) (unless (index-of id seen) (put bots id nil))))
      :roster)
    (not (empty? seen)) :roster
    (let [member (execute-plan executor (rest-plan "GET" (string "/guilds/" guild "/members/" bot-user-id)
                                                   "hydrate_self_roles" false (or timeout-seconds 30)))]
      (if (member :ok)
        (do (note-self-roles (filter string? (json-array (member :body) "roles")) guild) :self)
        :failed))))

(defn hydrate-self-roles
  "Ask Discord which roles the bot holds in every guild it is in, and which
  roles its other bots hold (read-guild-roster), and note them. Answers the
  bot's own role ids, or :failed when the guild list could not be read.
  Blocks: the start's fiber, never the gateway's."
  [executor bot-user-id &named timeout-seconds]
  (def guilds (execute-plan executor (rest-plan "GET" "/users/@me/guilds" "hydrate_guilds" false timeout-seconds)))
  (if (not (guilds :ok))
    (do (tasks/log "discord: could not read the bot's guilds (" (guilds :error)
                   "); a <@&role> mention of the bot will read as mention_required")
      :failed)
    (do
      (each g (or (probe-array (guilds :body)) [])
        (when-let [gid (json-string g "id")]
          (read-guild-roster executor gid bot-user-id :timeout-seconds timeout-seconds)))
      (discord-self-role-ids))))

(def thread-posts-read "How many of a thread's latest messages one read of who posted there takes." 50)

(defn read-thread-posters
  "Read who posted in THREAD off its latest thread-posts-read messages, and
  note each bot's post there, this bot's own too (note-thread-post). How
  many bot posts it noted, or nil when the read failed. Blocks: a fiber of
  its own, never the gateway's."
  [executor host thread bot-user-id &named timeout-seconds]
  (def page (execute-plan executor (rest-plan "GET" (string "/channels/" thread "/messages?limit=" thread-posts-read)
                                              "read_thread_posters" false (or timeout-seconds 10))))
  (when (page :ok)
    (var n 0)
    (each m (or (probe-array (page :body)) [])
      (def user (and (dictionary? m) (json-string m "author" "id")))
      (def id (and user (json-string m "id")))
      (when (and id (or (= user bot-user-id) (= true (get-in m ["author" "bot"]))))
        (note-thread-post host thread user (json-string m "author" "username") id)
        (++ n)))
    n))

# ------------------------------------------------------------ what a write names

(defn read-back-path
  "The GET whose answer shows what a write to PATH changed, or nil when it
  changed nothing a read can show: a reaction reads back its message, a pin
  the channel's pins, an overwrite its channel, a role its member, a ban
  itself. A snowflake is digits, so a named sub-route is no id."
  [path]
  (def segments (filter |(not (empty? $)) (string/split "/" (first (string/split "?" path)))))
  (defn id? [s] (and (not (empty? s)) (all |(<= 48 $ 57) s)))
  (var found nil)
  (each [keep & shape] [[4 "channels" :id "messages" :id]
                        [4 "channels" :id "messages" :id "reactions" :rest]
                        [3 "channels" :id "pins" :id]
                        [2 "channels" :id "permissions" :id]
                        [4 "guilds" :id "members" :id "roles" :id]
                        [4 "guilds" :id "bans" :id]]
    (def rest? (= :rest (last shape)))
    (def fixed (if rest? (slice shape 0 -2) shape))
    (when (and (nil? found)
               (if rest? (>= (length segments) (length fixed)) (= (length segments) (length shape)))
               (all (fn [[want seg]] (case want :id (id? seg) (= want seg)))
                    (map tuple fixed (slice segments 0 (length fixed)))))
      (set found (string "/" (string/join (slice segments 0 keep) "/")))))
  found)

# ------------------------------------------------------------ the executor

(defn discord-failure-message
  "One failed call in words, naming its audit label, never its URL."
  [plan status detail]
  (string "Discord REST " (plan :method) " " (plan :audit-label) " "
          (case status
            403 (string "forbidden; verify the bot's guild membership, channel permissions, and privileged intents (status 403: " detail ")")
            429 (string "rate limited; retry later (status 429: " detail ")")
            (string "failed with status " status ": " detail))))

(defn discord-edit-spent?
  "Whether Discord refused an edit because the message's edit budget is
  spent: 429 code 30046, an edit to a message over an hour old. The kit
  holds the card rather than following its pacing."
  [result]
  (truthy? (and (= 429 (result :status)) (dictionary? (result :body)) (= 30046 (get (result :body) "code")))))

(defn make-discord-executor
  "The live executor: REST v10 under API-BASE with TOKEN as the Bot
  authorization, which never reaches a failure text."
  [&named api-base token]
  (make-http-executor :base-url (string/trimr (or api-base discord-rest-api-base) "/")
                      :headers {"authorization" (string "Bot " token)
                                "user-agent" "Nodecode Discord Channel Lane"}
                      :redact [token]
                      :failure-message-fn discord-failure-message
                      :retry-after-fn discord-retry-after-ms))

# ------------------------------------------------------------ a row that asks

(defn- capped
  "TEXT as a field LIMIT characters long holds it: whole when it fits,
  else cut to make room for an ellipsis."
  [text limit]
  (if (> (code-point-count text) limit) (string (string/slice text 0 (code-point-offset text 0 (- limit 1))) "…") text))

(defn interaction-modal-plan
  "[PLAN true]: the answer a press on a row that asks for its text takes --
  the interaction's callback type 9, a modal named after ASK's label
  holding one line of text, its placeholder ASK's, whose submit carries the
  press's own data back as its custom_id -- or nil for a CANDIDATE that is
  no press on a choice. A modal is the one answer its press takes, inside
  the press's three seconds, so it is not retried."
  [candidate ask &named prompt]
  (def data (source-field candidate "press_data"))
  (def label (let [l (string/trim (or (ask "label") ""))] (if (empty? l) "Text" l)))
  (def placeholder (string/trim (or (ask "placeholder") "")))
  (def id (source-field candidate "interaction_id"))
  (def token (source-field candidate "interaction_token"))
  (when (and id token (get (candidate-source candidate) "pressed") (string? data) (<= 1 (length data) 100))
    (def input @{"type" 4 "custom_id" "text" "label" (capped label 45) "style" 1 "required" true "max_length" 4000})
    (unless (empty? placeholder) (put input "placeholder" (capped placeholder 100)))
    [(interaction-callback-plan id token
                                @{"type" 9
                                  "data" @{"custom_id" data "title" (capped label 45)
                                           "components" [@{"type" 1 "components" [input]}]}}
                                "interaction_modal" 3)
     true]))

# ------------------------------------------------------------ a thread read back
# Ported from rooms/nodecode-channel-discord (rest.lisp: thread-opening-plan;
# gateway.lisp: thread-opening-candidates). A lane opening in a thread the
# room never heard -- a person's, off the bot's own post -- reads what the
# thread held before its ask (the kit's thread-opening).

(def discord-thread-starter-type "THREAD_STARTER_MESSAGE: Discord's notice in a thread of the post it opened from." 21)

(defn thread-opening-plan
  "GET /channels/<thread>/messages?before=<message>: what THREAD-ID held
  before MESSAGE-ID, newest first, Discord's notice of the post it opened
  from among it. Retried: a read changes nothing."
  [thread-id message-id &named timeout-seconds]
  (rest-plan "GET" (string "/channels/" thread-id "/messages?before=" message-id "&limit=" thread-opening-messages)
             "read_thread" true timeout-seconds))

(defn thread-opening-candidates
  "The candidates BODY -- a thread's messages as thread-opening-plan reads
  them, newest first -- holds, oldest first: the post the thread opened
  from, which Discord's notice in the thread carries, then each message
  said there."
  [body bot-user-id]
  # A forum post's first message is the thread's own, its id the thread's,
  # and reads as any other; the notice of anything else is no line.
  # Snowflakes outgrow a double: their digits order them, the shorter first.
  (def messages (sort-by |(let [id (if (string? ($ "id")) ($ "id") "")] [(length id) id])
                         (filter dictionary? (if (indexed? body) body []))))
  (seq [message :in messages
        :let [said (if (= discord-thread-starter-type (message "type")) (message "referenced_message") message)
              candidate (and (dictionary? said) (discord-message-candidate said bot-user-id))]
        :when candidate]
    candidate))
