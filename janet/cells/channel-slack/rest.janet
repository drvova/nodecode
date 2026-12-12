# channel-slack/rest.janet -- Slack Web API request plans, the thread
# book, the executor that reads Slack's envelope.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (rest.lisp). Every Web API
# method is a POST (or, for a read, a GET) under https://slack.com/api/
# carrying the bot token as a bearer. Slack answers nearly every refusal as
# HTTP 200 with {"ok": false, "error": "..."}, so the executor reads the
# envelope: a 200 that says ok false is a failure naming Slack's error. A
# 429 carries Retry-After, which the kit's retry loop already reads.
#
# A message is posted as one markdown block, which renders the standard
# Markdown a model writes; `text' rides beside the blocks as the
# notification's words. The kit's controls ride under it as Block Kit
# blocks (control-blocks) whose press comes back as a block_actions
# envelope; a file goes in Slack's three upload steps, which the executor
# runs for an UPLOAD plan (run-upload).

(use-cell "channel-kit")
(use-organ "util")
(use-organ "json")

(def slack-api-base "https://slack.com/api")

(def slack-text-limit
  "The markdown block's own ceiling: 12,000 characters across a message's markdown blocks."
  12000)

# ------------------------------------------------------------ the thread book
# Which thread a message lives in, and which threads the bot speaks in. A
# reply goes in the thread its ask lives in, and a thread the bot answers
# in is one a person may go on in without mentioning it. Live-only, and
# bounded.

(def thread-book-cap "Entries either table holds before it starts over." 20000)

(defn make-thread-book
  "A thread book: :roots \"<channel>:<ts>\" -> the thread's first ts;
  :spoken \"<channel>:<root>\" -> true once the bot posted there."
  []
  @{:roots @{} :spoken @{}})

(defn book-key [channel ts] (string channel ":" ts))

(defn book-note
  "Set KEY to VALUE in TABLE, starting it over once it holds the cap."
  [table key value]
  (when (>= (length table) thread-book-cap) (table/clear table))
  (put table key value))

(defn note-thread-message
  "Remember that message TS in CHANNEL lives in the thread ROOT starts."
  [book channel ts root]
  (when (and channel ts root (not= ts root))
    (book-note (book :roots) (book-key channel ts) root)))

(defn thread-root
  "The first message of the thread TS in CHANNEL lives in, or nil."
  [book channel ts]
  (get (book :roots) (book-key channel ts)))

(defn bot-thread?
  "Whether the bot has posted in the thread ROOT starts in CHANNEL."
  [book channel root]
  (truthy? (get (book :spoken) (book-key channel root))))

(defn dm-channel?
  "Whether CHANNEL is a direct message: Slack's DM ids begin with D."
  [channel]
  (string/has-prefix? "D" (or channel "")))

(defn reply-thread
  "The thread a reply to REPLY-TO goes in: the thread REPLY-TO already lives
  in, else -- outside a DM -- the thread REPLY-TO starts; nil posts in the
  channel itself."
  [book target reply-to]
  (def channel (target :channel-id))
  (when reply-to
    (or (get (book :roots) (book-key channel reply-to))
        (unless (dm-channel? channel) reply-to))))

# ------------------------------------------------------------ plans

(defn api-plan
  "The POST of BODY to the Web API METHOD: 5xx and 429 retried when RETRY,
  LABEL naming it in audits and failure copy."
  [method body label &named retry timeout-seconds]
  (rest-plan "POST" (string "/" method) label retry (or timeout-seconds 30) body))

(defn- one-line [text]
  (string/join (filter |(not (empty? $)) (map string/trim (string/split "\n" (or text "")))) " "))

(defn- clip [text limit]
  (if (<= (length text) limit) text
    (let [cut (do (var i (- limit 3)) (while (and (> i 0) (= 0x80 (band (text i) 0xC0))) (-- i)) i)]
      (string (string/slice text 0 cut) "…"))))

# A line under a message's words drawn small and grey -- what the thread
# board says under its sections -- rides the text after this private-use
# character, which message-blocks draws as a context block.
(def footer-mark "Where a text's words end and its small grey footer starts." "\uE000")

(defn slack-answer-body
  "TEXT, FOOTER under it as small grey words."
  [text footer]
  (string text footer-mark footer))

(defn split-footer
  "[WORDS FOOTER]: TEXT before and after its footer mark, FOOTER nil when
  it carries none."
  [text]
  (def text (or text ""))
  (if-let [at (string/find footer-mark text)]
    [(string/slice text 0 at) (string/slice text (+ at (length footer-mark)))]
    [text nil]))

(defn notification-text
  "TEXT as the notification's words: one line, its footer a sentence after
  it, at most 1000 characters."
  [text]
  (def [words footer] (split-footer text))
  (clip (one-line (if footer (string words " " footer) words)) 1000))

(defn plain-text
  "TEXT as a Block Kit plain_text object, cut to LIMIT characters: Slack
  refuses a whole message over one that runs longer."
  [text limit]
  @{"type" "plain_text"
    "text" (if (<= (code-point-count text) (dec limit)) text
             (string (string/slice text 0 (code-point-offset text 0 (- limit 2))) "…"))})

(defn mrkdwn-escape
  "TEXT with the three characters Slack's mrkdwn reads as markup escaped."
  [text]
  (->> (or text "") (string/replace-all "&" "&amp;") (string/replace-all "<" "&lt;") (string/replace-all ">" "&gt;")))

(defn control-button
  "One kit button [LABEL DATA STYLE DISABLED] as a Block Kit button whose
  value carries DATA back on a press; INDEX tells it from the other
  elements on its message."
  [[label data style] index]
  (def b @{"type" "button" "action_id" (string "nodecode-" index) "text" (plain-text label 75) "value" data})
  (when (index-of style [:danger :primary]) (put b "style" (string style)))
  b)

(defn control-menu
  "One kit menu [:menu PLACEHOLDER OPTIONS] as a Block Kit static select:
  each option carries its data back as the picked value, the current one
  shown picked; an option whose data runs past 150 is left out. Nil for a
  menu with no option Slack would take."
  [menu index]
  (def options (seq [[label data description current] :in (menu 2) :when (<= 1 (length data) 150)]
                 (def o @{"text" (plain-text (if (empty? (or label "")) data label) 75) "value" data})
                 (when (and description (not (empty? description))) (put o "description" (plain-text description 75)))
                 [current o]))
  (unless (empty? options)
    (def kept (array/slice options 0 (min 100 (length options))))
    (def m @{"type" "static_select" "action_id" (string "nodecode-" index)
             "placeholder" (plain-text (or (menu 1) "Pick one") 150) "options" (map last kept)})
    (when-let [current (find first kept)] (put m "initial_option" (current 1)))
    m))

(defn actions-block
  "ELEMENTS side by side in one actions block, nil for none: Slack takes 25."
  [elements]
  (unless (empty? elements)
    @{"type" "actions" "elements" (array/slice elements 0 (min 25 (length elements)))}))

(defn control-blocks
  "CONTROLS as Block Kit blocks in order: a lone button or a row of them an
  actions block, a menu its static select in one; :clear or nil none. A
  disabled button is left out (Block Kit draws none); 48 blocks at most."
  [controls]
  (var index 0)
  (def blocks @[])
  (unless (= controls :clear)
    (each control (or controls [])
      (def block
        (cond
          (= :menu (first control)) (when-let [m (control-menu control (++ index))] (actions-block [m]))
          (keyword? (first control)) nil
          (actions-block (seq [b :in (if (string? (first control)) [control] control) :unless (get b 3)]
                           (control-button b (++ index))))))
      (when block (array/push blocks block))))
  (array/slice blocks 0 (min 48 (length blocks))))

(defn message-blocks
  "TEXT as one markdown block, none for blank text -- its footer, when it
  carries one, a context block under it -- CONTROLS' blocks after it."
  [text &opt controls]
  (def [words footer] (split-footer text))
  @[;(if (util/blank? words) [] [@{"type" "markdown" "text" words}])
    ;(if footer [@{"type" "context" "elements" [@{"type" "mrkdwn" "text" (clip (mrkdwn-escape footer) 2999)}]}] [])
    ;(control-blocks controls)])

(defn message-body
  "The members every post and edit carry: the channel, the blocks, and the
  notification's words."
  [target text &named thread controls]
  (def body @{"channel" (target :channel-id) "text" (notification-text text) "blocks" (message-blocks text controls)})
  (when thread (put body "thread_ts" thread))
  body)

(def upload-method "The method of a plan the Slack executor runs as Slack's upload steps." "UPLOAD")

# ------------------------------------------------------------ a card's pictures
# A turn's card shows the newest pictures the turn looked at (its :images)
# as image blocks under its words. Slack draws a block's picture from a
# file it holds, so each is uploaded once -- shared nowhere, the bot's own
# -- and named by its id on every post and edit after: a card edits every
# few seconds, and a picture sent again would be a new file each time. The
# pictures ride the plan's body under pictures-key, which the Slack
# executor turns into blocks (run-with-pictures) and never sends. Needs
# files:write; a picture that will not upload is left out.

(def pictures-key
  "The body member a card's post or edit carries its pictures in,
  [NAME PATH DESCRIPTION] each."
  "nodecode_pictures")

(def card-pictures-cap "Pictures the upload memory holds before it starts over." 500)
(def picture-strikes "Times Slack may refuse to draw a picture before it is left out." 3)

(def card-pictures
  "A card picture's path -> @{:id FILE-ID :strikes N}, the file Slack holds
  it as and the times Slack refused to draw it, or :refused for one left out."
  @{})

(defn note-pictures
  "BODY carrying CARD's pictures for the Slack executor to draw, when it has
  any. BODY."
  [body card]
  (when-let [images (and (dictionary? card) (card :images))]
    (unless (empty? images) (put body pictures-key images)))
  body)

(defn upload-private
  "Upload BYTES as NAME through RUN, shared nowhere: the bot's own, for a
  block to draw. Its id, or nil when a step failed."
  [run bytes name timeout]
  (def minted (run (api-plan "files.getUploadURLExternal" @{"filename" name "length" (length bytes)}
                             "picture_url" :timeout-seconds timeout)))
  (when (minted :ok)
    (def id (get (minted :body) "file_id"))
    (def url (get (minted :body) "upload_url"))
    (and id url
         ((run (rest-plan "POST" url "picture_bytes" true timeout
                          @{:multipart [["file" @{:filename name :content bytes :type "application/octet-stream"}]]})) :ok)
         ((run (api-plan "files.completeUploadExternal" @{"files" [@{"id" id "title" name}]}
                         "picture_share" :timeout-seconds timeout)) :ok)
         id)))

(defn upload-picture
  "The id of the file Slack holds the picture at PATH as -- uploaded now,
  as NAME, when it holds none -- or nil for a picture left out: one whose
  file is gone, that would not upload, or that Slack would not draw."
  [run path name timeout]
  (def known (card-pictures path))
  (cond (= known :refused) nil
        known (known :id)
        (let [bytes (and path (util/file? path) (try (slurp path) ([_] nil)))
              id (and bytes (upload-private run (string bytes) name timeout))]
          (when (>= (length card-pictures) card-pictures-cap) (table/clear card-pictures))
          (put card-pictures path (if id @{:id id :strikes 0} :refused))
          id)))

(defn strike-picture
  "Slack refused once more to draw the picture at PATH: left out from the
  picture-strikes-th time."
  [path]
  (def known (card-pictures path))
  (when (dictionary? known)
    (put card-pictures path (if (>= (inc (known :strikes)) picture-strikes)
                              :refused
                              @{:id (known :id) :strikes (inc (known :strikes))}))))

(defn plan-with-pictures
  "PLAN's request with SHOWN -- [PATH ID ALT] each -- as image blocks under
  its words and above its buttons, its pictures member gone."
  [plan shown]
  (def body (tabseq [[k v] :pairs (plan :body) :unless (= k pictures-key)] k v))
  (def blocks (or (body "blocks") @[]))
  (def at (or (find-index |(not (index-of ($ "type") ["markdown" "context"])) blocks) (length blocks)))
  (def images (seq [[_ id alt] :in shown]
                @{"type" "image" "slack_file" @{"id" id} "alt_text" (clip alt 1999)}))
  (put body "blocks" @[;(slice blocks 0 at) ;images ;(slice blocks at)])
  (merge plan @{:body body}))

(defn run-with-pictures
  "Run PLAN, a card's post or edit carrying its pictures, through RUN: each
  picture uploaded once (upload-picture) and drawn under the card's words.
  Refused for its pictures (invalid_blocks: a file not ready yet, or not
  one Slack draws), the card goes again without them, and a picture
  refused picture-strikes times is left out from then on."
  [run plan]
  (def timeout (plan :timeout-seconds))
  (def shown (seq [[name path description] :in ((plan :body) pictures-key)
                   :let [id (upload-picture run path name timeout)] :when id]
               [path id (or description name)]))
  (def result (run (plan-with-pictures plan shown)))
  (if (and (not (empty? shown)) (not (result :ok)) (string/find "invalid_blocks" (or (result :error) "")))
    (do (each picture shown (strike-picture (picture 0)))
      (run (plan-with-pictures plan [])))
    result))

(defn upload-plan
  "The plan that shares FILES ({:name :content :type}) where TARGET is --
  in THREAD when given -- COMMENT the words above them; MESSAGE, a
  chat.postMessage body, is posted first and the files go under it.
  Retried step by step."
  [target files &named thread comment message label timeout-seconds]
  (def body @{"channel_id" (target :channel-id) "files" files})
  (when thread (put body "thread_ts" thread))
  (when comment (put body "initial_comment" comment))
  (when message (put body "message" message))
  @{:method upload-method :path "/files.completeUploadExternal" :body body :headers {}
    :timeout-seconds (or timeout-seconds 60) :retry-server-errors true :audit-label (or label "send_file")})

(defn message-plan
  "One chat.postMessage of CHUNK, in the thread REPLY-TO lives in or starts
  (reply-thread); every chunk of one post goes in the same thread, CONTROLS
  under the words they ride, FILES uploaded under the first chunk. A turn's
  CARD goes as its words, labelled send_card. Slack has no silent message,
  so PING changes nothing. Posting in a thread notes that the bot speaks
  there. Retried: a post that fails is an answer lost."
  [book target chunk &named reply-to ping mentions timeout-seconds controls files card]
  (def thread (reply-thread book target reply-to))
  (def channel (target :channel-id))
  (when thread (book-note (book :spoken) (book-key channel thread) true))
  (def body (note-pictures (message-body target (chunk :text) :thread thread :controls controls) card))
  (def label (cond card "send_card"
                   (> (chunk :total) 1) (string "send_message_chunk_" (chunk :index) "_of_" (chunk :total))
                   "send_message"))
  (if (and files (not (empty? files)))
    (upload-plan target files :thread thread :message body :label label :timeout-seconds (max 60 (or timeout-seconds 0)))
    (api-plan "chat.postMessage" body label :retry true :timeout-seconds timeout-seconds)))

(defn file-plan
  "One file shared where TARGET is, in the thread REPLY-TO lives in or
  starts, CONTENT the words above it. A voice reply's Ogg Opus is shared as
  the audio file it is: Slack has no voice message a bot can send."
  [book target file &named content reply-to voice timeout-seconds]
  (def thread (reply-thread book target reply-to))
  (when thread (book-note (book :spoken) (book-key (target :channel-id) thread) true))
  (upload-plan target [file] :thread thread :comment (and content (not (empty? content)) content)
               :label (if voice "send_voice" "send_file") :timeout-seconds (max 60 (or timeout-seconds 0))))

(defn edit-plan
  "chat.update: the status line settled in place, its buttons with it.
  RETRY opts into 5xx/429 retries."
  [target message-id text &named retry timeout-seconds controls card]
  # A CARD goes as its words and its pictures, every one named again
  # (run-with-pictures): what the message held is the executor's to know.
  (def body (note-pictures (message-body target text :controls controls) card))
  (put body "ts" message-id)
  (api-plan "chat.update" body "edit_message" :retry (truthy? retry) :timeout-seconds timeout-seconds))

(defn ack-plan
  "A control PRESS's answer to the presser alone: TEXT as an ephemeral
  message where the press was made (chat.postEphemeral); nothing without
  TEXT, the socket's acknowledgement having answered the press. Not retried."
  [press &named text timeout-seconds]
  (when text
    (def body @{"channel" (press :channel-id) "user" (press :user-id)
                "text" (clip (one-line text) 1000) "blocks" (message-blocks text)})
    (when (press :thread-id) (put body "thread_ts" (press :thread-id)))
    [(api-plan "chat.postEphemeral" body "control_ack" :timeout-seconds timeout-seconds)]))

(defn delete-plan
  "chat.delete -- retiring a status line once the answer it stood in for has
  landed. Retried: a status line outliving its answer is a duplicate."
  [target message-id &named timeout-seconds]
  (api-plan "chat.delete" @{"channel" (target :channel-id) "ts" message-id}
            "delete_message" :retry true :timeout-seconds timeout-seconds))

(defn typing-plan
  "assistant.threads.setStatus: `is working...' under the thread the answer
  will land in, or nil where the answer lands in the channel itself -- a DM
  -- since Slack shows the status only in a thread. Not retried."
  [book target &named timeout-seconds]
  (when-let [thread (reply-thread book target (target :message-id))]
    (api-plan "assistant.threads.setStatus"
              @{"channel_id" (target :channel-id) "thread_ts" thread "status" "is working..."}
              "typing_indicator" :timeout-seconds timeout-seconds)))

(def reaction-names
  "Slack names a reaction by its emoji name: the kit's glyphs -- seen, done,
  failed -- spelled that way."
  {"👀" "eyes" "✅" "white_check_mark" "❌" "x"})

(defn reaction-name
  "EMOJI as Slack names it: the kit's glyph through the table, a name as is."
  [emoji]
  (or (reaction-names emoji) (string/trim emoji ":")))

(defn reaction-plans
  "The bot's one reaction on MESSAGE-ID: PREVIOUS removed first -- Slack
  stacks reactions -- then EMOJI added, or nothing added for nil. Retried:
  the mark holds for the whole turn."
  [target message-id emoji &opt previous timeout-seconds]
  (defn plan [method glyph label]
    (api-plan method @{"channel" (target :channel-id) "timestamp" message-id "name" (reaction-name glyph)}
              label :retry true :timeout-seconds timeout-seconds))
  (unless (= previous emoji)
    (array/concat @[]
                  (if previous [(plan "reactions.remove" previous "remove_reaction")] [])
                  (if emoji [(plan "reactions.add" emoji "add_reaction")] []))))

(def socket-hold
  "The hold on a slash command's answer, which the socket's acknowledgement
  already is: Slack keeps a response_url open half an hour. Executing it is
  done (wrap-slack-executor)."
  (rest-plan "POST" "/" "respond_hold" false 30))

(defn respond-plan
  "The answer to a slash command or a press, through the response_url it
  arrived with. A command's answer goes in the channel for everyone to
  read, or, PRIVATE, to the person who asked alone (ephemeral); a press's
  answer becomes the message pressed -- unless it is PRIVATE and that
  message is the channel's. CONTROLS ride under it. With TEXT nil, the
  hold the kit asks for first, which the socket's acknowledgement already
  is. Nil for anything else, which is answered as a reply."
  [candidate text &named private timeout-seconds controls]
  (def url (source-field candidate "response_url"))
  (def pressed (candidate-pressed? candidate))
  (def seen-by-one (= true (get (candidate-source candidate) "card_ephemeral")))
  (cond (nil? url) nil
        (nil? text) socket-hold
        (let [body @{"response_type" (if private "ephemeral" "in_channel")
                     "text" (notification-text text)
                     "blocks" (message-blocks text controls)}]
          (when (and pressed (or seen-by-one (not private))) (put body "replace_original" true))
          (rest-plan "POST" url "respond" true (or timeout-seconds 30) body))))

(defn slack-message-id
  "The ts of the message a chat.postMessage execution created."
  [body]
  (and (dictionary? body) (body "ts")))

(defn slack-address
  "The address-book key for one Slack message: its ts is unique within its
  channel, so the channel rides in the key."
  [target message-id]
  (book-key (target :channel-id) message-id))

# ------------------------------------------------------------ the executor

(def settled-errors
  "Slack errors that mean the state asked for is the state there: a reaction
  already on or already off, a status line already gone."
  ["already_reacted" "no_reaction" "message_not_found"])

(defn slack-failure-message
  "One failed call in words: Slack's error code when the envelope names one."
  [plan status detail]
  (string "slack " (plan :audit-label) " failed with status " status ": " detail))

(defn run-upload
  "Run an UPLOAD plan through RUN, the Slack executor's own: the message it
  carries posted first; then, file by file, a link minted
  (files.getUploadURLExternal) and the bytes sent to it; then one share of
  them all (files.completeUploadExternal), under the message, in its
  thread. The message's execution when the plan carries one, else the
  share's; the first failure when a step fails."
  [run plan]
  (def body (plan :body))
  (def timeout (plan :timeout-seconds))
  (def message (body "message"))
  (def posted (and message (run (api-plan "chat.postMessage" message (plan :audit-label) :retry true :timeout-seconds timeout))))
  (if (and posted (not (posted :ok)))
    posted
    (do
      (var failed nil)
      (def shared-files @[])
      (each file (body "files")
        (unless failed
          (def content (string (file :content)))
          (def minted (run (api-plan "files.getUploadURLExternal"
                                     @{"filename" (or (file :name) "file") "length" (length content)}
                                     "upload_url" :retry true :timeout-seconds timeout)))
          (if (not (minted :ok))
            (set failed minted)
            (let [sent (run (rest-plan "POST" (get (minted :body) "upload_url") "upload_bytes" true timeout
                                       @{:multipart [["file" @{:filename (or (file :name) "file") :content content
                                                               :type (or (file :type) "application/octet-stream")}]]}))]
              (if (not (sent :ok))
                (set failed sent)
                (array/push shared-files @{"id" (get (minted :body) "file_id") "title" (or (file :name) "file")}))))))
      (or failed
          (let [share @{"files" shared-files "channel_id" (body "channel_id")}
                thread (or (and message (message "thread_ts")) (body "thread_ts"))]
            (when thread (put share "thread_ts" thread))
            (when (body "initial_comment") (put share "initial_comment" (body "initial_comment")))
            (def shared (run (api-plan "files.completeUploadExternal" share "share_files" :retry true :timeout-seconds timeout)))
            (if (and posted (shared :ok)) posted shared))))))

(defn wrap-slack-executor
  "An executor speaking Slack's envelope in the kit's terms: a 200 that says
  ok false fails with Slack's error, the errors that mean `already so'
  succeed, a plan that is nil -- a typing beat Slack cannot show -- or the
  socket's hold on a command's answer is done, and an UPLOAD plan runs as
  Slack's upload steps."
  [inner]
  (def wrapped @{:inner inner})
  (defn run [plan]
    (cond
      (or (nil? plan) (= plan socket-hold)) @{:ok true :status 200 :attempts 0 :retry-delays @[]}
      (= upload-method (plan :method)) (run-upload run plan)
      (and (dictionary? (plan :body)) ((plan :body) pictures-key)) (run-with-pictures run plan)
      (let [result (execute-plan inner plan)
            body (result :body)
            code (and (dictionary? body) (= false (get body "ok"))
                      (let [e (body "error")] (if (string? e) e "error")))]
        (when (and (result :ok) code)
          (if (index-of code settled-errors)
            (put result :body nil)
            (do (put result :ok false)
              (put result :error (slack-failure-message plan (result :status) code)))))
        result)))
  (put wrapped :run run)
  wrapped)

(defn make-slack-executor
  "The live executor: the Web API under API-BASE with TOKEN as the bearer,
  which never reaches a failure text."
  [&named api-base token]
  (wrap-slack-executor
    (make-http-executor :base-url (string/trimr (or api-base slack-api-base) "/")
                        :headers {"authorization" (string "Bearer " token)}
                        :redact [token]
                        :failure-message-fn slack-failure-message)))

# ------------------------------------------------------------ a row that asks

(def ask-callback
  "The callback_id of the modal a row that asks for its text opens, by
  which its submit is known."
  "nck-ask")

(defn ask-modal-plan
  "[PLAN true]: how a press on a row that asks for its text asks for it --
  views.open with the press's trigger_id, a modal named after ASK's label
  holding one line of text, its placeholder ASK's; where the card was and
  the press's own return path ride in its private_metadata, so its submit
  comes back as the row's line answered in place of the card -- or nil for
  a candidate no press made. A trigger opens a view for three seconds
  once: not retried."
  [candidate ask &named prompt]
  (defn plain [text limit] @{"type" "plain_text" "text" (clip text limit)})
  (def source (or (get candidate "source") {}))
  (def trigger (source "trigger_id"))
  (def label (let [l (string/trim (or (ask "label") ""))] (if (empty? l) "Text" l)))
  (def verb (string/trim (or (ask "verb") "")))
  (def placeholder (string/trim (or (ask "placeholder") "")))
  (when (and trigger (source "pressed"))
    (def kept @{"data" (source "press_data") "channel" (source "channel_id")})
    (each [k f] [["thread" "thread_id"] ["card" "reply_to_message_id"] ["response_url" "response_url"]]
      (when (source f) (put kept k (source f))))
    (when (= true (source "card_ephemeral")) (put kept "card_ephemeral" true))
    (def element @{"type" "plain_text_input" "action_id" "text"})
    (unless (empty? placeholder) (put element "placeholder" (plain placeholder 150)))
    [(api-plan "views.open"
               @{"trigger_id" trigger
                 "view" @{"type" "modal" "callback_id" ask-callback
                          "private_metadata" (json/encode kept)
                          "title" (plain label 24)
                          "submit" (plain (if (empty? verb) "Run"
                                            (string (string/ascii-upper (string/slice verb 0 1)) (string/slice verb 1)))
                                          24)
                          "close" (plain "Cancel" 24)
                          "blocks" [@{"type" "input" "block_id" "ask" "label" (plain label 2000) "element" element}]}}
               "views_open" :timeout-seconds 3)
     true]))
