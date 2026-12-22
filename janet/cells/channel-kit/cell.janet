# channel-kit/cell.janet -- the kit as a cell: /channels, the room
# commands, the control routes a setup drives, the page's voice input
# (/api/transcribe), the lane's harness text, and the one door every
# adapter starts through.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (cell.lisp, setup.lisp,
# transcribe.lisp).  Its declared sections are offered to the core's
# settings routes (settings.janet) while it runs. An adapter cell
# (channel-telegram, channel-slack, ...) requires this one, binds its public
# definitions with (use-cell "channel-kit"), and starts with
# (start-channel-cell ID SECTION START PROBE) from its own :start: the kit
# reads the section, refuses what is incomplete, holds the token's lease and
# accounts for the adapter on /channels. A started bot asks the organism to
# keep running (organism/keep-running): it answers while no shell is open.

(def adapters
  "Channel id -> {:probe (fn [section] text-or-[text summary])}: every
  adapter cell started in this organism."
  @{})

(defn- configured-ids []
  (def channels (config/get-in ["channels"]))
  (if (dictionary? channels) (sort (filter string? (keys channels))) @[]))

(defn channels-report
  "/channels: every configured or started adapter's row."
  []
  (def ids (sort (distinct [;(configured-ids) ;(keys adapters) ;(keys adapter-status)])))
  (def lines
    (seq [id :in ids
          :let [status (adapter-status id)
                section (config/get-in ["channels" id])]
          :when (not (and (dictionary? section) (= false (section "enabled")) (nil? status)))]
      (cond status (channel-status-line id status)
            (adapters id) (string id ": unconfigured")
            (string id ": no adapter — channels." id " is configured but no channel-" id
                    " cell is installed: nodecode add channel-" id))))
  (if (empty? lines) "no channel adapters running" (string/join lines "\n")))

(defn channels-json-answer
  "/api/channels's listing: one row per adapter, and TEXT when a verb said one."
  [&opt text]
  (def rows ((channels-json) "channels"))
  (each id (keys adapters)
    (unless (find |(= id ($ "id")) rows) (array/push rows @{"id" id "state" "unconfigured"})))
  (def out @{"channels" rows "pairing" (pairing-json)})
  (when text (put out "text" text))
  out)

(defn probe
  "What CHANNEL-ID's configured token can see -- its identity, the places it
  may speak -- as text; never the token."
  [channel-id &opt section]
  (def section (or section (config/get-in ["channels" channel-id])))
  (def adapter (adapters channel-id))
  (cond
    (not (dictionary? section))
    (string "channels." channel-id " is absent: write the section first, (config-set '(\"channels\" \"" channel-id
            "\") '(...)); the adapter folder's config.example.jsonc shows it")
    (nil? adapter) (string "channels." channel-id ": no adapter is loaded; nodecode add channel-" channel-id)
    (try (let [r ((adapter :probe) section)] (if (indexed? r) (r 0) r))
      ([e] (string "channels." channel-id ": " (refusal-text e))))))

(def- stopped-sections
  "Channel id -> the section declaration its adapter's stop took back: a
  cell stopped and started again without loading anew (a snapshot's
  quiesce and revive) runs only its :start, so the start declares it again."
  @{})

(defn start-channel-cell
  "The one door an adapter starts through, from its cell's :start: SECTION
  read from config.jsonc as it is now. Absent: the channel reads
  unconfigured with what its declared section needs. \"enabled\": false: no
  row at all. Incomplete or refused: :refused with the reason. Else the
  token's lease is taken and START (fn [section]) runs, its stop thunk
  returned. PROBE answers what the token can see, started or not."
  [id start probe-fn]
  (put adapters id @{:probe probe-fn})
  (def section (config/get-in ["channels" id]))
  (def declared (or (find-section ["channels" id])
                    (when-let [d (stopped-sections id)] (put sections (d :key) d) d)))
  (put stopped-sections id nil)
  (def stop
    (cond
      (not (dictionary? section))
      (do (set-channel-status id :state :unconfigured
                              :detail (if declared (section-summary declared nil)
                                        (string "channels." id " is absent; the adapter declares no section")))
        nil)
      (not (config-boolean section "enabled" true))
      (do (clear-channel-status id) nil)
      (try
        (do
          (when (and declared (not (empty? (section-problems declared section))))
            (config-error (section-summary declared section)))
          (def lease (take-channel-lease id section))
          (def stop (try (start section) ([e] (release-channel-lease lease) (error e))))
          # A bot answers whether or not a shell is open: the organism
          # outliving its last shell is the kernel's to arrange, once.
          (organism/keep-running (string "the " (string/ascii-upper (string/slice id 0 1)) (string/slice id 1) " bot"))
          (fn [] (try (when (function? stop) (stop)) ([e] (eprint "channel " id " stop: " e)))
            (release-channel-lease lease)))
        ([e] (set-channel-status id :state :refused :detail (refusal-text e)) nil))))
  # The adapter declared its section as its cell loaded; it goes with the
  # cell, so a stopped adapter's section is not still asked for, and comes
  # back when the same cell starts again.
  (fn []
    (when stop (stop))
    (put adapters id nil)
    (put stopped-sections id (find-section ["channels" id]))
    (undefine-section ["channels" id])
    (clear-channel-status id)))

# ------------------------------------------------------------ commands

# ------------------------------------------------------------ the setup card
# Ported from rooms/nodecode-channel-kit (host.lisp: *setup-cards*,
# setup-owner-p, setup-command; panels.lisp: channels-panel). /channels
# setup typed in a channel's room draws the card its platform registers --
# Discord's own pickers (channel-discord/setup-card.janet) -- for whom may
# open it; typed anywhere else it says each channel section's setup.

(def setup-cards
  "Platform id -> {:card (fn [host target words source]) :owner? (fn [host
  user-id])}: the card /channels setup draws there, answering its words or
  [TEXT CONTROLS], and, for a room that declares no operators, who owns the
  bot."
  @{})

(defn setup-owner?
  "Whether USER-ID may open HOST's setup card: one of its operators, or, in
  a room that declares none, whom the platform names the bot's owner."
  [host user-id]
  (truthy? (and (string? user-id)
                (or (operator? host user-id)
                    (and (empty? (host :owners))
                         (when-let [owner? (get-in setup-cards [(get-in host [:platform :id]) :owner?])]
                           (owner? host user-id)))))))

(defn- known-channels
  "Every channel a cell here or in this build carries, whatever its state,
  as [id running]: running while its cell is loaded and declares its section."
  []
  (sort (seq [id :in (distinct (seq [name :in [;(keys (cells/state :cells)) ;(keys cells/shipped)]
                                     :when (and (string/has-prefix? "channel-" name) (not= name "channel-kit"))]
                                 (string/slice name 8)))]
          [id (and (= :loaded (get-in cells/state [:cells (string "channel-" id) :status]))
                   (truthy? (sections (string "channels." id))))])))

(defn- off-channel-line [id]
  (string "channels." id ": off · /gateway setup " id " sets it up"))

(defn setup-command
  "/channels setup WORDS in the room SESSION-ID is: the card its platform
  draws (setup-cards), for whom may open it (setup-owner?); typed outside
  every room, the options of the channel WORDS names, or each channel's
  one-line state."
  [words session-id]
  (def [host target] (or (and session-id (room-host session-id)) [nil nil]))
  (def platform (and host (host :platform)))
  (def card (and platform (get-in setup-cards [(platform :id) :card])))
  (def source (dyn :nck/command-source))
  (def user (and (dictionary? source) (source "user_id")))
  (cond
    (and (nil? host) (nil? source))
    (let [known (known-channels)
          channels (map first known)
          word (when-let [w (first words)] (string/ascii-lower w))
          found (when word (find |(= word ($ 0)) known))]
      (cond
        # One channel: words after it are refused, as /cron's and /wake's are.
        (and found (> (length words) 1))
        (error (verbs/extra-words-text "setup" (array/slice words 1) "/channels setup takes one channel"))
        (and found (found 1))
        (let [decl (sections (string "channels." word))]
          (string (section-summary decl (config/get-in (decl :path))) "\n" (section-text decl)))
        found (off-channel-line word)
        # Refused, not answered: a shell keeps the line it typed.
        word (error (verbs/no-such-text "channel" (first words) (string "setup takes " (verbs/joined channels))
                                        :near (get (verbs/resolve-choice word channels) 1)
                                        :command "channels"))
        (string (string/join (seq [[c running] :in known :let [d (sections (string "channels." c))]]
                               (if running (section-summary d (config/get-in (d :path))) (off-channel-line c)))
                             "\n")
                "\n/channels setup CHANNEL shows one channel's options; /gateway setup sets one up.")))
    (nil? host) "setting a channel up runs in a room of the channel it sets up; `nodecode gateway setup' sets one up from a terminal"
    (nil? card) (string (platform :name) " has no setup card: `nodecode gateway setup " (platform :id) "' sets it up from a terminal")
    (not (setup-owner? host user)) "Only this bot's owner can set it up."
    (card host target words source)))

(defn channels-panel
  "The dialog bare /channels answers in SESSION-ID: the setup card where a
  channel's room asks, a pairing code let in, who is paired, and a row per
  paired person that takes their pairing back."
  [session-id]
  (cells/list-dialog
    :title "Channels" :summary (string (length hosts) " channel" (if (= 1 (length hosts)) "" "s") " running")
    :rows [;(if (and session-id (room-host session-id))
              [(cells/run-row "Set this channel up" "/channels setup" :detail "where it answers and who may use it")]
              [])
           (cells/ask-row "Let someone in" "Pairing code" "/channels pair"
                          :placeholder "the code the bot gave them" :verb "pair"
                          :detail "a person the bot does not know yet")
           (cells/run-row "Who is paired" "/channels paired" :detail "and how many codes wait")
           ;(seq [id :in (sort (keys hosts)) person :in (paired id)
                  :let [pid (person "id")]]
              (cells/run-row (string "Take back " (or (person "name") pid)) (string "/channels unpair " pid)
                             :detail (string id ", id " pid)))]))

(defn channels-command
  "/channels ARGS in the room SESSION-ID is: typed alone or as status, the
  status report and its panel; else the setup card (setup-command), or the pairing verbs
  -- pair CODE, unpair USER, paired."
  [args &opt session-id]
  (def [words unclosed] (verbs/typed-words args))
  (when unclosed (error unclosed))
  # Begun (`sta') as every command's choice is read.
  (def verb (when-let [w (first words)]
              (or (first (verbs/resolve-choice w ["status" "setup" "pair" "unpair" "paired"])) (string/ascii-lower w))))
  (case verb
    nil [(channels-report) (channels-panel session-id)]
    "setup" (setup-command (array/slice words 1) session-id)
    # Refused, not answered: a room says `/channels: …' and a shell keeps the line.
    "pair" (case (length words)
             1 (error (verbs/missing-word-text "pair" "a code" "/channels pair CODE"))
             2 (if-let [why (pair-refusal (words 1))] (error why) (pair (words 1)))
             (error (verbs/extra-words-text (first words) (array/slice words 2) "/channels pair takes one code")))
    "unpair" (case (length words)
               1 (error (verbs/missing-word-text "unpair" "a user id" "/channels unpair USER"))
               2 (if-let [why (unpair-refusal (words 1))] (error why) (unpair (words 1)))
               (error (verbs/extra-words-text (first words) (array/slice words 2) "/channels unpair takes one user id")))
    # status is the bare report by name, as the command's description offers it.
    "status" (if (= 1 (length words)) [(channels-report) (channels-panel session-id)]
               (error (verbs/extra-words-text (first words) (array/slice words 1) "/channels status takes nothing after it")))
    "paired" (if (= 1 (length words)) (pairing-report)
               (error (verbs/extra-words-text (first words) (array/slice words 1) "/channels paired takes nothing after it")))
    (error (verbs/no-choice-text "channels" (first words) ["status" "setup" "pair CODE" "unpair USER" "paired"]))))

(defn room-commands
  "What a room may run, [[name description] ...]: the kit's own commands,
  then every other cell's, by name. A platform's command menu is this list."
  []
  (def own [["help" "what you can run here"] ["stop" "stop the turn running in this room"]
            ["channels" "the channel adapters and pairing"]
            ["models" "the model this room runs on, and picking one for it alone"]
            ["think" "the reasoning effort this room's asks use"]])
  (def others (seq [[n c] :pairs (cells/state :commands) :when (not (index-of n ["channels" "stop" "help" "models" "think"]))]
                [n (or (c :description) "")]))
  [;own ;(sort-by first others)])

(set room-command-catalog room-commands)

(defn- room-help [host]
  (string/join (map (fn [[n d]] (string "/" n " — " d)) (room-commands)) "\n"))

(defn command-source
  "The source of the candidate whose slash command is running, or nil
  outside a room: who typed it, where."
  []
  (dyn :nck/command-source))

(defn slash-answer
  "[TEXT DIALOG]: the command NAME a cell declared, run with ARGS in ROOM;
  DIALOG nil when it answers words alone."
  [name args room]
  (def c (get-in cells/state [:commands name]))
  (unless c (errorf "no command /%s" name))
  (def v ((c :fn) args room))
  (cond
    (and (indexed? v) (not (string? v)) (= 2 (length v)) (or (nil? (v 1)) (and (dictionary? (v 1)) ((v 1) :dialog))))
    [(string (or (v 0) "")) (v 1)]
    # A card the command offered beside its words: [TEXT CONTROLS], or
    # [TEXT :clear] for words that take a card's controls away.
    (and (indexed? v) (not (string? v)) (= 2 (length v)) (or (indexed? (v 1)) (= :clear (v 1))))
    [(string (or (v 0) "")) @{:controls (v 1)}]
    [(if (nil? v) "" (string v)) nil]))

(defn command-answer
  "LINE (/NAME ARGS) run in ROOM for CANDIDATE: its words, or [TEXT
  CONTROLS] -- where the platform's messages carry choices, the dialog it
  answers a shell with drawn as a card on the view PRESS opens, and words
  alone said over the card PRESS was on, read again."
  [host candidate name args room press]
  (def line (string "/" name (if (empty? args) "" (string " " args))))
  (def [text dialog] (slash-answer name args room))
  (def cards (get-in host [:platform :choices]))
  (def back (and press (press "back")))
  (cond
    (and dialog (dialog :controls)) (if cards [text (dialog :controls)] text)
    (and cards dialog)
    (let [[card controls] (dialog-card dialog line :page (and press (press "page"))
                                       :back back :back-page (and press (press "back_page")))]
      [(if (util/blank? text) card (string text "\n\n" card)) controls])
    (and cards back)
    (let [[bname bargs] (let [body (string/slice back 1) sp (string/find " " body)]
                          (if sp [(string/slice body 0 sp) (string/slice body (inc sp))] [body ""]))
          under (try ((slash-answer bname bargs room) 1) ([_] nil))]
      (if under
        (let [[card controls] (dialog-card under back :page (press "back_page"))]
          [(string text "\n\n" card) controls])
        text))
    (if dialog (cells/run-command name args room) text)))

(set run-room-command
  (fn [host candidate name args room]
    (def target (channel-target candidate))
    (def source (candidate-source candidate))
    (def press (and (get-in host [:platform :choices]) (candidate-press candidate)))
    (ensure-room room :parent (room-parent-session-id host target) :cwd (host :cwd))
    (def agent (agent-of host ((agent-for host room target source) 0)))
    # The room's own session names the model its lanes run on, so what a
    # command reads of it is that model's before the room has run an ask.
    (try (pin-room-model host room room target agent) ([_] nil))
    (with-dyns [:nck/command-source source]
      (cond
        (and press (press "confirm")) (confirm-card (string "/" name (if (empty? args) "" (string " " args))) press)
        (= name "help") (room-help host)
        (= name "stop") ((stop-room-turn room) 1)
        (= name "models") (room-models-command host room target agent args)
        (index-of name ["think" "effort"]) (room-effort-command host room target agent args)
        (command-answer host candidate name args room press)))))

# ------------------------------------------------------------ routes

# Each route takes the request (cells/find-route): its :query decoded, its
# :data the JSON body.

(defn channels-route-get [req] (channels-json-answer))

(defn channels-route-post
  "POST /api/channels ?op=restart | probe&id | pair&code | unpair&user."
  [req]
  (def query (or (req :query) {}))
  (def op (query "op"))
  (case op
    "probe" @{"text" (probe (query "id"))}
    "pair" (channels-json-answer (pair (query "code")))
    "unpair" (channels-json-answer (unpair (query "user")))
    "restart" (do (cells/restart-cells "channel-kit") (channels-json-answer))
    (error (string "channels: no op " (string/format "%j" op) "; restart, probe, pair or unpair"))))

# The declared sections (config.janet's `define-section`, the adapters'
# among them) are served by the core's settings route with its own:
# /api/gateway/config and /config/probe (settings.janet), offered while the
# kit runs.

(defn kit-sections
  "Every channel section declared now, as the core's settings read them."
  []
  (seq [d :in (values sections)] (merge d {:owner "channel-kit"})))

# The page's voice input reads through the same engine a channel's voice
# message goes through (speech.janet): one transcription section serves
# both, and a recording from the page never goes anywhere a channel's would
# not.  Upstream: the kit's transcribe.lisp TRANSCRIBE-ROUTE.

(defn transcriber-readiness
  "[READY ENGINE WHY]: whether a recording sent now would be read, by which
  engine -- hosted for transcription.base_url, local for the local one --
  and, when it would not, why, in words the page can show."
  []
  (def section (transcription-section))
  (cond (not (config-boolean section "enabled" true))
        [false nil "transcription is off here (transcription.enabled is false)"]
        (config-string section "base_url") [true "hosted" nil]
        (try (local-transcriber) ([_] nil)) [true "local" nil]
        [false "local" "no transcriber here yet: name a hosted one under transcription in config.jsonc (base_url, model and its key), or ask the agent to install the local one (about 510 MB, needs ffmpeg)"]))

(defn- recording-refused [status code message]
  # The gateway's answer shape (gateway/response), built here: the kit
  # loads where no gateway does.
  @{:response true :status status :body @{"error" @{"code" code "message" message}} :headers @{}})

(defn transcribe-route
  "/api/transcribe, the page's voice input: GET answers {ready, engine, why,
  max_seconds}; POST, a recording as the body and ?seconds=N its length
  when the page knows it, answers {text, seconds}: the words it says, \"\"
  for none."
  [req]
  (def max-seconds (config-integer (transcription-section) "max_seconds" transcription-max-seconds))
  (case (req :method)
    "GET" (let [[ready engine why] (transcriber-readiness)]
            @{"ready" ready "engine" (or engine :null) "why" (or why :null) "max_seconds" max-seconds})
    "HEAD" (let [[ready engine why] (transcriber-readiness)]
             @{"ready" ready "engine" (or engine :null) "why" (or why :null) "max_seconds" max-seconds})
    "POST" (let [declared (get-in req [:query "seconds"])
                 seconds (when declared (let [n (scan-number declared)] (when (int? n) n)))
                 octets (or (req :body) "")
                 [ready _ why] (transcriber-readiness)
                 container (audio-container octets)]
             (cond
               (> (length octets) audio-max-bytes)
               (recording-refused 413 "too_large"
                                  (string "over the " (image/commas audio-max-bytes) "-byte ceiling one recording may take"))
               (empty? octets) (recording-refused 400 "empty" "the recording is empty")
               (not ready) (recording-refused 503 "no_transcriber" why)
               (not container)
               (recording-refused 415 "not_audio" "not a recording this can read (ogg, webm, wav, flac, mp3, aac or mp4)")
               (transcription-refusal seconds)
               (recording-refused 413 "too_long" (transcription-refusal seconds))
               (let [[ok v] (try [true (transcribe-audio octets container :seconds seconds)] ([e] [false e]))]
                 (if ok
                   @{"text" (string/trim (or (v 0) "")) "seconds" (or (v 1) seconds :null)}
                   (recording-refused 502 "transcription_failed" (string v))))))
    (recording-refused 405 "method" "GET asks whether voice is read here; POST sends a recording")))

# ------------------------------------------------------------ the cell

(define-cell channel-kit
  :section ["channels"]
  :command ["channels" (fn [args sid] (channels-command args sid))
            "The channel adapters: status, setup, pair CODE, unpair USER, paired"
            :args "[status|setup CHANNEL|pair CODE|unpair USER|paired]"]
  :command ["sethome" (fn [args sid] (sethome-command args sid))
            "Make this channel the bot's home: restarts, pairing requests and refusals are said here"
            :args "[here|off]"]
  :command ["agent" (fn [args sid] (agent-command args sid (command-source)))
            "Which agent answers here, and handing this room to another"
            :args "[NAME|default]"]
  :command ["threads" (fn [args sid] (board-command args sid))
            "Every open thread, by who moves next"]
  :command ["voice" (fn [args sid] (voice-command args sid))
            "How this room's answers come back: words only (off), a voice message for voice notes (on) or for every answer (tts); replies says which is set"
            :args "[on|tts|off|replies]"]
  :route ["GET" "/api/channels" channels-route-get]
  :route ["POST" "/api/channels" channels-route-post]
  :route ["/api/transcribe" transcribe-route]
  :tool ["channel_answer_file"
         "Hand one file (path) to the answer this channel turn is about to deliver: it rides the answer's own message, so a picture shows where the answer shows. Nothing posts now. Up to 10 files of at most 8 MiB each; a larger one goes through channel_post_file. The room defaults to this session's lane."
         {"type" "object" "properties" (merge {"path" {"type" "string"}} room-schema) "required" ["path"]}
         answer-file-tool]
  :tool ["channel_answer_choices"
         "Hand the answer this channel turn is about to deliver 2 to 5 distinct choices (labels of 1 to 80 characters): they ride the answer as one row of buttons, and a press is the presser's reply, its words the label. A second call replaces the first."
         {"type" "object" "properties" (merge {"labels" {"type" "array" "items" {"type" "string"}}} room-schema)
          "required" ["labels"]}
         answer-choices-tool]
  :tool ["channel_answer_waits"
         "Mark the answer this channel turn is about to deliver as waiting on the person it answers -- a question, a go or no-go, a call only they can make -- question the line that says on what (1 to 200 characters; the answer's own last line when omitted). Nothing posts now; the room's thread board lists the thread under needs you. Choices handed with channel_answer_choices mark it already; an answer nobody marked waits on nobody, whatever its words end on. A second call replaces the first."
         {"type" "object" "properties" (merge {"question" {"type" "string"}} room-schema)}
         answer-waits-tool]
  :tool ["channel_board_post"
         "Post one tagged line as this bot on a team's board -- the thread several bots were named in together: kind claim, scorer (the command in backticks), finding, fail, adopt or solved, and text. A finding, adopt or solved carries this bot's newest verified score (channel_board_verify) and its scorer's key, never a typed one; solved only after a verify reached the target. Works from any turn, the thread named; platform defaults to discord."
         {"type" "object"
          "properties" {"thread" {"type" "string"} "kind" {"type" "string" "enum" ["claim" "scorer" "finding" "fail" "adopt" "solved"]}
                        "text" {"type" "string"} "platform" {"type" "string"}}
          "required" ["thread" "kind" "text"]}
         board-post-tool]
  :tool ["channel_board_verify"
         "Run a team board's scorer -- command, else the board's first SCORER post -- by bash in directory, and keep the score it ends on (its last `score: S`, else its last line when that is N/M or a number alone; stderr is never read) as this bot's, under the key of the scorer it ran, on this lane's card: the only source of a score on the board. target is the value that solves the task (N/M solves at M/M without one); timeout_seconds defaults to 900. Answers {score, improved, best, solved, plateau, leader, scorer, exit, output}."
         {"type" "object"
          "properties" {"thread" {"type" "string"} "command" {"type" "string"} "directory" {"type" "string"}
                        "target" {"type" "number"} "timeout_seconds" {"type" "number"} "platform" {"type" "string"}}
          "required" ["thread" "directory"]}
         board-verify-tool]
  :tool ["channel_board_read"
         "A team's board as this bot's kit holds it: the slots, the first scorer and every SCORER post with its key, every post oldest first, each slot's best measured result under each scorer, and this bot's own scores."
         {"type" "object" "properties" {"thread" {"type" "string"} "platform" {"type" "string"}} "required" ["thread"]}
         board-read-tool]
  :tool ["channel_board_promote"
         "Move the best branch of the scorer this bot's newest verify on a team's board ran -- board/<thread>-<scorer key> in repository -- to commit when that score beats the score the branch holds: a compare-and-swap under a lock, so no bot overwrites a better result. Answers {promoted, branch, score, said}."
         {"type" "object"
          "properties" {"thread" {"type" "string"} "repository" {"type" "string"} "commit" {"type" "string"} "platform" {"type" "string"}}
          "required" ["thread" "repository" "commit"]}
         board-promote-tool]
  :tool ["channel_post_file"
         "Post one file (path) into a room as that room's bot, now, as its own message: platform (telegram, discord, slack), channel, optional thread, content (the caption) and reply_to. Answers {status, body[, error]}; status 0 when the platform carries no files."
         {"type" "object"
          "properties" {"path" {"type" "string"} "platform" {"type" "string"} "channel" {"type" "string"}
                        "thread" {"type" "string"} "content" {"type" "string"} "reply_to" {"type" "string"}}
          "required" ["path" "platform" "channel"]}
         post-file-tool]
  :tool ["channel_install_speaker"
         "Fetch the local speaker the channels' voice replies speak with, once: the sherpa-onnx engine built for this machine and Piper's en_US lessac medium voice (about 95 MB), each checked against its pinned sha256, into the cache. Blocks for the download."
         {"type" "object" "properties" {}}
         (fn [input ctx] (install-speaker))]
  :tool ["channel_install_transcriber"
         "Fetch the local transcriber the channels hear voice messages with, once: the sherpa-onnx engine built for this machine and NVIDIA Parakeet TDT 0.6B v3 (about 510 MB), each checked against its pinned sha256, into the cache; it decodes with ffmpeg. Blocks for the download."
         {"type" "object" "properties" {}}
         (fn [input ctx] (install-transcriber))]
  :hook ['compose-system "channel-kit"
         (fn [next session &opt extra]
           (def text (lane-sections (get session :id)))
           (next session (if text (string (or extra "") text) extra)))]
  :start (fn [cfg]
           (settings/offer-sections "channel-kit" kit-sections)
           (fn []
             (settings/offer-sections "channel-kit" nil)
             (clear-all-channel-status)
             (table/clear lane-sections))))
