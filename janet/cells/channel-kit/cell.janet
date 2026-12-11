# channel-kit/cell.janet -- the kit as a cell: /channels, the room
# commands, the control routes a setup drives, the lane's harness text, and
# the one door every adapter starts through.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (cell.lisp, setup.lisp) and the
# core's section routes (src/gateway/settings.lisp). An adapter cell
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
  (def declared (find-section ["channels" id]))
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
  (fn []
    (when stop (stop))
    (put adapters id nil)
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

(defn setup-command
  "/channels setup WORDS in the room SESSION-ID is: the card its platform
  draws (setup-cards), for whom may open it (setup-owner?); typed outside
  every room, each channel section's setup."
  [words session-id]
  (def [host target] (or (and session-id (room-host session-id)) [nil nil]))
  (def platform (and host (host :platform)))
  (def card (and platform (get-in setup-cards [(platform :id) :card])))
  (def source (dyn :nck/command-source))
  (def user (and (dictionary? source) (source "user_id")))
  (cond
    (and (nil? host) (nil? source))
    (string/join (seq [[key decl] :pairs sections :when (string/has-prefix? "channels." key)]
                   (string (section-summary decl (config/get-in (decl :path))) "\n" (section-text decl)))
                 "\n\n")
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
  "/channels ARGS in the room SESSION-ID is: typed alone, the status report
  and its panel; else the setup card (setup-command), or the pairing verbs
  -- pair CODE, unpair USER, paired."
  [args &opt session-id]
  (def words (filter |(not (empty? $)) (string/split " " (string/trim (or args "")))))
  (case (first words)
    nil [(channels-report) (channels-panel session-id)]
    "setup" (setup-command (array/slice words 1) session-id)
    "pair" (if (= 2 (length words)) (pair (words 1)) "channels: pair takes the code: /channels pair CODE")
    "unpair" (if (= 2 (length words)) (unpair (words 1)) "channels: unpair takes the user id: /channels unpair USER")
    "paired" (pairing-report)
    [(string "channels: " (string/join words " ") " is not one of its choices") (channels-panel session-id)]))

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

(defn config-json
  "GET /api/gateway/config: every declared channel section as the config
  reads now, and SAID, what a write just did."
  [&opt said]
  (def out @{"sections" (seq [k :in (sort (keys sections))] (section-json (sections k)))})
  (when said (put out "said" said))
  out)

(defn- request-section [body]
  (def path (get body "path"))
  (unless (and (indexed? path) (not (empty? path)) (all |(and (string? $) (not (empty? $))) path))
    (error "path must be a non-empty array of member keys"))
  (or (find-section path) (error (string "no section " (string/join path ".") " is declared"))))

(defn keep-section-secret
  "TEXT, the secret DECL takes by reference, kept in its 0600 file and named
  by the pair's path member."
  [decl text]
  (def pair (or (secret-pair decl) (error (string (decl :key) " takes no secret by reference"))))
  (when (util/blank? text) (error "the secret is empty"))
  (def file (secret-file decl))
  (secrets/write-secret-file file (string/trim text))
  (config/set-in! [;(decl :path) ((pair 1) :name)] file)
  (config/set-in! [;(decl :path) ((pair 0) :name)] nil)
  (string "set " (decl :key) "." ((pair 1) :name) "; the " (secret-pair-noun pair) " is in " file ", mode 0600"))

(defn config-route-post
  "POST /api/gateway/config {path, value | remove: true | secret}."
  [req]
  (def body (or (req :data) {}))
  (def path (get body "path"))
  (unless (and (indexed? path) (not (empty? path))) (error "path must be a non-empty array of member keys"))
  (config-json
    (cond
      (string? (get body "secret")) (keep-section-secret (request-section body) (body "secret"))
      (= true (get body "remove")) (do (config/set-in! path nil) (string "removed " (string/join path ".")))
      (has-key? body "value") (do (config/set-in! path (body "value")) (string "set " (string/join path ".")))
      (error "a write carries value, remove: true, or secret"))))

(defn config-probe-post
  "POST /api/gateway/config/probe {path, field?}: a field's choices, or the
  section's check."
  [req]
  (def body (or (req :data) {}))
  (def decl (request-section body))
  (def name (get body "field"))
  (def field (and name (find |(= name ($ :name)) (decl :fields))))
  (def table (or (config/get-in (decl :path)) @{}))
  (when (and name (not (and field (field :choices))))
    (error (string (decl :key) "." name " offers no choices")))
  (unless (or name (decl :check)) (error (string (decl :key) " declares no check")))
  (try
    (if field
      (let [[choices offer] (let [r ((field :choices) table)] (if (and (indexed? r) (= 2 (length r)) (dictionary? (r 1))) r [r {}]))
            out @{"choices" (seq [[id label] :in choices] @{"id" id "label" label})}]
        (each k [:wait :found :default] (when (offer k) (put out (string k) (offer k))))
        out)
      (let [r ((decl :check) table)
            [text summary] (if (indexed? r) r [r nil])
            out @{"text" (string text)}]
        (when summary (put out "summary" summary))
        out))
    ([e] (error (refusal-text e)))))

# ------------------------------------------------------------ the cell

(define-cell channel-kit
  :section ["channels"]
  :command ["channels" (fn [args sid] (channels-command args sid))
            "The channel adapters: status, setup, pair CODE, unpair USER, paired"]
  :command ["sethome" (fn [args sid] (sethome-command args sid))
            "Make this channel the bot's home: restarts, pairing requests and refusals are said here"]
  :command ["agent" (fn [args sid] (agent-command args sid (command-source)))
            "Which agent answers here, and handing this room to another"]
  :command ["threads" (fn [args sid] (board-command args sid))
            "Every open thread, by who moves next"]
  :command ["voice" (fn [args sid] (voice-command args sid))
            "Voice: how this room's answers come back -- words, or voice messages too"]
  :route ["GET" "/api/channels" channels-route-get]
  :route ["POST" "/api/channels" channels-route-post]
  :route ["GET" "/api/gateway/config" (fn [req] (config-json))]
  :route ["POST" "/api/gateway/config" config-route-post]
  :route ["POST" "/api/gateway/config/probe" config-probe-post]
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
           (fn []
             (clear-all-channel-status)
             (table/clear lane-sections))))
