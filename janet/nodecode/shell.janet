# shell.janet -- the terminal shell: a line-mode client of the organism.
#
# SPDX-License-Identifier: MIT
#
# Streams the running turn as it happens (text, each eval's form and
# result), takes a typed line during a turn as a steer, and Ctrl+C cancels
# the running turn.  Slash commands cover sessions, models, cells and
# generations; any other /name runs a cell's command.  The full-screen TUI
# (tui/app.janet) is the default front end on a terminal; this line-mode
# shell runs when NODECODE_LINE_SHELL=1 asks for it (main.janet), and its
# slash handlers (slash-command) serve the TUI's typed slash lines too.
#
# Pictures: a line that is only an image file's path (a drag or a paste
# types one) stages it behind an `[Image #N]' marker, and the next prompt
# carries the staged pictures as start_turn's image content; a prompt's
# pictures and the ones an answer names (`![alt](path)', the answer fact's
# "images") are drawn inline where the terminal takes pictures.

(import ./util)
(import ./json)
(import ./client)
(import ./config)
(import ./paths)
(import ./stdin)
(import ./term/console-events)
(import ./organism)
(import ./provider)
(import ./mailbox)
(import ./image/term)
(import ./image/facts)
(import ./channel-setup)
(import ./launch-args)

(def- tty (os/isatty stdout))

(var plain-output
  "True while the slash handlers write for the full-screen TUI, which paints
  their words itself: no SGR around them."
  false)

(defn- c [code s] (if (and tty (not plain-output)) (string "\e[" code "m" s "\e[0m") s))
(defn- dim [s] (c "2" s))
(defn- red [s] (c "31" s))
(defn- yellow [s] (c "33" s))
(defn- cyan [s] (c "36" s))
(defn- bold [s] (c "1" s))

(defn- out [& xs] (prin ;xs) (flush))

(defn- clip-lines [s n]
  (def ls (util/lines (string s)))
  (if (<= (length ls) n) (string s)
    (string (string/join (slice ls 0 n) "\n") "\n… " (- (length ls) n) " more lines")))

(def- help-text
  ``/help                      this list
/new                       a fresh session
/sessions                  recent sessions
/resume ID                 switch to a session
/model PROVIDER MODEL      set the default model (config.jsonc)
/effort LEVEL              off minimal low medium high xhigh max
/state                     the session as the organism sees it
/cancel                    stop the running turn
/answer N                  answer the organism's open question with choice N
/undo                      rewind the last turn, its file changes too
/redo                      return to the branch the last rewind left
/tree [N [MOVE]]           the session tree; row N: continue, rewind or files
/cells                     every cell and its state
/add NAME|PATH|URL         install a cell, live
/remove NAME               remove a cell
/generations               sealed generations
/rollback N                restore generation N, live
/snapshot                  take a snapshot now, under a dated name
/snapshots [VERB]          the snapshots; switch NAME|fresh, rename NAME NEW, delete NAME
/login                     sign in to your nodecode.ai account
/logout                    sign this machine out of nodecode.ai
/account                   the nodecode.ai account's meter
/usage [RANGE]             what every session spent: today, 7d, 30d or all
/gateway setup [CHANNEL]   set a chat channel up step by step (telegram, slack, discord)
/quit                      leave (Ctrl+D too)
Any other /name runs a cell's command. A line typed while a turn runs steers it.``)

(defn tree-lane-prefix
  "The tree glyphs in front of a /tree row: a cell per lane, `│ ` down an
  open lane, blank down a closed one, and `├ ` or `╰ ` where a line forks."
  [fork lanes]
  (string/join
    (seq [[i open] :pairs lanes]
      (def more (< (inc i) (length lanes)))
      (cond more (if open "│ " "  ")
            (and fork open) "├ "
            fork "╰ "
            open "│ "
            "  "))))

(defn tree-row-text
  "One /tree listing row as a line: glyphs, then the prompt or the call."
  [n row]
  (def user (= "user_message" (row "kind")))
  (string (string/format "%3d " n)
          (tree-lane-prefix (row "fork") (or (row "lanes") []))
          (if user
            (string (if (row "is_head") "● " (if (row "on_head_chain") "○ " "◇ "))
                    (if-let [num (row "turn_number")] (string num ". ") (string "(" (or (row "origin") "") ") "))
                    (row "prompt")
                    (if (row "checkpoint_id") "" " [no files]"))
            (string "    ⟡ " (or (row "tool_command") (row "tool_name"))))))

(defn slash-command
  "Run the slash LINE against CTX, the shell that typed it: a table of
  :session (fn [] id), :set-session (fn [id replay]), :out (fn [& texts]),
  :command (fn [cmd] result) waiting for the answer, :send (fn [cmd] id),
  :show-result (fn [id]) printing that command's answer when it comes,
  :running (fn [] turn-id), :port, :tree-rows, :gateway-setup (fn
  [channel]) walking a chat channel's setup, :questions (fn [] the open
  questions) and :answer-question (fn [text] => whether TEXT answered the
  oldest).  The line shell and the
  full-screen TUI both route here.  Answers :quit to leave."
  [ctx line]
  (def out (ctx :out))
  (def sid ((ctx :session)))
  (def send (ctx :send))
  (def port (ctx :port))
  (def words (filter |(not= "" $) (string/split " " (string/slice line 1))))
  (def cmd (first words))
  (def args (slice words 1))
  (case cmd
    "help" (out help-text "\n")
    "quit" :quit
    "exit" :quit
    "new" ((ctx :set-session) (get-in ((ctx :command) {"type" "create_session" "request" {"cwd" (os/cwd) "kind" "shell"}})
                                       ["response" "session_id"]) false)
    "sessions" (let [r ((ctx :command) {"type" "list_sessions"})]
                 (each s (take 15 (get-in r ["response" "sessions"] []))
                   (out (s "session_id") "  " (dim (or (s "cwd") "")) "  " (or (s "title") "") "\n")))
    "resume" (if (empty? args) (out "resume needs a session id\n")
               ((ctx :set-session) (args 0) true))
    "model" (if (< (length args) 2) (out "model needs PROVIDER MODEL\n")
              (do (config/set-in! ["provider"] (args 0)) (config/set-in! ["model"] (args 1))
                (out (dim (string "default model: " (args 0) "/" (args 1) "\n")))))
    "effort" (if (empty? args) (out "effort needs a level\n")
               (do (config/set-in! ["effort"] (args 0)) (out (dim (string "effort: " (args 0) "\n")))))
    "state" ((ctx :show-result) (send {"type" "get_state"}))
    "undo" (send {"type" "navigate_checkpoint" "direction" "undo"})
    "redo" (send {"type" "navigate_checkpoint" "direction" "redo"})
    "tree"
    (if (empty? args)
      (let [[status body] (client/http-get port (string "/api/gateway/sessions/" sid "/checkpoints"))]
        (if (not= 200 status)
          (out (red (string "tree: " (get-in body ["error" "message"] status))) "\n")
          (do (array/clear (ctx :tree-rows)) (array/concat (ctx :tree-rows) (or (body "checkpoints") []))
            (if (empty? (ctx :tree-rows)) (out "no checkpoints yet\n")
              (eachp [i row] (ctx :tree-rows) (out (tree-row-text (inc i) row) "\n"))))))
      (let [n (scan-number (args 0))
            row (and n (get (ctx :tree-rows) (dec n)))
            move (get args 1)]
        (cond
          (nil? row) (out "no such row; /tree lists them\n")
          (not= "user_message" (row "kind"))
          (send {"type" "navigate_checkpoint" "target_turn_id" (row "turn_id") "boundary" "turn"})
          (= move "continue")
          (send {"type" "navigate_checkpoint" "target_turn_id" (row "turn_id") "boundary" "turn" "restore_files" false})
          (= move "rewind")
          (send {"type" "navigate_checkpoint" "target_turn_id" (row "turn_id") "boundary" "user_message" "restore_files" false})
          (and (= move "files") (row "checkpoint_id"))
          (send {"type" "navigate_checkpoint" "target_turn_id" (row "turn_id") "boundary" "user_message"})
          (out (string "row " n ": " (if (row "is_head") "" "continue (from this turn), ")
                       "rewind (to before its message)"
                       (if (row "checkpoint_id") ", files (rewind with the code changes)" "") "\n")))))
    "answer" (if (or (empty? ((ctx :questions))) (empty? args)) (out "no question is open\n")
               (unless ((ctx :answer-question) (string/join args " ")) (out "not one of its choices\n")))
    "cancel" (if-let [running ((ctx :running))] (send {"type" "cancel_turn" "turn_id" running}) (out "no turn is running\n"))
    "cells" (let [r ((ctx :command) {"type" "organism_report"})] (out (get-in r ["response" "cells"]) "\n"))
    "add" ((ctx :show-result) (send {"type" "admin" "op" "install" "args" args}))
    "remove" ((ctx :show-result) (send {"type" "admin" "op" "remove" "args" args}))
    "generations" ((ctx :show-result) (send {"type" "admin" "op" "generations" "args" []}))
    "rollback" ((ctx :show-result) (send {"type" "admin" "op" "rollback" "args" args}))
    "snapshot" ((ctx :show-result) (send {"type" "admin" "op" "image-save" "args" []}))
    "snapshots" ((ctx :show-result) (send {"type" "admin" "op" "snapshots" "args" args}))
    "login" ((ctx :show-result) (send {"type" "admin" "op" "account-login" "args" ["api"]}))
    "logout" ((ctx :show-result) (send {"type" "admin" "op" "account-logout" "args" []}))
    "account" ((ctx :show-result) (send {"type" "admin" "op" "account" "args" []}))
    "usage" ((ctx :show-result) (send {"type" "admin" "op" "usage" "args" args}))
    "gateway" (cond (and (= "setup" (get args 0)) (<= (length args) 2)) ((ctx :gateway-setup) (get args 1))
                    (= "setup" (get args 0)) (out "gateway setup takes one CHANNEL: /gateway setup slack\n")
                    (out "/gateway setup [CHANNEL] sets a chat channel up; /gateway alone shows the channels\n"))
    (let [r ((ctx :command) {"type" "run_command" "name" cmd "args" (string/join args " ")})]
      (out (r "message") "\n"))))

# The organism's questions (questions.janet), as a front end that answers
# them shows and takes them: the line shell and the TUI share these.

(defn question-choice
  "The choice of question Q that TEXT names, by its number or its words, or nil."
  [q text]
  (def t (string/trim text))
  (def n (scan-number t))
  (or (and (int? n) (get (q "choices") (dec n)))
      (find |(= (string/ascii-lower $) (string/ascii-lower t)) (q "choices"))))

(defn answer-command
  "The client command that answers question Q with CHOICE."
  [q choice]
  {"type" "answer_question" "session_id" (q "session_id")
   "question_id" (q "question_id") "answer" choice
   "command_id" (util/random-id "c-" 10)})

(defn question-text
  "Question Q as plain lines: its title (and session when not SID), its
  detail, its numbered choices, how to answer and the time left."
  [q sid]
  (string "? " (q "title")
          (if (= (q "session_id") sid) "" (string "  (session " (q "session_id") ")"))
          (if-let [d (q "detail")] (string "\n" (clip-lines d 12)) "")
          "\n" (string/join (seq [[i ch] :pairs (q "choices")] (string "  " (inc i) ". " ch)) "\n")
          "\nanswer with its number or its words, or /answer N; "
          (max 0 (- (or (q "expires_at") 0) (os/time))) "s left"))

(defn result-text
  "What a command's RESULT says, as the shell prints an awaited answer."
  [r]
  (cond (get-in r ["response" "value"]) (get-in r ["response" "value"])
        (r "response") (string/format "%m" (r "response"))
        (r "message")))
(defn setup-call
  "The control surface of the organism COMMAND reaches (the shell's
  command: a command sent, its result answered), as channel-setup's CALL:
  one admin api call, its JSON answer decoded; a refusal raises its text."
  [command]
  (fn [method path body]
    (def r (command {"type" "admin" "op" "api" "args" [method path body]}))
    (if (= "accepted" (r "status"))
      (json/decode (get-in r ["response" "value"] "null"))
      (error (string (r "message"))))))

(defn main
  "Run the shell on STORE-PATH. SESSION resumes one; FIRST-PROMPT is the
  first line, IMAGES the pictures it carries ([MEDIA-TYPE BASE64], named in
  it already); TARGET pins the fresh session (--provider, --model,
  --effort); SETUP opens it on a channel's setup (true, or the channel's
  name)."
  [store-path &named session first-prompt continue setup images target pick input]
  (def [port proc] (client/find-or-start store-path :extra-env {"NODECODE_AUTO_EXIT" "1"}))
  (var conn (client/connect port :client-id "nodecode-shell"))
  (var sid session)
  # A SESSION-ID this home holds no session under: a fresh session, and the
  # list says so (upstream's picker, resolve-launch-session).
  (def missing (when (and sid (client/unknown-session? port sid)) sid))
  (when missing (set sid nil))
  (when (and (nil? sid) continue)
    (def r (client/command conn {"type" "list_sessions"}))
    (def mine (find |(and (= (os/cwd) ($ "cwd")) (index-of ($ "kind") ["client" "shell"])) (get-in r ["response" "sessions"] [])))
    (if mine (set sid (mine "session_id"))
      (out (dim "no session was begun in this folder; a fresh one\n"))))
  (var refusal nil)
  (when (and (nil? sid) target)
    (def [minted why] (launch-args/open-session port target))
    (set sid minted)
    (set refusal why))
  (unless sid
    (set sid (get-in (client/command conn {"type" "create_session" "request" {"cwd" (os/cwd) "kind" "shell"}}) ["response" "session_id"])))
  (def frames (mailbox/new))
  # A stream that ends -- an update's restart handing the home to the next
  # release, a crash -- is walked back by the reconnect ladder (client.janet):
  # :lost, then :reattached once an organism serves this home again.
  (ev/go (fn []
           (forever
             (def f (try ((conn :recv)) ([_] nil)))
             (if f (mailbox/post! frames f)
               (do (mailbox/post! frames :lost)
                 (set conn (client/reattach store-path :client-id "nodecode-shell" :extra-env {"NODECODE_AUTO_EXIT" "1"}))
                 (mailbox/post! frames :reattached))))))
  # Past this point the pump is the connection's one reader: a command's
  # result is awaited among the frames it posts.  A second read on the
  # connection would race the pump's -- on Windows, whose reads are issued
  # ahead, the answer completes the pump's read and is lost there, and the
  # shell waits on it for good.  The other frames go back, in order, for
  # the main loop to render.
  (defn command [cmd]
    (def id (util/random-id "c-" 10))
    ((conn :send) {"type" "client_command" "command" (merge cmd {"command_id" id "correlation_id" id})})
    (def held @[])
    (var result nil)
    (var lost false)
    (while (and (nil? result) (not lost))
      (def f (mailbox/take! frames))
      (cond
        (and (dictionary? f) (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
             (= id (get-in f ["payload" "result" "command_id"])))
        (set result (get-in f ["payload" "result"]))
        (do (array/push held f)
          (when (or (nil? f) (= f :lost)) (set lost true)))))
    (array/insert (frames :items) 0 ;(filter truthy? held))
    (when (and (not (empty? held)) (zero? (ev/count (frames :wake)))) (ev/give (frames :wake) true))
    (when lost (error "the gateway closed the connection"))
    result)
  (defn send [cmd]
    (def id (util/random-id "c-" 10))
    (try ((conn :send) {"type" "client_command" "command" (merge {"session_id" sid} cmd {"command_id" id "correlation_id" id})})
      ([_] (out (red "not connected to the organism; the line was not sent\n"))))
    id)
  (defn subscribe []
    (try ((conn :send) {"type" "client_command" "command" {"type" "set_session_subscriptions" "subscriptions" [{"session_id" sid}]
                                                         # this shell shows the organism's questions and takes their answers
                                                         "answers" true}})
      ([_] nil)))
  (subscribe)
  (def tgt (provider/target))
  (out (bold "nodecode") " " organism/version (dim (string " · " (paths/home) " · "
                                                          (or (tgt "provider") "no provider") "/" (or (tgt "model") "no model")
                                                          " · " sid "\n"))
       (dim "/help lists the commands. Ctrl+C stops a turn, Ctrl+D leaves.\n"))
  # A bare resume, or a session that is not there: the sessions to pick
  # from, this one fresh until /resume opens another.
  (when (or pick missing)
    (out (if missing (string "No session " missing " in this home") "Sessions") (dim " · /resume SESSION-ID opens one\n"))
    (def r (command {"type" "list_sessions"}))
    (def listed (get-in r ["response" "sessions"] []))
    (def here (filter |(= (os/cwd) ($ "cwd")) listed))
    (each s (take 15 [;here ;(filter |(not= (os/cwd) ($ "cwd")) listed)])
      (out "  " (s "session_id") "  " (dim (or (s "cwd") "")) "  " (or (s "title") "") "\n")))
  # Asked before the line reader starts, which would take the answers.
  (def graphics (if tty (term/shell-graphics) @{}))
  (defn show-images [content]
    (when (graphics :protocol)
      (each part (or content [])
        (when (= "image" (or (get part "type") (get part :type)))
          (def b (try (util/base64-decode (or (get part "data") (get part :data))) ([_] nil)))
          (when-let [text (and b (try (term/inline-image b (graphics :protocol) (term/terminal-columns)
                                                        :cell (graphics :cell) :name (graphics :name)
                                                        :profile (graphics :profile) :mux (graphics :mux))
                                   ([_] nil)))]
            (out text))))))
  (defn show-image-facts [images]
    (when (graphics :protocol)
      (each fact (or images [])
        (def path (and (dictionary? fact) (or (fact "copy_path") (fact "path"))))
        (def b (and path (util/file? path) (try (slurp path) ([_] nil))))
        (when-let [text (and b (try (term/inline-image b (graphics :protocol) (term/terminal-columns)
                                                       :cell (graphics :cell) :name (graphics :name)
                                                       :profile (graphics :profile) :mux (graphics :mux))
                                  ([_] nil)))]
          (out text)))))
  (def staged @[])         # pictures staged for the next prompt: [media-type base64]
  (defn prompt-request
    "The start_turn (or steer) request for the typed line V, carrying the
    staged pictures as image content, which it takes."
    [v &opt extra]
    (def v (string (string/join (seq [i :range [0 (length staged)]] (string "[Image #" (inc i) "] ")) "") v))
    (def req (merge {"prompt" v} (or extra {})))
    (if (empty? staged) req
      (let [content @[@{"type" "text" "text" v}
                      ;(map (fn [[media-type data]] @{"type" "image" "source" @{"type" "base64" "media_type" media-type "data" data}})
                            staged)]]
        (array/clear staged)
        (merge req {"content" content}))))
  (var running nil)        # the running turn's id
  (var replaying true)
  (var in-text false)
  (var thinking-shown false)
  (var pending-result nil) # command id whose answer we print
  (var gateway-setup-fn nil) # /gateway setup, once the line reader runs
  (var questions @[])      # the open questions the organism asks, oldest first
  (def asked @{})          # question ids already shown
  (def notes-shown @[])    # organism.note texts already shown
  (defn show-question [q]
    (out (bold (yellow (string "? " (q "title"))))
         (if (= (q "session_id") sid) "" (dim (string "  (session " (q "session_id") ")")))
         "\n")
    (when-let [d (q "detail")] (out (dim (clip-lines d 12)) "\n"))
    (out (string/join (seq [[i ch] :pairs (q "choices")] (string "  " (inc i) ". " ch)) "\n")
         "\n" (dim (string "answer with its number or its words, or /answer N; "
                            (max 0 (- (or (q "expires_at") 0) (os/time))) "s left\n"))))
  (defn answer-question
    "TEXT answers the oldest open question when it is one of its choices, by
    number or by its words. => whether it did."
    [text]
    (when-let [q (first questions)]
      (when-let [choice (question-choice q text)]
        ((conn :send) {"type" "client_command" "command" (answer-command q choice)})
        (out (dim (string "answered: " choice "\n")))
        true)))
  (defn render-event [frame]
    (def ev (frame "event"))
    (def p (ev "payload"))
    (def t (ev "type"))
    (unless replaying
      (case t
        "turn.started" (do (set running (frame "turn_id")) (set thinking-shown false))
        "turn.tool_call_started"
        (do (when in-text (out "\n") (set in-text false))
          (out (cyan (string "⟡ " (p "tool-name"))) "\n"
               (dim (clip-lines (or (get-in p ["input" "form"]) (p "arguments")) 12)) "\n"))
        "turn.tool_result"
        (out (let [s (clip-lines (p "result") 16)
                   s (string/join (map |(string "│ " $) (util/lines s)) "\n")]
               (if (p "failed") (red s) s)) "\n")
        "turn.input_committed" (when (index-of (p "disposition") ["attached" "started"]) (show-images (p "content")))
        "turn.assistant_message_completed" (do (when in-text (out "\n") (set in-text false))
                                             (show-image-facts (get-in p ["metadata" "images"])))
        "turn.provider_retry" (out (yellow (string "retrying in " (string/format "%.1f" (or (p "delay-seconds") 0)) "s: " (p "detail"))) "\n")
        "turn.provider_fallback" (out (yellow (string "falling back to " (p "provider") "/" (p "model"))) "\n")
        "turn.completed" (do (set running nil)
                           (def u (or (p "usage") {}))
                           (out (dim (string "· " (p "rounds") " rounds · in " (or (u "input_tokens") 0)
                                             " · out " (or (u "output_tokens") 0))) "\n"))
        "turn.failed" (do (set running nil) (out (red (string "turn failed: " (p "error"))) "\n"))
        "turn.cancelled" (do (set running nil) (out (yellow "turn cancelled") "\n"))
        "organism.definition_recorded" nil
        nil)))
  (defn render [f]
    (def p (f "payload"))
    (case (p "type")
      "session_stream_resumed"
      (do
        (def frames (p "accumulated_frames"))
        (unless (empty? frames)
          (out (dim (string "resumed " sid ": " (length frames) " facts, " (or (p "title") "untitled") "\n"))))
        (set replaying false))
      "session_stream_event" (render-event (p "frame"))
      "item_delta"
      (let [d (p "delta")]
        (case (d "type")
          "text" (do (set in-text true) (out (d "text")))
          "reasoning" (unless thinking-shown (set thinking-shown true) (out (dim "thinking…\n")))
          nil))
      "gateway_turn_command_result"
      (let [r (p "result")]
        (cond
          (= "rejected" (r "status")) (out (red (string (r "command") ": " (r "message"))) "\n")
          (= "navigate_checkpoint" (r "command"))
          (let [resp (or (r "response") {})]
            (out (dim (string "head moved to " (if (empty? (resp "turn_id")) "the start" (resp "turn_id"))
                              " · files " (resp "workspace")
                              (if (pos? (or (resp "conflicts") 0)) (string ", " (resp "conflicts") " left alone (changed since)") "")
                              (if-let [d (resp "degradation_reason")] (string " (" d ")") "")
                              "\n")))
            (when-let [p (resp "undone_prompt")] (out (dim "the prompt was: ") p "\n"))
            (each p (or (resp "undone_steers") []) (out (dim "added as it ran: ") p "\n")))
          (= (r "command_id") pending-result)
          (do (set pending-result nil)
            (out (result-text r) "\n"))
          (and (= "start_turn" (r "command")) (= "queued" (r "status"))) (out (dim "queued behind the running turn\n"))))
      "organism.questions"
      (do (set questions (or (p "questions") @[]))
        (each q questions
          (unless (asked (q "question_id"))
            (put asked (q "question_id") true)
            (show-question q))))
      "organism.notice" (out (yellow (string "notice: " (p "text"))) "\n")
      # A note the organism says once, in the model's words (a boot that is
      # back), once per text: it comes again with every attach while fresh.
      "organism.note" (let [t (string (p "text"))]
                        (unless (index-of t notes-shown)
                          (array/push notes-shown t)
                          (out t "\n")))
      "session_resync_required" (subscribe)
      "sync_protocol_error" (out (red (string "protocol: " (p "message"))) "\n")
      nil))
  (def ctx
    @{:session (fn [] sid)
      :set-session (fn [id replay]
                     (set sid id)
                     (when replay (set replaying true))
                     (subscribe)
                     (unless replay (out (dim (string "session " sid "\n")))))
      :out out
      :command command
      :send send
      :show-result (fn [id] (set pending-result id))
      :running (fn [] running)
      :port port
      :tree-rows @[]
      :gateway-setup (fn [channel] (gateway-setup-fn channel))
      :questions (fn [] questions)
      :answer-question answer-question})
  (defn slash [line] (slash-command ctx line))
  # INPUT, a terminal's path, when stdin was a pipe whose text led the
  # first prompt: the shell's lines are the terminal's.
  (def lines (if input (stdin/lines "› " input) (stdin/lines (when (os/isatty stdin) "› "))))
  (defn gateway-setup [channel]
    (def read-line (fn [&opt seconds]
                     (if seconds (try (ev/with-deadline seconds (ev/take lines)) ([_] nil)) (ev/take lines))))
    (def last-line (channel-setup/run (channel-setup/new-setup (setup-call command) channel)
                                      (fn [text] (out text "\n")) read-line
                                      (when (os/isatty stdin) channel-setup/tty-echo)))
    (when last-line (out (if (last-line 1) (dim (last-line 0)) (red (last-line 0))) "\n")))
  (set gateway-setup-fn gateway-setup)
  # Ctrl-C cancels the running turn, and ends the shell when none runs. On
  # POSIX that is SIGINT; Windows has no signal Janet can catch (os/sigaction
  # refuses there), so the console's control handler counts the Ctrl-C
  # (term/console-events), and a closing console window ends the shell as
  # SIGHUP would, the connection closed first.
  (defn interrupt [] (if running (send {"type" "cancel_turn" "turn_id" running})
                       (do (out "\n") (os/exit 130))))
  (def stop-console-events
    (if util/windows?
      (console-events/watch (fn [e]
                              (if (= e :interrupt)
                                (interrupt)
                                (do (try ((conn :close)) ([_] nil))
                                  (console-events/done)
                                  (os/exit 129)))))
      (os/sigaction :int interrupt true)))
  (when setup (gateway-setup (if (string? setup) setup nil)))
  (cond
    # A target the organism refused: nothing runs on the default instead.
    refusal (out (red (string "the launch's model was refused: " (string/trimr (string refusal) ". ")
                              ". Nothing ran: /models picks another\n")))
    first-prompt
    (send {"type" "start_turn"
           "request" (merge {"prompt" first-prompt}
                            (if (empty? (or images []))
                              {}
                              {"content" @[@{"type" "text" "text" first-prompt}
                                           ;(map (fn [[media-type data]]
                                                   @{"type" "image" "source" @{"type" "base64" "media_type" media-type "data" data}})
                                                 images)]}))}))
  (var going true)
  (while going
    (def [_ ch v] (ev/select lines (frames :wake)))
    (cond
      (= ch (frames :wake))
      (while (and going (pos? (mailbox/depth frames)))
        (def f (mailbox/take! frames))
        (case f
          :lost (do (when in-text (out "\n") (set in-text false))
                  (set running nil)
                  (out (yellow "the organism went away; reconnecting\n")))
          :reattached (do (set replaying true) (subscribe) (out (dim "reconnected\n")))
          (render f)))
      (= v :eof) (set going false)
      (util/blank? v) nil
      (and (not (empty? questions)) (answer-question v)) nil
      # An image file's path alone, typed or dragged in, stages the picture.
      (when-let [[media-type data] (facts/pasted-image-file v)]
        (array/push staged [media-type data])
        (out (dim (string "[Image #" (length staged) "] staged for your next prompt\n")))
        true) nil
      (string/has-prefix? "/" v) (when (= :quit (slash v)) (set going false))
      running (send {"type" "steer_turn" "request" (prompt-request v {"expected_turn_id" running})})
      (send {"type" "start_turn" "request" (prompt-request v)})))
  (out (dim (string "resume with: nodecode resume " sid "\n")))
  (when (function? stop-console-events) (stop-console-events))
  ((conn :close))
  0)
