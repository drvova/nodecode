# acp.janet -- `nodecode acp`: the organism as an agent an ACP client runs.
#
# SPDX-License-Identifier: MIT
#
# Zed, JetBrains and every other Agent Client Protocol client run an agent
# as a process speaking JSON-RPC 2.0 on its stdio, one message a line
# (agentclientprotocol.com, protocol version 1).  `nodecode acp` is that
# process for this home's organism.  Like `nodecode rpc` it carries no
# second engine: it finds the organism serving the store, or starts one it
# fronts, and every session the client opens is a gateway session that the
# shell and every other client see too.
#
# Each session the client opens rides a link of its own -- a gateway
# connection subscribed to that session alone -- so one session's replay
# never crosses another's.  What the gateway sends becomes session/update
# notifications: streamed text and thinking as message and thought chunks,
# a tool call's start and result as tool_call and tool_call_update, the
# title as session_info_update, another client's prompt in the same session
# as a user message, and a question the organism puts to whoever watches
# (the guard's ask, questions.janet) as a session/request_permission whose
# picked option is the answer.  A session/prompt is a start_turn, answered with its
# stop reason once the turn's end lands; session/cancel is the turn's
# cancel_turn.  A control link answers the rest: the session directory
# (session/list), a session's creation in the client's folder
# (session/new), the model catalog and the session's target (the model and
# effort config options), and the cells' slash commands (available
# commands, run through run_command as the shell runs them).
#
# The organism may go while the client stays -- the shell that started it
# quits, it crashes.  A link the gateway let go is attached again to
# whatever serves the store next, started here when nothing does, and
# resumed past the newest fact it read.  stdin's end lets go of an organism
# this process started, as `nodecode rpc` does.

(import ./util)
(import ./json)
(import ./client)
(import ./stdin)
(import ./store)
(import ./organism)

(def protocol-version "The Agent Client Protocol version this agent speaks." 1)

(def reattach-seconds
  "How long a link the gateway let go looks for the organism serving next
  before its prompts fail."
  60)

(def call-seconds "How long one control call waits for the organism's answer." 60)

(def session-page "How many sessions one session/list page carries." 100)

(def tool-output-chars
  "The longest tool result a tool_call_update carries whole; past it, its
  head, saying how much was left out."
  100000)

(def unlisted-commands
  "The slash commands left out of the list a client offers: each moves the
  session's head, and a client has no way to be told its transcript no
  longer stands. Typed, they still run."
  ["clear" "undo" "redo"])

# ------------------------------------------------------------------ wire

(defn- refuse
  "Refuse the request being answered with the JSON-RPC error CODE."
  [code & parts]
  (error @{:acp-refusal true :code code :message (string ;parts)}))

(defn- refusal? [e] (and (dictionary? e) (e :acp-refusal)))

(defn- text
  "X when it is a non-empty string."
  [x]
  (when (and (string? x) (not (empty? x))) x))

(defn- end
  "End AGENT: WHY is :eof (stdin closed) or the reason it could not go on."
  [agent why]
  (unless (agent :outcome)
    (put agent :outcome why)
    (ev/give (agent :done) why)))

(defn- write
  "One JSON-RPC message, OBJ, to the client: one line on stdout."
  [agent obj]
  (def line (json/encode obj))
  (try (do (file/write stdout line "\n") (file/flush stdout))
    ([e] (end agent (string "stdout: " e)))))

(defn- respond [agent id result]
  (write agent @{"jsonrpc" "2.0" "id" id "result" (or result @{})}))

(defn- respond-error [agent id code message]
  (write agent @{"jsonrpc" "2.0" "id" (if (nil? id) :null id)
                 "error" @{"code" code "message" message}}))

(defn- notify [agent method params]
  (write agent @{"jsonrpc" "2.0" "method" method "params" params}))

(defn- request
  "Send the client the request METHOD with PARAMS, its answer awaited under
  CONTEXT (answered). => the request's id."
  [agent method params context]
  (def id (string "nodecode-" (++ (agent :next-id))))
  (put-in agent [:asked id] context)
  (write agent @{"jsonrpc" "2.0" "id" id "method" method "params" params})
  id)

(defn- send-update [agent session upd]
  (notify agent "session/update" @{"sessionId" (session :id) "update" upd}))

(defn- text-block [t] @{"type" "text" "text" t})

(defn- chunk
  "T as a chunk of KIND (\"agent_message_chunk\" and the like), when it says anything."
  [agent session kind t]
  (when (and (string? t) (not (empty? t)))
    (send-update agent session @{"sessionUpdate" kind "content" (text-block t)})))

# ----------------------------------------------------------------- links

(defn- open-link
  "A connection to the gateway on PORT whose frames a fiber reads: a
  command's result goes to the call waiting on it, every other frame to
  ON-FRAME; ON-CLOSE runs once the gateway lets go."
  [port on-frame on-close]
  (def conn (client/connect port :client-id "nodecode-acp"))
  (def link @{:conn conn :waiting @{} :closed false})
  (ev/go (fn []
           (forever
             (def f (try ((conn :recv)) ([_] nil)))
             (when (nil? f) (break))
             (def r (when (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
                      (get-in f ["payload" "result"])))
             (if-let [ch (and r (get-in link [:waiting (r "command_id")]))]
               (do (put (link :waiting) (r "command_id") nil) (ev/give ch r))
               (when on-frame
                 (try (on-frame f) ([e] (eprint "nodecode acp: a frame: " e))))))
           (put link :closed true)
           (each ch (values (link :waiting)) (ev/give ch false))
           (table/clear (link :waiting))
           (when on-close (on-close link))))
  link)

(defn- close-link [link]
  (put link :closed true)
  ((get-in link [:conn :close])))

(defn- link-send
  "Send CMD, a gateway command, on LINK."
  [link cmd]
  (when (link :closed) (error "the gateway closed the connection"))
  ((get-in link [:conn :send]) {"type" "client_command" "command" cmd}))

(defn- link-call
  "Send CMD on LINK and return its result frame's result."
  [link cmd]
  (def id (util/random-id "acp-" 12))
  (def ch (ev/chan 1))
  (put (link :waiting) id ch)
  (link-send link (merge cmd {"command_id" id "correlation_id" id}))
  (def r (try (ev/with-deadline call-seconds (ev/take ch))
           ([_] (put (link :waiting) id nil) false)))
  (or r (error "the gateway closed the connection")))

(defn- control
  "The link control calls ride, opened again when the gateway let it go."
  [agent]
  (def l (agent :control))
  (if (and l (not (l :closed))) l
    (let [l (try (open-link (agent :port) nil nil)
              ([e] (refuse -32603 "the organism did not answer: " e)))]
      (put agent :control l)
      l)))

(defn- ask
  "One control call: CMD's accepted result. A rejection is a refusal in the
  gateway's own words: an unknown session the client's not-found."
  [agent cmd]
  (def r (try (link-call (control agent) cmd)
           ([e] (if (refusal? e) (error e) (refuse -32603 "the organism did not answer: " e)))))
  (if (= "rejected" (r "status"))
    (refuse (if (= "no_session" (r "code")) -32002 -32603) (or (r "message") "refused"))
    r))

(defn- control-route
  "One call to the organism's control surface (the admin op api, as the
  shell's /gateway setup calls it): METHOD on PATH with BODY, its JSON
  answer. A refusal is the route's own words: not found the client's
  not-found."
  [agent method path &opt body]
  (def r (try (link-call (control agent) {"type" "admin" "op" "api" "args" [method path body]})
           ([e] (if (refusal? e) (error e) (refuse -32603 "the organism did not answer: " e)))))
  (if (= "accepted" (r "status"))
    (json/decode (get-in r ["response" "value"] "null"))
    (let [message (or (r "message") "refused")]
      (refuse (if (string/find "not found" (string/ascii-lower message)) -32002 -32603) message))))

(defn- session-path [sid op] (string "/api/gateway/sessions/" sid "/" op))

# --------------------------------------------------- the organism's catalogs

(defn- model-value [provider model] (string provider "/" model))

(defn- split-model-value
  "VALUE, a model config value, as [provider model]: a provider id never
  holds a slash, a model id may."
  [value]
  (def slash (string/find "/" value))
  (if (and slash (pos? slash) (< slash (dec (length value))))
    [(string/slice value 0 slash) (string/slice value (inc slash))]
    (refuse -32602 (string/format "%j" value) " names no model: the value is PROVIDER/MODEL")))

(defn- target-of
  "The target SESSION's next turn binds, as get_state answers, or nil when
  the organism cannot say."
  [agent session]
  (try (get-in (ask agent {"type" "get_state" "session_id" (session :id)}) ["response" "target"])
    ([_] nil)))

(defn- config-options
  "SESSION's model and reasoning effort as ACP config options: the model a
  select over the organism's catalog, grouped by provider; the effort a
  select over the rungs its model admits, when it admits any."
  [agent session]
  (def target (or (target-of agent session) {}))
  (def pick (or (session :pick) {}))
  (def provider (or (pick :provider) (text (target "provider"))))
  (def model (or (pick :model) (text (target "model"))))
  (def catalog (try (get-in (ask agent {"type" "list_models"}) ["response" "models"]) ([_] nil)))
  (def groups @{})
  (each row (or catalog [])
    (def p (text (row "provider")))
    (def m (text (row "model")))
    (when (and p m)
      (unless (groups p) (put groups p @[]))
      (array/push (groups p) @{"value" (model-value p m) "name" (or (text (row "name")) m)})))
  (when (and provider model
             (not (find |(= ($ "value") (model-value provider model)) (or (groups provider) []))))
    (unless (groups provider) (put groups provider @[]))
    (array/push (groups provider) @{"value" (model-value provider model) "name" model}))
  (def options @[])
  (when (and provider model)
    (array/push options
                @{"id" "model" "name" "Model" "category" "model" "type" "select"
                  "currentValue" (model-value provider model)
                  "options" (seq [id :in (sort (keys groups) |(< (string/ascii-lower $0) (string/ascii-lower $1)))]
                              @{"group" id "name" id "options" (groups id)})}))
  (def efforts (or (target "efforts") []))
  (def effort (or (pick :effort) (text (target "effort"))))
  (unless (empty? efforts)
    (array/push options
                @{"id" "effort" "name" "Reasoning" "category" "thought_level" "type" "select"
                  "currentValue" (or effort "default")
                  "options" @[;(if effort [] [@{"value" "default" "name" "Model default"}])
                              ;(seq [rung :in efforts] @{"value" rung "name" rung})]}))
  options)

(defn- slash-catalog
  "The slash commands the organism runs for a client, every one of them."
  [agent]
  (def commands (try (get-in (ask agent {"type" "list_commands"}) ["response" "commands"]) ([_] nil)))
  (seq [c :in (or commands []) :when (text (c "name"))]
    @{"name" (string/triml (c "name") "/") "description" (or (c "description") "")}))

(defn- available-commands
  "The slash commands a client offers its person: the catalog less the
  unlisted ones."
  [agent]
  (filter |(not (index-of ($ "name") unlisted-commands)) (slash-catalog agent)))

(defn- slash-name
  "The command TEXT, a prompt, names when it opens with a slash."
  [t]
  (when (string/has-prefix? "/" t)
    (def stop (or (find-index |(index-of $ [(chr " ") (chr "\t") (chr "\n")]) (string/slice t 1)) (dec (length t))))
    (string/slice t 1 (inc stop))))

(defn- slash-command?
  "Whether TEXT, a prompt, runs one of the organism's slash commands."
  [agent t]
  (def name (slash-name t))
  (and name (not (empty? name)) (find |(= name ($ "name")) (slash-catalog agent))))

# ------------------------------------------------------- facts and frames

(defn- message-text
  "The text of MESSAGE's content: a string, or an array of parts."
  [message]
  (def content (when (dictionary? message) (message "content")))
  (cond
    (string? content) content
    (indexed? content) (string ;(seq [p :in content :when (and (dictionary? p) (= "text" (p "type")))]
                                  (or (p "text") "")))
    ""))

(defn- thinking-text
  "MESSAGE's reasoning: its reasoning_content, else the thinking blocks the
  fact carries in PAYLOAD."
  [message payload]
  (or (when (dictionary? message) (text (message "reasoning_content")))
      (string ;(seq [b :in (or (payload "blocks") []) :when (and (dictionary? b) (= "thinking" (b "type")))]
                 (or (b "text") "")))))

(defn- unsaid
  "What of WHOLE was not yet sent, SAID being what was streamed of it: the
  rest after it when WHOLE goes on from it, all of it when nothing streamed."
  [said whole]
  (cond (empty? said) whole
        (string/has-prefix? said whole) (string/slice whole (length said))
        ""))

(defn- form-lines [form]
  (filter |(not (empty? $)) (map |(string/trim $ " \t\r") (string/split "\n" form))))

(defn- form-title
  "The title a Janet snippet FORM reads as: its leading `#` note, else its
  first line."
  [form]
  (def lines (form-lines form))
  (def first-line (first lines))
  (cond (nil? first-line) ""
        (string/has-prefix? "#" first-line) (string/trim first-line "# ")
        first-line))

(defn- form-kind
  "The ACP tool kind a Janet snippet FORM's first verb names."
  [form]
  (def code (string/join (filter |(not (string/has-prefix? "#" (string/triml $ " \t"))) (string/split "\n" form)) "\n"))
  (def open (string/find "(" code))
  (def verb (when open
              (def rest (string/slice code (inc open)))
              (def stop (or (find-index |(index-of $ [(chr " ") (chr "\n") (chr ")") (chr "\t")]) rest) (length rest)))
              (string/ascii-lower (string/slice rest 0 stop))))
  (cond (= verb "sh") "execute"
        (index-of verb ["edit" "write-file"]) "edit"
        (index-of verb ["look" "read-file"]) "read"
        (= verb "web:fetch") "fetch"
        (index-of verb ["web:search" "index" "recall-log"]) "search"
        "other"))

(defn- tool-call
  "The tool_call update a turn.tool_call_started PAYLOAD opens."
  [payload]
  (def name (or (text (payload "tool-name")) "tool"))
  (def args-text (if (string? (payload "arguments")) (payload "arguments") ""))
  (def arguments (try (json/decode args-text) ([_] nil)))
  (def form (when (dictionary? arguments) (when (string? (arguments "form")) (arguments "form"))))
  (def title (if form (form-title form) name))
  @{"sessionUpdate" "tool_call"
    "toolCallId" (or (text (payload "call-id")) (util/random-id "call-" 12))
    "title" (if (empty? title) name title)
    "kind" (cond form (form-kind form)
                 (string/find "search" name) "search"
                 (string/find "fetch" name) "fetch"
                 "other")
    "status" "in_progress"
    "rawInput" (if (dictionary? arguments) arguments args-text)})

(defn- result-text
  "RESULT, a tool's answer to the model, as a person reads it: without the
  size line an eval's printed output opens with (`[text: 3 lines, 95
  characters]`), which the model reads and an editor's output pane need not."
  [result]
  (def nl (string/find "\n" result))
  (if (and nl (string/has-prefix? "[text: " result) (= (chr "]") (get result (dec nl))))
    (string/slice result (inc nl))
    result))

(defn- grouped
  "N with its thousands separated by commas."
  [n]
  (def s (string n))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn- tool-result
  "The tool_call_update a turn.tool_result PAYLOAD closes its call with."
  [payload]
  (def result (result-text (if (string? (payload "result")) (payload "result") "")))
  (def shown (if (> (length result) tool-output-chars)
               (string (string/slice result 0 tool-output-chars) "\n... ("
                       (grouped (- (length result) tool-output-chars)) " more characters)")
               result))
  @{"sessionUpdate" "tool_call_update"
    "toolCallId" (or (text (payload "call-id")) "")
    "status" (if (payload "failed") "failed" "completed")
    "content" [@{"type" "content" "content" (text-block shown)}]})

(defn- own-turn?
  "Whether FACT belongs to a turn this agent started."
  [session fact]
  (or (index-of (fact "turn_id") (session :turns))
      (index-of (get-in fact ["event" "metadata" "command_id"]) (session :commands))))

(defn- settle
  "PROMPT waits on a turn of SESSION: when the organism neither runs nor
  queues that turn and its end never came -- a queued turn cancelled leaves
  no fact -- it is answered now. A turn a restart cut off is the boot's to
  resume (turn.janet), held as running until it is: its end answers it."
  [agent session pending]
  (def link (session :ws))
  (when (and link pending (= pending (session :prompt)) (not= :slash (pending :turn)))
    (def st (try (get (link-call link {"type" "get_state" "session_id" (session :id)}) "response")
              ([_] nil)))
    (when (and (dictionary? st) (= pending (session :prompt))
               (or (nil? (pending :turn))
                   (and (not= (pending :turn) (st "turn_id"))
                        (not (find |(= (pending :turn) ($ "prompt_id")) (or (st "pending_prompts") []))))))
      (put session :prompt nil)
      (if (pending :cancelled)
        (respond agent (pending :id) @{"stopReason" "cancelled"})
        (respond-error agent (pending :id) -32603 "the organism went away and its turn with it")))))

(defn- cancel-turn
  "Ask the organism to cancel TURN of SESSION; the prompt waiting on it is
  answered when the turn ends."
  [agent session turn]
  (def pending (session :prompt))
  (when-let [link (session :ws)]
    (ev/go (fn []
             (try (link-call link {"type" "cancel_turn" "session_id" (session :id) "turn_id" turn})
               ([_] nil))
             (settle agent session pending)))))

(defn- turn-ended
  "TURN of SESSION ended as KIND says: the prompt that waits on it is answered."
  [agent session turn kind payload]
  (def pending (session :prompt))
  (when (and pending (= turn (pending :turn)))
    (put session :prompt nil)
    (cond (pending :cancelled) (respond agent (pending :id) @{"stopReason" "cancelled"})
          (= kind "turn.completed") (respond agent (pending :id) @{"stopReason" "end_turn"})
          (= kind "turn.cancelled") (respond agent (pending :id) @{"stopReason" "cancelled"})
          (respond-error agent (pending :id) -32603
                         (or (text (payload "detail")) (text (payload "error")) "the turn failed")))))

(defn- on-fact
  "Send the client what FACT, one durable fact of SESSION, says: as HISTORY
  (a load's replay) or as it lands."
  [agent session fact &opt history]
  (def ev (or (fact "event") {}))
  (def kind (ev "type"))
  (def payload (or (ev "payload") {}))
  (def turn (fact "turn_id"))
  (when-let [pending (session :prompt)]
    # A queued prompt learns its turn from the turn's own facts.
    (when (and (nil? (pending :turn)) turn
               (= (pending :command) (get-in ev ["metadata" "command_id"])))
      (put pending :turn turn)
      (unless (index-of turn (session :turns)) (array/push (session :turns) turn))
      (when (pending :cancelled) (cancel-turn agent session turn))))
  (case kind
    "turn.started" (put session :begun true)
    "turn.input_committed"
    (unless (and (not history) (own-turn? session fact))
      (chunk agent session "user_message_chunk"
             (let [m (payload "message")] (if (string? m) m (message-text m)))))
    "turn.assistant_message_completed"
    (let [message (payload "message")]
      (chunk agent session "agent_thought_chunk"
             (unsaid (if history "" (session :thought)) (thinking-text message payload)))
      (chunk agent session "agent_message_chunk"
             (unsaid (if history "" (session :said)) (message-text message)))
      (put session :said "")
      (put session :thought ""))
    "turn.tool_call_started" (send-update agent session (tool-call payload))
    "turn.tool_result" (send-update agent session (tool-result payload))
    (when (index-of kind ["turn.completed" "turn.failed" "turn.cancelled"])
      (put session :said "")
      (put session :thought "")
      (unless history (turn-ended agent session turn kind payload)))))

(defn- title-update
  "Tell the client SESSION's name is TITLE, when it names one."
  [agent session title]
  (when title
    (send-update agent session @{"sessionUpdate" "session_info_update" "title" title})))

(defn- commands-update
  "Tell the client the slash commands SESSION's prompts may run."
  [agent session]
  (def commands (available-commands agent))
  (unless (empty? commands)
    (send-update agent session @{"sessionUpdate" "available_commands_update" "availableCommands" commands})))

(defn- on-replay
  "One chunk of SESSION's replay: sent as history while a load waits on it,
  folded onto what was read after a resume, read for its cursor otherwise."
  [agent session frame payload]
  (unless (payload "replay_tail")
    (def resumed (payload "resumed_after"))
    (def final (or (nil? (payload "replay_chunk_index")) (payload "replay_chunk_final")))
    (each fact (filter dictionary? (or (payload "accumulated_frames") []))
      (def q (fact "seq"))
      (unless (and resumed q (session :cursor) (<= q (session :cursor)))
        (cond resumed (on-fact agent session fact)
              (= :history (session :replay)) (on-fact agent session fact true)
              (= "turn.started" (get-in fact ["event" "type"])) (put session :begun true))
        (when q (put session :cursor (max q (or (session :cursor) 0))))))
    (when final
      (when-let [c (frame "cursor")] (put session :cursor (max c (or (session :cursor) 0))))
      (put session :replay :quiet)
      (unless resumed (title-update agent session (text (payload "title"))))
      (when-let [id (session :opening)]
        (put session :opening nil)
        (respond agent id @{"configOptions" (config-options agent session)})
        (commands-update agent session)))))

(defn- on-result
  "A command's RESULT: the start_turn of the prompt in flight names its
  turn, or refuses it."
  [agent session result]
  (def pending (session :prompt))
  (when (and pending (pending :command) (= (pending :command) (result "command_id")))
    (if (= "rejected" (result "status"))
      (do (put session :prompt nil)
        (respond-error agent (pending :id)
                       (if (index-of (result "code") ["unknown_provider" "effort_unsupported" "session_pinned"])
                         -32602 -32603)
                       (or (text (result "message")) "the prompt was refused")))
      (let [turn (text (get-in result ["response" "turn_id"]))]
        (put session :begun true)
        (when turn
          (unless (index-of turn (session :turns)) (array/push (session :turns) turn))
          (put pending :turn turn)
          (when (pending :cancelled) (cancel-turn agent session turn)))))))

(defn- on-delta
  "One item_delta: streamed text and thinking go out as they come."
  [agent session payload]
  (def delta (or (payload "delta") {}))
  (def t (if (string? (delta "text")) (delta "text") ""))
  (case (delta "type")
    "text" (do (put session :said (string (session :said) t))
             (chunk agent session "agent_message_chunk" t))
    "reasoning" (do (put session :thought (string (session :thought) t))
                  (chunk agent session "agent_thought_chunk" t))
    # A retry voids what its attempt streamed: the next streams anew.
    "stream_reset" (do (put session :said "") (put session :thought ""))
    nil))

(defn- subscribe
  "Subscribe SESSION's link to SESSION alone, resumed past the newest fact
  read when one was."
  [session]
  (link-send (session :ws)
             {"type" "set_session_subscriptions"
              "subscriptions" [(if (session :cursor)
                                 {"session_id" (session :id) "cursor" (session :cursor)}
                                 {"session_id" (session :id)})]
              # this client answers the organism's questions
              "answers" true}))

(def allow-words
  "Words a question's choice begins with when it lets the thing asked about happen."
  ["allow" "yes" "approve" "accept" "ok" "run" "continue" "proceed"])

(defn choice-kind
  "The permission option kind CHOICE, one answer a question offers, reads as."
  [choice]
  (def word (string/ascii-lower (string/trim choice)))
  (def allow (some |(string/has-prefix? $ word) allow-words))
  (cond (and allow (string/find "always" word)) "allow_always"
        allow "allow_once"
        (string/find "always" word) "reject_always"
        "reject_once"))

(defn- on-questions
  "The organism's open questions: each new one of SESSION's goes to the
  client as a session/request_permission; one gone before the client
  answered is withdrawn."
  [agent session payload]
  (def open (filter |(and (dictionary? $) (= (session :id) ($ "session_id")))
                    (or (payload "questions") [])))
  (def asked (session :questions))
  (each q open
    (def qid (text (q "question_id")))
    (when (and qid (nil? (asked qid)))
      (def call @{"toolCallId" qid "title" (or (text (q "title")) "")})
      (when-let [d (text (q "detail"))]
        (put call "content" @[@{"type" "content" "content" (text-block d)}]))
      (put asked qid
           (request agent "session/request_permission"
                    @{"sessionId" (session :id)
                      "toolCall" call
                      "options" (seq [ch :in (or (q "choices") [])]
                                  @{"optionId" ch "name" ch "kind" (choice-kind ch)})}
                    [session qid]))))
  (each qid (keys asked)
    (unless (find |(= qid ($ "question_id")) open)
      (def id (asked qid))
      (put asked qid nil)
      (put-in agent [:asked id] nil)
      (notify agent "$/cancel_request" @{"requestId" id}))))

(defn- answered
  "The client's answer MESSAGE to a request of ours: a question's choice
  goes to the organism."
  [agent message]
  (def id (message "id"))
  (def context (get-in agent [:asked id]))
  (put-in agent [:asked id] nil)
  (when (indexed? context)
    (def [session qid] context)
    (put (session :questions) qid nil)
    (def outcome (get-in message ["result" "outcome"]))
    (def choice (and (dictionary? outcome) (= "selected" (outcome "outcome")) (text (outcome "optionId"))))
    (when (and choice (session :ws))
      (try (link-send (session :ws) {"type" "answer_question" "session_id" (session :id)
                                     "question_id" qid "answer" choice
                                     "command_id" (util/random-id "acp-" 12)})
        ([_] nil)))))

(defn- on-frame
  "One frame the gateway sent SESSION's link."
  [agent session frame]
  (def payload (or (frame "payload") {}))
  (case (payload "type")
    "session_stream_resumed" (on-replay agent session frame payload)
    "session_stream_event"
    (let [fact (payload "frame") c (frame "cursor")]
      (unless (or (not (dictionary? fact)) (and c (session :cursor) (<= c (session :cursor))))
        (on-fact agent session fact)
        (when c (put session :cursor c))))
    "item_delta" (on-delta agent session payload)
    "organism.questions" (on-questions agent session payload)
    "gateway_turn_command_result" (on-result agent session (or (payload "result") {}))
    # A name is no fact of the stream: the organism says it to every client.
    "session_titled" (when (= (session :id) (payload "session_id"))
                       (title-update agent session (text (payload "title"))))
    # The session's history moved under it: its whole replay again, read
    # for its cursor -- what the client already shows stays.
    "session_resync_required" (do (put session :cursor nil) (put session :replay :quiet)
                                (subscribe session))
    nil))

# ------------------------------------------------------------ the links

(var- reattach "Attach every lost link again (set below)." nil)

(defn- attach
  "Open SESSION's link to the gateway AGENT reaches and subscribe it. A
  gateway that is not there raises {:unreached why}."
  [agent session]
  (def link (try (open-link (agent :port)
                            (fn [f] (on-frame agent session f))
                            (fn [l]
                              (when (and (= l (session :ws)) (= :attached (session :link)))
                                (put session :link :lost)
                                (eprint "nodecode acp: the organism let go of " (session :id) "; attaching again")
                                (reattach agent))))
              ([e] (error {:unreached (string e)}))))
  (if (= :closed (session :link))
    (close-link link)
    (do (put session :ws link)
      (put session :link :attached)
      (try (subscribe session) ([e] (error {:unreached (string e)})))))
  session)

(defn- detach
  "Let go of SESSION's link for good."
  [session]
  (put session :link :closed)
  (when-let [l (session :ws)]
    (put session :ws nil)
    (close-link l)))

(defn- give-up
  "SESSIONS lost their organism for good: their prompts fail with WHY, and
  the agent ends."
  [agent sessions why]
  (each session sessions
    (when-let [pending (session :prompt)]
      (put session :prompt nil)
      (respond-error agent (pending :id) -32603 why)))
  (unless (empty? sessions) (end agent why)))

(defn- find-port
  "The port of the organism serving the store now, started here when none
  does, by DEADLINE; nil past it."
  [agent deadline]
  (def left (- deadline (util/monotonic)))
  (when (pos? left)
    (try
      (let [[port proc] (client/find-or-start (agent :store-path) :seconds left)
            old (agent :proc)]
        # An organism this process started and that no longer serves is
        # reaped; the one started now is stopped when stdin ends.
        (when (and old (or proc (not= (get old :pid) (get (store/read-owner (agent :store-path)) "pid"))))
          (put agent :proc nil)
          (ev/go (fn [] (try (os/proc-wait old) ([_] nil)))))
        (when proc (put agent :proc proc))
        port)
      ([_] nil))))

(set reattach
  (fn [agent]
    (unless (agent :reattaching)
      (put agent :reattaching true)
      (ev/go
        (fn []
          (defer (put agent :reattaching false)
            (def deadline (+ (util/monotonic) reattach-seconds))
            (forever
              (def lost (filter |(= :lost ($ :link)) (values (agent :sessions))))
              (when (empty? lost) (break))
              (def port (find-port agent deadline))
              (when (nil? port)
                (give-up agent lost "no organism serves this home any more")
                (break))
              (put agent :port port)
              (each session lost
                (try (do (attach agent session)
                       # A prompt whose turn the organism no longer runs is answered.
                       (when (session :prompt) (ev/go (fn [] (settle agent session (session :prompt))))))
                  ([_] (unless (= :closed (session :link)) (put session :link :lost)))))
              (when (>= (util/monotonic) deadline)
                (give-up agent (filter |(not= :attached ($ :link)) lost)
                         "the organism could not be reached again")
                (break))
              (ev/sleep 0.05))))))))

# -------------------------------------------------------------- requests

(defn- session-of
  "The session PARAMS' sessionId names; with OPEN, one this client opened."
  [agent params &opt open]
  (def id (text (params "sessionId")))
  (unless id (refuse -32602 "sessionId is required"))
  (or (get-in agent [:sessions id])
      (when open (refuse -32002 "session " id " is not open here: session/load or session/resume it first"))))

(defn- cwd-of
  "The absolute folder PARAMS' cwd names."
  [params]
  (def cwd (text (params "cwd")))
  (unless (and cwd (util/absolute? cwd)) (refuse -32602 "cwd must be an absolute path"))
  cwd)

(defn- new-session-record [id cwd &named replay opening]
  @{:id id :cwd cwd :ws nil :link :attaching :cursor nil :replay (or replay :quiet)
    :opening opening :prompt nil :turns @[] :commands @[] :said "" :thought ""
    :begun false :pick nil :questions @{}})

(defn- open-session
  "Register SESSION and attach its link, its replay read as its :replay says."
  [agent session]
  (def old (get-in agent [:sessions (session :id)]))
  (put-in agent [:sessions (session :id)] session)
  # Opened again: the link before goes, and the prompt it carried is
  # answered, since its turn's end now reaches the new link alone.
  (when old
    (when-let [pending (old :prompt)]
      (put old :prompt nil)
      (respond agent (pending :id) @{"stopReason" "cancelled"}))
    (detach old))
  (try (attach agent session)
    ([e] (put-in agent [:sessions (session :id)] nil)
      (refuse -32603 (if (dictionary? e) (e :unreached) e)))))

(defn- initialize [agent params]
  @{"protocolVersion" protocol-version
    "agentCapabilities" @{"loadSession" true
                          "promptCapabilities" @{"image" true "audio" false "embeddedContext" true}
                          "mcpCapabilities" @{"http" false "sse" false}
                          "sessionCapabilities" @{"list" @{} "resume" @{} "close" @{}}}
    "authMethods" @[]
    "agentInfo" @{"name" "nodecode" "title" "Nodecode" "version" organism/version}})

(defn- new-session
  "session/new: a fresh gateway session working in the client's folder.
  Returns [result after]."
  [agent params]
  (def cwd (cwd-of params))
  (def r (ask agent {"type" "create_session" "request" {"cwd" cwd}}))
  (def id (or (text (get-in r ["response" "session_id"])) (refuse -32603 "the organism made no session")))
  (def session (new-session-record id cwd))
  (open-session agent session)
  [@{"sessionId" id "configOptions" (config-options agent session)}
   (fn [] (commands-update agent session))])

(defn- load-session
  "session/load (HISTORY: the conversation sent again as updates) or
  session/resume: the session's link, answered once its replay is read."
  [agent id params history]
  (def cwd (cwd-of params))
  (def sid (text (params "sessionId")))
  (unless sid (refuse -32602 "sessionId is required"))
  # The organism's own answer: an unknown id is the client's not-found.
  (ask agent {"type" "get_state" "session_id" sid})
  (open-session agent (new-session-record sid cwd :replay (if history :history :quiet) :opening id))
  # Answered from the link, once the replay ends (on-replay).
  :deferred)

(defn- list-sessions
  "session/list: this home's sessions, the most recently active first, a
  page at a time, those begun in CWD alone when it is given."
  [agent params]
  (def cwd (text (params "cwd")))
  (def start (or (when-let [c (text (params "cursor"))] (scan-number c)) 0))
  (def rows (filter |(or (nil? cwd) (= cwd ($ "cwd")))
                    (or (get-in (ask agent {"type" "list_sessions"}) ["response" "sessions"]) [])))
  (def n (length rows))
  (def page (slice rows (min start n) (min (+ start session-page) n)))
  (def out @{"sessions" (seq [row :in page]
                          (def s @{"sessionId" (row "session_id") "cwd" (or (text (row "cwd")) "")})
                          (when-let [t (text (row "title"))] (put s "title" t))
                          (when-let [t (text (row "updated_at"))] (put s "updatedAt" t))
                          s)})
  (when (< (+ start session-page) n) (put out "nextCursor" (string (+ start session-page))))
  out)

(defn- cancel
  "Stop SESSION's prompt in flight: its turn is cancelled, and the prompt is
  answered `cancelled` when the turn ends."
  [agent session]
  (when-let [pending (session :prompt)]
    (put pending :cancelled true)
    (when (and (string? (pending :turn)) (session :ws))
      (cancel-turn agent session (pending :turn)))))

(defn- close-session
  "session/close: its turn cancelled, its prompt answered, its link let go."
  [agent params]
  (when-let [session (session-of agent params)]
    (cancel agent session)
    (put-in agent [:sessions (session :id)] nil)
    (when-let [pending (session :prompt)]
      (put session :prompt nil)
      (respond agent (pending :id) @{"stopReason" "cancelled"}))
    (detach session))
  nil)

(defn- percent-decode [s]
  (def out @"")
  (var i 0)
  (while (< i (length s))
    (def c (s i))
    (if-let [hex (and (= c (chr "%")) (<= (+ i 3) (length s)) (scan-number (string/slice s (inc i) (+ i 3)) 16))]
      (do (buffer/push-byte out hex) (+= i 3))
      (do (buffer/push-byte out c) (++ i))))
  (string out))

(defn- uri-path
  "URI as the path it names when it is a file: URI, else URI itself."
  [uri]
  (cond (not (string? uri)) ""
        (string/has-prefix? "file://" uri) (percent-decode (string/slice uri 7))
        uri))

(defn- prompt-content
  "The prompt's content BLOCKS as [text images]: the text a turn is asked,
  files the client attached named or written out in it, and its pictures as
  [media-type base64]."
  [blocks]
  (def images @[])
  (def parts @[])
  (each block (or blocks [])
    (when (dictionary? block)
      (case (block "type")
        "text" (array/push parts (if (string? (block "text")) (block "text") ""))
        "image" (let [data (text (block "data")) media (text (block "mimeType"))]
                  (when (and data media) (array/push images [media data])))
        "resource_link" (array/push parts (string (or (text (block "name")) "file") ": " (uri-path (block "uri"))))
        "resource" (let [resource (or (block "resource") {})
                         t (resource "text")
                         where (uri-path (resource "uri"))]
                     (array/push parts (if (string? t)
                                         (string where ":\n```\n" t "\n```")
                                         (string "attached: " where))))
        nil)))
  [(string/join parts "\n\n") images])

(defn- slash
  "Run LINE, a slash command, in SESSION as the shell runs it, its answer
  the turn's text."
  [agent id session line]
  (def pending @{:id id :command nil :turn :slash :cancelled false})
  (put session :prompt pending)
  (def name (slash-name line))
  (def args (string/trim (string/slice line (inc (length name)))))
  (ev/go (fn []
           (try
             (let [answer (ask agent {"type" "run_command" "name" name "args" args "session_id" (session :id)})]
               (chunk agent session "agent_message_chunk" (or (answer "message") ""))
               (when (= pending (session :prompt))
                 (put session :prompt nil)
                 (respond agent id @{"stopReason" (if (pending :cancelled) "cancelled" "end_turn")})))
             ([e]
               (when (= pending (session :prompt)) (put session :prompt nil))
               (if (refusal? e)
                 (respond-error agent id (e :code) (e :message))
                 (respond-error agent id -32603 (string e)))))))
  :deferred)

(defn- start-prompt
  "session/prompt: the turn it starts, answered with its stop reason when it
  ends -- or, a line naming a slash command, that command run."
  [agent id params]
  (def session (session-of agent params true))
  (def [t images] (prompt-content (params "prompt")))
  (when (and (util/blank? t) (empty? images)) (refuse -32602 "the prompt is empty"))
  (when (session :prompt) (refuse -32602 "a prompt is already running in session " (session :id)))
  (if (and (empty? images) (slash-command? agent t))
    (slash agent id session t)
    (do
      (def deadline (+ (util/monotonic) reattach-seconds))
      (while (and (not (index-of (session :link) [:attached :closed])) (< (util/monotonic) deadline))
        (ev/sleep 0.05))
      (unless (index-of (session :link) [:attached :closed]) (refuse -32603 "the organism is not reachable"))
      (when (= :closed (session :link)) (refuse -32002 "session " (session :id) " is closed"))
      (def command (util/random-id "command-" 16))
      (put session :prompt @{:id id :command command :turn nil :cancelled false})
      (array/push (session :commands) command)
      (def request @{"prompt" t})
      (unless (empty? images)
        (put request "content" @[@{"type" "text" "text" t}
                                 ;(seq [[media data] :in images]
                                    @{"type" "image" "source" @{"media_type" media "data" data}})]))
      # A pick made before the session began rides its turns; once begun,
      # a pick re-pins the session through its routes instead.
      (when-let [pick (session :pick)]
        (each [k key] [[:provider "provider"] [:model "model"] [:effort "effort"]]
          (when (pick k) (put request key (pick k)))))
      (try (link-send (session :ws) {"type" "start_turn" "command_id" command "correlation_id" command
                                     "session_id" (session :id) "request" request})
        ([e] (put session :prompt nil)
          (refuse -32603 "the prompt could not be sent: " e)))
      :deferred)))

(defn- set-config-option
  "session/set_config_option: the session's model or reasoning effort -- a
  session begun takes it through its routes, as a /models pick does; one not
  yet begun on its first turn."
  [agent params]
  (def session (session-of agent params true))
  (def config (text (params "configId")))
  (def value (text (params "value")))
  (unless value (refuse -32602 "value is required"))
  (def pick (or (session :pick) @{}))
  (case config
    "model" (let [[p m] (split-model-value value)]
              (put pick :provider p)
              (put pick :model m))
    "effort" (put pick :effort (if (= value "default") nil value))
    (refuse -32602 "no config option " (string/format "%j" (or config "")) ": model and effort are"))
  (if (session :begun)
    # The session's own pin takes it, and the pick no longer rides a turn:
    # what a pick before the first turn held lands with it.
    (do
      (when (pick :model)
        (control-route agent "POST" (session-path (session :id) "model")
                       {"provider" (pick :provider) "model" (pick :model)}))
      (when (or (= config "effort") (pick :effort))
        (control-route agent "POST" (session-path (session :id) "effort") {"effort" (or (pick :effort) :null)}))
      (put session :pick nil))
    (put session :pick pick))
  @{"configOptions" (config-options agent session)})

(defn- dispatch
  "One message from the client: a request answered, a notification acted
  on, or an answer to a request of ours (a question's permission prompt)."
  [agent message]
  (def method (message "method"))
  (def id (message "id"))
  (def params (if (dictionary? (message "params")) (message "params") @{}))
  (cond
    (nil? method) (when id (answered agent message))
    (nil? id) (when (= method "session/cancel")
                (when-let [session (try (session-of agent params true) ([_] nil))]
                  (cancel agent session)))
    (try
      (let [[result after]
            (case method
              "initialize" [(initialize agent params)]
              "authenticate" [nil]
              "session/new" (new-session agent params)
              "session/load" [(load-session agent id params true)]
              "session/resume" [(load-session agent id params false)]
              "session/list" [(list-sessions agent params)]
              "session/close" [(close-session agent params)]
              "session/prompt" [(start-prompt agent id params)]
              "session/set_config_option" [(set-config-option agent params)]
              (refuse -32601 method " is not a method this agent has"))]
        (unless (= result :deferred)
          (respond agent id result)
          (when after (after))))
      ([e] (if (refusal? e)
             (respond-error agent id (e :code) (e :message))
             (respond-error agent id -32603 (string e)))))))

(defn- read-line
  "One line from the client: a message, or the error a line that is none answers."
  [agent line]
  (def [ok message] (try [true (json/decode line)] ([_] [false nil])))
  (cond (not ok) (respond-error agent nil -32700 "not JSON")
        (dictionary? message) (dispatch agent message)
        (respond-error agent nil -32600 "a message is one JSON object")))

# --------------------------------------------------------------- process

(defn main
  "`nodecode acp`: an Agent Client Protocol agent on stdio for the organism
  serving STORE-PATH, started here and fronted by this process when none
  does. Returns 0 when stdin ends, 1 when the organism could not be reached
  again."
  [store-path]
  (def [port proc] (client/find-or-start store-path))
  (def agent @{:port port :proc proc :store-path store-path :sessions @{} :control nil :asked @{} :next-id 0
               :outcome nil :done (ev/chan 1) :reattaching false})
  (def lines (stdin/lines))
  (while (nil? (agent :outcome))
    (def [_ ch v] (ev/select lines (agent :done)))
    (cond
      (= ch (agent :done)) nil
      (= v :eof) (end agent :eof)
      (let [line (string/trim v " \t\r")]
        (unless (empty? line)
          (try (read-line agent line) ([e] (eprint "nodecode acp: " e)))))))
  (each session (values (agent :sessions)) (detach session))
  # Stop the organism this process started; one that was serving keeps running.
  (when-let [p (agent :proc)]
    (try (ask agent {"type" "shutdown"}) ([_] nil))
    (os/proc-wait p))
  (when-let [l (agent :control)] (close-link l))
  (if (= :eof (agent :outcome)) 0
    (do (eprint "nodecode: " (agent :outcome)) 1)))
