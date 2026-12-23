# turn.janet -- sessions and the agent loop.
#
# SPDX-License-Identifier: MIT
#
# A session is a line of turns over one log.  A turn is: the prompt is
# committed, then rounds -- the model streams one assistant message, its
# tool calls run (in parallel, bounded), their results are committed --
# until a message calls no tool.  Every step is a durable fact; streaming
# text is a live frame only.  One turn runs per session; a second prompt
# queues behind it, and a steer joins the running turn at its next round
# boundary.  Each turn runs as a supervised task; cancelling it raises in
# its fiber and interrupts the evals it started.

(import ./util)
(import ./json)
(import ./store)
(import ./config)
(import ./registry)
(import ./provider)
(import ./context)
(import ./exec)
(import ./execs)
(import ./side)
(import ./evolve)
(import ./tasks)
(import ./organism)
(import ./sandbox)
(import ./client)
(import ./cache-warming)
(import ./checkpoint)
(import ./catalog)
(import ./observe)
(import ./image/facts)
(import ./replay)
(import ./slot)
(import ./tui/format)

(def runtime @{})          # sid -> @{:queue :turn :steer :task}
(def tools @{})            # name -> {:spec :run}

(var- wake-hook nil)       # set below to `wake`; run-tool reports exits through it

(def helper-names ["sh" "edit" "write-file" "read-file" "look" "help" "fork" "patch" "$"])

# -------------------------------------------------------------- tools

(defn register-tool
  "Offer the model a tool: NAME, DESCRIPTION, a JSON-schema SCHEMA, and RUN,
  (fn [input ctx]) returning text, or [text is-error]."
  [name description schema run]
  (put tools (string name) {:spec {"name" (string name) "description" description "input_schema" schema}
                            :run run})
  (string name))

(defn unregister-tool [name] (put tools (string name) nil))

(defn guest? [session] (= "guest" (get session "kind")))

(defn- guest-tools
  "The registered tools a guest session may call: only those the operator
  lists in gateway.guest_tools. They run in this process, with its authority."
  []
  (or (config/get-in ["gateway" "guest_tools"]) []))

(registry/defl tool-specs
  "The tools offered to the model this round."
  [session]
  (def offered (if (guest? session)
                 (filter |(index-of ($ 0) (guest-tools)) (pairs tools))
                 (pairs tools)))
  [exec/tool-spec ;(map |(get-in $ [1 :spec]) (sort-by first offered))])

# ------------------------------------------------------------ sessions

(defn- rt [sid]
  (or (runtime sid)
      (let [r @{:queue @[] :turn nil :steer @[] :task nil}] (put runtime sid r) r)))

(defn new-session
  "Make a session. Returns its id: ID when one is given (a client that
  minted it, or a name the caller keeps, as a channel room's), else a
  fresh one. Without CWD a child takes the folder its PARENT has now (a
  move-sessions since its parent's birth included), any other session the
  process's."
  [&named id cwd parent kind fork-cursor anchor-turn-id target owner]
  (def sid (or id (util/random-id "s-" 8)))
  (def t (or target {}))
  (def cwd (or cwd (when parent (get (store/session (organism/store) parent) "cwd")) (os/cwd)))
  (store/append (organism/store) sid "session.created"
                @{"cwd" cwd "parent" parent "kind" (or kind "shell") "owner" owner
                  "fork_cursor" fork-cursor "anchor-turn-id" anchor-turn-id
                  "provider" (t "provider") "model" (t "model") "effort" (t "effort")})
  sid)

(defn session [sid]
  (def s (store/session (organism/store) sid))
  (when s (merge s {:id sid})))

(defn session-target [sid &opt overrides]
  (def s (or (session sid) {}))
  (provider/target (merge {"provider" (s "provider") "model" (s "model") "effort" (s "effort")}
                          (or overrides {}))))

(defn content-of
  "A prompt as content blocks: TEXT alone, or the wire's content items."
  [request]
  (cond
    (string? request) @[@{"type" "text" "text" request}]
    (request "content")
    (seq [item :in (request "content")]
      (case (item "type")
        "image" @{"type" "image" "media_type" (get-in item ["source" "media_type"]) "data" (get-in item ["source" "data"])}
        @{"type" "text" "text" (or (item "text") "")}))
    @[@{"type" "text" "text" (or (request "prompt") "")}]))

# ------------------------------------------------------------- running

(defn- append [sid type payload &opt turn-id command-id]
  (store/append (organism/store) sid type payload :turn-id turn-id :command-id command-id))

(defn- append-regardless
  "Append what a turn was given, paid for or ended on: it reaches every
  client though the log cannot be written (store/append's REGARDLESS)."
  [sid type payload turn-id &opt command-id]
  (store/append (organism/store) sid type payload :turn-id turn-id :command-id command-id :regardless true))

(defn- delta-frame
  "DELTA of TURN's running round as the gateway's item_delta frame."
  [turn delta]
  @{"type" "item_delta" "session_id" (turn :sid) "turn_id" (turn :id) "delta" delta})

(defn- part-delta
  "PART of a streaming round as a delta: whole, or of its text only TEXT, the
  newest.  A call's arguments always go whole."
  [part &opt text]
  (if (= "tool_call" (part :type))
    @{"type" "tool_call" "index" (part :index) "name" (part :name) "arguments" (string (part :text))}
    @{"type" (part :type) "text" (string (or text (part :text)))}))

(defn- stream-delta
  "Add the provider's delta D to what TURN's round has streamed (:partial, its
  thoughts, texts and calls in order) and publish it."
  [turn d]
  (def parts (turn :partial))
  (def text (or (d "text") ""))
  (defn part-of [kind]
    (def newest (last parts))
    (if (and newest (= kind (newest :type))) newest
      (last (array/push parts @{:type kind :text @"" :started (util/monotonic)}))))
  (def part
    (case (d "kind")
      "text" (part-of "text")
      "thinking" (part-of "reasoning")
      "tool_call" (last (array/push parts @{:type "tool_call" :index (d "index") :name (d "name") :text @"" :started (util/monotonic)}))
      "tool_input" (find |(and (= "tool_call" ($ :type)) (= (d "index") ($ :index))) (reverse parts))))
  (when part
    (buffer/push (part :text) text)
    (organism/publish (delta-frame turn (part-delta part text)) (turn :sid))))

(defn- stream-afresh
  "What TURN's round has streamed is void: another attempt streams it from
  its start.  RETRY, the retry it waits for, is what a live bar counts."
  [turn &opt retry]
  (put turn :partial @[])
  (put turn :retry (when retry {:said retry :due (+ (util/monotonic) (retry "delay_seconds"))}))
  (organism/publish (delta-frame turn @{"type" "stream_reset" "retry" retry}) (turn :sid)))

(defn streamed-so-far
  "The item_delta frames that bring a client attaching now to where SID's
  running round is: the retry it waits for, or all it has streamed, which no
  fact holds yet.  A thought says how long it took (elapsed_ms)."
  [sid]
  (def turn (get (rt sid) :turn))
  (def parts (or (get turn :partial) []))
  (def retry (get turn :retry))
  (cond
    (not (empty? parts))
    (seq [i :range [0 (length parts)]]
      (def delta (part-delta (parts i)))
      (when (= "reasoning" (delta "type"))
        (put delta "elapsed_ms" (math/round (* 1000 (- (get-in parts [(inc i) :started] (util/monotonic)) ((parts i) :started))))))
      (delta-frame turn delta))
    retry
    [(delta-frame turn @{"type" "stream_reset"
                         "retry" (merge (retry :said) {"delay_seconds" (max 0 (- (retry :due) (util/monotonic)))})})]
    []))

(defn- assistant-wire
  "BLOCKS (the turn's content blocks) as the protocol's assistant message:
  {role content tool_calls}, content a string or null."
  [blocks]
  (def text (util/text-of-blocks blocks))
  (def calls (seq [b :in blocks :when (= "tool_call" (b "type"))]
               @{"id" (b "id") "type" "function"
                 "function" @{"name" (b "name") "arguments" (json/encode (or (b "input") @{}))}}))
  (def m @{"role" "assistant" "content" (if (util/blank? text) :null text)})
  (unless (empty? calls) (put m "tool_calls" calls))
  m)

(var- prompt-sequence 0)

(defn- committed
  "turn.input_committed's payload: the protocol's fields, and the content
  blocks the context is rebuilt from."
  [turn text content disposition &opt extra]
  (def images (facts/prompt-images content))
  (merge @{"role" "user" "message" text "prompt-id" (or (turn :command-id) (turn :id))
           "sequence" (++ prompt-sequence) "disposition" disposition "content" content}
         (if images {"metadata" @{"images" images}} {})
         (or extra {})))

(def quiet-exit-seconds "How soon after its turn rests a read exit stays quiet." 5)

(defn- quiet-exit?
  "Whether EV's exit need not wake SID's model: it ended cleanly, its turn
  (the one that ran it) rested a moment ago with no turn running since,
  and the model had looked at it and read all it printed.  The exit fact
  is kept either way; only the second, paid turn that retold it is not."
  [sid ev]
  (def r (rt sid))
  (def [tid at] (or (r :rested) [nil nil]))
  (and (nil? (r :turn)) (empty? (or (r :queue) []))
       (= :exited (ev :status)) (not (ev :error))
       (ev :looked) (= (ev :read-pos) (length (ev :output)))
       tid (= tid (ev :turn-id))
       (< (- (os/clock :monotonic) at) quiet-exit-seconds)))

(defn- run-tool
  "Run one tool call. Returns [text is-error]."
  [sid turn call turn-evals]
  (def name (call "name"))
  (def input (or (call "input") @{}))
  (def s (session sid))
  (def guest (guest? s))
  (def isolation (if guest "worker" (config/get-in ["eval" "isolation"] "in-process")))
  (cond
    (and guest (not= name "eval") (not (index-of name (guest-tools))))
    [(string "no tool named " name " is offered to this session") true]
    (and (= name "eval") (= isolation "worker"))
    (if (not (string? (input "form")))
      ["eval needs `form`: one or more Janet forms as a string" true]
      (sandbox/run (client/self) (input "form") :strings (input "strings")
                   :policy (if guest
                             (config/get-in ["gateway" "guest_policy"] "pure")
                             (config/get-in ["eval" "policy"] "readonly"))
                   :seconds (/ (or (input "yield_time_ms") 30000) 1000)
                   :memory-mb (config/get-in ["eval" "memory_mb"] 1024)
                   :cwd (s "cwd")))
    (= name "eval")
    (let [
          [text err ev] (exec/run input :session-id sid :cwd (s "cwd")
                                  :no-keep (turn :no-keep) :tool-call-id (call "id")
                                  :on-start (fn [ev]
                                              (put ev :tool-call-id (call "id"))
                                              (put ev :turn-id (turn :id))
                                              (array/push turn-evals (ev :id)))
                                  :on-exit (fn [ev]
                                             # The durable exit fact first, then the wake that tells the model.
                                             (execs/record-exit ev)
                                             (unless (quiet-exit? sid ev)
                                               (wake-hook sid (string "[eval " (ev :id) " exited: " (ev :status) "]\n" (ev :result)))))
                                  :on-held-failure (fn [n e] (wake-hook sid (string "[held definition " n " failed its first run and was restored: " e "]"))))]
      (when ev
        # Its exit fact and its frames name the call and turn it ran for.
        (put ev :tool-call-id (call "id"))
        (put ev :turn-id (turn :id))
        (each a (get-in ev [:ctx :attachments] []) (array/push (turn :attachments) a)))
      # The verbs' receipts ride the result for the transcript's words.
      [text err (get-in ev [:ctx :calls]) (get-in ev [:ctx :image])])
    (tools name)
    (let [[ok v] (try [true ((get-in tools [name :run]) input @{:session-id sid :turn-id (turn :id)})]
                   ([e] [false (string "ERROR: " e)]))]
      (cond (not ok) [v true]
            (tuple? v) [(string (v 0)) (truthy? (v 1))]
            [(if (string? v) v (string/format "%q" v)) false]))
    (index-of name helper-names)
    [(string name " is a helper inside eval, not a tool: call eval with a form such as (" name " ...)") true]
    [(string "no tool named " name "; the tools are: " (string/join ["eval" ;(keys tools)] ", ")) true]))

(defn context-edge-length-cut?
  "Whether a round that finished on STOP-REASON with OUTPUT tokens was cut
  by the context edge rather than by an output cap we asked for: a length
  finish with no cap sent, or one the stream stopped short of (upstream's
  context-edge-length-cut-p)."
  [stop-reason output cap]
  (and (index-of stop-reason provider/length-finishes)
       (or (nil? cap) (and (number? output) (< output cap)))))

(defn- context-edge-cut-recovery
  "Recover round RESULT of turn TID from a context-edge length cut: seal it
  as a voided attempt, bill its usage voided, evict one turn. Returns the
  evicted turn ids, or nil when RESULT was no such cut or nothing is
  evictable (the round then records as it came)."
  [st sid tid t result]
  (def u (or (result "usage") {}))
  (def cap (provider/output-cap (provider/target {"provider" (result "provider") "model" (result "model")
                                                  "effort" (t "effort")})))
  (when (context-edge-length-cut? (result "stop_reason") (u "output_tokens") cap)
    (def step (take 1 (context/evict-for-budget st sid tid -1)))
    (unless (empty? step)
      (context/record-eviction st sid step "provider_rejected" tid)
      (def text (util/text-of-blocks (result "content")))
      (def reasoning (util/text-of-blocks (result "content") "" "thinking"))
      (append sid "turn.attempt_voided"
              @{"attempt" 1 "reasoning" reasoning "text" text "detail" "context-edge length cut"
                "disposition" "rerun" "stream-duration-ms" 0} tid)
      (append-regardless sid "turn.usage"
              @{"input-tokens" (or (u "input_tokens") 0) "output-tokens" (or (u "output_tokens") 0)
                "cached-input-tokens" (or (u "cache_read") 0) "cache-write-tokens" (or (u "cache_write") 0)
                "total-tokens" (+ (or (u "input_tokens") 0) (or (u "output_tokens") 0))
                "cost_known" false "cost_usd" 0 "finish-reason" "length"
                "model" (result "model") "provider" (result "provider") "reasoning-effort" (t "effort")
                "voided" true "estimated" false "usage" u} tid)
      step)))

(registry/defl tool-call
  "The tool point (upstream's :tool hook point): every tool call of a turn
  passes through here.  OP is @{:name :arguments :call-id :session-id
  :turn-id}; the answer is [text is-error].  A hook (fn [next op]) observes
  a call, rewrites it by passing another op to NEXT, or vetoes it by
  answering without calling NEXT."
  [op]
  (run-tool (op :session-id) (op :turn)
            @{"name" (op :name) "input" (op :arguments) "id" (op :call-id)}
            (op :evals)))

# ------------------------------------------------------------- the meter
# A turn may run under a budget: seconds, tool calls, billable tokens.  The
# owner of a session's turns says which by hooking turn-budget for its own
# sessions; no turn is capped by default.  A call past the budget is
# refused, a round that calls tools after a refusal ends the turn, and a
# budgeted turn's results carry a spend line (upstream engine/meter.lisp).

(registry/defl turn-budget
  "The limits TURN -- @{:session-id :turn-id :parent} of a turn that is
  opening -- runs under: @{:seconds N :calls N :tokens N}, each key
  optional, or nil for none."
  [turn]
  nil)

(def budget-nearly-spent "The share of a budget past which the spend line says to finish." 0.8)

(defn- budget-limits [v]
  (when (dictionary? v)
    (def out @{})
    (when (and (number? (v :seconds)) (pos? (v :seconds))) (put out :seconds (v :seconds)))
    (when (and (int? (v :calls)) (>= (v :calls) 0)) (put out :calls (v :calls)))
    (when (and (int? (v :tokens)) (pos? (v :tokens))) (put out :tokens (v :tokens)))
    (unless (empty? out) out)))

(defn- round-window
  "The window a round on PROVIDER's MODEL runs under: the context read's
  belief for that model (configured, learned or the default), nil when no
  source knows it."
  [p m]
  (when (and (string? p) (string? m))
    (try (context/window {"provider" p "model" m}) ([_] nil))))

(defn- note-round-context
  "Fold a round's usage U into LIVE past its token counts (upstream's
  NOTE-ROUND): cache reads; the prompt it placed in the window (input,
  cache reads and cache writes, the footer's rule) against the window it
  ran under; and, when it said something the operator reads, the clock
  quiet-seconds counts from."
  [live u p m text?]
  (put live :cached (+ (live :cached) (or (u "cache_read") 0)))
  (def prompt (filter number? [(u "input_tokens") (u "cache_read") (u "cache_write")]))
  (unless (empty? prompt) (put live :context-tokens (sum prompt)))
  (def w (round-window p m))
  (when (and (int? w) (pos? w)) (put live :context-window w))
  (when text? (put live :text-at (util/now-ms))))

(defn- billable [live] (+ (live :input) (live :output) (live :reasoning)))

(defn- live-seconds [live] (/ (- (util/now-ms) (live :started)) 1000))

(defn- budget-share [live]
  (when-let [b (live :budget)]
    (max (if (b :seconds) (/ (live-seconds live) (b :seconds)) 0)
         (cond (nil? (b :calls)) 0 (zero? (b :calls)) 1 (/ (live :calls) (b :calls)))
         (if (b :tokens) (/ (billable live) (b :tokens)) 0))))

(defn- budget-text [live]
  (def b (live :budget))
  (string/join (filter identity
                       [(when (b :seconds) (string (util/duration-text (live-seconds live)) " of " (util/duration-text (b :seconds))))
                        (when (b :calls) (string (live :calls) " of " (b :calls) " calls"))
                        (when (b :tokens) (string (billable live) " of " (b :tokens) " tokens"))])
               ", "))

(defn- meter-call
  "Count one tool call of LIVE's turn, or refuse it: nil when it may run,
  else the text it answers instead."
  [live]
  (def share (and live (budget-share live)))
  (cond
    (nil? live) nil
    (and share (>= share 1))
    (do (put live :closing true)
      (string "ERROR: refused: this turn has spent its budget (" (budget-text live)
              "). No tool call runs from here: answer now with what is done and what is left."))
    (do (++ (live :calls)) nil)))

(def context-line-ratio
  "How full the window is before a turn without a budget says so on every
  result: `context 95k of 180k'."
  0.5)

(def context-line-floor-tokens
  "The context a result says out loud from, whatever the window is: the
  smaller of it and context-line-ratio's share of the window binds."
  60000)

(defn- context-text
  "The context the newest round of LIVE filled, `context 87k of 1M', the
  window left out when nothing knows it, or nil before a round reported."
  [live]
  (when-let [tokens (live :context-tokens)]
    (string "context " (format/format-token-count tokens)
            (if-let [w (live :context-window)] (string " of " (format/format-token-count w)) ""))))

(defn- context-line-due?
  "Whether LIVE's results say how full the window is: past the smaller of
  context-line-floor-tokens and context-line-ratio of the window."
  [live]
  (def w (live :context-window))
  (def ratio (when (and (number? w) (pos? w)) (* context-line-ratio w)))
  (def threshold (if ratio (min ratio context-line-floor-tokens) context-line-floor-tokens))
  (and (live :context-tokens) (>= (live :context-tokens) threshold)))

(defn clock-text
  "TIME (seconds since the epoch, now by default) as the spend line's wall
  clock, `Wed 2026-09-16 18:37 +02:00': the weekday, the date, the minute and
  the UTC offset in effect on this machine, daylight saving included."
  [&opt time]
  (def time (math/floor (or time (os/time))))
  (def d (os/date time true))
  (def east-minutes (math/round (/ (- (os/mktime d false) time) 60)))
  (def [hours minutes] [(div (math/abs east-minutes) 60) (mod (math/abs east-minutes) 60)])
  (string/format "%s %04d-%02d-%02d %02d:%02d %s%02d:%02d"
                 (["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"] (d :week-day))
                 (d :year) (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes)
                 (if (neg? east-minutes) "-" "+") hours minutes))

(defn- spend-line
  "LIVE's spend as the bracketed line a result carries, and past
  budget-nearly-spent of the budget what to do about it."
  [live]
  (def b (live :budget))
  (def share (budget-share live))
  (string "[" (string/join (filter identity
                                   [(string "turn " (util/duration-text (live-seconds live))
                                            (if (b :seconds) (string " of " (util/duration-text (b :seconds))) ""))
                                    (string (live :rounds) " round" (if (= 1 (live :rounds)) "" "s"))
                                    (if (b :calls) (string (live :calls) " of " (b :calls) " calls")
                                      (string (live :calls) " call" (if (= 1 (live :calls)) "" "s")))
                                    (when (b :tokens) (string (billable live) " of " (b :tokens) " tokens"))
                                    (context-text live)
                                    (clock-text)])
                           " · ")
          (cond (>= share 1) "; the budget is spent: the next tool call is refused, so answer with what is done and what is left"
                (>= share budget-nearly-spent) "; the budget is nearly spent: finish, then answer with what is done and what is left"
                "")
          "]"))

# ------------------------------------------------------------ round point

(registry/defl turn-round
  "The round point (upstream's :round hook point): called as each model
  request of a turn is about to be built.  OP is @{:session-id :turn-id
  :turn :round}; a hook adds to the request with turn-context-prompt."
  [op]
  nil)

(defn turn-context-prompt
  "Put TEXT into the round about to be asked of OP's turn, as a user
  message after its tool results (a reminder, not the operator's words)."
  [op text]
  (store/append (organism/store) (op :session-id) "turn.input_committed"
                @{"role" "user" "message" text "disposition" "context" "kind" "context"
                  "content" @[@{"type" "text" "text" text}]}
                :turn-id (op :turn-id)))

# --- a session's name, written by a model
#
# Port of gateway.lisp's naming.  A session wears its first prompt's line
# from the moment that prompt is admitted (the surfaces read it); a model
# then writes it a title -- what the person wants done, in three to seven
# words -- in one side call, run beside the turn so the name usually lands
# while the answer is still being written.  Whoever owns a session hooks
# name-session for it.


(defn- split-words [text]
  (def line (util/one-line text))
  (if (empty? line) @[] (string/split " " line)))

(def- title-slot (slot/declare "./title" ['title-instruction 'title-request 'written-title]))

(defn written-title
  "The title a naming call's TEXT holds, or nil (title.janet)."
  [text]
  ((slot/resolve title-slot 'written-title) text))

(defn set-session-title
  "Name SID TITLE, one line of at most 64 characters cut at a word; \"\" gives back the
  name its first prompt makes.  Every attached surface is told the name now
  in effect.  Returns it."
  [sid title &named turn]
  (def t (first (format/session-name title)))
  # Written from TURN's prompt, the name says so: a head move off that
  # turn takes it away (checkpoint/settle-auto-title).
  (store/append (organism/store) sid store/title-kind (if turn @{"title" t "turn_id" turn} @{"title" t}))
  (def named (or (get (store/session (organism/store) sid) "title") ""))
  (unless (empty? named)
    (organism/publish @{"type" "session_titled" "session_id" sid "title" named} nil))
  named)

(defn- titled?
  "Whether SID wears a name now: one given meanwhile, or one a head move
  took away and the next first prompt writes afresh."
  [sid]
  (truthy? (get (store/session (organism/store) sid) "title")))

(registry/defl name-session
  "Name SID the title a model writes for TEXT, its first prompt -- TEXT's
  own words when they are five or fewer, at no call -- unless the session
  was given a name meanwhile.  Returns the title it now wears, or nil.  A
  hook answering without calling next leaves it unnamed.  The prompt's turn,
  which the name goes with, rides in :nodecode/title-turn: hooks keep
  their [sid text] contract."
  [sid text]
  (def words (split-words text))
  (def title (if (<= (length words) 5)
               (unless (empty? words) (string/join words " "))
               (written-title (side/complete (slot/resolve title-slot 'title-instruction)
                                             ((slot/resolve title-slot 'title-request) (util/clip-utf8 text 1000))
                                             :session-id sid :purpose "title"))))
  (when (and title (not (titled? sid)))
    (set-session-title sid title :turn (dyn :nodecode/title-turn))))

(defn admitted-effort
  "EFFORT, a session's pick, while PROVIDER's MODEL admits it, else nil:
  a rung of its own ladder (provider/effort-ladder), or auto wherever the
  model reasons."
  [effort provider model]
  (def ladder (provider/effort-ladder provider model))
  (and effort ladder (or (side/auto-effort? effort) (index-of effort ladder)) effort))

(defn- round-usage [totals u]
  (each k ["input_tokens" "output_tokens" "cache_read" "cache_write"]
    (put totals k (+ (or (totals k) 0) (or (u k) 0)))))

(registry/defl run-turn
  "Run TURN (a table: :id :sid :content :command-id :target) to its end."
  [turn]
  (def sid (turn :sid))
  (def tid (turn :id))
  (def st (organism/store))
  (def s (session sid))
  (def t (session-target sid (turn :target)))
  # The head that admits this turn is its parent (the turn tree); a turn on
  # the root is a first turn.  The instruction files are no longer part of
  # its input: they ride the conversation's pinned prompt (turn-prompt).
  (def parent (checkpoint/head-turn-id st sid))
  (def first-turn (nil? parent))
  (def content (turn :content))
  (def input (util/text-of-blocks (turn :content) "\n"))
  # A turn a restart cut off and this boot picked up (resume-turn) was
  # admitted before it: its input, its start and its name stand in the log,
  # and its rounds go on from the ones it completed.
  (def resumed (turn :resumed))
  # A session's effort pick binds while the turn's target admits it: a pick
  # made on one target outlives a change of target, and a rung the new one
  # lacks reads as no pick, so the default binds instead of a request the
  # endpoint refuses (upstream's effective-effort).
  (when-let [pick (or (get (turn :target) "effort") (s "effort"))]
    (unless (admitted-effort pick (t "provider") (t "model"))
      (put t "effort" ((provider/target) "effort"))))
  # auto is the decider's to resolve, before the first round freezes what
  # it sends: the rung it picks binds the whole turn (side/route-turn-effort).
  (when (side/auto-effort? (t "effort"))
    (put t "effort" ((side/route-turn-effort input ((provider/target) "effort")) 0)))
  (unless resumed
    # A wake's input says so: it is no one's prompt (the shell draws it as a notice).
    (append sid "turn.input_committed" (committed turn input content "started" (when (= "wake" (turn :kind)) {"kind" "wake"}))
            tid (turn :command-id))
    (store/append st sid "turn.started"
                  (merge @{"input" input "kind" (or (turn :kind) "prompt") "parent-turn-id" parent
                           "provider" (t "provider") "model" (t "model") "effort" (t "effort")}
                         (if (turn :source) {"source" (turn :source)} {}))
                  # Its prompt is in the log: from here on it is a turn, with an end.
                  :turn-id tid :command-id (turn :command-id) :schema-version 2 :regardless true))
  (def live @{:started (util/now-ms) :rounds (if resumed (resumed :rounds) 0) :calls 0 :input 0 :output 0 :reasoning 0 :cached 0 :closing false
              :text-at (util/now-ms) :context-tokens nil :context-window nil
              :budget (budget-limits (try (turn-budget @{:session-id sid :turn-id tid :parent (s "parent")})
                                       ([e] (tasks/log "the budget of " sid "'s turn is unreadable: " e) nil)))})
  (put turn :live live)
  # The name is written beside the turn: a short prompt is its own, a
  # longer one waits on a side call the turn does not.
  # A fork's first own prompt hangs from the turn it was forked at, yet it
  # names the fork as a first turn names a session: nothing in the fork's
  # own log started a turn before it.
  (def first-own (or first-turn
                     # (a worker fork, kind fork, is the organism's own: no title call)
                     (and (string? (s "parent")) (not= "fork" (s "kind"))
                          (not (find |(and (= "turn.started" ($ "type")) (not= tid ($ "turn_id")))
                                     (store/session-events st sid))))))
  (when (and first-own (not resumed) (not (s "title")))
    (if (<= (length (split-words input)) 5)
      (with-dyns [:nodecode/title-turn tid] (name-session sid input))
      (tasks/spawn (string "title " sid)
                   (fn [] (try (with-dyns [:nodecode/title-turn tid] (name-session sid input))
                            ([e] (tasks/log "no title for " sid ": " e)))))))
  # The user_message checkpoint: the workspace as the prompt found it.
  (unless (checkpoint/turn-boundary-captured? st sid tid "user_message")
    (checkpoint/capture-boundary st sid tid :command-id (turn :command-id) :boundary-kind "user_message"
                                 :anchor-position (store/session-cursor st sid)))
  (when (t "unconfigured")
    (error (string "no model is configured: /setup or /model chooses one (or set \"provider\" and \"model\" in "
                   (config/get-in ["_path"] "config.jsonc") ")")))
  (def max-rounds (or (config/get-in ["turn" "max_rounds"]) 64))
  (def parallel (or (config/get-in ["turn" "parallel_tools"]) 4))
  (def totals @{})
  (var rounds (if resumed (resumed :rounds) 0))
  # Why the newest reply ended early (tui/format's reply-cut-text), or nil.
  (var cut nil)
  (var done false)
  (while (not done)
    (++ rounds)
    # The turn's prompt is read once, at its first round here: the pinned
    # system message and head, with every change since the model was last
    # told -- a resumed turn's `resumed' live section among them -- recorded
    # as the reminder the replay sends (context/turn-prompt).
    (unless (live :prompt)
      (put live :prompt (context/turn-prompt st s turn (tool-specs s)))
      (when resumed (put resumed :note nil)))
    # Steers and wakes join at the round boundary.
    (def steer (turn :steer))
    (while (not (empty? steer))
      (def m (first steer))
      (array/remove steer 0)
      (append sid "turn.input_committed"
              (committed (merge turn {:command-id (m :command-id)}) (util/text-of-blocks (m :content) "\n") (m :content) "steered" {"kind" (m :kind)})
              tid (m :command-id)))
    (unless (empty? (turn :attachments))
      (append sid "turn.input_committed"
              (committed turn "[attached by look]" (array/concat @[@{"type" "text" "text" "[attached by look]"}] (turn :attachments))
                         "attached" {"attachment" true}) tid)
      (array/clear (turn :attachments)))
    (try (turn-round @{:session-id sid :turn-id tid :turn turn :round rounds})
      ([e] (when (= e registry/cancel-signal) (error e))
        (tasks/log "round point of " sid ": " e)))
    # The tools ride the pin too: one bound since is offered at the next.
    (def [system head tools] (live :prompt))
    # Keep the context inside the window the target is known to have: warned
    # once, then whole turns leave, oldest first, then the live turn thins.
    (try (context/govern st sid tid t system head tools live)
      ([e] (when (= e registry/cancel-signal) (error e))
        (tasks/log "the window of " sid " was not governed: " e)))
    # A cancel asked for is this turn's end before the provider is asked,
    # even one a slow step before here caught (a hook's, a git call's).
    (when (turn :cancel-asked) (error registry/cancel-signal))
    # The attempt's first and last delta: its wait and its streaming time.
    (def clock @{})
    # The round so far: what a client attaching now is sent (streamed-so-far)
    # and a cancel keeps (keep-partial).
    (put turn :partial @[])
    # The provider's context rejections this round has recovered from: past
    # context/max-overflow-recoveries the rejection is no longer stopped
    # before the failover chain, and walks the chain and the retry ladder
    # like any other failure (upstream's overflow arm falls through).
    (var overflow-recoveries 0)
    (defn stream-round [msgs]
      # What the request has cost so far, billed should a cancel cut it
      # (keep-partial-usage): the counts the stream reported, the answer's
      # characters, and the request's own estimate for a stream that
      # reports nothing before its end.
      (def spent @{:provider (t "provider") :model (t "model") :chars 0
                   :prompt (fn [] (provider/estimate-tokens system msgs tools))})
      (put turn :partial-round spent)
      # The request before was answered and is asked again over a smaller context.
      (unless (empty? (turn :partial)) (stream-afresh turn))
      # a cache refresh due meanwhile waits: this round reads the prefix
      (cache-warming/with-round-in-flight sid
        (fn []
          (provider/complete t system msgs tools
                             (fn [d]
                               (if (= "usage" (d "kind"))
                                 (put spent :usage (d "usage"))
                                 (do
                                   (def now (util/monotonic))
                                   (unless (clock :first) (put clock :first now))
                                   (put clock :last now)
                                   (when (index-of (d "kind") ["text" "thinking" "tool_input"])
                                     (put spent :chars (+ (spent :chars) (length (or (d "text") "")))))
                                   (stream-delta turn d))))
                             :session sid :recovers (< overflow-recoveries context/max-overflow-recoveries)
                             :on-event (fn [e]
                                         (table/clear clock)
                                         (when (index-of (e :kind) [:retry :voided])
                                           (put spent :usage nil)
                                           (put spent :chars 0))
                                         (when (= :fallback (e :kind))
                                           (put spent :provider (e :provider))
                                           (put spent :model (e :model)))
                                         (case (e :kind)
                                           :retry (append sid "turn.provider_retry"
                                                          (tabseq [k :in [:attempt :scope :stream-attempt :request-retries-used
                                                                          :status :delay-seconds :detail :provider :model]
                                                                   :when (not (nil? (e k)))]
                                                            (string k) (e k)) tid)
                                           :voided (append sid "turn.attempt_voided"
                                                           (tabseq [k :in [:attempt :reasoning :text :detail :stream-duration-ms :disposition]]
                                                             (string k) (e k)) tid)
                                           :fallback (append sid "turn.provider_fallback" @{"provider" (e :provider) "model" (e :model) "reason" (e :reason)} tid))
                                         # Behind its fact, which seals what the attempt streamed.
                                         (stream-afresh turn
                                                        (provider/retry-said e)))))))
    # The edit context.txt holds is taken at the request boundary, and its
    # receipt reaches the model with the request.
    (when-let [receipt (try (context/sync-workspace st sid tid)
                         ([e] (tasks/log "context.txt of " sid ": " e) nil))]
      (append sid "turn.input_committed"
              (committed turn (string "[" receipt "]") @[@{"type" "text" "text" (string "[" receipt "]")}]
                         "attached" {"attachment" true "kind" "context"}) tid))
    (var msgs (context/messages st sid {:head head}))
    # A read the restart cut off runs again first, in a round of the
    # harness's own -- one eval call per cut-off read, the arguments the
    # model wrote -- so the resumed provider is asked with its value in hand
    # (replay.janet). Once per turn per boot, at its first boundary.
    (def prefill
      (when (and resumed (not (resumed :replayed)))
        (put resumed :replayed true)
        (def inputs (try (replay/turn-replay-inputs (store/session-events st sid) tid)
                      ([e] (tasks/log "the cut-off reads of " tid " were not looked for: " e) @[])))
        (unless (empty? inputs)
          @{"content" (seq [i :in inputs] @{"type" "tool_call" "id" (util/random-id "call-" 10) "name" "eval" "input" i})
            "stop_reason" "tool_use" "usage" @{}})))
    # The provider's own verdict that the request was over its window
    # (context/overflow-error?) bounds the window from above, and one
    # recovery step at a time re-aims the context until it fits, at most
    # context/max-overflow-recoveries of them: with an unknown window the
    # rejection is the only eviction there is.
    (defn stream-recovering []
      (var out nil)
      (while (nil? out)
        (def [ok v] (try [true (stream-round msgs)] ([e f] [false [e f]])))
        (if ok
          (set out v)
          (let [[e f] v]
            (unless (and (< overflow-recoveries context/max-overflow-recoveries)
                         (context/overflow-step st sid tid t e system msgs tools))
              (propagate e f))
            (++ overflow-recoveries)
            (set msgs (context/messages st sid {:head head})))))
      out)
    (var result (or prefill (stream-recovering)))
    # A context-edge length cut is a failed attempt, not history: the cut
    # message is sealed as voided, its spend bills as a voided usage fact,
    # one recovery eviction re-aims the window, and the round re-streams.
    # Once per round: a second cut means the cause is not the window.
    (when-let [step (and (not prefill) (context-edge-cut-recovery st sid tid t result))]
      (set msgs (context/messages st sid {:head head}))
      (set result (stream-recovering)))
    # The cache entry this request wrote or read lives minutes: keep it
    # alive until the next round comes.
    (unless prefill (cache-warming/arm-cache-warming
      :session-id sid :open? (fn [] (= turn (get (rt sid) :turn)))
      :selection (fn [] (let [x (session-target sid)] [(x "provider") (x "model")]))
      :request (result :request) :dialect (result :dialect)
      :usage (result "usage") :provider (result "provider") :model (result "model") :sent-at (result :sent-at)))
    (def calls (filter |(= "tool_call" ($ "type")) (result "content")))
    # The pictures the answer names, read once as it completes.
    (def images (facts/answer-images (util/text-of-blocks (result "content") "\n") (get (session sid) "cwd")))
    (put turn :partial nil)
    (put turn :retry nil)
    (def u (or (result "usage") {}))
    (set cut (when (format/reply-cut-kind (result "stop_reason")) (result "stop_reason")))
    (append-regardless sid "turn.assistant_message_completed"
            (merge @{"role" "assistant" "message" (assistant-wire (result "content")) "blocks" (result "content")
                     "stop_reason" (result "stop_reason") "provider" (result "provider") "model" (result "model")}
                   (if cut {"output_tokens" (u "output_tokens")} {})
                   (if images {"metadata" @{"images" images}} {})) tid)
    (def ms (fn [a b] (when (and a b) (math/round (* 1000 (- b a))))))
    (def body (get-in result [:request :body]))
    # A round of the harness's own asked no provider: no request, no spend.
    (unless prefill
      (append-regardless sid "turn.provider_request"
              (merge (if body (observe/request-fact-fields sid tid (live :rounds) body (turn :previous-body) (length msgs)) {})
                     (tabseq [[k v] :in [["provider" (result "provider")] ["model" (result "model")]
                                         ["ttft-ms" (ms (result :sent-at) (clock :first))]
                                         ["stream-duration-ms" (ms (clock :first) (clock :last))]]
                              :when (not (nil? v))]
                       k v)) tid)
      (put turn :previous-body body)
      (def cost (catalog/round-cost (try (catalog/price (result "model") (result "provider")) ([_] nil))
                                    :input-tokens (u "input_tokens") :output-tokens (u "output_tokens")
                                    :cached-input-tokens (u "cache_read") :cache-write-tokens (u "cache_write")))
      (append-regardless sid "turn.usage"
              @{"input-tokens" (or (u "input_tokens") 0) "output-tokens" (or (u "output_tokens") 0)
                "cached-input-tokens" (or (u "cache_read") 0) "cache-write-tokens" (or (u "cache_write") 0)
                "total-tokens" (+ (or (u "input_tokens") 0) (or (u "output_tokens") 0))
                "cost_known" (not (nil? cost)) "cost_usd" (or cost 0) "finish-reason" (cond (not (empty? calls)) "tool_calls" cut cut "stop")
                "model" (result "model") "provider" (result "provider") "reasoning-effort" (t "effort")
                "voided" false "estimated" false "usage" u} tid))
    # Billed whole: a cancel from here on adds nothing for this round.
    (put turn :partial-round nil)
    # A round the server processed proves the window at least as large as
    # its prompt and output: the learned floor (context/observe-window-floor).
    (unless prefill
      (def prompt-tokens (+ (or (u "input_tokens") 0) (or (u "cache_read") 0) (or (u "cache_write") 0)))
      (when (pos? prompt-tokens)
        (try (context/observe-window-floor st {"provider" (result "provider") "model" (result "model")}
                                           (+ prompt-tokens (or (u "output_tokens") 0)))
          ([e] (tasks/log "the window floor of " sid " was not kept: " e)))
        # and the server's count over our chars/4 of the same request is
        # the ratio the next request's estimate is scaled by
        (context/observe-estimate (result "provider") (result "model")
                                  (provider/estimate-tokens system msgs tools) prompt-tokens)))
    (round-usage totals u)
    (++ (live :rounds))
    (put live :input (+ (live :input) (or (u "input_tokens") 0)))
    (put live :output (+ (live :output) (or (u "output_tokens") 0)))
    (put live :reasoning (+ (live :reasoning) (or (u "reasoning_tokens") 0)))
    (note-round-context live u (result "provider") (result "model") (not (util/blank? (util/text-of-blocks (result "content") "\n"))))
    (if (empty? calls)
      (if (empty? (turn :steer)) (set done true))
      (do
        (each c calls
          (append sid "turn.tool_call_started"
                  @{"call-id" (c "id") "tool-name" (c "name") "arguments" (json/encode (or (c "input") @{})) "input" (c "input")} tid))
        # One workspace bracket around the round's calls: a walk before, one
        # after; the post-tree is each call's tool_result checkpoint.
        (def bracket (checkpoint/open-bracket st sid (string/join (map |($ "id") calls) " ")))
        # The budget meters the round's calls: one past it answers its refusal and runs nothing.
        (def closing (live :closing))
        (def refusals (map (fn [_] (when (live :budget) (meter-call live))) calls))
        (def results
          (tasks/gather-bounded parallel
            (map (fn [c refusal] (fn []
                                   (if refusal [refusal true 0]
                                     (let [t0 (util/now-ms)
                                           [text err calls image] (tool-call @{:name (c "name") :arguments (or (c "input") @{}) :call-id (c "id")
                                                                               :session-id sid :turn-id tid :turn turn :evals (turn :evals)})]
                                       [text err (- (util/now-ms) t0) calls image]))))
                 calls refusals)))
        (each r results
          (when (and (dictionary? r) (= (r :error) registry/cancel-signal)) (error registry/cancel-signal)))
        (def [post-tree diff pre-tree] (if bracket (checkpoint/close-bracket ;bracket) [nil nil nil]))
        (eachp [i c] calls
          (def r (results i))
          (def [text err ms stamps image] (if (and (dictionary? r) (r :error))
                                      [(string "ERROR: " (r :error)) true 0 nil]
                                      r))
          (def payload @{"call-id" (c "id") "tool-name" (c "name") "result" text
                         "duration-ms" ms "failed" (truthy? err)})
          # The spend line rides the fact's metadata, never the result: a
          # transcript and a channel card read the result, and only the
          # model's copy grows the line, in its [seq] line, so every refold
          # sends the bytes this round did. Under a budget it is the spend;
          # without one, past the fill threshold, how full the window is.
          (when-let [line (cond (live :budget) (spend-line live)
                                (context-line-due? live) (string "[" (context-text live) "]"))]
            (put payload "metadata" @{"spend" line}))
          # A changed tree rides the round's last result as its workspace_diff.
          (when (and diff (= i (dec (length calls))))
            (put payload "metadata" (merge (or (payload "metadata") @{}) @{"workspace_diff" diff})))
          # A call that went on in the background says so: its exit fact closes it.
          (when-let [bg (execs/backgrounded (c "id"))]
            (put payload "metadata" (merge (or (payload "metadata") @{}) @{"background_shell" (execs/running-document bg)})))
          # What the snippet's verbs did, stamped by them (exec/receipt).
          (when (and (indexed? stamps) (not (empty? stamps)))
            (put payload "metadata" (merge (or (payload "metadata") @{}) @{"calls" (array/slice stamps)})))
          # The picture LOOK showed, as its fact: what a channel card's gallery shows.
          (when (dictionary? image)
            (put payload "metadata" (merge (or (payload "metadata") @{}) @{"image" image})))
          (def ev (append sid "turn.tool_result" payload tid))
          (when (and bracket (not (util/blank? (c "id"))))
            (checkpoint/capture-boundary st sid tid :command-id (turn :command-id) :boundary-kind "tool_result"
                                         :tool-call-id (c "id") :pre-tree-sha pre-tree :tree-sha post-tree
                                         :store (bracket 0) :anchor-position (ev "seq"))))
        # A round that called tools again after an earlier round's refusal ends the turn.
        (when (and closing (some identity refusals))
          (put turn :cancel-reason "budget spent: the round after the refusal called tools again")
          (error registry/cancel-signal))
        (when (>= rounds max-rounds)
          (let [note (string "[the turn reached " max-rounds " rounds; answer now without calling a tool]")]
            (append sid "turn.input_committed"
                    (committed turn note [@{"type" "text" "text" note}] "limit" {"kind" "limit"}) tid))
          (when (> rounds (inc max-rounds)) (set done true))))))
  (append sid "turn.completed" (merge @{"turn-number" (length (context/turn-order (store/session-events st sid)))
                                        "message-count" (length (context/messages st sid))
                                        "rounds" rounds "usage" totals}
                                      (if cut {"stop-reason" cut} {})) tid)
  totals)

(var- pump nil)

# ------------------------------------------------------- the durable queue
# Upstream: session/lifecycle.lisp (ADMIT-ACTIVE-TURN-INPUT's queue
# snapshot, DEQUEUE-NEXT-TURN, SESSIONS-WITH-PENDING-PROMPTS) and
# gateway.lisp (START-GATEWAY-RECOVERY's drain).  The prompts waiting
# behind a session's running turn are written down as they move -- one
# session_input_queue_snapshot_updated fact (evidence, never a transcript
# row) each time the queue changes -- so a process that ends with prompts
# waiting leaves them in the log, and the boot after queues them again
# behind whatever turn it resumes (restore-queues).  The queue a running
# organism reads is still the one in its memory; the newest snapshot is
# what survives it.

(def queue-snapshot-kind "session_input_queue_snapshot_updated")

(defn- prompt-json
  "Queued turn Q, the Ith waiting, as a snapshot's pending prompt."
  [q i]
  @{"prompt_id" (q :id) "command_id" (q :command-id) "content" (q :content) "sequence" (inc i)
    "kind" (q :kind) "target" (q :target) "source" (q :source) "no_keep" (q :no-keep)})

(defn- queue-key
  "SID's waiting prompts (a resumed turn is no prompt) as [KEY PROMPTS]."
  [r]
  (def waiting (filter |(not ($ :resumed)) (r :queue)))
  (def prompts (seq [i :range [0 (length waiting)]] (prompt-json (waiting i) i)))
  [(json/encode prompts) prompts])

(defn- save-queue
  "Write SID's waiting prompts down when they moved since the last write:
  a queue snapshot fact under the running turn."
  [sid]
  (def r (rt sid))
  (def [key prompts] (queue-key r))
  (unless (= key (or (r :saved-queue) "[]"))
    (when-let [st (organism/state :store)]
      (def running (get (r :turn) :id))
      (try (do (store/append st sid queue-snapshot-kind
                             @{"session_id" sid
                               "snapshot" @{"count" (length prompts) "active_turn" running
                                            "active_turn_steerable" true "pending_prompts" prompts}}
                             :turn-id running)
             (put r :saved-queue key))
        ([e] (tasks/log "the queue of " sid " was not written down: " e))))))

(defn- retract-if-asked
  "A cancel that asked for retraction takes the turn off the chain when it
  produced nothing, no input waits behind it, and it is still the head: the
  head moves back to its parent (reason retract)."
  [sid turn]
  (def st (organism/store))
  (def tid (turn :id))
  (when (and (turn :retract)
             (empty? (get (rt sid) :queue))
             (= tid (checkpoint/head-turn-id st sid))
             (not (find |(and (= tid ($ "turn_id")) (= "turn.assistant_message_completed" ($ "type")))
                        (store/session-events st sid))))
    (def parent ((checkpoint/composed-parents st sid) tid))
    (checkpoint/move-head st sid parent :reason checkpoint/head-move-reason-retract :boundary-kind "user_message")
    (checkpoint/broadcast-head-moved sid parent tid "user_message" checkpoint/head-move-reason-retract)))

(defn- keep-partial
  "What a cancelled round had streamed, kept as its answer: an assistant
  message marked interrupted, so the transcript shows it after a reload and
  the next turn's model sees how far it got.  Its thoughts are facts of
  their own, for the transcript alone: unsigned, no provider takes them back."
  [sid turn]
  (def parts (or (turn :partial) []))
  (def text (string/trimr (string/join (seq [part :in parts :when (= "text" (part :type))] (part :text)))))
  (put turn :partial nil)
  (each part parts
    (when (and (= "reasoning" (part :type)) (not (util/blank? (part :text))))
      (append-regardless sid "turn.thinking_kept" @{"text" (string (part :text))} (turn :id))))
  (unless (empty? text)
    (def blocks @[@{"type" "text" "text" text}])
    (append-regardless sid "turn.assistant_message_completed"
            @{"role" "assistant" "message" (assistant-wire blocks) "blocks" blocks
              "stop_reason" "cancelled" "interrupted" true} (turn :id))))

(defn- keep-partial-usage
  "What a cancelled round had cost when the cancel came, billed as its
  turn.usage (estimated): the prompt counts the stream reported, else the
  request's estimate, and the answer streamed so far at four characters a
  token -- or the turn's footer and the session's spend leave out a round
  that was paid for. Nothing when the round had heard nothing back."
  [sid turn]
  (when-let [spent (turn :partial-round)]
    (put turn :partial-round nil)
    (def reported (spent :usage))
    (when (or reported (pos? (spent :chars)))
      (def p (spent :provider))
      (def m (spent :model))
      (def n |(or (get reported $) 0))
      (def streamed (math/ceil (/ (spent :chars) 4)))
      (def input (if reported (n "input_tokens")
                   (math/round (* (provider/estimate-ratio p m)
                                  (try ((spent :prompt)) ([e] (tasks/log "the prompt of " sid " was not estimated: " e) 0))))))
      (def output (max streamed (n "output_tokens")))
      # Priced only on the prompt counts the provider sent: an estimate
      # knows nothing of the cache, and would bill a cached prompt whole.
      (def cost (when reported
                  (catalog/round-cost (try (catalog/price m p) ([_] nil))
                                      :input-tokens input :output-tokens output
                                      :cached-input-tokens (n "cache_read") :cache-write-tokens (n "cache_write"))))
      (append-regardless sid "turn.usage"
              @{"input-tokens" input "output-tokens" output
                "cached-input-tokens" (n "cache_read") "cache-write-tokens" (n "cache_write")
                "total-tokens" (+ input output)
                "cost_known" (not (nil? cost)) "cost_usd" (or cost 0) "finish-reason" "cancelled"
                "model" m "provider" p "voided" false "estimated" true
                "usage" @{"input_tokens" input "output_tokens" output
                          "cache_read" (n "cache_read") "cache_write" (n "cache_write")}}
              (turn :id)))))

(defn- finish-turn [sid turn status err]
  (def r (rt sid))
  (put r :turn nil)
  # Which turn rested last and when: a background exit it already read
  # need not wake another (`quiet-exit?').
  (put r :rested [(turn :id) (os/clock :monotonic)])
  (put r :task nil)
  (put turn :previous-body nil)
  (case status
    # Under the command that asked for it: a shell gives back a prompt whose
    # turn failed before the log held it.
    :failed (append-regardless sid "turn.failed" @{"error" (string (if (dictionary? err) (or (err :provider-error) err) err))}
                               (turn :id) (turn :command-id))
    :cancelled (do (keep-partial sid turn)
                 (try (keep-partial-usage sid turn) ([e] (tasks/log "the spend of " (turn :id) " was not kept: " e)))
                 (append-regardless sid "turn.cancelled" @{"retracted" (truthy? (turn :retract)) "reason" (turn :cancel-reason)} (turn :id))
                 (try (retract-if-asked sid turn) ([e] (eprint "retract: " e))))
    nil)
  (pump sid))

(set pump
  (fn [sid]
    (def r (rt sid))
    (when (and (nil? (r :turn)) (not (r :navigating)) (not (r :resuming)) (not (empty? (r :queue))))
      (def turn (first (r :queue)))
      (array/remove (r :queue) 0)
      (put r :turn turn)
      (save-queue sid)
      (put r :task
           (tasks/spawn (string "turn " (turn :id))
                        (fn []
                          (registry/watch-fiber (fiber/current))
                          (defer (registry/unwatch-fiber (fiber/current))
                            (run-turn turn)))
                        :on-exit (fn [task]
                                   (case (task :status)
                                     :done (finish-turn sid turn :done nil)
                                     :cancelled (do (each id (turn :evals) (exec/interrupt id :by :turn :reason (turn :cancel-reason)))
                                                  (finish-turn sid turn :cancelled nil))
                                     :failed (finish-turn sid turn :failed (task :error)))))))))

(defn- make-turn [sid content &named command-id kind target no-keep source]
  @{:id (util/random-id "t-" 8) :sid sid :content content :command-id command-id
    :kind kind :target target :steer @[] :evals @[] :attachments @[] :no-keep no-keep
    :source source :queued-at (util/now-ms)})

(defn submit
  "Start a turn on SID, or queue it behind the running one.  SOURCE,
  {\"kind\" ... \"id\" ...}, says what started it (a cell's provenance) and
  rides turn.started.  A COMMAND-ID already admitted on SID admits nothing
  again.  SIGILS, the shell's lane name -> sigil table, rides the turn
  (:sigils) for a cell's hook.  Returns {:status \"accepted\"|\"queued\"|\"duplicate\" :turn_id :queue_depth}."
  [sid content &named command-id kind target no-keep source sigils]
  (def r (rt sid))
  (when-let [dup (and command-id
                      (or (find |(= command-id ($ :command-id)) (r :queue))
                          (and (r :turn) (= command-id ((r :turn) :command-id)) (r :turn))
                          (find |(and (= command-id ($ "command_id")) (= "turn.started" ($ "type")))
                                (store/session-events (organism/store) sid))))]
    (break {:status "duplicate" :turn_id (or (get dup :id) (get dup "turn_id")) :queue_depth (length (r :queue))}))
  (def turn (make-turn sid content :command-id command-id :kind kind :target target :no-keep no-keep :source source))
  (when sigils (put turn :sigils sigils))
  (def busy (truthy? (or (r :turn) (r :navigating) (r :resuming))))
  (array/push (r :queue) turn)
  (pump sid)
  (save-queue sid)
  {:status (if busy "queued" "accepted") :turn_id (turn :id) :queue_depth (length (r :queue)) :turn turn})

(defn wake
  "Tell SID's model TEXT: at the running turn's next round, or in a new turn."
  [sid text]
  (def r (rt sid))
  (if-let [turn (r :turn)]
    (array/push (turn :steer) {:content (content-of text) :kind "wake"})
    (submit sid (content-of text) :kind "wake")))

(set wake-hook wake)

(defn steer
  "Add CONTENT to SID's running turn, EXPECTED by its id: taken at its next
  round.  SOURCE is a cell's provenance, as submit's is."
  [sid expected content &named command-id source]
  (def r (rt sid))
  (def turn (r :turn))
  (cond
    (nil? turn) {:status "rejected" :code "no_turn" :message "no turn is running"}
    (not= expected (turn :id)) {:status "rejected" :code "turn_mismatch"
                                :message (string "the running turn is " (turn :id))}
    (do (array/push (turn :steer) {:content content :command-id command-id :kind "steer" :source source})
      {:status "accepted" :turn_id (turn :id)})))

(defn cancel [sid turn-id &named retract]
  (def r (rt sid))
  (def turn (r :turn))
  (cond
    (and turn (or (nil? turn-id) (= turn-id (turn :id))))
    (do (put turn :retract retract)
      (put turn :cancel-asked true)
      (tasks/cancel (r :task) registry/cancel-signal)
      {:status "accepted" :turn_id (turn :id)})
    (if-let [i (find-index |(= turn-id ($ :id)) (r :queue))]
      (let [queued ((r :queue) i)]
        (array/remove (r :queue) i)
        # A turn a restart cut off was admitted: its cancel is its end.
        (when (queued :resumed)
          (append-regardless sid "turn.cancelled" @{"retracted" false "reason" "cancelled before it resumed"} turn-id))
        (save-queue sid)
        {:status "accepted" :turn_id turn-id})
      {:status "rejected" :code "no_turn" :message (string "no turn " turn-id " is running or queued")})))

(defn withdraw [sid prompt-id]
  (def r (rt sid))
  # The TUI knows a queued prompt by the command that queued it.
  (if-let [i (find-index |(or (= prompt-id ($ :id)) (= prompt-id ($ :command-id))) (r :queue))]
    (do (array/remove (r :queue) i) (save-queue sid) {:status "accepted"})
    {:status "rejected" :code "no_prompt" :message (string "no queued prompt " prompt-id)}))

(defn running-turn [sid] (get (rt sid) :turn))

(defn pending-prompts
  "What people typed that waits on SID: the lines its running turn has not
  taken yet (steer true), then the prompts queued behind it, oldest first,
  each under the id withdraw knows it by.  A wake and what a cell sent (a
  :source, a kind of its own) are no one's words to give back.  A prompt
  taken off the queue whose turn has not written it down yet (the decider
  picks its effort first) still waits, or a client attaching then would
  read it as never sent."
  [sid]
  (def r (rt sid))
  (def turn (r :turn))
  (defn typed [entries kind]
    (seq [e :in entries :when (and (e :command-id) (= kind (e :kind)) (nil? (e :source)) (not (e :resumed)))]
      @{"prompt_id" (e :command-id) "text" (util/text-of-blocks (e :content) "\n") "steer" (= kind "steer")}))
  [;(typed (or (get turn :steer) []) "steer") ;(typed (if (and turn (nil? (turn :live))) [turn] []) nil) ;(typed (r :queue) nil)])

# ------------------------------------------------- turns a restart cut off
# Upstream: session/lifecycle.lisp (RECOVER-INTERRUPTED-TURNS,
# RECOVERABLE-INTERRUPTED-TURNS, CLAIM-TURN-RESUMPTION,
# TURN-ASSISTANT-ROUND-COUNT) and gateway.lisp (START-GATEWAY-RECOVERY).
# A process that ends while a turn runs -- a restart, an update, a crash, a
# kill -- leaves that turn started and never ended.  The boot that opens
# the store again closes each such turn's unanswered tool calls (a round of
# calls with no results is refused by every provider) and marks it
# suspended; once the cells are up, each is claimed for this boot and runs
# on from the rounds it completed, under its own id, so a client that
# reattaches sees the same turn go on.  Meanwhile its session holds a
# prompt behind it.  A turn whose resume keeps dying is failed after three
# boots rather than wedging its session.

(def restart-tool-result replay/restart-tool-result)

(def max-turn-resume-attempts
  "Boots that may claim one suspended turn before it is failed as unrecoverable."
  3)

(defn- open-turn-starts
  "The turn.started facts of ST no terminal fact answers, in log order, of
  sessions still in the store."
  [st]
  (def ended @{})
  (each e (store/events-of-type st store/terminal-kinds) (put ended (e "turn_id") true))
  (seq [e :in (store/events-of-type st "turn.started")
        :when (and (e "turn_id") (not (ended (e "turn_id"))) (store/session st (e "session_id")))]
    e))

(defn- turn-facts [st sid tid]
  (filter |(= tid ($ "turn_id")) (store/session-events st sid)))

(defn recover-interrupted-turns
  "Mark ST's orphaned turns resumable: every open tool call of each closes
  with restart-tool-result, then one turn.suspended fact (once). Run as the
  store opens, before anything starts a turn. => how many it marked."
  [st]
  (var n 0)
  (each start (open-turn-starts st)
    (def sid (start "session_id"))
    (def tid (start "turn_id"))
    (def facts (turn-facts st sid tid))
    (def answered @{})
    (each e facts (when (= "turn.tool_result" (e "type")) (put answered (get-in e ["payload" "call-id"]) true)))
    (each e facts
      (def call-id (get-in e ["payload" "call-id"]))
      (when (and (= "turn.tool_call_started" (e "type")) (string? call-id) (not (answered call-id)))
        (put answered call-id true)
        (store/append st sid "turn.tool_result"
                      @{"call-id" call-id "tool-name" (or (get-in e ["payload" "tool-name"]) "unknown")
                        "result" restart-tool-result "failed" true}
                      :turn-id tid)))
    (unless (find |(= "turn.suspended" ($ "type")) facts)
      (store/append st sid "turn.suspended" @{"reason" "process restart" "resumable" true} :turn-id tid)
      (++ n)))
  n)

(defn recoverable-interrupted-turns
  "ST's turns the recovery pass marked for resume: @[{:session-id :turn-id
  :started}], STARTED their turn.started fact."
  [st]
  (seq [start :in (open-turn-starts st)
        :when (find |(= "turn.suspended" ($ "type")) (turn-facts st (start "session_id") (start "turn_id")))]
    @{:session-id (start "session_id") :turn-id (start "turn_id") :started start}))

(defn hold-resumable
  "Hold the sessions of RESUMABLE (recoverable-interrupted-turns) until
  their turns are dispatched (start-recovery): a prompt that lands first
  queues behind, as upstream's durably active session does."
  [resumable]
  (each entry resumable (put (rt (entry :session-id)) :resuming true))
  resumable)

(var- recovery-boot-id nil)

(defn claim-turn-resumption
  "Claim the suspended turn TID of SID for this boot, at most once: a
  turn.resume_claimed fact, true. Nil when it ended or this boot claimed it;
  past max-turn-resume-attempts claims it is failed instead (:exhausted)."
  [st sid tid]
  (default recovery-boot-id (util/random-id "boot-" 12))
  (def facts (turn-facts st sid tid))
  (def claims (reverse (filter |(= "turn.resume_claimed" ($ "type")) facts)))
  (cond
    (find |(index-of ($ "type") store/terminal-kinds) facts) nil
    (and (not (empty? claims)) (= recovery-boot-id (get-in claims [0 "payload" "boot_id"]))) nil
    (>= (length claims) max-turn-resume-attempts)
    (let [detail (string "turn was not resumed after " (length claims) " boots")]
      (store/append st sid "turn.failed" @{"condition-type" "turn-resume-exhausted" "detail" detail "error" detail}
                    :turn-id tid)
      :exhausted)
    (do (store/append st sid "turn.resume_claimed"
                      @{"boot_id" recovery-boot-id "attempt" (inc (length claims)) "claim_token" recovery-boot-id}
                      :turn-id tid)
      true)))

(defn turn-assistant-round-count
  "Count of TID's durable assistant closures: a resumed turn's starting round."
  [st sid tid]
  (count |(= "turn.assistant_message_completed" ($ "type")) (turn-facts st sid tid)))

(defn- resume-turn
  "ENTRY's turn as the loop takes it again: its id, input, target and
  source from its admission, its rounds from those it completed, NOTE what
  its first round is told. => the turn table."
  [st entry note]
  (def sid (entry :session-id))
  (def tid (entry :turn-id))
  (def start (entry :started))
  (def p (or (start "payload") {}))
  (def facts (turn-facts st sid tid))
  (def admitted (find |(and (= "turn.input_committed" ($ "type")) (= "started" (get-in $ ["payload" "disposition"]))) facts))
  (def content (or (get-in admitted ["payload" "content"]) (content-of (or (p "input") ""))))
  (def target (tabseq [k :in ["provider" "model" "effort"] :when (p k)] k (p k)))
  (def turn (make-turn sid content :command-id (start "command_id") :kind (p "kind")
                       :target (unless (empty? target) target) :source (p "source")))
  (put turn :id tid)
  (put turn :resumed @{:rounds (turn-assistant-round-count st sid tid) :note note})
  turn)

(defn restore-queues
  "The boot's half of the durable queue: every session of ST whose newest
  queue snapshot still holds prompts has them queued again, oldest first,
  and is held until start-recovery lets it go. => those sessions."
  [st]
  (def newest @{})
  (each e (store/events-of-type st queue-snapshot-kind) (put newest (e "session_id") e))
  (def started @{})
  (each e (store/events-of-type st "turn.started") (put started (e "turn_id") true))
  (seq [[sid e] :pairs newest
        :let [prompts (filter |(and (dictionary? $) (string? ($ "prompt_id")) (not (started ($ "prompt_id"))))
                              (or (get-in e ["payload" "snapshot" "pending_prompts"]) []))]
        :when (and (store/session st sid) (not (empty? prompts)))]
    (def r (rt sid))
    (each p prompts
      (def q (make-turn sid (or (p "content") @[]) :command-id (p "command_id") :kind (p "kind")
                        :target (p "target") :source (p "source") :no-keep (p "no_keep")))
      (put q :id (p "prompt_id"))
      (array/push (r :queue) q))
    (put r :saved-queue ((queue-key r) 0))
    (put r :resuming true)
    sid))

(defn start-recovery
  "Dispatch RESUMABLE (recoverable-interrupted-turns), once the cells are
  up: each claimed for this boot runs on ahead of anything its session
  queued, NOTES (turn id -> text) telling it at its first round; then every
  held session is let go. => the turn ids resumed."
  [resumable &opt notes]
  (def st (organism/store))
  (def out @[])
  (each entry resumable
    (def sid (entry :session-id))
    (def tid (entry :turn-id))
    (try
      (when (= true (claim-turn-resumption st sid tid))
        (array/insert ((rt sid) :queue) 0 (resume-turn st entry (get (or notes {}) tid)))
        (array/push out tid))
      ([e] (tasks/log "the turn " tid " of " sid " was not resumed: " e)
        (append-regardless sid "turn.failed" @{"error" (string e)} tid))))
  # Every held session goes on: the resumed turn first, then the prompts
  # its queue kept (restore-queues).
  (eachp [sid r] runtime
    (when (r :resuming)
      (put r :resuming nil)
      (pump sid)))
  out)

(defn queued-turns
  "SID's turns waiting behind the running one: @[{:id :command-id :content}]."
  [sid]
  (get (rt sid) :queue))

(defn record-exchange
  "Record INPUT and ANSWER in SID as one settled exchange -- a turn that ran
  no model: its input, its answer, its end -- only while SID runs no turn
  (upstream's record-exchange-turn: a cell's note, which a room posts).
  SOURCE rides turn.started as a submit's does.  => the turn id, or nil."
  [sid input answer &named command-id source]
  (unless (or (running-turn sid) (get (rt sid) :navigating) (get (rt sid) :resuming))
    (def st (organism/store))
    (def tid (util/random-id "t-" 8))
    (def parent (checkpoint/head-turn-id st sid))
    (def content @[@{"type" "text" "text" input}])
    (store/append st sid "turn.input_committed"
                  @{"role" "user" "message" input "prompt-id" (or command-id tid) "sequence" (++ prompt-sequence)
                    "disposition" "started" "content" content}
                  :turn-id tid :command-id command-id)
    (store/append st sid "turn.started"
                  (merge @{"input" input "kind" "exchange" "parent-turn-id" parent}
                         (if source {"source" source} {}))
                  :turn-id tid :command-id command-id :schema-version 2 :regardless true)
    (store/append st sid "turn.assistant_message_completed"
                  @{"role" "assistant" "message" @{"role" "assistant" "content" answer}
                    "blocks" @[@{"type" "text" "text" answer}] "stop_reason" "end_turn"}
                  :turn-id tid :regardless true)
    (store/append st sid "turn.completed" @{"turn-number" (length (context/turn-order (store/session-events st sid)))
                                            "message-count" (length (context/messages st sid))
                                            "rounds" 0 "usage" @{} "exchange" true}
                  :turn-id tid :regardless true)
    tid))

(defn navigate
  "navigate_checkpoint on SID: REQ carries target_turn_id, boundary,
  checkpoint_id, restore_files and direction (undo/redo). Refused while a
  turn runs; holds the session's latch -- prompts queue -- while the head
  moves and the workspace is restored, then starts what queued.
  Returns {:status :code :message :response}."
  [sid req]
  (def st (organism/store))
  (def r (rt sid))
  (def plan (checkpoint/plan-navigation st sid req))
  (cond
    (plan :reject) {:status "rejected" :code ((plan :reject) 0) :message ((plan :reject) 1)}
    (or (r :turn) (r :resuming)) {:status "rejected" :code "turn_active" :message "a turn is in flight; cancel or await it first"}
    (r :navigating) {:status "rejected" :code "turn_active" :message "session worker latch is busy"}
    (do
      (put r :navigating true)
      (def [ok v] (try [true (checkpoint/execute-navigation st sid plan)] ([e] [false e])))
      (put r :navigating nil)
      (pump sid)
      (if ok
        {:status "accepted" :code "ok" :message "session head moved" :response (v :response)}
        {:status "rejected" :code "invalid_request" :message (string v)}))))

(defn await-turn
  "Wait for TURN-ID on SID to end. Returns its final event."
  [sid turn-id &opt seconds]
  (def st (organism/store))
  (def ended? |(and (= turn-id ($ "turn_id")) (index-of ($ "type") store/terminal-kinds)))
  # Only a wake-up crosses the channel; the event is read back from the store.
  (def wake (ev/chan 1))
  (def unlisten (store/listen st (fn [e] (when (and (ended? e) (zero? (ev/count wake))) (ev/give wake true)))))
  (defer (unlisten)
    (or (find ended? (store/session-events st sid))
        (do (ev/with-deadline (or seconds 86400) (ev/take wake))
          (find ended? (store/session-events st sid))))))

(defn final-text
  "The last assistant text of TURN-ID."
  [sid turn-id]
  (var out "")
  (each e (store/session-events (organism/store) sid)
    (when (and (= turn-id (e "turn_id")) (= "turn.assistant_message_completed" (e "type")))
      (def t (util/text-of-blocks (get-in e ["payload" "blocks"])))
      (unless (util/blank? t) (set out t))))
  out)

(defn state-of
  "SID as get_state answers it."
  [sid]
  (def s (session sid))
  (def r (rt sid))
  (def t (session-target sid))
  (def out @{"queue_depth" (length (r :queue))
             "session" @{"session_id" sid "cwd" (s "cwd") "parent" (or (s "parent") false)
                         "created_at" (s :created-at)}
             "title" (s "title")
             "admission_state" (if (or (r :turn) (r :resuming)) "active" "ready")
             "cursor" (store/session-cursor (organism/store) sid)
             "target" @{"provider" (t "provider") "model" (t "model") "effort" (t "effort")
                        "efforts" provider/efforts "unconfigured" (t "unconfigured")}
             "pending_prompts" (seq [q :in (r :queue)] @{"prompt_id" (q :id) "text" (util/text-of-blocks (q :content) "\n")})})
  (when (r :turn) (put out "turn_id" ((r :turn) :id)))
  out)

# The fork verb lives in fork.janet, which composes these sessions.

(evolve/expose 'recall-entry (fn [n] (context/recall-entry (organism/store) n)) "Read the fact at log position N whole.")
(evolve/expose 'recall-log (fn [& options]
                             (def o (table ;options))
                             (def sid (or (o :session-id) (get (dyn :nc/ctx) :session-id)))
                             (put o :session-id nil)
                             (context/recall-log (organism/store) sid ;(kvs o)))
               "Scan this session's log: clipped rows, oldest first (:match :kinds :before :after :limit :clip :session-id).")
(evolve/expose 'evict (fn [& turn-ids]
                        (def sid ((dyn :nc/ctx) :session-id))
                        (context/record-eviction (organism/store) sid turn-ids "operator_requested")
                        (string "evicted " (length turn-ids) " turns")) "Take whole turns out of the context.")
(evolve/expose 'define-tool* register-tool "Offer the model a tool.")
(evolve/expose 'turn-context-prompt turn-context-prompt "Put text into the round about to be asked of a turn (the round point's op).")
(defn move-sessions
  "Move every session whose folder is FROM, or a folder inside it, to the
  same place under TO, one session.moved fact each => @[[SESSION-ID OLD NEW]
  ...] in the order the sessions were created. SESSIONS, ids, moves only
  those. TO, and every folder under it a session lands in, must be there,
  or nothing is written; FROM need not be (the usual call follows a
  rename). A child created after the move inherits the folder its parent
  has now (upstream's move-sessions)."
  [from to &named sessions]
  (def st (organism/store))
  (defn trim [p] (let [t (string/trimr p "/")] (if (empty? t) "/" t)))
  (def from (trim (util/resolve-path from)))
  (def to (trim (util/resolve-path to)))
  (unless (util/dir? to) (error (string "no folder " to)))
  (defn place [cwd]
    (def folder (trim cwd))
    (when (util/path-within? folder from)
      (def p (string to (string/slice folder (length from))))
      (def p (if (empty? p) "/" p))
      (unless (util/dir? p) (error (string "no folder " p ": nothing was moved")))
      p))
  (if (= from to) @[]
    (let [moves (seq [s :in (sort-by |(or (first ($ :seqs)) 0) (store/sessions st))
                      :let [id (s :id) cwd (s "cwd")]
                      :when (and (string? cwd) (or (nil? sessions) (index-of id sessions)))
                      :let [p (place cwd)] :when p]
                  [id cwd p])]
      (each [id cwd p] moves
        (store/append st id "session.moved" @{"cwd" p "from" cwd}))
      moves)))

(evolve/expose 'move-sessions move-sessions (get (dyn 'move-sessions) :doc))
(evolve/expose 'submit (fn [sid text] (get (submit sid (content-of text)) :turn_id)) "Start a turn on a session.")
(evolve/expose 'new-session (fn [&named cwd] (new-session :cwd cwd)) "Make a session.")
(evolve/expose 'session-id (fn [] (get (dyn :nc/ctx) :session-id)) "The calling session's id.")
