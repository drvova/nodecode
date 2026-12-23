# ingest.janet -- transcript rows, the two-lane store, and the reducers that
# fold streamed deltas and durable facts into them.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/transcript/reduce.lisp and ingest.lisp.  A row is a table
# (upstream's TRANSCRIPT-ROW struct, slot for slot); the fold state is a table
# holding :history-rows and :tail-rows (a bounded mutable tail window of 16
# whose oldest row is promoted on overflow) and the turn's live slots.  Every
# streamed item and its later durable fact reduce onto one row: deltas open
# unhydrated live-only rows, the fact hydrates them, and a terminal fact
# settles the tail, dropping stream rows no fact confirmed.
#
# `apply-event` dispatches on the stored event's type through `event-folds`,
# a table a mutation or the second agent may extend; an unknown type is the
# identity.  Events arrive as the gateway sends them: {"type" "payload"
# "metadata" {"turn_id" "log_position" "occurred_at" "command_id"}}.
#
# The Janet organism names a context eviction `context.evicted` with the
# turns it dropped (upstream's session.context.evicted carries the log
# boundary); the reducer dims the rows of those turns and rests the seam
# divider after the last of them.

(import ../../util)
(import ../format)
(import ../../json)

(defn find-last
  "The last of XS PRED answers."
  [pred xs]
  (var r nil)
  (loop [i :down-to [(dec (length xs)) 0] :until r] (when (pred (xs i)) (set r (xs i))))
  r)

(defn find-last-index
  "The index of the last of XS PRED answers."
  [pred xs]
  (var r nil)
  (loop [i :down-to [(dec (length xs)) 0] :until r] (when (pred (xs i)) (set r i)))
  r)

(def max-tail-rows "The tail window's bound (Zig max_tail_rows)." 16)

(defn make-row
  "A fresh transcript row of FIELDS (a struct or table)."
  [&opt fields]
  (merge @{:kind :text :role "assistant" :retention :persisted-history :turn-id nil
           :prompt-id nil :steer-p nil :recorded nil :log-position nil :evicted-p nil
           :stream-index nil :tool-call-id nil :tool-name nil :tool-args nil :tool-status nil
           :tool-exit-code nil :metadata nil :hydrated nil :voided nil :error-p nil
           :outcome nil :started-at nil :thought-ms nil :reasoning-tokens nil
           :text-rev 0 :text ""}
         (or fields {})))

(defn make-state "An empty fold state." [] @{:history-rows @[] :tail-rows @[]})

(defn transcript-rows
  "All rows in display order: promoted history first, then the live tail."
  [state]
  (if (dictionary? state) (array/concat @[] (state :history-rows) (state :tail-rows)) @[]))

(defn find-transcript-row
  "The first row in display order PREDICATE answers, or nil."
  [predicate state]
  (when (dictionary? state)
    (or (find predicate (state :history-rows)) (find predicate (state :tail-rows)))))

(defn remove-transcript-rows
  "Drop every row PREDICATE answers from both lanes."
  [state predicate]
  (when (dictionary? state)
    (each k [:tail-rows :history-rows]
      (put state k (filter |(not (predicate $)) (state k)))))
  state)

(defn append-history-rows "Put ROWS on the end of the history lane." [state rows]
  (array/concat (state :history-rows) rows)
  state)

(defn append-tail-row
  "Append ROW to the tail window, promoting the oldest row on overflow."
  [state row]
  (def tail (state :tail-rows))
  (array/push tail row)
  (while (> (length tail) max-tail-rows)
    (array/push (state :history-rows) (tail 0))
    (array/remove tail 0))
  row)

(defn tail-row "A fresh row of FIELDS appended to the tail." [state fields]
  (append-tail-row state (make-row fields)))

(defn last-tail-row
  "The newest tail row of the conversation: not a queued prompt's
  :pending-input row, nor a notice of no turn's (the organism's note, an
  answer shown under the reply), which parts nothing that is being written."
  [state]
  (find-last |(not (or (= :pending-input ($ :kind)) (and (= "system" ($ :role)) (nil? ($ :turn-id)))))
             (state :tail-rows)))

(defn assistant-text? "Whether ROW is an answer." [row]
  (and (dictionary? row) (= :text (row :kind)) (= "assistant" (row :role))))

(defn row-turn-matches?
  "Whether ROW belongs to TURN-ID; a missing id on either side matches."
  [row turn-id]
  (or (nil? turn-id) (nil? (row :turn-id)) (= turn-id (row :turn-id))))

(defn settle-tail-rows
  "Promote hydrated tail rows into history and drop stream rows no durable
  fact confirmed."
  [state]
  (when (dictionary? state)
    (append-history-rows state (filter |($ :hydrated) (state :tail-rows)))
    (put state :tail-rows @[]))
  state)

(defn open-tail-row
  "The unhydrated tail row of KIND a delta or fact for TURN-ID coalesces onto
  -- newest first, or OLDEST first.  VOIDED :any also matches voided rows."
  [state kind turn-id &named role name index prompt-id oldest voided]
  (defn matches? [row]
    (and (= kind (row :kind)) (not (row :hydrated))
         (or (= voided :any) (not (row :voided)))
         (or (nil? role) (= role (row :role)))
         (or (nil? name) (= name (row :tool-name)))
         (or (nil? index) (= index (row :stream-index)))
         (or (nil? prompt-id) (= prompt-id (row :prompt-id)))
         (row-turn-matches? row turn-id)))
  (if oldest (find matches? (state :tail-rows)) (find-last matches? (state :tail-rows))))

# ------------------------------------------------------------------ streaming

(defn end-thinking
  "Stop a :reasoning row's live thinking clock, once."
  [row]
  (when (and row (= :reasoning (row :kind)) (row :started-at) (nil? (row :thought-ms)))
    (put row :thought-ms (format/since-ms (row :started-at)))))

(defn hydrate-row
  "Seat durable TEXT on ROW (the stream row it confirms), or append a
  hydrated assistant KIND row carrying it."
  [state row kind text turn-id &opt voided]
  (if row
    (do (end-thinking row)
      (put row :text text) (put row :text-rev (inc (row :text-rev)))
      (put row :retention :persisted-history) (put row :hydrated true)
      (put row :turn-id (or (row :turn-id) turn-id))
      (when voided (put row :voided true))
      row)
    (tail-row state {:kind kind :role "assistant" :turn-id turn-id :hydrated true :voided voided :text text})))

(defn ingest-stream-body
  "Coalesce a streamed assistant delta of KIND into the adjacent tail row of
  that kind, or open one.  Adjacency is strict.  ELAPSED-MS, how long a
  thought had taken when this client attached to it."
  [state kind text &named turn-id elapsed-ms]
  (def tail (last-tail-row state))
  (put state :retry-status nil)
  (if (and tail (= tail (open-tail-row state kind turn-id :role "assistant")))
    (let [buf (tail :text)]
      (if (buffer? buf) (buffer/push buf text) (put tail :text (buffer buf text)))
      (put tail :text-rev (inc (tail :text-rev))))
    (do (end-thinking tail)
      (tail-row state {:kind kind :role "assistant" :retention :live-only :turn-id turn-id
                       :text (buffer text) :started-at (and (= kind :reasoning) (- (os/clock :monotonic) (/ (or elapsed-ms 0) 1000)))})))
  state)

(defn retry-status
  "The retry a stream reset announced, as the live bar keeps it."
  [retry &opt now]
  (when (dictionary? retry)
    (def now (or now (os/clock :monotonic)))
    @{:attempt (retry "attempt") :limit (retry "limit")
      :due (when-let [d (retry "delay_seconds")] (+ now d))
      :continuation (retry "continuation") :status (retry "status")
      :provider (format/text? (retry "provider")) :reason (when-let [said (format/text? (retry "reason"))] (format/provider-said said))}))

(defn retry-status-text
  "[head source reason] of a retry: `retry 2 of 4 in 6s' (`continue ...'
  when it carries the cut output back), `deepseek 503', the provider's words."
  [retry &opt now]
  (def {:attempt attempt :limit limit :due due :continuation continuation
        :status status :provider provider :reason reason} retry)
  (def source (string (or provider "") (if (and provider status) " " "") (or status "")))
  [(string (if continuation "continue" "retry")
           (if attempt (string " " attempt (if limit (string " of " limit) "")) "")
           (if (and now due) (if (> due now) (string " in " (math/ceil (- due now)) "s") " sent") ""))
   (when (pos? (length source)) source)
   (when (and reason (pos? (length (string/trim reason)))) (string/trim reason))])

(defn retry-said "Who said what of RETRY, on one line, or nil." [retry]
  (def [_ source reason] (retry-status-text retry))
  (def reason (and reason (string/replace-all "\n" " " reason)))
  (if (and source reason) (string source ": " reason) (or reason source)))

(defn ingest-stream-reset
  "Void the unhydrated stream rows for TURN-ID: keep their text and thinking
  (voided, so the next attempt opens fresh rows), drop in-flight tool rows."
  [state &named turn-id retry]
  (put state :tail-rows
       (seq [row :in (state :tail-rows)
             :when (or (row :hydrated) (not (row-turn-matches? row turn-id))
                       (index-of (row :kind) [:text :reasoning]))]
         (do (unless (or (row :hydrated) (not (row-turn-matches? row turn-id)))
               (put row :voided (or (row :voided) true)))
           row)))
  (put state :retry-status retry)
  state)

(defn ingest-provider-retry-fact
  "Tally one turn.provider_retry fact, said at AT-MS, for the line its turn
  leaves.  Its own wait stands apart (:delay) from those that passed whole.
  :sealed is the attempt it follows, where that one left words."
  [state &named turn-id delay-seconds status provider detail scope at-ms]
  (def sealed (state :sealed-attempt))
  (put state :sealed-attempt nil)
  (unless (= scope "provider_relearn")
    (def tally (state :turn-retries))
    (def same (and tally (= turn-id (tally :turn-id))))
    (put state :turn-retries
         @{:turn-id turn-id :count (inc (if same (tally :count) 0))
           :waited (if same (+ (tally :waited) (tally :delay)) 0)
           :delay (or delay-seconds 0) :at-ms at-ms :sealed sealed
           :status status :provider (format/text? provider)
           :reason (and detail (format/provider-said detail))}))
  state)

(defn- last-wait
  "[SECONDS CUT-SHORT] of TALLY's last wait that passed before its turn
  ended at ENDED-AT-MS, CUT-SHORT when it ended in it: what it waited to
  send was never sent."
  [tally ended-at-ms]
  (def passed (if (and ended-at-ms (tally :at-ms)) (max 0 (/ (- ended-at-ms (tally :at-ms)) 1000)) math/inf))
  [(min passed (tally :delay)) (< passed (tally :delay))])

(defn retry-tally-text
  "The line a retried turn leaves.  A turn that ended, at ENDED-AT-MS, in its
  last wait says only what passed of it, and counts no retry for it."
  [tally &opt ended-at-ms]
  (def [passed cut-short] (last-wait tally ended-at-ms))
  (def n (if cut-short (dec (tally :count)) (tally :count)))
  (def said (retry-said tally))
  (string "• Waited " (format/format-turn-elapsed (math/round (* 1000 (+ (tally :waited) passed))))
          (if (pos? n) (string " through " n " retr" (if (= n 1) "y" "ies")) " to retry") (if said (string " · " said) "")))

(defn fallback-line-text
  "`• Fell back from claude-opus to deepseek-flash (refusal)'."
  [from-provider from-model to-provider to-model reason]
  (defn side [provider model]
    (cond (empty? (or model "")) (format/text? provider)
          (and (= from-model to-model) (format/text? provider)) (string provider "/" model)
          model))
  (def from (side from-provider from-model))
  (string "• Fell back " (if from (string "from " from " ") "") "to "
          (or (side to-provider to-model) "the next model")
          (if (format/text? reason) (string " (" (format/provider-said reason) ")") "")))

(defn ingest-provider-fallback-fact
  "One muted line where the round moved to the chain's next model."
  [state &named turn-id from-provider from-model to-provider to-model reason]
  (put state :sealed-attempt nil)
  (tail-row state {:kind :finish-divider :role "system" :turn-id turn-id :hydrated true
                   :text (fallback-line-text from-provider from-model to-provider to-model reason)})
  state)

(defn ingest-attempt-voided-fact
  "Seal a failed attempt's streamed thinking and text rows as history,
  labelled on the last kept row; [ROW LABEL], the label less what came
  next, is kept while another try is to come (ingest-provider-retry-fact)."
  [state &named attempt reasoning text detail stream-duration-ms disposition turn-id]
  (def said (string "Attempt " (if (int? attempt) attempt 1) " cut off"
              (if (and (number? stream-duration-ms) (>= stream-duration-ms 100))
                (string " after " (format/format-turn-elapsed stream-duration-ms)) "")
              (if (format/text? detail) (string ": " (format/provider-said detail)) "")
              ". "))
  (def next-said ({"rerun" "Trying again." "continued" "Continued below."} disposition))
  (def sealed @[])
  (defn seal [kind content]
    (when (format/text? content)
      (array/push sealed (hydrate-row state (open-tail-row state kind turn-id :role "assistant" :oldest true :voided :any)
                                      kind content turn-id true))))
  (seal :reasoning reasoning)
  (seal :text text)
  (unless (empty? sealed) (put (last sealed) :voided (string said (or next-said "Not retried."))))
  (put state :sealed-attempt (when (and next-said (last sealed)) [(last sealed) said]))
  state)

(defn ingest-stream-tool
  "Upsert the in-flight tool call at stream INDEX with the accumulated NAME
  and ARGUMENTS."
  [state index name arguments &named turn-id]
  (var row (open-tail-row state :tool-call turn-id :index index))
  (put state :retry-status nil)
  (unless row
    (end-thinking (last-tail-row state))
    (set row (tail-row state {:kind :tool-call :role "assistant" :retention :live-only :turn-id turn-id
                              :stream-index index :tool-status "running"})))
  (put row :tool-name (or name ""))
  (put row :tool-args (or arguments ""))
  state)

# --------------------------------------------------------------- durable facts

(defn ingest-message-fact
  "Record one durable conversational message, hydrating the stream row (or
  the submitted prompt row under COMMAND-ID) it confirms."
  [state role content &named turn-id reasoning prompt-id command-id recorded steer metadata]
  (cond recorded (put state :turn-recorded true)
        (= role "user") (put state :turn-recorded nil))
  (def content (or content ""))
  (when (and (= role "assistant") (format/text? reasoning))
    (hydrate-row state (open-tail-row state :reasoning turn-id :oldest true) :reasoning reasoning turn-id))
  (if (= role "assistant")
    (let [row (open-tail-row state :text turn-id :role "assistant")]
      (when (or row (pos? (length content)))
        (put (hydrate-row state row :text content turn-id) :metadata metadata)))
    (let [open (and command-id (open-tail-row state :text turn-id :role "user" :prompt-id command-id))
          row (if open (hydrate-row state open :text content turn-id)
                (tail-row state {:kind :text :role role :turn-id turn-id :hydrated true :text content}))]
      (put row :prompt-id prompt-id)
      (put row :draft nil)
      (put row :recorded (and recorded true))
      (put row :metadata metadata)
      (put row :steer-p (and steer true))))
  state)

(defn ingest-submitted-prompt
  "Paint the prompt the composer just sent: an unhydrated live-only user row
  under the start_turn's command id, hydrated in place by its input fact.
  DRAFT, what the composer held, is kept until then (unconfirmed-prompts)."
  [state text &named prompt-id draft]
  (tail-row state {:kind :text :role "user" :retention :live-only :prompt-id prompt-id :draft draft :text (or text "")})
  state)

(defn- submitted-row? [row prompt-id]
  (and prompt-id (= :text (row :kind)) (= "user" (row :role))
       (not (row :hydrated)) (= prompt-id (row :prompt-id))))

(defn drop-submitted-prompt
  "Take back the unhydrated prompt row painted under PROMPT-ID."
  [state prompt-id]
  (remove-transcript-rows state |(submitted-row? $ prompt-id)))

(defn ingest-pending-input-fact
  "Record a queued prompt as a :pending-input row (queue state), one row per
  prompt id; DRAFT as ingest-submitted-prompt's."
  [state content &named prompt-id turn-id steer draft]
  (def row (or (and prompt-id (find-transcript-row |(and (= :pending-input ($ :kind)) (= prompt-id ($ :prompt-id))) state))
               (tail-row state {:kind :pending-input :role "user" :prompt-id prompt-id :hydrated true})))
  (put row :text (or content ""))
  (put row :turn-id (or turn-id (row :turn-id)))
  (put row :steer-p (or (and steer true) (row :steer-p)))
  (put row :draft (or draft (row :draft)))
  state)

(defn unconfirmed-prompts
  "The rows of STATE's prompts no fact says a turn took: sent and not yet
  begun, joining the running turn, or queued behind it, oldest first."
  [state]
  (filter |(and ($ :prompt-id) (or (= :pending-input ($ :kind)) (submitted-row? $ ($ :prompt-id))))
          (transcript-rows state)))

(defn queue-submitted-prompt
  "The prompt painted under PROMPT-ID as if it began a turn waits behind one
  after all: its row becomes a queued prompt's, never gone from the screen."
  [state prompt-id]
  (when-let [row (find-transcript-row |(submitted-row? $ prompt-id) state)]
    (drop-submitted-prompt state prompt-id)
    (ingest-pending-input-fact state (row :text) :prompt-id prompt-id :draft (row :draft)))
  state)

(defn clear-pending-input
  "Remove the :pending-input row PROMPT-ID (or matching CONTENT) promoted."
  [state prompt-id content]
  (when (dictionary? state)
    (var done false)
    (each k [:tail-rows :history-rows]
      (unless done
        (def rows (state k))
        (when-let [i (find-index |(and (= :pending-input ($ :kind))
                                      (or (and prompt-id (= prompt-id ($ :prompt-id))) (= (or content "") (string ($ :text)))))
                                 rows)]
          (array/remove rows i)
          (set done true)))))
  state)

(defn ingest-tool-call-fact
  "Record a durable tool call, hydrating the oldest streamed row of its name;
  AT-MS, the fact's clock, is when the call started."
  [state call-id name arguments &named turn-id at-ms]
  (def row (or (open-tail-row state :tool-call turn-id :name (or name "") :oldest true)
               (tail-row state {:kind :tool-call :role "assistant" :turn-id turn-id :tool-name (or name "")})))
  (put row :tool-call-id call-id)
  (put row :tool-args (or arguments ""))
  (put row :tool-status "running")
  (when (and at-ms (nil? (row :started-ms))) (put row :started-ms at-ms))
  (put row :retention :persisted-history)
  (put row :hydrated true)
  state)

(defn ingest-tool-result-fact
  "Record a tool result on the row its call opened (by call id, else by an
  id-less row of its name), replacing any streamed output; AT-MS, the
  fact's clock, is when the call ended."
  [state call-id name result &named turn-id error-p metadata at-ms]
  (defn newest [pred] (find-last |(and (= :tool-call ($ :kind)) (row-turn-matches? $ turn-id) (pred $)) (state :tail-rows)))
  (def row (or (and call-id (newest |(= call-id ($ :tool-call-id))))
               # A backgrounded eval exits after its turn ended: its card
               # may have moved into the history by then.
               (and call-id (find-last |(and (= :tool-call ($ :kind)) (= call-id ($ :tool-call-id)))
                                       (or (state :history-rows) [])))
               (newest |(and (nil? ($ :tool-call-id)) (= (or name "") ($ :tool-name))))
               (tail-row state {:kind :tool-call :role "assistant" :turn-id turn-id :tool-name (or name "")})))
  (put row :tool-call-id (or (row :tool-call-id) call-id))
  # A backgrounded eval's exit fact (background_shell exited, result "")
  # keeps the call's answer on the row and says how the eval ended.
  (def shell (and (dictionary? metadata) (metadata "background_shell")))
  (def exited (and (dictionary? shell) (= "exited" (shell "status"))))
  (cond
    (not exited)
    (do (put row :text (if (bytes? result) (string result) (if (nil? result) "" (json/encode result))))
      (put row :text-rev (inc (row :text-rev))))
    # Its last lines close the card, live or replayed alike; what it ran
    # to when it printed nothing.
    (or (bytes? (shell "tail")) (bytes? (shell "result")))
    (do (put row :text (string (or (shell "tail") (shell "result"))))
      (put row :text-rev (inc (row :text-rev)))))
  (def error-p (or error-p (and exited (= 1 (shell "exit_code")))))
  (put row :tool-status (cond (and (dictionary? metadata) (dictionary? (metadata "stopped"))) "stopped"
                              (and exited (dictionary? (shell "stopped"))) "stopped"
                              error-p "error"
                              (= "running" (get shell "status")) "background"
                              "complete"))
  (put row :error-p (and error-p true))
  # Once handed to the background a call says so after it ends too: its
  # answer may land after replies that said it was still running.
  (when (dictionary? shell) (put row :backgrounded true))
  # The exit fact names the tree's change only when it moved after the
  # yield; else the handoff's diff still says what the call changed.
  (def kept (and exited (not (get metadata "workspace_diff")) (get (row :metadata) "workspace_diff")))
  (put row :metadata (and (dictionary? metadata) (if kept (merge metadata {"workspace_diff" kept}) metadata)))
  # A backgrounded call ends when its eval exits, not when it detached.
  (when (and at-ms (not= "background" (row :tool-status))) (put row :ended-ms at-ms))
  (put row :retention :persisted-history)
  (put row :hydrated true)
  state)

(defn ingest-system-notice
  "Append a system notice; OUTCOME is the turn's end when it rested here."
  [state text &named turn-id error-p outcome metadata retention]
  (tail-row state {:kind :system-notice :role "system" :turn-id turn-id :hydrated true
                   :error-p (and error-p true) :outcome outcome :text text :metadata metadata
                   :retention (or retention :persisted-history)})
  state)

(defn ingest-organism-note
  "Show TEXT, the organism's note, as a notice above what the running round
  is writing, so the reply reads on under it in one piece; at the end when
  nothing is being written."
  [state text]
  (def open (find |(and (not ($ :hydrated)) (= "assistant" ($ :role))) (state :tail-rows)))
  (ingest-system-notice state text :metadata {"organism" true})
  (def tail (state :tail-rows))
  (when-let [i (and open (index-of open tail))]
    (def note (array/pop tail))
    (array/insert tail i note))
  state)

(defn unshown-text "The line that stands for N steps this shell could not show." [n]
  (string (if (= 1 n) "One step" (string n " steps")) " could not be shown"))

(defn ingest-unshown
  "Say in STATE that an event it could not fold was left out: one line for
  any number in a row."
  [state]
  (def row (last (state :tail-rows)))
  (if-let [n (get-in row [:metadata "unshown"])]
    (merge-into row {:text (unshown-text (inc n)) :metadata {"unshown" (inc n)}})
    (ingest-system-notice state (unshown-text 1) :retention :live-only :metadata {"unshown" 1})))

(defn turn-rest-text
  "`24.8s completed (11:29 AM)', each fact only when known."
  [outcome elapsed-ms ended-at-ms]
  (string (if elapsed-ms (string (format/format-turn-elapsed elapsed-ms) " ") "")
          outcome
          (if ended-at-ms (string " (" (format/format-clock-minute ended-at-ms) ")") "")))

(defn usage-identity-text
  "`provider/model→served (effort)', or nil when no model was named."
  [usage]
  (def requested (format/text? (usage :model)))
  (def served (format/text? (usage :response-model)))
  (when (or requested served)
    (string (format/status-identity-label (usage :provider) (or requested served))
            (if (and requested served (not= (string/ascii-lower requested) (string/ascii-lower served))) (string "→" served) "")
            (if (format/text? (usage :effort)) (string " (" (usage :effort) ")") ""))))

(defn usage-meter-text
  "The ` · ↑1.2k c93.9% w800 ↓42 r30' meter of a USAGE accumulator, or nil."
  [usage]
  (def usage (or usage {}))
  (def {:input input :output output :cached cached :cache-write writes :reasoning reasoning} usage)
  (def mark (if (usage :estimated) "~" ""))
  (when (or input output)
    (string " · ↑" mark (format/format-token-count (or input 0))
            (if (and cached (pos? cached)) (string " c" (format/format-cache-hit-percent input cached writes)) "")
            (if (and writes (pos? writes)) (string " w" (format/format-token-count writes)) "")
            " ↓" mark (format/format-token-count (or output 0))
            (if (and reasoning (pos? reasoning)) (string " r" mark (format/format-token-count reasoning)) ""))))

(defn turn-worked-text
  "A finished turn's footer from WORKED (@{:outcome :elapsed-ms :tools
  :usage}): `Worked for 24.8s · 2 tool calls · 27k tokens · 32% cached',
  a cancelled or steered turn saying so; each fact only when known."
  [worked]
  (def usage (or (worked :usage) {}))
  (def {:input input :output output :cached cached :cache-write writes} usage)
  # A first turn's prompt is mostly written to the cache: counted, or the
  # costliest turn reads as the cheapest ("7 tokens").
  (def tokens (+ (or input 0) (or cached 0) (or writes 0) (or output 0)))
  (def elapsed (worked :elapsed-ms))
  (def lead (case (worked :outcome)
              "cancelled" (if elapsed "Stopped after " "Stopped")
              "steered" (if elapsed "Steered after " "Steered")
              (if elapsed "Worked for " "Worked")))
  (def n (or (worked :tools) 0))
  (string lead (if elapsed (format/format-turn-elapsed elapsed) "")
          # No calls, no count: `0 tool calls' says nothing.
          (if (pos? n) (string " · " (util/plural n "tool call")) "")
          (if (pos? tokens) (string " · " (if (usage :estimated) "~" "") (format/format-token-count tokens) " tokens") "")
          (if (and cached (pos? cached)) (string " · " (format/format-cache-hit-percent input cached writes) " cached") "")))

(defn turn-finish-divider-text
  "`• provider/model→served (high) · 24.8s completed (11:29 AM) (length)'."
  [outcome &named usage elapsed-ms ended-at-ms]
  (def usage (or usage {}))
  (def identity (usage-identity-text usage))
  (def finish (format/text? (usage :finish-reason)))
  (string "• " (if identity (string identity " · ") "")
          (turn-rest-text outcome (or elapsed-ms (usage :elapsed-ms)) (or ended-at-ms (usage :ended-at-ms)))
          (if (and finish (not (index-of (string/ascii-lower finish) ["stop" "tool_calls" "end_turn" "tool_use"])))
            (string " (" finish ")") "")))

(defn keep-stopped-rows
  "Keep what a cancelled turn had streamed: its unconfirmed thinking and text
  rows sealed as history, dimmed, the last closing on `Stopped.' -- settling
  would drop them, and the reader loses what they were reading."
  [state turn-id]
  (def kept (filter |(and (not ($ :hydrated)) (index-of ($ :kind) [:text :reasoning])
                          (= "assistant" ($ :role)) (row-turn-matches? $ turn-id)
                          (format/text? (string/trim (string ($ :text)))))
                    (state :tail-rows)))
  # Dimmed, no label of their own: the turn's footer says it stopped
  # ("Stopped after 4.8s"), once.
  (each row kept
    (end-thinking row)
    (put row :text (string (row :text)))
    (put row :hydrated true)
    (put row :voided (or (row :voided) true)))
  state)

(defn- turn-empty?
  "Whether turn TURN-ID, begun and ended in STATE, holds no word and no call
  of the model's, or none since the last prompt added as it ran."
  [state turn-id]
  (def newest
    (find-last |(and (row-turn-matches? $ turn-id) (not ($ :voided))
                     (or ($ :steer-p) (= :tool-call ($ :kind))
                         (and (assistant-text? $) (format/text? (string/trim (string ($ :text)))))))
               (transcript-rows state)))
  (or (nil? newest) (truthy? (newest :steer-p))))

(defn- say-reply-short
  "Say under the reply of TURN-ID that it is not the whole answer it looks:
  TEXT, which the composer says too when the turn ends (:reply-short)."
  [state turn-id text]
  (put state :reply-short text)
  (ingest-system-notice state text :turn-id turn-id))

(defn ingest-turn-terminal
  "Fold one terminal turn fact: the retry tally line, the resting row (the
  finish divider, or a failed turn's notice), then settle the tail.  A
  cancelled turn keeps what it streamed."
  [state kind &named turn-id detail ended-at-ms facts]
  (when (= kind "cancelled") (keep-stopped-rows state turn-id))
  # A prompt sent to join the turn that the turn did not take goes with it.
  (remove-transcript-rows state |(and (= :pending-input ($ :kind)) ($ :steer-p)))
  # A call the turn ended over never answered: it reads stopped, its clock stilled.
  (each k [:tail-rows :history-rows]
    (each row (or (state k) [])
      (when (and (= :tool-call (row :kind)) (= "running" (row :tool-status)) (row-turn-matches? row turn-id))
        (put row :tool-status "stopped")
        (when ended-at-ms (put row :ended-ms ended-at-ms)))))
  (when-let [tally (state :turn-retries)]
    (when (= turn-id (tally :turn-id))
      (when-let [[row said] (and ((last-wait tally ended-at-ms) 1) (tally :sealed))]
        (put row :voided (string said "Stopped before the next try.")))
      (tail-row state {:kind :finish-divider :role "system" :turn-id turn-id :hydrated true
                       :retry-tally true :text (retry-tally-text tally ended-at-ms)})))
  (def started (state :turn-started-at-ms))
  (when (and started (= kind "completed") (not (state :turn-recorded)) (turn-empty? state turn-id))
    (say-reply-short state turn-id format/empty-reply-text))
  (def elapsed (and started ended-at-ms (<= started ended-at-ms) (- ended-at-ms started)))
  (var worked nil)
  (def divider
    (cond
      (= kind "failed")
      (do (ingest-system-notice state (string "turn failed: " (or detail "provider error"))
                                :turn-id turn-id :error-p true :outcome kind)
        (put state :turn-resting-status @{:outcome "failed" :elapsed-ms elapsed :ended-at-ms ended-at-ms})
        nil)
      (state :turn-recorded)
      (do (put state :turn-recorded nil)
        (put state :turn-resting-status nil)
        (def recorder (and facts (facts :recorder)))
        (when-let [row (and recorder (find-last |(and ($ :recorded) (= "user" ($ :role)) (row-turn-matches? $ turn-id))
                                                (state :tail-rows)))]
          (put row :recorded recorder))
        (def line (turn-finish-divider-text "recorded" :usage (or facts {}) :ended-at-ms ended-at-ms))
        (if recorder (string "• " recorder " · " (string/slice line (length "• "))) line))
      (do (put state :turn-resting-status nil)
        (set worked @{:outcome kind :elapsed-ms elapsed :usage (state :usage)
                      :tools (count |(and (= :tool-call ($ :kind)) ($ :hydrated) (row-turn-matches? $ turn-id))
                                    (state :tail-rows))})
        (turn-finish-divider-text (if (index-of kind ["cancelled" "steered"]) kind "completed")
                                  :usage (state :usage) :elapsed-ms elapsed :ended-at-ms ended-at-ms))))
  (when divider
    (tail-row state {:kind :finish-divider :role "system" :turn-id turn-id :hydrated true :outcome kind :text divider
                     :worked worked}))
  (put state :turn-started-at-ms nil)
  (put state :retry-status nil)
  (put state :turn-retries nil)
  (put state :sealed-attempt nil)
  (settle-tail-rows state))

(def- eviction-reason-text
  "What asked for an eviction, by the fact's reason."
  {"budget_fill" "auto" "provider_rejected" "provider rejected" "operator_requested" "/evict"})

(defn eviction-summary-text
  "The eviction's collapsed summary, prime's `◆ Context compacted` row
  adapted: `◆ Context evicted · 3 turns · ~12.4k tokens · auto', each part
  the fact P carries (an older fact has only the turns)."
  [p]
  (def p (or p {}))
  (def n (length (or (p "turns") [])))
  (def tokens (p "evicted-tokens"))
  (def why (eviction-reason-text (p "reason")))
  # The log's sequence numbers are no help to the operator: the model
  # finds evicted turns by itself.
  (string "◆ Context evicted · " n " turn" (if (= n 1) "" "s")
          (if (and (number? tokens) (pos? tokens)) (string " · ~" (format/format-token-count tokens) " tokens") "")
          (if why (string " · " why) "")))

(defn ingest-context-eviction
  "Dim every row of the evicted TURNS this fold holds, rest the seam divider
  just past the last of them, and append the fact's own summary line
  (PAYLOAD, the fact's); a fact naming none of them paints nothing."
  [state &named turns log-position payload]
  # Only the turns this fold holds: a fact from a branch /tree or /undo
  # left names turns the head's chain does not, and paints nothing.
  (def seen (or (state :turn-times) {}))
  (def named (or turns []))
  (def turns (filter |(seen $) named))
  (when (empty? turns) (break state))
  # The engine's rule (context/eviction-stands?): an eviction holds while
  # the turn it kept after the evicted ones is on the chain.  An /undo past
  # that turn brings the evicted turns back into the context, so nothing
  # here reads as evicted.  An older fact names no kept turn and holds.
  (def retained (get (or payload {}) "retained-turn-id"))
  (when (and retained (not (seen retained))) (break state))
  # The newest round counted these turns: its occupancy is stale till the
  # next round replaces it (frame asks /context's count after a replay).
  (when-let [u (state :context-usage)] (put u :stale true))
  (def evicted (tabseq [t :in turns] t true))
  (defn evicted? [row] (truthy? (and (row :turn-id) (evicted (row :turn-id)))))
  (def divider (make-row {:kind :eviction-divider :role "system" :hydrated true :log-position log-position
                          :text "◆ Context retained from here · dimmed messages above were evicted"}))
  (each row (transcript-rows state) (when (evicted? row) (put row :evicted-p true)))
  (remove-transcript-rows state |(= :eviction-divider ($ :kind)))
  (defn rest-divider [k]
    (def rows (state k))
    (when-let [i (find-last-index evicted? rows)]
      (array/insert rows (inc i) divider)
      true))
  (or (rest-divider :tail-rows) (rest-divider :history-rows)
      (array/insert (state :history-rows) 0 divider))
  (tail-row state {:kind :finish-divider :role "system" :hydrated true :log-position log-position :eviction-summary true
                   # The fact's token figure counts every turn it named: with
                   # some of them off this chain it would overstate, so it goes.
                   :text (eviction-summary-text
                           (put (merge (or payload {}) {"turns" turns}) "evicted-tokens"
                                (when (= (length turns) (length named)) (get payload "evicted-tokens"))))})
  state)

# A fork's line: where it came off, then what to do next -- while it is
# unsent nothing is kept and /tree lists nothing, so the prompt that keeps
# it; once kept, that /tree marks the fork point (it lists this fork's
# own turns and the ones it came off with, never the parent's others).
# A head moved above the turn it was forked after shows fewer of the
# parent's turns than it came with: the line says so, not that it was
# forked lower.  TITLE, when given, stands for the parent's (layout passes
# it cut to fit, or "" to leave it out); SHORT, the narrowest wording.
(defn fork-point-text [row &opt title short]
  (default title (row :fork-title))
  (def turns (row :fork-turns))
  (string "◆ Forked" (if (format/text? title) (string " from “" (string/trim title) "”") "")
          (if (and turns (pos? turns)) (string " after turn " turns) "")
          (if (row :fork-above) " · continued from an earlier turn" "")
          (cond (and short (row :fork-unsent)) " · send to keep"
                short " · see /tree"
                (row :fork-unsent) " · send a prompt to keep it"
                " · /tree marks the fork point")))

(defn ingest-fork-point
  "Mark where a fork's inherited turns end: a `◆ Forked from “TITLE” after
  turn TURNS' line after the last of them, its own turns below it.  A
  replay marks it once: one made again takes the old one's place.  UNSENT:
  not kept till its first prompt.  PARENT: the parent's session id.
  ABOVE: the head's line leaves before turn TURNS."
  [state &named title turns unsent parent above]
  (remove-transcript-rows state |($ :fork-point))
  (def row @{:kind :finish-divider :role "system" :hydrated true :fork-point true :fork-parent parent
             :fork-title title :fork-turns turns :fork-unsent (truthy? unsent) :fork-above (truthy? above)})
  (put row :text (fork-point-text row))
  (tail-row state row)
  state)

(defn keep-fork-point
  "The fork is kept: its line says /tree marks the fork point from here on."
  [state]
  (when-let [row (find |(and ($ :fork-point) ($ :fork-unsent)) (transcript-rows state))]
    (put row :fork-unsent false)
    (put row :text (fork-point-text row))
    (put row :text-rev (inc (row :text-rev))))
  state)

(defn retitle-fork-point
  "Session PARENT was renamed TITLE: the line of a fork of it names it so."
  [state parent title]
  (when-let [row (find |(and ($ :fork-point) (= parent ($ :fork-parent))) (transcript-rows state))]
    (put row :fork-title title)
    (put row :text (fork-point-text row))
    (put row :text-rev (inc (row :text-rev))))
  state)

(defn own-first-prompt
  "The prompt this session's own turns began with -- in a fork, the first
  after the line where its parent's end -- or nil before one."
  [state]
  (def rows (transcript-rows state))
  (def from (inc (or (find-last-index |($ :fork-point) rows) -1)))
  (when-let [row (find |(and (= :text ($ :kind)) (= "user" ($ :role)) (not ($ :steer-p)))
                       (array/slice rows from))]
    (row :text)))

(defn stamp-unpositioned-rows
  "Stamp POSITION, and AT-MS -- the producing fact's own clock -- onto every
  row the fold has not yet attributed: a row's timestamp is its fact's time,
  never a render time."
  [state position &opt at-ms]
  (when (and (dictionary? state) (int? position))
    (defn stamp [row]
      (unless (row :log-position)
        (put row :log-position position)
        (when (and at-ms (nil? (row :at-ms))) (put row :at-ms at-ms))))
    (def mark (or (state :stamped-through) 0))
    (def hist (state :history-rows))
    (loop [i :range [mark (length hist)]] (stamp (hist i)))
    (put state :stamped-through (length hist))
    (each row (state :tail-rows) (stamp row)))
  state)

(defn note-transcript-time
  "Record a turn's durable clocks (started, ended, elapsed) under its id in
  STATE's :turn-times, and its usage when the fact is a turn.usage."
  [state kind turn-id ms]
  (when (and turn-id ms)
    (def times (or (state :turn-times) (put state :turn-times @{})))
    (def timing (or ((state :turn-times) turn-id) @{}))
    (cond (= kind "turn.started") (put timing :started ms)
          (index-of kind ["turn.completed" "turn.cancelled" "turn.failed"])
          (do (put timing :ended ms)
            (when (and (timing :started) (<= (timing :started) ms)) (put timing :elapsed (- ms (timing :started))))))
    (put (state :turn-times) turn-id timing))
  state)

(defn context-occupancy-tokens
  "Prompt tokens the newest round placed in the window: input + cache reads
  + cache creation."
  [usage]
  (+ (or (get usage :input) 0) (or (get usage :cached) 0) (or (get usage :cache-write) 0)))

(defn- usage-plus [totals counts]
  (def out @{})
  (eachp [k addend] counts
    (def sum (get totals k))
    (put out k (cond (not (int? addend)) sum (int? sum) (+ sum addend) addend)))
  out)

(defn adopt-session-spend
  "Take STATE's session spend (:session-usage) from SPENT, the gateway's
  sum of the session's own rounds (store/session-spend): a replay carries
  only the head's chain, a fork's parent's rounds among them, so what it
  folded is not what the session spent.  Rounds that come after add to it."
  [state spent]
  (def n |(let [v (get spent $)] (if (number? v) v 0)))
  (def known (= true (spent "cost_known")))
  (put state :session-usage @{:input (n "input_tokens") :output (n "output_tokens") :cached (n "cached_input_tokens")
                              :cache-write (n "cache_write_tokens") :reasoning (n "reasoning_tokens") :total (n "total_tokens")
                              :cost-known known :cost (when known (n "cost_usd"))})
  state)

(defn ingest-turn-usage
  "Fold one provider round's usage into the turn's (:usage), the session's
  (:session-usage) and the context window's (:context-usage) slots.  A
  round SESSION-SEEN says the session's spend already holds (a replay after
  the head moved) leaves :session-usage as it is."
  [state &named input output cached total model provider effort reasoning cache-write
   response-model finish-reason cost-known cost-usd estimated session-seen]
  (defn plus-round [totals]
    (def totals (or totals {}))
    (merge (usage-plus totals {:input input :output output :cached cached :total total
                               :reasoning reasoning :cache-write cache-write})
           @{:cost-known (or (totals :cost-known) cost-known)
             :cost (let [cost (totals :cost)]
                     (if (and cost-known (number? cost-usd)) (+ (if (number? cost) cost 0) cost-usd) cost))}))
  (def turn (or (state :usage) {}))
  (def u (plus-round turn))
  (put u :rounds (inc (or (turn :rounds) 0)))
  (put u :estimated (or (turn :estimated) (and estimated true)))
  (each [k v] [[:model model] [:provider provider] [:response-model response-model]
               [:finish-reason finish-reason] [:effort effort]]
    (put u k (or (format/text? v) (turn k))))
  (put state :usage u)
  (unless session-seen (put state :session-usage (plus-round (state :session-usage))))
  (put state :context-usage @{:input input :cached cached :cache-write cache-write :output output
                              :model (or (format/text? model) (get-in state [:context-usage :model]))
                              :provider (or (format/text? provider) (get-in state [:context-usage :provider]))})
  (def row (find-last |(not (assistant-text? $)) (state :tail-rows)))
  (when (and (int? reasoning) row (= :reasoning (row :kind)) (nil? (row :reasoning-tokens)))
    (put row :reasoning-tokens reasoning))
  state)

(defn wake-notice-text
  "A wake input's first line, `[eval 2 exited: exited]', as a notice:
  `woke: exec 2 finished', named as /execs names it."
  [content]
  (def head (string/trim (or (first (string/split "\n" (or content ""))) "")))
  (def bare (if (and (string/has-prefix? "[" head) (string/has-suffix? "]" head)) (string/slice head 1 -2) head))
  (string "woke: " (format/wake-words bare)))

(defn ingest-turn-started
  "Stamp the durable start time; retire the previous turn's resting status
  and usage; a turn an exit woke opens on its notice.  KIND \"wake\" turns
  the turn's input, drawn as a prompt by a store whose input did not name
  it, into that notice."
  [state occurred-at &named turn-id wake kind]
  (when (= "wake" kind)
    (when-let [row (find-last |(and (= :text ($ :kind)) (= "user" ($ :role)) (= turn-id ($ :turn-id)))
                              (state :tail-rows))]
      (put row :kind :system-notice)
      (put row :role "system")
      (put row :text (wake-notice-text (row :text)))
      (put row :text-rev (inc (or (row :text-rev) 0)))))
  (put state :turn-resting-status nil)
  (put state :reply-short nil)
  (put state :usage nil)
  (put state :turn-started-at-ms (format/iso-8601-ms occurred-at))
  (when (and (indexed? wake) (pos? (length wake)))
    (tail-row state {:kind :system-notice :role "system" :turn-id turn-id :hydrated true
                     :metadata {"wake" wake}
                     :text (string "woke: " (string/join (map |(string "exec " (get $ "eval_id") " " (or (get $ "end") "exited")) wake) ", "))}))
  (when (and (bytes? wake) (pos? (length wake)))
    (tail-row state {:kind :system-notice :role "system" :turn-id turn-id :hydrated true
                     :text (string "woke: " wake)}))
  state)

(defn continued-part
  "TEXT from CHARS on, or TEXT whole when CHARS is no usable offset."
  [text chars]
  (if (and (bytes? text) (int? chars) (< 0 chars (length text))) (string/slice text chars) text))

(defn- reasoning-of [payload]
  (or (format/text? (payload "reasoning"))
      (format/text? (get-in payload ["message" "reasoning"]))
      (format/text? (get-in payload ["message" "reasoning_content"]))
      (let [parts (seq [b :in (or (payload "blocks") []) :when (and (dictionary? b) (index-of (b "type") ["reasoning" "thinking"]))]
                    (or (b "text") (b "thinking") ""))]
        (format/text? (string/join parts "")))))

# ------------------------------------------------------------------ dispatch

(defn- meta [event k] (get-in event ["metadata" k]))

(defn- fold-input [state event]
  (def p (or (event "payload") {}))
  (def disposition (p "disposition"))
  (def prompt-id (p "prompt-id"))
  (def content (or (format/text? (p "message")) (format/content-text (p "content")) ""))
  (def turn-id (meta event "turn_id"))
  (cond
    (= disposition "follow-up")
    (ingest-pending-input-fact state content :prompt-id prompt-id :turn-id turn-id)
    # A wake (an eval's exit telling the model) is no one's prompt: a muted
    # notice, once -- the turn's start may have said it already.
    (= "wake" (p "kind"))
    (unless (find |(and (= :system-notice ($ :kind)) (= turn-id ($ :turn-id))
                        (string/has-prefix? "woke: " (or ($ :text) "")))
                  (state :tail-rows))
      (ingest-system-notice state (wake-notice-text content) :turn-id turn-id))
    (do
      (when (= disposition "started") (clear-pending-input state prompt-id content))
      # A prompt sent to join the running turn, now taken at a round's start.
      (when (= disposition "steered")
        (clear-pending-input state (or (meta event "command_id") prompt-id) content))
      (ingest-message-fact state (or (p "role") "user") content :turn-id turn-id :prompt-id prompt-id
                           :command-id (meta event "command_id") :recorded (= disposition "recorded")
                           :steer (= disposition "steered")
                           :metadata (p "metadata")))))

(defn- fold-answer [state event]
  (def p (or (event "payload") {}))
  (ingest-message-fact state "assistant"
                       (continued-part (format/fact-message-content p) (or (p "continued-content-chars") (p "continued_content_chars")))
                       :reasoning (continued-part (reasoning-of p) (or (p "continued-reasoning-chars") (p "continued_reasoning_chars")))
                       :turn-id (meta event "turn_id") :metadata (p "metadata"))
  # An answer a cancel kept (turn.janet's keep-partial) reads as stopped:
  # dimmed, the turn's footer saying so.
  (when (p "interrupted")
    (when-let [row (find-last |(and (assistant-text? $) (row-turn-matches? $ (meta event "turn_id")))
                              (state :tail-rows))]
      (put row :voided (or (row :voided) true))))
  # One the provider cut short says so under it: it reads as whole otherwise.
  (put state :reply-short nil)
  (when-let [cut (format/reply-cut-text (p "stop_reason") (p "output_tokens"))]
    (say-reply-short state (meta event "turn_id") cut))
  state)

(def event-folds
  "Stored event type -> (fn [state event]) folding it.  The extension point a
  mutation or the second TUI agent adds a reducer through."
  @{"turn.input_committed" fold-input
    "turn.assistant_message_completed" fold-answer
    "turn.started"
    (fn [state event]
      (ingest-turn-started state (meta event "occurred_at") :turn-id (meta event "turn_id")
                           :wake (get-in event ["payload" "wake"]) :kind (get-in event ["payload" "kind"])))
    "turn.tool_call_started"
    (fn [state event]
      (def p (event "payload"))
      (ingest-tool-call-fact state (p "call-id") (p "tool-name")
                             (let [a (p "arguments")] (if (bytes? a) a (json/encode (or a {}))))
                             :turn-id (meta event "turn_id")
                             :at-ms (format/iso-8601-ms (meta event "occurred_at"))))
    "turn.tool_result"
    (fn [state event]
      (def p (event "payload"))
      (ingest-tool-result-fact state (p "call-id") (p "tool-name") (p "result")
                               :turn-id (meta event "turn_id") :error-p (p "failed") :metadata (p "metadata")
                               :at-ms (format/iso-8601-ms (meta event "occurred_at"))))
    # The session's todo list, whole each time (eval-verbs' todos): the
    # tray over the composer reads it.
    "session.todos"
    (fn [state event]
      (put state :todos
           (seq [it :in (or (get-in event ["payload" "items"]) [])
                 :when (and (dictionary? it) (bytes? (it "text")))]
             {:text (string (it "text"))
              :status (case (it "status") "done" :done "in_progress" :in-progress :pending)})))
    "turn.usage"
    (fn [state event]
      (def p (event "payload"))
      # The session's spend is append-only: a round is billed once, however
      # often a replay (an undo, a /tree rewind) folds it again.
      (def key (or (meta event "event_id") (meta event "log_position")))
      (unless (state :session-usage-rounds) (put state :session-usage-rounds @{}))
      (def billed (state :session-usage-rounds))
      (def seen (and key (truthy? (billed key))))
      (when key (put billed key true))
      (ingest-turn-usage state :session-seen seen :input (p "input-tokens") :output (p "output-tokens")
                         :cached (p "cached-input-tokens") :total (p "total-tokens")
                         :reasoning (p "reasoning-tokens") :cache-write (p "cache-write-tokens")
                         :model (p "model") :provider (p "provider") :response-model (p "response-model")
                         :finish-reason (p "finish-reason") :effort (p "reasoning-effort")
                         :cost-known (p "cost_known") :cost-usd (p "cost_usd") :estimated (p "estimated")))
    "turn.completed"
    (fn [state event]
      (def p (event "payload"))
      (put state :turns-completed (inc (or (state :turns-completed) 0)))
      (put state :last-message-count (p "message-count"))
      (ingest-turn-terminal state (if (p "steered") "steered" "completed")
                            :turn-id (meta event "turn_id")
                            :ended-at-ms (format/iso-8601-ms (meta event "occurred_at"))
                            :facts @{:recorder (p "recorder") :provider (p "provider") :model (p "model")
                                     :elapsed-ms (p "elapsed-ms")}))
    "turn.failed"
    (fn [state event]
      (ingest-turn-terminal state "failed" :turn-id (meta event "turn_id")
                            :detail (or (get-in event ["payload" "error"]) (get-in event ["payload" "detail"]))
                            :ended-at-ms (format/iso-8601-ms (meta event "occurred_at"))))
    "turn.cancelled"
    (fn [state event]
      (ingest-turn-terminal state "cancelled" :turn-id (meta event "turn_id")
                            :ended-at-ms (format/iso-8601-ms (meta event "occurred_at"))))
    # What a cancelled turn had thought (turn.janet's keep-partial): dimmed,
    # as the rest it had streamed.
    "turn.thinking_kept"
    (fn [state event]
      (def turn-id (meta event "turn_id"))
      (hydrate-row state (open-tail-row state :reasoning turn-id :oldest true) :reasoning (get-in event ["payload" "text"]) turn-id true))
    "turn.attempt_voided"
    (fn [state event]
      (def p (event "payload"))
      (ingest-attempt-voided-fact state :attempt (p "attempt") :reasoning (p "reasoning") :text (p "text")
                                  :detail (p "detail") :stream-duration-ms (p "stream-duration-ms")
                                  :disposition (p "disposition") :turn-id (meta event "turn_id")))
    "turn.provider_retry"
    (fn [state event]
      (def p (event "payload"))
      (ingest-provider-retry-fact state :delay-seconds (p "delay-seconds") :status (p "status")
                                  :provider (p "provider") :detail (p "detail") :scope (p "scope")
                                  :at-ms (format/iso-8601-ms (meta event "occurred_at"))
                                  :turn-id (meta event "turn_id")))
    "turn.provider_fallback"
    (fn [state event]
      (def p (event "payload"))
      (ingest-provider-fallback-fact state :from-provider (p "from-provider") :from-model (p "from-model")
                                     :to-provider (or (p "to-provider") (p "provider"))
                                     :to-model (or (p "to-model") (p "model"))
                                     :reason (p "reason") :turn-id (meta event "turn_id")))
    "context.evicted"
    (fn [state event]
      (ingest-context-eviction state :turns (get-in event ["payload" "turns"]) :payload (event "payload")
                               :log-position (meta event "log_position")))
    # upstream's name for the fact; context.evicted is what older logs hold
    "session.context.evicted"
    (fn [state event]
      (ingest-context-eviction state :turns (get-in event ["payload" "turns"]) :payload (event "payload")
                               :log-position (meta event "log_position")))})

(defn apply-event
  "Fold the stored EVENT into STATE through `event-folds`; an unknown type is
  the identity.  Stamps the rows it produced with the event's log position."
  [state event]
  (def state (or state (make-state)))
  (def ms (format/iso-8601-ms (meta event "occurred_at")))
  (note-transcript-time state (event "type") (meta event "turn_id") ms)
  (when-let [f (event-folds (event "type"))] (f state event))
  (when (= "turn.usage" (event "type"))
    (when-let [tid (meta event "turn_id")
               timing (get-in state [:turn-times tid])]
      (each k [:provider :model :response-model :effort :finish-reason]
        (when-let [v (get-in state [:usage k])] (put timing k v)))
      (put timing :usage (state :usage))))
  (stamp-unpositioned-rows state (meta event "log_position") ms))

(defn apply-delta
  "Fold one item_delta DELTA (text, reasoning, tool_call, stream_reset) for
  TURN-ID into STATE."
  [state delta turn-id]
  (def state (or state (make-state)))
  (case (delta "type")
    "text" (ingest-stream-body state :text (or (delta "text") "") :turn-id turn-id)
    "reasoning" (ingest-stream-body state :reasoning (or (delta "text") "") :turn-id turn-id :elapsed-ms (delta "elapsed_ms"))
    "tool_call" (ingest-stream-tool state (delta "index") (delta "name") (delta "arguments") :turn-id turn-id)
    "stream_reset" (ingest-stream-reset state :turn-id turn-id :retry (retry-status (delta "retry")))
    state)
  state)
