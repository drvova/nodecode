# rows.janet -- a session's transcript as rows, for a client that renders
# and does not fold.
#
# SPDX-License-Identifier: MIT
#
# Upstream's gateway/rows.lisp: a subscription entry carrying "rows": true
# has the fold done at the gateway, and the client is sent session_rows
# frames instead of the raw stream -- the rows that changed since the last
# one (a streamed row as what was appended), the ids that went, the order
# when it moved, the turn (active, its id, what it is doing), and what the
# newest round put in the context window.  The fold is this port's own
# reading of its facts in the shell's terms (upstream folds with the
# shell's reducer, tui/transcript/ingest.lisp): the operator's prompt, the
# reasoning, the answer, one row per tool call, the line a turn rests on
# (`• provider/model (effort) · 2.4s completed (11:29 AM)`), a failure's
# notice, an eviction's divider.
#
# Retention: live-only.  A client that subscribes again is sent the whole
# transcript again (reset), folded from the log.

(import ./json)
(import ./util)

(defn new-view
  "An empty fold of session SID's rows."
  [sid]
  @{:sid sid :rows @[] :next-id 0 :sent @{} :order @[] :turn nil :reset true
    :active false :turn-id nil :verb nil :retry nil :live @[] :tools @{}
    :started-ms nil :target nil :usage nil :context nil :context-sent nil})

# ------------------------------------------------------------------ rows

(defn- row!
  "Append a new row of KIND to VIEW's transcript."
  [view kind role &opt fields]
  (def row (merge @{:id (++ (view :next-id)) :kind kind :role role :text "" :rev 0} (or fields {})))
  (array/push (view :rows) row)
  row)

(defn- touch!
  "Mark ROW changed in a way that is not text appended at its end."
  [row]
  (put row :whole true)
  (++ (row :rev)))

(defn- set-text! [row text] (put row :text (string text)) (touch! row))

(defn- append-text! [row text]
  (put row :text (string (row :text) text))
  (++ (row :rev)))

(defn- drop-rows! [view pred]
  (put view :rows (filter |(not (pred $)) (view :rows))))

(def- shell-form
  (peg/compile ~{:main (* "(" (any :s) "sh" (some :s) "\"" (capture (any (+ (* "\\" 1) (if-not "\"" 1)))) "\"" (any :s) ")" -1)}))

(defn tool-face
  "How a call of tool NAME with ARGS (its arguments' JSON text) is titled
  on its card: {:title :code :family :commands}. An eval of one (sh \"...\")
  is the command it ran; any other eval is titled by its code."
  [name args running]
  (cond
    (not= name "eval") @{}
    (let [input (try (json/decode args) ([_] nil))
          form (when (dictionary? input) (input "form"))]
      (if (not (string? form))
        @{:title (if running "Evaluating" "Evaluated") :family "eval"}
        (if-let [[command] (peg/match shell-form (string/trim form))]
          @{:title (if running "Running" "Ran") :family "shell"
            :commands [(string/replace-all "\\\"" "\"" command)]}
          @{:title (if running "Evaluating" "Evaluated") :family "eval"
            :code (util/clip-ellipsis (util/first-line (string/trim form)) 80)})))))

# ------------------------------------------------------------- texts

(defn- clock-minute
  "EPOCH-MS as the wall clock reads it here: `11:29 AM`."
  [ms]
  (def d (os/date (math/floor (/ ms 1000)) true))
  (def h (d :hours))
  (def h12 (% h 12))
  (string/format "%d:%02d %s" (if (zero? h12) 12 h12) (d :minutes) (if (< h 12) "AM" "PM")))

(defn- identity-text [provider model effort]
  (when model
    (string (if (or (nil? provider) (string/find "/" model) (string/has-prefix? (string provider) model))
              model (string provider "/" model))
            (if (and effort (not= effort "")) (string " (" effort ")") ""))))

(defn divider-text
  "The line a turn rests on: `• provider/model (effort) · 2.4s completed (11:29 AM)`."
  [outcome &named provider model effort elapsed-ms ended-ms finish-reason]
  (def who (identity-text provider model effort))
  (string "• " (if who (string who " · ") "")
          (if elapsed-ms (string (util/elapsed-text elapsed-ms) " ") "") outcome
          (if ended-ms (string " (" (clock-minute ended-ms) ")") "")
          (if (and finish-reason (not (index-of finish-reason ["stop" "tool_calls"])))
            (string " (" finish-reason ")") "")))

# Compiled here, where the default grammar's aliases (:d+, :s) are known: a
# gateway connection's fiber has no :peg-grammar of its own.
(def- iso-peg
  (peg/compile ~(* (number 4) "-" (number 2) "-" (number 2) "T" (number 2) ":" (number 2) ":" (number 2) (? (* "." (<- :d+))))))

(defn- iso-ms [iso]
  (when (string? iso)
    (when-let [[y mo d h mi s frac] (peg/match iso-peg iso)]
      (+ (* 1000 (os/mktime {:year y :month (dec mo) :month-day (dec d) :hours h :minutes mi :seconds s}))
         (if frac (math/floor (* 1000 (scan-number (string "0." frac)))) 0)))))

# ------------------------------------------------------------- the fold

(defn- settle!
  "End the round's live rows: those no durable fact confirmed go."
  [view]
  (def live (view :live))
  (drop-rows! view |(index-of $ live))
  (array/clear live))

(defn- live-row!
  "The live row a delta of KIND continues, or a new one."
  [view kind turn-id]
  (def last-live (last (view :live)))
  (if (and last-live (= kind (last-live :kind)) (not= kind "tool_call"))
    last-live
    (let [row (row! view kind (if (= kind "reasoning") "assistant" "assistant") {:turn-id turn-id :live true})]
      (array/push (view :live) row)
      row)))

(defn fold-delta!
  "Fold one item_delta PAYLOAD (the round streaming) into VIEW."
  [view payload]
  (def d (or (payload "delta") {}))
  (def tid (payload "turn_id"))
  # The attempt after a retry answers: the wait is over.
  (unless (= "stream_reset" (d "type")) (put view :retry nil))
  (case (d "type")
    "text" (do (append-text! (live-row! view "text" tid) (or (d "text") ""))
             (put view :verb "Writing"))
    "reasoning" (do (append-text! (live-row! view "reasoning" tid) (or (d "text") ""))
                  (put view :verb "Thinking"))
    "tool_call" (let [i (d "index")
                      row (or (get-in view [:streaming i])
                              (let [r (live-row! view "tool_call" tid)]
                                (put-in view [:streaming i] r)
                                r))]
                  (put row :tool-name (d "name"))
                  (put row :tool-args (or (d "arguments") ""))
                  (touch! row)
                  (put view :verb "Calling"))
    # Another attempt streams afresh: a call the last one began never ran.
    "stream_reset" (do (settle! view) (put view :streaming @{}) (put view :verb nil))
    nil))

(defn- prompt-images [ev]
  (def content (get-in ev ["payload" "content"]))
  (def out @[])
  (when (indexed? content)
    (eachp [i b] content
      (when (and (dictionary? b) (= "image" (b "type")))
        (array/push out @{"id" (string (ev "seq") "-" i) "media_type" (b "media_type")
                          "bytes" (math/floor (* 0.75 (length (or (b "data") ""))))}))))
  out)

(defn fold-event!
  "Fold one durable fact EV (a store event) into VIEW."
  [view ev]
  (def p (or (ev "payload") {}))
  (def tid (ev "turn_id"))
  # session.context.evicted is upstream's name for the eviction fact;
  # older logs hold context.evicted, and both read as one.
  (case (let [k (ev "type")] (if (= k "session.context.evicted") "context.evicted" k))
    "turn.input_committed"
    (case (p "disposition")
      "attached" nil
      "limit" (row! view "notice" "system" {:turn-id tid :text (or (p "message") "")})
      (let [images (prompt-images ev)
            meta (unless (empty? images) @{"images" images})]
        (if (= "wake" (p "kind"))
          (row! view "notice" "system" {:turn-id tid :text (or (p "message") "") :wake true})
          (row! view "text" "user" {:turn-id tid :text (or (p "message") "")
                                    :prompt-id (p "prompt-id") :steer (= "steered" (p "disposition"))
                                    :metadata meta}))))
    "turn.started"
    (do (put view :active true) (put view :turn-id tid) (put view :verb nil) (put view :retry nil)
      (put view :started-ms (iso-ms (ev "occurred_at")))
      (put view :target {:provider (p "provider") :model (p "model") :effort (p "effort")})
      (put view :streaming @{}))
    "turn.assistant_message_completed"
    (let [live (array/slice (view :live))]
      (array/clear (view :live))
      (put view :streaming @{})
      (def keep @[])
      (each b (or (p "blocks") [])
        (def kind (case (b "type") "text" "text" "thinking" "reasoning" "tool_call" "tool_call" nil))
        # An empty thinking block only marks that the chat wire carried the
        # reasoning key (it is replayed): nothing to show.
        (when (and kind (not (and (= kind "reasoning") (empty? (or (b "text") "")))))
          (def reuse (when-let [r (first live)] (when (= kind (r :kind)) (array/remove live 0) r)))
          (def row (or reuse (row! view kind "assistant" {:turn-id tid})))
          (put row :live false)
          (case kind
            "tool_call" (do (put row :tool-name (b "name")) (put row :tool-args (json/encode (or (b "input") @{})))
                          (put row :call-id (b "id")) (put row :status "running")
                          (put-in view [:tools (b "id")] row))
            (put row :text (string (or (b "text") ""))))
          (touch! row)
          (array/push keep row)))
      # What streamed and no block confirmed goes; the rest stands where it is.
      (drop-rows! view |(index-of $ live)))
    # What a cancelled turn had thought: its live row, or one of its own.
    "turn.thinking_kept"
    (let [i (find-index |(= "reasoning" ($ :kind)) (view :live))
          row (if i ((view :live) i) (row! view "reasoning" "assistant" {:turn-id tid}))]
      (when i (array/remove (view :live) i))
      (put row :live false)
      (set-text! row (p "text")))
    "turn.tool_call_started"
    (when-let [row (get-in view [:tools (p "call-id")])]
      (put row :status "running")
      (touch! row)
      (put view :verb (or ((tool-face (row :tool-name) (row :tool-args) true) :title) (row :tool-name))))
    "turn.tool_result"
    (when-let [row (get-in view [:tools (p "call-id")])]
      # A backgrounded eval's exit fact keeps the call's answer and says how it ended.
      (def shell (get-in p ["metadata" "background_shell"]))
      (def exited (= "exited" (get shell "status")))
      (put row :status (cond (and exited (shell "stopped")) "stopped"
                             # Stopped in the foreground (Ctrl+C, a cancelled turn), as the TUI says.
                             (dictionary? (get-in p ["metadata" "stopped"])) "stopped"
                             (and exited (= 1 (shell "exit_code"))) "error"
                             (p "failed") "error" "completed"))
      (put row :error (truthy? (or (p "failed") (and exited (= 1 (shell "exit_code"))))))
      (unless exited (put row :text (string (or (p "result") ""))))
      (when (p "metadata") (put row :metadata (p "metadata")))
      (touch! row))
    "turn.usage"
    (do (put view :usage p)
      (put view :context @{"used" (+ (or (p "input-tokens") 0) (or (p "cached-input-tokens") 0))
                           "model" (p "model")}))
    "turn.provider_retry"
    (put view :retry (string "retrying" (if (p "status") (string " · HTTP " (p "status")) "")
                             (if (p "attempt") (string " · attempt " (p "attempt")) "")))
    "turn.attempt_voided"
    (do (def calls (filter |(= "tool_call" ($ :kind)) (view :live)))
      (drop-rows! view |(index-of $ calls))
      (put view :live (filter |(not (index-of $ calls)) (view :live)))
      (each r (view :live) (put r :voided true) (put r :live false) (touch! r))
      (when-let [r (last (view :live))]
        (put r :voided (string "attempt cut off" (if (p "detail") (string ": " (p "detail")) ""))))
      (array/clear (view :live))
      (put view :streaming @{}))
    "context.evicted"
    (let [gone (or (p "turns") [])]
      (each r (view :rows) (when (index-of (r :turn-id) gone) (put r :evicted true) (touch! r)))
      (row! view "finish_divider" "system"
            {:text (string "• evicted " (length gone) " turn" (if (= 1 (length gone)) "" "s") " · recall: see log")}))
    "turn.completed" (do (settle! view)
                       (def started (view :started-ms))
                       (def ended (iso-ms (ev "occurred_at")))
                       (def t (or (view :target) {}))
                       (def u (or (view :usage) {}))
                       (row! view "finish_divider" "system"
                             {:turn-id tid :outcome "completed"
                              :text (divider-text "completed" :provider (or (u "provider") (t :provider))
                                                  :model (or (u "model") (t :model)) :effort (t :effort)
                                                  :elapsed-ms (when (and started ended (<= started ended)) (- ended started))
                                                  :ended-ms ended :finish-reason (u "finish-reason"))})
                       (put view :active false) (put view :verb nil) (put view :retry nil))
    "turn.cancelled" (do (settle! view)
                       # A call the cancel cut short never answered: it reads stopped.
                       (each r (view :rows)
                         (when (and (= "tool_call" (r :kind)) (= tid (r :turn-id)) (= "running" (r :status)))
                           (put r :status "stopped") (touch! r)))
                       (def started (view :started-ms))
                       (def ended (iso-ms (ev "occurred_at")))
                       (def t (or (view :target) {}))
                       (row! view "finish_divider" "system"
                             {:turn-id tid :outcome "cancelled"
                              :text (divider-text "cancelled" :provider (t :provider) :model (t :model) :effort (t :effort)
                                                  :elapsed-ms (when (and started ended (<= started ended)) (- ended started))
                                                  :ended-ms ended)})
                       (put view :active false) (put view :verb nil) (put view :retry nil))
    "turn.failed" (do (settle! view)
                    (row! view "notice" "system" {:turn-id tid :outcome "failed" :error true
                                                   :text (string "turn failed: " (or (p "error") "provider error"))})
                    (put view :active false) (put view :verb nil) (put view :retry nil))
    nil))

# ------------------------------------------------------------- the frame

(defn- row-json
  "ROW as its client is sent it: whole, or as what was appended since SENT,
  [rev text-length whole-count] of what the client last had."
  [row sent]
  (def text (row :text))
  (def appended (and sent (not (row :whole)) (> (length text) (sent 1))))
  (def o @{"id" (row :id) "kind" (row :kind) "role" (row :role)})
  (each [k f] [["turn_id" :turn-id] ["prompt_id" :prompt-id] ["outcome" :outcome] ["metadata" :metadata]]
    (when (row f) (put o k (row f))))
  (when (row :steer) (put o "steer" true))
  (when (row :evicted) (put o "evicted" true))
  (when (row :live) (put o "live" true))
  (when (row :error) (put o "error" true))
  (when (row :voided) (put o "voided" (row :voided)))
  (if appended (put o "append" (string/slice text (sent 1))) (put o "text" text))
  (when (= "tool_call" (row :kind))
    (def running (index-of (row :status) ["running" nil]))
    (def face (tool-face (row :tool-name) (or (row :tool-args) "") running))
    (def tool @{"name" (or (row :tool-name) "") "args" (or (row :tool-args) "")})
    (when (row :status) (put tool "status" (row :status)))
    (when (row :call-id) (put tool "call_id" (row :call-id)))
    (when (face :title) (put tool "title" (face :title)))
    (when (face :code) (put tool "code" (face :code)))
    (when (face :family) (put tool "family" (face :family)))
    (when (face :commands) (put tool "commands" (face :commands)))
    (when (and (not (row :live)) (not= "running" (row :status))) (put tool "shown" text))
    (put o "tool" tool))
  o)

(defn payload
  "The session_rows payload for what changed in VIEW since its client's last
  one, or nil when nothing did."
  [view]
  (def reset (view :reset))
  (def rows @[])
  (def order (map |($ :id) (view :rows)))
  (def live @{})
  (each row (view :rows)
    (def id (row :id))
    (put live id true)
    (def sent (unless reset (get-in view [:sent id])))
    (unless (and sent (= (sent 0) (row :rev)))
      (array/push rows (row-json row sent))
      (put row :whole nil)
      (put-in view [:sent id] [(row :rev) (length (row :text))])))
  (def gone @[])
  (def kept (seq [id :in (view :order) :when (if (live id) true (do (array/push gone id) (put-in view [:sent id] nil) false))] id))
  (def moved (not (deep= kept (array/slice order 0 (length kept)))))
  (def turn [(view :active) (when (view :active) (view :turn-id))
             (when (view :active) (or (view :retry) (view :verb)))])
  (def context (view :context))
  (def context-new (and context (or reset (not (deep= context (view :context-sent))))))
  (put view :order order)
  (put view :reset false)
  (when (or reset (not (empty? rows)) (not (empty? gone)) moved context-new (not (deep= turn (view :turn))))
    (put view :turn turn)
    (when context-new (put view :context-sent (table/clone context)))
    (def out @{"session_id" (view :sid) "rows" rows
               "turn" (let [t @{"active" (truthy? (turn 0))}]
                        (when (turn 1) (put t "turn_id" (turn 1)))
                        (when (turn 2) (put t "verb" (turn 2)))
                        t)})
    (unless (empty? gone) (put out "gone" gone))
    (when (or reset moved) (put out "order" order))
    (when reset (put out "reset" true))
    (when context-new (put out "context" context))
    out))

(defn fold-all
  "A fresh view of SID folded from EVENTS (its visible facts, oldest first)."
  [sid events &opt running]
  (def view (new-view sid))
  (each ev events (fold-event! view ev))
  # A turn the log shows unfinished is the one running now, if any runs.
  (when (and (view :active) (not running)) (put view :active false))
  view)
