# execs.janet -- an eval's life past its call, as the surfaces see it: the
# live frames a watcher sends while an eval runs (the band's pending exec,
# /execs' retained output), the snapshot a subscriber gets of the ones
# still running, and the durable exit fact a backgrounded eval leaves on
# its turn when it ends.
#
# SPDX-License-Identifier: MIT
#
# Port of upstream's background-exec projection seam (src/gateway/
# gateway.lisp background-process-update-payload, the background-exec
# watcher, record-background-shell-exit-from-update) over the Janet
# organism's evals (exec.janet): an eval is upstream's snippet process, its
# id the frame's shell_session_id.  Frames are live-only -- replay never
# carries them; the durable truth is the turn.tool_result pair: the
# backgrounding handoff (metadata background_shell status "running") and
# the exit fact (tool name "eval", result "", background_shell status
# "exited", with the call's cumulative workspace_diff when its detached
# window wrote anything).

(import ./util)
(import ./exec)
(import ./store)
(import ./organism)
(import ./checkpoint)
(import ./tasks)
(import ./registry)

(def preview-bytes "How much of a running eval's newest output a preview carries." 4096)
(def tail-bytes "How much of an ended eval's output its exit keeps." 2048)
(def watch-seconds "The watcher's period." 0.2)

(defn exit-code
  "EV's exit as upstream's process codes: 0 exited, 1 failed, 130
  stopped; nil while it runs."
  [ev]
  (case (ev :status) :exited 0 :failed 1 :interrupted 130 nil))

(defn- clean-text
  "TEXT with what a terminal would not keep: a line a carriage return
  redrew keeps its last drawing, escape sequences and stray controls go."
  [text]
  (def lines (seq [l :in (string/split "\n" text)]
               (let [parts (string/split "\r" l)
                     drawn (or (find |(not (empty? $)) (reverse parts)) "")]
                 drawn)))
  (def joined (string/join lines "\n"))
  (string/join (peg/match ~(any (+ (/ (* "\e[" (any (range "09" ";;" "??")) (range "@~")) "")
                                   (/ (* "\e" 1) "")
                                   (/ (range "\x00\x08" "\x0b\x1f" "\x7f\x7f") "")
                                   (<- 1)))
                          joined)))

(defn exit-tail
  "[text cut]: the last lines EV wrote, as its exit keeps them -- the
  newest ~2 KiB of what it printed before END (its whole output when nil),
  from a line's start -- and whether it wrote more before them."
  [ev &opt end]
  (def out (ev :output))
  (def end (min (length out) (or end (length out))))
  (def start (max 0 (- end tail-bytes)))
  (var text (clean-text (string (buffer/slice out start end))))
  (var cut (pos? start))
  (when cut
    (when-let [i (string/find "\n" text)] (set text (string/slice text (inc i)))))
  (set text (string/trimr text))
  [text cut])

(defn error-report
  "The report of the condition a failed EV ended on: its text from the
  line that opens with ERROR, that word and its colon left off, cut at
  1,000 characters; nil when no line opens with it."
  [ev]
  (def e (ev :error))
  (when (and (string? e) (= :failed (ev :status)))
    (def at (if (string/has-prefix? "ERROR" e) 0 (when-let [i (string/find "\nERROR" e)] (inc i))))
    (when at
      (util/truncate (string/trim (string/triml (string/slice e (+ at 5)) ": ")) 1000))))

(defn stop-document
  "EV's stop as its exit fact keeps it -- by, the reason a turn was
  cancelled for, after_ms, and the last lines it wrote -- or nil when no
  one stopped it."
  [ev]
  (when-let [s (ev :stopped)]
    (def [tail cut] (exit-tail ev (s :end)))
    (def out @{"by" (string (s :by)) "after_ms" (- (s :at) (ev :started))})
    (when (and (s :reason) (not= :operator (s :by))) (put out "reason" (s :reason)))
    (unless (empty? tail) (put out "tail" tail) (when cut (put out "tail_cut" true)))
    out))

(defn command-of "The command a frame names EV by: its form text." [ev] (string (or (ev :text) "")))

(defn exited-document
  "The background_shell document of an eval that ended: what its exit
  fact carries and what a live exited frame folds in -- one shape for both
  (upstream's exited-shell-document); an unknown field is left out."
  [ev]
  (def [tail cut] (exit-tail ev))
  (def out @{"shell_session_id" (ev :id) "status" "exited" "command" (command-of ev)})
  (when-let [c (exit-code ev)] (put out "exit_code" c))
  (unless (empty? tail) (put out "tail" tail))
  (when cut (put out "tail_cut" true))
  # An eval that printed nothing still answered: what it ran to (an (sh ...)
  # returns what the command wrote) closes its card.
  (when (and (empty? tail) (bytes? (ev :result)) (not (empty? (string/trim (ev :result)))))
    (put out "result" (string/slice (ev :result) 0 (min (length (ev :result)) tail-bytes))))
  (when-let [r (error-report ev)] (put out "error" r))
  (when-let [s (stop-document ev)] (put out "stopped" s))
  out)

(defn running-document
  "The background_shell metadata of the call that handed EV to the
  background: the backgrounding handoff's tool result carries it."
  [ev]
  @{"shell_session_id" (ev :id) "status" "running" "command" (command-of ev)})

(defn backgrounded
  "The eval the tool call CALL-ID handed to the background, else nil."
  [call-id]
  (when call-id
    (find |(and (= call-id ($ :tool-call-id)) ($ :background)) (values (exec/state :evals)))))

(defn process-json
  "The session_background_process_updated payload for EV: CHUNK the output
  from OFFSET on (what the frame splices behind the last one), and, while
  it runs, a preview of its newest output; once a backgrounded eval ended,
  how it ended."
  [ev chunk offset]
  (def running (= :running (ev :status)))
  (def p @{"shell_session_id" (ev :id) "tool_call_id" (or (ev :tool-call-id) "")
           "command" (command-of ev) "status" (if running "running" "exited")
           "output_b64" (util/base64-encode chunk) "offset" offset})
  (unless running (when-let [c (exit-code ev)] (put p "exit_code" c)))
  (when (ev :background) (put p "backgrounded" true))
  (when running
    (def out (ev :output))
    (put p "preview_b64" (util/base64-encode (buffer/slice out (max 0 (- (length out) preview-bytes))))))
  (when (and (not running) (ev :background))
    (def shell (exited-document ev))
    (each k ["tail" "tail_cut" "error" "stopped"] (when (shell k) (put p k (shell k)))))
  @{"type" "session_background_process_updated" "session_id" (ev :session) "process" p})

(defn collect-updates
  "One frame for every eval with output it has not sent or an end it has
  not said, each marked sent."
  []
  (def out @[])
  # Every eval this organism ran stays in exec/state: the few still owed a
  # frame are picked out first, five times a second, and only they sorted.
  (def owed @[])
  (eachp [_ ev] (exec/state :evals)
    (when (and (ev :session) (not (ev :projected-final))) (array/push owed ev)))
  (each ev (sort-by |($ :id) owed)
    (do
      (def at (or (ev :projected) 0))
      (def len (length (ev :output)))
      (def ended (not= :running (ev :status)))
      # A first frame as soon as it runs, output or not: an (sh ...) says
      # nothing until it returns, and the band, /execs and its interrupt
      # should hold it meanwhile.
      (when (or (> len at) ended (nil? (ev :projected)))
        (put ev :projected len)
        (when ended (put ev :projected-final true))
        (array/push out (process-json ev (buffer/slice (ev :output) at len) at)))))
  out)

(defn session-snapshots
  "SID's evals still running, one frame each carrying the whole retained
  output: what a peer that subscribes regains the band from."
  [sid]
  (seq [ev :in (sort-by |($ :id) (values (exec/state :evals)))
        :when (and (= sid (ev :session)) (= :running (ev :status)))]
    (process-json ev (buffer/slice (ev :output) 0 (or (ev :projected) (length (ev :output)))) 0)))

(defn watch-once
  "One watcher pass: every update published to its session's subscribers."
  []
  (each payload (collect-updates)
    (try (organism/publish payload (payload "session_id")) ([e] (tasks/log "exec frame: " e)))))

(var- watcher nil)

(defn start-watcher
  "Start the watcher that sends the live frames, once."
  []
  (unless watcher
    (set watcher (tasks/spawn "background-exec watcher"
                              (fn [] (forever (ev/sleep watch-seconds) (watch-once)))))))

(defn record-exit
  "Append the durable exit fact for EV, a backgrounded eval that ended, on
  its turn: a turn.tool_result keyed by its call id, result \"\", the
  exited background_shell document, and the detached window's cumulative
  workspace_diff when it wrote anything after its yield (its completion
  tree recorded as the call's capture).  Skipped for an eval with no turn
  or call.  Returns the fact's log position, or nil."
  [ev]
  (def sid (ev :session))
  (def tid (ev :turn-id))
  (def call-id (ev :tool-call-id))
  (when (and sid tid call-id (organism/state :store))
    (try
      (do
        (def st (organism/store))
        (def [document tree yield-tree] (checkpoint/close-detached-window st sid call-id))
        (def metadata @{"background_shell" (exited-document ev)})
        (when document (put metadata "workspace_diff" document))
        (def e (store/append st sid "turn.tool_result"
                             @{"call-id" call-id "tool-name" "eval" "result" "" "failed" false
                               "metadata" metadata}
                             :turn-id tid))
        (when tree
          (checkpoint/record-capture st sid :turn-id tid :boundary-kind "tool_result" :tool-call-id call-id
                                     :tree-sha tree :pre-tree-sha yield-tree :anchor-position (e "seq")))
        (e "seq"))
      ([e] (tasks/log "background exit fact not recorded: " e) nil))))

(defn exit-fact?
  "Whether the tool result PAYLOAD is a backgrounded eval's exit fact
  rather than a call's answer."
  [payload]
  (= "exited" (get-in payload ["metadata" "background_shell" "status"])))
