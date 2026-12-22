# execs.janet -- the pending-exec view: what the band shows of an eval
# while it runs, and /execs, its retained output at panel height, live,
# with the interrupt gesture.
#
# SPDX-License-Identifier: MIT
#
# Port of upstream's pending-exec view (src/client/client-session.lisp
# bg-row-output-lines, exec-view-rows, refresh-exec-view, open-exec-view,
# slash-execs-op) over the gateway's session_background_process_updated
# frames (nodecode/execs.janet).  The fold keeps one band row per exec --
# its command, its call, its retained output (the stream's first 1 KiB and
# its last 2 KiB, the omission counted in lines), and how it ended -- and
# lays the retained output on the call's card, where the transcript shows
# it in the five-line window a card's output takes.  The band lets an exec
# go once it ended; the last eight that ended here stay listed for /execs
# with how each ended and its last lines.

(import ../util)
(import ./dialog)
(import ./gateway :as gw)
(import ./transcript/layout :as lay)

(def head-bytes "The stream's head a band row keeps." 1024)
(def tail-bytes "The stream's tail a band row keeps." 2048)
(def ended-kept "How many execs that ended here /execs keeps listed." 8)
(def view-tail-lines "The most tail lines the exec view shows." 400)

(defn exec-end
  "How an eval ended, in the word a surface shows it by (upstream
  exec-end-words): failed (1), stopped (130), else done."
  [exited]
  (def code (and (dictionary? exited) (exited "exit_code")))
  (cond (= code 1) "failed" (= code 130) "stopped"
        (let [shell (and (dictionary? exited) (exited "shell_exit"))]
          (if (and (int? shell) (not= 0 shell)) (string "exited " shell) "done"))))

(defn- format-text [x] (when (and (bytes? x) (not (empty? x))) (string x)))

(defn- kept [state k &opt empty] (or (state k) (let [a (or empty @[])] (put state k a) a)))
(defn- band-rows [state] (kept state :background-rows))
(defn- ended-rows [state] (kept state :ended-band-rows))

(defn keep-ended
  "MODEL goes to SESSION-ID with NEXT, a new state: the execs that ended in
  the session left stay kept for its next opening, and NEXT lists those of
  SESSION-ID that ended in this window."
  [model session-id next]
  (def by-session (kept model :ended-execs @{}))
  (when-let [left (model :session-id)] (put by-session left (ended-rows (model :state))))
  (put next :ended-band-rows (get by-session session-id))
  next)

(defn find-band-row "The band row of exec ID in STATE, else nil." [state id]
  (find |(= id ($ :id)) (band-rows state)))

(defn- splice-chunk
  "Put CHUNK, which starts at stream OFFSET, into ROW's retained output."
  [row chunk offset]
  (def written (row :written))
  (cond
    # A snapshot: the whole retained output again; start over from it.
    (and (zero? offset) (pos? written))
    (do (put row :head @"") (put row :tail @"") (put row :written 0) (put row :lines 0) (splice-chunk row chunk 0))
    # A chunk the row already holds, or one past a gap: take what is new.
    (let [skip (max 0 (- written offset))
          fresh (if (< skip (length chunk)) (string/slice chunk skip) "")]
      (def room (max 0 (- head-bytes (length (row :head)))))
      (buffer/push (row :head) (string/slice fresh 0 (min room (length fresh))))
      (buffer/push (row :tail) fresh)
      (when (> (length (row :tail)) tail-bytes)
        (put row :tail (buffer/slice (row :tail) (- (length (row :tail)) tail-bytes))))
      (put row :written (+ (max written offset) (length fresh)))
      (put row :lines (+ (row :lines) (length (string/find-all "\n" fresh)))))))

(defn row-output-lines
  "ROW's retained output as display lines => [lines omitted total]: the
  head, an omission line counting the lines the bounds dropped, the tail
  (at most TAIL-CAP lines of it)."
  [row &opt tail-cap]
  (def tail-cap (or tail-cap view-tail-lines))
  (def total (+ (row :lines) (if (or (zero? (row :written)) (string/has-suffix? "\n" (row :tail))) 0 1)))
  (defn split [text] (let [t (string/trimr (string text) "\n")] (if (empty? t) @[] (string/split "\n" t))))
  (if (<= (row :written) (+ head-bytes tail-bytes))
    # Nothing dropped yet: the tail holds what the head does and more.
    (let [all (split (if (> (row :written) tail-bytes) (string (row :head) (string/slice (row :tail) (- (length (row :tail)) (- (row :written) (length (row :head))))))
                       (row :tail)))
          kept (array/slice all (max 0 (- (length all) tail-cap)))]
      [kept (- (length all) (length kept)) total])
    (let [head (split (row :head))
          head (if (string/has-suffix? "\n" (row :head)) head (array/slice head 0 (max 0 (dec (length head)))))
          tail-text (let [t (string (row :tail)) i (string/find "\n" t)] (if i (string/slice t (inc i)) t))
          tail (split tail-text)
          tail (array/slice tail (max 0 (- (length tail) tail-cap)))
          omitted (max 0 (- total (length head) (length tail)))]
      [[;head ;(if (pos? omitted) [(string "⋮ +" (util/plural omitted "line") " hidden")] []) ;tail]
       omitted total])))

(defn- tool-row-of [state call-id]
  (when (and call-id (not (empty? call-id)))
    (def mine |(and (= :tool-call ($ :kind)) (= call-id ($ :tool-call-id))))
    (or (last (filter mine (or (state :tail-rows) [])))
        (last (filter mine (or (state :history-rows) []))))))

(defn- show-on-card
  "Lay ROW's retained output on its call's card, the band's window, while
  the call still runs: once its result stands the result says it -- an
  eval that failed printing nothing keeps its error, not the empty output."
  [state row]
  (when-let [card (tool-row-of state (row :tool-call-id))
             _ (index-of (card :tool-status) [nil "running" "background"])]
    (def [lines] (row-output-lines row))
    (def text (string/join lines "\n"))
    (unless (= text (card :text))
      (put card :text text)
      (put card :text-rev (inc (or (card :text-rev) 0))))))

(defn fold-process
  "Fold one session_background_process_updated PAYLOAD into STATE: the
  exec's band row made or moved on, its output on its call's card, and an
  exec that ended taken off the band into the ended list."
  [state payload]
  (def p (or (payload "process") {}))
  (def id (p "shell_session_id"))
  (when (int? id)
    (def rows (band-rows state))
    (def row (or (find-band-row state id)
                 (let [r @{:id id :head @"" :tail @"" :written 0 :lines 0 :status :running}]
                   (array/push rows r) r)))
    (put row :tool-call-id (or (format-text (p "tool_call_id")) (row :tool-call-id)))
    (put row :command (or (p "command") (row :command) ""))
    (when (p "backgrounded") (put row :backgrounded true))
    (def chunk (try (string (util/base64-decode (or (p "output_b64") ""))) ([_] "")))
    (splice-chunk row chunk (or (p "offset") 0))
    (show-on-card state row)
    (when (= "exited" (p "status"))
      (put row :status :exited)
      (put row :exited (tabseq [k :in ["exit_code" "shell_exit" "tail" "tail_cut" "result" "error" "stopped"] :when (p k)] k (p k)))
      (put state :background-rows (filter |(not= row $) rows))
      (def ended (filter |(not= id ($ :id)) (ended-rows state)))
      (put state :ended-band-rows @[row ;(array/slice ended 0 (min (length ended) (dec ended-kept)))]))
    row))

(defn running-rows "The execs running on the band, oldest first." [state]
  (filter |(= :running ($ :status)) (band-rows state)))

(defn background-count
  "How many execs run on in the background: not one whose call has its
  answer, its last frame still on the way."
  [state]
  (count |(let [card (tool-row-of state ($ :tool-call-id))]
            (or (nil? card) (= "background" (card :tool-status))))
         (running-rows state)))

# ------------------------------------------------------------- the view

(defn- command-preview
  "ROW's command's first line, as its call's card shows it: the ($ \"name\")
  references resolved from the call's strings."
  [state row]
  (def card (tool-row-of state (row :tool-call-id)))
  (def command (or (and card (lay/tool-command-string (card :tool-args))) (row :command)))
  (def first-line (or (find |(not (empty? (string/trim $))) (string/split "\n" (or command ""))) ""))
  (def t (string/trim first-line))
  (if (> (length t) 80) (string (util/clip-utf8 t 79) "…") t))

(defn exec-view-rows
  "The view's rows: one per output line, then REPORT, the condition the
  exec failed on, `error: ' first and in the danger tone -- every row's
  value the exec id, the interrupt gesture's argument."
  [id lines &opt report ended]
  (def report-lines (if (and (string? report) (not (empty? report))) (string/split "\n" report) []))
  [;(seq [l :in (if (and (empty? lines) (empty? report-lines)) [(if ended "(no output)" "(no output yet)")] lines)]
      (dialog/picker-row :label l :value id))
   ;(seq [[i l] :pairs report-lines]
      (dialog/picker-row :label (if (zero? i) (string "error: " l) l) :tone :danger :value id))])

(defn exec-view-context
  "The view's header: running and how much it wrote while LIVE, else how
  it ended -- `exited 2', not only that it did."
  [row live]
  (if live
    (let [[_ omitted total] (row-output-lines row)]
      (string " running · " (util/plural total "line")
              (if (pos? omitted) (string " · +" omitted " hidden") "") " "))
    (string " " (if (row :exited) (exec-end (row :exited)) "exited") " ")))

(defn exec-view-hints "The view's interrupt, close (or back) and scroll controls." [live &opt back]
  [;(if live [["ctrl+x" "interrupt"]] []) ["esc" (if back "back" "close")] ["↑↓" "scroll"]])

(defn interrupt-band-exec
  "Ask the gateway to interrupt exec ID of MODEL's session (the soft
  abort); the exit frame retires it."
  [model id]
  (when-let [lane (model :client)]
    (gw/send-command lane {"type" "interrupt_exec" "exec_id" id}))
  (string "Interrupt requested (exec " id ")"))

(defn refresh-exec-view
  "Re-read ROW, DIALOG's exec, into its rows, header and hints: live while
  the band holds it, and once it left, how it ended with the interrupt
  gesture gone.  True when the panel moved."
  [model dialog row]
  (def live (truthy? (find |(= row $) (band-rows (model :state)))))
  (def [streamed] (row-output-lines row))
  # An eval that printed nothing still answered: its call's result (an
  # (sh ...) returns what the command wrote) is what it ran to.
  # An empty string answered ("" as the result prints) says nothing.
  (defn says? [t] (not (index-of (string/trim (string t)) ["" `""` `=> ""`])))
  (def lines (if (and (empty? streamed) (not live))
               (if-let [r (get (row :exited) "result")
                        _ (says? r)]
                 (string/split "\n" (string/trimr r "\n"))
               (if-let [card (tool-row-of (model :state) (row :tool-call-id))
                        text (card :text)
                        _ (says? text)]
                 (string/split "\n" (string/trimr (string text) "\n"))
                 streamed))
               streamed))
  (def new (exec-view-rows (row :id) lines (when-let [e (row :exited)] (e "error")) (not live)))
  (def context (exec-view-context row live))
  (def hints (exec-view-hints live (dialog :on-cancel)))
  (unless live (put dialog :on-delete nil))
  (def summary [[(lay/seg :text (command-preview (model :state) row) :tone :muted)]])
  (unless (and (deep= (map |($ :label) (dialog :rows)) (map |($ :label) new))
               (= context (dialog :context)) (deep= hints (dialog :footer-hints)))
    # The tail stays pinned only while the reader was already there.
    (def at-tail (>= (or (dialog :selection) 0) (dec (length (dialog :rows)))))
    (put dialog :rows (array ;new))
    (put dialog :context context)
    (put dialog :summary-rows summary)
    (put dialog :footer-hints hints)
    (dialog/forget-visible-memo dialog)
    (when at-tail (put dialog :selection (dec (length new))))
    true))

(defn open-exec-view
  "Open the exec view on exec ID: its retained output as the panel's rows,
  refreshed on every tick while it runs, and how it ended once it exited --
  an exec that ended before the view opened included."
  [model id &named back]
  (def state (model :state))
  (var row (or (find-band-row state id) (find |(= id ($ :id)) (ended-rows state))))
  (def live (truthy? (find-band-row state id)))
  (def d (dialog/open-picker-dialog
           model (string "Exec " id) (exec-view-rows id []) nil
           :kind :exec :context " exited " :empty-label "No output yet"
           :footer-hints (exec-view-hints live back)
           :on-cancel back
           :on-tick (fn [model dialog]
                      (set row (or (find-band-row (model :state) id) row))
                      (and row (refresh-exec-view model dialog row)))
           :on-delete (when live (fn [model value] (interrupt-band-exec model value)))))
  (when row (refresh-exec-view model d row))
  nil)

(defn open-execs
  "/execs: the exec view of the one exec here, or a picker over them --
  running ones on top, then those that ended, newest first -- whose Enter
  opens one, seated on SEAT's row when given.  Answers the notice when
  there is none."
  [model &named seat]
  (defn list-rows [state]
    (def running (running-rows state))
    (seq [r :in [;running ;(ended-rows state)]]
      (dialog/picker-row :label (command-preview state r)
                         :detail (string "exec " (r :id) " · "
                                         (if (find |(= r $) running) "running" (exec-end (r :exited))))
                         :value (r :id))))
  (def rows (list-rows (model :state)))
  (cond
    (empty? rows) "No exec of this session has run in this window yet"
    (= 1 (length rows)) (open-exec-view model ((first rows) :value))
    (do (dialog/open-picker-dialog
          model (string "Execs (" (length rows) ")")
          rows
          # Esc in the one opened comes back to this list, on its row.
          (fn [model id]
            (open-exec-view model id :back (fn [model] (open-execs model :seat id)))
            nil)
          :kind :execs :hint "enter expand  esc close  ↑↓ navigate" :empty-label "No execs"
          # An exec that ends (or starts) while the list is open says so.
          :on-tick (fn [model d]
                     (def fresh (list-rows (model :state)))
                     (unless (deep= (map |[($ :value) ($ :label) ($ :detail)] fresh)
                                    (map |[($ :value) ($ :label) ($ :detail)] (d :rows)))
                       (def keep (dialog/picker-highlighted-value d))
                       (put d :rows fresh)
                       (put d :title (string "Execs (" (length fresh) ")"))
                       (dialog/forget-visible-memo d)
                       (when keep (dialog/picker-reseat-selection d keep))
                       true)))
      (when seat
        (when-let [d (model :dialog)] (dialog/picker-reseat-selection d seat)))
      nil)))
