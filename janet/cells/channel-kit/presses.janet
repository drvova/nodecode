# channel-kit/presses.janet -- what a press on a card or an answer does:
# Stop, Raise limit, Details, a step's Output, Close thread, Ask for access
# and Make operator.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (host.lisp: control-pressed and its
# handlers). An adapter hands every press it reads to
# control-pressed as one normal form, PRESS:
#   {:id :data :user-id :user-name :message-id :channel-id :thread-id ...}
# plus whatever its own :plan-control-ack needs to answer it (an
# interaction token, a callback query id, a response_url). A press of a
# choice that says a line (controls.janet's press tokens) is no press here:
# the adapter turns it into a candidate carrying that line.
# Every press is answered to the presser alone.

(defn press-ack-plans
  "The plans that answer PRESS with TEXT (nil: only stop the spinner)."
  [host press &named text alert]
  (when-let [ack (get-in host [:platform :plan-control-ack])]
    (as-plans (ack press :text text :alert alert))))

(defn deliver-or-warn
  "Worker: run PLANS; one that fails is a warning naming WHAT. Whether they
  were delivered."
  [host plans what]
  (def [delivered _ err] (execute-delivery (or plans @[]) (host :executor)))
  (unless delivered (tasks/log (host :id) " " what ": " err))
  delivered)

(defn answer-press
  "Worker: answer PRESS with TEXT, to the presser alone."
  [host press text &named alert]
  (deliver-or-warn host (press-ack-plans host press :text text :alert alert)
                   (string "control ack for " (press :id) " failed")))

# ------------------------------------------------------------ Stop

(defn stop-pressed
  "The stop control: cancel SESSION-ID's active turn when USER-ID owns the
  lane or operates the room; the card says who, by USER-NAME. Runs on the
  thread the press arrived on: it makes no platform call."
  [host user-id session-id &opt user-name]
  (def lane (find-lane host session-id))
  (def who (if user-name (string "stopped by " user-name) "stopped from the room"))
  (cond
    (nil? lane) nil
    (not (or (= user-id (lane :owner-id)) (operator? host user-id)))
    (tasks/log (host :id) ": " user-id " may not stop " session-id)
    (nil? (lane :active-turn-id))
    # A turn still waiting on the line leaves it.
    (let [d (lane :digest)]
      (if (and d (= :queued (d :phase)))
        (let [book (host :book)]
          (put book :pending (filter |(not= session-id ($ :lane)) (book :pending)))
          (save-queued-asks host)
          (digest-note-terminal d :cancelled who (util/now-ms))
          (enqueue host session-id (fn [] (flush-card host lane))))
        (tasks/log (host :id) ": stop press found no active turn on " session-id)))
    (let [r (turn/cancel session-id (lane :active-turn-id))]
      (if (= "accepted" (r :status))
        (put lane :stop-detail who)
        (tasks/log (host :id) ": stop of " session-id " found no active turn")))))

# ------------------------------------------------------------ Raise limit

(defn raise-limit
  "Double HOST's turns at once, keep it in the config, and let the line
  through. What the operator who raised it is told."
  [host]
  (def was (host :max-concurrent-turns))
  (def limit (* 2 (max 1 was)))
  (def key ["channels" (host :id) "max_concurrent_turns"])
  # The live limit moves first: a refused config write still moves the line.
  (put host :max-concurrent-turns limit)
  (def refusal (try (do (config/set-in! key limit) nil) ([e] (refusal-text e))))
  (def admitted (claim-waiting (host :book) limit))
  (each ask admitted (admit-ask host ask))
  (unless (empty? admitted) (save-queued-asks host))
  (eachp [i ask] (get-in host [:book :pending])
    (when-let [lane (find-lane host (ask :lane))]
      (when-let [d (lane :digest)] (when (= :queued (d :phase)) (digest-note-queued d i)))))
  (string "Raised to " limit " turns at once (was " was ")"
          (if (empty? admitted) "" (string "; " (length admitted) " waiting ask" (if (= 1 (length admitted)) "" "s") " started"))
          ". "
          (if refusal
            (string "Until a restart only: the config was not written (" refusal ").")
            (string "Saved as " (string/join key ".") "."))))

(defn lift-pressed
  "Worker: a queued card's Raise limit press -- a room operator's raises the
  limit."
  [host press]
  (answer-press host press
                (if (operator? host (press :user-id))
                  (raise-limit host)
                  (let [n (host :max-concurrent-turns)]
                    (string "Only the room's operators can raise the limit (" n " turn" (if (= 1 n) "" "s")
                            " at once): ask one of them.")))))

# ------------------------------------------------------------ Close thread

(defn thread-running?
  "Whether a turn runs, or waits to, in the thread THREAD-ID."
  [host thread-id]
  (truthy? (find (fn [lane] (and (= thread-id (get-in lane [:target :thread-id]))
                                 (or (lane :active-turn-id)
                                     (and (lane :digest) (= :queued ((lane :digest) :phase))))))
                 (values (host :lanes)))))

(defn close-pressed
  "Worker: an answer's Close press -- the asker's (OWNER-ID) or a room
  operator's closes the thread the press came from: the press's :thread-id
  where threads live inside a chat (Telegram's topics), else its channel."
  [host press owner-id]
  (def platform (host :platform))
  (def user-id (press :user-id))
  (def thread (or (press :thread-id) (press :channel-id)))
  (def allowed (or (operator? host user-id) (and (not (empty? owner-id)) (= user-id owner-id))))
  (def plan (and (string? thread) (platform :plan-close-thread) ((platform :plan-close-thread) thread)))
  (def busy (and plan (thread-running? host thread)))
  (def refusal (cond (not allowed) "Only the person who asked or the room's operators can close this thread."
                     (nil? plan) (or (and (string? thread) (platform :close-refusal) ((platform :close-refusal) thread))
                                     "I can't close this thread.")
                     busy "A turn still runs here: close the thread once it has answered, or stop it first."))
  (def followup (and (not refusal) (platform :plan-control-followup)))
  (cond
    refusal (do (answer-press host press refusal) nil)
    (do
      (when followup (answer-press host press nil))
      (def [closed _ err] (execute-delivery (as-plans plan) (host :executor)))
      (def said (if closed (or (platform :closed-note) "Closed. Write in it to open it again.")
                  (string "This thread didn't close: " err)))
      # A refusal reaches someone: the presser, or failing that the thread.
      (unless (if followup
                (or closed (deliver-or-warn host (as-plans (followup press :text said))
                                            (string "close refusal for " (press :id) " failed")))
                (or (answer-press host press said) closed))
        (host-post host @{:channel-id (or (press :channel-id) thread) :thread-id thread} said :what "close refusal"))
      closed)))

# ------------------------------------------------------------ Ask for access

(def access-asked "[host id, user id] -> when that person last asked the room's operators." @{})

(defn access-pressed
  "Worker: a refusal's Ask for access press for COMMAND -- one request to
  the room's operators, carrying Make operator, at most once in ten
  minutes a person."
  [host press command]
  (def user-id (press :user-id))
  (def raw (press :user-name))
  (def name (if (and raw (not (empty? raw))) (string/slice raw 0 (code-point-offset raw 0 40)) "Someone"))
  (def key (string (host :id) " " user-id))
  (def last-asked (access-asked key))
  (def now (util/now-ms))
  (answer-press host press
                (cond
                  (operator? host user-id) "You're already one of this room's operators: run the command again."
                  (and last-asked (< (- now last-asked) 600000)) "Already asked: the room's operators have your request."
                  (do
                    (put access-asked key now)
                    (def [posted] (host-post host @{:channel-id (press :channel-id) :thread-id (press :thread-id)}
                                             (string "🔑 " name " asks to run /" command
                                                     ", which only this room's operators can run. Make them an operator to let them run every command.")
                                             :mentions (host :owners) :what "access request"
                                             :controls [[[(string "Make " name " an operator") (string "nck:grant:" user-id) :primary]]]))
                    (if posted
                      "Asked: the room's operators got your request, and can let you in with one press."
                      (do (put access-asked key nil) "The request did not post: ask an operator directly."))))))

(defn make-operator
  "Add USER-ID to HOST's operators, live and in the config. What the
  operator who pressed is told."
  [host user-id]
  (def key ["channels" (host :id) "owner"])
  (put host :owners @[;(host :owners) user-id])
  (def refusal (try (do (config/set-in! key (array/slice (host :owners))) nil) ([e] (refusal-text e))))
  (string "Made an operator (" (length (host :owners)) " now). "
          (if refusal
            (string "Until a restart only: the config was not written (" refusal ").")
            (string "Saved as " (string/join key ".") "."))))

(defn grant-pressed
  "Worker: an access request's Make operator press for USER-ID -- a room
  operator's makes them one and tells them in the room."
  [host press user-id]
  (def presser (press :user-id))
  (def grant (and (operator? host presser) (not (empty? user-id)) (not (operator? host user-id))))
  (answer-press host press (cond (not (operator? host presser)) "Only the room's operators can make someone an operator."
                                 (not grant) "Already one of this room's operators."
                                 (make-operator host user-id)))
  (when grant
    (host-post host @{:channel-id (press :channel-id) :thread-id (press :thread-id)}
               "you're now one of this room's operators: run the command again."
               :mentions [user-id] :what "access granted")))

# ------------------------------------------------------------ Details and Output

(defn pressed-card-details
  "What the card PRESS came from in SESSION-ID's room shows, [OWNER-ID
  DETAILS] -- a running turn's from its digest, a settled one's from what
  its card kept -- or nil once they are no longer held."
  [host press session-id]
  (def card-id (press :message-id))
  (def lane (find-lane host session-id))
  (def d (and lane (lane :digest)))
  (or (and d (= (string card-id) (string (d :status-id))) (index-of (d :phase) [:queued :running])
           [(lane :owner-id) (digest-details d (util/now-ms))])
      (and card-id
           (card-details ((get-in host [:platform :address-of])
                          @{:channel-id (press :channel-id) :thread-id (press :thread-id)} (string card-id))))))

(defn card-press-text
  "What a press on a card answers its presser: ANSWER called with the
  card's details, PRESSED -- or why not."
  [host press pressed answer]
  (def [owner details] (or pressed []))
  (cond (nil? details) "This card's steps are no longer held."
        (not (or (= (press :user-id) owner) (operator? host (press :user-id))))
        "Details are for the person who asked and the room's operators."
        (answer details)))

(defn details-pressed
  "Worker: a card's Details press, answered to the presser alone."
  [host press session-id]
  (deliver-or-warn host (press-ack-plans host press
                                         :text (card-press-text host press (pressed-card-details host press session-id)
                                                                |(details-text $ (host :text-limit))))
                   (string "details for " (press :id) " failed")))

(defn step-pressed
  "Worker: a step's Output press, PRESS-DATA its session id and number,
  answered to the presser alone with the end of what the step answered."
  [host press press-data]
  (def colon (last (string/find-all ":" press-data)))
  (def number (and colon (scan-number (string/slice press-data (inc colon)))))
  (deliver-or-warn host
                   (press-ack-plans host press
                                    :text (card-press-text
                                            host press (and colon (pressed-card-details host press (string/slice press-data 0 colon)))
                                            (fn [details]
                                              (if-let [step (and number (find |(= number ($ 4)) (details :steps)))]
                                                (step-text step (host :text-limit))
                                                "This step is no longer held."))))
                   (string "step output for " (press :id) " failed")))

# ------------------------------------------------------------ the press

(defn control-pressed
  "Adapter thread: one control PRESS, the normal form {:id :data :user-id
  :user-name :message-id :channel-id :thread-id}. Stop acts here, before
  the press is acknowledged: the room's escape from a running turn must
  not queue behind the delivery pool. Everything else is a worker's."
  [host press]
  (def data (press :data))
  (def user-id (press :user-id))
  (defn after [prefix] (and (string? data) (string/has-prefix? prefix data) (string/slice data (length prefix))))
  (when (and (string? user-id) (after "nck:stop:"))
    (stop-pressed host user-id (after "nck:stop:") (press :user-name)))
  (enqueue host nil
           (fn []
             (def session-id (after "nck:details:"))
             (def step (after step-press-prefix))
             (def asked (after "nck:access:"))
             (def closer (after "nck:close:"))
             (def granted (after "nck:grant:"))
             (cond
               (= data "nck:lift") (lift-pressed host press)
               asked (access-pressed host press asked)
               closer (close-pressed host press closer)
               granted (grant-pressed host press granted)
               session-id (details-pressed host press session-id)
               step (step-pressed host press step)
               # A choice whose press this home cannot read back arrives here,
               # never as its line: the card is older than the store.
               (deliver-or-warn host (if (or (after "nck:stop:") (= data "nck:page"))
                                       (press-ack-plans host press)
                                       (press-ack-plans host press :text "This button is out of date: run the command again."))
                                (string "control ack for " (press :id) " failed"))))))

(defn press-candidate
  "The candidate a press of a choice says (its press token's line), built
  from CANDIDATE, the adapter's normal form of the message the press came
  from, or nil when DATA is no choice's."
  [data candidate]
  (when-let [line (said-line data)]
    (def copy (table/clone candidate))
    (def source (table/clone (or (get candidate "source") @{})))
    (put source "press_data" data)
    (put source "pressed" true)
    (put source "addressed" true)
    (put copy "source" source)
    (put copy "text" line)
    copy))
