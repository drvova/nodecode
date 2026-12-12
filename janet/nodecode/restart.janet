# restart.janet -- the one idle exit: a serving organism hands its home to
# the release `current' names, once no turn is in flight.
#
# SPDX-License-Identifier: MIT
#
# Upstream: gateway/gateway.lisp (RESTART-WAY, RESTART-WHEN-IDLE,
# EXIT-FOR-RESTART, *IDLE-POLL-SECONDS*) and client/client-session.lisp
# (SERVE-NEXT :RESTART, RUN-CURRENT-AGAIN).  Upstream takes what it can of a
# release live and restarts for the rest; a Janet release is one executable
# and nothing of it can go live, so every update an organism applies is
# such a restart.  A headless organism (`nodecode serve`, `gateway run`)
# restarts by itself; a shell's organism (started by a client, ending with
# it) runs the release at the shell's next launch, as upstream's does.
#
# Upstream execs `current' in its own place and has nothing to fall back
# on if the new build does not come up.  Here the organism, once idle:
#   stop      quiesces its cells, stops the update poller, closes its
#             listener and every connection, closes the store and lets
#             its lock go -- its .owner saying it hands over, so no client
#             starts an organism of its own in the gap;
#   spawn     runs `current' as `serve --store PATH' with this process's
#             stdio and environment; the successor binds the port this
#             store's gateway had last (main.janet), so a client -- the web
#             page's socket among them -- finds it where it was;
#   verify    waits for the successor to hold the store, publish its port
#             and answer the release route, with the operator's token, as
#             the release it was asked to be;
#   exit      and this process ends.
# A successor that dies, or does not answer within handover-seconds, is
# stopped; `current' is pointed back at the release this process runs, and
# this process runs its own executable again in its place (exec: same pid,
# same stdio; on Windows, which has no exec, a successor on the same stdio
# and console, this process gone -- util/run-in-place), which records the rollback and leaves the release be until
# it is asked for again.  What survives is what a launch reads: the store
# (sessions, turns, history), the layer, the cells and their state, the
# generations, the config and the token; snapshots do not carry across
# builds (freeze.janet's build stamp), so the successor boots the folder.

(import ./util)
(import ./json)
(import ./paths)
(import ./store)
(import ./organism)
(import ./tasks)
(import ./turn)
(import ./exec)
(import ./cells)
(import ./gateway)
(import ./usage)
(import ./client)
(import ./update)
(import ./side)
(import ./config)

(def idle-poll-seconds
  "How often a restart waiting for an idle moment asks whether a turn is in
  flight; also its first wait, so the answer that asked for it is out before
  the organism goes."
  5)

(def handover-seconds
  "How long the successor has to hold the store and answer before it is
  stopped and this release serves again."
  60)

(def state
  "What this process serves (main.janet's serve says it), and the one wait
  for an idle moment."
  @{:serving nil :wait nil :reason nil :stop-reason nil})

(defn serving!
  "Say that this process serves STORE-PATH headless: AUTO-EXIT when a
  client started it and it ends with its clients (a shell's organism)."
  [store-path &named auto-exit]
  (put state :serving @{:store-path store-path :auto-exit auto-exit}))

(defn current-binary
  "The executable `current' names in the installer's layout this process
  runs from, or nil."
  []
  (when-let [root (update/installed-release-root)]
    (def exe (util/path-join root "current" update/exe-name))
    (when (util/file? exe) exe)))

(defn restart-way
  "How this organism starts again on `current' with no operator to reopen
  it: :exec when it serves headless from an installed layout, nil for a
  shell's organism (that shell's next launch runs the release) and for a
  build no installer laid out."
  []
  (when-let [s (state :serving)]
    (when (and (not (s :auto-exit)) (current-binary)) :exec)))

(defn busy
  "Why this organism is not idle -- a turn runs or waits in a queue, or a
  background eval runs -- or nil."
  []
  (cond
    (some |(or (turn/running-turn $) (not (empty? (or (turn/queued-turns $) [])))) (keys turn/runtime))
    "a turn is in flight"
    (some |(= :running ($ :status)) (exec/list-evals))
    "a background eval runs"))

# ------------------------------------------------- what a boot picks up
# Upstream: gateway.lisp (NOTE-RUN, NOTE-STOPPED, BACK-NOTE, NOTE-BACK,
# START-GATEWAY-RECOVERY).  A restart -- an update's, a crash, a stop --
# cuts off the turns it ran; the boot after picks them up (turn.janet's
# recovery), and each is told at the round it resumes at that it is back
# and how long it was away, read off the gateway's `run' stamp: when it
# started, and -- written at a clean stop -- when it stopped and why.  A
# stamp with no stop is a run that died; no stamp is a home's first boot,
# which has nothing to come back from.

(defn note-run
  "Make STAMP (started, stopped, why) the gateway's `run' stamp."
  [stamp]
  (when-let [st (organism/state :store)]
    (store/state-put st "gateway" "run" stamp)))

(defn note-stopped
  "Keep when and why this gateway stops in its `run' stamp, for the next
  boot: WHY \"quit\" for a shell's organism its shell left, \"an update\"
  or \"a restart\" for those, nil for anything else."
  [&opt why]
  (when-let [st (organism/state :store)]
    (def run (store/state-get st "gateway" "run"))
    (note-run (merge @{"started" (when (dictionary? run) (run "started")) "stopped" (os/time)}
                     (if why {"why" why} {})))))

(defn back-note
  "What a boot has to tell, from RUN -- the `run' stamp the gateway before
  it left, nil at a home's first boot -- and TURNS, how many turns it picks
  up; nil when it has nothing to tell."
  [run turns &opt now]
  (default now (os/time))
  (when (dictionary? run)
    (def stopped (let [v (run "stopped")] (when (number? v) v)))
    (def why (let [v (run "why")] (when (string? v) v)))
    (def gone (when (and stopped (pos? (- now stopped))) (turn/duration-text (- now stopped) :coarse true)))
    (string "nodecode is running again"
            (if gone (string " after " gone " away") "")
            (if (and why (not= why "quit")) (string ": it restarted for " why) "")
            "."
            (case turns
              0 ""
              1 " It picks up the turn the stop cut off."
              (string " It picks up " turns " turns the stop cut off.")))))

(defn note-back
  "This boot's note, from the `run' stamp the gateway before it left and
  RESUMABLE, the turns it picks up: => [NOTE TOLD], NOTE what the boot has
  to tell (nil at a home's first boot) and TOLD turn id -> what each turn
  picked up is told at its next round. This boot's own stamp replaces the
  one it read. The note carries nothing the organism keeps -- no memory,
  skill or session title: the words the model writes of it are posted in
  every channel's home room, where others read them (say-note); a turn
  picked up knows its own work."
  [resumable]
  (def st (organism/store))
  (def run (store/state-get st "gateway" "run"))
  (note-run @{"started" (os/time)})
  (def note (back-note run (length resumable)))
  [note
   (tabseq [entry :in resumable :when note]
     (entry :turn-id)
     (string "A restart cut this turn off, and it resumes where it stopped. " note
             " Open your next message with one short sentence telling the user you are back and what you were doing, then carry on."))])

# --------------------------------------------------- the note it says
# Upstream: gateway.lisp (SAY-NOTE, ORGANISM-NOTE, +NOTE-INSTRUCTION+, the
# `welcome' section).  A boot briefs the user that it is back, in the
# model's words: the note -- how long it was gone, why, the turns it picks
# up, a release it runs for the first time -- goes to the model in one side
# call, and what it writes is said as an organism.note: a row on every
# shell whose chat has begun and on one that attaches while it is fresh,
# and a post in each channel host's home room.

(def note-instruction
  "The side call's whole instruction for a note the organism says (say-note).
  Its words are posted in shared channel rooms, so it says what the note
  says and nothing the organism keeps."
  "You are nodecode, the user's agent. The message is a note your own runtime wrote about you: that you are running again after a stop, how long you were gone and whether an update restarted you, maybe a release you now run and what changed in it, or how many turns the stop cut off that you pick up. What you write is posted where other people read it, a channel's shared room among them. Brief the user, in your own words and as yourself, that you are back: one or two short sentences. It always carries humor: one dry, warm, wry line -- about being back or the time away -- never at the user's expense; a brief with no joke in it is not done. It is a brief, not a pitch: never offer, ask or suggest to continue, resume, pick up where you left off or carry anything on, and end without a question. Never claim work is running or left running. Never say why or how you stopped -- a quit, a kill, a crash, a service, from outside or from within: only that you are back. Say how long you were gone only broadly -- a moment, a few minutes, a while, overnight -- never an exact figure. Say that you were updated only when the note says so, never with a version number. Of a list of changes, name the few that matter to a user, each one meaning exactly what its line says: never turn one around. Plain text; no greeting, heading or emoji. Do not copy the note's sentences, and add nothing it does not say.")

(defn welcome-note?
  "Whether the organism says its note (say-note): config.jsonc's
  `welcome.note', on unless it says false."
  []
  (not= false (config/get-in ["welcome" "note"])))

(defn say-note
  "Hand NOTE -- what the organism has to tell about itself -- to the model,
  and say the words it writes as an organism.note to every attached client
  (the channel hosts post it in their home rooms). => the words, or nil:
  NOTE empty, the operator's `welcome.note' off, or no model answered."
  [note]
  (def words (when (and (string? note) (not (util/blank? note)) (welcome-note?))
               (try (let [w (side/complete note-instruction note :purpose "note" :max-tokens 1024)]
                      (when (string? w) (string/trim w)))
                 ([e] (tasks/log "the organism's note went unsaid: " e) nil))))
  (when (and words (not (empty? words)))
    (put organism/state :note [words (os/time)])
    (organism/publish @{"type" "organism.note" "text" words})
    words))

(defn pick-up
  "Dispatch the turns this boot found cut off (boot.janet held them): each
  told of it at its first round. The note the boot has to tell -- how it
  came back, and RELEASE, the note on a release it runs for the first time
  -- is said behind them, on a fiber of its own. => the turn ids resumed."
  [&opt release]
  (def resumable (or (organism/state :resumable) @[]))
  (put organism/state :resumable nil)
  (def [back notes] (try (note-back resumable) ([e] (tasks/log "restart: the note went unwritten: " e) [nil @{}])))
  (def ids (turn/start-recovery resumable notes))
  (unless (empty? ids) (tasks/log "restart: picked up " (length ids) " turn(s) a stop cut off: " (string/join ids " ")))
  (def note (string/join (filter |(and (string? $) (not (util/blank? $))) [back release]) "\n\n"))
  (unless (empty? note) (tasks/spawn "boot-note" (fn [] (say-note note))))
  ids)

# ------------------------------------------------------------- the handover

(defn- mark-handover
  "Say in the store's .owner that this process hands the home over to TO."
  [path to]
  (util/write-atomic (store/owner-path path)
                     (string (json/encode {"pid" (os/getpid) "handover" to}) "\n")))

(defn- let-go
  "Stop serving PATH: cells, poller, listener, connections, usage, store,
  lock; the .owner says the handover to TO. The `run' stamp says why."
  [path to]
  (try (note-stopped (or (state :stop-reason) "a restart")) ([e] (tasks/log "restart: run stamp: " e)))
  (try (update/stop-update-poller) ([e] (tasks/log "restart: update poller: " e)))
  (try (cells/quiesce!) ([e] (tasks/log "restart: cells: " e)))
  (try (gateway/stop) ([e] (tasks/log "restart: gateway: " e)))
  (try (usage/detach) ([e] (tasks/log "restart: usage: " e)))
  (when-let [st (organism/state :store)]
    (try (store/close st) ([e] (tasks/log "restart: store: " e)))
    (put organism/state :store nil))
  (mark-handover path to)
  (store/release path))

(defn- successor-answers
  "The release label the organism serving PATH answers as, when process PID
  holds the store and publishes its port; else nil."
  [path pid]
  (def owner (store/read-owner path))
  (when (and (dictionary? owner) (= pid (owner "pid")) (owner "port") (store/owned-elsewhere? path))
    (def [status body] (try (client/http-get (owner "port") "/api/gateway/release") ([_] [0 nil])))
    (when (and (= 200 status) (dictionary? body)) (body "label"))))

(defn- stop-successor
  "End PROC unless it ended (EXITED): TERM, and KILL five seconds on."
  [proc died exited]
  (unless exited
    (try (os/proc-kill proc false :term) ([_] nil))
    (try (ev/with-deadline 5 (ev/take died))
      ([_] (try (os/proc-kill proc false :kill) ([_] nil))
        (try (ev/with-deadline 5 (ev/take died)) ([_] nil))))))

(defn- serve-again
  "The successor did not take over: `current' back on FROM, and this
  process's own executable run again in its place, told why (after-boot
  records it)."
  [path from to why]
  (def deadline (+ (util/monotonic) 10))
  (while (and (store/owned-elsewhere? path) (< (util/monotonic) deadline)) (ev/sleep 0.1))
  (mark-handover path from)
  (try (update/link-release from) ([e] (tasks/log "restart: current stays on " to ": " (update/refusal-text e))))
  (tasks/log "restart: " to " did not take over (" why "); running " from " again in place")
  (flush) (eflush)
  (def env (merge (os/environ)
                  {"NODECODE_HOME" (paths/home)
                   "NODECODE_RESTART_ROLLBACK" (json/encode {"from" from "to" to "why" why})}))
  (def self (client/self))
  (def e (util/run-in-place [;self "serve" "--store" path] env))
  # Still here: the kernel refused the exec.
  (tasks/log "restart refused: exec " (first self) ": " e)
  (os/exit 1))

(defn handover
  "Hand this home to release TO: let the store go, run `current' serving
  it, and end once it answers as TO; serve again on this release when it
  does not. Never returns."
  [to]
  (def path (get-in state [:serving :store-path]))
  (def from (update/effective-label))
  (def exe (current-binary))
  (put state :stop-reason (or (state :reason) "an update"))
  (tasks/log "restart: " to " runs now; handing this home to " exe)
  (let-go path to)
  (def env (merge (os/environ) {"NODECODE_HOME" (paths/home)}))
  # Detached (:d): this process's exit must not take its successor along.
  (def [ok proc] (try [true (os/spawn [exe "serve" "--store" path] :pde env)] ([e] [false e])))
  (unless ok (serve-again path from to (string "it would not start: " proc)))
  (def died (ev/chan 1))
  (ev/go (fn [] (ev/give died (try (os/proc-wait proc) ([_] -1)))))
  (def deadline (+ (util/monotonic) handover-seconds))
  (var why nil)
  (var label nil)
  (var exited false)
  (while (and (nil? why) (nil? label))
    (cond
      (pos? (ev/count died)) (do (set exited true)
                               (set why (string "it exited with code " (ev/take died) " before it served")))
      (>= (util/monotonic) deadline) (set why (string "it did not answer within " handover-seconds " s"))
      (let [l (successor-answers path (proc :pid))]
        (cond (nil? l) (ev/sleep 0.1)
              (= l to) (set label l)
              (set why (string "it answers as " l))))))
  (when why
    (stop-successor proc died exited)
    (serve-again path from to why))
  (tasks/log "restart: " to " serves this home as pid " (proc :pid) " on 127.0.0.1:"
             (get (store/read-owner path) "port") "; pid " (os/getpid) " ends")
  (flush) (eflush)
  (os/exit 0))

(defn run-again
  "Start this organism again on its own build, with config.jsonc as it is
  now (POST /api/gateway/restart): let the store go as a handover does, then
  run this executable's `serve --store PATH' in this process's place (exec:
  same pid, same stdio), a shell's organism still ending with its clients.
  Never returns."
  []
  (def serving (state :serving))
  (def path (serving :store-path))
  (def own (update/effective-label))
  (put state :stop-reason (or (state :reason) "a restart"))
  (tasks/log "restart: pid " (os/getpid) " lets " path " go and runs itself again")
  (let-go path own)
  (flush) (eflush)
  (def env (merge (os/environ) {"NODECODE_HOME" (paths/home)}
                  (if (serving :auto-exit) {"NODECODE_AUTO_EXIT" "1"} {})))
  (def self (client/self))
  (def e (util/run-in-place [;self "serve" "--store" path] env))
  (tasks/log "restart refused: exec " (first self) ": " e)
  (os/exit 1))

(defn run-again-when-idle
  "run-again once no turn is in flight (busy), on the one idle wait: a
  restart already waiting is the one this rides. => the wait."
  []
  (unless (and (state :wait) (= :running ((state :wait) :status)))
    (put state :reason "a restart")
    (put state :wait
         (tasks/spawn "restart-wait"
                      (fn []
                        (forever
                          (ev/sleep idle-poll-seconds)
                          (unless (busy) (break)))
                        (run-again)))))
  (state :wait))

(defn restart-when-idle
  "Hand this home to release TO once no turn is in flight, REASON why: one
  wait at a time, and a later request rides the same one. => the wait."
  [to &named reason]
  (unless (and (state :wait) (= :running ((state :wait) :status)))
    (put state :reason (or reason "an update"))
    (put state :wait
         (tasks/spawn "restart-wait"
                      (fn []
                        (forever
                          (ev/sleep idle-poll-seconds)
                          (unless (busy) (break)))
                        (handover to)))))
  (state :wait))

(defn after-boot
  "The boot of an organism a failed handover ran again: the rollback
  recorded as an organism.upgraded fact, said as the update's standing
  note, and the release it did not take left be until asked for again."
  []
  (when-let [text (os/getenv "NODECODE_RESTART_ROLLBACK")]
    (os/setenv "NODECODE_RESTART_ROLLBACK" nil)
    (def j (try (json/decode text) ([_] nil)))
    (when (dictionary? j)
      (def {"from" from "to" to "why" why} j)
      (def line (string to " did not take over: " why "; " (update/release-name from)
                        " serves again and `current' names it"))
      (try (store/append (organism/store) nil "organism.upgraded"
                         @{"from" to "to" from "mode" "rollback" "line" line "held" @[(string "successor — " why)]})
        ([e] (tasks/log "restart: " e)))
      (put update/state :refused to)
      (put update/state :refused-text line)
      (update/update-note :warning line)
      (tasks/log "restart: " line))))

# The update's seam: what it asks once it has linked a release.
(put update/state :restart-way restart-way)
(put update/state :restart-when-idle restart-when-idle)
