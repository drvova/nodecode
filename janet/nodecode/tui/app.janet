# app.janet -- the full-screen TUI's entry: attach to the organism, build
# the model and the program, wire the gateway lane and the slash fallback,
# run until the operator leaves.
#
# SPDX-License-Identifier: MIT
#
# The Janet counterpart of upstream's chat-model init (model.lisp nlt:init,
# run-frame-clock) and the client boot (src/client/client-boot.lisp):
# fibers stand in for threads -- one reads gateway frames, one ticks the
# frame clock (1/30 s; a tick that moves nothing paints nothing), the
# program's worker runs commands, and a slash command that waits on the
# gateway runs in a fiber of its own so the loop never blocks.
#
# The line-mode shell (shell.janet) stays the front end when there is no
# terminal or NODECODE_LINE_SHELL=1 (main.janet decides); a typed slash
# line the TUI's own table does not take runs through its handlers
# (shell/slash-command), its printed words shown in the composer status or,
# when long, as a notice in the transcript.

(import ../term/program)
(import ../term/message :as msg)
(import ../paths)
(import ../util)
(import ../shell)
(import ../channel-setup)
(import ../json)
(import ./images)
(import ./paint)
(import ./open-effect)
(import ./model :as m)
(import ./frame)
(import ./view)
(import ./mouse)
(import ./prompt-stash)
(import ./composer)
(import ./editor)
(import ../provider)
(import ./gateway :as gw)
(import ./commands)
(import ./models)
(import ./account-meter)
(import ./setup)
(import ./themes)
(import ./dialog)
(import ./gc-report)
(import ./channel-setup :as setup-panel)
(import ./home-commands)
(import ../client)
(import ../questions :as qs)

(def line-shell
  "The line-mode shell's entry (shell.janet's main): it rides this pack, so
  main reaches it here."
  shell/main)

(def frame-clock-seconds "The frame clock's period." (/ 1 30))

(def frame-rest-max-seconds
  "The longest the frame clock rests after a slow frame: a process stopped
  for an hour was not drawing for one."
  0.5)

(defn frame-clock
  "Call TICK every frame period while RUNNING? answers true.  The clock runs
  on the loop that draws, so it wakes late when a tick's frame took longer
  than a period; it then rests as long as it was late, so the keys that
  waited are taken and shown before the next frame of an arriving reply is
  drawn, whatever one costs."
  [running? tick]
  (while (running?)
    (def due (+ (os/clock :monotonic) frame-clock-seconds))
    (ev/sleep frame-clock-seconds)
    (ev/sleep (min frame-rest-max-seconds (max 0 (- (os/clock :monotonic) due))))
    (tick)))

(defn init
  "The model's first command: none; the lane's fibers start in `run`."
  [model]
  nil)

(defn- gateway-setup
  "/gateway setup [CHANNEL] in the TUI: the line-mode setup, its words shown
  as they come, each line typed into the composer its next reply while it
  runs (the model's :line-reader)."
  [prog ctx channel]
  (def lines (ev/chan 8))
  (put (prog :model) :line-reader lines)
  (defer (put (prog :model) :line-reader nil)
    (def show (fn [text] (program/send prog @{:type :slash-output :text (string text)})))
    (def read-line (fn [&opt seconds]
                     (if seconds (try (ev/with-deadline seconds (ev/take lines)) ([_] nil)) (ev/take lines))))
    (def last-line (channel-setup/run (channel-setup/new-setup (fn [method path body]
                                                                 (def r ((ctx :command) {"type" "admin" "op" "api" "args" [method path body]}))
                                                                 (client/admin-value r))
                                                               channel)
                                      show read-line))
    (when last-line (program/send prog @{:type :slash-output :text (last-line 0) :error-p (not (last-line 1))}))))

(defn- slash-fallback
  "Run LINE through the line shell's handlers in a fiber of its own, the
  words it prints sent back as a :slash-output message."
  [prog]
  (fn [model line]
    (def lane (model :client))
    [model
     (fn []
       (ev/go
         (fn []
           (def buf @"")
           (def ctx
             @{:session (fn [] (and lane (lane :session-id)))
               :set-session (fn [id replay] (program/send prog @{:type :session-switched :session-id id}))
               :out (fn [& xs] (each x xs (buffer/push buf (string x))))
               :command (fn [cmd] (if lane (gw/await-command lane cmd) @{"message" "not connected"}))
               :send (fn [cmd]
                       (def id (string "c-" (string/slice (string (math/random)) 2 12)))
                       (def ch (ev/chan 1))
                       (when lane (put (lane :awaiting) id ch) (gw/send-command lane (merge cmd {"command_id" id})))
                       id)
               :show-result (fn [id]
                              (when-let [ch (and lane (get (lane :awaiting) id))]
                                (ev/go (fn []
                                         (def r (try (ev/with-deadline 120 (ev/take ch)) ([_] nil)))
                                         (when r
                                           (program/send prog @{:type :slash-output :text (string (shell/result-text r))
                                                                :error-p (= "rejected" (r "status"))}))))))
               :running (fn [] ((prog :model) :turn-in-flight))
               :port (and lane (lane :port))
               :tree-rows (or (model :tree-rows) (let [v @[]] (put model :tree-rows v) v))})
           (put ctx :gateway-setup (fn [channel] (gateway-setup prog ctx channel)))
           (put ctx :questions (fn [] (or ((prog :model) :questions) [])))
           (put ctx :answer-question
                (fn [text]
                  (when-let [q (first (or ((prog :model) :questions) []))
                             choice (shell/question-choice q text)]
                    (when lane (gw/send-command lane (qs/answer-command q choice)))
                    (buffer/push buf (string "answered: " choice))
                    true)))
           (var failed false)
           (def r (try (do (set shell/plain-output true) (shell/slash-command ctx line))
                    # A refusal reads as a sentence, and the line goes back
                    # to fix (frame), as a refusal of the TUI's own does.
                    ([e] (set failed true)
                         (def t (string e))
                         (buffer/push buf (util/capitalized (util/unstopped (string/trim t))))
                         nil)))
           (if (= r :quit)
             (program/send prog @{:type :quit-request})
             (program/send prog @{:type :slash-output :text (string buf) :title line
                                  :error-p failed :line (when failed line)}))))
       nil)]))

(defn resume-target
  "The session the exit's `resume with' line names, MODEL's last state
  over SID with a draft KEPT or not: SID once something was said in it
  (or a draft waits there); left on an empty one, the last session with
  turns this run visited (a /new before quitting loses nothing); left on
  a fork never sent a prompt, which was never kept, the session it was
  forked from."
  [model sid kept]
  (def standby (model :standby-fork))
  (def unsent (and standby (= sid (standby "id"))))
  # A session nothing was said in is not listed (/sessions hides it).
  (def said (and (not unsent) (try (not (paint/home-screen? model)) ([_] true))))
  (cond unsent (or (standby "parent_id") (model :last-said))
        (or said kept) sid
        (model :last-said)))

(defn run
  "Run the full-screen TUI on STORE-PATH: SESSION resumes one, CONTINUE
  this folder's newest, FIRST-PROMPT lands in the composer, SETUP opens
  the setup walk on the first frame (as a first launch with no provider or
  no default model does).  FIRST-PROMPT, with IMAGES staged beside it, is
  sent once the session stands replayed, as if typed, unless edited first;
  TARGET pins the fresh session (--provider, --model, --effort).  PICK (a
  bare `resume') opens the session picker on the first frame, as a SESSION
  the organism holds no session under does, saying so.  Returns the exit
  code."
  [store-path &named session first-prompt continue setup images target pick]
  # No organism to talk to (a home that will not start): one line that
  # says so, not the stack of the call that found out.
  (def [lane proc notice refusal]
    (try (gw/attach store-path :session session :continue continue :target target)
      ([e] (eprint "nodecode: could not start in " (util/dirname store-path) ": " e) (os/exit 1))))
  (def model (m/make-model :session-id (lane :session-id) :client lane))
  # Known from here on, whatever becomes of the folder.
  (m/shell-folder)
  # Each message's update and each paint are the spans /gc attributes.
  (def prog (program/make-program model :init init
                                  :update (gc-report/timed (fn [_ m] (if (dictionary? m) (m :type) m)) frame/update)
                                  :view (gc-report/timed (fn [_] :paint) view/view)
                                  :log-path (paths/log-path)))
  (put model :program prog)
  (paint/play-mark-glow model :shine :launch true)
  (set m/slash-fallback (slash-fallback prog))
  (commands/put-handlers)
  (merge-into frame/chord-handlers {:help commands/open-help-dialog
                                    :history-dialog commands/open-prompt-history-dialog
                                    :sessions-dialog commands/open-sessions-dialog
                                    :cycle-effort models/cycle-effort})
  (try (themes/engage-theme)
    ([e] (composer/show-status model (string "theme: " e) :error-p true)))
  # The launch's prompt waits in the composer, its @FILE images staged as a
  # pasted picture is (their blocks already name them [Image #N]), until the
  # session stands (frame/send-launch-prompt).
  (when first-prompt
    (composer/attach-composer-prompt model first-prompt)
    (put model :pending-images (array ;(or images [])))
    (put model :launch-prompt @{:session-id (lane :session-id) :composer (editor/value (model :editor))})
    (composer/show-status model "The prompt sends once the organism answers; edit it to keep it here"))
  (when refusal (put model :launch-refusal refusal))
  (when notice (composer/show-status model notice))
  # A draft a quit left, in this session or another: back with its session.
  (try (prompt-stash/load-kept-drafts model (lane :session-id)) ([_] nil))
  (put model :target (try (provider/target) ([_] @{})))
  (def fibers @[])
  (def boot
    (fn []
      (gw/subscribe lane)
      # Ask the terminal how it takes a picture, its cell and its name.
      (program/send prog (images/probe-terminal))
      (array/push fibers (ev/go (fn [] (gw/read-loop lane (fn [message] (program/send prog message))))))
      (array/push fibers (ev/go (fn [] (frame-clock |(prog :running) |(program/send prog (msg/tick))))))
      # The session's own target, a pin of its own over the default, its
      # connection measured.
      (paint/refresh-target model)
      (commands/refresh-gateway-commands model)
      # The footer's nodecode.ai badge, read once the lane is up.
      (account-meter/refresh model)
      # A bare resume, or a SESSION-ID this home holds no session under: the
      # shell stands on a fresh session and the picker opens on what there is.
      (when (or pick (lane :missing))
        (program/send prog @{:type :off-loop :value nil
                             :then (fn [model _]
                                     (commands/open-sessions-dialog model)
                                     (when-let [gone (lane :missing)
                                                d (model :dialog)]
                                       (put d :title (string "No session " gone " in this home"))))}))
      (when (or setup (try (setup/setup-required?) ([_] false)))
        (program/send prog @{:type :off-loop :value nil :then (fn [model _] (setup/open-setup model))}))
      nil))
  (put prog :init (fn [_] boot))
  # main.janet exits the process once this returns: the watchdog's quit
  # deadline covers the lane's close and the rest of the way out.
  (put prog :exits-after-run true)
  # An open channel setup is left as Esc leaves it, while the lane stands.
  (defer (do (when-let [left (try (setup-panel/leave-at-quit (or (prog :model) model)) ([_] nil))] (print left))
           (each f fibers (try (ev/cancel f "stopped") ([_] nil)))
           (try ((get-in lane [:conn :close])) ([_] nil)))
    (program/run prog))
  # The draft left now, for the shell that opens its session next.
  (def kept (let [model (or (prog :model) model)]
               (try (prompt-stash/save-kept-drafts model (model :session-id)) ([_] nil))))
  # /profile's Enter: this shell again, in the home it picked.
  # The way back to the session left is said first: run-in-place does
  # not return.
  (def back (resume-target (or (prog :model) model) (lane :session-id) kept))
  (when back
    # In the words that open it from any shell: -p or NODECODE_HOME when
    # this is not the default home.
    (print "resume with: " (string/join (map util/shell-word (open-effect/shell-resume-argv back)) " "))
    # -c in this folder opens this session next.
    (try (gw/note-left-session! (m/shell-folder) back) ([_] nil)))
  (when kept (print "your draft is kept: it is back when the session opens again"))
  (when-let [name home-commands/relaunch-profile]
    (util/run-in-place [;(client/self) "-p" name]))
  0)
