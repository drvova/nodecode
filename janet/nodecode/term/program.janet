# program.janet -- the loop: one model, its messages, its frames.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/program.lisp (rewritten from cl-tuition's program.lisp)
# to Janet's event loop.  Upstream runs three threads and a mailbox; here
# they are fibers on one loop: the loop fiber drains the mailbox, folds
# every message into the model through UPDATE, hands the commands to the
# worker and paints the newest model at a bounded frame rate; the input
# fiber decodes the tty into messages; the worker fiber runs commands in
# order (the single-writer discipline); anything may `send`.
#
# A size fiber measures the terminal every `size-poll-seconds`, as
# upstream's Windows path measures its console (every tenth of a second
# there, as upstream's); SIGWINCH, where there is one, only tells it that a
# size it has already seen was given again.  On Windows the
# tty is the console (terminal.janet): read and written through
# `terminal/tty-read` and `terminal/tty-write`, and there is no suspend.  SIGTSTP asks the loop to suspend and SIGHUP hangs up, both by a
# message: a handler never touches the terminal.
#
# The terminal can be lent out (`hand-over`): to the shell for a suspend,
# to the person's editor for Ctrl+G.  Every mode is undone, raw mode left,
# and the input fiber held off the tty -- Janet's os/execute waits on the
# event loop, so an input fiber left reading would take the editor's keys
# -- until the borrower is done; then the modes come back and the next
# frame paints whole.
#
# The force-quit watchdog (term/watchdog.janet) runs on an OS thread of
# its own beside the loop: it is the terminal's reader, the input fiber
# taking its chunks through a relay fiber, and the loop acknowledges each
# chunk once a fold has run after it.  A quit arms it (`arm-quit`); a
# double Ctrl+C the loop never acknowledges arms it too; either way the
# process is gone within its window, the terminal handed back.
#
# The model protocol is three functions a program is made with: INIT
# (model -> command or nil), UPDATE (model msg -> [model command quiet];
# QUIET true says the fold changed nothing a frame would show) and VIEW
# (model -> view-state).  A fourth, JOIN, may fold keys typed faster than
# they are read (a paste with no paste marks) as one.

(import ../mailbox)
(import ../util)
(import ../sys)
(import ./message :as msg)
(import ./input)
(import ./terminal)
(import ./render)
(import ./watchdog)
(import ./console-events)

(def frame-period-seconds
  "Maximum physical terminal paint rate: 120 frames a second."
  (/ 1 120))

(def size-poll-seconds
  "How often the terminal's size is measured: a tenth of a second on
  Windows, as upstream's input loop measures its console."
  (if (= :windows (os/which)) 0.1 0.25))

(def- sigstop
  "SIGSTOP's number: 19 on Linux, 17 on macOS and the BSDs.  Suspend sends
  it to this process (sys/pid-signal) rather than starting kill(1)."
  (if (= :linux (os/which)) 19 17))

(def hang-up-grace-seconds
  "How long a program whose terminal hung up folds what it had queued
  before it stops ahead of the rest."
  1)

(def repeat-report-seconds
  "How long an error caught again at the same place is counted rather than
  reported again."
  60)

(defn make-program
  "A program over MODEL with the protocol functions INIT, UPDATE and VIEW.
  JOIN, when given, is (fn [model messages i]) -> [message n], the one
  message UPDATE may take for the N at I, or nil to fold them each.
  ERRORS, when given, is (fn [where err fiber]) called with every error a
  fold, a paint or a command raises; by default they go to LOG-PATH."
  [model &named init update view join errors log-path]
  @{:model model :init (or init (fn [_] nil)) :update update :view view :join join
    :renderer (render/make-renderer) :mailbox (mailbox/new) :commands (mailbox/new)
    :running false :hung-up false :tty nil :log-path log-path :errors errors
    :reported @{}})

(defn send
  "Post MSG to PROGRAM's loop; dropped while the program is not running."
  [program m]
  (when (program :running)
    (mailbox/post! (program :mailbox) m)
    m))

(defn report-error
  "The debug-only error report, kept out of the frame: the error and its
  stack in the program's log.  The same error at the same place again within
  `repeat-report-seconds` is counted, not reported."
  [program where err &opt fiber]
  (if-let [f (program :errors)]
    (try (f where err fiber) ([_] nil))
    (try
      (do
        (def key (string where ":" err))
        (def now (os/clock :monotonic))
        (def seen (get-in program [:reported key]))
        (if (and seen (< (- now (seen 0)) repeat-report-seconds))
          (put seen 1 (inc (seen 1)))
          (do
            (put-in program [:reported key] @[now 0])
            (when-let [path (program :log-path)]
              (with [f (file/open path :ab)]
                (file/write f (string "terminal core caught error at " where ": " err "\n"))
                (when fiber (with-dyns [:err f] (debug/stacktrace fiber err "  ")))
                (when (and seen (pos? (seen 1)))
                  (file/write f (string "  (it came back " (seen 1) " times since its last report)\n"))))))))
      ([_] nil))))

(defn- kitty-images? [program]
  (truthy? (find |(= :kitty (get-in $ [:image :protocol])) (get-in program [:renderer :last-images] []))))

(defn arm-quit
  "PROGRAM is quitting: from here the watchdog, when one runs, sees the
  process gone within its window, the last frame's modes undone."
  [program]
  (when-let [g (program :guard)]
    (watchdog/arm-quit g (terminal/exit-sequence (get-in program [:renderer :last-view]) (kitty-images? program)))))

(defn hang-up
  "PROGRAM's terminal is gone: quit, and stop ahead of everything still
  queued once GRACE seconds have passed (at once when GRACE is 0)."
  [program &opt grace]
  (default grace 0)
  (arm-quit program)
  (defn stop [] (put program :hung-up true) (put program :running false))
  (when (zero? grace) (stop))
  (mailbox/post! (program :mailbox) (msg/quit))
  (when (pos? grace) (ev/spawn (ev/sleep grace) (stop)))
  true)

(defn- flush-out
  "Write what OUT holds to the terminal."
  [program out]
  (when (and (pos? (length out)) (program :tty))
    (try (terminal/tty-write (program :tty) out)
      ([_] (hang-up program)))
    (buffer/clear out)))

(defn run-command
  "Queue CMD for the worker: a function, or a list of them.  A quit command
  goes straight to the loop so a busy worker cannot hold up exit."
  [program cmd]
  (cond (indexed? cmd) (each c cmd (run-command program c))
        (and (function? cmd) (msg/immediate? cmd))
        (ev/go (fn []
                 (def f (fiber/new cmd :ei))
                 (def r (resume f))
                 (if (= :error (fiber/status f))
                   (report-error program :command r f)
                   (when (dictionary? r) (send program r)))))
        (function? cmd) (mailbox/post! (program :commands) cmd)))

(defn- worker [program]
  (forever
    (def cmd (mailbox/take! (program :commands)))
    (when (or (nil? cmd) (= cmd :stop)) (break))
    (def f (fiber/new cmd :ei))
    (def r (resume f))
    (if (= :error (fiber/status f))
      (report-error program :command r f)
      (when (dictionary? r) (send program r)))))

(defn coalesce-wheel
  "Consecutive wheel messages in one direction folded into the first, its
  :count the number folded."
  [messages]
  (def result @[])
  (var previous nil)
  (each m messages
    (if (and previous (msg/is? m :mouse) (= :wheel (m :kind)) (= (m :direction) (previous :direction)))
      (put previous :count (inc (previous :count)))
      (do (array/push result m)
        (set previous (and (msg/is? m :mouse) (= :wheel (m :kind)) m)))))
  result)

(defn paint
  "Paint PROGRAM's newest model."
  [program]
  (def out @"")
  (def f (fiber/new (fn [] (render/render (program :renderer) ((program :view) (program :model)) out)) :ei))
  (def r (resume f))
  (if (= :error (fiber/status f))
    (report-error program :paint r f)
    (flush-out program out)))

(defn resize
  "Measure the terminal, size the renderer to it, and tell the model."
  [program]
  (def [w h] (terminal/terminal-size))
  (render/resize (program :renderer) w h)
  (send program (msg/window-size w h))
  [w h])

(defn- undo-view-modes [program]
  (def out @"")
  (when-let [vs (get-in program [:renderer :last-view])]
    (terminal/undo-view-modes out vs (kitty-images? program)))
  (flush-out program out))

(defn- hold-input
  "Wait out a hand-over, when one holds the input fiber (`hand-over`)."
  [program]
  (when-let [hold (program :input-hold)] (ev/take hold)))

(defn hand-over
  "Lend PROGRAM's terminal to THUNK and answer what it answers: the view's
  modes and the session's undone, raw mode left and the input fiber held
  off the tty while THUNK runs, so what it starts (a stopped process, an
  editor) has the terminal as a shell would; then raw mode and the modes
  back, the input let go and the renderer forgotten, so the next frame
  paints whole.  An error in THUNK, or in giving the terminal back, is
  reported and the rest of the way back still walked.  PROGRAM's :raw-mode,
  when set, is [enter exit] standing in for the terminal's (a test's)."
  [program thunk]
  (def [enter-raw exit-raw] (or (program :raw-mode) [terminal/enter-raw-mode terminal/exit-raw-mode]))
  (def hold (ev/chan 1))
  (put program :input-hold hold)
  # The watchdog's reader lets go of the tty too, so the keys are the
  # borrower's.
  (when-let [g (program :guard)] (watchdog/pause g))
  # A read already waiting on the tty is called off; the fiber then waits
  # out the hold before it reads again.  First, as the writes below wait
  # on the loop.
  (when-let [f (program :input-fiber)]
    (when (index-of (fiber/status f) [:pending :suspended]) (ev/cancel f :hand-over)))
  (undo-view-modes program)
  (def out @"")
  (terminal/exit-modes out)
  (flush-out program out)
  (try (exit-raw) ([e f] (report-error program :hand-over e f)))
  (def result (try (thunk) ([e f] (report-error program :hand-over e f) nil)))
  (try (enter-raw) ([e f] (report-error program :hand-over e f)))
  (terminal/enter-modes out)
  (flush-out program out)
  (when-let [g (program :guard)] (watchdog/resume g))
  (put program :input-hold nil)
  (ev/give hold true)
  (render/forget (program :renderer))
  (resize program)
  result)

(defn handle-messages
  "Fold MESSAGES into the model and queue the commands they answer.  A quit
  message stops the program; :suspend hands the terminal back and stops the
  process until SIGCONT; a hand-over message lends the terminal to its
  thunk (`hand-over`) and sends on the message the thunk answers; a
  terminal-io message runs its thunk with the output buffer; a window-size message resizes the renderer before the
  model sees it.  A fold that fails costs its own message: it is reported
  and the batch goes on.  Answers whether a frame is owed."
  [program messages]
  (var updated false)
  (def commands @[])
  (def messages (coalesce-wheel messages))
  (var i 0)
  (while (< i (length messages))
    (def [m n] (or (when-let [join (program :join)] (join (program :model) messages i)) [(messages i) 1]))
    (+= i n)
    (cond
      (program :hung-up) (break)
      (msg/is? m :quit) (do (arm-quit program) (put program :running false) (break))
      (= m :suspend)
      (do (hand-over program (fn [] (unless (= :windows (os/which))
                                      (sys/pid-signal (os/getpid) sigstop))))
        (set updated true))
      (msg/is? m :hand-over)
      (let [r (hand-over program (m :thunk))]
        (when (dictionary? r) (send program r))
        (set updated true))
      (msg/is? m :repaint) (do (render/repaint (program :renderer)) (set updated true))
      (msg/is? m :terminal-io)
      (let [out @""]
        (def f (fiber/new (fn [] ((m :thunk) out)) :ei))
        (def r (resume f))
        (when (= :error (fiber/status f)) (report-error program :terminal-io r f))
        (flush-out program out))
      (do
        (when (msg/is? m :window-size)
          (render/resize (program :renderer) (m :width) (m :height)))
        (def f (fiber/new (fn [] ((program :update) (program :model) m)) :ei))
        (def r (resume f))
        (if (= :error (fiber/status f))
          (do (report-error program :event-loop r f) (set updated true))
          (let [[model cmd quiet] r]
            (put program :model model)
            (unless quiet (set updated true))
            (when cmd (array/push commands cmd)))))))
  (run-command program commands)
  updated)

(defn- drain [program timeout]
  "Every message posted so far; waits up to TIMEOUT seconds (forever when
  nil) for the first."
  (def mb (program :mailbox))
  (when (and (zero? (mailbox/depth mb)) (or (nil? timeout) (pos? timeout)))
    (if timeout
      (try (ev/with-deadline timeout (ev/take (mb :wake))) ([_] nil))
      (ev/take (mb :wake))))
  (def items (array/slice (mb :items)))
  (array/clear (mb :items))
  items)

(defn event-loop
  "Drain and handle messages until the program stops, painting the newest
  model at most once a frame period."
  [program]
  (var last-painted nil)
  (var pending false)
  (while (program :running)
    (def timeout (cond (not pending) 1
                       (nil? last-painted) 0
                       (max 0 (- (+ last-painted frame-period-seconds) (os/clock :monotonic)))))
    (def messages (drain program timeout))
    (when (and (not (empty? messages)) (handle-messages program messages))
      (set pending true))
    # The heartbeat: every chunk the input fiber decoded has been folded.
    (when-let [g (program :guard)
               serial (program :input-serial)]
      (unless (= serial (program :acked-serial))
        (put program :acked-serial serial)
        (watchdog/ack g serial)))
    (when (and pending (program :running) (not (program :hung-up))
               (or (nil? last-painted) (>= (- (os/clock :monotonic) last-painted) frame-period-seconds)))
      (set pending false)
      (paint program)
      (set last-painted (os/clock :monotonic)))))

(defn- guard-read
  "Under the watchdog, the input fiber's read: the next chunk its relay
  holds, pushed onto BUF; nil at the end; an error past TIMEOUT seconds."
  [program buf &opt timeout]
  (def ch (program :input-chan))
  (def item (if timeout (ev/with-deadline timeout (ev/take ch)) (ev/take ch)))
  (unless (= item :ended)
    (put program :input-taken (item 0))
    (buffer/push buf (item 1))))

(defn relay
  "Carry the watchdog thread's chunks to the input fiber's channel."
  [program]
  (def g (program :guard))
  (forever
    (def item (watchdog/take-chunk g))
    (ev/give (program :input-chan) item)
    (when (= item :ended) (break))))

(defn input-loop
  "Decode the tty into messages until the program stops or the tty ends:
  the watchdog's chunks when it runs, the tty itself otherwise."
  [program]
  (def tty (program :tty))
  (def read (if (program :guard)
              (fn [buf &opt timeout] (guard-read program buf timeout))
              (fn [buf &opt timeout] (terminal/tty-read tty 4096 buf timeout))))
  (def src (input/source ""))
  (put src :more (fn [gap]
                   (def before (length (src :buf)))
                   (def r (try (read (src :buf) gap)
                            ([e] (when (= e :hand-over) (hold-input program)) :timeout)))
                   (when (nil? r) (put src :ended true))
                   (> (length (src :buf)) before)))
  (while (and (program :running) (not (src :ended)))
    (input/compact! src)
    # A read a hand-over calls off is no end: the bytes it took, if any,
    # are in the buffer, and reading goes on once the terminal is back.
    (def r (try (read (src :buf))
             ([e] (when (= e :hand-over) (hold-input program) :held))))
    (if (nil? r)
      (put src :ended true)
      (do
        (forever
          (def m (input/read-key src :ended))
          (cond (= m :ended) (break)
                (nil? m) (when (>= (src :pos) (length (src :buf))) (break))
                (send program m)))
        (put program :input-serial (program :input-taken)))))
  (when (program :running) (hang-up program hang-up-grace-seconds)))

(defn size-loop
  "Tell PROGRAM each new size of the terminal until it stops.  A window made
  smaller and back between two looks has the size it had, but the terminal
  cut what it showed: the frame is painted again whole."
  [program]
  (var resizes (terminal/terminal-resizes))
  (var size [(get-in program [:renderer :width]) (get-in program [:renderer :height])])
  (while (program :running)
    (ev/sleep size-poll-seconds)
    (when (program :running)
      (def now (try (terminal/terminal-size) ([_] size)))
      (def given (terminal/terminal-resizes))
      (cond (not (deep= now size)) (send program (msg/window-size ;now))
            (not= given resizes) (send program (msg/repaint)))
      (set size now)
      (set resizes given))))

(defn run
  "Run PROGRAM on the terminal until it quits: open /dev/tty, raw mode, the
  session modes, the worker, input and size fibers, the first window size,
  the model's init command, the first frame, then the loop.  On the way out
  -- an error included -- every mode is undone, raw mode left and the tty
  closed.  The watchdog (term/watchdog.janet) starts after raw mode unless
  PROGRAM's :watchdog is false (on Windows it reads the console); from
  the moment the program quits -- an error included -- the process has its
  window to get through run, and through what follows it when PROGRAM's
  :exits-after-run says the caller exits the process once run returns."
  [program]
  (def tty (terminal/open-tty))
  (put program :tty tty)
  (def fibers @[])
  (defer (do
           (arm-quit program)
           (put program :running false)
           (try (undo-view-modes program) ([_] nil))
           (def out @"")
           (terminal/exit-modes out)
           (try (terminal/tty-write tty out) ([_] nil))
           (try (terminal/exit-raw-mode) ([_] nil))
           # The deadline outlives the run only for a caller that exits
           # the process once run returns (:exits-after-run, the TUI's): a
           # thread still waiting would hold up anyone else's exit.
           (when-let [g (program :guard)]
             (watchdog/restored g)
             # The console's handles are this process's, the guard's
             # reader's too: it lets go before they are closed below.
             (when util/windows? (watchdog/pause g))
             (if (program :exits-after-run) (watchdog/stop g) (watchdog/settle g)))
           (mailbox/post! (program :commands) :stop)
           (each f fibers (util/stop-fiber f))
           (try (:close tty) ([_] nil))
           (put program :tty nil))
    (terminal/enter-raw-mode)
    (when (not= false (program :watchdog))
      (when-let [g (try (watchdog/start :attributes (terminal/saved-attributes))
                     ([e f] (report-error program :watchdog e f) nil))]
        (put program :guard g)
        (put program :input-chan (ev/chan 256))
        (array/push fibers (util/go-stoppable (fn [] (relay program))))))
    (def out @"")
    (terminal/enter-modes out)
    (flush-out program out)
    (put program :running true)
    (try (os/sigaction :tstp (fn [] (mailbox/post! (program :mailbox) :suspend)) true) ([_] nil))
    (try (os/sigaction :hup (fn [] (hang-up program hang-up-grace-seconds)) true) ([_] nil))
    # Windows: the console window closing (or a logoff, a shutdown) is this
    # program's SIGHUP, told by the console's control handler; a Ctrl-Break,
    # which raw mode does not stop the console sending, is taken and
    # dropped, as raw mode drops SIGINT's key on POSIX.
    (when-let [stop (console-events/watch (fn [e] (unless (= e :interrupt)
                                                    (hang-up program hang-up-grace-seconds))))]
      (put program :stop-console-events stop))
    (array/push fibers (util/go-stoppable (fn [] (worker program))))
    (put program :input-fiber (util/go-stoppable (fn [] (input-loop program))))
    (array/push fibers (program :input-fiber))
    (resize program)
    (array/push fibers (util/go-stoppable (fn [] (size-loop program))))
    (run-command program ((program :init) (program :model)))
    (handle-messages program (drain program 0))
    (paint program)
    (event-loop program))
  (try (os/sigaction :tstp nil) ([_] nil))
  (try (os/sigaction :hup nil) ([_] nil))
  (when-let [stop (program :stop-console-events)]
    (put program :stop-console-events nil)
    (stop)
    (console-events/done))
  (program :model))
