# watchdog.janet -- the force-quit guard: a quit that wedges still exits.
#
# SPDX-License-Identifier: MIT
#
# After prime-agent's exit_guard.rs: two Ctrl+C presses inside the exit
# window mean exit, and the process is gone within `force-quit-after` of
# the second press even when the event loop is wedged.  Janet runs every
# fiber on one OS thread, so a fiber that spins without yielding stops the
# input fiber, the loop and the shutdown alike; the guard is therefore an
# OS thread of its own (`ev/thread`) with its own event loop, and it is the
# terminal's only reader:
#
# - It reads /dev/tty (its own descriptor) and forwards every chunk, with
#   a serial number, over a thread channel; the program relays them to
#   the input fiber (term/program.janet), so no key is read twice or
#   stolen.  The loop acknowledges each chunk once a fold has run after it
#   (`ack`): the loop's heartbeat.
# - It watches the chunks for Ctrl+C -- the C0 byte 0x03, or the kitty
#   keyboard's CSI 99;5u -- and a second press within `pair-window` of the
#   first arms a deadline `force-quit-after` on.  An acknowledgement of
#   the chunk that carried it disarms it: a live loop runs its own ladder
#   (tui/exit-guard.janet).  A loop that never acknowledges is wedged.
# - The loop arms the same deadline when it decides to quit (`arm-quit`:
#   the second Ctrl+C, Ctrl+Q, Ctrl+D, /exit, a hang-up): the shutdown has
#   that long.  A clean shutdown outruns it -- main.janet ends with
#   os/exit, which takes this thread with it.
#
# At the deadline the thread writes the exit path's bytes to the terminal
# (terminal/exit-sequence: the alternate screen left, the mouse, kitty
# keyboard, focus and paste reports off, the title popped, the cursor
# shown), unless the program said it already did (`restored`), restores
# the attributes stty saved before raw mode (`stty sane` without them),
# says so on stderr and exits the process with `forced-exit-code`.
#
# A hand-over (an editor, a suspend) pauses the reader so the borrower
# has the keys.  POSIX only: on Windows the console is read by the input
# fiber as before and nothing force-quits.  The window, the device, the
# input stream and the exit function are injectable (`start`), so tests
# drive the thread without killing their own process.

(import ./terminal)

(def force-quit-after
  "Seconds from the quit (or the second press) to the forced exit:
  prime's FORCE_QUIT_AFTER_MS."
  1.5)

(def pair-window
  "Seconds the second Ctrl+C has to land after the first: the exit
  window of tui/exit-guard.janet."
  1.5)

(def forced-exit-code "The exit status of a forced quit." 1)

(def poll-seconds "How often the thread looks at its deadline." 0.025)

(def- kitty-ctrl-c
  "CSI 99 [:alternates] ; modifiers [:event] [; text] u: the kitty
  keyboard's c with its modifiers.  Captures [modifiers event end]."
  (peg/compile
    ~{:n (number :d+)
      :main (* "\e[99" (any (* ":" (any :d)))
               (+ (* ";" (+ :n (constant 1)) (+ (* ":" :n) (constant 1)))
                  (* (constant 1) (constant 1)))
               (? (* ";" (any (set "0123456789:"))))
               "u" ($))}))

(def- unfinished-csi
  "An escape that the bytes ran out inside: it may yet be a kitty key."
  (peg/compile ~(* "\e" (? (* "[" (any (set "0123456789;:")))) -1)))

(defn ctrl-c-press?
  "Whether kitty MODIFIERS and EVENT are a Ctrl+C press: ctrl alone, the
  lock bits (caps 64, num 128) ignored, a press (1) not a repeat or a
  release."
  [modifiers event]
  (and (= 4 (band (dec modifiers) (bnot (bor 64 128)))) (= 1 event)))

(defn scan-ctrl-c
  "The Ctrl+C presses in TAIL followed by CHUNK, the bytes as the tty sent
  them: [count tail], TAIL being an escape the chunk ended inside (at most
  32 bytes), carried to the next scan."
  [tail chunk]
  (def s (string tail chunk))
  (var count 0)
  (var rest "")
  (var i 0)
  (while (< i (length s))
    (def b (in s i))
    (cond
      (= b 3) (do (++ count) (++ i))
      (= b 27)
      (if-let [[modifiers event end] (peg/match kitty-ctrl-c s i)]
        (do (when (ctrl-c-press? modifiers event) (++ count))
          (set i end))
        (if (and (peg/match unfinished-csi s i) (<= (- (length s) i) 32))
          (do (set rest (string/slice s i)) (break))
          (++ i)))
      (++ i)))
  [count rest])

(defn pair?
  "Whether a press at NOW is the second of a pair: PREVIOUS, the last
  press's time, within WINDOW seconds."
  [previous now &opt window]
  (and previous (<= (- now previous) (or window pair-window))))

(defn force-due?
  "Whether guard state G must force the exit at NOW: the quit deadline has
  passed, or a pair's has and the loop has not acknowledged the chunk that
  carried its second press (the heartbeat is stale)."
  [g now]
  (truthy?
    (or (and (g :quit-deadline) (>= now (g :quit-deadline)))
        (and (g :pair-deadline) (>= now (g :pair-deadline))
             (< (or (g :acked) 0) (g :pair-serial))))))

(defn observe
  "Fold CHUNK, numbered SERIAL and read at NOW, into guard state G: each
  Ctrl+C in it is a press, and the second of a pair arms G's pair
  deadline (the earliest stands) against SERIAL."
  [g chunk serial now]
  (def [n tail] (scan-ctrl-c (or (g :tail) "") chunk))
  (put g :tail tail)
  (repeat n
    (when (pair? (g :last-press) now (g :pair-window))
      (unless (g :pair-deadline)
        (put g :pair-deadline (+ now (g :force-after))))
      (put g :pair-serial serial))
    (put g :last-press now))
  g)

(defn acknowledge
  "The loop has folded every chunk through SERIAL: a pending pair it carried
  is the loop's to handle, and its deadline goes."
  [g serial]
  (put g :acked (max (or (g :acked) 0) serial))
  (when (and (g :pair-serial) (>= (g :acked) (g :pair-serial)))
    (put g :pair-deadline nil)
    (put g :pair-serial nil))
  g)

(defn- default-exit [code] (os/exit code true))

(defn- force-exit
  "Hand the terminal back as well as this thread can, then exit."
  [g o]
  (unless (g :restored)
    (when-let [device (o :device)]
      (try (with [f (file/open device :wb)]
             (file/write f (g :restore))
             (file/flush f))
        ([_] nil)))
    (when (o :stty)
      (try (with [tty (file/open (o :stty) :r)]
             (os/execute ["stty" (or (o :attributes) "sane")] :p {:in tty}))
        ([_] nil))))
  (try (do (eprint "nodecode: shutdown stalled; forced exit.") (eflush)) ([_] nil))
  ((or (o :exit) default-exit) forced-exit-code))

(defn- guard-main
  "The thread: reader, control and deadline fibers over options O."
  [o]
  (def {:ctl ctl :data data :reply reply} o)
  (def clock (fn [] (os/clock :monotonic)))
  (def g @{:serial 0 :acked 0 :tail "" :restore (o :restore)
           :force-after (o :force-after) :pair-window (o :pair-window)})
  (def pending @[])
  (var reader nil)
  (var done false)
  (def input (try (or (o :input) (os/open (o :tty) :r)) ([e] e)))
  (if (= :core/stream (type input))
    (ev/give reply [:ready])
    (do (ev/give reply [:failed (string input)])
      (set done true)))
  (defn forward []
    (while (and (not (empty? pending)) (not (ev/full data)))
      (ev/give data (first pending))
      (array/remove pending 0)))
  (defn read-loop []
    (def buf @"")
    (forever
      (buffer/clear buf)
      # Paused, the read is called off; the terminal gone, the input ends.
      (def r (try (ev/read input 4096 buf) ([e] (if (= e :paused) :paused nil))))
      (when (= r :paused) (break))
      (when (nil? r) (array/push pending :ended) (forward) (break))
      (def serial (inc (g :serial)))
      (put g :serial serial)
      (def chunk (string buf))
      (array/push pending [serial chunk])
      (forward)
      (observe g chunk serial (clock))))
  (defn stop-reading []
    (when (and reader (index-of (fiber/status reader) [:pending :new :suspended]))
      (ev/cancel reader :paused))
    (set reader nil))
  (unless done (set reader (ev/go read-loop)))
  (ev/go (fn []
           (while (not done)
             (ev/sleep poll-seconds)
             (forward)
             (when (force-due? g (clock))
               (stop-reading)
               (force-exit g o)
               # Only an injected exit returns.
               (set done true)
               (ev/give data :ended))
             (when (and (g :stopped) (not (g :quit-deadline)))
               (set done true))
             # Wake the control fiber to see it.
             (when done (ev/give ctl :done)))))
  (while (not done)
    (def m (ev/take ctl))
    (match m
      [:ack serial] (acknowledge g serial)
      [:quit bytes] (do (when bytes (put g :restore bytes))
                      (unless (g :quit-deadline)
                        (put g :quit-deadline (+ (clock) (g :force-after)))))
      :restored (put g :restored true)
      :pause (do (stop-reading) (ev/give reply [:paused]))
      :resume (unless reader (set reader (ev/go read-loop)))
      :stop (do (stop-reading) (put g :stopped true))
      :settle (do (stop-reading) (put g :quit-deadline nil) (put g :pair-deadline nil)
                (put g :stopped true) (set done true))))
  (stop-reading)
  (try (:close input) ([_] nil)))

(defn start
  "Start the guard thread and answer its handle, or nil when it could not
  read the terminal.  Named: TTY, the device it reads (/dev/tty), or INPUT,
  a stream read in its place; DEVICE, where the restore bytes go
  (terminal/terminal-device; nil writes none); ATTRIBUTES, the stty
  settings to restore (`stty sane` when nil); STTY, false to run no stty;
  RESTORE, the bytes (terminal/exit-sequence); FORCE-AFTER and WINDOW (the
  pair's) in seconds; EXIT, (fn [code]) in place of os/exit -- a test's."
  [&named tty input device attributes stty restore force-after window exit]
  (def tty-path (or tty terminal/terminal-device))
  (def o @{:ctl (ev/thread-chan 1024) :data (ev/thread-chan 1024) :reply (ev/thread-chan 16)
           :tty tty-path :input input
           :device (if (= device false) nil (or device terminal/terminal-device))
           :attributes attributes :stty (if (= stty false) nil tty-path)
           :restore (or restore (terminal/exit-sequence))
           :force-after (or force-after force-quit-after) :pair-window (or window pair-window)
           :exit exit})
  (ev/thread guard-main o :n)
  (def answer (try (ev/with-deadline 2 (ev/take (o :reply))) ([_] [:failed "no answer"])))
  (def guard @{:ctl (o :ctl) :data (o :data) :reply (o :reply)})
  (if (= :ready (first answer))
    guard
    # A thread that answers late must not read beside the input fiber.
    (do (ev/give (o :ctl) :settle) nil)))

(defn- tell
  "Post M to the guard; never waits (a dead thread's full channel drops it)."
  [guard m]
  (when (and guard (not (ev/full (guard :ctl))))
    (ev/give (guard :ctl) m)))

(defn ack "The loop has folded every chunk through SERIAL (its heartbeat)." [guard serial]
  (tell guard [:ack serial]))

(defn arm-quit
  "The program decided to quit: the process must be gone within the
  window.  RESTORE, when given, is the exit path's bytes for the frame on
  the terminal now."
  [guard &opt restore]
  (tell guard [:quit restore]))

(defn restored "The program has handed the terminal back itself." [guard]
  (tell guard :restored))

(defn pause
  "Stop reading the terminal, for a hand-over; waits (a bounded while) for
  the reader to let go."
  [guard]
  (when (tell guard :pause)
    (try (ev/with-deadline 1 (ev/take (guard :reply))) ([_] nil))))

(defn resume "Read the terminal again after `pause`." [guard] (tell guard :resume))

(defn stop
  "The program is done with the terminal: stop reading.  An armed quit
  deadline still stands until the process exits."
  [guard]
  (tell guard :stop))

(defn settle
  "Retire the guard: no deadline stands and the thread ends (the terminal
  goes to a follow-on surface in this same process)."
  [guard]
  (tell guard :settle))

(defn take-chunk
  "The next chunk the guard read: [serial bytes], or :ended."
  [guard]
  (ev/take (guard :data)))
