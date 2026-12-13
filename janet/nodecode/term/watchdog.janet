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
# - It reads the terminal and forwards every chunk of key bytes, with a
#   serial number, over a thread channel; the program relays them to the
#   input fiber (term/program.janet), so no key is read twice or stolen.
#   The loop acknowledges each chunk once a fold has run after it (`ack`):
#   the loop's heartbeat.
# - It watches what it reads for Ctrl+C, and a second press within
#   `pair-window` of the first arms a deadline `force-quit-after` on.  An
#   acknowledgement of the chunk that carried it disarms it: a live loop
#   runs its own ladder (tui/exit-guard.janet).  A loop that never
#   acknowledges is wedged.
# - The loop arms the same deadline when it decides to quit (`arm-quit`:
#   the second Ctrl+C, Ctrl+Q, Ctrl+D, /exit, a hang-up): the shutdown has
#   that long.  A clean shutdown outruns it -- main.janet ends with
#   os/exit, which takes this thread with it.
#
# The heartbeat, the pairing and the deadlines are one for every platform;
# what differs is behind two small seams, the reader and the restore plan:
#
# - POSIX: the reader is /dev/tty, a descriptor of the thread's own, its
#   chunks the bytes as the tty sent them; a Ctrl+C is the C0 byte 0x03 or
#   the kitty keyboard's CSI 99;5u (`scan-ctrl-c`).  The forced exit
#   writes the exit path's bytes to the terminal and restores the
#   attributes raw mode saved before it (termios, ncsys's posix-native-tty; stty sane's without them).
# - Windows: the reader is the console (`native-console`): the thread
#   waits on CONIN$ a short while at a time (native/ncsys.c's
#   console-wait, so its own fibers still run between waits), takes the
#   input records waiting and forwards the key bytes they carry, decoded as
#   the input fiber decoded them before (terminal/console-keys).  A Ctrl+C
#   is a key-down record of the C key with either Ctrl and no Alt, or one
#   whose character is 0x03 (`console-ctrl-c-presses`), or win32-input-mode's
#   report of the same (ESC [ 67;...;1;8;1 _, `scan-ctrl-c`).  The forced
#   exit writes the exit path's bytes to CONOUT$, then puts back the
#   console modes and code pages raw mode saved (terminal/saved-attributes).
#
# Either way (`restore-plan`) the bytes are terminal/exit-sequence -- the
# alternate screen left, the mouse, kitty keyboard, focus and paste reports
# off, the title popped, the cursor shown -- unless the program said it
# already handed the terminal back (`restored`); then the thread says so on
# stderr and exits the process with `forced-exit-code`, taking the wedged
# thread with it: os/exit's forced exit (_Exit) on POSIX, ExitProcess on
# Windows (native/ncsys.c's exit-process: no teardown that could wait on
# the wedged thread).
#
# A hand-over (an editor, a suspend) pauses the reader so the borrower
# has the keys.  The window, the device, the input stream, the console and
# the exit function are injectable (`start`), so tests drive the thread
# without killing their own process, the console's included off Windows.

(import ./terminal)
(import ../sys)
(import ../util)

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

(def- win32-report
  "ESC [ Vk ; Sc ; Uc ; Kd ; Cs ; Rc _: a key event in win32-input-mode
  (terminal/win32-input-text).  Captures its fields, then its end."
  (peg/compile
    ~{:f (+ (number :d+) (constant 0))
      :main (* "\e[" (> 0 :d) (group (* :f (any (* ";" :f)))) "_" ($))}))

(def- unfinished-csi
  "An escape that the bytes ran out inside: it may yet be a kitty key or a
  win32-input-mode report."
  (peg/compile ~(* "\e" (? (* "[" (any (set "0123456789;:")))) -1)))

(defn ctrl-c-press?
  "Whether kitty MODIFIERS and EVENT are a Ctrl+C press: ctrl alone, the
  lock bits (caps 64, num 128) ignored, a press (1) not a repeat or a
  release."
  [modifiers event]
  (and (= 4 (band (dec modifiers) (bnot (bor 64 128)))) (= 1 event)))

(defn win32-ctrl-c?
  "Whether a Windows key event -- virtual key VK, character UNIT, DOWN, and
  dwControlKeyState STATE -- is a Ctrl+C press: a key-down of the C key
  (0x43) with either Ctrl (0x0C) and neither Alt (0x03), or one whose
  character is 0x03 however it was typed."
  [vk unit down state]
  (truthy? (and down (or (= unit 3)
                         (and (= vk 0x43) (pos? (band state 0x0C)) (zero? (band state 0x03)))))))

(defn scan-ctrl-c
  "The Ctrl+C presses in TAIL followed by CHUNK, the bytes as the tty sent
  them: [count tail], TAIL being an escape the chunk ended inside (at most
  48 bytes), carried to the next scan.  A press is the C0 byte 0x03 (unless
  ESCAPES-ONLY: the console's records count their own), kitty's CSI 99;5u,
  or win32-input-mode's report of a Ctrl+C key-down."
  [tail chunk &opt escapes-only]
  (def s (string tail chunk))
  (var count 0)
  (var rest "")
  (var i 0)
  (while (< i (length s))
    (def b (in s i))
    (cond
      (= b 3) (do (unless escapes-only (++ count)) (++ i))
      (= b 27)
      (if-let [[modifiers event end] (peg/match kitty-ctrl-c s i)]
        (do (when (ctrl-c-press? modifiers event) (++ count))
          (set i end))
        (if-let [[fields end] (peg/match win32-report s i)]
          (let [[vk _ unit down state] [;fields 0 0 0 0 0]]
            (when (win32-ctrl-c? vk unit (pos? down) state) (++ count))
            (set i end))
          (if (and (peg/match unfinished-csi s i) (<= (- (length s) i) 48))
            (do (set rest (string/slice s i)) (break))
            (++ i))))
      (++ i)))
  [count rest])

(defn console-ctrl-c-presses
  "The Ctrl+C presses among the input records in OCTETS (INPUT_RECORDs, as
  terminal/console-records-text reads them): key events (type 1) that are
  `win32-ctrl-c?`, each one press whatever its repeat count."
  [octets]
  (defn u16 [at] (bor (get octets at) (blshift (get octets (inc at)) 8)))
  (var count 0)
  (def size terminal/console-record-bytes)
  (loop [base :range [0 (- (length octets) (dec size)) size]
         :when (= 1 (u16 base))]
    (when (win32-ctrl-c? (u16 (+ base 10)) (u16 (+ base 14))
                         (or (pos? (u16 (+ base 4))) (pos? (u16 (+ base 6))))
                         (bor (u16 (+ base 16)) (blshift (u16 (+ base 18)) 16)))
      (++ count)))
  count)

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

(defn note-presses
  "Fold N Ctrl+C presses, read at NOW in the chunk numbered SERIAL, into
  guard state G: the second of a pair arms G's pair deadline (the earliest
  stands) against SERIAL."
  [g n serial now]
  (repeat n
    (when (pair? (g :last-press) now (g :pair-window))
      (unless (g :pair-deadline)
        (put g :pair-deadline (+ now (g :force-after))))
      (put g :pair-serial serial))
    (put g :last-press now))
  g)

(defn observe
  "Fold CHUNK, tty bytes numbered SERIAL and read at NOW, into guard state
  G: each Ctrl+C in it (`scan-ctrl-c`) is a press (`note-presses`)."
  [g chunk serial now]
  (def [n tail] (scan-ctrl-c (or (g :tail) "") chunk))
  (put g :tail tail)
  (note-presses g n serial now))

(defn acknowledge
  "The loop has folded every chunk through SERIAL: a pending pair it carried
  is the loop's to handle, and its deadline goes."
  [g serial]
  (put g :acked (max (or (g :acked) 0) serial))
  (when (and (g :pair-serial) (>= (g :acked) (g :pair-serial)))
    (put g :pair-deadline nil)
    (put g :pair-serial nil))
  g)

(def console-wait-seconds
  "How long the Windows reader blocks in one wait on the console before it
  lets the thread's other fibers run."
  0.02)

(defn native-console
  "The Windows console as the guard uses it (native/ncsys.c): :records,
  (fn [seconds]) -> the input records waiting on CONIN$ once some are (an
  empty buffer after SECONDS without, nil once the console is gone);
  :present, whether there is one; :write, :set-mode and :set-code-pages,
  for the forced exit.  A test passes its own table of the same."
  []
  @{:records (fn [seconds]
               (case (sys/console-wait (math/round (* 1000 seconds)))
                 :ready (sys/console-read)
                 :timeout @""
                 nil))
    :present (fn [] (truthy? (sys/console-mode :in)))
    :write sys/console-write
    :set-mode sys/console-set-mode
    :set-code-pages sys/console-set-code-pages})

(defn- stream-reader
  "POSIX: the reader over INPUT, a stream, its presses in the bytes."
  [input]
  (var tail "")
  @{:read (fn [buf]
            (when (ev/read input 4096 buf)
              (def [n rest] (scan-ctrl-c tail buf))
              (set tail rest)
              n))
    :close (fn [] (:close input))})

(defn- polled-reader
  "macOS and the BSDs: the reader over the terminal at PATH, polled (their
  kqueue reports no terminal readable), its presses in the bytes.  A wait
  blocks the thread up to console-wait-seconds; its other fibers run
  between."
  [path]
  (def fd (sys/tty-poll-open path))
  (var tail "")
  @{:read (fn [buf]
            (var n nil)
            (forever
              (ev/sleep 0)
              (def got (sys/tty-poll-read fd 4096 (math/round (* 1000 console-wait-seconds))))
              (cond
                (nil? got) (break)
                (string? got)
                (do (buffer/push buf got)
                  (def [presses rest] (scan-ctrl-c tail buf))
                  (set tail rest)
                  (set n presses)
                  (break))))
            n)
    :close (fn [] (sys/tty-poll-close fd))})

(defn- console-reader
  "Windows: the reader over CONSOLE (`native-console`), its presses in the
  records and in win32-input-mode's reports."
  [console]
  (when-let [present (console :present)]
    (unless (present) (error "no console")))
  (def state @{:pending nil :tail "" :surrogate nil})
  (var tail "")
  @{:read (fn [buf]
            (var presses nil)
            (forever
              # A wait blocks the thread: its other fibers run between.
              (ev/sleep 0)
              (def records ((console :records) console-wait-seconds))
              (when (nil? records) (break))
              (unless (empty? records)
                (def [keys text] (terminal/console-keys state records))
                (def [n rest] (scan-ctrl-c tail text true))
                (set tail rest)
                (def total (+ n (console-ctrl-c-presses records)))
                (when (or (pos? total) (not (empty? keys)))
                  (buffer/push buf keys)
                  (set presses total)
                  (break))))
            presses)
    :close (fn [] nil)})

(defn restore-plan
  "What the forced exit does to hand the terminal back, under guard
  options O and state G, as steps: none once the program said it did
  (`restored`); on the console, the exit bytes to CONOUT$
  [:console-write bytes], then the modes and code pages raw mode saved
  ([:console-mode :in mode], [:console-mode :out mode], [:code-pages in
  out]); else the bytes to the device [:write device bytes] and the
  terminal's attributes [:tty-attributes tty attributes] (:sane, stty
  sane's, when none were saved)."
  [o g]
  (cond
    (g :restored) []
    (o :console)
    [[:console-write (g :restore)]
     ;(if-let [[in-mode out-mode in-cp out-cp] (o :attributes)]
        [[:console-mode :in in-mode] [:console-mode :out out-mode]
         # Raw mode set UTF-8 both ways; already so, there is nothing to undo.
         ;(if (= in-cp out-cp terminal/utf-8-code-page) [] [[:code-pages in-cp out-cp]])]
        [])]
    [;(if (o :device) [[:write (o :device) (g :restore)]] [])
     ;(if (o :stty) [[:tty-attributes (o :stty) (or (o :attributes) :sane)]] [])]))

(defn- restore-step
  "Carry out one step of `restore-plan`; a step that fails is passed over."
  [o step]
  (def console (o :console))
  (try
    (match step
      [:write device bytes] (with [f (file/open device :wb)]
                              (file/write f bytes)
                              (file/flush f))
      [:tty-attributes tty :sane] (sys/tty-sane tty)
      [:tty-attributes tty attributes] (sys/tty-set-attributes tty attributes)
      [:console-write bytes] ((console :write) bytes)
      [:console-mode which mode] ((console :set-mode) which mode)
      [:code-pages in-cp out-cp] ((console :set-code-pages) in-cp out-cp))
    ([_] nil)))

(defn- default-exit
  "Exit now with CODE however wedged the other threads: ExitProcess on
  Windows, os/exit's forced exit (_Exit) elsewhere."
  [code]
  (if util/windows? (sys/exit-process code) (os/exit code true)))

(defn- force-exit
  "Hand the terminal back as well as this thread can, then exit."
  [g o]
  (each step (restore-plan o g) (restore-step o step))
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
  (def source (try (if-let [console (o :console)]
                     (console-reader console)
                     (if (and (nil? (o :input)) (terminal/tty-polled?))
                       (polled-reader (o :tty))
                       (stream-reader (or (o :input) (os/open (o :tty) :r)))))
                ([e] e)))
  (if (table? source)
    (ev/give reply [:ready])
    (do (ev/give reply [:failed (string source)])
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
      (def n (try ((source :read) buf) ([e] (if (= e :paused) :paused nil))))
      (when (= n :paused) (break))
      (when (nil? n) (array/push pending :ended) (forward) (break))
      (def serial (inc (g :serial)))
      (put g :serial serial)
      (array/push pending [serial (string buf)])
      (forward)
      (note-presses g n serial (clock))))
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
  (when (table? source) (try ((source :close)) ([_] nil))))

(defn start
  "Start the guard thread and answer its handle, or nil when it could not
  read the terminal.  Named: TTY, the device it reads (/dev/tty), or INPUT,
  a stream read in its place; CONSOLE, the Windows console it reads instead
  (`native-console`, the default on Windows without INPUT; false for none);
  DEVICE, where the restore bytes go off the console
  (terminal/terminal-device; false writes none); ATTRIBUTES, what raw mode
  saved (terminal/saved-attributes: termios's bytes, stty sane's when nil;
  on the console its [in-mode out-mode in-cp out-cp]); STTY, false to run
  no attributes back; RESTORE, the bytes (terminal/exit-sequence); FORCE-AFTER and
  WINDOW (the pair's) in seconds; EXIT, (fn [code]) in place of os/exit --
  a test's."
  [&named tty input console device attributes stty restore force-after window exit]
  (def tty-path (or tty terminal/terminal-device))
  (def console (cond (= console false) nil
                     console console
                     (and util/windows? (nil? input)) (native-console)))
  (def o @{:ctl (ev/thread-chan 1024) :data (ev/thread-chan 1024) :reply (ev/thread-chan 16)
           :tty tty-path :input input :console console
           :device (if (or console (= device false)) nil (or device terminal/terminal-device))
           :attributes attributes :stty (if (or console (= stty false)) nil tty-path)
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
