# terminal.janet -- the tty, raw mode, the DEC modes, the clipboard.
#
# SPDX-License-Identifier: MIT
#
# Port of src/term/terminal.lisp (derived from cl-tuition's terminal.lisp
# and the transition emitter of its protocol.lisp), reduced to the modes the
# shells set: the alternate screen (autowrap off), SGR mouse tracking,
# bracketed paste, the kitty keyboard flags, the cursor, the window title,
# and OSC 52 for the clipboard.  Every emitter appends to the output buffer
# it is given; the program writes that buffer to the terminal.
#
# The terminal is /dev/tty, opened directly so the TUI keeps working while
# the process's own stdio are pipes.  Janet has no termios binding, so raw
# mode and the size go through native/ncsys.c's posix-native-tty calls on
# the device (no stty(1) is run): the attributes saved as termios's bytes,
# the raw set cfmakeraw's (keeping OPOST, as upstream does), the size
# TIOCGWINSZ.
#
# On Windows the terminal is the console, as upstream's: CONIN$ and CONOUT$
# through the console calls native/ncsys.c binds (Janet's core has none).
# Raw mode is upstream's console modes and UTF-8 code pages; the size is the
# screen buffer's window; keys are read as upstream reads them, the input
# records waiting on CONIN$ (ReadConsoleInputW, never blocking), their
# characters taken by `console-records-text` and win32-input-mode's reports
# put back into their keys' bytes by `win32-input-text`.

(import ../util)
(import ../sys)

(def terminal-device (if util/windows? "CONOUT$" "/dev/tty"))

(defn terminal-present?
  "Whether this process has a terminal to draw on: on Windows, a console."
  []
  (if util/windows?
    (truthy? (try (sys/console-mode :out) ([_] nil)))
    (if-let [f (try (file/open terminal-device :r+) ([_] nil))]
      (do (file/close f) true)
      false)))

(var- original-attributes
  "The terminal attributes before raw mode, restored on exit: termios's
  bytes (sys/tty-attributes), or on Windows [in-mode out-mode in-cp out-cp]."
  nil)

# The console's mode bits (wincon.h).
(def- enable-processed-input 0x1)
(def- enable-line-input 0x2)
(def- enable-echo-input 0x4)
(def- enable-window-input 0x8)
(def- enable-mouse-input 0x10)
(def- enable-quick-edit-mode 0x40)
(def- enable-extended-flags 0x80)
(def- enable-virtual-terminal-input 0x200)
(def- enable-processed-output 0x1)
(def- enable-virtual-terminal-processing 0x4)
(def- disable-newline-auto-return 0x8)
(def utf-8-code-page "The UTF-8 code page raw mode sets on the console." 65001)

(defn- enter-console-raw-mode
  "Windows: line editing, echo and Ctrl-C processing off and quick-edit off
  (so the mouse reaches the program) on CONIN$, virtual-terminal sequences
  on both sides, a newline that does not also return, and UTF-8 code pages
  both ways."
  []
  (def in-mode (sys/console-mode :in))
  (def out-mode (sys/console-mode :out))
  (unless (and in-mode out-mode) (error "no console"))
  (unless original-attributes
    (set original-attributes [in-mode out-mode ;(sys/console-code-pages)]))
  (sys/console-set-mode :in (bor (band in-mode (bnot (bor enable-processed-input enable-line-input
                                                          enable-echo-input enable-quick-edit-mode)))
                                 enable-extended-flags enable-window-input enable-mouse-input
                                 enable-virtual-terminal-input))
  (sys/console-set-mode :out (bor out-mode enable-processed-output enable-virtual-terminal-processing
                                  disable-newline-auto-return))
  (sys/console-set-code-pages utf-8-code-page utf-8-code-page))

(defn enter-raw-mode
  "Put the terminal in raw mode: no canonical buffering, no echo, no signal
  keys, no flow control, no CR/NL translation, 8-bit characters, one byte
  at a time; output processing kept, so a newline still carries its return.
  On Windows, the console's equivalent (`enter-console-raw-mode`)."
  []
  (if util/windows?
    (enter-console-raw-mode)
    (do
      # termios on the device (ncsys's posix-native-tty), what stty did:
      # -icanon -echo -echoe -echok -echonl -isig -iexten -ignbrk -brkint
      # -parmrk -istrip -inlcr -igncr -icrnl -ixon -parenb cs8 min 1 time 0.
      (unless original-attributes
        (set original-attributes (sys/tty-attributes terminal-device)))
      (sys/tty-raw terminal-device))))

(defn exit-raw-mode
  "Restore the attributes `enter-raw-mode` saved."
  []
  (when original-attributes
    (if util/windows?
      (let [[in-mode out-mode in-cp out-cp] original-attributes]
        (sys/console-set-mode :in in-mode)
        (sys/console-set-mode :out out-mode)
        (sys/console-set-code-pages in-cp out-cp))
      (sys/tty-set-attributes terminal-device original-attributes))
    (set original-attributes nil)))

(defn saved-attributes
  "What `exit-raw-mode` would restore: termios's bytes (on Windows the
  console's modes), nil outside raw mode."
  []
  original-attributes)

(defn set-echo
  "Turn the terminal's echo ON or off: termios on /dev/tty, the console's
  echo bit on Windows.  Answers whether the terminal took it."
  [on]
  (if util/windows?
    (try
      (let [mode (sys/console-mode :in)]
        (and mode (sys/console-set-mode :in (if on (bor mode enable-echo-input)
                                              (band mode (bnot enable-echo-input))))))
      ([_] false))
    (try (sys/tty-echo terminal-device on) ([_] false))))

(defn terminal-size
  "The terminal's size as [width height] in cells; 80 by 24 when there is
  no terminal or it reports no size.  On Windows the console window's."
  []
  (if util/windows?
    (let [size (try (sys/console-size) ([_] nil))]
      (if (and size (all pos? size)) [(size 0) (size 1)] [80 24]))
    (let [size (try (sys/tty-size terminal-device) ([_] nil))]
      (if size [(size 0) (size 1)] [80 24]))))

# --- the console's keys (Windows) ------------------------------------------

(def console-record-bytes
  "sizeof (INPUT_RECORD): a WORD event type, two bytes of padding, then the
  16-byte event union, whose KEY_EVENT_RECORD is bKeyDown (4), wRepeatCount
  (2), wVirtualKeyCode (2), wVirtualScanCode (2), uChar (2) and
  dwControlKeyState (4)."
  20)

(defn- utf8 "The UTF-8 bytes of the code point CODE." [code]
  (cond
    (< code 0x80) (string/from-bytes code)
    (< code 0x800) (string/from-bytes (bor 0xC0 (brshift code 6)) (bor 0x80 (band code 0x3F)))
    (< code 0x10000) (string/from-bytes (bor 0xE0 (brshift code 12)) (bor 0x80 (band (brshift code 6) 0x3F))
                                        (bor 0x80 (band code 0x3F)))
    (string/from-bytes (bor 0xF0 (brshift code 18)) (bor 0x80 (band (brshift code 12) 0x3F))
                       (bor 0x80 (band (brshift code 6) 0x3F)) (bor 0x80 (band code 0x3F)))))

(defn console-records-text
  "The text the input records in OCTETS carry, as [text pending]: only
  key-down key events with a character count -- releases, bare modifier
  keys, and mouse, focus, menu and buffer-size records carry nothing; a
  character repeats its record's repeat count; a surrogate pair is one
  character, and a high half whose low half has not been read yet comes
  back as PENDING, to be passed in with the next batch."
  [octets &opt pending]
  (defn u16 [at] (bor (get octets at) (blshift (get octets (inc at)) 8)))
  (def out @"")
  (var pend pending)
  (loop [base :range [0 (- (length octets) (dec console-record-bytes)) console-record-bytes]
         :when (and (= 1 (u16 base))
                    (or (pos? (u16 (+ base 4))) (pos? (u16 (+ base 6)))))]
    (def reps (max 1 (u16 (+ base 8))))
    (def unit (u16 (+ base 14)))
    (defn emit [code] (repeat reps (buffer/push out (utf8 code))))
    (cond (zero? unit) nil
          (<= 0xD800 unit 0xDBFF) (set pend unit)
          (and pend (<= 0xDC00 unit 0xDFFF))
          (do (emit (+ 0x10000 (blshift (- pend 0xD800) 10) (- unit 0xDC00))) (set pend nil))
          (do (set pend nil) (emit unit))))
  [(string out) pend])

# win32-input-mode (DEC 9001): virtual-terminal input encodes a key the
# legacy way, which has no Shift+Enter: Windows Terminal and conhost send it
# as the bare CR Enter is, and neither takes the kitty keyboard flags that
# would tell the two apart.  With 9001 on (beside the kitty flags) every key
# event arrives as ESC [ Vk ; Sc ; Uc ; Kd ; Cs ; Rc _ -- the virtual key,
# scan code, character, down flag, modifier state and repeat count of one
# record -- and each report is put back into the bytes the legacy encoding
# gives its key, but Shift+Enter, which becomes the kitty CSI 13;2u the
# decoder already reads.  A paste and a mouse report still arrive as plain
# text and pass through, as does everything a terminal that ignores 9001
# sends.

(defn win32-key-text
  "The legacy virtual-terminal bytes of the key-down report VK UNIT STATE,
  Shift+Enter as CSI 13;2u; nil for a key that sends nothing.  STATE is
  dwControlKeyState: SHIFT_PRESSED 0x10, either Ctrl 0x0C, either Alt 0x03;
  AltGr reports itself as Right Alt with Left Ctrl, and its character is the
  one composed, so it takes no ESC prefix."
  [vk unit state]
  (def shift (pos? (band state 0x10)))
  (def ctrl (pos? (band state 0x0C)))
  (def alt (pos? (band state 0x03)))
  (def alt-gr (and (pos? (band state 0x01)) (pos? (band state 0x08))))
  (def mods (bor (if shift 1 0) (if alt 2 0) (if ctrl 4 0)))
  (def final ({38 "A" 40 "B" 39 "C" 37 "D" 36 "H" 35 "F" 112 "P" 113 "Q" 114 "R" 115 "S"} vk))
  (def tilde ({45 2 46 3 33 5 34 6 116 15 117 17 118 18 119 19 120 20 121 21 122 23 123 24} vk))
  (defn alt-prefixed [code] (if (and alt (not alt-gr)) (string "\e" (utf8 code)) (utf8 code)))
  (cond
    (= vk 13) (cond (and shift (not ctrl)) (string "\e[13;" (inc mods) "u")
                    ctrl (alt-prefixed 10)
                    (alt-prefixed 13))
    final (cond (pos? mods) (string "\e[1;" (inc mods) final)
                (string/find final "PQRS") (string "\eO" final)
                (string "\e[" final))
    tilde (if (pos? mods) (string "\e[" tilde ";" (inc mods) "~") (string "\e[" tilde "~"))
    (= vk 8) (alt-prefixed (if ctrl 8 127))
    (and (= vk 9) shift) "\e[Z"
    (or (zero? unit) (and ctrl (not alt-gr) (= unit 32))) nil
    (alt-prefixed unit)))

(defn win32-input-text
  "TEXT with each win32-input-mode report in it put back into its key's
  bytes, as [translated tail surrogate]: TAIL a report cut off at TEXT's end,
  to lead the next batch; SURROGATE a high half whose low half has not been
  read yet, to be passed back in.  A report needs a digit after ESC [, so an
  Alt+[ a legacy terminal sends at the end of a batch is passed on rather
  than held."
  [text &opt surrogate]
  (def n (length text))
  (def out @"")
  (var sur surrogate)
  (var i 0)
  (var tail "")
  (defn digit? [c] (and c (<= 48 c 57)))
  (defn report-end [at]
    (when (and (= 27 (text at)) (< (inc at) n) (= 91 (text (inc at)))
               (< (+ at 2) n) (digit? (text (+ at 2))))
      (var e (+ at 2))
      (while (and (< e n) (or (digit? (text e)) (= 59 (text e)))) (++ e))
      (cond (= e n) :cut
            (= 95 (text e)) e)))
  (while (< i n)
    (def end (report-end i))
    (cond
      (= end :cut) (do (set tail (string/slice text i)) (break))
      (nil? end) (do (buffer/push-byte out (text i)) (++ i))
      (do
        (def fields (map |(if (empty? $) 0 (scan-number $)) (string/split ";" (string/slice text (+ i 2) end))))
        (def [vk _ unit down state reps] [;fields ;(array/new-filled (max 0 (- 6 (length fields))) nil)])
        (default vk 0) (default unit 0) (default down 0) (default state 0) (default reps 1)
        (when (and (pos? down) (<= unit 0xFFFF))
          (def key
            (cond (<= 0xD800 unit 0xDBFF) (do (set sur unit) nil)
                  (and sur (<= 0xDC00 unit 0xDFFF))
                  (let [k (utf8 (+ 0x10000 (blshift (- sur 0xD800) 10) (- unit 0xDC00)))] (set sur nil) k)
                  (<= 0xDC00 unit 0xDFFF) nil
                  (zero? vk) (do (set sur nil) (when (pos? unit) (utf8 unit)))
                  (do (set sur nil) (win32-key-text vk unit state))))
          (when key (repeat (max 1 reps) (buffer/push out key))))
        (set i (inc end)))))
  [(string out) tail sur])

(defn console-keys
  "The key bytes the input records in OCTETS carry, as [keys text]: TEXT
  their characters (`console-records-text`), KEYS those with each
  win32-input-mode report put back (`win32-input-text`).  STATE, a table,
  carries what a batch leaves unfinished to the next: :pending, :tail and
  :surrogate."
  [state octets]
  (def [text pending] (console-records-text octets (state :pending)))
  (put state :pending pending)
  (if (and (empty? text) (empty? (state :tail))) ["" text]
    (let [[keys tail sur] (win32-input-text (string (state :tail) text) (state :surrogate))]
      (put state :tail tail)
      (put state :surrogate sur)
      [keys text])))

(defn- console-fill
  "Move the key input the console holds into BUF without waiting.  Answers
  the bytes added, or :gone once the console is."
  [tty buf]
  (def records (sys/console-read))
  (if (nil? records) :gone
    (let [[keys] (console-keys tty records)]
      (buffer/push buf keys)
      (length keys))))

(defn tty-polled?
  "Whether the terminal is read by polling (sys/tty-poll-read) rather than
  on the event loop: macOS's and the BSDs' kqueue reports no terminal
  readable, so a read waiting there never wakes.  NODECODE_TTY_POLL=1 polls
  anywhere (a test's way to run this path on Linux)."
  []
  (truthy? (or (index-of (os/which) [:macos :freebsd :openbsd :netbsd :dragonfly])
               (= "1" (os/getenv "NODECODE_TTY_POLL")))))

(defn open-tty
  "A stream over the terminal, read for keys and written for frames
  (`tty-read`, `tty-write`); on Windows the console, as a table whose
  :close lets go of CONIN$ and CONOUT$; where the terminal is polled
  (`tty-polled?`), a table of a descriptor of its own, read and written by
  select(2)."
  []
  (cond
    util/windows?
    @{:console true :pending nil :tail "" :surrogate nil
      :close (fn [_] (sys/console-close))}
    (tty-polled?)
    (let [fd (sys/tty-poll-open terminal-device)]
      @{:polled fd :close (fn [_] (sys/tty-poll-close fd))})
    (os/open terminal-device :rw)))

(defn poll-write
  "Write OUT whole to the terminal descriptor FD (sys/tty-poll-open): as
  much as it takes, looking again every 5 ms, the loop running between,
  while it has no room."
  [fd out]
  (var rest (string out))
  (while (pos? (length rest))
    (def n (sys/tty-poll-write fd rest 0))
    (cond (nil? n) (error "the terminal is gone")
          (zero? n) (ev/sleep 0.005)
          (set rest (string/slice rest n)))))

(defn tty-write
  "Write OUT to TTY whole."
  [tty out]
  (cond
    (and (table? tty) (tty :console)) (sys/console-write out)
    (and (table? tty) (tty :polled)) (poll-write (tty :polled) out)
    (ev/write tty out)))

(defn poll-read
  "Read up to N bytes of the terminal descriptor FD (sys/tty-poll-open) into
  BUF as ev/read does: BUF once something came, nil at the end, an error
  past TIMEOUT seconds.  Looked at every 5 ms, the loop running between, as
  the console is on Windows."
  [fd n buf &opt timeout]
  (def deadline (when timeout (+ (os/clock :monotonic) timeout)))
  (var result :none)
  (while (= result :none)
    (def got (sys/tty-poll-read fd n 0))
    (cond (nil? got) (set result nil)
          (string? got) (do (buffer/push buf got) (set result buf))
          (and deadline (>= (os/clock :monotonic) deadline)) (error "timeout")
          (ev/sleep 0.005)))
  result)

(defn tty-read
  "Read keys from TTY into BUF as ev/read does: BUF once something came, nil
  at the end, an error past TIMEOUT seconds.  The console is polled every
  5 ms, as upstream's reader sleeps between looks."
  [tty n buf &opt timeout]
  (cond
    (and (table? tty) (tty :console))
    (do
      (def deadline (when timeout (+ (os/clock :monotonic) timeout)))
      (var result :none)
      (while (= result :none)
        (def got (console-fill tty buf))
        (cond (= got :gone) (set result nil)
              (pos? got) (set result buf)
              (and deadline (>= (os/clock :monotonic) deadline)) (error "timeout")
              (ev/sleep 0.005)))
      result)
    (and (table? tty) (tty :polled)) (poll-read (tty :polled) n buf timeout)
    (ev/read tty n buf timeout)))

# --- the DEC modes ---------------------------------------------------------

(defn enter-alt-screen
  "The alternate screen, with autowrap (DECAWM) off: every row is placed
  absolutely, so a wrap at the bottom-right cell can never scroll the frame."
  [out]
  (buffer/push out "\e[?1049h\e[?7l"))

(defn exit-alt-screen "Back to the primary screen, autowrap restored." [out]
  (buffer/push out "\e[?1049l\e[?7h"))

(defn enable-mouse
  "SGR mouse tracking: :cell-motion reports motion with a button held,
  :all-motion every motion.  Button-event tracking (1002) goes first in both
  modes, so a terminal that drops 1003 still tracks."
  [out mode]
  (when mode
    (buffer/push out "\e[?1002h")
    (when (= mode :all-motion) (buffer/push out "\e[?1003h"))
    (buffer/push out "\e[?1006h")))

(defn disable-mouse [out] (buffer/push out "\e[?1002l\e[?1003l\e[?1006l"))

(defn set-window-title "OSC 2: the window title, TEXT as given." [out text]
  (buffer/push out "\e]2;" text "\e\\"))

(defn reset-window-title "An empty OSC 2: the window back to whatever names it." [out]
  (buffer/push out "\e]2;\e\\"))

(defn push-window-title
  "Save the terminal's own icon and window titles on its title stack
  (XTWINOPS 22;0), before the first OSC 2; a terminal without a stack
  ignores it."
  [out]
  (buffer/push out "\e[22;0t"))

(defn pop-window-title "Hand back the titles `push-window-title' saved (XTWINOPS 23;0)." [out]
  (buffer/push out "\e[23;0t"))

(defn restore-window-title
  "The terminal's own title back: an empty OSC 2 for a terminal without a
  title stack, then the pop for one with it."
  [out]
  (reset-window-title out)
  (pop-window-title out))

(defn push-kitty-keyboard
  "The kitty keyboard's disambiguation, flag 1.  On Windows win32-input-mode
  too, which is how Windows Terminal and conhost tell Shift+Enter from
  Enter (`win32-input-text`)."
  [out]
  # xterm's modifyOtherKeys too, level 1, for a terminal (tmux among them)
  # that speaks it and not the kitty keyboard: Shift+Enter is not Enter there.
  (buffer/push out "\e[>1u" "\e[>4;1m" (if util/windows? "\e[?9001h" "")))
(defn pop-kitty-keyboard [out] (buffer/push out "\e[<u" "\e[>4m" (if util/windows? "\e[?9001l" "")))

(defn request-truecolor
  "Ask the terminal whether its SGR honors 24-bit colour: a sentinel RGB
  foreground read back with DECRQSS, and XTGETTCAP RGB, either answer
  enough; the sentinel is reset in the same write."
  [out]
  (buffer/push out "\e[0m\e[38:2:1:2:3m\eP$qm\e\\\e[0m\eP+q524742\e\\"))

(defn request-background "Ask the terminal its background colour (OSC 11)." [out]
  (buffer/push out "\e]11;?\e\\"))

(defn enter-modes
  "The modes a session runs under: cursor hidden, bracketed paste, the
  colour-scheme report (DEC 2031) and focus reports (DEC 1004)."
  [out]
  (buffer/push out "\e[?25l\e[?2004h\e[?2031h\e[?1004h"))

(defn exit-modes
  "Undo `enter-modes` in reverse: focus reports, the scheme report and
  bracketed paste off, the terminal's own cursor shape back, the cursor
  shown last."
  [out]
  (buffer/push out "\e[?1004l\e[?2031l\e[?2004l\e[0 q\e[?25h"))

(defn undo-view-modes
  "Append to OUT what undoes view-state VS's modes, as the exit path writes
  them: the mouse, the kitty keyboard, the kitty images when KITTY-IMAGES,
  the window title, the alternate screen.  VS nil assumes every mode on
  (the force-quit watchdog, which cannot know the last frame)."
  [out vs &opt kitty-images]
  (def vs (or vs {:mouse-mode true :keyboard-enhancements true :title true :alt-screen true}))
  (when (vs :mouse-mode) (disable-mouse out))
  (when (vs :keyboard-enhancements) (pop-kitty-keyboard out))
  (when kitty-images (buffer/push out "\e_Ga=d\e\\"))
  (when (vs :title) (restore-window-title out))
  (when (vs :alt-screen) (exit-alt-screen out))
  out)

(defn exit-sequence
  "The bytes the exit path writes to hand the terminal back: VS's modes
  undone (`undo-view-modes`, every mode when VS is nil), then the session's
  (`exit-modes`).  Pure: the watchdog writes them from its own thread."
  [&opt vs kitty-images]
  (def out @"")
  (undo-view-modes out vs kitty-images)
  (exit-modes out)
  (string out))

(defn apply-terminal-transitions
  "Append to OUT the mode changes between view-states PREVIOUS (nil for the
  first frame) and CURRENT: the alternate screen, the mouse mode, the
  cursor shape when a cursor appears, the kitty keyboard flags pushed when
  they come and popped when they go, the window title when it moved (the
  terminal's own pushed before the first, restored when it goes)."
  [previous current out]
  (def was (or previous @{}))
  (when (and (current :title) (not (was :title))) (push-window-title out))
  (when (and (current :title) (not= (was :title) (current :title)))
    (set-window-title out (current :title)))
  (when (and (was :title) (not (current :title))) (restore-window-title out))
  (when (and (current :alt-screen) (not (was :alt-screen))) (enter-alt-screen out))
  (when (and (was :alt-screen) (not (current :alt-screen))) (exit-alt-screen out))
  (unless (= (was :mouse-mode) (current :mouse-mode))
    (when (was :mouse-mode) (disable-mouse out))
    (enable-mouse out (current :mouse-mode)))
  (when (and (current :cursor) (not (was :cursor))) (buffer/push out "\e[1 q"))
  (when (and (current :keyboard-enhancements) (not (was :keyboard-enhancements)))
    (push-kitty-keyboard out))
  (when (and (was :keyboard-enhancements) (not (current :keyboard-enhancements)))
    (pop-kitty-keyboard out)))

# --- the clipboard ---------------------------------------------------------

(defn current-multiplexer
  "The multiplexer this process runs under: :tmux, :screen, or nil."
  []
  (cond (os/getenv "TMUX") :tmux
        (string/has-prefix? "screen" (or (os/getenv "TERM") "")) :screen))

(defn wrap-passthrough
  "SEQUENCE wrapped so MULTIPLEXER passes it to the outer terminal: tmux
  takes DCS tmux with every ESC doubled; screen takes 256-byte DCS chunks."
  [sequence &opt multiplexer]
  (case multiplexer
    :tmux (string "\ePtmux;" (string/replace-all "\e" "\e\e" sequence) "\e\\")
    :screen (string/join (seq [start :range [0 (length sequence) 256]]
                           (string "\eP" (string/slice sequence start (min (length sequence) (+ start 256))) "\e\\")))
    sequence))

(defn osc52-sequence "The OSC 52 write of CONTENT to the clipboard." [content]
  (string "\e]52;c;" (util/base64-encode content) "\e\\"))

(def clipboard-helpers
  "Each helper an argv fed the text on stdin: macOS's pasteboard, else
  Wayland's and X11's; none on Windows, where the clipboard is Windows'
  own call (`copy-text-command')."
  (case (os/which)
    :macos [["pbcopy"]]
    :windows []
    [["wl-copy"] ["xclip" "-selection" "clipboard"] ["xsel" "--clipboard" "--input"]]))

(defn copy-text-command
  "Put CONTENT on the clipboard without the terminal: on Windows through
  its own clipboard (CF_UNICODETEXT, native/ncsys.c), answering \"windows\";
  elsewhere the helper chain, answering the name of the helper that took
  it.  Nil when none did.  A helper with no display to reach exits nonzero."
  [content]
  (if (= :windows (os/which))
    (when (sys/clipboard-set-text (string content)) "windows")
    (some (fn [argv]
            (and (util/which (first argv))
                 (zero? ((util/run argv :input content) :code))
                 (first argv)))
          clipboard-helpers)))

(defn copy-to-clipboard
  "Append to OUT the OSC 52 write of CONTENT, wrapped for the MULTIPLEXER
  this process runs under (behind tmux the bare sequence goes first, then
  the wrapped one).  Answers :osc52: the sequence was written, and whether
  the terminal honours it is the terminal's to say."
  [content out &opt multiplexer]
  (def mux (if (nil? multiplexer) (current-multiplexer) multiplexer))
  (def sequence (osc52-sequence content))
  (when (= mux :tmux) (buffer/push out sequence))
  (buffer/push out (wrap-passthrough sequence mux))
  :osc52)
