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
# the process's own stdio are pipes.  Janet has no termios binding and this
# port adds no C, so raw mode and the size are set and read through stty(1)
# with the terminal as its stdin: `stty -g` saves the attributes, the raw
# set is cfmakeraw's (keeping OPOST, as upstream does), and `stty size` is
# TIOCGWINSZ.  Windows' console path (CONIN$/CONOUT$, win32-input-mode) is
# not ported: a Windows build falls back to the line-mode shell.

(import ../util)

(def terminal-device "/dev/tty")

(defn terminal-present?
  "Whether this process has a terminal to draw on."
  []
  (and (not= :windows (os/which))
       (if-let [f (try (file/open terminal-device :r+) ([_] nil))]
         (do (file/close f) true)
         false)))

(defn- stty
  "Run stty with ARGS, the terminal as its stdin.  Returns [code out]."
  [& args]
  (def tty (file/open terminal-device :r+))
  (defer (file/close tty)
    (def proc (os/spawn ["stty" ;args] :p {:in tty :out :pipe :err :pipe}))
    (def out @"")
    (def err @"")
    (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all err))
    (def code (os/proc-wait proc))
    (os/proc-close proc)
    [code (string/trim (string out))]))

(var- original-attributes "The terminal attributes before raw mode, restored on exit." nil)

(defn enter-raw-mode
  "Put the terminal in raw mode: no canonical buffering, no echo, no signal
  keys, no flow control, no CR/NL translation, 8-bit characters, one byte
  at a time; output processing kept, so a newline still carries its return."
  []
  (unless original-attributes
    (def [code saved] (stty "-g"))
    (when (zero? code) (set original-attributes saved)))
  (stty "-icanon" "-echo" "-echoe" "-echok" "-echonl" "-isig" "-iexten"
        "-ignbrk" "-brkint" "-parmrk" "-istrip" "-inlcr" "-igncr" "-icrnl" "-ixon"
        "-parenb" "cs8" "min" "1" "time" "0"))

(defn exit-raw-mode
  "Restore the attributes `enter-raw-mode` saved."
  []
  (when original-attributes
    (stty original-attributes)
    (set original-attributes nil)))

(defn terminal-size
  "The terminal's size as [width height] in cells; 80 by 24 when there is
  no terminal or it reports no size."
  []
  (def [code out] (try (stty "size") ([_] [1 ""])))
  (def parts (map scan-number (string/split " " out)))
  (if (and (zero? code) (= 2 (length parts)) (all |(and $ (pos? $)) parts))
    [(parts 1) (parts 0)]
    [80 24]))

(defn open-tty
  "A stream over the terminal, read for keys and written for frames."
  []
  (os/open terminal-device :rw))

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

(defn push-kitty-keyboard "The kitty keyboard's disambiguation, flag 1." [out] (buffer/push out "\e[>1u"))
(defn pop-kitty-keyboard [out] (buffer/push out "\e[<u"))

(defn request-truecolor
  "Ask the terminal whether its SGR honors 24-bit colour: a sentinel RGB
  foreground read back with DECRQSS, and XTGETTCAP RGB, either answer
  enough; the sentinel is reset in the same write."
  [out]
  (buffer/push out "\e[0m\e[38:2:1:2:3m\eP$qm\e\\\e[0m\eP+q524742\e\\"))

(defn request-background "Ask the terminal its background colour (OSC 11)." [out]
  (buffer/push out "\e]11;?\e\\"))

(defn enter-modes
  "The modes a session runs under: cursor hidden, bracketed paste, and the
  colour-scheme report (DEC 2031)."
  [out]
  (buffer/push out "\e[?25l\e[?2004h\e[?2031h"))

(defn exit-modes
  "Undo `enter-modes` in reverse: the scheme report and bracketed paste off,
  the terminal's own cursor shape back, the cursor shown last."
  [out]
  (buffer/push out "\e[?2031l\e[?2004l\e[0 q\e[?25h"))

(defn apply-terminal-transitions
  "Append to OUT the mode changes between view-states PREVIOUS (nil for the
  first frame) and CURRENT: the alternate screen, the mouse mode, the
  cursor shape when a cursor appears, the kitty keyboard flags pushed when
  they come and popped when they go, the window title when it moved."
  [previous current out]
  (def was (or previous @{}))
  (when (and (current :title) (not= (was :title) (current :title)))
    (set-window-title out (current :title)))
  (when (and (was :title) (not (current :title))) (reset-window-title out))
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
  Wayland's and X11's."
  (if (= :macos (os/which)) [["pbcopy"]]
    [["wl-copy"] ["xclip" "-selection" "clipboard"] ["xsel" "--clipboard" "--input"]]))

(defn copy-text-command
  "Try the helper chain with CONTENT: the name of the helper that took it,
  or nil.  A helper with no display to reach exits nonzero."
  [content]
  (some (fn [argv]
          (and (util/which (first argv))
               (zero? ((util/run argv :input content) :code))
               (first argv)))
        clipboard-helpers))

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
