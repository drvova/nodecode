# stdin.janet -- stdin as a channel of lines, so the event loop keeps
# streaming frames while input arrives.  A pipe (rpc, mcp) is read on the
# event loop itself; a terminal is read by a blocking reader on an OS thread
# of its own (line editing needs a blocking read).
#
# SPDX-License-Identifier: MIT

(import ./sys)

(defn- stream-lines
  "Stdin that is a pipe or a file, read on the event loop: no thread."
  [stream]
  (def ch (ev/chan 64))
  (ev/go (fn []
           (def buf @"")
           (var going true)
           (while going
             (if-let [i (string/find "\n" buf)]
               (let [line (string (buffer/slice buf 0 i)) rest (buffer/slice buf (inc i))]
                 (buffer/clear buf) (buffer/push buf rest)
                 (ev/give ch (string/trimr line "\r")))
               (unless (try (ev/read stream 65536 buf) ([_] nil))
                 (unless (empty? buf) (ev/give ch (string/trimr (string buf) "\r\n")))
                 (set going false))))
           (ev/give ch :eof)))
  ch)

(defn- threaded-lines
  "A terminal's lines, read on an OS thread; with PROMPT-TEXT, with editing."
  [prompt-text tty]
  (def ch (ev/thread-chan 64))
  # Windows: a pipe read on a thread is read through a handle of this
  # process's own, and what it starts gets NUL for stdin: a child given the
  # pipe would block at its start until the next line (sys/stdin-private).
  (def source (or (when (and (not tty) (= :windows (os/which))) (sys/stdin-private)) stdin))
  (ev/spawn-thread
    (forever
      (def l (if (and prompt-text tty)
               (let [b (getline prompt-text)] (if (empty? b) nil b))
               (file/read source :line)))
      (if (nil? l)
        (do (ev/give ch :eof) (break))
        (ev/give ch (string/trimr (string l) "\r\n")))))
  ch)

(defn- console-lines
  "Windows: the console's lines, read on an OS thread as the console's own
  UTF-16 (sys/console-read-line, cooked: echoed and edited by the console),
  PROMPT-TEXT written before each.  A read a Ctrl-C cut short is read again:
  the Ctrl-C itself is the control handler's (term/console-events)."
  [prompt-text]
  (def ch (ev/thread-chan 64))
  (ev/spawn-thread
    (forever
      (when prompt-text (prin prompt-text) (flush))
      (def l (sys/console-read-line))
      (cond
        (= l :interrupt) (when prompt-text (print))
        (nil? l) (do (ev/give ch :eof) (break))
        (ev/give ch l))))
  ch)

(defn- device-lines
  "The lines of the terminal at PATH, read on an OS thread, PROMPT-TEXT
  written before each: the line shell whose stdin was a pipe."
  [prompt-text path]
  (def ch (ev/thread-chan 64))
  (ev/spawn-thread
    (def f (file/open path :r))
    (forever
      (when prompt-text (eprin prompt-text) (eflush))
      (def l (and f (file/read f :line)))
      (if (nil? l)
        (do (ev/give ch :eof) (break))
        (ev/give ch (string/trimr (string l) "\r\n")))))
  ch)

(defn lines
  "A channel of stdin's lines (strings without the newline), then :eof;
  with FROM, a terminal's path, that terminal's instead."
  [&opt prompt-text from]
  (when from (break (device-lines prompt-text from)))
  (def tty (os/isatty stdin))
  (def stream (when (and (not tty) (not= :windows (os/which)))
                (try (os/open "/dev/stdin" :r) ([_] nil))))
  (cond
    stream (stream-lines stream)
    # Windows' console is read as the console: Janet's getline reads bytes
    # in its code page, and a Ctrl-C there ends the read as end of input.
    # Asked of the handle itself (GetFileType): the console's CONIN$ can be
    # there while stdin is a pipe, which is read as before.
    (and tty (= :windows (os/which)) (nil? (sys/windows-stdin-kind)) (sys/console-mode :in))
    (console-lines prompt-text)
    (threaded-lines prompt-text tty)))
