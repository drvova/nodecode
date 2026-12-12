# stdin.janet -- stdin as a channel of lines, so the event loop keeps
# streaming frames while input arrives.  A pipe (rpc, mcp) is read on the
# event loop itself; a terminal is read by a blocking reader on an OS thread
# of its own (line editing needs a blocking read).
#
# SPDX-License-Identifier: MIT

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
  (ev/spawn-thread
    (forever
      (def l (if (and prompt-text tty)
               (let [b (getline prompt-text)] (if (empty? b) nil b))
               (file/read stdin :line)))
      (if (nil? l)
        (do (ev/give ch :eof) (break))
        (ev/give ch (string/trimr (string l) "\r\n")))))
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
  (if stream (stream-lines stream) (threaded-lines prompt-text tty)))
