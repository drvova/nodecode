# stdin.janet -- stdin as a channel: a blocking reader on an OS thread of
# its own, so the event loop keeps streaming frames while a line is typed.
#
# SPDX-License-Identifier: MIT

(defn lines
  "A thread channel of stdin's lines (strings without the newline), then :eof.
  With PROMPT and a terminal, lines are read with editing (getline)."
  [&opt prompt-text]
  (def ch (ev/thread-chan 64))
  (def tty (os/isatty stdin))
  (ev/spawn-thread
    (forever
      (def l (if (and prompt-text tty)
               (let [b (getline prompt-text)] (if (empty? b) nil b))
               (file/read stdin :line)))
      (if (nil? l)
        (do (ev/give ch :eof) (break))
        (ev/give ch (string/trimr (string l) "\r\n")))))
  ch)
