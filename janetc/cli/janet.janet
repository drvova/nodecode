# A janet-compatible command-line program, compiled by janetc like any program: boot.janet's
# cli-main (lib/janet/prelude.janet) with the line editor of shell.c's getline. janetc builds it
# once into its cache and bakes its path into every program as (dyn :executable); see
# janetc/README.md.

(import ./lineedit :as le)
# The scripts' module cache has no module of this program.
(table/clear module/cache)
# Stack traces leave out this program's frames, as Janet leaves out cli-main's.
(setdyn :janetc-boot-frames true)

# Line editing for the REPL, as shell.c's getline: on a terminal (stdin a tty, TERM not dumb)
# lines are edited in raw mode with history and tab completion; otherwise, as shell.c's
# simpleline, a plain line is read and no prompt is shown. With -s the prompt goes to stdout
# and a plain line is read, as boot.janet's getstdin.
(def- history (le/new-history))

(defn- out [& xs] (file/write stdout (string ;xs)) (file/flush stdout))
(defn- err-out [& xs] (file/write stderr (string ;xs)) (file/flush stderr))

(defn- tty-getline
  "One line edited on the terminal: the line with its newline, nil at end of input, or
  :cancel. false when the terminal cannot be put in raw mode."
  [ps env]
  (if-let [saved (janetc/tty :raw)]
   (do
    (def st (le/new-state history))
    (var cols (janetc/tty :cols))
    (var below 0)
    (defn clearlines []
      (repeat below (err-out "\e[1B\e[999D\e[K"))
      (when (> below 0) (err-out "\e[" below "A\e[999D") (set below 0)))
    (defn show-below [text rows]
      (clearlines)
      (err-out text)
      (set below rows)
      (err-out "\e[" below "A"))
    (defn refresh [] (out (le/render ps st cols)))
    (out (string/slice ps 0 (min (length ps) (max 0 (- cols 16)))))
    (var result nil)
    (var reading true)
    (while reading
      (def c (janetc/tty :read))
      (def action (if c (le/feed st c) :eof))
      (case action
        :done (do (clearlines) (le/finish st) (set result (string (st :buf) "\n")) (set reading false))
        :eof (do (clearlines) (le/abandon st) (set reading false))
        :cancel (do (clearlines) (le/abandon st) (set result :cancel) (set reading false))
        :interrupt (do (clearlines) (le/abandon st) (janetc/tty :restore saved) (janetc/tty :signal :int)
                     (set result :cancel) (set reading false))
        :stop (do (clearlines) (janetc/tty :restore saved) (janetc/tty :signal :stop)
                (janetc/tty :raw) (refresh))
        :clear (do (out "\e[H\e[2J") (refresh))
        :complete
        (do
          (when-let [ms (le/complete st env (> below 0))]
            (def [text rows] (le/format-matches ms cols))
            (show-below text rows))
          (refresh))
        :doc
        (do
          (while (le/symbol-char? (get (st :buf) (st :pos))) (put st :pos (+ 1 (st :pos))))
          (def entry (get env (symbol (le/symprefix st))))
          (when (and (table? entry) (string? (get entry :doc)))
            (def lines (string/split "\n" (entry :doc)))
            (show-below (string "\n\n" (string/join (map |(string "    " $) lines) "\n") "\n")
                        (+ 2 (length lines))))
          (refresh))
        (refresh)))
    (janetc/tty :restore saved)
    (err-out "\n")
    result)
   false))

(put root-env :janetc-line-editor
     (fn [ps env]
       (if (and (os/isatty stdin) (le/editing-supported? (os/getenv "TERM"))) (tty-getline ps env) false)))
# As in janet, cli-main's own environment is root-env.
(def args (array/slice (dyn :args) 1))
(fiber/setenv (fiber/current) root-env)
(cli-main args)
