# A janet-compatible command-line program, compiled by janetc like any program. It follows
# cli-main in Janet's src/boot/boot.janet, running scripts by dofile, the REPL by repl and -e
# code by eval-string. janetc builds it once into its cache and bakes its path into every program as
# (dyn :executable); see janetc/README.md.

(import ./lineedit :as le)
# The scripts' module cache has no module of this program.
(table/clear module/cache)

# Scripts, -e code and the REPL run in environments whose prototype is root-env, so the
# dynamic bindings cli-main sets with setdyn (its fiber's environment is root-env) go there.
# Stack traces leave out this program's frames, as Janet leaves out cli-main's.
(setdyn :janetc-boot-frames true)
(defn- setroot [k v] (put root-env k v))
(def args (array/slice (dyn :args) 1))
(setroot :args args)
(setroot :executable (dyn :executable))

(var should-repl false)
(var no-file true)
(var quiet false)
(var raw-stdin false)
(var handleopts true)
(var exit-on-error true)
(var compile-only false)
(var expect-image false)

# As cli-main, an empty value counts as unset. JANET_PATH is read as any program's is: its
# first entry is (dyn :syspath), and module/paths has the others.
(defn- getenv-alias [name]
  (def x (os/getenv name))
  (if (= x "") nil x))
(var profile (getenv-alias "JANET_PROFILE"))
(defn- apply-color [colorize]
  (setroot :pretty-format (if colorize "%.20Q" "%.20q"))
  (setroot :err-color (if colorize true))
  (setroot :doc-color (if colorize true)))
(apply-color (and (not (getenv-alias "NO_COLOR")) (os/isatty stdout) (os/isatty stderr)))

# cli-main's own environment: -e and -E code runs in it and -l imports into it. A script and
# the REPL each get a fresh environment whose prototype is this one, as cli-main's make-env.
(def env (make-env))
# -e code runs in cli-main's own environment in janet, so dyn and macex in it see its defs.
(fiber/setenv (fiber/current) env)

(defn- usage []
  (print "usage: " (dyn :executable "janet") " [options] script args...")
  (print
    ```
    Options are:
      --help (-h)             : Show this help
      --version (-v)          : Print the version string
      --stdin (-s)            : Use raw stdin instead of getline like functionality
      --eval (-e) code        : Evaluate some code for side effects
      --expression (-E) code arguments... : Evaluate an expression as a short-fn with arguments
      --debug (-d)            : Set the debug flag in the REPL
      --repl (-r)             : Enter the REPL after running all scripts
      --noprofile (-R)        : Disables loading profile.janet when JANET_PROFILE is present
      --persistent (-p)       : Keep on executing if there is a top-level error (persistent)
      --quiet (-q)            : Hide logo (quiet)
      --flycheck (-k)         : Compile scripts but do not execute (flycheck)
      --syspath (-m) syspath  : Set system path for loading global modules
      --compile (-c) source output : Compile janet source code into an image
      --image (-i)            : Load the script argument as an image file instead of source code
      --nocolor (-n)          : Disable ANSI color output in the REPL
      --color (-N)            : Enable ANSI color output in the REPL
      --library (-l) lib      : Use a module before processing more arguments
      --tool (-t) lib args... : Use a module before processing more arguments, and then call it's `main` function
      --lint-warn (-w) level  : Set the lint warning level - default is "normal"
      --lint-error (-x) level : Set the lint error level - default is "none"
      --install (-b) dirpath  : Install a bundle from a directory
      --reinstall (-B) name   : Reinstall a bundle by bundle name
      --uninstall (-u) name   : Uninstall a bundle by bundle name
      --update-all (-U)       : Reinstall all installed bundles
      --prune (-P)            : Uninstall all bundles that are orphaned
      --list (-L)             : List all installed bundles
      --do-hook (-z) hooks... : Run software lifecycle hooks from the ./bundle module
      --                      : Stop handling options
    ```)
  (os/exit 0))

(defn- run-main [env subargs]
  (when-let [main (module/value env 'main true)]
    (def guard (if (get env :debug) :ydt :y))
    (defn wrap-main [&]
      (main ;subargs))
    (def f (fiber/new wrap-main guard env))
    (var res nil)
    (while (fiber/can-resume? f)
      (set res (resume f res))
      (when (not= :dead (fiber/status f))
        ((debugger-on-status env) f res)))
    (break true))
  false)

(defn- run-image [path subargs]
  (set no-file false)
  (def env (load-image (slurp path)))
  (put env :args subargs)
  (run-main env subargs))

(defn- run-source [path subargs]
  (set no-file false)
  (def env (make-env env))
  (put env :args subargs)
  (if compile-only
    (flycheck path :exit exit-on-error :env env)
    (do
      (dofile path :exit exit-on-error :env env)
      (run-main env subargs))))

# Line editing for the REPL, as shell.c's getline: on a terminal (stdin a tty, TERM not dumb)
# lines are edited in raw mode with history and tab completion; otherwise, as shell.c's
# simpleline, a plain line is read and no prompt is shown. With -s the prompt goes to stdout
# and a plain line is read, as boot.janet's getstdin.
(def- history (le/new-history))
(var- builtin-names nil)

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
          (unless builtin-names (set builtin-names (janetc/builtin-names)))
          (when-let [ms (le/complete st env (> below 0) builtin-names)]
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

(defn- read-line [ps env]
  (cond
    raw-stdin (do (out ps) (file/read stdin :line))
    (and (os/isatty stdin) (le/editing-supported? (os/getenv "TERM")))
    (let [r (tty-getline ps env)]
      (if (= r false) (file/read stdin :line) r))
    (file/read stdin :line)))

(defn- run-repl []
  (def env (make-env env))
  (unless quiet
    (print "Janet " janet/version "-" janet/build " " (os/which) " - janetc"))
  (flush)
  (defn getprompt [p]
    (when-let [custom-prompt (get env *repl-prompt*)] (break (custom-prompt p)))
    (def [line] (parser/where p))
    (string "repl:" line ":" (parser/state p :delimiters) "> "))
  (defn getchunk [buf p]
    (def line (read-line (getprompt p) env))
    (if (= line :cancel) line (if line (buffer/push buf line))))
  (when profile
    (dofile profile :exit true :env env)
    (put env :current-file nil))
  (repl getchunk nil env))

(defn- lint-level [i]
  (def x (in args (+ i 1)))
  (or (scan-number x) (keyword x)))

(def- long-to-short
  {"-help" "h" "-version" "v" "-stdin" "s" "-eval" "e" "-expression" "E" "-debug" "d"
   "-repl" "r" "-persistent" "p" "-quiet" "q" "-flycheck" "k" "-nocolor" "n" "-color" "N"
   "-library" "l" "-lint-warn" "w" "-lint-error" "x" "-noprofile" "R" "-syspath" "m"
   "-compile" "c" "-image" "i" "-tool" "t" "-install" "b" "-reinstall" "B" "-uninstall" "u"
   "-update-all" "U" "-list" "L" "-prune" "P" "-bundle-hook" "z"})

(def- handlers
  {"h" (fn [i] (usage) (os/exit 0) 1)
   "v" (fn [i] (print janet/version "-" janet/build) (os/exit 0) 1)
   "s" (fn [i] (set raw-stdin true) (set should-repl true) 1)
   "r" (fn [i] (set should-repl true) 1)
   "i" (fn [i] (set expect-image true) 1)
   "R" (fn [i] (set profile nil) 1)
   "m" (fn [i] (setroot :syspath (in args (+ i 1))) 2)
   "c" (fn [i]
         (def path (in args (+ i 1)))
         (def e (dofile path))
         (def output-path
           (if (< (+ i 2) (length args))
             (in args (+ i 2))
             (string (if (string/has-suffix? ".janet" path) (string/slice path 0 -7) path)
                     ".jimage")))
         (spit output-path (make-image e))
         (set no-file false)
         3)
   "t" (fn [i]
         (set should-repl false)
         (set no-file false)
         (def lib (in args (+ i 1)))
         (def tool-env (require lib :exit exit-on-error))
         (def subargs (tuple/slice args (+ i 2)))
         (put tool-env :args subargs)
         (assertf (run-main tool-env subargs) "no main found for module %s" lib)
         math/inf)
   "p" (fn [i] (set exit-on-error false) 1)
   "q" (fn [i] (set quiet true) 1)
   "k" (fn [i] (set compile-only true) (set exit-on-error false) 1)
   "n" (fn [i] (apply-color false) 1)
   "N" (fn [i] (apply-color true) 1)
   "-" (fn [i] (set handleopts false) 1)
   "l" (fn [i]
         (import* (in args (+ i 1)) :prefix "" :exit exit-on-error)
         2)
   "e" (fn [i]
         (set no-file false)
         (eval-string (in args (+ i 1)))
         2)
   "E" (fn [i]
         (set no-file false)
         (def subargs (array/slice args (+ i 2)))
         (def thunk (compile ~(short-fn ,(parse (in args (+ i 1))) E-expression) env))
         (if (function? thunk)
           ((thunk) ;subargs)
           (error (get thunk :error)))
         math/inf)
   # The bundle flags, as cli-main's: errors are not caught (not even with -p), and like
   # cli-main's they stop the REPL from starting unless -r or -s asked for it.
   "b" (fn [i] (bundle/install (in args (+ i 1))) (set no-file false) 2)
   "B" (fn [i] (bundle/reinstall (in args (+ i 1))) (set no-file false) 2)
   "u" (fn [i] (bundle/uninstall (in args (+ i 1))) (set no-file false) 2)
   "P" (fn [i] (bundle/prune) (set no-file false) 1)
   "U" (fn [i] (bundle/update-all) (set no-file false) 1)
   "L" (fn [i] (each l (bundle/list) (print l)) (set no-file false) 1)
   "z" (fn [i]
         (set no-file false)
         (def m (require "./bundle" :exit exit-on-error))
         (for j (inc i) (length args)
           (def hook (module/value m (symbol (get args j))))
           (unless hook (errorf "no hook found for %V" (get args j)))
           (hook))
         math/inf)
   "d" (fn [i] (setroot :debug true) (setroot :redef true) 1)
   "w" (fn [i] (setroot :lint-warn (lint-level i)) 2)
   "x" (fn [i] (setroot :lint-error (lint-level i)) 2)})

(defn- dohandler [n i]
  (def h (in handlers (get long-to-short n n)))
  (if h
    (h i)
    (do (print "unknown flag -" n) (usage))))

(var i 0)
(def lenargs (length args))
(while (< i lenargs)
  (def arg (in args i))
  (cond
    (and handleopts (string/has-prefix? "-" arg))
    (+= i (dohandler (string/slice arg 1) i))
    (do
      (def subargs (array/slice args i))
      (if expect-image (run-image arg subargs) (run-source arg subargs))
      (set i lenargs))))

(when (or should-repl no-file)
  (if compile-only
    (flycheck stdin :source :stdin :exit exit-on-error)
    (run-repl)))
