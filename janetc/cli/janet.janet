# A janet-compatible command-line program, compiled by janetc like any program. It follows
# cli-main in Janet's src/boot/boot.janet, running scripts and -e code through janetc's runtime
# eval. janetc builds it once into its cache and bakes its path into every program as
# (dyn :executable); see janetc/README.md.

# Scripts, -e code and the REPL run in environments whose prototype is root-env, so the
# dynamic bindings cli-main sets with setdyn (its fiber's environment is root-env) go there.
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

# JANET_PATH and JANET_PROFILE as cli-main reads them: an empty value counts as unset. The
# first JANET_PATH entry becomes (dyn :syspath); janetc has no module/paths to add the others
# to, but its run-time module search already looks in every JANET_PATH entry after the syspath.
(defn- getenv-alias [name]
  (def x (os/getenv name))
  (if (= x "") nil x))
(when-let [jp (getenv-alias "JANET_PATH")]
  (def path-sep (if (index-of (os/which) [:windows :mingw]) ";" ":"))
  (setroot :syspath (first (string/split path-sep jp))))
(var profile (getenv-alias "JANET_PROFILE"))

# Every -e, -l and script shares one environment, as they share cli-main's in janet.
(def env (make-env))

(defn- report [err]
  (eprint "error: " (if (string? err) err (describe err)))
  (flush))

(defn- guarded
  "Runs thunk; a top-level error ends the program unless -p or -k turned exit-on-error off."
  [thunk]
  (if exit-on-error
    (thunk)
    (try (thunk) ([err] (report err)))))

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
      -                       : Read the script from stdin
    ```)
  (os/exit 0))

(defn- run-main
  "Calls the environment's main function with the script arguments, as boot.janet's run-main."
  [e subargs]
  (when-let [entry (get e 'main)
             main (get entry :value)]
    (when (function? main) (main ;subargs) true)))

(def- defining '{defn true defn- true defmacro true defmacro- true import true use true})

(defn- flycheck-source
  "Compiles every form of src without running it. Function and macro definitions and imports
  are run so later forms can refer to them; a form that does not compile is reported."
  [src where]
  (def p (parser/new))
  (parser/consume p src)
  (parser/eof p)
  (while (parser/has-more p)
    (def form (parser/produce p))
    (def f (compile form env))
    (cond
      (not (function? f)) (eprint where ": compile error: " (get f :error))
      (and (tuple? form) (get defining (first form))) (guarded f))))

(defn- run-image [path subargs]
  (set no-file false)
  (guarded (fn []
             (def e (load-image (slurp path)))
             (put e :args subargs)
             (run-main e subargs))))

(defn- run-source [src where subargs]
  (set no-file false)
  (put env :args subargs)
  (if compile-only
    (flycheck-source src where)
    (guarded (fn []
               (put env :current-file where)
               (eval-string src env)
               (run-main env subargs)))))

(defn- repl-print [x]
  (printf (dyn :pretty-format "%q") x)
  (flush))

(defn- repl []
  (unless quiet
    (print "Janet " janet/version "-" janet/build " " (os/which) " - janetc"))
  (flush)
  (when profile
    (put env :current-file profile)
    (eval-string (slurp profile) env)
    (put env :current-file nil))
  (def p (parser/new))
  (var line-no 1)
  (var done false)
  (while (not done)
    (unless raw-stdin
      (prin "repl:" line-no ":" (parser/state p :delimiters) "> ")
      (flush))
    (def line (file/read stdin :line))
    (if (nil? line)
      (do (parser/eof p) (set done true))
      (do (++ line-no) (parser/consume p line)))
    (when (= (parser/status p) :error)
      (report (parser/error p))
      (parser/flush p))
    (while (parser/has-more p)
      (def form (parser/produce p))
      (try (repl-print (eval form env))
        ([err] (report err))))))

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
  {"h" (fn [i] (usage) 1)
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
         (guarded (fn []
                    (def tool-env (require lib))
                    (def subargs (tuple/slice args (+ i 2)))
                    (put tool-env :args subargs)
                    (assertf (run-main tool-env subargs) "no main found for module %s" lib)))
         math/inf)
   "p" (fn [i] (set exit-on-error false) 1)
   "q" (fn [i] (set quiet true) 1)
   "k" (fn [i] (set compile-only true) (set exit-on-error false) 1)
   "n" (fn [i] (setroot :pretty-format "%.20Q") 1)
   "N" (fn [i] (setroot :pretty-format "%.20M") 1)
   "-" (fn [i] (set handleopts false) 1)
   "l" (fn [i]
         (def lib (in args (+ i 1)))
         (guarded (fn [] (eval ~(import* ,lib :prefix "") env)))
         2)
   "e" (fn [i]
         (set no-file false)
         (guarded (fn [] (eval-string (in args (+ i 1)) env)))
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
    (and handleopts (= arg "-"))
    (do
      (run-source (file/read stdin :all) "stdin" (array/slice args i))
      (set i lenargs))
    (and handleopts (string/has-prefix? "-" arg))
    (+= i (dohandler (string/slice arg 1) i))
    (do
      (def subargs (array/slice args i))
      (if expect-image (run-image arg subargs) (run-source (slurp arg) arg subargs))
      (set i lenargs))))

(when (or should-repl no-file)
  (if compile-only
    (flycheck-source (file/read stdin :all) "stdin")
    (repl)))
