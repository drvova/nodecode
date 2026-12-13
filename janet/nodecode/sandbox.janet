# sandbox.janet -- isolated evaluation for code that must not run with the
# organism's authority.
#
# SPDX-License-Identifier: MIT
#
# A mutable environment is not a security boundary: in-process code can
# reach anything the process can.  Untrusted evaluation therefore runs in a
# separate worker process (`nodecode worker`) that:
#   - starts from a fresh environment holding no organism state, store,
#     tokens or keys (the environment variables are scrubbed too),
#   - calls Janet's `sandbox` before reading any form, dropping the
#     capabilities its policy forbids -- enforced by the Janet runtime in C,
#     irreversible for the life of the process,
#   - runs under a memory limit and a wall-clock deadline after which the
#     parent kills it.  On Linux the limit is sh's `ulimit -v` (address
#     space), set before the worker execs; macOS enforces none of that, and
#     the worker watches its own footprint (sys/memory-cap).  On Windows the worker puts itself
#     in a job object of its own (sys/job-confine: committed memory, no
#     clipboard or other desktop reach, its children ended with it) as the
#     first thing it does, before it reads the request: nothing it is asked
#     to evaluate runs outside the job, and a job cannot be left.  (Created
#     suspended and assigned by the parent would also hold, but the parent
#     needs os/spawn's pipes; the worker is this program, trusted until it
#     reads a form, so its own confinement is as early as the parent's.)
# Policies:
#   pure      no files, network, subprocesses, FFI, env, threads, natives
#   readonly  pure, but files may be read
#   offline   files read and written, subprocesses allowed; no network or FFI
#   none      a separate process with no capability drops (state isolation only)

(import ./util)
(import ./json)
(import ./sys)

(def default-memory-mb "A worker's memory bound when none is asked for." 1024)

(def policies
  {"pure" [:fs :net :subprocess :ffi :env :threads :modules :sandbox :chroot :signal :unmarshal :exit]
   "readonly" [:fs-write :fs-temp :net :subprocess :ffi :env :threads :modules :sandbox :chroot :signal :unmarshal :exit]
   "offline" [:net :ffi :env :threads :modules :sandbox :chroot :signal :unmarshal :exit]
   "none" []})

(defn- caps [policy]
  (or (policies policy) (error (string "no sandbox policy " policy))))

# ----------------------------------------------------------- the worker

(defn- worker-env [policy]
  (def e (make-env))
  (def strings @{})
  (put e '$ @{:value (fn [n] (or (get strings n) (error (string "no strings entry " n))))})
  # The runtime, not this table, decides whether a read is allowed.
  (put e 'read-file @{:value (fn [p] (string (slurp p)))})
  [e strings])

(defn worker-main
  "Serve evaluations on stdin/stdout, one JSON object a line, under POLICY."
  [policy]
  # Windows: the job first, before a byte of the request is read; macOS,
  # which enforces no `ulimit -v': the footprint watcher.
  (def mb (or (scan-number (or (os/getenv "NODECODE_WORKER_MEMORY_MB") "")) default-memory-mb))
  (cond util/windows? (sys/job-confine mb)
        (= :macos (os/which)) (sys/memory-cap mb))
  (def [e strings] (worker-env policy))
  (def cs (caps policy))
  # Read the whole request before dropping capabilities: stdin stays usable.
  (def line (file/read stdin :line))
  (def req (when line (json/decode line)))
  # Move to the session's folder while that is still allowed.
  (when-let [d (and req (req "cwd"))] (os/cd d))
  (unless (empty? cs) (sandbox ;cs))
  (when req
    (table/clear strings)
    (eachp [k v] (or (req "strings") {}) (put strings k v))
    (def out @"")
    (def values @[])
    (var err nil)
    (def forms (try (let [p (parser/new)] (parser/consume p (req "form")) (parser/eof p)
                      (seq [_ :iterate (parser/has-more p)] (parser/produce p)))
                 ([x] (set err (string "parse error: " x)) [])))
    (with-dyns [:out out :err out]
      (var i 0)
      (while (and (nil? err) (< i (length forms)))
        (def f (forms i))
        (def [ok v] (try [true (let [c (compile f e)] (if (function? c) (c) (error (c :error))))]
                      ([x] [false x])))
        (if ok (array/push values (string/format "%q" v))
          (let [n (length forms)
                parts (filter truthy?
                              [(cond (= i 1) (string "form 1 evaluated and stands: " (values 0))
                                     (> i 1) (string "forms 1-" i " evaluated and stand"))
                               (cond (= (+ i 2) n) (string "form " n " not evaluated")
                                     (< (+ i 2) n) (string "forms " (+ i 2) "-" n " not evaluated"))])]
            (set err (string "ERROR in form " (inc i) " of " n
                             (if (empty? parts) "" (string " (" (string/join parts "; ") ")"))
                             ": " v))))
        (++ i)))
    (print (json/encode {"output" (string out) "values" values "error" err "forms" (length forms)}))
    (flush)))

# ----------------------------------------------------------- the parent

(defn run
  "Evaluate FORM in a fresh worker under POLICY. SELF is the argv that starts
  this program. Returns [text is-error]."
  [self form &named strings policy seconds memory-mb cwd]
  (def policy (or policy "readonly"))
  (caps policy)
  (def argv [;self "worker" "--policy" policy])
  (def limited (if (and (not util/windows?) (util/which "sh"))
                 ["sh" "-c" (string "ulimit -v " (* 1024 (or memory-mb default-memory-mb)) " 2>/dev/null; exec \"$@\"") "sh" ;argv]
                 argv))
  (def env @{"PATH" (or (os/getenv "PATH") "") "HOME" (or (os/getenv "HOME") "")
             "NODECODE_WORKER" "1"
             # Windows' bound is the worker's own job (worker-main).
             "NODECODE_WORKER_MEMORY_MB" (string (or memory-mb default-memory-mb))})
  # Run from source, the program finds its modules relative to its root;
  # the worker moves to CWD itself once loaded.
  (def script (find |(string/has-suffix? ".janet" $) self))
  (def root (if script (util/dirname (util/dirname (util/resolve-path script))) (or cwd (os/cwd))))
  (def proc (os/spawn limited :pe (merge (util/windows-floor env) {:in :pipe :out :pipe :err :pipe :cd root})))
  (def out @"")
  (def errb @"")
  (def [ok v]
    (try
      (ev/with-deadline (or seconds 30)
        (ev/write (proc :in) (string (json/encode {"form" form "strings" (or strings {}) "cwd" (util/resolve-path (or cwd (os/cwd)))}) "\n"))
        (ev/close (proc :in))
        (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all errb))
        [true (os/proc-wait proc)])
      ([e] (try (os/proc-kill proc true) ([_] nil)) [false e])))
  (try (os/proc-close proc) ([_] nil))
  (cond
    (not ok) [(string "isolated eval stopped: " (if (= v :timeout) "it ran past its deadline" v)) true]
    (let [line (util/trim (last (filter |(string/has-prefix? "{" $) (util/lines out))))
          r (try (json/decode line) ([_] nil))]
      (if (nil? r)
        [(string "isolated eval failed (exit " v "): " (util/truncate (string errb out) 2000)) true]
        (let [text (string (r "output")
                           (if (and (= 1 (r "forms")) (= 1 (length (r "values"))) (not (r "error")))
                             (first (r "values"))
                             (string/join (map |(string "=> " $) (r "values")) "\n"))
                           (if (r "error") (string "\n" (r "error")) "")
                           "\n[isolated: policy " policy "; nothing here is kept or touches the organism]")]
          [(string/trim text) (truthy? (r "error"))])))))
