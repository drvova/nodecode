# exec.janet -- the model's one tool, `eval`, and the helpers inside it.
#
# SPDX-License-Identifier: MIT
#
# An eval runs a cell of Janet forms in the eval environment, in a fiber of
# its own on the event loop.  The call waits up to yield_time_ms; a cell
# still running then continues in the background and the call answers
# {"status":"running","eval_id":N}.  It is never killed by that timeout.
# Its exit is reported to the session (the turn loop wakes the session with
# it), and (eval-status N) / (eval-await N) read it meanwhile.

(import ./util)
(import ./json)
(import ./registry)
(import ./evolve)
(import ./layer)
(import ./paths)
(import ./image/media)
(import ./image/fit)
(import ./image/facts)

(def limits
  @{:result-chars 32000
    :sh-output-chars 1000000
    :default-yield-ms 30000
    :max-yield-ms 600000})

(def state @{:next-id 0 :evals @{}})

(defn ctx [] (or (dyn :nc/ctx) (error "no eval context: this helper runs inside eval")))

(defn- session-cwd [] (or (get (dyn :nc/ctx) :cwd) (os/cwd)))

(defn- resolve [p] (util/resolve-path (string p) (session-cwd)))

(defn receipt
  "(receipt verb source &opt family) -- stamp what a verb was asked to do on
  the running call's result, under its metadata's \"calls\" (upstream's
  RECEIPT): the transcript names the call by it -- `Read src/x.janet',
  `Searched 'peg'' -- whatever computed the arguments.  A cell's own verb
  names its FAMILY (read, search, list, fetch, recall, poll, wait, edit,
  write, image, define, command).  Outside an eval it does nothing."
  [verb source &opt family]
  (when-let [c (dyn :nc/ctx)]
    (unless (c :calls) (put c :calls @[]))
    (array/push (c :calls) (merge {"verb" (string verb)}
                                  (if (nil? source) {} {"source" (if (number? source) source (string source))})
                                  (if family {"family" (string family)} {}))))
  nil)

# ------------------------------------------------------------------ helpers

(defn $
  "($ \"name\") -- one entry of the call's strings, exact."
  [name]
  (def strings (or (get (dyn :nc/ctx) :strings) {}))
  (def v (get strings (string name)))
  (when (nil? v) (error (string "no strings entry named " name "; the call carried: "
                                (string/join (map string (keys strings)) ", "))))
  v)

(defn- shell-argv [cmd]
  (if (indexed? cmd) (map string cmd)
    (let [sh (if util/windows? (or (util/which "sh") "sh.exe") "sh")]
      [sh "-c" (string cmd)])))

(defn sh
  "(sh \"cmd\") runs cmd through sh -c in the session's folder; (sh [\"git\" \"status\"])
  runs an argv with no shell. Returns stdout and stderr merged, with [exit N]
  when the status is not 0. :directory runs it elsewhere."
  [cmd &named directory]
  (receipt "sh" (if (indexed? cmd) (string/join (map string cmd) " ") cmd))
  (def cwd (if directory (resolve directory) (session-cwd)))
  (def [r w] (os/pipe))
  (def proc (os/spawn (shell-argv cmd) :p {:in :pipe :out w :err w :cd cwd}))
  (ev/close w)
  (ev/close (proc :in))
  (def out @"")
  (def cap (limits :sh-output-chars))
  (var killed false)
  (var exited false)
  (defer (do (unless exited (util/kill-tree proc))
             (try (os/proc-close proc) ([_] nil))
             (ev/close r))
    (while (and (not killed) (ev/read r 65536 out))
      (when (> (length out) cap)
        (set killed true)
        (util/kill-tree proc)))
    (def code (os/proc-wait proc))
    (set exited true)
    (def text (string (if killed (string (buffer/slice out 0 cap) "\n[output past " cap " characters; the command was killed]") out)))
    (if (zero? code) text (string text (if (string/has-suffix? "\n" text) "" "\n") "[exit " code "]"))))

(defn read-file
  "(read-file path) -- the file's text."
  [path]
  (receipt "read-file" path)
  (string (slurp (resolve path))))

(defn- reload-if-live
  "A write to a file this process loads from (a cell or the layer) puts its
  definitions live at once."
  [p]
  (when (and (string/has-suffix? ".janet" p)
             (string/has-prefix? (util/resolve-path (paths/cells-dir)) p))
    (def [ok err] (try (do (evolve/load-text (slurp p)) [true nil]) ([e] [false e])))
    (if ok (string "live here: " (util/basename p))
      (string "not live: " err))))

(defn write-file
  "(write-file path text) -- writes the whole file, creating parent folders."
  [path text]
  (receipt "write-file" path)
  (def p (resolve path))
  (util/mkdirp (util/dirname p))
  (spit p text)
  (def live (reload-if-live p))
  (string "wrote " p " (" (length text) " bytes)" (if live (string "; " live) "")))

(defn edit
  "(edit path old new) -- replaces the one occurrence of old. Zero or several
  occurrences is an error."
  [path old new]
  (receipt "edit" path)
  (def p (resolve path))
  (def text (string (slurp p)))
  (def n (util/count-occurrences text old))
  (case n
    0 (error (string "edit: the text to replace does not occur in " p))
    1 nil
    (error (string "edit: the text to replace occurs " n " times in " p "; give more context")))
  (def i (string/find old text))
  (spit p (string (string/slice text 0 i) new (string/slice text (+ i (length old)))))
  (def live (reload-if-live p))
  (string "edited " p (if live (string "; " live) "")))

(defn look
  "(look path) -- show yourself the image file at PATH (PNG, JPEG, GIF or
  WebP, by its bytes) and answer a one-line receipt. The image is attached
  to the turn and reaches you at the next round, after this call's result;
  it leaves the window when the turn ends while the receipt stays. An image
  past 2000 pixels a side or a provider's bytes reaches you shrunk
  (`fit-image`), and the receipt says to what, so crop a part with sh first
  when its detail matters."
  [path]
  (receipt "look" path)
  (def p (resolve path))
  (def ceiling (fit/limits :read-max-bytes))
  (def size (try (os/stat p :size) ([e] (error (string "look: cannot read " p ": " e)))))
  (def b (try (with [f (file/open p :rb)] (file/read f (if (> size ceiling) (min size 16) size)))
           ([e] (error (string "look: cannot read " p ": " e)))))
  (def media (media/media-type (or b "")))
  (unless media
    (error (string "look: " p " is not an image this verb can show: its bytes open no PNG, JPEG, GIF or WebP")))
  (when (> size ceiling)
    (error (string "look: " p " is " (fit/commas size) " bytes, over the " (fit/commas ceiling)
                   "-byte ceiling one image may take; shrink it first")))
  (def [sent sent-type sent-width sent-height]
    (try (fit/fit-image b)
      ([e] (error (string "look: " p " cannot be shown: " (fit/unfit-reason e) "; shrink or convert it first")))))
  (def c (ctx))
  (unless (c :attachments) (put c :attachments @[]))
  (array/push (c :attachments) {:type "image" :media_type sent-type :data (util/base64-encode sent)})
  # The picture's fact rides the call's result as its "image" (upstream's
  # display-fact): a channel card shows the pictures its turn looked at.
  (put c :image (facts/image-fact p b))
  (def dims (media/dimensions b))
  (string "[image: " p ", " media (if dims (string " " (dims 0) "x" (dims 1)) "") ", "
          (fit/commas (length b)) " bytes"
          (if (= sent b) ""
            (string ", sent shrunk to " sent-type " " sent-width "x" sent-height ", " (fit/commas (length sent)) " bytes"))
          "; shown to you from the next round until this turn ends]"))

# ------------------------------------------------------------- formatting

(defn show [x &opt full]
  (def s (string/format (if full "%m" "%q") x))
  (if full s (util/first-line s)))

(defn- format-result [ev]
  (def out @"")
  (each r (or (ev :receipts) []) (buffer/push out r "\n"))
  (def printed (ev :output))
  (when (pos? (length printed))
    (buffer/push out (util/truncate (string printed) 16000))
    (unless (string/has-suffix? "\n" (string printed)) (buffer/push out "\n")))
  (def vals (ev :values))
  # Upstream's shape: one form that succeeds gives its bare value; otherwise
  # each evaluated form gives a "=> value" line.
  (if (and (= 1 (ev :form-count)) (= 1 (length vals)) (not (ev :error)))
    (buffer/push out (show (vals 0) true) "\n")
    (eachp [i v] vals
      (buffer/push out "=> " (show v (= i (dec (length vals)))) "\n")))
  (when-let [err (ev :error)] (buffer/push out err "\n"))
  (util/truncate (string/trimr (string out)) (limits :result-chars)))

# ---------------------------------------------------------------- running

(defn- form-standing
  "Upstream's note on the other forms of a failed eval: which stand, which did not run."
  [ev i n]
  (def parts @[])
  (def vals (ev :values))
  (when (pos? i)
    (array/push parts
      (if (= i 1)
        (string "form 1 evaluated and stands: " (show (vals 0)))
        (string "forms 1-" i " evaluated and stand"))))
  (when (< (inc i) n)
    (array/push parts
      (if (= (+ i 2) n)
        (string "form " n " not evaluated")
        (string "forms " (+ i 2) "-" n " not evaluated"))))
  (if (empty? parts) "" (string " (" (string/join parts "; ") ")")))

(defn- run-forms
  "The body of an eval fiber: each form in turn, stopping at the first error."
  [ev forms]
  (def n (length forms))
  (put ev :form-count n)
  (var i 0)
  (def c (ev :ctx))
  (while (< i n)
    (def f (forms i))
    (def [ok v fib]
      (try [true (evolve/eval-form (evolve/rewrite (f :form) (f :text) c)) nil]
        ([e fib] [false e fib])))
    (if ok
      (do (array/push (ev :values) v)
          (put (evolve/env) '_ @{:value v}))
      (do
        (put ev :error (if (= v registry/cancel-signal)
                         (string "INTERRUPTED in form " (inc i) " of " n)
                         (string "ERROR in form " (inc i) " of " n (form-standing ev i n) ": " v)))
        (when (and fib (not= v registry/cancel-signal))
          (def frames (try (debug/stack fib) ([_] [])))
          (def where (take 4 (seq [fr :in frames
                                   :when (and (fr :name) (not= "thunk" (fr :name))
                                              (not (string/find "nodecode/" (or (fr :source) "")))
                                              (not (string/find "boot.janet" (or (fr :source) ""))))]
                               (string "  in " (fr :name) (if (fr :source-line) (string " line " (fr :source-line)) "")))))
          (unless (empty? where) (put ev :error (string (ev :error) "\n" (string/join where "\n")))))
        (set i n)))
    (++ i))
  (put ev :receipts (c :receipts)))

(defn- finish [ev status]
  (put ev :status status)
  (put ev :finished (util/now-ms))
  (put ev :result (format-result ev))
  (ev/give (ev :done) status)
  (when-let [f (get-in ev [:ctx :on-exit])]
    (when (ev :background) (try (f ev) ([e] (eprint "eval exit hook: " e))))))

(defn start
  "Start evaluating TEXT. Returns the eval record."
  [text &named strings session-id cwd on-held-failure on-exit no-keep isolation]
  (def id (++ (state :next-id)))
  (def c @{:session-id session-id :strings (or strings {}) :cwd (or cwd (os/cwd))
           :on-held-failure on-held-failure :on-exit on-exit :no-keep no-keep :eval-id id
           :receipts @[] :attachments @[] :calls @[]})
  (def output @"")
  (def ev @{:id id :session session-id :status :running :started (util/now-ms)
            :ctx c :output output :values @[] :done (ev/chan 1) :read-pos 0
            :text text})
  (put-in state [:evals id] ev)
  (def forms (try (evolve/read-cell text) ([e] (put ev :error (string e)) nil)))
  (if (nil? forms)
    (finish ev :failed)
    (let [fenv (table/setproto @{:nc/ctx c :out output :err output} (evolve/env))
          fib (fiber/new (fn []
                           (run-forms ev forms)
                           (finish ev (cond (= (ev :status) :interrupted) :interrupted
                                            (ev :error) :failed
                                            :exited)))
                         :t)]
      (fiber/setenv fib fenv)
      (put ev :fiber fib)
      (registry/watch-fiber fib)
      (ev/go fib nil)))
  ev)

(defn- take-within
  "Wait on CH at most SECONDS: its value, or :timeout."
  [ch seconds]
  (def timer (ev/go (fn [] (try (do (ev/sleep seconds) (ev/give ch :timeout)) ([_] nil)))))
  (def v (ev/take ch))
  (ev/cancel timer :done)
  v)

(defn wait
  "Wait for EV to exit, at most SECONDS. Returns its status (or :running)."
  [ev seconds]
  (if (not= :running (ev :status)) (ev :status)
    (let [ch (ev/chan 2)]
      (ev/go (fn [] (def s (ev/take (ev :done))) (ev/give (ev :done) s) (ev/give ch s)))
      (def r (take-within ch seconds))
      (if (= r :timeout) :running r))))

(defn interrupt
  "Stop the running eval ID (the soft abort).  BY says who stopped it --
  :model (eval-interrupt, the default), :operator (a surface's gesture),
  :turn (its turn was cancelled, REASON why) -- and is kept, with where its
  output stood, for the exit fact's stop document.  True when it was running."
  [id &named force by reason]
  (def ev (get-in state [:evals id]))
  (when (and ev (= :running (ev :status)) (ev :fiber))
    (put ev :stopped @{:by (or by :model) :reason reason :at (util/now-ms) :end (length (ev :output))})
    (put ev :status :interrupted)
    (ev/cancel (ev :fiber) registry/cancel-signal)
    true))

(defn run
  "The eval tool: {\"form\" \"yield_time_ms\" \"strings\"} -> [text is-error ev]."
  [args &named session-id cwd on-held-failure on-exit no-keep]
  (def form (get args "form"))
  (if (or (not (string? form)) (util/blank? form))
    ["eval needs `form`: one or more Janet forms as a string" true nil]
    (let [yield-ms (min (limits :max-yield-ms) (max 0 (or (get args "yield_time_ms") (limits :default-yield-ms))))
          ev (start form :strings (get args "strings") :session-id session-id :cwd cwd
                    :on-held-failure on-held-failure :on-exit on-exit :no-keep no-keep)
          status (wait ev (/ yield-ms 1000))]
      (if (= status :running)
        (do (put ev :background true)
            [(json/encode {"status" "running" "eval_id" (ev :id)}) false ev])
        (do
          (registry/unwatch-fiber (ev :fiber))
          [(ev :result) (truthy? (ev :error)) ev])))))

# ---------------------------------------------------------- background API

(defn- eval-of [id] (get-in state [:evals id]))

(defn list-evals []
  (receipt "list-evals" nil)
  (seq [ev :in (sort-by |($ :id) (values (state :evals)))]
    {:id (ev :id) :status (ev :status) :session (ev :session) :backgrounded (truthy? (ev :background))
     :tool-call-id (ev :tool-call-id)
     :seconds (/ (- (or (ev :finished) (util/now-ms)) (ev :started)) 1000)
     :form (util/first-line (ev :text))}))

(defn eval-status
  "Output since the last look; the value and status once exited."
  [id]
  (receipt "eval-status" id)
  (def ev (eval-of id))
  (if (nil? ev) {:status :unknown :id id}
    (let [out (ev :output)
          fresh (string (buffer/slice out (ev :read-pos)))]
      (put ev :read-pos (length out))
      (if (= :running (ev :status))
        {:id id :status :running :output fresh}
        {:id id :status (ev :status) :output fresh :result (ev :result)}))))

(defn eval-await
  "Wait for new output or the exit of eval ID (or every id of a list)."
  [id &named until-exit any timeout-ms]
  (receipt "eval-await" (if (indexed? id) (string/join (map string id) " ") id))
  (def secs (/ (or timeout-ms 240000) 1000))
  (if (indexed? id)
    (if any
      (let [ch (ev/chan (length id))]
        (each i id
          (when-let [ev (eval-of i)]
            (ev/go (fn [] (wait ev secs) (ev/give ch i)))))
        (take-within ch secs)
        (map eval-status id))
      (do (each i id (when-let [ev (eval-of i)] (wait ev secs)))
          (map eval-status id)))
    (let [ev (eval-of id)]
      (if (nil? ev) {:status :unknown :id id}
        (do
          (if until-exit (wait ev secs)
            (let [start-len (length (ev :output)) deadline (+ (util/monotonic) secs)]
              (while (and (= :running (ev :status))
                          (= start-len (length (ev :output)))
                          (< (util/monotonic) deadline))
                (wait ev 0.1))))
          (eval-status id))))))

(defn eval-wait-until
  "Run CMD through sh until it exits 0."
  [cmd &named interval-ms timeout-ms directory]
  (def interval (/ (max 100 (min 60000 (or interval-ms 2000))) 1000))
  (def timeout (/ (min 86400000 (or timeout-ms 240000)) 1000))
  (def t0 (util/monotonic))
  (var attempts 0)
  (var result nil)
  (var last-out "")
  (var last-code nil)
  (while (nil? result)
    (++ attempts)
    (def out (sh cmd :directory directory))
    (def m (peg/match ~(* (thru "[exit ") (<- :d+) "]" -1) out))
    (set last-code (if m (scan-number (m 0)) 0))
    (set last-out out)
    (cond (zero? last-code) (set result :matched)
          (> (- (util/monotonic) t0) timeout) (set result :timeout)
          (ev/sleep interval)))
  {:status result :attempts attempts :elapsed-ms (math/floor (* 1000 (- (util/monotonic) t0)))
   :exit-code last-code :output last-out})

# ------------------------------------------------------------- tool spec

(def tool-spec
  {"name" "eval"
   # upstream's eval description (exec.lisp), said of Janet
   "description" (string "Evaluate Janet forms in the running organism and return their printed values: one => line per form, only the last value prints in full. "
                         "(sh \"ls -la\") runs a shell command and returns its output. "
                         "(edit path ($ \"old\") ($ \"new\")) with strings {\"old\": \"<the text now in the file>\", \"new\": \"<its replacement>\"} replaces the one occurrence of old in the file; "
                         "(write-file path ($ \"text\")) with strings {\"text\": \"<the whole file>\"} writes a whole file, parents created. "
                         "$ takes an entry's name, never the text itself. (look path) shows you an image file. "
                         "Text dense with backslashes, double quotes or newlines goes in the strings object, whichever verb takes it, "
                         "or into the form as a long string: ``text`` holds every byte up to the matching run of backticks, nothing escaped; "
                         "a shell command carrying a heredoc goes there whole: strings {\"script\": \"...\"} with (sh ($ \"script\")). "
                         "Definitions you make at top level (defn, def, var, defmacro, define-hook, define-memory, define-skill) "
                         "are live at once and kept in your layer across restarts. "
                         "A snippet's opening # line is its note, kept past eviction: write what you would resume from. "
                         "When you use eval for work, begin the form with one concise leading # progress comment naming what you are about to do; "
                         "this comment becomes the live activity label in channel cards and the TUI. "
                         "(help :eval) has the rest.")
   "input_schema" {"type" "object"
                   "properties" {"form" {"type" "string" "description" "One or more Janet forms, evaluated in order."}
                                 "yield_time_ms" {"type" "integer" "description" "Milliseconds to wait before the form continues in the background (never killed; the harness reads its exit to you when it lands). Default 30000, max 600000; also bounds an (eval-await N) park."}
                                 "strings" {"type" "object" "additionalProperties" {"type" "string"}
                                            "description" "Named literal texts sent beside the form, as {\"old\": \"...\"}: the form reads each by its key, ($ \"old\"), exactly as sent, with only JSON escaping. A key is a short name you choose, never the text."}}
                   "required" ["form"]}})

# ---------------------------------------------------------------- exposure

(evolve/expose '$ $ "One entry of the call's strings.")
(evolve/expose 'sh sh (get (dyn 'sh) :doc))
(evolve/expose 'read-file read-file "The file's text.")
(evolve/expose 'write-file write-file "Write the whole file.")
(evolve/expose 'edit edit "Replace the one occurrence of old with new.")
(evolve/expose 'look look "Attach an image to the turn.")
(evolve/expose 'receipt receipt "Stamp what a verb did on the call's result, for the transcript's words.")
(evolve/expose 'list-evals list-evals "This image's evals.")
(evolve/expose 'eval-status eval-status "Output since the last look; the result once exited.")
(evolve/expose 'eval-await eval-await "Wait for new output or the exit.")
(evolve/expose 'eval-await-all (fn [ids] (eval-await ids)) "Wait for every listed eval to exit.")
(evolve/expose 'eval-await-any (fn [ids] (eval-await ids :any true)) "Wait for the first among them.")
(evolve/expose 'eval-interrupt (fn [id &named force] (interrupt id :force force)) "Abort an eval.")
(evolve/expose 'eval-wait-until eval-wait-until "Run cmd until it exits 0.")
(evolve/expose 'held-definitions registry/held-definitions "Definitions waiting for a first run.")
(evolve/expose 'revert (fn [name] (registry/revert! name)) "Put back the previous definition.")
(evolve/expose 'definition-text evolve/definition-text "The live definition's text.")
(evolve/expose 'definition-location evolve/definition-location "Where a definition lives.")
(evolve/expose 'hook (fn [name key f] (registry/add-hook! name key f)) "Live-only advice around a function.")
