# bench.janet -- measure a nodecode build end to end through `nodecode rpc`,
# the protocol both the SBCL original and this port speak, against the mock
# provider (no network, no model time).
#
#   janet bench/bench.janet --name janet --bin build/nodecode [--runs 20] [--lang janet|lisp]
#
# Prints one JSON object of measurements. Every number is measured here;
# nothing is estimated.
#
# SPDX-License-Identifier: MIT

(import /nodecode/util)
(import /nodecode/json)
(import /test/mock)

# ------------------------------------------------------------ helpers

(defn now [] (os/clock :monotonic))
(defn median [xs] (def s (sorted xs)) (if (empty? s) nil (s (math/floor (/ (length s) 2)))))
(defn pct [xs p] (def s (sorted xs)) (if (empty? s) nil (s (min (dec (length s)) (math/floor (* p (length s)))))))
(defn ms [x] (when x (/ (math/round (* x 100000)) 100)))

(defn proc-status
  "VmRSS and VmHWM of PID in KiB."
  [pid]
  (def text (util/slurp-or (string "/proc/" pid "/status") ""))
  (defn field [lbl]
    (def l (find |(string/has-prefix? (string lbl ":") $) (util/lines text)))
    (when l (scan-number (first (string/split " " (string/trim (string/slice l (inc (length lbl)))))))))
  {:rss (field "VmRSS") :hwm (field "VmHWM")})

(defn organism-of
  "The organism serving HOME: the process running `serve --store HOME/...`.
  Matched by its command line, not its executable: upstream re-executes
  itself from a warm heap image under ~/.cache/nodecode, under a `setsid`
  wrapper whose command line matches too -- the organism is the largest."
  [home]
  (def matches
    (seq [d :in (os/dir "/proc") :when (scan-number d)
          :let [pid (scan-number d)
                argv (string/split "\0" (util/slurp-or (string "/proc/" pid "/cmdline") ""))]
          :when (and (index-of "serve" argv)
                     (some |(string/has-prefix? (string home "/") $) argv))]
      pid))
  (last (sort-by |(or ((proc-status $) :rss) 0) matches)))

# ------------------------------------------------------------ an rpc client

(defn rpc-open [argv env]
  (def p (os/spawn [;argv "rpc"] :pe (merge (os/environ) env {:in :pipe :out :pipe :err :pipe})))
  (def frames (ev/chan 100000))
  (def buf @"")
  (ev/go (fn []
           (try
             (forever
               (if-let [i (string/find "\n" buf)]
                 (let [line (string (buffer/slice buf 0 i)) rest (buffer/slice buf (inc i))]
                   (buffer/clear buf) (buffer/push buf rest)
                   (when-let [f (try (json/decode line) ([_] nil))] (ev/give frames [(now) f])))
                 (unless (ev/read (p :out) 65536 buf) (break))))
             ([_] nil))
           (ev/give frames nil)))
  (ev/go (fn [] (def e @"") (try (ev/read (p :err) :all e) ([_] nil))
           (unless (empty? e) (eprint "[rpc " (p :pid) " stderr] " e))))
  @{:proc p :frames frames
    :send (fn [obj] (ev/write (p :in) (string (json/encode obj) "\n")))})

(defn ftype [f]
  (if (= "session_stream_event" (get-in f ["payload" "type"]))
    (get-in f ["payload" "frame" "event" "type"])
    (get-in f ["payload" "type"])))

(defn take-until [c pred &opt seconds]
  (ev/with-deadline (or seconds 120)
    (var hit nil)
    (while (nil? hit)
      (def x (ev/take (c :frames)))
      (when (nil? x) (error "rpc ended"))
      (when (pred (x 1)) (set hit x)))
    hit))

(defn run-turn
  "One prompt on C. Returns {:total :first-delta :result} in seconds."
  [c text]
  (def t0 (now))
  ((c :send) {"type" "start_turn" "request" {"prompt" text}})
  (var tid nil)
  (var first-delta nil)
  (var result nil)
  (take-until c (fn [f]
                  (def ty (ftype f))
                  (cond
                    (and (= ty "gateway_turn_command_result") (nil? tid))
                    (do (set tid (get-in f ["payload" "result" "response" "turn_id"])) false)
                    (and (= ty "item_delta") (nil? first-delta)) (do (set first-delta (now)) false)
                    (= ty "turn.tool_result")
                    (do (set result (get-in f ["payload" "frame" "event" "payload" "result"])) false)
                    (index-of ty ["turn.completed" "turn.failed" "turn.cancelled"])
                    (= tid (get-in f ["payload" "frame" "turn_id"] (get-in f ["payload" "frame" "event" "metadata" "turn_id"])))
                    false)))
  {:total (- (now) t0) :first-delta (when first-delta (- first-delta t0)) :result result})

# ------------------------------------------------------------ the run

(defn main [_ & args]
  (def o @{:runs 20 :lang "janet" :clients 8 :per-client 5})
  (var i 0)
  (while (< i (length args))
    (case (args i)
      "--name" (put o :name (args (inc i)))
      "--bin" (put o :bin (args (inc i)))
      "--script" (put o :script (args (inc i)))
      "--runs" (put o :runs (scan-number (args (inc i))))
      "--lang" (put o :lang (args (inc i)))
      "--clients" (put o :clients (scan-number (args (inc i)))))
    (+= i 2))
  (def bin (util/resolve-path (o :bin)))
  # --script runs the source with BIN as the interpreter: [BIN SCRIPT].
  (def argv (if (o :script) [bin (util/resolve-path (o :script))] [bin]))
  (def home (string "/tmp/nodecode-bench/" (o :name)))
  (util/rm-rf home)
  (util/mkdirp home)
  (def m (mock/start))
  (spit (util/path-join home "config.jsonc")
        (json/encode {"general" {"default_model" {"provider" "mock" "model" "m1" "effort" "off"}}
                      "providers" {"mock" {"sdk" "anthropic" "base_url" (m :url) "api_key" "k"}}
                      "update" {"mode" "off"}
                      "cache_warming" {"mode" "off"}}))
  (def env {"NODECODE_HOME" home "NODECODE_UPDATE" "off" "NODECODE_MODELS_CATALOG_URL" ""})
  (def out @{"name" (o :name) "binary" bin "binary_bytes" (os/stat bin :size)})

  # Cold start of the executable itself.
  (def vs (seq [_ :range [0 10]]
            (def t0 (now))
            (util/run [;argv "--version"] :env env)
            (- (now) t0)))
  (put out "version_ms_median" (ms (median vs)))

  # Cold start to the first frame: rpc starts the organism, which boots.
  (def t0 (now))
  (def c (rpc-open argv env))
  (take-until c |(= "session_stream_resumed" (ftype $)) 120)
  (put out "rpc_first_frame_ms" (ms (- (now) t0)))
  (ev/sleep 3)
  (def organism (organism-of home))
  (put out "organism_pid_found" (truthy? organism))
  (when organism (put out "idle_rss_kib" ((proc-status organism) :rss)))

  # Sequential text turns: turn latency and time to the first streamed delta.
  # Answers must not repeat a passage: upstream's loop guard voids a stream
  # that does and retries it, which would measure the guard, not the turn.
  (def text (string/join (seq [i :range [0 40]] (string "word" i)) " "))
  (each _ (range (+ 2 (o :runs))) (array/push (m :script) {:text text}))
  (def turns (seq [_ :range [0 (+ 2 (o :runs))]] (run-turn c "say something")))
  (def warm (slice turns 2))
  (put out "turn_ms_median" (ms (median (map |($ :total) warm))))
  (put out "turn_ms_p95" (ms (pct (map |($ :total) warm) 0.95)))
  (put out "first_delta_ms_median" (ms (median (filter identity (map |($ :first-delta) warm)))))

  # Turns with one evaluation each: the eval's cost is the difference.
  (def eval-form "(+ 1 2)")
  (each _ (range (o :runs))
    (array/push (m :script) {:tools [{:name "eval" :input {"form" eval-form}}]})
    (array/push (m :script) {:text "ok"}))
  (def evs (seq [_ :range [0 (o :runs)]] (run-turn c "evaluate")))
  (put out "eval_turn_ms_median" (ms (median (map |($ :total) evs))))
  (put out "eval_result_sample" (get (first evs) :result))

  # Concurrency: CLIENTS sessions, each PER-CLIENT turns, all at once; the
  # mock streams 40 chunks 5 ms apart per answer (200 ms of streaming).
  (def n (* (o :clients) (o :per-client)))
  (each _ (range n) (array/push (m :script) {:text (string/join (seq [i :range [0 35]] (string "piece" i)) " ") :chunk-delay 0.005}))
  (def clients (seq [_ :range [0 (o :clients)]] (rpc-open argv env)))
  (each cl clients (take-until cl |(= "session_stream_resumed" (ftype $)) 60))
  (def tc0 (now))
  (def done (ev/chan (length clients)))
  # A client whose organism dies reports it instead of leaving the run waiting.
  (each cl clients (ev/go (fn [] (ev/give done (try (do (repeat (o :per-client) (run-turn cl "go")) :ok)
                                                    ([e] (string "a client failed: " e)))))))
  (repeat (length clients) (let [r (ev/take done)] (unless (= :ok r) (error r))))
  (def wall (- (now) tc0))
  (put out "concurrent_turns" n)
  (put out "concurrent_wall_ms" (ms wall))
  (put out "concurrent_turns_per_s" (/ (math/round (* 100 (/ n wall))) 100))
  (put out "serial_streaming_floor_ms" (* n 200))
  (when organism (put out "peak_rss_kib" ((proc-status organism) :hwm)))

  # A full garbage collection, measured inside the organism by its own eval.
  (def gc-form (if (= "lisp" (o :lang))
                 "(let ((t0 (get-internal-real-time))) (sb-ext:gc :full t) (/ (- (get-internal-real-time) t0) (/ internal-time-units-per-second 1000000)))"
                 "(let [t0 (os/clock :monotonic)] (gccollect) (math/round (* 1e6 (- (os/clock :monotonic) t0))))"))
  (array/push (m :script) {:tools [{:name "eval" :input {"form" gc-form}}]})
  (array/push (m :script) {:text "ok"})
  (put out "full_gc_eval_result" (get (run-turn c "gc") :result))
  (when organism (put out "rss_after_gc_kib" ((proc-status organism) :rss)))

  (each cl clients (ev/close (get-in cl [:proc :in])) (os/proc-wait (cl :proc)))
  (ev/close (get-in c [:proc :in]))
  (os/proc-wait (c :proc))
  ((m :close))
  (print (json/encode out 2))
  (os/exit 0))
