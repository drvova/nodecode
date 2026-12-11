# takeover.janet -- whether a foreign harness's gateway is running.
#
# SPDX-License-Identifier: MIT
#
# Everything else in the import reads files.  This reads the box: whether
# the harness whose home is being imported runs its gateway -- its systemd
# user unit up, or a process running it -- because two long-pollers on one
# bot token fight.  The unit is a worlds-table field (:takeover-unit).
#
# Upstream also STOPS that gateway (systemctl --user disable --now) so its
# bots answer from here, and watches for it to go to turn the held sections
# on.  The Janet port runs no channel adapter, so it never stops another
# harness: a bot found running lands off, as upstream's --keep-running
# lands it, and the report says so.

(import ../util)
(import ./text)

(def unit-up-states
  "The `systemctl is-active' words for a unit that is up or on its way
  through a restart."
  ["active" "activating" "deactivating" "reloading" "refreshing"])

(defn systemd-unit-state
  "UNIT's `systemctl --user is-active' word, or nil where there is no systemctl."
  [unit]
  (when (util/which "systemctl")
    (def r (try (util/run ["systemctl" "--user" "is-active" unit]) ([_] nil)))
    (def out (and r (util/trim (r :out))))
    (unless (util/blank? out) out)))

(defn command-lines
  "[[PID COMM ARGV] ...] for every process but this one, from /proc."
  []
  (def own (os/getpid))
  (seq [entry :in (try (os/dir "/proc") ([_] @[]))
        :let [pid (and (all text/digit? entry) (scan-number entry))]
        :when (and pid (not= pid own))
        :let [cmdline (try (slurp (string "/proc/" pid "/cmdline")) ([_] ""))
              argv (filter |(not (empty? $)) (string/split "\0" cmdline))]
        :when (not (empty? argv))]
    [pid (util/trim (try (slurp (string "/proc/" pid "/comm")) ([_] ""))) argv]))

(defn- program-name [word]
  (def base (string/ascii-lower (util/basename word)))
  (if-let [m (peg/match ~(* (<- (to (* "." (+ "exe" "cmd" "bat") -1))) "." (+ "exe" "cmd" "bat") -1) base)]
    (m 0) base))

(defn- split-on [s chars]
  (filter |(not (empty? $)) (peg/match ~(any (+ (<- (some (if-not (set ,chars) 1))) 1)) s)))

(def- interpreter
  (peg/compile ~(* (+ (* "node" (? "js")) "bun" "deno" (* "python" (any (+ :d "."))) (* "pypy" (any (+ :d ".")))
                      "sh" "bash" "dash" "zsh") -1)))

(defn gateway-command?
  "Whether a process runs UNIT's gateway, read from its ARGV -- its words,
  or one line of them -- and COMM, the name the kernel keeps for it: named
  as the unit is, or running the unit's program whose first word is the
  unit's verb (`gateway' in openclaw-gateway.service), with nothing after
  the verb but an option or `run'."
  [argv unit &opt comm]
  (def joined (string? argv))
  (def words (if joined (split-on argv " \t\n") argv))
  (def stem (string/ascii-lower (string/slice unit 0 (or (string/find ".service" unit) (length unit)))))
  (def cut (find-index |(index-of $ [46 45]) stem))
  (def program (string/slice stem 0 (or cut (length stem))))
  (def verb (when cut (string/slice stem (inc cut))))
  (def comm (when comm (string/ascii-lower comm)))
  (def base (when (not (empty? words)) (program-name (first words))))
  (defn ours? [parts]
    (some |(or (= $ program) (string/has-prefix? (string program "_") $) (string/has-prefix? (string program "-") $)) parts))
  (defn verb-first? [args]
    (def args (map string/ascii-lower args))
    (var skip false)
    (var answer nil)
    (eachp [i word] args
      (cond skip (set skip false)
            (index-of word ["-p" "--profile"]) (set skip true)
            (not (string/has-prefix? "-" word))
            (let [nxt (get args (inc i))]
              (set answer (and (= word verb) (or (nil? nxt) (string/has-prefix? "-" nxt) (= nxt "run"))))
              (break))))
    answer)
  (defn interpreted [options]
    (var skip false)
    (var answer [[] [] false])
    (eachp [i word] options
      (def after (slice options (inc i)))
      (cond
        skip (set skip false)
        (= word "-m") (do (set answer [(split-on (string/ascii-lower (or (first after) "")) "/.") (slice after (min 1 (length after))) false]) (break))
        (index-of word ["-c" "-e" "--eval"])
        (let [code (if joined after (if (empty? after) [] [(first after)]))]
          (set answer [(peg/match ~(any (+ (<- (some (+ (range "az" "09") (set "_-")))) 1)) (string/ascii-lower (string/join code " ")))
                       (if joined after (slice after (min 1 (length after))))
                       joined])
          (break))
        (index-of word ["-X" "-W" "-Q" "-r" "--require" "--import" "--loader"]) (set skip true)
        (not (string/has-prefix? "-" word))
        (do (set answer [(split-on (string/ascii-lower word) "/.") after false]) (break))))
    answer)
  (truthy?
    (when base
      (or (= base stem)
          (and comm (= comm (string/slice stem 0 (min 15 (length stem)))))
          (let [[parts args run-on] (if (peg/match interpreter base) (interpreted (slice words 1)) [[base] (slice words 1) false])]
            (and (or (ours? parts) (and comm (= comm program)))
                 (or (nil? verb)
                     (if run-on
                       (some (fn [i] (and (string/has-suffix? ")" (args i)) (verb-first? (slice args (inc i)))))
                             (range (length args)))
                       (verb-first? args))
                     (some (fn [i] (and (= verb (parts i)) (= "run" (get parts (inc i))))) (range (length parts))))))))))

(defn units-running
  "What says one of UNITS's harnesses is up on this box, one line each --
  the systemd user unit up or passing through a restart, and every process
  that runs its gateway -- or an empty array."
  [units]
  (def out @[])
  (each unit units
    (def state (systemd-unit-state unit))
    (when (index-of state unit-up-states)
      (array/push out (string "systemd user unit " unit " is " state))))
  (unless (empty? units)
    (each [pid comm argv] (command-lines)
      (when (some |(gateway-command? argv $ comm) units)
        (array/push out (string "pid " pid ": " (text/one-line (if (string? argv) argv (string/join argv " ")) 80 "…"))))))
  out)

(var *running-probe*
  "The function the plan asks whether a foreign gateway runs, called with
  the units to look for; a test replaces it."
  units-running)
