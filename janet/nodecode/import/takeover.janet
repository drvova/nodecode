# takeover.janet -- the one thing a foreign harness running is allowed to mean.
#
# SPDX-License-Identifier: MIT
#
# Everything else in the import reads files.  This reads the box: whether
# the harness whose home is being imported runs its gateway -- its systemd
# user unit up, or a process running it -- and, because two long-pollers on
# one bot token fight, stopping it so its bots answer from here.  The unit is
# a worlds-table field (:takeover-unit).
#
# Only a request somebody made stops it: `nodecode import WORLD' asks first,
# --yes is the answer given ahead, and --keep-running leaves it running.
#
# The watch is the other half.  An import that leaves that gateway running
# -- --keep-running, a process outside its unit, a stop that failed -- lands
# each bot's section off and puts it on the held record (plan.janet); the
# watch, in the serving organism, looks every few seconds, and once the
# foreign gateway has been gone for two looks running turns the held
# sections on and restarts their channel cells.  One way: the held record is
# gone, and a harness started again later finds its bots taken.

(import ../util)
(import ../paths)
(import ../config)
(import ../cells)
(import ../organism)
(import ../tasks)
(import ./text)
(import ./worlds)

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
  "The function the plan and the watch ask whether a foreign gateway runs,
  called with the units to look for; a test replaces it."
  units-running)

# --- stopping it ------------------------------------------------------------------

(defn systemctl
  "`systemctl --user ARGS' as [EXIT-CODE STDERR-OR-NIL]; a systemctl that
  cannot run at all is a refusal."
  [& args]
  (def r (try (util/run ["systemctl" "--user" ;args])
           ([e] (text/fail "could not run systemctl: " (text/error-text e)))))
  (def err (string/trimr (or (r :err) "") "\n"))
  [(r :code) (unless (empty? err) err)])

(defn stop-unit
  "Stop UNIT and check that it is down -- the bots are free now -- then
  disable it, so nothing starts it again at the next login to fight for
  them.  Answers one line saying what was done."
  [unit]
  (let [[code err] (systemctl "stop" unit)]
    (unless (= code 0)
      (text/fail "systemctl --user stop " unit " failed (" code ")" (if err (string ": " err) ""))))
  (def state (systemd-unit-state unit))
  (when (index-of state unit-up-states)
    (text/fail unit " is still " state " after systemctl --user stop"))
  (let [[code err] (systemctl "disable" unit)]
    (if (= code 0)
      (string unit " stopped and disabled")
      (string unit " stopped, but disabling it failed (" code ")" (if err (string ": " err) "")
              " — it may start again at the next login"))))

(var *gateway-stop*
  "The function a takeover calls to stop a foreign gateway, called with the
  unit; a test replaces it."
  stop-unit)

# --- the channel cells ------------------------------------------------------------

(defn ensure-cell
  "The channel cell NAME installed, loaded and started afresh, so it reads
  its section as just written: a shipped cell not yet installed is installed
  (and the cells it requires with it), an installed one reloaded.  Answers
  its record; a cell that does not load is a refusal.  A section that lands
  off (\"enabled\": false) leaves the cell loaded and vetoed (:disabled),
  starting nothing, as upstream's vetoed section does."
  [name]
  (unless (cells/shipped name) (text/fail "this build ships no " name " cell"))
  (def rec (if (util/dir? (util/path-join (paths/cells-dir) name))
             (cells/reload-cell name)
             (cells/install name)))
  (unless (index-of (get rec :status) [:loaded :disabled])
    (text/fail name " failed to load: " (util/first-line (string (or (get rec :error) (get rec :status))))))
  rec)

(var *ensure-cell*
  "What an import and the watch call to start a channel cell, with its
  name; a test replaces it."
  ensure-cell)

# --- the held record --------------------------------------------------------------
# The bots an import left off because another harness's gateway ran them,
# one platform per line under this home's import/ directory.  An import's
# action writes it; the watch below reads it and hands the bots over.

(defn held-path [] (paths/home "import" "held"))

(defn held-platforms
  "The platforms on the held record, oldest first."
  []
  (def text (util/slurp-or (held-path)))
  (if text (filter |(not (empty? $)) (string/split "\n" (util/trim text))) @[]))

(defn write-held
  "PLATFORMS as the held record; none deletes it."
  [platforms]
  (def p (held-path))
  (if (empty? platforms)
    (when (util/exists? p) (os/rm p))
    (util/write-atomic p (string (string/join platforms "\n") "\n")))
  platforms)

(defn set-held
  "PLATFORM onto the held record when HELD, off it otherwise."
  [platform held]
  (def others (filter |(not= platform $) (held-platforms)))
  (write-held (if held [;others platform] others)))

# --- the watch --------------------------------------------------------------------

(def absent-looks
  "Looks in a row that must find no foreign gateway before the bots move."
  2)

(def watch-seconds "Seconds between the watch's looks." 5)

(def watch-state @{:absent 0 :task nil :serving false})

(defn- capitalized [s] (string (string/ascii-upper (string/slice s 0 1)) (string/slice s 1)))

(defn watch-step
  "One look at the held bots: none held -> :idle; the foreign gateway up ->
  :waiting; gone for fewer than `absent-looks' looks in a row -> :gone; gone
  that long -> every held section handed over -> :handed."
  []
  (cond
    (empty? (held-platforms))
    (do (put watch-state :absent 0) :idle)
    # Every takeover unit this build knows: the record says a bot is held, not by whom.
    (not (empty? (*running-probe* (filter truthy? (map |($ :takeover-unit) worlds/agent-worlds)))))
    (do (put watch-state :absent 0) :waiting)
    (< (get (put watch-state :absent (inc (watch-state :absent))) :absent) absent-looks) :gone
    (do
      (put watch-state :absent 0)
      # Held sections on (one changed meanwhile left as it is), the record cleared.
      (config/invalidate)
      (def on (seq [platform :in (held-platforms)
                    :let [section (config/get-in ["channels" platform])]
                    :when (and (dictionary? section) (= false (get section "enabled")))]
                (config/set-in! ["channels" platform "enabled"] true)
                platform))
      (write-held [])
      (unless (empty? on)
        (def names (string/join (map capitalized on) " and "))
        (def many (> (length on) 1))
        (try
          (do (each platform on (*ensure-cell* (string "channel-" platform)))
            (organism/notice (string "the other gateway stopped: the " names " bot" (if many "s" "")
                                     " now answer" (if many "" "s") " from nodecode")))
          ([e] (organism/notice (string "the other gateway stopped and the " names " bot" (if many "s are" " is")
                                        " on in the config, but the channel cell did not restart: " (text/error-text e)
                                        " — nodecode gateway setup " (first on) " tries again")
                                :level :warning))))
      :handed)))

(defn start-watch
  "Watch the held bots from this process.  SERVING marks the process as the
  organism serving this home -- only it watches; nothing held, or a watch
  already running, starts nothing.  The first look is at once: a gateway
  stopped while nothing watched is owed its hand-over now.  Answers the
  watch's task or nil."
  [&named serving]
  (when serving (put watch-state :serving true))
  (def running (watch-state :task))
  (when (and (watch-state :serving)
             (not (empty? (held-platforms)))
             (not (and running (= :running (running :status)))))
    (put watch-state :absent 0)
    (put watch-state :task
         (tasks/spawn "import-watch"
                      (fn []
                        (forever
                          (when (index-of (watch-step) [:idle :handed]) (break))
                          (ev/sleep watch-seconds)))))))

(var *start-watch*
  "What an applied import calls to watch the held bots; a test replaces it."
  start-watch)
