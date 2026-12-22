# channel-kit/status.janet -- the /channels status surface, the adapter's
# voice, supervised laps and the one-organism-per-token lease.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (status.lisp, supervise.lisp and
# cell.lisp's lease). One live-only status table per adapter; a change of
# STATE is the adapter speaking -- its row goes out as a standing notice
# under the section's key, so every attached shell sees "telegram: running,
# connected" the moment it connects. A transport loop runs as repeated laps
# under one supervising fiber: a failed lap backs off, a :fatal one stops.

(def adapter-status
  "channel-id -> status table (:state :connected :detail :last-event-at-ms
  :delivered-count :sessions :soul :last-rejection)."
  @{})

(defn channel-notice-key [channel-id] (string "channels." channel-id))

(defn channel-status-line
  "One adapter's row: state, connected, sessions, delivered, soul, detail."
  [channel-id status]
  (string channel-id ": " (string (or (status :state) :unknown))
          (if (status :connected) ", connected" "")
          (if-let [n (status :sessions)] (string ", " n " session" (if (= n 1) "" "s")) "")
          (if-let [n (status :delivered-count)] (string ", " n " delivered") "")
          (if-let [s (status :soul)] (string ", soul " s) "")
          (if-let [d (status :detail)] (string " — " d) "")))

(defn channel-status [channel-id] (table/clone (or (adapter-status channel-id) @{})))

(defn set-channel-status
  "Merge FIELDS (key value ...) into CHANNEL-ID's status. A :state that
  differs from the last one is announced as a standing notice."
  [channel-id & fields]
  (def current (or (adapter-status channel-id) @{}))
  (def before (current :state))
  (each [k v] (partition 2 fields) (put current k v))
  (put adapter-status channel-id current)
  (def after (current :state))
  (when (and (not= before after) (index-of after [:running :degraded :stopped :refused :unconfigured]))
    (organism/notice (channel-status-line channel-id current)
                     :level (case after
                              :stopped :error :refused :error
                              :degraded :warning
                              :unconfigured :quiet
                              :info)
                     :key (channel-notice-key channel-id)))
  nil)

(defn note-delivery
  "Record one delivery attempt: success bumps :delivered-count and clears
  :detail; failure leaves the reason in :detail."
  [channel-id delivered err &opt context]
  (if delivered
    (set-channel-status channel-id :detail nil
                        :delivered-count (inc (or ((channel-status channel-id) :delivered-count) 0)))
    (do (tasks/log channel-id " delivery" (if context (string " to " context) "") " failed: " err)
      (set-channel-status channel-id :detail err))))

(defn clear-channel-status [channel-id]
  (put adapter-status channel-id nil)
  (organism/notice nil :key (channel-notice-key channel-id)))

(defn clear-all-channel-status []
  (each id (keys adapter-status) (clear-channel-status id)))

(defn channels-status-report
  "The /channels answer: one line per adapter, sorted."
  []
  (if (empty? adapter-status)
    "no channel adapters running"
    (string/join (seq [id :in (sort (keys adapter-status))] (channel-status-line id (adapter-status id))) "\n")))

(defn channels-json
  "Every adapter's status as a page reads it; TEXT what a verb just said."
  [&opt text]
  (def out @{"channels"
             (seq [id :in (sort (keys adapter-status)) :let [s (adapter-status id)]]
               (def row @{"id" id "state" (string (or (s :state) :unknown)) "connected" (truthy? (s :connected))})
               (each [k name] [[:last-event-at-ms "last_event_at_ms"] [:detail "detail"]
                               [:last-rejection "last_rejection"] [:delivered-count "delivered"]
                               [:sessions "sessions"] [:soul "soul"]]
                 (unless (nil? (s k)) (put row name (s k))))
               row)})
  (when text (put out "text" text))
  out)

# ------------------------------------------------------------ supervise

(def lap-backoff-cap-seconds 5)

(defn lap-backoff-seconds
  "Seconds to wait after the FAILURES-th failed lap in a row: a quarter
  second doubling, capped."
  [failures]
  (min (* 0.25 (math/pow 2 (dec failures))) lap-backoff-cap-seconds))

(defn go-quiet
  "Run F in a new fiber that a cancel with :stopped ends without a word;
  any other error it raises is logged under NAME."
  [name f]
  (ev/go (fn [] (try (f) ([e fib] (unless (= e :stopped)
                                     (tasks/log name " fiber: " e)
                                     (debug/stacktrace fib e "")))))))

(defn last-heard-ms
  "When ADAPTER's platform was last heard while connected -- this lane's
  word, else the mark kept in FILE -- or nil when it never was."
  [adapter file]
  (or (adapter :heard-until-ms)
      (let [text (try (slurp file) ([_] nil))
            n (and text (scan-number (string/trim text)))]
        (when (number? n) n))))

(defn socket-error-text "The words of E, raised by a WebSocket that did not open." [e]
  (cond (and (dictionary? e) (e :websocket-refused)) (e :websocket-refused)
        (and (dictionary? e) (e :websocket-error)) (e :websocket-error)
        (string e)))

(defn start-supervised
  "Run LAP-FN, (fn [stop?] verdict), repeatedly in a fiber named NAME until
  stopped. A verdict of :stop ends quietly, :fatal ends with one warning, a
  number waits that many seconds; a raised lap backs off (ON-DEGRADED is
  called with its error). Returns the stop thunk."
  [name lap-fn &named on-degraded stop-grace-seconds]
  (default stop-grace-seconds 5)
  (var stopping false)
  (def wake (ev/chan 1))
  (def done (ev/chan 1))
  (def stop? (fn [] stopping))
  (defn pause [seconds]
    (when (pos? seconds)
      (try (ev/with-deadline seconds (ev/take wake)) ([_] nil))))
  (def fiber
    (go-quiet name
      (fn []
        (var failures 0)
        (defer (ev/give done true)
          (while (not stopping)
            (def verdict
              (try (let [v (lap-fn stop?)] (set failures 0) v)
                ([e]
                  (++ failures)
                  (unless stopping
                    (tasks/log name " lap raised (attempt " failures "): " (refusal-text e))
                    (when on-degraded (try (on-degraded e) ([_] nil))))
                  (lap-backoff-seconds failures))))
            (cond
              (= verdict :stop) (break)
              (= verdict :fatal) (do (tasks/log name " stopped permanently") (break))
              (number? verdict) (pause verdict)))))))
  (fn []
    (set stopping true)
    (ev/give wake true)
    (def finished (try (ev/with-deadline stop-grace-seconds (ev/take done)) ([_] nil)))
    (unless finished
      (try (ev/cancel fiber :stopped) ([_] nil)))
    true))

# ------------------------------------------------------------ the lease

(var lease-directory
  "Where a lane's token lease lives: one lock file per token hash, shared by
  every profile on this machine, so two organisms never poll one bot."
  nil)

(defn- leases-dir [] (or lease-directory (util/path-join (paths/cache-dir) "leases")))

(def- held-leases
  "Token hash -> channel id, for the leases this process holds: an OS lock
  is per process, so a second lane here on the same token is refused here."
  @{})

(defn take-channel-lease
  "Hold the lease on SECTION's token for lane ID: a lock file named by the
  token's hash, and beside it (.holder) this profile and pid. Returns [lock
  path hash], nil for a section without a token; a token another holds
  refuses."
  [id section]
  (def token (or (try (resolve-channel-secret section "token") ([_] nil))
                 (try (resolve-channel-secret section "bot_token") ([_] nil))))
  (when token
    (def dir (leases-dir))
    (util/mkdirp dir)
    (def hash (util/sha256-hex token))
    (def path (util/path-join dir hash))
    (def holder-path (string path ".holder"))
    (def here (held-leases hash))
    (def lock (and (nil? here) (sys/try-lock path)))
    (unless lock
      (def holder (if here
                    (string "profile " (paths/profile-name) ", pid " (os/getpid) " (channels." here ")")
                    (util/trim (or (util/slurp-or holder-path) ""))))
      (config-error "channels." id ": this bot token is held by "
                    (if (empty? holder) "another organism" holder)
                    " — one organism per token; stop that one, or give this profile a token of its own"))
    (put held-leases hash id)
    # The holder's words go beside the lock: closing any other descriptor
    # of the lock file would let an fcntl lock go.
    (try (spit holder-path (string "profile " (paths/profile-name) ", pid " (os/getpid) "\n")) ([_] nil))
    [lock path hash]))

(defn release-channel-lease [lease]
  (when lease
    (put held-leases (lease 2) nil)
    (try (sys/unlock (lease 0)) ([_] nil)))
  nil)
