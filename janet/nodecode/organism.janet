# organism.janet -- the process-wide state of one running organism: its
# store, its live listeners, its notices board.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./paths)

(def version "0.9.0-janet")

(def state
  @{:store nil
    :started (util/now-ms)
    :live @[]          # (fn [frame]) for non-durable frames
    :notices @{}       # key -> {:text :level}
    :boot @{}          # what the boot loaded and skipped
    :help-topics @[]}) # [topic summary text] the running cells put on the manual

(defn store [] (or (state :store) (error "the organism's store is not open")))

(def note-seconds
  "How long the note the organism last said is said to a client that
  attaches (upstream's *organism-note-seconds*)."
  600)

(defn note
  "The words the organism last said of itself (restart.janet's say-note)
  while they are fresh, else nil."
  []
  (when-let [[words at] (state :note)]
    (when (< (- (os/time) at) note-seconds) words)))

(defn on-live [f] (array/push (state :live) f) (fn [] (put state :live (filter |(not= $ f) (state :live)))))

(defn publish
  "Send a non-durable frame payload to every live listener."
  [payload &opt session-id]
  (each f (state :live)
    (try (f payload session-id) ([e] (eprint "live listener: " e)))))

(defn notice
  "Say TEXT to the operator. With :key it stands until replaced or cleared
  with a nil text."
  [text &named level key]
  (def level (or level :info))
  (when key
    (if (nil? text) (put-in state [:notices key] nil)
      (put-in state [:notices key] {:text text :level level})))
  (publish @{"type" "organism.notice" "text" text "level" level "key" key})
  text)

(defn set-help-topic
  "Put TOPIC (a keyword) on the manual: (help TOPIC) answers TEXT (a string,
  or a function of no arguments answering one), and the system prompt's help
  lines list SUMMARY. A nil SUMMARY takes TOPIC off. Returns TOPIC."
  [topic summary &opt text]
  (def kept (filter |(not= topic ($ 0)) (state :help-topics)))
  (put state :help-topics (if summary (array/push (array ;kept) [topic summary text]) (array ;kept)))
  topic)

(defn help-topic
  "TOPIC's text as a cell put it on the manual, or nil."
  [topic]
  (when-let [entry (find |(= topic ($ 0)) (state :help-topics))]
    (def text (entry 2))
    (if (function? text) (text) (or text (entry 1)))))

# ----------------------------------------------------------- keep running

(defn home-runs-by-default?
  "Whether this home's organism keeps running by itself when a cell asks
  (keep-running): the homes nodecode names for this account, the default one
  and a named profile's.  Any other folder $NODECODE_HOME names -- a proof's
  scratch home among them -- is the operator's to keep running."
  []
  (def h (paths/home))
  (or (= h (paths/default-home))
      (and (= (util/dirname h) (paths/profiles-dir)) (paths/profile-name? (util/basename h)))))

(defn keep-running
  "WHAT -- \"this machine's page at its link address\", \"2 cron jobs\" -- is
  work that should go on while no shell is open.  The organism a shell
  started (and would stop once its last shell closes) keeps running after
  it, and every shell is told.  Nothing happens in an organism that already
  runs by itself (`nodecode serve`), once it was asked, on a store that is
  not the home's own (--store, --ephemeral), nor in a home nodecode does not
  name for this account, where the first ask says how.  => true when the
  organism now keeps running."
  [what]
  (def own-store (and (state :store) (= ((state :store) :path) (paths/store-path))))
  (cond
    (or (not (state :fronted)) (state :keep-running) (not own-store)) nil
    (not (home-runs-by-default?))
    (do (unless (state :keep-running-told)
          (put state :keep-running-told true)
          (notice (string what " stops when this home's last shell closes: only the default home "
                          "and named profiles keep running by themselves · `nodecode serve` keeps this one running")))
      nil)
    (do (put state :keep-running what)
      (notice (string "nodecode's gateway keeps " what " running after this shell closes · "
                      "`nodecode gateway stop` stops it"))
      true)))
