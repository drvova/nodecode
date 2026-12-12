# organism.janet -- the process-wide state of one running organism: its
# store, its live listeners, its notices board.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./paths)
(import ./background)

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

(var- notice-count 0)

(defn- board-order
  "The board's entries, [KEY ENTRY] each, in the order they were first said
  (upstream replaces in place: a notice that updates keeps its position)."
  []
  (sort-by |(get-in $ [1 :at] 0) (pairs (state :notices))))

(defn notice-payload
  "The organism.notice wire payload: TEXT at LEVEL, keyed when KEY names a
  standing notice."
  [text level &opt key]
  (def o @{"type" "organism.notice" "text" text "level" (string level)})
  (when key (put o "key" key))
  o)

(defn notices-payload
  "The standing board whole, quiet entries included, as organism.notices
  carries it (upstream's standing-notices-payload): its rows are the status
  rows a shell draws, none here."
  []
  @{"type" "organism.notices"
    "notices" (seq [[k n] :in (board-order)]
                (notice-payload (n :text) (n :level) k))
    "rows" @[]})

(defn note-standing
  "Make TEXT the board's entry under KEY (nil takes it off) at LEVEL
  without saying it: every attached client is sent the board when it
  moved."
  [key text &opt level]
  (def before (get-in state [:notices key]))
  (if (nil? text) (put-in state [:notices key] nil)
    # A notice said again in other words keeps its place on the board.
    (let [at (or (get before :at) (++ notice-count))]
      (put-in state [:notices key] {:text text :level (or level :info) :at at})))
  (unless (deep= before (get-in state [:notices key]))
    (publish (notices-payload))))

(defn notice
  "Say TEXT to the operator. With :key it stands until replaced or cleared
  with a nil text, and the board is sent again; a :quiet one is said to no
  one."
  [text &named level key]
  (def level (or level :info))
  (when key (note-standing key text level))
  (unless (or (nil? text) (= level :quiet))
    (publish (notice-payload text level key)))
  text)

(defn standing-notices
  "The board: every keyed notice standing, [KEY TEXT LEVEL] each, in the
  order they were first said."
  []
  (map |[($ 0) (get-in $ [1 :text]) (get-in $ [1 :level])] (board-order)))

(defn standing-notices-text
  "The board as one text, one notice per line, nil when it is empty: the
  `notices' live section the model reads (upstream's STANDING-NOTICES-TEXT)."
  []
  (def board (standing-notices))
  (unless (empty? board) (string/join (map |($ 1) board) "\n")))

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

(var gateway-on
  "(fn []) -> the gateway's state, or :off: what keep-running asks the
  service manager, background/gateway-on :auto by default."
  (fn [] (background/gateway-on :auto true)))

(defn- keep-fronted-running [what]
  (put state :keep-running what)
  (notice (string "nodecode's gateway keeps " what " running after this shell closes · "
                  "`nodecode gateway stop` stops it"))
  true)

(defn keep-running
  "WHAT -- \"the Discord bot\", \"2 cron jobs\" -- is work that should go
  on while no shell is open.  Where the operating system has a service
  manager (background.janet), the first ask turns the background gateway on
  (background/gateway-on :auto) on a fiber of its own and every shell is
  told: the organism a shell runs passes to the gateway when that shell
  closes, and comes up again at every login.  Nothing happens once the
  gateway is on, once the operator turned it off, on a store that is not the
  home's own (--store, --ephemeral), nor in a home nodecode does not name for
  this account, where the first ask says how.  Where there is no service
  manager, or it refuses, the organism a shell started (and would stop once
  its last shell closes) keeps running after it -- unless ALONE, the boot's
  own ask, which only turns the gateway on.  => true when it was taken."
  [what &named alone]
  (def own-store (and (state :store) (= ((state :store) :path) (paths/store-path))))
  (def unit (background/gateway-unit-path))
  (cond
    (not own-store) nil
    (and unit (or (background/gateway-installed?) (background/gateway-off?))) nil
    (and unit (not (background/gateway-by-default?)))
    (do (unless (state :keep-running-told)
          (put state :keep-running-told true)
          (notice (string what " stops when this home's last shell closes: only the default home "
                          "and named profiles keep running by themselves · `nodecode gateway on` "
                          "keeps this one running, and at every login")))
      nil)
    (and unit (not (state :gateway-asked)))
    (do (put state :gateway-asked true)
      (ev/go (fn []
               (def [ok v] (try [true (gateway-on)] ([e] [false e])))
               (cond (and ok (dictionary? v))
                     (notice (string "nodecode's gateway keeps " what " running after this shell closes, "
                                     "and comes up at every login · `nodecode gateway off` turns it off"))
                     ok nil
                     (do (put state :gateway-asked :failed)
                       (notice (string "gateway: " what " cannot keep running after this shell closes — " v)
                                 :level :warning)
                       (when (and (not alone) (state :fronted) (not (state :keep-running)))
                         (keep-fronted-running what))))))
      true)
    (or alone (not (state :fronted)) (state :keep-running)) nil
    # The service manager is there but refused once: the shell's organism stays.
    (and unit (not= :failed (state :gateway-asked))) nil
    (not (home-runs-by-default?))
    (do (unless (state :keep-running-told)
          (put state :keep-running-told true)
          (notice (string what " stops when this home's last shell closes: only the default home "
                          "and named profiles keep running by themselves · `nodecode serve` keeps this one running")))
      nil)
    (keep-fronted-running what)))
