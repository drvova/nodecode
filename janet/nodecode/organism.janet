# organism.janet -- the process-wide state of one running organism: its
# store, its live listeners, its notices board.
#
# SPDX-License-Identifier: MIT

(import ./util)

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
