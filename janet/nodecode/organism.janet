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
    :boot @{}})        # what the boot loaded and skipped

(defn store [] (or (state :store) (error "the organism's store is not open")))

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
