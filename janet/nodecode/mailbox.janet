# mailbox.janet -- an unbounded queue between fibers: the producer never
# blocks, and only a `true` wake-up crosses the channel.
#
# Items wait in an array the mailbox holds, so the producer cannot be
# stalled by a slow consumer (the gateway bounds each client's mailbox and
# drops a client that falls too far behind).  It was introduced while a
# heap corruption under concurrent load was being chased: values handed to
# a fiber through `ev/give` were freed in transit.  The cause turned out to
# be in the runtime's connect callback (see util/connect and
# patches/janet-net-connect-gc-mark.patch), which could reallocate the
# task queue -- where those values wait -- in the middle of a collection.
#
# SPDX-License-Identifier: MIT

(defn new
  "An empty mailbox."
  []
  @{:items @[] :wake (ev/chan 1) :closed false})

(defn post!
  "Queue X for the consumer. Never blocks."
  [mb x]
  (unless (mb :closed)
    (array/push (mb :items) x)
    (when (zero? (ev/count (mb :wake))) (ev/give (mb :wake) true))))

(defn close!
  "No more items: the consumer gets nil once the queue is drained."
  [mb]
  (put mb :closed true)
  (when (zero? (ev/count (mb :wake))) (ev/give (mb :wake) true)))

(defn take!
  "The next item, waiting for one; nil once the mailbox is closed and empty."
  [mb]
  (def items (mb :items))
  (while (and (empty? items) (not (mb :closed)))
    (ev/take (mb :wake)))
  (unless (empty? items)
    (def x (in items 0))
    (array/remove items 0)
    x))

(defn depth [mb] (length (mb :items)))
