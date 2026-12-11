# mailbox.janet -- a queue between fibers whose items never ride a channel.
#
# Under sustained concurrent load, the Janet runtime (1.43.x, also master
# as of 2026-12) was seen to free a heap value that was passed through
# `ev/give` to a fiber waiting in `ev/take`: AddressSanitizer reported a
# heap-use-after-free, gateway frames arrived corrupted, and once the
# organism crashed in memcpy.  A mailbox keeps each item in an array that
# its owner holds, and sends only `true` through the channel, as a wake-up.
# An item leaves the array only once the consumer has it.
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
