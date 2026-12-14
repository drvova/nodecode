# ev/thread runs a task on a new OS thread; values cross threads as copies.

# The value is copied: the thread's changes do not reach the caller's array.
(def results (ev/thread-chan 10))
(def data @[1 2 3])
(ev/thread (fn [x] (array/push x 4) (ev/give results x)) data)
(print "copy " (string/join (map string (ev/take results)) ",") " original " (length data))

# ev/thread waits for the thread and returns nil; output before the wait comes first.
(print "do-thread " (ev/do-thread (print "inside do-thread")))

# A table with a prototype and nested values arrives intact.
(def proto @{:kind "base"})
(def t (table/setproto @{:items [1 @[2 3]] :name "t"} proto))
(ev/thread (fn [x] (ev/give results [(x :name) (x :kind) (get-in x [:items 1 1])])) t)
(pp (ev/take results))

# Ping-pong between two threads over unbuffered thread channels.
(def ping (ev/thread-chan))
(def pong (ev/thread-chan))
(ev/spawn-thread
  (forever
    (def v (ev/take ping))
    (if (nil? v) (break))
    (ev/give pong (* v 2))))
(var total 0)
(for i 0 100 (ev/give ping i) (+= total (ev/take pong)))
(ev/chan-close ping)
(print "ping-pong " total)

# Several threads feeding one channel.
(def out (ev/thread-chan 100))
(for k 0 4 (ev/thread (fn [n] (for i 0 25 (ev/give out n))) k :n))
(var sum 0)
(for i 0 100 (+= sum (ev/take out)))
(print "fan-in " sum)

# Count, capacity, full, close.
(def b (ev/thread-chan 2))
(ev/give b :a)
(print "count " (ev/count b) " capacity " (ev/capacity b) " full " (ev/full b) " type " (type b))
(ev/chan-close b)
(print "after close " (ev/take b) " " (ev/take b))

# ev/select over thread channels.
(def s1 (ev/thread-chan 1))
(def s2 (ev/thread-chan 1))
(ev/spawn-thread (ev/give s2 :from-thread))
(def [op ch v] (ev/select s1 s2))
(print "select " op " " (= ch s2) " " v)

# A supervisor channel gets the thread task's end event, with :t setting the task-id.
(def sup (ev/thread-chan 10))
(ev/thread (fn [x] (error "boom")) :job-1 :t sup)
(def ev1 (ev/take sup))
(print "supervisor " (ev1 0) " " (ev1 2))
(ev/thread (fn [] :fine) nil :t sup)
(print "supervisor " ((ev/take sup) 0))

# A plain channel cannot cross threads.
(print "plain " (try (ev/thread (fn [x] x) (ev/chan)) ([e] e)))
(print "arity " (try (ev/thread (fn [a b] a)) ([e] e)))

# Locks are shared: the threads' critical sections do not interleave.
(def lock (ev/lock))
(def log (ev/thread-chan 100))
(ev/acquire-lock lock)
(ev/thread (fn [] (ev/acquire-lock lock) (ev/give log :thread) (ev/release-lock lock)) nil :n)
(ev/sleep 0.01)
(ev/give log :main)
(ev/release-lock lock)
(ev/sleep 0.05)
(print "lock " (ev/take log) " " (ev/take log))

# A fiber can be the thread's main task.
(ev/thread (fiber/new (fn [x] (ev/give results (+ x 1)))) 41)
(print "fiber " (ev/take results))

# A spawned thread keeps the program alive until it ends.
(ev/spawn-thread (ev/sleep 0.05) (print "last"))
(print "end of main")
