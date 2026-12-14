# ev/gather cancellation, deadlines (with interrupt), channel methods, mixed select,
# os/pipe, net/socket and net/server
(pp (ev/gather 1 2 3))
(pp (ev/gather))
(var cancelled 0)
(pp (protect (ev/gather
               (defer (++ cancelled) (ev/take (ev/chan)))
               (defer (++ cancelled) (ev/sleep 10))
               (error :oops))))
(print "siblings cancelled: " cancelled)
(def why @[])
(pp (protect (ev/go-gather
               [(fn [] (try (ev/sleep 10) ([e] (array/push why e) (error e))))
                (fn [] (ev/sleep 0.01) (error "late"))])))
(pp why)
# A busy fiber is stopped by an interrupting deadline.
(pp (protect (let [f (coro (forever :spin))]
               (ev/deadline 0.01 nil f true)
               (resume f))))
(pp (let [f (coro (ev/sleep 0.01) :done)]
      (ev/deadline 10 nil f true)
      (resume f)))
(pp (protect (ev/with-deadline 0.01 (ev/sleep 1))))
# select inside a nested fiber, under a deadline
(def pc (ev/chan 4))
(ev/spawn (ev/sleep 0.01) (ev/give pc :tick))
(def [k c v] (ev/with-deadline 1 (ev/select pc)))
(pp [k (= c pc) v])
# channel methods
(def ch (ev/chan 2))
(:give ch 1)
(pp [(:count ch) (:capacity ch) (:full ch) (:take ch)])
(:close ch)
(def [k2 c2] (:select ch))
(pp [k2 (= c2 ch)])
# a select over a thread channel and a plain one, woken by the plain one
(def tc (ev/thread-chan 4))
(def pc2 (ev/chan 4))
(def r (ev/spawn (ev/select tc pc2)))
(ev/sleep 0)
(ev/give pc2 1)
(ev/sleep 0)
(ev/give tc 42)
(ev/sleep 0.01)
(pp [(get (fiber/last-value r) 0) (get (fiber/last-value r) 2)])
(pp (ev/take tc))
# a thread's supervisor gets the error value, not the fiber
(def tsup (ev/thread-chan 4))
(ev/thread (fn [] (ev/deadline 0.01) (ev/sleep 1)) nil :n tsup)
(pp (ev/take tsup))
# os/pipe
(def [rd wr] (os/pipe))
(var reads 0)
(def done (ev/chan 1))
(ev/spawn (while (ev/read rd 3) (++ reads)) (ev/give done true))
(for i 0 10 (ev/write wr "xxx---"))
(ev/close wr)
(ev/take done)
(print "pipe reads: " reads)
(pp (map type (os/pipe :RW)))
(pp (protect (os/pipe :X)))
# net/socket and net/server
(def s (net/socket :datagram :ipv4))
(print (type s))
(net/setsockopt s :ip-multicast-ttl 4)
(:close s)
(def srv (net/server "127.0.0.1" 0 (fn [conn] (:close conn))))
(:close srv)
(print "server closed")
