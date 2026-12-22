# Event loop: producers, workers, a rate-limited aggregator, supervisor channels, timeouts, select.
(def results @{})
(def jobs (ev/chan 4))
(def done (ev/chan))
(def log @[])
(defn note [& xs] (array/push log (string ;xs)))

(defn producer [name n]
  (for i 0 n
    (ev/give jobs [name i])
    (note name " sent " i))
  (ev/give done [:producer name]))

(defn worker [id]
  (var handled 0)
  (forever
    (match (ev/take jobs)
      [:stop] (break)
      [name i] (do
                 (++ handled)
                 (ev/sleep 0)
                 (update results name (fn [xs] (array/push (or xs @[]) (* i i)))))))
  (ev/give done [:worker id handled]))

(each [n c] [["a" 5] ["b" 3] ["c" 7]] (ev/spawn (producer n c)))
(for w 0 3 (ev/go (fn [] (worker w))))
(repeat 3 (def [kind who] (ev/take done)) (print kind " " who " finished"))
(repeat 3 (ev/give jobs [:stop]))
(def counts (sort-by first (seq [:repeat 3] (let [[_ id n] (ev/take done)] [id n]))))
(print "handled " (sum (map last counts)) " by " (length counts))
(each k (sort (keys results)) (printf "%s %q" k (sort (results k))))
(each l log (print "  " l))

(print "-- gather")
(pp (ev/gather (do (ev/sleep 0.02) :slow) (do (ev/sleep 0.001) :fast) (+ 1 2)))
(def [ok err] (protect (ev/gather (do (ev/sleep 0.01) 1) (error "gather boom"))))
(print ok " " err)

(print "-- supervisor")
(def sup (ev/chan 10))
(ev/go (fiber/new (fn [] (ev/sleep 0.001) "fine") :tp) nil sup)
(ev/go (fiber/new (fn [] (ev/sleep 0.002) (error "bad worker")) :tp) nil sup)
(repeat 2
  (def [status fib] (ev/take sup))
  (print status " " (fiber/last-value fib) " " (fiber/status fib)))

(print "-- select")
(def c1 (ev/chan 1))
(def c2 (ev/chan 1))
(ev/give c2 :two)
(match (ev/select c1 c2) [:take c v] (print (if (= c c1) "c1" "c2") " " v) x (pp x))
(match (ev/select [c1 :one]) [:give c] (print "gave " (= c c1)) x (pp x))
(ev/chan-close c1)
(pp (first (ev/select c1)))
(pp (ev/take c1))
(def [ok2 err2] (protect (ev/with-deadline 0.01 (ev/sleep 1))))
(print ok2 " " err2)

(print "-- lock and pipeline")
(def stage1 (ev/chan 2))
(def stage2 (ev/chan 2))
(ev/spawn (for i 0 10 (ev/give stage1 i)) (ev/chan-close stage1))
(ev/spawn
  (while (def x (ev/take stage1)) (when (odd? x) (ev/give stage2 (* 10 x))))
  (ev/chan-close stage2))
(def got @[])
(while (def x (ev/take stage2)) (array/push got x))
(pp got)

(defn timer [n f] (ev/spawn (repeat n (ev/sleep 0.001) (f))))
(var ticks 0)
(def finished (ev/chan))
(timer 5 (fn [] (++ ticks) (when (= ticks 5) (ev/give finished true))))
(ev/take finished)
(print "ticks " ticks)

(print "-- cancel")
(def victim (ev/spawn (try (ev/sleep 10) ([e] (print "victim got: " e) (note "cancelled")))))
(ev/sleep 0)
(ev/cancel victim "stop it")
(ev/sleep 0.001)
(print (last log) " " (fiber/status victim))

(defn throughput [n]
  (def c (ev/chan 16))
  (ev/spawn (for i 0 n (ev/give c i)) (ev/give c nil) (ev/chan-close c))
  (var s 0)
  (while (def x (ev/take c)) (+= s x))
  s)
(print "sum " (throughput 20000))

