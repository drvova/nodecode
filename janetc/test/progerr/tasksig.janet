# Every signal a task may send, with and without a supervisor, and what the loop reports.
(defn st [f] (ev/sleep 0) (print (fiber/status f)))
(each s [:yield 0 1 4 5 6 7 8 9 :debug :error]
  (def f (ev/go (fn sigger [] (print "sig " s) (signal s 1) (print "after " s))))
  (st f))
(def sup (ev/chan 100))
(each s [:yield 0 1 4 5 7 8 9 :debug :error]
  (each fl [:a :y :t :yd ""]
    (def f (ev/go (fiber/new (fn sigger2 [] (signal s 1) (print "after")) fl) nil sup))
    (st f)
    (while (pos? (ev/count sup)) (def e (ev/take sup)) (print s " " fl " " (e 0) " " (= (e 1) f) " " (e 2)))))
# A deadline ends a suspended task.
(def t (ev/spawn (yield 1) (print "no")))
(ev/sleep 0)
(ev/deadline 0.01 t t)
(ev/sleep 0.4)
(pp (fiber/status t))
(os/exit 0)
