# Tasks report their errors and the program goes on; ev/call's function is a tail call.
(defn fail [x] (error (string "fail " x)))
(ev/spawn (string (fail 1)))
(ev/go (fn [] (each x [2] (fail x))))
(ev/call (fn [x] (string (fail x))) 3)
(ev/go (fn worker [] (string (resume (coro (string (fail 4)))))))
(ev/sleep 0)
(ev/gather
  (string 1)
  (string (fail 5)))
