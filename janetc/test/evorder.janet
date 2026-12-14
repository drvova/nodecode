# Scheduling order of channels, compared with Janet 1.43.1: ev/take always suspends.
(def c (ev/chan 2))
(def log @[])
(ev/spawn (for i 0 12 (array/push log (string "give " i)) (ev/give c i)) (array/push log "close") (ev/chan-close c))
(loop [x :iterate (ev/take c) :until (nil? x)] (array/push log (string "took " x)))
(each l log (print l))
# Closing with values queued: later takes return nil.
(def c (ev/chan 16))
(ev/spawn (for i 0 50000 (ev/give c i)) (ev/chan-close c))
(var sum 0)
(loop [x :iterate (ev/take c) :until (nil? x)] (set sum (+ sum x)))
(print sum)
