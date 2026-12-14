# Producer and consumer tasks over a buffered channel.
(def c (ev/chan 16))
(ev/spawn (for i 0 50000 (ev/give c i)) (ev/chan-close c))
(var sum 0)
(loop [x :iterate (ev/take c) :until (nil? x)] (set sum (+ sum x)))
(print sum)
