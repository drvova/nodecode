# Producer and consumer tasks over a buffered channel; the consumer takes exactly N values.
(def n 50000)
(def c (ev/chan 16))
(ev/spawn (for i 0 n (ev/give c i)))
(var sum 0)
(for i 0 n (set sum (+ sum (ev/take c))))
(print sum)
