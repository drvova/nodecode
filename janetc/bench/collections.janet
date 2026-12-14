# Array pushes, table puts and gets, iteration.
(def t @{})
(def a @[])
(for i 0 300000
  (array/push a (* i 2))
  (put t i (% i 97)))
(var sum 0)
(each x a (set sum (+ sum x)))
(for i 0 300000 (set sum (+ sum (get t i))))
(print sum)
