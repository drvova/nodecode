# A deep self tail call keeps one frame, marked (tail call).
(defn countdown [n]
  (if (= n 0)
    (error "bottom")
    (countdown (- n 1))))
(defn start [] (countdown 100000) :unreached)
(start)
