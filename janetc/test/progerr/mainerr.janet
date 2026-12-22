# An error in main leaves the other tasks running, and is the exit status.
(defn main [&]
  (ev/spawn (ev/sleep 0.2) (print "later"))
  (ev/spawn (ev/sleep 0) (error "task"))
  (error "boom"))
