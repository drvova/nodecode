(print "loading sub/util from " (last (string/split "/" (dyn :current-file))))
(var- id 100)
(defn next-id [] (++ id))
(defn clamp [x] [:sub x])
