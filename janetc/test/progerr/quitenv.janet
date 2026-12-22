(defn main [& args] (print "main " (length args)))
(quit @{'main @{:value (fn [& x] (print "other main"))}})
(print "no")
