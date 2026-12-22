# Its macro fails, through a function, when the module is compiled.
(defn helper [form] (string form)
  (error (string "bad form " (length form))))
(defmacro checked [& body]
  (string (helper body)))
(defn g []
  (print (checked 1 2)))
