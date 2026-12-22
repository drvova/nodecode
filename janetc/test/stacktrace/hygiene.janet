# Core names redefined by the program and by a module, in the frames of a trace.
(import ./lib/redefs :as r)
(defn fail [x] (error x))
(defmacro unless :shadow [& xs] ~(do ,;xs))
(defn reduce [f x] (f x))
(defn go [x] (unless (r/map (fn [y] (reduce fail y)) x) 1))
(defn seq :shadow [] (defer (print "clean") (go "bad")) nil)
(seq)
