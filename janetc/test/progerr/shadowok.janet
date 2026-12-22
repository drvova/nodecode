# :shadow silences the warning; the callee's error comes before the arguments'
(defmacro when :shadow [x] x)
(def doc :shadow 3)
(defn each :shadow [x] (def unless :shadow x) unless)
(defn f [seq] seq)
(def when 4)
(let [when 5] (print when (each doc)))
(foo bar)
