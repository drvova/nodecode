# macex1 and as-macro call a macro in tail position, also when short-fn expands its body.
(defn hh [x] (error x) 1)
(defmacro boom [& xs] (if (= (first xs) 0) 1 (hh "a")) 1)
(defmacro viaa [] ~(as-macro ,boom 1))
(each f ['(as-macro boom 1) '(as-macro ,boom 1) '(viaa) '(short-fn (do (viaa))) '(short-fn (boom 1)) '(boom 1)
         '(macex '(as-macro ,boom 3)) '(macex '(boom 1)) '(macex1 '(boom 1))]
  (try (eval f) ([e fib] (debug/stacktrace fib e "x "))))
(defn z [] (string (macex '(boom 1))) 1)
(try (z) ([e fib] (debug/stacktrace fib e "x ")))
(pp (|(+ $ (boom 0)) 1))
(defn go2 [] (map |(boom $ 2) [1]))
