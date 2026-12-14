# End-to-end proof of concept: functions, var/set loops, collections, fibers, macros, try.

(defn fib [n]
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(defn sum-to [n]
  (var total 0)
  (var i 0)
  (while (< i n)
    (set total (+ total i))
    (++ i))
  total)

(print "fib(20) = " (fib 20))
(print "sum-to(100) = " (sum-to 100))

# Arrays: push, index, length, each, map
(def xs @[])
(for i 0 5 (array/push xs (* i i)))
(print "squares: " (string/join (map string xs) ","))
(print "length: " (length xs) ", third: " (get xs 2) ", in: " (in xs 4))

# Tables with structural (equal?) keys
(def t @{:name "janet" :version 1})
(put t :version 2)
(put t [1 2] "tuple-key")
(print "name=" (get t :name) " version=" (t :version) " tuple=" (get t [1 2]))
(var keycount 0)
(eachk k t (++ keycount))
(print "keys: " keycount)

# Struct and destructuring
(def point {:x 3 :y 4})
(defn norm2 [{:x x :y y}] (+ (* x x) (* y y)))
(print "norm2 = " (norm2 point))
(defn head-tail [[h & tl]] (string h ":" (length tl)))
(print "head-tail = " (head-tail [10 20 30]))
(defn variadic [a & more] (+ a (length more)))
(print "variadic = " (variadic 1 :a :b :c))

# Buffers
(def buf @"hello")
(buffer/push-string buf ", world")
(print buf " (" (length buf) " bytes)")

# Fibers: yield/resume
(def gen (fiber/new (fn [] (for i 0 3 (yield (* 10 i))) :done)))
(def a (resume gen))
(def b (resume gen))
(def c (resume gen))
(def d (resume gen))
(print "fiber: " a " " b " " c " " d " status=" (fiber/status gen))

(def counter (fiber/new (fn [start] (var n start) (while true (set n (+ n (yield n)))))))
(print "first resume: " (resume counter 100))
(print "accumulate: " (resume counter 5) " " (resume counter 7))

(var total 0)
(each v (fiber/new (fn [] (yield 1) (yield 2) (yield 3))) (+= total v))
(print "each over fiber: " total)

# Macros, cond, try/error
(defmacro unless2 [c & body] ~(if ,c nil (do ,;body)))
(unless2 false (print "macro expanded"))

(defn classify [n]
  (cond (< n 0) :negative (= n 0) :zero :positive))
(print (classify -5) " " (classify 0) " " (classify 9))

(print "caught: " (try (error "boom") ([e] e)))
(printf "struct: %q array: %q" {:a 1 :b [1 2]} @[1 "s" :k nil])
(print "describe: " (describe "a\nb") " " (describe :k) " " (describe nil) " " (describe @"buf"))
(print "nil prints empty: [" nil "] max of nothing: [" (max) "]")
