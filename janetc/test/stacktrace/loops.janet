# The position of a call in a loop's body, and the frame "while" of a loop that creates a
# closure (Janet compiles it as a function).
(defn fail [x] (error (string "fail " x)))
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(defn plain []
  (each x [1 2]
    (string x)
    (fail x)))
(show (plain))
(defn closing []
  (each x [1 2]
    (each y [3]
      (map (fn [z] (+ x z)) [1])
      (fail x))))
(show (closing))
(show (for i 0 3
        (fail ((fn [j] j) i))))
(show (seq [x :range [0 3] :let [y (fn [] x)]]
        (string (fail (y)))))
(show (repeat 2 ((fn [] (fail 1)))))
# A last (def x (f)), an omitted &opt argument and an immediate function keep the caller's frame.
(defn opt [a &opt b] (default b 2) (string (fail (+ a b))))
(defn holds [] (def r (opt 1)))
(show (holds))
(defn at-once [y] ((fn [x] (+ x nil)) y) 1)
(show (at-once 1))
(defn pair [[a b]] (string a b))
(show (string (pair 5)))
# A break inside forever leaves the function's own tail calls alone.
(defn spin [n]
  (forever (break))
  (if (= n 0) (error "spun") (spin (- n 1))))
(string (spin 1000))
