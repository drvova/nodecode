# Constructs whose body Janet runs in a fiber: each is a frame named after it, below which
# the function shows the construct's position; an error they pass on keeps its first trace.
(defn fail [x] (error (string "fail " x)))
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(defn deferred []
  (defer (protect (error "cleanup"))
    (fail 1)
    2)
  3)
(show (deferred))
(show (string (edefer (string 1) (fail 2))))
(show (with [x 1 (fn [_] nil)]
        (string x)
        (with-dyns [:a 1]
          (string (fail 3)))))
(show (when-with [x 1 (fn [_] nil)] (string (fail 4))))
(show (if-with [x 1 (fn [_] nil)] (string (fail 5)) 0))
(show (label here (string (fail 6))))
(show (try (fail 7) ([e] (error e))))
(show (try (string (fail 8)) ([e f] (propagate e f))))
(show (let [co (coro (yield 1) (string (fail 9)))]
        (resume co)
        (resume co)))
(show (each x (generate [y :in [1 2]] (fail y)) x))
(show (protect (fail 10)) (fail 11))
(var v 1)
(defn last-one []
  (with-vars [v 2]
    (defer (string v)
      (string (fail v))))
  :unreached)
(string (last-one))
