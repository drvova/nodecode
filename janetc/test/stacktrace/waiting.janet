# Fibers that wait for a child: Janet does not record the position of a resume, so the frame is
# at the call made before it, or at the start of the function.
(defn show [title frames]
  (eprint title)
  (each f frames
    (unless (or (f :c) (nil? (f :source)) (= (f :source) "boot.janet") (= (f :name) "show"))
      (eprint "- " (or (f :name) "<anonymous>") " "
              (f :source-line) ":" (f :source-column) (if (f :tail) " tail" "")))))
(var outer nil)
(defn look [title]
  (show title (debug/stack outer))
  (debug/stacktrace outer title ""))
(defn waits [title body]
  (set outer (fiber/new body :e))
  (resume outer))
(waits "none before"
  (fn first-thing []
    (resume (fiber/new (fn [] (look "none before")) :e))
    1))
(waits "a call before"
  (fn after-call []
    (string 1)
    (def child
      (fiber/new (fn [] (look "a call before"))))
    (resume child)
    1))
(waits "in a loop"
  (fn looping []
    (def child (coro (forever (look "in a loop") (yield 1))))
    (each i [1 2]
      (resume child))
    1))
(waits "in a function"
  (fn above []
    (defn below [f]
      (string f)
      (resume f)
      2)
    (string (below (coro (look "in a function"))))
    1))
# coro and generate take the environment of the running fiber.
(setdyn :who "outer")
(eprint (resume (coro (yield (dyn :who)))) (resume (generate [x :in [1]] (dyn :who))))
# The function of a loop that creates a closure is a tail call from its second iteration.
(defmacro trace [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(defn closing [n]
  (each x [0 1 2]
    (def f (fn [] x))
    (if (= x n) (error (f)))))
(trace (closing 0))
(trace (closing 1))
(defn counting [n]
  (var i 0)
  (while (< i 5)
    (def j i)
    (def f (fn [] j))
    (if (= i n) (error (f)))
    (++ i)))
(trace (counting 0))
(trace (counting 3))
(defn twice []
  (for a 0 2
    (def f (fn [] a))
    (for b 0 2
      (def g (fn [] b))
      (if (= 2 (+ (f) (g))) (error "twice")))))
(string (twice))
