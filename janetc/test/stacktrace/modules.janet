# Functions of imported modules, a callback into one, and an error while a nested import loads.
(import ./lib/outer :as o)
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(show (string (o/public 1)))
(show (string (o/call (fn [x] (o/public x)) 2)))
(string 1)
(import ./lib/chain)
