# eval in tail position is a tail call of the thunk, whose frame is gone when a form does not
# compile; a call that is a top-level form of its own is none.
(print "start")
(try (eval '(unknown 1)) ([err fib] (debug/stacktrace fib err "")))
(do (string 1) (eval '(unknown 1)))
