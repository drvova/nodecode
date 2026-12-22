# The frames of the fibers a macro makes end where the fiber starts.
(defn show [title frames]
  (print title)
  (each f frames
    (unless (or (f :c) (= (f :name) "show") (= (f :source) "boot.janet"))
      (print "- " (or (f :name) "<anonymous>") " " (f :source-line) ":" (f :source-column) (if (f :tail) " tail" "")))))
(defmacro fibers [x]
  (def fib (fiber/new (fn kid []
                        (yield 1)
                        (show "running" (debug/stack (fiber/current)))
                        (string (error "failed")))
                      :ye))
  (resume fib)
  (show "suspended" (debug/stack fib))
  (debug/stacktrace fib "why" "")
  (resume fib)
  (show "failed" (debug/stack fib))
  (debug/stacktrace fib "why" "")
  (var outer nil)
  (set outer (fiber/new (fn above []
                          (string 1)
                          (resume (coro (show "waiting" (debug/stack outer))
                                        (debug/stacktrace outer "why" "")))
                          1)))
  (resume outer)
  (with [y 1 (fn [_] nil)] (show "in with" (debug/stack (fiber/current))))
  x)
(string (fibers 1))
(error "end")
