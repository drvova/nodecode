# debug/stack: names, positions and tails of the running, a suspended and a failed fiber.
(defn show [title frames]
  (eprint title)
  (each f frames
    (unless (or (f :c) (nil? (f :source)) (= (f :source) "boot.janet") (= (f :name) "show"))
      (eprint "- " (or (f :name) "<anonymous>") " " (f :source) " "
              (f :source-line) ":" (f :source-column) (if (f :tail) " tail" "")))))
(defn inner []
  (show "running" (debug/stack (fiber/current)))
  1)
(defn outer [] (inner))
(string (outer))
(each x [1]
  (def f (fn [] x))
  (string (outer)))
(string (try (inner) ([e] e)))
(defn gen []
  (yield 1)
  (string (error "failed")))
(def co (fiber/new gen :ye))
(resume co)
(show "suspended" (debug/stack co))
(debug/stacktrace co)
(resume co)
(show "failed" (debug/stack co))
(debug/stacktrace co "why" "note: ")
(string (error "end"))
