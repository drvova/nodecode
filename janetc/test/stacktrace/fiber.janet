# An error a child fiber passes on to its resumer shows both fibers' frames; a method call
# and a caught error come first.
(def obj @{:go (fn [self n] (error (string "fail " n)))})
(defn safe [] (try (error "caught") ([e] e)))
(defn child [] (safe) (:go obj 7) 1)
(defn parent []
  (resume (fiber/new child))
  :done)
(def result (parent))
