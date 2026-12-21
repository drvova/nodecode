# Imported by outer.janet; fails as it loads.
(defn boom [x] (string (error x)))
(def loaded
  (boom "while loading"))
