# A module imported in a function that fails while it loads.
(defn f []
  (import ./lib/impmid) 1)
(f)
