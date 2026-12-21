(import ./util :export true)
(use ./db)
(defn full-name [r] (string (r :first) " " (r :last)))
(defn insert-person [a b] (insert {:first a :last b}))
