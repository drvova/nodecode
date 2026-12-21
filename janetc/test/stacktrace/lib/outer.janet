# Imported by ../modules.janet: a module's functions keep its file and their own names.
(defn- private [x] (string (error (string "in module " x))))
(defn public [x]
  (string 1)
  (string (private x)))
(defn call [f x]
  (string (f x)))
