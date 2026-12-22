# What :exit true makes of modules that yield, quit and fail, imported in a function; an error exits.
(print :start)
(defn yf [] (import ../modules/ends/yf :exit true) :after)
(printf "%q" (map |(if (table? $) :env $) (protect (yf))))
(defn yq [] (import ../modules/ends/yq :exit true) :after)
(printf "%q" (map |(if (table? $) :env $) (protect (yq))))
(defn ycerr [] (import ../modules/ends/ycerr :exit true) :after)
(printf "%q" (map |(if (table? $) :env $) (protect (ycerr))))
