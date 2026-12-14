# Module used by test/features.janet through import/use.
(def- scale 10)
(defn area [w h] (* w h))
(defn scaled-area [w h] (* scale (area w h)))
(defmacro twice [x] ~(do ,x ,x))
