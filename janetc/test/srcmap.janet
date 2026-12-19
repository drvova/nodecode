# Top-level entries of a program that inspects its environment record :source-map
# (specials.c defleaf): the path as given to the compiler, and the defining form's position.
(def a 1)
  (defn f "doc" [] a)
(var v 3)
(upscope
  (def inner 4))
(pp ((dyn 'a) :source-map))
(pp ((dyn 'f) :source-map))
(pp ((dyn 'v) :source-map))
(pp ((dyn 'inner) :source-map))
