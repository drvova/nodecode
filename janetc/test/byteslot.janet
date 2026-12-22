# The slot and wording of janet_getbytes's error in functions that take bytes.
(each x [7700331003 1.5 nil] (print (get (protect (math/rng x)) 1)))
(print (get (protect (math/seedrandom 7700331003)) 1))
(print (get (protect (memcmp 1 "a")) 1))
(print (get (protect (memcmp "a" 1)) 1))
(def [r w] (os/pipe))
(print (get (protect (ev/write w 5)) 1))
(ev/close r)
(ev/close w)
