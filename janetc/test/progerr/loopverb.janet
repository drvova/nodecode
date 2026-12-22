# The macro reports a verb or modifier it does not know, whatever its type.
(loop [i :range [0 2]] (print i))
(loop [i 5 [0 2]] (print i))
