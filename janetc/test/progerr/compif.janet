# The condition is code run while the program is compiled: a wrong one is an error of the macro.
(print "before")
(compif (= 1 1) (print "yes") (print "no"))
(compif (= unknown 1) (print "yes") (print "no"))
