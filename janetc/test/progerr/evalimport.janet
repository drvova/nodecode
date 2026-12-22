# The same for a module it imports, below eval's own thunk.
(eval '(import ../modules/evalbad))
(print "never")
