# An error in a bracket tuple is at the tuple, not at the form around it.
(print "before")
(do
  (print 1)
  [1
   [unknown]])
