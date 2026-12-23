# os/exit: any integer number is the status, and with force what is buffered is lost.
(def three (+ 1.5 1.5))
(printf "%q" (protect (os/exit 1 2 3)))
(flush)
(eprint "last")
(prin "lost")
(os/exit three true)
