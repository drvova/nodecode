(def f (ev/spawn (ev/sleep 0)))
(pp (protect (resume f)))
(pp (protect (cancel f 1)))
(resume (fiber/current))
