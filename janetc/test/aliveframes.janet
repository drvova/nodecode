# debug/stack of a fiber waiting for a child it resumed. Only names and :tail are shown: the
# position Janet gives such a frame is that of the call before the resume.
(defn show [tag fb] (print tag) (each f (debug/stack fb) (unless (= "thunk" (f :name)) (print "  " (f :name) " " (f :tail)))))
(var a nil) (var b nil) (var root nil)
(defn leaf [] (show "leaf" (fiber/current)) (show "b" b) (show "a" a) (show "root" root) (+ 1 2))
(defn mid [] (set b (fiber/current)) (def r (resume (fiber/new leaf))) (+ r 1))
(defn top [] (set a (fiber/current)) (def r (resume (fiber/new mid))) (+ r 1))
(defn main2 [] (set root (fiber/current)) (def r (resume (fiber/new top))) (+ r 1))
(print (main2))
(defn gen [] (yield 1) (show "gen again" a) (yield 2) 3)
(defn drv [] (set a (fiber/current)) (def g (fiber/new gen)) (resume g) (show "parked gen" g) (def r (resume g)) (+ r 1))
(print (+ 0 (resume (fiber/new drv))))
