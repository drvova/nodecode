# Interpreted fibers (the :janetc-interpret-fibers switch): a fiber over a closure that shares
# a local var with native closures is suspended, the var is changed by native code before,
# during and after the fiber runs, and the fiber is marshalled with those closures.
# reader.janet, a separately built program, resumes it.
(setdyn :janetc-interpret-fibers true)
(var g 1)
(defn show [& xs] (print (string/join (map string xs) " ")))
(defn make []
  (var x 10)
  (def peek (fn [] x))
  (def bump (fn [n] (set x (+ x n))))
  (def f (fiber/new (fn []
                      (yield [:a x g])
                      (set x (+ x 100))
                      (set g (+ g 100))
                      (yield [:b x g (peek)])
                      (yield [:c x g (peek)])
                      [:d x (peek)])))
  [f peek bump])
(def [f peek bump] (make))
(bump 1)
(set g 2)
(show ;(resume f))
(bump 5)
(show ;(resume f))
(show (peek) g)
(bump 1000)
(show (fiber/status f) (peek))
(spit (string (os/getenv "JANETC_TEST_TMP" ".") "/ifiber.jimage")
      (marshal @{:f f :peek peek :bump bump}))
