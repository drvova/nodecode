# Frames of functions macros embed in code, of functions varfn rebinds, and of core macros
# expanded through as-macro.
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(defmacro inner-call []
  (def f (fn inner [z] (error z) 2))
  ~(,f 7))
(defmacro labelled []
  (fn :lab [z]
    (inc (error z))))
(defn named [] ((labelled) "in lab") 1)
(show (inner-call))
(show (named))
(show (string ((fn : [] (error "no name") 2))))
(varfn rebound [x] (+ x 1))
(varfn rebound [x]
  (error (string "bad " x)))
(defn user [x] (rebound x) 1)
(show (user 2))
(upscope (varfn in-upscope [] (user 3) 1))
(show (in-upscope))
(defmacro cleanup [& body] ~(as-macro ,defer (print "x") ,;body))
(defmacro with-a [& body] ~(as-macro ,with-dyns [:a 1] ,;body))
(defn last-one []
  (cleanup (with-a (print (dyn :a)) (error "boom")))
  1)
(last-one)
