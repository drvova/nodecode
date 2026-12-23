# file/read with a count and a buffer (io.c cfun_io_fread): nothing read is nil, a third argument must be a buffer.
(def f (file/temp)) (file/write f "abc\ndef\n") (file/seek f :set 0)
(printf "%q" (file/read f 0)) (printf "%q" (file/read f 0 @"x")) (printf "%q" (file/read f :all @"x")) (printf "%q" (file/read f :all @"x")) (printf "%q" (file/read f :all)) (printf "%q" (file/read f :line)) (printf "%q" (file/read f :line @"q")) (printf "%q" (file/read f 3 @"x")) (printf "%q" (file/read f 3))
(file/seek f :set 0) (printf "%q" (file/read f :line @"q")) (def b @"") (printf "%q" (file/read f 0 b)) (printf "%q" b) (printf "%q" (file/read f :all))
(defmacro e [& bs] ~(do ,;(seq [b :in bs] ~(let [r (protect ,b)] (if (r 0) (printf "%q" (r 1)) (print "err " (r 1)))))))
(file/seek f :set 0) (e (file/read f :xx @"") (file/read f -1) (file/read f 1.5) (file/read f "a") (file/read f -0.0) (file/read f 2 "x") (file/read f 2) (:read f 1 @"") (file/read f 100))
(file/close f)
