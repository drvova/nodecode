# Programs that cannot reach eval are linked without the compiler and the libraries' export data;
# names of core functions must be there all the same.
(pp print) (pp string/format) (pp -) (pp array/push) (pp (describe map))
(pp [(type print) (type map) (cfunction? print) (cfunction? map) (function? map)])
(pp (sort-by describe @[string/find print array/pop]))
(print (string/format "%v %q" + /))
(defn f [x] (apply x 1 [2 3]))
(pp (f +)) (pp (protect (f 'print))) (pp (protect (string/repeat 1))) (pp (protect ((fn named [a] a))))
(setdyn :mine 4) (pp (dyn :mine)) (pp (dyn :other 5)) (pp (dyn *doc-width* 6))
(defdyn *here*) (setdyn *here* 6) (pp (dyn :here))
(with-dyns [:out stdout :mine 7] (pp (dyn :mine)))
(pp (compare print print)) (pp (= print print)) (pp ({print :a} print))
(def fb (fiber/new (fn [] (error "boom")) :e)) (resume fb) (def err @"") (with-dyns [:err err] (debug/stacktrace fb "boom" "")) (print err) (pp (fiber/status fb))
(pp (parse "(a b)")) (pp (scan-number "0x1f"))
