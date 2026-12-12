# run.janet -- run every test file, each in a process of its own.
#   janet test/run.janet [NAME ...]
#
# SPDX-License-Identifier: MIT

(import /nodecode/json)
(import /nodecode/util)

(defn main [_ & only]
  # Hermetic: no test asks the real service manager for a gateway unit.
  (os/setenv "NODECODE_SERVICE_MANAGER" "none")
  (def files (sort (filter |(and (string/has-prefix? "test-" $) (string/has-suffix? ".janet" $)) (os/dir "test"))))
  (def chosen (if (empty? only) files (filter (fn [f] (some |(string/find $ f) only)) files)))
  (var pass 0)
  (var fail 0)
  (def failures @[])
  (each f chosen
    (eprint f)
    (def t0 (os/clock :monotonic))
    (def r (util/run ["janet" (string "test/" f)]))
    (eprint (r :err))
    (def line (last (filter |(string/has-prefix? "{" $) (util/lines (r :out)))))
    (def res (when line (try (json/decode line) ([_] nil))))
    (if res
      (do (+= pass (res "pass")) (+= fail (res "fail")) (array/concat failures (res "failures")))
      (do (++ fail) (array/push failures (string f ": crashed (exit " (r :code) ")\n" (r :out)))))
    (eprintf "  => %s in %.1fs" (if (and res (zero? (res "fail"))) "ok" "FAILED") (- (os/clock :monotonic) t0)))
  (print (string "\n" pass " checks passed, " fail " failed"))
  (each x failures (print "  - " x))
  (os/exit (if (zero? fail) 0 1)))
