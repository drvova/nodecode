# Gaps found by running upstream suites with their eval/compile/subprocess forms removed.

# A defn repeated with no other form in between shadows the first (suite-boot case-4).
(defn twice [&] 1)
(defn twice [&] 2)
(print (twice))

# walk keeps a bracket tuple's brackets (boot.janet keep-syntax!).
(pp (tuple/type (walk identity '[1 2])))
(pp (tuple/type (postwalk identity '[1 [2]])))
(pp (tuple/type (walk identity '(1 2))))

# thaw and thaw-keep-keys flatten a struct's prototypes (struct/proto-flatten).
(def s (struct/with-proto {:a [1 2] :b 1} :b 2 :c "x"))
(print (deep= (thaw s) @{:a @[1 2] :b 2 :c @"x"}))
(print (deep= (thaw-keep-keys s) @{:a @[1 2] :b 2 :c @"x"}))
(def flat (struct/proto-flatten s))
(print (deep= flat {:a [1 2] :b 2 :c "x"}))
(pp (struct/getproto flat))
(print (first (protect (struct/proto-flatten @{}))))

# A *out* function runs through janet_call: an await or a yield in it becomes an error.
(defn sleep-print [x] (ev/sleep 0) (print x))
(def [ok msg] (protect (with-dyns [*out* sleep-print] (prin :foo))))
(print ok " " msg)
(def c (ev/chan 0))
(def [ok msg] (protect (with-dyns [*out* (fn [x] (ev/give c x))] (prin :foo))))
(print ok " " msg)
(def [ok msg] (protect (with-dyns [*out* (fn [x] (ev/take c))] (prin :foo))))
(print ok " " msg)
(def f (fiber/new (fn [] (with-dyns [*out* (fn [x] (yield 7))] (prin :a))) :e))
(print (resume f) " " (fiber/status f))
# A fiber the callback resumes may still yield to it.
(def b @"")
(with-dyns [*out* (fn [x] (buffer/push b (resume (coro (yield x)))))] (prin "inner"))
(print b)
(print "done")
