# Minimised mismatches found by coverage-guided fuzzing (fuzz/gen.janet's gen-lib templates,
# which target library functions the other generators never call), against Janet 1.43.1.
# Errors naming a tuple or struct print its address, so only their message head is shown.
(defn t [f] (printf "%q" (protect (f))))
(defn te [f]
  (def [ok v] (protect (f)))
  (print ok " " (if ok (string/format "%q" v) (first (string/split ", got" v)))))

# Calling a number looks the number up in its argument, which must be a data structure.
(t |(3 4))
(t |(0 nil))
(t |(prewalk (fn [x] (if (number? x) (inc x) x)) [1 [2 (3 4)]]))

# buffer/push-uintN check the range; buffer/push-floatN want a number; exactly one value.
(t |(buffer/push-uint16 @"" :be -1))
(t |(buffer/push-uint16 @"" :be 65535))
(t |(buffer/push-uint16 @"" :le 65536))
(t |(buffer/push-uint32 @"" :le 1.5))
(t |(buffer/push-uint32 @"" :be 4294967295))
(t |(buffer/push-uint64 @"" :le -1))
(t |(buffer/push-uint64 @"" :le 1e16))
(t |(buffer/push-uint64 @"" :be (int/s64 -2)))
(t |(buffer/push-float32 @"" :le "x"))
(t |(buffer/push-uint16 @"" :le 1 2))
(t |(buffer/from-bytes 65 256 65.5))

# table/clone, table/clear and table/rawget take only tables; a clone keeps the prototype.
(te |(table/clone {:a 1}))
(te |(table/clear {:a 1}))
(te |(table/rawget {:a 1} :a))
(t |(table/getproto (table/clone (table/setproto @{:a 1} @{:b 2}))))

# put, length, sort and reverse! on values they cannot use.
(te |(put [1 2] 0 1))
(t |(put "ab" 0 1))
(t |(put 'ab 0 1))
(t |(length 5))
(t |(length nil))
(t |(sort @"cab"))
(t |(sort @"cab" >))
(t |(sort [1]))
(t |(sort []))
(t |(sort "ba"))
(te |(sort [2 1]))
(t |(sort 5))
(t |(sort-by - [1]))
(t |(let [b @"abc"] (reverse! b) b))
(t |(reverse! @"abcd"))
(t |(reverse! "a"))
(t |(reverse! "abc"))
(te |(reverse! [1 2]))
(t |(reverse! 5))

# boot.janet's comp of nothing is nil; complement takes one argument; -?> stops at false too.
(t |((comp) 5))
(t |((comp inc inc inc inc inc) 0))
(t |((complement odd?) 2))
(t |(string/slice (last (protect (apply (complement odd?) [2 3]))) -30))
(t |(-?> 1 inc nil? not))
(t |(-?> 1 inc odd?))
(t |(-?>> [1 2] (map inc) empty? not))

# Builtins that boot.janet defines report a wrong argument count as functions do.
(t |(apply inc [1 2]))
(t |(apply odd? []))
(t |(apply first [1 2]))
(t |(apply string/join []))

# The C library's tgamma and lgamma.
(t |(math/gamma 0.5))
(t |(math/gamma -3.5))
# Large results differ in the last digit between C libraries (glibc, ucrt), so this one is a tolerance check.
(t |(< (math/abs (- (/ (math/gamma 100.5) 9.32096310408272e+156) 1)) 1e-13))
(t |(math/log-gamma -0.5))
(t |(math/log-gamma 10))

# Slot numbers of math/frexp, math/ldexp and math/next.
(t |(math/frexp false))
(t |(math/ldexp :a 1))
(t |(math/next 1 :a))

# map, filter and walk call their function left to right.
(def order @[])
(t |(map (fn [x] (array/push order x) (if (= x 2) (error :e)) x) [1 2 3]))
(t |(map (fn [x y] (array/push order [x y]) x) [1 2 3] [4 5]))
(t |(filter (fn [x] (array/push order x)) [1 2 3]))
(t |(keep (fn [x] (array/push order x) nil) @[1 2 3]))
(t |(walk (fn [x] (array/push order x) x) [4 5 6]))
(t |(walk (fn [x] (array/push order x) x) '(7 8)))
(pp order)

# Negative zero, seen through atan2: 0 over a negative number, its negation, and rounding of
# small negative values. (A zero product such as (* 0 -5) still differs; see README.md.)
(def zero (scan-number "0"))
(def neg (scan-number "-5"))
(defn sign [x] (math/atan2 x -1))
(t |(sign (div zero neg)))
(t |(sign (/ zero neg)))
(t |(sign (- zero)))
(t |(sign (math/floor -0.5)))
(t |(sign (math/ceil -0.5)))
(t |(sign (math/trunc -0.5)))
(t |(sign (math/round -0.4)))
(t |(sign (div -0.5 1)))
(t |(sign (- zero zero)))

# buffer/push-word with several words (upstream suite-buffer)
(def bw @"")
(pp (buffer/push-word bw 0xFF 0x11))
(pp (protect (buffer/push-word bw -1)))
