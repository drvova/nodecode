# Minimised mismatches found by fuzz/run.sh (differential fuzzing against Janet 1.43.1).
# NaN signs are printed by the C library and differ on macOS, so NaNs are checked with nan?.
(defn t [f] (printf "%q" (protect (f))))
# Addresses differ between runs.
(defn ta [f] (print (peg/replace-all ~(* "0x" (some :h)) "0xADDR" (string/format "%q" (protect (f))))))

# strtod.c rounds from the top 54 bits of its bignum: 2^53+1 reads as 2^53+2, 1e23 is off by one ulp.
(t |9007199254740993)
(t |(scan-number "9007199254740993"))
(t |(- 9007199254740993 123456789.125))
(t |(cmp 9007199254740992 9007199254740993))
(t |(= 1e23 (* 1e22 10)))
(t |123456789012345678901234567890)
(t |(scan-number "1.7976931348623159e308"))
(t |(scan-number "0x1.fffffffffffffp1023"))
(t |(scan-number "2.2250738585072011e-308"))
(t |(scan-number "1_000.5"))
(t |(scan-number "ff" 16))
(t |(scan-number "0xff" 16))
(t |(scan-number "1e3" 2))
(t |(scan-number "1"  1))

# %P %Q %M %N color by type; the color sequences do not count as columns.
(t |(string/format "%M" 1))
(t |(string/format "%Q" [1 "a" :k 'sym nil true @"b" @{:a 1}]))
(t |(string/format "%P" @[1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30]))
(t |(string/format "%N" {:a [1 2]}))
(t |(string/format "%.20s|%-8s|%8s" "abc" "de" "f"))

# %j writes numbers with %.17g; a constant tuple keeps a -0.0, an evaluated -0.0 is 0.
(t |(string/format "%j" [math/pi 0.1 1 -0.0 1e300]))
(t |(string/format "%j" -0.0))
(t |(string/format "%j" [-0.0 [1 -0.0]]))

# %s takes only byte sequences without 0 bytes.
(t |(string/format "%s" 1))
(t |(string/format "%s" "a\0b"))
(t |(string/format "%.2s|" :keyword))

# math/gcd and math/lcm work on doubles with fmod.
(t |(math/gcd -0.5 -2.5))
(t |(math/gcd 12 18))
(t |(math/lcm 4 6))
(t |(nan? (math/lcm 0 0)))
(t |(math/lcm -7 5e-324))
(t |(math/gcd math/inf 3))
(t |(math/gcd 12.5 5))

# Two-argument math functions check their arguments left to right.
(t |(math/pow false "x"))
(t |(math/atan2 "1" "2"))
(t |(math/hypot nil :a))

# sum adds each value to an accumulator starting at 0.
(t |(sum ["2"]))
(t |(sum [1 "2"]))
(t |(sum []))

# peg offsets go through janet_gethalfrange.
(t |(peg/match ~(capture "a") "" 2))
(t |(peg/match ~:a "x1y22" -1))
(t |(peg/match ~(capture (any :w)) "abc" -2))
(t |(peg/match ~(capture "a") "a" 1.5))
(t |(peg/match ~(replace (capture (capture (any :w))) ,string/ascii-upper) "aaa" -1))
(t |(peg/find "b" "abcb" -3))
(t |(peg/find-all "b" "abcb" 2))

# = compares numbers with ==, so NaN equals nothing; the same tuple is still equal to itself.
(t |(= {2 math/nan} {2 math/nan}))
(t |(= [math/nan] [math/nan]))
(t |(= math/nan math/nan))
(t |(deep= @[math/nan] @[math/nan]))
(t |(let [x [math/nan]] (= x x)))

# Arithmetic with a double operand is done in doubles.
(t |(nan? (* 0 math/inf)))
(t |(nan? (/ 0 math/nan)))
(t |(string/format "%j" (+ 0 -0.0)))
(t |(% 1 (/ 1 3)))
(t |(% -2147483648 (- math/inf)))
(t |(case (% -1e308 -0.5) 0 :zero :other))
(t |(nan? (% math/inf 2)))
(t |(nan? (% 5.5 0)))
(t |(% 7.5 2))
(t |(% -7.5 2))

# Comparisons of two numbers are IEEE (NaN unordered), so max and min skip a NaN.
(t |(max 1 math/nan 3))
(t |(min 2 math/nan 1))
(t |(max-of [1 math/nan 0]))
(t |(min-of [1 math/nan 0]))
(t |(> math/nan 1))
(t |(>= math/nan 1))
(t |(< 1 math/nan))
(t |(< 1 2 math/nan))
(t |(max "a" 1))
(t |(nan? (math/round math/nan)))

# The core's C functions have type :cfunction.
(t |(type print))
(t |[(function? print) (cfunction? print) (function? map) (type map) (type -)])

# A function called from C (peg.c) with the wrong count reports as janet_call does.
(ta |(peg/match ~(cmt (capture (number (some :d))) ,(fn [x] (> (length x) 1))) "1 2 3"))

# Math functions the C library provides give its results.
(t |(math/hypot -1e308 -7))
(t |(math/cbrt -1e308))
(t |[(math/cbrt 27) (math/log2 8) (math/log10 1000) (math/expm1 1e-10) (math/log1p 1e-10)])
(t |[(math/sinh 1) (math/cosh 1) (math/tanh 0.5) (math/exp2 0.5)])

# - as a value is corelib's varop: one argument x is (- 0 x).
(t |(map - [1 2]))
(t |(map - [nil]))
(t |(- nil))
(t |(let [f -] [(f) (f 5) (f 5 1)]))

# array/push checks its array.
(ta |(array/push (drop 0 (reverse @[])) 1))
(ta |(array/pop [1]))

# string/split searches from start, but its first piece begins at 0.
(t |(string/split "ab" "bc" 1 -1))
(t |(string/split "," "a,b,c,d" 2))
(t |(string/split "," "a,b,c,d" 2 2))
(t |(string/split "," "a,b" 9))

# zero?, pos?, neg?, even? and odd? compare polymorphically, as boot.janet does.
(t |(filter neg? @["-1" -1 nil :k]))
(t |(map pos? [math/nan :k nil "7" 1 -1 0]))
(t |(map zero? [0 0.0 -0.0 "a" nil]))
(t |[(even? 1.5) (even? math/inf) (odd? -3) (odd? 1e300) (even? 4.0) (odd? 3.0)])
(t |(odd? "a"))
(t |(even? nil))
(t |[(zero? (int/s64 0)) (pos? (int/u64 3)) (neg? (int/s64 -2)) (even? (int/s64 4)) (odd? (int/s64 4))])

# buffer/bit-* report a bad index as buffer.c does.
(t |(buffer/bit-set (buffer/new-filled 0 255) 9))
(t |(buffer/bit-set @"a" 8))
(t |(buffer/bit @"a" -1))
(t |(buffer/bit @"a" 1.5))
(t |(buffer/bit @"a" :x))
(t |(buffer/bit-toggle @"a" 7))

# mod and div compute floor(x / y) in doubles, which rounds for dividends near 2^53.
(t |(mod -9007199254740992 3))
(t |(div -9007199254740992 3))
(t |(mod 9007199254740991 10))
(t |(div 9007199254740991 7))
(t |[(mod 7 -2) (mod -7 2) (div -7 2) (mod 5 0) (div 1e300 7)])
