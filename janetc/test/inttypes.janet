# 64-bit integer boxes (inttypes.c): constructors, reader literals, printing, operators.
(print (int/s64 -5) " " (int/u64 "0xff") " " -258:s " " 3_141_592:u " " 10:n)
(print (type 1:s) " " (type 1:u) " " (abstract? 1:s) " " (number? 1:s) " " (int? 1:s))
(print (describe 7:s) " " (string/format "%q %j %j" 7:u -258:s 18446744073709551615:u))
(print (deep= (parse (string/format "%j" @[1:s 2:u])) @[1:s 2:u]))
(print (int/s64 "0x7fff_ffff_ffff_ffff") " " (int/u64 "32rvv_vv_vv_vv") " " (int/s64 (math/pow 2 53)))
(print (get (protect (int/u64 "0x1_ffff_ffff_ffff_ffff")) 1))
(print (get (protect (int/s64 1.5)) 1))
(print (get (protect (int/u64 -1)) 1))
# Arithmetic dispatches to the methods, the right operand's r-method when the left is a number.
(print (+ 1 2:s) " " (- 10 3:u) " " (- 3:s) " " (* 2 3:s 4) " " (/ 7:s 2) " " (% -7:s 2))
(print (div -7:s 2) " " (mod -7:s 2) " " (mod 7:s 0) " " (mod -0x8000_0000_0000_0000:s -1) " " (mod 7:u 0))
(print (+ 0x7FFF_FFFF_FFFF_FFFF:s 1) " " (- 0:u 1) " " (* 0x1_0000_0000:u 0x1_0000_0000:u))
(print (bor 10 5:s) " " (band 0xff:u 0x0f) " " (bxor 1:s 3) " " (bnot 0:s) " " (bnot 0:u))
(print (blshift 1:u 63) " " (brshift -8:s 1) " " (brushift 16:u 2))
(print (:/ 0xffff_ffff_ffff_ffff:u 8 2) " " (:+ 1:s 2 3 4))
(each f [|(/ 7:s 0) |(div -0x8000_0000_0000_0000:s -1) |(% 1:u 0) |(+ 1:s :a)]
  (print (get (protect (f)) 1)))
# Equality and the primitive order are by type first; compare looks at the values.
(print (= 1:s 1:s) " " (= 1:s 1:u) " " (= 1:s 1) " " (< 1 0:s) " " (= (hash 5:u) (hash (int/u64 "5"))))
(print (compare 3:s 3:u) " " (compare -3:s 3:u) " " (compare 3 4:s) " " (compare 2:u 3) " " (compare 1:s (/ 0 0)))
(print (compare= 0 (- 1000:u 1000)) " " (odd? 1001:u) " " (even? -1000:s) " " (zero? 0:s) " " (neg? -1:s))
(def t @{1:s :one 1:u :uone})
(print (get t (int/s64 "1")) " " (get t 1:u) " " (get t 1) " " (length t))
# Conversions.
(print (int/to-number 0xFaFa:u) " " (int/to-number -9_007_199_254_740_991:s))
(print (get (protect (int/to-number 9_007_199_254_740_993:u)) 1))
(print (string/format "%q" (int/to-bytes -5:s :be)) " " (string/format "%q" (int/to-bytes 300:u :le @"ab")))
(print (get (protect (int/to-bytes 0:u :little)) 1))
(print (string/format "%q" (buffer/push-uint64 @"" :be 0x0102:u)))
# PEG integer captures wider than 6 bytes are boxes.
(print (string/format "%j" (peg/match '(* (int 8) (uint-be 8) (int 2)) "\xff\xff\xff\xff\xff\xff\xff\xff\0\0\0\0\0\0\x01\x2c\xfe\xff")))
