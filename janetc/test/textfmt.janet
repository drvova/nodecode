# Formatting and scanning of numbers, string functions and pushes over many inputs, made with a
# generator seeded alike in both; each line is one result, as Janet gives it.
(def r (math/rng 77))
(defn i [n] (math/rng-int r n))
(defn pick [xs] (in xs (i (length xs))))
(def tens [1 10 100 1000 1e4 1e5 1e6 1e7 1e8 1e10 1e13 1e16 1e19 1e22])
(defn number []
  (def m (- (i 2000000000) 1000000000))
  (case (i 6)
    0 (/ (- (i 200000) 100000) (pick tens))
    1 (/ m (pick tens))
    2 (* m (pick tens))
    3 (/ m 4096)
    4 (- (i 2000) 1000)
    (/ (+ 5 (* 10 (i 1000))) (pick [100 1000 1e4]))))
(def edges [0 -0 0.5 1.5 2.5 -2.5 0.125 0.375 1e15 1e16 123456789012345 999999.5 9999995 99999.95 0.1 1e21 1e22 1e23 -1e-5 1e-4 0.0001234
  5e-324 2.2250738585072014e-308 1.7976931348623157e308 math/inf math/-inf 9007199254740992 -9007199254740992 4503599627370496.5
  2147483648 -2147483649 4294967296 0.045 1.005 2.675 1.115 0.0005 1e17 1e18 0.99999995 0.999999949 99.995 9.995])
(def flags ["" "" "-" "+" " " "0" "-+" "+0" " 0"])
(def widths ["" "" "1" "5" "12" "30"])
(def precs ["" "" ".0" ".1" ".2" ".3" ".6" ".10" ".15" ".17" ".20"])
(defn show [& args] (def [ok v] (protect ((first args) ;(slice args 1)))) (printf "%s [%V]" (if ok "=" "!") v))
(defn real [x] (def f (string "%" (pick flags) (pick widths) (pick precs) (pick ["f" "f" "e" "g" "g" "E" "G"])))
  (prin f " " x " ") (show string/format f x))
(each x edges (print (string x) " " (describe x)) (repeat 4 (real x)))
(repeat 260 (real (number)))
(repeat 60 (def x (number)) (print x " " (= x (scan-number (string/format "%.17g" x)))))
(repeat 150
  (def n (case (i 4) 0 (- (i 2000) 1000) 1 (- (i 2147483647) 1000000000) 2 (* (i 2147483647) 1000) (- (i 300))))
  (def f (string "%" (pick ["" "-" "+" " " "0" "-+" "+0"]) (pick widths) (pick ["" ".0" ".1" ".5" ".12"]) (pick ["d" "i" "x" "X" "o" "u"])))
  (prin f " " n " ") (show string/format f n))
(each s ["" "a" "hello" "\x01b" "x\xFFy" "a longer string"]
  (each f ["%s" "%10s" "%-10s" "%.2s" "%10.3s" "%-10.3s" "%v" "%q" "%.0s" "%V"]
    (prin f " ") (show string/format (string "<" f ">") s) (show string/format f (keyword s)) (show string/format f (buffer s))))
(each f ["%" "%%" "a%%b" "%y" "%5" "%-" "%123d" "%.123d" "%99d" "%99.50f" "%---5d" "%0-5d" "%+ d" "%5c" "%-5c" "%d %d" "%s" "" "%+x" "% x" "%ld" "%n"]
  (each a [65 65.5 -3 nil "s" 1e10] (prin f " ") (show string/format f a)))
(show string/format "%300d" 1) (show string/format "%.200s" "a") (show string/format "%99s%99s%99s" "a" "b" "c") (show string/format "%f" 1e200)
(show string/format "%.99f" 1.7976931348623157e308)

# ---- scan-number ----
(def pieces ["0" "1" "2" "9" "5" "7" "." "e" "E" "-" "+" "_" "x" "r" "a" "f" "&" "0" "0" "3" " " "z" ":"])
(defn scan [s & rest] (def [ok v] (protect (scan-number s ;rest))) (printf "%q %q %V %s" s rest ok (if (number? v) (string/format "%.17g" v) (string v))))
(each s ["" "-" "+" "." "-." "1." ".1" "1e" "1e+" "1e5" "1e-5" "1_000" "_1" "1_" "0x" "0xff" "0xFF.8" "0x1&3" "2r101" "36rzz" "37r1" "1r0"
         "1e400" "-1e400" "1e-400" "00012" "0.30000000000000004" "123456789012345678901234567890" "9007199254740993" "9007199254740992.5"
         "4503599627370497.5" "-0" "-0.0" "+5" "--5" "1.2.3" "nan" "1e0010" "3.14159265358979323846" "2.2250738585072011e-308" "5e-324" "2e-324"
         "1.7976931348623159e308" "0.000000000000000000000000000000000001" "1e22" "1e23" "8.5e22" "12345678901234567.8" "0.123456789012345678"
         "999999999999999.9" "9007199254740991.0" "900719925474099.1"]
  (scan s) (scan s 10) (scan s 16) (scan s 36))
(repeat 150 (scan (string/join (seq [_ :range [0 (+ 1 (i 8))]] (pick pieces)))))
(repeat 200
  (def n (+ 1 (i 19))) (def dot (i (+ 1 n))) (def b (if (= 0 (i 3)) @"-" @""))
  (for k 0 n (when (= k dot) (buffer/push b ".")) (buffer/push b (string (i 10))))
  (when (= 0 (i 4)) (buffer/push b "e" (string (- (i 60) 30))))
  (scan (string b)))

# ---- integers ----
(def ns [0 1 -1 2 -2 31 32 33 -7 255 1.5 2147483647 -2147483648 2147483648 nil "a"])
(each [name f] [["band" band] ["bxor" bxor] ["blshift" blshift] ["brshift" brshift] ["brushift" brushift] ["div" div]]
  (each a ns
    (prin name " " (string/format "%q" a))
    (each b ns (def [ok v] (protect (f a b))) (prin " " (cond (not ok) (if (number? b) "!" v) (nan? v) "nan" v)))   # C libraries print a NaN's sign differently
    (print)))

# ---- strings and buffers ----
(def ss ["" "a" "b" "ab" "abc" "abcabc" "\xff" "\xffa" "Zz" " x y " "\t\n x\v\f\r\0" :a :abc 'ab])
(each f [< = >= compare deep=] (each a ss (each b ss (def v (f a b)) (prin (case v true "t" false "f" v)))) (print))
(each a ss (each f [string/ascii-upper string/ascii-lower string/reverse string/trim string/triml string/trimr string/bytes describe string |(string (keyword $)) |(string (symbol $))] (prinf "%q " (f a))) (print))
(each a ss (each b ["" "a" "b" "ab" "\xff" " "] (each f [string/find string/find-all string/split string/trim string/has-prefix? string/has-suffix?] (def [ok v] (protect (f b a))) (prinf "%q " v))) (print))
(each a ["" "a" "aa" "ab"]
  (each b ["" "xyz" :k @"bb" (fn [x] (string x "!")) (fn [x] nil) (fn [x] 12) 5]
    (each s ["" "a" "aaaa" "abab" "x.a.b" @"aab" :aba]
      (each f [string/replace string/replace-all] (def [ok v] (protect (f a b s))) (prinf "%q " v)))
    (print)))
(each p [[] ["a"] ["a" "b" "c"] @["a" @"b" :c 'd] ["a" 1] ["" "" ""] ["a" nil] '("p" "q")] (each s ["" "," ", " @"--" :k 5] (def [ok v] (protect (string/join p s))) (prinf "%q " v)) (print))
(defn on [f & args] (def b @"hello") (def [ok v] (protect (f b ;args))) (prinf "%q %q; " b (if (= v b) :same v)))
(each x [65 0 255 256 -1 1.5 nil "ab" :kw 'sy @"bb" true 1e10]
  (on buffer/push-byte x) (on buffer/push-byte 65 x 66) (on buffer/push-string x) (on buffer/push-string "x" x "y") (on buffer/push x) (on buffer/push "x" x 66)
  (on buffer/push x x) (on buffer/push-word x) (on buffer/push-word 1 x 2) (on buffer/push-at 2 x) (print))
(on buffer/push-word 4294967295 2147483648) (on buffer/push-word 4294967296) (on buffer/push-word -1) (print)
(each src ["" "abc" "abcdefgh" @"xy"]
  (each d [0 3 5 7 -1 -2] (on buffer/blit src d) (each from [0 1 3 -1] (each to [nil 0 2 3 -1] (on buffer/blit src d from to))))
  (print))
(each d [0 2 5 7 -1] (each from [0 1 4 -2] (each to [nil 0 3 5] (def b @"hello") (protect (buffer/blit b b d from to)) (prinf "%q " b))) (print))
(def b @"%d-") (buffer/push b b) (buffer/push b b b) (print b) (buffer/push-string b b "x" b) (print b)
(def b @"ab") (buffer/format b "%s|%v" b b) (print b)
(def b @"abc") (buffer/format-at b 1 "%d" 12345) (print b) (buffer/format-at b -2 "ZZZ") (print b)
(def o @"") (with-dyns [:out o] (printf "%d %s" 1 "x") (prin 1.5 "y" :k nil true) (print -0 " " 1e100)) (pp o)
(def o @[]) (with-dyns [:out (fn [x] (array/push o x))] (printf "%d %s" 1 "x") (print "a" 1) (prin "b")) (pp o)
# %j (pp.c print_jdn_one): entries in the order of the slots, no class name, and what was printed before an error stays.
(each x [{:a 1 :b 2 :c 3 "d" 4 5 6 'e 7} @{:a 1 :b 2 :c 3 "d" 4 5 6 'e 7} (table/setproto @{1 2} @{:_name "Foo"}) (struct/with-proto {:_name "Bar"} 1 2) [1 '[2 3] @[4 @"5"] nil true 0.1 1e100]
         {:a print} [1 2 print 3] math/inf (- math/inf) [math/nan] @[(int/s64 1)] (coro 1) [[[[1]]]]]
  (on buffer/format "%j|" x) (def [ok v] (protect (string/format "%j" x))) (if ok (print v) (print (string/has-prefix? "cannot" v))))
(def cyc @[1]) (array/push cyc cyc) (def b @"") (def [ok v] (protect (buffer/format b "%j" cyc))) (printf "%q %q %d" ok v (length b))
# A format is a C string: it ends at a NUL, and the printing functions refuse one that has a NUL.
(each f ["a\0b%d" "%d\0%d" "\0" "%\0d" "a%5\0" "%s\0"] (printf "%q" (protect (string/format f 1))) (on buffer/format f 1) (print))
(each f [printf prinf eprintf eprinf (partial xprintf stdout) (partial xprinf nil)] (printf "%q" (protect (f "a\0b"))))
(printf "%q %q" (protect (buffer/format-at @"abcdef" 2 "z\0y")) (protect (string/format "%c%c" 65.0 -0.0)))
