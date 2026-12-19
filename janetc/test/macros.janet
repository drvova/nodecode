# Macro expansion: values unquoted into expansions, as-macro, compile-time reads of
# top-level bindings, nested quasiquote, and def in expression position.

# A function value unquoted into an expansion refers to its binding.
(defn- tenfold [x] (* 10 x))
(defmacro add1 [x] ~(,+ ,x 1))
(defmacro tenfold-of [x] ~(,tenfold ,x))
(print (add1 4) " " (tenfold-of 2))

# as-macro with a macro value unquoted into a template (boot.janet calls f, so a bare
# macro name is an error there).
(defmacro inc1 [x] ~(+ ,x 1))
(defmacro via-value [x] ~(as-macro ,inc1 ,x))
(print (via-value 3) " " (via-value 5))

# Macro bodies read and update top-level def/var at expansion time.
(def five 5)
(defmacro get-five [] five)
(var cnt 0)
(defmacro upcnt [] (++ cnt))
(print (get-five) " " (upcnt) " " (upcnt))

# Shape of the helper.janet assert macros.
(var passed 0)
(defn- check [x e] (when x (++ passed)) (unless x (print "failed: " e)) x)
(defmacro check-that [x &opt e]
  (def xx (gensym))
  (default e (string/format "%j" x))
  ~(do (def ,xx ,x) (,check ,xx ,e) ,xx))
(defmacro check-error [msg & forms]
  (def errsym (keyword (gensym)))
  ~(as-macro ,check-that (= ,errsym (try (do ,;forms) ([_] ,errsym))) ,msg))
(check-that (= 1 1))
(check-error "raises" (error :boom))
(print "passed " passed)

# Nested quasiquote: only level-0 unquotes are evaluated.
(def nested ~(a ~(b ,(+ 1 2) ,(foo ,(+ 1 3) d) e) f))
(print (deep= nested '(a ~(b ,(+ 1 2) ,(foo 4 d) e) f)))
(print (string/format "%j" nested))

# def in expression position binds in the enclosing scope.
(do
  (def a (def b 500))
  (print a " " b)
  (var c (var d 280))
  (print c " " d))
(do
  (if (def x 1) (print "if " x))
  (if (def x nil) (print "unreachable") (print "else " (nil? x)))
  (cond
    (def a false) (print "unreachable")
    (def b nil) (print "unreachable")
    (print "cond " a " " b))
  (var n 0)
  (defn next-n [] (when (< n 3) (++ n) n))
  (var arr @[])
  (while (def x (next-n)) (array/push arr x))
  (print "while " (string/join (map string arr) ",")))
(print (tenfold (def q 3)) " " q)

# Paren-tuple destructuring.
(def (p1 p2) [7 8])
(print p1 " " p2)

# try with an empty binding, and with a fiber binding.
(print (try (error :error) ([] :caught)))
(try (error :x) ([e fib] (print e " " (fiber? fib) " " (fiber/status fib))))
(print (try :fine ([e fib] :unreachable)))

# tracev upscopes its def.
(do (tracev (def zz 1)) (print "zz " zz))
