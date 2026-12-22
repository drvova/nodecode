# A small Lisp: PEG parser, environment model evaluator, closures, macros-ish forms.
(def grammar
  (peg/compile
    ~{:ws (set " \t\r\n")
      :comment (* ";" (any (if-not "\n" 1)))
      :skip (any (+ :ws :comment))
      :symchars (+ :a :d (set "+-*/<>=!?_%&"))
      :number (cmt (<- (* (? "-") :d+ (? (* "." :d+)) (not :symchars))) ,scan-number)
      :symbol (/ (<- (* (not :d) (some :symchars))) ,symbol)
      :bool (+ (/ "#t" true) (/ "#f" false))
      :escape (* "\\" (+ (/ "n" "\n") (/ "t" "\t") (<- (set "\"\\"))))
      :string (/ (* `"` (group (any (+ :escape (<- (if-not `"` 1))))) (+ `"` (error (constant "unterminated string"))))
                 ,|[:str (string/join $)])
      :list (group (* "(" :skip (any (* :form :skip)) (+ ")" (error (/ (* (line) (column)) ,|(string "expected ) at " $0 ":" $1)))))) 
      :quote (/ (* "'" :form) ,|@['quote $])
      :form (+ :number :bool :string :quote :list :symbol)
      :main (* :skip (any (* :form :skip)) (+ -1 (error (/ (* (line) (column) (<- 1)) ,|(string/format "unexpected %q at %d:%d" $2 $0 $1)))))}))

(defn parse-program [src]
  (peg/match grammar src))

(defn make-scope [parent]
  (table/setproto @{} parent))

(defn- truthy? [x] (not (or (= x false) (nil? x))))

(var evaluate nil)

(defn- eval-body [forms env]
  (var result nil)
  (each f forms (set result (evaluate f env)))
  result)

(defn make-lambda [params body env &opt name]
  (def arity (length params))
  (fn lambda [& args]
    (unless (= arity (length args))
      (errorf "%s: expected %d args, got %d" (or name "lambda") arity (length args)))
    (def scope (make-scope env))
    (loop [[i p] :pairs params] (put scope p (args i)))
    (eval-body body scope)))

(def special-forms
  @{'quote (fn [[x] env] x)
    'if (fn [[c t e] env]
          (if (truthy? (evaluate c env))
            (evaluate t env)
            (if (nil? e) nil (evaluate e env))))
    'define (fn [[target & body] env]
              (if (indexed? target)
                (let [[name & params] target]
                  (put env name (make-lambda params body env name))
                  name)
                (do (put env target (evaluate (first body) env)) target)))
    'set! (fn [[name v] env]
            (var e env)
            (while (and e (nil? (table/rawget e name)))
              (set e (table/getproto e)))
            (unless e (errorf "set!: unbound %s" name))
            (put e name (evaluate v env)))
    'lambda (fn [[params & body] env] (make-lambda params body env))
    'let (fn [[bindings & body] env]
           (def scope (make-scope env))
           (each [n v] bindings (put scope n (evaluate v env)))
           (eval-body body scope))
    'begin (fn [forms env] (eval-body forms env))
    'and (fn [forms env]
           (var r true)
           (each f forms (set r (evaluate f env)) (if-not (truthy? r) (break)))
           r)
    'or (fn [forms env]
          (var r false)
          (each f forms (set r (evaluate f env)) (if (truthy? r) (break)))
          r)
    'while (fn [[c & body] env]
             (while (truthy? (evaluate c env)) (eval-body body env)))
    'cond (fn [clauses env]
            (var r nil)
            (each [test & body] clauses
              (when (or (= test 'else) (truthy? (evaluate test env)))
                (set r (eval-body body env))
                (break)))
            r)})

(set evaluate
     (fn evaluate [form env]
       (cond
         (symbol? form)
         (let [v (get env form :unbound)]
           (if (= v :unbound) (errorf "unbound symbol: %s" form) v))
         (and (tuple? form) (= :str (first form))) (last form)
         (array? form)
         (if (empty? form) form
           (let [[head & args] form]
             (if-let [sf (and (symbol? head) (special-forms head))]
               (sf args env)
               (let [f (evaluate head env)
                     vals (map |(evaluate $ env) args)]
                 (unless (or (function? f) (cfunction? f))
                   (errorf "not callable: %q" f))
                 (f ;vals)))))
         form)))

(defn show [x]
  (cond
    (nil? x) "nil"
    (= x true) "#t"
    (= x false) "#f"
    (string? x) (string/format "%q" x)
    (indexed? x) (string "(" (string/join (map show x) " ") ")")
    (or (function? x) (cfunction? x)) "#<procedure>"
    (string x)))

(def globals
  @{'+ + '- - '* * '/ /
    '< < '> > '= deep= '<= <= '>= >=
    '% %
    'car first
    'cdr |(array ;(drop 1 $))
    'cons |@[$0 ;$1]
    'list array
    'null? empty?
    'length length
    'not |(not (truthy? $))
    'append |(array/concat @[] ;$&)
    'display |(do (prin (if (string? $) $ (show $))) nil)
    'newline |(do (print) nil)})

(defn run-source [src]
  (def env (make-scope globals))
  (each form (parse-program src)
    (def v (evaluate form env))
    (print (show form) " => " (show v)))
  env)

(run-source ```
; basic things
(+ 1 2 3)
(define x 10)
(* x x)
(define (fact n) (if (< n 2) 1 (* n (fact (- n 1)))))
(fact 10)
(fact 20)
(define (map f l) (if (null? l) '() (cons (f (car l)) (map f (cdr l)))))
(map (lambda (x) (* x x)) '(1 2 3 4 5))
(define (fold f acc l) (if (null? l) acc (fold f (f acc (car l)) (cdr l))))
(fold + 0 (map (lambda (x) (/ x 2)) (list 1 2 3)))
(define (make-counter)
  (let ((n 0))
    (lambda () (set! n (+ n 1)) n)))
(define c (make-counter))
(c)
(c)
(c)
(define i 0)
(while (< i 3) (display "i=") (display i) (newline) (set! i (+ i 1)))
(cond ((> 1 2) 'a) ((= 1 1) "yes\n\"q\"") (else 'c))
(and 1 #f 2)
(or #f #f 7)
(append '(1 2) '(3) '(4 (5 6)))
-3.25
```)

(defn try-source [src]
  (try
    (do (run-source src) (print "no error"))
    ([err fib]
      (print "error: " err " status " (fiber/status fib)))))

(try-source "(foo 1)")
(try-source "(define x 1) (x 2)")
(try-source "(define (f a b) a) (f 1)")
(try-source "(+ 1 2")
(try-source "(+ 1 2))")
(try-source "\"abc")
(try-source "(car 5)")
(try-source "(set! nope 1)")

(def fib-env (run-source "(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))"))
(def fib (fib-env 'fib))
(print "fib: " (string/join (seq [i :range [0 20]] (string (fib i))) ","))
