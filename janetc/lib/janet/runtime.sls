#!chezscheme
;; (janet runtime): the value model and builtins every lowered Janet program links against.
;;
;; Value model (shared with the reader and the macro expander):
;;   nil      -> Chez (void)              true/false -> #t/#f
;;   number   -> Chez number (exact integers from literals; `/` yields flonums for non-integers)
;;   string   -> Chez string              keyword    -> interned `jkw` record
;;   symbol   -> Chez symbol              tuple      -> vector (a quoted paren form is a list)
;;   @[...]   -> `jarray` (growable)      @"..."     -> `jbuffer` (growable bytevector)
;;   {...}    -> immutable equal? hashtable   @{...} -> mutable equal? hashtable
;;   fiber    -> `jfiber` record driven by one-shot continuations
;;
;; Every Janet-visible binding carries a `$` prefix so user names never collide with Chez.
(library (janet runtime)
  (export
    jnil jtruthy jmain $kw jkw? jkw-name rd-coll make-rd-coll rd-coll? rd-coll-kind rd-coll-items
    jarray? jarray-data jarray-count list->jarray jbuffer? string->jbuffer
    $< $> $<= $>= $= $not= $/ $% $mod $+ $- $* $call $apply-ds jerror-raise jerror-value
    $make-struct $make-table $make-array $make-buffer $->list $each $eachk $eachp
    $print $prin $string $describe $length $get $in $put $array/push $array/pop $array/peek
    $array/concat $buffer/push-string $keys $values $pairs $map $filter $reduce $range $sum
    $inc $dec $not $nil? $number? $string? $keyword? $symbol? $array? $tuple? $table? $struct?
    $function? $fiber? $buffer? $even? $odd? $zero? $pos? $neg? $type $error $tuple $array
    $struct $table $identity $apply $max $min $string/join $string/format $printf $gensym
    $fiber/new $fiber/status $resume $yield $first $last $empty?)
  (import (chezscheme))

  (define jnil (void))
  (define-syntax jtruthy
    (syntax-rules () [(_ e) (let ([v e]) (not (or (eq? v #f) (eq? v jnil))))]))

  ;; ---- keywords -----------------------------------------------------------
  (define-record-type jkw (fields name) (sealed #t) (nongenerative janet-kw))
  (define kw-table (make-hashtable string-hash string=?))
  (define ($kw name)
    (or (hashtable-ref kw-table name #f)
        (let ([k (make-jkw (string->immutable-string name))])
          (hashtable-set! kw-table name k)
          k)))

  ;; Unevaluated collection literal produced by the reader ({} @{} @[] @"").
  (define-record-type rd-coll (fields kind items) (nongenerative janet-rd-coll))

  ;; ---- arrays & buffers ---------------------------------------------------
  (define-record-type jarray (fields (mutable data) (mutable count)) (nongenerative janet-array))
  (define (list->jarray xs)
    (let ([v (list->vector xs)]) (make-jarray v (vector-length v))))
  (define (jarray-reserve! a n)
    (let ([d (jarray-data a)])
      (when (> n (vector-length d))
        (let ([nd (make-vector (max n (* 2 (vector-length d)) 4) jnil)])
          (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count a))) (vector-set! nd i (vector-ref d i)))
          (jarray-data-set! a nd)))))
  (define (jarray-push! a x)
    (let ([n (jarray-count a)])
      (jarray-reserve! a (fx+ n 1))
      (vector-set! (jarray-data a) n x)
      (jarray-count-set! a (fx+ n 1))))

  (define-record-type jbuffer (fields (mutable bytes) (mutable len)) (nongenerative janet-buffer))
  (define (string->jbuffer s)
    (let ([b (string->utf8 s)]) (make-jbuffer b (bytevector-length b))))
  (define (jbuffer-append! buf bv)
    (let* ([n (jbuffer-len buf)] [m (bytevector-length bv)] [need (+ n m)])
      (when (> need (bytevector-length (jbuffer-bytes buf)))
        (let ([nb (make-bytevector (max need (* 2 n) 8) 0)])
          (bytevector-copy! (jbuffer-bytes buf) 0 nb 0 n)
          (jbuffer-bytes-set! buf nb)))
      (bytevector-copy! bv 0 (jbuffer-bytes buf) n m)
      (jbuffer-len-set! buf need)))
  (define (jbuffer->string b)
    (let ([out (make-bytevector (jbuffer-len b))])
      (bytevector-copy! (jbuffer-bytes b) 0 out 0 (jbuffer-len b))
      (utf8->string out)))

  ;; ---- errors ---------------------------------------------------------------
  (define-record-type jerror (fields payload) (nongenerative janet-error))
  (define (jerror-raise v) (raise (make-jerror v)))
  (define ($error v) (jerror-raise v))
  ;; The value a `try` handler sees: the raised Janet value, or a message for host conditions.
  (define (jerror-value c)
    (cond [(jerror? c) (jerror-payload c)]
          [(and (condition? c) (message-condition? c))
           (let ([irr (if (irritants-condition? c) (condition-irritants c) '())])
             (if (null? irr)
                 (condition-message c)
                 (apply format (string-append "~a" (apply string-append (map (lambda (_) " ~s") irr)))
                        (condition-message c) irr)))]
          [else c]))
  (define (jfail fmt . args) (jerror-raise (apply format fmt args)))

  ;; ---- numbers --------------------------------------------------------------
  (define (num-check who x) (unless (number? x) (jfail "~a: expected number, got ~a" who ($describe x))))
  (define (fold-num who op id)
    (case-lambda
      [() id]
      [(a) (num-check who a) (op id a)]
      [(a b) (num-check who a) (num-check who b) (op a b)]
      [(a . rest) (let loop ([acc a] [xs rest])
                    (if (null? xs) acc (begin (num-check who (car xs)) (loop (op acc (car xs)) (cdr xs)))))]))
  (define $+ (fold-num '+ + 0))
  (define $* (fold-num '* * 1))
  (define $-
    (case-lambda [(a) (num-check '- a) (- a)] [(a . rest) (apply (fold-num '- - 0) a rest)]))
  (define (div2 a b)
    (num-check '/ a) (num-check '/ b)
    (cond [(and (exact? b) (zero? b)) (/ (inexact a) 0.0)]
          [else (let ([r (/ a b)]) (if (and (exact? r) (not (integer? r))) (inexact r) r))]))
  (define $/
    (case-lambda [(a) (div2 1 a)] [(a . rest) (fold-left div2 a rest)]))
  (define ($% a b) (num-check '% a) (num-check '% b)
    (if (and (exact? a) (exact? b)) (remainder a b) (let ([x (inexact a)] [y (inexact b)]) (fl- x (fl* y (fltruncate (fl/ x y)))))))
  (define ($mod a b) (num-check 'mod a) (num-check 'mod b)
    (if (and (exact? a) (exact? b)) (modulo a b) (flmod (inexact a) (inexact b))))

  ;; Janet orders numbers numerically and other values of one type by content.
  (define (jcompare a b)
    (cond [(and (number? a) (number? b)) (cond [(< a b) -1] [(> a b) 1] [else 0])]
          [(and (string? a) (string? b)) (cond [(string<? a b) -1] [(string>? a b) 1] [else 0])]
          [(and (jkw? a) (jkw? b)) (jcompare (jkw-name a) (jkw-name b))]
          [else (jfail "cannot compare ~a and ~a" ($describe a) ($describe b))]))
  (define (chain ok?)
    (case-lambda
      [(a b) (ok? (jcompare a b))]
      [(a . rest) (let loop ([a a] [xs rest])
                    (or (null? xs) (and (ok? (jcompare a (car xs))) (loop (car xs) (cdr xs)))))]))
  (define $< (chain (lambda (c) (fx< c 0))))
  (define $> (chain (lambda (c) (fx> c 0))))
  (define $<= (chain (lambda (c) (fx<= c 0))))
  (define $>= (chain (lambda (c) (fx>= c 0))))

  ;; Structural for values (numbers, strings, tuples, structs); identity for mutable data.
  (define (jequal? a b)
    (cond [(eq? a b) #t]
          [(and (number? a) (number? b)) (= a b)]
          [(and (string? a) (string? b)) (string=? a b)]
          [(and (vector? a) (vector? b))
           (and (fx= (vector-length a) (vector-length b))
                (let loop ([i 0]) (or (fx= i (vector-length a))
                                      (and (jequal? (vector-ref a i) (vector-ref b i)) (loop (fx+ i 1))))))]
          [(and (pair? a) (pair? b)) (and (jequal? (car a) (car b)) (jequal? (cdr a) (cdr b)))]
          [(and (struct? a) (struct? b))
           (and (fx= (hashtable-size a) (hashtable-size b))
                (let-values ([(ks vs) (hashtable-entries a)])
                  (let loop ([i 0])
                    (or (fx= i (vector-length ks))
                        (and (jequal? (vector-ref vs i) (hashtable-ref b (vector-ref ks i) (void)))
                             (loop (fx+ i 1)))))))]
          [else #f]))
  (define $=
    (case-lambda [(a b) (jequal? a b)]
                 [(a . rest) (for-all (lambda (x) (jequal? a x)) rest)]))
  (define ($not= . xs) (not (apply $= xs)))

  ;; ---- collections ----------------------------------------------------------
  (define (struct? x) (and (hashtable? x) (not (hashtable-mutable? x))))
  (define (table? x) (and (hashtable? x) (hashtable-mutable? x)))
  ;; Janet numbers are all doubles, so 1 and 1.0 must name the same key.
  (define (jkey k) (if (and (flonum? k) (flinteger? k) (< (abs k) 1e15)) (exact k) k))
  (define (new-table) (make-hashtable equal-hash equal?))
  (define (fill-table! h kvs)
    (let loop ([xs kvs])
      (cond [(null? xs) h]
            [(null? (cdr xs)) (jfail "odd number of arguments to struct/table")]
            [else (let ([v (cadr xs)])
                    (unless (eq? v jnil) (hashtable-set! h (jkey (car xs)) v))
                    (loop (cddr xs)))])))
  (define ($make-table . kvs) (fill-table! (new-table) kvs))
  (define ($make-struct . kvs) (hashtable-copy (fill-table! (new-table) kvs) #f))
  (define ($make-array . xs) (list->jarray xs))
  (define ($make-buffer s) (string->jbuffer s))
  (define $table $make-table)
  (define $struct $make-struct)
  (define $array $make-array)
  (define ($tuple . xs) (list->vector xs))

  (define (index-ok? k n) (and (fixnum? k) (fx>= k 0) (fx< k n)))
  (define $get
    (case-lambda
      [(ds k) ($get ds k jnil)]
      [(ds k dflt)
       (cond [(jarray? ds) (if (index-ok? k (jarray-count ds)) (vector-ref (jarray-data ds) k) dflt)]
             [(vector? ds) (if (index-ok? k (vector-length ds)) (vector-ref ds k) dflt)]
             [(hashtable? ds) (hashtable-ref ds (jkey k) dflt)]
             [(string? ds) (let ([b (string->utf8 ds)])
                             (if (index-ok? k (bytevector-length b)) (bytevector-u8-ref b k) dflt))]
             [(jbuffer? ds) (if (index-ok? k (jbuffer-len ds)) (bytevector-u8-ref (jbuffer-bytes ds) k) dflt)]
             [(list? ds) (if (and (fixnum? k) (fx>= k 0) (fx< k (length ds))) (list-ref ds k) dflt)]
             [(eq? ds jnil) dflt]
             [else (jfail "get: cannot index ~a" ($describe ds))])]))
  (define $in $get)

  (define ($put ds k v)
    (cond [(jarray? ds)
           (unless (and (fixnum? k) (fx>= k 0)) (jfail "put: bad array index ~a" ($describe k)))
           (jarray-reserve! ds (fx+ k 1))
           (vector-set! (jarray-data ds) k v)
           (when (fx>= k (jarray-count ds)) (jarray-count-set! ds (fx+ k 1)))]
          [(table? ds) (if (eq? v jnil) (hashtable-delete! ds (jkey k)) (hashtable-set! ds (jkey k) v))]
          [(jbuffer? ds)
           (unless (index-ok? k (jbuffer-len ds)) (jfail "put: buffer index out of range"))
           (bytevector-u8-set! (jbuffer-bytes ds) k v)]
          [else (jfail "put: cannot mutate ~a" ($describe ds))])
    ds)

  (define ($length ds)
    (cond [(jarray? ds) (jarray-count ds)]
          [(vector? ds) (vector-length ds)]
          [(string? ds) (bytevector-length (string->utf8 ds))]
          [(hashtable? ds) (hashtable-size ds)]
          [(jbuffer? ds) (jbuffer-len ds)]
          [(list? ds) (length ds)]
          [else (jfail "length: no length for ~a" ($describe ds))]))

  ;; Values of an indexed or associative collection as a Scheme list (iteration order for tables is unspecified).
  (define ($->list ds)
    (cond [(jarray? ds) (let loop ([i (fx- (jarray-count ds) 1)] [acc '()])
                          (if (fx< i 0) acc (loop (fx- i 1) (cons (vector-ref (jarray-data ds) i) acc))))]
          [(vector? ds) (vector->list ds)]
          [(list? ds) ds]
          [(hashtable? ds) (vector->list (hashtable-values ds))]
          [(string? ds) (bytevector->u8-list (string->utf8 ds))]
          [(jbuffer? ds) (let loop ([i (fx- (jbuffer-len ds) 1)] [acc '()])
                           (if (fx< i 0) acc (loop (fx- i 1) (cons (bytevector-u8-ref (jbuffer-bytes ds) i) acc))))]
          [(eq? ds jnil) '()]
          [else (jfail "cannot iterate over ~a" ($describe ds))]))

  (define ($each ds f)
    (cond [(jarray? ds)
           ;; Re-read the count each step so pushes during iteration are visited, as in Janet.
           (let loop ([i 0]) (when (fx< i (jarray-count ds)) (f (vector-ref (jarray-data ds) i)) (loop (fx+ i 1))))]
          [(vector? ds) (vector-for-each f ds)]
          [(jfiber? ds)
           (let loop ()
             (let ([v ($resume ds)])
               (unless (memq (jfiber-status ds) '(dead error)) (f v) (loop))))]
          [else (for-each f ($->list ds))])
    jnil)
  (define (keys-of ds)
    (cond [(hashtable? ds) (vector->list (hashtable-keys ds))]
          [else (iota ($length ds))]))
  (define ($eachk ds f) (for-each f (keys-of ds)) jnil)
  (define ($eachp ds f) (for-each (lambda (k) (f (vector k ($get ds k)))) (keys-of ds)) jnil)
  (define ($keys ds) (list->jarray (keys-of ds)))
  (define ($values ds) (list->jarray ($->list ds)))
  (define ($pairs ds) (list->jarray (map (lambda (k) (vector k ($get ds k))) (keys-of ds))))

  (define ($array/push a . xs) (for-each (lambda (x) (jarray-push! a x)) xs) a)
  (define ($array/pop a)
    (let ([n (jarray-count a)])
      (if (fx= n 0) jnil
          (let ([x (vector-ref (jarray-data a) (fx- n 1))])
            (vector-set! (jarray-data a) (fx- n 1) jnil)
            (jarray-count-set! a (fx- n 1))
            x))))
  (define ($array/peek a) (let ([n (jarray-count a)]) (if (fx= n 0) jnil (vector-ref (jarray-data a) (fx- n 1)))))
  (define ($array/concat a . parts)
    (for-each (lambda (p) (if (or (jarray? p) (vector? p)) (for-each (lambda (x) (jarray-push! a x)) ($->list p))
                              (jarray-push! a p)))
              parts)
    a)
  (define ($buffer/push-string b . ss)
    (for-each (lambda (s) (jbuffer-append! b (string->utf8 (if (jbuffer? s) (jbuffer->string s) s)))) ss)
    b)
  (define ($first ds) ($get ds 0))
  (define ($last ds) (let ([n ($length ds)]) (if (fx= n 0) jnil ($get ds (fx- n 1)))))
  (define ($empty? ds) (fx= ($length ds) 0))

  (define $map
    (case-lambda
      [(f ds) (list->jarray (map f ($->list ds)))]
      [(f . dss) (let ([ls (map $->list dss)])
                   (let ([n (apply min (map length ls))])
                     (list->jarray (apply map f (map (lambda (l) (list-head l n)) ls)))))]))
  (define ($filter p ds) (list->jarray (filter (lambda (x) (jtruthy (p x))) ($->list ds))))
  (define ($reduce f init ds) (fold-left f init ($->list ds)))
  (define $range
    (case-lambda
      [(n) ($range 0 n 1)]
      [(a b) ($range a b 1)]
      [(a b s) (let loop ([i a] [acc '()])
                 (if (if (> s 0) (>= i b) (<= i b)) (list->jarray (reverse acc)) (loop (+ i s) (cons i acc))))]))
  (define ($sum ds) (apply $+ ($->list ds)))
  (define ($max . xs) (fold-left (lambda (a b) (if (fx> (jcompare b a) 0) b a)) (car xs) (cdr xs)))
  (define ($min . xs) (fold-left (lambda (a b) (if (fx< (jcompare b a) 0) b a)) (car xs) (cdr xs)))
  (define ($inc x) ($+ x 1))
  (define ($dec x) ($- x 1))
  (define ($identity x) x)
  (define ($apply f . args)
    (let ([all (let loop ([xs args]) (if (null? (cdr xs)) ($->list (car xs)) (cons (car xs) (loop (cdr xs)))))])
      (apply $call f all)))

  ;; Janet lets data structures and keywords sit in call position.
  (define ($call f . args)
    (cond [(procedure? f) (apply f args)]
          [else ($apply-ds f args)]))
  (define ($apply-ds f args)
    (cond [(jkw? f) (apply $get (car args) f (cdr args))]
          [(or (hashtable? f) (jarray? f) (vector? f) (string? f) (jbuffer? f)) (apply $get f args)]
          [else (jfail "~a is not callable" ($describe f))]))

  ;; ---- predicates & types ---------------------------------------------------
  (define ($not x) (not (jtruthy x)))
  (define ($nil? x) (eq? x jnil))
  (define ($number? x) (number? x))
  (define ($string? x) (string? x))
  (define ($keyword? x) (jkw? x))
  (define ($symbol? x) (symbol? x))
  (define ($array? x) (jarray? x))
  (define ($tuple? x) (or (vector? x) (pair? x)))
  (define ($table? x) (table? x))
  (define ($struct? x) (struct? x))
  (define ($function? x) (procedure? x))
  (define ($fiber? x) (jfiber? x))
  (define ($buffer? x) (jbuffer? x))
  (define ($even? x) (even? x))
  (define ($odd? x) (odd? x))
  (define ($zero? x) (and (number? x) (zero? x)))
  (define ($pos? x) (> x 0))
  (define ($neg? x) (< x 0))
  (define ($type x)
    ($kw (cond [(eq? x jnil) "nil"] [(boolean? x) "boolean"] [(number? x) "number"] [(string? x) "string"]
               [(jkw? x) "keyword"] [(symbol? x) "symbol"] [(jarray? x) "array"] [($tuple? x) "tuple"]
               [(table? x) "table"] [(struct? x) "struct"] [(jbuffer? x) "buffer"] [(jfiber? x) "fiber"]
               [(procedure? x) "function"] [else "abstract"])))
  (define gensym-counter 0)
  (define ($gensym)
    (set! gensym-counter (+ gensym-counter 1))
    (string->symbol (format "_~5,'0d" gensym-counter)))

  ;; ---- printing ---------------------------------------------------------------
  (define (num->string x)
    (cond [(and (exact? x) (integer? x)) (number->string x)]
          [(and (flonum? x) (flinteger? x) (< (abs x) 1e15)) (number->string (exact x))]
          [(and (exact? x) (rational? x)) (num->string (inexact x))]
          [(flonum? x) (cond [(flnan? x) "nan"] [(fl= x +inf.0) "inf"] [(fl= x -inf.0) "-inf"]
                             [else (number->string x)])]
          [else (number->string x)]))
  (define (sorted-entries h)
    (let-values ([(ks vs) (hashtable-entries h)])
      (list-sort (lambda (a b) (string<? (car a) (car b)))
                 (map (lambda (k v) (cons ($describe k) ($describe v))) (vector->list ks) (vector->list vs)))))
  (define (join-strs strs) (if (null? strs) "" (fold-left (lambda (a s) (string-append a " " s)) (car strs) (cdr strs))))
  (define ($describe x)
    (cond [(string? x) (format "~s" x)]
          [(jbuffer? x) (string-append "@" (format "~s" (jbuffer->string x)))]
          [else (render x)]))
  (define (render x)
    (cond [(eq? x jnil) "nil"]
          [(eq? x #t) "true"] [(eq? x #f) "false"]
          [(number? x) (num->string x)]
          [(string? x) x]
          [(jbuffer? x) (jbuffer->string x)]
          [(jkw? x) (string-append ":" (jkw-name x))]
          [(symbol? x) (symbol->string x)]
          [(jarray? x) (string-append "@[" (join-strs (map $describe ($->list x))) "]")]
          [(or (vector? x) (list? x)) (string-append "(" (join-strs (map $describe ($->list x))) ")")]
          [(hashtable? x)
           (string-append (if (table? x) "@{" "{")
                          (join-strs (map (lambda (p) (string-append (car p) " " (cdr p))) (sorted-entries x)))
                          "}")]
          [(jfiber? x) "<fiber>"]
          [(procedure? x) "<function>"]
          [else (format "<~a>" x)]))
  (define (to-string x) (if (jkw? x) (jkw-name x) (render x)))
  (define ($string . xs) (apply string-append (map to-string xs)))
  (define ($prin . xs) (for-each (lambda (x) (display (to-string x))) xs) jnil)
  (define ($print . xs) (apply $prin xs) (newline) jnil)
  (define ($string/join parts . sep)
    (let ([sep (if (null? sep) "" (car sep))] [ps (map to-string ($->list parts))])
      (if (null? ps) "" (fold-left (lambda (a s) (string-append a sep s)) (car ps) (cdr ps)))))
  ;; Supports %s %d %v %q %f %.Nf %%; enough for diagnostic output.
  (define ($string/format fmt . args)
    (let ([n (string-length fmt)] [out (open-output-string)])
      (let loop ([i 0] [args args])
        (cond
          [(fx>= i n) (get-output-string out)]
          [(and (char=? (string-ref fmt i) #\%) (fx< (fx+ i 1) n))
           (let scan ([j (fx+ i 1)])
             (let ([c (string-ref fmt j)])
               (if (or (char-numeric? c) (char=? c #\.)) (scan (fx+ j 1))
                   (let ([spec (substring fmt (fx+ i 1) j)])
                     (case c
                       [(#\%) (write-char #\% out) (loop (fx+ j 1) args)]
                       [(#\s) (display (to-string (car args)) out) (loop (fx+ j 1) (cdr args))]
                       [(#\d) (display (num->string (round (car args))) out) (loop (fx+ j 1) (cdr args))]
                       [(#\v #\q) (display ($describe (car args)) out) (loop (fx+ j 1) (cdr args))]
                       [(#\f) (let* ([digits (if (and (fx> (string-length spec) 1) (char=? (string-ref spec 0) #\.))
                                                 (string->number (substring spec 1 (string-length spec))) 6)])
                                (display (format (string-append "~," (number->string digits) "f") (inexact (car args))) out))
                              (loop (fx+ j 1) (cdr args))]
                       [else (jfail "string/format: unsupported directive %~a" c)])))))]
          [else (write-char (string-ref fmt i) out) (loop (fx+ i 1) args)]))))
  (define ($printf fmt . args) (display (apply $string/format fmt args)) (newline) jnil)

  ;; ---- fibers -------------------------------------------------------------------
  ;; A fiber runs its function on its own continuation. `resume` records where to return
  ;; (caller) and jumps in; `yield` records where to continue (k) and jumps back to the caller.
  ;; Each continuation is entered at most once, so one-shot call/1cc suffices.
  (define-record-type jfiber
    (fields fn (mutable k) (mutable caller) (mutable status) (mutable error))
    (nongenerative janet-fiber))
  (define current-fiber #f)
  (define ($fiber/new f . _)
    (unless (procedure? f) (jfail "fiber/new: expected function"))
    (make-jfiber f #f #f 'new #f))
  (define ($fiber/status f) ($kw (symbol->string (jfiber-status f))))
  (define (fiber-start fb val)
    (let* ([f (jfiber-fn fb)]
           [out (guard (c [#t (jfiber-error-set! fb c) (jfiber-status-set! fb 'error) jnil])
                  (let ([r (if (logbit? 1 (procedure-arity-mask f)) (f val) (f))])
                    (jfiber-status-set! fb 'dead)
                    r))])
      ((jfiber-caller fb) out)))
  (define $resume
    (case-lambda
      [(fb) ($resume fb jnil)]
      [(fb val)
       (unless (jfiber? fb) (jfail "resume: expected fiber, got ~a" ($describe fb)))
       (let ([st (jfiber-status fb)] [prev current-fiber])
         (unless (memq st '(new pending)) (jfail "cannot resume fiber with status :~a" st))
         (set! current-fiber fb)
         (let ([r (call/1cc
                    (lambda (ret)
                      (jfiber-caller-set! fb ret)
                      (jfiber-status-set! fb 'alive)
                      (if (eq? st 'new) (fiber-start fb val) ((jfiber-k fb) val))))])
           (set! current-fiber prev)
           (if (eq? (jfiber-status fb) 'error) (raise (jfiber-error fb)) r)))]))
  (define $yield
    (case-lambda
      [() ($yield jnil)]
      [(val)
       (let ([fb current-fiber])
         (unless fb (jfail "yield: not inside a fiber"))
         (call/1cc (lambda (k)
                     (jfiber-k-set! fb k)
                     (jfiber-status-set! fb 'pending)
                     ((jfiber-caller fb) val))))]))

  ;; ---- entry point ----------------------------------------------------------------
  (define (jmain thunk)
    (guard (c [#t (flush-output-port (current-output-port))
                  (let ([e (current-error-port)])
                    (display "error: " e)
                    (display (to-string (jerror-value c)) e)
                    (newline e))
                  (exit 1)])
      (thunk))
    (flush-output-port (current-output-port))))
