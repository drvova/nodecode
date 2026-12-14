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
;; Janet numbers are doubles. Exact integers stand in for them only within +/-2^53, where
;; doubles are exact; `jnorm` turns anything larger into a flonum so results agree with Janet.
;;
;; Every Janet-visible binding carries a `$` prefix so user names never collide with Chez.
;; The driver compiles this library at optimize-level 2 so its own checks stay on while
;; generated code runs at level 3; generated code only uses primitives it has guarded.
(library (janet runtime)
  (export
    jnil jtruthy jnorm jmain $kw jkw? jkw-name
    jarray? jarray-data jarray-count list->jarray jbuffer? string->jbuffer jbuffer->string
    jstruct? jtable? $slice-from $table/setproto $table/getproto $fiber/last-value $fiber/can-resume? $sort $sorted $tuple/brackets $pp
    $< $> $<= $>= $= $not= $/ $% $mod $+ $- $* $call $apply-ds jerror-raise jerror-value
    $make-struct $make-table $make-array $make-buffer $->list $each $eachk $eachp
    $print $prin $string $describe $length $get $in $put $array/push $array/pop $array/peek
    $array/concat $buffer/push-string $keys $values $pairs $map $filter $reduce $range $sum
    $inc $dec $not $nil? $number? $string? $keyword? $symbol? $array? $tuple? $table? $struct?
    $function? $fiber? $buffer? $even? $odd? $zero? $pos? $neg? $type $error $tuple $array
    $struct $table $identity $apply $max $min $string/join $string/format $printf $gensym
    $string/slice $string/find $string/find-all $string/has-prefix? $string/has-suffix?
    $string/split $string/replace $string/replace-all $string/ascii-upper $string/ascii-lower
    $string/trim $string/triml $string/trimr $string/repeat $string/reverse $string/bytes
    $string/from-bytes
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
           (let ([msg (condition-message c)] [irr (if (irritants-condition? c) (condition-irritants c) '())])
             (string-append
               (if (and (who-condition? c) (condition-who c)) (format "~a: " (condition-who c)) "")
               ;; Chez messages are format strings over their irritants; fall back if they are not.
               (guard (_ [#t (format "~a ~s" msg irr)]) (apply format msg irr))))]
          [else c]))
  (define (jfail fmt . args) (jerror-raise (apply format fmt args)))

  ;; ---- numbers --------------------------------------------------------------
  (define-syntax jnorm
    (syntax-rules ()
      [(_ e) (let ([r e])
               (if (and (fixnum? r) (fx<= -9007199254740992 r 9007199254740992)) r (norm-slow r)))]))
  (define (norm-slow r)
    (if (and (exact? r) (integer? r) (> (abs r) 9007199254740992)) (inexact r) r))
  (define (num-check who x) (unless (number? x) (jfail "~a: expected number, got ~a" who ($describe x))))
  (define (fold-num who op id)
    (case-lambda
      [() id]
      [(a) (num-check who a) (op id a)]
      [(a b) (num-check who a) (num-check who b) (op a b)]
      [(a . rest) (let loop ([acc a] [xs rest])
                    (if (null? xs) acc (begin (num-check who (car xs)) (loop (op acc (car xs)) (cdr xs)))))]))
  (define $+ (fold-num '+ (lambda (a b) (jnorm (+ a b))) 0))
  (define $* (fold-num '* (lambda (a b) (jnorm (* a b))) 1))
  (define $-
    (case-lambda [(a) (num-check '- a) (- a)]
                 [(a . rest) (apply (fold-num '- (lambda (a b) (jnorm (- a b))) 0) a rest)]))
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
  (define jstruct? struct?)
  (define jtable? table?)
  ;; Table prototypes live beside the tables, so tables stay plain Chez hashtables.
  (define protos (make-weak-eq-hashtable))
  (define ($table/setproto t p)
    (unless (table? t) (jfail "table/setproto: expected table"))
    (if (eq? p jnil) (hashtable-delete! protos t) (hashtable-set! protos t p))
    t)
  (define ($table/getproto t) (hashtable-ref protos t jnil))
  (define missing (list 'missing))
  (define (table-lookup t k dflt)
    (let loop ([t t])
      (let ([v (hashtable-ref t k missing)])
        (if (eq? v missing)
            (let ([p (hashtable-ref protos t #f)]) (if (and p (hashtable? p)) (loop p) dflt))
            v))))
  ;; Janet numbers are all doubles, so 1 and 1.0 must name the same key.
  (define (jkey k) (if (and (flonum? k) (flinteger? k) (< (abs k) 1e15)) (exact k) k))
  (define (new-table) (make-hashtable equal-hash equal?))
  ;; janet_table_put / janet_struct_put: nil and NaN keys are silently dropped.
  (define (ignored-key? k) (or (eq? k jnil) (and (flonum? k) (flnan? k))))
  (define (fill-table! h kvs)
    (let loop ([xs kvs])
      (cond [(null? xs) h]
            [(null? (cdr xs)) (jfail "odd number of arguments to struct/table")]
            [else (let ([v (cadr xs)])
                    (unless (or (eq? v jnil) (ignored-key? (car xs))) (hashtable-set! h (jkey (car xs)) v))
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
             [(hashtable? ds) (table-lookup ds (jkey k) dflt)]
             [(string? ds) (let ([b (string->utf8 ds)])
                             (if (index-ok? k (bytevector-length b)) (bytevector-u8-ref b k) dflt))]
             [(jbuffer? ds) (if (index-ok? k (jbuffer-len ds)) (bytevector-u8-ref (jbuffer-bytes ds) k) dflt)]
             [(list? ds) (if (and (fixnum? k) (fx>= k 0) (fx< k (length ds))) (list-ref ds k) dflt)]
             [(eq? ds jnil) dflt]
             ;; Like janet_get: any other type has no keys, so the lookup misses.
             [else dflt])]))
  (define $in $get)

  (define ($put ds k v)
    (cond [(jarray? ds)
           (unless (and (fixnum? k) (fx>= k 0)) (jfail "put: bad array index ~a" ($describe k)))
           (jarray-reserve! ds (fx+ k 1))
           (vector-set! (jarray-data ds) k v)
           (when (fx>= k (jarray-count ds)) (jarray-count-set! ds (fx+ k 1)))]
          [(table? ds) (cond [(ignored-key? k) (void)]
                             [(eq? v jnil) (hashtable-delete! ds (jkey k))]
                             [else (hashtable-set! ds (jkey k) v)])]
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
  (define ($slice-from ds i)
    (let ([l ($->list ds)]) (list->vector (if (> (length l) i) (list-tail l i) '()))))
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
  (define (sort-list xs less)
    (list-sort (if less (lambda (a b) (jtruthy (less a b))) (lambda (a b) (fx< (jcompare a b) 0))) xs))
  (define ($sorted ds . less) (list->jarray (sort-list ($->list ds) (and (pair? less) (car less)))))
  (define ($sort a . less)
    (unless (jarray? a) (jfail "sort: expected array, got ~a" ($describe a)))
    (let ([v (list->vector (sort-list ($->list a) (and (pair? less) (car less))))])
      (jarray-data-set! a v)
      (jarray-count-set! a (vector-length v))
      a))
  (define ($sum ds) (apply $+ ($->list ds)))
  ;; As Janet's do-extreme: no arguments gives nil.
  (define ($max . xs) (if (null? xs) jnil (fold-left (lambda (a b) (if (fx> (jcompare b a) 0) b a)) (car xs) (cdr xs))))
  (define ($min . xs) (if (null? xs) jnil (fold-left (lambda (a b) (if (fx< (jcompare b a) 0) b a)) (car xs) (cdr xs))))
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
  ;; Janet's pp.c: zero prints as 0, integral values within +/-2^53 as "%.0f", anything else
  ;; as C "%.15g" (15 significant digits, trailing zeros dropped, exponent of at least two digits).
  (define (num->string x)
    (cond [(and (exact? x) (integer? x)) (number->string x)]
          [(and (exact? x) (rational? x)) (num->string (inexact x))]
          [(not (flonum? x)) (number->string x)]
          [(flnan? x) "nan"]
          [(fl= x +inf.0) "inf"]
          [(fl= x -inf.0) "-inf"]
          [(fl= x 0.0) "0"]
          [(and (flinteger? x) (fl<= (flabs x) 9007199254740992.0)) (number->string (exact x))]
          [else (format-g15 x)]))
  (define (format-g15 x)
    (let* ([r (abs (exact x))]
           [e0 (let loop ([e (- (exact (floor (fl/ (fllog (flabs x)) (fllog 10.0)))) 1)])
                 (if (>= r (expt 10 (+ e 1))) (loop (+ e 1)) e))]
           ;; Round to 15 significant digits on the exact value, ties to even, as printf does.
           [m0 (round (/ r (expt 10 (- e0 14))))]
           [carry? (= m0 (expt 10 15))]
           [m (if carry? (/ m0 10) m0)]
           [e (if carry? (+ e0 1) e0)]
           [digits (number->string m)]
           [sign (if (fl< x 0.0) "-" "")])
      (define (strip s)
        (let loop ([i (string-length s)])
          (if (and (> i 1) (char=? (string-ref s (- i 1)) #\0)) (loop (- i 1)) (substring s 0 i))))
      (if (or (< e -4) (>= e 15))
          (let ([frac (strip (substring digits 1 15))])
            (string-append sign (substring digits 0 1)
                           (if (string=? frac "0") "" (string-append "." frac))
                           "e" (if (< e 0) "-" "+")
                           (let ([d (number->string (abs e))]) (if (< (string-length d) 2) (string-append "0" d) d))))
          (let* ([padded (if (< e 0) (string-append (make-string (- e) #\0) digits) digits)]
                 [point (if (< e 0) 1 (+ e 1))]
                 [int-part (substring padded 0 point)]
                 [frac (strip (substring padded point (string-length padded)))])
            (string-append sign int-part (if (member frac (quote ("" "0"))) "" (string-append "." frac)))))))
  ;; ---- Janet's three renderings (pp.c) ----------------------------------------
  ;; to-string (print, string): nil is empty, no sigils, reference types opaque.
  ;; describe (janet_description): like to-string, but nil, strings and keywords print as source.
  ;; pretty (%q/%p): describe, except arrays, tuples, structs and tables show their contents.

  ;; janet_escape_string_impl, over the UTF-8 bytes.
  (define (escape-bytes bv)
    (let ([out (open-output-string)])
      (write-char #\" out)
      (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv)))
        (let ([c (bytevector-u8-ref bv i)])
          (case c
            [(34) (display "\\\"" out)] [(10) (display "\\n" out)] [(13) (display "\\r" out)]
            [(0) (display "\\0" out)] [(12) (display "\\f" out)] [(11) (display "\\v" out)]
            [(7) (display "\\a" out)] [(8) (display "\\b" out)] [(27) (display "\\e" out)]
            [(92) (display "\\\\" out)] [(9) (display "\\t" out)]
            [else (if (or (fx< c 32) (fx> c 126))
                      (display (string-append "\\x" (string-upcase (number->string (fxsrl c 4) 16))
                                              (string-upcase (number->string (fxand c 15) 16)))
                               out)
                      (write-char (integer->char c) out))])))
      (write-char #\" out)
      (get-output-string out)))
  (define (jbuffer-bytes-copy b)
    (let ([out (make-bytevector (jbuffer-len b))]) (bytevector-copy! (jbuffer-bytes b) 0 out 0 (jbuffer-len b)) out))
  (define (ref-type-name x)
    (cond [(jarray? x) "array"] [(or (vector? x) (pair? x) (null? x)) "tuple"]
          [(table? x) "table"] [(hashtable? x) "struct"] [(jfiber? x) "fiber"]
          [(procedure? x) "function"] [else "abstract"]))
  (define (scalar-string x)
    (cond [(eq? x #t) "true"] [(eq? x #f) "false"]
          [(number? x) (num->string x)]
          [(string? x) x]
          [(jbuffer? x) (jbuffer->string x)]
          [(symbol? x) (symbol->string x)]
          [else #f]))
  (define ($describe x)
    (cond [(eq? x jnil) "nil"]
          [(string? x) (escape-bytes (string->utf8 x))]
          [(jbuffer? x) (string-append "@" (escape-bytes (jbuffer-bytes-copy x)))]
          [(jkw? x) (string-append ":" (jkw-name x))]
          [(scalar-string x) => (lambda (s) s)]
          [else (opaque-name (ref-type-name x) x)]))

  ;; janet_compare's total order: by type (JanetType enum order), then by value; reference
  ;; types by identity, for which the stand-in address serves.
  (define (type-rank x)
    (cond [(number? x) 0] [(eq? x jnil) 1] [(boolean? x) 2] [(jfiber? x) 3] [(string? x) 4]
          [(symbol? x) 5] [(jkw? x) 6] [(jarray? x) 7] [(or (vector? x) (pair? x) (null? x)) 8]
          [(table? x) 9] [(hashtable? x) 10] [(jbuffer? x) 11] [(procedure? x) 12] [else 14]))
  (define (key<? a b)
    (let ([ra (type-rank a)] [rb (type-rank b)])
      (cond [(not (fx= ra rb)) (fx< ra rb)]
            [(number? a) (< a b)]
            [(boolean? a) (and (not a) b)]
            [(string? a) (string<? a b)]
            [(symbol? a) (string<? (symbol->string a) (symbol->string b))]
            [(jkw? a) (string<? (jkw-name a) (jkw-name b))]
            [(eq? a jnil) #f]
            [else (string<? (opaque-name "" a) (opaque-name "" b))])))
  ;; ---- pretty printing: a port of pp.c janet_pretty_one ------------------------
  ;; Works on UTF-8 bytes like Janet. Every separator is first written as a newline plus
  ;; indentation; `backtrack!` then folds a just-closed collection back onto one line when it
  ;; fits in `width` columns. One-line mode writes spaces instead.
  (define array-limit 160)
  (define dict-limit 30)
  (define dict-keysort-limit 2000)
  (define (pretty x trunc? oneline? width depth)
    (let ([buf (make-bytevector 64)] [count 0] [align 0] [leaf-align 0] [depth depth]
          [seen (make-eq-hashtable)])
      (define (push-byte! b)
        (when (fx= count (bytevector-length buf))
          (let ([nb (make-bytevector (fx* 2 count))]) (bytevector-copy! buf 0 nb 0 count) (set! buf nb)))
        (bytevector-u8-set! buf count b)
        (set! count (fx+ count 1)))
      (define (push-string! str)
        (let ([bv (string->utf8 str)])
          (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv))) (push-byte! (bytevector-u8-ref bv i)))
          (bytevector-length bv)))
      (define (backtrack!)
        (when (and (not oneline?) (fx> count 0) (memv (bytevector-u8-ref buf (fx- count 1)) '(41 125 93)))
          (let loop ([offset (fx- count 1)] [columns width] [removed 0] [al 0])
            (let ([continue
                   (lambda (columns removed al)
                     (let ([columns (fx- columns 1)])
                       (and (fx> columns 0) (loop (fx- offset 1) columns removed al))))])
              (cond
                [(fx< offset 0) (collapse! 0 removed)]
                [(fx= (bytevector-u8-ref buf offset) 10)
                 (if (fx< al leaf-align)
                     (collapse! (fx+ offset 1) removed)
                     (continue (fx+ columns al) (fx+ removed al) 0))]
                [(fx= (bytevector-u8-ref buf offset) 32) (continue columns removed (fx+ al 1))]
                [else (continue columns removed 0)])))))
      ;; Rewrite buf[from..] with each newline and the indentation after it replaced by one space.
      (define (collapse! from removed)
        (let ([old-count count])
          (set! count (fx- count removed))
          (let loop ([i from] [offset from])
            (when (fx< i count)
              (if (fx= (bytevector-u8-ref buf offset) 10)
                  (begin (bytevector-u8-set! buf i 32)
                         (let skip ([o (fx+ offset 1)])
                           (if (and (fx< o old-count) (fx= (bytevector-u8-ref buf o) 32)) (skip (fx+ o 1))
                               (loop (fx+ i 1) o))))
                  (begin (bytevector-u8-set! buf i (bytevector-u8-ref buf offset))
                         (loop (fx+ i 1) (fx+ offset 1))))))))
      (define (newline-to! a)
        (if oneline?
            (push-byte! 32)
            (begin (backtrack!)
                   (push-byte! 10)
                   (set! align a) (set! leaf-align a)
                   (do ([i 0 (fx+ i 1)]) ((fx= i a)) (push-byte! 32)))))
      (define (items! xs a)
        (let loop ([xs xs] [first? #t])
          (unless (null? xs)
            (unless first? (newline-to! a))
            (if (eq? (car xs) 'ellipsis)
                (begin (push-string! "...") (set! align (fx+ align 3)))
                (one (car xs)))
            (loop (cdr xs) #f))))
      (define (one x)
        (cond
          [(and (not (or (eq? x jnil) (number? x) (symbol? x) (boolean? x))) (hashtable-ref seen x #f))
           => (lambda (id)
                (push-string! "<cycle ")
                (set! align (fx+ align 8 (push-string! (number->string id))))
                (push-byte! 62))]
          [else
           (let ([track? (not (or (eq? x jnil) (number? x) (symbol? x) (boolean? x)))])
             (when track? (hashtable-set! seen x (hashtable-size seen)))
             (cond
               [(or (jarray? x) (vector? x) (pair? x) (null? x))
                (let* ([xs ($->list x)] [n (length xs)]
                       [start (cond [(jarray? x) "@["] [(bracket-tuple? x) "["] [else "("])])
                  (push-string! start)
                  (set! align (fx+ align (string-length start)))
                  (let ([a align])
                    (set! leaf-align a)
                    (set! depth (fx- depth 1))
                    (if (fx= depth 0)
                        (begin (push-string! "...") (set! align (fx+ align 3)))
                        (items! (if (and trunc? (> n array-limit))
                                    (append (list-head xs 3) '(ellipsis) (list-tail xs (- n 3)))
                                    xs)
                                a))
                    (set! depth (fx+ depth 1)))
                  (push-byte! (if (string=? start "(") 41 93))
                  (set! align (fx+ align 1)))]
               [(hashtable? x)
                (when (table? x)
                  (set! align (fx+ align 1))
                  (push-byte! 64)
                  (let* ([p (hashtable-ref protos x #f)]
                         [name (and (hashtable? p) (hashtable-ref p ($kw "_name") #f))]
                         [name (cond [(string? name) name] [(jkw? name) (jkw-name name)]
                                     [(symbol? name) (symbol->string name)] [(jbuffer? name) (jbuffer->string name)]
                                     [else #f])])
                    (when name (set! align (fx+ align (push-string! name))))))
                (push-byte! 123)
                (set! align (fx+ align 1))
                (let ([a align] [ks (vector->list (hashtable-keys x))])
                  (set! leaf-align a)
                  (set! depth (fx- depth 1))
                  (if (fx= depth 0)
                      (begin (push-string! "...") (set! align (fx+ align 3)))
                      (let* ([ks (if (> (length ks) dict-keysort-limit) ks (list-sort key<? ks))]
                             [cut? (and trunc? (> (length ks) dict-limit))]
                             [ks (if cut? (list-head ks dict-limit) ks)])
                        (let loop ([ks ks] [first? #t])
                          (unless (null? ks)
                            (unless first? (newline-to! a))
                            (one (car ks))
                            (push-byte! 32)
                            (set! align (fx+ align 1))
                            (one (hashtable-ref x (car ks) jnil))
                            (loop (cdr ks) #f)))
                        (when cut?
                          (newline-to! a)
                          (push-string! "...")
                          (set! align (fx+ align 3)))))
                  (set! depth (fx+ depth 1)))
                (push-byte! 125)
                (set! align (fx+ align 1))]
               [else (set! align (fx+ align (push-string! ($describe x))))])
             (when track? (hashtable-delete! seen x)))]))
      (one x)
      (backtrack!)
      (let ([out (make-bytevector count)]) (bytevector-copy! buf 0 out 0 count) (utf8->string out))))
  ;; A tuple built by `[...]` at run time is an ordinary tuple, as in Janet; only a quoted or
  ;; `tuple/brackets` tuple keeps its brackets. Those are the immutable vectors.
  (define (bracket-tuple? x) (and (vector? x) (fx> (vector-length x) 0) (not (mutable-vector? x))))
  (define ($tuple/brackets . xs) (vector->immutable-vector (list->vector xs)))
  ;; boot.janet: (printf (dyn *pretty-format* "%q") x)
  (define ($pp x) (display (pretty x #t #t 80 1024)) (newline) jnil)
  (define (join-strs strs) (if (null? strs) "" (fold-left (lambda (a s) (string-append a " " s)) (car strs) (cdr strs))))
  ;; Janet's string/print conversion (pp.c janet_to_string_b): nil is empty, keywords and symbols
  ;; lose their sigil, and reference types print as `<type 0xADDRESS>`; only describe shows contents.
  (define (to-string x)
    (cond [(eq? x jnil) ""]
          [(jkw? x) (jkw-name x)]
          [else (or (scalar-string x) (opaque-name (ref-type-name x) x))]))
  ;; Addresses, as Janet prints them. Janet's objects never move, so an object prints the same
  ;; address for its whole life and no two live objects share one. Chez's collector moves
  ;; objects, so the address is taken from an identity cell bound to the object in a weak table.
  ;; Where the system offers immobile allocation (Chez 10: box-immobile), the cell is an
  ;; immobile box: a real heap address that never moves, is unique among live cells by
  ;; construction, and is reclaimed together with its object. Without it (Chez 9.5), the address
  ;; is the object's own at first print, probed forward past addresses still shown for live
  ;; objects. Neither path pins anything.
  (define shown-address (make-weak-eq-hashtable))
  (define make-anchor
    (and (top-level-bound? 'box-immobile) (top-level-value 'box-immobile)))
  (define address-owner (make-eqv-hashtable))   ; fallback: address -> weak pair holding its object
  (define owner-limit 1024)
  (define (prune-owners!)
    (let-values ([(ks vs) (hashtable-entries address-owner)])
      (vector-for-each (lambda (k w) (when (bwp-object? (car w)) (hashtable-delete! address-owner k))) ks vs))
    (set! owner-limit (max 1024 (* 2 (hashtable-size address-owner)))))
  (define (aligned-address o) (let ([raw (#%$object-address o 0)]) (- raw (logand raw 7))))
  (define (object-address x)
    (let ([v (hashtable-ref shown-address x #f)])
      (cond [(box? v) (aligned-address v)]
            [v v]
            [make-anchor (let ([b (make-anchor #f)]) (hashtable-set! shown-address x b) (aligned-address b))]
            [else
             (let loop ([a (aligned-address x)])
               (let ([w (hashtable-ref address-owner a #f)])
                 (if (and w (not (bwp-object? (car w))))
                     (loop (+ a 16))
                     (begin
                       (when (>= (hashtable-size address-owner) owner-limit) (prune-owners!))
                       (hashtable-set! address-owner a (weak-cons x '()))
                       (hashtable-set! shown-address x a)
                       a))))])))
  (define (opaque-name type x)
    (let ([hex (string-upcase (number->string (object-address x) 16))])
      (string-append "<" type " 0x"
                     (if (< (string-length hex) 12) (string-append (make-string (- 12 (string-length hex)) #\0) hex) hex)
                     ">")))
  (define ($string . xs) (apply string-append (map to-string xs)))
  (define ($prin . xs) (for-each (lambda (x) (display (to-string x))) xs) jnil)
  (define ($print . xs) (apply $prin xs) (newline) jnil)
  (define ($string/join parts . sep)
    (let ([sep (if (null? sep) "" (car sep))] [ps (map to-string ($->list parts))])
      (if (null? ps) "" (fold-left (lambda (a s) (string-append a sep s)) (car ps) (cdr ps)))))
;; ---- string/ (byte semantics, as in Janet: indices count UTF-8 bytes) ----------
  (define (bytes-of who x)
    (cond [(string? x) (string->utf8 x)]
          [(jbuffer? x) (let ([out (make-bytevector (jbuffer-len x))])
                          (bytevector-copy! (jbuffer-bytes x) 0 out 0 (jbuffer-len x)) out)]
          [(symbol? x) (string->utf8 (symbol->string x))]
          [(jkw? x) (string->utf8 (jkw-name x))]
          [else (jfail "~a: expected string, got ~a" who ($describe x))]))
  (define (bv-sub b from to)
    (let ([out (make-bytevector (fx- to from))]) (bytevector-copy! b from out 0 (fx- to from)) out))
  (define (bv-cat bs)
    (let* ([n (fold-left (lambda (a b) (fx+ a (bytevector-length b))) 0 bs)] [out (make-bytevector n)])
      (let loop ([bs bs] [i 0])
        (if (null? bs) out
            (begin (bytevector-copy! (car bs) 0 out i (bytevector-length (car bs)))
                   (loop (cdr bs) (fx+ i (bytevector-length (car bs)))))))))
  (define (bv->string b) (utf8->string b))
  ;; Janet's slice index rule: negative indices count from the end, -1 being the length.
  (define (slice-index who i n dflt)
    (cond [(eq? i jnil) dflt]
          [(not (fixnum? i)) (jfail "~a: expected integer index, got ~a" who ($describe i))]
          [(fx< i 0) (let ([j (fx+ n i 1)]) (if (fx< j 0) (jfail "~a: index ~a out of range" who i) j))]
          [(fx> i n) (jfail "~a: index ~a out of range" who i)]
          [else i]))
  (define ($string/slice s . opt)
    (let* ([b (bytes-of 'string/slice s)] [n (bytevector-length b)]
           [from (slice-index 'string/slice (if (pair? opt) (car opt) jnil) n 0)]
           [to (slice-index 'string/slice (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil) n n)])
      (bv->string (if (fx< to from) (make-bytevector 0) (bv-sub b from to)))))
  (define (bv-find pat b start)
    (let ([m (bytevector-length pat)] [n (bytevector-length b)])
      (let loop ([i start])
        (cond [(fx> (fx+ i m) n) #f]
              [(let cmp ([j 0]) (or (fx= j m) (and (fx= (bytevector-u8-ref pat j) (bytevector-u8-ref b (fx+ i j))) (cmp (fx+ j 1)))))
               i]
              [else (loop (fx+ i 1))]))))
  (define (nonempty-pattern who p)
    (let ([b (bytes-of who p)])
      (when (fx= (bytevector-length b) 0) (jfail "~a: expected non-empty pattern" who))
      b))
  (define ($string/find pat s . start)
    (let ([r (bv-find (nonempty-pattern 'string/find pat) (bytes-of 'string/find s)
                      (if (and (pair? start) (fixnum? (car start))) (car start) 0))])
      (or r jnil)))
  (define ($string/find-all pat s)
    (let ([p (nonempty-pattern 'string/find-all pat)] [b (bytes-of 'string/find-all s)])
      (let loop ([i 0] [acc '()])
        (let ([r (bv-find p b i)])
          (if r (loop (fx+ r 1) (cons r acc)) (list->jarray (reverse acc)))))))
  (define ($string/has-prefix? pfx s)
    (let ([p (bytes-of 'string/has-prefix? pfx)] [b (bytes-of 'string/has-prefix? s)])
      (and (fx<= (bytevector-length p) (bytevector-length b))
           (equal? p (bv-sub b 0 (bytevector-length p))))))
  (define ($string/has-suffix? sfx s)
    (let* ([p (bytes-of 'string/has-suffix? sfx)] [b (bytes-of 'string/has-suffix? s)]
           [n (bytevector-length b)] [m (bytevector-length p)])
      (and (fx<= m n) (equal? p (bv-sub b (fx- n m) n)))))
  ;; (string/split delim s &opt start limit): limit caps the number of pieces.
  (define ($string/split delim s . opt)
    (let* ([d (nonempty-pattern 'string/split delim)] [b (bytes-of 'string/split s)] [m (bytevector-length d)]
           [start (if (and (pair? opt) (fixnum? (car opt))) (car opt) 0)]
           [limit (if (and (pair? opt) (pair? (cdr opt)) (fixnum? (cadr opt))) (cadr opt) -1)])
      (let loop ([from start] [count 1] [acc '()])
        (let ([r (and (not (fx= count limit)) (bv-find d b from))])
          (if r
              (loop (fx+ r m) (fx+ count 1) (cons (bv->string (bv-sub b from r)) acc))
              (list->jarray (reverse (cons (bv->string (bv-sub b from (bytevector-length b))) acc))))))))
  (define (replace-bytes who pat sub s all?)
    (let* ([p (nonempty-pattern who pat)] [b (bytes-of who s)] [m (bytevector-length p)])
      (let loop ([from 0] [acc '()])
        (let ([r (bv-find p b from)])
          (if r
              (let ([sb (bytes-of who (if (procedure? sub) (sub pat) sub))])
                (if all?
                    (loop (fx+ r m) (cons* sb (bv-sub b from r) acc))
                    (bv->string (bv-cat (list (bv-sub b 0 r) sb (bv-sub b (fx+ r m) (bytevector-length b)))))))
              (bv->string (bv-cat (reverse (cons (bv-sub b from (bytevector-length b)) acc)))))))))
  (define ($string/replace pat sub s) (replace-bytes 'string/replace pat sub s #f))
  (define ($string/replace-all pat sub s) (replace-bytes 'string/replace-all pat sub s #t))
  (define (map-bytes who s f)
    (let* ([b (bytes-of who s)] [out (make-bytevector (bytevector-length b))])
      (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length b)) (bv->string out))
        (bytevector-u8-set! out i (f (bytevector-u8-ref b i))))))
  (define ($string/ascii-upper s) (map-bytes 'string/ascii-upper s (lambda (c) (if (and (fx>= c 97) (fx<= c 122)) (fx- c 32) c))))
  (define ($string/ascii-lower s) (map-bytes 'string/ascii-lower s (lambda (c) (if (and (fx>= c 65) (fx<= c 90)) (fx+ c 32) c))))
  ;; Default trim set as in Janet: space, \t, \r, \n, \0, \f, \v.
  (define (trim who s set left? right?)
    (let* ([b (bytes-of who s)] [n (bytevector-length b)]
           [cs (if (pair? set) (bytevector->u8-list (bytes-of who (car set))) '(32 9 13 10 0 12 11))]
           [in? (lambda (i) (memv (bytevector-u8-ref b i) cs))]
           [from (if left? (let loop ([i 0]) (if (and (fx< i n) (in? i)) (loop (fx+ i 1)) i)) 0)]
           [to (if right? (let loop ([i n]) (if (and (fx> i from) (in? (fx- i 1))) (loop (fx- i 1)) i)) n)])
      (bv->string (bv-sub b from to))))
  (define ($string/trim s . set) (trim 'string/trim s set #t #t))
  (define ($string/triml s . set) (trim 'string/triml s set #t #f))
  (define ($string/trimr s . set) (trim 'string/trimr s set #f #t))
  (define ($string/repeat s n)
    (unless (and (fixnum? n) (fx>= n 0)) (jfail "string/repeat: expected non-negative integer, got ~a" ($describe n)))
    (let ([b (bytes-of 'string/repeat s)]) (bv->string (bv-cat (make-list n b)))))
  (define ($string/reverse s)
    (bv->string (u8-list->bytevector (reverse (bytevector->u8-list (bytes-of 'string/reverse s))))))
  (define ($string/bytes s) (list->vector (bytevector->u8-list (bytes-of 'string/bytes s))))
  (define ($string/from-bytes . bs)
    (bv->string (u8-list->bytevector (map (lambda (x) (if (and (fixnum? x) (fx<= 0 x 255)) x (jfail "string/from-bytes: bad byte ~a" ($describe x)))) bs))))
  ;; Supports %s %d %v %q %p %m %n (and upper case) %f %.Nf %%.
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
                       [(#\v) (display ($describe (car args)) out) (loop (fx+ j 1) (cdr args))]
                       ;; Pretty forms, always on one line here; %m/%n lift the truncation limits.
                       ;; As pp.c: width = columns (default 80), precision = depth; q/n are one-line,
                       ;; m/n lift truncation. Upper case only adds colour in Janet, omitted here.
                       [(#\q #\Q #\p #\P #\m #\M #\n #\N)
                        (let* ([dot (let f ([k 0]) (cond [(fx= k (string-length spec)) #f]
                                                         [(char=? (string-ref spec k) #\.) k] [else (f (fx+ k 1))]))]
                               [w (string->number (substring spec 0 (or dot (string-length spec))))]
                               [d (and dot (string->number (substring spec (fx+ dot 1) (string-length spec))))]
                               [lc (char-downcase c)])
                          (display (pretty (car args) (memv lc '(#\q #\p)) (memv lc '(#\q #\n))
                                           (if (and w (fx> w 0)) w 80) (if (and d (fx> d 0)) d 1024))
                                   out))
                        (loop (fx+ j 1) (cdr args))]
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
    (fields fn catch-errors? (mutable k) (mutable caller) (mutable status) (mutable error) (mutable last))
    (nongenerative janet-fiber))
  (define current-fiber #f)
  ;; Signal mask: :e (or :a) makes `resume` return an error instead of re-raising it.
  ;; Yields are always caught by the resumer, which is Janet's default mask (:y).
  (define $fiber/new
    (case-lambda
      [(f) ($fiber/new f ($kw "y"))]
      [(f flags)
       (unless (procedure? f) (jfail "fiber/new: expected function"))
       (let ([fl (if (jkw? flags) (jkw-name flags) (if (string? flags) flags ""))])
         (make-jfiber f (exists (lambda (c) (memv c '(#\e #\a))) (string->list fl)) #f #f 'new #f jnil))]))
  (define ($fiber/last-value f) (jfiber-last f))
  (define ($fiber/can-resume? f) (and (memq (jfiber-status f) '(new pending)) #t))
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
           (cond [(not (eq? (jfiber-status fb) 'error)) (jfiber-last-set! fb r) r]
                 [(jfiber-catch-errors? fb) (let ([v (jerror-value (jfiber-error fb))]) (jfiber-last-set! fb v) v)]
                 [else (raise (jfiber-error fb))])))]))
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
