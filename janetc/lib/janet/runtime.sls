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
    jnil jtruthy jnorm jmain jnative from-native s->bv bv->s $kw jkw? jkw-name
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
    $fiber/new $fiber/status $resume $yield $first $last $empty?
    $signal $cancel $fiber/current $fiber/root $dyn $setdyn $fiber/getenv $fiber/setenv
    $ev/go $ev/call $ev/sleep $ev/chan $ev/give $ev/take $ev/chan-close $ev/count $ev/capacity $ev/full
    $ev/cancel $ev/go-gather $ev/select
    $slurp $spit $file/open $file/read $file/write $file/flush $file/close
    $eprint $eprin $eprintf $os/getenv $os/setenv $os/time $os/clock $os/exit $os/cwd $os/mkdir
    $os/rm $os/rename $os/dir $os/which $os/shell $os/execute $os/environ $flush $eflush
    $scan-number $keyword $symbol
    $peg/compile $peg/match $peg/find $peg/find-all $peg/replace $peg/replace-all)
  (import (chezscheme))

  (define jnil (void))
  ;; Janet strings are byte strings. Here each byte is one Chez character (U+0000-U+00FF), and
  ;; the program's ports use Latin-1, which maps those characters to bytes one to one; UTF-8
  ;; text therefore passes through byte for byte. Text crossing into the OS (paths, the
  ;; environment, commands) is converted to and from the native UTF-8 strings Chez expects.
  (define latin1 (make-transcoder (latin-1-codec) (eol-style none) (error-handling-mode raise)))
  ;; Direct copies: far cheaper per call than going through the transcoder. A character
  ;; above U+00FF (never produced for Janet data) fails bytevector-u8-set!.
  (define (s->bv s)
    (let* ([n (string-length s)] [b (make-bytevector n)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) b) (bytevector-u8-set! b i (char->integer (string-ref s i))))))
  (define (bv->s b)
    (let* ([n (bytevector-length b)] [s (make-string n)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) s) (string-set! s i (integer->char (bytevector-u8-ref b i))))))
  (define (jnative s) (utf8->string (s->bv s)))
  (define (from-native s) (bv->s (string->utf8 s)))
  (define (native-getenv name) (let ([v (getenv (jnative name))]) (and v (from-native v))))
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
    (let ([b (s->bv s)]) (make-jbuffer b (bytevector-length b))))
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
      (bv->s out)))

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
             [(string? ds) (if (index-ok? k (string-length ds)) (char->integer (string-ref ds k)) dflt)]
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
          [(string? ds) (string-length ds)]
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
          [(string? ds) (bytevector->u8-list (s->bv ds))]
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
               (when (eq? (jfiber-status ds) 'pending) (f v) (loop))))]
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
    (for-each (lambda (s) (jbuffer-append! b (s->bv (if (jbuffer? s) (jbuffer->string s) s)))) ss)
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
               [(procedure? x) "function"] [(jfile? x) "core/file"] [(jpeg? x) "core/peg"] [(jchan? x) "core/channel"] [else "abstract"])))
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
          [(procedure? x) "function"] [(jfile? x) "core/file"] [(jpeg? x) "core/peg"] [(jchan? x) "core/channel"] [else "abstract"]))
  (define (scalar-string x)
    (cond [(eq? x #t) "true"] [(eq? x #f) "false"]
          [(number? x) (num->string x)]
          [(string? x) x]
          [(jbuffer? x) (jbuffer->string x)]
          [(symbol? x) (symbol->string x)]
          [else #f]))
  (define ($describe x)
    (cond [(eq? x jnil) "nil"]
          [(string? x) (escape-bytes (s->bv x))]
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
        (let ([bv (s->bv str)])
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
      (let ([out (make-bytevector count)]) (bytevector-copy! buf 0 out 0 count) (bv->s out))))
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
    (cond [(string? x) (s->bv x)]
          [(jbuffer? x) (let ([out (make-bytevector (jbuffer-len x))])
                          (bytevector-copy! (jbuffer-bytes x) 0 out 0 (jbuffer-len x)) out)]
          [(symbol? x) (s->bv (symbol->string x))]
          [(jkw? x) (s->bv (jkw-name x))]
          [else (jfail "~a: expected string, got ~a" who ($describe x))]))
  (define (bv-sub b from to)
    (let ([out (make-bytevector (fx- to from))]) (bytevector-copy! b from out 0 (fx- to from)) out))
  (define (bv-cat bs)
    (let* ([n (fold-left (lambda (a b) (fx+ a (bytevector-length b))) 0 bs)] [out (make-bytevector n)])
      (let loop ([bs bs] [i 0])
        (if (null? bs) out
            (begin (bytevector-copy! (car bs) 0 out i (bytevector-length (car bs)))
                   (loop (cdr bs) (fx+ i (bytevector-length (car bs)))))))))
  (define (bv->string b) (bv->s b))
  ;; Janet's slice index rule: negative indices count from the end, -1 being the length.
  (define (slice-index who i n dflt)
    (cond [(eq? i jnil) dflt]
          [(not (fixnum? i)) (jfail "~a: expected integer index, got ~a" who ($describe i))]
          [(fx< i 0) (let ([j (fx+ n i 1)]) (if (fx< j 0) (jfail "~a: index ~a out of range" who i) j))]
          [(fx> i n) (jfail "~a: index ~a out of range" who i)]
          [else i]))
  (define ($string/slice s . opt)
    ;; One character per byte, so a string slices directly; buffers and others go via bytes.
    (let* ([str (if (string? s) s (bv->s (bytes-of 'string/slice s)))] [n (string-length str)]
           [from (slice-index 'string/slice (if (pair? opt) (car opt) jnil) n 0)]
           [to (slice-index 'string/slice (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) jnil) n n)])
      (if (fx< to from) "" (substring str from to))))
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
  ;; (caller) and jumps in; a signal records where to continue (k) and jumps back to the caller.
  ;; Each continuation is entered at most once, so one-shot call/1cc suffices.
  ;; Signals follow Janet: 0 ok, 1 error, 2 debug, 3 yield, 4..13 user0..user9. A signal the
  ;; fiber's mask blocks stops at its resumer; any other is re-raised by the resumer's own
  ;; fiber, and resuming that fiber later resumes the child that signalled.
  (define-record-type jfiber
    (fields fn mask (mutable k) (mutable caller) (mutable status) (mutable error) (mutable last) (mutable sig) (mutable env))
    (nongenerative janet-fiber))
  (define current-fiber #f)
  (define root-fiber #f)
  (define sig-error 1) (define sig-debug 2) (define sig-yield 3)
  (define (sig-user n) (fx+ 4 n))
  (define (sig-status sig)
    (case sig [(1) 'error] [(2) 'debug] [(3) 'pending] [else (string->symbol (format "user~a" (fx- sig 4)))]))
  (define (bits . sigs) (fold-left (lambda (m s) (logor m (ash 1 s))) 0 sigs))
  (define (mask-of flags)
    (fold-left
      (lambda (m c)
        (logor m
          (case c
            [(#\a) (- (ash 1 14) 1)]
            [(#\d) (bits sig-debug)]
            [(#\e) (bits sig-error)]
            [(#\t) (apply bits sig-error (map sig-user '(0 1 2 3 4)))]
            [(#\u) (apply bits sig-error (map sig-user '(0 1 2 3 4 5 6 7 8 9)))]
            [(#\y) (bits sig-yield)]
            [(#\w) (bits (sig-user 9))]
            [(#\r) (bits (sig-user 8))]
            [(#\i #\p) 0]   ; environment flags, handled by fiber/new
            [else (if (char-numeric? c) (bits (sig-user (fx- (char->integer c) 48)))
                      (jfail "fiber/new: invalid flag ~a" c))])))
      0 (string->list flags)))
  (define $fiber/new
    (case-lambda
      [(f) ($fiber/new f ($kw "y"))]
      [(f flags)
       (unless (procedure? f) (jfail "fiber/new: expected function"))
       (let ([fl (cond [(jkw? flags) (jkw-name flags)] [(string? flags) flags] [else ""])])
         ;; :i shares the creator's environment table, :p gets a new one whose prototype is the
         ;; creator's; otherwise the fiber has none and dyn sees nothing (fiber.c).
         (make-jfiber f (mask-of fl) #f #f 'new #f jnil #f
                      (cond [(memv #\i (string->list fl)) (ensure-env!)]
                            [(memv #\p (string->list fl)) (let ([t (new-table)]) ($table/setproto t (ensure-env!)) t)]
                            [else #f])))]))
  ;; The program's own environment plays the part of the root fiber's.
  (define top-env (new-table))
  (define (current-env) (if current-fiber (jfiber-env current-fiber) top-env))
  (define (ensure-env!)
    (or (current-env) (let ([t (new-table)]) (jfiber-env-set! current-fiber t) t)))
  (define $dyn
    (case-lambda
      [(k) ($dyn k jnil)]
      [(k dflt) (let* ([e (current-env)] [v (if e (table-lookup e (jkey k) jnil) jnil)])
                  (if (eq? v jnil) dflt v))]))
  (define ($setdyn k v) (hashtable-set! (ensure-env!) (jkey k) v) v)
  (define ($fiber/getenv f) (or (jfiber-env f) jnil))
  (define ($fiber/setenv f t)
    (jfiber-env-set! f (if (eq? t jnil) #f (begin (unless (table? t) (jfail "fiber/setenv: expected table")) t)))
    f)
  (define ($fiber/last-value f) (jfiber-last f))
  ;; dead, error and user0-user4 are terminal (Janet's "termination" signals); a fiber stopped
  ;; by debug, yield or user5-user9 may be resumed.
  (define terminal-statuses '(dead error alive user0 user1 user2 user3 user4))
  (define ($fiber/can-resume? f) (not (memq (jfiber-status f) terminal-statuses)))
  (define ($fiber/status f) ($kw (symbol->string (jfiber-status f))))
  (define ($fiber/current) (or current-fiber jnil))
  (define ($fiber/root) (or root-fiber jnil))
  ;; `cancel` resumes a fiber with this token; the fiber raises the error where it is suspended.
  (define-record-type cancel-token (fields error) (sealed #t))
  (define (fiber-start fb val)
    (let* ([f (jfiber-fn fb)]
           [out (guard (c [#t (jfiber-error-set! fb c) (jfiber-sig-set! fb sig-error) (jfiber-status-set! fb 'error)
                              (jerror-value c)])
                  (when (cancel-token? val) ($error (cancel-token-error val)))
                  (let ([r (if (logbit? 1 (procedure-arity-mask f)) (f val) (f))])
                    (jfiber-sig-set! fb 0)
                    (jfiber-status-set! fb 'dead)
                    r))])
      ((jfiber-caller fb) out)))
  ;; Suspends the current fiber with a signal; returns the value it is resumed with.
  (define (emit sig val)
    (let ([fb current-fiber])
      (unless fb
        (jfail "~a: not inside a fiber" (if (fx= sig sig-yield) "yield" "signal")))
      (call/1cc (lambda (k)
                  (jfiber-k-set! fb k)
                  (jfiber-sig-set! fb sig)
                  (jfiber-status-set! fb (sig-status sig))
                  ((jfiber-caller fb) val)))))
  (define (emit-checked sig val)
    (let ([v (emit sig val)])
      (if (cancel-token? v) ($error (cancel-token-error v)) v)))
  (define (resume-raw fb val)
    (let ([st (jfiber-status fb)] [prev current-fiber])
      (when (memq st terminal-statuses) (jfail "cannot resume fiber with status :~a" st))
      (set! current-fiber fb)
      (unless root-fiber (set! root-fiber fb))
      (let ([r (call/1cc
                 (lambda (ret)
                   (jfiber-caller-set! fb ret)
                   (jfiber-status-set! fb 'alive)
                   (if (eq? st 'new) (fiber-start fb val) ((jfiber-k fb) val))))])
        (set! current-fiber prev)
        (when (eq? root-fiber fb) (unless prev (set! root-fiber #f)))
        r)))
  (define (resume-with fb val)
    (unless (jfiber? fb) (jfail "resume: expected fiber, got ~a" ($describe fb)))
    (let loop ([val val])
      (let* ([r (resume-raw fb val)] [sig (jfiber-sig fb)])
        (cond [(or (fx= sig 0) (logbit? sig (jfiber-mask fb))) (jfiber-last-set! fb r) r]
              [(fx= sig sig-error) (raise (jfiber-error fb))]
              ;; Not ours to catch: the resumer's fiber signals in turn, and the value it is
              ;; resumed with goes on to the child.
              [current-fiber (loop (emit sig r))]
              [else (jfiber-last-set! fb r) r]))))
  (define $resume
    (case-lambda [(fb) (resume-with fb jnil)] [(fb val) (resume-with fb val)]))
  (define (cancel fb err)
    (unless (jfiber? fb) (jfail "cancel: expected fiber, got ~a" ($describe fb)))
    (resume-with fb (make-cancel-token err)))
  (define ($cancel fb err) (cancel fb err))
  (define $yield
    (case-lambda [() (emit-checked sig-yield jnil)] [(val) (emit-checked sig-yield val)]))
  (define (signal-code what)
    (cond [(and (fixnum? what) (fx<= 0 what 13)) what]
          [(jkw? what)
           (let ([n (jkw-name what)])
             (cond [(string=? n "ok") 0] [(string=? n "error") 1] [(string=? n "debug") 2] [(string=? n "yield") 3]
                   [(and (= (string-length n) 5) (string=? (substring n 0 4) "user") (char-numeric? (string-ref n 4)))
                    (sig-user (fx- (char->integer (string-ref n 4)) 48))]
                   [else (jfail "signal: unknown signal ~a" ($describe what))]))]
          [else (jfail "signal: unknown signal ~a" ($describe what))]))
  (define $signal
    (case-lambda
      [(what) ($signal what jnil)]
      [(what x) (let ([sig (signal-code what)])
                  (cond [(fx= sig sig-error) ($error x)]
                        [(fx= sig 0) x]
                        [else (emit-checked sig x)]))]))

  ;; ---- files and the OS -----------------------------------------------------------
  ;; A core/file wraps binary Chez ports. Contents travel as bytes, so buffers round-trip.
  (define-record-type jfile (fields (mutable in) (mutable out)) (nongenerative janet-file))
  ;; file/write takes bytes-like values only (io.c): string, symbol, keyword or buffer.
  (define (bytes-out x)
    (if (or (string? x) (jbuffer? x) (symbol? x) (jkw? x))
        (bytes-of 'file/write x)
        (jfail "bad slot, expected string, symbol, keyword or buffer, got ~a" ($describe x))))
  (define (bv->jbuffer b) (make-jbuffer b (bytevector-length b)))
  (define (mode-string who m)
    (cond [(eq? m jnil) "r"] [(jkw? m) (jkw-name m)] [(string? m) m]
          [else (jfail "~a: bad mode ~a" who ($describe m))]))
  (define (open-jfile path mode)
    (let* ([chars (string->list mode)] [plus? (memv #\+ chars)]
           [m (if (pair? chars) (car chars) #\r)] [p (jnative (to-string path))] [bt (buffer-mode block)])
      (case m
        [(#\r) (if plus?
                   (let ([io (open-file-input/output-port p (file-options no-create no-truncate) bt)]) (make-jfile io io))
                   (make-jfile (open-file-input-port p (file-options) bt) #f))]
        [(#\w) (if plus?
                   (let ([io (open-file-input/output-port p (file-options no-fail) bt)]) (make-jfile io io))
                   (make-jfile #f (open-file-output-port p (file-options no-fail) bt)))]
        [(#\a) (let ([o (open-file-output-port p (file-options no-fail no-truncate append) bt)])
                 (make-jfile (and plus? (open-file-input-port p (file-options) bt)) o))]
        [else (jfail "file/open: bad mode ~a" mode)])))
  (define $file/open
    (case-lambda
      [(path) ($file/open path jnil)]
      [(path mode) (guard (c [(i/o-error? c) jnil]) (open-jfile path (mode-string 'file/open mode)))]))
  (define (file-in who f)
    (unless (jfile? f) (jfail "~a: expected core/file, got ~a" who ($describe f)))
    (or (jfile-in f) (jfail "~a: file not open for reading" who)))
  (define (file-out who f)
    (unless (jfile? f) (jfail "~a: expected core/file, got ~a" who ($describe f)))
    (or (jfile-out f) (jfail "~a: file not open for writing" who)))
  (define (read-line-bytes in)
    (let-values ([(out extract) (open-bytevector-output-port)])
      (let loop ([any? #f])
        (let ([b (get-u8 in)])
          (cond [(eof-object? b) (and any? (extract))]
                [else (put-u8 out b) (if (fx= b 10) (extract) (loop #t))])))))
  ;; (file/read f what &opt buf): what is :all, :line or a byte count. :line and a count give
  ;; nil at end of file; :all gives an empty buffer.
  (define $file/read
    (case-lambda
      [(f what) ($file/read f what jnil)]
      [(f what buf)
       (let* ([in (file-in 'file/read f)]
              [got (cond [(and (jkw? what) (string=? (jkw-name what) "all"))
                          (let ([b (get-bytevector-all in)]) (if (eof-object? b) (make-bytevector 0) b))]
                         [(and (jkw? what) (string=? (jkw-name what) "line")) (read-line-bytes in)]
                         [(and (fixnum? what) (fx>= what 0))
                          (let ([b (get-bytevector-n in what)]) (if (eof-object? b) #f b))]
                         [else (jfail "file/read: expected :all, :line or integer, got ~a" ($describe what))])])
         (cond [(not got) jnil]
               [(jbuffer? buf) (jbuffer-append! buf got) buf]
               [else (bv->jbuffer got)]))]))
  (define ($file/write f . xs)
    (let ([out (file-out 'file/write f)]) (for-each (lambda (x) (put-bytevector out (bytes-out x))) xs) f))
  (define ($file/flush f) (flush-output-port (file-out 'file/flush f)) f)
  (define ($file/close f)
    (unless (jfile? f) (jfail "file/close: expected core/file, got ~a" ($describe f)))
    (let ([i (jfile-in f)] [o (jfile-out f)])
      (when o (close-port o))
      (when (and i (not (eq? i o))) (close-port i))
      (jfile-in-set! f #f) (jfile-out-set! f #f))
    jnil)
  (define ($slurp path)
    (let ([f (guard (c [(i/o-error? c) (jfail "could not open file ~a" (to-string path))]) (open-jfile path "r"))])
      (let ([b ($file/read f ($kw "all"))]) ($file/close f) b)))
  (define $spit
    (case-lambda
      [(path contents) ($spit path contents ($kw "w"))]
      [(path contents mode)
       (let ([f (guard (c [(i/o-error? c) (jfail "could not open file ~a" (to-string path))])
                  (open-jfile path (mode-string 'spit mode)))])
         ($file/write f contents) ($file/close f) jnil)]))
  (define (to-stderr . xs)
    (flush-output-port (current-output-port))
    (for-each (lambda (x) (display (to-string x) (current-error-port))) xs)
    (flush-output-port (current-error-port)))
  (define ($flush) (flush-output-port (current-output-port)) jnil)
  (define ($eflush) (flush-output-port (current-error-port)) jnil)
  (define ($eprin . xs) (apply to-stderr xs) jnil)
  (define ($eprint . xs) (apply to-stderr xs) (to-stderr "\n") jnil)
  (define ($eprintf fmt . args) (to-stderr (apply $string/format fmt args) "\n") jnil)
  (define ($os/getenv name . dflt)
    (or (native-getenv (to-string name)) (if (pair? dflt) (car dflt) jnil)))
  (define ($os/setenv name val) (putenv (jnative (to-string name)) (jnative (if (eq? val jnil) "" (to-string val)))) jnil)
  (define ($os/time) (time-second (current-time 'time-utc)))
  (define ($os/clock)
    (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))
  (define $os/exit
    (case-lambda
      [() ($os/exit 0)]
      [(code) (flush-output-port (current-output-port)) (flush-output-port (current-error-port))
              (exit (cond [(fixnum? code) code] [(eq? code #f) 1] [else 0]))]))
  (define ($os/cwd) (from-native (current-directory)))
  (define ($os/mkdir p)
    (let ([p (jnative (to-string p))]) (if (file-exists? p) #f (begin (mkdir p) #t))))
  (define ($os/rm p)
    (let ([p (jnative (to-string p))])
      (if (file-directory? p) (delete-directory p #t) (delete-file p #t)) jnil))
  (define ($os/rename a b) (rename-file (jnative (to-string a)) (jnative (to-string b))) jnil)
  (define ($os/dir p) (list->jarray (map from-native (directory-list (jnative (to-string p))))))
  (define ($os/which)
    (let ([mt (symbol->string (machine-type))])
      ($kw (cond [(string-search mt "osx") "macos"] [(string-search mt "nt") "windows"]
                 [(string-search mt "fb") "freebsd"] [(string-search mt "ob") "openbsd"]
                 [(string-search mt "nb") "netbsd"] [else "linux"]))))
  (define windows? (let* ([mt (symbol->string (machine-type))] [n (string-length mt)])
                     (and (>= n 2) (string=? (substring mt (- n 2) n) "nt"))))
  ;; (os/shell str): the raw status of C's system(), as Janet returns it; on POSIX a normal
  ;; exit code n reads as n*256 and death by signal s as s. Chez's system decodes both.
  (define $os/shell
    (case-lambda
      [() #t]   ; system(NULL): a command processor is available
      [(cmd) (flush-output-port (current-output-port))
             (let ([c (system (jnative (to-string cmd)))])
               (cond [windows? c] [(< c 0) (- c)] [else (* c 256)]))]))
  (define (posix-quote a)
    (string-append "'" (apply string-append (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list a))) "'"))
  ;; CommandLineToArgvW rules: backslashes double only before a quote.
  (define (windows-quote a)
    (if (and (> (string-length a) 0) (not (exists (lambda (c) (memv c '(#\space #\tab #\"))) (string->list a))))
        a
        (let loop ([cs (string->list a)] [bs 0] [acc '()])
          (cond [(null? cs) (list->string (reverse (cons #\" (append (make-list bs #\\) acc '()) )) )]
                [(char=? (car cs) #\\) (loop (cdr cs) (+ bs 1) (cons #\\ acc))]
                [(char=? (car cs) #\") (loop (cdr cs) 0 (append (list #\" #\\) (make-list bs #\\) acc))]
                [else (loop (cdr cs) 0 (cons (car cs) acc))]))))
  (define (quote-arg a) (if windows? (windows-quote a) (posix-quote a)))
  (define (temp-path tag)
    (let ([dir (or (getenv "TMPDIR") (getenv "TEMP") (if windows? "." "/tmp"))])
      (format "~a/janetc-~a-~a-~a" dir tag (time-second (current-time)) (random 1000000000))))
  ;; (os/execute args &opt flags env). Runs through the system shell with every argument quoted.
  ;; :in, :out and :err in env may be core/file values; their data goes through temporary files.
  (define $os/execute
    (case-lambda
      [(args) ($os/execute args jnil jnil)]
      [(args flags) ($os/execute args flags jnil)]
      [(args flags env)
       (let* ([argv (map (lambda (a) (jnative (to-string a))) ($->list args))]
              [fl (cond [(jkw? flags) (jkw-name flags)] [(string? flags) flags] [else ""])]
              [has (lambda (c) (memv c (string->list fl)))]
              [envget (lambda (k) (if (hashtable? env) ($get env ($kw k)) jnil))])
         (when (null? argv) (jfail "os/execute: expected at least one argument"))
         ;; Without :p Janet calls execve, which takes the name as a path (relative to the current
         ;; directory) and does not search PATH; a missing program fails as below (os.c).
         (unless (or (has #\p) (file-exists? (car argv)))
           (jfail "~a: No such file or directory" ($string/format "%p" (list->vector (map from-native argv)))))
         (let* ([in-f (envget "in")] [out-f (envget "out")] [err-f (envget "err")]
                [in-t (and (jfile? in-f) (temp-path "in"))]
                [out-t (and (jfile? out-f) (temp-path "out"))]
                [err-t (and (jfile? err-f) (temp-path "err"))]
                [env-prefix
                 (if (and (has #\e) (hashtable? env))
                     (begin
                       (when windows? (jfail "os/execute: :e is not supported on Windows"))
                       (apply string-append "env -i "
                              (map (lambda (k) (if (or (jkw? k) (eq? k jnil)) ""
                                                   (string-append (posix-quote (jnative (string-append (to-string k) "=" (to-string ($get env k))))) " ")))
                                   ($->list ($keys env)))))
                     "")]
                [prog (if (or (has #\p) (exists (lambda (c) (memv c '(#\/ #\\))) (string->list (car argv))))
                          (car argv)
                          (string-append "./" (car argv)))]
                [cmd (string-append env-prefix
                                    (apply string-append (map (lambda (a) (string-append (quote-arg a) " ")) (cons prog (cdr argv))))
                                    (if in-t (string-append "< " (quote-arg in-t) " ") "")
                                    (if out-t (string-append "> " (quote-arg out-t) " ") "")
                                    (if err-t (string-append "2> " (quote-arg err-t)) ""))])
           (when in-t
             (let ([data (get-bytevector-all (file-in 'os/execute in-f))])
               (let ([p (open-file-output-port in-t (file-options no-fail))])
                 (unless (eof-object? data) (put-bytevector p data)) (close-port p))))
           (flush-output-port (current-output-port))
           (let ([code (system cmd)])
             (define (drain t f)
               (when t
                 (let ([p (open-file-input-port t)])
                   (let ([b (get-bytevector-all p)]) (close-port p)
                     (unless (eof-object? b) (put-bytevector (file-out 'os/execute f) b))))
                 (delete-file t)))
             (drain out-t out-f) (drain err-t err-f)
             (when in-t (delete-file in-t))
             (when (and (has #\x) (not (eqv? code 0)))
               (jfail "command failed with non-zero exit code ~a" code))
             code)))]))
  (define ($os/environ)
    (let ([t (new-table)])
      (for-each (lambda (line)
                  (let ([i (let loop ([i 0]) (cond [(= i (string-length line)) #f] [(char=? (string-ref line i) #\=) i] [else (loop (+ i 1))]))])
                    (when (and i (> i 0)) (hashtable-set! t (from-native (substring line 0 i)) (from-native (substring line (+ i 1) (string-length line)))))))
                (environ-lines))
      t))
  (define (environ-lines)
    (let-values ([(to-stdin from-stdout from-stderr pid)
                  (open-process-ports (if windows? "set" "env") (buffer-mode block) (native-transcoder))])
      (close-port to-stdin)
      (let loop ([acc '()])
        (let ([l (get-line from-stdout)])
          (if (eof-object? l) (begin (close-port from-stdout) (close-port from-stderr) (reverse acc))
              (loop (cons (let ([n (string-length l)]) (if (and (> n 0) (char=? (string-ref l (- n 1)) #\return)) (substring l 0 (- n 1)) l)) acc)))))))
  (define (string-search s sub)
    (let ([n (string-length s)] [m (string-length sub)])
      (let loop ([i 0]) (cond [(> (+ i m) n) #f] [(string=? (substring s i (+ i m)) sub) #t] [else (loop (+ i 1))]))))

  ;; Janet number syntax: decimal, 0x hex, 16rFF radix, underscores; nil when not a number.
  (define ($scan-number x)
    (let* ([s (list->string (remv #\_ (string->list (to-string x))))]
           [neg? (and (> (string-length s) 0) (char=? (string-ref s 0) #\-))]
           [body (if (or neg? (and (> (string-length s) 0) (char=? (string-ref s 0) #\+))) (substring s 1 (string-length s)) s)]
           [v (cond [(and (> (string-length body) 2) (string-ci=? (substring body 0 2) "0x"))
                     (string->number (substring body 2 (string-length body)) 16)]
                    [(let loop ([i 0]) (and (< i (string-length body)) (if (memv (string-ref body i) '(#\r #\R)) i (loop (+ i 1)))))
                     => (lambda (i) (let ([radix (string->number (substring body 0 i))])
                                      (and radix (<= 2 radix 36) (string->number (substring body (+ i 1) (string-length body)) radix))))]
                    [(and (> (string-length body) 0) (or (char-numeric? (string-ref body 0)) (char=? (string-ref body 0) #\.)))
                     (string->number body)]
                    [else #f])])
      (if (and v (real? v)) (jnorm (if neg? (- v) v)) jnil)))
  (define ($keyword . xs) ($kw (apply string-append (map to-string xs))))
  (define ($symbol . xs) (string->symbol (apply string-append (map to-string xs))))

  ;; ---- PEG ------------------------------------------------------------------------
  ;; An interpreter over Janet's PEG grammar, matching UTF-8 bytes. A pattern is a string,
  ;; an integer, a keyword (a rule of the enclosing grammar or a built-in class), true/false,
  ;; a struct (a grammar whose :main is the entry), a bracket tuple (a sequence) or an
  ;; operator form. Captures go on a stack that is cut back whenever a branch fails, and
  ;; tagged captures are remembered for backref and backmatch.
  (define-record-type jpeg (fields pattern) (sealed #t) (nongenerative janet-peg))
  (define peg-builtins
    (let* ([g (make-hashtable equal-hash equal?)]
          [r (lambda (k v) (hashtable-set! g ($kw k) v))])
      (for-each (lambda (e) (r (car e) (cadr e)))
        '(("d" (range "09")) ("a" (range "az" "AZ")) ("w" (range "az" "AZ" "09"))
          ("s" (set " \t\r\n\x0;\f\v")) ("h" (range "09" "af" "AF"))))
      (for-each (lambda (c)
                  (let ([base (hashtable-ref g ($kw c) #f)])
                    (r (string-upcase c) `(if-not ,base 1))
                    (r (string-append c "+") `(some ,base))
                    (r (string-append c "*") `(any ,base))))
                '("d" "a" "w" "s" "h"))
      g))
  (define (peg-pattern x) (if (jpeg? x) (jpeg-pattern x) x))
  (define ($peg/compile p) (if (jpeg? p) p (make-jpeg p)))
  (define (peg-head x)
    (and (pair? x) (or (and (symbol? (car x)) (car x)) (and (fixnum? (car x)) 'repeat-n))))
  (define (pfail fmt . args) (apply jfail (string-append "peg: " fmt) args))
  (define (byte-set spec) (map char->integer (string->list spec)))

  (define (peg-run pat bytes start args)
    (let ([n (bytevector-length bytes)]
          [caps '()]      ; capture stack, newest first
          [tags '()]      ; (tag . value) for tagged captures, newest first
          [mode #t])      ; #f while inside drop/look-style non-capturing contexts
      (define (push! v tag)
        (when mode
          (set! caps (cons v caps))
          (unless (eq? tag jnil) (set! tags (cons (cons tag v) tags)))))
      (define (sub-string a b) (bv->s (bv-sub bytes a b)))
      (define (snapshot) (cons caps tags))
      (define (restore! s) (set! caps (car s)) (set! tags (cdr s)))
      (define (opt-tag rest) (if (pair? rest) (car rest) jnil))
      (define (lookup-rule k grammars)
        (let loop ([gs grammars])
          (cond [(null? gs) (cons (or (hashtable-ref peg-builtins k #f) (pfail "unknown rule ~a" ($describe k))) '())]
                [(table-lookup (car gs) k #f) => (lambda (p) (cons p gs))]
                [else (loop (cdr gs))])))
      ;; Runs body with captures collected separately; returns (values result-index captures).
      (define (collect thunk)
        (let ([saved caps])
          (set! caps '())
          (let ([r (thunk)])
            (let ([got (reverse caps)])
              (set! caps saved)
              (values r got)))))
      (define (m p i gs)
        (cond
          ;; Pattern strings hold one character per byte, so they compare without conversion.
          [(string? p)
           (let ([len (string-length p)])
             (and (fx<= (fx+ i len) n)
                  (let loop ([j 0]) (or (and (fx= j len) (fx+ i j))
                                        (and (fx= (char->integer (string-ref p j)) (bytevector-u8-ref bytes (fx+ i j))) (loop (fx+ j 1)))))))]
          [(fixnum? p) (if (fx>= p 0) (and (fx<= (fx+ i p) n) (fx+ i p)) (and (fx< (fx- n i) (fx- p)) i))]
          [(eq? p #t) i]
          [(eq? p #f) #f]
          [(jkw? p) (let ([e (lookup-rule p gs)]) (m (car e) i (cdr e)))]
          [(hashtable? p)
           (let ([main (table-lookup p ($kw "main") #f)])
             (unless main (pfail "grammar has no :main rule"))
             (m main i (cons p gs)))]
          [(vector? p) (seq (vector->list p) i gs)]
          [(peg-head p) => (lambda (h) (op h (if (eq? h 'repeat-n) p (cdr p)) i gs))]
          [(and (pair? p) (string? (car p))) (seq p i gs)]
          [else (pfail "bad pattern ~a" ($describe p))]))
      (define (seq ps i gs)
        (let ([s (snapshot)])
          (let loop ([ps ps] [i i])
            (cond [(null? ps) i]
                  [(m (car ps) i gs) => (lambda (j) (loop (cdr ps) j))]
                  [else (restore! s) #f]))))
      (define (repeat p i gs lo hi)
        (let ([s (snapshot)])
          (let loop ([i i] [k 0])
            (let ([j (and (or (not hi) (fx< k hi)) (m p i gs))])
              (cond [(and j (not (fx= j i))) (loop j (fx+ k 1))]
                    [j (if (fx>= (fx+ k 1) lo) j (loop j (fx+ k 1)))]
                    [(fx>= k lo) i]
                    [else (restore! s) #f])))))
      (define (op h a i gs)
        (case h
          [(range) (and (fx< i n)
                        (let ([c (bytevector-u8-ref bytes i)])
                          (and (exists (lambda (r) (fx<= (char->integer (string-ref r 0)) c (char->integer (string-ref r 1)))) a)
                               (fx+ i 1))))]
          [(set) (and (fx< i n)
                      (let ([c (integer->char (bytevector-u8-ref bytes i))] [chars (car a)])
                        (let scan ([k 0]) (and (fx< k (string-length chars))
                                               (or (char=? c (string-ref chars k)) (scan (fx+ k 1))))))
                      (fx+ i 1))]
          [(sequence *) (seq a i gs)]
          [(choice +) (let ([s (snapshot)])
                        (let loop ([ps a]) (cond [(null? ps) #f]
                                                 [(m (car ps) i gs) => values]
                                                 [else (restore! s) (loop (cdr ps))])))]
          [(any) (repeat (car a) i gs 0 #f)]
          [(some) (repeat (car a) i gs 1 #f)]
          [(opt ?) (or (m (car a) i gs) i)]
          [(between) (repeat (caddr a) i gs (car a) (cadr a))]
          [(at-least) (repeat (cadr a) i gs (car a) #f)]
          [(at-most) (repeat (cadr a) i gs 0 (car a))]
          [(repeat) (repeat (cadr a) i gs (car a) (car a))]
          [(repeat-n) (repeat (cadr a) i gs (car a) (car a))]
          [(if) (let ([s (snapshot)]) (if (m (car a) i gs) (begin (restore! s) (m (cadr a) i gs)) #f))]
          [(if-not) (let ([s (snapshot)]) (if (m (car a) i gs) (begin (restore! s) #f) (m (cadr a) i gs)))]
          [(not !) (let ([s (snapshot)]) (if (m (car a) i gs) (begin (restore! s) #f) i))]
          [(look >) (let* ([off (if (null? (cdr a)) 0 (car a))] [p (if (null? (cdr a)) (car a) (cadr a))]
                           [j (fx+ i off)] [s (snapshot)])
                      (and (fx<= 0 j n) (if (m p j gs) (begin (restore! s) i) #f)))]
          [(to) (let loop ([j i]) (cond [(fx> j n) #f]
                                        [(let ([s (snapshot)]) (or (and (m (car a) j gs) (begin (restore! s) #t)) (begin (restore! s) #f))) j]
                                        [else (loop (fx+ j 1))]))]
          [(thru) (let loop ([j i]) (cond [(fx> j n) #f] [(m (car a) j gs) => values] [else (loop (fx+ j 1))]))]
          [(capture <- quote)
           (let ([j (m (car a) i gs)]) (and j (begin (push! (sub-string i j) (opt-tag (cdr a))) j)))]
          [(group)
           (let-values ([(j got) (collect (lambda () (m (car a) i gs)))])
             (and j (begin (push! (list->jarray got) (opt-tag (cdr a))) j)))]
          [(accumulate %)
           (let-values ([(j got) (collect (lambda () (m (car a) i gs)))])
             (and j (begin (push! (apply string-append (map to-string got)) (opt-tag (cdr a))) j)))]
          [(replace /)
           (let-values ([(j got) (collect (lambda () (m (car a) i gs)))])
             (and j (let* ([sub (cadr a)]
                           [v (cond [(procedure? sub) (apply sub (if (null? got) (list (sub-string i j)) got))]
                                    [(hashtable? sub) ($get sub (if (null? got) (sub-string i j) (car got)))]
                                    [else sub])])
                      (push! v (opt-tag (cddr a))) j)))]
          [(cmt)
           (let-values ([(j got) (collect (lambda () (m (car a) i gs)))])
             (and j (let ([v (apply (cadr a) got)])
                      (and (jtruthy v) (begin (push! v (opt-tag (cddr a))) j)))))]
          [(number)
           (let ([j (m (car a) i gs)])
             (and j (let ([v (string->number (sub-string i j))])
                      (and v (begin (push! (jnorm v) (opt-tag (cdr a))) j)))))]
          [(constant) (push! (car a) (opt-tag (cdr a))) i]
          [(position $) (push! i (opt-tag a)) i]
          [(line column)
           (let loop ([k 0] [line 1] [col 1])
             (if (fx= k i)
                 (begin (push! (if (eq? h 'line) line col) (opt-tag a)) i)
                 (if (fx= (bytevector-u8-ref bytes k) 10) (loop (fx+ k 1) (fx+ line 1) 1) (loop (fx+ k 1) line (fx+ col 1)))))]
          [(argument) (push! (list-ref args (car a)) (opt-tag (cdr a))) i]
          [(drop) (let-values ([(j got) (collect (lambda () (m (car a) i gs)))]) j)]
          [(backref ->)
           (let ([e (assoc (car a) tags)])
             (and e (begin (push! (cdr e) (opt-tag (cdr a))) i)))]
          [(backmatch)
           (let ([e (if (null? a) (and (pair? caps) (cons #f (car caps))) (assoc (car a) tags))])
             (and e (m (to-string (cdr e)) i gs)))]
          [(error)
           (let ([j (if (null? a) i (m (car a) i gs))])
             (and j (pfail "match error at line ~a" (let loop ([k 0] [l 1]) (if (fx= k i) l (loop (fx+ k 1) (if (fx= (bytevector-u8-ref bytes k) 10) (fx+ l 1) l)))))))]
          ;; (sub window p): p must match inside the text window matched; consumes the window.
          [(sub) (let ([w (m (car a) i gs)])
                   (and w (let ([saved n])
                            (set! n w)
                            (let ([r (m (cadr a) i gs)]) (set! n saved) (and r w)))))]
          ;; (til terminus p): p must match the text before the terminus; consumes through it.
          [(til) (let loop ([t i])
                   (cond [(fx> t n) #f]
                         [(let ([s (snapshot)]) (let ([e (m (car a) t gs)]) (restore! s) e))
                          => (lambda (e) (let ([saved n])
                                           (set! n t)
                                           (let ([r (m (cadr a) i gs)]) (set! n saved) (and r e))))]
                         [else (loop (fx+ t 1))]))]
          ;; (split sep p): p must match every chunk between separators; consumes all input.
          [(split)
           (let ([saved n])
             (let outer ([text i] [chunk-start i])
               (if (fx> text saved)
                   saved
                   (let find ([text text])
                     (let* ([chunk-end text]
                            [check (and (fx<= text saved) (let ([s (snapshot)]) (let ([c (m (car a) text gs)]) (restore! s) c)))])
                       (cond [(and (not check) (fx< text saved)) (find (fx+ text 1))]
                             [else
                              (let ([next (or check (fx+ saved 1))])
                                (set! n chunk-end)
                                (let ([r (m (cadr a) chunk-start gs)])
                                  (set! n saved)
                                  (cond [(not r) #f]
                                        [(fx= next chunk-start) #f]
                                        [else (outer next next)])))]))))))]
          [(nth)
           (let-values ([(j got) (collect (lambda () (m (cadr a) i gs)))])
             (and j (fx< (car a) (length got)) (begin (push! (list-ref got (car a)) (opt-tag (cddr a))) j)))]
          [(only-tags) (let-values ([(j got) (collect (lambda () (m (car a) i gs)))]) j)]
          [(unref)
           (let* ([before tags] [j (m (car a) i gs)])
             (and j (let keep ([ts tags] [acc '()])
                      (if (eq? ts before)
                          (begin (set! tags (append (reverse acc) before)) j)
                          (keep (cdr ts) (if (and (pair? (cdr a)) (not (equal? (caar ts) (cadr a)))) (cons (car ts) acc) acc))))))]
          [(uint int uint-be int-be)
           (let ([w (car a)])
             (and (fx<= (fx+ i w) n)
                  (let* ([be? (memq h '(uint-be int-be))]
                         [u (let loop ([k 0] [acc 0])
                              (if (fx= k w) acc
                                  (loop (fx+ k 1) (+ (* acc 256) (bytevector-u8-ref bytes (fx+ i (if be? k (fx- w k 1))))))))]
                         [v (if (and (memq h '(int int-be)) (fx> w 0) (>= u (expt 2 (- (* 8 w) 1)))) (- u (expt 2 (* 8 w))) u)])
                    (push! (jnorm v) (opt-tag (cdr a)))
                    (fx+ i w))))]
          ;; (cms p f): like cmt, but splices the indexed value f returns into the captures.
          [(cms)
           (let-values ([(j got) (collect (lambda () (m (car a) i gs)))])
             (and j (let ([v (apply (cadr a) got)])
                      (and (jtruthy v)
                           (begin (for-each (lambda (x) (push! x jnil)) (if (or (jarray? v) (vector? v) (list? v)) ($->list v) (list v)))
                                  j)))))]
          [(debug ??) i]
          [(lenprefix)
           (let-values ([(j got) (collect (lambda () (m (car a) i gs)))])
             (and j (pair? got) (fixnum? (car got)) (repeat (cadr a) j gs (car got) (car got))))]
          [else (pfail "unknown operator ~a" h)]))
      (let ([r (m pat start '())])
        (and r (cons r (reverse caps))))))

  (define (peg-input who x)
    (cond [(string? x) (s->bv x)] [(jbuffer? x) (bytes-of who x)]
          [else (jfail "~a: expected string or buffer, got ~a" who ($describe x))]))
  (define ($peg/match p text . opt)
    (let* ([start (if (and (pair? opt) (fixnum? (car opt))) (car opt) 0)]
           [r (peg-run (peg-pattern p) (peg-input 'peg/match text) start (if (pair? opt) (cdr opt) '()))])
      (if r (list->jarray (cdr r)) jnil)))
  (define (peg-scan p bytes from)
    (let loop ([i from])
      (cond [(fx> i (bytevector-length bytes)) #f]
            [(peg-run p bytes i '()) => (lambda (r) (list i (car r) (cdr r)))]
            [else (loop (fx+ i 1))])))
  (define ($peg/find p text . start)
    (let ([r (peg-scan (peg-pattern p) (peg-input 'peg/find text) (if (pair? start) (car start) 0))])
      (if r (car r) jnil)))
  (define ($peg/find-all p text . start)
    (let ([b (peg-input 'peg/find-all text)] [pat (peg-pattern p)])
      (let loop ([i (if (pair? start) (car start) 0)] [acc '()])
        (let ([r (peg-scan pat b i)])
          (if r
              ;; Janet resumes one byte after each match start, so overlapping matches count.
              (loop (fx+ (car r) 1) (cons (car r) acc))
              (list->jarray (reverse acc)))))))
  (define (peg-replace who p sub text all?)
    (let ([b (peg-input who text)] [pat (peg-pattern p)])
      (let loop ([i 0] [out '()])
        (let ([r (peg-scan pat b i)])
          (if r
              (let* ([from (car r)] [to (cadr r)]
                     [rep (cond [(procedure? sub) (apply sub (bv->s (bv-sub b from to)) (caddr r))] [else sub])]
                     [out (cons* (bytes-of who (if (string? rep) rep (to-string rep))) (bv-sub b i from) out)]
                     [next (if (fx= to from) (fx+ to 1) to)])
                (if (and all? (fx<= next (bytevector-length b)))
                    (loop next (if (fx= to from) (if (fx< from (bytevector-length b)) (cons (bv-sub b from (fx+ from 1)) out) out) out))
                    (bv->jbuffer (bv-cat (reverse (cons (bv-sub b (min next (bytevector-length b)) (bytevector-length b))
                                                        (if (and (fx= to from) (fx< from (bytevector-length b))) (cons (bv-sub b from (fx+ from 1)) out) out)))))))
              (bv->jbuffer (bv-cat (reverse (cons (bv-sub b i (bytevector-length b)) out)))))))))
  (define ($peg/replace p sub text) (peg-replace 'peg/replace p sub text #f))
  (define ($peg/replace-all p sub text) (peg-replace 'peg/replace-all p sub text #t))

  ;; ---- event loop -------------------------------------------------------------------
  ;; The program runs as the root task. A task that must wait (sleep, a channel) emits the
  ;; await signal (user9) with a request; nested fibers do not block user9, so it reaches the
  ;; scheduler, which parks the task and later resumes it with the result. Resuming a task
  ;; resumes the nested fiber that waited, as for any propagated signal.
  (define sig-await (sig-user 9))
  (define-record-type jchan (fields capacity (mutable items) (mutable takers) (mutable givers) (mutable closed?))
    (nongenerative janet-channel))
  (define ready '())          ; (fiber . value), oldest first
  (define ready-tail '())
  (define timers '())         ; (wake-seconds fiber . value), soonest first
  (define parked (make-eq-hashtable))   ; task -> what it waits on, for ev/cancel
  (define (now) (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))
  (define (schedule! fb v)
    (hashtable-delete! parked fb)
    (let ([cell (list (cons fb v))])
      (if (null? ready) (begin (set! ready cell) (set! ready-tail cell))
          (begin (set-cdr! ready-tail cell) (set! ready-tail cell)))))
  (define (await req) (emit-checked sig-await req))
  (define (task-of-current)
    (let loop ([f current-fiber]) (and f f)))
  (define ($ev/go f . opt)
    (let* ([v (if (pair? opt) (car opt) jnil)]
           [fb (cond [(jfiber? f)
                      (unless (eq? (jfiber-status f) 'new) (jfail "can only schedule new fibers where (= (fiber/status f) :new)"))
                      f]
                     [(procedure? f)
                      (let ([t (new-table)])
                        ($table/setproto t (or (current-env) top-env))
                        (make-jfiber f (apply bits sig-error (map sig-user '(0 1 2 3 4))) #f #f 'new #f jnil #f t))]
                     [else (jfail "ev/go: expected function or fiber, got ~a" ($describe f))])])
      (schedule! fb v)
      fb))
  (define ($ev/call f . args) ($ev/go (lambda () (apply f args))))
  (define ($ev/sleep secs)
    (unless (real? secs) (jfail "ev/sleep: expected number, got ~a" ($describe secs)))
    (await (list 'sleep (+ (now) secs))))
  (define $ev/chan
    (case-lambda
      [() ($ev/chan 0)]
      [(cap) (unless (and (fixnum? cap) (fx>= cap 0)) (jfail "ev/chan: expected non-negative capacity"))
             (make-jchan cap '() '() '() #f)]))
  (define (chan-check who c) (unless (jchan? c) (jfail "~a: expected core/channel, got ~a" who ($describe c))))
  (define (queue-push l x) (append l (list x)))
  (define ($ev/count c) (chan-check 'ev/count c) (length (jchan-items c)))
  (define ($ev/capacity c) (chan-check 'ev/capacity c) (jchan-capacity c))
  (define ($ev/full c) (chan-check 'ev/full c) (>= (length (jchan-items c)) (jchan-capacity c)))
  ;; Give: hand the value to a waiting taker, or queue it; a giver blocks while the queue
  ;; holds more than the capacity, and wakes when a taker makes room.
  (define ($ev/give c v)
    (chan-check 'ev/give c)
    (cond [(jchan-closed? c) (jfail "cannot write to closed channel")]
          [(pair? (jchan-takers c))
           (let ([t (car (jchan-takers c))]) (jchan-takers-set! c (cdr (jchan-takers c))) (schedule! t v) c)]
          [else
           (jchan-items-set! c (queue-push (jchan-items c) v))
           (if (> (length (jchan-items c)) (jchan-capacity c)) (await (list 'give c)) c)]))
  ;; A closed channel yields nil even while items are still queued (ev.c drops them).
  (define ($ev/take c)
    (chan-check 'ev/take c)
    (cond [(jchan-closed? c) jnil]
          [(pair? (jchan-items c))
           (let ([v (car (jchan-items c))])
             (jchan-items-set! c (cdr (jchan-items c)))
             (when (pair? (jchan-givers c))
               (let ([g (car (jchan-givers c))]) (jchan-givers-set! c (cdr (jchan-givers c))) (schedule! g c)))
             v)]
          [else (await (list 'take c))]))
  (define ($ev/chan-close c)
    (chan-check 'ev/chan-close c)
    (unless (jchan-closed? c)
      (jchan-closed?-set! c #t)
      (for-each (lambda (t) (schedule! t jnil)) (jchan-takers c))
      (for-each (lambda (g) (schedule! g jnil)) (jchan-givers c))
      (jchan-takers-set! c '()) (jchan-givers-set! c '()))
    c)
  ;; (ev/select & clauses): each clause is a channel (take) or [channel value] (give). Returns
  ;; [:take chan value], [:give chan] or [:close chan] for the first clause that can proceed,
  ;; waiting until one can.
  (define ($ev/select . clauses)
    (let loop ()
      (let try ([cs clauses])
        (if (null? cs)
            (begin (await (list 'select clauses)) (loop))
            (let ([cl (car cs)])
              (cond [(jchan? cl)
                     (cond [(pair? (jchan-items cl)) (vector ($kw "take") cl ($ev/take cl))]
                           [(jchan-closed? cl) (vector ($kw "close") cl)]
                           [else (try (cdr cs))])]
                    [(and ($tuple? cl) (jchan? ($get cl 0)))
                     (let ([c ($get cl 0)])
                       (cond [(jchan-closed? c) (vector ($kw "close") c)]
                             [(or (pair? (jchan-takers c)) (< (length (jchan-items c)) (jchan-capacity c)))
                              ($ev/give c ($get cl 1)) (vector ($kw "give") c)]
                             [else (try (cdr cs))]))]
                    [else (jfail "ev/select: expected channel or [channel value], got ~a" ($describe cl))]))))))
  (define ($ev/cancel fb err)
    (unless (jfiber? fb) (jfail "ev/cancel: expected fiber"))
    (let ([w (hashtable-ref parked fb #f)])
      (when w (unpark! fb w))
      (schedule! fb (make-cancel-token err))
      fb))
  (define (unpark! fb w)
    (case (car w)
      [(take) (jchan-takers-set! (cadr w) (remq fb (jchan-takers (cadr w))))]
      [(give) (jchan-givers-set! (cadr w) (remq fb (jchan-givers (cadr w))))]
      [(sleep) (set! timers (remp (lambda (t) (eq? (cadr t) fb)) timers))]
      [else (void)]))
  (define select-waiters '())
  (define (park! fb req)
    (hashtable-set! parked fb req)
    (case (car req)
      [(sleep) (set! timers (let ins ([ts timers])
                              (if (or (null? ts) (< (cadr req) (caar ts))) (cons (list (cadr req) fb) ts)
                                  (cons (car ts) (ins (cdr ts))))))]
      [(take) (jchan-takers-set! (cadr req) (queue-push (jchan-takers (cadr req)) fb))]
      [(give) (jchan-givers-set! (cadr req) (queue-push (jchan-givers (cadr req)) fb))]
      [(select) (set! select-waiters (queue-push select-waiters fb))]))
  ;; Runs a task until it waits or ends. Errors in the root task end the program; in other
  ;; tasks they are reported on stderr and the loop goes on, as without a supervisor.
  (define (step! fb v root)
    (let ([r (if (eq? fb root)
                 (resume-with fb v)
                 (guard (c [#t (flush-output-port (current-output-port))
                               (let ([e (current-error-port)])
                                 (display "error: " e) (display (to-string (jerror-value c)) e) (newline e) (flush-output-port e))
                               jnil])
                   (let ([r (resume-with fb v)])
                     (when (eq? (jfiber-status fb) 'error)
                       (let ([e (current-error-port)])
                         (flush-output-port (current-output-port))
                         (display "error: " e) (display (to-string r) e) (newline e) (flush-output-port e)))
                     r)))])
      (cond [(fx= (or (jfiber-sig fb) 0) sig-await) (park! fb r)]
            [(eq? (jfiber-status fb) 'pending) (schedule! fb jnil)])
      ;; A select waiter re-checks its clauses after any step.
      (unless (null? select-waiters)
        (let ([ws select-waiters]) (set! select-waiters '()) (for-each (lambda (w) (schedule! w jnil)) ws)))))
  (define (run-loop root)
    (let loop ()
      (cond [(pair? ready)
             (let ([e (car ready)]) (set! ready (cdr ready)) (step! (car e) (cdr e) root) (loop))]
            [(pair? timers)
             (let* ([t (car timers)] [wait (- (car t) (now))])
               (when (> wait 0)
                 (sleep (make-time 'time-duration (exact (floor (* (- wait (floor wait)) 1e9))) (exact (floor wait)))))
               (set! timers (cdr timers))
               (schedule! (cadr t) jnil)
               (loop))]
            [else (void)])))
  ;; (ev/go-gather thunks): runs each as a task and waits for all; an error in one is raised.
  (define ($ev/go-gather thunks)
    (let* ([c ($ev/chan)] [ths ($->list thunks)] [n (length ths)] [results (make-vector n jnil)])
      (let start ([ths ths] [i 0])
        (unless (null? ths)
          (let ([th (car ths)] [i i])
            ($ev/go (lambda ()
                      (guard (e [#t ($ev/give c (list 'error i e))])
                        ($ev/give c (list 'ok i (if (jfiber? th) ($resume th) (th))))))))
          (start (cdr ths) (+ i 1))))
      (let loop ([k 0] [err #f])
        (if (= k n)
            (if err (raise err) (list->jarray (vector->list results)))
            (let ([m ($ev/take c)])
              (when (eq? (car m) 'ok) (vector-set! results (cadr m) (caddr m)))
              (loop (+ k 1) (or err (and (eq? (car m) 'error) (caddr m)))))))))

  ;; ---- entry point ----------------------------------------------------------------
  (define (jmain thunk)
    (current-output-port (transcoded-port (standard-output-port (buffer-mode block)) latin1))
    (current-error-port (transcoded-port (standard-error-port (buffer-mode block)) latin1))
    (guard (c [#t (flush-output-port (current-output-port))
                  (let ([e (current-error-port)])
                    (display "error: " e)
                    (display (to-string (jerror-value c)) e)
                    (newline e)
                    (flush-output-port e))
                  (exit 1)])
      (let ([root (make-jfiber thunk 0 #f #f 'new #f jnil #f top-env)])
        (schedule! root jnil)
        (run-loop root)))
    (flush-output-port (current-output-port))
    (flush-output-port (current-error-port)))

)
