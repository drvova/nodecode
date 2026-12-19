#!chezscheme
;; (janet cmod): native Janet modules (shared libraries built against janet.h).
;;
;; Linked only into programs that import one. The module runs against janetc-cmod, a C shim
;; (lib/cmod/janetc-cmod.c, built with cc by the driver) that implements a subset of Janet's C
;; API over real nanboxed Janet values. This library converts values at the boundary:
;;   both ways: numbers, strings, symbols, keywords, nil, booleans, tuples, arrays, tables,
;;              structs, buffers, functions that came from a native module, and abstract
;;              values a native module made;
;;   anything else (Janet closures, fibers, core abstract types, ...) is an error.
;; Arrays, tables and buffers are copied into C for the call and copied back afterwards
;; (also when the function panics), so a C function's mutations show in the caller's value.
;; One Chez value passed several times (or reachable several ways) is one C value, and a C
;; result that is a passed-in container is the caller's own value.
(library (janet cmod)
  (export jcmod-install!)
  (import (chezscheme) (janet runtime) (only (janetc lower) set-native-loader!))

  ;; Each foreign-procedure sits in its own named top-level wrapper (Chez 10 fasl rule).
  (define (c-load path) ((foreign-procedure "jc_load" (string) integer-32) path))
  (define (c-load-error) ((foreign-procedure "jc_load_error" () string)))
  (define (c-entry-count) ((foreign-procedure "jc_entry_count" () integer-32)))
  (define (c-entry-name i) ((foreign-procedure "jc_entry_name" (integer-32) string) i))
  (define (c-entry-value i) ((foreign-procedure "jc_entry_value" (integer-32) unsigned-64) i))
  (define (c-panic-value) ((foreign-procedure "jc_panic_value" () unsigned-64)))
  (define (c-call f n argv out) ((foreign-procedure "jc_call" (uptr integer-32 uptr uptr) int) f n argv out))
  (define (c-begin) ((foreign-procedure "jc_begin" () void)))
  (define (c-end) ((foreign-procedure "jc_end" () void)))
  (define (c-args n) ((foreign-procedure "jc_args" (integer-32) uptr) n))
  (define (c-type v) ((foreign-procedure "jc_type" (unsigned-64) int) v))
  (define (c-number v) ((foreign-procedure "jc_number" (unsigned-64) double) v))
  (define (c-boolean v) ((foreign-procedure "jc_boolean" (unsigned-64) int) v))
  (define (c-length v) ((foreign-procedure "jc_length" (unsigned-64) integer-32) v))
  (define (c-bytes v bv) ((foreign-procedure "jc_bytes" (unsigned-64 u8*) void) v bv))
  (define (c-tuple-ref v i) ((foreign-procedure "jc_tuple_ref" (unsigned-64 integer-32) unsigned-64) v i))
  (define (c-pointer v) ((foreign-procedure "jc_pointer" (unsigned-64) uptr) v))
  (define (c-wrap-number d) ((foreign-procedure "jc_wrap_number" (double) unsigned-64) d))
  (define (c-wrap-nil) ((foreign-procedure "jc_wrap_nil" () unsigned-64)))
  (define (c-wrap-boolean b) ((foreign-procedure "jc_wrap_boolean" (int) unsigned-64) b))
  (define (c-wrap-bytes t bv n) ((foreign-procedure "jc_wrap_bytes" (int u8* integer-32) unsigned-64) t bv n))
  (define (c-wrap-cfunction p) ((foreign-procedure "jc_wrap_cfunction" (uptr) unsigned-64) p))
  (define (c-tuple-begin n) ((foreign-procedure "jc_tuple_begin" (integer-32) uptr) n))
  (define (c-tuple-end p) ((foreign-procedure "jc_tuple_end" (uptr) unsigned-64) p))
  (define (c-array-new n) ((foreign-procedure "jc_array_new" (integer-32) unsigned-64) n))
  (define (c-array-data v) ((foreign-procedure "jc_array_data" (unsigned-64) uptr) v))
  (define (c-array-count v) ((foreign-procedure "jc_array_count" (unsigned-64) integer-32) v))
  (define (c-buffer-new bv n) ((foreign-procedure "jc_buffer_new" (u8* integer-32) unsigned-64) bv n))
  (define (c-buffer-count v) ((foreign-procedure "jc_buffer_count" (unsigned-64) integer-32) v))
  (define (c-buffer-copy v bv) ((foreign-procedure "jc_buffer_copy" (unsigned-64 u8*) void) v bv))
  (define (c-table-new n) ((foreign-procedure "jc_table_new" (integer-32) unsigned-64) n))
  (define (c-table-put t k v) ((foreign-procedure "jc_table_put" (unsigned-64 unsigned-64 unsigned-64) void) t k v))
  (define (c-struct-begin n) ((foreign-procedure "jc_struct_begin" (integer-32) uptr) n))
  (define (c-struct-put p k v) ((foreign-procedure "jc_struct_put" (uptr unsigned-64 unsigned-64) void) p k v))
  (define (c-struct-wrap p) ((foreign-procedure "jc_struct_wrap" (uptr) unsigned-64) p))
  (define (c-struct-end p) ((foreign-procedure "jc_struct_end" (uptr) void) p))
  (define (c-dict-cap v) ((foreign-procedure "jc_dict_cap" (unsigned-64) integer-32) v))
  (define (c-dict-key v i) ((foreign-procedure "jc_dict_key" (unsigned-64 integer-32) unsigned-64) v i))
  (define (c-dict-value v i) ((foreign-procedure "jc_dict_value" (unsigned-64 integer-32) unsigned-64) v i))
  (define (c-wrap-abstract p) ((foreign-procedure "jc_wrap_abstract" (uptr) unsigned-64) p))
  (define (c-abstract-claim p) ((foreign-procedure "jc_abstract_claim" (uptr) string) p))
  (define (c-abstract-free p) ((foreign-procedure "jc_abstract_free" (uptr) void) p))

  ;; The shim's path: $JANETC_CMOD_SHIM, else the one the driver built.
  (define shim-path #f)
  (define shim-loaded? #f)
  (define (load-shim!)
    (unless shim-loaded?
      (let ([p (or (getenv "JANETC_CMOD_SHIM") shim-path)])
        (unless (and p (file-exists? p))
          ($error ($string "native modules need the janetc-cmod library, not found at " (or p "(none)"))))
        (load-shared-object p)
        (set! shim-loaded? #t))))

  ;; Janet type codes (JanetType in janet.h).
  (define T-NUMBER 0) (define T-NIL 1) (define T-BOOLEAN 2) (define T-STRING 4)
  (define T-SYMBOL 5) (define T-KEYWORD 6) (define T-ARRAY 7) (define T-TUPLE 8) (define T-TABLE 9)
  (define T-STRUCT 10) (define T-BUFFER 11) (define T-CFUNCTION 13) (define T-ABSTRACT 14)

  ;; Procedures made for native functions, so they convert back to the same C pointer.
  (define cfun-pointers (make-weak-eq-hashtable))

  ;; An abstract value a native module made. The C block is finalized (its type's gc) and freed
  ;; once the wrapper is garbage: the guardian gets the pointer, and the block is freed at the
  ;; next native call unless a new wrapper has been made for it in between.
  (define-record-type jcabstract (fields ptr name) (sealed #t) (nongenerative janetc-cmod-abstract))
  (define abstract-wrappers (make-eqv-hashtable))   ; pointer -> weak pair holding the wrapper
  (define abstract-guardian (make-guardian))
  (define (abstract-wrapper p)
    (let* ([cell (hashtable-ref abstract-wrappers p #f)] [w (and cell (car cell))])
      (if (and w (not (bwp-object? w)))
          w
          (let ([w (make-jcabstract p (c-abstract-claim p))])
            (hashtable-set! abstract-wrappers p (weak-cons w '()))
            (abstract-guardian w p)
            w))))
  (define (free-dead-abstracts!)
    (let loop ()
      (let ([p (abstract-guardian)])
        (when p
          (let* ([cell (hashtable-ref abstract-wrappers p #f)] [w (and cell (car cell))])
            (unless (and w (not (bwp-object? w)))
              (hashtable-delete! abstract-wrappers p)
              (c-abstract-free p)))
          (loop)))))

  ;; One conversion context per call: `out` maps Chez containers to their C values (so shared
  ;; and cyclic structure stays shared), `back` maps C values to Chez ones, and `mutables`
  ;; lists the arrays, tables and buffers to copy back after the call.
  (define-record-type cx (fields out back (mutable mutables)) (sealed #t))
  (define (new-cx) (make-cx (make-eq-hashtable) (make-eqv-hashtable) '()))
  (define (remember! cx x v mutable?)
    (hashtable-set! (cx-out cx) x v)
    (hashtable-set! (cx-back cx) v x)
    (when mutable? (cx-mutables-set! cx (cons (cons x v) (cx-mutables cx)))))

  (define (bytes->janet type s)
    (let ([bv (s->bv s)]) (c-wrap-bytes type bv (bytevector-length bv))))
  (define (->janet cx x)
    (cond [(flonum? x) (c-wrap-number x)]
          [(and (number? x) (exact? x) (integer? x)) (c-wrap-number (inexact x))]
          [(string? x) (bytes->janet T-STRING x)]
          [(jkw? x) (bytes->janet T-KEYWORD (jkw-name x))]
          [(symbol? x) (bytes->janet T-SYMBOL (symbol->string x))]
          [(eq? x jnil) (c-wrap-nil)]
          [(boolean? x) (c-wrap-boolean (if x 1 0))]
          [(hashtable-ref (cx-out cx) x #f) => values]
          [(vector? x)
           (let* ([n (vector-length x)] [p (c-tuple-begin n)])
             (do ([i 0 (fx+ i 1)]) ((fx= i n)) (foreign-set! 'unsigned-64 p (fx* 8 i) (->janet cx (vector-ref x i))))
             (c-tuple-end p))]
          [(jarray? x)
           (let* ([n (jarray-count x)] [v (c-array-new n)] [d (jarray-data x)])
             (remember! cx x v #t)
             ;; Elements are converted before the data pointer is read: none can grow this array.
             (let ([vals (let loop ([i 0]) (if (fx= i n) '() (cons (->janet cx (vector-ref d i)) (loop (fx+ i 1)))))]
                   [p (c-array-data v)])
               (let loop ([vals vals] [i 0])
                 (unless (null? vals) (foreign-set! 'unsigned-64 p (fx* 8 i) (car vals)) (loop (cdr vals) (fx+ i 1)))))
             v)]
          [(jbuffer? x)
           (let* ([bv (s->bv (jbuffer->string x))] [v (c-buffer-new bv (bytevector-length bv))])
             (remember! cx x v #t)
             v)]
          [(jtable? x)
           (let ([v (c-table-new (hashtable-size x))])
             (remember! cx x v #t)
             (let-values ([(ks vs) (hashtable-entries x)])
               (vector-for-each (lambda (k val) (c-table-put v (->janet cx k) (->janet cx val))) ks vs))
             v)]
          [(jstruct? x)
           (let* ([p (c-struct-begin (hashtable-size x))] [v (c-struct-wrap p)])
             (remember! cx x v #f)
             (let-values ([(ks vs) (hashtable-entries x)])
               (vector-for-each (lambda (k val) (c-struct-put p (->janet cx k) (->janet cx val))) ks vs))
             (c-struct-end p)
             v)]
          [(jcabstract? x) (c-wrap-abstract (jcabstract-ptr x))]
          [(and (procedure? x) (hashtable-ref cfun-pointers x #f)) => c-wrap-cfunction]
          [else ($error ($string "cannot pass a value of type " (jkw-name ($type x)) " to a native function"))]))

  (define (janet-> cx v)
    (let ([t (c-type v)])
      (cond [(fx= t T-NUMBER)
             (let ([d (c-number v)])
               (if (and (fl= d (flfloor d)) (fl< (flabs d) 9007199254740992.0) (not (eqv? d -0.0))) (exact d) d))]
            [(fx= t T-NIL) jnil]
            [(fx= t T-BOOLEAN) (fx= 1 (c-boolean v))]
            [(or (fx= t T-STRING) (fx= t T-SYMBOL) (fx= t T-KEYWORD))
             (let ([bv (make-bytevector (c-length v))])
               (c-bytes v bv)
               (let ([s (bv->s bv)])
                 (cond [(fx= t T-STRING) s] [(fx= t T-SYMBOL) (string->symbol s)] [else ($kw s)])))]
            [(fx= t T-TUPLE)
             (let* ([n (c-length v)] [r (make-vector n)])
               (do ([i 0 (fx+ i 1)]) ((fx= i n) r) (vector-set! r i (janet-> cx (c-tuple-ref v i)))))]
            [(fx= t T-CFUNCTION) (cfun->procedure (c-pointer v))]
            [(fx= t T-ABSTRACT) (abstract-wrapper (c-pointer v))]
            [(hashtable-ref (cx-back cx) v #f) => values]
            [(fx= t T-ARRAY)
             (let ([a ($make-array)])
               (hashtable-set! (cx-back cx) v a)
               (fill-array! cx a v)
               a)]
            [(fx= t T-BUFFER)
             (let ([b ($make-buffer "")]) (hashtable-set! (cx-back cx) v b) (fill-buffer! b v) b)]
            [(fx= t T-TABLE)
             (let ([h ($make-table)]) (hashtable-set! (cx-back cx) v h) (fill-table! cx h v) h)]
            [(fx= t T-STRUCT)
             ;; A struct cannot contain itself except through a mutable container, so its
             ;; entries are converted first.
             (let ([kvs (dict-entries cx v)])
               (let ([s (apply $make-struct kvs)]) (hashtable-set! (cx-back cx) v s) s))]
            [else ($error ($string "native module returned an unsupported value (Janet type #" t ")"))])))

  (define (dict-entries cx v)
    (let ([cap (c-dict-cap v)])
      (let loop ([i 0] [acc '()])
        (if (fx= i cap)
            acc
            (let ([k (c-dict-key v i)])
              (if (fx= (c-type k) T-NIL)
                  (loop (fx+ i 1) acc)
                  (loop (fx+ i 1) (cons* (janet-> cx k) (janet-> cx (c-dict-value v i)) acc))))))))
  (define (fill-array! cx a v)
    (let* ([n (c-array-count v)] [p (c-array-data v)]
           [items (let loop ([i 0]) (if (fx= i n) '() (cons (foreign-ref 'unsigned-64 p (fx* 8 i)) (loop (fx+ i 1)))))])
      (for-each (lambda (e) ($array/push a (janet-> cx e))) items)))
  (define (fill-buffer! b v)
    (let ([bv (make-bytevector (c-buffer-count v))])
      (c-buffer-copy v bv)
      ($buffer/push-string b (bv->s bv))))
  (define (fill-table! cx h v)
    (let loop ([kvs (dict-entries cx v)])
      (unless (null? kvs) ($put h (car kvs) (cadr kvs)) (loop (cddr kvs)))))

  ;; After a call: each passed-in array, table and buffer takes the contents its C copy has now.
  (define (copy-back! cx)
    (for-each
      (lambda (m)
        (let ([x (car m)] [v (cdr m)])
          (cond [(jarray? x) (let ([a ($make-array)]) (fill-array! cx a v) ($array/clear x)
                               (let ([d (jarray-data a)])
                                 (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count a))) ($array/push x (vector-ref d i)))))]
                [(jbuffer? x) ($buffer/clear x) (fill-buffer! x v)]
                [else (let ([kvs (dict-entries cx v)])
                        ($table/clear x)
                        (let loop ([kvs kvs]) (unless (null? kvs) ($put x (car kvs) (cadr kvs)) (loop (cddr kvs)))))])))
      (reverse (cx-mutables cx))))

  (define (cfun->procedure f)
    (let ([p (lambda args (call-cfun f args))])
      (hashtable-set! cfun-pointers p f)
      p))
  ;; Arguments and the result live in the shim's call arena, freed once converted.
  (define (call-cfun f args)
    (free-dead-abstracts!)
    (let ([n (length args)] [rc 0] [result jnil] [cx (new-cx)])
      (dynamic-wind
        c-begin
        (lambda ()
          (let ([argv (c-args n)] [out (c-args 1)])
            (let loop ([a args] [i 0])
              (unless (null? a) (foreign-set! 'unsigned-64 argv (fx* 8 i) (->janet cx (car a))) (loop (cdr a) (fx+ i 1))))
            (set! rc (c-call f n argv out))
            (copy-back! cx)
            (set! result (janet-> cx (foreign-ref 'unsigned-64 out 0)))))
        c-end)
      (if (fx= rc 0) result ($error result))))

  ;; A module's environment: a table of name -> @{:value v}, as import* expects.
  (define (load-native file)
    (load-shim!)
    (let ([first (c-load (jnative file))])
      (cond [(fx= first -1) ($error ($string "could not load native " file ": " (c-load-error)))]
            [(fx= first -2) ($error (janet-> (new-cx) (c-panic-value)))]
            [else
             (let ([env ($make-table)] [n (c-entry-count)])
               (do ([i first (fx+ i 1)]) ((fx= i n) env)
                 ($put env (string->symbol (c-entry-name i))
                       ($make-table ($kw "value") (janet-> (new-cx) (c-entry-value i))))))])))

  ;; The program calls it with the shim's path first; each native import calls it again.
  (define jcmod-install!
    (case-lambda
      [() (set-native-loader! load-native)]
      [(path) (set! shim-path path) (set-native-loader! load-native)])))
