#!chezscheme
;; (janet cmod): native Janet modules (shared libraries built against janet.h).
;;
;; Linked only into programs that import one. The module runs against janetc-cmod, a C shim
;; (lib/cmod/janetc-cmod.c, built with cc by the driver) that implements a subset of Janet's C
;; API over real nanboxed Janet values. This library converts values at the boundary:
;;   to C:    numbers, strings, symbols, keywords, nil, booleans, tuples, and functions that
;;            came from a native module;
;;   from C:  the same types (a cfunction becomes a callable procedure).
;; Anything else (arrays, tables, structs, buffers, Janet closures, ...) is an error.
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
  (define T-SYMBOL 5) (define T-KEYWORD 6) (define T-TUPLE 8) (define T-CFUNCTION 13)

  ;; Procedures made for native functions, so they convert back to the same C pointer.
  (define cfun-pointers (make-weak-eq-hashtable))

  (define (bytes->janet type s)
    (let ([bv (s->bv s)]) (c-wrap-bytes type bv (bytevector-length bv))))
  (define (->janet x)
    (cond [(flonum? x) (c-wrap-number x)]
          [(and (number? x) (exact? x) (integer? x)) (c-wrap-number (inexact x))]
          [(string? x) (bytes->janet T-STRING x)]
          [(jkw? x) (bytes->janet T-KEYWORD (jkw-name x))]
          [(symbol? x) (bytes->janet T-SYMBOL (symbol->string x))]
          [(eq? x jnil) (c-wrap-nil)]
          [(boolean? x) (c-wrap-boolean (if x 1 0))]
          [(vector? x)
           (let* ([n (vector-length x)] [p (c-tuple-begin n)])
             (do ([i 0 (fx+ i 1)]) ((fx= i n)) (foreign-set! 'unsigned-64 p (fx* 8 i) (->janet (vector-ref x i))))
             (c-tuple-end p))]
          [(and (procedure? x) (hashtable-ref cfun-pointers x #f)) => c-wrap-cfunction]
          [else ($error ($string "cannot pass a value of type " (jkw-name ($type x)) " to a native function"))]))
  (define (janet-> v)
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
               (do ([i 0 (fx+ i 1)]) ((fx= i n) r) (vector-set! r i (janet-> (c-tuple-ref v i)))))]
            [(fx= t T-CFUNCTION) (cfun->procedure (c-pointer v))]
            [else ($error ($string "native module returned an unsupported value (Janet type #" t ")"))])))

  (define (cfun->procedure f)
    (let ([p (lambda args (call-cfun f args))])
      (hashtable-set! cfun-pointers p f)
      p))
  ;; Arguments and the result live in the shim's call arena, freed once converted.
  (define (call-cfun f args)
    (let ([n (length args)] [rc 0] [result jnil])
      (dynamic-wind
        c-begin
        (lambda ()
          (let ([argv (c-args n)] [out (c-args 1)])
            (let loop ([a args] [i 0])
              (unless (null? a) (foreign-set! 'unsigned-64 argv (fx* 8 i) (->janet (car a))) (loop (cdr a) (fx+ i 1))))
            (set! rc (c-call f n argv out))
            (set! result (janet-> (foreign-ref 'unsigned-64 out 0)))))
        c-end)
      (if (fx= rc 0) result ($error result))))

  ;; A module's environment: a table of name -> @{:value v}, as import* expects.
  (define (load-native file)
    (load-shim!)
    (let ([first (c-load (jnative file))])
      (cond [(fx= first -1) ($error ($string "could not load native " file ": " (c-load-error)))]
            [(fx= first -2) ($error (janet-> (c-panic-value)))]
            [else
             (let ([env ($make-table)] [n (c-entry-count)])
               (do ([i first (fx+ i 1)]) ((fx= i n) env)
                 ($put env (string->symbol (c-entry-name i))
                       ($make-table ($kw "value") (janet-> (c-entry-value i))))))])))

  ;; The program calls it with the shim's path first; each native import calls it again.
  (define jcmod-install!
    (case-lambda
      [() (set-native-loader! load-native)]
      [(path) (set! shim-path path) (set-native-loader! load-native)])))
