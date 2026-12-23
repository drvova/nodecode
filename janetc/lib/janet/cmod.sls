#!chezscheme
;; (janet cmod): native Janet modules (shared libraries built against janet.h).
;;
;; Linked only into programs that import one. The module runs against janetc-cmod, a C shim
;; (lib/cmod/janetc-cmod.c, built with cc by the driver) that implements a subset of Janet's C
;; API over real nanboxed Janet values. This library converts values at the boundary:
;;   both ways: numbers, strings, symbols, keywords, nil, booleans, tuples, arrays, tables
;;              and structs (with their prototypes), buffers, functions that came from a
;;              native module, Janet functions (which C calls back with janet_call), and
;;              abstract values a native module made (their type's methods work from Janet);
;;   anything else (fibers, core abstract types, ...) is an error.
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
  (define (c-begin) ((foreign-procedure "jc_begin" () uptr)))
  (define (c-end mark) ((foreign-procedure "jc_end" (uptr) void) mark))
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
  (define (c-table-set t i k v) ((foreign-procedure "jc_table_set" (unsigned-64 integer-32 unsigned-64 unsigned-64) void) t i k v))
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
  (define (c-abstract-methods p) ((foreign-procedure "jc_abstract_methods" (uptr) int) p))
  (define (c-abstract-tag p) ((foreign-procedure "jc_abstract_tag" (uptr) unsigned-64) p))
  (define (c-method op p n argv out) ((foreign-procedure "jc_method" (int uptr integer-32 uptr uptr) int) op p n argv out))
  (define (c-set-callback f) ((foreign-procedure "jc_set_callback" (uptr) void) f))
  (define (c-wrap-function id) ((foreign-procedure "jc_wrap_function" (integer-64) unsigned-64) id))
  (define (c-function-id v) ((foreign-procedure "jc_function_id" (unsigned-64) integer-64) v))
  (define (c-table-proto v) ((foreign-procedure "jc_table_proto" (unsigned-64) unsigned-64) v))
  (define (c-table-set-proto v p) ((foreign-procedure "jc_table_set_proto" (unsigned-64 unsigned-64) void) v p))
  (define (c-struct-proto v) ((foreign-procedure "jc_struct_proto" (unsigned-64) unsigned-64) v))
  (define (c-struct-set-proto st p) ((foreign-procedure "jc_struct_set_proto" (uptr unsigned-64) void) st p))
  (define (c-array-reset v) ((foreign-procedure "jc_array_reset" (unsigned-64) void) v))
  (define (c-array-push v x) ((foreign-procedure "jc_array_push" (unsigned-64 unsigned-64) void) v x))
  (define (c-table-reset v n) ((foreign-procedure "jc_table_reset" (unsigned-64 integer-32) void) v n))
  (define (c-buffer-set v bv n) ((foreign-procedure "jc_buffer_set" (unsigned-64 u8* integer-32) void) v bv n))
  ;; The entry C calls for janet_call / janet_pcall (see run-callback), likewise in a wrapper.
  (define (make-callback p) (foreign-callable p (integer-64 integer-32 uptr uptr) int))

  ;; The shim's path: $JANETC_CMOD_SHIM, else the one the driver built.
  (define shim-path #f)
  (define shim-loaded? #f)
  (define (load-shim!)
    (unless shim-loaded?
      (let ([p (or (getenv "JANETC_CMOD_SHIM") shim-path)])
        (unless (and p (file-exists? p))
          ($error ($string "native modules need the janetc-cmod library, not found at " (or p "(none)"))))
        (load-shared-object p)
        ;; The callable's code object is locked so the collector never moves or frees it.
        (let ([code (make-callback run-callback)])
          (lock-object code)
          (c-set-callback (foreign-callable-entry-point code)))
        (set! shim-loaded? #t))))

  ;; Janet type codes (JanetType in janet.h).
  (define T-NUMBER 0) (define T-NIL 1) (define T-BOOLEAN 2) (define T-STRING 4)
  (define T-SYMBOL 5) (define T-KEYWORD 6) (define T-ARRAY 7) (define T-TUPLE 8) (define T-TABLE 9)
  (define T-STRUCT 10) (define T-BUFFER 11) (define T-FUNCTION 12) (define T-CFUNCTION 13) (define T-ABSTRACT 14)

  ;; Procedures made for native functions, so they convert back to the same C pointer.
  (define cfun-pointers (make-weak-eq-hashtable))

  ;; An abstract value a native module made. The C block is finalized (its type's gc) and freed
  ;; once the wrapper is garbage: the guardian gets the pointer, and the block is freed at the
  ;; next native call unless a new wrapper has been made for it in between.
  ;; It is a jext (runtime), so the type's name is its (type x) and its methods are used by
  ;; get, put, calls, string, compare, length and next.
  (define-record-type jcabstract (parent jext) (fields ptr) (sealed #t) (nongenerative janetc-cmod-abstract2))
  (define abstract-wrappers (make-eqv-hashtable))   ; pointer -> weak pair holding the wrapper
  (define abstract-guardian (make-guardian))
  (define (abstract-wrapper p)
    (let* ([cell (hashtable-ref abstract-wrappers p #f)] [w (and cell (car cell))])
      (if (and w (not (bwp-object? w)))
          w
          (let* ([name (c-abstract-claim p)]
                 [w (make-jcabstract name (c-abstract-tag p) (abstract-ops (c-abstract-methods p)) p)])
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

  ;; The jext ops vector for a type with the methods in `mask` (bits as jc_abstract_methods).
  (define ops-cache (make-eqv-hashtable))
  (define (abstract-ops mask)
    (or (hashtable-ref ops-cache mask #f)
        (let ([v (vector (and (logbit? 0 mask) (lambda (x k) (abstract-method 0 x (list k))))
                         (and (logbit? 1 mask) (lambda (x k v) (abstract-method 1 x (list k v))))
                         (and (logbit? 2 mask) (lambda (x . args) (abstract-method 2 x args)))
                         (and (logbit? 3 mask) (lambda (x) (abstract-method 3 x '())))
                         (and (logbit? 4 mask) (lambda (x y) (abstract-method 4 x (list y))))
                         (and (logbit? 5 mask) (lambda (x) (abstract-method 5 x '())))
                         (and (logbit? 6 mask) (lambda (x k) (abstract-method 6 x (list k)))))])
          (hashtable-set! ops-cache mask v)
          v)))
  (define (abstract-method op x args)
    (let-values ([(rc r) (native-call (lambda (n argv out) (c-method op (jcabstract-ptr x) n argv out)) args)])
      (case rc [(0) r] [(2) jnil] [else ($error r)])))

  ;; Janet functions passed to C: each gets an id for the rest of the outermost native call,
  ;; which the JanetFunction stand-in carries back to run-callback.
  (define fn-ids (make-eq-hashtable))
  (define fn-procs (make-eqv-hashtable))
  (define fn-next 0)
  (define (function-id f)
    (or (hashtable-ref fn-ids f #f)
        (let ([id fn-next])
          (set! fn-next (+ fn-next 1))
          (hashtable-set! fn-ids f id)
          (hashtable-set! fn-procs id f)
          id)))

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
           (let ([v (c-table-new 0)])
             (remember! cx x v #t)
             (load-c-table! cx v x)
             (set-c-proto! cx v x)
             v)]
          [(jstruct? x)
           (let* ([p (c-struct-begin (dict-size x))] [v (c-struct-wrap p)])
             (remember! cx x v #f)
             (put-kvs! cx c-struct-put p (dict-kvs x))
             (let ([proto ($struct/getproto x)])
               (unless (eq? proto jnil) (c-struct-set-proto p (->janet cx proto))))
             (c-struct-end p)
             v)]
          [(jcabstract? x) (c-wrap-abstract (jcabstract-ptr x))]
          [(and (procedure? x) (hashtable-ref cfun-pointers x #f)) => c-wrap-cfunction]
          [(procedure? x)
           (let ([v (c-wrap-function (function-id x))]) (hashtable-set! (cx-out cx) x v) v)]
          [else ($error ($string "cannot pass a value of type " (jkw-name ($type x)) " to a native function"))]))

  (define (put-kvs! cx put to kvs)
    (let loop ([l kvs]) (unless (null? l) (put to (->janet cx (car l)) (->janet cx (cadr l))) (loop (cddr l)))))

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
            [(fx= t T-FUNCTION)
             (or (hashtable-ref fn-procs (c-function-id v) #f)
                 ($error "native module returned a Janet function that is no longer valid"))]
            [(fx= t T-ABSTRACT) (abstract-wrapper (c-pointer v))]
            [(hashtable-ref (cx-back cx) v #f) => values]
            [(fx= t T-ARRAY)
             (let ([a ($make-array)])
               (remember-back! cx a v)
               (fill-array! cx a v)
               a)]
            [(fx= t T-BUFFER)
             (let ([b ($make-buffer "")]) (remember-back! cx b v) (fill-buffer! b v) b)]
            [(fx= t T-TABLE)
             (let ([h ($make-table)]) (remember-back! cx h v) (fill-table! cx h v) h)]
            [(fx= t T-STRUCT)
             ;; A struct cannot contain itself except through a mutable container, so its
             ;; entries are converted first.
             (let* ([kvs (vector->list (c-slots cx v))] [pv (c-struct-proto v)]
                    [s (if (fx= (c-type pv) T-NIL) (apply $make-struct kvs) (apply $struct/with-proto (janet-> cx pv) kvs))])
               (hashtable-set! (cx-back cx) v s)
               s)]
            [else ($error ($string "native module returned an unsupported value (Janet type #" t ")"))])))

  ;; The layout of a C dictionary, as dict-slots gives that of ours: a table keeps its slots
  ;; when it crosses, removed entries' included. With keys hashed by address, which hash
  ;; otherwise on the other side, only the order of its entries as far as that allows.
  (define (c-slots cx v)
    (let* ([cap (c-dict-cap v)] [slots (make-vector (fx* 2 cap))])
      (do ([i 0 (fx+ i 1)]) ((fx= i cap) slots)
        (vector-set! slots (fx* 2 i) (janet-> cx (c-dict-key v i)))
        (vector-set! slots (fx+ (fx* 2 i) 1) (janet-> cx (c-dict-value v i))))))
  (define (load-c-table! cx v x)
    (let* ([slots (dict-slots x)] [vals (vector-map (lambda (e) (->janet cx e)) slots)] [n (vector-length slots)] [set (if (slots-by-content? slots) c-table-set (lambda (v i k x) (c-table-put v k x)))])
      (c-table-reset v (fx- (fxsrl n 1) 1))
      (do ([i 0 (fx+ i 2)]) ((fx= i n))
        (set v (fxsrl i 1) (vector-ref vals i) (vector-ref vals (fx+ i 1))))))
  (define (fill-array! cx a v)
    (let* ([n (c-array-count v)] [p (c-array-data v)]
           [items (let loop ([i 0]) (if (fx= i n) '() (cons (foreign-ref 'unsigned-64 p (fx* 8 i)) (loop (fx+ i 1)))))])
      (for-each (lambda (e) ($array/push a (janet-> cx e))) items)))
  (define (fill-buffer! b v)
    (let ([bv (make-bytevector (c-buffer-count v))])
      (c-buffer-copy v bv)
      ($buffer/push-string b (bv->s bv))))
  (define (fill-table! cx h v)
    (dict-load! h (c-slots cx v))
    (let ([pv (c-table-proto v)])
      ($table/setproto h (if (fx= (c-type pv) T-NIL) jnil (janet-> cx pv)))))
  (define (set-c-proto! cx v x)
    (let ([p ($table/getproto x)])
      (c-table-set-proto v (if (jtable? p) (->janet cx p) (c-wrap-nil)))))
  ;; A container C made, seen by the program: after a callback its contents go back to C too.
  (define (remember-back! cx x v)
    (hashtable-set! (cx-back cx) v x)
    (hashtable-set! (cx-out cx) x v)
    (cx-mutables-set! cx (cons (cons x v) (cx-mutables cx))))

  ;; After a call: each passed-in array, table and buffer takes the contents its C copy has now.
  (define (copy-back! cx)
    (for-each
      (lambda (m)
        (let ([x (car m)] [v (cdr m)])
          (cond [(jarray? x) (let ([a ($make-array)]) (fill-array! cx a v) ($array/clear x)
                               (let ([d (jarray-data a)])
                                 (do ([i 0 (fx+ i 1)]) ((fx= i (jarray-count a))) ($array/push x (vector-ref d i)))))]
                [(jbuffer? x) ($buffer/clear x) (fill-buffer! x v)]
                [else (fill-table! cx x v)])))
      (reverse (cx-mutables cx))))
  ;; Before a callback returns to C: each C copy takes its Chez value's contents now.
  (define (copy-out! cx)
    (for-each
      (lambda (m)
        (let ([x (car m)] [v (cdr m)])
          (cond [(jarray? x)
                 (let ([vals (map (lambda (e) (->janet cx e)) ($->list x))])
                   (c-array-reset v)
                   (for-each (lambda (e) (c-array-push v e)) vals))]
                [(jbuffer? x) (let ([bv (s->bv (jbuffer->string x))]) (c-buffer-set v bv (bytevector-length bv)))]
                [else
                 (load-c-table! cx v x)
                 (set-c-proto! cx v x)])))
      (reverse (cx-mutables cx))))

  (define (cfun->procedure f)
    (let ([p (lambda args (call-cfun f args))])
      (hashtable-set! cfun-pointers p f)
      p))
  (define (call-cfun f args)
    (let-values ([(rc r) (native-call (lambda (n argv out) (c-call f n argv out)) args)])
      (if (fx= rc 0) r ($error r))))
  ;; Runs (run n argv out) on args converted into the shim's call arena, then returns its code
  ;; and the converted result (or panic value); the arena is freed once converted. Calls nest
  ;; when C calls back into the program, which calls C again: each has its own context and
  ;; arena mark. Dead abstract values are freed, and function ids dropped, only outside all.
  (define native-depth 0)
  (define cx-stack '())
  (define (native-call run args)
    (when (fx= native-depth 0) (free-dead-abstracts!))
    (let ([n (length args)] [rc 0] [result jnil] [cx (new-cx)] [mark 0])
      (dynamic-wind
        (lambda ()
          (set! mark (c-begin))
          (set! native-depth (fx+ native-depth 1))
          (set! cx-stack (cons cx cx-stack)))
        (lambda ()
          (let ([argv (c-args n)] [out (c-args 1)])
            (let loop ([a args] [i 0])
              (unless (null? a) (foreign-set! 'unsigned-64 argv (fx* 8 i) (->janet cx (car a))) (loop (cdr a) (fx+ i 1))))
            (set! rc (run n argv out))
            (copy-back! cx)
            (set! result (janet-> cx (foreign-ref 'unsigned-64 out 0)))))
        (lambda ()
          (set! cx-stack (cdr cx-stack))
          (set! native-depth (fx- native-depth 1))
          (when (fx= native-depth 0) (hashtable-clear! fn-ids) (hashtable-clear! fn-procs))
          (c-end mark)))
      (values rc result)))

  ;; janet_call from C: the innermost call's containers are brought up to date in Chez, the
  ;; function runs with every error caught (no Chez condition or escape may cross the C
  ;; frames), and the containers go back to C before the result does. Returns 0 with the
  ;; result in *out, or 1 with the error value; janet_call raises it from C.
  (define (run-callback id argc argv out)
    (let ([cx (car cx-stack)])
      (define (finish status v)
        (foreign-set! 'unsigned-64 out 0 (->janet cx v))
        status)
      (guard (c [#t (guard (c2 [#t (foreign-set! 'unsigned-64 out 0 (c-wrap-nil)) 1])
                      (finish 1 ($string "error in a callback from a native module: " (jerror-value c))))])
        (let ([f (hashtable-ref fn-procs id #f)])
          (unless f ($error "native module called a Janet function that is no longer valid"))
          (copy-back! cx)
          (let* ([args (let loop ([i 0])
                         (if (fx= i argc) '()
                             (let ([a (janet-> cx (foreign-ref 'unsigned-64 argv (fx* 8 i)))]) (cons a (loop (fx+ i 1))))))]
                 [r (guard (c [#t (cons 'err (jerror-value c))]) (cons 'ok (apply $call f args)))])
            (copy-out! cx)
            (if (eq? (car r) 'ok)
                (finish 0 (cdr r))
                (guard (c2 [#t (finish 1 ($describe (cdr r)))]) (finish 1 (cdr r)))))))))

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
