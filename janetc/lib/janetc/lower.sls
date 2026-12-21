#!chezscheme
;; (janetc lower): Janet forms -> one Chez Scheme expression.
;;
;; Invariants of the emitted code:
;;   * every Janet identifier `x` becomes `$x`; compiler temporaries start with `%`, so the
;;     two namespaces never meet, and neither can shadow a Chez primitive;
;;   * a block is lowered sequentially: def/var -> nested let*, runs of defn -> letrec*
;;     (so neighbouring functions may call each other), set -> set!;
;;   * call arguments are evaluated left to right, as in Janet (Chez leaves the order open);
;;   * keywords appear as ($kw "name"); `lower-program` hoists them so each is interned once;
;;   * the program is compiled at optimize-level 3, so every raw Chez primitive emitted here
;;     must be guarded (fixnum fast paths, pair? before car); everything else goes through
;;     the checked runtime library.
;;
;; Macros run at compile time: `defmacro` bodies, and top-level `defn`s they may call, are
;; lowered and evaluated in a compile-time environment holding the same runtime library.
;; `import`/`use` splice a module's forms in place, with its top-level names prefixed.
(library (janetc lower)
  (export lower-program eval-names set-eval-prelude!
          $eval $eval-string $compile $curenv $dofile $make-env $import* $require jmacro-value jmodule-ref jmodule-set!
          janetc-global jgensym set-native-loader!)
  (import (except (chezscheme) map) (janet runtime) (janetc reader))

  ;; Left to right, unlike Chez's map: lowering expands macros, and macros may have
  ;; compile-time side effects that must happen in source order.
  (define (map f l . ls)
    (if (null? ls)
        (let loop ([l l] [acc '()]) (if (null? l) (reverse acc) (loop (cdr l) (cons (f (car l)) acc))))
        (let loop ([ls (cons l ls)] [acc '()])
          (if (exists null? ls) (reverse acc) (loop (map cdr ls) (cons (apply f (map car ls)) acc))))))

  ;; ---- names ------------------------------------------------------------------
  ;; Janet names live in two Chez namespaces that must not meet: a runtime builtin foo is the
  ;; import $foo (rt-name), and a binding the program makes is $:foo (mangle). Generated code
  ;; calls runtime helpers such as $kw and $get by name, so a program binding kw or get must
  ;; not shadow them, either in the output or in the compile-time environment macros run in.
  (define (rt-name s) (string->symbol (string-append "$" (symbol->string s))))
  (define (mangle s) (string->symbol (string-append "$:" (symbol->string s))))
  ;; Built on first use: enumerating the runtime's environment costs milliseconds, which
  ;; every compiled program would otherwise pay at startup whether or not it calls eval.
  (define builtins-table #f)
  (define (builtins)
    (or builtins-table
    (let ([h (make-eq-hashtable)])
      (for-each (lambda (s) (let ([str (symbol->string s)])
                              (when (and (> (string-length str) 1) (char=? (string-ref str 0) #\$))
                                (hashtable-set! h (string->symbol (substring str 1 (string-length str))) #t))))
                (environment-symbols (environment '(janet runtime))))
      (set! builtins-table h)
      h)))
  ;; Most builtins are procedures and are called directly; a few (root-env, math/pi) are data,
  ;; which a call must look up through $apply-ds instead.
  ;; Their values are looked up once: evaluating a name in the library's environment costs
  ;; about a millisecond, and lowering asks for every call.
  (define builtin-values (make-eq-hashtable))
  (define (builtin-value s)
    (let ([v (hashtable-ref builtin-values s builtin-values)])
      (if (eq? v builtin-values)
          (let ([v (guard (c [#t #f]) (eval (rt-name s) (environment '(janet runtime))))])
            (hashtable-set! builtin-values s v)
            v)
          v)))
  (define (builtin-procedure? s) (procedure? (builtin-value s)))
  (define counter 0)
  (define (temp base) (set! counter (+ counter 1)) (string->symbol (format "%~a~a" base counter)))
  ;; A fresh Janet-level symbol for source-to-source rewrites (loop, seq, ...).
  (define (jgensym) (set! counter (+ counter 1)) (string->symbol (format "%%g~a" counter)))
  (define (bound? env s) (and (assq s env) #t))
  (define (kind env s) (let ([e (assq s env)]) (and e (cdr e))))
  ;; Janet's env count for a closure (marsh.c LB_FUNCTION): how many enclosing functions' locals
  ;; it, or a function nested in it, refers to. build-lambda puts a frame marker under each fn's
  ;; bindings; a reference that passes markers before reaching a binding that has another marker
  ;; below it (so not a top-level binding) adds that function to every frame it passed. Chez may
  ;; optimise captured variables away, so the count is fixed here and carried in the lambda's name.
  (define fn-frame-key (gensym "fn-frame"))
  (define (note-ref! env s)
    (let loop ([e env] [passed '()])
      (cond [(null? e) (void)]
            [(eq? (caar e) fn-frame-key) (loop (cdr e) (cons (cdar e) passed))]
            [(eq? (caar e) s)
             (when unused-cands (hashtable-set! used-cells (car e) #t))
             (let ([owner (assq fn-frame-key (cdr e))])
               (when owner
                 (for-each (lambda (fr) (unless (memq (cdr owner) (car fr)) (set-car! fr (cons (cdr owner) (car fr)))))
                           passed)))]
            [else (loop (cdr e) passed)])))
  ;; env: alist Janet name -> kind: 'var, 'fn (a defn, safe to call directly) or 'block (an escape).
  (define extend
    (case-lambda [(env names) (extend env names 'var)]
                 [(env names kind)
                  (when (and eval-env (memq kind '(var fn))) (shadow-lints! env names))
                  (let ([new (map (lambda (n) (cons n kind)) names)])
                    (when (and unused-cands eval-env (not top-binding?) (memq kind '(var fn)))
                      (for-each (lambda (b) (unless (or (memv (string-ref (symbol->string (car b)) 0) '(#\_ #\%))
                                                  ;; short-fn's $ parameters, gensyms in Janet
                                                  (char=? (string-ref (symbol->string (car b)) 0) #\$))
                                              (set! unused-cands (cons b unused-cands))))
                                new))
                    (when (and top-form (= fn-depth 0) (not top-binding?) (memq kind '(var fn)))
                      (for-each (lambda (b) (hashtable-set! top-locals b top-token)) new))
                    (append new env))]))
  ;; Bindings Janet makes without JANET_SLOT_MUTABLE (def, parameters, defn names): their env
  ;; cells, so (set name v) is rejected with "cannot set constant" as specials.c does.
  (define const-cells (make-weak-eq-hashtable))
  ;; Under the interpreted-fiber switch (see interp-fibers?): env entries of locals that live
  ;; in a jcell, shared with the bytecode interpreter's funcenv slots.
  (define cell-cells (make-weak-eq-hashtable))
  (define (cell! env n)
    (let loop ([e env] [n n]) (when (fx> n 0) (hashtable-set! cell-cells (car e) #t) (loop (cdr e) (fx- n 1))))
    env)
  (define (cell? env s) (let ([e (assq s env)]) (and e (hashtable-ref cell-cells e #f))))
  ;; True while lowering the user code of a program with (setdyn :janetc-interpret-fibers true)
  ;; at its top level: its local vars (and names declared by with-scope-defs) are jcells, so
  ;; native code and fibers that fiber/new runs on the bytecode interpreter share them.
  (define interp-fibers? #f)
  (define interp-wanted #f)
  ;; Runtime eval in a program with the switch on (jinterpret-fibers? is set by its jmain) also
  ;; keeps locals in jcells, so closures it creates can be interpreted with sharing preserved.
  (define (interp-cells?)
    (and (not ct-lowering?)
         (if eval-env (jinterpret-fibers?) (and interp-fibers? (not free-symbol-hook)))))
  (define (const! env n)
    (let loop ([e env] [n n]) (when (fx> n 0) (hashtable-set! const-cells (car e) #t) (loop (cdr e) (fx- n 1))))
    env)
  ;; Under compile with a lints array, new bindings that hide others are reported as Janet's
  ;; compiler does (compile.c janetc_nameslot), all at the strict level.
  (define eval-env #f)
  (define top-binding? #f)
  ;; Under compile with a lints array: the local bindings made (newest first) and those
  ;; referenced, for compile.c's "binding x is unused" strict lint.
  (define unused-cands #f)
  (define used-cells (make-weak-eq-hashtable))
  (define (unused-lints!)
    (let ([lints ($dyn ($kw "macro-lints"))])
      (when (jarray? lints)
        (for-each (lambda (b) (unless (hashtable-ref used-cells b #f)
                                ($array/push lints (vector ($kw "strict") jnil jnil (format "binding ~a is unused" (car b))))))
                  (reverse unused-cands)))))
  (define (shadow-lints! env names)
    (let ([lints ($dyn ($kw "macro-lints"))])
      (when (jarray? lints)
        (let loop ([names names] [env env])
         (unless (null? names)
          (let ([n (car names)])
            (let ([str (symbol->string n)])
              (unless (and (> (string-length str) 0) (char=? (string-ref str 0) #\_))
                (let ([msg (cond [(memq (kind env n) '(var fn))
                                  (if top-binding? "top-level binding ~a is shadowing another top-level binding" "binding ~a is shadowing a binding")]
                                 [(not (jtable? ($get eval-env n))) #f]
                                 [top-binding? "top-level binding ~a is shadowing another top-level binding"]
                                 [else "binding ~a is shadowing a top-level binding"])])
                  (when msg
                    ($array/push lints (vector ($kw "strict") jnil jnil (format msg str)))))))
            (loop (cdr names) (cons (cons n 'var) env))))))))
  ;; Nesting depth of fn bodies; top-level defns (depth 0) are also made visible to macros.
  (define fn-depth 0)
  ;; Scheme variable holding the escape continuation `break` jumps to, or #f.
  (define break-target #f)
  ;; Directory that relative `import` paths resolve against.
  (define current-dir ".")
  ;; True when the program uses macex/macex1: every defmacro it (or the prelude part it uses)
  ;; defines is then also compiled into the program and registered for `dyn` and macex1.
  (define runtime-macros? #f)
  ;; True in the user code of a program that uses runtime eval (see eval-user?): its top-level
  ;; vars then live in the :ref array of their environment entry, as in Janet (specials.c
  ;; varleaf), so eval and dyn see and change the program's own storage. Such a var has kind
  ;; 'ref: its Scheme variable holds the array. ref-vars-wanted is set by lower-program.
  (define ref-vars? #f)
  (define ref-vars-wanted #f)
  ;; Under runtime eval: the source name (compile's source argument, :eval for eval) and the
  ;; innermost enclosing form position, for the :source-map of the entries eval makes
  ;; (specials.c janetc_make_sourcemap).
  (define eval-source jnil)
  (define eval-map '(-1 . -1))
  ;; The position of the form whose body is being lowered: a body form without a position of
  ;; its own is under that one, not under the form before it.
  (define eval-body-map '(-1 . -1))
  ;; Under ref-vars?: the position of the program's top-level form being lowered, for the
  ;; :source-map its entries get as in Janet (specials.c defleaf), with fn-source-file.
  (define user-map #f)

  (define (fail fmt . args) (error 'janetc (apply format fmt args)))

  ;; ---- compile-time evaluation (macros) -------------------------------------
  (define ct-env #f)
  (define macros (make-eq-hashtable))
  ;; Macro function -> its name, so a macro value unquoted into an expansion can be expanded.
  (define macro-values (make-eq-hashtable))
  ;; Procedure value -> Janet names bound to it (builtins, top-level defns, forced top-level
  ;; defs). A value that a macro unquotes into its expansion is emitted as a reference to
  ;; one of these names: generated code is written to a file, so it cannot hold the value.
  ;; Values without a usable name are rebuilt by the program (see embed!).
  (define value-names (make-eq-hashtable))
  ;; Tables, arrays and buffers -> their contents when a macro first read them. One that macros
  ;; have changed since is not what the program's own evaluation of the definition gives.
  (define value-contents (make-weak-eq-hashtable))
  (define (contents-of v)
    (cond [(jarray? v) ($->list v)]
          [(jbuffer? v) (list (jbuffer->string v))]
          [else (let-values ([(ks vs) (hashtable-entries v)]) (append (vector->list ks) (vector->list vs) (list ($table/getproto v))))]))
  (define (container? v) (or (jarray? v) (jtable? v) (jbuffer? v)))
  (define (register-value! v name)
    (unless (or (number? v) (string? v) (boolean? v) (symbol? v) (jkw? v) (eq? v jnil) (vector? v) (pair? v) (null? v) (jstruct? v) (jint? v))
      (when (and (container? v) (not (hashtable-contains? value-contents v)))
        (hashtable-set! value-contents v (contents-of v)))
      (let ([ns (hashtable-ref value-names v '())])
        (unless (memq name ns) (hashtable-set! value-names v (cons name ns))))))
  ;; True while a macro body is lowered: a free symbol naming a macro then means the macro's
  ;; function, which only exists at compile time.
  (define ct-lowering? #f)
  (define (init-ct-env!)
    (set! ct-env (copy-environment (environment '(chezscheme) '(janet runtime)) #t))
    (set! macros (make-eq-hashtable))
    (set! redef? #f)
    (set! redef-names '())
    (set! macro-values (make-eq-hashtable))
    (set! value-names (make-eq-hashtable))
    (set! user-macros (make-weak-eq-hashtable))
    (define-top-level-value 'jmacro-value jmacro-value ct-env)
    (set! value-contents (make-weak-eq-hashtable))
    (set! ct-closures (make-weak-eq-hashtable))
    (set! embedded (make-eq-hashtable))
    (set! embed-cells '())
    (set! embed-vars '())
    (set! varfn-names '())
    (set! varfns-top '())
    (set! varfns-seen '())
    (set! late-names '())
    (set! upscope-depth 0)
    (define-top-level-value '%%macro-ref (lambda (name) (hashtable-ref macros name #f)) ct-env)
    (define-top-level-value '%%register-value! register-value! ct-env)
    (set! ct-functions (make-eq-hashtable))
    (define-top-level-value '%%ct-function ct-function ct-env)
    (define-top-level-value '%%ct-function-set! (lambda (n f) (hashtable-set! ct-functions n f)) ct-env)
    (define-top-level-value '%%ct-dirty! (lambda (n x) (ct-dirty! n x)) ct-env)
    ;; Code run at compile time keeps the trace test (see lower-program).
    (eval '(define-syntax %trace-entry
             (syntax-rules () [(_ f name args) (if (eq? (unbox jtrace-on) 0) (void) (jtrace-call f name args))]))
          ct-env)
    (eval '(define-syntax %fn-source (syntax-rules () [(_ f thunk) f] [(_ f thunk c) f])) ct-env)
    (eval '(define-syntax %activation (syntax-rules () [(_ v c) c])) ct-env)
    (define-top-level-value '%%ct-closure! (lambda (f form captures) (hashtable-set! ct-closures f (cons form captures)) f) ct-env)
    (eval '(define-syntax %ct-fn (syntax-rules () [(_ f form c) (%%ct-closure! f form c)])) ct-env)
    ;; At compile time a top-level var is the plain value ct-define-lazy! defines.
    (eval '(define-syntax %ref-get (syntax-rules () [(_ v) v])) ct-env)
    (eval '(define-syntax %ref-set! (syntax-rules () [(_ v e) (set! v e)])) ct-env)
    (eval '(define-syntax %fn-source-outer (syntax-rules () [(_ v thunk f) f])) ct-env)
    (eval '(define-syntax %fn-src-let (syntax-rules () [(_ v thunk f) f])) ct-env)
    (eval '(define-syntax %bcall
             (syntax-rules () [(_ f name (b ...) (t ...))
                               (let* (b ...) (if (eq? (unbox jtrace-on) 0) (void) (jtrace-call f name (list t ...))) (f t ...))]))
          ct-env)
    ;; Compile-time code records no debug/stack frames.
    (eval '(define-syntax %frame-entry (syntax-rules () [(_ f n t p c u) c])) ct-env)
    (eval '(define-syntax %tf-fn (syntax-rules () [(_ n s self target lam) lam])) ct-env)
    (eval '(define-syntax %at (syntax-rules () [(_ l c e) e])) ct-env)
    (eval '(define-syntax %at0 (syntax-rules () [(_ l c e) e])) ct-env)
    (eval '(define-syntax %try-call (syntax-rules () [(_ l c f again?) (jtry f again?)])) ct-env)
    (eval '(define-syntax %opt-fn
             (syntax-rules () [(_ s ((tr (g ...) (p ...)) ...) lam) (let ([f lam]) (case-lambda [(g ...) tr (f g ... p ...)] ...))]))
          ct-env)
    (eval '(define-syntax %opt-call (syntax-rules () [(_ f (p ...) a ...) (f a ...)])) ct-env)
    (eval '(define-syntax %while (syntax-rules () [(_ l c e) e])) ct-env)
    (eval '(define-syntax %pos (syntax-rules () [(_ l c e) e])) ct-env)
    (eval '(define-syntax %in-module (syntax-rules () [(_ m e) e])) ct-env)
    (eval '(define-syntax %top-tail (syntax-rules () [(_ e) e])) ct-env)
    (eval '(define-syntax %frames-get (syntax-rules () [(_) #f])) ct-env)
    (eval '(define-syntax %frames-set! (syntax-rules () [(_ v) (void)])) ct-env)
    (vector-for-each
      (lambda (name) (guard (c [#t (void)]) (register-value! (ct-eval (rt-name name)) name)))
      (hashtable-keys (builtins))))
  (define (ct-eval expr) (eval expr ct-env))
  (define (define-macro! name fn-form env)
    (let ([m (ct-eval (fluid-let ([ct-lowering? #t]) (lower fn-form env)))])
      (hashtable-set! macros name m)
      (hashtable-set! macro-values m name)
      ;; macex called by a macro expands the program's macros too.
      (when fn-source-marks?
        (hashtable-set! user-macros m #t)
        (when runtime-macros? (jmacro-register! name m)))))
  (define user-macros (make-weak-eq-hashtable))   ; the functions of the program's own macros
  ;; A function is compiled when a macro (or, under runtime eval, evaluated code) first refers
  ;; to it: most of the prelude functions a program links are never called at compile time.
  (define ct-functions (make-eq-hashtable))   ; mangled name -> function, or a box holding its code
  (define (ct-function n)
    (let ([v (hashtable-ref ct-functions n #f)])
      (if (box? v)
          (let ([f (ct-eval (car (unbox v)))])
            (register-value! f (cdr (unbox v)))
            (hashtable-set! ct-functions n f)
            f)
          v)))
  (define (ct-define! name expr)
    (let ([n (mangle name)])
      (hashtable-set! ct-functions n (box (cons expr name)))
      (ct-eval `(define-syntax ,n
                  (identifier-syntax [id (%%ct-function ',n)] [(set! id e) (%%ct-function-set! ',n e)])))))
  ;; A top-level def/var is visible to macros, as in Janet, where each top-level form runs
  ;; before the next is compiled. Its value is computed only when a macro first reads it, so
  ;; side effects of top-level code (I/O, sockets) do not happen at compile time otherwise.
  (define (ct-define-lazy! name expr)
    (let ([v (string->symbol (format "%%ct-~a" name))] [n (mangle name)])
      (guard (c [#t (void)])
        (ct-eval `(begin
                    (define ,v (lambda () (let ([x ,expr]) (%%register-value! x ',name) (set! ,v (lambda () x)) x)))
                    (define-syntax ,n
                      (identifier-syntax [id (,v)] [(set! id e) (let ([x e]) (set! ,v (lambda () x)) (%%ct-dirty! ',name x))])))))))
  ;; Top-level vars a macro assigned while the current form was expanded, as (name . value).
  ;; In Janet that assignment happens before the form runs, so the program replays it there.
  (define ct-dirty '())
  (define (ct-dirty! name x)
    (set! ct-dirty (cons (cons name x) (remp (lambda (p) (eq? (car p) name)) ct-dirty))))
  (define (ct-sync top? env thunk)
    (if (not (and top? (= fn-depth 0)))
        (thunk)
        (ct-sync* env thunk)))
  ;; Assignments made since the last top-level form (its head expansion included) are replayed.
  (define (ct-sync* env thunk)
    (let* ([e (thunk)] [d (reverse ct-dirty)])
      (set! ct-dirty '())
      (let ([sets (filter (lambda (x) x)
                          (map (lambda (p)
                                 (let ([x (cdr p)])
                                   (and (memq (kind env (car p)) '(var ref))
                                        (or (number? x) (string? x) (jkw? x) (boolean? x) (eq? x jnil))
                                        (not (cell? env (car p)))
                                        (if (eq? (kind env (car p)) 'ref)
                                            `(%ref-set! ,(mangle (car p)) ',x)
                                            `(set! ,(mangle (car p)) ',x)))))
                               d))])
        (if (null? sets) e `(begin ,@sets ,e)))))
  ;; Under runtime eval a macro sees its form as (dyn :macro-form), for maclintf.
  (define (call-macro m x)
    (macro-result
      (if free-symbol-hook
          (let* ([k ($kw "macro-form")] [old ($dyn k)])
            (dynamic-wind (lambda () ($setdyn k x))
                          ;; compile.c macroexpand1: an error in a macro is a compile error.
                          (lambda ()
                            (macro-arity-check! m (length (cdr x)))
                            (guard (c [#t (fail "(macro) ~a" (condition-text c))]) (apply m (cdr x))))
                          (lambda () ($setdyn k old))))
          (apply m (cdr x)))))
  (define (macro-arity-check! m n)
    (let ([mask (procedure-arity-mask m)])
      (unless (logbit? n mask)
        (let ([lo (- (integer-length (logand mask (- mask))) 1)])
          (if (< n lo)
              (fail "macro arity mismatch, expected at least ~a, got ~a" lo n)
              (fail "macro arity mismatch, expected at most ~a, got ~a" (- (integer-length mask) 1) n))))))
  ;; Source brackets are immutable vectors (bracket tuples) and source parens lists; a tuple a
  ;; macro builds at run time (`tuple`, `[...]` evaluated) is a mutable vector, which is a paren
  ;; tuple, so it becomes a list (tuple/type :parens is a call, as in Janet).
  (define (macro-result x)
    ;; The copy y keeps a position x has (tuple/setmap, keep-syntax).
    (define (keep y)
      (let ([m ($tuple/sourcemap x)])
        (when (fx>= (vector-ref m 0) 0) ($tuple/setmap y (vector-ref m 0) (vector-ref m 1)))
        y))
    (cond [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0))
           (keep (map macro-result (vector->list x)))]
          [(vector? x) (let ([v (vector-map macro-result x)])
                         (if (for-all eq? (vector->list v) (vector->list x)) x (vector->immutable-vector v)))]
          [(pair? x) (let ([a (macro-result (car x))] [d (macro-result (cdr x))])
                       (if (and (eq? a (car x)) (eq? d (cdr x))) x (if (list? x) (keep (cons a d)) (cons a d))))]
          [else x]))
  (define (macro-form? x env)
    (and (pair? x)
         ;; As compile.c macroexpand1: the head resolves in the environment, so a local
         ;; binding does not hide a macro of the same name.
         ;; Only a symbol names a macro: a macro's function in head position is called.
         ;; Under runtime eval the environment's own entry for the name decides.
         (and (symbol? (car x))
              (let ([e (if (and eval-env (jtable? eval-env)) ($get eval-env (car x)) jnil)])
                (if (and (jtable? e) (not (memq (car x) core-specials)))
                    (let ([m ($get e ($kw "value"))])
                      (and (jtruthy ($get e ($kw "macro"))) (procedure? m) m))
                    (hashtable-ref macros (car x) #f))))))
  ;; Expands macros at the head, and maps private definers (defn- ...) to their public forms.
  (define (expand-macros x env)
    (let ([m (macro-form? x env)])
      (cond ;; boot.janet's varfn (a prelude macro) works on the environment table as it runs. At
            ;; build time the names it may bind are noted for the forms after it (lower-body*).
            [(and m (eq? (car x) 'varfn) (not free-symbol-hook) (not ct-lowering?) (pair? (cdr x)) (symbol? (cadr x)))
             (unless (memq (cadr x) varfns-seen) (set! varfns-seen (cons (cadr x) varfns-seen)))
             (expand-macros (call-macro m x) env)]
            [m (expand-macros (call-macro m x) env)]
            ;; Under runtime eval a private def or var keeps Janet's :private attribute, so its
            ;; environment entry is not exported by import*.
            [(and eval-env (pair? x) (memq (car x) '(def- var-)) (pair? (cdr x)) (pair? (cddr x)))
             (cons* (if (eq? (car x) 'def-) 'def 'var) (cadr x) ($kw "private") (cddr x))]
            [(and (pair? x) (assq (car x) '((def- . def) (var- . var) (defn- . defn) (defmacro- . defmacro))))
             => (lambda (p) (cons (cdr p) (cdr x)))]
            [else x])))
  ;; Names varfn forms seen so far may bind when they run, and those among them that no static
  ;; binding covers: a later top-level form resolves such a name in the environment, as Janet
  ;; does when it compiles that form.
  (define varfns-seen '())
  (define varfns-top '())
  (define late-names '())
  ;; Names bound by varfn anywhere in the program: its top-level vars among them live in their
  ;; environment entries, which varfn rebinds (see ref-vars?).
  (define varfn-names '())
  (define (note-varfns! forms)
    (let scan ([x forms])
      (cond [(pair? x)
             (when (and (eq? (car x) 'varfn) (pair? (cdr x)) (symbol? (cadr x)) (not (memq (cadr x) varfn-names)))
               (set! varfn-names (cons (cadr x) varfn-names)))
             (scan (car x)) (scan (cdr x))]
            [(vector? x) (vector-for-each scan x)])))
  (define (ref-var-names? names)
    (or ref-vars? (exists (lambda (n) (memq n varfn-names)) names)))

  ;; ---- values embedded in code ---------------------------------------------------
  ;; Code may hold any value, put there by a macro or by the caller of eval or compile: Janet's
  ;; compiler makes it a constant, the same object each time it is evaluated. Code that runs in
  ;; this process (runtime eval, macro bodies) quotes the value itself. A program being built
  ;; is written to a file, so there the value becomes a reference: to a builtin, to the
  ;; top-level definition that made it, or to a program-level variable, set before the
  ;; top-level form being lowered to a copy built from the compile-time value (embed!).
  (define (in-process?) (or free-symbol-hook ct-lowering?))
  (define (value-ref v env)
    (cond [(in-process?) `',v]
          [(value-name v env)
           => (lambda (n)
                (cond [(not (bound? env n)) (rt-name n)]
                      ;; A local of that name hides it here, but not before the top-level form.
                      [(eq? (assq n env) (assq n embed-env)) (lower n env)]
                      [else (embed! v (lambda (var) `((set! ,var ,(lower n embed-env)))))]))]
          [(macro-value-name v) => (lambda (m) `(jmacro-value ',m))]
          [(hashtable-ref embedded v #f)]
          [(container? v) (embed-container! v)]
          [(hashtable-ref ct-closures v #f) => (lambda (rec) (embed! v (lambda (var) (closure-code var rec))))]
          [else (embed-marshalled! v)]))
  ;; A name whose value in the program is v: a builtin's, or a top-level binding's.
  (define (value-name v env)
    (and (or (not (container? v))
             (let ([c (hashtable-ref value-contents v #f)])
               (and c (let ([d (contents-of v)]) (and (= (length c) (length d)) (for-all eqv? c d))))))
         (find (lambda (n)
                 (cond [(bound? embed-env n) (or (procedure? v) (hashtable-ref const-cells (assq n embed-env) #f))]
                       [else (and (not (bound? env n)) (hashtable-ref (builtins) n #f))]))
               (hashtable-ref value-names v '()))))
  ;; The core macro whose function v is, if any: the program gets boot.janet's (jmacro-value).
  (define (macro-value-name v)
    (or (jboot-macro-name v)
        (let ([m (hashtable-ref macro-values v #f)])
          (and m (not (hashtable-ref user-macros v #f)) m))))
  (define embedded (make-eq-hashtable))   ; value -> its variable in the program
  (define embed-vars '())                 ; every such variable, for lower-program to declare
  (define embed-cells '())                ; ((activation . name) . variable) of captured vars
  (define embed-env '())                  ; the bindings before the top-level form being lowered
  (define embed-code '())                 ; the statements to run before it, reversed
  (define (embed-var!)
    (let ([v (temp "e")]) (set! embed-vars (cons v embed-vars)) v))
  ;; Gives v a variable, set by the statements (code var); macros see the value itself.
  (define (embed! v code)
    (let ([var (embed-var!)])
      (hashtable-set! embedded v var)
      (define-top-level-value var v ct-env)
      (let* ([later '()]
             [stmts (fluid-let ([embed-open (cons (cons v (lambda (stmt) (set! later (cons stmt later)))) embed-open)]) (code var))])
        (set! embed-code (append later (reverse stmts) embed-code)))
      var))
  ;; The closures being embedded, each with a procedure that adds a statement to run once it
  ;; is made: one that refers to itself gets its own value that way.
  (define embed-open '())
  ;; Filled after it is made, so it may contain itself.
  (define (embed-container! v)
    (embed! v
      (lambda (var)
        (define (q x) (quote-data x embed-env #f))
        (cond [(jbuffer? v) `((set! ,var ($make-buffer ,(jbuffer->string v))))]
              [(jarray? v)
               (set! embed-code (cons `(set! ,var ($make-array)) embed-code))
               (map (lambda (x) `($array/push ,var ,(q x))) ($->list v))]
              [else
               (set! embed-code (cons `(set! ,var ($make-table)) embed-code))
               (append (let loop ([kvs (sorted-kvs v)])
                         (if (null? kvs) '()
                             (let ([k (q (car kvs))]) (cons `($put ,var ,k ,(q (cadr kvs))) (loop (cddr kvs))))))
                       (let ([p ($table/getproto v)])
                         (if (eq? p jnil) '() `(($table/setproto ,var ,(q p))))))]))))
  ;; A closure made at compile time: its source form, compiled where the program's top-level
  ;; names are visible, over the values its variables had then. A var is a cell, shared with
  ;; the other closures of the same activation.
  (define (closure-code var rec)
    (define kinds '())
    (define binds
      (map (lambda (c)
             (let* ([name (vector-ref c 0)] [value (vector-ref c 1)] [token (vector-ref c 2)]
                    [open (and (procedure? value) (assq value embed-open))])
               (define (new-cell! x)
                 (let ([cell (embed-var!)])
                   (set! embed-code (cons `(set! ,cell ($make-array ,x)) embed-code))
                   cell))
               (define (fill! cell)
                 (when open ((cdr open) `($put ,cell 0 ,(hashtable-ref embedded value #f))))
                 cell)
               (define (code) (if open '(void) (quote-data value embed-env #f)))
               (set! kinds (cons (cons name (if (or token open) 'ref 'const)) kinds))
               (list (mangle name)
                     (cond [(not token) (if open (fill! (new-cell! '(void))) (code))]
                           [(find (lambda (e) (and (eq? (caar e) token) (eq? (cdar e) name))) embed-cells) => cdr]
                           [else (let ([cell (new-cell! (code))])
                                   (set! embed-cells (cons (cons (cons token name) cell) embed-cells))
                                   (fill! cell))]))))
           (filter (lambda (c) (mentions? (car rec) (vector-ref c 0))) ((cdr rec)))))
    (let* ([env (fold-right (lambda (k e)
                              (if (eq? (cdr k) 'const) (const! (extend e (list (car k))) 1) (extend e (list (car k)) 'ref)))
                            embed-env kinds)]
           [code (fluid-let ([fn-depth 0] [break-target #f] [defn-self #f] [short-fn-body? #f])
                   (lower-fn (car rec) env))])
      `((set! ,var (let ,binds ,code)))))
  (define (mentions? form name)
    (let m ([x form])
      (cond [(symbol? x) (eq? x name)]
            [(pair? x) (or (m (car x)) (m (cdr x)))]
            [(vector? x) (exists m (vector->list x))]
            [(jarray? x) (exists m ($->list x))]
            [(hashtable? x) (exists m (sorted-kvs x))]
            [else #f])))
  ;; Other values (pegs, random generators, channels, ...) go through marshal.
  (define (embed-marshalled! v)
    (let ([s (guard (c [#t (fail "cannot embed ~a in compiled code: ~a" ($describe v) (condition-text c))])
               (when (or (procedure? v) (eq? ($type v) ($kw "fiber")))
                 (fail "it was made at compile time and has no source form"))
               (jbuffer->string ($marshal v)))])
      (embed! v (lambda (var) `((set! ,var ($unmarshal ,s)))))))
  ;; The variables of the enclosing functions a function made at compile time can refer to: for
  ;; each #(name value token), token identifying the activation of a var that may be set.
  (define (ct-captures env)
    (let loop ([e env] [seen '()] [acc '()])
      (cond [(or (null? e) (not (assq fn-frame-key e))) `(lambda () (list ,@(reverse acc)))]
            [(or (eq? (caar e) fn-frame-key) (memq (caar e) seen) (not (memq (cdar e) '(var fn)))) (loop (cdr e) seen acc)]
            [else
             (let ([n (caar e)] [act (cadr (cdr (assq fn-frame-key e)))])
               (loop (cdr e) (cons n seen)
                     (cons `(vector ',n ,(mangle n) ,(if (hashtable-ref const-cells (car e) #f) #f act)) acc)))])))
  ;; Drops the marks lower-fn leaves for functions made at compile time.
  (define (strip-ct-fns e)
    (cond [(not (pair? e)) e]
          [(eq? (car e) 'quote) e]
          [(eq? (car e) '%ct-fn) (strip-ct-fns (cadr e))]
          [else (let ([a (strip-ct-fns (car e))] [d (strip-ct-fns (cdr e))])
                  (if (and (eq? a (car e)) (eq? d (cdr e))) e (cons a d)))]))
  (define ct-closures (make-weak-eq-hashtable))   ; closure -> (form . captures thunk)

  ;; ---- literals & quotation -----------------------------------------------------
  (define (kw-ref k) `($kw ,(jkw-name k)))
  (define (simple? e)
    (or (not (pair? e)) (memq (car e) '(quote $kw void lambda))))
  (define (bind-temps args)
    (let ([ts (map (lambda (a) (if (simple? a) a (temp "a"))) args)])
      (values ts (filter (lambda (b) b) (map (lambda (t a) (and (not (eq? t a)) (list t a))) ts args)))))
  ;; Evaluate `args` left to right, then build the call.
  (define (ordered head args)
    (if (<= (length (remp simple? args)) 1)
        `(,head ,@args)
        (let-values ([(ts binds) (bind-temps args)])
          `(let* ,binds (,head ,@ts)))))
  ;; Struct/table entries in a stable order, so generated code does not depend on hashing.
  (define (sorted-kvs h)
    (let-values ([(ks vs) (hashtable-entries h)])
      (apply append
             (map (lambda (p) (list (car p) (cdr p)))
                  (list-sort (lambda (a b) (string<? ($describe (car a)) ($describe (car b))))
                             (map cons (vector->list ks) (vector->list vs)))))))

  ;; `level` counts the quasiquotes nested inside the one being lowered (specials.c quasiquote):
  ;; only an unquote at level 0 is evaluated; deeper ones stay data, one level shallower.
  (define (quote-data x env quasi?)
   (if (and (in-process?) (not quasi?))
    `',(quoted-value x)
    (let qd ([x x] [level 0])
      (define (q x) (qd x level))
      ;; Inside a quasiquote ,;x splices x into the enclosing sequence; ;x alone is data.
      (define (splice-of i)
        (and quasi? (= level 0) (pair? i)
             (eq? (car i) 'unquote) (pair? (cdr i)) (pair? (cadr i)) (eq? (caadr i) 'splice)
             (cadadr i)))
      (define (seq items)
        (if (exists splice-of items)
            `(append ,@(map (lambda (i) (let ([e (splice-of i)])
                                          (if e `($->list ,(lower e env)) `(list ,(q i)))))
                            items))
            `(list ,@(map q items))))
      ;; A quoted tuple keeps the reader's source position (tuple/sourcemap), as in Janet.
      (define (keep-map x e)
        (let ([m (if quasi? '#(-1 -1) ($tuple/sourcemap x))])
          (if (eqv? (vector-ref m 0) -1) e `($tuple/setmap ,e ,(vector-ref m 0) ,(vector-ref m 1)))))
      (cond
        [(and quasi? (pair? x) (eq? (car x) 'unquote) (pair? (cdr x)))
         (if (= level 0) (lower (cadr x) env) `(list 'unquote ,(qd (cadr x) (- level 1)) ,@(map q (cddr x))))]
        [(and quasi? (pair? x) (eq? (car x) 'quasiquote) (pair? (cdr x)))
         `(list 'quasiquote ,@(map (lambda (i) (qd i (+ level 1))) (cdr x)))]
        [(null? x) ''#()]
        [(list? x) (keep-map x (seq x))]
        ;; A tuple made when a macro ran (see macro-result).
        [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0)) (seq (vector->list x))]
        ;; A quoted array, table or buffer is one object, the same each time it is evaluated.
        [(and (container? x) (not quasi?) (not source-form?)) (value-ref x env)]
        ;; A quoted [...] keeps its brackets; see bracket-tuple? in the runtime.
        [(vector? x) (keep-map x `(apply $tuple/brackets ,(seq (vector->list x))))]
        [(jarray? x) `(list->jarray ,(seq ($->list x)))]
        [(hashtable? x) `(apply ,(if (jtable? x) '$make-table '$make-struct) ,(seq (sorted-kvs x)))]
        [(jbuffer? x) `($make-buffer ,(jbuffer->string x))]
        [(jint? x) `(make-jint ',(jint-kind x) ,(jint-v x))]
        [(symbol? x) `',x]
        [(jkw? x) (kw-ref x)]
        [(eq? x jnil) '(void)]
        [(or (number? x) (string? x) (boolean? x)) x]
        [else (value-ref x env)]))))
  ;; True while a function's source form is written into the program (lower-fn), for disasm
  ;; and marshal: that is a copy, whose arrays and tables are never evaluated as such.
  (define source-form? #f)
  (define (source-data x env) (fluid-let ([source-form? #t]) (quote-data x env #f)))
  ;; The value of a quoted form in this process: the form itself, except that () and [] are
  ;; the tuples a program has for them.
  (define (quoted-value x)
    (cond [(null? x) '#()]
          [(pair? x)
           (let ([l (map quoted-value x)])
             (if (for-all eq? l x) x
                 (let ([m ($tuple/sourcemap x)])
                   (if (eqv? (vector-ref m 0) -1) l ($tuple/setmap l (vector-ref m 0) (vector-ref m 1))))))]
          [(and (vector? x) (mutable-vector? x)) x]
          [(vector? x) (if (fx= (vector-length x) 0) ($tuple/brackets)
                           (let ([v (vector-map quoted-value x)])
                             (if (for-all eq? (vector->list v) (vector->list x)) x
                                 (let ([m ($tuple/sourcemap x)] [v (vector->immutable-vector v)])
                                   (if (eqv? (vector-ref m 0) -1) v ($tuple/setmap v (vector-ref m 0) (vector-ref m 1)))))))]
          [else x]))

  ;; ---- binding patterns ------------------------------------------------------------
  ;; Returns let* bindings that destructure the value of `expr` into `pat`, plus the names bound.
  (define (destructure pat expr env)
    (cond
      [(symbol? pat) (values (list (list (mangle pat) expr)) (list pat))]
      ;; A paren tuple destructures like a bracket tuple.
      [(and (pair? pat) (list? pat)) (destructure (list->vector pat) expr env)]
      [(vector? pat)
       (let ([t (temp "d")])
         (let loop ([ps (vector->list pat)] [i 0] [binds (list (list t expr))] [names '()])
           (cond
             [(null? ps) (values (reverse binds) names)]
             [(eq? (car ps) '&)
              (let-values ([(bs ns) (destructure (cadr ps) `($slice-from ,t ,i) env)])
                (values (append (reverse binds) bs) (append ns names)))]
             [else
              (let-values ([(bs ns) (destructure (car ps) `($getindex ,t ,i) env)])
                (loop (cdr ps) (+ i 1) (append (reverse bs) binds) (append ns names)))])))]
      [(jstruct? pat)
       (let ([t (temp "d")])
         (let loop ([kv (sorted-kvs pat)] [binds (list (list t expr))] [names '()])
           (if (null? kv)
               (values (reverse binds) names)
               (let-values ([(bs ns) (destructure (cadr kv) `($get ,t ,(lower (car kv) env)) env)])
                 (loop (cddr kv) (append (reverse bs) binds) (append ns names))))))]
      [else (fail "unexpected type in destructuring, got ~a" ($string/format "%v" pat))]))

  ;; ---- break ----------------------------------------------------------------------------
  (define loop-heads '(while for forv forever each eachk eachp repeat loop seq catseq tabseq generate))
  ;; Macros whose body is a function, from which its break returns.
  (define fn-body-heads '(coro ev/spawn ev/do-thread ev/spawn-thread fiber-fn defer edefer with when-with
                          with-dyns with-vars with-env protect prompt label))
  ;; Does `forms` break out of the construct being lowered? Nested functions and loops own their breaks.
  (define (contains-break? forms)
    (let scan ([x forms])
      (cond [(and (pair? x) (eq? (car x) 'break)) #t]
            [(and (pair? x) (memq (car x) `(fn short-fn defn defn- defmacro quote quasiquote ,@loop-heads ,@fn-body-heads))) #f]
            [(pair? x) (or (scan (car x)) (scan (cdr x)))]
            [(vector? x) (exists scan (vector->list x))]
            [else #f])))
  ;; Lower via `thunk`, wrapped in an escape continuation if `forms` use break.
  (define (with-break forms thunk)
    (if (contains-break? forms)
        (let ([b (temp "break")])
          `(call/1cc (lambda (,b) ,(fluid-let ([break-target b]) (thunk)))))
        (thunk)))

  ;; ---- functions -------------------------------------------------------------------
  ;; (fn name? [params] body...) with patterns, &opt, & rest, &keys pattern and &named names.
  ;; True while the program's own forms (not the prelude) are lowered by lower-program.
  (define fn-source-marks? #f)
  ;; A top-level function of the program is lowered as (%fn-source f thunk), the thunk giving
  ;; its source form and file; lower-program keeps that as (jfn-source! f thunk) when the
  ;; program uses disasm, so disasm can compile it with Janet's compiler, and drops it otherwise.
  (define fn-source-file jnil)
  ;; The form whose special is being lowered: (fn ...) keeps its source position through it.
  (define last-special-form #f)
  ;; The source form of the top-level function being lowered, while its nested functions are:
  ;; a nested (fn ...) found in it records the path to itself, so disasm compiles the
  ;; top-level form and takes the nested function's funcdef from it.
  (define fn-source-outer #f)
  ;; marshal of closures over locals of a top-level do/let: the top-level form being lowered
  ;; (lower-body*), a token naming its one activation, and the env entries of the locals it
  ;; binds outside any function (extend). A function that sees such locals is compiled, for
  ;; marshal, as part of (fn [] top-form), so its funcdef and environment layout are Janet's.
  (define top-form #f)
  (define top-token #f)
  (define top-counter 0)
  (define top-locals (make-weak-eq-hashtable))
  (define (sees-top-locals? env)
    (exists (lambda (b) (hashtable-ref top-locals b #f)) env))
  (define (form-path root x)
    (let search ([r root])
      (cond [(and (pair? r) (eq? (cdr r) (cdr x))) '()]   ; (fn ...) is re-consed onto its arguments
            [(pair? r) (let loop ([l r] [i 0])
                         (cond [(not (pair? l)) #f]
                               ;; a defn's (fn ...) is made from the tail after its name (defn->fn)
                               [(and (fx> i 0) (eq? (cdr l) (cdr x))) (list (list 'tail i))]
                               [(search (car l)) => (lambda (p) (cons i p))]
                               [else (loop (cdr l) (+ i 1))]))]
            [(vector? r) (let loop ([i 0])
                           (cond [(= i (vector-length r)) #f]
                                 [(search (vector-ref r i)) => (lambda (p) (cons i p))]
                                 [else (loop (+ i 1))]))]
            [else #f])))
  ;; debug/stack positions: the latest source position (line . column) of a program form seen
  ;; by lower-list, and the position of the function form being lowered, used by %frame-entry.
  (define last-pos #f)
  (define fn-pos #f)
  (define (form-pos x)
    (and fn-source-marks? (not ct-lowering?) (pair? x)
         (let ([m (guard (c [#t '#(-1 -1)]) ($tuple/sourcemap x))])
           (and (fx> (vector-ref m 0) 0) (cons (vector-ref m 0) (vector-ref m 1))))))
  ;; lower-fn* with the function form's position bound for its %frame-entry.
  (define (lower-fn/pos form env)
    (fluid-let ([fn-pos (or (form-pos form)
                            (and (pair? last-special-form) (eq? (cdr last-special-form) (cdr form))
                                 (form-pos last-special-form))
                            (and fn-source-marks? (not ct-lowering?) (or cur-map last-pos)))])
      (lower-fn* form env)))
  (define (lower-fn form env)
    (let ([code (lower-fn/source form env)])
      ;; A function made while the program is built may end up in its code (see closure-code).
      (if (and (not free-symbol-hook) (or ct-lowering? (> fn-depth 0)))
          `(%ct-fn ,code ',(if (and defn-self (not (symbol? (cadr form)))) `(fn ,defn-self ,@(cdr form)) form) ,(ct-captures env))
          code)))
  (define (lower-fn/source form env)
    (cond
      [(and fn-source-marks? (= fn-depth 0) (not ct-lowering?) top-form (sees-top-locals? env)
            (let* ([root `(fn [] ,top-form)]
                   [path (form-path root form)]
                   [src (and path (if free-symbol-hook
                                      (list 'quote root)
                                      (guard (c [#t #f]) (source-data root env))))])
              (and src (list root path src))))
       => (lambda (r)
            (let ([code (fluid-let ([fn-source-outer (car r)]) (lower-fn/pos form env))])
              `(%fn-src-let %fn-src (lambda () (cons ,(caddr r) ,fn-source-file))
                 (%fn-source ,code
                             (lambda () (let ([s (%fn-src)]) (cons (car s) (vector (cdr s) ',(cadr r)))))
                             ,(captures-getter env code)))))]
      [(and fn-source-marks? (= fn-depth 0) (not ct-lowering?) (or (not free-symbol-hook) eval-sources?))
       (let* ([sform (cond [(and defn-self (not (symbol? (cadr form))))
                            `(fn ,defn-self ,@(cdr form))]
                           [(and (pair? last-special-form) (eq? (cdr last-special-form) (cdr form)))
                            last-special-form]
                           [else form])]
              [src (if free-symbol-hook (list (quote quote) sform) (guard (c [#t #f]) (source-data sform env)))]
              [code (fluid-let ([fn-source-outer (and src sform)]) (lower-fn/pos form env))])
         (if src
             `(%fn-source-outer %fn-src (lambda () (cons ,src ,fn-source-file)) ,code)
             code))]
      [(and fn-source-outer (> fn-depth 0) (not ct-lowering?) (form-path fn-source-outer form))
       => (lambda (path)
            (let ([code (lower-fn/pos form env)])
              `(%fn-source ,code
                           (lambda () (let ([s (%fn-src)]) (cons (car s) (vector (cdr s) ',path))))
                           ,(captures-getter env code))))]
      [else (lower-fn/pos form env)]))
;; marshal of a nested closure: the enclosing Janet locals its code refers to, each as
  ;; #(name value token), token being the activation of the function that owns the binding
  ;; (see build-lambda), so marshal can fill the closure's funcenvs by name.
  ;; Every visible local is captured, not only those `code` uses: closures of one activation
  ;; share one funcenv, which must hold the slots any of them reads (marsh.c marshals the
  ;; whole environment). Locals of a top-level do/let carry that form's token.
  (define (captures-getter env code)
    (let loop ([e env] [seen '()] [acc '()])
      (cond [(null? e) `(lambda () (list ,@(reverse acc)))]
            [(eq? (caar e) fn-frame-key) (loop (cdr e) seen acc)]
            [(memq (caar e) seen) (loop (cdr e) seen acc)]
            [else
             (let* ([n (caar e)] [owner (assq fn-frame-key (cdr e))]
                    [tok (cond [(not (memq (cdar e) '(var fn))) #f]
                               [owner (cadr (cdr owner))]
                               [(hashtable-ref top-locals (car e) #f) => (lambda (t) `',t)]
                               [else #f])])
               (loop (cdr e) (cons n seen)
                     (if tok (cons `(vector ',n ,(mangle n) ,tok) acc) acc)))])))
  (define (lower-fn* form env)
    ;; specials.c: a keyword name names the function but binds no self-reference.
    (let* ([named (and (symbol? (cadr form)) (cadr form))]
           [kw-named (and (jkw? (cadr form)) (pair? (cddr form)))]
           [params (if (or named kw-named) (caddr form) (cadr form))]
           [body (if (or named kw-named) (cdddr form) (cddr form))])
      (unless (or (vector? params) (pair? params)) (fail "expected function parameters"))
      (let loop ([ps (tuple-items params)] [req '()] [opt '()] [mode 'req])
        (define (done rest)
          (build-lambda (and kw-named (jkw-name (cadr form))) named (reverse req) (reverse opt) rest body env))
        (cond
          [(null? ps) (done #f)]
          [(eq? (car ps) '&opt) (loop (cdr ps) req opt 'opt)]
          ;; A bare trailing & accepts and ignores extra arguments.
          [(eq? (car ps) '&) (done (cons 'tuple (if (pair? (cdr ps)) (cadr ps) (jgensym))))]
          [(eq? (car ps) '&keys) (done (cons 'keys (cadr ps)))]
          [(eq? (car ps) '&named) (done (cons 'named (cdr ps)))]
          [(eq? mode 'opt) (loop (cdr ps) req (cons (car ps) opt) mode)]
          [else (loop (cdr ps) (cons (car ps) req) opt mode)]))))

  ;; Name of the defn whose function lower-fn is building (defn->fn drops it), for tracing.
  (define defn-self #f)
  ;; &keys/&named arguments: an odd trailing key is dropped (fiber.c make_struct_n).
  (define (key-struct more)
    `(apply $make-struct (let ([m ,more]) (if (fxodd? (length m)) (list-head m (fx- (length m) 1)) m))))
  ;; Janet locals (not top-level bindings) visible in env whose Scheme variable code mentions.
  (define (frame-locals env code)
    (let ([used (make-eq-hashtable)])
      (let scan ([x code])
        (cond [(symbol? x) (hashtable-set! used x #t)]
              [(and (pair? x) (eq? (car x) '%ct-fn)) (scan (cadr x))]
              [(pair? x) (unless (eq? (car x) 'quote) (scan (car x)) (scan (cdr x)))]))
      (let loop ([e env] [seen '()] [acc '()])
        (cond [(null? e) (reverse acc)]
              [(eq? (caar e) fn-frame-key) (loop (cdr e) seen acc)]
              [(memq (caar e) seen) (loop (cdr e) seen acc)]
              [else
               (let ([n (caar e)])
                 (loop (cdr e) (cons n seen)
                       (if (and (eq? (cdar e) 'var) (assq fn-frame-key (cdr e))
                                (hashtable-ref used (mangle n) #f))
                           (cons n acc)
                           acc)))]))))
  ;; A module's top-level names are lowered with the import's prefix, or as "file private
  ;; name"; its functions still print under the names the module gives them.
  (define module-prefixes '())
  (define (print-name sym) (jfn-plain-name (symbol->string sym)))
  ;; keyword-name: the name a keyword gives, or #f.
  (define (build-lambda keyword-name named req opt rest body env)
    (let* ([self (or named defn-self)]
[req-vars (map (lambda (p) (if (symbol? p) (mangle p) (temp "p"))) req)]
           ;; &opt without a rest parameter: exact arities (a case-lambda below), so too many
           ;; arguments fail as vm.c does, in every call path. With a rest parameter, the
           ;; optional parameters are taken from the rest list.
           [exact-opt? (and (pair? opt) (not rest))]
           [opt-vars (if exact-opt? (map (lambda (p) (if (symbol? p) (mangle p) (temp "p"))) opt) '())]
           ;; The temp is drawn either way, so the other temps' names stay as before.
           [more (let ([t (and (or (pair? opt) rest) (temp "rest"))]) (and (not exact-opt?) t))]
           [binds '()] [names '()])
      (define (bind! pat expr)
        (let-values ([(bs ns) (destructure pat expr env)])
          (set! binds (append binds bs))
          (set! names (append ns names))))
      (for-each (lambda (p v) (if (symbol? p) (set! names (cons p names)) (bind! p v))) req req-vars)
      (if exact-opt?
          (for-each (lambda (p v) (if (symbol? p) (set! names (cons p names)) (bind! p v))) opt opt-vars)
          (for-each (lambda (p)
                      (bind! p `(if (pair? ,more) (car ,more) (void)))
                      (set! binds (append binds `((,more (if (pair? ,more) (cdr ,more) ,more))))))
                    opt))
      (when rest
        (case (car rest)
          [(tuple) (bind! (cdr rest) `(list->vector ,more))]
          [(keys) (bind! (cdr rest) (key-struct more))]
          [(named) (let ([s (temp "named")])
                     (set! binds (append binds `((,s ,(key-struct more)))))
                     (for-each (lambda (n) (bind! n `($get ,s ($kw ,(symbol->string n))))) (cdr rest)))]))
      ;; The function's own name is never linted as shadowing (specials.c, NO_SHADOWCHECK).
      (let* ([pos fn-pos]
             ;; Named by depth (no temp, so other programs' code is unchanged); the enclosing
             ;; functions of a closure are at distinct depths, so none shadows another's.
             [act (string->symbol (format "%act~a" fn-depth))]
             [frame (list '() act)]
             [env (cons (cons fn-frame-key frame) env)]
             [env (let ([env (const! (extend env names) (length names))]) (fluid-let ([eval-env #f]) (const! (extend env (if named (list named) '()) 'fn) (if named 1 0))))]
             [code (fluid-let ([fn-depth (+ fn-depth 1)] [break-target #f] [defn-self #f])
                     (with-break body (lambda () (lower-body body env))))]
             ;; trace (corelib.c): a named function reports its calls while it is traced. The
             ;; name must still mean the function itself, not a parameter that shadows it.
             ;; debug/stack: the frame records the parameters and the enclosing locals the body
             ;; refers to (lower-program drops %frame-entry unless the program uses debug/stack).
             [code `(%frame-entry ,(and self (not (memq self names)) (mangle self))
                                  ,(and self (symbol->string self))
                                  (lambda () (list ,@(map (lambda (n) `(cons ',n ,(if (cell? env n) `(jcell-ref ,(mangle n)) (mangle n)))) (frame-locals env code))))
                                  ,(and pos (list (car pos) (cdr pos) (and (string? fn-source-file) fn-source-file)))
                                  ,code
                                  ;; the program's source file, for stack traces (#f in the prelude)
                                  ,(and fn-source-marks? (not ct-lowering?) (string? fn-source-file) fn-source-file))]
             [code (if (null? binds) code `(let* ,binds ,code))]
             [traced? (and self (not (memq self names)))]
             [trace (lambda (args) `(%trace-entry ,(mangle self) ,(symbol->string self) ,args))]
             ;; With exact &opt arities each clause traces the arguments it was given.
             [code (if (and traced? (not exact-opt?))
                       `(begin ,(trace (if more `(cons* ,@req-vars ,more) `(list ,@req-vars))) ,code)
                       code)]
             ;; marshal: a fresh token per call (%activation), so closures made by one call share
             ;; one funcenv.
             [envs (length (car frame))]
             ;; What the function prints as: its name, even where a parameter hides it, or the
             ;; keyword of (fn :name ...).
             [label (or keyword-name (and self (print-name self)))]
             [envs-nm (and (fx> envs 0) (string->symbol (if label (format "%janet-envs-~a:~a" envs label) (format "%janet-envs-~a" envs))))]
             ;; S, the closure's own binding: the entry test of uncaught-error frames (%tf-fn,
             ;; lower-program) compares it with the callee a tail call names. A defn's function
             ;; is the letrec* binding of its name; an anonymous one is bound here.
             [self-ok? (and self (not (memq self names)))]
             [S (cond [self-ok? (mangle self)] [envs-nm envs-nm] [label (string->symbol (string-append "$::" label))]
                      [else (string->symbol (format "%jself~a" fn-depth))])]
             [fn-name label]
             [fn-src (and fn-source-marks? (not ct-lowering?) (string? fn-source-file) fn-source-file)]
             [body-lam (if exact-opt?
                           `(%tf-fn ,fn-name ,fn-src ,S %opt-body (lambda ,(append req-vars opt-vars) (%activation ,act ,code)))
                           `(%tf-fn ,fn-name ,fn-src ,S ,S (lambda ,(if more (append req-vars more) req-vars) (%activation ,act ,code))))]
             ;; [a &opt b c]: a case-lambda whose clauses for fewer arguments call the full one
             ;; with nils (%opt-fn, lower-program). Chez names it after the binding it is in, as
             ;; it would the lambda.
             [inner (if exact-opt?
                        (let ([all (append req-vars opt-vars)] [n (length req-vars)])
                          `(%opt-fn ,S
                                    ,(map (lambda (k)
                                            (let ([given (list-head all (+ n k))])
                                              `(,(if traced? (trace `(list ,@given)) '(void)) ,given ,(make-list (- (length opt-vars) k) '(void)))))
                                          (iota (+ (length opt-vars) 1)))
                                    ,body-lam))
                        body-lam)]
             ;; Chez names the lambda %janet-envs-N:label, from which marshal reads the env count.
             [inner (cond [self-ok? (if envs-nm `(let ([,envs-nm ,inner]) ,envs-nm) inner)]
                          [else `(letrec ([,S ,inner]) ,S)])])
        (let ([f (if named `(letrec ([,(mangle named) ,inner]) ,(mangle named)) inner)])
          (if (and rest (memq (car rest) '(keys named)))
              `(jkeys-fn! ,(named-code (if (and self-ok? (not named)) `(let ([,S ,f]) ,S) f) label) ,(+ (length req) (length opt))
                          ,(and (eq? (car rest) 'named) `(list ,@(map (lambda (n) `($kw ,(symbol->string n))) (cdr rest)))))
              (named-code f label))))))
  ;; Chez's interpreter, which runs evaluated code, does not keep the names of functions.
  (define (named-code f label)
    (if (and label free-symbol-hook) `(jfn-named! ,f ,label) f))

  ;; |(+ $ 1): parameters are $, $N (N up to 9999, as boot.janet's max-shortfn-params) and $& (rest).
  (define (lower-short-fn body env)
    (let ([max-idx -1] [rest? #f])
      (let scan ([x body])
        (cond [(pair? x) (scan (car x)) (scan (cdr x))]
              [(vector? x) (vector-for-each scan x)]
              [(eq? x '$) (set! max-idx (max max-idx 0))]
              [(eq? x '$&) (set! rest? #t)]
              [(symbol? x) (let ([s (symbol->string x)])
                             (when (and (> (string-length s) 1) (char=? (string-ref s 0) #\$)
                                        (for-all char-numeric? (cdr (string->list s))))
                               (let ([k (string->number (substring s 1 (string-length s)))])
                                 (when (> k 9999) (error 'short-fn (format "too many short-fn parameters (~a)" s)))
                                 (set! max-idx (max max-idx k)))))]))
      (let* ([ps (map (lambda (i) (string->symbol (format "$~a" i))) (iota (+ max-idx 1)))]
             [params (list->vector (append ps (if rest? '(& $&) '())))]
             [alias (if (> max-idx -1) `((def $ $0)) '())])
        (fluid-let ([short-fn-body? #t]) (lower-fn `(fn ,($kw "short-fn") ,params ,@alias ,body) env)))))
  ;; short-fn macro-expands its whole body first (boot.janet macex), set targets included, so
  ;; there a target like (-- x) becomes (set x ...), a 3-element l-value that set rejects.
  (define short-fn-body? #f)

  ;; ---- modules -------------------------------------------------------------------------
  ;; (import ./path :as name | :prefix "p/") and (use ./path) splice the module's forms in place.
  ;; Its top-level names are renamed to prefix+name throughout the module, references and
  ;; macro templates included; the renaming is consistent, so local shadowing stays correct.
  (define imported (make-hashtable string-hash string=?))
  (define (path-string p) (if (symbol? p) (symbol->string p) p))
  ;; ./x and ../x resolve against the importing file's directory, /x is absolute, and a bare
  ;; name is searched in JANET_PATH (Janet's syspath; ':' or ';' separated), then Janet's
  ;; default syspath, then the importing file's directory. Each candidate is tried as
  ;; x.janet and x/init.janet.
  (define (with-ext p) (if (string=? (path-extension p) "janet") p (string-append p ".janet")))
  (define (module-candidates base p)
    (list (string-append base "/" (with-ext p)) (string-append base "/" p "/init.janet")))
  (define (syspath-dirs)
    (let ([env (getenv "JANET_PATH")] [dyn ($dyn ($kw "syspath"))])
      (append (if (and (string? dyn) (not (string=? dyn ""))) (list (jnative dyn)) '())
              (if env
                  (let split ([s env])
                    (let ([i (let loop ([i 0]) (cond [(= i (string-length s)) #f]
                                                     [(memv (string-ref s i) '(#\: #\;))
                                                      ;; keep a Windows drive letter such as C:/ together
                                                      (if (and (= i 1) (char-alphabetic? (string-ref s 0))) (loop (+ i 1)) i)]
                                                     [else (loop (+ i 1))]))])
                      (if i (cons (substring s 0 i) (split (substring s (+ i 1) (string-length s)))) (list s))))
                  '())
              '("/usr/local/lib/janet"))))
  (define (resolve-module p dir)
    (let* ([p (jnative (path-string p))]
           [rel? (or (and (>= (string-length p) 2) (string=? (substring p 0 2) "./"))
                     (and (>= (string-length p) 3) (string=? (substring p 0 3) "../")))]
           [cands (cond [(path-absolute? p) (list (with-ext p) (string-append p "/init.janet"))]
                        [rel? (module-candidates dir p)]
                        [else (apply append (map (lambda (b) (module-candidates b p))
                                                 (append (syspath-dirs) (list dir))))])])
      (or (find file-exists? cands) (car cands))))
  (define (definer-names f)
    (if (and (pair? f) (memq (car f) '(def def- var var- defn defn- defmacro defmacro- varfn)) (pair? (cdr f)))
        (let collect ([p (cadr f)])
          (cond [(symbol? p) (list p)]
                [(vector? p) (apply append (map collect (remq '& (vector->list p))))]
                [(and (pair? p) (list? p)) (apply append (map collect (remq '& p)))]
                [(hashtable? p) (apply append (map collect (vector->list (hashtable-values p))))]
                [else '()]))
        '()))
  (define (rename-syms x m)
    (cond [(symbol? x) (let ([r (hashtable-ref m x #f)]) (or r x))]
          [(pair? x) (cons (rename-syms (car x) m) (rename-syms (cdr x) m))]
          [(vector? x) (vector->immutable-vector (vector-map (lambda (e) (rename-syms e m)) x))]
          [(jarray? x) (list->jarray (map (lambda (e) (rename-syms e m)) ($->list x)))]
          [(hashtable? x) (apply (if (jtable? x) $make-table $make-struct) (rename-syms (sorted-kvs x) m))]
          [else x]))
  ;; rename-syms for a module's forms, whose copies keep their source positions.
  (define (rename-module-syms x m)
    (define (keep y)
      (let ([p (guard (c [#t '#(-1 -1)]) ($tuple/sourcemap x))])
        (when (fx>= (vector-ref p 0) 0) ($tuple/setmap y (vector-ref p 0) (vector-ref p 1)))
        y))
    (cond [(pair? x)
           (keep (let copy ([x x])
                   (if (pair? x) (cons (rename-module-syms (car x) m) (copy (cdr x))) (rename-module-syms x m))))]
          [(and (vector? x) (fx> (vector-length x) 0))
           (keep (vector->immutable-vector (vector-map (lambda (e) (rename-module-syms e m)) x)))]
          [(jarray? x) (list->jarray (map (lambda (e) (rename-module-syms e m)) ($->list x)))]
          [(hashtable? x) (apply (if (jtable? x) $make-table $make-struct) (rename-module-syms (sorted-kvs x) m))]
          [else (rename-syms x m)]))
  ;; A module's spliced top-level form -> #(file importer line column use?): its file as Janet
  ;; names it, and the import's file entry (#f for the program) and position. module-in is the
  ;; entry of the top-level form being lowered.
  (define module-forms (make-weak-eq-hashtable))
  (define module-in #f)
  (define program-file jnil)
  (define (module-of form) (and (or (pair? form) (vector? form)) (hashtable-ref module-forms form #f)))
  ;; The path module/expand-path gives: no "." elements, ".." applied where it can be.
  (define (plain-path p)
    (let loop ([i 0] [start 0] [acc '()])
      (define (add) (let ([e (substring p start i)])
                      (cond [(and (string=? e "") (null? acc) (fx= start 0) (fx> i 0)) (list "")]
                            [(or (string=? e "") (string=? e ".")) acc]
                            [(and (string=? e "..") (pair? acc) (not (member (car acc) '("" "..")))) (cdr acc)]
                            [else (cons e acc)])))
      (cond [(fx= i (string-length p))
             (let ([es (reverse (add))])
               (if (null? es) "" (fold-left (lambda (a e) (string-append a "/" e)) (car es) (cdr es))))]
            [(char=? (string-ref p i) #\/) (loop (fx+ i 1) (fx+ i 1) (add))]
            [else (loop (fx+ i 1) start acc)])))
  (define (load-module f)
    (let* ([use? (eq? (car f) 'use)]
           [file (resolve-module (cadr f) current-dir)]
           [opts (cddr f)]
           [opt (lambda (k) (let loop ([o opts]) (cond [(or (null? o) (null? (cdr o))) #f]
                                                        [(and (jkw? (car o)) (string=? (jkw-name (car o)) k)) (cadr o)]
                                                        [else (loop (cddr o))])))]
           [prefix (cond [use? ""]
                         [(opt "prefix") => path-string]
                         [(opt "as") => (lambda (a) (string-append (path-string a) "/"))]
                         [else (string-append (let ([n (path-last (path-string (cadr f)))])
                                                (if (string=? (path-extension n) "janet") (path-root n) n))
                                              "/")])]
           [key (string-append file "|" prefix)]
           [_ (unless (or (string=? prefix "") (member prefix module-prefixes))
                (set! module-prefixes (cons prefix module-prefixes))
                (jfn-prefixes! module-prefixes))])
      (cond
        ;; A native module, x.so beside where x.janet would be, is loaded when the import runs
        ;; (lib/janet/cmod.sls); the marker links that library into the program.
        [(native-file file)
         => (lambda (so)
              (unless free-symbol-hook (set! runtime-prefixes (cons prefix runtime-prefixes)))
              `(,@(if free-symbol-hook '() '((|janetc native module|)))
                (import* ,so ,($kw "prefix") ,prefix)))]
        ;; A module not found now (say one bundle/install puts on the syspath) is required at
        ;; run time; at build time, names under its prefix are then looked up dynamically.
        [(not (file-exists? file))
         (unless free-symbol-hook (set! runtime-prefixes (cons prefix runtime-prefixes)))
         `((import* ,(path-string (cadr f)) ,($kw "prefix") ,prefix
                    ,@(let loop ([o opts])
                        (cond [(or (null? o) (null? (cdr o))) '()]
                              [(and (jkw? (car o)) (member (jkw-name (car o)) '("as" "prefix" "only"))) (loop (cddr o))]
                              [else (cons* (car o) (cadr o) (loop (cddr o)))]))))]
        [(hashtable-ref imported key #f) '()]
        [else
          (let* ([dir (path-parent file)]
                 [forms (map (lambda (g)
                               ;; Nested imports resolve against the module's own directory.
                               (if (and (pair? g) (memq (car g) '(import use)))
                                   (let ([g2 (cons* (car g) (resolve-module (cadr g) dir) (cddr g))] [p (sourcemap-of g)])
                                     (when p ($tuple/setmap g2 (car p) (cdr p)))
                                     g2)
                                   g))
                             (read-janet-file file))]
                 [m (make-eq-hashtable)])
            (hashtable-set! imported key #t)
            (for-each (lambda (g)
                        ;; Private definitions get a name with a space, which no Janet source can
                        ;; spell, so they stay reachable inside the module but not from the importer.
                        (let ([private? (and (pair? g) (memq (car g) '(def- var- defn- defmacro-)))])
                          (for-each (lambda (n)
                                      (cond [private? (hashtable-set! m n (string->symbol (format "~a private ~a" file n)))]
                                            [(not (string=? prefix "")) (hashtable-set! m n (string->symbol (string-append prefix (symbol->string n))))]))
                                    (definer-names g))))
                      forms)
            (let* ([at (let ([p (sourcemap-of f)])
                         (vector (plain-path file) module-in (if p (car p) 0) (if p (cdr p) 0) use?))]
                   [forms (map (lambda (g)
                                 (let ([g2 (rename-module-syms g m)])
                                   (when (or (pair? g2) (vector? g2)) (hashtable-set! module-forms g2 at))
                                   g2))
                               forms)])
              (unless free-symbol-hook (note-varfns! forms))
              forms))])))
  ;; The native module for an import resolved to file: x.so (x.dll on Windows) in place of
  ;; x.janet, when only it exists. A path that already names the library is taken as given.
  (define native-ext (if (memq (machine-type) '(i3nt ti3nt a6nt ta6nt arm64nt tarm64nt)) "dll" "so"))
  (define (native-file file)
    (and (not (file-exists? file))
         (let* ([root (if (string=? (path-extension file) "janet") (path-root file) file)]
                [so (if (string=? (path-extension root) native-ext) root (string-append root "." native-ext))])
           (and (file-exists? so) (not (file-directory? so))
                (if (path-absolute? so) so (string-append (current-directory) "/" so))))))
  ;; Set by (janet cmod) when a program links it: loads a native module's environment.
  (define native-loader #f)
  (define (set-native-loader! f) (set! native-loader f))
  ;; Prefixes of imports deferred to run time, and the run-time lookup of a name under one.
  (define runtime-prefixes '())
  (define (runtime-prefixed? x)
    (let ([s (symbol->string x)])
      (exists (lambda (p) (and (< (string-length p) (string-length s)) (string=? p (substring s 0 (string-length p)))))
              runtime-prefixes)))
  (define (jmodule-ref x)
    (let ([e (let ([env ($curenv)]) (if (jtable? env) ($get env x) jnil))])
      (cond [(not (jtable? e)) ($error ($string "unknown symbol " (symbol->string x)))]
            [(jarray? ($get e ($kw "ref"))) ($get ($get e ($kw "ref")) 0)]
            [else ($get e ($kw "value"))])))
  (define (jmodule-set! x v)
    (let* ([env ($curenv)] [e (if (jtable? env) ($get env x) jnil)])
      (if (and (jtable? e) (jarray? ($get e ($kw "ref"))))
          ($put ($get e ($kw "ref")) 0 v)
          ($error ($string "cannot set constant " (symbol->string x))))))

  ;; ---- blocks ------------------------------------------------------------------------
  (define (def-form? x) (and (pair? x) (memq (car x) '(def var))))
  ;; A parameter or binding tuple: brackets as in source, or parens (a tuple a macro built with
  ;; `tuple`, or written so), as boot.janet and specials.c take any tuple there.
  (define (tuple-form? x) (or (vector? x) (pair? x)))
  (define (tuple-items x) (if (vector? x) (vector->list x) x))
  (define (defn-form? x) (and (pair? x) (eq? (car x) 'defn)))
  ;; (defn name doc? meta? [params] body...) -> (fn [params] body...); the caller binds name.
  (define (defn->fn x)
    (let loop ([rest (cddr x)])
      (cond [(null? rest) (fail "~a ~a: missing parameter tuple" (car x) (cadr x))]
            [(tuple-form? (car rest)) `(fn ,@rest)]
            [else (loop (cdr rest))])))

  ;; Names bound by def/var forms that `x` evaluates in the current scope: x itself, a def's
  ;; value, and the arguments of a call. Janet binds these in the enclosing scope
  ;; (specials.c janetc_def), so `(def a (def b 1))` and `(f (def x 1))` make b and x visible
  ;; afterwards. Forms that open their own scope (do, fn, if, while, ...) are not entered.
  (define (scope-defs x env)
    (cond
      [(not (and (pair? x) (list? x))) '()]
      [(and (memq (car x) '(def var def- var-)) (not (bound? env (car x))) (pair? (cdr x)) (pair? (cddr x)))
       (append (definer-names (cons 'def (cdr x))) (scope-defs (car (last-pair x)) env))]
      [(and (symbol? (car x)) (memq (car x) core-specials)) '()]
      [(and (symbol? (car x)) (hashtable-ref macros (car x) #f)) '()]
      [(and (symbol? (car x)) (not (bound? env (car x))) (special (car x))) '()]
      [else (apply append (map (lambda (a) (scope-defs a env)) x))]))
  ;; Lowers (build env2) with the scope-defs of `x` declared as variables first; a def
  ;; reached in expression position assigns them (see expr-def).
  (define (with-scope-defs x env build)
    (let ([names (scope-defs x env)])
      (if (null? names)
          (build env)
          (if (interp-cells?)
              `(let ,(map (lambda (n) `(,(mangle n) (jcell (void)))) names) ,(build (cell! (extend env names 'pre) (length names))))
              `(let ,(map (lambda (n) `(,(mangle n) (void))) names) ,(build (extend env names 'pre)))))))
  ;; def/var in expression position. If with-scope-defs declared its names, it assigns them;
  ;; otherwise (inside a form scope-defs does not enter) the binding stays local to the def.
  (define (expr-def f env)
    (let* ([pat (cadr f)] [val (car (last-pair f))] [names (definer-names f)])
      (if (and (pair? names) (for-all (lambda (n) (eq? (kind env n) 'pre)) names))
          (let ([v (temp "v")] [ts (map (lambda (n) (temp "v")) names)])
            (let-values ([(binds _) (destructure pat v env)])
              `(let ([,v ,(lower val env)])
                 (let-values ([,ts (let* ,binds (values ,@(map mangle names)))])
                   ,@(map (lambda (n t) (if (cell? env n) `(jcell-set! ,(mangle n) ,t) `(set! ,(mangle n) ,t))) names ts))
                 ,v)))
          (lower-body (list f) env))))

  ;; Janet's binding table for a top-level definition (specials.c handleattr and defleaf): a
  ;; keyword attribute maps to true, a string to :doc, a struct is merged in; :value is the
  ;; value. Under runtime eval it also records :source-map (eval-source-map); the program's own
  ;; entries omit it. The table goes in the environment, so (dyn 'name) finds it. Private names
  ;; are not registered; vars are, by eval-top-var and under ref-vars?.
  (define (binding-entries names attrs env)
    (let ([kvs (var-attr-kvs names attrs env)])
      (map (lambda (n) `($setdyn ',n ($make-table ,@kvs ,(kw-ref ($kw "value")) ,(mangle n) ,@(eval-source-map attrs))))
           (filter (lambda (n) (not (memv #\space (string->list (symbol->string n))))) names))))
  ;; Under runtime eval, the :source-map key and value an entry gets (specials.c defleaf).
  (define (eval-source-map . attrs)
    (cond [eval-env (list (kw-ref ($kw "source-map")) `',(source-map-tuple))]
          [(and ref-vars? user-map (not ct-lowering?)
                ;; a statically resolved eval's def already carries eval's :source-map
                (not (and (pair? attrs) (exists (lambda (a) (and (jstruct? a) (not (eq? jnil ($get a ($kw "source-map")))))) (car attrs)))))
           (list (kw-ref ($kw "source-map"))
                 `',(list (if (string? fn-source-file) fn-source-file jnil) (car user-map) (cdr user-map)))]
          [else '()]))
  (define (source-map-tuple)
    (list (if (string? eval-source) eval-source jnil) (car eval-map) (cdr eval-map)))
  ;; Code for the keys and values of a definition's attributes (specials.c handleattr).
  (define (var-attr-kvs names attrs env)
    (apply append
                      (map (lambda (a)
                             (cond [(jkw? a) (list (kw-ref a) #t)]
                                   [(string? a) (list (kw-ref ($kw "doc")) a)]
                                   [(jstruct? a) (map (lambda (e) (quote-data e env #f)) (sorted-kvs a))]
                                   [else (fail "cannot add metadata ~a to binding ~a" ($describe a)
                                               (if (and (pair? names) (null? (cdr names))) (car names) "<multiple bindings>"))]))
                           attrs)))
  ;; (defn name & more) attributes, as boot.janet's defn: keywords, structs and the docstring
  ;; in order, then a :doc of the signature "(name arg...)" followed by a blank line and the
  ;; docstring. A symbol parameter is written as is: janetc's internal names (with spaces)
  ;; would not pass %j's check.
  (define (defn-attrs d)
    (let loop ([rest (cddr d)] [mods '()] [doc ""])
      (if (tuple-form? (car rest))
          (reverse (cons (apply string-append "(" (symbol->string (cadr d))
                                (append (map (lambda (p) (string-append " " (if (symbol? p) (symbol->string p) ($string/format "%j" p))))
                                             (tuple-items (car rest)))
                                        (list ")\n\n" doc)))
                         mods))
          (if (string? (car rest))
              (loop (cdr rest) mods (car rest))
              (loop (cdr rest) (cons (car rest) mods) doc)))))
  (define (with-entries entries body)
    (if (null? entries) body `(begin ,@entries ,body)))
  ;; (setdyn :redef x) at top level (boot.janet *redef*) changes how later top-level defs
  ;; compile, as Janet compiles each top-level form after running the previous ones.
  (define redef? #f)
  (define redef-names '())
  (define (redef-setting f env)
    (and (list? f) (= (length f) 3) (eq? (car f) 'setdyn) (not (bound? env 'setdyn))
         (let ([k (cadr f)] [v (caddr f)])
           (and (or (and (jkw? k) (string=? ($string k) "redef")) (and (eq? k '*redef*) (not (bound? env k))))
                (cond [(or (eq? v #t) (and (number? v))) 'on]
                      [(or (eq? v #f) (eq? v 'nil) (eq? v jnil)) 'off]
                      [else #f])))))
  (define (lower-body forms env) (fluid-let ([block-map cur-map]) (lower-body* forms env #f)))
  ;; A top-level var under runtime eval (a module loaded by require or import*, dofile,
  ;; eval-string): as Janet's compiler does (specials.c varleaf), its entry @{:ref @[v]} with
  ;; the attributes goes in the environment when the form is compiled, and the var lives in
  ;; that ref array. Later references and sets, in this form or in later ones and in importers
  ;; (whose entries inherit from this one), read and write the array.
  (define (eval-top-var f more env)
    (let* ([pat (cadr f)] [val (car (last-pair f))] [attrs (reverse (cdr (reverse (cddr f))))])
      (with-scope-defs val env
        (lambda (env)
          (let-values ([(binds names) (destructure pat (lower val env) env)])
            (let ([refs (map (lambda (n)
                               (let ([r ($array/new 1)] [e ($make-table)])
                                 ($array/push r jnil)
                                 (for-each (lambda (a)
                                             (cond [(jkw? a) ($put e a #t)]
                                                   [(string? a) ($put e ($kw "doc") a)]
                                                   [(jstruct? a) (let loop ([kv (sorted-kvs a)]) (unless (null? kv) ($put e (car kv) (cadr kv)) (loop (cddr kv))))]
                                                   [else (fail "cannot add metadata ~a to binding ~a" ($describe a) n)]))
                                           attrs)
                                 ($put e ($kw "ref") r)
                                 ($put e ($kw "source-map") (source-map-tuple))
                                 ($put eval-env n e)
                                 r))
                             names)]
                  [last (caar (last-pair binds))])
              `(let* ,binds
                 ,@(map (lambda (n r) `($put ',r 0 ,(mangle n))) names refs)
                 ,(if (null? more) last (lower-body* more env #t)))))))))
  ;; Top-level defs whose value is a quoted constant: name -> the quoted datum.
  (define top-quoted (make-eq-hashtable))
  ;; A top-level (eval 'form) or (eval name), name a top-level def of a quoted constant, runs
  ;; before later forms are compiled in Janet, so what it defines is visible to them. Its form
  ;; is known at compile time, so janetc compiles a definition (def, var, defn) in place as a
  ;; top-level form; other forms (defmacro included) stay runtime evals. A defn so
  ;; evaluated records :source-form under (dyn :debug), as boot.janet's defn does.
  (define (top-eval-form f env top?)
    (and top? (= fn-depth 0) (not free-symbol-hook)
         (pair? f) (eq? (car f) 'eval) (not (bound? env 'eval))
         (pair? (cdr f)) (null? (cddr f))
         (let* ([a (cadr f)]
                [d (cond [(and (pair? a) (eq? (car a) 'quote) (pair? (cdr a)) (null? (cddr a))) (cadr a)]
                         [(and (symbol? a) (bound? env a)) (hashtable-ref top-quoted a #f)]
                         [else #f])])
           (and (pair? d) (memq (car d) '(def def- var var- defn defn-)) d))))
  ;; Code for a def's value. A top-level (def name x) is a constant slot in Janet, and a
  ;; -0.0 constant is loaded with JOP_LOAD_INTEGER as +0 (see the -0.0 literal case in lower),
  ;; so uses of the name see +0. Only values built with an operation that can make -0.0 are
  ;; wrapped, so other programs compile as before.
  (define negzero-ops '(- * % / div product math/round math/trunc math/ceil math/floor math/rint))
  (define (mentions-negzero-op? x)
    (cond [(symbol? x) (memq x negzero-ops)]
          [(pair? x) (and (not (eq? (car x) 'quote)) (or (mentions-negzero-op? (car x)) (mentions-negzero-op? (cdr x))))]
          [(vector? x) (exists mentions-negzero-op? (vector->list x))]
          [else #f]))
  (define (const-def-code f pat val env top?)
    (define (own e)
      (if (and top? (= fn-depth 0) (pair? e)
               (not (memq (car e) '(quote $kw void lambda letrec %tf-fn %opt-fn %fn-source %fn-source-outer %fn-src-let))))
          (in-module e)
          e))
    (if (and (eq? (car f) 'def) top? (= fn-depth 0) (symbol? pat) (not redef?) (pair? val)
             (not (memq (car val) '(fn quote quasiquote))) (mentions-negzero-op? val))
        `(z0 ,(own (lower val env)))
        (own (lower val env))))
  ;; top? is true for the forms of the program's top-level scope (Janet's JANET_SCOPE_TOP).
  (define (lower-body* forms env top?)
    (cond
      [(not (and top? (= fn-depth 0) (not (in-process?)))) (lower-body/form forms env top?)]
      [(and (pair? forms) (eq? (car forms) upscope-end))
       (set! upscope-depth (- upscope-depth 1))
       (lower-body* (cdr forms) env top?)]
      [(and (= upscope-depth 0) (or (pair? varfns-top) (pair? varfns-seen))) (after-varfns forms env)]
      [else
       ;; The program's variables for values embedded in this form are set before it.
       (fluid-let ([embed-env env] [embed-code '()])
         (let ([code (lower-body/form forms env top?)])
           (if (null? embed-code) code `(begin ,@(reverse embed-code) ,code))))]))
  ;; A top-level upscope is one form: what varfn makes in it is visible only after it. This
  ;; ends its spliced body.
  (define upscope-end (list '|janetc end upscope|))
  (define upscope-depth 0)
  ;; The forms after one that ran varfn. Janet compiles them with the environment that form
  ;; left: a name varfn made is a var, living in its entry's :ref array, while one already
  ;; defined as a constant (a def, a core function) still is. For a varfn that was not itself
  ;; the top-level form, whether it ran is known only as the program runs (late-names).
  (define (after-varfns forms env)
    (define (free? n) (not (or (bound? env n) (hashtable-ref (builtins) n #f) (hashtable-ref macros n #f) (special n))))
    (let ([new (filter (lambda (n) (or (free? n) (eq? (kind env n) 'var))) varfns-top)])
      (set! late-names (append (filter free? varfns-seen) late-names))
      (set! varfns-top '())
      (set! varfns-seen '())
      (if (null? new)
          (lower-body* forms env #t)
          `(let ,(map (lambda (n) `(,(mangle n) (jvar-ref ',n))) new)
             ,(lower-body* forms (extend env new 'ref) #t)))))
  (define (lower-body/form forms env top?)
    (if (null? forms)
        '(void)
        (let ([f (expand-top (car forms) env top?)] [more (cdr forms)])
         (fluid-let ([cur-map (or (map-pos (car forms) env) block-map)]
                     [module-in (if (and top? (= fn-depth 0)) (module-of (car forms)) module-in)]
                     [fn-source-file (if (and top? (= fn-depth 0) fn-source-marks? (not eval-env) (not ct-lowering?))
                                         (let ([m (module-of (car forms))]) (if m (vector-ref m 0) program-file))
                                         fn-source-file)]
                     [eval-map (if eval-env (or (sourcemap-of f) (sourcemap-of (car forms)) eval-body-map) eval-map)]
                     [user-map (if (and ref-vars? top? (= fn-depth 0) (not eval-env))
                                   (or (sourcemap-of (car forms)) (sourcemap-of f) user-map)
                                   user-map)]
                     [top-form (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?)) f top-form)]
                     [top-token (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?))
                                    (begin (set! top-counter (+ top-counter 1))
                                           (string->symbol (format "%top~a" top-counter)))
                                    top-token)])
          (cond
            [(and top? (= fn-depth 0) (macro-definition f))
             => (lambda (d) (lower-body/form (cons d more) env top?))]
            [(top-eval-form f env top?)
             => (lambda (d0)
                 ;; Its entry records the :source-map runtime eval would (specials.c defleaf).
                 (define d (let ([m (or (sourcemap-of d0) '(-1 . -1))])
                             (cons* (car d0) (cadr d0) ($make-struct ($kw "source-map") (list "eval" (car m) (cdr m))) (cddr d0))))
                  (lower-body* (append (list d)
                                       (if (and (defn-form? d) (symbol? (cadr d)))
                                           `((if (dyn ,($kw "debug")) (put (dyn ',(cadr d)) ,($kw "source-form") ',d0)))
                                           '())
                                       more)
                               env top?))]
            [(and (def-form? f) top? (= fn-depth 0) (symbol? (cadr f)) (memq (cadr f) redef-names)
                  (eq? (kind env (cadr f)) 'var))
             ;; Under (dyn :redef), a top-level name defined again is assigned instead of
             ;; shadowed, so code compiled against the earlier definition sees the new value.
             (let* ([n (cadr f)]
                    [entries (if (eq? (car f) 'def) (binding-entries (list n) (reverse (cdr (reverse (cddr f)))) env) '())])
               `(begin (set! ,(mangle n) ,(lower (car (last-pair f)) env))
                       ,@entries
                       ,(if (null? more) (mangle n) (lower-body* more env top?))))]
            [(and (def-form? f) (eq? (car f) 'var) eval-env top? (= fn-depth 0))
             (eval-top-var f more env)]
            [(def-form? f)
             ;; (def pattern doc/meta... value): the value is always the last element.
             (let ([pat (cadr f)] [val (car (last-pair f))])
               (when (and top? (= fn-depth 0) (symbol? pat))
                 (if (and (eq? (car f) 'def) (pair? val) (eq? (car val) 'quote) (pair? (cdr val)) (null? (cddr val)))
                     (hashtable-set! top-quoted pat (cadr val))
                     (hashtable-delete! top-quoted pat)))
               (with-scope-defs val env
                 (lambda (env)
                   (let-values ([(binds names) (destructure pat (const-def-code f pat val env top?) env)])
                     (when (and (= fn-depth 0) (symbol? pat))
                       (ct-define-lazy! pat (cadar binds)))
                     (when (and redef? top? (= fn-depth 0) (symbol? pat))
                       (set! redef-names (cons pat redef-names)))
                     (if (and (ref-var-names? names) top? (= fn-depth 0) (eq? (car f) 'var) (not eval-env) (not ct-lowering?)
                              (for-all (lambda (n) (not (memv #\space (string->list (symbol->string n))))) names))
                         (let ([env2 (fluid-let ([top-binding? #t]) (extend env names 'ref))]
                               [last (caar (last-pair binds))])
                           (define t (temp "v"))
                           `(let* ,(if (null? more) (append binds `((,t ,last))) binds)
                              (let* ,(map (lambda (n) `(,(mangle n) (jvar-entry! ',n ,(mangle n) ,@(var-attr-kvs names (reverse (cdr (reverse (cddr f)))) env) ,@(eval-source-map (reverse (cdr (reverse (cddr f)))))))) names)
                                ,(if (null? more) t (lower-body* more env2 top?)))))
                     (let* ([env2 (fluid-let ([top-binding? (and top? (= fn-depth 0))]) (extend env names))]
                            [env2 (if (eq? (car f) 'def) (const! env2 (length names)) env2)]
                            [_ (when (and (eq? (car f) 'def) (symbol? pat))
                                 (if (and top? (= fn-depth 0))
                                     (unless redef? (note-const-def! env2 pat val))
                                     (note-local-fn! env2 pat val)))]
                            [entries (if (and top? (eq? (car f) 'def))
                                         (binding-entries names (reverse (cdr (reverse (cddr f)))) env2)
                                         '())]
                            [last (caar (last-pair binds))]
                            [cells? (and (eq? (car f) 'var) (pair? more) (interp-cells?)
                                         (not (and top? (= fn-depth 0) ref-vars?)))]
                            [_ (when cells? (cell! env2 (length names)))]
                            [binds (if cells? (append binds (map (lambda (n) `(,(mangle n) (jcell ,(mangle n)))) names)) binds)])
                       `(let* ,binds ,(if (null? more)
                                          (if (null? entries) last `(begin ,@entries ,last))
                                          (with-entries entries (lower-body* more env2 top?))))))))))]
            ;; (upscope body...) is a block whose definitions stay visible after it.
            [(and (pair? f) (eq? (car f) 'upscope) (not (bound? env 'upscope)))
             (let ([mark? (and top? (= fn-depth 0) (not (in-process?)) (mentions? f 'varfn))])
               (when mark? (set! upscope-depth (+ upscope-depth 1)))
               (lower-body* (append (if (null? (cdr f)) (list jnil) (cdr f)) (if mark? (list upscope-end) '()) more) env top?))]
            [(defn-form? f)
             (let loop ([fs (list f)] [more more])
               (let ([nxt (and (pair? more) (not (eq? (car more) upscope-end)) (fluid-let ([varfns-seen '()]) (expand-macros (car more) env)))])
                 ;; A name defined again ends the run: the redefinition shadows from there on.
                 (if (and nxt (defn-form? nxt) (not (memq (cadr nxt) (map cadr fs)))
                          (not (and top? (= fn-depth 0) (macro-definition nxt)))
                          (or (not top?) (eq? (module-of (car more)) module-in)))
                     (loop (cons nxt fs) (cdr more))
                     (let* ([fs (reverse fs)] [names (map cadr fs)] [env2 (const! (fluid-let ([top-binding? (and top? (= fn-depth 0))]) (extend env names 'fn)) (length names))]
                            [_ (unless (and top? (= fn-depth 0) redef?)
                                 (for-each (lambda (d) ((if (and top? (= fn-depth 0)) note-const-def! note-local-fn!)
                                                        env2 (cadr d) (let ([fn (defn->fn d)]) `(fn ,(cadr d) ,@(cdr fn))))) fs))]
                            [lams (map (lambda (d) (fluid-let ([defn-self (cadr d)] [cur-map (or (map-pos d env) cur-map)]) (lower-fn (defn->fn d) env2))) fs)]
                            [entries (if top? (apply append (map (lambda (d) (binding-entries (list (cadr d)) (defn-attrs d) env2)) fs)) '())])
                       (when (= fn-depth 0)
                         (for-each (lambda (n l) (ct-define! n l)) names lams))
                       `(letrec* ,(map (lambda (n l) (list (mangle n) l)) names lams)
                          ,(with-entries entries
                             (if (null? more) (mangle (car (last-pair names))) (lower-body* more env2 top?))))))))]
            [(and (pair? f) (eq? (car f) 'defmacro))
             (define-macro! (cadr f) `(fn ,(cadr f) ,@(cdr (defn->fn f))) env)
             ;; With macex or runtime eval in the program, its macros also exist at run time, in
             ;; their environment entries; the core ones are boot.janet's (jboot-macros!).
             ;; A macro body that only works at compile time is left out. The function is named after
             ;; the macro, as defmacro's (fn name ...), for arity errors.
             (let* ([reg (and (or runtime-macros? ref-vars?) fn-source-marks? (not eval-env) (not ct-lowering?) (= fn-depth 0)
                              (not (memv #\space (string->list (symbol->string (cadr f)))))
                             (guard (c [#t #f]) `(jmacro-entry! ',(cadr f) ,(lower `(fn ,(cadr f) ,@(cdr (defn->fn f))) env)
                                                                 ,@(var-attr-kvs (list (cadr f)) (defn-attrs f) env) ,@(eval-source-map))))]
                   [rest (lower-body* more env top?)])
               ;; Under eval, a top-level macro also gets its environment entry, as Janet's
               ;; defmacro, so dyn and macex in later evaluated code see it.
               (let* ([ent (and eval-env top? (= fn-depth 0)
                                (guard (c [#t #f])
                                  `(let ([t ($make-table ,@(var-attr-kvs (list (cadr f)) (defn-attrs f) env) ,@(eval-source-map))])
                                     ($put t ',($kw "macro") #t)
                                     ($put t ',($kw "value") ,(lower `(fn ,(cadr f) ,@(cdr (defn->fn f))) env))
                                     ($put ',eval-env ',(cadr f) t)
                                     ;; The form's own value is the macro's function.
                                     ($get t ',($kw "value")))))]
                      [pre (filter values (list reg ent))])
                 (cond [(null? pre) rest]
                       [(and ent (null? more)) `(begin ,@pre)]
                       [else `(begin ,@pre ,rest)])))]
            [(and (pair? f) (memq (car f) '(import use)))
             (lower-body* (append (load-module f) more) env top?)]
            [(null? more) (with-scope-defs f env (lambda (env) (ct-sync top? env (lambda () (lower-top f env top?)))))]
            [(and top? (redef-setting f env))
             => (lambda (v) (let ([e (lower f env)])
                              (set! redef? (eq? v 'on))
                              `(begin ,e ,(lower-body* more env top?))))]
            [else (with-scope-defs f env
                    (lambda (env)
                      (let* ([e (ct-sync top? env (lambda () (lower-top f env top?)))] [rest (lower-body* more env top?)])
                        (if (and (pair? rest) (eq? (car rest) 'begin))
                            `(begin ,e ,@(cdr rest))
                            `(begin ,e ,rest)))))])))))

  ;; A top-level (defn name :macro ...) or (def name :macro (fn ...)), which defines a macro,
  ;; as (defmacro name ...); otherwise #f.
  (define (macro-definition f)
    (define (macro-attr? a) (and (jkw? a) (string=? (jkw-name a) "macro")))
    (cond [(not (and (pair? f) (list? f) (pair? (cdr f)) (symbol? (cadr f)))) #f]
          [(eq? (car f) 'defn)
           (let loop ([rest (cddr f)] [attrs '()])
             (cond [(null? rest) #f]
                   [(tuple-form? (car rest))
                    (and (exists macro-attr? attrs) `(defmacro ,(cadr f) ,@(reverse (remp macro-attr? attrs)) ,@rest))]
                   [else (loop (cdr rest) (cons (car rest) attrs))]))]
          [(and (eq? (car f) 'def) (pair? (cddr f)) (exists macro-attr? (cddr f)))
           (let ([val (car (last-pair f))] [attrs (remp macro-attr? (reverse (cdr (reverse (cddr f)))))])
             (and (pair? val) (eq? (car val) 'fn) (pair? (cdr val))
                  (let ([rest (if (tuple-form? (cadr val)) (cdr val) (cddr val))])
                    `(defmacro ,(cadr f) ,@attrs ,@rest))))]
          [else #f]))

  ;; Expands the head of a form of a block; a top-level varfn is noted as varfns-top.
  (define (expand-top x env top?)
    (if (and top? (= fn-depth 0) (not (in-process?)))
        (let* ([before varfns-seen] [_ (set! varfns-seen '())] [f (expand-macros x env)])
          (set! varfns-top (append varfns-seen varfns-top))
          (set! varfns-seen before)
          f)
        (expand-macros x env)))

  ;; A top-level program form f, macro expanded. Janet makes no tail call of a call in the top
  ;; scope itself, so a form that is a call (or a macro expanding to one) has none, and any other
  ;; form's tail calls are such (%top-tail, for stack traces).
  (define (lower-top f0 env top?)
    (let* ([f (let expand ([f f0])
                (cond [(and (pair? f) (memq (car f) '(-> ->>)) (not (bound? env (car f))) (pair? (cdr f)) (pair? (cddr f)))
                       (expand (expand-macros (thread-form (cdr f) (eq? (car f) '->>)) env))]
                      [else f]))]
           [e (lower f0 env)])
      (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?) (not eval-env)
               (pair? f) (not (def-form? f)) (not (defn-form? f))
               (not (and (not (eq? (car f) 'apply)) (not (and (symbol? (car f)) (or (memq (car f) core-specials) (not (bound? env (car f)))) (special (car f)))))))
          (in-module `(%top-tail ,e))
          (if (and top? (= fn-depth 0)) (in-module e) e))))
  ;; Marks the code of a module's top-level form, whose thunk is the module's (lower-program).
  (define (in-module e)
    (if (and module-in fn-source-marks? (not ct-lowering?) (not eval-env) (pair? e)) `(%in-module ,module-in ,e) e))

  ;; ---- expressions -----------------------------------------------------------------------
  (define (truthy e) `(jtruthy ,e))
  ;; Binary arithmetic/comparison: fixnum fast path, checked runtime op otherwise.
  ;; Integer results are normalized to the +/-2^53 range Janet's doubles represent exactly.
  (define fast-ops '((+ + . #t) (- - . #t) (* * . #t) (< fx< . #f) (> fx> . #f) (<= fx<= . #f) (>= fx>= . #f) (= fx= . #f)))

  (define (lower x env)
    (cond
      [(symbol? x)
       (cond [(bound? env x) (note-ref! env x) (cond [(eq? (kind env x) 'ref) `(%ref-get ,(mangle x))] [(cell? env x) `(jcell-ref ,(mangle x))] [else (mangle x)])]
             [(shadowed-builtin env x)]
             ;; As a value, - is corelib's varop: one argument x gives (- 0 x), where a direct
             ;; call (- x) is compiled to x times -1.
             [(and (eq? x '-) (hashtable-ref (builtins) x #f) (not eval-isolated?)) 'jminus-fn]
             [(and (hashtable-ref (builtins) x #f) (not eval-isolated?)) (rt-name x)]
             [(and ct-lowering? (hashtable-ref macros x #f)) `(%%macro-ref ',x)]
             [(memq x eval-names) (rt-name x)]
             [(and free-symbol-hook (free-symbol-hook x))]
             ;; A macro used as a value (as in ~(,defn ...)) is its expander function, as in Janet.
             [(or (hashtable-ref macros x #f) (special-macro? x))
              (let ([m (hashtable-ref macros x #f)])
                (cond [(and free-symbol-hook m (not (hashtable-ref eval-loaded x #f))) `(%%macro-ref ',x)]
                      [(and m (not free-symbol-hook)) (value-ref m env)]
                      [else `(jmacro-value ',x)]))]
             [(and (not free-symbol-hook) (runtime-prefixed? x)) `(jmodule-ref ',x)]
             [(and (not free-symbol-hook) (memq x late-names)) `(jlate-ref ',x)]
             [else (fail "unknown symbol ~a" x)])]
      [(jkw? x) (kw-ref x)]
      ;; emit.c loads an integer-valued literal in int16 range with JOP_LOAD_INTEGER, so an
      ;; evaluated -0.0 literal is +0 (quoted data and scan-number keep the sign).
      [(and (flonum? x) (fl= x 0.0)) (fl+ x 0.0)]
      [(eq? x jnil) '(void)]
      ;; A tuple made when a macro ran, inside an array or a table (see macro-result).
      [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0)) (lower (macro-result x) env)]
      [(vector? x)
       (if (const-negzero-tuple? x env) (const-tuple-code x env) (lower-elements 'vector (vector->list x) env))]
      [(jarray? x) (lower-elements '$make-array ($->list x) env)]
      [(hashtable? x) (ordered (if (jtable? x) '$make-table '$make-struct)
                               (map (lambda (e) (lower e env)) (sorted-kvs x)))]
      [(jbuffer? x) `($make-buffer ,(jbuffer->string x))]
      [(jint? x) `(make-jint ',(jint-kind x) ,(jint-v x))]
      [(pair? x) (lower-list x env)]
      [(null? x) ''#()]   ; () evaluates to the empty tuple
      [(or (number? x) (string? x) (boolean? x)) x]
      [else (value-ref x env)]))

  ;; compile.c janetc_maker inlines a tuple of constant slots as one constant, so a -0.0
  ;; inside it keeps its sign where an evaluated -0.0 is loaded as integer 0. Only tuples
  ;; holding a -0.0 take this path; the rest lower element by element as before.
  ;; Core constants (janet_def'd numbers) are constant slots too; a program's own defs are
  ;; not treated so here.
  (define (const-literal? e env)
    (or (number? e) (string? e) (jkw? e) (eq? e jnil) (boolean? e)
        (and (symbol? e) (not (bound? env e))
             (memq e '(math/pi math/e math/inf math/-inf math/nan math/int-max math/int-min
                       math/int32-max math/int32-min)))
        (and (vector? e) (for-all (lambda (y) (const-literal? y env)) (vector->list e)))))
  (define (has-negzero? e)
    (or (eqv? e -0.0) (and (vector? e) (exists has-negzero? (vector->list e)))))
  (define (const-negzero-tuple? x env)
    (and (fx> (vector-length x) 0) (has-negzero? x) (const-literal? x env)))
  (define (const-tuple-code x env)
    (cond [(eqv? x -0.0) x]
          [(and (vector? x) (fx> (vector-length x) 0) (has-negzero? x))
           `(vector ,@(map (lambda (e) (const-tuple-code e env)) (vector->list x)))]
          [else (lower x env)]))
  (define (lower-list x env)
    (let ([m (and eval-env (sourcemap-of x))])
      (if m
          (fluid-let ([eval-map m] [eval-body-map m]) (lower-list* x env))
          (lower-list* x env))))
  (define (lower-list* x env)
    (let ([head (car x)] [args (cdr x)])
      (cond
        [(map-pos x env)
         => (lambda (p) (fluid-let ([cur-map p]) (lower-list** x env)))]
        [else (lower-list** x env)])))
  ;; compile.c current_mapping: the position of the innermost enclosing form that has one,
  ;; which a macro's expansion (whose tuples have none) and the instructions of a special form
  ;; get. %pos gives it to the calls in a construct's code that no call form placed.
  (define cur-map #f)
  ;; The position form x sets. In a short-fn, macro forms were expanded first and have none.
  (define (map-pos x env)
    (let ([p (form-pos x)])
      (and p
           (not (and short-fn-body?
                     (or (macro-form? x env)
                         (and (symbol? (car x)) (not (bound? env (car x))) (special-macro? (car x))))))
           p)))
  (define block-map #f)   ; cur-map of the block whose forms are being lowered (lower-body)
  (define (placed e)
    (if (and cur-map (pair? e) (not (memq (car e) '(quote %at %at0 %pos $kw))))
        `(%pos ,(car cur-map) ,(cdr cur-map) ,e)
        e))
  (define (lower-list** x env)
    (let ([head (car x)] [args (cdr x)])
      (cond
        [(macro-form? x env) (lower (expand-macros x env) env)]
        [(and (symbol? head) (or (memq head core-specials) (not (bound? env head))) (special head))
         => (lambda (h)
              (set! last-special-form x)
              (let ([e (h args env)]) (if (and fn-source-marks? (not ct-lowering?) (not (memq head '(quote quasiquote fn def var do)))) (placed e) e)))]
        [else
         ;; A call in a program form records its position for stack traces (%at in a
         ;; function, %at0 in a top-level form; see lower-program).
         (let ([p (and fn-source-marks? (not ct-lowering?) cur-map)])
           (when p (set! last-pos p))
           (let ([c (if (jkw? head)
                        (let ([las (map (lambda (a) (lower a env)) args)])
                          (call-arity-check! head args env)
                          (ordered '$method (cons (kw-ref head) las)))
                        (lower-call head args env))])
             (cond [(not p) c]
                   [(> fn-depth 0) `(%at ,(car p) ,(cdr p) ,c)]
                   [else `(%at0 ,(car p) ,(cdr p) ,c)])))])))

  ;; [a ;b] and @[;b c]: elements, with ;x spliced in, left to right.
  ;; An empty [] is the same constant as '(), as Janet's constant pool makes them one value.
  (define (lower-elements ctor items env)
    (cond
      [(and (eq? ctor 'vector) (null? items)) ''#()]
      [(exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) items)
        `(apply ,ctor
                (append ,@(map (lambda (a) (if (and (pair? a) (eq? (car a) 'splice))
                                               `($->list ,(lower (cadr a) env))
                                               `(list ,(lower a env))))
                               items)
                        '()))]
      [else (ordered ctor (map (lambda (e) (lower e env)) items))]))
  ;; ---- compile-time arity checks (compile.c janetc_call) ----------------------------------
  ;; Janet rejects a call whose callee is a constant (a top-level def, a core binding or a
  ;; literal) when the argument count cannot match. A function's arity: #(name arity min max
  ;; kind), max -1 when variadic, name #f for an anonymous fn, kind #f, keys or named.
  ;; The functions of boot.janet (Janet 1.43.1), whose arities are those of their defn forms;
  ;; core C functions are never checked at compile time.
  (define boot-fn-arities
    (let ([t (make-eq-hashtable)])
      (for-each (lambda (e) (hashtable-set! t (car e) (apply vector (symbol->string (car e)) (cdr e))))
        '(
;; corelib.c janet_quick_asm: core functions Janet builds as bytecode.
          (apply 1 1 -1 #f) (cmp 2 2 2 #f) (next 2 1 2 #f) (propagate 2 2 2 #f) (debug 1 0 1 #f)
          (error 1 1 1 #f) (yield 1 0 1 #f) (cancel 2 2 2 #f) (resume 2 1 2 #f) (in 3 2 3 #f)
          (get 3 2 3 #f) (put 3 3 3 #f) (length 1 1 1 #f) (bnot 1 1 1 #f)
          (defglobal 2 2 2 #f) (varglobal 2 2 2 #f) (nan? 1 1 1 #f) (number? 1 1 1 #f) (fiber? 1 1 1 #f)
          (string? 1 1 1 #f) (symbol? 1 1 1 #f) (keyword? 1 1 1 #f) (buffer? 1 1 1 #f)
          (function? 1 1 1 #f) (cfunction? 1 1 1 #f) (table? 1 1 1 #f) (struct? 1 1 1 #f)
          (array? 1 1 1 #f) (tuple? 1 1 1 #f) (boolean? 1 1 1 #f) (truthy? 1 1 1 #f) (true? 1 1 1 #f)
          (false? 1 1 1 #f) (nil? 1 1 1 #f) (empty? 1 1 1 #f) (odd? 1 1 1 #f) (idempotent? 1 1 1 #f)
          (inc 1 1 1 #f) (dec 1 1 1 #f) (maclintf 2 2 -1 #f) (errorf 1 1 -1 #f) (return 2 1 2 #f)
          (sum 1 1 1 #f) (mean 1 1 1 #f) (geomean 1 1 1 #f) (product 1 1 1 #f) (comp 0 0 -1 #f)
          (identity 1 1 1 #f) (complement 1 1 1 #f) (extreme 2 2 2 #f) (max 0 0 -1 #f) (min 0 0 -1 #f)
          (max-of 1 1 1 #f) (min-of 1 1 1 #f) (first 1 1 1 #f) (last 1 1 1 #f) (compare 2 2 2 #f)
          (compare= 0 0 -1 #f) (compare< 0 0 -1 #f) (compare<= 0 0 -1 #f) (compare> 0 0 -1 #f)
          (compare>= 0 0 -1 #f) (zero? 1 1 1 #f) (pos? 1 1 1 #f) (neg? 1 1 1 #f) (one? 1 1 1 #f)
          (even? 1 1 1 #f) (odd? 1 1 1 #f) (sort 2 1 2 #f) (sort-by 2 2 2 #f) (sorted 2 1 2 #f)
          (sorted-by 2 2 2 #f) (reduce 3 3 3 #f) (reduce2 2 2 2 #f) (accumulate 3 3 3 #f)
          (accumulate2 2 2 2 #f) (map 2 2 -1 #f) (mapcat 2 2 -1 #f) (filter 2 2 2 #f) (count 2 2 -1 #f)
          (keep 2 2 -1 #f) (find-index 3 2 3 #f) (find 3 2 3 #f) (index-of 3 2 3 #f) (take 2 2 2 #f)
          (take-until 2 2 2 #f) (take-while 2 2 2 #f) (drop 2 2 2 #f) (drop-until 2 2 2 #f)
          (drop-while 2 2 2 #f) (juxt* 0 0 -1 #f) (has-key? 2 2 2 #f) (has-value? 2 2 2 #f)
          (keep-syntax 2 2 2 #f) (keep-syntax! 2 2 2 #f) (walk 2 2 2 #f) (postwalk 2 2 2 #f)
          (prewalk 2 2 2 #f) (partial 1 1 -1 #f) (every? 1 1 1 #f) (any? 1 1 1 #f) (reverse! 1 1 1 #f)
          (reverse 1 1 1 #f) (invert 1 1 1 #f) (zipcoll 2 2 2 #f) (get-in 3 2 3 #f) (update-in 3 3 -1 #f)
          (put-in 3 3 3 #f) (update 3 3 -1 #f) (merge-into 1 1 -1 #f) (merge 0 0 -1 #f) (keys 1 1 1 #f)
          (values 1 1 1 #f) (pairs 1 1 1 #f) (frequencies 1 1 1 #f) (group-by 2 2 2 #f)
          (partition-by 2 2 2 #f) (interleave 0 0 -1 #f) (distinct 1 1 1 #f) (flatten-into 2 2 2 #f)
          (flatten 1 1 1 #f) (kvs 1 1 1 #f) (from-pairs 1 1 1 #f) (interpose 2 2 2 #f)
          (partition 2 2 2 #f) (slurp 1 1 1 #f) (spit 3 2 3 #f) (pp 1 1 1 #f) (file/lines 1 1 1 #f)
          (macex1 2 1 2 #f) (all 2 2 -1 #f) (some 2 2 -1 #f) (freeze 1 1 1 #f) (thaw 1 1 1 #f)
          (thaw-keep-keys 1 1 1 #f) (deep-not= 2 2 2 #f) (deep= 2 2 2 #f) (macex 2 1 2 #f)
          (make-env 1 0 1 #f) (bad-parse 2 2 2 #f) (warn-compile 5 3 5 #f) (bad-compile 5 3 5 #f)
          (curenv 1 0 1 #f) (run-context 1 1 1 #f) (quit 1 0 1 #f) (eval 2 1 2 #f) (parse 1 1 1 #f)
          (parse-all 1 1 1 #f) (eval-string 2 1 2 #f) (make-image 1 1 1 #f) (load-image 1 1 1 #f)
          (module/add-paths 2 2 2 #f) (module/add-file-extension 2 2 2 #f) (module/add-syspath 1 1 1 #f)
          (module/find 2 1 2 #f) (module/value 3 2 3 #f) (debugger 2 1 2 #f)
          (debugger-on-status 3 1 3 #f) (dofile 1 1 -1 named) (require 1 1 -1 #f) (merge-module 5 2 5 #f)
          (import* 1 1 -1 #f) (all-bindings 2 0 2 #f) (all-dynamics 2 0 2 #f) (doc-format 4 1 4 #f)
          (doc* 1 0 1 #f) (doc-of 1 1 1 #f) (.fiber 0 0 0 #f) (.signal 0 0 0 #f) (.stack 0 0 0 #f)
          (.frame 1 0 1 #f) (.locals 1 0 1 #f) (.fn 1 0 1 #f) (.slots 1 0 1 #f) (.slot 2 0 2 #f)
          (.disasm 1 0 1 #f) (.bytecode 1 0 1 #f) (.ppasm 1 0 1 #f) (.breakall 1 0 1 #f)
          (.clearall 1 0 1 #f) (.source 1 0 1 #f) (.break 0 0 0 #f) (.clear 0 0 0 #f) (.next 1 0 1 #f)
          (.nextc 1 0 1 #f) (.step 1 0 1 #f) (repl 5 0 5 #f) (net/close 1 1 1 #f) (ev/call 1 1 -1 #f)
          (ev/go-gather 1 1 1 #f) (net/server 5 2 5 #f) (ffi/context 1 0 -1 named) (flycheck 1 1 -1 keys)
          (bundle/manifest 1 1 1 #f) (bundle/list 0 0 0 #f) (bundle/uninstall 1 1 1 #f)
          (bundle/topolist 0 0 0 #f) (bundle/prune 0 0 0 #f) (bundle/installed? 1 1 1 #f)
          (bundle/install 1 1 -1 keys) (bundle/replace 2 2 -1 keys) (bundle/reinstall 1 1 -1 keys)
          (bundle/add-directory 3 2 3 #f) (bundle/whois 1 1 1 #f) (bundle/add-file 4 2 4 #f)
          (bundle/add 4 2 4 #f) (bundle/add-bin 4 2 4 #f) (bundle/add-manpage 3 2 3 #f)
          (bundle/update-all 0 0 -1 keys) (cli-main 1 1 1 #f) (do-one-file 1 1 1 #f)
          ))
      t))
  ;; specials.c janetc_fn's arity, min_arity and max_arity for a parameter tuple.
  (define (params-arity name ps)
    (let ([n (vector-length ps)])
      (let loop ([i 0] [arity n] [mn #f] [var? #f] [kind #f])
        (if (fx= i n)
            (vector name arity (or mn arity) (if var? -1 arity) kind)
            (let ([p (vector-ref ps i)])
              (cond [(eq? kind 'named) (loop (fx+ i 1) (fx- arity 1) mn var? kind)]
                    [(eq? p '&) (loop (fx+ i 1) (fx- arity (if (fx= i (fx- n 1)) 1 2)) mn #t kind)]
                    [(eq? p '&opt) (loop (fx+ i 1) (fx- arity 1) i var? kind)]
                    [(eq? p '&keys) (loop (fx+ i 1) (fx- arity 2) mn #t 'keys)]
                    [(eq? p '&named) (loop (fx+ i 1) (fx- arity 1) mn #t 'named)]
                    [else (loop (fx+ i 1) arity mn var? kind)]))))))
  ;; The arity of an (fn name? [params] ...) form, or #f.
  (define (fn-form-arity x env)
    (and (pair? x) (eq? (car x) 'fn) (not (bound? env 'fn)) (pair? (cdr x))
         (let* ([named (and (symbol? (cadr x)) (cadr x))]
                [ps (if named (and (pair? (cddr x)) (caddr x)) (cadr x))])
           (and (vector? ps) (params-arity (and named (print-name named)) ps)))))
  ;; The constant a top-level def binds, when it is a function form or a literal Janet checks.
  (define (def-constant-info val env)
    (cond [(fn-form-arity val env)]
          [(or (number? val) (string? val) (jkw? val) (boolean? val)) (list val)]
          [else #f]))
  ;; Env cells of top-level def bindings -> their def-constant-info.
  (define const-call-info (make-weak-eq-hashtable))
  (define (note-const-def! env name val)
    (let ([info (def-constant-info val env)] [cell (assq name env)])
      (when (and info cell) (hashtable-set! const-call-info cell info))))
  (define (arity-fn-text info)
    (if (vector-ref info 0)
        (string-append "<function " (vector-ref info 0) ">")
        ($describe (lambda () #f))))
  (define (plural n) (if (= n 1) "" "s"))
  ;; info: a function arity vector, or (list constant). n: the fixed arguments; splice?: the
  ;; call also splices.
  (define (check-call-arity info n splice?)
    (if (vector? info)
        (let ([mn (vector-ref info 2)] [mx (vector-ref info 3)] [d (arity-fn-text info)])
          (cond [(and splice? (>= mx 0) (> n mx))
                 (fail "~a expects at most ~a argument~a, got at least ~a" d mx (plural mx) n)]
                [splice? (void)]
                [(and (>= mx 0) (> n mx)) (fail "~a expects at most ~a argument~a, got ~a" d mx (plural mx) n)]
                [(< n mn) (fail "~a expects at least ~a argument~a, got ~a" d mn (plural mn) n)]))
        (let ([v (car info)])
          (cond [(eq? v jnil) (void)]
                [(jkw? v) (when (and (not splice?) (= n 0)) (fail "~a expects at least 1 argument, got 0" ($describe v)))]
                [(not splice?) (unless (= n 1) (fail "~a expects 1 argument, got ~a" ($describe v) n))]
                [(> n 1) (fail "~a expects 1 argument, got at least ~a" ($describe v) n)]))))
  (define (procedure-call-info v)
    (if (core-function? v)
        (let ([nm (core-function-name v)]) (and nm (hashtable-ref boot-fn-arities nm #f)))
        (let ([info (jkeys-fn-info v)] [m (procedure-arity-mask v)])
          (cond [info (vector (jfn-name v) (vector-ref info 0) (- (integer-length (logand m (- m))) 1) -1 'keys)]
                ;; Exact and &opt functions: a bounded mask.
                [(>= m 0) (let ([hi (- (integer-length m) 1)] [lo (- (integer-length (logand m (- m))) 1)])
                            (vector (jfn-name v) hi lo hi #f))]
                ;; & lowers to a rest argument: only the minimum is known.
                [else (let ([lo (- (integer-length (logand m (- m))) 1)]) (vector (jfn-name v) lo lo -1 #f))]))))
  ;; What Janet knows of a callee at compile time, or #f.
  (define (callee-const-info head env)
    (cond
      [(symbol? head)
       (cond
         [(bound? env head) (hashtable-ref const-call-info (assq head env) #f)]
         [redef? #f]
         [(and eval-env (jtable? ($get eval-env head)))
          (let* ([b ($get eval-env head)]
                 [v (and (jtable? b) (eq? ($get b ($kw "ref")) jnil) (not (jtruthy ($get b ($kw "macro"))))
                         (not (jtruthy ($get b ($kw "redef")))) ($get b ($kw "value")))])
            (cond [(not (jtable? b)) #f]
                  [(procedure? v) (procedure-call-info v)]
                  [(or (number? v) (string? v) (jkw? v) (boolean? v) (symbol? v)) (list v)]
                  [else #f]))]
         [(and (hashtable-ref (builtins) head #f) (not eval-isolated?) (not (shadowed-builtin env head)))
          (hashtable-ref boot-fn-arities head #f)]
         [else #f])]
      [(or (number? head) (string? head) (jkw? head) (boolean? head)) (list head)]
      [(procedure? head) (procedure-call-info head)]
      [(and (pair? head) (eq? (car head) 'quote) (pair? (cdr head)) (null? (cddr head)) (not (bound? env 'quote))
            (not (eq? (cadr head) jnil)) (not (procedure? (cadr head))))
       (list (cadr head))]
      [else #f]))
  ;; Calls Janet compiles but that fail when run: to a local def of a fn form, a fn form, or a
  ;; runtime builtin, with an argument count it cannot take. The arguments are evaluated, then
  ;; the call fails with Janet's message (vm.c, or janet_arity for a builtin), which Chez 9.5's
  ;; own arity error could not give (it does not name the count).
  (define local-call-info (make-weak-eq-hashtable))
  (define (note-local-fn! env name val)
    (let ([info (fn-form-arity val env)] [cell (assq name env)])
      (when (and info cell) (hashtable-set! local-call-info cell info))))
  (define (runtime-arity-mismatch head args env)
    (and (not (exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) args))
         (let ([n (length args)])
           (cond
             [(and (symbol? head) (bound? env head))
              (let ([info (hashtable-ref local-call-info (assq head env) #f)])
                (and info (or (< n (vector-ref info 2)) (and (>= (vector-ref info 3) 0) (> n (vector-ref info 3))))
                     (vector-ref info 1)))]
             [(fn-form-arity head env)
              => (lambda (info) (and (or (< n (vector-ref info 2)) (and (>= (vector-ref info 3) 0) (> n (vector-ref info 3))))
                                     (vector-ref info 1)))]
             [(and (symbol? head) (hashtable-ref (builtins) head #f) (not eval-isolated?) (not (shadowed-builtin env head))
                   (builtin-procedure? head))
              (let ([v (builtin-value head)])
                (and (procedure? v) (not (logbit? n (procedure-arity-mask v))) #t))]
             [else #f]))))
  (define (call-arity-check! head args env)
    (let ([info (callee-const-info head env)])
      (when info
        (let ([n (length (filter (lambda (a) (not (and (pair? a) (eq? (car a) 'splice)))) args))])
          (check-call-arity info n (exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) args))))))
  ;; Lints for a call, under compile with a lints array, to a &keys or &named function the
  ;; environment binds (compile.c janetc_call).
  (define (call-lints head args)
    (let* ([lints ($dyn ($kw "macro-lints"))]
           [b ($get eval-env head)]
           [f (and (jtable? b) ($get b ($kw "value")))]
           [info (and (jarray? lints) (procedure? f) (jkeys-fn-info f))])
      (when info
        (let* ([arity (vector-ref info 0)] [named (vector-ref info 1)] [n (length args)]
               [lint (lambda (fmt . xs) ($array/push lints (vector ($kw "normal") jnil jnil (apply format fmt xs))))])
          (when (and (> n arity) (odd? (- n arity)))
            (lint "odd number of named arguments to `~a` function ~a" (if named "&named" "&keys") ($describe f)))
          (when (and named (pair? named))
            (let loop ([ks (list-tail args (min n arity))])
              (when (pair? ks)
                (let ([k (car ks)])
                  (unless (or (and (jkw? k) (exists (lambda (m) ($= k m)) named)) (pair? k) (vector? k))
                    (lint "unused named argument ~a to function ~a" ($describe k) ($describe f))))
                (loop (if (pair? (cdr ks)) (cddr ks) '())))))))))
  (define (lower-call head args env)
    (define (splice? a) (and (pair? a) (eq? (car a) 'splice)))
    (when (and eval-env (symbol? head) (not (bound? env head)) (not (exists splice? args)))
      (call-lints head args))
    (let ([largs (map (lambda (a) (if (splice? a) #f (lower a env))) args)])
      (call-arity-check! head args env)
      (cond
        [(runtime-arity-mismatch head args env)
         => (lambda (expected)
              (let ([f (temp "f")])
                (let-values ([(ts binds) (bind-temps largs)])
                  `(let* ([,f ,(lower head env)] ,@binds)
                     ($arity-fail ,f ,(length args) ,@(if (fixnum? expected) (list expected) '()))))))]
        [(exists splice? args)
         ;; Janet evaluates the callee, then each argument left to right, but reads a bare
         ;; symbol's slot only when it pushes the arguments. Scheme's argument order is
         ;; unspecified, so other pieces are bound in order first and bare symbols (and
         ;; constants) are read last.
         (let* ([f (temp "f")]
                [pieces (map (lambda (a la)
                               (let* ([x (if (splice? a) (cadr a) a)]
                                      [code (if (splice? a) `($->list ,(lower x env)) `(list ,la))])
                                 (if (or (symbol? x) (number? x) (string? x) (jkw? x) (boolean? x) (eq? x jnil))
                                     (cons code #f)
                                     (let ([t (temp "a")]) (cons t `[,t ,code])))))
                             args largs)])
           `(let* ([,f ,(lower head env)] ,@(filter values (map cdr pieces)))
              ($apply ,f (append ,@(map car pieces) '()))))]
        [(and (symbol? head) (not (bound? env head)) (not eval-isolated?) (assq head fast-ops) (= (length args) 2)
              (not (shadowed-builtin env head)))
         (let* ([a (temp "x")] [b (temp "y")] [spec (cdr (assq head fast-ops))] [fast (if (eq? head '*) `(jmul ,a ,b) `(,(car spec) ,a ,b))])
           ;; A bare variable is read when Janet pushes the operands, after the other one is
           ;; evaluated: (+ x (do (set x 1) x)) is 2.
           `(let* ,(if (and (simple? (car largs)) (not (simple? (cadr largs))))
                       `([,b ,(cadr largs)] [,a ,(car largs)])
                       `([,a ,(car largs)] [,b ,(cadr largs)]))
              (if (and (fixnum? ,a) (fixnum? ,b)) ,(if (and (cdr spec) (not (eq? head '*))) `(jnorm ,fast) fast) (,(rt-name head) ,a ,b))))]
        ;; (+ a b c ...) is Janet's left fold of binary ops over the already evaluated arguments,
        ;; so each step gets the binary fast path. (- 0) is -0.0 in Janet, so zero takes the runtime path.
        [(and (symbol? head) (memq head '(+ - *)) (not (bound? env head)) (not eval-isolated?)
              (not (shadowed-builtin env head)) (or (> (length args) 2) (and (eq? head '-) (= (length args) 1))))
         (let-values ([(ts binds) (bind-temps largs)])
           (if (null? (cdr ts))
               `(let* ,binds (if (and (fixnum? ,(car ts)) (not (fx= ,(car ts) 0))) (- ,(car ts)) ($- ,(car ts))))
               `(let* ,binds
                  ,(fold-left (lambda (acc t)
                                (let ([x (temp "x")])
                                  `(let ([,x ,acc])
                                     (if (and (fixnum? ,x) (fixnum? ,t)) ,(if (eq? head '*) `(jmul ,x ,t) `(jnorm (,head ,x ,t))) (,(rt-name head) ,x ,t)))))
                              (car ts) (cdr ts)))))]
        [(and (symbol? head) (not (bound? env head)) (hashtable-ref (builtins) head #f) (not eval-isolated?) (builtin-procedure? head)
              (not (shadowed-builtin env head)))
         ;; %bcall gives calls of runtime builtins the trace/debug/fbreak entry hook that
         ;; compiled named functions have (see lower-program).
         (let-values ([(ts binds) (bind-temps largs)])
           `(%bcall ,(rt-name head) ,(symbol->string head) ,binds ,ts))]
        [(and (symbol? head) (eq? (kind env head) 'fn))
         (note-ref! env head)
         (let ([call (ordered (mangle head) largs)] [info (or (callee-const-info head env) (hashtable-ref local-call-info (assq head env) #f))]
               [n (length args)])
           ;; Omitted &opt arguments are passed as nil, so the call is to the function's body and
           ;; keeps its position: Chez would inline the clause that adds them, call and all.
           (if (and (vector? info) (< n (vector-ref info 3)) (>= n (vector-ref info 2)))
               (let ([pads (make-list (- (vector-ref info 3) n) '(void))])
                 (let pad ([c call])
                   (if (eq? (car c) 'let*)
                       `(let* ,(cadr c) ,(pad (caddr c)))
                       `(%opt-call ,(car c) ,pads ,@(cdr c)))))
               call))]
        [else
         ;; Unknown callee: a procedure, or a data structure/keyword used as a lookup.
         (let ([f (temp "f")])
           (let-values ([(ts binds) (bind-temps largs)])
             `(let* ([,f ,(lower head env)] ,@binds)
                (if (procedure? ,f) (,f ,@ts) ($apply-ds ,f (list ,@ts))))))])))

  ;; ---- special forms -----------------------------------------------------------------------
  ;; Under compile with a lints array, an if whose condition is a constant reports the branch it
  ;; never takes, as specials.c janetc_if/janetc_throwaway do (strict level). Constants are
  ;; literals, quoted forms and, inside a function, (def name constant).
  (define (constant-cond x env)
    (cond [(or (eq? x jnil) (eq? x #f)) 'false]
          [(or (boolean? x) (number? x) (string? x) (jkw? x)) 'true]
          [(and (pair? x) (eq? (car x) 'quote) (pair? (cdr x)) (not (bound? env 'quote)))
           (if (or (eq? (cadr x) jnil) (eq? (cadr x) #f)) 'false 'true)]
          [(and (pair? x) (eq? (car x) 'def) (> fn-depth 0) (not (bound? env 'def))
                (= (length x) 3) (symbol? (cadr x)))
           (constant-cond (caddr x) env)]
          [else #f]))
  (define (dead-code-lint! c branches env)
    (when eval-env
      (let ([lints ($dyn ($kw "macro-lints"))] [k (constant-cond c env)])
        (when (and k (jarray? lints))
          (let ([dead (if (eq? k 'true)
                          (if (pair? (cdr branches)) (cadr branches) jnil)
                          (car branches))])
            (unless (eq? dead jnil)
              ($array/push lints (vector ($kw "strict") jnil jnil
                                         (format "dead code, consider removing ~a" ($describe dead))))))))))
  (define (lower-set target val env)
    (cond
      [(symbol? target)
       (if (bound? env target)
           (begin
             (when (hashtable-ref const-cells (assq target env) #f) (fail "cannot set constant"))
             (note-ref! env target)
             (let ([t (temp "v")])
               `(let ([,t ,(lower val env)])
                  ,(cond [(eq? (kind env target) 'ref) `(%ref-set! ,(mangle target) ,t)]
                         [(cell? env target) `(jcell-set! ,(mangle target) ,t)]
                         [else `(set! ,(mangle target) ,t)])
                  ,t)))
           ;; A var of a module required at run time, or a top-level var under eval: its
           ;; environment entry's :ref array holds the value.
           (let ([e (cond [(and (not free-symbol-hook) (runtime-prefixed? target)) 'module]
                          [(and (not free-symbol-hook) (memq target late-names)) 'late]
                          [(and (jtable? eval-env) ($get eval-env target))
                           => (lambda (e) (and (jtable? e) (jarray? ($get e ($kw "ref"))) e))]
                          [else #f])]
                 [t (temp "v")])
             (unless e (fail "unknown symbol ~a" target))
             `(let ([,t ,(lower val env)])
                ,(if (symbol? e) `(,(if (eq? e 'module) 'jmodule-set! 'jlate-set!) ',target ,t) `($put ',($get e ($kw "ref")) 0 ,t))
                ,t)))]
      [(and short-fn-body? (pair? target) (memq (car target) '(++ -- += -= *= /=)) (not (bound? env (car target))))
       (fail "expected 2 element tuple for l-value to set")]
      [(and (pair? target) (= (length target) 2))
       (let ([t (temp "v")])
         `(let ([,t ,(lower val env)]) ($put ,(lower (car target) env) ,(lower (cadr target) env) ,t) ,t))]
      [(or (pair? target) (vector? target)) (fail "expected 2 element tuple for l-value to set")]
      [else (fail "expected symbol or tuple for l-value to set")]))

  (define (lower-loop-body pat body env)
    (let ([v (temp "it")])
      (let-values ([(binds names) (destructure pat v env)])
        ;; The body is not a tail call of the lambda, whose frame holds its position.
        `(lambda (,v) (let* ,binds ,(while-fn (lower-body body (extend env names))) (void))))))

  ;; Each test's defs are visible in the rest of the cond, which nests in its false branch.
  (define (lower-cond clauses env)
    (cond [(null? clauses) '(void)]
          [(null? (cdr clauses)) (lower (car clauses) env)]
          [else (with-scope-defs (car clauses) env
                  (lambda (env)
                    `(if ,(truthy (lower (car clauses) env)) ,(lower (cadr clauses) env)
                         ,(lower-cond (cddr clauses) env))))]))

  (define (thread form args env last?) (lower (thread-form args last?) env))
  (define (thread-form args last?)
    (fold-left (lambda (acc step)
                        (cond [(pair? step)
                               ;; keep-syntax!: the call keeps the step's position.
                               (let ([x (if last? (append step (list acc)) (cons* (car step) acc (cdr step)))] [m (sourcemap-of step)])
                                 (when m ($tuple/setmap x (car m) (cdr m)))
                                 x)]
                              [else (list step acc)]))
                      (car args) (cdr args)))
  ;; boot.janet import*: runs the module (cached by resolved path unless :fresh) and merges its
  ;; public bindings into the current environment under the prefix (:as, :prefix, or the file's stem).
  (define module-cache (make-hashtable string-hash string=?))
  (define ($import* path . args)
    (let* ([opt (lambda (k) (let loop ([a args]) (cond [(or (null? a) (null? (cdr a))) jnil]
                                                        [(and (jkw? (car a)) (string=? (jkw-name (car a)) k)) (cadr a)]
                                                        [else (loop (cddr a))])))]
           [menv (require-1 path (jtruthy (opt "fresh")))]
           [prefix (cond [(jtruthy (opt "as")) (string-append ($string (opt "as")) "/")]
                         [(jtruthy (opt "prefix")) ($string (opt "prefix"))]
                         [else (let* ([base (path-root (path-last (path-string path)))]) (string-append base "/"))])]
           [env ($curenv)])
      (vector-for-each
        (lambda (k)
          (let ([e ($get menv k)])
            (when (and (symbol? k) (jtable? e) (not (jtruthy ($get e ($kw "private")))))
              (let ([t ($make-table)])
                ($table/setproto t e)
                (unless (jtruthy (opt "export")) ($put t ($kw "private") #t))
                ($put env (string->symbol (string-append prefix (symbol->string k))) t)))))
        (hashtable-keys menv))
      env))
  ;; boot.janet module/find over its default module/paths: @dyn/x, ./x relative to the
  ;; current file, /abs, and bare names under (dyn *syspath*), each as x.janet or x/init.janet;
  ;; then janetc's build-time search (JANET_PATH, cwd).
  (define (find-module path)
    (let* ([p (path-string path)]
           [has? (lambda (pre) (and (>= (string-length p) (string-length pre)) (string=? pre (substring p 0 (string-length pre)))))]
           [templates (cond [(has? "@") '(":@all:.janet" ":@all:/init.janet")]
                            [(has? ".") '(":cur:/:all:.janet" ":cur:/:all:/init.janet" ":all:")]
                            ;; As check-project-relative: /x names x under the working directory.
                            [(has? "/") '(".:all:.janet" ".:all:/init.janet" ":all:")]
                            [else '(":sys:/:all:.janet" ":sys:/:all:/init.janet")])]
           [cands (map (lambda (t) ($string ($module/expand-path p t))) templates)])
      (or (find (lambda (f) (and (file-exists? (jnative f)) (not (file-directory? (jnative f))))) cands)
          (and (not (has? "/")) (let ([f (resolve-module p ".")]) (and (file-exists? f) f)))
          ($error ($string "could not find module " p ":\n    "
                           (apply string-append (let loop ([c cands]) (cond [(null? c) '()] [(null? (cdr c)) (list (car c))]
                                                                            [else (cons* (car c) "\n    " (loop (cdr c)))]))))))))
  ;; boot.janet require-1: the module's environment, from (dyn *module-cache*) unless fresh.
  (define module-loading (make-hashtable string-hash string=?))
  (define (require-1 path fresh?)
    (let* ([file (find-module path)]
           [mc ($dyn ($kw "module-cache"))])
      (cond [(and (not fresh?) (if (jtable? mc) (let ([e ($get mc file)]) (and (jtable? e) e)) (hashtable-ref module-cache file #f)))]
            [(hashtable-ref module-loading file #f) ($error ($string "circular dependency " file " detected"))]
            [else (let ([e (dynamic-wind (lambda () (hashtable-set! module-loading file #t))
                                         (lambda () (if (and native-loader (string=? (path-extension file) native-ext))
                                                        (native-loader file)
                                                        ($dofile file)))
                                         (lambda () (hashtable-delete! module-loading file)))])
                    (if (jtable? mc) ($put mc file e) (hashtable-set! module-cache file e))
                    e)])))
  (define ($require path . args)
    (require-1 path (let loop ([a args]) (cond [(or (null? a) (null? (cdr a))) #f]
                                               [(and (jkw? (car a)) (string=? (jkw-name (car a)) "fresh")) (jtruthy (cadr a))]
                                               [else (loop (cddr a))]))))

  ;; (loop [bindings & modifiers] body): rewritten into the internal loops below. Each binding
  ;; level that a :while/:until/:iterate may cut short is wrapped in an escape (%%block).
  (define (loop-forms specs body)
    (define (modifier? x name) (and (jkw? x) (string=? (jkw-name x) name)))
    (define (needs-exit? verb rest)
      (or (modifier? verb "iterate")
          (let scan ([r rest])
            (and (pair? r) (jkw? (car r)) (pair? (cdr r))
                 (or (modifier? (car r) "while") (modifier? (car r) "until") (scan (cddr r)))))))
    ;; As range-template, the bounds are a tuple, bracketed or parenthesized: a one-term :range
    ;; counts up from 0, a one-term :down counts down to 0.
    ;; A nil limit compares as in janet_compare (numbers sort below nil), so an ascending
    ;; range never ends and a descending one is empty.
    (define (range-loop pat arg cmp op inner)
      (let* ([bounds (cond [(vector? arg) (vector->list arg)] [(pair? arg) arg] [else (list arg)])]
             [bounds (if (= (length bounds) 1)
                         (if (memq cmp '(> >=)) (list (car bounds) 0) (cons 0 bounds))
                         bounds)]
             [i (jgensym)])
        ;; As for-template, each iteration binds pat afresh, so closures capture its value.
        `(%%range ,i ,(car bounds) ,(cadr bounds) ,(if (pair? (cddr bounds)) (caddr bounds) 1)
                  ,cmp ,op ,(cond [(number? (cadr bounds)) 'num] [(memq cmp '(< <=)) #t] [else #f])
                  (do (def ,pat ,i) ,inner))))
    (let lvl ([specs specs] [block #f])
      (cond
        [(null? specs) `(do ,@body)]
        [(jkw? (car specs))
         (when (null? (cdr specs)) (fail "loop: modifier ~a needs an argument" ($describe (car specs))))
         (let* ([arg (cadr specs)] [rest (lvl (cddr specs) block)] [name (jkw-name (car specs))]
                [exit (lambda () (unless block (fail "loop: :~a before any binding" name)) `(%%exit ,block))])
           (case (string->symbol name)
             [(while) `(if ,arg ,rest ,(exit))]
             [(until) `(if ,arg ,(exit) ,rest)]
             [(let) `(let ,arg ,rest)]
             [(before) `(do ,arg ,rest)]
             [(after) `(do ,rest ,arg)]
             [(repeat) `(%%repeat ,arg ,rest)]
             [(when) `(when ,arg ,rest)]
             [(unless) `(unless ,arg ,rest)]
             [else (fail "loop: unknown modifier :~a" name)]))]
        [else
         (unless (and (pair? (cdr specs)) (pair? (cddr specs)) (jkw? (cadr specs)))
           (fail "loop: expected `binding :verb object`"))
         (let* ([pat (car specs)] [verb (cadr specs)] [arg (caddr specs)] [rest (cdddr specs)]
                [blk (and (needs-exit? verb rest) (jgensym))]
                [inner (lvl rest (or blk block))]
                [form (case (string->symbol (jkw-name verb))
                        [(in) `(%%each ,pat ,arg ,inner)]
                        [(keys) `(%%eachk ,pat ,arg ,inner)]
                        [(pairs) `(%%eachp ,pat ,arg ,inner)]
                        [(range) (range-loop pat arg '< '+ inner)]
                        [(range-to) (range-loop pat arg '<= '+ inner)]
                        [(down) (range-loop pat arg '> '- inner)]
                        [(down-to) (range-loop pat arg '>= '- inner)]
                        [(iterate) `(%%while #t (def ,pat ,arg) (if (nil? ,pat) (%%exit ,blk) ,inner))]
                        [else (fail "loop: unknown verb ~a" ($describe verb))])])
           (if blk `(%%block ,blk ,form) form))])))

  ;; (match x pattern body ... default?): symbols bind (_ ignores), (@ x) compares with x,
  ;; (pattern guard ...) adds conditions, 'x is a literal, tuples and arrays match indexed values
  ;; at least as long (exactly with a trailing $, & r binds the rest),
  ;; structs match dictionaries holding every key; anything else is compared with =.
  (define (lower-match a env)
    (let ([v (temp "m")])
      `(let ([,v ,(lower (car a) env)])
         ,(let clauses ([cs (cdr a)])
            (cond
              [(null? cs) '(void)]
              [(null? (cdr cs)) (lower (car cs) env)]
              [else
               (let ([nxt (temp "next")])
                 `(let ([,nxt (lambda () ,(clauses (cddr cs)))])
                    ,(parameterize ([match-bound '()])
                       (match-pat (car cs) v env (lambda (env2) (lower (cadr cs) env2)) `(,nxt)))))])))))
  ;; Symbols bound so far in the pattern being lowered: a repeated one must equal its first binding.
  (define match-bound (make-parameter '()))

  (define (match-pat pat v env k fail-expr)
    (cond
      [(eq? pat '_) (k env)]
      [(and (symbol? pat) (memq pat (match-bound)))
       `(if ($= ,v ,(mangle pat)) ,(k env) ,fail-expr)]
      [(symbol? pat)
       (match-bound (cons pat (match-bound)))
       `(let ([,(mangle pat) ,v]) ,(k (extend env (list pat))))]
      [(and (pair? pat) (eq? (car pat) '@))
       `(if ($= ,v ,(lower (cadr pat) env)) ,(k env) ,fail-expr)]
      [(and (pair? pat) (eq? (car pat) 'quote) (= (length pat) 2))
       `(if ($= ,v ,(lower pat env)) ,(k env) ,fail-expr)]
      [(and (pair? pat) (>= (length pat) 2))
       (match-pat (car pat) v env
                  (lambda (env2)
                    `(if (and ,@(map (lambda (p) (truthy (lower p env2))) (cdr pat))) ,(k env2) ,fail-expr))
                  fail-expr)]
      [(or (vector? pat) (jarray? pat))
       ;; As boot.janet: `& r` binds the remaining elements as a tuple, a trailing `$` demands
       ;; the exact length; otherwise the value must be at least as long as the pattern.
       (let* ([ps (if (vector? pat) (vector->list pat) ($->list pat))]
              [fixed (let loop ([p ps]) (if (or (null? p) (memq (car p) '(& $))) '() (cons (car p) (loop (cdr p)))))]
              [tail (list-tail ps (length fixed))]
              [rest (and (pair? tail) (eq? (car tail) '&)
                         (if (and (= (length tail) 2) (symbol? (cadr tail))) (cadr tail)
                             (fail "match: expected a single symbol following & in pattern")))]
              [exact (and (pair? tail) (eq? (car tail) '$)
                          (or (null? (cdr tail)) (fail "match: expected $ to be last symbol in pattern")))]
              [n (length fixed)])
         `(if (and (or (vector? ,v) (pair? ,v) (null? ,v) (jarray? ,v)) (,(if exact '= '>=) ($length ,v) ,n))
              ,(let elems ([ps fixed] [i 0] [env env])
                 (if (null? ps)
                     (if rest
                         (let ([t (temp "m")]) `(let ([,t ($slice-from ,v ,n)]) ,(match-pat rest t env k fail-expr)))
                         (k env))
                     (let ([t (temp "m")])
                       `(let ([,t ($get ,v ,i)])
                          ,(match-pat (car ps) t env (lambda (env2) (elems (cdr ps) (+ i 1) env2)) fail-expr)))))
              ,fail-expr))]
      [(jstruct? pat)
       `(if (hashtable? ,v)
            ,(let entries ([kv (sorted-kvs pat)] [env env])
               (if (null? kv)
                   (k env)
                   (let ([t (temp "m")])
                     `(let ([,t ($get ,v ,(lower (car kv) env))])
                        (if (eq? ,t (void)) ,fail-expr
                            ,(match-pat (cadr kv) t env (lambda (env2) (entries (cddr kv) env2)) fail-expr))))))
            ,fail-expr)]
      [else `(if ($= ,v ,(lower pat env)) ,(k env) ,fail-expr)]))

  (define (lower-while a env)
    (let ([lp (temp "loop")])
      (while-fn `(let ,lp () (if ,(truthy (lower (car a) env)) (begin ,(lower-body (cdr a) env) (,lp)) (void))))))
  ;; specials.c janetc_while: a loop that creates a closure is compiled as a function named
  ;; while, called where the loop stands. Here it is the same code, whose calls get that frame.
  (define (while-fn code)
    (if (and fn-source-marks? (not ct-lowering?)
             (let has-fn? ([e code])
               (and (pair? e) (not (eq? (car e) 'quote))
                    (or (eq? (car e) '%tf-fn) (has-fn? (car e)) (has-fn? (cdr e))))))
        `(%while ,(if cur-map (car cur-map) 0) ,(if cur-map (cdr cur-map) 0) ,code)
        code))
  ;; A loop of the Janet-visible counter i from init (Scheme code) while (cmp i end), stepping
  ;; by (op i step); end and step are Scheme variables, or step is the literal 1. While i and end
  ;; are fixnums the test and step are inline fixnum ops: a normalized fixnum is within 2^53, so
  ;; fx+/fx- cannot overflow, and with a step of 1 the next i stays between i and end, so needs no
  ;; jnorm. Other bounds (flonums, NaN, nil, non-numbers) take the runtime comparison and $+/$-.
  (define (counted-loop i init end step cmp op nil-end body env)
    (let* ([lp (temp "loop")] [mi (mangle i)]
           [fxcmp (cdr (assq cmp '((< . fx<) (<= . fx<=) (> . fx>) (>= . fx>=))))]
           [rtcmp (cdr (assq cmp '((< . $<) (<= . $<=) (> . $>) (>= . $>=))))]
           [slow `(,rtcmp ,mi ,end)]
           [slow (if (eq? nil-end 'num) slow `(if ($nil? ,end) ,nil-end ,slow))]
           [rtop (if (eq? op '+) '$+ '$-)] [fxop (if (eq? op '+) 'fx+ 'fx-)]
           [next (if (eqv? step 1)
                     `(if (and (fixnum? ,mi) (fixnum? ,end)) (,fxop ,mi 1) (,rtop ,mi 1))
                     `(if (and (fixnum? ,mi) (fixnum? ,step)) (jnorm (,fxop ,mi ,step)) (,rtop ,mi ,step)))])
      `(let ,lp ([,mi ,init])
         (if (if (and (fixnum? ,mi) (fixnum? ,end)) (,fxcmp ,mi ,end) ,slow)
             (begin ,(while-fn (lower body (extend env (list i)))) (,lp ,next))
             (void)))))
  (define (lower-repeat a env)
    (let ([lp (temp "loop")] [i (temp "i")] [n (temp "n")])
      `(let ([,n ,(lower (car a) env)])
         (let ,lp ([,i 0]) (if ($< ,i ,n) (begin ,(while-fn (lower-body (cdr a) env)) (,lp (+ ,i 1))) (void))))))
  (define (lower-each name a env)
    `(,name ,(lower (cadr a) env) ,(lower-loop-body (car a) (cddr a) env)))

  ;; Janet's special forms (specials.c) win over local bindings in head position.
  (define core-specials '(def var fn do if quote quasiquote unquote splice set break while upscope))
  (define (special name)
    (case name
      [(quote) (lambda (a env) (quote-data (car a) env #f))]
      [(quasiquote) (lambda (a env) (quote-data (car a) env #t))]
      [(short-fn) (lambda (a env) (lower-short-fn (car a) env))]
      [(fn) (lambda (a env) (lower-fn (cons 'fn a) env))]
      [(do) (lambda (a env) (lower-body a env))]
      [(def var def- var-) (lambda (a env) (expr-def (cons name a) env))]
      [(defn defmacro defn- defmacro- import use)
       (lambda (a env) (lower-body (list (cons name a)) env))]
      [(upscope) (lambda (a env) (lower-body a env))]
      ;; Placed by lower-program between the prelude and the program's forms.
      [(|janetc user code|) (lambda (a env) (set! fn-source-marks? #t) (set! ref-vars? ref-vars-wanted) (set! interp-fibers? interp-wanted) '(void))]
      ;; Placed before the import* of a native module; the driver links (janet cmod) for it.
      [(|janetc native module|) (lambda (a env) '(jcmod-install!))]
      ;; Emitted after the prelude definitions a program uses: (janetc register-core name)
      ;; puts the prelude function in the core registry under its Janet name (see
      ;; jregister-core! in the runtime). The space keeps the form unspellable in Janet source.
      [(|janetc register-core|) (lambda (a env) `(jregister-core! ',(car a) ,(lower (car a) env)))]
      ;; Installs boot.janet's macros for macex1 and dyn, in this process too, where macros of
      ;; the program (or, under runtime eval, the running code) may call macex.
      [(|janetc boot-macros|)
       (lambda (a env)
         (ct-eval `(jboot-macros! (,(mangle boot-macros-name))))
         `(jboot-macros! (,(mangle boot-macros-name))))]
      ;; A prelude function's call that boot.janet makes as a tail call (stack traces).
      [(%%tail) (lambda (a env) (let ([e (lower (car a) env)]) (if (> fn-depth 0) `(%at 0 0 ,e) e)))]
      ;; boot.janet: (as-macro f & args) is (f ;args), expanded at compile time. f is a macro's
      ;; function value, typically a macro unquoted into a template: (as-macro ,assert x).
      [(as-macro)
       (lambda (a env)
         (let ([f (cond [(procedure? (car a)) (car a)]
                        ;; boot.janet calls f itself: a symbol called with arguments looks up its
                        ;; argument (a macro's name is not resolved), as real Janet fails here.
                        [(and (symbol? (car a)) (pair? (cdr a)))
                         (fail "(macro) expected string, symbol, keyword, array, tuple, table, struct or buffer, got ~a" ($describe (cadr a)))]
                        [(and (symbol? (car a)) (hashtable-ref macros (car a) #f))]
                        [else (fail "as-macro: ~a is not a macro or compile-time function" ($describe (car a)))])])
           ;; A core macro janetc lowers itself: as if named.
           (cond [(or (jboot-macro-name f) (hashtable-ref core-expander-names f #f))
                  => (lambda (n)
                       (cond [(hashtable-ref macros n #f) (lower (apply f (cdr a)) env)]
                             [(special-macro? n) ((special n) (cdr a) env)]
                             [else (lower (apply f (cdr a)) env)]))]
                 [else (lower (macro-result (apply f (cdr a))) env)])))]
      ;; A def in the condition is visible in both branches (specials.c janetc_if condscope).
      [(if) (lambda (a env)
              (dead-code-lint! (car a) (cdr a) env)
              (with-scope-defs (car a) env
                (lambda (env)
                  `(if ,(truthy (lower (car a) env)) ,(lower (cadr a) env)
                       ,(if (pair? (cddr a)) (lower (caddr a) env) '(void))))))]
      [(when) (lambda (a env) `(if ,(truthy (lower (car a) env)) ,(lower-body (cdr a) env) (void)))]
      [(unless) (lambda (a env) `(if ,(truthy (lower (car a) env)) (void) ,(lower-body (cdr a) env)))]
      [(cond) (lambda (a env) (lower-cond a env))]
      [(case) (lambda (a env)
                (let ([t (temp "c")])
                  `(let ([,t ,(lower (car a) env)])
                     ,(let loop ([cs (cdr a)])
                        (cond [(null? cs) '(void)]
                              [(null? (cdr cs)) (lower (car cs) env)]
                              [else `(if ($= ,t ,(lower (car cs) env)) ,(lower (cadr cs) env) ,(loop (cddr cs)))])))))]
      [(match) lower-match]
      [(and) (lambda (a env)
               (let loop ([a a])
                 (cond [(null? a) #t] [(null? (cdr a)) (lower (car a) env)]
                       [else (let ([t (temp "t")]) `(let ([,t ,(lower (car a) env)]) (if (jtruthy ,t) ,(loop (cdr a)) ,t)))])))]
      [(or) (lambda (a env)
              (let loop ([a a])
                (cond [(null? a) '(void)] [(null? (cdr a)) (lower (car a) env)]
                      [else (let ([t (temp "t")]) `(let ([,t ,(lower (car a) env)]) (if (jtruthy ,t) ,t ,(loop (cdr a)))))])))]
      [(let) (lambda (a env)
               (let ([bs (tuple-items (car a))])
                 (lower-body (let loop ([bs bs]) (if (null? bs) (cdr a) (cons `(def ,(car bs) ,(cadr bs)) (loop (cddr bs)))))
                             env)))]
      [(set) (lambda (a env) (lower-set (car a) (cadr a) env))]
      [(++ --) (lambda (a env) (lower-set (car a) (list (if (eq? name '++) '+ '-) (car a) 1) env))]
      [(+= -= *= /=) (lambda (a env)
                       (lower-set (car a) (list (string->symbol (substring (symbol->string name) 0 1)) (car a) (cadr a)) env))]
      ;; User-facing loops own `break`; the %% variants are the targets of `loop` rewriting and do not.
      [(while) (lambda (a env) (with-break (cdr a) (lambda () (with-scope-defs (car a) env (lambda (env) (lower-while a env))))))]
      [(%%while) lower-while]
      [(repeat) (lambda (a env) (with-break (cdr a) (lambda () (lower-repeat a env))))]
      [(%%repeat) lower-repeat]
      [(for) (lambda (a env)
               (with-break (cdddr a)
                 (lambda ()
                   (let ([e (temp "end")])
                     `(let ([,e ,(lower (caddr a) env)])
                        ,(counted-loop (car a) (lower (cadr a) env) e 1 '< '+ 'num (cons 'do (cdddr a)) env))))))]
      ;; (%%range i start end step cmp op nil-end body), from range-loop. nil-end is the test's
      ;; value for a nil end, or num when end is a number literal.
      [(%%range) (lambda (a env)
                   (apply (lambda (i start end step cmp op nil-end body)
                            (let ([i0 (temp "i")] [e (temp "end")] [s (temp "step")])
                              `(let* ([,i0 ,(lower start env)] [,e ,(lower end env)]
                                      [,s ,(if (eqv? step 1) 1 (lower step env))])
                                 ,(let ([lp (counted-loop i i0 e (if (eqv? step 1) 1 s) cmp op nil-end body env)])
                                    ;; for-var-template runs the loop only for a step above 0
                                    ;; (`:down` subtracts it), checked once unless it is a
                                    ;; positive number literal.
                                    (if (and (real? step) (> step 0)) lp `(if ($> ,s 0) ,lp (void)))))))
                          a))]
      [(each eachk eachp)
       (lambda (a env) (with-break (cddr a) (lambda () (lower-each (rt-name name) a env))))]
      [(%%each) (lambda (a env) (lower-each '$each a env))]
      [(%%eachk) (lambda (a env) (lower-each '$eachk a env))]
      [(%%eachp) (lambda (a env) (lower-each '$eachp a env))]
      [(%%block) (lambda (a env)
                   `(call/1cc (lambda (,(mangle (car a))) ,(lower-body (cdr a) (extend env (list (car a)) 'block)))))]
      [(%%exit) (lambda (a env) `(,(mangle (car a)) (void)))]
      [(break) (lambda (a env)
                 (unless break-target (fail "break outside of a loop or function"))
                 `(,break-target ,(if (pair? a) (lower (car a) env) '(void))))]
      [(loop) (lambda (a env)
                (with-break (cdr a)
                  (lambda () `(begin ,(lower (loop-forms (tuple-items (car a)) (cdr a)) env) (void)))))]
      [(seq) (lambda (a env)
               (let ([acc (jgensym)])
                 (lower `(do (def ,acc (array)) (loop ,(car a) (array/push ,acc (do ,@(cdr a)))) ,acc) env)))]
      [(generate) (lambda (a env) (lower `(fiber/new (fn ,($kw "generate") #() (loop ,(car a) (yield (do ,@(cdr a)))))) env))]
      [(coro) (lambda (a env) (lower `(fiber/new (fn ,($kw "coro") #() ,@a)) env))]
      ;; boot.janet: (ev/spawn & body) is (ev/go (fn [&] ;body)); ev/do-thread and ev/spawn-thread
      ;; are (ev/thread (fn [&] ;body)), the latter with :n. ev/gather is a prelude macro.
      [(ev/spawn) (lambda (a env) (lower `(ev/go (fn ,($kw "spawn") #() ,@a)) env))]
      [(ev/do-thread) (lambda (a env) (lower `(ev/thread (fn ,($kw "do-thread") #() ,@a)) env))]
      [(ev/spawn-thread) (lambda (a env) (lower `(ev/thread (fn ,($kw "spawn-thread") #() ,@a) ,jnil ,($kw "n")) env))]
      ;; (try body ([err fib] catch...)): err and fib are optional. Without fib the error is
      ;; caught in place; with fib the body runs in a fiber, as boot.janet's try does, so fib
      ;; names the fiber that raised.
      [(try) (lambda (a env)
               (let* ([handler (cadr a)]
                      [bind (let ([b (and (pair? handler) (car handler))])
                              (cond [(vector? b) (vector->list b)]
                                    [(pair? b) b]
                                    [(jarray? b) ($->list b)]
                                    [else (fail "try: the first element of the catch form must be a tuple")]))])
                 (if (and (pair? bind) (pair? (cdr bind)))
                     (let ([r (jgensym)] [f (jgensym)])
                       (lower `(let #(,f (fiber/new (fn ,($kw "try") #() ,(car a)) ,($kw "ie")) ,r (resume ,f))
                                 (if (= (fiber/status ,f) ,($kw "error"))
                                   (do (def ,(car bind) ,r) (def ,(cadr bind) ,f) ,@(cdr handler))
                                   ,r))
                              env))
                     (let ([v (temp "t")])
                       (let-values ([(binds names) (if (pair? bind) (destructure (car bind) `(jcaught-value ,v) env) (values '() '()))])
                         `(let ([,v ,(try-call `(fn ,($kw "try") #() ,(car a)) env #f)])
                            (if (jcaught? ,v)
                                (let* ,binds ,(lower-body (cdr handler) (extend env names)))
                                ,v)))))))]
      ;; (%%guarded (fn ...) [always...] [on-error...]), from defer, edefer, with and with-dyns
      ;; (prelude.janet): boot.janet runs the function in a fiber, whose error it propagates
      ;; after the forms; here it runs in place, and an error keeps its stack trace.
      [(%%guarded)
       (lambda (a env)
         (let ([v (temp "t")])
           `(let ([,v ,(try-call (car a) env #t)])
              ,(lower-body (tuple-items (cadr a)) env)
              (if (jcaught? ,v) (begin ,(lower-body (tuple-items (caddr a)) env) (jrethrow ,v)) ,v))))]
      [(-> ->>) (lambda (a env) (thread name a env (eq? name '->>)))]
      [(comment) (lambda (a env) '(void))]
      [else #f]))

  ;; Calls (fn :name [] body...), giving its value or a jcaught holding the error it raised
  ;; (which jrethrow may raise again when again? is true). The
  ;; call is the frame of what is a fiber's resume in Janet (%try-call, lower-program). The
  ;; function is only a frame: it is never a value, and its locals and closures are those of
  ;; the code around it (fn-depth, activation tokens and recorded sources do not see it).
  (define (try-call f env again?)
    (let* ([l (if cur-map (car cur-map) 0)] [c (if cur-map (cdr cur-map) 0)]
           [body (cdddr f)]
           [code (fluid-let ([break-target #f]) (with-break body (lambda () (lower-body body env))))])
      `(%try-call ,l ,c
         (letrec ([%jtry (%tf-fn ,(jkw-name (cadr f))
                                 ,(and fn-source-marks? (not ct-lowering?) (string? fn-source-file) fn-source-file)
                                 %jtry %jtry (lambda () (%pos ,l ,c ,code)))])
           %jtry)
         ,again?)))

  ;; ---- program -----------------------------------------------------------------------------------
  ;; Lowers a whole file to `(jmain (lambda () ...))`, with keywords hoisted. `dir` is where
  ;; relative imports resolve.
  ;; ---- prelude ----------------------------------------------------------------------------
  ;; Prelude definitions the program needs: those whose names it (or a module it imports, or
  ;; another needed prelude definition) mentions and does not define itself. Mentions are
  ;; found syntactically, so a local binding that shadows a prelude name only costs code size.
  (define (prelude-forms prelude forms dir)
    (let ([index (make-eq-hashtable)] [seen-files (make-hashtable string-hash string=?)]
          [mentioned (make-eq-hashtable)] [own (make-eq-hashtable)] [needed (make-eq-hashtable)])
      (define (walk x k)
        (cond [(symbol? x) (k x)]
              [(pair? x) (walk (car x) k) (walk (cdr x) k)]
              [(vector? x) (vector-for-each (lambda (e) (walk e k)) x)]
              [(jarray? x) (for-each (lambda (e) (walk e k)) ($->list x))]
              [(hashtable? x) (let-values ([(ks vs) (hashtable-entries x)])
                                (vector-for-each (lambda (e) (walk e k)) ks)
                                (vector-for-each (lambda (e) (walk e k)) vs))]))
      ;; Private prelude helpers get unspellable names, so programs can reuse those names.
      (let ([m (make-eq-hashtable)])
        (for-each (lambda (f) (when (and (pair? f) (eq? (car f) 'defn-))
                                (hashtable-set! m (cadr f) (string->symbol (format "prelude private ~a" (cadr f))))))
                  prelude)
        (set! prelude (map (lambda (f) (let ([g (rename-syms f m)]) (if (and (pair? g) (eq? (car g) 'defn-)) (cons 'defn (cdr g)) g)))
                           prelude)))
      (for-each (lambda (f) (for-each (lambda (n) (hashtable-set! index n f)) (definer-names f))) prelude)
      (let scan ([forms forms] [dir dir])
        (for-each (lambda (f)
                    ;; varfn does not replace a core definition (see after-varfns).
                    (unless (and (pair? f) (eq? (car f) 'varfn))
                      (for-each (lambda (n) (hashtable-set! own n #t)) (definer-names f)))
                    (walk f (lambda (s) (hashtable-set! mentioned s #t)))
                    (when (and (pair? f) (memq (car f) '(import use)) (pair? (cdr f)))
                      (let ([file (resolve-module (cadr f) dir)])
                        (when (and (file-exists? file) (not (hashtable-ref seen-files file #f)))
                          (hashtable-set! seen-files file #t)
                          (scan (read-janet-file file) (path-parent file))))))
                  forms))
      ;; A prelude definition the program replaces is still what other prelude definitions
      ;; mean by its name: it is then kept under a private one.
      (let ([hidden (make-eq-hashtable)])
        (let need ([names (vector->list (hashtable-keys mentioned))] [prelude? #f])
          (for-each (lambda (n)
                      (let ([f (hashtable-ref index n #f)])
                        (when (and f (or prelude? (not (hashtable-ref own n #f))))
                          (when (hashtable-ref own n #f)
                            (hashtable-set! hidden n (string->symbol (format "prelude private ~a" n))))
                          (unless (hashtable-ref needed f #f)
                            (hashtable-set! needed f #t)
                            (let ([more '()])
                              (walk f (lambda (s) (set! more (cons s more))))
                              (need (if (memq 'macex1 (definer-names f)) (cons boot-macros-name more) more) #t))))))
                    names))
        (let ([fs (filter (lambda (f) (hashtable-ref needed f #f)) prelude)])
          (if (fx= (hashtable-size hidden) 0) fs (map (lambda (f) (rename-syms f hidden)) fs))))))
  ;; The prelude function that makes the table of boot.janet's macros (see jboot-macros!).
  (define boot-macros-name '|prelude private macex-boot-macros|)

  ;; ---- runtime eval ------------------------------------------------------------------
  ;; Every program is linked with this library and the runtime's exports visible, so eval lowers forms at run time exactly as
  ;; janetc does at build time and runs them with Chez's interpreter in the macro environment.
  ;; Free symbols resolve through the environment table (the program's top-level defs and defns
  ;; are registered there by binding-entries), then through prelude definitions loaded on demand.
  (define eval-names '(eval eval-string compile curenv dofile make-env import* require))
  (define free-symbol-hook #f)
  ;; True while runtime eval lowers in a program that links Janet's compiler (marshal or
  ;; disasm): functions it makes record their source forms as the program's own do. In place of
  ;; a file they record the eval environment, which Janet's compiler resolves free names in.
  (define eval-sources? #f)
  ;; The source-record marks of lowered eval code as calls (lower-program does this for the
  ;; program; ct-env drops the marks otherwise).
  (define (eval-source-marks e)
    (cond [(not (pair? e)) e]
          [(eq? (car e) 'quote) e]
          [(and (eq? (car e) '%fn-source) (list? e))
           `(jfn-source! ,@(map eval-source-marks (cdr e)))]
          [(and (eq? (car e) '%fn-source-outer) (list? e))
           `(let ([,(cadr e) ,(eval-source-marks (caddr e))]) (jfn-source! ,(eval-source-marks (cadddr e)) ,(cadr e)))]
          [(and (eq? (car e) '%fn-src-let) (list? e))
           `(let ([,(cadr e) ,(eval-source-marks (caddr e))]) ,(eval-source-marks (cadddr e)))]
          [(and (eq? (car e) '%activation) (list? e))
           `(let ([,(cadr e) (jactivation)]) ,(eval-source-marks (caddr e)))]
          [else (let ([a (eval-source-marks (car e))] [d (eval-source-marks (cdr e))])
                  (if (and (eq? a (car e)) (eq? d (cdr e))) e (cons a d)))]))
  ;; True while eval lowers for an environment that does not inherit from root-env: as in
  ;; Janet, no core or prelude names are visible there.
  (define eval-isolated? #f)
  (define eval-prelude-src #f)
  (define eval-prelude #f)
  (define eval-loaded #f)
  (define (set-eval-prelude! src) (set! eval-prelude-src src))
  (define eval-procs
    (lambda () (list (cons 'eval $eval) (cons 'eval-string $eval-string) (cons 'compile $compile)
                     (cons 'curenv $curenv) (cons 'dofile $dofile) (cons 'make-env $make-env)
                     (cons 'import* $import*) (cons 'require $require))))
  (define (eval-init!)
    (unless eval-loaded
      (init-ct-env!)
      (set! eval-loaded (make-eq-hashtable))
      (set! eval-prelude (if eval-prelude-src (read-janet-string eval-prelude-src "boot.janet") '()))
      (for-each (lambda (p) (define-top-level-value (rt-name (car p)) (cdr p) ct-env)) (eval-procs))))
  (define (env-lookup env x)
    (entry-ref (if (jtable? env) ($get env x) jnil)))
  ;; A binding entry (@{:value v} or @{:ref @[v]}) -> code reading it, or #f.
  (define (entry-ref e)
      (cond [(not (jtable? e)) #f]
            [(jarray? ($get e ($kw "ref"))) `($get ',($get e ($kw "ref")) 0)]
            [else `',($get e ($kw "value"))]))
;; Under runtime eval, Janet resolves a name through the eval environment, so a program
  ;; binding that replaces a builtin (a top-level (defn kw ...)) wins over janetc's builtin.
  ;; Names the environment binds to the builtin's own value keep the direct builtin call.
  ;; Returns code reading the binding, or #f.
  (define (shadowed-builtin env x)
    (and (jtable? eval-env) (not (bound? env x)) (hashtable-ref (builtins) x #f)
         (let ([e ($get eval-env x)])
           (and (jtable? e)
                (not (jtruthy ($get e ($kw "macro"))))
                (or (jarray? ($get e ($kw "ref")))
                    (not (eq? ($get e ($kw "value")) (guard (c [#t (void)]) (ct-eval (rt-name x))))))
                (entry-ref e)))))
  (define (eval-hook env)
    (lambda (x)
      (cond [(env-lookup env x)]
            [(and (not eval-isolated?) (hashtable-ref eval-loaded x #f)) (mangle x)]
            [(and (jtable? env) ($get env ($kw "missing-symbol"))) => (lambda (h) (missing-symbol h x))]
            [else #f])))
  ;; The environment's :missing-symbol handler supplies a binding entry for an unknown symbol
  ;; (compile.c lookup_missing).
  (define (missing-symbol h x)
    (cond [(eq? h jnil) #f]
          [(procedure? h)
           (let ([e (guard (c [#t (fail "(lookup) ~a" (condition-text c))]) (h x))])
             (entry-ref e))]
          [else (fail "invalid lookup handler ~a" ($describe h))]))
  ;; Prelude definitions the forms need that no earlier eval loaded: lowering them at depth 0
  ;; defines them in the macro environment (macros, defns, and defs lazily).
  (define (eval-load-prelude! forms)
    (let ([need (filter (lambda (f) (not (for-all (lambda (n) (hashtable-ref eval-loaded n #f)) (definer-names f))))
                        (prelude-forms eval-prelude forms "."))])
      (for-each (lambda (f) (for-each (lambda (n) (hashtable-set! eval-loaded n #t)) (definer-names f))) need)
      ;; Prelude code is not the user's: it reports no lints.
      (unless (null? need) (fluid-let ([eval-env #f] [fn-source-marks? #f]) (lower-body* (append need (core-registrations need)) '() #f)))))
  ;; The registration forms for the public prelude functions among forms (private helpers
  ;; carry a space in their renamed names).
  (define (core-registrations forms)
    (append
      (map (lambda (n) (list '|janetc register-core| n))
           (filter (lambda (n) (not (memv #\space (string->list (symbol->string n)))))
                   (apply append (map (lambda (f) (if (and (pair? f) (eq? (car f) 'defn)) (definer-names f) '())) forms))))
      (if (exists (lambda (f) (memq boot-macros-name (definer-names f))) forms) '((|janetc boot-macros|)) '())))
  ;; Lowering errors read as Janet's compiler messages ("unknown symbol x"), without the who.
  (define (condition-text c)
    (if (and (who-condition? c) (memq (condition-who c) '(janetc janet-read)) (message-condition? c)
             (not (and (irritants-condition? c) (pair? (condition-irritants c)))))
        (condition-message c)
        (let ([v (jerror-value c)]) (if (string? v) v ($describe v)))))
  ;; form -> (values thunk #f), or (values #f message) when it does not compile.
  ;; A paren tuple built at run time is a mutable vector; see macro-result.
  (define (runtime-form x) (macro-result x))
  (define (eval-compile form env . source)
    (eval-init!)
    (set! form (runtime-form form))
    (guard (c [#t (values #f (condition-text c))])
      (let ([expr (fluid-let ([free-symbol-hook (eval-hook env)] [eval-env env] [fn-depth 0] [break-target #f]
                              [eval-source (if (pair? source) (car source) "eval")]
                              [eval-map (or (sourcemap-of form) '(-1 . -1))]
                              [eval-body-map (or (sourcemap-of form) '(-1 . -1))]
                              [ct-lowering? #f] [current-dir "."]
                              [eval-isolated? (let loop ([e env]) (cond [(eq? e $root-env) #f]
                                                                        [(jtable? e) (loop ($table/getproto e))]
                                                                        [else #t]))])
                    (unless eval-isolated? (eval-load-prelude! (list form)))
                    (let ([rec? (bc-native-compiler-installed?)])
                      (fluid-let ([eval-sources? rec?] [fn-source-marks? rec?] [fn-source-file `(quote ,env)])
                        (let ([x (fluid-let ([unused-cands (and (jarray? ($dyn ($kw "macro-lints"))) '())])
                                   (let ([x (lower-body* (list form) '() #t)]) (unused-lints!) x))])
                          (if rec? (eval-source-marks x) x)))))])
        (let ([thunk (ct-eval `(lambda () ,expr))])
          ;; Top-level defs register themselves in the current fiber's environment.
          (values (lambda ()
                    (let ([f ($fiber/current)])
                      (if (eq? f jnil)
                          (thunk)
                          (let ([old ($fiber/getenv f)])
                            (dynamic-wind (lambda () ($fiber/setenv f env)) thunk
                                          (lambda () ($fiber/setenv f old)))))))
                  #f)))))
  ;; The expander of macro `name` at run time: the same function eval expands it with.
  ;; Macros of Janet's (defn, when, and, ...) that janetc lowers as special forms. Their
  ;; expander value returns the form unchanged, which janetc then lowers as that macro.
  (define (special-macro? x) (and (special x) (not (memq x core-specials)) (not (memq x '(as-macro)))))
  (define definer-expanders (make-eq-hashtable))
  (define core-expander-names (make-weak-eq-hashtable))
  (define (jmacro-value name)
    (cond
      [(jboot-macro name)]
      [ct-env-building?
       ;; A macro body of the program being built: the form it makes is lowered as the macro.
       (unless (hashtable-ref definer-expanders name #f)
         (let ([f (lambda args (cons name args))])
           (hashtable-set! core-expander-names f name)
           (hashtable-set! macro-values f name)
           (hashtable-set! definer-expanders name f)))
       (hashtable-ref definer-expanders name #f)]
      [else (eval-init!) (load-boot-macros!) (or (jboot-macro name) (unknown-macro name))]))
  (define (unknown-macro name) ($error ($string "unknown symbol " ($describe name))))
  ;; Under runtime eval, reads boot.janet's macros from the prelude.
  (define (load-boot-macros!)
    (fluid-let ([free-symbol-hook (eval-hook $root-env)] [fn-depth 0] [ct-lowering? #f] [current-dir "."])
      (eval-load-prelude! (list 'macex1))))
  ;; True in the process that builds a program.
  (define ct-env-building? #f)
  ;; How Janet's compiler would see the global `name` in `env`, for (janetc bytecode):
  ;; (values kind value), kind 'def, 'var (value: the ref array), 'macro (value: the
  ;; expander), 'special (a macro of Janet's that janetc lowers itself), or #f (unknown).
  (define (janetc-global name env)
    (eval-init!)
    (let ([e (if (jtable? env) ($get env name) jnil)])
      (cond
        [(jtable? e)
         (cond [(jtruthy ($get e ($kw "macro"))) (values 'macro ($get e ($kw "value")))]
               [(jarray? ($get e ($kw "ref"))) (values 'var ($get e ($kw "ref")))]
               [else (values 'def ($get e ($kw "value")))])]
        [(memq name core-specials) (values #f #f)]
        [(special name) (values 'special #f)]
        [else
         (unless (or (hashtable-ref macros name #f) (hashtable-ref (builtins) name #f))
           (guard (c [#t (void)])
             (fluid-let ([free-symbol-hook (eval-hook env)] [fn-depth 0] [ct-lowering? #f] [current-dir "."] [eval-env #f])
               (eval-load-prelude! (list name)))))
         (cond [(hashtable-ref macros name #f) => (lambda (m) (values 'macro m))]
               [(hashtable-ref eval-loaded name #f)
                (guard (c [#t (values #f #f)]) (values 'def (ct-eval (mangle name))))]
               [(or (hashtable-ref (builtins) name #f) (memq name eval-names))
                (guard (c [#t (values #f #f)]) (values 'def (ct-eval (rt-name name))))]
               [else (values #f #f)])])))
  (define (env-arg rest)
    (if (and (pair? rest) (jtable? (car rest))) (car rest) ($curenv)))
  (define ($curenv . n)
    (let ([f ($fiber/current)])
      (let loop ([e (if (eq? f jnil) jnil ($fiber/getenv f))] [n (if (and (pair? n) (fixnum? (car n))) (car n) 0)])
        (if (or (eq? e jnil) (<= n 0)) e (loop ($table/getproto e) (- n 1))))))
  (define ($make-env . parent)
    (let ([t ($make-table)])
      ($table/setproto t (if (and (pair? parent) (jtable? (car parent))) (car parent) $root-env))
      t))
  ;; A form's (line . column) when it has a source position (compile.c janetc_value).
  (define (sourcemap-of x)
    (and (pair? x)
         (let ([m (guard (c [#t '#(-1 -1)]) ($tuple/sourcemap x))])
           (and (fx>= (vector-ref m 0) 0) (cons (vector-ref m 0) (vector-ref m 1))))))
  (define ($eval form . env)
    (let-values ([(thunk msg) (eval-compile form (env-arg env))])
      (if thunk (thunk) ($error msg))))
  ;; Janet's compile returns a function, or a table describing the compile error.
  ;; The fourth argument, an array, collects maclintf warnings as [level line column message].
  (define ($compile form . opt)
    (let* ([k ($kw "macro-lints")] [old ($dyn k)]
           [lints (if (and (= (length opt) 3) (jarray? (caddr opt))) (caddr opt) old)])
      (let-values ([(thunk msg) (dynamic-wind (lambda () ($setdyn k lints))
                                              (lambda () (eval-compile form (env-arg opt)
                                                                       (let ([s (and (>= (length opt) 2) (cadr opt))])
                                                                         (cond [(string? s) s] [(jkw? s) (jkw-name s)] [else jnil]))))
                                              (lambda () ($setdyn k old)))])
        (or thunk ($make-table ($kw "error") msg)))))
  (define (eval-forms forms env . source)
    (let loop ([forms forms] [last jnil])
      (if (null? forms)
          last
          (loop (cdr forms)
                (let-values ([(thunk msg) (apply eval-compile (car forms) env source)])
                  (if thunk (thunk) ($error msg)))))))
  (define ($eval-string src . env)
    ;; Reading errors as boot.janet's parse-all reports them.
    (let ([src (if (string? src) src ($string src))])
      (eval-forms (janet-read src "eval" (lambda (msg) ($error (or (parse-error-message src) msg)))) (env-arg env))))
  ;; (dofile path-or-stream &named env): runs the source in env (default a fresh environment),
  ;; with :current-file set to the path as boot.janet's dofile does, and returns env.
  (define ($dofile f . opts)
    (let* ([given (let loop ([a opts]) (cond [(or (null? a) (null? (cdr a))) #f]
                                            [(and (jkw? (car a)) (string=? (jkw-name (car a)) "env")) (cadr a)]
                                            [else (loop (cddr a))]))]
           [mk ($dyn ($kw "module-make-env"))]
           [env (cond [(jtable? given) given] [(procedure? mk) (mk)] [else ($make-env)])]
           [src (if (string? f) ($slurp f) ($ev/read f ($kw "all")))])
      (when (string? f) ($put env ($kw "current-file") f))
      (eval-forms (read-janet-string (if (string? src) src ($string src)) (if (string? f) f "<stream>")) env
                  (if (string? f) f jnil))
      env))

  ;; Whether forms can reach runtime eval or look a binding up by name: they name one of
  ;; eval-names, or call dyn on a quoted symbol. Only such programs keep their top-level vars
  ;; in environment entries (see ref-vars?).
  (define (eval-user? forms)
    (let scan ([x forms])
      (cond [(symbol? x) (and (memq x eval-names) #t)]
            [(pair? x)
             (cond [(eq? (car x) 'quote) #f]
                   [(and (eq? (car x) 'dyn) (pair? (cdr x)) (pair? (cadr x)) (eq? (car (cadr x)) 'quote)
                         (pair? (cdr (cadr x))) (symbol? (cadr (cadr x))))
                    #t]
                   [else (or (scan (car x)) (scan (cdr x)))])]
            [(vector? x) (exists scan (vector->list x))]
            [else #f])))
  (define (lower-program forms dir prelude . file)
    (init-ct-env!)
    (set! ct-env-building? #t)
    ;; Functions made while the program is built carry the activation their vars belong to.
    (ct-eval '(define-syntax %activation (syntax-rules () [(_ v c) (let ([v (jactivation)]) c)])))
    (set! module-prefixes '())
    (note-varfns! forms)
    (hashtable-clear! imported)   ; the driver may have compiled another program (its CLI) before
    (set! top-quoted (make-eq-hashtable))
    (set! ct-dirty '())
    (let* ([dir (if (string=? dir "") "." dir)]
           [pforms (if prelude (prelude-forms prelude forms dir) '())]
           [forms (append pforms (core-registrations pforms) (list (list '|janetc user code|)) forms)]
           [interp? (interp-switch? forms)]
           [body (fluid-let ([current-dir dir] [fn-source-marks? #f] [ref-vars? #f] [interp-fibers? #f]
                             [interp-wanted interp?]
                             [ref-vars-wanted (or interp? (eval-user? (append pforms forms)))]
                             [fn-source-file (if (pair? file) (car file) jnil)]
                             [program-file (if (pair? file) (car file) jnil)]
                             [runtime-macros? (exists (lambda (f) (memq 'macex1 (definer-names f))) pforms)])
                   (strip-ct-fns (lower-body* forms '() #t)))]
           [body (if (null? embed-vars) body `(let ,(map (lambda (v) `(,v #f)) embed-vars) ,body))]
           [kws (make-hashtable string-hash string=?)]
           ;; Names resolve statically, so a function can only become traced if the program
           ;; refers to trace. Without it, the entry test on every named function is dropped.
           [traced? (let scan ([e body])
                      (cond [(memq e '($trace $debug/fbreak $debug/unfbreak)) #t]
                            [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                            [else #f]))]
           ;; debug/stack records no frames on the call path: its frames are read from the
           ;; continuation, as uncaught-error traces are (runtime.sls, $debug-frames), so every
           ;; program is lowered the same way whether or not it refers to debug/stack.
           [framed? #f]
           [debug-stack? (let scan ([e body])
                           (cond [(eq? e '$debug-frames) #t]
                                 [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                                 [else #f]))]
           [disasm? (let scan ([e body])
                      (cond [(eq? e '$disasm) #t]
                            [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                            [else #f]))]
           ;; marshal (and make-image, which calls it) writes closures as Janet bytecode compiled
           ;; from their source forms, with their captured values; other programs keep neither.
           [marshal? (let scan ([e body])
                       (cond [(eq? e '$marshal) #t]
                             [(pair? e) (and (not (eq? (car e) 'quote)) (or (scan (car e)) (scan (cdr e))))]
                             [else #f]))]
           [marshal? (or marshal? interp?)]
           [sources? (or disasm? marshal?)]
           ;; Every program prints uncaught errors' stack traces, and builds debug/stack frames,
           ;; from the continuation at the error or the debug/stack call (runtime.sls, tf-frames),
           ;; keeping tail calls. Each call
           ;; carries a source annotation, (%ann i call), which janetc.ss makes a Chez
           ;; annotation at position i of the site table (#(kind fn line column), fn being
           ;; #(name source tail? id constants position import loop), the last four for debug/stack,
           ;; module thunks and loops with closures); the program's lambdas are annotated the same way. A
           ;; call costs nothing for this; a function's entry tests whether a tail call named it
           ;; (%tf-fn below).
           [tframed? #t]
           [boot-frames? (dyn-switch? forms "janetc-boot-frames")]
           [fn-ids 0]
           [new-fn (lambda (name src tail?) (set! fn-ids (+ fn-ids 1)) (vector name src tail? fn-ids '() #f #f #f))]
           [thunk-fn (new-fn "thunk" (and (not boot-frames?) (pair? file) (string? (car file)) (car file)) #t)]
           [sites '()] [nsites 0] [site-tab (make-hashtable equal-hash equal?)]
           [site! (lambda (kind d l c)
                    (let* ([ok? (and (fixnum? l) (fixnum? c) (fx>= l 0) (fx>= c 0))]
                           [l (if ok? l 0)] [c (if ok? c 0)] [key (list kind (vector-ref d 3) l c (let up ([d d]) (let ([o (vector-ref d 7)]) (if o (cons* (vector-ref o 2) (vector-ref o 3) (up (vector-ref o 1))) '()))))])
                      (or (hashtable-ref site-tab key #f)
                          (let ([i nsites])
                            (set! nsites (+ i 1))
                            (set! sites (cons (vector kind d l c) sites))
                            (hashtable-set! site-tab key i)
                            i))))]
           ;; A runtime procedure called at an annotated site is called through %jtfb, a
           ;; vector of them, which whole-program optimization cannot see into: inlined, its
           ;; calls would carry the runtime's source positions, and one that never returns
           ;; would lose its caller's frame.
           [builtins '()] [nbuiltins 0] [builtin-tab (make-eq-hashtable)]
           [builtin-slot! (lambda (f)
                            (or (hashtable-ref builtin-tab f #f)
                                (let ([i nbuiltins])
                                  (set! nbuiltins (+ i 1))
                                  (set! builtins (cons f builtins))
                                  (hashtable-set! builtin-tab f i)
                                  i)))]
           ;; The descriptor of a loop Janet compiles as a function (while-fn) in the function d:
           ;; its frames are d's own, and it ends with the site of the loop in d.
           [while-desc (lambda (d l c)
                         (vector "while" (vector-ref d 1) #f (vector-ref d 3) (vector-ref d 4) (vector-ref d 5) #f
                                 (vector 0 d l c)))]
           ;; A module's top-level forms run in its own thunk, below the thunk of the import:
           ;; the descriptor ends with that import's site.
           [module-thunks (make-eq-hashtable)]
           [module-thunk (let ([main thunk-fn])
                           (lambda (m)
                             (let get ([m m])
                               (cond [(not m) main]
                                     [(hashtable-ref module-thunks m #f)]
                                     [else
                                      (let* ([d (new-fn "thunk" (and (not boot-frames?) (vector-ref m 0)) #t)]
                                             [up (get (vector-ref m 1))]
                                             ;; use makes a tail call of import*, so its thunk is gone.
                                             [i (if (vector-ref m 4) (vector-ref up 6) (vector 3 up (vector-ref m 2) (vector-ref m 3)))])
                                        (vector-set! d 6 i)
                                        (hashtable-set! module-thunks m d)
                                        d)]))))]
           [mark-site (site! 2 thunk-fn 0 0)]
           [thunk-site (site! 1 thunk-fn 0 0)]
           ;; The function whose body is being walked, and its tail-entered test variable.
           [cur-fn thunk-fn]
           [cur-mk #f]
           [has-tail #f]
           ;; Every call in e not yet annotated gets site i. Lambdas made by %tf-fn are already
           ;; annotated, so a call's annotation is that of the innermost %at around it.
           [ann-apps (lambda (e i)
                       (let a ([e e])
                         (define (binds bs)
                           (if (list? bs)
                               (map (lambda (b) (if (and (pair? b) (pair? (cdr b)) (null? (cddr b))) (list (car b) (a (cadr b))) b)) bs)
                               bs))
                         (cond [(not (pair? e)) e]
                               [(not (list? e)) e]
                               [(memq (car e) '(quote quasiquote %ann define-syntax let-syntax letrec-syntax)) e]
                               [(and (memq (car e) '(lambda set! define)) (pair? (cdr e))) `(,(car e) ,(cadr e) ,@(map a (cddr e)))]
                               [(eq? (car e) 'case-lambda)
                                `(case-lambda ,@(map (lambda (cl) (if (pair? cl) (cons (car cl) (map a (cdr cl))) cl)) (cdr e)))]
                               [(and (memq (car e) '(let let* letrec letrec* fluid-let let-values let*-values)) (pair? (cdr e)))
                                (if (and (symbol? (cadr e)) (pair? (cddr e)))
                                    `(,(car e) ,(cadr e) ,(binds (caddr e)) ,@(map a (cdddr e)))
                                    `(,(car e) ,(binds (cadr e)) ,@(map a (cddr e))))]
                               [(and (eq? (car e) 'case) (pair? (cdr e)))
                                `(case ,(a (cadr e)) ,@(map (lambda (cl) (if (pair? cl) (cons (car cl) (map a (cdr cl))) cl)) (cddr e)))]
                               [(eq? (car e) 'cond) `(cond ,@(map (lambda (cl) (if (list? cl) (map a cl) cl)) (cdr e)))]
                               [(and (eq? (car e) 'guard) (pair? (cdr e)) (pair? (cadr e)) (list? (cadr e)))
                                `(guard (,(caadr e) ,@(map (lambda (cl) (if (list? cl) (map a cl) cl)) (cdadr e))) ,@(map a (cddr e)))]
                               [(eq? (car e) 'do) e]
                               [(memq (car e) '(if begin when unless and or)) (cons (car e) (map a (cdr e)))]
                               [(builtin-proc? (car e)) `(%ann ,i ((vector-ref %jtfb ,(builtin-slot! (car e))) ,@(map a (cdr e))))]
                               [else `(%ann ,i ,(map a e))])))]
           ;; A call in tail position whose frame must stay, as a C function's or an
           ;; instruction's does in Janet: not left as a Scheme tail call.
           [keep (lambda (x)
                   (if (or (not (pair? x)) (memq (car x) '(quote lambda case-lambda))
                           (and (eq? (car x) '%ann) (pair? (caddr x)) (memq (car (caddr x)) '(lambda case-lambda))))
                       x
                       (let ([r (temp "r")]) `(let ([,r ,x]) (set! jtf-tb #f) ,r))))]
           ;; A call's position is set once its arguments are evaluated, just before the call.
           [at-call (lambda (l c e . set)
                      (let ([set (if (pair? set) (car set) `(jframe-pos! ,l ,c))])
                        (cond [(and (pair? e) (eq? (car e) 'let*) (pair? (cddr e)))
                               (let ([r (reverse (cddr e))])
                                 `(let* ,(cadr e) ,@(reverse (cdr r)) (begin ,set ,(car r))))]
                              [(and (pair? e) (symbol? (car e)) (not (memq (car e) '(if let begin lambda quote set!))))
                               (let* ([ts (map (lambda (a) (if (and (pair? a) (not (eq? (car a) 'quote))) (temp "a") a)) (cdr e))]
                                      [bs (filter values (map (lambda (t a) (and (not (eq? t a)) `(,t ,a))) ts (cdr e)))])
                                 `(let* ,bs (begin ,set (,(car e) ,@ts))))]
                              [else `(begin ,set ,e)])))]
           ;; Inlined fast paths (fixnum arithmetic and tests) cannot fail, so a call's
           ;; position is set only on the paths that call into the runtime.
           [pure? (lambda (e)
                    (let p ([e e])
                      (cond [(not (pair? e)) #t]
                            [(eq? (car e) 'quote) #t]
                            [(memq (car e) '(+ - * fx+ fx- fx* fx< fx> fx<= fx>= fx= fixnum? and not jnorm jtruthy))
                             (and (list? e) (for-all p (cdr e)))]
                            [else #f])))]
           ;; A call Janet makes as a tail call when it is one: to a Janet function (a global
           ;; or local binding, or a computed callee) or through apply; builtins and inlined
           ;; operations run in the caller's frame, as C functions and instructions in Janet.
           ;; Runtime builtins that are boot.janet functions in Janet, so Janet tail-calls them.
           [boot-fns '($array? $buffer? $cfunction? $compare $dec $empty? $even? $fiber? $filter $first
                       $function? $identity $inc $keys $keyword? $last $map $max $min $nan? $neg? $nil?
                       $number? $odd? $pairs $parse $parse-all $pos? $pp $reduce $reverse $reverse! $slurp
                       $sort $sorted $spit $string? $struct? $sum $symbol? $table? $tuple? $values $walk $zero?)]
           [tail-callee? (lambda (f)
                           (and (symbol? f)
                                (or (eq? f '$apply) (memq f boot-fns)
                                    (let ([n (symbol->string f)])
                                      (and (fx>= (string-length n) 3)
                                           (or (and (char=? (string-ref n 0) #\$) (char=? (string-ref n 1) #\:))
                                               (and (char=? (string-ref n 0) #\%) (char=? (string-ref n 1) #\f)
                                                    (char-numeric? (string-ref n 2)))))))))]
           [hoist (lambda (e k)
                    (let* ([ts (map (lambda (a) (if (and (pair? a) (not (eq? (car a) 'quote))) (temp "a") a)) (cdr e))]
                           [bs (filter values (map (lambda (t a) (and (not (eq? t a)) `(,t ,a))) ts (cdr e)))])
                      (if (null? bs) (k (car e) ts) `(let* ,bs ,(k (car e) ts)))))]
           [scope-form? (lambda (e) (and (pair? e) (memq (car e) '(let let* letrec letrec*)) (pair? (cdr e))
                                         (list? (cadr e)) (pair? (cddr e)) (list? (cddr e))))]
           ;; The walked call e in tail position: (tail-set f args) makes a tail call, finish
           ;; wraps another call.
           [tail-call (lambda (e tail-set finish)
                        (let tc ([e e])
                          (cond [(pure? e) e]
                                [(scope-form? e)
                                 (let ([r (reverse (cddr e))]) `(,(car e) ,(cadr e) ,@(reverse (cdr r)) ,(tc (car r))))]
                                [(and (pair? e) (eq? (car e) 'if) (= (length e) 4)) `(if ,(cadr e) ,(tc (caddr e)) ,(tc (cadddr e)))]
                                [(and (pair? e) (eq? (car e) 'begin) (pair? (cdr e)) (list? e))
                                 (let ([r (reverse (cdr e))]) `(begin ,@(reverse (cdr r)) ,(tc (car r))))]
                                ;; The lookup of a method can fail in the caller; the method is
                                ;; then the callee.
                                [(and (pair? e) (eq? (car e) '$method) (list? e) (pair? (cdr e)) (pair? (cddr e)))
                                 (hoist e (lambda (f ts)
                                            (let ([m (temp "m")])
                                              `(let ([,m ($method-of ,(car ts) ,(cadr ts))])
                                                 (if (procedure? ,m) ,(tail-set m (cdr ts)) ,(finish `($apply-ds ,m (list ,@(cdr ts)))))))))]
                                [(and (pair? e) (list? e) (tail-callee? (car e))) (hoist e tail-set)]
                                [else (finish e)])))]
           ;; The callee a tail call names, which the callee's entry test recognizes (%tf-fn):
           ;; apply's function, none for a boot.janet one.
           [tail-set (lambda (f ts mk)
                       (cond [(memq f boot-fns) `(,f ,@ts)]
                             [else (let ([callee (if (eq? f '$apply) (car ts) f)])
                                     `(begin ,(if (eq? mk #f) `(set! jtf-ta ,callee) `(if ,mk (set! jtf-tb ,callee) (set! jtf-ta ,callee)))
                                             (,f ,@ts)))]))]
           ;; debug/stack reads a frame's :locals from the continuation, where Chez has folded
           ;; away locals bound to literal constants. For a program that refers to debug/stack,
           ;; each function's descriptor lists the constant locals in its scope that its body
           ;; names, as (name . value), and those fill the frame's :locals (runtime.sls).
           [fn-consts (let ([h (make-eq-hashtable)])
                        (when debug-stack?
                          (let ()
                            (define (lit? x) (or (number? x) (string? x) (boolean? x)))
                            (define (jname v)
                              (and (symbol? v)
                                   (let ([s (symbol->string v)])
                                     (and (> (string-length s) 2) (string=? (substring s 0 2) "$:")
                                          (string->symbol (substring s 2 (string-length s)))))))
                            (define (drop cs vs) (filter (lambda (c) (not (memq (car c) vs))) cs))
                            (define (formals->list f) (cond [(symbol? f) (list f)] [(pair? f) (cons (car f) (formals->list (cdr f)))] [else '()]))
                            (define (mentions? x v)
                              (cond [(eq? x v) #t]
                                    [(pair? x) (and (not (eq? (car x) 'quote)) (or (mentions? (car x) v) (mentions? (cdr x) v)))]
                                    [else #f]))
                            (define (bind cs b)
                              (if (and (pair? b) (symbol? (car b)) (pair? (cdr b)))
                                  (let ([cs (drop cs (list (car b)))])
                                    (if (and (lit? (cadr b)) (jname (car b))) (cons (cons (car b) (cadr b)) cs) cs))
                                  cs))
                            (let scan ([e body] [cs '()])
                              (when (and (pair? e) (list? e))
                                (case (car e)
                                  [(quote) (void)]
                                  [(%tf-fn)
                                   (let* ([lam (list-ref e 5)]
                                          [inner (if (and (pair? lam) (eq? (car lam) 'lambda) (pair? (cdr lam)))
                                                     (drop cs (formals->list (cadr lam)))
                                                     cs)])
                                     (hashtable-set! h e (filter (lambda (c) (mentions? lam (car c))) inner))
                                     (scan lam cs))]
                                  [(lambda)
                                   (when (pair? (cdr e))
                                     (let ([cs (drop cs (formals->list (cadr e)))]) (for-each (lambda (x) (scan x cs)) (cddr e))))]
                                  [(let* letrec* letrec let)
                                   (if (and (pair? (cdr e)) (list? (cadr e)) (for-all pair? (cadr e)))
                                       (let ([binds (cadr e)])
                                         (case (car e)
                                           [(let*) (let loop ([bs binds] [cs cs])
                                                     (if (null? bs)
                                                         (for-each (lambda (x) (scan x cs)) (cddr e))
                                                         (begin (when (pair? (cdar bs)) (scan (cadar bs) cs)) (loop (cdr bs) (bind cs (car bs))))))]
                                           [(let) (for-each (lambda (b) (when (pair? (cdr b)) (scan (cadr b) cs))) binds)
                                                  (let ([cs2 (fold-left bind cs binds)]) (for-each (lambda (x) (scan x cs2)) (cddr e)))]
                                           [else (let ([cs2 (fold-left bind cs binds)])
                                                   (for-each (lambda (b) (when (pair? (cdr b)) (scan (cadr b) cs2))) binds)
                                                   (for-each (lambda (x) (scan x cs2)) (cddr e)))]))
                                       (for-each (lambda (x) (scan x cs)) (cdr e)))]
                                  [else (for-each (lambda (x) (scan x cs)) e)])))
                            (vector-for-each
                              (lambda (k) (hashtable-update! h k (lambda (v) (map (lambda (c) (cons (jname (car c)) (cdr c))) v)) '()))
                              (hashtable-keys h))))
                        h)]
           ;; Chez names a lambda after the variable it is bound to; one passed to jfn-source!
           ;; is bound to its function's name (the S of its %tf-fn) first.
           [keep-name (lambda (code walked)
                        (let ([S (let find ([x code])
                                   (cond [(not (pair? x)) #f]
                                         [(eq? (car x) 'quote) #f]
                                         [(eq? (car x) '%tf-fn) (cadddr x)]
                                         [else (or (find (car x)) (find (cdr x)))]))])
                          (if (and S (pair? walked)
                                   (or (memq (car walked) '(lambda case-lambda %ann))
                                       (and (eq? (car walked) 'letrec) (pair? (caddr walked)))))
                              `(let ([,S ,walked]) ,S)
                              walked)))]
           ;; The position (line . column) of a function's %frame-entry, or #f.
           [fn-form-pos (lambda (lam)
                          (let find ([x lam])
                            (cond [(not (pair? x)) #f]
                                  [(memq (car x) '(quote %tf-fn)) #f]
                                  [(and (eq? (car x) '%frame-entry) (list? x) (= (length x) 7))
                                   (let ([p (list-ref x 4)]) (and (pair? p) (fixnum? (car p)) (cons (car p) (cadr p))))]
                                  [else (or (find (car x)) (find (cdr x)))])))]
           [body (let walk ([e body])
                   ;; A function body's tail positions: a call there is made by tail-call, other
                   ;; calls keep the function's frame.
                   (define (fn-tail e)
                     (cond [(and (pair? e) (eq? (car e) 'begin) (pair? (cdr e)) (list? e))
                            (let ([r (reverse (cdr e))]) `(begin ,@(map walk (reverse (cdr r))) ,(fn-tail (car r))))]
                           [(and (pair? e) (eq? (car e) 'if) (= (length e) 4))
                            `(if ,(walk (cadr e)) ,(fn-tail (caddr e)) ,(fn-tail (cadddr e)))]
                           [(scope-form? e)
                            (let ([r (reverse (cddr e))])
                              `(,(car e) ,(walk (cadr e)) ,@(map walk (reverse (cdr r)))
                                ;; (let ([x (f)]) x), from a last (def x (f)), would become (f).
                                ,@(if (and (symbol? (car r)) (pair? (cadr e))
                                           (let ([b (car (last-pair (cadr e)))])
                                             (and (pair? b) (eq? (car b) (car r)) (pair? (cdr b)) (pair? (cadr b)) (not (memq (car (cadr b)) '(quote %tf-fn))))))
                                      '((set! jtf-tb #f))
                                      '())
                                ,(fn-tail (car r))))]
                           [(and (pair? e) (eq? (car e) '%activation))
                            (if marshal? `(let ([,(cadr e) (jactivation)]) ,(fn-tail (caddr e))) (fn-tail (caddr e)))]
                           [(and (pair? e) (eq? (car e) '%frame-entry)) (fn-tail (list-ref e 5))]
                           [(and (pair? e) (eq? (car e) '%pos))
                            (ann-apps (fn-tail (cadddr e)) (site! 0 cur-fn (cadr e) (caddr e)))]
                           [(and (pair? e) (memq (car e) '(%at %at0)))   ; %at0: in a top-level try
                            (ann-apps (tail-call (walk (cadddr e))
                                                 (lambda (f ts) (set! has-tail #t) (tail-set f ts cur-mk))
                                                 keep)
                                      (site! 0 cur-fn (cadr e) (caddr e)))]
                           [else (keep (walk e))]))
                   ;; A top-level form's tail positions: calls there are tail calls of the thunk.
                   (define (top-tail e)
                     (cond [(and (pair? e) (eq? (car e) 'begin) (pair? (cdr e)) (list? e))
                            (let ([r (reverse (cdr e))]) `(begin ,@(map walk (reverse (cdr r))) ,(top-tail (car r))))]
                           [(and (pair? e) (eq? (car e) 'if) (= (length e) 4))
                            `(if ,(walk (cadr e)) ,(top-tail (caddr e)) ,(top-tail (cadddr e)))]
                           [(scope-form? e)
                            (let ([r (reverse (cddr e))])
                              `(,(car e) ,(walk (cadr e)) ,@(map walk (reverse (cdr r))) ,(top-tail (car r))))]
                           [(and (pair? e) (eq? (car e) '%pos))
                            (ann-apps (top-tail (cadddr e)) (site! 0 thunk-fn (cadr e) (caddr e)))]
                           [(and (pair? e) (eq? (car e) '%at0))
                            (let ([l (cadr e)] [c (caddr e)])
                              (ann-apps (tail-call (walk (cadddr e))
                                                   (lambda (f ts)
                                                     (let ([t (tail-set f ts #f)])
                                                       ;; The call is (f ts...), last in t.
                                                       (let ([call (car (last-pair t))])
                                                         (if (eq? (car t) 'begin)
                                                             `(begin ,@(list-head (cdr t) (- (length t) 2)) (%ann ,(site! 3 thunk-fn l c) ,call))
                                                             `(%ann ,(site! (if (memq f boot-fns) 4 3) thunk-fn l c)
                                                                    ,(if (builtin-proc? f) `((vector-ref %jtfb ,(builtin-slot! f)) ,@(cdr t)) t))))))
                                                   (lambda (x) x))
                                        (site! 0 thunk-fn l c)))]
                           [else (walk e)]))
                   (cond [(and (pair? e) (eq? (car e) '%tf-fn) tframed?)
                          ;; A Janet function: its entry tests whether a tail call named it (the
                          ;; callee in jtf-ta). If so it runs again below a marker frame (%jtf-mark),
                          ;; which makes it "(tail call)" in a trace; a function that is so entered
                          ;; passes its own tail calls' callees in jtf-tb, which reuses the marker,
                          ;; so tail-call chains stay in constant space.
                          (let* ([d (let ([d (new-fn (cadr e) (and (not boot-frames?) (caddr e)) #f)])
                                      ;; For debug/stack: the constant locals (fn-consts) and the
                                      ;; function form's position, a frame's position before
                                      ;; its first call.
                                      (when debug-stack?
                                        (vector-set! d 4 (hashtable-ref fn-consts e '()))
                                        (vector-set! d 5 (fn-form-pos (list-ref e 5))))
                                      d)]
                                 [S (cadddr e)] [T (list-ref e 4)] [lam (list-ref e 5)]
                                 [formals (cadr lam)] [mk (temp "mk")])
                            (let-values ([(body tail?)
                                          (fluid-let ([cur-fn d] [cur-mk mk] [has-tail #f])
                                            (let* ([r (reverse (cddr lam))]
                                                   [b `(,@(map walk (reverse (cdr r))) ,(fn-tail (car r)))])
                                              (values (map (let ([p (fn-form-pos (list-ref e 5))])   ; as the parameters' destructuring
                                                             (lambda (x) (ann-apps x (site! 0 d (if p (car p) 0) (if p (cdr p) 0)))))
                                                           b) has-tail)))])
                              (let* ([call (lambda (T)
                                             (if (list? formals)
                                                 `(,T ,@formals)
                                                 (let loop ([f formals] [acc '()])
                                                   (if (pair? f) (loop (cdr f) (cons (car f) acc)) `(apply ,T ,@(reverse acc) ,f)))))]
                                     [reentry (call T)] [me (temp "me")])
                                `(%ann ,(site! 1 d 0 0)
                                   (lambda ,formals
                                     ;; A callee left by a tail call to another function (a
                                     ;; builtin, which never takes it) is dropped.
                                     (if jtf-ta
                                         (if (eq? jtf-ta ,S)
                                             (begin (set! jtf-ta #f) ((vector-ref %jtfb ,(builtin-slot! '%jtf-mark)) ,S ,T (lambda (,me) (%ann ,mark-site ,(call me)))))
                                             (begin (set! jtf-ta #f) ,reentry))
                                         ,(if tail?
                                              `(let ([,mk (and jtf-tb (eq? jtf-tb ,S))]) (if ,mk (set! jtf-tb #f)) ,@body)
                                              `(let () ,@body))))))))]
                         [(and (pair? e) (eq? (car e) '%opt-fn))
                          (let ([S (cadr e)] [clauses (caddr e)] [f (cadddr e)])
                            (if traced?
                                `(letrec ([%opt-body ,(walk f)])
                                   (case-lambda
                                     ,@(map (lambda (cl) `(,(cadr cl) ,(walk (car cl)) (%opt-body ,@(cadr cl) ,@(caddr cl)))) clauses)))
                                (let ([w (walk `(,@(list-head f 4) ,S ,(list-ref f 5)))])   ; (%ann i (lambda formals body ...))
                                  `(%ann ,(cadr w)
                                         (case-lambda
                                           ,@(map (lambda (cl) `(,(cadr cl) (,S ,@(cadr cl) ,@(caddr cl)))) (filter (lambda (cl) (pair? (caddr cl))) clauses))
                                           ,(cdr (caddr w)))))))]
                         [(and (pair? e) (eq? (car e) '%opt-call))
                          (walk (if traced? `(,(cadr e) ,@(cdddr e)) `(,(cadr e) ,@(cdddr e) ,@(caddr e))))]
                         ;; Without frames (the program uses debug/stack) a function is its plain lambda.
                         [(and (pair? e) (eq? (car e) '%tf-fn)) (walk (list-ref e 5))]
                         ;; The last expression of an escape continuation's body and of a try
                         ;; handler runs in a lambda (janetc's or guard's): a call there keeps the
                         ;; lambda's frame, so the function's position stays that of the call.
                         [(and tframed? (pair? e) (eq? (car e) 'call/1cc) (list? e) (= (length e) 2)
                               (pair? (cadr e)) (eq? (car (cadr e)) 'lambda) (list? (cadr e)) (pair? (cddr (cadr e))))
                          (let ([lam (cadr e)])
                            (fluid-let ([cur-mk #f])
                              (let ([r (reverse (map walk (cddr lam)))])
                                `(call/1cc (lambda ,(cadr lam) ,@(reverse (cdr r)) ,(keep (car r)))))))]
                         [(and tframed? (pair? e) (eq? (car e) 'guard) (list? e) (pair? (cdr e)) (pair? (cadr e)) (list? (cadr e)))
                          (fluid-let ([cur-mk #f])
                            `(guard (,(caadr e)
                                     ,@(map (lambda (cl)
                                              (if (and (list? cl) (pair? (cdr cl)) (not (memq '=> cl)))
                                                  (let ([r (reverse (map walk cl))]) (reverse (cons (keep (car r)) (cdr r))))
                                                  (walk cl)))
                                            (cdadr e)))
                               ,@(map walk (cddr e))))]
                         [(and (pair? e) (memq (car e) '(lambda case-lambda)) tframed?)
                          (fluid-let ([cur-mk #f]) (cons (car e) (walk (cdr e))))]
                         [(and (pair? e) (eq? (car e) '%at) tframed?)
                          (ann-apps (walk (cadddr e)) (site! 0 cur-fn (cadr e) (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%at0))
                          (if tframed?
                              (ann-apps (walk (cadddr e)) (site! 0 cur-fn (cadr e) (caddr e)))
                              (walk (cadddr e)))]
                         [(and (pair? e) (eq? (car e) '%pos))
                          (ann-apps (walk (cadddr e)) (site! 0 cur-fn (cadr e) (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%while))
                          (let* ([l (cadr e)] [c (caddr e)] [d (while-desc cur-fn l c)])
                            (fluid-let ([cur-fn d]) (ann-apps (walk (cadddr e)) (site! 0 d l c))))]
                         ;; The call is a frame boundary for debug/stack: in Janet the function
                         ;; runs in a fiber of its own.
                         [(and (pair? e) (eq? (car e) '%try-call))
                          `(%ann ,(site! 5 cur-fn (cadr e) (caddr e))
                                 ((vector-ref %jtfb ,(builtin-slot! 'jtry)) ,(walk (cadddr e)) ,(list-ref e 4)))]
                         [(and (pair? e) (eq? (car e) '%in-module))
                          (if tframed?
                              (let ([t (module-thunk (cadr e))]) (fluid-let ([thunk-fn t] [cur-fn t]) (walk (caddr e))))
                              (walk (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%top-tail))
                          (if tframed? (top-tail (cadr e)) (walk (cadr e)))]
                         [(and (pair? e) (eq? (car e) '%frame-entry) tframed?) (walk (list-ref e 5))]
                         [(and (pair? e) (eq? (car e) '%frame-entry))
                          (let ([code (walk (list-ref e 5))])
                            (if framed?
                                (let ([s (temp "fs")] [r (temp "r")] [p (list-ref e 4)])
                                  `(let ([,s (jframes-get)])
                                     (jframes-set! (cons (vector ,(cadr e) ,(caddr e) ,(walk (cadddr e))
                                                                 ,(if p (car p) 0) ,(if p (cadr p) 0) ,(and p (caddr p)))
                                                         ,s))
                                     (let ([,r ,code]) (jframes-set! ,s) ,r)))
                                code))]
                         [(and (pair? e) (eq? (car e) '%at))
                          (if framed? (at-call (cadr e) (caddr e) (walk (cadddr e))) (walk (cadddr e)))]
                         [(equal? e '(%frames-get)) (if framed? '(jframes-get) #f)]
                         [(and (pair? e) (eq? (car e) '%frames-set!)) (if framed? `(jframes-set! ,(cadr e)) '(void))]
                         [(and (pair? e) (eq? (car e) '%trace-entry))
                          (if traced?
                              `(if (eq? (unbox jtrace-on) 0) (void) (jtrace-call ,@(walk (cdr e))))
                              '(void))]
                         [(and (pair? e) (eq? (car e) '%fn-source))
                          (cond [marshal? `(jfn-source! ,(keep-name (cadr e) (walk (cadr e))) ,(walk (caddr e)) ,@(walk (cdddr e)))]
                                [disasm? `(jfn-source! ,(keep-name (cadr e) (walk (cadr e))) ,(walk (caddr e)))]
                                [else (walk (cadr e))])]
                         [(and (pair? e) (eq? (car e) '%activation))
                          (if marshal? `(let ([,(cadr e) (jactivation)]) ,(walk (caddr e))) (walk (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%fn-src-let))
                          (if sources?
                              `(let ([,(cadr e) ,(walk (caddr e))]) ,(walk (cadddr e)))
                              (walk (cadddr e)))]
                         [(and (pair? e) (eq? (car e) '%fn-source-outer))
                          (if sources?
                              `(let ([,(cadr e) ,(walk (caddr e))]) (jfn-source! ,(keep-name (cadddr e) (walk (cadddr e))) ,(cadr e)))
                              (walk (cadddr e)))]
                         [(and (pair? e) (eq? (car e) '%bcall))
                          (let ([f (cadr e)] [binds (walk (cadddr e))] [ts (walk (car (cddddr e)))])
                            (if traced?
                                `(let* ,binds (if (eq? (unbox jtrace-on) 0) (void) (jtrace-call ,f ,(caddr e) (list ,@ts))) (,f ,@ts))
                                `(let* ,binds (,f ,@ts))))]
                         [(and (pair? e) (eq? (car e) '$kw) (pair? (cdr e)) (string? (cadr e)) (null? (cddr e)))
                          (or (hashtable-ref kws (cadr e) #f)
                              (let ([t (temp "kw")]) (hashtable-set! kws (cadr e) t) t))]
                         [(and (pair? e) (eq? (car e) '%ref-get)) `($get ,(cadr e) 0)]
                         [(and (pair? e) (eq? (car e) '%ref-set!)) `($put ,(cadr e) 0 ,(walk (caddr e)))]
                         [(and (pair? e) (eq? (car e) 'quote)) e]
                         [(pair? e) (cons (walk (car e)) (walk (cdr e)))]
                         [else e]))])
      (let-values ([(names temps) (hashtable-entries kws)])
        (let* ([body (if tframed? (ann-apps (keep body) (site! 0 thunk-fn 0 0)) body)]
               [body (if interp? `(begin (jinterpret-fibers!) ,body) body)]
               [body (if tframed? `(begin (jtf-sites! ',(list->vector (reverse sites))) ,body) body)]
               [body (if (null? module-prefixes) body `(begin (jfn-prefixes! ',module-prefixes) ,body))]
               [binds (map (lambda (n t) `(,t ($kw ,n))) (vector->list names) (vector->list temps))]
               ;; The tail-call marker: s runs below this frame, the function a tail call named.
               ;; Functions reach it through %jtfb, the vector of builtins they call.
               [binds (if tframed? (cons `(%jtfb (vector ,@(reverse builtins))) binds) binds)]
               [binds (if tframed?
                          (cons `(%jtf-mark (lambda (s t th) (set! jtf-tb s) (let ([r (%ann ,mark-site (th t))]) (set! jtf-tb #f) r)))
                                binds)
                          binds)]
               [thunk `(lambda () (let* ,binds ,body))])
          `(jmain ,(if tframed? `(%ann ,thunk-site ,thunk) thunk) ,@file)))))
  ;; A runtime procedure's name ($name, not a Janet binding $:name), for lower-program's
  ;; %jtfb.
  (define rt-procs (make-eq-hashtable))
  (define (builtin-proc? f)
    (and (symbol? f)
         (let ([s (symbol->string f)])
           (and (fx>= (string-length s) 2) (char=? (string-ref s 0) #\$) (not (char=? (string-ref s 1) #\:))))
         (let ([v (hashtable-ref rt-procs f 'unknown)])
           (if (eq? v 'unknown)
               (let ([v (guard (c [#t #f]) (procedure? (eval f (environment '(janet runtime)))))])
                 (hashtable-set! rt-procs f v)
                 v)
               v))))
  ;; The interpreted-fiber switch: (setdyn :janetc-interpret-fibers true) among the program's
  ;; top-level forms. Programs with it keep local vars in jcells and top-level vars in :ref
  ;; arrays, and their fiber/new runs closures with recorded sources on the interpreter.
  (define (interp-switch? forms) (dyn-switch? forms "janetc-interpret-fibers"))
  ;; (setdyn :janetc-boot-frames true) marks a program that stands in for boot.janet code
  ;; (cli/janet.janet): its frames are left out of stack traces, as Janet's own are.
  (define (dyn-switch? forms name)
    (exists (lambda (f) (and (list? f) (= (length f) 3) (eq? (car f) 'setdyn)
                             (jkw? (cadr f)) (string=? ($string (cadr f)) name)
                             (eq? (caddr f) #t)))
            forms))
  ;; eval and the others are core functions, in the registry under their names, as the
  ;; runtime's own are.
  (for-each (lambda (p) (jregister-core! (car p) (cdr p))) (eval-procs)))
