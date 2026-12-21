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
  (export lower-program lower-program/report eval-names set-eval-prelude!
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
  ;; A module's top-level names, and a program's that hide one of the prelude or of an import,
  ;; have a Scheme name of their own (see modules below): renames maps them, in the scope being
  ;; lowered. Such a name is "$:" , a word, a space and the Janet name; what follows the last
  ;; space is the name a function shows (runtime.sls jfn-name).
  (define renames (make-eq-hashtable))
  (define (scheme-name scope s) (string->symbol (string-append "$:" scope (symbol->string s))))
  (define (mangle s) (or (hashtable-ref renames s #f) (scheme-name "" s)))
  ;; Built on first use: enumerating the runtime's environment costs milliseconds, which
  ;; every compiled program would otherwise pay at startup whether or not it calls eval.
  ;; Making the environment copies all of its bindings, so there is one.
  (define runtime-environment #f)
  (define (runtime-env)
    (or runtime-environment
        (begin (set! runtime-environment (environment '(janet runtime))) runtime-environment)))
  ;; The value of a runtime name, or #f when it has none (syntax).
  (define runtime-values (make-eq-hashtable))
  (define (runtime-value sym)
    (let ([v (hashtable-ref runtime-values sym runtime-values)])
      (if (eq? v runtime-values)
          (let ([v (guard (c [#t #f]) (eval sym (runtime-env)))]) (hashtable-set! runtime-values sym v) v)
          v)))
  (define builtins-table #f)
  (define (builtins)
    (or builtins-table
    (let ([h (make-eq-hashtable)])
      (for-each (lambda (s) (let ([str (symbol->string s)])
                              (when (and (> (string-length str) 1) (char=? (string-ref str 0) #\$)
                                         ;; the runtime's own helpers, which are no Janet names
                                         (not (memq s '($->list $apply-ds $arity-fail $arith-imm $call $getindex $kw $make-array $make-buffer
                                                        $make-struct $make-table $method $method/tail $slice-from $splice-list))))
                                (hashtable-set! h (string->symbol (substring str 1 (string-length str))) #t))))
                (environment-symbols (runtime-env)))
      (set! builtins-table h)
      h)))
  ;; Most builtins are procedures and are called directly; a few (root-env, math/pi) are data,
  ;; which a call must look up through $apply-ds instead.
  (define builtin-procs (make-eq-hashtable))
  (define (builtin-procedure? s)
    (let ([v (hashtable-ref builtin-procs s 'unknown)])
      (if (eq? v 'unknown)
          (let ([p (procedure? (runtime-value (rt-name s)))])
            (hashtable-set! builtin-procs s p) p)
          v)))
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
             (when prog-lints
               (let ([l (hashtable-ref deprecated-cells (car e) #f)]) (when l (lint! l (format "~a is deprecated" s)))))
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
                  (when (and prog-lints (memq kind '(var fn ref))) (macro-shadow-lints! env names))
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
  ;; Env cells of top-level bindings with :deprecated metadata -> the lint level of their uses.
  (define deprecated-cells (make-weak-eq-hashtable))
  (define (note-deprecated! env names attrs)
    (when prog-lints
      (for-each
        (lambda (a)
          (let ([v (cond [(jkw? a) (and (string=? (jkw-name a) "deprecated") #t)] [(jstruct? a) ($get a ($kw "deprecated"))] [else #f])])
            (when (jtruthy v)
              (let ([l (if (and (jkw? v) (member (jkw-name v) '("relaxed" "strict"))) (jkw-name v) "normal")])
                (for-each (lambda (n) (hashtable-set! deprecated-cells (assq n env) l)) names)))))
        attrs)))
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
  ;; compile.c janetc_shadowcheck: a name that means no local or program binding, but a macro.
  (define (macro-shadow-lints! env names)
    (for-each (lambda (n)
                (when (and (or (hashtable-ref macros n #f) (hashtable-ref core-macros n #f))
                           (not (assq n env)) (not (char=? (string-ref (symbol->string n) 0) #\_)))
                  (lint! "normal" (format "binding ~a is shadowing a macro" n))))
              names))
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
  ;; An error of a macro Janet writes in Janet and janetc lowers itself.
  (define (macro-fail fmt . args) (set! macro-error? #t) (fail "(macro) ~a" (apply format fmt args)))
  (define macro-error? #f)

  ;; ---- source positions, lints and compile errors ----------------------------------------
  ;; The position (line . column) compile.c would have in current_mapping: that of the innermost
  ;; enclosing form that has one. Not restored when an error leaves the lowering, so it is then
  ;; the error's (see lower-program/report). body-pos is that of the form whose body is lowered.
  (define cur-pos #f)
  (define body-pos #f)
  ;; The lints of the program being lowered, newest first, each (file position level message);
  ;; #f when none are collected (runtime eval has its own way, macro-lints).
  (define prog-lints #f)
  (define (lint! level msg)
    (when (and prog-lints fn-source-marks?)
      (let ([l (list fn-source-file cur-pos level msg)])
        (unless (member l prog-lints) (set! prog-lints (cons l prog-lints))))))
  ;; Janet 1.43.1's core macros with their least and greatest argument counts (-1: no limit).
  (define core-macros
    (let ([t (make-eq-hashtable)])
      (for-each (lambda (e) (hashtable-set! t (car e) (cdr e)))
        '((%= 1 -1) (*= 1 -1) (++ 1 1) (+= 1 -1) (-- 1 1) (-= 1 -1) (-> 1 -1) (->> 1 -1) (-?> 1 -1)
          (-?>> 1 -1) (/= 1 -1) (and 0 -1) (as-> 2 -1) (as-macro 1 -1) (as?-> 2 -1) (assert 1 2)
          (assertf 2 -1) (case 1 -1) (catseq 1 -1) (chr 1 1) (comment 0 -1) (compif 2 3) (comptime 1 1)
          (compwhen 1 -1) (cond 0 -1) (coro 0 -1) (def- 1 -1) (default 2 2) (defdyn 1 -1) (defer 1 -1)
          (defmacro 1 -1) (defmacro- 1 -1) (defn 1 -1) (defn- 1 -1) (delay 0 -1) (doc 0 1) (each 2 -1)
          (eachk 2 -1) (eachp 2 -1) (edefer 1 -1) (ev/do-thread 0 -1) (ev/gather 0 -1) (ev/spawn 0 -1)
          (ev/spawn-thread 0 -1) (ev/with-deadline 1 -1) (ev/with-lock 1 -1) (ev/with-rlock 1 -1)
          (ev/with-wlock 1 -1) (ffi/defbind 2 -1) (ffi/defbind-alias 3 -1) (fiber-fn 1 -1) (for 3 -1)
          (forever 0 -1) (forv 3 -1) (generate 1 -1) (if-let 2 3) (if-not 2 3) (if-with 2 3) (import 1 -1)
          (juxt 0 -1) (label 1 -1) (let 1 -1) (loop 1 -1) (match 1 -1) (or 0 -1) (prompt 1 -1)
          (protect 0 -1) (repeat 1 -1) (seq 1 -1) (short-fn 1 2) (tabseq 2 -1) (toggle 1 1) (tracev 1 1)
          (try 2 2) (unless 1 -1) (use 0 -1) (var- 1 -1) (varfn 1 -1) (when 1 -1) (when-let 1 -1)
          (when-with 1 -1) (with 1 -1) (with-dyns 1 -1) (with-env 1 -1) (with-syms 1 -1) (with-vars 1 -1)))
      t))
  (define (check-macro-arity mn mx n)
    (cond [(< n mn) (fail "macro arity mismatch, expected at least ~a, got ~a" mn n)]
          [(and (>= mx 0) (> n mx)) (fail "macro arity mismatch, expected at most ~a, got ~a" mx n)]))
  ;; The argument counts of a special form (specials.c) or of a macro janetc lowers itself.
  (define (check-special-arity head args)
    (let ([n (length args)])
      (case head
        [(quote quasiquote splice) (unless (= n 1) (fail "expected 1 argument to ~a" head))]
        [(if) (unless (<= 2 n 3) (fail "expected 2 or 3 arguments to if"))]
        [(set) (unless (= n 2) (fail "expected 2 arguments to set"))]
        [(while) (when (= n 0) (fail "expected at least 1 argument to while"))]
        [(break) (when (> n 1) (fail "expected at most 1 argument"))]
        [(def var) (when (< n 2) (fail "expected at least 2 arguments to ~a" head))]
        [(unquote) (fail "cannot use unquote here")]
        [(fn) (when (= n 0) (fail "expected at least 1 argument to function literal"))]
        [else (let ([a (hashtable-ref core-macros head #f)]) (when a (check-macro-arity (car a) (cadr a) n)))])))

  ;; ---- compile-time evaluation (macros) -------------------------------------
  (define ct-env #f)
  (define macros (make-eq-hashtable))
  ;; Macro function -> its name, so a macro value unquoted into an expansion can be expanded.
  (define macro-values (make-eq-hashtable))
  ;; Procedure value -> Janet names bound to it (builtins, top-level defns, forced top-level
  ;; defs), each with its Scheme name. A closure that a macro unquotes into its expansion is emitted as a reference to
  ;; one of these names: generated code is written to a file, so it cannot hold the value.
  (define value-names (make-eq-hashtable))
  (define (register-value! v name sym)
    (when (procedure? v)
      (let ([ns (hashtable-ref value-names v '())])
        (unless (assq name ns) (hashtable-set! value-names v (cons (cons name sym) ns))))))
  ;; True while a macro body is lowered: a free symbol naming a macro then means the macro's
  ;; function, which only exists at compile time.
  (define ct-lowering? #f)
  (define (init-ct-env!)
    (set! ct-env (copy-environment (environment '(chezscheme) '(janet runtime)) #t))
    (set! macros (make-eq-hashtable))
    (set! ct-pending (make-eq-hashtable))
    (set! redef? #f)
    (set! redef-names '())
    (set! macro-values (make-eq-hashtable))
    (set! value-names (make-eq-hashtable))
    (define-top-level-value '%%macro-ref (lambda (name) (hashtable-ref macros name #f)) ct-env)
    (define-top-level-value '%%register-value! register-value! ct-env)
    (define-top-level-value '%%ct-dirty! (lambda (n x) (ct-dirty! n x)) ct-env)
    ;; Code run at compile time keeps the trace test (see lower-program).
    (eval '(define-syntax %trace-entry
             (syntax-rules () [(_ f name args) (if (eq? (unbox jtrace-on) 0) (void) (jtrace-call f name args))]))
          ct-env)
    (eval '(define-syntax %fn-source (syntax-rules () [(_ f thunk) f] [(_ f thunk c) f])) ct-env)
    (eval '(define-syntax %activation (syntax-rules () [(_ v c) c])) ct-env)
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
    (eval '(define-syntax %top-tail (syntax-rules () [(_ e) e])) ct-env)
    (eval '(define-syntax %frames-get (syntax-rules () [(_) #f])) ct-env)
    (eval '(define-syntax %frames-set! (syntax-rules () [(_ v) (void)])) ct-env)
    (vector-for-each
      (lambda (name) (guard (c [#t (void)]) (register-value! (ct-eval (rt-name name)) name (rt-name name))))
      (hashtable-keys (builtins))))
  ;; Top-level definitions (ct-define!, ct-define-lazy!) are evaluated in ct-env only once code
  ;; evaluated there names them, since most are used by no macro and each costs a compilation:
  ;; ct-pending maps the Scheme name to (expr . action), action defining it.
  (define ct-pending (make-eq-hashtable))
  (define (ct-need! expr)
    (cond [(symbol? expr)
           (let ([p (hashtable-ref ct-pending expr #f)])
             (when p
               (hashtable-delete! ct-pending expr)
               (ct-need! (car p))
               ((cdr p))))]
          [(pair? expr) (ct-need! (car expr)) (ct-need! (cdr expr))]
          [(vector? expr) (vector-for-each ct-need! expr)]
          [else (void)]))
  (define (ct-eval expr) (ct-need! expr) (eval expr ct-env))
  (define (define-macro! name fn-form env)
    (let ([m (ct-eval (fluid-let ([ct-lowering? #t]) (lower fn-form env)))])
      (hashtable-set! macros name m)
      (hashtable-set! macro-values m name)))
  ;; Best effort: a helper that cannot be evaluated at compile time is simply unavailable to macros.
  (define (ct-define! name expr)
    (let ([n (mangle name)])
      (hashtable-set! ct-pending n
        (cons expr
              (lambda ()
                (guard (c [#t (void)])
                  (eval `(define ,n ,expr) ct-env)
                  (register-value! (eval n ct-env) name n)))))))
  ;; A top-level def/var is visible to macros, as in Janet, where each top-level form runs
  ;; before the next is compiled. Its value is computed only when a macro first reads it, so
  ;; side effects of top-level code (I/O, sockets) do not happen at compile time otherwise.
  (define (ct-define-lazy! name expr)
    (let* ([n (mangle name)] [v (string->symbol (format "%%ct-~a" n))])
      (hashtable-set! ct-pending n (cons expr (lambda ()
      (guard (c [#t (void)])
        (eval `(begin
                    (define ,v (lambda () (let ([x ,expr]) (%%register-value! x ',name ',n) (set! ,v (lambda () x)) x)))
                    (define-syntax ,n
                      (identifier-syntax [id (,v)] [(set! id e) (let ([x e]) (set! ,v (lambda () x)) (%%ct-dirty! ',n x))]))) ct-env)))))))
  ;; Top-level vars a macro assigned while the current form was expanded, as (Scheme name . value).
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
                                   (and (memq (hashtable-ref top-vars (car p) #f) '(var ref))
                                        (or (number? x) (string? x) (jkw? x) (boolean? x) (eq? x jnil))
                                        (if (eq? (hashtable-ref top-vars (car p) #f) 'ref)
                                            `(%ref-set! ,(car p) ',x)
                                            `(set! ,(car p) ',x)))))
                               d))])
        (if (null? sets) e `(begin ,@sets ,e)))))
  ;; Under runtime eval a macro sees its form as (dyn :macro-form), for maclintf.
  (define (call-macro m x)
    (define (run)
      (guard (c [(not (and (who-condition? c) (eq? (condition-who c) 'janetc)))
                 (set! macro-error? #t) (fail "(macro) ~a" (condition-text c))])
        (apply m (cdr x))))
    (when (and (or prog-lints eval-env) (not (and (symbol? (car x)) (not (list? x)))))
      (let* ([mask (procedure-arity-mask m)] [n (length (cdr x))])
        (unless (logbit? n mask)
          (check-macro-arity (- (integer-length (logand mask (- mask))) 1) (if (< mask 0) -1 (- (integer-length mask) 1)) n))))
    (macro-result
      (if (or free-symbol-hook prog-lints)
          (let* ([k ($kw "macro-form")] [old ($dyn k)] [lk ($kw "macro-lints")] [old-lints ($dyn lk)]
                 [lints (and prog-lints ($make-array))] [fk ($kw "current-file")] [old-file ($dyn fk)])
            (dynamic-wind
              (lambda () ($setdyn k x) (when lints ($setdyn lk lints) ($setdyn fk fn-source-file)))
              (lambda ()
                (let ([r (run)])
                  ;; maclintf's lints: [level line column message]
                  (when lints
                    (for-each (lambda (l)
                                (let ([ln ($get l 1)] [cl ($get l 2)])
                                  (fluid-let ([cur-pos (if (and (fixnum? ln) (fixnum? cl)) (cons ln cl) cur-pos)])
                                    (lint! ($string ($get l 0)) ($string ($get l 3))))))
                              ($->list lints)))
                  r))
              (lambda () ($setdyn k old) (when lints ($setdyn lk old-lints) ($setdyn fk old-file)))))
          (run))))
  ;; Source brackets are immutable vectors (bracket tuples) and source parens lists; a tuple a
  ;; macro builds at run time (`tuple`, `[...]` evaluated) is a mutable vector, which is a paren
  ;; tuple, so it becomes a list (tuple/type :parens is a call, as in Janet).
  (define (macro-result x)
    (cond [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0))
           (map macro-result (vector->list x))]
          [(vector? x) (let ([v (vector-map macro-result x)])
                         (if (for-all eq? (vector->list v) (vector->list x)) x (vector->immutable-vector v)))]
          [(pair? x) (let ([a (macro-result (car x))] [d (macro-result (cdr x))])
                       (if (and (eq? a (car x)) (eq? d (cdr x))) x (cons a d)))]
          [else x]))
  (define (macro-form? x env)
    (and (pair? x)
         ;; As compile.c macroexpand1: the head resolves in the environment, so a local
         ;; binding does not hide a macro of the same name.
         (or (and (symbol? (car x)) (hashtable-ref macros (car x) #f))
             (and (procedure? (car x)) (hashtable-contains? macro-values (car x)) (car x)))))
  ;; Expands macros at the head, and maps private definers (defn- ...) to their public forms.
  (define (expand-macros x env)
    (let ([m (macro-form? x env)])
      (cond ;; boot.janet's varfn rebinds through the environment table at run time, which a
            ;; compiled program does not consult; a var defined, or set when one exists, is the
            ;; same binding. Metadata modifiers are dropped.
            [(and (pair? x) (eq? (car x) 'varfn) (not (bound? env 'varfn)) (pair? (cdr x)) (symbol? (cadr x)))
             (let ([f `(fn ,(cadr x) ,@(cdr (defn->fn (cons 'defn (cdr x)))))])
               (if (memq (kind env (cadr x)) '(var ref)) `(set ,(cadr x) ,f) `(var ,(cadr x) ,f)))]
            [m (expand-macros (call-macro m x) env)]
            ;; Under runtime eval a private def or var keeps Janet's :private attribute, so its
            ;; environment entry is not exported by import*.
            [(and eval-env (pair? x) (memq (car x) '(def- var-)) (pair? (cdr x)) (pair? (cddr x)))
             (cons* (if (eq? (car x) 'def-) 'def 'var) (cadr x) ($kw "private") (cddr x))]
            [(and (pair? x) (assq (car x) '((def- . def) (var- . var) (defn- . defn) (defmacro- . defmacro))))
             => (lambda (p)
                  (when (and module-scope (= fn-depth 0))
                    (for-each (lambda (n) (hashtable-set! (mscope-private module-scope) n #t)) (definer-names x)))
                  (cons (cdr p) (cdr x)))]
            [else x])))
  ;; A procedure value found in code (unquoted into a macro expansion) -> a reference to a name bound to it.
  (define (value-ref v env)
    (let ([p (find (lambda (p) (or (eq? (cdr p) (rt-name (car p)))
                                   (hashtable-ref top-vars (cdr p) #f)
                                   (and (bound? env (car p)) (eq? (mangle (car p)) (cdr p)))))
                   (hashtable-ref value-names v '()))])
      (cond [p (cdr p)]
            [(hashtable-ref macro-values v #f)
             => (lambda (m) (fail "macro ~a used as a value outside as-macro" m))]
            ;; Code eval runs is never written to a file, so it can hold the function itself.
            [eval-env `',v]
            [else (fail "cannot embed ~a in compiled code: it is bound to no name in scope" ($describe v))])))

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
    (let qd ([x x] [level 0])
      (define (q x) (qd x level))
      ;; Inside a quasiquote, both ;x and ,;x splice x into the enclosing sequence.
      (define (splice-of i)
        (and quasi? (= level 0) (pair? i)
             (cond [(eq? (car i) 'splice) (cadr i)]
                   [(and (eq? (car i) 'unquote) (pair? (cdr i)) (pair? (cadr i)) (eq? (caadr i) 'splice)) (cadadr i)]
                   [else #f])))
      (define (seq items)
        (if (exists splice-of items)
            `(append ,@(map (lambda (i) (let ([e (splice-of i)])
                                          (if e `($splice-list ,(lower e env)) `(list ,(q i)))))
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
        ;; A quoted [...] keeps its brackets; see bracket-tuple? in the runtime.
        [(vector? x) (keep-map x `(apply $tuple/brackets ,(seq (vector->list x))))]
        [(jarray? x) `(list->jarray ,(seq ($->list x)))]
        [(hashtable? x) `(apply ,(if (jtable? x) '$make-table '$make-struct) ,(seq (sorted-kvs x)))]
        [(jbuffer? x) `($make-buffer ,(jbuffer->string x))]
        [(jint? x) `(make-jint ',(jint-kind x) ,(jint-v x))]
        [(symbol? x) `',x]
        [(jkw? x) (kw-ref x)]
        [(eq? x jnil) '(void)]
        [(procedure? x) (value-ref x env)]
        [else x])))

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
      [else (fail "invalid binding pattern ~a" ($describe pat))]))

  ;; ---- break ----------------------------------------------------------------------------
  ;; Lowers via `thunk`, in an escape continuation if its code breaks to it. Whether it does is
  ;; known once it is lowered, since a macro may expand to a break.
  (define break-used? #f)
  (define (with-break thunk)
    (let ([b (temp "break")])
      (let-values ([(code used?) (fluid-let ([break-target b] [break-used? #f]) (let ([c (thunk)]) (values c break-used?)))])
        (if used? `(call/1cc (lambda (,b) ,code)) code))))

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
                            (and fn-source-marks? (not ct-lowering?) last-pos))])
      (lower-fn* form env)))
  (define (lower-fn form env)
    (cond
      [(and fn-source-marks? (= fn-depth 0) (not ct-lowering?) top-form (sees-top-locals? env)
            (let* ([root `(fn [] ,top-form)]
                   [path (form-path root form)]
                   [src (and path (if free-symbol-hook
                                      (list 'quote root)
                                      (guard (c [#t #f]) (quote-data root env #f))))])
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
              [src (if free-symbol-hook (list (quote quote) sform) (guard (c [#t #f]) (quote-data sform env #f)))]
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
      (unless (or (vector? params) (pair? params)) (fail "fn: expected parameter tuple, got ~a" ($describe params)))
      (let loop ([ps (tuple-items params)] [req '()] [opt '()] [mode 'req])
        (define (done rest) (build-lambda named (and kw-named (not defn-self) (jkw-name (cadr form))) (reverse req) (reverse opt) rest body env))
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
  (define (build-lambda named kw-name req opt rest body env)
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
             [env (let ([env (const! (extend env names) (length names))]) (fluid-let ([eval-env #f] [prog-lints #f]) (const! (extend env (if named (list named) '()) 'fn) (if named 1 0))))]
             [code (fluid-let ([fn-depth (+ fn-depth 1)] [break-target #f] [defn-self #f])
                     (with-break (lambda () (lower-body body env))))]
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
             ;; The name the function shows: its own, or its keyword name, which binds nothing.
             [shown (cond [self (symbol->string self)] [else kw-name])]
             [envs-nm (and (fx> envs 0) (string->symbol (if shown (format "%janet-envs-~a ~a" envs shown) (format "%janet-envs-~a" envs))))]
             ;; S, the closure's own binding: the entry test of uncaught-error frames (%tf-fn,
             ;; lower-program) compares it with the callee a tail call names. A defn's function
             ;; is the letrec* binding of its name; an anonymous one is bound here.
             [self-ok? (and self (not (memq self names)))]
             [S (cond [self-ok? (mangle self)] [envs-nm envs-nm] [kw-name (scheme-name "kw " (string->symbol kw-name))]
                      [else (string->symbol (format "%jself~a" fn-depth))])]
             [fn-name shown]
             [fn-src (and fn-source-marks? (not ct-lowering?) (string? fn-source-file) fn-source-file)]
             [body-lam (if exact-opt?
                           `(%tf-fn ,fn-name ,fn-src ,S %opt-body (lambda ,(append req-vars opt-vars) (%activation ,act ,code)))
                           `(%tf-fn ,fn-name ,fn-src ,S ,S (lambda ,(if more (append req-vars more) req-vars) (%activation ,act ,code))))]
             ;; [a &opt b c]: (letrec ([%opt-body (lambda (a b c) body)]) (case-lambda [(a)
             ;; (%opt-body a nil nil)] ... [(a b c) (%opt-body a b c)])). Chez names the
             ;; case-lambda after the binding it is in, as it would the lambda; %opt-body's name
             ;; is fixed, since only these clauses refer to it.
             [inner (if exact-opt?
                        (let ([all (append req-vars opt-vars)] [n (length req-vars)])
                          `(letrec ([%opt-body ,body-lam])
                             (case-lambda
                               ,@(map (lambda (k)
                                        (let ([given (list-head all (+ n k))])
                                          (let ([call `(%opt-body ,@given ,@(make-list (- (length opt-vars) k) '(void)))])
                                            `[,given ,(if traced? `(begin ,(trace `(list ,@given)) ,call) call)])))
                                      (iota (+ (length opt-vars) 1))))))
                        body-lam)]
             ;; Chez names the lambda %janet-envs-N, from which marshal reads the env count.
             [inner (cond [self-ok? (if envs-nm `(let ([,envs-nm ,inner]) ,envs-nm) inner)]
                          [else `(letrec ([,S ,inner]) ,S)])])
        (let ([f (if named `(letrec ([,(mangle named) ,inner]) ,(mangle named)) inner)])
          (if (and rest (memq (car rest) '(keys named)))
              `(jkeys-fn! ,f ,(+ (length req) (length opt))
                          ,(and (eq? (car rest) 'named) `(list ,@(map (lambda (n) `($kw ,(symbol->string n))) (cdr rest)))))
              f)))))

  ;; |(+ $ 1): parameters are $, $N (N up to 9999, as boot.janet's max-shortfn-params) and $& (rest).
  ;; Only those the body refers to count: as macex, not those in quoted data or a nested short-fn.
  (define (lower-short-fn body name env)
    (let ([max-idx -1] [rest? #f])
      (let scan ([x body])
        (cond [(and (pair? x) (memq (car x) '(quote short-fn))) (void)]
              [(and (pair? x) (eq? (car x) 'quasiquote))
               (let qq ([x (cdr x)])
                 (cond [(and (pair? x) (eq? (car x) 'unquote)) (scan (cdr x))]
                       [(pair? x) (qq (car x)) (qq (cdr x))]
                       [(vector? x) (vector-for-each qq x)]
                       [(jarray? x) (for-each qq ($->list x))]
                       [(hashtable? x) (for-each qq (sorted-kvs x))]))]
              [(pair? x) (scan (car x)) (scan (cdr x))]
              [(vector? x) (vector-for-each scan x)]
              [(jarray? x) (for-each scan ($->list x))]
              [(hashtable? x) (for-each scan (sorted-kvs x))]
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
        (fluid-let ([short-fn-body? #t]) (lower-fn `(fn ,name ,params ,@alias ,body) env)))))
  ;; short-fn macro-expands its whole body first (boot.janet macex), set targets included, so
  ;; there a target like (-- x) becomes (set x ...), a 3-element l-value that set rejects.
  (define short-fn-body? #f)

  ;; ---- modules -------------------------------------------------------------------------
  ;; (import ./path :as name | :prefix "p/") and (use ./path) lower the module's forms in place,
  ;; once, whatever the number of its imports, as Janet's module cache does. They are lowered in
  ;; a scope of their own: its names are those of the core and of its own imports, and its
  ;; top-level names get Scheme names of their own (renames), so they never meet another
  ;; module's or the program's. At its end (the |janetc end module| form) the importer's scope
  ;; returns, with an entry for each public name under the import's prefix.
  ;; file -> its exports (see module-exports), or 'loading while its forms are lowered.
  (define imported (make-hashtable string-hash string=?))
  ;; The scope of the module being lowered, #f for the program: id its Scheme names' word,
  ;; own the names it has defined, private those import does not take, entries the code of its
  ;; names' binding tables (key and value expressions) and macros' registrations.
  (define-record-type mscope (fields id own private entries))
  (define module-scope #f)
  (define module-count 0)
  (define program-own (make-eq-hashtable))
  ;; Scheme names of the top-level bindings lowered so far -> their kind.
  (define top-vars (make-eq-hashtable))
  ;; The environment and the macros of the prelude, which every module starts from.
  (define base-env #f)
  (define base-macros #f)
  (define (init-modules!)
    (set! renames (make-eq-hashtable))
    (set! imported (make-hashtable string-hash string=?))
    (set! module-scope #f) (set! module-count 0) (set! base-env #f) (set! base-macros #f)
    (set! program-own (make-eq-hashtable))
    (set! top-vars (make-eq-hashtable)))
  ;; Before a top-level definition binds names (its value already lowered): a module's name, or
  ;; a program's that now means the prelude's or an import's, gets its Scheme name.
  (define (declare-top! names)
    (when base-env
      (let ([own (if module-scope (mscope-own module-scope) program-own)])
        (for-each
          (lambda (n)
            (unless (hashtable-ref own n #f)
              (cond [module-scope (hashtable-set! renames n (scheme-name (mscope-id module-scope) n))]
                    [(or (hashtable-ref renames n #f) (bound? base-env n)) (hashtable-set! renames n (scheme-name "main " n))])
              (hashtable-set! own n #t)))
          names))))
  (define (note-top! env names)
    (when base-env
      (for-each (lambda (n) (hashtable-set! top-vars (mangle n) (if (cell? env n) 'cell (kind env n)))) names)))
  ;; The public names of the module env ends: (name cell Scheme-name entry-code), then its
  ;; macros: (name function registration-code).
  (define (module-exports env)
    (let ([seen (make-eq-hashtable)] [private (mscope-private module-scope)] [entries (mscope-entries module-scope)])
      (let loop ([e env] [vars '()])
        (cond
          [(or (null? e) (eq? e base-env))
           (let-values ([(ks vs) (hashtable-entries macros)])
             (cons vars
                   (list-sort (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b))))
                              (filter values
                                      (map (lambda (k v) (and (not (eq? v (hashtable-ref base-macros k #f))) (not (hashtable-ref private k #f))
                                                              (list k v (hashtable-ref entries k #f))))
                                           (vector->list ks) (vector->list vs))))))]
          [(or (hashtable-ref seen (caar e) #f) (not (memq (cdar e) '(var fn ref)))) (loop (cdr e) vars)]
          [else (let ([n (caar e)])
                  (hashtable-set! seen n #t)
                  (loop (cdr e) (if (hashtable-ref private n #f) vars
                                    (cons (list n (car e) (mangle n) (hashtable-ref entries n #f)) vars))))]))))
  ;; Binds a module's exports in the scope being lowered, as boot.janet's merge-module: returns
  ;; the extended env and the code registering the program's entries.
  (define (bind-exports exports prefix export? only env)
    (let ([take? (lambda (x) (or (not only) (memq (car x) only)))]
          [new-name (lambda (n) (string->symbol (string-append prefix (symbol->string n))))]
          [own (if module-scope (mscope-own module-scope) program-own)] [codes '()])
      (define (scope! new code)
        (hashtable-delete! own new)
        (when module-scope
          (if export?
              (begin (hashtable-delete! (mscope-private module-scope) new)
                     (when code (hashtable-set! (mscope-entries module-scope) new code)))
              (hashtable-set! (mscope-private module-scope) new #t))))
      (for-each
        (lambda (x)
          (let ([new (new-name (car x))] [m (cadr x)] [code (caddr x)])
            (hashtable-set! macros new m)
            (scope! new code)
            (when (and code (not module-scope)) (set! codes (cons `(jmacro-register! ',new ,code) codes)))))
        (filter take? (cdr exports)))
      (let ([env (append
                   (map (lambda (x)
                          (let* ([new (new-name (car x))] [cell (cadr x)] [code (cadddr x)] [c (cons new (cdr cell))])
                            (hashtable-set! renames new (caddr x))
                            (hashtable-delete! macros new)
                            (scope! new code)
                            (for-each (lambda (t) (let ([v (hashtable-ref t cell #f)]) (when v (hashtable-set! t c v))))
                                      (list const-cells const-call-info local-call-info cell-cells deprecated-cells))
                            (when (and code (not module-scope))
                              (set! codes (cons `($setdyn ',new ($make-table ,@code ,@(if export? '() (list (kw-ref ($kw "private")) #t)))) codes)))
                            c))
                        (filter take? (car exports)))
                   env)])
        (values env (reverse codes)))))
  ;; A path as module/expand-path leaves it: no . segments, and none that .. undoes.
  (define (clean-path p)
    (let* ([abs? (and (> (string-length p) 0) (char=? (string-ref p 0) #\/))]
           [segs (let split ([cs (string->list p)] [seg '()] [acc '()])
                   (cond [(null? cs) (reverse (cons (list->string (reverse seg)) acc))]
                         [(char=? (car cs) #\/) (split (cdr cs) '() (cons (list->string (reverse seg)) acc))]
                         [else (split (cdr cs) (cons (car cs) seg) acc)]))]
           [out (let loop ([segs segs] [out '()])
                  (cond [(null? segs) (reverse out)]
                        [(member (car segs) '("" ".")) (loop (cdr segs) out)]
                        [(and (string=? (car segs) "..") (pair? out) (not (string=? (car out) ".."))) (loop (cdr segs) (cdr out))]
                        [else (loop (cdr segs) (cons (car segs) out))]))])
      (string-append (if abs? "/" "")
                     (if (null? out) "" (fold-left (lambda (a b) (string-append a "/" b)) (car out) (cdr out))))))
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
    (if (and (pair? f) (memq (car f) '(def def- var var- defn defn- defmacro defmacro-)) (pair? (cdr f)))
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
  ;; An import form's option, or #f.
  (define (import-opt opts k)
    (let loop ([o opts]) (cond [(or (null? o) (null? (cdr o))) #f]
                               [(and (jkw? (car o)) (string=? (jkw-name (car o)) k)) (cadr o)]
                               [else (loop (cddr o))])))
  ;; Each module an import or use form names, as (path . options).
  (define (import-specs f)
    (if (eq? (car f) 'use)
        (map (lambda (p) (list p ($kw "prefix") "")) (cdr f))
        (list (cdr f))))
  ;; The forms that stand for an import form.
  (define (load-modules f) (apply append (map load-module (import-specs f))))
  (define (load-module spec)
    (let* ([path (path-string (car spec))]
           [file (clean-path (resolve-module (car spec) current-dir))]
           [opts (cdr spec)]
           [opt (lambda (k) (import-opt opts k))]
           [prefix (cond [(opt "as") => (lambda (a) (string-append (path-string a) "/"))]
                         [(opt "prefix") => path-string]
                         ;; the last segment of the path, up to its first dot
                         [else (let* ([n (path-last path)]
                                      [dot (let loop ([i 0]) (cond [(= i (string-length n)) i] [(char=? (string-ref n i) #\.) i] [else (loop (+ i 1))]))])
                                 (string-append (substring n 0 dot) "/"))])]
           [export? (and (opt "export") (jtruthy (opt "export")))]
           [only (cond [(opt "only") => (lambda (o) (cond [(vector? o) (vector->list o)] [(jarray? o) ($->list o)] [else o]))] [else #f])]
           [bind-form (lambda (exports) (list '|janetc bind module| exports prefix export? only))])
      (cond
        ;; Under runtime eval the module is loaded as Janet does, by a call of import*.
        [eval-env (list (import-call path prefix opts))]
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
         (list (import-call path prefix opts))]
        [(eq? (hashtable-ref imported file #f) 'loading)
         `((error ,(string-append "circular dependency " file " detected")))]
        [(and (hashtable-ref imported file #f) (not (and (opt "fresh") (jtruthy (opt "fresh")))))
         => (lambda (_) (list (bind-form (hashtable-ref imported file #f))))]
        [else
          (hashtable-set! imported file 'loading)
          `((|janetc begin module| ,file)
            ,@(read-janet-program file)
            (|janetc end module| ,file ,bind-form))])))
  (define (import-call path prefix opts)
    `(import* ,path ,($kw "prefix") ,prefix
              ,@(let loop ([o opts])
                  (cond [(or (null? o) (null? (cdr o))) '()]
                        [(and (jkw? (car o)) (member (jkw-name (car o)) '("as" "prefix"))) (loop (cddr o))]
                        [(and (jkw? (car o)) (string=? (jkw-name (car o)) "only")) (cons* (car o) (list 'quote (cadr o)) (loop (cddr o)))]
                        [else (cons* (car o) (cadr o) (loop (cddr o)))]))))
  ;; The scopes around the module being lowered, restored at its end.
  (define scope-stack '())
  (define (lower-module-marker f more env top?)
    (define (set-file! e rest)
      `(begin ($setdyn ,(kw-ref ($kw "current-file")) ,e) ,rest))
    (unless (eq? (car f) '|janetc bind module|) (set! body-pos #f))
    (case (car f)
      [(|janetc begin module|)
       (let ([file (cadr f)])
         (set! scope-stack (cons (list env renames module-scope macros current-dir fn-source-file cur-pos) scope-stack))
         (set! module-count (+ module-count 1))
         (set! renames (make-eq-hashtable))
         (set! module-scope (make-mscope (format "m~a " module-count) (make-eq-hashtable) (make-eq-hashtable) (make-eq-hashtable)))
         (set! macros (hashtable-copy (or base-macros macros) #t))
         (set! current-dir (let ([d (path-parent file)]) (if (string=? d "") "." d)))
         (set! fn-source-file file)
         (set-file! file (lower-body* more (or base-env '()) top?)))]
      [(|janetc end module|)
       (let ([exports (module-exports env)] [s (car scope-stack)])
         (set! scope-stack (cdr scope-stack))
         (hashtable-set! imported (cadr f) exports)
         (set! renames (cadr s)) (set! module-scope (caddr s)) (set! macros (cadddr s))
         (set! current-dir (list-ref s 4)) (set! fn-source-file (list-ref s 5))
         (let ([file fn-source-file])   ; the rest may change it
           (set-file! file (lower-module-marker ((caddr f) exports) more (car s) top?))))]
      [else   ; (|janetc bind module| exports prefix export? only)
       (let-values ([(env codes) (apply bind-exports (append (cdr f) (list env)))])
         (with-entries codes (lower-body* more env top?)))]))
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
      [(and (procedure? (car x)) (hashtable-contains? macro-values (car x))) '()]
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
      (define (entry n) `(,@kvs ,(kw-ref ($kw "value")) ,(mangle n) ,@(eval-source-map attrs)))
      (cond [module-scope (for-each (lambda (n) (module-entry! n (entry n))) names) '()]
            [else (map (lambda (n) `($setdyn ',n ($make-table ,@(entry n))))
                       (filter (lambda (n) (not (memv #\space (string->list (symbol->string n))))) names))])))
  ;; A module's binding tables are made where it is imported, under the import's prefix.
  (define (module-entry! n code) (hashtable-set! (mscope-entries module-scope) n code))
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
  (define (lower-body forms env) (lower-body* forms env #f))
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
    (if (and (eq? (car f) 'def) top? (= fn-depth 0) (symbol? pat) (not redef?) (pair? val)
             (not (memq (car val) '(fn quote quasiquote))) (mentions-negzero-op? val))
        `(z0 ,(lower val env))
        (lower val env)))
  ;; A form of a body, the first of forms, is at its own position, else at that of the form whose
  ;; body it is in, which the list of the forms after it keeps (body-poss). Forms inside it
  ;; without a position are at its.
  (define body-poss (make-weak-eq-hashtable))
  (define (at-form! forms)
    (let ([body (let ([p (hashtable-ref body-poss forms 'none)]) (if (eq? p 'none) body-pos p))])
      (when (and (pair? (cdr forms)) (not (hashtable-contains? body-poss (cdr forms))))
        (hashtable-set! body-poss (cdr forms) body))
      (set! cur-pos (or (sourcemap-of (car forms)) body))
      (set! body-pos cur-pos)))
  (define (at-expansion! f) (let ([p (sourcemap-of f)]) (when p (set! cur-pos p) (set! body-pos p))))
  ;; Janet runs each top-level form before it compiles the next, so a compile error stops a
  ;; program whose earlier forms have run. top-seq numbers the program's top-level forms, those
  ;; of its modules included, in order; with stop-at, the one so numbered and those after it
  ;; are replaced by the code stop-code, which reports the error and exits.
  (define top-seq 0)
  (define stop-at #f)
  (define stop-code #f)
  (define parse-failed? #f)
  (define stop-form (list '|janetc stop|))
  (define (stop-here? top?) (and stop-at top? base-env (= fn-depth 0) (>= top-seq stop-at)))
  ;; top? is true for the forms of the program's top-level scope (Janet's JANET_SCOPE_TOP).
  (define (lower-body* forms env top?)
    (if (null? forms)
        '(void)
        (let* ([f (begin (at-form! forms)
                         (when (and top? base-env (= fn-depth 0)) (set! top-seq (+ top-seq 1)))
                         (if (stop-here? top?) stop-form (expand-macros (car forms) env)))]
               [more (if (eq? f stop-form) '() (cdr forms))])
         (at-expansion! f)
         (fluid-let ([eval-map (if eval-env (or (sourcemap-of f) (sourcemap-of (car forms)) eval-body-map) eval-map)]
                     [user-map (if (and ref-vars? top? (= fn-depth 0) (not eval-env))
                                   (or (sourcemap-of (car forms)) (sourcemap-of f) user-map)
                                   user-map)]
                     [top-form (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?)) f top-form)]
                     [top-token (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?))
                                    (begin (set! top-counter (+ top-counter 1))
                                           (string->symbol (format "%top~a" top-counter)))
                                    top-token)])
          (when (and (pair? f) (memq (car f) '(def var defn defmacro)) (list? f)) (check-special-arity (car f) (cdr f)))
          (cond
            [(eq? f stop-form) stop-code]
            [(and (pair? f) (eq? (car f) '|janetc parse error|)) (set! cur-pos (cons (cadr f) (caddr f))) (set! parse-failed? #t) (fail "~a" (cadddr f))]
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
                   (let-values ([(binds names) (let ([code (const-def-code f pat val env top?)])
                                                 (when (and top? (= fn-depth 0)) (declare-top! (definer-names f)))
                                                 (destructure pat code env))])
                     (when (and (= fn-depth 0) (symbol? pat))
                       (ct-define-lazy! pat (cadar binds)))
                     (when (and redef? top? (= fn-depth 0) (symbol? pat))
                       (set! redef-names (cons pat redef-names)))
                     (if (and ref-vars? top? (= fn-depth 0) (eq? (car f) 'var) (not eval-env) (not ct-lowering?)
                              (for-all (lambda (n) (not (memv #\space (string->list (symbol->string n))))) names))
                         (let ([env2 (fluid-let ([top-binding? #t]) (extend env names 'ref))]
                               [last (caar (last-pair binds))])
                           (define t (temp "v"))
                           `(let* ,(if (null? more) (append binds `((,t ,last))) binds)
                              (let* ,(let ([kvs (append (var-attr-kvs names (reverse (cdr (reverse (cddr f)))) env)
                                                        (eval-source-map (reverse (cdr (reverse (cddr f))))))])
                                       (when module-scope
                                         (for-each (lambda (n) (module-entry! n `(,@kvs ,(kw-ref ($kw "ref")) ,(mangle n)))) names))
                                       (note-top! env2 names)
                                       (map (lambda (n) `(,(mangle n) (jvar-entry! ',(if module-scope #f n) ,(mangle n) ,@kvs))) names))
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
                            [_ (when (and top? (= fn-depth 0))
                                 (note-top! env2 names)
                                 (note-deprecated! env2 names (reverse (cdr (reverse (cddr f))))))]
                            [binds (if cells? (append binds (map (lambda (n) `(,(mangle n) (jcell ,(mangle n)))) names)) binds)])
                       `(let* ,binds ,(if (null? more)
                                          (if (null? entries) last `(begin ,@entries ,last))
                                          (with-entries entries (lower-body* more env2 top?))))))))))]
            ;; (upscope body...) is a block whose definitions stay visible after it.
            [(and (pair? f) (eq? (car f) 'upscope) (not (bound? env 'upscope)))
             (lower-body* (append (if (null? (cdr f)) (list jnil) (cdr f)) more) env top?)]
            [(defn-form? f)
             (let loop ([fs (list f)] [more more] [ps (list cur-pos)])
               (let ([nxt (and (pair? more) (not (and top? base-env (= fn-depth 0) stop-at (= (+ top-seq 1) stop-at)))
                               (begin (at-form! more) (expand-macros (car more) env)))])
                 ;; A name defined again ends the run: the redefinition shadows from there on.
                 (if (and nxt (defn-form? nxt) (not (memq (cadr nxt) (map cadr fs))))
                     (begin
                       (at-expansion! nxt)
                       (when (and top? base-env (= fn-depth 0)) (set! top-seq (+ top-seq 1)))
                       (loop (cons nxt fs) (cdr more) (cons cur-pos ps)))
                     (let* ([fs (reverse fs)] [names (map cadr fs)] [ps (reverse ps)] [_ (set! cur-pos (car ps))]
                            [_ (when (and top? (= fn-depth 0)) (declare-top! names))]
                            [env2 (const! (fluid-let ([top-binding? (and top? (= fn-depth 0))]) (extend env names 'fn)) (length names))]
                            [_ (unless (and top? (= fn-depth 0) redef?)
                                 (for-each (lambda (d) ((if (and top? (= fn-depth 0)) note-const-def! note-local-fn!)
                                                        env2 (cadr d) (let ([fn (defn->fn d)]) `(fn ,(cadr d) ,@(cdr fn))))) fs))]
                            [lams (map (lambda (d p) (set! cur-pos p) (set! body-pos p) (fluid-let ([defn-self (cadr d)]) (lower-fn (defn->fn d) env2))) fs ps)]
                            [entries (if top? (apply append (map (lambda (d) (binding-entries (list (cadr d)) (defn-attrs d) env2)) fs)) '())])
                       (when (= fn-depth 0)
                         (when top?
                           (note-top! env2 names)
                           (for-each (lambda (d) (note-deprecated! env2 (list (cadr d)) (defn-attrs d))) fs))
                         (for-each (lambda (n l) (ct-define! n l)) names lams))
                       `(letrec* ,(map (lambda (n l) (list (mangle n) l)) names lams)
                          ,(with-entries entries
                             (if (null? more) (mangle (car (last-pair names))) (lower-body* more env2 top?))))))))]
            [(and (pair? f) (eq? (car f) 'defmacro))
             (define-macro! (cadr f) (defn->fn f) env)
             ;; With macex in the program, the macro also exists at run time (see runtime-macros?).
             ;; A macro body that only works at compile time is left out. The function is named after
             ;; the macro, as defmacro's (fn name ...), for arity errors.
             (let* ([reg (and runtime-macros?
                             (guard (c [#t #f])
                               (let ([code (lower `(fn ,(cadr f) ,@(cdr (defn->fn f))) env)])
                                 (cond [module-scope (module-entry! (cadr f) code) #f]
                                       [else `(jmacro-register! ',(cadr f) ,code)]))))]
                   [rest (lower-body* more env top?)])
               ;; Under eval, a top-level macro also gets its environment entry, as Janet's
               ;; defmacro, so dyn and macex in later evaluated code see it.
               (let* ([ent (and eval-env top? (= fn-depth 0)
                                (guard (c [#t #f])
                                  `(let ([t ($make-table)])
                                     ($put t ',($kw "macro") #t)
                                     ($put t ',($kw "value") ,(lower `(fn ,(cadr f) ,@(cdr (defn->fn f))) env))
                                     ($put ',eval-env ',(cadr f) t))))]
                      [pre (filter values (list reg ent))])
                 (if (null? pre) rest `(begin ,@pre ,rest))))]
            [(and (pair? f) (memq (car f) '(import use)))
             (lower-body* (append (load-modules f) more) env top?)]
            [(and (pair? f) (memq (car f) '(|janetc begin module| |janetc end module| |janetc bind module|)))
             (lower-module-marker f more env top?)]
            [(null? more) (with-scope-defs f env (lambda (env) (ct-sync top? env (lambda () (lower-top f (car forms) env top?)))))]
            [(and top? (redef-setting f env))
             => (lambda (v) (let ([e (lower f env)])
                              (set! redef? (eq? v 'on))
                              `(begin ,e ,(lower-body* more env top?))))]
            [else (with-scope-defs f env
                    (lambda (env)
                      (let* ([e (ct-sync top? env (lambda () (lower-top f (car forms) env top?)))] [rest (lower-body* more env top?)])
                        (if (and (pair? rest) (eq? (car rest) 'begin))
                            `(begin ,e ,@(cdr rest))
                            `(begin ,e ,rest)))))])))))

  ;; A top-level program form f (orig before macro expansion). Janet compiles a top-level form
  ;; that is a plain call without a tail call, and any other form with its tail calls as such
  ;; (%top-tail, for stack traces).
  (define (lower-top f orig env top?)
    (let ([e (lower f env)])
      (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?) (not eval-env)
               (pair? f) (not (def-form? f)) (not (defn-form? f))
               (not (and (eq? f orig) (not (eq? (car f) 'apply)) (not (and (symbol? (car f)) (or (memq (car f) core-specials) (not (bound? env (car f)))) (special (car f)))))))
          `(%top-tail ,e)
          e)))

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
             [(and ct-lowering? (hashtable-ref macros x #f)) => (lambda (m) `',m)]
             [(memq x eval-names) (rt-name x)]
             [(and free-symbol-hook (free-symbol-hook x))]
             ;; A macro used as a value (as in ~(,defn ...)) is its expander function, as in Janet.
             [(or (hashtable-ref macros x #f) (special-macro? x))
              (if (and free-symbol-hook (hashtable-ref macros x #f)) `(%%macro-ref ',x) `(jmacro-value ',x))]
             [(and (not free-symbol-hook) (runtime-prefixed? x)) `(jmodule-ref ',x)]
             [else (fail "unknown symbol ~a" x)])]
      [(jkw? x) (kw-ref x)]
      ;; emit.c loads an integer-valued literal in int16 range with JOP_LOAD_INTEGER, so an
      ;; evaluated -0.0 literal is +0 (quoted data and scan-number keep the sign).
      [(and (flonum? x) (fl= x 0.0)) (fl+ x 0.0)]
      [(eq? x jnil) '(void)]
      [(vector? x)
       (if (const-negzero-tuple? x env) (const-tuple-code x env) (lower-elements 'vector (vector->list x) env))]
      [(jarray? x) (lower-elements '$make-array ($->list x) env)]
      [(hashtable? x) (ordered (if (jtable? x) '$make-table '$make-struct)
                               (map (lambda (e) (lower e env)) (sorted-kvs x)))]
      [(jbuffer? x) `($make-buffer ,(jbuffer->string x))]
      [(jint? x) `(make-jint ',(jint-kind x) ,(jint-v x))]
      [(pair? x) (lower-list x env)]
      [(null? x) ''#()]   ; () evaluates to the empty tuple
      [(procedure? x) (value-ref x env)]
      [else x]))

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
    (let ([m (sourcemap-of x)])
      (cond [(not m) (lower-list* x env)]
            [else
             (let ([old cur-pos] [old-body body-pos])
               (set! cur-pos m) (set! body-pos m)
               (let ([r (if eval-env
                            (fluid-let ([eval-map m] [eval-body-map m]) (lower-list* x env))
                            (lower-list* x env))])
                 (set! cur-pos old) (set! body-pos old-body)
                 r))])))
  (define (lower-list* x env)
    (let ([head (car x)] [args (cdr x)])
      (cond
        [(macro-form? x env) (lower (expand-macros x env) env)]
        [(and (symbol? head) (or (memq head core-specials) (not (bound? env head))) (special head)) => (lambda (h) (set! last-special-form x) (when (list? args) (check-special-arity head args)) (h args env))]
        [else
         ;; A call in a program form records its position for stack traces (%at in a
         ;; function, %at0 in a top-level form; see lower-program).
         ;; A form without a position (a macro made it) is at the enclosing form's.
         (let ([p (and fn-source-marks? (not ct-lowering?) cur-pos)])
           (when (form-pos x) (set! last-pos p))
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
                                               `($splice-list ,(lower (cadr a) env))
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
            (let ([mn (or mn arity)] [mx (if var? -1 arity)])
              (if kind
                  (vector name arity mn mx kind
                          (if (eq? kind 'named)
                              (map symbol->string (filter symbol? (cdr (memq '&named (vector->list ps)))))
                              '()))
                  (vector name arity mn mx kind)))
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
         (let* ([named (cond [(symbol? (cadr x)) (symbol->string (cadr x))] [(jkw? (cadr x)) (jkw-name (cadr x))] [else #f])]
                [ps (if named (and (pair? (cddr x)) (caddr x)) (cadr x))])
           (and (vector? ps) (params-arity named ps)))))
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
                  [(procedure? v)
                   (if (core-function? v)
                       (let ([nm (core-function-name v)]) (and nm (hashtable-ref boot-fn-arities nm #f)))
                       (let ([info (jkeys-fn-info v)] [m (procedure-arity-mask v)])
                         (cond [info (vector (jfn-name v) (vector-ref info 0) (- (integer-length (logand m (- m))) 1) -1 'keys)]
                               ;; Exact and &opt functions: a bounded mask.
                               [(>= m 0) (let ([hi (- (integer-length m) 1)] [lo (- (integer-length (logand m (- m))) 1)])
                                           (vector (jfn-name v) hi lo hi #f))]
                               ;; & lowers to a rest argument: only the minimum is known.
                               [else (let ([lo (- (integer-length (logand m (- m))) 1)]) (vector (jfn-name v) lo lo -1 #f))])))]
                  [(or (number? v) (string? v) (jkw? v) (boolean? v) (symbol? v)) (list v)]
                  [else #f]))]
         [(and (hashtable-ref (builtins) head #f) (not eval-isolated?) (not (shadowed-builtin env head)))
          (hashtable-ref boot-fn-arities head #f)]
         [else #f])]
      [(or (number? head) (string? head) (jkw? head) (boolean? head)) (list head)]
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
              (let ([v (runtime-value (rt-name head))])
                (and (procedure? v) (not (logbit? n (procedure-arity-mask v))) #t))]
             [else #f]))))
  (define (call-arity-check! head args env)
    (let ([info (callee-const-info head env)])
      (when (and prog-lints info (vector? info) (fx= (vector-length info) 6)) (named-lints info args))
      (when info
        (let ([n (length (filter (lambda (a) (not (and (pair? a) (eq? (car a) 'splice)))) args))])
          (check-call-arity info n (exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) args))))))
  ;; The same lints for a call of a function the program defines, from its parameters.
  (define (named-lints info args)
    (unless (exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) args)
      (let ([arity (vector-ref info 1)] [kind (vector-ref info 4)] [named (vector-ref info 5)] [n (length args)] [d (arity-fn-text info)])
        (when (and (> n arity) (odd? (- n arity)))
          (lint! "normal" (format "odd number of named arguments to `&~a` function ~a" kind d)))
        (when (pair? named)
          (let loop ([ks (list-tail args (min n arity))])
            (when (pair? ks)
              (let ([k (car ks)])
                (unless (or (and (jkw? k) (member (jkw-name k) named)) (pair? k) (vector? k))
                  (lint! "normal" (format "unused named argument ~a to function ~a" ($describe k) d))))
              (loop (if (pair? (cdr ks)) (cddr ks) '()))))))))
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
    ;; A core function a macro unquoted into its expansion (,resume f), called as by its name.
    (define core-name
      (and (procedure? head)
           (let ([p (find (lambda (p) (eq? (cdr p) (rt-name (car p)))) (hashtable-ref value-names head '()))])
             (and p (car p)))))
    (if (and core-name (not (exists splice? args)))
        (if (or (bound? env core-name) (shadowed-builtin env core-name))
            (ordered (rt-name core-name) (map (lambda (a) (lower a env)) args))
            (lower-call core-name args env))
        (lower-call* head args env)))
  ;; An arithmetic operator whose second operand is a constant integer in -128..127 is one of
  ;; the VM's immediate instructions (cfuns.c opreduce, can_slot_be_imm), which look for a
  ;; method of the first operand only.
  (define imm-ops '((+ . "+") (- . "-") (* . "*") (/ . "/") (blshift . "<<") (brshift . ">>") (brushift . ">>")))
  (define (imm-arg? x env)
    (or (and (real? x) (or (fixnum? x) (and (flonum? x) (flinteger? x) (not (eqv? x -0.0)))) (<= -128 x 127))
        (and (symbol? x) (bound? env x)
             (let ([info (hashtable-ref const-call-info (assq x env) #f)])
               (and (pair? info) (fixnum? (car info)) (fx<= -128 (car info) 127))))))
  (define (imm-op? head args env)
    (and (assq head imm-ops) (= (length args) 2) (imm-arg? (cadr args) env)))
  (define (imm-fail head a b) `($arith-imm ,(cdr (assq head imm-ops)) ,a ,b))
  ;; The runtime call of (head a b), arg being b's form, where a and b are not both fixnums.
  (define (arith-slow head a b arg env)
    (if (and (assq head imm-ops) (imm-arg? arg env))
        `(if (number? ,a) (,(rt-name head) ,a ,b) ,(imm-fail head a b))
        `(,(rt-name head) ,a ,b)))
  (define (lower-call* head args env)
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
                                      [code (if (splice? a) `($splice-list ,(lower x env)) `(list ,la))])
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
              ,(if (and (eq? head '=) (or (identity-literal? (car args)) (identity-literal? (cadr args))))
                   `(eq? ,a ,b)
              `(if (and (fixnum? ,a) (fixnum? ,b)) ,(if (and (cdr spec) (not (eq? head '*))) `(jnorm ,fast) fast)
                  ,(arith-slow head a b (cadr args) env)))))]
        ;; (+ a b c ...) is Janet's left fold of binary ops over the already evaluated arguments,
        ;; so each step gets the binary fast path. (- 0) is -0.0 in Janet, so zero takes the runtime path.
        [(and (symbol? head) (memq head '(+ - *)) (not (bound? env head)) (not eval-isolated?)
              (not (shadowed-builtin env head)) (or (> (length args) 2) (and (eq? head '-) (= (length args) 1))))
         (let-values ([(ts binds) (bind-temps largs)])
           (if (null? (cdr ts))
               `(let* ,binds (if (and (fixnum? ,(car ts)) (not (fx= ,(car ts) 0))) (- ,(car ts)) ($- ,(car ts))))
               `(let* ,binds
                  ,(fold-left (lambda (acc t arg)
                                (let ([x (temp "x")])
                                  `(let ([,x ,acc])
                                     (if (and (fixnum? ,x) (fixnum? ,t)) ,(if (eq? head '*) `(jmul ,x ,t) `(jnorm (,head ,x ,t)))
                                         ,(arith-slow head x t arg env)))))
                              (car ts) (cdr ts) (cdr args)))))]
        [(and (symbol? head) (not (bound? env head)) (hashtable-ref (builtins) head #f) (not eval-isolated?) (builtin-procedure? head)
              (not (shadowed-builtin env head)))
         ;; %bcall gives calls of runtime builtins the trace/debug/fbreak entry hook that
         ;; compiled named functions have (see lower-program).
         (let-values ([(ts binds) (bind-temps largs)])
           (let ([call `(%bcall ,(rt-name head) ,(symbol->string head) ,(if (imm-op? head args env) '() binds) ,ts)])
             (if (imm-op? head args env)
                 `(let* ,binds (if (number? ,(car ts)) ,call ,(imm-fail head (car ts) (cadr ts))))
                 call)))]
        [(and (symbol? head) (eq? (kind env head) 'fn))
         (note-ref! env head)
         (ordered (mangle head) largs)]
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
                          [(and (jtable? eval-env) ($get eval-env target))
                           => (lambda (e) (and (jtable? e) (jarray? ($get e ($kw "ref"))) e))]
                          [else #f])]
                 [t (temp "v")])
             (unless e (fail "unknown symbol ~a" target))
             `(let ([,t ,(lower val env)])
                ,(if (eq? e 'module) `(jmodule-set! ',target ,t) `($put ',($get e ($kw "ref")) 0 ,t))
                ,t)))]
      [(and short-fn-body? (pair? target) (memq (car target) '(++ -- += -= *= /=)) (not (bound? env (car target))))
       (fail "expected 2 element tuple for l-value to set")]
      [(tuple-form? target)
       (unless (= (length (tuple-items target)) 2) (fail "expected 2 element tuple for l-value to set"))
       ;; specials.c janetc_varset: the structure and the key come before the value; a variable
       ;; is read when the value is put.
       (let ([d (temp "d")] [k (temp "k")] [t (temp "v")])
         (let* ([dc (lower (car (tuple-items target)) env)] [kc (lower (cadr (tuple-items target)) env)] [vc (lower val env)])
           (define (late? f) (symbol? f))
           (define ds (tuple-items target))
           `(let* (,@(if (late? (car ds)) '() `([,d ,dc])) ,@(if (late? (cadr ds)) '() `([,k ,kc])) [,t ,vc])
              ($put ,(if (late? (car ds)) dc d) ,(if (late? (cadr ds)) kc k) ,t)
              ,t)))]
      [else (fail "expected symbol or tuple for l-value to set")]))

  (define (lower-loop-body pat body env)
    (let ([v (temp "it")])
      (let-values ([(binds names) (destructure pat v env)])
        ;; The value is dropped, so the last call is no tail call and keeps its frame in a trace.
        `(lambda (,v) (let* ,binds ,(lower-body body (extend env names)) (void))))))

  ;; Each test's defs are visible in the rest of the cond, which nests in its false branch.
  (define (lower-cond clauses env)
    (cond [(null? clauses) '(void)]
          [(null? (cdr clauses)) (lower (car clauses) env)]
          [else (with-scope-defs (car clauses) env
                  (lambda (env)
                    `(if ,(truthy (lower (car clauses) env)) ,(lower (cadr clauses) env)
                         ,(lower-cond (cddr clauses) env))))]))

  (define (thread form args env last?)
    (lower (fold-left (lambda (acc step)
                        (cond [(pair? step) (if last? (append step (list acc)) (cons* (car step) acc (cdr step)))]
                              [else (list step acc)]))
                      (car args) (cdr args))
           env))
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
           [expand (lambda (ts) (map (lambda (t) ($string ($module/expand-path p t))) ts))]
           [cands (expand templates)]
           ;; The paths module/paths would try, for the error.
           [base (cond [(has? "@") ":@all:"] [(has? ".") ":cur:/:all:"] [(has? "/") ".:all:"] [else ":sys:/:all:"])]
           [tried (expand (append (if (member (path-extension p) '("janet" "jimage" "so" "dll")) '(":all:") '())
                                  (map (lambda (x) (string-append base x)) '(".jimage" ".janet" "/init.janet" ":native:"))))])
      (or (find (lambda (f) (and (file-exists? (jnative f)) (not (file-directory? (jnative f))))) cands)
          (and (not (has? "/")) (let ([f (resolve-module p ".")]) (and (file-exists? f) f)))
          ($error ($string "could not find module " p ":\n    "
                           (apply string-append (let loop ([c tried]) (cond [(null? c) '()] [(null? (cdr c)) (list (car c))]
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
             [else (macro-fail "unexpected loop modifier ~a" name)]))]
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
                        [else (macro-fail "unexpected loop verb ~a" (jkw-name verb))])])
           (if blk `(%%block ,blk ,form) form))])))

  ;; Whether the variable v equals the value of form x (lowered: code), inline where x is a
  ;; literal: keywords, symbols, nil and booleans are equal only when identical, and a fixnum
  ;; only to the same fixnum among fixnums.
  (define (identity-literal? x)
    (or (jkw? x) (boolean? x) (eq? x jnil)
        (and (pair? x) (eq? (car x) 'quote) (pair? (cdr x)) (null? (cddr x)) (symbol? (cadr x)))))
  (define (equal-test v x code)
    (cond [(identity-literal? x) `(eq? ,v ,code)]
          [(fixnum? x) `(if (fixnum? ,v) (fx= ,v ,x) ($= ,v ,x))]
          [else `($= ,v ,code)]))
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
       `(if ,(equal-test v pat (lower pat env)) ,(k env) ,fail-expr)]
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
      [else `(if ,(equal-test v pat (lower pat env)) ,(k env) ,fail-expr)]))

  (define (lower-while a env)
    (let ([lp (temp "loop")])
      `(let ,lp () (if ,(truthy (lower (car a) env)) (begin ,(lower-body (cdr a) env) (,lp)) (void)))))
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
             (begin ,(lower body (extend env (list i))) (,lp ,next))
             (void)))))
  (define (lower-repeat a env)
    (let ([lp (temp "loop")] [i (temp "i")] [n (temp "n")])
      `(let ([,n ,(lower (car a) env)])
         (let ,lp ([,i 0]) (if ($< ,i ,n) (begin ,(lower-body (cdr a) env) (,lp (+ ,i 1))) (void))))))
  (define (lower-each name a env)
    `(,name ,(lower (cadr a) env) ,(lower-loop-body (car a) (cddr a) env)))

  ;; Janet's special forms (specials.c) win over local bindings in head position.
  (define core-specials '(def var fn do if quote quasiquote unquote splice set break while upscope))
  (define (special name)
    (case name
      [(quote) (lambda (a env) (quote-data (car a) env #f))]
      [(quasiquote) (lambda (a env) (quote-data (car a) env #t))]
      [(short-fn) (lambda (a env) (lower-short-fn (car a) (if (pair? (cdr a)) (cadr a) ($kw "short-fn")) env))]
      [(fn) (lambda (a env) (lower-fn (cons 'fn a) env))]
      [(do) (lambda (a env) (lower-body a env))]
      [(def var def- var-) (lambda (a env) (expr-def (cons name a) env))]
      [(defn defmacro defn- defmacro- import use)
       (lambda (a env) (lower-body (list (cons name a)) env))]
      [(upscope) (lambda (a env) (lower-body a env))]
      ;; Placed by lower-program between the prelude and the program's forms.
      [(|janetc user code|) (lambda (a env) (set! base-env env) (set! base-macros (hashtable-copy macros #t)) (set! fn-source-marks? #t) (set! ref-vars? ref-vars-wanted) (set! interp-fibers? interp-wanted) '(void))]
      ;; Placed before the import* of a native module; the driver links (janet cmod) for it.
      [(|janetc native module|) (lambda (a env) '(jcmod-install!))]
      ;; The program's last form when its source may bind main: as cli-main's run-main, main is
      ;; called with (dyn :args) once the top-level forms have run.
      [(|janetc run main|)
       (lambda (a env)
         (if (bound? env 'main)
             (let ([m (lower 'main env)])
               `(jset-main! (lambda () (set! jtf-ta ,m) ($apply ,m ($->list ($dyn ,(kw-ref ($kw "args"))))))))
             '(void)))]
      ;; Emitted after the prelude definitions a program uses: (janetc register-core name)
      ;; puts the prelude function in the core registry under its Janet name (see
      ;; jregister-core! in the runtime). The space keeps the form unspellable in Janet source.
      [(|janetc register-core|) (lambda (a env) `(jregister-core! ',(car a) ,(lower (car a) env)))]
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
           (lower (apply f (cdr a)) env)))]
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
                              [else `(if ,(equal-test t (car cs) (lower (car cs) env)) ,(lower (cadr cs) env) ,(loop (cddr cs)))])))))]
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
                 (when (odd? (length bs)) (macro-fail "expected even number of bindings to let"))
                 (lower-body (let loop ([bs bs]) (if (null? bs) (cdr a) (cons `(def ,(car bs) ,(cadr bs)) (loop (cddr bs)))))
                             env)))]
      [(set) (lambda (a env) (lower-set (car a) (cadr a) env))]
      [(++ --) (lambda (a env) (lower-set (car a) (list (if (eq? name '++) '+ '-) (car a) 1) env))]
      [(+= -= *= /=) (lambda (a env)
                       (lower-set (car a) (list (string->symbol (substring (symbol->string name) 0 1)) (car a) (cadr a)) env))]
      ;; User-facing loops own `break`; the %% variants are the targets of `loop` rewriting and do not.
      [(while) (lambda (a env) (with-break (lambda () (with-scope-defs (car a) env (lambda (env) (lower-while a env))))))]
      [(%%while) lower-while]
      [(repeat) (lambda (a env) (with-break (lambda () (lower-repeat a env))))]
      [(%%repeat) lower-repeat]
      [(for) (lambda (a env)
               (with-break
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
       (lambda (a env) (with-break (lambda () (lower-each (rt-name name) a env))))]
      [(%%each) (lambda (a env) (lower-each '$each a env))]
      [(%%eachk) (lambda (a env) (lower-each '$eachk a env))]
      [(%%eachp) (lambda (a env) (lower-each '$eachp a env))]
      [(%%block) (lambda (a env)
                   `(call/1cc (lambda (,(mangle (car a))) ,(lower-body (cdr a) (extend env (list (car a)) 'block)))))]
      [(%%exit) (lambda (a env) `(,(mangle (car a)) (void)))]
      [(break) (lambda (a env)
                 (unless break-target (fail "break must occur in while loop or closure"))
                 (set! break-used? #t)
                 `(,break-target ,(if (pair? a) (lower (car a) env) '(void))))]
      [(loop) (lambda (a env)
                (with-break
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
      ;; names the fiber that raised. The body is a function's in boot.janet: a break leaves it.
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
                     (let ([c (temp "c")] [fs (temp "fs")])
                       (let-values ([(binds names) (if (pair? bind) (destructure (car bind) `(jerror-value ,c) env) (values '() '()))])
                         ;; A caught error unwinds the frames debug/stack records.
                         `(let ([,fs (%frames-get)])
                            (guard (,c [#t (%frames-set! ,fs) (let* ,binds ,(lower-body (cdr handler) (extend env names)))])
                              ,(with-break (lambda () (lower (car a) env))))))))))]
      [(-> ->>) (lambda (a env) (thread name a env (eq? name '->>)))]
      [(comment) (lambda (a env) '(void))]
      [else #f]))

  ;; ---- program -----------------------------------------------------------------------------------
  ;; Lowers a whole file to `(jmain (lambda () ...))`, with keywords hoisted. `dir` is where
  ;; relative imports resolve.
  ;; ---- prelude ----------------------------------------------------------------------------
  ;; Prelude definitions the program needs: those whose names it (or a module it imports, or
  ;; another needed prelude definition) mentions and does not define itself. Mentions are
  ;; found syntactically, so a local binding that shadows a prelude name only costs code size.
  (define (prelude-forms prelude forms dir)
    (let ([index (make-eq-hashtable)] [seen-files (make-hashtable string-hash string=?)]
          [mentioned (make-eq-hashtable)] [needed (make-eq-hashtable)])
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
      ;; Names each file mentions and does not define.
      (let scan ([forms forms] [dir dir])
        (let ([own (make-eq-hashtable)] [here (make-eq-hashtable)])
          (for-each (lambda (f)
                      (for-each (lambda (n) (hashtable-set! own n #t)) (definer-names f))
                      (walk f (lambda (s) (hashtable-set! here s #t)))
                      (when (and (pair? f) (memq (car f) '(import use)) (pair? (cdr f)))
                        (for-each
                          (lambda (spec)
                            (let ([file (clean-path (resolve-module (car spec) dir))])
                              (when (and (file-exists? file) (not (hashtable-ref seen-files file #f)))
                                (hashtable-set! seen-files file #t)
                                (scan (read-janet-program file) (let ([d (path-parent file)]) (if (string=? d "") "." d))))))
                          (import-specs f))))
                    forms)
          (vector-for-each (lambda (n) (unless (hashtable-ref own n #f) (hashtable-set! mentioned n #t))) (hashtable-keys here))))
      (let need ([names (vector->list (hashtable-keys mentioned))])
        (for-each (lambda (n)
                    (let ([f (hashtable-ref index n #f)])
                      (when (and f (not (hashtable-ref needed f #f)))
                        (hashtable-set! needed f #t)
                        (let ([more '()]) (walk f (lambda (s) (set! more (cons s more)))) (need more)))))
                  names))
      (filter (lambda (f) (hashtable-ref needed f #f)) prelude)))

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
    (map (lambda (n) (list '|janetc register-core| n))
         (filter (lambda (n) (not (memv #\space (string->list (symbol->string n)))))
                 (apply append (map (lambda (f) (if (and (pair? f) (eq? (car f) 'defn)) (definer-names f) '())) forms)))))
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
  (define (jmacro-value name)
    (eval-init!)
    (when (special-macro? name)
      (unless (hashtable-ref definer-expanders name #f)
        (hashtable-set! definer-expanders name (lambda args (cons name args)))))
    (unless (hashtable-ref macros name #f)
      (fluid-let ([free-symbol-hook (eval-hook $root-env)] [fn-depth 0] [ct-lowering? #f] [current-dir "."])
        (eval-load-prelude! (list name))))
    (or (hashtable-ref macros name #f) (hashtable-ref definer-expanders name #f) ($error ($string "unknown symbol " ($describe name)))))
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
  ;; Whether a program's source can bind main: it names it, or takes in a module's names.
  (define (may-bind-main? x)
    (cond [(pair? x) (or (eq? (car x) 'use) (may-bind-main? (car x)) (may-bind-main? (cdr x)))]
          [(vector? x) (exists may-bind-main? (vector->list x))]
          [else (eq? x 'main)]))
  ;; lower-program for a program that may have errors: returns its code, its lints as the lines
  ;; Janet's warn-compile prints, and #f or the text of the error that stopped it. The code of
  ;; a program with an error runs the forms before it, then prints the text and exits with 1.
  (define (lower-program/report forms dir prelude file)
    (define (place f p) (format "~a:~a:~a" (if (string? f) f "<unknown>") (if p (car p) -1) (if p (cdr p) -1)))
    ;; As run-context prints the error; one in an imported module is the error of the import.
    (define (report c)
      (let* ([parse? (and (who-condition? c) (eq? (condition-who c) 'janetc) parse-failed?)]
             [head (format "~a: ~a error: " (place fn-source-file cur-pos) (if parse? "parse" "compile"))]
             [msg (condition-text c)])
        (if (null? scope-stack)
            (string-append head (if macro-error? "error: " "") msg "\n")
            (string-append "error: " head msg "\n"
              (apply string-append
                     (map (lambda (s)
                            (format "  in thunk [~a] (tail call)~a\n" (list-ref s 5)
                                    (let ([p (list-ref s 6)]) (if p (format " on line ~a, column ~a" (car p) (cdr p)) ""))))
                          scope-stack))))))
    (let try ([at #f] [text #f] [code #f])
      (set! stop-at at) (set! stop-code code) (set! prog-lints '()) (set! parse-failed? #f)
      (let ([r (call/cc
                 (lambda (k)
                   (with-exception-handler
                     (lambda (c)
                       (if (and (warning? c) (not (serious-condition? c)))
                           (raise-continuable c)
                           (let ([t (report c)]) (k (cons t top-seq)))))
                     (lambda () (list (lower-program forms dir prelude file))))))])
        (cond [(null? (cdr r))
               (let ([lints (reverse prog-lints)])
                 (set! prog-lints #f) (set! stop-at #f)
                 (values (car r)
                         (map (lambda (l) (format "~a: compile warning (~a): ~a\n" (place (car l) (cadr l)) (caddr l) (cadddr l)))
                              (filter (lambda (l) (member (caddr l) '("relaxed" "normal"))) lints))
                         text))]
              ;; An error before the program's own forms is janetc's.
              [(or (= (cdr r) 0) (and at (>= (cdr r) at)))
               (set! prog-lints #f) (set! stop-at #f)
               (values #f '() (car r))]
              [else (try (cdr r) (car r) `(begin ($eprin ,(car r)) ($os/exit 1)))]))))
  (define (lower-program forms dir prelude . file)
    (init-ct-env!)
    (init-modules!)
    (set! top-quoted (make-eq-hashtable))
    (set! ct-dirty '())
    (let* ([dir (if (string=? dir "") "." dir)]
           [pforms (if prelude (prelude-forms prelude forms dir) '())]
           [forms (append pforms (core-registrations pforms) (list (list '|janetc user code|)) forms
                         (if (may-bind-main? forms) (list (list '|janetc run main|)) '()))]
           [interp? (interp-switch? forms)]
           [body (fluid-let ([current-dir dir] [fn-source-marks? #f] [ref-vars? #f] [interp-fibers? #f]
                             [interp-wanted interp?]
                             [ref-vars-wanted (or interp? (eval-user? (append pforms forms)))]
                             [fn-source-file (if (pair? file) (car file) jnil)]
                             [runtime-macros? (exists (lambda (f) (memq 'macex1 (definer-names f))) pforms)])
                   (set! cur-pos #f) (set! body-pos #f) (set! top-seq 0) (set! macro-error? #f) (set! scope-stack '())
                   (lower-body* forms '() #t))]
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
           ;; #(name source tail? id)); the program's lambdas are annotated the same way. A
           ;; call costs nothing for this; a function's entry tests whether a tail call named it
           ;; (%tf-fn below).
           [tframed? #t]
           [boot-frames? (dyn-switch? forms "janetc-boot-frames")]
           [fn-ids 0]
           [new-fn (lambda (name src tail?) (set! fn-ids (+ fn-ids 1)) (vector name src tail? fn-ids))]
           [thunk-fn (new-fn "thunk" (and (not boot-frames?) (pair? file) (string? (car file)) (car file)) #t)]
           [sites '()] [nsites 0] [site-tab (make-hashtable equal-hash equal?)]
           [site! (lambda (kind d l c)
                    (let* ([ok? (and (fixnum? l) (fixnum? c) (fx>= l 0) (fx>= c 0))]
                           [l (if ok? l 0)] [c (if ok? c 0)] [key (list kind (vector-ref d 3) l c)])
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
                                (or (memq f '($apply $method)) (memq f boot-fns)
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
                                [(and (pair? e) (list? e) (tail-callee? (car e))) (hoist e tail-set)]
                                [else (finish e)])))]
           ;; The callee a tail call names, which the callee's entry test recognizes (%tf-fn):
           ;; apply's function, a method (looked up by $method/tail), none for a boot.janet one.
           [tail-set (lambda (f ts mk)
                       (cond [(eq? f '$method) `($method/tail ,mk ,@ts)]
                             [(memq f boot-fns) `(,f ,@ts)]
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
                                          (string->symbol (shown-name s 2))))))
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
                              `(,(car e) ,(walk (cadr e)) ,@(map walk (reverse (cdr r))) ,(fn-tail (car r))))]
                           [(and (pair? e) (eq? (car e) '%activation))
                            (if marshal? `(let ([,(cadr e) (jactivation)]) ,(fn-tail (caddr e))) (fn-tail (caddr e)))]
                           [(and (pair? e) (eq? (car e) '%frame-entry)) (fn-tail (list-ref e 5))]
                           [(and (pair? e) (eq? (car e) '%at))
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
                           [(and (pair? e) (eq? (car e) '%at0))
                            (let ([l (cadr e)] [c (caddr e)])
                              (ann-apps (tail-call (walk (cadddr e))
                                                   (lambda (f ts)
                                                     (let ([t (tail-set f ts #f)])
                                                       ;; The call is (f ts...) or ($method/tail #f ts...), last in t.
                                                       (let ([call (car (last-pair t))])
                                                         (if (eq? (car t) 'begin)
                                                             `(begin ,@(list-head (cdr t) (- (length t) 2)) (%ann ,(site! 3 thunk-fn l c) ,call))
                                                             `(%ann ,(site! (if (memq f boot-fns) 4 3) thunk-fn l c) ,t)))))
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
                                      (if debug-stack?
                                          (list->vector (append (vector->list d) (list (hashtable-ref fn-consts e '()) (fn-form-pos (list-ref e 5)))))
                                          d))]
                                 [S (cadddr e)] [T (list-ref e 4)] [lam (list-ref e 5)]
                                 [formals (cadr lam)] [mk (temp "mk")])
                            (let-values ([(body tail?)
                                          (fluid-let ([cur-fn d] [cur-mk mk] [has-tail #f])
                                            (let* ([r (reverse (cddr lam))]
                                                   [b `(,@(map walk (reverse (cdr r))) ,(fn-tail (car r)))])
                                              (values (map (lambda (x) (ann-apps x (site! 0 d 0 0))) b) has-tail)))])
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
                          (cond [marshal? `(jfn-source! ,(walk (cadr e)) ,(walk (caddr e)) ,@(walk (cdddr e)))]
                                [disasm? `(jfn-source! ,(walk (cadr e)) ,(walk (caddr e)))]
                                [else (walk (cadr e))])]
                         [(and (pair? e) (eq? (car e) '%activation))
                          (if marshal? `(let ([,(cadr e) (jactivation)]) ,(walk (caddr e))) (walk (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%fn-src-let))
                          (if sources?
                              `(let ([,(cadr e) ,(walk (caddr e))]) ,(walk (cadddr e)))
                              (walk (cadddr e)))]
                         [(and (pair? e) (eq? (car e) '%fn-source-outer))
                          (if sources?
                              `(let ([,(cadr e) ,(walk (caddr e))]) (jfn-source! ,(walk (cadddr e)) ,(cadr e)))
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
               (let ([v (procedure? (runtime-value f))])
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
            forms)))
