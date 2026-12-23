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
;; `import`/`use` lower a module's forms in place, once, in a scope of their own.
(library (janetc lower)
  (export lower-program lower-program/report eval-names compiler-needed? set-eval-prelude! prelude-public-names
          $eval $compile $curenv $make-env $native jmacro-value
          janetc-global set-native-loader!
          annotate-sites refers? core-sym core-public core-macro-name special-macro? set-find-dropped! set-compile-bytecode! defn-attrs core-name? bt indexed->list idempotent? expand-match
          form-children (rename (map map-in-order)))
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
  ;; A module's top-level names, and a program's that hide one of an import, have a Scheme name
  ;; of their own (see modules below): renames maps them, in the scope being lowered. Such a name
  ;; is "$:" , a word, a space and the Janet name, as a core name's is; what follows the first
  ;; space is the name a function shows (runtime.sls shown-name).
  (define renames (make-eq-hashtable))
  (define (scheme-name scope s) (string->symbol (string-append "$:" scope (symbol->string s))))
  (define (mangle s) (or (hashtable-ref renames s #f) (scheme-name "" s)))
  ;; ---- core names ----
  ;; Janet compiles boot.janet before any program exists, so nothing a program defines changes
  ;; what core code means. Here core code is lowered with the program, and the two are kept
  ;; apart by name: core-sym maps a core name count to the symbol |core count|, which no Janet
  ;; source can spell and which always means Janet's own definition (a prelude definition, a
  ;; runtime builtin or a macro lowered as a special form), whatever the program binds.
  ;; Prelude definitions are bound under these names; a plain name in the program's code
  ;; means them only while its scope has no binding of its own (canon). A macro template's plain
  ;; symbols stay plain, so they mean the program's definitions, as in Janet; a value unquoted
  ;; into a template keeps its meaning.
  (define core-syms (make-eq-hashtable))
  (define core-publics (make-eq-hashtable))
  (define (core-sym s)
    (or (hashtable-ref core-syms s #f)
        (let ([h (string->symbol (string-append "core " (symbol->string s)))])
          (hashtable-set! core-syms s h)
          (hashtable-set! core-publics h s)
          h)))
  ;; The name core-sym made h from, or #f.
  (define (core-public h) (hashtable-ref core-publics h #f))
  (define (public-name s) (or (core-public s) s))
  ;; Prelude names -> the names their definitions are bound under. Private helpers get a name
  ;; that only core code resolves to.
  (define prelude-public (make-eq-hashtable))
  (define prelude-private (make-eq-hashtable))
  (define (prelude-name s) (or (hashtable-ref prelude-public s #f) (hashtable-ref prelude-private s #f)))
  ;; True while prelude code is lowered: program bindings are invisible to it.
  (define core-code? #f)
  ;; The macros of the scope being lowered (the program or a module), and its top-level bindings
  ;; that are not macros, imports included in both. Under runtime eval both hold only what the
  ;; form being compiled defines; earlier definitions are in eval-env.
  (define macros (make-eq-hashtable))
  (define top-defs (make-eq-hashtable))
  (define (mark-top-defs! names)
    (unless core-code?
      (for-each (lambda (n) (hashtable-delete! macros n) (hashtable-set! top-defs n #t)) names)))
  (define (mark-macro! n m)
    (hashtable-delete! top-defs n)
    (hashtable-set! macros n m))
  ;; Whether the scope itself binds x at top level. Local bindings do not count: as compile.c
  ;; macroexpand1, a macro's name is looked up in the environment only.
  (define (user-binding? x)
    (and (not core-code?)
         (or (hashtable-contains? macros x)
             (hashtable-contains? top-defs x)
             (jtable? (eval-entry x)))))
  ;; Under runtime eval, the environment's entry for x.
  (define (eval-entry x) (if (jtable? eval-env) (jenv-ref eval-env x) jnil))
  ;; The symbol a plain name stands for: itself, or the prelude definition of that name.
  (define (canon x env)
    (if (bound? env x)
        x
        (let ([h (or (hashtable-ref prelude-public x #f) (and core-code? (hashtable-ref prelude-private x #f)))])
          (if (and h (core-visible? x) (not (user-binding? x)) (core-bound? h env)) h x))))
  ;; Whether x can mean a core definition: an isolated eval's environment has none.
  (define (core-visible? x) (or core-code? (not eval-isolated?) (core-public x)))
  (define (core-bound? h env) (or (bound? env h) (and eval-loaded (eq? (hashtable-ref eval-loaded h #f) 'defined))))
  ;; The same for the head of a call, which may also be a core function a macro unquoted into
  ;; its expansion (,resume f). A macro's function there is called, not expanded.
  (define (canon-head x env)
    (cond [(symbol? x) (canon x env)]
          [(and (procedure? x) (find (lambda (p) (or (builtin-name? p) (and (core-public (car p)) (bound? env (car p)))))
                                     (hashtable-ref value-names x '())))
           => (lambda (p) (core-sym (public-name (car p))))]
          [else x]))
  ;; The runtime builtin (its public name) that calling or reading head means in env, or #f.
  (define (builtin-of head env)
    (cond [(or (not (symbol? head)) (bound? env head)) #f]
          [(core-public head)
           => (lambda (p) (and (not (core-bound? head env)) (hashtable-ref (builtins) p #f) p))]
          [(and (hashtable-ref (builtins) head #f) (not eval-isolated?) (not (shadowed-builtin env head))) head]
          [else #f]))
  ;; The special-form handler a call's head selects in env, or #f.
  (define (special-of head env)
    (cond [(not (symbol? head)) #f]
          [(core-public head) => (lambda (p) (and (not (core-bound? head env)) (special p)))]
          [(or (memq head core-specials)
               (not (or (user-binding? head) (and (hashtable-ref core-macro-arities head #f) (not (core-visible? head))))))
           (special head)]
          [else #f]))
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
      (for-each (lambda (p) (hashtable-set! h (car p) #t)) (runtime-builtins))
      (set! builtins-table h)
      h)))
  ;; Most builtins are procedures and are called directly; a few (root-env, math/pi) are data,
  ;; which a call must look up through $apply-ds instead.
  (define (builtin-procedure? s) (procedure? (runtime-value (rt-name s))))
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
               (let ([l (hashtable-ref deprecated-cells (own-cell (car e)) #f)]) (when l (lint! l (format "~a is deprecated" s)))))
             (when unused-cands (hashtable-set! used-cells (car e) #t))
             (need-cell! (car e))
             (let ([cells (hashtable-ref destr-cells (car e) #f)]) (when (and cells (not dropped-ref?)) (use-destr! cells)))
             (let ([owner (assq fn-frame-key (cdr e))])
               (when owner
                 (for-each (lambda (fr) (unless (memq (cdr owner) (car fr)) (set-car! fr (cons (cdr owner) (car fr)))))
                           passed)))]
            [else (loop (cdr e) passed)])))
  ;; env: alist Janet name -> kind: 'var, 'fn (a defn, safe to call directly) or 'block (an escape).
  (define extend
    (case-lambda [(env names) (extend env names 'var)]
                 [(env names kind)
                  (let ([new (map (lambda (n) (cons n kind)) names)])
                    (unless defer-binding-lints? (binding-lints! env (reverse new)))
                    (when (and top-form (= fn-depth 0) (not top-binding?) (memq kind '(var fn)))
                      (for-each (lambda (b) (hashtable-set! top-locals b top-token)) new))
                    (unless (fx= (hashtable-size destr-names) 0) (for-each note-destr! new))
                    (append new env))]))
  ;; What a binding is linted for when it is made, new being its (name . kind) entries in order.
  (define (binding-lints! env new)
    (let ([names (map car new)] [kind (and (pair? new) (cdar new))])
      (when (and eval-lints (not shadow-ok?) (memq kind '(var fn))) (shadow-lints! env names))
      (when (and prog-lints (not shadow-ok?) (memq kind '(var fn ref))) (macro-shadow-lints! env names))
      (when (and eval-lints (memq kind '(var fn))) (may-be-unused! new))))
  ;; True while a defn's name is made visible to its own body: Janet binds the name after compiling
  ;; the function, so its lints follow the body's, and a body that fails to compile leaves none.
  (define defer-binding-lints? #f)
  ;; True while a definition with :shadow metadata is made, which is not linted as shadowing,
  ;; and one with :unused metadata, which is not as unused.
  (define shadow-ok? #f)
  (define unused-ok? #f)
  (define (attr-set? name attrs)
    (exists (lambda (a) (or (and (jkw? a) (string=? (jkw-name a) name)) (and (jstruct? a) (jtruthy ($get a ($kw name)))))) attrs))
  (define (may-be-unused! bindings)
    (when (and unused-cands (not top-binding?) (not unused-ok?))
      (for-each (lambda (b)
                  (unless (memv (string-ref (symbol->string (car b)) 0) '(#\_ #\%))
                    (set-box! unused-cands (cons b (unbox unused-cands)))))
                bindings)))
  ;; Bindings Janet makes without JANET_SLOT_MUTABLE (def, parameters, defn names): their env
  ;; cells, so (set name v) is rejected with "cannot set constant" as specials.c does.
  (define const-cells (make-weak-eq-hashtable))
  ;; Env cells of top-level bindings with :deprecated metadata -> the lint level of their uses.
  (define deprecated-cells (make-weak-eq-hashtable))
  (define (note-deprecated! env names attrs)
    (when prog-lints
      (for-each
        (lambda (a)
          (let ([l (deprecation (cond [(jkw? a) (if (string=? (jkw-name a) "deprecated") #t jnil)]
                                      [(jstruct? a) ($get a ($kw "deprecated"))]
                                      [else jnil]))])
            (when l (for-each (lambda (n) (hashtable-set! deprecated-cells (assq n env) l)) names))))
        attrs)))
  ;; The level of the lint for a binding whose :deprecated is v, or #f (util.c,
  ;; janet_binding_from_entry: a keyword that is no level is none).
  (define (deprecation v)
    (cond [(eq? v jnil) #f]
          [(jkw? v) (find (lambda (s) (string=? s (jkw-name v))) '("relaxed" "normal" "strict"))]
          [else "normal"]))
  ;; The same lint under runtime eval, for a name that code refers to through the environment.
  (define (eval-deprecated-lint! x)
    (when eval-lints
      (let* ([e (jenv-ref eval-env x)] [l (and (jtable? e) (deprecation ($get e ($kw "deprecated"))))])
        (when l (lint! l (format "~a is deprecated" x))))))
  ;; Under the interpreted-fiber switch (see interp-fibers?): env entries of locals that live
  ;; in a jcell, shared with the bytecode interpreter's funcenv slots.
  (define cell-cells (make-weak-eq-hashtable))
  (define (cell! env n)
    (let loop ([e env] [n n]) (when (fx> n 0) (hashtable-set! cell-cells (car e) #t) (loop (cdr e) (fx- n 1))))
    env)
  (define (cell? env s) (let ([e (assq s env)]) (and e (hashtable-ref cell-cells e #f))))
  ;; True while lowering the user code of a program with (setdyn :janetc-interpret-fibers true)
  ;; at its top level, or whose functions run as bytecode (debugging?): its local vars (and names
  ;; declared by with-scope-defs) are jcells, so native code and fibers that fiber/new runs on the
  ;; bytecode interpreter share them.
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
  (define eval-lints #f)     ; that array, or #f
  (define wanted-lints #f)   ; that of the compile about to start: code it runs may eval in turn
  (define top-binding? #f)
  ;; Under compile with a lints array: a box of the local bindings the scope being lowered has
  ;; made (newest first), and those referenced, for compile.c's "binding x is unused" strict lint.
  (define unused-cands #f)
  (define used-cells (make-weak-eq-hashtable))
  ;; Lowers a scope by thunk, whose end reports the names nothing used (janetc_popscope); that of
  ;; a function does so only without an error (janetc_pop_funcdef).
  (define (unused-scope thunk) (unused-scope* lint-after thunk))
  (define (unused-fn-scope thunk) (unused-scope* (lambda (thunk lints) (let ([code (thunk)]) (lints) code)) thunk))
  (define (unused-scope* lint-after thunk)
    (if eval-lints
        (let ([cands (box '())])
          (lint-after
            (lambda () (fluid-let ([unused-cands cands]) (thunk)))
            (lambda ()
              (for-each (lambda (b) (unless (hashtable-ref used-cells b #f) (lint! "strict" (format "binding ~a is unused" (car b)))))
                        (reverse (unbox cands))))))
        (thunk)))
  ;; compile.c goes on to the end of the forms around a compile error, which report their lints
  ;; at the error's position: runs lints after thunk, or when an error leaves it.
  (define (lint-after thunk lints)
    (let ([code (with-exception-handler (lambda (c) (lints) (raise-continuable c)) thunk)])
      (lints)
      code))
  ;; compile.c janetc_shadowcheck: a name that means no local or program binding, but a macro.
  (define (macro-shadow-lints! env names)
    (for-each (lambda (n) (when (shadows-macro? env n) (lint! "normal" (format "binding ~a is shadowing a macro" n)))) names))
  (define (shadows-macro? env n)
    (and (or (hashtable-ref macros n #f)
             (and (hashtable-ref core-macro-arities n #f) (not (hashtable-contains? top-defs n))))
         (not (assq n env))
         (not (char=? (string-ref (symbol->string n) 0) #\_))))
  (define (shadow-lints! env names)
    (unless (null? names)
      (let* ([n (car names)] [e (jenv-ref eval-env n)] [entry? (jtable? e)])
        (define (shadowing level what) (lint! level (format what n)))
        (cond [(char=? (string-ref (string-append (symbol->string n) " ") 0) #\_) (void)]
              [(memq (kind env n) '(var fn))
               (shadowing "strict" (if top-binding? "top-level binding ~a is shadowing another top-level binding" "binding ~a is shadowing a binding"))]
              [(if entry? (jtruthy ($get e ($kw "macro"))) (and (core-visible? n) (hashtable-ref core-macro-arities n #f)))
               (shadowing "normal" "binding ~a is shadowing a macro")]
              [(or entry? (and (core-visible? n) (core-name? n) (not (memq n core-specials))))
               (shadowing "strict" (if top-binding? "top-level binding ~a is shadowing another top-level binding" "binding ~a is shadowing a top-level binding"))])
        (shadow-lints! (cons (cons n 'var) env) (cdr names)))))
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

  ;; ---- source positions, lints and compile errors ----------------------------------------
  ;; compile.c current_mapping: the position (line . column) of the innermost enclosing form of
  ;; the program that has one, which a macro's expansion (whose tuples have none) and the
  ;; instructions of a special form get. It is a compile error's and a lint's position.
  (define cur-map #f)
  (define block-map #f)   ; cur-map of the block whose forms are being lowered (lower-body)
  ;; The position form x sets. While macex runs, a macro's call sets none.
  (define (map-pos x) (and pos-marks? (not macex?) (sourcemap-of x)))
  ;; The lints of the program being lowered, newest first, each (file position level message);
  ;; #f when none are collected (runtime eval has its own, eval-lints).
  (define prog-lints #f)
  (define lint-levels '("relaxed" "normal" "strict" "all"))
  (define (lint! level msg)
    (when (and prog-lints fn-source-marks? (not (in-eval?)))   ; eval reports no lints
      (let ([l (list fn-source-file cur-map level msg)])
        (unless (member l prog-lints) (set! prog-lints (cons l prog-lints)))))
    (when eval-lints
      (let ([at (and cur-map (>= (car cur-map) 0) cur-map)])
        ($array/push eval-lints (vector ($kw level) (if at (car at) jnil) (if at (cdr at) jnil) msg)))))
  ;; Janet 1.43.1's core macros with their least and greatest argument counts (-1: no limit).
  (define core-macro-arities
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
  ;; macex calls the macro's function, whose own check then fails.
  (define (check-macro-arity mn mx n)
    (cond [(and macex? (or (< n mn) (< -1 mx n))) (raise macex-refused)]
          [(< n mn) (fail "macro arity mismatch, expected at least ~a, got ~a" mn n)]
          [(and (>= mx 0) (> n mx)) (fail "macro arity mismatch, expected at most ~a, got ~a" mx n)]))
  ;; specials.c handleattr's errors: attrs are what stands between a binding and its value.
  (define (check-attrs pat attrs)
    (for-each (lambda (a)
                (cond [(tuple-form? a) (fail "unexpected form - did you intend to use defn?")]
                      [(not (or (jkw? a) (string? a) (jstruct? a)))
                       (fail "cannot add metadata ~a to binding ~a" ($describe a) (if (symbol? pat) pat "<multiple bindings>"))]))
              attrs))
  (define (check-defn-attrs f)
    (check-attrs (cadr f) (let loop ([l (cddr f)]) (if (tuple-form? (car l)) '() (cons (car l) (loop (cdr l)))))))
  ;; The argument counts of a special form (specials.c) or of a macro janetc lowers itself.
  (define (check-special-arity head args)
    (let ([n (length args)])
      (case head
        [(quote quasiquote) (unless (= n 1) (fail "expected 1 argument to ~a" head))]
        [(if) (unless (<= 2 n 3) (fail "expected 2 or 3 arguments to if"))]
        [(set) (unless (= n 2) (fail "expected 2 arguments to set"))]
        [(while) (when (= n 0) (fail "expected at least 1 argument to while"))]
        [(break) (when (> n 1) (fail "expected at most 1 argument"))]
        [(def var)
         (when (< n 2) (fail "expected at least 2 arguments to ~a" head))
         (check-attrs (car args) (reverse (cdr (reverse (cdr args)))))]
        [(unquote) (fail "cannot use unquote here")]
        [(fn) (when (= n 0) (fail "expected at least 1 argument to function literal"))]
        [else (let ([a (hashtable-ref core-macro-arities head #f)]) (when a (check-macro-arity (car a) (cadr a) n)))])))

  ;; ---- compile-time evaluation (macros) -------------------------------------
  (define ct-env #f)
  ;; Janet's own macros from the prelude, by core-sym name, and the names of their functions.
  (define core-macros (make-eq-hashtable))
  (define macro-values (make-eq-hashtable))
  ;; Procedure value -> Janet names bound to it (builtins, top-level defns, forced top-level
  ;; defs), each with its Scheme name. A value that a macro unquotes into its expansion is emitted as a reference to
  ;; one of these names: generated code is written to a file, so it cannot hold the value.
  ;; Values without a usable name are rebuilt by the program (see embed!).
  (define value-names (make-eq-hashtable))
  ;; Tables, arrays and buffers -> their contents when a macro first read them. One that macros
  ;; have changed since is not what the program's own evaluation of the definition gives.
  (define value-contents (make-weak-eq-hashtable))
  (define (contents-of v)
    (cond [(jarray? v) ($->list v)]
          [(jbuffer? v) (list (jbuffer->string v))]
          [else (append (dict-keys v) (dict-values v) (list ($table/getproto v)))]))
  (define (container? v) (or (jarray? v) (jtable? v) (jbuffer? v)))
  (define (register-value! v name sym)
    (unless (or (number? v) (string? v) (boolean? v) (symbol? v) (jkw? v) (eq? v jnil) (vector? v) (pair? v) (null? v) (jstruct? v) (jint? v))
      ;; A macro that reads root-env makes the program a dynamic one (init-ct-dyn!).
      (when (and (container? v) (not (eq? v $root-env)) (not (hashtable-contains? value-contents v)))
        (hashtable-set! value-contents v (contents-of v)))
      (let ([ns (hashtable-ref value-names v '())])
        (unless (assq name ns) (hashtable-set! value-names v (cons (cons name sym) ns))))))
  ;; True while a macro body is lowered: a free symbol naming a macro then means the macro's
  ;; function, which only exists at compile time.
  (define ct-lowering? #f)
  (define (init-ct-env!)
    (set! ct-env (copy-environment (environment '(chezscheme) '(janet runtime)) #t))
    (set! core-macros (make-eq-hashtable))
    (set! macros (make-eq-hashtable))
    (set! top-defs (make-eq-hashtable))
    (set! core-code? #f)
    (set! ct-pending (make-eq-hashtable))
    (set! ct-keys '())
    (set! redef? #f)
    (set! macro-values (make-eq-hashtable))
    (set! value-names (make-eq-hashtable))
    (define-top-level-value 'jmacro-value jmacro-value ct-env)
    (set! value-contents (make-weak-eq-hashtable))
    (set! ct-closures (make-weak-eq-hashtable))
    (set! embedded (make-eq-hashtable))
    (set! embed-cells '())
    (set! embed-vars '())
    (set! varfn-names '())
    (set! nested-imports? #f)
    (set! core-redefs '())
    (set! varfns-top '())
    (set! varfns-seen '())
    (set! varfn-forms (make-eq-hashtable))
    (set! upscope-depth 0)
    (set! form-macros '())
    (set! ct-values (make-eq-hashtable))
    (define-top-level-value '%%ct-value (lambda (k n) (let ([v (ct-value k)]) (when expanding (note-read! n v)) v)) ct-env)
    (define-top-level-value '%%ct-set!
      (lambda (k n x)
        (when expanding
          (when (or evals-seen? (not (plain? x))) (want-dynamic!))
          (note-macro-change! n))
        (hashtable-set! ct-values k x)
        (when (eq? k (ct-key n)) (ct-dirty! n x)))
      ct-env)
    (define-top-level-value '%%ct-closure! (lambda (f form captures scope) (hashtable-set! ct-closures f (vector form captures scope)) f) ct-env)
    (eval '(define-syntax %ct-fn (syntax-rules () [(_ f form c s) (%%ct-closure! f form c s)])) ct-env)
    (vector-for-each
      (lambda (name) (guard (c [#t (void)]) (register-value! (ct-eval (rt-name name)) name (rt-name name))))
      (hashtable-keys (builtins)))
    (for-each (lambda (p)
                (define-top-level-value (rt-name (car p)) (cdr p) ct-env)
                (register-value! (cdr p) (car p) (rt-name (car p))))
              (eval-procs))
    (register-value! jminus-fn '- 'jminus-fn)
    (hashtable-clear! guarded-values)
    (init-state!))
  ;; Whether an entry of value-names is a runtime builtin's own.
  (define (builtin-name? p) (or (eq? (cdr p) (rt-name (car p))) (eq? (cdr p) 'jminus-fn)))
  ;; A top-level name in ct-env, where each top-level form is visible to the macros after it,
  ;; as in Janet, which runs a form before it compiles the next. Its value is computed only
  ;; when evaluated code first reads it: side effects of top-level code (I/O, sockets) do not
  ;; happen at compile time otherwise, and most functions, those of the prelude included, are
  ;; used by no macro. The name itself is defined once evaluated code mentions it (ct-need!).
  ;; A name defined again gets a new key, so code compiled against the earlier definition (its
  ;; own value included) keeps it, as in Janet without (dyn :redef). Under runtime eval, later
  ;; forms find a name through its environment entry instead.
  (define ct-values (make-eq-hashtable))    ; key -> value, or a ct-delayed
  (define ct-keys '())                      ; (Scheme name . key) of the names defined again
  (define (ct-key n) (cond [(assq n ct-keys) => cdr] [else n]))
  ;; keys: the ct-keys expr was lowered under.
  (define-record-type ct-delayed (fields name sym expr keys))
  (define ct-pending (make-eq-hashtable))   ; the Scheme names whose current key ct-env lacks
  ;; self?: whether the names mean these definitions in exprs (defn).
  (define (ct-define! names exprs self?)
    (note-loaded! names)
    (when ct-env-building? (for-each (lambda (n e) (hashtable-set! def-codes (mangle n) (cons e core-code?))) names exprs))
    (let ([before ct-keys])
      (for-each (lambda (name)
                  (let ([n (mangle name)])
                    (cond [(not (hashtable-contains? ct-values n)) (hashtable-set! ct-pending n #t)]
                          [(not (or redef? free-symbol-hook))
                           (hashtable-set! ct-pending n #t)
                           (set! ct-keys (cons (cons n (temp "ct")) (remp (lambda (p) (eq? (car p) n)) ct-keys)))])))
                names)
      (let ([keys (if self? ct-keys before)])
        (for-each (lambda (name expr) (hashtable-set! ct-values (ct-key (mangle name)) (make-ct-delayed name (mangle name) expr keys)))
                  names exprs))))
  ;; What a top-level varfn gives name for the macros after it: the value of the var, which a
  ;; later varfn sets again. It is lowered only when read, as its macros then expand again.
  (define (ct-varfn! name form env)
    (let ([n (mangle name)] [scope (ct-scope env)])
      (unless (hashtable-contains? ct-values n) (hashtable-set! ct-pending n #t))
      (hashtable-set! ct-values (ct-key n)
        (make-ct-delayed name n
          (lambda ()
            (in-scope scope (lambda () (fluid-let ([ct-lowering? #t]) (lower-fn `(fn ,name ,@(cdr (defn->fn form))) env)))))
          ct-keys))))
  (define (ct-need! expr)
    (cond [(symbol? expr)
           (when (hashtable-ref ct-pending expr #f)
             (hashtable-delete! ct-pending expr)
             (eval `(define-syntax ,expr ,(ct-reference expr (ct-key expr))) ct-env))]
          [(and (pair? expr) (not (eq? (car expr) 'quote))) (ct-need! (car expr)) (ct-need! (cdr expr))]
          [else (void)]))
  (define (ct-reference n key)
    `(identifier-syntax [id (%%ct-value ',key ',n)] [(set! id e) (%%ct-set! ',key ',n e)]))
  (define (ct-value k)
    ;; A module's name reaches its importers under another: both have one value.
    (let* ([k (cond [(hashtable-ref unhoisted k #f) => ct-key] [else k])] [v (hashtable-ref ct-values k #f)])
      (if (ct-delayed? v)
          (let* ([expr (let ([e (ct-delayed-expr v)]) (if (procedure? e) (e) e))]
                 [old (filter values
                              (map (lambda (p)
                                     (let* ([n (car p)] [then (cond [(assq n (ct-delayed-keys v)) => cdr] [else n])])
                                       (and (not (eq? then (cdr p))) (mentions? expr n) (list n (ct-reference n then)))))
                                   ct-keys))]
                 [x (fluid-let ([expanding #f]) (ct-eval (if (null? old) expr `(let-syntax ,old ,expr))))])
            (register-value! x (ct-delayed-name v) (ct-delayed-sym v))
            (hashtable-set! ct-values k x)
            x)
          v)))
  (define (ct-eval expr)
    (ct-need! expr)
    (if (pair? expr)
        (begin
          (when (refers? expr '($debug/stack)) (jkeep-locals!))
          (eval-marked expr (append (if eval-sources? '(trace marshal) '(trace))
                                    ;; Chez's interpreter keeps no variable names.
                                    (if (and (jkeep-locals?) (not ct-env-building?) (not (eq? (current-eval) interpret)))
                                        '(debug-stack)
                                        '()))))
        (eval expr ct-env)))
  ;; Evaluates lowered code in ct-env with the marks of stack frames (mark-frames).
  (define (eval-marked expr flags)
    (let-values ([(code sites builtins mark-site thunk-site) (mark-frames expr 'none #f flags)])
      (if (eq? (current-eval) interpret)
          (interpret (interpreter-marks code sites) ct-env)
          (let ([sfd (sites-descriptor)])
            (jtf-eval-sites! sfd sites)
            (let-values ([(annotated plain) (annotate-sites code sfd)])
              ;; As the program is compiled (janetc.ss, compile-native).
              (parameterize ([generate-inspector-information #t] [cp0-score-limit 10])
                (eval annotated ct-env)))))))
  (define (define-macro! name fn-form env)
    (let ([m (ct-eval (fluid-let ([ct-lowering? #t]) (lower fn-form env)))])
      (note-loaded! (list name))
      (cond [(core-public name) => (lambda (pub) (hashtable-set! core-macros name m) (hashtable-set! macro-values m pub))]
            [else
             (mark-macro! name m)
             ;; macex called by a macro expands the program's macros too.
             (when (and fn-source-marks? runtime-macros?) (jmacro-register! name m))])))
  ;; Top-level vars a macro assigned while the current form was expanded, as (Scheme name . value).
  ;; In Janet that assignment happens before the form runs, so the program replays it there.
  (define ct-dirty '())
  (define (ct-dirty! name x)
    (set! ct-dirty (cons (cons name x) (remp (lambda (p) (eq? (car p) name)) ct-dirty))))
  ;; Adds them to the statements that run before the form being lowered.
  (define (ct-replay!)
    (for-each (lambda (p)
                (let ([n (hashtable-ref hoisted (car p) (car p))] [x (cdr p)])
                  (when (memq (hashtable-ref top-vars n #f) '(var ref))
                    (let ([x (quote-data x embed-env #f)])
                      (set! embed-code (cons (if (eq? (hashtable-ref top-vars n #f) 'ref) `(%ref-set! ,n ,x) `(set! ,n ,x)) embed-code))))))
              (reverse ct-dirty))
    (set! ct-dirty '()))
  ;; ---- the program's state in macros ----
  ;; In Janet the forms before a macro call have run: a macro sees what they did to the program's
  ;; vars, arrays, tables and dynamic bindings, and the forms after it see what the macro did. Here
  ;; macros run as the program is built, when none of its forms has run. The value a macro
  ;; reads is the same if no form before may have changed it, and what a macro assigns or adds is
  ;; done again in the program before the form (ct-replay!, sync-containers!). A form with a macro
  ;; that reads or changes anything else is run from its source text (dynamic-forms).
  ;; Which definitions a form may have changed is found from the code it reaches: it is worked
  ;; out only when a macro reads something changeable.
  (define def-codes (make-eq-hashtable))      ; Scheme name -> (code . whether it is the prelude's)
  (define def-infos (make-eq-hashtable))      ; Scheme name -> its code-info
  (define ran-code '())                       ; what ran since run-effects!, reversed: (Scheme names . code)
  (define changed-names (make-eq-hashtable))  ; those whose contents or value a form may have changed
  (define unknown-names (make-eq-hashtable))  ; those whose value at build time may be another
  (define macro-changed '())                  ; those a macro changed
  (define linked-names (make-eq-hashtable))   ; name -> names whose values it may hold since a form ran
  (define dyn-keys '())                       ; the names of the dynamic bindings a form may have set, or #t for any
  (define (init-state!)
    (set! def-codes (make-eq-hashtable)) (set! def-infos (make-eq-hashtable))
    (set! ran-code '()) (set! changed-names (make-eq-hashtable)) (set! unknown-names (make-eq-hashtable))
    (set! macro-changed '()) (set! linked-names (make-eq-hashtable)) (set! dyn-keys '()))
  (define (note-ran! names code) (set! ran-code (cons (cons names code) ran-code)))
  ;; Builtins that change what they are given, and those whose result or effect is not that of
  ;; the same call made as the program is built.
  (define (prefixed? s l) (exists (lambda (p) (let ([n (string-length p)]) (and (<= n (string-length s)) (string=? (substring s 0 n) p)))) l))
  (define changers (make-eq-hashtable))
  (define (builtin-effect s)
    (or (hashtable-ref changers s #f)
        (let* ([n (symbol->string s)]
               [k (cond [(not (char=? (string-ref n 0) #\$)) 'none]
                        [(or (memq s '($put $resume $cancel $propagate $sort $reverse! $table/clear $table/setproto $xprin $xprint $xprinf $xprintf
                                       $math/rng-int $math/rng-uniform $math/rng-buffer))
                             (prefixed? n '("$parser/")))
                         'changes]
                        [(memq s '($array/new $array/new-filled $array/weak $array/slice $array/peek $array/join
                                   $buffer/new $buffer/new-filled $buffer/slice $buffer/bit $buffer/from-bytes
                                   $os/which $os/arch $os/compiler))
                         'none]
                        [(prefixed? n '("$array/" "$buffer/")) 'changes]
                        [(or (memq s '($slurp $spit $flush $eflush $pp $math/random $math/seedrandom $math/rng))
                             (prefixed? n '("$os/" "$file/" "$print" "$prin" "$eprin" "$net/" "$filewatch/")))
                         'outside]
                        [(prefixed? n '("$ev/")) 'both]
                        [else 'none])])
          (hashtable-set! changers s k)
          k)))
  ;; What lowered code refers to: #(names assigned changes? outside? dynamic-keys), all of it, and the
  ;; same of its functions alone, which is what the value it makes may do later.
  (define (code-info e)
    (define (fresh) (vector '() '() #f #f '()))
    (define all (fresh))
    (define inner (fresh))
    (define (add! i x fn?)
      (vector-set! all i (if (boolean? x) x (cons x (vector-ref all i))))
      (when fn? (vector-set! inner i (if (boolean? x) x (cons x (vector-ref inner i))))))
    (define (key x binds)
      (let ([x (cond [(and (symbol? x) (assq x binds)) => cadr] [else x])])
        (cond [(and (pair? x) (eq? (car x) '$kw)) (cadr x)]
              [(and (pair? x) (eq? (car x) 'quote)) #f]   ; a definition: see evalers
              [else #t])))
    (let walk ([e e] [fn? #f])
      (cond [(symbol? e)
             (cond [(hashtable-ref unhoisted e #f) => (lambda (n) (add! 0 n fn?))]
                   [(hashtable-contains? def-codes e) (add! 0 e fn?)]
                   [else (case (builtin-effect e)
                           [(changes) (add! 2 #t fn?)]
                           [(outside) (add! 3 #t fn?)]
                           [(both) (add! 2 #t fn?) (add! 3 #t fn?)]
                           [else (when (eq? e '$setdyn) (add! 4 'any fn?))])])]
            [(not (pair? e)) (void)]
            [(eq? (car e) 'quote) (void)]
            [(eq? (car e) '%fn-source) (walk (cadr e) fn?)]
            [(memq (car e) '(%fn-source-outer %fn-src-let)) (walk (cadddr e) fn?)]
            [(memq (car e) '(lambda case-lambda)) (walk (cdr e) #t)]
            [(and (memq (car e) '(set! %ref-set! %entry-set! jcell-set!)) (symbol? (cadr e)))
             (add! 1 (hashtable-ref unhoisted (cadr e) (cadr e)) fn?) (walk (cddr e) fn?)]
            [(eq? (car e) '%form-set!) (walk `(%ref-set! ,@(cddr e)) fn?)]
            [(and (eq? (car e) '%bcall) (eq? (cadr e) '$setdyn) (pair? (list-ref e 4)))
             (let ([k (key (car (list-ref e 4)) (list-ref e 3))])
               (when k (add! 4 (if (eq? k #t) 'any k) fn?))
               (walk (cdddr e) fn?))]
            [else (walk (car e) fn?) (walk (cdr e) fn?)]))
    (cons all inner))
  ;; The code-info of code run now, with all it reaches: its names are those of the definitions
  ;; whose values it may use.
  (define (reach code)
    (define seen (make-eq-hashtable))
    (define names '()) (define assigned '()) (define changes? #f) (define outside? #f) (define keys '())
    (define (take! i)
      (set! assigned (append (vector-ref i 1) assigned))
      (when (vector-ref i 2) (set! changes? #t))
      (when (vector-ref i 3) (set! outside? #t))
      (set! keys (append (vector-ref i 4) keys))
      (for-each visit (vector-ref i 0)))
    (define (visit n)
      (unless (hashtable-contains? seen n)
        (hashtable-set! seen n #t)
        (let* ([code (car (hashtable-ref def-codes n '(#f . #f)))] [fn? (function-code? code)]
               [info (or (hashtable-ref def-infos n #f) (let ([i (code-info code)]) (hashtable-set! def-infos n i) i))])
          (unless fn? (set! names (cons n names)))
          (take! (cdr info))
          (unless fn? (for-each visit (vector-ref (car info) 0)))
          (for-each visit (hashtable-ref linked-names n '())))))
    (take! (car (code-info code)))
    (vector names assigned changes? outside? keys))
  (define (run-effects!)
    (let ([items (reverse ran-code)])
      (set! ran-code '())
      (for-each
        (lambda (p)
          (let* ([r (reach (cdr p))] [names (vector-ref r 0)] [mark! (lambda (n) (hashtable-set! changed-names n #t))])
            (for-each mark! (vector-ref r 1))
            (when (vector-ref r 2)
              (for-each mark! names)
              (when (and (pair? names) (pair? (cdr names)))
                (for-each (lambda (n) (hashtable-set! linked-names n (append names (hashtable-ref linked-names n '())))) names)))
            (set! dyn-keys (append (vector-ref r 4) dyn-keys))
            (when (or (vector-ref r 3)
                      (exists (lambda (n) (or (hashtable-contains? changed-names n) (hashtable-contains? unknown-names n) (memq n macro-changed)))
                              (append (vector-ref r 1) names)))
              (for-each (lambda (n) (hashtable-set! unknown-names n #t)) (car p)))))
        items)))
  ;; While a macro of the program runs: the containers it has read, ((value name . contents) ...), in a box.
  (define expanding #f)
  (define expanding-macros '())   ; the names of the macros that run, innermost first
  (define (in-macro name thunk)
    (if (or (not ct-env-building?) core-code?)
        (thunk)
        (fluid-let ([expanding-macros (if (symbol? name) (cons name expanding-macros) expanding-macros)])
          (if expanding
              (thunk)
              (fluid-let ([expanding (box '())])
                (let ([r (thunk)]) (sync-containers! (unbox expanding)) r))))))
  (define (mutable? v)
    (cond [(container? v) #t]
          [(pair? v) (or (mutable? (car v)) (mutable? (cdr v)))]
          [(vector? v) (exists mutable? (vector->list v))]
          [(jstruct? v) (exists mutable? (dict-values v))]
          [(or (number? v) (string? v) (symbol? v) (jkw? v) (boolean? v) (null? v) (eq? v jnil)) #f]
          [else #t]))
  (define (top-var? n) (and (memq (hashtable-ref top-vars n #f) '(var ref cell late)) #t))
  ;; A macro reads v, the value of the definition with the Scheme name n.
  (define (note-read! name v)
    (let* ([n (hashtable-ref unhoisted name name)] [code (hashtable-ref def-codes n '(#f . #t))])
      (unless (and (function-code? (car code)) (not (top-var? n)))
        (run-effects!)
        (when (or (hashtable-contains? unknown-names n)
                  (and (or (hashtable-contains? changed-names n) (and evals-seen? (not (cdr code))))
                       (or (top-var? n) (mutable? v))))
          (want-dynamic!))
        (when (mutable? v)
          (let note ([v v])
            (cond [(container? v)
                   (unless (assq v (unbox expanding))
                     (let ([c (contents-of v)])
                       (set-box! expanding (cons (cons* v n c) (unbox expanding)))
                       (for-each note c)))]
                  [(pair? v) (note (car v)) (note (cdr v))]
                  [(vector? v) (vector-for-each note v)]
                  [(jstruct? v) (for-each note (dict-values v))]
                  ;; A fiber, a parser, a random number generator: what a macro does to it cannot
                  ;; be done again.
                  [(or (string? v) (jkw? v) (symbol? v) (number? v) (procedure? v)) (void)]
                  [(member (jkw-name ($type v)) '("fiber" "core/rng" "core/parser" "core/channel" "core/file" "core/stream")) (want-dynamic!)]))))))
  ;; Data a program can hold as a constant.
  (define (plain? x)
    (or (number? x) (string? x) (symbol? x) (jkw? x) (boolean? x) (null? x) (eq? x jnil)
        (and (pair? x) (plain? (car x)) (plain? (cdr x)))
        (and (vector? x) (for-all plain? (vector->list x)))
        (and (jstruct? x) (for-all plain? (dict-kvs x)))))
  ;; A macro changed the value of the definition n: the values computed from it, which are made
  ;; only when a macro reads them, may be others.
  (define (note-macro-change! n)
    (unless (memq n macro-changed)
      (set! macro-changed (cons n macro-changed)))
    (vector-for-each
      (lambda (k)
        (let ([v (hashtable-ref ct-values k #f)])
          (when (ct-delayed? v)
            (let* ([m (ct-delayed-sym v)] [code (hashtable-ref def-codes m '(#f . #t))])
              (unless (or (cdr code) (function-code? (car code)) (eq? m n))
                (when (memq n (vector-ref (reach (car code)) 0)) (hashtable-set! unknown-names m #t)))))))
      (hashtable-keys ct-values)))
  ;; What a macro did to the program's containers is done in the program too, before the form
  ;; that calls it.
  (define (sync-containers! read)
    (for-each
      (lambda (r)
        (let* ([v (car r)] [n (cadr r)] [old (cddr r)] [new (contents-of v)])
          (unless (and (= (length old) (length new)) (for-all eqv? old new))
            (let ([keep (let loop ([o old] [w new] [i 0]) (if (and (pair? o) (pair? w) (eqv? (car o) (car w))) (loop (cdr o) (cdr w) (+ i 1)) i))]
                  [target (hashtable-ref hoisted n n)])
              ;; A container in the definition's value has no name.
              (unless (and (hashtable-contains? top-vars target) (eq? v (ct-value (ct-key n)))) (want-dynamic!))
              ;; The statements quote-data adds for the constants come first.
              (add-before!
                (cond [(jarray? v)
                       (let ([added (list-tail new keep)])
                         (unless (for-all plain? added) (want-dynamic!))
                         `(jreplay-array! ,(top-ref target) ,keep ,@(map (lambda (x) (quote-data x embed-env #f)) added)))]
                      [(jbuffer? v) `(jreplay-buffer! ,(top-ref target) ,(jbuffer->string v))]
                      [else
                       ;; The keys, the values and the prototype.
                       (let* ([half (quotient (length old) 2)] [olds (map cons (list-head old half) (list-head (list-tail old half) half))]
                              [half (quotient (length new) 2)] [news (map cons (list-head new half) (list-head (list-tail new half) half))]
                              [gone (remp (lambda (p) (assv (car p) news)) olds)]
                              [put (remp (lambda (p) (let ([o (assv (car p) olds)]) (and o (eqv? (cdr o) (cdr p))))) news)])
                         (unless (and (eq? (car (last-pair old)) (car (last-pair new)))
                                      (for-all (lambda (p) (and (plain? (car p)) (plain? (cdr p)))) (append gone put)))
                           (want-dynamic!))
                         `(jreplay-table! ,(top-ref target)
                            ,@(apply append (map (lambda (p) (list (quote-data (car p) embed-env #f) '(void))) gone))
                            ,@(apply append (map (lambda (p) (list (quote-data (car p) embed-env #f) (quote-data (cdr p) embed-env #f)))
                                                 put))))])))
            (when (hashtable-contains? value-contents v) (hashtable-set! value-contents v new))
            (note-macro-change! n))))
      read))
  ;; What a macro of the program gets for dyn and the others that look into the environment.
  (define guarded-values (make-eq-hashtable))   ; those procedures by their names
  (define (init-ct-dyn!)
    (define (guarded name changes?)
      (let* ([f (eval name ct-env)] [s (symbol->string name)]
             [g (lambda args
                  (when (and expanding (changes? args)) (want-dynamic!))
                  (apply f args))])
        (register-value! g (string->symbol (substring s 1 (string-length s))) name)
        (hashtable-set! guarded-values name g)
        (eval `(define ,name ',g) ct-env)))
    (define (program-env? x) (eq? x ($curenv)))
    (guarded '$dyn
      (lambda (args)
        (and (pair? args)
             (let ([k (car args)])
               (cond ;; That of a core name says the same in the program.
                     [(symbol? k) (or evals-seen? (not (or (core-name? k) (hashtable-contains? core-macro-arities k)))
                                      (bound? embed-env k) (hashtable-contains? macros k))]
                     [(jkw? k) (run-effects!) (or (memq 'any dyn-keys) (member (jkw-name k) dyn-keys))]
                     [else #f])))))
    (guarded '$janetc/macro-entry (lambda (args) evals-seen?))
    (guarded '$setdyn (lambda (args) (program-env? ($fiber/getenv ($fiber/current)))))
    (guarded '$curenv (lambda (args) #t))
    (guarded '$fiber/getenv (lambda (args) (and (pair? args) (program-env? ($fiber/getenv (car args))))))
    (define-top-level-value '%%ct-root-env (lambda () (when expanding (want-dynamic!)) $root-env) ct-env)
    (eval '(define-syntax $root-env (identifier-syntax (%%ct-root-env))) ct-env))
  (define macro-failures (make-weak-eq-hashtable))   ; the errors of macros -> their fibers
  (define (failed-macro-fiber c) (hashtable-ref macro-failures c #f))
  ;; Under runtime eval a macro sees its form as (dyn :macro-form), for maclintf.
  (define as-macro? #f)   ; whether as-macro makes the call
  (define (call-macro m x)
    ;; The environment of a macro's fiber is the one its form is compiled in.
    (define (in-env f) (if (and (jtable? eval-env) (not macex?)) (jwith-env eval-env f) (f)))
    (define (run)
      ;; compile.c macroexpand1: an error in a macro is a compile error, whose macrofiber has the
      ;; macro's stack frames.
      ((call/cc
         (lambda (below)
           (define (failed text fb)
             (below (lambda ()
                      (guard (e [#t (hashtable-set! macro-failures e fb) (raise e)])
                        (error 'janetc-macro (string-append "(macro) " text))))))
           (with-exception-handler
             (lambda (c) (call/cc (lambda (k) (failed (condition-text c) (macro-fiber c k below)))))
             (lambda ()
               (let ([r (call-as-macro (lambda ()
                                         ;; boot.janet's macex1 and as-macro make it a tail call.
                                         (when (or macex? as-macro?) (set! jtf-ta m))
                                         (apply m (cdr x)))
                                       (lambda (sig val) (call/cc (lambda (k) (failed ($string val) (macro-fiber #f k below sig val))))))])
                 (lambda () r))))))))
    ;; The arity mask of an interpreted core macro (in an executable) may be too wide.
    (when macex?
      (let* ([name (hashtable-ref macro-values m #f)] [n (and name (hashtable-ref core-macro-arities name #f))])
        (when n (check-macro-arity (car n) (cadr n) (length (cdr x))))))
    (when (and (or prog-lints eval-env) (not (and (symbol? (car x)) (not (list? x)))))
      (let* ([mask (jfn-mask m)] [n (length (cdr x))])
        (unless (or macex? (logbit? n mask))
          (check-macro-arity (- (integer-length (logand mask (- mask))) 1) (if (< mask 0) -1 (- (integer-length mask) 1)) n))))
    (macro-result
      (if (or free-symbol-hook prog-lints)
          (in-env (lambda () (let* ([k ($kw "macro-form")] [old ($dyn k)] [lk ($kw "macro-lints")] [old-lints ($dyn lk)]
                 [lints (if prog-lints ($make-array) eval-lints)] [fk ($kw "current-file")] [old-file ($dyn fk)])
            (dynamic-wind
              (lambda () ($setdyn k x) (when lints ($setdyn lk lints)) (when prog-lints ($setdyn fk fn-source-file)))
              (lambda ()
                (let ([r (run)])
                  ;; maclintf's lints: [level line column message]
                  (when prog-lints
                    (for-each (lambda (l)
                                (let ([ln ($get l 1)] [cl ($get l 2)])
                                  (fluid-let ([cur-map (if (and (fixnum? ln) (fixnum? cl)) (cons ln cl) cur-map)])
                                    ;; run-context takes a lint of any other level for an error.
                                    (unless (member ($string ($get l 0)) lint-levels) (fail "~a" ($string ($get l 3))))
                                    (lint! ($string ($get l 0)) ($string ($get l 3))))))
                              ($->list lints)))
                  r))
              (lambda () ($setdyn k old) (when lints ($setdyn lk old-lints)) (when prog-lints ($setdyn fk old-file)))))))
          (run))))
  ;; The copy y of x keeps a position x has (tuple/setmap, keep-syntax).
  (define (keep-position x y)
    (let ([m ($tuple/sourcemap x)])
      (when (fx>= (vector-ref m 0) 0) ($tuple/setmap y (vector-ref m 0) (vector-ref m 1)))
      y))
  ;; Source brackets are immutable vectors (bracket tuples) and source parens lists; a tuple a
  ;; macro builds at run time (`tuple`, `[...]` evaluated) is a mutable vector, which is a paren
  ;; tuple, so it becomes a list (tuple/type :parens is a call, as in Janet).
  (define (macro-result x)
    (define (keep y) (keep-position x y))
    (cond [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0))
           (keep (map macro-result (vector->list x)))]
          [(vector? x) (let ([v (vector-map macro-result x)])
                         (if (for-all eq? (vector->list v) (vector->list x)) x (vector->immutable-vector v)))]
          [(pair? x) (let ([a (macro-result (car x))] [d (macro-result (cdr x))])
                       (if (and (eq? a (car x)) (eq? d (cdr x))) x (if (list? x) (keep (cons a d)) (cons a d))))]
          [else x]))
  ;; The macro a call's head names, or #f. As compile.c macroexpand1: a special form is never a
  ;; macro, and the head resolves in the environment, so a local binding does not hide a macro of
  ;; the same name. Only a symbol names a macro: a macro's function in head position is called.
  (define (macro-form? x env)
    (and (pair? x) (symbol? (car x))
      (or
         (let ([h (car x)])
           (define (core c) (and c (hashtable-ref core-macros c #f)))
           (cond [(core-public h) (core h)]
                 [(memq h core-specials) #f]
                 [core-code? (core (prelude-name h))]
                 [(memq h form-macros) #f]
                 [(hashtable-ref macros h #f)]
                 [(hashtable-contains? top-defs h) #f]
                 [(let ([e (eval-entry h)]) (and (jtable? e) e))
                  => (lambda (e) (let ([b (entry-binding e)]) (and (eq? (car b) 'macro) (procedure? (cdr b)) (cdr b))))]
                 [(and (core-visible? h) (core (hashtable-ref prelude-public h #f)))]
                 [else #f]))
         (boot-expander x env))))
  ;; The macros the top-level form being lowered, an upscope or one that is evaluated, defined
  ;; so far. Janet compiles the whole form first, where they are functions.
  (define form-macros '())
  ;; ---- core macros janetc lowers itself ----
  ;; Their handlers (special) take the forms these macros are for. Of any other call, janetc makes
  ;; what boot.janet's macro does: its expansion, its error or its lints. The macro's function that
  ;; call x is to be expanded with, or #f.
  (define (boot-expander x env)
    (and (not core-code?) (pair? x) (symbol? (car x)) (list? x)
         (let ([name (public-name (car x))])
           (and (hashtable-contains? core-macro-arities name)
                ;; Lints are about the expansion.
                (or (not (handled? name (cdr x)))
                    (and eval-lints (not (memq name '(defn defn- defmacro defmacro-)))))
                (special-of (canon (car x) env) env)
                (or (and ct-env-building? (conditional-macro name env)) (boot-macro name))))))
  (define (boot-macro name)
    (or (jboot-macro name)
        (begin
          ;; A program's build starts again, with these macros in the part of the prelude it takes.
          (when ct-env-building? (want-prelude! boot-macros-name))
          (load-boot-macros!)
          (jboot-macro name))))
  ;; Names of the prelude that lowering found the program to need where its text does not
  ;; mention them (lower-program/report starts again with them).
  (define prelude-wanted '())
  (define-record-type wanted (fields name))
  (define (want-prelude! name) (raise (make-wanted name)))
  ;; Whether the handler of core macro name takes the arguments a. Those of a wrong count, which
  ;; it reports, are left to it.
  (define (handled? name a)
    (define (name? x) (or (symbol? x) (string? x)))
    (define (let-ok? b) (and (tuple-form? b) (even? (length (tuple-items b)))))
    (define (loop-ok? head)
      (and (tuple-form? head)
           ;; bound?: whether the modifier is under a binding, whose loop :while and :until end.
           (let ok? ([s (tuple-items head)] [bound? #f])
             (cond [(null? s) #t]
                   [(null? (cdr s)) #f]
                   [(jkw? (car s))
                    (and (case (string->symbol (jkw-name (car s)))
                           [(while until) bound?]
                           [(let) (let-ok? (cadr s))]
                           [(before after repeat when unless) #t]
                           [else #f])
                         (ok? (cddr s) bound?))]
                   [else
                    (and (jkw? (cadr s)) (pair? (cddr s))
                         (case (string->symbol (jkw-name (cadr s)))
                           [(in keys pairs iterate) #t]
                           [(range range-to down down-to) (and (tuple-form? (caddr s)) (pair? (tuple-items (caddr s))))]
                           [else #f])
                         (ok? (cdddr s) #t))]))))
    (define (pattern-ok? p)
      (cond [(or (vector? p) (jarray? p))
             (let ok? ([l (if (vector? p) (vector->list p) ($->list p))])
               (cond [(null? l) #t]
                     [(eq? (car l) '&) (and (pair? (cdr l)) (null? (cddr l)) (symbol? (cadr l)))]
                     [(eq? (car l) '$) (null? (cdr l))]
                     [else (and (pattern-ok? (car l)) (ok? (cdr l)))]))]
            [(pair? p) (cond [(memq (car p) '(quote @)) (= (length p) 2)]
                             [else (or (null? (cdr p)) (pattern-ok? (car p)))])]
            [(jstruct? p) (for-all pattern-ok? (dict-values p))]
            [else (not (jtable? p))]))
    (define (cases-ok? l) (or (null? l) (null? (cdr l)) (and (pattern-ok? (car l)) (cases-ok? (cddr l)))))
    (let ([arity (hashtable-ref core-macro-arities name #f)] [n (length a)])
      (or (< n (car arity))
          (and (>= (cadr arity) 0) (> n (cadr arity)))
          (case name
            [(compif comptime compwhen) #f]
            [(defn defn- defmacro defmacro-) (and (symbol? (car a)) (exists tuple-form? (cdr a)))]
            [(let) (let-ok? (car a))]
            [(loop) (loop-ok? (car a))]
            [(seq generate) (and (pair? (cdr a)) (loop-ok? (car a)))]
            [(for) (symbol? (car a))]
            [(match) (cases-ok? (cdr a))]
            [(try) (let ([c (cadr a)]) (and (pair? c) (or (tuple-form? (car c)) (jarray? (car c)))))]
            [(-> ->>) (not (exists (lambda (step) (or (null? step) (vector? step))) (cdr a)))]
            [(use) (for-all name? a)]
            [(import) (and (name? (car a))
                           (let ok? ([o (cdr a)])
                             (or (null? o)
                                 (and (pair? (cdr o)) (jkw? (car o))
                                      (or (not (member (jkw-name (car o)) '("as" "prefix"))) (name? (cadr o)))
                                      (ok? (cddr o))))))]
            [else #t]))))
  ;; boot.janet's compif, comptime and compwhen evaluate an argument when they are expanded. As a
  ;; program is built that is done like the call of a macro whose body it is, but as eval runs it:
  ;; in a function named thunk, where only top-level names are visible.
  (define (conditional-macro name env)
    (define (value x)
      (let ([thunk (ct-eval
                     (fluid-let ([ct-lowering? #t] [fn-source-file "eval"] [prog-lints #f] [fn-depth 0] [break-target #f])
                       (let ([top (filter (lambda (b) (or (core-public (car b)) (hashtable-ref top-vars (mangle (car b)) #f))) env)])
                         `(letrec ([%thunk (%tf-fn "thunk" ,(frame-source) %thunk %thunk (lambda () (%thunk-body ,(lower-top x top #t))))])
                            %thunk))))])
        (in-macro #f (lambda () (run-thunk thunk)))))
    (case name
      [(comptime) value]
      [(compif) (case-lambda [(c then) (if (jtruthy (value c)) then jnil)]
                             [(c then else) (if (jtruthy (value c)) then else)])]
      [(compwhen) (lambda (c . body) (if (jtruthy (value c)) (cons 'upscope body) jnil))]
      [else #f]))
  ;; Janet macros that define or import, which lower-body* handles under their plain names.
  (define definers '(defn defmacro defn- defmacro- def- var- import use))
  (define (expansion-of m x)
    (fluid-let ([cur-map (or (map-pos x) cur-map)]) (expand-once x (lambda () (in-macro (car x) (lambda () (call-macro m x)))))))

  ;; ---- operations Janet drops ----
  ;; Janet compiles (+ x 1), (in x k) and the like to an instruction, which its optimizer
  ;; removes when nothing reads the result, with the error or operator method it would have
  ;; run (bytecode.c janet_bytecode_movopt). (janetc bytecode) finds those operations in each
  ;; top-level form before it is lowered; lowered, they are their arguments alone.
  (define find-dropped #f)
  (define (set-find-dropped! f) (set! find-dropped f))
  (define dropped-ops (make-weak-eq-hashtable))   ; the calls that are such operations
  (define dropped-lookups (make-weak-eq-hashtable))   ; a binding pattern -> the keys of such lookups of its
  (define (note-dropped! f env)
    (unless eval-env (set! expansions (make-weak-eq-hashtable)))
    (when (and find-dropped (or (pair? f) (vector? f) (jarray? f) (jdict? f)) (not core-code?))
      (set! noting-dropped? #t)
      (let ([fs (find-dropped f (lambda (x) (dropped-expand x env)) (lambda (n) (dropped-global n env)))])
        (set! noting-dropped? #f)
        (when (vector? fs)
          (when (fx>= (vector-ref fs 1) 0) (set! cur-map (cons (vector-ref fs 1) (vector-ref fs 2))))
          (error 'janetc (vector-ref fs 0)))
        (for-each (lambda (f)
                    (if (vector? f)
                        (hashtable-update! dropped-lookups (vector-ref f 0) (lambda (keys) (cons (vector-ref f 1) keys)) '())
                        (hashtable-set! dropped-ops f #t)))
                  fs))))
  ;; A macro runs once for each form that calls it: what it gave while the operations were
  ;; looked for is what is lowered. key: the form, or its arguments. The lints it made are
  ;; reported when it is lowered.
  (define noting-dropped? #f)
  (define expansions (make-weak-eq-hashtable))
  (define-record-type expanded
    (fields forms error           ; a list of the result, or #f and the condition raised
            (mutable prog-lints) (mutable eval-lints)))
  (define (expansion-at x)
    (let ([e (hashtable-ref expansions (if (memq (public-name (car x)) '(short-fn -> ->>)) (cdr x) x) #f)])
      (and e (expanded-forms e))))
  (define (expand-once key expand)
    (define (run)
      (fluid-let ([noting-dropped? #f] [prog-lints (and prog-lints '())] [eval-lints (and eval-lints ($make-array))])
        (let* ([c #f]
               [forms (guard (e [(not (warning? e)) (set! c e) #f]) (list (expand)))])
          (make-expanded forms c (or prog-lints '()) (if eval-lints ($->list eval-lints) '())))))
    (define (use e)
      (unless noting-dropped?
        (when prog-lints (set! prog-lints (append (expanded-prog-lints e) prog-lints)))
        (when eval-lints (for-each (lambda (l) ($array/push eval-lints l)) (expanded-eval-lints e)))
        (expanded-prog-lints-set! e '())
        (expanded-eval-lints-set! e '()))
      (if (expanded-forms e) (car (expanded-forms e)) (raise (expanded-error e))))
    (if core-code?
        (expand)
        (use (or (hashtable-ref expansions key #f)
                 (let ([e (run)]) (hashtable-set! expansions key e) e)))))
  (define (dropped-expand x env)
    (let ([m (macro-form? x env)] [name (public-name (car x))])
      (cond [m (values 'macro (expansion-of m x))]
            [(not (special-of (car x) env)) (values #f x)]
            [(memq name core-specials) (values #f x)]
            [(eq? name 'as-macro) (values 'macro (expand-once x (lambda () (expand-as-macro x))))]
            [(eq? name 'short-fn) (values 'macro (expand-once (cdr x) (lambda () (expand-short-fn (cdr x) env))))]
            [(memq name '(-> ->>)) (values 'macro (thread-form (cdr x) (eq? name '->>)))]
            [else (values 'special name)])))
  ;; The Scheme name of builtin b as a value: - is corelib's varop, one argument x giving
  ;; (- 0 x), where a direct call (- x) is compiled to x times -1.
  (define (builtin-value-name b) (if (eq? b '-) 'jminus-fn (rt-name b)))
  ;; A global name as (janetc bytecode) takes it: its value matters when it is a core function
  ;; or a literal.
  (define (dropped-global n env)
    (define (known v) (if (or (number? v) (string? v) (jkw? v) (boolean? v) (eq? v jnil) (core-function? v)) v some-function))
    (define some-function void)
    (define pub (core-public n))
    (define cell (and (not pub) (own-cell (assq n env))))
    (cond [(hashtable-ref const-aliases cell #f) => (lambda (a) (dropped-global (car a) (remq cell (cdr a))))]
          [(and cell (or (hashtable-ref const-cells cell #f) (eq? (cdr cell) 'fn)))
           (let ([i (hashtable-ref const-call-info cell #f)])
             (cond [(pair? i) (values 'def (car i))]
                   [(or i (eq? (cdr cell) 'fn)) (values 'def some-function)]
                   [else (values 'unknown #f)]))]
          [cell (values 'var ($make-array))]
          [(and (not pub) (jtable? (eval-entry n)))
           (let ([e (eval-entry n)])
             (if (jarray? ($get e ($kw "ref"))) (values 'var ($get e ($kw "ref"))) (values 'def (known ($get e ($kw "value"))))))]
          [(or pub (core-name? n))
           (values 'def (let ([v (and (hashtable-ref (builtins) (or pub n) #f) (runtime-value (builtin-value-name (or pub n))))]) (if v v some-function)))]
          [else (values 'def some-function)]))
  ;; Expands macros at the head, and maps private definers (defn- ...) to their public forms.
  ;; compile.c janetc_value: a form whose head is still a macro after 200 expansions is an error.
  (define (expand-macros x env) (expand-macros* x env 200))
  (define (expand-macros* x env left)
    (let ([m (macro-form? x env)])
      (define (expand-macros x env) (expand-macros* x env (- left 1)))
      (define (expansion)
        (when (= left 0) (fail "recursed too deeply in macro expansion"))
        ;; What it expands to is there too, unless it has a position (compile.c macroexpand1).
        (set! cur-map (or (map-pos x) cur-map))
        (expansion-of m x))
      (cond ;; boot.janet's varfn (a prelude macro) works on the environment table as it runs. At
            ;; build time the names it may bind are noted for the forms after it (lower-body*).
            [(and m (eq? m (hashtable-ref core-macros (core-sym 'varfn) #f)) (not free-symbol-hook) (not ct-lowering?)
                  (pair? (cdr x)) (symbol? (cadr x)))
             (unless (memq (cadr x) varfns-seen) (set! varfns-seen (cons (cadr x) varfns-seen)))
             (hashtable-set! varfn-forms (cadr x) x)
             (expand-macros (expansion) env)]
            [m (when (and (hashtable-ref maybe-macros m #f) (not (in-process?)))
                 (hashtable-delete! maybe-macros m)
                 (need-name! (car x)))
               (let ([y (expansion)])
                 (guard-names! y)
                 ;; Under runtime eval, what a macro of the program expands to may need more of
                 ;; the prelude.
                 (when (and eval-env (not eval-isolated?)) (eval-load-prelude! (list y)))
                 (expand-macros y env))]
            [(not (and (pair? x) (symbol? (car x)))) x]
            [(eq? (car x) '%%core) (expand-macros (cons (core-sym (cadr x)) (cddr x)) env)]
            [(and (eq? (public-name (car x)) 'as-macro) (special-of (car x) env))
             (expand-macros (expand-once x (lambda () (expand-as-macro x))) env)]
            [(not (memq (public-name (car x)) definers)) x]
            ;; The program's own function of that name: an ordinary call.
            [(not (special-of (car x) env)) (cons '|janetc call| x)]
            [else
             (let ([x (if (core-public (car x)) (cons (core-public (car x)) (cdr x)) x)])
               (when (list? x) (check-special-arity (car x) (cdr x)))
               (expand-definer x))])))
  (define (expand-definer x)
    (cond [(assq (car x) '((def- . def) (var- . var) (defn- . defn) (defmacro- . defmacro)))
           => (lambda (p)
                (when (and module-scope (= fn-depth 0))
                  (for-each (lambda (n) (hashtable-set! (mscope-private module-scope) n #t)) (definer-names x)))
                (if (not core-code?)
                    (keep-position x (cons* (cdr p) (cadr x) ($kw "private") (cddr x)))
                    (cons (cdr p) (cdr x))))]
          [else x]))
  ;; boot.janet: (as-macro f & args) is (f ;args), expanded at compile time. f is a macro's
  ;; function value, typically a macro unquoted into a template: (as-macro ,assert x).
  (define (expand-as-macro x)
    (fluid-let ([as-macro? #t]) (expand-as-macro* x)))
  (define (expand-as-macro* x)
    (let ([a (cdr x)])
      (cond [(null? a) (check-macro-arity 1 -1 0)]
            ;; A core macro janetc lowers itself: as if named.
            [(core-macro-name (car a))
             => (lambda (n) (if (special-macro? n) (cons (core-sym n) (cdr a)) (call-macro (car a) a)))]
            [(procedure? (car a)) (call-macro (car a) a)]
            ;; boot.janet calls f itself, so a name or a form is called as the data it is.
            [else (call-macro (lambda args ($apply-ds (runtime-form (car a)) args)) a)])))
  ;; Names varfn forms seen so far may bind when they run (after-varfns), and those of the
  ;; top-level varfn forms.
  (define varfns-seen '())
  (define varfns-top '())
  (define varfn-forms (make-eq-hashtable))   ; name -> the last varfn form of that name
  ;; Names bound by varfn anywhere in the program: its top-level vars among them live in their
  ;; environment entries, which varfn rebinds (see ref-vars?).
  (define varfn-names '())
  ;; Whether the program or a module of it has an import that is not a top-level form: its
  ;; top-level vars are then all kept in their entries, as such an import may rebind any name.
  (define nested-imports? #f)
  (define core-redefs '())   ; the core names the program or its modules define somewhere
  (define (note-definitions! forms)
    (for-each (lambda (f) (for-each (lambda (n) (when (and (core-name? n) (not (memq n core-redefs))) (set! core-redefs (cons n core-redefs))))
                                    (definer-names f)))
              forms)
    (when (sets-exit? forms) (set! exit-set? #t))
    (for-each (lambda (f)
                (let scan ([x f] [top? #t])
                  (cond [(pair? x)
                         (if (and (memq (car x) '(import use)) (not top?))
                             (set! nested-imports? #t)
                             (let loop ([x x]) (when (pair? x) (scan (car x) #f) (loop (cdr x)))))]
                        [(vector? x) (vector-for-each (lambda (x) (scan x #f)) x)])))
              forms)
    (let scan ([x forms])
      (cond [(pair? x)
             (when (and (eq? (car x) 'varfn) (pair? (cdr x)) (symbol? (cadr x)) (not (memq (cadr x) varfn-names)))
               (set! varfn-names (cons (cadr x) varfn-names)))
             (scan (car x)) (scan (cdr x))]
            [(vector? x) (vector-for-each scan x)])))
  (define (ref-var-names? names)
    (or ref-vars? hoisting nested-imports? (exists (lambda (n) (memq n varfn-names)) names)))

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
          [(value-name v)
           => (lambda (n)
                ;; A local of that name hides it here, but not before the top-level form.
                (if (hidden? n env)
                    (embed! v (lambda (var) `((set! ,var ,(top-ref n)))))
                    (top-ref n)))]
          [(macro-value-name v) => (lambda (m) `(jmacro-value ',m))]
          [(hashtable-ref embedded v #f)]
          [(container? v) (embed-container! v)]
          [(hashtable-ref ct-closures v #f) => (lambda (rec) (embed! v (lambda (var) (closure-code var rec))))]
          [else (embed-marshalled! v)]))
  ;; A Scheme name whose value in the program is v: a builtin's, or that of a top-level binding
  ;; made before the form being lowered.
  (define (value-name v)
    (and (or (not (container? v))
             (let ([c (hashtable-ref value-contents v #f)])
               (and c (let ([d (contents-of v)]) (and (= (length c) (length d)) (for-all eqv? c d))))))
         (let ([p (find (lambda (p)
                          (or (builtin-name? p)
                              (let ([k (hashtable-ref top-vars (cdr p) #f)]) (and k (or (procedure? v) (eq? k 'const))))))
                        (hashtable-ref value-names v '()))])
           (and p (hashtable-ref hoisted (cdr p) (cdr p))))))
  ;; Whether a local binding in env has the Scheme name n.
  (define (hidden? n env)
    (let loop ([e env])
      (cond [(or (null? e) (eq? e embed-env)) #f]
            [(and (not (eq? (caar e) fn-frame-key)) (eq? (mangle (caar e)) n)) #t]
            [else (loop (cdr e))])))
  ;; The value of the top-level binding or builtin with the Scheme name n.
  (define (top-ref n)
    (case (hashtable-ref top-vars n #f)
      [(ref) `(%ref-get ,n)]
      [(cell) `(jcell-ref ,n)]
      [else n]))
  ;; The core macro whose function v is, if any: the program gets boot.janet's (jmacro-value).
  (define (macro-value-name v)
    (or (core-macro-name v)
        (hashtable-ref macro-values v #f)))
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
               (append (list `(dict-load! ,var (vector ,@(map q (vector->list (dict-slots v))))))
                       (let ([p ($table/getproto v)])
                         (if (eq? p jnil) '() `(($table/setproto ,var ,(q p))))))]))))
  ;; A closure made at compile time: its source form, compiled in the scope it was written in
  ;; (ct-scope), over the values its variables had then. A var is a cell, shared with the other
  ;; closures of the same activation. rec is #(form captures-thunk scope).
  (define (closure-code var rec)
    (define form (vector-ref rec 0))
    (define scope (vector-ref rec 2))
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
           (filter (lambda (c) (mentions? form (vector-ref c 0))) ((vector-ref rec 1)))))
    (let* ([top (fluid-let ([renames (vector-ref scope 1)]) (top-bindings (vector-ref scope 0)))]
           [code (fluid-let ([embed-env top])
                   (in-scope scope
                     (lambda ()
                       (lower-fn form
                                 (fold-right (lambda (k e)
                                               (if (eq? (cdr k) 'const) (const! (extend e (list (car k))) 1) (extend e (list (car k)) 'ref)))
                                             top kinds)))))])
      `((set! ,var (let ,binds ,code)))))
  ;; Where a function is lowered, for closure-code: a form a macro of a module returns is
  ;; lowered in the importer's scope, but a function it returns belongs to the module.
  (define (ct-scope env) (vector env renames macros module-scope module-in fn-source-file top-defs core-code?))
  ;; Lowers a function of its own (lower) in that scope.
  (define (in-scope scope lower)
    (fluid-let ([fn-depth 0] [break-target #f] [defn-self #f] [const-pool '()] [top-form #f]
                [renames (vector-ref scope 1)] [macros (vector-ref scope 2)] [module-scope (vector-ref scope 3)]
                [module-in (vector-ref scope 4)] [fn-source-file (vector-ref scope 5)]
                [top-defs (vector-ref scope 6)] [core-code? (vector-ref scope 7)])
      (lower)))
  ;; The top-level bindings of env that the form being lowered can refer to.
  (define (top-bindings env)
    (let ([env (let loop ([e env] [top env])
                 (cond [(null? e) top] [(eq? (caar e) fn-frame-key) (loop (cdr e) (cdr e))] [else (loop (cdr e) top)]))])
      (filter (lambda (b) (and (not (hashtable-ref top-locals b #f)) (hashtable-ref top-vars (mangle (car b)) #f))) env)))
  (define (mentions? form name)
    (let m ([x form])
      (cond [(symbol? x) (eq? x name)]
            [(pair? x) (or (m (car x)) (m (cdr x)))]
            [(vector? x) (exists m (vector->list x))]
            [(jarray? x) (exists m ($->list x))]
            [(jdict? x) (exists m (dict-kvs x))]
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
  (define ct-closures (make-weak-eq-hashtable))   ; closure -> #(form captures-thunk scope)

  ;; ---- literals & quotation -----------------------------------------------------
  (define (kw-ref k) `($kw ,(jkw-name k)))
  (define (simple? e)
    (or (not (pair? e)) (memq (car e) '(quote $kw void lambda))))
  ;; The value of a variable, a do or let that ends in one, or a set is the variable's own slot
  ;; in Janet (compile.c janetc_resolve, specials.c janetc_varset), which is read where it is
  ;; used: for an argument after all the arguments are evaluated (janetc_pushslots). The code
  ;; that reads the slot whose value e is, or #f; e itself is that code if it does no more.
  (define set-slots (make-weak-eq-hashtable))   ; the code of a set -> that of its variable
  (define (slot-of e)
    (define (mentions? x names)
      (if (pair? x) (or (mentions? (car x) names) (mentions? (cdr x) names)) (memq x names)))
    (cond [(symbol? e) e]
          [(not (pair? e)) #f]
          [(memq (car e) '(%ref-get %late-ref %entry-ref %form-ref jcell-ref jlate-ref)) e]
          [(and (eq? (car e) '$get) (pair? (cadr e)) (eq? (car (cadr e)) 'quote) (jarray? (cadr (cadr e)))) e]   ; under eval
          [(hashtable-ref set-slots e #f)]
          [(eq? (car e) '%pos) (slot-of (cadddr e))]
          [(eq? (car e) 'begin) (slot-of (car (last-pair e)))]
          [(and (memq (car e) '(let let*)) (list? (cadr e)))
           (let ([s (slot-of (car (last-pair e)))])
             (and s (not (mentions? s (map car (cadr e)))) s))]
          [else #f]))
  ;; Temporaries for the values of args, and their bindings: each argument is evaluated in
  ;; order, then the slots among them are read in order.
  (define (bind-temps args)
    (let loop ([as args] [ts '()] [binds '()] [reads '()])
      (if (null? as)
          (values (reverse ts) (append (reverse binds) (reverse reads)))
          (let* ([a (car as)] [s (and (not (simple? a)) (slot-of a))])
            (define (evaluated) (if (eq? s a) binds (cons (list (temp "e") a) binds)))
            (cond [(simple? a) (loop (cdr as) (cons a ts) binds reads)]
                  [(symbol? s) (loop (cdr as) (cons s ts) (evaluated) reads)]
                  [else (let ([t (temp "a")])
                          (if s
                              (loop (cdr as) (cons t ts) (evaluated) (cons (list t s) reads))
                              (loop (cdr as) (cons t ts) (cons (list t a) binds) reads)))])))))
  ;; The code (build ts) of the values of args.
  (define (with-temps args build)
    (let-values ([(ts binds) (bind-temps args)])
      (if (null? binds) (build ts) `(let* ,binds ,(build ts)))))
  ;; Evaluate `args` left to right, then build the call.
  (define (ordered head args)
    (if (or (null? args) (null? (cdr args)) (for-all (lambda (a) (or (simple? a) (eq? (slot-of a) a))) args)
            (and (<= (length (remp simple? args)) 1) (not (exists symbol? args))))
        `(,head ,@args)
        (with-temps args (lambda (ts) `(,head ,@ts)))))
  ;; The elements of a sequence as a list, some of them spliced in: items are (spliced? . code).
  (define (ordered-append items)
    (with-temps (map cdr items)
      (lambda (ts)
        ;; Each is checked as it is pushed, in order.
        (let ([lists (map (lambda (i t) (if (car i) (list (temp "l") `($splice-list ,t)) (list #f `(list ,t)))) items ts)])
          `(let* ,(filter car lists)
             (append ,@(map (lambda (l) (or (car l) (cadr l))) lists) '()))))))
  ;; A struct's or table's keys and values as a literal evaluates them: compile.c
  ;; janetc_toslotskv sorts the keys by janet_compare.
  (define (sorted-kvs h)
    (apply append (list-sort (lambda (a b) (< ($cmp (car a) (car b)) 0)) (map list (dict-keys h) (dict-values h)))))

  ;; `level` counts the quasiquotes nested inside the one being lowered (specials.c quasiquote):
  ;; only an unquote at level 0 is evaluated; deeper ones stay data, one level shallower.
  ;; A quoted tuple or struct is a constant, as in Janet's bytecode: a program-level variable made
  ;; once.
  ;; A quasiquoted one is made afresh by each evaluation.
  (define (quote-data x env quasi?)
    (cond [(and (in-process?) (not quasi?))
           (if (or (pair? x) (vector? x) (jstruct? x)) (pooled (quoted-value x) (lambda (v) `',v)) `',(quoted-value x))]
          [(and (not quasi?) (not (in-process?)) (not source-form?) (or (pair? x) (and (vector? x) (fx> (vector-length x) 0)) (jstruct? x)))
           (or (hashtable-ref embedded x #f)
               (let ([var (pooled (quoted-value x)
                                  (lambda (v) (embed! v (lambda (var) `((set! ,var ,(quoted-code x embed-env #f)))))))])
                 (hashtable-set! embedded x var)
                 var))]
          [else (quoted-code x env quasi?)]))
  ;; The tuple and struct constants of the function being lowered, with their code: equal ones are
  ;; one constant (compile.c janetc_const).
  (define const-pool '())
  (define (pooled v code)
    (let ([p (find (lambda (p) ($= (car p) v)) const-pool)])
      (if p (cdr p)
          (let ([c (code v)]) (set! const-pool (cons (cons v c) const-pool)) c))))
  ;; The code of a PEG function's first argument, a quasiquoted grammar without unquotes: a
  ;; constant as well, which is compiled once, since the function keeps no part of it. #f for
  ;; another argument.
  (define peg-functions '(peg/match peg/find peg/find-all peg/replace peg/replace-all peg/compile))
  (define (constant-grammar arg)
    (and (pair? arg) (eq? (car arg) 'quasiquote) (pair? (cdr arg)) (null? (cddr arg))
         (not (in-process?)) (not source-form?) (plain-grammar? (cadr arg))
         (let ([x (cadr arg)])
           (embed! (copy-tuple x) (lambda (var) `((set! ,var ,(quoted-code x embed-env #t))))))))
  ;; Whether x is a tuple of data without unquotes, or anything made afresh each time (an array, a
  ;; table, a buffer), or a tuple that a match gives back (as constant and replace do).
  (define (plain-grammar? x)
    (define (tuple? x) (or (null? x) (pair? x) (vector? x)))
    (define (gives-tuple? x)
      (case (car x)
        [(constant) (and (pair? (cdr x)) (tuple? (cadr x)))]
        [(replace /) (and (pair? (cdr x)) (pair? (cddr x)) (tuple? (caddr x)))]
        [else #f]))
    (define (plain? x)
      (cond [(pair? x) (and (list? x) (not (gives-tuple? x)) (for-all plain? x))]
            [(vector? x) (or (fx= (vector-length x) 0) (plain? (vector->list x)))]
            [else (or (null? x) (jkw? x) (number? x) (string? x) (boolean? x) (eq? x jnil)
                      (and (symbol? x) (not (memq x '(unquote quasiquote splice)))))]))
    (and (pair? x) (plain? x)))
  (define (copy-tuple x)
    (cond [(pair? x) (map copy-tuple x)] [(null? x) '#()]
          [(and (vector? x) (not (mutable-vector? x))) (vector->immutable-vector (vector-map copy-tuple x))]
          [else x]))
  (define (quoted-code x env quasi?)
    (let qd ([x x] [level 0])
      ;; Inside a quasiquote ,;x splices x into the enclosing sequence; ;x alone is data.
      (define (splice-of i level)
        (and quasi? (= level 0) (pair? i)
             (eq? (car i) 'unquote) (pair? (cdr i)) (splice-form? (cadr i))
             (cadr i)))
      (define (seq items level)
        (if (exists (lambda (i) (splice-of i level)) items)
            (placed (ordered-append (map (lambda (i) (let ([e (splice-of i level)]) (if e (cons #t (lower-spliced e env)) (cons #f (qd i level))))) items)))
            (ordered 'list (map (lambda (i) (qd i level)) items))))
      ;; A quoted tuple keeps the reader's source position (tuple/sourcemap), as in Janet.
      (define (keep-map x e)
        (let ([m (if quasi? '#(-1 -1) ($tuple/sourcemap x))])
          (if (eqv? (vector-ref m 0) -1) e `($tuple/setmap ,e ,(vector-ref m 0) ,(vector-ref m 1)))))
      (cond
        [(and quasi? (pair? x) (eq? (car x) 'unquote) (pair? (cdr x)))
         (if (= level 0) (lower (cadr x) env) (seq x (- level 1)))]
        [(and quasi? (pair? x) (eq? (car x) 'quasiquote) (pair? (cdr x)))
         (seq x (+ level 1))]
        [(or (null? x) (and (vector? x) (mutable-vector? x) (fx= (vector-length x) 0))) ''#()]
        ;; What a source form quotes is the object the function itself has.
        [(and source-form? (list? x) (eq? (car x) 'quote) (pair? (cdr x)) (container? (cadr x)))
         (keep-map x `(list 'quote ,(fluid-let ([source-form? #f]) (qd (cadr x) level))))]
        [(list? x) (keep-map x (seq x level))]
        ;; A tuple made when a macro ran (see macro-result).
        [(and (vector? x) (mutable-vector? x)) (seq (vector->list x) level)]
        ;; A quoted array, table or buffer is one object, the same each time it is evaluated.
        [(and (container? x) (not quasi?) (not source-form?)) (value-ref x env)]
        ;; A quoted [...] keeps its brackets; see bracket-tuple? in the runtime.
        [(vector? x) (keep-map x `(apply $tuple/brackets ,(seq (vector->list x) level)))]
        [(jarray? x) `(list->jarray ,(seq ($->list x) level))]
        [(jdict? x) `(apply ,(if (jtable? x) '$make-table '$make-struct) ,(seq (dict-kvs x) level))]
        [(jbuffer? x) `($make-buffer ,(jbuffer->string x))]
        [(jint? x) `(make-jint ',(jint-kind x) ,(jint-v x))]
        [(symbol? x) `',x]
        [(jkw? x) (kw-ref x)]
        [(eq? x jnil) '(void)]
        [(or (number? x) (string? x) (boolean? x)) x]
        [else (value-ref x env)])))
  ;; True while a function's source form is written into the program (lower-fn), for disasm
  ;; and marshal: that is a copy, whose arrays and tables are never evaluated as such.
  (define source-form? #f)
  (define (source-data x env)
    (let ([x (expanded-source x)])
      (if free-symbol-hook (list 'quote x) (fluid-let ([source-form? #t]) (quote-data x env #f)))))
  ;; The source form x with the macro calls lowering it expanded, so that its macros do not run
  ;; again. An expansion is at the position of its call, if it has none.
  (define (expanded-source x)
    (cond [(and (pair? x) (eq? (car x) 'quote)) x]
          [(and (pair? x) (expansion-at x))
           => (lambda (e)
                (let ([y (expanded-source (car e))])
                  (if (and (pair? y) (sourcemap-of x) (not (sourcemap-of y))) (keep-position x (cons (car y) (cdr y))) y)))]
          [(and (pair? x) (list? x))
           (let ([y (map expanded-source x)]) (if (for-all eq? x y) x (keep-position x y)))]
          [(and (vector? x) (not (mutable-vector? x)))
           (let ([y (vector-map expanded-source x)])
             (if (for-all eq? (vector->list x) (vector->list y)) x (vector->immutable-vector y)))]
          [(jarray? x) (list->jarray (map expanded-source ($->list x)))]
          [(jdict? x) (apply (if (jtable? x) $make-table $make-struct) (map expanded-source (dict-kvs x)))]
          [else x]))
  ;; The global names in the source form x as they are bound where it is lowered, for Janet's
  ;; compiler to resolve when the function is marshalled: ((name . binding) ...), a binding
  ;; being (def . value), (var . ref array) or, in evaluated code, the environment's entry. A
  ;; core name that is not among them is Janet's own.
  (define (source-globals x env)
    (define names (make-eq-hashtable))
    (define acc '())
    (define (binding n) (cell-binding n (assq n env)))
    (define (cell-binding n cell)
      (define own (own-cell cell))
      (let ([v (and form-guard (not (in-process?)) (not (and cell (eq? own cell)))
                    (cond [cell (form-entry n cell)] [(assq n form-entries) => cdr] [else #f]))])
        (cond [v `(if ,v (jentry-binding ,v) ,(and cell (cell-binding n own)))]
              [(not cell) (let ([e (eval-entry n)]) (and (jtable? e) `',e))]
              [(or (hashtable-ref top-locals cell #f) (memq (cdr cell) '(late entry))) #f]
              [(eq? (cdr cell) 'ref) `(cons 'var ,(mangle n))]
              [(hashtable-ref cell-cells cell #f) #f]
              [(or (hashtable-ref const-cells cell #f) (eq? (cdr cell) 'fn))
               `(cons 'def ,(mangle n))]
              [else `(cons 'var ($make-array ,(mangle n)))])))
    (let scan ([x x])
      (cond [(symbol? x)
             (unless (hashtable-ref names x #f)
               (hashtable-set! names x #t)
               (let ([b (binding x)]) (when b (set! acc (cons `(cons ',x ,b) acc)))))]
            [(pair? x) (unless (eq? (car x) 'quote) (scan (car x)) (scan (cdr x)))]
            [(vector? x) (vector-for-each scan x)]
            [(jarray? x) (for-each scan ($->list x))]
            [(jdict? x) (for-each scan (dict-kvs x))]))
    `(list ,@acc))
  ;; The thunk that gives a top-level function's source: (form file globals), or #f for a form
  ;; that has a value janetc cannot write into the program.
  (define (source-thunk x env)
    (let ([src (guard (c [#t #f]) (source-data x env))])
      `(lambda () ,(and src `(list ,src ,(source-name) ,(source-globals (expanded-source x) env))))))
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
  ;; Janet drops a lookup whose value nothing reads, with its error (bytecode.c), so each one is
  ;; (%destr used lookup object key), used a cell that a reference to a name bound from it sets.
  ;; No reference sets that of a lookup in dropped-lookups: what refers to it is dropped too.
  (define (destructure pat expr env)
    (fluid-let ([destr-seen '()])
      (define (lower) (destructure* pat expr env '()))
      ;; The names before an error are bound.
      (if eval-lints
          (with-exception-handler
            (lambda (c) (may-be-unused! (map (lambda (n) (cons n 'var)) (reverse destr-seen))) (raise-continuable c))
            lower)
          (lower))))
  (define destr-seen '())
  ;; The same for names that are assigned, not bound with extend: every value is kept.
  (define (destructure/all pat expr env)
    (let-values ([(binds names) (destructure pat expr env)])
      (for-each (lambda (n) (use-destr! (hashtable-ref destr-names n '())) (hashtable-delete! destr-names n)) names)
      (values binds names)))
  (define (destructure* pat expr env cells)
    (define (part op t k key)
      (let ([cell (list #f)])
        (values (placed `(%destr ,cell ,op ,t ,k))
                (if (memv key (hashtable-ref dropped-lookups pat '())) cells (cons cell cells)))))
    (cond
      [(symbol? pat)
       (unless (null? cells) (hashtable-set! destr-names pat cells))
       (when eval-lints (set! destr-seen (cons pat destr-seen)))
       (values (list (list (mangle pat) expr)) (list pat))]
      ;; A paren tuple destructures like a bracket tuple.
      [(or (vector? pat) (jarray? pat) (list? pat))
       (let ([t (temp "d")])
         (let loop ([ps ($->list pat)] [i 0] [binds (list (list t expr))] [names '()])
           (cond
             [(null? ps) (values (reverse binds) names)]
             [(eq? (car ps) '&)
              (let ([after (cdr ps)])
                (cond [(null? after) (fail "expected symbol following '& in destructuring pattern")]
                      [(pair? (cdr after))
                       (fail "expected a single symbol follow '& in destructuring pattern, found ~a"
                             ($string/format "%q" (vector->immutable-vector (list->vector after))))]
                      [(not (symbol? (car after)))
                       (fail "expected symbol following '& in destructuring pattern, found ~a" ($string/format "%q" (car after)))]))
              (let-values ([(bs ns) (destructure* (cadr ps) (placed `($slice-from ,t ,i)) env cells)])
                (values (append (reverse binds) bs) (append ns names)))]
             [else
              (let*-values ([(e cells) (part '$getindex t i i)] [(bs ns) (destructure* (car ps) e env cells)])
                (loop (cdr ps) (+ i 1) (append (reverse bs) binds) (append ns names)))])))]
      [(jdict? pat)
       (let ([t (temp "d")])
         (let loop ([kv (dict-kvs pat)] [binds (list (list t expr))] [names '()])
           (if (null? kv)
               (values (reverse binds) names)
               (let*-values ([(e cells) (part '$getkey t (lower (car kv) env) (car kv))] [(bs ns) (destructure* (cadr kv) e env cells)])
                 (loop (cddr kv) (append (reverse bs) binds) (append ns names))))))]
      [else (fail "unexpected type in destructuring, got ~a" ($string/format "%v" pat))]))

  ;; Names just destructured -> their %destr cells, until extend binds them; then the cells are
  ;; the env entry's.
  (define destr-names (make-eq-hashtable))
  (define destr-cells (make-weak-eq-hashtable))
  (define (note-destr! binding)
    (let ([cells (hashtable-ref destr-names (car binding) #f)])
      (when cells
        (hashtable-delete! destr-names (car binding))
        (if top-binding? (use-destr! cells) (hashtable-set! destr-cells binding cells)))))
  (define (use-destr! cells) (for-each (lambda (c) (set-car! c #t)) cells))

  ;; ---- break ----------------------------------------------------------------------------
  ;; Lowers via `thunk`, in an escape continuation if its code breaks to it. Whether it does is
  ;; known once it is lowered, since a macro may expand to a break.
  (define break-used? #f)
  ;; True where a break leaves a top-level definition: its name then has no value.
  (define break-nil? #f)
  (define (with-break thunk)
    (let ([b (temp "break")])
      (let-values ([(code used?) (fluid-let ([break-target b] [break-used? #f] [break-nil? #f]) (let ([c (thunk)]) (values c break-used?)))])
        (if used? `(call/1cc (lambda (,b) ,code)) code))))
  ;; The body of a function, lowered with-break. A break there returns, and the calls after it are
  ;; still tail calls, which they cannot be under the escape continuation. So where every break is a
  ;; statement, a branch of an if or the value of a binding, the code after it moves into the
  ;; branches that go on: (begin (if t (b x)) rest) is (if t x rest). Code that several branches go
  ;; on with is a local procedure, (let ([k (%join-fn (v ...) code)]) ... (%jump k x ...))
  ;; (mark-frames). Other breaks (in a call's argument) keep the escape continuation.
  (define (return-breaks code)
    (if (and (pair? code) (eq? (car code) 'call/1cc))
        (let ([b (car (cadr (cadr code)))] [body (caddr (cadr code))])
          (define (has? e) (refers? e (list b)))
          (define (small? e) (or (not (pair? e)) (memq (car e) '(void quote %jump))))
          (define (escapes? e)   ; whether nothing after e runs
            (and (pair? e)
                 (cond [(eq? (car e) b) #t]
                       [(eq? (car e) 'begin) (exists escapes? (cdr e))]
                       [(eq? (car e) 'if) (and (= (length e) 4) (escapes? (caddr e)) (escapes? (cadddr e)))]
                       [(memq (car e) '(%at %at0 %pos)) (escapes? (cadddr e))]
                       [(scope-form? e) (exists escapes? (cddr e))]
                       [else #f])))
          ((call/1cc
             (lambda (give-up)
               ;; e, then what follows: #f when e's value is the function's, (seq . code), or
               ;; (val . k) when k takes the value. at puts the marks around e on a part of it.
               (define (go e next at)
                 (cond [(not (has? e))
                        (cond [(not next) (at e)]
                              [(eq? (car next) 'val) `(%jump ,(cdr next) ,(at e))]
                              [(small? e) (cdr next)]
                              [else `(begin ,(at e) ,(cdr next))])]
                       [(eq? (car e) b) (go (cadr e) #f at)]
                       [(eq? (car e) 'begin)
                        (let loop ([l (cdr e)])
                          (if (null? (cdr l)) (go (car l) next at) (go (car l) (cons 'seq (loop (cdr l))) at)))]
                       [(and (eq? (car e) 'if) (= (length e) 4))
                        (let ([t (cadr e)] [on (lambda (t) `(if ,t ,(caddr e) ,(cadddr e)))])
                          (cond [(and (has? t) (pair? t) (eq? (car t) 'jtruthy))
                                 (let ([v (temp "t")]) (value (cadr t) v (go (on `(jtruthy ,v)) next at) at))]
                                [(has? t) (let ([v (temp "t")]) (value t v (go (on v) next at) at))]
                                [(or (escapes? (caddr e)) (escapes? (cadddr e)) (shareable? next))
                                 `(if ,(at t) ,(go (caddr e) next at) ,(go (cadddr e) next at))]
                                [else (joined next (lambda (next) (go e next at)))]))]
                       [(memq (car e) '(%at %at0 %pos))
                        (go (cadddr e) next (lambda (x) (at `(,(car e) ,(cadr e) ,(caddr e) ,x))))]
                       [(scope-form? e)
                        (let split ([bs (cadr e)] [before '()])
                          (cond [(null? bs)
                                 (if (or (shareable? next) (not (exists (lambda (b) (local-name (car b))) (cadr e))))
                                     `(,(car e) ,(map (lambda (b) (list (car b) (at (cadr b)))) (cadr e)) ,(go `(begin ,@(cddr e)) next at))
                                     (joined next (lambda (next) (go e next at))))]
                                [(not (has? (cadr (car bs)))) (split (cdr bs) (cons (car bs) before))]
                                [(or (eq? (car e) 'let*) (and (eq? (car e) 'let) (null? (cdr (cadr e)))))
                                 `(let* ,(map (lambda (b) (list (car b) (at (cadr b)))) (reverse before))
                                    ,(value (cadr (car bs)) (car (car bs)) (go `(let* ,(cdr bs) ,@(cddr e)) next at) at))]
                                [else (give-up (lambda () code))]))]
                       [else (give-up (lambda () code))]))
               ;; Whether next can be put in several places, and in the scope of other names.
               (define (shareable? next) (or (not next) (eq? (car next) 'val) (small? (cdr next))))
               (define (joined next f)
                 (let ([k (temp "join")]) `(let ([,k (%join-fn () ,(cdr next))]) ,(f (cons 'seq `(%jump ,k))))))
               ;; e's value as v in code.
               (define (value e v code at)
                 (let ([k (temp "join")]) `(let ([,k (%join-fn (,v) ,code)]) ,(go e (cons 'val k) at))))
               (let ([code (go body #f (lambda (x) x))]) (lambda () code))))))
        code))

  ;; ---- functions -------------------------------------------------------------------
  ;; (fn name? [params] body...) with patterns, &opt, & rest, &keys pattern and &named names.
  ;; True while the program's own forms (not the prelude) are lowered by lower-program.
  (define fn-source-marks? #f)
  ;; True while forms that have source positions are lowered: the program's, its macros' bodies and
  ;; those of evaluated code.
  (define pos-marks? #f)
  ;; The source of the functions being lowered, as stack traces name it: #f in the prelude, whose
  ;; frames are not shown, 'none for code compiled without a source name.
  (define (frame-source)
    (and pos-marks?
         (cond [eval-env (if (string? eval-source) eval-source 'none)]
               [(string? (source-name)) (source-name)]
               [else #f])))
  ;; The source of the program's code being lowered.
  (define (source-name) (if (in-eval?) "eval" fn-source-file))
  ;; A top-level function of the program is lowered as (%fn-source f thunk), the thunk giving
  ;; its source (source-thunk); lower-program keeps that as (jfn-source! f thunk) when the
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
            [(and (pair? r) (eq? (car r) 'quote)) #f]
            [(and (pair? r) (expansion-at r)) => (lambda (e) (search (car e)))]   ; as expanded-source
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
            [(or (jarray? r) (jstruct? r) (jtable? r)) (search (form-children r))]
            [else #f])))
  ;; The elements of an array form as a vector, or the keys and values of a dictionary form in
  ;; Janet's order of the keys.
  (define (form-children x)
    (list->vector (if (jarray? x) ($->list x) (sorted-kvs x))))
  ;; debug/stack positions: the latest source position (line . column) of a program form seen
  ;; by lower-list, and the position of the function form being lowered, used by %frame-entry.
  (define last-pos #f)
  (define fn-pos #f)
  (define (form-pos x) (and pos-marks? (sourcemap-of x)))
  ;; lower-fn* with the function form's position bound for its %frame-entry.
  (define (lower-fn/pos form env)
    (fluid-let ([fn-pos (or (form-pos form)
                            (and (pair? last-special-form) (eq? (cdr last-special-form) (cdr form))
                                 (form-pos last-special-form))
                            (and pos-marks? (or cur-map last-pos)))])
      (lower-fn* form env)))
  (define (lower-fn form env)
    (let ([code (unused-fn-scope (lambda () (lower-fn/source form env)))])
      ;; A function made while the program is built may end up in its code (see closure-code).
      (if (and (not free-symbol-hook) (or ct-lowering? (> fn-depth 0)))
          `(%ct-fn ,code ',(if (and defn-self (not (symbol? (cadr form)))) `(fn ,defn-self ,@(cdr form)) form) ,(ct-captures env) ',(ct-scope env))
          code)))
  (define (lower-fn/source form env)
    (cond
      [(and fn-source-marks? (= fn-depth 0) (not ct-lowering?) top-form (sees-top-locals? env)
            (let* ([root `(fn [] ,top-form)] [path (form-path root form)]) (and path (cons root path))))
       => (lambda (r)
            (let ([code (fluid-let ([fn-source-outer (car r)]) (lower-fn/pos form env))])
              `(%fn-src-let %fn-src ,(if (in-process?) (source-thunk (car r) env) (top-source-thunk (car r)))
                 (%fn-source ,code ,(nested-source (cdr r)) ,(captures-getter env code)))))]
      [(and fn-source-marks? (= fn-depth 0) (not ct-lowering?) (or (not free-symbol-hook) eval-sources?))
       (let* ([sform (cond [(and defn-self (not (symbol? (cadr form))))
                            `(fn ,defn-self ,@(cdr form))]
                           [(and (pair? last-special-form) (eq? (cdr last-special-form) (cdr form)))
                            last-special-form]
                           [else form])]
              ;; One a macro made is at the position of its call.
              [sform (if (and cur-map (not (sourcemap-of sform)))
                         ($tuple/setmap (cons (car sform) (cdr sform)) (car cur-map) (cdr cur-map))
                         sform)]
              [code (fluid-let ([fn-source-outer sform]) (lower-fn/pos form env))])
         `(%fn-source-outer %fn-src ,(source-thunk sform env) ,code))]
      [(and fn-source-outer (> fn-depth 0) (not ct-lowering?) (form-path fn-source-outer form))
       => (lambda (path)
            (let ([code (lower-fn/pos form env)])
              `(%fn-source ,code ,(nested-source path) ,(captures-getter env code))))]
      [else (lower-fn/pos form env)]))
  ;; The source-thunk of root, the top-level form being lowered as a function, is a variable that
  ;; the functions of the form share, set before the form (lower-body*).
  (define-record-type top-source (fields var root env renames (mutable made?)))
  (define form-source #f)   ; that of the form, or #f
  (define (top-source-thunk root)
    (unless form-source (set! form-source (make-top-source (embed-var!) root embed-env (hashtable-copy renames #t) #f)))
    `(lambda () (,(top-source-var form-source))))
  ;; Makes its code, once the form is lowered, whose macros are expanded then.
  (define (make-form-source!)
    (when (and form-source (not (top-source-made? form-source)))
      (top-source-made?-set! form-source #t)
      (let ([thunk (fluid-let ([renames (top-source-renames form-source)])
                     (source-thunk (top-source-root form-source) (top-source-env form-source)))])
        (set! embed-code (cons `(%fn-src-set! ,(top-source-var form-source) ,thunk) embed-code)))))
  ;; The source of a function nested in the one %fn-src gives: that one's, with the path to it.
  (define (nested-source path)
    `(lambda () (let ([s (%fn-src)]) (and s (append s '(,path))))))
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
           [params (cond [(not (or named kw-named)) (cadr form)] [(pair? (cddr form)) (caddr form)] [else #f])]
           [body (and params (if (or named kw-named) (cdddr form) (cddr form)))])
      (unless (or (vector? params) (pair? params) (null? params)) (fail "expected function parameters"))
      (check-params (tuple-items params))
      (let loop ([ps (tuple-items params)] [req '()] [opt '()] [mode 'req])
        (define (done rest)
          (build-lambda named (and kw-named (jkw-name (cadr form))) (reverse req) (reverse opt) rest body env))
        (cond
          [(null? ps) (done #f)]
          [(eq? (car ps) '&opt) (loop (cdr ps) req opt 'opt)]
          ;; A bare trailing & accepts and ignores extra arguments.
          [(eq? (car ps) '&) (done (cons 'tuple (if (pair? (cdr ps)) (cadr ps) (jgensym))))]
          [(eq? (car ps) '&keys) (done (cons 'keys (cadr ps)))]
          [(eq? (car ps) '&named) (done (cons 'named (cdr ps)))]
          [(eq? mode 'opt) (loop (cdr ps) req (cons (car ps) opt) mode)]
          [else (loop (cdr ps) (cons (car ps) req) opt mode)]))))

  ;; specials.c janetc_fn: where the & markers of a parameter list may stand.
  (define (check-params ps)
    (let loop ([ps ps] [amp? #f] [opt? #f] [named? #f])
      (unless (null? ps)
        (let ([p (car ps)] [left (length (cdr ps))])
          (define (rest-marker lefts)
            (when (or amp? (not (memv left lefts))) (fail "~a in unexpected location" p))
            (loop (cdr ps) #t opt? #f))
          (cond [named? (unless (symbol? p) (fail "only named arguments can follow &named")) (loop (cdr ps) amp? opt? #t)]
                [(eq? p '&) (rest-marker '(0 1))]
                [(eq? p '&keys) (rest-marker '(1))]
                [(eq? p '&named) (when amp? (fail "&named in unexpected location")) (loop (cdr ps) #t opt? #t)]
                [(eq? p '&opt)
                 (when opt? (fail "only one &opt allowed"))
                 (when (= left 0) (fail "&opt cannot be last item in parameter list"))
                 (loop (cdr ps) amp? #t #f)]
                [else (loop (cdr ps) amp? opt? #f)])))))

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
  ;; kw-name: the name a keyword gives, or #f.
  (define (build-lambda named kw-name req opt rest body env)
    (let* ([self (or named defn-self)]
           ;; What the function prints as: its name, even where a parameter hides it, or its
           ;; keyword name, which binds nothing.
           [label (or kw-name (and self (shown-name (symbol->string self) 0)))]
           ;; Of parameters with the same name, the last is the one bound.
           [params (append req opt)]
           [param-var (lambda (p) (if (and (symbol? p) (not (memq p (cdr (memq p params))))) (mangle p) (temp "p")))]
           [req-vars (let loop ([ps req]) (if (null? ps) '() (let ([v (param-var (car ps))]) (set! params (cdr params)) (cons v (loop (cdr ps))))))]
           ;; &opt without a rest parameter: exact arities (a case-lambda below), so too many
           ;; arguments fail as vm.c does, in every call path. With a rest parameter, the
           ;; optional parameters are taken from the rest list.
           [exact-opt? (and (pair? opt) (not rest))]
           [opt-vars (if exact-opt? (let loop ([ps opt]) (if (null? ps) '() (let ([v (param-var (car ps))]) (set! params (cdr params)) (cons v (loop (cdr ps)))))) '())]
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
             [env (let ([env (const! (extend env names) (length names))]) (fluid-let ([eval-env #f] [prog-lints #f] [eval-lints #f]) (if (and named (not (memq named names))) (const! (extend env (list named) 'fn) 1) env)))]
             [code (fluid-let ([fn-depth (+ fn-depth 1)] [break-target #f] [defn-self #f] [const-pool '()])
                     (return-breaks (with-break (lambda () (lower-block body env)))))]
             ;; trace (corelib.c): a named function reports its calls while it is traced. The
             ;; name must still mean the function itself, not a parameter that shadows it.
             ;; debug/stack: the frame records the parameters and the enclosing locals the body
             ;; refers to (mark-frames uses %frame-entry for debug/stack).
             [code `(%frame-entry ,(and self (not (memq self names)) (mangle self))
                                  ,(and self label)
                                  (lambda () (list ,@(map (lambda (n) `(cons ',n ,(if (cell? env n) `(jcell-ref ,(mangle n)) (mangle n)))) (frame-locals env code))))
                                  ,(and pos (list (car pos) (cdr pos) (and (string? (source-name)) (source-name))))
                                  ,code)]
             [code (if (null? binds) code `(let* ,binds ,code))]
             [traced? (and self (not (memq self names)))]
             [trace (lambda (args) `(%trace-entry ,(mangle self) ,label ,args))]
             ;; With exact &opt arities each clause traces the arguments it was given.
             [code (if (and traced? (not exact-opt?))
                       `(begin ,(trace (if more `(cons* ,@req-vars ,more) `(list ,@req-vars))) ,code)
                       code)]
             ;; marshal: a fresh token per call (%activation), so closures made by one call share
             ;; one funcenv.
             [envs (length (car frame))]
             [envs-nm (and (fx> envs 0) (string->symbol (if label (format "%janet-envs-~a ~a" envs label) (format "%janet-envs-~a" envs))))]
             ;; S, the closure's own binding: the entry test of uncaught-error frames (%tf-fn,
             ;; mark-frames) compares it with the callee a tail call names. A defn's function
             ;; is the letrec* binding of its name; an anonymous one is bound here.
             [self-ok? (and self (not (memq self names)))]
             [S (cond [self-ok? (mangle self)] [envs-nm envs-nm] [label (scheme-name "fn " (string->symbol label))]
                      [else (string->symbol (format "%jself~a" fn-depth))])]
             [fn-name label]
             [fn-src (frame-source)]
             [body-lam (if exact-opt?
                           `(%tf-fn ,fn-name ,fn-src ,S %opt-body (lambda ,(append req-vars opt-vars) (%activation ,act ,code)))
                           `(%tf-fn ,fn-name ,fn-src ,S ,S (lambda ,(if more (append req-vars more) req-vars) (%activation ,act ,code))))]
             ;; [a &opt b c]: a case-lambda whose clauses for fewer arguments call the full one
             ;; with nils (%opt-fn, mark-frames). Chez names it after the binding it is in, as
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

  ;; ---- short-fn ------------------------------------------------------------------------
  ;; boot.janet's short-fn expands every macro of its body first (macex), renaming the symbols
  ;; $, $N and $& it comes to; those it has seen are the parameters. So one that a macro drops
  ;; does not count, one that a macro makes does, and one in quoted data stays as it is.
  ;; expand-short-fn: (short-fn body name?), given its arguments, to (fn name params body).
  ;; Core macros that janetc lowers itself stay in the body, under their core names and without
  ;; a position, with the parts their expansions hold as forms or bindings expanded.
  ;; Raised for what boot.janet's short-fn has an error for, which it then makes itself.
  (define macex? #f)
  (define macex-refused (list 'macex-refused))
  (define (expand-short-fn a env)
    (check-special-arity 'short-fn a)
    (let* ([max-seen -1] [rest? #f] [prefix (symbol->string (jgensym))])
      (define (renamed suffix) (string->symbol (string-append prefix suffix)))
      (define (parameter! i) (set! max-seen (max max-seen i)))
      (define (rename x)
        (let ([str (symbol->string x)])
          (cond [(not (and (fx> (string-length str) 0) (char=? (string-ref str 0) #\$))) x]
                [(string=? str "$") (parameter! 0) (renamed "$0")]
                [(string=? str "$&") (set! rest? #t) (renamed str)]
                [else
                 (let ([i ($scan-number (substring str 1 (string-length str)))])
                   (cond [(not (number? i)) x]
                         [(not (and (integer? i) (<= 0 i 9999))) (raise macex-refused)]
                         [else (parameter! (exact i)) (renamed str)]))])))
      ;; macex1's recur, expand-bindings and qq, on what is not a call.
      (define (walk x)
        (cond [(symbol? x) (rename x)]
              [(pair? x) (walk-form (expand-macros x env))]
              [else (walk-data walk x)]))
      (define (walk-binding x)
        (cond [(symbol? x) (rename x)]
              [(pair? x) (keep-position x (map walk-binding x))]
              [else (walk-data walk-binding x)]))
      (define (walk-quasi x)
        (cond [(and (pair? x) (eq? (car x) 'unquote)) (cons 'unquote (map walk (cdr x)))]
              [(pair? x) (map walk-quasi x)]
              [else (walk-data walk-quasi x)]))
      (define (walk-data f x)
        (cond [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0)) (f (macro-result x))]
              [(vector? x) (bracketed (map f (vector->list x)))]
              [(jarray? x) (list->jarray (map f ($->list x)))]
              [(jdict? x)
               (apply (if (jtable? x) $table $struct)
                      (let loop ([l (dict-kvs x)])
                        (if (null? l) '() (cons* (if (eq? f walk-quasi) (f (car l)) (walk (car l))) (f (cadr l)) (loop (cddr l))))))]
              [else x]))
      (define (bracketed l) (vector->immutable-vector (list->vector l)))
      ;; x: a form whose head names no macro but one janetc lowers.
      (define (walk-form x)
        (cond [(not (pair? x)) (walk x)]
              [(memq (car x) core-specials) (walk-special x)]
              [(and (symbol? (car x)) (special-of (car x) env)
                    (hashtable-ref core-macro-arities (public-name (car x)) #f))
               (check-special-arity (public-name (car x)) (cdr x))
               (walk-macro (public-name (car x)) (cdr x))]
              [else (keep-position x (map walk x))]))
      (define (walk-special x)
        (case (car x)
          [(quote) x]
          [(quasiquote) (keep-position x (cons 'quasiquote (map walk-quasi (cdr x))))]
          [(def var set)
           (if (null? (cdr x))
               x
               (let ([last (car (last-pair x))])
                 (keep-position x `(,(car x) ,(walk-binding (cadr x))
                                    ,@(if (null? (cddr x)) '() (reverse (cdr (reverse (cddr x)))))
                                    ,(walk last)))))]
          [(fn)
           (keep-position x
             (cond [(null? (cdr x)) x]
                   [(and (symbol? (cadr x)) (pair? (cddr x))) `(fn ,(cadr x) ,(caddr x) ,@(map walk (cdddr x)))]
                   [else `(fn ,(cadr x) ,@(map walk (cddr x)))]))]
          [else (keep-position x (cons (car x) (map walk (cdr x))))]))
      (define (walk-macro name a)
        (define (kept . args) (cons (core-sym name) args))
        (define (kept* args) (cons (core-sym name) args))
        (define (update op args) (walk `(set ,(car a) (,(core-sym op) ,(car a) ,@args))))
        (case name
          [(comment) jnil]
          [(->) (walk (thread-form a #f))]
          [(->>) (walk (thread-form a #t))]
          [(short-fn) (expand-short-fn a env)]
          [(++) (update '+ '(1))]
          [(--) (update '- '(1))]
          [(+= -= *= /=) (update (string->symbol (substring (symbol->string name) 0 1)) (cdr a))]
          [(let) (kept* (cons (walk-lets (car a)) (map walk (cdr a))))]
          [(for each eachk eachp) (kept* (cons (walk-binding (car a)) (map walk (cdr a))))]
          [(loop seq generate) (kept* (cons (walk-loop-head (car a)) (map walk (cdr a))))]
          [(try)
           (let ([c (cadr a)])
             (if (and (pair? c) (or (tuple-form? (car c)) (jarray? (car c))))
                 (kept (walk (car a)) `(,(walk-binding (car c)) ,@(map walk (cdr c))))
                 (kept (walk (car a)) c)))]
          [(match)
           (kept* (cons (walk (car a))
                        (let loop ([cs (cdr a)])
                          (cond [(null? cs) '()]
                                [(null? (cdr cs)) (list (walk (car cs)))]
                                [else (cons* (walk-pattern (car cs)) (walk (cadr cs)) (loop (cddr cs)))]))))]
          [(defn defmacro)
           (let loop ([before (list (car a))] [a (cdr a)])
             (if (tuple-form? (car a))
                 (kept* (append (reverse before) (cons (car a) (map walk (cdr a)))))
                 (loop (cons (car a) before) (cdr a))))]
          [(import use) (kept* a)]
          [else (kept* (map walk a))]))
      (define (walk-lets bs)
        (if (tuple-form? bs)
            (bracketed (let loop ([l (tuple-items bs)] [f walk-binding])
                         (if (null? l) '() (cons (f (car l)) (loop (cdr l) (if (eq? f walk) walk-binding walk))))))
            bs))
      ;; loop1: modifiers and [binding verb object]; a range's bounds are a tuple of forms.
      (define (walk-loop-head head)
        (define (forms x) (if (tuple-form? x) (bracketed (map walk (tuple-items x))) (walk x)))
        (if (tuple-form? head)
            (bracketed
              (let loop ([l (tuple-items head)])
                (cond [(or (null? l) (null? (cdr l))) l]
                      [(jkw? (car l))
                       (cons* (car l) (if (string=? (jkw-name (car l)) "let") (walk-lets (cadr l)) (walk (cadr l))) (loop (cddr l)))]
                      [(null? (cddr l)) l]
                      [else
                       (cons* (walk-binding (car l)) (cadr l)
                              (if (and (jkw? (cadr l)) (member (jkw-name (cadr l)) '("range" "range-to" "down" "down-to")))
                                  (forms (caddr l))
                                  (walk (caddr l)))
                              (loop (cdddr l)))])))
            head))
      ;; A match pattern: names are bound by a def, predicates and literals are forms.
      (define (walk-pattern p)
        (define (items l)
          (cond [(or (null? l) (eq? (car l) '$)) l]
                [(eq? (car l) '&) (cons '& (map walk-binding (cdr l)))]
                [else (cons (walk-pattern (car l)) (items (cdr l)))]))
        (cond [(and (pair? p) (pair? (cdr p)))
               (cond [(and (eq? (car p) 'quote) (null? (cddr p))) p]
                     [(and (eq? (car p) '@) (null? (cddr p))) (list '@ (walk (cadr p)))]
                     [else (cons (walk-pattern (car p)) (map walk (cdr p)))])]
              [(vector? p) (bracketed (items (vector->list p)))]
              [(jarray? p) (list->jarray (items ($->list p)))]
              [(or (jtable? p) (jstruct? p)) (walk-data walk-pattern p)]
              [else (walk p)]))
      (define (expansion)
        (define body (fluid-let ([macex? #t]) (walk (car a))))
        `(fn ,(if (and (pair? (cdr a)) (jtruthy (cadr a))) (cadr a) ($kw "short-fn"))
             ,(bracketed (append (map (lambda (i) (renamed (format "$~a" i))) (iota (+ max-seen 1)))
                                 (if rest? (list '& (renamed "$&")) '())))
             ,body))
      (guard (c [(eq? c macex-refused) (call-macro (boot-macro 'short-fn) (cons 'short-fn a))])
        (expansion))))

  ;; ---- modules -------------------------------------------------------------------------
  ;; (import ./path :as name | :prefix "p/") and (use ./path) lower the module's forms in place,
  ;; once, whatever the number of its imports, as Janet's module cache does. They are lowered in
  ;; a scope of their own: its names are those of the core and of its own imports, and its
  ;; top-level names get Scheme names of their own (renames), so they never meet another
  ;; module's or the program's. At its end (the |janetc end module| form) the importer's scope
  ;; returns, with an entry for each public name under the import's prefix.
  ;;
  ;; That holds for an import that is a top-level form itself. Any other one (in a function, a do,
  ;; a when) runs, if at all, with the form it is in, and binds its names in the environment only
  ;; then: they are unknown to that form, and known to the top-level forms after it if it has run
  ;; by the time Janet would compile them. Such a module is lowered on its own, as a jmodule
  ;; (hoist-module!) defined before the program's top-level form, that the import loads once
  ;; ($import-module); so are the modules it imports. Later forms refer to its bindings by
  ;; program-level variables, after a test that the import has run (need-name!).
  ;; file -> the minfo of the module last lowered for it.
  (define imported (make-hashtable string-hash string=?))
  ;; exports: see module-exports, #f while the module's forms are lowered. var: the variable of a
  ;; hoisted module's jmodule, #f for a module lowered in place. ends?: see may-end?.
  (define-record-type minfo (fields file (mutable exports) var ends?))
  ;; While a hoisted module is lowered: a box, set to #t when its code uses the escape %modstop.
  (define hoisting #f)
  ;; The definitions of the modules hoisted out of the program-level form being lowered, reversed.
  (define hoist-code '())
  ;; Those of a program that evaluates code: made as it starts, for its forms that are run from
  ;; their source. A form's code holds that of the forms after it, which add theirs first.
  (define early-code '())
  (define early-place #f)   ; the begin form for them, before the program's first form
  ;; The Scheme names bound at the top level of the module being hoisted.
  (define hoist-names '())
  ;; Those of them whose value the code so far gives to the module's program-level variables.
  (define hoist-set '())
  ;; Code giving those variables the values of the names bound since the last time.
  (define (set-outs)
    (let ([new (filter (lambda (n) (not (memq n hoist-set))) hoist-names)])
      (set! hoist-set (append new hoist-set))
      (map (lambda (n)
             (let ([o (out-name n)])
               (unless (memq o embed-vars) (set! embed-vars (cons o embed-vars)))
               `(set! ,o ,n)))
           new)))
  ;; The Scheme name of a binding of a hoisted module -> the program-level variable that holds
  ;; its value (a var's :ref array) once the module is loaded.
  (define hoisted (make-eq-hashtable))
  (define unhoisted (make-eq-hashtable))   ; the reverse
  (define (out-name n)
    (let ([s (symbol->string n)]) (string->symbol (string-append "$:^" (substring s 2 (string-length s))))))
  ;; Extensions of the scope by the imports nested in the top-level form being lowered, made
  ;; for the form after it (after-imports): procedures env -> env.
  (define pending-imports '())
  ;; Bindings that exist only if an import (or a varfn) has run: env cells, and macro names.
  (define maybe-cells (make-weak-eq-hashtable))
  (define maybe-macros (make-eq-hashtable))
  ;; env cells of kind entry, a name bound already that a nested import may bind again -> #(the
  ;; environment before it, the module's binding).
  (define entry-cells (make-weak-eq-hashtable))
  ;; The variables holding the environment entries of such names in the form being lowered.
  (define form-entries '())
  ;; Errors of hoisted modules, by top-seq: ((seq text . the macro's fiber or #f) ...). See lower-program/report.
  (define module-stops '())
  ;; The scope of the module being lowered, #f for the program: id its Scheme names' word,
  ;; own the names it has defined, private those import does not take, env the Scheme variable
  ;; that holds its environment as the program runs (jmodule-env!).
  (define-record-type mscope (fields id own private env))
  ;; Code giving the environment the names of the scope being lowered are in.
  (define (scope-env) (if module-scope (mscope-env module-scope) #f))
  (define module-scope #f)
  (define module-count 0)
  (define program-own (make-eq-hashtable))
  ;; Scheme names of the top-level bindings lowered so far -> their kind (see extend), const
  ;; for a def.
  (define top-vars (make-eq-hashtable))
  ;; The environment of the prelude, which every module starts from.
  (define base-env #f)
  (define base-macro-table #f)   ; the runtime's (jmacro-table), for macex called by a macro
  (define (init-modules!)
    (set! renames (make-eq-hashtable))
    (set! imported (make-hashtable string-hash string=?))
    (set! module-scope #f) (set! module-count 0) (set! base-env #f)
    (set! modules-touched? #f) (set! modules-touched-yet? #f) (set! exit-set? #f)
    (set! hoisting #f) (set! hoist-code '()) (set! early-code '()) (set! hoist-names '()) (set! hoisted (make-eq-hashtable)) (set! unhoisted (make-eq-hashtable))
    (set! pending-imports '()) (set! maybe-macros (make-eq-hashtable)) (set! form-entries '())
    (init-evalers!)
    (set! program-own (make-eq-hashtable))
    (set! top-vars (make-eq-hashtable)))
  ;; Before a top-level definition binds names (its value already lowered): a module's name, or
  ;; a program's that now means an import's, gets its Scheme name. A name defined again gets one
  ;; of its own (own counts the definitions), so a value that macros keep from the earlier
  ;; definition can still be referred to (value-name).
  (define (declare-top! names)
    (when base-env
      (let ([own (if module-scope (mscope-own module-scope) program-own)])
        (for-each
          (lambda (n)
            (let ([k (hashtable-ref own n 0)] [id (if module-scope (mscope-id module-scope) "main ")])
              (cond [(> k 0) (unless redef? (hashtable-set! renames n (scheme-name (format "~a.~a" k id) n)))]
                    [(or module-scope (hashtable-ref renames n #f)) (hashtable-set! renames n (scheme-name id n))])
              (hashtable-set! own n (+ k 1))))
          names))))
  (define (note-top! env names)
    (for-each (lambda (n)
                (when hoisting (set! hoist-names (cons (mangle n) hoist-names)))
                (hashtable-set! top-vars (mangle n)
                  (cond [(cell? env n) 'cell]
                        [(and (eq? (kind env n) 'var) (hashtable-ref const-cells (assq n env) #f)) 'const]
                        [else (kind env n)])))
              names))
  ;; The public names of the module env ends: a list of (name cell Scheme-name), and its macros,
  ;; a list of (name function).
  (define (module-exports env)
    (let ([seen (make-eq-hashtable)] [private (mscope-private module-scope)])
      (let loop ([e env] [vars '()])
        (cond
          [(or (null? e) (eq? e base-env))
           (let-values ([(ks vs) (hashtable-entries macros)])
             (list vars
                   (list-sort (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b))))
                              (filter values
                                      (map (lambda (k v) (and (not (hashtable-ref private k #f)) (list k v)))
                                           (vector->list ks) (vector->list vs))))))]
          [(or (hashtable-ref seen (caar e) #f) (not (memq (cdr (own-cell (car e))) '(var fn ref late)))) (loop (cdr e) vars)]
          [else (let ([n (caar e)])
                  (hashtable-set! seen n #t)
                  (loop (cdr e) (if (hashtable-ref private n #f) vars
                                    (cons (list n (own-cell (car e)) (mangle n)) vars))))]))))
  ;; Binds a module's exports in the scope being lowered, as boot.janet's merge-module: returns
  ;; the extended env. nested?: for an import that may not have run (see modules above); entries
  ;; for one that may also have bound other values than the module's own, all read from their
  ;; entries then.
  (define (bind-exports exports prefix export? only nested? env)
    (define (known? n) (or (bound? env n) (hashtable-ref macros n #f) (core-name? n)))
    (let ([take (lambda (l) (if only (filter (lambda (x) (memq (car x) only)) l) l))]
          [new-name (lambda (n) (string->symbol (string-append prefix (symbol->string n))))]
          [own (if module-scope (mscope-own module-scope) program-own)])
      (define (scope! new)
        (hashtable-delete! own new)
        (when module-scope
          (if export?
              (hashtable-delete! (mscope-private module-scope) new)
              (hashtable-set! (mscope-private module-scope) new #t))))
      (let ([vars (take (car exports))] [ms (take (cadr exports))])
        (for-each
          (lambda (x)
            (let ([new (new-name (car x))])
              (if (or (and nested? (not (known? new))) (hashtable-ref maybe-macros (cadr x) #f))
                  (hashtable-set! maybe-macros (cadr x) #t))
              (mark-macro! new (cadr x))
              (scope! new)
              (when runtime-macros? (jmacro-register! new (cadr x)))))
          ms)
        (let ([cells (map (lambda (x)
                            (let* ([new (new-name (car x))] [cell (cadr x)] [conflict? (and nested? (or (eq? nested? 'entries) (known? new)))]
                                   [c (cons new (if conflict? 'entry (cdr cell)))])
                              (cond [conflict? (hashtable-set! entry-cells c (vector env (caddr x) #f))]
                                    [nested? (hashtable-set! maybe-cells c #t)])
                              (hashtable-set! renames new (caddr x))
                              (mark-top-defs! (list new))
                              (scope! new)
                              (unless conflict?
                                (for-each (lambda (t) (let ([v (hashtable-ref t cell #f)]) (when v (hashtable-set! t c v))))
                                          (list const-cells const-call-info local-call-info cell-cells deprecated-cells maybe-cells)))
                              c))
                          vars)])
          (append cells env)))))
  ;; A name the form being lowered refers to that some import (or varfn) must have bound: Janet
  ;; finds out when it compiles the form, so a test runs before it.
  (define (need-name! x)
    (unless (in-process?)
      (add-before! `(if (jbound? ,(scope-env) ',x) (void) ,(stop-program (error-report 'janetc (format "unknown symbol ~a" x) #f) #f)))))
  (define (add-before! stmt) (set! embed-code (cons stmt embed-code)))
  (define (need-cell! cell)
    (when (and (hashtable-ref maybe-cells cell #f) (not (in-process?)))
      (hashtable-delete! maybe-cells cell)
      (need-name! (car cell))))
  ;; The variable holding x's environment entry as the form being lowered is compiled in Janet;
  ;; cell is x's, of kind entry. A core name may have none, and gets one of its own.
  (define (entry-var x cell)
    (cond [(assq cell form-entries) => cdr]
          [else
           (let* ([v (embed-var!)] [old (vector-ref (hashtable-ref entry-cells cell #f) 0)])
             (set! form-entries (cons (cons cell v) form-entries))
             (if (or (bound? old x) (core-name? x)) (void) (need-name! x))
             (add-before! `(set! ,v (jentry ,(scope-env) ',x (lambda () ,(if (or (bound? old x) (not (core-name? x))) '(void) (lower-symbol (canon x old) old))))))
             v)]))
  ;; The code for a compile error the running program finds: it prints text and ends, or in a
  ;; hoisted module fails the import. text: a string, or (place . message) of a hoisted module.
  ;; fb: the fiber of the macro that failed, or #f.
  (define (stop-program text fb)
    (cond [hoisting
           (set-box! hoisting #t)
           (let-values ([(sig frames) (if fb (macro-fiber-frames fb) (values #f #f))])
             `(%modstop (make-module-error ,@(if (pair? text) (list (car text) (cdr text)) (list "" text)) ,sig ',frames)))]
          [else `(begin ($eprin ,text) ($os/exit 1))]))
  ;; The text of an error at the current position, as run-context prints it; one in an imported
  ;; module is the error of the import. For a hoisted module it is (place . message). fb is the
  ;; fiber of the macro that failed, or #f.
  (define (error-report who msg fb)
    (define (place f p) (format "~a:~a:~a" (if (string? f) f "<unknown>") (if p (car p) -1) (if p (cdr p) -1)))
    (let ([head (format "~a: ~a error: " (place fn-source-file cur-map) (if (eq? who 'janet-read) "parse" "compile"))]
          [frames (if fb (jfiber-trace fb) "")])
      ;; The thunks of the forms that import the module m or evaluate the form m.
      (define (thunks m)
        (if (and m (not (eq? (vector-ref m 4) 'exit)))
            (let ([up (vector-ref m 1)])
              (string-append
                (if (vector-ref m 4)   ; use makes a tail call of import*, so its thunk is gone
                    ""
                    (format "  in thunk [~a] (tail call)~a\n"
                            (cond [up (vector-ref up 0)] [(null? scope-stack) fn-source-file] [else (list-ref (car (last-pair scope-stack)) 5)])
                            (if (> (vector-ref m 2) 0) (format " on line ~a, column ~a" (vector-ref m 2) (vector-ref m 3)) "")))
                (thunks up)))
            ""))
      (cond
        ;; boot.janet's eval raises the message alone.
        [(in-eval?) (if hoisting msg (string-append "error: " msg "\n" (thunks module-in)))]
        [hoisting (cons head msg)]
        [(or (not module-in) (eq? (vector-ref module-in 4) 'exit)) (string-append head (if fb (format "~a: " (jkw-name ($fiber/status fb))) "") msg "\n" frames)]
        [else (string-append "error: " head msg "\n" frames (thunks module-in))])))
  (define (path-string p) (if (symbol? p) (symbol->string p) p))
  (define (file-dir f) (let ([d (path-parent f)]) (if (string=? d "") "." d)))
  ;; The file an import of path p in the module being lowered (dir: its directory) means by
  ;; Janet's own module/paths, as (file . kind), or #f.
  (define (import-file p dir) (module-file-for (path-string p) (string-append dir "/")))
  (define (definer-names f)
    (if (and (pair? f) (memq (car f) '(def def- var var- defn defn- defmacro defmacro- varfn)) (pair? (cdr f)))
        (let collect ([p (cadr f)])
          (cond [(symbol? p) (list p)]
                [(vector? p) (apply append (map collect (remq '& (vector->list p))))]
                [(and (pair? p) (list? p)) (apply append (map collect (remq '& p)))]
                [(jdict? p) (apply append (map collect (dict-values p)))]
                [else '()]))
        '()))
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
  ;; The forms that stand for an import form f, at top level or (nested?) anywhere else. At top
  ;; level the modules of a use after the first are left in a form for later: the first may load
  ;; them itself.
  (define (load-modules f nested?)
    (let* ([specs (import-specs f)]
           [later (if (or nested? (null? specs) (null? (cdr specs))) '() (list (at-import (cons (car f) (cddr f)))))]
           [specs (if (null? later) specs (list (car specs)))]
           ;; use puts its calls of import* in a do, where the last is a tail call.
           [last (and (eq? (car f) 'use) (null? later) (pair? specs) (car (last-pair specs)))]
           [forms (apply append (map (lambda (spec) (load-module spec (eq? spec last) nested?)) specs))]
           [end (if (null? forms) #f (last-pair forms))])
      (if (and last end (pair? (car end)) (eq? (caar end) (core-sym 'import*)))
          (append (list-head forms (- (length forms) 1)) (list (at-import (list 'do (car end)))))
          (append forms later))))
  ;; Code that stands for the import form being lowered, at its position.
  (define (at-import x) (if cur-map ($tuple/setmap x (car cur-map) (cdr cur-map)) x))
  ;; How an import is resolved is decided here, and only here (README, Modules):
  ;; - static: the file that Janet's own module/paths give as the program is built. Its module is
  ;;   lowered with the program, in place or hoisted, and the import runs that.
  ;; - checked: the same, where the program may have changed the module system before the import
  ;;   runs (touches-modules?). It calls import*, which asks module/find and the loaders, and
  ;;   the :source loader runs the module lowered here if that is the file they give. The
  ;;   module's names are read from their entries, since another one may have been loaded.
  ;; - run-time: anything else, a file not found now, one that is not source, or an import with
  ;;   options of dofile's or a loader. It calls import*, and names under its prefix are
  ;;   looked up as they are used.
  ;; Runtime eval does as Janet: each import is a call of import*.
  (define (import-mode found opts nested?)
    (cond [(not (and found (eq? (cdr found) 'source) (string=? (path-extension (car found)) "janet") (static-options? opts))) 'run-time]
          [(if (or nested? hoisting) modules-touched? modules-touched-yet?) 'checked]
          [else 'static]))
  (define (static-options? opts)
    (or (null? opts)
        (and (jkw? (car opts)) (pair? (cdr opts))
             (case (string->symbol (jkw-name (car opts)))
               [(as) (or (symbol? (cadr opts)) (string? (cadr opts)))]
               [(prefix) (string? (cadr opts))]
               [(only) #t]
               [(export fresh exit) (boolean? (cadr opts))]
               [else #f])
             (static-options? (cddr opts)))))
  ;; Whether any form of the program or its modules may change what module/find finds or how a
  ;; module is loaded, for an import that runs later than its place; and whether one lowered so
  ;; far may.
  (define modules-touched? #f)
  (define modules-touched-yet? #f)
  ;; By its text: it names the module system's tables or the functions that change them, or
  ;; their dynamic bindings. Reading (dyn :syspath) changes nothing.
  (define (touches-modules? x)
    (cond [(symbol? x)
           (memq x '(module/paths module/loaders module/cache module/loading module/add-paths module/add-file-extension module/add-syspath
                     *module-paths* *module-loaders* *module-cache* *module-loading* *module-make-env* *syspath*))]
          [(jkw? x) (member (jkw-name x) '("module-paths" "module-loaders" "module-cache" "module-loading" "module-make-env" "syspath"))]
          [(and (pair? x) (eq? (car x) 'dyn) (pair? (cdr x)) (or (eq? (cadr x) '*syspath*) (and (jkw? (cadr x)) (string=? (jkw-name (cadr x)) "syspath")))) #f]
          [(pair? x) (or (touches-modules? (car x)) (touches-modules? (cdr x)))]
          [(vector? x) (exists touches-modules? (vector->list x))]
          [(jarray? x) (exists touches-modules? ($->list x))]
          [(jdict? x) (exists touches-modules? (dict-kvs x))]
          [else #f]))
  ;; Whether a form names quit or sets :exit, so the forms after it may not run (exit-check).
  (define (sets-exit? x)
    (define (exit? x) (or (eq? x '*exit*) (and (jkw? x) (string=? (jkw-name x) "exit"))))
    (cond [(eq? x 'quit) #t]
          [(pair? x)
           (or (and (memq (car x) '(setdyn put with-dyns)) (let mentions? ([x (cdr x)]) (cond [(pair? x) (or (mentions? (car x)) (mentions? (cdr x)))] [(vector? x) (exists mentions? (vector->list x))] [else (exit? x)])))
               (sets-exit? (car x)) (sets-exit? (cdr x)))]
          [(vector? x) (exists sets-exit? (vector->list x))]
          [else #f]))
  (define exit-set? #f)   ; whether a form of the program or its modules does
  ;; Whether a module may end before its last form, by the text of its forms: one may set :exit,
  ;; or one that is not a function's definition may signal, itself or by a function of the module.
  ;; It is then loaded by its import (hoist-module!), in a fiber of its own.
  (define (may-end? forms)
    (define (function-def? f)
      (and (pair? f) (pair? (cdr f))
           (or (memq (car f) '(defn defn- defmacro defmacro- varfn))
               (and (memq (car f) '(def def- var var-)) (pair? (cddr f)) (let ([v (car (last-pair f))]) (and (pair? v) (eq? (car v) 'fn)))))))
    (define (names? x l)
      (cond [(pair? x) (or (names? (car x) l) (names? (cdr x) l))]
            [(vector? x) (exists (lambda (x) (names? x l)) (vector->list x))]
            [(symbol? x) (memq x l)]
            [else #f]))
    (or (sets-exit? forms)
        (let-values ([(fns others) (partition function-def? forms)])
          (let grow ([signals '(yield signal debug)])
            (let ([new (filter (lambda (n) (not (memq n signals)))
                               (apply append (map definer-names (filter (lambda (f) (names? (cddr f) signals)) fns))))])
              (if (null? new) (and (names? others signals) #t) (grow (append new signals))))))))
  ;; tail?: whether its call of import* is a tail call the form's frame is gone for.
  (define (load-module spec tail? nested?)
    (let* ([path (path-string (car spec))]
           [opts (cdr spec)]
           [found (and (not eval-env) (import-file path current-dir))]
           [file (and found (car found))]
           [mode (import-mode found opts nested?)]
           [opt (lambda (k) (import-opt opts k))]
           [prefix (cond [(opt "as") => (lambda (a) (string-append (path-string a) "/"))]
                         ;; One only known as the program runs could be any.
                         [(opt "prefix") => (lambda (p) (if (string? p) p ""))]
                         ;; the last segment of the path, up to its first dot
                         [else (let* ([n (path-last path)]
                                      [dot (let loop ([i 0]) (cond [(= i (string-length n)) i] [(char=? (string-ref n i) #\.) i] [else (loop (+ i 1))]))])
                                 (string-append (substring n 0 dot) "/"))])]
           [export? (and (opt "export") (jtruthy (opt "export")))]
           [only (cond [(opt "only") => (lambda (o) (cond [(vector? o) (vector->list o)] [(jarray? o) ($->list o)] [else o]))] [else #f])]
           [fresh? (and (opt "fresh") (jtruthy (opt "fresh")))]
           [exit? (and (opt "exit") (jtruthy (opt "exit")))]
           [after! (lambda (extend) (unless ct-lowering? (set! pending-imports (cons extend pending-imports))))]
           ;; Names under the prefix of a module not lowered before are looked up dynamically.
           [runtime-prefix! (lambda ()
                              (define (add!) (set! runtime-prefixes (cons prefix runtime-prefixes)))
                              (cond [free-symbol-hook (void)]
                                    [nested? (after! (lambda (env) (add!) env))]
                                    [else (add!)]))]
           [bind-after! (lambda (m)
                          (when (or (eq? mode 'checked) (minfo-ends? m)) (runtime-prefix!))
                          (after! (lambda (env)
                                    ;; A module still being lowered here cannot have been imported yet.
                                    (if (minfo-exports m)
                                        (bind-exports (minfo-exports m) prefix export? only (if (or (eq? mode 'checked) (minfo-ends? m)) 'entries #t) env)
                                        env))))]
           ;; Loads m's module, if it is not, and makes its entries.
           [import-form (lambda (m) (at-import (list '|janetc import| (or (minfo-var m) (minfo-file m)) prefix (and export? #t) only
                                                         (if (minfo-exports m) (map car (cadr (minfo-exports m))) '())
                                                         (and nested? (char=? (string-ref path 0) #\.) (string? fn-source-file) (cons path fn-source-file))
                                                         (and exit? #t) (and tail? (not nested?)))))]
           [run-import (lambda (path opts) (at-import (import-call path opts)))]
           ;; So that the module system has the module without its file.
           [register! (lambda (m)
                        (when (and (minfo-var m) (minfo-exports m))
                          (set! hoist-code (cons `(jmodule-register! ,(minfo-var m) ',(file-hash file)) hoist-code))))])
      (cond
        [eval-env (list (run-import path opts))]
        [(eq? mode 'run-time)
         (runtime-prefix!)
         (if (and found (eq? (cdr found) 'native))
             ;; A native module is loaded when the import runs (lib/janet/cmod.sls); the marker
             ;; links that library into the program.
             `(,@(if free-symbol-hook '() '((|janetc native module|)))
               ,(run-import (if (path-absolute? file) file (string-append (from-native (current-directory)) "/" file))
                            (cons* ($kw "prefix") prefix opts)))
             (list (run-import path opts)))]
        [(eq? mode 'checked)
         ;; One lowered in place before is lowered again, as the program may load it again; one
         ;; still being lowered is the module that imports itself.
         (let ([m (let ([m (hashtable-ref imported file #f)]) (if (and m (or (minfo-var m) (not (minfo-exports m)))) m (hoist-module! file #f)))])
           (register! m)
           (bind-after! m)
           (list (run-import path opts)))]
        [(or nested? (and (or fresh? (not (hashtable-ref imported file #f))) (or evals-seen? (member file evaling-modules) (may-end? (read-janet-program (jnative file))))))
         (let ([m (or (and (not fresh?) (hashtable-ref imported file #f)) (hoist-module! file fresh?))])
           ;; The import may be run from its source.
           (when ref-vars? (register! m))
           (bind-after! m)
           (list (import-form m)))]
        [(and (not fresh?) (hashtable-ref imported file #f))
         => (lambda (m)
              (cond [(minfo-ends? m) (bind-after! m) (list (import-form m))]
                    [(minfo-exports m)
                     => (lambda (exports) (list (import-form m) (list '|janetc bind module| exports prefix export? only)))]
                    ;; It is still being lowered: its names are not known here.
                    [else (runtime-prefix!) (list (import-form m))]))]
        [hoisting
         (let ([m (hoist-module! file fresh?)])
           (list (import-form m) (list '|janetc bind module| (or (minfo-exports m) (list '() '())) prefix export? only)))]
        [else
          (let ([forms (read-module-forms file)] [p cur-map] [m (make-minfo file #f #f #f)])
            (hashtable-set! imported file m)
            (note-definitions! forms)
            `((|janetc begin module| ,(vector file module-in (if p (car p) 0) (if p (cdr p) 0) (if exit? 'exit tail?)))
              ,@forms
              (|janetc end module| ,(lambda (exports)
                                      (minfo-exports-set! m exports)
                                      (list '|janetc bind module| exports prefix export? only))
                                   #t)))])))
  ;; Lowers a module's forms on their own, as the thunk of a jmodule that the program defines
  ;; before the top-level form being lowered, and returns its minfo. At its end, the thunk puts
  ;; the values of its top-level bindings in variables of the program.
  (define (hoist-module! file fresh?)
    (let* ([var (temp "m")] [forms (read-module-forms file)] [m (make-minfo file #f var (or (may-end? forms) (and (member file evaling-modules) #t)))] [module (vector file #f 0 0 #f)] [code #f])
      (hashtable-set! imported file m)
      (set! embed-vars (cons var embed-vars))
      ;; A macro may run the import too.
      (define-top-level-value var (make-jmodule file fresh? (lambda () (ct-eval code))) ct-env)
      (note-definitions! forms)
      (fluid-let ([fn-depth 0] [break-target #f] [defn-self #f] [ct-lowering? #f] [core-code? #f]
                  [scope-stack '()] [module-in #f] [renames renames] [module-scope module-scope] [macros macros]
                  [top-defs top-defs] [runtime-prefixes runtime-prefixes] [current-dir current-dir] [fn-source-file fn-source-file]
                  [upscope-depth 0] [form-macros '()] [varfns-top '()] [varfns-seen '()] [redef? #f] [form-seq form-seq]
                  [pending-imports '()] [form-entries '()] [ct-dirty '()] [cur-map #f] [block-map #f]
                  [hoisting (box #f)] [hoist-names '()] [hoist-set '()] [evals-yet? #f] [evals-pending? #f] [cur-form #f] [form-guard #f])
        (let* ([table (jmacro-table)]
               [body (lower-body*
                       `((|janetc begin module| ,module) ,@forms
                         (|janetc end module|
                          ,(lambda (exports)
                             (let ([outs (map (lambda (n) (cons n (out-name n))) hoist-names)])
                               (define (out n) (cond [(assq n outs) => cdr] [else n]))
                               (for-each
                                 (lambda (p)
                                   (let ([o (cdr p)])
                                     (hashtable-set! hoisted (car p) o)
                                     (hashtable-set! unhoisted o (car p))
                                     (hashtable-set! top-vars o (hashtable-ref top-vars (car p) #f))
                                     (hashtable-set! ct-pending o #t)))
                                 outs)
                               ;; What is lowered in the module's scope from now on (closure-code) is
                               ;; outside its thunk.
                               (let-values ([(ks vs) (hashtable-entries renames)])
                                 (vector-for-each (lambda (k v) (hashtable-set! renames k (out v))) ks vs))
                               (minfo-exports-set! m (list (map (lambda (x) (list (car x) (cadr x) (out (caddr x)))) (car exports))
                                                           (cadr exports)))
                               '(|janetc set|)))
                          #f))
                       base-env #t)])
          (jmacro-table! table)
          (set! code (if (unbox hoisting) `(call/1cc (lambda (%modstop) ,body)) body))))
      (set! hoist-code
        (cons `(set! ,var (make-jmodule ,file ,(and fresh? #t) (%module-thunk ,module ,code))) hoist-code))
      m))
  ;; The call of import* that boot.janet's import makes.
  (define (import-call path opts)
    (unless (or (not ct-env-building?) (memq (core-sym 'import*) prelude-names)) (want-prelude! 'import*))
    `(,(core-sym 'import*) ,path
              ,@(let loop ([o opts])
                  (cond [(or (null? o) (null? (cdr o))) '()]
                        [(and (jkw? (car o)) (string=? (jkw-name (car o)) "as")) (cons* (car o) (path-string (cadr o)) (loop (cddr o)))]
                        [(and (jkw? (car o)) (string=? (jkw-name (car o)) "only")) (cons* (car o) (list 'quote (cadr o)) (loop (cddr o)))]
                        [else (cons* (car o) (cadr o) (loop (cddr o)))]))))
  ;; The module being lowered, for the thunk frames of a stack trace (lower-program,
  ;; module-thunk): #(file importer line column tail?), its file as Janet names it, the
  ;; importing module's own entry (#f for the program, or in a hoisted module) and the import's
  ;; position. tail? is exit for an import with :exit true, whose errors end the program there.
  ;; The code of a top-level (eval 'form) lowered in place (top-eval-form) is under an entry
  ;; that ends with eval, since it runs in a thunk of its own too.
  (define module-in #f)
  (define (in-eval?) (and module-in (= (vector-length module-in) 6)))
  ;; The scopes around the module being lowered, restored at its end.
  (define scope-stack '())
  (define (lower-module-marker f more env top?)
    (case (car f)
      [(|janetc begin module|)
       (let ([file (vector-ref (cadr f) 0)] [outer (temp "env")] [own (temp "env")])
         (set! scope-stack (cons (list env renames module-scope macros current-dir fn-source-file module-in
                                       (list upscope-depth varfns-top varfns-seen (jmacro-table) top-defs runtime-prefixes evals-yet? form-macros) outer)
                                 scope-stack))
         (set! module-in (cadr f))
         (set! upscope-depth 0) (set! varfns-top '()) (set! varfns-seen '()) (set! evals-yet? #f) (set! form-macros '())
         (jmacro-table! (hashtable-copy (or base-macro-table (jmacro-table)) #t))
         (set! module-count (+ module-count 1))
         (set! renames (make-eq-hashtable))
         (set! module-scope (make-mscope (format "m~a " module-count) (make-eq-hashtable) (make-eq-hashtable) own))
         (set! macros (make-eq-hashtable))
         (set! top-defs (make-eq-hashtable))
         (set! runtime-prefixes '())
         (set! current-dir (file-dir file))
         (set! fn-source-file file)
         `(let* ([,outer ($fiber/getenv ($fiber/current))] [,own (jmodule-env! ,file)])
            ,(lower-body* more (or base-env '()) top?)))]
      [(|janetc end module|)
       (let* ([exports (module-exports env)] [next ((cadr f) exports)] [s (car scope-stack)]
              [file (vector-ref module-in 0)] [own (mscope-env module-scope)])
         (set! scope-stack (cdr scope-stack))
         (set! renames (cadr s)) (set! module-scope (caddr s)) (set! macros (cadddr s))
         (set! current-dir (list-ref s 4)) (set! fn-source-file (list-ref s 5)) (set! module-in (list-ref s 6))
         (apply (lambda (depth top seen table defs prefixes evals? form)
                  (set! evals-yet? evals?) (set! form-macros form)
                  (set! upscope-depth depth) (set! varfns-top top) (set! varfns-seen seen) (jmacro-table! table) (set! top-defs defs) (set! runtime-prefixes prefixes)) (list-ref s 7))
         (if (caddr f)   ; in place
             `(begin (jmodule-loaded! ,file ,own ,(list-ref s 8))
                     ,(let ([b (cdr next)]) `(jimport! ,own ,(cadr b) ,(and (caddr b) #t) ',(cadddr b)))
                     ,(lower-module-marker next more (car s) top?))
             `(begin ,(lower-module-marker next more (car s) top?) ,own)))]
      [(|janetc set|) `(begin ,@(set-outs) (void))]   ; at the end of a hoisted module
      [else   ; (|janetc bind module| exports prefix export? only)
       (lower-body* more (bind-exports (cadr f) (caddr f) (cadddr f) (list-ref f 4) #f env) top?)]))
  ;; Set by (janet cmod) when a program links it: loads a native module's environment.
  (define native-loader #f)
  (define (set-native-loader! f) (set! native-loader f))
  ;; corelib.c janet_core_native: the native module's entries go in env, a new one by default.
  (define ($native . args)
    (let ([n (length args)])
      (unless (<= 1 n 2) ($error ($string "arity mismatch, expected at " (if (= n 0) "least 1" "most 2") ", got " n)))
      (unless (string? (car args)) ($error ($string/format "bad slot #0, expected string, got %v" (car args))))
      (unless (or (= n 1) (jtable? (cadr args))) ($error ($string/format "bad slot #1, expected table, got %v" (cadr args)))))
    (sandbox-assert sb-modules)
    (unless native-loader ($error "native modules can only be loaded in a program that imports one"))
    (let ([t (if (pair? (cdr args)) (cadr args) ($make-table))])
      ($janetc/dict-into t (native-loader (car args)))
      ($put t ($kw "native") (car args))
      t))
  ;; Prefixes of the scope's imports deferred to run time.
  (define runtime-prefixes '())
  (define (runtime-prefixed? x)
    (let ([s (symbol->string x)])
      (exists (lambda (p) (and (< (string-length p) (string-length s)) (string=? p (substring s 0 (string-length p)))))
              runtime-prefixes)))

  ;; ---- definitions made by code the program evaluates --------------------------------
  ;; Janet compiles a top-level form once the forms before it have run, so it sees what an eval in
  ;; one of them defined. Code compiled here is bound to the program's own definitions. The
  ;; two agree unless evaluated code changed the environment, which only a form whose code
  ;; reaches one of evalers can do. After such a form (evals-yet?), each top-level form
  ;; compares, before it runs, the entries of the names it refers to with what it was compiled
  ;; for:
  ;; - a definition of the program's or a module's is kind entry from then on: the form reads the
  ;;   entry's value if that is another one (form-entry);
  ;; - an unknown name is read from its entry, which must be there;
  ;; - for a name that is a macro now, or a core name or a macro that is defined again, the form
  ;;   has other code in Janet. The rest of the program is then run from its source text, by
  ;;   run-context (run-source in the prelude).
  ;; A form that cannot be compiled ahead of time after an eval, for the names it needs may be
  ;; macros that eval defines, is run from its source text alone (dynamic-forms).
  ;; Code that nothing evaluated precedes has none of this.
  (define evals-yet? #f)
  (define evals-seen? #f)      ; whether one came anywhere before, in the program or its modules
  (define evals-found? #f)     ; whether a form that may was found as the program was lowered before
  (define evals-pending? #f)   ; whether the form being lowered may evaluate code
  ;; The Scheme names of the functions that may, builtins and functions that call one of them.
  (define evalers (make-eq-hashtable))
  (define (init-evalers!)
    (set! evals-yet? #f) (set! evals-seen? #f) (set! evals-pending? #f)
    (set! source-texts '())
    (set! dynamic-macros '())
    (set! evalers (make-eq-hashtable))
    (for-each (lambda (n) (hashtable-set! evalers n #t)) '($eval $compile $curenv $fiber/getenv $root-env $setdyn)))
  ;; Whether lowered code may change the environment other than by its own definitions.
  (define (may-eval? e)
    (define dyn-entry? #f)   ; whether it looks up the entry of a symbol, which it could change
    (define puts? #f)
    ;; The key of a dynamic binding, or the name of a varfn, whose effect after-varfns sees.
    (define (harmless? k)
      (cond [(pair? k)
             (or (eq? (car k) '$kw)
                 (and (eq? (car k) 'quote) (symbol? (cadr k)) (or (memq (cadr k) varfns-top) (memq (cadr k) varfns-seen))))]
            [(symbol? k)
             (let* ([s (symbol->string k)] [n (string-length s)])
               (and (> n 4) (char=? (string-ref s (- n 1)) #\*)
                    (exists (lambda (i) (and (memv (string-ref s i) '(#\: #\space)) (char=? (string-ref s (+ i 1)) #\*))) (iota (- n 2)))))]
            [else #f]))
    (define (walk e)
      (cond [(symbol? e) (when (memq e '($put $put-in $table/setproto)) (set! puts? #t)) (hashtable-contains? evalers e)]
            [(not (pair? e)) #f]
            [(eq? (car e) 'quote) #f]
            ;; A function's source form, for disasm and marshal.
            [(eq? (car e) '%fn-source) (walk (cadr e))]
            [(memq (car e) '(%fn-source-outer %fn-src-let)) (walk (cadddr e))]
            [(and (eq? (car e) '%bcall) (memq (cadr e) '($dyn $setdyn)) (pair? (list-ref e 4)))
             (let* ([a (car (list-ref e 4))] [k (cond [(and (symbol? a) (assq a (list-ref e 3))) => cadr] [else a])])
               (if (harmless? k)
                   (walk (cdddr e))
                   (begin (set! dyn-entry? #t) (or (eq? (cadr e) '$setdyn) (walk (cdddr e))))))]
            [else (let ([a (walk (car e))]) (or (walk (cdr e)) a))]))
    (let ([e? (walk e)]) (or e? (and dyn-entry? puts?))))
  (define (function-code? e)
    (and (pair? e) (memq (car e) '(lambda letrec %tf-fn %opt-fn %fn-source %fn-source-outer %fn-src-let %ct-fn))))
  ;; Notes the code e of a top-level form, or of the value of its definition of names (Scheme names).
  (define (note-evals! e names)
    (unless (or (in-process?) (> fn-depth 0))
      (when (and ct-env-building? (not core-code?) (not (function-code? e))) (note-ran! names e))
      (when (may-eval? e)
        (for-each (lambda (n) (hashtable-set! evalers n #t)) names)
        (unless (or core-code? (function-code? e)) (set! evals-pending? #t)))))
  ;; The environment for the forms after one that may evaluate code.
  (define (entries-env env)
    (cond [(or (null? env) (eq? env base-env)) env]
          [else
           (let ([cell (car env)] [rest (entries-env (cdr env))])
             (cons (if (memq (cdr cell) '(var fn ref))
                       (let ([c (cons (car cell) 'entry)])
                         (hashtable-set! entry-cells c (vector env (mangle (car cell)) #t))
                         c)
                       cell)
                   rest))]))
  ;; The cell a definition of the program's had before entries-env, or the cell itself.
  (define (own-cell cell)
    (let ([v (and cell (eq? (cdr cell) 'entry) (hashtable-ref entry-cells cell #f))])
      (if (and v (vector-ref v 2)) (car (vector-ref v 0)) cell)))
  ;; The variable of form-entry for a name evaluated code may have defined, else #f.
  (define (evaluated-entry x env)
    (and form-guard (symbol? x) (not (in-process?))
         (let ([code (lower-symbol (canon x env) env)])
           (cond [(and (pair? code) (eq? (car code) '%form-ref)) (cadr code)]
                 [(and (pair? code) (eq? (car code) '%entry-ref) (not (bound? env (canon x env)))) (cadr code)]
                 [else #f]))))
  ;; What the form being lowered was compiled for (see form-guard): the names it mentions, by what
  ;; they were, the unknown names it needs, further tests, and the bindings of the variables
  ;; that hold the entries.
  (define-record-type guard-record
    (fields env (mutable core) (mutable macros) (mutable others) (mutable needs) (mutable tests) (mutable lets) seen))
  (define form-guard #f)
  (define (guard-names! x)
    (when form-guard
      (let ([g form-guard])
        (let walk ([x x])
          (cond [(symbol? x)
                 (unless (hashtable-contains? (guard-record-seen g) x)
                   (hashtable-set! (guard-record-seen g) x #t)
                   (cond [(or (memq x core-specials) (core-public x)) (void)]
                         [(hashtable-ref macros x #f) (guard-record-macros-set! g (cons x (guard-record-macros g)))]
                         [(or (bound? (guard-record-env g) x) (not (core-name? x))) (guard-record-others-set! g (cons x (guard-record-others g)))]
                         [else (guard-record-core-set! g (cons x (guard-record-core g)))]))]
                [(or (pair? x) (vector? x) (jarray? x) (jdict? x))
                 (unless (hashtable-contains? (guard-record-seen g) x)
                   (hashtable-set! (guard-record-seen g) x #t)
                   (cond [(pair? x) (walk (car x)) (walk (cdr x))]
                         [(vector? x) (vector-for-each walk x)]
                         [(jarray? x) (for-each walk ($->list x))]
                         [else (for-each walk (dict-kvs x))]))])))))
  (define (guard-test! t) (guard-record-tests-set! form-guard (cons t (guard-record-tests form-guard))))
  ;; The variable that holds what an entry has now, for a name of kind entry (cell), or for an
  ;; unknown one (#f): #f where that is the definition the form was compiled for.
  (define (form-entry x cell)
    (cond [(assq (or cell x) form-entries) => cdr]
          [else
           (let* ([v (temp "e")] [n (and cell (vector-ref (hashtable-ref entry-cells cell #f) 1))]
                  [ref? (and n (eq? (hashtable-ref top-vars n #f) 'ref))])
             (set! form-entries (cons (cons (or cell x) v) form-entries))
             ;; setdyn may have removed it.
             (if cell
                 (guard-test! `(jentry-ok? ,(scope-env) ',x ,v ,ref?))
                 (guard-record-needs-set! form-guard (cons x (guard-record-needs form-guard))))
             (guard-record-lets-set! form-guard
               (cons `(,v ,(if cell `(jentry-changed ,(scope-env) ',x ,(if ref? n (top-ref n)) ,ref?) `(jentry ,(scope-env) ',x void)))
                     (guard-record-lets form-guard)))
             ;; What the form uses: the value it has as a constant, or a var's array.
             (when cell
               (let ([u (temp "u")])
                 (hashtable-set! entry-uses v u)
                 (guard-record-lets-set! form-guard
                   (cons `(,u (jentry-use ,v ,(if ref? n (top-ref n)))) (guard-record-lets form-guard)))))
             v)]))
  (define entry-uses (make-weak-eq-hashtable))   ; variables of form-entry -> those
  ;; code, the forms from the one being lowered on, where they may run as compiled. env: the
  ;; code of its scope's environment (scope-env).
  (define (guarded g env code rest)
    ;; One call of few arguments, for the reason run-source-code gives.
    (let ([test `(jform-ok? ,env '(,(guard-record-core g) ,(guard-record-macros g) ,(guard-record-others g) ,(guard-record-needs g))
                            ,@(reverse (guard-record-tests g)))])
      `(let* ,(reverse (guard-record-lets g)) (if ,test ,code ,rest))))
  ;; ---- source text ----
  ;; The text of each file some forms of which may be run from it, with its variable.
  (define source-texts '())
  (define (source-text file)
    (cond [(assoc file source-texts) => cdr]
          [else
           (let ([p (cons (temp "text") (let ([b (call-with-port (open-file-input-port (jnative file)) get-bytevector-all)]) (if (eof-object? b) "" (bv->s b))))])
             (set! source-texts (cons (cons file p) source-texts))
             p)]))
  (define (form-place x)
    (let-values ([(form at) (placed-form x)]) (or at (sourcemap-of form))))
  (define (text-offset text p)
    (let loop ([i 0] [line 1])
      (if (= line (car p)) (+ i (cdr p) -1) (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ line 1) line)))))
  ;; Whether x is a form of the program's or a module's source.
  (define (user-form? x)
    (not (and (pair? x) (symbol? (car x)) (not (memq (car x) '(|janetc at| |janetc in|)))
              (let ([s (symbol->string (car x))]) (and (> (string-length s) 7) (string=? (substring s 0 7) "janetc "))))))
  ;; Code that runs the first of forms, or all to the end of the file, from the source text. It
  ;; is one call without computed arguments: a long program has it for each form, and takes ten
  ;; times as long to compile with a few calls more in each.
  (define (run-source-code forms all?)
    (let* ([t (source-text fn-source-file)] [p (form-place (car forms))]
           [end (if (and (not all?) (pair? (cdr forms)) (user-form? (cadr forms)))
                    (text-offset (cdr t) (form-place (cadr forms)))
                    (string-length (cdr t)))])
      (unless (memq (prelude-name 'run-source) prelude-names) (want-prelude! 'run-source))
      `(jrun-source ,(mangle (prelude-name 'run-source)) ,(car t) ,(scope-env)
         '(,(text-offset (cdr t) p) ,end ,(car p) ,(cdr p) ,fn-source-file ,(not hoisting) ,all?))))
  ;; ---- forms run from their source ----
  ;; (file line . column) of the forms, found as the program was lowered before.
  (define dynamic-forms '())
  (define dynamic-macros '())   ; names such forms define as macros: a form that has one is another
  (define (dynamic-form? x)
    (or (assoc (cons fn-source-file (form-place x)) dynamic-forms)
        (and (pair? dynamic-macros) (exists (lambda (n) (mentions? x n)) dynamic-macros))))
  (define (lower-dynamic forms env)
    (let-values ([(f at) (placed-form (car forms))])
      (let ([code (run-source-code forms #f)])
        (when (and (pair? f) (or (memq (car f) '(defmacro defmacro-)) (macro-definition f)))
          (set! dynamic-macros (cons (cadr f) dynamic-macros)))
        ;; Of the forms after it, those that call the macro it was run for would be found next.
        (let ([p (assoc (cons fn-source-file (or at (sourcemap-of f))) dynamic-forms)])
          (when p (set! dynamic-macros (append (cdr p) dynamic-macros))))
        (set! evals-pending? #t)
        `(begin ,code ,(lower-body* (cdr forms) env #t)))))
  ;; Starts lowering again, with the form being lowered among dynamic-forms.
  (define (want-dynamic!)
    (if (and wanted-k cur-form)
        (wanted-k (make-wanted (cons* 'form cur-form expanding-macros)))
        (error 'janetc "code run at build time cannot compile code")))
  (define wanted-k #f)   ; lower-program/report's escape: a macro may catch what is raised
  (define cur-form #f)   ; (file line . column) of the program's or a module's top-level form being lowered
  ;; The modules in which a form that may evaluate code was found; they are loaded by their
  ;; imports, as one that may end early is (hoist-module!).
  (define evaling-modules '())

  ;; ---- blocks ------------------------------------------------------------------------
  (define (def-form? x) (and (pair? x) (memq (car x) '(def var))))
  ;; A parameter or binding tuple: brackets as in source, or parens (a tuple a macro built with
  ;; `tuple`, or written so), as boot.janet and specials.c take any tuple there.
  (define (tuple-form? x) (or (vector? x) (pair? x) (null? x)))
  (define (tuple-items x) (if (vector? x) (vector->list x) x))
  (define (defn-form? x) (and (pair? x) (eq? (car x) 'defn)))
  ;; (defn name doc? meta? [params] body...) -> (fn [params] body...); the caller binds name.
  (define (defn->fn x)
    (let loop ([rest (cddr x)])
      (cond [(tuple-form? (car rest)) `(fn ,@rest)]
            [else (loop (cdr rest))])))

  ;; Names bound by def/var forms that `x` evaluates in the current scope: x itself, a def's
  ;; value, and the arguments of a call. Janet binds these in the enclosing scope
  ;; (specials.c janetc_def), so `(def a (def b 1))` and `(f (def x 1))` make b and x visible
  ;; afterwards. Forms that open their own scope (do, fn, if, while, ...) are not entered.
  (define (scope-defs x env)
    (cond
      [(not (and (pair? x) (list? x))) '()]
      [(and (memq (car x) '(def var def- var-)) (special-of (car x) env) (pair? (cdr x)) (pair? (cddr x)))
       (append (definer-names (cons 'def (cdr x))) (scope-defs (car (last-pair x)) env))]
      [(or (macro-form? x env) (special-of (canon-head (car x) env) env)) '()]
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
            (let-values ([(binds _) (destructure/all pat v env)] [(code) (lower val env)])
              (when eval-lints
                (let ([attrs (reverse (cdr (reverse (cddr f))))])
                  (unless (attr-set? "shadow" attrs)
                    (shadow-lints! (remp (lambda (e) (and (eq? (cdr e) 'pre) (memq (car e) names))) env) names))
                  (fluid-let ([unused-ok? (attr-set? "unused" attrs)])
                    (may-be-unused! (map (lambda (n) (assq n env)) names)))))
              `(let ([,v ,code])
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
    (if (compiled-entries?)
        (compiled-entries names attrs env)
        (let ([kvs (var-attr-kvs names attrs env)])
          ;; The prelude's definitions are core ones: their entries go where Janet's core env is.
          (map (lambda (n) `(,@(if core-code? '(jput-core-entry!) `(jput-entry! ,(scope-env))) ',(public-name n) ($make-entry ,@kvs ,@(eval-source-map attrs) ,(kw-ref ($kw "value")) ,(mangle n))))
               (entry-names names)))))
  (define (entry-names names)
    (filter (lambda (n) (not (memv #\space (string->list (symbol->string (public-name n)))))) names))
  ;; The same for a def whose value is computed, where that may look bindings up: Janet makes
  ;; the entry as it compiles the def, and the value it then computes is put there. Returns the
  ;; let* bindings that come before the value's, and the entries' code.
  (define (early-entries names attrs env)
    (if (compiled-entries?)
        (values '() (compiled-entries names attrs env))
        (let* ([ns (entry-names names)] [ts (map (lambda (n) (temp "e")) ns)] [kvs (var-attr-kvs names attrs env)])
          (values (map (lambda (n t) `(,t (let ([e ($make-entry ,@kvs ,@(eval-source-map attrs))]) (jput-entry! ,(scope-env) ',(public-name n) e) e))) ns ts)
                  (map (lambda (n t) `($put ,t ,(kw-ref ($kw "value")) ,(mangle n))) ns ts)))))
  ;; Code compiled in this process gets its entries now, in the environment it is compiled in,
  ;; as specials.c defleaf does: a form compiled before this one runs finds them, without a
  ;; value. Under :redef the value is in a ref array, the one of the earlier definition if that
  ;; has one, so code compiled before reads the new value.
  (define (compiled-entries?) (and eval-env (not core-code?) (not ct-lowering?)))
  ;; What put-lowered! put in the environment, as (name entry . the one before), last first.
  (define lowered-entries '())
  (define (put-lowered! name e)
    (set! lowered-entries (cons (cons* name e ($table/rawget eval-env name)) lowered-entries))
    ($put eval-env name e))
  (define (compiled-entries names attrs env)
    (let ([kvs (var-attr-kvs names attrs env)] [redef (jtruthy ($get eval-env ($kw "redef")))])
      (map (lambda (n)
             (let* ([name (public-name n)] [old (jenv-ref eval-env name)]
                    [e (ct-eval `($make-entry ,@kvs ,@(eval-source-map attrs)))])
               (put-lowered! name e)
               (cond [redef
                      (let ([ref (if (and (jtable? old) (jtruthy ($get old ($kw "redef"))) (jarray? ($get old ($kw "ref"))))
                                     ($get old ($kw "ref"))
                                     (let ([r ($array/new 1)]) ($array/push r jnil) r))])
                        ($put e ($kw "redef") #t)
                        ($put e ($kw "ref") ref)
                        `($put ',ref 0 ,(mangle n)))]
                     [else `($put ',e ,(kw-ref ($kw "value")) ,(mangle n))])))
           (entry-names names))))
  ;; Under runtime eval, the :source-map key and value an entry gets (specials.c defleaf).
  (define (eval-source-map . attrs)
    (cond [eval-env (list (kw-ref ($kw "source-map")) `',(source-map-tuple))]
          [(and ref-vars? user-map (not ct-lowering?))
           (list (kw-ref ($kw "source-map"))
                 `',(list (if (string? (source-name)) (source-name) jnil) (car user-map) (cdr user-map)))]
          [else '()]))
  (define (source-map-tuple)
    (list (if (string? eval-source) eval-source jnil) (car eval-map) (cdr eval-map)))
  ;; Code for the keys and values of a definition's attributes (specials.c handleattr).
  (define (var-attr-kvs names attrs env)
    (apply append
                      (map (lambda (a)
                             (cond [(jkw? a) (list (kw-ref a) #t)]
                                   [(string? a) (list (kw-ref ($kw "doc")) a)]
                                   [else (map (lambda (e) (quote-data e env #f)) (dict-kvs a))]))
                           attrs)))
  ;; (defn name & more) attributes, as boot.janet's defn: keywords, structs and the docstring
  ;; in order, then a :doc of the signature "(name arg...)" followed by a blank line and the
  ;; docstring. A symbol parameter is written as is: janetc's internal names (with spaces)
  ;; would not pass %j's check. Under (dyn :debug) evaluated code records its :source-form too.
  (define (defn-attrs d)
    (let loop ([rest (cddr d)]
               [mods '()]
               [doc ""])
      (if (tuple-form? (car rest))
          (append (reverse mods)
                  (list (apply string-append "(" (symbol->string (public-name (cadr d)))
                               (append (map (lambda (p) (string-append " " (if (symbol? p) (symbol->string p) ($string/format "%j" p))))
                                            (tuple-items (car rest)))
                                       (list ")\n\n" doc))))
                  (if (and eval-env (not core-code?) (not ct-lowering?) (jtruthy ($get eval-env ($kw "debug"))))
                      (list ($make-struct ($kw "source-form") d))
                      '()))
          (if (string? (car rest))
              (loop (cdr rest) mods (car rest))
              (loop (cdr rest) (cons (car rest) mods) doc)))))
  (define (with-entries entries body)
    (if (null? entries) body `(begin ,@entries ,body)))
  ;; (setdyn :redef x) at top level (boot.janet *redef*) changes how later top-level defs
  ;; compile, as Janet compiles each top-level form after running the previous ones: the value is
  ;; in a :ref array, which a definition of the name that comes later uses too.
  (define redef? #f)
  (define (redef-setting f env)
    (and (list? f) (= (length f) 3) (eq? (car f) 'setdyn) (not (bound? env 'setdyn))
         (let ([k (cadr f)] [v (caddr f)])
           (and (or (and (jkw? k) (string=? ($string k) "redef")) (and (eq? k '*redef*) (not (bound? env k))))
                (cond [(or (eq? v #t) (and (number? v))) 'on]
                      [(or (eq? v #f) (eq? v 'nil) (eq? v jnil)) 'off]
                      [else #f])))))
  (define (lower-body forms env) (unused-scope (lambda () (lower-block forms env))))
  ;; The same in the scope around it, a function's.
  (define (lower-block forms env)
    (fluid-let ([block-map cur-map] [block-depth macro-depth]) (lower-body* forms env #f)))
  ;; A top-level var under runtime eval (a module loaded by require or import*, dofile,
  ;; eval-string): as Janet's compiler does (specials.c varleaf), its entry @{:ref @[v]} with
  ;; the attributes goes in the environment when the form is compiled, and the var lives in
  ;; that ref array. Later references and sets, in this form or in later ones and in importers
  ;; (whose entries inherit from this one), read and write the array.
  (define (eval-top-var f more env)
    (let* ([pat (cadr f)] [val (car (last-pair f))] [attrs (reverse (cdr (reverse (cddr f))))])
      (with-scope-defs val env
        (lambda (env)
          (let*-values ([(code) (lower val env)] [(binds names) (fluid-let ([top-binding? #t]) (destructure/all pat code env))])
            (let ([refs (map (lambda (n)
                               ;; Under :redef, that of the var it defines again (specials.c varleaf).
                               (let* ([old (if (jtruthy ($get eval-env ($kw "redef"))) (jenv-ref eval-env n) jnil)]
                                      [r (if (jtable? old) ($get old ($kw "ref")) jnil)]
                                      [r (if (and (jarray? r) (not (jtruthy ($get old ($kw "redef"))))) r ($array/push ($array/new 1) jnil))]
                                      [e ($make-entry)])
                                 (for-each (lambda (a)
                                             (cond [(jkw? a) ($put e a #t)]
                                                   [(string? a) ($put e ($kw "doc") a)]
                                                   [else ($janetc/dict-into e a)]))
                                           attrs)
                                 ($put e ($kw "ref") r)
                                 ($put e ($kw "source-map") (source-map-tuple))
                                 (put-lowered! n e)
                                 r))
                             names)]
                  [last (caar binds)])
              `(let* ,binds
                 ,@(map (lambda (n r) `($put ',r 0 ,(mangle n))) names refs)
                 ,(if (null? more) last (lower-body* more env #t)))))))))
  ;; Top-level defs whose value is a quoted constant: name -> the quoted datum.
  (define top-quoted (make-eq-hashtable))
  ;; A top-level (eval 'form) or (eval name), name a top-level def of a quoted constant, runs
  ;; before later forms are compiled in Janet, so what it defines is visible to them. Its form
  ;; is known at compile time, so janetc compiles a definition (a macro and an import included)
  ;; in place as a top-level form; other forms stay runtime evals. A defn so
  ;; evaluated records :source-form under (dyn :debug), as boot.janet's defn does.
  (define (top-eval-form f env top?)
    (and top? (= fn-depth 0) (not free-symbol-hook) (not evals-yet?)
         (pair? f) (eq? (car f) 'eval) (not (bound? env 'eval))
         (pair? (cdr f)) (null? (cddr f))
         (let* ([a (cadr f)]
                [d (cond [(and (pair? a) (eq? (car a) 'quote) (pair? (cdr a)) (null? (cddr a))) (cadr a)]
                         [(and (symbol? a) (bound? env a)) (hashtable-ref top-quoted a #f)]
                         [else #f])])
           (and (pair? d) (memq (car d) '(def def- var var- defn defn- defmacro defmacro- varfn upscope import use))
                (or (special-of (car d) env) (macro-form? d env)) d))))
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
  ;; The value of a definition whose own value nothing uses: a tuple or array literal matched
  ;; with a tuple pattern is not made, so only the elements that have a pattern are evaluated,
  ;; at the place of the definition (specials.c dohead_destructure).
  (define (matched-elements pat val)
    (define (items x) (cond [(jarray? x) ($->list x)] [(vector? x) (vector->list x)] [(tuple-form? x) (tuple-items x)] [else #f]))
    (let ([ps (items pat)] [vs (and (or (vector? val) (jarray? val)) (items val))])
      (if (and ps vs (not (memq '& ps)) (not (exists splice-form? vs)))
          (apply $tuple/brackets (list-head vs (min (length ps) (length vs))))
          val)))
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
  ;; Janet runs each top-level form before it compiles the next, so a compile error stops a
  ;; program whose earlier forms have run. top-seq numbers the program's top-level forms, those
  ;; of its modules included, in order; with stop-at, the one so numbered and those after it
  ;; are replaced by the code stop-code, which reports the error and exits.
  (define top-seq 0)
  (define form-seq 0)   ; the number of the form being lowered, for its errors
  (define stop-at #f)
  (define stop-code #f)
  (define stop-form (list '|janetc stop|))
  (define (count-top! top?) (when (and top? base-env (= fn-depth 0)) (set! top-seq (+ top-seq 1)) (set! form-seq top-seq)))
  ;; Whether the program stops at the top-level form n places after the one counted last.
  (define (stop-here? n top?) (and stop-at top? base-env (= fn-depth 0) (>= (+ top-seq n) stop-at)))
  ;; The entry of module-stops for that form, where a hoisted module has an error.
  (define (module-stop n top?) (and hoisting top? (= fn-depth 0) (assv (+ top-seq n) module-stops)))
  ;; What macros print while the program is lowered: in the ports, that of the form being
  ;; lowered, and in the texts, that of the forms before it.
  (define out #f)
  (define err #f)
  (define out-text "")
  (define err-text "")
  (define (start-output!)
    (set! out (open-output-string)) (set! err (open-output-string))
    (set! out-text "") (set! err-text ""))
  (define (note-output!)
    (define (more text port) (let ([s (get-output-string port)]) (if (string=? s "") text (string-append text s))))
    (set! out-text (more out-text out))
    (set! err-text (more err-text err)))
  ;; top? is true for the forms of the program's top-level scope (Janet's JANET_SCOPE_TOP).
  (define (lower-body* forms env top?)
    (cond
      [(not (and top? (= fn-depth 0) (not (in-process?)))) (lower-body/form forms env top?)]
      [(and (pair? forms) (eq? (car forms) upscope-end))
       (set! upscope-depth (- upscope-depth 1))
       (when (= upscope-depth 0) (set! form-macros '()))
       (lower-body* (cdr forms) env top?)]
      [(and (= upscope-depth 0) (pair? pending-imports))
       (let ([extends (reverse pending-imports)])
         (set! pending-imports '())
         (lower-body* forms (fold-left (lambda (env extend) (extend env)) env extends) top?))]
      [(and (= upscope-depth 0) (or (pair? varfns-top) (pair? varfns-seen))) (after-varfns forms env)]
      [(and (= upscope-depth 0) evals-pending? (pair? forms))
       ;; What a module's forms define when it is loaded is known then (minfo-ends?).
       (when (and module-scope (not (member fn-source-file evaling-modules))) (raise (make-wanted (cons 'module fn-source-file))))
       (unless ref-vars? (raise (make-wanted '(vars))))
       (set! evals-pending? #f)
       (set! evals-yet? #t)
       (set! evals-seen? #t)
       (lower-body* forms (entries-env env) top?)]
      [else
       ;; The form before this one is lowered. The assignments macros made while it was expanded.
       (make-form-source!)
       (ct-replay!)
       (when (= upscope-depth 0) (note-output!))
       ;; The program's variables for values embedded in this form are set before it, and the
       ;; modules it may import defined.
       (let* ([check (if (and (pair? forms) (not (and (pair? (car forms)) (eq? (caar forms) '|janetc begin module|)))) (exit-check env) '())]
              [form? (and (= upscope-depth 0) base-env (pair? forms) (user-form? (car forms)))]
              [guard (and form? evals-yet?
                          (make-guard-record env '() '() '() '() '() '() (make-eq-hashtable)))]
              [lower-form
               (lambda ()
                (fluid-let ([embed-env env] [embed-code '()] [const-pool '()] [form-source #f] [form-entries (if (= upscope-depth 0) '() form-entries)]
                            [cur-form (cond [form? (cons fn-source-file (form-place (car forms)))] [(= upscope-depth 0) #f] [else cur-form])]
                            [form-guard (if (= upscope-depth 0) guard form-guard)])
                  (when guard
                    (let-values ([(f at) (placed-form (car forms))])
                      ;; The name defined is not looked up.
                      (guard-names! (if (and (pair? f) (memq (car f) '(def var defn def- var- defn-)) (pair? (cdr f)) (symbol? (cadr f)))
                                        (cons (car f) (cddr f))
                                        f))))
                  (let* ([scope (scope-env)]
                         [dynamic? (and form? (dynamic-form? (car forms)))]
                         [rest (and guard (not dynamic?) (run-source-code forms #t))]
                         [code (if dynamic? (lower-dynamic forms env) (lower-body/form forms env top?))])
                    (when (or (null? forms) (null? (cdr forms))) (ct-replay!))
                    (make-form-source!)
                    (let* ([before (append (cond [hoisting '()]
                                                 [ref-vars? (set! early-code (append (reverse hoist-code) early-code)) '()]
                                                 [else (reverse hoist-code)])
                                           (reverse embed-code))]
                           [code (if (null? before) code `(begin ,@before ,code))]
                           [code (if rest (guarded guard scope code rest) code)])
                      (if (null? check) code `(begin ,@check ,code))))))])
         (if hoisting (lower-form) (fluid-let ([hoist-code '()]) (lower-form))))]))
  ;; Code before a top-level form that ends the program or the module if a form before it asked
  ;; to with quit or the :exit binding, as run-context does: a hoisted module may be asked by
  ;; its loader too (load-jmodule). A program's main runs if it is defined by then.
  (define (exit-check env)
    (cond [(or core-code? (not base-env) (> upscope-depth 0)) '()]
          [hoisting
           (set-box! hoisting #t)
           `(,@(set-outs)
             (if (jexit? ,(scope-env)) (%modstop (jexit-value ,(scope-env))) (void)))]
          ;; A module of the program's own forms does not end early (load-module).
          [(and exit-set? (not module-scope))
           `((if (jexit? #f) (begin ,(lower '(|janetc run main|) env) (jend-program!)) (void)))]
          [else '()]))
  ;; A top-level upscope is one form: what varfn makes in it is visible only after it. This
  ;; ends its spliced body.
  (define (at-block x) (if (and cur-map (not (sourcemap-of x))) (list '|janetc in| cur-map x) x))
  (define upscope-end (list '|janetc end upscope|))
  (define upscope-depth 0)
  ;; The forms after one that ran varfn. Janet compiles them with the environment that form
  ;; left: a name varfn made is a var, living in its entry's :ref array, while one already
  ;; defined as a constant (a def, a core function) still is. For a varfn that was not itself
  ;; the top-level form, whether it ran is known only as the program runs (kind late).
  (define (after-varfns forms env)
    (define (free? n) (not (or (bound? env n) (hashtable-ref macros n #f) (core-name? n))))
    (define (own n) (own-cell (assq n env)))
    (define (var? n) (and (own n) (memq (cdr (own n)) '(var late)) (not (hashtable-ref const-cells (own n) #f))))
    (let ([new (filter (lambda (n) (or (free? n) (var? n))) varfns-top)]
          [late (filter free? varfns-seen)]
          [seen (append varfns-top varfns-seen)])
      (declare-top! (append new late))
      (mark-top-defs! (append new late))
      (set! varfns-top '())
      (set! varfns-seen '())
      (let ([env (extend (extend env late 'late) new 'ref)])
        (note-top! env new)
        (for-each (lambda (n) (hashtable-set! maybe-cells (assq n env) #t)) late)
        (for-each (lambda (n) (when (memq (cdr (or (own-cell (assq n env)) '(#f . #f))) '(ref late)) (ct-varfn! n (hashtable-ref varfn-forms n #f) env))) seen)
        (if (null? new)
            (lower-body* forms env #t)
            `(let ,(map (lambda (n) `(,(mangle n) (jvar-ref ,(scope-env) ',n))) new)
               ,(lower-body* forms env #t))))))
  (define (lower-body/form forms env top?)
    (cond
      [(null? forms) '(void)]
      [else
       (let-values ([(form0 at) (placed-form (car forms))])
        (when (and top? base-env (not modules-touched-yet?) (touches-modules? form0)) (set! modules-touched-yet? #t))
        (fluid-let ([cur-map (or (map-pos form0) at block-map)] [macro-depth block-depth])
        (let* ([f (begin (count-top! top?)
                         (if (or (stop-here? 0 top?) (module-stop 0 top?)) stop-form (expand-top form0 env top?)))]
               [more (if (eq? f stop-form) '() (cdr forms))])
         ;; A macro's function is compiled as defn's (boot.janet defmacro).
         (when (and top? (= fn-depth 0) (= upscope-depth 0) (not (defn-form? f)))
           (note-dropped! (if (and (pair? f) (eq? (car f) 'defmacro)) (keep-position f (cons 'defn (cdr f))) f) env))
         (set! cur-map (or (map-pos f) cur-map))
         (unless (eq? f form0) (enter-expansion!))
         (fluid-let ([eval-map (if eval-env (or (sourcemap-of f) (sourcemap-of form0) eval-body-map) eval-map)]
                     [user-map (if (and ref-vars? top? (= fn-depth 0) (not eval-env))
                                   (or (sourcemap-of form0) (sourcemap-of f) user-map)
                                   user-map)]
                     [top-form (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?)) f top-form)]
                     [top-token (if (and top? (= fn-depth 0) fn-source-marks? (not ct-lowering?))
                                    (begin (set! top-counter (+ top-counter 1))
                                           (string->symbol (format "%top~a" top-counter)))
                                    top-token)])
          (when (and (pair? f) (memq (car f) '(def var defn defmacro)) (list? f))
            (check-special-arity (car f) (cdr f))
            (when (memq (car f) '(defn defmacro)) (check-defn-attrs f))
            (unless (or core-code? (and top? (= fn-depth 0))) (inner-macro-lint! f)))
          (cond
            [(eq? f stop-form) (cond [(module-stop 0 top?) => (lambda (p) (stop-program (cadr p) (cddr p)))] [else stop-code])]
            [(and (pair? f) (eq? (car f) '|janetc parse error|))
             (set! cur-map (cons (cadr f) (caddr f)))
             (error 'janet-read (cadddr f))]
            [(and top? (= fn-depth 0) (macro-definition f))
             => (lambda (d) (lower-body/form (cons d more) env top?))]
            [(top-eval-form f env top?)
             => (lambda (d)
                  (lower-body* `((|janetc begin eval| ,(or cur-map '(0 . 0)))
                                 ,d
                                 ,@(if (and (defn-form? d) (symbol? (cadr d)))
                                       `((if (dyn ,($kw "debug")) (put (dyn ',(cadr d)) ,($kw "source-form") ',d)))
                                       '())
                                 (|janetc end eval|)
                                 ,@more)
                               env top?))]
            [(and (pair? f) (memq (car f) '(|janetc begin eval| |janetc end eval|)))
             (if (eq? (car f) '|janetc begin eval|)
                 (begin (set! module-in (vector "eval" module-in (car (cadr f)) (cdr (cadr f)) #f 'eval))
                        (set! user-map '(-1 . -1)))
                 (begin (set! module-in (vector-ref module-in 1)) (set! user-map #f)))
             (lower-body* more env top?)]
            [(and (def-form? f) (eq? (car f) 'var) eval-env top? (= fn-depth 0))
             (eval-top-var f more env)]
            [(def-form? f)
             ;; (def pattern doc/meta... value): the value is always the last element.
             (let ([pat (cadr f)] [attrs (reverse (cdr (reverse (cddr f))))]
                   [val (let ([val (car (last-pair f))])
                          (if (or (null? more) (and top? (= fn-depth 0))) val (matched-elements (cadr f) val)))])
               (when (and top? (= fn-depth 0) (symbol? pat))
                 (if (and (eq? (car f) 'def) (pair? val) (eq? (car val) 'quote) (pair? (cdr val)) (null? (cddr val)))
                     (hashtable-set! top-quoted pat (cadr val))
                     (hashtable-delete! top-quoted pat)))
               (with-scope-defs val env
                 (lambda (env)
                   (let-values ([(binds names) (let ([code (if (and top? (= fn-depth 0))
                                                             (with-break (lambda () (set! break-nil? #t) (const-def-code f pat val env top?)))
                                                             (const-def-code f pat val env top?))])
                                                 (when (and top? (= fn-depth 0)) (declare-top! (definer-names f)))
                                                 (let-values ([(binds names) (fluid-let ([top-binding? (and top? (= fn-depth 0))]) (destructure pat code env))])
                                                   (values (if (and top? (= fn-depth 0)) (map (lambda (b) (list (car b) (in-module (cadr b)))) binds) binds) names)))])
                     (when (= fn-depth 0)
                       (if (symbol? pat)
                           (ct-define! (list pat) (list (cadar binds)) #f)
                           ;; A macro that reads one of these has its form run from the source.
                           (when (and top? ct-env-building? (not core-code?))
                             (ct-define! names (map (lambda (n) '(void)) names) #f)
                             (for-each (lambda (n) (hashtable-set! unknown-names (mangle n) #t)) names))))
                     (when top? (note-evals! (cadar binds) (map mangle names)))
                     (if (and (or redef? (and (eq? (car f) 'var) (ref-var-names? names))) top? (= fn-depth 0) (not eval-env) (not ct-lowering?)
                              (for-all (lambda (n) (not (memv #\space (string->list (symbol->string n))))) names))
                         (let* ([env2 (fluid-let ([top-binding? #t] [shadow-ok? #t]) (extend env names 'ref))]
                               [env2 (if (eq? (car f) 'def) (const! env2 (length names)) env2)]
                               [last (caar binds)])
                           (define t (temp "v"))
                           `(let* ,(if (null? more) (append binds `((,t ,last))) binds)
                              (let* ,(let ([kvs (append (var-attr-kvs names attrs env) (eval-source-map attrs))])
                                       (note-top! env2 names)
                                       (mark-top-defs! names)
                                       (map (lambda (n) `(,(mangle n) (,(cond [(not redef?) 'jvar-entry!] [(eq? (car f) 'def) 'jredef-entry!] [else 'jredef-var-entry!]) ,(scope-env) ',n ,(mangle n) ,@kvs))) names))
                                ,(if (null? more) t (lower-body* more env2 top?)))))
                     (let* ([env2 (fluid-let ([top-binding? (and top? (= fn-depth 0))] [shadow-ok? (or (attr-set? "shadow" attrs) (and top? (= fn-depth 0) (eq? (car f) 'var)))]
                                              [unused-ok? (attr-set? "unused" attrs)])
                                    (extend env names))]
                            [env2 (if (eq? (car f) 'def) (const! env2 (length names)) env2)]
                            [_ (when (and (eq? (car f) 'def) (symbol? pat))
                                 (if (and top? (= fn-depth 0))
                                     (unless redef? (note-const-def! env2 pat val))
                                     (note-local-fn! env2 pat val)))]
                            [early? (and top? (eq? (car f) 'def) (or ref-vars? eval-env)
                                         (not (or (symbol? val) (number? val) (string? val) (jkw? val) (and (pair? val) (memq (car val) '(fn quote))))))]
                            [entries (if (and top? (eq? (car f) 'def) (not early?))
                                         (binding-entries names attrs env2)
                                         '())]
                            [last (caar binds)]   ; the value itself, whatever the pattern
                            [cells? (and (eq? (car f) 'var) (pair? more) (interp-cells?)
                                         (not (and top? (= fn-depth 0) ref-vars?)))]
                            [_ (when cells? (cell! env2 (length names)))]
                            [_ (when (and top? (= fn-depth 0))
                                 (note-top! env2 names)
                                 (mark-top-defs! names)
                                 (note-deprecated! env2 names attrs))]
                            [binds (if cells? (append binds (map (lambda (n) `(,(mangle n) (jcell ,(mangle n)))) names)) binds)])
                       (let*-values ([(first entries) (if early? (early-entries names attrs env2) (values '() entries))] [(binds) (append first binds)])
                       `(let* ,binds ,(if (null? more)
                                          (if (null? entries) last `(begin ,@entries ,last))
                                          (with-entries entries (lower-body* more env2 top?)))))))))))]
            ;; (upscope body...) is a block whose definitions stay visible after it.
            [(and (pair? f) (eq? (car f) 'upscope) (not (bound? env 'upscope)))
             (let ([mark? (and top? (= fn-depth 0) (not (in-process?)))])
               (when mark? (set! upscope-depth (+ upscope-depth 1)))
               (lower-body* (append (if (null? (cdr f)) (list jnil) (map at-block (cdr f))) (if mark? (list upscope-end) '()) more) env top?))]
            ;; Under (dyn :redef) a function may be assigned like any other definition: defn is the
            ;; def boot.janet makes of it.
            [(and (defn-form? f) redef? top? (= fn-depth 0))
             (lower-body/form (cons (keep-position f `(def ,(cadr f) ,@(defn-attrs f) (fn ,(cadr f) ,@(cdr (defn->fn f))))) more) env top?)]
            [(defn-form? f)
             (let loop ([fs (list f)] [more more] [ps (list cur-map)])
               (let-values ([(nxt pos) (if (and (pair? more) (not (eq? (car more) upscope-end)) (not (stop-here? 1 top?)) (not (module-stop 1 top?)))
                                           (let-values ([(form at) (placed-form (car more))])
                                             (fluid-let ([varfns-seen '()] [cur-map (or (map-pos form) at block-map)])
                                               (let ([d ;; A call of a function of this run is not a macro call.
                                                         (if (and (pair? form) (memq (car form) (map cadr fs)))
                                                             form
                                                             (expand-macros form env))])
                                                 (values d (or (map-pos d) cur-map)))))
                                           (values #f #f))])
                 ;; A name defined again ends the run: the redefinition shadows from there on.
                 ;; So does a name that is bound already, or that Janet's core has: until its
                 ;; definition the name means the earlier one.
                 (if (and nxt (defn-form? nxt) (not (memq (cadr nxt) (map cadr fs)))
                          (or core-code? (not (or (bound? env (cadr nxt)) (core-name? (cadr nxt)))))
                          (not (and evals-yet? top? (= fn-depth 0)))   ; each has its own tests (form-guard)
                          (not (and top? (= fn-depth 0) (macro-definition nxt))))
                     (begin
                       (count-top! top?)
                       (loop (cons nxt fs) (cdr more) (cons pos ps)))
                     (let* ([fs (reverse fs)] [names (map cadr fs)] [ps (reverse ps)]
                            [_ (when (and top? (= fn-depth 0)) (declare-top! names))]
                            ;; Each function's environment, which has the functions before it and
                            ;; itself (in the prelude, all), and the last one's.
                            [envs (fluid-let ([top-binding? (and top? (= fn-depth 0))])
                                    (let loop ([env env] [fs fs] [ps ps])
                                      (if (null? fs) '()
                                          (let ([env (fluid-let ([cur-map (car ps)] [defer-binding-lints? #t])
                                                       (const! (extend env (list (cadar fs)) 'fn) 1))])
                                            (cons env (loop env (cdr fs) (cdr ps)))))))]
                            [env2 (car (last-pair envs))]
                            [_ (unless (and top? (= fn-depth 0) redef?)
                                 (for-each (lambda (d) ((if (and top? (= fn-depth 0)) note-const-def! note-local-fn!)
                                                        env2 (cadr d) (let ([fn (defn->fn d)]) `(fn ,(cadr d) ,@(cdr fn))))) fs))]
                            [lams (map (lambda (d p outer env)
                                         (when (and top? (= fn-depth 0) (= upscope-depth 0)) (note-dropped! d env))
                                         (fluid-let ([defn-self (cadr d)] [cur-map p])
                                           (unless (eq? d f) (check-defn-attrs d) (unless (and top? (= fn-depth 0)) (inner-macro-lint! d)))
                                           (let ([lam (lower-fn (defn->fn d) (if core-code? env2 env))])
                                             (fluid-let ([top-binding? (and top? (= fn-depth 0))]
                                                         [shadow-ok? (attr-set? "shadow" (defn-attrs d))]
                                                         [unused-ok? (attr-set? "unused" (defn-attrs d))])
                                               (binding-lints! outer (list (car env))))
                                             lam)))
                                       fs ps (cons env (list-head envs (- (length envs) 1))) envs)]
                            [_ (when (and top? (= fn-depth 0))
                                 (mark-top-defs! names)
                                 ;; The prelude's functions call later ones too.
                                 (let again ([n (hashtable-size evalers)])
                                   (for-each (lambda (n l) (note-evals! l (list (mangle n)))) names lams)
                                   (when (and core-code? (> (hashtable-size evalers) n)) (again (hashtable-size evalers)))))]
                            [entries (if top? (apply append (map (lambda (d p)
                                                                   (fluid-let ([user-map (and user-map (or p user-map))] [eval-map (or p eval-map)])
                                                                     (binding-entries (list (cadr d)) (defn-attrs d) env2)))
                                                                 fs ps)) '())])
                       (when (= fn-depth 0)
                         (when top?
                           (note-top! env2 names)
                           (for-each (lambda (d) (note-deprecated! env2 (list (cadr d)) (defn-attrs d))) fs))
                         (ct-define! names lams #t))
                       `(letrec* ,(map (lambda (n l) (list (mangle n) l)) names lams)
                          ,(with-entries entries
                             (if (null? more) (mangle (car (last-pair names))) (lower-body* more env2 top?))))))))]
            ;; Below the top scope, a macro's definition is a function's.
            [(and (pair? f) (eq? (car f) 'defmacro) (not core-code?) (not (and top? (= fn-depth 0))))
             (lower-body/form (cons (keep-position f (cons 'defn (cdr f))) more) env top?)]
            [(and (pair? f) (eq? (car f) 'defmacro))
             (let* ([checked? (not (attr-set? "shadow" (defn-attrs f)))]
                    [shadows? (and prog-lints checked? (shadows-macro? env (cadr f)))])
               (define-macro! (cadr f) `(fn ,(cadr f) ,@(cdr (defn->fn f))) env)
               (when (or (> upscope-depth 0) (and eval-env (not core-code?))) (set! form-macros (cons (cadr f) form-macros)))
               (when shadows? (lint! "normal" (format "binding ~a is shadowing a macro" (cadr f))))
               (when (and eval-lints checked?) (fluid-let ([top-binding? #t]) (shadow-lints! env (list (cadr f))))))
             ;; With macex or runtime eval in the program, its macros also exist at run time, in
             ;; their environment entries; the core ones are boot.janet's (jboot-macros!).
             ;; A macro body that only works at compile time is left out. The function is named after
             ;; the macro, as defmacro's (fn name ...), for arity errors.
             (let* ([code (and (or runtime-macros? ref-vars?) fn-source-marks? (not eval-env) (not ct-lowering?) (= fn-depth 0)
                               (guard (c [#t #f])
                                 (cons (lower `(fn ,(cadr f) ,@(cdr (defn->fn f))) env)
                                       (append (var-attr-kvs (list (cadr f)) (defn-attrs f) env) (eval-source-map)))))]
                    [reg (and code `(jmacro-entry! ,(scope-env) ',(cadr f) ,@code))]
                    [rest (lower-body* more env top?)])
               ;; Under eval, a top-level macro also gets its environment entry, as Janet's
               ;; defmacro, so dyn and macex in later evaluated code see it: made now, as
               ;; compiled-entries makes them, without a value until the form runs.
               (let* ([ent (and eval-env top? (= fn-depth 0)
                                (guard (c [#t #f])
                                  ;; Its lints were made as define-macro! lowered it.
                                  (let ([code (fluid-let ([eval-lints #f]) (lower `(fn ,(cadr f) ,@(cdr (defn->fn f))) env))]
                                        [t (ct-eval `($make-entry ,(kw-ref ($kw "macro")) #t ,@(var-attr-kvs (list (cadr f)) (defn-attrs f) env) ,@(eval-source-map)))])
                                    (put-lowered! (cadr f) t)
                                    ;; The form's own value is the macro's function.
                                    `(let ([f ,code]) ($put ',t ',($kw "value") f) f))))]
                      [pre (filter values (list reg ent))])
                 (cond [(null? pre) rest]
                       [(and ent (null? more)) `(begin ,@pre)]
                       [else `(begin ,@pre ,rest)])))]
            [(and (pair? f) (memq (car f) '(import use)))
             (if (and top? (= fn-depth 0) (= upscope-depth 0))
                 (lower-body* (append (load-modules f #f) more) env top?)
                 (let ([e (let ([fs (load-modules f #t)]) (lower (if (and (pair? fs) (null? (cdr fs))) (car fs) (cons 'do fs)) env))])
                   (if (null? more) e `(begin ,e ,(lower-body* more env top?)))))]
            [(and (pair? f) (memq (car f) '(|janetc begin module| |janetc end module| |janetc bind module|)))
             (lower-module-marker f more env top?)]
            [(null? more) (with-scope-defs f env (lambda (env) (lower-top f env top?)))]
            [(and top? (redef-setting f env))
             => (lambda (v) (let ([e (lower f env)])
                              (set! redef? (eq? v 'on))
                              `(begin ,e ,(lower-body* more env top?))))]
            [else (with-scope-defs f env
                    (lambda (env)
                      (let* ([e (if (dropped? f env) '(void) (lower-top f env top?))]
                             ;; An import of this kind binds names under its prefix only (load-module).
                             [_ (when (and top? (not (eq? (car (if (pair? f) f '(#f))) (core-sym 'import*)))) (note-evals! e '()))]
                             [rest (lower-body* more env top?)])
                        (if (and (pair? rest) (eq? (car rest) 'begin))
                            `(begin ,e ,@(cdr rest))
                            `(begin ,e ,rest)))))])))))]))
  ;; A form of a block that has no position is under the block's, unless it is written as
  ;; (tag position form): a form of an upscope is under the upscope's (tag |janetc in|), and a
  ;; program's form that does not record where it stands is at its place (|janetc at|,
  ;; read-janet-program). Returns the form and the position, or #f.
  (define (placed-form x)
    (cond [(and (pair? x) (memq (car x) '(|janetc at| |janetc in|)))
           (when (eq? (car x) '|janetc at|) (hashtable-set! reader-places (cadr x) #t))
           (values (caddr x) (cadr x))]
          [else (values x #f)]))

  ;; specials.c check_metadata_lint, for a definition f below the top scope.
  (define (inner-macro-lint! f)
    (when (or (eq? (car f) 'defmacro)
              (exists (lambda (a) (or (and (jkw? a) (string=? (jkw-name a) "macro")) (and (jstruct? a) (jtruthy ($get a ($kw "macro"))))))
                      (cddr (reverse (cdr (reverse f))))))
      (lint! "normal" "macro tag is ignored in inner scopes")))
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
  ;; Where the program has dofile or names propagate, a form also ends where a fiber that is dead
  ;; is propagated (jform-end!), as the form's fiber does in Janet.
  (define form-ends? #f)
  (define (form-end e)
    (if (and (not (in-process?)) (not eval-env) (not hoisting) (not core-code?) (pair? e) form-ends?)
        `(%form-end ,e)
        e))
  (define (lower-top f0 env top?)
    (let* ([f (let expand ([f f0])
                (cond [(and (pair? f) (memq (car f) '(-> ->>)) (special-of (car f) env) (pair? (cdr f)) (pair? (cddr f)))
                       (expand (expand-macros (thread-form (cdr f) (eq? (car f) '->>)) env))]
                      [else f]))]
           ;; A break that is in no loop ends the form.
           [e (if (and top? (= fn-depth 0)) (form-end (with-break (lambda () (lower f0 env)))) (lower f0 env))])
      (if (and top? (= fn-depth 0) pos-marks? (pair? f) (not (def-form? f)) (not (defn-form? f))
               (not (and (not (eq? (car f) 'apply)) (or (memq (car f) '(|janetc call| |janetc import|)) (not (special-of (car f) env))))))
          (in-module `(%top-tail ,e))
          (if (and top? (= fn-depth 0)) (in-module e) e))))
  ;; Marks the code of a top-level form (%form), a module's with the module, whose thunk it is in
  ;; (mark-frames).
  (define (in-module e)
    (if (and pos-marks? (not ct-lowering?) (not eval-env) (pair? e))
        (let ([e `(%form ,e)]) (if module-in `(%in-module ,module-in ,e) e))
        e))

  ;; ---- expressions -----------------------------------------------------------------------
  (define (truthy e) `(jtruthy ,e))
  ;; Binary arithmetic/comparison: fixnum fast path, checked runtime op otherwise.
  ;; Integer results are normalized to the +/-2^53 range Janet's doubles represent exactly.
  (define fast-ops '((+ + . #t) (- - . #t) (* * . #t) (< fx< . #f) (> fx> . #f) (<= fx<= . #f) (>= fx>= . #f) (= fx= . #f)))

  (define (lower-symbol x env)
    (cond [(bound? env x)
           (note-ref! env x)
           (case (kind env x)
             [(ref) `(%ref-get ,(mangle x))]
             [(late) `(%late-ref ,(scope-env) ,x ,(mangle x))]
             [(entry) (let* ([cell (assq x env)] [v (hashtable-ref entry-cells cell #f)] [new (top-ref (vector-ref v 1))])
                        (cond [(in-process?) new]
                              [(vector-ref v 2) (let ([v (form-entry x cell)]) `(%form-ref ,v ,(hashtable-ref entry-uses v #f) ,new))]
                              [else `(%entry-ref ,(entry-var x cell) ,new)]))]
             [else (if (cell? env x) `(jcell-ref ,(mangle x)) (mangle x))])]
          [(shadowed-builtin env x) => (lambda (code) (eval-deprecated-lint! x) code)]
          ;; A macro used as a value (as in ~(,defn ...)) is its expander function, as in Janet.
          [(and (not core-code?) (hashtable-ref macros x #f)) => (lambda (m) (value-ref m env))]
          [(hashtable-ref core-macros x #f)
           => (lambda (m) (if ct-lowering? `',m `(jmacro-value ',(core-public x))))]
          ;; The prelude's templates name core macros for as-macro: no need of boot.janet's.
          [(and core-code? ct-lowering? (special-macro? x)) `',(core-expander x)]
          [(builtin-of x env) => builtin-value-name]
          [(and (memq (public-name x) eval-names) (core-visible? x)) (rt-name (public-name x))]
          ;; A core name's own definition, whatever the environment has.
          [(core-bound? x env) (mangle x)]
          [(and free-symbol-hook (not core-code?) (free-symbol-hook x)) => (lambda (code) (eval-deprecated-lint! x) code)]
          [(and (core-visible? x) (or (special-macro? (public-name x)) (hashtable-contains? prelude-public x))) `(jmacro-value ',(public-name x))]
          [(and form-guard (not (in-process?))) `(%entry-ref ,(form-entry x #f) (void))]
          [(and (not free-symbol-hook) (runtime-prefixed? x)) (need-name! x) `(jlate-ref ,(scope-env) ',x)]
          [else (fail "unknown symbol ~a" (public-name x))]))

  (define (lower x env)
    (cond
      [(symbol? x) (lower-symbol (canon x env) env)]
      [(jkw? x) (kw-ref x)]
      ;; emit.c loads an integer-valued literal in int16 range with JOP_LOAD_INTEGER, so an
      ;; evaluated -0.0 literal is +0 (quoted data and scan-number keep the sign).
      [(and (flonum? x) (fl= x 0.0)) 0]
      [(eq? x jnil) '(void)]
      ;; A tuple made when a macro ran, inside an array or a table (see macro-result).
      [(and (vector? x) (mutable-vector? x) (fx> (vector-length x) 0)) (lower (macro-result x) env)]
      [(vector? x)
       (fluid-let ([cur-map (or (map-pos x) cur-map)])
         (or (literal-code x env) (lower-elements 'vector (vector->list x) env)))]
      ;; One of those may be a splice.
      [(jarray? x) (lower-elements '$make-array (map macro-result ($->list x)) env)]
      [(and (jstruct? x) (literal-code x env)) => values]
      [(jdict? x) (lower-elements (if (jtable? x) '$make-table '$make-struct) (map macro-result (sorted-kvs x)) env)]
      [(jbuffer? x) `($make-buffer ,(jbuffer->string x))]
      [(jint? x) `(make-jint ',(jint-kind x) ,(jint-v x))]
      [(pair? x) (lower-list x env)]
      [(null? x) ''#()]   ; () evaluates to the empty tuple
      [(or (number? x) (string? x) (boolean? x)) x]
      [else (value-ref x env)]))

  ;; compile.c janetc_maker makes a tuple or struct of constant slots one constant: a program-level
  ;; variable made once, and a -0.0 inside it keeps its sign where an evaluated one is loaded as
  ;; integer 0. Core constants (janet_def'd numbers) are constant slots too; a tuple naming a
  ;; definition of the program is not treated so here. #f for another tuple or struct.
  (define (literal-code x env)
    (and (not (equal? x '#())) (literal? x env)
         (if core-code? (literal-maker x env)   ; boot.janet's own, which nothing can tell apart
             (pooled (literal-value x)
                     (lambda (v) (if (in-process?) `',v (embed! v (lambda (var) `((set! ,var ,(literal-maker x env)))))))))))
  (define core-constants
    '(math/pi math/e math/inf math/-inf math/nan math/int-max math/int-min math/int32-max math/int32-min))
  (define (literal? e env)
    (cond [(or (number? e) (string? e) (jkw? e) (eq? e jnil) (boolean? e) (null? e)) #t]
          [(symbol? e) (and (memq e core-constants) (not (bound? env e)))]
          [(vector? e) (for-all (lambda (y) (literal? y env)) (vector->list e))]
          [(jstruct? e) (for-all (lambda (y) (literal? y env)) (dict-kvs e))]
          [else (and (pair? e) (eq? (car e) 'quote) (pair? (cdr e)) (null? (cddr e)) (not (bound? env 'quote)))]))
  (define (literal-value e)
    (cond [(symbol? e) (eval (string->symbol (string-append "$" (symbol->string e))) ct-env)]
          [(null? e) '#()]
          [(vector? e) (vector-map literal-value e)]
          [(jstruct? e) (apply $make-struct (map literal-value (sorted-kvs e)))]
          [(pair? e) (quoted-value (cadr e))]
          [else e]))
  (define (literal-maker e env)
    (cond [(flonum? e) e]
          [(or (null? e) (equal? e '#())) ''#()]
          [(vector? e) `(vector ,@(map (lambda (e) (literal-maker e env)) (vector->list e)))]
          [(jstruct? e) `($make-struct ,@(map (lambda (e) (literal-maker e env)) (sorted-kvs e)))]
          ;; No constant of its own, which might be pooled with an equal one that differs in a zero's sign.
          [(pair? e) (if (in-process?) `',(quoted-value (cadr e)) (quoted-code (cadr e) embed-env #f))]
          [else (lower e env)]))
  (define (lower-list x env)
    (let ([m (and eval-env (sourcemap-of x))])
      (if m
          (fluid-let ([eval-map m] [eval-body-map m]) (lower-list* x env))
          (lower-list* x env))))
  (define (lower-list* x env)
    (let ([head (car x)] [args (cdr x)])
      (cond
        [(map-pos x)
         => (lambda (p) (fluid-let ([cur-map p]) (lower-list** x env)))]
        [else (lower-list** x env)])))
  ;; %pos gives cur-map to the calls in a construct's code that no call form placed.
  (define (placed e)
    (if (and cur-map (pair? e) (not (memq (car e) '(quote %at %at0 %pos $kw))))
        (if (hashtable-ref reader-places cur-map #f)
            `(%pos -1 -1 ,e)
            `(%pos ,(car cur-map) ,(cdr cur-map) ,e))
        e))
  ;; The places the reader gives forms that have no position (read-janet-program): Janet has them
  ;; for errors and lints only, not for stack frames.
  (define reader-places (make-weak-eq-hashtable))
  ;; How many macro calls, each in the expansion of the one before, enclose the form being
  ;; lowered. compile.c allows forms nested 1024 deep (JANET_RECURSION_GUARD).
  (define macro-depth 0)
  (define block-depth 0)   ; macro-depth of the block whose forms are being lowered
  (define (enter-expansion!)
    (set! macro-depth (+ macro-depth 1))
    (when (> macro-depth 1024) (fail "recursed too deeply")))
  (define (lower-list** x env)
    (let ([head (canon-head (car x) env)] [args (cdr x)])
      (cond
        [(and (hashtable-contains? dropped-ops x) (or (not (symbol? head)) (bound? env head) (core-visible? head)))
         (when (special-of head env) (check-special-arity (public-name head) args))
         (let ([e `(let () ,@(map (lambda (a) (lower a env)) args) (void))])   ; no begin, which lower-body* would splice
           ;; A dropped change of a variable still has the variable's slot as its value.
           (when (and (memq (public-name head) '(++ -- += -= *= /=)) (symbol? (car args)))
             (hashtable-set! set-slots e (variable-slot (car args) env)))
           e)]
        [(macro-form? x env)
         (fluid-let ([macro-depth macro-depth] [cur-map cur-map])
           (enter-expansion!)
           (lower (expand-macros x env) env))]
        [(special-of head env)
         => (lambda (h)
              (set! last-special-form x)
              (when (list? args) (check-special-arity (public-name head) args))
              (let ([e (h args env)]) (if (and pos-marks? (not (memq head '(quote quasiquote fn def var do)))) (placed e) e)))]
        [else (lower-application head args env)])))
  ;; A call in a program form records its position for stack traces (%at in a function, %at0 in
  ;; a top-level form; see mark-frames). A form without a position (a macro made it) is at the
  ;; enclosing form's.
  (define (lower-application head args env)
    (let ([p (and pos-marks? cur-map)])
      (when p (set! last-pos p))
      (let ([c (if (jkw? head)
                   (let ([las (map (lambda (a) (lower a env)) args)])
                     (call-arity-check! head args env)
                     (ordered '$method (cons (kw-ref head) las)))
                   (lower-call head args env))])
        (cond [(not p) c]
              [(> fn-depth 0) `(%at ,(car p) ,(cdr p) ,c)]
              [else `(%at0 ,(car p) ,(cdr p) ,c)]))))

  (define (splice-form? a) (and (pair? a) (eq? (car a) 'splice)))
  ;; What a splice form where one may stand splices; ;;x is ;x (specials.c janetc_splice).
  (define (lower-spliced a env)
    (fluid-let ([cur-map (or (map-pos a) cur-map)])
      (unless (and (pair? (cdr a)) (null? (cddr a))) (fail "expected 1 argument to splice"))
      (if (splice-form? (cadr a)) (lower-spliced (cadr a) env) (lower (cadr a) env))))
  ;; [a ;b] and @[;b c]: elements, with ;x spliced in, left to right.
  ;; An empty [] is the same constant as '(), as Janet's constant pool makes them one value.
  (define (lower-elements ctor items env)
    (cond
      [(and (eq? ctor 'vector) (null? items)) ''#()]
      [(exists splice-form? items)
        `(apply ,ctor
                ,(placed (ordered-append (map (lambda (a) (if (splice-form? a) (cons #t (lower-spliced a env)) (cons #f (lower a env)))) items))))]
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
    (if (and (pair? x) (eq? (car x) 'short-fn) (pair? (cdr x)) (special-of 'short-fn env))
        (fn-form-arity (cond [(macro-form? x env) => (lambda (m) (expansion-of m x))]
                             [else (expand-once (cdr x) (lambda () (expand-short-fn (cdr x) env)))])
                       env)
    (and (pair? x) (eq? (car x) 'fn) (pair? (cdr x))
         (let* ([named (cond [(symbol? (cadr x)) (symbol->string (public-name (cadr x)))] [(jkw? (cadr x)) (jkw-name (cadr x))] [else #f])]
                [ps (if named (and (pair? (cddr x)) (caddr x)) (cadr x))])
           (and (vector? ps) (params-arity named ps))))))
  ;; The value form of a definition with its macros expanded, as compile.c janetc_value sees it.
  (define (expanded-value val env) (fluid-let ([cur-map cur-map]) (expand-macros val env)))
  ;; The constant a top-level def binds, when it is a function form or a literal Janet checks.
  (define (def-constant-info val env)
    (cond [(macro-form? val env) (def-constant-info (expanded-value val env) env)]
          [(fn-form-arity val env)]
          [(or (eq? val jnil) (tuple-literal? val) (jarray? val) (jdict? val) (jbuffer? val)) (list val)]
          [(and (symbol? val) (bound? env val) (not (hashtable-ref const-cells (assq val env) #f))) #f]
          [else (callee-const-info val env)]))
  (define (tuple-literal? x) (or (null? x) (vector? x)))
  ;; Whether a tuple or struct literal is a constant, not made each time it is evaluated.
  (define (constant-literal? x env)
    (cond [(or (number? x) (string? x) (jkw? x) (boolean? x) (eq? x jnil) (null? x)) #t]
          [(vector? x) (for-all (lambda (e) (constant-literal? e env)) (vector->list x))]
          [(jstruct? x) (for-all (lambda (e) (constant-literal? e env)) (dict-kvs x))]
          [(symbol? x) (and (callee-const-info x env) #t)]
          [(pair? x) (and (eq? (car x) 'quote) (pair? (cdr x)))]
          [else #f]))
  ;; Env cells of top-level def bindings -> their def-constant-info.
  (define const-call-info (make-weak-eq-hashtable))
  (define const-aliases (make-weak-eq-hashtable))   ; those whose value is a symbol's -> (symbol . env)
  ;; The builtin a def names, by (def f error) or through others such: its value is a constant
  ;; that a call of f is compiled with, as a call of the builtin.
  (define (aliased-builtin x env)
    (let* ([cell (and (symbol? x) (own-cell (assq x env)))] [a (and cell (hashtable-ref const-aliases cell #f))])
      (and a (let ([env (remq cell (cdr a))]) (or (builtin-of (car a) env) (aliased-builtin (car a) env))))))
  (define (note-const-def! env name val)
    (let ([info (def-constant-info val env)] [cell (assq name env)])
      (when (and cell (symbol? val)) (hashtable-set! const-aliases cell (cons val env)))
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
        (let ([info (jkeys-fn-info v)] [m (jfn-mask v)])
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
         [(and eval-env (jtable? (jenv-ref eval-env head)))
          (let* ([b (jenv-ref eval-env head)] [v ($get b ($kw "value"))])
            (cond [(or (not (eq? ($get b ($kw "ref")) jnil)) (jtruthy ($get b ($kw "redef")))) #f]
                  [(procedure? v) (procedure-call-info v)]
                  [(memq (string->symbol (jkw-name ($type v))) '(number string keyword boolean symbol tuple array struct table buffer fiber)) (list v)]
                  [else #f]))]
         [(builtin-of head env) => (lambda (b) (hashtable-ref boot-fn-arities b #f))]
         ;; The prelude's own under runtime eval, where it is no binding of env.
         [(and eval-env (core-public head))
          (let ([v (guard (c [#t #f]) (ct-eval (mangle head)))]) (and (procedure? v) (procedure-call-info v)))]
         [(and (memq (public-name head) eval-names) (core-visible? head)) (hashtable-ref boot-fn-arities (public-name head) #f)]
         [else #f])]
      [(or (number? head) (string? head) (jkw? head) (boolean? head)) (list head)]
      [(and (or (tuple-literal? head) (jstruct? head)) (constant-literal? head env)) (list head)]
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
    (let ([info (fn-form-arity (expanded-value val env) env)] [cell (assq name env)])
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
             [(builtin-of head env)
              => (lambda (b)
                   (let ([v (runtime-value (rt-name b))])
                     (and (procedure? v) (not (logbit? n (jfn-mask v))) #t)))]
             [else #f]))))
  (define (call-arity-check! head args env)
    (let ([info (or (callee-const-info head env)
                    (let ([own (and (symbol? head) (own-cell (assq head env)))]) (and own (hashtable-ref const-call-info own #f))))]
          [v (evaluated-entry head env)])
      (when (and prog-lints info (vector? info) (fx= (vector-length info) 6)) (named-lints info args))
      (let ([n (length (filter (lambda (a) (not (and (pair? a) (eq? (car a) 'splice)))) args))]
            [splice? (exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) args)])
        ;; Where evaluated code may have defined the callee, what it is now decides.
        (cond [v
               (guard-test! `(jcall-ok? ,v ,n ,splice?))
               (when info
                 (when (guard (c [#t #t]) (check-call-arity info n splice?) #f) (guard-test! v)))]
              [info (check-call-arity info n splice?)]))))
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
    (let* ([b (jenv-ref eval-env head)]
           [f (and (jtable? b) ($get b ($kw "value")))]
           [info (and eval-lints (procedure? f) (jkeys-fn-info f))])
      (when info
        (let* ([arity (vector-ref info 0)] [named (vector-ref info 1)] [n (length args)]
               [lint (lambda (fmt . xs) (lint! "normal" (apply format fmt xs)))])
          (when (and (> n arity) (odd? (- n arity)))
            (lint "odd number of named arguments to `~a` function ~a" (if named "&named" "&keys") ($describe f)))
          (when (and named (pair? named))
            (let loop ([ks (list-tail args (min n arity))])
              (when (pair? ks)
                (let ([k (car ks)])
                  (unless (or (and (jkw? k) (exists (lambda (m) ($= k m)) named)) (pair? k) (vector? k))
                    (lint "unused named argument ~a to function ~a" ($describe k) ($describe f))))
                (loop (if (pair? (cdr ks)) (cddr ks) '())))))))))
  ;; An arithmetic operator whose second operand is a constant integer in -128..127 is one of
  ;; the VM's immediate instructions (cfuns.c opreduce, can_slot_be_imm), which look for a
  ;; method of the first operand only.
  (define imm-ops '((+ . "+") (- . "-") (* . "*") (/ . "/") (blshift . "<<") (brshift . ">>") (brushift . ">>")))
  (define (imm-arg? x env)
    (or (and (real? x) (or (fixnum? x) (and (flonum? x) (flinteger? x) (not (eqv? x -0.0)))) (<= -128 x 127))
        (and (symbol? x)
             (let ([info (if (bound? env x) (hashtable-ref const-call-info (own-cell (assq x env)) #f) (callee-const-info x env))])
               (and (pair? info) (fixnum? (car info)) (fx<= -128 (car info) 127)
                    (let ([v (evaluated-entry x env)]) (when v (guard-test! `(not ,v))) #t))))
        ;; The slot of a block is that of its last form.
        (and (pair? x) (list? (cdr x)) (memq (public-name (car x)) '(do let upscope)) (special-of (car x) env)
             (pair? (if (eq? (public-name (car x)) 'let) (and (pair? (cdr x)) (cddr x)) (cdr x)))
             (let ([e (car (last-pair x))]) (and (not (symbol? e)) (imm-arg? e env))))))
  (define (imm-op? head args env)
    (and (assq head imm-ops) (= (length args) 2) (imm-arg? (cadr args) env)))
  (define (imm-fail head a b) `($arith-imm ,(cdr (assq head imm-ops)) ,a ,b))
  ;; The runtime call of (head a b), arg being b's form, where a and b are not both fixnums.
  (define (arith-slow head a b arg env)
    (if (and (assq head imm-ops) (imm-arg? arg env))
        `(if (number? ,a) (,(rt-name head) ,a ,b) ,(imm-fail head a b))
        `(,(rt-name head) ,a ,b)))
  ;; A call's callee with its macros expanded, so that a function literal shows its parameters.
  (define (expand-callee head env)
    (if (pair? head)
        (let ([x (expand-macros head env)])
          (if (and (pair? x) (symbol? (car x)) (special-of (car x) env) (eq? (public-name (car x)) 'short-fn))
              (expand-once (cdr x) (lambda () (expand-short-fn (cdr x) env)))
              x))
        head))
  (define (lower-call form args env)
    (define head-map cur-map)
    (define head
      (fluid-let ([cur-map (or (and (pair? form) (map-pos form)) cur-map)])
        (let ([x (expand-callee form env)]) (set! head-map cur-map) x)))
    (define splice? splice-form?)
    ;; Janet compiles the callee first: its error comes before one in the arguments.
    (define (lower-head) (fluid-let ([cur-map head-map]) (lower head env)))
    (define callee
      (cond [(symbol? head) (and (not (bound? env head)) (lower-symbol head env))]
            [(pair? head) (lower-head)]
            [else #f]))
    (define (callee-code) (or callee (lower-head)))
    ;; The callee is evaluated first, but the slot of a variable is read last (JOP_CALL).
    ;; (build call): the code that evaluates the arguments around (call use), where (use f) is
    ;; the call of f.
    (define (with-callee build)
      (let* ([f (temp "f")] [c (callee-code)] [s (slot-of c)])
        (if s
            (let ([e (build (lambda (use) `(let ([,f ,s]) ,(use f))))]) (if (eq? s c) e `(let ([,(temp "e") ,c]) ,e)))
            `(let ([,f ,c]) ,(build (lambda (use) (use f)))))))
    (when (and eval-env (symbol? head) (not (bound? env head)) (not (exists splice? args)))
      (call-lints head args))
    (let* ([builtin (or (builtin-of head env) (aliased-builtin head env))]
           [grammar (and (memq builtin peg-functions) (pair? args) (constant-grammar (car args)))]
           [largs (map (lambda (a) (cond [(and grammar (eq? a (car args))) grammar] [(splice? a) (lower-spliced a env)] [else (lower a env)])) args)])
      (call-arity-check! head args env)
      (cond
        [(runtime-arity-mismatch head args env)
         => (lambda (expected)
              (let ([f (temp "f")])
                (let-values ([(ts binds) (bind-temps largs)])
                  `(let* ([,f ,(callee-code)] ,@binds)
                     ($arity-fail ,f ,(length args) ,@(if (fixnum? expected) (list expected) '()))))))]
        [(exists splice? args)
         (with-callee
           (lambda (f)
             (let ([l (temp "l")])
               `(let ([,l ,(ordered-append (map (lambda (a la) (cons (and (splice? a) #t) la)) args largs))])
                  ,(f (lambda (f) `($apply ,f ,l)))))))]
        [(and builtin (assq builtin fast-ops) (= (length args) 2))
         (let*-values ([(ts binds) (bind-temps largs)]
                       [(head a b) (values builtin (temp "x") (temp "y"))]
                       [(spec) (values (cdr (assq head fast-ops)))]
                       [(fast) (values (if (eq? head '*) `(jmul ,a ,b) `(,(car spec) ,a ,b)))])
           ;; A bare variable is read when Janet pushes the operands, after the other one is
           ;; evaluated: (+ x (do (set x 1) x)) is 2.
           `(let* (,@binds [,a ,(car ts)] [,b ,(cadr ts)])
              ,(if (and (eq? head '=) (or (identity-literal? (car args)) (identity-literal? (cadr args))))
                   `(eq? ,a ,b)
              `(if (and (fixnum? ,a) (fixnum? ,b)) ,(if (and (cdr spec) (not (eq? head '*))) `(jnorm ,fast) fast)
                  ,(arith-slow head a b (cadr args) env)))))]
        ;; (+ a b c ...) is Janet's left fold of binary ops over the already evaluated arguments,
        ;; so each step gets the binary fast path. (- 0) is -0.0 in Janet, so zero takes the runtime path.
        [(and builtin (memq builtin '(+ - *)) (or (> (length args) 2) (and (eq? builtin '-) (= (length args) 1))))
         (let-values ([(ts binds) (bind-temps largs)])
           (if (null? (cdr ts))
               `(let* ,binds (if (and (fixnum? ,(car ts)) (not (fx= ,(car ts) 0))) (- ,(car ts)) ($- ,(car ts))))
               `(let* ,binds
                  ,(fold-left (lambda (acc t arg)
                                (let ([x (temp "x")])
                                  `(let ([,x ,acc])
                                     (if (and (fixnum? ,x) (fixnum? ,t)) ,(if (eq? builtin '*) `(jmul ,x ,t) `(jnorm (,builtin ,x ,t)))
                                         ,(arith-slow builtin x t arg env)))))
                              (car ts) (cdr ts) (cdr args)))))]
        [(and builtin (builtin-procedure? builtin))
         ;; %bcall gives calls of runtime builtins the trace/debug/fbreak entry hook that
         ;; compiled named functions have (see lower-program).
         (let-values ([(ts binds) (bind-temps largs)])
           (let ([call `(%bcall ,(rt-name builtin) ,(symbol->string builtin) ,(if (imm-op? builtin args env) '() binds) ,ts)])
             (if (imm-op? builtin args env)
                 `(let* ,binds (if (number? ,(car ts)) ,call ,(imm-fail builtin (car ts) (cadr ts))))
                 call)))]
        ;; eval and the others are procedures of this library, called by name: a tail call of one
        ;; then leaves no frame, as of the runtime's (mark-frames, boot-fns).
        [(and callee (exists (lambda (n) (eq? callee (rt-name n))) eval-names))
         (let-values ([(ts binds) (bind-temps largs)]) `(let* ,binds (,callee ,@ts)))]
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
         (with-callee
           (lambda (callee)
             (with-temps largs
               (lambda (ts)
                 (callee
                   (lambda (f)
                     `(begin
                        ;; Assigned, so that Chez does not see which function a special form gives, and
                        ;; reports a wrong count of arguments in its own way.
                        ,@(if (and (pair? head) (special-of (car head) env) (not (fn-form-arity head env))) `((set! ,f ,f)) '())
                        (if (procedure? ,f) (,f ,@ts)
                            ,(if (and (pair? ts) (null? (cdr ts))) `($apply-ds1 ,f ,(car ts)) `($apply-ds ,f (list ,@ts)))))))))))])))

  ;; ---- special forms -----------------------------------------------------------------------
  ;; Under compile with a lints array, an if whose condition is a constant reports the branch it
  ;; never takes, as specials.c janetc_if/janetc_throwaway do (strict level). Constants are
  ;; literals, quoted forms and, inside a function, (def name constant).
  ;; The value of a form Janet compiles to a constant, in a list, or #f.
  (define (constant-value x env)
    (cond [(or (eq? x jnil) (number? x) (string? x) (jkw? x) (boolean? x)) (list x)]
          [(symbol? x)
           (if (bound? env x)
               (let ([i (hashtable-ref const-call-info (assq x env) #f)]) (and (pair? i) i))
               (let ([e (if eval-env (jenv-ref eval-env x) jnil)])
                 (if (jtable? e)
                     (and (eq? ($get e ($kw "ref")) jnil) (not (jtruthy ($get e ($kw "macro"))))
                          (list ($get e ($kw "value"))))
                     (and (core-visible? x) (core-name? x) (not (hashtable-contains? core-macro-arities x)) '(#t)))))]
          [(not (and (pair? x) (symbol? (car x)) (not (bound? env (car x))))) #f]
          [(eq? (car x) 'quote) (and (pair? (cdr x)) (cdr x))]
          ;; cfuns.c do_error: the slot of a call that does not return.
          [(eq? (car x) 'error) (and (list? x) (= (length x) 2) (eq? (builtin-of 'error env) 'error) (list jnil))]
          [(eq? (car x) 'def) (and (list? x) (= (length x) 3) (symbol? (cadr x)) (constant-value (caddr x) env))]
          [else #f]))
  ;; Of the condition (= nil x) or (not= nil x) whose head is the function f, x in a list, or #f
  ;; (specials.c janetc_check_nil_form: if and while test x itself).
  (define (nil-form x f)
    (and (pair? x) (list? x) (= (length x) 3) (procedure? (car x)) (eq? (car x) f)
         (cond [(eq? (cadr x) jnil) (cddr x)] [(eq? (caddr x) jnil) (list (cadr x))] [else #f])))
  ;; 'true or 'false for a condition that is a constant of that truth, or #f.
  (define (constant-cond x env)
    (cond [(nil-form x $=) => (lambda (o) (let ([v (constant-value (car o) env)]) (and v (if (eq? (car v) jnil) 'true 'false))))]
          [(nil-form x $not=) => (lambda (o) (let ([v (constant-value (car o) env)]) (and v (if (eq? (car v) jnil) 'false 'true))))]
          [else (let ([v (constant-value x env)]) (and v (if (jtruthy (car v)) 'true 'false)))]))
  ;; The branch an if of the constant condition k ('true, 'false or #f) never takes.
  (define (dead-code-lint! k branches)
    (when eval-lints
      (let* ([dead (case k
                     [(true) (if (pair? (cdr branches)) (cadr branches) jnil)]
                     [(false) (car branches)]
                     [else jnil])])
        (unless (eq? dead jnil)
          (lint! "strict" (format "dead code, consider removing ~a" ($string/format "%.4q" dead)))))))
  ;; The code that reads a variable a set has already named, and so linted.
  (define (variable-slot x env) (fluid-let ([eval-lints #f]) (lower-symbol (canon x env) env)))
  (define (lower-set target val env)
    ;; The value of a set is the variable's slot, or for a field that of the value.
    (define (set-code e slot) (when slot (hashtable-set! set-slots e slot)) e)
    (cond
      [(symbol? target)
       (if (bound? env target)
           (begin
             (note-ref! env target)
             (when (hashtable-ref const-cells (assq target env) #f) (fail "cannot set constant"))
             (let ([t (temp "v")])
               (set-code
                `(let ([,t ,(lower val env)])
                  ,(cond [(eq? (kind env target) 'ref) `(%ref-set! ,(mangle target) ,t)]
                         [(eq? (kind env target) 'late) `(%late-set! ,(scope-env) ,target ,(mangle target) ,t)]
                         [(eq? (kind env target) 'entry)
                          (let* ([cell (assq target env)] [own (own-cell cell)])
                            (cond [(in-process?) (if (eq? own cell) '(void) `(%ref-set! ,(vector-ref (hashtable-ref entry-cells cell #f) 1) ,t))]
                                  [(eq? own cell)
                                   (let ([v (entry-var target cell)])
                                     (add-before! `(if (jentry-var? ,v) (void) ,(stop-program (error-report 'janetc "cannot set constant" #f) #f)))
                                     `(%entry-set! ,v ,t))]
                                  [else
                                   ;; Only evaluated code can have made a constant a var.
                                   (unless (eq? (cdr own) 'ref) (want-dynamic!))
                                   (let ([v (form-entry target cell)])
                                     (guard-test! `(or (not ,v) (jentry-var? ,v)))
                                     `(%form-set! ,(hashtable-ref entry-uses v #f) ,(vector-ref (hashtable-ref entry-cells cell #f) 1) ,t))]))]
                         [(cell? env target) `(jcell-set! ,(mangle target) ,t)]
                         [else `(set! ,(mangle target) ,t)])
                  ,t)
                (variable-slot target env))))
           ;; A var of a module required at run time, or a top-level var under eval: its
           ;; environment entry's :ref array holds the value.
           (let ([e (cond [(and form-guard (not (in-process?)) (not (user-binding? target)) (not (and (core-visible? target) (core-name? target))))
                           (let ([v (form-entry target #f)]) (guard-test! `(jentry-var? ,v)) (list v))]
                          [(and (not free-symbol-hook) (runtime-prefixed? target)) 'module]
                          [(and (jtable? eval-env) (jenv-ref eval-env target))
                           => (lambda (e) (and (jtable? e) (jarray? ($get e ($kw "ref"))) e))]
                          [else #f])]
                 [t (temp "v")])
             (when (jtable? e) (eval-deprecated-lint! target))
             (unless e
               (if (or (user-binding? target) (and (core-visible? target) (core-name? target)))
                   (fail "cannot set constant")
                   (fail "unknown symbol ~a" target)))
             (when (symbol? e) (need-name! target))
             (set-code
              `(let ([,t ,(lower val env)])
                 ,(cond [(symbol? e) `(jlate-set! ,(scope-env) ',target ,t)]
                        [(pair? e) `(%entry-set! ,(car e) ,t)]
                        [else `($put ',($get e ($kw "ref")) 0 ,t)])
                 ,t)
              (variable-slot target env))))]
      [(tuple-form? target)
       (unless (= (length (tuple-items target)) 2) (fail "expected 2 element tuple for l-value to set"))
       ;; specials.c janetc_varset: the structure and the key come before the value; a variable
       ;; is read when the value is put.
       (let* ([dc (lower (car (tuple-items target)) env)] [kc (lower (cadr (tuple-items target)) env)] [vc (lower val env)])
         (set-code
          (with-temps (list dc kc vc)
            (lambda (ts) (let ([t (temp "v")]) `(let ([,t ,(caddr ts)]) ($put ,(car ts) ,(cadr ts) ,t) ,t))))
          (slot-of vc)))]
      [else (fail "expected symbol or tuple for l-value to set")]))

  (define (lower-loop-body pat body env)
    (let ([v (temp "it")])
      (let-values ([(binds names) (destructure pat v env)])
        ;; The body is not a tail call of the lambda, whose frame holds its position.
        `(lambda (,v) (let* ,binds ,(lower-dropped body (extend env names)))))))

  ;; Each test's defs are visible in the rest of the cond, which nests in its false branch.
  (define (lower-cond clauses env)
    (cond [(null? clauses) '(void)]
          [(null? (cdr clauses)) (lower (car clauses) env)]
          [else (with-scope-defs (car clauses) env
                  (lambda (env)
                    `(if ,(truthy (lower (car clauses) env)) ,(lower (cadr clauses) env)
                         ,(lower-cond (cddr clauses) env))))]))

  (define (thread form args env last?) (lower (thread-form args last?) env))
  (define (thread-form args last?) (expand-once args (lambda () (thread-steps args last?))))
  (define (thread-steps args last?)
    (fold-left (lambda (acc step)
                        (cond [(pair? step)
                               ;; keep-syntax!: the call keeps the step's position.
                               (let ([x (if last? (append step (list acc)) (cons* (car step) acc (cdr step)))] [m (sourcemap-of step)])
                                 (when m ($tuple/setmap x (car m) (cdr m)))
                                 x)]
                              [else (list step acc)]))
                      (car args) (cdr args)))
  ;; The start of a call of core macro name in a rewrite of a boot.janet macro that calls it as
  ;; (as-macro ,name ...): as-macro is a plain name there, so a program's own as-macro applies.
  (define (via-as-macro name)
    (if (user-binding? 'as-macro) `(as-macro ,(jmacro-value name)) (list (core-sym name))))
  (define (repeat-form n body)
    (let ([i (jgensym)])
      `(do (var ,i ,n) (%%while (,(core-sym '>) ,i 0) ,@body (,@(via-as-macro '--) ,i)))))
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
      (let* ([bounds (tuple-items arg)]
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
         (let* ([arg (cadr specs)] [rest (lvl (cddr specs) block)] [name (jkw-name (car specs))]
                [exit (lambda () `(%%exit ,block))])
           (case (string->symbol name)
             [(while) `(if ,arg ,rest ,(exit))]
             [(until) `(if ,arg ,(exit) ,rest)]
             [(let) `(,@(via-as-macro 'let) ,arg ,rest)]
             [(before) `(do ,arg ,rest ,jnil)]
             [(after) `(do ,rest ,arg ,jnil)]
             [(repeat) (if (user-binding? 'as-macro) (repeat-form arg (list rest)) `(%%repeat ,arg ,rest))]
             [(when) `(,@(via-as-macro 'when) ,arg ,rest)]
             [(unless) `(,@(via-as-macro 'unless) ,arg ,rest)]
             [else (error 'loop-forms "unknown modifier" name)]))]
        [else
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
                        [(iterate) `(%%while #t (def ,pat ,arg) (if (,(core-sym 'nil?) ,pat) (%%exit ,blk) ,inner))]
                        [else (error 'loop-forms "unknown verb" verb)])])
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
              [rest (and (pair? tail) (eq? (car tail) '&) (cadr tail))]
              [exact (and (pair? tail) (eq? (car tail) '$))]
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
       `(if (jdict? ,v)
            ,(let entries ([kv (dict-kvs pat)] [env env])
               (if (null? kv)
                   (k env)
                   (let ([t (temp "m")])
                     `(let ([,t ($get ,v ,(lower (car kv) env))])
                        (if (eq? ,t (void)) ,fail-expr
                            ,(match-pat (cadr kv) t env (lambda (env2) (entries (cddr kv) env2)) fail-expr))))))
            ,fail-expr)]
      [else `(if ,(equal-test v pat (lower pat env)) ,(k env) ,fail-expr)]))

  ;; ---- boot.janet's match ----
  ;; The macro's own expansion of (match x cases...), for the bytecode compiler (janetc bytecode)
  ;; and for a program that binds = or and, which the expansion names plainly. core gives what
  ;; an unquoted core function stands for.
  (define (bt . xs) (vector->immutable-vector (list->vector xs)))
  (define (indexed->list x)
    (cond [(vector? x) (vector->list x)] [(or (pair? x) (null? x)) x] [(jarray? x) ($->list x)] [else #f]))
  (define (idempotent? x)
    (not (or (jarray? x) (pair? x) (null? x) (vector? x) (jdict? x) (jbuffer? x) (symbol? x))))
  (define (expand-match x cases core fail)
    (let* ([n (length cases)] [oddlen (odd? n)]
           [else-form (if oddlen (list-ref cases (- n 1)) jnil)]
           [patterns (let loop ([l (if oddlen (list-head cases (- n 1)) cases)])
                       (cond [(null? l) '()]
                             [(null? (cdr l)) (list (list (car l) jnil))]
                             [else (cons (list (car l) (cadr l)) (loop (cddr l)))]))]
           [x-sym (if (idempotent? x) x (jgensym))]
           [accum '()]                       ; reversed
           [symbols (list (cons (cons jnil jnil) x-sym))]
           [length-symbols '()]
           [branch (list 'branch)]
           [jget (core 'get)] [jeq (core '=)])
      (define (emit! f) (set! accum (cons f accum)))
      (define (tup? p) (or (pair? p) (vector? p) (null? p)))
      (define (tup p) (if (vector? p) (vector->list p) p))
      (define (isarr? p) (or (jarray? p) (vector? p)))
      (define (dict? p) (or (jstruct? p) (jtable? p)))
      (define (dict-pairs p) (map (lambda (k) (cons k ($get p k))) ($->list ($keys p))))
      (define (quoted? p) (and (tup? p) (= (length (tup p)) 2) (eq? (car (tup p)) 'quote)))
      (define (unify? p) (and (tup? p) (= (length (tup p)) 2) (eq? (car (tup p)) '@)))
      (define (get-sym parent key)
        (let ([e (assoc (cons parent key) symbols)])
          (if e (cdr e)
              (let ([s (jgensym)])
                (set! symbols (append symbols (list (cons (cons parent key) s))))
                (emit! `(def ,s (,jget ,parent ,key)))
                s))))
      (define (get-length-sym parent)
        (let ([e (assq parent length-symbols)])
          (if e (cdr e)
              (let ([s (jgensym)])
                (set! length-symbols (cons (cons parent s) length-symbols))
                (emit! `(def ,s (if (,(core 'indexed?) ,parent) (,(core 'length) ,parent))))
                s))))
      ;; b2g / gun: ordered alists symbol -> list of slots (mutable boxes as pairs).
      (define (push-binding! tbl-box k v)
        (let ([e (assq k (car tbl-box))])
          (if e (set-cdr! e (append (cdr e) (list v)))
              (set-car! tbl-box (append (car tbl-box) (list (cons k (list v))))))))
      (define (visit1 b2g parent key pattern)
        (unless (eq? pattern '_)
          (let ([s (get-sym parent key)])
            (cond
              [(symbol? pattern) (push-binding! b2g pattern s)]
              [(quoted? pattern) (void)]
              [(dict? pattern) (for-each (lambda (kv) (visit1 b2g s (car kv) (cdr kv))) (dict-pairs pattern))]
              [(isarr? pattern)
               (get-length-sym s)
               (let ([l (indexed->list pattern)])
                 (let loop ([ps l] [i 0])
                   (when (pair? ps)
                     (let ([sub (car ps)])
                       (cond
                         [(eq? sub '&)
                          (when (null? (cdr ps)) (fail "expected symbol following & in pattern"))
                          (when (pair? (cddr ps)) (fail "expected a single symbol follow '& in pattern, found ~a" ($describe (apply bt (cdr ps)))))
                          (unless (symbol? (cadr ps)) (fail "expected symbol following & in pattern, found ~a" ($describe (cadr ps))))
                          (let ([e (assq (cadr ps) (car b2g))] [v (list `(,(core 'slice) ,s ,i))])
                            (if e (set-cdr! e v) (set-car! b2g (append (car b2g) (list (cons (cadr ps) v))))))]
                         [(eq? sub '$)
                          (unless (null? (cdr ps)) (fail "expected $ to be last symbol in pattern"))]
                         [else (visit1 b2g s i sub) (loop (cdr ps) (+ i 1))])))))]
              [(unify? pattern) (void)]
              [(and (tup? pattern) (>= (length (tup pattern)) 2)) (visit1 b2g parent key (car (tup pattern)))]
              [else (void)]))))
      (define (index-of x l) (let loop ([l l] [i 0]) (cond [(null? l) #f] [(eq? (car l) x) i] [else (loop (cdr l) (+ i 1))])))
      (define anda '())                  ; reversed
      (define (push-and! f) (set! anda (cons f anda)))
      (define preds '())                 ; in order
      (define (visit2 gun parent key pattern)
        (unless (eq? pattern '_)
          (let ([s (get-sym parent key)])
            (when (isarr? pattern)
              (let* ([l (indexed->list pattern)] [amp (index-of '& l)] [dol (index-of '$ l)])
                (push-and! (get-length-sym s))
                (push-and! `(,(core (if dol '= '<=)) ,(or dol amp (length l)) ,(get-length-sym s)))))
            (cond
              [(dict? pattern)
               (for-each (lambda (kv)
                           (push-and! `(,(core 'not=) ,jnil ,(get-sym s (car kv))))
                           (visit2 gun s (car kv) (cdr kv)))
                         (dict-pairs pattern))]
              [(isarr? pattern)
               (let loop ([ps (indexed->list pattern)] [i 0])
                 (when (and (pair? ps) (not (memq (car ps) '($ &))))
                   (visit2 gun s i (car ps))
                   (loop (cdr ps) (+ i 1))))]
              [(symbol? pattern) (void)]
              [(quoted? pattern) (push-and! `(= ,s ,pattern))]
              [(unify? pattern) (push-binding! gun (cadr (tup pattern)) s)]
              [(and (tup? pattern) (>= (length (tup pattern)) 2))
               (set! preds (append preds (cdr (tup pattern))))
               (visit2 gun parent key (car (tup pattern)))]
              [else (push-and! `(= ,s ,pattern))]))))
      (define (jless? a b) (< ($cmp a b) 0))
      (unless (eq? x x-sym) (emit! `(def ,x-sym ,x)))
      (for-each
        (lambda (pe)
          (let ([b2g (list '())] [gun (list '())] [pattern (car pe)] [expression (cadr pe)])
            (set! preds '())
            (set! anda '())
            (visit1 b2g jnil jnil pattern)
            (visit2 gun jnil jnil pattern)
            (let* ([unify (append
                            (filter (lambda (u) u)
                                    (map (lambda (e) (and (> (length (cdr e)) 1) `(,jeq ,@(cdr e)))) (car b2g)))
                            (map (lambda (e) `(,jeq ,(car e) ,@(cdr e))) (car gun)))]
                   [unify (sort (lambda (a b) (jless? (apply bt (cdr a)) (apply bt (cdr b)))) unify)]
                   [sorted (sort (lambda (a b) (jless? (car a) (car b))) (car b2g))]
                   [defs (map (lambda (e) `(def ,(car e) ,(cadr e))) sorted)]
                   [unused-defs (map (lambda (e) `(def ,(car e) ,($kw "unused") ,(cadr e))) sorted)]
                   [conds (append (reverse anda) unify
                                  (if (null? preds) '() (list `(do ,@unused-defs (and ,@preds)))))])
              (emit! branch)
              (emit! `(and ,@conds))
              (emit! `(do ,@(if (null? preds) defs unused-defs) ,expression)))))
        patterns)
      ;; accum is reversed already: walk it in that order, as boot.janet walks (reverse accum).
      (let loop ([els accum] [stack (list else-form)])   ; stack: top first
        (if (null? els)
            `(do ,@stack)
            (if (eq? (car els) branch)
                (let* ([condition (car stack)] [truthy (cadr stack)] [rest (cddr stack)]
                       [if-form `(if ,condition ,truthy
                                     ,(case (length rest) [(0) jnil] [(1) (car rest)] [else `(do ,@rest)]))])
                  (loop (cdr els) (list if-form)))
                (loop (cdr els) (cons (car els) stack)))))))

  (define (never-loops? test env) (eq? (constant-cond test env) 'false))   ; specials.c janetc_while
  ;; A body whose value nothing uses. A name that is a form of its own there is not a use of the
  ;; name: Janet compiles it to nothing.
  (define (lower-dropped body env) (lower-body (append body (list jnil)) env))
  (define (dropped? f env)
    (and (symbol? f)
         (let ([e (assq f env)]) (and e (hashtable-contains? destr-cells e)))
         (begin (fluid-let ([dropped-ref? #t]) (note-ref! env f)) #t)))
  (define dropped-ref? #f)
  (define (lower-while a env)
    (let* ([lp (temp "loop")] [test (truthy (lower (car a) env))] [body (lower-dropped (cdr a) env)])
      (if (loop-fn? (list test body))
          (let ([it (temp "while")])
            (loop-fn `(let ([,it (lambda () (if ,test (begin ,body #t) #f))])
                        (if (%rt jwhile-first ,it) (let ,lp () (if (,it) (,lp) (void))) (void)))))
          `(let ,lp () (if ,test (begin ,body (,lp)) (void))))))
  ;; specials.c janetc_while: a loop that creates a closure is compiled as a function named while,
  ;; called where the loop stands, whose iterations after the first are tail calls it makes of
  ;; itself. For stack traces its iterations are calls of a procedure here (inside %while), the
  ;; first made through jwhile-first, so that a frame shows which it is.
  (define (loop-fn? code)
    (and pos-marks?
         (let has-fn? ([e code])
           (and (pair? e) (not (eq? (car e) 'quote))
                (or (eq? (car e) '%tf-fn) (has-fn? (car e)) (has-fn? (cdr e)))))))
  (define (loop-fn code) `(%while ,(if cur-map (car cur-map) 0) ,(if cur-map (cdr cur-map) 0) ,code))
  ;; The loop (let lp ([i init]) (if test (begin body (lp next)) (void))), i a Scheme variable.
  (define (iterate-code i init test body next)
    (let ([lp (temp "loop")])
      (if (loop-fn? body)
          (let ([it (temp "while")])
            (loop-fn `(let ([,it (lambda (,i) ,body (void))] [,i ,init])
                        (if ,test
                            (begin (%rt jwhile-first ,it ,i)
                                   (let ,lp ([,i ,next]) (if ,test (begin (,it ,i) (,lp ,next)) (void))))
                            (void)))))
          `(let ,lp ([,i ,init]) (if ,test (begin ,body (,lp ,next)) (void))))))
  ;; A loop of the Janet-visible counter i from init (Scheme code) while (cmp i end), stepping
  ;; by (op i step); end and step are Scheme variables, or step is the literal 1. While i and end
  ;; are fixnums the test and step are inline fixnum ops: a normalized fixnum is within 2^53, so
  ;; fx+/fx- cannot overflow, and with a step of 1 the next i stays between i and end, so needs no
  ;; jnorm. Other bounds (flonums, NaN, nil, non-numbers) take the runtime comparison and $+/$-.
  (define (counted-loop i init end step cmp op nil-end body env)
    (let* ([mi (mangle i)]
           [fxcmp (cdr (assq cmp '((< . fx<) (<= . fx<=) (> . fx>) (>= . fx>=))))]
           [rtcmp (cdr (assq cmp '((< . $<) (<= . $<=) (> . $>) (>= . $>=))))]
           [slow `(,rtcmp ,mi ,end)]
           [slow (if (eq? nil-end 'num) slow `(if ($nil? ,end) ,nil-end ,slow))]
           [rtop (if (eq? op '+) '$+ '$-)] [fxop (if (eq? op '+) 'fx+ 'fx-)]
           [next (if (eqv? step 1)
                     ;; An op with an immediate operand, whose error is its own (vm.c).
                     `(if (and (fixnum? ,mi) (fixnum? ,end)) (,fxop ,mi 1)
                          (if (number? ,mi) (,rtop ,mi 1) ($arith-imm ,(symbol->string op) ,mi 1)))
                     `(if (and (fixnum? ,mi) (fixnum? ,step)) (jnorm (,fxop ,mi ,step)) (,rtop ,mi ,step)))])
      (iterate-code mi init `(if (and (fixnum? ,mi) (fixnum? ,end)) (,fxcmp ,mi ,end) ,slow)
                    (lower-dropped (list body) (extend env (list i))) next)))
  (define (lower-repeat a env)
    ;; boot.janet's loop: the count itself goes down to 0, whatever it is.
    (let ([i (temp "i")] [n (temp "n")])
      `(let ([,n ,(lower (car a) env)])
         ,(iterate-code i n `(if (fixnum? ,i) (fx> ,i 0) ($> ,i 0)) (lower-body (cdr a) env)
                        `(if (fixnum? ,i) (fx- ,i 1) ($dec ,i))))))
  (define (lower-each name a env)
    (let* ([ds (lower (cadr a) env)] [f (lower-loop-body (car a) (cddr a) env)])
      (if (loop-fn? f)
          (let ([d (temp "ds")])
            `(let ([,d ,ds])
               ,(loop-fn `(%rt ,(cdr (assq name '(($each . jwhile-each) ($eachk . jwhile-eachk) ($eachp . jwhile-eachp)))) ,d ,f))))
          `(,name ,ds ,f))))

  ;; Janet's special forms (specials.c) win over local bindings in head position.
  (define core-specials '(def var fn do if quote quasiquote unquote splice set break while upscope))
  (define (special name)
    (case name
      [(quote) (lambda (a env) (quote-data (car a) env #f))]
      [(quasiquote) (lambda (a env) (quote-data (car a) env #t))]
      [(short-fn) (lambda (a env) (lower-fn (expand-once a (lambda () (expand-short-fn a env))) env))]
      [(fn) (lambda (a env) (lower-fn (cons 'fn a) env))]
      [(do) (lambda (a env) (lower-body a env))]
      [(def var def- var-) (lambda (a env) (expr-def (cons name a) env))]
      [(defn defmacro defn- defmacro- import use)
       (lambda (a env) (lower-body (list (cons (core-sym name) a)) env))]
      ;; An import of a module lowered with the program (load-module): m is the variable of its
      ;; jmodule, or its file. A call of import*, in Janet.
      [(|janetc import|)
       (lambda (a env)
         (let ([c `($import-module ,(car a) ,(cadr a) ,(caddr a) ',(cadddr a) ',(list-ref a 4) ',(list-ref a 5) ,(list-ref a 6))])
           (if (and cur-map fn-source-marks? (not ct-lowering?))
               `(,(if (> fn-depth 0) '%at '%at0) ,(car cur-map) ,(cdr cur-map) ,c ,@(if (list-ref a 7) '(gone) '()))
               c)))]
      ;; A call of the program's own function that has a definer's name (see expand-macros).
      [(|janetc call|) (lambda (a env) (lower-application (car a) (cdr a) env))]
      ;; (%%core name args ...), in a prelude template: core macro name, where boot.janet's
      ;; template has none.
      [(%%core) (lambda (a env) (lower (cons (core-sym (car a)) (cdr a)) env))]
      [(upscope) (lambda (a env) (lower-body a env))]
      ;; Where a splice or an unquote has a meaning, it is not lowered as a form.
      [(splice) (lambda (a env) (fail "splice can only be used in function parameters and data constructors, it has no effect here"))]
      [(unquote) (lambda (a env) (fail "cannot use unquote here"))]
      ;; Placed by lower-program between the prelude and the program's forms.
      [(|janetc user code|) (lambda (a env) (set! core-code? #f) (set! base-env env) (set! base-macro-table (hashtable-copy (jmacro-table) #t)) (set! fn-source-marks? #t) (set! pos-marks? #t) (set! ref-vars? ref-vars-wanted) (set! interp-fibers? interp-wanted)
                              (set! early-place (list 'begin '(void)))
                              early-place)]
      ;; Placed before the import* of a native module; the driver links (janet cmod) for it.
      [(|janetc native module|) (lambda (a env) '(jcmod-install!))]
      ;; The program's last form when its source may bind main: as cli-main's run-main, main is
      ;; called with (dyn :args) once the top-level forms have run.
      [(|janetc run main|)
       (lambda (a env)
         (if (and (bound? env 'main) (not evals-yet?))
             (let ([m (lower 'main env)])
               `(jset-main! (lambda () (set! jtf-ta ,m) ($apply ,m ($->list ($dyn ,(kw-ref ($kw "args"))))))))
             (if evals-yet? '(jset-main-entry!) '(void))))]
      ;; Emitted after the prelude definitions a program uses: (janetc register-core name)
      ;; puts the prelude function in the core registry under its Janet name (see
      ;; jregister-core! in the runtime). The space keeps the form unspellable in Janet source.
      [(|janetc register-core|) (lambda (a env) `(jregister-core! ',(public-name (car a)) ,(lower (car a) env)))]
      ;; Installs boot.janet's macros for macex1 and dyn, in this process too, where macros of
      ;; the program (or, under runtime eval, the running code) may call macex.
      [(|janetc boot-macros|)
       (lambda (a env)
         (ct-eval `(jboot-macros! (,(mangle boot-macros-name))))
         `(jboot-macros! (,(mangle boot-macros-name))))]
      ;; A prelude function's call that boot.janet makes as a tail call (stack traces).
      [(%%tail) (lambda (a env) (let ([e (lower (car a) env)]) (if (> fn-depth 0) `(%at 0 0 ,e) e)))]
      ;; Always expanded (conditional-macro, or boot.janet's own).
      [(comptime compif compwhen) (lambda (a env) (fluid-let ([cur-map cur-map]) (lower (expand-macros (cons (core-sym name) a) env) env)))]
      [(as-macro) (lambda (a env) (lower (expand-as-macro (cons name a)) env))]
      ;; A def in the condition is visible in both branches (specials.c janetc_if condscope).
      [(if) (lambda (a env)
              (with-scope-defs (car a) env
                (lambda (env)
                  (unused-scope
                    (lambda ()
                      (let ([k (if (nil-form (car a) $=) 'true 'false)])   ; a condition with an error counts as nil
                        (lint-after
                          (lambda ()
                            (let ([c (truthy (lower (car a) env))])
                              (set! k (constant-cond (car a) env))
                              (let* ([branch (lambda (x) (unused-scope (lambda () (lower x env))))]
                                     [else-form (if (pair? (cddr a)) (caddr a) jnil)]
                                     ;; The branch a constant condition takes comes first.
                                     [else1 (and (eq? k 'false) (branch else-form))]
                                     [then (branch (cadr a))])
                                `(if ,c ,then ,(or else1 (branch else-form))))))
                          (lambda () (dead-code-lint! k (cdr a))))))))))]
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
      [(match) (lambda (a env)
                 (if (or (user-binding? '=) (user-binding? 'and))
                     (lower (expand-match (car a) (cdr a) core-sym fail) env)
                     (lower-match a env)))]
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
      [(++ --) (lambda (a env) (lower-set (car a) (list (core-sym (if (eq? name '++) '+ '-)) (car a) 1) env))]
      [(+= -= *= /=) (lambda (a env)
                       (lower-set (car a) (cons (core-sym (string->symbol (substring (symbol->string name) 0 1))) a) env))]
      ;; User-facing loops own `break`; the %% variants are the targets of `loop` rewriting and do not.
      ;; A loop whose condition is a constant that ends it is not compiled further.
      [(while) (lambda (a env) (if (never-loops? (car a) env) `(begin ,(lower (car a) env) (void)) (with-break (lambda () (with-scope-defs (car a) env (lambda (env) (lower-while a env)))))))]
      [(%%while) lower-while]
      [(repeat) (lambda (a env)
                  (with-break (lambda () (if (user-binding? 'as-macro) (lower (repeat-form (car a) (cdr a)) env) (lower-repeat a env)))))]
      [(%%repeat) lower-repeat]
      [(for) (lambda (a env)
               (with-break
                 (lambda ()
                   (let* ([i (temp "i")] [e (temp "end")] [start (lower (cadr a) env)])
                     `(let* ([,i ,start] [,e ,(lower (caddr a) env)])
                        ,(counted-loop (car a) i e 1 '< '+ 'num (cons 'do (cdddr a)) env))))))]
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
                 (cond [(null? a) `(,break-target (void))]
                       [break-nil? `(begin ,(lower (car a) env) (,break-target (void)))]
                       [else `(,break-target ,(lower (car a) env))]))]
      [(loop) (lambda (a env)
                (let ([lower-loop (lambda () (lower (loop-forms (tuple-items (car a)) (cdr a)) env))])
                  ;; Without a binding or a :repeat it is no loop: a break is not its own.
                  (if (let once? ([s (tuple-items (car a))])
                        (or (null? s)
                            (and (jkw? (car s)) (not (string=? (jkw-name (car s)) "repeat")) (once? (cddr s)))))
                      (lower-loop)
                      (with-break (lambda () `(begin ,(lower-loop) (void)))))))]
      [(seq) (lambda (a env)
               (let ([acc (jgensym)])
                 (lower `(do (def ,acc (,(core-sym 'array))) (,@(via-as-macro 'loop) ,(car a) (,(core-sym 'array/push) ,acc (do ,@(cdr a)))) ,acc) env)))]
      [(generate) (lambda (a env) (lower `(,(core-sym 'fiber/new) (fn ,($kw "generate") #() (,@(via-as-macro 'loop) ,(car a) (,(core-sym 'yield) (do ,@(cdr a))))) ,($kw "yi")) env))]
      [(coro) (lambda (a env) (lower `(,(core-sym 'fiber/new) (fn ,($kw "coro") #() ,@a) ,($kw "yi")) env))]
      ;; boot.janet: (ev/spawn & body) is (ev/go (fn [&] ;body)); ev/do-thread and ev/spawn-thread
      ;; are (ev/thread (fn [&] ;body)), the latter with :n. ev/gather is a prelude macro.
      [(ev/spawn) (lambda (a env) (lower `(,(core-sym 'ev/go) (fn ,($kw "spawn") #() ,@a)) env))]
      [(ev/do-thread) (lambda (a env) (lower `(,(core-sym 'ev/thread) (fn ,($kw "do-thread") #() ,@a)) env))]
      [(ev/spawn-thread) (lambda (a env) (lower `(,(core-sym 'ev/thread) (fn ,($kw "spawn-thread") #() ,@a) ,jnil ,($kw "n")) env))]
      ;; (try body ([err fib] catch...)): err and fib are optional. Without fib the error is
      ;; caught in place; with fib the body runs in a fiber, as boot.janet's try does, so fib
      ;; names the fiber that raised. The body is a function's in boot.janet: a break leaves it.
      [(try) (lambda (a env)
               (let* ([handler (cadr a)]
                      [bind (let ([b (car handler)])
                              (if (jarray? b) ($->list b) (tuple-items b)))])
                 (if (or (and (pair? bind) (pair? (cdr bind))) (user-binding? 'let))
                     ;; boot.janet's expansion names let plainly, so a program's own let applies.
                     (let ([r (jgensym)] [f (jgensym)])
                       (lower `(let #(,f (,(core-sym 'fiber/new) (fn ,($kw "try") #() ,(car a)) ,($kw "ie")) ,r (,(core-sym 'resume) ,f))
                                 (if (,(core-sym '=) (,(core-sym 'fiber/status) ,f) ,($kw "error"))
                                   (do ,@(if (pair? bind) `((def ,(car bind) ,r)) '())
                                       ,@(if (and (pair? bind) (pair? (cdr bind))) `((def ,(cadr bind) ,f)) '())
                                       ,@(cdr handler))
                                   ,r))
                              env))
                     (let ([v (temp "t")])
                       (let-values ([(binds names) (if (pair? bind) (destructure (car bind) `(jcaught-value ,v) env) (values '() '()))])
                         `(let ([,v ,(try-call `(fn ,($kw "try") #() ,(car a)) env)])
                            (if (jcaught? ,v)
                                (let* ,binds ,(lower-body (cdr handler) (extend env names)))
                                ,v)))))))]
      [(-> ->>) (lambda (a env) (thread name a env (eq? name '->>)))]
      [(comment) (lambda (a env) '(void))]
      [else #f]))

  ;; Calls (fn :name [] body...), giving its value or a jcaught holding the error it raised.
  ;; The call is the frame of what is a fiber's resume in Janet (%try-call, mark-frames). The
  ;; function is only a frame: it is never a value, and its locals and closures are those of
  ;; the code around it (fn-depth, activation tokens and recorded sources do not see it).
  (define (try-call f env)
    (let* ([l (if cur-map (car cur-map) 0)] [c (if cur-map (cdr cur-map) 0)]
           [body (cdddr f)]
           [code (with-break (lambda () (lower-body body env)))])
      `(%try-call ,l ,c
         (letrec ([%jtry (%tf-fn ,(jkw-name (cadr f))
                                 ,(frame-source)
                                 %jtry %jtry (lambda () (%pos ,l ,c ,code)))])
           %jtry))))

  ;; ---- program -----------------------------------------------------------------------------------
  ;; Lowers a whole file to `(jmain (lambda () ...))`, with keywords hoisted. `dir` is where
  ;; relative imports resolve.
  ;; ---- prelude ----------------------------------------------------------------------------
  ;; Whether Janet's core environment has a binding x.
  (define (core-name? x)
    (and (or (hashtable-ref (builtins) x #f) (hashtable-ref prelude-public x #f) (memq x eval-names)
             (special x))
         #t))
  ;; The prelude with each definition bound under its core name (see core-sym). Only the
  ;; defined names change: the bodies find the others through canon.
  (define (bind-prelude prelude)
    (hashtable-clear! prelude-public)
    (hashtable-clear! prelude-private)
    (for-each (lambda (f)
                (for-each (lambda (n)
                            (if (memq (car f) '(def- var- defn- defmacro-))
                                (hashtable-set! prelude-private n (string->symbol (format "private ~a" n)))
                                (hashtable-set! prelude-public n (core-sym n))))
                          (definer-names f)))
              prelude)
    (map (lambda (f)
           (if (and (pair? f) (pair? (definer-names f)))
               (cons* (case (car f) [(def-) 'def] [(var-) 'var] [(defn-) 'defn] [(defmacro-) 'defmacro] [else (car f)])
                      (prelude-name (cadr f))
                      (cddr f))
               f))
         prelude))
  ;; Prelude definitions the program needs: those whose names it (or a module it imports)
  ;; mentions before defining the name itself, or another needed prelude definition mentions.
  ;; Mentions are found syntactically, so a local binding that shadows a prelude name only
  ;; costs code size. prelude is bind-prelude's.
  (define (prelude-forms prelude forms dir)
    (let ([index (make-eq-hashtable)] [seen-files (make-hashtable string-hash string=?)]
          [mentioned (make-eq-hashtable)] [needed (make-eq-hashtable)])
      (define walking '())
      (define import? #f)   ; whether something has an import that calls import*
      (define (walk x k)
        (cond [(symbol? x) (k x)]
              [(pair? x) (walk (car x) k) (walk (cdr x) k)]
              [(vector? x) (vector-for-each (lambda (e) (walk e k)) x)]
              [(and (or (jarray? x) (jdict? x)) (memq x walking)) (void)]   ; it holds itself
              [(jarray? x) (fluid-let ([walking (cons x walking)]) (for-each (lambda (e) (walk e k)) ($->list x)))]
              [(jdict? x) (fluid-let ([walking (cons x walking)]) (for-each (lambda (e) (walk e k)) (dict-kvs x)))]))
      (for-each (lambda (f) (for-each (lambda (n) (hashtable-set! index n f)) (definer-names f))) prelude)
      (let scan ([forms forms] [dir dir])
        (let ([own (make-eq-hashtable)])
          (for-each (lambda (f)
                      (define names (definer-names f))
                      ;; varfn does not replace a core definition (see after-varfns).
                      (define (own!) (unless (and (pair? f) (eq? (car f) 'varfn)) (for-each (lambda (n) (hashtable-set! own n #t)) names)))
                      (define (mention! x) (walk x (lambda (s) (unless (hashtable-ref own s #f) (hashtable-set! mentioned s #t)))))
                      (when (and ct-env-building? (touches-modules? f)) (set! modules-touched? #t))
                      (cond ;; A function's body means the function itself by its name.
                            [(and (pair? f) (memq (car f) '(defn defn-)) (pair? (cdr f))) (own!) (mention! (cons (car f) (cddr f)))]
                            [(and (pair? names) (symbol? (cadr f))) (mention! (cons (car f) (cddr f))) (own!)]
                            [else (mention! f) (own!)])
                      ;; match then takes boot.janet's expansion, which calls indexed?.
                      (when (or (memq '= names) (memq 'and names)) (hashtable-set! mentioned 'indexed? #t))
                      ;; The modules it may import, wherever the import is.
                      (let imports ([x f])
                        (cond [(vector? x) (vector-for-each imports x)]
                              [(pair? x)
                               (when (and (memq (car x) '(import use)) (pair? (cdr x)) (list? x) (handled? (car x) (cdr x)))
                                 (for-each
                                   (lambda (spec)
                                     (let ([found (and ct-env-building? (import-file (car spec) dir))])
                                       (if (eq? (import-mode found (cdr spec) #t) 'run-time)
                                           (hashtable-set! mentioned 'import* #t)
                                           (begin
                                             (set! import? #t)
                                             (unless (hashtable-ref seen-files (car found) #f)
                                               (hashtable-set! seen-files (car found) #t)
                                               (scan (read-janet-program (jnative (car found))) (file-dir (car found))))))))
                                   (import-specs x)))
                               (imports (car x)) (imports (cdr x))])))
                    forms)))
      (when (and import? modules-touched?) (hashtable-set! mentioned 'import* #t))
      (for-each (lambda (n) (hashtable-set! mentioned n #t)) prelude-wanted)
      (when ct-env-building? (set! form-ends? (hashtable-ref mentioned 'propagate #f)))
      (let need ([names (vector->list (hashtable-keys mentioned))])
        (for-each (lambda (n)
                    (let ([f (hashtable-ref index (if (eq? n boot-macros-name) n (or (prelude-name n) n)) #f)])
                      (when (and f (not (hashtable-ref needed f #f)))
                        (hashtable-set! needed f #t)
                        (when (and ct-env-building? (memq (core-sym 'dofile) (definer-names f))) (set! form-ends? #t))
                        (let ([more '()])
                          (walk f (lambda (s) (set! more (cons s more))))
                          (need (if (memq (core-sym 'macex1) (definer-names f)) (cons boot-macros-name more) more))))))
                  names))
      (filter (lambda (f) (hashtable-ref needed f #f)) prelude)))
  ;; The prelude function that makes the table of boot.janet's macros (see jboot-macros!).
  (define boot-macros-name '|private macex-boot-macros|)

  ;; ---- runtime eval ------------------------------------------------------------------
  ;; A program that needs it (compiler-needed?) is linked with this library, so eval lowers forms at run time exactly as
  ;; janetc does at build time and runs them with Chez's interpreter in the macro environment.
  ;; Free symbols resolve through the environment table (the program's top-level defs and defns
  ;; are registered there by binding-entries), then through prelude definitions loaded on demand.
  (define eval-names '(eval compile curenv make-env native))
  (define free-symbol-hook #f)
  ;; True while runtime eval lowers in a program that links Janet's compiler (marshal or
  ;; disasm): functions it makes record their source forms as the program's own do. In place of
  ;; a file they record the eval environment, which Janet's compiler resolves free names in.
  (define eval-sources? #f)
  ;; True while eval lowers for an environment that does not inherit from root-env: as in
  ;; Janet, no core or prelude names are visible there.
  (define eval-isolated? #f)
  (define eval-prelude-src #f)
  (define eval-prelude #f)
  ;; The prelude names loaded: name -> #t, or defined once its definition has been lowered.
  (define eval-loaded #f)
  (define (note-loaded! names)
    (when (and eval-loaded core-code?) (for-each (lambda (n) (hashtable-set! eval-loaded n 'defined)) names)))
  ;; The prelude's text and the names it defines, for a program linked with this library.
  (define eval-prelude-names #f)
  (define (set-eval-prelude! src names) (set! eval-prelude-src src) (set! eval-prelude-names names))
  (define (prelude-public-names) (or eval-prelude-names (vector->list (hashtable-keys prelude-public))))
  (define eval-procs
    (lambda () (list (cons 'eval $eval) (cons 'compile $compile) (cons 'curenv $curenv) (cons 'make-env $make-env)
                     (cons 'native $native))))
  (define (eval-init!)
    ;; There is one macro environment, which the program being built has.
    (when ct-env-building? (want-dynamic!))
    (unless eval-loaded
      (init-ct-env!)
      (set! eval-loaded (make-eq-hashtable))
      (set! eval-prelude (bind-prelude (if eval-prelude-src (read-janet-string eval-prelude-src "boot.janet") '())))))
  (define (env-lookup env x)
    (entry-ref (if (jtable? env) (jenv-ref env x) jnil)))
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
         (let ([e (jenv-ref eval-env x)])
           (and (jtable? e)
                (or (jarray? ($get e ($kw "ref")))
                    (not (eq? ($get e ($kw "value")) (guard (c [#t (void)]) (ct-eval (rt-name x))))))
                (entry-ref e)))))
  (define (eval-hook env)
    (lambda (x)
      (cond [(env-lookup env x)]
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
    ;; A definition the program has itself is shared with it: module/paths is one table.
    (define (share! f)
      (let ([n (definer-names f)])
        (when (and (pair? n) (null? (cdr n)) (not (hashtable-ref eval-loaded (car n) #f)) (core-public (car n)) (not (eq? (car f) 'defmacro)))
          (let ([v ($get $load-image-dict (core-public (car n)))])
            (unless (eq? v jnil)
              (define-top-level-value (mangle (car n)) v ct-env)
              (hashtable-set! eval-loaded (car n) 'defined))))))
    (for-each share! (prelude-forms eval-prelude forms "."))
    (let ([need (filter (lambda (f) (not (for-all (lambda (n) (hashtable-ref eval-loaded n #f)) (definer-names f))))
                        (prelude-forms eval-prelude forms "."))])
      (for-each (lambda (f) (for-each (lambda (n) (hashtable-set! eval-loaded n #t)) (definer-names f))) need)
      ;; Prelude code is not the user's: it reports no lints.
      (unless (null? need) 
        (fluid-let ([eval-env #f] [fn-source-marks? #f] [pos-marks? #f] [core-code? #t] [fn-depth 0] [ct-lowering? #f] [current-dir "."]
                    [break-target #f] [defn-self #f] [eval-lints #f] [cur-map #f])
          (lower-body* (append need (core-registrations need)) '() #f)))))
  ;; The registration forms for the public prelude functions among forms, and for its tables
  ;; (module/paths).
  (define (core-registrations forms)
    (define (registered f)
      (case (and (pair? f) (car f))
        [(defn) (definer-names f)]
        [(def) (if (or (string? (car (last-pair f))) (jkw? (car (last-pair f)))) '() (definer-names f))]
        [else '()]))
    (append
      (map (lambda (n) (list '|janetc register-core| n)) (filter core-public (apply append (map registered forms))))
      (if (exists (lambda (f) (memq boot-macros-name (definer-names f))) forms) '((|janetc boot-macros|)) '())))
  ;; Lowering errors read as Janet's compiler messages ("unknown symbol x"), without the who.
  (define (condition-text c)
    (if (and (who-condition? c) (memq (condition-who c) '(janetc janetc-macro janet-read)) (message-condition? c)
             (not (and (irritants-condition? c) (pair? (condition-irritants c)))))
        (condition-message c)
        (let ([v (jerror-value c)]) ($string v))))
  ;; form -> (values thunk #f), or (values #f message) when it does not compile; eval-error-map
  ;; is then the position (line . column) of the error, -1 when it has none.
  (define eval-error-map #f)
  (define eval-error-fiber #f)   ; the fiber of the macro that failed, or #f
  ;; A paren tuple built at run time is a mutable vector; see macro-result.
  (define (runtime-form x) (macro-result x))
  (define (eval-compile form env . source)
    (eval-init!)
    (set! form (runtime-form form))
    (set! eval-error-map #f)
    (set! eval-error-fiber #f)
    (guard (c [#t (set! eval-error-fiber (failed-macro-fiber c)) (values #f (condition-text c))])
      (let ([code (fluid-let ([free-symbol-hook (eval-hook env)] [eval-env env] [fn-depth 0] [break-target #f] [const-pool '()]
                              [eval-source (if (pair? source) (car source) "eval")]
                              [eval-map (or (sourcemap-of form) '(-1 . -1))]
                              [eval-body-map (or (sourcemap-of form) '(-1 . -1))]
                              [pos-marks? #t] [cur-map '(-1 . -1)] [block-map '(-1 . -1)] [last-pos #f]
                              [module-in #f] [prog-lints #f] [eval-lints wanted-lints] [wanted-lints #f] [lowered-entries '()]
                              [ct-lowering? #f] [current-dir "."] [core-code? #f]
                              [expansions (make-weak-eq-hashtable)] [noting-dropped? #f]
                              ;; What earlier forms defined is in env, each environment having its own.
                              [macros (make-eq-hashtable)] [form-macros '()] [top-defs (make-eq-hashtable)]
                              [eval-isolated? (let loop ([e env]) (cond [(eq? e $root-env) #f]
                                                                        [(jtable? e) (loop ($table/getproto e))]
                                                                        [else #t]))])
                    (unless eval-isolated? (eval-load-prelude! (list form)))
                    (let ([rec? (bc-native-compiler-installed?)])
                      (fluid-let ([eval-sources? rec?] [fn-source-marks? rec?] [fn-source-file `(quote ,(cons env eval-source))])
                        (let ([x (with-exception-handler
                                   (lambda (c) (set! eval-error-map cur-map) (raise-continuable c))
                                   (lambda () (unused-scope (lambda () (lower-body* (list form) '() #t)))))])
                          (when (and (not (jvm-functions?)) (debugging? form)) (jvm-functions!))
                          (or (and compile-bytecode (runs-as-bytecode? env) (bytecode-thunk form env))
                              ;; The form's function, which is named thunk.
                              `(letrec ([%thunk (%tf-fn "thunk" ,(frame-source) %thunk %thunk (lambda () (%thunk-body ,x)))]) %thunk))))))])
        (if (procedure? code)
            (values code #f)
            (let ([thunk (fluid-let ([eval-sources? (bc-native-compiler-installed?)]) (ct-eval code))])
              (jfn-named! thunk "thunk")
              (values thunk #f))))))
  ;; Code evaluated under (dyn :debug), or in a program that uses debug/step, breakpoints or the
  ;; debugger, runs as Janet's bytecode: what they show and stop at are its instructions.
  ;; The form that was lowered as bytecode, or #f. The bytecode compiler makes the entries of what
  ;; the form defines itself, and until then finds the earlier ones.
  (define (bytecode-thunk form env)
    (define (current? p) (eq? ($table/rawget env (car p)) (cadr p)))
    (let ([made (filter current? lowered-entries)])
      (for-each (lambda (p) (when (current? p) ($put env (car p) (cddr p)))) lowered-entries)
      (or (compile-bytecode form (lambda (x) (debugged-expand x '())) env eval-source)
          (begin (for-each (lambda (p) ($put env (car p) (cadr p))) made) #f))))
  (define compile-bytecode #f)
  (define (set-compile-bytecode! f) (set! compile-bytecode f))
  (define (runs-as-bytecode? env)
    (or (jvm-functions?) (and (jtable? env) (jtruthy ($get env ($kw "debug"))))))
  (define (debugged-expand x env)
    (let ([name (public-name (car x))])
      (if (and (memq name definers) (not (macro-form? x env)) (not (bound? env (car x))) (not (eval-entry name)))
          (values 'special name)
          (dropped-expand x env))))
  ;; boot.janet's eval and run-context call it in tail position.
  (define (run-thunk thunk) (set! jtf-ta thunk) (thunk))
  ;; The function of core macro `name`. Macros of Janet's (defn, when, and, ...) that janetc
  ;; lowers as special forms have, while a program is built, a function that returns the form
  ;; unchanged; the others, and those a program sees, are boot.janet's.
  (define (special-macro? x) (and (special x) (not (memq x core-specials)) #t))
  ;; The core macro whose function f is, by which (as-macro ,when ...) is Janet's when whatever
  ;; the program defines, or #f.
  (define (core-macro-name f) (or (jboot-macro-name f) (hashtable-ref core-expander-names f #f)))
  (define core-expanders (make-eq-hashtable))
  (define core-expander-names (make-weak-eq-hashtable))
  (define (core-expander name)
    (or (hashtable-ref core-expanders name #f)
        (let ([f (lambda args (cons (core-sym name) args))])
          (hashtable-set! core-expander-names f name)
          (hashtable-set! core-expanders name f)
          f)))
  (define (jmacro-value name) (or (core-macro-value name) (unknown-macro name)))
  (define (core-macro-value name)
    (cond
      [(jboot-macro name)]
      [ct-env-building?
       ;; A macro body of the program being built: the form it makes is lowered as the macro.
       (core-expander name)]
      [else (eval-init!) (load-boot-macros!) (jboot-macro name)]))
  (define (unknown-macro name) ($error ($string "unknown symbol " ($describe name))))
  ;; Under runtime eval, reads boot.janet's macros from the prelude.
  (define (load-boot-macros!)
    (fluid-let ([free-symbol-hook (eval-hook $root-env)])
      (eval-load-prelude! (list 'macex1))))
  ;; True in the process that builds a program.
  (define ct-env-building? #f)
  ;; How Janet's compiler would see the global `name` in `env`, for (janetc bytecode):
  ;; (values kind value), kind 'def, 'var (value: the ref array), 'macro (value: the
  ;; expander), 'special (a macro of Janet's that janetc lowers itself), or #f (unknown).
  ;; A core-sym name is Janet's own definition whatever env binds.
  (define (janetc-global name env)
    (eval-init!)
    (let* ([pub (public-name name)] [h (core-sym pub)]
           [e (if (and (jtable? env) (not (core-public name))) (jenv-ref env name) jnil)])
      (cond
        [(jtable? e) (let ([b (entry-binding e)]) (values (car b) (cdr b)))]
        [(memq pub core-specials) (values #f #f)]
        [(special pub) (values 'special #f)]
        [else
         (unless (or (hashtable-ref core-macros h #f) (hashtable-ref (builtins) pub #f))
           (guard (c [#t (void)])
             (fluid-let ([free-symbol-hook (eval-hook env)])
               (eval-load-prelude! (list pub)))))
         (cond [(hashtable-ref core-macros h #f) => (lambda (m) (values 'macro m))]
               [(hashtable-ref eval-loaded h #f)
                (guard (c [#t (values #f #f)]) (values 'def (ct-eval (mangle h))))]
               [(or (hashtable-ref (builtins) pub #f) (memq pub eval-names))
                (guard (c [#t (values #f #f)]) (values 'def (ct-eval (builtin-value-name pub))))]
               [else (values #f #f)])])))
  ;; The environment given, or the fiber's: one without any gets an empty one (compile.c
  ;; cfun_compile), where no core name is bound.
  (define (env-arg rest)
    (if (and (pair? rest) (jtable? (car rest)))
        (car rest)
        (let ([e ($curenv)] [f ($fiber/current)])
          (if (and (eq? e jnil) (not (eq? f jnil)))
              (let ([e ($make-table)]) ($fiber/setenv f e) e)
              e))))
  (define $curenv
    (case-lambda
      [() ($curenv 0)]
      [(n)
       (let ([f ($fiber/current)])
         (let loop ([e (if (eq? f jnil) jnil ($fiber/getenv f))] [n (if (fixnum? n) n 0)])
           (if (or (eq? e jnil) (<= n 0)) e (loop ($table/getproto e) (- n 1)))))]))
  (define $make-env
    (case-lambda
      [() ($make-env jnil)]
      [(parent) ($table/setproto ($make-table) (if (jtable? parent) parent $root-env))]))
  ;; A form's (line . column) when it has a source position (compile.c janetc_value).
  (define (sourcemap-of x)
    (and (or (pair? x) (and (vector? x) (fx> (vector-length x) 0)))
         (let ([m (guard (c [#t '#(-1 -1)]) ($tuple/sourcemap x))])
           (and (fx>= (vector-ref m 0) 0) (cons (vector-ref m 0) (vector-ref m 1))))))
  ;; The arguments of f, eval: one, and one that may be left out. They take a list:
  ;; Chez 10 would inline the clause of a case-lambda that adds nil, and the call's place with it.
  (define (form-and-env f args)
    (case (length args)
      [(1) (values (car args) jnil)]
      [(2) (values (car args) (cadr args))]
      [else ($arity-fail f (length args) 2)]))
  (define ($eval . args)
    (let-values ([(form env) (form-and-env $eval args)])
      (check-compile-args (list form env))
      (let-values ([(thunk msg) (eval-compile form (env-arg (list env)))])
        (if thunk (run-thunk thunk) ($error msg)))))
  ;; Janet's compile returns a function, or a table describing the compile error.
  ;; The fourth argument, an array, collects maclintf warnings as [level line column message].
  ;; compile.c cfun_compile's checks: the sandbox, then its arguments.
  (define (check-compile-args args)
    (define (arg i ok? what)
      (when (> (length args) i)
        (let ([x (list-ref args i)])
          (unless (ok? x) ($error (format "bad slot #~a, expected ~a, got ~a" i what ($describe x)))))))
    (sandbox-assert sb-compile)
    (let ([n (length args)])
      (cond [(= n 0) ($error "arity mismatch, expected at least 1, got 0")]
            [(> n 4) ($error (format "arity mismatch, expected at most 4, got ~a" n))]))
    (arg 1 (lambda (x) (or (eq? x jnil) (jtable? x))) "table")
    (arg 2 (lambda (x) (or (eq? x jnil) (string? x) (jkw? x))) "string or keyword")
    (arg 3 (lambda (x) (or (eq? x jnil) (jarray? x))) "array"))
  (define ($compile . args) (check-compile-args args) (apply compile-form args))
  (define (compile-form form . opt)
    (let ([lints (and (= (length opt) 3) (jarray? (caddr opt)) (caddr opt))])
      (let-values ([(thunk msg) (fluid-let ([wanted-lints lints])
                                  (eval-compile form (env-arg opt)
                                                (let ([s (and (>= (length opt) 2) (cadr opt))])
                                                  (cond [(string? s) s] [(jkw? s) (jkw-name s)] [else jnil]))))])
        (or thunk
            (let ([t ($make-table ($kw "error") msg)])
              (when (and eval-error-map (> (car eval-error-map) 0))
                ($put t ($kw "line") (car eval-error-map))
                ($put t ($kw "column") (cdr eval-error-map)))
              (when eval-error-fiber ($put t ($kw "fiber") eval-error-fiber))
              t)))))
  ;; Whether forms name a function that shows or stops at the VM's instructions. The functions of
  ;; such a program, and code it evaluates, run as bytecode (runtime.sls, jvm-functions!).
  (define (debugging? forms)
    (let scan ([x forms])
      (cond [(symbol? x) (and (memq x debugging-names) #t)]
            [(pair? x) (or (scan (car x)) (scan (cdr x)))]
            [(vector? x) (exists scan (vector->list x))]
            [else #f])))
  (define debugging-found? #f)   ; whether a module that does was found as the program was lowered before
  (define (read-module-forms file)
    (let ([forms (read-janet-program (jnative file))])
      (unless (or debugged? eval-env (not (debugging? forms))) (raise (make-wanted '(debugging))))
      forms))
  (define debugged? #f)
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
    ;; What macros print is shown at the end, once, not for each time lowering starts again.
    ;; That of a form with an error, which is not lowered again, comes last.
    (define failed-out "")
    (define failed-err "")
    (define (finish . results)
      (note-output!)
      (display (string-append out-text failed-out))
      (display (string-append err-text failed-err) (current-error-port))
      (apply values results))
    (define (report c) (error-report (and (who-condition? c) (condition-who c)) (condition-text c) (failed-macro-fiber c)))
    (set! module-stops '())
    (set! prelude-wanted '())
    (set! dynamic-forms '())
    (set! evals-found? #f)
    (set! debugging-found? #f)
    (set! evaling-modules '())
    ;; lints: those of the forms up to the one with the error.
    (let try ([at #f] [text #f] [code #f] [lints #f])
      (set! stop-at at) (set! stop-code code) (set! prog-lints '())
      (let ([r (call/cc
                 (lambda (k)
                   (set! wanted-k k)
                   (start-output!)
                   (with-exception-handler
                     (lambda (c)
                       (cond [(wanted? c) (k c)]
                             ;; It has a name that an eval must have defined, maybe as a macro.
                             [(and form-guard (pair? (guard-record-needs form-guard)) (not (and (warning? c) (not (serious-condition? c)))))
                              (k (make-wanted (list 'form cur-form)))]
                             [(and (warning? c) (not (serious-condition? c))) (raise-continuable c)]
                             [else (set! failed-out (string-append failed-out (get-output-string out)))
                                   (set! failed-err (string-append failed-err (get-output-string err)))
                                   (k (cons (report c) (if hoisting (vector form-seq (failed-macro-fiber c)) form-seq)))]))
                     (lambda ()
                       (parameterize ([current-output-port out] [current-error-port err])
                         (list (lower-program forms dir prelude file)))))))])
        (set! wanted-k #f)
        ;; Those a macro was loading when it was given up.
        ($table/clear $module/loading)
        (cond [(wanted? r)
               (let ([w (wanted-name r)])
                 (cond [(symbol? w) (set! prelude-wanted (cons w prelude-wanted))]
                       [(eq? (car w) 'form) (set! dynamic-forms (cons (cdr w) dynamic-forms))]
                       [(eq? (car w) 'vars) (set! evals-found? #t)]
                       [(eq? (car w) 'debugging) (set! debugging-found? #t)]
                       [else (set! evaling-modules (cons (cdr w) evaling-modules))]))
               (try at text code lints)]
              [(vector? (cdr r))
               ;; An error in a module that an import loads as the program runs: that import fails.
               (cond [(assv (vector-ref (cdr r) 0) module-stops) (set! prog-lints #f) (set! stop-at #f) (finish #f '() (let ([t (car r)]) (if (pair? t) (string-append (car t) (cdr t)) t)))]
                     [else (set! module-stops (cons (cons* (vector-ref (cdr r) 0) (car r) (vector-ref (cdr r) 1)) module-stops))
                           (try at text code lints)])]
              [(null? (cdr r))
               (let ([warnings (map (lambda (l) (format "~a: compile warning (~a): ~a\n" (place (car l) (cadr l)) (caddr l) (cadddr l)))
                                    (filter (lambda (l) (member (caddr l) '("relaxed" "normal"))) (reverse (or lints prog-lints))))])
                 (set! prog-lints #f) (set! stop-at #f)
                 ;; Forms run from their source do not repeat them.
                 (finish (if (and evals-seen? (pair? warnings)) `(begin (jwarnings! ',warnings) ,(car r)) (car r)) warnings text))]
              ;; An error before the program's own forms is janetc's.
              [(or (= (cdr r) 0) (and at (>= (cdr r) at)))
               (set! prog-lints #f) (set! stop-at #f)
               (finish #f '() (car r))]
              [else (try (cdr r) (car r) `(begin ($eprin ,(car r)) ($os/exit 1)) prog-lints)]))))
  ;; Call sites and lambdas marked (%ann i e) by mark-frames become Chez annotations whose
  ;; source position is i, an index into the site table that sfd stands for; with inspector
  ;; information, each return point keeps its call's. Returns the annotated code and the plain.
  (define (sites-descriptor) (make-source-file-descriptor "janetc-sites" (open-bytevector-input-port (bytevector))))
  (define (ann? x) (and (pair? x) (eq? (car x) '%ann) (pair? (cdr x)) (fixnum? (cadr x)) (pair? (cddr x)) (null? (cdddr x))))
  (define annotate-sites
    (case-lambda
      [(x) (annotate-sites x (sites-descriptor))]
      [(x sfd)
       (let ann ([x x])
         (cond [(ann? x)
                (let-values ([(a s) (ann (caddr x))])
                  (values (make-annotation a (make-source-object sfd (cadr x) (+ (cadr x) 1)) s) s))]
               [(and (pair? x) (eq? (car x) 'quote)) (values x x)]
               [(pair? x)
                (let-values ([(a1 s1) (ann (car x))] [(a2 s2) (ann (cdr x))])
                  (values (if (and (eq? a1 (car x)) (eq? a2 (cdr x))) x (cons a1 a2))
                          (if (and (eq? s1 (car x)) (eq? s2 (cdr x))) x (cons s1 s2))))]
               [else (values x x)]))]))
  ;; The marks for Chez's interpreter, which keeps no annotations: a marked call that is not in
  ;; tail position is made through japp, whose frame holds the call's site.
  (define (interpreter-marks code sites)
    (define (pure? f)   ; a macro, or a Chez procedure that calls no other
      (and (symbol? f)
           (not (memv (string-ref (symbol->string f) 0) '(#\$ #\%)))
           (not (memq f '(apply map for-each vector-for-each vector-map dynamic-wind call/cc call/1cc
                           with-exception-handler call-with-values)))))
    ;; own?: whether x is in the own lambda of a Janet function, not in one of janetc's inside it.
    (let conv ([x code] [tail? #f] [own? #f])
      (define (sub y) (conv y #f own?))
      (define (seq ys tail?)
        (if (pair? ys) (if (null? (cdr ys)) (list (conv (car ys) tail? own?)) (cons (sub (car ys)) (seq (cdr ys) tail?))) ys))
      (define (binds bs)
        (if (list? bs)
            (map (lambda (b) (if (and (pair? b) (pair? (cdr b)) (null? (cddr b))) (list (car b) (sub (cadr b))) b)) bs)
            bs))
      (define (fn-body f own?)
        (define (body ys)
          (if (null? (cdr ys)) (list (conv (car ys) #t own?)) (cons (conv (car ys) #f own?) (body (cdr ys)))))
        (define (least formals) (if (pair? formals) (+ 1 (least (cdr formals))) 0))
        ;; The interpreter checks the count of a plain lambda, but reports others without it: a
        ;; count that no clause takes fails in one of its own, and jfn-mask has the counts.
        (let* ([cls (map (lambda (cl) (cons (car cl) (body (cdr cl)))) (if (eq? (car f) 'lambda) (list (cdr f)) (cdr f)))]
               [mask (fold-left (lambda (m cl) (logor m (if (list? (car cl)) (ash 1 (length (car cl))) (- (ash 1 (least (car cl))))))) 0 cls)])
          (cond [(and (null? (cdr cls)) (or (list? (caar cls)) (= mask -1))) `(lambda ,@(car cls))]
                [(= mask -1) `(case-lambda ,@cls)]
                [else `(letrec ([%self (',jfn-mask! (case-lambda ,@cls [%args (',$arity-fail %self (length %args))]) ,mask)])
                         %self)])))
      (cond [(not (and (pair? x) (list? x))) x]
            [(ann? x)
             (let ([e (caddr x)])
               (cond [(not (pair? e)) e]
                     [(memq (car e) '(lambda case-lambda)) (fn-body e #t)]
                     [(or tail? (pure? (car e))) (map sub e)]
                     [else `(',japp ',(make-jtf-mark (vector-ref sites (cadr x)) own?) ,@(map sub e))]))]
            [(memq (car x) '(quote define-syntax)) x]
            [(eq? (car x) 'let-syntax) `(let-syntax ,(cadr x) ,@(map sub (cddr x)))]
            [(memq (car x) '(lambda case-lambda)) (fn-body x #f)]
            [(eq? (car x) 'set!) `(set! ,(cadr x) ,(sub (caddr x)))]
            [(memq (car x) '(let let* letrec letrec* fluid-let let-values let*-values))
             (if (symbol? (cadr x))
                 `(,(car x) ,(cadr x) ,(binds (caddr x)) ,@(seq (cdddr x) tail?))
                 `(,(car x) ,(binds (cadr x)) ,@(seq (cddr x) tail?)))]
            [(eq? (car x) 'if) `(if ,(sub (cadr x)) ,@(map (lambda (y) (conv y tail? own?)) (cddr x)))]
            [(memq (car x) '(begin and or)) `(,(car x) ,@(seq (cdr x) tail?))]
            [(memq (car x) '(when unless)) `(,(car x) ,(sub (cadr x)) ,@(seq (cddr x) tail?))]
            [(eq? (car x) 'case)
             `(case ,(sub (cadr x)) ,@(map (lambda (cl) (cons (car cl) (seq (cdr cl) tail?))) (cddr x)))]
            [(eq? (car x) 'cond) `(cond ,@(map (lambda (cl) (cons (sub (car cl)) (seq (cdr cl) tail?))) (cdr x)))]
            [(eq? (car x) 'guard)
             `(guard (,(caadr x) ,@(map (lambda (cl) (map sub cl)) (cdadr x))) ,@(map sub (cddr x)))]
            [(eq? (car x) '%ct-fn) `(%ct-fn ,(sub (cadr x)) ,@(cddr x))]
            [else (map sub x)])))
  ;; Janet's VM stores the position of a frame (vm_commit) only at instructions that can fail or
  ;; call, and a resume is stored once the child's signal passes it on. While the child runs,
  ;; its parent's frame is where the last such instruction before the resume was, or at the
  ;; function's first instruction. note-waits finds that place for each call form that resumes a
  ;; fiber: a table from the form (%at) to ((line . column)). Where two branches
  ;; join it takes the first one's, and an operation whose instruction stores only for some types
  ;; (get, in) is taken to when the key is a keyword or a string.
  (define (note-waits body)
    (define h (make-eq-hashtable))
    (define last #f)    ; the position stored last in this function, or #f
    (define first #f)   ; that of its first instruction
    (define pos '(0 . 0))
    (define site #f)
    (define (emit!) (unless first (set! first pos)))
    (define (commit!) (emit!) (set! last pos))
    (define (wait! e) (hashtable-set! h e (list (or last first pos))) (emit!))
    (define (fresh e) (fluid-let ([last #f] [first #f] [pos pos] [site #f]) (walk e)))
    (define (loop thunk) (thunk) (thunk))   ; the second time as after an iteration
    (define (stores? e)
      (and (janet-call? (car e))
           (or (not (memq (car e) '($get $in)))
               (and (pair? (cdr e)) (pair? (cddr e))
                    (or (string? (caddr e)) (and (pair? (caddr e)) (eq? (car (caddr e)) '$kw)))))))
    (define (walk e)
      (when (and (pair? e) (list? e))
        (case (car e)
          [(quote %trace-entry %fn-src-set!) (void)]
          [(%at %at0 %pos)
           (let ([old pos] [old-site site])
             (set! pos (cons (cadr e) (caddr e)))
             (unless (eq? (car e) '%pos) (set! site e))
             (walk (cadddr e))
             (set! pos old) (set! site old-site))]
          [(%form) (set! last #f) (set! first #f) (walk (cadr e)) (set! last #f) (set! first #f)]
          [(%in-module) (walk (caddr e))]
          [(%try-call) (fresh (cadddr e)) (set! pos (cons (cadr e) (caddr e))) (commit!)]   ; fiber/new, before the resume
          [(%while)   ; a function (loop-fn)
           (fresh `(begin ,(cadddr e)))
           (set! pos (cons (cadr e) (caddr e))) (commit!)]
          [(%tf-fn) (fresh (list-ref e 5))]
          [(%module-thunk) (fresh (caddr e))]
          [(%frame-entry) (walk (list-ref e 5))]
          [(%ct-fn %fn-source) (walk (cadr e))]
          [(%fn-source-outer %fn-src-let) (walk (cadddr e))]
          [(%opt-fn) (walk (cadddr e))]
          [(%destr) (walk (if (caadr e) (cddr e) (list-ref e 4)))]
          [(%activation) (walk (caddr e))]
          [(%bcall) (for-each (lambda (b) (walk (cadr b))) (cadddr e)) (call! (cons (cadr e) (car (cddddr e))))]
          [(%opt-call) (for-each walk (cdddr e)) (commit!)]
          [(lambda) (fresh `(begin ,@(cddr e)))]
          [(call/1cc) (if (and (pair? (cadr e)) (eq? (car (cadr e)) 'lambda)) (for-each walk (cddr (cadr e))) (walk (cadr e)))]
          [(let let* letrec letrec*)
           (if (symbol? (cadr e))
               (begin (for-each (lambda (b) (walk (cadr b))) (caddr e))
                      (loop (lambda () (for-each walk (cdddr e)))))
               (let-values ([(joins inits) (partition join-fn? (map cadr (cadr e)))])
                 (for-each walk inits) (for-each walk (cddr e)) (for-each (lambda (j) (walk (caddr j))) joins)))]
          [(%jump) (for-each walk (cddr e))]
          [(if)
           (walk (cadr e))
           (let ([before last])
             (walk (caddr e))
             (let ([then last])
               (set! last before)
               (when (pair? (cdddr e)) (walk (cadddr e)))
               (unless (eq? then before) (set! last then))))]
          [($each $eachk $eachp)
           (walk (cadr e))
           (let ([f (caddr e)])
             (if (and (pair? f) (eq? (car f) 'lambda)) (loop (lambda () (for-each walk (cddr f)))) (walk f)))]
          [else
           (for-each walk (cdr e))
           (when (pair? (car e)) (walk (car e)))
           (call! e)])))
    (define (call! e)   ; its arguments done
      (cond [(memq (car e) '($resume $cancel)) (when site (wait! site))]
            [(stores? e) (commit!)]
            [(and (symbol? (car e)) (eq? (string-ref (symbol->string (car e)) 0) #\$)) (emit!)]
            [else (void)]))
    (walk body)
    h)
  ;; The Janet name of a Janet variable's Scheme name, or #f; one janetc made (jgensym) has none.
  (define (local-name v)
    (and (symbol? v)
         (let ([s (symbol->string v)])
           (and (> (string-length s) 2) (string=? (substring s 0 2) "$:")
                (not (and (> (string-length s) 5) (string=? (substring s 2 5) "%%g")))
                (string->symbol (shown-name s 2))))))
  (define (formal-names f) (cond [(symbol? f) (list f)] [(pair? f) (cons (car f) (formal-names (cdr f)))] [else '()]))
  (define (join-fn? x) (and (pair? x) (eq? (car x) '%join-fn)))   ; see return-breaks
  (define (scope-form? e)
    (and (pair? e) (memq (car e) '(let let* letrec letrec*)) (pair? (cdr e)) (list? (cadr e)) (pair? (cddr e)) (list? (cddr e))))
  ;; The Janet locals of a function's lowered code, or of a top-level form's, whose value something
  ;; reads: what it binds, the locals of the functions around it that it refers to, and its own
  ;; name. A read by the value of a local that nothing reads is none, unless that value calls or
  ;; is a closure (bytecode.c, janet_bytecode_movopt). Parameters, and other names of a listed local, count as read. The locals of a
  ;; loop that is a function (%while) are not its function's. outer: the variables around lam.
  (define (read-locals lam outer)
    (define bound (make-eq-hashtable))
    (define (find-symbol x) (if (pair? x) (cadr x) x))   ; (jcell-ref v)
    (define own   ; the names %frame-entry lists
      (let find ([x lam])
        (cond [(not (pair? x)) '()]
              [(memq (car x) '(quote %tf-fn)) '()]
              [(eq? (car x) '%frame-entry)
               (append (if (cadr x) (list (cadr x)) '()) (map (lambda (c) (find-symbol (caddr c))) (cdr (caddr (cadddr x)))))]
              [else (let ([a (find (car x))]) (if (null? a) (find (cdr x)) a))])))
    (define (calls? x)
      (and (pair? x) (not (memq (car x) '(quote lambda %tf-fn)))
           (or (and (janet-call? (car x)) (not (memq (car x) '($arith-imm $arith $length $in $get)))) (memq (car x) '(%bcall %opt-call %try-call apply)) (exists calls? (if (list? x) x (list (car x) (cdr x)))))))
    (define in-while? #f)
    (define formals (if (and (pair? lam) (eq? (car lam) 'lambda)) (formal-names (cadr lam)) '()))
    (define rest (and (pair? formals) (not (list? (cadr lam))) (car (last-pair formals))))
    (define params   ; with those made from the list of the rest arguments
      (append (filter local-name formals)
              (if rest
                  (let find ([x lam])
                    (cond [(not (pair? x)) '()]
                          [(memq (car x) '(quote %tf-fn %frame-entry)) '()]
                          [(and (scope-form? x) (list? (cadr x)))
                           (append (map car (filter (lambda (b) (and (local-name (car b)) (pair? (cadr b)) (memq rest (cadr b)))) (cadr x)))
                                   (find (cddr x)))]
                          [else (append (find (car x)) (find (cdr x)))]))
                  '())))
    (define (binds! bs) (unless in-while? (for-each (lambda (b) (hashtable-set! bound (car b) #t)) bs)))
    (define (closure? x)
      (and (pair? x) (not (eq? (car x) 'quote)) (or (memq (car x) '(%tf-fn %join-fn)) (closure? (car x)) (closure? (cdr x)))))
    (define (scan live)   ; live: the variables taken to be read, or #t for all
      (define read (make-eq-hashtable))
      (define (live? v) (or (eq? live #t) (hashtable-ref live v #f)))
      (for-each (lambda (v) (hashtable-set! read v #t)) params)
      (let scan ([x lam] [setting '()])
        (define (bindings bs)
          (binds! bs)
          (for-each (lambda (b) (when (or (live? (car b)) (calls? (cadr b)) (closure? (cadr b))) (scan (cadr b) setting))
                      (when (and (local-name (cadr b)) (hashtable-ref read (cadr b) #f)) (hashtable-set! read (car b) #t)))
                    bs))
        (define (seq xs) (unless (null? xs) (if (null? (cdr xs)) (scan (car xs) setting) (begin (effect (car xs)) (seq (cdr xs))))))
        (define (effect y)   ; a form whose value is dropped
          (cond [(symbol? y) (void)]
                [(and (pair? y) (eq? (car y) 'begin) (list? y)) (for-each effect (cdr y))]
                [(and (pair? y) (memq (car y) '(%at %at0 %pos))) (effect (cadddr y))]
                [(scope-form? y) (bindings (cadr y)) (for-each effect (cddr y))]
                [else (scan y setting)]))
        (cond [(symbol? x) (unless (memq x setting) (hashtable-set! read x #t))]
              [(not (pair? x)) (void)]
              [(not (list? x)) (scan (car x) setting) (scan (cdr x) setting)]
              [else
               (case (car x)
                 [(quote %trace-entry %fn-src-set!) (void)]
                 [(begin) (seq (cdr x))]
                 [(%while) (fluid-let ([in-while? #t]) (scan (cadddr x) setting))]
                 [(%fn-source %ct-fn) (scan (cadr x) setting)]
                 [(%fn-source-outer %fn-src-let) (scan (cadddr x) setting)]
                 [(%frame-entry) (scan (list-ref x 5) setting)]
                 [(%tf-fn) (scan (list-ref x 5) setting)]
                 [(%join-fn) (binds! (map list (cadr x))) (scan (caddr x) setting)]
                 [(%jump) (for-each (lambda (y) (scan y setting)) (cddr x))]
                 [(lambda) (for-each (lambda (y) (scan y setting)) (cddr x))]
                 [(set!) (when (or (live? (cadr x)) (not (hashtable-ref bound (cadr x) #f)) (calls? (caddr x)) (closure? (caddr x)))
                           (scan (caddr x) (cons (cadr x) setting)))]
                 [(let let* letrec letrec*)
                  (cond [(scope-form? x) (bindings (cadr x)) (seq (cddr x))]
                        ;; A counted loop (iterate-code), whose counter is not Janet's.
                        [(and (pair? (caddr x)) (local-name (caar (caddr x))))
                         (binds! (caddr x))
                         (for-each (lambda (b) (scan (cadr b) setting)) (caddr x))
                         (scan (cadr (caddr (cadddr x))) setting)]
                        [else (for-each (lambda (b) (scan (cadr b) setting)) (caddr x)) (for-each (lambda (y) (scan y setting)) (cdddr x))])]
                 [else (for-each (lambda (y) (scan y setting)) x)])]))
      read)
    (let loop ([live #t] [n -1])
      (let* ([read (scan live)] [m (hashtable-size read)])
        (if (= m n)
            (begin
              (for-each (lambda (v) (hashtable-set! bound v #t)) (append params own outer))
              (filter (lambda (v) (and (local-name v) (hashtable-ref bound v #f))) (vector->list (hashtable-keys read))))
            (loop read m)))))
  ;; Whether f, the head of lowered code, is what Janet calls or does with an instruction that
  ;; stores the frame's position.
  (define (janet-call? f)
    (and (symbol? f)
         (let* ([s (symbol->string f)] [n (string-length s)])
           (and (> n 2)
                (or (and (char=? (string-ref s 0) #\$)
                         (not (memq f '($kw $+ $- $* $/ $% $mod $div $band $bor $bxor $bnot $blshift $brshift $brushift
                                        $< $> $<= $>= $= $not= $next $getindex $make-array $make-table $make-struct $make-buffer
                                        $splice-list $method-of))))
                    (and (char=? (string-ref s 0) #\%) (char=? (string-ref s 1) #\f) (char-numeric? (string-ref s 2))))))))
  ;; ---- stack frames ------------------------------------------------------------------------
  ;; Every program prints uncaught errors' stack traces, and builds debug/stack frames, from the
  ;; continuation at the error or the debug/stack call (runtime.sls, tf-frames), keeping tail
  ;; calls. mark-frames prepares lowered code for that. Each call
  ;; carries a source annotation, (%ann i call), which annotate-sites makes a Chez
  ;; annotation at position i of the site table (#(kind fn line column [waiting]), fn being
  ;; #(name source tail? id locals position import loop), the last four for debug/stack,
  ;; module thunks and loops with closures); its lambdas are annotated the same way. A
  ;; call costs nothing for this; a function's entry tests whether a tail call named it
  ;; (%tf-fn below).
  ;; file is the source of the thunk frame, #f when the code's frames are not to be shown. kws
  ;; collects the keywords of a program, for hoisting; it is #f for code that runs in ct-env in
  ;; this process (macros, evaluated code). flags: trace, debug-stack, waits, marshal, disasm.
  ;; Returns the code, the site table, and the runtime procedures the code calls through %jtfb.
  (define ct-fn-ids 0)   ; the ids of functions in ct-env, all distinct and none a program's
  (define (mark-frames body file kws flags)
    (define (flag? f) (and (memq f flags) #t))
    (let* ([ct? (not kws)] [traced? (flag? 'trace)] [debug-stack? (flag? 'debug-stack)] [disasm? (flag? 'disasm)]
           [marshal? (flag? 'marshal)] [sources? (or disasm? marshal?)]
           ;; Functions made while the program is built carry the activation their vars belong to.
           [activations? (or marshal? (and ct? ct-env-building?))]
           [fn-ids 0]
           [new-fn (lambda (name src tail?)
                     (vector name src tail?
                             (if ct?
                                 (begin (set! ct-fn-ids (- ct-fn-ids 1)) ct-fn-ids)
                                 (begin (set! fn-ids (+ fn-ids 1)) fn-ids))
                             '() #f #f #f))]
           [thunk-fn (new-fn "thunk" file #t)]
           [sites '()] [nsites 0] [site-tab (make-hashtable equal-hash equal?)]
           [site! (lambda (kind d l c . wait)   ; wait: ((line . column)), see note-waits
                    (let* ([ok? (and (fixnum? l) (fixnum? c))]
                           [l (if ok? l 0)] [c (if ok? c 0)] [key (list wait kind (vector-ref d 3) l c (let up ([d d]) (let ([o (vector-ref d 7)]) (if o (cons* (vector-ref o 2) (vector-ref o 3) (up (vector-ref o 1))) '()))))])
                      (or (hashtable-ref site-tab key #f)
                          (let ([i nsites])
                            (set! nsites (+ i 1))
                            (set! sites (cons (apply vector kind d l c wait) sites))
                            (hashtable-set! site-tab key i)
                            i))))]
           ;; A runtime procedure called at an annotated site is called through %jtfb, a
           ;; vector of them, which whole-program optimization cannot see into: inlined, its
           ;; calls would carry the runtime's source positions, and one that never returns
           ;; would lose its caller's frame.
           ;; Code run where it is compiled holds the procedure itself.
           [builtins '()] [nbuiltins 0] [builtin-tab (make-eq-hashtable)]
           [builtin-slot! (lambda (f)
                            (or (hashtable-ref builtin-tab f #f)
                                (let ([i nbuiltins])
                                  (set! nbuiltins (+ i 1))
                                  (set! builtins (cons f builtins))
                                  (hashtable-set! builtin-tab f i)
                                  i)))]
           [builtin-ref (lambda (f)
                          (if ct? `(quote ,(or (hashtable-ref guarded-values f #f) (runtime-value (if (eq? f '%jtf-mark) 'jtf-tail-mark f)))) `(vector-ref %jtfb ,(builtin-slot! f))))]
           ;; The descriptor of a loop Janet compiles as a function (loop-fn) in the function d:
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
                                      (let* ([d (new-fn "thunk" (and file (vector-ref m 0)) #t)]
                                             [up (get (vector-ref m 1))]
                                             ;; use makes a tail call of import*, so its thunk is gone.
                                             [i (case (vector-ref m 4) [(exit) #f] [(#t) (vector-ref up 6)] [else (vector 3 up (vector-ref m 2) (vector-ref m 3))])])
                                        (vector-set! d 6 i)
                                        (hashtable-set! module-thunks m d)
                                        d)]))))]
           [mark-site (site! 2 thunk-fn 0 0)]
           [thunk-site (site! 1 thunk-fn 0 0)]
           ;; The function whose body is being walked, and its tail-entered test variable.
           [cur-fn thunk-fn]
           [cur-mk #f]
           [has-tail #f]
           [in-thunk? #f]
           [form-end? #f]   ; whether what is walked is the form of a %form-end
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
                               [(eq? (car e) '%ct-fn) `(%ct-fn ,(a (cadr e)) ,@(cddr e))]
                               [(memq (car e) '(if begin when unless and or)) (cons (car e) (map a (cdr e)))]
                               [(builtin-proc? (car e)) `(%ann ,i (,(builtin-ref (car e)) ,@(map a (cdr e))))]
                               [else `(%ann ,i ,(map a e))])))]
           ;; debug/stack reads a frame's :locals and :function from the continuation, which has only
           ;; what is used after the call. In a program that refers to debug/stack, each path of a
           ;; function ends with a call of jlive that takes its locals and its closure. A frame
           ;; shows the locals that something reads (read-locals): Janet's compiler removes the
           ;; others. live: those in scope here.
           [live '()] [reads '()]
           [join-tail #f]   ; fn-tail, for the code of a %join-fn
           [keep-live (lambda (vars x) (if (null? vars) x `(begin (,(builtin-ref 'jlive) ,@vars) ,x)))]
           [then-live (lambda (vars x) (if (null? vars) x (let ([r (temp "r")]) `(let ([,r ,x]) ,(keep-live vars r)))))]
           [bound-reads (lambda (bs) (if (list? bs) (filter (lambda (v) (memq v reads)) (map car bs)) '()))]
           [describe-locals! (lambda (d lam outer)
                               (set! reads (read-locals lam outer))
                               (vector-set! d 4 (map local-name reads)))]
           ;; Chez would drop a variable bound to a constant, to another variable or to a closure.
           [distinct (lambda (kind bs)
                       (define (closure? x)
                         (and (pair? x)
                              (or (and (eq? (car x) '%ann) (pair? (caddr x)) (memq (car (caddr x)) '(lambda case-lambda)))
                                  (and (memq (car x) '(let letrec)) (assq (caddr x) (cadr x))))))
                       (if (and debug-stack? (list? bs))
                           (map (lambda (b)
                                  (if (and (memq (car b) reads)
                                           (or (not (pair? (cadr b))) (eq? (car (cadr b)) 'quote)
                                               (and (memq kind '(let let*)) (closure? (cadr b)))))
                                      (list (car b) `(,(builtin-ref 'jself) ,(cadr b)))
                                      b))
                                bs)
                           bs))]
           ;; A call in tail position whose frame must stay, as a C function's or an
           ;; instruction's does in Janet: not left as a Scheme tail call.
           [keep (lambda (x)
                   (if (or (not (pair? x)) (memq (car x) '(quote lambda case-lambda))
                           (and (eq? (car x) '%ann) (pair? (caddr x)) (memq (car (caddr x)) '(lambda case-lambda))))
                       x
                       (let ([r (temp "r")]) `(let ([,r ,x]) (set! jtf-tb #f) ,(keep-live live r)))))]
           ;; Inlined fast paths (fixnum arithmetic and tests) cannot fail, so they are no calls.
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
           [boot-fns '($import-module $array? $buffer? $cfunction? $dec $empty? $ev/call $eval $even? $fiber? $filter $first
                       $function? $identity $inc $keys $keyword? $last $map $max $min $nan? $neg? $net/close $net/server $nil?
                       $number? $odd? $pairs $parse $parse-all $pos? $pp $reduce $reverse $reverse! $slurp
                       $sort $sorted $spit $string? $struct? $sum $symbol? $table? $tuple? $values $walk $zero?)]
           ;; C functions of Janet's that the prelude defines.
           [c-fns (map (lambda (n) (scheme-name "" (core-sym n))) '(getline))]
           [tail-callee? (lambda (f)
                           (and (symbol? f) (not (memq f c-fns))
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
           ;; The walked call e in tail position: (tail-set f args) makes a tail call, finish
           ;; wraps another call. in-fn?: in a function, whose frame stays below a C function that
           ;; a value turns out to be when the call is made.
           [tail-call (lambda (e in-fn? tail-set finish)
                        (define (call-value f e ts)   ; e calls the function f with ts
                          (let ([call (tail-set (car e) ts)])
                            (if in-fn? `(if (jtail-callee? ,f) ,call ,(finish e)) call)))
                        (let tc ([e e])
                          (cond [(pure? e) e]
                                [(scope-form? e)
                                 (let ([r (reverse (cddr e))]) `(,(car e) ,(cadr e) ,@(reverse (cdr r)) ,(tc (car r))))]
                                ;; The call of a value (lower-call).
                                [(and (pair? e) (eq? (car e) 'if) (= (length e) 4) (pair? (cadr e)) (eq? (car (cadr e)) 'procedure?)
                                      (pair? (caddr e)) (eq? (car (caddr e)) (cadr (cadr e))) (tail-callee? (car (caddr e))))
                                 `(if ,(cadr e)
                                      ,(hoist (caddr e) (lambda (f ts) (call-value f `(,f ,@ts) ts)))
                                      ,(tc (cadddr e)))]
                                [(and (pair? e) (eq? (car e) 'if) (= (length e) 4)) `(if ,(cadr e) ,(tc (caddr e)) ,(tc (cadddr e)))]
                                [(and (pair? e) (eq? (car e) 'begin) (pair? (cdr e)) (list? e))
                                 (let ([r (reverse (cdr e))]) `(begin ,@(reverse (cdr r)) ,(tc (car r))))]
                                ;; The lookup of a method can fail in the caller; the method is
                                ;; then the callee.
                                [(and (pair? e) (eq? (car e) '$method) (list? e) (pair? (cdr e)) (pair? (cddr e)))
                                 (hoist e (lambda (f ts)
                                            (let ([m (temp "m")])
                                              `(let ([,m ($method-of ,(car ts) ,(cadr ts))])
                                                 (if (procedure? ,m) ,(call-value m `(,m ,@(cdr ts)) (cdr ts)) ,(finish `($apply-ds ,m (list ,@(cdr ts)))))))))]
                                ;; Calling what is no function fails in the caller.
                                [(and (pair? e) (eq? (car e) '$apply) (list? e) (pair? (cdr e)))
                                 (hoist e (lambda (f ts) `(if (procedure? ,(car ts)) ,(call-value (car ts) `(,f ,@ts) ts) ,(finish `(,f ,@ts)))))]
                                [(and (pair? e) (list? e) (tail-callee? (car e))) (hoist e tail-set)]
                                [else (finish e)])))]
           ;; The callee a tail call names, which the callee's entry test recognizes (%tf-fn):
           ;; apply's function, none for a boot.janet one.
           [tail-set (lambda (f ts mk)
                       (cond [(memq f boot-fns) `(,f ,@ts)]
                             [else (let ([callee (if (eq? f '$apply) (car ts) f)])
                                     `(begin ,(if (eq? mk #f) `(set! jtf-ta ,callee) `(if ,mk (set! jtf-tb ,callee) (set! jtf-ta ,callee)))
                                             (,f ,@ts)))]))]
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
                                  [(and (eq? (car x) '%frame-entry) (list? x) (= (length x) 6))
                                   (let ([p (list-ref x 4)]) (and (pair? p) (fixnum? (car p)) (cons (car p) (cadr p))))]
                                  [else (or (find (car x)) (find (cdr x)))])))]
           [waits (if (or ct? (flag? 'waits)) (note-waits body) (make-eq-hashtable))]
           ;; The site of a call form, (%at l c code).
           [call-site! (lambda (e) (apply site! 0 cur-fn (cadr e) (caddr e) (hashtable-ref waits e '())))]
           [body (let walk ([e body])
                   ;; A function body's tail positions: a call there is made by tail-call, other
                   ;; calls keep the function's frame.
                   (define (fn-tail e)
                     (cond [(and (pair? e) (eq? (car e) 'begin) (pair? (cdr e)) (list? e))
                            (let ([r (reverse (cdr e))]) `(begin ,@(map walk (reverse (cdr r))) ,(fn-tail (car r))))]
                           [(and (pair? e) (eq? (car e) 'if) (= (length e) 4))
                            `(if ,(walk (cadr e)) ,(fn-tail (caddr e)) ,(fn-tail (cadddr e)))]
                           [(scope-form? e)
                            (let ([r (reverse (cddr e))] [inits (distinct (car e) (fluid-let ([join-tail fn-tail]) (walk (cadr e))))])
                             (fluid-let ([live (append (bound-reads (cadr e)) live)])
                              `(,(car e) ,inits ,@(map walk (reverse (cdr r)))
                                ;; (let ([x (f)]) x), from a last (def x (f)) or a parameter's
                                ;; pattern, would become (f).
                                ,@(if (let* ([x (let strip ([x (car r)]) (if (and (pair? x) (eq? (car x) '%frame-entry)) (strip (list-ref x 5)) x))]
                                             [b (and (symbol? x) (assq x (cadr e)))])
                                        (and b (pair? (cdr b)) (pair? (cadr b)) (not (memq (car (cadr b)) '(quote %tf-fn)))))
                                      '((set! jtf-tb #f))
                                      '())
                                ,(fn-tail (car r)))))]
                           [(and (pair? e) (eq? (car e) '%jump)) (map (lambda (x) (then-live live (walk x))) (cdr e))]
                           [(and (pair? e) (eq? (car e) '%activation))
                            (if activations? `(let ([,(cadr e) (jactivation)]) ,(fn-tail (caddr e))) (fn-tail (caddr e)))]
                           [(and (pair? e) (eq? (car e) '%frame-entry)) (fn-tail (list-ref e 5))]
                           [(and (pair? e) (eq? (car e) '%pos))
                            (ann-apps (fn-tail (cadddr e)) (site! 0 cur-fn (cadr e) (caddr e)))]
                           ;; Evaluated code is a function of its own, whose tail calls are those of a
                           ;; top-level form.
                           [(and (pair? e) (eq? (car e) '%thunk-body)) (fluid-let ([in-thunk? #t]) (fn-tail (cadr e)))]
                           [(and (pair? e) (eq? (car e) '%top-tail)) (fluid-let ([in-thunk? #f]) (fn-tail (cadr e)))]
                           [(and (pair? e) (eq? (car e) '%at0) in-thunk?) (keep (walk e))]
                           [(and (pair? e) (memq (car e) '(%at %at0)))   ; %at0: in a top-level try
                            (ann-apps (let ([x (walk (cadddr e))])
                                        (if (pure? x)
                                            (keep-live live x)
                                            (tail-call x #t (lambda (f ts) (set! has-tail #t) (keep-live live (tail-set f ts cur-mk))) keep)))
                                      (call-site! e))]
                           [else (let* ([x (walk e)] [y (keep x)]) (if (eq? x y) (keep-live live x) y))]))
                   ;; Code of a %form-end. The form's frame is that of the lambda, which its tail calls
                   ;; leave and any other call keeps; the one around it is part of it, or that of a
                   ;; tail call where the lambda's is gone.
                   (define (end-form code)
                     `(%ann ,(site! 7 thunk-fn 0 0) (call/1cc (lambda (%end) (jform-end! %end) ,code))))
                   ;; A top-level form's tail positions: calls there are tail calls of the thunk.
                   (define (top-tail e)
                     (cond [(and (pair? e) (eq? (car e) '%form-end))
                            (end-form (fluid-let ([form-end? #t]) (top-tail (cadr e))))]
                           [(and (pair? e) (eq? (car e) 'begin) (pair? (cdr e)) (list? e))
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
                              (ann-apps (tail-call (walk (cadddr e)) #f
                                                   (lambda (f ts)
                                                     (let ([t (tail-set f ts #f)])
                                                       ;; The call is (f ts...), last in t.
                                                       (let ([call (car (last-pair t))])
                                                         (if (eq? (car t) 'begin)
                                                             `(begin ,@(list-head (cdr t) (- (length t) 2)) (%ann ,(site! 3 thunk-fn l c) ,call))
                                                             (let ([call (if (builtin-proc? f) `(,(builtin-ref f) ,@(cdr t)) t)])
                                                               (cond [(not (memq f boot-fns)) `(%ann ,(site! 3 thunk-fn l c) ,call)]
                                                                     ;; The lambda's frame stays, to say that the form's is gone.
                                                                     [form-end? (keep `(%ann ,(site! 4 thunk-fn l c) ,call))]
                                                                     [else `(%ann ,(site! 4 thunk-fn l c) ,call)]))))))
                                                   (if form-end? keep (lambda (x) x)))
                                        (site! 0 thunk-fn l c)))]
                           [form-end? (keep (walk e))]
                           [else (walk e)]))
                   (cond [(and (pair? e) (eq? (car e) '%tf-fn))
                          ;; A Janet function: its entry tests whether a tail call named it (the
                          ;; callee in jtf-ta). If so it runs again below a marker frame (%jtf-mark),
                          ;; which makes it "(tail call)" in a trace; a function that is so entered
                          ;; passes its own tail calls' callees in jtf-tb, which reuses the marker,
                          ;; so tail-call chains stay in constant space.
                          (let* ([d (let ([d (new-fn (cadr e) (and file (caddr e)) #f)])
                                      ;; For debug/stack: the function form's position, a frame's
                                      ;; position before its first call.
                                      (when (or ct? debug-stack?) (vector-set! d 5 (fn-form-pos (list-ref e 5))))
                                      d)]
                                 [S (cadddr e)] [T (list-ref e 4)] [lam (list-ref e 5)]
                                 [formals (cadr lam)] [mk (temp "mk")])
                            (let-values ([(body tail?)
                                          (fluid-let ([cur-fn d] [cur-mk mk] [has-tail #f] [in-thunk? #f] [form-end? #f] [live '()] [reads '()])
                                            (when debug-stack? (describe-locals! d lam '()))
                                            (let* ([r (reverse (cddr lam))] [me (temp "me")]
                                                   [b (fluid-let ([live (if debug-stack?
                                                                            (cons me (filter (lambda (v) (memq v reads)) (formal-names formals)))
                                                                            '())])
                                                        `(,@(map walk (reverse (cdr r))) ,(fn-tail (car r))))]
                                                   [b (if debug-stack? `((let ([,me (,(builtin-ref 'jself) ,S)]) ,@b)) b)])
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
                                             (begin (set! jtf-ta #f) (,(builtin-ref '%jtf-mark) ,S ,T (lambda (,me) (%ann ,mark-site ,(call me)))))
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
                         ;; The last expression of an escape continuation's body and of a try
                         ;; handler runs in a lambda (janetc's or guard's): a call there keeps the
                         ;; lambda's frame, so the function's position stays that of the call.
                         [(and (pair? e) (eq? (car e) 'call/1cc) (list? e) (= (length e) 2)
                               (pair? (cadr e)) (eq? (car (cadr e)) 'lambda) (list? (cadr e)) (pair? (cddr (cadr e))))
                          (let ([lam (cadr e)])
                            (fluid-let ([cur-mk #f])
                              (let ([r (reverse (map walk (cddr lam)))])
                                `(call/1cc (lambda ,(cadr lam) ,@(reverse (cdr r)) ,(keep (car r)))))))]
                         [(and (pair? e) (eq? (car e) 'guard) (list? e) (pair? (cdr e)) (pair? (cadr e)) (list? (cadr e)))
                          (fluid-let ([cur-mk #f])
                            `(guard (,(caadr e)
                                     ,@(map (lambda (cl)
                                              (if (and (list? cl) (pair? (cdr cl)) (not (memq '=> cl)))
                                                  (let ([r (reverse (map walk cl))]) (reverse (cons (keep (car r)) (cdr r))))
                                                  (walk cl)))
                                            (cdadr e)))
                               ,@(map walk (cddr e))))]
                         ;; Its lambda is the function's own, as its calls are. A parameter that is a
                         ;; variable is bound again (distinct): Chez may drop it for the argument.
                         [(join-fn? e)
                          (let* ([vars (if debug-stack? (filter (lambda (v) (memq v reads)) (cadr e)) '())]
                                 [body (fluid-let ([live (append vars live)]) (join-tail (caddr e)))])
                            `(%ann ,(site! 1 cur-fn 0 0)
                                   (lambda ,(cadr e)
                                     ,(if (null? vars) body `(let ,(distinct 'let (map (lambda (v) (list v v)) vars)) ,body)))))]
                         [(and (pair? e) (memq (car e) '(lambda case-lambda)))
                          (fluid-let ([cur-mk #f]) (cons (car e) (walk (cdr e))))]
                         ;; A call of import* that is a tail call in Janet, but not last here.
                         [(and (pair? e) (eq? (car e) '%at0) (pair? (cddddr e)))
                          (ann-apps (walk (cadddr e)) (site! 4 cur-fn (cadr e) (caddr e)))]
                         [(and (pair? e) (memq (car e) '(%at %at0)))
                          (ann-apps (walk (cadddr e)) (call-site! e))]
                         [(and (pair? e) (eq? (car e) '%pos))
                          (ann-apps (walk (cadddr e)) (site! 0 cur-fn (cadr e) (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%while))
                          (let* ([l (cadr e)] [c (caddr e)] [d (while-desc cur-fn l c)])
                            (fluid-let ([cur-fn d] [reads reads])
                              (when debug-stack? (describe-locals! d (cadddr e) reads))
                              (ann-apps (let* ([lam (walk (cadddr e))]   ; (lambda formals body ... (void))
                                               [vars (if (eq? (car lam) 'lambda)
                                                         (filter (lambda (v) (memq v reads)) (formal-names (cadr lam)))
                                                         '())])
                                          (if (and debug-stack? (pair? vars))
                                              `(,@lam ,(keep-live vars '(void)))
                                              lam))
                                        (site! 0 d l c))))]
                         ;; The call is a frame boundary for debug/stack: in Janet the function
                         ;; runs in a fiber of its own.
                         [(and (pair? e) (eq? (car e) '%try-call))
                          `(%ann ,(site! 5 cur-fn (cadr e) (caddr e)) (,(builtin-ref 'jtry) ,(walk (cadddr e))))]
                         [(and debug-stack? (scope-form? e) (pair? (bound-reads (cadr e))))
                          (let ([r (reverse (cddr e))] [vars (bound-reads (cadr e))])
                            `(,(car e) ,(distinct (car e) (walk (cadr e))) ,@(map walk (reverse (cdr r))) ,(then-live vars (walk (car r)))))]
                         [(and debug-stack? (pair? e) (eq? (car e) '%form))
                          ;; Each form's thunk has the locals of that form.
                          (let ([d (if (vector-ref cur-fn 2) (vector-copy cur-fn) cur-fn)])
                            (fluid-let ([reads '()] [live '()] [cur-fn d] [thunk-fn (if (eq? cur-fn thunk-fn) d thunk-fn)])
                              (when (vector-ref d 2)
                                (vector-set! d 3 (vector-ref (new-fn #f #f #f) 3))
                                (describe-locals! d (cadr e) '()))
                              (walk (cadr e))))]
                         ;; A runtime procedure that runs a loop's function (loop-fn).
                         [(and (pair? e) (eq? (car e) '%rt)) `(,(builtin-ref (cadr e)) ,@(walk (cddr e)))]
                         [(and (pair? e) (memq (car e) '(%form %thunk-body))) (walk (cadr e))]
                         [(and (pair? e) (eq? (car e) '%in-module))
                          (let ([t (module-thunk (cadr e))]) (fluid-let ([thunk-fn t] [cur-fn t]) (walk (caddr e))))]
                         ;; A hoisted module's thunk runs below the import that loads it.
                         [(and (pair? e) (eq? (car e) '%module-thunk))
                          (let ([d (new-fn "thunk" (and file (vector-ref (cadr e) 0)) #t)])
                            (hashtable-set! module-thunks (cadr e) d)
                            `(%ann ,(site! 1 d 0 0) (lambda () ,(fluid-let ([thunk-fn d] [cur-fn d] [cur-mk #f]) (walk (caddr e))))))]
                         [(and (pair? e) (eq? (car e) '%top-tail)) ((if ct? walk top-tail) (cadr e))]
                         [(and (pair? e) (eq? (car e) '%form-end)) (end-form (keep (walk (cadr e))))]
                         [(and (pair? e) (eq? (car e) '%frame-entry)) (walk (list-ref e 5))]
                         [(and (pair? e) (eq? (car e) '%trace-entry))
                          (if traced?
                              `(if (eq? (unbox jtrace-on) 0) (void) (jtrace-call ,@(walk (cdr e))))
                              '(void))]
                         [(and (pair? e) (eq? (car e) '%fn-source))
                          (cond [marshal? `(jfn-source! ,(keep-name (cadr e) (walk (cadr e))) ,(walk (caddr e)) ,@(walk (cdddr e)))]
                                [disasm? `(jfn-source! ,(keep-name (cadr e) (walk (cadr e))) ,(walk (caddr e)))]
                                [else (walk (cadr e))])]
                         [(and (pair? e) (eq? (car e) '%activation))
                          (if activations? `(let ([,(cadr e) (jactivation)]) ,(walk (caddr e))) (walk (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%fn-src-set!))
                          (if sources? `(set! ,(cadr e) ,(walk (caddr e))) '(void))]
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
                          (if ct?
                              `(quote ,($kw (cadr e)))
                              (or (hashtable-ref kws (cadr e) #f)
                                  (let ([t (temp "kw")]) (hashtable-set! kws (cadr e) t) t)))]
                         ;; In ct-env a top-level var is the plain value ct-define! defines.
                         [(and ct? (pair? e) (memq (car e) '(%ref-get %late-ref %entry-ref %form-ref))) (let ([e (car (last-pair e))]) (if (pair? e) (walk e) e))]
                         [(and ct? (pair? e) (eq? (car e) '%entry-set!)) '(void)]
                         [(and ct? (pair? e) (eq? (car e) '%form-set!)) `(set! ,(caddr e) ,(walk (cadddr e)))]
                         [(and ct? (pair? e) (eq? (car e) '%ref-set!)) `(set! ,(cadr e) ,(walk (caddr e)))]
                         [(and ct? (pair? e) (eq? (car e) '%late-set!)) `(set! ,(cadddr e) ,(walk (car (cddddr e))))]
                         [(and (pair? e) (eq? (car e) '%ref-get)) `($get ,(cadr e) 0)]
                         [(and (pair? e) (eq? (car e) '%ref-set!)) `($put ,(cadr e) 0 ,(walk (caddr e)))]
                         [(and (pair? e) (eq? (car e) '%destr)) (if (caadr e) (walk (cddr e)) `(begin ,(walk (list-ref e 4)) (void)))]   ; the key is evaluated
                         [(and (pair? e) (eq? (car e) '%late-ref)) `(jlate-ref ,(cadr e) ',(caddr e))]
                         [(and (pair? e) (eq? (car e) '%entry-ref)) `(jentry-value ,(cadr e))]
                         [(and (pair? e) (eq? (car e) '%form-ref)) (if (and (pair? (cadddr e)) (eq? (car (cadddr e)) '%ref-get)) `($get ,(caddr e) 0) (caddr e))]
                         [(and (pair? e) (eq? (car e) '%form-set!)) `($put ,(cadr e) 0 ,(walk (cadddr e)))]
                         [(and (pair? e) (eq? (car e) '%entry-set!)) `(jentry-set! ,(cadr e) ,(caddr e))]
                         [(and (pair? e) (eq? (car e) '%late-set!)) `(jlate-set! ,(cadr e) ',(caddr e) ,(walk (car (cddddr e))))]
                         [(and (pair? e) (eq? (car e) 'quote)) e]
                         [(pair? e) (cons (walk (car e)) (walk (cdr e)))]
                         [else e]))]
           [body (if ct? body (ann-apps (keep body) (site! 0 thunk-fn 0 0)))])
      (values body (list->vector (reverse sites)) (reverse builtins) mark-site thunk-site)))
  ;; Whether lowered code refers to one of names.
  (define (refers? e names)
    (cond [(memq e names) #t]
          [(pair? e) (and (not (eq? (car e) 'quote)) (or (refers? (car e) names) (refers? (cdr e) names)))]
          [else #f]))
  ;; Whether the program last lowered can come to use this library as it runs, and so must be
  ;; linked with it: through eval and the others, a macro used as a value, Janet's bytecode
  ;; compiler, or a core name looked up by a value that may be eval's or a macro's (dyn of
  ;; anything but a keyword, the tables of core names, an image).
  (define needs-compiler? #f)
  (define (compiler-needed?) needs-compiler?)
  (define compiler-users
    (append '(jmacro-value $dyn $janetc/macro-entry $make-image-dict $load-image-dict $marshal $unmarshal $disasm $root-env)
            (map rt-name eval-names)
            (list (mangle (core-sym 'all-bindings)))))   ; it walks root-env
  (define (uses-compiler? e)
    (cond [(symbol? e) (and (memq e compiler-users) #t)]
          [(vector? e) (exists uses-compiler? (vector->list e))]
          [(not (pair? e)) #f]
          [(eq? (car e) 'quote) #f]
          [(and (eq? (car e) '%bcall) (eq? (cadr e) '$dyn) (pair? (list-ref e 4)))
           (let* ([a (car (list-ref e 4))] [k (cond [(and (symbol? a) (assq a (list-ref e 3))) => cadr] [else a])])
             (or (not (or (and (pair? k) (eq? (car k) '$kw)) (core-dynamic? k))) (uses-compiler? (cddr e))))]
          [else (or (uses-compiler? (car e)) (uses-compiler? (cdr e)))]))
  ;; Whether e is one of boot.janet's names of dynamic bindings (*out*, ...), which are keywords.
  (define (core-dynamic? e)
    (and (symbol? e)
         (let* ([s (symbol->string e)] [n (string-length s)] [start (symbol->string (mangle (core-sym '*)))] [m (string-length start)])
           (and (> n m) (string=? (substring s 0 m) start) (char=? (string-ref s (- n 1)) #\*)))))
  ;; The names of the prelude's definitions that the program takes.
  (define prelude-names '())
  (define (lower-program forms dir prelude . file)
    (init-ct-env!)
    (set! ct-env-building? #t)
    (init-ct-dyn!)
    (jboot-macros-clear!)
    (init-modules!)
    (set! prelude (bind-prelude (or prelude '())))
    (note-definitions! forms)
    (set! debugged? (or debugging-found? (debugging? forms)))
    (set! top-quoted (make-eq-hashtable))
    (set! ct-dirty '())
    (let* ([dir (if (string=? dir "") "." (from-native dir))]
           [pforms (prelude-forms prelude forms dir)]
           [forms (append pforms (core-registrations pforms) (list (list '|janetc user code|)) forms
                         (if (or evals-found? (may-bind-main? forms) (eval-user? forms)) (list (list '|janetc run main|)) '()))]
           [interp? (or debugged? (interp-switch? forms))]
           [_ (set! prelude-names (apply append (map definer-names pforms)))]
           [body (fluid-let ([current-dir dir] [core-code? #t] [fn-source-marks? #f] [pos-marks? #f] [ref-vars? #f] [interp-fibers? #f]
                             [interp-wanted interp?]
                             [ref-vars-wanted (or interp? evals-found? (eval-user? (append pforms forms)))]
                             [fn-source-file (if (pair? file) (car file) jnil)]
                             [runtime-macros? (exists (lambda (f) (memq (core-sym 'macex1) (definer-names f))) pforms)])
                   (set! top-seq 0) (set! scope-stack '()) (set! module-in #f) (set! cur-map #f)
                   (let ([code (lower-body* forms '() #t)])
                     (set-cdr! early-place (append early-code (cdr early-place)))
                     (strip-ct-fns code)))]
           [body (if (null? embed-vars) body `(let ,(map (lambda (v) `(,v #f)) embed-vars) ,body))]
           [_ (set! needs-compiler? (uses-compiler? body))]
           [kws (make-hashtable string-hash string=?)]
           ;; Names resolve statically, so a function can only become traced if the program
           ;; refers to trace. Without it, the entry test on every named function is dropped.
           [traced? (refers? body '($trace $debug/fbreak $debug/unfbreak))]
           [debug-stack? (refers? body '($debug/stack))]
           ;; Whether a fiber that waits for a child it resumed can be asked for its frames.
           [waits? (refers? body '($debug/stack $debug/stacktrace))]
           [disasm? (refers? body '($disasm))]
           ;; marshal (and make-image, which calls it) writes closures as Janet bytecode compiled
           ;; from their source forms, with their captured values; other programs keep neither.
           [marshal? (refers? body '($marshal))]
           [marshal? (or marshal? interp?)]
           [file-name (and (not (dyn-switch? forms "janetc-boot-frames")) (pair? file) (string? (car file)) (car file))])
      (let*-values ([(body sites builtins mark-site thunk-site)
                     (mark-frames body file-name kws
                                  (filter values (list (and traced? 'trace) (and debug-stack? 'debug-stack) (and waits? 'waits)
                                                       (and marshal? 'marshal) (and disasm? 'disasm))))]
                    [(names temps) (hashtable-entries kws)])
        (let* ([body (if interp? `(begin (jinterpret-fibers!) ,@(if debugged? '((jvm-functions!)) '()) ,body) body)]
               [body `(begin (jtf-sites! ',sites) ,@(if debug-stack? '((jkeep-locals!)) '()) ,body)]
               [binds (append (map (lambda (p) (list (cadr p) (cddr p))) source-texts) (map (lambda (n t) `(,t ($kw ,n))) (vector->list names) (vector->list temps)))]
               ;; The tail-call marker: s runs below this frame, the function a tail call named.
               ;; Functions reach it through %jtfb, the vector of builtins they call.
               [binds (cons* `(%jtf-mark (lambda (s t th) (set! jtf-tb s) (let ([r (%ann ,mark-site (th t))]) (set! jtf-tb #f) r)))
                             `(%jtfb (vector ,@builtins))
                             binds)]
               [thunk `(lambda () (let* ,binds ,body))])
          `(jmain (%ann ,thunk-site ,thunk) ,@file)))))
  ;; A runtime procedure's name ($name, not a Janet binding $:name), for mark-frames'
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
            forms))
  ;; eval and the others are core functions, in the registry under their names, as the
  ;; runtime's own are.
  (for-each (lambda (p) (jregister-core! (car p) (cdr p))) (eval-procs))
  (jfn-mask! $eval 6)   ; one argument or two
  (set-core-entries!
    (lambda (k)
      (cond [(hashtable-contains? core-macro-arities k)
             (let ([m (core-macro-value k)]) (and m ($make-entry ($kw "macro") #t ($kw "value") m)))]
            ;; A program being built has the definitions it takes from the prelude only.
            [(and (not ct-env-building?) (memq k (prelude-public-names)))
             (let-values ([(kind v) (janetc-global k #f)])
               (and (eq? kind 'def)
                    ($make-entry ($kw "value") v)))]
            [else #f]))
    (lambda () (append (vector->list (hashtable-keys core-macro-arities)) (prelude-public-names)))))
