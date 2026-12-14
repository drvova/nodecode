#!chezscheme
;; (janetc lower): Janet forms -> one Chez Scheme expression.
;;
;; Invariants of the emitted code:
;;   * every Janet identifier `x` becomes `$x`; compiler temporaries start with `%`, so the
;;     two namespaces never meet, and neither can shadow a Chez primitive;
;;   * a block is lowered sequentially: def/var -> nested let*, runs of defn -> letrec*
;;     (so neighbouring functions may call each other), set -> set!;
;;   * call arguments are evaluated left to right, as in Janet (Chez leaves the order open);
;;   * keywords appear as ($kw "name"); the driver hoists them so each is interned once.
;;
;; Macros run at compile time: `defmacro` bodies, and top-level `defn`s they may call, are
;; lowered and evaluated in a compile-time environment holding the same runtime library.
(library (janetc lower)
  (export lower-program)
  (import (chezscheme) (janet runtime))

  ;; ---- names ------------------------------------------------------------------
  (define (mangle s) (string->symbol (string-append "$" (symbol->string s))))
  (define builtins
    (let ([h (make-eq-hashtable)])
      (for-each (lambda (s) (let ([str (symbol->string s)])
                              (when (and (> (string-length str) 1) (char=? (string-ref str 0) #\$))
                                (hashtable-set! h (string->symbol (substring str 1 (string-length str))) #t))))
                (library-exports '(janet runtime)))
      h))
  (define counter 0)
  (define (temp base) (set! counter (+ counter 1)) (string->symbol (format "%~a~a" base counter)))
  (define (bound? env s) (and (assq s env) #t))
  ;; env: alist Janet name -> kind; kind 'fn marks a defn binding, safe to call directly.
  (define extend
    (case-lambda [(env names) (extend env names 'var)]
                 [(env names kind) (append (map (lambda (n) (cons n kind)) names) env)]))
  ;; Nesting depth of fn bodies; top-level defns (depth 0) are also made visible to macros.
  (define fn-depth 0)

  (define (fail fmt . args) (error 'janetc (apply format fmt args)))

  ;; ---- compile-time evaluation (macros) -------------------------------------
  (define ct-env #f)
  (define macros (make-eq-hashtable))
  (define (ct-eval expr) (eval expr ct-env))
  (define (define-macro! name fn-form env)
    (hashtable-set! macros name (ct-eval (lower fn-form env))))
  ;; Best effort: a helper that cannot be evaluated at compile time is simply unavailable to macros.
  (define (ct-define! name expr)
    (guard (c [#t (void)]) (ct-eval `(define ,(mangle name) ,expr))))
  (define (macro-form? x env)
    (and (pair? x) (symbol? (car x)) (not (bound? env (car x))) (hashtable-ref macros (car x) #f)))
  (define (expand-macros x env)
    (let ([m (macro-form? x env)])
      (if m (expand-macros (apply m (cdr x)) env) x)))

  ;; ---- literals & quotation -----------------------------------------------------
  (define (kw-ref k) `($kw ,(jkw-name k)))
  (define (simple? e)
    (or (not (pair? e)) (memq (car e) '(quote $kw void lambda))))
  ;; Evaluate `args` left to right, then build the call.
  (define (ordered head args)
    (if (<= (length (remp simple? args)) 1)
        `(,head ,@args)
        (let ([ts (map (lambda (a) (if (simple? a) a (temp "a"))) args)])
          `(let* ,(filter (lambda (b) b) (map (lambda (t a) (and (not (eq? t a)) (list t a))) ts args))
             (,head ,@ts)))))

  (define (quote-data x env quasi?)
    (define (q x) (quote-data x env quasi?))
    ;; Inside a quasiquote, both ;x and ,;x splice x into the enclosing sequence.
    (define (splice-of i)
      (and quasi? (pair? i)
           (cond [(eq? (car i) 'splice) (cadr i)]
                 [(and (eq? (car i) 'unquote) (pair? (cadr i)) (eq? (caadr i) 'splice)) (cadadr i)]
                 [else #f])))
    (define (seq items)
      (if (exists splice-of items)
          `(append ,@(map (lambda (i) (let ([e (splice-of i)])
                                        (if e `($->list ,(lower e env)) `(list ,(q i)))))
                          items))
          `(list ,@(map q items))))
    (cond
      [(and quasi? (pair? x) (eq? (car x) 'unquote)) (lower (cadr x) env)]
      [(list? x) (seq x)]
      [(vector? x) `(list->vector ,(seq (vector->list x)))]
      [(rd-coll? x) `(make-rd-coll ',(rd-coll-kind x) ,(seq (rd-coll-items x)))]
      [(symbol? x) `',x]
      [(jkw? x) (kw-ref x)]
      [(eq? x jnil) '(void)]
      [else x]))

  ;; ---- binding patterns ------------------------------------------------------------
  ;; Returns let* bindings that destructure the value of `expr` into `pat`, plus the names bound.
  (define (destructure pat expr env)
    (cond
      [(symbol? pat) (values (list (list (mangle pat) expr)) (list pat))]
      [(vector? pat)
       (let ([t (temp "d")])
         (let loop ([ps (vector->list pat)] [i 0] [binds (list (list t expr))] [names '()])
           (cond
             [(null? ps) (values (reverse binds) names)]
             [(eq? (car ps) '&)
              (let-values ([(bs ns) (destructure (cadr ps) `(list->vector (list-tail ($->list ,t) ,i)) env)])
                (values (append (reverse binds) bs) (append ns names)))]
             [else
              (let-values ([(bs ns) (destructure (car ps) `($get ,t ,i) env)])
                (loop (cdr ps) (+ i 1) (append (reverse bs) binds) (append ns names)))])))]
      [(and (rd-coll? pat) (eq? (rd-coll-kind pat) 'struct))
       (let ([t (temp "d")])
         (let loop ([kv (rd-coll-items pat)] [binds (list (list t expr))] [names '()])
           (if (null? kv)
               (values (reverse binds) names)
               (let-values ([(bs ns) (destructure (cadr kv) `($get ,t ,(lower (car kv) env)) env)])
                 (loop (cddr kv) (append (reverse bs) binds) (append ns names))))))]
      [else (fail "invalid binding pattern ~s" pat)]))

  ;; ---- functions -------------------------------------------------------------------
  ;; (fn name? [params] body...) with patterns, &opt and & rest.
  (define (lower-fn form env)
    (let* ([named (and (symbol? (cadr form)) (cadr form))]
           [params (if named (caddr form) (cadr form))]
           [body (if named (cdddr form) (cddr form))])
      (unless (vector? params) (fail "fn: expected parameter tuple, got ~s" params))
      (let loop ([ps (vector->list params)] [req '()] [opt '()] [mode 'req])
        (cond
          [(null? ps) (build-lambda named (reverse req) (reverse opt) #f body env)]
          [(eq? (car ps) '&opt) (loop (cdr ps) req opt 'opt)]
          [(eq? (car ps) '&) (build-lambda named (reverse req) (reverse opt) (cadr ps) body env)]
          [(eq? mode 'opt) (loop (cdr ps) req (cons (car ps) opt) mode)]
          [else (loop (cdr ps) (cons (car ps) req) opt mode)]))))

  (define (build-lambda named req opt rest body env)
    (let* ([req-vars (map (lambda (p) (if (symbol? p) (mangle p) (temp "p"))) req)]
           [more (and (or (pair? opt) rest) (temp "rest"))]
           [binds '()] [names (if named (list named) '())])
      (define (bind! pat expr)
        (let-values ([(bs ns) (destructure pat expr env)])
          (set! binds (append binds bs))
          (set! names (append ns names))))
      (for-each (lambda (p v) (if (symbol? p) (set! names (cons p names)) (bind! p v))) req req-vars)
      (for-each (lambda (p)
                  (bind! p `(if (pair? ,more) (car ,more) (void)))
                  (set! binds (append binds `((,more (if (pair? ,more) (cdr ,more) ,more))))))
                opt)
      (when rest (bind! rest `(list->vector ,more)))
      (let* ([env (extend (extend env (remq named names)) (if named (list named) '()) 'fn)]
             [code (fluid-let ([fn-depth (+ fn-depth 1)]) (lower-body body env))]
             [inner `(lambda ,(if more (append req-vars more) req-vars)
                       ,(if (null? binds) code `(let* ,binds ,code)))])
        (if named `(letrec ([,(mangle named) ,inner]) ,(mangle named)) inner))))

  ;; |(+ $ 1): parameters are $, $0..$9 and $& (rest).
  (define (lower-short-fn body env)
    (let ([max-idx -1] [rest? #f])
      (let scan ([x body])
        (cond [(pair? x) (scan (car x)) (scan (cdr x))]
              [(vector? x) (vector-for-each scan x)]
              [(eq? x '$) (set! max-idx (max max-idx 0))]
              [(eq? x '$&) (set! rest? #t)]
              [(symbol? x) (let ([s (symbol->string x)])
                             (when (and (= (string-length s) 2) (char=? (string-ref s 0) #\$) (char-numeric? (string-ref s 1)))
                               (set! max-idx (max max-idx (- (char->integer (string-ref s 1)) 48)))))]))
      (let* ([ps (map (lambda (i) (string->symbol (format "$~a" i))) (iota (+ max-idx 1)))]
             [params (list->vector (append ps (if rest? '(& $&) '())))]
             [alias (if (> max-idx -1) `((def $ $0)) '())])
        (lower-fn `(fn ,params ,@alias ,body) env))))

  ;; ---- blocks ------------------------------------------------------------------------
  (define (def-form? x) (and (pair? x) (memq (car x) '(def var))))
  (define (defn-form? x) (and (pair? x) (eq? (car x) 'defn)))
  ;; (defn name doc? meta? [params] body...) -> (fn [params] body...); the caller binds name.
  (define (defn->fn x)
    (let loop ([rest (cddr x)])
      (if (vector? (car rest)) `(fn ,@rest) (loop (cdr rest)))))

  (define (lower-body forms env)
    (if (null? forms)
        '(void)
        (let ([f (expand-macros (car forms) env)] [more (cdr forms)])
          (cond
            [(def-form? f)
             ;; (def pattern doc/meta... value): the value is always the last element.
             (let ([pat (cadr f)] [val (car (last-pair f))])
               (let-values ([(binds names) (destructure pat (lower val env) env)])
                 (let ([env2 (extend env names)])
                   `(let* ,binds ,(if (null? more) (caar (last-pair binds)) (lower-body more env2))))))]
            [(defn-form? f)
             (let loop ([fs (list f)] [more more])
               (let ([nxt (and (pair? more) (expand-macros (car more) env))])
                 (if (and nxt (defn-form? nxt))
                     (loop (cons nxt fs) (cdr more))
                     (let* ([fs (reverse fs)] [names (map cadr fs)] [env2 (extend env names 'fn)]
                            [lams (map (lambda (d) (lower-fn (defn->fn d) env2)) fs)])
                       (when (= fn-depth 0)
                         (for-each (lambda (n l) (ct-define! n l)) names lams))
                       `(letrec* ,(map (lambda (n l) (list (mangle n) l)) names lams)
                          ,(if (null? more) (mangle (car (last-pair names))) (lower-body more env2)))))))]
            [(and (pair? f) (eq? (car f) 'defmacro))
             (define-macro! (cadr f) (defn->fn f) env)
             (lower-body more env)]
            [(null? more) (lower f env)]
            [else (let ([rest (lower-body more env)] [e (lower f env)])
                    (if (and (pair? rest) (eq? (car rest) 'begin))
                        `(begin ,e ,@(cdr rest))
                        `(begin ,e ,rest)))]))))

  ;; ---- expressions -----------------------------------------------------------------------
  (define (truthy e) `(jtruthy ,e))
  ;; Binary arithmetic/comparison: fixnum fast path, generic runtime op otherwise.
  (define fast-ops '((+ . +) (- . -) (* . *) (< . fx<) (> . fx>) (<= . fx<=) (>= . fx>=) (= . fx=)))

  (define (lower x env)
    (cond
      [(symbol? x)
       (cond [(or (bound? env x) (hashtable-ref builtins x #f)) (mangle x)]
             [else (fail "unknown symbol ~a" x)])]
      [(jkw? x) (kw-ref x)]
      [(eq? x jnil) '(void)]
      [(vector? x) (ordered 'vector (map (lambda (e) (lower e env)) (vector->list x)))]
      [(rd-coll? x)
       (case (rd-coll-kind x)
         [(buffer) `($make-buffer ,(car (rd-coll-items x)))]
         [else (ordered (case (rd-coll-kind x) [(struct) '$make-struct] [(table) '$make-table] [(array) '$make-array])
                        (map (lambda (e) (lower e env)) (rd-coll-items x)))])]
      [(pair? x) (lower-list x env)]
      [(null? x) (fail "empty call form ()")]
      [else x]))

  (define (lower-list x env)
    (let ([head (car x)] [args (cdr x)])
      (cond
        [(macro-form? x env) (lower (expand-macros x env) env)]
        [(and (symbol? head) (not (bound? env head)) (special head)) => (lambda (h) (h args env))]
        [(jkw? head) (ordered '$get (cons (lower (car args) env) (cons (kw-ref head) (map (lambda (a) (lower a env)) (cdr args)))))]
        [else (lower-call head args env)])))

  (define (lower-call head args env)
    (let ([largs (map (lambda (a) (lower a env)) args)])
      (cond
        [(exists (lambda (a) (and (pair? a) (eq? (car a) 'splice))) args)
         `($apply ,(lower head env)
                  (append ,@(map (lambda (a la) (if (and (pair? a) (eq? (car a) 'splice))
                                                    `($->list ,(lower (cadr a) env))
                                                    `(list ,la)))
                                 args largs)
                          '()))]
        [(and (symbol? head) (not (bound? env head)) (assq head fast-ops) (= (length args) 2))
         (let ([a (temp "x")] [b (temp "y")] [op (cdr (assq head fast-ops))])
           `(let* ([,a ,(car largs)] [,b ,(cadr largs)])
              (if (and (fixnum? ,a) (fixnum? ,b)) (,op ,a ,b) (,(mangle head) ,a ,b))))]
        [(and (symbol? head) (not (bound? env head)) (hashtable-ref builtins head #f))
         (ordered (mangle head) largs)]
        [(and (symbol? head) (assq head env) (eq? (cdr (assq head env)) 'fn))
         (ordered (mangle head) largs)]
        [else
         ;; Unknown callee: a procedure, or a data structure/keyword used as a lookup.
         (let* ([f (temp "f")] [ts (map (lambda (a) (if (simple? a) a (temp "a"))) largs)])
           `(let* ([,f ,(lower head env)]
                   ,@(filter (lambda (b) b) (map (lambda (t a) (and (not (eq? t a)) (list t a))) ts largs)))
              (if (procedure? ,f) (,f ,@ts) ($apply-ds ,f (list ,@ts)))))])))

  ;; ---- special forms -----------------------------------------------------------------------
  (define (lower-set target val env)
    (cond
      [(symbol? target)
       (unless (bound? env target) (fail "set: unknown variable ~a" target))
       (let ([t (temp "v")]) `(let ([,t ,(lower val env)]) (set! ,(mangle target) ,t) ,t))]
      [(and (pair? target) (= (length target) 2))
       (let ([t (temp "v")])
         `(let ([,t ,(lower val env)]) ($put ,(lower (car target) env) ,(lower (cadr target) env) ,t) ,t))]
      [else (fail "set: invalid target ~s" target)]))

  (define (lower-loop-body pat body env)
    (let ([v (temp "it")])
      (let-values ([(binds names) (destructure pat v env)])
        `(lambda (,v) (let* ,binds ,(lower-body body (extend env names)))))))

  (define (lower-cond clauses env)
    (cond [(null? clauses) '(void)]
          [(null? (cdr clauses)) (lower (car clauses) env)]
          [else `(if ,(truthy (lower (car clauses) env)) ,(lower (cadr clauses) env)
                     ,(lower-cond (cddr clauses) env))]))

  (define (thread form args env last?)
    (lower (fold-left (lambda (acc step)
                        (cond [(pair? step) (if last? (append step (list acc)) (cons* (car step) acc (cdr step)))]
                              [else (list step acc)]))
                      (car args) (cdr args))
           env))

  (define (special name)
    (case name
      [(quote) (lambda (a env) (quote-data (car a) env #f))]
      [(quasiquote) (lambda (a env) (quote-data (car a) env #t))]
      [(short-fn) (lambda (a env) (lower-short-fn (car a) env))]
      [(fn) (lambda (a env) (lower-fn (cons 'fn a) env))]
      [(do) (lambda (a env) (lower-body a env))]
      [(def var defn defmacro) (lambda (a env) (lower-body (list (cons name a)) env))]
      [(if) (lambda (a env) `(if ,(truthy (lower (car a) env)) ,(lower (cadr a) env)
                                 ,(if (pair? (cddr a)) (lower (caddr a) env) '(void))))]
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
      [(and) (lambda (a env)
               (let loop ([a a])
                 (cond [(null? a) #t] [(null? (cdr a)) (lower (car a) env)]
                       [else (let ([t (temp "t")]) `(let ([,t ,(lower (car a) env)]) (if (jtruthy ,t) ,(loop (cdr a)) ,t)))])))]
      [(or) (lambda (a env)
              (let loop ([a a])
                (cond [(null? a) '(void)] [(null? (cdr a)) (lower (car a) env)]
                      [else (let ([t (temp "t")]) `(let ([,t ,(lower (car a) env)]) (if (jtruthy ,t) ,t ,(loop (cdr a)))))])))]
      [(let) (lambda (a env)
               (let ([bs (vector->list (car a))])
                 (lower-body (let loop ([bs bs]) (if (null? bs) (cdr a) (cons `(def ,(car bs) ,(cadr bs)) (loop (cddr bs)))))
                             env)))]
      [(set) (lambda (a env) (lower-set (car a) (cadr a) env))]
      [(++ --) (lambda (a env) (lower-set (car a) (list (if (eq? name '++) '+ '-) (car a) 1) env))]
      [(+= -= *= /=) (lambda (a env)
                       (lower-set (car a) (list (string->symbol (substring (symbol->string name) 0 1)) (car a) (cadr a)) env))]
      [(while) (lambda (a env)
                 (let ([lp (temp "loop")])
                   `(let ,lp () (if ,(truthy (lower (car a) env)) (begin ,(lower-body (cdr a) env) (,lp)) (void)))))]
      [(for) (lambda (a env)
               (let* ([i (car a)] [lp (temp "loop")] [end (temp "end")] [env2 (extend env (list i))])
                 `(let ([,end ,(lower (caddr a) env)])
                    (let ,lp ([,(mangle i) ,(lower (cadr a) env)])
                      (if ,(truthy `($< ,(mangle i) ,end))
                          (begin ,(lower-body (cdddr a) env2) (,lp (+ ,(mangle i) 1)))
                          (void))))))]
      [(repeat) (lambda (a env)
                  (let ([lp (temp "loop")] [i (temp "i")])
                    `(let ,lp ([,i 0]) (if (< ,i ,(lower (car a) env)) (begin ,(lower-body (cdr a) env) (,lp (+ ,i 1))) (void)))))]
      [(each eachk eachp)
       (lambda (a env)
         `(,(mangle name) ,(lower (cadr a) env) ,(lower-loop-body (car a) (cddr a) env)))]
      [(try) (lambda (a env)
               (let* ([handler (cadr a)] [bind (vector->list (car handler))] [c (temp "c")])
                 (let-values ([(binds names) (destructure (car bind) `(jerror-value ,c) env)])
                   `(guard (,c [#t (let* ,binds ,(lower-body (cdr handler) (extend env names)))])
                      ,(lower (car a) env)))))]
      [(-> ->>) (lambda (a env) (thread name a env (eq? name '->>)))]
      [(comment) (lambda (a env) '(void))]
      [(break) (lambda (a env) (fail "break is not supported yet"))]
      [else #f]))

  ;; ---- program -----------------------------------------------------------------------------------
  ;; Lowers a whole file to the body of `(jmain (lambda () ...))`, with keywords hoisted.
  (define (lower-program forms)
    (set! ct-env (copy-environment (environment '(chezscheme) '(janet runtime)) #t))
    (let* ([body (lower-body forms '())]
           [kws (make-hashtable string-hash string=?)]
           [body (let walk ([e body])
                   (cond [(and (pair? e) (eq? (car e) '$kw) (pair? (cdr e)) (string? (cadr e)) (null? (cddr e)))
                          (or (hashtable-ref kws (cadr e) #f)
                              (let ([t (temp "kw")]) (hashtable-set! kws (cadr e) t) t))]
                         [(and (pair? e) (eq? (car e) 'quote)) e]
                         [(pair? e) (cons (walk (car e)) (walk (cdr e)))]
                         [else e]))])
      (let-values ([(names temps) (hashtable-entries kws)])
        `(jmain (lambda ()
                  (let ,(map (lambda (n t) `(,t ($kw ,n))) (vector->list names) (vector->list temps))
                    ,body)))))))
